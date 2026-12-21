-- A byte regex for line selection. Compile once on the caller, then workers
-- only read the transition table. There are no captures or backtracking.
module GrepRegex (Regex, Filter(..), plan, compile, matches, wordChar) where

wordChar :: Char -> Bool
wordChar c = c == '_' || isAlphaNum c

data Item = Range Char Char | Digit | WordChar | Space

data Atom = Begin | End | AnyByte | Class Bool [Item]

single :: Char -> Item
single c = Range c c

escape :: String -> Either Str (Item, String)
escape [] = Left "trailing backslash"
escape (c : cs)
  | c == 'd' = Right (Digit, cs)
  | c == 'w' = Right (WordChar, cs)
  | c == 's' = Right (Space, cs)
  | c == 'r' = Right (single '\r', cs)
  | c == 't' = Right (single '\t', cs)
  | isAlphaNum c = Left "unsupported escape"
  | otherwise = Right (single c, cs)

bracket :: Bool -> [Item] -> String -> Either Str (Atom, String)
bracket _ _ [] = Left "unclosed character class"
bracket neg items (']' : xs) =
  if null items then Left "empty character class" else Right (Class neg items, xs)
bracket neg items ('\\' : xs) = do
  (item, rest) <- escape xs
  bracket neg (item : items) rest
bracket neg items (a : '-' : b : xs) | b /= ']' =
  if a > b || b == '\\' then Left "invalid or unsupported range"
  else bracket neg (Range a b : items) xs
bracket neg items (x : xs) = bracket neg (single x : items) xs

atom :: Char -> String -> Either Str (Atom, String)
atom '[' ('^' : xs) = bracket True [] xs
atom '[' xs = bracket False [] xs
atom '\\' xs = do
  (item, rest) <- escape xs
  return (Class False [item], rest)
atom '.' xs = Right (AnyByte, xs)
atom '^' xs = Right (Begin, xs)
atom '$' xs = Right (End, xs)
atom c xs =
  if elem c ("*+?{}" :: String) then Left "unexpected or unsupported repetition"
  else Right (Class False [single c], xs)

-- Position automaton. Each consuming atom owns one bit. A fragment records
-- nullability, possible initial and final positions, labels and follow edges.
-- Bit 0 is reserved for accepting, leaving bits 1..63 for pattern positions.
data Graph = Graph Bool Int Int [(Int, Atom)] [(Int, Int)]

emptyGraph :: Graph
emptyGraph = Graph True 0 0 [] []

joinGraph :: Bool -> Graph -> Graph -> Graph
joinGraph alt (Graph a f l xs es) (Graph b g r ys ds) =
  Graph (if alt then a || b else a && b)
    (if alt || a then orI f g else f)
    (if alt || b then orI l r else r)
    (ys ++ xs)
    (if alt || l == 0 || g == 0 then ds ++ es else (l, g) : (ds ++ es))

repeatGraph :: Graph -> String -> (Graph, String)
repeatGraph (Graph nullable f l xs es) (c : rest) | c == '*' || c == '+' || c == '?' =
  (Graph (nullable || c /= '+') f l xs (if c == '?' then es else (l, f) : es), rest)
repeatGraph graph rest = (graph, rest)

expression :: Int -> String -> Either Str (Graph, Int, String)
expression k input = do
  (lhs, n, rest) <- series emptyGraph k input
  case rest of
    ('|' : xs) -> do
      (rhs, m, tailChars) <- expression n xs
      return (joinGraph True lhs rhs, m, tailChars)
    _ -> return (lhs, n, rest)

series :: Graph -> Int -> String -> Either Str (Graph, Int, String)
series acc k [] = Right (acc, k, [])
series acc k input@(c : cs)
  | c == ')' || c == '|' = Right (acc, k, input)
  | c == '(' = do
    (sub, n, rest) <- expression k cs
    case rest of
      (')' : xs) ->
        let (next, tailChars) = repeatGraph sub xs
        in series (joinGraph False acc next) n tailChars
      _ -> Left "unclosed group"
  | k > 63 = Left "regex exceeds 63 positions"
  | otherwise = do
    (label, rest) <- atom c cs
    let bit = shlI 1 k
        (next, xs) = repeatGraph (Graph False bit bit [(bit, label)] []) rest
    series (joinGraph False acc next) (k + 1) xs

inside :: Char -> Item -> Bool
inside c (Range a b) = c >= a && c <= b
inside c Digit = isDigit c
inside c WordChar = wordChar c
inside c Space = isSpace c

accepts :: Bool -> Int -> Atom -> Bool
accepts ic n Begin = n == 256
accepts ic n End = n == 257
accepts ic n AnyByte = n < 256
accepts ic n (Class neg items) =
  let c = chr n
      member = any (inside c) items || (ic && isAlpha c && any (inside (chr (xorI n 32))) items)
  in n < 256 && member /= neg

-- One row per reachable set of positions. Columns 0..255 consume a byte,
-- column 256 tests the end of the line. Transitions 254 and 255 stop on
-- failure and success. The separate flag handles lines where ^ and $ coincide.
data Regex = Regex Str Bool Filter

-- A necessary condition for a hit. Always verify the entire candidate
-- line with the DFA. A nullable or ambiguous edge can disable the filter.
data Filter = EveryLine | Leading Int Int | Suffix Int Int

plan :: Regex -> Filter
plan (Regex _ _ p) = p

-- Intersect the bit constraints of every byte admitted by these positions.
-- For example, [Aa] constrains all bits except the ASCII case bit.
common :: [Int] -> Int -> (Int, Int)
common masks positions =
  let go c lo hi
        | c == 256 = (lo, xorI 255 (xorI lo hi))
        | andI (primPackedAt masks c) positions == 0 = go (c + 1) lo hi
        | otherwise = go (c + 1) (andI lo c) (orI hi c)
  in go 0 255 0

-- If every branch starts at ^, filter on LF and the first byte. Otherwise
-- consider the final two positions of every accepting path. Only two
-- compulsory, non-assertion bytes with singleton sets can form a suffix.
prefilter :: [Int] -> Int -> Int -> Int -> [(Int, Int)] -> Filter
prefilter masks first initial lastPos edges =
  let bol = primPackedAt masks 256
      eol = primPackedAt masks 257
      prev = foldl (\m (src, dst) -> if andI dst lastPos == 0 then m else orI m src) 0 edges
  in if andI first 1 /= 0 then EveryLine
     else if andI first bol == first && andI initial (orI 1 eol) == 0 then
       let (v, mask) = common masks initial
       in if mask == 0 then EveryLine else Leading v mask
     else if andI first lastPos /= 0 || andI (orI bol eol) (orI prev lastPos) /= 0 then EveryLine
     else case (common masks prev, common masks lastPos) of
       ((a, 255), (b, 255)) -> Suffix a b
       _ -> EveryLine

compile :: Bool -> Bool -> Bool -> Str -> Either Str Regex
compile ic word exact pat =
  if strLen pat > 1024 || any (\c -> ord c >= 128) (strToChars pat)
  then Left "expected an ASCII regex up to 1024 bytes (use -F for UTF-8 literals)"
  else do
    (graph, _, rest) <- expression 1 (strToChars pat)
    if null rest then build ic word exact graph else Left "unmatched ')'"

build :: Bool -> Bool -> Bool -> Graph -> Either Str Regex
build ic word exact (Graph nullable f l labels edges) =
  let first = if nullable then orI f 1 else f
      arcs = (l, 1) : edges
      labelMask c = foldl (\m (bit, a) -> if accepts ic c a then orI m bit else m) 0 labels
      masks = map labelMask [0..257]
      follow state c =
        let live = andI state (primPackedAt masks c)
        in foldl (\m (from, to) -> if andI from live /= 0 then orI m to else m) 0 arcs
      -- Anchors are zero-width. Follow adjacent assertions to a fixed
      -- point, and never restart a ^ branch after the start of a line.
      closure state c =
        let next = orI state (follow state c)
        in if next == state then state else closure next c
      emptyClosure state =
        let next = closure (closure state 256) 257
        in if next == state then andI state 1 /= 0 else emptyClosure next
      begins = primPackedAt masks 256
      initial = closure first 256
      unanchored = andI first (xorI begins (-1))
      index states size key i =
        if i == size || primPackedAt states i == key then i else index states size key (i + 1)
      fill row col size states buf
        | row == size = Right (Regex buf (emptyClosure first) (prefilter masks first initial l edges))
        | otherwise =
          let state = primPackedAt states row
              done = andI state 1 /= 0
              pos = row * 257 + col
              boundary = not word || not (wordChar (chr col))
          in if col == 256 then
            let ok = andI (closure state 257) 1 /= 0
            in fill (row + 1) 0 size states (primStrPoke buf pos (if ok then chr 255 else chr 0))
             else if done && not exact && boundary then
               fill row (col + 1) size states (primStrPoke buf pos (chr 255))
             else
               let restart = if not exact && boundary then unanchored else 0
                   key = orI restart (follow state col)
                   i = index states size key 0
               in if key == 0 && (exact || unanchored == 0) then
                 fill row (col + 1) size states (primStrPoke buf pos (chr 254))
                  else if i >= 254 then Left "regex exceeds 254 DFA states"
                  else if i == size then
                    fill row (col + 1) (size + 1) (primListPoke states i key) (primStrPoke buf pos (chr i))
                  else fill row (col + 1) size states (primStrPoke buf pos (chr i))
  in fill 0 0 1 (primListPoke (primListAlloc 254) 0 initial) (primStrAlloc (254 * 257))

matches :: Regex -> Str -> Bool
matches (Regex table emptyMatch _) s =
  let go i state =
        if state >= 254 then state == 255
        else if i == strLen s then ord (strAt table (state * 257 + 256)) == 255
        else go (i + 1) (ord (strAt table (state * 257 + ord (strAt s i))))
  in if strNull s then emptyMatch else go 0 0
