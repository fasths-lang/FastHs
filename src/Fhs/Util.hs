module Fhs.Util where
import Fhs.StrMap
import Fhs.IntMap

data SLoc = SLoc Str Int Int

noLoc :: SLoc
noLoc = SLoc "" 0 0

isNoLoc :: SLoc -> Bool
isNoLoc (SLoc _ l _) = l <= 0

orLoc :: SLoc -> SLoc -> SLoc
orLoc a b = if isNoLoc a then b else a

showLoc :: SLoc -> Str
showLoc (SLoc f l c) =
  if l <= 0 then ""
  else strConcat [f, ":", showInt l, ":", showInt c]

die :: Str -> a
die msg = panic (strAppend "error: " msg)

dieLoc :: SLoc -> Str -> a
dieLoc loc msg =
  if isNoLoc loc
  then panic (strAppend "error: " msg)
  else panic (strConcat [showLoc loc, ": error: ", msg])

-- String helpers
strStartsWith :: Str -> Str -> Bool
strStartsWith pfx s =
  let lp = strLen pfx
      ls = strLen s
  in if lp > ls then False else strEq pfx (strSlice s 0 lp)

strEndsWith :: Str -> Str -> Bool
strEndsWith sfx s =
  let lx = strLen sfx
      ls = strLen s
  in if lx > ls then False else strEq sfx (strSlice s (ls - lx) lx)

strDrop :: Int -> Str -> Str
strDrop n s =
  let l = strLen s
  in if n <= 0 then s
     else if n >= l then ""
          else strSlice s n (l - n)

strTake :: Int -> Str -> Str
strTake n s =
  let l = strLen s
  in if n <= 0 then ""
     else if n >= l then s
          else strSlice s 0 n

strJoin :: Str -> [Str] -> Str
strJoin _   []     = ""
strJoin _   [x]    = x
strJoin sep (x:xs) =
  let go []     acc = strConcat (reverse acc)
      go (y:ys) acc = go ys (y : sep : acc)
  in go xs [x]

strContains :: Str -> Str -> Bool
strContains needle hay =
  let ln = strLen needle
      lh = strLen hay
      go i = if i + ln > lh then False
             else if strEq needle (strSlice hay i ln) then True
             else go (i + 1)
  in if ln == 0 then True else go 0

strLastIndexOf :: Char -> Str -> Int
strLastIndexOf ch s =
  let go i = if i < 0 then -1
             else if strAt s i == ch then i
             else go (i - 1)
  in go (strLen s - 1)

strIndexOf :: Char -> Str -> Int
strIndexOf ch s =
  let n = strLen s
      go i = if i >= n then -1
             else if strAt s i == ch then i
             else go (i + 1)
  in go 0

pathJoin :: Str -> Str -> Str
pathJoin a b =
  if strNull a || strEq a "." then b
  else if strEndsWith "/" a then strAppend a b
  else strConcat [a, "/", b]

takeDir :: Str -> Str
takeDir p =
  let i = strLastIndexOf '/' p
  in if i < 0 then "."
     else if i == 0 then "/"
     else strSlice p 0 i

dropExt :: Str -> Str
dropExt p =
  let d = strLastIndexOf '.' p
      s = strLastIndexOf '/' p
  in if d > s && d >= 0 then strSlice p 0 d else p

parseIntStr :: Str -> Maybe Int
parseIntStr s =
  let n = strLen s
      go i acc =
        if i >= n then Just acc
        else let c = strAt s i
             in if isDigit c then go (i + 1) (acc * 10 + (ord c - ord '0'))
                else Nothing
  in if n == 0 then Nothing
     else if strAt s 0 == '-'
          then if n == 1 then Nothing
               else case go 1 0 of
                      Just v  -> Just (negate v)
                      Nothing -> Nothing
          else go 0 0

sanitizeId :: Str -> Str
sanitizeId s =
  let n = strLen s
      -- Generated LLVM names are usually already valid. Return the same
      -- immutable string without allocating one list cell per character.
      unchanged i =
        if i == n then True
        else let c = strAt s i
             in ord c < 128 && (isAlphaNum c || c == '_') && unchanged (i+1)
      hex d = chr (if d < 10 then ord '0' + d else ord 'a' + (d - 10))
      go i acc =
        if i < 0 then strFromChars acc
        else let c = strAt s i
                 b = ord c
             in if b >= 128
                then go (i - 1) ('u' : hex (quot b 16) : hex (rem b 16) : acc)
                else let c' = if isAlphaNum c || c == '_' then c else '_'
                     in go (i - 1) (c' : acc)
  in if n == 0 then "v" else if unchanged 0 then s else go (n - 1) []

decodeUtf8At :: Str -> Int -> Int -> (Int, Int)
decodeUtf8At s n i =
  let b0 = ord (strAt s i)
  in if b0 < 128 then (b0, i + 1)
     else if b0 >= 192 && b0 < 224 && i + 1 < n then
       let b1 = ord (strAt s (i + 1))
       in if b1 >= 128 && b1 < 192
          then let cp = (b0 - 192) * 64 + (b1 - 128)
               in if cp >= 128 then (cp, i + 2) else (b0, i + 1)
          else (b0, i + 1)
     else if b0 >= 224 && b0 < 240 && i + 2 < n then
       let b1 = ord (strAt s (i + 1))
           b2 = ord (strAt s (i + 2))
       in if b1 >= 128 && b1 < 192 && b2 >= 128 && b2 < 192
          then let cp = (b0 - 224) * 4096 + (b1 - 128) * 64 + (b2 - 128)
               in if cp >= 2048 then (cp, i + 3) else (b0, i + 1)
          else (b0, i + 1)
     else if b0 >= 240 && b0 < 248 && i + 3 < n then
       let b1 = ord (strAt s (i + 1))
           b2 = ord (strAt s (i + 2))
           b3 = ord (strAt s (i + 3))
       in if b1 >= 128 && b1 < 192 && b2 >= 128 && b2 < 192 && b3 >= 128 && b3 < 192
          then let cp = (b0 - 240) * 262144 + (b1 - 128) * 4096 + (b2 - 128) * 64 + (b3 - 128)
               in if cp >= 65536 && cp <= 1114111 then (cp, i + 4) else (b0, i + 1)
          else (b0, i + 1)
     else (b0, i + 1)

utf8CodePoints :: Str -> [Int]
utf8CodePoints s =
  let n = strLen s
      go i acc =
        if i >= n then reverse acc
        else case decodeUtf8At s n i of
               (cp, j) -> go j (cp : acc)
  in go 0 []

encodeUtf8BytesRev :: Int -> [Int] -> [Int]
encodeUtf8BytesRev cp acc =
  if cp < 128 then cp : acc
  else if cp < 2048 then
    let b0 = 192 + quot cp 64
        b1 = 128 + rem cp 64
    in b1 : b0 : acc
  else if cp < 65536 then
    let b0 = 224 + quot cp 4096
        b1 = 128 + rem (quot cp 64) 64
        b2 = 128 + rem cp 64
    in b2 : b1 : b0 : acc
  else if cp <= 1114111 then
    let b0 = 240 + quot cp 262144
        b1 = 128 + rem (quot cp 4096) 64
        b2 = 128 + rem (quot cp 64) 64
        b3 = 128 + rem cp 64
    in b3 : b2 : b1 : b0 : acc
  else 189 : 191 : 239 : acc

strFromBytes :: [Int] -> Str
strFromBytes bs =
  let n = length bs
      s0 = primStrAlloc n
      go []     _ buf = buf
      go (b:rs) i buf = go rs (i + 1) (primStrPoke buf i (chr b))
  in go bs 0 s0

nubStr :: [Str] -> [Str]
nubStr xs =
  let go []     _    acc = reverse acc
      go (y:ys) seen acc =
        if smMember y seen then go ys seen acc
        else go ys (smInsert y () seen) (y : acc)
  in go xs smEmpty []

nubInt :: [Int] -> [Int]
nubInt xs =
  let go []     _    acc = reverse acc
      go (y:ys) seen acc =
        if imMember y seen then go ys seen acc
        else go ys (imInsert y () seen) (y : acc)
  in go xs imEmpty []

elemStr :: Str -> [Str] -> Bool
elemStr s xs = elemBy strEq s xs

elemInt :: Int -> [Int] -> Bool
elemInt n xs = elemBy (==) n xs

lookupStr :: Str -> [(Str, v)] -> Maybe v
lookupStr k xs = lookupBy strEq k xs

lookupInt :: Int -> [(Int, v)] -> Maybe v
lookupInt k xs = lookupBy (==) k xs

-- List index helper (0-based, O(1) on packed arrays)
nth :: [a] -> Int -> a
nth xs i =
  if primListSpan xs /= 0 then primPackedAt xs i
  else
    let go []     _ = panic "nth: index out of bounds"
        go (y:ys) k = if k == 0 then y else go ys (k - 1)
    in go xs i

replaceAt :: Int -> a -> [a] -> [a]
replaceAt idx val xs =
  let cap = abs (primListSpan xs)
      go _ []     acc = acc
      go i (y:ys) acc =
        let e = if i == idx then val else y
        in go (i + 1) ys (primListSnoc cap acc e)
  in go 0 xs []

zipIdx :: [a] -> [(Int, a)]
zipIdx xs =
  let go _ []     acc = reverse acc
      go i (y:ys) acc = go (i + 1) ys ((i, y) : acc)
  in go 0 xs []

-- Kosaraju strongly connected components on integer vertices [0 .. n-1]
-- Returns SCCs in reverse topological order (dependencies FIRST), matching MicroHs.Graph!
-- Each edge (u, v) means "u depends on v".
data SCC a = AcyclicSCC a | CyclicSCC [a]

stronglyConnCompInt :: Int -> [(Int, [Int])] -> [SCC Int]
stronglyConnCompInt n adjList =
  let adj = imFromList adjList
      getDeps v = case imLookup v adj of { Just ds -> ds; Nothing -> [] }
      -- Build reverse adjacency list
      addRev g u []     = g
      addRev g u (v:vs) =
        let old = case imLookup v g of { Just xs -> xs; Nothing -> [] }
        in addRev (imInsert v (u : old) g) u vs
      revAdj = foldl (\g (u, ds) -> addRev g u ds) imEmpty adjList
      getRev v = case imLookup v revAdj of { Just ds -> ds; Nothing -> [] }
      -- Pass 1: DFS on forward graph to get post-order list (finish order)
      dfs1 []     vis order = (vis, order)
      dfs1 (v:vs) vis order =
        if imMember v vis then dfs1 vs vis order
        else
          let (vis1, ord1) = dfs1 (getDeps v) (imInsert v () vis) order
          in dfs1 vs vis1 (v : ord1)
      allVerts = if n <= 0 then [] else [0 .. n - 1]
      (_, postDesc) = dfs1 allVerts imEmpty []
      -- Pass 2: DFS on reverse graph in decreasing finish order
      -- In Kosaraju on (u -> v meaning u depends on v):
      -- postDesc has roots (dependents) first, leaves (dependencies) last.
      -- Running DFS on revAdj starting from postDesc extracts components starting from
      -- dependents first; reversing the list of components puts DEPENDENCIES FIRST!
      dfs2 []     vis comp = (vis, comp)
      dfs2 (v:vs) vis comp =
        if imMember v vis then dfs2 vs vis comp
        else
          let (vis1, comp1) = dfs2 (getRev v) (imInsert v () vis) (v : comp)
          in dfs2 vs vis1 comp1
      extract []     _   acc = acc
      extract (v:vs) vis acc =
        if imMember v vis then extract vs vis acc
        else
          let (vis1, comp) = dfs2 [v] vis []
              scc = case comp of
                      [u] -> if elemInt u (getDeps u) then CyclicSCC [u] else AcyclicSCC u
                      _   -> CyclicSCC (reverse comp)
          in extract vs vis1 (scc : acc)
  in extract postDesc imEmpty []

-- Tuple constructor name helpers
tupleConName :: Int -> Str
tupleConName 0 = "()"
tupleConName n =
  let go k acc = if k <= 0 then strFromChars acc else go (k - 1) (',' : acc)
  in go (n - 1) []

getTupleArity :: Str -> Maybe Int
getTupleArity s =
  if strEq s "()" then Just 0
  else
    let n = strLen s
        allCommas i = if i >= n then True
                      else if strAt s i == ',' then allCommas (i + 1)
                      else False
    in if n >= 1 && allCommas 0 then Just (n + 1) else Nothing

isConName :: Str -> Bool
isConName s =
  if strNull s then False
  else let c = strAt s 0
       in isUpper c || c == ':' || strEq s "()" || strEq s "[]" || c == ','

unqualName :: Str -> Str
unqualName s =
  let n = strLen s
      isModCont c = isAlphaNum c || c == '_' || c == '\''
      scanIdent i = if i < n && isModCont (strAt s i) then scanIdent (i + 1) else i
      go i lastDot =
        if i < n && isUpper (strAt s i)
        then let j = scanIdent (i + 1)
             in if j + 1 < n && strAt s j == '.'
                then go (j + 1) j
                else lastDot
        else lastDot
      dot = go 0 (-1)
  in if dot < 0 then s else strDrop (dot + 1) s

qualName :: Str -> Str -> Str
qualName m n = strConcat [m, ".", n]
