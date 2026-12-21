module Fmt.Format
  ( FmtConfig(..)
  , defaultConfig
  , formatSource
  , unifiedDiff
  ) where

import Fhs.Util (strStartsWith, strEndsWith, strTake, strDrop, strJoin, decodeUtf8At)

-- =========================================================================
-- Configuration
-- =========================================================================

-- FmtConfig indentWidth sortImports maxLineWidth
data FmtConfig = FmtConfig Int Bool Int

defaultConfig :: FmtConfig
defaultConfig = FmtConfig 2 True 80

cfgIndent :: FmtConfig -> Int
cfgIndent (FmtConfig i _ _) = i

cfgSortImports :: FmtConfig -> Bool
cfgSortImports (FmtConfig _ s _) = s

cfgMaxLine :: FmtConfig -> Int
cfgMaxLine (FmtConfig _ _ m) = m

-- =========================================================================
-- Concrete Lossless Token & Line Representation
-- =========================================================================

data TKind
  = TKVar
  | TKCon
  | TKQVar
  | TKQCon
  | TKQSym
  | TKSym
  | TKLit
  | TKOpen
  | TKClose
  | TKComma
  | TKSemi
  | TKBacktick
  | TKBlockComment
  | TKPragma

-- Tok kind text origCol spaceBefore spaceAfter
data Tok = Tok TKind Str Int Bool Bool

tokKind :: Tok -> TKind
tokKind (Tok k _ _ _ _) = k

tokText :: Tok -> Str
tokText (Tok _ t _ _ _) = t

tokCol :: Tok -> Int
tokCol (Tok _ _ c _ _) = c

tokSpBefore :: Tok -> Bool
tokSpBefore (Tok _ _ _ b _) = b

tokSpAfter :: Tok -> Bool
tokSpAfter (Tok _ _ _ _ a) = a

data RawLine
  = RLBlank
  | RLCpp Str
  | RLVerbatim Str
  | RLRawComment Str
  | RLComment Int Str
  | RLCode Int [Tok] (Maybe Str)

data LexState
  = LSNormal
  | LSBlockComment Int
  | LSStringGap

-- =========================================================================
-- Character & UTF-8 Classification (matching Fhs.Lexer)
-- =========================================================================

isUniUpper :: Int -> Bool
isUniUpper cp =
  (cp >= 0xC0 && cp <= 0xD6) || (cp >= 0xD8 && cp <= 0xDE) ||
  (cp >= 0x100 && cp <= 0x17E && rem cp 2 == 0) ||
  (cp >= 0x391 && cp <= 0x3A1) || (cp >= 0x3A3 && cp <= 0x3AB) ||
  (cp >= 0x400 && cp <= 0x42F)

isUniLower :: Int -> Bool
isUniLower cp =
  (cp >= 0xDF && cp <= 0xF6) || (cp >= 0xF8 && cp <= 0xFF) ||
  (cp >= 0x100 && cp <= 0x17F && rem cp 2 == 1) ||
  (cp >= 0x3B1 && cp <= 0x3C9) || (cp >= 0x430 && cp <= 0x45F) ||
  (cp >= 0x3040 && cp <= 0x30FF) || (cp >= 0x4E00 && cp <= 0x9FFF) ||
  (cp >= 0xAC00 && cp <= 0xD7AF)

isUniSpace :: Int -> Bool
isUniSpace cp =
  cp == 0xA0 || cp == 0x1680 || (cp >= 0x2000 && cp <= 0x200A) ||
  cp == 0x202F || cp == 0x205F || cp == 0x3000

isUniSym :: Int -> Bool
isUniSym cp =
  cp >= 0xA1 && not (isUniUpper cp) && not (isUniLower cp) && not (isUniSpace cp)

isIdStart :: Char -> Bool
isIdStart c = isLower c || c == '_'

isIdCont :: Char -> Bool
isIdCont c = isAlphaNum c || c == '_' || c == '\''

isSymChar :: Char -> Bool
isSymChar c =
  c == '!' || c == '#' || c == '$' || c == '%' || c == '&' ||
  c == '*' || c == '+' || c == '.' || c == '/' || c == '<' ||
  c == '=' || c == '>' || c == '?' || c == '@' || c == '\\' ||
  c == '^' || c == '|' || c == '-' || c == '~' || c == ':'

isHexDigit :: Char -> Bool
isHexDigit c = isDigit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

isOctDigit :: Char -> Bool
isOctDigit c = c >= '0' && c <= '7'

isBinDigit :: Char -> Bool
isBinDigit c = c == '0' || c == '1'

isKeyword :: Str -> Bool
isKeyword s =
  strEq s "case" || strEq s "class" || strEq s "data" || strEq s "default" ||
  strEq s "deriving" || strEq s "do" || strEq s "else" || strEq s "foreign" ||
  strEq s "if" || strEq s "import" || strEq s "in" || strEq s "infix" ||
  strEq s "infixl" || strEq s "infixr" || strEq s "instance" || strEq s "let" ||
  strEq s "module" || strEq s "newtype" || strEq s "of" || strEq s "then" ||
  strEq s "type" || strEq s "where" || strEq s "_primitive"

isPrefixNegKw :: Str -> Bool
isPrefixNegKw s =
  strEq s "if" || strEq s "then" || strEq s "else" || strEq s "case" ||
  strEq s "of" || strEq s "in" || strEq s "do" || strEq s "let" || strEq s "where"

isSpacesOnly :: Str -> Bool
isSpacesOnly s =
  let n = strLen s
      go i = if i >= n then True
             else let c = strAt s i
                  in if c == ' ' || c == '\t' || c == '\r' then go (i + 1) else False
  in go 0

trimRight :: Str -> Str
trimRight s =
  let go i = if i > 0 && (strAt s (i - 1) == ' ' || strAt s (i - 1) == '\t' || strAt s (i - 1) == '\r')
             then go (i - 1)
             else i
      end = go (strLen s)
  in if end == strLen s then s else strTake end s

trimBoth :: Str -> Str
trimBoth s =
  let n = strLen s
      skipL i = if i < n && (strAt s i == ' ' || strAt s i == '\t' || strAt s i == '\r')
                then skipL (i + 1) else i
      a = skipL 0
      t = trimRight (strDrop a s)
  in t

spacesStr :: Int -> Str
spacesStr n = if n <= 0 then "" else strFromChars (replicate n ' ')

splitLinesCrLf :: Str -> [Str]
splitLinesCrLf s =
  let n = strLen s
      go i start acc =
        if i >= n then
          if start == n && not (null acc) then reverse acc
          else if start == 0 && n == 0 then []
          else reverse (strSlice s start (n - start) : acc)
        else
          let c = strAt s i
          in if c == '\n' then
            go (i + 1) (i + 1) (strSlice s start (i - start) : acc)
             else if c == '\r' then
               let nextI = if i + 1 < n && strAt s (i + 1) == '\n' then i + 2 else i + 1
               in go nextI nextI (strSlice s start (i - start) : acc)
             else go (i + 1) start acc
  in go 0 0 []

isCppDirectiveLine :: Str -> Bool
isCppDirectiveLine line =
  let n = strLen line
  in if n == 0 || strAt line 0 /= '#' then False
     else
       let skipSp i = if i < n && (strAt line i == ' ' || strAt line i == '\t') then skipSp (i + 1) else i
           a = skipSp 1
           scanW i = if i < n && isAlphaNum (strAt line i) then scanW (i + 1) else i
           b = scanW a
           w = strSlice line a (b - a)
       in strEq w "if" || strEq w "ifdef" || strEq w "ifndef" || strEq w "else" ||
         strEq w "elif" || strEq w "endif" || strEq w "define" || strEq w "undef" ||
         strEq w "include" || strEq w "pragma" || strEq w "error" || strEq w "warning" ||
         strEq w "line"

-- =========================================================================
-- Pass 1: Lossless Concrete Lexer
-- =========================================================================

scanIdentEnd :: Str -> Int -> Int -> Int
scanIdentEnd s n i =
  if i >= n then i
  else
    let c = strAt s i
    in if isIdCont c then scanIdentEnd s n (i + 1)
       else if ord c >= 128 then
         case decodeUtf8At s n i of
           (cp, j) -> if isUniUpper cp || isUniLower cp then scanIdentEnd s n j else i
       else i

scanSymEnd :: Str -> Int -> Int -> Int
scanSymEnd s n i =
  if i >= n then i
  else
    let c = strAt s i
    in if isSymChar c then scanSymEnd s n (i + 1)
       else if ord c >= 128 then
         case decodeUtf8At s n i of
           (cp, j) -> if isUniSym cp then scanSymEnd s n j else i
       else i

scanBlockCommentLine :: Str -> Int -> Int -> Int -> (Int, Int)
scanBlockCommentLine s n i depth =
  if i >= n || depth <= 0 then (i, depth)
  else if i + 1 < n && strAt s i == '{' && strAt s (i + 1) == '-' then
    scanBlockCommentLine s n (i + 2) (depth + 1)
  else if i + 1 < n && strAt s i == '-' && strAt s (i + 1) == '}' then
    scanBlockCommentLine s n (i + 2) (depth - 1)
  else scanBlockCommentLine s n (i + 1) depth

-- Scan string literal body starting right after opening '"'.
-- Returns Right (endIdx, isStringGapOpen) or Left errMsg.
scanStringBody :: Int -> Str -> Int -> Int -> Either Str (Int, Bool)
scanStringBody lineNo s n i =
  if i >= n then Left (strConcat ["line ", showInt lineNo, ": unclosed string literal"])
  else
    let c = strAt s i
    in if c == '"' then Right (i + 1, False)
       else if c == '\\' then
         if i + 1 >= n then Right (n, True)
         else
           let nxt = strAt s (i + 1)
           in if nxt == ' ' || nxt == '\t' || nxt == '\r' then
             -- Haskell string gap: \ followed by whitespace to EOL or matching \
             let skipGap j =
                   if j >= n then Right (n, True)
                   else let ch = strAt s j
                        in if ch == ' ' || ch == '\t' || ch == '\r' then skipGap (j + 1)
                           else if ch == '\\' then scanStringBody lineNo s n (j + 1)
                           else Left (strConcat ["line ", showInt lineNo, ": invalid string gap"])
             in skipGap (i + 1)
              else if nxt == '^' && i + 2 < n then
                scanStringBody lineNo s n (i + 3)
              else
                scanStringBody lineNo s n (i + 2)
       else scanStringBody lineNo s n (i + 1)

-- Scan continuation of a multi-line string gap line.
-- Returns Right newLexState or Left errMsg.
scanStringGapLine :: Int -> Str -> Either Str LexState
scanStringGapLine lineNo s =
  let n = strLen s
      skipWs i = if i < n && (strAt s i == ' ' || strAt s i == '\t' || strAt s i == '\r')
                 then skipWs (i + 1) else i
      a = skipWs 0
  in if a >= n then Right LSStringGap
     else if strAt s a == '\\' then
       case scanStringBody lineNo s n (a + 1) of
         Left err -> Left err
         Right (_, True) -> Right LSStringGap
         Right (_, False) -> Right LSNormal
     else Left (strConcat ["line ", showInt lineNo, ": expected '\\' to continue multi-line string"])

scanCharLit :: Int -> Str -> Int -> Int -> Either Str Int
scanCharLit lineNo s n i =
  if i >= n then Left (strConcat ["line ", showInt lineNo, ": unclosed char literal"])
  else
    let c = strAt s i
    in if c == '\\' then
      let goEsc j =
            if j >= n then Left (strConcat ["line ", showInt lineNo, ": unclosed char literal"])
            else if strAt s j == '\'' then Right (j + 1)
            else goEsc (j + 1)
      in if i + 1 >= n then Left (strConcat ["line ", showInt lineNo, ": unclosed char literal"])
         else if strAt s (i + 1) == '\'' && i + 2 < n && strAt s (i + 2) == '\'' then Right (i + 3)
         else if strAt s (i + 1) == '\\' && i + 2 < n && strAt s (i + 2) == '\'' then Right (i + 3)
         else if strAt s (i + 1) == '^' && i + 3 < n && strAt s (i + 3) == '\'' then Right (i + 4)
         else goEsc (i + 2)
       else if ord c >= 128 then
         case decodeUtf8At s n i of
           (_, j) -> if j < n && strAt s j == '\'' then Right (j + 1)
                     else Left (strConcat ["line ", showInt lineNo, ": unclosed char literal"])
       else if i + 1 < n && strAt s (i + 1) == '\'' then Right (i + 2)
       else Left (strConcat ["line ", showInt lineNo, ": unclosed char literal"])

scanNumberEnd :: Str -> Int -> Int -> Int
scanNumberEnd s n i =
  if i + 1 < n && strAt s i == '0' && (strAt s (i + 1) == 'x' || strAt s (i + 1) == 'X') then
    let go j = if j < n && (isHexDigit (strAt s j) || strAt s j == '_') then go (j + 1) else j
    in go (i + 2)
  else if i + 1 < n && strAt s i == '0' && (strAt s (i + 1) == 'o' || strAt s (i + 1) == 'O') then
    let go j = if j < n && (isOctDigit (strAt s j) || strAt s j == '_') then go (j + 1) else j
    in go (i + 2)
  else if i + 1 < n && strAt s i == '0' && (strAt s (i + 1) == 'b' || strAt s (i + 1) == 'B') then
    let go j = if j < n && (isBinDigit (strAt s j) || strAt s j == '_') then go (j + 1) else j
    in go (i + 2)
  else
    let digits j = if j < n && (isDigit (strAt s j) || strAt s j == '_') then digits (j + 1) else j
        whole = digits i
        frac = if whole + 1 < n && strAt s whole == '.' && isDigit (strAt s (whole + 1))
               then digits (whole + 1) else whole
    in if frac < n && (strAt s frac == 'e' || strAt s frac == 'E') then
      let j = frac + 1
          j1 = if j < n && (strAt s j == '+' || strAt s j == '-') then j + 1 else j
          end = digits j1
      in if end > j1 then end else frac
       else frac

-- Scan possibly qualified ConId chain, returning (TKind, endByteIdx).
-- Preserves [Red..Blue] by not absorbing ".." after a constructor.
scanQualConTok :: Str -> Int -> Int -> Bool -> (TKind, Int)
scanQualConTok s n i hasDot =
  let j = scanIdentEnd s n i
  in if j + 1 < n && strAt s j == '.' then
    let nxt = strAt s (j + 1)
    in if isUpper nxt then
      scanQualConTok s n (j + 1) True
       else if isIdStart nxt then
         let k = scanIdentEnd s n (j + 1)
             nm = strSlice s (j + 1) (k - (j + 1))
         in if isKeyword nm
            then (if hasDot then TKQCon else TKCon, j)
            else (TKQVar, k)
       else if isSymChar nxt then
         let k = scanSymEnd s n (j + 1)
             sym = strSlice s (j + 1) (k - (j + 1))
         in if strEq sym "." && not hasDot then
           -- Red.. -> TKCon "Red" followed by TKSym ".."
           (TKCon, j)
            else (TKQSym, k)
       else if ord nxt >= 128 then
         case decodeUtf8At s n (j + 1) of
           (cp, j2) ->
             if isUniUpper cp then scanQualConTok s n (j + 1) True
             else if isUniLower cp then (TKQVar, scanIdentEnd s n j2)
             else if isUniSym cp then (TKQSym, scanSymEnd s n j2)
             else (if hasDot then TKQCon else TKCon, j)
       else (if hasDot then TKQCon else TKCon, j)
     else (if hasDot then TKQCon else TKCon, j)

allDashes :: Str -> Bool
allDashes s =
  let n = strLen s
      go i = if i >= n then True
             else if strAt s i == '-' then go (i + 1)
             else False
  in n >= 2 && go 0

-- Compute visual width of a slice (counting UTF-8 code points as 1 col).
visualLen :: Str -> Int -> Int -> Int
visualLen s a b =
  let go i cnt =
        if i >= b then cnt
        else if ord (strAt s i) < 128 then go (i + 1) (cnt + 1)
        else case decodeUtf8At s b i of
          (_, j) -> go j (cnt + 1)
  in go a 0

hasSpaceAt :: Str -> Int -> Int -> Bool
hasSpaceAt s n i =
  i < n && (strAt s i == ' ' || strAt s i == '\t')

lexCodeLine :: Int -> Str -> Either Str (RawLine, LexState)
lexCodeLine lineNo rawLine =
  let s = trimRight rawLine
      n = strLen s
      -- Compute leading visual indent (tab stops every 8 cols, Haskell 2010 spec)
      scanLead i col =
        if i >= n then (i, col)
        else let c = strAt s i
             in if c == ' ' then scanLead (i + 1) (col + 1)
                else if c == '\t' then scanLead (i + 1) (((col `quot` 8) + 1) * 8)
                else (i, col)
      (startI, leadCol) = scanLead 0 0
      go i col hadSp acc =
        if i >= n then
          Right (RLCode leadCol (reverse acc) Nothing, LSNormal)
        else
          let c = strAt s i
          in if c == ' ' then go (i + 1) (col + 1) True acc
             else if c == '\t' then go (i + 1) (((col `quot` 8) + 1) * 8) True acc
             else if c == '{' && i + 1 < n && strAt s (i + 1) == '-' then
               case scanBlockCommentLine s n (i + 2) 1 of
                 (j, 0) ->
                   let txt = strSlice s i (j - i)
                       kind = if strStartsWith "{-#" txt && strEndsWith "#-}" txt
                              then TKPragma else TKBlockComment
                       spA = hasSpaceAt s n j
                       tok = Tok kind txt col hadSp spA
                   in go j (col + visualLen s i j) False (tok : acc)
                 (_, depth) ->
                   if null acc then Right (RLRawComment s, LSBlockComment depth)
                   else Right (RLCode leadCol (reverse acc) (Just (strDrop i s)), LSBlockComment depth)
             else if c == '-' && i + 1 < n && strAt s (i + 1) == '-' then
               let j = scanSymEnd s n i
                   sym = strSlice s i (j - i)
               in if allDashes sym then
                 let cmt = strDrop i s
                 in if null acc then Right (RLComment leadCol cmt, LSNormal)
                    else Right (RLCode leadCol (reverse acc) (Just cmt), LSNormal)
                  else
                    let tok = Tok TKSym sym col hadSp (hasSpaceAt s n j)
                    in go j (col + visualLen s i j) False (tok : acc)
             else if c == '(' || c == '[' || c == '{' then
               let tok = Tok TKOpen (strSlice s i 1) col hadSp (hasSpaceAt s n (i + 1))
               in go (i + 1) (col + 1) False (tok : acc)
             else if c == ')' || c == ']' || c == '}' then
               let tok = Tok TKClose (strSlice s i 1) col hadSp (hasSpaceAt s n (i + 1))
               in go (i + 1) (col + 1) False (tok : acc)
             else if c == ',' then
               let tok = Tok TKComma "," col hadSp (hasSpaceAt s n (i + 1))
               in go (i + 1) (col + 1) False (tok : acc)
             else if c == ';' then
               let tok = Tok TKSemi ";" col hadSp (hasSpaceAt s n (i + 1))
               in go (i + 1) (col + 1) False (tok : acc)
             else if c == '`' then
               let scanBt j = if j >= n then -1
                              else if strAt s j == '`' then j
                              else scanBt (j + 1)
                   endBt = scanBt (i + 1)
               in if endBt > i + 1 then
                 let inner = trimBoth (strSlice s (i + 1) (endBt - i - 1))
                     txt = strConcat ["`", inner, "`"]
                     tok = Tok TKBacktick txt col hadSp (hasSpaceAt s n (endBt + 1))
                 in go (endBt + 1) (col + visualLen s i (endBt + 1)) False (tok : acc)
                  else
                    let tok = Tok TKSym "`" col hadSp (hasSpaceAt s n (i + 1))
                    in go (i + 1) (col + 1) False (tok : acc)
             else if c == '"' then
               case scanStringBody lineNo s n (i + 1) of
                 Left err -> Left err
                 Right (_, True) ->
                   -- Line ends with a multi-line string gap; keep line verbatim
                   Right (RLVerbatim rawLine, LSStringGap)
                 Right (j, False) ->
                   let txt = strSlice s i (j - i)
                       tok = Tok TKLit txt col hadSp (hasSpaceAt s n j)
                   in go j (col + visualLen s i j) False (tok : acc)
             else if c == '\'' then
               case scanCharLit lineNo s n (i + 1) of
                 Left err -> Left err
                 Right j ->
                   let txt = strSlice s i (j - i)
                       tok = Tok TKLit txt col hadSp (hasSpaceAt s n j)
                   in go j (col + visualLen s i j) False (tok : acc)
             else if isDigit c then
               let j = scanNumberEnd s n i
                   txt = strSlice s i (j - i)
                   tok = Tok TKLit txt col hadSp (hasSpaceAt s n j)
               in go j (col + (j - i)) False (tok : acc)
             else if isUpper c then
               case scanQualConTok s n i False of
                 (k, j) ->
                   let txt = strSlice s i (j - i)
                       tok = Tok k txt col hadSp (hasSpaceAt s n j)
                   in go j (col + visualLen s i j) False (tok : acc)
             else if isIdStart c then
               let j = scanIdentEnd s n (i + 1)
                   txt = strSlice s i (j - i)
                   tok = Tok TKVar txt col hadSp (hasSpaceAt s n j)
               in go j (col + visualLen s i j) False (tok : acc)
             else if isSymChar c then
               let j = scanSymEnd s n (i + 1)
                   txt = strSlice s i (j - i)
                   tok = Tok TKSym txt col hadSp (hasSpaceAt s n j)
               in go j (col + visualLen s i j) False (tok : acc)
             else if ord c >= 128 then
               case decodeUtf8At s n i of
                 (cp, j1) ->
                   if isUniSpace cp then go j1 (col + 1) True acc
                   else if isUniUpper cp then
                     case scanQualConTok s n i False of
                       (k, j) ->
                         let txt = strSlice s i (j - i)
                             tok = Tok k txt col hadSp (hasSpaceAt s n j)
                         in go j (col + visualLen s i j) False (tok : acc)
                   else if isUniLower cp then
                     let j = scanIdentEnd s n j1
                         txt = strSlice s i (j - i)
                         tok = Tok TKVar txt col hadSp (hasSpaceAt s n j)
                     in go j (col + visualLen s i j) False (tok : acc)
                   else if isUniSym cp then
                     let j = scanSymEnd s n j1
                         txt = strSlice s i (j - i)
                         tok = Tok TKSym txt col hadSp (hasSpaceAt s n j)
                     in go j (col + visualLen s i j) False (tok : acc)
                   else
                     let txt = strSlice s i (j1 - i)
                         tok = Tok TKSym txt col hadSp (hasSpaceAt s n j1)
                     in go j1 (col + 1) False (tok : acc)
             else
               let tok = Tok TKSym (strSlice s i 1) col hadSp (hasSpaceAt s n (i + 1))
               in go (i + 1) (col + 1) False (tok : acc)
  in if startI >= n then Right (RLBlank, LSNormal)
     else if leadCol == 0 && isCppDirectiveLine s then Right (RLCpp s, LSNormal)
     else
       case go startI leadCol False [] of
         Left err -> Left err
         Right (RLCode col [Tok TKPragma txt _ _ _] Nothing, LSNormal) ->
           Right (RLComment col txt, LSNormal)
         Right (RLCode col [Tok TKBlockComment txt _ _ _] Nothing, LSNormal) ->
           Right (RLComment col txt, LSNormal)
         Right res -> Right res

lexLines :: [Str] -> Either Str [RawLine]
lexLines ls =
  let go _ [] LSNormal acc = Right (reverse acc)
      go _ [] (LSBlockComment _) _ = Left "unclosed block comment {- at end of file"
      go _ [] LSStringGap _ = Left "unclosed multi-line string literal at end of file"
      go ln (l : rest) LSNormal acc =
        case lexCodeLine ln l of
          Left err -> Left err
          Right (rl, st) -> go (ln + 1) rest st (rl : acc)
      go ln (l : rest) (LSBlockComment d) acc =
        let s = trimRight l
            (_, d1) = scanBlockCommentLine s (strLen s) 0 d
            st1 = if d1 <= 0 then LSNormal else LSBlockComment d1
        in go (ln + 1) rest st1 (RLRawComment s : acc)
      go ln (l : rest) LSStringGap acc =
        case scanStringGapLine ln l of
          Left err -> Left err
          Right st1 -> go (ln + 1) rest st1 (RLVerbatim l : acc)
  in go 1 ls LSNormal []

-- =========================================================================
-- Token Spacing Formatter (Pass 4 helper, also used for width checks)
-- =========================================================================

isTokKind :: TKind -> TKind -> Bool
isTokKind TKVar TKVar = True
isTokKind TKCon TKCon = True
isTokKind TKQVar TKQVar = True
isTokKind TKQCon TKQCon = True
isTokKind TKQSym TKQSym = True
isTokKind TKSym TKSym = True
isTokKind TKLit TKLit = True
isTokKind TKOpen TKOpen = True
isTokKind TKClose TKClose = True
isTokKind TKComma TKComma = True
isTokKind TKSemi TKSemi = True
isTokKind TKBacktick TKBacktick = True
isTokKind TKBlockComment TKBlockComment = True
isTokKind TKPragma TKPragma = True
isTokKind _ _ = False

isOpenCh :: Char -> Tok -> Bool
isOpenCh c (Tok TKOpen t _ _ _) = strLen t == 1 && strAt t 0 == c
isOpenCh _ _ = False

isCloseCh :: Char -> Tok -> Bool
isCloseCh c (Tok TKClose t _ _ _) = strLen t == 1 && strAt t 0 == c
isCloseCh _ _ = False

isSym :: Str -> Tok -> Bool
isSym s (Tok TKSym t _ _ _) = strEq s t
isSym _ _ = False

isVar :: Str -> Tok -> Bool
isVar s (Tok TKVar t _ _ _) = strEq s t
isVar _ _ = False

isOpLike :: Tok -> Bool
isOpLike (Tok TKSym _ _ _ _) = True
isOpLike (Tok TKQSym _ _ _ _) = True
isOpLike (Tok TKBacktick _ _ _ _) = True
isOpLike _ = False

isAtomTok :: Tok -> Bool
isAtomTok (Tok TKVar _ _ _ _) = True
isAtomTok (Tok TKCon _ _ _ _) = True
isAtomTok (Tok TKQVar _ _ _ _) = True
isAtomTok (Tok TKQCon _ _ _ _) = True
isAtomTok (Tok TKLit _ _ _ _) = True
isAtomTok _ = False

isUnaryMinus :: Maybe Tok -> Tok -> Maybe Tok -> Bool
isUnaryMinus mPrev curr mNext =
  if not (isSym "-" curr) then False
  else
    case mNext of
      Nothing -> False
      Just nxt ->
        if isCloseCh ')' nxt || isCloseCh ']' nxt || isCloseCh '}' nxt ||
          isTokKind (tokKind nxt) TKComma || isTokKind (tokKind nxt) TKSemi
        then False
        else
          case mPrev of
            Nothing ->
              not (tokSpAfter curr) &&
              (isAtomTok nxt || isOpenCh '(' nxt || isOpenCh '[' nxt)
            Just p ->
              isTokKind (tokKind p) TKOpen ||
              isTokKind (tokKind p) TKComma ||
              isTokKind (tokKind p) TKSemi ||
              isOpLike p ||
              (isTokKind (tokKind p) TKVar && isPrefixNegKw (tokText p))

isBangTok :: Maybe Tok -> Tok -> Maybe Tok -> Bool
isBangTok mPrev curr mNext =
  if not (isSym "!" curr) || tokSpAfter curr then False
  else
    let okPrev =
          case mPrev of
            Nothing -> True
            Just p ->
              tokSpBefore curr ||
              isOpenCh '(' p || isOpenCh '[' p || isOpenCh '{' p ||
              isTokKind (tokKind p) TKComma || isSym "\\" p
        okNext =
          case mNext of
            Nothing -> False
            Just nxt ->
              isTokKind (tokKind nxt) TKCon || isTokKind (tokKind nxt) TKQCon ||
              isTokKind (tokKind nxt) TKVar || isTokKind (tokKind nxt) TKQVar ||
              isOpenCh '(' nxt || isOpenCh '[' nxt
    in okPrev && okNext

isLazyTilde :: Tok -> Maybe Tok -> Bool
isLazyTilde curr mNext =
  isSym "~" curr && not (tokSpAfter curr) &&
  case mNext of
    Nothing -> False
    Just nxt -> isAtomTok nxt || isOpenCh '(' nxt || isOpenCh '[' nxt || isOpenCh '{' nxt

isCompactDotDot :: Maybe Tok -> Maybe Tok -> Tok -> Maybe Tok -> Maybe Tok -> Bool
isCompactDotDot mPrev2 mPrev curr mNext mNext2 =
  if not (isSym ".." curr) then False
  else
    case (mPrev, mNext) of
      (Just p, Just n) | isOpenCh '(' p && isCloseCh ')' n -> True
      (Just p, Just n) | isOpenCh '{' p && isCloseCh '}' n -> True
      (Just p, Just n) | isAtomTok p && isCloseCh ']' n ->
        case mPrev2 of
          Just p2 -> isOpenCh '[' p2
          Nothing -> False
      (Just p, Just n) | isAtomTok p && isAtomTok n ->
        case (mPrev2, mNext2) of
          (Just p2, Just n2) -> isOpenCh '[' p2 && isCloseCh ']' n2
          _ -> False
      _ -> False

isParenSingleOp :: Maybe Tok -> Tok -> Maybe Tok -> Bool
isParenSingleOp mPrev curr mNext =
  isOpLike curr &&
  case (mPrev, mNext) of
    (Just p, Just n) -> isOpenCh '(' p && isCloseCh ')' n
    _ -> False

-- Format tokens on a line, returning (formattedText, [(origTokCol, newOffsetFromIndent)]).
formatLineToks :: [Tok] -> Bool -> Int -> Bool -> (Str, [(Int, Int)])
formatLineToks toks inExpCtx expImpDepth nextStartsComma =
  let  -- Track paren depth inside export/import lines so Value(..) stays tight
    -- while module Foo (a) and import Foo (a) keep space before '('.
    isHeaderStart =
      case toks of
        (t : _) -> isVar "module" t || isVar "import" t
        [] -> False
    inExpImp = inExpCtx || expImpDepth > 0
    initPDepth = expImpDepth
    go _ _ _ _ _ _ _ [] accStr accPos =
      (strConcat (reverse accStr), reverse accPos)
    go idx mPrev3 mPrev2 mPrev pDepth seenForall curOff (curr : rest) accStr accPos =
      let mNext = case rest of { (x : _) -> Just x; [] -> Nothing }
          mNext2 = case rest of { (_ : y : _) -> Just y; _ -> Nothing }
          needSp =
            case mPrev of
              Nothing -> False
              Just prev ->
                let prevIsParenOp = isParenSingleOp mPrev2 prev (Just curr)
                    currIsParenOp = isParenSingleOp mPrev curr mNext
                    prevIsCompactDD = isCompactDotDot mPrev3 mPrev2 prev (Just curr) mNext
                    currIsCompactDD = isCompactDotDot mPrev2 mPrev curr mNext mNext2
                    prevIsUnaryNeg = isUnaryMinus mPrev2 prev (Just curr)
                    prevIsBang = isBangTok mPrev2 prev (Just curr)
                    prevIsLazy = isLazyTilde prev (Just curr)
                    inSubSpec = (inExpImp || isHeaderStart) && pDepth >= 1
                in  -- 1. Leading-comma multi-line opener: `( Item` / `[ Item` / `{ Item`
                  if idx == 1 && nextStartsComma &&
                    (isOpenCh '(' prev || isOpenCh '[' prev || isOpenCh '{' prev) &&
                    not (isTokKind (tokKind curr) TKClose)
                  then True
                  -- 2. Empty delimiters () [] {}
                  else if (isOpenCh '(' prev && isCloseCh ')' curr) ||
                    (isOpenCh '[' prev && isCloseCh ']' curr) ||
                    (isOpenCh '{' prev && isCloseCh '}' curr)
                  then False
                  -- 3. Parenthesized single operator (+) (>>=) (M.!) (`div`)
                  else if prevIsParenOp || currIsParenOp then False
                  -- 4. Tuple constructors (,) (,,)
                  else if isTokKind (tokKind curr) TKComma &&
                    (isOpenCh '(' prev || isTokKind (tokKind prev) TKComma)
                  then False
                  else if isTokKind (tokKind prev) TKComma &&
                    (isCloseCh ')' curr || isTokKind (tokKind curr) TKComma)
                  then False
                  -- 5. Compact .. in (..), {..}, [1..10], [1..]
                  else if prevIsCompactDD || currIsCompactDD then False
                  -- 6. Tight prefixes: lambda \, unary -, @, lazy ~, bang !
                  else if isSym "\\" prev then False
                  else if prevIsUnaryNeg then False
                  else if isSym "@" prev then False
                  else if isSym "@" curr then tokSpBefore curr
                  else if prevIsLazy then False
                  else if prevIsBang then False
                  -- 7. forall a b. ...
                  else if seenForall && isSym "." curr then False
                  -- 8. After ( or [
                  else if isOpenCh '(' prev || isOpenCh '[' prev then False
                  -- 9. After { (non-empty, non-{..})
                  else if isOpenCh '{' prev then True
                  -- 10. Before ) or ]
                  else if isCloseCh ')' curr || isCloseCh ']' curr then False
                  -- 11. Before }
                  else if isCloseCh '}' curr then True
                  -- 12. Before , or ;
                  else if isTokKind (tokKind curr) TKComma || isTokKind (tokKind curr) TKSemi then False
                  -- 13. Export/import sub-spec Value(..) / Maybe(Just, Nothing)
                  else if inSubSpec && isOpenCh '(' curr &&
                    (isTokKind (tokKind prev) TKCon || isTokKind (tokKind prev) TKQCon)
                  then False
                  -- 14. Everything else gets a single space!
                  else True
          spLen = if needSp then 1 else 0
          newOff = curOff + spLen
          txt = tokText curr
          tLen = visualLen txt 0 (strLen txt)
          pDepth1 =
            if isOpenCh '(' curr then pDepth + 1
            else if isCloseCh ')' curr then max 0 (pDepth - 1)
            else pDepth
          seenForall1 =
            if isVar "forall" curr then True
            else if isSym "." curr then False
            else seenForall
          accStr1 = if needSp then txt : " " : accStr else txt : accStr
          accPos1 = (tokCol curr, newOff) : accPos
      in go (idx + 1) mPrev2 mPrev (Just curr) pDepth1 seenForall1 (newOff + tLen) rest accStr1 accPos1
  in go 0 Nothing Nothing Nothing initPDepth False 0 toks [] []

-- =========================================================================
-- Pass 2: Safe Structural Reflow (Long single-line `data` & `module` headers)
-- =========================================================================

-- Split tokens at depth-0 separator predicate, returning segments.
splitToksAtTop :: (Tok -> Bool) -> [Tok] -> [[Tok]]
splitToksAtTop isSep ts =
  let go [] _ cur acc = reverse (reverse cur : acc)
      go (t : rest) d cur acc =
        let d1 = if isTokKind (tokKind t) TKOpen then d + 1
                 else if isTokKind (tokKind t) TKClose then max 0 (d - 1)
                 else d
        in if d == 0 && isSep t
           then go rest d1 [] (reverse cur : acc)
           else go rest d1 (t : cur) acc
  in go ts 0 [] []

-- Split off trailing `deriving ...` at depth 0 if present.
splitTrailingDeriving :: [Tok] -> ([Tok], [Tok])
splitTrailingDeriving ts =
  let go [] _ acc = (reverse acc, [])
      go (t : rest) d acc =
        let d1 = if isTokKind (tokKind t) TKOpen then d + 1
                 else if isTokKind (tokKind t) TKClose then max 0 (d - 1)
                 else d
        in if d == 0 && isVar "deriving" t
           then (reverse acc, t : rest)
           else go rest d1 (t : acc)
  in go ts 0 []

reflowSingleData :: Int -> Int -> [Tok] -> Maybe [RawLine]
reflowSingleData ind maxLen toks =
  case toks of
    (t0 : _) | isVar "data" t0 ->
      let (formatted, _) = formatLineToks toks False 0 False
      in if strLen formatted <= maxLen then Nothing
         else
           case splitToksAtTop (isSym "=") toks of
             [lhs, rhsFull] ->
               let (rhsMain, derivToks) = splitTrailingDeriving rhsFull
                   alts = splitToksAtTop (isSym "|") rhsMain
               in if length alts < 2 then Nothing
                  else
                    let mkSym s = Tok TKSym s ind False True
                        headLine = RLCode 0 lhs Nothing
                        firstAlt = case alts of
                          (a : _) -> RLCode ind (mkSym "=" : a) Nothing
                          [] -> RLBlank
                        restAlts = case alts of
                          (_ : xs) -> map (\a -> RLCode ind (mkSym "|" : a) Nothing) xs
                          [] -> []
                        derivLine = if null derivToks then [] else [RLCode ind derivToks Nothing]
                    in Just (headLine : firstAlt : restAlts ++ derivLine)
             _ -> Nothing
    _ -> Nothing

reflowLines :: FmtConfig -> [RawLine] -> [RawLine]
reflowLines cfg ls =
  let ind = cfgIndent cfg
      maxL = cfgMaxLine cfg
      go [] acc = reverse acc
      go (l : rest) acc =
        case l of
          RLCode 0 toks Nothing ->
            case reflowSingleData ind maxL toks of
              Just expanded -> go rest (reverse expanded ++ acc)
              Nothing -> go rest (l : acc)
          _ -> go rest (l : acc)
  in go ls []

-- =========================================================================
-- Pass 3: Import Block Grouping & Alphabetical Sorting
-- =========================================================================

isImportStart :: RawLine -> Bool
isImportStart (RLCode 0 (t : _) _) = isVar "import" t
isImportStart _ = False

-- Extract (priority, moduleName, isQualified) sort key from an import line.
importSortKey :: [RawLine] -> (Int, Str, Int)
importSortKey (RLCode 0 toks _ : _) =
  let (isQual, afterQual) =
        case toks of
          (_ : t1 : rest) | isVar "qualified" t1 -> (1, rest)
          (_ : rest) -> (0, rest)
          [] -> (0, [])
      modName =
        case afterQual of
          (t : _) -> tokText t
          [] -> ""
      prio = if strEq modName "FastPrelude" || strEq modName "Prelude" then 0 else 1
  in (prio, modName, isQual)
importSortKey _ = (2, "", 0)

cmpImportKey :: (Int, Str, Int) -> (Int, Str, Int) -> Ordering
cmpImportKey (p1, m1, q1) (p2, m2, q2) =
  if p1 /= p2 then compare p1 p2
  else case compare m1 m2 of
    EQ -> compare q1 q2
    o -> o

sortImportItems :: [[RawLine]] -> [[RawLine]]
sortImportItems items =
  let insertItem x [] = [x]
      insertItem x (y : ys) =
        case cmpImportKey (importSortKey x) (importSortKey y) of
          GT -> y : insertItem x ys
          _ -> x : y : ys
      go [] acc = acc
      go (x : xs) acc = go xs (insertItem x acc)
  in go (reverse items) []

-- Collect one full import declaration (top-level `import` + indented continuation lines).
takeOneImport :: [RawLine] -> ([RawLine], [RawLine])
takeOneImport [] = ([], [])
takeOneImport (first : rest) =
  let go (l@(RLCode col _ _) : xs) acc | col > 0 = go xs (l : acc)
      go xs acc = (reverse acc, xs)
  in go rest [first]

-- Collect contiguous import declarations (uninterrupted by blank lines/comments/CPP).
takeImportRun :: [RawLine] -> ([[RawLine]], [RawLine])
takeImportRun ls =
  let go xs acc =
        case xs of
          (l : _) | isImportStart l ->
            let (imp, rest) = takeOneImport xs
            in go rest (imp : acc)
          _ -> (reverse acc, xs)
  in go ls []

sortImportsPass :: Bool -> [RawLine] -> [RawLine]
sortImportsPass False ls = ls
sortImportsPass True ls =
  let go [] acc = reverse acc
      go xs@(l : rest) acc =
        if isImportStart l then
          let (run, after) = takeImportRun xs
              sorted = sortImportItems run
              flat = concat sorted
          in go after (reverse flat ++ acc)
        else go rest (l : acc)
  in go ls []

-- =========================================================================
-- Pass 4 & 5: Layout-Preserving Canonical Indentation + Token Formatting
-- =========================================================================

-- Scope origCol newCol (line-indent stack, strictly increasing origCol)
data Scope = Scope Int Int

scOrig :: Scope -> Int
scOrig (Scope o _) = o

scNew :: Scope -> Int
scNew (Scope _ n) = n

-- Anchor ownerOrig tokOrigCol tokNewCol isInlineLayout
-- Mid-line alignment anchors (let/where/do/of items, if, open delims, data =).
-- Kept alive as long as subsequent lines stay indented deeper than ownerOrig,
-- so `in if c then\n  body\n   else` never loses `if`'s anchor to `body`.
data Anchor = Anchor Int Int Int Bool

ancOwner :: Anchor -> Int
ancOwner (Anchor o _ _ _) = o

ancOrig :: Anchor -> Int
ancOrig (Anchor _ c _ _) = c

ancNew :: Anchor -> Int
ancNew (Anchor _ _ n _) = n

ancInline :: Anchor -> Bool
ancInline (Anchor _ _ _ b) = b

-- Pop scopes strictly greater than origCol, returning (minPoppedNew, remainingStack).
popScopesAbove :: Int -> [Scope] -> (Int, [Scope])
popScopesAbove targetOrig stk =
  let big = 1000000
      go [] minN = (minN, [Scope 0 0])
      go s@(top : rest) minN =
        if scOrig top > targetOrig
        then go rest (min minN (scNew top))
        else (minN, s)
  in go stk big

-- Expire anchors whose owner line is >= current line's origCol.
pruneAnchors :: Int -> [Anchor] -> [Anchor]
pruneAnchors origCol ancs = filter (\a -> ancOwner a < origCol) ancs

-- Find the most recent active anchor matching origCol.
lookupAnchor :: Int -> [Anchor] -> Maybe Int
lookupAnchor _ [] = Nothing
lookupAnchor origCol (a : rest) =
  if ancOrig a == origCol then Just (ancNew a)
  else lookupAnchor origCol rest

-- Deepest active inline layout anchor whose origCol is strictly less than targetOrig.
-- Any line with origCol > ancOrig is a continuation inside that inline layout block,
-- so its formatted indent must stay strictly deeper than ancNew to preserve the offside rule.
deepestInlineNewUnder :: Int -> [Anchor] -> Int
deepestInlineNewUnder _ [] = 0
deepestInlineNewUnder targetOrig (a : rest) =
  let r = deepestInlineNewUnder targetOrig rest
  in if ancInline a && ancOrig a < targetOrig then max (ancNew a) r else r

-- Resolve canonical new column for a line at origCol given (stack, anchors, pendingIndent, ind).
resolveIndent :: Int -> [Scope] -> [Anchor] -> Maybe (Int, Int) -> Int -> (Int, [Scope], [Anchor])
resolveIndent origCol stk ancs mPending ind =
  if origCol == 0 then (0, [Scope 0 0], [])
  else
    let ancs1 = pruneAnchors origCol ancs
        (minPopped, stk1) = popScopesAbove origCol stk
        top = case stk1 of { (s : _) -> s; [] -> Scope 0 0 }
    in case lookupAnchor origCol ancs1 of
      Just ancNewCol ->
        let stk2 = if scOrig top == origCol then Scope origCol ancNewCol : tail stk1
                   else Scope origCol ancNewCol : stk1
        in (ancNewCol, stk2, ancs1)
      Nothing ->
        if scOrig top == origCol then
          (scNew top, stk1, ancs1)
        else
          let inlBase = deepestInlineNewUnder origCol ancs1
              baseNew = max (scNew top) inlBase
              rawCand =
                case mPending of
                  Just (pOrig, pNew) | origCol > pOrig -> max pNew (baseNew + ind)
                  _ -> baseNew + ind
              -- Guarantee strict monotonicity when landing between outer and a popped inner scope.
              newCol =
                if minPopped < 1000000 && rawCand >= minPopped && minPopped - 1 > baseNew
                then minPopped - 1
                else rawCand
          in (newCol, Scope origCol newCol : stk1, ancs1)

-- Compute innermost active inline layout newCol (if any), for `let y = case x of` safety.
innermostInlineNew :: [Anchor] -> Int
innermostInlineNew [] = 0
innermostInlineNew (a : rest) =
  if ancInline a then ancNew a else innermostInlineNew rest

-- Count net unclosed parens on a line (for tracking multi-line module/import lists).
netParenDelta :: [Tok] -> Int
netParenDelta ts =
  let go [] d = d
      go (t : rest) d =
        if isOpenCh '(' t then go rest (d + 1)
        else if isCloseCh ')' t then go rest (d - 1)
        else go rest d
  in go ts 0

-- Check if line starts with `,`.
startsWithComma :: [RawLine] -> Bool
startsWithComma [] = False
startsWithComma (RLCode _ (Tok TKComma _ _ _ _ : _) _ : _) = True
startsWithComma _ = False

-- Does a code line end with a block-opening keyword or operator?
lineEndsWithBlockOpener :: [Tok] -> Bool
lineEndsWithBlockOpener [] = False
lineEndsWithBlockOpener toks =
  let lastT = last toks
      firstT = head toks
      txt = tokText lastT
      isOpenKw = isTokKind (tokKind lastT) TKVar &&
                 (strEq txt "do" || strEq txt "where" || strEq txt "of" ||
                  strEq txt "let" || strEq txt "in" || strEq txt "then" ||
                  strEq txt "else")
      isOpenSym = isSym "=" lastT || isSym "->" lastT || isSym "<-" lastT
      isHeaderNoBody =
        isTokKind (tokKind firstT) TKVar &&
        (strEq (tokText firstT) "data" || strEq (tokText firstT) "newtype" ||
         strEq (tokText firstT) "module" || strEq (tokText firstT) "class" ||
         strEq (tokText firstT) "instance") &&
        not (any (isSym "=") toks) && not (any (isVar "where") toks)
  in isOpenKw || isOpenSym || isHeaderNoBody

-- Collect mid-line alignment/layout anchors created by a formatted line.
-- `tokPos` maps each token to `(origTokCol, curNewCol + newTokOffset)`.
collectLineAnchors :: Int -> [Tok] -> [(Int, Int)] -> [Anchor] -> [Anchor]
collectLineAnchors lineOrig toks positions initAncs =
  let addAnc oC nC isInl ancs =
        if oC <= lineOrig then ancs
        else Anchor lineOrig oC nC isInl : ancs
      -- Find unclosed open delimiters on this line
      findUnclosedDelims ts ps =
        let go [] [] openStk = reverse openStk
            go (t : tr) (p : pr) openStk =
              if isTokKind (tokKind t) TKOpen then
                let mNextP = case pr of { (np : _) -> Just np; [] -> Nothing }
                in go tr pr ((p, mNextP) : openStk)
              else if isTokKind (tokKind t) TKClose then
                case openStk of
                  (_ : os) -> go tr pr os
                  [] -> go tr pr []
              else go tr pr openStk
            go _ _ openStk = reverse openStk
        in go ts ps []
      hasMatchingIn [] _ = False
      hasMatchingIn (t : rest) d =
        if isTokKind (tokKind t) TKOpen then hasMatchingIn rest (d + 1)
        else if isTokKind (tokKind t) TKClose then
          if d <= 0 then False else hasMatchingIn rest (d - 1)
        else if d == 0 && isVar "in" t then True
        else hasMatchingIn rest d
      hasMatchingElse [] _ = False
      hasMatchingElse (t : rest) d =
        if isTokKind (tokKind t) TKOpen then hasMatchingElse rest (d + 1)
        else if isTokKind (tokKind t) TKClose then
          if d <= 0 then False else hasMatchingElse rest (d - 1)
        else if d == 0 && isVar "else" t then True
        else hasMatchingElse rest d
      isDataLine =
        case toks of
          (t0 : _) -> isVar "data" t0 || isVar "newtype" t0
          [] -> False
      endsWithOpener = lineEndsWithBlockOpener toks
      walkKw [] [] ancs = ancs
      walkKw (t : tr) ((oC, nC) : pr) ancs =
        let ancs1 =
              if isVar "let" t && not (hasMatchingIn tr 0) then
                let a0 = addAnc oC nC False ancs
                in case (tr, pr) of
                  (nt : _, (noC, nnC) : _) | not (isOpenCh '{' nt) ->
                    addAnc noC nnC True a0
                  _ -> a0
              else if isVar "where" t || isVar "do" t || isVar "of" t then
                case (tr, pr) of
                  (nt : _, (noC, nnC) : _) | not (isOpenCh '{' nt) ->
                    addAnc noC nnC True ancs
                  _ -> ancs
              else if isVar "if" t && not (hasMatchingElse tr 0) then
                addAnc oC nC False ancs
              else if isSym "=" t then
                let a0 = if isDataLine && not (null tr) then addAnc oC nC False ancs else ancs
                in case (tr, pr) of
                  (nt : _, (noC, nnC) : _)
                    | not (isVar "let" nt || isVar "do" nt || isVar "case" nt || isVar "where" nt || isVar "of" nt) &&
                      not endsWithOpener ->
                    addAnc noC nnC False a0
                  _ -> a0
              else ancs
        in walkKw tr pr ancs1
      walkKw _ _ ancs = ancs
      unclosed = findUnclosedDelims toks positions
      applyDelims [] ancs = ancs
      applyDelims (((doC, dnC), mNextP) : ds) ancs =
        let a1 = addAnc doC dnC False ancs
            a2 = case mNextP of
              Just (noC, nnC) -> addAnc noC nnC False a1
              Nothing -> a1
        in applyDelims ds a2
  in walkKw toks positions (applyDelims unclosed initAncs)

-- Formatted line tagged with metadata for Pass 6 (blank-line normalization).
data FmtLine
  = FLBlank
  | FLCpp Str
  | FLVerbatim Str
  | FLComment Int Str
  | FLCode Int Str [Tok]

reindentAndFormat :: FmtConfig -> [RawLine] -> [FmtLine]
reindentAndFormat cfg rawLines =
  let ind = cfgIndent cfg
      go [] _ _ _ _ _ acc = reverse acc
      go (rl : rest) stk ancs mPend inModHdr expImpDepth acc =
        case rl of
          RLBlank ->
            go rest stk ancs mPend inModHdr expImpDepth (FLBlank : acc)
          RLCpp s ->
            go rest stk ancs mPend inModHdr expImpDepth (FLCpp s : acc)
          RLVerbatim s ->
            go rest stk ancs mPend inModHdr expImpDepth (FLVerbatim s : acc)
          RLRawComment s ->
            go rest stk ancs mPend inModHdr expImpDepth (FLVerbatim s : acc)
          RLComment origCol txt ->
            if origCol == 0 then
              go rest stk ancs mPend inModHdr expImpDepth (FLComment 0 txt : acc)
            else
              let (newCol, _, _) = resolveIndent origCol stk ancs mPend ind
              in go rest stk ancs mPend inModHdr expImpDepth (FLComment newCol (strAppend (spacesStr newCol) txt) : acc)
          RLCode origCol toks mTrail ->
            let (newCol, stk1, ancs1) = resolveIndent origCol stk ancs mPend ind
                isModStart = origCol == 0 &&
                             case toks of
                               (t : _) -> isVar "module" t
                               [] -> False
                isImpStart = origCol == 0 &&
                             case toks of
                               (t : _) -> isVar "import" t
                               [] -> False
                inExp = (inModHdr && origCol > 0) || expImpDepth > 0 || isModStart || isImpStart
                nxtComma = startsWithComma rest
                (bodyText, relPos) = formatLineToks toks inExp expImpDepth nxtComma
                absPos = map (\(o, off) -> (o, newCol + off)) relPos
                ancs2 = collectLineAnchors origCol toks absPos ancs1
                baseForPending = max newCol (innermostInlineNew ancs2)
                mPendNext =
                  if lineEndsWithBlockOpener toks
                  then Just (origCol, baseForPending + ind)
                  else Nothing
                inModHdr1 =
                  if isModStart then not (isModuleHeaderEnd toks)
                  else if isImpStart then True
                  else if origCol == 0 then False
                  else if inModHdr && isModuleHeaderEnd toks then False
                  else inModHdr
                expImpDepth1 =
                  if inExp then max 0 (expImpDepth + netParenDelta toks) else 0
                fullText =
                  case mTrail of
                    Nothing -> strAppend (spacesStr newCol) bodyText
                    Just cmt -> strConcat [spacesStr newCol, bodyText, "  ", cmt]
            in go rest stk1 ancs2 mPendNext inModHdr1 expImpDepth1 (FLCode newCol fullText toks : acc)
  in go rawLines [Scope 0 0] [] Nothing False 0 []

-- =========================================================================
-- Pass 6: Top-Level Spacing & Blank-Line Normalization
-- =========================================================================

data TopKind
  = TKNone
  | TKModule
  | TKImport
  | TKFixity
  | TKTypeAlias
  | TKForeign
  | TKDataDecl
  | TKClassInst
  | TKBinding Str
  | TKOther

classifyTopDecl :: [Tok] -> TopKind
classifyTopDecl [] = TKNone
classifyTopDecl (t0 : rest) =
  let s = tokText t0
      isInfixBindOp t =
        (isTokKind (tokKind t) TKSym && not (isSym "::" t || isSym "=" t || isSym "|" t || isSym "@" t || isSym "~" t)) ||
        isTokKind (tokKind t) TKBacktick
      findInfixOp [] _ = Nothing
      findInfixOp (t : ts) d =
        if isTokKind (tokKind t) TKOpen then findInfixOp ts (d + 1)
        else if isTokKind (tokKind t) TKClose then findInfixOp ts (max 0 (d - 1))
        else if d == 0 && (isSym "=" t || isSym "|" t || isSym "::" t) then Nothing
        else if d == 0 && isInfixBindOp t then Just (tokText t)
        else findInfixOp ts d
  in if isVar "module" t0 then TKModule
     else if isVar "import" t0 then TKImport
     else if isVar "infix" t0 || isVar "infixl" t0 || isVar "infixr" t0 then TKFixity
     else if isVar "type" t0 then TKTypeAlias
     else if isVar "foreign" t0 then TKForeign
     else if isVar "data" t0 || isVar "newtype" t0 then TKDataDecl
     else if isVar "class" t0 || isVar "instance" t0 || isVar "default" t0 then TKClassInst
     else if isOpenCh '(' t0 then
       -- Operator signature/definition: (+) :: ... or (++) a b = ...
       case rest of
         (op : cl : _) | isOpLike op && isCloseCh ')' cl -> TKBinding (tokText op)
         _ -> case findInfixOp rest 1 of
           Just op -> TKBinding op
           Nothing -> TKOther
     else
       case findInfixOp rest 0 of
         Just op -> TKBinding op
         Nothing ->
           if isTokKind (tokKind t0) TKVar then TKBinding s
           else TKOther

needsBlankBetween :: TopKind -> TopKind -> Bool
needsBlankBetween TKNone _ = False
needsBlankBetween _ TKNone = False
needsBlankBetween TKModule _ = True
needsBlankBetween TKImport TKImport = False
needsBlankBetween TKImport _ = True
needsBlankBetween TKFixity TKFixity = False
needsBlankBetween TKTypeAlias TKTypeAlias = False
needsBlankBetween TKForeign TKForeign = False
needsBlankBetween (TKBinding a) (TKBinding b) = not (strEq a b)
needsBlankBetween _ _ = True

-- Check if a line is the end of a module header (`where` at end of line).
isModuleHeaderEnd :: [Tok] -> Bool
isModuleHeaderEnd [] = False
isModuleHeaderEnd toks = isVar "where" (last toks)

normalizeBlankLines :: [FmtLine] -> [Str]
normalizeBlankLines fls =
  let  -- 1. Strip leading blanks
    dropLead (FLBlank : xs) = dropLead xs
    dropLead xs = xs
    -- 2. Walk lines emitting clean spacing
    go [] _ _ _ acc = acc
    go (fl : rest) lastTop lastWasBlank inModHdr acc =
      case fl of
        FLBlank ->
          if lastWasBlank then go rest lastTop True inModHdr acc
          else go rest lastTop True inModHdr ("" : acc)
        FLCpp s ->
          go rest TKNone False inModHdr (s : acc)
        FLVerbatim s ->
          go rest lastTop False inModHdr (s : acc)
        FLComment 0 s ->
          -- Insert blank line after module/import block before top-level comment if missing
          let addBlank = not lastWasBlank &&
                         not (null acc) &&
                         not inModHdr &&
                         (case lastTop of { TKModule -> True; TKImport -> True; _ -> False })
              acc1 = if addBlank then s : "" : acc else s : acc
          in go rest TKNone False inModHdr acc1
        FLComment _ s ->
          go rest lastTop False inModHdr (s : acc)
        FLCode 0 txt toks ->
          let curTop = classifyTopDecl toks
              addBlank = not lastWasBlank &&
                         not (null acc) &&
                         not inModHdr &&
                         needsBlankBetween lastTop curTop
              acc1 = if addBlank then txt : "" : acc else txt : acc
              inModHdr1 =
                case curTop of
                  TKModule -> not (isModuleHeaderEnd toks)
                  _ -> False
              lastTop1 =
                case curTop of
                  TKModule -> if isModuleHeaderEnd toks then TKModule else TKNone
                  _ -> curTop
          in go rest lastTop1 False inModHdr1 acc1
        FLCode _ txt toks ->
          let inModHdr1 = if inModHdr && isModuleHeaderEnd toks then False else inModHdr
              lastTop1 = if inModHdr && isModuleHeaderEnd toks then TKModule else lastTop
          in go rest lastTop1 False inModHdr1 (txt : acc)
    revOut = go (dropLead fls) TKNone False False []
    -- 3. Strip trailing blank lines
    dropTrail ("" : xs) = dropTrail xs
    dropTrail xs = xs
  in reverse (dropTrail revOut)

-- =========================================================================
-- Public API: formatSource & unifiedDiff
-- =========================================================================

formatSource :: FmtConfig -> Str -> Either Str Str
formatSource cfg src =
  if strNull src then Right ""
  else
    let rawStrs = splitLinesCrLf src
    in case lexLines rawStrs of
      Left err -> Left err
      Right rls ->
        let rls1 = reflowLines cfg rls
            rls2 = sortImportsPass (cfgSortImports cfg) rls1
            fls = reindentAndFormat cfg rls2
            outLines = normalizeBlankLines fls
        in if null outLines then Right ""
           else Right (strAppend (strJoin "\n" outLines) "\n")

-- Simple readable line-by-line diff for `--diff` mode.
unifiedDiff :: Str -> Str -> Str -> Str
unifiedDiff path orig formatted =
  let lsA = splitLinesCrLf orig
      lsB = splitLinesCrLf formatted
      header = strConcat ["--- ", path, "\n+++ ", path, " (formatted)\n"]
      go _ [] [] acc = reverse acc
      go ln (a : as) [] acc =
        go (ln + 1) as [] (strConcat ["-", showInt ln, ": ", a] : acc)
      go ln [] (b : bs) acc =
        go (ln + 1) [] bs (strConcat ["+", showInt ln, ": ", b] : acc)
      go ln (a : as) (b : bs) acc =
        if strEq a b then go (ln + 1) as bs acc
        else
          let minusL = strConcat ["- ", showInt ln, " | ", a]
              plusL = strConcat ["+ ", showInt ln, " | ", b]
          in go (ln + 1) as bs (plusL : minusL : acc)
      hunks = go 1 lsA lsB []
  in if null hunks then ""
     else strConcat [header, strJoin "\n" hunks, "\n"]
