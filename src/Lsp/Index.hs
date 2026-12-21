module Lsp.Index
  ( LspPos(..)
  , LspRange(..)
  , LspDiag(..)
  , STKind(..)
  , SpanTok(..)
  , ImpEntry(..)
  , SymInfo(..)
  , FileIndex(..)
  , skModule
  , skClass
  , skMethod
  , skField
  , skConstructor
  , skInterface
  , skFunction
  , skStruct
  , stKind
  , stText
  , stQual
  , stBase
  , stLine
  , stStart
  , stEnd
  , stRange
  , stBaseRange
  , isSTKind
  , indexFile
  , posLe
  , rangeContainsPos
  , tokenAtPos
  , linePrefixAtPos
  , flattenSymbols
  , findEnclosingFunc
  , splitLinesRaw
  , utf16StrLen
  , applyIncrementalEdit
  ) where

import Fhs.Util (strStartsWith, strEndsWith, strTake, strDrop, strJoin, strIndexOf, decodeUtf8At)

-- =========================================================================
-- Core LSP Data Types (0-based line, 0-based UTF-16 character column)
-- =========================================================================

-- LspPos line0 charUtf16
data LspPos = LspPos Int Int

-- LspRange startPos endPos
data LspRange = LspRange LspPos LspPos

-- LspDiag range severity (1=Error, 2=Warning) message
data LspDiag = LspDiag LspRange Int Str

-- LSP SymbolKind constants
skModule :: Int
skModule = 2

skClass :: Int
skClass = 5

skMethod :: Int
skMethod = 6

skField :: Int
skField = 8

skConstructor :: Int
skConstructor = 9

skInterface :: Int
skInterface = 11

skFunction :: Int
skFunction = 12

skStruct :: Int
skStruct = 23

data STKind
  = STVar
  | STCon
  | STQVar
  | STQCon
  | STQSym
  | STSym
  | STLit
  | STOpen
  | STClose
  | STComma
  | STSemi
  | STBacktick

-- SpanTok kind text qualPart basePart line0 startUtf16 endUtf16
data SpanTok = SpanTok STKind Str Str Str Int Int Int

stKind :: SpanTok -> STKind
stKind (SpanTok k _ _ _ _ _ _) = k

stText :: SpanTok -> Str
stText (SpanTok _ t _ _ _ _ _) = t

stQual :: SpanTok -> Str
stQual (SpanTok _ _ q _ _ _ _) = q

stBase :: SpanTok -> Str
stBase (SpanTok _ _ _ b _ _ _) = b

stLine :: SpanTok -> Int
stLine (SpanTok _ _ _ _ l _ _) = l

stStart :: SpanTok -> Int
stStart (SpanTok _ _ _ _ _ s _) = s

stEnd :: SpanTok -> Int
stEnd (SpanTok _ _ _ _ _ _ e) = e

stRange :: SpanTok -> LspRange
stRange (SpanTok _ _ _ _ l s e) = LspRange (LspPos l s) (LspPos l e)

-- Range covering only the unqualified base name (for rename on M.foo -> M.bar)
stBaseRange :: SpanTok -> LspRange
stBaseRange (SpanTok STBacktick _ q b l s e) =
  let bLen = utf16StrLen b
      -- Backtick ends with '`', so base ends at e - 1
      bEnd = max s (e - 1)
      bStart = if strNull q then min bEnd (s + 1) else max (s + 1) (bEnd - bLen)
  in LspRange (LspPos l bStart) (LspPos l bEnd)
stBaseRange (SpanTok _ _ q b l s e) =
  if strNull q then LspRange (LspPos l s) (LspPos l e)
  else
    let bLen = utf16StrLen b
        bStart = max s (e - bLen)
    in LspRange (LspPos l bStart) (LspPos l e)

isSTKind :: STKind -> STKind -> Bool
isSTKind STVar STVar = True
isSTKind STCon STCon = True
isSTKind STQVar STQVar = True
isSTKind STQCon STQCon = True
isSTKind STQSym STQSym = True
isSTKind STSym STSym = True
isSTKind STLit STLit = True
isSTKind STOpen STOpen = True
isSTKind STClose STClose = True
isSTKind STComma STComma = True
isSTKind STSemi STSemi = True
isSTKind STBacktick STBacktick = True
isSTKind _ _ = False

-- ImpEntry modName isQualified alias isHiding mOnlyItems modNameRange
data ImpEntry = ImpEntry Str Bool Str Bool (Maybe [Str]) LspRange

-- SymInfo name detail doc kind fullRange selRange children
data SymInfo = SymInfo Str Str Str Int LspRange LspRange [SymInfo]

-- FileIndex uri path modName text lineCount lineUtf16Lens exports imports symbols tokens diags
data FileIndex = FileIndex Str Str Str Str Int [Int] (Maybe [Str]) [ImpEntry] [SymInfo] [SpanTok] [LspDiag]

-- =========================================================================
-- UTF-16 & Position Utilities
-- =========================================================================

posLe :: LspPos -> LspPos -> Bool
posLe (LspPos l1 c1) (LspPos l2 c2) =
  l1 < l2 || (l1 == l2 && c1 <= c2)

rangeContainsPos :: LspRange -> LspPos -> Bool
rangeContainsPos (LspRange s e) p = posLe s p && posLe p e

clampRangeInside :: LspRange -> LspRange -> LspRange
clampRangeInside outer@(LspRange oS oE) inner@(LspRange iS iE) =
  if posLe oS iS && posLe iE oE && posLe iS iE then inner
  else outer

utf16StrLen :: Str -> Int
utf16StrLen s =
  let n = strLen s
      go i acc =
        if i >= n then acc
        else if ord (strAt s i) < 128 then go (i + 1) (acc + 1)
        else case decodeUtf8At s n i of
          (cp, j) -> go j (acc + (if cp >= 0x10000 then 2 else 1))
  in go 0 0

utf16SliceLen :: Str -> Int -> Int -> Int
utf16SliceLen s a b =
  let go i acc =
        if i >= b then acc
        else if ord (strAt s i) < 128 then go (i + 1) (acc + 1)
        else case decodeUtf8At s b i of
          (cp, j) -> go j (acc + (if cp >= 0x10000 then 2 else 1))
  in go a 0

utf16ColToByteOff :: Str -> Int -> Int
utf16ColToByteOff s targetCol =
  let n = strLen s
      go i u =
        if i >= n || u >= targetCol then i
        else if ord (strAt s i) < 128 then go (i + 1) (u + 1)
        else case decodeUtf8At s n i of
          (cp, j) -> go j (u + (if cp >= 0x10000 then 2 else 1))
  in go 0 0

splitLinesRaw :: Str -> [Str]
splitLinesRaw s =
  let n = strLen s
      go i start acc =
        if i >= n then reverse (strSlice s start (n - start) : acc)
        else
          let c = strAt s i
          in if c == '\n' then
            go (i + 1) (i + 1) (strSlice s start (i - start) : acc)
             else if c == '\r' then
               let nextI = if i + 1 < n && strAt s (i + 1) == '\n' then i + 2 else i + 1
               in go nextI nextI (strSlice s start (i - start) : acc)
             else go (i + 1) start acc
  in if n == 0 then [""] else go 0 0 []

-- Apply an incremental LSP range edit cleanly (if a client sends incremental change).
applyIncrementalEdit :: Str -> LspRange -> Str -> Str
applyIncrementalEdit text (LspRange (LspPos sL sC) (LspPos eL eC)) newText =
  let ls = splitLinesRaw text
      lineByteStart targetL =
        let go _ _ [] = strLen text
            go ln off (l : rest) =
              if ln >= targetL then off + utf16ColToByteOff l (if ln == sL then sC else eC)
              else go (ln + 1) (off + strLen l + 1) rest
        in go 0 0 ls
      posToOff tL tC =
        let go _ off [] = off
            go ln off (l : rest) =
              if ln >= tL then off + utf16ColToByteOff l tC
              else go (ln + 1) (off + strLen l + 1) rest
        in go 0 0 ls
      _ = lineByteStart 0
      a = min (strLen text) (posToOff sL sC)
      b = max a (min (strLen text) (posToOff eL eC))
  in strConcat [strTake a text, newText, strDrop b text]

-- =========================================================================
-- Character Classification (matching FastHs)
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

isKeyword :: Str -> Bool
isKeyword s =
  strEq s "case" || strEq s "class" || strEq s "data" || strEq s "default" ||
  strEq s "deriving" || strEq s "do" || strEq s "else" || strEq s "foreign" ||
  strEq s "if" || strEq s "import" || strEq s "in" || strEq s "infix" ||
  strEq s "infixl" || strEq s "infixr" || strEq s "instance" || strEq s "let" ||
  strEq s "module" || strEq s "newtype" || strEq s "of" || strEq s "then" ||
  strEq s "type" || strEq s "where" || strEq s "_primitive"

trimStr :: Str -> Str
trimStr s =
  let n = strLen s
      skipL i = if i < n && (strAt s i == ' ' || strAt s i == '\t' || strAt s i == '\r') then skipL (i + 1) else i
      skipR i = if i > 0 && (strAt s (i - 1) == ' ' || strAt s (i - 1) == '\t' || strAt s (i - 1) == '\r') then skipR (i - 1) else i
      a = skipL 0
      b = skipR n
  in if a >= b then "" else strSlice s a (b - a)

allDashes :: Str -> Bool
allDashes s =
  let n = strLen s
      go i = if i >= n then True else if strAt s i == '-' then go (i + 1) else False
  in n >= 2 && go 0

isCppLine :: Str -> Bool
isCppLine line =
  let n = strLen line
  in if n == 0 || strAt line 0 /= '#' then False
     else
       let skipSp i = if i < n && (strAt line i == ' ' || strAt line i == '\t') then skipSp (i + 1) else i
           a = skipSp 1
           scanW i = if i < n && isAlphaNum (strAt line i) then scanW (i + 1) else i
           w = strSlice line a (scanW a - a)
       in strEq w "if" || strEq w "ifdef" || strEq w "ifndef" || strEq w "else" ||
         strEq w "elif" || strEq w "endif" || strEq w "define" || strEq w "undef" ||
         strEq w "include" || strEq w "pragma" || strEq w "error" || strEq w "warning" ||
         strEq w "line"

-- =========================================================================
-- Total Fault-Tolerant Lexer + Bracket Balance Checker
-- =========================================================================

-- ParsedLine line0 visualIndent commentTextMaybe tokens
data ParsedLine = ParsedLine Int Int (Maybe Str) [SpanTok]

data LexMode
  = LMNormal
  | LMBlock Int Int Int  -- depth, startLine0, startCol
  | LMStringGap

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

scanBlockOnLine :: Str -> Int -> Int -> Int -> (Int, Int)
scanBlockOnLine s n i d =
  if i >= n || d <= 0 then (i, d)
  else if i + 1 < n && strAt s i == '{' && strAt s (i + 1) == '-' then scanBlockOnLine s n (i + 2) (d + 1)
  else if i + 1 < n && strAt s i == '-' && strAt s (i + 1) == '}' then scanBlockOnLine s n (i + 2) (d - 1)
  else scanBlockOnLine s n (i + 1) d

scanNumberEnd :: Str -> Int -> Int -> Int
scanNumberEnd s n i =
  if i + 1 < n && strAt s i == '0' && (strAt s (i + 1) == 'x' || strAt s (i + 1) == 'X') then
    let go j = if j < n && (isHexDigit (strAt s j) || strAt s j == '_') then go (j + 1) else j
    in go (i + 2)
  else if i + 1 < n && strAt s i == '0' && (strAt s (i + 1) == 'o' || strAt s (i + 1) == 'O') then
    let go j = if j < n && ((strAt s j >= '0' && strAt s j <= '7') || strAt s j == '_') then go (j + 1) else j
    in go (i + 2)
  else if i + 1 < n && strAt s i == '0' && (strAt s (i + 1) == 'b' || strAt s (i + 1) == 'B') then
    let go j = if j < n && (strAt s j == '0' || strAt s j == '1' || strAt s j == '_') then go (j + 1) else j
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

-- Scan qualified Con/Var/Sym, returning (kind, qual, base, endIdx).
scanQualTok :: Str -> Int -> Int -> Str -> (STKind, Str, Str, Int)
scanQualTok s n i modPfx =
  let j = scanIdentEnd s n i
      seg = strSlice s i (j - i)
      fullMod = if strNull modPfx then seg else strConcat [modPfx, ".", seg]
  in if j + 1 < n && strAt s j == '.' then
    let nxt = strAt s (j + 1)
    in if isUpper nxt then scanQualTok s n (j + 1) fullMod
       else if isIdStart nxt then
         let k = scanIdentEnd s n (j + 1)
             nm = strSlice s (j + 1) (k - (j + 1))
         in if isKeyword nm
            then (if strNull modPfx then STCon else STQCon, modPfx, seg, j)
            else (STQVar, fullMod, nm, k)
       else if isSymChar nxt then
         let k = scanSymEnd s n (j + 1)
             sym = strSlice s (j + 1) (k - (j + 1))
         in if strEq sym "." && strNull modPfx
            then (STCon, "", seg, j)
            else (STQSym, fullMod, sym, k)
       else if ord nxt >= 128 then
         case decodeUtf8At s n (j + 1) of
           (cp, j2) ->
             if isUniUpper cp then scanQualTok s n (j + 1) fullMod
             else if isUniLower cp then
               let k = scanIdentEnd s n j2
               in (STQVar, fullMod, strSlice s (j + 1) (k - (j + 1)), k)
             else if isUniSym cp then
               let k = scanSymEnd s n j2
               in (STQSym, fullMod, strSlice s (j + 1) (k - (j + 1)), k)
             else (if strNull modPfx then STCon else STQCon, modPfx, seg, j)
       else (if strNull modPfx then STCon else STQCon, modPfx, seg, j)
     else (if strNull modPfx then STCon else STQCon, modPfx, seg, j)

-- Split "M.foo" into ("M", "foo"), or "foo" into ("", "foo") for backtick ops.
splitQualStr :: Str -> (Str, Str)
splitQualStr s =
  let n = strLen s
      findLastDot i = if i < 0 then -1 else if strAt s i == '.' then i else findLastDot (i - 1)
      d = findLastDot (n - 1)
  in if d <= 0 || d + 1 >= n then ("", s)
     else (strTake d s, strDrop (d + 1) s)

scanStringOnLine :: Str -> Int -> Int -> (Int, Int)
-- Returns (endIdx, status): status 0=closed, 1=gapOpen, 2=unclosed
scanStringOnLine s n i =
  if i >= n then (n, 2)
  else
    let c = strAt s i
    in if c == '"' then (i + 1, 0)
       else if c == '\\' then
         if i + 1 >= n then (n, 1)
         else
           let nxt = strAt s (i + 1)
           in if nxt == ' ' || nxt == '\t' || nxt == '\r' then
             let skipG j =
                   if j >= n then (n, 1)
                   else let ch = strAt s j
                        in if ch == ' ' || ch == '\t' || ch == '\r' then skipG (j + 1)
                           else if ch == '\\' then scanStringOnLine s n (j + 1)
                           else (j, 2)
             in skipG (i + 1)
              else if nxt == '^' && i + 2 < n then scanStringOnLine s n (i + 3)
              else scanStringOnLine s n (i + 2)
       else scanStringOnLine s n (i + 1)

scanCharOnLine :: Str -> Int -> Int -> (Int, Bool)
scanCharOnLine s n i =
  if i >= n then (n, False)
  else
    let c = strAt s i
    in if c == '\\' then
      let goEsc j =
            if j >= n then (n, False)
            else if strAt s j == '\'' then (j + 1, True)
            else goEsc (j + 1)
      in if i + 1 >= n then (n, False)
         else if strAt s (i + 1) == '\'' && i + 2 < n && strAt s (i + 2) == '\'' then (i + 3, True)
         else if strAt s (i + 1) == '\\' && i + 2 < n && strAt s (i + 2) == '\'' then (i + 3, True)
         else if strAt s (i + 1) == '^' && i + 3 < n && strAt s (i + 3) == '\'' then (i + 4, True)
         else goEsc (i + 2)
       else if ord c >= 128 then
         case decodeUtf8At s n i of
           (_, j) -> if j < n && strAt s j == '\'' then (j + 1, True) else (j, False)
       else if i + 1 < n && strAt s (i + 1) == '\'' then (i + 2, True)
       else (i + 1, False)

lexSingleLine :: Int -> Str -> LexMode -> (ParsedLine, LexMode, [LspDiag])
lexSingleLine line0 s mode =
  let n = strLen s
  in case mode of
    LMBlock d sL sC ->
      let (j, d1) = scanBlockOnLine s n 0 d
      in if d1 > 0 then (ParsedLine line0 0 Nothing [], LMBlock d1 sL sC, [])
         else if j >= n then (ParsedLine line0 0 Nothing [], LMNormal, [])
         else
           -- Resume normal lexing after closing -}
           let (ParsedLine _ _ mC toks, m2, ds) = lexFrom line0 s n j (utf16SliceLen s 0 j) 0 [] []
           in (ParsedLine line0 0 mC toks, m2, ds)
    LMStringGap ->
      let skipWs i = if i < n && (strAt s i == ' ' || strAt s i == '\t' || strAt s i == '\r') then skipWs (i + 1) else i
          a = skipWs 0
      in if a >= n then (ParsedLine line0 0 Nothing [], LMStringGap, [])
         else if strAt s a == '\\' then
           case scanStringOnLine s n (a + 1) of
             (j, 0) ->
               let (ParsedLine _ _ mC toks, m2, ds) = lexFrom line0 s n j (utf16SliceLen s 0 j) 0 [] []
               in (ParsedLine line0 0 mC toks, m2, ds)
             (_, 1) -> (ParsedLine line0 0 Nothing [], LMStringGap, [])
             (_, _) -> (ParsedLine line0 0 Nothing [], LMNormal,
                        [LspDiag (LspRange (LspPos line0 a) (LspPos line0 (utf16StrLen s))) 1 "unclosed string literal"])
         else (ParsedLine line0 0 Nothing [], LMNormal, [])
    LMNormal ->
      if isCppLine s then (ParsedLine line0 0 Nothing [], LMNormal, [])
      else
        let scanLead i col vis =
              if i >= n then (i, col, vis)
              else let c = strAt s i
                   in if c == ' ' then scanLead (i + 1) (col + 1) (vis + 1)
                      else if c == '\t' then scanLead (i + 1) (col + 1) (((vis `quot` 8) + 1) * 8)
                      else (i, col, vis)
            (i0, u0, vis0) = scanLead 0 0 0
        in if i0 >= n then (ParsedLine line0 0 Nothing [], LMNormal, [])
           else lexFrom line0 s n i0 u0 vis0 [] []

lexFrom :: Int -> Str -> Int -> Int -> Int -> Int -> [SpanTok] -> [LspDiag] -> (ParsedLine, LexMode, [LspDiag])
lexFrom line0 s n i u vis0 accToks accDiags =
  if i >= n then (ParsedLine line0 vis0 Nothing (reverse accToks), LMNormal, reverse accDiags)
  else
    let c = strAt s i
    in if c == ' ' || c == '\t' || c == '\r' then
      lexFrom line0 s n (i + 1) (u + 1) vis0 accToks accDiags
       else if c == '{' && i + 1 < n && strAt s (i + 1) == '-' then
         let (j, d1) = scanBlockOnLine s n (i + 2) 1
             uEnd = u + utf16SliceLen s i j
         in if d1 > 0 then
           (ParsedLine line0 vis0 Nothing (reverse accToks), LMBlock d1 line0 u, reverse accDiags)
            else lexFrom line0 s n j uEnd vis0 accToks accDiags
       else if c == '-' && i + 1 < n && strAt s (i + 1) == '-' then
         let j = scanSymEnd s n i
             sym = strSlice s i (j - i)
         in if allDashes sym then
           let cmtBody = trimStr (strDrop j s)
               mCmt = if null accToks then Just cmtBody else Nothing
           in (ParsedLine line0 vis0 mCmt (reverse accToks), LMNormal, reverse accDiags)
            else
              let uEnd = u + utf16SliceLen s i j
                  tok = SpanTok STSym sym "" sym line0 u uEnd
              in lexFrom line0 s n j uEnd vis0 (tok : accToks) accDiags
       else if c == '(' || c == '[' || c == '{' then
         let t = strSlice s i 1
             tok = SpanTok STOpen t "" t line0 u (u + 1)
         in lexFrom line0 s n (i + 1) (u + 1) vis0 (tok : accToks) accDiags
       else if c == ')' || c == ']' || c == '}' then
         let t = strSlice s i 1
             tok = SpanTok STClose t "" t line0 u (u + 1)
         in lexFrom line0 s n (i + 1) (u + 1) vis0 (tok : accToks) accDiags
       else if c == ',' then
         let tok = SpanTok STComma "," "" "," line0 u (u + 1)
         in lexFrom line0 s n (i + 1) (u + 1) vis0 (tok : accToks) accDiags
       else if c == ';' then
         let tok = SpanTok STSemi ";" "" ";" line0 u (u + 1)
         in lexFrom line0 s n (i + 1) (u + 1) vis0 (tok : accToks) accDiags
       else if c == '`' then
         let scanBt j = if j >= n then -1 else if strAt s j == '`' then j else scanBt (j + 1)
             endBt = scanBt (i + 1)
         in if endBt > i + 1 then
           let inner = trimStr (strSlice s (i + 1) (endBt - i - 1))
               (q, b) = splitQualStr inner
               txt = strSlice s i (endBt + 1 - i)
               uEnd = u + utf16SliceLen s i (endBt + 1)
               tok = SpanTok STBacktick txt q b line0 u uEnd
           in lexFrom line0 s n (endBt + 1) uEnd vis0 (tok : accToks) accDiags
            else
              let tok = SpanTok STSym "`" "" "`" line0 u (u + 1)
              in lexFrom line0 s n (i + 1) (u + 1) vis0 (tok : accToks) accDiags
       else if c == '"' then
         case scanStringOnLine s n (i + 1) of
           (j, 0) ->
             let txt = strSlice s i (j - i)
                 uEnd = u + utf16SliceLen s i j
                 tok = SpanTok STLit txt "" txt line0 u uEnd
             in lexFrom line0 s n j uEnd vis0 (tok : accToks) accDiags
           (j, 1) ->
             let txt = strSlice s i (j - i)
                 uEnd = u + utf16SliceLen s i j
                 tok = SpanTok STLit txt "" txt line0 u uEnd
             in (ParsedLine line0 vis0 Nothing (reverse (tok : accToks)), LMStringGap, reverse accDiags)
           (j, _) ->
             let uEnd = u + utf16SliceLen s i j
                 diag = LspDiag (LspRange (LspPos line0 u) (LspPos line0 uEnd)) 1 "unclosed string literal"
             in (ParsedLine line0 vis0 Nothing (reverse accToks), LMNormal, reverse (diag : accDiags))
       else if c == '\'' then
         case scanCharOnLine s n (i + 1) of
           (j, True) ->
             let txt = strSlice s i (j - i)
                 uEnd = u + utf16SliceLen s i j
                 tok = SpanTok STLit txt "" txt line0 u uEnd
             in lexFrom line0 s n j uEnd vis0 (tok : accToks) accDiags
           (j, False) ->
             let uEnd = u + utf16SliceLen s i j
                 diag = LspDiag (LspRange (LspPos line0 u) (LspPos line0 uEnd)) 1 "unclosed char literal"
             in lexFrom line0 s n j uEnd vis0 accToks (diag : accDiags)
       else if isDigit c then
         let j = scanNumberEnd s n i
             txt = strSlice s i (j - i)
             uEnd = u + (j - i)
             tok = SpanTok STLit txt "" txt line0 u uEnd
         in lexFrom line0 s n j uEnd vis0 (tok : accToks) accDiags
       else if isUpper c then
         case scanQualTok s n i "" of
           (k, q, b, j) ->
             let txt = strSlice s i (j - i)
                 uEnd = u + utf16SliceLen s i j
                 tok = SpanTok k txt q b line0 u uEnd
             in lexFrom line0 s n j uEnd vis0 (tok : accToks) accDiags
       else if isIdStart c then
         let j = scanIdentEnd s n (i + 1)
             txt = strSlice s i (j - i)
             uEnd = u + utf16SliceLen s i j
             tok = SpanTok STVar txt "" txt line0 u uEnd
         in lexFrom line0 s n j uEnd vis0 (tok : accToks) accDiags
       else if isSymChar c then
         let j = scanSymEnd s n (i + 1)
             txt = strSlice s i (j - i)
             uEnd = u + utf16SliceLen s i j
             tok = SpanTok STSym txt "" txt line0 u uEnd
         in lexFrom line0 s n j uEnd vis0 (tok : accToks) accDiags
       else if ord c >= 128 then
         case decodeUtf8At s n i of
           (cp, j1) ->
             let du = if cp >= 0x10000 then 2 else 1
             in if isUniSpace cp then lexFrom line0 s n j1 (u + du) vis0 accToks accDiags
                else if isUniUpper cp then
                  case scanQualTok s n i "" of
                    (k, q, b, j) ->
                      let txt = strSlice s i (j - i)
                          uEnd = u + utf16SliceLen s i j
                          tok = SpanTok k txt q b line0 u uEnd
                      in lexFrom line0 s n j uEnd vis0 (tok : accToks) accDiags
                else if isUniLower cp then
                  let j = scanIdentEnd s n j1
                      txt = strSlice s i (j - i)
                      uEnd = u + utf16SliceLen s i j
                      tok = SpanTok STVar txt "" txt line0 u uEnd
                  in lexFrom line0 s n j uEnd vis0 (tok : accToks) accDiags
                else if isUniSym cp then
                  let j = scanSymEnd s n j1
                      txt = strSlice s i (j - i)
                      uEnd = u + utf16SliceLen s i j
                      tok = SpanTok STSym txt "" txt line0 u uEnd
                  in lexFrom line0 s n j uEnd vis0 (tok : accToks) accDiags
                else lexFrom line0 s n j1 (u + du) vis0 accToks accDiags
       else lexFrom line0 s n (i + 1) (u + 1) vis0 accToks accDiags

lexAllLines :: [Str] -> ([ParsedLine], [LspDiag])
lexAllLines ls =
  let go _ [] LMNormal accP accD = (reverse accP, reverse accD)
      go _ [] (LMBlock _ sL sC) accP accD =
        let diag = LspDiag (LspRange (LspPos sL sC) (LspPos sL (sC + 2))) 1 "unclosed block comment '{-'"
        in (reverse accP, reverse (diag : accD))
      go _ [] LMStringGap accP accD = (reverse accP, reverse accD)
      go ln (l : rest) mode accP accD =
        case lexSingleLine ln l mode of
          (pl, mode1, ds) -> go (ln + 1) rest mode1 (pl : accP) (reverse ds ++ accD)
  in go 0 ls LMNormal [] []

matchingClose :: Str -> Str
matchingClose o =
  if strEq o "(" then ")"
  else if strEq o "[" then "]"
  else "}"

checkBrackets :: [SpanTok] -> [LspDiag]
checkBrackets toks =
  let go [] stk acc =
        let unclosed = map (\(o, l, s, e) ->
              LspDiag (LspRange (LspPos l s) (LspPos l e)) 1
                (strConcat ["unclosed '", o, "'"])) stk
        in reverse acc ++ reverse unclosed
      go (t : rest) stk acc =
        case stKind t of
          STOpen -> go rest ((stText t, stLine t, stStart t, stEnd t) : stk) acc
          STClose ->
            let cl = stText t
            in case stk of
              [] ->
                let d = LspDiag (stRange t) 1 (strConcat ["unexpected closing '", cl, "'"])
                in go rest [] (d : acc)
              ((o, _, _, _) : stk1) ->
                if strEq (matchingClose o) cl then go rest stk1 acc
                else
                  let d = LspDiag (stRange t) 1
                        (strConcat ["mismatched delimiter '", cl, "', expected '", matchingClose o, "'"])
                  in go rest stk1 (d : acc)
          _ -> go rest stk acc
  in go toks [] []

-- =========================================================================
-- Structural Declaration & Symbol Extraction (Fault-Tolerant)
-- =========================================================================

isVarTok :: Str -> SpanTok -> Bool
isVarTok s (SpanTok STVar t _ _ _ _ _) = strEq s t
isVarTok _ _ = False

isSymTok :: Str -> SpanTok -> Bool
isSymTok s (SpanTok STSym t _ _ _ _ _) = strEq s t
isSymTok _ _ = False

isOpenTok :: Str -> SpanTok -> Bool
isOpenTok s (SpanTok STOpen t _ _ _ _ _) = strEq s t
isOpenTok _ _ = False

isCloseTok :: Str -> SpanTok -> Bool
isCloseTok s (SpanTok STClose t _ _ _ _ _) = strEq s t
isCloseTok _ _ = False

isOpTok :: SpanTok -> Bool
isOpTok t = isSTKind (stKind t) STSym || isSTKind (stKind t) STQSym || isSTKind (stKind t) STBacktick

toksToSummary :: [SpanTok] -> Str
toksToSummary ts =
  let go [] acc = strJoin " " (reverse acc)
      go (t : rest) acc = go rest (stText t : acc)
  in go ts []

blockEndPos :: [ParsedLine] -> LspPos
blockEndPos pls =
  let go [] best = best
      go (ParsedLine ln _ _ toks : rest) best =
        case toks of
          [] -> go rest best
          _ ->
            let lt = last toks
            in go rest (LspPos ln (stEnd lt))
  in go pls (LspPos 0 0)

blockStartPos :: [ParsedLine] -> LspPos
blockStartPos [] = LspPos 0 0
blockStartPos (ParsedLine ln _ _ toks : _) =
  case toks of
    (t : _) -> LspPos ln (stStart t)
    [] -> LspPos ln 0

blockRange :: [ParsedLine] -> LspRange
blockRange pls = LspRange (blockStartPos pls) (blockEndPos pls)

-- Group top-level blocks: each starts at a line with visualIndent == 0 and non-empty tokens,
-- collecting its immediately preceding standalone comment block and all indented continuation lines.
-- TopBlock docComment lines
data TopBlock = TopBlock Str [ParsedLine]

groupTopBlocks :: [ParsedLine] -> [TopBlock]
groupTopBlocks pls =
  let flushDoc docRev = strJoin "\n" (reverse docRev)
      go [] _ curBlock curDoc acc =
        let acc1 = if null curBlock then acc else TopBlock curDoc (reverse curBlock) : acc
        in reverse acc1
      go (pl@(ParsedLine _ vis mCmt toks) : rest) pendDoc curBlock curDoc acc =
        case toks of
          [] ->
            case mCmt of
              Just cmt | vis == 0 ->
                if null curBlock then go rest (cmt : pendDoc) [] "" acc
                else
                  let acc1 = TopBlock curDoc (reverse curBlock) : acc
                  in go rest [cmt] [] "" acc1
              _ ->
                -- Blank line or indented comment
                if null curBlock then go rest [] [] "" acc
                else
                  -- Blank line resets pending doc if we're between blocks, or stays inside block until next col-0 code
                  go rest [] (pl : curBlock) curDoc acc
          _ ->
            if vis == 0 then
              let acc1 = if null curBlock then acc else TopBlock curDoc (reverse curBlock) : acc
                  docStr = flushDoc pendDoc
              in go rest [] [pl] docStr acc1
            else
              go rest [] (pl : curBlock) curDoc acc
  in go pls [] [] "" []

-- Trim trailing blank ParsedLines from a TopBlock so range ends at the exact last code line.
trimTrailingBlanks :: [ParsedLine] -> [ParsedLine]
trimTrailingBlanks pls =
  let dropB [] = []
      dropB (ParsedLine _ _ _ [] : xs) = dropB xs
      dropB xs = xs
  in reverse (dropB (reverse pls))

-- Parse `module Foo.Bar (a, B(..), module C) where`
parseModuleHeader :: [SpanTok] -> (Str, Maybe [Str])
parseModuleHeader toks =
  case toks of
    (t0 : t1 : rest) | isVarTok "module" t0 && (isSTKind (stKind t1) STCon || isSTKind (stKind t1) STQCon) ->
      let modName = stText t1
          exps =
            case rest of
              (o : rs) | isOpenTok "(" o -> Just (extractExportNames rs 1 [])
              _ -> Nothing
      in (modName, exps)
    _ -> ("Main", Nothing)

extractExportNames :: [SpanTok] -> Int -> [Str] -> [Str]
extractExportNames [] _ acc = reverse acc
extractExportNames (t : rest) d acc =
  if isOpenTok "(" t then
    case rest of
      (op : cl : rs) | d == 1 && isOpTok op && isCloseTok ")" cl ->
        extractExportNames rs d (stBase op : acc)
      _ -> extractExportNames rest (d + 1) acc
  else if isCloseTok ")" t then
    if d <= 1 then reverse acc else extractExportNames rest (d - 1) acc
  else if d == 1 && isVarTok "module" t then
    case rest of
      (_ : rs) -> extractExportNames rs d acc
      [] -> reverse acc
  else if d == 1 && (isSTKind (stKind t) STVar || isSTKind (stKind t) STCon || isSTKind (stKind t) STQVar || isSTKind (stKind t) STQCon) then
    extractExportNames rest d (stBase t : acc)
  else if d == 2 && (isSTKind (stKind t) STVar || isSTKind (stKind t) STCon) then
    -- Constructor/field inside Type(Con1, Con2)
    extractExportNames rest d (stBase t : acc)
  else extractExportNames rest d acc

-- Parse `import [qualified] ModName [as Alias] [hiding] [(items...)]`
parseImportBlock :: [SpanTok] -> Maybe ImpEntry
parseImportBlock toks =
  case toks of
    (t0 : rest0) | isVarTok "import" t0 ->
      let (isQual, rest1) =
            case rest0 of
              (tq : r) | isVarTok "qualified" tq -> (True, r)
              _ -> (False, rest0)
      in case rest1 of
        (tm : rest2) | isSTKind (stKind tm) STCon || isSTKind (stKind tm) STQCon ->
          let modName = stText tm
              modRng = stRange tm
              (alias, rest3) =
                case rest2 of
                  (ta : tn : r) | isVarTok "as" ta && (isSTKind (stKind tn) STCon || isSTKind (stKind tn) STQCon) ->
                    (stText tn, r)
                  _ -> (modName, rest2)
              (isHid, rest4) =
                case rest3 of
                  (th : r) | isVarTok "hiding" th -> (True, r)
                  _ -> (False, rest3)
              mItems =
                case rest4 of
                  (o : rs) | isOpenTok "(" o -> Just (extractExportNames rs 1 [])
                  _ -> Nothing
          in Just (ImpEntry modName isQual alias isHid mItems modRng)
        _ -> Nothing
    _ -> Nothing

-- Extract record fields `{ f1, f2 :: T1, f3 :: T2 }` inside a constructor's tokens.
extractRecordFields :: [SpanTok] -> [SymInfo]
extractRecordFields toks =
  let go [] acc = reverse acc
      go (t : rest) acc =
        if isOpenTok "{" t then
          let (inside, after) = collectBraced rest 1 []
              fields = parseFieldDecls inside
          in go after (reverse fields ++ acc)
        else go rest acc
      collectBraced [] _ acc = (reverse acc, [])
      collectBraced (x : xs) d acc =
        if isOpenTok "{" x then collectBraced xs (d + 1) (x : acc)
        else if isCloseTok "}" x then
          if d <= 1 then (reverse acc, xs) else collectBraced xs (d - 1) (x : acc)
        else collectBraced xs d (x : acc)
      splitByComma ts =
        let sp [] _ cur res = reverse (reverse cur : res)
            sp (x : xs) d cur res =
              let d1 = if isSTKind (stKind x) STOpen then d + 1
                       else if isSTKind (stKind x) STClose then max 0 (d - 1)
                       else d
              in if d == 0 && isSTKind (stKind x) STComma then sp xs d1 [] (reverse cur : res)
                 else sp xs d1 (x : cur) res
        in sp ts 0 [] []
      parseFieldDecls ts =
        let groups = splitByComma ts
            oneGroup g =
              let (lhs, rhs) = break (isSymTok "::") g
                  tyStr = case rhs of { (_ : rt) -> toksToSummary rt; [] -> "" }
                  gRng = case g of
                    (a : _) -> LspRange (LspPos (stLine a) (stStart a)) (LspPos (stLine (last g)) (stEnd (last g)))
                    [] -> LspRange (LspPos 0 0) (LspPos 0 0)
                  names = filter (\x -> isSTKind (stKind x) STVar) lhs
              in map (\nt -> SymInfo (stText nt) tyStr "" skField gRng (clampRangeInside gRng (stRange nt)) []) names
        in concatMap oneGroup groups
  in go toks []

-- Extract constructors & record fields from `data` / `newtype` RHS tokens (after `=`).
extractDataChildren :: LspRange -> [SpanTok] -> [SymInfo]
extractDataChildren parentRng rhsToks =
  let  -- Drop trailing `deriving ...` at depth 0
    dropDeriving [] _ acc = reverse acc
    dropDeriving (t : ts) d acc =
      let d1 = if isSTKind (stKind t) STOpen then d + 1
               else if isSTKind (stKind t) STClose then max 0 (d - 1)
               else d
      in if d == 0 && isVarTok "deriving" t then reverse acc
         else dropDeriving ts d1 (t : acc)
    mainToks = dropDeriving rhsToks 0 []
    -- Split constructors at depth-0 `|`
    splitPipe [] _ cur res = reverse (reverse cur : res)
    splitPipe (t : ts) d cur res =
      let d1 = if isSTKind (stKind t) STOpen then d + 1
               else if isSTKind (stKind t) STClose then max 0 (d - 1)
               else d
      in if d == 0 && isSymTok "|" t then splitPipe ts d1 [] (reverse cur : res)
         else splitPipe ts d1 (t : cur) res
    conGroups = filter (not . null) (splitPipe mainToks 0 [] [])
    parseOneCon g =
      let conRng = clampRangeInside parentRng
            (LspRange (LspPos (stLine (head g)) (stStart (head g)))
              (LspPos (stLine (last g)) (stEnd (last g))))
          fields = extractRecordFields g
          -- Normal prefix constructor `Con arg1 arg2` or infix `a :| [a]`
          findInfixCon [] = Nothing
          findInfixCon (t : ts) =
            if isSTKind (stKind t) STSym && strStartsWith ":" (stText t) then Just t
            else findInfixCon ts
      in case g of
        (c0 : _) | isSTKind (stKind c0) STCon ->
          let detail = toksToSummary g
              sel = clampRangeInside conRng (stRange c0)
          in [SymInfo (stText c0) detail "" skConstructor conRng sel fields]
        _ ->
          case findInfixCon g of
            Just ct ->
              let detail = toksToSummary g
                  sel = clampRangeInside conRng (stRange ct)
              in [SymInfo (stText ct) detail "" skConstructor conRng sel fields]
            Nothing -> fields
  in concatMap parseOneCon conGroups

-- Skip optional type context `C a =>` before type/class/instance head.
skipContext :: [SpanTok] -> [SpanTok]
skipContext ts =
  let go [] _ = ts
      go (x : xs) d =
        let d1 = if isSTKind (stKind x) STOpen then d + 1
                 else if isSTKind (stKind x) STClose then max 0 (d - 1)
                 else d
        in if d == 0 && isSymTok "=>" x then xs
           else if d == 0 && (isSymTok "=" x || isVarTok "where" x) then ts
           else go xs d1
  in go ts 0

-- Parse indented sub-declarations (inside `class ... where`, `instance ... where`, or function `where`).
parseNestedDecls :: LspRange -> Int -> [ParsedLine] -> [SymInfo]
parseNestedDecls parentRng childKind bodyLines =
  let nonEmpty = filter (\(ParsedLine _ _ _ ts) -> not (null ts)) bodyLines
  in case nonEmpty of
    [] -> []
    (ParsedLine _ baseVis _ _ : _) ->
      -- Group lines starting at baseVis into nested blocks
      let groupSub [] cur acc =
            let acc1 = if null cur then acc else reverse cur : acc
            in reverse acc1
          groupSub (pl@(ParsedLine _ vis _ ts) : rest) cur acc =
            if not (null ts) && vis <= baseVis then
              let acc1 = if null cur then acc else reverse cur : acc
              in groupSub rest [pl] acc1
            else groupSub rest (pl : cur) acc
          rawGroups = map trimTrailingBlanks (groupSub bodyLines [] [])
          extractOne grp =
            case grp of
              (ParsedLine _ _ _ ts : _) ->
                case identifyBindingHead ts of
                  Just (nm, selRng, isSig, detail) ->
                    let rng = clampRangeInside parentRng (blockRange grp)
                        sel = clampRangeInside rng selRng
                    in Just (nm, isSig, detail, rng, sel)
                  Nothing -> Nothing
              [] -> Nothing
          -- Merge consecutive signature + equations for same name
          mergeItems [] acc = reverse acc
          mergeItems (Nothing : rest) acc = mergeItems rest acc
          mergeItems (Just (nm, isSig, det, rng@(LspRange rS rE), sel) : rest) acc =
            case acc of
              (SymInfo pNm pDet pDoc pK (LspRange pS _) pSel pCh : accRest) | strEq pNm nm ->
                let newRng = clampRangeInside parentRng (LspRange pS rE)
                    newDet = if strNull pDet || isSig then det else pDet
                in mergeItems rest (SymInfo pNm newDet pDoc pK newRng (clampRangeInside newRng pSel) pCh : accRest)
              _ ->
                let rng1 = clampRangeInside parentRng rng
                in mergeItems rest (SymInfo nm det "" childKind rng1 (clampRangeInside rng1 sel) [] : acc)
      in mergeItems (map extractOne rawGroups) []

-- Find a function's top-level `where` clause lines and extract helper bindings as children.
extractWhereChildren :: LspRange -> [ParsedLine] -> [SymInfo]
extractWhereChildren parentRng pls =
  let findWhere [] = []
      findWhere (ParsedLine _ vis _ ts : rest) =
        let hasWhere = any (isVarTok "where") ts
        in if hasWhere then
          -- Take all lines after `where` (or trailing inline decl on same line if any)
          let takeBody [] acc = reverse acc
              takeBody (pl@(ParsedLine _ v _ t2) : xs) acc =
                if not (null t2) && v <= vis && not (vis == 0 && v > 0) then reverse acc
                else takeBody xs (pl : acc)
          in takeBody rest []
           else findWhere rest
      wLines = findWhere pls
  in if null wLines then []
     else parseNestedDecls parentRng skFunction wLines

-- Identify binding name from a declaration's first line:
--   `foo :: Type` -> Just ("foo", selRng, True, "Type")
--   `(.=) :: Type` -> Just (".=", selRng, True, "Type")
--   `foo pat1 pat2 = ...` -> Just ("foo", selRng, False, "foo pat1 pat2")
--   `k .= v = ...` -> Just (".=", selRng, False, "k .= v")
identifyBindingHead :: [SpanTok] -> Maybe (Str, LspRange, Bool, Str)
identifyBindingHead [] = Nothing
identifyBindingHead toks@(t0 : rest) =
  let hasDepth0DColon =
        let go [] _ = False
            go (x : xs) d =
              let d1 = if isSTKind (stKind x) STOpen then d + 1
                       else if isSTKind (stKind x) STClose then max 0 (d - 1)
                       else d
              in if d == 0 && isSymTok "::" x then True
                 else if d == 0 && isSymTok "=" x then False
                 else go xs d1
        in go toks 0
      findInfixDef [] _ = Nothing
      findInfixDef (x : xs) d =
        let d1 = if isSTKind (stKind x) STOpen then d + 1
                 else if isSTKind (stKind x) STClose then max 0 (d - 1)
                 else d
        in if d == 0 && (isSymTok "=" x || isSymTok "|" x || isSymTok "::" x) then Nothing
           else if d == 0 && ((isSTKind (stKind x) STSym && not (isSymTok "@" x || isSymTok "~" x || isSymTok "!" x)) ||
                              isSTKind (stKind x) STBacktick)
                then Just x
           else findInfixDef xs d1
      sigAfterDColon ts =
        case break (isSymTok "::") ts of
          (_, _ : rhs) -> toksToSummary rhs
          _ -> ""
  in if isSTKind (stKind t0) STVar && isKeyword (stText t0) then Nothing
     else if isOpenTok "(" t0 then
       case rest of
         (op : cl : r2) | isOpTok op && isCloseTok ")" cl ->
           if hasDepth0DColon
           then Just (stBase op, stBaseRange op, True, sigAfterDColon r2)
           else Just (stBase op, stBaseRange op, False, "")
         _ ->
           case findInfixDef rest 1 of
             Just op -> Just (stBase op, stBaseRange op, False, "")
             Nothing -> Nothing
     else if hasDepth0DColon && isSTKind (stKind t0) STVar then
       Just (stText t0, stRange t0, True, sigAfterDColon rest)
     else
       case findInfixDef rest 0 of
         Just op -> Just (stBase op, stBaseRange op, False, "")
         Nothing ->
           if isSTKind (stKind t0) STVar then Just (stText t0, stRange t0, False, "")
           else Nothing

-- Parse a multi-name type signature `a, b, c :: Type`
parseMultiSig :: LspRange -> Str -> [SpanTok] -> [SymInfo]
parseMultiSig rng doc toks =
  let (lhs, rhs) = break (isSymTok "::") toks
      tyStr = case rhs of { (_ : rt) -> toksToSummary rt; [] -> "" }
      extractNames [] acc = reverse acc
      extractNames (t : ts) acc =
        if isSTKind (stKind t) STVar then extractNames ts ((stText t, stRange t) : acc)
        else if isOpenTok "(" t then
          case ts of
            (op : cl : rs) | isOpTok op && isCloseTok ")" cl ->
              extractNames rs ((stBase op, stBaseRange op) : acc)
            _ -> extractNames ts acc
        else extractNames ts acc
      names = extractNames lhs []
  in map (\(nm, sel) -> SymInfo nm tyStr doc skFunction rng (clampRangeInside rng sel) []) names

-- Extract symbol(s) from one TopBlock.
parseTopBlockSym :: TopBlock -> Maybe (Bool, [SymInfo])
-- Returns Just (isBindingSigOrEqn, syms) or Nothing for module/import/infix/default
parseTopBlockSym (TopBlock doc rawPls) =
  let pls = trimTrailingBlanks rawPls
      allToks = concatMap (\(ParsedLine _ _ _ ts) -> ts) pls
      rng = blockRange pls
  in case allToks of
    [] -> Nothing
    (t0 : rest0) ->
      if isVarTok "module" t0 || isVarTok "import" t0 ||
        isVarTok "infix" t0 || isVarTok "infixl" t0 || isVarTok "infixr" t0 ||
        isVarTok "default" t0
      then Nothing
      else if isVarTok "data" t0 || isVarTok "newtype" t0 then
        let afterCtx = skipContext rest0
        in case afterCtx of
          (nt : r1) | isSTKind (stKind nt) STCon ->
            let (lhsParams, rhsWithEq) = break (isSymTok "=") r1
                detail = toksToSummary (t0 : nt : lhsParams)
                children =
                  case rhsWithEq of
                    (_ : rhs) -> extractDataChildren rng rhs
                    [] -> []
                sel = clampRangeInside rng (stRange nt)
            in Just (False, [SymInfo (stText nt) detail doc skStruct rng sel children])
          _ -> Nothing
      else if isVarTok "type" t0 then
        case rest0 of
          (nt : r1) | isSTKind (stKind nt) STCon ->
            let detail = toksToSummary (take 16 (t0 : nt : r1))
                sel = clampRangeInside rng (stRange nt)
            in Just (False, [SymInfo (stText nt) detail doc skClass rng sel []])
          _ -> Nothing
      else if isVarTok "class" t0 then
        let afterCtx = skipContext rest0
        in case afterCtx of
          (nt : r1) | isSTKind (stKind nt) STCon ->
            let (hdr, _) = break (isVarTok "where") r1
                detail = toksToSummary (t0 : nt : hdr)
                bodyLines = drop 1 pls
                children = parseNestedDecls rng skMethod bodyLines
                sel = clampRangeInside rng (stRange nt)
            in Just (False, [SymInfo (stText nt) detail doc skInterface rng sel children])
          _ -> Nothing
      else if isVarTok "instance" t0 then
        let afterCtx = skipContext rest0
            (hdr, _) = break (isVarTok "where") afterCtx
            instName = if null hdr then "instance" else toksToSummary hdr
            detail = toksToSummary (t0 : hdr)
            selTok = case hdr of { (h : _) -> h; [] -> t0 }
            bodyLines = drop 1 pls
            children = parseNestedDecls rng skMethod bodyLines
            sel = clampRangeInside rng (stRange selTok)
        in Just (False, [SymInfo instName detail doc skClass rng sel children])
      else if isVarTok "foreign" t0 then
        -- foreign import ccall "cname" hsName :: Type
        let (beforeSig, afterSig) = break (isSymTok "::") rest0
            tyStr = case afterSig of { (_ : rt) -> toksToSummary rt; [] -> "" }
            revVars = filter (\x -> isSTKind (stKind x) STVar) (reverse beforeSig)
        in case revVars of
          (nt : _) ->
            let sel = clampRangeInside rng (stRange nt)
                det = if strNull tyStr then "foreign import" else strAppend tyStr "  -- foreign"
            in Just (False, [SymInfo (stText nt) det doc skFunction rng sel []])
          [] -> Nothing
      else
        let firstToks = case pls of { (ParsedLine _ _ _ ts : _) -> ts; [] -> [] }
            -- Check for multi-name type signature `a, b :: Type`
            isMulti =
              let (lhs, rhs) = break (isSymTok "::") firstToks
              in not (null rhs) && any (\x -> isSTKind (stKind x) STComma) lhs
        in if isMulti then Just (True, parseMultiSig rng doc allToks)
           else
             case identifyBindingHead firstToks of
               Just (nm, selRng, isSig, _) ->
                 let det =
                       if isSig then
                         case break (isSymTok "::") allToks of
                           (_, _ : rhs) -> toksToSummary rhs
                           _ -> ""
                       else ""
                     wChildren = if isSig then [] else extractWhereChildren rng pls
                     sel = clampRangeInside rng selRng
                 in Just (True, [SymInfo nm det doc skFunction rng sel wChildren])
               Nothing -> Nothing

-- Merge consecutive top-level signature + equations for the same binding name
-- so `foo :: A -> B` + `foo 0 = 1` + `foo n = ...` become ONE DocumentSymbol with full range!
mergeTopSyms :: [TopBlock] -> [SymInfo]
mergeTopSyms blocks =
  let go [] acc = reverse acc
      go (blk : rest) acc =
        case parseTopBlockSym blk of
          Nothing -> go rest acc
          Just (False, syms) -> go rest (reverse syms ++ acc)
          Just (True, [SymInfo nm det doc k rng@(LspRange _ rE) sel ch]) ->
            case acc of
              (SymInfo pNm pDet pDoc pK (LspRange pS _) pSel pCh : accRest)
                | pK == skFunction && strEq pNm nm ->
                  let mergedRng = LspRange pS rE
                      mergedDet = if strNull pDet then det else pDet
                      mergedDoc = if strNull pDoc then doc else pDoc
                      mergedCh = pCh ++ ch
                  in go rest (SymInfo pNm mergedDet mergedDoc pK mergedRng (clampRangeInside mergedRng pSel) mergedCh : accRest)
              _ -> go rest (SymInfo nm det doc k rng sel ch : acc)
          Just (True, syms) -> go rest (reverse syms ++ acc)
  in go blocks []

-- =========================================================================
-- Public Entry Point: indexFile
-- =========================================================================

indexFile :: Str -> Str -> Str -> FileIndex
indexFile uri path text =
  let rawLines = splitLinesRaw text
      lineCnt = length rawLines
      lineLens = map utf16StrLen rawLines
      (parsedLines, lexDiags) = lexAllLines rawLines
      allToks = concatMap (\(ParsedLine _ _ _ ts) -> ts) parsedLines
      brDiags = checkBrackets allToks
      blocks = groupTopBlocks parsedLines
      -- Extract module header & imports
      extractHdr [] mName mExps imps = (mName, mExps, reverse imps)
      extractHdr (TopBlock _ bPls : rest) mName mExps imps =
        let bToks = concatMap (\(ParsedLine _ _ _ ts) -> ts) (trimTrailingBlanks bPls)
        in case bToks of
          (t0 : _) | isVarTok "module" t0 ->
            let (mn, ex) = parseModuleHeader bToks
            in extractHdr rest mn ex imps
          (t0 : _) | isVarTok "import" t0 ->
            case parseImportBlock bToks of
                 Just ie -> extractHdr rest mName mExps (ie : imps)
                 Nothing -> extractHdr rest mName mExps imps
          _ -> extractHdr rest mName mExps imps
      (modName, mExports, imports) = extractHdr blocks "Main" Nothing []
      syms = mergeTopSyms blocks
  in FileIndex uri path modName text lineCnt lineLens mExports imports syms allToks (lexDiags ++ brDiags)

-- =========================================================================
-- Query Helpers (Cursor Token, Completion Prefix, Symbol Tree Utilities)
-- =========================================================================

-- Find token overlapping cursor position (allowing cursor right at end of identifier too!).
tokenAtPos :: FileIndex -> LspPos -> Maybe SpanTok
tokenAtPos (FileIndex _ _ _ _ _ _ _ _ _ toks _) (LspPos ln ch) =
  let go [] mTouch = mTouch
      go (t : rest) mTouch =
        let tl = stLine t
        in if tl < ln then go rest mTouch
           else if tl > ln then mTouch
           else
             let s = stStart t
                 e = stEnd t
             in if ch >= s && ch < e then Just t
                else if ch == e then go rest (Just t)
                else go rest mTouch
  in go toks Nothing

-- Extract text of line `line0` strictly up to UTF-16 column `ch` (for completion context).
linePrefixAtPos :: FileIndex -> LspPos -> Str
linePrefixAtPos (FileIndex _ _ _ text _ _ _ _ _ _ _) (LspPos ln ch) =
  let ls = splitLinesRaw text
      nth 0 (x : _) = x
      nth k (_ : xs) = nth (k - 1) xs
      nth _ [] = ""
      lineStr = if ln < 0 then "" else nth ln ls
      byteEnd = utf16ColToByteOff lineStr ch
  in strTake byteEnd lineStr

-- Flatten hierarchical SymInfo into [(containerName, sym)] for workspace/symbol & lookup.
flattenSymbols :: Str -> [SymInfo] -> [(Str, SymInfo)]
flattenSymbols modName syms =
  let go _ [] acc = reverse acc
      go container (s@(SymInfo nm _ _ _ _ _ ch) : rest) acc =
        let chFlat = go nm ch []
        in go container rest (reverse chFlat ++ ((container, s) : acc))
  in go modName syms []

-- Find enclosing top-level function SymInfo containing `pos` (for local `where` scoping).
findEnclosingFunc :: FileIndex -> LspPos -> Maybe SymInfo
findEnclosingFunc (FileIndex _ _ _ _ _ _ _ _ syms _ _) pos =
  let go [] = Nothing
      go (s@(SymInfo _ _ _ k rng _ _) : rest) =
        if (k == skFunction || k == skClass || k == skInterface) && rangeContainsPos rng pos
        then Just s
        else go rest
  in go syms
