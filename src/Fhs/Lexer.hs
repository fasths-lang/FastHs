module Fhs.Lexer where
import Fhs.Util

data TokKind
  = TkVar Str
  | TkCon Str
  | TkSym Str
  | TkConSym Str
  | TkQVar Str Str
  | TkQCon Str Str
  | TkQSym Str Str
  | TkQConSym Str Str
  | TkInt Int
  | TkBudget Int
  | TkBigInt Str
  | TkFloat Str
  | TkChar Int
  | TkStr Str
  | TkCase
  | TkClass
  | TkData
  | TkDefault
  | TkDeriving
  | TkDo
  | TkElse
  | TkForeign
  | TkIf
  | TkImport
  | TkIn
  | TkInfix
  | TkInfixl
  | TkInfixr
  | TkInstance
  | TkLet
  | TkModule
  | TkNewtype
  | TkOf
  | TkThen
  | TkType
  | TkWhere
  | TkPrimitive
  | TkUnderscore
  | TkDColon
  | TkEq
  | TkBackslash
  | TkPipe
  | TkLArrow
  | TkRArrow
  | TkDArrow
  | TkAt
  | TkTilde
  | TkDotDot
  | TkLParen
  | TkRParen
  | TkLBrack
  | TkRBrack
  | TkLBrace
  | TkRBrace
  | TkComma
  | TkSemi
  | TkBacktick
  | TkEOF

data Token = Token SLoc TokKind

tokLoc :: Token -> SLoc
tokLoc (Token l _) = l

tokKind :: Token -> TokKind
tokKind (Token _ k) = k

showTokKind :: TokKind -> Str
showTokKind (TkVar s)       = strConcat ["Var(", s, ")"]
showTokKind (TkBudget n) = strConcat ["MaxRegion(",showInt n,")"]
showTokKind (TkCon s)       = strConcat ["Con(", s, ")"]
showTokKind (TkSym s)       = strConcat ["Sym(", s, ")"]
showTokKind (TkConSym s)    = strConcat ["ConSym(", s, ")"]
showTokKind (TkQVar m s)    = strConcat ["QVar(", m, ".", s, ")"]
showTokKind (TkQCon m s)    = strConcat ["QCon(", m, ".", s, ")"]
showTokKind (TkQSym m s)    = strConcat ["QSym(", m, ".", s, ")"]
showTokKind (TkQConSym m s) = strConcat ["QConSym(", m, ".", s, ")"]
showTokKind (TkInt n)       = strConcat ["Int(", showInt n, ")"]
showTokKind (TkBigInt s)    = strConcat ["BigInt(", s, ")"]
showTokKind (TkFloat s)     = strConcat ["Float(", s, ")"]
showTokKind (TkChar n)      = strConcat ["Char(", showInt n, ")"]
showTokKind (TkStr s)       = strConcat ["Str(", showInt (strLen s), ":\"", s, "\")"]
showTokKind TkCase          = "Kw(case)"
showTokKind TkClass         = "Kw(class)"
showTokKind TkData          = "Kw(data)"
showTokKind TkDefault       = "Kw(default)"
showTokKind TkDeriving      = "Kw(deriving)"
showTokKind TkDo            = "Kw(do)"
showTokKind TkElse          = "Kw(else)"
showTokKind TkForeign       = "Kw(foreign)"
showTokKind TkIf            = "Kw(if)"
showTokKind TkImport        = "Kw(import)"
showTokKind TkIn            = "Kw(in)"
showTokKind TkInfix         = "Kw(infix)"
showTokKind TkInfixl        = "Kw(infixl)"
showTokKind TkInfixr        = "Kw(infixr)"
showTokKind TkInstance      = "Kw(instance)"
showTokKind TkLet           = "Kw(let)"
showTokKind TkModule        = "Kw(module)"
showTokKind TkNewtype       = "Kw(newtype)"
showTokKind TkOf            = "Kw(of)"
showTokKind TkThen          = "Kw(then)"
showTokKind TkType          = "Kw(type)"
showTokKind TkWhere         = "Kw(where)"
showTokKind TkPrimitive     = "Kw(_primitive)"
showTokKind TkUnderscore    = "Kw(_)"
showTokKind TkDColon        = "::"
showTokKind TkEq            = "="
showTokKind TkBackslash     = "\\"
showTokKind TkPipe          = "|"
showTokKind TkLArrow        = "<-"
showTokKind TkRArrow        = "->"
showTokKind TkDArrow        = "=>"
showTokKind TkAt            = "@"
showTokKind TkTilde         = "~"
showTokKind TkDotDot        = ".."
showTokKind TkLParen        = "("
showTokKind TkRParen        = ")"
showTokKind TkLBrack        = "["
showTokKind TkRBrack        = "]"
showTokKind TkLBrace        = "{"
showTokKind TkRBrace        = "}"
showTokKind TkComma         = ","
showTokKind TkSemi          = ";"
showTokKind TkBacktick      = "`"
showTokKind TkEOF           = "EOF"

showToken :: Token -> Str
showToken (Token (SLoc _ l c) k) =
  strConcat [showInt l, ":", showInt c, " ", showTokKind k]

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

isBinDigit :: Char -> Bool
isBinDigit c = c == '0' || c == '1'

isOctDigit :: Char -> Bool
isOctDigit c = c >= '0' && c <= '7'

isHexDigit :: Char -> Bool
isHexDigit c = isDigit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

hexVal :: Char -> Int
hexVal c =
  if isDigit c then ord c - ord '0'
  else if c >= 'a' && c <= 'f' then 10 + (ord c - ord 'a')
  else 10 + (ord c - ord 'A')

classifyIdent :: Str -> TokKind
classifyIdent s =
  if strEq s "case"          then TkCase
  else if strEq s "class"    then TkClass
  else if strEq s "data"     then TkData
  else if strEq s "default"  then TkDefault
  else if strEq s "deriving" then TkDeriving
  else if strEq s "do"       then TkDo
  else if strEq s "else"     then TkElse
  else if strEq s "foreign"  then TkForeign
  else if strEq s "if"       then TkIf
  else if strEq s "import"   then TkImport
  else if strEq s "in"       then TkIn
  else if strEq s "infix"    then TkInfix
  else if strEq s "infixl"   then TkInfixl
  else if strEq s "infixr"   then TkInfixr
  else if strEq s "instance" then TkInstance
  else if strEq s "let"      then TkLet
  else if strEq s "module"   then TkModule
  else if strEq s "newtype"  then TkNewtype
  else if strEq s "of"       then TkOf
  else if strEq s "then"     then TkThen
  else if strEq s "type"     then TkType
  else if strEq s "where"    then TkWhere
  else if strEq s "_primitive" then TkPrimitive
  else if strEq s "_"        then TkUnderscore
  else TkVar s

isKeyword :: Str -> Bool
isKeyword s =
  case classifyIdent s of
    TkVar _ -> False
    _       -> True

classifySym :: Str -> TokKind
classifySym s =
  if strEq s "::" then TkDColon
  else if strEq s "="  then TkEq
  else if strEq s "\\" then TkBackslash
  else if strEq s "|"  then TkPipe
  else if strEq s "<-" then TkLArrow
  else if strEq s "->" then TkRArrow
  else if strEq s "=>" then TkDArrow
  else if strEq s "@"  then TkAt
  else if strEq s "~"  then TkTilde
  else if strEq s ".." then TkDotDot
  else if strAt s 0 == ':' then TkConSym s
  else TkSym s

scanIdentEnd :: Str -> Int -> Int -> Int
scanIdentEnd src n i =
  if i >= n then i
  else let c = strAt src i
       in if ord c < 128 then
            if isIdCont c then scanIdentEnd src n (i + 1) else i
          else
            case decodeUtf8At src n i of
              (cp, j) -> if isUniLower cp || isUniUpper cp then scanIdentEnd src n j else i

scanSymEnd :: Str -> Int -> Int -> Int
scanSymEnd src n i =
  if i >= n then i
  else let c = strAt src i
       in if ord c < 128 then
            if isSymChar c then scanSymEnd src n (i + 1) else i
          else
            case decodeUtf8At src n i of
              (cp, j) -> if isUniSym cp then scanSymEnd src n j else i

skipLineComment :: Str -> Int -> Int -> Int -> Int -> (Int, Int, Int)
skipLineComment src n i line col =
  if i >= n then (i, line, col)
  else if strAt src i == '\n' then (i + 1, line + 1, 1)
  else skipLineComment src n (i + 1) line (col + 1)

skipBlockComment :: Str -> Str -> Int -> Int -> Int -> Int -> Int -> SLoc -> (Int, Int, Int)
skipBlockComment file src n i line col depth startLoc =
  if i >= n then dieLoc startLoc "unterminated block comment"
  else
    let c = strAt src i
    in if c == '{' && i + 1 < n && strAt src (i + 1) == '-'
       then skipBlockComment file src n (i + 2) line (col + 2) (depth + 1) startLoc
       else if c == '-' && i + 1 < n && strAt src (i + 1) == '}'
            then if depth == 1
                 then (i + 2, line, col + 2)
                 else skipBlockComment file src n (i + 2) line (col + 2) (depth - 1) startLoc
            else if c == '\n'
                 then skipBlockComment file src n (i + 1) (line + 1) 1 depth startLoc
                 else skipBlockComment file src n (i + 1) line (col + 1) depth startLoc

lookupAsciiEscape3 :: Str -> Int
lookupAsciiEscape3 s =
  if strEq s "NUL" then 0
  else if strEq s "SOH" then 1
  else if strEq s "STX" then 2
  else if strEq s "ETX" then 3
  else if strEq s "EOT" then 4
  else if strEq s "ENQ" then 5
  else if strEq s "ACK" then 6
  else if strEq s "BEL" then 7
  else if strEq s "DLE" then 16
  else if strEq s "DC1" then 17
  else if strEq s "DC2" then 18
  else if strEq s "DC3" then 19
  else if strEq s "DC4" then 20
  else if strEq s "NAK" then 21
  else if strEq s "SYN" then 22
  else if strEq s "ETB" then 23
  else if strEq s "CAN" then 24
  else if strEq s "SUB" then 26
  else if strEq s "ESC" then 27
  else if strEq s "DEL" then 127
  else -1

lookupAsciiEscape2 :: Str -> Int
lookupAsciiEscape2 s =
  if strEq s "BS" then 8
  else if strEq s "HT" then 9
  else if strEq s "LF" then 10
  else if strEq s "VT" then 11
  else if strEq s "FF" then 12
  else if strEq s "CR" then 13
  else if strEq s "SO" then 14
  else if strEq s "SI" then 15
  else if strEq s "EM" then 25
  else if strEq s "FS" then 28
  else if strEq s "GS" then 29
  else if strEq s "RS" then 30
  else if strEq s "US" then 31
  else if strEq s "SP" then 32
  else -1

scanEscape :: SLoc -> Str -> Int -> Int -> Int -> Int -> (Char, Int, Int, Int)
scanEscape loc src n i line col =
  if i >= n then dieLoc loc "unterminated escape sequence"
  else
    let c = strAt src i
    in if c == 'n'  then ('\n', i + 1, line, col + 1)
       else if c == 't'  then ('\t', i + 1, line, col + 1)
       else if c == 'r'  then ('\r', i + 1, line, col + 1)
       else if c == 'v'  then ('\v', i + 1, line, col + 1)
       else if c == 'f'  then ('\f', i + 1, line, col + 1)
       else if c == 'a'  then (chr 7, i + 1, line, col + 1)
       else if c == 'b'  then (chr 8, i + 1, line, col + 1)
       else if c == '\\' then ('\\', i + 1, line, col + 1)
       else if c == '"'  then ('"',  i + 1, line, col + 1)
       else if c == '\'' then ('\'', i + 1, line, col + 1)
       else if c == '^' then
         if i + 1 < n then
           let k = strAt src (i + 1)
           in if k >= '@' && k <= '_' then (chr (ord k - ord '@'), i + 2, line, col + 2)
              else dieLoc loc "invalid control escape"
         else dieLoc loc "unterminated control escape"
       else if c == 'o' then
         let goOct j acc cnt =
               if j < n && isOctDigit (strAt src j)
               then goOct (j + 1) (acc * 8 + (ord (strAt src j) - ord '0')) (cnt + 1)
               else (acc, j, cnt)
         in case goOct (i + 1) 0 0 of
              (val, j, cnt) ->
                if cnt == 0 then dieLoc loc "invalid octal escape"
                else (chr val, j, line, col + (j - i))
       else if c == 'x' then
         let goHex j acc cnt =
               if j < n && isHexDigit (strAt src j)
               then goHex (j + 1) (acc * 16 + hexVal (strAt src j)) (cnt + 1)
               else (acc, j, cnt)
         in case goHex (i + 1) 0 0 of
              (val, j, cnt) ->
                if cnt == 0 then dieLoc loc "invalid hex escape"
                else (chr val, j, line, col + (j - i))
       else if isDigit c then
         let goDec j acc =
               if j < n && isDigit (strAt src j)
               then goDec (j + 1) (acc * 10 + (ord (strAt src j) - ord '0'))
               else (acc, j)
         in case goDec i 0 of
              (val, j) -> (chr val, j, line, col + (j - i))
       else
         let c3 = if i + 3 <= n then lookupAsciiEscape3 (strSlice src i 3) else -1
         in if c3 >= 0 then (chr c3, i + 3, line, col + 3)
            else
              let c2 = if i + 2 <= n then lookupAsciiEscape2 (strSlice src i 2) else -1
              in if c2 >= 0 then (chr c2, i + 2, line, col + 2)
                 else dieLoc loc (strConcat ["unsupported escape sequence: \\", strFromChars [c]])

scanString :: SLoc -> Str -> Int -> Int -> Int -> Int -> [Int] -> (Str, Int, Int, Int)
scanString loc src n i line col acc =
  if i >= n then dieLoc loc "unterminated string literal"
  else
    let c = strAt src i
    in if c == '"'
       then (strFromBytes (reverse acc), i + 1, line, col + 1)
       else if c == '\n'
            then dieLoc loc "unterminated string literal at newline"
            else if c == '\\'
                 then
                   if i + 1 < n && isSpace (strAt src (i + 1))
                   then
                     -- String gap \ ... \
                     let skipGap j ln cl =
                           if j >= n then dieLoc loc "unterminated string gap"
                           else let g = strAt src j
                                in if g == '\\' then scanString loc src n (j + 1) ln (cl + 1) acc
                                   else if g == '\n' then skipGap (j + 1) (ln + 1) 1
                                   else if isSpace g then skipGap (j + 1) ln (cl + 1)
                                   else dieLoc loc "invalid character in string gap"
                     in skipGap (i + 1) line (col + 1)
                   else if i + 1 < n && strAt src (i + 1) == '&'
                        then scanString loc src n (i + 2) line (col + 2) acc
                        else case scanEscape loc src n (i + 1) line (col + 1) of
                               (ch, i1, ln1, cl1) -> scanString loc src n i1 ln1 cl1 (encodeUtf8BytesRev (ord ch) acc)
                 else if ord c < 128
                      then scanString loc src n (i + 1) line (col + 1) (ord c : acc)
                      else case decodeUtf8At src n i of
                             (cp, i1) -> scanString loc src n i1 line (col + 1) (encodeUtf8BytesRev cp acc)

scanChar :: SLoc -> Str -> Int -> Int -> Int -> Int -> (Int, Int, Int, Int)
scanChar loc src n i line col =
  if i >= n then dieLoc loc "unterminated char literal"
  else
    let c = strAt src i
        (cp, i1, ln1, cl1) =
          if c == '\\' then
            case scanEscape loc src n (i + 1) line (col + 1) of
              (ch, j, ln, cl) -> (ord ch, j, ln, cl)
          else if ord c < 128 then (ord c, i + 1, line, col + 1)
          else case decodeUtf8At src n i of
                 (u, j) -> (u, j, line, col + 1)
    in if i1 < n && strAt src i1 == '\''
       then (cp, i1 + 1, ln1, cl1 + 1)
       else dieLoc loc "unterminated char literal"

stripUnderscores :: Str -> Str
stripUnderscores s =
  if strIndexOf '_' s < 0 then s
  else strFromChars (filter (\c -> c /= '_') (strToChars s))

scanNumber :: SLoc -> Str -> Int -> Int -> (TokKind, Int)
scanNumber loc src n i =
  if i + 1 < n && strAt src i == '0' && (strAt src (i + 1) == 'x' || strAt src (i + 1) == 'X')
  then
    let goHex j acc cnt ovf =
          if j < n && strAt src j == '_' then goHex (j + 1) acc cnt ovf
          else if j < n && isHexDigit (strAt src j)
          then let d = hexVal (strAt src j)
                   ovf1 = ovf || acc > 576460752303423487
               in goHex (j + 1) (if ovf1 then 0 else acc * 16 + d) (cnt + 1) ovf1
          else (acc, j, cnt, ovf)
    in case goHex (i + 2) 0 0 False of
         (val, j, cnt, ovf) ->
           if cnt == 0 then dieLoc loc "invalid hex integer literal"
           else if ovf then (TkBigInt (stripUnderscores (strSlice src i (j - i))), j)
           else (TkInt val, j)
  else if i + 1 < n && strAt src i == '0' && (strAt src (i + 1) == 'o' || strAt src (i + 1) == 'O')
  then
    let goOct j acc cnt ovf =
          if j < n && strAt src j == '_' then goOct (j + 1) acc cnt ovf
          else if j < n && isOctDigit (strAt src j)
          then let d = ord (strAt src j) - ord '0'
                   ovf1 = ovf || acc > 1152921504606846975
               in goOct (j + 1) (if ovf1 then 0 else acc * 8 + d) (cnt + 1) ovf1
          else (acc, j, cnt, ovf)
    in case goOct (i + 2) 0 0 False of
         (val, j, cnt, ovf) ->
           if cnt == 0 then dieLoc loc "invalid octal integer literal"
           else if ovf then (TkBigInt (stripUnderscores (strSlice src i (j - i))), j)
           else (TkInt val, j)
  else if i + 1 < n && strAt src i == '0' && (strAt src (i + 1) == 'b' || strAt src (i + 1) == 'B')
  then
    let goBin j acc cnt ovf =
          if j < n && strAt src j == '_' then goBin (j + 1) acc cnt ovf
          else if j < n && isBinDigit (strAt src j)
          then let d = ord (strAt src j) - ord '0'
                   ovf1 = ovf || acc > 4611686018427387903
               in goBin (j + 1) (if ovf1 then 0 else acc * 2 + d) (cnt + 1) ovf1
          else (acc, j, cnt, ovf)
    in case goBin (i + 2) 0 0 False of
         (val, j, cnt, ovf) ->
           if cnt == 0 then dieLoc loc "invalid binary integer literal"
           else if ovf then (TkBigInt (stripUnderscores (strSlice src i (j - i))), j)
           else (TkInt val, j)
  else
    let digits j = if j < n && (isDigit (strAt src j) || strAt src j == '_') then digits (j + 1) else j
        countDigits a b =
          let go k cnt = if k >= b then cnt else go (k + 1) (if isDigit (strAt src k) then cnt + 1 else cnt)
          in go a 0
        whole = digits i
        frac = if whole + 1 < n && strAt src whole == '.' && isDigit (strAt src (whole + 1))
               then digits (whole + 1) else whole
        floating end = (TkFloat (stripUnderscores (strSlice src i (end - i))), end)
        integer j acc ovf =
          if j == whole then (acc, ovf)
          else if strAt src j == '_' then integer (j + 1) acc ovf
          else let d = ord (strAt src j) - ord '0'
                   ovf1 = ovf || acc > 922337203685477580 || (acc == 922337203685477580 && d > 7)
               in integer (j + 1) (if ovf1 then 0 else acc * 10 + d) ovf1
    in if frac < n && (strAt src frac == 'e' || strAt src frac == 'E') then
         let j = frac + 1
             start = if j < n && (strAt src j == '+' || strAt src j == '-') then j + 1 else j
             end = digits start
         in if countDigits start end == 0 then dieLoc loc "expected digits in floating-point exponent" else floating end
       else if frac /= whole then floating frac
       else case integer i 0 False of
              (val, False) -> (TkInt val, whole)
              (_, True)    -> (TkBigInt (stripUnderscores (strSlice src i (whole - i))), whole)

-- Scan possibly qualified ConId chain: A, A.B, A.B.x, A.B.Con, A.B.+
scanQualCon :: Str -> Int -> Int -> Int -> Str -> (TokKind, Int, Int)
scanQualCon src n i col modPrefix =
  let j = scanIdentEnd src n i
      seg = strSlice src i (j - i)
      col1 = col + (j - i)
      fullMod = if strNull modPrefix then seg else strConcat [modPrefix, ".", seg]
  in if j + 1 < n && strAt src j == '.'
     then
       let nxt = strAt src (j + 1)
       in if isUpper nxt
          then scanQualCon src n (j + 1) (col1 + 1) fullMod
          else if isIdStart nxt
               then
                 let k = scanIdentEnd src n (j + 1)
                     nm = strSlice src (j + 1) (k - (j + 1))
                 in if isKeyword nm
                    then (if strNull modPrefix then TkCon seg else TkQCon modPrefix seg, j, col1)
                    else (TkQVar fullMod nm, k, col1 + 1 + (k - (j + 1)))
               else if isSymChar nxt
                    then
                      let k = scanSymEnd src n (j + 1)
                          sym = strSlice src (j + 1) (k - (j + 1))
                      in if strAt sym 0 == ':'
                         then (TkQConSym fullMod sym, k, col1 + 1 + (k - (j + 1)))
                         else (TkQSym fullMod sym, k, col1 + 1 + (k - (j + 1)))
                    else if ord nxt >= 128
                         then case decodeUtf8At src n (j + 1) of
                                (cp, j2) ->
                                  if isUniUpper cp
                                  then scanQualCon src n (j + 1) (col1 + 1) fullMod
                                  else if isUniLower cp
                                       then let k = scanIdentEnd src n j2
                                                nm = strSlice src (j + 1) (k - (j + 1))
                                            in (TkQVar fullMod nm, k, col1 + 1 + (k - (j + 1)))
                                       else if isUniSym cp
                                            then let k = scanSymEnd src n j2
                                                     sym = strSlice src (j + 1) (k - (j + 1))
                                                 in (TkQSym fullMod sym, k, col1 + 1 + (k - (j + 1)))
                                            else (if strNull modPrefix then TkCon seg else TkQCon modPrefix seg, j, col1)
                    else
                      (if strNull modPrefix then TkCon seg else TkQCon modPrefix seg, j, col1)
     else
       (if strNull modPrefix then TkCon seg else TkQCon modPrefix seg, j, col1)

lexSource :: Str -> Str -> [Token]
lexSource = lexWithPolicies False

-- Decode only outermost compiler pragmas. The scanner has already skipped
-- strings, line comments and nested comments. Reject malformed budgets even
-- in otherwise dead code. Limit arithmetic to the MIR proof domain.
budgetToken :: SLoc -> Str -> [Token] -> [Token]
budgetToken loc raw acc =
  let n = strLen raw
      space i = let c = strAt raw i in c == ' ' || c == '\t' || c == '\n' || c == '\r'
      start i = if i < n && space i then start (i+1) else i
      end i = if i < n && not (space i) then end (i+1) else i
      tokens i = let j = start i
                 in if j == n then [] else let k = end j in strSlice raw j (k-j) : tokens k
      bad _ = dieLoc loc "expected {-# NoAlloc #-} or {-# MaxRegion N #-} with a nonnegative decimal byte limit"
  in case tokens 0 of
       ["NoAlloc","#"] -> Token loc (TkBudget 0) : acc
       ["MaxRegion",s,"#"] ->
         case (if strLen s <= 19 then parseIntStr s else Nothing) of
           Just k | k >= 0 && k <= 1152921504606846976 && strEq s (showInt k) -> Token loc (TkBudget k) : acc
           _ -> bad ()
       tag:_ | elemStr tag ["NoAlloc","MaxRegion"] -> bad ()
       _ -> acc

lexWithPolicies :: Bool -> Str -> Str -> [Token]
lexWithPolicies keep file src =
  let n = strLen src
      go i line col acc =
        if i >= n
        then reverse (Token (SLoc file line col) TkEOF : acc)
        else
          let c = strAt src i
              loc = SLoc file line col
          in if c == ' ' || c == '\r' || c == '\v' || c == '\f'
             then go (i + 1) line (col + 1) acc
             else if c == '\t'
                  then let nextCol = (((col - 1) `quot` 8) + 1) * 8 + 1
                       in go (i + 1) line nextCol acc
                  else if c == '\n'
                       then go (i + 1) (line + 1) 1 acc
                       else if c == '{' && i + 1 < n && strAt src (i + 1) == '-'
                            then case skipBlockComment file src n (i + 2) line (col + 2) 1 loc of
                                   (i1, ln1, cl1) ->
                                     let next = if keep && i1-i >= 5 && strAt src (i+2) == '#'
                                                then budgetToken loc (strSlice src (i+3) (i1-i-5)) acc
                                                else acc
                                     in go i1 ln1 cl1 next
                            else if c == '-' && i + 1 < n && strAt src (i + 1) == '-'
                                 then
                                   let j = scanSymEnd src n i
                                       sym = strSlice src i (j - i)
                                       allDash k = if k >= strLen sym then True
                                                   else if strAt sym k == '-' then allDash (k + 1)
                                                   else False
                                   in if allDash 0
                                      then case skipLineComment src n j line (col + (j - i)) of
                                             (i1, ln1, cl1) -> go i1 ln1 cl1 acc
                                      else go j line (col + (j - i)) (Token loc (classifySym sym) : acc)
                                 else if c == '(' then go (i + 1) line (col + 1) (Token loc TkLParen : acc)
                                 else if c == ')' then go (i + 1) line (col + 1) (Token loc TkRParen : acc)
                                 else if c == '[' then go (i + 1) line (col + 1) (Token loc TkLBrack : acc)
                                 else if c == ']' then go (i + 1) line (col + 1) (Token loc TkRBrack : acc)
                                 else if c == '{' then go (i + 1) line (col + 1) (Token loc TkLBrace : acc)
                                 else if c == '}' then go (i + 1) line (col + 1) (Token loc TkRBrace : acc)
                                 else if c == ',' then go (i + 1) line (col + 1) (Token loc TkComma : acc)
                                 else if c == ';' then go (i + 1) line (col + 1) (Token loc TkSemi : acc)
                                 else if c == '`' then go (i + 1) line (col + 1) (Token loc TkBacktick : acc)
                                 else if c == '"'
                                      then case scanString loc src n (i + 1) line (col + 1) [] of
                                             (s, i1, ln1, cl1) -> go i1 ln1 cl1 (Token loc (TkStr s) : acc)
                                 else if c == '\''
                                      then if i+1 < n && isUpper (strAt src (i+1)) &&
                                              (i+2 == n || strAt src (i+2) /= '\'')
                                           then go (i+1) line (col+1) (Token loc (TkSym "'") : acc)
                                           else case scanChar loc src n (i + 1) line (col + 1) of
                                             (ch, i1, ln1, cl1) -> go i1 ln1 cl1 (Token loc (TkChar ch) : acc)
                                 else if isDigit c
                                      then case scanNumber loc src n i of
                                             (tk, j) -> go j line (col + (j - i)) (Token loc tk : acc)
                                 else if isUpper c
                                      then case scanQualCon src n i col "" of
                                             (tk, j, cl1) -> go j line cl1 (Token loc tk : acc)
                                 else if isIdStart c
                                      then
                                        let j = scanIdentEnd src n (i + 1)
                                            nm = strSlice src i (j - i)
                                        in go j line (col + (j - i)) (Token loc (classifyIdent nm) : acc)
                                 else if isSymChar c
                                      then
                                        let j = scanSymEnd src n (i + 1)
                                            sym = strSlice src i (j - i)
                                        in go j line (col + (j - i)) (Token loc (classifySym sym) : acc)
                                 else if ord c >= 128
                                      then case decodeUtf8At src n i of
                                             (cp, j1) ->
                                               if isUniSpace cp
                                               then go j1 line (col + 1) acc
                                               else if isUniUpper cp
                                                    then case scanQualCon src n i col "" of
                                                           (tk, j, cl1) -> go j line cl1 (Token loc tk : acc)
                                                    else if isUniLower cp
                                                         then let j = scanIdentEnd src n j1
                                                                  nm = strSlice src i (j - i)
                                                              in go j line (col + (j - i)) (Token loc (classifyIdent nm) : acc)
                                                         else if isUniSym cp
                                                              then let j = scanSymEnd src n j1
                                                                       sym = strSlice src i (j - i)
                                                                   in go j line (col + (j - i)) (Token loc (classifySym sym) : acc)
                                                              else dieLoc loc (strConcat ["unexpected character: ", showInt cp])
                                 else dieLoc loc (strConcat ["unexpected character: ", showInt (ord c)])
  in go 0 1 1 []
