module Fhs.CPP where
import Fhs.Util
import Fhs.StrMap

-- =========================================================================
-- Lightweight Built-in CPP Preprocessor for Haskell Libraries
-- Supports: #define, #undef, #include "file", #if, #ifdef, #ifndef,
--           #elif, #else, #endif, #error, defined(X), MIN_VERSION_base(a,b,c)
-- =========================================================================

-- Predefined macro map from CLI -D flags (always includes __FASTHS__=1)
initCppDefs :: [(Str, Str)] -> StrMap Str
initCppDefs cliDefs =
  foldl (\m (k, v) -> smInsert k v m) (smFromList [("__FASTHS__", "1")]) cliDefs

needsCpp :: Str -> Bool
needsCpp src =
  let ls = lines src
      check [] = False
      check (l : rs) =
        let t = trimLeft l
        in if isDirectiveLine t then True
           else if strStartsWith "{-#" t && strContains "CPP" t then True
           else check rs
  in check ls

trimLeft :: Str -> Str
trimLeft s =
  let n = strLen s
      go i = if i < n && (strAt s i == ' ' || strAt s i == '\t' || strAt s i == '\r') then go (i + 1) else i
      k = go 0
  in if k == 0 then s else strDrop k s

trimBoth :: Str -> Str
trimBoth s =
  let s1 = trimLeft s
      n = strLen s1
      go i = if i > 0 && (strAt s1 (i - 1) == ' ' || strAt s1 (i - 1) == '\t' || strAt s1 (i - 1) == '\r') then go (i - 1) else i
      end = go n
  in strTake end s1

isDirectiveLine :: Str -> Bool
isDirectiveLine t =
  strStartsWith "#if " t || strStartsWith "#if(" t || strStartsWith "#if\t" t ||
  strStartsWith "#ifdef " t || strStartsWith "#ifdef\t" t ||
  strStartsWith "#ifndef " t || strStartsWith "#ifndef\t" t ||
  strStartsWith "#elif " t || strStartsWith "#elif(" t || strStartsWith "#elif\t" t ||
  strEq t "#else" || strStartsWith "#else " t || strStartsWith "#else\t" t || strStartsWith "#else/" t ||
  strEq t "#endif" || strStartsWith "#endif " t || strStartsWith "#endif\t" t || strStartsWith "#endif/" t ||
  strStartsWith "#define " t || strStartsWith "#define\t" t ||
  strStartsWith "#undef " t || strStartsWith "#undef\t" t ||
  strStartsWith "#include " t || strStartsWith "#include\t" t ||
  strStartsWith "#error " t || strStartsWith "#error\t" t || strEq t "#error" ||
  strStartsWith "#line " t || strStartsWith "#pragma " t

isCppIdentStart :: Char -> Bool
isCppIdentStart c = isAlpha c || c == '_'

isCppIdentChar :: Char -> Bool
isCppIdentChar c = isAlphaNum c || c == '_'

stripLineComments :: Str -> Str
stripLineComments s =
  let n = strLen s
      go i inBlock acc =
        if i >= n then strFromChars (reverse acc)
        else if inBlock then
          if i + 1 < n && strAt s i == '*' && strAt s (i + 1) == '/'
          then go (i + 2) False (' ' : acc)
          else go (i + 1) True acc
        else if i + 1 < n && strAt s i == '/' && strAt s (i + 1) == '/' then
          strFromChars (reverse acc)
        else if i + 1 < n && strAt s i == '/' && strAt s (i + 1) == '*' then
          go (i + 2) True acc
        else
          go (i + 1) False (strAt s i : acc)
  in go 0 False []

-- =========================================================================
-- CPP #if Expression Evaluator
-- =========================================================================

data CppTok
  = CTInt Int
  | CTIdent Str
  | CTLParen
  | CTRParen
  | CTComma
  | CTOr
  | CTAnd
  | CTNot
  | CTEq
  | CTNe
  | CTLt
  | CTLe
  | CTGt
  | CTGe
  | CTPlus
  | CTMinus
  | CTMul
  | CTDiv
  | CTMod

lexCppExpr :: Str -> [CppTok]
lexCppExpr s =
  let n = strLen s
      go i acc =
        if i >= n then reverse acc
        else
          let c = strAt s i
          in if c == ' ' || c == '\t' || c == '\r' then go (i + 1) acc
             else if c == '(' then go (i + 1) (CTLParen : acc)
             else if c == ')' then go (i + 1) (CTRParen : acc)
             else if c == ',' then go (i + 1) (CTComma : acc)
             else if c == '+' then go (i + 1) (CTPlus : acc)
             else if c == '-' then go (i + 1) (CTMinus : acc)
             else if c == '*' then go (i + 1) (CTMul : acc)
             else if c == '/' then go (i + 1) (CTDiv : acc)
             else if c == '%' then go (i + 1) (CTMod : acc)
             else if c == '|' && i + 1 < n && strAt s (i + 1) == '|' then go (i + 2) (CTOr : acc)
             else if c == '&' && i + 1 < n && strAt s (i + 1) == '&' then go (i + 2) (CTAnd : acc)
             else if c == '=' && i + 1 < n && strAt s (i + 1) == '=' then go (i + 2) (CTEq : acc)
             else if c == '!' && i + 1 < n && strAt s (i + 1) == '=' then go (i + 2) (CTNe : acc)
             else if c == '!' then go (i + 1) (CTNot : acc)
             else if c == '<' && i + 1 < n && strAt s (i + 1) == '=' then go (i + 2) (CTLe : acc)
             else if c == '<' then go (i + 1) (CTLt : acc)
             else if c == '>' && i + 1 < n && strAt s (i + 1) == '=' then go (i + 2) (CTGe : acc)
             else if c == '>' then go (i + 1) (CTGt : acc)
             else if isDigit c then
               let scanNum j = if j < n && (isAlphaNum (strAt s j)) then scanNum (j + 1) else j
                   j = scanNum i
                   v = case parseIntStr (strSlice s i (j - i)) of { Just k -> k; Nothing -> 0 }
               in go j (CTInt v : acc)
             else if isCppIdentStart c then
               let scanId j = if j < n && isCppIdentChar (strAt s j) then scanId (j + 1) else j
                   j = scanId i
               in go j (CTIdent (strSlice s i (j - i)) : acc)
             else go (i + 1) acc
  in go 0 []

evalMinVersionBase :: Int -> Int -> Int -> Int
evalMinVersionBase maj minV pat =
  -- FastHs compatibility base target: 4.13.0
  let curMaj = 4
      curMin = 13
      curPat = 0
  in if curMaj > maj then 1
     else if curMaj < maj then 0
     else if curMin > minV then 1
     else if curMin < minV then 0
     else if curPat >= pat then 1
     else 0

evalCppExpr :: StrMap Str -> Str -> Bool
evalCppExpr defs raw =
  let toks = lexCppExpr (stripLineComments raw)
      (v, _) = parseOr defs toks
  in v /= 0

parseOr :: StrMap Str -> [CppTok] -> (Int, [CppTok])
parseOr defs ts =
  let (a, ts1) = parseAnd defs ts
      go acc (CTOr : r) = let (b, r1) = parseAnd defs r in go (if acc /= 0 || b /= 0 then 1 else 0) r1
      go acc r          = (acc, r)
  in go a ts1

parseAnd :: StrMap Str -> [CppTok] -> (Int, [CppTok])
parseAnd defs ts =
  let (a, ts1) = parseEq defs ts
      go acc (CTAnd : r) = let (b, r1) = parseEq defs r in go (if acc /= 0 && b /= 0 then 1 else 0) r1
      go acc r           = (acc, r)
  in go a ts1

parseEq :: StrMap Str -> [CppTok] -> (Int, [CppTok])
parseEq defs ts =
  let (a, ts1) = parseRel defs ts
      go acc (CTEq : r) = let (b, r1) = parseRel defs r in go (if acc == b then 1 else 0) r1
      go acc (CTNe : r) = let (b, r1) = parseRel defs r in go (if acc /= b then 1 else 0) r1
      go acc r          = (acc, r)
  in go a ts1

parseRel :: StrMap Str -> [CppTok] -> (Int, [CppTok])
parseRel defs ts =
  let (a, ts1) = parseAdd defs ts
      go acc (CTLt : r) = let (b, r1) = parseAdd defs r in go (if acc < b then 1 else 0) r1
      go acc (CTLe : r) = let (b, r1) = parseAdd defs r in go (if acc <= b then 1 else 0) r1
      go acc (CTGt : r) = let (b, r1) = parseAdd defs r in go (if acc > b then 1 else 0) r1
      go acc (CTGe : r) = let (b, r1) = parseAdd defs r in go (if acc >= b then 1 else 0) r1
      go acc r          = (acc, r)
  in go a ts1

parseAdd :: StrMap Str -> [CppTok] -> (Int, [CppTok])
parseAdd defs ts =
  let (a, ts1) = parseMul defs ts
      go acc (CTPlus : r)  = let (b, r1) = parseMul defs r in go (acc + b) r1
      go acc (CTMinus : r) = let (b, r1) = parseMul defs r in go (acc - b) r1
      go acc r             = (acc, r)
  in go a ts1

parseMul :: StrMap Str -> [CppTok] -> (Int, [CppTok])
parseMul defs ts =
  let (a, ts1) = parseUnary defs ts
      go acc (CTMul : r) = let (b, r1) = parseUnary defs r in go (acc * b) r1
      go acc (CTDiv : r) = let (b, r1) = parseUnary defs r in go (if b == 0 then 0 else quot acc b) r1
      go acc (CTMod : r) = let (b, r1) = parseUnary defs r in go (if b == 0 then 0 else rem acc b) r1
      go acc r           = (acc, r)
  in go a ts1

parseUnary :: StrMap Str -> [CppTok] -> (Int, [CppTok])
parseUnary defs (CTNot : r)   = let (v, r1) = parseUnary defs r in (if v == 0 then 1 else 0, r1)
parseUnary defs (CTMinus : r) = let (v, r1) = parseUnary defs r in (negate v, r1)
parseUnary defs (CTPlus : r)  = parseUnary defs r
parseUnary defs ts            = parseAtom defs ts

parseAtom :: StrMap Str -> [CppTok] -> (Int, [CppTok])
parseAtom _ (CTInt n : r) = (n, r)
parseAtom defs (CTLParen : r) =
  let (v, r1) = parseOr defs r
  in case r1 of
       (CTRParen : r2) -> (v, r2)
       _               -> (v, r1)
parseAtom defs (CTIdent nm : r) =
  if strEq nm "defined" then
    case r of
      (CTLParen : CTIdent m : CTRParen : r2) -> (if smMember m defs then 1 else 0, r2)
      (CTIdent m : r2)                       -> (if smMember m defs then 1 else 0, r2)
      _                                      -> (0, r)
  else if strStartsWith "MIN_VERSION_" nm then
    case r of
      (CTLParen : r1) ->
        let (a, r2) = parseOr defs r1
            r2' = case r2 of { (CTComma : x) -> x; _ -> r2 }
            (b, r3) = parseOr defs r2'
            r3' = case r3 of { (CTComma : x) -> x; _ -> r3 }
            (c, r4) = parseOr defs r3'
            r5 = case r4 of { (CTRParen : x) -> x; _ -> r4 }
            v = if strEq nm "MIN_VERSION_base" then evalMinVersionBase a b c else 0
        in (v, r5)
      _ -> (0, r)
  else
    case smLookup nm defs of
      Just val ->
        case parseIntStr (trimBoth val) of
          Just k  -> (k, r)
          Nothing -> (if strNull (trimBoth val) then 0 else 1, r)
      Nothing -> (0, r)
parseAtom _ r = (0, r)

-- =========================================================================
-- Token-Aware Macro Expansion on Active Lines
-- =========================================================================

expandMacrosLine :: StrMap Str -> Str -> Str
expandMacrosLine defs s =
  if smSize defs <= 1 then s
  else
    let n = strLen s
        go i acc =
          if i >= n then strConcat (reverse acc)
          else
            let c = strAt s i
            in if c == '-' && i + 1 < n && strAt s (i + 1) == '-' then
                 strConcat (reverse (strDrop i s : acc))
               else if c == '"' then
                 let scanStr j =
                       if j >= n then n
                       else if strAt s j == '\\' && j + 1 < n then scanStr (j + 2)
                       else if strAt s j == '"' then j + 1
                       else scanStr (j + 1)
                     j = scanStr (i + 1)
                 in go j (strSlice s i (j - i) : acc)
               else if c == '\'' && i + 1 < n then
                 let scanChr j =
                       if j >= n then n
                       else if strAt s j == '\\' && j + 1 < n then scanChr (j + 2)
                       else if strAt s j == '\'' then j + 1
                       else scanChr (j + 1)
                     -- Only treat as char literal if not an identifier prime like x'
                     prevId = i > 0 && isCppIdentChar (strAt s (i - 1))
                 in if prevId then go (i + 1) ("'" : acc)
                    else
                      let j = scanChr (i + 1)
                      in go j (strSlice s i (j - i) : acc)
               else if isCppIdentStart c then
                 let scanId j = if j < n && isCppIdentChar (strAt s j) then scanId (j + 1) else j
                     j = scanId i
                     ident = strSlice s i (j - i)
                     rep = case smLookup ident defs of
                             Just val ->
                               if strEq ident "__FASTHS__" || strEq ident "__GLASGOW_HASKELL__" then ident
                               else val
                             Nothing -> ident
                 in go j (rep : acc)
               else
                 let scanOther j =
                       if j >= n then j
                       else
                         let cj = strAt s j
                         in if isCppIdentStart cj || cj == '"' || cj == '\'' || cj == '-' then j
                            else scanOther (j + 1)
                     j = scanOther (i + 1)
                 in go j (strSlice s i (j - i) : acc)
    in go 0 []

-- =========================================================================
-- Main File Preprocessor (with #include support)
-- =========================================================================

splitLinesRaw :: Str -> [Str]
splitLinesRaw s =
  let n = strLen s
      go i start acc =
        if i >= n then reverse (strSlice s start (n - start) : acc)
        else if strAt s i == '\n' then go (i + 1) (i + 1) (strSlice s start (i - start) : acc)
        else go (i + 1) start acc
  in if n == 0 then [] else go 0 0 []

-- Frame: (parentActive, curActive, anyTaken)
data CppFrame = CppFrame Bool Bool Bool

isActiveStk :: [CppFrame] -> Bool
isActiveStk [] = True
isActiveStk (CppFrame _ cur _ : _) = cur

parseDefine :: Str -> (Str, Str)
parseDefine rest =
  let t = trimLeft (stripLineComments rest)
      n = strLen t
      scanId i = if i < n && isCppIdentChar (strAt t i) then scanId (i + 1) else i
      j = scanId 0
      nm = strTake j t
      val = trimBoth (strDrop j t)
  in (nm, if strNull val then "1" else val)

parseIncludePath :: Str -> Maybe Str
parseIncludePath rest =
  let t = trimBoth (stripLineComments rest)
      n = strLen t
  in if n >= 2 && strAt t 0 == '"' then
       let scan i = if i < n && strAt t i /= '"' then scan (i + 1) else i
           j = scan 1
       in if j < n then Just (strSlice t 1 (j - 1)) else Nothing
     else Nothing

preprocessSource :: StrMap Str -> Str -> Str -> IO Str
preprocessSource defs0 path src =
  if not (needsCpp src) then return src
  else do
    (outLines, _) <- preprocessLines defs0 path (splitLinesRaw src)
    return (unlines outLines)

preprocessLines :: StrMap Str -> Str -> [Str] -> IO ([Str], StrMap Str)
preprocessLines defs0 path rawLines = go rawLines 1 defs0 [] []
  where
    curDir = takeDir path
    joinCont l [] = (l, [], 0)
    joinCont l (nxt : rs) =
      let n = strLen l
      in if n > 0 && strAt l (n - 1) == '\\' then
           let (full, remLines, extra) = joinCont (strAppend (strTake (n - 1) l) nxt) rs
           in (full, remLines, extra + 1)
         else (l, nxt : rs, 0)
    go [] _ defs _ acc = return (reverse acc, defs)
    go (l0 : rs0) lineNo defs stk acc =
      let t0 = trimLeft l0
          active = isActiveStk stk
      in if isDirectiveLine t0 then
           let (fullLine, rs, extraLines) = joinCont t0 rs0
               padAcc = replicate extraLines "" ++ ("" : acc)
               nextLn = lineNo + 1 + extraLines
           in if strStartsWith "#ifdef " fullLine || strStartsWith "#ifdef\t" fullLine then
                let nm = fst (parseDefine (strDrop 7 fullLine))
                    cond = active && smMember nm defs
                in go rs nextLn defs (CppFrame active cond cond : stk) padAcc
              else if strStartsWith "#ifndef " fullLine || strStartsWith "#ifndef\t" fullLine then
                let nm = fst (parseDefine (strDrop 8 fullLine))
                    cond = active && not (smMember nm defs)
                in go rs nextLn defs (CppFrame active cond cond : stk) padAcc
              else if strStartsWith "#if " fullLine || strStartsWith "#if(" fullLine || strStartsWith "#if\t" fullLine then
                let expr = strDrop 3 fullLine
                    cond = active && evalCppExpr defs expr
                in go rs nextLn defs (CppFrame active cond cond : stk) padAcc
              else if strStartsWith "#elif " fullLine || strStartsWith "#elif(" fullLine || strStartsWith "#elif\t" fullLine then
                case stk of
                  (CppFrame pAct _ taken : stkRest) ->
                    let expr = strDrop 5 fullLine
                        cond = pAct && not taken && evalCppExpr defs expr
                    in go rs nextLn defs (CppFrame pAct cond (taken || cond) : stkRest) padAcc
                  [] -> dieLoc (SLoc path lineNo 1) "CPP #elif without matching #if"
              else if strEq fullLine "#else" || strStartsWith "#else " fullLine || strStartsWith "#else\t" fullLine || strStartsWith "#else/" fullLine then
                case stk of
                  (CppFrame pAct _ taken : stkRest) ->
                    let cond = pAct && not taken
                    in go rs nextLn defs (CppFrame pAct cond True : stkRest) padAcc
                  [] -> dieLoc (SLoc path lineNo 1) "CPP #else without matching #if"
              else if strEq fullLine "#endif" || strStartsWith "#endif " fullLine || strStartsWith "#endif\t" fullLine || strStartsWith "#endif/" fullLine then
                case stk of
                  (_ : stkRest) -> go rs nextLn defs stkRest padAcc
                  [] -> dieLoc (SLoc path lineNo 1) "CPP #endif without matching #if"
              else if not active then
                go rs nextLn defs stk padAcc
              else if strStartsWith "#define " fullLine || strStartsWith "#define\t" fullLine then
                let (nm, val) = parseDefine (strDrop 8 fullLine)
                    defs1 = if strNull nm then defs else smInsert nm val defs
                in go rs nextLn defs1 stk padAcc
              else if strStartsWith "#undef " fullLine || strStartsWith "#undef\t" fullLine then
                let nm = fst (parseDefine (strDrop 7 fullLine))
                    defs1 = smFromList (filter (\(k, _) -> not (strEq k nm)) (smToList defs))
                in go rs nextLn defs1 stk padAcc
              else if strStartsWith "#include " fullLine || strStartsWith "#include\t" fullLine then
                case parseIncludePath (strDrop 9 fullLine) of
                  Nothing -> dieLoc (SLoc path lineNo 1) (strAppend "invalid #include directive: " fullLine)
                  Just rel -> do
                    let incPath = pathJoin curDir rel
                    incSrc <- readFile incPath
                    (incLines, defs1) <- preprocessLines defs incPath (splitLinesRaw incSrc)
                    go rs nextLn defs1 stk (reverse incLines ++ acc)
              else if strStartsWith "#error" fullLine then
                dieLoc (SLoc path lineNo 1) (strAppend "CPP #error: " (trimBoth (strDrop 6 fullLine)))
              else
                go rs nextLn defs stk padAcc
         else if active then
           go rs0 (lineNo + 1) defs stk (expandMacrosLine defs l0 : acc)
         else
           go rs0 (lineNo + 1) defs stk ("" : acc)
