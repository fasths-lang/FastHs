module Fhs.Layout where
import Fhs.Util
import Fhs.Lexer

-- Layout frame: (kind, col, parenDepth, ifDepth)
-- kind: 0 = Explicit '{', 1 = Module, 2 = Where, 3 = Let, 4 = Do, 5 = Of,
--       6 = Guard-Let (awaiting '='), 7 = Guard-Let (in RHS)
data LFrame = LFrame Int Int Int Int

isImplicit :: LFrame -> Bool
isImplicit (LFrame k _ _ _) = k /= 0

isLetKind :: Int -> Bool
isLetKind k = k == 3 || k == 6 || k == 7

frameKind :: LFrame -> Int
frameKind (LFrame k _ _ _) = k

frameCol :: LFrame -> Int
frameCol (LFrame _ c _ _) = c

framePDepth :: LFrame -> Int
framePDepth (LFrame _ _ p _) = p

frameIDepth :: LFrame -> Int
frameIDepth (LFrame _ _ _ i) = i

topImplCol :: Int -> [LFrame] -> Int
topImplCol _ [] = 0
topImplCol pd (f:fs) =
  if isImplicit f && framePDepth f == pd then frameCol f else 0

topImplKind :: Int -> [LFrame] -> Int
topImplKind _ [] = 0
topImplKind pd (f:fs) =
  if isImplicit f && framePDepth f == pd then frameKind f else 0

-- Close implicit blocks at current parenDepth with col < frameCol
popDedent :: SLoc -> Int -> Int -> [LFrame] -> [Token] -> ([LFrame], [Token])
popDedent loc c pd (f:fs) acc =
  if isImplicit f && framePDepth f == pd && c < frameCol f
  then popDedent loc c pd fs (Token loc TkRBrace : acc)
  else (f:fs, acc)
popDedent _ _ _ [] acc = ([], acc)

-- Close implicit Do/Of/Let blocks at current parenDepth with col <= frameCol (for 'where')
popForWhere :: SLoc -> Int -> Int -> [LFrame] -> [Token] -> ([LFrame], [Token])
popForWhere loc c pd (f:fs) acc =
  let k = frameKind f
  in if isImplicit f && framePDepth f == pd && (isLetKind k || k == 4 || k == 5) && c <= frameCol f
     then popForWhere loc c pd fs (Token loc TkRBrace : acc)
     else (f:fs, acc)
popForWhere _ _ _ [] acc = ([], acc)

-- Check whether an implicit Let frame exists at current parenDepth above any explicit '{'
hasImplLet :: Int -> [LFrame] -> Bool
hasImplLet _ [] = False
hasImplLet pd (f:fs) =
  if not (isImplicit f) || framePDepth f /= pd then False
  else if isLetKind (frameKind f) then True
  else hasImplLet pd fs

-- Close implicit blocks up to and including nearest Let at current parenDepth
popUntilLet :: SLoc -> Int -> [LFrame] -> [Token] -> ([LFrame], [Token])
popUntilLet _ _ [] acc = ([], acc)
popUntilLet loc pd (f:fs) acc =
  if not (isImplicit f) || framePDepth f /= pd then (f:fs, acc)
  else if isLetKind (frameKind f)
       then (fs, Token loc TkRBrace : acc)
       else popUntilLet loc pd fs (Token loc TkRBrace : acc)

-- Check whether a guard-let RHS frame (kind == 7) exists at pd == 0 above any explicit '{'
hasGuardLetRhs :: [LFrame] -> Bool
hasGuardLetRhs [] = False
hasGuardLetRhs (f:fs) =
  if not (isImplicit f) || framePDepth f /= 0 then False
  else if frameKind f == 7 then True
  else if frameKind f == 6 then False
  else hasGuardLetRhs fs

-- Close implicit blocks up to and including nearest Guard-Let RHS (kind == 7) at pd == 0
popUntilGuardLetRhs :: SLoc -> [LFrame] -> [Token] -> ([LFrame], [Token])
popUntilGuardLetRhs _ [] acc = ([], acc)
popUntilGuardLetRhs loc (f:fs) acc =
  if not (isImplicit f) || framePDepth f /= 0 then (f:fs, acc)
  else if frameKind f == 7
       then (fs, Token loc TkRBrace : acc)
       else popUntilGuardLetRhs loc fs (Token loc TkRBrace : acc)

setTopKind :: Int -> [LFrame] -> [LFrame]
setTopKind k (LFrame _ c p i : fs) = LFrame k c p i : fs
setTopKind _ [] = []

-- Peek after '|' to distinguish '->' guards (MultiWayIf/case) from '=' guards
isArrowGuard :: [Token] -> Bool
isArrowGuard ts0 =
  let go _ _ [] = False
      go d lam (Token _ k : r) =
        if d == 0 then
          case k of
            TkRArrow    -> if lam then go 0 False r else True
            TkEq        -> False
            TkPipe      -> False
            TkSemi      -> False
            TkRBrace    -> False
            TkWhere     -> False
            TkDColon    -> False
            TkEOF       -> False
            TkBackslash -> go 0 True r
            TkLet       ->
              case r of
                (Token (SLoc _ l0 c0) _ : _) -> skipLet 0 c0 l0 False r
                [] -> False
            TkLParen    -> go 1 lam r
            TkLBrack    -> go 1 lam r
            TkLBrace    -> go 1 lam r
            _           -> go 0 lam r
        else
          case k of
            TkLParen -> go (d + 1) lam r
            TkLBrack -> go (d + 1) lam r
            TkLBrace -> go (d + 1) lam r
            TkRParen -> go (d - 1) lam r
            TkRBrack -> go (d - 1) lam r
            TkRBrace -> go (d - 1) lam r
            TkEOF    -> False
            _        -> go d lam r
      skipLet _ _ _ _ [] = False
      skipLet d lCol pLine seenEq ts@(Token (SLoc _ ln cl) k : r) =
        if d == 0 then
          if ln > pLine && cl < lCol then go 0 False ts
          else
            let seenEq1 = if ln > pLine && cl == lCol then False else seenEq
            in case k of
                 TkComma  -> go 0 False r
                 TkIn     -> go 0 False r
                 TkSemi   -> skipLet 0 lCol ln False r
                 TkEq     -> if seenEq1 then False else skipLet 0 lCol ln True r
                 TkRArrow -> True
                 TkPipe   -> False
                 TkWhere  -> False
                 TkDColon -> False
                 TkEOF    -> False
                 TkLParen -> skipLet 1 lCol ln seenEq1 r
                 TkLBrack -> skipLet 1 lCol ln seenEq1 r
                 TkLBrace -> skipLet 1 lCol ln seenEq1 r
                 _        -> skipLet 0 lCol ln seenEq1 r
        else
          case k of
            TkLParen -> skipLet (d + 1) lCol ln seenEq r
            TkLBrack -> skipLet (d + 1) lCol ln seenEq r
            TkLBrace -> skipLet (d + 1) lCol ln seenEq r
            TkRParen -> skipLet (d - 1) lCol ln seenEq r
            TkRBrack -> skipLet (d - 1) lCol ln seenEq r
            TkRBrace -> skipLet (d - 1) lCol ln seenEq r
            TkEOF    -> False
            _        -> skipLet d lCol ln seenEq r
  in go 0 False ts0

-- Close implicit blocks at current parenDepth (for ), ], ,)
popAtPDepth :: SLoc -> Int -> [LFrame] -> [Token] -> ([LFrame], [Token])
popAtPDepth _ _ [] acc = ([], acc)
popAtPDepth loc pd (f:fs) acc =
  if isImplicit f && frameKind f /= 1 && framePDepth f == pd
  then popAtPDepth loc pd fs (Token loc TkRBrace : acc)
  else (f:fs, acc)

-- Close implicit blocks at current (parenDepth, ifDepth) for then/else
popAtIfDepth :: SLoc -> Int -> Int -> [LFrame] -> [Token] -> ([LFrame], [Token])
popAtIfDepth _ _ _ [] acc = ([], acc)
popAtIfDepth loc pd idp (f:fs) acc =
  if isImplicit f && frameKind f /= 1 && framePDepth f == pd && frameIDepth f == idp
  then popAtIfDepth loc pd idp fs (Token loc TkRBrace : acc)
  else (f:fs, acc)

-- Close implicit blocks inside an explicit '}' until matching Explicit frame
popToExplicit :: SLoc -> [LFrame] -> [Token] -> ([LFrame], [Token])
popToExplicit _ [] acc = ([], acc)
popToExplicit loc (f:fs) acc =
  if isImplicit f
  then popToExplicit loc fs (Token loc TkRBrace : acc)
  else (fs, acc)

-- Close all remaining implicit blocks at EOF
popAllImplicit :: SLoc -> [LFrame] -> [Token] -> ([LFrame], [Token])
popAllImplicit _ [] acc = ([], acc)
popAllImplicit loc (f:fs) acc =
  if isImplicit f
  then popAllImplicit loc fs (Token loc TkRBrace : acc)
  else (f:fs, acc)

noSemiBefore :: TokKind -> Bool
noSemiBefore TkIn     = True
noSemiBefore TkThen   = True
noSemiBefore TkElse   = True
noSemiBefore TkWhere  = True
noSemiBefore TkRParen = True
noSemiBefore TkRBrack = True
noSemiBefore TkRBrace = True
noSemiBefore TkComma  = True
noSemiBefore _        = False

applyLayout :: [Token] -> [Token]
applyLayout [] = []
applyLayout toks@(Token loc0 k0 : _) =
  let initPending =
        case k0 of
          TkModule -> 0
          TkLBrace -> 0
          _        -> 1   -- implicit module body block
      -- State: (toks, prevLine, pendingKind, stack, pDepth, iDepth, guardMode, inData, inLam, outAcc)
      go [] _ _ stk _ _ _ _ _ acc =
        let (_, acc1) = popAllImplicit loc0 stk acc
        in reverse acc1

      go ts@(tok@(Token loc@(SLoc _ line col) kind) : rest) prevLine pend stk pd idp gm inD inL acc =
        if pend /= 0
        then
          case kind of
            TkLBrace ->
              go rest line 0 (LFrame 0 0 pd idp : stk) pd idp gm inD inL (tok : acc)
            TkEOF ->
              let acc1 = Token loc TkRBrace : Token loc TkLBrace : acc
              in go ts prevLine 0 stk pd idp gm inD inL acc1
            _ ->
              let encCol = topImplCol pd stk
              in if col <= encCol
                 then
                   -- Empty layout block; re-process tok with pend = 0
                   let acc1 = Token loc TkRBrace : Token loc TkLBrace : acc
                   in go ts prevLine 0 stk pd idp gm inD inL acc1
                 else
                   -- Open new implicit layout block at col and emit tok without dedent/semi
                   let stk1 = LFrame pend col pd idp : stk
                       acc1 = Token loc TkLBrace : acc
                   in emitTok tok rest line stk1 pd idp gm inD inL acc1
        else
          case kind of
            TkEOF ->
              let (_, acc1) = popAllImplicit loc stk acc
              in reverse (tok : acc1)
            TkIn ->
              let (stk1, acc1) =
                    if hasImplLet pd stk
                    then popUntilLet loc pd stk acc
                    else (stk, acc)
              in go rest line 0 stk1 pd idp gm inD inL (tok : acc1)
            _ ->
              let (stk1, acc1, gm1, inD1) =
                    if line > prevLine
                    then
                      let (sA, aA) = popDedent loc col pd stk acc
                          (sB, aB) =
                            case kind of
                              TkWhere -> popForWhere loc col pd sA aA
                              _       -> (sA, aA)
                      in case sB of
                           (topF : _) ->
                             if isImplicit topF && framePDepth topF == pd && col == frameCol topF && not (noSemiBefore kind)
                             then
                               let k = frameKind topF
                                   sC = if k == 7 then setTopKind 6 sB else sB
                                   inD' = if k == 1 || k == 2 then False else inD
                                   gm' = if k == 1 || k == 2 || k == 5 then 0 else gm
                               in (sC, Token loc TkSemi : aB, gm', inD')
                             else (sB, aB, gm, inD)
                           [] -> (sB, aB, gm, inD)
                    else (stk, acc, gm, inD)
              in emitTok tok rest line stk1 pd idp gm1 inD1 inL acc1

      emitTok tok@(Token loc kind) rest line stk pd idp gm inD inL acc =
        case kind of
          TkIn ->
            let (stk1, acc1) =
                  if hasImplLet pd stk
                  then popUntilLet loc pd stk acc
                  else (stk, acc)
            in go rest line 0 stk1 pd idp gm inD inL (tok : acc1)
          TkRParen ->
            let (stk1, acc1) = popAtPDepth loc pd stk acc
                pd1 = if pd > 0 then pd - 1 else 0
            in go rest line 0 stk1 pd1 idp gm inD inL (tok : acc1)
          TkRBrack ->
            let (stk1, acc1) = popAtPDepth loc pd stk acc
                pd1 = if pd > 0 then pd - 1 else 0
            in go rest line 0 stk1 pd1 idp gm inD inL (tok : acc1)
          TkComma ->
            if pd > 0 then
              let (stk1, acc1) = popAtPDepth loc pd stk acc
              in go rest line 0 stk1 pd idp gm inD inL (tok : acc1)
            else if gm /= 0 && hasGuardLetRhs stk then
              let (stk1, acc1) = popUntilGuardLetRhs loc stk acc
              in go rest line 0 stk1 pd idp gm inD inL (tok : acc1)
            else
              go rest line 0 stk pd idp gm inD inL (tok : acc)
          TkThen ->
            let (stk1, acc1) = popAtIfDepth loc pd idp stk acc
            in go rest line 0 stk1 pd idp gm inD inL (tok : acc1)
          TkElse ->
            let (stk1, acc1) = popAtIfDepth loc pd idp stk acc
                idp1 = if idp > 0 then idp - 1 else 0
            in go rest line 0 stk1 pd idp1 gm inD inL (tok : acc1)
          TkRBrace ->
            let (stk1, acc1) = popToExplicit loc stk acc
            in go rest line 0 stk1 pd idp gm inD inL (tok : acc1)
          TkLParen ->
            go rest line 0 stk (pd + 1) idp gm inD inL (tok : acc)
          TkLBrack ->
            go rest line 0 stk (pd + 1) idp gm inD inL (tok : acc)
          TkLBrace ->
            go rest line 0 (LFrame 0 0 pd idp : stk) pd idp gm inD inL (tok : acc)
          TkIf ->
            case rest of
              (Token _ TkPipe : _) ->
                go rest line 0 stk pd idp 2 inD inL (tok : acc)
              _ ->
                go rest line 0 stk pd (idp + 1) gm inD inL (tok : acc)
          TkData ->
            go rest line 0 stk pd idp 0 True False (tok : acc)
          TkDeriving ->
            go rest line 0 stk pd idp 0 False inL (tok : acc)
          TkPipe ->
            if pd == 0 && not inD then
              let gm1 = if gm == 2 || topImplKind 0 stk == 5 || isArrowGuard rest then 2 else 1
              in go rest line 0 stk pd idp gm1 inD inL (tok : acc)
            else
              go rest line 0 stk pd idp gm inD inL (tok : acc)
          TkBackslash ->
            case rest of
              (Token cloc@(SLoc _ cline _) TkCase : rest2) ->
                go rest2 cline 5 stk pd idp gm inD False (Token cloc TkCase : tok : acc)
              _ ->
                go rest line 0 stk pd idp gm inD True (tok : acc)
          TkSemi ->
            if pd == 0 && topImplKind 0 stk == 7 then
              go rest line 0 (setTopKind 6 stk) pd idp gm inD inL (tok : acc)
            else
              let inD1 = if pd == 0 && (topImplKind 0 stk == 1 || topImplKind 0 stk == 2) then False else inD
                  gm1 = if pd == 0 && topImplKind 0 stk /= 6 && topImplKind 0 stk /= 7 then 0 else gm
              in go rest line 0 stk pd idp gm1 inD1 inL (tok : acc)
          TkEq ->
            if pd == 0 && topImplKind 0 stk == 6 then
              go rest line 0 (setTopKind 7 stk) pd idp gm inD inL (tok : acc)
            else if pd == 0 && gm == 1 && hasGuardLetRhs stk then
              let (stk1, acc1) = popUntilGuardLetRhs loc stk acc
              in go rest line 0 stk1 pd idp 0 inD inL (tok : acc1)
            else
              let gm1 = if pd == 0 && gm == 1 then 0 else gm
              in go rest line 0 stk pd idp gm1 inD inL (tok : acc)
          TkRArrow ->
            if inL then
              go rest line 0 stk pd idp gm inD False (tok : acc)
            else if pd == 0 && gm == 2 && hasGuardLetRhs stk then
              let (stk1, acc1) = popUntilGuardLetRhs loc stk acc
              in go rest line 0 stk1 pd idp 0 inD inL (tok : acc1)
            else
              let gm1 = if pd == 0 && gm == 2 && topImplKind 0 stk == 5 then 0 else gm
              in go rest line 0 stk pd idp gm1 inD inL (tok : acc)
          TkWhere ->
            go rest line 2 stk pd idp 0 False False (tok : acc)
          TkLet ->
            let letK = if gm /= 0 && pd == 0 then 6 else 3
            in go rest line letK stk pd idp gm inD inL (tok : acc)
          TkDo ->
            go rest line 4 stk pd idp gm inD inL (tok : acc)
          TkOf ->
            go rest line 5 stk pd idp gm inD inL (tok : acc)
          _ ->
            go rest line 0 stk pd idp gm inD inL (tok : acc)
  in go toks 0 initPending [] 0 0 0 False False []
