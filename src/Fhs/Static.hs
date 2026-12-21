module Fhs.Static where
import Fhs.Util
import Fhs.Syntax
import Fhs.StrMap

-- Checked functions, lexical closures and partial applications over indices. Only this syntax is ever
-- interpreted. There is no route to the term evaluator or foreign code.
data Statics = Statics (StrMap [Str]) (StrMap Decl)
type KindUses = [(Str,Str)]

staticHead :: PType -> [PType] -> (PType,[PType])
staticHead (PTApp _ a b) xs = staticHead a (b:xs)
staticHead t xs = (t,xs)

staticCtor :: PType -> Maybe QName
staticCtor (PTCon _ q) = Just q
staticCtor (PTTag _ q) = Just q
staticCtor _ = Nothing

staticLimbs :: Int
staticLimbs = 32

staticNat :: SLoc -> Integer -> Integer
staticNat loc n@(Integer _ ds) =
  if length ds > staticLimbs then dieLoc loc "static Nat exceeds 32 limbs" else n

staticLiteral :: SLoc -> Str -> Integer
staticLiteral loc s =
  if strLen s > 1024 then dieLoc loc "static Nat literal too long"
  else staticNat loc (integerFromStr s)

-- Templates describe the parameter and checked recursive field roles.
-- The string keys are private and cannot be written as source names.
-- "0" denotes a value slot. A constructor slot records its argument
-- kinds recursively, so equal arity alone never licenses substitution.
slotArities :: StrMap [Str] -> Str -> [Str]
slotArities table h =
  case smLookup (slotKey h) table of
    Just slots -> slots
    _ -> case smLookup (arityKey h) table of { Just vs -> map (\_ -> "0") vs; _ -> [] }

kindArguments :: StrMap [Str] -> (Str -> Bool) -> Str -> Bool
kindArguments table valid k =
  let slots = slotArities table (kindHead k)
      args = kindArgs k
      check ("0",a) = valid a
      check (sig,a) =
        let h = kindHead a
            supplied = kindArgs a
            sub = slotArities table h
            remaining = drop (length supplied) sub
        in smMember (strAppend "$shape:" h) table && not (null remaining) &&
           strEq sig (kindApp "fn" remaining) && all check (zip sub supplied)
  in not (null slots) && length slots == length args && all check (zip slots args)

kindTags :: StrMap [Str] -> Str -> [Str]
kindTags enums k =
  let tags key = case smLookup key enums of { Just cs -> cs; Nothing -> [] }
      valid w = strEq w "Nat" || kindParameter w || not (null (kindTags enums w))
      args = kindArgs k
  in if null args then tags k
     else if kindArguments enums valid k then tags (strAppend "$shape:" (kindHead k)) else []

fieldKinds :: StrMap [Str] -> Str -> Str -> [Str]
fieldKinds table k c =
  case smLookup (fieldKey c) table of
    Just roles -> map (indexFieldKind k) roles
    Nothing -> []

-- Keep every call, including calls nested in discarded arguments.
type StaticCalls = [(Str,[PType])]
type StaticEdge = (Str,Str,[PType],[PType])

-- Separate the consumed prefix from the remaining function kind.
-- A family may be partially applied or itself return a function.
staticSignature :: SLoc -> [Str] -> Str -> Int -> ([Str],Str)
staticSignature loc params result n =
  let arrow a b = kindApp "$arrow" [a,b]
      consume 0 args k = (reverse args,k)
      consume m args k = case kindArgs k of
        [a,b] | strEq (kindHead k) "$arrow" -> consume (m-1) (a:args) b
        _ -> dieLoc loc "type family application arity mismatch"
  in if n <= length params then (take n params,foldr arrow result (drop n params))
     else consume (n-length params) (reverse params) result

-- A type family may quantify the element kind of a structural input.
-- Infer an instantiation for this call alone. Recheck every field and
-- occurrence at that instantiation, including arguments ignored at run time.
callKinds :: Statics -> KindUses -> [Str] -> [PType] -> Str -> Str -> ([Str],Str)
callKinds env@(Statics enums defs) known kinds args result expected =
  let match k w | kindParameter k = [(k,w)]
      match k w | payloadKind k && payloadKind w && strEq (kindHead k) (kindHead w) =
        concat [match a b | (a,b) <- zip (kindArgs k) (kindArgs w)]
      match _ _ = []
      evidence k t | null (kindVars k) = []
      evidence k (PTVar _ v) = case lookupStr v known of { Just w -> match k w; _ -> [] }
      evidence k (PTApp _ f x) | isCallback f =
        case staticHead (PTApp (ptypeLoc x) f x) [] of
          (PTVar l v,xs) -> case lookupStr v known of
            Just sig -> match k (snd (staticSignature l [] sig (length xs)))
            _ -> []
          _ -> []
      evidence k (PTNat _ _) = match k "Nat"
      evidence k (PTArith _ _ _ _) = match k "Nat"
      evidence k t = case staticHead t [] of
        (h,xs) -> case staticCtor h of
          Nothing -> []
          Just q ->
            let c = showQName q
                parts w = concat [evidence role x | (role,x) <- zip (fieldKinds enums w c) xs]
                owner = [key | (key,cs) <- smToList enums,not (strStartsWith "$fields:" key),
                               not (strStartsWith "$arity:" key),elemStr c cs]
            in case smLookup c defs of
              Just (DStatic _ _ vs ret _) ->
                let (domains,r) = staticSignature (ptypeLoc t) (map binderKind vs) ret (length xs)
                    (_,actual) = callKinds env known domains xs r ""
                in match k actual
              _ | payloadKind k -> parts k
              _ -> case owner of
                key:_ | strStartsWith "$shape:" key ->
                  let outer = strDrop 7 key
                  in case smLookup (arityKey outer) enums of
                    Just vs ->
                      let pattern = kindApp outer vs
                      in [(k,instantiate (parts pattern) pattern)]
                    _ -> []
                key:_ -> [(k,key)]
                _ -> []
      isCallback (PTApp _ f _) = isCallback f
      isCallback (PTVar _ v) = elemStr v (map fst known)
      isCallback _ = False
      -- First solve the domains supplied by the other operands. Then
      -- propagate the result of each lambda into the remaining slots.
      approximate scope (PTLam _ x t) =
        kindApp "$arrow" ["Nat",approximate ((x,"Nat"):scope) t]
      approximate scope t = case staticHead t [] of
        (PTVar l x,xs) -> case lookupStr x (scope ++ known) of
          Just sig -> snd (staticSignature l [] sig (length xs))
          _ -> "Nat"
        _ -> case evidence "a" t of { (_,w):_ -> w; _ -> "Nat" }
      infer pairs scope k t@(PTLam _ _ _) | kindParameter k = [(k,approximate scope t)]
      infer pairs scope k (PTLam _ x body) = case kindArgs k of
        [a,b] | strEq (kindHead k) "$arrow" -> infer pairs ((x,instantiate pairs a):scope) b body
        _ -> []
      infer pairs scope k t@(PTVar _ x) = case lookupStr x scope of
        Just w -> match k w
        _ -> evidence k t
      infer pairs scope k t = case staticHead t [] of
        (PTVar l x,xs) -> case lookupStr x scope of
          Just sig -> match k (snd (staticSignature l [] sig (length xs)))
          _ -> evidence k t
        _ -> evidence k t
      instantiate pairs = mapKind (\v -> if kindParameter v then
                                 case lookupStr v pairs of { Just w -> w; Nothing -> "Nat" } else v)
      context = if strNull expected then [] else match result expected
      first = context ++ concat [evidence k x | (k,x) <- zip kinds args]
      bindings = first ++ concat [infer first [] k t | (k,t@(PTLam _ _ _)) <- zip kinds args]
  in (map (instantiate bindings) kinds,instantiate bindings result)

checkStaticTerm :: Statics -> KindUses -> Str -> PType -> (KindUses,StaticCalls)
checkStaticTerm env@(Statics enums defs) known expected t =
  let check = checkStaticTerm env known
      loc = ptypeLoc t
      wrong _ = dieLoc loc (strAppend "static index kind mismatch, expected " (displayKind expected))
      merge (vs,ds) (ws,es) = (vs ++ ws,ds ++ es)
      fields ks args calls =
        if length args /= length ks then dieLoc loc "type family application arity mismatch"
        else foldl (\z (k,x) -> merge z (check k x)) ([],calls) (zip ks args)
  in case t of
    PTLam l x body -> case kindArgs expected of
      [a,b] | strEq (kindHead expected) "$arrow" ->
        let (uses,edges) = checkStaticTerm env ((x,a):known) b body
            -- A deferred call cannot use a surrounding predecessor as
            -- a termination witness. Retain every dependency in the SCC.
        in if any (\(y,k) -> strEq x y && not (strEq a k)) uses then dieLoc l "static lambda parameter kind mismatch"
           else (filter (\(y,_) -> not (strEq x y)) uses,[(v,[]) | (v,_) <- edges])
      _ -> wrong ()
    PTVar _ v | strEq (kindHead expected) "$arrow" && not (elemStr v (map fst known)) ->
      dieLoc loc "expected a checked static function"
    PTVar _ v -> ([(v,expected)],[])
    PTNat l s | strEq expected "Nat" -> let _ = staticLiteral l s in ([],[])
    PTArith _ op a b | strEq expected "Nat" && elemStr op ["+","*","/","%"] ->
      let _ = if elemStr op ["/","%"] then checkStaticDivisor b else ()
      in merge (check "Nat" a) (check "Nat" b)
    PTNat _ _ -> wrong ()
    PTArith _ _ _ _ -> wrong ()
    _ -> case staticHead t [] of
      (h@(PTLam _ _ _),args) | not (strEq expected "*") ->
        let slots = [strAppend "arg" (showInt i) | (i,_) <- zipIdx args]
            (domains,_) = callKinds env known slots args "Nat" ""
            sig = foldr (\a b -> kindApp "$arrow" [a,b]) expected domains
        in merge (check sig h) (fields domains args [])
      (PTVar _ v,args) -> case lookupStr v known of
        Just sig | strEq (kindHead sig) "$arrow" ->
          let (domains,r) = staticSignature loc [] sig (length args)
          in if strEq expected r then fields domains args [] else wrong ()
        _ -> dieLoc loc "static application requires a named type family or a function parameter"
      (h,args) -> case staticCtor h of
        Just q ->
          let name = showQName q
          in if elemStr name (kindTags enums expected)
             then fields (fieldKinds enums expected name) args []
             else case smLookup name defs of
               Just (DStatic _ _ vs k _) | not (strEq expected "*") ->
                 let (domains,r) = staticSignature loc (map binderKind vs) k (length args)
                     (ks,actual) = callKinds env known domains args r expected
                 in if length args < length vs && not (strEq (kindHead expected) "$arrow")
                    then dieLoc loc "type family application arity mismatch"
                    else if strEq expected actual then fields ks args [(name,args)] else wrong ()
               _ -> wrong ()
        _ -> dieLoc loc "static application requires a named type family"

-- Static definitions are total on their entire declared domain.
-- A successor (or a product of positive expressions) needs no premise.
checkStaticDivisor :: PType -> ()
checkStaticDivisor t =
  let positive (PTNat l s) = staticLiteral l s > 0
      positive (PTArith _ "+" a b) = positive a || positive b
      positive (PTArith _ "*" a b) = positive a && positive b
      positive _ = False
  in if positive t then () else dieLoc (ptypeLoc t) "index divisor must be a positive literal or provably positive expression"

-- A pattern describes the labels tested along constructor paths. A
-- wildcard leaves every label below it free. Every tested label divides
-- the fraction of covered inputs by the arity of that choice. Disjoint
-- rows cover the entire product exactly when their fractions sum to one.
data StaticCell = AnyLabel | Label Str [StaticCell]

staticPattern :: StrMap [Str] -> Str -> PType -> (StaticCell,KindUses,Integer)
staticPattern enums kind pat =
  let bad p = dieLoc (ptypeLoc p) "expected a variable, Nat literal, positive successor offset or a constructor of the declared index kind"
      -- Expand only bounded offsets. An exact literal terminates in
      -- zero, whereas (k+d) leaves the residual natural unrestricted.
      successors d (cell,uses,weight) =
        if d == 0 then (cell,uses,weight)
        else successors (d-1) (Label "+" [cell],uses,weight*2)
      nat depth l s base =
        let d = staticLiteral l s
        in if d > fromInt (64-depth) then dieLoc l "static pattern nesting exceeds 64"
           else successors (integerToInt d) base
      build depth k p | depth > 64 = dieLoc (ptypeLoc p) "static pattern nesting exceeds 64"
      build depth k p = case p of
        PTVar _ v -> (AnyLabel,[(v,k)],1)
        PTNat l s | strEq k "Nat" -> nat depth l s (Label "0" [],[],2)
        PTArith _ "+" (PTVar _ v) (PTNat l s) | strEq k "Nat" && staticLiteral l s > 0 ->
          nat depth l s (AnyLabel,[(v,"Nat")],1)
        _ -> case staticHead p [] of
          (h,args) -> case staticCtor h of
            Just q | elemStr (showQName q) (kindTags enums k) ->
              let ks = fieldKinds enums k (showQName q)
                  parts = map (\(w,x) -> build (depth+1) w x) (zip ks args)
                  fields = [cell | (cell,_,_) <- parts]
                  vars = concat [vs | (_,vs,_) <- parts]
                  choices = fromInt (length (kindTags enums k))
                  denominator = foldl (*) choices [d | (_,_,d) <- parts]
              in if length args == length ks then (Label (showQName q) fields,vars,denominator)
                 else dieLoc (ptypeLoc p) "static constructor pattern arity mismatch"
            _ -> bad p
  in build 0 kind pat

staticOverlap :: (StaticCell,StaticCell) -> Bool
staticOverlap (Label x xs,Label y ys) = strEq x y && all staticOverlap (zip xs ys)
staticOverlap _ = True

-- 1 means strictly smaller, 0 identical, -1 unknown. Use the natural
-- number itself or the height of a constructor tree as the measure.
staticDescent :: PType -> PType -> Int
staticDescent p a =
  let same (PTVar _ x,PTVar _ y) = strEq x y
      same (PTNat _ x,PTNat _ y) = strEq x y
      same (PTArith _ op x y,PTArith _ f u v) = strEq op f && same (x,u) && same (y,v)
      same (PTApp _ x y,PTApp _ u v) = same (x,u) && same (y,v)
      same (x,y) = case (staticCtor x,staticCtor y) of
                     (Just q,Just r) -> strEq (showQName q) (showQName r)
                     _ -> False
      children = case p of
        PTArith _ "+" x _ -> [x]
        _ -> snd (staticHead p [])
      smaller (PTArith _ "+" (PTVar _ x) (PTNat l s)) (PTArith _ "+" (PTVar _ y) (PTNat q d)) =
        strEq x y && staticLiteral q d < staticLiteral l s
      smaller _ _ = False
  in if same (p,a) then 0 else if smaller p a || any (\x -> staticDescent x a >= 0) children then 1 else (-1)

-- Find a common weakly decreasing column inside each cyclic component.
-- Remove strictly decreasing edges and repeat on the residual cycles.
-- Acyclic transitions need no descent (a finite function-order rank).
checkTermination :: StrMap Decl -> [StaticEdge] -> ()
checkTermination defs edges =
  let decl n = case smLookup n defs of
        Just (DStatic l _ vs _ _) -> (l,map binderKind vs)
        _ -> die "unknown static call"
      visit names es =
        let numbered = zipIdx names
            number n = case lookupStr n [(x,i) | (i,x) <- numbered] of
                         Just i -> i
                         _ -> die "unknown recursive function"
            adj = [(i,nubInt [number v | (u,v,_,_) <- es,strEq u x]) | (i,x) <- numbered]
            check _ (AcyclicSCC _) = ()
            check _ (CyclicSCC ids) =
              let group = [x | (i,x) <- numbered,elemInt i ids]
                  internal = [e | e@(u,v,_,_) <- es,elemStr u group,elemStr v group]
                  (loc,ks) = decl (head group)
                  compatible i x = case drop i (snd (decl x)) of
                    k:_ -> strEq k (nth ks i)
                    [] -> False
                  choose [] = dieLoc loc (if length group > 1
                    then "mutually recursive type families require a decreasing cycle"
                    else "recursive type family must consume the immediate predecessor or a structural subterm in lexicographic order")
                  choose (i:is) =
                    if not (all (compatible i) group) then choose is
                    else let steps = [(staticDescent (nth ps i) (nth args i),e) | e@(_,_,ps,args) <- internal]
                         in if any (\(d,_) -> d < 0) steps || not (any (\(d,_) -> d > 0) steps)
                            then choose is
                            else visit group [e | (d,e) <- steps,d == 0]
                  partial (_,v,_,args) = length args < length (snd (decl v))
              -- A captured function value is a dependency even before
              -- it is called. Its missing arguments cannot prove descent.
              in if any partial internal then dieLoc loc "recursive static function value escapes its decreasing call"
                 else choose [0..length ks-1]
        in foldl check () (stronglyConnCompInt (length names) adj)
  in visit (smKeys defs) edges

checkStaticDecl :: Statics -> Decl -> [StaticEdge]
checkStaticDecl env@(Statics enums _) (DStatic loc owner params result rules) =
  let kinds = map binderKind params
      tags = kindTags enums
      count k = if strEq k "Nat" then 2 else length (tags k)
      valid k = case kindArgs k of
        [a,b] | strEq (kindHead k) "$arrow" -> valid a && valid b
        _ -> kindParameter k || count k > 0
      clause (StaticRule l ps rhs) =
        let cells = map (\(k,p) -> staticPattern enums k p) (zip kinds ps)
            vars = concat [vs | (_,vs,_) <- cells]
            volume = foldl (*) 1 [d | (_,_,d) <- cells]
            ns = map fst vars
            (uses,edges) = checkStaticTerm env vars result rhs
            bind _ (x,want) = case lookupStr x vars of
              Nothing -> dieLoc l (strAppend "unbound static variable: " x)
              Just have | strEq have want -> ()
              _ -> dieLoc l "static variable used at incompatible kinds"
        in if length ps /= length params then dieLoc l "type family equation arity mismatch"
           else if length ns /= length (nubStr ns) then dieLoc l "duplicate type family pattern variable"
           else let _ = foldl bind () uses
                in ([cell | (cell,_,_) <- cells],volume,[(owner,v,ps,args) | (v,args) <- edges])
      names = map binderName params
      checked = if any (\v -> not (elemStr v (concatMap kindVars kinds))) (kindVars result)
                then dieLoc loc "type family result kind variable must occur in an input" else map clause rules
      labels = [row | (row,_,_) <- checked]
      overlap [] = False
      overlap (r:rs) = any (\s -> all staticOverlap (zip r s)) rs || overlap rs
      weights = [d | (_,d,_) <- checked]
      common x y = quot x (gcd x y) * y
      total = foldl common 1 weights
  in if not (all valid (result:kinds)) then dieLoc loc "type family kind must be Nat or a finite enumeration or a supported data type applied to an index kind"
     else if length names /= length (nubStr names) then dieLoc loc "duplicate type family parameter"
     else if length rules > 256 || length kinds > 64 then dieLoc loc "type family pattern matrix too large"
     else if overlap labels then dieLoc loc "overlapping type family equations"
     else if sum (map (quot total) weights) /= total then dieLoc loc "non-exhaustive type family equations"
     else concat [es | (_,_,es) <- checked]
checkStaticDecl _ _ = die "expected type family declaration"

staticEnvironment :: StrMap [Str] -> [Module] -> Statics
staticEnvironment enums ms =
  let collect m d@(DStatic l n _ _ _) =
        if smMember n m then dieLoc l "duplicate type family" else smInsert n d m
      collect m _ = m
      defs = foldl (\m (Module _ _ _ _ ds) -> foldl collect m ds) smEmpty ms
      env = Statics enums defs
      checkCollision l n = if smMember n defs then dieLoc l "type family conflicts with another type" else ()
      collision _ (DData l _ n _ _ _) = checkCollision l n
      collision _ (DNewtype l _ n _ _ _) = checkCollision l n
      collision _ (DType l n _ _) = checkCollision l n
      collision _ _ = ()
      edges = concatMap (checkStaticDecl env . snd) (smToList defs)
  in if smSize defs == 0 then env
     else let _ = foldl (\_ (Module _ _ _ _ ds) -> foldl collision () ds) () ms
              _ = checkTermination defs edges
          in env

-- Keep closed arithmetic in Integer. A symbolic result is syntax for the
-- existing affine checker. Charge every occurrence when reusing a subtree.
data StaticValue = SN Integer | ST QName | SC QName [StaticValue] Int | SV PType Int
                 | SF QName [StaticValue] Int
                 | SL Str PType [(Str,StaticValue)] Int

staticSize :: StaticValue -> Int
staticSize (SV _ n) = n
staticSize (SC _ _ n) = n
staticSize (SF _ _ n) = n
staticSize (SL _ _ _ n) = n
staticSize _ = 1

staticSyntax :: SLoc -> StaticValue -> PType
staticSyntax l (SN n) = PTNat l (strFromChars (show n))
staticSyntax l (ST q) = PTTag l q
staticSyntax l (SC q xs _) = foldl (PTApp l) (PTTag l q) (map (staticSyntax l) xs)
staticSyntax l (SF q xs _) = foldl (PTApp l) (PTCon l q) (map (staticSyntax l) xs)
staticSyntax l (SL x body saved _) =
  let vars (PTVar _ v) = [v]
      vars (PTApp _ a b) = vars a ++ vars b
      vars (PTArith _ _ a b) = vars a ++ vars b
      vars (PTLam _ v b) = v:vars b
      vars _ = []
      fill scope t@(PTVar p v) = case lookupStr v scope of { Just a -> a; _ -> t }
      fill scope (PTLam p v b) =
        let captured = concatMap (vars . snd) scope
            fresh y = if elemStr y (captured ++ vars b) then fresh (strAppend y "'") else y
            name = if elemStr v captured then fresh v else v
        in PTLam p name (fill ((v,PTVar p name):scope) b)
      fill scope (PTApp p a b) = PTApp p (fill scope a) (fill scope b)
      fill scope (PTArith p op a b) = PTArith p op (fill scope a) (fill scope b)
      fill _ t = t
  in fill [(v,staticSyntax l t) | (v,t) <- saved] (PTLam l x body)
staticSyntax _ (SV t _) = t

staticMath :: SLoc -> Str -> StaticValue -> StaticValue -> StaticValue
staticMath l op (SN x) (SN y) =
  SN (staticNat l (case op of { "+" -> x + y; "*" -> x * y; "/" -> div x y; _ -> mod x y }))
staticMath l op x y =
  let size = 1 + staticSize x + staticSize y
  in if size > 1024 then dieLoc l "static index expansion exceeds 1024 nodes"
     else SV (PTArith l op (staticSyntax l x) (staticSyntax l y)) size

-- F a 0 b = z a b and F a (i+1) b = F a i b + s a b imply
-- F a n b = z a b + n*s a b. The counter can occupy any column.
-- Expand a bounded polynomial in the successor. A tail call may
-- instead add the series to one accumulator before selecting the base.
-- The stride must be independent of that accumulator in this case.
-- A unary prefix sum shifts each rising-factorial basis term up one
-- rank. B_0(n)=1, B_r(n)=n...(n+r-1)/r!, sum_{i=1..n} B_r(i)=B_(r+1)(n).
-- A nonzero initial value is a separate rank-zero term. No free
-- variables from a nested definition may escape into the caller.
prefixTerms :: StrMap Decl -> Int -> Str -> PType -> Maybe [(Int,PType)]
prefixTerms defs fuel v term =
  let successor (PTArith _ "+" (PTVar _ x) (PTNat _ "1")) = strEq x v
      successor _ = False
      parts = prefixTerms defs (fuel-1) v
      limit xs = if length xs > 32 then Nothing else Just xs
      scale l c t = case parts t of
        Just xs -> Just [(i,PTArith l "*" c a) | (i,a) <- xs]
        _ -> Nothing
      rank name (StaticRule _ [PTNat _ "0"] base@(PTNat _ z))
                (StaticRule _ [PTArith _ "+" (PTVar _ x) (PTNat _ "1")] (PTArith _ "+" a b)) =
        let step (PTApp _ (PTCon _ q) (PTVar _ y)) inc | strEq name (showQName q) && strEq x y =
              case prefixTerms defs (fuel-1) x inc of
                Just xs -> limit ((if strEq z "0" then [] else [(0,base)]) ++ [(i+1,c) | (i,c) <- xs])
                _ -> Nothing
            step _ _ = Nothing
        in case step a b of { Just r -> Just r; _ -> step b a }
      rank _ _ _ = Nothing
  in if fuel == 0 then Nothing else case term of
    PTNat _ _ -> Just [(0,term)]
    PTApp _ (PTCon _ q) arg | successor arg ->
      let name = showQName q
      in case smLookup name defs of
        Just (DStatic _ _ [_] "Nat" [u,w]) -> case rank name u w of
          Just r -> Just r
          _ -> rank name w u
        _ -> Nothing
    _ | successor term -> Just [(1,PTNat (ptypeLoc term) "1")]
    PTArith _ "+" a b -> case (parts a,parts b) of
      (Just xs,Just ys) -> limit (xs ++ ys)
      _ -> Nothing
    PTArith l "*" a@(PTNat _ _) b -> scale l a b
    PTArith l "*" a b@(PTNat _ _) -> scale l b a
    _ -> Nothing

-- For a stride d, split n = d*q+r and sum the contribution at r+d*i.
-- Non-unit strides require a complete table of literal base values.
staticStep :: StrMap Decl -> Str -> [StaticRule] -> Maybe (Int,[Str],Maybe Int,PType,Int)
staticStep defs name rules =
  let variable (PTVar _ v) = [v]
      variable (PTArith _ "+" (PTVar _ v) _) = [v]
      variable _ = []
      independent x (PTVar _ y) = not (strEq x y)
      independent _ (PTNat _ _) = True
      independent x (PTArith _ _ a b) = independent x a && independent x b
      independent _ _ = False
      series x d term =
        let l = ptypeLoc term
            number i = PTNat l (showInt i)
            var = PTVar l x
            n = if d == 1 then var else PTArith l "/" var (number d)
            remn = PTArith l "%" var (number d)
            prefix order =
              let top = foldl (\a i -> mul a (add n (number i))) n [1..order-1]
                  den = foldl (*) 1 [1..order]
              in PTArith l "/" top (number den)
            mul = PTArith l "*"
            add = PTArith l "+"
            one = PTNat l "1"
            pair = mul n (add n one)
            stride = d
            successor (PTArith _ "+" (PTVar _ v) (PTNat p d)) = strEq x v && staticLiteral p d == fromInt stride
            successor _ = False
            tri = PTArith l "/" pair (PTNat l "2")
            power 0 = n
            power 1 = tri
            power 2 = PTArith l "/" (mul pair (add (mul (PTNat l "2") n) one)) (PTNat l "6")
            power _ = mul tri tri
            productOf (PTNat _ "1") b = b
            productOf a (PTNat _ "1") = a
            productOf a b = mul a b
            terms a | independent x a = Just [(0,a)]
            terms a | successor a = Just (if d == 1 then [(1,one)] else [(0,remn),(1,number d)])
            terms (PTArith _ op a b) | elemStr op ["+","*"] =
              case (terms a,terms b) of
                (Just ps,Just qs) ->
                  let size = if strEq op "+" then length ps + length qs else length ps * length qs
                      pieces = if strEq op "+" then ps ++ qs
                               else [(i+j,productOf p q) | (i,p) <- ps,(j,q) <- qs]
                  in if size <= 32 && all (\(i,_) -> i <= 3) pieces then Just pieces else Nothing
                _ -> Nothing
            terms _ = Nothing
        in case terms term of
          Just ((j,a):ps) -> Just (foldl add (productOf a (power j)) [productOf c (power i) | (i,c) <- ps])
          _ -> case prefixTerms defs 8 x term of
            Just ((j,a):ps) | d == 1 ->
              let sumTerm i c = productOf c (prefix (i+1))
              in Just (foldl add (sumTerm j a) [sumTerm i c | (i,c) <- ps])
            _ -> Nothing
      base j x d l total =
        let number i = PTNat l (showInt i)
            residue = PTArith l "%" (PTVar l x) (number d)
            values = [(integerToInt (staticLiteral p index),v) |
                       StaticRule _ patterns v@(PTNat _ _) <- rules,
                       PTNat p index <- [nth patterns j],
                       length (concatMap variable patterns) == length patterns-1]
            at i = case [v | (a,v) <- values,i == a] of { v:_ -> v; _ -> number 0 }
            value i = case at i of { PTNat p a -> staticLiteral p a; _ -> 0 }
            slope = value 1 - value 0
            affine i = value i == value 0 + fromInt i*slope
            -- A rotated residue equals d-1 precisely at position i.
            select i =
              let z = PTArith l "%" (PTArith l "+" residue (number (d-1-i))) (number d)
              in PTArith l "*" (at i) (PTArith l "/" z (number (d-1)))
            add = PTArith l "+"
            idx = [0..d-1]
        in if length values /= d || not (all (\i -> any (\(a,_) -> i == a) values) idx) then Nothing
           else if slope >= 0 && all affine idx then
             Just (add total (add (at 0) (PTArith l "*" residue (PTNat l (strFromChars (show slope))))))
           else Just (foldl add total (map select idx))
      step (StaticRule l ps rhs) =
        let names = concatMap variable ps
            counters = [(j,v,staticLiteral l d) | (j,PTArith _ "+" (PTVar _ v) (PTNat l d)) <- zipIdx ps]
            same (x,PTVar _ y) = strEq x y
            same _ = False
            match call increment = case (counters,staticHead call []) of
              ([(j,x,offset)],(PTCon _ f,args)) | strEq name (showQName f) &&
                length names == length ps && length args == length ps ->
                  let changes = [(i,v,u) | (i,(v,u)) <- zipIdx (zip names args),not (same (v,u))]
                      d = integerToInt offset
                      finish slot stride = case series x d stride of
                        Just total | d == 1 -> Just (j,names,slot,total,d)
                        Just total -> case slot of
                          Nothing -> case base j x d l total of
                            Just result -> Just (j,names,Nothing,result,d)
                            _ -> Nothing
                          _ -> Nothing
                        Nothing -> Nothing
                  in case (changes,increment) of
                    ([],Just stride) -> finish Nothing stride
                    ([(i,v,PTArith _ "+" a b)],Nothing) | i /= j ->
                      if same (v,a) && independent v b then finish (Just i) b
                      else if same (v,b) && independent v a then finish (Just i) a else Nothing
                    _ -> Nothing
              _ -> Nothing
        in case rhs of
          PTArith _ "+" a b -> case match a (Just b) of { Nothing -> match b (Just a); found -> found }
          _ -> match rhs Nothing
      find [] = Nothing
      find (r:rs) = case step r of { Nothing -> find rs; found -> found }
  in find rules

-- Recognize a complete order-d recurrence. Columns [0,d) hold
-- F(k)..F(k+d-1), [d,d+8] hold 1,k,..,k^8, and later columns hold
-- invariant Nat arguments. Only multiply states by literal coefficients.
-- No change of arguments, product of calls or partial base table is safe.
staticLinear :: Str -> [StaticRule] -> [StaticValue] -> Maybe (Int,Integer,[Int],[[Integer]])
staticLinear name rules actual =
  let d = length rules - 1
      nontrivial (PTArith _ _ _ _) = True
      nontrivial _ = d > 1
      plain (PTVar _ _) = True
      plain _ = False
      others j ps = take j ps ++ drop (j+1) ps
      base j (StaticRule _ ps _) = case nth ps j of
        PTNat l s | all plain (others j ps) -> [staticLiteral l s]
        _ -> []
      recognize j x ps rhs n =
        let same (PTVar _ a,PTVar _ b) = strEq a b
            same _ = False
            coeff a b = staticNat (ptypeLoc rhs) (a*b)
            times (i,a) (h,b)
              | i == d = [(h,coeff a b)]
              | h == d = [(i,coeff a b)]
              | i > d && h > d && i+h <= 2*d+8 = [(i+h-d,coeff a b)]
              | otherwise = []
            terms (PTNat l s) = Just [(d,staticLiteral l s)]
            terms (PTVar _ y) | strEq x y = Just [(d+1,1)]
            terms (PTVar _ y) = case [i | (i,PTVar _ v) <- zipIdx ps,strEq v y] of
              [i] -> Just [(d+9+i,1)]
              _ -> Nothing
            terms (PTArith _ op a b) | elemStr op ["+","*"] =
              case (terms a,terms b) of
                (Just us,Just vs) ->
                  let add = strEq op "+"
                      size = if add then length us + length vs else length us * length vs
                  in if size > 64 then Nothing else
                     let zs = if add then us ++ vs else concat [times u v | u <- us,v <- vs]
                     in if length zs == size then Just zs else Nothing
                _ -> Nothing
            terms t = case staticHead t [] of
              (PTCon _ q,args) | strEq (showQName q) name && length args == length ps &&
                        all same (zip (others j ps) (others j args)) ->
                case nth args j of
                  PTVar _ v | strEq v x -> Just [(0,1)]
                  PTArith _ "+" (PTVar _ v) (PTNat l s) | strEq v x && staticLiteral l s < fromInt d ->
                    Just [(integerToInt (staticLiteral l s),1)]
                  _ -> Nothing
              _ -> Nothing
            build ts =
              let rank = foldl max (-1) [i-d | (i,_) <- ts,i >= d,i <= d+8]
                  cols = [0..d+rank] ++ nubInt [i | (i,_) <- ts,i > d+8]
                  choose a b = if b == 0 then 1 else quot (choose a (b-1) * fromInt (a-b+1)) (fromInt b)
                  delta i h = if i == h then 1 else 0
                  entry i h | i < d-1 = delta (i+1) h
                            | i == d-1 = sum [a | (v,a) <- ts,v == h]
                            | i <= d+8 && h >= d && h <= i = choose (i-d) (h-d)
                            | i <= d+8 = 0
                            | otherwise = delta i h
              in if length cols > 16 || not (any (\(i,_) -> i < d) ts) then Nothing
                 else Just (j,n,cols,[[entry i h | h <- cols] | i <- cols])
        in case terms rhs of { Just ts -> build ts; _ -> Nothing }
      steps = [(j,x,ps,rhs,n) | StaticRule _ ps rhs <- rules,
                (j,PTArith _ "+" (PTVar _ x) (PTNat l s)) <- zipIdx ps,
                staticLiteral l s == fromInt d,all plain (others j ps),
                SN n <- [nth actual j],n >= fromInt d]
  in if d < 1 || d > 16 then Nothing else case steps of
       [(j,x,ps,rhs,n)] | nontrivial rhs ->
         let bases = concatMap (base j) rules
         in if all (\i -> any (== fromInt i) bases) [0..d-1] then recognize j x ps rhs n else Nothing
       _ -> Nothing

-- Start at the last base, so F(d) needs only one step. A square
-- also computes rows never used by the answer. Saturate coefficients
-- at the first unrepresentable natural. Addition and multiplication
-- commute with this cap, including when an initial value is zero.
staticWeights :: SLoc -> Int -> Integer -> [[Integer]] -> Int -> ([Integer],Int)
staticWeights loc d n matrix fuel =
  let width = length matrix
      limit = Integer False (replicate staticLimbs 0 ++ [1])
      transpose rows = if null (head rows) then [] else map head rows : transpose (map tail rows)
      dot a b = min limit (sum (zipWith (*) a b))
      advance cols row = map (dot row) cols
      power k m row left =
        let budget = left - width*width
        in if budget < 0 then dieLoc loc "static evaluation limit exceeded"
           else let cols = transpose m
                    next = if rem k 2 == 0 then row else advance cols row
                in if k == 1 then (next,budget)
                   else power (quot k 2) (map (advance cols) m) next budget
  in power (n-fromInt (d-1)) matrix (replicate (d-1) 0 ++ (1:replicate (width-d) 0)) fuel

-- Compile one complete, invariant-parameter recurrence to a state
-- update. Each self call must read a previous member of this window.
-- A counter may occur anywhere in the arithmetic, even as a coefficient.
staticWindow :: Str -> [StaticRule] -> Maybe (Int,[Str],PType)
staticWindow name rules =
  let d = length rules - 1
      others j ps = take j ps ++ drop (j+1) ps
      plain (PTVar _ _) = True
      plain _ = False
      numeric (PTVar _ _) = True
      numeric (PTNat _ _) = True
      numeric (PTArith _ _ a b) = numeric a && numeric b
      numeric _ = False
      bases j = [staticLiteral l s | StaticRule _ ps body <- rules, PTNat l s <- [nth ps j],
                                  all plain (others j ps),numeric body]
      steps = [(j,x,ps,rhs) | StaticRule _ ps rhs <- rules,
                (j,PTArith _ "+" (PTVar _ x) (PTNat l s)) <- zipIdx ps,
                staticLiteral l s == fromInt d,all plain (others j ps)]
      prepare j x ps rhs =
        let same (PTVar _ a,PTVar _ b) = strEq a b
            same _ = False
            lag l i = Just (PTVar l (strAppend "$lag" (showInt i)),[i])
            lower t@(PTNat _ _) = Just (t,[])
            lower t@(PTVar _ _) = Just (t,[])
            lower (PTArith l op a b) = case (lower a,lower b) of
              (Just (u,is),Just (v,js)) -> Just (PTArith l op u v,is ++ js)
              _ -> Nothing
            lower t = case staticHead t [] of
              (PTCon l q,args) | strEq (showQName q) name && length args == length ps &&
                                 all same (zip (others j ps) (others j args)) ->
                case nth args j of
                  PTVar _ v | strEq v x -> lag l 0
                  PTArith _ "+" (PTVar _ v) (PTNat p s) | strEq v x && staticLiteral p s < fromInt d ->
                    lag l (integerToInt (staticLiteral p s))
                  _ -> Nothing
              _ -> Nothing
            names = map (\p -> case p of { PTVar _ w -> w; _ -> x }) ps
        in case lower rhs of
          Just (step,is) | not (null is) -> Just (j,names,step)
          _ -> Nothing
  in if d < 1 || d > 16 then Nothing else case steps of
       [(j,x,ps,rhs)] | all (\i -> any (== fromInt i) (bases j)) [0..d-1] -> prepare j x ps rhs
       _ -> Nothing

-- Interpolation proposes a polynomial. Acceptance requires all initial
-- values and a coefficient-by-coefficient identity for the whole step.
-- The Newton coefficients are integers in the binomial basis, so exact
-- cross multiplication also proves the result of a positive division.
-- Coefficients are stored in ascending degree with a common divisor.
windowCoefficients :: SLoc -> Int -> [Str] -> PType -> [StaticRule] -> [StaticValue] -> Maybe [Integer]
windowCoefficients loc j names step rules actual =
  let d = length rules - 1
      small (Integer _ ds) = length ds <= 5
      consts ps = [(v,([a],1)) | (PTVar _ v,SN a) <- zip ps actual,small a]
      add [] ys = ys
      add xs [] = xs
      add (x:xs) (y:ys) = (x+y):add xs ys
      mul [] _ = []
      mul (x:xs) ys = add (map (x*) ys) (0:mul xs ys)
      scale a xs = map (a*) xs
      -- A bounded expression tree also bounds degrees, intermediate
      -- coefficient sizes and the number of products in the certificate.
      leaves (PTArith _ _ a b) = leaves a + leaves b
      leaves _ = 1
      eval vars (PTVar _ x) = lookupStr x vars
      eval vars (PTNat l s) =
        let n = staticLiteral l s in if small n then Just ([n],1) else Nothing
      eval vars (PTArith _ op a b) =
        case (eval vars a,eval vars b) of
          (Just (x,r),Just (y,s)) | strEq op "+" -> Just (add (scale s x) (scale r y),r*s)
          (Just (x,r),Just (y,s)) | strEq op "*" -> Just (mul x y,r*s)
          _ -> Nothing
      eval vars _ = Nothing
      ratio vars (PTArith _ "/" a b) = case (eval vars a,eval vars b) of
        (Just (x,r),Just (y,s)) -> Just (scale s x,scale r y)
        _ -> Nothing
      ratio vars t = case eval vars t of { Just (x,r) -> Just (x,[r]); _ -> Nothing }
      scalar vars t = case ratio vars t of
        Just (x,y) | head y > 0 -> let a = quot (head x) (head y) in if small a then Just a else Nothing
        _ -> Nothing
      bases = [(integerToInt (staticLiteral l s),v) | StaticRule _ ps t <- rules,
               PTNat l s <- [nth ps j],leaves t <= 16,Just v <- [scalar (consts ps) t]]
      vars n window =
        (nth names j,(n,1)) : ([(strAppend "$lag" (showInt i),v) | (i,v) <- zipIdx window] ++
                               [(v,([a],1)) | (v,SN a) <- zip names actual,small a])
      samples i xs | length xs >= 7 = take 7 xs
      samples i xs = case scalar (vars [fromInt i] (map (\v -> ([v],1)) (drop i xs))) step of
        Just v -> samples (i+1) (xs ++ [v])
        _ -> []
      interpolate _ _ _ [] = []
      interpolate i f basis xs =
        let next = zipWith (-) (tail xs) xs
            rest = interpolate (i+1) (f*(i+1)) (mul basis [0-i,1]) next
        in add (scale (head xs * quot 720 f) basis) rest
      certify xs =
        let cs = interpolate 0 1 [1] xs
            divisor = foldl gcd 720 cs
            den = quot 720 divisor
            coeffs = map (\c -> quot c divisor) cs
            shift i = foldr (\c p -> add [c] (mul [fromInt i,1] p)) [] coeffs
            initial (i,v) = head (shift i) == den*v
            context = vars [0,1] [(shift i,den) | i <- [0..d-1]]
            identity = case ratio context step of
              Just (a,b) -> all (==0) (add (mul (shift d) b) (scale (0-den) a))
              _ -> False
        in if all initial bases && identity then Just cs else Nothing
  in if leaves step > 16 || staticSize (nth actual j) > 150 || length bases /= d then Nothing
     else let ordered = [v | i <- [0..d-1],(k,v) <- bases,k == i]
              xs = samples 0 ordered
          in if length xs == 7 then certify xs else Nothing

-- A counter polynomial at a single instantiation is not a proof for
-- arbitrary parameters. Bound parameter degree in the *equations*.
-- Each lag has weight two, so its multiplier and any denominator must
-- be independent of varying parameters. The resulting cross-multiplied
-- identities have degree at most two. Check them on a unisolvent grid.
windowPolynomial :: SLoc -> Int -> [Str] -> PType -> [StaticRule] -> [StaticValue] -> Maybe StaticValue
windowPolynomial loc j names step rules actual =
  let varying = [i | (i,SV _ _) <- zipIdx actual,i /= j]
      weight vars (PTVar _ x) = if strStartsWith "$lag" x then 2 else if elemStr x vars then 1 else 0
      weight vars (PTNat _ _) = 0
      weight vars (PTArith _ op a b) =
        let u = weight vars a
            v = weight vars b
        in if strEq op "+" then max u v else if strEq op "*" then u+v else 3
      weight _ _ = 3
      symbols = map (nth names) varying
      linear = case step of
        PTArith _ "/" a b -> weight symbols a <= 2 && weight symbols b == 0
        _ -> weight symbols step <= 2
      base (StaticRule _ ps t) = case nth ps j of
        PTNat _ _ -> weight [x | i <- varying,PTVar _ x <- [nth ps i]] t <= 2
        _ -> True
      pairs = [(u,v) | u <- varying,v <- varying,u < v]
      points = [[]] ++ [[u] | u <- varying] ++ [[u,u] | u <- varying] ++ [[u,v] | (u,v) <- pairs]
      point is = [if elemInt i varying then SN (fromInt (length (filter (==i) is))) else a | (i,a) <- zipIdx actual]
      tryGrid _ =
        let grid = [(is,c) | is <- points,Just c <- [windowCoefficients loc j names step rules (point is)]]
            at is = head [v | (key,v) <- grid,length key == length is,and (zipWith (==) key is)]
            sub = zipWith (-)
            twice = map (2*)
            second u = sub (sub (at [u,u]) (at [u])) (sub (at [u]) (at []))
            first u = sub (twice (sub (at [u]) (at []))) (second u)
            cross u v = twice (sub (sub (at [u,v]) (at [u])) (sub (at [v]) (at [])))
            coeffs _ = [([],twice (at []))] ++ [([u],first u) | u <- varying] ++
                     [([u,u],second u) | u <- varying] ++ [([u,v],cross u v) | (u,v) <- pairs]
        in if length grid /= length points then Nothing else emit (coeffs ())
      emit terms =
        let allCs = concatMap snd terms
            divisor = foldl gcd 1440 allCs
            den = quot 1440 divisor
            mul a (SN 1) = a
            mul a b = staticMath loc "*" a b
            add (SN 0) b = b
            add a (SN 0) = a
            add a b = staticMath loc "+" a b
            horner c (SN 0) = SN (quot c divisor)
            horner c p = add (SN (quot c divisor)) (mul (nth actual j) p)
            term (is,cs) = foldr mul (foldr horner (SN 0) cs) (map (nth actual) is)
            top = foldl add (SN 0) [term p | p@(_,cs) <- terms,any (>0) cs]
        in if not (all (>=0) allCs) then Nothing
           else Just (if den == 1 then top else staticMath loc "/" top (SN den))
  in if length varying > 3 || (not (null varying) && not (linear && all base rules)) then Nothing
     else tryGrid ()

-- A geometric step has the form c*previous with c independent
-- of the counter. Repeated squaring instead doubles the exponent.
-- Keep irreducible powers as applications of a single opaque operator.
windowGeometric :: SLoc -> Int -> [Str] -> PType -> [StaticRule] -> [StaticValue] -> Maybe StaticValue
windowGeometric loc j names step rules actual =
  let atom _ (PTNat p s) = Just (SN (staticLiteral p s))
      atom vars (PTVar _ v) = lookupStr v vars
      atom _ _ = Nothing
      bindings ps = [(x,a) | (PTVar _ x,a) <- zip ps actual]
      bases = [v | StaticRule _ ps body <- rules,PTNat _ _ <- [nth ps j],Just v <- [atom (bindings ps) body]]
      factors = [(x,a) | (x,a) <- zip names actual,not (strEq x (nth names j))]
      mul (SN 1) b = b
      mul a (SN 1) = a
      mul a b = staticMath loc "*" a b
      lag (PTVar _ "$lag0") = True
      lag _ = False
      power (SN 1) _ = SN 1
      power base exponent =
        let opaque t =
              let size = 1 + staticSize base + staticSize exponent
              in if size > 1024 then dieLoc loc "static index expansion exceeds 1024 nodes"
                 else SV (PTArith loc "$rec:power" (staticSyntax loc base) t) size
            repeatPow n a = if n == 0 then SN 1 else if n == 1 then a else mul a (repeatPow (n-1) a)
            factor t l s u =
              let n = staticLiteral l s
              in if n <= 8 then repeatPow (integerToInt n) (split u) else opaque t
            split t@(PTNat l s) =
              let n = staticLiteral l s
              in if n <= 8 then repeatPow (integerToInt n) base else opaque t
            split (PTArith _ "+" a b) = mul (split a) (split b)
            split t@(PTArith _ "*" (PTNat l s) u) = factor t l s u
            split t@(PTArith _ "*" u (PTNat l s)) = factor t l s u
            split t = opaque t
        in split (staticSyntax loc exponent)
      current = nth actual j
  in case (length rules,step,bases) of
    (2,PTArith _ "*" a b,[start]) | lag a && lag b ->
      Just (power start (power (SN 2) current))
    (2,PTArith _ "*" a b,[start]) | lag a || lag b ->
      case atom factors (if lag a then b else a) of
        Just factor -> Just (mul start (power factor current))
        _ -> Nothing
    _ -> Nothing

-- Equal full windows certify a cycle only from the first occurrence
-- onward. Preserve the transient, and use absolute residues in the tail.
windowPeriod :: SLoc -> Int -> [Str] -> PType -> [StaticRule] -> [StaticValue] -> Maybe StaticValue
windowPeriod loc j names step rules actual =
  let d = length rules - 1
      small a@(Integer _ ds) = if length ds <= 4 then Just a else Nothing
      number vars (PTVar _ v) = case lookupStr v vars of { Just n -> small n; _ -> Nothing }
      number vars (PTNat l s) = small (staticLiteral l s)
      number vars (PTArith _ op a b) = case (number vars a,number vars b) of
        (Just x,Just y) -> case op of
          "+" -> small (x+y)
          "*" -> small (x*y)
          "/" | y > 0 -> small (div x y)
          "%" | y > 0 -> small (mod x y)
          _ -> Nothing
        _ -> Nothing
      number _ _ = Nothing
      initAt i = [x | StaticRule _ ps t <- rules,PTNat l s <- [nth ps j],staticLiteral l s == fromInt i,
                    Just x <- [number [(v,n) | (PTVar _ v,SN n) <- zip ps actual] t]]
      initial = concatMap initAt [0..d-1]
      vars = [(x,a) | (x,SN a) <- zip names actual,not (strEq x (nth names j))]
      current = nth actual j
      minimumRank (PTNat l s) = staticLiteral l s
      minimumRank (PTArith _ "+" u v) = minimumRank u + minimumRank v
      minimumRank _ = 0
      result start values =
        let p = length values
            -- cycle[r] denotes the value at every absolute rank
            -- congruent to r beyond the transient, including its start.
            rotate = mod (p - mod start p) p
            cycle = drop rotate values ++ take rotate values
            residue = staticMath loc "%" current (SN (fromInt p))
            -- Rotate each residue to p-1 only in its selected column.
            term (i,x) =
              let shift = staticMath loc "+" residue (SN (fromInt (p-1-i)))
                  rotated = staticMath loc "%" shift (SN (fromInt p))
              in staticMath loc "*" (SN x) (staticMath loc "/" rotated (SN (fromInt (p-1))))
        in case current of
          SN n -> SN (nth cycle (integerToInt (mod n (fromInt p))))
          _ | p == 1 -> SN (head cycle)
          _ -> foldl (staticMath loc "+") (SN 0) (map term (zipIdx cycle))
      search seen rev state =
        let lags = [(strAppend "$lag" (showInt i),v) | (i,v) <- zipIdx state]
            same old = and (zipWith (==) old state)
        in case [i | (i,old) <- seen,same old] of
          start:_ ->
            if minimumRank (staticSyntax loc current) >= fromInt start
            then Just (result start (drop start (reverse rev))) else Nothing
          [] | length rev >= 32 -> Nothing
          _ -> case number (lags ++ vars) step of
            Just x -> search ((length rev,state):seen) (head state:rev) (tail state ++ [x])
            _ -> Nothing
  in if length initial /= d || staticSize current > 16 then Nothing else search [] [] initial

-- Otherwise keep a symbolic starting window opaque. Only identical applications
-- are congruent. Higher offsets follow by the very same state updates
-- used for numeric counters, with no guessed formula for the sequence.
windowValue :: Statics -> SLoc -> Int -> Str -> [StaticRule] -> [StaticValue] -> ([StaticValue] -> Int -> (StaticValue,Int)) -> Int -> (StaticValue,Int)
windowValue env loc depth name rules actual select fuel =
  let d = length rules - 1
      replace j x = take j actual ++ (x:drop (j+1) actual)
      symbolic op a b =
        let size = 1 + staticSize a + staticSize b
        in if size > 1024 then dieLoc loc "static index expansion exceeds 1024 nodes"
           else SV (PTArith loc op (staticSyntax loc a) (staticSyntax loc b)) size
      offset (PTArith _ "+" t (PTNat l s)) = let (v,n) = offset t in (v,n+staticLiteral l s)
      offset (PTArith _ "+" (PTNat l s) t) = let (v,n) = offset t in (v,n+staticLiteral l s)
      offset t = (t,0)
  in case staticWindow name rules of
       Just (j,names,step) ->
         let run origin n state left =
               let loop i window f =
                     if i+fromInt d > n then (nth window (integerToInt (n-i)),f)
                     else let counter = if i == 0 then origin else staticMath loc "+" origin (SN i)
                              slots = [(strAppend "$lag" (showInt h),v) | (h,v) <- zipIdx window]
                              bind = zip names (replace j counter)
                              (next,budget) = evalStatic env (slots ++ bind) (depth+1) step f
                          in loop (i+1) (tail window ++ [next]) budget
               in loop 0 state left
             closed _ = case windowGeometric loc j names step rules actual of
               Just v -> Just v
               _ -> case windowPolynomial loc j names step rules actual of
                 Just v -> Just v
                 _ -> windowPeriod loc j names step rules actual
             initial (xs,f) i =
               let (v,b) = select (replace j (SN (fromInt i))) f in (v:xs,b)
         in case nth actual j of
              SN n | n >= fromInt d ->
                let (rev,f) = foldl initial ([],fuel) [0..d-1]
                    period = case step of
                      PTArith _ "%" _ _ | n >= 32 -> windowPeriod loc j names step rules actual
                      _ -> Nothing
                in case period of { Just v -> (v,f-1); _ -> run (SN 0) n (reverse rev) f }
              SV t size -> case closed () of
                Just answer -> (answer,fuel-1)
                Nothing ->
                 let (base,n) = offset t
                     start = SV base size
                     call counter =
                       let values = replace j counter
                           rest = foldr (symbolic "$rec:args") (SN 0) (tail values)
                       in symbolic (strAppend "$rec:call:" name) (head values) rest
                     at i = call (if i == 0 then start else staticMath loc "+" start (SN (fromInt i)))
                 in if n > 32 then (call (SV t size),fuel)
                    else run start n (map at [0..d-1]) fuel
              _ -> select actual fuel
       Nothing -> select actual fuel

-- The same fuel is threaded through sibling calls. Termination alone
-- does not bound the work of a branching recursion or its output size.
evalStatic :: Statics -> [(Str,StaticValue)] -> Int -> PType -> Int -> (StaticValue,Int)
evalStatic env@(Statics _ defs) vars depth t fuel =
  let loc = ptypeLoc t
      go = evalStatic env vars (depth+1)
      arg (rev,left) x = let (v,next) = go x left in (v:rev,next)
      match [] [] acc = Just acc
      match (p:ps) (x:xs) acc =
        let next = match ps xs
        in case (p,x) of
          (PTVar _ v,_) -> next ((v,x):acc)
          (PTNat l s,SN n) | n == staticLiteral l s -> next acc
          (PTArith _ "+" (PTVar _ v) (PTNat l s),SN n) | n >= staticLiteral l s ->
            next ((v,SN (n-staticLiteral l s)):acc)
          (_,SC q fields _) -> case staticHead p [] of
            (PTTag _ c,args) | strEq (showQName c) (showQName q) ->
              case match args fields acc of { Just more -> next more; Nothing -> Nothing }
            _ -> Nothing
          (_,ST q) -> case staticCtor p of
                        Just c | strEq (showQName q) (showQName c) -> next acc
                        _ -> Nothing
          _ -> Nothing
      match _ _ _ = dieLoc loc "bad static equation"
      select [] _ _ = dieLoc loc "static pattern needs a known first argument or other inspected argument"
      select (StaticRule _ ps rhs:rs) xs left =
        case match ps xs [] of
          Nothing -> select rs xs left
          Just bindings -> evalStatic env bindings (depth+1) rhs left
      -- Always resume a lambda in its lexical environment. The argument
      -- is already a value, so a symbolic index cannot be captured.
      applyValue v [] left = (v,left)
      applyValue (SF q prefix _) args left = invoke q (prefix ++ args) left
      applyValue (SL x body saved _) (a:args) left =
        let (v,next) = evalStatic env ((x,a):saved) (depth+1) body left
        in applyValue v args next
      applyValue _ _ _ = dieLoc loc "type family application arity mismatch"
      invoke q values budget = case smLookup (showQName q) defs of
        Just (DStatic _ _ params resultKind rules) ->
          let arity = length params
              size = 1 + sum (map staticSize values)
          in if length values < arity then
               if size > 1024 then dieLoc loc "static index expansion exceeds 1024 nodes"
               else (SF q values size,budget)
             else let (out,left) = execute q params resultKind rules (take arity values) budget
                  in applyValue out (drop arity values) left
        _ -> dieLoc loc "unknown static function"
      execute q params resultKind rules actual left =
        case staticStep defs (showQName q) rules of
          Just (j,names,slot,total,d) -> case nth actual j of
            -- Keep base cases independent of the step. For a
            -- known larger counter the same closed form avoids
            -- exhausting fuel on nested prefix sums.
            SN n | n < fromInt d -> select rules actual left
            _ ->
              let zero = take j actual ++ (SN 0 : drop (j+1) actual)
                  (sumSteps,f1) = evalStatic env (zip names actual) (depth+1) total left
              in if d > 1 then (sumSteps,f1) else case slot of
                Nothing ->
                  let (base,end) = select rules zero f1
                  in (staticMath loc "+" base sumSteps,end)
                Just i ->
                  let arg = staticMath loc "+" (nth actual i) sumSteps
                  in select rules (take i zero ++ (arg:drop (i+1) zero)) f1
          Nothing -> case if strEq resultKind "Nat" then staticLinear (showQName q) rules actual else Nothing of
            Nothing | strEq resultKind "Nat" && all (\v -> strEq (binderKind v) "Nat") params ->
              windowValue env loc depth (showQName q) rules actual (select rules) left
            Nothing -> select rules actual left
            Just (j,n,cols,matrix) ->
              let d = length rules - 1
                  (weights,budget) = staticWeights loc d n matrix left
                  initial i f
                    | i < d = select rules (take j actual ++ (SN (fromInt i):drop (j+1) actual)) f
                    | i <= d+8 = (SN (if i == d then 1 else 0),f)
                    | otherwise = (nth actual (i-d-9),f)
                  add acc (_,0) = acc
                  add (total,f) (i,k) =
                    let (v,next) = initial i f
                        -- Never expose a saturated coefficient as a symbolic Nat.
                        term = case v of
                          SN 0 -> SN 0
                          _ -> if k == 1 then v else staticMath loc "*" (SN (staticNat loc k)) v
                        result = case total of { SN 0 -> term; _ -> staticMath loc "+" total term }
                    in (result,next)
              in foldl add (SN 0,budget) (zip cols weights)
  in if fuel <= 0 || depth > 512 then dieLoc loc "static evaluation limit exceeded"
     else case t of
       PTNat l s -> (SN (staticLiteral l s),fuel-1)
       PTLam l x body ->
         let free bound (PTVar _ v) = if elemStr v bound then [] else [v]
             free bound (PTApp _ a b) = free bound a ++ free bound b
             free bound (PTArith _ _ a b) = free bound a ++ free bound b
             free bound (PTLam _ v b) = free (v:bound) b
             free _ _ = []
             saved = [(v,a) | v <- nubStr (free [x] body),Just a <- [lookupStr v vars]]
             size = 1 + sum (map (staticSize . snd) saved)
         in if size > 1024 then dieLoc l "static index expansion exceeds 1024 nodes"
            else (SL x body saved size,fuel-1)
       PTVar _ v -> case lookupStr v vars of
                      Just x -> (x,fuel-1)
                      Nothing -> (SV t 1,fuel-1)
       PTArith l op a b ->
         let (x,f1) = go a (fuel-1)
             (y,f2) = go b f1
         in (staticMath l op x y,f2)
       PTApp _ _ _ -> case staticHead t [] of
         (PTTag _ q,args) ->
           let (rev,left) = foldl arg ([],fuel-1) args
               size = 1 + sum (map staticSize rev)
           in if size > 1024 then dieLoc loc "static index expansion exceeds 1024 nodes"
              else (SC q (reverse rev) size,left)
         (h,args) ->
           let (rev,left) = foldl arg ([],fuel-1) args
           in case h of
             PTCon _ q -> invoke q (reverse rev) left
             PTLam _ _ _ -> let (fn,f) = go h left in applyValue fn (reverse rev) f
             PTVar _ v -> case lookupStr v vars of
               Just fn -> applyValue fn (reverse rev) left
               _ -> dieLoc loc "expected a checked static function"
             _ -> dieLoc loc "invalid static call"
       PTCon _ q | smMember (showQName q) defs -> (SF q [] 1,fuel-1)
       _ -> case staticCtor t of
              Just q -> (ST q,fuel-1)
              Nothing -> dieLoc loc "not a static index"

staticCall :: Statics -> Str -> PType -> (PType,KindUses)
staticCall env kind t =
  let (vs,_) = checkStaticTerm env [] kind t
      _ = consistentKinds (ptypeLoc t) vs
      (v,_) = evalStatic env [] 0 t 8192
  in (staticSyntax (ptypeLoc t) v,vs)

consistentKinds :: SLoc -> KindUses -> ()
consistentKinds loc uses =
  let check _ (v,k) = case lookupStr v uses of
        Just w | strEq k w -> ()
        _ -> dieLoc loc "incompatible static index kinds"
  in foldl check () uses

-- A call may ignore an argument. Validate the original kinds before
-- discarding syntax, including variables erased by constant functions.
normalizeStatic :: Statics -> StrMap [Str] -> PType -> PType
normalizeStatic env@(Statics enums defs) families ty =
  let contains (PTCon _ q) = smMember (showQName q) defs
      contains (PTLam _ _ _) = True
      contains (PTApp _ a b) = contains a || contains b
      contains (PTArith _ _ a b) = contains a || contains b
      contains (PTFun _ a b) = contains a || contains b
      contains (PTList _ a) = contains a
      contains (PTTuple _ xs) = any contains xs
      contains (PTDep _ _ _ _ b) = contains b
      contains (PTRequire _ ps b) = any contains ps || contains b
      contains (PTForall _ _ _ b) = contains b
      contains _ = False
      role v = if isIndexBinder v then binderKind v else "*"
      walk k t =
        let loc = ptypeLoc t
            both f (a,xs) (b,ys) = (f a b,xs ++ ys)
            spine (PTLam _ _ _) _ = staticCall env k t
            spine h args =
              let name = case h of { PTCon _ q -> showQName q; _ -> "" }
              in if smMember name defs then staticCall env k t
                 else let vs = case smLookup name families of { Just ps -> ps; _ -> [] }
                          kinds = map role vs ++ map (\_ -> "*") args
                          parts = map (\(x,p) -> walk p x) (zip args kinds)
                          (h1,hs) = walk "*" h
                      in (foldl (PTApp loc) h1 (map fst parts),hs ++ concatMap snd parts)
        in case t of
          PTApp l _ _ -> case staticHead t [] of
            (h@(PTTag _ q),args) | payloadKind k ->
              let ks = fieldKinds enums k (showQName q)
                  parts = map (\(x,p) -> walk p x) (zip args ks)
              in if length args /= length ks then dieLoc l "promoted constructor arity mismatch"
                 else (foldl (PTApp l) h (map fst parts),concatMap snd parts)
            (h,args) -> spine h args
          PTCon _ q | smMember (showQName q) defs && elemStr k ["*","Nat"] ->
            dieLoc loc "type family application arity mismatch"
          PTVar _ v -> (t,[(v,k)])
          PTFun l a b -> both (PTFun l) (walk "*" a) (walk "*" b)
          PTArith l op a b -> both (PTArith l op) (walk "Nat" a) (walk "Nat" b)
          PTList l a -> let (x,us) = walk "*" a in (PTList l x,us)
          PTTuple l xs ->
            let parts = map (walk "*") xs in (PTTuple l (map fst parts),concatMap snd parts)
          PTRequire l ps b ->
            let parts = map (walk "Nat") ps
                (x,us) = walk "*" b
            in (PTRequire l (map fst parts) x,concatMap snd parts ++ us)
          PTDep l piBinder v dom@(PTCon _ q) b ->
            let (x,us) = walk "*" b
                n = showQName q
            in (PTDep l piBinder v dom x,(v,if strEq n "Data.Sized.Size" then "Nat" else n):us)
          PTForall l vs ctx b ->
            let (x,us) = walk "*" b
            in (PTForall l vs ctx x,map (\v -> (binderName v,role v)) vs ++ us)
          _ -> (t,[])
  in if not (contains ty) then ty
     else let (out,uses) = walk "*" ty
              _ = consistentKinds (ptypeLoc ty) uses
              _ = case ty of
                PTForall l vs _ body ->
                  let bound (PTDep _ _ x _ b) = x : bound b
                      bound (PTForall _ bs _ b) = map binderName bs ++ bound b
                      bound (PTRequire _ _ b) = bound b
                      bound (PTFun _ a b) = bound a ++ bound b
                      bound (PTApp _ a b) = bound a ++ bound b
                      bound (PTTuple _ xs) = concatMap bound xs
                      bound (PTList _ a) = bound a
                      bound _ = []
                      allowed = map binderName vs ++ bound body
                  in if all (\(v,_) -> elemStr v allowed) uses then ()
                     else dieLoc l "unbound variable in static application"
                _ -> ()
          in out

-- Remove the definitions before HM inference, specialization and MIR.
reduceStatics :: Statics -> StrMap [Str] -> [Module] -> [Module]
reduceStatics env@(Statics _ defs) families ms =
  let reduce = normalizeStatic env families
      con (IndexedCon l c t) = IndexedCon l c (reduce t)
      con c = c
      decl (DStatic _ _ _ _ _) = []
      decl (DSig l ns ctx t) = [DSig l ns ctx (reduce t)]
      decl (DData l ctx n vs cs ds) | any isIndexBinder vs = [DData l ctx n vs (map con cs) ds]
      decl d = [d]
      lower (Module l n ex im ds) = Module l n ex im (concatMap decl ds)
  in if smSize defs == 0 && smSize families == 0 then ms else map lower ms

staticKind :: Statics -> PType -> Maybe Str
staticKind env@(Statics _ defs) t =
  case staticHead t [] of
    (PTCon _ q,args) -> case smLookup (showQName q) defs of
      Just (DStatic _ _ vs result _) ->
        if null args then Just (strJoin " -> " (map (displayKind . binderKind) vs ++ [displayKind result]))
        else let (domains,r) = staticSignature (ptypeLoc t) (map binderKind vs) result (length args)
                 (_,actual) = callKinds env [] domains args r ""
                 (value,_) = staticCall env actual t
                 text = case value of { PTTag _ c -> showQName c; _ -> showPType value }
             in Just (strConcat [displayKind actual," = ",text])
      _ -> Nothing
    _ -> Nothing
