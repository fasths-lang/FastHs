module Fhs.Dependent where
import Fhs.Util
import Fhs.Static (Statics, staticEnvironment, reduceStatics, normalizeStatic, kindTags, fieldKinds, kindArguments, slotArities)
import Fhs.StrMap
import Fhs.Syntax
import Fhs.Types
import Fhs.Desugar
import Fhs.Infer
import Fhs.Effects (installedSource)

-- The ordinary type checker sees the representation of a dependent
-- signature. This second judgment uses its precise variable instantiations,
-- but keeps a separate environment for Nat, witnesses and local equations.
-- In particular an HM default never instantiates a Nat metavariable.
data Aff = Aff Integer [(Str, Integer)] | Shape Str [Aff] | ShapeVar Str | Calc Str Aff Aff
type Equations = [(Str, Aff)]

constant :: Int -> Aff
constant n = Aff (fromInt n) []

variable :: Str -> Aff
variable x = Aff 0 [(x,1)]

addTerm :: [(Str,Integer)] -> (Str,Integer) -> [(Str,Integer)]
addTerm ts (x,c) | c == 0 = ts
addTerm [] t = [t]
addTerm ((y,k):ts) t@(x,c) =
  if strEq x y then if k + c == 0 then ts else (y,k+c):ts
  else (y,k):addTerm ts t

plusAff :: Aff -> Aff -> Aff
plusAff (Aff a xs) (Aff b ys) = Aff (a+b) (foldl addTerm xs ys)
plusAff (Aff a []) y | a == 0 = y
plusAff x (Aff b []) | b == 0 = x
plusAff x y = Calc "+" x y

scaleAff :: Integer -> Aff -> Aff
scaleAff n x | n == 1 = x
scaleAff n (Aff c ts) =
  if n == 0 then constant 0 else Aff (n*c) (map (\(x,k) -> (x,n*k)) ts)
scaleAff n x = if n == 0 then constant 0 else Calc "*" (Aff n []) x

minusAff :: Aff -> Aff -> Aff
minusAff a b = plusAff a (scaleAff (-1) b)

-- A term key is a sorted product. '*' cannot occur in a source variable,
-- a fresh metavariable or a skolem. Scope and occurs checks visit factors,
-- whereas elimination treats each entire monomial as a separate column.
factors :: Str -> [Str]
factors x =
  let i = strIndexOf '*' x
  in if i < 0 then [x] else strTake i x : factors (strDrop (i+1) x)

affVars :: Aff -> [Str]
affVars (Calc _ x y) = affVars x ++ affVars y
affVars (Shape _ xs) = concatMap affVars xs
affVars (ShapeVar x) = [x]
affVars (Aff _ ts) = concatMap (factors . fst) ts

productKey :: Str -> Str -> Str
productKey x y =
  let insert a [] = [a]
      insert a (b:bs) = if a <= b then a:b:bs else b:insert a bs
      keys = foldr insert (factors y) (factors x)
  in if length keys > 16 then die "Nat product exceeds degree 16" else strJoin "*" keys

timesAff :: Aff -> Aff -> Aff
timesAff (Aff a []) y = scaleAff a y
timesAff x (Aff b []) = scaleAff b x
timesAff (Aff a xs) (Aff b ys) =
  let base = plusAff (Aff (a*b) []) (plusAff (scaleAff a (Aff 0 ys)) (scaleAff b (Aff 0 xs)))
      add z (x,k) = foldl (\acc (y,h) -> plusAff acc (Aff 0 [(productKey x y,k*h)])) z ys
  in if length xs * length ys > 256 then die "Nat product expansion exceeds 256 terms"
     else foldl add base xs
timesAff x y = Calc "*" x y

-- Keep div/mod opaque to polynomial multiplication until the dividend
-- is known or a proof query introduces the defining Euclidean interval.
computeAff :: Str -> Aff -> Aff -> Aff
computeAff "+" x y = plusAff x y
computeAff "*" x y = timesAff x y
computeAff op x (Aff d []) | d > 0 && elemStr op ["/","%"] =
  let division = strEq op "/"
  in case x of
       Aff c ts | all (\(_,k) -> rem k d == 0) ts ->
         if division then Aff (div c d) (map (\(v,k) -> (v,quot k d)) ts) else Aff (mod c d) []
       _ -> Calc op x (Aff d [])
computeAff op x y = Calc op x y

naturalAff :: Aff -> Bool
naturalAff (Aff n ts) = n >= 0 && all (\(_,k) -> k >= 0) ts
naturalAff (Calc _ x y) = naturalAff x && naturalAff y
naturalAff _ = False

strictlyPositive :: Aff -> Bool
strictlyPositive a@(Aff n _) = n > 0 && naturalAff a
strictlyPositive _ = False

-- Apply substitutions simultaneously. Each new pivot is already normalized
-- and is also substituted into earlier right-hand sides.
substAff :: Equations -> Aff -> Aff
substAff [] a = a
substAff env (Calc op x y) = computeAff op (substAff env x) (substAff env y)
substAff env (Shape c xs) = Shape c (map (substAff env) xs)
substAff env v@(ShapeVar x) =
  case lookupStr x env of
    Nothing -> v
    Just (Aff n [(y,k)]) | n == 0 && k == 1 -> ShapeVar y
    Just t -> t
substAff env (Aff n ts) =
  let get x = case lookupStr x env of { Just b -> b; Nothing -> variable x }
      step a (x,k) = plusAff a (scaleAff k (foldl timesAff (constant 1) (map get (factors x))))
  in foldl step (Aff n []) ts

extendEq :: Str -> Aff -> Equations -> Equations
extendEq x a env = (x,a) : map (\(y,b) -> (y,substAff [(x,a)] b)) env

-- Solve only exact integral pivots. An inference variable also needs a
-- proof that its solution stays in Nat in the current scope.
pivots :: Aff -> [(Str,Aff)]
pivots (Aff n ts) =
  let solve (x,k) =
        let rest = filter (\(y,_) -> not (strEq x y)) ts
            divides z = rem z k == 0
        in if strIndexOf '*' x < 0 && not (any (\(y,_) -> elemStr x (factors y)) rest)
              && divides n && all (\(_,v) -> divides v) rest
           then [(x,Aff (quot (-n) k) (map (\(y,v) -> (y,quot (-v) k)) rest))]
           else []
  in concatMap solve ts
pivots _ = []

-- Every row means c + sum(ai*xi) >= 0 over mathematical integers.
-- Dividing all variable coefficients by their gcd permits rounding the
-- constant DOWN even when it is negative. No rounding of a witness.
tighten :: Aff -> Aff
tighten a@(Aff c ts) =
  let k = foldl (\d (_,v) -> gcd d v) 0 ts
  in if k <= 1 then a else Aff (div c k) (map (\(x,v) -> (x,quot v k)) ts)

complement :: Aff -> Aff
complement a = minusAff (constant (-1)) a

smallCoefficient :: Integer -> Bool
smallCoefficient v = abs v <= 100000000000000000000000000000000000000000000000000000000000000000000000000000000

-- Integer tightening and Fourier-Motzkin elimination. A negative constant
-- is a certificate of infeasibility. Exhaustion or a feasible relaxation
-- gives no certificate. Row, coefficient and work limits bound expansion.
-- Keep an optional column to project *necessary* bounds for a later
-- integer split. A resource limit yields neither a contradiction nor bounds.
linearProject :: Str -> [Aff] -> (Bool,[Aff])
linearProject keep rows =
  let vars = nubStr (concatMap (\(Aff _ ts) -> map fst ts) rows)
      domain x = if strStartsWith "!size" x && strIndexOf '*' x < 0
                 then [variable x,minusAff (constant maxBound) (variable x)] else [variable x]
      bad (Aff c ts) = null ts && c < 0
      bounded (Aff c ts) = smallCoefficient c && all (smallCoefficient . snd) ts
      coeff x (Aff _ ts) = case lookupStr x ts of { Just k -> k; Nothing -> 0 }
      split x rs =
        let add a (ps,ns,zs) =
              let k = coeff x a
              in if k > 0 then ((k,a):ps,ns,zs)
                 else if k < 0 then (ps,(k,a):ns,zs) else (ps,ns,a:zs)
        in foldr add ([],[],[]) rs
      cost x rs = let (ps,ns,_) = split x rs in length ps * length ns
      eliminate left xs rs =
        let active = filter (\(Aff _ ts) -> not (null ts)) rs
        in if any bad rs then (True,[])
           else if null active || length active > 256 || length active > left || not (all bounded active)
           then (False,[])
           else if null xs then (False,active)
           else let best x y = if cost y active < cost x active then y else x
                    x = foldl best (head xs) (tail xs)
                    (pos,neg,zero) = split x active
                    combine (p,a) (q,b) = tighten (plusAff (scaleAff (-q) a) (scaleAff p b))
                    count = length pos * length neg + length zero
                in if count > 256 then (False,[])
                   else eliminate (left - length active) (filter (\v -> not (strEq v x)) xs)
                                  (zero ++ concatMap (\p -> map (combine p) neg) pos)
  in if length vars > 64 then (False,[])
     else eliminate 4096 (filter (\x -> not (strEq x keep)) vars) (map tighten rows ++ concatMap domain vars)

linearRefuted :: [Aff] -> Bool
linearRefuted rows = fst (linearProject "" rows)

-- Lift nonnegative products into the linear relaxation. In particular
-- (x-1)*(y-1) and x*(x-1) supply lower bounds not implied by independent
-- product columns. The latter is nonnegative for integral x only.
productRows :: [Aff] -> [Aff]
productRows rows =
  let keys = nubStr [x | Aff _ ts <- rows, (x,_) <- ts, strIndexOf '*' x >= 0]
      vars = nubStr (concatMap factors keys)
      linear (Aff _ ts) = length ts <= 6 && all (\(x,_) -> strIndexOf '*' x < 0) ts
      relevant (Aff _ ts) = any (\(x,_) -> elemStr x keys) ts
      ps = take 8 (filter linear rows)
      add a b = let t = timesAff a b in if relevant t then [t] else []
      pairs [] = []
      pairs (p:rs) = concatMap (add p) (p:rs) ++ pairs rs
      -- For any integer difference d, all of d^2 and d*(d +/- 1)
      -- are nonnegative. Generate only for cross terms in the query.
      gap key = case factors key of
        [x,y] | not (strEq x y) ->
          let d = minusAff (variable x) (variable y)
              sq = timesAff d d
          in [sq,minusAff sq d,plusAff sq d]
        _ -> []
      lift x = let a = variable x
               in add a (minusAff a (constant 1)) ++ concatMap (add a) ps
  in if null keys || length vars > 12 then [] else concatMap lift vars ++ pairs ps ++ concatMap gap (take 16 keys)

-- Add necessary rows for same-degree powers of naturals and homogeneous
-- quadratic forms in monomials. For a negative square coefficient -A
-- and cross coefficient B use (2*A*u-B*v)^2, without taking square roots.
powerRows :: [Aff] -> [Aff]
powerRows rows =
  let purePower x =
        case factors x of
          a:as | not (null as) && all (strEq a) as -> Just (a,length as)
          _ -> Nothing
      order (Aff c [(x,k),(y,h)]) | c <= 0 && k == (-h) =
        case (purePower x,purePower y) of
          (Just (a,i),Just (b,j)) | i == j ->
            let d = minusAff (variable a) (variable b)
            in [plusAff (if k > 0 then d else scaleAff (-1) d) (constant (if c < 0 then (-1) else 0))]
          _ -> []
      order _ = []
      square (u,a) (v,c) (w,b)
        | a < 0 && c < 0 && b > 0 && not (strEq u v) &&
          length (factors u) + length (factors v) <= 32 &&
          -- u*v = w*w. Check the factor lists without doubling the
          -- compiler's degree bound for an intermediate product.
          strEq (strJoin "*" (sortKeys (factors u ++ factors v))) (strJoin "*" (sortKeys (factors w ++ factors w))) =
            [Aff 0 [(u,4*a*a),(w,4*a*b),(v,b*b)]]
      square _ _ _ = []
      sortKeys xs =
        let insert x [] = [x]
            insert x (y:ys) = if x <= y then x:y:ys else y:insert x ys
        in foldr insert [] xs
      -- On natural w the forward differences of b*w + a*w^d
      -- decrease for a < 0, d >= 2. Beyond b they are negative.
      -- Bound disjoint pairs even when their monomials share factors.
      peak (Aff c ts) =
        let go n [] = Aff n []
            go n ((w,b):rest) =
              let keep _ = case go n rest of { Aff k more -> Aff k ((w,b):more) }
                  match d key =
                    if d * length (factors w) > 16 then keep () else
                    let v = productKey w key
                    in case lookupStr v rest of
                      Just a | a < 0 ->
                        let value x = b*x + a*foldl (*) 1 (replicate d x)
                            best lo hi =
                              if lo >= hi then value lo else
                              let m = quot (lo+hi) 2
                              in if value (m+1) > value m then best (m+1) hi else best lo m
                            k = quot b ((-2)*a)
                            top = if d == 2 then max (value k) (value (k+1)) else best 0 b
                        in go (n+top) (filter (\(x,_) -> not (strEq x v)) rest)
                      _ -> match (d+1) v
              in if b <= 0 || not (smallCoefficient b) then keep () else match 2 w
            result@(Aff _ more) = go c (filter (\(_,b) -> b > 0) ts ++ filter (\(_,b) -> b < 0) ts)
        in if length more < length ts then [result] else []
      cuts (Aff _ ts) | length ts >= 3 && length ts <= 8 =
        concat [square x y z | x <- ts,y <- ts,z <- ts]
      cuts _ = []
  in concatMap order rows ++ concatMap peak rows ++ take 16 (concatMap cuts (take 8 rows))

-- Eliminate a pivot from -a*x^2 + b*x + p >= 0 without enumerating
-- x. Here b and p can be polynomials in the other variables. The
-- distance of b from the lattice generated by 2*a and the coefficients
-- of b lower-bounds |2*a*x-b|, including the odd-square case.
quadraticRows :: [Aff] -> [Aff]
quadraticRows rows =
  let pivot (Aff c ts) x =
        let classify (v,k) (a,b,p) =
              let vs = factors v
                  rest = filter (\y -> not (strEq x y)) vs
              in case length vs - length rest of
                   0 -> (a,b,plusAff p (Aff 0 [(v,k)]))
                   1 -> (a,plusAff b (if null rest then Aff k [] else Aff 0 [(strJoin "*" rest,k)]),p)
                   2 | null rest -> (a-k,b,p)
                   _ -> (a,b,plusAff p (Aff 0 [(v,k)]))
            (a,b@(Aff k bs),p) = foldr classify (0,constant 0,Aff c []) ts
            g = foldl (\d (_,h) -> gcd d h) (2*a) bs
            r = mod k g
            gap = min r (g-r)
        in if a <= 0 || elemStr x (affVars p) || length bs > 16 || any (\(v,_) -> length (factors v) > 8) bs
           then Nothing
           else Just (tighten (plusAff (minusAff (timesAff b b) (Aff (gap*gap) [])) (scaleAff (4*a) p)))
      descend :: Int -> Aff -> [Aff]
      descend fuel row@(Aff c ts)
        | fuel > 0 && length ts <= 128 && smallCoefficient c && all (smallCoefficient . snd) ts =
          let try [] = []
              try ((v,k):rest) = case factors v of
                [x,y] | k < 0 && strEq x y -> case pivot row x of
                  Just next -> next:descend (fuel-1) next
                  Nothing -> try rest
                _ -> try rest
          in try ts
      descend _ _ = []
  in take 48 (concatMap (descend 24) (take 24 rows))

-- Cancel a common variable only after proving strict positivity from
-- the entire conjunction. For p*t >= c > 0, integrality gives t >= 1.
cancelRows :: [Aff] -> [Aff]
cancelRows rows =
  let remove x [] = []
      remove x (y:ys) = if strEq x y then ys else y:remove x ys
      divide x z (v,k) = case remove x (factors v) of
        [] -> plusAff z (Aff k [])
        vs -> plusAff z (Aff 0 [(strJoin "*" vs,k)])
      cancel positive (Aff n ts) | n <= 0 && not (null ts) =
        let common x = all (\(v,_) -> elemStr x (factors v)) ts
        in case filter common positive of
             [] -> []
             x:_ -> let r = foldl (divide x) (constant (if n < 0 then (-1) else 0)) ts
                    in r : cancel positive r
      cancel _ _ = []
      keys = nubStr [v | Aff _ ts <- rows,(v,_) <- ts,strIndexOf '*' v >= 0]
      proven x = linearRefuted (scaleAff (-1) (variable x) : rows)
      positive = filter proven (take 12 (nubStr (concatMap factors keys)))
  in if null keys then [] else take 64 (concatMap (cancel positive) rows)

-- Consequences of products of nonnegative rows. Include nonlinear
-- factors already present in the query, but never expand past the degree
-- limit or use the converse (a nonnegative product has two possible signs).
liftProducts :: [Aff] -> [Aff]
liftProducts rows =
  let keys = nubStr [x | Aff _ ts <- rows,(x,_) <- ts]
      degree (Aff _ ts) = foldl max 0 [length (factors x) | (x,_) <- ts]
      useful a@(Aff _ ts) = not (null ts) && length ts <= 6 && degree a <= 15
      ps = take 8 (filter useful rows)
      monomials = take 12 (nubStr (keys ++ concatMap factors keys))
      times a b = if degree a + degree b <= 16 then [timesAff a b] else []
      withRow a = concatMap (\x -> times a (variable x)) monomials
      pairs [] = []
      pairs (a:as) = concatMap (times a) (a:as) ++ pairs as
  in if length keys > 20 || not (any (\a -> degree a > 1) ps) then []
     else take 80 (concatMap withRow ps ++ pairs ps)

-- Reduce polynomial rows modulo exact equalities. Use a positive
-- multiplier even if the leading coefficient of the equality is
-- negative. Neither integer rounding nor division by a variable is
-- valid here. Additional pairs cancel a shared leading monomial.
idealRows :: [Aff] -> [Aff]
idealRows rows =
  let degree x = length (factors x)
      larger x y = degree x > degree y || (degree x == degree y && x > y)
      lead (Aff _ (p:ps)) = foldl (\a b -> if larger (fst b) (fst a) then b else a) p ps
      within (Aff c ts) = length ts <= 24 && smallCoefficient c && all (smallCoefficient . snd) ts
      same a b = case minusAff a b of { Aff 0 [] -> True; _ -> False }
      original = [a | a@(Aff _ ts) <- rows,not (null ts),within a,
                      snd (lead a) > 0,any (same (scaleAff (-1) a)) rows]
      -- The input lists are sorted multisets of variable names.
      excess [] ys = ([],ys)
      excess xs [] = (xs,[])
      excess (x:xs) (y:ys)
        | strEq x y = excess xs ys
        | x < y = let (a,b) = excess xs (y:ys) in (x:a,b)
        | otherwise = let (a,b) = excess (x:xs) ys in (a,y:b)
      multiple [] p = p
      multiple xs p = timesAff (variable (strJoin "*" xs)) p
      cancel k p h q =
        let g = gcd k h
        in minusAff (scaleAff (quot h g) p) (scaleAff (quot k g) q)
      pairs p q =
        let (x,k) = lead p
            (y,h) = lead q
            (a,b) = excess (factors x) (factors y)
        in if length a == degree x || degree x + length b > 16 then []
           else [cancel k (multiple b p) h (multiple a q)]
      reduce basis left p@(Aff _ ts)
        | left <= 0 || null ts || not (within p) = p
        | otherwise =
          let step [] = p
              step ((v,c):vs) =
                let try [] = step vs
                    try (q:qs) =
                      let (y,h) = lead q
                      in case excess (factors v) (factors y) of
                        (a,[]) -> reduce basis (left-1) (cancel c p h (multiple a q))
                        _ -> try qs
                in try basis
          in step ts
      extend basis =
        let combos [] = []
            combos (p:ps) = concatMap (pairs p) ps ++ combos ps
            add bs q =
              let r@(Aff _ ts) = reduce bs 16 q
              in if null ts || length bs >= 16 || not (within r) then bs
                 else (if snd (lead r) > 0 then r else scaleAff (-1) r):bs
        in foldl add basis (take 24 (combos basis))
      base = take 10 original
      useful (Aff _ ts) = any (\(v,_) -> degree v > 1) ts
  in if length rows > 64 || null base || not (any useful rows) then []
     else let basis = extend base
              reduced = [q | p <- rows,within p,q <- [reduce basis 32 p],within q,not (same p q)]
              more = take (length basis - length base) basis
          in reduced ++ concat [[q,scaleAff (-1) q] | q <- more]

-- Equality is represented by a row and its negation. A natural solution
-- must induce a solution in every residue ring, including composite ones.
-- Zero coefficients after reduction do not introduce search dimensions.
residueRefuted :: [Aff] -> Bool
residueRefuted rows =
  let opposite a b = case plusAff a b of { Aff 0 [] -> True; _ -> False }
      useful a@(Aff _ ts) = length ts <= 8 && any (\(x,_) -> strIndexOf '*' x >= 0) ts &&
                            any (opposite a) rows
      equalities = take 6 (filter useful rows)
      impossible (Aff c ts) modulus =
        let m = fromInt modulus
            terms = [(factors v,mod a m) | (v,a) <- ts,mod a m /= 0]
            vars = nubStr (concatMap fst terms)
            get env x = case lookupStr x env of { Just z -> z; _ -> 0 }
            eval env (vs,a) = foldl (\p x -> mod (p * get env x) m) a vs
            search env [] = mod (c + sum (map (eval env) terms)) m == 0
            search env (x:xs) = any (\i -> search ((x,fromInt i):env) xs) [0..modulus-1]
        in length vars <= 3 && foldl (*) 1 (map (\_ -> modulus) vars) <= 256 && not (search [] vars)
      -- For a prime p, x^p and x agree at every residue, including
      -- zero. Preserve positive exponents when folding repeated factors.
      -- Exact equalities can then share columns across the entire system.
      joint prime =
        let p = fromInt prime
            key v =
              let xs = factors v
                  count x = length (filter (strEq x) xs)
                  power x = replicate (1 + mod (count x - 1) (prime-1)) x
              in strJoin "*" (concatMap power (nubStr xs))
            trim (Aff c ts) = Aff (mod c p) [(v,mod k p) | (v,k) <- ts,mod k p /= 0]
            row (Aff c ts) = trim (Aff c (foldl addTerm [] [(key v,mod k p) | (v,k) <- ts]))
            eliminate [] = False
            eliminate (Aff c []:rs) = c /= 0 || eliminate rs
            eliminate (pivot@(Aff _ ((x,k):_)):rs) =
              let update r@(Aff _ ts) = case lookupStr x ts of
                    Just h -> trim (minusAff (scaleAff k r) (scaleAff h pivot))
                    _ -> r
                  keep (Aff _ ts) = length ts <= 32
              in eliminate (filter keep (map update rs))
            selected = take 16 [a | a@(Aff _ ts) <- rows,length ts <= 16,not (null ts),
                                  snd (head ts) > 0,any (opposite a) rows]
        in eliminate (map row selected)
  in any (\eq -> any (impossible eq) [2,3,4,5,7,8,9,11,13,16]) equalities ||
     (not (null equalities) && any joint [2,3,5,7])

-- Recover the other radix only when a polynomial identity certifies
-- the factorization. A failed search leaves the original division intact.
radixFactor :: Aff -> Aff -> Maybe Aff
radixFactor whole@(Aff _ _) base@(Aff _ _) =
  let remove _ [] = Nothing
      remove x (y:rest) | strEq x y = Just rest
      remove x (y:rest) = case remove x rest of { Just zs -> Just (y:zs); _ -> Nothing }
      divide Nothing _ = Nothing
      divide (Just xs) y = remove y xs
      parts (Aff n ts) = (if n == 0 then [] else [([],n)]) ++ [(factors x,k) | (x,k) <- ts]
      first left@(xs,_) right@(ys,_) =
        if length xs > length ys ||
           (length xs == length ys && strJoin "*" xs > strJoin "*" ys) then left else right
      leading (p:ps) = foldl first p ps
      ds = parts base
      degree = foldl max 0 (map (length . fst) ds)
      -- A quotient difference can have either sign. Recheck the entire
      -- identity over the integers, even after an exact last division.
      step 0 _ _ _ = Nothing
      step fuel (vs,h) rest q =
        case parts rest of
          [] -> if null (parts q) || length (parts q) * length ds > 256 then Nothing
                else case minusAff whole (timesAff q base) of
                  Aff 0 [] -> Just q
                  _ -> Nothing
          rs -> let (xs,k) = leading rs
                in case foldl divide (Just xs) vs of
                  Just fs | rem k h == 0 && length fs + degree <= 16 ->
                    let c = quot k h
                        piece = if null fs then Aff c [] else Aff 0 [(strJoin "*" fs,c)]
                        next = minusAff rest (timesAff piece base)
                    in if length (parts next) <= 32
                       then step (fuel-1) (vs,h) next (plusAff q piece) else Nothing
                  _ -> Nothing
  in if null ds || length ds > 16 || length (parts whole) > 32
     then Nothing else step 33 (leading ds) whole (constant 0)
radixFactor _ _ = Nothing

-- One fresh quotient per normalized dividend/divisor. Both div and mod
-- share it. Each defining pair enforces 0 <= x - d*q < d over integers.
divisionRows :: [Aff] -> [Aff]
divisionRows rows =
  let lower z@(Calc op (Calc "%" x m) d) state | elemStr op ["/","%"] =
        case radixFactor m d of
          Just e -> lower (if strEq op "%" then Calc "%" x d else Calc "%" (Calc "/" x d) e) state
          Nothing -> ordinary z state
      lower z state = ordinary z state
      ordinary (Calc op a b) state =
        let (x,s) = lower a state
            (y,t@((defs,atoms),rs)) = lower b s
            equal u v = case minusAff u v of { Aff c [] -> c == 0; _ -> False }
            -- An abstract recurrence result is a natural, never a
            -- quotient. Intern it only after substitution, with both
            -- the qualified family and every argument in the key.
            atom _ =
              case [q | (tag,u,v,q) <- atoms,strEq op tag,equal x u,equal y v] of
                q:_ -> (q,t)
                [] -> let q = variable (strAppend "$state" (showInt (length atoms)))
                      in (q,((defs,(op,x,y,q):atoms),rs))
            -- Share floor(floor(u/v)/y) with floor(u/(v*y)).
            -- Keep the original digit interval at each use, including
            -- when another expression introduced the column first.
            canonical _ = case filter (\(_,_,q) -> equal x q) defs of
              (u,v,_):_ -> (u,timesAff v y,True)
              [] -> (x,y,False)
            bounds u v q more =
              let r = minusAff u (timesAff v q)
              in r:minusAff (minusAff v (constant 1)) r:minusAff u q:more
            divide (num,den,nested) =
              let same (z,h,_) = equal h den && equal num z
                  use q ds more =
                    let extra = if nested then bounds x y q more else more
                    in (if strEq op "/" then q else minusAff x (timesAff y q),((ds,atoms),extra))
                  -- floor((z+h*d)/d) = floor(z/d)+h for signed h.
                  -- This also works after lowering another quotient in d.
                  shift [] = Nothing
                  shift ((z,d,w):ws) | equal d den =
                    case radixFactor (minusAff num z) den of
                      Just h -> Just (plusAff w h)
                      _ -> shift ws
                  shift (_:ws) = shift ws
              in case filter same defs of
                (_,_,q):_ -> use q defs rs
                [] -> case shift (take 12 defs ++ [(constant 0,den,constant 0)]) of
                  Just q -> use q ((num,den,q):defs) rs
                  Nothing -> let q = variable (strAppend "$quot" (showInt (length defs)))
                             in use q ((num,den,q):defs) (bounds num den q rs)
        in if elemStr op ["+","*"] then (computeAff op x y,t)
           else if strStartsWith "$rec:" op then atom () else divide (canonical ())
      ordinary x s = (x,s)
      step (defs,rs) a =
        let (x,(ds,more)) = lower a (defs,rs)
        in (ds,x:more)
  in snd (foldl step (([],[]),[]) rows)

-- Factor a polynomial as x*p+q with x natural. An upper bound on p
-- suffices even when p is negative. Nothing denotes an unbounded top.
data BoundPoly = BoundLeaf Integer | BoundStep Str BoundPoly BoundPoly

intervalRefuted :: [Aff] -> Bool
intervalRefuted rows =
  let compile c [] = BoundLeaf c
      compile c terms@((x:_,_):_) =
        let split (y:ys,k) (n,ps,qs) | strEq x y =
              if null ys then (n+k,ps,qs) else (n,(ys,k):ps,qs)
            split t (n,ps,qs) = (n,ps,t:qs)
            (a,ps,qs) = foldr split (0,[],[]) terms
        in BoundStep x (compile a ps) (compile c qs)
      toPoly (Aff c ts) = compile c [(factors x,k) | (x,k) <- ts]
      at box x = case lookupStr x box of { Just b -> b; _ -> (0,Nothing) }
      top box (BoundLeaf k) = Just k
      top box (BoundStep x p q) =
        let (lo,hi) = at box x
        in case top box q of
          Just b -> case hi of
            Just 0 -> Just b
            _ -> case top box p of
              Just a | a <= 0 -> Just (lo*a+b)
              Just a -> case hi of { Just h -> Just (h*a+b); _ -> Nothing }
              _ -> Nothing
          _ -> Nothing
      -- Pull out one occurrence of x, even when it isn't the first
      -- factor in the sorted key. From 0 <= x*p+q <= x*u+v we obtain
      -- an integer bound on x. Repeated occurrences remain inside p.
      cuts row@(Aff c ts) =
        let remove x (y:ys) | strEq x y = ys
            remove x (y:ys) = y:remove x ys
            remove _ [] = []
            make x =
              let split (v,k) (n,ps,qs) =
                    let vs = factors v
                    in if not (elemStr x vs) then (n,ps,(vs,k):qs)
                       else case remove x vs of
                         [] -> (n+k,ps,qs)
                         rest -> (n,(rest,k):ps,qs)
                  (n,ps,qs) = foldr split (0,[],[]) ts
              in (x,compile n ps,compile c qs)
        in map make (nubStr (affVars row))
      narrow box (x,p,q) =
        let (l,h) = at box x
            update a b = (x,(a,b)):filter (\(v,_) -> not (strEq v x)) box
        in case (top box p,top box q) of
          (Just u,Just v) | u < 0 ->
            let k = div v (-u)
            in update l (Just (case h of { Nothing -> k; Just b -> min b k }))
          (Just u,Just v) | u > 0 -> update (max l (-(div v u))) h
          _ -> box
      -- With negative leading coefficient, x > sum of all positive
      -- lower coefficients makes a univariate row strictly negative.
      cap (Aff c ts) =
        let term (v,k) = case factors v of
              x:xs | all (strEq x) xs -> [(x,(1+length xs,k))]
              _ -> []
            powers = concatMap term ts
        in case powers of
          (x,p):ps | length powers == length ts && all (\(v,_) -> strEq x v) ps &&
                     snd (foldl (\a b -> if fst a > fst b then a else b) p (map snd ps)) < 0 ->
            [(x,max 0 c + sum [k | (_,k) <- ts,k > 0])]
          _ | all (\(_,k) -> k < 0) ts -> [(x,max 0 c) | (x,_) <- powers]
          _ -> []
      tight = map tighten rows
      caps = concatMap cap tight
      domain x =
        let low = foldl max 0 [(-k) | Aff k [(y,a)] <- tight,a == 1,strEq x y]
            highs = [k | (y,k) <- caps,strEq x y]
        in (x,(low,case highs of { [] -> Nothing; k:ks -> Just (foldl min k ks) }))
      empty (_,(l,Just h)) = l > h
      empty _ = False
      width (_,(l,Just h)) = h-l
      width _ = 0
      widest a b = if width a >= width b then a else b
      impossible box p = case top box p of { Just k -> k < 0; _ -> False }
      -- Thread a single budget through both halves. Even one open
      -- leaf (including exhaustion) invalidates the entire certificate.
      search 0 _ _ = Nothing
      bounds = concatMap cuts tight
      refine box = foldl narrow box bounds
      search fuel ps initial =
        let box = refine initial
        in if any empty box || any (impossible box) ps then Just (fuel-1)
        else case foldl widest (head box) (tail box) of
          (x,(l,Just h)) | l < h ->
            let mid = quot (l+h) 2
                half a b = (x,(a,Just b)) : filter (\(v,_) -> not (strEq v x)) box
            in case search (fuel-1) ps (half l mid) of
              Just left -> search left ps (half (mid+1) h)
              _ -> Nothing
          _ -> Nothing
      vars = nubStr (concatMap affVars rows)
      keys = [x | Aff _ ts <- rows,(x,_) <- ts]
  in length keys <= 64 && any (\x -> strIndexOf '*' x >= 0) keys && length vars <= 8 &&
     (case search 511 (map toPoly tight) (refine (map domain vars)) of { Just _ -> True; _ -> False })

-- In a nonnegative product w^d the integer inverse of a constant
-- bound can be found by bisection. Clamp intermediate powers at the
-- first value exceeding the target, even with very large literals.
rootRows :: [Aff] -> [Aff]
rootRows rows =
  let power v =
        let xs = factors v
            counts = [(x,length (filter (strEq x) xs)) | x <- nubStr xs]
            degree = fromInt (length xs)
            d = integerToInt (foldl (\n (_,k) -> gcd n (fromInt k)) degree counts)
        in if d < 2 then Nothing else
           Just (d,strJoin "*" (concat [replicate (quot k d) x | (x,k) <- counts]))
      invert high n (v,k) =
        case power v of
          Nothing -> []
          Just (d,x) ->
            let cap = if high then quot n (-k) else quot (n-1) k
                fits a = foldl (\p _ -> min (cap+1) (p*a)) 1 [1..d] <= cap
                root l r = if l+1 >= r then l else
                  let m = quot (l+r) 2
                  in if fits m then root m r else root l m
                bound = root 0 (cap+1)
            in if high then [Aff bound [(x,-1)]] else [Aff (-bound-1) [(x,1)]]
      derive (Aff c ts) | smallCoefficient c && length ts <= 32 =
        let negative = filter (\(_,k) -> k < 0) ts
        in case filter (\(_,k) -> k > 0) ts of
          [] | c >= 0 -> concatMap (invert True c) negative
          [t] | c < 0 -> invert False (-c) t
          _ -> []
      derive _ = []
  in take 48 (concatMap derive rows)

-- Weighted arithmetic/geometric mean on monomials. Compare exponent
-- counts directly, never expand the repeated product. If the weighted
-- geometric mean is w, the negative terms dominate their weight times w.
meanRefuted :: Aff -> Bool
meanRefuted (Aff c ts) | c < 0 && length ts >= 3 && length ts <= 64 =
  case filter (\(_,k) -> k > 0) ts of
    [(w,b)] ->
      let parts = [(factors v,-k) | (v,k) <- ts,k < 0]
          total = sum (map snd parts)
          count x xs = fromInt (length (filter (strEq x) xs))
          factorsW = factors w
          balanced x = total*count x factorsW == sum [a*count x vs | (vs,a) <- parts]
      in b <= total && all balanced (nubStr (factorsW ++ concatMap fst parts))
    _ -> False
meanRefuted _ = False

-- Exhaust small *widths*, including intervals far from zero. Split only
-- when the rounded univariate bounds cover every possible integer value.
refuted :: [Aff] -> Bool
refuted rows =
  let search limit rs =
        let factorsOfProducts = nubStr [v | Aff _ ts <- rs, (key,_) <- ts, strIndexOf '*' key >= 0, v <- factors key]
            projected = concatMap (\v -> snd (linearProject v rs)) (take 4 factorsOfProducts)
            lower tight x = foldl max 0 [(-k) | Aff k [(y,a)] <- tight,a == 1,strEq x y]
            upper tight (Aff k [(x,a)]) | a == (-1) && k >= 0 && strIndexOf '*' x < 0 =
              let lo = lower tight x
              in if lo <= k && k-lo < 16 then [((x,lo),integerToInt (k-lo)+1)] else []
            upper _ _ = []
            options tight = concatMap (upper tight) tight
            candidates = case options (map tighten rs) of
              [] -> options projected
              direct -> direct
            branch ((x,lo),n) = n <= limit && all (\i ->
              search (quot limit n) (map (substAff [(x,Aff (lo+fromInt i) [])]) rs)) [0..n-1]
            -- If a nonnegative product must be zero, split on its
            -- distinct factors instead of all the values of each one.
            zeros = [nubStr (factors v) | Aff c ts <- rs,c == 0,all (\(_,k) -> k < 0) ts,
                     (v,_) <- ts,strIndexOf '*' v >= 0]
            split xs = max 2 (length xs) <= limit && all (\x ->
              search (quot limit (max 2 (length xs))) (map (substAff [(x,constant 0)]) rs)) xs
            powers = powerRows rs
            projections = quadraticRows rs
        in any meanRefuted rs || linearRefuted rs || (not (null powers) && linearRefuted (rs ++ powers)) ||
           (not (null projections) && (any (\(Aff c ts) -> null ts && c < 0) projections ||
             linearRefuted (rs ++ projections))) ||
           linearRefuted (rs ++ productRows rs) ||
           (case cancelRows rs of { [] -> False; extra -> linearRefuted (rs ++ extra) }) ||
           residueRefuted rs ||
           (case liftProducts rs of { [] -> False; extra -> linearRefuted (rs ++ extra) }) ||
           (case (candidates,zeros) of
              ([],[]) -> False
              ([],xs:_) -> split xs
              (p:ps,zs) ->
                let best = foldl (\a b -> if snd b < snd a then b else a) p ps
                in case zs of
                  xs:_ | max 2 (length xs) < snd best -> split xs
                  _ -> branch best)
      lowered = divisionRows rows
      roots = rootRows lowered
      ideal = idealRows lowered
  in length lowered <= 256 &&
     ((not (null roots) && linearRefuted (roots ++ lowered)) ||
      (not (null ideal) && (linearRefuted ideal || linearRefuted (ideal ++ lowered))) || search 128 lowered ||
      (not (null roots) && intervalRefuted (roots ++ lowered)) || intervalRefuted lowered)

-- Keep the original inequalities as well as exact substitutions. Dropping
-- a pivot would also drop its nonnegativity and any machine upper bound.
data Facts = Facts Bool Equations [Aff] | Paths Facts [Facts]

commonFacts :: Facts -> Facts
commonFacts (Paths base _) = base
commonFacts f = f

-- Retain disjunctive alternatives only for proof obligations. A
-- metavariable solution must be valid on every path, so substitution
-- always uses the shared environment, never the first alternative.
eitherFacts :: Facts -> Facts -> Facts -> Facts
eitherFacts base a b =
  let leaves (Paths _ xs) = xs
      leaves f = [f]
      choices = leaves a ++ leaves b
  in if length choices > 16 then base else Paths (commonFacts base) choices

assumeRows :: Facts -> [Aff] -> Facts
assumeRows (Paths base paths) rows = Paths (assumeRows base rows) (map (\f -> assumeRows f rows) paths)
assumeRows (Facts dead env old) rows = Facts dead env (rows ++ old)

assume :: Facts -> Aff -> Aff -> Facts
assume (Paths base paths) a b = Paths (assume base a b) (map (\f -> assume f a b) paths)
assume f@(Facts dead env rows) a b =
  let bind x v = if elemStr x (affVars v) then Facts True env rows
                 else Facts dead (extendEq x v env) rows
  in case (substAff env a,substAff env b) of
       (ShapeVar x,ShapeVar y) | strEq x y -> f
       (ShapeVar x,v) -> bind x v
       (v,ShapeVar x) -> bind x v
       (Shape c xs,Shape d ys) ->
         if strEq c d && length xs == length ys then foldl (\z (x,y) -> assume z x y) f (zip xs ys)
         else Facts True env rows
       (x,y) ->
         let raw = minusAff a b
             d = minusAff x y
             ps = pivots d
             good = filter (\(_,v) -> naturalAff v) ps
             next = case good ++ ps of { [] -> env; (v,u):_ -> extendEq v u env }
         in Facts (dead || strictlyPositive d || strictlyPositive (scaleAff (-1) d))
                  next (raw : scaleAff (-1) raw : rows)

unreachable :: Facts -> Bool
unreachable (Paths _ paths) = all unreachable paths
unreachable (Facts b _ rows) = b || refuted rows

entails :: Facts -> Aff -> Bool
entails (Paths _ paths) goal = all (\f -> entails f goal) paths
entails (Facts dead env rows) goal =
  dead || naturalAff (substAff env goal) || refuted (complement goal : rows)

predicateD :: PType -> [Aff]
predicateD (PTArith l op a b) =
  let x = indexExpr True a
      y = indexExpr True b
      d = minusAff x y
      r = minusAff y x
  in case op of
       ">=" -> [d]
       "<=" -> [r]
       ">" -> [complement r]
       "<" -> [complement d]
       "==" -> [d,r]
       _ -> dieLoc l "invalid Nat comparison"
predicateD t = dieLoc (ptypeLoc t) "expected a Nat comparison"

affText :: Aff -> Str
affText (Calc "$rec:power" x y) = strConcat ["(",affText x," ^ ",affText y,")"]
affText (Calc op x y) | strStartsWith "$rec:call:" op =
  let args (Calc "$rec:args" a b) = affText a:args b
      args _ = []
  in strConcat [strDrop 10 op,"(",strJoin ", " (affText x:args y),")"]
affText (Calc op x y) = strConcat ["(",affText x," ",op," ",affText y,")"]
affText (ShapeVar x) = x
affText (Shape c xs) = strConcat ["(",strJoin " " (c:map affText xs),")"]
affText (Aff n ts) =
  let term (x,k) = if k == 1 then x else strConcat [strFromChars (show k),"*",x]
  in strJoin " + " (map term ts ++ if n /= 0 || null ts then [strFromChars (show n)] else [])

data DT = DC Str [Aff] [DT] | DV Str | DF DT DT | Pi Str Str DT | Sigma Str Str DT | Require [Aff] DT
        | DAll [Str] DT | DPoly [Str] DT
type Families = StrMap [Str]
data Plan = Plan Families (StrMap DT) Str (StrMap ()) (StrMap DT)
data Solution = Sol Int Equations [(Str,DT)]

indexFamilies :: Plan -> Families
indexFamilies (Plan fs _ _ _ _) = fs

-- Only used by interactive queries. The source form includes both the
-- erased binders and the original action row. Neither goes into Spec.
dependentDisplay :: Plan -> [Module] -> StrMap Str
dependentDisplay (Plan fs sigs _ _ _) ms =
  let addCon m (IndexedCon _ c t) = smInsert c (showPType t) m
      addCon m _ = m
      add m (DSig _ names ctx t) =
        foldl (\a n -> if smMember n sigs then smInsert n (strAppend (showContext ctx) (showPType t)) a else a) m names
      add m d@(DStatic _ name _ _ _) = smInsert name (showDeclSummary d) m
      add m d@(DNewtype _ _ name vs _ _) | any isIndexBinder vs = smInsert name (showDeclSummary d) m
      add m d@(DData _ _ name ["$enum"] _ _) = smInsert name (showDeclSummary d) m
      add m d@(DData _ _ name vs cs _) | any isIndexBinder vs =
        foldl addCon (smInsert name (showDeclSummary d) m) cs
      add m _ = m
  in foldl (\m (Module _ _ _ _ ds) -> foldl add m ds) smEmpty ms

sizeName, pairName, packName :: Str
sizeName = "Data.Sized.Size"
pairName = "Data.Sized.Package"
packName = "Data.Sized.Pack"

-- The tag order is private to the checker.
-- Match the nominal kind before using an ordinal in the equality solver.
enumKey :: Str -> Str
enumKey n = strAppend "$enum:" n

enumValue :: Families -> Str -> Str -> Maybe Aff
enumValue fs k c =
  let go _ [] = Nothing
      go i (a:as) = if strEq a c then Just (constant i) else go (i+1) as
  in case smLookup (if payloadKind k then strAppend "$shape:" (kindHead k) else enumKey k) fs of
       Nothing -> Nothing
       Just cs -> go 0 cs

roleExpr :: Families -> Str -> PType -> Aff
roleExpr fs role a =
  let index k t | strEq k "Nat" = indexExpr False t
      index k (PTVar _ v) = if payloadKind k then ShapeVar v else variable v
      index k t =
        let loc = ptypeLoc t
            tag q args =
              let c = showQName q
                  ks = fieldKinds fs k c
                  bad _ = dieLoc loc (if null args then "promoted constructor of wrong index kind or arity"
                                      else "promoted payload constructor of wrong index kind or arity")
              in case enumValue fs k c of
                   Just z | payloadKind k && length args == length ks ->
                     Shape c (map (\(w,x) -> index w x) (zip ks args))
                   Just z | not (payloadKind k) && null args -> z
                   _ -> bad ()
        in case splitAppD t [] of
             (PTTag _ q,args) -> tag q args
             (PTCon _ q,[]) -> tag q []
             _ -> dieLoc loc "enumeration index requires a variable or promoted constructor"
  in index (binderKind role) a

-- Check every occurrence, including variables cancelled by normalization.
-- This also covers implicit quantification and dependent domains.
kindUses :: Families -> PType -> [(Str,Str)]
kindUses fs t =
  let go = kindUses fs
      index k (PTVar _ v) = [(v,k)]
      index k (PTArith _ _ a b) = index k a ++ index k b
      index k u@(PTApp _ _ _) | payloadKind k = case splitAppD u [] of
        (PTTag _ q,args) -> concatMap (\(w,x) -> index w x) (zip (fieldKinds fs k (showQName q)) args)
        _ -> []
      index _ _ = []
      arg (role,a) = if isIndexBinder role then index (binderKind role) a else go a
  in case t of
       PTDep _ _ v (PTCon _ q) b ->
         let k = showQName q in (v,if strEq k sizeName then "Nat" else k) : go b
       PTForall _ vs _ b -> map (\v -> (binderName v,binderKind v)) (filter isIndexBinder vs) ++ go b
       PTRequire _ ps b -> concatMap (index "Nat") ps ++ go b
       PTFun _ a b -> go a ++ go b
       PTList _ a -> go a
       PTTuple _ ts -> concatMap go ts
       PTApp _ _ _ -> case splitAppD t [] of
         (PTCon _ q,args) -> case smLookup (showQName q) fs of
           Just roles -> concatMap arg (zip roles args)
           Nothing -> concatMap go args
         _ -> []
       _ -> []

checkKinds :: Families -> SLoc -> [Str] -> PType -> ()
checkKinds fs l vs t =
  let uses = map (\v -> (binderName v,binderKind v)) (filter isIndexBinder vs) ++ kindUses fs t
      valid k = if payloadKind k then
                  smMember (strAppend "$shape:" (kindHead k)) fs && kindArguments fs valid k
                else strEq k "Nat" || smMember (enumKey k) fs
      check _ (v,k) =
        if not (valid k)
        then dieLoc l "expected Nat or a nonempty enumeration or a supported data type applied to an index kind"
        else case lookupStr v uses of
          Just x | strEq x k -> ()
          _ -> dieLoc l "incompatible index kinds"
  in foldl check () uses

witnessType :: Str -> DT
witnessType k = DC k [] []

isWitness :: Families -> DT -> Bool
isWitness fs (DC k _ _) = strEq k sizeName || smMember (enumKey k) fs
isWitness _ _ = False

dtNames :: DT -> [Str]
dtNames (DC _ is ts) = concatMap affVars is ++ concatMap dtNames ts
dtNames (Require ps b) = concatMap affVars ps ++ dtNames b
dtNames (DF a b) = dtNames a ++ dtNames b
dtNames (Pi _ v b) = filter (\x -> not (strEq v x)) (dtNames b)
dtNames (Sigma _ v b) = filter (\x -> not (strEq v x)) (dtNames b)
dtNames (DAll vs b) = filter (\x -> not (elemStr x (map binderName vs))) (dtNames b)
dtNames (DPoly _ b) = dtNames b
dtNames _ = []

dtTypes :: DT -> [Str]
dtTypes (DC _ _ ts) = concatMap dtTypes ts
dtTypes (Require _ b) = dtTypes b
dtTypes (DF a b) = dtTypes a ++ dtTypes b
dtTypes (Pi _ _ b) = dtTypes b
dtTypes (Sigma _ _ b) = dtTypes b
dtTypes (DAll _ b) = dtTypes b
dtTypes (DPoly vs b) = filter (\x -> not (elemStr x vs)) (dtTypes b)
dtTypes (DV v) = [v]

substDT :: Equations -> [(Str,DT)] -> DT -> DT
substDT xs ts t =
  let go = substDT xs ts
      under v b = substDT (filter (\(x,_) -> not (strEq x v)) xs) ts b
  in case t of
       DC c is args -> DC c (map (substAff xs) is) (map go args)
       DV x -> case lookupStr x ts of { Just a -> a; Nothing -> t }
       DF a b -> DF (go a) (go b)
       Require ps b -> Require (map (substAff xs) ps) (go b)
       Pi k v b -> Pi k v (under v b)
       Sigma k v b -> Sigma k v (under v b)
       DAll vs b -> DAll vs (substDT (filter (\(x,_) -> not (elemStr x (map binderName vs))) xs) ts b)
       DPoly vs b -> DPoly vs (substDT xs (filter (\(x,_) -> not (elemStr x vs)) ts) b)

freshName :: Str -> Solution -> (Str,Solution)
freshName prefix (Sol i xs ts) = (strAppend prefix (showInt i), Sol (i+1) xs ts)

instantiate :: Bool -> [(Str,DT)] -> DT -> Solution -> (DT,Solution)
instantiate rigid tys t st =
  let step (env,s) v =
        let (x,s1) = freshName (if rigid then strAppend v "!" else "?") s
        in ((v,variable x):env,s1)
      (indices,st1) = foldl step ([],st) (nubStr (dtNames t))
  in (substDT indices tys t,st1)

-- Open only the explicitly bound indices. A callback can also refer to
-- rigid indices from its enclosing signature. Never generalize those.
openIndices :: Bool -> [Str] -> DT -> Solution -> (DT,Solution)
openIndices rigid vs t st =
  let step (env,s) b =
        let v = binderName b
            (x,s1) = freshName (if rigid then strAppend v "!" else "?") s
        in ((v,variable x):env,s1)
      (indices,s1) = foldl step ([],st) vs
  in (substDT indices [] t,s1)

-- Inference variables and local rigid names have disjoint alphabets.
-- Under an assumption only solve metas allocated within that scope.
data ScopeD = ScopeD Facts Int
type EnvD = [(Str,(DT,Maybe Aff))]

zonkD :: Solution -> DT -> DT
zonkD (Sol _ xs ts) t = substDT xs ts t

localMeta :: Int -> Str -> Bool
localMeta floorId x =
  strStartsWith "?" x && case parseIntStr (strDrop 1 x) of
                            Just i -> i >= floorId
                            Nothing -> False

equalIndex :: SLoc -> ScopeD -> Solution -> (Aff,Aff) -> Solution
equalIndex loc sc@(ScopeD facts base) s@(Sol i sub ts) (a,b) =
  let Facts dead env _ = commonFacts facts
      l = substAff sub a
      r = substAff sub b
      valid (x,v) = localMeta base x && entails facts v
      mismatch _ = dieLoc loc (strConcat ["dependent index mismatch: cannot prove ",affText l," = ",affText r])
      solve x v = Sol i (extendEq x v sub) ts
      direct (Aff n [(x,k)]) t@(Calc _ _ _) | n == 0 && k == 1 && not (elemStr x (affVars t)) = [(x,t)]
      direct _ _ = []
      bind x v = if localMeta base x && not (elemStr x (affVars v)) then solve x v else mismatch ()
  in if dead then s else case (substAff env l,substAff env r) of
       (ShapeVar x,ShapeVar y) | strEq x y -> s
       (ShapeVar x,v) | localMeta base x -> bind x v
       (v,ShapeVar y) -> bind y v
       (ShapeVar _,_) -> mismatch ()
       (Shape c xs,Shape d ys) ->
         if strEq c d && length xs == length ys then foldl (equalIndex loc sc) s (zip xs ys)
         else mismatch ()
       (x,y) ->
         let d = minusAff x y
         in case d of
              Aff c [] | c == 0 -> s
              _ -> case filter valid (pivots d ++ direct x y ++ direct y x) of
                (v,u):_ -> solve v u
                [] | entails facts (minusAff l r) && entails facts (minusAff r l) -> s
                [] -> mismatch ()

dependent :: DT -> Bool
dependent (DC _ ns ts) = not (null ns) || any dependent ts
dependent (DV v) = strStartsWith "?" v
dependent (DF a b) = dependent a || dependent b
dependent _ = True

matchD :: SLoc -> ScopeD -> Solution -> (DT,DT) -> Solution
matchD loc sc@(ScopeD facts base) st (lhs,rhs) =
  let s@(Sol i xs ts) = st
      a = zonkD s lhs
      b = zonkD s rhs
      mismatch _ = dieLoc loc "dependent type mismatch or escaping witness"
      bind v t =
        if not (localMeta base v) || elemStr v (dtTypes t) then mismatch ()
        else Sol i xs ((v,t):map (\(x,u) -> (x,substDT [] [(v,t)] u)) ts)
      under x t y u =
        let (v,s1) = freshName "!bound" s
            arg = variable v
        in matchD loc (ScopeD facts (i+1)) s1 (substDT [(x,arg)] [] t,substDT [(y,arg)] [] u)
  in if not (dependent a || dependent b) then s
     else case (a,b) of
       (DV x,DV y) | strEq x y -> s
       (DV x,_) | strStartsWith "?" x -> bind x b
       (_,DV y) | strStartsWith "?" y -> bind y a
       (DF x y,DF z w) -> matchD loc sc (matchD loc sc s (x,z)) (y,w)
       (DC c ns ts1,DC d ms us) | strEq c d && length ns == length ms && length ts1 == length us ->
         foldl (matchD loc sc) (foldl (equalIndex loc sc) s (zip ns ms)) (zip ts1 us)
       (Require ps t,Require qs u) | length ps == length qs ->
         matchD loc sc (foldl (equalIndex loc sc) s (zip ps qs)) (t,u)
       (DAll vs t,DAll ws u) | length vs == length ws &&
                                all (\(v,w) -> strEq (binderKind v) (binderKind w)) (zip vs ws) ->
         let rename = zip (map binderName ws) (map (variable . binderName) vs)
             (left,next@(Sol j _ _)) = openIndices True vs t s
             (right,_) = openIndices True vs (substDT rename [] u) s
         in matchD loc (ScopeD facts j) next (left,right)
       (Pi k x t,Pi h y u) | strEq k h -> under x t y u
       (Sigma k x t,Sigma h y u) | strEq k h -> under x t y u
       _ -> mismatch ()

-- Elaboration of renamed declarations. Only a fully applied family may
-- consume Nat arguments. Code below this boundary has the ordinary arity.
-- Predicate operands are signed mathematical expressions. Family arguments
-- must denote naturals in every instantiation, without truncated subtraction.
indexExpr :: Bool -> PType -> Aff
indexExpr _ (PTNat _ n) = Aff (integerFromStr n) []
indexExpr _ (PTVar _ v) = variable v
indexExpr _ (PTArith _ op a b) | elemStr op ["/","%"] || strStartsWith "$rec:" op =
  computeAff op (indexExpr False a) (indexExpr False b)
indexExpr signed (PTArith l op a b) =
  let x = indexExpr signed a
      y = indexExpr signed b
  in if strEq op "+" then plusAff x y
     else if strEq op "-" && signed then minusAff x y
     else if not (strEq op "*") then dieLoc l "subtraction is only allowed in index constraints"
     else timesAff x y
indexExpr _ t = dieLoc (ptypeLoc t) "expected a Nat index"

-- Establish definedness on the original syntax, before simplification
-- can erase a divisor. A predicate using division cannot discharge its
-- own domain condition or that of another division in the same context.
checkDivisors :: [Aff] -> PType -> ()
checkDivisors rows t =
  let go = checkDivisors rows
      without vs = filter (\a -> not (any (\v -> elemStr v vs) (affVars a))) rows
      plain (PTArith _ op x y) = not (elemStr op ["/","%"]) && plain x && plain y
      plain _ = True
      each f = foldl (\_ u -> f u) ()
  in case t of
       PTRequire _ ps b ->
         let next = checkDivisors (concatMap predicateD (filter plain ps) ++ rows)
             _ = each next ps
         in next b
       PTForall _ vs _ b -> checkDivisors (without (map binderName vs)) b
       PTDep _ _ v _ b -> checkDivisors (without [v]) b
       PTArith loc op a b ->
         let _ = go a
             _ = go b
         in if not (elemStr op ["/","%"]) then ()
            else case indexExpr False b of
              Aff d [] | d <= 0 -> dieLoc loc "index divisor must be a positive literal or provably positive expression"
              d -> if entails (Facts False [] rows) (minusAff d (constant 1)) then ()
                   else dieLoc loc "cannot prove index divisor positive"
       PTApp _ a b -> let _ = go a in go b
       PTFun _ a b -> let _ = go a in go b
       PTList _ a -> go a
       PTTuple _ xs -> each go xs
       _ -> ()

usesIndices :: Families -> PType -> Bool
usesIndices fs t =
  case t of
    PTVar _ _ -> False
    PTCon _ q -> smMember (showQName q) fs || strEq (showQName q) pairName
    PTApp _ a b -> usesIndices fs a || usesIndices fs b
    PTFun _ a b -> usesIndices fs a || usesIndices fs b
    PTList _ a -> usesIndices fs a
    PTTuple _ ts -> any (usesIndices fs) ts
    PTForall _ vs _ b -> any isIndexBinder vs || usesIndices fs b
    PTWild _ -> False
    _ -> True

splitAppD :: PType -> [PType] -> (PType,[PType])
splitAppD (PTApp _ a b) rest = splitAppD a (b:rest)
splitAppD t rest = (t,rest)

lowerType :: Families -> [Str] -> PType -> (PType,DT)
lowerType fs bound t =
  let go = lowerType fs bound
      l = ptypeLoc t
      apply h xs = foldl (PTApp l) h xs
      family h name roles args =
        let pairs = zip roles args
            is = map (\(role,a) -> roleExpr fs role a) (filter (\(v,_) -> isIndexBinder v) pairs)
            ats = map (\(_,a) -> go a) (filter (\(v,_) -> not (isIndexBinder v)) pairs)
        in if length roles /= length args
           then dieLoc l (strAppend "indexed type must be fully applied: " name)
           else (apply h (map fst ats),DC name is (map snd ats))
  in case t of
       PTVar _ v -> (t,DV v)
       PTFun _ a b ->
         let (x,s) = go a
             (y,u) = go b
         in (PTFun l x y,DF s u)
       PTList _ a ->
         let (x,s) = go a in (PTList l x,DC "[]" [] [s])
       PTTuple _ as ->
         let ts = map go as
         in (PTTuple l (map fst ts),DC (tupleConName (length as)) [] (map snd ts))
       PTForall _ vs ctx b ->
         let names = map binderName vs
             (ty,u) = lowerType fs (names ++ bound) b
             used v = not (elemStr v bound) && elemStr v (dtNames u)
         in if null vs || not (all isIndexBinder vs && null ctx && all used names) ||
               length names /= length (nubStr names)
            then dieLoc l "nested forall requires fresh, used index binders"
            else case ty of
              PTFun _ _ _ -> (ty,DAll vs u)
              _ -> dieLoc l "nested forall requires a function"
       PTRequire _ ps b ->
         let (ty,u) = go b in (ty,Require (concatMap predicateD ps) u)
       PTDep _ piBinder v dom b ->
         case dom of
           PTCon _ q | strEq (showQName q) sizeName || smMember (enumKey (showQName q)) fs ->
             let (body,u) = lowerType fs (v:bound) b
                 package = PTCon l (splitCanonQName pairName)
             in if elemStr v bound then dieLoc l "shadowed dependent binder"
                else if piBinder then (PTFun l dom body, Pi (showQName q) v u)
                else (PTApp l (PTApp l package dom) body,Sigma (showQName q) v u)
           _ -> dieLoc l "dependent binder requires Data.Sized.Size or a finite enumeration"
       _ -> case splitAppD t [] of
         (h@(PTCon _ q),args) ->
           let name = showQName q
           in if strEq name pairName then dieLoc l "use some instead of the raw package type"
              else case smLookup name fs of
                Just roles -> family h name roles args
                Nothing -> case (name,args) of
                  ("$Effect",[row,res]) ->
                    let (a,d) = go res
                    in (apply h [row,a],DC "FastPrelude.IO" [] [d])
                  _ -> let ts = map go args
                       in (apply h (map fst ts),DC name [] (map snd ts))
         _ -> dieLoc l "unsupported type in dependent signature"

boundD :: DT -> [Str]
boundD (DAll vs t) = map binderName vs ++ boundD t
boundD (Require _ t) = boundD t
boundD (Pi _ x t) = x : boundD t
boundD (Sigma _ x t) = x : boundD t
boundD (DF a b) = boundD a ++ boundD b
boundD (DC _ _ args) = concatMap boundD args
boundD _ = []

signatureD :: Families -> PType -> (PType,DT)
signatureD fs t =
  let (vs,ctx,body) = splitForallPType t
      l = ptypeLoc t
      ns = map binderName (filter isIndexBinder vs)
      ordinary = filter (\x -> not (isIndexBinder x)) vs
      _ = checkKinds fs l vs body
      _ = checkDivisors [] body
      (ty,d) = lowerType fs (map binderName vs) body
      free = nubStr (dtNames d)
      types = nubStr (dtTypes d)
      mixed xs ys = any (\x -> elemStr x ys) xs
      valid xs ys = all (\x -> elemStr x ys) xs
      names = map binderName vs
  in if not (null ctx) then dieLoc l "indexed constructor context is unsupported"
     else if length (nubStr names) /= length names then dieLoc l "duplicate dependent binder"
     else if mixed (free ++ ns ++ boundD d) (ordinary ++ types ++ freeTyVarsTy (ptypeToTy ty)) || mixed free (boundD d)
          then dieLoc l "Nat binder used at incompatible kind or scope"
     else if not (null vs) && not (valid free ns && valid types ordinary && valid ns free)
          then dieLoc l "unbound or unused index in explicit forall"
     else (ty,d)

arrowsD :: DT -> ([DT],DT)
arrowsD (DF a b) = let (args,r) = arrowsD b in (a:args,r)
arrowsD t = ([],t)

fieldsD :: PType -> [(Maybe Str,PType)]
fieldsD (PTFun _ a b) = (Nothing,a):fieldsD b
fieldsD _ = []

lowerCon :: Families -> Str -> [Str] -> ConDecl -> (ConDecl,(Str,DT))
lowerCon fs name vars (IndexedCon loc c ty) =
  let (rep,sig) = signatureD fs ty
      (args,result) = arrowsD sig
      uniform (DV v,x) = strEq v x
      uniform _ = False
      firstOrder (DC _ _ ts) = all firstOrder ts
      firstOrder (DV _) = True
      firstOrder _ = False
  in case result of
       DC n _ ts | strEq n name && length vars == length ts && all uniform (zip ts vars) ->
         if not (all firstOrder args) || any (\v -> not (elemStr v vars)) (dtTypes sig)
         then dieLoc loc "indexed constructor requires uniform first-order fields"
         else (ConDecl loc c (fieldsD rep) False False,(c,sig))
       _ -> dieLoc loc "indexed constructor has wrong result family or parameters"
lowerCon _ _ _ (ConDecl loc _ _ _ _) = dieLoc loc "expected indexed constructor"

-- Discover candidates across the whole import graph before selecting the
-- kinds actually used as indices. Merely declaring an ordinary enumeration
-- must leave the ordinary HM program and its pattern checks unchanged.
enumKinds :: [Module] -> StrMap [Str]
enumKinds ms =
  let simple [] = True
      simple ["$enum"] = True
      simple _ = False
      add m (DData _ [] n vs cs _)
        | simple vs && not (null cs) && all (null . conDeclTypes) cs =
          smInsert n (map conDeclName cs) m
      add m (DData _ [] n vs cs _) | not (simple vs || any isIndexBinder vs) =
        let role (Nothing,t) = fieldRole vs t
            role _ = "invalid"
            fields (ConDecl _ c fs False False) = (fieldKey c,map role fs)
            fields _ = ("",["invalid"])
            entries = map fields cs
            roles = concatMap snd entries
            applied t =
              let args = kindArgs t
              in if null args then [] else (kindHead t,args) : concatMap applied args
            uses = concatMap applied roles
            -- Only a bare slot occurring as a head elsewhere can supply
            -- a higher constructor argument. Reject cycles, inconsistent
            -- uses (below) and oversized signatures locally.
            signature seen v = case lookupStr v uses of
              Just args | strStartsWith "$" v ->
                if elemStr v seen || length seen >= 4 || length args > 16 then "invalid" else
                let sub = map (signature (v:seen)) args
                in if elemStr "invalid" sub || sum (map strLen sub) > 512 then "invalid" else kindApp "fn" sub
              _ -> "0"
            slots = [signature [] (strAppend "$" (showInt i)) | (i,_) <- zipIdx vs]
            heads = smInsert (strAppend "$shape:" n) (map conDeclName cs) (smInsert (arityKey n) vs m)
            table = if all (strEq "0") slots then heads else smInsert (slotKey n) slots heads
        in if null roles || elemStr "invalid" roles || elemStr "invalid" slots then m
           else foldl (\z (x,xs) -> smInsert x xs z) table entries
      add m _ = m
      base = smFromList [("Bool",["False","True"]),("$shape:[]",["[]",":"]),(fieldKey ":",["$0","self"]),(arityKey "[]",["a"]),
                         ("$shape:$pair",[","]),(fieldKey ",",["$0","$1"]),(arityKey "$pair",["a","b"])]
      raw = foldl (\m (Module _ _ _ _ ds) -> foldl add m ds) base ms
      -- Walk the finite graph once per candidate, sharing visited heads
      -- between sibling fields. A missing head invalidates the template.
      supported key =
        let heads slots want r =
              let args = kindArgs r
                  h = kindHead r
                  shape = strAppend "$shape:" h
                  sizes = slotArities raw h
                  children = concatMap (uncurry (heads slots)) (zip sizes args)
                  rest = drop (length args) sizes
              in case lookupStr h slots of
                   Just size | null args && strEq size want -> []
                   Just sig | strEq want "0" && length (kindArgs sig) == length args && not (null args) ->
                     concatMap (uncurry (heads slots)) (zip (kindArgs sig) args)
                   Just _ -> ["invalid"]
                   _ | not (strEq want "0") ->
                     if not (null rest) && strEq want (kindApp "fn" rest)
                     then shape : children else ["invalid"]
                   _ | null args -> if strEq r "self" || smMember r raw then [] else ["invalid"]
                   _ | length sizes == length args -> shape : children
                   _ -> ["invalid"]
            fields slots c = case smLookup (fieldKey c) raw of
              Just rs -> concatMap (heads slots "0") rs
              Nothing -> []
            visit seen [] = True
            visit seen (x:xs) | smMember x seen = visit seen xs
            visit seen (x:xs) = case smLookup x raw of
              Just cs ->
                let slots = [(strAppend "$" (showInt i),a) | (i,a) <- zipIdx (slotArities raw (strDrop 7 x))]
                in visit (smInsert x () seen) (concatMap (fields slots) cs ++ xs)
              Nothing -> False
        in visit smEmpty [key]
  in smFromList [(k,vs) | (k,vs) <- smToList raw, not (strStartsWith "$shape:" k) || supported k]

-- The installed sized module owns three abstract representations. Never
-- grant their contracts to an earlier include path with the same name.
collectFamilies :: Str -> StrMap [Str] -> Families -> Module -> Families
collectFamilies prefix enums acc (Module loc name _ _ ds) =
  let start = if strEq name "Data.Sized"
              then if installedSource prefix "Data.Sized.eqSize" loc
                   then acc
                   else dieLoc loc "Data.Sized requires the installed implementation"
              else acc
      activate m k =
        let cs = kindTags enums k
            put z c = case smLookup (fieldKey c) enums of
              Just roles -> smInsert (fieldKey c) roles z
              Nothing -> z
        in if null cs || smMember (enumKey k) m then m
           else let z = smInsert (enumKey k) cs m
                    -- Keep a finite table of validated templates. The
                    -- concrete item kind can grow on each recursive edge.
                    template table h =
                      let key = strAppend "$shape:" h
                          insertRole a r =
                            if payloadKind r then foldl insertRole (template a (kindHead r)) (kindArgs r)
                            else if smMember (arityKey r) enums then template a r
                            else if smMember r enums then activate a r else a
                          insertFields a c = case smLookup (fieldKey c) enums of
                            Just rs -> foldl insertRole (put a c) rs
                            Nothing -> a
                      in if smMember key table then table else case (smLookup key enums,smLookup (arityKey h) enums) of
                        (Just tags,Just vs) ->
                          let base = smInsert (arityKey h) vs (smInsert key tags table)
                              slots = smInsert (slotKey h) (slotArities enums h) base
                          in foldl insertFields slots tags
                        _ -> table
                    argument a r =
                      if payloadKind r then foldl argument (template a (kindHead r)) (kindArgs r)
                      else if smMember (arityKey r) enums then template a r else activate a r
                in if payloadKind k then foldl argument (template z (kindHead k)) (kindArgs k) else z
      binder m v = if strStartsWith "$tag:" v then activate m (binderKind v) else m
      scan m (PTDep _ _ _ (PTCon _ q) b) = scan (activate m (showQName q)) b
      scan m (PTForall _ vs _ b) = scan (foldl binder m vs) b
      scan m (PTRequire _ _ b) = scan m b
      scan m (PTFun _ a b) = scan (scan m a) b
      scan m (PTApp _ a b) = scan (scan m a) b
      scan m (PTList _ a) = scan m a
      scan m (PTTuple _ ts) = foldl scan m ts
      scan m _ = m
      add m (DData _ _ n ["$enum"] _ _) = activate m n
      add m (DData _ _ n vs _ _) | any isIndexBinder vs = foldl binder (smInsert n vs m) vs
      add m (DNewtype _ _ n vs _ _) | any isIndexBinder vs = foldl binder (smInsert n vs m) vs
      add m (DSig _ _ _ t) = scan m t
      add m _ = m
  in foldl add start ds

-- Untrusted raw declarations cannot supply witnesses, including via an
-- unused wrapper, an instance method or a neighbouring module.
checkBoundaryD :: Families -> Decl -> ()
checkBoundaryD fs d =
  let deny l = dieLoc l "unchecked primitive or FFI in dependent program"
      member (DSig l _ _ t) | usesIndices fs t = dieLoc l "indexed class method is unsupported"
      member item = checkBoundaryD fs item
  in case d of
    DForeignImport l _ _ _ _ -> deny l
    DForeignExport l _ _ _ _ -> deny l
    DEqn l _ _ _ -> case isPrimDecl d of { Just _ -> deny l; Nothing -> () }
    DClass _ _ _ _ _ ds -> foldl (\_ x -> member x) () ds
    DInstance l _ _ ts ds ->
      if any (usesIndices fs) ts then dieLoc l "instance selection cannot depend on indices"
      else foldl (\_ x -> member x) () ds
    _ -> ()

lowerModule :: Str -> Families -> ([Module],StrMap DT) -> Module -> ([Module],StrMap DT)
lowerModule prefix fs (ms,contracts) (Module l name ex im ds) =
  let installed = installedSource prefix (qualName name "probe") l
      _ = if not installed && elemStr name ["FastPrelude","Data.Vector","Data.Sized","Data.Matrix","Numeric.Sparse","Data.Media"]
          then dieLoc l "dependent program requires installed storage and arithmetic modules"
          else if installed then () else foldl (\_ d -> checkBoundaryD fs d) () ds
      plain loc t =
        if usesIndices fs t then dieLoc loc "indexed types require a checked top-level signature" else ()
      put m (k,t) = smInsert k t m
      step (acc,m) d =
        case d of
          DNewtype loc ctx n vs c deriv | any isIndexBinder vs ->
            let _ = checkKinds fs loc vs (PTTuple loc [])
                vars = filter (\v -> not (isIndexBinder v)) vs
                indices = map (\v -> roleExpr fs v (PTVar loc (binderName v))) (filter isIndexBinder vs)
                result = DC n indices (map DV vars)
            in case c of
                 ConDecl _ con [(Nothing,t)] False False
                   | null ctx && null deriv && not (usesIndices fs t) &&
                     length (nubStr (map binderName vs)) == length vs ->
                     let (_,field) = lowerType fs [] t
                     in (DNewtype loc [] n vars c []:acc,put m (con,DF field result))
                 _ -> dieLoc loc "indexed newtype requires one ordinary field without deriving"
          DData loc [] n ["$enum"] cs [] -> (DData loc [] n [] cs []:acc,m)
          DData loc ctx n vs cs deriv | any isIndexBinder vs ->
            let _ = checkKinds fs loc vs (PTTuple loc [])
                vars = filter (\v -> not (isIndexBinder v)) vs
                cons = map (lowerCon fs n vars) cs
            in if not (null ctx && null deriv) || null cs || length (nubStr (map binderName vs)) /= length vs
               then dieLoc loc "invalid indexed data declaration"
               else (DData loc [] n vars (map fst cons) []:acc,foldl put m (map snd cons))
          DSig loc ns ctx t | usesIndices fs t ->
            let (ty,sig) = signatureD fs t
                keys = dtNames sig ++ boundD sig
                conflict (PConstraint _ _ ts) =
                  any (usesIndices fs) ts || any (\v -> elemStr v keys) (concatMap (\u -> freeTyVarsTy (ptypeToTy u)) ts)
            in if any conflict ctx then dieLoc loc "index cannot select a class instance"
               else (DSig loc ns ctx ty:acc,foldl (\z n -> put z (n,sig)) m ns)
          _ ->
            let reject loc t = plain loc t
                _ = case d of
                      DType loc _ _ t -> reject loc t
                      DData loc _ _ _ cs _ -> foldl (\_ t -> reject loc t) () (concatMap conDeclTypes cs)
                      DNewtype loc _ _ _ c _ -> foldl (\_ t -> reject loc t) () (conDeclTypes c)
                      DForeignImport loc _ _ _ t -> reject loc t
                      DForeignExport loc _ _ _ t -> reject loc t
                      _ -> ()
            in (d:acc,m)
      (rev,m1) = foldl step ([],contracts) ds
  in (Module l name ex im (reverse rev):ms,m1)

-- Desugar gives each local value a unique suffix and keeps the first
-- equation's source location on the let. Pair its erased signature with
-- the original contract before HM runs. Never look up a local by name alone.
type LocalResult a = (a,[(Str,DT)])

localKey :: SLoc -> Str -> Str
localKey loc x = strConcat [showLoc loc,":",x]

localMap :: (a -> b) -> LocalResult a -> LocalResult b
localMap f (a,xs) = (f a,xs)

localPair :: (a -> b -> c) -> LocalResult a -> LocalResult b -> LocalResult c
localPair f (a,xs) (b,ys) = (f a b,xs ++ ys)

localList :: (a -> LocalResult b) -> [a] -> LocalResult [b]
localList f xs = foldr (localPair (:) . f) ([],[]) xs

lowerLocals :: Statics -> Families -> Module -> LocalResult Module
lowerLocals statics fs (Module l n exports imports decls) =
  let group ds =
        let lower (DSig sl names ctx t) | usesIndices fs t =
              let reduced = normalizeStatic statics fs t
                  (ty,d) = signatureD fs reduced
                  ordinary = nubStr (freeTyVarsTy (ptypeToTy ty))
                  (vs,_,body) = splitForallPType reduced
                  inferred x = case lookupStr x (kindUses fs body) of
                    Just k | not (strEq k "Nat") -> strConcat ["$tag:",k,":",x]
                    _ -> strAppend "$nat:" x
                  indices = if null vs then map inferred (nubStr (dtNames d)) else filter isIndexBinder vs
                  scheme = DPoly ordinary (if null indices then d else DAll indices d)
                  entry x = case [p | DEqn p y _ _ <- ds, strEq x y] of
                    p:_ -> (localKey p x,scheme)
                    [] -> dieLoc sl "indexed local signature requires a named function"
              in if null ctx then (DSig sl names [] ty,map entry names)
                 else dieLoc sl "indexed local signature does not support class constraints"
            lower d = item d
        in localList lower ds
      item (DEqn p x ps r) = localMap (DEqn p x ps) (rhs r)
      item (DPatBind p pat r) = localMap (DPatBind p pat) (rhs r)
      item d = (d,[])
      rhs (Rhs p gs ds) = localPair (Rhs p) (localList guard gs) (group ds)
      guard (GuardedRhs p ss b) = localPair (GuardedRhs p) (localList stmt ss) (expr b)
      alt (Alt p pat gs ds) = localPair (Alt p pat) (localList guard gs) (group ds)
      stmt (SLet p ds) = localMap (SLet p) (group ds)
      stmt (SBind p pat e) = localMap (SBind p pat) (expr e)
      stmt (SExpr p e) = localMap (SExpr p) (expr e)
      field (p,q,e) = localMap (\a -> (p,q,a)) (expr e)
      expr e =
        let one f a = localMap f (expr a)
            two f a b = localPair f (expr a) (expr b)
            three f a b c = localPair (\(x,y) z -> f x y z) (two (,) a b) (expr c)
        in case e of
          EApp p a b -> two (EApp p) a b
          ETypeApp p a t -> one (\x -> ETypeApp p x t) a
          ELam p ps b -> one (ELam p ps) b
          ELet p ds b -> localPair (ELet p) (group ds) (expr b)
          EIf p a b c -> three (EIf p) a b c
          EMultiIf p gs -> localMap (EMultiIf p) (localList guard gs)
          ECase p a bs -> localPair (ECase p) (expr a) (localList alt bs)
          EDo p ss -> localMap (EDo p) (localList stmt ss)
          ETuple p es -> localMap (ETuple p) (localList expr es)
          EList p es -> localMap (EList p) (localList expr es)
          EListComp p a ss -> localPair (EListComp p) (expr a) (localList stmt ss)
          EEnumFromTo p a b -> two (EEnumFromTo p) a b
          EEnumFromThenTo p a b c -> three (EEnumFromThenTo p) a b c
          EInfixChain p u a ops -> localPair (EInfixChain p u) (expr a) (localList field ops)
          ENeg p a -> one (ENeg p) a
          ESectL p a q -> one (\x -> ESectL p x q) a
          ESectR p q a -> one (ESectR p q) a
          -- Reuse local contract checking for expression annotations. HM
          -- may discard CAnn, so retaining only an erased annotation would
          -- silently lose the index check before the dependent walk.
          ESig p a t | usesIndices fs t ->
            let x = "$indexAnnotation"
                value = DEqn p x [] (Rhs p [GuardedRhs p [] a] [])
            in expr (ELet p [DSig p [x] [] t,value] (EVar p (QName Nothing x)))
          ESig p a t -> one (\x -> ESig p x t) a
          EParen p a -> one (EParen p) a
          ERecCon p q fields b -> localMap (\xs -> ERecCon p q xs b) (localList field fields)
          ERecUpd p a fields -> localPair (ERecUpd p) (expr a) (localList field fields)
          _ -> (e,[])
  in localMap (Module l n exports imports) (localList item decls)

prepareDependent :: Str -> [Module] -> ([Module], Plan)
prepareDependent prefix ms =
  let enums = enumKinds ms
      fs = foldl (collectFamilies prefix enums) smEmpty ms
      statics = staticEnvironment enums ms
      reduced = reduceStatics statics fs ms
      lower m@(Module l n _ _ _) =
        if installedSource prefix (qualName n "probe") l then (m,[]) else lowerLocals statics fs m
      collect a (k,t) = if smMember k a then die "duplicate local index contract" else smInsert k t a
  in if smSize fs == 0 then (reduced,Plan fs smEmpty prefix smEmpty smEmpty)
     else let (prepared,locals) = localList lower reduced
              (rev,sigs) = foldl (lowerModule prefix fs) ([],smEmpty) prepared
              files = smFromList [(file,()) | Module l@(SLoc file _ _) m _ _ _ <- ms,
                                               installedSource prefix (qualName m "module") l]
          in (reverse rev,Plan fs sigs prefix files (foldl collect smEmpty locals))

-- Ordinary polymorphic instantiations are shared across the whole arrow.
-- For example id must take and return *the same* indexed vector, even
-- though HM alone sees only Vec a. Higher-kinded application is preserved.
fromHM :: [(Str,DT)] -> Ty -> DT
fromHM env ty =
  let go = fromHM env
  in case ty of
    TCon c args -> DC c [] (map go args)
    TFun a b -> DF (go a) (go b)
    TApp a b ->
      case go a of
        DC c ns args -> DC c ns (args ++ [go b])
        h -> DC "$apply" [] [h,go b]
    TVar v -> case lookupStr v env of { Just t -> t; Nothing -> DV v }
    TMeta _ -> die "unresolved type in dependent check"

protected :: Families -> Ty -> Bool
protected fs (TCon n args) =
  smMember n fs || strEq n pairName || any (protected fs) args
protected fs (TFun a b) = protected fs a || protected fs b
protected fs (TApp a b) = protected fs a || protected fs b
protected _ _ = False

type BindD = (DT,Maybe Aff)
data CheckD = CheckD Str Tables Plan ScopeD EnvD [(Str,[Str])] Bool

freshArgs :: Families -> [Str] -> [Ty] -> Solution -> ([(Str,DT)],Solution)
freshArgs fs vars args st =
  let one (env,s) (v,t) =
        if protected fs t then
          let (x,s1) = freshName "?" s in ((v,DV x):env,s1)
        else ((v,fromHM [] t):env,s)
  in foldl one ([],st) (zip vars args)

-- The following operations break parametricity, even if a wrapper hides
-- their eventual instantiation behind an ordinary type variable. Reject
-- them at the source of the value, independently of the inferred argument.
rawBoundary :: Str -> Bool
rawBoundary g =
  elemStr g ["FastPrelude.primZeroVal","FastPrelude.primIoZero","FastPrelude.unIO",
             "FastPrelude.primAddrToRef","FastPrelude.primRefToAddr",
             "FastPrelude.primListAlloc","FastPrelude.primListPoke",
             "FastPrelude.primStrAlloc","FastPrelude.primStrPoke","FastPrelude.primStrCopy"] ||
  any (\p -> strStartsWith p g)
      ["Foreign.","FastPrelude.primPoke","FastPrelude.primPeek","FastPrelude.primIo",
       "FastPrelude.primCopyMem","FastPrelude.primMoveMem","FastPrelude.primFillMem"]
checkedGlobal :: CheckD -> SLoc -> Str -> [Ty] -> Solution -> (DT,Solution)
checkedGlobal (CheckD owner tbl (Plan fs contracts prefix _ _) _ _ _ _) loc name args st =
  let grant = smMember name contracts
      structural = elemStr name ["FastPrelude.id","FastPrelude.const","FastPrelude.$","FastPrelude..",
                                "FastPrelude.fst","FastPrelude.snd","FastPrelude.flip",
                                "FastPrelude.return","FastPrelude.>>=","FastPrelude.>>","FastPrelude.pure",
                                "FastPrelude.error","FastPrelude.panic","FastPrelude.undefined"]
      user = case smLookup name (tblFcns tbl) of
               Just (l,_) -> not (installedSource prefix name l)
               Nothing -> False
  in if rawBoundary name || (any (protected fs) args && not (grant || structural || user))
     then dieLoc loc (strAppend "unchecked operation on indexed storage: " name)
     else case lookupSig tbl name of
       Nothing -> dieLoc loc "missing dependent callee scheme"
       Just (Scheme vars _ ty) ->
         let (env,s) = freshArgs fs vars args st
         in case smLookup name contracts of
              Just t -> instantiate False env t s
              Nothing ->
                if protected fs ty then dieLoc loc "indexed function requires a dependent signature"
                else (fromHM env ty,s)

checkedCon :: CheckD -> SLoc -> Str -> [Ty] -> Solution -> (DT,Solution)
checkedCon (CheckD owner tbl (Plan fs contracts prefix _ _) _ _ _ _) loc c args st =
  let sealed = elemStr c ["Data.Sized.Sized","Data.Sized.Position","Data.Sized.Count"]
  in if sealed && not (kernelD owner && installedSource prefix owner loc)
     then dieLoc loc "private sized introduction outside the audited boundary"
     else case lookupConInfo tbl c of
    Nothing -> dieLoc loc "missing dependent constructor"
    Just ci ->
      let vars = ciTyVars ci ++ ciRank2Vars ci
          (env,s) = freshArgs fs vars args st
      in case smLookup c contracts of
           Just t -> instantiate False env t s
           Nothing ->
             if elemStr c [packName,"FastPrelude.IO"] || smMember (ciType ci) fs
             then dieLoc loc "dependent constructor requires a checked introduction"
             else (fromHM env (constructorType (tblTypeEnv tbl) ci (map TVar vars)),s)

-- Literals refer to the installed checked Size conversion only. No user
-- Eq/Num instance, repeated call or expression spelling creates a fact.
literalSize :: Exp -> Maybe Aff
literalSize (Exp (TCon "Data.Sized.Size" []) l
              (CApp (Exp _ _ (CGlobal "FastPrelude.fromInteger" _)) [x])) =
  case eNode x of
    CApp (Exp _ _ (CGlobal "FastPrelude.fromInt" _)) [Exp _ _ (CLit n)] ->
      if n < 0 then dieLoc l "Size literal out of range" else Just (constant n)
    CApp (Exp _ _ (CGlobal "FastPrelude.integerFromStr" _)) [Exp _ _ (CStr _)] ->
      dieLoc l "Size literal out of range"
    _ -> Nothing
literalSize _ = Nothing

witness :: Maybe Aff -> Solution -> (Aff,Solution)
witness (Just a) s = (a,s)
witness Nothing s =
  let (v,s1) = freshName "!size" s in (variable v,s1)

extendLocal :: CheckD -> Str -> BindD -> CheckD
extendLocal (CheckD owner tbl plan sc env ex strict) x v = CheckD owner tbl plan sc ((x,v):env) ex strict

checkWant :: SLoc -> ScopeD -> Maybe DT -> DT -> Solution -> Solution
checkWant _ _ Nothing _ s = s
checkWant l sc (Just w) a s = matchD l sc s (w,a)

finishD :: SLoc -> ScopeD -> Maybe DT -> BindD -> Solution -> (BindD,Solution)
finishD loc sc@(ScopeD facts _) want (a,v) s =
  let (ps,body) = peelRequirements a
      s1@(Sol _ sub _) = checkWant loc sc want body s
      prove _ p =
        let goal = substAff sub p
        in if any (strStartsWith "?") (affVars goal) then dieLoc loc "ambiguous index constraint"
           else if entails facts goal then ()
           else dieLoc loc (strConcat ["cannot prove index constraint: ",affText goal," >= 0"])
      _ = foldl prove () ps
  in ((zonkD s1 body,v),s1)

peelRequirements :: DT -> ([Aff],DT)
peelRequirements (Require ps t) = let (more,u) = peelRequirements t in (ps ++ more,u)
peelRequirements t = ([],t)

underRequirements :: CheckD -> [Aff] -> CheckD
underRequirements (CheckD owner tbl p (ScopeD f base) env ex strict) ps =
  CheckD owner tbl p (ScopeD (assumeRows f ps) base) env ex strict

-- Fail closed on residual inference variables, including those introduced
-- by a constructor whose index appears only in its input.
resolved :: SLoc -> DT -> DT
resolved loc t =
  if any (strStartsWith "?") (dtNames t ++ dtTypes t)
  then dieLoc loc "ambiguous dependent index, add a signature"
  else t

localScope :: CheckD -> Facts -> Solution -> CheckD
localScope (CheckD owner tbl p _ env ex strict) f (Sol i _ _) =
  CheckD owner tbl p (ScopeD f i) env ex strict

-- Entering and leaving a branch never mutates its parent's substitutions.
-- Returning a newly opened existential requires an explicit Pack.
branchResult :: SLoc -> Solution -> (BindD,Solution) -> (DT,Solution)
branchResult l (Sol start xs ts) ((t,_),s@(Sol end _ _)) =
  let escape v =
        let i = strLastIndexOf '!' v
        in i >= 0 && case parseIntStr (strDrop (i+1) v) of
                       Just n -> n >= start
                       Nothing -> strStartsWith "!size" v && case parseIntStr (strDrop 5 v) of
                                                              Just n -> n >= start
                                                              Nothing -> False
      z = resolved l (zonkD s t)
  in if any escape (dtNames z) then dieLoc l "escaping dependent witness, repackage with Pack"
     else (z,Sol end xs ts)

-- A guard can mention a projection directly. Only a stable local or
-- the checked Size arithmetic on stable witnesses admits re-use. In
-- particular, two arbitrary calls with identical syntax need not agree.
knownSize :: CheckD -> Exp -> Maybe Aff
knownSize ctx@(CheckD _ tbl plan _ env _ _) e@(Exp (TCon "Data.Sized.Size" []) _ node) =
  let go = knownSize ctx
      stable (Exp _ _ (CVar x)) = lookupStr x env
      stable (Exp _ _ (CAnn _ x)) = stable x
      stable _ = Nothing
  in case node of
       CVar x -> case lookupStr x env of { Just (_,a) -> a; Nothing -> Nothing }
       CAnn _ u -> go u
       CApp (Exp _ _ (CGlobal op _)) [a,b] | elemStr op ["FastPrelude.+","FastPrelude.*"] ->
         case (go a,go b) of
           (Just x,Just y) -> Just (if strEq op "FastPrelude.+" then plusAff x y else timesAff x y)
           _ -> Nothing
       CApp f [arg] -> case stable arg of
         Just (t,_) -> case projected tbl plan f (DF t (witnessType sizeName)) of
           Just n -> Just n
           Nothing -> literalSize e
         Nothing -> literalSize e
       _ -> literalSize e
knownSize _ _ = Nothing

conditionFacts :: Bool -> CheckD -> Facts -> Exp -> Facts
conditionFacts = conditionPath 256

-- Only split the budget where the test itself would be revisited
-- under both polarities. Retaining the incoming facts is conservative.
conditionPath :: Int -> Bool -> CheckD -> Facts -> Exp -> Facts
conditionPath budget _ _ facts _ | budget <= 0 = facts
conditionPath budget yes (CheckD _ _ _ _ env _ _) facts (Exp _ _ (CVar x)) =
  case lookupStr x env of
    Just (DC "Bool" [] [],Just a) -> assume facts a (constant (if yes then 1 else 0))
    _ -> facts
conditionPath budget yes ctx facts (Exp _ _ (CApp (Exp _ _ (CGlobal "FastPrelude.not" _)) [x])) =
  conditionPath budget (not yes) ctx facts x
conditionPath budget yes ctx facts (Exp _ _ (CApp (Exp _ _ (CGlobal op _)) [a,b]))
  | (yes && strEq op "FastPrelude.&&") || (not yes && strEq op "FastPrelude.||") =
  conditionPath budget yes ctx (conditionPath budget yes ctx facts a) b
conditionPath budget yes ctx facts (Exp _ _ (CApp (Exp _ _ (CGlobal op _)) [a,b]))
  | elemStr op ["FastPrelude.&&","FastPrelude.||"] =
  let branch b = conditionPath (quot budget 2) b ctx
  in eitherFacts facts (branch yes facts a) (branch yes (branch (not yes) facts a) b)
conditionPath budget yes ctx facts (Exp _ _ (CIf test t f)) =
  let branch b = conditionPath (quot budget 2) b ctx
  in eitherFacts facts (branch yes (branch True facts test) t) (branch yes (branch False facts test) f)
conditionPath budget yes ctx facts (Exp _ _ (CCon c _)) | elemStr c ["True","False"] =
  if yes == strEq c "True" then facts else Facts True [] []
conditionPath budget yes ctx facts (Exp _ _ (CApp (Exp _ _ (CGlobal g _)) args)) =
  let order d = assumeRows facts [if yes then d else complement d]
      -- On a failed equality an already-proved weak order is strict.
      different x y =
        if entails facts (minusAff y x) then assumeRows facts [complement (minusAff x y)]
        else if entails facts (minusAff x y) then assumeRows facts [complement (minusAff y x)]
        else eitherFacts facts (assumeRows facts [complement (minusAff x y)])
                               (assumeRows facts [complement (minusAff y x)])
  in case map (knownSize ctx) args of
       [Just x,Just y] ->
         if strEq g "Data.Sized.eqSize" then if yes then assume facts x y else different x y
         else if strEq g "Data.Sized.leSize" then order (minusAff y x)
         else if strEq g "Data.Sized.ltSize" then order (complement (minusAff x y))
         else facts
       [Just x,Just k,Just n] | strEq g "Data.Sized.fitsSlice" ->
         order (minusAff n (plusAff x k))
       _ -> facts
conditionPath budget _ _ facts _ = facts

-- When possible constrain the return type first. This supplies the
-- existential template even to Pack nested inside return or Just.
resultHint :: Int -> DT -> Maybe DT
resultHint n (Require _ b) = resultHint n b
resultHint 0 t = Just t
resultHint n (DF _ b) = resultHint (n-1) b
resultHint _ _ = Nothing

-- Each case alternative gets fresh rigid indices for the constructor.
-- The same calculation decides which default arms remain reachable.
openFields :: CheckD -> SLoc -> DT -> Str -> Solution -> ([BindD],Facts,Solution)
openFields (CheckD owner tbl (Plan _ sigs _ _ _) (ScopeD facts _) _ _ _) loc scrut c s =
  case scrut of
    Sigma k v body | strEq c packName ->
      let (a,s1) = witness Nothing s
      in ([(witnessType k,Just a),(substDT [(v,a)] [] body,Nothing)],facts,s1)
    DC _ ns args ->
      case lookupConInfo tbl c of
        Nothing -> dieLoc loc "unknown constructor during dependent match"
        Just ci ->
          let env = zip (ciTyVars ci) args
              plain t = (t,Nothing)
          in case smLookup c sigs of
               Just sig ->
                 let (t,s1) = instantiate True env sig s
                     (fields,r) = arrowsD t
                 in case r of
                      DC _ ms _ | length ns == length ms ->
                        let f = foldl (\a (x,y) -> assume a x y) facts (zip ns ms)
                        in (map plain fields,f,s1)
                      _ -> dieLoc loc "missing index on matched family"
               Nothing ->
                 if not (null ns) || strEq c packName
                 then dieLoc loc "unverified dependent pattern"
                 else (map (\t -> plain (fromHM env t)) (ciFields ci),facts,s)
    _ -> dieLoc loc "cannot infer indexed pattern scrutinee"

bindLocalD :: CheckD -> Str -> BindD -> Solution -> (CheckD,Solution)
bindLocalD ctx@(CheckD _ _ (Plan fs _ _ _ _) _ _ _ _) x (t,m) s =
  if isWitness fs t then
    let (v,s1) = witness m s in (extendLocal ctx x (t,Just v),s1)
  else (extendLocal ctx x (t,Nothing),s)

-- Recover a witness only for an authenticated projection of the exact
-- immutable family. The input index has already been solved by matchD.
projected :: Tables -> Plan -> Exp -> DT -> Maybe Aff
projected tbl (Plan _ _ prefix _ _) (Exp _ _ (CGlobal g _)) (DF (DC c indices _) (DC k [] [])) =
  let index = case (g,c,indices) of
        ("Data.Sized.sizeOf","Data.Sized.Vec",[n]) -> Just n
        ("Numeric.Sparse.Sized.rows","Numeric.Sparse.Sized.CSR",[m,_,_]) -> Just m
        ("Numeric.Sparse.Sized.columns","Numeric.Sparse.Sized.CSR",[_,n,_]) -> Just n
        ("Numeric.Sparse.Sized.stored","Numeric.Sparse.Sized.CSR",[_,_,z]) -> Just z
        ("Data.Matrix.Sized.rows","Data.Matrix.Sized.Mat",[m,_]) -> Just m
        ("Data.Matrix.Sized.columns","Data.Matrix.Sized.Mat",[_,n]) -> Just n
        ("Data.Media.Sized.pixels","Data.Media.Sized.RGBA",[n]) -> Just n
        ("Data.Media.Sized.samples","Data.Media.Sized.PCM16",[n]) -> Just n
        _ -> Nothing
  in case index of
       Just n | strEq k sizeName && not (any (strStartsWith "?") (affVars n)) ->
         case smLookup g (tblFcns tbl) of
           Just (l,_) | installedSource prefix g l -> Just n
           _ -> Nothing
       _ -> Nothing
projected _ _ _ _ = Nothing

-- Synthesize only the indices of an input, never those of a captured
-- value. A callback of the same family at both ends must preserve its
-- input shape for every instantiation. Its quantifiers stay inside it.
inputScheme :: Families -> SLoc -> Ty -> Solution -> (DT,[Str],Solution)
inputScheme fs loc ty st =
  let add (ns,vs,s) role =
        let (v,s1) = freshName "!input" s
            b = strConcat ["$tag:",binderKind role,":",v]
        in (roleExpr fs role (PTVar loc v):ns,b:vs,s1)
      bad _ = dieLoc loc "nested indexed input requires a local signature"
  in case ty of
       TCon n args | not (strEq n pairName) && protected fs ty ->
         let roles = case smLookup n fs of { Just rs -> rs; Nothing -> [] }
             (ns,vs,next) = foldl add ([],[],st) (filter isIndexBinder roles)
             child (ts,bs,s) a =
               let (t,more,end) = inputScheme fs loc a s
               in (t:ts,bs ++ more,end)
             (types,allVars,end) = foldl child ([],reverse vs,next) args
         in (DC n (reverse ns) (reverse types),allVars,end)
       TFun a@(TCon n as) (TCon m args) | smMember n fs && strEq n m && not (any (protected fs) (as ++ args)) ->
         case inputScheme fs loc a st of
           (dom@(DC _ ns _),bs,next) -> (DAll bs (DF dom (DC m ns (map (fromHM []) args))),[],next)
           _ -> bad ()
       _ | protected fs ty -> bad ()
       _ -> (fromHM [] ty,[],st)

-- Infer an output from a nonrecursive return expression with all the
-- lambda inputs rigid. Only the input indices can be generalized. This
-- candidate still has to pass the ordinary rigid check on every edge.
recursiveScheme :: CheckD -> [(Str,Exp)] -> Str -> SLoc -> Exp -> Solution -> DT
recursiveScheme ctx@(CheckD _ tbl (Plan fs contracts _ _ _) (ScopeD facts _) _ _ _) group owner loc expr st =
  let bad _ = dieLoc loc "indexed local recursion requires a signature"
      -- Inspect only unconditional applications outside their branch.
      -- Guarded calls are checked with their actual path assumptions
      -- during the rigid pass, never speculatively at the parent scope.
      plain (DF a b) = plain a && plain b
      plain (DC _ _ _) = True
      plain (DV _) = True
      plain _ = False
      simple (Exp _ _ (CVar _)) = True
      simple (Exp _ _ (CApp (Exp _ _ (CCon c _)) args)) =
        not (strEq c packName || smMember c contracts) && all simple args
      simple (Exp _ _ (CApp (Exp _ _ (CGlobal g _)) args)) = case smLookup g contracts of
        Just t -> plain t && all simple args
        Nothing -> False
      simple _ = False
      safe e = simple e && not (any (\v -> elemStr v (map fst group)) (freeVarsExp e))
      attach x a r =
        if not (elemStr x (freeVarsExp r)) then Just r
        else if safe a then Just (Exp (eTy r) (eLoc r) (CLet x a r)) else Nothing
      -- Follow a finite path through a mutually recursive group. Each
      -- argument used by the leaf must be independent of the group. The
      -- synthetic bindings only propose a result, never replace the body.
      forward seen f args =
        case lookupStr f group of
          Just callee | not (elemStr f seen) && length seen < 8 ->
            case infer (f:seen) callee of
              Just (ps,r) | length ps == length args ->
                let add _ Nothing = Nothing
                    add (x,a) (Just b) = attach x a b
                in foldr add (Just r) (zip ps args)
              _ -> Nothing
          _ -> Nothing
      leaf seen (Exp _ _ (CIf _ yes no)) = case leaf seen yes of
        Just b -> Just b
        Nothing -> leaf seen no
      -- A branch may suggest a contract only if its local evidence,
      -- aliases and unpacked witnesses stay behind the case boundary.
      leaf seen (Exp ty l (CCase scr x alts md)) =
        let single c = case eTy scr of
              TCon n _ | not (smMember n fs || strEq n pairName) -> case lookupDataInfo tbl n of
                Just di -> case diCons di of { [k] -> strEq k c; _ -> False }
                _ -> False
              _ -> False
            -- Preserve a complete product pattern if the leaf projects
            -- one of its fields. walkD reopens it in the rigid input scope.
            pick [] = case alts of
              [(c,fields,b)] | single c && safe scr -> case leaf seen b of
                Just r -> Just (Exp ty l (CCase scr x [(c,fields,r)] Nothing))
                _ -> Nothing
              _ -> Nothing
            pick ((locals,b):bs) = case leaf seen b of
              Just r | not (any (\v -> elemStr v (x:locals)) (freeVarsExp r)) -> Just r
              _ -> pick bs
            rest = case md of { Just b -> [([],b)]; _ -> [] }
        in pick ([(map fst fields,b) | (_,fields,b) <- alts] ++ rest)
      leaf seen (Exp _ _ (CLet x a b)) =
        case leaf seen b of { Just r -> attach x a r; _ -> Nothing }
      leaf seen (Exp _ _ (CApp (Exp _ _ (CVar f)) args)) = forward seen f args
      leaf seen (Exp _ _ (CApp (Exp _ _ (CLocalInst f _)) args)) = forward seen f args
      leaf _ e = if safe e then Just e else Nothing
      infer seen (Exp _ _ (CAnn _ e)) = infer seen e
      infer seen (Exp _ _ (CAnnPoly _ _ _ e)) = infer seen e
      infer seen (Exp _ _ (CLam _ _ ps body)) =
        case leaf seen body of { Just r -> Just (map fst ps,r); _ -> Nothing }
      infer _ _ = Nothing
      -- Retain HM's ordinary arguments and recover the indices at each
      -- protected node. Never generalize a fresh result metavariable.
      rebuild ty _ | not (protected fs ty) = fromHM [] ty
      rebuild (TCon n args) (DC k ns ts) | strEq n k && length args == length ts && not (strEq n pairName) =
        let roles = case smLookup n fs of { Just rs -> filter isIndexBinder rs; _ -> [] }
        in if length roles == length ns then DC n ns (zipWith rebuild args ts) else bad ()
      rebuild _ _ = bad ()
      -- Examine all independent returns under the same rigid inputs.
      -- Evidence introduced by indexed tests and pattern fields cannot
      -- be generalized. A premise from either reachable return is an
      -- obligation for the caller. The ordinary pass rechecks the body.
      independent vars e = not (any (\v -> elemStr v vars) (freeVarsExp e))
      -- Project the caller's indexed arguments into the callee's
      -- slots. A repeated (function, input assignment) adds no new
      -- obligations on this path. Branches share a bounded walk budget.
      follow seen fuel (CheckD _ _ _ _ env _ _) s f args =
        let actual (_,ty) (Exp _ _ (CVar x)) | protected fs ty = lookupStr x env
            actual (_,ty) _ | not (protected fs ty) = Just (fromHM [] ty,Nothing)
            actual _ _ = Nothing
            visit (Exp _ _ (CLam _ _ ps body)) | length ps == length args =
              let slots = [(x,v) | (p@(x,_),e) <- zip ps args,Just v <- [actual p e]]
                  tag = strJoin ":" (f:concatMap (dtNames . fst . snd) slots)
                  bind c (x,v) = extendLocal c x v
                  inner = foldl bind (localScope ctx facts s) slots
              in if length slots /= length ps || elemStr tag seen then []
                 else branches (tag:seen) (fuel-1) [x | (x,t) <- ps,protected fs t] inner s body
            visit _ = []
        in if length group <= 1 || fuel <= 0 || length seen >= 16 then []
           else case lookupStr f group of { Just e -> visit e; _ -> [] }
      branches seen fuel vars c s (Exp _ _ (CIf test yes no)) | independent vars test =
        let arm = branches seen (quot fuel 2) vars c s
        in arm yes ++ arm no
      branches seen fuel vars c s (Exp _ _ (CCase scr x alts md))
        | independent vars scr && not (protected fs (eTy scr)) =
          let arm locals b = if independent (x:locals) b
                             then branches seen (quot fuel (1+length alts)) vars c s b else []
              other = case md of { Just b -> arm [] b; _ -> [] }
          in concat [arm (map fst fields) b | (_,fields,b) <- alts] ++ other
      branches seen fuel vars c s (Exp _ _ (CLet x a b)) | safe a =
        let (d,s1) = walkD c Nothing a s
        in branches seen fuel (if protected fs (eTy a) || not (independent vars a) then x:vars else vars)
                    (extendLocal c x d) s1 b
      branches seen fuel _ c s (Exp _ _ (CApp (Exp _ _ (CVar f)) args)) = follow seen fuel c s f args
      branches seen fuel _ c s (Exp _ _ (CApp (Exp _ _ (CLocalInst f _)) args)) = follow seen fuel c s f args
      branches _ _ _ c s e | protected fs (eTy e) && safe e =
        let ((t,_),end) = walkD c Nothing e s in [zonkD end t]
      branches _ _ _ c s (Exp _ l (CApp (Exp _ _ (CGlobal g tys)) args)) | all safe args =
        case smLookup g contracts of
          Just (Require _ body) | plain body ->
            let (call,start) = checkedGlobal c l g tys s
                (needs,t) = peelRequirements call
                consume u [] end = [zonkD end (Require needs u)]
                consume (DF a b) (e:es) st1 = consume b es (snd (walkD c (Just a) e st1))
                consume _ _ _ = []
            in consume t args start
          _ -> []
      branches _ _ _ _ _ _ = []
      -- Two Nat results from different arms must coincide for the
      -- shared contract to hold. Retain both directions of equality.
      agree (DC n xs ts) (DC m ys us) | strEq n m && length xs == length ys =
        let equal (x,y) | naturalAff x && naturalAff y =
              case minusAff x y of
                Aff k [] | k == 0 -> []
                d -> [d,scaleAff (-1) d]
            equal _ = []
        in concatMap equal (zip xs ys) ++ concat [agree a b | (a,b) <- zip ts us]
      agree _ _ = []
      candidate result ds vs s =
        let bind c (x,d) = extendLocal c x (d,Nothing)
            inner params = foldl bind (localScope ctx facts s) (zip params (reverse ds))
            inputs = map binderName vs
            accept raw =
              let (qs,out) = peelRequirements raw
              in if all (\v -> elemStr v inputs) (dtNames raw) && not (any (strStartsWith "?") (dtTypes out))
                 then Just (qs,rebuild result out) else Nothing
            -- Close inferred obligations under direct tail calls which
            -- only rebind indexed inputs. Non-index arguments may be
            -- updated freely. Never transport a case witness or a guard
            -- depending on an indexed input across the branch boundary.
            transport ps body qs out =
              let params = zip (map fst ps) (reverse ds)
                  pair env x (Exp _ _ (CVar y)) = case lookupStr y env of
                    Just t | length (dtNames x) == length (dtNames t) -> zip (dtNames x) (dtNames t)
                    _ -> []
                  pair _ _ _ = []
                  edge env f args =
                    let names = concat [pair env d e | ((_,d),e) <- zip params args]
                    in if strEq f owner && length args == length ps && length names == length inputs &&
                          any (\(v,r) -> not (strEq v r)) names
                       then [[(v,variable r) | (v,r) <- names]] else []
                  independentOf env = independent [x | (x,d) <- env,not (null (dtNames d))]
                  -- Desugaring binds source parameters to fresh lambda
                  -- slots through variable aliases. Resolve these first.
                  edges env (Exp _ _ (CLet x (Exp _ _ (CVar y)) b)) = case lookupStr y env of
                    Just t -> edges ((x,t):env) b
                    _ -> edges env b
                  edges env (Exp _ _ (CIf test a b)) | independentOf env test = edges env a ++ edges env b
                  edges env (Exp _ _ (CCase scr _ alts md))
                    | independentOf env scr && not (protected fs (eTy scr)) =
                      concat [edges env e | (_,_,e) <- alts] ++ (case md of { Just e -> edges env e; _ -> [] })
                  edges env (Exp _ _ (CApp (Exp _ _ (CVar f)) args)) = edge env f args
                  edges env (Exp _ _ (CApp (Exp _ _ (CLocalInst f _)) args)) = edge env f args
                  edges _ _ = []
                  steps = take 8 (edges params body)
                  seeds = qs ++ concat [agree out (substDT eqs [] out) | eqs <- steps]
                  close seen [] = seen
                  close seen (p:todo)
                    | length seen >= 64 = seen
                    | any (strEq (affText p) . affText) seen = close seen todo
                    | otherwise = close (p:seen) (todo ++ [substAff eqs p | eqs <- steps])
              in reverse (close [] seeds)
            collect (Exp _ _ (CAnn _ e)) = collect e
            collect (Exp _ _ (CAnnPoly _ _ _ e)) = collect e
            collect (Exp _ _ (CLam _ _ ps body)) | length ps == length ds =
              case [pair | raw <- branches [] 4096 [x | (x,t) <- ps,protected fs t] (inner (map fst ps)) s body,
                           Just pair <- [accept raw]] of
                [] -> Nothing
                (qs,out):rest ->
                  let join (more,t) = more ++ agree out t
                  in Just (transport ps body (qs ++ concatMap join rest) out,out)
            collect _ = Nothing
            original _ = case infer [owner] expr of
              Just (params,r) | length params == length ds && protected fs result ->
                let ((raw,_),end) = walkD (inner params) Nothing r s
                in accept (zonkD end raw)
              _ -> Nothing
        in case collect expr of
          Nothing -> original ()
          proposal -> proposal
      go (TFun a b) ds vs s =
        let (dom,bs,s1) = inputScheme fs loc a s
        in go b (dom:ds) (vs ++ bs) s1
      go result ds vs s =
        let (qs,out) = case candidate result ds vs s of
              Just pair -> pair
              Nothing | not (protected fs result) -> ([],fromHM [] result)
              Nothing -> case result of
                TCon n args | smMember n fs && not (any (protected fs) args) ->
                  case [is | DC c is _ <- ds,strEq c n] of
                    [is] -> ([],DC n is (map (fromHM []) args))
                    _ -> bad ()
                _ -> bad ()
            ty = foldl (\b a -> DF a b) out ds
        in if null ds || null vs then bad () else DAll vs (if null qs then ty else Require qs ty)
  in go (eTy expr) [] [] st

walkD :: CheckD -> Maybe DT -> Exp -> Solution -> (BindD,Solution)
-- Check a universally quantified argument once, with rigid indices.
-- No substitution made inside that scope can escape to the caller.
walkD ctx@(CheckD _ _ _ (ScopeD facts _) _ _ _) (Just u@(DAll vs t)) e s@(Sol _ xs ts) =
  let (expected,start) = openIndices True vs t s
      (_,Sol end _ _) = walkD (localScope ctx facts start) (Just expected) e start
  in ((u,Nothing),Sol end xs ts)
walkD ctx (Just (Require ps t)) e s = walkD (underRequirements ctx ps) (Just t) e s
walkD ctx@(CheckD owner tbl plan@(Plan fs _ _ _ locals) sc@(ScopeD facts _) env ex strict) want expr@(Exp ty loc nd) st =
  let finish = finishD loc sc want
      plain t s = finish (t,Nothing) s
      atom _ = if protected fs ty then dieLoc loc "unchecked indexed value" else plain (fromHM [] ty) st
      useLocal x args =
        let open (DAll vs u) s = let (t,s1) = openIndices False vs u s in ((t,Nothing),s1)
            open u s = ((u,Nothing),s)
        in case lookupStr x env of
          Just (DPoly vs body,_) | length vs == length args ->
            let (sub,s) = freshArgs fs vs args st in open (substDT [] sub body) s
          Just (DPoly _ _,_) -> dieLoc loc "local instantiation arity mismatch"
          Just (a@(DAll _ _),_) -> open a st
          Just b -> (b,st)
          Nothing -> if protected fs ty || any (protected fs) args
                     then dieLoc loc "unchecked indexed local" else ((fromHM [] ty,Nothing),st)
      inferLambda ps body =
        let enter (c,ds,bs,s) (x,ty) =
              let (dom,binders,s1) = inputScheme fs loc ty s
              in (extendLocal c x (dom,Nothing),dom:ds,reverse binders ++ bs,s1)
            (inner,ds,bs,s1) = foldl enter (ctx,[],[],st) ps
            (out,s2) = branchResult loc s1 (walkD (localScope inner facts s1) Nothing body s1)
            scheme = foldl (\b a -> DF a b) out ds
        in (if null bs then scheme else DAll (reverse bs) scheme,s2)
      local x vs r b =
        let i = strLastIndexOf '#' x
            key = localKey loc (if i < 0 then x else strTake i x)
            bind t s = walkD (extendLocal ctx x (if null vs then t else DPoly vs t,Nothing)) want b s
        in case smLookup key locals of
          Just (DPoly names d) ->
            let t = substDT [] (zip names (map DV vs)) d
                (_,s) = walkD ctx (Just t) r st
            in if length names /= length vs then dieLoc loc "local signature type parameter mismatch"
               else bind t s
          _ | inferable r -> case eNode r of
                CLam _ _ ps body -> let (t,s) = inferLambda ps body in bind t s
                _ -> dieLoc loc "expected a local lambda"
          _ | null vs -> addLet x r b
          _ | protected fs (eTy r) -> dieLoc loc "indexed local polymorphism requires a signature"
          _ -> let ((t,_),s) = walkD ctx Nothing r st in bind (resolved loc t) s
      inferable (Exp _ _ (CLam _ _ ps _)) = any (\(_,u) -> protected fs u) ps
      inferable _ = False
      addLet x r b =
        let ((t,v),s1) = walkD ctx Nothing r st
            -- A direct alias of a parameter shares the very same metas.
            -- A later argument (e.g. the vector supplied to ifoldl) can
            -- still determine them. Never generalize an inferred RHS.
            bound = case eNode r of
                      CVar y -> case lookupStr y env of { Just _ -> t; Nothing -> resolved loc t }
                      _ -> resolved loc t
            (ctx1,s2) = bindLocalD ctx x (bound,v) s1
            -- An empty case has no CCase node after pattern compilation.
            -- Its scrutinee is still evaluated once before the failure.
            possible c = let (_,f,_) = openFields ctx1 loc t c s2 in not (unreachable f)
            _ = case (t,eNode b) of
                  (DC n (_:_) _,CTrap _) ->
                    case lookupDataInfo tbl n of
                      Just di | not (any possible (diCons di)) -> ()
                      _ -> dieLoc loc "non-exhaustive dependent pattern"
                  (DC n [] _,CTrap _) | smMember (enumKey n) fs && not (unreachable facts) ->
                    dieLoc loc "non-exhaustive dependent pattern"
                  (Sigma _ _ _,CTrap _) -> dieLoc loc "non-exhaustive dependent pattern"
                  _ -> ()
        in walkD ctx1 want b s2
      -- A later argument can determine a quantified index. Carry every
      -- pending obligation up to the boundary of this application.
      app ps (Require qs b) args s = app (ps ++ qs) b args s
      app ps t [] s = finish (Require ps t,knownSize ctx expr) s
      app ps t (a:as) s =
        case zonkD s t of
          DF dom b ->
            let (_,s1) = walkD ctx (Just dom) a s
            in app ps b as s1
          Pi k v b ->
            let ((_,w),s1) = walkD ctx (Just (witnessType k)) a s
                (x,s2) = witness w s1
            in app ps (substDT [(v,x)] [] b) as s2
          _ -> dieLoc loc "cannot infer dependent application, add a signature"
      lam c (Require ps t) args body s = lam (underRequirements c ps) t args body s
      lam c t [] body s =
        let (_,s1) = walkD c (Just t) body s
        in s1
      lam c t ((x,_):ps) body s =
        case zonkD s t of
          DF a b ->
            let (c1,s1) = bindLocalD c x (a,Nothing) s
            in lam c1 b ps body s1
          Pi k v b ->
            let (a,s1) = witness Nothing s
                c1 = extendLocal c x (witnessType k,Just a)
            in lam c1 (substDT [(v,a)] [] b) ps body s1
          _ -> dieLoc loc "dependent lambda requires an expected function type"
      branch c w body s =
        let ((t,_),s1) = walkD c w body s
            result = case w of { Just a -> a; Nothing -> t }
        in branchResult loc s ((result,Nothing),s1)
      fallback _ =
        case want of
          Just t -> plain t st
          Nothing -> atom ()
  in case nd of
    CGlobal name args ->
      let (t,s) = checkedGlobal ctx loc name args st in plain t s
    CCon c args ->
      let (t,s) = checkedCon ctx loc c args st
          tag = case t of { DC k [] [] -> enumValue fs k c; _ -> Nothing }
      in finish (t,tag) s
    CVar x -> case (want,lookupStr x env) of
      -- Pattern compilation makes aliases for lambda parameters.
      -- Preserve their quantifier until an actual application or check.
      (Nothing,Just b@(DAll _ _,_)) -> finish b st
      _ -> let (b,s) = useLocal x [] in finish b s
    CLocalInst x args -> let (b,s) = useLocal x args in finish b s
    CAnn _ body -> walkD ctx want body st
    CAnnPoly _ _ _ body -> walkD ctx want body st
    CLet x r b -> local x [] r b
    CLetPoly _ x vs r b -> local x vs r b
    CLetRec _ bs b -> walkRecD ctx want (map (\(x,r) -> (x,[],r)) bs) b st
    CLetRecPoly _ bs b -> walkRecD ctx want bs b st
    CLam _ _ ps body ->
      let t = case want of
                Just u -> zonkD st u
                Nothing -> if protected fs ty then dieLoc loc "dependent lambda requires a signature"
                           else fromHM [] ty
      in plain t (lam ctx t ps body st)
    CApp (Exp _ _ (CCon "Data.Sized.Pack" _)) [a,b] ->
      case want of
        Just target ->
          case zonkD st target of
            Sigma k v body ->
              let ((_,w),s1) = walkD ctx (Just (witnessType k)) a st
                  (x,s2) = witness w s1
                  (_,s3) = walkD ctx (Just (substDT [(v,x)] [] body)) b s2
              in plain target s3
            _ -> dieLoc loc "Pack requires an expected some type"
        Nothing -> dieLoc loc "Pack requires an expected some type"
    CApp f args ->
      let (t,s) = case eNode f of
                    CGlobal name tys -> checkedGlobal ctx (eLoc f) name tys st
                    CVar x | case lookupStr x env of { Just _ -> True; _ -> False } ->
                      let ((u,_),s0) = useLocal x [] in (u,s0)
                    CLocalInst x vs | case lookupStr x env of { Just _ -> True; _ -> False } ->
                      let ((u,_),s0) = useLocal x vs in (u,s0)
                    _ -> let ((u,_),s0) = walkD ctx Nothing f st in (u,s0)
          s1 = case resultHint (length args) t of
                 Just u | null (dtNames u) -> checkWant loc sc want u s
                 _ -> s
          out@((body,_),s2) = app [] t args s1
      in case args of
           [_] -> case projected tbl plan f (zonkD s2 t) of
                    Just v -> ((body,Just v),s2)
                    Nothing -> out
           _ -> out
    CIf cond yes no ->
      let (_,s) = walkD ctx Nothing cond st
          pos = conditionFacts True ctx facts cond
          (a,s1) = branch (localScope ctx pos s) want yes s
          -- A final installed otherwise guard closes the match. It grants
          -- no equality and a user-defined otherwise remains ordinary.
          neg = case (eNode cond,eNode no) of
                  (CGlobal "FastPrelude.otherwise" _,CTrap _) -> Facts True [] []
                  (CCon "True" _,CTrap _) -> Facts True [] []
                  _ -> conditionFacts False ctx facts cond
          (_,s2) = branch (localScope ctx neg s1) (Just a) no s1
      in plain a s2
    CCase scr x alts md ->
      let ((t,w),s) = walkD ctx Nothing scr st
          u = resolved loc t
          outer = extendLocal (CheckD owner tbl plan sc env ex (strict || indexed)) x (u,w)
          key = case eNode scr of { CVar y -> y; _ -> x }
          old = case lookupStr key ex of { Just cs -> cs; Nothing -> [] }
          names = map (\(c,_,_) -> c) alts
          allNames = case eTy scr of
                       TCon n _ -> case lookupDataInfo tbl n of { Just di -> diCons di; Nothing -> [] }
                       _ -> []
          missing = filter (\c -> not (elemStr c (names ++ old))) allNames
          tagged = case u of { DC k _ _ -> smMember (enumKey k) fs; _ -> False }
          refine c f =
            case (w,u) of
              (Just a,DC k _ _) -> case enumValue fs k c of { Just z -> assume f a z; _ -> f }
              _ -> f
          possible c = let (_,f,_) = openFields ctx loc u c s in not (unreachable (refine c f))
          indexed = case u of { DC _ ns _ -> tagged || not (null ns); Sigma _ _ _ -> True; _ -> False }
          cover = strict || indexed
          arm (acc,s0) (c,fields,b) =
            let (vals,f,s1) = openFields ctx loc u c s0
                (c1,s2) = foldl (\(k,h) ((y,_),v) -> bindLocalD k y v h)
                                (outer,s1) (zip fields vals)
                choice = case acc of { Just a -> Just a; Nothing -> want }
                ((actual,_),sa) = walkD (localScope c1 (refine c f) s2) choice b s2
                out = case choice of { Just a -> a; Nothing -> actual }
                (v,s3) = branchResult loc s0 ((out,Nothing),sa)
            in if length fields /= length vals then dieLoc loc "dependent pattern arity mismatch"
               else (Just v,s3)
          (result,s4) = foldl arm (Nothing,s) alts
          choice = case result of { Just a -> Just a; Nothing -> want }
          next = CheckD owner tbl plan sc env ((key,names ++ old):ex) cover
          feasible = if indexed then filter possible missing else missing
          defaultPossible = not (null feasible)
          restFacts = case feasible of { [c] -> refine c facts; _ -> facts }
      in if defaultPossible then
           case md of
             Just b -> let (v,s5) = branch (localScope next restFacts s4) choice b s4 in plain v s5
             Nothing -> if cover then dieLoc loc "non-exhaustive dependent pattern" else fallback ()
         else case result of { Just a -> plain a s4; Nothing -> fallback () }
    CTrap _ ->
      if strict && not (unreachable facts) then dieLoc loc "non-exhaustive dependent pattern"
      else fallback ()
    _ -> atom ()

-- Install the complete declared environment before checking any equation.
-- Rigid checking is per definition, fresh instantiation is per recursive
-- use. A recursive occurrence never determines its own contract.
walkRecD :: CheckD -> Maybe DT -> [(Str,[Str],Exp)] -> Exp -> Solution -> (BindD,Solution)
walkRecD ctx@(CheckD _ _ (Plan fs _ _ _ locals) _ _ _ _) want bs body st =
  let origin (Exp _ _ (CAnn _ e)) = origin e
      origin (Exp _ _ (CAnnPoly _ _ _ e)) = origin e
      origin e = eLoc e
      -- If HM generalized the entire operand, there is no concrete
      -- indexed head to inspect at the binding site. Share one dependent
      -- metavariable across all uses of each type argument at a call.
      projects vs args (TFun a b) = projects vs (a:args) b
      projects vs args (TVar v) = elemStr v vs && elemStr v [x | TVar x <- args]
      projects _ _ _ = False
      prepare (x,vs,r) =
        let i = strLastIndexOf '#' x
            key = localKey (origin r) (if i < 0 then x else strTake i x)
        in case smLookup key locals of
             Just (DPoly names d) ->
               if length names /= length vs then dieLoc (eLoc r) "local signature type parameter mismatch"
               else (x,vs,r,Just (substDT [] (zip names (map DV vs)) d))
             _ | protected fs (eTy r) -> (x,vs,r,Just (recursiveScheme ctx [(v,u) | (v,_,u) <- bs] x (origin r) r st))
             _ | projects vs [] (eTy r) -> (x,vs,r,Just (fromHM [] (eTy r)))
             _ -> (x,vs,r,Nothing)
      prepared = map prepare bs
      add c (x,vs,_,Just t) = extendLocal c x (if null vs then t else DPoly vs t,Nothing)
      add c _ = c
      inner = foldl add ctx prepared
      check s (_,_,r,t) = snd (walkD inner t r s)
  in walkD inner want body (foldl check st prepared)

-- Even these functions go through HM and dependent checking. Only these
-- installed definitions may introduce the raw Size, Vec and Fin wrappers.
kernelD :: Str -> Bool
kernelD g =
  elemStr g ["Data.Sized.tabulate","Data.Sized.withSize","Data.Sized.toSize","Data.Sized.checked","Data.Sized.sizeOf",
             "Data.Sized.mkFin","Data.Sized.finFor","Data.Sized.fin",
             "Data.Sized.start","Data.Sized.slice",
             "Data.Sized.generateLike","Data.Sized.mapM"]

checkDependent :: Str -> Plan -> CoreProg -> CoreProg
checkDependent prefix plan@(Plan fs sigs _ files _) input =
  if smSize fs == 0 then input
  else
    let cp = foldl inferOneGlobal input (smKeys sigs)
        tbl = cpTables cp
        -- An alias around indexed arguments could permute or discard them
        -- during HM expansion. Only direct applications are checked here.
        spine l (Require _ b) = spine l b
        spine l (Pi _ _ b) = spine l b
        spine l (DF a b) = let _ = validate l a in spine l b
        spine l t = validate l t
        validate l (DAll _ b) = spine l b
        validate l (Require _ _) = dieLoc l "index constraints require a top-level function"
        validate l (DC n _ args) =
          if smMember n (teSyns (tblTypeEnv tbl)) && not (null args)
          then dieLoc l "expand applied type synonyms in dependent signatures"
          else foldl (\_ a -> validate l a) () args
        validate l (DF a b) = let _ = validate l a in validate l b
        validate l (Pi _ _ b) = validate l b
        validate l (Sigma _ _ b) = validate l b
        validate _ _ = ()
        contract _ (g,t) =
          case smLookup g (tblFcns tbl) of
            Just (l,_) ->
              if strEq (qnameBase (splitCanonQName g)) "main" then validate l t else spine l t
            Nothing -> case lookupConInfo tbl g of
                         Just _ -> validate noLoc t
                         Nothing -> die (strAppend "missing checked body for dependent signature: " g)
        _ = foldl contract () (smToList sigs)
        _ = case plan of
              Plan _ _ _ _ ls -> foldl (\_ (_,t) -> case t of
                        DPoly _ u -> spine noLoc u
                        _ -> die "missing local scheme") () (smToList ls)
        check _ (name,(Scheme _ _ ty,e)) =
          let l = eLoc e
              initial = Sol 0 [] []
              (expected,s) = case smLookup name sigs of
                               Just d -> instantiate True [] d initial
                               Nothing ->
                                 if protected fs ty then dieLoc l "indexed definition requires a dependent signature"
                                 else (fromHM [] ty,initial)
              ctx = CheckD name tbl plan (ScopeD (Facts False [] []) 0) [] [] False
              (_,s1) = walkD ctx (Just expected) e s
          in case s1 of { Sol _ _ _ -> () }
        -- A private instance name contains both the class and its head.
        -- Neither is necessarily the declaring module. Authenticate every
        -- equation against the exact files of installed modules we loaded.
        fromLibrary (DEqn (SLoc file _ _) _ _ _) = smMember file files
        fromLibrary _ = False
        libraryInstance g =
          case smLookup g (tblFcns tbl) of
            Just (_,ds) -> not (null ds) && all fromLibrary ds
            _ -> False
        user (g,(Scheme _ _ ty,e)) =
          smMember g sigs || protected fs ty ||
          not (if strContains "$inst$" g then libraryInstance g
               else installedSource prefix g (eLoc e))
        _ = foldl check () (filter user (smToList (cpGlobals cp)))
    in cp
