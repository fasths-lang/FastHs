module Fhs.MirMemory where
import Fhs.Util
import Fhs.StrMap
import Fhs.Types
import Fhs.Mir
import Fhs.MirFunctions (sameOperand)
import Fhs.MirOpt (totalPrim, writes, reads)
import Fhs.MirDemand (intWork, nested, countOf, Counts)
import Fhs.MirCheck (isMirAllocPrim)
import Fhs.EffectPrim (primEffectMask)
import Fhs.Infer (CoreProg, cpTables, cpEffectSig, isTrustedLibrary)
import Fhs.Desugar (tblFcns)
import Fhs.Spec (Memo(..), SpecKey(..), Head(..))

-- End cursor, peak reservation and maximum extra depth, relative to an
-- aligned region start. A nested region restores its parent's cursor.
data Usage = Usage Int Int Int
-- A returned view remains live in the caller. A reader cannot store the
-- argument or return any alias of it. Unknown includes concurrent captures.
data ParamUse = UnknownUse | Inspected | Forwarded
data Summary = Summary (Maybe Usage) [ParamUse]
type MemoryFacts = StrMap Summary

emptyUsage :: Usage
emptyUsage = Usage 0 0 0

-- Keep all intermediate additions in range and decline larger proofs.
proofLimit :: Int
proofLimit = 1152921504606846976

advance :: Usage -> Usage -> Maybe Usage
advance (Usage a p d) (Usage b q e) =
  if a+q > proofLimit then Nothing else Just (Usage (a+b) (max p (a+q)) (max d e))

alternative :: Maybe Usage -> Maybe Usage -> Maybe Usage
alternative (Just (Usage a p d)) (Just (Usage b q e)) =
  Just (Usage (max a b) (max p q) (max d e))
alternative _ _ = Nothing

-- Use an upper bound for each payload, even for one-byte empty structs
-- nested inside other structs. Boxed children contribute a pointer only.
upperSize :: [Layout] -> MTy -> Int
upperSize ls (MData i) =
  let ly = nth ls i
      add a t = min proofLimit (a + upperSize ls t)
      payload = foldl (\n (_,ts) -> max n (foldl add 0 ts)) 0 (lyCons ly)
  in max 8 (min proofLimit (payload + if layoutHasTag ly then 8 else 0))
upperSize ls t = mtySize ls t

allocation :: Int -> Maybe Usage
allocation n =
  if n < 0 || n >= proofLimit then Nothing
  else let bytes = max 8 (quot (n+7) 8 * 8)
       in Just (Usage bytes bytes 0)

rhsUsage :: [Layout] -> MemoryFacts -> Slots -> MVar -> MRhs -> Maybe Usage
rhsUsage ls facts plans v rhs =
  let zero = Just emptyUsage
  in case rhs of
    RAlloc i _ _ ->
      if smMember (mvName v) plans then zero
      else case mvTy v of
        MBox _ -> allocation (upperSize ls (MData i))
        _ -> Nothing
    RCall name _ -> case smLookup name facts of
      Just (Summary cost _) -> cost
      _ -> Nothing
    RPrim p xs | totalPrim p -> zero
    -- These primitives can fail, but never reserve bytes. The checked
    -- accesses and region-capacity tests themselves remain in the IR.
    RPrim p _ | elemStr p ["fast.listSlice","fast.listPoke","fast.packedAt",
                            "fast.packedAtKnown","fast.listSpan"] -> zero
    RPrim p [OInt n] | strEq p "fast.strAlloc" -> allocation n
    RPrim p [OInt n] | strEq p "fast.listAlloc" && smMember (mvName v) plans -> zero
    RPrim p [OInt n] | strEq p "fast.listAlloc" -> case mvTy v of
      MList i -> case listElement (nth ls i) of
        Just t ->
          let stride = upperSize ls t
          in if n <= 0 then zero else if n > quot (proofLimit-24) stride then Nothing
             else allocation (24+n*stride)
        _ -> Nothing
      _ -> Nothing
    RPrim p [val,_] | strEq p "fast.newRef" ->
      if smMember (mvName v) plans then zero else allocation (upperSize ls (operandMTy val))
    RPrim p _ | elemStr p ["fast.readRef","fast.writeRef"] -> zero
    RPrim _ _ -> Nothing
    RParallel _ _ _ _ _ -> Nothing
    RField x _ _ -> case operandMTy x of { MList _ -> Nothing; _ -> zero }
    _ -> zero

usage :: [Layout] -> MemoryFacts -> [MStmt] -> Maybe Usage
usage ls facts = usageWithPlans ls facts smEmpty

-- Only emission knows the final slots. The fit and escape proofs above
-- placement must still charge every original allocation. Calls use the
-- callee's conservative summary, never a slot from the caller.
usageWithPlans :: [Layout] -> MemoryFacts -> Slots -> [MStmt] -> Maybe Usage
usageWithPlans ls facts plans body =
  let block = usageWithPlans ls facts plans
      one stmt = case stmt of
        SSet v rhs -> rhsUsage ls facts plans v rhs
        SIf _ t e -> alternative (block t) (block e)
        SSwitch _ alts d -> foldl (\a (_,b) -> alternative a (block b)) (block d) alts
        SRegion (OInt cap) _ bs | cap >= 0 && cap <= proofLimit ->
          case block bs of
            Just (Usage _ peak depth) | peak <= cap -> Just (Usage 0 cap (depth+1))
            _ -> Nothing
        SReturn _ -> Just emptyUsage
        STrap _ -> Just emptyUsage
        _ -> Nothing
      walk acc [] = Just acc
      walk acc (s:ss) = case one s of
        Nothing -> Nothing
        Just cost -> case advance acc cost of
          Nothing -> Nothing
          Just next -> walk next ss
  in walk emptyUsage body

-- A box's identity may be inspected or passed to a proven reader. A
-- returned box, even an alias through a local, is conservatively captured.
readsOnly :: MemoryFacts -> MVar -> [MStmt] -> Bool
readsOnly facts var =
  let uses = sameOperand (OVar var)
      clean x = not (uses x)
      arg flags (i,x) = clean x || (i < length flags && case nth flags i of
          Inspected -> True
          _ -> False)
      safe (RTag _) = True
      safe (RField _ _ _) = True
      safe (RCall name xs) =
        let flags = case smLookup name facts of { Just (Summary _ ys) -> ys; _ -> [] }
        in all (arg flags) (zipIdx xs)
      safe rhs = all clean (rhsOperands rhs)
      block = all ok
      ok stmt = case stmt of
        SSet _ rhs -> safe rhs
        SIf c t e -> clean c && block t && block e
        SSwitch c alts d -> clean c && all (\(_,b) -> block b) alts && block d
        SLoop b -> block b
        SRegion cap _ b -> clean cap && block b
        SReturn x -> clean x
        SPanic x -> clean x
        SExit x -> clean x
        _ -> True
  in block

-- Follow a list through explicit copies, slices and proven callees. Local
-- arrays start with an uninitialized prefix of length n. Before sharing
-- them require an exact sequence of writes to slots 0..n-1 of the base.
-- Function arguments arrive fully initialized and cannot be written.
listLifetime :: MemoryFacts -> MVar -> Int -> [MStmt] -> Maybe ([MVar], ParamUse)
listLifetime facts root n body =
  let alias vs x = any (\v -> sameOperand (OVar v) x) vs
      done vs k how = if k == n then Just (vs,how) else Nothing
      walk vs k [] = done vs k Inspected
      walk vs k [SReturn x] = done vs k (if alias vs x then Forwarded else Inspected)
      walk vs k (SSet dst rhs:ss) =
        let use = alias vs
            next = walk vs k ss
            bind pos = if mtyEq (mvTy root) (mvTy dst) then walk (dst:vs) pos ss else Nothing
            transfer xs flags =
              let used = [f | (x,f) <- zip xs flags, use x]
                  unknown UnknownUse = True
                  unknown _ = False
                  returns Forwarded = True
                  returns _ = False
              in if length xs /= length flags || any unknown used then Nothing
                 else if any returns used then bind k else next
        in if use (OVar dst) then Nothing
           else if not (any use (rhsOperands rhs)) then next
           else if k < n then case rhs of
             RPrim "fast.listPoke" [a,OInt j,_] | j == k && use a -> bind (k+1)
             _ -> Nothing
           else case rhs of
             RAtom a | use a -> bind k
             RPrim "fast.listSlice" [a,_,_] | use a -> bind k
             RPrim p (a:_) | use a && elemStr p ["fast.packedAt","fast.packedAtKnown","fast.listSpan"]
                             && mtyEq (mvTy dst) MInt -> next
             RCall fn xs -> case smLookup fn facts of
               Just (Summary _ flags) -> transfer xs flags
               _ -> Nothing
             _ -> Nothing
      walk _ _ _ = Nothing
  in walk [root] 0 body

-- Finite ascending iteration. Unknown callees lend no permissions. Each
-- known cost needs known dependencies and no optimistic recursive seed.
-- Stop at a fixed point even when definitions are in reverse call order.
memoryFacts :: [Layout] -> [MFun] -> MemoryFacts
memoryFacts ls fs =
  let rank UnknownUse = 0
      rank Inspected = 1
      rank Forwarded = 2
      cost Nothing = False
      cost (Just _) = True
      visit (acc,dirty) f =
        let body = mfBody f
            param v = case mvTy v of
              MBox _ | isRegionFree ls (mfRet f) && readsOnly acc v body -> Inspected
              MList _ -> case listLifetime acc v 0 body of
                Just (_,access) -> access
                _ -> UnknownUse
              _ -> UnknownUse
            budget = usage ls acc body
            flags = map param (mfParams f)
            changed = case smLookup (mfName f) acc of
              Just (Summary old prior) -> cost old /= cost budget ||
                or (zipWith (\x y -> rank x /= rank y) prior flags)
              _ -> True
        in (smInsert (mfName f) (Summary budget flags) acc,dirty || changed)
      pass m = let (next,dirty) = foldl visit (m,False) fs
               in if dirty then pass next else next
  in pass smEmpty

-- A slot always has one layout. For a proven in-place update, retain the
-- existing tag and any identical immutable fields.
data Placement = Placement Str Int Bool [Int]
               | PackedPlacement Str Int
               | RefPlacement Str
               | RecordPlacement MVar [Int]
type Slots = StrMap Placement
data Cell = Cell Str Int Int [Operand] [MVar]

data Memory = Memory [Str] Int MemoryFacts Slots

initMemory :: [Str] -> Int -> [Layout] -> [MFun] -> Memory
initMemory passes limit ls fs =
  let enabled = any (\p -> elemStr p passes) ["escape","stack","reuse","update","regions"]
  in Memory passes limit (if enabled then memoryFacts ls fs else smEmpty) smEmpty

-- Count definitions and uses throughout the function, including branches
-- and sites outside the lexical region. Never promote a join or loop slot.
occurrences :: MVar -> [MStmt] -> Int
occurrences v =
  let count x = if sameOperand (OVar v) x then 1 else 0
      block ss = sum (map one ss)
      one stmt = case stmt of
        SSet dst rhs -> count (OVar dst) + sum (map count (rhsOperands rhs))
        SIf x t e -> count x + block t + block e
        SSwitch x as d -> count x + sum (map (\(_,b) -> block b) as) + block d
        SRegion x dst b -> count x + count (OVar dst) + block b
        SLoop b -> block b
        SReturn x -> count x
        SPanic x -> count x
        SExit x -> count x
        _ -> 0
  in block

-- Straight-line blocks make last use unambiguous. The original region
-- must fit *before* moving any storage, including nested reservations.
planBlock :: [Layout] -> Memory -> [MStmt] -> [MStmt] -> (Int, Slots) -> (Int, Slots)
planBlock ls (Memory passes _ facts _) whole body initial =
  let update = elemStr "update" passes
      reuse = update || elemStr "reuse" passes
      readers = if elemStr "escape" passes then facts else smEmpty
      once v = length [() | SSet dst _ <- body, mvarEq v dst] == 1 &&
               occurrences v body == occurrences v whole && readsOnly readers v body
      unchanged (OInt a) (OInt b) = a == b
      unchanged (OBool a) (OBool b) = a == b
      unchanged OUnit OUnit = True
      unchanged _ _ = False
      choose _ _ _ [] = Nothing
      choose i len tailBody (c@(Cell _ j oldLen _ old):cs) =
        if i == j && (len == 0 || len == oldLen) && all (\v -> occurrences v tailBody == 0) old
        then Just c else choose i len tailBody cs
      -- Every name in the family must have one local definition and all
      -- its uses in this block, including the region result and closures.
      confined v = length [() | SSet dst _ <- body, mvarEq v dst] == 1 &&
                   occurrences v body == occurrences v whole
      -- A private i64 cell is never returned, copied, passed to a call
      -- or stored in another object. Only direct loads and stores of the
      -- cell's value can observe it. Do not reuse this slot across types.
      privateRef v (SSet _ rhs) =
        let isRef = sameOperand (OVar v)
            clean x = not (isRef x)
        in case rhs of
          RPrim "fast.readRef" [r,w] -> clean w
          RPrim "fast.writeRef" [r,x,w] -> clean x && clean w
          _ -> all clean (rhsOperands rhs)
      privateRef _ _ = False
      step cells state [] = state
      step cells state@(budget,plans) (s:ss) = case s of
        SSet v@(MVar key (MRef MInt) _) (RPrim "fast.newRef" [x,_])
          | elemStr "escape" passes && budget >= 8 && mtyEq (operandMTy x) MInt &&
            confined v && all (privateRef v) ss ->
              step cells (budget-8,smInsert key (RefPlacement key) plans) ss
        SSet v@(MVar key (MList i) _) (RPrim "fast.listAlloc" [OInt n])
          | elemStr "escape" passes && n > 0 && n <= 512 ->
          case (listElement (nth ls i),listLifetime readers v n ss) of
            (Just MInt,Just (family,Inspected)) | all confined family ->
              let place cell bytes =
                    let keep (Cell nm _ _ _ _) = not (strEq nm cell)
                        next = Cell cell i n [] family:filter keep cells
                    in step next (budget-bytes,smInsert key (PackedPlacement cell bytes) plans) ss
              in case (if reuse then choose i n (s:ss) cells else Nothing) of
                   Just (Cell cell _ _ _ _) -> place cell 0
                   _ -> if n*8 <= budget then place key (n*8) else step cells state ss
            _ -> step cells state ss
        SSet v (RAlloc i tag xs) | mtyEq (mvTy v) (MBox i) && once v ->
          let n = upperSize ls (MData i)
              key = mvName v
              keep cell (Cell name _ _ _ _) = not (strEq cell name)
          in case (if reuse then choose i 0 (s:ss) cells else Nothing) of
            Just (Cell cell _ oldTag ys _) ->
              let patch = update && oldTag == tag
                  skip = if patch then [k | (k,(a,b)) <- zipIdx (zip xs ys), unchanged a b] else []
                  next = Cell cell i tag xs [v] : filter (keep cell) cells
              in step next (budget,smInsert key (Placement cell 0 patch skip) plans) ss
            _ -> if n > budget then step cells state ss
                 else step (Cell key i tag xs [v]:cells) (budget-n,smInsert key (Placement key n False []) plans) ss
        _ -> step cells state ss
  in step [] initial body

-- Reuse a private result slot only after the final read of its old value.
-- A straight-line block excludes joins, back-edges and hidden successors.
-- Every intervening operation is either a value load or pure arithmetic.
recordSlots :: [Layout] -> [MStmt] -> Slots -> Slots
recordSlots ls body slots =
  let straight (SSet _ _) = True
      straight (SReturn _) = True
      straight _ = False
      distinct seen [] = True
      distinct seen (SSet v _:ss) =
        not (smMember (mvName v) seen) && distinct (smInsert (mvName v) () seen) ss
      distinct seen (_:ss) = distinct seen ss
      plan acc [] = acc
      plan acc (SSet old@(MVar _ (MData i) SSlot) (RCall _ _):rest)
        | not (layoutHasTag (nth ls i)) =
          let scan fields (SSet v (RField (OVar base) 0 k):ss)
                | mvarEq base old && mtyEq (mvTy v) MInt = scan ((k,v):fields) ss
              scan fields (SSet dst (RCon j 0 args):ss)
                | i == j && length ss > 1 && occurrences old ss == 0 && storageEq (mvSt dst) SSlot &&
                  all (mtyEq MInt . operandMTy) args =
                  let equal (k,x) = case lookup k fields of
                        Just v -> sameOperand (OVar v) x
                        Nothing -> False
                      skip = map fst (filter equal (zipIdx args))
                  in if null skip then acc else smInsert (mvName dst) (RecordPlacement old skip) acc
              scan fields (s:ss) | intWork s = scan fields ss
              scan _ _ = acc
          in plan (scan [] rest) rest
      plan acc (_:ss) = plan acc ss
  in if length body <= 128 && all straight body && distinct smEmpty body then plan slots body else slots

privateStackBudget :: Int
privateStackBudget = 4096

functionMemory :: [Layout] -> MFun -> Memory -> Memory
functionMemory ls f mem@(Memory passes limit facts _) =
  let body = mfBody f
      straight (SSet _ _) = True
      straight _ = False
      visit st (SRegion (OInt cap) _ bs) | length bs <= 128 && all straight bs =
        case usage ls facts bs of
          Just (Usage _ peak _) | peak <= cap -> planBlock ls mem body bs st
          _ -> st
      visit st (SIf _ t e) = foldl visit (foldl visit st t) e
      visit st (SSwitch _ alts d) = foldl (\a (_,b) -> foldl visit a b) (foldl visit st d) alts
      visit st _ = st
      budget = min privateStackBudget (limit - funFrameBytes ls f)
      plans = if elemStr "stack" passes then snd (foldl visit (budget,smEmpty) body) else smEmpty
  in Memory passes limit facts (if elemStr "demand" passes then recordSlots ls body plans else plans)

-- The caller owns one bounded buffer until the enclosing region exits.
-- Each writer identifies a list layout, a representation, whether it can
-- follow earlier writes, its maximum path length, and the selected sites.
-- An observer cannot allocate or inspect the region cursor.
type BufferSites = [(Str,Str)]
data ReturnBuffer = Observer
                  | Writer Int Bool Bool Int BufferSites
                  | Owner Int BufferSites

type Returns = StrMap ReturnBuffer

bufferSites :: ReturnBuffer -> BufferSites
bufferSites (Writer _ _ _ _ sites) = sites
bufferSites (Owner _ sites) = sites
bufferSites _ = []

-- Bound counts independently of source nesting and call graph fanout.
-- At least one byte per element, and never more than the private stack
-- budget. A truncated plan retains checked growth on overflow.
bufferBytes :: [Layout] -> Int -> Bool -> Int -> Int -> Int
bufferBytes ls i packed n budget = case listElement (nth ls i) of
  Just t ->
    let stride = upperSize ls t
        power k = if k >= n then k else power (2*k)
        controls = 16
        header = if packed then 24 else 0
        width = if packed then stride else stride+16
        need = if packed then power 1 else n
        space = min privateStackBudget budget - controls - header
        count = min need (quot space width)
    in if space < width || count < 1 then 0 else controls + header + count*width
  Nothing -> 0

-- Walk backwards, retaining only a suffix with no cursor observations.
-- A charging prefix is legal in the first producer. Subsequent producers
-- must share the same layout, representation and capacity accounting.
-- Sum sequential writes, take the maximum across mutually exclusive arms
-- and do not carry a destination over a loop edge or into a nested region.
bufferSuffix :: Returns -> Int -> Bool -> Counts -> [MStmt] -> (Bool,Int,BufferSites)
bufferSuffix table i packed defs body =
  let reader (SSet _ (RCall g _)) = case smLookup g table of
        Just Observer -> True
        _ -> False
      reader (SSet _ (RPrim p _)) =
        totalPrim p || isWidePrim p ||
        elemStr p ["quot","rem","fast.listSpan","fast.listSlice","fast.packedAt","fast.packedAtKnown"]
      reader (SSet _ (RParallel _ _ _ _ _)) = False
      reader (SSet _ (RAlloc _ _ _)) = False
      reader (SRegion _ _ _) = False
      reader s = all (all reader) (nested s)
      plus a b = min privateStackBudget (a+b)
      branches arms n sites =
        let visit (ok,k,acc) arm =
              let (clear,count,more) = scan arm
              in (ok && clear,max k count,more ++ acc)
            (clean,longest,calls) = foldl visit (True,0,sites) arms
        in (clean,plus n longest,calls)
      step state@(False,_,_) _ = state
      step state@(True,n,sites) s =
        let stop = (False,n,sites)
            keep v g clean k = if countOf defs v == 1
              then (clean,plus n k,(mvName v,g):sites) else stop
        in case s of
          SSet v (RCall g _) -> case smLookup g table of
            Just Observer -> state
            Just (Writer j p clean k _) | i == j && packed == p -> keep v g clean k
            _ -> stop
          SSet v (RPrim "fast.listSnoc" [OInt 0,OVar _,_])
            | packed && i >= 0 && mtyEq (mvTy v) (MList i) -> keep v "" True 1
          SSet v (RAlloc j _ [_,_])
            | not packed && i == j && mtyEq (mvTy v) (MList i) -> keep v "" True 1
          SIf _ _ _ -> branches (nested s) n sites
          SSwitch _ _ _ -> branches (nested s) n sites
          _ -> if reader s then state else stop
      scan ss = foldl step (True,0,[]) (reverse ss)
  in scan body

-- Process callees first. Select only the private signatures reachable
-- from an actual lending site. Their other callers pass a null destination.
returnBuffers :: [Layout] -> Memory -> [Str] -> [MFun] -> Returns
returnBuffers ls mem@(Memory _ limit _ _) roots ordered =
  let analyse table f =
        let name = mfName f
            body = mfBody f
            save plan = smInsert name plan table
            -- A region result is declared by SRegion, but the SSet in
            -- its body is the actual call site. Count it exactly once.
            writesIn m (SRegion _ _ bs) = foldl writes m bs
            writesIn m s = writes m s
            defs = foldl writesIn smEmpty body
            -- Follow the last builder through private scalar consumers
            -- as well as functions that return the list itself.
            candidates (SSet _ (RCall g _)) = case smLookup g table of
              Just (Writer i p _ _ _) -> [(i,p)]
              _ -> []
            candidates (SSet (MVar _ (MList i) _) (RPrim "fast.listSnoc" [OInt 0,OVar _,_])) = [(i,True)]
            candidates (SSet (MVar _ (MList i) _) (RAlloc _ _ [_,_])) = [(i,False)]
            candidates s@(SIf _ _ _) = concatMap choices (nested s)
            candidates s@(SSwitch _ _ _) = concatMap choices (nested s)
            candidates _ = []
            choices bs = concatMap candidates (reverse bs)
            select owner bs =
              let (i,packed) = case choices bs of { pair:_ -> pair; _ -> (-1,False) }
                  (clean,k,calls) = bufferSuffix table i packed defs bs
                  lend () =
                    let n = bufferBytes ls i packed k (limit - funFrameBytes ls f)
                        Memory _ _ _ slots = functionMemory ls f mem
                    in if n == 0 || smSize slots > 0 || not (any (\(_,g) -> not (strEq g "")) calls)
                       then table else save (Owner n calls)
              in if null calls then (if clean && not owner then save Observer else table)
                 else if owner then lend ()
                 else if elemStr name roots then table else save (Writer i packed clean k calls)
        in case [b | SRegion _ _ b <- body] of
             [bs] -> select True bs
             _ -> select False body
      table = foldl analyse smEmpty ordered
      collect acc name =
        if smMember name acc then acc else case smLookup name table of
          Just plan -> foldl (\a (_,g) -> collect a g) (smInsert name plan acc) (bufferSites plan)
          _ -> acc
  in foldl collect smEmpty [name | (name,Owner _ _) <- smToList table]

-- Direct construction needs both a sole definition and a sole read
-- in the final function. No temporaries may share storage with the item.
directElements :: MFun -> Memory -> ReturnBuffer -> StrMap ()
directElements _ _ Observer = smEmpty
directElements f (Memory _ _ _ slots) plan =
  let body = mfBody f
      defs = foldl writes smEmpty body
      uses = foldl Fhs.MirOpt.reads smEmpty body
      element (RPrim "fast.listSnoc" [OInt 0,OVar _,OVar x]) = Just x
      element (RAlloc _ _ [OVar x,_]) = Just x
      element _ = Nothing
      collect m (SSet v (RCon _ _ _):ss@(SSet dst rhs:_)) =
        let eligible x = mvarEq v x && countOf defs v == 1 && countOf uses v == 1 &&
                         any (\(site,_) -> strEq site (mvName dst)) (bufferSites plan)
        in case element rhs of
          Just x | eligible x -> collect (smInsert (mvName v) () m) ss
          _ -> collect m ss
      collect m (s:ss) = collect (foldl collect m (nested s)) ss
      collect m [] = m
  in if null (bufferSites plan) || smSize slots > 0 then smEmpty else collect smEmpty body

-- Compression is private to by-value layouts. Raw list nodes, constant
-- boxed cells, worker protocol and foreign scalar signatures are unchanged.
tagType :: [Str] -> Layout -> Str
tagType passes ly =
  if elemStr "tags" passes && not (lyBoxed ly) && not (layoutIsUnion ly) && length (lyCons ly) <= 256
  then "i8" else "i64"

-- Entry contracts refer to *additional* FastHs region usage, including
-- callees, after verified placement. Native frames have a separate gate.
-- A reservation counts even when none of its payload is subsequently used.
type Budgets = StrMap (SLoc,Int)

-- Compute the least set of functions that might touch the region. Starting
-- with local operations and propagating backwards handles zero-cost loops
-- and mutually recursive readers without inventing a recursion bound.
regionUsers :: [Layout] -> [MFun] -> Memory -> StrMap Str
regionUsers ls fs mem =
  let inspect (bad,parents) f =
        let fn = mfName f
            Memory passes _ facts plans = functionMemory ls f mem
            reason what (seen,parents1) = (smInsert fn what seen,parents1)
            visit state@(seen,edges) stmt = case stmt of
              SSet v (RAlloc _ _ _) ->
                if smMember (mvName v) plans then state else reason "boxed object or list cell" state
              SSet v (RPrim p _) ->
                if smMember (mvName v) plans then state
                else if isMirAllocPrim p || strStartsWith "ffi." p || primEffectMask p == 511
                     then reason p state else state
              SSet _ (RParallel _ _ _ _ _) -> reason "parallel worker storage" state
              SSet _ (RCall g _) ->
                let callers = case smLookup g edges of { Just names -> names; _ -> [] }
                in (seen,smInsert g (fn:callers) edges)
              SIf _ t e -> foldl visit (foldl visit state t) e
              SSwitch _ alts d -> foldl (\acc (_,b) -> foldl visit acc b) (foldl visit state d) alts
              SLoop b -> foldl visit state b
              SRegion _ _ b ->
                case usageWithPlans ls facts plans b of
                  Just (Usage 0 0 0) | elemStr "regions" passes -> foldl visit state b
                  _ -> reason "region reservation" state
              _ -> state
        in foldl visit (bad,parents) (mfBody f)
      (initial,edges) = foldl inspect (smEmpty,smEmpty) fs
      expand seen [] = seen
      expand seen (g:todo) =
        let add state@(found,work) name =
              if smMember name found then state
              else (smInsert name (strAppend "call to " g) found,name:work)
        in case smLookup g edges of
             Nothing -> expand seen todo
             Just callers -> let (next,more) = foldl add (seen,todo) callers in expand next more
  in expand initial (map fst (smToList initial))

-- Every surviving specialization of a source function must fit. Never
-- accept an explicit pragma vacuously after dead-code or function merging.
checkBudgets :: Bool -> Budgets -> Str -> CoreProg -> Memo -> [Str] -> Int -> MProg -> IO ()
checkBudgets legacy budgets prefix cp (Memo buckets _) passes limit (MProg ls fs _ _) =
  if legacy && smSize budgets == 0 then return () else do
    let mem@(Memory _ _ facts _) = initMemory passes limit ls fs
        bad = regionUsers ls fs mem
        source = tblFcns (cpTables cp)
        functions = foldl (\m f -> smInsert (mfName f) f m) smEmpty fs
        pureResult g = case cpEffectSig cp g of
          Just (Scheme _ _ t) -> not (hasAction (snd (tyArrows t)))
          Nothing -> True
        select g = case smLookup g budgets of
          Just x -> Just x
          Nothing -> case smLookup g source of
            Just (l,_) | not legacy && not (isTrustedLibrary prefix g l) && pureResult g -> Just (l,0)
            _ -> Nothing
        check seen (SpecKey _ _ (HGlobal g _) _, fn) =
          case (select g,smLookup fn functions) of
            (Just (loc,cap),Just f) ->
              let ok = smInsert g () seen
                  refuse msg = dieLoc loc (strConcat [g, " exceeds or cannot prove MaxRegion ",showInt cap,
                                " bytes (",msg,"). Declare a bounded MaxRegion or remove the allocation."])
              in case smLookup fn bad of
                Nothing -> ok
                Just why | cap == 0 -> refuse why
                Just why ->
                  let Memory _ _ _ plans = functionMemory ls f mem
                  in case usageWithPlans ls facts plans (mfBody f) of
                    Just (Usage _ peak _) | peak <= cap -> ok
                    Just (Usage _ peak _) -> refuse (strConcat ["requires up to ",showInt peak," bytes"])
                    Nothing -> refuse (strAppend "unknown bound for " why)
            _ -> seen
        check seen _ = seen
        verified = foldl (foldl check) smEmpty (smVals buckets)
        missing (g,(loc,_)) = when (not (smMember g verified)) $
          dieLoc loc (strConcat ["no reachable specialization for resource pragma on ",g])
    mapM_ missing (smToList budgets)
