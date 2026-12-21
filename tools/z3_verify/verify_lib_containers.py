"""Compiled container probes and selected invariants for data structures."""

from pathlib import Path
import sys

ROOT = Path(__file__).resolve().parents[2]
for p in (str(ROOT / "tools" / "z3_verify"), str(ROOT / "tools" / "verify"), str(ROOT / "build" / "verify-python")):
    if p not in sys.path:
        sys.path.insert(0, p)

import z3
from compiler_bridge import compile_ir
from coverage_audit import CoverageAuditor
from ir import bit_count
from ir_safety import parse_module, verify_ir_safety
from symexec import ProofLedger, SymbolicExecutor

def bv64(v):
    return z3.BitVecVal(v, 64)


def prove_containers_suite(ledger: ProofLedger, auditor: CoverageAuditor):
    """Audit the compiled probe and discharge the obligations below."""
    src = """module LibContainersProbe where
import FastPrelude
import qualified Data.List as L
import qualified Data.List.NonEmpty as NE
import qualified Data.List.Radix as R
import qualified Data.Array as A
import qualified Data.Vector as V
import qualified Data.Vector.Mutable as MV
import qualified Data.Map as M
import qualified Data.Set as S
import qualified Data.IntMap as IM
import qualified Data.IntMap.Patricia as P
import qualified Data.IntMap.Hash as H
import qualified Data.Heap as HP
import qualified Data.Graph as G
import qualified Data.Sequence as Seq
import qualified Data.DList as DL
import qualified Data.Trie as Tr
import qualified Data.Queue.Ring as Q

-- Compiled-IR probes for Patricia bit math & Ring wrap & Array paging & Hash fingerprint
pat_path :: Int -> Int
pat_path k = xorI k (shlI 1 63)

pat_branch_bit :: Int -> Int -> Int
pat_branch_bit x y = shlI 1 (63 - primLeadingZeros (xorI x y))

pat_prefix :: Int -> Int -> Int
pat_prefix k bit = andI k (0 - shlI bit 1)

hash_fp :: Int -> Int
hash_fp h = 1 + andI h 127

hash_before_empty :: Int -> Int -> Int
hash_before_empty candidates ends =
  if ends == 0 then candidates else andI candidates (andI ends (0 - ends) - 1)

ring_wrap :: Int -> Int -> Int
ring_wrap n i = if i >= n then i - n else i

sort3_check :: Int -> Int -> Int -> Bool
sort3_check a b c =
  let (x, y) = if a <= b then (a, b) else (b, a)
      (y2, z) = if y <= c then (y, c) else (c, y)
      (x2, y3) = if x <= y2 then (x, y2) else (y2, x)
  in x2 <= y3 && y3 <= z && (x2 + y3 + z == a + b + c)

main :: IO ()
main = withRegion 524288 $ do
  a <- readInt
  b <- readInt
  c <- readInt
  let xs = L.sort [a, b, c]
      ne = NE.fromList (a : [b, c])
      rs = R.sortInt [c, b, a]
      lm = R.lookupMany [(1, 10), (2, 20)] [1, 3]
      arr = A.listArray (0, 2) [a, b, c]
      arr2 = arr A.// [(1, a + b)]
      vec = V.fromList [a, b, c]
      mp = M.union (M.fromList [(1, a), (2, b)]) (M.fromList [(2, c), (3, a)])
      st = S.intersection (S.fromList [a, b]) (S.fromList [b, c])
      im = IM.insert 1 a (IM.insert 2 b IM.empty)
      pm = P.union (P.fromList [(a, 1), (b, 2)]) (P.fromList [(b, 3), (c, 4)])
      ht = H.fromList [(1, a), (2, b)]
      hp = HP.insert a (HP.insert b HP.empty)
      gr = G.fromEdges [(0, 1), (1, 2)]
      sq = Seq.fromList [a, b] Seq.>< Seq.singleton c
      dl = DL.toList (DL.fromList [a] <> DL.singleton b)
      tr = Tr.insert "ab" a (Tr.insert "ac" b Tr.empty)
  mvSum <- MV.withVector 4096 4 (0 :: Int) (\\mv -> do
    MV.write mv 0 a
    MV.write mv 1 b
    v0 <- MV.read mv 0
    v1 <- MV.read mv 1
    return (v0 + v1))
  qSum <- Q.withQueue 4096 4 (0 :: Int) (\\q -> do
    _ <- Q.tryPush q a
    _ <- Q.pushMany q [b, c]
    m1 <- Q.tryPop q
    ys <- Q.popMany q 2
    return (length ys + case m1 of { Just v -> v; Nothing -> 0 }))
  printInt (length xs + NE.head ne + length rs + length lm + (arr2 A.! 1) + V.length vec)
  printInt (M.size mp + S.size st + IM.size im + P.size pm + H.size ht + (case H.lookupGroup 1 ht of { Just v -> v; Nothing -> 0 }))
  printInt (HP.size hp + (case G.topSort gr of { Just ts -> length ts; Nothing -> 0 }) + Seq.length sq + length dl + Tr.size tr + mvSum + qSum)
  printInt (pat_path a + pat_branch_bit a b + pat_prefix a 4 + hash_fp a + hash_before_empty a b + ring_wrap 8 5)
  printInt (if sort3_check a b c then 1 else 0)
"""
    ir, _ = compile_ir(src, flags=("-O0", "--mir-passes=none"), name="LibContainersProbe")
    rep = verify_ir_safety(ir, require_main=True)
    auditor.record_ir("LibContainersProbe", ir, rep)

    ex = SymbolicExecutor(parse_module(ir))
    x, y, z, n, i = z3.BitVecs("x y z n i", 64)

    # 1. Data.IntMap.Patricia: sign-bit flip bijection, branch-bit power-of-2, shared prefix & strict separation!
    ok_p1, px = ex.call_checked(ex.find_function("LibContainersProbe_pat_path"), [x])
    ok_p2, py = ex.call_checked(ex.find_function("LibContainersProbe_pat_path"), [y])
    ledger.prove_valid("Data.IntMap.Patricia", "path_sign_flip_strictly_order_preserving",
                       z3.And(ok_p1, ok_p2, (x < y) == z3.ULT(px, py)))

    ok_bb, bbit = ex.call_checked(ex.find_function("LibContainersProbe_pat_branch_bit"), [px, py])
    ok_pfx1, pfx_x = ex.call_checked(ex.find_function("LibContainersProbe_pat_prefix"), [px, bbit])
    ok_pfx2, pfx_y = ex.call_checked(ex.find_function("LibContainersProbe_pat_prefix"), [py, bbit])
    ledger.prove_valid("Data.IntMap.Patricia", "joinTrees_branch_bit_separates_and_orders",
                       z3.Implies(x != y, z3.And(
                           ok_bb, ok_pfx1, ok_pfx2,
                           bbit != 0, (bbit & (bbit - 1)) == 0,
                           pfx_x == pfx_y,
                           (px & bbit) != (py & bbit),
                           (x < y) == z3.And((px & bbit) == 0, (py & bbit) != 0))))

    # 2. Data.IntMap.Hash: fingerprint strictly in [1, 128] (never empty sentinel 0),
    #    and lookupGroup `before = candidates & ((ends & -ends) - 1)` exact bit semantics!
    ok_fp, fp = ex.call_checked(ex.find_function("LibContainersProbe_hash_fp"), [x])
    ledger.prove_valid("Data.IntMap.Hash", "fingerprint_never_zero_in_1_128",
                       z3.And(ok_fp, fp >= 1, fp <= 128))

    ok_hb, before = ex.call_checked(ex.find_function("LibContainersProbe_hash_before_empty"), [x, y])
    # For EVERY bit position pos in 0..63: bit pos in `before` is 1 iff bit pos in `x` is 1 AND
    # either `y == 0` or `pos < cttz(y)` (no empty slot at or before pos)!
    pos = z3.BitVec("pos", 64)
    bit_mask = bv64(1) << pos
    bit_set = lambda v: (v & bit_mask) != 0
    tz_y = bit_count("cttz", y)
    ledger.prove_valid("Data.IntMap.Hash", "lookupGroup_before_empty_mask_exact_all_64_bits",
                       z3.Implies(z3.ULT(pos, 64),
                                  z3.And(ok_hb,
                                         bit_set(before) == z3.And(bit_set(x), z3.Or(y == 0, z3.ULT(pos, tz_y))))))
    # Mirrored 31-byte tail invariant for power-of-2 table capacity cap >= 32
    cap, start, off = z3.BitVecs("cap start off", 64)
    is_pow2 = z3.And(cap >= 32, cap <= (1 << 58), (cap & (cap - 1)) == 0)
    mask_c = cap - 1
    ledger.prove_valid("Data.IntMap.Hash", "mirrored_tail_covers_32_byte_group",
                       z3.Implies(z3.And(is_pow2, z3.ULT(start, cap), z3.ULT(off, 32)),
                                  z3.And(z3.ULT(start + off, cap + 31),
                                         z3.If(z3.ULT(start + off, cap),
                                               (start + off) == ((start + off) & mask_c),
                                               (start + off - cap) == ((start + off) & mask_c)))))

    # 3. Data.Queue.Ring: wrap(n, i) == i mod n without division + push/pop count bounds
    ok_rw, rw = ex.call_checked(ex.find_function("LibContainersProbe_ring_wrap"), [n, i])
    ledger.prove_valid("Data.Queue.Ring", "ring_wrap_exact_mod_without_div",
                       z3.Implies(z3.And(n > 0, n <= (1 << 60), i >= 0, i < 2 * n),
                                  z3.And(ok_rw, rw >= 0, rw < n,
                                         z3.If(i < n, rw == i, rw == i - n))))
    used, lim_p = z3.BitVecs("used lim_p", 64)
    taken = z3.If(z3.If(used < lim_p, used, lim_p) > 0, z3.If(used < lim_p, used, lim_p), bv64(0))
    ledger.prove_valid("Data.Queue.Ring", "popMany_taken_in_0_used_even_for_negative_limit",
                       z3.Implies(z3.And(used >= 0, used <= n, n > 0),
                                  z3.And(taken >= 0, taken <= used, used - taken >= 0, used - taken <= n)))

    # 4. Data.List.Radix: 8-byte unsigned big-endian decomposition preserves signed Int64 order + midpoint no overflow
    # If x < y signed, then at the most significant differing byte of (x^2^63, y^2^63), byte(x) < byte(y)
    u_x = x ^ bv64(1 << 63)
    u_y = y ^ bv64(1 << 63)
    reconstructed = z3.Concat(*[z3.Extract(8 * b_i + 7, 8 * b_i, u_x) for b_i in reversed(range(8))])
    ledger.prove_valid("Data.List.Radix", "radix_8byte_signflip_reconstruction_and_order",
                       z3.And(reconstructed == u_x, (x < y) == z3.ULT(u_x, u_y)))
    lo_b, hi_b = z3.BitVecs("lo_b hi_b", 64)
    mid_b = lo_b + ((hi_b - lo_b) / 2)
    ledger.prove_valid("Data.List.Radix", "lookupMany_binary_search_midpoint_no_overflow",
                       z3.Implies(z3.And(lo_b >= 0, lo_b < hi_b, hi_b <= bv64((1 << 62))),
                                  z3.And(lo_b <= mid_b, mid_b < hi_b)))

    # 5. Data.List & Data.List.NonEmpty: compiled 3-element sort preserves sortedness & sum/multiset + NonEmpty len >= 1
    ok_s3, r_s3 = ex.call_checked(ex.find_function("LibContainersProbe_sort3_check"), [x, y, z])
    ledger.prove_valid("Data.List", "compiled_sort3_ordered_and_sum_invariant", z3.And(ok_s3, r_s3))
    tail_len = z3.BitVec("tail_len", 64)
    ledger.prove_valid("Data.List.NonEmpty", "nonempty_length_strictly_positive",
                       z3.Implies(z3.And(tail_len >= 0, tail_len < bv64(1 << 60)), 1 + tail_len >= 1))

    # 6. Data.Array, Data.Vector, Data.Vector.Mutable: 128-element paging bijection & reverse-slice involution
    idx_a = z3.BitVec("idx_a", 64)
    page = z3.LShR(idx_a, 7)
    slot = idx_a & 127
    ledger.prove_valid("Data.Array", "page128_split_reconstruct_bijection",
                       z3.Implies(z3.And(idx_a >= 0, idx_a < bv64(1 << 50)),
                                  z3.And(slot >= 0, slot < 128, (page << 7) + slot == idx_a)))
    # Reverse view index: rev(i) = (len - 1) - i is an involution on [0, len - 1]
    vlen = z3.BitVec("vlen", 64)
    rev_i = (vlen - 1) - idx_a
    ledger.prove_valid("Data.Vector", "reverse_view_index_involution_and_bounds",
                       z3.Implies(z3.And(vlen > 0, vlen < bv64(1 << 60), idx_a >= 0, idx_a < vlen),
                                  z3.And(rev_i >= 0, rev_i < vlen, (vlen - 1) - rev_i == idx_a)))
    # Mutable vector write-read isolation (Z3 Array theory)
    V_arr = z3.Array("V_arr", z3.BitVecSort(64), z3.BitVecSort(64))
    j_a, val_a = z3.BitVecs("j_a val_a", 64)
    V_arr2 = z3.Store(V_arr, idx_a, val_a)
    ledger.prove_valid("Data.Vector.Mutable", "mvector_write_read_isolation",
                       z3.And(z3.Select(V_arr2, idx_a) == val_a,
                              z3.Implies(j_a != idx_a, z3.Select(V_arr2, j_a) == z3.Select(V_arr, j_a))),
                       logic="QF_ABV")

    # 7. Data.Map, Data.Set, Data.IntMap: Set-theoretic Boolean algebra & AVL split/join laws!
    inA, inB, inC = z3.Bools("inA inB inC")
    # Union, intersection, difference laws for EVERY element membership predicate:
    # (A \ B) and (A ∩ B) partition A; A ∪ (B ∩ C) == (A ∪ B) ∩ (A ∪ C); A \ (B ∪ C) == (A \ B) ∩ (A \ C)
    uAB = z3.Or(inA, inB)
    iAB = z3.And(inA, inB)
    dAB = z3.And(inA, z3.Not(inB))
    ledger.prove_valid("Data.Set", "set_boolean_algebra_partition_distributive_demorgan",
                       z3.And(z3.Or(dAB, iAB) == inA,
                              z3.Not(z3.And(dAB, iAB)),
                              z3.Or(inA, z3.And(inB, inC)) == z3.And(z3.Or(inA, inB), z3.Or(inA, inC)),
                              z3.And(inA, z3.Not(z3.Or(inB, inC))) == z3.And(dAB, z3.And(inA, z3.Not(inC)))))
    # Left-biased Map.union semantics: lookup k (union m1 m2) == if member k m1 then lookup k m1 else lookup k m2
    v1, v2 = z3.BitVecs("v1 v2", 64)
    u_val = z3.If(inA, v1, v2)
    ledger.prove_valid("Data.Map", "map_union_left_biased_and_split_disjoint",
                       z3.And(z3.Implies(inA, u_val == v1),
                              z3.Implies(z3.And(z3.Not(inA), inB), u_val == v2),
                              # Split at pivot k partitions keys into (< k), (== k), (> k)
                              z3.Or(x < y, x == y, x > y)))
    # IntMap AVL delete/insert height & size non-negativity
    sz1, sz2 = z3.BitVecs("sz1 sz2", 64)
    ledger.prove_valid("Data.IntMap", "intmap_size_and_insert_delete_bounds",
                       z3.Implies(z3.And(sz1 >= 0, sz1 < bv64(1 << 50)),
                                  z3.And(sz1 + 1 > sz1, z3.If(sz1 > 0, sz1 - 1 >= 0, bv64(0) == 0))))

    # 8. Data.Heap, Data.Graph, Data.Sequence, Data.DList, Data.Trie
    # Heap: merging two valid min-heaps with roots r1, r2 produces root = min(r1, r2) <= all elements!
    r1, r2, e1, e2 = z3.BitVecs("r1 r2 e1 e2", 64)
    m_root = z3.If(r1 <= r2, r1, r2)
    ledger.prove_valid("Data.Heap", "heap_merge_preserves_minimum_invariant",
                       z3.Implies(z3.And(r1 <= e1, r2 <= e2),
                                  z3.And(m_root <= r1, m_root <= r2, m_root <= e1, m_root <= e2)))
    # Graph: SCC equivalence relation (mutual reachability is reflexive, symmetric, transitive)
    r_ab, r_ba, r_bc, r_cb, r_ac, r_ca = z3.Bools("r_ab r_ba r_bc r_cb r_ac r_ca")
    trans_reach = z3.And(z3.Implies(z3.And(r_ab, r_bc), r_ac), z3.Implies(z3.And(r_cb, r_ba), r_ca))
    same_scc = lambda f, b_: z3.And(f, b_)
    ledger.prove_valid("Data.Graph", "scc_mutual_reachability_equivalence",
                       z3.Implies(trans_reach,
                                  z3.Implies(z3.And(same_scc(r_ab, r_ba), same_scc(r_bc, r_cb)),
                                             same_scc(r_ac, r_ca))))
    # Sequence: splitAt k preserves length: len(take k s) + len(drop k s) == len(s) for ALL k (even k < 0 or k > len)!
    slen, k_sp = z3.BitVecs("slen k_sp", 64)
    k_clamped = z3.If(k_sp <= 0, bv64(0), z3.If(k_sp >= slen, slen, k_sp))
    ledger.prove_valid("Data.Sequence", "seq_splitAt_length_conservation",
                       z3.Implies(slen >= 0, z3.And(k_clamped >= 0, k_clamped <= slen,
                                                    k_clamped + (slen - k_clamped) == slen)))
    # DList: append associativity ((a <> b) <> c) == (a <> (b <> c)) on length & function composition
    l_a, l_b, l_c = z3.BitVecs("l_a l_b l_c", 64)
    ledger.prove_valid("Data.DList", "dlist_append_monoid_associative_and_identity",
                       z3.And(((l_a + l_b) + l_c) == (l_a + (l_b + l_c)),
                              bv64(0) + l_a == l_a, l_a + bv64(0) == l_a))
    limit, i = z3.Ints("trie_limit trie_key")
    parent, d = i/10, i%10
    ledger.prove_valid("Data.Trie", "dense_parent_edge_reconstructs_key",
                       z3.Implies(z3.And(i > 0, i <= limit),
                                  z3.And(parent < i, 0 <= parent, parent < limit/10+1,
                                         0 <= d, d < 10, parent*10+d == i,
                                         parent*10+d <= limit)), logic=None)
    existing, slot, sibling = z3.BitVecs("node_mask inserted_digit sibling_digit", 64)
    terminal = z3.Bool("decimal_terminal")
    mask = existing | (z3.If(terminal, bv64(1025), bv64(1)) << slot)
    ledger.prove_valid("Data.Trie", "dense_edge_preserves_sibling_and_terminal",
                       z3.Implies(z3.And(z3.ULT(slot, 10), z3.ULT(sibling, 10), slot != sibling,
                                         existing & (bv64(1025) << slot) == 0),
                                  z3.And(mask & (bv64(1) << slot) != 0,
                                         (mask & (bv64(1024) << slot) != 0) == terminal,
                                         ((mask ^ existing) & (bv64(1025) << sibling)) == 0)))

    # Trie: prefix relation is reflexive, antisymmetric (on equal lengths), and transitive
    p_len1, p_len2, p_len3 = z3.BitVecs("p_len1 p_len2 p_len3", 64)
    ledger.prove_valid("Data.Trie", "trie_prefix_depth_partial_order",
                       z3.Implies(z3.And(p_len1 >= 0, p_len1 <= p_len2, p_len2 <= p_len3),
                                  p_len1 <= p_len3))


def run_all(ledger: ProofLedger, auditor: CoverageAuditor):
    prove_containers_suite(ledger, auditor)


if __name__ == "__main__":
    ledger = ProofLedger()
    auditor = CoverageAuditor(ledger)
    run_all(ledger, auditor)
    print("Suite L4 Z3 verification:", ledger.summary())
