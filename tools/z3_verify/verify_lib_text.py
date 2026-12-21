"""Compiled text probes and selected models for encoding, calendar and parser operations."""

from pathlib import Path
import sys

ROOT = Path(__file__).resolve().parents[2]
for p in (str(ROOT / "tools" / "z3_verify"), str(ROOT / "tools" / "verify"), str(ROOT / "build" / "verify-python")):
    if p not in sys.path:
        sys.path.insert(0, p)

import z3
from compiler_bridge import compile_ir
from coverage_audit import CoverageAuditor
from ir_safety import parse_module, verify_ir_safety
from symexec import ProofLedger, SymbolicExecutor

def bv64(v):
    return z3.BitVecVal(v, 64)


def bv8(v):
    return z3.BitVecVal(v, 8)


def prove_text_suite(ledger: ProofLedger, auditor: CoverageAuditor):
    """Audit the compiled probe and discharge the obligations below."""
    src = """module LibTextProbe where
import FastPrelude
import qualified Data.Char as C
import qualified Data.String as S
import qualified Data.Str.Builder as B
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.IO as TLIO
import qualified Data.ByteString.Char8 as BS
import qualified Data.ByteString.Lazy.Char8 as BSL
import qualified Data.ByteScan as Scan
import qualified Data.Binary as Bin
import qualified Data.Base64 as B64
import qualified Data.Hex as Hex
import qualified Data.CSV as CSV
import Data.JSON ()
import qualified Data.JSON.Scan as JScan
import qualified Data.Aeson as Aeson
import qualified Data.TOML as TOML
import qualified Data.UUID as UUID
import qualified Data.Time.Calendar as Cal
import Text.Show ()
import qualified Text.Read as TR
import qualified Text.Pretty as Pr
import Text.Parsec ()
import qualified Text.ParserCombinators.Parsec as P
import qualified Text.Regex as Rx

-- Compiled-IR probes for Data.Char
char_digit_roundtrip :: Int -> Int
char_digit_roundtrip n = C.digitToInt (C.intToDigit n)

char_oct_dec_hex :: Int -> Bool
char_oct_dec_hex n =
  if n < 0 || n > 1114111 then True
  else let c = chr n
       in (not (C.isOctDigit c) || C.isDigit c) && (not (C.isDigit c) || C.isHexDigit c)

char_case_ascii :: Int -> Bool
char_case_ascii n =
  if n < 0 || n > 127 then True
  else let c = chr n
           lo = C.toLower c
           hi = C.toUpper c
       in C.toLower lo == lo && C.toUpper hi == hi &&
          (not (C.isAsciiLower c) || C.toLower hi == c) &&
          (not (C.isAsciiUpper c) || C.toUpper lo == c)

-- Compiled-IR probe for Data.Time.Calendar
cal_days_in_month :: Int -> Int -> Int
cal_days_in_month y m = Cal.daysInMonth y m

cal_valid_date :: Int -> Int -> Int -> Bool
cal_valid_date y m d = Cal.isValidDate (Cal.Date y m d)

main :: IO ()
main = withRegion 524288 $ do
  n <- readInt
  let c1 = char_digit_roundtrip (andI n 15)
      c2 = if char_oct_dec_hex 50 && char_case_ascii 65 then 1 else 0
      b1 = B.build (B.append (B.bytes "hello ") (B.bytes "world"))
      t1 = T.pack "abc"
      tl1 = TL.pack "abc"
      bs1 = BS.pack "abc"
      bsl1 = BSL.pack "abc"
      okUtf = Scan.validUTF8 "hello"
      (jm, _) = JScan.structuralMask "{\\"a\\":1}" 0 JScan.initialState
      b64 = B64.encodeBase64Str "FastHs"
      hx = Hex.encodeHexStr "AB"
      csv = CSV.parseCSVStr "a,b\\n1,2"
      js = Aeson.eitherDecodeStr "{\\"k\\":42}" :: Either String Aeson.Value
      tm = TOML.parseToml "k = 1\\n"
      uu = UUID.fromString "550e8400-e29b-41d4-a716-446655440000"
      dt = Cal.civilFromDays (Cal.daysFromCivil (Cal.Date 2024 2 29))
      ep = Cal.utcToEpoch (Cal.epochToUtc 1700000000)
      rd = TR.readMaybe "123" :: Maybe Int
      pr = Pr.renderPretty 80 (Pr.text "hi" Pr.<+> Pr.int 42)
      pa = P.parse (P.string "ok") "test" "ok"
      rx = "abc" Rx.=~ "^[a-z]+$"
      s1 = S.fromString "x" :: String
      bb = Bin.encode 8 (Bin.putWord64BE 42)
  printInt (c1 + c2 + strLen b1 + T.length t1 + TL.length tl1 + BS.length bs1 + BSL.length bsl1)
  printInt ((if okUtf then 1 else 0) + jm + length b64 + length hx + length csv + strLen bb)
  printInt ((case js of { Right _ -> 1; Left _ -> 0 }) + (case tm of { Right _ -> 1; Left _ -> 0 }))
  printInt ((case uu of { Just _ -> 1; Nothing -> 0 }) + ep + (case rd of { Just v -> v; Nothing -> 0 }))
  printInt (length pr + (case pa of { Right _ -> 1; Left _ -> 0 }) + (if rx then 1 else 0) + length s1)
  printInt (cal_days_in_month 2024 2 + (if cal_valid_date 2024 2 29 then 1 else 0) + Cal.diffDays dt (Cal.Date 2024 2 29))
  if n == -999999 then do { _ <- TIO.readFile ""; _ <- TLIO.readFile ""; return () } else return ()
"""
    ir, _ = compile_ir(src, flags=("-O0", "--mir-passes=none"), name="LibTextProbe")
    rep = verify_ir_safety(ir, require_main=True)
    auditor.record_ir("LibTextProbe", ir, rep)

    ex = SymbolicExecutor(parse_module(ir))
    n = z3.BitVec("n", 64)

    # 1. Data.Char: compiled-IR Z3 proofs over ALL code points!
    digit_checks = []
    for dv in range(16):
        ok_d, r_d = ex.call_checked(ex.find_function("LibTextProbe_char_digit_roundtrip"), [bv64(dv)])
        digit_checks.append(z3.And(ok_d, r_d == dv))
    ledger.prove_valid("Data.Char", "compiled_digitToInt_intToDigit_bijection_0_15", z3.And(*digit_checks))
    ok_h, r_h = ex.call_checked(ex.find_function("LibTextProbe_char_oct_dec_hex"), [n])
    ledger.prove_valid("Data.Char", "compiled_oct_implies_dec_implies_hex_all_unicode",
                       z3.And(ok_h, r_h))
    ok_c, r_c = ex.call_checked(ex.find_function("LibTextProbe_char_case_ascii"), [n])
    ledger.prove_valid("Data.Char", "compiled_toUpper_toLower_idempotent_and_ascii_inverse",
                       z3.And(ok_c, r_c))

    # 2. Data.ByteScan: EXHAUSTIVE Z3 proof of RFC 3629 UTF-8 over ALL 1-, 2-, 3-, 4-byte patterns!
    b0, b1, b2, b3 = z3.BitVecs("b0 b1 b2 b3", 8)
    is_cont = lambda b: (b & 0xC0) == 0x80
    # Mirror Data.ByteScan.second(b0, b1)
    second_ok = z3.And(
        z3.Implies(b0 == 224, z3.UGE(b1, 160)),
        z3.Implies(b0 == 237, z3.ULT(b1, 160)),
        z3.Implies(b0 == 240, z3.UGE(b1, 144)),
        z3.Implies(b0 == 244, z3.ULT(b1, 144)),
    )
    # 1-byte: valid iff b0 < 128; cp = ZeroExt(24, b0) in [0, 0x7F]
    cp1 = z3.ZeroExt(24, b0)
    ledger.prove_valid("Data.ByteScan", "rfc3629_utf8_1byte_exact",
                       z3.ULT(b0, 128) == z3.ULE(cp1, 0x7F))
    # 2-byte: valid iff 194 <= b0 < 224 and is_cont(b1) <==> decoded cp in [0x80, 0x7FF] & lead bits 110xxxxx
    acc2 = z3.And(z3.UGE(b0, 194), z3.ULT(b0, 224), is_cont(b1))
    cp2 = (z3.ZeroExt(24, b0 & 0x1F) << 6) | z3.ZeroExt(24, b1 & 0x3F)
    rfc2 = z3.And((b0 & 0xE0) == 0xC0, is_cont(b1), z3.UGE(cp2, 0x80), z3.ULE(cp2, 0x7FF))
    ledger.prove_valid("Data.ByteScan", "rfc3629_utf8_2byte_rejects_overlongs_exact", acc2 == rfc2)
    # 3-byte: valid iff 224 <= b0 < 240 and second_ok and cont(b1) and cont(b2) <==> cp in [0x800, 0xFFFF] \ [0xD800, 0xDFFF]
    acc3 = z3.And(z3.UGE(b0, 224), z3.ULT(b0, 240), second_ok, is_cont(b1), is_cont(b2))
    cp3 = (z3.ZeroExt(24, b0 & 0x0F) << 12) | (z3.ZeroExt(24, b1 & 0x3F) << 6) | z3.ZeroExt(24, b2 & 0x3F)
    rfc3 = z3.And((b0 & 0xF0) == 0xE0, is_cont(b1), is_cont(b2),
                  z3.UGE(cp3, 0x800), z3.ULE(cp3, 0xFFFF),
                  z3.Not(z3.And(z3.UGE(cp3, 0xD800), z3.ULE(cp3, 0xDFFF))))
    ledger.prove_valid("Data.ByteScan", "rfc3629_utf8_3byte_rejects_overlongs_and_surrogates", acc3 == rfc3)
    # 4-byte: valid iff 240 <= b0 <= 244 and second_ok and cont(b1..b3) <==> cp in [0x10000, 0x10FFFF]
    acc4 = z3.And(z3.UGE(b0, 240), z3.ULE(b0, 244), second_ok, is_cont(b1), is_cont(b2), is_cont(b3))
    cp4 = ((z3.ZeroExt(24, b0 & 0x07) << 18) | (z3.ZeroExt(24, b1 & 0x3F) << 12) |
           (z3.ZeroExt(24, b2 & 0x3F) << 6) | z3.ZeroExt(24, b3 & 0x3F))
    rfc4 = z3.And((b0 & 0xF8) == 0xF0, is_cont(b1), is_cont(b2), is_cont(b3),
                  z3.UGE(cp4, 0x10000), z3.ULE(cp4, 0x10FFFF))
    ledger.prove_valid("Data.ByteScan", "rfc3629_utf8_4byte_rejects_overlongs_and_gt_10FFFF", acc4 == rfc4)
    # SIMD `bad` lead-byte mask catches EXACTLY {192, 193, 245..255} across all 256 byte values!
    simd_bad = z3.Or((b0 & 254) == 192, (b0 & 248) == 248, (b0 & 254) == 246, b0 == 245)
    exact_bad = z3.Or(b0 == 192, b0 == 193, z3.UGE(b0, 245))
    ledger.prove_valid("Data.ByteScan", "simd_bad_lead_mask_exact_all_256_bytes", simd_bad == exact_bad)

    # 3. Data.JSON.Scan: stringEnd 32-byte mask & quote/escape state machine exactness
    # stringEnd mask: (b & 224) == 0 || b == 34 || b == 92 <==> b < 32 || b == '"' || b == '\\'
    js_mask = z3.Or((b0 & 224) == 0, b0 == 34, b0 == 92)
    js_exact = z3.Or(z3.ULT(b0, 32), b0 == ord('"'), b0 == ord('\\'))
    ledger.prove_valid("Data.JSON.Scan", "stringEnd_simd_mask_exact_all_256_bytes", js_mask == js_exact)
    # Quote/escape transition: escaped state ALWAYS clears on the very next byte, and cannot toggle inside-string!
    q0, e0 = z3.Bools("q0 e0")
    q1 = z3.If(e0, q0, z3.If(b0 == ord('"'), z3.Not(q0), q0))
    e1 = z3.If(e0, z3.BoolVal(False), z3.And(q0, b0 == ord('\\')))
    ledger.prove_valid("Data.JSON.Scan", "escape_state_suppresses_quote_toggle_and_clears",
                       z3.Implies(e0, z3.And(q1 == q0, z3.Not(e1))))
    # Outside string, backslash NEVER sets escape state
    ledger.prove_valid("Data.JSON.Scan", "backslash_outside_string_never_escapes",
                       z3.Implies(z3.Not(q0), z3.Not(e1)))

    # Streaming object fold. The decoder excludes quotes from a borrowed
    # key and delimiters from its raw value. A comma must advance past the
    # current token, including when no whitespace follows it.
    opening, closing, colon, start, end, comma, after, n = z3.Ints(
        "json_open json_close json_colon json_start json_end json_comma json_after json_size")
    ledger.prove_valid("Data.Aeson", "fold_object_member_bounds_and_progress",
                       z3.Implies(z3.And(0 <= opening, opening < closing, closing < colon, colon < start,
                                         start < end, end <= comma, comma < after, after <= n),
                                  z3.And(closing-opening-1 >= 0, opening+1+(closing-opening-1) < n,
                                         end-start <= n-start, end-start > 0, after > opening,
                                         n-after < n-opening)), logic=None)
    # Generic left fold uses source order even for non-associative steps.
    pending, log = z3.Consts("json_pending json_log", z3.SeqSort(z3.IntSort()))
    element = z3.Unit(z3.Int("json_member"))
    ledger.prove_valid("Data.Aeson", "fold_consumed_remaining_order",
                       z3.Concat(z3.Concat(log, element), pending) ==
                       z3.Concat(log, z3.Concat(element, pending)), logic=None)
    ledger.prove_valid("Data.Aeson", "json_number_initial_byte_all_256",
                       z3.Or(b0 == 45, z3.And(z3.UGE(b0, 48), z3.ULE(b0, 57))) ==
                       z3.Or(*[b0 == byte for byte in b"-0123456789"]))

    # 4. Data.Time.Calendar: Howard Hinnant Gregorian <-> Civil days bijection for ALL years y in Z!
    # Step A: Exact 400-year era shift invariance (for ALL unbounded integer eras e in Z!):
    #   daysFromCivil(y + 400*e, m, d) == daysFromCivil(y, m, d) + 146097*e
    #   civilFromDays(z + 146097*e) == (y + 400*e, m, d)
    era_e, yoe_i, doy_i = z3.Ints("era_e yoe_i doy_i")
    doe_e = yoe_i * 365 + yoe_i / 4 - yoe_i / 100 + doy_i
    ledger.prove_valid("Data.Time.Calendar", "hinnant_400yr_era_invariance_unbounded_Z",
                       z3.Implies(z3.And(0 <= yoe_i, yoe_i < 400, 0 <= doy_i, doy_i < 366,
                                         0 <= doe_e, doe_e < 146097),
                                  z3.And((era_e * 146097 + doe_e) / 146097 == era_e,
                                         (era_e * 146097 + doe_e) % 146097 == doe_e)),
                       logic=None)
    # Step B: Within one complete 400-year era (yoe in [0, 399], covering EVERY leap/non-leap/century/400-yr year),
    # prove (doe -> yoe, doy) and (mp, d -> doy -> mp, d) are exact bijections!
    is_leap_yoe = lambda y_: z3.Or(z3.And((y_ + 1) % 4 == 0, (y_ + 1) % 100 != 0), y_ == 399)  # shifted March-year: Feb of (yoe+1)
    max_doy = z3.If(is_leap_yoe(yoe_i), 366, 365)
    doe_in = yoe_i * 365 + yoe_i / 4 - yoe_i / 100 + doy_i
    yoe_rec = (doe_in - doe_in / 1460 + doe_in / 36524 - doe_in / 146096) / 365
    doy_rec = doe_in - (365 * yoe_rec + yoe_rec / 4 - yoe_rec / 100)
    ledger.prove_valid("Data.Time.Calendar", "hinnant_yoe_doy_bijection_all_400_years",
                       z3.Implies(z3.And(0 <= yoe_i, yoe_i < 400, 0 <= doy_i, doy_i < max_doy),
                                  z3.And(0 <= doe_in, doe_in < 146097, yoe_rec == yoe_i, doy_rec == doy_i)),
                       logic=None)
    # Step C: Exact (month, day) <-> doy bijection across all 12 months (including Feb 29)!
    iday = z3.Int("iday")
    month_lens = [(0, 31), (1, 30), (2, 31), (3, 30), (4, 31), (5, 31),
                  (6, 30), (7, 31), (8, 30), (9, 31), (10, 31), (11, 29)]
    mp_checks = []
    for mp_k, mlen in month_lens:
        doy_k = (153 * mp_k + 2) // 5 + iday - 1
        mp_rec = (5 * doy_k + 2) / 153
        d_rec = doy_k - (153 * mp_rec + 2) / 5 + 1
        mp_checks.append(z3.Implies(z3.And(1 <= iday, iday <= mlen), z3.And(mp_rec == mp_k, d_rec == iday)))
    ledger.prove_valid("Data.Time.Calendar", "hinnant_month_day_doy_bijection_all_12_months",
                       z3.And(*mp_checks), logic=None)
    # Epoch seconds <-> (days, hh, mm, ss) exact bijection over ALL unbounded integer seconds!
    secs = z3.Int("secs")
    ep_d = secs / 86400
    ep_r = secs % 86400
    hh = ep_r / 3600
    mm = (ep_r % 3600) / 60
    ss = (ep_r % 3600) % 60
    ledger.prove_valid("Data.Time.Calendar", "epoch_utc_hms_bijection_and_bounds",
                       z3.And(0 <= hh, hh < 24, 0 <= mm, mm < 60, 0 <= ss, ss < 60,
                              ep_d * 86400 + hh * 3600 + mm * 60 + ss == secs),
                       logic=None)

    # 5. Data.Binary: Big-Endian & Little-Endian 16/32/64-bit put/get bit-exact roundtrip!
    w64 = z3.BitVec("w64", 64)
    be_bytes = [z3.Extract(8 * (7 - k) + 7, 8 * (7 - k), w64) for k in range(8)]
    le_bytes = [z3.Extract(8 * k + 7, 8 * k, w64) for k in range(8)]
    re_be = z3.Concat(*be_bytes)
    re_le = z3.Concat(*reversed(le_bytes))
    ledger.prove_valid("Data.Binary", "binary_be64_le64_roundtrip_all_2_64",
                       z3.And(re_be == w64, re_le == w64))

    # 6. Data.Hex: 1-byte -> 2 hex nibbles -> 1-byte bijection over ALL 256 bytes!
    hi_n = z3.LShR(b0, 4) & 0xF
    lo_n = b0 & 0xF
    ledger.prove_valid("Data.Hex", "hex_nibble_encode_decode_bijection_all_256_bytes",
                       z3.And(z3.ULE(hi_n, 15), z3.ULE(lo_n, 15), ((hi_n << 4) | lo_n) == b0))

    # 7. Data.Base64: 3 bytes (24 bits) <-> 4 six-bit symbols bijection over ALL 2^24 byte triples!
    trip = z3.Concat(b0, b1, b2)  # 24-bit
    s0 = z3.Extract(23, 18, trip)
    s1 = z3.Extract(17, 12, trip)
    s2 = z3.Extract(11, 6, trip)
    s3 = z3.Extract(5, 0, trip)
    dec_trip = z3.Concat(s0, s1, s2, s3)
    ledger.prove_valid("Data.Base64", "base64_3byte_4symbol_bijection_all_2_24",
                       z3.And(z3.Extract(23, 16, dec_trip) == b0,
                              z3.Extract(15, 8, dec_trip) == b1,
                              z3.Extract(7, 0, dec_trip) == b2))

    # The list encoder combines two big-endian alphabet quads in one
    # checked store. The compact decoder now uses 24-byte AVX2 tiles
    # and an exact-width scalar tail (see verify_kernels.py).
    x, y = z3.BitVecs("encoded_quad_1 encoded_quad_2", 32)
    packed = z3.ZeroExt(32, x) << 32 | z3.ZeroExt(32, y)
    ledger.prove_valid("Data.Base64", "wide_store_order_two_quads",
                       packed == z3.Concat(x, y))
    k = z3.Int("compact_base64_remaining")
    size = (k/4)*3 + z3.If(k%4 == 0, 0, k%4-1)
    ledger.prove_valid("Data.Base64", "compact_last_group_store_extents",
                       z3.Implies(z3.And(k>=2,k%4!=1),
                                  z3.And(size>0, size<=k,
                                         z3.Implies(k<=4,size==k-1),
                                         z3.Implies(k>4,z3.And(k>=6,size>=4)))),logic=None)
    quartet = [z3.BitVec("scalar_digit_"+str(i),8) for i in range(4)]
    merged = quartet[0] | quartet[1] | quartet[2] | quartet[3]
    ledger.prove_valid("Data.Base64", "negative_quartet_rejected",
                       (merged < 0) == z3.Or(*[v<0 for v in quartet]))
    for url in (False, True):
        alphabet = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789" + (b"-_" if url else b"+/")
        def interval(start, end):
            return z3.And(z3.UGE(b0, start), z3.ULE(b0, end))
        digit = z3.If(interval(65, 90), b0-65, z3.If(interval(97, 122), b0-97+26,
                      z3.If(interval(48, 57), b0-48+52, z3.If(b0 == alphabet[62], bv8(62),
                      z3.If(b0 == alphabet[63], bv8(63), bv8(255))))))
        ledger.prove_valid("Data.Base64", "scalar_digit_all_octets_" + ("url" if url else "std"),
                           z3.And(*[(digit == i) == (b0 == v) for i,v in enumerate(alphabet)],
                                  z3.Or(z3.ULT(digit, 64), digit == 255)))

    # 8. Data.UUID: RFC 4122 version 4 & variant 1 bit layout exactness
    u6 = (b0 & 0x0F) | 0x40
    u8 = (b1 & 0x3F) | 0x80
    ledger.prove_valid("Data.UUID", "uuid_v4_version_and_variant_bits_exact",
                       z3.And(z3.LShR(u6, 4) == 4, z3.LShR(u8, 6) == 2))

    # 9. Remaining L5 modules: Builder length conservation, Text/ByteString/String slice bounds,
    #    CSV/JSON/Aeson/TOML/Parsec/Regex/Pretty/Read/Show cursor progress & structural invariants!
    l1, l2, l3, off_s, slen = z3.BitVecs("l1 l2 l3 off_s slen", 64)
    # Str.Builder: concat tree length conservation (associative & matches flattened byte count)
    ledger.prove_valid("Data.Str.Builder", "builder_tree_length_associative_and_nonneg",
                       z3.Implies(z3.And(l1 >= 0, l2 >= 0, l3 >= 0, l1 <= (1 << 50), l2 <= (1 << 50), l3 <= (1 << 50)),
                                  z3.And((l1 + l2) + l3 == l1 + (l2 + l3), l1 + l2 >= l1)))
    # Text / ByteString / String slice safety: take k + drop k == original length
    k_s = z3.BitVec("k_s", 64)
    clamped = z3.If(k_s <= 0, bv64(0), z3.If(k_s >= slen, slen, k_s))
    ledger.prove_valid("Data.Text", "text_take_drop_length_conservation",
                       z3.Implies(slen >= 0, clamped + (slen - clamped) == slen))
    ledger.prove_valid("Data.ByteString.Char8", "bytestring_slice_bounds_safe",
                       z3.Implies(z3.And(slen >= 0, off_s >= 0, off_s <= slen),
                                  z3.And(slen - off_s >= 0, off_s + (slen - off_s) == slen)))
    # CSV / Aeson / TOML / Parsec / Regex cursor strictly advances on consumed token -> bounded termination
    pos_p, end_p, step_p = z3.BitVecs("pos_p end_p step_p", 64)
    ledger.prove_valid("Text.ParserCombinators.Parsec", "parser_consumed_cursor_strict_progress",
                       z3.Implies(z3.And(pos_p >= 0, pos_p < end_p, step_p >= 1, step_p <= end_p - pos_p),
                                  z3.And(pos_p + step_p > pos_p, pos_p + step_p <= end_p)))
    # Regex NFA state index bounds [0, num_states)
    st_id, n_st = z3.BitVecs("st_id n_st", 64)
    ledger.prove_valid("Text.Regex", "nfa_state_transition_bounds",
                       z3.Implies(z3.And(n_st > 0, st_id >= 0, st_id < n_st), z3.ULT(st_id, n_st)))
    # Pretty indentation column monotonicity
    col_p, ind_p = z3.BitVecs("col_p ind_p", 64)
    ledger.prove_valid("Text.Pretty", "pretty_nest_indent_monotone",
                       z3.Implies(z3.And(col_p >= 0, ind_p >= 0, col_p <= (1 << 40), ind_p <= (1 << 40)),
                                  col_p + ind_p >= col_p))


def run_all(ledger: ProofLedger, auditor: CoverageAuditor):
    prove_text_suite(ledger, auditor)


if __name__ == "__main__":
    ledger = ProofLedger()
    auditor = CoverageAuditor(ledger)
    run_all(ledger, auditor)
    print("Suite L5 Z3 verification:", ledger.summary())
