module Codec.Compression.Zlib
  ( deflate
  , inflate
  , compressZlib
  , decompressZlib
  , compressZlibStr
  , decompressZlibStr
  , compressGzip
  , decompressGzip
  , compressGzipStr
  , decompressGzipStr
  ) where

import FastPrelude
import Data.Word
import Data.Hex (strToBytes, bytesToStr)
import Data.Digest.CRC32 (crc32, adler32)

-- Pure strict FastHs implementation of:
--   - RFC 1951 Deflate (LZ77, fixed and dynamic Huffman, stored blocks) &
--     full Inflate (stored, fixed Huffman, AND dynamic Huffman blocks)
--   - RFC 1950 Zlib framing with Adler-32 verification
--   - RFC 1952 Gzip framing with CRC-32 & ISIZE verification
-- Zero malloc, zero GC, zero C dependencies.

-- =========================================================================
-- Shared RFC 1951 Length & Distance Tables
-- =========================================================================

lenBaseTbl :: [Int]
lenBaseTbl =
  [ 3, 4, 5, 6, 7, 8, 9, 10, 11, 13, 15, 17, 19, 23, 27, 31
  , 35, 43, 51, 59, 67, 83, 99, 115, 131, 163, 195, 227, 258
  ]

lenExtraTbl :: [Int]
lenExtraTbl =
  [ 0, 0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 2, 2, 2, 2
  , 3, 3, 3, 3, 4, 4, 4, 4, 5, 5, 5, 5, 0
  ]

distBaseTbl :: [Int]
distBaseTbl =
  [ 1, 2, 3, 4, 5, 7, 9, 13, 17, 25, 33, 49, 65, 97, 129, 193
  , 257, 385, 513, 769, 1025, 1537, 2049, 3073, 4097, 6145
  , 8193, 12289, 16385, 24577
  ]

distExtraTbl :: [Int]
distExtraTbl =
  [ 0, 0, 0, 0, 1, 1, 2, 2, 3, 3, 4, 4, 5, 5, 6, 6
  , 7, 7, 8, 8, 9, 9, 10, 10, 11, 11, 12, 12, 13, 13
  ]

clOrderTbl :: [Int]
clOrderTbl = [16, 17, 18, 0, 8, 7, 9, 6, 10, 5, 11, 4, 12, 3, 13, 2, 14, 1, 15]

packInts :: [Int] -> [Int]
packInts xs =
  let n = length xs
  in if n == 0 then []
     else
       let buf0 = primListAlloc n
           go _ [] b = b
           go i (v:vs) b = go (i + 1) vs (primListPoke b i v)
       in go 0 xs buf0

toPackedIntBytes :: [Word8] -> ([Int], Int)
toPackedIntBytes bs =
  let span = abs (primListSpan bs)
      n = length bs
  in if span /= 0 then (map (\w -> andI (fromIntegral w) 255) bs, span)
     else if n == 0 then ([], 0)
     else
       let buf0 = primListAlloc n
           go _ [] b = (b, n)
           go i (w:ws) b = go (i + 1) ws (primListPoke b i (andI (fromIntegral w) 255))
       in go 0 bs buf0

-- =========================================================================
-- Canonical Huffman Decoder (RFC 1951 Section 3.2.2)
-- =========================================================================

-- HuffTbl counts[1..15] syms
data HuffTbl = HuffTbl [Int] [Int]

buildHuff :: [Int] -> Int -> Either String HuffTbl
buildHuff lens nSyms =
  let maxBits = 15
      cnt0 = replicate (maxBits + 1) 0
      addCnt i c =
        if i >= nSyms then c
        else
          let l = primPackedAt lens i
          in if l > 0 && l <= maxBits
             then addCnt (i + 1) (primListPoke c l (primPackedAt c l + 1))
             else addCnt (i + 1) c
      counts = addCnt 0 cnt0
      offs0 = primListAlloc (maxBits + 1)
      mkOffs l acc o =
        if l > maxBits then (o, acc)
        else mkOffs (l + 1) (acc + primPackedAt counts l) (primListPoke o l acc)
      (offs, totSyms) = mkOffs 1 0 (primListPoke offs0 0 0)
      syms0 = primListAlloc (if totSyms <= 0 then 1 else totSyms)
      fillSyms i o sy =
        if i >= nSyms then sy
        else
          let l = primPackedAt lens i
          in if l > 0 && l <= maxBits then
               let pos = primPackedAt o l
               in fillSyms (i + 1) (primListPoke o l (pos + 1)) (primListPoke sy pos i)
             else fillSyms (i + 1) o sy
      syms = fillSyms 0 offs syms0
  in Right (HuffTbl counts syms)

fixedLitHuff :: HuffTbl
fixedLitHuff =
  let buf0 = primListAlloc 288
      go i b
        | i >= 288  = b
        | i <= 143  = go (i + 1) (primListPoke b i 8)
        | i <= 255  = go (i + 1) (primListPoke b i 9)
        | i <= 279  = go (i + 1) (primListPoke b i 7)
        | otherwise = go (i + 1) (primListPoke b i 8)
  in case buildHuff (go 0 buf0) 288 of
       Right t -> t
       Left _  -> HuffTbl [] []

fixedDistHuff :: HuffTbl
fixedDistHuff =
  case buildHuff (replicate 32 5) 32 of
    Right t -> t
    Left _  -> HuffTbl [] []

-- BitReader: (bytePos, bitBuf, bitCnt)
data BitSt = BitSt Int Int Int

readBits :: [Int] -> Int -> Int -> BitSt -> Either String (Int, BitSt)
readBits inp nLen k (BitSt pos bbuf bcnt) =
  let fill p bb bc =
        if bc >= k then Right (p, bb, bc)
        else if p >= nLen then Left "Zlib: unexpected end of compressed stream"
        else fill (p + 1) (orI bb (shlI (primPackedAt inp p) bc)) (bc + 8)
  in do
    (p1, bb1, bc1) <- fill pos bbuf bcnt
    let mask = shlI 1 k - 1
        val  = andI bb1 mask
    Right (val, BitSt p1 (shrI bb1 k) (bc1 - k))

alignByte :: BitSt -> BitSt
alignByte (BitSt pos bbuf bcnt) =
  let dropB = andI bcnt 7
  in BitSt pos (shrI bbuf dropB) (bcnt - dropB)

decodeHuff :: [Int] -> Int -> HuffTbl -> BitSt -> Either String (Int, BitSt)
decodeHuff inp nLen (HuffTbl counts syms) st0 = go 1 0 0 0 st0
  where
    go l code first idx st
      | l > 15 = Left "Zlib: invalid Huffman code"
      | otherwise = do
          (bit, st1) <- readBits inp nLen 1 st
          let code1 = orI (shlI code 1) bit
              cnt   = primPackedAt counts l
          if code1 - cnt < first
          then Right (primPackedAt syms (idx + (code1 - first)), st1)
          else go (l + 1) code1 (shlI (first + cnt) 1) (idx + cnt) st1

-- =========================================================================
-- RFC 1951 Inflate (Stored + Fixed Huffman + Dynamic Huffman)
-- =========================================================================

inflateBlockStored :: [Int] -> Int -> BitSt -> [Word8] -> Either String ([Word8], BitSt)
inflateBlockStored inp nLen st0 out0 = do
  let stA = alignByte st0
  (len, st1)  <- readBits inp nLen 16 stA
  (nlen, st2) <- readBits inp nLen 16 st1
  if xorI len nlen /= 65535 then Left "Zlib: stored block length mismatch"
  else
    -- Stored payloads start at a byte boundary. Check the entire span once.
    let BitSt pos _ bc = st2
        first = pos - quot bc 8
        end = first + len
        copyB i acc =
          if i == end then Right (acc, BitSt end 0 0)
          else copyB (i+1) (snoc acc (fromIntegral (primPackedAt inp i)))
    in if len > nLen - first then Left "Zlib: unexpected end of compressed stream"
       else copyB first out0

inflateCopyMatch :: Int -> Int -> [Word8] -> Either String [Word8]
inflateCopyMatch dist len out0 =
  let curLen = abs (primListSpan out0)
      n = if curLen /= 0 then curLen else length out0
  in if dist <= 0 || dist > n then Left "Zlib: invalid LZ77 back-reference distance"
     else
       let go 0 _   acc = Right acc
           go k idx acc =
             let b = if abs (primListSpan acc) /= 0 then primPackedAt acc idx else acc !! idx
             in go (k - 1) (idx + 1) (snoc acc b)
       in go len (n - dist) out0

inflateHuffBlock :: [Int] -> Int -> [Int] -> [Int] -> [Int] -> [Int] -> HuffTbl -> HuffTbl -> BitSt -> [Word8] -> Either String ([Word8], BitSt)
inflateHuffBlock inp nLen lbTbl leTbl dbTbl deTbl litH distH st0 out0 = loop st0 out0
  where
    -- Keep the back edge outside Either's bind so that it lowers to a loop.
    loop st out =
      case decodeHuff inp nLen litH st of
        Left err -> Left err
        Right (sym, st1) ->
          if sym < 256 then loop st1 (snoc out (fromIntegral sym))
          else if sym == 256 then Right (out, st1)
          else if sym > 285 then Left "Zlib: invalid literal/length symbol"
          else case match sym st1 out of
            Left err -> Left err
            Right (out1, st4) -> loop st4 out1
    match sym st1 out = do
      let lIdx = sym - 257
          lBase = primPackedAt lbTbl lIdx
          lExt  = primPackedAt leTbl lIdx
      (lextV, st2) <- if lExt > 0 then readBits inp nLen lExt st1 else Right (0, st1)
      let mLen = lBase + lextV
      (dSym, st3) <- decodeHuff inp nLen distH st2
      if dSym > 29 then Left "Zlib: invalid distance symbol"
      else do
        let dBase = primPackedAt dbTbl dSym
            dExt = primPackedAt deTbl dSym
        (dextV, st4) <- if dExt > 0 then readBits inp nLen dExt st3 else Right (0, st3)
        out1 <- inflateCopyMatch (dBase + dextV) mLen out
        Right (out1, st4)

inflateDynamicTables :: [Int] -> Int -> BitSt -> Either String (HuffTbl, HuffTbl, BitSt)
inflateDynamicTables inp nLen st0 = do
  (hlit0, st1)  <- readBits inp nLen 5 st0
  (hdist0, st2) <- readBits inp nLen 5 st1
  (hclen0, st3) <- readBits inp nLen 4 st2
  let hlit  = hlit0 + 257
      hdist = hdist0 + 1
      hclen = hclen0 + 4
      clOrd = packInts clOrderTbl
      readCl i b st =
        if i >= hclen then Right (b, st)
        else do
          (v, st') <- readBits inp nLen 3 st
          readCl (i + 1) (primListPoke b (primPackedAt clOrd i) v) st'
  (clLens, st4) <- readCl 0 (replicate 19 0) st3
  clHuff <- buildHuff clLens 19
  let tot = hlit + hdist
      readLens i b st =
        if i >= tot then Right (b, st)
        else do
          (sym, st1') <- decodeHuff inp nLen clHuff st
          if sym < 16 then
            readLens (i + 1) (primListPoke b i sym) st1'
          else if sym == 16 then
            if i == 0 then Left "Zlib: repeat code at start of code lengths"
            else do
              (ex, st2') <- readBits inp nLen 2 st1'
              let rep = ex + 3
                  prev = primPackedAt b (i - 1)
                  fill r k buf = if r <= 0 then buf else fill (r - 1) (k + 1) (primListPoke buf k prev)
              if i + rep > tot then Left "Zlib: code length repeat overflow"
              else readLens (i + rep) (fill rep i b) st2'
          else if sym == 17 then do
            (ex, st2') <- readBits inp nLen 3 st1'
            let rep = ex + 3
                fill r k buf = if r <= 0 then buf else fill (r - 1) (k + 1) (primListPoke buf k 0)
            if i + rep > tot then Left "Zlib: zero repeat overflow"
            else readLens (i + rep) (fill rep i b) st2'
          else do
            (ex, st2') <- readBits inp nLen 7 st1'
            let rep = ex + 11
                fill r k buf = if r <= 0 then buf else fill (r - 1) (k + 1) (primListPoke buf k 0)
            if i + rep > tot then Left "Zlib: zero repeat overflow"
            else readLens (i + rep) (fill rep i b) st2'
  (allLens, st5) <- readLens 0 (replicate tot 0) st4
  litH  <- buildHuff (primListSlice allLens 0 hlit) hlit
  distH <- buildHuff (primListSlice allLens hlit hdist) hdist
  Right (litH, distH, st5)

inflateRawAt :: [Int] -> Int -> Int -> Either String ([Word8], Int)
inflateRawAt inp nLen startByte =
  let lbTbl = packInts lenBaseTbl
      leTbl = packInts lenExtraTbl
      dbTbl = packInts distBaseTbl
      deTbl = packInts distExtraTbl
      fixLit  = fixedLitHuff
      fixDist = fixedDistHuff
      block st out = do
        (bfinal, st1) <- readBits inp nLen 1 st
        (btype,  st2) <- readBits inp nLen 2 st1
        (out1, st3) <-
          if btype == 0 then inflateBlockStored inp nLen st2 out
          else if btype == 1 then inflateHuffBlock inp nLen lbTbl leTbl dbTbl deTbl fixLit fixDist st2 out
          else if btype == 2 then do
            (litH, distH, stH) <- inflateDynamicTables inp nLen st2
            inflateHuffBlock inp nLen lbTbl leTbl dbTbl deTbl litH distH stH out
          else Left "Zlib: invalid deflate block type 3"
        Right (bfinal, out1, st3)
      go st out =
        case block st out of
          Left err -> Left err
          Right (bfinal, out1, st3) ->
            if bfinal == 0 then go st3 out1
            else let BitSt p _ bc = alignByte st3
                 in Right (out1, p - quot bc 8)
  in go (BitSt startByte 0 0) []

inflate :: [Word8] -> Either String [Word8]
inflate bs =
  let (inp, nLen) = toPackedIntBytes bs
  in case inflateRawAt inp nLen 0 of
       Left err      -> Left err
       Right (out, _) -> Right out

-- =========================================================================
-- RFC 1951 Deflate compressor
-- =========================================================================

revBits :: Int -> Int -> Int
revBits code bits = go bits code 0
  where
    go 0 _ acc = acc
    go k c acc = go (k - 1) (shrI c 1) (orI (shlI acc 1) (andI c 1))

-- Fixed Huffman code (reversed for LSB-first emission) and bit length for lit/len 0..287
fixedLitCode :: Int -> (Int, Int)
fixedLitCode sym
  | sym <= 143 = (revBits (48 + sym) 8, 8)
  | sym <= 255 = (revBits (400 + (sym - 144)) 9, 9)
  | sym <= 279 = (revBits (sym - 256) 7, 7)
  | otherwise  = (revBits (192 + (sym - 280)) 8, 8)

findLenCode :: [Int] -> [Int] -> Int -> (Int, Int, Int)
findLenCode lbTbl leTbl mLen = go 0
  where
    go i
      | i >= 28 = (285, 0, 0)
      | otherwise =
          let b = primPackedAt lbTbl i
              nb = primPackedAt lbTbl (i + 1)
          in if mLen >= b && mLen < nb then (257 + i, primPackedAt leTbl i, mLen - b)
             else go (i + 1)

findDistCode :: [Int] -> [Int] -> Int -> (Int, Int, Int)
findDistCode dbTbl deTbl dist = go 0
  where
    go i
      | i >= 29 = (29, 13, dist - 24577)
      | otherwise =
          let b = primPackedAt dbTbl i
              nb = primPackedAt dbTbl (i + 1)
          in if dist >= b && dist < nb then (i, primPackedAt deTbl i, dist - b)
             else go (i + 1)

-- BitWriter: (bitBuf, bitCnt, bytesOut)
data BitWr = BitWr Int Int [Word8]

writeBits :: Int -> Int -> BitWr -> BitWr
writeBits val nBits (BitWr bbuf bcnt out) =
  let bb1 = orI bbuf (shlI val bcnt)
      bc1 = bcnt + nBits
      flush bb bc o =
        if bc < 8 then BitWr bb bc o
        else flush (shrI bb 8) (bc - 8) (snoc o (fromIntegral (andI bb 255)))
  in flush bb1 bc1 out

finishBits :: BitWr -> [Word8]
finishBits (BitWr bbuf bcnt out) =
  if bcnt > 0 then snoc out (fromIntegral (andI bbuf 255)) else out

-- Keep packed input in its original representation, including reversed views.
inputByte :: [Word8] -> Int -> Int
inputByte inp i = andI (fromIntegral (primPackedAt inp i)) 255

deflateStored :: [Word8] -> Int -> [Word8]
deflateStored inp nLen =
  let blocks = max 1 (quot (nLen + 65534) 65535)
      go off pos acc =
        let remN = nLen - off
            chunk = if remN > 65535 then 65535 else remN
            isLast = if off + chunk >= nLen then 1 else 0
            nChunk = xorI chunk 65535
            put16 p x b = primListPoke (primListPoke b p (fromIntegral (andI x 255))) (p+1) (fromIntegral (shrI x 8))
            hdr = put16 (pos+3) nChunk (put16 (pos+1) chunk (primListPoke acc pos (fromIntegral isLast)))
            copyC i a = if i >= chunk then a
                        else copyC (i+1) (primListPoke a (pos+5+i) (primPackedAt inp (off+i)))
            out = copyC 0 hdr
        in if isLast /= 0 then out else go (off+chunk) (pos+5+chunk) out
  in go 0 0 (primListAlloc (nLen + 5*blocks))

hash3 :: [Word8] -> Int -> Int
hash3 inp i =
  let a = inputByte inp i
      b = inputByte inp (i + 1)
      c = inputByte inp (i + 2)
  in andI (xorI (xorI (shlI a 5) (shlI b 2)) (c * 131)) 4095

matchLen :: [Word8] -> Int -> Int -> Int -> Int
matchLen inp nLen p1 p2 =
  let lim = let r = nLen - p2 in if r < 258 then r else 258
      go k = if k < lim && inputByte inp (p1 + k) == inputByte inp (p2 + k) then go (k + 1) else k
  in go 0

-- Complete four-bit code length tree for 0..14 and zero run 18.
-- These encoders need one distance code, with length one. Code lengths
-- are transmitted in literal/length order, followed by distance order.
dynamicHeader :: [Int] -> Int -> Int -> BitWr -> BitWr
dynamicHeader lens nlit distance bw =
  let header = writeBits 15 4 (writeBits distance 5 (writeBits (nlit-257) 5 (writeBits 5 3 bw)))
      cl sym = if sym <= 14 || sym == 18 then 4 else 0
      codes = foldl (\w sym -> writeBits (cl sym) 3 w) header clOrderTbl
      zeros n w
        | n == 0 = w
        | n < 11 = zeros (n-1) (writeBits 0 4 w)
        | otherwise =
            let run = min 138 n
            in zeros (n-run) (writeBits (run-11) 7 (writeBits 15 4 w))
      emit i z w =
        if i == nlit then writeBits 8 4 (zeros (z+distance) w)
        else let len = primPackedAt lens i
             in if len == 0 then emit (i+1) (z+1) w
                else emit (i+1) 0 (writeBits (revBits len 4) 4 (zeros z w))
  in emit 0 0 codes

-- A long, exactly repeating buffer needs only a history prefix and one
-- recurring match. Verify every byte before emitting any back-reference.
repeatDistance :: [Word8] -> Int -> Int
repeatDistance inp n =
  let limit = min 1024 (quot n 8)
      verify d j = if j == n then d
                   else if inputByte inp j /= inputByte inp (j-d) then 0
                   else verify d (j+1)
      find d = if d > limit then 0
               else if matchLen inp n 0 d == 258 then verify d (d+258)
               else find (d+1)
  in find 1

deflateRepeat :: [Word8] -> Int -> Int -> [Word8]
deflateRepeat inp n dist =
  let (ds, de, dv) = findDistCode (packInts distBaseTbl) (packInts distExtraTbl) dist
      extra = rem (n-dist) 258
      prefix = if extra < 3 then dist+extra else dist
      lit sym w = let (c,l) = fixedLitCode sym in writeBits c l w
      start i w = if i == prefix then w else start (i+1) (lit (inputByte inp i) w)
      w0 = start 0 (writeBits 2 3 (BitWr 0 0 []))
      w1 = if extra < 3 then w0
           else let (ls, le, lv) = findLenCode (packInts lenBaseTbl) (packInts lenExtraTbl) extra
                    len = writeBits lv le (lit ls w0)
                in writeBits dv de (writeBits (revBits ds 5) 5 len)
      -- EOB has code 0, length 258 has code 1, distance has code 0.
      lens = primListPoke (primListPoke (replicate 286 0) 256 1) 285 1
      w2 = dynamicHeader lens 286 ds (lit 256 w1)
      pair = orI 1 (shlI dv 2)
      emit count w = if count == 0 then finishBits (writeBits 0 1 w)
                     else emit (count-1) (writeBits pair (2+de) w)
  in emit (quot (n-dist) 258) w2

-- Look for longer matches at regular intervals across the whole input.
-- A hit only selects the full LZ parse. No sampled match is emitted.
hasLongMatches :: [Word8] -> Int -> Bool
hasLongMatches inp n =
  let go i hits ht =
        if hits > quot n 1024 then True
        else if i+16 > n then False
        else let h = hash3 inp i
                 prev = primPackedAt ht h
                 found = prev >= 0 && i-prev <= 32768 && matchLen inp (i+16) prev i == 16
             in go (i+8) (if found then hits+1 else hits) (primListPoke ht h i)
  in go 0 0 (replicate 4096 (-1))

-- A complete near-balanced canonical tree. Most frequent bytes get the
-- shorter codes, ties follow symbol order. EOB is the last long code.
-- At most 64 distinct bytes means each literal fits in seven bits.
deflateLiterals :: [Word8] -> Int -> [Int] -> Int -> [Word8]
deflateLiterals inp n freq distinct =
  let depth d = if shlI 1 d >= distinct+1 then d else depth (d+1)
      bits = depth 1
      short = shlI 1 bits - (distinct+1)
      rank sym f j r =
        if j == 256 then r
        else let g = primPackedAt freq j
             in rank sym f (j+1) (if g > f || (g == f && j < sym) then r+1 else r)
      build i a b lens codes =
        if i == 256 then (primListPoke lens 256 bits,codes)
        else let f = primPackedAt freq i
             in if f == 0 then build (i+1) a b lens codes
                else let small = rank i f 0 0 < short
                         width = if small then bits-1 else bits
                         code = revBits (if small then a else b) width
                         packed = orI (shlI code 4) width
                     in build (i+1) (if small then a+1 else a) (if small then b else b+1)
                          (primListPoke lens i width) (primListPoke codes i packed)
      (lengths,table) = build 0 0 (2*short) (replicate 257 0) (primListAlloc 256)
      BitWr initial used buf = dynamicHeader lengths 257 0 (BitWr 0 0 [])
      go i word count out =
        if i == n then finishBits (writeBits (shlI 1 bits-1) bits (BitWr word count out))
        else let entry = primPackedAt table (inputByte inp i)
                 next = orI word (shlI (shrI entry 4) count)
                 total = count + andI entry 15
             in if total < 8 then go (i+1) next total out
                else go (i+1) (shrI next 8) (total-8) (snoc out (fromIntegral (andI next 255)))
  in go 0 initial used buf

deflateAdaptive :: [Word8] -> Int -> [Word8]
deflateAdaptive inp n =
  let dist = repeatDistance inp n
      histogram i f =
        if i == n then f
        else let b = inputByte inp i
             in histogram (i+1) (primListPoke f b (primPackedAt f b + 1))
      select freq i active peak =
        if i == 256 then
          if active <= 64 then deflateLiterals inp n freq active
          else if active == 256 && peak <= quot n 64 then deflateStored inp n
          else deflateFixedLZ77 inp n
        else let count = primPackedAt freq i
             in select freq (i+1) (if count > 0 then active+1 else active) (max peak count)
  in if dist > 0 then deflateRepeat inp n dist
     else if hasLongMatches inp n then deflateFixedLZ77 inp n
     else select (histogram 0 (replicate 256 0)) 0 0 0

deflateFixedLZ77 :: [Word8] -> Int -> [Word8]
deflateFixedLZ77 inp nLen =
  let lbTbl = packInts lenBaseTbl
      leTbl = packInts lenExtraTbl
      dbTbl = packInts distBaseTbl
      deTbl = packInts distExtraTbl
      ht0 = replicate 4096 (-1)
      -- BFINAL=1, BTYPE=01 (fixed Huffman) => 3 bits = 0b011 = 3
      bw0 = writeBits 3 3 (BitWr 0 0 [])
      emitLit b bw =
        let (c, l) = fixedLitCode b
        in writeBits c l bw
      go i ht bw =
        if i >= nLen then
          let (eobC, eobL) = fixedLitCode 256
          in finishBits (writeBits eobC eobL bw)
        else if i + 3 <= nLen then
          let h = hash3 inp i
              prev = primPackedAt ht h
              ht1 = primListPoke ht h i
              dist = i - prev
          in if prev >= 0 && dist > 0 && dist <= 32768 then
               let ml = matchLen inp nLen prev i
               in if ml >= 3 then
                    let (lSym, lExt, lVal) = findLenCode lbTbl leTbl ml
                        (lc, ll) = fixedLitCode lSym
                        (dSym, dExt, dVal) = findDistCode dbTbl deTbl dist
                        bw1 = writeBits lc ll bw
                        bw2 = if lExt > 0 then writeBits lVal lExt bw1 else bw1
                        bw3 = writeBits (revBits dSym 5) 5 bw2
                        bw4 = if dExt > 0 then writeBits dVal dExt bw3 else bw3
                        -- Index intermediate positions for better compression
                        upd j lim t =
                          if j >= lim || j + 3 > nLen then t
                          else upd (j + 1) lim (primListPoke t (hash3 inp j) j)
                        ht2 = upd (i + 1) (i + ml) ht1
                    in go (i + ml) ht2 bw4
                  else go (i + 1) ht1 (emitLit (inputByte inp i) bw)
             else go (i + 1) ht1 (emitLit (inputByte inp i) bw)
        else go (i + 1) ht (emitLit (inputByte inp i) bw)
  in go 0 ht0 bw0

deflate :: [Word8] -> [Word8]
deflate bs =
  let span = abs (primListSpan bs)
      nLen = if span == 0 then length bs else span
      pack _ [] a = a
      pack i (x:xs) a = pack (i+1) xs (primListPoke a i x)
      inp = if span /= 0 || nLen == 0 then bs else pack 0 bs (primListAlloc nLen)
  in if nLen == 0 then deflateStored inp 0
     else
       let comp = if nLen >= 4096 then deflateAdaptive inp nLen else deflateFixedLZ77 inp nLen
           storedSize = nLen + 5 * quot (nLen+65534) 65535
       in if length comp <= storedSize then comp else deflateStored inp nLen

-- =========================================================================
-- RFC 1950 Zlib Wrapper
-- =========================================================================

putBE32 :: Word32 -> [Word8]
putBE32 w =
  let v = fromIntegral w :: Int
  in [ fromIntegral (andI (shrI v 24) 255)
     , fromIntegral (andI (shrI v 16) 255)
     , fromIntegral (andI (shrI v 8) 255)
     , fromIntegral (andI v 255)
     ]

putLE32 :: Word32 -> [Word8]
putLE32 w =
  let v = fromIntegral w :: Int
  in [ fromIntegral (andI v 255)
     , fromIntegral (andI (shrI v 8) 255)
     , fromIntegral (andI (shrI v 16) 255)
     , fromIntegral (andI (shrI v 24) 255)
     ]

getBE32 :: [Int] -> Int -> Word32
getBE32 inp off =
  fromIntegral
    (orI (orI (shlI (primPackedAt inp off) 24) (shlI (primPackedAt inp (off + 1)) 16))
         (orI (shlI (primPackedAt inp (off + 2)) 8) (primPackedAt inp (off + 3))))

getLE32 :: [Int] -> Int -> Word32
getLE32 inp off =
  fromIntegral
    (orI (orI (primPackedAt inp off) (shlI (primPackedAt inp (off + 1)) 8))
         (orI (shlI (primPackedAt inp (off + 2)) 16) (shlI (primPackedAt inp (off + 3)) 24)))

compressZlib :: [Word8] -> [Word8]
compressZlib bs =
  let hdr = [120, 156] :: [Word8]  -- CMF=0x78 (deflate, 32K window), FLG=0x9C (check bits valid)
      body = deflate bs
      chk = putBE32 (adler32 bs)
  in hdr ++ body ++ chk

decompressZlib :: [Word8] -> Either String [Word8]
decompressZlib bs =
  let (inp, nLen) = toPackedIntBytes bs
  in if nLen < 6 then Left "Zlib: input too short"
     else
       let cmf = primPackedAt inp 0
           flg = primPackedAt inp 1
       in if andI cmf 15 /= 8 then Left "Zlib: unsupported compression method"
          else if rem (cmf * 256 + flg) 31 /= 0 then Left "Zlib: invalid header check"
          else if andI flg 32 /= 0 then Left "Zlib: preset dictionary not supported"
          else do
            (out, endPos) <- inflateRawAt inp nLen 2
            if endPos + 4 > nLen then Left "Zlib: missing Adler-32 trailer"
            else
              let expect = getBE32 inp endPos
                  actual = adler32 out
              in if actual /= expect then Left "Zlib: Adler-32 checksum mismatch"
                 else Right out

compressZlibStr :: String -> [Word8]
compressZlibStr s = compressZlib (strToBytes s)

decompressZlibStr :: [Word8] -> Either String String
decompressZlibStr bs =
  case decompressZlib bs of
    Left err  -> Left err
    Right out -> Right (bytesToStr out)

-- =========================================================================
-- RFC 1952 Gzip Wrapper
-- =========================================================================

compressGzip :: [Word8] -> [Word8]
compressGzip bs =
  let hdr = [31, 139, 8, 0, 0, 0, 0, 0, 0, 255] :: [Word8]
      body = deflate bs
      crc = putLE32 (crc32 bs)
      isz = putLE32 (fromIntegral (andI (length bs) 4294967295))
  in hdr ++ body ++ crc ++ isz

skipZeroTerm :: [Int] -> Int -> Int -> Either String Int
skipZeroTerm inp nLen i =
  if i >= nLen then Left "Gzip: truncated header string"
  else if primPackedAt inp i == 0 then Right (i + 1)
  else skipZeroTerm inp nLen (i + 1)

decompressGzip :: [Word8] -> Either String [Word8]
decompressGzip bs =
  let (inp, nLen) = toPackedIntBytes bs
  in if nLen < 18 then Left "Gzip: input too short"
     else if primPackedAt inp 0 /= 31 || primPackedAt inp 1 /= 139 || primPackedAt inp 2 /= 8
          then Left "Gzip: invalid magic header"
     else do
       let flg = primPackedAt inp 3
       p1 <- if andI flg 4 /= 0 then
               if 12 > nLen then Left "Gzip: truncated FEXTRA"
               else
                 let xlen = orI (primPackedAt inp 10) (shlI (primPackedAt inp 11) 8)
                 in if 12 + xlen > nLen then Left "Gzip: truncated FEXTRA payload"
                    else Right (12 + xlen)
             else Right 10
       p2 <- if andI flg 8 /= 0 then skipZeroTerm inp nLen p1 else Right p1
       p3 <- if andI flg 16 /= 0 then skipZeroTerm inp nLen p2 else Right p2
       p4 <- if andI flg 2 /= 0 then
               if p3 + 2 > nLen then Left "Gzip: truncated FHCRC" else Right (p3 + 2)
             else Right p3
       (out, endPos) <- inflateRawAt inp nLen p4
       if endPos + 8 > nLen then Left "Gzip: missing CRC32/ISIZE trailer"
       else
         let expectCrc = getLE32 inp endPos
             expectLen = getLE32 inp (endPos + 4)
             actualCrc = crc32 out
             actualLen = fromIntegral (andI (length out) 4294967295) :: Word32
         in if actualCrc /= expectCrc then Left "Gzip: CRC-32 mismatch"
            else if actualLen /= expectLen then Left "Gzip: ISIZE mismatch"
            else Right out

compressGzipStr :: String -> [Word8]
compressGzipStr s = compressGzip (strToBytes s)

decompressGzipStr :: [Word8] -> Either String String
decompressGzipStr bs =
  case decompressGzip bs of
    Left err  -> Left err
    Right out -> Right (bytesToStr out)
