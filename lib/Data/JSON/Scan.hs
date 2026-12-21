-- Structural scanning is independent of grammar validation. Carry both
-- string and escape state between chunks, even if a chunk is one byte.
module Data.JSON.Scan (ScanState(..), initialState, structuralMask, stringEnd) where

import Data.ByteScan (mask32, trailingZeros)

data ScanState = ScanState Bool Bool

initialState :: ScanState
initialState = ScanState False False

-- Return up to 32 bits for {}[],: outside strings, starting at offset i.
-- Bit 0 describes s[i]. Feed the returned state to the next block.
structuralMask :: Str -> Int -> ScanState -> (Int, ScanState)
structuralMask s i state@(ScanState inside escaped) =
  let n = strLen s
      partial j q e acc =
        if j >= n then (acc, ScanState q e)
        else let c = strAt s j
                 punct = c == '{' || c == '}' || c == '[' || c == ']' || c == ',' || c == ':'
                 next = if not q && punct then orI acc (shlI 1 (j - i)) else acc
             in if e then partial (j + 1) q False next
                else if c == '"' then partial (j + 1) (not q) False next
                else partial (j + 1) q (q && c == '\\') next
      scan marks slashes q skip keep =
        if marks == 0 then (keep, ScanState q (skip == 32))
        else let k = trailingZeros marks
                 rest = andI marks (marks - 1)
             in if k == skip then scan rest slashes q (-1) keep
                else if andI slashes (shlI 1 k) /= 0
                     then scan rest slashes q (if q then k + 1 else -1) keep
                     else scan rest slashes (not q) (-1) (xorI keep (shlI (-1) k))
  in if i < 0 || i >= n then (0, state)
     else if n - i < 32 then partial i inside escaped 0
     else
       let m c = mask32 s i (ord c) 255
           punctuation = orI (orI (m '[') (m ']')) (orI (orI (m '{') (m '}')) (orI (m ':') (m ',')))
           slashes = m '\\'
           (keep, next) = scan (orI (m '"') slashes) slashes inside
                               (if escaped then 0 else -1) (if inside then 0 else -1)
       in (andI punctuation keep, next)

-- Find the first quote, backslash, or unescaped control byte. Aeson
-- decodes a span of ordinary UTF-8 in one operation.
stringEnd :: Str -> Int -> Int
stringEnd s start =
  let n = strLen s
      go i =
        if n - i >= 32 then
          let hits = orI (mask32 s i 0 224) (orI (mask32 s i 34 255) (mask32 s i 92 255))
          in if hits == 0 then go (i + 32) else i + trailingZeros hits
        else if i >= n then n
        else let c = strAt s i
             in if c == '"' || c == '\\' || ord c < 32 then i else go (i + 1)
  in go start
