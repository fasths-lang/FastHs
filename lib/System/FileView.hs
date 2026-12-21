-- A regular file borrowed until the end of the current region. Keep the
-- input stable while borrowed. Concurrent truncation of a mapped file can
-- cause a bus error. Use readFile when a private snapshot is required.
module System.FileView
  ( readFileView, readWindow, parWindowSum, foldFileBatches, foldWindows, parWindowBatches ) where

primFileView :: Str -> World -> Str
primFileView = _primitive "fast.fileView"

-- Nothing means open, size check, mapping or read failed.
readFileView :: Str -> IO (Maybe Str)
readFileView path = do
  s <- IO (\w -> primFileView path w)
  return (if strLen s < 0 then Nothing else Just s)

primFileWindow :: Str -> World -> Str
primFileWindow = _primitive "fast.fileWindow"

-- Materialize one slice in the current region. Non-mapped data may be
-- borrowed directly. Pass a bounded slice and scope each window separately.
readWindow :: Str -> IO Str
readWindow s = IO (\w -> primFileWindow s w)

-- Sum the results of a read-only callback over the slices and their
-- zero-based indices. On mapped inputs, each worker reuses private scratch
-- for windows of at most 60 KiB. Larger slices use the original view.
parWindowSum :: Int -> (Str -> Int -> Int) -> [Str] -> Int
parWindowSum = _primitive "fast.parWindowSum"

-- Each batch owns its mappings, descriptors and copies. A failed view
-- retains its position as Nothing. The first index is global, starting at 0.
-- The byte budget includes small-file copies and callback allocations.
foldFileBatches :: Int -> Int -> (Int -> Int -> [Maybe Str] -> IO Int) -> Int -> [Str] -> IO Int
foldFileBatches bytes batch consume initial paths =
  let go _ acc [] = return acc
      go i acc rest = do
        value <- withRegion bytes $ do
          views <- mapM readFileView (take batch rest)
          consume acc i views
        go (i + batch) value (drop batch rest)
  in if batch <= 0 then panic "foldFileBatches: non-positive batch"
     else go 0 initial paths

-- A serial parser can pass state across windows, including split records.
-- The non-allocating callback receives its accumulator, a borrowed window
-- and its byte offset. Its scratch region is exactly the size of the window.
foldWindows :: Int -> (Int -> Str -> Int -> Int) -> Int -> Str -> IO Int
foldWindows width consume initial s =
  let n = strLen s
      go i acc =
        if i == n then return acc
        else do
          let k = min width (n-i)
          value <- withRegion k $ do
            window <- readWindow (strSlice s i k)
            return (consume acc window i)
          go (i+k) value
  in if width <= 0 then panic "foldWindows: non-positive width" else go 0 initial

-- Independent windows only. Workers overlap positioned reads with parsing
-- of other windows. Each batch joins before the slice table is reclaimed.
parWindowBatches :: Int -> Int -> Int -> (Str -> Int -> Int) -> Str -> IO Int
parWindowBatches workers width batch consume s =
  let n = strLen s
      blocks = if n == 0 then 0 else 1 + quot (n-1) width
      slices first count =
        let go i buf =
              if i == count then buf
              else let off = (first+i)*width
                       item = strSlice s off (min width (n-off))
                   in go (i+1) (primListPoke buf i item)
        in go 0 (primListAlloc count)
      loop first acc =
        if first == blocks then return acc
        else do
          let k = min batch (blocks-first)
          value <- withRegion (32*k+64) $
            return (parWindowSum workers (\t j -> consume t ((first+j)*width)) (slices first k))
          loop (first+k) (acc+value)
  in if width <= 0 || batch <= 0 || batch > quot (maxBound-64) 32
     then panic "parWindowBatches: invalid dimensions"
     else if workers < 1 || workers > 64 then panic "parallel: workers must be in 1..64"
     else loop 0 0
