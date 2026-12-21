module Main where
import Foreign

foreign import ccall "abi_expect_copy" expectCopy :: Ptr Int -> Int -> IO ()
foreign import ccall "abi_copy_observations" observations :: IO Int

data Wide = Wide Int
instance Storable Wide where
  sizeOf _ = 64
  alignment _ = 64
  peek p = peek (castPtr p) >>= (return . Wide)
  poke p (Wide x) = poke (castPtr p) x

reportAlignment :: Ptr Wide -> IO ()
reportAlignment p = printInt (rem (ptrToAddr p) 64)

-- Give otherwise unconstrained allocation results a concrete element type.
report :: Ptr Int -> IO ()
report p = printInt (if p == nullPtr then 0 else 1)

valid :: IO ()
valid = do
  p <- mallocBytes 8
  poke p (42 :: Int)
  expectCopy p 8
  q <- reallocBytes p 80
  peek q >>= printInt
  pokeElemOff q 9 (99 :: Int)
  expectCopy q 8
  s <- reallocArray q 1
  peek s >>= printInt
  reallocBytes s 0 >>= report
  reallocBytes (nullPtr :: Ptr Int) 1 >>= report
  empty <- mallocBytes 0
  expectCopy empty 0
  reallocBytes empty 8 >>= report
  z <- callocArray0 3
  peekElemOff z 3 >>= printInt
  pokeElemOff z 0 (123 :: Int)
  moveArray (advancePtr z 1) z 2
  peekElemOff (advancePtr (advancePtr z 2) (-1)) 0 >>= printInt
  allocaBytesAligned 13 64 (\ptr -> do
    printInt (rem (ptrToAddr ptr) 64)
    fillBytes ptr 0 13
    fillBytes ptr 0 13
    poke ptr (25 :: Int)
    expectCopy ptr 13
    next <- reallocBytes ptr 20
    peek next >>= printInt)
  observations >>= printInt
  malloc >>= reportAlignment
  callocArray 2 >>= reportAlignment

main :: IO ()
main = withRegion 65536 $ do
  test <- readInt
  case test of
    0 -> valid
    1 -> mallocBytes (-1) >>= report
    2 -> mallocBytes maxBound >>= report
    3 -> allocaBytesAligned 4 0 report
    4 -> allocaBytesAligned 4 3 report
    5 -> allocaBytesAligned (maxBound - 8) 64 report
    6 -> mallocArray (-1) >>= report
    7 -> callocArray 2305843009213693952 >>= report
    8 -> mallocArray0 maxBound >>= report
    9 -> reallocBytes (nullPtr :: Ptr Int) (-1) >>= report
    10 -> reallocArray (nullPtr :: Ptr Int) 2305843009213693952 >>= report
    11 -> copyArray (nullPtr :: Ptr Int) nullPtr 2305843009213693952
    12 -> report (advancePtr (nullPtr :: Ptr Int) minBound)
    13 -> do
      src <- callocBytes 8
      dst <- mallocBytes 8
      copyBytes dst src 8
      -- Arm the same resize site as the four positive observations.
      expectCopy dst 7
      _ <- reallocBytes dst 8
      return ()
    14 -> withRegion 15 (mallocBytes 8 >>= report)
    15 -> withRegion 16 (mallocBytes 8 >>= report)
    16 -> moveArray (nullPtr :: Ptr Int) nullPtr 2305843009213693952
    17 -> allocaArray0 maxBound report
    18 -> allocaBytesAligned 1 (-8) report
    19 -> callocBytes (-1) >>= report
    20 -> reallocArray0 (nullPtr :: Ptr Int) maxBound >>= report
    _ -> panic "unknown probe"
