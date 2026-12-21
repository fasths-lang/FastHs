module Main where
import Foreign

-- All pointers are borrowed for this synchronous call. The context is
-- opaque. Stop on the first nonzero callback status and return it unchanged.
type Visitor = Int -> Ptr Int -> Int
foreign import ccall "dynamic" invoke :: FunPtr Visitor -> Int -> Ptr Int -> IO Int

visit :: Ptr Int -> Int -> FunPtr Visitor -> Ptr Int -> IO Int
visit p n f ctx =
  if n < 0 || n > 1152921504606846975 || f == nullFunPtr || (p == nullPtr && n > 0)
    then return (-1)
    else let go i = if i == n then return 0 else do
               x <- peekElemOff p i
               status <- invoke f (3*x+1) ctx
               if status == 0 then go (i+1) else return status
         in go 0

foreign export ccall "fhs_visit64" visit :: Ptr Int -> Int -> FunPtr Visitor -> Ptr Int -> IO Int

main :: IO ()
main = return ()
