module Main where
import Control.Concurrent

foreign import ccall "opaque_call" opaque :: Int -> IO Int

helper :: Int -> IO Int
helper i = if i < 0 then helper (i + 1) else opaque i

main :: IO ()
main = withRegion 65536 $
  withChannel (\_ -> helper 2 >> return ()) (\_ -> return ())
