module Main where
import Data.Sized
import qualified Data.Media.Sized as M

data Format = Pixels | Samples

data Frame (f :: Format) (n :: Nat) where
  Image :: M.RGBA n -> Frame Pixels n
  Audio :: M.PCM16 n -> Frame Samples n

decode :: foreach (f :: Format) -> foreach (n :: Size) -> Str -> Maybe (Frame f n)
decode Pixels n raw = case M.rgba n raw of
  Just p -> Just (Image p)
  Nothing -> Nothing
decode Samples n raw = case M.pcm16 n raw of
  Just p -> Just (Audio p)
  Nothing -> Nothing

imageBytes :: Frame Pixels n -> Int
imageBytes (Image p) = strLen (M.rgbaBytes p)

audioBytes :: Frame Samples n -> Int
audioBytes (Audio p) = strLen (M.pcmBytes p)

describe :: (some (f :: Format) | some (n :: Size) | Frame f n) -> IO ()
describe (Pack f (Pack n frame)) =
  case f of
    Pixels -> printInt (imageBytes frame)
    Samples -> printInt (audioBytes frame)

showFrame :: Format -> Size -> Str -> IO ()
showFrame f n raw = case decode f n raw of
  Just frame -> describe (Pack f (Pack n frame))
  Nothing -> putStrLn "wrong byte count"

main :: IO ()
main = withRegion 65536 $ do
  showFrame Pixels 2 "12345678"
  showFrame Samples 2 "1234"
  showFrame Samples 2 "123"
