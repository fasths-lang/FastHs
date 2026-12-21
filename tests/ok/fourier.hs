module Main where
import Numeric.Fourier
import qualified Numeric.Signal as S
import Numeric.Filter
import Data.Complex
import Data.Maybe (isNothing)

check :: Bool -> IO ()
check b = if b then printInt 1 else panic "spectrum check"

get :: Maybe a -> a
get (Just x) = x
get _ = panic "missing transform"

main :: IO ()
main = withRegion 67108864 $ do
  let test n =
        let x = map (\i -> sin (fromIntegral i) :+ cos (fromIntegral (2*i))) [0..n-1]
            y = get (fft x)
            dft k = sum (zipWith (\z i -> z*cis (-2*pi*fromIntegral (i*k)/fromIntegral n)) x [0..n-1])
            close a b = magnitude (a-b) < 1.0e-9
        in all (\k -> close (y !! k) (dft k)) [0..n-1] && and (zipWith close x (get (ifft y)))
  check (all test [1,2,3,5,6,8,13,17,31] && isNothing (fft []))
  let a = [[1 :+ 0,2 :+ 1,0 :+ 1],[2 :+ 0,1 :+ 0,3 :+ 0]]
  check (all (\x -> magnitude x < 1.0e-12) (zipWith (-) (concat a) (concat (get (fft2 a >>= ifft2)))) &&
         isNothing (fft2 [[],[1 :+ 1]]))
  let x = [1,2,3,4,5]
      y = [2,1,2]
  check (sum (map abs (zipWith (-) (convolve x y) (S.convolve x y))) < 1.0e-11 &&
         abs (sum (get (powerSpectrum x))-11) < 1.0e-11 &&
         length (get (stft (S.hann 3) 2 x)) == 2 && isNothing (stft [] 1 x))
  let l = get (lowpass 0.125)
      h = get (highpass 0.125)
      (out,next) = get (run l x)
  check (out ++ fst (get (run next y)) == fst (get (run l (x ++ y))) &&
         abs (magnitude (get (response l 0.125))-sqrt 0.5) < 1.0e-12 &&
         magnitude (get (response h 0)) < 1.0e-14)
  check (fir [1,1] x == Just [1,3,5,7,9] && isNothing (design [] [1]) &&
         isNothing (design [1] [0,1]) && isNothing (highpass 0.5))
