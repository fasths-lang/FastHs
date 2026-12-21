module KernelTV where
import qualified KernelDecls as D

baseCall :: Int -> Str -> Str
baseCall mode src = D.compactBase64 mode src

mediaCall :: Int -> Str -> Str -> Str
mediaCall i src dst = D.mediaBytes i src dst

intoCall :: Int -> Str -> Str -> Str -> IO Int
intoCall i dst a b = IO (\w -> D.mediaInto i dst a b w)

jacobiCall :: Int -> Int -> Int -> Int -> Str -> Str
jacobiCall m n tol limit a = D.jacobiBytes m n tol limit a

schurCall :: Int -> Int -> Int -> Int -> Str -> Str
schurCall mode n tol limit a = D.schurBytes mode n tol limit a

sparseCall :: Int -> Int -> Int -> Int -> [Int] -> [Int] -> [Double] -> [Double] -> [Double]
sparseCall mode n tol limit p q v b = D.sparseKernel mode n tol limit p q v b

matrixCall :: Int -> Int -> Int -> Int -> Str -> Str -> Str
matrixCall mode m k n a b = D.productBytes mode m k n a b

columnsCall :: Str -> Str -> Str -> Str
columnsCall plan sample input = D.columnScan plan sample input

main :: IO ()
main = withRegion 65536 $ do
  i <- readInt
  args <- getArgs
  let a = head args
      b = head (tail args)
      c = head (tail (tail args))
  printInt (strLen (baseCall i a))
  printInt (strLen (mediaCall i a b))
  status <- intoCall i (primStrAlloc (strLen a)) a b
  printInt status
  printInt (strLen (jacobiCall i i i i a))
  printInt (strLen (schurCall i i i i a))
  printInt (length (sparseCall i i i i [i] [i] [1.0] [2.0]))
  printInt (strLen (matrixCall i i i i a b))
  printInt (strLen (columnsCall a b c))
