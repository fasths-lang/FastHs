module Main where
import Graphics.Statistics
import Data.Maybe (isNothing,fromJust)

check :: Bool -> IO ()
check ok = if ok then printInt 1 else panic "statistical plot regression"

main :: IO ()
main = withRegion 16777216 $ do
  let plot = svg 700 360 "统计 <A> & B" "x" "y"
      xs = [1,2,2,4]
  check (isNothing (plot []) && isNothing (plot [Points "x" [(1,0/0)]]) &&
         isNothing (plot [Bars "x" [(1,0,2)]]) && isNothing (plot [Lines "x" [(0,0)]]))
  check (isNothing (svg 1 1 "s" "x" "y" [Points "s" [(0,1)]]) &&
         isNothing (plot [Points (strFromChars [chr 0]) [(0,0)]]) &&
         isNothing (density "a" 1 xs [2,1]) && isNothing (hist "a" False 2 0 1 xs))
  case fromJust (ecdf "a" xs) of
    Steps _ ps -> check (ps == [(1,0),(1,0.25),(2,0.75),(4,1)])
    _ -> panic "ecdf"
  case fromJust (hist "a" True 2 0 4 xs) of
    Bars _ bars -> check (bars == [(0,2,0.375),(2,4,0.125)])
    _ -> panic "hist"
  check (strLen (fromJust (plot [Points "x" [(0,0)]])) > 500 &&
         strLen (fromJust (plot [fromJust (regression "f" xs xs)])) > 500 &&
         strLen (fromJust (plot [fromJust (qqnorm "p" xs),fromJust (boxplot "b" 1 xs)])) > 500)
