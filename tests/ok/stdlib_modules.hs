module StdlibModulesTest where
import Data.Maybe
import Data.Either
import Data.List
import Data.Char
import Data.Void
import System.Environment
import System.Exit
import System.IO

main :: IO ()
main = withRegion (1024 * 1024) $ do
  -- Data.Maybe
  print (isJust (Just (1 :: Int)), isNothing (Nothing :: Maybe Int), fromMaybe 9 Nothing, fromMaybe 9 (Just 3))
  print (catMaybes [Just (1 :: Int), Nothing, Just 4])
  print (mapMaybe (\x -> if even x then Just (x * 10) else Nothing) [1..5 :: Int])

  -- Data.Either
  let es = [Left "a", Right (1 :: Int), Left "b", Right 2]
  print (lefts es, rights es, partitionEithers es, fromRight 0 (Left "x" :: Either Str Int))

  -- Data.List
  print (sort [5, 1, 4, 2, 3, 2 :: Int])
  print (group [1, 1, 2, 3, 3, 3, 1 :: Int])
  print (nub [3, 1, 2, 1, 3, 4 :: Int])
  print (intersperse 0 [1, 2, 3 :: Int])
  print (intercalate [0] [[1, 2], [3], [4, 5 :: Int]])
  print (transpose [[1, 2, 3], [4, 5, 6 :: Int]])
  print (subsequences [1, 2, 3 :: Int])
  print (length (permutations [1, 2, 3, 4 :: Int]))
  print (partition even [1..6 :: Int])
  print (find (> 3) [1, 2, 4, 5 :: Int], elemIndex 4 [1, 2, 4, 5 :: Int])
  print (isPrefixOf [1, 2] [1, 2, 3 :: Int], isSuffixOf [2, 3] [1, 2, 3 :: Int], isInfixOf [2, 3] [1, 2, 3, 4 :: Int])
  print ([1, 2, 3, 4 :: Int] \\ [2, 4], union [1, 2] [2, 3 :: Int], intersect [1, 2, 3] [2, 3, 4 :: Int])
  print (unfoldr (\n -> if n == 0 then Nothing else Just (n, n - 1)) (4 :: Int))
  print (mapAccumL (\s x -> (s + x, s + x)) (0 :: Int) [1, 2, 3, 4])

  -- Data.Char
  putStrLn (strFromChars (map toUpper (strToChars "abC1!")))
  putStrLn (strFromChars (map toLower (strToChars "XyZ9?")))
  print (isHexDigit 'f', isOctDigit '7', isOctDigit '8', digitToInt 'e', intToDigit 15)

  -- Data.Void
  print (vacuous (Nothing :: Maybe Void) :: Maybe Int)

  -- System.Environment & System.IO & System.Exit (type/value check)
  mEnv <- lookupEnv "FASTHS_TEST_ENV"
  print mEnv
  mTmp <- lookupEnv "TMPDIR"
  let dir = fromMaybe "/tmp" mTmp
      fp  = strFromChars (dir ++ "/fasths_stdlib_io_test.txt")
  writeFile fp "hello_io"
  txt <- readFile fp
  putStrLn txt
  print (ExitSuccess, ExitFailure 2)
  hFlush stdout
