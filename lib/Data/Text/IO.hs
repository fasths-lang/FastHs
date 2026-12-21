module Data.Text.IO
  ( readFile
  , writeFile
  , putStr
  , putStrLn
  ) where
import FastPrelude hiding (readFile, writeFile, putStr, putStrLn)
import qualified FastPrelude as FP
import qualified Data.Text as T

readFile :: FilePath -> IO T.Text
readFile fp = fmap T.fromStr (FP.readFile (strFromChars fp))

writeFile :: FilePath -> T.Text -> IO ()
writeFile fp t = FP.writeFile (strFromChars fp) (T.toStrText t)

putStr :: T.Text -> IO ()
putStr t = FP.putStr (T.toStrText t)

putStrLn :: T.Text -> IO ()
putStrLn t = FP.putStrLn (T.toStrText t)
