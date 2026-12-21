module Data.Text.Lazy.IO
  ( readFile
  , writeFile
  , putStr
  , putStrLn
  ) where
import FastPrelude hiding (readFile, writeFile, putStr, putStrLn)
import qualified FastPrelude as FP
import qualified Data.Text.Lazy as TL

readFile :: FilePath -> IO TL.Text
readFile fp = fmap TL.fromStr (FP.readFile (strFromChars fp))

writeFile :: FilePath -> TL.Text -> IO ()
writeFile fp t = FP.writeFile (strFromChars fp) (TL.toStrLText t)

putStr :: TL.Text -> IO ()
putStr t = FP.putStr (TL.toStrLText t)

putStrLn :: TL.Text -> IO ()
putStrLn t = FP.putStrLn (TL.toStrLText t)
