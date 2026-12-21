module BufferedIO where

import Prelude
import qualified FastPrelude as FP
import System.IO
import System.IO.Error

main :: IO ()
main = withRegion 16777216 $ do
  tmp <- FP.getEnv "TMPDIR"
  let path = (case tmp of { Just d -> FP.strToChars d; Nothing -> "/tmp" }) ++ "/fasths_buffered.txt"
  withFile path WriteMode $ \h -> hPutStr h "ab\r\n\n中λ\n0123456789\nother\nend"
  withFile path ReadWriteMode $ \h -> do
    hSetBuffering h (BlockBuffering (Just 3))
    c <- hLookAhead h
    p <- hTell h
    a <- hGetLine h
    b <- hGetLine h
    x <- hGetChar h
    y <- hGetChar h
    z <- hGetLine h
    start <- hTell h
    n <- hFileSize h
    line <- hGetLine h
    d <- hLookAhead h
    hPutChar h 'O'
    after <- hTell h
    e <- hGetChar h
    hSeek h RelativeSeek (-2)
    changed <- hGetLine h
    lastLine <- hGetLine h
    eof <- hIsEOF h
    err <- tryIOError (hGetLine h)
    print (c, p, a, b, x == '中', y == 'λ', z)
    print (start, n, line, d, after, e, changed, lastLine, eof)
    print (case err of { Left ex -> isEOFError ex; Right _ -> False })
    hSeek h AbsoluteSeek start
    hSetBuffering h (BlockBuffering Nothing)
    _ <- hGetChar h
    hSetBuffering h NoBuffering
    f <- hLookAhead h
    p2 <- hTell h
    hSetBuffering h LineBuffering
    g <- hGetChar h
    hSeek h RelativeSeek 3
    _ <- hLookAhead h
    rest <- hGetContents h
    print (f, p2, g, rest)
  withFile path ReadMode $ \h -> do
    _ <- hGetChar h
    _ <- tryIOError (hSeek h RelativeSeek (-20))
    c <- hGetChar h
    hSetBuffering h NoBuffering
    d <- hLookAhead h
    e <- hGetLine h
    print (c, d, e)
  withFile path ReadMode $ \h -> do
    hSetBuffering h (BlockBuffering (Just 2))
    a <- hGetLineStr h
    b <- hGetLineStr h
    c <- hGetLineStr h
    rest <- hGetContentsStr h
    err <- tryIOError (hGetLineStr h)
    print (FP.strEq a "ab", FP.strNull b, FP.strEq c "中λ",
           FP.strEq rest "0123456789\nOther\nend",
           case err of { Left ex -> isEOFError ex; Right _ -> False })
