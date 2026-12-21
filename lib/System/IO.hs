module System.IO
  ( IO
  , FilePath
  , Handle
  , stdin
  , stdout
  , stderr
  , withFile
  , openFile
  , IOMode(..)
  , hClose
  , readFile
  , writeFile
  , appendFile
  , hFileSize
  , hIsEOF
  , isEOF
  , BufferMode(..)
  , hSetBuffering
  , hGetBuffering
  , hFlush
  , HandlePosn
  , hGetPosn
  , hSetPosn
  , hSeek
  , SeekMode(..)
  , hTell
  , hIsOpen
  , hIsClosed
  , hIsReadable
  , hIsWritable
  , hIsSeekable
  , hWaitForInput
  , hReady
  , hGetChar
  , hGetLine
  , hGetLineStr
  , hLookAhead
  , hGetContents
  , hGetContentsStr
  , hPutChar
  , hPutStr
  , hPutStrLn
  , hPrint
  , interact
  , putChar
  , putStr
  , putStrLn
  , print
  , getChar
  , getLine
  , getContents
  , readIO
  , readLn
  , ePutStr
  , ePutStrLn
  , hPutInt
  , openOut
  , fileExists
  ) where

import FastPrelude
import System.IO.Error

type Handle = Int

data IOMode = ReadMode | WriteMode | AppendMode | ReadWriteMode
  deriving (Eq, Ord, Enum, Bounded, Show, Read)

data BufferMode = NoBuffering | LineBuffering | BlockBuffering (Maybe Int)
  deriving (Eq, Ord, Show, Read)

data SeekMode = AbsoluteSeek | RelativeSeek | SeekFromEnd
  deriving (Eq, Ord, Enum, Bounded, Show, Read)

data HandlePosn = HandlePosn Handle Integer
  deriving (Eq)

instance Show HandlePosn where
  showsPrec _ (HandlePosn h p) =
    showString "{handle: " . shows h . showString "} at position " . shows p

stdin :: Handle
stdin = 0

stdout :: Handle
stdout = 1

stderr :: Handle
stderr = 2

errnoKind :: Int -> IOErrorType
errnoKind e
  | e == 2  = doesNotExistErrorType      -- ENOENT
  | e == 17 = alreadyExistsErrorType     -- EEXIST
  | e == 13 || e == 1 = permissionErrorType -- EACCES / EPERM
  | e == 28 = fullErrorType              -- ENOSPC
  | e == 26 = alreadyInUseErrorType      -- ETXTBSY
  | otherwise = illegalOperationErrorType

openFile :: FilePath -> IOMode -> IO Handle
openFile fp mode = do
  let m = fromEnum mode
      pStr = strFromChars fp
  fd <- IO (\w -> primOpenMode pStr m w)
  if fd < 0 then do
    e <- IO (\w -> primGetErrno w)
    ioError (IOError (errnoKind e) "openFile" "cannot open file" Nothing (Just pStr))
  else return fd

withFile :: FilePath -> IOMode -> (Handle -> IO r) -> IO r
withFile fp mode act = do
  h <- openFile fp mode
  res <- catchIOError (act h) (\e -> do { hClose h; ioError e })
  hClose h
  return res

appendFile :: FilePath -> String -> IO ()
appendFile fp s = withFile fp AppendMode (\h -> hPutStr h s)

hFlush :: Handle -> IO ()
hFlush h = IO (\w -> primHFlush h w)

hFileSize :: Handle -> IO Integer
hFileSize h = do
  sz <- IO (\w -> primHFileSize h w)
  if sz < 0 then ioError (IOError illegalOperationErrorType "hFileSize" "not seekable" (Just h) Nothing)
  else return (fromInt sz)

hIsEOF :: Handle -> IO Bool
hIsEOF h = IO (\w -> primHIsEOF h w)

isEOF :: IO Bool
isEOF = hIsEOF stdin

hSetBuffering :: Handle -> BufferMode -> IO ()
hSetBuffering h NoBuffering = IO (\w -> primHSetBuf h 0 0 w)
hSetBuffering h LineBuffering = IO (\w -> primHSetBuf h 1 0 w)
hSetBuffering h (BlockBuffering Nothing) = IO (\w -> primHSetBuf h 2 0 w)
hSetBuffering h (BlockBuffering (Just n)) = IO (\w -> primHSetBuf h 2 n w)

hGetBuffering :: Handle -> IO BufferMode
hGetBuffering h = do
  m <- IO (\w -> primHGetBuf h w)
  return (if m == 0 then NoBuffering else if m == 1 then LineBuffering else BlockBuffering Nothing)

hSeek :: Handle -> SeekMode -> Integer -> IO ()
hSeek h mode off = do
  r <- IO (\w -> primHSeek h (fromEnum mode) (integerToInt off) w)
  if r < 0 then ioError (IOError illegalOperationErrorType "hSeek" "seek failed" (Just h) Nothing)
  else return ()

hTell :: Handle -> IO Integer
hTell h = do
  p <- IO (\w -> primHTell h w)
  if p < 0 then ioError (IOError illegalOperationErrorType "hTell" "not seekable" (Just h) Nothing)
  else return (fromInt p)

hGetPosn :: Handle -> IO HandlePosn
hGetPosn h = fmap (HandlePosn h) (hTell h)

hSetPosn :: HandlePosn -> IO ()
hSetPosn (HandlePosn h p) = hSeek h AbsoluteSeek p

hIsOpen :: Handle -> IO Bool
hIsOpen h = IO (\w -> primHIsOpen h w)

hIsClosed :: Handle -> IO Bool
hIsClosed h = fmap not (hIsOpen h)

hIsReadable :: Handle -> IO Bool
hIsReadable h = IO (\w -> primHIsReadable h w)

hIsWritable :: Handle -> IO Bool
hIsWritable h = IO (\w -> primHIsWritable h w)

hIsSeekable :: Handle -> IO Bool
hIsSeekable h = IO (\w -> primHIsSeekable h w)

hWaitForInput :: Handle -> Int -> IO Bool
hWaitForInput h _ = fmap not (hIsEOF h)

hReady :: Handle -> IO Bool
hReady h = hWaitForInput h 0

hGetChar :: Handle -> IO Char
hGetChar h = do
  c <- IO (\w -> primHGetChar h w)
  if c == -1 then ioError (IOError eofErrorType "hGetChar" "end of file" (Just h) Nothing)
  else if c < 0 then ioError (IOError illegalOperationErrorType "hGetChar" "read error" (Just h) Nothing)
  else return (chr c)

hLookAhead :: Handle -> IO Char
hLookAhead h = do
  c <- IO (\w -> primHLookAhead h w)
  if c == -1 then ioError (IOError eofErrorType "hLookAhead" "end of file" (Just h) Nothing)
  else if c < 0 then ioError (IOError illegalOperationErrorType "hLookAhead" "read error" (Just h) Nothing)
  else return (chr c)

hGetLine :: Handle -> IO String
hGetLine h = fmap strToChars (hGetLineStr h)

-- Byte-preserving variants for parsers and output pipelines. The Str belongs
-- to the caller's region, so subsequent reads can freely refill the handle.
hGetLineStr :: Handle -> IO Str
hGetLineStr h = do
  s <- IO (\w -> primHGetLine h w)
  if strLen s < 0 then ioError (IOError eofErrorType "hGetLine" "end of file" (Just h) Nothing)
  else return s

hGetContents :: Handle -> IO String
hGetContents h = fmap strToChars (hGetContentsStr h)

hGetContentsStr :: Handle -> IO Str
hGetContentsStr h = IO (\w -> primHGetContents h w)

hPutChar :: Handle -> Char -> IO ()
hPutChar h c = IO (\w -> primPutChar h c w)

hPrint :: Show a => Handle -> a -> IO ()
hPrint h x = hPutStrLn h (show x)

getChar :: IO Char
getChar = hGetChar stdin

getLine :: IO String
getLine = hGetLine stdin

getContents :: IO String
getContents = hGetContents stdin

interact :: (String -> String) -> IO ()
interact f = do
  s <- getContents
  putStr (f s)

readIO :: Read a => String -> IO a
readIO s =
  case [x | (x, t) <- reads s, null (dropWhile isSpace t)] of
    [x] -> return x
    []  -> ioError (userError "Prelude.readIO: no parse")
    _   -> ioError (userError "Prelude.readIO: ambiguous parse")

readLn :: Read a => IO a
readLn = getLine >>= readIO
