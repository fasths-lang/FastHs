module Foreign.Marshal.Error
  ( throwIf
  , throwIf_
  , throwIfNeg
  , throwIfNeg_
  , throwIfNull
  , void
  ) where

import FastPrelude
import Foreign.Ptr

throwIf :: (a -> Bool) -> (a -> String) -> IO a -> IO a
throwIf p msg act = do
  res <- act
  if p res then ioError (userError (msg res)) else return res

throwIf_ :: (a -> Bool) -> (a -> String) -> IO a -> IO ()
throwIf_ p msg act = void (throwIf p msg act)

throwIfNeg :: (Ord a, Num a) => (a -> String) -> IO a -> IO a
throwIfNeg = throwIf (< 0)

throwIfNeg_ :: (Ord a, Num a) => (a -> String) -> IO a -> IO ()
throwIfNeg_ = throwIf_ (< 0)

throwIfNull :: String -> IO (Ptr a) -> IO (Ptr a)
throwIfNull msg = throwIf (== nullPtr) (\_ -> msg)
