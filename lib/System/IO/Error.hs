module System.IO.Error
  ( IOError
  , userError
  , mkIOError
  , annotateIOError
  , isAlreadyExistsError
  , isDoesNotExistError
  , isAlreadyInUseError
  , isFullError
  , isEOFError
  , isIllegalOperation
  , isPermissionError
  , isUserError
  , isAlreadyExistsErrorType
  , isDoesNotExistErrorType
  , isAlreadyInUseErrorType
  , isFullErrorType
  , isEOFErrorType
  , isIllegalOperationErrorType
  , isPermissionErrorType
  , isUserErrorType
  , ioeGetErrorType
  , ioeGetLocation
  , ioeGetErrorString
  , ioeGetHandle
  , ioeGetFileName
  , ioeSetErrorType
  , ioeSetErrorString
  , ioeSetLocation
  , ioeSetHandle
  , ioeSetFileName
  , IOErrorType
  , alreadyExistsErrorType
  , doesNotExistErrorType
  , alreadyInUseErrorType
  , fullErrorType
  , eofErrorType
  , illegalOperationErrorType
  , permissionErrorType
  , userErrorType
  , ioError
  , catchIOError
  , tryIOError
  , modifyIOError
  ) where

import FastPrelude

alreadyExistsErrorType :: IOErrorType
alreadyExistsErrorType = AlreadyExistsType

doesNotExistErrorType :: IOErrorType
doesNotExistErrorType = DoesNotExistType

alreadyInUseErrorType :: IOErrorType
alreadyInUseErrorType = AlreadyInUseType

fullErrorType :: IOErrorType
fullErrorType = FullErrorType

eofErrorType :: IOErrorType
eofErrorType = EOFErrorType

illegalOperationErrorType :: IOErrorType
illegalOperationErrorType = IllegalOperationType

permissionErrorType :: IOErrorType
permissionErrorType = PermissionErrorType

userErrorType :: IOErrorType
userErrorType = UserErrorType

mkIOError :: IOErrorType -> String -> Maybe Int -> Maybe String -> IOError
mkIOError ty loc mh mf =
  IOError ty (strFromChars loc) (strFromChars loc) mh (fmap strFromChars mf)

annotateIOError :: IOError -> String -> Maybe Int -> Maybe String -> IOError
annotateIOError (IOError ty _ msg mh0 mf0) loc mh mf =
  let mh1 = case mh of { Just _ -> mh; Nothing -> mh0 }
      mf1 = case mf of { Just s -> Just (strFromChars s); Nothing -> mf0 }
  in IOError ty (strFromChars loc) msg mh1 mf1

isAlreadyExistsErrorType :: IOErrorType -> Bool
isAlreadyExistsErrorType AlreadyExistsType = True
isAlreadyExistsErrorType _ = False

isDoesNotExistErrorType :: IOErrorType -> Bool
isDoesNotExistErrorType DoesNotExistType = True
isDoesNotExistErrorType _ = False

isAlreadyInUseErrorType :: IOErrorType -> Bool
isAlreadyInUseErrorType AlreadyInUseType = True
isAlreadyInUseErrorType _ = False

isFullErrorType :: IOErrorType -> Bool
isFullErrorType FullErrorType = True
isFullErrorType _ = False

isEOFErrorType :: IOErrorType -> Bool
isEOFErrorType EOFErrorType = True
isEOFErrorType _ = False

isIllegalOperationErrorType :: IOErrorType -> Bool
isIllegalOperationErrorType IllegalOperationType = True
isIllegalOperationErrorType _ = False

isPermissionErrorType :: IOErrorType -> Bool
isPermissionErrorType PermissionErrorType = True
isPermissionErrorType _ = False

isUserErrorType :: IOErrorType -> Bool
isUserErrorType UserErrorType = True
isUserErrorType _ = False

ioeGetErrorType :: IOError -> IOErrorType
ioeGetErrorType (IOError t _ _ _ _) = t

ioeGetLocation :: IOError -> String
ioeGetLocation (IOError _ l _ _ _) = strToChars l

ioeGetErrorString :: IOError -> String
ioeGetErrorString (IOError _ _ m _ _) = strToChars m

ioeGetHandle :: IOError -> Maybe Int
ioeGetHandle (IOError _ _ _ mh _) = mh

ioeGetFileName :: IOError -> Maybe String
ioeGetFileName (IOError _ _ _ _ mf) = fmap strToChars mf

ioeSetErrorType :: IOError -> IOErrorType -> IOError
ioeSetErrorType (IOError _ l m mh mf) t = IOError t l m mh mf

ioeSetErrorString :: IOError -> String -> IOError
ioeSetErrorString (IOError t l _ mh mf) m = IOError t l (strFromChars m) mh mf

ioeSetLocation :: IOError -> String -> IOError
ioeSetLocation (IOError t _ m mh mf) l = IOError t (strFromChars l) m mh mf

ioeSetHandle :: IOError -> Int -> IOError
ioeSetHandle (IOError t l m _ mf) h = IOError t l m (Just h) mf

ioeSetFileName :: IOError -> String -> IOError
ioeSetFileName (IOError t l m mh _) f = IOError t l m mh (Just (strFromChars f))

isAlreadyExistsError :: IOError -> Bool
isAlreadyExistsError e = isAlreadyExistsErrorType (ioeGetErrorType e)

isDoesNotExistError :: IOError -> Bool
isDoesNotExistError e = isDoesNotExistErrorType (ioeGetErrorType e)

isAlreadyInUseError :: IOError -> Bool
isAlreadyInUseError e = isAlreadyInUseErrorType (ioeGetErrorType e)

isFullError :: IOError -> Bool
isFullError e = isFullErrorType (ioeGetErrorType e)

isEOFError :: IOError -> Bool
isEOFError e = isEOFErrorType (ioeGetErrorType e)

isIllegalOperation :: IOError -> Bool
isIllegalOperation e = isIllegalOperationErrorType (ioeGetErrorType e)

isPermissionError :: IOError -> Bool
isPermissionError e = isPermissionErrorType (ioeGetErrorType e)

isUserError :: IOError -> Bool
isUserError e = isUserErrorType (ioeGetErrorType e)

modifyIOError :: (IOError -> IOError) -> IO a -> IO a
modifyIOError f act = catchIOError act (\e -> ioError (f e))
