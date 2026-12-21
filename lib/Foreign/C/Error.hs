module Foreign.C.Error
  ( Errno(..)
  , eOK
  , e2BIG
  , eACCES
  , eADDRINUSE
  , eADDRNOTAVAIL
  , eADV
  , eAFNOSUPPORT
  , eAGAIN
  , eALREADY
  , eBADF
  , eBADMSG
  , eBADRPC
  , eBUSY
  , eCHILD
  , eCOMM
  , eCONNABORTED
  , eCONNREFUSED
  , eCONNRESET
  , eDEADLK
  , eDESTADDRREQ
  , eDIRTY
  , eDOM
  , eDQUOT
  , eEXIST
  , eFAULT
  , eFBIG
  , eFTYPE
  , eHOSTDOWN
  , eHOSTUNREACH
  , eIDRM
  , eILSEQ
  , eINPROGRESS
  , eINTR
  , eINVAL
  , eIO
  , eISCONN
  , eISDIR
  , eLOOP
  , eMFILE
  , eMLINK
  , eMSGSIZE
  , eMULTIHOP
  , eNAMETOOLONG
  , eNETDOWN
  , eNETRESET
  , eNETUNREACH
  , eNFILE
  , eNOBUFS
  , eNODATA
  , eNODEV
  , eNOENT
  , eNOEXEC
  , eNOLCK
  , eNOLINK
  , eNOMEM
  , eNOMSG
  , eNONET
  , eNOPROTOOPT
  , eNOSPC
  , eNOSR
  , eNOSTR
  , eNOSYS
  , eNOTBLK
  , eNOTCONN
  , eNOTDIR
  , eNOTEMPTY
  , eNOTSOCK
  , eNOTSUP
  , eNOTTY
  , eNXIO
  , eOPNOTSUPP
  , ePERM
  , ePFNOSUPPORT
  , ePIPE
  , ePROCLIM
  , ePROCUNAVAIL
  , ePROGMISMATCH
  , ePROGUNAVAIL
  , ePROTO
  , ePROTONOSUPPORT
  , ePROTOTYPE
  , eRANGE
  , eREMCHG
  , eREMOTE
  , eROFS
  , eRPCMISMATCH
  , eRREMOTE
  , eSHUTDOWN
  , eSOCKTNOSUPPORT
  , eSPIPE
  , eSRCH
  , eSRMNT
  , eSTALE
  , eTIME
  , eTIMEDOUT
  , eTOOMANYREFS
  , eTXTBSY
  , eUSERS
  , eWOULDBLOCK
  , eXDEV
  , isValidErrno
  , getErrno
  , resetErrno
  , errnoToIOError
  , throwErrno
  , throwErrnoIf
  , throwErrnoIf_
  , throwErrnoIfRetry
  , throwErrnoIfRetry_
  , throwErrnoIfMinus1
  , throwErrnoIfMinus1_
  , throwErrnoIfMinus1Retry
  , throwErrnoIfMinus1Retry_
  , throwErrnoIfNull
  , throwErrnoIfNullRetry
  , throwErrnoIfRetryMayBlock
  , throwErrnoIfRetryMayBlock_
  , throwErrnoIfMinus1RetryMayBlock
  , throwErrnoIfMinus1RetryMayBlock_
  , throwErrnoIfNullRetryMayBlock
  , throwErrnoPath
  , throwErrnoPathIf
  , throwErrnoPathIf_
  , throwErrnoPathIfNull
  , throwErrnoPathIfMinus1
  , throwErrnoPathIfMinus1_
  ) where

import FastPrelude
import Foreign.Ptr
import Foreign.C.Types
import System.IO (Handle)
import System.IO.Error

newtype Errno = Errno CInt
  deriving (Eq)

-- Linux / POSIX errno values
eOK, ePERM, eNOENT, eSRCH, eINTR, eIO, eNXIO, e2BIG, eNOEXEC, eBADF :: Errno
eOK     = Errno 0
ePERM   = Errno 1
eNOENT  = Errno 2
eSRCH   = Errno 3
eINTR   = Errno 4
eIO     = Errno 5
eNXIO   = Errno 6
e2BIG   = Errno 7
eNOEXEC = Errno 8
eBADF   = Errno 9

eCHILD, eAGAIN, eNOMEM, eACCES, eFAULT, eNOTBLK, eBUSY, eEXIST, eXDEV, eNODEV :: Errno
eCHILD  = Errno 10
eAGAIN  = Errno 11
eNOMEM  = Errno 12
eACCES  = Errno 13
eFAULT  = Errno 14
eNOTBLK = Errno 15
eBUSY   = Errno 16
eEXIST  = Errno 17
eXDEV   = Errno 18
eNODEV  = Errno 19

eNOTDIR, eISDIR, eINVAL, eNFILE, eMFILE, eNOTTY, eTXTBSY, eFBIG, eNOSPC, eSPIPE :: Errno
eNOTDIR = Errno 20
eISDIR  = Errno 21
eINVAL  = Errno 22
eNFILE  = Errno 23
eMFILE  = Errno 24
eNOTTY  = Errno 25
eTXTBSY = Errno 26
eFBIG   = Errno 27
eNOSPC  = Errno 28
eSPIPE  = Errno 29

eROFS, eMLINK, ePIPE, eDOM, eRANGE, eDEADLK, eNAMETOOLONG, eNOLCK, eNOSYS, eNOTEMPTY :: Errno
eROFS        = Errno 30
eMLINK       = Errno 31
ePIPE        = Errno 32
eDOM         = Errno 33
eRANGE       = Errno 34
eDEADLK      = Errno 35
eNAMETOOLONG = Errno 36
eNOLCK       = Errno 37
eNOSYS       = Errno 38
eNOTEMPTY    = Errno 39

eLOOP, eWOULDBLOCK, eNOMSG, eIDRM, eNOSTR, eNODATA, eTIME, eNOSR, eNONET, eREMOTE :: Errno
eLOOP       = Errno 40
eWOULDBLOCK = eAGAIN
eNOMSG      = Errno 42
eIDRM       = Errno 43
eNOSTR      = Errno 60
eNODATA     = Errno 61
eTIME       = Errno 62
eNOSR       = Errno 63
eNONET      = Errno 64
eREMOTE     = Errno 66

eNOLINK, eADV, eSRMNT, eCOMM, ePROTO, eMULTIHOP, eBADMSG, eREMCHG, eILSEQ, eUSERS :: Errno
eNOLINK   = Errno 67
eADV      = Errno 68
eSRMNT    = Errno 69
eCOMM     = Errno 70
ePROTO    = Errno 71
eMULTIHOP = Errno 72
eBADMSG   = Errno 74
eREMCHG   = Errno 78
eILSEQ    = Errno 84
eUSERS    = Errno 87

eNOTSOCK, eDESTADDRREQ, eMSGSIZE, ePROTOTYPE, eNOPROTOOPT, ePROTONOSUPPORT :: Errno
eNOTSOCK        = Errno 88
eDESTADDRREQ    = Errno 89
eMSGSIZE        = Errno 90
ePROTOTYPE      = Errno 91
eNOPROTOOPT     = Errno 92
ePROTONOSUPPORT = Errno 93

eSOCKTNOSUPPORT, eOPNOTSUPP, eNOTSUP, ePFNOSUPPORT, eAFNOSUPPORT, eADDRINUSE :: Errno
eSOCKTNOSUPPORT = Errno 94
eOPNOTSUPP      = Errno 95
eNOTSUP         = eOPNOTSUPP
ePFNOSUPPORT    = Errno 96
eAFNOSUPPORT    = Errno 97
eADDRINUSE      = Errno 98

eADDRNOTAVAIL, eNETDOWN, eNETUNREACH, eNETRESET, eCONNABORTED, eCONNRESET :: Errno
eADDRNOTAVAIL = Errno 99
eNETDOWN      = Errno 100
eNETUNREACH   = Errno 101
eNETRESET     = Errno 102
eCONNABORTED  = Errno 103
eCONNRESET    = Errno 104

eNOBUFS, eISCONN, eNOTCONN, eSHUTDOWN, eTOOMANYREFS, eTIMEDOUT, eCONNREFUSED :: Errno
eNOBUFS      = Errno 105
eISCONN      = Errno 106
eNOTCONN     = Errno 107
eSHUTDOWN    = Errno 108
eTOOMANYREFS = Errno 109
eTIMEDOUT    = Errno 110
eCONNREFUSED = Errno 111

eHOSTDOWN, eHOSTUNREACH, eALREADY, eINPROGRESS, eSTALE, eDQUOT :: Errno
eHOSTDOWN    = Errno 112
eHOSTUNREACH = Errno 113
eALREADY     = Errno 114
eINPROGRESS  = Errno 115
eSTALE       = Errno 116
eDQUOT       = Errno 122

-- BSD/OS-specific codes not present on Linux
eBADRPC, eDIRTY, eFTYPE, ePROCLIM, ePROCUNAVAIL, ePROGMISMATCH, ePROGUNAVAIL, eRPCMISMATCH, eRREMOTE :: Errno
eBADRPC       = Errno (-1)
eDIRTY        = Errno (-1)
eFTYPE        = Errno (-1)
ePROCLIM      = Errno (-1)
ePROCUNAVAIL  = Errno (-1)
ePROGMISMATCH = Errno (-1)
ePROGUNAVAIL  = Errno (-1)
eRPCMISMATCH  = Errno (-1)
eRREMOTE      = Errno (-1)

isValidErrno :: Errno -> Bool
isValidErrno (Errno e) = e /= (-1)

getErrno :: IO Errno
getErrno = IO (\w -> Errno (fromIntegral (primGetErrno w)))

resetErrno :: IO ()
resetErrno = IO (\w -> primSetErrno 0 w)

errnoDesc :: Errno -> String
errnoDesc e
  | e == eOK     = "success"
  | e == ePERM   = "operation not permitted"
  | e == eNOENT  = "no such file or directory"
  | e == eINTR   = "interrupted system call"
  | e == eIO     = "input/output error"
  | e == eBADF   = "bad file descriptor"
  | e == eAGAIN  = "resource temporarily unavailable"
  | e == eNOMEM  = "cannot allocate memory"
  | e == eACCES  = "permission denied"
  | e == eFAULT  = "bad address"
  | e == eBUSY   = "device or resource busy"
  | e == eEXIST  = "file exists"
  | e == eNOTDIR = "not a directory"
  | e == eISDIR  = "is a directory"
  | e == eINVAL  = "invalid argument"
  | e == eNOSPC  = "no space left on device"
  | e == eROFS   = "read-only file system"
  | e == ePIPE   = "broken pipe"
  | e == eRANGE  = "numerical result out of range"
  | otherwise    = case e of { Errno n -> "errno " ++ show n }

errnoToIOError :: String -> Errno -> Maybe Handle -> Maybe String -> IOError
errnoToIOError loc e mh mpath =
  let ty
        | e == eNOENT || e == eNXIO || e == eNODEV || e == eSRCH = doesNotExistErrorType
        | e == eEXIST = alreadyExistsErrorType
        | e == eBUSY || e == eTXTBSY || e == eADDRINUSE = alreadyInUseErrorType
        | e == eNOSPC || e == eFBIG || e == eDQUOT || e == eNOMEM || e == eMFILE || e == eNFILE = fullErrorType
        | e == eACCES || e == ePERM || e == eROFS = permissionErrorType
        | e == eINVAL || e == eBADF || e == eISDIR || e == eNOTDIR || e == ePIPE || e == eSPIPE = illegalOperationErrorType
        | otherwise = userErrorType
      err0 = mkIOError ty loc mh mpath
  in annotateIOError err0 (errnoDesc e) mh mpath

throwErrno :: String -> IO a
throwErrno loc = do
  e <- getErrno
  ioError (errnoToIOError loc e Nothing Nothing)

throwErrnoIf :: (a -> Bool) -> String -> IO a -> IO a
throwErrnoIf p loc f = do
  res <- f
  if p res then throwErrno loc else return res

throwErrnoIf_ :: (a -> Bool) -> String -> IO a -> IO ()
throwErrnoIf_ p loc f = void (throwErrnoIf p loc f)

throwErrnoIfRetry :: (a -> Bool) -> String -> IO a -> IO a
throwErrnoIfRetry p loc f = do
  res <- f
  if p res then do
    e <- getErrno
    if e == eINTR then throwErrnoIfRetry p loc f else ioError (errnoToIOError loc e Nothing Nothing)
  else return res

throwErrnoIfRetry_ :: (a -> Bool) -> String -> IO a -> IO ()
throwErrnoIfRetry_ p loc f = void (throwErrnoIfRetry p loc f)

throwErrnoIfMinus1 :: (Eq a, Num a) => String -> IO a -> IO a
throwErrnoIfMinus1 = throwErrnoIf (== (-1))

throwErrnoIfMinus1_ :: (Eq a, Num a) => String -> IO a -> IO ()
throwErrnoIfMinus1_ = throwErrnoIf_ (== (-1))

throwErrnoIfMinus1Retry :: (Eq a, Num a) => String -> IO a -> IO a
throwErrnoIfMinus1Retry = throwErrnoIfRetry (== (-1))

throwErrnoIfMinus1Retry_ :: (Eq a, Num a) => String -> IO a -> IO ()
throwErrnoIfMinus1Retry_ = throwErrnoIfRetry_ (== (-1))

throwErrnoIfNull :: String -> IO (Ptr a) -> IO (Ptr a)
throwErrnoIfNull = throwErrnoIf (== nullPtr)

throwErrnoIfNullRetry :: String -> IO (Ptr a) -> IO (Ptr a)
throwErrnoIfNullRetry = throwErrnoIfRetry (== nullPtr)

throwErrnoIfRetryMayBlock :: (a -> Bool) -> String -> IO a -> IO b -> IO a
throwErrnoIfRetryMayBlock p loc f onBlock = do
  res <- f
  if p res then do
    e <- getErrno
    if e == eINTR then throwErrnoIfRetryMayBlock p loc f onBlock
    else if e == eWOULDBLOCK || e == eAGAIN then do
      _ <- onBlock
      throwErrnoIfRetryMayBlock p loc f onBlock
    else ioError (errnoToIOError loc e Nothing Nothing)
  else return res

throwErrnoIfRetryMayBlock_ :: (a -> Bool) -> String -> IO a -> IO b -> IO ()
throwErrnoIfRetryMayBlock_ p loc f onBlock = void (throwErrnoIfRetryMayBlock p loc f onBlock)

throwErrnoIfMinus1RetryMayBlock :: (Eq a, Num a) => String -> IO a -> IO b -> IO a
throwErrnoIfMinus1RetryMayBlock = throwErrnoIfRetryMayBlock (== (-1))

throwErrnoIfMinus1RetryMayBlock_ :: (Eq a, Num a) => String -> IO a -> IO b -> IO ()
throwErrnoIfMinus1RetryMayBlock_ = throwErrnoIfRetryMayBlock_ (== (-1))

throwErrnoIfNullRetryMayBlock :: String -> IO (Ptr a) -> IO b -> IO (Ptr a)
throwErrnoIfNullRetryMayBlock = throwErrnoIfRetryMayBlock (== nullPtr)

throwErrnoPath :: String -> String -> IO a
throwErrnoPath loc path = do
  e <- getErrno
  ioError (errnoToIOError loc e Nothing (Just path))

throwErrnoPathIf :: (a -> Bool) -> String -> String -> IO a -> IO a
throwErrnoPathIf p loc path f = do
  res <- f
  if p res then throwErrnoPath loc path else return res

throwErrnoPathIf_ :: (a -> Bool) -> String -> String -> IO a -> IO ()
throwErrnoPathIf_ p loc path f = void (throwErrnoPathIf p loc path f)

throwErrnoPathIfNull :: String -> String -> IO (Ptr a) -> IO (Ptr a)
throwErrnoPathIfNull = throwErrnoPathIf (== nullPtr)

throwErrnoPathIfMinus1 :: (Eq a, Num a) => String -> String -> IO a -> IO a
throwErrnoPathIfMinus1 = throwErrnoPathIf (== (-1))

throwErrnoPathIfMinus1_ :: (Eq a, Num a) => String -> String -> IO a -> IO ()
throwErrnoPathIfMinus1_ = throwErrnoPathIf_ (== (-1))
