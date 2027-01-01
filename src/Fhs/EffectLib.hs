module Fhs.EffectLib
  ( LibraryContract(..)
  , libraryContract
  , contractEffectMask
  , contractRowPolymorphic
  , libraryEffectMask
  , libraryRowPolymorphic
  ) where

-- Signature refinements for the installed library only. The caller must
-- first authenticate the source path and resolve re-exports to their defining
-- modules. Only exact canonical names can opt in. Unclassified IO stays IO.
-- Callback propagation is stored separately from the capability mask so new
-- capability bits can never alias callback propagation.
data LibraryContract
  = LibraryUnclassified
  | LibraryFixed Int
  | LibraryPolymorphic Int

contractEffectMask :: LibraryContract -> Int
contractEffectMask LibraryUnclassified = -1
contractEffectMask (LibraryFixed mask) = mask
contractEffectMask (LibraryPolymorphic mask) = mask

contractRowPolymorphic :: LibraryContract -> Bool
contractRowPolymorphic (LibraryPolymorphic _) = True
contractRowPolymorphic _ = False

libraryEffectMask :: Str -> Int
libraryEffectMask g = contractEffectMask (libraryContract g)

libraryRowPolymorphic :: Str -> Bool
libraryRowPolymorphic g = contractRowPolymorphic (libraryContract g)

fixed :: Int -> LibraryContract
fixed mask = LibraryFixed mask

extends :: Int -> LibraryContract
extends mask = LibraryPolymorphic mask

matches :: Str -> Str -> Bool
matches g qualifiedName = strEq g qualifiedName

libraryContract :: Str -> LibraryContract
libraryContract g

  -- Console input and output with a fixed standard descriptor.
  | matches g "FastPrelude.printInt" || matches g "FastPrelude.printFloat" ||
    matches g "FastPrelude.printDouble" || matches g "FastPrelude.print" ||
    matches g "FastPrelude.putStr" || matches g "FastPrelude.putStrLn" ||
    matches g "FastPrelude.putInt" || matches g "FastPrelude.putChar" ||
    matches g "FastPrelude.ePutStr" || matches g "FastPrelude.ePutStrLn" ||
    matches g "FastPrelude.readInt" || matches g "FastPrelude.readFloat" ||
    matches g "FastPrelude.readDouble" = fixed 1
  | matches g "System.IO.getChar" || matches g "System.IO.getLine" ||
    matches g "System.IO.getContents" || matches g "System.IO.isEOF" ||
    matches g "System.IO.interact" || matches g "System.IO.readLn" = fixed 1
  | matches g "Data.Text.IO.putStr" || matches g "Data.Text.IO.putStrLn" = fixed 1
  | matches g "Data.Text.Lazy.IO.putStr" || matches g "Data.Text.Lazy.IO.putStrLn" = fixed 1
  | matches g "Data.Str.Builder.putBuilder" = fixed 1
  | matches g "Text.ParserCombinators.Parsec.parseTest" = fixed 1

  -- Files, including bounded windows. The file operation does not mask a callback.
  | matches g "FastPrelude.openOut" || matches g "FastPrelude.fileExists" ||
    matches g "FastPrelude.readFile" || matches g "FastPrelude.writeFile" = fixed 2
  | matches g "System.IO.openFile" || matches g "System.IO.appendFile" = fixed 2
  | matches g "System.IO.withFile" = extends 2
  | matches g "System.FileView.readFileView" || matches g "System.FileView.readWindow" ||
    matches g "System.FileView.foldWindows" || matches g "System.FileView.parWindowBatches" = fixed 2
  | matches g "System.FileView.foldFileBatches" = extends 2
  | matches g "Data.Text.IO.readFile" || matches g "Data.Text.IO.writeFile" = fixed 2
  | matches g "Data.Text.Lazy.IO.readFile" || matches g "Data.Text.Lazy.IO.writeFile" = fixed 2
  | matches g "Data.ByteString.Char8.readFile" = fixed 2
  | matches g "Data.ByteString.Lazy.Char8.readFile" = fixed 2
  | matches g "System.Posix.tryLock" || matches g "System.Posix.unlock" ||
    matches g "System.Posix.replaceFile" || matches g "System.Posix.mkdir" ||
    matches g "System.Posix.unlink" = fixed 2
  | matches g "System.Posix.watchShutdown" || matches g "System.Posix.pollShutdown" ||
    matches g "System.Posix.closeShutdown" = fixed 32
  | matches g "System.DurableLog.open" || matches g "System.DurableLog.next" ||
    matches g "System.DurableLog.append" || matches g "System.DurableLog.count" ||
    matches g "System.DurableLog.rewind" || matches g "System.DurableLog.close" = fixed 2

  -- A Handle is an Int. It may denote a standard stream or an open file.
  | matches g "FastPrelude.hClose" || matches g "FastPrelude.hPutInt" ||
    matches g "FastPrelude.hPutStr" || matches g "FastPrelude.hPutStrLn" = fixed 3
  | matches g "System.IO.hFlush" || matches g "System.IO.hFileSize" ||
    matches g "System.IO.hIsEOF" || matches g "System.IO.hSetBuffering" ||
    matches g "System.IO.hGetBuffering" || matches g "System.IO.hSeek" ||
    matches g "System.IO.hTell" || matches g "System.IO.hGetPosn" ||
    matches g "System.IO.hSetPosn" || matches g "System.IO.hIsOpen" ||
    matches g "System.IO.hIsClosed" || matches g "System.IO.hIsReadable" ||
    matches g "System.IO.hIsWritable" || matches g "System.IO.hIsSeekable" ||
    matches g "System.IO.hWaitForInput" || matches g "System.IO.hReady" ||
    matches g "System.IO.hGetChar" || matches g "System.IO.hLookAhead" ||
    matches g "System.IO.hGetLine" || matches g "System.IO.hGetLineStr" ||
    matches g "System.IO.hGetContents" || matches g "System.IO.hGetContentsStr" ||
    matches g "System.IO.hPutChar" || matches g "System.IO.hPrint" = fixed 3
  | matches g "Data.Str.Builder.hPutBuilder" = fixed 3

  -- Network. Public wrappers, never the raw C names or unexported pointer helpers.
  | matches g "Network.Socket.tcpConnect" || matches g "Network.Socket.tcpListen" ||
    matches g "Network.Socket.tcpAccept" || matches g "Network.Socket.sockSend" ||
    matches g "Network.Socket.sockSendAll" || matches g "Network.Socket.sockRecv" ||
    matches g "Network.Socket.sockRecvAll" || matches g "Network.Socket.sockClose" ||
    matches g "Network.Socket.sockShutdown" || matches g "Network.Socket.tcpConnectTimeout" ||
    matches g "Network.Socket.setNonBlocking" || matches g "Network.Socket.pollRead" ||
    matches g "Network.Socket.pollWrite" || matches g "Network.Socket.trySend" ||
    matches g "Network.Socket.tryRecv" = fixed 4
  | matches g "Network.HTTP.httpRequest" || matches g "Network.HTTP.httpGet" ||
    matches g "Network.HTTP.httpPost" || matches g "Network.HTTP.httpGetUrl" = fixed 4
  | matches g "Network.HTTP.httpServeOnce" || matches g "Network.HTTP.httpServe" = extends 4

  -- Clocks and OS randomness. The deterministic PRNG has no IO contract.
  | matches g "System.Time.getTime" ||
    matches g "System.Time.getMonotonicNs" || matches g "System.Time.getMonotonicMs" ||
    matches g "System.Time.getEpochNs" || matches g "System.Time.getEpochMillis" ||
    matches g "System.Time.getEpochSeconds" = fixed 8
  | matches g "System.Time.timeAction" = extends 8
  | matches g "System.Clock.sample" || matches g "System.Clock.virtualClock" ||
    matches g "System.Clock.advance" || matches g "System.Clock.setWall" = fixed 8
  | matches g "Data.Time.Calendar.getCurrentUtc" = fixed 8
  | matches g "Crypto.Random.getRandomBytes" || matches g "Crypto.Random.getRandomWord64" = fixed 16
  | matches g "Data.UUID.newRandom" = fixed 16
  | matches g "Data.UUID.newV7" = fixed 24

  -- Process control, file-backed IPC and the ambient environment.
  | matches g "FastPrelude.system" || matches g "FastPrelude.exitWith" = fixed 32
  | matches g "System.Exit.exitWith" || matches g "System.Exit.exitSuccess" ||
    matches g "System.Exit.exitFailure" = fixed 32
  | matches g "System.Process.spawn" || matches g "System.Process.spawnSupervised" ||
    matches g "System.Process.poll" ||
    matches g "System.Process.wait" || matches g "System.Process.waitTimeout" ||
    matches g "System.Process.signal" || matches g "System.Process.terminate" = fixed 32
  | matches g "System.CPU.current" || matches g "System.CPU.pin" ||
    matches g "System.CPU.allowed" || matches g "System.CPU.preferNode" ||
    matches g "System.CPU.lockMemory" || matches g "System.CPU.unlockMemory" = fixed 32
  | matches g "System.SharedMemory.create" || matches g "System.SharedMemory.attach" ||
    matches g "System.SharedMemory.send" || matches g "System.SharedMemory.receive" ||
    matches g "System.SharedMemory.close" || matches g "System.SharedMemory.sendPair" ||
    matches g "System.SharedMemory.receivePair" = fixed 34
  | matches g "FastPrelude.getArgs" || matches g "FastPrelude.getEnv" = fixed 64
  | matches g "System.Environment.getArgs" || matches g "System.Environment.getProgName" ||
    matches g "System.Environment.getEnv" || matches g "System.Environment.lookupEnv" = fixed 64

  -- State scoped to the program. A region alone grants no additional authority.
  | matches g "FastPrelude.newRef" || matches g "FastPrelude.readRef" ||
    matches g "FastPrelude.writeRef" = fixed 256
  | matches g "Control.Concurrent.Atomic.newAtomicInt" ||
    matches g "Control.Concurrent.Atomic.loadRelaxed" ||
    matches g "Control.Concurrent.Atomic.loadAcquire" ||
    matches g "Control.Concurrent.Atomic.storeRelaxed" ||
    matches g "Control.Concurrent.Atomic.storeRelease" ||
    matches g "Control.Concurrent.Atomic.fetchAdd" ||
    matches g "Control.Concurrent.Atomic.exchange" ||
    matches g "Control.Concurrent.Atomic.compareExchange" ||
    matches g "Control.Concurrent.Atomic.newAtomicArray" ||
    matches g "Control.Concurrent.Atomic.loadRelaxedAt" ||
    matches g "Control.Concurrent.Atomic.loadAcquireAt" ||
    matches g "Control.Concurrent.Atomic.storeRelaxedAt" ||
    matches g "Control.Concurrent.Atomic.storeReleaseAt" ||
    matches g "Control.Concurrent.Atomic.fetchAddAt" = fixed 256
  | matches g "Control.Concurrent.SPSC.newSPSC" ||
    matches g "Control.Concurrent.SPSC.tryWrite" ||
    matches g "Control.Concurrent.SPSC.tryRead" ||
    matches g "Control.Concurrent.SPSC.newPairQueue" ||
    matches g "Control.Concurrent.SPSC.tryWritePair" ||
    matches g "Control.Concurrent.SPSC.tryReadPair" = fixed 256
  | matches g "Data.Vector.Mutable.read" || matches g "Data.Vector.Mutable.write" ||
    matches g "Data.Vector.Mutable.modify" || matches g "Data.Vector.Mutable.swap" ||
    matches g "Data.Vector.Mutable.reset" || matches g "Data.Vector.Mutable.freeze" = fixed 256
  | matches g "Data.Vector.Mutable.withVector" = extends 256
  | matches g "Data.Media.Buffer.new" || matches g "Data.Media.Buffer.load" ||
    matches g "Data.Media.Buffer.freeze" || matches g "Data.Media.Buffer.clear" ||
    matches g "Data.Media.Buffer.readByte" || matches g "Data.Media.Buffer.foldBytes" ||
    matches g "Data.Media.Buffer.premultiply" || matches g "Data.Media.Buffer.over" ||
    matches g "Data.Media.Buffer.overStraight" ||
    matches g "Data.Media.Buffer.mixPCM16" || matches g "Data.Media.Buffer.affineXYZ" = fixed 256
  | matches g "Data.Media.Buffer.withBuffer" = extends 256
  | matches g "Data.Media.Buffer.writeTo" = fixed 259
  | matches g "Data.HashMap.Fixed.size" || matches g "Data.HashMap.Fixed.lookup" ||
    matches g "Data.HashMap.Fixed.insert" || matches g "Data.HashMap.Fixed.delete" = fixed 256
  | matches g "Data.HashMap.Fixed.withTable" = extends 256
  | matches g "Data.Queue.Ring.size" || matches g "Data.Queue.Ring.tryPush" ||
    matches g "Data.Queue.Ring.tryPop" || matches g "Data.Queue.Ring.pushMany" ||
    matches g "Data.Queue.Ring.popMany" = fixed 256
  | matches g "Data.Queue.Ring.withQueue" = extends 256
  | matches g "Data.Slab.size" || matches g "Data.Slab.insert" || matches g "Data.Slab.get" ||
    matches g "Data.Slab.update" || matches g "Data.Slab.remove" = fixed 256
  | matches g "Data.Slab.withSlab" = extends 256
  | matches g "System.Config.create" || matches g "System.Config.current" ||
    matches g "System.Config.publish" || matches g "System.Config.prepare" ||
    matches g "System.Config.active" || matches g "System.Config.activate" = fixed 256
  | matches g "System.Telemetry.newMetrics" || matches g "System.Telemetry.record" ||
    matches g "System.Telemetry.reject" || matches g "System.Telemetry.snapshot" ||
    matches g "System.Telemetry.bucketCount" || matches g "System.Telemetry.percentile" = fixed 256

  -- Foreign memory and error reporting. Operations invoking arbitrary
  -- Storable.peek/poke methods keep their original IO signatures.
  | matches g "Foreign.C.String.peekCStringLen" || matches g "Foreign.C.String.peekCString" ||
    matches g "Foreign.C.String.newCStringLen" || matches g "Foreign.C.String.newCString" ||
    matches g "Foreign.C.String.peekCAStringLen" || matches g "Foreign.C.String.peekCAString" ||
    matches g "Foreign.C.String.newCAStringLen" || matches g "Foreign.C.String.newCAString" ||
    matches g "Foreign.C.String.peekCWStringLen" || matches g "Foreign.C.String.peekCWString" ||
    matches g "Foreign.C.String.newCWStringLen" || matches g "Foreign.C.String.newCWString" = fixed 128
  | matches g "Foreign.C.String.withCStringLen" || matches g "Foreign.C.String.withCString" ||
    matches g "Foreign.C.String.withCAStringLen" || matches g "Foreign.C.String.withCAString" ||
    matches g "Foreign.C.String.withCWStringLen" || matches g "Foreign.C.String.withCWString" = extends 128
  | matches g "Foreign.C.Error.getErrno" || matches g "Foreign.C.Error.resetErrno" ||
    matches g "Foreign.C.Error.throwErrno" || matches g "Foreign.C.Error.throwErrnoPath" = fixed 128
  | matches g "Foreign.C.Error.throwErrnoIf" || matches g "Foreign.C.Error.throwErrnoIf_" ||
    matches g "Foreign.C.Error.throwErrnoIfRetry" ||
    matches g "Foreign.C.Error.throwErrnoIfRetry_" ||
    matches g "Foreign.C.Error.throwErrnoIfMinus1" ||
    matches g "Foreign.C.Error.throwErrnoIfMinus1_" ||
    matches g "Foreign.C.Error.throwErrnoIfMinus1Retry" ||
    matches g "Foreign.C.Error.throwErrnoIfMinus1Retry_" ||
    matches g "Foreign.C.Error.throwErrnoIfNull" ||
    matches g "Foreign.C.Error.throwErrnoIfNullRetry" ||
    matches g "Foreign.C.Error.throwErrnoIfRetryMayBlock" ||
    matches g "Foreign.C.Error.throwErrnoIfRetryMayBlock_" ||
    matches g "Foreign.C.Error.throwErrnoIfMinus1RetryMayBlock" ||
    matches g "Foreign.C.Error.throwErrnoIfMinus1RetryMayBlock_" ||
    matches g "Foreign.C.Error.throwErrnoIfNullRetryMayBlock" ||
    matches g "Foreign.C.Error.throwErrnoPathIf" ||
    matches g "Foreign.C.Error.throwErrnoPathIf_" ||
    matches g "Foreign.C.Error.throwErrnoPathIfNull" ||
    matches g "Foreign.C.Error.throwErrnoPathIfMinus1" ||
    matches g "Foreign.C.Error.throwErrnoPathIfMinus1_" = extends 128
  | matches g "Foreign.Marshal.Alloc.mallocBytes" || matches g "Foreign.Marshal.Alloc.malloc" ||
    matches g "Foreign.Marshal.Alloc.callocBytes" || matches g "Foreign.Marshal.Alloc.calloc" ||
    matches g "Foreign.Marshal.Alloc.reallocBytes" ||
    matches g "Foreign.Marshal.Alloc.realloc" || matches g "Foreign.Marshal.Alloc.free" = fixed 128
  | matches g "Foreign.Marshal.Alloc.allocaBytes" ||
    matches g "Foreign.Marshal.Alloc.allocaBytesAligned" ||
    matches g "Foreign.Marshal.Alloc.alloca" = extends 128
  | matches g "Foreign.Marshal.Buffer.allocAligned" ||
    matches g "Foreign.Marshal.Buffer.zeroAligned" ||
    matches g "Foreign.Marshal.Buffer.resizeAligned" = fixed 128
  | matches g "Foreign.Marshal.Array.mallocArray" ||
    matches g "Foreign.Marshal.Array.mallocArray0" ||
    matches g "Foreign.Marshal.Array.reallocArray" ||
    matches g "Foreign.Marshal.Array.reallocArray0" ||
    matches g "Foreign.Marshal.Array.callocArray" ||
    matches g "Foreign.Marshal.Array.callocArray0" ||
    matches g "Foreign.Marshal.Array.copyArray" ||
    matches g "Foreign.Marshal.Array.moveArray" = fixed 128
  | matches g "Foreign.Marshal.Array.allocaArray" ||
    matches g "Foreign.Marshal.Array.allocaArray0" = extends 128
  | matches g "Foreign.Marshal.Utils.copyBytes" ||
    matches g "Foreign.Marshal.Utils.copyStrToPtr" ||
    matches g "Foreign.Marshal.Utils.copyPtrToStr" ||
    matches g "Foreign.Marshal.Utils.moveBytes" ||
    matches g "Foreign.Marshal.Utils.fillBytes" = fixed 128
  | matches g "Foreign.ForeignPtr.newForeignPtr_" ||
    matches g "Foreign.ForeignPtr.newForeignPtr" ||
    matches g "Foreign.ForeignPtr.newForeignPtrEnv" ||
    matches g "Foreign.ForeignPtr.addForeignPtrFinalizer" ||
    matches g "Foreign.ForeignPtr.addForeignPtrFinalizerEnv" ||
    -- Executing the stored IO finalizers needs unrestricted IO. The
    -- ForeignPtr type does not retain their individual effect rows.
    matches g "Foreign.ForeignPtr.touchForeignPtr" ||
    matches g "Foreign.ForeignPtr.mallocForeignPtr" ||
    matches g "Foreign.ForeignPtr.mallocForeignPtrBytes" ||
    matches g "Foreign.ForeignPtr.mallocForeignPtrArray" ||
    matches g "Foreign.ForeignPtr.mallocForeignPtrArray0" = fixed 128
  | matches g "Foreign.ForeignPtr.withForeignPtr" = extends 128
  | matches g "Foreign.StablePtr.newStablePtr" ||
    matches g "Foreign.StablePtr.deRefStablePtr" ||
    matches g "Foreign.StablePtr.freeStablePtr" = fixed 128
  | matches g "Foreign.Ptr.freeHaskellFunPtr" = fixed 128
  | matches g "Foreign.Native.withText" || matches g "Foreign.Native.withArgs" ||
    matches g "Foreign.Native.withNullableArgs" ||
    matches g "Foreign.Native.withBytes" || matches g "Foreign.Native.receive" = extends 128
  | matches g "Foreign.Native.openCell" || matches g "Foreign.Native.handle" = fixed 256
  | matches g "Foreign.Native.closeCell" = extends 256

  -- No environmental capability of their own. Actions still require sequencing.
  | matches g "System.IO.readIO" = fixed 0
  | matches g "FastPrelude.ioError" = fixed 0
  | matches g "Foreign.C.String.charIsRepresentable" = fixed 0
  | matches g "FastPrelude.withRegion" || matches g "FastPrelude.catchIOError" ||
    matches g "FastPrelude.tryIOError" = extends 0
  | matches g "Control.Exception.catch" || matches g "Control.Exception.try" ||
    matches g "Control.Exception.bracket" || matches g "Control.Exception.bracket_" ||
    matches g "Control.Exception.finally" || matches g "Control.Exception.onException" = extends 0
  | matches g "System.IO.Error.modifyIOError" = extends 0
  | matches g "Foreign.Marshal.Error.throwIf" || matches g "Foreign.Marshal.Error.throwIf_" ||
    matches g "Foreign.Marshal.Error.throwIfNeg" ||
    matches g "Foreign.Marshal.Error.throwIfNeg_" ||
    matches g "Foreign.Marshal.Error.throwIfNull" = extends 0
  | matches g "Foreign.Marshal.Utils.maybeNew" || matches g "Foreign.Marshal.Utils.maybePeek" = extends 0
  | matches g "Database.SQL.batch" || matches g "Database.SQL.runBatch" = extends 0
  | otherwise = LibraryUnclassified
