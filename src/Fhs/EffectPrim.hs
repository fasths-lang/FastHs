module Fhs.EffectPrim where
import Fhs.Util

-- A closed vocabulary, independent of the frontend's user declarations.
-- World-token checks on the source side and ABI checks in MIR are additional
-- obligations. Zero here means no external capability, not totality or CSE
-- safety. Region-local builders and IO exception plumbing are internal.
-- Unknown primitives are kept distinct from any legitimate capability mask.
data PrimEffect
  = PrimKnown Int
  | PrimUnknown

primEffect :: Str -> PrimEffect
primEffect p
  | strStartsWith "ffi.addr:" p || strStartsWith "ffi.import:&" p = PrimKnown 0
  | strStartsWith "ffi.call:" p || strStartsWith "ffi.dyn:" p || strStartsWith "ffi.import:" p = PrimKnown 128
  | otherwise = runtimeEffect p

primIsUnknown :: Str -> Bool
primIsUnknown p =
  case primEffect p of
    PrimUnknown -> True
    PrimKnown _ -> False

namedOperation :: Str -> Str -> Bool
namedOperation a b = strEq a b

-- Compare complete names. No temporary lists or dynamic dispatch table.
runtimeEffect :: Str -> PrimEffect
runtimeEffect p
  | namedOperation p "+" || namedOperation p "-" || namedOperation p "*" || namedOperation p "neg" ||
    namedOperation p "quot" || namedOperation p "rem" || namedOperation p "==" || namedOperation p "/=" ||
    namedOperation p "<" || namedOperation p ">" || namedOperation p "<=" || namedOperation p ">=" = PrimKnown 0
  | namedOperation p "fast.strLen" || namedOperation p "fast.strAt" || namedOperation p "fast.strAtKnown" ||
    namedOperation p "fast.strSlice" || namedOperation p "fast.strEq" || namedOperation p "fast.strCmp" ||
    namedOperation p "fast.strAppend" || namedOperation p "fast.strIdentity" ||
    namedOperation p "fast.strAlloc" || namedOperation p "fast.strPoke" ||
    namedOperation p "fast.strCopy" || namedOperation p "fast.strToChars" ||
    namedOperation p "fast.strFromChars" || namedOperation p "fast.showInt" ||
    namedOperation p "fast.panic" || namedOperation p "fast.zeroVal" ||
    namedOperation p "fast.withRegion" || namedOperation p "fast.selectInt" ||
    namedOperation p "fast.intIdentity" || namedOperation p "fast.andI" || namedOperation p "fast.orI" ||
    namedOperation p "fast.xorI" || namedOperation p "fast.shlI" || namedOperation p "fast.shrI" ||
    namedOperation p "fast.ashrI" || namedOperation p "fast.umulHigh" || namedOperation p "fast.uquot" ||
    namedOperation p "fast.urem" || namedOperation p "fast.ult" || namedOperation p "fast.ule" ||
    namedOperation p "fast.ugt" || namedOperation p "fast.uge" || namedOperation p "fast.mask32" ||
    namedOperation p "fast.ctpop" || namedOperation p "fast.cttz" || namedOperation p "fast.ctlz" ||
    namedOperation p "fast.base64" || namedOperation p "fast.mediaKernel" || namedOperation p "fast.matmulF64" || namedOperation p "fast.schurF64" || namedOperation p "fast.sparseF64" || namedOperation p "fast.jacobiF64" ||
    namedOperation p "fast.jsonColumns" ||
    namedOperation p "fast.decimalBits" || namedOperation p "fast.sha2Str" ||
    namedOperation p "fast.sha2Chunks" || namedOperation p "fast.sha2Bytes" ||
    namedOperation p "fast.binaryRead" || namedOperation p "fast.binarySame" ||
    namedOperation p "fast.binaryWrite" || namedOperation p "fast.listSnoc" ||
    namedOperation p "fast.listReverse" || namedOperation p "fast.listSpan" ||
    namedOperation p "fast.listSlice" || namedOperation p "fast.listAppend" ||
    namedOperation p "fast.listConcatN" || namedOperation p "fast.listConcat" ||
    namedOperation p "fast.listAlloc" || namedOperation p "fast.listPoke" ||
    namedOperation p "fast.packedAt" || namedOperation p "fast.packedAtKnown" || namedOperation p "fast.packedAtForward" ||
    namedOperation p "fast.blockRows" || namedOperation p "fast.tryZipInt" || namedOperation p "fast.tryAffineInt" ||
    namedOperation p "fast.reduceInt" || namedOperation p "fast.parGenerate" ||
    namedOperation p "fast.parSumIndices" || namedOperation p "fast.parMap" ||
    namedOperation p "fast.parSumMap" || namedOperation p "fast.parWindowSum" ||
    namedOperation p "fast.ioHasErr" || namedOperation p "fast.ioZero" ||
    namedOperation p "fast.ioTryEnter" || namedOperation p "fast.ioTryExit" ||
    namedOperation p "fast.ioClearErr" || namedOperation p "fast.ioRaise" ||
    namedOperation p "fast.ioErrKind" || namedOperation p "fast.ioErrHandle" ||
    namedOperation p "fast.ioErrLoc" || namedOperation p "fast.ioErrMsg" ||
    namedOperation p "fast.ioErrFile" = PrimKnown 0
  | namedOperation p "fast.readInt" || namedOperation p "fast.printInt" || namedOperation p "fast.flush" ||
    namedOperation p "fast.f32.read" || namedOperation p "fast.f32.print" ||
    namedOperation p "fast.f64.read" || namedOperation p "fast.f64.print" = PrimKnown 1
  | namedOperation p "fast.openMode" || namedOperation p "fast.openOut" ||
    namedOperation p "fast.fileExists" || namedOperation p "fast.readFile" ||
    namedOperation p "fast.fileView" || namedOperation p "fast.fileWindow" = PrimKnown 2
  | namedOperation p "fast.putStr" || namedOperation p "fast.putInt" || namedOperation p "fast.putChar" ||
    namedOperation p "fast.close" || namedOperation p "fast.hFlush" || namedOperation p "fast.hGetChar" ||
    namedOperation p "fast.hLookAhead" || namedOperation p "fast.hGetLine" ||
    namedOperation p "fast.hGetContents" || namedOperation p "fast.hIsEOF" ||
    namedOperation p "fast.hSeek" || namedOperation p "fast.hTell" || namedOperation p "fast.hFileSize" ||
    namedOperation p "fast.hIsSeekable" || namedOperation p "fast.hIsOpen" ||
    namedOperation p "fast.hIsReadable" || namedOperation p "fast.hIsWritable" ||
    namedOperation p "fast.hSetBuf" || namedOperation p "fast.hGetBuf" = PrimKnown 3
  | namedOperation p "fast.procReset" || namedOperation p "fast.procArg" ||
    namedOperation p "fast.procRun" || namedOperation p "fast.exit" = PrimKnown 32
  | namedOperation p "fast.argCount" || namedOperation p "fast.argAt" || namedOperation p "fast.envHas" ||
    namedOperation p "fast.envGet" || namedOperation p "fast.hostPlatform" = PrimKnown 64
  | namedOperation p "fast.getErrno" || namedOperation p "fast.setErrno" ||
    namedOperation p "fast.peekI8" || namedOperation p "fast.peekI16" || namedOperation p "fast.peekI32" ||
    namedOperation p "fast.peekI64" || namedOperation p "fast.peekU8" || namedOperation p "fast.peekU16" ||
    namedOperation p "fast.peekU32" || namedOperation p "fast.peekF32" || namedOperation p "fast.peekF64" ||
    namedOperation p "fast.pokeI8" || namedOperation p "fast.pokeI16" || namedOperation p "fast.pokeI32" ||
    namedOperation p "fast.pokeI64" || namedOperation p "fast.pokeF32" || namedOperation p "fast.pokeF64" ||
    namedOperation p "fast.allocaBytes" || namedOperation p "fast.copyStrToPtr" ||
    namedOperation p "fast.copyPtrToStr" || namedOperation p "fast.copyMem" ||
    namedOperation p "fast.moveMem" || namedOperation p "fast.fillMem" || namedOperation p "fast.cstrLen" ||
    namedOperation p "fast.refToAddr" || namedOperation p "fast.addrToRef" = PrimKnown 128
  | namedOperation p "fast.mediaInto" || namedOperation p "fast.newRef" || namedOperation p "fast.readRef" || namedOperation p "fast.writeRef" ||
    namedOperation p "fast.channelSend" || namedOperation p "fast.channelReceive" ||
    namedOperation p "fast.channelReceived" || namedOperation p "fast.channelBatch" ||
    namedOperation p "fast.channelLane" || namedOperation p "fast.parChannel" ||
    namedOperation p "fast.atomic.load" || namedOperation p "fast.atomic.store" ||
    namedOperation p "fast.atomic.release" || namedOperation p "fast.atomic.acquire" ||
    namedOperation p "fast.atomic.new" || namedOperation p "fast.atomic.add" ||
    namedOperation p "fast.atomic.exchange" || namedOperation p "fast.atomic.cas" = PrimKnown 256
  | namedOperation p "fast.f32.add" || namedOperation p "fast.f64.add" || namedOperation p "fast.f32.sub" ||
    namedOperation p "fast.f64.sub" || namedOperation p "fast.f32.mul" || namedOperation p "fast.f64.mul" ||
    namedOperation p "fast.f32.div" || namedOperation p "fast.f64.div" || namedOperation p "fast.f32.oeq" ||
    namedOperation p "fast.f64.oeq" || namedOperation p "fast.f32.une" || namedOperation p "fast.f64.une" ||
    namedOperation p "fast.f32.olt" || namedOperation p "fast.f64.olt" || namedOperation p "fast.f32.ole" ||
    namedOperation p "fast.f64.ole" || namedOperation p "fast.f32.ogt" || namedOperation p "fast.f64.ogt" ||
    namedOperation p "fast.f32.oge" || namedOperation p "fast.f64.oge" || namedOperation p "fast.f32.neg" ||
    namedOperation p "fast.f64.neg" || namedOperation p "fast.f32.abs" || namedOperation p "fast.f64.abs" ||
    namedOperation p "fast.f32.sqrt" || namedOperation p "fast.f64.sqrt" ||
    namedOperation p "fast.f32.fromInt" || namedOperation p "fast.f64.fromInt" ||
    namedOperation p "fast.f32.convert" || namedOperation p "fast.f64.convert" ||
    namedOperation p "fast.f32.truncate" || namedOperation p "fast.f64.truncate" ||
    namedOperation p "fast.f32.parse" || namedOperation p "fast.f64.parse" ||
    namedOperation p "fast.f32.show" || namedOperation p "fast.f64.show" ||
    namedOperation p "fast.f32.toBits" || namedOperation p "fast.f64.toBits" ||
    namedOperation p "fast.f32.fromBits" || namedOperation p "fast.f64.fromBits" = PrimKnown 0
  | namedOperation p "fast.wide.pack" || namedOperation p "fast.wide.hi" ||
    namedOperation p "fast.wide.lo" || namedOperation p "fast.wide.sext" ||
    namedOperation p "fast.wide.zext" || namedOperation p "fast.wide.eq" ||
    namedOperation p "fast.wide.slt" || namedOperation p "fast.wide.ult" ||
    namedOperation p "fast.wide.shl" || namedOperation p "fast.wide.lshr" ||
    namedOperation p "fast.wide.ashr" || namedOperation p "fast.wide.add" ||
    namedOperation p "fast.wide.sub" || namedOperation p "fast.wide.mul" ||
    namedOperation p "fast.wide.and" || namedOperation p "fast.wide.or" ||
    namedOperation p "fast.wide.xor" || namedOperation p "fast.wide.sdiv" ||
    namedOperation p "fast.wide.srem" || namedOperation p "fast.wide.udiv" ||
    namedOperation p "fast.wide.urem" = PrimKnown 0
  | otherwise = PrimUnknown

-- Static imports used by specific library adapters. A matching symbol alone
-- never permits the call: a trusted wrapper must also be on the path.
adapterSymbolMask :: Str -> Int
adapterSymbolMask name
  | namedOperation name "fhs_log_open" || namedOperation name "fhs_log_append" ||
    namedOperation name "fhs_log_next" || namedOperation name "fhs_log_count" ||
    namedOperation name "fhs_log_rewind" || namedOperation name "fhs_log_close" ||
    namedOperation name "fhs_lock" || namedOperation name "fhs_unlock" ||
    namedOperation name "fhs_replace" || namedOperation name "fhs_mkdir" ||
    namedOperation name "fhs_unlink" = 2
  | namedOperation name "socket" || namedOperation name "connect" || namedOperation name "bind" ||
    namedOperation name "listen" || namedOperation name "accept" || namedOperation name "send" ||
    namedOperation name "recv" || namedOperation name "setsockopt" || namedOperation name "shutdown" ||
    namedOperation name "closesocket" || namedOperation name "WSAStartup" ||
    namedOperation name "getaddrinfo" || namedOperation name "freeaddrinfo" ||
    namedOperation name "fhs_socket_nonblock" || namedOperation name "fhs_socket_poll" ||
    namedOperation name "fhs_socket_io" || namedOperation name "fhs_socket_connect" = 4
  | namedOperation name "clock_gettime" || namedOperation name "QueryPerformanceCounter" ||
    namedOperation name "QueryPerformanceFrequency" || namedOperation name "GetSystemTimeAsFileTime" = 8
  | namedOperation name "open" || namedOperation name "read" || namedOperation name "BCryptGenRandom" = 16
  | namedOperation name "close" = 20
  | namedOperation name "fhs_spawn" || namedOperation name "fhs_spawn_supervised" ||
    namedOperation name "fhs_wait" || namedOperation name "fhs_signal" ||
    namedOperation name "fhs_shutdown_watch" || namedOperation name "fhs_shutdown_poll" ||
    namedOperation name "fhs_shutdown_close" ||
    namedOperation name "fhs_cpu_current" || namedOperation name "fhs_cpu_set" ||
    namedOperation name "fhs_numa" || namedOperation name "fhs_mlock" = 32
  | namedOperation name "fhs_ring_open" || namedOperation name "fhs_ring_send" ||
    namedOperation name "fhs_ring_recv" || namedOperation name "fhs_ring_close" = 34
  | otherwise = 0
