-- Explicit request context. No arbitrary headers, SQL, parameters or payloads.
module System.Trace
  ( Sink, Context, Span, Phase(..), Status(..), open, context, child, begin, finish
  , emit, collect, losses, close ) where

import qualified Control.Concurrent.Worker as W
import qualified System.Clock as C
import qualified Data.Binary as B
import Foreign.Ptr (FunPtr)

foreign import ccall "&fhs_trace_send" job :: FunPtr W.Job

data Sink = Sink Int W.Worker (Ref Int)
data Context = Context Str Str Str
data Span = Span Context Phase Int Int
data Phase = Request | Dispatch | Acquire | Query | Commit | Encode
data Status = Success | Rejected | Failed

phase Request = "http.request"
phase Dispatch = "task.dispatch"
phase Acquire = "db.acquire"
phase Query = "db.query"
phase Commit = "db.commit"
phase Encode = "http.encode"

code Success = "1"
code _ = "2"
label Success = "ok"
label Rejected = "rejected"
label Failed = "failed"

identifier n s =
  let hex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')
  in strLen s == n && all hex (strToChars s) && any (/= '0') (strToChars s)

context :: Str -> Str -> Maybe Context
context trace span =
  if identifier 32 trace && identifier 16 span then Just (Context trace span "") else Nothing

child :: Context -> Str -> Maybe Context
child (Context trace parent _) span =
  if identifier 16 span && span /= parent then Just (Context trace span parent) else Nothing

begin :: C.Clock -> Context -> Phase -> IO Span
begin clock ctx stage = do
  (mono,wall) <- C.sample clock
  return (Span ctx stage mono wall)

-- OTLP/JSON span, with a structured event at the monotonic end.
finish :: C.Clock -> Span -> Status -> IO (Maybe Str)
finish clock (Span (Context trace span parent) stage start wall) result = do
  (now,_) <- C.sample clock
  if start < 0 || now < start || wall < 0 then return Nothing else
    case C.deadline wall (now-start) of
      Nothing -> return Nothing
      Just end ->
        let upstream = if strLen parent == 0 then "" else strConcat [",\"parentSpanId\":\"",parent,"\""]
        in return (Just (strConcat
           ["{\"resourceSpans\":[{\"scopeSpans\":[{\"spans\":[{\"traceId\":\"",trace,
            "\",\"spanId\":\"",span,"\"",upstream,",\"name\":\"",phase stage,
            "\",\"startTimeUnixNano\":\"",showInt wall,"\",\"endTimeUnixNano\":\"",showInt end,
            "\",\"status\":{\"code\":",code result,"},\"events\":[{\"name\":\"",label result,
            "\",\"timeUnixNano\":\"",showInt end,"\"}]}]}]}]}"]))

open :: Int -> Int -> IO (Either Int Sink)
open fd count =
  if fd < 0 || fd > 2147483647 then return (Left (-9)) else do
    worker <- W.start job count 512
    lost <- newRef 0
    return (case worker of Left e -> Left e; Right w -> Right (Sink fd w lost))

losses :: Sink -> IO Int
losses (Sink _ _ lost) = readRef lost

record (Sink _ _ lost) status = do
  n <- readRef lost
  if status < 0 && n < maxBound then writeRef lost (n+1) else return ()
  return status

emit :: Sink -> C.Clock -> Span -> Status -> IO Int
emit sink@(Sink fd w _) clock span status = do
  bytes <- finish clock span status
  case bytes of
    Nothing -> record sink (-75)
    Just payload -> do
      let wire = B.encode (8+strLen payload) (\p -> B.putBytes payload (B.putWord64LE (fromIntegral fd) p))
      rc <- W.submit w wire
      record sink rc

collect :: Sink -> IO (Maybe Int)
collect sink@(Sink _ w _) = do
  result <- W.poll w
  case result of
    Left e -> if e == -11 then return Nothing else fmap Just (record sink e)
    Right (rc,_) -> fmap Just (record sink rc)

close :: Sink -> IO Int
close (Sink _ w _) = W.stop w
