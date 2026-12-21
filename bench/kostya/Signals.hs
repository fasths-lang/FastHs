module Signals (start, stop) where

import Network.Socket (tcpConnect, sockSendAll, sockClose)

-- The WSL harness uses the PID of the child it spawned. Separate short
-- connections delimit precisely the measured work, as in libnotify.c.
signal :: String -> IO ()
signal message = do
  enabled <- getEnv "KOSTYA_TIMING"
  case enabled of
    Nothing -> return ()
    Just _ -> do
      result <- tcpConnect "127.0.0.1" 9001
      case result of
        Left _ -> error "timing listener unavailable"
        Right sock -> do
          sent <- sockSendAll sock message
          sockClose sock
          case sent of
            Left _ -> error "timing notification failed"
            Right _ -> return ()

start :: IO ()
start = signal "FastHs"

stop :: IO ()
stop = signal "stop"
