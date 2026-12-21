module Main where
import Control.Concurrent

produce :: (Batch -> IO Bool) -> IO ()
produce send =
  let go i = if i == 4000 then do
               _ <- send (One minBound)
               _ <- send (Two maxBound 2)
               _ <- send (Three 3 4 5)
               return ()
             else do
               open <- send (Four i (i+1) (i+2) (-i))
               if open then go (i+1) else panic "closed too soon"
  in go 0

consume :: IO (Maybe Batch) -> IO Bool
consume receive =
  let go i = do
        item <- receive
        case item of
          Just (Four a b c d) -> if a == i && b == i+1 && c == i+2 && d == -i
                                 then go (i+1) else panic "out of order"
          Just (One v) -> do
            x <- receive
            y <- receive
            z <- receive
            t <- receive
            return (case (x,y,z,t) of
              (Just (Two m 2),Just (Three 3 4 5),Nothing,Nothing) ->
                m == maxBound && v == minBound && i == 4000
              _ -> False)
          _ -> panic "unexpected batch"
  in go 0

untilClosed :: (Batch -> IO Bool) -> IO ()
untilClosed send = do
  more <- send (Four 1 2 3 4)
  if more then untilClosed send else return ()

main :: IO ()
main = withRegion 65536 $ do
  done <- withChannelBatches untilClosed (\receive -> do
    item <- receive
    return (case item of { Just (Four 1 2 3 4) -> True; _ -> False }))
  print done
  ok <- withChannelBatches produce consume
  print ok
