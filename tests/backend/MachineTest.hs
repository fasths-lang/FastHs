module MachineTest where
import Lifecycle

event "FillA" = E_FillA
event "FillB" = E_FillB
event "Cancel" = E_Cancel
event _ = error "invalid event"

apply s e = case step s (event (strToChars e)) of
  Just result -> result
  Nothing -> error "input assumption"

main :: IO ()
main = withRegion 1048576 $ do
  args <- getArgs
  mapM_ (putStrLn . show) (values (foldl apply initial args))
