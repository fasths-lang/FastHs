module BadRegion where
import qualified Control.Concurrent.Scope as T
import qualified System.Clock as C

main :: IO ()
main = do
  leaked <- withRegion 65536 (T.withScope C.realClock 1 100 (\_ -> return ()) (\s -> T.spawn s 10))
  case leaked of
    Just (Just t) -> printInt (T.index t)
    _ -> exitWith 1
