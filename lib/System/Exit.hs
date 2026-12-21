module System.Exit
  ( ExitCode(..)
  , exitWith
  , exitSuccess
  , exitFailure
  ) where
import FastPrelude hiding (exitWith)
import qualified FastPrelude as FP

data ExitCode
  = ExitSuccess
  | ExitFailure Int
  deriving (Eq, Ord, Show, Read)

exitWith :: ExitCode -> IO a
exitWith ExitSuccess     = FP.exitWith 0
exitWith (ExitFailure n) = FP.exitWith (if n == 0 then 1 else n)

exitSuccess :: IO a
exitSuccess = exitWith ExitSuccess

exitFailure :: IO a
exitFailure = exitWith (ExitFailure 1)
