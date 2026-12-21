module System.Console.GetOpt
  ( ArgOrder(..)
  , OptDescr(..)
  , ArgDescr(..)
  , ParsedOpt(..)
  , getOpt
  , hasOpt
  , lookupOpt
  , usageInfo
  ) where

import FastPrelude
import qualified Data.List as L

-- Zero-closure CLI option parser (fast, region-safe System.Console.GetOpt).

data ArgOrder
  = RequireOrder
  | Permute
  deriving (Eq, Show)

data ArgDescr
  = NoArg
  | ReqArg String
  | OptArg String
  deriving (Eq, Show)

data OptDescr = Option [Char] [String] ArgDescr String deriving (Eq, Show)

data ParsedOpt = OptFlag String (Maybe String) deriving (Eq, Show)

optCanonName :: OptDescr -> String
optCanonName (Option ss ls _ _) =
  case ls of
    (l:_) -> l
    []    -> case ss of { (c:_) -> [c]; [] -> "" }

findShort :: Char -> [OptDescr] -> Maybe OptDescr
findShort _ [] = Nothing
findShort c (o@(Option ss _ _ _) : os) =
  if elem c ss then Just o else findShort c os

findLong :: String -> [OptDescr] -> Maybe OptDescr
findLong _ [] = Nothing
findLong nm (o@(Option _ ls _ _) : os) =
  if elem nm ls then Just o else findLong nm os

getOpt :: ArgOrder -> [OptDescr] -> [String] -> ([ParsedOpt], [String], [String])
getOpt order optDescrs args0 = go args0 [] [] []
  where
    go [] opts nonOpts errs = (reverse opts, reverse nonOpts, reverse errs)
    go ("--" : rest) opts nonOpts errs =
      (reverse opts, reverse nonOpts ++ rest, reverse errs)
    go (arg : rest) opts nonOpts errs
      | L.isPrefixOf "--" arg && length arg > 2 =
          let body = drop 2 arg
              (nm, mEqVal) = case break (== '=') body of
                               (k, '=' : v) -> (k, Just v)
                               _            -> (body, Nothing)
          in case findLong nm optDescrs of
               Nothing -> go rest opts nonOpts (("unrecognized option '--" ++ nm ++ "'") : errs)
               Just o@(Option _ _ descr _) ->
                 let cname = optCanonName o
                 in case (descr, mEqVal) of
                      (NoArg, Nothing)    -> go rest (OptFlag cname Nothing : opts) nonOpts errs
                      (NoArg, Just _)     -> go rest opts nonOpts (("option '--" ++ nm ++ "' does not take an argument") : errs)
                      (OptArg _, mv)      -> go rest (OptFlag cname mv : opts) nonOpts errs
                      (ReqArg _, Just v)  -> go rest (OptFlag cname (Just v) : opts) nonOpts errs
                      (ReqArg _, Nothing) ->
                        case rest of
                          (val : rest2) -> go rest2 (OptFlag cname (Just val) : opts) nonOpts errs
                          []            -> go [] opts nonOpts (("option '--" ++ nm ++ "' requires an argument") : errs)
      | L.isPrefixOf "-" arg && length arg > 1 =
          let c = arg !! 1
              tailStr = drop 2 arg
          in case findShort c optDescrs of
               Nothing -> go rest opts nonOpts (("unrecognized option '-" ++ [c] ++ "'") : errs)
               Just o@(Option _ _ descr _) ->
                 let cname = optCanonName o
                 in case descr of
                      NoArg ->
                        if null tailStr then go rest (OptFlag cname Nothing : opts) nonOpts errs
                        else go (('-' : tailStr) : rest) (OptFlag cname Nothing : opts) nonOpts errs
                      OptArg _ ->
                        let mv = if null tailStr then Nothing else Just tailStr
                        in go rest (OptFlag cname mv : opts) nonOpts errs
                      ReqArg _ ->
                        if not (null tailStr) then go rest (OptFlag cname (Just tailStr) : opts) nonOpts errs
                        else case rest of
                               (val : rest2) -> go rest2 (OptFlag cname (Just val) : opts) nonOpts errs
                               []            -> go [] opts nonOpts (("option '-" ++ [c] ++ "' requires an argument") : errs)
      | otherwise =
          case order of
            RequireOrder -> (reverse opts, reverse nonOpts ++ (arg : rest), reverse errs)
            Permute      -> go rest opts (arg : nonOpts) errs

hasOpt :: String -> [ParsedOpt] -> Bool
hasOpt nm = any (\(OptFlag k _) -> k == nm)

lookupOpt :: String -> [ParsedOpt] -> Maybe String
lookupOpt _ [] = Nothing
lookupOpt nm (OptFlag k mv : rs) =
  if k == nm then mv else lookupOpt nm rs

usageInfo :: String -> [OptDescr] -> String
usageInfo header optDescrs =
  let fmtOpt (Option ss ls descr help) =
        let argTag = case descr of
                       NoArg    -> ""
                       ReqArg a -> " " ++ a
                       OptArg a -> "[" ++ a ++ "]"
            sParts = map (\c -> '-' : c : argTag) ss
            lParts = map (\l -> "--" ++ l ++ (case descr of { NoArg -> ""; ReqArg a -> "=" ++ a; OptArg a -> "[=" ++ a ++ "]" })) ls
            lhs = "  " ++ L.intercalate ", " (sParts ++ lParts)
            pad = if length lhs < 28 then replicate (28 - length lhs) ' ' else "  "
        in lhs ++ pad ++ help
  in header ++ "\n" ++ L.intercalate "\n" (map fmtOpt optDescrs)
