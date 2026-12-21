module System.FilePath
  ( FilePath
  , pathSeparator
  , pathSeparators
  , isPathSeparator
  , extSeparator
  , (</>)
  , (<.>)
  , combine
  , splitFileName
  , takeFileName
  , takeDirectory
  , replaceDirectory
  , splitExtension
  , takeExtension
  , dropExtension
  , addExtension
  , replaceExtension
  , hasExtension
  , takeBaseName
  , replaceBaseName
  , splitDirectories
  , joinPath
  , normalise
  , isAbsolute
  , isRelative
  , hasTrailingPathSeparator
  , addTrailingPathSeparator
  , dropTrailingPathSeparator
  ) where

import FastPrelude
import qualified Data.List as L

infixr 5 </>
infixr 7 <.>

pathSeparator :: Char
pathSeparator = '/'

pathSeparators :: [Char]
pathSeparators = ['/', '\\']

isPathSeparator :: Char -> Bool
isPathSeparator c = c == '/' || c == '\\'

extSeparator :: Char
extSeparator = '.'

isAbsolute :: FilePath -> Bool
isAbsolute (c:_) = isPathSeparator c
isAbsolute []    = False

isRelative :: FilePath -> Bool
isRelative = not . isAbsolute

hasTrailingPathSeparator :: FilePath -> Bool
hasTrailingPathSeparator [] = False
hasTrailingPathSeparator p  = isPathSeparator (last p)

addTrailingPathSeparator :: FilePath -> FilePath
addTrailingPathSeparator [] = ""
addTrailingPathSeparator p  = if hasTrailingPathSeparator p then p else p ++ [pathSeparator]

dropTrailingPathSeparator :: FilePath -> FilePath
dropTrailingPathSeparator [] = ""
dropTrailingPathSeparator [c] = [c]
dropTrailingPathSeparator p =
  let rev = dropWhile isPathSeparator (reverse p)
  in if null rev then [pathSeparator] else reverse rev

combine :: FilePath -> FilePath -> FilePath
combine a b
  | null a       = b
  | null b       = a
  | isAbsolute b = b
  | hasTrailingPathSeparator a = a ++ b
  | otherwise    = a ++ (pathSeparator : b)

(</>) :: FilePath -> FilePath -> FilePath
(</>) = combine

splitFileName :: FilePath -> (String, String)
splitFileName p =
  let (rfile, rdir) = break isPathSeparator (reverse p)
  in if null rdir then ("./", p)
     else (reverse rdir, reverse rfile)

takeFileName :: FilePath -> FilePath
takeFileName p = snd (splitFileName p)

takeDirectory :: FilePath -> FilePath
takeDirectory p =
  let (d, _) = splitFileName p
      d' = dropTrailingPathSeparator d
  in if d == "./" then "." else d'

replaceDirectory :: FilePath -> FilePath -> FilePath
replaceDirectory p dir = dir </> takeFileName p

splitExtension :: FilePath -> (String, String)
splitExtension p =
  let (d, fn) = splitFileName p
      (rext, rrest) = break (== extSeparator) (reverse fn)
  in case rrest of
       [] -> (p, "")
       (_:rbase) ->
         if null rbase then (p, "")
         else
           let prefix = if d == "./" && not (L.isPrefixOf "./" p) then "" else d
           in (prefix ++ reverse rbase, extSeparator : reverse rext)

takeExtension :: FilePath -> String
takeExtension = snd . splitExtension

dropExtension :: FilePath -> FilePath
dropExtension = fst . splitExtension

addExtension :: FilePath -> String -> FilePath
addExtension p [] = p
addExtension p ('.':ext) = p ++ ('.' : ext)
addExtension p ext = p ++ ('.' : ext)

(<.>) :: FilePath -> String -> FilePath
(<.>) = addExtension

replaceExtension :: FilePath -> String -> FilePath
replaceExtension p ext = dropExtension p <.> ext

hasExtension :: FilePath -> Bool
hasExtension = not . null . takeExtension

takeBaseName :: FilePath -> String
takeBaseName = dropExtension . takeFileName

replaceBaseName :: FilePath -> String -> FilePath
replaceBaseName p base =
  let (d, fn) = splitFileName p
      ext = takeExtension fn
  in if d == "./" && not (L.isPrefixOf "./" p) then base ++ ext
     else d </> (base ++ ext)

splitDirectories :: FilePath -> [FilePath]
splitDirectories [] = []
splitDirectories p =
  let go [] acc = reverse acc
      go s acc =
        let (seg, rest) = break isPathSeparator s
            rest' = dropWhile isPathSeparator rest
        in if null seg then go rest' acc else go rest' (seg : acc)
      segs = go (dropWhile isPathSeparator p) []
  in if isAbsolute p then "/" : segs else segs

joinPath :: [FilePath] -> FilePath
joinPath [] = ""
joinPath (x:xs) = foldl combine x xs

normalise :: FilePath -> FilePath
normalise [] = "."
normalise p =
  let absFlag = isAbsolute p
      segs = filter (\s -> s /= "." && s /= "/") (splitDirectories p)
      collapse [] acc = reverse acc
      collapse ("..":rs) (a:as) | a /= ".." = collapse rs as
      collapse ("..":rs) []     | absFlag   = collapse rs []
      collapse (s:rs)    acc                = collapse rs (s : acc)
      clean = collapse segs []
      joined = L.intercalate [pathSeparator] clean
  in if absFlag then pathSeparator : joined
     else if null joined then "." else joined
