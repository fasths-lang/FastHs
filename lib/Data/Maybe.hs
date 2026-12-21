module Data.Maybe
  ( Maybe(..)
  , maybe
  , isJust
  , isNothing
  , fromJust
  , fromMaybe
  , listToMaybe
  , maybeToList
  , catMaybes
  , mapMaybe
  ) where

isJust :: Maybe a -> Bool
isJust (Just _) = True
isJust Nothing  = False

isNothing :: Maybe a -> Bool
isNothing Nothing  = True
isNothing (Just _) = False

fromJust :: Maybe a -> a
fromJust (Just x) = x
fromJust Nothing  = panic "Data.Maybe.fromJust: Nothing"

fromMaybe :: a -> Maybe a -> a
fromMaybe d Nothing  = d
fromMaybe _ (Just x) = x

listToMaybe :: [a] -> Maybe a
listToMaybe []    = Nothing
listToMaybe (x:_) = Just x

maybeToList :: Maybe a -> [a]
maybeToList Nothing  = []
maybeToList (Just x) = [x]

catMaybes :: [Maybe a] -> [a]
catMaybes xs =
  let go []             acc = reverse acc
      go (Nothing : rs) acc = go rs acc
      go (Just x  : rs) acc = go rs (x : acc)
  in go xs []

mapMaybe :: (a -> Maybe b) -> [a] -> [b]
mapMaybe f xs =
  let go []     acc = reverse acc
      go (a:as) acc =
        case f a of
          Nothing -> go as acc
          Just b  -> go as (b : acc)
  in go xs []
