-- A persistent builder for region-owned byte strings. Append is O(1).
-- Materialization makes one destination, regardless of association order.
module Data.Str.Builder
  ( Builder
  , empty
  , bytes
  , char
  , decimal
  , append
  , byteLength
  , build
  , hPutBuilder
  , putBuilder
  ) where

import FastPrelude hiding (empty)

data Builder = Empty | Piece Str | Join Int Builder Builder

empty :: Builder
empty = Empty

bytes :: Str -> Builder
bytes s = if strNull s then Empty else Piece s

char :: Char -> Builder
char c = Piece (strFromChars [c])

decimal :: Int -> Builder
decimal n = Piece (showInt n)

byteLength :: Builder -> Int
byteLength Empty = 0
byteLength (Piece s) = strLen s
byteLength (Join n _ _) = n

append :: Builder -> Builder -> Builder
append Empty b = b
append a Empty = a
append a b =
  let n = byteLength a
      total = n + byteLength b
  in if total < n then panic "builder size overflow" else Join total a b

instance Semigroup Builder where
  (<>) = append

instance Monoid Builder where
  mempty = empty

-- A node at i owns [i, i + byteLength node) in the fresh output.
-- Its children occupy disjoint ranges. Copy a leaf at either end
-- immediately, keeping a pending (offset, subtree) only for two joins.
-- Left and right spines therefore need no pending cells per piece.
build :: Builder -> Str
build Empty = ""
build (Piece s) = s
build root =
  let go cur rest i buf =
        case cur of
          Empty ->
            case rest of
              [] -> buf
              ((off, b):bs) -> go b bs off buf
          Piece s ->
            let buf1 = primStrCopy buf i s
            in case rest of
                 [] -> buf1
                 ((off, b):bs) -> go b bs off buf1
          Join total left right ->
            case left of
              Piece s -> go right rest (i + strLen s) (primStrCopy buf i s)
              _ ->
                case right of
                  Piece s ->
                    let rlen = strLen s
                    in go left rest i (primStrCopy buf (i + total - rlen) s)
                  _ -> go left ((i + byteLength left, right) : rest) i buf
  in go root [] 0 (primStrAlloc (byteLength root))

-- Submit one batch to the handle's existing buffering policy.
hPutBuilder :: Int -> Builder -> IO ()
hPutBuilder h b = hPutStr h (build b)

putBuilder :: Builder -> IO ()
putBuilder = hPutBuilder 1
