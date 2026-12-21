module Text.Pretty
  ( Doc
  , empty
  , text
  , char
  , int
  , line
  , softline
  , hardline
  , (<+>)
  , nest
  , group
  , align
  , hang
  , indent
  , hsep
  , vsep
  , hcat
  , vcat
  , fillSep
  , punctuate
  , enclose
  , parens
  , brackets
  , braces
  , dquotes
  , squotes
  , tupled
  , list
  , renderCompact
  , renderPretty
  ) where

import FastPrelude hiding (empty)

-- Wadler-Leijen pretty-printing combinator library with O(n) layout engine.

infixr 6 <+>

data Doc
  = DEmpty
  | DText Int String
  | DLine Bool         -- True = flatten to empty (softline), False = flatten to space (line)
  | DHardLine
  | DCat Doc Doc
  | DNest Int Doc
  | DUnion Doc Doc     -- left is flattened, right is broken
  | DAlign Doc

instance Semigroup Doc where
  DEmpty <> b = b
  a <> DEmpty = a
  a <> b      = DCat a b

instance Monoid Doc where
  mempty = DEmpty

empty :: Doc
empty = DEmpty

text :: String -> Doc
text "" = DEmpty
text s  = DText (length s) s

char :: Char -> Doc
char '\n' = DHardLine
char c    = DText 1 [c]

int :: Int -> Doc
int n = text (show n)

line :: Doc
line = DLine False

softline :: Doc
softline = DLine True

hardline :: Doc
hardline = DHardLine

(<+>) :: Doc -> Doc -> Doc
DEmpty <+> b = b
a <+> DEmpty = a
a <+> b      = a <> DText 1 " " <> b

nest :: Int -> Doc -> Doc
nest i d = DNest i d

flatten :: Doc -> Maybe Doc
flatten DEmpty        = Just DEmpty
flatten t@(DText _ _) = Just t
flatten (DLine True)  = Just DEmpty
flatten (DLine False) = Just (DText 1 " ")
flatten DHardLine     = Nothing
flatten (DCat a b) =
  case flatten a of
    Nothing -> Nothing
    Just a' ->
      case flatten b of
        Nothing -> Nothing
        Just b' -> Just (DCat a' b')
flatten (DNest i d) =
  case flatten d of
    Nothing -> Nothing
    Just d' -> Just (DNest i d')
flatten (DUnion a _) = Just a
flatten (DAlign d) =
  case flatten d of
    Nothing -> Nothing
    Just d' -> Just (DAlign d')

group :: Doc -> Doc
group d =
  case flatten d of
    Nothing -> d
    Just f  -> DUnion f d

align :: Doc -> Doc
align d = DAlign d

hang :: Int -> Doc -> Doc
hang i d = align (nest i d)

indent :: Int -> Doc -> Doc
indent i d = text (replicate i ' ') <> align d

hsep :: [Doc] -> Doc
hsep []     = empty
hsep (d:ds) = foldl (<+>) d ds

vsep :: [Doc] -> Doc
vsep []     = empty
vsep (d:ds) = foldl (\a b -> a <> line <> b) d ds

hcat :: [Doc] -> Doc
hcat = foldl (<>) empty

vcat :: [Doc] -> Doc
vcat []     = empty
vcat (d:ds) = foldl (\a b -> a <> softline <> b) d ds

fillSep :: [Doc] -> Doc
fillSep []     = empty
fillSep (d:ds) = foldl (\a b -> a <> group line <> b) d ds

punctuate :: Doc -> [Doc] -> [Doc]
punctuate _ []     = []
punctuate _ [d]    = [d]
punctuate p (d:ds) = (d <> p) : punctuate p ds

enclose :: Doc -> Doc -> Doc -> Doc
enclose l r d = l <> d <> r

parens :: Doc -> Doc
parens = enclose (char '(') (char ')')

brackets :: Doc -> Doc
brackets = enclose (char '[') (char ']')

braces :: Doc -> Doc
braces = enclose (char '{') (char '}')

dquotes :: Doc -> Doc
dquotes = enclose (char '"') (char '"')

squotes :: Doc -> Doc
squotes = enclose (char '\'') (char '\'')

encloseSep :: Doc -> Doc -> Doc -> [Doc] -> Doc
encloseSep l r _ []     = l <> r
encloseSep l r s (d:ds) = group (l <> align (foldl (\a b -> a <> s <> b) d ds) <> r)

tupled :: [Doc] -> Doc
tupled = encloseSep (char '(') (char ')') (text "," <> line)

list :: [Doc] -> Doc
list = encloseSep (char '[') (char ']') (text "," <> line)

-- Layout engine

data SimpleDoc
  = SEmpty
  | SText String SimpleDoc
  | SLine Int SimpleDoc

fits :: Int -> Int -> [(Int, Doc)] -> Bool
fits w _ _ | w < 0 = False
fits _ _ [] = True
fits w col ((i, d) : rest) =
  case d of
    DEmpty      -> fits w col rest
    DText l _   -> fits (w - l) (col + l) rest
    DLine _     -> True
    DHardLine   -> True
    DCat a b    -> fits w col ((i, a) : (i, b) : rest)
    DNest j x   -> fits w col ((i + j, x) : rest)
    DUnion a _  -> fits w col ((i, a) : rest)
    DAlign x    -> fits w col ((col, x) : rest)

layout :: Int -> Int -> [(Int, Doc)] -> SimpleDoc
layout _ _ [] = SEmpty
layout width col ((i, d) : rest) =
  case d of
    DEmpty      -> layout width col rest
    DText l s   -> SText s (layout width (col + l) rest)
    DLine _     -> SLine i (layout width i rest)
    DHardLine   -> SLine i (layout width i rest)
    DCat a b    -> layout width col ((i, a) : (i, b) : rest)
    DNest j x   -> layout width col ((i + j, x) : rest)
    DUnion a b  ->
      if fits (width - col) col ((i, a) : rest)
      then layout width col ((i, a) : rest)
      else layout width col ((i, b) : rest)
    DAlign x    -> layout width col ((col, x) : rest)

renderSimple :: SimpleDoc -> String
renderSimple sd0 = concat (reverse (go sd0 []))
  where
    go SEmpty acc        = acc
    go (SText s r) acc   = go r (s : acc)
    go (SLine i r) acc   = go r (('\n' : replicate i ' ') : acc)

renderPretty :: Int -> Doc -> String
renderPretty width doc = renderSimple (layout width 0 [(0, doc)])

renderCompact :: Doc -> String
renderCompact doc = renderSimple (go [(0, doc)])
  where
    go [] = SEmpty
    go ((i, d) : rest) =
      case d of
        DEmpty      -> go rest
        DText _ s   -> SText s (go rest)
        DLine _     -> SLine 0 (go rest)
        DHardLine   -> SLine 0 (go rest)
        DCat a b    -> go ((i, a) : (i, b) : rest)
        DNest j x   -> go ((i + j, x) : rest)
        DUnion _ b  -> go ((i, b) : rest)
        DAlign x    -> go ((0, x) : rest)
