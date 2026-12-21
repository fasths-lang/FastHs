module Main where
import qualified Data.Media.Buffer as B
import qualified Data.Media as P
import qualified Graphics.ThreeD as G

check :: Bool -> Effect [Console] ()
check b = if b then printInt 1 else panic "buffer check"

get :: Maybe Str -> Str
get (Just s) = s
get _ = panic "invalid test"

repeatMix :: B.Buffer -> B.Source -> B.Source -> Int -> Effect [State] ()
repeatMix buf x y n =
  if n == 0 then return ()
  else do
    ok <- B.mixPCM16 buf x y
    if ok then repeatMix buf x y (n-1) else panic "mix"

main :: Effect [Console,FileSystem,State] ()
main = B.withBuffer 4194304 8 $ \buf -> do
  let a = "abcdefgh"
      b = "ijklmnop"
      x = B.Current buf
      y = B.Bytes b
  z <- B.freeze buf
  ok <- B.load buf a
  copy <- B.freeze buf
  pm <- B.premultiply buf x
  pmBytes <- B.freeze buf
  let pa = get (P.premultiplyRGBA a)
  check (ok && pm && strEq copy a && strEq pmBytes pa && B.size buf == 8)
  r <- B.new 8
  v <- B.premultiply r y
  both <- B.over r x (B.Current r)
  out <- B.freeze r
  check (v && both && strEq out (get (P.overRGBA pa (get (P.premultiplyRGBA b)))))
  let bg = get (P.premultiplyRGBA b)
      fused = get (P.overStraightRGBA a bg)
  _ <- B.load r bg
  merged <- B.overStraight r (B.Bytes a) (B.Current r)
  invalid <- B.overStraight r (B.Bytes "bad") (B.Current r)
  result <- B.freeze r
  check (merged && not invalid && strEq fused out && strEq result out)
  check (P.overStraightRGBA "bad" "bad" == Nothing && P.overStraightRGBA a "" == Nothing &&
         strLen (get (P.overStraightRGBA "" "")) == 0)
  wrong <- B.load r "x"
  wrong2 <- B.mixPCM16 r x (B.Bytes "x")
  wrong3 <- B.affineXYZ r x a
  keep <- B.freeze r
  check (not (wrong || wrong2 || wrong3) && strEq out keep)
  B.clear buf
  first <- B.readByte buf 0
  s <- B.foldBytes (\t _ w -> t+w) 0 buf
  check (first == 0 && s == 0 && strLen z == 8 && ord (strAt z 7) == 0 && strEq copy a)
  run <- B.mixPCM16 buf (B.Bytes a) y
  doubled <- B.mixPCM16 buf x x
  res <- B.freeze buf
  let ab = get (P.mixPCM16 a b)
  check (run && doubled && strEq res (get (P.mixPCM16 ab ab)))
  let xyz = G.packedXYZ (G.cloud 11 (\i -> G.V (fromIntegral i) 2 3))
      m = G.matrixBytes (G.translation (G.V 1 2 3))
  cloud <- B.new (strLen xyz)
  _ <- B.load cloud xyz
  moved <- B.affineXYZ cloud (B.Current cloud) m
  xyz2 <- B.freeze cloud
  check (moved && strEq xyz2 (get (P.affineXYZ xyz m)))
  empty <- B.new 0
  B.clear empty
  yes <- B.premultiply empty (B.Bytes "")
  no <- B.mixPCM16 empty (B.Bytes "") (B.Bytes "12")
  none <- B.freeze empty
  check (yes && not no && strLen none == 0)
  -- Reusing the destination for this many samples cannot fit if each
  -- operation allocates a fresh 64 KiB buffer. Both sources are stable.
  let grow n s = if n == 0 then s else grow (n-1) (strAppend s s)
      chunk = grow 13 a
      src = B.Bytes chunk
  B.withBuffer 98304 65536 $ \dst -> do
    let batches i = if i == 0 then return () else repeatMix dst src src 64 >> batches (i-1)
    batches 16
    total <- B.foldBytes (\t i k -> t+k*(1+andI i 255)) 0 dst
    check (total == 1606385664)
  B.writeTo 1 empty
