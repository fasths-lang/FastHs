module BuiltinLibs where

import qualified Data.Map as M
import qualified Data.Set as S
import qualified Data.IntMap as IM
import qualified Data.Sequence as Seq
import qualified Data.DList as DL
import qualified System.FilePath as FP
import Control.Monad.Trans
import Control.Monad.Trans.Reader
import Control.Monad.Trans.State
import Control.Monad.Trans.Writer
import Control.Monad.Trans.Except
import Control.Monad.Trans.Maybe
import qualified Text.Parsec as P
import Text.Parsec ((<|>))
import qualified Text.Regex as Rx
import Text.Regex ((=~))
import qualified Data.CSV as CSV
import qualified Data.Aeson as A
import Data.Aeson ((.=), (.:), (.:?), (.!=))
import qualified Data.Hex as Hex
import qualified Data.Base64 as B64
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Crypto.Hash.SHA512 as SHA512
import qualified Crypto.Hash.MD5 as MD5
import qualified Crypto.MAC.HMAC as HMAC
import qualified Crypto.KDF.PBKDF2 as PBKDF2
import qualified Crypto.Cipher.AES as AES
import qualified Crypto.Cipher.ChaCha20 as ChaCha
import qualified Network.URI as URI
import qualified System.Console.GetOpt as Opt

-- Custom JSON record test
data User = User String Int (Maybe String) deriving (Eq, Show)

instance A.ToJSON User where
  toJSON (User nm age mEmail) =
    A.object [ "name" .= nm, "age" .= age, "email" .= mEmail ]

instance A.FromJSON User where
  parseJSON = A.withObject "User" (\o -> do
    nm <- o .: "name"
    age <- o .: "age"
    em <- o .:? "email"
    return (User nm age em))

-- Parsec arithmetic calculator
exprP :: P.Parser Integer
exprP = P.chainl1 termP addOp
  where
    addOp = (P.symbol "+" >> return (+)) <|> (P.symbol "-" >> return (-))

termP :: P.Parser Integer
termP = P.chainl1 factorP mulOp
  where
    mulOp = (P.symbol "*" >> return (*)) <|> (P.symbol "/" >> return quot)

factorP :: P.Parser Integer
factorP = P.parens exprP <|> P.integer

main :: IO ()
main = withRegion (128 * 1024 * 1024) $ do
  -- 1. Containers & FilePath
  let m1 = M.fromList [("b", 2 :: Int), ("a", 1), ("c", 3)]
      m2 = M.insertWith (+) "b" 10 (M.delete "a" m1)
      s1 = S.fromList ([3, 1, 4, 1, 5, 9] :: [Int])
      s2 = S.intersection s1 (S.fromList [1, 5, 7])
      im = IM.insertWith (+) 10 5 (IM.fromList [(10, 2 :: Int), (20, 4)])
      sq = 1 Seq.<| (Seq.fromList ([2, 3] :: [Int]) Seq.|> 4)
      dl = DL.toList (DL.fromList ([1, 2] :: [Int]) <> DL.singleton 3 <> DL.snoc (DL.singleton 4) 5)
      fpOk = FP.normalise "/usr/local/../bin/./fhsi" == "/usr/bin/fhsi" &&
             FP.replaceExtension ("src" FP.</> "Main.hs") "ll" == "src/Main.ll"
  print (M.toList m2, S.toList s2, IM.lookup 10 im, Seq.toList sq, dl, fpOk)

  -- 2. Monad Transformers
  let trRes =
        runReader (evalStateT (runWriterT (runExceptT (do
          base <- lift (lift (lift ask))
          lift (lift (modify (+ base)))
          cur <- lift (lift get)
          lift (tell ["step:" ++ show cur])
          if cur > 10 then return cur else throwE "too small"
        ))) (5 :: Int)) (10 :: Int)
      mbRes = runMaybeT (do { x <- hoistMaybe (Just (20 :: Int)); y <- hoistMaybe (Just 22); return (x + y) })
  mbVal <- mbRes
  print (trRes, mbVal)

  -- 3. Parsec, Regex, CSV
  let pRes = P.parse (P.spaces >> exprP >>= \v -> P.eof >> return v) "<calc>" " (10 + 2 * 3) * 4 - 6 "
      rxOk = case Rx.compileRegex "[a-z]+-[0-9]+" of
               Right rx ->
                 map Rx.matchText (Rx.findAllRegex rx "id=foo-12, bar-345!") == ["foo-12", "bar-345"] &&
                 Rx.replaceAllRegex rx "X" "a-1 b-22" == "X X" &&
                 ("hello123" =~ "^[a-z]+[0-9]+$")
               Left _ -> False
      csvTxt = "name,note\nAlice,\"hi, \"\"world\"\"\"\nBob,ok"
      csvOk = case CSV.parseCSVRecords csvTxt of
                Right [r1, r2] -> M.lookup "note" r1 == Just "hi, \"world\"" && M.lookup "name" r2 == Just "Bob"
                _ -> False
  print (pRes, rxOk, csvOk)

  -- 4. JSON (Aeson), Base64, Hex
  let u = User "Ada" 36 (Just "ada@example.com")
      uEnc = A.encode u
      uDec = A.eitherDecode uEnc :: Either String User
      jsonEsc = A.eitherDecode "\"line1\\n\\u0041\\uD83D\\uDE00\"" :: Either String String
      jsonBad = case (A.decodeValue "01" :: Either String A.Value) of { Left _ -> True; Right _ -> False }
      b64Ok = B64.encodeBase64Str "foobar" == "Zm9vYmFy" &&
              B64.decodeBase64Str "Zm9vYmFy" == Right "foobar" &&
              B64.encodeBase64Str "foob" == "Zm9vYg==" &&
              B64.decodeBase64Str "Zm9vYg==" == Right "foob" &&
              B64.decodeBase64Bytes " Zm\t9v\nYm\rFy " == Right "foobar" &&
              B64.decodeBase64Bytes "Zm8" == Right "fo" &&
              B64.decodeBase64Bytes "Zh==" == Right "f" &&
              B64.decodeBase64Bytes "Zm9vYg===" == Right "foob" &&
              B64.decodeBase64Bytes "" == Right "" &&
              B64.decodeBase64Bytes "x" == Left "Data.Base64: invalid base64 length" &&
              B64.decodeBase64Bytes "AA=A" == Left "Data.Base64: invalid base64 character" &&
              B64.decodeBase64Bytes "AA-_" == Left "Data.Base64: invalid base64 character" &&
              B64.decodeBase64Url "AA-_" == Right [0,15,191] &&
              B64.decodeBase64Bytes "Zm9vYmFy+/8=" ==
                Right (primStrPoke (primStrPoke (primStrCopy (primStrAlloc 8) 0 "foobar") 6 (chr 251)) 7 (chr 255))
      hexOk = Hex.encodeHexStr "FastHs" == "466173744873" && Hex.decodeHexStr "466173744873" == Right "FastHs"
  print (uDec == Right u, fmap length jsonEsc == Right 8, jsonBad, b64Ok, hexOk)

  -- 5. Official NIST & RFC Crypto Test Vectors
  let sha256Ok =
        SHA256.sha256Hex "" == "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855" &&
        SHA256.sha256Hex "abc" == "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad" &&
        SHA256.sha224Hex "abc" == "23097d223405d8228642a477bda255b32aadbce4bda0b3f7e36c9da7"
      sha512Ok =
        SHA512.sha512Hex "abc" == "ddaf35a193617abacc417349ae20413112e6fa4e89a97ea20a9eeee64b55d39a2192992a274fc1a836ba3c23a3feebbd454d4423643ce80e2a9ac94fa54ca49f" &&
        SHA512.sha384Hex "abc" == "cb00753f45a35e8bb5a03d699ac65007272c32ab0eded1631a8b605a43ff5bed8086072ba1e7cc2358baeca134c825a7"
      md5Ok =
        MD5.md5Hex "" == "d41d8cd98f00b204e9800998ecf8427e" &&
        MD5.md5Hex "abc" == "900150983cd24fb0d6963f7d28e17f72" &&
        MD5.md5Hex "message digest" == "f96b697d7cb7938d525a2f31aaf161d0"
      hmacOk =
        HMAC.hmacSha256Hex "Jefe" "what do ya want for nothing?" == "5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843"
      pbkdf2Ok =
        PBKDF2.pbkdf2Sha256Hex "password" "salt" 1 32 == "120fb6cffcf8b32c43e7225256c4f837a86548c92ccc35480805987cb70be17b" &&
        PBKDF2.pbkdf2Sha256Hex "password" "salt" 2 32 == "ae4d0c95af6b46d32d0adff928f06dd02a303f8ef3c251dfd6e2d85a95474c43"
  print (sha256Ok, sha512Ok, md5Ok, hmacOk, pbkdf2Ok)

  -- 6. FIPS 197 AES-128 & AES-256 + CBC/CTR + RFC 8439 ChaCha20-Poly1305 AEAD
  let aesOk =
        case (Hex.decodeHex "2b7e151628aed2a6abf7158809cf4f3c",
              Hex.decodeHex "3243f6a8885a308d313198a2e0370734",
              Hex.decodeHex "000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f",
              Hex.decodeHex "00112233445566778899aabbccddeeff") of
          (Right k128, Right p128, Right k256, Right p256) ->
            case (AES.aesInit k128, AES.aesInit k256) of
              (Right ak128, Right ak256) ->
                let c128 = AES.aesEncryptBlock ak128 p128
                    d128 = AES.aesDecryptBlock ak128 c128
                    c256 = AES.aesEncryptBlock ak256 p256
                    d256 = AES.aesDecryptBlock ak256 c256
                    iv   = replicate 16 7
                    msg  = Hex.strToBytes "FastHs AES CBC & CTR verified!"
                    cbcOk = case AES.aesCbcEncrypt ak256 iv msg of
                              Right ct -> AES.aesCbcDecrypt ak256 iv ct == Right msg
                              Left _   -> False
                    ctrOk = case AES.aesCtrCrypt ak128 iv msg of
                              Right ct -> AES.aesCtrCrypt ak128 iv ct == Right msg
                              Left _   -> False
                in Hex.encodeHex c128 == "3925841d02dc09fbdc118597196a0b32" &&
                   d128 == p128 &&
                   Hex.encodeHex c256 == "8ea2b7ca516745bfeafc49904b496089" &&
                   d256 == p256 && cbcOk && ctrOk
              _ -> False
          _ -> False
      chachaOk =
        -- RFC 8439 Section 2.8.2 AEAD test vector
        case (Hex.decodeHex "808182838485868788898a8b8c8d8e8f909192939495969798999a9b9c9d9e9f",
              Hex.decodeHex "070000004041424344454647",
              Hex.decodeHex "50515253c0c1c2c3c4c5c6c7") of
          (Right k, Right nonce, Right aad) ->
            let pt = Hex.strToBytes "Ladies and Gentlemen of the class of '99: If I could offer you only one tip for the future, sunscreen would be it."
            in case ChaCha.aeadEncrypt k nonce aad pt of
                 Right (ct, tag) ->
                   let badTag = (head tag + 1) : tail tag
                   in Hex.encodeHex tag == "1ae10b594f09e26a7e902ecbd0600691" &&
                      ChaCha.aeadDecrypt k nonce aad ct tag == Right pt &&
                      case ChaCha.aeadDecrypt k nonce aad ct badTag of { Left _ -> True; Right _ -> False }
                 Left _ -> False
          _ -> False
  print (aesOk, chachaOk)

  -- 7. Network.URI & System.Console.GetOpt
  let uriOk =
        case URI.parseURI "https://example.com:8080/api/v1?q=hello+world&n=42#top" of
          Right u0 ->
            URI.showURI u0 == "https://example.com:8080/api/v1?q=hello+world&n=42#top" &&
            URI.parseQuery (URI.uriQuery u0) == Right [("q", "hello world"), ("n", "42")] &&
            URI.urlDecode (URI.urlEncode "a b/c?d=1") == Right "a b/c?d=1"
          Left _ -> False
      optDescrs =
        [ Opt.Option ['v'] ["verbose"] Opt.NoArg "enable verbose output"
        , Opt.Option ['o'] ["output"]  (Opt.ReqArg "FILE") "output path"
        ]
      (pOpts, pArgs, pErrs) = Opt.getOpt Opt.Permute optDescrs ["-v", "--output=out.bin", "in.hs"]
      optOk = Opt.hasOpt "verbose" pOpts && Opt.lookupOpt "output" pOpts == Just "out.bin" &&
              pArgs == ["in.hs"] && null pErrs
  print (uriOk, optOk)
