module Main where

import qualified Data.Digest.CRC32 as C32
import qualified Codec.Compression.Zlib as Z
import qualified Data.UUID as U
import qualified Data.TOML as Toml
import qualified Data.Heap as H
import qualified Data.Graph as G
import qualified Data.Time.Calendar as Cal
import qualified Text.Pretty as P
import qualified Data.Trie as Tr
import qualified Data.Map as M
import qualified Crypto.Random as R
import Data.Word

main :: IO ()
main = withRegion (32 * 1024 * 1024) $ do
  -- 1. Data.Digest.CRC32 (official IEEE 802.3, Castagnoli, RFC 1950 test vectors)
  let c1 = C32.crc32Str "123456789" == (3421780262 :: Word32)   -- 0xCBF43926
      c2 = C32.crc32Hex "123456789" == "cbf43926"
      c3 = C32.crc32cStr "123456789" == (3808858755 :: Word32)  -- 0xE3069283
      c4 = C32.adler32Str "Wikipedia" == (300286872 :: Word32)  -- 0x11E60398
      -- Incremental streaming update matches one-shot
      c5 = C32.crc32Update (C32.crc32Str "1234") (map (\c -> fromIntegral (ord c)) "56789") == C32.crc32Str "123456789"
  print ("crc32", c1, c2, c3, c4, c5)

  -- 2. Codec.Compression.Zlib (RFC 1951 Deflate/Inflate, RFC 1950 Zlib, RFC 1952 Gzip)
  let sample = concat (replicate 40 "FastHs zero-malloc strict Haskell 2010! ")
      zBytes = Z.compressZlibStr sample
      gBytes = Z.compressGzipStr sample
      zOk = Z.decompressZlibStr zBytes == Right sample && length zBytes < length sample `quot` 4
      gOk = Z.decompressGzipStr gBytes == Right sample && length gBytes < length sample `quot` 4
      emptyOk = Z.decompressZlibStr (Z.compressZlibStr "") == Right "" &&
                Z.decompressGzipStr (Z.compressGzipStr "") == Right ""
      -- Corrupt trailer must be rejected
      badZ = case reverse zBytes of
               (b:rs) -> Z.decompressZlib (reverse ((b + 1) : rs))
               []     -> Right []
      corruptRejected = case badZ of { Left _ -> True; Right _ -> False }
  print ("zlib", zOk, gOk, emptyOk, corruptRejected)

  -- 3. Data.UUID (RFC 9562 v4, v5, v7)
  let v5Ex = U.uuidV5 U.namespaceDNS "www.example.org"
      -- RFC 9562 Appendix A / Python uuid.uuid5(uuid.NAMESPACE_DNS, "www.example.org")
      v5Ok = U.toString v5Ex == "74738ff5-5367-5958-9aee-98fffdcd1876" && U.version v5Ex == 5 && U.variant v5Ex == 2
      g0 = R.mkStdGen 42
      (u4, g1) = U.nextRandom g0
      (u7a, g2) = U.uuidV7At 1700000000000 g1
      (u7b, _)  = U.uuidV7At 1700000001000 g2
      u4Ok = U.version u4 == 4 && U.variant u4 == 2 && U.fromString (U.toString u4) == Just u4
      u7Ok = U.version u7a == 7 && U.variant u7a == 2 && u7a < u7b && U.fromBytes (U.toBytes u7a) == Just u7a
  print ("uuid", v5Ok, u4Ok, u7Ok)

  -- 4. Data.TOML (v1.0 tables, dotted keys, [[array_of_tables]], inline tables, multiline strings)
  let tomlSrc =
        "# FastHs config\n" ++
        "title = \"FastHs\"\n" ++
        "port = 8_080\n" ++
        "hex = 0xff\n" ++
        "pi = 3.14\n" ++
        "enabled = true\n" ++
        "tags = [\"strict\", \"fast\", \"zero-gc\"]\n" ++
        "point = { x = 10, y = 20 }\n" ++
        "\n" ++
        "[server.tls]\n" ++
        "cert = 'C:\\certs\\app.pem'\n" ++
        "banner = \"\"\"\nline1\nline2\"\"\"\n" ++
        "\n" ++
        "[[workers]]\n" ++
        "name = \"alpha\"\n" ++
        "threads = 4\n" ++
        "[[workers]]\n" ++
        "name = \"beta\"\n" ++
        "threads = 8\n"
      tomlOk =
        case Toml.parseToml tomlSrc of
          Left _ -> False
          Right tbl ->
            Toml.lookupPath ["title"] tbl == Just (Toml.TString "FastHs") &&
            Toml.lookupPath ["port"] tbl == Just (Toml.TInt 8080) &&
            Toml.lookupPath ["hex"] tbl == Just (Toml.TInt 255) &&
            Toml.lookupPath ["enabled"] tbl == Just (Toml.TBool True) &&
            Toml.lookupPath ["point", "x"] tbl == Just (Toml.TInt 10) &&
            Toml.lookupPath ["server", "tls", "cert"] tbl == Just (Toml.TString "C:\\certs\\app.pem") &&
            Toml.lookupPath ["server", "tls", "banner"] tbl == Just (Toml.TString "line1\nline2") &&
            (case Toml.lookupPath ["workers"] tbl of
               Just (Toml.TArray [Toml.TTable w1, Toml.TTable w2]) ->
                 M.lookup "name" w1 == Just (Toml.TString "alpha") &&
                 M.lookup "threads" w2 == Just (Toml.TInt 8)
               _ -> False)
      rtTbl = M.fromList [("name", Toml.TString "demo"), ("count", Toml.TInt 7),
                          ("net", Toml.TTable (M.fromList [("host", Toml.TString "127.0.0.1"), ("port", Toml.TInt 80)]))]
      tomlRtOk = Toml.parseToml (Toml.renderToml rtTbl) == Right rtTbl
  print ("toml", tomlOk, tomlRtOk)

  -- 5. Data.Heap (MinHeap, MaxHeap, union, heapSort)
  let nums = [9, 1, 5, 3, 7, 2, 8, 4, 6, 1] :: [Int]
      mh = H.fromList nums
      xh = H.fromListMax nums
      hOk = H.findMin mh == Just 1 && H.size mh == 10 &&
            H.toSortedList mh == [1, 1, 2, 3, 4, 5, 6, 7, 8, 9] &&
            H.heapSort nums == [1, 1, 2, 3, 4, 5, 6, 7, 8, 9] &&
            H.findMax xh == Just 9 && H.toDescList xh == [9, 8, 7, 6, 5, 4, 3, 2, 1, 1] &&
            H.toSortedList (H.union (H.fromList [10, 2 :: Int]) (H.fromList [5, 1])) == [1, 2, 5, 10]
  print ("heap", hOk)

  -- 6. Data.Graph (BFS, DFS, shortestPath, topSort, cycle, SCC, Dijkstra)
  let dag = G.fromEdges [(1, 2), (1, 3), (2, 4), (3, 4), (4, 5)] :: G.Graph Int
      cyc = G.fromEdges [(1, 2), (2, 3), (3, 1), (3, 4)] :: G.Graph Int
      wg  = G.fromWeightedEdges [("A", "B", 4), ("A", "C", 2), ("C", "B", 1), ("B", "D", 5), ("C", "D", 8), ("D", "E", 2)]
      gOk1 = G.bfs 1 dag == [1, 2, 3, 4, 5] &&
             G.shortestPath 1 5 dag == Just [1, 2, 4, 5] &&
             not (G.hasCycle dag) && G.hasCycle cyc &&
             G.topSort dag == Just [1, 2, 3, 4, 5] &&
             G.topSort cyc == Nothing
      sccs = G.scc cyc
      gOk2 = length sccs == 2 && any (\c -> length c == 3) sccs &&
             G.shortestWeightedPath "A" "E" wg == Just (10, ["A", "C", "B", "D", "E"])
  print ("graph", gOk1, gOk2)

  -- 7. Data.Time.Calendar (Howard Hinnant civil calendar, ISO-8601/RFC 3339)
  let d1 = Cal.Date 2024 2 29
      d2 = Cal.Date 1970 1 1
      dt = Cal.DateTime 2026 12 11 8 30 45
      calOk1 = Cal.isLeapYear 2024 && not (Cal.isLeapYear 1900) && Cal.isLeapYear 2000 &&
               Cal.isValidDate d1 && not (Cal.isValidDate (Cal.Date 2023 2 29)) &&
               Cal.dayOfWeek d2 == Cal.Thu && Cal.daysFromCivil d2 == 0 &&
               Cal.addDays 1 d1 == Cal.Date 2024 3 1 &&
               Cal.diffDays (Cal.Date 2025 1 1) (Cal.Date 2024 1 1) == 366
      isoStr = Cal.formatIso8601 dt
      calOk2 = isoStr == "2026-12-11T08:30:45Z" &&
               Cal.parseIso8601 isoStr == Just dt &&
               Cal.epochToUtc (Cal.utcToEpoch dt) == dt &&
               Cal.parseIso8601 "2026-12-11T16:30:45+08:00" == Just dt &&
               Cal.parseDate "2024-02-29" == Just d1
  print ("calendar", calOk1, calOk2)

  -- 8. Text.Pretty (Wadler-Leijen layout: wide single-line vs narrow multi-line)
  let doc = P.text "call" <> P.tupled [P.text "alpha", P.text "beta", P.text "gamma"]
      wide = P.renderPretty 80 doc
      narrow = P.renderPretty 15 doc
      pOk = wide == "call(alpha, beta, gamma)" &&
            narrow == "call(alpha,\n     beta,\n     gamma)"
  print ("pretty", pOk)

  -- 9. Data.Trie (prefix tree, prefixMatches, longestPrefix, delete)
  let tr0 = Tr.fromList [("app", 1), ("apple", 2), ("application", 3), ("banana", 4)] :: Tr.Trie Int
      tr1 = Tr.delete "apple" tr0
      trOk = Tr.size tr0 == 4 && Tr.lookup "apple" tr0 == Just 2 &&
             Tr.keysWithPrefix "app" tr0 == ["app", "apple", "application"] &&
             Tr.longestPrefix "applications" tr0 == Just ("application", 3) &&
             Tr.longestPrefix "apply" tr0 == Just ("app", 1) &&
             Tr.size tr1 == 3 && Tr.lookup "apple" tr1 == Nothing && Tr.lookup "application" tr1 == Just 3
  print ("trie", trOk)
