"""Keep execution counts separate from reconstruction of the expected inputs."""
from pathlib import Path
import sys
import unittest

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import corpus

TOTALS = {"valid": 12, "negative": 10, "parser": 14}


class CorpusTests(unittest.TestCase):
    def test_recorded_cli_digest_and_ghc_observations(self):
        # Frozen from matching real individual and batch GHC runs on seed 419.
        expected = corpus.reconstruct(419, TOTALS, 1, 0)
        self.assertEqual(expected["digest"], "983a5ee54dfad5079f66774ffc2e7b8b733510193f05fbb2077400038c02b225")
        self.assertEqual(expected["expected_ghc_sha256"],
                         "c3ea069799a2b1b95ae0b2b6936d8942f40df1d109da3f4bc05cf7531ee30687")
        row = dict(expected, **TOTALS, seed=419, totals=TOTALS, shards=1, shard_index=0,
                   ghc=dict(tested=11, observations_sha256=expected["expected_ghc_sha256"]))
        corpus.audit(row, 419, TOTALS, 1, 0)
        for changes in (dict(seed=420), dict(digest="0"*64), dict(coverage={}), dict(distinct_shapes={}),
                        dict(negative=9), dict(ghc=dict(tested=11, observations_sha256="a"*64))):
            with self.subTest(changes=changes), self.assertRaises(ValueError):
                corpus.audit(dict(row, **changes), 419, TOTALS, 1, 0)

    def test_sharding_preserves_unique_sources(self):
        full = {k: set() for k in TOTALS}
        split = {k: set() for k in TOTALS}
        corpus.reconstruct(419, TOTALS, 1, 0, full)
        for i in range(3):
            corpus.reconstruct(419, TOTALS, 3, i, split)
        self.assertEqual(full, split)
        self.assertEqual({k: len(v) for k, v in split.items()}, TOTALS)
