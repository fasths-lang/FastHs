"""CPU-only negative controls for the optional extended CUDA benchmark."""
import struct
from pathlib import Path
from tempfile import TemporaryDirectory
import unittest
from unittest.mock import patch

import numpy as np

import kuda_scale as sweep


class ScaleChecks(unittest.TestCase):
    def test_process_order(self):
        keys = ["KUDA", "previous"]
        orders = [sweep.order(keys, r, True) for r in range(6)]
        self.assertEqual(orders[0], keys+["cuBLAS"])
        self.assertEqual(len(set(map(tuple, orders))), 6)
        for group in orders:
            self.assertCountEqual(group, keys+["cuBLAS"])
        self.assertEqual(sweep.order(keys[:1], 1, False), ["KUDA"])

    def test_generator_matches_sequential_fp32(self):
        for n in (1, 17, 32):
            for seed in (123, 456):
                state, seq = seed, []
                for _ in range(n*n):
                    state = (1664525*state+1013904223) & 0xffffffff
                    seq.append((state >> 8)*2.**-23-1)
                np.testing.assert_array_equal(sweep.uniform(n, seed).ravel(), np.float32(seq))

    def test_launch_timings(self):
        lines = [f"{n} {op} 20 0" for n in sweep.SMALL
                 for op in ("single", "serial", "queued", "packed")]
        self.assertEqual(sweep.parse(lines, 1, True)["64-packed"], [(20, 0)])
        for bad in (lines[1:], lines+lines[:1], [lines[0].replace("20", "-1")]+lines[1:],
                    [lines[0].replace("single", "other")]+lines[1:], lines[:-1]+lines[:1]):
            with self.assertRaises(ValueError):
                sweep.parse(bad, 1, True)
        old = [row for row in lines if "packed" not in row]
        self.assertEqual(len(sweep.parse(old, 1, True, True)), 12)
        with self.assertRaises(ValueError):
            sweep.parse(old, 1, True)

    def test_checkpoint_and_numerical_failures(self):
        with TemporaryDirectory() as directory:
            path = Path(directory)/"product.fhk"
            data = struct.pack("<4sIIIff", b"FHK1", 1, 1, 2, 1., 0.)
            path.write_bytes(data)
            (matrix,) = sweep.matrices(path, [(1, 2)])
            for bad in (data[:-1], data+b"x", data.replace(b"FHK1", b"FHK2")):
                path.write_bytes(bad)
                with self.assertRaises(ValueError):
                    list(sweep.matrices(path, [(1, 2)]))
        ref = matrix.astype(float)
        self.assertEqual(sweep.check(matrix, ref, 1024)["max"], 0.)
        for value in (2.e-4, np.inf, np.nan):
            with self.assertRaises(ValueError):
                sweep.check(np.array([[1., value]]), ref, 1024)
        with self.assertRaises(ValueError):
            sweep.check(np.array([[1., 5.e-4]]), ref, 4096)
        with self.assertRaises(ValueError):
            sweep.check(matrix.T, ref, 4096)

    def test_batch_matches_both_the_oracle_and_individual_jobs(self):
        x = np.arange(64, dtype=np.float32).reshape(64, 1)
        y = x + 1
        z = x*y
        jobs = [v.reshape(1, 1).copy() for v in z]
        with patch.object(sweep, "matrices", return_value=[x,y,z,*jobs]):
            self.assertEqual(sweep.validate_small(1, False)["max"], 0.)
            z[-1, 0] += 1
            with self.assertRaises(ValueError):
                sweep.validate_small(1, False)
            jobs[-1][0, 0] += 1
            # Equal but wrong products must also fail.
            for previous in (True, False):
                with self.assertRaises(ValueError):
                    sweep.validate_small(1, previous)


if __name__ == "__main__":
    unittest.main()
