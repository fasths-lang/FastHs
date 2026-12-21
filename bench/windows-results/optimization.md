# Interpreting the optimization runs

- [Batched matrix kernels](kuda-scale.jsonl) reuse a launch across independent matrices. Compare against sequential calls from the same measurement. Include packing costs for scattered tensors.
- [CUDA events](cuda-events.csv) and wall time have different boundaries. State whether transfers and synchronization are included. Read the [KUDA requirements](../../docs/KUDA.md) before running a GPU test.
- [Derivative inputs](ad-xyz.jsonl) cover a bounded numerical range. A direct quotient-rule expression may overflow or underflow at intermediate products even if the final result would be representable. Check [the API](../../docs/STUDIO.md) before changing formulas.

[Binary manifest](optimization-binaries.json)
