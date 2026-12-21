# Windows measurements

This directory contains historical measurements from [one Windows system](platform.json). Match the [binary identities](binaries.json) to the [samples](samples.jsonl) before comparing programs. Check the [optimization notes](optimization.md) and [benchmark plan](../PLAN.md) for interpretation.

The [comparison driver](../comparison.py) supports independent baseline builds. To repeat a comparison, supply a separate baseline checkout, install its build requirements and use `--baseline-root`, `--runs` and `--output-dir`. The archived revisions are experiment identifiers. The current source tree starts with a fresh history.
