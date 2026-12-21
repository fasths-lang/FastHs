# FastHs and Rattle on one machine

The [first run](race-20261220/a.json) and [second run](race-20261220/b.json) were recorded on December 20, 2026. Both use the same historical compiler IR. The table reports FastHs time divided by Rattle time for each workload. A ratio below one means FastHs used less time.

Each cell compares the medians of 45 samples per implementation at a fixed size. The summary gives equal weight to all eleven workloads by using a geometric mean. The single-core compute times exclude compiler startup. They apply to the archived builds and inputs only.

| Kernel | Small A | Small B | Large A | Large B |
|---|---:|---:|---:|---:|
| collatz | 0.8668 | 0.8651 | 0.8517 | 0.8494 |
| gcd | 1.0190 | 1.0196 | 0.9958 | 0.9719 |
| sieve | 1.1392 | 1.1472 | 1.0327 | 1.0475 |
| dot | 0.4013 | 0.3998 | 0.2142 | 0.2189 |
| histogram | 1.0007 | 1.0162 | 0.9315 | 0.9355 |
| levenshtein | 0.8797 | 0.8638 | 0.8289 | 0.8393 |
| matrix | 1.0019 | 1.0188 | 0.7520 | 0.7756 |
| sort | 0.8039 | 0.8072 | 0.6253 | 0.6034 |
| integral | 0.9837 | 0.9977 | 0.8922 | 0.8893 |
| pipeline | 0.6560 | 0.6368 | 0.1656 | 0.1610 |
| lower_bound | 1.0057 | 0.9987 | 0.9712 | 0.9657 |
| **Geometric mean** | 0.8581 | 0.8579 | 0.6566 | 0.6556 |
| **FastHs wins** | 6/11 | 7/11 | 10/11 | 10/11 |

The sieve was slower at both large-input runs. The dot product has an outsized effect on the aggregate. Removing it gives large-input ratios of 0.7344 and 0.7316. Small inputs have a different ranking.

## Check the numbers

~~~sh
python3 bench/rattle/score.py bench/rattle/race-20261220/a.json --pair bench/rattle/race-20261220/b.json
~~~

The [scorer](score.py) checks sample independence, the compiler identity and four thresholds in each run. The large ratio must be at most 0.90, the large ratio without the dot product at most 0.95, the large win count at least seven and the small ratio at most 1.00. A passing pair qualifies for this experiment only. See the [run instructions](README.md) to measure a different machine.
