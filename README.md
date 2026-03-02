# elastic-hashtables

Haskell implementation of **elastic hashing** and **funnel hashing** from the paper
[*Optimal Bounds for Open Addressing Without Reordering*](https://arxiv.org/abs/2501.02305)
by Martín Farach-Colton, Andrew Krapivin, and William Kuszmaul (FOCS 2024).

The paper disproves a central conjecture from Yao's 1985
*Uniform Hashing is Optimal* — showing that open-addressed hash tables
without reordering can achieve far better probe complexity than previously
thought possible. See the
[Quanta Magazine article](https://www.quantamagazine.org/undergraduate-upends-a-40-year-old-data-science-conjecture-20250210/)
for an accessible overview.

Two algorithms are introduced:

- **Funnel hashing** — a greedy, multi-level structure achieving
  O(log² δ⁻¹) worst-case expected probes, where δ is the free-slot ratio.
  Keys flow through geometrically shrinking levels before reaching overflow
  buckets.
- **Elastic hashing** — achieves the optimal O(log δ⁻¹) worst-case expected
  probes using power-of-two-choices routing across virtual subarrays.
  Named "elastic" because the algorithm probes far down the table before
  snapping back to its final position.

This library implements both with fingerprint metadata bytes for
cache-friendly probing, single-hash derivation (one `hashWithSalt` call per
operation), and power-of-2 sizing for branchless index computation.
Benchmarked against the standard
[hashtables](https://hackage.haskell.org/package/hashtables) package.

## Benchmarks

All times are wall-clock for N sequential operations on `Int -> Int` tables. Measured with [tasty-bench](https://hackage.haskell.org/package/tasty-bench) on GHC 9.10.3.

![Benchmark results](bench/results.svg)

### N = 10,000

| Implementation | insert | lookup-hit | lookup-miss | delete |
|----------------|-------:|-----------:|------------:|-------:|
| HT-Basic       | 244 μs |     111 μs |      133 μs | 316 μs |
| HT-Cuckoo      | 566 μs |     220 μs |      387 μs | 374 μs |
| HT-Linear      | 543 μs |     337 μs |      432 μs |  54 μs |
| Funnel          | 690 μs |     322 μs |      620 μs | 592 μs |
| **Elastic**     | **125 μs** | **99 μs** | **79 μs** | **126 μs** |

### N = 100,000

| Implementation | insert | lookup-hit | lookup-miss | delete |
|----------------|-------:|-----------:|------------:|-------:|
| HT-Basic       | 3.67 ms |   1.86 ms |    1.51 ms | 3.91 ms |
| HT-Cuckoo      | 7.45 ms |   4.21 ms |    4.02 ms | 3.87 ms |
| HT-Linear      | 12.8 ms |   5.68 ms |    6.46 ms | 1.14 ms |
| Funnel          | 9.68 ms |   5.37 ms |    8.67 ms | 7.19 ms |
| **Elastic**     | **2.44 ms** | **1.86 ms** | **2.05 ms** | **2.49 ms** |

### Running benchmarks

```bash
stack bench --benchmark-arguments='--csv bench/results.csv'
./bench/plot.py bench/results.csv
```
