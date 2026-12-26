# Stress testing the FKML certification default

[Issue #114](https://github.com/JonasMoss/univariateML/issues/114) ·
[Research interface](certified.md) · [Paired replay](shape_stress.R)

Use the [shape-only search](affine_profile.md) first for ordinary samples
and let hybrid use the remaining nodes if the first proof stalls. Two
samples that hybrid certified were missed by strict shape-only. At the
same budget, ten samples went the other way. The default aims to retain
certificates. A retry costs time and has fewer nodes available than a
fresh hybrid run.

## Design

Run from the repository root. Set the first argument to 1 for a serial
replay. The second argument specifies replicates per family and size.

```sh
OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 Rscript dev/research/fkml/shape_stress.R 4 4 > stress.csv
```

Both searches receive the same unsorted sample, tolerance $10^{-10}$
and 100,000 nodes. Warm the worker once and alternate which method runs
first between replicates. Use seeds 81001 through 81120 with family
varying fastest, then size, then replicate. The families in order are
normal, logistic, FKML with shapes $(0.5,0.5)$, $(0.15,0.8)$, $(1,0.4)$,
$(-0.15,-0.15)$, $(0.25,-0.35)$ and $(-0.7,0.1)$, uniform, and a
symmetric mixture of unit normals centered at $-2$ and $2$.
The first 60 samples helped diagnose the endpoint grouping problem.
The second 60 exposed the need for a retry. These are regression cases,
so the frequencies below do not estimate performance on unseen data.

## Results

| Size | Samples | Strict shape-only | Hybrid | Automatic |
|---:|---:|---:|---:|---:|
| 12 | 40 | 8 | 8 | 8 |
| 30 | 40 | 27 | 23 | 28 |
| 80 | 40 | 25 | 21 | 26 |
| Total | 120 | 60 | 52 | 62 |

The script checks that both automatic and hybrid calls report ordered,
overlapping likelihood intervals, including when certification fails.
For joint successes it requires identical coefficient estimates, bounds
and log likelihood enclosures. It checks the budget, verifies that
shape-only proofs avoid nuisance splits, and reruns strict mode on
retries to confirm the first attempt's node count. The strict column
counts automatic successes before retry. All 52 hybrid successes were
retained. Nine additional certificates came from hybrid budget failures
and one from an inconclusive edge check. Both algorithms share the
candidate search and local verification, so agreement is a consistency
check.

Of the 58 unresolved samples, 49 stopped before a local certificate
was returned. Increasing the subdivision budget alone cannot help
those cases. The other nine had a local proof without verified global
uniqueness. None was promoted to a global result.

## Cost

The choice favors certificate coverage. Measured once per method
with four concurrent processes, the sum of elapsed call times was
198.5 seconds for automatic and 163.4 seconds for hybrid. The
automatic call was faster on 47 of 52 joint successes. There were
11 retries, including the two recovered certificates. The extra
strict replays used to check retry accounting are outside the timings.

| Outcome | Samples | Automatic seconds | Hybrid seconds |
|---|---:|---:|---:|
| Both certified | 52 | 75.8 | 95.9 |
| Automatic alone certified | 10 | 55.2 | 32.5 |
| Neither certified | 58 | 67.5 | 35.0 |

These are sums of individual elapsed times, not the duration of the
parallel run. Node costs vary substantially between methods. A fixed
node limit does not impose a time limit.

## What changed

* For seed 81055, grouping the minimum weakened the support constraint.
  Shape-only reached depth 31. Keeping both sample extremes in their
  own groups recovered the left contact in 1,420 checks. The hybrid
  proof took 24,602. The [grouping bound](affine_profile.md#grouping-observations-safely)
  applies to singleton groups with zero within-group variance.
* Seeds 81109 and 81120 stopped before exhausting the budget. Hybrid then completed both proofs. On seed 81109,
  the strict attempt needed 9,631 nodes and the retry 26,632.
  The [one-node-short test](test.R) checks that 36,262 nodes leave the
  result uncertified and that the likelihood enclosure remains valid.
* Explicit `shape_only=TRUE` forbids retries. The automatic rule preserves
  the preliminary likelihood bounds, the rank route from 1,000 observations
  and the stepped sweep when requested. The [interface](certified.md)
  describes how to inspect the search actually used.
