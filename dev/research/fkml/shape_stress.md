# Stress testing the FKML certification default

[Issue #114](https://github.com/JonasMoss/univariateML/issues/114) ·
[Research interface](certified.md) · [Paired replay](shape_stress.R)

## Default-budget replay

The automatic search at `532920b3f` certified a unique global maximum
for every fixed sample, using at most 90,388 of 100,000 nodes. Hybrid
certified 99. On those 99 both methods returned identical coefficients,
coefficient enclosures and likelihood bounds. The two searches share a
candidate and local proof. The separate high-precision checks below
test the local solution independently.

| Size | Automatic | Hybrid | Automatic retries | Largest automatic search |
|---:|---:|---:|---:|---:|
| 12 | 40/40 | 39/40 | 4 | 90,388 |
| 30 | 40/40 | 32/40 | 1 | 69,680 |
| 80 | 40/40 | 28/40 | 0 | 31,047 |

The five retries were the negative-shape contacts in the
[contact replay](#contact-replay). The earlier retries for seeds 81109
and 81120 now finish directly in 4,464 and 1,680 nodes. The
[shared budget test](test.R) checks seed 81004 with 44,916 nodes and
one fewer. A search that ends early must leave the global coefficients
uncertified.

### Fourteen recovered certificates

The four [smooth lower faces](lower_face.md) previously required a larger
budget. The other ten samples had no global certificate in the
[previous replay](#previous-lower-shape-replay).

| Seed | Sample size | Maximizer | Checks | Shape depth |
|---:|---:|---|---:|---:|
| 81018 | 30 | interior | 9,899 | 13 |
| 81028 | 80 | lower face | 24,503 | 12 |
| 81038 | 12 | interior | 14,785 | 17 |
| 81048 | 30 | lower face | 33,953 | 12 |
| 81053 | 80 | interior | 1,600 | 15 |
| 81054 | 80 | interior | 2,332 | 19 |
| 81058 | 80 | lower face | 15,910 | 12 |
| 81071 | 30 | maximum contact | 15,588 | 22 |
| 81087 | 80 | interior | 16,240 | 12 |
| 81088 | 80 | interior | 31,047 | 13 |
| 81090 | 80 | minimum contact | 3,800 | 22 |
| 81104 | 30 | interior | 6,096 | 21 |
| 81113 | 80 | interior | 2,120 | 18 |
| 81118 | 80 | lower face | 11,699 | 12 |

For seed 81090 the original contraction box was too wide to bound
curvature on the contact face. The [smaller box](local_fit.md)
verifies the two free scores, and [changing the Hessian basis](peaks.md#curvature-near-a-fitted-extreme)
preserves cancellation when checking the surrounding neighborhood.
Near the uniform corner the anchor solve starts with small support
gaps. The same interval tests apply to every proposed anchor.

For large spans the [profile calculation](conditional.md#eliminating-the-two-common-coordinates)
centers the rate direction near the sample cluster. The
[polygon sweep](affine_profile.md) refines the grouping and keeps the
intersection of the old and new competitive enclosures. The result
still covers separated conditional modes.

## Design

Run from the repository root. Set the first argument to 1 for a serial
replay. The second argument specifies replicates per family and size.

```sh
OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 Rscript dev/research/fkml/shape_stress.R 4 4 > stress.csv
OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 Rscript dev/research/fkml/shape_stress.R 4 4 oracle > replay.csv
```

The first command compares both searches and checks the 120 automatic
certificates. The second runs only the 14 rows above. It checks the
coefficient radii and the summed log density, then passes the original
binary64 sample to [the contact check](contact_check.py) at 50 digits
or [the smooth check](local_check.py) at 55 digits. All 14 independent
score solutions and their likelihoods were inside the certified
intervals. The four lower faces also had strictly negative inward
scores. Global exclusion comes from the interval worker.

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

## Previous lower shape replay

At `90a965a15` the automatic rule took [lower shape candidates](lower_face.md)
directly to hybrid. At 100,000 nodes automatic certified 106/120 and
hybrid certified 96/120. Both added seed 81068 and retained every
previous success. Replaying just the four remaining lower shape fits
with 500,000 nodes brought the combined automatic count to 110/120.
Seed 81090 lacked a local proof and nine other cases lacked global exclusion.

## Earlier results after extending contact certification

| Size | Samples | Strict shape-only | Hybrid | Automatic |
|---:|---:|---:|---:|---:|
| 12 | 40 | 34 | 38 | 38 |
| 30 | 40 | 34 | 31 | 36 |
| 80 | 40 | 30 | 26 | 31 |
| Total | 120 | 98 | 95 | 105 |

Automatic retained every previous success and all 95 current hybrid
certificates with identical estimates and intervals on joint successes.
Six samples still lacked a local certificate. Five fitted a shape at
−1 (81028, 81048, 81058, 81068 and 81118). The interval contraction
for the nearly uniform contact in 81090 failed. Nine others had local
proofs without verified global uniqueness. These 15 were uncertified in that run.

## Contact replay

The [double-contact bound](contact_fit.md#both-endpoints-in-contact)
certified all 36 span uniforms previously left without a local proof.
Two more uniform fits (81036 and 81099) had exhausted the candidate
budget. In each, an infeasible simplex vertex remained one rounding
step from its best feasible neighbor. Once the diameter meets tolerance,
the search now returns the best finite vertex for verification. It
cannot issue a certificate on that basis.

Allowing a negative shape opposite a single contact added five global
certificates. For seeds 81004, 81008, 81017, 81037 and 81067, the
shape-only attempt verified the local contact but stalled before
excluding all competitors. Hybrid completed each retry within the
shared budget. Run `Rscript dev/research/fkml/contact_sweep.R 30`
for independent high-precision checks of the contact scores and
likelihood. The [R tests](test.R) check the exact uniform parameters,
rounded feasibility, a one-node-short proof and a uniform candidate
with a superior nonuniform rival.

## Original default comparison

The following counts and timings refer to commit `35b7bede7`, before
the contact changes. Use that revision to reproduce this baseline.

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

### Original cost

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

### Original routing changes

* For seed 81055, grouping the minimum weakened the support constraint.
  Shape-only reached depth 31. Keeping both sample extremes in their
  own groups recovered the left contact in 1,420 checks. The hybrid
  proof took 24,602. The [grouping bound](affine_profile.md#grouping-observations-safely)
  applies to singleton groups with zero within-group variance.
* Seeds 81109 and 81120 stopped before exhausting the budget. Hybrid then completed both proofs. On seed 81109,
  the strict attempt needed 9,631 nodes and the retry 26,632.
  The original one-node-short test left the result uncertified at
  36,262 nodes.
* Explicit `shape_only=TRUE` forbids retries. The automatic rule preserves
  the preliminary likelihood bounds, the rank route from 1,000 observations
  and the stepped sweep when requested. The [interface](certified.md)
  describes how to inspect the search actually used.

## C++ library replay

The [in-process search](peaks.md#library-implementation) uses one budget
for proposals, derivative passes and profile nodes. Repeating
`Rscript dev/research/fkml/core_profile.R 2 all` on the same 120 draws
certified 120 unique maxima within 128,000 units each. Total counts
ranged from 2,522 to 93,939 (median 4,015). The median profile used
1,758 nodes. Five fits retried with the hybrid cover. Seed 81067 used
the most work, including 90,388 profile nodes. These numbers describe
the fixed panel, not a population success rate.

All 14 independent [interior](local_check.py) or [contact](contact_check.py)
replays passed. The mixture sample at seed 81090 illustrates two
distinct checks. A smaller box is needed to prove negative curvature
near the opposite support endpoint. After contraction, evaluating the
whole box directly gives a weak likelihood bound. Instead, evaluate
the face midpoint and bound the optimum above by its tangent on the
verified concave box. Intersect this interval with direct evaluation.
The search then closes in 3,800 profile nodes and 6,097 total units.
The separate likelihood interval at the rounded public representative
still accounts for any inward movement of the contact.
