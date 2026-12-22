# Does the search select a uniform distribution?

Run `python3 dev/research/fkml/uniform_fit.py` from the repository root.
This slower experiment runs separately from `verify.sh`. For each sample
size, [the driver](uniform_fit.cpp) seeds mt19937_64 with 114 + n and draws
independent samples from U[−1,1]. It fits each sample twice, first with
all coefficients free, then with FKML location fixed at zero. This location
is the true median of the generating uniform. Fixing it does **not**
constrain the median of an asymmetric fitted distribution.

| n | Pairs | Uniform, all free | All-free budget stops | Uniform, location held | Both scores nonpositive |
|---:|---:|---:|---:|---:|---:|
| 16 | 48 | 44 | 0 | 0 | 4 |
| 64 | 48 | 24 | 2 | 0 | 7 |
| 256 | 48 | 24 | 0 | 0 | 12 |
| 1024 | 24 | 7 | 0 | 0 | 3 |

Uniform means the returned shapes both equal one exactly. At n = 64
there were 46 completed all-free fits. All held-location fits completed.
The search used tolerance 1e−6 and 10,000 evaluations per fit. Every
completed fit was uncertified and matched or beat its best feasible
uniform log likelihood within 1e−10.

[The limiting argument](contact.md) predicts an all-free probability
near 13.84% and zero with location held and both shapes free. The final
column counts score signs at the generating distribution on the same
samples. Even at n = 1024 the two all-free counts differ. With only 24
replicates there and no global guarantee, this pilot cannot distinguish
finite-sample effects from missed modes or validate the limiting rate.
See also the [direct likelihood improvements](review.md) for held location.
