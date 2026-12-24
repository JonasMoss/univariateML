# Parallel review of regular MLE proofs

The same normalization argument handles three Student regimes and smooth generalized error (GED). The common input is a local envelope for the density times one plus the squared score norm and Hessian norm. Rank, consistency, attainment and the estimator comparison retain their original proofs.

## Student

Write $t=1/\nu$ in the internal coordinates. For each truth, take a neighborhood where $f_q(x)\le C(1+x^2)^{-a}$, $\|s_q(x)\|^2\le B w(x)$ and $\|H_q(x)\|\le D w(x)$ with $w\ge1$. [scoreIdentities_of_weight](../../../lean/Asymptotics/Families/StudentRegular.lean#L591) applies [dominatedScore](../pair/score.md) with
$$
 W(x)=C(1+B+D) w(x)(1+x^2)^{-a}.
$$

| Module | Truth for score identities | Weight | Sufficient tail condition |
|---|---|---|---|
| [StudentRegular](../../../lean/Asymptotics/Families/StudentRegular.lean) | $\nu>2$ | $1+x^2$ | $a>3/2$ |
| [StudentHeavy](../../../lean/Asymptotics/Families/StudentHeavy.lean) | $\nu>1$ | $1+\lvert x\rvert$ | $a>1$ |
| [StudentSmallDf](../../../lean/Asymptotics/Families/StudentSmallDf.lean) | $\nu>0$ | $(1+x^2)^b$ | $b>0$, $a-b>1/2$ |

These domains overlap. The first two use convenient moment bounds. The last one lets the power depend on the truth and works even without a finite first absolute moment. Thus the first two thresholds are unnecessary for the **score identities** in this chart. The reported parameterizations and the permitted competitors still matter for the actual fits. In particular the result does not justify a standard deviation parameterization below the finite variance threshold.

[GED](smooth-review.md) uses a polynomial weight against an exponential envelope. The smooth theorem still assumes shape above two.

## Accounting

Nonblank source after removing comments against ea2a97166. All adapters and the Student helper count toward the totals. The first five families already paid for both shared modules and their imports.

| Scope | Before | After | Saved |
|---|---:|---:|---:|
| StudentRegular | 855 | 672 | 183 |
| StudentHeavy | 570 | 420 | 150 |
| StudentSmallDf | 503 | 355 | 148 |
| GedRegularMoments | 331 | 146 | 185 |
| This round of replacements | 2,259 | 1,593 | 666 |
| Previous five families | 3,111 | 1,889 | 1,222 |
| **All replacements** | **5,370** | **3,482** | **1,888** |

The [new intrinsic constructor](root.md) and its import add 58 code lines separately. Including them gives 608 fewer lines this round. The earlier independent intrinsic development stays outside this replacement comparison.

## Decisions

* Keep the [two-piece Student](two-piece-review.md) limit. Its density is differentiable across the moving join. Its score can fail to be differentiable there. The new square-root constructor handles the analytic estimate without that derivative. Full local coverage and VC obligations remain.
* The [repetition audit](repeats.md) points to Cauchy and Gumbel. Share local witnesses and preserve distinct comparisons for restricted estimators. Count only net reductions after both consumers build.
* For more smooth families, try changing the reference measure as in the [ratio examples](smooth-review.md). The existing theorem already permits this.

## Verification

The [source audit](../lean_compression.py) compares complete changed modules with ea2a97166, checks the original public theorem headers in the four new replacements, and verifies byte identity of the seven Student consumers and GED limit. See [counts](counts.txt). Counts exclude comments, blank lines and verification scripts. The historical CSV still describes the original snapshot.

The targeted Lean 4.36.0 build covers the following modules under Asymptotics.

* Intrinsic.ScoreChart, checked together with the existing ChartGaussian import.
* Families.StudentRegular, StudentHeavy, StudentSmallDf, StudentReported, StudentHeavyReported, StudentHeld, StudentNear, StudentSmallDfConfine, StudentHeldSmallDf and StudentNuisance.
* Families.GedRegularMoments and GedRegularLimit. The latter was also rebuilt against the updated StudentNear dependency.

Existing linter and deprecation warnings remain. This does not cover a full umbrella build, unrelated importers, or downstream GED shell, cusp and skew cases.

The [root](CheckRoot.lean), [Student](CheckStudent.lean) and [GED](CheckGed.lean) files print axiom dependencies. Compare [root](root-axioms.txt), [Student](student-axioms.txt) and [GED](ged-axioms.txt) outputs with the checked names using [verify.py](verify.py).

To reproduce in a configured checkout, run from dev/lean.

```sh
export LEAN_NUM_THREADS=1 OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1
nice -n 10 lake build Asymptotics.Intrinsic.ScoreChart Asymptotics.Intrinsic.ChartGaussian \
  Asymptotics.Families.StudentNear Asymptotics.Families.StudentHeldSmallDf \
  Asymptotics.Families.StudentNuisance Asymptotics.Families.GedRegularLimit
dir=../research/regular-mle/parallel
for part in Root Student Ged
do
  nice -n 10 lake env lean "$dir/Check$part.lean"
done
python3 -B "$dir/verify.py"
nice -n 10 python3 -B "$dir/../lean_compression.py" --check
nice -n 10 python3 -B "$dir/repeated.py" --check
```
