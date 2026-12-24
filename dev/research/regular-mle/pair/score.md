# One information identity for Slash, skew normal and skew Student

[Shared proof](../../../lean/Asymptotics/Basic/DominatedScore.lean) · [Slash](../../../lean/Asymptotics/Families/SlashMoments.lean) · [Skew normal](../../../lean/Asymptotics/Families/SkewNormalInteriorMoments.lean) · [Skew Student](../../../lean/Asymptotics/Families/SkewStudentMoments.lean)

The common step is earlier than the Gaussian limit. All three models already expose the Hessian and have downstream proofs that consume its mean. We can construct the score identities once and keep those proofs, including skew normal at zero slant. This is a separate route from [dominatedC1](README.md). The [C1 envelope ledger](coverage.md) still counts these as written C1 candidates.

## The theorem

Let $p$ be the truth in a finite-dimensional Euclidean parameter space, $K$ a neighborhood of $p$, $\mu$ a fixed measure and $P=f_p\mu$. The Lean theorem `dominatedScore` takes measurable observation sections of $f_q$ and $s_q$ for each parameter $q\in K$ and of $H_p$ at the truth. For every $q\in K$ assume nonnegative normalized densities and, at every observation, the Fréchet derivatives
$$
 Df_q[h]=f_q\langle s_q,h\rangle,\qquad Ds_q[h]=H_qh.
$$
Require a single $W\in L^1(\mu)$ with
$$
 f_q(x)\big(1+\|s_q(x)\|^2+\|H_q(x)\|\big)\le W(x)\qquad(q\in K).
$$
The result gives integrability of the score, its outer product and the Hessian under $P$, together with
$$
 E_P s_p=0,\qquad E_P H_p=-E_P[s_p\otimes s_p].
$$

The same trial $q$ occurs in all factors of the bound. This permits compensation between density and derivative sizes. It does not require a fourth moment, a continuous Hessian, or invertible information. The original likelihood arguments still use their own continuity, rank and consistency results.

**Proof.** The envelope bounds the norm of the first derivative since $t\le1+t^2$ for $t\ge0$. Differentiate the normalizing integral at every interior point of $K$. Its derivative vanishes. Commuting the inner product with the integral gives $\int f_qs_q\,d\mu=0$ near $p$. Now differentiate that identity at $p$. The derivative is $f_q(H_q+s_q\otimes s_q)$, again bounded by $W$ since $\|s\otimes s\|=\|s\|^2$. Separate the two integrals using their individual integrability. The lemmas `ScoreIdentities.coord_sq` and `ScoreIdentities.matrix` recover coordinate second moments and the library's matrix representation in any dimension.

| Family | Density bound | Bound on each of squared score and Hessian norm | Choice of $W$ |
|---|---|---|---|
| Slash | $C(1+x^2)^{-a}$, $a>1/2$ | $B$ | $C(1+2B)(1+x^2)^{-a}$ |
| Skew normal | $Ce^{-cx^2}$, $c>0$ | $B(1+x^{32})$ | $C(1+2B)(1+x^{32})e^{-cx^2}$ |
| Skew Student | $C(1+x^2)^{-a}$ | $B(1+x^2)^b$, $b>0$ | $C(1+2B)(1+x^2)^{-(a-b)}$ |

For skew Student, the [local envelopes](../../../lean/Asymptotics/Families/SkewStudentMoments.lean#L30) give $a>1/2$ and allow any $b>0$. Choose $b=(a-1/2)/2$. The common bound then has tail order $|x|^{-2(a-b)}$, integrable since $a-b>1/2$. The same argument works for every positive degree of freedom. The margin can shrink as the degrees of freedom tend to zero. No uniform margin across all truths is needed.

Only the physical domain supplies the measurability lemmas here. In the shared proof each differentiation takes place at an interior point of $K$, so all observation measurability arguments can stay inside $K$. The unrestricted interior fit still requires $\nu>1$. The [held-df theorem](../../../lean/Asymptotics/Families/SkewStudentLimit.lean#L139) allows every fixed $\nu>0$.

For skew normal the proof of the mean identity now works at every admissible truth, just as the original did. At zero slant the full score has a null direction. The [held theorem](../../../lean/Asymptotics/Families/SkewNormalInteriorLimit.lean#L217) restricts the identity before requiring positive information. It still requires holding location or slant. This gives no unrestricted Gaussian theorem at zero slant.

## Measurement

The baseline is ea2a97166. Count nonblank code lines after removing comments. Charge the entire new Basic module and its umbrella import. All three limit files and SkewStudentBound remain byte-identical. All original public theorem statements in the moment files remain available. The removed definitions and lemmas were private.

| Source | Before | After | Saved |
|---|---:|---:|---:|
| SlashMoments | 368 | 184 | 184 |
| SkewNormalInteriorMoments | 402 | 226 | 176 |
| SkewStudentMoments | 321 | 140 | 181 |
| DominatedScore and import | 0 | 144 | −144 |
| **Total** | **1,091** | **694** | **397** |

The saving is 36.4% on these modules. Combining the two independent replacements gives 1,222 lines saved across the five families after shared costs. This comparison excludes the independent Intrinsic development.

## Reproduction

Run from dev/lean.

```sh
export LEAN_NUM_THREADS=1
lake build Asymptotics.Families.SlashLimit Asymptotics.Families.SkewNormalInteriorLimit Asymptotics.Families.SkewStudentLimit
lake env lean ../research/regular-mle/pair/CheckScore.lean
lake env lean ../research/regular-mle/pair/CheckSkewStudent.lean
python3 -B ../research/regular-mle/lean_compression.py --check
```

Lean 4.36.0 checked Basic.DominatedScore, SlashMoments, SkewNormalInteriorMoments, SkewStudentMoments, SlashLimit, SkewNormalInteriorLimit and SkewStudentLimit. The [72 checks](CheckScore.lean) cover the shared lemmas and public theorems in both pairs of family modules, including the zero-slant results. The [output](score-axioms.txt) reports only propext, Classical.choice and Quot.sound. The [skew Student checks](CheckSkewStudent.lean) repeat the shared theorem and cover 40 family theorems, including the four-dimensional fit and held coordinates. Their [output](skew-student-axioms.txt) has the same three axioms. Existing family style warnings remain. The umbrella, SkewStudentBound and separate SkewStudentNormalCDF, SkewStudentNormalInformation and Twopiece2HalfJoint consumers were not rebuilt.
