# Sharing population arguments across ordinary MLE proofs

## Automatic centering without a chart

[centered_of_reach](../../../lean/Asymptotics/Intrinsic/Centering.lean) uses no derivative or common support assumption. Let $Q$ consist of normalized nonnegative measurable densities relative to $\mu$, with $p\in Q$. Write $r=\sqrt p$ and $c(q)=2(\sqrt q-r)$. Let $J$ be a real linear isometry from $\mathbb R^d$ to $L^2(\mu)$ such that $Ju=\sqrt p\langle s,u\rangle$ almost everywhere for every $u$. Assume that for each $u$ and $\delta>0$, every sufficiently large $n$ admits $q\in Q$ with $\|\sqrt n c(q)-Ju\|<\delta$.

Normalization gives the exact identity
$$
\langle c(q),r\rangle=-\|\sqrt q-r\|^2.
$$
Every scaled chord is therefore in the closed half-space $\langle z,r\rangle\le0$. Lean proves the needed inequality by $2\sqrt{pq}\le p+q$. By reachability both $Ju$ and $-Ju$ are in this half-space, so $\langle Ju,r\rangle=0$. Using the frame representation gives
$$
E_p\langle s,u\rangle=0.
$$
This proof uses both signs. At a boundary with only one-sided reach, the half-space argument alone does not give equality.

[FirstChart.centered](../../../lean/Asymptotics/Intrinsic/Centering.lean) applies this result to the existing chart theorem. For the invertible coordinate map $B$, chart $H$ and frame $J$ in [FirstChart.gaussian](../../../lean/Asymptotics/Intrinsic/ChartGaussian.lean), supply `H.centered B J hj hl hq` for the centering argument. The existing theorem signature is unchanged. This removes a separate proof obligation without using a Hessian. Isotropy, local complexity and the fitting assumptions remain separate.

## Two uses of normalization

[Affinity](../../../lean/Asymptotics/Intrinsic/Affinity.lean) proves score centering by differentiating twice the affinity with the true law. The parameter lives in Euclidean space of any finite dimension. On a neighborhood $K$ of the truth $p$ assume positive normalized densities relative to $\mu$, measurable observation sections, and
$$
 Df_q(x)=f_q(x)s_q(x)^*,\qquad f_q(x)\|s_q(x)\|^2\le W(x),\qquad W\in L^1(\mu).
$$
The Lean statement also takes a measurable, integrable score at the truth under $P_p=f_p\mu$. This integrability already appears in both applications. Neither a Hessian nor measurability of all trial scores is required.

For each observation, differentiate $2\sqrt{f_q}$ by [doubledRootScore](../../../lean/Asymptotics/Intrinsic/ScoreChart.lean). The derivative norm is at most $\sqrt W$. Hence
$$
 A(q)=2\int\sqrt{f_p f_q}\,d\mu
$$
has derivative integrand bounded by $\sqrt{f_p}\sqrt W$, integrable by Cauchy–Schwarz. The inequality $2\sqrt{f_p f_q}\le f_p+f_q$ gives $A(q)\le 2=A(p)$. Evaluating the derivative at this interior maximum yields $0=DA(p)=E_p[s_p]^*$.

[Huber](../../../lean/Asymptotics/Families/HuberLocal.lean) and [two-piece normal](../../../lean/Asymptotics/Families/TwoPieceNormalLocal.lean) both take $W(x)=C e^{-a|x|}B^2(1+|x|)^4$ from the same estimates as their first-order likelihood proofs. This replaces the population centering step in actual free and held fits. Their stochastic limit proofs still use chaining. The full intrinsic Gaussian theorem would need additional complexity and coverage arguments.

The [moving-join calculation](two-piece-review.md) uses a different derivative. The score can fail to be differentiable at the join, but differentiating its weighted integral only at the truth allows an exceptional set of measure zero there. [lipschitzScore](../../../lean/Asymptotics/Basic/LipschitzScore.lean) gives the information identity in this case. The [four-dimensional test](CheckJoin.lean) takes the two-piece polynomial bounds as hypotheses. The concrete two-piece Student chart is a written application. Its existing limit remains in place.

## Changing the reference measure

Fix a reference law $P_r$ for the entire neighborhood. With $R_q=dP_q/dP_r$, the identity $D R_q=R_q s_q^*$ has the same form as the original density derivative. Normalization becomes $\int R_q\,dP_r=1$. If $R_q\le D$ and $\|s_q\|,\|H_q\|\le E$, [dominatedScore](../../../lean/Asymptotics/Basic/DominatedScore.lean) uses the single bound $D(1+E^2+E)$. An integrable square $E^2$ suffices under the probability law $P_r$.

| Family | Profile $E$ | Moment used |
|---|---|---|
| [Discrete Weibull](../../../lean/Asymptotics/Families/DiscreteWeibullMoments.lean) | $C(k+2)^N$ | order $2N$ |
| [Shifted Gompertz](../../../lean/Asymptotics/Families/ShiftedGompertzMoments.lean) | $C(1+\max(x,0))^2$ | order 4 |
| [Bhattacharjee](../../../lean/Asymptotics/Families/BhattMoments.lean) | $C(1+\lvert x\rvert)^4$ | order 8 |

See the [family constructions and checks](ratio-review.md). The reference law is a proof device. It may depend on the truth, is fixed when differentiating and never changes the estimator. This accounts for both counting and continuous observations with one theorem.

## Sharing between free and held fits

[Gumbel](../../../lean/Asymptotics/LocScale/Gumbel.lean) packages the regular concave likelihood once in source coordinates. [Cauchy](../../../lean/Asymptotics/Families/CauchyLocScale.lean) packages the score moments and exposes the interior and Hessian definitions so that [held-coordinate names](../../../lean/Asymptotics/Families/CauchyHeld.lean) can reduce to them. The score, mean Hessian and local expansion are facts about the truth. The estimator comparison depends on the fitted set. A maximizer on a slice need not maximize over the full model.

## Accounting

[Source audit](../lean_compression.py) · [Counts](counts.txt) · [Reviewed duplicates](../parallel/repeats.md)

Nonblank code lines after removing comments. The change compares the working tree with the [previous parallel pass](../parallel/counts.txt), preserving its historical inventory. The local files for Huber and two-piece normal had already been shortened once, so only their incremental difference is credited.

| Change | Lines saved |
|---|---:|
| Cauchy, including changes to parent | 388 |
| Gumbel, including changes to parent | 158 |
| Discrete Weibull | 102 |
| Shifted Gompertz | 104 |
| Bhattacharjee | 104 |
| Huber and two-piece normal centering | 86 |
| Affinity and import | −65 |
| Reachable directions and import | −66 |
| Extracted helper in DominatedScore | −14 |
| LipschitzScore and import | −97 |
| **Net this round** | **700** |

The targeted replacement ledger is 8,550 to 5,962 lines against ea2a97166. It charges all new shared proofs this round. Including the previous 58-line ScoreChart addition gives 6,020 lines, a reduction of 2,530. Neither comparison charges the earlier independent intrinsic research library or test files. In particular the 21-line incremental saving for affinity reuses an existing square-root lemma.

## Checks and limits

The combined import check verified 631 distinct declarations against the three standard axioms. The conditional polynomial specialization passed separately. This round alone has 287 checks on 284 distinct declarations including that specialization.

The [per-track verifier](verify.py) matches saved axiom reports against each Lean check in order. Only subsets of propext, Classical.choice and Quot.sound are permitted. The [combined test generator](combined.py) imports the union of the active endpoint checks from the three rounds. The conditional join test defines its own theorem and runs separately. The original pre-replacement pair test is historical.

Targeted Lean 4.36.0 checks covered the following modules under Asymptotics.

* Basic.DominatedScore, Basic.LipschitzScore, Intrinsic.Affinity and Intrinsic.Centering.
* Families.Huber and Families.TwoPieceNormal with suffixes Local, Expectation, Limit and Held, plus Families.TwoPieceNormalConfine.
* LocScale.Gumbel, Families.GumbelHeld, Families.CauchyLocScale and Families.CauchyHeld.
* Families.DiscreteWeibull, Families.ShiftedGompertz and Families.Bhatt with suffixes Moments and Limit, plus Families.DiscreteWeibullHeld and Families.BhattRank.

The verification reused compiled dependencies and includes a joint import check. It is not a clean build of the whole umbrella. Other consumers such as WeibullHeld, InvWeibullHeld, GEV and NIG were outside this build. Some existing style and deprecation warnings remain.

To reproduce from dev/lean in a configured checkout, build the imported targets and run the checks.

```sh
set -e
export LEAN_NUM_THREADS=1 OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1
dir=../research/regular-mle/reuse
check=$(mktemp --suffix=.lean)
python3 -B "$dir/combined.py" > "$check"
nice -n 10 lake build $(awk '/^import / {print $2}' "$check")
nice -n 10 lake env lean "$check"
nice -n 10 lake env lean "$dir/CheckJoin.lean"
python3 -B "$dir/verify.py"
nice -n 10 python3 -B "$dir/../lean_compression.py" --check
nice -n 10 python3 -B "$dir/../parallel/repeated.py" --check
```
