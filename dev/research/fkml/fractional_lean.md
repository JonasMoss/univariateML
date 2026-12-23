# Fractional FKML endpoints in Lean

[Issue #114](https://github.com/JonasMoss/univariateML/issues/114) ·
[Pointwise estimator laws](asymptotics.md) · [Contact edges](contact.md)

For shapes $(0.6,0.9)$ the two outward endpoint shifts have different
scales. Multiply the left shift by $0.6 n^{0.6}/\sigma_0$ and the right
by $0.9 n^{0.9}/\sigma_0$. Lean proves independent limiting roots for
the **centered power scores** on the same sample. The theorem also
applies to approximate fits under the residual test below. The remaining
step for the FKML MLE is to verify that test for the full fit.

## What is optimized

Write $t\in(1/2,1)$ for the shape on this side and $r\in[-1,1]$
for the opposite shape. For a uniform $p$ use $p$ on the left and
$1-p$ on the right. With the resulting oriented probability $u$, the
distance from the true endpoint in units $\sigma_0/t$ is

$$
 X=u^t+t\frac{1-(1-u)^r}{r}.
$$

Use $-\log(1-u)$ for the quotient at $r=0$. Set $\alpha=1/t$,
$D_i=n^t X_i$ and $C_n=n^{1-t}E[X^{-1}]$. For an outward shift
$z$ on the scaled axis the compensated log criterion is

$$
 L_n(z)=(\alpha-1)\left[\sum_i\log(1+z/D_i)-zC_n\right],
 \qquad z>-\min_i D_i.
$$

The likelihood ratio is zero outside this interval. The population
centering and the gaps use truth, so this is an oracle statistic.
For every nonempty sample of positive distances, the unique maximizer
solves $\sum_i(D_i+z)^{-1}=C_n$. The minimum shifted distance lies
between $1/C_n$ and $n/C_n$, giving a finite bracket even with ties.

## Checked results

All source links refer to modules in
[Asymptotics/Families](../../lean/Asymptotics/Families/).

| Result | Lean entry point |
|---|---|
| The gap CDF and density are asymptotic to $x^\alpha$ and $\alpha x^{\alpha-1}$ at zero. | [gap_edge and gap_density](../../lean/Asymptotics/Families/FKMLFractionalEdge.lean) |
| The two window counts converge jointly to independent Poisson counts with means $x_j^{1/t_j}$ for fixed cutoffs. | [fractional_counts](../../lean/Asymptotics/Families/FKMLFractionalCounts.lean) |
| A single feasible FKML log-density increment with score compensation has the limiting log mark. | [compensated_mark](../../lean/Asymptotics/Families/FKMLFractionalDensity.lean) |
| The power likelihood ratios converge jointly at any finite set of shifts. At $t=1/2$ the centered pole score at $v$ instead tends to $N(-v,1)$ on the $\sqrt{n\log n}$ scale. | [power_likelihood and critical_pole](../../lean/Asymptotics/Families/FKMLFractionalLaw.lean) |
| The finite root exists and beats every other feasible shift. | [finite_root](../../lean/Asymptotics/Families/FKMLFractionalRoot.lean) and [score_strict](../../lean/Asymptotics/Families/FKMLFractionalOptimal.lean) |
| The root and its optimized log gain converge jointly to $(H,F(H))$ in the [Poisson experiment](asymptotics.md#coordinates-and-scope). | [poleFit_gain](../../lean/Asymptotics/Families/FKMLFractionalOracle.lean) |
| With both shapes fractional, the two roots from shared uniforms converge jointly to the product of their respective laws. | [poleFit_pair](../../lean/Asymptotics/Families/FKMLFractionalPair.lean) |

## Residual test for two free endpoints

[approximate_pair](../../lean/Asymptotics/Families/FKMLFractionalTransfer.lean)
takes any measurable pair of scaled shifts. For each fixed $\epsilon>0$
the probability of either infeasibility or a score residual
$|L'_{n,j}(z_j)|\ge\epsilon$ on either side must tend to zero.
On the good event the upper-tail test at any fixed shift lies between
the compensated crossings at $+\epsilon$ and $-\epsilon$. Joint crossing
convergence and continuity at zero give the same independent root laws.
The errors may depend on each other and on the whole sample.

For a full FKML maximizer with separately movable endpoints, one route
is to localize it away from the scaled support barriers and show its
two endpoint derivatives differ from these scores by $o_P(1)$ there.
A single-mark limit alone cannot control the accumulated error. The
joint smooth Gaussian block, transfer of the full likelihood gain and
global localization remain written arguments. Held coordinates that tie
the shifts together require constrained optimization. The contact and
moving-shape regimes lie outside this transfer theorem.
