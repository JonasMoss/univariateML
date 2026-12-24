# Where the dominated C1 proof fits

[84 families](families.md) · [All 1,049 settings](screen.csv) · [Reproduce](screen.py) · [Lean statement](../../../lean/Asymptotics/Chaining/DominatedC1.lean#L29) · [First replacement](README.md)

Of the 422 regular rows, **309 in 79 families** pass the local envelope screen on their stated continuous charts. Of these, 304 have dimension below four. Three involve a discrete choice of cell, leaving **301 interior candidates**. Four of the 301 also have a bound case. Count only their interiors. A row represents a mask and truth stratum, so different rows can overlap in parameter space.

| Envelope verdict | Rows | Interpretation |
|---|---:|---|
| Lean | 14 | Huber and two-piece normal, including restrictions |
| Written | 295 | Argument below, subject to the existing chart and rank restrictions |
| Partial | 31 | Additional restrictions sufficient on a subregion |
| Blocked | 82 | Carrier changes or a moving kink obstruct this constructor |
| Outside | 627 | Out of the regular ledger, retained unchanged |

Run `python3 -B pair/screen.py --check` from the parent directory. The script reads the [raw ledger](../raw_table.csv) and [population routes](../contrast/screen.csv). It adds four fields. `envelope` and `argument_c1` describe the local proof, `guard_c1` adds the restriction, and `interior_c1` screens the consumer. The latter gives priority to a known obstruction, then dimension, then the type of fit. The original restrictions always apply. The 31 partial rows include 29 possible interior subcases, one four-dimensional and one bound-only row. No fractional row enters the 309.

## Exact target

Work with a fixed carrier, possibly by restricting the observation type or absorbing a fixed Jacobian into the reference measure. Use specified finite log densities on it, measurable in the observation, normalized and differentiable in the parameter throughout an open domain. One may shrink to a common neighborhood of the truth for the local calculation. Any discarded null set must work simultaneously for every trial. For truth $p$, densities $f_q$ and scores $s_q$ seek, on one closed ball,

$$
 f_q\le M,\quad \|s_q\|\le L,\quad
 \|s_q-s_p\|\le L\|q-p\|,\quad
 \int L^4 f_p\,d\mu<\infty,\quad \int ML^2\,d\mu<\infty.
$$

A convenient stronger test is $\int M(1+L^4)<\infty$. When the first two parameter derivatives of the log density are bounded by $L$, the mean value theorem supplies the radial score bound. Piecewise bounds work by splitting at joins if the score is continuous there. Smooth chart changes with bounded first and second derivatives on a smaller box preserve the bounds. Normalizer derivatives can be taken under the integral using $M(L+L^2)$ for unnormalized kernels with locally positive mass.

The Lean constructor also takes ScoreMoments and the information equivalence. Centering follows on paper by differentiating normalization under $ML$, and finite second moments follow from the fourth moment. Use the [rank arguments](../rank.md) with all listed exclusions. No automatic proof of rank, identification, consistency or comparison is implied. The [consumer](../../../lean/Asymptotics/Chaining/C1Near.lean#L40) needs a consistent near-maximizer, the correct sample and information inputs and $0<d<4$. For a restricted fit, verify that it compares on the selected chart. A global fit may require localization or a separate selection theorem. Fitted bounds still require their own limit arguments.

## Envelope ledger

Use the parameterizations in [the application notes](../applications.md). Constants can depend on the local box. The following bounds add score increments and fourth moments to the [population calculation](../contrast/README.md).

| Route | Rows | Common bound |
|---|---:|---|
| Exponential | 47 | $L=C(1+\|T\|)$ for statistic $T$. A slightly larger natural box absorbs fourth powers at its vertices. This includes all positive beta shapes. |
| Location | 22 | Cauchy and slash have bounded first two log derivatives. For slash expand $(1-e^{-z^2/2})/z^2$ at zero and use the reciprocal-square tail elsewhere. Logistic needs polynomial growth. Gumbel permits polynomial times exponential on its double exponential side and polynomial on the other. Use fixed log transformations for Weibull and its relatives. |
| Fixed power edges | 70 | Take $L=C(1+|\log y|^2)$ with the opposite endpoint log squared on bounded supports. Differentiating the logistic fraction gives a bounded factor times logs. At a fixed upper endpoint factor $1-y^a=(1-y)R_a(y)$ with smooth positive $R$ near one. Small positive margins in the edge and tail exponents absorb every log power. |
| Other thin tails | 47 | See below. |
| Student | 40 | $L=C(1+\log^2(1+|x|))$, $M=C(1+|x|)^{-1-\nu_*}$ for a positive lower df bound. The skew CDF argument and its first two derivatives stay bounded. CDF derivatives in df follow by integrating Student densities times log powers. At a two-piece join the two score limits agree, and either side has bounded second derivatives near the join. |
| Counts | 18 | Finite designs are immediate within cell. Gamma ratios have log derivatives bounded by logs via digamma and bounded second derivatives via trigamma. Negative binomial adds linear growth against an exponential tail. Beta-negative-binomial and Yule–Simon have power tails with exponent strictly above one. |
| Fixed knots | 7 | Four Laplace or double Pareto slices have fixed knot and polynomial log derivatives on log or original data. Three GED slices have fixed mean, so exponent derivatives cost $t^a(1+|\log t|^2)$ near zero with $a>0$. |
| Skew normal | 9 | The inverse Mills ratio grows at most linearly and its derivative at most quadratically by the Riccati identity. Gaussian decay absorbs all polynomial powers. Preserve the zero-slant rank exclusions. |
| Conditional moments | 32 | Eight marginal families below. |
| Binned Weibull | 3 | Use the discrete formula below. |
| Checked joins | 14 | [Shared proof](README.md#implemented-replacement). |

**Thin tails.** In [section W](../applications.md#w-positive-shapes-and-thin-tails), transformed gamma, exponentiated Weibull and PGW acquire at most squared logs near zero and polynomial times squared logs at infinity. In the exponentiated Weibull term, $u/(e^u-1)$ and its log-scale derivative are bounded. Positive Gompertz permits polynomial times $e^{b^*x}$ on a double exponential tail, shifted Gompertz polynomial on an exponential tail. Fixed-location fatigue permits powers of $y,1/y$ and fixed-location Fréchet powers of $1/y$ and logs, absorbed at zero by their thin tails. For Prentice generalized gamma at $Q=0$, differentiate $H(t)=\int_0^1(1-v)e^{vt}dv$ twice. Both derivatives are bounded by $H$. For standardized log data the density bound $Ce^{-c|z|}$ holds on one initial box. Shrink the shape interval until both log derivatives are bounded by a polynomial times $e^{\epsilon|z|}$ with $4\epsilon<c$, allowing for the scale change. Away from zero use exponential and double exponential sides separately.

## Marginalization with a fourth moment

Conditional Jensen for the population gap alone does not give the required supremum of score increments. Here is a stronger sufficient condition. For complete density $k_q$ suppose both log derivatives have norms bounded on the box by $H\ge1$ with $E_p e^{aH}<\infty$ for some $a>0$. Take a parameter-independent observation map and fixed conditional fibers as in [the marginal models](../applications.md). Choose $0<b<a/20$, shrink the radius below $b/2$ and put $A(x)=E_p[e^{bH}\mid X=x]$. Then $E_p A^{20}<\infty$ by Jensen.

The complete likelihood ratio $R$ lies between $e^{-bH/2}$ and $e^{bH/2}$. Thus $1/A\le E_p[R\mid X]\le A$ by Cauchy–Schwarz. Both derivatives of this conditional ratio are bounded by $CA$ since $(H+H^2)e^{bH/2}\le Ce^{bH}$. These are simultaneous bounds by dominated differentiation on each fiber with finite $A$. The log derivative has size at most $CA^2$ and its derivative at most $CA^4$. Take $M=f_p A$ and $L=CA^4$. The fourth moment needs only $E_p A^{16}$ and the mixed integral needs $E_p A^9$.

* The uniform-normal mixture (bhatt) uses $1+x^2$ since the latent uniform is bounded. Folded normal uses the same bound before taking absolute value. EMG uses $1+y+(x-y)^2$ for exponential offset $y$.
* For NIG use $1+y+(1+x^2)/y$ from the Gaussian and inverse Gaussian exponents. The common joint density bound in the application notes absorbs a small exponential of this quantity. PIG needs $1+y+1/y$ only, since the conditional Poisson law is fixed.
* Skellam uses one plus the sum of the two Poisson counts. Binned normal uses one plus the squared latent observation, binned gamma uses $1+y+|\log y|$. Each has a small exponential moment.
* **Separate discrete Weibull argument.** For $k\ge1$, write the log probability as $-ak^b+\log(1-e^{-t})$, $t=a((k+1)^b-k^b)$. Since $t=ab\int_k^{k+1}z^{b-1}dz$, the first two log derivatives of $t$ grow at most as $C(1+\log^2(k+1))$. The first two derivatives of $\log(1-e^{-t})$ in $\log t$ are bounded by their endpoint limits and continuity. Thus polynomial growth suffices against $e^{-a_* k^{b_*}}$. At zero use $1-e^{-a}$. The complete Weibull shape score need not have an exponential moment.

## The sharp moving-knot test

For a moving GED location, write $z=x-m_p$, $v=\nu_p$. Away from the knot the location score is proportional to $\operatorname{sgn}(z)|z|^{v-1}$. If $1<v<2$, taking the directional derivative at the truth forces $L\gtrsim |z|^{v-2}$ near zero. The density there is strictly positive. Hence the required fourth moment forces $4(v-2)>-1$, or **$v>7/4$**, with logarithmic divergence at equality. The same obstruction holds in any smooth two-piece coordinate direction moving the knot to first order, since its second log derivative has a nonzero leading term of this order.

For sufficiency choose $7/4<w<\min(v,2)$ and shrink the box so all exponents exceed $w$. Near zero use $L=C(1+|z|^{w-2})$. If the parameter displacement $h$ satisfies $K\|h\|<|z|/2$ with $K$ bounding knot speed, the whole segment stays away from the knot. The log Hessian there is bounded by $L$, absorbing logs with the exponent margin. Otherwise the singular score terms at both ends have size $O(\|h\|^{w-1})$, which is $O(\|h\||z|^{w-2})$. Smooth terms have ordinary Lipschitz bounds. Stretched exponential tails handle infinity. Delete the single true knot from the observation space for this bound, a common null point for all densities. This removal is valid for a fixed-truth IID statement. When $v\le1$ and the knot sweeps an interval, deleting one null point cannot repair differentiability throughout the trial ball.

The ledger leaves 21 cusp rows partial and 16 low-exponent moving cusp rows blocked. For skew GED the reported mean and the knot can differ. Holding the mean and fixing symmetric skew at one freezes the knot, including on two low-exponent rows. The partial guards are sufficient subregions, with no claim of exhausting exceptional vanishing knot speeds. The seven other blocked kinks are two Laplace, four double Pareto and one triangular mode fit.

## Support and dimension

There are 56 explicit moving-edge rows and three more GEV rows varying shape. A finite log density on a fixed carrier cannot represent those support changes. Ten mixed rows admit subregions. Fixed GEV shape zero gives Gumbel. GPD with positive shape is a fixed-threshold power tail, and fixed zero shape gives exponential. Tukey lambda with fixed zero shape gives logistic. On a compact negative lambda interval, at either tail $|x|\asymp u^\lambda$ for the nearer endpoint probability $u$. To differentiate twice, set $t=-\log u$. The log absolute standardized quantile is $-\lambda t-\log(-\lambda)+O(e^{-ct})$ with the error derivatives through order three bounded by a polynomial times $e^{-ct}$ by the explicit quantile. Its $t$ derivative stays away from zero. Implicit derivatives of $t$ through order two grow polynomially in $t$, as do log density derivatives. The Jacobian gives a uniform density tail $O(|x|^{-1-c'})$ for some $c'>0$. Positive lambda gives moving finite endpoints.

The five full-range rows above dimension three are GB2, fixed-minimum Feller–Pareto, NIG, skew Student and two-piece Student. Their lower-dimensional masks are screened separately. Of the 627 rows outside the exercise, 52 are singular, 471 support-change or other nonstandard settings, 68 finite-information faces, 28 lattice cells, six lattice faces and two incompatible settings.

## Compression shortlist

**Slash and skew normal.** The [second replacement](score.md) shares their score and information calculations. Both retain the original smooth likelihood consumer, including the restricted proof at zero slant. They remain written candidates for the separate dominated C1 route.

**Skew Student.** The [shared score proof](score.md) saves another 181 code lines. Its [local envelopes](../../../lean/Asymptotics/Families/SkewStudentMoments.lean#L30) provide a power density bound and a common weight for the Hessian and squared score. The exponent margin $a-b>1/2$ is exactly what integrability of the weighted kernel needs. Sharing the identities leaves the existing four-dimensional limit proof in place.

**Defer the full two-piece Student chart.** Its 13 restricted rows fit the dimension filter. Moving only those leaves the four-dimensional proof live. Beta, gamma and other natural-family examples already have a short route. High mathematical coverage alone gives no estimate of savings.

Keep a migration when the same fit assumptions and consumer conclusions survive, all affected free and held builds and axiom checks pass, and net source size drops after shared and adapter costs. Stop if the previous proof must stay live and there is no measured benefit. For a new shared bridge, measure the joint cost across the two pilot families before extending it.
