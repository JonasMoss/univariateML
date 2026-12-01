# Skew-normal MLE at the symmetric point

TASK-613 · 2026-12-01

## Results

Write the direct parameters as $(\xi,\omega,\alpha)$ (the question's original $(\mu,\sigma,\alpha)$), and the centred parameters as $(m,s,\gamma_1)$ (mean, standard deviation, signed standardized skewness). Put $b=\sqrt{2/\pi}$, $k=(4-\pi)/2$, and use the real cube root.

- With location 0 and scale 1 held, $\sqrt n\,\hat\alpha\Rightarrow N(0,\pi/2)$, so $n^{1/6}\hat\alpha\Rightarrow 0$. The regular coordinate can be $\gamma=\alpha$. A cubic coordinate would give a log density that is generally only Hölder at zero and would fail differentiability in quadratic mean (DQM).
- With all three free and truth $(\xi_0,\omega_0,0)$, the centred MLE has a joint root-$n$ limit $(M,S,G)$ with independent components of variances $\omega_0^2,\omega_0^2/2,6$, respectively, and zero means. The centred log density is $C^1$, locally Lipschitz with an $L^2(P_0)$ envelope, and DQM. It generally has no second shape derivative at zero. After averaging under the true law the log likelihood does have a second-order expansion.
- Set $T=\operatorname{cbrt}(G/k)$. The joint direct-coordinate limit is
  $$
  \big(n^{1/6}(\hat\xi-\xi_0),, n^{1/3}(\hat\omega-\omega_0),, n^{1/6}\hat\alpha\big)
    \Rightarrow (-\omega_0T,\,\omega_0T^2/2,\,T/b).
  $$
  The three leading direct errors depend on the same Gaussian skewness fluctuation. The centred and direct limits hold jointly.
- In the held case a finite MLE exists exactly on the both-sign event, up to a null set. In the fully free case a finite global MLE exists eventually almost surely, and all global maximizers are consistent. The finite-sample event is a stationary-profile comparison to the two half-normal faces.

## Proofs

### Held location and scale

The density is $2\phi(x)\Phi(\alpha x)$. Define $r(u)=\phi(u)/\Phi(u)$. The first two log-density derivatives are $xr(\alpha x)$ and $x^2r'(\alpha x)$. The identity $r'=-r(u+r)$ and the inequality $u+r(u)>0$ (the conditional normal mean on $(-\infty,u]$ is $-r(u)<u$) give strict concavity for any sample containing a nonzero observation. Both signs send the likelihood to zero at both shape ends. One strict sign alone gives a strictly monotone likelihood, and an all-zero sample gives a flat likelihood. Under $N(0,1)$ the probability of finite unique attainment is $1-2^{1-n}$.

The coordinate $\gamma=\alpha$ is smooth, with score $bx$, variance $b^2$, and curvature $-b^2 x^2$ at zero. The curvature has a local integrable polynomial envelope by the bounds on $r$ below. For each fixed $\epsilon>0$, the expected scores at $\pm\epsilon$ have opposite strict signs by strict monotonicity and the zero expected score at zero. The strong law and monotonicity bracket the root eventually almost surely, first for a countable sequence $\epsilon\downarrow0$. The mean-value score equation, local uniform law for curvature and scalar CLT give the stated root-$n$ limit. Slutsky gives the degenerate limit on the slower scale. If $\gamma=\alpha^3$ instead, the leading log-density increment is $bx\operatorname{cbrt}(\gamma)$, and the square-root density increment has $L^2(dx)$ norm asymptotic to $(b/2)|\gamma|^{1/3}$. The latter follows from the ordinary square-root derivative at zero (polynomial times Gaussian domination as below). Thus the cubic coordinate cannot have a finite $L^2$ derivative.

### Nuisance compactness, escape and attainment

For fully free fits the Gaussian envelope gives
$$
P_n\ell(\xi,\omega,\alpha)\le
\log(2/\sqrt{2\pi})-\log\omega-
\frac{v_n+(\bar X_n-\xi)^2}{2\omega^2},
$$
where $P_n$ denotes sample averaging and $v_n=P_n(X-\bar X_n)^2$. Compare to the log likelihood at truth. On an event of probability one, $v_n\to\omega_0^2>0$, $\bar X_n\to\xi_0$, and the truth's average log likelihood has a finite limit. The envelope therefore confines every point at least as good as truth to a fixed deterministic nuisance rectangle for all sufficiently large $n$, pathwise. The same argument with a fixed slack of one applies to that larger superlevel set.

Suppose the resulting rectangle has $L\le\xi\le U$ and $0<a\le\omega\le A$. The empirical fractions below $L-1$ and above $U+1$ are eventually bounded below by a positive deterministic constant $p$, by normal full support and the strong law. For positive shape the first group contributes at most $p\log\Phi(-\alpha/A)$ to the average log-CDF term, since every other log-CDF is nonpositive. For negative shape the second group gives the reflected bound. Thus a deterministic finite shape cutoff confines the superlevel set for all large $n$. This uses the Gaussian envelope and support obstruction behind the half-normal escape analysis. Equivalently, for a nonconstant sample the optimized log face values per datum are $\log(2/\sqrt{2\pi})-1/2-\log\sqrt{v_n+(e-\bar X_n)^2}$ for $e=\min X_i,\max X_i$. Both go to $-\infty$ almost surely under normal truth, since the extrema diverge in opposite directions.

On the resulting compact direct rectangle the finite log density is continuous with a uniform quadratic envelope, from $|\log\Phi(u)|\le C(1+u^2)$. A compact uniform strong law follows by covering with finitely many small neighborhoods, using dominated convergence on their pointwise oscillations and the strong law on a countable sequence of covers. The expected log likelihood has a unique maximizer by the KL inequality. Indeed the skewness formula below forces $\alpha=0$ for a normal member, and the remaining moments identify $\xi,\omega$. Compact separation on the complement of each truth neighborhood gives consistency of every maximizer. Compactness and continuity give eventual attainment. For a measurable version, exhaust the direct domain by the boxes $[-j,j]\times[1/j,j]\times[-j,j]$ for integers $j\ge1$. Use measurable compact maximum values and measurable maximizing selections for the continuous sample objective, then use the selection on the first box attaining the countable supremum. Use the truth or any fixed parameter as a fallback when there is no finite attainment. All selections have the same limiting results.

For finite nonconstant samples, write $P(\alpha)$ for the maximized log likelihood over nuisance coordinates, and $F$ for the larger log face value. The existing strict tail exclusion bounds $P$ below the corresponding face beyond finite thresholds. The fixed-shape nuisance optimum is unique and has nonsingular Hessian in inverse scale and scaled location. Hence the profile is analytic and nonconstant, with a finite stationary candidate set in the tail-trimmed interval. A finite MLE exists exactly when the largest stationary value is at least $F$, including equality. Constant samples are unbounded. Beating both faces with the normal fit is a sufficient sample criterion. Both signs relative to the true location alone only settle the held case. In particular a distinct two-point sample has no fully free MLE. [Existing skew-normal escape and attainment proof](2026-11-25-sn-math-report.md)

### Centred coordinates and local smoothness

Set $\delta=\alpha/\sqrt{1+\alpha^2}$, $v=\sqrt{1-b^2\delta^2}$ and $t=b\delta/v$. Then
$$
m=\xi+\omega b\delta,\qquad s=\omega v,\qquad
\gamma_1=kt^3,qquad |t|<b/\sqrt{1-b^2}.
$$
The inverse formulas are $\xi=m-st$, $\omega=s\sqrt{1+t^2}$ and $\alpha=t/\sqrt{b^2-(1-b^2)t^2}$. The map through $(m,s,t)$ is a smooth diffeomorphism, followed by the cubic homeomorphism onto the open centred domain. The inverse has a cube-root singularity at zero. At fixed $m,s$ put $y=(x-m)/s$, $z=(y+t)/\sqrt{1+t^2}$, and let $L(y,t)$ be the log density ratio to the $t=0$ member with the same $m,s$. Explicitly,
$$
L(y,t)=-\tfrac12\log(1+t^2)-\tfrac12(z^2-y^2)
 +\log(2\Phi(\alpha(t)z)).
$$

Here are bounds sufficient for the Taylor and integration steps. On $u\ge0$, $r$ is bounded. For $u=-a<0$, integrate $\phi$ on $[a,a+(1+a)^{-1}]$ to obtain $\Phi(-a)\ge e^{-3/2}\phi(a)/(1+a)$. Thus $r(u)\le C(1+|u|)$ and $|\log\Phi(u)|\le C(1+u^2)$. Induct on the derivative order using $r'=-ur-r^2$ to bound each finite derivative of $\log\Phi$ by a polynomial in $1+|u|$. On any sufficiently small compact $t$ interval around zero, $z$, $\alpha z$ and their fixed-order $t,y$ derivatives are bounded polynomially in $1+|y|$. Hence the same holds for each fixed-order derivative of $L$. Finally $\phi(y)e^{L(y,t)}\le C e^{-c y^2}$ by $\Phi\le1$ and the explicit $z$. These bounds also hold with polynomial factors for fixed-order derivatives of the density in $t,y$. They justify differentiating Laplace transforms, normalization integrals and Taylor remainders.

To identify the first coefficients, the standardized centred variable has the law
$$
Y_t=tV+\sqrt{1-(1/b^2-1)t^2}\,Z,\qquad V=(|U|-b)/b,
$$
with independent standard normals $U,Z$. In fact conditioning $\delta U+\sqrt{1-\delta^2}Z$ on $U>0$ gives density $2\phi(z)\Phi(\alpha z)$ before centering and scaling. The third and fourth cumulants of $V$ are $k$ and $j=2(\pi-3)$ from the half-normal raw moments $(b,1,2b,3)$ of orders one through four. Its variance is $1/b^2-1$, so
$$
E e^{qY_t}= e^{q^2/2}\big(1+kt^3 q^3/6+jt^4 q^4/24+O_q(t^5)\big).
$$
At zero, the density Taylor coefficients divided by $\phi$ are polynomials in $y$ by the explicit formula. For probabilists' Hermite polynomials $H_a$, integration by parts gives $\int e^{qy}H_a(y)\phi(y)\,dy=q^a e^{q^2/2}$. Since the $H_a$ form a polynomial basis, the transform identifies all four coefficients. Terms of order one and two vanish. The order-three and order-four terms persist on taking logs, since the square of the leading term starts at order six. Therefore
$$
L(y,t)=kt^3H_3(y)/6+jt^4H_4(y)/24+O_y(t^5),
\qquad H_3=y^3-3y,\quad H_4=y^4-6y^2+3.
$$
Taylor applied also to $\partial_t L$ gives, on substituting $t=\operatorname{cbrt}(\gamma_1/k)$,
$$
\partial_{\gamma_1}L=H_3(y)/6+\frac{j}{18k}t H_4(y)+O_y(t^2),
$$
with a polynomial envelope for the remainder. Thus the shape derivative extends continuously at zero. The nuisance derivatives extend by the explicit formula and the same expansion differentiated in $y$. The difference quotient of the shape derivative diverges in magnitude as $|\gamma_1|^{-2/3}$ when $H_4(y)\ne0$. The $|\gamma_1|^{4/3}$ term also defeats a finite quadratic log-density expansion in either one-sided pure shape direction at those observations. A first-order expansion holds jointly, with a shape remainder of order $|\gamma_1|^{4/3}$. An ordinary pointwise Hessian envelope through zero is unavailable.

### Information and the root-sample-size theorem

Put $\theta=(m,s,\gamma_1)$, $\theta_0=(\xi_0,\omega_0,0)$ and $Y=(X-\xi_0)/\omega_0$. The score and information are
$$
\dot\ell_0(X)=\big(Y/\omega_0,\ (Y^2-1)/\omega_0,\ H_3(Y)/6\big)^\top,
\qquad I=\operatorname{diag}(\omega_0^{-2},\,2\omega_0^{-2},\,1/6).
$$
The covariance and zero expectations follow from normal Hermite orthogonality. On a small convex box about the truth, $C^1$ and the polynomial bounds give
$|\ell_{\theta_1}(x)-\ell_{\theta_2}(x)|\le B(x)\|\theta_1-\theta_2\|$ with $B$ polynomially bounded, hence $P_0 B^2<\infty$. This is a two-point Lipschitz bound, uniform over that box. Moreover the square-root derivative is $\dot\ell_\theta\sqrt{f_\theta}/2$, with an $L^2(dx)$ envelope $C(1+|x|)^D e^{-c x^2}$ on the box. Integrate the derivative along a segment and apply dominated convergence to its difference from the derivative at truth. This proves DQM, namely the $L^2(dx)$ norm of $\sqrt{f_{\theta_0+h}}-\sqrt{f_0}-h^\top\dot\ell_0\sqrt{f_0}/2$ is $o(\|h\|)$.

The interior truth, DQM, positive information, Lipschitz envelope and global consistency now give
$$
\sqrt n(\hat\theta-\theta_0)=I^{-1} n^{-1/2}\sum_i\dot\ell_0(X_i)+o_P(1)
$$
by van der Vaart's Theorem 5.39. With the measurable fallback, optimality holds with probability tending to one, sufficient for the theorem's likelihood comparison. The vector CLT then gives the claimed law. This route requires only first-order sample log-density regularity plus DQM. [Asymptotic Statistics, §5.5](https://ru.djvu.online/file/B5y2oMt4GkIh7)

### An elementary score route for this family

A finite polynomial expansion can verify the stochastic linearization directly. Write $A_j(y)$ for the $t^j$ coefficient of $L$, $3\le j\le6$, with $A_3=kH_3/6$, and let $E$ denote standard normal averaging in $y$. Normalization of $\phi e^L$, differentiated in the smooth coordinate $t$, gives $EA_3=EA_4=EA_5=0$ and $EA_6=-EA_3^2/2=-k^2/12$. The shape score has polynomial part $\sum_{j=3}^6 jA_j(y)t^{j-3}/(3k)$ and a remainder bounded by $C|t|^4(1+|x|)^D$ by Taylor to order six with one more bounded derivative in $t$. The two nuisance scores are the normal scores plus $t^3\nabla_{m,s}A_3(y)$ and a polynomially dominated $O(|t|^4)$ remainder. For $m,s$ near truth the expectations of $A_3(y)$ have zero nuisance gradient at truth, since $EH_3'(Y)=E[YH_3'(Y)]=0$. The same identity makes the nuisance expectations of the $t^3$ score coefficients zero at truth. The $A_4,A_5$ expectations are $O(\|(m,s)-(\xi_0,\omega_0)\|)$ by their zero means and smooth polynomial coefficients. The $A_6$ shape score term contributes $(2/k)EA_6 t^3=-\gamma_1/6$. The normal nuisance scores give the usual diagonal derivative $(-\omega_0^{-2},-2\omega_0^{-2})$. Consequently
$$
P_0\dot\ell_{\theta_0+h}=-Ih+o(\|h\|).
$$
Integrating also gives $P_0(\ell_{\theta_0+h}-\ell_0)=-h^\top I h/2+o(\|h\|^2)$ in all directions, with both shape signs.

For random $h=o_P(1)$, the differences of the polynomial parts of the score from the score at truth are finite polynomials in $X$ with coefficients continuous in $(m,s,t)$ and vanishing at truth. Their centred sample averages are $o_P(n^{-1/2})$ by the finite vector of empirical moments and the CLT. The remaining centred sample averages are bounded by $C|t|^4(P_n+P_0)(1+|X|)^D=o_P(\|h\|)$, since $|t|^4/|\gamma_1|\to0$. Apply this to $h=\hat\theta-\theta_0$ on the eventual interior attainment event. The score equation yields $Ih=P_n\dot\ell_0+o_P(\|h\|)+o_P(n^{-1/2})$. Invertibility first gives $h=O_P(n^{-1/2})$ by absorbing the relative error and then gives the same linear representation as Theorem 5.39. This route uses finite moments and a score remainder bound. It does not require a general empirical-process theorem.

### Transfer to direct coordinates

The exact equality $n^{1/6}\hat t=\operatorname{cbrt}(\sqrt n\,\hat\gamma_1/k)$ gives joint convergence of the three centred root-$n$ errors and the scaled $\hat t$ by continuity of the real cube root. In $\hat\xi=\hat m-\hat s\hat t$ the centred mean error vanishes on the $n^{1/6}$ scale. In $\hat\omega=\hat s\sqrt{1+\hat t^2}$ the centred sd error vanishes on the $n^{1/3}$ scale, and
$\sqrt{1+\hat t^2}-1=\hat t^2/(1+\sqrt{1+\hat t^2})$ supplies the coefficient $1/2$. For shape, $\hat\alpha/\hat t$ extends continuously at zero with value $1/b$. Slutsky gives the joint direct-coordinate vector. For instance its shape marginal CDF at $a$ is $\Phi(k b^3 a^3/\sqrt6)$.

### Lean architecture, smallest first

1. The held case uses the existing concave route or the Wald and dominated local score/Hessian route. Its truth is regular in the given shape parameter. The only extra step for the question's scaling is multiplication by $n^{-1/3}$ and Slutsky.
2. Reuse continuous mapping and Slutsky for transfer. The small reusable lemma starts with joint weak convergence of scaled regular coordinates and $\sqrt n\hat\gamma$. For odd $p$, with $\gamma=c t^p$ and $c\ne0$, append $n^{1/(2p)}\hat t$ by applying the continuous real signed root in the joint vector. A continuous multiplier converging to a constant and integer powers give scaled leading terms in other coordinates. If formalizing maximizer invariance and consistency, a parameter homeomorphism suffices: it preserves comparison after composition of the objective and transports convergence. Neither derivative of its inverse nor a generic higher-order delta method is needed here.
3. For the fully free case add a score-linearization lemma under consistency, asymptotic interior stationarity, an invertible limiting derivative of the expected score, and a stochastic score error $o_P(\|h\|)+o_P(n^{-1/2})$ along the consistent estimation error. This is the absorption and inversion step of the local score proof without a pointwise Hessian. One optional reusable verification lemma covers a finite score expansion with continuous coefficients, square-integrable basis features, and remainder bounded by $o(\|h\|)$ times an integrable envelope. Keep the sixth-order Taylor algebra, normalization identities and global escape bounds at the skew-normal leaf. The elementary proof above is the smaller formal dependency for this instance. A DQM plus Lipschitz route would be more reusable across models and would need stochastic equicontinuity or an equivalent local maximal inequality. Pointwise LAN alone does not localize an arbitrary consistent global maximizer at root-$n$ scale. [Existing core interfaces](2026-12-01-asymp-core-report.md) · [Pointwise asymptotics plan](../../roadmap/2026-11-30-pointwise-asymptotics.md)
4. Rotnitzky et al.'s rank-$p-1$ construction changes nuisance coordinates iteratively to remove lower-order terms in the singular direction. After this reduction, an odd leading order $r$ has a signed power inverse and a regular quadratic local maximization in the powered direction under the paper's hypotheses. The same transfer applies once the transformed limit is proved. The construction is pointwise and does not in general establish a full-neighborhood Lipschitz or $C^1$ chart in the powered coordinate. For even $r$, $t^r$ has two branches and the powered truth lies at the boundary. The leading quadratic, profiled over nuisance directions, maximizes on a half-line, giving a positive-part Gaussian powered limit and an atom at zero. Its root gives the magnitude, whereas the signed limit on the positive-magnitude event needs higher-order likelihood comparisons and can depend on additional residual derivative fluctuations. Global identifiability can coexist with the leading sign ambiguity. A boundary argmax lemma and a separate branch-selection result are needed for that case. [Rotnitzky, Cox, Bottai and Robins (2000), Theorems 3–4](https://doi.org/10.2307/3318576)

## Literature used

Eight web search queries covered the sources below. The calculations and the global consistency proof above use the displayed skew-normal model directly.

- Azzalini (1985) introduced the family and the centred parametrization. Bibliographic record checked through the author's institution, and the centred formulas checked against Hallin and Ley §5. [University of Padua record](https://www.research.unipd.it/handle/11577/142107)
- Chiogna (2005) treats one-dimensional observations from the location-scale skew-normal. The title's “scalar” describes the observations. The publisher abstract and Hallin and Ley §3 were used to identify scope and the reported $n^{1/6}$ rate. [Publisher record](https://link.springer.com/article/10.1007/s10260-005-0117-7)
- Hallin and Ley (2014), §§3 and 5, give the double-singularity explanation, compare Chiogna's pointwise chart, and describe the centred parametrization. [Full paper](https://arxiv.org/pdf/1209.4177)
- Rotnitzky et al. (2000), Theorems 3–4, distinguish odd-order signed limits from even-order magnitude and higher-order sign selection. [Full paper, including the iteration in §4.4](https://www.researchgate.net/publication/38322350_Likelihood-Based_Inference_with_Singular_Information_Matrix)
- van der Vaart (1998), Theorem 5.39, supplies the DQM plus two-point Lipschitz and consistency route. [Text, §5.5](https://ru.djvu.online/file/B5y2oMt4GkIh7)

## Numerics

The simulation uses 300 independent standard normal samples at each size, with the same samples for the held and fully free fits. The held fit solves the exact monotone score using a bracketed root. The joint fit uses Newton with line search on the strictly concave inverse-scale and scaled-location problem at fixed shape, then refines every grid-bracketed profile peak by scalar optimization. The main grid reaches shape magnitude 32. It includes the normal fit, compares against the exact analytic face values and flags an endpoint winner separately. A grid search supplies numerical candidates without an exhaustive stationary-root certificate. A finer search adds all grid midpoints and endpoints at magnitude 64, and rechecks the first 30 runs at each size and every main-search failure to find a finite fit beating the faces.

The table reports marginal Kolmogorov distances to the proved limits. The held shape column uses the root-$n$ scaling and the joint shape column uses the sixth-root scaling. The three centred columns use root-$n$ scaling and the Gaussian marginals. Joint fit distances condition on the reported finite fits, so the smallest sample size is affected by selection. These distances are descriptive, with Monte Carlo variability from 300 replications per size.

| $n$ | Finite held | Finite joint | Held shape | Joint shape | Centred mean | Centred sd | Centred skewness |
| ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 32 | 300 | 249 | 0.060 | 0.249 | 0.054 | 0.145 | 0.099 |
| 128 | 300 | 300 | 0.057 | 0.178 | 0.045 | 0.079 | 0.081 |
| 1024 | 300 | 300 | 0.086 | 0.092 | 0.084 | 0.056 | 0.034 |
| 8192 | 300 | 300 | 0.042 | 0.081 | 0.043 | 0.023 | 0.071 |

At $n=8192$, the centred vector standardized by its limiting marginal standard deviations has empirical standard deviations $(0.956,0.987,0.977)$ and correlations $(0.033,0.019,0.023)$ in mean–sd, mean–skewness and sd–skewness order. The direct shape law approaches its limit more slowly here. The exact inverse shape map has a relative correction of order $t^2$, which is of order $n^{-1/3}$ asymptotically. At $n=32$ the numerical search favored a face in 51 runs. No main search selected a grid endpoint above both faces. All 164 finer searches agreed on status and the largest shape discrepancy on a rechecked finite fit was $4.21\times10^{-7}$.

Run both commands from the repository root with NumPy and SciPy installed.

```sh
d=dev/research/evaluations/2026-12-01-sn-singular-data
/tmp/umvl-cpu/run python "$d/simulate.py"
/tmp/umvl-cpu/run env PYTHONDONTWRITEBYTECODE=1 python "$d/summarize.py"
```

[Simulation script](2026-12-01-sn-singular-data/simulate.py) · [Raw fits](2026-12-01-sn-singular-data/fits.csv) · [Summary script](2026-12-01-sn-singular-data/summarize.py)
