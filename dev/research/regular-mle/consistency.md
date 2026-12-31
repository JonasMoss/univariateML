# Consistency of ordinary maximum likelihood

Pointwise strong consistency of the fitted **law** at a fixed truth. These are written arguments, not
checked in Lean. They leave attainment, recovery of parameters and the gap reached by an algorithm to separate checks. The
ledger proofs cover all 343 continuous and 47 countable [rows](coverage.csv) whose ordinary likelihood can be consistent.
The other 32 are unbounded. Use the setup of the [theorems](theorems.md#1-setup), with $g_Q=\log(q/p)$ and $\ell_n(Q)=nP_ng_Q$.

## 1. Global separation

Assume the following two conditions.

1. **Upper deviations.** For some finite deterministic $b_Q\ge0$, the functions
   $f_Q=\max(g_Q,-2-b_Q)/(1+b_Q)$ are integrable and
   $e_n=\sup_Q(P_n-P)f_Q\to0$ almost surely.
2. **Penalty.** For one $\delta>0$ and every $Q$ with $b_Q>0$,
   $P(g_Q\le-b_Q)\ge\delta$.

Then almost surely, eventually,
$$
 0\le\sup_{Q\in\mathcal Q}\{n^{-1}\ell_n(Q)+H^2(P,Q)\}\le3e_n .
$$
In particular the supremum is finite, and for each fixed $\rho>0$ all trials outside $B_\rho$ lose at least $n\rho^2/2$ eventually. Every fit with $\ell_n(\widehat Q_n)\ge-o_P(n)$ is Hellinger consistent. An almost sure $o(n)$ loss gives strong consistency.

A two-sided uniform law suffices. Only the upper deviations enter the proof, and truth gives $e_n\ge0$. Convergence in probability instead gives the corresponding probability statements.

**Attainment clause.** Suppose some $B_\rho$ is covered by the image of a compact metric parameter set $K$ of genuine trials in $\mathcal Q$, and sample likelihood on $K$ is upper semicontinuous almost surely for each $n$. Then almost surely eventually an ordinary global maximum exists. If the sample likelihood is jointly Borel on sample space times $K$, a measurable maximizer on $K$ gives a global maximizing choice with probability tending to one. For measurable fitted laws also require the map from $K$ to laws to be Borel. No compactness of the entire model or uniqueness is assumed.

**Proof.** For $t\in[-\infty,\infty)$,
$\max(t,-2)\le2(e^{t/2}-1)$. The right side at $g_Q$ has mean $-H^2(P,Q)$, including when $Q(S^c)>0$. Lowering the clipping floor from $-2$ to $-2-b_Q$ saves at least $(b_Q-2)_+$ on the penalty event. Hence
$$
 P_n g_Q+H^2(P,Q)\le(1+b_Q)e_n-\delta(b_Q-2)_+\le3e_n
$$
once $e_n\le\delta$. Truth gives the lower bound. Outside the patch the separation is strict relative to truth. The patch contains truth and attains its maximum by compactness. For measurability, project the Borel graphs of closed rational superlevels with compact sections to obtain the maximum value, then use compact-section measurable selection on its equality graph. $\square$

## 2. Two windows

Use iid data of law $P$ with density $p$ in the trial family. Write $g_q=\log(q/p)$ on $p>0$, allowing $-\infty$, $P_n$ for the empirical measure and $H^2=\int(\sqrt q-\sqrt p)^2$. Use measurable versions and simultaneous bounds off one common null set. Suppose on the line that $P|\log p|<\infty$ and **density** superlevels of every trial are unions of at most $K$ intervals, including singletons. Alternatively on a countable space omit the interval condition.

For some fixed $\delta>0$ choose finite $b_q\ge0$ with
$$
 b_q>0\implies P(g_q\le-b_q)\ge\delta,\qquad
 (g_q)_+\le(1+b_q)B,\quad PB<\infty .
$$
Then almost surely
$$
 \sup_q\{P_ng_q+H^2(P,Q)\}\longrightarrow0.
$$
In particular **every** trial within $o(n)$ of the true total log likelihood from below converges in Hellinger distance, simultaneously. The supremum is finite eventually. For stochastic errors $o_P(n)$ the resulting consistency is in probability.

**Proof.** Put $F_q=\max(g_q,-2-b_q)/(1+b_q)$. These functions have envelope $2+B$ and satisfy a uniform strong law. Here are the details. Clip above at a fixed positive level, paying at most $(P_n+P)(B-M)_+$ for clip level $M$. Approximate $\log p$ by a fixed finite-valued simple function in $L^1(P)$. Both clippings are contractions and division costs at most one, so the error is bounded by the empirical and population mean absolute approximation errors. Within each fixed bin every superlevel of the resulting bounded function is an interval union intersected with that bin. Apply the uniform empirical cdf law to the finite submeasure on each bin (or condition on bin membership), then integrate levels. Take a countable sequence of approximations and let $M$ increase. On countable spaces use finite truncations of the space and the integrable envelope directly.

So $e_n=\sup_q|(P_n-P)F_q|\to0$, and the calculation in Section 1 gives
$$
 P_ng_q+H^2\le (1+b_q)e_n-\delta(b_q-2)_+\le3e_n
$$
eventually. Truth gives zero. This proof needs neither random spacings nor complexity bounds on ratios.

**Weak version check.** If only $tP(B>t)\to0$, retain the stronger hypothesis of at most $K$ intervals for *ratio* superlevels and atomless truth. Above $4\log n$ each such set has mass at most $n^{-4}$. Two points in one component would have uniform cdf transforms within $n^{-4}$, an event of probability at most $n(n-1)n^{-4}$ over all pairs. Thus even after fitting there are at most $K$ exceptional points eventually a.s. Clip $g$ to $[-2,4\log n]$. Its uniform empirical error is $o(1)$ a.s. by integrating the cdf discrepancy times $2K$ (DKW and Borel–Cantelli). Penalty sets with $b_q>2$ have empirical mass at least $\delta/2$ eventually by the same interval bound on complements. Restoring the tails costs at most $(1+b_q)K\max_i B(X_i)/n-(\delta/2)(b_q-2)_+$. The maximum divided by $n$ tends to zero in probability by a union bound. The weaker density-level hypothesis above is used only for the strong proof.

### How to check the assumptions

Choose two compact positive-mass intervals with a positive gap inside the true support where $p\ge c>0$. For large trial peaks $M=\sup q$, require on **either** interval
$$
 \sup_I q\le C M^{-\eta},\qquad \eta>0.
$$
Take $b_q=[\eta\log M-\log(C/c)]_+$ there, zero for bounded peaks. Then $B=C'+\log^-p$ works. The smaller window mass gives $\delta$. A fixed monotone change of observation preserves ratios, masses and Hellinger distance. Apply the peak calculation in that coordinate with its own true density, keeping the original density-level proof. A separate subfamily with $q\le A$ and $P\log^+(A/p)<\infty$ uses zero penalty. Finite unions use the minimum mass and sum of envelopes.

A reusable sufficient bound is
$$
 q(x)\le C w^{-1}(1+|x-m|/w)^{-1-\eta} . \tag{1}
$$
One window stays at least half the gap away from $m$. There $q\le C'w^\eta$ and $w\le C/M$. Both centre and width may depend arbitrarily on all parameters.

Every log-concave density satisfies (1) with uniform constants. At a mode of height $D$, the value at distance $2/D$ on either side is at most $D/2$ by integration. Concavity of the log continues that exponential bound outwards. Use the upper semicontinuous version at endpoints, $w=1/D$. Domination by a fixed multiple of such a density suffices too.

**Common checks.** The [monotonicity proof](../law-closure/topology.md#verifying-the-condition) applies to the ordinary [dossier formulas](../../../univariateML-cpp/include/cppunivariate/distributions), including the special-function exceptions. Add the finitely many cut values as singletons. Fixed singular endpoints may be discarded simultaneously. For entropy, bounded densities with a positive fractional absolute moment have integrable absolute log density. Compare with $r\propto(1+|x|)^{-2}$ using $p\log^+(r/p)\le r/e$. This handles (1), bounded-support bounded densities and log-concave transforms. Returning from log distance or logit costs only a constant plus a multiple of the absolute transformed variable for the log Jacobian, integrable for log-concave laws. For log-log gamma the extra term is $\log X$, gamma distributed. Additional checks follow below.

## 3. Why the assumptions have this form

**Qualitative decay fails even on every bounded window.** Let $p=\phi$ be standard normal, $s=\exp(1-e^{t^2})$, $w=\tfrac12\exp(1-e^{t^2/4})$ and $q_t=w\phi+(1-w)\phi_s(x-t)$ with $\phi_s$ the centred normal density of sd $s$. Truth is $t=0$. As $|t|\to\infty$ the peak diverges and every fixed compact window goes dark. Yet at the observation of largest absolute value $R_n$, taking $t$ equal to that observation gives total gain at least
$$
 e^{R_n^2}-Cn e^{R_n^2/4}-C.
$$
Eventually $R_n^2\ge1.8\log n$ a.s. by the Gaussian tail bound and Borel–Cantelli. Gain per observation diverges, whereas on compacts it is bounded by $C+P_n X^2/2$. Maxima exist by continuity and decay at infinity for fixed data. They escape, and the moving component has asymptotically all mass near its escaping centre. The missing ingredient is the **rate** of loss.

**Even power decay fails if we drop complexity.** With uniform truth on $(0,1)$, fix windows $I=[.1,.2]$, $J=[.7,.8]$. Include every density
$$
 q=M^{-1}+(1-M^{-1})M\mathbf1_E,\qquad M\ge 10,
$$
where $E$ is a finite union of intervals outside $I$ of total length $1/M$. The peak is comparable to $M$, and the density on $I$ is exactly $1/M$. Almost surely eventually fewer than a quarter of observations fall in $I$. Cover all others by arbitrarily short intervals and pad to the required length. The gain diverges with $M$ for each such sample. The theorem's uniform bound on the number of components rules this out.

**Power decay is not necessary either.** Keep the first Gaussian mixture but use $w=1/2$ and $s=e^{-t^2}$. Every positive-mass compact window retains a positive baseline as the peak grows. Yet $g_q(x)\le C(1+x^2)$ uniformly. Indeed for $|t|\le 2|x|+1$ bound the moving log ratio by $t^2+x^2/2$, and otherwise the negative term $-(x-t)^2e^{2t^2}/2$ absorbs $t^2$ up to a constant. The theorem applies with zero penalty. All the Gaussian mixtures here have uniformly bounded density-level complexity by definability in the real exponential field.

**The penalty test is not necessary without a floor.** Use uniform truth on $(0,1)$ and optionally the regular local branch $1+h(2x-1)$, $|h|\le1/10$. For $0<t\le .01$ put half the mass uniformly on $[\sqrt t,1)$ and half in a uniform spike $[t,t+e^{-1/t^2}]$. These trials are separated from truth by the spike mass discrepancy and have bounded interval complexity. For every fixed $\delta$, $b_t\le\log 2$ eventually since outside $(0,\sqrt t)$ the density is at least $1/2$. Taking $t=x$ forces $B(x)\gtrsim x^{-2}$ near zero.

Nevertheless eventually every feasible remote trial has all observations in its bulk. Indeed a.s. the minimum $m_n\ge n^{-3/2}$ eventually by applying Borel–Cantelli to $X_i<i^{-3/2}$ and handling the finite prefix. The second minimum is at most $\log^2 n/n$ eventually by a binomial bound, and all spacings exceed $n^{-4}$ eventually. If the minimum hits the spike, $m_n/2\le t\le m_n$. The second minimum then lies below $\sqrt t$ and cannot fit in the same spike of width less than $n^{-4}$. Otherwise $t\le m_n^2$, so the spike lies below the sample. Hence remote gain per observation is at most $\log(1/1.8)<0$ eventually. The bounded local branch satisfies the theorem. This breaks necessity even for sublinear optimal gain.

**With a floor distinguish gain from law.** If $g_q\ge-C(1+b_q)$ simultaneously, any $B(X_i)>(C+1)n$ for the actual supremal envelope buys gain above $n$ from one trial. Independence gives necessity of integrability for almost sure sublinear gain by Borel–Cantelli, and of the weak tail condition in probability by the sample maximum formula. But take $q_t=(1-v)\phi+v\phi_s(x-t)$ with the same $s$ and $v=e^{-t^2}/2$. The floor is $-\log2$. The same extreme observation buys at least $e^{R_n^2}-R_n^2-Cn$, so maximizers escape (the limit likelihood ratio at infinity is one and truth attains one). Yet $\mathrm{TV}(Q_t,P)\le v\to0$ along every escaping sequence. Thus even all $o(n)$ near-maximizers are law consistent. Necessity for law consistency requires a further local gain bound.

## 4. Proofs for the ledger

[Row assignments](windows.csv) are regenerated by `python3 windows.py`. The script assigns a proof by family, mask and local family group, and checks that it agrees with the comparison type in the ledger. It does not verify inequalities.

| Certificate assigned | Rows | Proofs below |
|---|---:|---|
| Two separated windows in the observation coordinate | 173 | L 63, S 82, Q 14, P 8, F 3, N 3 |
| Two windows after a fixed transformation, allowing a direct bound on part of the family | 160 | T 148, B 9, V 3 |
| Fixed anchor, no penalty needed | 10 | A |
| Countable support | 47 | C |
| Unbounded ordinary likelihood | 32 | X |

Some masks have several proofs. Keep the dossier fit domains, the ledger's held values and truths in the fitted model. In particular intersect free GED and SGED exponents with $[1,\infty)$ even for ambient cusp rows. Cells, active bounds, rank and the [local theory](theorems.md) remain separate.
Letters here refer to the proof column in [windows.csv](windows.csv), independently of the older local proof codes. Constants may depend on held parameters and truth.

### L · Log concavity and domination

Normal, half-normal, exponential, Rayleigh, logistic, Gumbel, Laplace, Huber and triangular densities are log-concave by their log formulas. The two normal halves of snorm meet with zero derivative. For gompertz the nonlinear term is a negative exponential. For sgomp add $-\eta e^{-bx}$ and the log of the positive concave function $1+\eta(1-e^{-bx})$, $\eta\ge0$. Bhatt and EMG follow by convolution of the normal with a uniform or exponential (Prékopa), including zero uniform width by continuity. Skew normal is bounded by twice its normal kernel. Folded normal on the positive half-line is bounded by twice the normal centred at the absolute location. With both endpoints moving, the surviving nsbeta row holds both shapes above two.

### S · Symmetric kernels and their skew versions

Cauchy, half-Cauchy and slash satisfy (1) with exponent two on the denominator, using $1-e^{-z^2/2}\le\min(1,z^2/2)$. For Student kernels with $\nu\ge\nu_0>0$ the normalizing constant is bounded by continuity and Stirling. On $[\nu_0,N]$ bound the kernel by $(1+z^2/N)^{-(1+\nu_0)/2}$. For $\nu\ge N>2$ use monotonicity of $(1+z^2/\nu)^\nu$. This includes fixed positive df, free lst df with free location and free st df (lower bound one), and std and sstd after absorbing standardization in the width. Skew Student is at most twice its kernel.

GED with free exponent at least one is log-concave, and a fixed positive exponent has exponential-power decay. For sged and sstd write the density on the respective sides of the actual join as $2k((x-m)/w_\pm)/(w_-+w_+)$ for the symmetric normalized kernel $k$. Choose its scale so the bound on $k$ has width one and absorb that scale into both widths. Use $w=w_-+w_+$ in (1). This allows arbitrary skewness, including joins that move under standardization.

### Q · Uniform quantile bounds

For GEV use $z=(Y^{-\xi}-1)/\xi$ with the log limit and kernel $Y^{1+\xi}e^{-Y}$. For $-1\le\xi\le D$ with $D\ge1$,
$|z|\le|\log Y|\max(1,Y^{-\xi})$. Multiply the density by $(1+|z|)^{1+\eta}$ with $0<\eta<1/D$. At $Y\ge1$ exponential decay suffices. At $Y<1$ positive shapes leave a power at least $1-D\eta$ and shapes in $[-1/2,0]$ leave at least $1/2$. For $\xi<-1/2$ use $|z|\le2$ there. This includes the endpoint value at $-1$. Free shape lies in $[-1,1]$, and a held admissible shape needs only a larger fixed $D$. Fréchet with shape $a$ uses GEV shape $1/a$, centre $\mu+\sigma$ and width $\sigma/a$. Here $a$ is fixed positive or fitted above or at one.

For Tukey lambda on $u\le1/2$, $|z|=\int_u^{1-u}v^{\lambda-1}dv\le |\log u|\max(1,u^\lambda)$ and the kernel is at most $u^{1-\lambda}$. For $-D\le\lambda\le0$ take $\eta<1/D$. For $0\le\lambda\le1/2$ use the logarithmic bound and for $1/2<\lambda\le1$ use $|z|\le2$. Reflect for the other tail. The free-location fit restricts free shape to $[-1,1]$. A held negative shape only changes $D$.

### P · Moving Pareto thresholds

For $y=(x-m)/s>0$ the kernel is
$$
 k(y)=\frac{r}{\mathrm B(a,b)}y^{ra-1}(1+y^r)^{-a-b}.
$$
Here $r,a$ are held, $ra>2$, and $b$ is shape1 or one. Fixed $b>0$ gives (1) with width $s$ and tail exponent $1+rb$. For free $b$ the remaining rows hold $s$. At $b\le1$ the peak is bounded by the formula and bounded reciprocal beta factor. For $b\ge1$ use $z=b^{1/r}y$ and width $sb^{-1/r}$. The new prefactor is bounded since $b^a\mathrm B(a,b)\to\Gamma(a)$. For $b\ge N>a+1$ bound $(1+z^r/b)^{-a-b}$ by $(1+z^r/N)^{-N}$, and on $[1,N]$ by $(1+z^r/N)^{-a-1}$. Both give (1).

### F and V · Fatigue

Write $y=(x-\mu)/\beta$, $a=\alpha$. Up to a constant the kernel in $y$ is
$$
 a^{-1}(y^{-1/2}+y^{-3/2})\exp[-(y-1)^2/(2a^2y)].
$$
For fixed $a$ use (1) with width $\beta$. For moving $\mu$ and free $a$, $\beta$ is held. At $a\le1$ use centre $\mu+\beta$, width $a\beta$. Indeed with $z=|y-1|/(a\sqrt y)$ both $\sqrt y$ and its reciprocal are at most $1+z$, and $|y-1|/a\le z(1+z)$. At $a\ge1$ the peak is $O(a^2)$ by maximizing $a^{-1}y^{-3/2}e^{-1/(2a^2 y)}$ for $y\le1$ up to a constant. On the window away from $\mu$ the density is $O(1/a)$, sufficient with $\eta=1/2$.

With $\mu$ held use $\log(x-\mu)$. Writing $v=\log y$, the density is proportional to $a^{-1}\cosh(v/2)\exp[-2\sinh^2(v/2)/a^2]$. Put $z=2|\sinh(v/2)|/a$. Then $|v|/a\le z$ and $\cosh(v/2)\le1+az/2$. This gives bounded peaks for $a\ge1$ and (1) for $a\le1$ with width $a$ about $\log\beta$. For fixed truth both tails in $v$ decay faster than exponentially.

### N · Normal inverse Gaussian

A uniform bound even as $|\beta|/\alpha$ approaches one is useful here. Set
$$
 A=\alpha\delta,\quad t=(x-\mu)/\delta,\quad R=\sqrt{1+t^2},\quad
 h=\beta/\alpha,\quad c=\sqrt{1-h^2},\quad D=A(R-ht-c)\ge0 .
$$
The classical small and large argument asymptotics of $K_1$ and continuity give $K_1(z)\le C e^{-z}(z^{-1}+z^{-1/2})$. Substitution gives
$$
 \delta q\le C(R^{-2}+\sqrt A R^{-3/2})e^{-D}.
$$
For $A\le1$ this is (1) with width $\delta$. Otherwise retain twice the second term. When $Ac\le1$, $D\ge A/(2R)-1$. Hence $\delta q\le C A^{-1}(1+|t|/A)^{-3/2}$ by absorbing the inverse powers at $R/A\le1$. Both cases centre at $\mu$.

When $Ac>1$ take centre $\mu+\delta h/c$, width $w=\delta/(\sqrt A c^{3/2})$, $v=|x-m|/w$ with $m$ this centre, and $U=cR$. Then
$$
 wq\le C U^{-3/2}e^{-D},\qquad
 D=\frac{A(ct-h)^2}{R+ht+c}\ge\frac{v^2}{2U}.
$$
For $v\ge1$ maximizing in $U$ yields $Cv^{-3}$. For $v<1$, $U\ge1/4$ suffices directly, and for smaller $U$ use $D\ge Ac(1/(2U)-1)\ge1/(4U)$. This proves (1) uniformly with $\eta=1/2$.

### T · Log-concavity in a fixed coordinate

Use $v=\log(x-m)$ for a fixed lower endpoint $m$, usually zero, except where specified. Include the Jacobian. Each formula below is up to an additive constant in log density.

* Gamma, inverse gamma, transformed gamma and its inverse, exponential inverses, Weibull and its inverse, fixed-threshold Fréchet, Nakagami and Prentice generalized gamma away from zero shape have the form $Av-Be^{Cv}$, $B>0$. At zero Prentice shape use a normal, as for lognormal. For lgamma use $\log\log x$ and the gamma argument. Inverse Gaussian gives an affine term minus positive multiples of $e^v$ and $e^{-v}$. Power gives an affine term on a half-line.
* All fixed-threshold members of local group P, including GB2, and log-logistic give $Av-B\log(1+e^{Cv+D})$, $B>0$. Double Pareto gives two affine pieces with decreasing slopes. On fixed finite endpoints use the logit of the rescaled observation for beta, nsbeta and logitnormal. This gives the same log-sum formula for beta and a normal for logitnormal.
* With one moving nsbeta endpoint, use log distance from the **fixed** endpoint, reflecting if needed. For moving genbeta scale use $\log x$. The form is $Av+(b-1)\log(1-e^{r(v-d)})$ on $v<d$ with $r>0$ and moving-edge shape $b>2$ held.
* For exponentiated Weibull put $z=(x/s)^r$ and differentiate in $\log z$, affine in $v$. The expression is $\log z-z+(b-1)\log(1-e^{-z})$. The second derivative of the last logarithm lies in $[-z,0]$ because $z/(e^z-1)$ decreases and $z/(1-e^{-z})$ increases. For PGW the expression is $\log z+(b-1)\log(1+z)-(1+z)^b$. Its second derivative is $z/(1+z)^2$ times $b-1-b(1+z)^b(1+bz)<0$.

### B · Fixed upper endpoint

For genbeta with scale $s$ held and Kumaraswamy ($s=1$) use $y=-\log(x/s)$. The log density is $-ar y+(b-1)\log(1-e^{-ry})$ plus a constant. For $b\ge1$ it is concave. For $b<1$ the density decreases, hence is bounded by $1/y$. At each truth the density behaves like a constant times $y^{b-1}$ at zero and decays exponentially at infinity. This gives integrability of the log envelope, log density and log Jacobian.

### A · Fixed anchor

A decreasing density to the right of a fixed endpoint $m$ is at most $1/(x-m)$, by integration. Apply this to Pareto, half Student and GPD ($\xi\ge-1$). For lst and Tukey lambda with fixed centre and free shape the same argument works on either side with $1/|x-m|$. For Tukey, the quantile derivative $u^{\lambda-1}+(1-u)^{\lambda-1}$ increases from the middle towards the ends for $\lambda\le1$. This bypasses the missing uniform lower shape bound. Truth is bounded near the anchor and has some positive fractional moment by polynomial tails or bounded support (use Q for fixed Tukey shape). Thus the log envelope is integrable.

### C · All countable rows

Every pmf satisfies $q\le1$, so $B=-\log p$ works with zero penalty whenever entropy is finite. A finite positive fractional moment suffices by comparison with a normalized $(1+|k|)^{-2}$ as above. Finite supports are immediate. Zeta, Yule–Simon and beta-negative-binomial have power tails with exponents $s,1+\rho,1+\alpha$ respectively by their formulas and gamma ratios. Poisson inverse Gaussian has finite mean by mixing. The other infinite supports have at least stretched exponential tails by their formulas (discretized gamma, normal and Weibull by interval probabilities, Skellam by Poisson differences, CMP by the successive ratio including the admissible geometric case). This argument even allows comparison across integer cells. Selecting the correct cell from a consistent law needs a separation argument.

### X · Why the other 32 fail

Work on distinct data in the true support interior. In seven nsbeta and four genbeta rows one can hold a moving endpoint's own trial shape below one and approach the extreme observation from outside. Other factors tend to strictly positive finite limits. Likewise in 18 moving Pareto rows one can set $ra<1$ in P and approach the minimum. The true edge exponent exceeding two does not restrict the competing trials.

Two more Pareto rows hold $ra>2$ but free $s,b,m$. Set $s=e^{-j}$, $b=1/j$, $m=x_{(1)}-s$. Since $1/\mathrm B(a,b)\sim b$, the first density is of order $b/s$ and the others of order $b s^{rb}$, so the product diverges for every fixed sample size. In all-free fatigue set $\beta\downarrow0$, $a=\beta^{-1/2}$ and $\mu=x_{(1)}-\beta^2$. The first density is of order $\beta^{-2}$ and all others converge to positive finite values by F. Thus the 32 failures are genuine for the ordinary objective. Restricting the comparison to a small closed neighborhood is a different problem.
