# Verifying the free charts

Each section supplies (U) and the two stochastic bounds (2) of [theory](theory.md), hence (3). Each works locally at every fixed parameter satisfying its stated conditions. These are **likelihood results**. Positive rank, global identification, confinement, integer selection and implementation are distinct claims. The [ledger](coverage.csv) records which chart to use. Family names refer to the [density dossiers](../../../univariateML-cpp/include/cppunivariate/distributions/).

## How to use these calculations

Work on a sufficiently small compact parameter box in the stated open domain. All positive parameters then have positive lower bounds. Constants can depend on the box. For a density proportional to $k$ use $w=\sqrt{k}$, so $4|\nabla w|^2=k|\nabla\log k|^2$ in its positive region. Omit fixed null points. At moving boundaries use the stated continuous extension. Smooth changes of coordinates and holding any subset are covered by Section 4 of the theory. In particular, smooth scalar normalizers need not be definable. The elementary kernels with powers below use the real exponential field. When a normalizer is removed, apply the energy argument to the raw kernel and normalize by its norm. A parameter-dependent substitution in an energy integral is only an integration device. Take derivatives at fixed observation first.

## E. Natural exponential charts

For a fixed carrier and statistic $T$, let $w_\eta=\exp(\eta^TT/2)$ relative to that carrier. Put a closed coordinate box strictly inside the natural domain and surround it by a slightly larger such box. The squared derivative supremum on the inner box is bounded by a constant times the sum of the exponential kernels at the outer vertices, since the extra coordinate margins absorb $1+|T|^2$. These integrals are finite by construction. Section 4's smooth alternative gives the conclusion without any definability assumption. Information in natural coordinates is the covariance of $T$, positive definite exactly when there is no affine dependence a.s. Normalization and restriction give the claimed charts.

| Families | Statistics or fixed reduction | Interior conditions |
|---|---|---|
| beta | $\log x,\log(1-x)$ | positive shapes |
| gamma, exp, invgamma, invexp, lgamma | $\log y,y$ for gamma, $y$ for exponential. Use reciprocal for inverse families and $y=\log x$ for lgamma | positive shape and rate or scale |
| norm, lnorm, logitnorm | $y,y^2$ after identity, log or logit | positive scale |
| invgauss | $x,1/x$ with carrier $x^{-3/2}$ | both natural coefficients negative |
| naka, rayleigh | squared observation is gamma or exponential | positive parameters |
| hnorm | square the distance above the fixed endpoint | positive scale |
| pareto, power | signed log ratio to fixed endpoint is exponential | positive shape |
| pois, geom, lgser, zeta, dlaplace | count, log count for zeta, absolute distance to fixed integer for dlaplace | positive Poisson mean, zeta exponent above one, remaining probabilities strictly between zero and one |
| cmp | $k,\log(k!)$ | positive intensity and dispersion |
| binom, cmb | $k,\log {N\choose k}$ with fixed size, omitting the second statistic for binom | interior probability, finite dispersion in its ambient chart |

The binomial coefficient statistic is constant at size one. Drop an unidentified coordinate before making an inverse-information assertion. This calculation never differentiates a size label.

## L. Elementary location and scale

For $z=(x-m)/s$ and a fixed locally absolutely continuous root $q(z)$, the two derivatives of $s^{-1/2}q(z)$ are $-s^{-3/2}q'(z)$ and $-s^{-3/2}(q/2+zq')$. Thus $\int(1+z^2)|q'|^2<\infty$ gives continuous energy by substitution. Use Section 3 for definable roots. For logis and Laplace the density decays exponentially and the log slope is bounded a.e. For Gumbel $e^{-z}$ is exponential and the log slope is $e^{-z}-1$. Its squared product with $1+|z|$ is integrable by finite polynomial moments of an exponential variable and integrability of squared logs at zero. For Cauchy and slash the density is $O(|z|^{-2})$ at infinity with log slope $O(1/|z|)$. For slash use the removable value of $(1-e^{-z^2/2})/z^2$ at zero. For hcauchy fix the endpoint and restrict the scale calculation to one half. The log data for Weibull, inverse Weibull and llogis are location-scale forms of reflected Gumbel, Gumbel and logistic. The transformations have fixed Jacobians.

## P. Power tails and moving lower endpoints

One kernel covers GB2, Feller–Pareto, beta prime, Burr, inverse Burr, both paralogistics, inverse Pareto, Lomax and Pareto II–IV. Write $y=(x-m)/s>0$ and use
$$
k=s^{-1}y^{pa-1}(1+y^p)^{-(a+b)},\qquad a,b,p,s>0.
$$
GB2 and Feller–Pareto use $(a,b,p)=(\text{shape3},\text{shape1},\text{shape2})$. Beta prime fixes $p=1$. Burr and Pareto IV fix $a=1$, inverse Burr fixes $b=1$, Pareto III fixes both to one. Paralogistic ties $b=p$ in Burr, its inverse ties $a=p$ in inverse Burr. Inverse Pareto takes $b=p=1$. Lomax and Pareto II take $a=p=1$, with reciprocal scale for the rate convention.

At fixed observation all shape log derivatives are bounded by $C(1+|\log y|)$ since $y^p/(1+y^p)\le1$. The scale log derivative is bounded. The threshold log derivative is bounded by $C/y$. Against $k\,dx$ the resulting squares are dominated by powers $y^{\inf(pa)-1}$ at zero and $y^{-1-\inf(pb)}$ at infinity times $C(1+\log^2 y)$ and, only for a moving threshold, an additional $1+y^{-2}$. Thus take $pa>2$ when the threshold moves. At that edge the zero extension is continuous. With fixed threshold no such restriction applies. This gives continuous energy by dominated convergence. The stationary and moving cases use the same nuisance calculation.

## B. Bounded power edges
Let $l<u$ and $a,b>2$. Use the unnormalized square root
$$
w(x)=(x-l)_+^{(a-1)/2}(u-x)_+^{(b-1)/2}.
$$
Its section is continuous in all four parameters, and smooth locally at the truth for every $x$ except the two endpoints. Inside the support its four derivatives are $w$ times
$$
-\frac{a-1}{2(x-l)},\qquad \frac{b-1}{2(u-x)},\qquad
\tfrac12\log(x-l),\qquad \tfrac12\log(u-x).
$$
Outside, they vanish away from contact. After substituting $y=(x-l)/(u-l)$, the squared gradient integral varies continuously by domination on $0<y<1$. On a compact parameter box with shapes bounded below by $a_*,b_*>2$ and width bounded away from zero, a constant times $y^{a_*-3}(1-y)^{b_*-3}(1+|\log y|^2+|\log(1-y)|^2)$ suffices. This domination is in standardized coordinates. Taking the pointwise supremum of the squared endpoint derivative in the original observation coordinate could give infinity on a whole interval for a shape below three.

Section 3 of the theory and normalization now give (U) jointly. The four score directions are independent after centering, by the distinct poles and logarithms at the two ends. A small closed ball in this chart admits a maximum. Allowing shapes below one far from the truth can destroy global attainment. With both endpoints held the same test works for **all** positive shapes, since only logarithms remain. At exponent two a free endpoint has a nonintegrable squared derivative. Below two the lost mass alone rules out DQM for an inward displacement.

For nsbeta with just one endpoint moving, only that endpoint contributes a pole. The opposite shape need only be positive. For example, differentiate $\log[(x-l)^{a-1}(u-x)^{b-1}]$ with $u$ held. The only distance denominator is $x-l$.

For genbeta put $y=x/s\in(0,1)$ and
$$
k=s^{-1}y^{pa-1}(1-y^p)^{b-1}
$$
with $a,b,p$ the three shapes in order. Kumaraswamy fixes $a=s=1$. Near one, $1-y^p$ is uniformly comparable to $1-y$ and $y^p\log y/(1-y^p)$ is bounded. Shape log derivatives grow at most logarithmically at either end. The scale derivative is bounded near zero and $O((1-y)^{-1})$ near one. Thus $b>2$ suffices for moving scale. With scale held, all positive shapes give (U), even on the ridge $b=1$ where $a,p$ enter only through their product at fixed $b$. Restrict the rank conclusion accordingly.

## J. Joins and cusps
Use $w(x)=\exp(-|z|^v/2)$, $z=(x-m)/s$, $s>0$, $v>1/2$. At each fixed trial only the join $x=m$ needs to be omitted from differentiation. For $x$ different from the true join, an observation-dependent neighborhood avoids it. The absolute derivatives for location, scale and exponent respectively are
$$
w\frac{v}{2s}|z|^{v-1},\qquad
w\frac{v}{2s}|z|^v,\qquad
\tfrac12w|z|^v\big|\log|z|\big|.
$$
In the squared gradient integral use $dx=s\,dz$. For $v$ in a compact interval $[v_*,v^*]$ above $1/2$ and scale in a compact positive interval, the near-zero bound is a constant times $|z|^{2v_*-2}(1+\log^2|z|)$, and at infinity the factor $\exp(-|z|^{v_*})$ dominates all required powers and logarithms. This gives (U) in all three parameters. At $v=1/2$ the location derivative has infinite squared integral. With location held, all positive exponents work. This is the same calculation as for beta in the sense that we integrate at each trial before asking for continuity.

This proves GED with its physical scale replaced by the kernel width, a smooth positive conversion on compact positive exponent intervals. For SGED use the same two half-kernels with separate positive widths $s_-,s_+$ about a single knot. The integrals split into two copies. For snorm and sstd use the Gaussian and Student versions of these half-kernels, matching their heights at the knot. In each case join continuity is automatic. The conversion from knot, common width and width ratio to mean, standard deviation and skew uses the first two half-moments. They are smooth by the gamma formulas for GED and ordinary Student formulas for $\nu>2$. For example, for half-kernel integrals $M_j=\int_0^\infty z^j k(z)dz$ the signed moment about the knot is $(s_+^{j+1}+(-1)^j s_-^{j+1})M_j/[(s_++s_-)M_0]$. The variance is positive, so centering and scaling are smooth. A fixed reported mean alone need not freeze the knot. Use the moving-knot proof for $v>1/2$, including the ambient extension at $v=1$. For a genuinely fixed knot remove the location derivative.

For dblpareto take logs of data. The density about the knot is proportional to $e^{-r_+z}$ on the right and $e^{r_-z}$ on the left, with positive rates. Log derivatives grow at most linearly against uniform exponential tails. For Huber the loss is $z^2/2$ up to $|z|=e$ and $e|z|-e^2/2$ outside. At any finite positive join $e$ the same tail and derivative bounds apply, also for the $e$ derivative. For triang with endpoints standardized to zero and one and mode $c$ interior, the two roots $\sqrt{2x/c}$ and $\sqrt{2(1-x)/(1-c)}$ agree at the join. The two log slopes in $c$ are $-1/c$ and $1/(1-c)$ on sets of masses $c$ and $1-c$. The information $1/[c(1-c)]$ is continuous.

## T. Student tails and skew

For lst, std and ht use the kernel $(1+z^2/\nu)^{-(\nu+1)/2}$ in the usual standardized coordinate. Location and scale log derivatives are bounded, and the degrees-of-freedom derivative is $O(1+\log(1+|z|))$. A common squared root-gradient bound in the original observation is $C(1+|x|)^{-1-\nu_*}(1+\log^2(1+|x|))$ with $\nu_*>0$. Restrict to a fixed half-line for ht and use the smooth variance conversion for std at $\nu>2$. For st multiply the ordinary Student density by
$$
2T_{\nu+1}\left(\alpha z\sqrt{(\nu+1)/(\nu+z^2)}\right).
$$
Its argument and parameter derivatives are bounded on the box. The cdf and its needed first derivatives are continuous on compact argument and shape ranges by integrating the same Student derivative bound. The multiplier is bounded away from zero. Section 4 therefore applies directly without assuming definability of a varying cdf. For sn replace the factor by $2\Phi(\alpha z)$ and the base by normal. The normal reverse hazard is $O(1+|\alpha z|)$ by the Mills bound, so polynomial factors times a common Gaussian tail dominate. At zero slant the location and slant scores are collinear if both are fitted.

## W. Positive shapes and thin tails

Write $z=x/s>0$ with fixed lower support unless stated otherwise. The following bounds are uniform on small compact boxes.

* For trgamma the density in $z$ is proportional to $z^{pk-1}e^{-z^p}$. All log derivatives are bounded by $C(1+z^p)(1+|\log z|)$. At zero use $\inf(pk)>0$, and at infinity use the stretched exponential with the smallest power. Reciprocal data give invtrgamma.
* For expweibull the extra factor beyond Weibull is $(1-e^{-z^p})^{b-1}$ up to a constant. At zero the combined density is $O(z^{\inf(pb)-1})$, with at most logarithmic score growth since $u/(e^u-1)\le1$. At infinity the extra log derivatives are bounded. For pgw use $z^{p-1}(1+z^p)^{b-1}\exp(1-(1+z^p)^b)$. The near-zero exponent is $p-1$ and the upper tail is bounded by a polynomial times $\exp(-z^{\inf(pb)})$ for $z\ge1$. Differentiation adds only powers and logs.
* For positive Gompertz parameters $a,b$ the density is $a\exp(bx-a(e^{bx}-1)/b)$. The squared log derivatives grow at most as $C(1+x)^2 e^{2b^*x}$, dominated after multiplication by the double exponential tail. Shifted Gompertz has density $b e^{-bx-\eta e^{-bx}}[1+\eta(1-e^{-bx})]$ for $x>0$. Positive parameters give bounded bracket away from zero and at most linear scores against exponential tails.
* For frechet take $z=(x-m)/s>0$ and density proportional to $s^{-1}z^{-1-a}e^{-z^{-a}}$. The location score adds a factor $1/z$ to the bound $C(1+z^{-a})(1+|\log z|)$ for other scores. The left exponential dominates all powers, and the right power tail integrates squared logs. For fatigue use $y=x-m>0$, density proportional to $(y+b)y^{-3/2}\exp[-(y/b+b/y-2)/(2a^2)]$. Scores are bounded by a polynomial in $y,1/y$ against $C(y+b)y^{-3/2}e^{-c(y+1/y)}$. Both roots extend continuously by zero, so the argument includes moving location.
* For gengamma in the Prentice chart use $z=(\log x-m)/s$ and the unnormalized kernel density on log data $s^{-1}\exp[-z^2 H(Qz)]$, $H(t)=(e^t-1-t)/t^2$, $H(0)=1/2$. This removes the possibly singular normalizing formula at zero. From $H(t)=\int_0^1(1-v)e^{vt}dv$ we have $0\le H'\le H$. Also $H(t)\ge c/(1+|t|)$ by integrating over the first $1/(2+2|t|)$ units. Write $D=z^2 H(Qz)$. For $|z|\ge1$, $D\ge c'|z|$, and log derivatives are bounded by $C(1+|z|)^2(1+D)$. Multiplication by $e^{-D}$ absorbs the powers of $D$. On bounded $z$ all expressions extend smoothly. This includes $Q=0$.

## Q. Moving supports through quantiles

For a monotone representation $x=m+s z(u)$ with fixed latent density $b(u)$, the log density at the trial's own quantile is $\log b(u)-\log s-\log|z'(u)|$. To compute its score, differentiate first holding $x$ fixed, thus using
$$
\partial_\theta u=-\frac{\partial_\theta(m+s z(u))}{s z'(u)}
$$
with the derivative in the numerator taken at fixed $u$. Integrate the squared score against $b(u)du$. Definability follows by uniqueness of the inverse and the elementary formulas, with the exponential field understood. At finite moving endpoints below, the limiting density is zero. For parameters tending to an interior trial and observations approaching a finite endpoint the inverse coordinate must tend to the corresponding end by monotonicity. The density bounds below then give continuity of the zero extension.

**Tukey lambda.** Use uniform $0<u<1$ and $z=(u^\lambda-(1-u)^\lambda)/\lambda$ with the logarithmic limit at zero. On $u<1/2$ put $A=z'=u^{\lambda-1}+(1-u)^{\lambda-1}$. On a compact interval with $\lambda\le L<1/2$, $A\asymp u^{\lambda-1}$, $|A'/A|\le C/u$ and $|\partial_\lambda\log A|\le C(1+|\log u|)$. Integrating $t^{\lambda-1}$ between $u$ and $1-u$ and differentiating under this integral gives
$$
|z|+|\partial_\lambda z|\le C(1+|\log u|^2)\max(1,u^\lambda).
$$
Thus all scores are bounded by $C(1+|\log u|^2)u^{-\max(0,L)}$, square integrable. Reflect at the other end. This includes the logistic chart. The inverse density factor $1/A$ vanishes uniformly at the ends.

**GEV and GPD.** Take $Y$ standard exponential for GEV and uniform on $(0,1)$ for GPD, put $u=\log Y$ and $z=(e^{-\xi u}-1)/\xi$, extended to $-u$ at zero. The threshold $m$ is fixed for GPD. The density at the quantile is $s^{-1}e^{(1+\xi)u}$ times $e^{-e^u}$ for GEV and times one for GPD. On a compact shape interval $l\le\xi\le L$ with $l>-1/2$, $z'=-e^{-\xi u}$. From $z=-\int_0^u e^{-\xi t}dt$,
$$
|\partial_\theta u|\le C(1+u^2)\max(1,e^{\xi u}).
$$
The score also includes the explicit $u$ shape term and a factor bounded by $C(1+e^u)$ multiplying $\partial_\theta u$. At minus infinity squared integrability follows from $1+2\min(l,0)>0$ against $e^u du$. At plus infinity GEV has superexponential decay. The density vanishes uniformly at the moving ends by the same formulas. These bounds and pointwise continuity in parameters at fixed latent coordinate prove energy continuity through zero. For GPD the finite left endpoint is fixed and may be discarded as a common null point.

## M. Integrating out a latent variable

We verify the smooth alternative of Section 4 **before** observation. In each case the complete log derivatives have polynomial bounds in the listed variables. The product of the density and the squared bounds is integrable uniformly by the majorants given here. These are bounds on the original joint observation coordinates with fixed integration measure. Strictly positive marginal norms hold on their fixed support.

* For bhatt take independent uniform $U$ on $[-1,1]$ with $X\mid U\sim N(m+aU,s^2)$. The means are bounded and a common Gaussian tail times a polynomial works. For emg use $Y$ exponential of rate $\lambda$, $X\mid Y\sim N(m+Y,s^2)$. Use $Ce^{-cY-c(x-Y)^2}$ times a polynomial. For foldnorm sum the two normal densities at $x,-x$ for $x>0$, treating sign as latent.
* For nig put $\gamma=\sqrt{\alpha^2-\beta^2}>0$, $\delta>0$. Use mixing density proportional to $y^{-3/2}\exp[\delta\gamma-(\delta^2/y+\gamma^2 y)/2]$ with factor $\delta/\sqrt{2\pi}$ and conditional $N(m+\beta y,y)$. Integration gives the dossier kernel by the integral representation of $K_1$. A common joint bound is $Cy^{-2}\exp[-c(y+1/y+x^2/y)]$. Indeed $x^2/y\le3[(x-m-\beta y)^2/y+m^2/y+\beta^2 y]$, and the mixing exponent controls the last two terms uniformly. Derivatives add powers of $x,y,1/y$ only. Integrate in $x$ first. This is strictly inside $\alpha>|\beta|$.
* For pig use a Poisson count conditional on an inverse Gaussian mean variable $Y$ of mean $m$ and shape $a$. Its mixing density is bounded by $Cy^{-3/2}e^{-c(y+1/y)}$, and its scores grow at most linearly in $y+1/y$. The conditional Poisson kernel sums to one and has no model parameters. The mixture identity follows by integrating $y^{k-3/2}\exp[-(1+a/(2m^2))y-a/(2y)]$ using the defining Bessel integral.
* For skellam observe the difference of independent Poisson counts, with counting measure on each fiber. Complete score bounds grow linearly in the two counts and the factorial tails dominate them uniformly.
* For dgamma and dnorm the observation is the integer bin $[k,k+1)$ of a gamma or normal draw. Integrate using Lebesgue measure in that bin. The larger-box bound in E is a common majorant for the complete gradients and the bin probabilities are positive. A similar binning of Weibull with survival $\exp(-a x^b)$ gives dweibull with $a=-\log(\mathrm{shape1})$, $b=\mathrm{shape2}$. Near zero the common squared-gradient bound is $C x^{b_*-1}(1+\log^2 x)$ and at infinity polynomial times stretched exponential.

## D. Other counts

For bbinom and fixed integer size the probabilities are positive smooth functions on a finite set, so the smooth alternative is immediate. For nbinom with real size $r$, probabilities have a uniform exponentially decaying bound times a polynomial in $1+k$, with score growth $O(1+k)$. For bnbinom and yulesimon the uniform bound is $C(1+k)^{-1-a_*}$ and scores grow at most logarithmically. Here $a_*$ is a positive lower bound on alpha and on rho respectively. Indeed the count-dependent factors apart from a geometric term for nbinom are
$$
\frac{\Gamma(k+r)}{\Gamma(k+1)},\qquad
\frac{\Gamma(k+r)\Gamma(k+b)}{\Gamma(k+1)\Gamma(k+a+b+r)},\qquad
\frac{\Gamma(k)}{\Gamma(k+1+\rho)}
$$
respectively, with $b$ the beta shape. Uniformity follows by expressing each gamma ratio as the exponential of the integral of the digamma function between the two arguments and using $\psi(k+t)=\log k+O(1/k)$ uniformly for bounded shifts at large $k$. Differentiate the log ratios directly for the score bounds. Hence the smooth alternative works. Bnbinom allows the exchange $b\leftrightarrow r$ and the free directions can lose rank at equality. This does not affect the square-root expansion.

## Interpretation of the checks

All intervals above are local to fixed truths. Positive shapes and scales stay finite and away from forbidden endpoints. The [global inventory](../asymptotics-coverage/README.md) supplies the fitting restrictions. The likelihood checks do not imply that each public parameter is identifiable. For example a nonstandard beta endpoint above exponent two can have a Gaussian local law even though fitting its shape globally permits a spike. Conversely a fixed endpoint allows a very singular density near that endpoint without creating an irregular score for shape. The [rank register](rank.md) gives separate checks for the estimator step.
