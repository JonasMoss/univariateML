# From likelihood expansions to nonsingular information

A null direction is a linear combination of scores that vanishes almost surely. For a positive smooth piece its directional log derivative must vanish throughout the piece by continuity. With an unnormalized kernel it must be a common constant. Once full rank holds, restriction to any smooth immersion preserves it. These checks concern the regular parts specified in [applications](applications.md). They do not give global consistency or rule out distant aliases.

An alternative test uses DQM. The density derivative is $p_0 s$ in $L^1$ by factoring the difference of squares. Thus a null direction annihilates derivatives of all probabilities and characteristic functions. Where a positive continuous density has a differentiable quantile with continuous density locally in the trial, differentiating the cdf identity makes the quantile variation vanish. For moment arguments below the corresponding complete densities have local integrable derivative bounds weighted by every required polynomial, by the same exponential tails as in M. Equivalently use the derivatives at zero of their analytic transforms.

## E and L

In E the statistics listed are linearly independent modulo constants on their supports for positive interior parameters, with the following design conditions. A binomial probability requires size at least one. For CMB the second discrete difference of the log binomial coefficient is strictly negative at an interior count for size at least two. At size one only probability is identified. For CMP, the log factorial has nonconstant first differences. The continuous two-statistic pairs are independent by differentiation on the observation interval. Natural coordinate maps have full column rank, for example $(m,a)\mapsto(-a/(2m^2),-a/2)$ for inverse Gaussian. The positive rate, scale, logit and variance conversions have nonzero derivatives.

For L, varying a location-scale quantile gives $dm+z\,ds$ for every standardized quantile $z$. Two distinct values force both variations to vanish. The half family with fixed threshold needs one nonzero quantile.

## P and B

In P, a free threshold above exponent two produces a unique nonzero simple pole at the edge. After eliminating it, put $t=\log y$, $F=e^{pt}/(1+e^{pt})$. Shape and scale log derivatives modulo constants are spanned, with invertible coefficient change, by
$$
t,\quad \log(1+e^{pt}),\quad tF,\quad F.
$$
Indeed the $a,b$ terms are $pt-\log(1+e^{pt})$ and $-\log(1+e^{pt})$, the $p$ term is $at-(a+b)tF$, and the log-scale term is $p(a+b)F$. In a constant combination take $t\to-\infty$ to eliminate $t$ and the constant. Divide by $e^{pt}$ there to eliminate $tF$. At plus infinity the log term diverges while $F$ stays bounded. All listed restrictions are immersions.

In B the beta poles identify each moving endpoint and the logarithms then identify the shapes. For genbeta a moving upper edge has $b>2$ and supplies the unique pole. With it fixed, the singular log at one identifies the $b$ direction. The remaining combination is
$$
(p\,da+a\,dp)\log y-(b-1)dp\,y^p\log y/(1-y^p).
$$
Use zero then one to eliminate both coefficients if $b\ne1$. At $b=1$ the null equation is $p\,da+a\,dp=0$. Either one held suffices, and if both are free use only the regular stratum away from that ridge.

## J and T

For exponential-power half-kernels the exponent derivative has unique $|z|^v\log|z|$ growth. Each width contributes $|z|^v$ on its own side, and knot motion contributes signed multiples of $|z|^{v-1}$. At $v=1$ those last constants have opposite signs. This proves rank including the symmetric restrictions and snorm. In two-piece Student, the tail logarithm identifies the degrees of freedom, the limits at the knot fix the common constant of the raw shape combination at zero, and at the knot each side has a first-order location term and a second-order width term. This also works for one half with location fixed. The conversions to reported mean, deviation and skew have smooth inverses because the width ratio determines skew and the scale conversion is positive.

Double Pareto rates give separate linear terms on the two sides and the location score takes two distinct values. In Huber's central interval the linear and quadratic terms identify location and scale, then outside it the join derivative varies with distance. Triangular mode has the positive information calculated in J.

For sn with nonzero slant, on the tail favoring that slant the normal cdf factor has exponentially small log derivatives. The quadratic and linear terms identify scale and location, then slant contributes a nonzero score. At symmetry the location and slant are proportional, and either alone is independent of scale. For st at finite degrees of freedom, the unique log tail growth identifies degrees of freedom. At opposite infinities the location score tends to zero, log-scale scores tend to the same positive $\nu$, and slant scores have opposite nonzero signs by the displayed cdf factor in T. Eliminate scale and slant, then location. Positivity and decay exclude a constant location profile.

## W and Q

In trgamma the successive orders $z^p\log z,z^p,\log z$ identify power, scale and gamma shape. The reciprocal transformation preserves this. For gengamma at $Q\ne0$ use the smooth conversion to transformed gamma or its reciprocal, with gamma shape $Q^{-2}$, power $|Q|/s$ and scale $\exp(m-(s/Q)\log(Q^{-2}))$. At zero the shape score has a nonzero cubic term from $H'(0)=1/6$ against linear and quadratic terms.

For expweibull the orders $z^p\log z,z^p$ at infinity identify power and scale, then the exponent multiplies a nonconstant log factor. For pgw look at $\log(-\log S) = \log((1+z^p)^b-1)$, where $S$ is survival. At zero the divergent log term identifies $p$. At infinity the divergent log term then identifies $b$, and the remaining scale change is nonzero. For Gompertz the cumulative hazard is $a(e^{bx}-1)/b$ whose first two Taylor coefficients determine the two differentials. In shifted Gompertz the rate score diverges linearly and the shape score tends to $1/(1+\eta)$.

For frechet the varying quantile is $m+s e^{-u/a}$ over all real $u$. The constant, exponential and exponential times $u$ are independent. For fatigue the standardized normal quantile is $(\sqrt{y/b}-\sqrt{b/y})/a$, $y=x-m$. At fixed observation the location derivative supplies the sole $y^{-3/2}$ term near zero. The coefficients of $\sqrt y$ and its reciprocal then separate shape and scale.

For GEV and GPD at nonzero shape the quantile variations are combinations of $1,e^{-\xi u},u e^{-\xi u}$, with the last identifying shape. At zero use $1,u,u^2$. Fixing the GPD threshold preserves independence. Tukey symmetry identifies location. At negative shape the ratio of the shape derivative of the standardized quantile to the quantile diverges logarithmically at zero probability, as it does at shape zero by Taylor expansion. At positive shape below one half, cancellation of endpoint displacement forces $ds=s\,d\lambda/\lambda$, leaving a unique $u^\lambda\log u$ term. Then scale is identified.

## M and D

* For bhatt the mean, variance and fourth cumulant are $m,s^2+a^2/3,-2a^4/15$. For emg the first three cumulants are $m+1/\lambda,s^2+1/\lambda^2,2/\lambda^3$. Both have invertible derivatives in the strict interior. For foldnorm use the second and fourth moments of the underlying normal. Their combination $E X^4-3(E X^2)^2=-2m^4$ identifies nonzero location magnitude. The location derivative vanishes at symmetry.
* For nig use independent coordinates $(m,\delta,\gamma,\beta)$ as in M and the log moment generating function $mt+\delta(\gamma-\sqrt{\gamma^2-2\beta t-t^2})$ near zero, obtained by the inverse Gaussian integral. Multiply a zero directional derivative by the square root. A linear polynomial times this root equals a quadratic polynomial. The radicand has two simple roots so is not a rational square. The linear polynomial and quadratic must both vanish. The quadratic coefficient gives $d\delta=0$, the constant then gives $d\gamma=0$, and the remaining terms $dm=d\beta=0$.
* For pig the first two factorial moments are $m,m^2+m^3/a$. For skellam the mean and variance are the difference and sum of the rates. For dnorm two distinct bin boundaries identify normal location and scale by differentiating their cdf values. For dweibull use survival at 1 and 2. For dgamma every bin integral of a zero directional density derivative vanishes. A nonconstant combination of $1,\log x,x$ has at most two zeros and cannot change sign in every bin.
* For bbinom at size at least two recover the mean and second moment of the mixing beta from factorial moments divided by those of the design, hence its positive shape pair by smooth inversion. At size one only the success probability remains, with nonzero derivative in either single free shape. For nbinom the consecutive ratio $(k+r)(1-p)/(k+1)$ separates both directions. For yulesimon use the probability at one. For bnbinom the ratio is $(k+r)(k+b)/[(k+1)(k+a+b+r)]$. In a null direction the logarithmic derivative is identically zero as a rational function of $k$. The distinct last pole forces $d(a+b+r)=0$. The other poles force $dr=db=0$ unless $r=b$, in which case $dr=-db$ is the sole remaining null direction. This exchange symmetry also needs label selection away from equality.

For historical comparisons and details of the held regimes see the earlier [continuous I](../evaluations/2026-11-04-dqm-a-report.md), [continuous II](../evaluations/2026-11-04-dqm-b-report.md), [discrete](../evaluations/2026-11-04-dqm-c-report.md) and [moving feature](../evaluations/2026-11-04-infer-moving-report.md) reviews. The charts here include extra free endpoints and free Huber shape.
