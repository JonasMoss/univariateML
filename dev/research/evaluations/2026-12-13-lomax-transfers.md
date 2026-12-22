# Which likelihoods inherit Lomax uniqueness?

[Issue #64](https://github.com/JonasMoss/univariateML/issues/64) · 2026-12-13 · Written analysis of uncensored base models

**Six complete rows on the stated data class.** The proof uses [real Schanuel](../transcendence/README.md) for two rationally independent real exponents. On a nonempty sample of positive algebraic observations (positive algebraic excesses for shifted families), with any specified power held at a positive rational number, each row below has at most one attained finite maximum. This includes every finite positive binary64 sample and every positive finite binary64 power. For shifted models use finite binary64 observations strictly above a finite binary64 threshold. No restriction on the number of distinct observations is needed.

The table uses the held sets in the [base atlas](../existence-atlas/atlas.csv) with one-sided uniqueness. The family links give the density and coefficient conventions. Write $u=x$ or $u=x-\text{min}$ when a threshold is held, and $s$ for scale. The exponent $d$ gives the transformed observation $y=u^d$. The last column names the optimized excluded face on the $u$ scale.

| Family | Held | $d$ | Lomax shape $\kappa$ | Lomax rate $r$ | Face |
|---|---|---:|---|---|---|
| [lomax](../../../univariateML-cpp/include/cppunivariate/distributions/lomax/README.md) | all free | $1$ | $\kappa$ | $r$ | exponential |
| [invpareto](../../../univariateML-cpp/include/cppunivariate/distributions/invpareto/README.md) | all free | $-1$ | shape | $s$ | inverse exponential |
| [pareto2](../../../univariateML-cpp/include/cppunivariate/distributions/pareto2/README.md) | min | $1$ | shape | $1/s$ | exponential |
| [burr](../../../univariateML-cpp/include/cppunivariate/distributions/burr/README.md) | shape2 $=c$ | $c$ | shape1 | $s^{-c}$ | Weibull with power $c$ |
| [invburr](../../../univariateML-cpp/include/cppunivariate/distributions/invburr/README.md) | shape2 $=c$ | $-c$ | shape1 | $s^c$ | inverse Weibull with power $c$ |
| [pareto4](../../../univariateML-cpp/include/cppunivariate/distributions/pareto4/README.md) | min + shape2 $=c$ | $c$ | shape1 | $s^{-c}$ | Weibull with power $c$ |

## Proof and arithmetic scope

In each row the joint density contribution is
$$
 |d|u^{d-1}\,\kappa r(1+ru^d)^{-1-\kappa}.
$$
The change of free coefficients is a smooth bijection of positive quadrants with smooth inverse ($s=r^{-1/d}$ in the scale rows). The total log likelihood differs from Lomax by the fixed quantity
$$
 J=n\log|d|+(d-1)\sum_i\log u_i .
$$
Thus stationary points correspond in both directions, and all likelihood ratios and maximizing sets transfer. The same Jacobian multiplies the limiting density when $r\downarrow0$ and $\kappa r\to h>0$. The limit is $|d|u^{d-1}h\exp(-hu^d)$ with optimum $h=1/\bar y$, or scale $h^{-1/d}$ in the power family. This compares the face with the **same** power. Optimizing over other powers would change the question.

For rational $d=m/b$, $b>0$, each $y$ solves $Y^b-u^m=0$ over the algebraic numbers. This remains valid for negative $m$. Exact subtraction, inversion and taking roots can leave the binary64 set. For instance $3^{-1}$ is nondyadic and $2^{1/2}$ is irrational. Neither fact impairs the proof. Finite binary64 numbers, including subnormals, are dyadic rationals. The argument concerns their exact real transforms even when machine arithmetic would overflow or underflow.

Apply the [Lomax theorem and corollary](2026-12-13-lomax-transcendence.md). Distinct stationary rates have transcendental ordinary likelihood ratio under the stated assumption. The bijection therefore gives the claimed uniqueness whenever a finite maximum exists. **Unconditionally** a finite stationary point cannot tie the matched optimized face by the [exponential exclusion](2026-11-25-ties-math-report.md#unconditional-exclusion-of-a-finite-lomaxexponential-tie). In particular any attained maximum strictly beats that face. Neither result implies existence, a separation bound or a certification rule for rounded data.

It suffices that all $(u_i/u_1)^d$ are algebraic. Dividing $y$ by $y_1$ and multiplying $r$ by $y_1$ preserves comparisons. An arbitrary algebraic power is insufficient as a guarantee of this hypothesis, since $2^{\sqrt2}$ is transcendental by Gelfond–Schneider. With arbitrary real samples even $d=1$ permits [two finite winners](2026-11-25-lomax-uniq-math-report.md#exact-tie-construction). The inverse maps carry such examples to every row. The atlas directions for unrestricted real data stay unchanged.

A zero excess violates the transform hypotheses. For Pareto II, $j>0$ threshold observations give divergence as $s\downarrow0$ at fixed sufficiently small positive shape $k$, since the likelihood scales as $s^{k(n-j)-j}$. Pareto IV at $c=1$ has the same behavior. At $c<1$ or $c>1$ its threshold density is respectively infinite or zero. A moving threshold changes the data in the optimization. Holding either remaining coefficient instead gives the usual unique conditional solution on positive data, by strict shape concavity or the strictly increasing mean of $ry/(1+ry)$ in the rate score.

## Special holds and submodels

In [beta prime](../../../univariateML-cpp/include/cppunivariate/distributions/betapr/README.md) put $p=$ shape1, $q=$ shape2 and $a=1$. In [GB2](../../../univariateML-cpp/include/cppunivariate/distributions/gb2/README.md) and [Feller–Pareto](../../../univariateML-cpp/include/cppunivariate/distributions/fpareto/README.md) put $p=$ shape3, $q=$ shape1 and hold $a=$ shape2 positive rational. Also hold min in Feller–Pareto and use strictly positive excesses. In all cases scale is free. With $v=(u/s)^a$ the density is $av^p/[u B(p,q)(1+v)^{p+q}]$.

- Holding $p=1$ leaves $\kappa=q$, $d=a$, $r=s^{-a}$ and the matched Weibull face.
- Holding $q=1$ leaves $\kappa=p$, $d=-a$, $r=s^a$ and the matched inverse Weibull face. This follows by replacing $v$ with $1/v$ and interchanging the beta shapes.

Both conclusions follow from $B(1,k)=1/k$ and the same proof above. At $a=1$ the faces reduce to exponential and inverse exponential. The two one-sided beta-prime rows improve **only at the unit hold by this argument**. The joint power and single beta-shape holds in GB2 and Feller–Pareto are absent as separate rows in the base atlas. The listed single beta-shape holds (plus min for Feller–Pareto) leave power free. A fitted value equal to one does not constrain competing fits to that slice.

In [GPD](../../../univariateML-cpp/include/cppunivariate/distributions/gpd/README.md) with mu held the positive-shape branch has $\kappa=1/\xi$, $r=\xi/\sigma$ on excesses. Its exponential limit is attained in the larger family. The transfer alone misses negative shapes and the uniform endpoint. See the [separate GPD analysis](2026-12-13-gpd-uniqueness.md) for the full comparison.

## Where the rank argument stops

The [earlier open comparisons](2026-11-25-ties-math-report.md#open) require more than a count of equations. For Lomax, two independent exponents and their exponentials lie in an algebraic extension of a field of transcendence degree at most one under a tie. The following score identities do not give that same bound. Bars denote sample means.

### Free power and paralogistic

Use $t_i=\log(u_i/s)$, $v_i=e^{ct_i}$, $w_i=v_i/(1+v_i)$ and $A=\overline{\log(1+v)}$. In inverse models replace $t_i$ by $-t_i$. For [Burr](2026-11-25-burr2-math-report.md) the mean log likelihood is
$$
 L=\log(kc)-\overline{\log u}+c\bar t-(k+1)A.
$$
At an all-free stationary point,
$$
 k=1/A,\qquad (k+1)\bar w=1,\qquad
 1/c+\bar t-(k+1)\overline{tw}=0 .
$$
Thus $A=\bar w/(1-\bar w)$ and $e^{nA}=\prod_i(1+v_i)$. A tie equates $(kc)^n\prod_i v_i/\prod_i(1+v_i)$ between the two fits after removing common factors. Each fit now has its own powers $v_i/v_1=(u_i/u_1)^{\pm c}$. Even algebraic observations give no fixed algebraic coefficients for these ratios at an unknown $c$. The power score involves logarithms as well. One needs a rank bound for the joint exponents and a matching field bound accounting for these powers at both fits. The fixed-power comparison also leaves the optimized free-power Weibull and Pareto comparisons open. The reciprocal faces are inverse Weibull and power.

For [paralogistic](2026-11-25-paralogis-math-report.md) set $k=c$. The scale score still applies when scale is free. For either free or held scale the shape equation becomes
$$
 2/c+\bar t-A-(c+1)\overline{tw}=0 .
$$
Here $A=1/c$ is unavailable. Equality of $L$ now involves $(c+1)A$ with a fitted multiplier, in addition to the unknown powers. For held scale the scale equation is absent too. The same gap remains after inversion.

### Fréchet with free location

For [Fréchet](2026-11-25-frechet-math-report.md) write $t_i=\log((x_i-\mu)/\sigma)$ and $v_i=e^{-\lambda t_i}$. Then
$$
 L=\log(\lambda/\sigma)-(\lambda+1)\bar t-\bar v,\qquad
 \overline{(\lambda+1-\lambda v)/(x-\mu)}=0 .
$$
Free scale gives $\bar v=1$. At an interior shape the equation is $1/\lambda=\overline{t(1-v)}$. A held scale removes the first identity and at the included shape bound $\lambda=1$ the shape derivative need only be nonpositive. The [shape-one versus optimized Gumbel exclusion](2026-11-25-ties-math-report.md#L55) on rational data uses free scale and algebraic finite profile height after removing $e^{-n}$. A competing interior fit involves logarithms of unknown shifted observations and their products with the fitted shape. Equality of $L$ does not supply a rational function of a single argument with algebraic coefficients or the required independence of those exponents.

### Skellam with both rates free

Write $d=|\bar x|$, $z=2\sqrt{\mu_1\mu_2}$, $H=\sqrt{z^2+d^2}$ and $n_k$ for magnitude counts. The fitted difference is $\bar x$. At a positive stationary argument,
$$
 nH=\sum_k n_k z I'_k(z)/I_k(z),\qquad
 e^{nL}=e^{-nH}\big((H+d)/z\big)^{nd}\prod_k I_k(z)^{n_k}.
$$
The [Bessel recurrence and Siegel argument](2026-11-25-skellam2-math-report.md#an-arithmetic-obstruction) force $z$ transcendental for rational weights and mean. They express the ratios $I_k/I_0$ via $z$ and $I_1/I_0$, leaving the absolute factor $I_0(z)^n$ in the height. At $d=0$ a tie requires $e^{n(z_2-z_1)}=\prod_k(I_k(z_2)/I_k(z_1))^{n_k}$. Neither this relation nor comparison with the feasible one-sided Poisson optimum controls the absolute Bessel values at transcendental arguments. A new relation or independence theorem for those values and exponentials would be needed for this approach. Real-weight crossings alone do not establish integer coexistence.
