# Normal inverse Gaussian likelihood attainment and limits

TASK-601.2 · 2026-11-30 · Base 238a588b7b609655c062a0d0d5aab6ef33a369b2

**Proved.** The nondegenerate competitive escapes are normal, Cauchy, skew-Cauchy, and translated or reflected inverse Gaussian, including its Lévy endpoint. The remaining escapes concentrate at data atoms. With all coefficients free the likelihood is unbounded exactly when a nonconstant sample has an extreme atom with mass greater than one third or an interior atom with mass greater than one half. Every two-level sample is unbounded. So is $(0,0,1,2,3)$. At equality the concentrating likelihood envelope is finite and explicit. The argument includes joint location and scale escapes. [Escape proof](2026-11-30-nig-math-data/escape-proof.md)

**Proved.** Cauchy, skew-Cauchy and Lévy cannot win the NIG likelihood comparison. On distinct data of size at least four, the potential winning boundaries are the fitted normal and the two orientations of threshold IG. Nonzero sample skewness excludes normal exactly. The rational sample $(-4,-1,-1/2,-1/5,0,1/5,1/2,1,4)$ has a finite MLE by an interval comparison against both side orientations and the normal. [Interval replay](2026-11-30-nig-math-data/witness.py)

**Proved locally, numerical globally.** On normal data the local constrained optimum selects the shifted IG with asymptotic probability one half. In 160 multistart runs at each size the side selections fell from 142 at $n=12$ to 85 at $n=1000$. Global localization on growing normal samples is open.

## Shape limits and boundary rates

Put $\gamma=\sqrt{\alpha^2-\beta^2}$, $\rho=\beta/\alpha$, $\zeta=\delta\gamma$. The mixture is $X=\mu+\beta W+\sqrt W Z$, with independent standard normal $Z$ and $W$ having the density $g_{\delta^2,\gamma^2/2}$ in the [escape proof](2026-11-30-nig-math-data/escape-proof.md#nondegenerate-traces). Expansion of the log characteristic function gives the mean $c=\mu+\delta\beta/\gamma$, variance $\sigma^2=\delta\alpha^2/\gamma^3$, skewness $3\rho/\sqrt\zeta$ and excess $3/\zeta+12\rho^2/\zeta$. Set
$$
 A=\rho/\sqrt\zeta,\quad B=(1-\rho^2)/\zeta,\quad S=A^2+B.
$$
Skewness is $3A$, excess is $15A^2+3B$, and the interior has $B>0$. The inverse chart is
$$
 \alpha=\sqrt S/(\sigma B),\quad \beta=A/(\sigma B),\quad
 \delta=\sigma\sqrt B/S,\quad \mu=c-\sigma A/S.
$$
For $r=(x-c)/\sigma$, $p=1+Ar$, $D=\sqrt{p^2+Br^2}$ and $J(z)=e^zK_1(z)\sqrt{2z/\pi}$, direct substitution gives
$$
 \log f=-\log(\sigma\sqrt{2\pi})-\tfrac32\log D-\frac{r^2}{D+p}+\log J(D/B). \tag{1}
$$
For $p<0$, evaluate the penalty as $(D-p)/B$.

**Proved limits.** The triangle uses $\xi=(1+\zeta)^{-1/2}$ and $\chi=\xi\rho$. The normalization matters at its top and corners.

| Triangle approach | Limit |
|---|---|
| Apex $(0,0)$ | $A,B\to0$. At fixed $c,\sigma$, (1) gives the normal. |
| Side $\chi=\pm\xi,\ 0<\xi<1$ | $B\to0,\ A\to A_*\ne0$. At fixed $c,\sigma$ the limit is threshold IG with threshold $c-\sigma/A_*$, orientation $\operatorname{sign}A_*$, mean distance $\sigma/|A_*|$, and IG shape $h=\sigma/|A_*|^3$. The density vanishes at the threshold and on the excluded side. |
| Open top $\xi=1,\ |\chi|<1$ | In $\delta$ units centered at $\mu$, $a=\alpha\delta=\zeta/\sqrt{1-\rho^2}\to0$. The whole open edge gives the same Cauchy. Standardization by variance instead gives a degenerate limit. |
| Corners $\xi=1,\ \chi=\pm1$ | In the same units $a\to0$ gives Cauchy and $a\to a_*\in(0,\infty)$ gives skew-Cauchy with $\alpha=|\beta|=a_*$. If $a\to\infty$, $\delta$ units give a non-tight sequence. In units $\alpha\delta^2$ and centered at $\mu$, the limit is oriented Lévy. |

For the last rescaling the new $h$ is one, the new $\delta$ is $1/a$, and the new $t=\zeta^2/(1+|\rho|)$ tends to zero. For finite $a_*>0$, the skew-Cauchy density sets $\gamma=0$ and is normalized by the mixture with Lévy $W$. The density limits converge in $L^1$ and hence in Hellinger distance. The exhaustive class of weak limits also contains point masses, whose sample likelihood traces are separate. [Original NIG construction](https://doi.org/10.1111/1467-9469.00045) · [Escape proof](2026-11-30-nig-math-data/escape-proof.md)

**Proved Cauchy seam.** At fixed $\delta,\mu,|\rho|<1$, $\mathrm{KL}(C\Vert NIG)=\infty$ by the linear exponential penalty in the NIG tails. If $H^2=\int(\sqrt f-\sqrt g)^2$, $H^2/a$ tends to a positive finite constant depending on $\rho$. In $u=\alpha(x-\mu)$ units the Cauchy density is $a/[\pi(a^2+u^2)]$ and the density ratio is
$$
 \sqrt{a^2+u^2}K_1(\sqrt{a^2+u^2})e^{a\sqrt{1-\rho^2}+\rho u}.
$$
After dividing the Hellinger integral by $a$, dominated convergence applies since the square root of the ratio differs from one by $O(a+|u|)$ near zero, and its squared difference is bounded by a constant times $1+\sqrt{|u|}$ at infinity. The interior tilt score at $\beta=0$ is $x-\mu$, whose Cauchy variance is infinite. Thus $n^{-1}$ is the Hellinger scale on this path. The LR law with nuisance parameters remains open. The Cauchy approximation in [Kawai and Masuda](https://doi.org/10.1051/ps/2011101) is for high-frequency increments. The local Battey slides discuss why heavy-tailed scores can invalidate Gaussian LR calculations, without establishing this NIG seam's LR law.

**Proved interior regularity.** On compact interior neighborhoods the tails are exponentially bounded uniformly and the differentiated log density grows at most polynomially, giving DQM. A vanishing linear combination of parameter scores first forces the $\alpha,\beta$ components to vanish by the distinct left and right linear tail slopes. The remaining $\delta$ score tends to $1/\delta+\gamma$ on both tails and the $\mu$ score to $\pm\alpha-\beta$. Thus information is nonsingular. This gives the usual local likelihood theory at interior parameters.

## Attainment and exact mass checks

On a nonconstant sample with size $n$, count only atoms at $\mu$ when location is held. For each eligible atom let $m$ be its multiplicity.

| Free coefficients relevant to collapse | Strict excess giving unboundedness | Critical equality |
|---|---|---|
| $\delta,\alpha,\beta$ | Extreme atom $3m>n$, interior atom $2m>n$ | One-third envelope at extremes, one-half envelope in the interior |
| $\delta$ and at most one of $\alpha,\beta$ | $2m>n$ | One-half envelope |
| $\delta$ held | None on nonconstant data | No concentrating trace |

**Proved.** At the one-third contact, with free location, the full likelihood envelope is
$$
 \left(\frac{(3/e)^{3/2}}{\sqrt{2\pi}}\right)^m
 \prod_{x_i\ne z}\frac{1}{\sqrt{2\pi}|x_i-z|^{3/2}}.
$$
With location held at the atom, replace $(3/e)^{3/2}/\sqrt{2\pi}$ by $\max_{a>0}a^2K_1(a)/\pi$, uniquely optimized at $aK_0(a)/K_1(a)=1$. The one-half expression has tilted Bessel remote factors and a scalar monotone profile. The proof also gives an elementary necessary and sufficient path test for arbitrary supercritical rates. [Contact formulas and bounds](2026-11-30-nig-math-data/escape-proof.md#concentrating-traces)

**Proved exclusions.** When Cauchy is reachable, take $\beta=0$ and increase $\alpha$ from zero. At fixed $\delta,\mu$ the log likelihood gains $n\delta\alpha+o(\alpha)$. At skew-Cauchy retreat from $|\beta|=\alpha$, either decreasing $|\beta|$ or increasing $\alpha$ when $\beta$ is held. The square-root gain in $\delta\gamma$ dominates the linear changes. At a competitive Lévy face increase $t$ at fixed $h,\mu$. The log likelihood gains $n\sqrt{2ht}-t\sum_i|x_i-\mu|$. The improved IG value is approachable by finite NIG. These exclusions apply in every compatible hold mask.

**Proved comparison rule.** In a bounded case let $D_{\partial}$ be the supremum of reachable boundary likelihood values, zero for an empty boundary. A finite MLE exists exactly when some finite feasible point has likelihood at least $D_{\partial}$. If the global supremum exceeds that point, take a maximizing sequence above $D_{\partial}$. The escape theorem makes that superlevel compact. If equality already reaches the global supremum, the witness is an MLE. The converse is immediate by reachability. For a strict witness it suffices to compare against normal, IG and critical collapse. Otherwise a maximizing sequence would escape to an improving face, which is impossible by the strict exclusions. Likewise the escape theorem controls sequences *within* the side by diagonal approximation from the interior.

**Sample-checkable sufficient conditions.**

- **Finite attainment.** Use a finite likelihood witness above upper bounds for normal, both IG orientations and the contact values. The IG formula below gives one-dimensional upper boxes. For the nine-point rational sample above, each IG direction is bounded by the fitted normal mean log likelihood plus $0.03$. The Cauchy at $\mu=0,\delta=1/2$ exceeds the normal by $0.16807186$ per point. The finite NIG at $\alpha=1/100,\beta=0$ with that location and scale gains at least $0.158$ per point over normal. In fact $zK_1(z)=\int_0^\infty e^{-\sqrt{u^2+z^2}}\,du\ge e^{-z}$, by substituting $u=z\sinh v$ in the integral for $K_1$. The average log loss relative to Cauchy is at most $\alpha(\bar q-\delta)$. [Certified arithmetic](2026-11-30-nig-math-data/witness.json)
- **Normal escape.** For all-free zero-skew data with standardized fourth moment in $(3/2,3)$, the normal has a strictly losing inward collar. Certify strict separation of the remaining reachable faces and a finite upper cover below normal outside its collar. The expansions below give the requisite sign. The hold table gives an exact normal-escape class with held location. A global cover for an all-free normal-winning example remains open.
- **Shifted IG escape.** Enumerate maximizing threshold roots and endpoints. If a regular IG value strictly beats normal and collapse, and all maximizing regular roots have strictly negative inward noise derivative, they have losing inward collars. An upper cover strictly below that value outside the collars certifies escape. Other boundary points must either be below it or be ruled out by their strict improvements. The seven-point skew example in the replay passes the local sign check and numerical global comparison. The sample is $(-1,-0.9,-0.2,0.1,0.3,0.7,1.9)$, with normalized side gain $0.07281$ per point and moment-chart derivative $-0.36331$. Its global cover has not been certified. The separate symmetric sample $(-2,-1,-1/2,0,1/2,1,2)$ passes the signed normal collar condition and the search found no improvement. It likewise lacks a certified global cover.
- **Critical collapse.** The strict mass tests decide unboundedness. At equality a finite witness above the contact envelope rules out that escape. A signed collar for a critical contact that wins the extended comparison is open. Exact mass equality by itself does not certify nonattainment.
- **Cauchy, skew-Cauchy and Lévy.** The strict inward improvements exclude these as winning faces.

For three distinct points, set $u_i=x_i-\bar x$, $v=\overline{u_i^2}$, $e_3=\prod u_i$, and let $g=\bar x-\theta$ in the right orientation. Its IG mean log likelihood is $N-\tfrac12\log(1-e_3/(gv))$, where $N$ is the fitted normal value. This follows by using the elementary symmetric polynomials in $h=1/(\overline{1/(g+u_i)}-1/g)$ and the product of $g+u_i$. Orient so $e_3\ge0$. If it is positive, the best boundary value is the one-third contact in that orientation. If zero, all IG thresholds in both orientations tie with the normal. On the equally spaced sample, in units of the spacing, the total inward noise derivative along the IG is $-3(3g^2+5)/[16g(g^2-1)]$, $g>1$, by substitution in the formula below. The global comparison with finite NIG is open for this three-distinct-point class. Any repeated observation in a three-point sample gives unboundedness.

## Normal seam

**Proved.** At the apex, expanding (1) gives, for fixed residuals,
$$
 \log f-\log f_N=\tfrac12 A H_3(r)+\tfrac18 B H_4(r)+O((|A|+B)^2),
$$
where $H_j$ are probabilists' Hermite polynomials. At $B=0$ use $D=1+Ar$. At $A=0$ use $D=1+Br^2/2+O(B^2)$ and $\log J(D/B)=3B/8+O(B^2)$. At the fitted normal, the total scores are $n\overline{r^3}/2$ and $n(\overline{r^4}-3)/8$. If skewness is nonzero, take a small $A$ of its sign and $B=o(|A|)$ to improve normal at a finite point, even with negative excess. At zero skewness the $A^2$ coefficient at $B=0$ is $n(3/4-\overline{r^4}/2)$. The nuisance cross derivatives in $A$ vanish by $\sum(r^2-1)=\sum(r^3-r)=0$. The $A^2$ and $B$ coefficients then establish the losing normal collar if $3/2<\overline{r^4}<3$, using negative nuisance curvature. The Student-t seam has only the one-sided $H_4$ direction. [Student-t comparison](2026-11-27-checkable-math-report.md#shared-student-calculations)

**Proved local experiment.** At $c=0,\sigma=1$ the scores in $c,\log\sigma,A,B$ are $H_1,H_2,H_3/2,H_4/8$, giving diagonal information $(1,2,3/2,3/8)$. To justify DQM from $B\ge0$, cut the expansion at $R=C\sqrt{\log(1/\eta)}$ with $\eta=|A|+B$. On $|r|\le R$, denominators in (1) are bounded away from singularities and derivatives through second order are bounded by polynomials in $r$, using the differentiated expansion of $J$. The standardized log MGF is
$$
 -Au/S+(1-\sqrt{1-2Au-Bu^2})/S.
$$
It is $O(u^2)$ uniformly for $|u|=O(R)$, so both tail probabilities are $o(\eta^k)$ for any fixed $k$ by increasing $C$. Small nuisance changes obey the same bound. The likelihood and gradient expansions on bounded $n^{-1/2}$ neighborhoods follow by Taylor expansion there, the normal maximum residual bound $O_p(\sqrt{\log n})$, and the LLN for the score derivatives. Differentiating normalization twice at the apex is justified by the same core and tail split, giving negative information for the mean Hessian. The weighted projection sets $B=0$ for negative standardized $H_4$ score and gives $B>0$ for positive score with probability tending to one in the local experiment. The projected side has $A\ne0$ asymptotically almost surely. The local LR is $\tfrac12\chi^2_1+\tfrac12\chi^2_2$. Since $A=\chi/\sqrt{1-\xi^2}$ and $B=(\xi^2-\chi^2)/(1-\xi^2)$, $\chi=O_p(n^{-1/2})$ and $\xi=O_p(n^{-1/4})$, with faster $\xi$ on the projected side. At fixed $\chi$, information for $\xi$ vanishes like $\xi^2$ from the interior near the apex. This derives the univariate NIG instance of the skewness/kurtosis split and one-sided Kuhn–Tucker test. [Mencía and Sentana, 2004](https://www.cemfi.es/ftp/wp/0411.pdf) · [2005 revision, §§3.1.2–3.1.3](https://www.cemfi.es/~sentana/es/ghinference3.pdf)

**Numerical.** Seed 6012, 160 samples per size. The side search profiles both threshold orientations and seeds the constrained fit alongside six other starts. Side labels require a negative inward derivative and a compatible converged fit. Interior labels require a checked gradient and a likelihood above the searched face. These labels are numerical selections. Continuous normal data at these sizes exclude mass collapse and almost surely have nonzero skewness, which excludes the normal itself.

| $n$ | Interior | Shifted IG | Fraction shifted IG | Unresolved |
|---:|---:|---:|---:|---:|
| 12 | 18 | 142 | 88.75% | 0 |
| 30 | 32 | 128 | 80.00% | 0 |
| 100 | 62 | 98 | 61.25% | 0 |
| 300 | 62 | 98 | 61.25% | 0 |
| 1000 | 75 | 85 | 53.13% | 0 |

At $n=1000$, 77 of the 85 side selections have negative empirical excess. The finite-sample noise derivative is a sharper test than sample excess because fitting skewness also incurs kurtosis. The step missing from the global half-frequency theorem is uniform localization on normal samples as $n$ grows, including quantitative control of moving concentration peaks and far-off thresholds. [Replay](2026-11-30-nig-math-data/check.py) · [Per-replicate evidence](2026-11-30-nig-math-data/results.json)

## Threshold IG and skew-Cauchy as models

**Proved threshold profile.** In one orientation let $d_i=x_i-x_{\min}$, $\theta=x_{\min}-g$, $g>0$, $y_i=d_i+g$. Reflect for the other orientation. In the density $g_{h,t}$ the shape $h$ corresponds to the usual IG shape, with mean distance $\sqrt{h/(2t)}$. At fixed threshold and on nonconstant data the unique shape and mean estimates are
$$
 h(g)=\frac1{\overline{1/y}-1/\bar y}
      =\frac{(\bar d+g)^2}{\overline{(d-\bar d)^2/(d+g)}},\qquad
 t(g)=\frac{h(g)}{2\bar y^2}.
$$
This follows by optimizing first in $\sqrt{2t}$ at fixed $h$, then solving the strictly concave log likelihood in $h$. The mean profile is
$$
 F(g)=\tfrac12[\log(h(g)/(2\pi))-1]-\tfrac32\overline{\log(d+g)}. \tag{2}
$$
Its derivative is rational. Clear the strictly positive denominators and isolate the positive real roots, except when the resulting polynomial vanishes identically, in which case the profile is constant. For an upper cell bound use $h(g_{\rm high})$ and $\log(d_i+g_{\rm low})$ in (2), since $h$ is increasing. For the large-gap tail a relative upper bound over normal is
$$
 \tfrac12\log[(1+\bar d/g)^2(1+d_{\max}/g)],
$$
from $\overline{(d-\bar d)^2/(d+g)}\ge v/(d_{\max}+g)$ with $v=\operatorname{Var}_{n}(d)$. For small $g$ use $h(g)\le n g(\bar d+g)^2/(m\bar d^2)$, where $m$ is the number of minima. In (2) bound the non-minimal logs by $\log d_i$. These bounds give a finite enclosure when the endpoint limits are strictly below the benchmark.

As $g\downarrow0$, $h(g)\sim ng/m$. The product is a positive constant times $g^{(n-3m)/2}$. Thus at a single minimum it tends to zero for $n>3$, is finite positive for $n=3$, and diverges for $n=2$. Ties change this threshold exactly as the exponent says. In contrast, fixed shape below one already makes the three-parameter Weibull threshold likelihood unbounded. For the shifted lognormal one may profile mean and variance of $\log y_i$. The inverse-Jacobian power $g^{-m}$ then beats any power of $|\log g|$ in the normal profile. At $g\to\infty$ the IG converges to the normal at $\bar x$ with variance $v$ and $F(g)\to N$. This follows from $h(g)\sim g^3/v$ and expanding the density, or from the moment chart. On constant data the IG shape goes to infinity at the matched mean and the likelihood is unbounded.

**Proved regularity.** At $h,t>0$ the threshold IG is DQM jointly in threshold, $h,t$. Extending by zero across the threshold, its square root and all of its derivatives vanish there, by $e^{-h/(4y)}$. The derivatives are square integrable using the exponential bound at infinity and the same factor near zero, uniformly in compact shape neighborhoods. Translation is then differentiable in $L^2$, including across the support change. The three scores are linearly independent by the terms $y^{-2}$ for threshold, $y^{-1}$ for $h$, and $y$ for $t$. This is local regularity with a nonsingular information matrix, including the threshold at its interior true value. It does not imply global attainment.

**Proved side collar.** In a right orientation set $\varepsilon=1/\beta$, $h=\beta\delta^2$ and $t=\gamma^2/(2\beta)$. Holding $h,t,\mu$ fixed, $X=\mu+V+\sqrt{\varepsilon V}Z$ with $V$ having density $g=g_{h,t}$. For $y=x-\mu>0$,
$$
 \left.\partial_\varepsilon f_\varepsilon(\mu+y)\right|_{0+}
            =\tfrac12(yg(y))'',\qquad
 \frac{(yg)''}{2g}=\ell'+\tfrac y2(\ell''+(\ell')^2),\qquad
 \ell'=-\tfrac{3}{2y}+\tfrac{h}{2y^2}-t.
$$
Expanding the log density with $\alpha=\sqrt{1+2t\varepsilon}/\varepsilon$, $\beta=1/\varepsilon$ and $\delta=\sqrt{h\varepsilon}$ gives the same expression, including the $3/(8\alpha q)$ correction. Equivalently the conditional Gaussian evolves a smooth test function by $\varepsilon V$ times half the second derivative, which transfers two derivatives to $yg$. At a regular IG optimum the sign of the sum of these scores is independent of chart changes in nuisance. Reflection gives the other orientation. DQM in $\varepsilon$ follows by a core and tail split. For $0<y\le\varepsilon^b$, $b>0$ small, the bound $E\ge C/(y+\sqrt{\varepsilon})-C'$ makes both densities negligible to all orders. On the wrong side beyond that tube $E\ge C|y|/\varepsilon-C'$. The right tail is uniformly exponentially bounded because $t>0$. Between these regions the Bessel expansion and its derivatives have remainders bounded by powers of $1/y$ times the exponential density, giving the square-root derivative in $L^2$. The noise score has a nonzero $y^{-3}$ term absent in the nuisance scores. The regular one-sided local LR for the side therefore has law $\tfrac12\chi^2_0+\tfrac12\chi^2_1$ when the optimum localizes there. Numerical finite differences at two points agree with this score. [High-precision checks](2026-11-30-nig-math-data/results.json)

**Routing.** Use “use mlnorm” for an established all-free normal winner. For constrained normal winners describe the required constraint if the ordinary normal fitter cannot enforce it. For shifted IG report “likelihood supremum at a translated inverse Gaussian” or its reflected counterpart, with threshold, mean distance and shape when checked. The existing mlinvgauss is a correct delegate only for zero threshold in the right orientation. A standalone threshold IG would be useful, but the one-dimensional face fit is small enough to implement inside the NIG fitter first. A free-threshold public fitter would need the contact, normal and equality cases in (2). It should not inherit a rule that requires fixing the threshold merely from analogy with three-parameter lognormal.

**Skew-Cauchy.** With $\beta=s\alpha$ its positive-density model is three-parameter for either orientation and has a Lévy mixing variable. The competitive escapes within it follow from the same density bounds with $t=0$, or by diagonal approximation with interior NIG. Its regular competing boundaries are Cauchy and Lévy. A normal trace in the $Q\to\infty,\ \kappa\to\kappa_*>0$ chart is impossible with $\gamma=0$, since $E=\alpha(q-sy)$ has no finite minimizing center and bounded $E$ at the data with positive limiting curvature would force such a center by the midpoint argument. The collapse rules and critical constants are unchanged with free $\mu,\delta,\alpha$, since the same paths can use $t=0$. Thus strict mass excess gives unboundedness, and a finite witness above both boundaries and eligible critical values proves attainment otherwise. The Cauchy-to-skew-Cauchy inward derivative at fixed $\delta,\mu$ is $s\sum_i(x_i-\mu)$ in $\alpha$. If nonzero, one orientation improves it. A general decision between its remaining faces and uniqueness is open. Adding skew-Cauchy before NIG would not improve NIG outcome routing, since it cannot win there. The Cauchy closure itself corresponds to mlcauchy, and Lévy has no package delegate on this chart. Neither needs a winning-boundary status in NIG.

## Holds and uniqueness

*Uniqueness settled 2026-11-30 (TASK-601.7): every mask whose last column below is a dash or "can be nonunique", all free included, admits nonuniqueness on some nonconstant sample, and an attained fit is unique almost surely when the sample has more than twice as many distinct levels as free coefficients. See the [NIG uniqueness report](2026-11-30-nig-uniq-report.md).*

The following table covers all hold masks on nonconstant samples. In the table $N$ means the reachable normal family, $I$ the two oriented IG families, and $C$ the eligible critical collapse values from the mass table. Test strict mass excess before comparing. Excluded improving faces cannot cause nonattainment. In a row with listed competitors, the exact comparison rule applies and strict improvement over their best value suffices. If the list is empty, attainment is automatic. An empty $C$ contributes nothing. Existence is proved by the escape theorem and the hold reachability construction. A dash in the last column means general uniqueness is open for that mask.

| Held coefficients | Possible winning traces | Uniqueness of a finite MLE |
|---|---|---|
| None | $N,I,C$ | — |
| $\mu$ | $N,I$ with threshold $\mu$ for $I$, and $C$ only at $\mu$ | — |
| $\delta$ | $N$ | Can be nonunique |
| $\alpha$ | $C$ | — |
| $\beta$ (including zero) | $N,C$ | — |
| $\alpha,\beta$ | $C$ | — |
| $\alpha,\delta$ | None | Can be nonunique |
| $\alpha,\mu$ | $C$ only at $\mu$ | — |
| $\beta,\delta$ | None | — |
| $\beta,\mu$ | $N$ with mean $\mu+\beta v$ at variance $v$, and $C$ only at $\mu$ | — |
| $\delta,\mu$ | None | Unique |
| $\alpha,\beta,\delta$ | None | Can be nonunique |
| $\alpha,\beta,\mu$ | $C$ only at $\mu$ | — |
| $\alpha,\delta,\mu$ | None | Unique |
| $\beta,\delta,\mu$ | None | Unique |
| All four | Evaluate | Specified model |

**Proved exact normal escape with held location.** If $\mu$ is held and all $|x_i-\mu|=d>0$, with $\alpha,\delta$ free and either held or free $\beta$, write the likelihood using the mixture as
$$
 P=e^{\beta\sum_i(x_i-\mu)}
 \left\{\mathbb E[(2\pi W)^{-1/2}\exp(-d^2/(2W)-\beta^2W/2)]\right\}^n.
$$
For any fixed $\beta$ this expectation is strictly less than the supremum over deterministic $W=v$. The maximizing $v$ is the unique positive solution of $d^2-v-\beta^2v^2=0$. It is reachable in the normal chart. With $\beta$ free and data nonconstant, the normal optimum has $v=d^2-(\bar x-\mu)^2>0$ and $\beta=(\bar x-\mu)/v$. Thus this is a closed escape class including balanced two-level data on the symmetric slice with held location. With only $\beta=0$ held, the general remaining competition is normal or critical collapse in the table. Positive kurtosis excess strictly improves the free normal along $A=0$, so with strict half-mass it proves symmetric finite attainment.

**Proved constant-data cases.** If $\delta$ is free and $\mu$ can equal the common observation, the likelihood diverges by shrinking $\delta$. If $\alpha,\beta$ are both free, it also diverges with fixed $\delta$ and any held $\mu$, by setting the exponent center to the common observation and taking $\alpha\to\infty$. If $\delta$ is held, $\alpha$ is free and $\beta$ is held, it diverges exactly when $\mu$ can equal the observation. For $\delta$ held and $\alpha$ free with $\beta,\mu$ both held and mismatched location, the decreasing scalar score below gives a unique finite optimum. For $\delta$ free, $\mu$ held and mismatched, $\alpha$ free and $\beta$ held, the mixture calculation above gives a strictly winning constrained normal. If $\alpha$ is held, $\delta$ free, and $\mu$ held and mismatched, a finite maximum exists by vanishing at both scale ends and strict improvement off the skew-Cauchy face. Uniqueness for this last case with free scale remains open. If $\alpha,\delta$ are both held, $\beta$ free, and $\mu$ free, optimize $\beta$ as below. The profiled density is proportional to $K_1^e(\alpha q)/q$, strictly decreasing in $q$, and the unique fit has $q=\delta,\beta=0$. If instead $\mu$ is held and $\beta$ free, the explicit tilt is unique. If only $\mu$ is free, the fit centers the unique mode at the observation. Indeed the NIG is self-decomposable, with radial Lévy factor proportional to $e^{s\beta r}K_1(\alpha r)$ on sign $s$ and $r>0$, decreasing by the integral for $K_1$, and is unimodal by Yamazato's theorem. Its real-analytic density excludes a plateau, giving a unique mode. [NIG Lévy process](https://doi.org/10.1007/s007800050032) · [Yamazato's unimodality theorem](https://doi.org/10.1214/aop/1176995474)

## Fitter structure and certification

**Proved conditional profiles.** For fixed $\alpha,\delta,\mu$, the tilt-dependent log likelihood is $n\delta\gamma+\beta\sum_i(x_i-\mu)$, strictly concave in $\beta$ with second derivative $-n\delta\alpha^2/\gamma^3$. Set $\bar y=\bar x-\mu$ and $q_0=\sqrt{\delta^2+\bar y^2}$. Its unique optimum is $\beta=\alpha\bar y/q_0$. The profiled exponent contribution is $n\alpha q_0$. Differentiating the remaining log likelihood in $\alpha$ gives the strictly decreasing score
$$
 n q_0-\sum_i q_i R(\alpha q_i),\qquad R=K_0/K_1,
$$
positive as $\alpha\downarrow0$ and with negative limit by strict convexity of $q(y)$ on nonconstant data. With held $\beta$, the score is $n\delta\alpha/\gamma-\sum_i q_i R(\alpha q_i)$, also strictly decreasing. Its left limit is positive and its right limit is negative unless all residuals vanish. For constant data the right limit of the profiled score is zero and the score remains strictly positive. This proves the scalar and two-coefficient uniqueness rows. The all-free search can profile both $\alpha,\beta$ and search only $\mu,\log\delta$. Use (1) near the apex and the IG noise chart near the side. Near Cauchy, $\mu,\delta,\alpha\delta,\beta/\alpha$ resolve the ridge. Public coordinates and held values must be restored before applying the accuracy contract.

**Proved multimodality.** Fix $\alpha,\delta$ and $\beta=0$, and take $x=\{-d,d\}$. At $\mu=0$, the product is $O(\delta^2)$ as $\delta\downarrow0$ at any fixed $\alpha>0$. At $\mu=d$, the contact factor is of order $\delta^{-1}$ and the remote factor is of order $\delta$, giving a positive limit. With sufficiently small *held* $\delta$, continuity, vanishing at infinite location and reflection imply distinct global location maxima. This persists if $\beta$ may vary at fixed $\alpha,\delta$, because its profile at $\mu=0$ still has $\beta=0$. It also gives examples when only $\delta$ is held. At the reflection-invariant point $\mu=\beta=0$ both densities are bounded by the largest centered normal density evaluated at distance $d$, by the mixture. At $\mu=d$, with fixed $a>0$, taking $\alpha=a/\delta$ and $\beta=-\alpha+h$ as $\delta\downarrow0$ produces a product of order $\delta^{-1/2}$. For any sufficiently small fixed $\delta$ this beats the normal face too, whose fitted product is the square of that same envelope. Finite global maximizers therefore occur in at least a reflection pair. In the Cauchy limit the mechanism is already visible directly: at fixed $\delta<d$, the location score roots are $0,\pm\sqrt{d^2-\delta^2}$. None of these examples claims all-free nonuniqueness, which is open.

**Proved EM updates.** The posterior for $W_i$ is GIG with index $\lambda=-1$ in the convention $w^{\lambda-1}$, and arguments $(q_i^2,\alpha^2)$. Put
$$
 U_i=\mathbb E[W_i\mid x_i]=\frac{q_i}{\alpha}\frac{K_0(\alpha q_i)}{K_1(\alpha q_i)},\qquad
 V_i=\mathbb E[1/W_i\mid x_i]=\frac{\alpha}{q_i}\frac{K_2(\alpha q_i)}{K_1(\alpha q_i)}.
$$
The M-step in $\mu,\beta$ solves
$$
 \mu\sum_i V_i+n\beta=\sum_i V_i x_i,\qquad
 n\mu+\beta\sum_i U_i=\sum_i x_i .
$$
The coefficient matrix is positive definite by strict Cauchy–Schwarz for the posterior mixture of $W_i$. The independent IG update is $\delta=(\bar V-1/\bar U)^{-1/2}$, $\gamma=\delta/\bar U$, followed by $\alpha=\sqrt{\gamma^2+\beta^2}$. These equations follow by expanding the Gaussian conditional quadratic and then maximizing $n\log\delta+n\delta\gamma-\tfrac12\delta^2\sum V_i-\tfrac12\gamma^2\sum U_i$. Each exact EM step increases or preserves the observed likelihood by Jensen, and a finite interior fixed point is stationary. Compact interior accumulation points of the all-free iteration are fixed points, by continuity and strict improvement away from fixed points. On a regular side sequence $W$ shrinks in original units while $\beta W$ stays on the data scale. Near a normal boundary the curvature in public coordinates can vanish. Monotonicity guarantees neither a finite parameter limit nor a global fit. For a competing diverging iterate sequence, the escape theorem identifies its possible subsequential likelihood traces. A proof that EM selects the globally best face, or a uniform speed bound in the face charts, remains open. [Karlis's EM paper](https://doi.org/10.1016/S0167-7152(02)00040-8)

**Certificate route.** Run the exact mass checks, bound side candidates with (2), and retain a legitimate finite witness with a checked score. For a finite certificate, separate the candidate likelihood from all boundary upper values by a positive margin. Convert the escape proof to cutoffs on $Q,\kappa,\delta,h,t$ and on scaled atom offsets, using the prefactor and midpoint bounds. Then cover the compact complement in profiled location and scale with likelihood or score bounds; monotone root brackets in $\alpha$ and the explicit $\beta$ profile supply bounds within each cell. For candidate boxes use an interval Newton or negative-Hessian inclusion with coefficient brackets meeting the requested tolerance. To certify a boundary winner, the same cover must be below the face value outside signed collars. Normal and regular IG have usable signs under the preceding hypotheses; critical-contact equality and zero inward signs require further bounds. For conditional floating-point comparisons one may start with a margin of $128\,\epsilon_{\rm mach}$ times the sum of magnitudes of the terms forming the log comparison plus the propagated Bessel and root-bracketing error bounds. Treat a result within that margin as unresolved and test large-argument cancellation with (1). This margin is a proposed engineering choice; it does not supply missing truncation or derivative bounds.

A general-purpose certificate is currently open because effective, uniform cutoffs and derivative enclosures at overlapping seams, especially the critical contact and zero-score collars, have not been implemented or validated. Use the checked profile search as an uncertified fallback if a global certificate cannot close. Return no capped or unchecked iterate. A proved better feasible point or reachable face refutes the proposed estimate, while a failed search follows the repository score gate and failure rules. A certified likelihood value alone does not prove uniqueness. [Accuracy contract](../../design/accuracy-contract.md) · [Failure handling](../../validation/diagnostics.md#wrapper-failure-handling-rule-r6) · [Work budgets](../../design/work-budgets.md)

## Dossier entries and Lean order

Proposed metadata. Status names are planned names for TASK-601.3. Only the constant-data and strict mass checks are unconditional detectors in this list. A structural hold exception has not been proved, so use an empty holds list.

~~~yaml
limits:
  - kind: nonexistence
    name: unbounded likelihood
    firmness: proved
    when: Free scale collapses at a data atom, or a normal peak concentrates on a constant sample.
    detect: 'In the all-free fit the data are constant, or an extreme atom has multiplicity $3m>n$, or an interior atom has multiplicity $2m>n$. Apply the eligible-atom rule for held fits.'
    status: Unbounded
    message: unbounded likelihood
    detect_firmness: proved
    proof: ["dev/research/evaluations/2026-11-30-nig-math-data/escape-proof.md"]
    detect_proof: ["dev/research/evaluations/2026-11-30-nig-math-data/escape-proof.md#concentrating-traces"]
  - name: critical point-mass collapse
    firmness: proved
    when: 'The respective one-third or one-half contact mass is exactly critical and the scale tends to zero at that atom.'
    proof: ["dev/research/evaluations/2026-11-30-nig-math-data/escape-proof.md#concentrating-traces"]
  - name: normal
    model: norm
    firmness: proved
    when: 'The mean and variance stay finite with positive limiting variance as $\delta\gamma\to\infty$.'
    proof: ["dev/research/evaluations/2026-11-30-nig-math-report.md#shape-limits-and-boundary-rates"]
  - name: translated or reflected inverse Gaussian
    firmness: proved
    when: '$\delta\to0$, $\alpha\to\infty$, $\alpha\delta^2\to h>0$ and $\alpha-|\beta|\to t>0$ at finite location.'
    proof: ["dev/research/evaluations/2026-11-30-nig-math-data/escape-proof.md#nondegenerate-traces"]
  - name: Cauchy
    model: cauchy
    firmness: proved
    when: '$\alpha\to0$ with location and scale tending to finite values and positive limiting scale.'
    proof: ["dev/research/evaluations/2026-11-30-nig-math-data/escape-proof.md#nondegenerate-traces"]
  - name: skew-Cauchy
    firmness: proved
    when: '$|\beta|\to\alpha_*>0$ and $\alpha\to\alpha_*$ at finite location and positive finite scale.'
    proof: ["dev/research/evaluations/2026-11-30-nig-math-data/escape-proof.md#nondegenerate-traces"]
  - name: translated or reflected Lévy
    firmness: proved
    when: '$\delta\to0$, $\alpha\to\infty$, $\alpha\delta^2\to h>0$ and $\alpha-|\beta|\to0$ at finite location.'
    proof: ["dev/research/evaluations/2026-11-30-nig-math-data/escape-proof.md#nondegenerate-traces"]
holds: []
~~~

Use shape-limit entries for the schema's distribution-only mode while the fitter is absent. Add an outcome status and diagnostic only when its detector is implemented. For the normal path the fitter may also use the equivalent finite-curvature escape coordinates in the proof. At equality of an attainable fit and an excluded limit, preserve the attainable fit.

Lean priorities, in increasing dependency order:

1. Tilt profile and strict concavity, and threshold IG fixed-threshold shape and mean optimization.
2. Tilted Gaussian mixture upper bound for equal absolute residuals and the held-location normal escape by an explicit approximating sequence.
3. Deterministic exponent identity, midpoint strong-convexity bound and two-sided Bessel prefactor estimates. Start with the prefactor estimates as hypotheses if the Bessel integral is absent from the formal library.
4. Unboundedness witnesses for constants, one-half collapse and one-third extreme collapse, including the two-level corollary.
5. Contact asymptotes at equality, Jensen upper bound for the one-third peak and the unique held-contact root.
6. Nondegenerate face limits and their strict inward improvements, followed by the exhaustive subsequence theorem and the compact-superlevel attainment criterion.
7. Normal Hermite expansion and the conditional-profile uniqueness claims via monotonicity of $R$. DQM and growing-sample localization are separate projects.

**Verification.** Workstation, one CPU slot per run. The seeded SciPy experiment and 65-digit mpmath checks completed successfully. The independent 50-digit interval replay visited 631 boxes per side orientation. The report and proof links pass a targeted check. The repository-wide link check reported 19 pre-existing failures outside these deliverables. Only the report and evaluation data were changed, so no library or binding suite applies. The open entries are the all-free normal and shifted IG global cover examples, global normal-sample localization, the critical and zero-derivative signed collars, the three-distinct-point global decision, and uniqueness where the hold table gives no result.
