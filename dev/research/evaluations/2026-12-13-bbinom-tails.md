# Beta-binomial fits with unbounded trial count

**Written results.** Let $N$ be the unknown integer size, $a=\alpha>0$, $b=\beta>0$, and $X$ the empirical distribution of a nonempty sample of nonnegative integers. Write $M=\max X$, $\mu=EX$, $V=\operatorname{Var}X$ with the sample-size divisor, and $F_j=E(X)_{\underline j}$ for falling factorial moments.

* **Held $a$.** For every positive algebraic hold one can decide the entire maximizing set unconditionally. For any real hold there is an exact comparison rule. On $(7,8,13)$ some positive algebraic hold gives at least two different maximizing sizes. On $(0,0,0,2)$ infinitely many algebraic holds give exactly two winners each.
* **Both shapes free.** Every sample reduces to finitely many comparisons, even when the first four corrections at the Poisson limit vanish. Each remaining equality question between a finite height and a fitted negative binomial (NB) is an exact real comparison. Real Schanuel suffices to decide it by strict separation. All other comparisons in this reduction are effective unconditionally.

These are mathematical enumeration results for the unbounded domain. No complexity guarantee or change to the fitter is intended. The [exact coefficient checks](2026-12-13-bbinom-tails/coefficients.py) use Python 3 and SymPy. The comparison rules address [#80](https://github.com/JonasMoss/univariateML/issues/80) without classifying every possible pattern of ties.

## Finite sizes and limits

Use mean log likelihood $\ell$, dropping $-E\log X!$ consistently. Comparisons of **likelihoods** below use the full sample product. With $k=1/N$ and $c=b/N$, write
$$
 \ell=\log p_0+E\sum_{j<X}\log\frac{(1-jk)(a+j)}{1+c-(j+1)k},\qquad
 \log p_0=-Na\int_0^1\!\int_0^1\psi'(b+Ns+at)\,ds\,dt. \tag{1}
$$
Here $j$ starts at zero. The integral is the mixed difference of log Gamma, giving $p_0=(b)_N/(b+a)_N$ with rising factorials. Formula (1) also defines a smooth extension for large real $N$. Use it for asymptotics only.

At a fixed integer size, positive shape optima can be isolated over the reals since scores and likelihoods are rational functions. With $a$ held and nonconstant data, every $N\ge M$ has one interior optimum by the [conditional score proof](2026-11-27-uniq-atlas-math-report.md#bbinom-held-alphasize). With both shapes free and $N\ge2$ an interior count and $V>\mu-\mu^2/N$ are necessary and sufficient for attainment, and then the stationary pair is unique by the [fixed-size theorem](2026-12-13-bbinom-uniqueness.md). In particular, finding an interior stationary pair in a small neighborhood certifies the **global** slice optimum. For integer data with both shapes free the optimized finite-size height is [algebraic](2026-12-13-bbinom-heights.md), even on excluded finite-size faces.

## Held alpha

All zeros give $N=0$ and arbitrary $b$. A positive constant has only an excluded point-mass supremum. Mixed binary data have the sole fit $N=1$, $b=a(1-\mu)/\mu$. For positive integer $a$ one can use the [semialgebraic profile procedure](2026-11-27-uniq-discrete-math-report.md#bbinom-held-alpha), including constant intervals and rays. For other holds and nonconstant data, the only competitive growing-size limit is the [fitted NB](2026-11-27-uniq-atlas-math-report.md#bbinom-held-alpha) with shape $a$ and mean $\mu$.

At $k=0$ the limiting objective in $c$ is
$$
 a\log c-(a+\mu)\log(1+c)+E\sum_{j<X}\log(a+j).
$$
Its strict optimum $c_0=a/\mu$ has negative second derivative. In (1) the trigamma expansion below gives a power expansion uniform near $c_0$ with any fixed number of $c$ derivatives. The conditional optimum is therefore represented to every order by the unique formal critical branch $c(k)=c_0+O(k)$. Indeed opposite score signs on either side and a negative second derivative give a nearby root for small $k>0$, which at integer sizes is the unique optimum. Truncating the formal branch to any degree leaves a score error of the next order, hence a displacement of that order. The first coefficient of the optimized gain over NB is
$$
 \frac{c_0}{2(1+c_0)}(\mu+\mu^2/a-V).
$$

### No flat noninteger tail

Suppose every coefficient of the optimized gain vanishes. Formal differentiation in $k$ then makes both partial scores zero as series. The change of variables to $(N,b)$ is invertible over Laurent series. Set
$$
 D(s)=\psi(s+a)-\psi(s),\quad
 R(s)=E\sum_{j<X}\frac1{s-j},\quad P(s)=R(s-1),\quad T=b+N .
$$
The $b$ and $N$ scores are respectively $D(b)-D(T)-P(T)$ and $R(N)-D(T)-P(T)$. Thus formally
$$
 D(b)=R(N)=D(b+N)+P(b+N). \tag{2}
$$
Differentiation here is also justified directly by expanding the Gamma difference and its derivatives in (1) by Euler–Maclaurin. The shift in $P$ is essential because the count denominator is falling.

We give the reduction to the [analytic iteration for the beta negative binomial](2026-12-13-bnbinom-uniqueness.md#why-the-stationary-equation-cannot-be-flat). Use $x=1/b=k/c(k)$ as the new series variable. Its nonzero linear coefficient makes this change invertible. Write $D(1/x)\sim xf(x)$ with $f(0)=a$. Let $z g(z)$ be the analytic local inverse of $u\mapsto R(1/u)=\mu u+O(u^2)$, and $p(z)=P(1/z)/z$. Thus $1/g(0)=p(0)=\mu$. From (2), $1/N=xf(x)g(xf(x))$ and $1/T=xH$ with $H=f(x)g(xf(x))/(1+f(x)g(xf(x)))$. The second equality gives
$$
 f(x)=f(xH)+p(xH)-1/g(xf(x)).
$$
The iteration proof applies verbatim. In brief $H(0)=a/(a+\mu)<1$, so iteration from $a$ preserves $|f-a|\le C|x|$ on a small complex disk for large fixed $C$. Indeed choose $|H|\le\rho<1$ there. The change is bounded by $C\rho|x|+O(|x|)$ with the last constant independent of $C$ once $|f|\le a+1$. At degree $j\ge1$ the old coefficient has multiplier $H(0)^j$, with the rest depending only on lower degrees. Coefficients converge inductively and inherit uniform Cauchy bounds. Thus $f$ converges.

But $[x^j]f=j![t^j]\frac{1-e^{-at}}{1-e^{-t}}$ by integrating the Taylor expansion in the Laplace formula for $D$. For noninteger $a$ the quotient has a pole at $2\pi i$, whereas convergence of $f$ would make that Taylor series entire. This contradiction proves a strict first nonzero correction at some finite order.

### Held-alpha enumeration

Follow the sign of that correction. If negative, the [effective bounds below](#effective-bounds) exclude all sufficiently large sizes against NB. If positive, choose a finite witness above NB and bound the remaining tail strictly below that witness by convergence with remainder. Compare the resulting finite list to NB and retain every size at the top height, restoring its unique $b$. An NB tie retains the finite fits. If NB alone wins, the set is empty.

For algebraic $a$, coefficient signs are algebraic. When the linear term vanishes, $a=\mu^2/(V-\mu)$ is rational. The fitted NB likelihood is algebraic at rational holds. At irrational algebraic holds it is transcendental by Gelfond–Schneider applied to $(a/(a+\mu))^{na}$ for sample size $n$, since the other factors are nonzero algebraic. Finite heights are algebraic. Interval refinement therefore terminates on these strict comparisons. For arbitrary real holds this prescription uses exact comparisons over the reals.

### A cross-size tie with alpha held

Consider $(7,8,13)$, with $\mu=28/3$ and $V=62/9<\mu$. For every $a>0$ the first correction is positive, so a finite witness beats NB. On each compact positive interval of holds, a common finite cutoff exists. In fact the expansion at $c_0=a/\mu$ and its local score and curvature bounds are uniform there. The unique slice optima converge uniformly in height to NB. A single sufficiently large integer size gives a uniformly positive gain by the linear term, and all sufficiently larger sizes lose to it.

For any $0<x<N$, uniformly in $b>0$,
$$
 p_x\le a\binom Nx B(x,N-x)=a\,\frac N{x(N-x)}\le2a.
$$
Indeed $t^a(1-t)^b\le aB(a,b)$ by integrating the beta kernel from zero to $t$. Insert this inequality in the binomial mixture. For $N>13$ the sample likelihood is at most $8a^3$. At $N=13,b=a$, $p_{13}\to1/2$ and $p_x/a\to13/[2x(13-x)]$ at $x=7,8$ by the products. Thus 13 strictly wins for all sufficiently small $a$.

As $a\to\infty$ each fixed-size optimum tends to its binomial optimum. The mixing variance is at most $1/[4(a+1)]$, giving uniform convergence of every fixed binomial kernel average to the kernel at the mixing mean. The binomial likelihood at size 38 strictly exceeds that at 13 by [rational comparison](2026-12-13-bbinom-tails/coefficients.py). Choose rational endpoint holds with opposite rankings of 13 versus the best other size. On this interval the common finite list has continuous semialgebraic heights by the unique conditional root and rational products. At the first equality, size 13 and at least one larger size both win globally. The first equality is algebraic by real closed field elimination. This does not specify the other winning sizes or assert that 38 itself ties.

### Exceptional holds

For every fixed nonconstant sample, any tie between two different optimized finite sizes occurs at an **algebraic** $a$. Each pair of sizes can tie at just finitely many holds. Consequently the exceptional set is at most countable and the finite fit, whenever attained, is unique at every transcendental hold.

Indeed each fixed-size height is semialgebraic over the rationals and real analytic on $a>0$. The conditional score root is simple by differentiating the [one-crossing integral](2026-11-27-uniq-atlas-math-report.md#bbinom-held-alphasize) at its zero, subtracting the sign-change point from the integration variable. To see that two such functions cannot agree identically, fix a size $N$ and parametrize by mixing mean $p=a/(a+b)$. At $a\to\infty$ the limiting binomial optimum is $p_N=\mu/N\in(0,1)$. The optimized mean log likelihood has expansion
$$
 \ell_N^*(a)=\ell_N^{\rm bin}+
 \frac1{2a}\left(\frac{V}{1-p_N}-\mu\right)+O(a^{-2}).
$$
In fact expanding the rising products at fixed $p$ gives correction numerator
$E[X(X-1)]+p E[(N-X)(N-X-1)]/(1-p)-pN(N-1)$ over $2a$. This expansion is analytic in $1/a,p$ locally at the binomial optimum. Its negative limiting curvature gives a critical branch displaced by $O(1/a)$, so substitution of $p_N$ gives the stated first coefficient. Since $V>0$, it is strictly decreasing with size. Thus the equality set is semialgebraic with no interval, hence finite with algebraic elements.

On compact positive intervals avoiding a zero of the first large-$N$ coefficient, only finitely many different sizes can win. The uniform tail argument above applies on the positive-sign side. On the negative-sign side all sufficiently large sizes lie strictly below NB uniformly. For $V>\mu$ this leaves just one possible positive accumulation point of exceptional global holds, $a=\mu^2/(V-\mu)$.

### Infinitely many exact adjacent ties

On $(0,0,0,2)$, for each sufficiently large $N$ there is a hold
$$
 a_N=1-\frac{1}{3N}+O(N^{-2})
$$
at which **exactly $N$ and $N+1$ win**. These algebraic holds increase strictly to 1. Between consecutive crossings only the common size wins. At 1 itself there is no finite fit.

**Exclusion at 1.** Put $q=N/(b+N)$, $k=1/N$. The full likelihood at $a=1$ is
$$
 L(k,q)=\frac{(1-q)^4 q^2(1-k)}{(1-kq)(1-2kq)}.
$$
At $k=0$ its optimum is $16/729$ at $q=1/3$. For $0\le k\le1/2$ the log objective is strictly concave in $0<q<1$. Its positive second derivative terms sum to at most $5k^2/(1-q)^2$, dominated by $4/(1-q)^2$. Both endpoints lose, so the optimum is a smooth interior branch. Its optimized mean log gain starts with $-k^2/72$ by [direct expansion](2026-12-13-bbinom-tails/coefficients.py). In $0<k\le1/3$ the branch cannot have zero height derivative. The two score numerators up to sign are
$$
 8k^2q^3-15kq^2+3kq+6q-2,\qquad -2k^2q^2+4kq^2-3q+1.
$$
Their resultant in $q$ is $4k^3(k-1)(k^2-5k+2)$, nonzero there. Hence every $N\ge3$ loses. At $N=2$ the likelihood reduces to $q^2(1-q)^3/(2-q)$. Its maximizing root of $4q^2-11q+4=0$ lies between $0.4312$ and $0.4313$, where the upper bound $0.4313^2(1-0.4312)^3/(2-0.4313)$ is below $16/729$.

**Splitting the limiting winner.** Let $H(k,a)$ be the optimized mean log likelihood minus its NB limit, using the local $c$ branch from (1) for real $k$ near zero. It is smooth up to $k=0$ from the right. To see this for any fixed derivative order, take (3) to arbitrarily high order, locally uniformly in complex $a,c$ and in a small sector about positive $k$. Cauchy estimates on disks of radius proportional to $k$ lose just one power per $k$ derivative. The resulting expansions extend each derivative continuously to zero. Implicit differentiation at the simple root gives the same property after profiling.
Here $\mu=1/2$, $V=3/4$, so
$$
 H_k(0,a)=\frac{1-a}{8(a+1/2)},\qquad H_{ka}(0,1)=-1/12,\qquad H_{kk}(0,1)=-1/36 .
$$
Thus on a fixed small rectangle $0\le k\le\delta$, $1-\epsilon\le a\le1$, both displayed second derivatives are strictly negative. Shrink $\epsilon$ so the finitely many integer sizes with $1/N>\delta$ still lose to NB by the strict inequalities at 1.

For $k_j=1/j$ consider the secant
$$
 S_N(a)=\frac{H(k_N,a)-H(k_{N+1},a)}{k_N-k_{N+1}}.
$$
It decreases strictly in $a$ by $H_{ka}<0$. At 1 it is negative, and at $1-\epsilon$ it is positive for all large $N$. Its unique zero $a_N$ gives two equal heights. Strict concavity in $k$ makes every other reciprocal size in the rectangle, including zero, strictly worse, since none lies between the two arguments. This excludes all additional winners. Also $S_{N+1}>S_N$ by strict concavity, giving the strict ordering of crossings and the unique winner $N+1$ on $(a_N,a_{N+1})$. Finally $S_N(1)=-1/(36N)+O(N^{-2})$ and $S_N'$ is bounded away from zero. This gives $a_N-1=O(1/N)$, then the stated coefficient by Taylor expansion. No rationality or binary64 claim follows for the individual $a_N$.

## All shapes and size free

Use the [elementary cases](2026-11-25-bbinomfree-math-report.md#fixed-size-ordering-and-the-active-face) first. All zeros give size zero with arbitrary shapes. Positive constants and samples supported exactly on $\{0,M\}$ for $M\ge2$ have no finite fit. Mixed binary data give size one with $(a,b)=t(\mu,1-\mu)$ for every $t>0$. Otherwise $M\ge2$ and there is an interior count at every feasible size.

* If $V<\mu$, list the attained pairs for $M\le N<\mu^2/(\mu-V)$. Also include the highest excluded binomial height, found by the [exact finite binomial comparison](2026-12-13-binom-cardinality-report.md#exact-cardinality). No assumption of unimodality in size is needed.
* If $V>\mu$, the fitted NB is the growing-size competitor. At its shape optimum $a_0$ the first correction in $k$ is
$$
 \frac{\mu^2-a_0(V-\mu)}{2(a_0+\mu)} .
$$
It is nonzero by the [rational moment-shape test](2026-11-25-bbinomfree-math-report.md#finite-nb-optimum). For clarity, one can localize the optimizing shapes using only the limiting NB profile. Pick a compact interval about $a_0$ with opposite inward score signs at its ends. For every $a$ there, the local $c$ optimum of (1) is unique with uniformly negative curvature near $a/\mu$ for small $k$. The signs persist after profiling, so a joint stationary point lies inside. The fixed-size theorem makes this the global optimum at each large integer size. Shrink the interval until the held-$a$ linear coefficient has constant strict sign. For negative sign the uniform first-order upper bound falls below the best NB. For positive sign evaluation at the limiting optimum gives a strict witness. In both cases the uniform expansion gives a finite cutoff. Signs at bracketing rational shapes can be certified by strict interval comparisons.
* If $V=\mu$, the competitor is fitted Poisson. We prove below that the optimized height has a first nonzero correction and an effective tail cutoff.

In each case retain precisely the attained entries at the greatest height including the relevant face. The number of retained sizes is the number of maximizing pairs with size restored. In the last two cases all finite sizes attain. A positive correction lets us cut off against a strict witness and dispense with face equality. For a negative correction, equality of a finite height with Poisson is impossible. The remaining overdispersed comparison to NB uses real heights. [Real Schanuel implies strict separation](2026-12-13-bbinom-heights.md) there and hence termination by refinement. The finite-list characterization itself is unconditional.

## The Poisson case

A formal expansion alone cannot exclude a nonzero error smaller than every power of $1/N$. We use a holomorphic extension to show that such an error would force **exact equality at all sufficiently large integer sizes**, contradicting algebraicity of those finite heights.

Set $m=Na/(a+b)=\mu+kh$, $1/a=kw$. Then $b=(1-mk)/(mwk^2)$. Let $\ell_P=\mu\log\mu-\mu$ and define $Q=(\ell-\ell_P)/k^2$. In (1) use
$$
 Z=\frac{1+mk(ws+t-1)}{mwk^2},\qquad
 \log p_0=-\frac1{wk^2}\int_0^1\!\int_0^1\psi'(Z)\,ds\,dt .
$$
The log ratio summands become
$$
 \log m+\log(1-jk)+\log(1+jkw)
 -\log[1+mk(w-1)-m(j+1)wk^2].
$$
These formulas determine the extension, with logarithms continued from positive arguments. At $V=\mu$, the constant and linear terms of $\ell-\ell_P$ vanish identically in $(h,w)$. The [quadratic expansion](2026-11-25-bbinomfree-math-report.md#poisson-at-equidispersion) gives
$$
 Q_0(h,w)=-h^2/(2\mu)+B(w^2+1)+\mu^2w/2,\qquad
 B=(\mu^3-F_3)/6-\mu^2/4\le-\mu^2/12.
$$
Indeed the first-order term at general fixed $m$ is $(w-1)(m-\mu)^2/2$, and $F_3\ge\mu^3-\mu^2$ by applying Cauchy–Schwarz to the size-biased count. The Hessian $J=\operatorname{diag}(-1/\mu,2B)$ is invertible. The pivot $z_0=(0,-\mu^2/(4B))$ has positive second coordinate. Write $z=(h,w)$.

### Uniform analytic approximations

For even $d\ge2$ replace $\psi'(Z)$ by
$$
 S_d(Z)=\sum_{j=0}^d \beta_j Z^{-j-1},\qquad
 \beta_0=1,\quad\beta_1=1/2,\quad \beta_j=B_j\ (j\ge2),
$$
where $B_j$ are Bernoulli numbers. For $|\arg Z|\le3\pi/4$,
$$
 |\psi'(Z)-S_d(Z)|\le 4\cdot4^{d+2}d!\,|Z|^{-d-1}. \tag{3}
$$
Indeed apply Euler–Maclaurin to $\sum_{n\ge0}(Z+n)^{-2}$ through derivative $d-1$. The periodic Bernoulli polynomial of degree $d$ is bounded by $4d!$ by its Fourier series. Use $|Z+t|\ge(|Z|+t)/4$ for $t\ge0$ and integrate the bound on the $d$th derivative divided by $d!$.

Take $0<|k|<\delta$, $|\arg k|<\pi/3$, and a complex ball about $z_0$. Shrink both so that $|\arg Z|\le3\pi/4$ and $|1/Z|\le C|k|^2$ throughout the unit square. The logarithms above are regular there. Let $Q_d$ be obtained by this substitution in $Q$. It is holomorphic even at $k=0$ on a full disk about zero, because the subtracted terms cancel. On a slightly smaller ball the value, gradient and Hessian errors satisfy
$$
 \|Q-Q_d\|_{C_z^2}\le C_1 A^d d!\, |k|^{2d-2}. \tag{4}
$$
Here and below constants are independent of $d$. This follows from (3), the two factors $k^{-2}$ and Cauchy estimates in $z$. In particular $Q$ tends to $Q_0$ with its first two $z$ derivatives.

On the **full disks** $|k|\le\eta/\sqrt d$, the same convergence of $Q_d$ to $Q_0$ is uniform as $\eta\downarrow0$. Indeed $Q_2$ is fixed and analytic, and each additional term of index $j$ is bounded by $C_2 A^j j! |k|^{2j-2}$ on the larger ball. For $j\le d$ the successive majorant ratio is at most $A\eta^2$ when stepping up to $j$. Use Cauchy estimates again for derivatives. These disk bounds concern the approximations only.

### The optimized branch and exclusion of flatness

On a fixed smaller closed ball about $z_0$, the map $z\mapsto z-J^{-1}\nabla_z Q$ is a contraction with Lipschitz constant at most $1/2$ into the ball for small sectorial $k$. Indeed the limiting map is constant at the center. The same holds for every $Q_d$ on its full disk with $\eta$ small. Iteration gives holomorphic critical branches by locally uniform convergence. At positive real $k$ the branch for $Q$ is real and gives positive shapes. At $k=1/N$ the chart is nonsingular, so the fixed-size theorem identifies this pair with the global fit.

Call the critical values $W(k)$ and $W_d(k)$. The latter are uniformly bounded on their disks. In the common sector and disk,
$$
 |W(k)-W_d(k)|\le C_3 A^d d!\, |k|^{2d-2}. \tag{5}
$$
The critical points differ by at most twice the supremum of the difference of the two contraction maps, so (4) and the uniform gradient bounds suffice. This also proves existence of the full asymptotic expansion of $W$ since the Taylor coefficients of $W_d$ below degree $2d-2$ agree with those of all higher approximations.

If the expansion were zero, $W_d$ would vanish to order at least $2d-2$. The maximum modulus principle on its disk gives $|W_d|\le C_4\,2^{-(2d-2)}$ on the disk of half the radius. For small $k$ choose $d$ the largest even integer at most $\eta^2/(4|k|^2)$. Then $k$ lies in the half disk. Taking $\eta$ small and using $d!\le d^d$ in (5) gives
$$
 |W(k)|\le C_5\exp(-c_1/|k|^2),\qquad c_1>0 .
$$

Here is the needed uniqueness argument. Put $g(\zeta)=W(1/\sqrt\zeta)$ with the principal square root. It is holomorphic in a right half-plane $\Re\zeta>R$ and satisfies $|g|\le C_5 e^{-c_1|\zeta|}$ there. For $x>R$ and real $0<t<c_1/2$ the integral
$$
 \int_{\mathbb R} e^{t(x+iy)}g(x+iy)\,dy
$$
is independent of $x$ by contour shifting. It tends to zero as $x\to\infty$ by $|x+iy|\ge(x+|y|)/2$. For fixed $x$ it is holomorphic in $|\Im t|<c_1$ and hence vanishes for all real $t$. Fourier uniqueness on the vertical line gives $g=0$. Consequently the optimized likelihood equals the Poisson likelihood at every sufficiently large integer $N$. The former is algebraic, the latter a positive rational times $e^{-\sum_i x_i}$, which is transcendental. This contradiction proves nonflatness.

### Effective bounds

The argument needs no computed bound on the first nonzero degree. For each requested degree choose a fixed even $d$ with remainder of strictly higher order. All estimates below concern the optimized **gap**, so its face constant cancels. Expand the displayed rational integrands and logarithms to the desired order, integrate polynomial moments of $s,t$, and solve the score coefficients successively with the inverse limiting Hessian. The coefficients of the gain are rational in the Poisson case. For held $a$, substitute $Z=(c+s+kat)/k$ in (1) instead. The error from (3) is then $O(k^d)$ including any fixed number of nuisance derivatives on a smaller neighborhood. The degree-zero integral gives the NB logarithms. Positive degrees integrate powers $(c+s)^{-j-1}$ for $j\ge1$, so at algebraic holds the gain coefficients are algebraic. The nonflatness proofs ensure that testing successive coefficients stops in the indicated cases.

For precision about effectivity, the following procedure certifies a small **real** interval once the first nonzero coefficient is known.

1. Choose a rational box around the limiting pivot, with an outer complex neighborhood separated from zero denominators. On these boxes bound (3) by using the displayed $Z$, for instance requiring the relative change of $k^2 Z$ from its positive pivot value to be below $1/2$ in the Poisson case. For held $a$ use $kZ$ relative to $c_0+s$. Bound derivatives by Cauchy estimates with the distance to the outer boundary.
2. For the fixed truncation, bound Taylor remainders on a disk $|k|\le r$ with a smaller evaluation interval $0\le k\le r/2$. Use geometric series for the denominators and logs about their values at zero, shrinking $r$ to make all relative changes below $1/2$. Allow the two lost orders when dividing by $k^2$. Integrate uniform bounds over the unit square. All constants can be rounded outwards rationally.
3. Shrink the box and interval until the contraction bound above holds and the center displacement is less than half the box radius, using the maximum norm. For held $a$ use the scalar limiting second derivative. Insert the computed Taylor polynomial for the critical point through order $p$. Its score residual is bounded by $Ck^{p+1}$ by steps 1 and 2. The root error is at most twice this bound times the inverse limiting Hessian norm. A gradient bound transports it to a value error. Apply the same Taylor bounds to the value at the polynomial.
4. With $p$ at least the degree of the leading gain term (for $Q$, in the scaled value), halve the evaluation interval until the remaining error is smaller than half that term in absolute value for $k>0$. This comparison is made after factoring the leading power. For a strict witness, use the same bounds to make the absolute gain smaller than its certified advantage over the face. Reciprocating the interval endpoint gives a finite integer cutoff.

## Exact checks at degenerate samples

Run `python3 dev/research/evaluations/2026-12-13-bbinom-tails/coefficients.py`. Frequencies start at count zero. Coefficients are for the optimized **mean** log likelihood relative to the face.

| Free parameters | Frequencies | First nonzero correction |
|---|---|---|
| $N,b$ with $a=1/4$ | $(27,0,2,0,3)$ | $+5/(192N^3)$ |
| $N,a,b$ | $(614,845,80,250,10,1)$ | $-3349/(26250N^6)$ |

For the all-free row, solving the scaled score through degree two leaves displacement $O(k^3)$. Stationarity makes the error in $Q$ quadratic in that displacement, so this suffices through degree six in the unscaled gain.

The first case gives a strict finite witness. In the second, the [previous fourth-order test](2026-11-25-bbinomfree-math-report.md#poisson-at-equidispersion) gave zero. The new sign excludes the far tail only. The finite prefix can still contain a winner. The code checks these particular coefficients independently of the general termination argument.
