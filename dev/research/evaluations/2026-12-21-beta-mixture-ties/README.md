# Exact ties for the all-free beta mixtures: the linear-algebra route

For [#80](https://github.com/JonasMoss/univariateML/issues/80) and the open rows `bbinom` and `bnbinom` (everything free)
of the [uniqueness audit](../2026-12-21-uniqueness-audit.md#open-count-regimes).

**Status: both regimes stay open.** No exact tie was found and no uniqueness proof was obtained. What follows is a
reduction, two small exact results about one natural family, and a record of what the searches ruled out.

[check.py](check.py) asserts every exact claim below in about one second (numpy, scipy, sympy, mpmath). The LP solver only
proposes certificates. Each certificate is then verified in integer, rational or interval arithmetic.

## 1. Rational fits make a tie linear in the multiplicities

Write $n_x\ge0$ for the multiplicities and $(s)_k$ for a rising factorial.

**Beta-binomial.** Let $\theta=(N,a,b)$ have **rational** shapes. Then $p_x(\theta)=\binom Nx(a)_x(b)_{N-x}/(a+b)_N$ is
rational, and the two mean-score coefficients
$$
s^a_x=\sum_{j<x}\frac1{a+j}-\sum_{j<N}\frac1{a+b+j},\qquad
s^b_x=\sum_{j<N-x}\frac1{b+j}-\sum_{j<N}\frac1{a+b+j}
$$
are rational, since $\psi(z+k)-\psi(z)$ is a finite sum for integer $k$. For two rational fits $\theta,\theta'$ of
different sizes, put $\rho_x=p_x(\theta')/p_x(\theta)$. An integer histogram ties them as stationary points exactly when
$$
\sum_x n_x s^a_x=\sum_x n_x s^b_x=\sum_x n_x s'^a_x=\sum_x n_x s'^b_x=0,\qquad
\sum_x n_x v_p(\rho_x)=0\ \text{ for every prime }p .
$$
The last line is $\prod_x\rho_x^{n_x}=1$ by unique factorization. At a fixed size $N\ge2$ a stationary pair is the unique
maximum at that size ([fixed-size theorem](../2026-12-13-bbinom-uniqueness.md)), so this system gives two **size-wise**
maxima of equal height. Global optimality is then a separate comparison with the other sizes and the limit models.

**Beta negative binomial.** The same holds when $r$ and $\beta$ are integers and $\alpha$ is rational. Then
$\Gamma(\alpha+\beta)/\Gamma(\alpha)=(\alpha)_\beta$ and $\Gamma(\alpha+r)/\Gamma(\alpha+r+\beta)=1/(\alpha+r)_\beta$ are
rational, and every difference of digamma values in the three scores has an integer step. There are three score
equations per fit instead of two.

**Scope.** For integer data the stationary shapes are generically irrational: at fixed size the beta-binomial pair is
algebraic ([heights](../2026-12-13-bbinom-heights.md)) and need not be rational. The reduction therefore covers only a thin
set of possible ties. A negative search over rational fits says nothing about the regime. Note also that beta-binomial
heights at integer data are algebraic, so Schanuel's conjecture gives no obstruction to a tie between two finite sizes.

## 2. The mean-matched adjacent pair

The real-weight screen below finds one integer family again and again:
$$
\theta_m=(2m,\,m-1,\,m-1),\qquad \theta'_m=(2m+1,\,m,\,m+1).
$$
Both laws have mean $m$ and variance $m$. Expanding the rising factorials gives
$$
\rho_x=\frac{p_x(\theta'_m)}{p_x(\theta_m)}
=\frac{(2m+1)(m-1+x)(3m-1-x)(3m-x)(3m+1-x)}{2m(m-1)(4m-1)(4m+1)(2m+1-x)},\qquad 0\le x\le 2m .
$$
`check.py` verifies this identity exactly for $m\in\{2,3,6,11,20\}$.

**Proposition A (exact, computer-checked).** For $3\le m\le150$ no nonzero integer histogram on $\{0,\dots,2m\}$ gives
$\theta_m$ and $\theta'_m$ equal likelihood, stationary or not.

*Proof.* It suffices to show that the integer vectors $v(\rho_x)=(v_p(\rho_x))_p$ have no nonzero nonnegative integer
relation. Pruning: if a prime has one sign on the active points, every point where it is nonzero must have $n_x=0$. Repeat
until stable. On the remaining points the solver proposes $y$ with $y\cdot v(\rho_x)\ge1$. The check rounds $y$ to
rationals and verifies $y\cdot v(\rho_x)>0$ exactly. A relation $\sum n_xv(\rho_x)=0$ with $n\ge0$ would then give
$0=\sum n_x\,y\cdot v(\rho_x)>0$. $\square$

**Proposition B (exact, computer-checked).** At $m=6$, i.e. sizes 12 and 13, there are integer histograms
$n^+$ and $n^-$ that are stationary at **both** fits, with
$$
\log\frac{L(\theta'_6)}{L(\theta_6)}>0\ \text{ at } n^+,\qquad <0\ \text{ at } n^- .
$$
The stationarity equations are linear, so every point of the segment between $n^+$ and $n^-$ is stationary at both fits.
By continuity some **real** weight vector on it gives the two size-wise maxima equal heights. The check finds both
histograms as LP vertices, recomputes their kernels exactly in SymPy, and encloses the log ratio with 200-bit interval
arithmetic. The counts have about 20 digits. Global optimality at the real tie was not examined.

So for this family the analytic conditions can be met with real weights, and the arithmetic blocks integer weights.

## 3. What the searches ruled out

These searches are heuristic screens: floating-point LPs with exact prime valuations. They show where the method fails,
and prove nothing beyond Propositions A and B.

* **Integer shapes, small sizes.** All $\theta=(N,a,b)$ with $4\le N<40$ and integer shapes (at most 8 for $N<14$, at most
  12 above), against $\theta'$ of size $N+1$ with each shape within 2 (resp. 1) of $(a,b)$: no solution of the full
  system, about $4\times10^4$ pairs. Half-integer shapes up to 6 with $6\le N<30$ likewise, about $7\times10^4$ pairs.
* **Real-weight screen.** For sizes $N$ and $N+1$ with shape steps $(i,j)$, $1\le i\le4$ and $1\le j\le8$, the four score
  equations and equal height are jointly feasible for real weights only in thin bands of $(a,b)$. Their width is about
  $0.05$ to $0.6$ for $N\le40$. The mean-matched pair above lies in the band for $(i,j)=(1,2)$.
* **Rational points in those bands.** Shapes with denominators up to 12 near the bands for $N<60$, and up to 60 for
  $N<120$. A prefilter kept only fits whose constant factor is 31-smooth (13-smooth for the second range), and few
  passed. The family of Section 2 and its integer neighbours for $m<60$, and every seventh $m$ in $[300,3000]$. The full
  prime system never had a nonnegative solution. Usually pruning empties the support. The constant factor carries a large prime, or a small prime such as 2, 3 or 11
  has one sign throughout. Where hundreds of points survive (for example $m=1000$ with 890 of 2001), the prime rows
  alone are already infeasible. There is a Farkas vector, as in Proposition A.
* **Smooth supports.** Restrict the family's support to points where $\rho_x$ is $T$-smooth. With $T=200$, about 50
  values of $m$ in $[300,1357]$ leave 120 to 180 points against 46 primes. With $T=100$ and the constant 100-smooth,
  about 25 values in $[133,1225]$ leave 35 to 60 points against 25 primes. The prime rows were infeasible every time.

**Why this is unlikely to close by brute force.** Values of $\rho_x$ near one are S-units with large cancellations
between the constant and the linear factors, and the valuation cone was pointed in every case tried. Making supports
large relative to the primes needs roughly $m\gtrsim10^5$, with smoothness bound $T\approx\sqrt m$. The exact score
coefficients then have denominators near $\operatorname{lcm}(1,\dots,4m)$, so any solution would have counts with about
$10^5$ digits. A proof of global optimality over all sizes and the binomial, Poisson and negative binomial limits would
still be needed. Both fits in the family are equidispersed, so the large-size side would need the delicate Poisson
comparison.

## 4. Beta negative binomial

Only a floating-point screen was run, on a grid of observations up to $2\times10^4$ and later $10^6$. For integer $r,\beta$
and integer $\alpha$, the six score equations and equal height are feasible for real weights along thin curves, for
example seam laws $(r,\beta,\alpha)=(d,d,1)$ against $(1,\beta',\alpha')$ with $\beta'$ of a few hundred. A crude LP margin
against a grid of competitors was positive at, for example, $(8,8,1)$ against $(1,441,3)$. That margin is not a proof of
anything.

With $C=\alpha+r+\beta$, the ratio of two such laws is a constant times
$(r)_x(\beta)_x(C')_x/((r')_x(\beta')_x(C)_x)$. In the examples it has about 20 linear factors in $x$, against five for
the beta-binomial pair. The arithmetic step was not attempted. The unbounded support allows many smooth observations, but
the same pointed-cone obstruction is expected. Nothing here changes the bnbinom row.

## What stays open

* `bbinom`, everything free: whether two sizes can tie on an integer sample outside constant and zero-one data.
  Proposition A excludes one natural pair for $m\le150$. Proposition B shows that the obstruction there is arithmetic,
  not analytic.
* `bnbinom`, everything free: whether two laws, beyond the swap, can tie on an integer sample.
* A useful next step would be a theorem about the valuation cone. For example: for rational fits of adjacent sizes,
  some prime always has one sign on the support. That would exclude all rational ties at once. No such statement was
  found.

No written claim in the repository was found to be wrong. The audit's description of a tie as an arithmetic coincidence
fits what was seen here.
