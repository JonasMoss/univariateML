# Ferguson near the uniform endpoint

Written results for [#151](https://github.com/JonasMoss/univariateML/issues/151)
and [#152](https://github.com/JonasMoss/univariateML/issues/152).
Use the [fourth-power example](2026-12-29-teaching.md#ferguson) on
$[-1,1]$. Write $k=1-\theta$. An observation is uniform with probability
$1-k$ and otherwise triangular about $1-k$ with half-width
$w(k)=k\exp(1-k^{-4})$. At $k=0$ only the uniform component remains.
The mathematical results use iid real observations and global maxima.
The last section records a floating-point check.

## The percentile interval loses coverage even at one

Fix any true $\theta\in[0,1]$. The fitted $\hat\theta_n$ converges
almost surely to one by the [fixed-truth argument](2026-12-29-geometry-checks.md#eventually-the-sample-maximum-is-the-unique-mle).
Draw a parametric bootstrap sample of the same size at the fitted
parameter and refit. For any fixed $\epsilon>0$,
$$
P^*\{1-\epsilon<\hat\theta_n^*<1\}\longrightarrow1
\quad\text{almost surely}.
$$
Indeed, eventually the fitted uniform weight is at least one half.
The probability that the bootstrap maximum misses the last
$n^{-1/3}$ of the support is then bounded by $\exp(-n^{2/3}/4)$.
On a hit the likelihood at this maximum has log value at least
$n^{4/3}-1-(n-1)\log4$ for large $n$. This beats both the uniform
fit and the $O_\epsilon(n)$ upper bound on $[0,1-\epsilon]$.
The maximum observation is below one with probability one.

For true $\theta<1$ take $\epsilon<1-\theta$. Both fixed inner
percentiles move above the truth. At $\theta=1$ the upper percentile
is strictly below the truth because the probability of an exact
bootstrap fit at one vanishes. Thus the ordinary two-sided parametric
percentile interval has **limiting coverage zero at every fixed truth**.
The argument applies to population bootstrap quantiles and also to
empirical percentiles. For a bounded number of replications use a union
bound. For a growing number use Markov's inequality on the fraction
outside the displayed interval, smaller with high probability than
half the smaller tail probability. Standard linear interpolation then
uses only points inside. This concerns the exact real-data experiment.
A finite solver can also stop, and a grid changes the spike mechanism.

## Moving truths change which observation wins

Let $nk_n\to a\in[0,\infty)$. The [experiment on a finite list of alternatives](2026-12-29-geometry-checks.md#distinguishing-an-endpoint-from-nearby-spikes)
detects a rare triangular component. For the actual fitted parameter
there is competition with the largest uniform observation. Let
$J\sim\mathrm{Poisson}(a)$ and $E\sim\mathrm{Exp}(\text{rate }1/2)$
be independent. For any measurable maximizing choice,
$$
n(1-\hat\theta_n)\ \Rightarrow\
\begin{cases}
a & J\ge1\ \text{and}\ E>a/J^{1/4},\\
E & \text{otherwise}.
\end{cases}
$$
In particular the winner need not be the sample maximum when several
observations come from the triangle. The fixed-truth proof used
density bounds that are not uniform in this experiment.

To see this, condition on the number $J_n=j$ of triangular draws.
The count converges to the stated Poisson variable. Given fixed $j$,
the remaining $n-j$ uniform observations have largest value $M$ with
$n(1-M)\Rightarrow E$, independently of the triangular draws.
At $a=0$ only $j=0$ matters in the limit. In the estimates below
the count is fixed, which suffices by tightness.

* Candidate gaps $k\ge (6\log n)^{-1/4}$ have log likelihood at most
  $n\log(1/2+n^6)=o(n^4)$. Smaller gaps have $w(k)\le e n^{-6}$.
  With probability tending to one no two uniform observations are within
  $2e n^{-6}$ and none is within $3e n^{-6}$ of the true center, by
  the uniform density bound and a union bound. Thus an active candidate
  can cover one uniform point or part of the triangular group.
* For a uniform hit at $x$ the candidate gap differs from $1-x$
  by at most $e n^{-6}$. Its log likelihood divided by $n^4$ is
  at most $(n(1-M))^{-4}+o_P(1)$, attained up to $o_P(1)$ by
  centering at $M$. This expansion can first be made with $n(1-M)$
  restricted to a compact subinterval of $(0,\infty)$ of arbitrarily
  high limiting probability. The same bound with the second largest
  uniform observation separates the best uniform hit from all the
  others. Indeed the largest two scaled gaps in order of increasing
  distance from one converge to the first two arrivals of a rate
  $1/2$ Poisson process by the multinomial count limit.
* For $a>0$ and $j\ge1$, hitting any triangular observation forces
  $nk\to a$. All $j$ log contributions together are at most
  $(j/a^4+o(1))n^4$. Fitting the true center attains this bound to
  leading order. In scaled triangular coordinates $V_i$ the log
  penalties $\log(1-|V_i|)$ are finite almost surely with a law
  independent of $n$. The other contributions are $O(n)$.

Background-only candidates cannot win. Comparing the two leading
heights gives the assertion, since equality has probability zero.
The probability of choosing the triangular group tends to
$\sum_{j\ge1} e^{-a}a^j\exp(-a/(2j^{1/4}))/j!$.

## An honest interval near one

Here is a separate procedure for the true parameter, independent of
the MLE. For every $0<\alpha<1$ it covers with probability at least
$1-\alpha$ at **every** parameter and sample size. For any fixed
$A<\infty$ its expected length is $O_{\alpha,A}(1/n)$ uniformly
over $0\le k\le A/n$. The constants below favor a simple proof.
The interval can be very wide elsewhere.

First let $L$ count observations below $-1/2$. A triangular draw has
probability at most $1/8$ of falling there since its center is nonnegative
and its half-width is at most one. Consequently $E(L/n)\le1/4-k/8$.
By Hoeffding's inequality,
$$
B=\left[8\left(1/4-L/n+\sqrt{\log(2/\alpha)/(2n)}\right)\right]_{[0,1]}
$$
is an upper confidence bound for $k$ with error at most $\alpha/2$,
where brackets clip to the indicated interval. If $B\ge1/2$ return
$[1-B,1]$.

Otherwise put $m=\max(16,\lceil(32/9)\log(2/\alpha)\rceil)$.
For $s=2^j m/n$, $j\ge0$, $s<1/2$, consider gaps in
$[s,\min(2s,1/2)]$. Set $d=2^{-18}s$. Keep the bin if, among
$Y_i=1-X_i$ in $[s-d,2s+d]$, some interval of length $2d$
contains at least $\lceil ns/4\rceil$ observations. Let $C$ be the
largest of $m/n$ and the kept upper ends. Return
$[1-\min(B,C),1]$. One can skip bins starting at or above $B$.

For any true gap in a bin, $w(k)\le 2s e^{-15}<d$. All triangular
observations fit in one such interval. The probability of discarding
that bin is bounded by the binomial lower tail
$\exp(-9ns/32)\le\alpha/2$ since the expected count is $nk\ge ns$.
Only a bin containing the true gap needs this guarantee. Combining
with the first bound proves coverage, including $k<m/n$ and $k=0$.

### Width and its lower bound

If $k\le A/n$, the expected number of triangular draws is at most
$A$. Also $E(L/n)\ge(1-A/n)/4$. For sufficiently large $n$, Hoeffding
therefore bounds $P(B\ge1/2)$ by $e^{-c n}$ for some $c>0$.
For a bin with $ns$ large compared with $A$, keeping it requires
one of two events.

1. At least $ns/8$ triangular observations occur anywhere. The
   binomial upper bound is $(8eA/(ns))^{ns/8}$ when $ns>8A$.
2. At least $ns/8$ uniform observations fall within some interval of
   length $2d$ in the bin's extended range. Cover the search by
   intervals of length $4d$ on a grid of step $2d$. At most
   $4+s/d$ suffice. Each trial has probability at most $2d$ of
   being a uniform draw in a given interval. A union bound costs at
   most $(4+s/d)(16e d/s)^{ns/8}$.

Both bounds decay exponentially in $ns$ once $ns$ exceeds a fixed
constant depending on $A$. The expected width is at most
$m/n+P(B\ge1/2)+\sum_s 2sP(\text{bin kept})$. The dyadic sum is
$O_{\alpha,A}(1/n)$, proving the rate.

For the converse, the law at $k=a/n$ contains the all-uniform sample
law with mixture weight $(1-a/n)^n$. Their total variation distance
is at most $1-(1-a/n)^n$. For any confidence set with the stated
coverage, the probability under the uniform law of covering both
$\theta=1$ and $\theta=1-a/n$ is at least $(1-a/n)^n-2\alpha$.
For $\alpha<1/2$ choose a fixed positive $a$ with $e^{-a}>2\alpha$.
Multiplying by $a/n$ gives a lower bound of order $1/n$ on expected
diameter at one. This proves rate optimality there without identifying
an optimal constant.

### Reproduction and scope

Run `python3 dev/research/evaluations/2026-12-29-ferguson-endpoint.py`.
The [reference code](2026-12-29-ferguson-endpoint.py) sorts the gaps
and compares consecutive blocks. It avoids calculating tiny triangular
widths in the confidence procedure. Its sampler can round observations
to the exact center. The finite-sample proof uses ideal real data.
This is a research implementation separate from R `confint()`.

With 1,000 repetitions per cell at nominal 95 percent, seed 152, the
table shows $n$ times the mean length. Empirical coverage ranged from
0.999 to 1 across the tested cells, including two fixed interior or
endpoint controls $k=1/4$ and $k=1$. The construction is conservative.

| Sample size | $k=0$ | $k=8/n$ | $k=24/n$ | $k=64/n$ |
|---:|---:|---:|---:|---:|
| 512 | 156.58 | 171.31 | 239.44 | 366.33 |
| 2,048 | 15.98 | 17.04 | 33.12 | 130.72 |
| 8,192 | 15.98 | 16.00 | 32.00 | 128.00 |

The first count can leave the scan inactive at modest sample sizes.
At $k=1/4$ even the largest sample size gave mean length 0.621.
There is no assertion of short intervals uniformly on the entire
parameter space.
