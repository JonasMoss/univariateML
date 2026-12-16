# Global consistency at translated two-piece half laws

13 December 2026. This supplies the global step for the
[half-family estimator laws](2026-12-13-twopiece-half.md).
It covers the [SGED](../../../univariateML-cpp/include/cppunivariate/distributions/sged/README.md)
and [SSTD](../../../univariateML-cpp/include/cppunivariate/distributions/sstd/README.md)
masks with free skew considered there. At least one of mean, SD and
shape must also be free. No preliminary assumption on
the location, the scale or the speed of divergence of skew is needed.

**Lean scope, 16 December.** The [global separation and rate theorems](../asymptotics-coverage/written.md#global-rates-with-free-shape)
use the oriented coordinates below. For free shape the likelihood
gap is simultaneous over the closed physical chart, in probability
at each fixed finite truth. This includes the infinite-shape competitors.
The mixed rates apply to measurable finite-shape fits competitive with
truth. The almost sure claim below, approximability under the individual
moment constraints and the distinction between attainment and escape
remain separate from this formalization.

## Physical coordinates and holds

After reflection if necessary, translation and fixed rescaling, the
true join is zero, the left width zero and the right width one.
Use $(d,a,b)$ for the join and left and right widths in these units.
For $W=a+b>0$ the density is
$$
 f(x)=\frac{c_\nu}{W}
 \begin{cases}
 K_\nu((d-x)/a),&x<d,\\
 1,&x=d,\\
 K_\nu((x-d)/b),&x>d,
 \end{cases}
 \quad c_\nu^{-1}=\int_0^\infty K_\nu(u)\,du .
$$
A zero width gives zero density strictly on its side. The kernels are
$$
 K_\nu(u)=e^{-u^\nu}\quad\text{or}\quad
 K_\nu(u)=(1+u^2/\nu)^{-(\nu+1)/2}
$$
for GED and Student respectively. At infinity use $1_{[0,1]}$ for
GED and $e^{-u^2/2}$ for Student. Compactify free shape by $1/\nu$,
using $1\le\nu\le\infty$ or $2\le\nu\le\infty$ respectively.
A held GED exponent may be any fixed positive number, and a held
Student df is greater than two. The true shape here is finite.
Allow the Student limit at two when df and reported SD are both free.

Let $H,J$ denote the first two raw moments of $c_\nu K_\nu$ on the
positive half-line. Integration gives the reported mean and variance
in the chosen units,
$$
 d+H(b-a),\qquad J(a^2-ab+b^2)-H^2(b-a)^2 .                  \tag{1}
$$
Indeed the left and right mixture weights are $a/W,b/W$. Impose
each held moment as an equality in (1). The moments are continuous
up to infinite shape by integration or the gamma ratios. At Student
df two only $H$ is finite and continuous. As df decreases to two,
$J=\nu/(\nu-2)$ diverges and $a^2-ab+b^2\ge W^2/4$. Thus on compact
positive width ranges a held SD excludes that limit.

## Global argument

**Claim.** For iid data from the indicated half law, every global
maximizer in the inclusive chart converges to $(0,0,1,\nu_0)$.
The same consistency holds for every sequence with average log
likelihood at least the truth average minus $o(1)$. These conclusions
hold pathwise whenever the empirical laws converge weakly to truth and
the truth average log likelihood tends to its expectation. This includes
the iid strong law and the order-statistic couplings below.

In either model there is a constant $C$ uniform in allowed shapes with
$$
 f(x)\le\frac C W(1+|x-d|/W)^{-2}.                            \tag{2}
$$
For Student use $(1+u^2/\nu)^{\nu/2}\ge1+u^2/2$. For GED use
$e^{-u^\nu}\le e^{-u}$ at $u>1$ for free shape, and exponential
decay in the fixed positive power for held shape. The constants
$c_\nu$ are bounded above and below by the same integrable bounds
and a positive lower integral on $[0,1/2]$.

Uniformly over joins, eventually more than three quarters of the
observations are at distance at least some fixed $\epsilon>0$ from the
join. Indeed empirical CDFs converge uniformly to the continuous truth
CDF, and the bounded truth density gives uniformly small mass to short
intervals. At $W\downarrow0$ the average log likelihood is thus at most
$\log(C/W)-(3/2)\log(1+\epsilon/W)$, tending to $-\infty$.
The peak bound excludes $W\to\infty$. With widths so bounded and
bounded below in total, any fixed compact interval of positive limiting
mass excludes $|d|\to\infty$ by (2). The truth average has a finite
limit, since the absolute truth log density has moments of every order
under each of the stated laws. This confines all competitors to a
common compact set eventually.

For fixed nonconstant samples of distinct observations and $n\ge3$
the same collapse argument works with fraction $(n-1)/n>1/2$ by
taking $\epsilon$ small. The extended density is jointly upper
semicontinuous in parameters and observation. At a vanishing side
use decay strictly outside support and the peak bound at the join.
At the limiting uniform edges keep the full value, an upper bound
on every approaching kernel. All constraints are closed on the
confined set by (1). Hence global maximizers exist. One measurable
choice follows by the measurable selection theorem for Borel sets
with compact sections, exhausting the chart by compact parameter boxes.
On each box the maximum value of the upper semicontinuous likelihood
is upper semicontinuous in the sample, and the overall supremum is
the countable supremum of these values.

For any convergent subsequence of competitors apply the upper
semicontinuous Portmanteau inequality to the product of the empirical
measure and the unit mass at the parameters. The log density is bounded
above there by (2), with $-\infty$ allowed below. The limiting population
average must be at least that at truth. The log inequality forces equality
of probability densities almost everywhere. The support determines
the zero width and the join, excluding the opposite half, two positive
widths and any uniform. For GED the log decay at infinity identifies
the power and then the width. For Student the power tail determines
finite df and excludes the Gaussian, then the peak identifies the
width. This proves the claim simultaneously for all choices. For
coupled order statistics, normalized exponential spacings give empirical
weak convergence by the strong law and the inverse CDF. Convergence of
the truth average follows also by the fourth moment bound $O(n^{-2})$
for its centered average and Borel–Cantelli, using only independence
within each sample.

## Which contacts are attainable?

The inclusive chart gives an upper bound even if a distant held
boundary has a smaller accessible value. With probability one the
truth has positive clearance for every finite sample and is a limit
of permitted ordinary parameter values. The following verification
also gives the full contact values for every local half fit used in
the [local analysis](2026-12-13-twopiece-half.md).

If mean is free, move the join slightly to the left, choose a much
smaller positive thin width, and preserve any held SD by rescaling
the widths. If only mean is held among the moments, set the desired
join first and solve (1) for $b$ at small $a$. In either case any
required approach from Student df above two is allowed when SD is
free. All sample points are then strictly on the broad side, and
their likelihood converges to the inclusive value. If both moments
are held in these masks, shape is free. On the hard side $a=0$ the
join is the held mean minus the held SD times $H/\sqrt{J-H^2}$.
The latter ratio is strictly increasing with shape at every finite
shape in question, as proved in the local analysis. First increase
shape slightly to move the join strictly outside the data. Then
give the thin side a sufficiently small positive width using (1),
solving for $b$ by the positive variance derivative in $b$ at $a=0$.
Let the shape change tend to zero. This works also at the lower
free GED shape bound. Reflection gives the other orientation.

Consequently all sufficiently local winning values agree with the
ordinary supremum, including any winning half face. Equality of
suprema alone does not guarantee ordinary attainment. The separate
selection proof determines the winning component.
