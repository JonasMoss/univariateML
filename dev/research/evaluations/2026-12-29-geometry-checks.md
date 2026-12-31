# What the likelihood examples say about distance and estimation

Written arguments for the [ten-family review](2026-12-29-family-coverage.md)
([#151](https://github.com/JonasMoss/univariateML/issues/151)). These are
additional deductions for the mathematical models. The review lists the
evidence that was already in the repository. There is no claim of
priority, independent review, Lean verification or floating-point transfer.

Use the [geometry convention](../geometry/guide.md#distance-conventions)
$H^2(P,Q)=1-\rho(P,Q)$ with $\rho=\int\sqrt{pq}$. The affinity for
$n$ independent observations is $\rho^n$. Thus $nH^2$ of order one
gives a **separation scale** for two simple hypotheses. An estimator
rate needs a separate argument.

## Ferguson

Use the [fourth-power family](2026-12-29-teaching.md#ferguson).
For $0\le t<1$ write $k=1-t$, $A=\exp(k^{-4}-1)$, $w=k/A$ and
$f_t(x)=t/2+A(1-|x-t|/w)_+$ on $[-1,1]$. At one use the uniform density.

### Eventually the sample maximum is the unique MLE

Let the observations be iid real draws from **any fixed** $P_\theta$ in
this family and let $M_n=\max_{i\le n} X_i$. Almost surely, for all
sufficiently large $n$, the entire maximizing set is $\{M_n\}$.

1. The [tail bound](2026-12-29-teaching.md#ferguson) gives
   $1-M_n\le n^{-1/3}$ eventually almost surely. Hence
   $\ell_n(M_n)\ge n^{4/3}-1-(n-1)\log 4$ eventually. For
   $t\le t_n=1-(6\log n)^{-1/4}$ every density is at most
   $1/2+n^6$, so this region loses by comparison with $O(n\log n)$.
2. The true density has a finite bound $C_\theta$ at each fixed truth.
   The probability of any pair among the first $n$ lying within
   $2e n^{-6}$ of each other is at most
   $\binom n2 4e C_\theta n^{-6}$. This is summable. Eventually every
   spike with $t\ge t_n$ covers at most one observation since
   $w(t)\le e n^{-6}$. No independence between sample sizes is needed.
3. For $t_n\le t<M_n$ the likelihood is bounded by
   $(t/2+A(t))(t/2)^{n-1}$. This is strictly increasing and the bound
   is attained at $M_n$. For $t>M_n$ the only possible hit is $M_n$,
   until the decreasing width loses it. Write $B=1/w$, $a=4/k^5$,
   $z=B(t-M_n)$. While the hit is active,
   $$
   \partial_t f_t(M_n)=1/2+A\{a-B-(2a+1/k)z\}.
   $$
   Uniformly in this range $a/B=4k^{-4}\exp(1-k^{-4})=o(1)$.
   Since $A\ge1$, $f_t(M_n)\le 1/2+A$, and $B\ge n^6/e$, the
   log derivative is at most $-B/3$ for large $n$. The remaining
   $(n-1)/t$ cannot compensate. Once the hit is lost the likelihood
   is at most $2^{-n}$, including at one.

For $\theta>0$ the upper tail equals $\theta y/2$ at all sufficiently
small distances $y$ below one, including the uniform case. For
$\theta=0$ it equals $y^2/2$. Applying the maximum distribution gives,
for any measurable choice $\hat t_n$ and $z\ge0$,
$$
\begin{aligned}
\Pr_\theta\{n(1-\hat t_n)>z\} &\longrightarrow e^{-\theta z/2}
  &&(0<\theta\le1),\\
\Pr_0\{\sqrt n(1-\hat t_n)>z\} &\longrightarrow e^{-z^2/2}.
\end{aligned}
$$
These are rates **toward one**. The estimator is inconsistent at every
$\theta<1$. This leaves finite-sample ties at arbitrary $n$ undecided.
The argument uses neither a discrete grid nor a bound uniform in the
true density.

### Distinguishing an endpoint from nearby spikes

Write $P_{1-k}=(1-k)U+kT_k$ for the uniform law and a triangular law
on an interval of length $2w$. By subadditivity of the square root and
Cauchy–Schwarz on that interval,
$$
0\le \rho(P_{1-k},U)-\sqrt{1-k}\le \sqrt{kw}.
$$
Thus $H^2(P_{1-k},U)\sim k/2$. This rules out ordinary one-sided
quadratic-mean differentiability in $k$ at zero. The family is
Hellinger compact by continuity there and dominated convergence on
each remaining parameter compactum.

For a **fixed finite** set of alternatives $k=a/n$, $a\ge0$, the
experiment has a simple limit. For distinct positive $a$ the triangles
eventually have disjoint supports since their widths are $o(1/n)$.
A uniform draw hits their union with probability $o(1/n)$. With
probability tending to one we can tell which draws came from a triangle
and read its label $a$. The count is binomial with parameters $n,a/n$,
converging in total variation to Poisson$(a)$ by pointwise convergence
of the masses. Report a blank at count zero and the label otherwise.
Conversely, from a revealed label simulate a positive count from the
conditional binomial, randomize the positions and draw from the
triangle and uniform components. From a blank use only uniform draws.
The mixing weight of the blank converges to $e^{-a}$. These two
simulations prove equivalence in the limit on the finite set. They do
not prove uniform transfer over a continuum of labels.

Indeed, letting $k$ range over $[s,2s]$ for small $s$, centers spaced
by $3w(1-2s)$ have disjoint supports. Each lies within $O(\sqrt s)$
in Hellinger distance of $U$. For two distinct members the affinity
is $\sqrt{(1-k)(1-k')}+o(s)$ by the same two support bounds. Their
distance is at least a constant times $\sqrt s$. The number of such
centers grows at least as fast as a constant times
$\exp((2s)^{-4})$. Compactness alone gives poor control of local packing.

## Sine-modulated exponential

In the [sine coordinate](2026-12-29-teaching.md#sine-modulated-exponential)
$v=e^{-x}-1/2$ the density on $[-1/2,1/2]$ is
$g_t(v)=1+\sin(2\pi tv)$. Its square root is
$|\sin(\pi tv)+\cos(\pi tv)|$. At any finite frequency this is
differentiable in $t$ for almost every $v$. Difference quotients are
bounded by $\sqrt 2\pi |v|$, giving differentiability in quadratic
mean (from the right at zero). Its Fisher information is
$$
I(t)=4\pi^2\int_{-1/2}^{1/2} v^2(1-\sin(2\pi tv))\,dv=\pi^2/3.
$$
Equivalently $H^2(P_t,P_{t+h})\sim\pi^2 h^2/24$ at fixed $t$.
Local information is finite even though there is almost surely no
global MLE for $n\ge2$.

At diverging frequency the sine integrates to zero against every
continuous test function by period averaging, so $P_t$ converges
weakly to $P_0$. The affinity to $P_0$ converges to the period mean
of $\sqrt{1+\sin u}$, namely $2\sqrt2/\pi<1$. No such sequence has a
Hellinger-convergent subsequence since its only possible weak limit
is $P_0$. The family is already closed in both topologies and compact
only in the weak one. A weakly convergent escape can stay a positive
distance away in the statistical metric.

## Signed squared normal

From the [density and pivot](2026-12-29-teaching.md#signed-squared-normal),
with $\mu$ fixed the sign is independent and equiprobable and the
distance from $\mu$ is gamma with shape $1/2$ and scale $2\sigma$.
Integration gives
$$
\rho(P_{\mu,\sigma},P_{\mu,\tau})
=\left(\frac{2\sqrt{\sigma\tau}}{\sigma+\tau}\right)^{1/2}.
$$
The scale information is $1/(2\sigma^2)$. At the true held location
an exact $1-\alpha$ interval is $[S/q_{1-\alpha/2},S/q_{\alpha/2}]$,
where $S=\sum_i|X_i-\mu|$ and $q_p$ is the $p$ quantile of $\chi_n^2$.
Coverage is constant over $\sigma>0$. This formula describes a
procedure distinct from the generic R percentile interval.

With scale fixed, let $t=|h|/\sigma$ for a location shift $h$.
Then $H^2(P_{\mu,\sigma},P_{\mu+h,\sigma})\asymp t^{1/2}$ as $t\downarrow0$.
Indeed the standardized square root density is proportional to
$r(u)=|u|^{-1/4}e^{-|u|/4}$. On $|u|\le 2t$ the squared difference
integral is $O(\sqrt t)$ by integrating the two squares. On
$0<u<t/4$ their ratio $r(u-t)/r(u)$ is at most $3^{-1/4}$, giving
a matching lower bound. Outside $2t$ the mean value theorem bounds
the absolute difference by $Ct|u|^{-5/4}$ using exponential decay
at infinity. Squaring and integrating again costs $O(\sqrt t)$.
Thus relative shifts of order $n^{-2}$ are visible even though free
location makes the likelihood unbounded.

The only extra weak limits are point masses where collapse is allowed
by the holds. The location and every fixed quantile stay bounded on
a tight sequence, so the median and interquartile range bound $\mu$
and $\sigma$. A convergent subsequence gives either an ordinary law
or a point mass at the limiting location if scale goes to zero.
The latter cannot be a Hellinger limit of absolutely continuous laws.

## GIG

On any interior slice use the natural coordinates of the
[log-scale exponential family](2026-12-28-gig.md#interior-inference).
For a fixed true member satisfying the holds, let $T$ be the free
components of $(Y,-e^{-Y},-e^Y)$, $Y=\log X$, and $\eta$ the free
components of $(\lambda,\chi/2,\psi/2)$. The derivative of the mean map
is the positive definite $I=\operatorname{Cov}_\eta(T)$. On a
neighborhood of the true mean its inverse exists. Almost surely the
empirical mean eventually stays there by the strong law. The inverse
then gives an interior score root and strict concavity makes it the
unique global MLE. The multivariate CLT and delta method give
$\sqrt n(\hat\eta-\eta)\Rightarrow N(0,I^{-1})$ on all seven slices.
In these coordinates the affinity is
$\exp\{K((\eta+\eta')/2)-(K(\eta)+K(\eta'))/2\}$ for log partition
$K$. Thus $H^2\sim h^\top I h/8$ for a small increment $h$.

At the gamma face take $\chi/2=a\downarrow0$, holding $\lambda=p>0$
and $\psi/2=b>0$ fixed. Compared with $X\sim\mathrm{Gamma}(p,\text{rate }b)$
the likelihood ratio is $e^{-a/X}/E e^{-a/X}$. Write $Z=e^{-a/(2X)}$.
Then $1-\rho^2=\operatorname{Var}(Z)/E Z^2$.
For $p>2$, $(1-Z)/a\to1/(2X)$ in $L^2$ by domination, giving
$H^2\sim a^2\operatorname{Var}(1/X)/8$.
For $p\le2$, $1-Z\asymp\min(1,a/X)$. Splitting its second moment
at $a$ and 1 gives order $a^p$ for $p<2$ and $a^2\log(1/a)$ at two.
The first moment is $O(a^p)$ below one, $O(a\log(1/a))$ at one
and $O(a)$ above one, so its square is negligible in these cases.
Consequently the separation scales in $a$ are $n^{-1/p}$ below two,
$(n\log n)^{-1/2}$ at two and $n^{-1/2}$ above two. Reciprocation
gives the inverse-gamma result. The inward likelihood score uses a
**first** inverse moment and has a different threshold at one. These
calculations hold the tangential parameters fixed. Joint estimation
and face selection require further work under [#151](https://github.com/JonasMoss/univariateML/issues/151).

## Variance-gamma

The [gamma mixture](2026-12-28-vg.md#the-spike) has another threshold
between a pole and a smooth location model. Fix $\alpha>|\beta|$
and $1/2<\lambda<1$. The density is continuous and positive at $\mu$.
Writing $y=x-\mu$, the derivative of the integral factor for $y\ne0$ is
$$
-y\int_0^\infty w^{\lambda-5/2}
\exp[-(\alpha^2w+y^2/w)/2]\,dw.
$$
Substituting $w=y^2u$ gives magnitude asymptotic to a positive
constant times $|y|^{2\lambda-2}$ by dominated convergence.
The derivative of the tilt factor contributes only a bounded term.
Thus the location information near zero integrates like
$\int_0^\epsilon y^{4\lambda-4}\,dy$. It diverges for
$1/2<\lambda\le3/4$, logarithmically at equality. This precludes
quadratic-mean differentiability since an $L^2$ derivative would have
to agree with the pointwise square root derivative off the center.
Above $3/4$ this particular local integral is finite. The test concerns
a **free location** and differs from both infinite density at index
$1/2$ and the finite pointwise curvature condition above $3/2$.
The [location study](2026-12-29-vg-location.md) now gives the constants,
moving transitions and limit laws for the exact global maximizers
where these exist with high probability.
