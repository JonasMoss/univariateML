# Uniqueness of the Sichel fit

[Issue 176](https://github.com/JonasMoss/univariateML/issues/176) · [check](sichel_uniqueness_check.py) ·
[dossier](../../../univariateML-cpp/include/cppunivariate/distributions/sichel/README.md)

**No proper free subset has a unique fit.** Each has an integer sample and a held value with two different global
maximizers. With everything free the question stays open.

| Free | Tie (Theorem 1) | Finding every maximizer |
|---|---|---|
| `psi` | 400 zeros and one 10, $\lambda=-2$, some $\chi\in(0.247,0.251)$ | finite procedure, Theorem 2 |
| `chi` | $0$, eighteen 1s, thirty-six 100s, $\lambda=1.67$, some $\psi\in(0.3895,0.391)$ | finite procedure, Theorem 2 |
| `lambda` | 1577 zeros and one 15, $\chi=0.72$, some $\psi\in(0.16,0.19)$ | finite procedure, Theorem 2 |
| `chi`, `psi` | $0^{38}\,1^{545}\,5^3\,10^7$, some $\lambda\in(-5.03,-4.995)$ | finite procedure, Theorem 4 |
| `lambda`, `psi` | $0^{1424}\,1^{183}\,6^1$, some $\chi\in(0.3695,0.3722)$ | open. Finitely many points and arcs, one class of samples excepted, Theorem 5 |
| `lambda`, `chi` | $1^5\,16^1\,50^{68}$, some $\psi\in(0.027,0.028)$ | open, the same partial result |
| all | none known | [open](#everything-free) |

Exponents are multiplicities. The ties are proofs with rigorous interval arithmetic. Theorems 2 to 5 are written proofs.
Attainment, the list of limits and recovery of the parameters from five probabilities are used from Lean:
[attainment](../../lean/UnivariateML/Family/SichelExistence.lean),
[escape](../../lean/UnivariateML/Family/SichelEscape.lean),
[limits at finite points](../../lean/UnivariateML/Family/SichelFiniteLimit.lean),
[recovery](../../lean/UnivariateML/Family/SichelRecovery.lean). Samples below have a positive count.

## Notation

Let $I(\nu,c,a)=\int_0^\infty w^{\nu-1}e^{-(c/w+aw)/2}\,dw$. Then
$$
p_k=\frac{I(\lambda+k,\chi,\psi+2)}{k!\,I(\lambda,\chi,\psi)},\qquad
\ell=\sum_i\log p_{x_i}.
$$
Given count $k$ the intensity $W$ is GIG$(\lambda+k,\chi,\psi+2)$. Write $M,H$ for the prior means of $W,1/W$, and
$M_k,H_k,\mathrm{Var}_k$ for posterior quantities. The function $\log I$ is convex in $(\nu,c,a)$. The laws increase
stochastically in $\lambda$ and $\chi$ and decrease in $\psi$. The mode $m$ of $\log W$ satisfies
$2\lambda=\psi m-\chi/m$.

The *faces* are $\chi=0<\lambda$ (gamma) and $\psi=0>\lambda$ (inverse gamma). In Lean a sequence of parameters with
likelihood bounded away from zero has a subsequence of one of two kinds. Either it converges to a point of the domain or a face,
where $\ell$ is continuous, or it diverges, at least two of the three coefficients are of the largest order, and
the limiting likelihood is at most that of a Poisson law. The held value may vary along the sequence. If fewer than two coefficients can diverge, the likelihood tends to zero.

## Six ties

**Theorem 1.** For each of the first six rows of the table there is a held value in the stated interval at which the likelihood has two global
maximizers with different laws.

*Proof.* Let $h$ be the tuned held value and $u$ a free coordinate: $\psi$ when it is free, $\chi$ when only it, or it
and $\lambda$, are free, and $\lambda$ when it is alone. Fix a separator $s$ and let $A(h)$ and $B(h)$ be the suprema of
$\ell$ over $u\le s$ and $u\ge s$. The check proves the following, with $h_1,h_2$ the ends of the interval.

1. $A(h_1)<B(h_1)$.
2. $A(h_2)>B(h_2)$.
3. For every $h$ between them, one of two listed points has a larger likelihood than every point with $u=s$, every
   accessible face point and, with two free coordinates, every Poisson law.

$A$ and $B$ are continuous. They are lower semicontinuous as suprema of continuous functions. For the upper bound take
near maximizers along $h_j\to h$ and apply the dichotomy above. A limit in the domain or on a face has likelihood at most the
supremum at $h$ on the same side, since face points are limits of domain points on that side. Divergence with $u\le s$ is
impossible with two free coordinates: when $u=\chi$ or $u=\psi$ is bounded and another coefficient is held, only one
coefficient can diverge. With $u\ge s$ the Poisson bound is itself a limit at $h$. With one free coordinate a
divergent sequence has likelihood tending to zero.

So $A(h^\ast)=B(h^\ast)$ for some $h^\ast$ strictly between, and this is the global supremum. By fact 3 it exceeds the values on the
separator, on the faces and at Poisson laws. The dichotomy then gives a maximizer in the domain on each side, off the
separator. Their parameters differ, so their laws differ by five-probability recovery. $\square$

| Free | separator | tie near | the two fits near the tie |
|---|---|---:|---|
| `psi` | $\psi=5$ | $\chi=0.2492$ | $\psi=0.49$ and $24$ |
| `chi` | $\chi=5$ | $\psi=0.3899$ | $\chi=0.73$ and $19.7$ |
| `lambda` | $\lambda=-16.8$ | $\psi=0.18$ | $\lambda=-27.5$ and $-12.6$ |
| `chi`, `psi` | $\psi=3$ | $\lambda=-5.015$ | $(\chi,\psi)=(9.3,0.5)$ and $(24.1,13.1)$ |
| `lambda`, `psi` | $\psi=4$ | $\chi=0.3708$ | $(\lambda,\psi)=(-2.55,0.66)$ and $(0.83,47)$ |
| `lambda`, `chi` | $\chi=16$ | $\psi=0.0274$ | $(\lambda,\chi)=(0.89,1.3)$ and $(-0.54,86)$ |

These decimals are numerical and not used in the proof.

### How the three facts are enclosed

**Cells.** On a polytope with vertices $q$ and any interior point $c$,
$$
\ell\le\max_q\Bigl\{\sum_i\log I(\lambda_q+x_i,\chi_q,\psi_q+2)-n\,T_c(q)\Bigr\}-\sum_i\log x_i!,
$$
where $T_c$ is the tangent plane of $\log I$ at $c$. The first sum is convex and $\log I\ge T_c$. This needs Bessel functions
only at points, and its error is second order in the cell size. For two free coordinates a cell is bounded by two values
of $m$, two of $u$ and possibly two of $h$. It is the convex hull of its corners, since for fixed $m$ the relation
$2\lambda=\psi m-\chi/m$ is linear in the other two coordinates. Fact 3 uses the same idea reversed: over an interval of $h$ the posterior terms lie above
their tangents and $\log I(\lambda,\chi,\psi)$ lies below its chord.

**Small and large modes.** For $m$ at most $m_0$ and $u$ in a short interval, all laws lie stochastically below one GIG law, so
$p_k\le P(N\ge k)$ under that law. For large $m$ use $p_k\le P(N\le k)$ under a lower law. With $\psi$ held
and $\chi\to0$ the first bound fails near $\lambda=0$. There the sample has no zeros, so for $\chi\le c$ use
$I(\lambda+k,\chi,\psi+2)\le I(\lambda+k,0,\psi+2)$ and $I(\lambda,\chi,\psi)\ge I(\lambda,c,\psi)$.

**The concentrated end.** With two free coordinates $u$ must also run to infinity. Let $\mu$, $v$ and $m_4$ be the mean,
variance and fourth central moment of $W$. The density of $\log W$ is $e^{-U}$ with $U''=(\chi/w+\psi w)/2$. This is
at least $\psi w/2$ and at least $\omega=\sqrt{\chi\psi}$. The Brascamp-Lieb inequality for $W$ and $(W-\mu)^2$ gives
$$
v\le\frac{2\mu}{\psi},\quad v\le\frac{\mu^2}{\omega-1},\quad
m_4\le v^2+\frac8\psi(\mu v+m_3),\quad m_4\le v^2+\frac4\omega(\mu^2v+2\mu m_3+m_4),
$$
with $|m_3|\le\sqrt{vm_4}$. Also $\log W$ has Gaussian tails with variance parameter $1/\omega$ around its mean, which lies in
$[\log\mu-1/(2\omega),\log\mu]$. Three bounds follow.

* $p_k\le e^{-\mu}\mu^k/k!+v$, since the second derivative of the Poisson mass in its mean is at most 2 in absolute value.
* $p_k$ is at most the integral of the Poisson mass against the Gaussian tails, in layers of $|\log w-\log\mu|$.
* Let $C_{k,r}(\mu)$ be the $r$-th derivative of the Poisson mass divided by the mass, and $\ell_P(\mu)$ the Poisson log likelihood.
  By Jensen's inequality and Taylor's formula, with $c_r$ the sample mean of $C_{x_i,r}(\mu)$ and $K$ a bound on the fourth
  derivative of $n^{-1}\sum_ie^{\mu-w}(w/\mu)^{x_i}$ in $w$,
  $$
  \ell\le\ell_P(\mu)+n\log\Bigl(1+\frac{c_2^+v}2+\frac{|c_3|\sqrt{vm_4}}6+\frac{Km_4}{24}\Bigr).
  $$

They are evaluated on intervals of $\mu$. When $\psi$ is held, $\omega$ is a poor bound for the curvature. There $W$ is first
restricted to $w\le\mu e^{3/2}$, where $U''\ge\chi/(2\mu e^{3/2})$. The discarded mass is at most $e^{-9\omega/8}$ and is
added to each $p_k$. This changes the mean by less than one percent.

**Bessel values.** `arb` evaluates $K_\nu(z)$ at exact midpoints. The radii are added using
$|\partial_\nu\log K_\nu|,|\partial_z\log K_\nu|\le(3|\nu|+2)/z+1$. For $\nu\ge0$ both derivatives are at most $E\cosh t$ under the
density proportional to $e^{\nu t-z\cosh t}$, which equals $\nu/z+K_{\nu-1}(z)/K_\nu(z)$, and nonnegative variance of a GIG law gives
$K_{\nu+1}/K_\nu\le(2\nu+2)/z+1$ for every real $\nu\ge-1$.

## Every maximizer: one free coordinate

**Theorem 2.** With one free coordinate $\ell$ has finitely many stationary points. A finite procedure with exact real
comparisons finds them, and hence every maximizer.

*Proof.* $\ell$ is analytic and not constant, since a positive count makes it tend to $-\infty$ as $\psi\to\infty$, as
$\chi\to\infty$ and as $\lambda\to\pm\infty$. Only an accumulation of stationary points at an end has to be excluded. At those infinite
ends, stochastic order gives a computable cutoff beyond which $\ell$ is below its value at a chosen point.

This leaves $\psi\to0$ and $\chi\to0$. If the limit is not a face then $\ell\to-\infty$ and the same cutoff applies. At a
face let $z$ be the free coefficient and $r=|\lambda|>0$. The small-argument expansion of $K_\nu$ writes the prior normalizer,
and for free $\chi$ also the posterior ones, as convergent power series in $z$, $z^{r}$ and, for integer $r$, $z^r\log z$, with
nonzero constant term. So $\ell'$ is a convergent series of terms $z^\alpha(\log z)^j$ with exponents in a discrete set. Not all coefficients vanish, as
$\ell$ would then be constant. Search for the first nonzero one. A computable remainder bound then gives $\varepsilon$ with no zero of $\ell'$ in $(0,\varepsilon]$.

On the remaining compact interval, cover by complex discs on which $\ell'$ is analytic with no zero on the circles. Contour integrals
give the monic polynomial with the zeros of $\ell'$ in each disc, and Sturm's method isolates the real ones. Compare the
finitely many values, together with the face value to decide attainment. $\square$

## Every maximizer: index held

**Theorem 3 (scale).** For every $k$ and all parameters, replacing $W$ by $tW$ gives
$$
\frac{d}{d\log t}\log p_k=k-M_k,\qquad \frac{d^2}{d(\log t)^2}\log p_k=\mathrm{Var}_k-M_k<0 \qquad\text{at }t=1 .
$$
So for given $\lambda$ and $\omega=\sqrt{\chi\psi}$ there is exactly one best scale, and it makes the average of the $M_{x_i}$
equal to $\bar x$. If both $\chi$ and $\psi$ are free, every maximizer has fitted mean $M=\bar x$.

*Proof.* The derivatives follow from $p_k(t)=\mathrm E\,(tW)^ke^{-tW}/k!$. The Brascamp-Lieb inequality for GIG$(\nu,\chi,a)$ gives
$\mathrm{Var}(W)\le \mathrm E[2W^2/(\chi/W+aW)]<2\,\mathrm E(W)/a$. For the posterior $a=\psi+2>2$. The likelihood tends to $-\infty$
as $t\to0$ and as $t\to\infty$. At a stationary point in $(\chi,\psi)$ the average of $M_{x_i}$ is $M$ by the $\psi$ score. $\square$

Hence with $\lambda$ held all maximizers lie on the curve $M=\bar x$, parametrized by $\omega>0$:
$$
\chi=\omega r,\quad\psi=\omega/r,\quad r=\bar xK_\lambda(\omega)/K_{\lambda+1}(\omega).
$$
Let $g(\omega)$ be $\ell$ on this curve, $\ell_P$ the Poisson log likelihood at $\bar x$, and $s^2$ the sample variance
with divisor $n$.

**Lemma.** As $\omega\to\infty$,
$$
g(\omega)-\ell_P=\frac{n(s^2-\bar x)}{2\omega}+O(\omega^{-2}),
$$
and if $s^2=\bar x$ then $g(\omega)-\ell_P=-\dfrac{n\bar x^2}{4\omega^2}+O(\omega^{-3})$.

*Proof.* Laplace's method gives $v=\bar x^2/\omega+O(\omega^{-2})$, $m_3=3\bar x^3/\omega^2$ and
$m_4=3\bar x^4/\omega^2$ up to $O(\omega^{-3})$. Higher central moments are $O(\omega^{-3})$. With $C_r=C_{k,r}(\bar x)$,
$$
\log\frac{p_k}{e^{-\bar x}\bar x^k/k!}=\frac v2C_2+\frac{m_3}6C_3+\frac{m_4}{24}C_4-\frac{v^2}8C_2^2+O(\omega^{-3}).
$$
The mean of $C_2$ over the sample is $c_2=(s^2-\bar x)/\bar x^2$, and that of $C_1$ is zero. The generating function
$\sum_rC_rt^r/r!=e^{-t}(1+t/\bar x)^k$ gives $C_2^2=C_4+4C_3/\bar x+2/\bar x^2$ plus multiples of $C_1$ and $C_2$. If
$c_2=0$ the second-order term per observation is
$$
\frac{\bar x^4}{\omega^2}\Bigl\{\frac{c_3}{2\bar x}+\frac{c_4}8-\frac18\Bigl(c_4+\frac{4c_3}{\bar x}+\frac2{\bar x^2}\Bigr)\Bigr\}
=-\frac{\bar x^2}{4\omega^2}.\qquad\square
$$

**Theorem 4.** With only $\lambda$ held there are finitely many maximizers. A finite procedure with exact real comparisons
finds them.

*Proof.* $g$ is analytic on $(0,\infty)$. As $\omega\to\infty$ it has an asymptotic series in $1/\omega$ that may be differentiated,
and by the Lemma one of its first two coefficients is nonzero. So $g$ is not constant, and a computable remainder bound gives a
cutoff beyond which $g'\ne0$.

As $\omega\to0$ there are two cases. If $\lambda>0$ or $\lambda<-1$ the curve ends at a face point with finite mean $\bar x$. There $g$ is a
convergent series in products of integer powers of $\omega$ and $\omega^{|\lambda|}$, with positive exponents after the constant, and logarithms when $\lambda$ is an integer. As $g$ is not constant, the first nonzero
term of $g'$ gives a computable cutoff, as in Theorem 2. If $-1\le\lambda\le0$ then $W\to0$ in probability along
the curve or its mass escapes to $0$ and $\infty$, so every positive count has $p_k\to0$ and $g\to-\infty$. On the compact interval that remains
use the disc argument of Theorem 2. Finally compare the values at the stationary points with the face and
Poisson likelihoods to decide attainment. $\square$

## Every maximizer: index free, one shape held

**Theorem 5.** Let $\lambda$ be free and exactly one of $\chi,\psi$ held. Suppose the maximum is attained, and exclude the samples with
$$
s^2=\bar x\quad\text{and}\quad \frac1n\sum_ix_i(x_i-1)(x_i-2)=\bar x^3-\tfrac32\bar x^2\ (\chi\text{ held}),\quad
\bar x^3+\tfrac32\bar x^2\ (\psi\text{ held}).
$$
Then the maximizers form a finite union of points and analytic arcs.

*Proof.* First, maximizers do not approach the Poisson end. Near it let $\mu$ and $v$ be the mean and variance of $W$. Now $m_3=\gamma v^2$ to
leading order, with $\gamma=2/\mu$ when $\chi$ is held and $\gamma=4/\mu$ when $\psi$ is held. The expansion in the Lemma becomes
$$
\frac{\ell-\ell_P}n=-\frac{(\mu-\bar x)^2}{2\bar x}+\frac{s^2-\bar x}{2\bar x^2}v+cv^2+\cdots,\qquad
c=\frac{c_3}6\Bigl(\gamma-\frac3{\bar x}\Bigr)-\frac1{4\bar x^2},
$$
where $c$ matters only if $s^2=\bar x$, and then the omitted terms are of smaller order than $(\mu-\bar x)^2+v^2$. In
that case $c_3=\bar x^{-3}n^{-1}\sum x_i(x_i-1)(x_i-2)-1$, so the excluded samples are those with $s^2=\bar x$ and $c=0$. Otherwise let the first nonzero coefficient of $v$ be
negative. Then $\ell<\ell_P$ near the Poisson end, while a maximum is at least $\ell_P$. If it is positive, the supremum
exceeds $\ell_P$, but $\ell$ tends to at most $\ell_P$ there.

By the dichotomy the maximizers, with any face maximizers added, form a compact set. On a bounded range of $\lambda$ and of the free coefficient,
including its face, $\ell$ is definable in $\mathbb R_{\mathrm{an},\exp}$: small-argument Bessel functions are built from analytic
functions and $c^{\lambda}=e^{\lambda\log c}$. This structure is o-minimal, so the set has finitely many cells. It has empty interior,
since $\ell$ is analytic and not constant. $\square$

This is a finiteness statement, not a search with a proved stopping rule.

**What would complete it.** If $\partial_\lambda^2\ell<0$ at every joint stationary point then there are no arcs. Near a point of an arc
the arc would be a graph $\lambda(u)$ over the free coefficient $u$. The implicit function theorem continues it, with $\ell$ constant and
maximal, for increasing $u$ without end. That contradicts compactness. Here
$\partial_\lambda^2\ell=\sum_i\{\mathrm{Var}_{x_i}(\log W)-\mathrm{Var}(\log W)\}$.

**Lemma.** The variance of $\log W$ under GIG$(\nu,\chi,a)$ depends on $|\nu|$ and $z=\sqrt{\chi a}$ only, and decreases strictly in
each. So the term of count $k$ is negative when $|\lambda+k|\ge|\lambda|$, that is when $k=0$ or $k\ge-2\lambda$. In particular
$\partial_\lambda^2\ell<0$ everywhere on $\lambda\ge0$.

*Proof.* Up to a shift $T=\log W$ has density proportional to $e^{\nu t-z\cosh t}$, and $\nu\to-\nu$ reflects it. Let $f$ be
this density and $b$ its mean.

*In $\nu>0$.* The derivative of the variance is the third central moment. Here $b>0$, and
$\log\{f(b+s)/f(b-s)\}=2\nu s-2z\sinh b\sinh s$ is strictly concave on $s>0$ and zero at $s=0$. So $d(s)=f(b+s)-f(b-s)$ changes sign at
most once, from plus to minus, at some $s_0$. As $\int_0^\infty s\,d(s)\,ds=0$, it does change, and
$\int_0^\infty s^3d(s)\,ds=\int_0^\infty s(s^2-s_0^2)d(s)\,ds<0$.

*In $z$.* Integration by parts gives $\mathrm{Cov}(T,\sinh T)=1/z$, and $\partial_zb=-\mathrm{Cov}(T,\cosh T)$. Hence
$\partial_z(\log z+b)=-\mathrm{Cov}(T,e^{-T})>0$ and $\partial_z(\log z-b)=\mathrm{Cov}(T,e^{T})>0$. So $ze^{b}$ and $ze^{-b}$ increase, and
$z\cosh(b+s)$ increases in $z$ for every $s$. After centering at the means, the log ratio of the density at a larger $z$ to that at a smaller
$z$ is therefore strictly concave. Two centered densities with this property differ in sign as minus, plus, minus, so the
first has the smaller variance.

For the posterior $z$ rises from $\sqrt{\chi\psi}$ to $\sqrt{\chi(\psi+2)}$. $\square$

Only counts with $0<k<-2\lambda$ can contribute positively. The inequality at stationary points with $\lambda<0$ is unproved.

*Numerics.* The check draws 400 random parameters for each held coordinate, with $\lambda\in(-10,10)$, and maximizes
$\partial_\lambda^2\ell$ by linear programming over all nonnegative weights on 23 counts up to 2000 that make the point stationary. The
largest value was negative in all 364 and 368 feasible cases.

## Everything free

**Open.** What is proved:

* Every maximizer has fitted mean $\bar x$ (Theorem 3). For each $(\lambda,\omega)$ the scale is unique.
* There is no held value to tune, so the ties above do not transfer. A tie for an integer sample would be an exact coincidence between
  two transcendental values. Neither a tie nor its impossibility is proved.

*Numerics.* Two separated local maxima do occur. Newton's method gives

| sample | first local maximum | second local maximum |
|---|---|---|
| $0^1\,1^8\,12^{32}\,100^2$ | $\ell=-157.0438$ at $\lambda=0.893$ | $\ell=-157.4285$ at $\lambda=-1.532$ |
| $0^1\,1^{18}\,12^{64}\,100^5$ | $\ell=-325.6973$ at $\lambda=0.078$ | $\ell=-325.6685$ at $\lambda=-1.018$ |

The gamma-like fit wins in the first sample and the inverse-gamma-like fit in the second. This suggests ties for real weights, and that
no argument valid for all weights can prove uniqueness. These values are not rigorous.

## Simple samples

An all-zero sample has no fit. With two or more coordinates free, a constant sample and a sample on two adjacent counts have no fit either, by the
Lean attainment theorem. All six tying samples have three or more counts, or two counts that are not adjacent.

## What stays open

1. For `lambda` with one of `chi`, `psi`: a procedure that lists every maximizer. It lacks the inequality above for $\lambda<0$, a stopping rule at the
   faces, and the exceptional Poisson contact.
2. Everything free: uniqueness for integer samples.

## Reproduce

```sh
OMP_NUM_THREADS=1 python3 dev/research/seven-families/sichel_uniqueness_check.py
```

It needs `python-flint`, and `mpmath`, `numpy` and `scipy` for the self test and the numerics. It takes about half a minute. Any
failed inequality raises an error.
