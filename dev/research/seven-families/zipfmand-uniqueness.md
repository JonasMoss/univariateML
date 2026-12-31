# Zipf-Mandelbrot: uniqueness of the global fit

The law has mass $p_k=(k+v)^{-s}/Z$ on ranks $1,\dots,N$, with $s$ real and $v>-1$.
This note treats the four regimes with $v$ free, for [issue 176](https://github.com/JonasMoss/univariateML/issues/176).
A free $N$ equals the sample maximum, so they reduce to $v$ alone and to $(s,v)$ jointly, at fixed $N$.

| Regime | Verdict | Reason |
|---|---|---|
| $s$ held | settled by a tie | [Theorem 1](#1-power-held) with the finite procedure in [Theorem 2](#finite-procedure) |
| $N$ and $s$ held | settled by a tie | the same sample and procedure |
| all free | **open** for $N\ge4$ | real weights can tie. No tied integer sample is known, and none is ruled out |
| $N$ held | **open** for $N\ge4$ | the same |

Let $n_k$ be the counts, $n=\sum_kn_k$ and $f_k=n_k/n$. Write $\ell_f(p)=\sum_kf_k\log p_k$ and let $u$ be the
uniform law. For $s\ne0$ and $N\ge3$ the law determines $(s,v)$, and for $s\ne0$ held and $N\ge2$ it determines $v$
([Lean](../../lean/UnivariateML/Family/ZipfMandelbrotShape.lean)). The likelihood extends continuously to the
compactified parameter spaces ([held power](../../lean/UnivariateML/Family/ZipfMandelbrotShift.lean),
[joint](../../lean/UnivariateML/Family/ZipfMandelbrotJoint.lean)).
[zipfmand_uniqueness_check.py](zipfmand_uniqueness_check.py) runs every computation cited here in about a second.

## 1. Power held

**Theorem 1.** Take ten observations: one at rank 1, five at rank 2 and four at rank 5. For some real $s$ in
$(-0.205,-0.19)$ the likelihood at held $s$ has two different global maximizers, one with $v<-2/5$ and one with
$v>-2/5$. This holds with $N$ free and with $N=5$ held.

*Proof.* Here $N=5$. Let $A(s)$ and $B(s)$ be the suprema of the log likelihood over $v\le-2/5$ and $v\ge-2/5$.
Since $s<0$ and rank 1 occurs, the likelihood tends to zero as $v\to-1$. As $v\to\infty$ the law tends to $u$. With
$t=(v+1)/(v+2)$ the likelihood is jointly continuous in $(s,t)$ for $s<0$ and $t\in[0,1]$, so $A$ and $B$ are
continuous. Ball arithmetic proves three facts.

1. For every $s\in[-0.205,-0.19]$ the shift $v=15/4$ has a larger likelihood than $v=-2/5$ and than $u$.
2. At $s=-0.205$, $A(s)<\ell(s,15/4)\le B(s)$.
3. At $s=-0.19$, $B(s)<\ell(s,-0.93)\le A(s)$.

The suprema in 2 and 3 are bounded by covering the whole interval of $t$, endpoints included. By the intermediate
value theorem $A(s)=B(s)$ for some $s$ in between. By 1 this common value exceeds the likelihood at $v=-2/5$ and both
limits. So each supremum is attained at a finite shift strictly on its own side. The two laws differ since $s\ne0$. $\square$

Numerically $s\approx-0.19998041$, with $v\approx-0.92972$ and $v\approx3.74648$. The held value is a real number
given by a crossing. No tie at a rational $s$ is claimed.

### Finite procedure

**Theorem 2.** Let $s\ne0$ be held and $N\ge2$. Unless $s=-1$, $N$ is odd and every observation equals $(N+1)/2$, the
score in $v$ has at most $(N-1)(2^N-1)-1$ zeros in $(-1,\infty)$, and finitely many real comparisons find them all.
In the exceptional case every $v$ is a maximizer.

*Proof.* Put $\Pi(v)=\prod_k(k+v)$. Up to the nonvanishing factor $-s/(Z\Pi)$ the score is
$$
F(v)=\sum_{j=1}^N(j+v)^{-s}P_j(v),\qquad
P_j(v)=\Pi(v)\Bigl(\sum_k\frac{f_k}{k+v}-\frac1{j+v}\Bigr).
$$
Each $P_j$ is a polynomial of degree at most $N-2$, as the leading terms cancel. Take a sum
$\sum_{j\le m}(v+j)^\alpha R_j$ with polynomials $R_j$ and let $e=\deg R_m+1$. Divide by $(v+m)^\alpha$ and
differentiate $e$ times. This removes the last term. Since
$$
\frac{d}{dv}\frac{(v+j)^\alpha}{(v+m)^{\alpha}}R
=\frac{(v+j)^{\alpha-1}}{(v+m)^{\alpha+1}}\bigl[\alpha(m-j)R+(v+j)(v+m)R'\bigr],
$$
multiplying by $(v+m)^{\alpha+e}$ leaves a sum of the same form with $m-1$ terms, exponent $\alpha-e$ and degrees
raised by at most $e$. After $N-1$ rounds one polynomial times a power remains. By Rolle's theorem each derivative
lowers the number of zeros by at most one. The successive values of $e$ are at most $(N-1)2^i$ and the last degree is
at most $(N-1)2^{N-1}-1$, which gives the stated bound. If some round ends in the zero function, then the quotient at its
start is a polynomial of degree below $e$. Stop there and use its zeros. If that polynomial is zero too, go back one round.
The bound still holds unless this leads back to $F\equiv0$. Terms with $R_j\equiv0$ are dropped.

To find the zeros, go back up the chain. Between consecutive zeros of its derivative each function is strictly
monotone, so its signs at those points and its limits at the two ends decide whether there is a zero, and
bisection locates it. Comparing the likelihood at the zeros of $F$ with the two limits gives every maximizer.

It remains to see when $F\equiv0$. Then the likelihood is constant in $v$, so it equals its limit $N^{-n}$. Let
$x_k=k-(N+1)/2$ and $t=1/(v+(N+1)/2)$. For $0<t<T=2/(N-1)$,
$$
\frac1N\sum_k(1+x_kt)^{-s}=\prod_k(1+x_kt)^{-sf_k}. \tag{1}
$$
Both sides are analytic on $(-T,T)$, so (1) holds there. Let $t\to T$, where $1+x_1t\to0$, and $t\to-T$, where
$1+x_Nt\to0$.

* If $s>0$ the left side diverges like $(1+x_1t)^{-s}$ at $T$, which forces $f_1=1$. At $-T$ it forces $f_N=1$. Impossible.
* If $s=-a<0$ the left side has positive limits, so $f_1=f_N=0$. The right side is then analytic at $T$, and
  the left side is analytic there apart from $(1+x_1t)^a/N$, so $a$ is a positive integer. By symmetry of the $x_k$ the
  left side is $Q(t)=1+\sum_{j\ge2\text{ even}}\binom ajN^{-1}\sum_kx_k^jt^j\ge1$ for all real $t$. If $f_k>0$ for some $x_k\ne0$,
  follow (1) from $t=0$ to the nearest zero $-1/x_k$ of the right side. That contradicts $Q\ge1$. So all
  observations have $x_k=0$, the right side is $1$, and $Q\equiv1$ forces $a=1$.

Conversely, in this case $p_{(N+1)/2}=1/N$ for every $v$. $\square$

The exceptional sample is constant. It can occur only with $N\ge3$ held above the sample maximum, and its
maximizing set is every $v>-1$, with pairwise different laws. For $s=0$ or $N=1$ all shifts give one law.

## 2. Both shapes free: what is proved

**Proposition 3.** Let $N\ge3$. If $f=u$, the only maximizing law is $u$, at $s=0$ and every $v$. If $f\ne u$, no
maximizer has $s=0$, and laws attaining the maximum have a common entropy: $\ell_f(p)=-H(p)$.

*Proof.* The first claim is Gibbs' inequality. If $s=0$ is a maximizer for one $v$ then $u$ is a maximal law, so the
slope in $s$ at $0$ vanishes for every $v$: $\sum_k(f_k-1/N)\log(k+v)=0$ for all $v$. The functions $\log(k+v)$ are
linearly independent, so $f=u$. At a stationary point $\sum_k(f_k-p_k)\log(k+v)=0$, and $\log p_k$ is affine in
$\log(k+v)$. Hence $\ell_f(p)=\sum_kp_k\log p_k$. $\square$

**Theorem 4.** For $N=3$ an attained maximum has one law. Unless $f=u$ it also has one pair $(s,v)$. This holds for all
real frequencies.

*Proof.* Let $f\ne u$. The map from $\{s\ne0,v>-1\}$ to the open triangle of positive laws is continuous and injective,
so its image is open by invariance of domain. By Proposition 3 a maximizer has $s\ne0$, so it is a local maximum of
the strictly concave function $\ell_f$ on the open triangle. The gradient vanishes there only at $p=f$. $\square$

So with $N=3$ a nonuniform sample attains its maximum exactly when $f$ itself is a law of the family with positive masses.

**Theorem 5 (finitely many winners).** Let $N\ge3$, $f\ne u$, the sample nonconstant and $f_1+f_N>0$. Then at most
finitely many pairs $(s,v)$ attain the maximum. With $N$ free this covers every nonconstant, nonuniform sample with $N\ge3$.

*Proof.* Let $M(v)=\max_s\ell_f(s,v)$. The maximum over $s$ is attained and unique as the sample is nonconstant. $M$ is
definable in the real exponential field, which is o-minimal, so its maximizing set is a finite union of points and
intervals. We exclude intervals. In the variable $t$ of (1), use the statistic $\log(1+x_kt)/t$, equal to $x_k$ at
$t=0$, with a real coefficient $\theta=st$. The maximum over $\theta$ is analytic on $(-T,T)$ by strict concavity
and the implicit function theorem. If $M$ is constant on an interval, it is therefore constant on all of $(-T,T)$.
Replacing $t$ by $-t$ reverses the ranks, so we may assume $f_1>0$.

Now let $z=1+v\to0$ along the fitted $s=s(v)$. As $M$ is constant, the score in $v$ vanishes for all $v$, so
$$
p_1-f_1=z\sum_{k\ge2}\frac{f_k-p_k}{k-1+z}=O(z),\qquad
\sum_{k\ge2}(f_k-p_k)\log(k-1+z)=(p_1-f_1)\log z=O(z|\log z|).
$$
So $p_1\to f_1\in(0,1)$. For $s<0$, $p_1/p_N=((N-1+z)/z)^s\ge p_1$ gives $|s|=O(1/|\log z|)$. For $s>0$, $p_2$ is the largest mass after
$p_1$, so it stays away from zero, and $p_1/p_2=((1+z)/z)^s$ gives the same bound. Thus $s\to0$. Conditional on $k\ge2$
the law is an exponential family in $\log(k-1+z)$, so for a constant $c$ and with $V>0$ the variance of $\log(k-1)$
over $k=2,\dots,N$ under equal weights, the second display reads
$$
c+(1-f_1)sV(1+o(1))+O(z|\log z|)=0 .
$$
Hence $c=0$ and $s=O(z|\log z|)$. Then $p_1/p_2\to1$, the fitted law tends to $u$, and $M\equiv-\log N$. But
$\ell_f(0,v)=-\log N$, so $s=0$ is a maximizer, which contradicts Proposition 3. $\square$

This is a finiteness result. It gives no bound on the number of winners and no search with a proved stopping
time. The remaining case has $N$ held and neither end rank observed.

**Theorem 6 (real weights tie).** For $N=8$ there are real frequencies $f$, with $f_1,f_8>0$, that have two different global
maximizers, one with $v<-2/5$ and one with $v>-2/5$.

*Proof.* Let $f^*$ be the frequencies of the counts $(6,0,6,7,0,0,0,4)$ and let $p,q$ be the laws at
$$
(s,v)=(0.1623,-0.9873),\qquad(1.6735,6.1182).
$$
Let $\mathcal B$ be the set of all laws with $v=-2/5$, any real $s$, together with the limits of the family that give
rank 1 positive mass: the geometric laws of either orientation, the laws $(a,b,\dots,b)$, and the atom at 1.
Ball arithmetic proves
$$
\sup_{\mathcal B}23\,\ell_{f^*}\le-46.2249<-46.1983<23\min\{\ell_{f^*}(p),\ell_{f^*}(q)\}.
$$
The first two suprema are over one concave coordinate each, bounded by a tangent at a point left of the maximizer.
The third is explicit.

Follow the path $p\to f^*\to q$ along two segments. On the first, $f\mapsto\ell_f(p)-\sup_{\mathcal B}\ell_f$ is concave, as
$\ell_f$ is linear in $f$. At $f=p$ it is positive by Gibbs' inequality, since $p$ is outside the closure of
$\mathcal B$. It is positive at $f^*$, hence on the segment. The same holds for $q$ on the second segment. So along the path
the best law beats all of $\mathcal B$. Limits with zero mass at rank 1 have likelihood zero as $f_1>0$.

Let $A(f)$ and $B(f)$ be the suprema of $\ell_f$ over $v<-2/5$ and $v>-2/5$. Each is a finite supremum of linear functions,
so it is convex and lower semicontinuous, and a convex function on a segment is upper semicontinuous. Hence $A$ and
$B$ are continuous along the path. At $f=p$ we have $A>B$ and at $f=q$ we have $B>A$, so $A=B$ at some point.
The common value exceeds $\sup_{\mathcal B}$ and the limits. By compactness both suprema are attained, at finite $(s,v)$ with $v$ strictly on
its own side. Both have $s\ne0$, as $u\in\mathcal B$. So the laws differ. $\square$

Numerically the crossing on this path is $0.98597f^*+0.01403p$, and the tied laws have
$(s,v)\approx(0.16226,-0.98734)$ and $(1.6058,5.7495)$. The frequencies there are real numbers found by continuity.
**This is not an integer tie.** It has two consequences.

* Uniqueness for integer samples cannot follow from real analysis of the likelihood alone. A proof must use that the
  frequencies are rational.
* Rational frequencies are dense and $A$ and $B$ are continuous near the crossing. So integer samples exist whose best
  fits on the two sides differ by as little as desired in mean log likelihood, with either side winning.

## 3. Both shapes free: the open integer question

For $N\ge4$, can one integer sample have two different maximizing laws? The results below only narrow it.

**Entropies must agree.** By Proposition 3 a tie between $p$ and $q$ needs $H(p)=H(q)$. The counts drop out of this
condition. They return only through the stationarity equations and the global comparison.

**Proposition 7 (rational parameters).** Let $s$ and $v=a/b>-1$ be rational, with $s\ne0$, $b\ge1$ and $\gcd(a,b)=1$.
Suppose $(s,v)$ maximizes the likelihood of an integer sample on $N\ge3$ ranks.

1. For every prime $\ell$, $\sum_k(f_k-p_k)\,\nu_\ell(bk+a)=0$, where $\nu_\ell$ is the exponent of $\ell$.
2. If a prime $\ell\ge N$ divides $bk+a$ then $p_k=f_k$.

*Proof.* The score in $s$ gives $\sum_k(f_k-p_k)\log(bk+a)=0$, as $\log b$ has coefficient $\sum_k(f_k-p_k)=0$. The $p_k$ are algebraic and logarithms of
distinct primes are linearly independent over the algebraic numbers by Baker's theorem. This is 1. In 2, $\ell$ does not
divide $b$, as it would then divide $a$. If it also divided $bj+a$ with $j\ne k$ it would divide $k-j$, but $0<|k-j|<N\le\ell$. So
$\nu_\ell$ is nonzero at rank $k$ only. $\square$

**Corollary 8.** Let $(s,a/b)$ and $(r,c/d)$ be rational pairs with different laws, $s,r\ne0$, both fractions in lowest
terms. If at least three ranks $k$ have both a prime at least $N$ dividing $bk+a$ and a prime at least $N$ dividing $dk+c$, then the two pairs do
not tie on any integer sample.

*Proof.* At those ranks $p_k=f_k=q_k$. But $\log p_k-\log q_k=-s\log(k+v)+r\log(k+w)+C$ has derivative in $k$ with numerator
$-s(k+w)+r(k+v)$. This is linear and not identically zero, as the laws differ. So $p$ and $q$ agree at no more than two ranks. $\square$

This settles nothing for small shifts with small denominators, where few of the $bk+a$ have a large prime factor. It also says
nothing about irrational parameters.

**Numerical search.** Over 274,176 laws with rational $s$ (denominators to 3, size to 8) and $v$ (denominators to 6, size to 20) on
4 to 20 ranks, no two on the same number of ranks have entropies within $10^{-16}$ in extended precision. This is floating-point evidence for these laws
only.

**Why a tie is not expected.** This is a parameter count and not a proof. For a transcendental $v$ and an irrational $s$, the $2N$
numbers $\log(k+v)$ and $s\log(k+v)$ should be linearly independent over the rationals. By
[Schanuel's theorem](../../lean/UnivariateML/Generic/Schanuel.lean) they and their exponentials then generate a field of
transcendence degree at least $2N$. The $2N+2$ generators satisfy two score equations when $f$ is rational, which leaves exactly $2N$.
For two laws there are $4N+4$ generators, four score equations and the tie, which leaves $4N-1<4N$. To turn this into a proof one
must show that the equations stay independent under every possible relation between the two sets of logarithms. That is not done here.
The count also breaks down when $v$ is algebraic and $s$ is rational for both laws. There the question becomes whether two algebraic laws of the
family can have the same entropy, prime by prime. Proposition 7 handles part of it. A complete answer needs a statement
about large prime factors that covers every $N$ and algebraic shifts of every degree, or an explicit coincidence.

## 4. What stays open

* Whether an integer sample with $N\ge4$ can tie two laws when both shapes are free. This keeps **all free** and **$N$ held** open.
* A finite procedure for the joint fit. Theorem 5 only bounds the winners by a finite, unspecified number.
* Real-weight ties are proved at $N=8$ only. Uniqueness for real weights at $N=4$ is neither proved nor refuted.

## Running the check

```
OMP_NUM_THREADS=1 python3 dev/research/seven-families/zipfmand_uniqueness_check.py
```

It needs `python-flint`, `mpmath` and `numpy`. Lines ending in PROVED rest on ball arithmetic at 160 bits, and the script stops
if a check fails. The line about the flat set checks examples in exact arithmetic. Lines marked numerics prove nothing.
