# When upper roots buy something

Use the [ordinary likelihood theorem (UR)](upper-roots.md), with
$H=\|\sqrt q-\sqrt p\|_2$, $S=\{p>0\}$ and $L=Q(S^c)$.
The old two-sided tests (U-S) and (U-H) require
$\sup_{H\le r} L=o(r^2)$. A single path with $H^2\asymp L\downarrow0$
defeats that requirement for every choice of tangent. All examples
below have such a path. The last also violates the observed envelope.

## First pass through the table

The [proof index](ur-screen.csv) uses record numbers in [settings.csv](settings.csv)
counting the header as 1. Regenerate with python3 ur_screen.py and verify
with python3 ur_screen.py --check. Assignments are manual. The [continuous follow-up](ur-continuous.md) adds further records to the index. The [earlier screen](screen.md)
already has 378 open branches under its guards, so this pass looks at
support changes outside that pool.

| Records | Model and guard | Truth used | Smallest $\rho$ |
|---|---|---|---|
| 878, 879 | Skellam, both rates free, exactly one zero | Ordinary | 0 |
| 443 | COM-binomial, all free, size one, interior odds | Ordinary | 0 |
| 477, 482 | Beta-binomial endpoints | Pair face | 0 |
| 501, 502, 516, 517 | COM-binomial adjacent or endpoint pair | Pair face | 0 |
| 520 | COM-Poisson adjacent pair | Pair face | 0 |
| 530, 536, 542, 543 | Floored gamma, floored normal, discrete Weibull | Pair face | 0 |
| Outside inventory | Exponential duration with unequal recording delays | Ordinary | $1/7$ |

Pair faces use the law closure where needed. Require two positive weights
and use designs $D\ge2$ for the pair constructions with finite size.
Records can overlap in law, including two Weibull labels and the first
COM-binomial pair. These are paper applications to the fitted law and
likelihood gain. They do not regularize every original coordinate or
replace more detailed boundary results. In each row the tangent dimension
is one, so both twice the log gain over truth and $4nH^2(P,\widehat Q)$
have the same $\chi^2_1$ limit. Fits below may have measurable
$o_P(1)$ error in total log likelihood. Use the theorem's measurability
conventions throughout.

## Skellam at a Poisson law

Let $X=N_a-M_b$ for independent Poisson counts, with truth $(a_0,0)$,
$a_0>0$. Negate observations for the other face. Write $p_a$ for the
Poisson pmf. On $S=\{0,1,\ldots\}$,
$$
 q_{a,b}(k)=p_a(k)e^{-b}\sum_{j\ge0}
 \frac{(ab)^j}{j!(k+1)\cdots(k+j)}
 \le p_a(k)\exp\{b(a/(k+1)-1)\}=u^2(k).
$$
Replacing each factor by $k+1$ preserves the first two terms.
Locally the excess is at most $C b^2 p_a(k)$ by the exponential series.
Condition on $M_b=1$ and bound the probability of larger counts to get
$L=e^{-a}b+O(b^2)$.

Small Hellinger balls are local. The modulus of the characteristic
function at $\pi$ is $e^{-2(a+b)}$, so the rates stay bounded.
Every subsequential limit has the true law, forcing $b=0$ and $a=a_0$.
Hence $H\le r$ gives $b=O(r^2)$ by leakage and $a-a_0=O(r)$ by the
zero cell, where $q(0)=e^{-a}+O(b)$. At fixed $a_0$ the observed
density ratio differs from one uniformly by $O(b)$, so
$H^2=L+O(b^2)$.

Take $T$ spanned by $g(k)=\sqrt{p_{a_0}(k)}(k/a_0-1)$ on $S$,
zero elsewhere. With $w=(a-a_0)g$, Taylor expansion gives
$$
 |2(u-\sqrt p)-w|\le Cr^2(1+k^2)\sqrt{A^k/k!}.
$$
Indeed this factor without $r^2$ bounds the first $b$ and second $a$
derivatives locally for $A$ above the local rates. It is square summable.
The integrated excess is $O(r^4)$, and $\log u^2+\log k!$ is linear
in $1,k,1/(k+1)$, giving VC-subgraphs. Actual trials
$(a_0+t/\sqrt n,0)$ reach $tg$ by the same expansion.

**Global fit.** The empirical pmf $P_n$ converges in total variation
almost surely by cellwise convergence and unit mass. Also
$D(P_n\|P)\to0$ since the empirical cross entropy converges by the
strong law (Poisson entropy is finite) and Fatou bounds the liminf
of empirical entropy below by true entropy. Comparison with truth
therefore gives $D(P_n\|\widehat Q)\to0$ in probability, enough for
Hellinger consistency by Pinsker. The same argument localizes the
entire likelihood superlevel set of truth almost surely.

In fact the log upper bound relative to $(a,0)$ is
$nb(a P_n[1/(X+1)]-1)$. At $a_0$ the coefficient of $nb$ tends to
$-e^{-a_0}$, so it is uniformly negative nearby. Eventually the
exact maximizer is $(\bar X,0)$ almost surely. Near fits have
$n\hat b=o_P(1)$ and $\sqrt n(\hat a-\bar X)=o_P(1)$ by local
Poisson curvature, giving limiting variance $a_0$ at root-$n$ scale.
The repository already has [leakage bounds](../../../lean/Asymptotics/Families/SkellamLeakage.lean)
and a [face MLE theorem](../../../lean/Asymptotics/Families/SkellamFaceMLE3.lean).
The upper function is a short route through a shared theorem.

## One lemma for a saturated finite support

Suppose $S$ consists of $m$ positive-probability cells and the family
contains a relative neighborhood of $P$ in the simplex on $S$.
Take all vectors supported on $S$ perpendicular to $\sqrt p$ as $T$.
For **every** competing law take $u=\sqrt q$ on $S$ and
$w=\Pi_T d_Q$, where $d_Q=2(\sqrt q-\sqrt p)$. On $S$,
$$
 2(u-\sqrt p)-w=\langle d_Q,\sqrt p\rangle\sqrt p=-H^2\sqrt p .
$$
Thus $F_r=r^2\sqrt p$, the excess is zero, and the VC dimension
is at most $m$. Reach follows by normalizing
$\sqrt p+v/(2\sqrt n)$ and squaring, for each $v\in T$.

Eventually the empirical law is on the face near truth. For $L<1$,
$$
 \ell_n(P_n)-\ell_n(Q)=nD(P_n\|Q(\cdot\mid S))-n\log(1-L).
$$
This proves consistency, $n\widehat L=o_P(1)$ and root-$n$ equivalence
of the conditional probabilities to empirical frequencies. The exact
fitted law is $P_n$. If the face is only in the closure, apply the theorem
there. The original supremum agrees by continuity at $P_n$ on the observed
cells, so original near fits inherit the result. Exact attainment in the
original family can fail. The dimension in general is $m-1$.

**Ordinary example.** COM-binomial size one gives every Bernoulli law,
independently of dispersion. When size is free, a size-two competitor
with canonical odds $w2^{-\nu}$ has weights
$(1,w,w^2 4^{-\nu})$. For fixed true odds $w>0$ and $\nu\to\infty$
the conditional law is exactly right and $L\downarrow0$.
Hence $H^2=L+O(L^2)$. Holding size at one removes this witness.

**More witnesses.** In every construction below the two retained masses
differ from truth by $O(L)$, which again gives $H^2=L+O(L^2)$.
Varying the target weight supplies the neighborhood for reach.
See also the [count](../../law-closure/counts.md) and
[floor](../../law-closure/gamma.md) closure classifications.

* Beta-binomial with $(\alpha,\beta)=s(\pi,1-\pi)$, $0<\pi<1$.
  The mass at $D$ is $\pi\prod_{i=1}^{D-1}(i+s\pi)/(i+s)$,
  and at zero swap $\pi$ and $1-\pi$. Thus
  $L=2s\pi(1-\pi)\sum_{i=1}^{D-1}1/i+O(s^2)$ as $s\downarrow0$.
* COM-binomial weights $z^k {D\choose k}^{\nu}$. Keep odds $w$
  on $j,j+1$ by $z=w((j+1)/(D-j))^\nu$ as $\nu\to\infty$.
  Successive ratios to the left diverge and those to the right vanish.
  For endpoints take $z=w^{1/D}$ as $\nu\to-\infty$.
* COM-Poisson weights $\lambda^k/(k!)^\nu$. Set
  $\lambda=w(j+1)^\nu$ as $\nu\to\infty$. The right tail relative
  to cell $j+1$ is bounded by a geometric sum with ratio
  $w((j+1)/(j+2))^\nu$, and all lower cells below $j$ vanish.
* For $j-1,j$ fix $\Pr(X\ge j)=\pi$. Floor a normal of sd $s\downarrow0$
  and mean $j+s\Phi^{-1}(\pi)$, or floor $G_k/r_k$ where
  $G_k\sim\mathrm{Gamma}(k,1)$ and $jr_k$ is its $1-\pi$ quantile,
  $j\ge1$ for gamma. Since $G_k/k\to1$ in probability, $jr_k/k\to1$.
  Both latent laws concentrate at the split. For discrete Weibull
  choose survival $\pi^{(i/j)^\beta}$ at integer $i\ge0$, $j\ge1$,
  and send $\beta\to\infty$. In each case leakage is positive and
  tends to zero. Each retained cell loses at most $L$ from its side.

Locked weights require a separate reach check. In particular the argument
does not automatically include held-rate COM-Poisson.

## A continuous example that needs a positive allowance

Consider an exponential duration $Y$ of rate $a>0$ with independent
recording delays $2\tau U$ at the start and $\tau V$ at the end,
where $U,V$ are independent uniforms on $[0,1]$, independent of $Y$.
Observe $X=Y+\tau Z$, $Z=V-2U$, including negative recorded durations.
Fit $a>0,\tau\ge0$ at truth $(a_0,0)$. This is a proposed measurement
model outside the inventory. On $S=[0,\infty)$ put $p_a(x)=ae^{-ax}$.
With $M(s)=E e^{sZ}$,
$$
 q(x)=p_a(x) E[e^{a\tau Z}1_{\tau Z\le x}]
 \le p_a(x)M(a\tau)=u^2(x).
$$
Write $Z_\pm=\max(\pm Z,0)$. Integrating first in $U$ gives
$E Z_+=E[V^2/4]=1/12$, and $E Z=-1/2$ gives $E Z_-=7/12$.
For $s=a\tau\to0$,
$$
 L=E[(1-e^{sZ})1_{Z<0}]=s E Z_-+O(s^2),\qquad
 \int_S(u^2-q)=M(s)-1+L=s E Z_++O(s^2).
$$
The price of filling the density deficit near zero is just one seventh
of the mass lost to negative times, to first order.

**Ball and tangent.** As $H\to0$, $L\to0$ forces $s\to0$ by strict
monotonicity. Then $aX$ converges in law to a unit exponential while
$X$ converges to the true exponential, forcing $a\to a_0$ by medians.
Thus $H\le r$ implies $\tau=O(r^2)$. At any fixed $x>0$ eventually
$\Pr(X>x)=e^{-ax}M(s)$, which differs from $e^{-a_0x}$ by $O(r)$,
so $a-a_0=O(r)$. Take $g=\sqrt p(1/a_0-x)$ on $S$, zero elsewhere.
Taylor expansion of $u$ gives $w=(a-a_0)g$ and
$F_r=Cr^2(1+x^2)e^{-a_0x/4}$ by bounding the first $\tau$ and
second $a$ derivatives for $a$ near $a_0$. The mass inequality holds
with $\rho=1/7$ and uniform $O(r^4)$ slack. Log upper densities are
affine in $x$, and the ordinary exponential trials at $\tau=0$
reach the whole tangent line.

**Why the coefficient is sharp.** Hold $a=a_0$ and let $\tau\downarrow0$.
Then $H^2\asymp\tau$ by leakage and the matching upper order bound
(the ratio is bounded on $I=[0,\tau]$ and equals $M(s)$ elsewhere
on $S$). On $[0,\tau/2]$ the ratio is at most
$e^s\Pr(Z\le1/2)$, bounded away from one on the low side. The observed
root difference therefore has norm at least $c\sqrt\tau$ on $I$.
Every vector of norm $O(\sqrt\tau)$ in a fixed finite-dimensional
tangent space has norm $o(\sqrt\tau)$ on $I$ by absolute continuity
applied to a finite basis. This rules out even the observed part of
the old projected envelope.

For any admissible competing upper root $h$ at radius $r=H$, domination
and the mass bound give $\|h-\sqrt q\|_{2,S}^2\le\int_S(h^2-q)=O(\tau)$.
Its approximating tangent thus has norm $O(\sqrt\tau)$. The preceding
restriction argument and (UR) imply $\|h-\sqrt p\|_{2,I}=o(\sqrt\tau)$,
hence $\int_I(h^2-p)=o(\tau)$ by Cauchy–Schwarz. Consequently
$$
 \int_S(h^2-q)\ge\int_I(p-q)+o(\tau)=s E Z_++o(\tau).
$$
Indeed $u^2-q$ vanishes outside $I$ on $S$ and
$\int_I(u^2-p)=O(\tau^2)$. So $\rho\ge1/7$ is necessary.
With equal delay widths ($Z=V-U$) the identical calculation gives
$\rho\ge1$, excluding (UR) even though the same upper formula exists.

**Ordinary global likelihood.** At truth all observations are positive
almost surely. Small $a$ and large $\tau$ are uniformly excluded by
$q\le a$ and, for $\tau>0$, $q\le\|f_Z\|_\infty/\tau$ from convolution.
Choose fixed cutoffs making either log bound below $E_P\log p-1$.
With $\tau\le B$ left, on $x>B+1$ we have $q\le ae^{-a}$.
A positive limiting fraction of observations lies there, so the average
log likelihood is at most $\log a-ca$ for some $c>0$ eventually.
This excludes large $a$ as well. On the resulting compact rectangle
the log density is continuous in parameters for $x>0$ and bounded
in absolute value by $C(1+x)$ by retaining just $Z\le0$ in the
expectation. The uniform strong law follows by covering with finitely
many neighborhoods of small expected oscillation by dominated convergence.
Expected log likelihood is uniquely maximized at truth by KL and
positive leakage for every $\tau>0$. Thus exact maxima exist eventually
and near maxima localize.

Now $M(s)\le1-c's$ locally for $s\ge0$ since $M'(0)=-1/2$.
Comparison at the same $a$ puts every exact maximizer at $\tau=0$
eventually, with $\hat a=1/\bar X$. Near fits have $n\hat\tau=o_P(1)$
and $\sqrt n(\hat a-1/\bar X)=o_P(1)$ by exponential likelihood
curvature. The limiting variance for $\sqrt n(\hat a-a_0)$ is $a_0^2$.
The sharp allowance concerns this sufficient condition. Failure of the
test for equal widths alone says nothing decisive about the MLE limit.
