# Count laws and escaping designs

Written weak-closure classification for nine unmodified families. The
[pointwise map](../asymptotics-coverage/coverage.csv) contains 143 rows
in 44 held masks for these families.
Throughout, **retain every ordinary law satisfying the holds**, including
zero designs and legal zero coefficients. Add only the limits specified
below consistent with those holds. A free bounded integer can be fixed
at any allowed value, a held integer cannot diverge, and all holds are
exact throughout. A mask holding everything gives a singleton.
All limits concern raw counts without translating or rescaling the data.

## A ratio test

On the nonnegative integers weak convergence to a probability is
equivalent to convergence of each mass to the corresponding mass,
and then implies total variation convergence by finite truncation.
A subsequence losing mass to infinity does not give a new law.

Pass to subsequences on which integer designs are fixed or tend to
infinity and all indicated parameters and ratios have extended limits.
For positive masses starting at zero write
$R_k=(k+1)P(k+1)/P(k)$ for each fixed index below the upper endpoint.
If all these ratios have finite limits, a probability limit must have
positive mass at zero by induction. The limiting recurrence must
normalize and determines the whole law. In particular $R_0\to0$ gives
only $\delta_0$. If all ratios diverge, every fixed mass vanishes.
A valid recurrence alone need not imply tightness. Constructions below
prove reachability, and for a proposed atom at zero the exact path test
is always $P(0)\to1$.

Write $\mathrm{NB}(d,p)$ for failures with size $d$ and success
probability $p$, so $R_k=(d+k)(1-p)$.

## Binomial, geometric and negative binomial

* **binom.** For fixed size $D$ the ordinary model is closed.
  At $D\to\infty$, a bounded $Dp\to\lambda$ gives
  $\mathrm{Pois}(\lambda)$ by the pgf, while $Dp\to\infty$ excludes
  tightness by variance at most the mean. Positive Poisson means
  need both coordinates free. Atoms at zero and $D$ already occur
  at $p=0,1$ respectively and $D=0$ is constant.
* **geom.** This model is closed. As $p\downarrow0$ each fixed
  mass vanishes. At $p=1$ the law is $\delta_0$.
* **nbinom.** Besides ordinary laws (including $\delta_0$ at
  $d=0$ or $p=1$), add all positive Poisson means only with
  both coordinates free. For $d$ bounded use the ratio test.
  If $d\to0$ only the atom is possible, with exact test $p^d\to1$.
  At $d\to d_*>0$, $p\to0$ gives a nonsummable recurrence.
  At $d\to\infty$ the only tight possibility along the subsequence
  has $d(1-p)\to\lambda<\infty$, giving Poisson by the pgf.

## Beta-binomial

Write $D$ for size and $A,B$ for alpha and beta. At fixed $D$ put
$u=A/(A+B)$ and take limits of $u$ and $A+B$. The law is binomial
mixed by $\mathrm{Beta}(A,B)$. At infinite concentration the mixing
variance vanishes, giving $\mathrm{Bin}(D,u_*)$. At concentration zero
the mixed expectation of $v(1-v)$ tends to zero, leaving mass $u_*$
at $D$ and the balance at zero. At positive finite concentration the
usual law continues to the endpoint atoms as $u$ tends to zero or one.
Both nontrivial faces require both shapes free and are reached at
fixed $u$. Either free shape alone reaches both endpoint atoms.
At $D=1$ all these representations give Bernoulli, at $D=0$ just
$\delta_0$. For $D\ge2$ the first two normalized factorial moments
identify the mixing mean and variance, distinguishing these faces and
recovering concentration at nondegenerate mean.

For $D\to\infty$ use
$$
 R_k=\frac{(D-k)(A+k)}{D-k-1+B},\qquad h=\frac D{D+B}.
$$
For bounded $A\to d$ the limiting ratios are $h_*(d+k)$.
The nonconstant possibilities are exactly
$\mathrm{NB}(d,1-h_*)$ with $d>0$ and $0<h_*<1$. This requires
$B$ free and $d$ equal to any held $A$. Set $B=D(1-h_*)/h_*$
and $A=d$. Then $D$ times the mixing probability tends to gamma
with shape $d$ and scale $h_* /(1-h_*)$ by the independent gamma
representation and the law of large numbers. The binomial pgf
converges to the corresponding Poisson mixture pgf. For $A\to\infty$
the ratios are asymptotic to $h A$, allowing only Poisson with
finite mean. For any positive mean $\lambda$ choose $A=D$ and
$B=D^2/\lambda$, giving $D$ times the mixing probability converging
to $\lambda$ in probability. This requires both shapes free.
The zero atom is available along growing sizes if either shape is
free, for instance by making $DA/(A+B)\to0$. With **both shapes
held** no growing-size sequence is tight. This last fitting slice is
additional to the inventory. For ordinary truth it recovers the
integer size eventually almost surely by the finite-support argument
below, including sizes zero and one.

## Beta negative binomial

Let $r,A,B$ be size, alpha and beta. Then
$$
 R_k=\frac{(r+k)(B+k)}{r+B+A+k}.
$$
Swapping $r,B$ preserves the law. In the interior the rational
function determines the unordered pair by its zeros and then $A$
by its pole, since no cancellation is possible. The diagonal is the
label coincidence. Put $d=\min(r,B)$, $L=\max(r,B)$.

* If $d\to0$, all ratios remain bounded at fixed indices and only
  $\delta_0$ is possible. If $L$ stays bounded and $d$ stays away
  from zero, $A\to\infty$ again permits only that atom, and $A\to0$
  gives no probability since $P(0)=B_{\rm Euler}(A+r,B)/
  B_{\rm Euler}(A,B)\to0$.
* If $L\to\infty$ and $d\to d_*>0$ finite, the ratios tend to
  $(d_*+k)h_*$ for $h=L/(L+A)$. Thus add
  $\mathrm{NB}(d_*,1-h_*)$ for $0<h_*<1$ exactly when $A$
  and one of $r,B$ are free. The other gives the size, fixed if
  held. By symmetry choose the diverging label as the second beta
  shape. The beta success probability concentrates at $1-h_*$,
  giving the claimed mixture limit.
* If $d\to\infty$, all ratios are asymptotic to $rB/(r+B+A)$.
  A positive finite limit $\lambda$ requires $A\sim rB/\lambda$.
  All three coordinates must be free. Take $r=B\to\infty$ and
  $A=rB/\lambda$. For the beta success probability $V$,
  $r(1-V)\to\lambda$ in probability by the gamma representation.
  The conditional NB pgf then gives the Poisson limit.

Every nonempty free block permits the zero atom by sending one free
label to zero or $A$ to infinity with all others fixed. The atom
test uses the beta-function ratio above. A ratio limit with $h_*=1$
and $d_*>0$ in either beta mixture cannot normalize, since
$\sum_k (d_*)_k z^k/k!=(1-z)^{-d_*}$ diverges at one.

## Sampling without replacement

**hyper.** Finite designs $(N,m,k)$ include the zero population and
give atoms if and only if a margin $m,k,N-m,N-k$ vanishes. For
$N\to\infty$ tightness requires bounded $\lambda=mk/N$, by variance
at most the mean. If the smaller margin of $m,k$ is fixed at $D$,
the other divided by $N$ tends along a subsequence to $p$, giving
$\mathrm{Bin}(D,p)$ by symmetry and sampling a fixed number without
replacement. Choose the other as $\lfloor pN\rfloor$ when free. If
both are held, only $\delta_0$ arises at infinity. With one held,
that value is $D$. When both diverge and $\lambda\to\lambda_*$ the
law tends to $\mathrm{Pois}(\lambda_*)$. Indeed the $j$th falling
factorial moment is
$m^{\underline j}k^{\underline j}/N^{\underline j}$,
tends to $\lambda_*^j$, and is bounded by $\lambda^j$ by pairing
the first and last factors. Expand the pgf about one. Positive
means require all free and are reached with both margins near
$\sqrt{\lambda_* N}$. The atom at zero follows already from vanishing
mean. A finite nondegenerate design with support starting at zero
and upper endpoint $D\ge2$ cannot itself be binomial at $D$.
After removing the binomial combinatorial factor, successive ratios
are $(\max(m,k)-j)/(N-m-k+j+1)$, strictly decreasing. For $D=1$
the Bernoulli fraction is rational at finite designs and any real
fraction is possible on the free large-population face.

**nhyper.** The observation is the total draw count to success $r$.
Always $X\ge r$, so along a tight subsequence fix $r$. The case
$r=0$ is $\delta_0$. For $r>0$, $N\to\infty$ and $m/N\to p$,
each fixed finite string of draws tends in law to independent
Bernoulli draws. Thus $p=0$ loses all finite mass and $p>0$
gives $r+\mathrm{NB}(r,p)$, including $\delta_r$ at one. Both
$m,N$ must be free for this positive-$r$ path and rounding $pN$
with $m\ge r$ realizes it. At finite designs the atom occurs for
$r=0$ or $m=N$. The lower support endpoint identifies positive $r$
and the infinite tail then identifies $p$.

These descriptions retain all finite aliases. An exact equivalence
test for two finite designs is equality of the two support endpoints
and all adjacent mass ratios within that interval, using the
[hyper](../../../univariateML-cpp/include/cppunivariate/distributions/hyper/README.md)
or [nhyper](../../../univariateML-cpp/include/cppunivariate/distributions/nhyper/README.md)
pmf. This includes collapsed intervals and shifted binary supports.

## Conway–Maxwell–Poisson

The weights are $\lambda^k/(k!)^\nu$, $\nu\ge0$, with $\lambda<1$
required at $\nu=0$. At finite dispersion the adjacent ratios
$\lambda/(k+1)^\nu$ give ordinary members only. If $\lambda$ diverges
at bounded dispersion no law remains. At $\nu\to\infty$ two positive
limiting masses must be adjacent, since successive ratios fall by a
factor tending to zero at each fixed index. Indeed log concavity
forces intervening masses positive and a positive triple is impossible.
For free $\lambda$ retain any pair $j,j+1$ at odds $w>0$ by
$\lambda=w(j+1)^\nu$, or just $j>0$ by $\lambda=(j+1/2)^\nu$.
The right tail beyond the chosen support is bounded by a vanishing
geometric series by decreasing ratios. At held positive $\lambda$
only the first pair with those odds occurs. At zero rate the law
is always $\delta_0$. A held dispersion adds no laws.

## Conway–Maxwell–binomial

The [dossier](../../../univariateML-cpp/include/cppunivariate/distributions/cmb/README.md)
caps the allocated size at $10^7$. For this literal domain only the
fixed-design analysis applies, taking a finite union if size is free.
The growing-size analysis concerns the unbounded ideal extension used
in the pointwise map. Write $w=p/(1-p)$ for the canonical odds.
At held $p=0,1$ only the corresponding endpoint atoms occur.

### Fixed size

At $D=0,1$ the laws are $\delta_0$ and Bernoulli respectively. For
$D\ge2$ the adjacent mass ratios are
$$
 w\left(\frac{D-k}{k+1}\right)^\nu.
$$
With finite held dispersion only ordinary laws occur. With free
dispersion diverging positively the same log-concavity argument as
for CMP allows atoms and adjacent pairs only. For free odds set the
desired ratio to any positive value at the chosen pair. All ratios
before it then diverge and all after it vanish. For a singleton use
an intermediate log odds between the two neighboring tie values or
use the corresponding exact endpoint hold. For fixed interior $p$
only the center atom at even $D$ or central pair at odd $D$ with
upper mass $p$ results. As $\nu\to-\infty$, every interior weight
is negligible compared with the larger endpoint weight since
$w^k\le\max(1,w^D)$. The endpoint odds are $w^D$, arbitrary if
$p$ is free. At bounded dispersion a limiting endpoint probability
just gives the corresponding atom. At $D\ge2$, positive full-support
masses identify the two coordinates by the first two ratios.

### Unbounded ideal size

Let $D\to\infty$. The complete list is as follows, for interior
canonical probabilities. Include $\delta_0$ for free $p$ or held
$p<1/2$ with free dispersion. Held zero gives $\delta_0$ directly
and held one gives no tight path.

| Holds besides free size | Nonconstant limits |
|---|---|
| None | Every CMP with positive dispersion, every geometric with weight ratio in $(0,1)$, and every adjacent pair |
| $\nu>0$ | Positive-rate CMP at that dispersion |
| $\nu=0$ | Every geometric with weight ratio in $(0,1)$ |
| $\nu<0$ | None |
| $0<p<1/2$ only | Every geometric with weight ratio in $(0,1)$ |
| $1/2\le p<1$ only | None |
| Both held | Only if $\nu=0,\ w<1$, the geometric of ratio $w$ |

With both coordinates free every positive singleton is also possible.
With both held and $0<w<1$, $\nu<0$ gives $\delta_0$.
For fixed $w\ge1$ tightness fails by reflection, since $P(D-k)\ge P(k)$
for $k\le D/2$.

To prove exhaustion, put $\lambda_D=wD^\nu$. With bounded
$\nu\to v$ the adjacent ratios approach $\lambda_*/(k+1)^v$
when $\lambda_D$ has finite limit. A diverging $\lambda_D$ excludes
tightness. A positive finite limit must normalize, hence $v>0$ or
$v=0,\lambda_*<1$. For $\nu\to+\infty$ the ratios separate as for
fixed size, giving only adjacent laws and atoms, impossible with
fixed positive odds since each fixed ratio diverges. For
$\nu\to-\infty$ a positive mass at any $k\ge1$ is impossible:
$P(k)^2/[P(k-1)P(k+1)]$ tends to zero by the ratio formula.

For positive fixed dispersion choose $w=\lambda D^{-\nu}$ and
dominate the weights by the CMP weights. For geometric limits with
free $p,\nu$ take $\nu=0$. With $0<w<1$ held take
$\nu=\log(\lambda/w)/\log D$ for desired ratio $\lambda\in(0,1)$.
The weights are bounded by $\lambda^k$ for nonnegative dispersion
and by $w^k$ otherwise. For negative fixed dispersion and $w<1$,
domination by $w^k$ gives the zero atom. To obtain this atom with
free odds at any fixed dispersion take $wD^{\max(\nu,0)}\to0$.
For positive singletons and adjacent pairs with both coordinates
free repeat the fixed-size positive-divergence constructions using
the actual $D$ in the ratios. The vanishing geometric tail bound
still holds. Positive full-support CMP parameters are identified by
the first two ratios, including the geometric member.

## What changes for pointwise maximum likelihood?

### A finite-support transfer

Let the truth $P$ have finite support and belong to the closed model.
The empirical law $F_n$ has $\mathrm{KL}(F_n,P)\to0$ almost surely.
Any fit losing $o(n)$ total log likelihood from the supremum satisfies
$\mathrm{KL}(F_n,\hat P)\le\mathrm{KL}(F_n,P)+o(1)$, hence tends to
$P$ in total variation. If the closure of the wrong designs omits $P$,
there is a strict positive limiting gap in average log likelihood to
all of them by Pinsker. This also applies when taking suprema over
the ordinary model since on a finite sample the likelihood is
continuous in the masses.

In particular for **bbinom with unknown size and both shapes free**,
the finite binomial truth $\mathrm{Bin}(D,u)$, $D\ge2$, $0<u<1$,
is missing as an explicit row. Other fixed sizes cannot have this
support except by collapse to at most two atoms. Growing sizes can
only give infinite support or $\delta_0$. Thus the closed fit recovers
$D$ eventually almost surely. At the right size the closed model is
compact and only the binomial and finite interior cases can win once
all cells have been seen. In $(u,t)=(A/(A+B),1/(A+B))$ the
[fixed-size result](../evaluations/2026-12-05-asymp-written-report.md#5-beta-binomial-size-held-binomial-face)
now applies. The root-sample-size errors tend to independent
$N(0,u(1-u)/D)$ and $\max(0,Z)$ with $Z\sim N(0,2/(D(D-1)))$.
The probability of the binomial face tends to one half. Indeed the
empirical Hessian near truth divided by sample size tends locally
to the negative definite information at truth as the neighborhood
shrinks, by finite support and smoothness. At the constrained
$t=0$ optimum the $t$ score divided by $\sqrt n$ has the same
centered nondegenerate Gaussian limit as at truth since the cross
information vanishes. Strict local concavity and consistency thus
select the face precisely on a nonpositive score with probability
tending to one. For the extra **both shapes held** slice the same
support separation applies at every ordinary truth because different
sizes have different supports and no escaping size is tight.

### Atoms and design conventions

Whenever a point mass lies in the closure under the holds, constant
data at its location give a unique maximizing **law** in the closure
with likelihood one. A finite parameter maximizes exactly when it
represents that atom. This supplies in particular the all-free
**bnbinom** zero atom (unattained), all deterministic **hyper** and
**nhyper** cases including zero stopping, and endpoint holds sometimes
subsumed under interior or design labels. The formulas above specify
the aliases. No further law types beyond the mapped names and these
qualifications occur for **binom**, **nbinom**, **geom**, **cmp** or
the two sampling-without-replacement models.

### Growing CMB at held zero dispersion

At $\nu=0$ an unbounded-size CMB is geometric truncated at $D$.
For geometric truth with ratio $\lambda\in(0,1)$, either hold the
odds there or fit them. Eventually almost surely the sample contains
zero and a positive value. For every positive odds the normalizer
strictly increases with size, so the exact maximizing size is
$M=\max_i X_i$. Its distribution is
$P(M\le j)=(1-\lambda^{j+1})^n$ for integers $j\ge0$.
With odds free the strict concavity in log odds gives the unique
mean-matching solution since $0<\bar X<M$. At $\lambda$ the
truncation changes the geometric mean by
$(M+1)\lambda^{M+1}/(1-\lambda^{M+1})=O_P((\log n)/n)$ by that
maximum law. On a compact neighborhood inside $(0,1)$ truncated
means and variances converge uniformly by geometric domination.
Monotonicity gives consistency and Taylor expansion gives a
centered root-$n$ Gaussian log-odds limit with variance
$(1-\lambda)^2/\lambda$. This covers both the dispersion-only hold
and the both-held case in the unbounded-size model.

With dispersion free, see [free odds](cmb-free.md) for both
positive-dispersion CMP and geometric truths. At geometric truth
the fitted size again equals the maximum with probability tending
to one. With [held odds](cmb-held.md) this conclusion requires the
true geometric ratio to equal those odds. Otherwise finite winning
sizes grow exponentially in the square root of the sample size.
These results concern the unbounded ideal design only.
