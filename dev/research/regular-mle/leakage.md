# How much mass may leave the support?

Written applications of [upper square roots](one-sided.md) to ordinary likelihood, including its
supremum at truths in the closure of the model. $S$ is the support of the truth, $L=Q(S^c)$ is the leaked
mass and $\rho$ is the smallest coefficient that (UR) allows. Fits have measurable $o_P(1)$ gap in
total log likelihood. The tangent dimension is one in every row, so twice the gain and
$4nH^2(P,\widehat Q)$ share a $\chi^2_1$ limit whenever the test holds. These are statements about the
fitted law and the gain. They do not regularize every original coordinate. A fixed log transformation or reflection preserves
the test by the square-root Jacobian isometry.

| Family, free coordinates | Truth | Smallest $\rho$ |
|---|---|---|
| Skellam, both rates free | Ordinary, exactly one rate zero | 0 |
| COM-binomial, all free | Size one, interior odds | 0 |
| Beta-binomial, all free or size held | Endpoint pair | 0 |
| COM-binomial, all free or size held | Adjacent or endpoint pair | 0 |
| COM-Poisson, all free | Adjacent pair | 0 |
| Floored gamma, floored normal, discrete Weibull, all free | Adjacent pair | 0 |
| Generalized gamma, $\mu$ held | Power or Pareto face | 0 |
| Exponential duration, unequal recording delays | Ordinary, no delay | $1/7$ |
| GB2, scale and the opposite shape $p<1$ held. Feller–Pareto, minimum also held | Power or Pareto face | $D_p/A_p\in(0,1)$ |
| The same with $p=1$. Burr and inverse Burr, scale held | Pareto and power face | 1, recovered by the critical test |
| Exponentiated Weibull, scale held | Power face | 1, recovered by the critical test |
| Power generalized Weibull, scale held | Conditional Weibull | The critical test applies |
| The same GB2 and Feller–Pareto slices with $p>1$ | Power or Pareto face | Above 1 |
| Transformed gamma and its inverse, scale held | Power and Pareto face | Above 1 |
| Any fit in which a finite edge of positive height can move inward | Its sharp face | Impossible |

Pair faces use the law closure where needed, with two positive weights and design size $D\ge2$. The duration
model is not in the catalogue. The Feller–Pareto and GB2 slices supplement the 422 regular rows. Failure of the test does
not disprove a Gaussian limit.

## A necessary inequality on shrinking sets

Let $h=H(P,Q)\to0$ along any sequence. For every $I\subset S$ depending
on the sequence with $P(I)=O(h^2)$, (UR) implies
$$
 \boxed{P(I)-Q(I)\le \rho L_Q+o(h^2).}
$$
Indeed take the upper root at radius $h$. Domination gives
$\|u-\sqrt q\|_{2,S}^2\le\int_S(u^2-q)=O(h^2)$, so the approximating
tangent has norm $O(h)$. Its restriction to $I$ is $o(h)$ by finite
dimension and absolute continuity of the squared basis measures with
respect to $P$ on $S$. Hence $\|u-\sqrt p\|_{2,I}=o(h)$ and
$\int_I(u^2-p)=o(h^2)$ by Cauchy–Schwarz. Apply domination elsewhere.
In fact the same proof gives $\int_I|u^2-p|=o(h^2)$.

In particular a cut removing probability of order $h^2$ while leaking
$o(h^2)$ is fatal. The witness may be in the Hellinger closure by taking
actual trials within $o(h^2)$ in Hellinger distance, hence also in TV.
For a translated one-sided density with positive finite edge height
and bounded variation, move the edge inward by $\delta$. The lost strip
has mass asymptotic to height times $\delta$, leakage is zero, and
$H^2=O(\delta)$ by the translation bound in $L^1$ (integrate variation
over intervals of length $\delta$). The same orders hold by conditioning
a uniform on a shortened interval.

**Excluded fits.** This excludes the following fits at truths on their sharp faces. The half-Cauchy,
half-normal and half-Student thresholds, the free Pareto and power endpoints and the uniform endpoints
are direct. For Burr, inverse Burr, both transformed gamma laws, generalized gamma, GB2, exponentiated and power generalized Weibull
with every coordinate free, double Pareto free or with one rate held, exponentially modified Gaussian, and the skew normal and two-piece normal use the translated sharp faces, on the log scale for positive variables and on the original scale otherwise. These faces are exponential, half-normal or
conditional Weibull in log coordinates ($ke^{ky+1-e^{ky}}$ on $y>0$). See the [law closure classifications](../law-closure/README.md).
One inward path excludes every finite tangent choice.

## Continuous edges

### GB2 and Feller–Pareto

Follow the [fixed-scale coordinates](../law-closure/extra-gb2-scale.md).
Subtract the held minimum before taking logs, then subtract log scale.
For Pareto truth hold shape3 $=p$ and put $t=1/\text{shape2}$,
$b=\text{shape1}=at$. For power truth negate this log coordinate
and swap shape1 and shape3. Truth on $S=(0,\infty)$ is
$f_{a_0}(y)=a_0 e^{-a_0 y}$. The ordinary density on the whole line is
$$
 q(y)=a C_p(b)e^{-ay}(1+e^{-y/t})^{-p-b},\qquad
 C_p(b)=\frac{\Gamma(p+b)}{\Gamma(p)\Gamma(1+b)}.
$$
This follows from the log gamma ratio $t\log(G_p/G'_b)$.
Take $u^2=C_p(b) f_a$ on $S$. Write
$$
 A_p=\int_0^\infty(1+e^z)^{-p}\,dz,\qquad
 D_p=\int_0^\infty[1-(1+e^{-z})^{-p}]\,dz.
$$
On changing variables $y=\pm tz$,
$$
 L=b A_p+O(b^2),\qquad \int_S(u^2-q)=b D_p+O(b^2).
$$
For the first integral the extra factor is $(1+e^{-z})^{-b}$.
For the second the integrand after dividing by $b$ is
$e^{-bz}[1-(1+e^{-z})^{-p-b}]$. Its $b$ derivative is bounded by
$C(1+z)e^{-z}$ near zero in $b$. Both constants are finite and positive.
Mass balance gives
$$
 D_p-A_p=C'_p(0)=\psi(p)-\psi(1).
$$
The digamma is strictly increasing by strict positivity of the variance
of log gamma. Thus $D_p/A_p<1$ exactly for $p<1$.

**Necessity.** Hold $a=a_0$. We have $H^2\asymp b$ by leakage and
the upper bound from $\int_S(u^2-q)=O(b)$ and $C_p(b)=1+O(b)$.
Take $I=(0,Kt)$ for each fixed $K$. Divide the shrinking-set inequality
by $b$ and then let $K\to\infty$. This forces $\rho\ge D_p/A_p$.
In particular Burr ($p=1$) needs the full leakage budget.

**Sufficiency.** As $H\to0$, $L=\Pr(G'_b>G_p)\to0$ forces $b\to0$
by gamma additivity. Then $\|\sqrt q-\sqrt{f_a}\|_2=O(\sqrt b)$,
extending $f_a$ by zero. On $H\le r$ we get $b=O(r^2)$ and
$a-a_0=O(r)$ by the exponential survival at 1. With
$g=\sqrt{f_{a_0}}(1/a_0-y)$, the tangent is spanned by $g$ and
$$
 |2(u-\sqrt{f_{a_0}})-(a-a_0)g|
 \le Cr^2(1+y^2)e^{-a_0y/4}.
$$
This follows by two rate derivatives and $C_p(b)=1+O(b)$.
Log upper densities are affine, hence VC-subgraph. The mass slack at
$\rho=D_p/A_p$ is $O(r^4)$. Sharp exponential trials at rates
$a_0+s/\sqrt n$ give full reach. Ordinary trials with $b=n^{-2}$
approximate these in $o(n^{-1/2})$ Hellinger distance.

For $p<1$ the gamma ratio is strictly decreasing in $b$ by the same
digamma comparison. Thus on every positive sample the ordinary
supremum equals the exponential maximum at $a_n=1/\bar Y$ by sending
$b\downarrow0$. No finite $b$ attains it. The total gap dominates
$$
 n[a/a_n-1-\log(a/a_n)]-n\log C_p(b).
$$
Consequently near fits satisfy $\sqrt n(a-a_n)=o_P(1)$ and
$nb=o_P(1)$, giving consistency. Apply (UR) on the family augmented
by its exponential face. The fitted chord is asymptotically Gaussian
on the line, twice the gain over truth and $4nH^2$ converge jointly
to the same $\chi^2_1$, and the rate has root-$n$ variance $a_0^2$.
The [existing selection theorem](../law-closure/extra-gb2-scale.md)
already proves sharp selection even at $p=1$. Failure of (UR) there
shows it is sufficient only.

**Example.** For $p=1/2$, substitution $v=e^{-z/2}$ gives
$A_p=2\operatorname{arsinh}(1)$ and digamma duplication gives
$D_p=A_p-2\log2$. Thus the optimal coefficient is
$1-\log(2)/\operatorname{arsinh}(1)\approx0.21356$.
Continuity, $D_p=O(p)$ and $A_p\to\infty$ as $p\downarrow0$,
and equality at one give examples for every optimum in $(0,1)$.

### Generalized gamma and two controls

For [generalized gamma](../law-closure/gamma.md) with $\mu$ held,
let $Y$ be $\mu-\log X$ at power truth or $\log X-\mu$ at Pareto
truth. On the matching branch $k=Q^{-2}$, $a=1/(\sigma|Q|)$ and
$Y=-(k/a)\log(G_k/k)$. Thus on the whole line
$$
 q(y)=a C(k)e^{-ay}\exp(-k e^{-ay/k}),\qquad
 C(k)=k^k/\Gamma(1+k).
$$
Take $u^2=C(k)f_a$ on $S$. The excess is at most
$C(k)k^2/(1+k)$ by $1-e^{-v}\le v$. Consequently
$$
 L=1-C(k)+O(k^2)\sim k\log(1/k).
$$
Here $\log C(k)=k\log k+\gamma k+O(k^2)$ with Euler constant $\gamma$.
The wrong orientation has positive-side mass $\Pr(G_k>k)$, continuous
in $k$, tending to zero at zero by the expansion and to $1/2$ at
infinity by the gamma CLT. Thus it stays bounded away from one.
The normal branch has half its mass there. On the matching branch
the same argument forces $k\to0$ as $H\to0$. On $H\le r$ we have
$1-C(k)=O(r^2)$ and $k=O(r^2)$. The preceding exponential rate,
envelope, VC and reach arguments apply unchanged with $k=n^{-2}$
for ordinary trials. The excess is $O(r^4)$, so $\rho=0$ works.
At fixed $a_0$, the observed squared root distance is
$O(k^2+(1-C(k))^2)=o(L)$, defeating the old support condition.

**Global comparison.** The reflected density is smaller on $y>0$
by $\sinh(v)>v$ for $v=ay/k>0$. For sufficiently small $k$,
$C(k)<1$ and the exponential bound controls both signs. For
$k\ge\epsilon>0$ set $d=a/\sqrt k$. On $y>0$ the matching density is
$$
 d B(k)\exp[-k(v-1+e^{-v})],\qquad
 v=dy/\sqrt k,\qquad B(k)=\sqrt k C(k)e^{-k}.
$$
Stirling gives $B(\infty)=1/\sqrt{2\pi}$ and the limiting density
is normal with precision $d^2$, including the $Q=0$ branch.
Since $v-1+e^{-v}\asymp\min(v^2,v)$ for $v\ge0$, the log density
is bounded above by $\log d+C-c_\epsilon\min((dy)^2,dy)$.
A positive sample fraction above 1 confines competitive $d$ to a
compact positive interval almost surely eventually. On this interval
and $k\in[\epsilon,\infty]$ log densities of the matching sign are
continuous and dominated by $C(1+y^2)$ using $v-1+e^{-v}\le v^2/2$.
The compact uniform strong law follows by finite covers and dominated
convergence of local oscillations. There is a strict expected gap by
positive leakage and compactness. This excludes both signs there.
For small $k$, the same exponential gap as above with $C(k)$ forces
$a-a_n=o_P(n^{-1/2})$ and $nk\log(1/k)=o_P(1)$ for near fits.
Reflection loses order $n$ or more on $y>1$ by the sinh comparison.
The sharp face attains the supremum eventually almost surely, with
ordinary trials approximating it. This gives the same Gaussian and
gain conclusions as for GB2.

**Two controls.** In transformed gamma with held scale and its inverse,
the log coordinate instead gives $Y=-(k/a)\log G_k$ after orientation.
Replace $C(k)$ by $1/\Gamma(1+k)$ and the cutoff by
$\exp(-e^{-ay/k})$. At fixed $a=a_0$, scaling $y=\pm kz/a$ gives
$$
 L/k\to A=\int_0^\infty e^{-e^z}\,dz,\qquad
 \int_S(u^2-q)/k\to D=\int_0^\infty(1-e^{-e^{-z}})\,dz .
$$
Dominating functions are $C e^{z-e^z}$ and $C e^{-z}$ for small $k$.
Thus $D-A=\gamma>0$ by mass balance. Again $H^2\asymp k$ and
$I=(0,Kk/a)$ forces $\rho\ge D/A>1$ by the same two limits as for GB2.

For [exponentiated Weibull](../law-closure/beta.md) at held scale
$A$, put $y=\log(A/X)$, $t=1/B$, $C=at$ in that note's notation.
With $s=e^{-y/t}$ the ratio on $S$ to $f_a$ is
$$
 \frac{s}{e^s-1}\left(\frac{1-e^{-s}}{s}\right)^{at}\le1 .
$$
At fixed $a_0$, leakage is $1-(1-e^{-1})^{at}\asymp t$, hence
$L\le H^2\le2L$. The ratio differs from one by at most $C' s$
uniformly for small $t$ by smoothness on $0\le s\le1$. Outside
$(0,Kt)$ on $S$ the missing mass is therefore $O(te^{-K})$.
The shrinking-set test forces $\rho\ge1$.

### Critical edges

Suppose the upper density on $y>0$ is $c f_a$, where $f_a$ is a
regular sharp face through $f_{a_0}=p$ with positive continuous edge
height. Suppose the sharp face supplies reach, and uniformly on $B_r$
$$
 |a-a_0|=O(r),\quad 0\le t=O(r^2),\quad
 c=1+O(t),\quad c\le1+o(r^2),\quad L=Q(S^c)=O(t).
$$
Use the ordinary second-order $L^2$ Taylor envelope for the sharp roots
and their upper-class complexity. Then
$A_Q\le C t+O(r^4)$ by approximating the chord by the sharp tangent,
since $\int_S(\sqrt{c f_a}-\sqrt q)^2\le c-1+L$.
Hence $A_Q\ge\epsilon r^2$ forces $t\ge c_\epsilon r^2$.
It suffices that for each finite $B>0$
$$
 \inf_{0<y\le Bt}\log(c f_a(y)/q(y))\ge d_B>0
$$
uniformly for nearby $a$ and small positive $t$. Indeed on
$0<y\le Bc_\epsilon r^2$ all these trials incur the loss. Use the
common minorant with value $\min(1,d_{y/(c_\epsilon r^2)})$ when
the bounds hold for all $B$ simultaneously and decrease with $B$.
More generally take the supremum of the bounds for positive integer
$B$ whose smallness conditions hold at radius $r$, with the corresponding
interval indicators. This is one measurable minorant and passes the
second check in (1).

#### Burr, inverse Burr and exponentiated Weibull

Use the coordinates of the continuous screen.
For Burr and inverse Burr with scale held, the sharp law is exponential,
$t$ is inverse power and the log loss is
$(1+at)\log(1+e^{-y/t})$. For exponentiated Weibull with scale held the loss
is at least $\log((e^s-1)/s)$ with $s=e^{-y/t}$. Both costs are
bounded below by a positive constant on every strip above. Here $c=1$.
Leakage is $1-2^{-at}$ and $1-(1-e^{-1})^{at}$ respectively. Thus on
$B_r$, $at=O(r^2)$ and $H(Q,f_a)^2\le2L$ by domination. Exponential
survival at one gives the claimed rate and width bounds. The sharp
exponential likelihood dominates and its supremum is approached as
$t\downarrow0$. Its strictly concave objective localizes the rate.
For any $t$ bounded away from zero a positive sample fraction near
the edge incurs a fixed loss, giving consistency of near fits. This
proves the critical result even for ordinary near fits approaching the
closure supremum. The strict (UR) exclusions in the screen still hold.

#### Power generalized Weibull

For [power generalized Weibull with scale held](../law-closure/beta.md#held-scale-at-conditional-weibull-truth)
use $y=\log(X/A)$, $a=BC$, $t=1/B$ in that note's coordinates. On $y>0$
the sharp law has density $a e^{ay+1-e^{ay}}$, the log loss is at least
$\log(1+e^{-y/t})$, and $L=1-\exp(1-2^{at})$. The same distance
argument uses survival $\exp(1-e^a)$ at one. The sharp log objective
is strictly concave with unique population optimum, giving near-fit
consistency by comparing its values at two fixed neighbors of truth.
The root derivatives up to order two have a common square-integrable
bound by double exponential decay on compact positive rate intervals.
The class is VC-subgraph by definability in the real exponential field.
The fit with every coordinate free remains outside the application because its
endpoint can move inward.

## Counts and finite supports

### Skellam at a Poisson law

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
The repository already has [leakage bounds](../../lean/Asymptotics/Families/SkellamLeakage.lean)
and a [face MLE theorem](../../lean/Asymptotics/Families/SkellamFaceMLE3.lean).
The upper function is a short route through a shared theorem.

### A saturated finite support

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
See also the [count](../law-closure/counts.md) and
[floor](../law-closure/gamma.md) closure classifications.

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

## Measurement error

### Unequal recording delays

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

### Centered additive noise

Let $X=Y+\tau Z$ with $Y$ exponential of rate $a$ independent of
nondegenerate **centered** $Z$. Assume $E e^{s_*|Z|}<\infty$ for some
$s_*>0$. Fit ordinary likelihood over a compact positive rate interval
with $a_0$ interior and $0\le\tau\le T$, $0<T\max a<s_*$. Truth has
$\tau=0$. Write $s=a\tau$, $M(s)=E e^{sZ}$. Use the inclusive density
$$
 q(x)=a e^{-ax}E[e^{sZ}\mathbf1_{\tau Z\le x}].
$$
The Gaussian chord and gain conclusion for **every** near fit holds
exactly when $Z$ is unbounded above.

**Common facts.** On $S=(0,\infty)$ take $u^2=M(s)f_a$ with $f_a$
exponential. Then $M(s)=1+O(s^2)$ and
$L=E[(1-e^{sZ})\mathbf1_{Z<0}]=s E Z_-+O(s^2)$, $Z_-=\max(-Z,0)$.
As before $H^2(Q,f_a)=O(s)$, giving the ball bounds and affine log
upper functions. The coefficient one is necessary. Fix $a=a_0$, so
$H^2\asymp\tau$. The [shrinking-set test](#a-necessary-inequality-on-shrinking-sets)
on $(0,B\tau)$ gives $\rho E Z_-\ge\int_0^B\Pr(Z>z)\,dz$ by dominated
convergence after division by $a_0\tau$. Let $B\to\infty$.

On the compact box the likelihood attains a maximum by upper semicontinuity
(reverse Fatou in the formula, or the bounded conditional exponential
density). Measurable choices exist by Borel compact-section selection.
On positive observations the log is bounded above by a constant and
below by $-C(1+x)$ by keeping a bounded negative interval of noise with
positive probability. The expected criterion separates truth by KL,
leakage and rate identification. The compact Wald argument, taking
decreasing local suprema then a finite subcover and the strong law,
gives consistency for all near fits.

**Unbounded above.** For $0<x\le B\tau$ the log loss is bounded below
by $-\log(1-\Pr(Z>B)/M(s))>0$ for $B>0$, uniformly near zero for fixed
$B$. Apply the edge calculation. In particular $n\hat\tau=o_P(1)$ and
$\sqrt n(\hat a-a_0)\Rightarrow N(0,a_0^2)$ by the exponential tangent
and $H^2(Q,f_a)=O(\tau)$. Standard Gaussian noise gives the held-endpoint
EMG example. The [existing finer EMG analysis](../law-closure/held.md#exponentially-modified-gaussian-at-translated-exponential-truth)
also derives the exact width and gain scales. The critical theorem
applies locally to any consistent near fit in the larger model.

**Bounded above.** Put $b=\operatorname{ess\,sup} Z>0$. For
$\tau\le X_{(1)}/b$ the likelihood at fixed rate is exactly the sharp
likelihood times $M(a\tau)^n$, strictly increasing by strict convexity
and centering. Thus every exact maximizer has
$\hat\tau\ge\min(T,X_{(1)}/b)$. Since $na_0 X_{(1)}$ is unit exponential,
$nL_{\widehat Q}$ cannot vanish. This rules out the Gaussian full chord
even for continuous uniform noise on $[-1,1]$. It does not by itself
rule out a Gaussian rate or Wilks gain separately.
