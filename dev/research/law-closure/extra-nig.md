# Normal inverse Gaussian fits with additional holds

[Law inventory](README.md) · [All NIG closures](mixtures.md#normal-inverse-gaussian-on-every-held-slice) ·
[NIG dossier](../../../univariateML-cpp/include/cppunivariate/distributions/nig/README.md)

Consider iid sampling at a fixed density in the closure of the specified
NIG slice. Optimize the total log likelihood exactly, allowing its
accessible density faces. In the ordinary family
$\delta>0$, $\alpha>|\beta|$ and $\mu\in\mathbb R$. Set
$\gamma=\sqrt{\alpha^2-\beta^2}$. The statements below concern ideal
fits and are written only.

**Result.** For all twelve additional fitting masks at any compatible
finite parameter truth, including both types of finite boundary,
the probability of a unique maximizer in the ordinary family tends
to one. Every nonconstant density face in these masks has finite
coefficients except the normal. The global argument below includes
normal truth. See the [normal selection and estimator laws](extra-nig-normal.md)
for the two compatible holds there. The distributional statements
in this chapter concern finite coefficient truths.

## Which truths occur?

The table lists every extra NIG mask in [slices.csv](slices.csv).
Ordinary interiors are always included. A side means
$\alpha_0=|\beta_0|>0$, and Cauchy means $\alpha_0=\beta_0=0$.
All finite holds must equal the indicated true coordinates.
A held $\alpha$ is positive, a held $\delta$ is positive and
jointly held $\alpha,\beta$ must satisfy the strict inequality.

| Held | Side | Cauchy | Normal |
|---|---|---|---|
| $\alpha$ | yes | no | no |
| $\beta$ | $\beta\ne0$ | $\beta=0$ | yes |
| $\delta$ | yes | yes | yes |
| $\alpha,\beta$ | no | no | no |
| $\alpha,\delta$ | yes | no | no |
| $\alpha,\mu$ | yes | no | no |
| $\beta,\delta$ | $\beta\ne0$ | $\beta=0$ | no |
| $\delta,\mu$ | yes | yes | no |
| $\alpha,\beta,\delta$ | no | no | no |
| $\alpha,\beta,\mu$ | no | no | no |
| $\alpha,\delta,\mu$ | yes | no | no |
| $\beta,\delta,\mu$ | $\beta\ne0$ | $\beta=0$ | no |

Both signs of a side are possible unless tilt is held. Neither
oriented inverse Gaussian nor Lévy occurs, since they require
$\alpha,\beta,\delta$ all free. The [two-chart classification](mixtures.md#normal-inverse-gaussian-on-every-held-slice)
also gives the atomic weak limits, outside the density fits here.

## Global attainment and consistency

The key restriction principle is that a gap against **all** competing
densities outside a neighbourhood of the true law persists on every
slice that can approach the truth. One must check accessibility and
attainment on the slice itself. Here is the argument for all holds.

Use the [two compact NIG shape charts](../evaluations/2026-12-13-nig-global.md#two-shape-charts).
In each chart take the **closure of ordinary candidates satisfying
the holds**, with centre $c$ finite and scale $s$ positive. Use the
union of both charts and identify repeated densities. The standardized
densities are jointly continuous up to the chart boundaries and obey
$f(x)\le C s^{-1}(1+|x-c|/s)^{-3/2}$ in physical units. Therefore
every boundary product at fixed data is approachable by ordinary
products under the same holds. In particular every compatible truth
provides a lower bound on the ordinary supremum. Restricting after
taking an unrestricted face maximum would not justify this step.

The true log density is integrable by the exponential, polynomial or
Gaussian tails in the [global proof](../evaluations/2026-12-13-nig-global.md#attainment-and-global-consistency).
Almost surely eventually every interval of some fixed radius $b>0$
contains at most one quarter of the empirical mass, by atomlessness
and uniform empirical CDF convergence. Thus the average log likelihood
is bounded by
$$
 \log(C/s)-\tfrac98\log(1+b/s).
$$
Compared with the true average this confines scales away from zero
and infinity, then centres to a bounded interval using a fixed bounded
data interval of positive probability. On these compact boxes the
restricted closed portions are compact and likelihood products are
continuous. Thus eventually almost surely the closed maximum exists,
is finite and equals the ordinary supremum. Measurable choices follow
by maximizing on an increasing compact exhaustion and taking the first
box attaining the supremum, with arbitrary fallback on failure. These
compactness arguments also give attainment for a restricted comparison
on the matching density face, taking its closure initially.

For any convergent subsequence on the boxes, apply upper semicontinuous
Portmanteau to the empirical law paired with the candidate parameters.
Log densities are uniformly bounded above there. The limiting upper
average cannot exceed the population criterion of the limiting density.
Relative entropy and identification therefore force every candidate
within $o(n)$ of the true total or better to approach the true law.
This gives a strict gap per observation outside each fixed neighbourhood
of the full set of its chart representatives. Otherwise a sequence
with vanishing average deficit would contradict compactness. At a
finite truth the chart inverses give convergence in physical coordinates,
including at a side or Cauchy. In particular, competing faces outside
a small local chart are excluded and matching face optima remain
in that chart. The same conclusions hold in probability for random
$o_P(n)$ losses by passage to further subsequences.

For normal truth $N(c_0,s_0^2)$ this gives $c\to c_0$, $s\to s_0$,
$k=(\delta\gamma)^{-1/2}\to0$ in the large-product chart. With
$w=\beta/\alpha$, $d=\sqrt{1-w^2}$ there,
$$
 \delta=sd/k,\quad \alpha=1/(sd^2 k),\quad
 \beta=w/(sd^2 k),\quad \mu=c-sw/k .
$$
For the tilt hold, $w=\beta s k(1-w^2)$ has a unique solution in
$(-1,1)$ since $w/(1-w^2)$ increases onto the line. It gives $w\to0$
and $\mu\to c_0-\beta s_0^2$, including zero tilt. For the scale
hold, $w=\pm\sqrt{1-(\delta k/s)^2}$ gives **two** local branches
with opposite signs near zero. Both reach each normal by fixing
$c,s$ and taking $k\downarrow0$. Both must be retained in a local
likelihood comparison. No other chart can compete under these two
holds at a normal truth.

## Ordinary finite truth

Let $F$ be the free coordinate block of $(\alpha,\beta,\delta,\mu)$.
Write $I$ for the covariance of the score restricted to $F$, and $L_n^*$
and $L_n^0$ for the best and true total log likelihoods. Then jointly
$$
 (\sqrt n(\hat\theta_F-\theta_{0,F}),\ 2(L_n^*-L_n^0))
 \Rightarrow (I^{-1}Z,\ Z^T I^{-1} Z),\qquad Z\sim N(0,I).
$$
Here and below use any measurable maximizing choice and arbitrary fallbacks
on exceptional events.

Indeed with $y=x-\mu$, $q=\sqrt{\delta^2+y^2}$ and
$J(z)=E\sqrt{1+U/(2z)}$, $U\sim\operatorname{Gamma}(3/2,1)$
in rate notation, the log density is
$$
 \log\delta+\tfrac12\log(\alpha/(2\pi))-\tfrac32\log q+
 \delta\gamma-\alpha q+\beta y+\log J(\alpha q).
$$
The [Bessel representation](../evaluations/2026-12-13-nig-sides.md#2-regular-information-on-the-side)
bounds derivatives of $J$ as a function of $1/z$ through order three
on bounded intervals, and $J\ge1$. On a small closed interior box the
log derivatives through order three are bounded by $C(1+|x|)$ and the
densities by $C e^{-c|x|}$ for $c>0$. Thus score centering and the
information identity follow by differentiation. For rank, the $\alpha$
and $\beta$ scores have respective leading terms $-|x|$ and $x$ at
the two tails. In a vanishing linear combination both coefficients must
vanish. The $\delta$ score tends to $1/\delta+\gamma$ at both ends
and the $\mu$ score tends to $\pm\alpha-\beta$, so the others vanish
too. This includes symmetric truth $\beta=0$.

Consistency puts all optima in the interior box. The uniform Hessian
law there follows by the derivative envelopes and the strong law.
Choosing the box small gives strict concavity with probability tending
to one and Hessian divided by $n$ tending to $-I$ along shrinking
neighbourhoods. The score CLT and Taylor expansion of the score equation
and log likelihood give the joint limit.

## Side truth including fixed tail parameter

Let $a_0=\alpha_0=|\beta_0|>0$, $\epsilon=\operatorname{sign}\beta_0$,
$H=a_0\delta_0^2$. In a small neighbourhood set
$$
 t=\alpha-\epsilon\beta,\qquad
 \alpha=a+jt,\qquad \epsilon\beta=a-(1-j)t ,
$$
where $j=1$ if tilt is held and $j=0$ otherwise. Thus $a$ is free
only if both tail parameters are free, and otherwise equals $a_0$.
The free side vector $\theta$ consists of the free entries of
$(a,\delta,\mu)$. For one observation let $b$ be the displayed
log density above at $\alpha=a,\beta=\epsilon a,\gamma=0$. Let
$B_n$ be its sample sum, $I$ its free score covariance and $B_n^*$
the best log likelihood on the matching side. Put
$$
 S_n=n^{-2}\sum_i\epsilon(X_i-\mu_0),\qquad
 W_n=n^{-1/2}\nabla_\theta B_n(\theta_0).
$$
Use empty vector and zero quadratic-form conventions when no side
coordinates are free.

**Joint law.** For independent $G\sim N(0,1)$ and $W\sim N(0,I)$,
$$
 \begin{aligned}
 (S_n,W_n)&\Rightarrow(H/G^2,W),\\
 \sqrt n(\hat\theta-\theta_0)&\Rightarrow I^{-1}W,\\
 (n^2\hat t,\ n\hat\delta\hat\gamma)&\Rightarrow
                   (G^4/(2H),G^2),\\
 (2(L_n^*-B_n^*),2(L_n^*-L_n^0))&\Rightarrow
                   (G^2,G^2+W^TI^{-1}W).
 \end{aligned}
$$
The side-only estimator has the same root-$n$ limit with the same $W$.
With $\alpha$ held the gap is exactly $-\epsilon(\hat\beta-\beta_0)$,
whereas with $\beta$ held it is $\hat\alpha-\alpha_0$. With both free
use the displayed chart. In particular the scale, location and one
shape can all be held simultaneously.

**Proof.** The [side derivative and stable sum arguments](../evaluations/2026-12-13-nig-sides.md#2-regular-information-on-the-side)
are for the full side at the sampling law and pass to any score subvector.
Briefly $Y=\epsilon(X-\mu_0)=a_0 U+\sqrt U Z$ for
$U\sim\delta_0^2/G^2$ and independent standard normal $Z$.
The Laplace transform of $U$ is $\exp(-\delta_0\sqrt{2s})$ at $s\ge0$,
so the scaled sum of the mixing variables has the same law as one.
The normal remainder has vanishing conditional variance in probability.
The side derivatives through order three on a small box are bounded by
$C(1+Y_-)$, where $Y_-=\max(0,-Y)$ has an exponential tail. These
bounds yield the information identity and the uniform Hessian law.
The score in $a$ grows linearly on the left and the other two are
bounded. On the right the scale score tends to $1/\delta_0$ and the
location score to zero, with the latter nonzero in the opposite tail.
Hence every nonempty block has positive definite information. The
characteristic-function cross term for $Y/n^2$ and the score divided
by $\sqrt n$ is $O(n^{-3/2})$ by the $y^{-3/2}$ right density tail,
bounded right-tail score and exponential left tail. This gives
independence in the limit.

In the chosen coordinates the exact contrast uses
$$
 L_n=B_n(a+jt,\delta,\mu)+n\delta\sqrt{t(2a+(2j-1)t)}
             -t\sum_i\epsilon(X_i-\mu).
$$
The first argument of $B_n$ is an auxiliary evaluation, unrestricted
by a hold. In particular at **held $\alpha$** the radical contains
$2a-t$ and the side sum does not change with $t$. For either $j$,
the positive square-root term strictly beats the order-$t$ costs on
a small inward move, for every fixed sample. Thus no matching side
point maximizes. The global result above puts every optimum nearby.

Put $u=n\sqrt t$, $v=\sqrt n(\theta-\theta_0)$. Strict side curvature,
the $O_P(n)$ uniform bound on the auxiliary derivative and the exact
contrast give, for any nearby competitor beating truth,
$$
 0\le L_n-L_n^0\le O_P(1)\|v\|-c\|v\|^2+Cu-
                           (S_n-O_P(1/n))u^2 .
$$
The positive stable limit bounds $S_n$ away from zero with arbitrarily
high probability. Thus all maximizers have $v,u=O_P(1)$. On bounded
boxes with $u\ge0$ the contrast becomes
$$
 W_n^Tv-v^TIv/2+\delta_0\sqrt{2a_0}\,u-S_nu^2+o_P(1).
$$
The remainder is uniform through two derivatives, by the third derivative
bounds, $jt=ju^2/n^2$ and smoothness of $\sqrt{2a+(2j-1)u^2/n^2}$
near $a_0>0$. Taking $S_n$ in a compact positive interval and $W_n$
in a bounded set loses arbitrarily little probability. On large enough
boxes strict concavity then gives uniqueness and the maximizer differs
by $o_P(1)$ from $(I^{-1}W_n,\delta_0\sqrt{2a_0}/(2S_n))$.
This also applies on the side with $u=0$ and proves the joint law.
For example with only tilt free the exact maximizer satisfies
$\hat\beta=\alpha(\bar X-\mu)/\sqrt{\delta^2+(\bar X-\mu)^2}$
by direct differentiation, giving the same $n^2$ law.

## Cauchy truth with either or both regular coefficients held

Use $X_i'=(X_i-\mu_0)/\delta_0$,
$m=(\mu-\mu_0)/\delta_0$, $s=\delta/\delta_0$,
$t=n\delta_0\alpha$, $b=n\delta_0\beta$. Let $\eta$ denote the
free entries of $(m,s-1)$, possibly empty. Here $\beta$ is free or
held at **zero** and $\alpha$ must be free. Denote the best Cauchy
log likelihood under the same holds by $L_C^*$.

Draw a Poisson process with intensity $dx/(\pi x^2)$ on the punctured
line, with points $x_i$. Define
$$
 S=\lim_{r\downarrow0}\sum_{|x_i|>r}x_i,\qquad
 C(t)=\sum_i L(t|x_i|),\qquad
 L(z)=-\log(z K_1(z)),\qquad L(0)=0 .
$$
Here $K_j$ are modified Bessel functions of the second kind.
For free tilt let $H=\sqrt{1+S^2}$ and otherwise $H=1$.
Let $T>0$ solve $C'(T)=H$, put $B=TS/H$ for free tilt and $B=0$
otherwise, and $M=TH-C(T)$. Independently take $Z\sim N(0,I)$
where $I=\tfrac12\mathrm{Id}$ on the free regular coordinates.
With the same empty-block convention the joint law is
$$
 (\bar X',\sqrt n\hat\eta,\hat t,\hat b,L_n^*-L_C^*,2(L_n^*-L_n^0))
 \Rightarrow (S,I^{-1}Z,T,B,M,2M+Z^TI^{-1}Z).
$$
Here $S$ is standard Cauchy, $|B|<T$ and $M>0$ almost surely.

**Proof of transfer.** The [Cauchy calculation](../evaluations/2026-12-13-nig-cauchy.md#1-exact-profiling-and-radial-curvature)
gives the exact improvement at the same regular coordinates after
profiling tilt,
$$
 t H_n-C_n(t,\eta),\qquad C_n=\sum_i L(tR_i/n),\qquad
 R_i=\sqrt{s^2+(X_i'-m)^2}.
$$
For free tilt $H_n=\sqrt{s^2+(\bar X'-m)^2}$ and the optimizing
$b=t(\bar X'-m)/H_n$ is strictly inside $(-t,t)$ for $t>0$.
With tilt held, $H_n=s$ and $b=0$. The formula remains exact under
either deletion from $\eta$. Since $L'=K_0/K_1$ increases strictly
from zero to one, the radial objective is strictly concave with
positive right derivative at zero. The Cauchy face itself cannot win.

The [Poisson convergence and derivative estimates](../evaluations/2026-12-13-nig-cauchy.md#2-poisson-sums-and-the-regular-score)
hold on a full regular box. In particular, jointly with $\bar X'$,
$C_n$ and its $t$ derivative converge on compact $t$ intervals to
$C,C'$ independently of the regular score CLT. Indeed the Cauchy
score $(2x,x^2-1)/(1+x^2)$ is bounded, its covariance is
$\tfrac12\mathrm{Id}$ and the signed sum uses symmetric truncation.
The uniform error in replacing $R_i$ by $|X_i'|$ and the norm of
$\nabla_\eta C_n$ are $O_P(n^{-r})$ for any $0<r<1$ on those boxes,
also after coordinate deletion. The limiting derivative increases
strictly from zero to infinity because $\sum|x_i|=\infty$ almost surely.
Thus $T$ exists uniquely.

Global consistency makes $H_n$ at the fitted coordinates differ from
its value at truth by $o_P(1)$. For large fixed $K$, $H-C'(K)$
is negative with arbitrarily high probability. Concavity confines
every fitted $t$ to bounded intervals, and compact convergence gives
the joint limit of $(\hat t,\hat b)$, with $\hat t$ bounded away
from zero in probability. The regular score perturbation from the
profile is $O_P(1)$, so the regular score equation and the Cauchy
Hessian law on the free block give the same first-order expansion
as the restricted Cauchy fit. Their difference is $O_P(1/n)$ by
subtracting the score equations, hence the loss in Cauchy log
likelihood is $o_P(1)$. This gives the stated gains.

For uniqueness, on compact $t$ intervals away from zero the regular
Hessian is bounded above by $-cn\,\mathrm{Id}$ with high probability
on a small box, using convexity of $C_n$ in the regular coordinates.
The mixed derivatives are bounded by the [profile estimates](../evaluations/2026-12-13-nig-cauchy.md#3-localization-and-maximization).
One observation with $|X_i'|/n$ in a fixed compact subinterval of
$(0,\infty)$ gives a uniform strictly positive lower bound on
$\partial_t^2 C_n$. By widening that subinterval the probability of
this event can be made arbitrarily close to one. The joint Hessian
is therefore strictly negative definite on a convex box containing
all maximizers with arbitrarily high probability. With no regular
coordinates, strict radial concavity alone suffices. This proves
ordinary attainment and uniqueness with probability tending to one.
