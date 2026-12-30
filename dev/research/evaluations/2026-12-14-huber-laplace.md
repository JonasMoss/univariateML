# Fitting all three Huber parameters at Laplace truth

Written proof, 14 December 2026. This uses
[global consistency](2026-12-14-huber-global.md) and adapts the
[double Pareto argument](2026-12-13-gb2-edges.md#double-pareto-truth)
to a compactly supported change in log density. The
[state-space derivation](2026-12-30-huber-markov.md) explains how to simulate
the limiting likelihood on a logarithmic grid.

**Lean status.** With $m=s=0$ and $0\le u=n^{1/3}h\le T$ for fixed
$T>0$, [HuberCore.likelihood_limit](../../lean/Asymptotics/Families/HuberCoreLikelihood.lean)
proves convergence in the uniform topology to the Gaussian law in (1),
specified by its mean and covariance. In
[HuberCoreFit](../../lean/Asymptotics/Families/HuberCoreFit.lean),
`fit_limit` covers every measurable choice maximizing on the window
with probability tending to one. The reported pair in `tuning_limit`
is $(n^{1/6}\widehat\epsilon,\text{gain})$ for a measurable maximizer.
The comparison in `beat_truth` is against the specified Laplace density.

[HuberCore.profiled_limit](../../lean/Asymptotics/Families/HuberProfileFit.lean)
allows a fresh fit at every cutoff over a common compact search for
location and effective scale $b$, within a bounded root-$n$ box about
standardized truth. The same pair now measures gain over the best Laplace
fit in that search. Its limit is independent of the limiting two scores,
which have joint law $N(0,I_2)$. The companion `plugin_limit` allows
any root-$n$ tight plug-in.

[HuberCore.beat_fitted_face](../../lean/Asymptotics/Families/HuberBeatFace.lean)
proves that a finite trial in the window strictly beats the best
Laplace fit over **all** locations and positive scales with probability
tending to one.

[HuberCore.window_fit](../../lean/Asymptotics/Families/HuberWindowFit.lean)
allows all locations and all positive effective scales on $0\le u\le T$.
It gives the joint limit of $n^{1/6}\hat\epsilon$, gain over the best
Laplace fit and the two root-$n$ nuisance errors, using $\hat b-1$
at standardized truth. The nuisance limit is $N(0,I_2)$, independent
of the limiting cutoff process. The theorem `near_face_gap` also excludes
uniformly near-optimal trials with $u$ close to zero.

[HuberCore.global_rates](../../lean/Asymptotics/Families/HuberCoreEscape.lean)
excludes large widths uniformly over all competitive triples.
[HuberCore.result](../../lean/Asymptotics/Families/HuberCoreResult.lean)
gives the global law at standardized truth.
[HuberCore.physical_result](../../lean/Asymptotics/Families/HuberCorePhysical.lean)
includes the reported scale and cutoff, which share the same sixth-root
limit. With probability tending to one every global winner is interior.
Finite-sample uniqueness remains a written argument. See the
[verification commands](../asymptotics-coverage/written.md#huber-likelihood-windows).

**Result.** With probability tending to one the exact global maximum
is unique and finite. The fitted Gaussian core has halfwidth of order
$n^{-1/3}$, while the reported scale and tuning constant both have
order $n^{-1/6}$. The location and the ratio of scale to tuning have
ordinary Gaussian errors of order $n^{-1/2}$. The gain over the best
Laplace law has a nondegenerate, strictly positive limit.

## Coordinates and law

Take iid Laplace observations with location $\mu_0$ and scale $b_0>0$
in the convention $f(x)=\exp(-|x-\mu_0|/b_0)/(2b_0)$. Use the
[Huber model](../../../univariateML-cpp/include/cppunivariate/distributions/huber/README.md)
with all parameters free and the closure including its normal and
Laplace faces. Write
$$
 Y=(X-\mu_0)/b_0,\qquad b=\sigma/\epsilon,\quad h=\epsilon^2,
 \qquad m=(\mu-\mu_0)/b_0,\quad s=\log(b/b_0).
$$
Use $h=0$ for the Laplace face and put $\theta=(m,s)$. The physical
halfwidth of the quadratic part of the Huber loss is $\sigma\epsilon=bh$.
Write $L_n^*$ for the maximum total log likelihood in the closure,
$L_n^0$ for its value at truth and $L_n^{\rm Lap}$ for the best
Laplace value, allowing both location and scale to vary.

For $u>0$ put $k_u(x)=(u-|x|)_+^2/(2u)$ and $k_0=0$.
With standard Brownian motion $W$ on the positive half-line define
$$
 Q(u)=-\int_0^u k_u(x)\,dW(x)-u^3/40,\qquad u\ge0 .            \tag{1}
$$
Use the continuous version. Almost surely there is a unique maximizer
$U$, with $0<U<\infty$ and $M=Q(U)>0$. For simulation the random
term also equals $-u^{-1}\int_0^u(u-x)W(x)\,dx$ for $u>0$.

**Theorem.** The probability of a unique finite global maximum
tends to one. For any measurable closed maximizing choice, using
arbitrary fallbacks outside the chart, jointly
$$
 \begin{aligned}
 (\sqrt n\,\hat\theta,\ n^{1/3}\hat h)&\ \Rightarrow\ (Z,U),\\
 (n^{1/6}\hat\epsilon,\ n^{1/6}\hat\sigma/b_0)&\
       \Rightarrow\ (\sqrt U,\sqrt U),\\
 2(L_n^*-L_n^{\rm Lap})&\ \Rightarrow\ 2M,\\
 2(L_n^*-L_n^0)&\ \Rightarrow\ Z^T Z+2M ,
 \end{aligned}                                                 \tag{2}
$$
where $Z\sim N(0,\mathrm{Id}_2)$ is independent of $W$. The second
component of $\sqrt n\hat\theta$ can be replaced by
$\sqrt n(\hat b/b_0-1)$. In particular the probability of selecting
the exact Laplace face tends to zero. This is a claim about the
mathematical maximum. A search that treats likelihood gains below
a numerical margin as ties need not have the same behavior.

## 1. Deterministic likelihood loss

Write $f_\theta(y)=\exp(-s-e^{-s}|y-m|)/2$ and use $E$ for
expectation at truth. Completing the square in the Huber loss
shows that the total log likelihood gain over truth is
$$
 L_n(\theta,h)-L_n^0
 =\sum_i V(Y_i)-n\log E e^{V(Y)},\qquad
 V=\log(f_\theta/f_0)-e^{-s}k_{e^s h}(\cdot-m).              \tag{3}
$$
Indeed at $z=e^{-s}(y-m)$ the loss is
$\rho_\epsilon(z/\epsilon)=|z|-h/2+k_h(z)$ both inside and outside $|z|\le h$.
The normalizing constant in (3) thus includes exactly the change
in probability mass from smoothing the peak.

Set $S(y)=(\operatorname{sign}y,|y|-1)^T$ and
$\eta=\|\theta\|+h^{3/2}$. The score $S$ has mean zero and
covariance $\mathrm{Id}_2$ by symmetry and the standard exponential
law of $|Y|$. Uniformly as $\eta\to0$,
$$
 E V-\log E e^V=-\tfrac12\|\theta\|^2-h^3/40+o(\eta^2).          \tag{4}
$$
In fact $\log(f_\theta/f_0)$ is bounded in absolute value by
$C\|\theta\|(1+|y|)$ and equals $\theta^T S+o_{L^2}(\|\theta\|)$
by differentiation away from zero and dominated convergence. The
subtracted kernel is bounded by $h/2$ on an interval of length
$2e^s h$ and zero elsewhere. Its mean is $O(h^2)$, its cross moment
with the log ratio is $O(\|\theta\|h^2)$ and its second moment is
$$
 h^3 e^s\int_{-1}^1 k_1(x)^2 f_0(m+e^s h x)\,dx
   = h^3(1/20+o(1)).
$$
Finally $E[|V|^3e^{|V|}]=O(\|\theta\|^3+h^4)$ by the exponential
tail and the same kernel bound. Expanding the exponential and then
the logarithm gives (4).

## 2. Localization

Let $\mathbb C_n g=\sum_i(g(Y_i)-E g(Y))$. The expected supremum
of the absolute centered counts over intervals in $[-T,T]$ is
$O(\sqrt{nT})$, and on the full line is $O(\sqrt n)$. Indeed
symmetrize with independent signs, condition on the sample and
order the points in the window. Each signed interval sum is bounded
by twice the maximum absolute partial sum, which has conditional
second moment bounded by four times the window count by the martingale
maximal inequality. Take expectations and use bounded density.

For $|m|\le T$ and $0\le t\le T$ the expected supremum of
$|\mathbb C_n k_t(\cdot-m)|$ is therefore $O(\sqrt n T^{3/2})$.
Each kernel is supported on $[-2T,2T]$ with total variation at most
$T$, so integration against the centered counts gives the bound.
Likewise the expected supremum for either the $m$ or $t$ derivative
at $t>0$ is $O(\sqrt{nT})$. Inside the window $|y-m|<t$ these
derivatives are
$$
 \operatorname{sign}(y-m)(1-|y-m|/t),\qquad
 \tfrac12(1-(y-m)^2/t^2),
$$
zero outside, with total variation bounded by a universal constant.
Piecewise integration along parameter segments suffices at kinks.

For the Laplace log ratio, on $\|\theta\|\le r$ the expected
supremum of its centered sum is $O(\sqrt n\,r)$. After removing
$\theta^T\mathbb C_n S$ it is $O(\sqrt n(r^2+r^{3/2}))$.
Indeed the scale coefficient $1-e^{-s}$ of $|y|$ differs from
$s$ by $O(r^2)$ and the absolute deviation change is an integral
of signed step functions over a location shift of length at most
$r$. Replacing these by the sign at zero costs $O(r\sqrt{nr})$
by the localized count bound, and the factor $e^{-s}$ on the
location change contributes $O(\sqrt n\,r^2)$ to the error.

On $\eta\le r$ use $T=2r^{2/3}$ for the kernel, giving
$E\sup_{\eta\le r}|\mathbb C_n V|\le C\sqrt n\,r$ for small $r$.
In a shell $r/2<\eta\le r$ a competitor to truth requires at least
$c n r^2$ centered fluctuation by (4). Markov's inequality and
summation over doubled radii beginning at $M_0/\sqrt n$ bound the
probability of such competition beyond that radius within a fixed
small neighborhood by $C'/M_0$. The global consistency theorem
excludes full-model winners elsewhere, including the normal face,
with probability tending to one. The restricted Laplace fit is
consistent as well, since every sample median tends to the unique
population median and its mean absolute deviation tends to the
true scale by the strong law and the triangle inequality.
Thus $\sqrt n\,\eta=O_p(1)$ simultaneously
for the winners in the full and Laplace problems.

## 3. Process limit

Put $\theta=v/\sqrt n$ and $h=u n^{-1/3}$. Uniformly on bounded
sets of $(v,u)$ with $u\ge0$, replacing the centered kernel term by
$\mathbb C_n k_h$ costs $o_p(1)$. The $m$ and width shifts have
sizes $O(n^{-1/2})$ and $O(n^{-5/6})$ respectively, while the centered
derivatives are $O_p(n^{1/3})$ by section 2. The coefficient change
is $O(n^{-1/2})$ times a tight kernel sum after centering. The same
derivative bound gives tight Lipschitz constants for the centered
process in $u$, also up to zero by continuity.

The joint limit of $n^{-1/2}\sum_i S(Y_i)$ and
$\mathbb C_n k_{u n^{-1/3}}$ is the independent pair
$Z,\int_0^u k_u(x)dW(x)$. For finite lists of $u$ this follows
from the triangular array CLT. The kernel summands are uniformly
$O(n^{-1/3})$, and substitution of $x=n^{1/3}|y|$ gives the limiting
covariances $\int_0^\infty k_u k_{u'}\,dx$. The cross covariances
with the normalized score are $O(\sqrt n\,n^{-2/3})$ since the
score is bounded near zero. Tightness just proved gives convergence
in the compact uniform topology. Equations (3) and (4) therefore
give the local contrast limit
$$
 v^TZ-\|v\|^2/2+Q(u).
$$

## 4. Positive gain and uniqueness

Write $G(u)=Q(u)+u^3/40$. Integration by parts in (1) gives the
integrated Brownian representation. It gives
continuity at zero and finite expected absolute supremum on $[0,1]$.
Under scaling $u\mapsto Tu$ its law is multiplied by $T^{3/2}$.
Markov's inequality on dyadic intervals and Borel–Cantelli show
$G(u)=o(u^3)$ almost surely at infinity. For $0<v\le u$ the
covariance is at most $Cuv^2$. Hence the standard normals
$\sqrt{20}\,G(2^{-j})/2^{-3j/2}$ have correlations at lag $k$
bounded by $C2^{-k/2}$. The fraction exceeding one among the first
$N$ has variance tending to zero by asymptotic independence at large
lags. Its expectation is fixed and positive, so almost surely there
are infinitely many exceedances (apply the same bound after any
fixed starting index). Thus $\max Q>0$ almost surely.

Condition on the Gaussian noise orthogonal to $k_1$ in $L^2(0,\infty)$.
The maximum over $u$ is a finite convex function of the remaining
independent normal coordinate. Indeed changing that coordinate adds
a multiple of $\langle k_u,k_1\rangle$, of at most linear growth,
so the cubic still dominates simultaneously for all changes.
The maximum is measurable by continuous paths and rational trials.
At differentiability points all maximizers have the same slope by
touching from below. The slope is strictly monotone in $u$, since
$k_u$ increases strictly on a common interval of positive length
as $u$ increases, including comparison with zero. Conditional
absolute continuity gives uniqueness almost surely. The maximum
has unbounded support by comparison to $Q(1)$.

Compact process convergence and tightness now transfer the maximizers
and values jointly, also for the restriction $u=0$. For example
extract a joint weak limit with both maximizing choices, then compare
to every fixed rational trial by continuity. The unique maximizing
points force both limits. This yields (2) since the restricted
quadratic has maximum $Z^T Z/2$ at $Z$. The strictly positive gain
excludes a Laplace tie or win with probability tending to one, and
the normal was already excluded. Thus the open model attains the
supremum with probability tending to one.

### Uniqueness of the sample fit

For clarity, uniqueness of the process alone would allow several
sample optima close together. Use a countable compact exhaustion of
the **finite** parameter space. On each box the maximum total log
likelihood is locally Lipschitz in the data by the bounded spatial
derivatives there. By Rademacher's theorem the maxima over these
nested boxes are all differentiable at almost every sample. At any
two global finite winners the objectives touch the same differentiable
box maximum from below on a box containing both. Hence their
derivatives in each data coordinate agree.

With arbitrarily high probability all winners have
$|m|\le C n^{-1/2}$, $e^s\to1$ and $h\ge c n^{-1/3}$ for some
fixed $C,c>0$, by tightness and the positive limit for every
selection (equivalently select extremal coordinates among winners).
Then every datum with $|Y_i|\le c n^{-1/3}/4$ lies in the core of
every winner for large $n$. There are at least two such distinct
data with probability tending to one by the binomial count, and
also a common tail observation with $Y_i>1$. In physical units the
spatial derivative is $-(X_i-\mu)/\sigma^2$ in the core and $-1/b$
on this right tail. Two distinct core arguments identify $\mu,\sigma$
and the tail identifies $b$, hence also $\epsilon$. Letting the
exceptional probability tend to zero proves the asserted uniqueness.
$\square$
