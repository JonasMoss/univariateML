# FKML identification, consistency and sample extremes

[Issue #114](https://github.com/JonasMoss/univariateML/issues/114).
These are written proofs for iid samples at a fixed true parameter. Use the
[FKML existence report](../evaluations/2026-11-25-gld-math-report.md)
for the density convention and compact-branch bounds.

Let $\theta=(\mu,\sigma,a,b)\in\mathbb R\times(0,\infty)\times[-1,1]^2$.
Write $T_t(v)=(v^t-1)/t$ for $v>0$, with $T_0(v)=\log v$, and set

$$
Q(u)=\mu+\sigma q(u),\quad q(u)=T_a(u)-T_b(1-u),\quad
Q'(u)=\sigma D(u)=\sigma[u^{a-1}+(1-u)^{b-1}].
$$

Use the one-sided interior density at a finite endpoint and zero outside.

## Identification on the fitted square

Equal distributions give the same quantile on $(0,1)$ and hence the same
derivative. The two exponents can be recovered separately,

$$
a-1=\lim_{u\downarrow0}\frac{\log Q'(u)}{\log u},\qquad
b-1=\lim_{u\downarrow0}\frac{\log Q'(1-u)}{\log u}.
$$

Indeed at the left edge $Q'(u)\sim\sigma u^{a-1}$ if $a<1$, while
$Q'(u)\to2\sigma$ if $a=1$. Reflect for the right edge.
Now $\sigma=Q'(1/2)/D(1/2)$ and $\mu=Q(1/2)-\sigma q(1/2)$.
Equivalently the median $m$ and IQR $s$ recover
$\sigma=s/[q(3/4)-q(1/4)]$ and $\mu=m-\sigma q(1/2)$.
This change of coordinates and its inverse are continuous since $D>0$.

## Strong consistency of global fits

[Lean](../../lean/Asymptotics/Families/FKMLStrong.lean) proves the result
at every fixed truth on $[-1,1]^2$, including the edges and corners.
The sampling law is the Lebesgue density in physical coordinates.
`Strong.held_mle` covers all 15 nonempty free subsets on one event.
Every held value must match the truth. More generally, `Strong.attained`
gives simultaneous attainment for every closed restriction containing
the truth and every $n\ge3$.

`Strong.consistent` compares the extended log likelihood directly with
truth. It needs neither uniqueness nor a measurable choice among ties.
This pointwise result gives no uniform rate for moving truths and assumes
the ideal likelihood. A numerical fit needs a corresponding error bound.

Let $\ell_n$ denote **average** log likelihood and $\theta_0$ the truth.
Almost surely every sequence with
$\ell_n(\theta_n)\ge\ell_n(\theta_0)-o(1)$ converges to $\theta_0$.
In particular this includes every all-free global maximizer, which exists
almost surely for $n\ge3$ by strict sub-half attainment and absence of ties.
The claim also covers approximate global fits in any fixed subset containing
the truth, provided the same likelihood inequality holds.

**Proof.** The true average tends almost surely to a finite $h$ by the
strong law. Indeed $2\le D(u)\le 2/[u(1-u)]^2$, so $\log D(U)$ is
integrable for $U$ uniform. By the existence report, uniformly in the square,

$$
f_\theta(x)\le\min\{1/\sigma,\ 9\sigma/(x-\mu)^2\}.
$$

Choose $\delta>0$ so every interval of length $2\delta$ has true mass
below $1/4$, possible by bounded density. By uniform empirical CDF convergence,
eventually every such open interval contains at most a third of the sample.
For $\sigma\le1$, bound those inside the interval about $\mu$ by $1/\sigma$
and those outside by $C\sigma$, with $C=\max(1,9/\delta^2)$. Hence
$\ell_n\le\log C+(\log\sigma)/3$. Also $\ell_n\le-\log\sigma$.
Thus the level $\ell_n\ge h-1$ eventually forces deterministic bounds
$0<c\le\sigma\le d<\infty$. Choose $M$ with true mass above $3/4$
in $[-M,M]$. Eventually at least half the sample lies there. For
$|\mu|>M$ these factors are bounded by $9d/(|\mu|-M)^2$ and all others
by $1/c$. This excludes large $|\mu|$ on the same level. We have a fixed
compact box $K$ containing the truth and eventually all near maximizers.

On $K$, log density (allowing $-\infty$) is jointly upper semicontinuous
by the endpoint argument in the existence report and bounded above by
$-\log c$. At each $\theta\ne\theta_0$ the expected log density is
strictly below $h$ by the information inequality and identification.
Take the supremum of log density over a closed ball about $\theta$ intersected
with $K$. This is measurable by upper semicontinuity and compactness.
As radii shrink these suprema decrease pointwise to the log density.
By monotone convergence applied to their difference from the upper bound,
some ball has expected supremum strictly below $h$. Truncating this supremum
from below at a sufficiently negative constant preserves the strict gap.
For each integer $j\ge1$, finitely many such ball interiors cover the part of
$K$ at distance at least $1/j$ from the truth. Apply the strong law to their
bounded envelopes, then intersect the probability-one events over $j$.
This excludes every such part eventually and proves the claim.

**Lean proof.** On compact parameter sets the radial bound gives
$f_q(x)\le C/(1+x^2)$. Its three-quarter power integrates, enough to
control $f_0|\log f_0|$ even at shape $-1$. The formal proof uses
$\log(f_q/f_0)\le 2(\sqrt{f_q/f_0}-1)$ wherever $f_0>0$.
Identification makes the expected square root strictly less than one
for every incorrect candidate. The [almost-sure exclusion lemmas](../../lean/Asymptotics/Confine/Strong.lean)
carry this gap through a finite cover. A countable sequence of radii
then gives one event for every competitive sequence.

## Joint sample extremes, including unequal rates

Put $Y_L=(X_{(1)}-\mu)/\sigma$ and $Y_R=(\mu-X_{(n)})/\sigma$.
For independent mean-one exponentials $E_L,E_R$ and
$c_t=1+\mathbf 1_{\{t=1\}}$, the joint limit on the entire square is

$$
\left(n^a[Y_L-T_a(1/n)],\ n^b[Y_R-T_b(1/n)]\right)
\Rightarrow
\left(c_aT_a(E_L)+c_a-1,\ c_bT_b(E_R)+c_b-1\right).
$$

Indeed for uniform order statistics put $V_L=U_{(1)}$ and
$V_R=1-U_{(n)}$. The joint survival at $x,y\ge0$ of $(nV_L,nV_R)$
is $[1-(x+y)/n]_+^n\to e^{-x-y}$. On either side with shape $t$
and opposite shape $r$, we have $Y=T_t(V)-T_r(1-V)$ and

$$
n^t[Y-T_t(1/n)] = T_t(nV)+n^t[V+O(V^2)].
$$

The correction vanishes in probability for $t<1$. At $t=1$ it tends
jointly to the same exponential as $nV$. This gives the extra unit in the centered limit, since $T_1(E)+E=2T_1(E)+1$.

In particular for $a,b>0$ with $L=\mu-\sigma/a$ and $R=\mu+\sigma/b$,

$$
\big(n^a(X_{(1)}-L),\ n^b(R-X_{(n)})\big)
\Rightarrow
\sigma\left(\frac{c_a}{a}E_L^a,\frac{c_b}{b}E_R^b\right).
$$

The factor two at shape one agrees with the endpoint density $1/(2\sigma)$.
At $(a,b)=(0.6,0.9)$ the sample gaps therefore shrink at different rates.

## Further results

The [held-parameter analysis](subsets.md) treats finite-sample uniqueness.
For fitted endpoints see the [mixed-rate argument](asymptotics.md) and
[contact laws](contact.md). These concern the mathematical global optimum.
A numerical candidate may fail to reach that optimum.
