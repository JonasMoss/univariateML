# Gamma transformations, grouped observations and integer limits

This is a written exhaustion of the weak probability-law closure on the
real line for twelve families and their 48 nonempty free-coordinate
regimes. Fix every held coefficient at its supplied admissible value.
Each list adds to the ordinary finite-parameter laws in that slice.
An atom location $x$ denotes the whole probability law $\delta_x$.
An atom at the endpoint of a continuous support is included even when
the original density was defined only on the open support.

**Comparison with [Level II](../asymptotics-coverage/README.md).**
The [75 mapped rows](../asymptotics-coverage/coverage.csv) include
every nondegenerate limit below. All 33 continuous regimes also admit
point masses outside that inventory. The five discrete families already
include their possible atoms, adjacent mixtures and singletons.
This comparison is by law and held mask. It does not identify a
likelihood value at an atom by continuity from nearby densities.

## One log-gamma calculation

Let $G_k$ have gamma shape $k>0$ and unit rate. With $N$ standard normal
and $E$ unit exponential,
$$
 \sqrt{k}\log(G_k/k)\Rightarrow N\quad(k\to\infty),\qquad
 k\log G_k\Rightarrow -E\quad(k\downarrow0).
$$
For the first claim expand the moment generating function
$e^{-t\sqrt{k}}(1-t/\sqrt{k})^{-k}$ and use the delta method.
For the second, put $y=e^{-u/k}$ for $u>0$. Integration gives
$e^{-y}y^k/\Gamma(k+1)\le P(G_k\le y)\le y^k/\Gamma(k+1)$.
At positive finite shape limits use continuity of the gamma law.

Here is the sequence test used below. Write the positive variable as
$X_n=\exp(B_n+t_n Z_n)$, with $t_n>0$ and $Z_n\Rightarrow Z$ continuous
and nondegenerate. Pass to subsequences with limits of $t_n,B_n$
in the extended line and, when $t_n\to\infty$, of $B_n/t_n$ as well.

* For bounded $t_n\to t$ and $B_n\to B$ finite, the limit is
  $\exp(B+t Z)$, including $\delta_{\exp B}$ at $t=0$.
  For $B_n\to-\infty$ the result is $\delta_0$, and for
  $B_n\to+\infty$ there is no tightness.
* For $t_n\to\infty$ and $B_n/t_n\to b$ finite, tightness holds
  exactly when $P(Z+b>0)=0$. The limit is then $\delta_0$.
  Indeed $(\log X_n)/t_n\Rightarrow Z+b$, which has no atom at zero.
  A positive part sends positive mass beyond every finite bound.
  For $b=-\infty$ the limit is also $\delta_0$ and for $b=+\infty$
  there is no tightness.

Thus even a diverging log spread can give a genuine zero atom for
$Z=-E$ at $b=0$. It cannot give a mixture of zero with a positive law.
The tests are exhaustive since every subsequence can be refined in
this way. A sequence converges to a law exactly when all such refinements
give that same law.

## Gamma, inverse gamma, log gamma and Nakagami

The table gives **all** additional laws via their atom locations.

| Family | Variable | All free | First shape held | Second coefficient held |
|---|---|---|---|---|
| gamma | $\theta G_k$ | $[0,\infty)$ | $0$ | $0$ |
| invgamma | $\beta/G_\alpha$ | $[0,\infty)$ | $0$ | $0$ |
| lgamma | $\exp(G_k/r)$ | $[1,\infty)$ | $1$ | $1$ |
| naka | $\sqrt{\Omega G_m/m}$ | $[0,\infty)$ | $0$ | $0,\sqrt{\Omega}$ |

The coefficient pairs are (shape, scale), (alpha, beta),
(shapelog, ratelog) and (shape, scale), respectively. In particular
log gamma here means that the **logarithm of the observation** has
the gamma law.

For $A G_k^{\epsilon}$, $\epsilon=\pm1$, use $B=\log A$ and
$t=1/k$ at small $k$, with limiting $Z=-\epsilon E$. At large
$k$ use $B=\log A+\epsilon\log k$ and $t=1/\sqrt{k}$.
At positive finite limiting shape take $t=1$ and
$Z_n=\epsilon\log G_k$. This proves exhaustion for gamma and inverse
gamma. Any positive atom is realized at large shape by fixing
$A k^\epsilon$ at that location. Zero is available by shrinking
$A$ or, at fixed $A$, by small shape for gamma and large shape for
inverse gamma. Exponentiating the gamma variable with $A=1/r$ gives
the log gamma row, since escape to positive infinity still prevents
tightness. For Nakagami apply the gamma argument with $A=\Omega/m$
and take the square root. At fixed $\Omega$ the small-shape test
has $m\log(\Omega/m)\to0$, whereas $G_m/m\to1$ in probability at
large shape. Varying $\Omega$ realizes the other listed atoms.

## Transformed and inverse transformed gamma

Write $k,p,a$ for shape1, shape2, scale and
$X=a G_k^{\epsilon/p}$, with $\epsilon=1$ for trgamma and
$\epsilon=-1$ for invtrgamma. Both $k,p$ must be free for any
new nondegenerate law.

* With $k,p$ free, $a_*\exp(-\epsilon t E)$ for every $t>0$
  is the power law ending at $a_*$ or the Pareto law starting there.
  Use the held $a$ for $a_*$ when applicable. Otherwise $a_*>0$ is arbitrary.
* With all three free there is also every lognormal law.

| Held | trgamma atom locations | invtrgamma atom locations |
|---|---|---|
| none, $k$ alone or $p$ alone | $[0,\infty)$ | $[0,\infty)$ |
| $k,p$ | $0$ | $0$ |
| $a$ | $\{0\}\cup[a,\infty)$ | $[0,a]$ |
| $a,k$ | $a$ | $a$ |
| $a,p$ | $0$ | $0$ |

For small $k$ use $B=\log a$, $t_n=1/(kp)$ and
$Z_n=\epsilon k\log G_k$. A finite positive limiting spread gives
exactly the power or Pareto laws, attained by taking $p=1/(kt)$.
For large $k$ use
$$
 B=\log a+\epsilon(\log k)/p,\qquad t_n=1/(p\sqrt{k}).
$$
A finite positive limiting spread requires $p\downarrow0$ and
forces $a$ to vary to keep $B$ finite. Choosing $p=1/(t\sqrt{k})$
and keeping $B$ fixed realizes any lognormal. For positive finite
limiting $k$ use $B=\log a$, $t_n=1/p$, $Z_n=\epsilon\log G_k$.
Any nondegenerate positive limit there is ordinary.

Positive atoms require vanishing spread and finite limiting $B$.
For fixed $a$ the only change from $a$ itself can occur at large
shape, where $(\log k)/p$ can tend to any nonnegative constant if
$p$ is free. At fixed $p$ it diverges. At fixed $k$ take $p\to\infty$
to recover $a$. With $a$ free and $p$ held, adjust $a$ to keep $B$
fixed at large shape. For zero take $a\downarrow0$ when free. At held
$a$ with $k$ free take $k\downarrow0$ for trgamma or $k\to\infty$
for invtrgamma at fixed $p$. If $a,k$ are both held, the only
diverging-spread limit has $Z$ of full support and $B/t_n\to0$,
so zero is impossible.

## Prentice generalized gamma

For gengamma use $k=Q^{-2}$ and
$$
 \log X=\mu+(\sigma/Q)\log(G_k/k)
$$
when $Q\ne0$, with $\mu+\sigma N$ at zero. The only new
nondegenerate laws are $e^{\mu_*}\exp(-\epsilon t E)$, $t>0$,
with $\epsilon=\pm1$, requiring both $\sigma,Q$ free. The endpoint
is fixed at $e^\mu$ if $\mu$ is held and otherwise arbitrary positive.

| Held | Atom locations |
|---|---|
| none or $Q$ alone | $[0,\infty)$ |
| $\sigma$ alone, $\sigma,Q$ or $\mu,\sigma$ | $0$ |
| $\mu$ alone | $0,e^\mu$ |
| $\mu,Q$ | $e^\mu$ |

For finite limiting $Q$ the standardized term
$Q^{-1}\log(G_k/k)$ converges to a full-support law, also for
$Q\to0$ by the normal limit above. Use $B=\mu$, $t_n=\sigma$.
For $Q\to\epsilon\infty$ take $B=\mu$, $t_n=\sigma|Q|$ and
$Z_n=\epsilon k\log(G_k/k)\Rightarrow-\epsilon E$.
Keeping $t_n=t$ gives the stated faces. In either chart positive
atoms require $t_n\to0$ and are realized with $\sigma\downarrow0$
at finite $Q$. Zero is attained with $\mu\to-\infty$ at fixed
$\sigma,Q$, or with $Q\to+\infty$ at fixed $\mu,\sigma$.
Holding $\mu,Q$ precludes both paths and gives no other one by
the diverging-spread test.

## Floors of gamma and normal variables

Write $j-1,j$ for an adjacent pair and $w$ for its mass at $j$.
Only $0<w<1$ is called a pair below. The observation is the floor
of the latent variable. Tightness of the two sequences is equivalent
because their distance is bounded by one.

| Family | All free | First coefficient held | Second coefficient held |
|---|---|---|---|
| dgamma (shape, rate) | Every nonnegative integer atom and every pair with $j\ge1$ | $\delta_0$ | $\delta_0$ |
| dnorm (mean, sd) | Every integer atom and every pair | $\delta_{\lfloor\mu\rfloor}$ for noninteger $\mu$, fair pair at $j=\mu$ for integer $\mu$ | No new law |

The latent gamma limits were classified above. A tight normal sequence
has bounded mean and scale by its quantiles. Continuous latent limits
pass through the floor, and concentration strictly inside a cell
forces its atom. At the latent gamma limit zero, positivity forces
cell zero. At a reachable integer boundary $j$ with both cells
available, only those two cells can survive. For a normal with
vanishing sd, $w$ is the limit of $\Phi((\mu-j)/\mathrm{sd})$.
For gamma concentration at $j\ge1$ one must have $k\to\infty$,
$k/r\to j$, where $r$ is rate. Then
$$
 P(G_k/r\ge j)=\Phi((k-rj)/\sqrt{k})+o(1)
$$
by the gamma CLT and uniform convergence to a continuous CDF.
Choosing either standardized offset to equal $\Phi^{-1}(w)$
realizes every claimed weight. A held normal mean at the boundary
gives exactly offset zero.

## Discrete Weibull

Set $u=-\log q>0$ for shape1 and $\beta>0$ for shape2.
At integers $j\ge1$ the survival probability is
$S_j=P(X\ge j)=\exp(-u j^\beta)$.

* Both free give all nonnegative integer atoms and all adjacent
  pairs with $j\ge1$.
* Held $q$ adds only the pair on $0,1$ of weight $q$ at one.
* Held $\beta$ adds only $\delta_0$.

Indeed $q\to0$ forces zero. For bounded $\beta$, pass to a limit
of $q,\beta$. Unless ordinary or concentrated at zero, the limiting
survivals stay bounded below as $j\to\infty$, violating tightness.
For $\beta\to\infty$, the ratio of successive negative log survivals
diverges at every fixed $j$. Thus at most one survival has a limit
in $(0,1)$, and all other limits are forced to one below and zero
above it. With no such index, tightness requires a finite step.
For a pair take $u=(-\log w)/j^\beta$. For an atom at $j\ge0$ take
$u=(j+1/2)^{-\beta}$. At fixed $q$ the first survival is already
specified, which proves the restriction.

## Discrete Laplace and discrete uniform

For dlaplace the integer location $m$ and scale $0<b<1$ give
maximum cell probability $(1-b)/(1+b)$. Tightness excludes
$b\to1$. With $b$ bounded away from one the geometric tails about
$m$ are uniformly tight, so $m$ must stay bounded. After fixing
it along a subsequence, only $b\to0$ gives a new law, namely
$\delta_m$. Thus with both free all integer atoms occur, with
location held just its own atom, and with scale held none.

For dunif tightness bounds the number of cells, since the mass of
any fixed finite interval is at most its cell count divided by the
total cell count. Both integer endpoints must then stay bounded.
Every limit is already a finite uniform law, including singletons
at any common endpoint compatible with the holds.
