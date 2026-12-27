# From pointwise root regularity to a Gaussian law

[Moving beta endpoints](beta-power.md) gives the normalized bounds for genbeta and NSBeta, the [20 masks](beta-power-masks.csv) and the separate costs of the one-edge and two-edge arguments.

[One two-point inequality](square.md) gives the fitted-law, parameter and efficiency theorems without VC. See the [guarded application screen](square-screen.csv), [GED pilot](efficiency.md) and [observation-dependent extension](square.md#a-version-with-an-observation-dependent-radius).

[Quantile scores](quantiles.md) give a first-derivative route for regular FKML, Tukey lambda, GEV and fixed-threshold GPD. See the [Lean source audit](quantile-sources.csv) and [FKML masks](quantile-masks.csv).

[The critical leakage case](critical.md) handles Burr and distinguishes bounded from unbounded positive measurement errors at zero mean.

[Continuous support edges](ur-continuous.md) give every sharp (UR) coefficient between zero and one in fixed-scale GB2.

[Applications of (UR)](ur-applications.md) cover Skellam, finite support faces and an exponential recording model with a sharp one-seventh allowance.

[Upper square roots](upper-roots.md) replace clipping by an integral mass check and put the complexity assumption on the upper functions.

[Intrinsic (U+H)](intrinsic-plus.md) gives the fitted-law and gain theorem on Hellinger balls, including the sharp normal-energy threshold.

The [one-sided root test](one-sided.md) allows moving downward errors and gives a sharp quadratic-budget counterexample.

See the [general submodel theorem and stress tests](submodel.md) for the paper argument and the two blocked Lean routes.

See the [model inclusion review](inclusions.md) for reuse across ordinary MLE proofs.

[PointwiseChart.gaussian](../../../lean/Asymptotics/Intrinsic/PointwiseChart.lean)
constructs the derivative and the score. If the derivative into $L^2$ is
already known, [FirstChart.gaussian_of_injective](../../../lean/Asymptotics/Intrinsic/RegularChart.lean)
accepts it directly. Use
[frame_of_reach](../../../lean/Asymptotics/Intrinsic/Frame.lean)
for the score construction alone, even without coordinates on the model.

[Application screen](screen.md) covers the full inventory, count comparisons and six Lean pilots.

For a parameter-consistent fit, [RootPatch.parameterLimit](parameter.md) removes both global cover and the scaled-chord measurability input.

[Moving powers](power.md) gives the sharp translation threshold and the GED root envelope.

[Inverse-information efficiency](efficiency.md) identifies the covariance in reported coordinates and tests the GED location theorem.

[GED location and scale](ged.md) uses the existing two-piece pullback theorem for the production limits.

## The pointwise theorem

Fix a family $Q$ of specified measurable, nonnegative densities of integral one
relative to $\mu$. Observe IID data from $p\,d\mu$. Write
$c(q)=2(\sqrt q-\sqrt p)$ and $H(p,q)=\|c(q)\|_2/2$.
Use the Borel structure on $L^2(\mu)$ and assume it is second countable.

* Take a finite-dimensional real normed space $E$ of dimension $d$,
  and a chart $f$ with $f(0)=p$. For almost every $x$, the real function
  $h\mapsto c(f(h))(x)$ is Fréchet differentiable at zero. Write $D_x$ for
  this derivative. Check **rank** by showing that for every $v\in E$,
  if $D_x v=0$ for $\mu$-almost every $x$, then $v=0$.
* On some closed ball of positive radius about zero, all chart values belong to
  $Q$ and almost every density section is continuous on the ball. For a single
  integrable $W$ and each $h$ in the ball,
  $c(f(h))(x)^2\le W(x)\|h\|^2$ almost everywhere.
  Every arbitrarily small chart ball maps onto a set containing a Hellinger
  neighborhood of $p$ in $Q$. This coverage uses actual density versions.
* On some Hellinger neighborhood the square roots have finite VC subgraph dimension.
* The fitted densities are Hellinger consistent and their scaled chords are
  a.e. measurable. For every $\epsilon>0$, with probability tending to one the
  fit belongs to $Q$, truth and fit are positive on the sample, and the fit is
  within $\epsilon$ of the supremum of the **total** log likelihood over
  sample-positive trials. This includes an exact MLE whenever these events hold.
  The Lean probability bounds use outer measure for exceptional sets.

Then $h\mapsto c(f(h))$ is Fréchet differentiable at zero in $L^2(\mu)$.
Its derivative is $Av=[x\mapsto D_xv]$. There are an invertible linear $B:E\to\mathbb R^d$ and a linear
isometry $J:\mathbb R^d\to L^2(\mu)$ with $A=JB$ such that

$$\sqrt n\,c(\widehat q_n)\Rightarrow JZ,\qquad Z\sim N(0,I_d).$$

The covariance is the orthogonal projection onto $\operatorname{ran} A$.
Changing the orthonormal basis leaves the Gaussian law unchanged. The formal
conclusion gives the factorization and convergence. It concerns the fitted
law. A reported parameter can require an additional choice of local branch.

## How the derivative is constructed

Fix $v$ and choose a positive sequence $t_j\to0$ with $t_jv$ inside the ball.
The functions $c(f(t_jv))(x)/t_j$ are measurable and converge almost everywhere
to $D_xv$. Their squares are bounded by $W(x)\|v\|^2$ simultaneously for all
$j$ off a countable union of null sets. The same bound passes to the limit.
Thus each $D_xv$ defines an $L^2$ class without assuming measurability of
$x\mapsto D_x$ or a common null set for all increments. This is
`direction_memLp`. The argument works in arbitrary normed real domains.

Pointwise linearity gives linearity of these classes. Finite dimension gives
continuity in `assemble_derivative`. This construction and the original
chart hypotheses yield `PointwiseChart.firstChart` even when rank fails.
The existing `FirstChart.dqm` then gives the full Fréchet expansion, including
sequences whose directions vary. Rank enters when applying the Gaussian
theorem. In coordinates the rank test amounts to linear independence of the
scalar partial derivatives modulo almost everywhere equality. Computing a
Gram matrix is optional.

## Why the score disappears

1. Choose an orthonormal basis of the range of $A$. This constructs $J$ and
   $B$. The chart applied to $B^{-1}v/\sqrt n$ gives reach at every large
   sample size by dominated differentiation.
2. On $\{p=0\}$ every scaled chord is nonnegative. This property is closed
   in $L^2$ by a subsequence converging almost everywhere. Apply it to
   $Jv$ and $J(-v)$ to get zero there. Moving supports are allowed.
3. Choose measurable representatives of $Je_i$ and put
   $s_i=Je_i/\sqrt p$ on $\{p>0\}$, zero elsewhere. Thus
   $Jv=\sqrt p\langle s,v\rangle$. Isometry gives
   $E_p[ss^\top]=I_d$, including square integrability. Every chord has
   nonpositive inner product with $\sqrt p$ by normalization. Both signs
   of the tangent give equality, so $E_p s=0$.
4. Check the new representative against $D_x$ on a finite basis of $E$.
   A single full-measure set then works for every direction. This allows
   reuse of FirstChart.gaussian without strengthening pointwise regularity.

Injectivity is a chart condition. For example a regular Bernoulli interval
can also be written $1/2+h^3$ with derivative zero at the truth.
The intrinsic law still has a regular chart in the probability coordinate.

## What reach still buys us

The following stress test is a written argument. Restrict Bernoulli probabilities
to $1/2+t$ with $t\in\{0,\pm a_1,\pm a_2,\ldots\}$,
$a_k=2^{-2^k}$ for $k\ge1$. Both tangent directions occur along sequences,
and the observation space is finite. An exact MLE exists by compactness.
For sample proportion $r$, optimality against the truth implies
$2(r-1/2-\hat t)^2\le D(r\Vert 1/2+\hat t)\le D(r\Vert 1/2)$
by Pinsker's inequality for natural logs. The right side is
$O_P(1/n)$ by Taylor expansion at $1/2$. Thus
$\sqrt n\,\hat t=O_P(1)$, in particular the fit is consistent.

Take $n_k=1/(a_k a_{k+1})$. Then $\sqrt{n_k}a_k\to\infty$
while $\sqrt{n_k}a_{k+1}\to0$. Tightness excludes all trials with
$|t|\ge a_k$ with probability tending to one. The remaining scaled
chords converge uniformly to zero by smoothness around $1/2$.
Hence the scaled fit collapses along this subsequence. A tangent line
obtained along selected sequences cannot by itself supply the trial
competitors needed at every large $n$.

## Checks

Lean 4.36.0 checked Frame and RegularChart, then [the seven declarations](CheckFrame.lean)
through a fresh import. [Axiom output](axioms.txt) lists only propext,
Classical.choice and Quot.sound. The umbrella imports both modules.
The family migration audit counts these additions separately.

Lean 4.36.0 also checked PointwiseChart and [four theorem checks](CheckPointwise.lean)
through a fresh import with the [same three axioms](pointwise-axioms.txt).
The module and its umbrella import add 125 code lines in the separate
intrinsic count. The full umbrella was not rebuilt.
