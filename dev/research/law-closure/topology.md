# Which closure?

[Law inventory](README.md) · [Intrinsic geometry](../geometry/README.md)

For an admissible fixed hold $h$ let $\mathcal P_h$ consist of the
probability laws in that fitting slice. Work on the original real line,
including its finite endpoints and the fixed count lattice where applicable.
Allow no rescaling of observations in the definition of convergence. A
change of variable in a proof must be undone before taking the final law.
Divergence of mass to infinity, even partial, does not give a probability
limit on this space.

The largest closure considered here is weak convergence. The smaller
one relevant to the intrinsic geometry is Hellinger convergence. We
use the metric on probability laws, allowing arbitrary common dominating
measures for pairs. For all the base models these two inventories can
be obtained from the same calculation.

## A criterion for the whole catalogue

**Theorem.** For each continuous base family and every held slice,
$$
 \overline{\mathcal P_h}^{\,H} =
 \overline{\mathcal P_h}^{\,\mathrm{TV}} =
 \{P\in\overline{\mathcal P_h}^{\,w}:P\ll dx\}.
$$
In fact every weakly converging sequence in the slice with an absolutely
continuous limit already converges in total variation. Every other weak
limit has an atom. For the integer families all three closures coincide.

Thus the weakly reachable continuous laws are precisely the possible
Hellinger limits of these densities. A positive point mass or an
atom mixed with a density must be retained only in the weak list for
a continuous family. For example, the binary limits of logit-normal
laws and the normal limit of shifted fatigue-life laws have different
status. Total variation and Hellinger have the same convergent sequences
by the elementary inequalities obtained by factoring $p-q$ through
$\sqrt p-\sqrt q$. Total variation preserves absolute continuity.
On the closed integer lattice weak convergence implies convergence of
each cell probability, by testing at half integers, hence convergence
in total variation by summing first on a large finite set.

### Bounded numbers of monotonicity intervals suffice

Let $f_n$ be probability densities on the line, each monotone on
each of at most $m$ consecutive intervals, allowing jumps at their
ends and ignoring values on the cuts. Suppose $f_n\,dx\Rightarrow P$.
From any subsequence extract convergent cut points in the extended
line and constant choices of directions of monotonicity, repeating
cuts if necessary. On every compact interval strictly between distinct
limiting cuts the densities are eventually uniformly bounded. Indeed
one can extend a little on each side within the same monotonicity
interval, so a value larger than the inverse extension length would
give mass greater than one. Diagonal selection on rational arguments
and squeezing at continuity points of the resulting monotone functions
give another subsequence converging almost everywhere off the cuts.
Local bounded convergence identifies its limit with the density of $P$
there, by continuous test functions of compact support. The only
possible remaining mass is at the finitely many finite limiting cuts.
If there is none, Scheffé's lemma gives total variation convergence
on the whole line. Applying the subsequence criterion proves the claim
for the original sequence. With $m$ unbounded, oscillating densities
can defeat the conclusion.

[MonotoneClosure](../../lean/Asymptotics/Geometry/MonotoneClosure.lean)
proves this analytic step in Lean. It counts cuts, so $m$ intervals
require at most $m-1$ cuts. It squeezes density values between adjacent
interval averages at Lebesgue points and proves absolute continuity
away from limiting cuts separately. The catalogue checks below and
the lattice case are separate from the formalized theorem.

### Verifying the condition

We use the classical o-minimality theorem for the real exponential
field (A. J. Wilkie, *Model completeness results for expansions of the
ordered field of real numbers by restricted Pfaffian functions and
the exponential function*, JAMS 9, 1996)
and cell decomposition. A fixed real formula in field operations,
order, exponential and real parameters defines one-variable sections
with a uniformly bounded number of monotonicity intervals. Indeed
decompose over the parameter coordinates into cells of continuity and
constant derivative sign, splitting at the nondifferentiability set.
There are only finitely many cells. Equivalently one can use uniform
finiteness on the definable sign sets. Coefficients depending on shape
but independent of the observation can be supplied as arbitrary extra
real parameters. Their dependence on shape need not be definable.

This applies directly to the `log_density` formulas in the
[distribution dossiers](../../../univariateML-cpp/include/cppunivariate/distributions/).
Logs and arbitrary real powers on positive arguments, absolute values,
finite pieces and inversion of a strictly increasing definable quantile
are allowed. In particular the gamma and beta normalizing constants,
the error function in the Huber normalizer, and moment standardizations
of two-piece models are constants in the observation. For Tukey lambda
define the inverse graph by quantifying over the unique $u\in(0,1)$
in its quantile formula, also using the logarithmic branch at zero.
The following checks deal with all remaining observation-dependent
special functions.

* Bhattacharjee and EMG are convolutions of two log-concave densities,
  including uniform and exponential densities on convex supports.
  Prékopa's marginal theorem gives log concavity, hence at most two
  monotone pieces. At zero uniform width use the normal itself.
* Skew normal and skew Student have densities $k(x)F(g(x))$ with
  $k>0$ a scaled normal or Student kernel. In standardized coordinates
  $g$ is a multiple of $x$ or $x/\sqrt{\nu+x^2}$, respectively.
  The derivative $F'$ is again a normal or Student density (df $\nu+1$
  for the latter), definable with the normalizer as a parameter.
  On either side of the mode of $k$, divide the density derivative
  by $k'$. This leaves $F(g)+k F'(g)g'/k'$, whose **derivative**
  is definable. Split at the finitely many intervals or points of
  each sign of this derivative, uniformly in parameters. On each
  interval the quotient is monotone, hence has at most one sign
  change. This bounds the number of pieces of the original density.
* For normal inverse Gaussian put $u=x-\mu$, $r=\sqrt{\delta^2+u^2}$.
  On either side of zero the log derivative is
  $\beta-2u/r^2-\alpha(u/r) R(\alpha r)$ where $R=K_0/K_1$.
  This follows from $K_0'=-K_1$, $K_1'=-K_0-K_1/z$ and $K_1>0$
  on $z>0$. Hence $R'=R^2+R/z-1$. Its comparison curve
  $g=(\beta-2u/r^2)r/(\alpha u)$ is definable. For
  $D(u)=R(\alpha r)-g(u)$,
  $$
   D'=A D+B,\quad
   A=(\alpha r)'(R+g+1/(\alpha r)),\quad
   B=(\alpha r)'(g^2+g/(\alpha r)-1)-g'.
  $$
  Split at the sign sets of the definable $B$. On each interval,
  multiplying $D$ by the positive integrating factor
  $\exp(-\int A)$ produces a monotone function. Its sign changes
  at most once. The proof needs no definability of the Bessel ratio.

This argument concerns the ordinary densities before adding their
limits. In particular a density need not have a common support or a
common height bound across the parameter space. It gives no quantitative
rate for a Hellinger distance.

## Two elementary rules for reading the classifications

**Affine convergence of types.** Suppose $Z_n\Rightarrow Z$ with
$Z$ nonconstant and $b_n>0$. Tightness of $a_n+b_n Z_n$ forces bounded
$b_n$ and $a_n$. Two bounded separated intervals each retain positive
mass, so after any expansion tending to infinity their images cannot
both meet a fixed compact set. With expansion bounded, tightness then
bounds translation. Each cluster pair gives $a+bZ$, including an atom
at $b=0$. For nonconstant laws the affine coefficients are identified
by two distinct interior quantiles. Apply this rule **after** choosing a
shape subsequence with a proper nonconstant kernel. Original coefficients
may diverge and cancel.

**Monotone representations.** With $U$ uniform on $(0,1)$ any
nondecreasing representation $Q_n(U)$ has its quantile version up to
null sets. Weak convergence to a probability law is equivalent to
quantile convergence at continuity points of the limiting quantile
(using the usual left-continuous inverses), equivalently almost
everywhere. For necessity squeeze between two continuity values of
the limiting CDF around each such quantile. For sufficiency use the
common uniform coupling. Positive mass where a limiting quantile is
infinite prevents tightness. A flat segment on a set of positive
length gives an atom.

All classification rules allow extraction of further subsequences.
To prove exhaustiveness, every sequence converging weakly to a
probability must have a subsequence fitting one of the rules.
Conversely a proposed witness must obey the **same fixed holds at
every step**. For convergence of an arbitrary sequence, every subsequence
must have a further subsequence giving the same probability limit.
No uniqueness of the representing parameter path is presumed.
