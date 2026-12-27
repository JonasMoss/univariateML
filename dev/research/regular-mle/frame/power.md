# One power estimate for moving knots and edges

[Lean estimates](../../../lean/Asymptotics/Intrinsic/PowerFeature.lean) · [GED specialization](Power.lean) · [Axiom checks](power-axioms.txt)

Fix $0<a\le1$. Take either $g(x)=|x|^a$ or $g(x)=(x_+)^a$. For every
$x\ne0$ and every displacement $h$,

$$
|g(x-h)-g(x)|\le |x|^{a-1}|h|.
$$

The coefficient is sharp on the positive side by taking $h=x$. For two
nonnegative arguments $x>0,y\ge0$, compare $y^a$ with $x^{a-1}y$ using
the decreasing power $a-1$. Subtract $x^a$ in the appropriate order. The
absolute power follows by the reverse triangle inequality. For the
positive part, if $x<0<y$, split at $y=|x|$. On the smaller side bound
$y^a$ by $|x|^a$, on the larger by $|x|^{a-1}y$. Both bounds fit
$|x|^{a-1}(y+|x|)$.

## Sharp local threshold

For every $r>0$, each of the two functions satisfies

$$
\exists W\in L^1(-r,r),\quad
\forall |h|\le r,\quad
(g(x-h)-g(x))^2\le W(x)h^2\quad\text{a.e. in }x
\quad\Longleftrightarrow\quad a>1/2.
$$

For sufficiency use $W(x)=|x|^{2a-2}$ away from zero. For necessity,
**the exceptional set may depend on the displacement**. Intersect the
good sets for countably many dense displacements, then use continuity to
pass to all displacements at each remaining observation. Only now take
$h=x$ for $0<x<r$. This forces $W(x)\ge x^{2a-2}$.

For a moving endpoint with density factor $(x_+)^{b-1}$, the root power
has $a=(b-1)/2$. The theorem treats the singular-slope range $1<b\le3$
and gives the cutoff $b>2$ there. For $b>3$ the slope is locally bounded.
A fixed endpoint involves no translation and imposes no such condition.
Smooth prefactors, normalization and other free coordinates need their
own estimates.

## GED over the entire line

Write the root as $K\exp(-b|x|^a)$, $b>0$. For $|h|\le r$,
subadditivity gives $|x|^a\le |x-h|^a+r^a$. The larger exponential
is therefore at most $\exp(br^a-b|x|^a)$. Apply the exponential secant
bound and the power estimate. A valid envelope for the **squared doubled**
root increment divided by $h^2$ is

$$
(2|K|b e^{br^a})^2 |x|^{2a-2} e^{-2b|x|^a}.
$$

Lean proves its integrability for $1/2<a\le1$. The GED application
uses kernel width $w>0$, $b=1/(2w^a)$, the actual normalizing constant
and translation by the true location. It concerns a fixed exponent
and width, including fixed exponents below the free-fit constraint.

## Two displaced trials

The [square-root test](square.md) uses a second displacement. For either
power above and $1/2\le a\le1$, Lean proves, for every $x\ne0$,
$$
 |g(x-h)-g(x-k)|^2
 \le 3 |x|^{2a-2} (|h|+|k|)|h-k|.
$$
Anchor the secant at the larger of the two displaced distances, $z$.
Write $D=|h-k|$ and $R=|h|+|k|$. The case $z=0$ is trivial.
If $z\ge|x|$, use $D\le R$. Otherwise use $D\le2z$ and
$|x|\le z+R$ to get $D|x|\le3Rz$. Then $z^{2a-1}\le|x|^{2a-1}$
gives the bound. The radial necessity proof still applies with $k=0$.
The same exponential secant as above gives the two-point GED bound
with three times the displayed squared envelope.

## Compression decision

Before the two-point extension the generic module added 187 code lines
including its umbrella import and the research specialization added 36.
The [new comparison](square.md#compression-measurement) includes both changes. At the compression baseline,
GedCuspL2, GedCuspMean and GedCuspLocationLimit contain 205, 123 and 279
code lines respectively. They also prove score path results, population
expansions and explicit information limits. GenBetaJointRegular and
NSBetaJointRegular (137 and 37 lines) already delegate most analytic
work to earlier modules. None of these counts are deletion estimates.
The [GED cluster audit](ged.md) records the subsequent production reduction.

Checked PowerFeature and Power.lean in Lean 4.36.0. All twelve audited
declarations use only propext, Classical.choice and Quot.sound. The full
umbrella was not rebuilt.
