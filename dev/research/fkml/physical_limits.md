# Physical FKML limits at critical and contact shapes

[Issue #142](https://github.com/JonasMoss/univariateML/issues/142) concerns
fixed truth, with positive scale and both shapes in $[-1,1]$. R means
$[-1,1/2)$, C means $1/2$, F means $(1/2,1)$ and E means $1$.
Use any nonempty free subset of location, multiplicative scale, left shape
and right shape. Fix every other parameter at its true value.

The sample is the physical FKML quantile applied to iid uniforms. The
estimates at each sample size are almost everywhere measurable. Almost
every sample path has a finite, possibly random index after which the
estimates lie in the held domain and maximize the inclusive log likelihood.
These are the hypotheses of
[`MultiFit`](../../lean/Asymptotics/Families/FKMLMultiTrial.lean).
[`FKMLUnits.exists_fit`](../../lean/Asymptotics/Families/FKMLPhysicalFit.lean)
supplies a strongly consistent measurable choice for each mask.
[`physical_consistent`](../../lean/Asymptotics/Families/FKMLPhysicalJoint.lean)
applies to every such choice.

| Shapes | Lean entry points for the physical laws |
| --- | --- |
| RC | [`FKMLCritical.physical_limit`](../../lean/Asymptotics/Families/FKMLCriticalPhysical.lean) |
| CC | [`double_joint`](../../lean/Asymptotics/Families/FKMLPhysicalJoint.lean) and [`Pair.double_pair`](../../lean/Asymptotics/Families/FKMLPhysicalPairs.lean) |
| CF | [`single_physical`, `single_right_physical`](../../lean/Asymptotics/Families/FKMLPhysicalLaws.lean), [`Pair.transition_pair`, `Pair.transition_right_pair`](../../lean/Asymptotics/Families/FKMLPhysicalPairs.lean), [`transition_joint`, `transition_right_joint`](../../lean/Asymptotics/Families/FKMLPhysicalJoint.lean) |
| RE, CE, FE | [`contact_left`, `contact_right`](../../lean/Asymptotics/Families/FKMLCanonical.lean) and [`Completion.law`](../../lean/Asymptotics/Families/FKMLEventual.lean) applied to the [one-contact laws](contact.md#one-contact-side) |

Except for RC the new names in the table belong to `Asymptotics.FKMLUnits`.
The [applications](physical_limits.py) give the corresponding terms for
all 15 masks in each of the eleven distinct orientations. The last two
mask entries refer to the fast and slow shapes. Fast means critical in RC,
left in CC, fractional in CF and contact in the last three rows. Thus CF
with the critical end on the left has the right-hand fast flag set in
`MultiFit`. A right contact uses that same orientation flag.

## Why the change of units preserves the fit

For true location $m$, scale $S$ and canonical scale $s$, take $k=s/S$.
The [affine map](../../lean/Asymptotics/Families/FKMLUnits.lean) sends
$x$ to $1+k(x-m)$ and takes $(u,v,a,b)$ to $(1+k(u-m),kv,a,b)$.
It is a bijection on the corresponding held domains. Interior and
inclusive contact densities divide by $k$. Zero densities remain zero.
The extended log total gains the same finite term $n\log(1/k)$ at every
candidate, so all ties and global comparisons survive.

[Completion](../../lean/Asymptotics/Families/FKMLEventual.lean) compares
the supplied choice with a measurable maximizing selector on the admissible
domain. It keeps the supplied value on ties. This gives a fit for every
$n\ge3$ while changing only a finite initial segment almost surely.
The reports agree eventually on each such path, so their difference tends
to zero in probability. Measurability of the report is checked separately
for the supplied choice. In particular the input may leave the domain
before it begins maximizing.

## Coefficient rates

Let $C=\sqrt{n\log n}$ and $F=n^t$ for a fractional shape $t$.
At RC the constrained Gaussian law still allows the opposite shape
to equal $-1$. The [shared conversion](../../lean/Asymptotics/Families/FKMLMultiPhysical.lean)
uses $\sqrt n/C\to0$ here and $\sqrt n/F\to0$ in the mixed model.
When only one free coefficient moves the critical endpoint, that
coefficient has rate $C$, even with the regular shape free.

For CC and CF orient the critical end to the left. Write $a=1/2$, $b$
for the other true shape, $q$ for the canonical fit and $(x,y)$ for the
outward endpoint shifts in their respective gap units. The exact equations
in [`recover_eq`](../../lean/Asymptotics/Families/FKMLCoefficientRecovery.lean)
are

$$
\Delta\sigma-a\Delta\mu = ax + (q_\sigma/q_a)\Delta a,\qquad
\Delta\sigma+b\Delta\mu = ay + (q_\sigma/q_b)\Delta b.
$$

Solve the two equations before passing to the limit. The fitted ratios
converge almost surely. For triples and the full fit the joint report
retains both fast endpoint errors and all four root-n coefficient errors.
For pairs, [`Pair.solve_eq`](../../lean/Asymptotics/Families/FKMLRestrictedRecovery.lean)
uses the held coordinates to solve at the rates in the table.

| Free coefficients, in canonical order | CC | CF |
| --- | --- | --- |
| Location, scale | C, C | C, C |
| Location, left shape | C, C | F, C |
| Location, right shape | C, C | C, C |
| Scale, left shape | C, C | F, C |
| Scale, right shape | C, C | C, C |
| Both shapes | C, C | C, F |

For example, with location and the critical shape free in CF,
$\Delta\mu=ay/b$. Its rate is $F$ even though the left endpoint has
rate $C$. Every CC singleton is a submodel of a pair. The four CF
singleton laws use rate $F$ except for the critical shape, which uses $C$.

Inverting the units multiplies location and scale errors by $S/s$.
Reflection negates location and exchanges the shapes and their rates.
For single contacts $s=1$. The [contact identities](../../lean/Asymptotics/Families/FKMLCanonical.lean)
give the signed errors in the original coordinates. A unit-scale inward
movement $u$ of a left contact through location becomes a location error
$Su$. The same movement through right-contact location, or through scale
on either side, gives $-Su$. The first endpoint displacement keeps its
inward sign and is multiplied by $S$. A second endpoint statistic retains
its canonical gap units. The [contact proof guide](contact.md#one-contact-side)
gives the underlying exponential, Gaussian and Poisson limits.

## Reproduction

Run the [check](audit_physical.sh) from the repository root in a configured
Lean checkout. In a fresh cloud checkout first follow the
[setup instructions](../../lean/README.md#cloud-setup).

```sh
bash dev/research/fkml/audit_physical.sh --packages=/workspace/lean-cloud/packages.json
python3 dev/research/fkml/atlas_check.py
```

The script builds the imported laws and the mixed report, checks the
165 distinct physical applications, and runs the transitive axiom audit
on the imported Asymptotics modules. Each application must conclude
convergence in distribution. In the contact reports the audit also checks
that the coefficient errors and first endpoint use the original fit.
Eight further applications set the regular shape to $-1$, checking RC
with a fixed critical endpoint and RE with both shape constraints active,
as well as both full fits and their reflections. The atlas check
independently tests mixed numerical formulas.

## Verified scope

At [60956df56](https://github.com/JonasMoss/univariateML/commit/60956df56a115b985f45e1f2b64ee7346a5b2b82)
the commands above passed. RC, CF, RE, CE and FE each contributed 30
applications, and CC contributed 15. The eight additional boundary checks
also passed. The atlas check covered 21 mixed shape pairs.

The build included all 296 contact imports, `FKMLPhysicalPairs`,
`FKMLCriticalPhysical`, `FKMLMultiReport`, `FKMLBothLimit`, `FKMLPivotLimit`,
`FKMLScaleUnboundedJoint`, `FKMLShiftLimit`, `FKMLStretchLimit`,
`FKMLTransitionFixed` and `FKMLTransitionLinked`. The transitive audit of
the imported Asymptotics modules reported
`modules 782, theorems 9363, bad 0`. The only permitted axioms were
`propext`, `Classical.choice` and `Quot.sound`.

[Likelihood gains and inference](https://github.com/JonasMoss/univariateML/issues/164),
[exact selection and uniqueness](https://github.com/JonasMoss/univariateML/issues/165)
and [moving truths](https://github.com/JonasMoss/univariateML/issues/166)
require separate arguments. The [numerical fitter](https://github.com/JonasMoss/univariateML/issues/114)
also needs its own certificates for individual samples.
