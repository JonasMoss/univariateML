# Held-location failure modes

The [base atlas](../existence-atlas/overview.md) now has exact failure
classifications and attainment equivalences in Lean for all 523 regimes in
88 families. The two questions are separate from uniqueness, individual
path detectors, modifiers and the numerical behavior of the fitters.

## Pareto II with threshold held

On a compatible nonempty sample, the log likelihood is unbounded exactly
when some observation equals the threshold. At contact, a sufficiently
small positive shape can stay fixed as the scale decreases to zero.
Otherwise the excesses are positive. Either their Lomax criterion supplies
a maximizer, or the translated exponential value is the supremum and
strictly exceeds every finite log likelihood. The latter inequality also
rules out attainment in the reverse direction.

See [held_threshold_contact and held_threshold_failure](../../lean/UnivariateML/Family/Endpoint2ParetoII.lean#L133).
The older [positive-excess result](../../lean/UnivariateML/Family/Transfers.lean#L406)
continues to cover its own named case.

## Normal inverse Gaussian with location held

Write z for the location and r for the number of observations at z.
With tilt held, unboundedness is equivalent to 2r > n. With free tilt,
constant data, 2r > n, or 3r > n at a sample extreme are exactly the
unbounded alternatives.

For bounded likelihoods every escaping maximizing sequence has a subsequence
with a retained winning value. At fixed tilt the options are a normal with
constrained center and an eligible half-mass collapse. Free tilt also admits
oriented threshold inverse Gaussian limits and eligible third-mass collapse.
A finite fit may tie a face. Nonattainment requires an actual escaping
sequence whose limit strictly beats every finite fit.

Equal positive distances give a normal escape on nonconstant samples. At
fixed tilt this also holds for a constant sample away from z. Reflecting the
observation about z multiplies its density by a fixed tilt factor, allowing
the compactness argument for two different observations to apply.

See [the two mask theorems](../../lean/UnivariateML/Family/NIGHeldFailure.lean#L399)
and the [written analysis](2026-11-30-nig-math-report.md#holds-and-uniqueness).

## Verification

The focused cloud builds checked these targets with Lean 4.36.0 and
`LEAN_NUM_THREADS=1`.

- `UnivariateML.Family.Endpoint2ParetoII`
- `UnivariateML.Family.NIGHeldFailure`

Axiom inspection of the four mapped theorems reported only `propext`,
`Classical.choice` and `Quot.sound`. Regenerated with
`python3 dev/tools/existence_atlas.py --overview` and validated with
`python3 dev/tools/existence_atlas.py --check`.
