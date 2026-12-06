# Principled resolutions where ML fails

**Status:** speculative direction, recorded 2026-12-04 after the endpoint
asymptotics (Smith regimes) were proved in Lean. Nothing here is ML in the
strict sense; it is the question of what a fitter should return, with a proof,
when the MLE does not exist. Related:
[estimation beyond ML](2026-11-01-estimation-beyond-ml.md) (MPS definition,
uniform example, GEV/GPD spacings literature),
[classical failure families](2026-10-29-classical-failure-families.md),
[pointwise asymptotics](2026-11-30-pointwise-asymptotics.md).

## Where ML actually fails

For an edge density $(x-\gamma)^{\alpha-1}$ (threshold Weibull/gamma,
GEV/GPD with $\xi<-1$):

| $\alpha$ | MLE | proved here |
|---|---|---|
| $>2$, $=2$, $1<\alpha<2$ | local (and restricted global) maximizer; rates $\sqrt n$, $\sqrt{n\log n}$, $n^{1/\alpha}$ | yes (Endpoint/, Inference/ pivots) |
| $1$ | sample extreme | yes (Threshold/Jump*) |
| $<1$ | none: likelihood unbounded as $\gamma\uparrow X_{(1)}$, and no stationary point in $\gamma$ at any fixed shape below 1 (the $\gamma$-score is a sum of positive terms) | nonexistence only |

So the out-of-scope region is small and sharp. The candidates below are
judged by one criterion: **is the resolution itself principled (a likelihood,
or a decision with a stated loss), or does it define the problem away?**

## Candidates

1. **Local MLE with pilot root selection** (Cramér root; root nearest a
   consistent pilot; Le Cam one-step). Principled and efficient when the
   truth is in a regular stratum but the global likelihood is unbounded
   elsewhere (three-parameter lognormal, Hill 1963). Useless for true
   $\alpha<1$. Formal target: "on the event of a $\sqrt n$-consistent pilot,
   the selected root is the local root of `Chaining/Local`, hence efficient".
2. **Smith's two-stage estimator** ($\hat\gamma=X_{(1)}$, ML on the rest).
   Endpoint error $O_P(n^{-1/\alpha})\ll n^{-1/2}$, so the other parameters
   are regular. Principled as a profile at a superefficient plug-in, but
   not a single criterion; drops a point by fiat.
3. **Maximum product of spacings.** One criterion, bounded above, consistent
   for $\alpha<1$, equivariant. The weak point is ties: a zero spacing gives
   $\log 0$, and the usual repair (replace the spacing by the density at the
   tied point, Cheng and Amin) is ad hoc. With rounded data ties are not
   rare.
4. **Rounding (interval-censored) likelihood.** If observations are recorded
   to resolution $h$, the exact likelihood is $\prod_i P_\theta(\text{cell}_i)$.
   It is bounded by 1, is a genuine likelihood of the data actually observed,
   handles ties without a rule, and its maximizer exists whenever the
   model is identifiable on the cells. MPS is close to its continuum limit
   with data-dependent cells. This is the most principled candidate: it does
   not change the model, it states the observation model. Open: asymptotics
   as $n\to\infty$ with $h$ fixed (regular, finite cells) versus $h\to0$
   (which regime survives), and what to do when $h$ is unknown.

Preference, provisionally: 4 as the principled resolution (exact likelihood
of what was recorded), 1 as the outcome for "global unbounded, local
regular", 2 and 3 as named fallbacks with proved rates.

## Decision 2026-12-05: candidate 1 scheduled

Jonas approved the local-root route (TASK-676). The general theorem is
"maximizer over a fixed compact neighbourhood of the truth, on which the
likelihood is bounded, is consistent and efficient and is an interior local
maximum with probability tending to one", plus the pilot-selected root and the
Le Cam one-step estimator. Coverage rows proved this way get status
`lean-local`, never `lean`: they are theorems about local roots, not the MLE.

## Trigger to revisit

The pointwise asymptotics programme reaches the families whose all-free
regime has $\alpha<1$ in its parameter space (threshold Weibull/gamma,
GEV/GPD $\xi<-1$), or the consolidation work (TASK-214) designs the
"nonexistence plus named fallback" outcome.

## Verification

- Inventory: which families have an unbounded global likelihood but a
  regular local stratum (candidate 1), from the dossiers and coverage.csv.
- Rounding likelihood: existence proof for the threshold Weibull at fixed $h$;
  simulation of its regime as $h$ shrinks with $n$.
- Two-stage and MPS: Lean rates for the endpoint and the regular
  remainder, reusing Threshold/Jump* and Edge/General.
