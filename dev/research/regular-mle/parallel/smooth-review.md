# Smooth GED and the next score applications

## Smooth generalized error distribution

The truth has positive standard deviation and shape greater than two. The reported coordinates are mean, standard deviation and shape. The full fit still allows competitors at shape one. The regular result does not cover truths of shape two or below.

In `GedRegular.local_envelopes` from `GedRegularLaw`, choose the existing truth ball. On this ball the density is bounded by $C e^{-c|x|}$ and both the squared score norm and Hessian norm are bounded by $B(1+|x|)^N$. Therefore the single envelope
$$
 W(x)=C(1+2B)(1+|x|)^N e^{-c|x|}
$$
is integrable by `weighted_exp_integrable`. Apply `dominatedScore` once. The family still proves rank in reported coordinates. The only extra declaration is `GedRegular.scoreIdentities`.

Against ea2a97166 the moments module falls from 331 to 146 nonblank code lines after stripping comments. All 18 old public theorem signatures survive. The reduction of 185 assumes that the shared theorem and import have already been charged. The limit file is unchanged.

Lean 4.36.0 verified `Asymptotics.Families.GedRegularMoments` and `Asymptotics.Families.GedRegularLimit`. The 30 declarations in `CheckGed.lean` comprise the shared constructor, 19 moment theorems and all 10 public limit theorems including exact, near and held-coordinate fits. Their axiom reports contain only `propext`, `Classical.choice` and `Quot.sound`. This targeted check excludes the downstream cusp, shell and skew GED modules.

## Next applications

1. The closest duplicate is `SgedLocalMoments`. It already invokes `GedRegular.weighted_exp_integrable` on the same exponential profile. Use the smooth-domain assumptions exactly as stated. Leave the separate cusp and subunit arguments in place.
2. Three families have an alternative density representation. Search `Asymptotics/Families` for `theorem reference_envelope`. The modules `BhattMoments`, `ShiftedGompertzMoments` and `DiscreteWeibullMoments` each supply a fixed reference law $P_r$, a density ratio $R_q=dP_q/dP_r$ and a local bound $R_q\le D$. Take $\mu=P_r$ and $f_q=R_q$ in the very same theorem. Each module contains `law_ratio`, `ratio_integral` and a derivative of the ratio. In all three cases $\|s_q\|,\|H_q\|\le Cg$ for $g\ge1$. The envelope $D(1+C^2+C)g^2$ works, with the following profiles.

| Module | Profile $g$ | Required moment under the reference law |
|---|---|---|
| BhattMoments | $(1+\lvert x\rvert)^4$ | order 8 |
| ShiftedGompertzMoments | $(1+\max(x,0))^2$ | order 4 |
| DiscreteWeibullMoments | $(k+2)^N$ | order $2N$ |

These are source-level candidates. No additional family savings are counted. Retain public ratio and weighted derivative lemmas until their consumers have been audited. Stop if the resulting code plus adapters fails to shrink or if the fit domain must change.
