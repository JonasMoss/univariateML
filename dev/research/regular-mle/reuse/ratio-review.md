# The same score theorem with a reference probability law

Fix a truth $p$. Choose a single law $P_r$ that dominates every $P_q$ on a neighborhood of $p$. Use $P_r$ as the base measure in `dominatedScore` and take $R_q=dP_q/dP_r$ as its density. The reference point $r$ stays fixed when differentiating, so $D R_q[h]=R_q\langle s_q,h\rangle$. In particular the score is unchanged. If $R_q\le D$ and $\|s_q\|,\|H_q\|\le E$ throughout the neighborhood, a single integrable bound suffices,
$$
 R_q(1+\|s_q\|^2+\|H_q\|)\le D(1+E^2+E).
$$
It suffices that $E\in L^2(P_r)$ because $P_r$ is a probability law. This choice permits the exact same normalization argument for counts and continuous observations. The fitted likelihood is still the original likelihood. The reference law only enters the population calculations.

| Family | Reference construction in `reference_envelope` | Common profile $E$ | Required profile powers |
|---|---|---|---|
| Discrete Weibull | Lower log hazard and minimal local shape | $C(k+2)^N$ | $N,2N$ |
| Shifted Gompertz | Half the true rate, same shape | $C(1+\max(x,0))^2$ | 2, 4 |
| Bhatt | Keep width and location, increase Gaussian scale to four times the local upper bound | $C(1+\lvert x\rvert)^4$ | 4, 8 |

Each adapter obtains `ScoreIdentities` from the existing local bounds and the exact change-of-measure lemma `law_ratio`. The public weighted derivative lemmas remain available. The downstream information matrix, rank and likelihood proofs retain their assumptions. The discrete Weibull limit uses reported probability and shape and permits either to be held. The shifted Gompertz and Bhatt efficiency results concern interior truths. Separate boundary proofs are outside this check.

## Measurement and verification

Against ea2a97166, count nonblank code lines after removing comments. The shared `dominatedScore` is already charged in the first smooth applications. The original 79 public theorem signatures in these three moments files remain available. All compared limit, held and rank files are byte-identical to baseline.

| Family | Code before | Code after | Saved | Lean modules verified in Asymptotics.Families | Axiom checks |
|---|---:|---:|---:|---|---:|
| Discrete Weibull | 365 | 263 | 102 | DiscreteWeibullMoments, DiscreteWeibullLimit, DiscreteWeibullHeld | 52 |
| Shifted Gompertz | 457 | 353 | 104 | ShiftedGompertzMoments, ShiftedGompertzLimit | 40 |
| Bhatt | 311 | 207 | 104 | BhattMoments, BhattRank, BhattLimit | 40 |
| **Total** | **1,133** | **823** | **310** | | **132** |

The three axiom audits repeat the same shared theorem, giving 130 distinct declarations in this group. All depend only on `propext`, `Classical.choice` and `Quot.sound`.
