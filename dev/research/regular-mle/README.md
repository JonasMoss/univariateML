# Regular maximum likelihood at a fixed truth

What does a consistent near-maximizer of the ordinary likelihood converge to at rate $\sqrt n$ when the truth is
fixed, and what has to be checked? The answer needs differentiability of the square root of the density at the truth, one local
bound over nearby trials, enough directions in the model, and consistency. Neither second derivatives nor a
parameter chart is required.

## Results

| Result | Assumptions beyond consistency and a vanishing likelihood gap | Status |
|---|---|---|
| [Limit of the fitted law](theorems.md#2-two-sided-theorem-on-hellinger-balls) | Uniform square-root remainder, empirical bound, reachable directions | Written, with Lean versions |
| [Raw-kernel recipe](theorems.md#3-a-recipe-for-raw-kernels) | One oscillation bound on an unnormalized kernel | Written, with Lean versions |
| [Observation-dependent radius](theorems.md#4-an-observation-dependent-radius) | A bound only where the observation allows it | Written |
| [Reported parameters](theorems.md#5-charts-and-reported-parameters) | Pointwise derivatives, a local envelope, VC, positive information | Lean |
| [One-sided theorem](one-sided.md#the-theorem) | An upper root bound and controlled mass outside the support | Written |
| [Quantile theorem](quantiles.md#quantile-theorem) | Score bounds at quantiles for moving supports | Written |
| [Global consistency](consistency.md) | An envelope for gains and a loss on two windows | Written |
| [Restricted fits](restricted-fits.md) | For regular truths with unbounded likelihood | Written |

The [map of implications](theorems.md#6-how-the-theorems-fit-together) shows which theorem to use. Each assumption has a [counterexample](counterexamples.md).
No priority is claimed. The first theorem is checked in Lean under geometric and likelihood assumptions
stated as [inputs](envelopes.md#inputs-that-lean-does-not-derive). The main declarations are listed with
each theorem and in [What Lean checks](envelopes.md#8-what-lean-checks).

## Reading order

1. [Theorems](theorems.md) for a fixed truth, then [one-sided bounds](one-sided.md) if the support moves or trials lose mass.
2. [Verifying the local bounds](envelopes.md), and [quantile scores](quantiles.md) for FKML, GEV, GPD and Tukey lambda.
3. [Counterexamples](counterexamples.md) and [mass outside the support](leakage.md) for sharp exponents by family.
4. [Consistency](consistency.md) and [rank, recovery and submodels](identification.md).
5. [Applications](applications.md), one line per family, then the calculations.
6. [Restricted fits](restricted-fits.md) for the 32 rows with unbounded likelihood.

## Scope

The [inventory](../asymptotics-coverage/README.md) has 1,049 rows, each a family, a set of held coordinates and a
stratum of truths. The audit covers the 397 regular and 25 nonsmooth rows, 422 in 84 families. The other
627 were excluded by their local geometry. The checks by family are written arguments. They do not change the
evidence labels of the inventory or the scope of any Lean theorem.

| Proof route | Families | Rows | Main calculation |
|------------|---------:|------:|-----------------------------------------------|
| E | 23 | 47 | Exponential moments on a larger box |
| L | 9 | 25 | Weighted location-scale energy |
| P | 12 | 86 | Two power tails and the moving edge pole |
| B | 3 | 32 | Bounded power edges |
| J | 7 | 76 | Kinks, joins and cusp derivatives |
| T | 5 | 35 | Student and skew derivative envelopes |
| W | 9 | 55 | Positive shapes, thin tails and the zero-shape extension |
| Q | 3 | 13 | Score bounds in quantile coordinates |
| M | 9 | 35 | Integrating out a hidden variable or binning |
| D | 4 | 18 | Direct count envelopes |

**287 rows** use the definable energy argument (L, P, B, J, W, Q). **135** use complementary sufficient conditions, comprising 47 exponential, 53 smooth (T and D) and 35 marginal. This is an allocation of proofs, not a maximum possible reach of definability. Several families have more than one route. In all cases we get (U) and bounded-window LAN in the specified continuous chart, allowing ambient extensions and fixed integer cells. The proofs do not assume the reported log likelihood is twice differentiable. A positive information conclusion requires the rank guards.

## Checks

The scripts check bookkeeping and numerical examples, not proofs. Run them from this folder.

| Command | What it checks |
|---|---|
| `python3 inventory.py --check` | [coverage.csv](coverage.csv) against the inventory, the route table |
| `python3 windows.py` | Rewrites [windows.csv](windows.csv), the consistency proof for each row |
| `python3 screens.py --check` | Every count in [applications](applications.md) and its family table |
| `python3 check_spacings.py`, `python3 check_pilot.py` | Row counts and examples in [restricted fits](restricted-fits.md), need SciPy and mpmath |
| `python3 check_cdf_stress.py` | The strict-witness formula in [cdf_stress.py](cdf_stress.py) against the original CDF inequalities, needs NumPy |

Running `cdf_stress.py` regenerates [cdf_stress.csv](cdf_stress.csv) and is slow. The folder [lean](lean/) has research checks
outside the library. They were compiled when written and are not part of the build:
[LomaxBurr](lean/LomaxBurr.lean), [SmoothSymmetry](lean/SmoothSymmetry.lean), [BetaPower](lean/BetaPower.lean), [TwoPiece](lean/TwoPiece.lean),
[Power](lean/Power.lean), [GedEfficiency](lean/GedEfficiency.lean) and [Contrast](lean/Contrast.lean).

## Sources

Le Cam's [On Some Results of J. Hájek Concerning Asymptotic Normality](https://www.stat.berkeley.edu/~rice/LeCam/papers/Hajek2a.pdf), Proposition 4 and its corollary, treats scalar paths, absolute continuity via Lusin's condition and a zero convention at missing derivatives. His argument motivated the exceptional sets in the [energy test](envelopes.md#1-differentiability-from-energy), where one low-energy line per direction replaces the scalar path. The curve variation step is related to general geometric bounds in [Loi and Phien](https://arxiv.org/abs/1204.5744). The independent VC and empirical-process ingredients are [Onshuus and Quiroz](https://arxiv.org/abs/1511.07098) and [van der Vaart and Wellner, equation (1.1)](https://pmc.ncbi.nlm.nih.gov/articles/PMC3299941/). Compare the moving-support likelihood treatment in [Bücher and Segers](https://lirias.kuleuven.be/retrieve/1490e3e2-13e4-4e32-bb70-4a8f9c977c19), Proposition 2.1. The targeted search did not settle priority for the exact maximal inequality or the energy criterion.

The starting point was the supplied set of working notes on o-minimal likelihood asymptotics, especially *A square-root envelope criterion for uniform likelihood expansions*, *Scalar parameter lemma for condition (U)* and *A consistent global MLE with an exponential limit at an interior point*. The normalization argument, two quarter-quadratic terms and shell argument follow the first note. The selector inequality gives an alternative to the parameter grid in the second. The [small moving peak](counterexamples.md#differentiability-alone-does-not-control-the-envelope) changes the height and width in the third.

The density conventions are the repository's [base family dossiers](../../../univariateML-cpp/include/cppunivariate/distributions). The pointwise unit is the [inventoried family, held mask and point](../asymptotics-coverage/README.md), not each possible value of a held coefficient. The written checks do not modify Lean declarations or change evidence labels.

For the geometric ingredients we use the cell decomposition and monotonicity theorems in van den Dries, *Tame Topology and o-minimal Structures* (1998), and Wilkie's o-minimality theorem for the real exponential field. The analytic ingredients are weak compactness in Hilbert space, empirical-process symmetrization and the first and third lemmas of Le Cam. For the statistical background see van der Vaart, *Asymptotic Statistics* (1998), Chapters 5–7.
