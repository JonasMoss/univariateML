# Tameness (o-minimality) as an organizing concept for the ML-difficulties paper

Idea, not scheduled. Recorded 2026-12-05 after reading Noll, *Convergence of the EM algorithm via proximal
techniques* ([arXiv:2601.02252](https://arxiv.org/abs/2601.02252)), which assumes the log likelihood is
definable in an o-minimal structure. Related: [fpareto finiteness routes](2026-11-29-fpareto-finiteness-routes.md),
[prior-ominimal report](../research/evaluations/2026-11-29-prior-ominimal-report.md) (TASK-586), and the
[paper plan](2026-11-02-ml-difficulties-paper.md).

## The idea

The paper catalogues ML pathologies: nonexistence, escape to a limit model, unbounded likelihood, multiple
maxima, ties between an interior maximum and the escape height. All of these are *tame*: they occur in
likelihoods that are definable in an o-minimal structure. What o-minimality excludes is oscillation, e.g.
the real-analytic counterexamples in the fpareto note:

- $J(t)=B-1/t+\sin(t^2)/t^3$: infinitely many local maxima with heights increasing to the escape height $B$;
- $J(t)=B-(1-\cos t)/t^2$: infinitely many global maximizers tied with the escape.

So the natural standing hypothesis for the paper is tameness, not smoothness: analyticity does not exclude these
examples. Proposed formulation: for each fixed sample, the log likelihood is definable in a fixed o-minimal
expansion of the real field.

Honest assessment (Jonas, 2026-12-05): appealing, but by itself it only rules out a narrow class of
oscillating examples. It may matter more later, as the reason our outcome set is complete (below).

## What tameness gives (standard o-minimal results, read for ML)

| Result | ML reading |
| --- | --- |
| Monotonicity theorem | Profiled one-variable heights $J(t)$ and $J'(t)$ are eventually monotone and have an eventual sign at each end (the exact open step 5 in the fpareto note). |
| Cell decomposition | Stationary set and maximizer set have finitely many connected components. |
| Definable Sard | Finitely many critical heights; no local maxima accumulating at the escape height. |
| Uniform finiteness | For fixed family and sample size $n$, one bound $N(n)$ on the number of components, valid for every sample. |
| Curve selection | An unattained supremum is approached along a definable curve to the boundary, with a limit along it: escapes are along tame arcs with well-defined heights. In $\mathbb{R}_{an}$ these have Puiseux-type expansions, matching our seam expansions. |
| Closure under projection | Profile likelihoods $\sup_\eta \ell(\theta,\eta)$ are definable again. Analyticity is not preserved by profiling; tameness is. |
| Kurdyka–Łojasiewicz inequality | Ascent methods (EM, proximal, gradient) converge as iterates, with a rate $O(k^{-\rho})$ (Noll). A possible later hook for fitter certificates. |

Candidate organizing theorem: for a tame family and any sample, the ML problem falls in exactly one of finitely
many structured outcomes: finitely many maximizer components, or a supremum reached along a definable escape arc
(possibly tied with finitely many interior components). This is the shared outcome set of design principle 1
([AGENTS.md](../../AGENTS.md)); tameness explains why the set is complete, i.e. why a family-by-family case
analysis always terminates.

What it does not do: exclude ties, nonexistence or curves of maximizers (non-identifiability); give explicit
bounds ($N(n)$ exists but is not computed); or apply to the expected log likelihood, censored or CDF-based
likelihoods, since o-minimal structures are not closed under integration in general (partial theory:
Lion–Rolin, Cluckers–Miller). The empirical likelihood for a fixed sample is a finite sum and stays tame.

## Which structure

Two o-minimal structures need not combine into one, so the paper must name a single structure. Candidate:
the Pfaffian closure (Speissegger 1999: the Pfaffian closure of any o-minimal expansion of the real field is
o-minimal) of van den Dries–Speissegger's $\mathbb{R}_{\mathcal G,\exp}$, which defines $\exp$ and
$\Gamma$ on $(0,\infty)$ (and, to confirm, $\zeta$ on $(1,\infty)$). Pfaffian closure adds
functions such as $\operatorname{erf}$.

Rough check of what our densities use (from `dpqr.hpp`; densities only, not d/p/q for CDFs). To verify before
any claim is made:

| Ingredient | Families (examples) | Status |
| --- | --- | --- |
| algebraic, $\exp$, $\log$ | most location-scale and power families, lgser | $\mathbb{R}_{an,\exp}$ |
| $\log\Gamma$, $\log B$ in the parameters | gamma clan, beta clan, GB2 tree, nbinom, binom, bbinom, bnbinom, GED/SGED, Student, nhyper | $\mathbb{R}_{\mathcal G,\exp}$ (van den Dries–Speissegger) |
| $\Phi$ / $\operatorname{erf}$ | sn, emg, fatigue, foldnorm, discretized normal | Pfaffian ($\operatorname{erf}'$ is $\exp$ of a polynomial) |
| $\zeta$ on $(1,\infty)$ | zeta | believed in $\mathbb{R}_{\mathcal G,\exp}$; confirm |
| incomplete gamma $P(a,x)$ jointly in $(a,x)$ | dgamma, discretized-gamma probabilities | unknown |
| Bessel $K_\nu$ | NIG, PIG | unknown |
| Bessel $I_k$ | Skellam | unknown |
| infinite-series normalizer $\sum_k \lambda^k/(k!)^\nu$ | CMP, CMB | unknown |

The unknown rows are where a paper statement would have to say "assuming definability" or exclude families.

## Relation to the Lean work

Lean has no formalized o-minimal structure defining $\Gamma$ (TASK-586), so each Lean proof establishes
the specific tame consequence it needs (eventual sign, finitely many components on a compact) by hand. The paper
can present o-minimality as the umbrella and the Lean proofs as checked instances of what it would give.

## Possible later uses

- A section of the paper: "Why the outcome set is complete" (tameness + curve selection).
- KŁ-based convergence statements for iterative fitters, feeding certificates.
- If Lean o-minimality matures (Chernikov's Lean 4 work), the fpareto `min` claim becomes reachable.
