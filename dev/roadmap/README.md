# Roadmap

The plan lives in the [GitHub milestones](https://github.com/JonasMoss/univariateML/milestones),
in this order:

1. Release 2.0
2. Research cleanup
3. Existence paper
4. Theory for the new families
5. Correct rounding: evaluate and decide

Open work outside them is in [GitHub Issues](https://github.com/JonasMoss/univariateML/issues),
with the label `later` for deferred ideas. This folder keeps the
[decision log](decisions.md), which records what was chosen and why, and the
notes whose reasoning is too long for an issue.

## Conventions

- One file per idea, named `YYYY-MM-DD-short-slug.md` by the day it was recorded.
- State the status, the idea, what would make us return to it and how to check the result.
- Link the note and its issue to each other. Open an issue before working on a note without one.
- When the work lands, move lasting results to the dossier or research folder
  and settled choices to the decision log. Then delete the note.

## Rules and references

- [Parameter rules](2026-10-29-parameter-rules.md): R1 to R8 for coefficients, holds, defaults and restrictions.
- [Inference regularity](2026-10-30-inference-and-dqm.md): which models support intervals and tests, and what is missing.
- [Reference-package coverage](2026-10-28-new-distributions.md): how extraDistr, actuar and flexsurv map to our families.
- [Reverse dependencies and the 2.0 name](2026-11-23-revdep-and-package-name.md): downstream checks for the release decision.

## Papers

- [Difficulties of maximum likelihood](2026-11-02-ml-difficulties-paper.md): scope and outline of the existence paper.
- [Two binomial peaks](2026-11-29-binom-peaks-paper.md): the size profile is not unimodal and has at most two strict peaks.
- [Tameness](2026-12-05-tameness-as-organizing-concept.md): o-minimality as an organizing idea for the existence paper.

## Existence and fitting

- [Sample-checkable conditions](2026-11-27-sample-checkable-existence.md): criteria that can be decided before fitting. Done for `lst` only.
- [Beta-binomial with size and both shapes free](2026-11-03-bbinom-free-size.md): the bounds that a certified fit still needs.
- [Feller-Pareto finiteness](2026-11-29-fpareto-finiteness-routes.md): routes to a Lean proof for two holds, and why endpoints are hard.
- [Censoring and truncation](2026-11-05-censoring-truncation.md): how limits and existence change when observations are censored.
- [Native window evaluator](2026-11-22-native-window-evaluator.md): one core evaluator for `geom` and `nbinom` windows. Not planned.
- [Generated `tlambda` seed table](2026-11-08-tlambda-pregenerated-inverse-table.md): an option if startup time matters.

## Families

- [The Pearson system](2026-11-08-pearson-system.md): fit all types as one four-parameter model.
- [Skewed q-Gaussian](2026-11-11-skewed-q-gaussian.md): why no skew extension is canonical.
- [Two remaining density proposals](2026-10-31-useful-density-proposals.md): signed generalized gamma and adapted power generalized Weibull.
- [Neutral-theory abundance](2026-11-12-mzsm-volkov.md): MZSM is banked and Volkov is out of scope.
- [Classical failure families](2026-10-29-classical-failure-families.md): free-threshold models and a failure gallery.
- [Log-periodic location family](2026-12-21-oscillation-family.md): a rate without a limit law.

## Asymptotics and inference

- [Uniform likelihood inference](2027-01-01-uniform-inference.md): proposed subprogram, one uniformly valid cutoff per parameter.
- [Pointwise asymptotics](2026-11-30-pointwise-asymptotics.md): what the fit does at each point of the closed model.
- [What to formalize next](2026-12-14-pointwise-lean.md): priorities and reusable upstream Lean code, with its [file hashes](2026-12-14-pointwise-lean.sha256).
- [Compressing the asymptotics library](2026-12-18-pointwise-compression.md): one shape for every pointwise law in Lean.
- [Beyond first-order asymptotics](2026-12-01-inference-beyond-asymptotics.md): bounded likelihood-ratio regions, bootstrap validity and other ideas.
- [Intrinsic geometry](2026-12-14-intrinsic-geometry.md): uniform inference. Paused.

## Beyond maximum likelihood

- [Other estimators](2026-11-01-estimation-beyond-ml.md): spacings and Bayes actions that respect the closure.
- [Principled resolutions](2026-12-04-principled-ml-failure-resolutions.md): what to return when no maximum exists.
- [Trimmed and resolution likelihood](2026-11-29-trimmed-and-resolution-likelihood.md): two estimators that always exist, and their cost.

## Python

- [Teaching and simulation package](2026-10-30-python-teaching-and-simulation.md): objects, outcomes and staging for the planned binding.
