# Paper idea: a catalogue of maximum-likelihood difficulties (later)

Raised by Jonas on 2026-11-02, for after the migration. Target: a review in the
style of Statistical Science, not a theorem paper.

## Outline (refreshed 2026-12-06)

One object runs through the paper: the closure of the model (faces, limit
models, collapse points). Three questions are asked of it in turn: what the
likelihood does on *this* sample, what the MLE does as $n\to\infty$ with the
truth anywhere in the closure, and what can honestly be reported. The library
is the evidence; each claim names its grade (Lean, written proof, certified
computation, simulation).

1. **Introduction.** Solid ML: every fit ends in one of a fixed set of
   outcomes. The thesis: compactify the model and classify where the supremum
   goes, family by family; certify the answer or name the limit.
2. **The closure and the outcome set.** Exponential-family baseline
   (Barndorff-Nielsen; Geyer; Csiszár and Matúš). The atlas definition: the
   upper semicontinuous envelope on a compactification. Outcomes: attained
   (unique, finite set, continuum), a named limit model, collapse to infinity,
   an unnamed unattained supremum. Tameness as the standing hypothesis that
   keeps this list finite, with the oscillating counterexamples
   ([tameness note](2026-12-05-tameness-as-organizing-concept.md)).
3. **Geometry of the boundary.** Seams with a sign-changing coordinate whose
   first-order slope is a dispersion statistic (NB/binomial/Poisson,
   GPD/Lomax/exponential, Burr/Weibull, Student/normal); cusps (Burr's Pareto
   limit); corners decided at second order (the BB Poisson corner, GB2's
   lognormal corner); collapse at atoms and ties (Cauchy $2k<n$, NIG at mass
   $1/3$); integer parameters (hypergeometric, beta-binomial size);
   multimodality and exact ties. Material: the sections below,
   `dev/research/ml-behaviour.tex`, `dev/research/failure-gallery.tex`.
4. **From analysis to a fitter.** Certificates (exact and outward-rounded
   comparisons, root inclusion in seam coordinates, integer searches with tail
   bounds), the outcome type, the strict test layer and independent replay.
   Case studies: the Student fitter recommending "use the normal" because its
   df grid stopped at 1000 (88 wrong recommendations and 362 numerical stops
   in a 454-call replay, all fixed by working in $\tau=1/\nu$; TASK-629/630);
   the certified hypergeometric search (TASK-606). The wrong answers of the
   legacy fitters as motivation.
5. **What an outcome means: asymptotics on the closure.** Interior regular
   limits; the escape probability $1/2$ at the NB Poisson face (so "use
   mlpois" is not evidence for Poisson); the Student face; endpoint regimes
   by edge exponent (Smith); the NIG cusp; the stratified argmax theorem as
   the common statement ([note](../research/stratified-argmax/2026-12-06-stratified-argmax.md)).
   Coverage map totals and what stays open
   ([coverage map](../research/asymptotics-coverage/README.md)). A handful of
   results that tell the story, not the 1049-row table.
6. **Consequences for inference** (short, forward-looking). Wald fails near
   faces; uniform coverage is decided by drifting-parameter limits per face;
   likelihood-ratio regions should be allowed to contain the limit model;
   percentile intervals at fitted endpoints have zero coverage (TASK-269)
   ([inference note](2026-12-01-inference-beyond-asymptotics.md)).
7. **Open problems.** No general existence theorem outside exponential
   families; joint uniqueness unknown for most families; the hard asymptotic
   rows (unit-edge free exponent, NIG faces, GB2 soft wall); certificate
   budgets.
8. **Appendix: the catalogue.** One row per family: outcome types, limit
   models, certificate status, asymptotic type. Generated from the atlas and
   the coverage map.

Questions for Jonas: one paper or two (the asymptotics could become a
separate theory paper, though the stratified note judges its abstract theorem
known results in new form); how much Lean appears in the text (proposal:
grades in the catalogue, a short appendix on the formalization); venue.

## Thesis

For exponential families the existence theory is complete: the MLE exists iff
the mean sufficient statistic lies in the interior of the convex support, and a
face of the support identifies the limit (Barndorff-Nielsen 1978; Geyer 2009,
directions of recession; Csiszár and Matúš, closures of exponential families;
citations to be checked). Outside exponential families the same picture mostly
survives as "compactify the model, classify where the supremum goes", checked
family by family. A fitter can certify its answer or name the limit it escaped
to (the two-outcome procedure).

## Failure modes seen in the 99 families

1. Escape to a limit model: supremum attained only in the closure (Lomax to
   exponential, sn to half-normal, Burr to Weibull/Pareto, bbinom to NB/Poisson).
2. Collapse: unbounded likelihood at atoms or ties (multiplicity conditions such
   as 2k < n for Cauchy; tnorm endpoint collapse).
3. Faces of the convex support (cmb at fixed size: support polygon of
   (x, log choose(N, x))).
4. Integer parameters: size searches with tail cutoffs and block bounds (hyper,
   nhyper, cmb, bbinom, tbinom).
5. Multimodality and non-identifiability (slash, Cauchy with scale held,
   genbeta ridge).

## Material already in the repository

- Existence statements and graded limits in all 99 dossiers (TASK-101.6.4.1),
  `dev/research/ml-behaviour.tex` (closure, firmness grades).
- Certificates (TASK-116, TASK-113, TASK-114, TASK-121): skellam, sn, dgamma,
  slash, ht, cauchy (geodesic convexity), cmb block bounds, hyper Poisson
  envelope.
- Non-maximizers returned by the previous fitters and fixed under rule R6
  (evaluation reports 2026-11-02: burr-collapse, norm-collapse, cauchy-bracket,
  bracket-fixes, zib-zero, gompertz-extreme).

## Seams (added 2026-11-03)

"Seam", "cusp" and "corner" are provisional working labels, not established
terms ("cusp" clashes with singularity theory). Candidates for the paper:
removable versus essential boundary. Related literature: boundary-parameter
tests (Chernoff 1954; Self and Liang 1987), one-sided score tests for
overdispersion (Dean and Lawless 1989; Tarone 1979), sign-extending
reparametrizations (Prentice 1974; the Katz family; GPD), nonregular
threshold problems (Smith 1985), singular information (Rotnitzky et al.
2000). Citations to be checked.

Many "escapes" are not boundaries but seams: a limit model that sits inside
a larger smooth family, with the fitted family on one side. Reparametrize the
escape coordinate so the limit is at zero and let it change sign.

- `kappa = 1/N`: binomial (`kappa > 0`), Poisson (0), NB of shape `-1/kappa`.
  The first-order slope at Poisson is `-h(v - mu)/2 kappa`; the binomial-size
  and NB-shape existence results are its two signs.
- BB, NB, beta-negative-binomial, by the same substitution in the
  hypergeometric ratio. The BNB side is local geometry only, not a BB limit.
- GPD in `xi`: Lomax (`xi > 0`), exponential (0), bounded support (`xi < 0`).
  The slope at the exponential is `h(m2/(2 xbar^2) - 1)`, i.e. CV > 1,
  while the Lomax dossier's exact criterion is a profile condition.
- Burr XII is the GPD on `x^c` (`xi = 1/k`, `sigma = s^c/k`), so its
  Weibull limit is the same seam; the other side has bounded support.
- Generalized gamma in Prentice's parametrization: lognormal at zero.

The recurring pattern: the first-order seam slope is a dispersion-type
statistic and gives a sufficient condition; the exact existence criterion is
global and differs. Where two seams meet (the Poisson corner of BB, and
presumably the lognormal corner of GB2), the first-order scores are collinear,
the information is singular, and the answer is decided at second order.

Not every face is a seam. Burr's Pareto limit is a cusp: the profile is
`H(k) = P + n k log k + O(k)`, so it is a local maximum of the extended likelihood for every sample and
the first-order test is replaced by a global one (at least half the sample
at its minimum: no finite MLE). Burr also has exact finite/face ties and a
face crossing `P = W` with a strictly better finite fit
(`2026-11-03-burr-closure-report.md`).

The bbinom reports (2026-11-02 map; 2026-11-03 closure and cert) work this out
in full for one family; see `2026-11-03-bbinom-free-size.md`.

## Thin spots

No general existence theorem outside exponential families; joint uniqueness is
"unknown" for most families.
