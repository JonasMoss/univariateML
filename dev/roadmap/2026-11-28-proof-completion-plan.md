# Proof completion plan (2026-11-28)

Goal: every base existence-atlas claim (523 regimes × criterion, failure,
uniqueness) backed by a reviewed, full Lean proof. Modifier claims
(truncation, zero modifiers) are parked after the jobs already running.

## Where the base atlas stands

Every base claim has a reviewed written proof or full Lean coverage; no claim is unproved. The NIG dossier (2026-11-30)
added nig all free (fully in Lean) and nig held mu and beta+mu (written). The rayleigh all-free
failure claim was reworded on 2026-11-28 to the likelihood statement alone (the fitter guard is a C++ matter) and rests
on its written proof. Full Lean coverage, from `atlas.csv` after atlas-coverage46 and the [beta-binomial proof](../research/evaluations/2026-12-13-bbinom-heights.md) of 2026-12-13.

| Question | Full Lean | Written only | Unproved | Written only, almost-everywhere |
| --- | ---: | ---: | ---: | ---: |
| Criterion | 520 | 3 | 0 | 0 |
| Failure | 521 | 2 | 0 | 0 |
| Uniqueness | 456 | 67 | 0 | 58 |

atlas-coverage46 promoted hyper all-free uniqueness (`HX1Hyper.all_free_comparison`: explicit cutoffs and the
assembled procedure); its proposed criterion rewording was not joined, so the graded wording stays. atlas-coverage45 promoted eleven uniqueness claims to full Lean: gev held mu and held sigma, frechet held sigma,
sgomp all free, bhatt all free, held mu, held mu+sigma and held sigma, lst all free and held mu, and ht held mu. Binomial
and gev all-free uniqueness keep written status with partial Lean evidence. Before that (reviews up to atlas-coverage44)
uniqueness was 443 / 77 / 0. At the update before that (reviews up to atlas-coverage26) the counts were 497 / 490 (+1 unproved) / 413.

Three criteria still rely on written proofs.

- NIG with mu held or beta and mu held.
- fpareto min (since proved, [2026-12-13](../research/evaluations/2026-12-13-fpareto-complete-lean-report.md)):
  finiteness of the connected stationary components (an o-minimality argument). Four Lean passes
  stalled on it, last lean-burrwit (TASK-573). The same step blocks fpareto min+shape1 and min+shape3 uniqueness.
  These claims rest on their written proofs. A possible route that avoids o-minimality (not checked): if the
  escape analysis shows a compact superlevel set inside the open parameter domain, the stationary set there is
  the zero set of a real-analytic map, and Łojasiewicz's local finiteness of semianalytic sets gives finitely
  many components on it. Mathlib has neither theory, so either route is a large Lean project. Routes and the
  cheaper family-specific profiling route: [fpareto finiteness routes](2026-11-29-fpareto-finiteness-routes.md).

Binomial both-free uniqueness (resolved 2026-11-29/30): DeRiggi's unimodality is false; the claim now rests on the reviewed peak theorem (at most two strict peaks) in [the gap note](2026-11-29-binom-unimodality-gap.md), the counterexamples are in Lean (`BP1BinomialPeaks`), and lean-binom-twopeaks (TASK-600) put the distinct-zero and peak/run bounds in Lean (`BP2BinomialPeaks`). Still open in Lean:
zero multiplicities, the continuous score, the four-size corollary, the 2001/2003 witness and the length-20 reduction.

Reviewer rewordings that would narrow a claim are not joined; they stay in the review data folders
(atlas-coverage29 tlambda all free, atlas-coverage32 ged mean and huber mu+sigma, atlas-coverage33 sstd
mean+sd+xi and mean+xi, atlas-coverage38 st xi, atlas-coverage39 binom all-free uniqueness).

Jobs merged since the previous update (each Lean job followed by its review): lean-tlambda3, lean-gbtree3,
lean-misc1, lean-disc7, lean-ae12, lean-ae13, lean-student3, lean-allfree3, lean-gamma4, lean-gb2af, lean-ae14,
lean-ae16, lean-misc2, lean-misc3, lean-ae15, lean-disc8, lean-burrwit, lean-cert1 (sstd all-free criterion and
trgamma/invtrgamma all-free uniqueness, via exact rational certificates); reviews atlas-coverage27 to
atlas-coverage44. Prior-work searches (TASK-583 to TASK-586): `2026-11-29-prior-*-report.md` in the evaluations folder.

Steps 1 to 5 are closed: the 125 written-only claims outside almost-everywhere
uniqueness rest on their reviewed written proofs, and the missing Lean step for
each is recorded in the closing tables of the reviews
[atlas-coverage7](../research/evaluations/2026-11-28-atlas-coverage7-report.md#closing-record-for-families-with-both-passes),
[atlas-coverage8](../research/evaluations/2026-11-28-atlas-coverage8-report.md#closing-record-for-families-with-both-passes)
and [atlas-coverage9](../research/evaluations/2026-11-28-atlas-coverage9-report.md),
and for step-5 families in the earlier reviews of their rounds.

Step 6 (almost-everywhere uniqueness): lean-ae5 (TASK-504) proved the shared
fixed-count null-tie theorem (`Generic/AE5Weighted.lean`), with face and contact
competitors taken as off-null separation hypotheses, and three pilot families.
Its [classification](../research/evaluations/2026-11-28-lean-ae5-report.md#atlas-inventory)
sorts the 115 claims into seven proof routes with the family inputs each still
needs.

## Order of work

Each step is one Codex Lean job followed by one independent coverage review.
Targets exclude almost-everywhere uniqueness. Lean effort per family is bounded
(decision of 2026-11-28): one broad pass, then at most one deep pass. Claims still
open after that rest on their reviewed written proof; the job report records the
missing Lean step.

| Step | Families | Claims | Card |
| --- | --- | ---: | --- |
| 1 | hyper, nhyper, gpd, triang, pareto2, pareto3, lomax, invpareto, binom, dgamma, skellam | 31 | TASK-489 (first pass merged, about half complete); TASK-491 (second pass merged; done: 5 claims stay written-only) |
| 2 | bbinom, cmb, bnbinom, cmp, pig, nbinom | 46 | TASK-490 (first pass merged, 19 complete); TASK-494 (second pass merged; done: 12 claims stay written-only) |
| 3 | positive-shape families: genbeta, gb2, betapr, fpareto, pgw, expweibull, fatigue, frechet, trgamma, invtrgamma, invburr, nsbeta, gev | 53 | TASK-493 (broad pass merged, 4 complete); TASK-495 (gev, frechet, expweibull: all 7 proved); TASK-496 (genbeta, nsbeta: 5 of 15 closed); TASK-497 (gb2, fpareto, trgamma, invtrgamma: building blocks only, no claim closed); TASK-499 (betapr, invburr: all targets, invburr via certificate hypotheses); TASK-500 (pgw, fatigue: all 6 proved) |
| 4 | tlambda; huber, bhatt, emg (deep passes only) | 30 | TASK-501 (tlambda: 6 of 13 closed); TASK-502 (huber, bhatt, emg: all 17 targets addressed) |
| 5 | std, lst, st, sstd, sged, snorm, sn, ged | — | done: both passes already ran (lean-locscale, lean-skewls, lean-twopiece, lean-student, then lean-twopiece2, lean-student2, lean-ged); their written-only claims stand |
| 6 | almost-everywhere uniqueness, all families | 115 | TASK-504 (classification, shared theorem, pilot); reviewed groups: TASK-507 analytic incidence, TASK-508 Student rational, TASK-511 direct (GB2 tree, gengamma), TASK-513 direct and missing score, TASK-515 moving branch, TASK-519 analytic germs (st, slash), TASK-523 named crossing witnesses (inventory; folded normal joined). Then TASK-552 sstd piecewise, TASK-554, TASK-564, TASK-568 and TASK-570 (lean-ae12 to lean-ae16), TASK-573 Burr witnesses; all merged and reviewed. 69 claims stay written-only. |
| 7 | third passes and repairs (Jonas, 2026-11-28: "don't hold back") | — | Reviewed: TASK-509 sstd held masks, TASK-510 and TASK-521 sged, TASK-525 snorm and ged, TASK-532 gb2 held shapes, TASK-517 joins, and the audit repairs TASK-533 and TASK-536. Later merged and reviewed: TASK-535, TASK-539, TASK-540, TASK-541, TASK-542, TASK-544, TASK-546, TASK-548, TASK-550, then TASK-556, TASK-559, TASK-560, TASK-562, TASK-566, TASK-572. TASK-575 (lean-cert1) merged and reviewed (TASK-587). |

Steps 4 and 5 were reduced on 2026-11-28: the families in step 5 have already had a
broad round and a dedicated second round, so under the bounded-effort rule their
remaining claims rest on the written proofs. The step-4 families had only broad
rounds and get one narrow deep pass each.

Step 3 showed that broad passes stall on these families: the missing piece is
almost always escape exhaustion (upper envelopes or compact superlevel sets in the
joint parameter chart), a separate analytic proof per family. From step 3 on, jobs
take one to three related families at a time.

## Modifier atlas (parked)

Parked on 2026-11-28 after lean-trunc5 (TASK-487), lean-zero6 (TASK-488) and
their review atlas-modcov4 (TASK-492). Full / partial-only Lean claims across the
seven modifiers: criterion 34 / 120, failure 9 / 62, uniqueness 34 / 49. Written
proofs cover about 417 of 520 criteria per truncation modifier. What remains
open, by modifier and family group, is the closing table of the
[atlas-modcov4 report](../research/evaluations/2026-11-28-atlas-modcov4-report.md#open-lean-coverage-by-modifier-and-family-group).

## Grade audit

Reviews on 2026-11-28 found five inherited `full` grades that overstate their theorems against the current claim
wording (invburr criterion; gengamma all-free criterion and failure; burr all-free criterion and failure). Each was
regraded `partial` with an exception row. atlas-audit1 (TASK-527) checks the remaining full grades on claims with
sufficient conditions or named samples, and a seeded random sample of 30 older full grades. Result: 7 of 30 random
older grades (23%) and 2 of 12 targeted grades overstate the theorem, mostly a branch proved only in a sibling theorem;
the nine regrades are applied with exception rows (huber epsilon uniqueness is unproved until a joined statement lands).
Full re-audit of the remaining older full grades: TASK-528 to TASK-530 (main map, by family) and TASK-531 (other older
fragments); a joins job then repairs what can be repaired by joining sibling theorems. TASK-529 (gpd..lnorm): 46 of
172 grades partial, 45 with named sibling declarations; applied, 26 claims lose Lean status (9 have no written row and
show as unproved until joined). Joins for audits 1 and 3: TASK-533 (31 theorems for 37 claim keys, incl. all nine unproved; review TASK-543: 30 of 31 full). TASK-531 (30 other older fragments): 47 of 525 partial (43 with siblings);
applied, 35 claims back to written; joins TASK-535 (41 theorems for 43 of 44 keys; review TASK-549). TASK-528 (main map, bbinom..gompertz): 115 of 206 partial;
TASK-530 (logis..zeta): 73 of 181 partial; both applied (41 and 40 claims lose Lean status); joins TASK-536 (31 declarations for 58 claim keys; review TASK-547: all 58 keys full) and
TASK-539 (39 declarations for 44 of 45 keys plus four lean-sged4 companion joins; review TASK-551). After all audits and the coverage19 promotions: criterion 420 Lean, 80 written,
20 unproved; failure 444 / 60 / 15
(plus 1 cited); uniqueness 375 / 135 / 10. The unproved claims never had a
written row and rest on Lean pieces that the joins restore.
