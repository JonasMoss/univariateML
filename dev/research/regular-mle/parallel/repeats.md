# Where free and held fits can share proofs

**Gumbel and Cauchy.** Before the [reuse pass](../reuse/README.md), the held modules already imported the free modules and repeated 362 lines in 14 substantial proof bodies. In both cases the useful object is the local regularity or moment theorem at the truth. A maximizer over a slice need not maximize over the full model, so retain each slice's own estimator comparison.

## Source screen

In the working tree after the five family migrations and before the parallel trials, [repeated.py](repeated.py) searched 3,236 Lean files below `dev/lean/Asymptotics`, including Intrinsic. Of 14,313 eligible bodies, 152 distinct texts occur in multiple modules. This amounts to 3,414 repeated body lines when each distinct text of length L appearing in m modules contributes L(m−1). These counts include nonregular settings. Pair results overlap whenever a body occurs in three or more modules.

After the Student and GED replacements and the new root constructor, the same scan finds 3,237 files, 14,293 eligible bodies, 151 shared texts and 3,370 repeated lines. The lexical count fell by only 44 while the family replacements saved 666 lines. The measures count different things. Searching for the common differentiation argument found reuse across different weights, proof styles and local names that a verbatim scan misses.

After the reuse pass, 3,240 files yield 14,272 eligible bodies, 137 shared texts and 2,968 repeated lines. The table tracks the current modules. The initial Cauchy and Gumbel counts were respectively 11 bodies (232 lines) and 3 bodies (130 lines).

| First module | Second module | Shared bodies | Body lines in one copy |
|---|---|---:|---:|
| `Families/CauchyHeld` | `Families/CauchyLocScale` | 0 | 0 |
| `Families/GumbelHeld` | `LocScale/Gumbel` | 0 | 0 |
| `Families/ExpWeibullGaussian` | `Families/PGWGaussian` | 3 | 69 |
| `Families/ExpWeibullLocalEnvelope` | `Families/PGWLocalEnvelope` | 2 | 51 |
| `Families/TwoPieceStudentT2Local` | `Families/TwoPieceStudentT2Mean` | 16 | 326 |
| `Families/HalfSkewStudentConfine` | `Families/HalfStudentFiniteTruth` | 4 | 107 |
| `Families/BBinomFreeGrowingProduct` | `Families/GrowingSizeProductLocal` | 4 | 171 |

### Original regular pilot proposals

1. **Gumbel.** Move the statement and proof of [Held.regular](../../../lean/Asymptotics/Families/GumbelHeld.lean) into [LocScale/Gumbel](../../../lean/Asymptotics/LocScale/Gumbel.lean#L280) immediately before its full MLE result. Both fits can use the same `RegularConcaveLikelihood` on the source parameters. Keep a forwarding lemma for `Held.regular`. The held file can then drop the copied private integrability, segment and envelope proofs. Test both Boolean choices of held coordinate.
2. **Cauchy.** The [full proof](../../../lean/Asymptotics/Families/CauchyLocScale.lean#L1033) already has all five inputs to [Held.scoreMoments](../../../lean/Asymptotics/Families/CauchyHeld.lean). Package those inputs once in the parent. Expose the parent interior and Hessian definitions for definitional reduction across Lean modules, retain the held names and reuse the local likelihood and mean Hessian theorem. Keep the held block-Wald restriction and check the scale chart separately. Confirm existing public statement types and reduction behaviour before dropping any duplicate.
3. **Exponentiated Weibull and PGW.** [The held proof](../../../lean/Asymptotics/Families/ExpWeibullGaussian.lean#L68) and [its counterpart](../../../lean/Asymptotics/Families/PGWGaussian.lean#L59) both push observations through log and cancel the data-only Jacobian for every held embedding. Try a generic near-maximizer transfer under a common observation transformation, with positivity almost surely and a common likelihood offset. Count only the 49 repeated lines of this proof initially. The 51 lines of local envelope matches require separate geometric hypotheses.

### Separate or deferred work

* **Two-piece Student.** The largest match includes score centering, the Hessian identity and joint expansions. The [mean chart](../../../lean/Asymptotics/Families/TwoPieceStudentT2Mean.lean#L144) still excludes the join when differentiating the score. A shared proof must handle this exception. The current everywhere-differentiable score constructor cannot be applied directly.
* **Half Student and half skew Student.** The matches include strict likelihood ratio separation, competition and consistency. Compare the underlying ratio bounds and competition sets before considering a generic lemma.
* **Growing-size beta-binomial.** The two product modules differ chiefly in dimension 2 versus 3 and namespacing. A dimension-generic profile likelihood proof is plausible, but their half-space chi-bar limit is outside the current ordinary interior project.

## Verification and stopping rule

From this directory run `nice -n 10 python3 -B repeated.py --check` to check the reviewed table against the working tree. Use `--all` to see every pair with theorem names and source lines. Overall counts are printed afresh so unrelated migrations can proceed. Update the table after migrating a reviewed pair.

The script recognizes column-zero theorem and lemma declarations with a line ending in `:= by`, followed by at least eight indented code lines. It removes comments and blank lines, strips surrounding whitespace on each line and compares the remaining lines exactly. This is a lexical screen. It skips many short or differently formatted declarations and can count the same tactic text under different local definitions. None of these counts are realized savings. Retain a migration only after checking all affected free and held theorems and axioms, preserving hypotheses and measuring a net reduction including new wrappers and imports.
