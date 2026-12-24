# Two moving-join models, one population argument

See the [dominated C1 family screen](coverage.md) and [84-family index](families.md) for the next migration candidates. The [second pair](score.md) shares an information identity before checking rank.

## Implemented replacement

[dominatedC1](../../../lean/Asymptotics/Chaining/DominatedC1.lean) now supplies the original local likelihood witness for [Huber](../../../lean/Asymptotics/Families/HuberExpectation.lean#L50) and [two-piece normal](../../../lean/Asymptotics/Families/TwoPieceNormalExpectation.lean#L26). Both exact and approximate likelihood comparisons continue through the same free and held-coordinate theorems. The source of the fit, the consistency proofs, the score moments and the information matrix are unchanged.

### Why one envelope works

Write $p$ for the truth, $f_q=\exp\ell_q$ for normalized densities relative to $\mu$, $P=f_p\mu$, and $s_q$ for the log derivative. On a closed ball in the parameter domain suppose

$$
 f_q\le M,\qquad \|s_q\|\le L,\qquad
 \|s_q-s_p\|\le L\|q-p\|,\qquad L\in L^4(P),\quad \int ML^2\,d\mu<\infty.
$$

The theorem also takes measurable log sections, pointwise log differentiability throughout the ball (the interface supplies it on the domain), centered square-integrable score projections with positive definite information, and the corresponding linear equivalence. Only the radial score increment bound enters the proof. The existing empirical theorem requires $0<d<4$ and both full charts have $d=3$.

Put $u=\ell_q-\ell_p$. By the mean value inequality $|u|\le L\|q-p\|$. The population argument uses $E_P e^u=1$ and the Taylor quotient of $e^u-1-u$. The [normalized mean theorem](../../../lean/Asymptotics/Chaining/NormalizedShellMean.lean) needs a single integrable bound, supplied here by

$$
 \left(\frac{1+e^u}{2}+\frac12\right)L^2
 \le \frac{2ML^2}{f_p}.
$$

Multiplying by $f_p$ cancels the denominator. Thus normalization gives the quadratic drift without taking a derivative of the score, even at a moving join. The [normalized remainder theorem](../../../lean/Asymptotics/Local/C1Remainder.lean) handles the empirical term. For both models $L=B(1+|x|)^2$ and $M=Ce^{-a|x|}$, so the family proofs supply an eighth moment and a degree-four exponential tail integral.

The connection to the intrinsic result is the same density gap. On paper, with $a=f_p$ and $b=f_q$, the inequalities
$$
 (\sqrt b-\sqrt a)^2\le b-a-au
 \le \tfrac12(a+b)u^2\le ML^2\|q-p\|^2
$$
give the chart majorant for free. The implemented proof goes straight to the existing C1 witness. It does not invoke logChartLimit or verify LocalVC. A proof through the full intrinsic theorem would need separate work on complexity, comparisons and the output law. For subsequent migrations compare against this shorter implementation.

### Measured change

Count nonblank code lines after stripping comments relative to ea2a97166, including the new shared module and one umbrella import. Run `python3 -B lean_compression.py --check` from the parent directory. The original CSV keeps the historical source ranges. The script reads the six original files with git show, measures their replacements separately and checks the unchanged Limit theorem statements and downstream code.

| Module group | Before | After | Saved |
|---|---:|---:|---:|
| Huber Local, Expectation, Limit | 1,023 | 556 | 467 |
| Two-piece normal Local, Expectation, Limit | 997 | 519 | 478 |
| Shared proof and import | 0 | 120 | −120 |
| **Total** | **2,020** | **1,195** | **825** |

This saves 40.8% across the six modules. The narrower four-module comparison costs 342 lines including shared code, versus 607 in the earlier experiment. The extra 173 lines saved here come from the two Local modules. The 695-line original screen missed obsolete helpers beyond its selected ranges. The migration removes intermediate declarations, including the two mean Hessian APIs, joint continuity helpers, and the family-specific remainder classes. External callers of those helpers would need to adapt. The public MLE conclusions and assumptions stay fixed.

### Verification

Lean 4.36.0 checked Chaining.DominatedC1, both Local, Expectation, Limit and Held modules, and TwoPieceNormalConfine. [CheckDominated.lean](CheckDominated.lean) tests 32 declarations covering the shared lemmas, both adapters, the free and held limit theorems and all twelve named restrictions. The [audit output](dominated-axioms.txt) lists only propext, Classical.choice and Quot.sound. Existing style and deprecation warnings remain. The full umbrella and the separate two-piece Student dependency tree were not rebuilt.

From dev/lean run

```sh
export LEAN_NUM_THREADS=1
lake build Asymptotics.Families.HuberHeld Asymptotics.Families.TwoPieceNormalHeld
lake env lean ../research/regular-mle/pair/CheckDominated.lean
```

## Earlier experiment

The [experimental patch](pair.patch) replaces the population and local likelihood proofs for Huber and two-piece normal at snapshot `ea2a97166`. The patch is archived for comparison with the implemented replacement above.

## Why the Hessian disappears

Write $f_q$ for the density, $s_q$ for its log score and $p$ for the true parameter. Centering under each nearby law gives

$$
-E_p s_q = \int (f_q-f_p)s_q\,dx.
$$

At $q=p$ the density increment vanishes. For each fixed observation its product with $s_q-s_p$ is $o(\|q-p\|)$ by differentiability of the density and continuity of the score. The remaining term has derivative $h\mapsto f_p s_p\langle s_p,h\rangle$. A local bound for the norm of the original difference quotient is $CB^2(1+|x|)^4e^{-a|x|}$. Dominated differentiation therefore gives

$$
D_q E_p s_q\big|_{q=p}=-I_p,\qquad
E_p(\ell_{p+h}-\ell_p)=-\tfrac12 h^\top I_p h+o(\|h\|^2).
$$

The second equality follows by integrating the first-order approximation along the segment. The Lean proof uses a mean value bound on the error. There is no need to track where the Huber joins or the two-piece mode move.

### Scope of the checked interface

In the patch, `LocalScore.Model` assumes an open Euclidean domain, probability densities $\exp\ell_q$ on the line, observation-continuous log density and score, and a pointwise log derivative given by the score. Around every truth the score and its parameter Lipschitz constant are bounded by $B(1+|x|)^2$. On compact subsets the densities are bounded by $Ce^{-a|x|}$ for positive constants. The interface also asks for the fourth-degree tail integral, all polynomial weight moments, cross-log integrability, centered scores with square-integrable coordinates, and a positive definite information matrix given by the score second moments. Both adapters use existing facts. Some moment fields could be derived from the envelopes.

`Model.localLikelihood` takes a linear equivalence representing that information matrix and supplies the original C1 witness. The downstream chaining theorem still uses $0<d<4$. The two full models have dimension three. The held results reuse the existing restriction theorem. Family-specific exclusion of distant fits, the CLT, and the estimator comparison remain in place.

## Accounting

Nonblank code lines excluding comments, counted by [measure.py](measure.py).

| Source | Before | After | Saved |
|---|---:|---:|---:|
| HuberExpectation | 392 | 52 | 340 |
| HuberLimit | 96 | 57 | 39 |
| TwoPieceNormalExpectation | 372 | 30 | 342 |
| TwoPieceNormalLimit | 134 | 95 | 39 |
| Shared FirstOrder | 0 | 372 | −372 |
| Additional umbrella import | 0 | 1 | −1 |
| **Total charged** | **994** | **607** | **387** |

The 695 lines in the first audit were selected ranges. Here both Local files remain untouched, including 74 selected lines. Replacing the Expectation modules also removes work outside those ranges, including joint continuity and information calculations. This accounts for the different baseline. The saving is 38.9% of the four original modules after charging shared costs. It measures source size only. Some helpers such as the family-specific mean Hessian lemmas disappear from the public API. No compatibility wrappers for outside clients are included.

## Intrinsic comparison

[RootProbe.lean](RootProbe.lean) checks the raw oscillation condition for
$$
F_h=\sqrt{f_{p+h}}-\sqrt{f_p}-\tfrac12\sqrt{f_p}\langle s_p,h\rangle.
$$
The derivative of the residual is bounded by $B(1+|x|)^2\sqrt{Ce^{-a|x|}}$. This gives a single square-integrable bound for all nearby parameters, so the existing Lipschitz remainder theorem applies. The probe costs 94 extra lines including imports, specializations and checks. It shares the model interface and is excluded from the direct patch.

This verifies one input to [RawKernelCover.gaussian](../../../lean/Asymptotics/Intrinsic/RawKernel.lean#L333). A full replacement still needs the projection and normalized score isometry, flat secants and tangent filling, transport of fit comparisons and measurability, and a return from the projected Gaussian to reported and held coordinates. The probe alone retires no endpoint code. For compression, resume this route when those steps can be shared and the complete patch can beat 607 charged lines for the same contracts. Higher dimension or genuinely weaker hypotheses could justify a separate experiment.

## Verification and reproduction

The shared module, both adapters, both Limit modules and both unchanged Held modules compiled in an isolated Lean 4.36.0 build. The 29 declarations in [Check.lean](Check.lean) and the three checks in RootProbe reported only `propext`, `Classical.choice` and `Quot.sound`. These include exact and near limits for free and restricted fits plus all twelve named restrictions. The repository-wide umbrella was not rebuilt. The patch includes its import for integration.

Run the first command from the repository root. The remaining commands require a disposable copy at ea2a97166 with the Intrinsic sources added and the original family files.

```sh
python3 -B dev/research/regular-mle/pair/measure.py
git apply dev/research/regular-mle/pair/pair.patch
cd dev/lean
lake build Asymptotics.Families.HuberHeld Asymptotics.Families.TwoPieceNormalHeld Asymptotics.Intrinsic.RawOscillation
lake env lean ../research/regular-mle/pair/Check.lean
lake env lean ../research/regular-mle/pair/RootProbe.lean
```
