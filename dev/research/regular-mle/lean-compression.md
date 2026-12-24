# How much Lean could the ordinary MLE theorem replace?

[Source inventory](lean_compression.csv) · [Reproduce the audit](lean_compression.py) · [Ordinary theorem](ordinary.md) · [Lean status](lean-plan.md)

**Update.** The [implemented replacement](pair/README.md#implemented-replacement) saves 825 code lines across six modules after shared costs. It uses normalization and existing chaining. The [second replacement](pair/score.md) saves another 397 lines by sharing the score identities of Slash, skew normal and skew Student. The [parallel review](parallel/README.md) extends the shared argument to Student and GED, bringing measured savings to 1,888 lines before the separate 58-line intrinsic addition. The [reuse round](reuse/README.md) saves another 700 lines. Counting the earlier 58-line root constructor too gives 2,530 lines saved across the targeted modules. The figures below describe the pre-replacement snapshot.

The [matched pair](pair/README.md) and [intrinsic pointwise criterion](contrast/roots.md) are follow-up experiments. The two new root modules cost 240 code lines plus two umbrella imports. The candidate ranges below remain unchanged.

**Original decision.** Test Huber and two-piece normal together. Keep their existing endpoint statements, score moments, information, and consistency proofs. Compare a single first-order proof for both families with a direct extraction of their repeated second-order argument. No source deletion is justified by this audit alone.

## What was measured

Original inventory based on ea2a97166, including the local Intrinsic directory. Count files under dev/lean/Asymptotics recursively, excluding the umbrella, external libraries and finite-sample library. A code line has something left after removing comments and blanks. Counts include statements, definitions, imports and proofs. The CSV gives one row per module. The source scan reads import commands and declaration names, without elaborating Lean.

| Scope | Modules | Code lines |
|---|---:|---:|
| Prior asymptotics library | 3,194 | 566,812 |
| Of which Families directory | 2,774 | 469,823 |
| Intrinsic | 40 | 7,214 |
| Of which reachable from RawKernel, including itself | 32 | 5,923 |
| Prior modules importing Intrinsic directly or indirectly | 0 | 0 |

The prior library includes singular limits, boundaries, escape arguments and other work outside this project. Its size gives context only. The umbrella reexports both developments. No existing family module has switched to the intrinsic route.

**Broad search.** In Families, 671 declaration names in 143 modules matched Hessian, localLikelihood or three score-derivative patterns in the script. Their approximate source spans cover 10,428 code lines. The scan counts the header and succeeding indented lines. It finds 59 declarations named mean_hessian and 46 named localLikelihood. Some hits support singular or boundary results. It misses proofs with different names. Treat these as places to inspect, never as a savings estimate. The detailed sample below overlaps this search.

**Detailed sample.** The script specifies disjoint inclusive line ranges in 20 deliberately chosen modules. They cover second derivatives, population curvature, local likelihood structures, and kink or remainder calculations that could become unnecessary for a first-order proof of the public MLE result. Most interwoven first- and second-order bounds were left out. Some selected helpers have uses beyond that result. The sample omits global proofs, most reporting code and held-parameter modules from its denominator. It is enriched for expensive local proofs.

| Selected modules | Modules | All code | Candidate blocks | In repeated runs |
|---|---:|---:|---:|---:|
| Huber and two-piece normal and Student | 9 | 2,856 | 886 | 415 |
| Student regular, heavy and small-df charts | 3 | 1,928 | 506 | 161 |
| Slash, skew Student, skew normal, EMG, Burr, Lomax, discrete Weibull | 7 | 3,175 | 1,186 | 134 |
| Laplace | 1 | 890 | 394 | 0 |
| **Total** | **20** | **8,849** | **2,972** | **710** |

The 33.6% figure is **gross exposure in the selected modules**. The last column counts lines in a later module matching an earlier selected module in runs of at least six consecutive code lines after trimming indentation, comments and blanks. Runs stay inside marked blocks. Count each later line once in lexicographic module order. Matching text can elaborate against different local definitions. Conversely, the Laplace block illustrates a potentially replaceable argument with no exact copy. Neither measure is a count of provably redundant declarations.

Seventeen of the twenty modules have direct importers outside their group. Imports indicate possible downstream obligations. To establish actual removal one must check declaration uses, rework callers, and build dependents. For instance [StudentHeldSmallDf](../../lean/Asymptotics/Families/StudentHeldSmallDf.lean#L194) explicitly transports the mean Hessian. [LaplaceHeldScale](../../lean/Asymptotics/Families/LaplaceHeldScale.lean#L47) consumes the nonsmooth witness. The latter proof also benefits from concavity giving consistency, which a new proof would need to recover.

## The best matched pair

Huber and two-piece normal each have one free three-parameter setting and six held settings in the ledger. They both already prove

$$
 q_\theta(x)\le C e^{-a|x|},\qquad
 \|\nabla_\theta\log q_\theta(x)\|\le B(1+|x|)^2
$$

on a common small ball after shrinking, with $a>0$. See [Huber scores](../../lean/Asymptotics/Families/HuberLocal.lean#L331), [Huber density](../../lean/Asymptotics/Families/HuberLocal.lean#L360), [two-piece scores](../../lean/Asymptotics/Families/TwoPieceNormalLocal.lean#L291) and [two-piece density](../../lean/Asymptotics/Families/TwoPieceNormalBase.lean#L300).

The same deterministic proof works for both. Differentiate the positive square root on the ball. Its derivative norm is bounded by
$$
 \tfrac12 B\sqrt C(1+|x|)^2 e^{-a|x|/2}\in L^2(dx).
$$
The mean value bound gives the pointwise Lipschitz condition and subtracting the derivative at truth costs at most another copy of this envelope. Continuous score and density sections give continuity of the root derivative in norm by domination, hence strict differentiability by segment integration. This last step matters for Lean's flat-secant hypothesis. A held coordinate inclusion is an isometry and restricts the information to its principal submatrix.

| Current step | Huber | Two-piece normal | Proposed replacement |
|---|---:|---:|---|
| Local remainder or Hessian pieces | 32 | 42 | Shared square-root derivative bound |
| Expected Hessian and population quadratic work | 278 | 257 | Use the normalized root drift and intrinsic expansion |
| Assembly of the local likelihood witness | 43 | 43 | Shared parameter and held-coordinate theorem |
| **Gross** | **353** | **342** | **695 combined** |

Of the 342 two-piece normal candidate lines, **312** match the selected Huber blocks in six-line runs or longer (32 local, 237 expectation, 43 assembly). This is the strongest evidence for trying a cheaper shared proof first.

Keep the family-specific density identity, log derivative, envelopes, probability, score moments, rank, and exclusion of distant fits. The replacement uses [HuberExpectation](../../lean/Asymptotics/Families/HuberExpectation.lean#L50) and [TwoPieceNormalExpectation](../../lean/Asymptotics/Families/TwoPieceNormalExpectation.lean#L26). The consumer contracts are [Huber near and exact limits](../../lean/Asymptotics/Families/HuberLimit.lean#L57), [Huber held limits](../../lean/Asymptotics/Families/HuberHeld.lean#L22), [two-piece near and exact limits](../../lean/Asymptotics/Families/TwoPieceNormalLimit.lean#L90) and [two-piece held limits](../../lean/Asymptotics/Families/TwoPieceNormalHeld.lean#L22). The held proofs each obtain localLikelihood again. Changing only the free fit leaves that infrastructure live.

## What the missing shared theorem must do

[logChartLimit](../../lean/Asymptotics/Intrinsic/ChartLimit.lean) now returns the reported parameter law for one consistent chart with supplied whitened score, local VC and the log gap. It constructs the frame and transfers the limit in step 3 below. The matrix covariance identity, coordinate slices, and adapters to the existing family contracts remain open.

The [existing intrinsic endpoint](../../lean/Asymptotics/Intrinsic/RawKernel.lean#L333) returns a Gaussian limit for the scaled square-root chord in a Hilbert space. The [existing family endpoint](../../lean/Asymptotics/Basic/Model.lean#L64) requires positive definite information and convergence in reported coordinates with inverse-information covariance. A theorem preserving these contracts would take the family data above, a consistent fitted parameter, and the existing exact or near comparison, then return Efficient for every injective coordinate slice. It needs four reusable steps.

1. Restrict to a fixed small closed parameter ball. Consistency puts the estimate inside with high probability. Transfer the original sample log criterion and near comparison to [Compares](../../lean/Asymptotics/Intrinsic/Selection.lean#L42), including model membership and positive observations. On exceptional events use the true density. Check measurability of the scaled chord.
2. Use the derivative envelope to construct [RawOscillation](../../lean/Asymptotics/Intrinsic/RawOscillation.lean#L28), the finite-space [RawKernelCover](../../lean/Asymptotics/Intrinsic/RawKernel.lean#L147), and the local graph. Work with the normalized root directly. This avoids o-minimality and the newer written Hölder extension.
3. From score moments and positive information $I$, isometrically identify the whitened score space with the tangent image via $J=A I^{-1/2}$, where $A$ differentiates the doubled root. Supply the projection representatives and filling. Transfer the [linear expansion](../../lean/Asymptotics/Intrinsic/Selection.lean#L158) or the Gaussian limit back using $I^{-1}A^*$ and prove the required covariance identity.
4. Instantiate before and after coordinate restriction. Retain the original consistency and reported-information arguments. Check the near theorem as well as exact maximizers, and preserve any other public conclusions still in use.

## Where the old proofs win

* [Normal](../../lean/Asymptotics/LocScale/Normal.lean#L82) and [Weibull](../../lean/Asymptotics/LogLocScale/Weibull.lean#L33) use only 76 and 29 code lines in their specialization modules. Their shared infrastructure is already paid for.
* [Beta](../../lean/Asymptotics/ExpFamily/Families/Beta.lean) and [gamma](../../lean/Asymptotics/ExpFamily/Families/Gamma.lean) each have 116-line exponential-family specializations. They import the larger family files, which also supply [measurable beta fits](../../lean/Asymptotics/Families/Beta.lean#L712) and [measurable gamma fits](../../lean/Asymptotics/Families/Gamma.lean#L700). Those conclusions survive as separate obligations.
* [Convex likelihood](../../lean/Asymptotics/Convex/Gaussian.lean#L40) already yields consistency and linearity from maximization and concavity. [RegularDensity](../../lean/Asymptotics/Families/LocalDensity.lean#L38) already packages the information identity for smooth positive families. Its pointwise score derivative and continuous Hessian assumptions are precisely awkward at moving joins. Use those existing routes as controls.
* Treat moving supports, active constraints, exact selection, escape proofs, and the 32 unbounded settings separately. A linear-tangent Gaussian law does not settle those obligations.

## Original accounting and stop rule

Against today's tree, net saving equals code actually retired minus new shared proof code, family witnesses, adapters and compatibility code. For the matched pair the most optimistic budget within the marked ranges is 695 lines. If 200 lines must remain in use, only 495 are available for all new work to break even. The 200 is a scenario, not a measured dependency count.

Against the pre-Intrinsic tree, even retiring all 2,972 lines with zero replacement cost would leave **4,242 additional lines** after paying for all 7,214 Intrinsic lines. Charging only the 5,923 lines reachable from RawKernel still leaves 2,951 additional lines. Other uses of the theory may justify that investment. There is no measured whole-library reduction yet.

First compare a direct shared lemma for the two expected-Hessian proofs with the intrinsic approach on exactly the same endpoints. Require unchanged hypotheses and conclusions, successful dependent builds, an axiom check, and a source diff including shared costs. If a second family still needs bespoke Hilbert-space plumbing or both paths must stay live, stop migrating for line savings. Report conceptual reuse separately.

Run python3 lean_compression.py --check in this directory. Physical ranges are snapshot-specific. Reinspect them before regenerating after a source change.
