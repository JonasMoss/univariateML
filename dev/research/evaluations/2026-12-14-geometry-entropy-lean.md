# Metric entropy, empirical processes and experiments in Lean

14 December 2026. Source audit for intrinsic Hellinger geometry and uniform
inference. The repository pins [Lean 4.36.0](../../lean/lean-toolchain) and
[Mathlib fc4f59e5](../../lean/lake-manifest.json). External links fix the
revisions inspected online. No external code was imported, built or
axiom-audited in this review.

**First entropy target in Lean.** Transfer two-sided coordinate bounds to covering
numbers of small Hellinger balls with uniform constants, as in the
[testing argument](2026-12-14-geometry-testing.md). The metric primitives
exist on our pin. A general empirical-process port can wait.

## Metric primitives already available

* Mathlib's [covers](https://github.com/leanprover-community/mathlib4/blob/fc4f59e577feb1a4956671bc04ac18aaaf8cd842/Mathlib/Topology/MetricSpace/Cover.lean) use closed balls.
  [CoveringNumbers](https://github.com/leanprover-community/mathlib4/blob/fc4f59e577feb1a4956671bc04ac18aaaf8cd842/Mathlib/Topology/MetricSpace/CoveringNumbers.lean#L67-L81) provides
  `Metric.coveringNumber` with centers in the set, `externalCoveringNumber`
  with arbitrary centers and `packingNumber`, with values in `ℕ∞`. Use
  [the comparisons](https://github.com/leanprover-community/mathlib4/blob/fc4f59e577feb1a4956671bc04ac18aaaf8cd842/Mathlib/Topology/MetricSpace/CoveringNumbers.lean#L326-L355)
  $M(2\varepsilon)\le N_{\rm ext}(\varepsilon)\le N(\varepsilon)
  \le M(\varepsilon)$ and `IsCover.coveringNumber_le_encard`. The API
  works for pseudometric parameters, so aliases can be handled before
  passing to the identifiable quotient.
* [`Metric.HasCoveringExponent`](https://github.com/leanprover-community/mathlib4/blob/fc4f59e577feb1a4956671bc04ac18aaaf8cd842/Mathlib/Topology/MetricSpace/CoveringExponent.lean)
  bounds $N(\varepsilon,A)$ by $c\varepsilon^{-d}$ up to the diameter.
  A uniform bound on $N(\varepsilon,B(P,r))$ of order
  $(r/\varepsilon)^d$ needs the scale $r^d$ in that constant.
  Restricting an ambient cover to each ball loses this information.
  Use coordinate boxes with one center per occupied cell. Bound the
  diameter using **pairwise** estimates, including changes of exponent.
* Our [vendored chaining module](../../lean/Asymptotics/Vendor/KolmogorovChentsov.lean)
  includes `coveringNumber_closedEBall_le`, with bound
  $(1+2r/\varepsilon)^{\dim E}$. Its [extraction notes](../../lean/Asymptotics/Vendor/README.md)
  identify the pieces already ported. For matching lower bounds see
  [`coveringNumber_closedEBall_ge` upstream](https://github.com/RemyDegenne/brownian-motion/blob/8fd8dc52830cdd07cf9cc8eadd533e284425fa6f/BrownianMotion/Continuity/CoveringNumber.lean#L248-L262)
  ([Apache 2.0](https://github.com/RemyDegenne/brownian-motion/blob/8fd8dc52830cdd07cf9cc8eadd533e284425fa6f/LICENSE), [Lean 4.36.0-rc2](https://github.com/RemyDegenne/brownian-motion/blob/8fd8dc52830cdd07cf9cc8eadd533e284425fa6f/lean-toolchain)).
  This lower bound was omitted from the local extraction.

## Empirical-process tools and their limits

The [Euclidean chaining lemmas](../../lean/Asymptotics/Chaining/Equicontinuity.lean)
and [power increment bounds](../../lean/Asymptotics/Families/CuspChaining.lean)
cover difficult examples once appropriate moment controls are supplied.
For bounded continuous classes we already vendor
[`isPDonsker_of_hasPolyUniformLinfEntropy`](../../lean/PaperLib/Probability/EmpiricalProcess/DudleyUniformCLT.lean).
The [definition](../../lean/PaperLib/Probability/EmpiricalProcess/PolyLinfEntropy.lean)
requires a uniform bound and $\log N_\infty(\varepsilon)\le C\varepsilon^{-c}$
with $0\le c<2$ for the theorem. The exponent applies to **log**
covering numbers. The [upstream theorem](https://github.com/google-deepmind/formal-papers/blob/73c76b4ba5589d4214cc55baeacc7d3984d29c86/PaperLib/Probability/EmpiricalProcess/DudleyUniformCLT.lean#L752-L758)
has the same [Lean version](https://github.com/google-deepmind/formal-papers/blob/73c76b4ba5589d4214cc55baeacc7d3984d29c86/lean-toolchain) and [Mathlib pin](https://github.com/google-deepmind/formal-papers/blob/73c76b4ba5589d4214cc55baeacc7d3984d29c86/lake-manifest.json)
([Apache 2.0](https://github.com/google-deepmind/formal-papers/blob/73c76b4ba5589d4214cc55baeacc7d3984d29c86/LICENSE), [local audit](../../lean/Vendor/README.md)).
Hellinger covers control square roots in $L^2$. They give neither sup-norm
control nor pointwise brackets for the log likelihood, which may equal
$-\infty$ at moving support. Keep these obligations separate.

## External candidates to revisit

**Junwei Lu's AsymptoticStatistics.** The [license](https://github.com/junwei-lu/Lean-Asymptotic-Statistical-Theory/blob/8e7f22c88cc3280e898005b6445d94c581dd8b4d/LICENSE) at
`8e7f22c8` explicitly says Apache 2.0, resolving the earlier uncertainty
in the [November inventory](../../roadmap/2026-11-30-pointwise-asymptotics.md).
[Lean 4.29.1](https://github.com/junwei-lu/Lean-Asymptotic-Statistical-Theory/blob/8e7f22c88cc3280e898005b6445d94c581dd8b4d/lean-toolchain) and [Mathlib 5e932f97](https://github.com/junwei-lu/Lean-Asymptotic-Statistical-Theory/blob/8e7f22c88cc3280e898005b6445d94c581dd8b4d/lake-manifest.json)
require porting. Recheck imports, notices, statements and transitive
axioms on our pin before reuse.

* [DQM](https://github.com/junwei-lu/Lean-Asymptotic-Statistical-Theory/blob/8e7f22c88cc3280e898005b6445d94c581dd8b4d/AsymptoticStatistics/DQM/Defs.lean#L40-L53) uses the integrated squared residual of
  square-root densities. [`LAN_expansion`](https://github.com/junwei-lu/Lean-Asymptotic-Statistical-Theory/blob/8e7f22c88cc3280e898005b6445d94c581dd8b4d/AsymptoticStatistics/LocalAsymptoticNormality/LANExpansion.lean#L2467-L2497)
  takes a Euclidean DQM model and convergent local directions. Its real
  logarithm requires separate treatment of zero likelihoods for support
  problems. [Le Cam's third lemma](https://github.com/junwei-lu/Lean-Asymptotic-Statistical-Theory/blob/8e7f22c88cc3280e898005b6445d94c581dd8b4d/AsymptoticStatistics/ForMathlib/Contiguity.lean#L1199-L1217)
  in this version takes an exponential density ratio, joint weak convergence
  and tail conditions. Verify domination before using that statement.
* [Subsequence representation](https://github.com/junwei-lu/Lean-Asymptotic-Statistical-Theory/blob/8e7f22c88cc3280e898005b6445d94c581dd8b4d/AsymptoticStatistics/Experiment/LeCamRepresentation.lean#L1357-L1382)
  starts with joint convergence of statistic and score along a subsequence.
  [Gaussian representation](https://github.com/junwei-lu/Lean-Asymptotic-Statistical-Theory/blob/8e7f22c88cc3280e898005b6445d94c581dd8b4d/AsymptoticStatistics/LocalAsymptoticNormality/AsymptoticRepresentation.lean#L2497-L2516)
  assumes laws under every fixed local alternative.
  [Convolution](https://github.com/junwei-lu/Lean-Asymptotic-Statistical-Theory/blob/8e7f22c88cc3280e898005b6445d94c581dd8b4d/AsymptoticStatistics/Efficiency/HajekLeCamConvolution.lean#L122-L144)
  explicitly requires estimator regularity and positive definite information.
  None supplies convergence in Le Cam distance for a moving-endpoint experiment.
* The [bracketing definitions](https://github.com/junwei-lu/Lean-Asymptotic-Statistical-Theory/blob/8e7f22c88cc3280e898005b6445d94c581dd8b4d/AsymptoticStatistics/EmpiricalProcess/Bracketing.lean#L77-L105)
  are promising. The [advertised Donsker theorem](https://github.com/junwei-lu/Lean-Asymptotic-Statistical-Theory/blob/8e7f22c88cc3280e898005b6445d94c581dd8b4d/AsymptoticStatistics/EmpiricalProcess/DonskerBracketing.lean#L440-L464)
  additionally assumes `hJ_pos` and `hChainBound_outer`. The latter
  quantifies over **arbitrary** observation sequences. For a uniformly
  bounded class containing $f$ with $f(x)\ne Pf$, choose all observations
  equal to $x$. The [empirical process](https://github.com/junwei-lu/Lean-Asymptotic-Statistical-Theory/blob/8e7f22c88cc3280e898005b6445d94c581dd8b4d/AsymptoticStatistics/EmpiricalProcess/EmpiricalProcess.lean#L33-L35)
  then has [supremum](https://github.com/junwei-lu/Lean-Asymptotic-Statistical-Theory/blob/8e7f22c88cc3280e898005b6445d94c581dd8b4d/AsymptoticStatistics/EmpiricalProcess/FunctionClass.lean#L56-L58)
  at least $\sqrt n|f(x)-Pf|$, whereas at scale one a constant bounded
  envelope eventually kills the tail term and the assumed finite integral
  stays fixed. So this hypothesis fails even for simple bounded examples.
  Do not treat the theorem as a route from finite bracketing entropy alone.

**statopia/statlean4.** [Lean 4.28.0-rc1](https://github.com/statopia/statlean4/blob/dd2c4bbc72b7c643e62985d77c84755b31aec9f5/lean-toolchain),
[Mathlib 5352afcc](https://github.com/statopia/statlean4/blob/dd2c4bbc72b7c643e62985d77c84755b31aec9f5/lake-manifest.json). The
[chaining file](https://github.com/statopia/statlean4/blob/dd2c4bbc72b7c643e62985d77c84755b31aec9f5/Statlean/Mathlib/EmpiricalProcess/VWChaining.lean)
has an Apache header and imports a project-specific proof. A root
`LICENSE` lookup at this revision returned 404. Check licenses per
dependency before considering any copy. In the
[LAN file](https://github.com/statopia/statlean4/blob/dd2c4bbc72b7c643e62985d77c84755b31aec9f5/Statlean/Mathlib/Statistics/LAN.lean#L220-L265),
`HajekLeCamConclusion.ofLAN` merely stores supplied propositions.
It does not prove asymptotic normality.

For the first drifting-shape problem reuse our [row CLT](../../lean/Asymptotics/Uniform/CLT.lean)
and [`uniformOn_of_drifting`](../../lean/Asymptotics/Uniform/Coverage.lean).
The latter needs the same limiting coverage along every convergent sequence
in a compact set. A lower coverage guarantee alone requires a corresponding
one-sided argument. The substantive work is proving the triangular-array
limits and controlling the transition, including sequences outside bounded
transition windows.
