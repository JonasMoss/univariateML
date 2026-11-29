# Lean certificate for the bimodal binomial size profile

TASK-594 · 29 November 2026

For one zero and 177 copies of 100, the all-free binomial profile has strict local maxima at 100 and 103. The unique joint maximizer is \((103,8850/9167)\). Adding one more copy of 100 gives strict local maxima at 100 and 102, with the unique joint maximizer at \((100,178/179)\). In both samples the increments change sign twice. The neighbor rule accepts the lower of the two peaks in each sample. [Lean module](../../lean/UnivariateML/Family/BP1BinomialPeaks.lean) · [Atlas fragment](../existence-atlas/lean-map.d/lean-binom-peaks.csv)

The proof uses `BinomialSize.profile`, the total profiled binomial log likelihood, and `BinomialSize.parameterDomain`, which includes both probability endpoints. The sample `sample k` is a `Fin (k + 1) → ℕ` function with first value 0 and every other value 100. The feasible sizes are exactly \(N \ge 100\). The mean and divisor-\(n\) variance are \((8850/89,442500/7921)\) and \((17800/179,1780000/32041)\), respectively. [Profile definitions](../../lean/UnivariateML/Family/BinomialSize.lean) · [Original counterexamples](2026-11-29-binom-unimodal-report.md)

## Exact comparisons and the infinite tail

Write \(n=k+1\), \(S=100k\), \(B_N=nN\), \(F_N=B_N-S\), and \(\mu=S/n\). The module expresses the profile as
\[
\ell(N)=S\log S+\log\left(\binom{N}{100}^{k} F_N^{F_N}/B_N^{B_N}\right).
\]
The term \(S\log S\) cancels from each comparison. The binomial coefficient is evaluated by dividing the falling factorial by \(100!\) before exponentiation. The proof uses positivity, strict monotonicity of the logarithm, and cross-multiplication to transport exact natural-number comparisons to the real profile. There are 26 comparisons per sample, one for each adjacent pair from 100 through 125 and one between the two peaks. Every strict sign is checked by `decide +kernel`.

For the tail, write \(t=1/N\) and \(M_d=\sum_{j=0}^{99}j^d\). The derivative of the inverse-size profile is
\[
n\frac{-\log(1-\mu t)-\mu t}{t^2}-k\sum_{j=0}^{99}\frac{j}{1-jt}.
\]
For \(0<t\le1/T\), the first \(K\) terms of the logarithm series give a lower bound. Expanding the grid reciprocals through the same \(K\) terms and using \(j\le99\) bounds their geometric remainders. With \(c_i=n\mu^{i+2}/(i+2)-kM_{i+1}\), the resulting uniform lower bound is
\[
c_0-\sum_{i=1}^{K-1}\frac{\max(0,-c_i)}{T^i}
   -\frac{kM_{K+1}}{T^K(1-99/T)}.
\]
Lean proves this expression strictly positive as a rational for \(K=24\) and \(T=125\) for both samples. Thus the size profiles strictly decrease from 125 onward. This uses the same reciprocal expansion as the earlier \(H(z)\) bound, with additional terms to shorten the integer comparison range. [Earlier signed-tail bound](2026-11-29-binom-unimodal-report.md#profile-identities-and-certified-search-bounds)

The underdispersed branch of `MC2Binomial.all_free_finite_comparison` identifies all joint maximizing pairs with the image of the argmax on a finite, nonempty set of sizes below its Poisson-witness cutoff. The integer comparisons and tail prove strict dominance of the proposed size over every other feasible size. Comparing any winner supplied by the finite scan with this size at its profiled probability forces the winning pair to have the proposed size. This also proves the singleton is attained. The formal argument applies to the cutoff supplied by the theorem. [Finite comparison](../../lean/UnivariateML/Family/MC2Binomial.lean) · [Fitter certificate](2026-11-29-binom-scan-report.md#tail-cutoff)

## Arithmetic and build measurements

The operand sizes below come from a Lean diagnostic that evaluated the same falling-factorial formula over the 52 comparison pairs. The rational sizes are the decimal lengths of the reduced numerator and denominator of the respective tail bound.

| Copies of 100 | Largest cross-product, bits | Largest cross-product, decimal digits | Tail bound numerator / denominator digits |
|---:|---:|---:|---:|
| 177 | 389,143 | 117,144 | 105 / 102 |
| 178 | 391,539 | 117,865 | 112 / 109 |

All Lean runs used the workstation and one Lean thread under `/tmp/umvl-cpu/run` and `nice -n 10`.

| Run | Wall time | Peak RSS | Result |
|---|---:|---:|---|
| `lake env lean UnivariateML/Family/BP1BinomialPeaks.lean` | 3.31 s | 1,565,600 KiB | Passed |
| Final `lake build`, with temporary import | 12.14 s | 1,510,772 KiB | Passed, 9,298 jobs. BP1 module build took 2.9 s. |
| Prerequisite cold `lake build` | 6,306.17 s | 9,697,696 KiB | Passed, 9,296 jobs. The worktree initially lacked the project’s compiled modules. |

The temporary import was removed after the final build. A separate `#print axioms` check of all ten public theorems reported `propext`, `Classical.choice`, and `Quot.sound`.

## Scope and open questions

All four targets, including the second sample, are proved. Exact Lean values for the earlier Poisson cutoffs 33,733 and 32,278 would require certified enclosures for the endpoint-to-Poisson gaps. The existence of a sample with two strict interior peaks or three strict peaks, and the possibility of separated global ties, remain open here. [Prior literature context](2026-11-29-prior-findings-report.md#1-unknown-size-binomial) · [Earlier experiments and open questions](2026-11-29-binom-unimodal-report.md)

## Public theorems

All statements below are from namespace `UnivariateML.BP1BinomialPeaks`. The predicate `TwoSignChanges` requires three ordered feasible increments with alternating strict signs. The set `neighborSizes` consists of feasible sizes whose profile value weakly dominates each feasible immediate neighbor.

### `underdispersed_samples`

Both samples have positive variance strictly below their empirical mean.

```lean
theorem underdispersed_samples :
    (0 < variance (sample 177) ∧ variance (sample 177) < mean (sample 177)) ∧
    (0 < variance (sample 178) ∧ variance (sample 178) < mean (sample 178))
```

### `peaks_177`

Size 100 is a strict endpoint peak. Size 103 is a strict interior peak and is higher.

```lean
theorem peaks_177 :
    profile (sample 177) 101 < profile (sample 177) 100 ∧
    profile (sample 177) 101 < profile (sample 177) 102 ∧
    profile (sample 177) 102 < profile (sample 177) 103 ∧
    profile (sample 177) 104 < profile (sample 177) 103 ∧
    profile (sample 177) 100 < profile (sample 177) 103
```

### `peaks_178`

Size 100 is a strict endpoint peak and is higher than the strict interior peak at 102.

```lean
theorem peaks_178 :
    profile (sample 178) 101 < profile (sample 178) 100 ∧
    profile (sample 178) 101 < profile (sample 178) 102 ∧
    profile (sample 178) 103 < profile (sample 178) 102 ∧
    profile (sample 178) 102 < profile (sample 178) 100
```

### `decreasing_tails`

Both profiles strictly decrease on the integer ray starting at size 125.

```lean
theorem decreasing_tails :
    StrictAntiOn (profile (sample 177)) (Set.Ici 125) ∧
    StrictAntiOn (profile (sample 178)) (Set.Ici 125)
```

### `decreasing_after_peaks`

The first profile strictly decreases from 103 and the second strictly decreases from 102.

```lean
theorem decreasing_after_peaks :
    StrictAntiOn (profile (sample 177)) (Set.Ici 103) ∧
    StrictAntiOn (profile (sample 178)) (Set.Ici 102)
```

### `joint_maximizers_177`

The sample with 177 copies has the unique joint maximizer (103, 8850/9167), with probability equal to the empirical mean divided by 103.

```lean
theorem joint_maximizers_177 :
    {q ∈ parameterDomain | IsMaxOn
      (fun q ↦ Discrete.Binomial.sampleLikelihood (sample 177) q.1 q.2) parameterDomain q} =
      {((103 : ℕ), (8850 / 9167 : ℝ))}
```

### `joint_maximizers_178`

The sample with 178 copies has the unique joint maximizer (100, 178/179).

```lean
theorem joint_maximizers_178 :
    {q ∈ parameterDomain | IsMaxOn
      (fun q ↦ Discrete.Binomial.sampleLikelihood (sample 178) q.1 q.2) parameterDomain q} =
      {((100 : ℕ), (178 / 179 : ℝ))}
```

### `not_at_most_one_sign_change`

Among strictly underdispersed samples, three ordered increments can have alternating signs. The proof uses sizes 100, 101 and 103 on the first sample.

```lean
theorem not_at_most_one_sign_change :
    ¬ (∀ (n : ℕ) (x : Fin n → ℕ), 0 < variance x → variance x < mean x →
      ¬ TwoSignChanges x)
```

### `losing_peaks_pass_neighbor_rule`

The neighbor test accepts size 100 on the first sample and size 102 on the second sample.

```lean
theorem losing_peaks_pass_neighbor_rule :
    100 ∈ neighborSizes (sample 177) ∧ 102 ∈ neighborSizes (sample 178)
```

### `not_neighbor_rule_argmax`

The neighbor rule can return a strict local peak below the maximum. Size 100 passes the rule on the first sample and loses to 103.

```lean
theorem not_neighbor_rule_argmax :
    ¬ (∀ (n : ℕ) (x : Fin n → ℕ), 0 < variance x → variance x < mean x →
      neighborSizes x = {N ∈ feasible x | IsMaxOn (profile x) (feasible x) N})
```
