# Binomial size-profile peak theorem in Lean

TASK-600 · 30 November 2026 · base `9af37824`

Lean proves that the all-free binomial size profile of a nonconstant underdispersed sample has at most two strict local maxima on the feasible integer grid. It also proves at most two contiguous runs of global maximizing sizes and at most one interior strict peak when the sample maximum is at most the mean plus one.

## Connection to the reviewed proof

The sample is `x : Fin n → ℕ`. The definitions of mean and variance are from `BinomialSize` and use the divisor \(n\). The profile is `BinomialSize.profile`, the existing total log likelihood at the profiled probability \(\mu/N\). Its stable inverse-size expression includes the sample factorial terms. Positive variance gives \(\mu<m\), so the real transform represents the total increment even at \(N=m\). The exact neighbor characterization counts \(m\) as a strict peak precisely when its forward increment is negative. [Existing profile](../../lean/UnivariateML/Family/BinomialSize.lean#L260) · [Exact two-peak witness](../../lean/UnivariateML/Family/BP1BinomialPeaks.lean)

The extension is \(T(z)=\int K(y)/(z+1-y)\,dy\) on \(z>\max(m-1,\mu)\). The proof integrates indicator functions and affine ramps to reduce \(T\) to the adjacent-size logarithm expression of the fast-certificate report. The same decomposition gives zero mass and first moment \((v-\mu)/2\). The sign proof splits the final unit interval at the integer \(\lfloor\mu\rfloor+1\) and clips the two affine crossing locations to their pieces. A list of sign separators encodes the signs almost everywhere by making the product of the kernel and the corresponding linear factors one-signed, up to an overall sign. Repeated separators cover empty pieces. At \(m=\mu+1\) only two separators are needed. [Written theorem, Section 1](2026-11-29-binom-peaks-theory-report.md#1-uniform-bound-on-peaks) · [Independent review](2026-11-29-binom-peaks-review-report.md#section-1-root-and-peak-bounds) · [Adjacent-size logarithm formula](2026-11-29-binom-fastcert-report.md#1-representation-and-expansions)

The reusable variation bound uses the Stieltjes transform \(S_f(c)=\int f(y)/(c-y)\,dy\) on the ray beyond the support. For a separator \(p\) and a root \(c_0\), the density \(h(y)=(y-p)f(y)/(c_0-y)\) has one fewer separator and satisfies
\[
(c_0-c)S_h(c)=(c-p)S_f(c)-(c_0-p)S_f(c_0).
\]
It therefore retains every other root. For zero total mass, \(h(y)=(y-p)f(y)\) gives \(S_h(c)=(c-p)S_f(c)\) and retains all the roots. Underdispersion and the first moment ensure that the binomial kernel is nonzero on a set of positive measure. Each adjacent pair in an alternating subsequence gives a root in the open interval between the two grid points. Three strict integer peaks or three maximizing runs would require four distinct roots. The run argument uses the existing finiteness theorem for the set of maximizing sizes to obtain the final departure. [Finite maximizing set](../../lean/UnivariateML/Family/BinomialSize.lean#L216)

## Lean verification

The following commands ran on the workstation, with one Lean thread per command and the prescribed CPU slot lock and nice level. The final integrated build included temporary public imports of the four modules. The import lines were removed afterwards.

| Run | Wall time | Peak RSS | Result |
|---|---:|---:|---|
| `lake env lean UnivariateML/Family/BP2Representation.lean` | 21.51 s | 1,952,872 KiB | Passed |
| `lake env lean UnivariateML/Family/BP2Signs.lean` | 14.82 s | 1,938,276 KiB | Passed |
| `lake env lean UnivariateML/Family/BP2Stieltjes.lean` | 13.92 s | 1,865,356 KiB | Passed |
| `lake env lean UnivariateML/Family/BP2BinomialPeaks.lean` | 28.72 s | 1,872,184 KiB | Passed |
| Final `lake build` | 107.92 s | 1,659,920 KiB | Passed, 9,306 jobs |
| Prerequisite cold `lake build` | 8,682.17 s | 8,944,488 KiB | Passed, 9,298 jobs |

The 24 public theorems are recorded in the new atlas fragment, with coverage left blank. [Atlas fragment](../existence-atlas/lean-map.d/lean-binom-twopeaks.csv)

## Scope and open entries

All numbered targets, including both optional integer consequences, are proved at the stated sample scope. The real zero bound is for distinct zeros of the forward difference. The multiplicity and continuous-score assertions of the broader written theorem are open in Lean here.

- **Multiplicity.** An extension would need zero-order bookkeeping for the reweighting identity, including the order lost at \(c=c_0\), and regularity of the transform to define the orders.
- **Continuous score.** Its bound would need a representation of the derivative of the real profile and a variation argument for its kernel. The forward-difference representation suffices for the integer claims.

The statements below use the namespace and implicit sample-length binders of their source modules.

## Profile representation and kernel moments

### `UnivariateML.BP2.le_maxCount`

Every observation is bounded above by the sample maximum.

```lean
theorem le_maxCount (x : Fin n → ℕ) (i : Fin n) : x i ≤ maxCount x
```

### `UnivariateML.BP2.feasible_eq`

The feasible sizes are exactly the integers at or above the sample maximum.

```lean
theorem feasible_eq (x : Fin n → ℕ) : feasible x = Ici (maxCount x)
```

### `UnivariateML.BP2.mean_nonneg`

The empirical mean of natural-number observations is nonnegative.

```lean
theorem mean_nonneg (x : Fin n → ℕ) : 0 ≤ mean x
```

### `UnivariateML.BP2.mean_lt_maxCount`

Positive empirical variance puts the mean strictly below the maximum.

```lean
theorem mean_lt_maxCount (x : Fin n → ℕ) (hn : 0 < n) (hv : 0 < variance x) :
    mean x < maxCount x
```

### `UnivariateML.BP2.kernel_formula`

At nonnegative arguments the kernel is the empirical survival function plus the uniform survival correction in the written theorem.

```lean
theorem kernel_formula (x : Fin n → ℕ) {y : ℝ} (hy : 0 ≤ y) :
    kernel x y = survival x y + max 0 (1 - y) - min 1 (max 0 (mean x + 1 - y))
```

### `UnivariateML.BP2.kernel_eq_zero_off`

The kernel vanishes outside the interval from zero to the larger of the maximum and the mean plus one.

```lean
theorem kernel_eq_zero_off (x : Fin n → ℕ) {y : ℝ} (hy : y ∉ Icc 0 (upper x)) :
    kernel x y = 0
```

### `UnivariateML.BP2.integrable_kernel`

The kernel is Lebesgue integrable.

```lean
theorem integrable_kernel (x : Fin n → ℕ) : Integrable (kernel x)
```

### `UnivariateML.BP2.integral_kernel`

The kernel has zero total mass.

```lean
theorem integral_kernel (x : Fin n → ℕ) : (∫ y, kernel x y) = 0
```

### `UnivariateML.BP2.first_moment_kernel`

The first moment is half the variance minus the mean, with the subtraction performed before dividing by two.

```lean
theorem first_moment_kernel (x : Fin n → ℕ) (hn : 0 < n) :
    (∫ y, y * kernel x y) = (variance x - mean x) / 2
```

### `UnivariateML.BP2.continuousOn_transform`

The real forward-difference extension is continuous on its open domain.

```lean
theorem continuousOn_transform (x : Fin n → ℕ) :
    ContinuousOn (transform x) (Ioi (upper x - 1))
```

### `UnivariateML.BP2.increment_eq_transform`

At a feasible integer size strictly above the mean, the total forward difference is the sample size times the transform.

```lean
theorem increment_eq_transform (x : Fin n → ℕ) {N : ℕ} (hn : 0 < n)
    (hμ : mean x < N) (hx : N ∈ feasible x) :
    increment x N = (n : ℝ) * transform x N
```

## Kernel sign separators

### `UnivariateML.BP2.kernel_four_separators`

For every nonempty sample the kernel has at most four essential sign changes.

```lean
theorem kernel_four_separators (x : Fin n → ℕ) (hn : 0 < n) :
    ∃ s : List ℝ, s.length ≤ 4 ∧ Stieltjes.SignSeparated (kernel x) 0 (upper x) s
```

### `UnivariateML.BP2.kernel_three_separators`

If the maximum is strictly below the mean plus one, the kernel has at most three essential sign changes.

```lean
theorem kernel_three_separators (x : Fin n → ℕ) (hn : 0 < n)
    (hm : (maxCount x : ℝ) < mean x + 1) :
    ∃ s : List ℝ, s.length ≤ 3 ∧ Stieltjes.SignSeparated (kernel x) 0 (upper x) s
```

### `UnivariateML.BP2.kernel_two_separators`

If the maximum equals the mean plus one, the kernel has at most two essential sign changes.

```lean
theorem kernel_two_separators (x : Fin n → ℕ) (hn : 0 < n)
    (hm : (maxCount x : ℝ) = mean x + 1) :
    ∃ s : List ℝ, s.length ≤ 2 ∧ Stieltjes.SignSeparated (kernel x) 0 (upper x) s
```

## General variation bound

### `UnivariateML.BP2.Stieltjes.encard_zeros_le`

The number of distinct Stieltjes zeros above the support is at most the number of sign separators.

```lean
theorem encard_zeros_le {a b : ℝ} {f : ℝ → ℝ} {s : List ℝ}
    (hf : IntegrableOn f (Icc a b)) (h0 : ¬ f =ᵐ[volume.restrict (Icc a b)] 0)
    (hs : SignSeparated f a b s) :
    (zeros f a b).encard ≤ (s.length : ℕ∞)
```

### `UnivariateML.BP2.Stieltjes.encard_zeros_le_of_integral_eq_zero`

For a nonzero density of zero mass the upper bound saves one distinct zero.

```lean
theorem encard_zeros_le_of_integral_eq_zero {a b : ℝ} {f : ℝ → ℝ} {s : List ℝ}
    (hf : IntegrableOn f (Icc a b)) (h0 : ¬ f =ᵐ[volume.restrict (Icc a b)] 0)
    (hs : SignSeparated f a b s) (hm : (∫ y in Icc a b, f y) = 0) :
    (zeros f a b).encard ≤ ((s.length - 1 : ℕ) : ℕ∞)
```

## Real zeros and integer peaks

### `UnivariateML.BP2.transform_zeros_le_three`

Underdispersion gives at most three distinct real zeros of the forward-difference extension.

```lean
theorem transform_zeros_le_three (x : Fin n → ℕ) (hn : 0 < n)
    (hv : variance x < mean x) : (transformZeros x).encard ≤ 3
```

### `UnivariateML.BP2.transform_zeros_near_mean`

With the maximum at most the mean plus one there are at most two distinct real zeros. At equality there is at most one.

```lean
theorem transform_zeros_near_mean (x : Fin n → ℕ) (hn : 0 < n)
    (hv : variance x < mean x) :
    ((maxCount x : ℝ) ≤ mean x + 1 → (transformZeros x).encard ≤ 2) ∧
      ((maxCount x : ℝ) = mean x + 1 → (transformZeros x).encard ≤ 1)
```

### `UnivariateML.BP2.increment_at_feasible`

When the mean lies below the sample maximum, the transform represents every feasible grid increment, including the endpoint increment.

```lean
theorem increment_at_feasible (hn : 0 < n) (hv : mean x < maxCount x) {N : ℕ}
    (hN : maxCount x ≤ N) : increment x N = (n : ℝ) * transform x N
```

### `UnivariateML.BP2.increment_at_most_three_sign_changes`

There is no subsequence of five feasible increments with alternating strict signs.

```lean
theorem increment_at_most_three_sign_changes (x : Fin n → ℕ) (hn : 0 < n)
    (hv : 0 < variance x) (hu : variance x < mean x) :
    ¬ HasSignChanges (increment x) (maxCount x) 4
```

### `UnivariateML.BP2.mem_strictPeaks_iff`

Membership means beating every feasible immediate neighbor, including the one-neighbor comparison at the endpoint.

```lean
theorem mem_strictPeaks_iff (x : Fin n → ℕ) (N : ℕ) :
    N ∈ strictPeaks x ↔
      N ∈ feasible x ∧ ∀ M ∈ feasible x, (M + 1 = N ∨ N + 1 = M) →
        profile x M < profile x N
```

### `UnivariateML.BP2.strict_peaks_le_two`

A nonempty sample with positive variance below its mean has at most two strict local maxima on the feasible size grid.

```lean
theorem strict_peaks_le_two (x : Fin n → ℕ) (hn : 0 < n)
    (hv : 0 < variance x) (hu : variance x < mean x) :
    (strictPeaks x).encard ≤ 2
```

### `UnivariateML.BP2.interior_strict_peaks_le_one`

When the maximum is at most the mean plus one, at most one strict peak can be interior.

```lean
theorem interior_strict_peaks_le_one (x : Fin n → ℕ) (hn : 0 < n)
    (hv : 0 < variance x) (hu : variance x < mean x)
    (hm : (maxCount x : ℝ) ≤ mean x + 1) :
    ({N ∈ strictPeaks x | maxCount x < N} : Set ℕ).encard ≤ 1
```

### `UnivariateML.BP2.maximizing_runs_le_two`

The global maximizing integers form at most two contiguous runs.

```lean
theorem maximizing_runs_le_two (x : Fin n → ℕ) (hn : 0 < n)
    (hv : 0 < variance x) (hu : variance x < mean x) :
    (maximizingRunStarts x).encard ≤ 2
```
