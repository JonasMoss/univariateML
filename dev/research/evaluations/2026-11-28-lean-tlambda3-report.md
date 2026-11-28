# TASK-541. Tukey lambda third pass

Lean checked a joined theorem for each of the seven atlas targets. The scope is the positive product likelihood on the ordinary quantile graph, with the R7a support convention. The held-location fitted shapes range over `(-∞, 1]`, the all-free fitted shapes range over `[-1, 1]`, and held shape may be any finite real number. The all-free failure theorem also covers divergence on the unrestricted shape domain for every nonempty sample. [Atlas rows](../existence-atlas/lean-map.d/lean-tlambda3.csv)

## Proof effort and scope

| Held | Claim | Lean result and proof effort |
|---|---|---|
| `mu` | Criterion | **Checked.** A tie at the held location gives a divergent path. Without ties, the joint negative-infinite-shape bound controls every scale. A two-interval mean-value estimate controls small scale on bounded shape intervals, including the logistic seam. The positive superlevel is localized and maximized on a lift carrying both probabilities and density weights. At shape one, the supported uniform weights dominate the limiting weights, including at several simultaneous contacts. |
| `mu` | Failure | **Checked.** A power bound derived from the quantile derivative controls finite negative limits with positive exponent and the vicinity of shape zero. Positive limiting shapes use the support constraint. All-centered samples diverge, and a nonpositive finite negative exponent gives an infinite joint envelope. At equality the path approaches from more negative shapes. At negative-infinite shape with vanishing scale, a tie gives divergence and no tie gives a uniform zero envelope. Large scale and negative-infinite shape with scale bounded below give zero. |
| `lambda+mu` | Uniqueness | **Checked.** The theorem identifies the whole positive maximizing scale set as a singleton whenever it is nonempty. Below shape one, the folded quantile score factors into monotone terms in the probability ratio. This gives strict ordering of the total log-scale score at distinct positive maxima. At and above one, a folded probability formula gives strict decrease in scale on closed support and identifies the tight scale, including both uniform members and zero residuals. |
| `lambda` | Criterion | **Checked.** The positive-shape support bound and the logistic tail bound give compact maximization on positive-range samples. Constants diverge at their level. At negative shape, the sign of each exponent governs the corresponding collapse. The critical proof uses the shifted tail denominator for small location drift and a strict radial loss for larger drift. These estimates isolate a rectangle on which the maximum decides the critical comparison, including equality. |
| `lambda` | Failure | **Checked.** The classification allows simultaneous drift in both nuisance coordinates. Every positive-exponent location, including an unobserved point, has zero collapse envelope. A negative exponent supplies an infinite centered path. At criticality the fixed-shape collar gives the upper bound, and the centered trace attains it in the limit. The logistic and positive-shape arms cover constant and nonconstant samples. The outer bounds are uniform in the other nuisance coordinate. |
| all free | Criterion | **Checked.** The majority path and the strict sub-half compactness proof cover the strict cases. In the half case the normalized tail coefficient controls small location drift near the lower shape endpoint with a logarithmic inequality in the shape. Larger drift loses a uniform fraction of the modal weight. Finite subcovers in shape and location combine the strict collar, the away-from-floor power bounds and the sub-half neighborhoods. The resulting rectangle contains every finite fit at or above the largest half-atom height. A maximum exists on the rectangle and the comparison uses a weak inequality, so a finite tie counts as attainment. |
| all free | Failure | **Checked.** The outer bounds are uniform over fitted shapes. At zero scale the theorem gives the zero, divergence and exact-half cases. In the half case, the joint sequential upper bound applies with location, scale and shape drifting together. The scale power is at most one near the critical face, and the remaining coefficient converges to the centered height. All other finite limiting shapes give zero. A separate path establishes unrestricted divergence. |

The graph stores the observation probabilities as coordinates. Strictly exterior observations have no feasible graph point. A positive likelihood on the graph thus uses the same contacts as the written proof. The critical height is written as a product whose center factor is `weight (-1) (1/2)` in the all-free case. This factor equals `1/8`.

The Lean all-free cutoff uses a logarithmic tail-coefficient inequality and finite subcovers. The written proof gives a range and spacing formula using a shape-score bound. The Lean comparison names the full rectangle and proves the strict bound on its complement. For the outer and sub-half estimates the Lean proof uses the sufficient bound `|Q|² * weight ≤ 256`. No mathematical discrepancy was found in the atlas claims or in the two written sources. [Held-mask proof](2026-11-27-tlambda-atlas-math-report.md) · [All-free proof](2026-11-27-crit-open-math-report.md#tlambda-held-all-free) · [Written cutoff](2026-11-25-tl-math-report.md#compact-comparison-and-examples)

## Verification

- The workstation baseline at `8837cf9b` built with **8,870 jobs**. The final workstation `lake build` with all five TL3 imports passed with **8,880 jobs**. The checks used the one-slot wrapper, `nice -n 10` and `LEAN_NUM_THREADS=1`. Lean emitted linter warnings.
- All five temporary imports were removed, and `git diff --exit-code dev/lean/UnivariateML.lean` passed.
- The atlas checker passed. The fragment has **16 family theorem rows** with empty coverage cells for independent grading. The generic theorem has no map row.
- The TL3 files contain no proof placeholders or new axioms.

## Public Lean declarations

The two attainment predicates used in the declarations below are positive graph-likelihood maxima at held shape and on the fitted all-free interval, respectively.

### `UnivariateML.TL3HeldMu.held_mu_criterion`

With location held, a positive fitted maximum exists exactly when every residual is nonzero. It addresses the criterion claim for `mu`. [Lean declaration](../../lean/UnivariateML/Family/TL3HeldMu.lean#L590)

```lean
theorem held_mu_criterion {n : ℕ} (x : Fin n → ℝ) (m : ℝ) (hn : 0 < n) :
    (∃ l ≤ 1, ∃ s > 0, ∃ p : Fin n → ℝ, (m,p) ∈ graph x l s ∧
      0 < graphLikelihood l s (m,p) ∧
      ∀ a ≤ 1, ∀ t > 0, ∀ q : Fin n → ℝ, (m,q) ∈ graph x a t →
        graphLikelihood a t (m,q) ≤ graphLikelihood l s (m,p)) ↔
    ∀ j, x j ≠ m
```

### `UnivariateML.TL3HeldMu.held_mu_failure`

The joint finite-shape and negative-infinite-shape zero-scale envelopes are zero or infinite with the stated tie conditions, and all outer escapes vanish. It addresses the failure claim for `mu`. [Lean declaration](../../lean/UnivariateML/Family/TL3HeldMu.lean#L1015)

```lean
theorem held_mu_failure {n : ℕ} (x : Fin n → ℝ) (m : ℝ) (hn : 0 < n) :
    (∀ c > 0, ∃ S > 0, ∀ s > S, ∀ l ≤ 1, ∀ p : Fin n → ℝ,
      (m,p) ∈ graph x l s → graphLikelihood l s (m,p) < c) ∧
    (∀ d > 0, ∀ c > 0, ∃ A > 0, ∀ a > A, ∀ s ≥ d, ∀ p : Fin n → ℝ,
      (m,p) ∈ graph x (-a) s → graphLikelihood (-a) s (m,p) < c) ∧
    (∀ l₀ ≤ 1,
      let divergent := if l₀ < 0 then ((n : ℝ)-TLCollapse.multiplicity x m)/(-l₀)-TLCollapse.multiplicity x m ≤ 0
        else ∀ j, x j = m
      (divergent →
        ∀ B : ℝ, ∀ δ > 0, ∃ l ≤ 1, |l-l₀| < δ ∧ ∃ s ∈ Ioo (0 : ℝ) δ,
          ∃ p : Fin n → ℝ, (m,p) ∈ graph x l s ∧ B < graphLikelihood l s (m,p)) ∧
      (¬ divergent →
        ∀ c > 0, ∃ δ > 0, ∀ l ≤ 1, |l-l₀| < δ → ∀ s ∈ Ioo (0 : ℝ) δ,
          ∀ p : Fin n → ℝ, (m,p) ∈ graph x l s → graphLikelihood l s (m,p) < c)) ∧
    (if ∃ i, x i = m then
      ∀ A B : ℝ, ∀ δ > 0, ∃ a > A, 0 < a ∧ ∃ s ∈ Ioo (0 : ℝ) δ,
        ∃ p : Fin n → ℝ, (m,p) ∈ graph x (-a) s ∧ B < graphLikelihood (-a) s (m,p)
    else
      ∀ c > 0, ∃ A : ℝ, ∀ a > A, ∀ s > 0, ∀ p : Fin n → ℝ,
        (m,p) ∈ graph x (-a) s → graphLikelihood (-a) s (m,p) < c)
```

### `UnivariateML.TL3HeldScaleUnique.held_lambda_mu_unique`

Whenever a positive held-location, held-shape scale fit exists, the whole maximizing scale set is a singleton. It addresses the uniqueness claim for `lambda+mu`. [Lean declaration](../../lean/UnivariateML/Family/TL3HeldScaleUnique.lean#L576)

```lean
theorem held_lambda_mu_unique {n : ℕ} (x : Fin n → ℝ) (m l : ℝ) (hn : 0 < n) :
    let M : Set ℝ := {s | 0 < s ∧ ∃ p : Fin n → ℝ, (m,p) ∈ graph x l s ∧
      0 < graphLikelihood l s (m,p) ∧
      ∀ t > 0, ∀ q : Fin n → ℝ, (m,q) ∈ graph x l t →
        graphLikelihood l t (m,q) ≤ graphLikelihood l s (m,p)}
    M.Nonempty → ∃ s, M = {s}
```

### `UnivariateML.TL3HeldLambda.held_lambda_criterion`

At fixed shape, positive attainment is classified by range or exponent signs and the exact critical compact comparison. It addresses the criterion claim for `lambda`. [Lean declaration](../../lean/UnivariateML/Family/TL3HeldLambda.lean#L1066)

```lean
theorem held_lambda_criterion {n : ℕ} (x : Fin n → ℝ) (i : Fin n) (l : ℝ) :
    (0 ≤ l → (HeldShapeAttains x l ↔ ∃ j, x j ≠ x i)) ∧
    (l < 0 →
      let e (j : Fin n) := ((n : ℝ)-TLCollapse.multiplicity x (x j))/(-l)-TLCollapse.multiplicity x (x j)
      let B (j : Fin n) := ∏ k, if x k = x j then weight l (1/2)
        else 1/((-l)*|x k-x j|)^(((-l)+1)/(-l))
      ((∃ j, e j < 0) → ¬ HeldShapeAttains x l) ∧
      ((∀ j, 0 < e j) → HeldShapeAttains x l) ∧
      ((∀ j, 0 ≤ e j) → (∃ j, e j = 0) →
        ∃ j, e j = 0 ∧ (∀ k, e k = 0 → B k ≤ B j) ∧
        ∃ δ > 0, ∃ S, ∃ M, ∃ v ∈ Icc (-M) M ×ˢ Icc δ S,
          ∃ p : Fin n → ℝ, (v.1,p) ∈ graph x l v.2 ∧
          (∀ w ∈ Icc (-M) M ×ˢ Icc δ S, ∀ q : Fin n → ℝ, (w.1,q) ∈ graph x l w.2 →
            graphLikelihood l w.2 (w.1,q) ≤ graphLikelihood l v.2 (v.1,p)) ∧
          (∀ w : ℝ × ℝ, 0 < w.2 → w ∉ Icc (-M) M ×ˢ Icc δ S →
            ∀ q : Fin n → ℝ, (w.1,q) ∈ graph x l w.2 → graphLikelihood l w.2 (w.1,q) < B j) ∧
          (HeldShapeAttains x l ↔ B j ≤ graphLikelihood l v.2 (v.1,p))))
```

### `UnivariateML.TL3HeldLambda.held_lambda_failure`

The simultaneous free-location and free-scale envelopes at fixed shape are classified at every collapse location and at infinity. It addresses the failure claim for `lambda`. [Lean declaration](../../lean/UnivariateML/Family/TL3HeldLambda.lean#L1260)

```lean
theorem held_lambda_failure {n : ℕ} (x : Fin n → ℝ) (l : ℝ) (i : Fin n) :
    (∀ c > 0, ∃ S > 0, ∀ s > S, ∀ m p, (m,p) ∈ graph x l s →
      graphLikelihood l s (m,p) < c) ∧
    (∀ c > 0, ∃ M > 0, ∀ m, M < |m| → ∀ s > 0, ∀ p : Fin n → ℝ,
      (m,p) ∈ graph x l s → graphLikelihood l s (m,p) < c) ∧
    (∀ t : ℝ,
      let zero := ∀ c > 0, ∃ δ > 0, ∀ s ∈ Ioo (0 : ℝ) δ, ∀ m, |m-t| < δ →
        ∀ p : Fin n → ℝ, (m,p) ∈ graph x l s → graphLikelihood l s (m,p) < c
      let infinite := ∀ B : ℝ, ∀ δ > 0, ∃ s ∈ Ioo (0 : ℝ) δ, ∃ p : Fin n → ℝ,
        (t,p) ∈ graph x l s ∧ B < graphLikelihood l s (t,p)
      if l < 0 then
        let e := ((n : ℝ)-TLCollapse.multiplicity x t)/(-l)-TLCollapse.multiplicity x t
        (0 < e → zero) ∧ (e < 0 → infinite) ∧
        (e = 0 →
          let B := ∏ j, if x j = t then weight l (1/2) else 1/((-l)*|x j-t|)^(((-l)+1)/(-l))
          (∀ c > B, ∃ δ > 0, ∀ s ∈ Ioo (0 : ℝ) δ, ∀ m, |m-t| < δ →
            ∀ p : Fin n → ℝ, (m,p) ∈ graph x l s → graphLikelihood l s (m,p) < c) ∧
          (∃ p : ℝ → Fin n → ℝ, (∀ s > 0, (t,p s) ∈ graph x l s) ∧
            Tendsto (fun s ↦ graphLikelihood l s (t,p s)) (𝓝[>] 0) (𝓝 B)))
      else
        ((∀ j, x j = t) → infinite) ∧ ((∃ j, x j ≠ t) → zero))
```

### `UnivariateML.TL3AllFree.all_free_criterion`

Strict majority prevents attainment, strict sub-half multiplicity gives attainment, and the exact-half case is decided by the compact maximum against the largest critical height. It addresses the criterion claim for `all free`. [Lean declaration](../../lean/UnivariateML/Family/TL3AllFree.lean#L305)

```lean
theorem all_free_criterion {n : ℕ} (x : Fin n → ℝ) (i : Fin n) :
    ((∃ t, n < 2*TLCollapse.multiplicity x t) → ¬ FittedAttains x) ∧
    ((∀ t, 2*TLCollapse.multiplicity x t < n) → FittedAttains x) ∧
    ((∀ t, 2*TLCollapse.multiplicity x t ≤ n) →
      (∃ t, 2*TLCollapse.multiplicity x t = n) →
      let B (t : ℝ) := ∏ j, if x j=t then weight (-1) (1/2) else 1/|x j-t|^2
      ∃ j : Fin n, 2*TLCollapse.multiplicity x (x j) = n ∧
        (∀ t, 2*TLCollapse.multiplicity x t = n → B t ≤ B (x j)) ∧
        ∃ δ > 0, ∃ S M : ℝ, ∃ l ∈ Icc (-1:ℝ) 1, ∃ s ∈ Icc δ S, ∃ m ∈ Icc (-M) M,
          ∃ p : Fin n → ℝ, (m,p) ∈ graph x l s ∧
            (∀ a ∈ Icc (-1:ℝ) 1, ∀ t ∈ Icc δ S, ∀ u ∈ Icc (-M) M,
              ∀ v : Fin n → ℝ, (u,v) ∈ graph x a t →
                graphLikelihood a t (u,v) ≤ graphLikelihood l s (m,p)) ∧
            (∀ a ∈ Icc (-1:ℝ) 1, ∀ t > 0, ∀ u (v : Fin n → ℝ),
              (u,v) ∈ graph x a t → (u ∉ Icc (-M) M ∨ t ∉ Icc δ S) →
                graphLikelihood a t (u,v) < B (x j)) ∧
            (FittedAttains x ↔ B (x j) ≤ graphLikelihood l s (m,p)))
```

### `UnivariateML.TL3AllFree.all_free_failure`

The fitted outer envelopes vanish and zero-scale escapes are classified by multiplicity and limiting shape, with unrestricted-shape divergence on every nonempty sample. It addresses the failure claim for `all free`. [Lean declaration](../../lean/UnivariateML/Family/TL3AllFree.lean#L213)

```lean
theorem all_free_failure {n : ℕ} (x : Fin n → ℝ) (i : Fin n) :
    (∀ c > 0, ∃ S > 0, ∀ s > S, ∀ l ∈ Icc (-1 : ℝ) 1, ∀ m (p : Fin n → ℝ),
      (m,p) ∈ graph x l s → graphLikelihood l s (m,p) < c) ∧
    (∀ c > 0, ∃ M > 0, ∀ m, M < |m| → ∀ s > 0, ∀ l ∈ Icc (-1 : ℝ) 1,
      ∀ p : Fin n → ℝ, (m,p) ∈ graph x l s → graphLikelihood l s (m,p) < c) ∧
    (∀ t : ℝ,
      ((2*TLCollapse.multiplicity x t < n) →
        ∀ c > 0, ∃ δ > 0, ∀ s ∈ Ioo (0 : ℝ) δ, ∀ m, |m-t| < δ →
          ∀ l ∈ Icc (-1 : ℝ) 1, ∀ p : Fin n → ℝ,
          (m,p) ∈ graph x l s → graphLikelihood l s (m,p) < c) ∧
      ((n : ℝ) < 2*TLCollapse.multiplicity x t →
        ∀ B : ℝ, ∀ δ > 0, ∃ s ∈ Ioo (0 : ℝ) δ, ∃ p : Fin n → ℝ,
          (-1,(t,p)) ∈ fittedGraph x s ∧ B < fittedLikelihood s (-1,(t,p))) ∧
      ((n : ℝ) = 2*TLCollapse.multiplicity x t →
        let B := ∏ j, if x j = t then weight (-1) (1/2) else 1/|x j-t|^2
        (∀ l₀ ∈ Ioc (-1 : ℝ) 1, ∀ c > 0, ∃ δ > 0, ∀ s ∈ Ioo (0 : ℝ) δ,
          ∀ m, |m-t| < δ → ∀ l ≤ 1, |l-l₀| < δ → ∀ p : Fin n → ℝ,
            (m,p) ∈ graph x l s → graphLikelihood l s (m,p) < c) ∧
        (∀ l m s : ℕ → ℝ, ∀ p : ℕ → Fin n → ℝ,
          (∀ j, l j ∈ Icc (-1 : ℝ) 1) → (∀ j, 0 < s j) →
          (∀ j, (m j,p j) ∈ graph x (l j) (s j)) →
          Tendsto l atTop (𝓝 (-1)) → Tendsto m atTop (𝓝 t) → Tendsto s atTop (𝓝 0) →
          ∀ c > B, ∀ᶠ j in atTop, graphLikelihood (l j) (s j) (m j,p j) < c) ∧
        (∃ p : ℝ → Fin n → ℝ, (∀ s > 0, (-1,(t,p s)) ∈ fittedGraph x s) ∧
          Tendsto (fun s ↦ fittedLikelihood s (-1,(t,p s))) (𝓝[>] 0) (𝓝 B)))) ∧
    (∀ B : ℝ, ∃ l > 1, ∃ s > 0, ∃ p : Fin n → ℝ,
      (x i,p) ∈ graph x l s ∧ B < graphLikelihood l s (x i,p))
```

### `UnivariateML.TL3HeldMu.fitted_subhalf_collapse_zero`

At a strict sub-half atom, the zero-scale envelope vanishes uniformly in fitted shape and nearby location, including at zero counts. It addresses the failure claim for `all free`. [Lean declaration](../../lean/UnivariateML/Family/TL3HeldMu.lean#L1126)

```lean
theorem fitted_subhalf_collapse_zero {n : ℕ} (x : Fin n → ℝ) (t : ℝ)
    (he : 2*TLCollapse.multiplicity x t < n) :
    ∀ c > 0, ∃ δ > 0, ∀ s ∈ Ioo (0 : ℝ) δ, ∀ m, |m-t| < δ →
      ∀ l ∈ Icc (-1 : ℝ) 1, ∀ p : Fin n → ℝ,
      (m,p) ∈ graph x l s → graphLikelihood l s (m,p) < c
```

### `UnivariateML.TL3HeldMu.fitted_outer_escape_zero`

Infinite scale and infinite location have zero joint envelopes uniformly over the fitted shape interval. It addresses the failure claim for `all free`. [Lean declaration](../../lean/UnivariateML/Family/TL3HeldMu.lean#L1191)

```lean
theorem fitted_outer_escape_zero {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) :
    (∀ c > 0, ∃ S > 0, ∀ s > S, ∀ l ∈ Icc (-1 : ℝ) 1, ∀ m (p : Fin n → ℝ),
      (m,p) ∈ graph x l s → graphLikelihood l s (m,p) < c) ∧
    (∀ c > 0, ∃ M > 0, ∀ m, M < |m| → ∀ s > 0, ∀ l ∈ Icc (-1 : ℝ) 1,
      ∀ p : Fin n → ℝ, (m,p) ∈ graph x l s → graphLikelihood l s (m,p) < c)
```

### `UnivariateML.TL3HeldMu.fitted_half_away_floor_zero`

At a half atom, every finite limiting shape above minus one gives zero joint zero-scale envelope. It addresses the failure claim for `all free`. [Lean declaration](../../lean/UnivariateML/Family/TL3HeldMu.lean#L1237)

```lean
theorem fitted_half_away_floor_zero {n : ℕ} (x : Fin n → ℝ) (t : ℝ) (hn : 0 < n)
    (hk : (n : ℝ) = 2*TLCollapse.multiplicity x t) (l₀ : ℝ) (hl₀ : l₀ ∈ Ioc (-1 : ℝ) 1) :
    ∀ c > 0, ∃ δ > 0, ∀ s ∈ Ioo (0 : ℝ) δ, ∀ m, |m-t| < δ →
      ∀ l ≤ 1, |l-l₀| < δ → ∀ p : Fin n → ℝ,
      (m,p) ∈ graph x l s → graphLikelihood l s (m,p) < c
```

### `UnivariateML.TL3HeldMu.fitted_logistic_witness`

A positive feasible product likelihood is realized at shape zero and unit scale on every nonempty sample. It addresses the criterion claim for `all free`. [Lean declaration](../../lean/UnivariateML/Family/TL3HeldMu.lean#L1304)

```lean
theorem fitted_logistic_witness {n : ℕ} (x : Fin n → ℝ) (i : Fin n) :
    ∃ p : Fin n → ℝ, (x i,p) ∈ graph x 0 1 ∧ 0 < graphLikelihood 0 1 (x i,p)
```

### `UnivariateML.TL3HeldMu.fitted_box_max_of_cutoffs`

Given strict local cutoffs at a positive height, a nuisance rectangle contains all points at that height or higher and has a positive maximizing point. It addresses the criterion claim for `all free`. [Lean declaration](../../lean/UnivariateML/Family/TL3HeldMu.lean#L1324)

```lean
theorem fitted_box_max_of_cutoffs {n : ℕ} (x : Fin n → ℝ) (i : Fin n)
    {c : ℝ} (hc : 0 < c) (p : Fin n → ℝ) (hp : (x i,p) ∈ graph x 0 1)
    (hpos : 0 < graphLikelihood 0 1 (x i,p))
    (hlocal : ∀ t, ∃ δ > 0, ∀ s ∈ Ioo (0:ℝ) δ, ∀ m, |m-t| < δ →
      ∀ l ∈ Icc (-1:ℝ) 1, ∀ q : Fin n → ℝ, (m,q) ∈ graph x l s →
        graphLikelihood l s (m,q) < c) :
    ∃ δ > 0, ∃ S M : ℝ, ∃ l ∈ Icc (-1:ℝ) 1, ∃ s ∈ Icc δ S, ∃ m ∈ Icc (-M) M,
      ∃ q : Fin n → ℝ, (m,q) ∈ graph x l s ∧
        graphLikelihood 0 1 (x i,p) ≤ graphLikelihood l s (m,q) ∧
        (∀ a ∈ Icc (-1:ℝ) 1, ∀ t ∈ Icc δ S, ∀ u ∈ Icc (-M) M,
          ∀ v : Fin n → ℝ, (u,v) ∈ graph x a t →
            graphLikelihood a t (u,v) ≤ graphLikelihood l s (m,q)) ∧
        (∀ a ∈ Icc (-1:ℝ) 1, ∀ t > 0, ∀ u (v : Fin n → ℝ),
          (u,v) ∈ graph x a t → (u ∉ Icc (-M) M ∨ t ∉ Icc δ S) →
            graphLikelihood a t (u,v) < c)
```

### `UnivariateML.TL3HeldMu.fitted_subhalf_attains`

Strict sub-half multiplicities give an attained all-free fit on the closed shape interval. It addresses the criterion claim for `all free`. [Lean declaration](../../lean/UnivariateML/Family/TL3HeldMu.lean#L1380)

```lean
theorem fitted_subhalf_attains {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    (hk : ∀ t, 2*TLCollapse.multiplicity x t < n) :
    ∃ l ∈ Icc (-1 : ℝ) 1, ∃ s > 0, ∃ m, ∃ p : Fin n → ℝ, (m,p) ∈ graph x l s ∧
      0 < graphLikelihood l s (m,p) ∧
      ∀ a ∈ Icc (-1 : ℝ) 1, ∀ t > 0, ∀ u (q : Fin n → ℝ),
        (u,q) ∈ graph x a t → graphLikelihood a t (u,q) ≤ graphLikelihood l s (m,p)
```

### `UnivariateML.TL3HeldLambda.fitted_half_atom_joint_upper`

The exact half-atom coefficient bounds joint traces toward the lower fitted shape endpoint with vanishing scale. It addresses the failure claim for `all free`. [Lean declaration](../../lean/UnivariateML/Family/TL3HeldLambda.lean#L1328)

```lean
theorem fitted_half_atom_joint_upper {n : ℕ} (x : Fin n → ℝ) (t : ℝ)
    (hk : (n : ℝ) = 2*TLCollapse.multiplicity x t) (a m s : ℕ → ℝ) (p : ℕ → Fin n → ℝ)
    (ha : ∀ᶠ j in atTop, a j ∈ Ioc (0 : ℝ) 1) (hs : ∀ j, 0 < s j)
    (hp : ∀ j, (m j,p j) ∈ graph x (-(a j)) (s j))
    (hA : Tendsto a atTop (𝓝 1)) (hM : Tendsto m atTop (𝓝 t))
    (hS : Tendsto s atTop (𝓝 0)) :
    let B := ∏ j, if x j = t then weight (-1) (1/2) else 1/|x j-t|^2
    ∀ c > B, ∀ᶠ j in atTop, graphLikelihood (-(a j)) (s j) (m j,p j) < c
```

### `UnivariateML.TL3HeldLambda.fitted_half_floor_collar`

A uniform strict exclusion collar holds at a half atom near shape minus one, with both location-drift regimes included. It addresses the criterion claim for `all free`. [Lean declaration](../../lean/UnivariateML/Family/TL3HeldLambda.lean#L1592)

```lean
theorem fitted_half_floor_collar {n : ℕ} (x : Fin n → ℝ) (t : ℝ) (hn : 0 < n)
    (hk : (n:ℝ)=2*TLCollapse.multiplicity x t) :
    let B := ∏ j, if x j = t then weight (-1) (1/2) else 1/|x j-t|^2
    ∃ δ > 0, ∀ a ≤ 1, |a-1| < δ → ∀ s ∈ Ioo (0:ℝ) δ, ∀ m, |m-t| < δ →
      ∀ p : Fin n → ℝ, (m,p) ∈ graph x (-a) s → graphLikelihood (-a) s (m,p) < B
```

### `UnivariateML.TL3AllFree.half_atom_floor_strict`

Every finite point at shape minus one lies strictly below the critical height of each half atom. It addresses the criterion claim for `all free`. [Lean declaration](../../lean/UnivariateML/Family/TL3AllFree.lean#L150)

```lean
theorem half_atom_floor_strict {n : ℕ} (x : Fin n → ℝ) (t m s : ℝ) (hn : 0 < n)
    (hk : (n : ℝ) = 2*TLCollapse.multiplicity x t) (hs : 0 < s) (p : Fin n → ℝ)
    (hp : (m,p) ∈ graph x (-1) s) :
    graphLikelihood (-1) s (m,p) <
      ∏ j, if x j = t then weight (-1) (1/2) else 1/|x j-t|^2
```

### `UnivariateML.TL3CriticalBox.critical_box`

When a reachable critical height strictly excludes the complement of a compact set, the compact maximum decides attainment. The declaration gives the full winning set at or above the height and the unattained supremum below it. [Lean declaration](../../lean/UnivariateML/Generic/TL3CriticalBox.lean#L19)

```lean
theorem critical_box {X : Type*} [TopologicalSpace X]
    {D K : Set X} {f : X → ℝ} {B : ℝ}
    (hK : IsCompact K) (hne : K.Nonempty) (hsub : K ⊆ D)
    (hc : UpperSemicontinuousOn f K) (hout : ∀ x ∈ D \ K, f x < B)
    (hreach : ∀ M, (∀ x ∈ D, f x ≤ M) → B ≤ M) :
    ∃ v ∈ K, IsMaxOn f K v ∧
      ((∃ x ∈ D, IsMaxOn f D x) ↔ B ≤ f v) ∧
      (B ≤ f v → {x ∈ D | IsMaxOn f D x} = {x ∈ K | f x = f v}) ∧
      (f v < B → IsLUB (f '' D) B)
```
