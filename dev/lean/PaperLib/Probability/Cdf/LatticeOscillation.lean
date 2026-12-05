module

public import Mathlib.Analysis.Complex.Exponential
public import Mathlib.MeasureTheory.Function.StronglyMeasurable.AEStronglyMeasurable

import Mathlib.Analysis.SpecialFunctions.Exp

/-!
# Dini–Pólya Uniform Convergence, Lattice Oscillation Upgrades, and Sub-Exponential Test Functions

This module establishes deterministic uniform-convergence upgrades and test-function classes for
cumulative distribution functions, survival functions, and extreme-value laws on `ℤ` with
oscillating real centring shifts:

1. **Dini–Pólya Uniform Grid and Uniform Convergence on `ℝ`**:
   `ProbabilityTheory.exists_monotone_uniform_grid` constructs a finite grid `Fin (m + 2) → ℝ`
   upgrading gridwise closeness of bounded monotone functions to global `2 * η` closeness on `ℝ`,
   yielding uniform and supremum-norm convergence along arbitrary filters.
2. **Lattice Floor and Ceiling Oscillation Upgrades and Counterexamples**:
   compact integer-grid supremum reduction (`ProbabilityTheory.sSup_Icc_nat_floor_osc_eq_int`),
   its failure at the non-integer cutoff `3 / 5`
   (`ProbabilityTheory.exists_sSup_Icc_floor_osc_gt_int`), `ℤ`-to-`ℝ` floor and ceiling oscillation
   upgrades, and the ceiling-versus-floor jump obstruction.
3. **Piecewise-Continuous Functions and Sub-Exponential Growth**:
   `ProbabilityTheory.IsPiecewiseContinuous` and `ProbabilityTheory.HasSubexpGrowthRate`, Borel and
   `μ`-almost-everywhere strong measurability, half-line indicators, global exponential envelopes,
   and rate monotonicity.

## Main declarations

- `ProbabilityTheory.exists_monotone_uniform_grid`,
  `ProbabilityTheory.tendstoUniformly_of_monotone_tendsto`,
  `ProbabilityTheory.tendsto_sSup_abs_sub_of_monotone_tendsto`,
  `ProbabilityTheory.tendstoUniformly_of_antitone_tendsto`,
  `ProbabilityTheory.tendsto_sSup_abs_sub_of_antitone_tendsto`
- `ProbabilityTheory.cast_floor_add_sub_eq`, `ProbabilityTheory.floor_add_eq_on_shifted_Ico`,
  `ProbabilityTheory.sSup_Icc_nat_floor_osc_eq_int`,
  `ProbabilityTheory.exists_sSup_Icc_floor_osc_gt_int`,
  `ProbabilityTheory.tendsto_sSup_floor_osc_of_monotone`,
  `ProbabilityTheory.tendsto_sSup_ceil_osc_of_antitone`,
  `ProbabilityTheory.tendsto_sSup_floor_add_one_osc_of_antitone`,
  `ProbabilityTheory.abs_sub_succ_le_two_mul_sSup_ceil_osc`
- `ProbabilityTheory.IsPiecewiseContinuous`, `ProbabilityTheory.IsPiecewiseContinuous.measurable`,
  `ProbabilityTheory.IsPiecewiseContinuous.aestronglyMeasurable`,
  `ProbabilityTheory.HasSubexpGrowthRate`,
  `ProbabilityTheory.IsPiecewiseContinuous.exists_abs_le_mul_exp`,
  `ProbabilityTheory.HasSubexpGrowthRate.mono`
-/

@[expose] public section

namespace ProbabilityTheory

/-! ### Dini–Pólya Uniform Grid and Uniform Convergence on `ℝ` -/

section DiniPolyaUniformConvergence

open Filter Set
open scoped Topology Uniformity

/-- Deterministic uniform-grid bracketing for continuous monotone functions with finite limits at
$\pm\infty$: given a continuous monotone $\phi : \mathbb{R} \to \mathbb{R}$ with
$\lim_{x \to -\infty} \phi(x) = a$ and $\lim_{x \to +\infty} \phi(x) = b$ and any $\eta > 0$,
there exists a finite grid $t : \mathrm{Fin}\,(m + 2) \to \mathbb{R}$ such that every monotone
function $F : \mathbb{R} \to [a, b]$ satisfying $|F(t_k) - \phi(t_k)| \le \eta$ at all grid points
satisfies $|F(x) - \phi(x)| \le 2\eta$ for all $x \in \mathbb{R}$. -/
theorem exists_monotone_uniform_grid {φ : ℝ → ℝ} {a b : ℝ} (hφ_mono : Monotone φ)
    (hφ_cont : Continuous φ) (hφ_bot : Filter.Tendsto φ Filter.atBot (nhds a))
    (hφ_top : Filter.Tendsto φ Filter.atTop (nhds b)) {η : ℝ} (hη : 0 < η) :
    ∃ (m : ℕ) (t : Fin (m + 2) → ℝ), ∀ F : ℝ → ℝ, Monotone F →
      (∀ x, a ≤ F x ∧ F x ≤ b) → (∀ k, |F (t k) - φ (t k)| ≤ η) → ∀ x, |F x - φ x| ≤ 2 * η := by
  have hφ_lo (x : ℝ) : a ≤ φ x :=
    le_of_tendsto hφ_bot ((eventually_le_atBot x).mono fun _ hy ↦ hφ_mono hy)
  have hφ_hi (x : ℝ) : φ x ≤ b :=
    ge_of_tendsto hφ_top ((eventually_ge_atTop x).mono fun _ hy ↦ hφ_mono hy)
  obtain ⟨u, hu⟩ := (hφ_bot.eventually (gt_mem_nhds (lt_add_of_pos_right a hη))).exists
  obtain ⟨v₀, hv₀⟩ := eventually_atTop.mp (hφ_top.eventually (lt_mem_nhds (sub_lt_self b hη)))
  let v : ℝ := max (u + 1) v₀
  have huv : u < v := (lt_add_one u).trans_le (le_max_left _ _)
  obtain ⟨δ, hδ_pos, hδ⟩ := Metric.uniformContinuousOn_iff.mp
    (isCompact_Icc.uniformContinuousOn_of_continuous hφ_cont.continuousOn) η hη
  obtain ⟨m, hm⟩ := exists_nat_gt ((v - u) / δ)
  have hm1 : (0 : ℝ) < (m : ℝ) + 1 := by positivity
  let s : ℝ := (v - u) / ((m : ℝ) + 1)
  have hs_pos : 0 < s := div_pos (sub_pos.mpr huv) hm1
  let t : Fin (m + 2) → ℝ := fun k ↦ u + (k.1 : ℝ) * s
  let kTop : Fin (m + 2) := Fin.last (m + 1)
  have ht0 : t 0 = u := by simp [t]
  have htn : t kTop = v := by dsimp [t, kTop, s]; push_cast; rw [mul_div_cancel₀ _ hm1.ne']; ring
  have ht_mem (k : Fin (m + 2)) : t k ∈ Icc u v := by
    have hk_le : (k.1 : ℝ) ≤ (m : ℝ) + 1 := by exact_mod_cast Nat.lt_succ_iff.mp k.2
    have hmul := (mul_le_mul_of_nonneg_right hk_le hs_pos.le).trans_eq (mul_div_cancel₀ _ hm1.ne')
    exact ⟨le_add_of_nonneg_right (mul_nonneg k.1.cast_nonneg hs_pos.le), by dsimp [t]; linarith⟩
  have ht_step {k : ℕ} (hk : k < m + 1) :
      φ (t ⟨k + 1, Nat.succ_lt_succ hk⟩) - φ (t ⟨k, Nat.lt_succ_of_lt hk⟩) ≤ η := by
    let k₀ : Fin (m + 2) := ⟨k, Nat.lt_succ_of_lt hk⟩
    let k₁ : Fin (m + 2) := ⟨k + 1, Nat.succ_lt_succ hk⟩
    have hdist : dist (t k₁) (t k₀) < δ := by
      have hdiff : t k₁ - t k₀ = s := by dsimp [t, k₀, k₁]; push_cast; ring
      rw [Real.dist_eq, hdiff, abs_of_pos hs_pos, div_lt_iff₀ hm1]
      linarith [(div_lt_iff₀ hδ_pos).mp hm]
    have hφd := hδ _ (ht_mem k₁) _ (ht_mem k₀) hdist
    rw [Real.dist_eq] at hφd
    exact (le_abs_self _).trans hφd.le
  refine ⟨m, t, fun F hF_mono hF_bdd hgrid x ↦ ?_⟩
  by_cases hx0 : x ≤ t 0
  · have hg0 : F (t 0) - φ (t 0) ≤ η := (le_abs_self _).trans (hgrid 0)
    have ht0_le : φ (t 0) ≤ a + η := by rw [ht0]; exact hu.le
    exact abs_sub_le_iff.mpr ⟨by linarith [hF_mono hx0, hφ_lo x],
      by linarith [hφ_mono hx0, (hF_bdd x).1]⟩
  · by_cases hx1 : t kTop ≤ x
    · have hgm : φ (t kTop) - F (t kTop) ≤ η := by
        rw [← neg_sub]; exact (neg_le_abs _).trans (hgrid kTop)
      have htm_le : b - η ≤ φ (t kTop) := by rw [htn]; exact (hv₀ v (le_max_right _ _)).le
      exact abs_sub_le_iff.mpr ⟨by linarith [hφ_mono hx1, (hF_bdd x).2],
        by linarith [hF_mono hx1, hφ_hi x]⟩
    · push Not at hx0 hx1
      let r : ℝ := (x - u) / s
      let k : ℕ := ⌊r⌋₊
      have hxu_nn : 0 ≤ r := div_nonneg (by rw [ht0] at hx0; linarith) hs_pos.le
      have hk_lt : k < m + 1 := (Nat.floor_lt hxu_nn).mpr <| by
        rw [div_lt_iff₀ hs_pos]
        rw [htn] at hx1
        dsimp [s]
        push_cast
        rw [mul_div_cancel₀ _ hm1.ne']
        linarith
      let k₀ : Fin (m + 2) := ⟨k, Nat.lt_succ_of_lt hk_lt⟩
      let k₁ : Fin (m + 2) := ⟨k + 1, Nat.succ_lt_succ hk_lt⟩
      have hlo : t k₀ ≤ x := by
        dsimp [t, k₀]; linarith [(le_div_iff₀ hs_pos).mp (Nat.floor_le hxu_nn)]
      have hhi : x ≤ t k₁ := by
        dsimp [t, k₁]; push_cast; linarith [(div_lt_iff₀ hs_pos).mp (Nat.lt_floor_add_one r)]
      have hgk : φ (t k₀) - F (t k₀) ≤ η := by
        rw [← neg_sub]; exact (neg_le_abs _).trans (hgrid k₀)
      have hgk1 : F (t k₁) - φ (t k₁) ≤ η := (le_abs_self _).trans (hgrid k₁)
      have hstep := ht_step hk_lt
      exact abs_sub_le_iff.mpr ⟨by linarith [hF_mono hhi, hφ_mono hlo],
        by linarith [hF_mono hlo, hφ_mono hhi]⟩

/-- **Dini–Pólya Uniform Convergence on `ℝ` (Monotone Case)**: if $(F_i)_{i \in \iota}$ is
eventually monotone and valued in $[a, b]$ along a filter $l$, $\phi : \mathbb{R} \to \mathbb{R}$
is continuous and monotone with $\lim_{x \to -\infty} \phi(x) = a$ and
$\lim_{x \to +\infty} \phi(x) = b$, and $F_i(x) \to \phi(x)$ along $l$ for every $x \in \mathbb{R}$,
then $F_i \to \phi$ uniformly on $\mathbb{R}$ along $l$. -/
theorem tendstoUniformly_of_monotone_tendsto {ι : Type*} {l : Filter ι} {F : ι → ℝ → ℝ}
    {φ : ℝ → ℝ} {a b : ℝ} (hF_mono : ∀ᶠ i in l, Monotone (F i))
    (hF_bdd : ∀ᶠ i in l, ∀ x : ℝ, F i x ∈ Icc a b) (hφ_mono : Monotone φ)
    (hφ_cont : Continuous φ) (hφ_bot : Tendsto φ atBot (𝓝 a)) (hφ_top : Tendsto φ atTop (𝓝 b))
    (hpoint : ∀ x : ℝ, Tendsto (fun i ↦ F i x) l (𝓝 (φ x))) :
    TendstoUniformly F φ l := by
  rw [Metric.tendstoUniformly_iff]
  intro ε hε
  have hη : 0 < ε / 3 := by positivity
  obtain ⟨m, t, hgrid⟩ := exists_monotone_uniform_grid hφ_mono hφ_cont hφ_bot hφ_top hη
  have hev : ∀ᶠ i in l, ∀ k, |F i (t k) - φ (t k)| < ε / 3 :=
    eventually_all.mpr fun k ↦ by
      simpa [Real.dist_eq] using Metric.tendsto_nhds.mp (hpoint (t k)) (ε / 3) hη
  filter_upwards [hF_mono, hF_bdd, hev] with i hi_mono hi_bdd hi_grid x
  rw [Real.dist_eq, abs_sub_comm]
  have hle := hgrid (F i) hi_mono hi_bdd (fun k ↦ (hi_grid k).le) x
  linarith

private lemma tendsto_sSup_abs_sub_of_tendstoUniformly {ι : Type*} {l : Filter ι} {F : ι → ℝ → ℝ}
    {φ : ℝ → ℝ} (hunif : TendstoUniformly F φ l) :
    Tendsto (fun i ↦ sSup (range fun x : ℝ ↦ |F i x - φ x|)) l (𝓝 0) := by
  rw [Metric.tendstoUniformly_iff] at hunif
  rw [Metric.tendsto_nhds]
  intro ε hε
  filter_upwards [hunif (ε / 2) (half_pos hε)] with i hi
  have hnn : 0 ≤ sSup (range fun x : ℝ ↦ |F i x - φ x|) :=
    Real.sSup_nonneg (by rintro _ ⟨x, rfl⟩; exact abs_nonneg _)
  have hle : sSup (range fun x : ℝ ↦ |F i x - φ x|) ≤ ε / 2 :=
    csSup_le (range_nonempty _) (by
      rintro _ ⟨x, rfl⟩
      simpa [Real.dist_eq, abs_sub_comm] using (hi x).le)
  rw [Real.dist_eq, sub_zero, abs_of_nonneg hnn]
  linarith [half_lt_self hε]

/-- **Dini–Pólya Supremum-Norm Convergence on `ℝ` (Monotone Case)**: if $(F_i)_{i \in \iota}$ is
eventually monotone and valued in $[a, b]$ along $l$, $\phi : \mathbb{R} \to \mathbb{R}$ is
continuous and monotone with limits $a$ at $-\infty$ and $b$ at $+\infty$, and $F_i \to \phi$
pointwise along $l$, then $\sup_{x \in \mathbb{R}} |F_i(x) - \phi(x)| \to 0$ along $l$. -/
theorem tendsto_sSup_abs_sub_of_monotone_tendsto {ι : Type*} {l : Filter ι} {F : ι → ℝ → ℝ}
    {φ : ℝ → ℝ} {a b : ℝ} (hF_mono : ∀ᶠ i in l, Monotone (F i))
    (hF_bdd : ∀ᶠ i in l, ∀ x : ℝ, F i x ∈ Icc a b) (hφ_mono : Monotone φ)
    (hφ_cont : Continuous φ) (hφ_bot : Tendsto φ atBot (𝓝 a)) (hφ_top : Tendsto φ atTop (𝓝 b))
    (hpoint : ∀ x : ℝ, Tendsto (fun i ↦ F i x) l (𝓝 (φ x))) :
    Tendsto (fun i ↦ sSup (range fun x : ℝ ↦ |F i x - φ x|)) l (𝓝 0) :=
  tendsto_sSup_abs_sub_of_tendstoUniformly (tendstoUniformly_of_monotone_tendsto hF_mono hF_bdd
    hφ_mono hφ_cont hφ_bot hφ_top hpoint)

/-- **Dini–Pólya Uniform Convergence on `ℝ` (Antitone Case)**: if $(F_i)_{i \in \iota}$ is
eventually antitone and valued in $[a, b]$ along $l$, $\phi : \mathbb{R} \to \mathbb{R}$ is
continuous and antitone with $\lim_{x \to -\infty} \phi(x) = b$ and
$\lim_{x \to +\infty} \phi(x) = a$, and $F_i(x) \to \phi(x)$ along $l$ for every $x \in \mathbb{R}$,
then $F_i \to \phi$ uniformly on $\mathbb{R}$ along $l$. -/
theorem tendstoUniformly_of_antitone_tendsto {ι : Type*} {l : Filter ι} {F : ι → ℝ → ℝ}
    {φ : ℝ → ℝ} {a b : ℝ} (hF_anti : ∀ᶠ i in l, Antitone (F i))
    (hF_bdd : ∀ᶠ i in l, ∀ x : ℝ, F i x ∈ Icc a b) (hφ_anti : Antitone φ)
    (hφ_cont : Continuous φ) (hφ_bot : Tendsto φ atBot (𝓝 b)) (hφ_top : Tendsto φ atTop (𝓝 a))
    (hpoint : ∀ x : ℝ, Tendsto (fun i ↦ F i x) l (𝓝 (φ x))) :
    TendstoUniformly F φ l := by
  have hunif : TendstoUniformly (fun i x ↦ -F i x) (fun x ↦ -φ x) l :=
    tendstoUniformly_of_monotone_tendsto
      (hF_anti.mono fun _ hi _ _ hxy ↦ neg_le_neg (hi hxy))
      (hF_bdd.mono fun _ hi x ↦ ⟨neg_le_neg (hi x).2, neg_le_neg (hi x).1⟩)
      (fun _ _ hxy ↦ neg_le_neg (hφ_anti hxy)) hφ_cont.neg hφ_bot.neg hφ_top.neg
      (fun x ↦ (hpoint x).neg)
  rw [Metric.tendstoUniformly_iff] at hunif ⊢
  intro ε hε
  filter_upwards [hunif ε hε] with i hi x
  simpa [Real.dist_eq, neg_sub_neg, abs_sub_comm] using hi x

/-- **Dini–Pólya Supremum-Norm Convergence on `ℝ` (Antitone Case)**: if $(F_i)_{i \in \iota}$ is
eventually antitone and valued in $[a, b]$ along $l$, $\phi : \mathbb{R} \to \mathbb{R}$ is
continuous and antitone with limits $b$ at $-\infty$ and $a$ at $+\infty$, and $F_i \to \phi$
pointwise along $l$, then $\sup_{x \in \mathbb{R}} |F_i(x) - \phi(x)| \to 0$ along $l$. -/
theorem tendsto_sSup_abs_sub_of_antitone_tendsto {ι : Type*} {l : Filter ι} {F : ι → ℝ → ℝ}
    {φ : ℝ → ℝ} {a b : ℝ} (hF_anti : ∀ᶠ i in l, Antitone (F i))
    (hF_bdd : ∀ᶠ i in l, ∀ x : ℝ, F i x ∈ Icc a b) (hφ_anti : Antitone φ)
    (hφ_cont : Continuous φ) (hφ_bot : Tendsto φ atBot (𝓝 b)) (hφ_top : Tendsto φ atTop (𝓝 a))
    (hpoint : ∀ x : ℝ, Tendsto (fun i ↦ F i x) l (𝓝 (φ x))) :
    Tendsto (fun i ↦ sSup (range fun x : ℝ ↦ |F i x - φ x|)) l (𝓝 0) :=
  tendsto_sSup_abs_sub_of_tendstoUniformly (tendstoUniformly_of_antitone_tendsto hF_anti hF_bdd
    hφ_anti hφ_cont hφ_bot hφ_top hpoint)

end DiniPolyaUniformConvergence

/-! ### Lattice Floor and Ceiling Oscillation Upgrades and Counterexamples -/

section LatticeOscillationUpgrade

open Filter Set
open scoped Topology

/-- For all real $a, x \in \mathbb{R}$, the shifted integer floor residual satisfies
$\lfloor a + x \rfloor - a = x - \{a + x\}$, where $\{y\}$ denotes `Int.fract y`. -/
theorem cast_floor_add_sub_eq (a x : ℝ) : (⌊a + x⌋ : ℝ) - a = x - Int.fract (a + x) := by
  have h := Int.self_sub_fract (a + x)
  linarith

/-- On each unit half-open interval $[\lfloor a \rfloor - a + k, \lfloor a \rfloor - a + k + 1)$,
the shifted floor $x \mapsto \lfloor a + x \rfloor$ is identically equal to $\lfloor a \rfloor + k$.
-/
theorem floor_add_eq_on_shifted_Ico (a : ℝ) (k : ℤ) {x : ℝ}
    (hx : x ∈ Ico ((⌊a⌋ : ℝ) - a + (k : ℝ)) ((⌊a⌋ : ℝ) - a + (k : ℝ) + 1)) :
    ⌊a + x⌋ = ⌊a⌋ + k := by
  rw [Int.floor_eq_iff]
  exact ⟨by push_cast; linarith [hx.1], by push_cast; linarith [hx.2]⟩

private lemma image_Icc_nat_floor_eq_image_int {α : Type*} (H : ℤ → α) (a : ℝ) (m : ℕ) :
    (fun x : ℝ ↦ H ⌊a + x⌋) '' Icc (-(m : ℝ)) (m : ℝ) =
      (fun k : ℤ ↦ H ⌊a + (k : ℝ)⌋) '' Icc (-(m : ℤ)) (m : ℤ) := by
  ext y
  constructor
  · rintro ⟨x, hx, rfl⟩
    let k : ℤ := ⌊a + x⌋ - ⌊a⌋
    have hfloor_x : ⌊a + x⌋ = ⌊a⌋ + k := by omega
    have hfloor_k : ⌊a + (k : ℝ)⌋ = ⌊a⌋ + k := Int.floor_add_intCast a k
    have hk_lo : -(m : ℤ) ≤ k := by
      have h1 : (⌊a⌋ : ℝ) - (m : ℝ) ≤ a + x := by linarith [Int.floor_le a, hx.1]
      have h2 : ⌊a⌋ - (m : ℤ) ≤ ⌊a + x⌋ := Int.le_floor.mpr (by push_cast; exact h1)
      omega
    have hk_hi : k ≤ (m : ℤ) := by
      have h1 : (⌊a + x⌋ : ℝ) < (⌊a⌋ : ℝ) + 1 + (m : ℝ) := by
        linarith [Int.floor_le (a + x), Int.lt_floor_add_one a, hx.2]
      have h2 : ⌊a + x⌋ < ⌊a⌋ + 1 + (m : ℤ) := by exact_mod_cast h1
      omega
    exact ⟨k, ⟨hk_lo, hk_hi⟩, by dsimp; rw [hfloor_k, hfloor_x]⟩
  · rintro ⟨k, hk, rfl⟩
    exact ⟨(k : ℝ), ⟨by exact_mod_cast hk.1, by exact_mod_cast hk.2⟩, rfl⟩

/-- **Compact Integer-Grid Supremum Identity**: for any $G : \mathbb{Z} \to \mathbb{R}$,
$\phi : \mathbb{R} \to \mathbb{R}$, real shift $a \in \mathbb{R}$, and integer radius
$m \in \mathbb{N}$, the supremum of $|G(\lfloor a + x \rfloor) - \phi(\lfloor a + x \rfloor - a)|$
over $x \in [-m, m]$ coincides with its supremum over the finite integer grid
$k \in [-m, m] \cap \mathbb{Z}$. -/
theorem sSup_Icc_nat_floor_osc_eq_int (G : ℤ → ℝ) (φ : ℝ → ℝ) (a : ℝ) (m : ℕ) :
    sSup ((fun x : ℝ ↦ |G ⌊a + x⌋ - φ ((⌊a + x⌋ : ℝ) - a)|) '' Icc (-(m : ℝ)) (m : ℝ)) =
      sSup ((fun k : ℤ ↦ |G ⌊a + (k : ℝ)⌋ - φ ((⌊a + (k : ℝ)⌋ : ℝ) - a)|) ''
        Icc (-(m : ℤ)) (m : ℤ)) :=
  congrArg sSup (image_Icc_nat_floor_eq_image_int
    (fun z : ℤ ↦ |G z - φ ((z : ℝ) - a)|) a m)

/-- **Non-Integer Cutoff Counterexample**: at the non-integer radius $x_0 = 3 / 5$, there exist a
monotone function $G : \mathbb{Z} \to [0, 1]$, a continuous monotone function
$\phi : \mathbb{R} \to [0, 1]$, and a shift $a \in \mathbb{R}$ such that the supremum of
$|G(\lfloor a + x \rfloor) - \phi(\lfloor a + x \rfloor - a)|$ over $x \in [-3/5, 3/5]$ is strictly
larger than its supremum over $\{k \in \mathbb{Z} \mid (k : \mathbb{R}) \in [-3/5, 3/5]\}$. -/
theorem exists_sSup_Icc_floor_osc_gt_int :
    ∃ (G : ℤ → ℝ) (φ : ℝ → ℝ) (a : ℝ), Monotone G ∧ Continuous φ ∧ Monotone φ ∧
      (∀ k, G k ∈ Icc (0 : ℝ) 1) ∧ (∀ x, φ x ∈ Icc (0 : ℝ) 1) ∧
      sSup ((fun k : ℤ ↦ |G ⌊a + (k : ℝ)⌋ - φ ((⌊a + (k : ℝ)⌋ : ℝ) - a)|) ''
          {k : ℤ | (k : ℝ) ∈ Icc (-(3 / 5 : ℝ)) (3 / 5 : ℝ)}) <
        sSup ((fun x : ℝ ↦ |G ⌊a + x⌋ - φ ((⌊a + x⌋ : ℝ) - a)|) ''
          Icc (-(3 / 5 : ℝ)) (3 / 5 : ℝ)) := by
  let G : ℤ → ℝ := fun k ↦ if k ≤ 0 then 0 else 1
  let φ : ℝ → ℝ := fun _ ↦ 0
  let a : ℝ := 1 / 2
  refine ⟨G, φ, a, ?_, continuous_const, monotone_const, ?_, fun _ ↦ ⟨le_rfl, zero_le_one⟩, ?_⟩
  · intro j k hjk
    dsimp [G]
    split_ifs with hj hk hk
    · exact le_rfl
    · exact zero_le_one
    · omega
    · exact le_rfl
  · intro k
    dsimp [G]
    split_ifs <;> exact ⟨by norm_num, by norm_num⟩
  · have hZ_set : {k : ℤ | (k : ℝ) ∈ Icc (-(3 / 5 : ℝ)) (3 / 5 : ℝ)} = {0} := by
      ext k
      simp only [mem_ofPred_eq, mem_Icc, mem_singleton_iff]
      constructor
      · rintro ⟨h1, h2⟩
        have hk1 : (-1 : ℤ) < k := by exact_mod_cast (by linarith : (-1 : ℝ) < (k : ℝ))
        have hk2 : k < (1 : ℤ) := by exact_mod_cast (by linarith : (k : ℝ) < (1 : ℝ))
        omega
      · rintro rfl
        push_cast
        constructor <;> norm_num
    have hfloor0 : ⌊a⌋ = 0 := Int.floor_eq_iff.mpr ⟨by dsimp [a]; norm_num, by dsimp [a]; norm_num⟩
    have hZ_sup : sSup ((fun k : ℤ ↦ |G ⌊a + (k : ℝ)⌋ - φ ((⌊a + (k : ℝ)⌋ : ℝ) - a)|) ''
        {k : ℤ | (k : ℝ) ∈ Icc (-(3 / 5 : ℝ)) (3 / 5 : ℝ)}) = 0 := by
      rw [hZ_set, image_singleton, csSup_singleton]; simp [G, φ, hfloor0]
    have hbdd_R : BddAbove ((fun x : ℝ ↦ |G ⌊a + x⌋ - φ ((⌊a + x⌋ : ℝ) - a)|) ''
        Icc (-(3 / 5 : ℝ)) (3 / 5 : ℝ)) := by
      refine ⟨1, ?_⟩; rintro _ ⟨x, -, rfl⟩; dsimp [G, φ]; split_ifs <;> norm_num
    have hfloor_witness : ⌊a + (3 / 5 : ℝ)⌋ = 1 :=
      Int.floor_eq_iff.mpr ⟨by dsimp [a]; norm_num, by dsimp [a]; norm_num⟩
    have hR_ge : (1 : ℝ) ≤ sSup ((fun x : ℝ ↦ |G ⌊a + x⌋ - φ ((⌊a + x⌋ : ℝ) - a)|) ''
        Icc (-(3 / 5 : ℝ)) (3 / 5 : ℝ)) := by
      refine le_csSup hbdd_R ⟨3 / 5, ⟨by norm_num, le_rfl⟩, ?_⟩; simp [G, φ, hfloor_witness]
    rw [hZ_sup]
    exact zero_lt_one.trans_le hR_ge

/-- **Increasing Lattice Floor Oscillation Upgrade**: let $(G_i)_{i \in \iota}$ be functions
$\mathbb{Z} \to \mathbb{R}$, $(a_i)_{i \in \iota}$ be real shifts, and
$\phi : \mathbb{R} \to \mathbb{R}$ be monotone with $\lim_{x \to -\infty} \phi(x) = u$ and
$\lim_{x \to +\infty} \phi(x) = v$. If eventually $G_i$ is monotone and valued in $[u, v]$, and
$|G_i(\lfloor a_i + k \rfloor) - \phi(\lfloor a_i + k \rfloor - a_i)| \to 0$ along $l$ for every
$k \in \mathbb{Z}$, then
$\sup_{x \in \mathbb{R}} |G_i(\lfloor a_i + x \rfloor) - \phi(\lfloor a_i + x \rfloor - a_i)| \to 0$
along $l$. -/
theorem tendsto_sSup_floor_osc_of_monotone {ι : Type*} {l : Filter ι} {G : ι → ℤ → ℝ}
    {a : ι → ℝ} {φ : ℝ → ℝ} {u v : ℝ} (hG_mono : ∀ᶠ i in l, Monotone (G i))
    (hG_bdd : ∀ᶠ i in l, ∀ k : ℤ, G i k ∈ Icc u v) (hφ_mono : Monotone φ)
    (hφ_bot : Tendsto φ atBot (𝓝 u)) (hφ_top : Tendsto φ atTop (𝓝 v))
    (hpoint : ∀ k : ℤ, Tendsto (fun i ↦ |G i ⌊a i + (k : ℝ)⌋ - φ ((⌊a i + (k : ℝ)⌋ : ℝ) - a i)|)
      l (𝓝 0)) :
    Tendsto (fun i ↦ sSup (range fun x : ℝ ↦ |G i ⌊a i + x⌋ - φ ((⌊a i + x⌋ : ℝ) - a i)|))
      l (𝓝 0) := by
  have hφ_lo (x : ℝ) : u ≤ φ x :=
    le_of_tendsto hφ_bot ((eventually_le_atBot x).mono fun _ hy ↦ hφ_mono hy)
  have hφ_hi (x : ℝ) : φ x ≤ v :=
    ge_of_tendsto hφ_top ((eventually_ge_atTop x).mono fun _ hy ↦ hφ_mono hy)
  rw [Metric.tendsto_nhds]
  intro ε hε
  let η : ℝ := ε / 3
  have hη : 0 < η := by positivity
  obtain ⟨r₁, hr₁⟩ :=
    eventually_atBot.mp (hφ_bot.eventually (gt_mem_nhds (lt_add_of_pos_right u hη)))
  obtain ⟨r₂, hr₂⟩ :=
    eventually_atTop.mp (hφ_top.eventually (lt_mem_nhds (sub_lt_self v hη)))
  obtain ⟨m, hm⟩ := exists_nat_gt (max (-r₁) (r₂ + 1))
  have hm_lo : -(m : ℝ) < r₁ := by linarith [(le_max_left (-r₁) (r₂ + 1)).trans_lt hm]
  have hm_hi : r₂ + 1 < (m : ℝ) := (le_max_right (-r₁) (r₂ + 1)).trans_lt hm
  have hev_Z : ∀ᶠ i in l, ∀ k ∈ Finset.Icc (-(m : ℤ)) (m : ℤ),
      |G i ⌊a i + (k : ℝ)⌋ - φ ((⌊a i + (k : ℝ)⌋ : ℝ) - a i)| < η :=
    (Filter.eventually_all_finset (Finset.Icc (-(m : ℤ)) (m : ℤ))).mpr fun k _ ↦ by
      simpa [Real.dist_eq] using Metric.tendsto_nhds.mp (hpoint k) η hη
  filter_upwards [hG_mono, hG_bdd, hev_Z] with i hi_mono hi_bdd hi_Z
  have hpoint_all (x : ℝ) : |G i ⌊a i + x⌋ - φ ((⌊a i + x⌋ : ℝ) - a i)| ≤ 2 * η := by
    by_cases hx_lo : x ≤ -(m : ℝ)
    · let km : ℤ := -(m : ℤ)
      have hkm_cast : (km : ℝ) = -(m : ℝ) := by dsimp [km]; push_cast; rfl
      have hG_le : G i ⌊a i + x⌋ ≤ G i ⌊a i + (km : ℝ)⌋ :=
        hi_mono (Int.floor_mono (by rw [hkm_cast]; linarith))
      have hZ_neg_m := hi_Z km (Finset.mem_Icc.mpr ⟨le_rfl, by dsimp [km]; omega⟩)
      have harg_le : (⌊a i + (km : ℝ)⌋ : ℝ) - a i ≤ r₁ := by
        linarith [Int.floor_le (a i + (km : ℝ)), hkm_cast, hm_lo.le]
      have hφ_neg_m : φ ((⌊a i + (km : ℝ)⌋ : ℝ) - a i) < u + η := hr₁ _ harg_le
      have hφ_x : φ ((⌊a i + x⌋ : ℝ) - a i) < u + η :=
        hr₁ _ (by linarith [Int.floor_le (a i + x), hx_lo, hm_lo.le])
      have hZ_neg_hi : G i ⌊a i + (km : ℝ)⌋ - φ ((⌊a i + (km : ℝ)⌋ : ℝ) - a i) < η :=
        (abs_lt.mp hZ_neg_m).2
      exact abs_sub_le_iff.mpr
        ⟨by linarith [hφ_lo ((⌊a i + x⌋ : ℝ) - a i)], by linarith [(hi_bdd ⌊a i + x⌋).1]⟩
    · by_cases hx_hi : (m : ℝ) ≤ x
      · have hG_ge : G i ⌊a i + ((m : ℤ) : ℝ)⌋ ≤ G i ⌊a i + x⌋ :=
          hi_mono (Int.floor_mono (by push_cast; linarith))
        have hZ_pos_m := hi_Z (m : ℤ) (Finset.mem_Icc.mpr ⟨by omega, le_rfl⟩)
        have harg_ge : r₂ ≤ (⌊a i + ((m : ℤ) : ℝ)⌋ : ℝ) - a i := by
          have hfl := Int.lt_floor_add_one (a i + ((m : ℤ) : ℝ)); push_cast at hfl ⊢; linarith
        have hφ_pos_m : v - η < φ ((⌊a i + ((m : ℤ) : ℝ)⌋ : ℝ) - a i) := hr₂ _ harg_ge
        have hφ_x : v - η < φ ((⌊a i + x⌋ : ℝ) - a i) :=
          hr₂ _ (by linarith [Int.lt_floor_add_one (a i + x), hx_hi, hm_hi.le])
        have hZ_pos_lo : -η < G i ⌊a i + ((m : ℤ) : ℝ)⌋ - φ ((⌊a i + ((m : ℤ) : ℝ)⌋ : ℝ) - a i) :=
          (abs_lt.mp hZ_pos_m).1
        exact abs_sub_le_iff.mpr
          ⟨by linarith [(hi_bdd ⌊a i + x⌋).2], by linarith [hφ_hi ((⌊a i + x⌋ : ℝ) - a i)]⟩
      · push Not at hx_lo hx_hi
        have hmem : |G i ⌊a i + x⌋ - φ ((⌊a i + x⌋ : ℝ) - a i)| ∈
            (fun k : ℤ ↦ |G i ⌊a i + (k : ℝ)⌋ - φ ((⌊a i + (k : ℝ)⌋ : ℝ) - a i)|) ''
              Icc (-(m : ℤ)) (m : ℤ) := by
          rw [← image_Icc_nat_floor_eq_image_int
            (fun z : ℤ ↦ |G i z - φ ((z : ℝ) - a i)|) (a i) m]
          exact ⟨x, ⟨hx_lo.le, hx_hi.le⟩, rfl⟩
        rcases hmem with ⟨k, hk, hEq⟩
        rw [← hEq]
        exact (hi_Z k (Finset.mem_Icc.mpr hk)).le.trans (by linarith)
  have hnn : 0 ≤ sSup (range fun x : ℝ ↦ |G i ⌊a i + x⌋ - φ ((⌊a i + x⌋ : ℝ) - a i)|) :=
    Real.sSup_nonneg (by rintro _ ⟨x, rfl⟩; exact abs_nonneg _)
  have hle : sSup (range fun x : ℝ ↦ |G i ⌊a i + x⌋ - φ ((⌊a i + x⌋ : ℝ) - a i)|) ≤ 2 * η :=
    csSup_le (range_nonempty _) (by rintro _ ⟨x, rfl⟩; exact hpoint_all x)
  rw [Real.dist_eq, sub_zero, abs_of_nonneg hnn]
  dsimp [η] at hle
  linarith

/-- **Decreasing Lattice Ceiling Oscillation Upgrade**: let $(G_i)_{i \in \iota}$ be functions
$\mathbb{Z} \to \mathbb{R}$, $(b_i)_{i \in \iota}$ be real shifts, and
$\phi : \mathbb{R} \to \mathbb{R}$ be antitone with $\lim_{x \to -\infty} \phi(x) = v$ and
$\lim_{x \to +\infty} \phi(x) = u$. If eventually $G_i$ is antitone and valued in $[u, v]$, and
$|G_i(\lceil b_i + k \rceil) - \phi(\lceil b_i + k \rceil - b_i)| \to 0$ along $l$ for every
$k \in \mathbb{Z}$, then
$\sup_{x \in \mathbb{R}} |G_i(\lceil b_i + x \rceil) - \phi(\lceil b_i + x \rceil - b_i)| \to 0$
along $l$. -/
theorem tendsto_sSup_ceil_osc_of_antitone {ι : Type*} {l : Filter ι} {G : ι → ℤ → ℝ}
    {b : ι → ℝ} {φ : ℝ → ℝ} {u v : ℝ} (hG_anti : ∀ᶠ i in l, Antitone (G i))
    (hG_bdd : ∀ᶠ i in l, ∀ k : ℤ, G i k ∈ Icc u v) (hφ_anti : Antitone φ)
    (hφ_bot : Tendsto φ atBot (𝓝 v)) (hφ_top : Tendsto φ atTop (𝓝 u))
    (hpoint : ∀ k : ℤ, Tendsto (fun i ↦ |G i ⌈b i + (k : ℝ)⌉ - φ ((⌈b i + (k : ℝ)⌉ : ℝ) - b i)|)
      l (𝓝 0)) :
    Tendsto (fun i ↦ sSup (range fun x : ℝ ↦ |G i ⌈b i + x⌉ - φ ((⌈b i + x⌉ : ℝ) - b i)|))
      l (𝓝 0) := by
  let G' : ι → ℤ → ℝ := fun i k ↦ G i (-k)
  let a' : ι → ℝ := fun i ↦ -b i
  let φ' : ℝ → ℝ := fun x ↦ φ (-x)
  have hceil_eq (i : ι) (y : ℝ) :
      |G' i ⌊a' i + y⌋ - φ' ((⌊a' i + y⌋ : ℝ) - a' i)| =
        |G i ⌈b i + (-y)⌉ - φ ((⌈b i + (-y)⌉ : ℝ) - b i)| := by
    have hfl : -⌊-b i + y⌋ = ⌈b i + (-y)⌉ := by
      rw [← Int.ceil_neg, neg_add_rev, neg_neg, add_comm]
    have hfl' : ⌊-b i + y⌋ = -⌈b i + (-y)⌉ := by omega
    dsimp [G', φ', a']
    rw [hfl, hfl', Int.cast_neg]
    have hsub : -(-((⌈b i + -y⌉ : ℤ) : ℝ) - -b i) = (⌈b i + -y⌉ : ℝ) - b i := by ring
    rw [hsub]
  have hmain := tendsto_sSup_floor_osc_of_monotone (G := G') (a := a') (φ := φ') (u := u) (v := v)
    (hG_anti.mono fun _ hi _ _ hjk ↦ hi (neg_le_neg hjk))
    (hG_bdd.mono fun _ hi k ↦ hi (-k))
    (fun _ _ hxy ↦ hφ_anti (neg_le_neg hxy))
    (hφ_top.comp tendsto_neg_atBot_atTop) (hφ_bot.comp tendsto_neg_atTop_atBot)
    (fun k ↦ by simpa only [hceil_eq _ (k : ℝ), ← Int.cast_neg] using hpoint (-k))
  refine hmain.congr fun i ↦ congrArg sSup ?_
  ext z
  exact ⟨fun ⟨y, hy⟩ ↦ ⟨-y, hy ▸ (hceil_eq i y).symm⟩,
    fun ⟨x, hx⟩ ↦ ⟨-x, hx ▸ by simpa only [neg_neg] using hceil_eq i (-x)⟩⟩

/-- **Decreasing Lattice Strict-Floor Oscillation Upgrade**: let $(G_i)_{i \in \iota}$ be functions
$\mathbb{Z} \to \mathbb{R}$, $(b_i)_{i \in \iota}$ be real shifts, and
$\phi : \mathbb{R} \to \mathbb{R}$ be antitone with $\lim_{x \to -\infty} \phi(x) = v$ and
$\lim_{x \to +\infty} \phi(x) = u$. If eventually $G_i$ is antitone and valued in $[u, v]$, and
$|G_i(\lfloor b_i + k \rfloor + 1) - \phi(\lfloor b_i + k \rfloor - b_i)| \to 0$ along $l$ for every
$k \in \mathbb{Z}$, then
$\sup_{x \in \mathbb{R}} |G_i(\lfloor b_i + x \rfloor + 1) - \phi(\lfloor b_i + x \rfloor - b_i)|
\to 0$ along $l$. -/
theorem tendsto_sSup_floor_add_one_osc_of_antitone {ι : Type*} {l : Filter ι} {G : ι → ℤ → ℝ}
    {b : ι → ℝ} {φ : ℝ → ℝ} {u v : ℝ} (hG_anti : ∀ᶠ i in l, Antitone (G i))
    (hG_bdd : ∀ᶠ i in l, ∀ k : ℤ, G i k ∈ Icc u v) (hφ_anti : Antitone φ)
    (hφ_bot : Tendsto φ atBot (𝓝 v)) (hφ_top : Tendsto φ atTop (𝓝 u))
    (hpoint : ∀ k : ℤ,
      Tendsto (fun i ↦ |G i (⌊b i + (k : ℝ)⌋ + 1) - φ ((⌊b i + (k : ℝ)⌋ : ℝ) - b i)|) l (𝓝 0)) :
    Tendsto (fun i ↦ sSup (range fun x : ℝ ↦ |G i (⌊b i + x⌋ + 1) - φ ((⌊b i + x⌋ : ℝ) - b i)|))
      l (𝓝 0) := by
  have hmain := tendsto_sSup_floor_osc_of_monotone
    (G := fun i k ↦ -G i (k + 1)) (a := b) (φ := fun x ↦ -φ x) (u := -v) (v := -u)
    (hG_anti.mono fun _ hi _ _ hjk ↦ neg_le_neg (hi (by omega)))
    (hG_bdd.mono fun _ hi k ↦ ⟨neg_le_neg (hi (k + 1)).2, neg_le_neg (hi (k + 1)).1⟩)
    (fun _ _ hxy ↦ neg_le_neg (hφ_anti hxy)) hφ_bot.neg hφ_top.neg
    (fun k ↦ by simpa only [neg_sub_neg, abs_sub_comm] using hpoint k)
  exact hmain.congr fun i ↦ by simp only [neg_sub_neg, abs_sub_comm]

/-- **Ceiling-versus-Floor Jump Obstruction**: for any $G : \mathbb{Z} \to \mathbb{R}$,
$\phi : \mathbb{R} \to \mathbb{R}$, real shift $b \in \mathbb{R}$, and integer $k \in \mathbb{Z}$,
if $x \mapsto |G(\lceil b + x \rceil) - \phi(x - \{b + x\})|$ is bounded above on $\mathbb{R}$, then
$|G(k) - G(k + 1)| \le 2 \sup_{x \in \mathbb{R}} |G(\lceil b + x \rceil) - \phi(x - \{b + x\})|$.
Thus pairing ceiling evaluation $\lceil b + x \rceil$ with floor fractional centring
$x - \{b + x\} = \lfloor b + x \rfloor - b$ bounds every adjacent jump of $G$ by twice the uniform
oscillation error. -/
theorem abs_sub_succ_le_two_mul_sSup_ceil_osc (G : ℤ → ℝ) (φ : ℝ → ℝ) (b : ℝ) (k : ℤ)
    (hbdd : BddAbove (range fun x : ℝ ↦ |G ⌈b + x⌉ - φ (x - Int.fract (b + x))|)) :
    |G k - G (k + 1)| ≤
      2 * sSup (range fun x : ℝ ↦ |G ⌈b + x⌉ - φ (x - Int.fract (b + x))|) := by
  let x₁ : ℝ := (k : ℝ) - b
  let x₂ : ℝ := (k : ℝ) + 1 / 2 - b
  have hbx₁ : b + x₁ = (k : ℝ) := by dsimp [x₁]; ring
  have hbx₂ : b + x₂ = (k : ℝ) + 1 / 2 := by dsimp [x₂]; ring
  have hceil₁ : ⌈b + x₁⌉ = k := by rw [hbx₁, Int.ceil_intCast]
  have hceil₂ : ⌈b + x₂⌉ = k + 1 := by
    rw [hbx₂]; exact Int.ceil_eq_iff.mpr ⟨by push_cast; norm_num, by push_cast; norm_num⟩
  have harg₁ : x₁ - Int.fract (b + x₁) = (k : ℝ) - b := by
    rw [← cast_floor_add_sub_eq, hbx₁, Int.floor_intCast]
  have harg₂ : x₂ - Int.fract (b + x₂) = (k : ℝ) - b := by
    have hfl : ⌊(k : ℝ) + 1 / 2⌋ = k := Int.floor_eq_iff.mpr ⟨by norm_num, by norm_num⟩
    rw [← cast_floor_add_sub_eq, hbx₂, hfl]
  have hle₁ : |G k - φ ((k : ℝ) - b)| ≤
      sSup (range fun x : ℝ ↦ |G ⌈b + x⌉ - φ (x - Int.fract (b + x))|) := by
    simpa only [hceil₁, harg₁] using le_csSup hbdd ⟨x₁, rfl⟩
  have hle₂ : |G (k + 1) - φ ((k : ℝ) - b)| ≤
      sSup (range fun x : ℝ ↦ |G ⌈b + x⌉ - φ (x - Int.fract (b + x))|) := by
    simpa only [hceil₂, harg₂] using le_csSup hbdd ⟨x₂, rfl⟩
  have htri : |G k - G (k + 1)| ≤ |G k - φ ((k : ℝ) - b)| + |G (k + 1) - φ ((k : ℝ) - b)| := by
    have hsplit : G k - G (k + 1) = (G k - φ ((k : ℝ) - b)) - (G (k + 1) - φ ((k : ℝ) - b)) := by
      ring
    rw [hsplit]
    exact abs_sub _ _
  linarith

end LatticeOscillationUpgrade

/-! ### Piecewise-Continuous Functions and Sub-Exponential Growth -/

section PiecewiseContinuousAndSubexpGrowth

open Filter MeasureTheory Set
open scoped Topology

/-- A function $f : \mathbb{R} \to \mathbb{R}$ is **piecewise continuous** if on every compact
interval $[a, b] \subseteq \mathbb{R}$, $|f|$ is bounded above on $[a, b]$ and there exists a
finite subset $s \subseteq \mathbb{R}$ such that $f$ is continuous on $[a, b] \setminus s$. -/
def IsPiecewiseContinuous (f : ℝ → ℝ) : Prop :=
  ∀ a b : ℝ, BddAbove ((fun x ↦ |f x|) '' Set.Icc a b) ∧
    ∃ s : Finset ℝ, ContinuousOn f (Set.Icc a b \ ↑s)

/-- Characterization of `ProbabilityTheory.IsPiecewiseContinuous` by local boundedness and
continuity outside finitely many points on every closed interval $[a, b]$. -/
@[simp, grind =]
theorem isPiecewiseContinuous_iff {f : ℝ → ℝ} :
    IsPiecewiseContinuous f ↔ ∀ a b : ℝ, BddAbove ((fun x ↦ |f x|) '' Icc a b) ∧
      ∃ s : Finset ℝ, ContinuousOn f (Icc a b \ ↑s) :=
  Iff.rfl

/-- If $f : \mathbb{R} \to \mathbb{R}$ is piecewise continuous, then $|f|$ is bounded above on
every closed interval $[a, b]$. -/
theorem IsPiecewiseContinuous.bddAbove_image_abs_Icc {f : ℝ → ℝ} (hf : IsPiecewiseContinuous f)
    (a b : ℝ) : BddAbove ((fun x ↦ |f x|) '' Icc a b) :=
  (hf a b).1

/-- Every continuous function $f : \mathbb{R} \to \mathbb{R}$ is piecewise continuous. -/
theorem IsPiecewiseContinuous.of_continuous {f : ℝ → ℝ} (hf : Continuous f) :
    IsPiecewiseContinuous f := fun a b ↦
  ⟨(isCompact_Icc.image hf.abs).bddAbove, ∅, by simpa using hf.continuousOn⟩

/-- Piecewise-continuous functions on $\mathbb{R}$ are closed under pointwise addition. -/
theorem IsPiecewiseContinuous.add {f g : ℝ → ℝ} (hf : IsPiecewiseContinuous f)
    (hg : IsPiecewiseContinuous g) : IsPiecewiseContinuous (fun x ↦ f x + g x) := by
  classical
  intro a b
  obtain ⟨⟨Mf, hMf⟩, sf, hcf⟩ := hf a b
  obtain ⟨⟨Mg, hMg⟩, sg, hcg⟩ := hg a b
  refine ⟨⟨Mf + Mg, ?_⟩, sf ∪ sg,
    (hcf.mono (sdiff_subset_sdiff_right (Finset.coe_subset.mpr Finset.subset_union_left))).add
      (hcg.mono (sdiff_subset_sdiff_right (Finset.coe_subset.mpr Finset.subset_union_right)))⟩
  rintro _ ⟨x, hx, rfl⟩
  exact (abs_add_le (f x) (g x)).trans (add_le_add (hMf ⟨x, hx, rfl⟩) (hMg ⟨x, hx, rfl⟩))

/-- Piecewise-continuous functions on $\mathbb{R}$ are closed under scalar multiplication. -/
theorem IsPiecewiseContinuous.const_mul {f : ℝ → ℝ} (c : ℝ) (hf : IsPiecewiseContinuous f) :
    IsPiecewiseContinuous (fun x ↦ c * f x) := by
  intro a b
  obtain ⟨⟨Mf, hMf⟩, sf, hcf⟩ := hf a b
  refine ⟨⟨|c| * max 0 Mf, ?_⟩, sf, continuousOn_const.mul hcf⟩
  rintro _ ⟨x, hx, rfl⟩
  dsimp only
  rw [abs_mul]
  exact mul_le_mul_of_nonneg_left ((hMf ⟨x, hx, rfl⟩).trans (le_max_right 0 Mf)) (abs_nonneg c)

/-- Piecewise-continuous functions on $\mathbb{R}$ are closed under pointwise negation. -/
theorem IsPiecewiseContinuous.neg {f : ℝ → ℝ} (hf : IsPiecewiseContinuous f) :
    IsPiecewiseContinuous (fun x ↦ -f x) := by
  simpa using hf.const_mul (-1)

/-- Piecewise-continuous functions on $\mathbb{R}$ are closed under pointwise subtraction. -/
theorem IsPiecewiseContinuous.sub {f g : ℝ → ℝ} (hf : IsPiecewiseContinuous f)
    (hg : IsPiecewiseContinuous g) : IsPiecewiseContinuous (fun x ↦ f x - g x) := by
  simpa [sub_eq_add_neg] using hf.add hg.neg

/-- For every threshold $x_0 \in \mathbb{R}$, the lower half-line indicator
$\mathbf{1}_{(-\infty, x_0]}$ is piecewise continuous. -/
theorem isPiecewiseContinuous_indicator_Iic (x₀ : ℝ) :
    IsPiecewiseContinuous ((Iic x₀).indicator (1 : ℝ → ℝ)) := by
  intro a b
  refine ⟨⟨1, ?_⟩, {x₀}, fun y hy ↦ ?_⟩
  · rintro _ ⟨y, -, rfl⟩
    by_cases h : y ∈ Iic x₀ <;> simp [h]
  · have hy_ne : y ≠ x₀ := by simpa using hy.2
    rcases lt_or_gt_of_ne hy_ne with hlt | hgt
    · refine (continuousWithinAt_const (b := (1 : ℝ))).congr_of_eventuallyEq ?_ (by simp [hlt.le])
      filter_upwards [nhdsWithin_le_nhds (Iio_mem_nhds hlt)] with z hz
      simp [le_of_lt hz]
    · refine (continuousWithinAt_const (b := (0 : ℝ))).congr_of_eventuallyEq ?_
        (by simp [not_le.mpr hgt])
      filter_upwards [nhdsWithin_le_nhds (Ioi_mem_nhds hgt)] with z hz
      simp [not_le.mpr hz]

/-- For every threshold $x_0 \in \mathbb{R}$, the upper half-line indicator
$\mathbf{1}_{[x_0, \infty)}$ is piecewise continuous. -/
theorem isPiecewiseContinuous_indicator_Ici (x₀ : ℝ) :
    IsPiecewiseContinuous ((Ici x₀).indicator (1 : ℝ → ℝ)) := by
  intro a b
  refine ⟨⟨1, ?_⟩, {x₀}, fun y hy ↦ ?_⟩
  · rintro _ ⟨y, -, rfl⟩
    by_cases h : y ∈ Ici x₀ <;> simp [h]
  · have hy_ne : y ≠ x₀ := by simpa using hy.2
    rcases lt_or_gt_of_ne hy_ne with hlt | hgt
    · refine (continuousWithinAt_const (b := (0 : ℝ))).congr_of_eventuallyEq ?_
        (by simp [not_le.mpr hlt])
      filter_upwards [nhdsWithin_le_nhds (Iio_mem_nhds hlt)] with z hz
      simp [not_le.mpr hz]
    · refine (continuousWithinAt_const (b := (1 : ℝ))).congr_of_eventuallyEq ?_ (by simp [hgt.le])
      filter_upwards [nhdsWithin_le_nhds (Ioi_mem_nhds hgt)] with z hz
      simp [le_of_lt hz]

/-- Every piecewise-continuous function $f : \mathbb{R} \to \mathbb{R}$ is Borel measurable. -/
theorem IsPiecewiseContinuous.measurable {f : ℝ → ℝ} (hf : IsPiecewiseContinuous f) :
    Measurable f := by
  intro U hU
  have hcov : f ⁻¹' U = ⋃ n : ℕ, (f ⁻¹' U) ∩ Icc (-(n : ℝ) - 1) ((n : ℝ) + 1) := by
    ext x
    simp only [mem_preimage, mem_iUnion, mem_inter_iff, mem_Icc]
    refine ⟨fun hx ↦ ?_, fun ⟨_, hx, _⟩ ↦ hx⟩
    obtain ⟨n, hn⟩ := exists_nat_ge |x|
    exact ⟨n, hx, by linarith [neg_abs_le x], by linarith [le_abs_self x]⟩
  rw [hcov]
  refine MeasurableSet.iUnion fun n ↦ ?_
  obtain ⟨_, s, hcont⟩ := hf (-(n : ℝ) - 1) ((n : ℝ) + 1)
  let D : Set ℝ := Icc (-(n : ℝ) - 1) ((n : ℝ) + 1) \ ↑s
  have hD_meas : MeasurableSet D := measurableSet_Icc.diff s.measurableSet
  have hsplit : (f ⁻¹' U) ∩ Icc (-(n : ℝ) - 1) ((n : ℝ) + 1) =
      ((f ⁻¹' U) ∩ D) ∪ ((f ⁻¹' U) ∩ (Icc (-(n : ℝ) - 1) ((n : ℝ) + 1) ∩ ↑s)) := by
    ext x; simp only [D, mem_inter_iff, mem_union, Set.mem_sdiff]; tauto
  rw [hsplit]
  refine MeasurableSet.union ?_ ?_
  · have hmeas_dom : Measurable (D.domRestrict f) :=
      (continuousOn_iff_continuous_domRestrict.mp hcont).measurable
    have hsub := hD_meas.subtype_image (hmeas_dom hU)
    convert hsub using 1
    ext x
    simp only [mem_inter_iff, mem_preimage, mem_image, Subtype.exists, domRestrict_apply]
    exact ⟨fun ⟨hxU, hxD⟩ ↦ ⟨x, hxD, hxU, rfl⟩, fun ⟨y, hyD, hyU, hyeq⟩ ↦ hyeq ▸ ⟨hyU, hyD⟩⟩
  · exact ((s.finite_toSet.subset inter_subset_right).subset inter_subset_right).measurableSet

/-- Every piecewise-continuous function $f : \mathbb{R} \to \mathbb{R}$ is $\mu$-almost everywhere
strongly measurable with respect to every Borel measure $\mu$ on $\mathbb{R}$. -/
theorem IsPiecewiseContinuous.aestronglyMeasurable {f : ℝ → ℝ} (hf : IsPiecewiseContinuous f)
    {μ : Measure ℝ} : AEStronglyMeasurable f μ :=
  hf.measurable.aestronglyMeasurable

/-- Non-vacuity witness for `ProbabilityTheory.IsPiecewiseContinuous`: there exists a
piecewise-continuous function on $\mathbb{R}$ that is not continuous. -/
theorem exists_isPiecewiseContinuous_not_continuous :
    ∃ f : ℝ → ℝ, IsPiecewiseContinuous f ∧ ¬ Continuous f := by
  refine ⟨(Iic (0 : ℝ)).indicator (1 : ℝ → ℝ), isPiecewiseContinuous_indicator_Iic 0, fun hc ↦ ?_⟩
  have hlim : Tendsto ((Iic (0 : ℝ)).indicator (1 : ℝ → ℝ)) (𝓝[>] 0) (𝓝 1) := by
    simpa using (hc.continuousAt (x := (0 : ℝ))).tendsto.mono_left nhdsWithin_le_nhds
  have hzero : Tendsto ((Iic (0 : ℝ)).indicator (1 : ℝ → ℝ)) (𝓝[>] 0) (𝓝 0) :=
    tendsto_const_nhds.congr' (eventually_nhdsWithin_iff.mpr (Eventually.of_forall fun x hx ↦ by
      simp [not_le.mpr (mem_Ioi.mp hx)]))
  exact one_ne_zero (tendsto_nhds_unique hlim hzero)

/-- Non-tautology witness for `ProbabilityTheory.IsPiecewiseContinuous`: the reciprocal
$x \mapsto x^{-1}$ is not piecewise continuous on $\mathbb{R}$. -/
theorem exists_not_isPiecewiseContinuous : ∃ f : ℝ → ℝ, ¬ IsPiecewiseContinuous f := by
  refine ⟨fun x : ℝ ↦ x⁻¹, fun hf ↦ ?_⟩
  obtain ⟨M, hM⟩ := (hf 0 1).1
  obtain ⟨n, hn⟩ := exists_nat_gt (max M 1)
  have hn_pos : (0 : ℝ) < (n : ℝ) + 1 := by positivity
  have hx_mem : ((n : ℝ) + 1)⁻¹ ∈ Icc (0 : ℝ) 1 :=
    ⟨inv_nonneg.mpr hn_pos.le,
      inv_le_one_of_one_le₀ (by linarith [(le_max_right M 1).trans_lt hn])⟩
  have hle : |(((n : ℝ) + 1)⁻¹)⁻¹| ≤ M := hM ⟨((n : ℝ) + 1)⁻¹, hx_mem, rfl⟩
  rw [inv_inv, abs_of_pos hn_pos] at hle
  linarith [(le_max_left M 1).trans_lt hn]

/-- A function $f : \mathbb{R} \to \mathbb{R}$ has **sub-exponential growth** of rate
$\delta \in \mathbb{R}$ (`HasSubexpGrowthRate δ f`) if $f(x) / \exp(\delta |x|) \to 0$ both as
$x \to +\infty$ and as $x \to -\infty$. -/
def HasSubexpGrowthRate (δ : ℝ) (f : ℝ → ℝ) : Prop :=
  Filter.Tendsto (fun x : ℝ ↦ f x / Real.exp (δ * |x|)) Filter.atTop (nhds 0) ∧
    Filter.Tendsto (fun x : ℝ ↦ f x / Real.exp (δ * |x|)) Filter.atBot (nhds 0)

/-- Two-sided limit characterization of `ProbabilityTheory.HasSubexpGrowthRate`. -/
@[simp, grind =]
theorem hasSubexpGrowthRate_iff {δ : ℝ} {f : ℝ → ℝ} :
    HasSubexpGrowthRate δ f ↔
      Tendsto (fun x : ℝ ↦ f x / Real.exp (δ * |x|)) atTop (𝓝 0) ∧
        Tendsto (fun x : ℝ ↦ f x / Real.exp (δ * |x|)) atBot (𝓝 0) :=
  Iff.rfl

/-- Equivalence between `ProbabilityTheory.HasSubexpGrowthRate` and convergence along
`atTop ⊔ atBot`. -/
theorem hasSubexpGrowthRate_iff_tendsto_sup {δ : ℝ} {f : ℝ → ℝ} :
    HasSubexpGrowthRate δ f ↔
      Tendsto (fun x : ℝ ↦ f x / Real.exp (δ * |x|)) (atTop ⊔ atBot) (𝓝 0) :=
  tendsto_sup.symm

/-- Upper-tail decay $f(x) / \exp(\delta |x|) \to 0$ as $x \to +\infty$ from
`ProbabilityTheory.HasSubexpGrowthRate`. -/
theorem HasSubexpGrowthRate.tendsto_atTop {δ : ℝ} {f : ℝ → ℝ} (hf : HasSubexpGrowthRate δ f) :
    Tendsto (fun x : ℝ ↦ f x / Real.exp (δ * |x|)) atTop (𝓝 0) :=
  hf.1

/-- Lower-tail decay $f(x) / \exp(\delta |x|) \to 0$ as $x \to -\infty$ from
`ProbabilityTheory.HasSubexpGrowthRate`. -/
theorem HasSubexpGrowthRate.tendsto_atBot {δ : ℝ} {f : ℝ → ℝ} (hf : HasSubexpGrowthRate δ f) :
    Tendsto (fun x : ℝ ↦ f x / Real.exp (δ * |x|)) atBot (𝓝 0) :=
  hf.2

/-- The zero function has sub-exponential growth of every real rate $\delta \in \mathbb{R}$. -/
theorem HasSubexpGrowthRate.zero (δ : ℝ) : HasSubexpGrowthRate δ (0 : ℝ → ℝ) := by
  simp [HasSubexpGrowthRate]

/-- Functions of sub-exponential growth of rate $\delta$ are closed under pointwise addition. -/
theorem HasSubexpGrowthRate.add {δ : ℝ} {f g : ℝ → ℝ} (hf : HasSubexpGrowthRate δ f)
    (hg : HasSubexpGrowthRate δ g) : HasSubexpGrowthRate δ (fun x ↦ f x + g x) := by
  rw [hasSubexpGrowthRate_iff_tendsto_sup] at hf hg ⊢
  simpa [add_div] using hf.add hg

/-- Functions of sub-exponential growth of rate $\delta$ are closed under scalar multiplication. -/
theorem HasSubexpGrowthRate.const_mul {δ : ℝ} (c : ℝ) {f : ℝ → ℝ} (hf : HasSubexpGrowthRate δ f) :
    HasSubexpGrowthRate δ (fun x ↦ c * f x) := by
  rw [hasSubexpGrowthRate_iff_tendsto_sup] at hf ⊢
  simpa [mul_div_assoc] using hf.const_mul c

/-- Functions of sub-exponential growth of rate $\delta$ are closed under pointwise negation. -/
theorem HasSubexpGrowthRate.neg {δ : ℝ} {f : ℝ → ℝ} (hf : HasSubexpGrowthRate δ f) :
    HasSubexpGrowthRate δ (fun x ↦ -f x) := by
  simpa using hf.const_mul (-1)

/-- Functions of sub-exponential growth of rate $\delta$ are closed under pointwise subtraction. -/
theorem HasSubexpGrowthRate.sub {δ : ℝ} {f g : ℝ → ℝ} (hf : HasSubexpGrowthRate δ f)
    (hg : HasSubexpGrowthRate δ g) : HasSubexpGrowthRate δ (fun x ↦ f x - g x) := by
  simpa [sub_eq_add_neg] using hf.add hg.neg

/-- Monotonicity of `ProbabilityTheory.HasSubexpGrowthRate` in the rate parameter: if
$\delta \le \delta'$ and $f$ has sub-exponential growth of rate $\delta$, then $f$ has
sub-exponential growth of rate $\delta'$. -/
theorem HasSubexpGrowthRate.mono {δ δ' : ℝ} {f : ℝ → ℝ} (hδ : δ ≤ δ')
    (hf : HasSubexpGrowthRate δ f) :
    HasSubexpGrowthRate δ' f := by
  rw [hasSubexpGrowthRate_iff_tendsto_sup] at hf ⊢
  have hnorm : Tendsto (fun x ↦ ‖f x / Real.exp (δ * |x|)‖) (atTop ⊔ atBot) (𝓝 0) := by
    simpa using hf.norm
  refine squeeze_zero_norm (fun x ↦ ?_) hnorm
  rw [Real.norm_eq_abs, Real.norm_eq_abs, abs_div, abs_div, abs_of_pos (Real.exp_pos _),
    abs_of_pos (Real.exp_pos _)]
  exact div_le_div_of_nonneg_left (abs_nonneg _) (Real.exp_pos _)
    (Real.exp_le_exp.mpr (mul_le_mul_of_nonneg_right hδ (abs_nonneg x)))

/-- Every globally bounded function $f : \mathbb{R} \to \mathbb{R}$ has sub-exponential growth of
every positive rate $\delta > 0$. -/
theorem hasSubexpGrowthRate_of_bdd {δ : ℝ} (hδ : 0 < δ) {f : ℝ → ℝ} {C : ℝ}
    (hf : ∀ x : ℝ, |f x| ≤ C) : HasSubexpGrowthRate δ f := by
  have habs : Tendsto (fun x : ℝ ↦ |x|) (atTop ⊔ atBot) atTop :=
    tendsto_sup.mpr ⟨tendsto_abs_atTop_atTop, tendsto_abs_atBot_atTop⟩
  have hnorm_tendsto : Tendsto (fun x : ℝ ↦ C * Real.exp (-(δ * |x|))) (atTop ⊔ atBot) (𝓝 0) := by
    have hexp : Tendsto (fun x : ℝ ↦ Real.exp (-(δ * |x|))) (atTop ⊔ atBot) (𝓝 0) :=
      Real.tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp (habs.const_mul_atTop hδ))
    simpa using hexp.const_mul C
  rw [hasSubexpGrowthRate_iff_tendsto_sup]
  refine squeeze_zero_norm (fun x ↦ ?_) hnorm_tendsto
  rw [Real.norm_eq_abs, abs_div, abs_of_pos (Real.exp_pos _), div_eq_mul_inv, ← Real.exp_neg]
  exact mul_le_mul_of_nonneg_right (hf x) (Real.exp_nonneg _)

/-- For every $\delta > 0$ and $n \in \mathbb{N}$, the monomial $x \mapsto x^n$ has sub-exponential
growth of rate $\delta$. -/
theorem hasSubexpGrowthRate_pow {δ : ℝ} (hδ : 0 < δ) (n : ℕ) :
    HasSubexpGrowthRate δ (fun x : ℝ ↦ x ^ n) := by
  have habs : Tendsto (fun x : ℝ ↦ |x|) (atTop ⊔ atBot) atTop :=
    tendsto_sup.mpr ⟨tendsto_abs_atTop_atTop, tendsto_abs_atBot_atTop⟩
  have hscale : Tendsto (fun x : ℝ ↦ δ * |x|) (atTop ⊔ atBot) atTop :=
    habs.const_mul_atTop hδ
  have hlim : Tendsto (fun x : ℝ ↦ δ⁻¹ ^ n * ((δ * |x|) ^ n * Real.exp (-(δ * |x|))))
      (atTop ⊔ atBot) (𝓝 0) := by
    simpa using ((Real.tendsto_pow_mul_exp_neg_atTop_nhds_zero n).comp hscale).const_mul (δ⁻¹ ^ n)
  rw [hasSubexpGrowthRate_iff_tendsto_sup]
  refine squeeze_zero_norm (fun x ↦ ?_) hlim
  rw [Real.norm_eq_abs, abs_div, abs_pow, abs_of_pos (Real.exp_pos _), div_eq_mul_inv,
    ← Real.exp_neg, ← mul_assoc, ← mul_pow, ← mul_assoc, inv_mul_cancel₀ hδ.ne', one_mul]

/-- For every $\delta > 0$, the identity function $\mathrm{id} : \mathbb{R} \to \mathbb{R}$ has
sub-exponential growth of rate $\delta$. -/
theorem hasSubexpGrowthRate_id {δ : ℝ} (hδ : 0 < δ) : HasSubexpGrowthRate δ id := by
  simpa using hasSubexpGrowthRate_pow hδ 1

/-- Non-vacuity witness for `ProbabilityTheory.HasSubexpGrowthRate`: for every $\delta > 0$, there
exists an unbounded piecewise-continuous function on $\mathbb{R}$ with sub-exponential growth of
rate $\delta$. -/
theorem exists_hasSubexpGrowthRate_not_bdd {δ : ℝ} (hδ : 0 < δ) :
    ∃ f : ℝ → ℝ, IsPiecewiseContinuous f ∧ HasSubexpGrowthRate δ f ∧
      ¬ BddAbove (range fun x : ℝ ↦ |f x|) := by
  refine ⟨id, IsPiecewiseContinuous.of_continuous continuous_id, hasSubexpGrowthRate_id hδ, ?_⟩
  rintro ⟨M, hM⟩
  have hle : |max M 0 + 1| ≤ M := hM ⟨max M 0 + 1, rfl⟩
  rw [abs_of_pos (by positivity)] at hle
  linarith [le_max_left M 0]

/-- Non-tautology witness for `ProbabilityTheory.HasSubexpGrowthRate`: the exponential function
$\exp : \mathbb{R} \to \mathbb{R}$ does not have sub-exponential growth of rate $1$. -/
theorem exists_not_hasSubexpGrowthRate : ∃ f : ℝ → ℝ, ¬ HasSubexpGrowthRate 1 f := by
  refine ⟨Real.exp, fun hf ↦ ?_⟩
  have htop := hf.tendsto_atTop
  have heq : (fun x : ℝ ↦ Real.exp x / Real.exp (1 * |x|)) =ᶠ[atTop] fun _ : ℝ ↦ (1 : ℝ) := by
    filter_upwards [eventually_ge_atTop (0 : ℝ)] with x hx
    rw [one_mul, abs_of_nonneg hx, div_self (Real.exp_pos x).ne']
  exact one_ne_zero (tendsto_nhds_unique (tendsto_const_nhds.congr' heq.symm) htop)

/-- Global exponential envelope for piecewise-continuous functions of sub-exponential growth: if
$f$ is piecewise continuous and has sub-exponential growth of rate $\delta \in \mathbb{R}$, then
there exists $B \ge 0$ such that $|f(x)| \le B \exp(\delta |x|)$ for all $x \in \mathbb{R}$. -/
theorem IsPiecewiseContinuous.exists_abs_le_mul_exp {f : ℝ → ℝ} (hf_pc : IsPiecewiseContinuous f)
    {δ : ℝ} (hf_sub : HasSubexpGrowthRate δ f) :
    ∃ B ≥ 0, ∀ x : ℝ, |f x| ≤ B * Real.exp (δ * |x|) := by
  have htop := Metric.tendsto_nhds.mp hf_sub.tendsto_atTop 1 zero_lt_one
  have hbot := Metric.tendsto_nhds.mp hf_sub.tendsto_atBot 1 zero_lt_one
  obtain ⟨R₁, hR₁⟩ := eventually_atTop.mp htop
  obtain ⟨R₂, hR₂⟩ := eventually_atBot.mp hbot
  let R : ℝ := max (|R₁| + 1) (|R₂| + 1)
  obtain ⟨M, hM⟩ := hf_pc.bddAbove_image_abs_Icc (-R) R
  let M' : ℝ := max 0 M * Real.exp (|δ| * R)
  refine ⟨max 1 M', by positivity, fun x ↦ ?_⟩
  by_cases hxR : |x| ≤ R
  · have hfx_M : |f x| ≤ max 0 M := (hM ⟨x, abs_le.mp hxR, rfl⟩).trans (le_max_right 0 M)
    have hexp_ge : 1 ≤ Real.exp (|δ| * R) * Real.exp (δ * |x|) := by
      rw [← Real.exp_add]
      refine Real.one_le_exp ?_
      have h1 : -(|δ| * |x|) ≤ δ * |x| := by
        rw [← neg_mul]; exact mul_le_mul_of_nonneg_right (neg_abs_le δ) (abs_nonneg x)
      linarith [mul_le_mul_of_nonneg_left hxR (abs_nonneg δ)]
    calc |f x| ≤ max 0 M * 1 := by rw [mul_one]; exact hfx_M
      _ ≤ max 0 M * (Real.exp (|δ| * R) * Real.exp (δ * |x|)) :=
          mul_le_mul_of_nonneg_left hexp_ge (le_max_left 0 M)
      _ = M' * Real.exp (δ * |x|) := by dsimp [M']; ring
      _ ≤ max 1 M' * Real.exp (δ * |x|) :=
          mul_le_mul_of_nonneg_right (le_max_right 1 M') (Real.exp_nonneg _)
  · push Not at hxR
    have hratio : |f x| / Real.exp (δ * |x|) ≤ 1 := by
      rcases le_total 0 x with hx0 | hx0
      · have hxR' := (le_max_left (|R₁| + 1) (|R₂| + 1)).trans_lt hxR
        rw [abs_of_nonneg hx0] at hxR'
        have h := hR₁ x (by linarith [le_abs_self R₁])
        rw [Real.dist_eq, sub_zero, abs_div, abs_of_pos (Real.exp_pos _)] at h
        exact h.le
      · have hxR' := (le_max_right (|R₁| + 1) (|R₂| + 1)).trans_lt hxR
        rw [abs_of_nonpos hx0] at hxR'
        have h := hR₂ x (by linarith [neg_abs_le R₂])
        rw [Real.dist_eq, sub_zero, abs_div, abs_of_pos (Real.exp_pos _)] at h
        exact h.le
    have hfx : |f x| ≤ 1 * Real.exp (δ * |x|) := (div_le_iff₀ (Real.exp_pos _)).mp hratio
    exact hfx.trans (mul_le_mul_of_nonneg_right (le_max_left 1 M') (Real.exp_nonneg _))

end PiecewiseContinuousAndSubexpGrowth

end ProbabilityTheory
