module
public import Asymptotics.Families.SkewTHalfQuantile
public import Asymptotics.Families.LeftEMGEdgeSample
import Mathlib.Probability.Independence.InfinitePi

set_option linter.style.header false

/-! # Half-Student observations from exponential spacings

The cumulative hazard sends the half-Student law to the unit exponential.
Applying its inverse to the ordered exponential race gives the exact sample
law for symmetric statistics. In units of the boundary density the inverse
has derivative one at zero. This transfers an early upper gap
bound and the fixed-index limits. A lower bound on the transformed depths gives
uniform control of the remaining terms in the smoothing penalty.

## Deviations

Equality in law applies to permutation-invariant statistics. The gap bounds
and limits are pathwise on the spacing coupling.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.SkewTHalfRace
open SkewTHalfQuantile
open HalfStudentFiniteTruth (Q)
open Twopiece4ExponentialRace Twopiece4GedPathLaw Twopiece4GedProfilePath
open Twopiece4GedRaceConvergence Twopiece4UniformSoftmin

noncomputable def obs (b τ : ℝ) (n : ℕ) (x : ℕ → ℝ) (i : Fin n) :=
  invClock b τ (arrivals n (1 / (n : ℝ)) (fun j ↦ x j.val) i / n)

variable {n : ℕ} {b τ : ℝ} {x : ℕ → ℝ}
variable {E : Type*} [MeasurableSpace E]
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem obs_measurable (hb : 0 < b) (hτ : τ ∈ Icc (0 : ℝ) 1) (n : ℕ) : Measurable (obs b τ n) := by
  have hm : Measurable (fun x : ℕ → ℝ ↦ fun j : Fin n ↦ x j.val) :=
    Measurable.of_eval fun i ↦ measurable_pi_apply i.val
  exact Measurable.of_eval fun i ↦ (invClock_measurable hb hτ).comp
    (((measurable_pi_apply i).comp ((arrivals_measurable n (1 / n)).comp hm)).div_const n)

theorem symmetric_law (hb : 0 < b) (hτ : τ ∈ Icc (0 : ℝ) 1)
    {f : (Fin n → ℝ) → E} (hf : Measurable f)
    (hs : ∀ (σ : Equiv.Perm (Fin n)) y, f (y ∘ σ) = f y) :
    stdExpSpace.map (f ∘ obs b τ n) = (Measure.pi (fun _ : Fin n ↦ Q b τ)).map f := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  let T := fun y : Fin n → ℝ ↦ fun i ↦ invClock b τ (y i)
  have hT : Measurable T := Measurable.of_eval fun i ↦
    (invClock_measurable hb hτ).comp (measurable_pi_apply i)
  have he : obs b τ n = T ∘ LeftEMGEdgeSample.obs 0 1 n := by
    funext x i
    have hn : 0 < n := Nat.zero_lt_of_lt i.isLt
    have hs := LeftEMGEdgeSample.obs_scaled hn 0 one_pos x i
    rw [mul_one, sub_zero] at hs
    unfold obs
    rw [← hs, mul_div_cancel_left₀ _ (Nat.cast_pos.mpr hn).ne']
    rfl
  have ht : LeftEMGEdgeSample.translated 0 1 = expMeasure 1 := by
    simp [LeftEMGEdgeSample.translated]
  have hpi : (Measure.pi (fun _ : Fin n ↦ expMeasure 1)).map T =
      Measure.pi (fun _ : Fin n ↦ Q b τ) := by
    simpa only [invClock_law hb hτ] using
      (Measure.pi_map_pi (ι := Fin n) (μ := fun _ ↦ expMeasure 1)
        (f := fun _ ↦ invClock b τ) (fun _ ↦ (invClock_measurable hb hτ).aemeasurable))
  rw [he, ← Function.comp_assoc, LeftEMGEdgeSample.symmetric_law 0 one_pos (hf.comp hT)
    (fun σ y ↦ hs σ (T y)), ht, ← Measure.map_map hf hT, hpi]

theorem iid_law (hb : 0 < b) (hτ : τ ∈ Icc (0 : ℝ) 1) (s : IIDSample P (Q b τ))
    {f : (Fin n → ℝ) → E} (hf : Measurable f)
    (hs : ∀ (σ : Equiv.Perm (Fin n)) y, f (y ∘ σ) = f y) :
    P.map (fun w ↦ f (fun i ↦ s.obs i.val w)) =
      stdExpSpace.map (f ∘ obs b τ n) := by
  let y := fun w : Ω ↦ fun i : Fin n ↦ s.obs i.val w
  have hy : AEMeasurable y P := AEMeasurable.of_eval fun i ↦ (s.law i.val).aemeasurable
  have hi : iIndepFun (fun i : Fin n ↦ s.obs i.val) P :=
    s.independent.precomp Fin.val_injective
  have he := (iIndepFun_iff_map_fun_eq_pi_map
    (fun i : Fin n ↦ (s.law i.val).aemeasurable)).mp hi
  change P.map (f ∘ y) = _
  rw [← AEMeasurable.map_map_of_aemeasurable hf.aemeasurable hy, symmetric_law hb hτ hf hs]
  have h : P.map y = Measure.pi (fun _ : Fin n ↦ Q b τ) := by
    simpa only [y, (s.law _).map_eq] using he
  rw [h]

theorem obs_min (hb : 0 < b) (hτ : τ ∈ Icc (0 : ℝ) 1) (hn : 0 < n) (hx : ∀ i, 0 < x i) :
    first hn (obs b τ n x) = invClock b τ (x 0 / n) := by
  let y := arrivals n (1 / (n : ℝ)) (fun j ↦ x j.val)
  have hf : first hn y = x 0 := first_race hn x hx
  obtain ⟨i, hi⟩ := first_witness hn y
  have he : ∀ j, obs b τ n x i ≤ obs b τ n x j := by
    intro j
    apply invClock_mono hb hτ
    exact div_le_div_of_nonneg_right (hi.symm.le.trans (first_le hn y j)) (by positivity)
  rw [first_eq hn _ he]
  change invClock b τ (y i / n) = _
  rw [← hi, hf]

private theorem depth_scale (hb : 0 < b) (hτ : τ ∈ Icc (0 : ℝ) 1) {u : ℕ → ℝ} {U : ℝ} (hU : 0 < U)
    (hu : Tendsto u atTop (𝓝 U)) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) * c b τ * invClock b τ (u n / n)) atTop (𝓝 U) := by
  have ht : Tendsto (fun n : ℕ ↦ u n / n) atTop (𝓝[>] 0) := by
    apply tendsto_nhdsWithin_iff.mpr
    refine ⟨hu.div_atTop (tendsto_natCast_atTop_atTop (R := ℝ)), ?_⟩
    filter_upwards [hu.eventually (lt_mem_nhds hU), eventually_gt_atTop 0] with n hn hn'
    exact div_pos hn (Nat.cast_pos.mpr hn')
  have h := hu.mul ((invClock_ratio hb hτ).comp ht)
  rw [mul_one] at h
  apply h.congr'
  filter_upwards [hu.eventually (lt_mem_nhds hU), eventually_gt_atTop 0] with n hn hn'
  have hp : 0 < u n := hn
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr hn'
  simp only [Function.comp_apply]
  field_simp

theorem min_limit (hb : 0 < b) (hτ : τ ∈ Icc (0 : ℝ) 1) (hx : ∀ i, 0 < x i) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) * c b τ * invClock b τ (x 0 / n)) atTop (𝓝 (x 0)) :=
  depth_scale hb hτ (hx 0) tendsto_const_nhds

noncomputable def depth (b τ : ℝ) (n : ℕ) (x : ℕ → ℝ) (i : ℕ) :=
  (n : ℝ) * c b τ * (invClock b τ ((x 0 + raceGap n x i) / n) - invClock b τ (x 0 / n))

/-- Depth zero belongs to the minimum. The first positive depth has index zero. -/
theorem obs_depth (hb : 0 < b) (hτ : τ ∈ Icc (0 : ℝ) 1) (hn : 0 < n) (hx : ∀ i, 0 < x i)
    {i : ℕ} (hi : i + 1 < n) :
    (n : ℝ) * c b τ * (obs b τ n x ⟨i + 1, hi⟩ - first hn (obs b τ n x)) = depth b τ n x i := by
  rw [obs_min hb hτ hn hx, obs, actual_gap hn x i hi]
  rfl

theorem depth_limit (hb : 0 < b) (hτ : τ ∈ Icc (0 : ℝ) 1) (hx : ∀ i, 0 < x i) (i : ℕ) :
    Tendsto (fun n ↦ depth b τ n x i) atTop (𝓝 (gap x i)) := by
  have h := depth_scale hb hτ (add_pos (hx 0) (gap_pos hx i))
    (tendsto_const_nhds.add (raceGap_tendsto x i))
  simpa only [depth, mul_sub, add_sub_cancel_left] using h.sub (min_limit hb hτ hx)

private theorem race_bound (hx : ∀ i, 0 < x i)
    (hu : ∃ A : ℝ, 0 ≤ A ∧ ∀ i : ℕ, gap x i ≤ A + 9 / 8 * i) :
    ∃ A : ℝ, 0 ≤ A ∧ ∀ n : ℕ, ∀ i < n / 64, raceGap n x i ≤ A + 8 / 7 * i := by
  obtain ⟨A, hA, h⟩ := hu
  refine ⟨64 / 63 * A, by positivity, ?_⟩
  intro n i hi
  have hg := h i
  apply le_trans (b := 64 / 63 * gap x i) _ (by linarith only [hg])
  unfold gap raceGap
  rw [Finset.mul_sum]
  apply Finset.sum_le_sum
  intro j hj
  have hj' := Finset.mem_range.mp hj
  have hk : 64 * (j + 1) ≤ n := by omega
  have hN : (0 : ℝ) < ((n - (j + 1) : ℕ) : ℝ) := by
    exact_mod_cast (show 0 < n - (j + 1) by omega)
  have hle : (n : ℝ) ≤ 64 / 63 * ((n - (j + 1) : ℕ) : ℝ) := by
    have : (64 : ℝ) * ↑(j + 1 : ℕ) ≤ n := by exact_mod_cast hk
    rw [Nat.cast_sub (by omega : j + 1 ≤ n)]
    linarith
  rw [div_mul_eq_mul_div, div_le_iff₀ hN]
  linarith only [mul_le_mul_of_nonneg_left hle (hx (j + 1)).le]

/-- A deterministic initial fraction of the race has nearly unit slope.
Only the intercept and the start of the bound depend on the path. -/
theorem early_upper (hb : 0 < b) (hτ : τ ∈ Icc (0 : ℝ) 1) :
    ∃ K : ℕ, 64 ≤ K ∧ ∀ {x : ℕ → ℝ}, (∀ i, 0 < x i) →
    (∃ A : ℝ, 0 ≤ A ∧ ∀ i : ℕ, gap x i ≤ A + 9 / 8 * i) →
    ∃ A : ℝ, 0 ≤ A ∧ ∀ᶠ n : ℕ in atTop, ∀ i < n / K, depth b τ n x i ≤ A + 6 / 5 * i := by
  obtain ⟨δ,hδ,h⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp ((invClock_ratio hb hτ).eventually
    (gt_mem_nhds (by norm_num : (1:ℝ) < 21/20)))
  obtain ⟨K,hK⟩ := exists_nat_gt (max 64 (4/δ))
  have h64 : 64 ≤ K := by exact_mod_cast (le_max_left _ _).trans hK.le
  have hKδ : 4 < (K:ℝ)*δ := (div_lt_iff₀ hδ).mp ((le_max_right _ _).trans_lt hK)
  refine ⟨K,h64,?_⟩
  intro x hx hu
  obtain ⟨A,hA,ha⟩ := race_bound hx hu
  refine ⟨21/20 * (x 0 + A), by positivity [hx 0], ?_⟩
  filter_upwards [eventually_gt_atTop 0, (tendsto_natCast_atTop_atTop (R := ℝ)).eventually
    (eventually_gt_atTop (2*(x 0+A)/δ))] with n hn hn'
  intro i hi
  have hi' := hi.trans_le (Nat.div_le_div_left h64 (by norm_num : 0 < 64))
  have hiK : i*K ≤ n :=
    (Nat.mul_le_mul_right K hi.le).trans (Nat.div_mul_le_self n K)
  have hN : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  have h0 := hx 0
  have hR := (gap_pos hx i).trans_le (gap_le_raceGap hx (by omega : i+1<n))
  have hA' := (div_lt_iff₀ hδ).mp hn'
  have hI : 4*(i:ℝ) ≤ n*δ := by
    calc
      _ ≤ i*((K:ℝ)*δ) := by
        rw [mul_comm 4]
        exact mul_le_mul_of_nonneg_left hKδ.le (by positivity)
      _ ≤ _ := by
        rw [← mul_assoc]
        exact mul_le_mul_of_nonneg_right (by exact_mod_cast hiK) hδ.le
  have hS : 0 < (x 0 + raceGap n x i) / n := by positivity
  have hT : (x 0 + raceGap n x i) / n < δ :=
    (div_lt_iff₀ hN).mpr (by linarith only [ha n i hi', hA', hI, mul_pos hN hδ])
  have hh : c b τ * invClock b τ ((x 0 + raceGap n x i) / n) /
      ((x 0 + raceGap n x i) / n) < 21 / 20 := h ⟨hS,hT⟩
  have he := (div_lt_iff₀ hS).mp hh
  rw [← mul_div_assoc] at he
  have hk := (lt_div_iff₀ hN).mp he
  have hl := mul_nonneg hN.le
    (mul_nonneg (c_pos hb τ).le (invClock_nonneg hb hτ (x 0 / n)))
  unfold depth
  rw [mul_sub, mul_assoc, mul_assoc]
  linarith only [hl, hk, ha n i hi']

theorem depth_upper (hb : 0 < b) (hτ : τ ∈ Icc (0 : ℝ) 1) (hx : ∀ i, 0 < x i)
    (hu : ∃ A : ℝ, 0 ≤ A ∧ ∀ i : ℕ, gap x i ≤ A + 9 / 8 * i) :
    ∃ K : ℕ, 16 ≤ K ∧ ∃ A : ℝ, 0 ≤ A ∧ ∀ᶠ n : ℕ in atTop,
      ∀ i < n / K, depth b τ n x i ≤ A + 6 / 5 * i := by
  obtain ⟨K,hK,h⟩ := early_upper hb hτ
  exact ⟨K,by omega, h hx hu⟩

private theorem lower_exp {t : ℝ} (ht : 0 ≤ t) :
    min t 1 / 2 ≤ 1 - exp (-t) := by
  rw [exp_neg, ← one_div, le_sub_comm, div_le_iff₀ (exp_pos t)]
  have h₁ := min_le_left t 1
  have h₂ := min_le_right t 1
  have h₃ := mul_le_mul_of_nonneg_right h₂ ht
  calc
    1 ≤ (1 - min t 1 / 2) * (t + 1) := by linarith only [h₁, h₃]
    _ ≤ _ := mul_le_mul_of_nonneg_left (add_one_le_exp _) (by linarith)

theorem depth_lower (hb : 0 < b) (hτ : τ ∈ Icc (0 : ℝ) 1) (hx : ∀ i, 0 < x i)
    (hg : (headTail x).1 ∈ goodTail) :
    ∃ B : ℝ, ∀ n i : ℕ, i < n - 1 → 1 / 4 * (i : ℝ) - B ≤ depth b τ n x i := by
  obtain ⟨B, hB⟩ := LeftEMGEdgePenalty.gap_bound hx hg
  obtain ⟨C,hC⟩ := (min_limit hb hτ hx).bddAbove_range
  refine ⟨|B| / 2 + C, ?_⟩
  intro n i hi
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr (by omega)
  have h0 := hx 0
  have hR := gap_le_raceGap hx (show i + 1 < n by omega)
  have ht := (gap_pos hx i).trans_le hR
  let t := (x 0 + raceGap n x i) / n
  have h : 0 ≤ t := by unfold t; positivity
  have hu : (n:ℝ) * (c b τ * invClock b τ (x 0 / n)) ≤ C := by
    rw [← mul_assoc]
    exact hC ⟨n, rfl⟩
  have hl := mul_le_mul_of_nonneg_left ((lower_exp h).trans (invClock_lower hb hτ h)) hN.le
  have hmin : (i : ℝ) / 2 - |B| ≤ (n : ℝ) * min t 1 := by
    rw [mul_min_of_nonneg _ _ hN.le, mul_one, min_def]
    have hlt : (i : ℝ) < n := by exact_mod_cast (show i < n by omega)
    have hnt : (n : ℝ) * t = x 0 + raceGap n x i := mul_div_cancel₀ _ hN.ne'
    split
    · linarith only [hB i, h0, hR, le_abs_self B, hnt]
    · linarith only [hlt, hN, abs_nonneg B]
  rw [depth, mul_sub, mul_assoc, mul_assoc]
  change _ ≤ n * (c b τ * invClock b τ t) - _
  linarith only [hu, hl, hmin]

theorem penalty_split (hb : 0 < b) (hτ : τ ∈ Icc (0 : ℝ) 1) (hn : 0 < n) (hx : ∀ i, 0 < x i)
    (loss : ℝ → ℝ) (d t : ℝ) :
    (∑ i, loss (((n : ℝ) * c b τ * (obs b τ n x i - first hn (obs b τ n x)) - d) / t)) =
      loss (-d / t) + ∑ i ∈ Finset.range (n - 1), loss ((depth b τ n x i - d) / t) := by
  cases n with
  | zero => omega
  | succ n =>
    rw [Fin.sum_univ_succ]
    have h0 : obs b τ (n + 1) x 0 = invClock b τ (x 0 / ↑(n + 1 : ℕ)) := by
      simp only [obs, arrivals, Fin.cons_zero, Fin.val_zero,
        show (↑(n + 1) : ℝ) * (1 / (↑(n + 1) : ℝ)) = 1 by field_simp, div_one]
    rw [h0, ← obs_min hb hτ hn hx, sub_self, mul_zero, zero_sub]
    congr 1
    rw [Finset.sum_fin_eq_sum_range]
    simp only [Nat.add_sub_cancel]
    apply Finset.sum_congr rfl
    intro j hj
    have hj' := Finset.mem_range.mp hj
    rw [dite_eq_left hj']
    have he := obs_depth hb hτ hn hx (i := j) (Nat.succ_lt_succ hj')
    exact congrArg (fun r ↦ loss ((r - d) / t)) he

end Asymptotics.SkewTHalfRace
