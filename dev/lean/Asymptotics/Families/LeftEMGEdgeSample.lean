module

public import Asymptotics.Families.LeftEMGEdgeWindow
public import Asymptotics.Families.LeftGammaJointRace
import Mathlib.Probability.Independence.InfinitePi

set_option linter.style.header false

/-!
# Exact exponential sampling for the EMG edge chart

Under translated exponential sampling the sorted observations can be
generated from decreasing-rate exponential clocks. Their sum collapses
exactly to a sum of iid spacings. Therefore the same coupling gives the
profile gain, the minimum and the regular score.

## Deviations

Equality in law for the ordered construction applies to measurable,
permutation-invariant statistics. The pathwise law of large numbers is
for the centered mean. No pathwise limit is assumed for the CLT score.
The chart identity applies to trials with positive residual mean.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftEMGEdgeSample
open Twopiece4ExponentialRace Twopiece4GedPathLaw Twopiece4GedProfilePath
open LeftEMGEdgeRace LeftEMGEdgeRecovery LeftEMGEdgeWindow

/-- Mean excess above the minimum in true rate units. -/
noncomputable def centered (x : ℕ → ℝ) (n : ℕ) :=
  ((∑ j ∈ Finset.range n, x j) - x 0) / n

theorem centered_measurable (n : ℕ) : Measurable (fun x ↦ centered x n) :=
  ((Finset.measurable_fun_sum _ fun i _ ↦ measurable_pi_apply i).sub
    (measurable_pi_apply 0)).div_const _

theorem centered_ae : ∀ᵐ x ∂stdExpSpace, Tendsto (centered x) atTop (𝓝 1) := by
  filter_upwards [LeftGammaJointRace.raw_mean_ae] with x hx
  have ht := (tendsto_const_nhds (x := x 0)).div_atTop
    (tendsto_natCast_atTop_atTop (R := ℝ))
  have h := hx.sub ht
  rw [sub_zero] at h
  exact h.congr fun n ↦ by unfold centered; ring

theorem centered_bulk (n : ℕ) (x : ℕ → ℝ) :
    sqrt n * (1 - (centered x n + x 0 / n)) = -LeftGammaJointRace.bulk n x := by
  by_cases hn : n = 0
  · simp [hn, LeftGammaJointRace.bulk]
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn)
  unfold centered LeftGammaJointRace.bulk
  field_simp
  rw [sq_sqrt hN.le]
  ring

noncomputable def obs (e c : ℝ) (n : ℕ) (x : ℕ → ℝ) : Fin n → ℝ :=
  fun i ↦ e + arrivals n c (fun j ↦ x j.val) i

theorem obs_measurable (e c : ℝ) (n : ℕ) : Measurable (obs e c n) := by
  have hm : Measurable (fun x : ℕ → ℝ ↦ fun j : Fin n ↦ x j.val) :=
    Measurable.of_eval fun i ↦ measurable_pi_apply i.val
  exact Measurable.of_eval fun i ↦ measurable_const.add
    ((measurable_pi_apply i).comp ((arrivals_measurable n c).comp hm))

variable {n : ℕ} {c : ℝ}

theorem obs_scaled (hn : 0 < n) (e : ℝ) (hc : 0 < c) (x : ℕ → ℝ) (i : Fin n) :
    (n : ℝ) * c * (obs e c n x i - e) =
      arrivals n (1 / (n : ℝ)) (fun j ↦ x j.val) i := by
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  rw [obs, add_sub_cancel_left, arrivals_sum, arrivals_sum, Finset.mul_sum]
  apply Finset.sum_congr rfl
  intro j _
  have hj : 0 < ((n - j.val : ℕ) : ℝ) := Nat.cast_pos.mpr (Nat.sub_pos_of_lt j.isLt)
  split_ifs
  · field_simp
  · exact mul_zero _

theorem obs_min (hn : 0 < n) (e : ℝ) (hc : 0 < c) {x : ℕ → ℝ}
    (hx : ∀ i, 0 < x i) :
    (n : ℝ) * c * (first hn (obs e c n x) - e) = x 0 := by
  let y := arrivals n (1 / (n : ℝ)) (fun j ↦ x j.val)
  have hf : first hn y = x 0 := first_race hn x hx
  obtain ⟨i, hi⟩ := first_witness hn y
  have hM := mul_pos (Nat.cast_pos.mpr hn : (0 : ℝ) < n) hc
  have he : ∀ j, obs e c n x i ≤ obs e c n x j := by
    intro j
    have h := first_le hn y j
    rw [hi, ← show (n : ℝ) * c * (obs e c n x i - e) = y i from obs_scaled hn e hc x i,
      ← show (n : ℝ) * c * (obs e c n x j - e) = y j from obs_scaled hn e hc x j] at h
    exact (sub_le_sub_iff_right e).mp ((mul_le_mul_iff_right₀ hM).mp h)
  rw [first_eq hn _ he, obs_scaled hn e hc x i]
  exact hi.symm.trans hf

theorem obs_sum (hn : 0 < n) (e : ℝ) (hc : 0 < c) {x : ℕ → ℝ}
    (hx : ∀ i, 0 < x i) :
    (∑ i, c * (obs e c n x i - first hn (obs e c n x))) = (n : ℝ) * centered x n := by
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  apply mul_left_cancel₀ hN.ne'
  have he (i : Fin n) : (n : ℝ) * (c * (obs e c n x i - first hn (obs e c n x))) =
      arrivals n (1 / (n : ℝ)) (fun j ↦ x j.val) i - x 0 := by
    rw [← obs_scaled hn e hc x i, ← obs_min hn e hc hx]
    ring
  rw [Finset.mul_sum]
  simp_rw [he]
  rw [Finset.sum_sub_distrib, LeftGammaJointRace.arrival_total hn, Finset.sum_const,
    Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, Fin.sum_univ_eq_sum_range x n, centered]
  field_simp

/-- Positive-width likelihood minus the best hard likelihood in the
original EMG coordinates, exactly equal to the coupled race objective. -/
theorem obs_profile (hn : 0 < n) (e : ℝ) (hc : 0 < c) {x : ℕ → ℝ}
    (hx : ∀ i, 0 < x i) {p : Point} (ht : 0 < p.2)
    (hu : 0 < centered x n - p.1 / n) :
    let y := obs e c n x
    let M := first hn y
    let m := centered x n
    (∑ i, EMGRegular.logDensity (y i) (fitted n c M m p.1 p.2)) -
      n * (log c + bulk m 0 m⁻¹) = sample x (centered x) n p := by
  dsimp only
  rw [fitted, sample_profile hn _ hc ht hu (obs_sum hn e hc hx), sample, ite_eq_left ht]
  let y := arrivals n (1 / (n : ℝ)) (fun j ↦ x j.val)
  have hsum := sample_race hn x hx p.2 p.1
  rw [← hsum, sub_eq_add_neg, ← Finset.sum_neg_distrib]
  congr 1
  apply Finset.sum_congr rfl
  intro i _
  have h : (n : ℝ) * c * (obs e c n x i - first hn (obs e c n x)) = y i - first hn y := by
    unfold y
    rw [first_race hn x hx, ← obs_scaled hn e hc x i, ← obs_min hn e hc hx]
    ring
  rw [h, loss, neg_neg]

noncomputable def translated (e c : ℝ) : Measure ℝ :=
  (expMeasure c).map (fun x ↦ e + x)

variable {E : Type*} [MeasurableSpace E]

/-- An arbitrary measurable statistic of the unordered sample has exactly
the same law on the coupled observations as under iid sampling. -/
theorem symmetric_law (e : ℝ) (hc : 0 < c)
    {f : (Fin n → ℝ) → E} (hf : Measurable f)
    (hs : ∀ (σ : Equiv.Perm (Fin n)) y, f (y ∘ σ) = f y) :
    stdExpSpace.map (f ∘ obs e c n) =
      (Measure.pi (fun _ : Fin n ↦ translated e c)).map f := by
  let _ := isProbabilityMeasure_expMeasure hc
  let p := fun x : ℕ → ℝ ↦ fun j : Fin n ↦ x j.val
  let shift := fun y : Fin n → ℝ ↦ fun j ↦ e + y j
  have hp : Measurable p := Measurable.of_eval fun i ↦ measurable_pi_apply i.val
  have hm : Measurable shift := Measurable.of_eval fun i ↦
    measurable_const.add (measurable_pi_apply i)
  have he : (product n c).map shift = Measure.pi (fun _ : Fin n ↦ translated e c) :=
    Measure.pi_map_pi (μ := fun _ ↦ expMeasure c) (f := fun _ ↦ fun t : ℝ ↦ e + t)
      (fun _ ↦ (measurable_const.add measurable_id).aemeasurable)
  let g := f ∘ shift
  have hg := hf.comp hm
  have ha := hg.comp (arrivals_measurable n c)
  change stdExpSpace.map ((g ∘ arrivals n c) ∘ p) = _
  rw [← Measure.map_map ha hp, show stdExpSpace.map p = product n 1 from prefix_law n,
    ← he, Measure.map_map hf hm]
  ext A hA
  rw [Measure.map_apply ha hA, Measure.map_apply hg hA]
  let F := (g ⁻¹' A).indicator (1 : (Fin n → ℝ) → ℝ≥0∞)
  have hF : Measurable F := measurable_const.indicator (hg hA)
  have hsym (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) : F (y ∘ σ) = F y := by
    have h : g (y ∘ σ) = g y := hs σ (shift y)
    have heq : y ∘ σ ∈ g ⁻¹' A ↔ y ∈ g ⁻¹' A := by
      change g (y ∘ σ) ∈ A ↔ g y ∈ A
      rw [h]
    by_cases hy : y ∈ g ⁻¹' A
    · simp [F, indicator_of_mem (heq.mpr hy), indicator_of_mem hy]
    · simp [F, indicator_of_notMem (mt heq.mp hy), indicator_of_notMem hy]
  have H := arrivals_lintegral n hc F hF hsym
  change (∫⁻ y, ((g ∘ arrivals n c) ⁻¹' A).indicator (1 : (Fin n → ℝ) → ℝ≥0∞) y
    ∂product n 1) = ∫⁻ y, (g ⁻¹' A).indicator (1 : (Fin n → ℝ) → ℝ≥0∞) y ∂product n c at H
  rwa [lintegral_indicator_one (ha hA), lintegral_indicator_one (hg hA)] at H

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {e : ℝ}

theorem iid_law (hc : 0 < c) (s : IIDSample P (translated e c))
    {f : (Fin n → ℝ) → E} (hf : Measurable f)
    (hs : ∀ (σ : Equiv.Perm (Fin n)) y, f (y ∘ σ) = f y) :
    P.map (fun w ↦ f (fun i ↦ s.obs i.val w)) =
      stdExpSpace.map (f ∘ obs e c n) := by
  let y := fun w : Ω ↦ fun i : Fin n ↦ s.obs i.val w
  have hy : AEMeasurable y P := AEMeasurable.of_eval fun i ↦ (s.law i.val).aemeasurable
  have hi : iIndepFun (fun i : Fin n ↦ s.obs i.val) P :=
    s.independent.precomp Fin.val_injective
  have he := (iIndepFun_iff_map_fun_eq_pi_map
    (fun i : Fin n ↦ (s.law i.val).aemeasurable)).mp hi
  change P.map (f ∘ y) = _
  rw [← AEMeasurable.map_map_of_aemeasurable hf.aemeasurable hy, symmetric_law e hc hf hs]
  have h : P.map y = Measure.pi (fun _ : Fin n ↦ translated e c) := by
    simpa only [y, (s.law _).map_eq] using he
  rw [h]

#print axioms centered_ae
#print axioms centered_bulk
#print axioms obs_profile
#print axioms iid_law
end Asymptotics.LeftEMGEdgeSample
