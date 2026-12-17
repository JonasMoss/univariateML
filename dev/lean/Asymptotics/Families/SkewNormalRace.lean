module
public import Asymptotics.Families.SkewNormalQuantile
public import Asymptotics.Families.LeftEMGEdgeSample
import Mathlib.Probability.Independence.InfinitePi

set_option linter.style.header false

/-! # Half-normal observations from exponential spacings

The cumulative hazard sends the half-normal law to the unit exponential.
Applying its inverse to the ordered exponential race gives the exact sample
law for symmetric statistics. In units of the boundary density the inverse
is a contraction with derivative one at zero. This transfers the upper gap
bound and fixed-index limits. A lower bound on the transformed depths gives
uniform control of the remaining terms in the Gaussian smoothing penalty.

## Deviations

Equality in law applies to permutation-invariant statistics. The gap bounds
and limits are pathwise on the spacing coupling.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.SkewNormalRace
open SkewNormalQuantile HalfNormalSelectionRate
open HalfStudentNormalConfine (Q)
open Twopiece4ExponentialRace Twopiece4GedPathLaw Twopiece4GedProfilePath
open Twopiece4GedRaceConvergence Twopiece4UniformSoftmin
open LeftEMGEdgeRace

noncomputable def obs (b : ℝ) (n : ℕ) (x : ℕ → ℝ) (i : Fin n) :=
  H b (arrivals n (1 / (n : ℝ)) (fun j ↦ x j.val) i / n)

variable {n : ℕ} {b : ℝ} {x : ℕ → ℝ}
variable {E : Type*} [MeasurableSpace E]
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem obs_measurable (hb : 0 < b) (n : ℕ) : Measurable (obs b n) := by
  have hm : Measurable (fun x : ℕ → ℝ ↦ fun j : Fin n ↦ x j.val) :=
    Measurable.of_eval fun i ↦ measurable_pi_apply i.val
  exact Measurable.of_eval fun i ↦ (H_measurable hb).comp
    (((measurable_pi_apply i).comp ((arrivals_measurable n (1 / n)).comp hm)).div_const n)

theorem symmetric_law (hb : 0 < b) {f : (Fin n → ℝ) → E} (hf : Measurable f)
    (hs : ∀ (σ : Equiv.Perm (Fin n)) y, f (y ∘ σ) = f y) :
    stdExpSpace.map (f ∘ obs b n) = (Measure.pi (fun _ : Fin n ↦ Q b)).map f := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  let T := fun y : Fin n → ℝ ↦ fun i ↦ H b (y i)
  have hT : Measurable T := Measurable.of_eval fun i ↦
    (H_measurable hb).comp (measurable_pi_apply i)
  have he : obs b n = T ∘ LeftEMGEdgeSample.obs 0 1 n := by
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
      Measure.pi (fun _ : Fin n ↦ Q b) := by
    simpa only [H_law hb] using
      (Measure.pi_map_pi (ι := Fin n) (μ := fun _ ↦ expMeasure 1)
        (f := fun _ ↦ H b) (fun _ ↦ (H_measurable hb).aemeasurable))
  rw [he, ← Function.comp_assoc, LeftEMGEdgeSample.symmetric_law 0 one_pos (hf.comp hT)
    (fun σ y ↦ hs σ (T y)), ht, ← Measure.map_map hf hT, hpi]

theorem iid_law (hb : 0 < b) (s : IIDSample P (Q b))
    {f : (Fin n → ℝ) → E} (hf : Measurable f)
    (hs : ∀ (σ : Equiv.Perm (Fin n)) y, f (y ∘ σ) = f y) :
    P.map (fun w ↦ f (fun i ↦ s.obs i.val w)) =
      stdExpSpace.map (f ∘ obs b n) := by
  let y := fun w : Ω ↦ fun i : Fin n ↦ s.obs i.val w
  have hy : AEMeasurable y P := AEMeasurable.of_eval fun i ↦ (s.law i.val).aemeasurable
  have hi : iIndepFun (fun i : Fin n ↦ s.obs i.val) P :=
    s.independent.precomp Fin.val_injective
  have he := (iIndepFun_iff_map_fun_eq_pi_map
    (fun i : Fin n ↦ (s.law i.val).aemeasurable)).mp hi
  change P.map (f ∘ y) = _
  rw [← AEMeasurable.map_map_of_aemeasurable hf.aemeasurable hy, symmetric_law hb hf hs]
  have h : P.map y = Measure.pi (fun _ : Fin n ↦ Q b) := by
    simpa only [y, (s.law _).map_eq] using he
  rw [h]

theorem obs_min (hb : 0 < b) (hn : 0 < n) (hx : ∀ i, 0 < x i) :
    first hn (obs b n x) = H b (x 0 / n) := by
  let y := arrivals n (1 / (n : ℝ)) (fun j ↦ x j.val)
  have hf : first hn y = x 0 := first_race hn x hx
  obtain ⟨i, hi⟩ := first_witness hn y
  have he : ∀ j, obs b n x i ≤ obs b n x j := by
    intro j
    apply H_mono hb
    exact div_le_div_of_nonneg_right (hi.symm.le.trans (first_le hn y j)) (by positivity)
  rw [first_eq hn _ he]
  change H b (y i / n) = _
  rw [← hi, hf]

private theorem depth_scale (hb : 0 < b) {u : ℕ → ℝ} {U : ℝ} (hU : 0 < U)
    (hu : Tendsto u atTop (𝓝 U)) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) * c b * H b (u n / n)) atTop (𝓝 U) := by
  have ht : Tendsto (fun n : ℕ ↦ u n / n) atTop (𝓝[>] 0) := by
    apply tendsto_nhdsWithin_iff.mpr
    refine ⟨hu.div_atTop (tendsto_natCast_atTop_atTop (R := ℝ)), ?_⟩
    filter_upwards [hu.eventually (lt_mem_nhds hU), eventually_gt_atTop 0] with n hn hn'
    exact div_pos hn (Nat.cast_pos.mpr hn')
  have h := hu.mul ((H_ratio hb).comp ht)
  rw [mul_one] at h
  apply h.congr'
  filter_upwards [hu.eventually (lt_mem_nhds hU), eventually_gt_atTop 0] with n hn hn'
  have hp : 0 < u n := hn
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr hn'
  simp only [Function.comp_apply]
  field_simp

theorem min_limit (hb : 0 < b) (hx : ∀ i, 0 < x i) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) * c b * H b (x 0 / n)) atTop (𝓝 (x 0)) :=
  depth_scale hb (hx 0) tendsto_const_nhds

noncomputable def depth (b : ℝ) (n : ℕ) (x : ℕ → ℝ) (i : ℕ) :=
  (n : ℝ) * c b * (H b ((x 0 + raceGap n x i) / n) - H b (x 0 / n))

/-- Depth zero belongs to the minimum. The first positive depth has index zero. -/
theorem obs_depth (hb : 0 < b) (hn : 0 < n) (hx : ∀ i, 0 < x i)
    {i : ℕ} (hi : i + 1 < n) :
    (n : ℝ) * c b * (obs b n x ⟨i + 1, hi⟩ - first hn (obs b n x)) = depth b n x i := by
  rw [obs_min hb hn hx, obs, actual_gap hn x i hi]
  rfl

theorem depth_limit (hb : 0 < b) (hx : ∀ i, 0 < x i) (i : ℕ) :
    Tendsto (fun n ↦ depth b n x i) atTop (𝓝 (gap x i)) := by
  have h := depth_scale hb (add_pos (hx 0) (gap_pos hx i))
    (tendsto_const_nhds.add (raceGap_tendsto x i))
  simpa only [depth, mul_sub, add_sub_cancel_left] using h.sub (min_limit hb hx)

theorem depth_upper (hb : 0 < b) (hx : ∀ i, 0 < x i) {i : ℕ} (hi : i + 1 < n) :
    depth b n x i ≤ raceGap n x i := by
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr (by omega)
  have hg := (gap_pos hx i).trans_le (gap_le_raceGap hx hi)
  have h0 := hx 0
  have h := H_lipschitz hb (t := (x 0 + raceGap n x i) / n) (u := x 0 / n)
    (by positivity) (by positivity)
  rw [← sub_div, add_sub_cancel_left, abs_of_pos (div_pos hg hN)] at h
  rw [depth, mul_assoc]
  apply (le_div_iff₀' hN).mp
  exact (mul_le_mul_of_nonneg_left (le_abs_self _) (c_pos hb).le).trans h

private theorem lower_exp {t : ℝ} (ht : 0 ≤ t) :
    min t 1 / 2 ≤ 1 - exp (-t) := by
  rw [exp_neg, ← one_div, le_sub_comm, div_le_iff₀ (exp_pos t)]
  have h₁ := min_le_left t 1
  have h₂ := min_le_right t 1
  have h₃ := mul_le_mul_of_nonneg_right h₂ ht
  calc
    1 ≤ (1 - min t 1 / 2) * (t + 1) := by linarith only [h₁, h₃]
    _ ≤ _ := mul_le_mul_of_nonneg_left (add_one_le_exp _) (by linarith)

theorem depth_lower (hb : 0 < b) (hx : ∀ i, 0 < x i) (hg : (headTail x).1 ∈ goodTail) :
    ∃ B : ℝ, ∀ n i : ℕ, i < n - 1 → 1 / 4 * (i : ℝ) - B ≤ depth b n x i := by
  obtain ⟨B, hB⟩ := LeftEMGEdgePenalty.gap_bound hx hg
  refine ⟨|B| / 2 + x 0, ?_⟩
  intro n i hi
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr (by omega)
  have h0 := hx 0
  have hR := gap_le_raceGap hx (show i + 1 < n by omega)
  have ht := (gap_pos hx i).trans_le hR
  let t := (x 0 + raceGap n x i) / n
  have h : 0 ≤ t := by unfold t; positivity
  have hu := (le_div_iff₀' hN).mp (H_upper hb (t := x 0 / n) (by positivity))
  have hl := mul_le_mul_of_nonneg_left ((lower_exp h).trans (H_lower hb h)) hN.le
  have hmin : (i : ℝ) / 2 - |B| ≤ (n : ℝ) * min t 1 := by
    rw [mul_min_of_nonneg _ _ hN.le, mul_one, min_def]
    have hlt : (i : ℝ) < n := by exact_mod_cast (show i < n by omega)
    have hnt : (n : ℝ) * t = x 0 + raceGap n x i := mul_div_cancel₀ _ hN.ne'
    split
    · linarith only [hB i, h0, hR, le_abs_self B, hnt]
    · linarith only [hlt, hN, abs_nonneg B]
  rw [depth, mul_sub, mul_assoc, mul_assoc]
  change _ ≤ n * (c b * H b t) - _
  linarith only [hu, hl, hmin]

theorem penalty_split (hb : 0 < b) (hn : 0 < n) (hx : ∀ i, 0 < x i) (d t : ℝ) :
    (∑ i, loss (((n : ℝ) * c b * (obs b n x i - first hn (obs b n x)) - d) / t)) =
      loss (-d / t) + ∑ i ∈ Finset.range (n - 1), loss ((depth b n x i - d) / t) := by
  cases n with
  | zero => omega
  | succ n =>
    rw [Fin.sum_univ_succ]
    have h0 : obs b (n + 1) x 0 = H b (x 0 / ↑(n + 1 : ℕ)) := by
      simp only [obs, arrivals, Fin.cons_zero, Fin.val_zero,
        show (↑(n + 1) : ℝ) * (1 / (↑(n + 1) : ℝ)) = 1 by field_simp, div_one]
    rw [h0, ← obs_min hb hn hx, sub_self, mul_zero, zero_sub]
    congr 1
    rw [Finset.sum_fin_eq_sum_range]
    simp only [Nat.add_sub_cancel]
    apply Finset.sum_congr rfl
    intro j hj
    have hj' := Finset.mem_range.mp hj
    rw [dite_eq_left hj']
    have he := obs_depth hb hn hx (i := j) (Nat.succ_lt_succ hj')
    exact congrArg (fun r ↦ loss ((r - d) / t)) he

end Asymptotics.SkewNormalRace
