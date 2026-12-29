module

public import Asymptotics.Families.FKMLContactLeftProfileNoise
public import Asymptotics.Families.FKMLContactFreeCenter
public import Asymptotics.Families.FKMLContactGapScaleNoise
public import Asymptotics.Families.FKMLMixedStationary
import all Asymptotics.Families.FKMLContactLocScaleCriticalScore
import Mathlib.Tactic

set_option linter.style.header false

/-! # Negligible FKML contact profile noise at both fast rates

Issue #142. At the critical shape both remainders have finite variance.
Above the critical shape the anchored scale remainder uses a fractional
moment instead.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLMixed
open Asymptotics.Endpoint Asymptotics.Face Asymptotics.FKMLCritical
namespace Asymptotics.FKMLContact

variable {t : ℝ}

def profileRate (t : ℝ) (n : ℕ) := if t = 1/2 then criticalRate n else (n:ℝ)^t

theorem profileRate_pos (t : ℝ) : ∀ᶠ n in atTop, 0 < profileRate t n := by
  filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
  have hx : 1 < (n:ℝ) := by exact_mod_cast hn
  have h := log_pos hx
  have hn' := zero_lt_one.trans hx
  unfold profileRate criticalRate
  split <;> positivity

theorem sqrt_div_profileRate (ht : t ∈ Ico (1/2:ℝ) 1) :
    Tendsto (fun n : ℕ ↦ √(n:ℝ)/profileRate t n) atTop (𝓝 0) := by
  rcases ht.1.eq_or_lt with he|he
  · subst t
    have hl := tendsto_log_atTop.comp tendsto_natCast_atTop_atTop
    apply (tendsto_sqrt_atTop.comp hl).inv_tendsto_atTop.congr'
    filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
    have hx : (1:ℝ) < n := by exact_mod_cast hn
    have hs := sqrt_pos.mpr (zero_lt_one.trans hx)
    have hp := sqrt_pos.mpr (log_pos hx)
    change (√(log (n:ℝ)))⁻¹ = _
    rw [profileRate,ite_eq_left rfl,criticalRate,sqrt_mul (by positivity : 0 ≤ (n:ℝ))]
    field_simp
  apply ((tendsto_rpow_neg_atTop (sub_pos.mpr he)).comp tendsto_natCast_atTop_atTop).congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  rw [Function.comp_apply,neg_sub,rpow_sub (Nat.cast_pos.mpr hn),sqrt_eq_rpow,
    profileRate,ite_eq_right he.ne']

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw)

private theorem regular_small (ht : t ∈ Ico (1/2:ℝ) 1) {f : ℝ → ℝ}
    (hm : Measurable f) (hi : MemLp f 2 unitLaw) (hz : ∫ p, f p ∂unitLaw = 0) :
    Tendsto (fun i ↦ (∑ j ∈ Finset.range i.1, f (s.obs j i.2))/profileRate t i.1)
      (highProbability P) (𝓝 0) := by
  rw [Metric.tendsto_nhds]
  intro ε he
  apply highProbability_of_bounded (boundedInProbability_of_limit (centered_clt s hm hi hz))
  intro R hR
  have h := (sqrt_div_profileRate ht).abs.mul_const R
  rw [abs_zero,zero_mul] at h
  filter_upwards [highProbability_atTop P (h.eventually_lt_const he),
    highProbability_atTop P (eventually_gt_atTop (0:ℕ))] with i hx hn hb
  have hs := sqrt_pos.mpr (Nat.cast_pos.mpr hn : 0 < (i.1:ℝ))
  rw [dist_zero_right,show (∑ j ∈ Finset.range i.1, f (s.obs j i.2))/profileRate t i.1 =
      (√(i.1:ℝ)/profileRate t i.1)*normalizedScore s f i.1 i.2 by
    rw [normalizedScore,smul_eq_mul,div_eq_mul_inv,div_eq_mul_inv]
    field_simp, norm_mul]
  exact (mul_le_mul_of_nonneg_left hb (norm_nonneg _)).trans_lt hx

private theorem scale_small (ht : t ∈ Ico (1/2:ℝ) 1) :
    Tendsto (fun i ↦ (∑ j ∈ Finset.range i.1, (anchoredScore t (s.obs j i.2)/(1+t) -
      basePole t 1 (1-s.obs j i.2)))/profileRate t i.1) (highProbability P) (𝓝 0) := by
  rcases ht.1.eq_or_lt with he|he
  · subst t
    have h := (regular_small s ht correction_meas correction_lp correction_mean).div_const (3/2)
    rw [zero_div] at h
    apply h.congr
    intro i
    simp only [correction,Finset.sum_sub_distrib,← Finset.mul_sum,← Finset.sum_div]
    ring
  apply (scale_noise_small (fromSide s true) ⟨he,ht.2⟩).congr'
  filter_upwards [highProbability_of_ae (Q:=fun i ↦ ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1)
    (.of_forall fun _ ↦ sample_interior s)] with i hi
  simp only [scaledSum,fromSide_obs s true hi,mark,↓reduceIte,sub_sub_cancel,profileRate,he.ne']

theorem profile_noise_small (L : Bool) (ht : t ∈ Ico (1/2:ℝ) 1) :
    Tendsto (fun i ↦ (∑ j ∈ Finset.range i.1, (anchoredScore t (s.obs j i.2)/(1+t) +
      nuisance L t (s.obs j i.2) - basePole t 1 (1-s.obs j i.2)))/profileRate t i.1)
      (highProbability P) (𝓝 0) := by
  have h := (scale_small s ht).add
    ((regular_small s ht (J_measurable t) (J_memLp ht) (J_mean ht)).mul_const
      (if L then -1/t else 1))
  rw [zero_mul,add_zero] at h
  apply h.congr
  intro i
  cases L <;> simp only [nuisance, Bool.false_eq_true,↓reduceIte,
    Finset.sum_add_distrib,Finset.sum_sub_distrib,Finset.sum_neg_distrib,← Finset.sum_div] <;> ring

end Asymptotics.FKMLContact
