module

public import Asymptotics.Families.FKMLContactClearanceSpacing
import all Asymptotics.Families.FKMLRegularScale
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The leading constant in the FKML clearance equation

The minimum has a non-Gaussian score contribution. Once the smooth
spatial score has mean one half, its pole must balance that mean.
Controlling the fitted power at the minimum identifies the coefficient
even when the shape deficit is arbitrarily small.

## Deviations
A deterministic calculation along filters on the slack branch. It
assumes the scaled minimum score limit, with no lower bound on the
shape deficit.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

namespace Clearance

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

def tilt (b v : ℝ) := (1-v)^(b-1)
def productFactor (a b v : ℝ) := 1 + tilt b v * v^(1-a)

theorem pole_identity {a b v : ℝ} (hv : v ∈ Ioo (0 : ℝ) 1) :
    contribution a b v = (1-a) / (v^a * productFactor a b v ^ 2) := by
  have h := hv.1
  have ht := sub_pos.mpr hv.2
  have he : productFactor a b v = (v^(a-1)+(1-v)^(b-1))*v^(1-a) := by
    rw [productFactor,tilt,add_mul,← rpow_add h]
    ring_nf
    simp [add_comm]
  rw [contribution,he,mul_pow,div_eq_div_iff (by positivity) (by positivity)]
  have hh : v^(a-2)*v^a*(v^(1-a))^2 = 1 := by
    rw [← rpow_add h,← rpow_mul_natCast h.le,← rpow_add h]
    norm_num
    ring_nf
    simp
  linear_combination (1-a) * (v^(a-1)+(1-v)^(b-1))^2 * hh

theorem contact_tail_bounds {b v : ℝ} (hb : b ≤ 1) (hv : v ∈ Ioo (0 : ℝ) 1) :
    1 ≤ tail b (1-v)/v ∧ tail b (1-v)/v ≤ tilt b v := by
  have hu : 1-v ∈ Ioo (0:ℝ) 1 := ⟨sub_pos.mpr hv.2,sub_lt_self _ hv.1⟩
  constructor
  · obtain ⟨x,hx,he⟩ := exists_hasDerivAt_eq_slope (tail b) (fun x ↦ -(x^(b-1))) hu.2
      (fun u h ↦ (tail_deriv b (hu.1.trans_le h.1)).continuousAt.continuousWithinAt)
      (fun u h ↦ tail_deriv b (hu.1.trans h.1))
    rw [show tail b 1 = 0 by simp [tail],zero_sub,sub_sub_cancel,neg_div,neg_inj] at he
    rw [← he]
    exact one_le_rpow_of_pos_of_le_one_of_nonpos (hu.1.trans hx.1) hx.2.le (sub_nonpos.mpr hb)
  rw [div_le_iff₀ hv.1,mul_comm]
  have hh := (tail_mvt b hu hb).2
  rwa [sub_sub_cancel] at hh

variable {ι : Type*} {F : Filter ι} {a b v N σ : ι → ℝ}

private theorem tilt_tendsto (hb : Tendsto b F (𝓝 t)) (hv : Tendsto v F (𝓝 0)) :
    Tendsto (fun i ↦ tilt (b i) (v i)) F (𝓝 1) := by
  simpa only [sub_zero,one_rpow,tilt] using
    (hv.const_sub 1).rpow (hb.sub_const 1) (Or.inl (by norm_num))

private theorem deficit_log {x a m : ℝ} (hx : x ∈ Ioo (0:ℝ) 1)
    (ha : a ∈ Ico (1/2:ℝ) 1) (hm : 0 < m) (hh : 1-a ≤ 9*m*x^a) :
    |log x*(1-a)| ≤ 2*((1-a)*log 9 + (1-a)*log m - log (1-a)*(1-a)) := by
  have hd := sub_pos.mpr ha.2
  have hu := log_le_log hd hh
  rw [log_mul (by positivity) (Real.rpow_pos_of_pos hx.1 _).ne',
    log_mul (by norm_num) hm.ne',log_rpow hx.1] at hu
  have hl := log_neg hx.1 hx.2
  rw [abs_of_neg (mul_neg_of_neg_of_pos hl hd)]
  nlinarith [mul_le_mul_of_nonneg_right hu hd.le,
    mul_le_mul_of_nonpos_right ha.1 (mul_neg_of_neg_of_pos hl hd).le]

theorem deficit_power_limit (hN : Tendsto N F atTop)
    (ha : Tendsto a F (𝓝 1)) (hb : Tendsto b F (𝓝 t)) (hv : Tendsto v F (𝓝 0))
    (hi : ∀ᶠ i in F, a i ∈ Ico (1 / 2 : ℝ) 1 ∧ v i ∈ Ioo (0:ℝ) 1)
    (hw : Tendsto (fun i ↦ (1-a i)*log (N i)) F (𝓝 0))
    (hc : Tendsto (fun i ↦ contribution (a i) (b i) (v i)/N i) F (𝓝 (1/2:ℝ))) :
    Tendsto (fun i ↦ v i ^ (1-a i)) F (𝓝 1) := by
  have hd : Tendsto (fun i ↦ 1-a i) F (𝓝 0) := by simpa using ha.const_sub 1
  have hd' : Tendsto (fun i ↦ 1-a i) F (𝓝[>] (0:ℝ)) := tendsto_nhdsWithin_iff.mpr ⟨hd,hi.mono fun _ hh ↦ sub_pos.mpr hh.1.2⟩
  have hl := (tendsto_log_mul_rpow_nhdsGT_zero one_pos).comp hd'
  simp only [rpow_one] at hl
  have hu := (((hd.mul_const (log 9)).add hw).sub hl).const_mul 2
  simp only [zero_mul,add_zero,sub_zero,mul_zero] at hu
  have hlog : Tendsto (fun i ↦ log (v i)*(1-a i)) F (𝓝 0) := by
    rw [tendsto_zero_iff_abs_tendsto_zero]
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hu
      (Eventually.of_forall fun _ ↦ abs_nonneg _)
    filter_upwards [hi,hN.eventually (eventually_gt_atTop 0),hc.eventually_lt_const
      (by norm_num : (1/2:ℝ) < 1),(tilt_tendsto hb hv).eventually_lt_const
      (by norm_num : (1:ℝ) < 2)] with i hi hn hci hti
    obtain ⟨hai,hvi⟩ := hi
    apply deficit_log hvi hai hn
    have h₀ := hvi.1
    have ht₀ : 0 < tilt (b i) (v i) := rpow_pos_of_pos (sub_pos.mpr hvi.2) _
    have hf : productFactor (a i) (b i) (v i) ∈ Icc (0:ℝ) 3 := by
      unfold productFactor
      have hu' := rpow_le_one h₀.le hvi.2.le (sub_nonneg.mpr hai.2.le)
      exact ⟨by positivity,by linarith [mul_le_mul_of_nonneg_left hu' ht₀.le]⟩
    have hf₀ : 0 < productFactor (a i) (b i) (v i) := by unfold productFactor; positivity
    rw [pole_identity hvi,div_lt_iff₀ hn,one_mul,div_lt_iff₀ (by positivity)] at hci
    have hmul := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hf.1 hf.2 2)
      (by positivity : 0 ≤ N i * v i ^ a i)
    nlinarith only [hci,hmul]
  have hh := (Real.continuous_exp.tendsto 0).comp hlog
  rw [exp_zero] at hh
  exact hh.congr' (hi.mono fun i h ↦ (rpow_def_of_pos h.2.1 _).symm)

theorem leading_ratio (hN : Tendsto N F atTop) (hσ : Tendsto σ F (𝓝 1))
    (ha : Tendsto a F (𝓝 1)) (hb : Tendsto b F (𝓝 t)) (hv : Tendsto v F (𝓝 0))
    (hi : ∀ᶠ i in F, a i ∈ Ico (1 / 2 : ℝ) 1 ∧ v i ∈ Ioo (0 : ℝ) 1 ∧ b i ≤ 1)
    (hw : Tendsto (fun i ↦ (1-a i)*log (N i)) F (𝓝 0))
    (hc : Tendsto (fun i ↦ contribution (a i) (b i) (v i)/N i) F (𝓝 (1/2:ℝ))) :
    Tendsto (fun i ↦ N i * (σ i * (tail (b i) (1-v i) + v i ^ a i / a i)) / (1-a i))
      F (𝓝 1) := by
  have hu := deficit_power_limit hN ha hb hv (hi.mono fun _ h ↦ ⟨h.1,h.2.1⟩) hw hc
  have ht := tilt_tendsto hb hv
  have ht' : Tendsto (fun i ↦ tail (b i) (1-v i) / v i) F (𝓝 1) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    · exact hi.mono fun _ h ↦ (contact_tail_bounds h.2.2 h.2.1).1
    exact hi.mono fun _ h ↦ (contact_tail_bounds h.2.2 h.2.1).2
  have hh := (hσ.mul ((ht'.mul hu).add (ha.inv₀ one_ne_zero))).div
    ((hc.mul (((ht.mul hu).const_add 1).pow 2))) (by norm_num)
  norm_num at hh
  refine hh.congr' ?_
  filter_upwards [hi,hN.eventually (eventually_gt_atTop 0)] with i hi hn
  obtain ⟨hai,hvi,_⟩ := hi
  have h₀ := hvi.1
  have h₁ : 0 < a i := by linarith [hai.1]
  have h₂ := sub_pos.mpr hai.2
  have h₃ : 0 < productFactor (a i) (b i) (v i) := by
    have ht₀ : 0 < tilt (b i) (v i) := rpow_pos_of_pos (sub_pos.mpr hvi.2) _
    unfold productFactor
    positivity
  change σ i * (tail (b i) (1-v i) / v i * v i ^ (1-a i) + (a i)⁻¹) /
    (contribution (a i) (b i) (v i) / N i * productFactor (a i) (b i) (v i)^2) = _
  rw [pole_identity hvi, rpow_sub h₀, rpow_one]
  field_simp

end Clearance
end Asymptotics.FKMLContact
