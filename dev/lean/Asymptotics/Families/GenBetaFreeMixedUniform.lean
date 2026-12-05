module

public import Asymptotics.Families.GenBetaConditionalFreeContrast
public import Asymptotics.Families.GenBetaPoweredNuisance

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.GenBetaFreeMixedUniform

open GenBetaPowerLocal GenBetaMoving GenBetaFreeNuisance GenBetaConditionalFreeContrast
open GenBetaConditionalTransfer GenBetaHeldPowerMixed
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

/-- The powered endpoint chart gives physical log-distance clearance
without a bound on the upper tail of the original distances. -/
theorem physical_clearance {c d u : ℝ} (hc : 0<c) (hu : 0<1+u)
    (hg : 0<transform c d+u) :
    (transform c d+u)/(c*(1+u))≤d-threshold c u := by
  have h := Real.log_le_sub_one_of_pos (div_pos (exp_pos (-(c*d))) hu)
  rw [Real.log_div (exp_ne_zero _) hu.ne',Real.log_exp] at h
  unfold threshold
  apply (div_le_iff₀ (mul_pos hc hu)).mpr
  have hh := (le_div_iff₀ hu).mp (show -c*d-log (1+u)+1 ≤ exp (-(c*d))/(1+u) from by linarith)
  unfold transform
  nlinarith [show (d-(-log (1+u)/c))*(c*(1+u))=
    (c*d+log (1+u))*(1+u) by field_simp [hc.ne']; ring]

theorem threshold_abs_bound {c u : ℝ} (hc : 0<c) (hu : |u|≤1/2) :
    |threshold c u|≤2* |u|/c := by
  have H := NSBetaMixedContrast.log_shift_bound (x:=1) one_pos (by simpa using hu)
  rw [log_one,sub_zero,div_one] at H
  unfold threshold
  rw [abs_div,abs_neg,abs_of_pos hc]
  exact div_le_div_of_nonneg_right H hc.le

noncomputable def mixedContrast {n : ℕ} (d : Fin n→ℝ) (p q : V) (u : ℝ) :=
  ∑ i,(kernel p q (d i+u)-kernel p q (d i))

theorem mixed_sum_bound {p q : V} (hp : p∈positiveDomain) (hq : q∈positiveDomain)
    (hq1 : ‖q-p‖≤1) {n : ℕ} (d : Fin n→ℝ) (u W : ℝ)
    (hW : 1≤W) (hd : ∀ i,0<d i) (hgap : ∀ i,d i/W≤d i+u) :
    |mixedContrast d p q u|≤‖q-p‖* |u| *(C p*(n:ℝ)+W*(∑ i,(d i)⁻¹)) := by
  unfold mixedContrast
  apply (Finset.abs_sum_le_sum_abs _ _).trans
  have hWp : 0<W := zero_lt_one.trans_le hW
  have H (i : Fin n) : |kernel p q (d i+u)-kernel p q (d i)|≤
      ‖q-p‖* |u| *(C p+W*(d i)⁻¹) := by
    have H := mixed_bound hp hq hq1 ((div_pos (hd i) hWp).trans_le (hgap i)) (hd i)
    rw [add_sub_cancel_left] at H
    apply H.trans
    have HH := NSBetaMixedUniform.log_shift_ratio (hd i) hW (hgap i)
    have he : ‖q-p‖*(C p* |u|+W* |u|/d i)=‖q-p‖* |u| *(C p+W*(d i)⁻¹) := by ring
    rw [← he]
    exact mul_le_mul_of_nonneg_left (add_le_add_right HH _) (norm_nonneg _)
  apply (Finset.sum_le_sum (fun i _ ↦ H i)).trans_eq
  rw [← Finset.mul_sum,Finset.sum_add_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum]
  ring

/-- On every fixed relative-clearance window, the physical free-power
endpoint/nuisance interaction is uniformly negligible at the mixed rates. -/
theorem uniform_mixed {p : V} (hp : p∈positiveDomain) (ha : 1<p 2)
    (s : IIDSample P (physicalLaw 0 p)) (r : ℕ→ℝ)
    (hr : Tendsto r atTop atTop)
    (hRatio : Tendsto (fun (n : ℕ) ↦ sqrt (n:ℝ)/r n) atTop (𝓝 0))
    (M R W ε : ℝ) (hM : 0<M) (hR : 0<R) (hW : 1≤W) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ u : ℝ,∃ q : V,|u|≤M/r n ∧
      q∈positiveDomain ∧ ‖q-p‖≤R/sqrt (n:ℝ) ∧
      (∀ i : Fin n,s.obs i w/W≤s.obs i w+u) ∧
      ε≤|mixedContrast (fun i : Fin n ↦ s.obs i w) p q u|}) atTop (𝓝 0) := by
  let := physicalLaw_probability hp 0
  have he := GenBetaEdge.edge hp
  have hi := Edge.inverse_moment_integrable he.1 he.2 1 (by simpa using ha)
  simp only [pow_one] at hi
  let f : ℝ→ℝ := fun x ↦ x⁻¹
  let U (n : ℕ) w := M*R*(sqrt (n:ℝ)/r n)*(C p+W*empiricalMean s f n w)
  have hU : TendstoInMeasure P U atTop (fun _ ↦ 0) := by
    have hm : Measurable f := by unfold f; fun_prop
    apply tendstoInMeasure_of_tendsto_ae
    · intro n
      have h := Finset.aemeasurable_fun_sum (Finset.range n)
        (fun i _ ↦ hm.comp_aemeasurable (s.law i).aemeasurable)
      exact ((((h.const_smul (n:ℝ)⁻¹).const_mul W).const_add (C p)).const_mul _).aestronglyMeasurable
    · filter_upwards [s.empiricalMean_tendsto_ae hm hi] with w hw
      have H := (hRatio.const_mul (M*R)).mul ((hw.const_mul W).const_add (C p))
      simpa [U,zero_mul] using H
  have hpos : ∀ᵐ w ∂P,∀ i,0<s.obs i w := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (show Measurable (fun x : ℝ ↦ 0<x) by fun_prop)).mpr he.1.distance_pos
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (tendstoInMeasure_iff_norm.mp hU ε hε) (Eventually.of_forall fun _ ↦ bot_le) ?_
  have hs : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hr.eventually (eventually_gt_atTop 0),hs.eventually (eventually_gt_atTop R),
    eventually_gt_atTop (0:ℕ)] with n hr' hs' hn
  apply measure_mono_ae
  filter_upwards [hpos] with w hw
  rintro ⟨u,q,hu,hq,hqnorm,hgap,herr⟩
  have hs0 : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hq1 : ‖q-p‖≤1 := hqnorm.trans ((div_le_iff₀ hs0).mpr (by linarith))
  have H := mixed_sum_bound hp hq hq1 (fun i : Fin n ↦ s.obs i w) u W hW (fun i ↦ hw i) hgap
  have hsum : 0≤∑ i : Fin n,(s.obs i w)⁻¹ :=
    Finset.sum_nonneg fun i _ ↦ (inv_pos.mpr (hw i)).le
  have hh := mul_le_mul_of_nonneg_right (mul_le_mul hqnorm hu (abs_nonneg _) (by positivity))
    (by positivity [C_pos hp,hsum,show 0≤W by linarith] :
      0≤C p*(n:ℝ)+W*(∑ i : Fin n,(s.obs i w)⁻¹))
  have hEq : (R/sqrt (n:ℝ))*(M/r n)*(C p*(n:ℝ)+W*(∑ i : Fin n,(s.obs i w)⁻¹))=U n w := by
    unfold U empiricalMean f
    rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (s.obs i w)⁻¹)]
    simp only [smul_eq_mul]
    have hn' : (n:ℝ)≠0 := Nat.cast_ne_zero.mpr hn.ne'
    field_simp [hs0.ne',hr'.ne',hn']
    ring_nf
    rw [sq_sqrt (Nat.cast_nonneg n)]
    ring
  rw [hEq] at hh
  change ε≤‖U n w-0‖
  rw [sub_zero,Real.norm_eq_abs]
  exact ((herr.trans H).trans hh).trans (le_abs_self _)

end Asymptotics.GenBetaFreeMixedUniform
