module
public import Asymptotics.Families.Twopiece2UniformConfine
public import Asymptotics.Basic.Limit
import all Asymptotics.Threshold.Uniform
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

/-! # The reciprocal-shape rate at uniform truth, held or moving mean

Bounded shapes, compact n/df windows and large n/df windows are excluded
for every trial location. The held-mean statements are the slice `m = μ`
of the moving-mean ones. -/

namespace Asymptotics.Twopiece2MovingUniformWindow
open Threshold GedUniformHeldMoments
open Twopiece2UniformPeel (gain_ratio width_ratio)

/-- A fixed positive inverse-shape window on the 1/n scale cannot
compete with the uniform face, at any trial location, on a sample having
even one observation within a bounded rescaled distance of the trial
radius one. -/
theorem window_exclusion {a b R σ : ℝ} (ha : 0<a) (hab : a≤b)
    (hR : 0≤R) (hσ : 0<σ) :
    ∀ᶠ n : ℕ in atTop, ∀ (x : Fin n → ℝ) (μ : ℝ),
      (∃ i : Fin n, 1-R/(n:ℝ)≤|x i-μ|/(sqrt 3*σ)) →
      ∀ v : ℝ, (n:ℝ)/b≤v → v≤(n:ℝ)/a →
        UnivariateML.Ged.logLik v x (μ,σ)+(n:ℝ)*log (2*(sqrt 3*σ))<0 := by
  have hb : 0<b := ha.trans_le hab
  let C := exp (-(eulerMascheroniConstant+1))
  let D := exp (-R/a)/2
  have hC : 0<C := exp_pos _
  have hD : 0<D := half_pos (exp_pos _)
  let e := C*D/(2*b)
  have he : 0<e := by dsimp [e]; positivity
  obtain ⟨δ,hδ,hδ'⟩ := mem_nhdsGT_iff_exists_Ioc_subset.mp
    (gain_ratio.eventually (Iio_mem_nhds he))
  obtain ⟨d,hd,hd'⟩ := mem_nhdsGT_iff_exists_Ioc_subset.mp
    (width_ratio.eventually (Iio_mem_nhds (show eulerMascheroniConstant<eulerMascheroniConstant+1 by linarith)))
  have hpow := Asymptotics.Ged.soft_edge_power (-R) a ha
  have hlim : Tendsto (fun n : ℕ ↦ (1-R/(n:ℝ))^((n:ℝ)/a)) atTop (𝓝 (exp (-R/a))) := by
    simpa [sub_eq_add_neg,neg_div] using hpow
  have hDp : D<exp (-R/a) := by dsimp [D]; linarith [exp_pos (-R/a)]
  obtain ⟨N,hN⟩ := exists_nat_gt (max (R+1) (max (b/δ) (b/d)))
  filter_upwards [eventually_ge_atTop N,hlim.eventually (Ioi_mem_nhds hDp)] with n hn hpow'
  have hbig : max (R+1) (max (b/δ) (b/d)) < (n:ℝ) := hN.trans_le (Nat.cast_le.mpr hn)
  have hn' : 0<(n:ℝ) := by linarith [le_max_left (R+1) (max (b/δ) (b/d))]
  have hbase : 0<1-R/(n:ℝ) := by
    have h := (div_lt_one hn').2 (show R<(n:ℝ) by linarith [le_max_left (R+1) (max (b/δ) (b/d))])
    linarith
  intro x μ hx v hvlo hvhi
  have hv : 0<v := (div_pos hn' hb).trans_le hvlo
  have ht : v⁻¹≤b/n := by
    simpa [one_div,div_eq_mul_inv,mul_comm] using inv_anti₀ (div_pos hn' hb) hvlo
  have hnt : (n:ℝ)*v⁻¹≤b := by
    have h := mul_le_mul_of_nonneg_left ht hn'.le
    rw [show (n:ℝ)*(b/n)=b by field_simp [hn'.ne']] at h
    exact h
  have hδv : v⁻¹∈Ioc (0:ℝ) δ := ⟨inv_pos.mpr hv,ht.trans (by
    apply (div_le_iff₀ hn').2
    have hh : b/δ<(n:ℝ) := (le_max_left _ _).trans_lt ((le_max_right _ _).trans_lt hbig)
    nlinarith [(div_lt_iff₀ hδ).mp hh])⟩
  have hdv : v⁻¹∈Ioc (0:ℝ) d := ⟨inv_pos.mpr hv,ht.trans (by
    apply (div_le_iff₀ hn').2
    have hh : b/d<(n:ℝ) := (le_max_right _ _).trans_lt ((le_max_right _ _).trans_lt hbig)
    nlinarith [(div_lt_iff₀ hd).mp hh])⟩
  have hg : gain v⁻¹/v⁻¹<e := hδ' hδv
  have hw : widthLog v⁻¹/v⁻¹<eulerMascheroniConstant+1 := hd' hdv
  rw [div_inv_eq_mul] at hg hw
  have hgain : (n:ℝ)*gain v⁻¹≤C*D/2 := by
    have h := mul_le_mul_of_nonneg_left hg.le ((mul_nonneg hn'.le (inv_pos.mpr hv).le))
    rw [show (n:ℝ)*v⁻¹*(gain v⁻¹*v)=(n:ℝ)*gain v⁻¹ by field_simp [hv.ne']] at h
    have hh := h.trans (mul_le_mul_of_nonneg_right hnt he.le)
    dsimp [e] at hh
    rw [show b*(C*D/(2*b))=C*D/2 by field_simp [hb.ne']] at hh
    exact hh
  have hwidth : C<exp (-(v*widthLog v⁻¹)) := by
    unfold C
    apply exp_lt_exp.mpr
    linarith only [hw,show widthLog v⁻¹*v=v*widthLog v⁻¹ by ring]
  obtain ⟨i,hi⟩ := hx
  let r := |x i-μ|/(sqrt 3*σ)
  have hr : 0≤r := hbase.le.trans hi
  have hcost : D<r^v := by
    apply hpow'.trans_le
    exact (rpow_le_rpow_of_exponent_ge hbase (by
      have h := div_nonneg hR hn'.le
      linarith) hvhi).trans (rpow_le_rpow hbase.le hi hv.le)
  have hp : D<∑ j : Fin n,(|x j-μ|/(sqrt 3*σ))^v :=
    hcost.trans_le (Finset.single_le_sum (f:=fun j : Fin n ↦ (|x j-μ|/(sqrt 3*σ))^v)
      (fun j _ ↦ rpow_nonneg (by positivity) _) (Finset.mem_univ i))
  rw [held_contrast hv hσ x μ]
  have hfull := mul_lt_mul hwidth hp.le hD (exp_pos _).le
  nlinarith

/-- Under the actual uniform law no asymptotically competitive fit
occupies a compact positive n/df window, whatever its location.
This refutes a nondegenerate positive n/df optimizer on such a window;
it does not exclude n/df tending to infinity. -/
theorem competitive_window_probability {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {a b μ σ : ℝ} (ha : 0<a) (hab : a≤b) (hσ : 0<σ)
    (sample : IIDSample P (uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ))) :
    Tendsto (fun n : ℕ ↦ P {w | ∃ m v : ℝ, (n:ℝ)/b≤v ∧ v≤(n:ℝ)/a ∧
      0≤UnivariateML.Ged.logLik v (fun i : Fin n ↦ sample.obs i w) (m,σ)+
        (n:ℝ)*log (2*(sqrt 3*σ))}) atTop (𝓝 0) := by
  let ρ := sqrt 3*σ
  have hρ : 0<ρ := by dsimp [ρ]; positivity
  have hwidth : μ-ρ<μ+ρ := by linarith
  let _ := uniformLaw_probability hwidth
  let _ := isProbabilityMeasure_expMeasure (one_div_pos.mpr (sub_pos.mpr hwidth))
  have hlim := uniform_joint_limit hwidth sample
  rw [tendsto_order]
  refine ⟨fun x hx ↦ Eventually.of_forall fun _ ↦ hx.trans_le bot_le,?_⟩
  intro ε hε
  obtain ⟨R,hR,htail⟩ := boundedInProbability_of_limit hlim ε hε
  have hsupp : ∀ᵐ w ∂P, ∀ i : ℕ, sample.obs i w∈Ioo (μ-ρ) (μ+ρ) := by
    apply ae_all_iff.mpr
    intro i
    have hz : uniformLaw (μ-ρ) (μ+ρ) (Ioo (μ-ρ) (μ+ρ))ᶜ=0 := by
      rw [uniformLaw,Measure.smul_apply,Measure.restrict_apply measurableSet_Ioo.compl,
        compl_inter_self,measure_empty,smul_zero]
    rw [ae_iff]
    rw [← (sample.law i).map_eq,Measure.map_apply_of_aemeasurable (sample.law i).aemeasurable measurableSet_Ioo.compl] at hz
    exact hz
  filter_upwards [htail,eventually_gt_atTop (0:ℕ),
    window_exclusion ha hab (div_nonneg hR hρ.le) hσ] with n hn hn' hnE
  refine (measure_mono_ae ?_).trans_lt hn
  filter_upwards [hsupp] with w hw
  rintro ⟨m,v,hv,hv',hcomp⟩
  by_contra! hh
  have hright : (n:ℝ)*(μ+ρ-sampleMax sample n w)≤R :=
    (le_abs_self _).trans (norm_snd_le _ |>.trans hh)
  have hleft : (n:ℝ)*(sampleMin sample n w-(μ-ρ))≤R :=
    (le_abs_self _).trans (norm_fst_le _ |>.trans hh)
  have hnpos : 0<(n:ℝ) := Nat.cast_pos.mpr hn'
  have hmin : μ+ρ-R/n≤sampleMax sample n w := by
    have h : μ+ρ-sampleMax sample n w≤R/n := (le_div_iff₀ hnpos).mpr (by simpa only [mul_comm] using hright)
    linarith
  have hmax : sampleMin sample n w≤μ-ρ+R/n := by
    have h : sampleMin sample n w-(μ-ρ)≤R/n := (le_div_iff₀ hnpos).mpr (by simpa only [mul_comm] using hleft)
    linarith
  have hEq : (1-R/ρ/(n:ℝ))*ρ=ρ-R/n := by field_simp [hρ.ne',hnpos.ne']
  have hex : ∃ i : Fin n, 1-(R/ρ)/(n:ℝ)≤|sample.obs i w-m|/ρ := by
    by_cases hm : m≤μ
    · have hex : ∃ i : ℕ, i<n ∧ μ+ρ-R/n≤sample.obs i w := by
        by_contra! h
        exact (not_lt_of_ge hmin) ((sampleMax_lt_iff sample hn' w _).mpr h)
      obtain ⟨i,hi,he⟩ := hex
      refine ⟨⟨i,hi⟩,?_⟩
      apply (le_div_iff₀ hρ).2
      rw [hEq]
      change ρ-R/n≤|sample.obs i w-m|
      linarith [le_abs_self (sample.obs i w-m)]
    · have hex : ∃ i : ℕ, i<n ∧ sample.obs i w≤μ-ρ+R/n := by
        by_contra! h
        exact (not_lt_of_ge hmax) ((lt_sampleMin_iff sample hn' w _).mpr h)
      obtain ⟨i,hi,he⟩ := hex
      refine ⟨⟨i,hi⟩,?_⟩
      apply (le_div_iff₀ hρ).2
      rw [hEq]
      change ρ-R/n≤|sample.obs i w-m|
      linarith [neg_abs_le (sample.obs i w-m)]
  exact (not_lt_of_ge hcomp) (hnE (fun j : Fin n ↦ sample.obs j w) m hex v hv hv')

end Asymptotics.Twopiece2MovingUniformWindow

namespace Asymptotics.Twopiece2MovingUniformRate
open Threshold

/-- The held-SD, free-location GED estimator escapes faster than n in
shape. Every fit at least as competitive as the uniform trace has
reciprocal df o_P(1/n). -/
theorem competitive_reciprocal_shape {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ σ : ℝ} (hσ : 0<σ)
    (sample : IIDSample P (uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ)))
    {a : ℝ} (ha : 0<a) :
    Tendsto (fun n : ℕ ↦ P {w | ∃ m v : ℝ, 1≤v ∧ v≤(n:ℝ)/a ∧
      0≤UnivariateML.Ged.logLik v (fun i : Fin n ↦ sample.obs i w) (m,σ)+
        (n:ℝ)*log (2*(sqrt 3*σ))}) atTop (𝓝 0) := by
  obtain ⟨V,hV,hlarge⟩ := Twopiece2MovingUniformPeel.large_window_probability hσ sample
  rw [tendsto_order]
  refine ⟨fun x hx ↦ Eventually.of_forall fun _ ↦ hx.trans_le bot_le,?_⟩
  intro η hη
  let e := min η 1/3
  have he : 0<e := ENNReal.div_pos (lt_min hη one_pos).ne' (by norm_num)
  have het : e≠∞ := ENNReal.div_ne_top ((min_le_right η 1).trans_lt (by norm_num)).ne (by norm_num)
  obtain ⟨B,hB⟩ := exists_gt (max a (64/e.toReal))
  have haB : a≤B := (le_max_left _ _).trans hB.le
  have hBp : 0<B := ha.trans_le haB
  have hsmall : ENNReal.ofReal (64/B)<e := by
    rw [← ENNReal.ofReal_toReal het]
    apply (ENNReal.ofReal_lt_ofReal_iff (ENNReal.toReal_pos he.ne' het)).mpr
    exact (div_lt_iff₀ hBp).2 (by
      have h := (div_lt_iff₀ (ENNReal.toReal_pos he.ne' het)).mp ((le_max_right _ _).trans_lt hB)
      nlinarith)
  let L (n : ℕ) := {w | ∃ m : ℝ, ∃ v∈Icc (1:ℝ) V,
    0≤UnivariateML.Ged.logLik v (fun i : Fin n ↦ sample.obs i w) (m,σ)+(n:ℝ)*log (2*(sqrt 3*σ))}
  let C (n : ℕ) := {w | ∃ m v : ℝ, (n:ℝ)/B≤v ∧ v≤(n:ℝ)/a ∧
    0≤UnivariateML.Ged.logLik v (fun i : Fin n ↦ sample.obs i w) (m,σ)+(n:ℝ)*log (2*(sqrt 3*σ))}
  let H (n : ℕ) := {w | ∃ m v : ℝ, V≤v ∧ v≤(n:ℝ)/B ∧
    0≤UnivariateML.Ged.logLik v (fun i : Fin n ↦ sample.obs i w) (m,σ)+(n:ℝ)*log (2*(sqrt 3*σ))}
  have hL : Tendsto (fun n ↦ P (L n)) atTop (𝓝 0) :=
    Twopiece2MovingUniformConfine.competitive_finite_shape_probability hσ V sample
  have hC : Tendsto (fun n ↦ P (C n)) atTop (𝓝 0) :=
    Twopiece2MovingUniformWindow.competitive_window_probability ha haB hσ sample
  filter_upwards [eventually_gt_atTop (0:ℕ),hL.eventually (Iio_mem_nhds he),
    hC.eventually (Iio_mem_nhds he)] with n hn hnL hnC
  have hsub : {w | ∃ m v : ℝ, 1≤v ∧ v≤(n:ℝ)/a ∧
      0≤UnivariateML.Ged.logLik v (fun i : Fin n ↦ sample.obs i w) (m,σ)+
        (n:ℝ)*log (2*(sqrt 3*σ))}⊆ (L n ∪ C n)∪H n := by
    rintro w ⟨m,v,hv,hv',hcomp⟩
    by_cases h : v≤V
    · exact Or.inl (Or.inl ⟨m,v,⟨hv,h⟩,hcomp⟩)
    · by_cases ht : v≤(n:ℝ)/B
      · exact Or.inr ⟨m,v,le_of_not_ge h,ht,hcomp⟩
      · exact Or.inl (Or.inr ⟨m,v,le_of_not_ge ht,hv',hcomp⟩)
  have hH : P (H n)<e := (hlarge B hBp n hn).trans_lt hsmall
  refine (measure_mono hsub).trans_lt ((measure_union_le _ _).trans_lt ?_)
  have hh : P (L n ∪ C n)<e+e :=
    (measure_union_le _ _).trans_lt (ENNReal.add_lt_add hnL hnC)
  have hsum : P (L n∪C n)+P (H n)<e+e+e :=
    ENNReal.add_lt_add hh hH
  refine hsum.trans_le ?_
  have heq : e+e+e=min η 1 := by
    rw [← two_mul,← add_one_mul,show (2:ℝ≥0∞)+1=3 by norm_num]
    exact ENNReal.mul_div_cancel (by norm_num) (by norm_num)
  rw [heq]
  exact min_le_left _ _

end Asymptotics.Twopiece2MovingUniformRate

namespace Asymptotics.Twopiece2HeldUniformWindow
open Threshold

/-- Under the actual uniform law no asymptotically competitive fit
with both moments held occupies a compact positive n/df window. -/
theorem competitive_window_probability {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {a b μ σ : ℝ} (ha : 0<a) (hab : a≤b) (hσ : 0<σ)
    (sample : IIDSample P (uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ))) :
    Tendsto (fun n : ℕ ↦ P {w | ∃ v : ℝ, (n:ℝ)/b≤v ∧ v≤(n:ℝ)/a ∧
      0≤UnivariateML.Ged.logLik v (fun i : Fin n ↦ sample.obs i w) (μ,σ)+
        (n:ℝ)*log (2*(sqrt 3*σ))}) atTop (𝓝 0) :=
  tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (Twopiece2MovingUniformWindow.competitive_window_probability ha hab hσ sample)
    (Eventually.of_forall fun _ ↦ bot_le)
    (Eventually.of_forall fun _ ↦ measure_mono (by rintro w ⟨v,hv⟩; exact ⟨μ,v,hv⟩))

end Asymptotics.Twopiece2HeldUniformWindow

namespace Asymptotics.Twopiece2HeldUniformRate
open Threshold

/-- The true held-mean/SD GED estimator escapes faster than n in
shape. Every fit at least as competitive as the uniform trace has
reciprocal df o_P(1/n). -/
theorem competitive_reciprocal_shape {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ σ : ℝ} (hσ : 0<σ)
    (sample : IIDSample P (uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ)))
    {a : ℝ} (ha : 0<a) :
    Tendsto (fun n : ℕ ↦ P {w | ∃ v : ℝ, 1≤v ∧ v≤(n:ℝ)/a ∧
      0≤UnivariateML.Ged.logLik v (fun i : Fin n ↦ sample.obs i w) (μ,σ)+
        (n:ℝ)*log (2*(sqrt 3*σ))}) atTop (𝓝 0) :=
  tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (Twopiece2MovingUniformRate.competitive_reciprocal_shape hσ sample ha)
    (Eventually.of_forall fun _ ↦ bot_le)
    (Eventually.of_forall fun _ ↦ measure_mono (by rintro w ⟨v,hv⟩; exact ⟨μ,v,hv⟩))

end Asymptotics.Twopiece2HeldUniformRate
