module
public import Asymptotics.Families.HalfSelectionGraph
import Mathlib.MeasureTheory.Integral.IntegralEqImproper

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.HalfSelectionTail
open HalfSelectionGraph
open UnivariateML.SkewLSGaussian (Φ cdf_pos cdf_lt_one cdf_strictMono cdf_continuous)
open HalfNormalSelectionConfine (V D selection)
open HalfNormalSelectionRate (transition selection_transition)
open HalfStudentNormalConfine (Q H)
open SgedHalfFaceExperiment (halfLaw halfDensity peak peak_pos halfDensity_nonneg halfDensity_measurable)

theorem factor_selection {q : V} (hq : q∈D) (hs : 0<q 2) (x : ℝ) :
    selection (q 2) ((x-q 0)/q 1)=factor (q 0) (transition q) x := by
  by_cases h : q 2=1
  · have hz := (HalfNormalSelectionWidth.transition_zero_iff hq hs).mpr h
    rw [h,hz]
    simp only [selection,factor,ite_true,one_ne_zero]
    congr 1
    rw [le_div_iff₀ hq.1,zero_mul,sub_nonneg]
  · have hz : transition q≠0 := fun hz ↦ h ((HalfNormalSelectionWidth.transition_zero_iff hq hs).mp hz)
    rw [selection_transition hq ⟨hs,lt_of_le_of_ne hq.2.2 h⟩,factor,if_neg hz]

theorem factor_scale {n : ℝ} (hn : 0<n) (d a x : ℝ) :
    factor (n*d) (n*a) (n*x)=factor d a x := by
  by_cases ha : a=0
  · simp [factor,ha,show n*d≤n*x ↔ d≤x from mul_le_mul_iff_of_pos_left hn]
  · rw [factor,factor,if_neg (mul_ne_zero hn.ne' ha),if_neg ha,← mul_sub,
      mul_div_mul_left _ _ hn.ne']

noncomputable def envelope (R x : ℝ) := 1-Φ ((x-R)/R)

theorem envelope_nonneg (R x : ℝ) : 0≤envelope R x := sub_nonneg.mpr (cdf_lt_one _).le

theorem factor_defect_bound {R : ℝ} (hR : 0<R) {p : ℝ×ℝ} (hp : p∈box R)
    {x : ℝ} (hx : R<x) : 1-factor p.1 p.2 x≤envelope R x := by
  have hd : p.1≤R := hp.1.2
  have ha : 0≤p.2 := hp.2.1
  have hAR : p.2≤R := hp.2.2
  by_cases hz : p.2=0
  · simp [factor,hz,hd.trans hx.le,envelope_nonneg]
  · have hA : 0<p.2 := lt_of_le_of_ne ha (Ne.symm hz)
    rw [factor,if_neg hz,envelope]
    have h : (x-R)/R≤(x-p.1)/p.2 := by
      calc
        _ ≤ (x-R)/p.2 := div_le_div_of_nonneg_left (sub_nonneg.mpr hx.le) hA hAR
        _ ≤ _ := div_le_div_of_nonneg_right (by linarith) hA.le
    linarith [cdf_strictMono.monotone h]

/-- A multiplicative tail omission is bounded by the sum of the
omitted defects. This avoids log singularities at hard contacts. -/
theorem prod_defect_le {ι : Type*} (s : Finset ι) (f : ι→ℝ)
    (h0 : ∀ i,0≤f i) (h1 : ∀ i,f i≤1) :
    1-∏ i∈s,f i≤∑ i∈s,(1-f i) := by
  classical
  induction s using Finset.induction_on with
  | empty => simp
  | @insert i s hi ih =>
    rw [Finset.prod_insert hi,Finset.sum_insert hi]
    have hp : 0≤∏ j∈s,f j := Finset.prod_nonneg fun j _ ↦ h0 j
    have h := mul_nonneg (sub_nonneg.mpr (h1 i))
      (sub_nonneg.mpr (Finset.prod_le_one₀ (s:=s) (fun j _ ↦ h0 j) (fun j _ ↦ h1 j)))
    nlinarith

noncomputable def tail (R L x : ℝ) := (Ioi L).indicator (envelope R) x

theorem tail_nonneg (R L x : ℝ) : 0≤tail R L x := by
  unfold tail
  by_cases h : x∈Ioi L <;> simp [h,envelope_nonneg]

theorem tail_measurable (R L : ℝ) : Measurable (tail R L) :=
  ((continuous_const.sub (cdf_continuous.comp (by fun_prop : Continuous (fun x : ℝ ↦ (x-R)/R)))).measurable).indicator measurableSet_Ioi

/-- Uniform finite-sample bound for deleting all marks beyond the
truncation radius, simultaneously over the join/transition box. -/
theorem truncate_error {k : ℕ} {R L : ℝ} (hR : 0<R) (hL : R≤L)
    (u : Fin k→ℝ) {p : ℝ×ℝ} (hp : p∈box R) :
    0≤(∏ i,if u i≤L then factor p.1 p.2 (u i) else 1)-
      ∏ i,factor p.1 p.2 (u i) ∧
    (∏ i,if u i≤L then factor p.1 p.2 (u i) else 1)-
      ∏ i,factor p.1 p.2 (u i)≤∑ i,tail R L (u i) := by
  classical
  let f (i : Fin k) := factor p.1 p.2 (u i)
  let g (i : Fin k) := if u i≤L then f i else 1
  let h (i : Fin k) := if u i≤L then 1 else f i
  have hg (i) : 0≤g i ∧ g i≤1 := by unfold g; split <;> simp [f,factor_bounds]
  have hh (i) : 0≤h i ∧ h i≤1 := by unfold h; split <;> simp [f,factor_bounds]
  have he : (∏ i,f i)=(∏ i,g i)*(∏ i,h i) := by
    rw [← Finset.prod_mul_distrib]
    apply Finset.prod_congr rfl
    intro i _
    by_cases hi : u i≤L <;> simp [g,h,hi]
  change 0≤(∏ i,g i)-(∏ i,f i) ∧ (∏ i,g i)-(∏ i,f i)≤(∑ i,tail R L (u i)) 
  rw [he]
  have hgp : 0≤∏ i,g i := Finset.prod_nonneg fun i _ ↦ (hg i).1
  have hgp1 : (∏ i,g i)≤1 := Finset.prod_le_one₀ (fun i _ ↦ (hg i).1) (fun i _ ↦ (hg i).2)
  have hhp : (∏ i,h i)≤1 := Finset.prod_le_one₀ (fun i _ ↦ (hh i).1) (fun i _ ↦ (hh i).2)
  have hprod := prod_defect_le Finset.univ h (fun i ↦ (hh i).1) (fun i ↦ (hh i).2)
  have hs : (∑ i,(1-h i))≤(∑ i,tail R L (u i)) := by
    apply Finset.sum_le_sum
    intro i _
    by_cases hi : u i≤L
    · simp [h,hi,tail,not_lt.mpr hi]
    · simpa [h,hi,tail,lt_of_not_ge hi,f] using
        factor_defect_bound hR hp (hL.trans_lt (lt_of_not_ge hi))
  constructor
  · nlinarith [mul_nonneg hgp (sub_nonneg.mpr hhp)]
  · nlinarith [mul_nonneg (sub_nonneg.mpr hgp1) (sub_nonneg.mpr hhp)]

theorem envelope_integrable {R : ℝ} (hR : 0<R) :
    IntegrableOn (envelope R) (Ioi (0:ℝ)) :=
  Twopiece2HalfJoint.gaussian_selection_defect hR R

theorem tail_integral_zero (R : ℝ) :
    Tendsto (fun L : ℝ ↦ ∫ x in Ioi L,envelope R x) atTop (𝓝 0) :=
  tendsto_integral_Ioi_zero tendsto_id


theorem tail_le_one (R L x : ℝ) : tail R L x≤1 := by
  by_cases hx : x∈Ioi L
  · simp [tail,hx,envelope,(cdf_pos _).le]
  · simp [tail,hx]

theorem tail_integrable {b : ℝ} (hb : 0<b) (R L n : ℝ) :
    Integrable (fun x ↦ tail R L (n*x)) (Q b) := by
  let _ : IsProbabilityMeasure (Q b) := SgedHalfFaceExperiment.half_probability (v:=2) (by norm_num)
    (show 0<sqrt 2*b by positivity)
  apply Integrable.of_bound ((tail_measurable R L).comp (by fun_prop : Measurable (fun x : ℝ ↦ n*x))).aestronglyMeasurable 1
  exact ae_of_all _ fun x ↦ by
    change ‖tail R L (n*x)‖≤1
    rw [Real.norm_of_nonneg (tail_nonneg _ _ _)]
    exact tail_le_one _ _ _

/-- A uniform expectation envelope for the omitted part of the actual
normal sample, independent of the sample size. -/
theorem tail_expectation {b R L n : ℝ} (hb : 0<b) (hR : 0<R) (hL : R≤L) (hn : 0<n) :
    n*(∫ x,tail R L (n*x) ∂Q b)≤peak 2 (sqrt 2*b)*(∫ x in Ioi L,envelope R x) := by
  let B := sqrt 2*b
  have hB : 0<B := by positivity
  have hv : 0<(2:ℝ) := by norm_num
  have hL0 : 0<L := hR.trans_le hL
  let c := peak 2 B
  have hc : 0<c := peak_pos hv hB
  have hp := halfDensity_measurable 2 B
  have hn0 := halfDensity_nonneg hv hB
  have hν : Q b=(volume.restrict (Ioi (0:ℝ))).withDensity
      (fun x ↦ ENNReal.ofReal (halfDensity 2 B x)) := rfl
  have hInt : IntegrableOn (fun x ↦ envelope R (n*x)) (Ioi (L/n)) := by
    apply (integrableOn_Ioi_comp_mul_left_iff (envelope R) (L/n) hn).2
    rw [mul_div_cancel₀ _ hn.ne']
    exact (envelope_integrable hR).mono_set (Ioi_subset_Ioi hL0.le)
  rw [hν,integral_withDensity_eq_integral_toReal_smul hp.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp_rw [ENNReal.toReal_ofReal (hn0 _),smul_eq_mul]
  have he : (fun x : ℝ ↦ halfDensity 2 B x*tail R L (n*x))=
      (Ioi (L/n)).indicator (fun x ↦ halfDensity 2 B x*envelope R (n*x)) := by
    funext x
    by_cases hx : L/n<x
    · have hnx : L<n*x := by rw [div_lt_iff₀ hn] at hx; linarith
      simp [tail,hx,hnx]
    · have hnx : ¬L<n*x := by intro hh; apply hx; exact (div_lt_iff₀ hn).mpr (by linarith)
      simp [tail,hx,hnx]
  rw [he,integral_indicator measurableSet_Ioi,Measure.restrict_restrict measurableSet_Ioi]
  have hset : Ioi (L/n)∩Ioi (0:ℝ)=Ioi (L/n) := inter_eq_left.mpr
    (Ioi_subset_Ioi (div_nonneg hL0.le hn.le))
  rw [hset]
  have hi : IntegrableOn (fun x ↦ halfDensity 2 B x*envelope R (n*x)) (Ioi (L/n)) := by
    apply (hInt.const_mul c).mono'
      ((hp.mul ((continuous_const.sub (cdf_continuous.comp (by fun_prop : Continuous (fun x : ℝ ↦ (n*x-R)/R)))).measurable)).aestronglyMeasurable)
    exact ae_of_all _ fun x ↦ by
      change ‖halfDensity 2 B x*envelope R (n*x)‖≤c*envelope R (n*x)
      rw [Real.norm_of_nonneg (mul_nonneg (hn0 _) (envelope_nonneg _ _))]
      apply mul_le_mul_of_nonneg_right _ (envelope_nonneg _ _)
      unfold halfDensity c
      exact mul_le_of_le_one_right hc.le (exp_le_one_iff.mpr (neg_nonpos.mpr (by rw [Real.rpow_two]; positivity)))
  have hle : (∫ x in Ioi (L/n),halfDensity 2 B x*envelope R (n*x))≤
      ∫ x in Ioi (L/n),c*envelope R (n*x) := by
    apply integral_mono_ae hi (hInt.const_mul c)
    exact ae_of_all _ fun x ↦ by
      apply mul_le_mul_of_nonneg_right _ (envelope_nonneg _ _)
      unfold halfDensity c
      exact mul_le_of_le_one_right hc.le (exp_le_one_iff.mpr (neg_nonpos.mpr (by rw [Real.rpow_two]; positivity)))
  apply (mul_le_mul_of_nonneg_left hle hn.le).trans_eq
  rw [integral_const_mul,integral_comp_mul_left_Ioi _ _ hn,mul_div_cancel₀ _ hn.ne',smul_eq_mul]
  field_simp [hn.ne']
  exact mul_comm _ _

#print axioms tail_expectation
#print axioms truncate_error
#print axioms factor_selection
#print axioms tail_integral_zero
end Asymptotics.HalfSelectionTail
end
