module
public import Asymptotics.Families.LeftPGWThresholdRaceJoint
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftPGWThresholdHeat
open LeftPGWThresholdTruth PowerLayerExperiment

theorem heat_integrable {a c : ℝ} (ha : 0<a) (hc : 0<c) :
    Integrable (fun d ↦ exp (-c*d)) (conditionalLaw a) := by
  let _ := conditionalLaw_probability ha
  apply (integrable_const (1:ℝ)).mono' (by fun_prop)
  filter_upwards [support_ae a] with d hd
  rw [Real.norm_of_nonneg (exp_pos _).le]
  exact exp_le_one_iff.mpr (mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr hc.le) hd)

theorem heat_integral {a c : ℝ} (ha : 0<a) (hc : 0<c) :
    (∫ d,exp (-c*d) ∂conditionalLaw a)≤a/c := by
  rw [integral_density ha]
  have hI : IntegrableOn (fun d ↦ a*exp (-c*d)) (Ici 0) := by
    rw [integrableOn_Ici_iff_integrableOn_Ioi]
    exact (integrableOn_exp_mul_Ioi (a:= -c) (neg_neg_of_pos hc) 0).const_mul _
  have h := setIntegral_mono_on ((integrable_density ha _).mp (heat_integrable ha hc)) hI
    measurableSet_Ici (fun d hd ↦ by
      rw [exp_truthLog ha]
      exact mul_le_mul_of_nonneg_right (conditionalDensity_bound ha d).2 (exp_pos _).le)
  apply h.trans_eq
  rw [integral_const_mul,integral_Ici_eq_integral_Ioi,integral_exp_mul_Ioi (neg_neg_of_pos hc)]
  simp [div_eq_mul_inv]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}

noncomputable def heatSum (s : IIDSample P (conditionalLaw a)) (R : ℝ) (n : ℕ) (w : Ω) :=
  ∑ i∈Finset.range n,exp (-(n:ℝ)*a/R*s.obs i w)

theorem heatSum_nonneg (s : IIDSample P (conditionalLaw a)) (R : ℝ) (n : ℕ) (w : Ω) :
    0≤heatSum s R n w := Finset.sum_nonneg fun _ _ ↦ (exp_pos _).le

theorem heatSum_expectation (ha : 0<a) (s : IIDSample P (conditionalLaw a)) {R : ℝ} (hR : 0<R) {n : ℕ} (hn : 0<n) :
    Integrable (heatSum s R n) P ∧ (∫ w,heatSum s R n w ∂P)≤R := by
  let c := (n:ℝ)*a/R
  have hc : 0<c := by unfold c; positivity
  have hEq (i : ℕ) : (fun w ↦ exp (-(n:ℝ)*a/R*s.obs i w))=(fun w ↦ exp (-c*s.obs i w)) := by
    funext w; congr 1; unfold c; ring
  have hi (i : ℕ) : Integrable (fun w ↦ exp (-(n:ℝ)*a/R*s.obs i w)) P := by
    rw [hEq]
    exact (s.law i).integrable_comp (heat_integrable ha hc)
  refine ⟨integrable_finsetSum _ (fun i _ ↦ hi i),?_⟩
  unfold heatSum
  rw [integral_finsetSum _ (fun i _ ↦ hi i)]
  calc
    _ ≤ ∑ i∈Finset.range n,a/c := by
      apply Finset.sum_le_sum
      intro i _
      rw [hEq]
      change (∫ w,((fun d ↦ exp (-c*d)) ∘ s.obs i) w ∂P)≤a/c
      rw [(s.law i).integral_comp (heat_integrable ha hc).aestronglyMeasurable]
      exact heat_integral ha hc
    _ = R := by
      simp only [Finset.sum_const,Finset.card_range,nsmul_eq_mul]
      have hnR : (n:ℝ)≠0 := by exact_mod_cast hn.ne'
      unfold c
      field_simp [hnR,ha.ne',hR.ne']

theorem heatSum_tight (ha : 0<a) (s : IIDSample P (conditionalLaw a)) {R : ℝ} (hR : 0<R) :
    BoundedInProbability P (heatSum s R) := by
  intro η hη
  obtain ⟨ε,hε,hεη⟩ : ∃ ε : ℝ,0<ε ∧ ENNReal.ofReal ε<η := by
    obtain ⟨e,he,hlt⟩ := exists_between hη
    have hfin : e≠⊤ := ne_top_of_lt hlt
    exact ⟨e.toReal,ENNReal.toReal_pos he.ne' hfin,by rwa [ENNReal.ofReal_toReal hfin]⟩
  let B := (R+1)/ε
  have hB : 0<B := by unfold B; positivity
  refine ⟨B,hB.le,?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  obtain ⟨hi,hmean⟩ := heatSum_expectation ha s hR hn
  have H := mul_meas_ge_le_integral_of_nonneg (μ:=P) (ae_of_all _ (heatSum_nonneg s R n)) hi B
  have hM : P.real {w | B≤heatSum s R n w}<ε := by
    have hh : B*P.real {w | B≤heatSum s R n w}≤R := H.trans hmean
    apply (lt_of_le_of_lt (show P.real {w | B≤heatSum s R n w}≤R/B from (le_div_iff₀ hB).mpr (by linarith only [hh])) _)
    apply (div_lt_iff₀ hB).mpr
    have he : ε*B=R+1 := by unfold B; field_simp [hε.ne']
    rw [he]
    linarith
  have hE : P {w | B≤heatSum s R n w}<ENNReal.ofReal ε := by
    rw [← ENNReal.ofReal_toReal (measure_ne_top P _)]
    exact (ENNReal.ofReal_lt_ofReal_iff hε).mpr hM
  apply lt_of_le_of_lt (measure_mono (t:={w | B≤heatSum s R n w}) ?_) (hE.trans hεη)
  intro w hw
  change B<‖heatSum s R n w‖ at hw
  rw [Real.norm_of_nonneg (heatSum_nonneg s R n w)] at hw
  exact hw.le

#print axioms heatSum_tight
end Asymptotics.LeftPGWThresholdHeat
