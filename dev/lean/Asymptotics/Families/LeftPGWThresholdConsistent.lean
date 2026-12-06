module
public import Asymptotics.Families.LeftPGWThresholdLarge
import all UnivariateML.Family.PGWEnvelope
import all Asymptotics.Families.BurrSeamConfine

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftPGWThresholdConsistent
open PowerLayerExperiment LeftPGWThresholdTruth LeftPGWThresholdCollar LeftPGWThresholdLarge WeibullClan
open BurrSeamConfine (window mean_le mean_affine)
open UnivariateML.PGWEnvelope (loss softplus logistic point_bounds softplus_pos softplus_lower logistic_pos logistic_le_one logistic_le_exp loss_antitone)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}

theorem truth_mean_event (ha : 0<a) (s : IIDSample P (conditionalLaw a)) :
    ∃ T : ℝ, ∃ J : ℕ→Set Ω,Tendsto (fun n ↦ P (J n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w,w∈J n → T≤empiricalMean s (truthLog a) n w := by
  let T := (∫ d,truthLog a d ∂conditionalLaw a)-1
  let J (n : ℕ) : Set Ω := {w | T≤empiricalMean s (truthLog a) n w}
  refine ⟨T,J,?_ ,fun _ _ h ↦ h⟩
  apply nullEvent_failure
  · intro n
    exact nullMeasurableSet_le aemeasurable_const
      ((Finset.aemeasurable_fun_sum _ fun i _ ↦ ((truthLog_continuous a).measurable.comp_aemeasurable
        (s.law i).aemeasurable)).const_smul ((n:ℝ)⁻¹))
  · filter_upwards [s.empiricalMean_tendsto_ae (truthLog_continuous a).measurable (truth_integrable ha)] with w hw
    exact (hw.eventually_const_lt (by dsimp [T]; linarith)).mono fun n h ↦ h.le

/-- Uniform entry into the large-power collar, with bounded effective
rate and log endpoint. The upper endpoint bound can be made
arbitrarily close to the true endpoint before the rate comparison. -/
theorem preliminary_collar (ha : 0<a) (s : IIDSample P (conditionalLaw a)) :
    ∃ lo hi D : ℝ,0<lo ∧ 0<hi ∧ 0<D ∧
     ∀ R>0,∀ ε>0,∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w,0<n → w∈G n → ∀ q∈chartDomain,
       (∑ i : Fin n,truthLog a (s.obs i w))≤∑ i : Fin n,PGW.logChartDensity (s.obs i w) q →
       R<q.1 ∧ q.1*q.2.2∈Icc lo hi ∧ q.2.1∈Icc (-D) ε := by
  let _ := conditionalLaw_probability ha
  obtain ⟨T,J,hJ,hJ'⟩ := truth_mean_event ha s
  obtain ⟨η₁,hη₁,hW₁⟩ := window_event_pos ha s (show (0:ℝ)≤1 by norm_num) (by norm_num : (1:ℝ)<2)
  obtain ⟨η₂,hη₂,hW₂⟩ := window_event_pos ha s (show (0:ℝ)≤4 by norm_num) (by norm_num : (4:ℝ)<5)
  obtain ⟨B,hB,hb⟩ := location_upper ha s (T:=T) hη₁ hη₂
  obtain ⟨lo,hi,D,hlo,hhi,hD,hbox⟩ := rate_location_bounds ha s (T:=T) hη₂
  refine ⟨lo,hi,D,hlo,hhi,hD,?_⟩
  intro R hR ε hε
  obtain ⟨η,hη,hW⟩ := window_event_pos ha s (l:=0) (u:=ε/2) le_rfl (half_pos hε)
  let B' := max (max R B) ((|log hi-T|+1)/(η*(ε/2)))
  have hB' : 0<B' := hR.trans_le ((le_max_left _ _).trans (le_max_left _ _))
  obtain ⟨H,hH,hH'⟩ := bounded_shape_loses ha s hB'
  refine ⟨fun n ↦ (((event s 1 2 η₁ n∩event s 4 5 η₂ n)∩J n)∩event s 0 (ε/2) η n)∩H n,
    GenGammaFreePowerConfine.failure_inter (GenGammaFreePowerConfine.failure_inter
      (GenGammaFreePowerConfine.failure_inter (GenGammaFreePowerConfine.failure_inter hW₁ hW₂) hJ) hW) hH,?_⟩
  intro n w hn hw q hq hwin
  have hb' : B'<q.1 := by
    by_contra! h
    have H := hH' n w hn hw.2 (PGW.closedChart q) (PGW.closedChart_mem hq) h
    simp_rw [PGW.closedLog_chart hq] at H
    exact H.not_ge hwin
  have hT : T≤empiricalMean s (fun d ↦ PGW.logChartDensity d q) n w :=
    (hJ' n w hw.1.1.2).trans (by
      unfold empiricalMean
      simpa only [smul_eq_mul,← Fin.sum_univ_eq_sum_range] using
        mul_le_mul_of_nonneg_left hwin (inv_nonneg.mpr (Nat.cast_nonneg n)))
  have hv' : q.2.1<3 := hb n w hw.1.1.1.1 hw.1.1.1.2 q hq
     (((le_max_right R B).trans (le_max_left _ _)).trans_lt hb') hT
  obtain ⟨hk,hvlow⟩ := hbox n w hw.1.1.1.2 q hq hv' hT
  refine ⟨((le_max_left R B).trans (le_max_left _ _)).trans_lt hb',hk,⟨hvlow,?_⟩⟩
  by_contra! hvbad
  let k := q.1*q.2.2
  have hk0 : 0<k := mul_pos hq.1 hq.2
  have hpoint (y : ℝ) : PGW.logChartDensity y q≤log hi-q.1*(ε/2)*window 0 (ε/2) y := by
    rw [point_eq y hq]
    have hh := log_le_log hk0 hk.2
    have hL : loss (q.2.2*softplus (q.1*(y-q.2.1)))≤0 := by unfold loss; linarith [add_one_le_exp (q.2.2*softplus (q.1*(y-q.2.1)))]
    rw [log_mul hk0.ne' (logistic_pos _).ne']
    by_cases hy : y∈Ioo (0:ℝ) (ε/2)
    · rw [window,indicator_of_mem hy,mul_one]
      have H := log_le_log (logistic_pos (q.1*(y-q.2.1))) (logistic_le_exp _)
      rw [log_exp] at H
      nlinarith only [H,hL,hh,mul_le_mul_of_nonneg_left (show y-q.2.1≤ -(ε/2) by linarith [hy.2]) hq.1.le]
    · rw [window,indicator_of_notMem hy,mul_zero,sub_zero]
      linarith [log_nonpos (logistic_pos (q.1*(y-q.2.1))).le (logistic_le_one _)]
  have H := mean_le s (n:=n) (w:=w) hpoint
  rw [mean_affine s hn] at H
  have HW := mul_le_mul_of_nonneg_left hw.1.2.2 (mul_nonneg hq.1.le (half_pos hε).le)
  have hB'' := (div_lt_iff₀ (mul_pos hη (half_pos hε))).mp ((le_max_right _ _).trans_lt hb')
  nlinarith only [H,hT,HW,hB'',le_abs_self (log hi-T)]

noncomputable def bulkUpper (y : ℝ) (q : ℝ×ℝ) := log q.1 + loss (q.1*max (y-q.2) 0)

theorem bulk_upper {q : PGW.Param} (hq : q∈chartDomain) (y : ℝ) :
    PGW.logChartDensity y q≤bulkUpper y (q.1*q.2.2,q.2.1) := by
  let k := q.1*q.2.2
  have hk : 0<k := mul_pos hq.1 hq.2
  rw [point_eq y hq]
  have hu : k*max (y-q.2.1) 0≤q.2.2*softplus (q.1*(y-q.2.1)) := by
    rw [mul_max_of_nonneg _ _ hk.le,mul_zero]
    apply max_le
    · have H := mul_le_mul_of_nonneg_left (softplus_lower (q.1*(y-q.2.1))) hq.2.le
      unfold k
      linarith
    · exact (mul_pos hq.2 (softplus_pos _)).le
  have hL := loss_antitone (mul_nonneg hk.le (le_max_right _ _)) hu
  have hlog := log_le_log (mul_pos hk (logistic_pos (q.1*(y-q.2.1)))) (mul_le_of_le_one_right hk.le (logistic_le_one _))
  unfold bulkUpper
  exact add_le_add hlog hL

#print axioms preliminary_collar
#print axioms bulk_upper
end Asymptotics.LeftPGWThresholdConsistent
