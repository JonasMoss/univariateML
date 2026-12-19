module

public import Asymptotics.Families.GB2CubicOriginal
public import Asymptotics.Families.GB2CubicLogRates

set_option linter.style.header false

/-! # Global double Pareto limit for the GB2 and Feller–Pareto fit

On observations above a held minimum the fitted quadruple maximizes
the likelihood over all positive tuples with probability tending
to one. Its scaled coordinates and log likelihood gain over truth
converge jointly. Zero minimum gives ordinary GB2.

## Deviations

The true double Pareto law is specified by its log excesses.
The theorem concerns exact maximization and permits ties.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift SgedSubunit Face
open GB2Edge (Physical positivePhysical logExcessDensity)
noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {A B e μ : ℝ} {n : ℕ}

def logScore (μ : ℝ) (x : Fin n → ℝ) (p : Physical) :=
  ∑ j, logExcessDensity p μ (x j)

def truthScore (A B e μ : ℝ) (x : Fin n → ℝ) :=
  ∑ j, (GB2DoubleParetoEnvelope.limitLog A B 0 (log (x j - μ) - e) - log (x j - μ))

def originalGain (A B e μ : ℝ) (x : Fin n → ℝ) :=
  logScore μ x (originalFit μ x) - truthScore A B e μ x

omit [IsProbabilityMeasure P] in
theorem logScore_eq (s : IIDSample P (originalLaw A B e μ)) (n : ℕ) (ω : Ω)
    {z : Triple × ℝ} (hA : 0 < A) (hB : 0 < B) (hq : z.1 ∈ fixedRateDomain) (ht : 0 < z.2) :
    logScore μ (sample s n ω) (parameters A B e z) =
      jointLog n (data (centered s) ω) z.2 (regular A B z.1) -
        ∑ j : Fin n, log (s.obs j ω - μ) := by
  have hp : 0 < (regular A B z.1).2.1 ∧ 0 < (regular A B z.1).2.2 :=
    ⟨mul_pos hA hq.1,mul_pos hB hq.2⟩
  rw [jointLog_smooth _ _ ht hp,← Fin.sum_univ_eq_sum_range,← Finset.sum_sub_distrib]
  refine Finset.sum_congr rfl fun j _ ↦ ?_
  simp only [logExcessDensity,parameters,log_exp,GB2LogLaw.logDensity_eq,regular,
    data,centered,sample,sub_add_eq_sub_sub]

omit [IsProbabilityMeasure P] in
theorem originalGain_eq (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (originalLaw A B e μ))
    (n : ℕ) (ω : Ω) :
    originalGain A B e μ (sample s n ω) =
      contrastAt (centered s) n ω (translatedFit s n ω).1 (translatedFit s n ω).2 := by
  have he : originalFit μ (sample s n ω) = parameters A B e (translatedFit s n ω) :=
    (parameters_translate hA hB _ _).symm
  have hq : (translatedFit s n ω).1 ∈ fixedRateDomain :=
    relative_mem hA hB _ (exp_pos _) (exp_pos _)
  rw [originalGain,he,logScore_eq s n ω hA hB hq (exp_pos _),contrastAt,
    jointLog_sharp,← Fin.sum_univ_eq_sum_range,truthScore,Finset.sum_sub_distrib]
  exact sub_sub_sub_cancel_right _ _ _

omit [IsProbabilityMeasure P] in
theorem physical_max (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (originalLaw A B e μ))
    {ω : Ω} (hw : Global (centered s) n ω (translatedFit s n ω)) :
    ∀ p : Physical, positivePhysical p →
      logScore μ (sample s n ω) p ≤ logScore μ (sample s n ω) (originalFit μ (sample s n ω)) := by
  rintro ⟨a,p,q,b⟩ ⟨ha,hp,hq,hb⟩
  let w := relative A B (log b - e) (p*a) (q*a)
  have hq' : w ∈ fixedRateDomain := relative_mem hA hB _ (mul_pos hp ha) (mul_pos hq ha)
  have he : parameters A B e (w,a⁻¹) = (a,p,q,b) := by
    simp [w,parameters,relative,mul_div_cancel₀ _ hA.ne',mul_div_cancel₀ _ hB.ne',
      mul_inv_cancel_right₀ ha.ne',exp_log hb]
  have hf : originalFit μ (sample s n ω) = parameters A B e (translatedFit s n ω) :=
    (parameters_translate hA hB _ _).symm
  rw [← he,hf,logScore_eq s n ω (z := (w,a⁻¹)) hA hB hq' (inv_pos.mpr ha),
    logScore_eq s n ω hA hB hw.1 (exp_pos _)]
  exact sub_le_sub (hw.compare hA hB hq' (inv_pos.mpr ha).le) le_rfl

theorem original_max (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (originalLaw A B e μ)) :
    ∀ᶠ i in highProbability P, let x := sample s i.1 i.2
      (∀ j, μ < x j) ∧ positivePhysical (originalFit μ x) ∧
        ∀ p : Physical, positivePhysical p → logScore μ x p ≤ logScore μ x (originalFit μ x) := by
  have hs : ∀ᵐ ω ∂P, ∀ j, μ < s.obs j ω := by
    apply ae_all_iff.mpr
    intro j
    have h := s.law j
    have hm : MeasurableSet {x : ℝ | μ < x} := measurableSet_Ioi
    apply (ae_map_iff h.aemeasurable hm).mp
    rw [h.map_eq,originalLaw]
    exact (ae_map_iff (by fun_prop) hm).mpr (ae_of_all _ fun _ ↦ lt_add_of_pos_right _ (exp_pos _))
  have hs' : ∀ᶠ i in highProbability P, ∀ j, μ < s.obs j i.2 := by
    rw [highProbability_iff]
    exact tendsto_const_nhds.congr (fun _ ↦ (ae_iff.mp hs).symm)
  filter_upwards [hs',translated_global hA hB s] with i hi hw
  refine ⟨fun j ↦ hi j,?_,physical_max hA hB s hw⟩
  unfold originalFit physical positivePhysical
  exact ⟨by positivity,by positivity,by positivity,exp_pos _⟩

theorem original_law (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (originalLaw A B e μ)) :
    ∃ H : ProbabilityMeasure Field, HalfLaw A B H ∧ (∀ᵐ f ∂(H : Measure Field), Solved f) ∧
      TendstoInDistribution (fitted (centered s) (translatedFit s)) atTop (fittedLimit A B)
        (fun _ ↦ P) ((H : Measure Field).prod (normal A B)) ∧
      TendstoInDistribution (logFitted (centered s) (translatedFit s)) atTop (logLimit A B)
        (fun _ ↦ P) ((H : Measure Field).prod (normal A B)) ∧
      TendstoInDistribution (fun n ω ↦ let x := sample s n ω
        (rescaled e n (originalFit μ x),originalGain A B e μ x)) atTop (physicalLimit A B e)
        (fun _ ↦ P) ((H : Measure Field).prod (normal A B)) := by
  obtain ⟨H,hh,hw,hs⟩ := half_line_argmax hA hB (centered s)
  have hj := joint_law hh hw hs (translatedFit_meas s) (translated_global hA hB s)
  refine ⟨H,hh,hs,hj,log_law hj,(physical_law e hs hj).congr ?_ (ae_of_all _ fun _ ↦ rfl)⟩
  intro n
  refine ae_of_all _ fun ω ↦ Prod.ext ?_ (originalGain_eq hA hB s n ω).symm
  exact congrArg (rescaled e n) (parameters_translate hA hB _ _)

end
end Asymptotics.GB2Cubic
end
