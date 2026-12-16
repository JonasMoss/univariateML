module

public import Asymptotics.Local.GainLimit
public import Asymptotics.Families.TukeyStrongGap
public import Asymptotics.Families.TukeyGainExpansion
public import Asymptotics.Families.TukeyGainMeasurable

set_option linter.style.header false

/-! # Joint Tukey fit, selection and likelihood gain limits

The limiting doubled gain is the squared information norm of the same
Gaussian or projected Gaussian vector that governs the estimate. At
the lower bound the joint law retains the indicator of exact contact.

## Deviations

The limiting gain is expressed as a Gaussian quadratic functional. No
identification with a named chi-square distribution is needed here.
The real-valued gain has a fallback on exceptional samples.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped InnerProductSpace
namespace Asymptotics.TukeyLambdaRegular.Seam

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : V} {k : ℕ}
local notation "E" => EuclideanSpace ℝ (Fin k)

variable (e : Fin k ↪ Fin 3) (hp : p ∈ trialDomain e) (hl : p 2 < 1 / 2)
  (s : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
  (hm : Frechet.ExtendedMaximizes s (fun x z ↦ logE x (slice e p z))
      (slice e p ⁻¹' trialDomain e) m)

theorem gainForm_continuous : Continuous (gainForm (p := p) e) := by
  unfold gainForm
  fun_prop

include hp hl hm

/-- The fallback agrees with a finite difference of extended likelihoods
at the global maximum and the true parameter with high probability. -/
theorem reported_gain_valid :
    Tendsto (fun n ↦ P {ω | ¬ (
      Maximizer (trialDomain e ∩ range (slice e p)) (fun i : Fin n ↦ s.obs i ω)
        (slice e p (m.estimate n ω)) ∧
      ∃ a b : ℝ, (∑ i : Fin n, logE (s.obs i ω) (slice e p (m.estimate n ω))) = (a : EReal) ∧
        (∑ i : Fin n, logE (s.obs i ω) p) = (b : EReal) ∧ reportedGain e s m n ω = a - b)})
      atTop (𝓝 0) := by
  obtain ⟨K,_,hw⟩ := fit_event e hp hl s m hm
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hw
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards with n
  apply measure_mono
  rintro ω hbad ⟨ha,hfit⟩
  have hp' : p ∈ trialDomain e ∩ range (slice e p) :=
    ⟨hp,Held.freeTruth e p,by simp [slice,Held.chart]⟩
  have hq := (ha.max_inside hp' hfit).le
  have ht := ha.sum_coe (q := p) (by rw [sub_self,norm_zero]; exact (norm_nonneg _).trans hq)
  apply hbad
  refine ⟨hfit,_,_,ha.sum_coe hq,ht,?_⟩
  rw [reportedGain, ite_eq_left (trialDomain_wide e hfit.1.1), logGain, sampleLogLikelihood,
    sampleLogLikelihood, Fin.sum_univ_eq_sum_range
      (fun i ↦ Real.log (density (s.obs i ω) (slice e p (m.estimate n ω)))),
    Fin.sum_univ_eq_sum_range (fun i ↦ Real.log (density (s.obs i ω) p))]

theorem reported_gain_expansion :
    TendstoInMeasure P (fun n ω ↦ 2 * reportedGain e s m n ω -
      gainForm (p := p) e (rootNError m.estimate (Held.freeTruth e p) n ω))
      atTop (fun _ ↦ 0) := by
  have h := gain_expansion e hp hl s m hm
  rw [tendstoInMeasure_iff_norm] at h ⊢
  intro ε hε
  have hall := (reportedGain_eq e s m hm).add (h ε hε)
  rw [zero_add] at hall
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hall
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards with n
  apply le_trans _ (measure_union_le _ _)
  apply measure_mono
  intro ω hbad
  apply or_iff_not_imp_left.mpr
  intro h'
  have he : reportedGain e s m n ω = fittedGain e s m n ω := not_not.mp h'
  simpa only [Set.mem_ofPred_eq,he] using hbad

theorem interior_gain_limit (hint : 0 ∈ range e → 2 ∈ range e → -1 < p 2) :
    TendstoInDistribution (fun n ω ↦ (rootNError m.estimate (Held.freeTruth e p) n ω,
      2 * reportedGain e s m n ω)) atTop
      (fun z : E ↦ (z, gainForm (p := p) e z)) (fun _ ↦ P)
      (multivariateGaussian 0 ((information p).submatrix e e)⁻¹) := by
  have h := (interior_exact_limit e hp hl s m hm hint).2.1.2
  exact joint_gain_limit h (gainForm_continuous (p := p) e)
    (reportedGain_measurable e s m (trialDomain_wide e hp)) (reported_gain_expansion e hp hl s m hm)

theorem boundary_gain_limit (hmu : 0 ∈ range e) (hb : p 2 = -1) (j : Fin k) (hj : e j = 2) :
    let x := rootNError m.estimate (Held.freeTruth e p)
    let v : E := EuclideanSpace.single j 1
    let proj := boundStep (p := p) e j
    TendstoInDistribution (fun n ω ↦ ((x n ω, if ⟪v, x n ω⟫_ℝ = 0 then (1 : ℝ) else 0),
      2 * reportedGain e s m n ω)) atTop
      (fun z : E ↦ ((proj z, if ⟪v, z⟫_ℝ ≤ 0 then (1 : ℝ) else 0),
        gainForm (p := p) e (proj z))) (fun _ ↦ P)
      (multivariateGaussian 0 ((information p).submatrix e e)⁻¹) := by
  have h := (boundary_exact_limit e hp hl s m hm hmu hb j hj).1.2.2.1
  have hc : Continuous (fun z : E × ℝ ↦ gainForm (p := p) e z.1) :=
    (gainForm_continuous (p := p) e).comp continuous_fst
  exact joint_gain_limit h hc (reportedGain_measurable e s m (trialDomain_wide e hp))
    (reported_gain_expansion e hp hl s m hm)

end Asymptotics.TukeyLambdaRegular.Seam
