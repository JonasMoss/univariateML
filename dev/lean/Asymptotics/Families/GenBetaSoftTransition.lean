module

public import Asymptotics.Families.GenBetaSoftLocal
public import Asymptotics.Families.LeftGammaClosure

set_option linter.style.header false

/-! # The fitted generalized beta transition location

The sharp transition is the observed minimum. For a finite fit the
reported location is log q divided by the power. Its scaled discrepancy
from the reflected left gamma endpoint is the fitted width times a log
shape ratio. Tightness suffices to make this discrepancy negligible.

## Deviations

The location of a finite fit is a transition in the density. Its
support still extends to the original endpoint.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaSoft
noncomputable section

open ProbabilityTheory Face LeftGammaRace
open scoped ENNReal
variable {n : ℕ} {r c : ℝ} {x : Fin n → ℝ} {v : ℝ × ℝ} {q : ℝ}

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {s : IIDSample P (expMeasure r)} {m : EstimatorSequence Ω (ℝ × ℝ)}
  {Q : EstimatorSequence Ω ℝ}

open LeftGammaClosure Twopiece4GedProfilePath

def transition (s : IIDSample P (expMeasure r)) (c : ℝ)
    (m : EstimatorSequence Ω (ℝ × ℝ)) (Q : EstimatorSequence Ω ℝ) (n : ℕ) (ω : Ω) :=
  if (m.estimate n ω).2 = 0 then c + Threshold.sampleMin s n ω
  else log (Q.estimate n ω) / (n * r / (m.estimate n ω).2)

def scaled (s : IIDSample P (expMeasure r)) (c : ℝ)
    (m : EstimatorSequence Ω (ℝ × ℝ)) (Q : EstimatorSequence Ω ℝ) (n : ℕ) (ω : Ω) :=
  n * r * (transition s c m Q n ω - c)

omit [IsProbabilityMeasure P] in
theorem scaled_measurable (s : IIDSample P (expMeasure r)) (c : ℝ)
    (m : EstimatorSequence Ω (ℝ × ℝ)) (Q : EstimatorSequence Ω ℝ) (n : ℕ) :
    AEMeasurable (scaled s c m Q n) P := by
  have hm := (m.measurable_estimate n).snd
  have hQ := Q.measurable_estimate n
  have hs := Threshold.aemeasurable_sampleMin s n
  have f : Measurable (fun z : ℝ × ℝ × ℝ ↦
      if z.1 = 0 then c + z.2.1 else log z.2.2 / (n * r / z.1)) :=
    Measurable.ite (measurableSet_eq_fun measurable_fst measurable_const)
      (by fun_prop) (by fun_prop)
  exact ((f.comp_aemeasurable (hm.aemeasurable.prodMk
    (hs.prodMk hQ.aemeasurable))).sub_const c).const_mul _

theorem transition_eq (hn : 0 < n) (hr : 0 < r) {a p : ℝ} (ha : 0 < a)
    (hp : 0 < p) (hq : 0 < q) (x : Fin n → ℝ) (c : ℝ) :
    n * r * (log q / a - c) + scaledEndpoint hn r x (p*a, n*r/a) =
      n*r/a * log (q / trial (fun j ↦ c + x j) a p) := by
  have hs := scaled_shape hn hr ha hp x c q
  have ht := trial_pos hn (fun j ↦ c + x j) a hp
  have hn' : (0:ℝ) < n := by positivity
  have he : 0 < n * r / a := by positivity
  have hZ := zero_lt_one.trans_le (normalizedSum_bounds hn (rawMarks r x) he.le).1
  have h := congrArg log hs
  rw [log_mul hq.ne' (exp_pos _).ne', log_exp, log_mul (div_pos hq ht).ne'
    (div_pos (mul_pos hn' hp) hZ).ne', log_div (mul_pos hn' hp).ne' hZ.ne'] at h
  have ha' : p * a / r * (n * r / a) = n * p := by field_simp
  change n * r * (log q / a - c) + (-first hn (rawMarks r x) +
    n*r/a * log (normalizedSum hn (rawMarks r x) (n*r/a) / (p*a/r * (n*r/a)))) = _
  rw [ha', log_div hZ.ne' (mul_pos hn' hp).ne']
  unfold contact at h
  rw [show log (q / trial (fun j ↦ c + x j) a p) =
    log q + -(a * (c - -first hn (rawMarks r x) / (n * r))) -
      (log (n * p) - log (normalizedSum hn (rawMarks r x) (n * r / a))) by linarith]
  field_simp
  ring

theorem Global.transition_small (hw : Global s c m Q) (hr : 0 < r) (hc : 0 < c) :
    TendstoInMeasure P (fun n ω ↦ scaled s c m Q n ω + endpointEstimate s m n ω)
      atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε he
  have hl := preliminary hr hc s
  have he' : ∀ᶠ i in highProbability P,
      |scaled s c m Q i.1 i.2 + endpointEstimate s m i.1 i.2| < ε := by
    apply highProbability_of_bounded (hw.tight hr hc hl)
    intro R hR
    obtain ⟨δ, hd, hδ⟩ := Metric.continuousAt_iff.mp (continuousAt_log one_ne_zero)
      (ε / R) (by positivity)
    obtain ⟨A, hA⟩ := eventually_atTop.mp
      ((shape_recovery hc (half_pos hr) hd).and (eventually_ge_atTop (2*r)))
    filter_upwards [hw, hl A (r/2) (half_pos hr), positive_data s,
      highProbability_atTop P (eventually_gt_atTop (0 : ℕ))] with i hi hf hx hn hR'
    let x : Fin i.1 → ℝ := fun j ↦ s.obs j i.2
    let y := fun j ↦ c + x j
    unfold scaled transition endpointEstimate
    rw [dite_eq_left hn]
    rcases hi hn with ⟨hp, hz, hb⟩ | ⟨a, p, ha, hp, hq, hv, hb⟩
    · have hv : m.estimate i.1 i.2 = ((m.estimate i.1 i.2).1, 0) := Prod.ext rfl hz
      rw [ite_eq_left hz, hv, scaledEndpoint_zero hn hr, contact_sample hn hr s]
      simpa using he
    have hl' := hf a p _ ha hp hq ((sharp_truth hn hr hx).trans (hb.1 _ hr))
    obtain ⟨hs, ha'⟩ := hA a hl'.1
    obtain ⟨h₁, h₂⟩ := abs_lt.mp hl'.2
    have hp' : p ≤ 1 := (le_of_mul_le_mul_right (by linarith : p * a ≤ 1 * a) ha)
    have ht := trial_pos hn y a hp
    have hk := hs hn y (fun j ↦ le_add_of_nonneg_right (hx j)) p ⟨hp, hp'⟩
      (by linarith) _ hq (hb.2 _ _ _ ha hp ht)
    have hu := hδ (show dist (Q.estimate i.1 i.2 / trial y a p) 1 < δ by
      rwa [Real.dist_eq])
    rw [Real.dist_eq, log_one, sub_zero] at hu
    have hτ : 0 < i.1 * r / a := by positivity
    rw [hv] at hR' ⊢
    change ‖i.1 * r / a‖ ≤ R at hR'
    rw [Real.norm_eq_abs, abs_of_pos hτ] at hR'
    simp only [ite_eq_right hτ.ne', div_div_cancel₀ (by positivity : (i.1 : ℝ) * r ≠ 0)]
    rw [transition_eq hn hr ha hp hq, abs_mul, abs_of_pos hτ]
    exact lt_of_le_of_lt (mul_le_mul_of_nonneg_right hR' (abs_nonneg _))
      ((lt_div_iff₀' hR).mp hu)
  simpa only [not_lt, sub_zero, Real.norm_eq_abs] using highProbability_iff.mp he'

end
end Asymptotics.GenBetaSoft
end
