module

public import Asymptotics.Families.GB2CubicPhysical

set_option linter.style.header false

/-! # GB2 and held-minimum Feller–Pareto on original observations

The fit uses only the observations and the held minimum. Translation
of the log join carries the finite likelihood to the centered experiment.
This works for any tie selected by the measurable rule. The unknown
center and rates enter only in the analysis of that rule.

## Deviations

The true law is a shifted exponential transform of the two-sided
exponential law. Finite-sample selection outside attainment is arbitrary.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift SgedSubunit Face
open GB2Edge (Physical positivePhysical logExcessDensity)
noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {A B e μ : ℝ} {n : ℕ}

def originalLaw (A B e μ : ℝ) := (law A B).map (fun y ↦ μ + exp (e + y))

def centered (s : IIDSample P (originalLaw A B e μ)) : IIDSample P (law A B) where
  obs i ω := log (s.obs i ω - μ) - e
  independent := s.independent.comp (fun _ x ↦ log (x - μ) - e) (fun _ ↦ by fun_prop)
  law i := by
    have h : HasLaw (fun x ↦ log (x - μ) - e) (law A B) (originalLaw A B e μ) := by
      refine ⟨(by fun_prop : Measurable _).aemeasurable,?_⟩
      rw [originalLaw,Measure.map_map (by fun_prop) (by fun_prop)]
      simp [Function.comp_def]
    exact h.comp (s.law i)

def rawCode (μ : ℝ) (x : Fin n → ℝ) := fit (fun j ↦ log (x j - μ))

def physical (c : Code) : Physical :=
  ((exp c.2)⁻¹,exp c.1.2.1 * exp c.2,exp c.1.2.2 * exp c.2,exp c.1.1)

def originalFit (μ : ℝ) (x : Fin n → ℝ) := physical (rawCode μ x)

theorem originalFit_meas (μ : ℝ) (n : ℕ) : Measurable (originalFit (n := n) μ) := by
  have hp : Measurable physical := by unfold physical; fun_prop
  exact hp.comp ((measurable_fit n).comp (by fun_prop :
    Measurable (fun x : Fin n → ℝ ↦ fun j ↦ log (x j - μ))))

def sample (s : IIDSample P (originalLaw A B e μ)) (n : ℕ) (ω : Ω) (j : Fin n) := s.obs j ω

def translate (A B e : ℝ) (c : Code) :=
  (relative A B (c.1.1 - e) (exp c.1.2.1) (exp c.1.2.2),exp c.2)

def translatedFit (s : IIDSample P (originalLaw A B e μ)) (n : ℕ) (ω : Ω) :=
  translate A B e (rawCode μ (sample s n ω))

theorem parameters_translate (hA : 0 < A) (hB : 0 < B) (e : ℝ) (c : Code) :
    parameters A B e (translate A B e c) = physical c := by
  simp [parameters,translate,relative,physical,mul_div_cancel₀ _ hA.ne',
    mul_div_cancel₀ _ hB.ne']

omit [IsProbabilityMeasure P] in
theorem translatedFit_meas (s : IIDSample P (originalLaw A B e μ)) (n : ℕ) :
    AEMeasurable (translatedFit s n) P := by
  have ht : Continuous (translate A B e) := by
    unfold translate relative
    apply Continuous.prodMk _ (by fun_prop)
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
    apply continuous_pi
    intro j
    fin_cases j <;> simp only [Nat.succ_eq_add_one, Nat.reduceAdd, Fin.zero_eta, Fin.isValue,
      Fin.mk_one, Fin.reduceFinMk, Matrix.cons_val_one, Matrix.cons_val_zero,
      Matrix.cons_val] <;> fun_prop
  exact (ht.measurable.comp (measurable_fit n)).comp_aemeasurable
    (aemeasurable_pi_iff.mpr fun i ↦ (by fun_prop :
      Measurable (fun x : ℝ ↦ log (x - μ))).comp_aemeasurable (s.law i).aemeasurable)

omit [IsProbabilityMeasure P] in
theorem translate_value (s : IIDSample P (originalLaw A B e μ)) (n : ℕ) (ω : Ω) (c : Code) :
    value (fun j ↦ log (sample s n ω j - μ)) c =
      jointLog n (data (centered s) ω) (exp c.2) (c.1.1 - e,exp c.1.2.1,exp c.1.2.2) := by
  unfold value
  rw [jointLog_smooth _ _ (exp_pos _) (show 0 < (rates c).2.1 ∧ 0 < (rates c).2.2 from
    ⟨exp_pos _,exp_pos _⟩),jointLog_smooth _ _ (exp_pos _) ⟨exp_pos _,exp_pos _⟩]
  refine Finset.sum_congr rfl fun i hi ↦ ?_
  simp [GB2LogLaw.logDensity_eq,rates,pad,Finset.mem_range.mp hi,sample,data,centered]

omit [IsProbabilityMeasure P] in
theorem translated_wins (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (originalLaw A B e μ))
    {ω : Ω} {z : Triple × ℝ} (hz : Global (centered s) n ω z) (ht : 0 < z.2) :
    Global (centered s) n ω (translatedFit s n ω) := by
  let x := fun j ↦ log (sample s n ω j - μ)
  let c : Code := ((z.1 0 + e,log (A*z.1 1),log (B*z.1 2)),log z.2)
  have he : value x c = jointLog n (data (centered s) ω) z.2 (regular A B z.1) := by
    unfold x
    rw [translate_value]
    simp [c,regular,exp_log ht,exp_log (mul_pos hA hz.1.1),exp_log (mul_pos hB hz.1.2)]
  have hm (b : Code) : value x b ≤ value x c := by
    rw [he]
    unfold x
    rw [translate_value]
    have h := hz.compare hA hB
      (relative_mem hA hB (b.1.1 - e) (exp_pos b.1.2.1) (exp_pos b.1.2.2)) (exp_pos b.2).le
    rw [relative_regular hA hB] at h
    exact h
  have hf : value x c ≤ value x (fit x) := (selector n).choose_spec.2 x ⟨c,hm⟩ c
  rw [he] at hf
  unfold x at hf
  rw [translate_value] at hf
  refine ⟨relative_mem hA hB _ (exp_pos _) (exp_pos _),(exp_pos _).le,?_⟩
  intro D g hg hy
  apply (hz.2.2 D g hg hy).trans
  dsimp only [translatedFit,translate]
  rw [relative_regular hA hB]
  exact hf

theorem translated_global (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (originalLaw A B e μ)) :
    ∀ᶠ i in highProbability P, Global (centered s) i.1 i.2 (translatedFit s i.1 i.2) := by
  filter_upwards [estimate_global hA hB (centered s)] with i hi
  exact translated_wins hA hB s hi.1 hi.2

end
end Asymptotics.GB2Cubic
end
