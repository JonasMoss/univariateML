module

public import Asymptotics.Families.HuberWindowRefit
public import Asymptotics.Families.HuberWindowSelect

set_option linter.style.header false

/-! # Joint selection and the unrestricted profile on a cutoff window

A continuous curve on every sample is obtained using a fixed auxiliary
rectangle. With probability tending to one it gives the unrestricted
profile simultaneously for all cutoffs. The same event makes a joint
measurable selection valid and transfers every joint maximizing choice
to the profile.

## Deviations

The cutoff window stays fixed. The rectangle only specifies behavior
on exceptional samples. All convergence statements use outer probability.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.HuberWindow
noncomputable section

open HuberProfile HuberFaceScore Face
open GB2Cubic (Window Paths lo width)
local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "Mat" => Matrix (Fin 2) (Fin 2) ℝ
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}

abbrev Trial := Window × (ℝ × ℝ)

def Wins (f : Window → ℝ × ℝ → ℝ) (a : Trial) :=
  0 < a.2.2 ∧ ∀ t (p : ℝ × ℝ), 0 < p.2 → f t p ≤ f a.1 a.2

def Choice (s : IIDSample P ν) (L : ℕ → Log) (a : ℕ → Ω → Trial) :=
  (∀ n, AEMeasurable (a n) P) ∧
    ∀ᶠ i in highProbability P, Wins (L i.1 (fun k ↦ s.obs k i.2)) (a i.1 i.2)

variable {s : IIDSample P ν} {J : Mat} {Z : ℕ → Ω → V} {L : ℕ → Log}
  {G : ℕ → Ω → Paths} {a : ℕ → Ω → Trial}

def curve (s : IIDSample P ν) {L : ℕ → Log} (hc : JointContinuous L)
    (n : ℕ) (ω : Ω) : Paths :=
  profile fixed (L n) (hc n) (fun k ↦ s.obs k ω)

theorem curve_meas (s : IIDSample P ν) (hc : JointContinuous L) (n : ℕ) :
    AEMeasurable (curve s hc n) P :=
  (profile_meas fixed _ (hc n)).comp_aemeasurable
    (aemeasurable_pi_iff.mpr fun k ↦ (s.law k).aemeasurable)

theorem curve_error (hc : JointContinuous L) (h : Controlled s J Z L G)
    (hg : ∀ n ω, G n ω lo = 0) :
    TendstoInMeasure P (fun n ω ↦ curve s hc n ω - G n ω) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε he
  simp only [sub_zero]
  have hw : ∀ᶠ i in highProbability P, ‖curve s hc i.1 i.2 - G i.1 i.2‖ < ε := by
    filter_upwards [h ε he] with i hi
    rw [← dist_eq_norm,ContinuousMap.dist_lt_iff he]
    intro t
    rw [Real.dist_eq,abs_lt]
    let x := fun k ↦ s.obs k i.2
    change -ε < maximum fixed (L i.1) x t - maximum fixed (L i.1) x lo - G i.1 i.2 t ∧
      maximum fixed (L i.1) x t - maximum fixed (L i.1) x lo - G i.1 i.2 t < ε
    have ht := abs_lt.mp (hi t).2.1
    have hl := abs_lt.mp (hi lo).2.1
    rw [hg] at hl
    unfold x
    constructor <;> linarith only [ht,hl]
  simpa only [not_lt] using highProbability_iff.mp hw

theorem exists_choice (hc : JointContinuous L) (h : Controlled s J Z L G) :
    ∃ a, Choice s L a := by
  obtain ⟨a,ha,hm⟩ := select_sample s L hc
  refine ⟨a,ha,?_⟩
  filter_upwards [h 1 one_pos] with i hi
  refine ⟨fixed.pos _ (hm i.1 i.2).1,fun t p hp ↦ ?_⟩
  obtain ⟨q,hq,hf,_⟩ := (hi t).1.1
  exact (hf.2 p hp).trans ((hm i.1 i.2).2 t q hq)

theorem choice_max (hc : JointContinuous L) (h : Controlled s J Z L G) (ha : Choice s L a) :
    Tendsto (fun n ↦ P {ω | ¬ IsMaxOn (curve s hc n ω) univ (a n ω).1}) atTop (𝓝 0) := by
  suffices ∀ᶠ i in highProbability P, IsMaxOn (curve s hc i.1 i.2) univ (a i.1 i.2).1 from
    highProbability_iff.mp this
  filter_upwards [h 1 one_pos,ha.2] with i hi hw
  let u := a i.1 i.2
  let x := fun k ↦ s.obs k i.2
  have hf : Fits (L i.1 x u.1) u.2 := ⟨hw.1,hw.2 u.1⟩
  refine isMaxOn_iff.mpr fun t _ ↦ ?_
  change maximum fixed (L i.1) x t - _ ≤ maximum fixed (L i.1) x u.1 - _
  refine sub_le_sub ?_ le_rfl
  obtain ⟨p,_,hp,ep⟩ := (hi t).1.1
  rw [ep,((hi u.1).1.2 _ hf).2]
  exact hw.2 t p hp.1

def estimate (a : ℕ → Ω → Trial) (n : ℕ) (ω : Ω) :=
  localParam n (a n ω).2.1 (a n ω).2.2

theorem estimate_meas (ha : Choice s L a) (n : ℕ) : AEMeasurable (estimate a n) P := by
  have hc : Continuous (fun u : Trial ↦ localParam n u.2.1 u.2.2) := by
    unfold localParam
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
    apply continuous_pi
    intro i
    fin_cases i <;> simp only [Nat.succ_eq_add_one, Nat.reduceAdd, Fin.zero_eta, Fin.mk_one,
      Fin.isValue, Matrix.cons_val_zero, Matrix.cons_val_one, Matrix.cons_val_fin_one] <;> fun_prop
  exact hc.measurable.comp_aemeasurable (ha.1 n)

theorem estimate_close (h : Controlled s J Z L G) (ha : Choice s L a) :
    TendstoInMeasure P (fun n ω ↦ estimate a n ω - step J (Z n ω)) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε he
  have ht : ∀ᶠ i in highProbability P,
      ‖estimate a i.1 i.2 - step J (Z i.1 i.2)‖ < ε := by
    filter_upwards [h ε he,ha.2] with i hi hw
    exact (hi (a i.1 i.2).1).2.2 _ ⟨hw.1,hw.2 _⟩
  simpa only [not_lt,sub_zero] using highProbability_iff.mp ht

end
end Asymptotics.HuberWindow
end
