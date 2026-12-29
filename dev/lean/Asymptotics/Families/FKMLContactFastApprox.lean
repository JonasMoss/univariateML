module

public import Asymptotics.Families.FKMLContactGapFastScore
public import Asymptotics.Families.FKMLContactGapFastTriple
public import Asymptotics.Basic.RelativeArgmax
import Mathlib.Tactic

set_option linter.style.header false

/-! # Solving the approximate FKML score equation with free support, issue #142

First control the shape error in terms of the score and the endpoint
shift. Once the shift is negligible at the square-root rate, the
normalized score divided by information approximates the fitted shape.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Face
namespace Asymptotics.FKMLContact.Fast

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) {t : ℝ} {Q : ℕ → Ω → Chart}

def Approx (t : ℝ) (Q : ℕ → Ω → Chart) :=
  ∀ ε > (0:ℝ), ∃ K > (0:ℝ), ∀ᶠ i : ℕ × Ω in highProbability P,
    let n : ℕ := i.1
    let w := i.2
    let X := √(n:ℝ)*((Q n w).2.2-t)
    |info t*X - normalizedScore s (S t) n w| ≤
      ε*(1+|X|)+K*√(n:ℝ)*|tripleShift s t Q n w|

private theorem absorb {I X Y H L : ℝ} (hI : 0 < I) (hL : 0 < L) (hH : 0 ≤ H)
    (h : |I*X-Y| ≤ I/2*(1+|X|)+L*H) :
    |X| ≤ ((I/2+1+L)/(I/2))*(1+|Y|)+((I/2+1+L)/(I/2))*H := by
  have h' := (abs_sub_abs_le_abs_sub (I*X) Y).trans h
  rw [abs_mul,abs_of_pos hI] at h'
  rw [div_mul_eq_mul_div,div_mul_eq_mul_div,← add_div,le_div_iff₀ (half_pos hI)]
  nlinarith only [h',hL,hH,mul_nonneg hL.le (abs_nonneg Y),
    mul_nonneg hI.le (abs_nonneg Y),mul_nonneg hI.le hH,zero_lt_one (α:=ℝ)]

theorem shape_coarse (ht : t ∈ Ico (1/2:ℝ) 1) (ha : Approx s t Q) :
    ∃ K > (0:ℝ), ∀ᶠ i : ℕ × Ω in highProbability P,
      let n : ℕ := i.1
      let w := i.2
      √(n:ℝ)*|(Q n w).2.2-t| ≤ K*(1+|normalizedScore s (S t) n w|)+
        K*√(n:ℝ)*|tripleShift s t Q n w| := by
  have hI : 0 < info t := J_pos ht
  obtain ⟨L,hL,h⟩ := ha _ (half_pos hI)
  refine ⟨(info t/2+1+L)/(info t/2),by positivity,?_⟩
  filter_upwards [h] with i hi
  dsimp only at hi ⊢
  rw [mul_assoc L] at hi
  have hh := absorb hI hL (by positivity) hi
  rwa [abs_mul,abs_of_nonneg (sqrt_nonneg _),← mul_assoc _ (√(i.1:ℝ))] at hh

theorem shape_error [IsProbabilityMeasure P] (ht : t ∈ Ico (1/2:ℝ) 1)
    (ha : Approx s t Q)
    (hH : Tendsto (fun i : ℕ × Ω ↦ √(i.1:ℝ)*tripleShift s t Q i.1 i.2)
      (highProbability P) (𝓝 0)) :
    TendstoInMeasure P (fun (n : ℕ) w ↦ √(n:ℝ)*((Q n w).2.2-t) -
      normalizedScore s (S t) n w / info t) atTop (fun _ ↦ 0) := by
  have hI : 0 < info t := J_pos ht
  obtain ⟨K,hK,h⟩ := shape_coarse s ht ha
  rw [tendstoInMeasure_iff_norm]
  intro ε he
  suffices ∀ᶠ i : ℕ × Ω in highProbability P, ‖√(i.1:ℝ)*((Q i.1 i.2).2.2-t) -
      normalizedScore s (S t) i.1 i.2 / info t‖ < ε by
    simpa only [sub_zero,not_lt] using highProbability_iff.mp this
  apply highProbability_of_bounded (boundedInProbability_of_limit (clt s ht))
  intro R hR
  let M := 1 + K*(1+R)+K
  have hM : 0 < M := by unfold M; positivity
  let η := ε*info t/2
  have hη : 0 < η := by unfold η; positivity
  obtain ⟨L,hL,h'⟩ := ha _ (div_pos hη hM)
  have h₀ := hH.abs
  rw [abs_zero] at h₀
  filter_upwards [h,h',h₀.eventually_lt_const (lt_min one_pos (div_pos hη hL))]
    with i hi hi' hh hscore
  dsimp only at hi hi' hh
  rw [abs_mul,abs_of_nonneg (sqrt_nonneg _)] at hh
  obtain ⟨hh₁,hh₂⟩ := lt_min_iff.mp hh
  rw [norm_eq_abs] at hscore
  have hx : 1 + |√(i.1:ℝ)*((Q i.1 i.2).2.2-t)| ≤ M := by
    rw [abs_mul,abs_of_nonneg (sqrt_nonneg _)]
    unfold M
    linarith only [hi,mul_le_mul_of_nonneg_left hscore hK.le,mul_lt_mul_of_pos_left hh₁ hK]
  rw [norm_eq_abs,← mul_lt_mul_iff_right₀ hI,← abs_of_pos hI,← abs_mul,
    abs_of_pos hI,mul_sub,mul_div_cancel₀ _ hI.ne']
  apply hi'.trans_lt
  have h₁ := mul_le_mul_of_nonneg_left hx (div_pos hη hM).le
  rw [div_mul_cancel₀ _ hM.ne'] at h₁
  have h₂ := (lt_div_iff₀ hL).mp hh₂
  unfold η at h₁ h₂
  linarith only [h₁,h₂]

end Asymptotics.FKMLContact.Fast
