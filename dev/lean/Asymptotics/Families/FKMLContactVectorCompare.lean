module

public import Asymptotics.Families.FKMLContactVectorExpansion
public import Asymptotics.Families.FKMLContactRegularVectorShift
public import Asymptotics.Families.FKMLContactGapVectorSupport
import Mathlib.Tactic

set_option linter.style.header false

/-! # Regular contact comparison of the fit and a trial, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold
namespace Asymptotics.FKMLContact.Vector

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (s : IIDSample P unitLaw) {t R ε : ℝ} {f : Free}

theorem trial_window (hR : 0 < R) :
    ∀ᶠ n : ℕ in atTop, R/√(n:ℝ) ≤ R*logWindow n := by
  filter_upwards [(tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))).eventually
    (eventually_ge_atTop 1)] with n hn
  change 1 ≤ log (n:ℝ) at hn
  rw [logWindow,sqrt_div (zero_le_one.trans hn),← mul_div_assoc]
  exact div_le_div_of_nonneg_right (le_mul_of_one_le_right hR.le (one_le_sqrt.mpr hn))
    (sqrt_nonneg _)

theorem comparison (ht : t ∈ Ico (-1:ℝ) (1/2)) (hR : 0 < R) (he : 0 < ε) :
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ m ∈ Icc 0 (R/(n:ℝ)), ∀ u,
      Regular.ShiftSample (fun j ↦ s.obs j w) u t m n → (∀ j < n, (n:ℝ)^(-2:ℝ) ≤ u j) →
      ∀ x z : V, ‖x‖ ≤ R*logWindow n → admissible t m f x → positive t n u x →
        ‖z‖ ≤ R/√(n:ℝ) → admissible t m f z →
        shiftedSum t n u z ≤ shiftedSum t n u x + marginCost n →
        let Z := normalizedScore s (scores t) n w
        cost t Z (√(n:ℝ) • x) ≤ cost t Z (√(n:ℝ) • z) +
          ε*(1+‖√(n:ℝ) • x‖^2+‖√(n:ℝ) • z‖^2) := by
  have he' : 0 < ε/5 := by positivity
  filter_upwards [expansion s ht hR he',shifted_cost s ht hR he'] with w ha hc
  filter_upwards [ha,hc,trial_window hR,margin_cost_small.eventually (ge_mem_nhds he')]
    with n ha' hc' hw hcost m hm u hu hmin x z hx hx' hp hz hz' hmax Z
  have hzw := hz.trans hw
  have h₁ := (ha' m hm u hu hmin x hx (admissible_domain hx')).1 hp
  have h₂ := (ha' m hm u hu hmin z hzw (admissible_domain hz')).2 hz
  have h₃ := (abs_le.mp (hc' m hm u hu hmin x hx)).1
  have h₄ := (abs_le.mp (hc' m hm u hu hmin z hzw)).2
  have h₅ (y : V) : 0 ≤ ε*(n:ℝ)*‖y‖^2 := by positivity
  unfold Z
  simp only [norm_smul,norm_eq_abs,abs_of_nonneg (sqrt_nonneg _),mul_pow,sq_sqrt (Nat.cast_nonneg n)]
  linarith only [h₁,h₂,h₃,h₄,h₅ x,h₅ z,hmax,hcost]

end Asymptotics.FKMLContact.Vector
