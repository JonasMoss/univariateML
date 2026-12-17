module

public import Asymptotics.Families.NIGIGHeldOutcome
public import Asymptotics.Families.NIGIGHeldCandidate
import all Asymptotics.Families.NIGIGComparison
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Comparing both held-location IG estimates with their quadratic solutions

## Deviations

The comparison is simultaneous on a bounded window. The window is
imposed only on the full score and on fits competitive with truth.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGIGHeld
open NIGContinuationIGLaw NIGContinuationIGScoreMoments NIGIGExpansion NIGIGApprox
open NIGIGSelect (data)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {h t R M ε : ℝ}

private theorem bound (h t M : ℝ) :
    ∃ B > 0, ∀ face : Bool, ∀ z : V, ‖z‖ ≤ M → ‖opt h t face (lift.adjoint z)‖ ≤ B := by
  have H (face : Bool) := (isCompact_closedBall (0:V) M).exists_bound_of_continuousOn
    ((opt_continuous h t face).comp lift.adjoint.continuous).continuousOn
  obtain ⟨A,hA⟩ := H false
  obtain ⟨B,hB⟩ := H true
  refine ⟨max 1 (max A B),one_pos.trans_le (le_max_left _ _),?_⟩
  intro face z hz
  have h : z ∈ Metric.closedBall (0:V) M := by simpa
  cases face
  · exact (hA z h).trans ((le_max_left _ _).trans (le_max_right _ _))
  · exact (hB z h).trans ((le_max_right _ _).trans (le_max_right _ _))

theorem comparison (hh : 0 < h) (ht : 0 < t) (s : IIDSample P (law h t))
    (M : ℝ) (hR : 0 < R) (he : 0 < ε) :
    ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, Bounded s n ω R → ‖normalizedScore s (score h t) n ω‖ ≤ M →
      ∀ face c, target face (data s n ω) c → Close s n ω ε face c := by
  obtain ⟨b,hb,hb'⟩ := tolerance hh ht he
  obtain ⟨B,hB,hB'⟩ := bound h t M
  filter_upwards [lan hh ht s hB,lan hh ht s hR,ae_data hh ht s] with ω h₁ h₂ hy
  filter_upwards [h₁ b hb,h₂ b hb,hy,trial_window hh ht hB,eventually_gt_atTop 0]
    with n h₁ h₂ hy htw hn hr hm face c hc
  obtain ⟨hv,hr',ha,hmax⟩ := candidate hh ht s hy.1 hy.2 hr hc
  let v := √(n:ℝ) • shift h t c
  have heq : lift (lower (√(n:ℝ) • shift h t c)) = v := lift_lower hv
  have hn' : 0 < √(n:ℝ) := by positivity
  apply hb' face (Z s n ω) _ _ ha
  · rw [gain,logLik_eq,logLik_truth,loss3,← loss_lift,heq]
    have h3 : 0 ≤ v 3 := ha.1
    have hl := h₂ v hr' h3
    rw [show (√(n:ℝ))⁻¹ • v = shift h t c from inv_smul_smul₀ hn'.ne' _] at hl
    exact hl
  · let u := opt h t face (Z s n ω)
    have hu := opt_allowed hh ht face (Z s n ω)
    have hd : ‖lift u‖ ≤ B := by
      rw [lift_norm]
      unfold u
      rw [Z_eq]
      exact hB' _ _ hm
    have hs : 0 ≤ lift u 3 := by rw [lift_noise]; exact hu.1
    let w := (√(n:ℝ))⁻¹ • lift u
    obtain ⟨hH,hT,hq,hqt,_⟩ := htw _ hd hs
    have h0 : w 2 = 0 := by simp [w,lift_zero]
    have h3 (h : face = true) : w 3 = 0 := by
      simp [w,lift_noise,u,hu.2 h]
    have hw : ll s n ω w ≤ logLik (data s n ω) c := by
      unfold ll
      simp only [h0]
      exact hmax _ _ _ hH hT hq hqt h3
    have hl := (abs_le.mp (h₁ _ hd hs)).1
    rw [loss_lift] at hl
    rw [gain,logLik_truth]
    change -loss3 h t (Z s n ω) u - b ≤ _
    change -b ≤ ll s n ω w - base s n ω + loss3 h t (Z s n ω) u at hl
    linarith

end Asymptotics.NIGIGHeld
