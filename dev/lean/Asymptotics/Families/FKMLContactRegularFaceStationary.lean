module

public import Asymptotics.Families.FKMLContactRegularFaceMinimum
import all Asymptotics.Families.FKMLContactGapVectorSupport
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The contact score comparison with a clamped minimum

Use stationarity for the actual sample, with the minimum separated
from the common likelihood terms. Restore the clamped derivative only
after taking the sum.

## Deviations
This argument requires a slack face, support along the perturbed path
and the directional error bounds for the clamped sample.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

open Asymptotics.FKMLContact.Vector RealInnerProductSpace
namespace RegularFace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

variable {n j : ℕ} {w : Ω} {q : Chart} {b : Bool} {r R B ε : ℝ} {u : ℕ → ℝ}

omit [IsProbabilityMeasure P] in
theorem support (ht : t ∈ Ico (-1:ℝ) (1/2)) (hR : 0 < R) :
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ m : ℝ, ∀ u,
      Regular.Perturbed (fun i ↦ s.obs i w) u t m n →
      (∀ i < n, (n:ℝ)^(-2:ℝ) ≤ u i) →
      ∀ z : V, ‖z‖ ≤ R/√(n:ℝ) → ok t z → positive t n u z := by
  let f := guardSize t ∘ fun p ↦ 1-p
  have hm : Measurable f := (guard_measurable t).comp reflection.measurable
  have hi : MemLp f 2 unitLaw := (guard_memLp ht.2).comp_measurePreserving reflection
  have hl := tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
  filter_upwards [maximum_small s hm hi (by positivity : 0 < (2*R)⁻¹)] with w hg
  filter_upwards [hg, eventually_gt_atTop 0, hl.eventually (eventually_gt_atTop (2*R))]
    with n hh hn hs m u hu hmin z hz ha j hj
  have hs' : 2*R < √(n:ℝ) := hs
  have hs0 : 0 < √(n:ℝ) := by positivity
  have hR' : R/√(n:ℝ) ≤ 1/2 := by rw [div_le_iff₀ hs0];linarith
  obtain ⟨hp,hv,⟨k,hk,he,_⟩,_⟩ := hu j hj
  have h₀ : 0 < u j := lt_of_lt_of_le (by positivity) (hmin j hj)
  rw [move_step _ ha.1,true_gap one_pos]
  apply trial_positive hp ⟨contact_gap_pos ht ⟨h₀,hv.2⟩,he.trans_le (sub_le_self _ hk.1)⟩
    (ha.all 0) (by positivity) hR' hz
  rw [← mul_div_assoc]
  apply (mul_le_mul_of_nonneg_left (le_abs_self _) (by positivity : 0 ≤ 2*R/√(n:ℝ))).trans_lt
  apply (mul_lt_mul_of_pos_left (hh j hj) (by positivity : 0 < 2*R/√(n:ℝ))).trans_eq
  field_simp

omit [IsProbabilityMeasure P] in
theorem stationarity (ht : t ∈ Ico (-1:ℝ) (1/2)) (hb : Enabled t f b) (hq : Near t f q)
    (hmax : IsMaxOn (logTotal s t n w) (holds t f) q) (hn : ¬binds b q) (hr : 0 < r)
    (hj : Clearance.Separated s n w t j) (hd : sampleMin (leftGaps s 1 t) n w - edge q ≤ 1/4)
    (hu : u j ≤ margin n)
    (he : ∀ i < n, gap 1 t (u i) = (leftGaps s 1 t).obs i w - adjusted s t n w j (edge q) i)
    (hp : ∀ c : ℝ, |c| ≤ 1 → ok t (line t f b q (c*r)) → positive t n u (line t f b q (c*r)))
    (hc : Controlled t n u (fitCoord t q) (r • dir f b q) B ε) :
    shiftedSum t n u (fitCoord t q) ≤ shiftedSum t n u (line t f b q r) +
        B * (n : ℝ) * ‖r • dir f b q‖ ^ 2 + 64*r + ε := by
  let x := fitCoord t q
  let d := r • dir f b q
  let y := fun i ↦ (leftGaps s 1 t).obs i w
  let I := (Finset.range n).erase j
  have ht' : t ∈ Ico (-1:ℝ) 1 := ⟨ht.1,by linarith [ht.2]⟩
  have hv := fit_positive s ⟨ht.1,ht'.2.le⟩ hq.1 hmax j hj.1
  rw [← hj.2.1] at hd
  obtain ⟨D,hD,hd₀,hv₀⟩ := minimum hb hq hn hr hv hd
  let g := fun c : ℝ ↦ log (density (y j) (curve t f b q (c*r))) +
    ∑ i ∈ I, entry t (u i) (x + c • d)
  have hj' := Finset.mem_range.mpr hj.1
  have htest : ∀ᶠ c : ℝ in 𝓝 0, viable s t n w (curve t f b q (c*r)) ∧
      g c = realTotal s t n w (curve t f b q (c*r)) := by
    filter_upwards [nearby hb hq hn r,hv₀,gt_mem_nhds (by norm_num : (0:ℝ) < 1),
      lt_mem_nhds (by norm_num : (-1:ℝ) < 0)] with c h hh h₁ h₂
    have hpos := hp c (abs_le.mpr ⟨h₂.le,h₁.le⟩) h.ok
    have hstep : x + c • d = line t f b q (c*r) := by simp [line,x,d,smul_smul]
    have hi (i : ℕ) (hin : i < n) (hij : i ≠ j) :
        density (y i) (curve t f b q (c*r)) =
        density (physical (trueParam 1 t) (u i)) (move (trueParam 1 t) (step (line t f b q (c*r)))) := by
      rw [h.density_eq,move_step _ h.ok.1,true_gap one_pos,he i hin,adjusted,ite_eq_right hij]
    constructor
    · intro i hin
      by_cases hij : i = j
      · subst i; exact hh
      rw [hi i hin hij]
      exact hpos i hin
    unfold g realTotal
    rw [← Finset.add_sum_erase _ _ hj',hstep]
    congr 1
    apply Finset.sum_congr rfl
    intro i hin
    obtain ⟨hij,hin'⟩ := Finset.mem_erase.mp hin
    exact congrArg log (hi i (Finset.mem_range.mp hin') hij).symm
  have hl : IsLocalMax g 0 := by
    have hz := htest.self_of_nhds.2
    rw [zero_mul,curve_zero] at hz
    filter_upwards [htest,nearby hb hq hn r] with c h h'
    rw [h.2,hz]
    exact real_max s ht' hq.1 hmax h'.1 h.1
  have hder := HasDerivAt.fun_sum (u:=I) fun i hi ↦ hc.1 i
    (Finset.mem_range.mp (Finset.mem_of_mem_erase hi))
  have hstat := hl.hasDerivAt_eq_zero (hd₀.add hder)
  have hsum := hc.2.2
  rw [← Finset.add_sum_erase _ _ hj'] at hsum
  unfold line
  unfold I at hstat
  linarith only [hsum,hstat,hD,(abs_le.mp (hc.2.1 j hj.1 hu)).1]

end RegularFace
end Asymptotics.FKMLContact
