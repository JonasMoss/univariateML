module

public import Asymptotics.Families.FKMLContactBothUniform
public import Asymptotics.Families.FKMLContactFastGap
public import Asymptotics.Families.FKMLContactGapFractional
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The integrated opposite score at a single FKML contact

In displacement units the derivative of the compensated log-gap
objective is exactly the singular score. Its decrease along a segment
controls the integrated absolute score change.

## Deviations
Canonical left contact, opposite shape from one half up to but excluding
one. The sample is interior and the displaced endpoint must leave every
observation strictly inside its support.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) {t H : ℝ} {n : ℕ} {w : Ω}

def poleGain (t : ℝ) (n : ℕ) (w : Ω) (H : ℝ) :=
  FKMLJoint.objective t 1 (rightGaps s 1 t) n w ((n:ℝ)^t*H)

theorem poleGain_zero (t : ℝ) (n : ℕ) (w : Ω) : poleGain s t n w 0 = 0 := by
  simp [poleGain,FKMLJoint.objective,Edge.Window.sampleLog,Edge.Window.logMark]

theorem poleGain_eq (ht : 0 < t) (hn : 0 < n) (hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1) (H : ℝ) :
    poleGain s t n w H = ∑ j ∈ Finset.range n,
      (1/t-1) * (log (1+H/gap t 1 (1-s.obs j w))
        - H*(∫ x, x⁻¹ ∂gapLaw t 1)) := by
  have hN : 0 < (n:ℝ)^t := by positivity
  have he (j : ℕ) : Edge.Window.logMark ((n:ℝ)^t*H)
      (Edge.Window.sampleDistance 1 (1/t) (rightGaps s 1 t) n j w) =
      log (1+H/gap t 1 (1-s.obs j w)) := by
    simp only [Edge.Window.logMark,Edge.Window.sampleDistance,Edge.scale,rightGaps,inside,
      ite_eq_left (hp j),one_mul,one_div,inv_inv,mul_div_mul_left _ _ hN.ne']
  simp only [poleGain,FKMLJoint.objective,Edge.Window.sampleLog,he]
  simp only [← Finset.mul_sum,
    Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,Edge.scale,
    one_mul,one_div,inv_inv]
  field_simp

theorem poleGain_deriv (ht : 0 < t) (hn : 0 < n) (hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1)
    (ho : openAt s t n w H) : HasDerivAt (poleGain s t n w) (rawPole s t n w H) H := by
  rw [funext (poleGain_eq s ht hn hp)]
  apply HasDerivAt.fun_sum
  intro j hj
  have h := ho j (Finset.mem_range.mp hj)
  have hx := Fast.gap_pos ht (sub_pos.mpr (hp j).2)
  let x := gap t 1 (1-s.obs j w)
  have h' : 0 < 1+H/x := by rw [← div_self hx.ne',← add_div]; exact div_pos h hx
  have hh := (((((hasDerivAt_id' H).div_const x).const_add 1).log h'.ne').fun_sub
    ((hasDerivAt_id' H).mul_const (∫ x, x⁻¹ ∂gapLaw t 1))).const_mul (1/t-1)
  have he : 1/x/(1+H/x) = (x+H)⁻¹ := by
    change 0 < x+H at h
    change 0 < x at hx
    field_simp
  rw [one_mul,he] at hh
  exact hh

theorem open_zero (ht : 0 < t) (hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1) :
    openAt s t n w 0 := by
  intro j _
  rw [add_zero]
  exact Fast.gap_pos ht (sub_pos.mpr (hp j).2)

theorem pole_antitone (ht : t ∈ Ico (1/2:ℝ) 1) {X Y : ℝ} (hx : openAt s t n w X)
    (_hy : openAt s t n w Y) (hle : X ≤ Y) : rawPole s t n w Y ≤ rawPole s t n w X := by
  have h : 0 < t := by linarith [ht.1]
  apply Finset.sum_le_sum
  intro j hj
  apply mul_le_mul_of_nonneg_left _ (sub_nonneg.mpr ((le_div_iff₀ h).mpr (by linarith [ht.2])))
  exact sub_le_sub (inv_anti₀ (hx j (Finset.mem_range.mp hj))
    (add_le_add_right hle _)) le_rfl

private theorem endpoints {F : ℝ → ℝ}
    (h : ∀ x ∈ Icc (0:ℝ) 1, ∃ u, HasDerivAt F u x ∧ 0 ≤ u) : F 0 ≤ F 1 := by
  have hm : MonotoneOn F (Icc (0:ℝ) 1) := by
    apply monotoneOn_of_deriv_nonneg (convex_Icc _ _)
    · intro x hx
      obtain ⟨_,hD,_⟩ := h x hx
      exact hD.continuousAt.continuousWithinAt
    · intro x hx
      obtain ⟨_,hD,_⟩ := h x (interior_subset hx)
      exact hD.differentiableAt.differentiableWithinAt
    intro x hx
    obtain ⟨_,hD,hp⟩ := h x (interior_subset hx)
    rwa [hD.deriv]
  exact hm (left_mem_Icc.mpr zero_le_one) (right_mem_Icc.mpr zero_le_one) zero_le_one

private theorem segment_gain {F G : ℝ → ℝ}
    (h : ∀ x ∈ Icc (0:ℝ) 1, ∃ u v, HasDerivAt F u x ∧ HasDerivAt G v x ∧ |u| ≤ v) :
    |F 1-F 0| ≤ G 1-G 0 := by
  have hp : (G+F) 0 ≤ (G+F) 1 := by
    apply endpoints
    intro x hx
    obtain ⟨u,v,hu,hv,hb⟩ := h x hx
    exact ⟨_,hv.add hu,by linarith [(abs_le.mp hb).1]⟩
  have hm : (G-F) 0 ≤ (G-F) 1 := by
    apply endpoints
    intro x hx
    obtain ⟨u,v,hu,hv,hb⟩ := h x hx
    exact ⟨_,hv.sub hu,by linarith [(abs_le.mp hb).2]⟩
  simp only [Pi.add_apply,Pi.sub_apply] at hp hm
  rw [abs_le]
  constructor <;> linarith

theorem open_segment (ht : 0 < t) (hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1)
    (ho : openAt s t n w H) {x : ℝ} (hx : x ∈ Icc (0:ℝ) 1) :
    openAt s t n w (x*H) := by
  intro j hj
  have h := Fast.gap_pos ht (sub_pos.mpr (hp j).2)
  rcases le_total 0 H with hh|hh
  · exact add_pos_of_pos_of_nonneg h (mul_nonneg hx.1 hh)
  exact (ho j hj).trans_le (add_le_add_right (by nlinarith [hx.2]) _)

/-- A relative error in the singular score integrates to a relative
error in the concave log-gap remainder, even near its support boundary. -/
theorem integrate_pole (ht : t ∈ Ico (1/2:ℝ) 1) (hn : 0 < n)
    (hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1) (ho : openAt s t n w H)
    {F : ℝ → ℝ} {k A : ℝ}
    (h : ∀ x ∈ Icc (0:ℝ) 1, ∃ u, HasDerivAt F u (x*H) ∧
      |u-rawPole s t n w (x*H)| ≤ k*(A+|rawPole s t n w (x*H)-rawPole s t n w 0|)) :
    |F H-F 0-poleGain s t n w H| ≤
      k*((A*|H|+rawPole s t n w 0*H)-poleGain s t n w H) := by
  let R := poleGain s t n w
  let D := rawPole s t n w
  let c := A*|H|+D 0*H
  have ht0 : 0 < t := by linarith [ht.1]
  have h0 := open_zero s (n:=n) ht0 hp
  let f := fun x : ℝ ↦ F (x*H)-R (x*H)
  let g := fun x : ℝ ↦ k*(x*c-R (x*H))
  suffices hh : |f 1-f 0| ≤ g 1-g 0 by
    simpa only [f,g,c,D,R,one_mul,zero_mul,poleGain_zero,sub_zero,mul_zero,sub_right_comm]
      using hh
  apply segment_gain
  intro x hx
  obtain ⟨u,hu,hb⟩ := h x hx
  have hh := open_segment s ht0 hp ho hx
  have hpath := (hasDerivAt_id' x).mul_const H
  have hR := (poleGain_deriv s ht0 hn hp hh).comp x hpath
  refine ⟨_,_,(hu.comp x hpath).sub hR,
    (((hasDerivAt_id' x).mul_const c).sub hR).const_mul k,?_⟩
  have hid : |D (x*H)-D 0| * |H| = (D 0-D (x*H))*H := by
    rcases le_total 0 H with hh'|hh'
    · have hd : D (x*H) ≤ D 0 := pole_antitone s ht h0 hh (mul_nonneg hx.1 hh')
      rw [abs_of_nonpos (sub_nonpos.mpr hd),abs_of_nonneg hh']
      ring
    have hd : D 0 ≤ D (x*H) :=
      pole_antitone s ht hh h0 (mul_nonpos_of_nonneg_of_nonpos hx.1 hh')
    rw [abs_of_nonneg (sub_nonneg.mpr hd),abs_of_nonpos hh']
    ring
  simp only [one_mul]
  rw [← sub_mul,abs_mul]
  apply (mul_le_mul_of_nonneg_right hb (abs_nonneg H)).trans
  change k*(A+|D (x*H)-D 0|)*|H| ≤ k*(A*|H|+D 0*H-D (x*H)*H)
  rw [mul_assoc,add_mul,hid]
  exact le_of_eq (by ring)

end Asymptotics.FKMLContact
