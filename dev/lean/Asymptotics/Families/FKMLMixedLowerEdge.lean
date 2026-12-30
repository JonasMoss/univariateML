module

public import Asymptotics.Families.FKMLMultiRepresent
public import Asymptotics.Families.FKMLContactRegularFaceTaylor
import Mathlib.Tactic

set_option linter.style.header false

/-!
# One-coordinate likelihood change near a fast FKML endpoint

A change of the opposite shape preserves the fast endpoint. In the
normalized inverse its effect is a translation in just one argument.
The entire singular logarithm cancels in this difference.

## Deviations
The estimate is for the slow shape alone, a positive displaced gap
and a fast truth in [1 / 2,1).
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
open RealInnerProductSpace
namespace Asymptotics.FKMLMixed.Lower

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {q z : Chart} {f : Free} {Q : ℕ → Ω → Chart}
  {n : ℕ} {w : Ω} {t r ε R : ℝ}

open MultiEdge

def dir : V := !₂[0,0,1]
def axis : ScoreSpace := !₂[0,0,0,1]

theorem dir_norm : ‖dir‖ = 1 := by simp [dir, EuclideanSpace.norm_eq, Fin.sum_univ_succ]
theorem axis_norm : ‖axis‖ = 1 := by simp [axis, EuclideanSpace.norm_eq, Fin.sum_univ_succ]

def changeLog (z : Chart) (y h : ℝ) := log (density y (move z (h • axis)))

def Good (z : Chart) (y r K : ℝ) :=
  ∃ D : ℝ, HasDerivAt (changeLog z y) D 0 ∧
    changeLog z y 0 + r * D ≤ changeLog z y r + K * r ^ 2

theorem move_slow (z : Chart) (h : ℝ) : move z (h • axis) = (z.1,z.2.1,z.2.2+h) := by
  simp [move,axis]

theorem chart_slow (q : Chart) (m : ℝ) (x : V) (h : ℝ) :
    multiChart false q m (x + h • dir) = move (multiChart false q m x) (h • axis) := by
  simp [multiChart,move,multiStep,dir,axis,add_assoc]

private def e₂ : E := (0,1,0,0,0)

private theorem input_slow (t r g : ℝ) (x : V) (h : ℝ) :
    input false t r g (x+h • dir) = input false t r g x + h • e₂ := by
  simp [input,dir,e₂,add_assoc]

theorem edge (hq : q ∈ domain) (ht : q.2.1 ∈ Ico (1 / 2 : ℝ) 1) :
    ∃ K > (0 : ℝ), ∃ d > (0 : ℝ), ∀ p m : ℝ,
    0 < 1+m → gap q.2.1 q.2.2 p + m ∈ Ioo 0 d → ∀ x : V, ‖x‖ < d →
    ∀ r : ℝ, ‖x + r • dir‖ < d →
      Good (multiChart false q m x) (physical q p) r K := by
  have ht₀ : 0 < q.2.1 := by linarith [ht.1]
  let a := base q.2.1 q.2.2
  obtain ⟨Z,hZ,hz,H⟩ := MultiEdge.inverse ht₀ q.2.2
  let F : E → ℝ := fun e ↦ smoothLog q.2.1 Z (a+e)
  have ha : AnalyticAt ℝ F 0 := by
    have h := (smooth ht₀ hZ hz).1
    rw [show base q.2.1 q.2.2 = a + 0 by simp [a]] at h
    exact h.comp (f:=fun e : E ↦ a+e) (analyticAt_const.add analyticAt_id)
  obtain ⟨A,hA,b,hb,hf⟩ := FKMLContact.RegularFace.local_bounds ha
  have hu : ∀ᶠ e in 𝓝 a, Valid Z e ∧ ‖e-a‖ ≤ b ∧ AnalyticAt ℝ (smoothLog q.2.1 Z) e := by
    filter_upwards [(smooth ht₀ hZ hz).1.eventually_analyticAt,H,
      continuousAt_fst.eventually (lt_mem_nhds (show 0 < a.1 from ht₀)),
      Metric.ball_mem_nhds a hb] with e he₂ he he' he₁
    exact ⟨⟨he',he⟩,by rw [← dist_eq_norm]; exact le_of_lt he₁, he₂⟩
  obtain ⟨d,hd,hd'⟩ := arg_near false ht hu
  refine ⟨A * ‖e₂‖^2 + 1,by positivity,d,hd,?_⟩
  intro p m hm hg x hx r hr
  let g := gap q.2.1 q.2.2 p + m
  let u := input false q.2.1 q.2.2 g x - a
  let C := (1/(q.2.1 + x 1)-1) * log g - log q.1.2
  have he (h : ℝ) (hh : ‖x+h • dir‖ < d) :
      changeLog (multiChart false q m x) (physical q p) h = F (u+h • e₂) + C := by
    have hval := (hd' _ hg _ hh.le).1
    have hrep := (represent false hq ht₀ hm hg.1 (p:=p) rfl hval).2.2.1
    rw [changeLog,← chart_slow]
    change logAt q p (multiStep false q.2.1 m _ _ _) = _ at hrep
    unfold logAt at hrep
    unfold multiChart
    rw [hrep,mainLog,input_slow]
    simp [C,F,u,dir,g,← add_assoc]
    ring
  have hv : ‖u + r • e₂‖ ≤ b := by
    have h := (hd' _ hg _ hr.le).2.1
    rw [input_slow,add_sub_right_comm] at h
    exact h
  let D := fderiv ℝ F u e₂
  have hu₀ : ‖u‖ ≤ b := (hd' _ hg x hx.le).2.1
  have hdif : DifferentiableAt ℝ F u := by
    have h₀ : AnalyticAt ℝ (smoothLog q.2.1 Z) (a+u) := by
      rw [show a+u = input false q.2.1 q.2.2 g x by unfold u; abel]
      exact (hd' _ hg x hx.le).2.2
    exact h₀.differentiableAt.comp u (f:=fun e ↦ a+e) (by fun_prop)
  have hlin : HasDerivAt (fun c : ℝ ↦ u + c • e₂) e₂ 0 := by
    simpa using ((hasDerivAt_id' (0 : ℝ)).smul_const e₂).const_add u
  have hder := hdif.hasFDerivAt.comp_hasDerivAt_of_eq 0 hlin (by simp)
  refine ⟨D,?_,?_⟩
  · apply (hder.add_const C).congr_of_eventuallyEq
    have hc : Continuous (fun h : ℝ ↦ ‖x+h • dir‖) := by fun_prop
    filter_upwards [hc.continuousAt.eventually (gt_mem_nhds
      (by simpa using hx : ‖x+(0 : ℝ) • dir‖ < d))] with h hh
    exact he h hh
  have hbound := (hf u (r • e₂) hu₀ hv).2.2.2
  rw [map_smul,smul_eq_mul,Real.norm_eq_abs,norm_smul,mul_pow,Real.norm_eq_abs,sq_abs] at hbound
  rw [he 0 (by simpa),he r hr,zero_smul,add_zero]
  unfold D
  linarith only [(abs_le.mp hbound).1,sq_nonneg r]

end Asymptotics.FKMLMixed.Lower
