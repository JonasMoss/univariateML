module

public import Asymptotics.Families.FKMLContactTripleLeft
public import Asymptotics.Families.FKMLContactTripleFlux
import Mathlib.Tactic

set_option linter.style.header false

/-! # A uniform quadratic bound through the left contact

Issue #142. The analytic extension has a locally Lipschitz derivative.
The linear term at zero probability is exactly the scale contribution.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.Triple

variable {t p : ℝ} {F : V × ℝ → ℝ}

private theorem step_line (v : V) : HasDerivAt (fun y : ℝ ↦ step (y • v)) (axis v) 0 := by
  let e : ScoreSpace := !₂[0,1,0,0]
  have he : (fun y : ℝ ↦ step (y • v)) =
      fun y : ℝ ↦ y • axis v + (log (1+y*v 0)-y*v 0) • e := by
    ext y i
    fin_cases i <;> simp [step,axis,e]
  rw [he]
  have h := (hasDerivAt_id' (0:ℝ)).mul_const (v 0)
  have h' := ((h.const_add 1).log (by simp)).sub h
  simpa using ((hasDerivAt_id' (0:ℝ)).smul_const (axis v)).fun_add (h'.smul_const e)

private theorem first (hp : p ∈ Ico (0:ℝ) 1) (hF : AnalyticAt ℝ F (0,p))
    (hi : 0 < p → ∀ᶠ z in 𝓝 (0:V), F (z,p) = logAt (trueParam 1 t) p (step z))
    (hz : ∀ᶠ z in 𝓝 (0:V), F (z,0) = -log (1+z 0)-log 2) (v : V) :
    fderiv ℝ F (0,p) (v,0) = ⟪pairScore t p,v⟫ := by
  have hline : HasDerivAt (fun y : ℝ ↦ y • v) v 0 := by
    simpa using (hasDerivAt_id' (0:ℝ)).smul_const v
  have hpath : HasDerivAt (fun y : ℝ ↦ (y • v,p)) (v,0) 0 := hline.prodMk (hasDerivAt_const _ p)
  have h := hF.differentiableAt.hasFDerivAt.comp_hasDerivAt_of_eq
    0 hpath (by simp)
  rcases hp.1.eq_or_lt with h0|h0
  · subst p
    have he : (fun y : ℝ ↦ F (y • v,0)) =ᶠ[𝓝 0] fun y ↦ -log (1+y*v 0)-log 2 := by
      have hl : Tendsto (fun y : ℝ ↦ y • v) (𝓝 0) (𝓝 0) := by
        simpa using hline.continuousAt.tendsto
      simpa [Filter.EventuallyEq] using hl.eventually hz
    have hd := ((((hasDerivAt_id' (0:ℝ)).mul_const (v 0)).const_add 1).log
      (by simp)).neg.sub_const (log 2)
    have hder := h.unique (hd.congr_of_eventuallyEq he)
    simpa [pair_inner,anchoredScore_eq,tail,rightScore,leftScore,velocity] using hder
  have hh : p ∈ Ioo (0:ℝ) 1 := ⟨h0,hp.2⟩
  have hl : Tendsto (fun y : ℝ ↦ y • v) (𝓝 0) (𝓝 0) := by
    simpa using hline.continuousAt.tendsto
  have hd := (logAt_analytic (q:=trueParam 1 t) one_pos hh).differentiableAt.hasFDerivAt
    |>.comp_hasDerivAt_of_eq 0 (step_line v) (by ext i; fin_cases i <;> simp [step])
  rw [logAt_fderiv (q:=trueParam 1 t) one_pos hh] at hd
  rw [← axis_inner t p v]
  exact h.unique (hd.congr_of_eventuallyEq (hl.eventually (hi h0)))

theorem left_bound (ht : t ∈ Ico (-1:ℝ) (1/2)) :
    ∃ C > (0:ℝ), ∃ d > (0:ℝ), ∀ p ∈ Ico (0:ℝ) d, ∀ z : V, ‖z‖ ≤ d →
      shifted t z ∈ domain →
      |logAt (trueParam 1 t) p (step z) - logAt (trueParam 1 t) p 0 - ⟪pairScore t p,z⟫| ≤
        ‖z‖^2*C := by
  obtain ⟨F,hF,hpos,hi,hzero⟩ := left_log t
  obtain ⟨K,U,hU,hK⟩ := (hF.fderiv.contDiffAt (n:=1)).exists_lipschitzOnWith
  obtain ⟨a,ha,ha'⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp hi
  have hs : ∀ᶠ z in 𝓝 ((0:V),(0:ℝ)), 0 < 1+z.1 0 := by
    have hc : ContinuousAt (fun z : V × ℝ ↦ 1+z.1 0) (0,0) := by fun_prop
    exact hc.eventually (lt_mem_nhds (by simp))
  have hA : ∀ᶠ z in 𝓝 ((0:V),(0:ℝ)), AnalyticAt ℝ F z :=
    (isOpen_analyticAt ℝ F).mem_nhds hF
  obtain ⟨r,hr,hr'⟩ := Metric.nhds_basis_closedBall.mem_iff.mp
    (hpos.and (hs.and (hA.and (eventually_mem_set.mpr hU))))
  refine ⟨(K:ℝ)+1,by positivity,min r (min a 1),lt_min hr (lt_min ha one_pos),?_⟩
  intro p hp z hz hq
  obtain ⟨hpr,hpa,hp'⟩ : p < r ∧ p < a ∧ p < 1 := by
    simpa only [lt_min_iff] using hp.2
  let S := Metric.closedBall (0 : V) ‖z‖ ×ˢ ({p} : Set ℝ)
  have hc : Convex ℝ S := (convex_closedBall _ _).prod (convex_singleton _)
  have h0 : ((0:V),p) ∈ S := ⟨Metric.mem_closedBall_self (norm_nonneg _),rfl⟩
  have hz' : (z,p) ∈ S := ⟨by simp,rfl⟩
  have hnorm (x : V × ℝ) (hx : x ∈ S) : ‖x-((0:V),p)‖ ≤ ‖z‖ := by
    have he : x.2 = p := hx.2
    simpa [Prod.norm_def,he] using hx.1
  have he (x : V × ℝ) (hx : x ∈ S) := hr' (show x ∈ Metric.closedBall ((0:V),(0:ℝ)) r by
    have hxe : x.2 = p := hx.2
    have hx' : ‖x.1‖ ≤ ‖z‖ := by simpa using hx.1
    rw [Metric.mem_closedBall,Prod.dist_eq,max_le_iff]
    simpa [hxe,Real.norm_eq_abs,abs_of_nonneg hp.1] using
      And.intro (hx'.trans (hz.trans (min_le_left _ _))) hpr.le)
  have hf (x : V × ℝ) (hx : x ∈ S) :
      ‖fderiv ℝ F x - fderiv ℝ F (0,p)‖ ≤ ((K:ℝ)+1)*‖z‖ := by
    apply (hK.norm_sub_le (he x hx).2.2.2 (he _ h0).2.2.2).trans
    exact mul_le_mul (by linarith) (hnorm x hx) (norm_nonneg _) (by positivity)
  have hb := hc.norm_image_sub_le_of_norm_fderiv_le'
    (fun x hx ↦ (he x hx).2.2.1.differentiableAt) hf h0 hz'
  have hder := first (t:=t) ⟨hp.1,hp'⟩ (he _ h0).2.2.1
    (fun hh ↦ ha' (show p ∈ Ioo 0 a from ⟨hh,hpa⟩)) hzero z
  have hd : (z,p)-((0:V),p) = (z,(0:ℝ)) := by ext <;> simp
  rw [hd,hder,norm_eq_abs,Prod.norm_def,norm_zero,max_eq_left (norm_nonneg _),
    mul_assoc,← sq,mul_comm] at hb
  have hq₀ : shifted t 0 ∈ domain := by
    simpa [shifted,domain] using (show t ∈ Icc (-1:ℝ) 1 from ⟨ht.1,by linarith [ht.2]⟩)
  rw [logAt,logAt,true_gap one_pos,move_step t (he _ hz').2.1,move_zero,
    ((he _ hz').1 hp.1 hq).2,show trueParam 1 t = shifted t 0 by simp [shifted,trueParam],
    ((he _ h0).1 hp.1 hq₀).2]
  exact hb

end Asymptotics.FKMLContact.Triple
