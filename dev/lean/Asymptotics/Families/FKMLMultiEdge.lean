module

public import Asymptotics.Families.FKMLMultiSmooth
public import Asymptotics.Families.FKMLMixedScore
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform edge expansion in the normalized gap

## Deviations
Issue #114. The expansion is local at a fractional fast shape. The
reference gap g is measured in the chart with zero central displacement.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed.MultiEdge

variable {Z : E → ℝ} {t r g : ℝ}

def arg (k : Bool) (t r g : ℝ) (v : V) : E :=
  (t + v 1, r + v 2, g, g ^ (1 / (t + v 1) - 1),
    if k then 1 else (t + v 1) / (t * exp (v 0)))

def mainLog (k : Bool) (t r g : ℝ) (Z : E → ℝ) (v : V) :=
  (1 / (t + v 1) - 1) * log g + smoothLog t Z (arg k t r g v)

theorem arg_near (k : Bool) (ht : t ∈ Ioo (1/2:ℝ) 1) {P : E → Prop}
    (h : ∀ᶠ e in 𝓝 (base t r), P e) :
    ∃ δ > (0:ℝ), ∀ g ∈ Ioo (0:ℝ) δ, ∀ v : V, ‖v‖ ≤ δ → P (arg k t r g v) := by
  have ht₀ : 0 < t := by linarith [ht.1]
  have hb : 0 < 1 / t - 1 := sub_pos.mpr ((one_lt_div ht₀).mpr ht.2)
  let f : ℝ × V → E := fun z ↦ arg k t r z.1 z.2
  have hc : ContinuousAt f (0, 0) := by
    have ha : ContinuousAt (fun z : ℝ × V ↦ t + z.2 1) (0, 0) := by fun_prop
    have hw : ContinuousAt (fun z : ℝ × V ↦ z.1 ^ (1 / (t + z.2 1) - 1)) (0, 0) :=
      continuousAt_fst.rpow ((continuousAt_const.div ha (by simpa using ht₀.ne')).sub
        continuousAt_const) (.inr (by simpa using hb))
    unfold f arg
    refine ha.prodMk (ContinuousAt.prodMk (by fun_prop)
      (continuousAt_fst.prodMk (hw.prodMk ?_)))
    cases k <;> simp only [Bool.false_eq_true, ↓reduceIte] <;> fun_prop (disch := positivity)
  have he : f (0,0) = base t r := by simp [-one_div, f, arg, base, zero_rpow hb.ne', ht₀.ne']
  rw [← he] at h
  obtain ⟨δ,hδ,H⟩ := Metric.eventually_nhds_iff.mp (hc.eventually h)
  refine ⟨δ/2, half_pos hδ, fun g hg v hv ↦ H (y := (g,v)) ?_⟩
  rw [Prod.dist_eq, dist_zero_right, dist_zero_right, norm_eq_abs, abs_of_pos hg.1]
  exact max_lt (hg.2.trans (half_lt_self hδ)) (hv.trans_lt (half_lt_self hδ))

theorem arg_diff (k : Bool) (ht : 0 < t) (hg : 0 < g) (r : ℝ) :
    DifferentiableAt ℝ (arg k t r g) 0 := by
  have hd (i : Fin 3) : DifferentiableAt ℝ (fun x : V ↦ x i) 0 := (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i).differentiableAt
  have h₀ := hd 0
  have h₁ := hd 1
  have h₂ := hd 2
  unfold arg
  cases k <;> simp only [Bool.false_eq_true, ↓reduceIte] <;>
    fun_prop (disch := simp [ht.ne',hg.ne'])

def LiftTaylor (k : Bool) (t r : ℝ) :=
  ∀ F : E → ℝ, AnalyticAt ℝ F (base t r) →
    ∃ C > (0 : ℝ), ∃ d > (0 : ℝ), ∀ g ∈ Ioo (0 : ℝ) d, ∀ v : V, ‖v‖ ≤ d →
      |F (arg k t r g v) - F (arg k t r g 0) -
        fderiv ℝ (fun x ↦ F (arg k t r g x)) 0 v| ≤ C * ‖v‖ ^ 2 ∧
      ‖arg k t r g v - arg k t r g 0‖ ≤ C * ‖v‖

def Valid (Z : E → ℝ) (e : E) : Prop :=
  0 < e.1 ∧ 0 < Z e ∧ prob Z e < 1 ∧ equation e (Z e) = e.2.2.2.2

theorem control (k : Bool) (ht : t ∈ Ioo (1/2:ℝ) 1) (hT : LiftTaylor k t r) :
    ∃ Z : E → ℝ, ∃ C > (0:ℝ), ∃ d ∈ Ioo (0:ℝ) 1, ∀ g ∈ Ioo (0:ℝ) d,
      DifferentiableAt ℝ (mainLog k t r g Z) 0 ∧
      ∀ v : V, ‖v‖ ≤ d → Valid Z (arg k t r g v) ∧
        |smoothPole Z (arg k t r g v) - smoothPole Z (arg k t r g 0)| ≤ C * ‖v‖ ∧
        |mainLog k t r g Z v - mainLog k t r g Z 0 -
          fderiv ℝ (mainLog k t r g Z) 0 v| * g ≤ C * ‖v‖ ^ 2 := by
  have ht₀ : 0 < t := by linarith [ht.1]
  obtain ⟨Z,hZ,hz,H⟩ := inverse ht₀ r
  obtain ⟨hl,hp⟩ := smooth ht₀ hZ hz
  let B : E → ℝ := fun e ↦ 1 / e.1 - 1
  have hb : AnalyticAt ℝ B (base t r) :=
    (analyticAt_const.div analyticAt_fst ht₀.ne').sub analyticAt_const
  obtain ⟨K,S,hS,hL⟩ := (hp.contDiffAt (n := 1)).exists_lipschitzOnWith
  have hu : ∀ᶠ e in 𝓝 (base t r), Valid Z e ∧ e ∈ S ∧
      AnalyticAt ℝ (smoothLog t Z) e ∧ AnalyticAt ℝ B e := by
    filter_upwards [H, eventually_mem_nhds_iff.mpr hS, hl.eventually_analyticAt,
      hb.eventually_analyticAt, continuousAt_fst.eventually
        (lt_mem_nhds (show 0 < (base t r).1 from ht₀))] with e he hs h₁ h₂ h₃
    exact ⟨⟨h₃, he⟩, mem_of_mem_nhds hs, h₁, h₂⟩
  obtain ⟨δ,hδ,hvalid⟩ := arg_near k ht hu
  obtain ⟨A,hA,a,ha,h₁⟩ := hT _ hl
  obtain ⟨D,hD,b,hb',h₂⟩ := hT _ hb
  let d := min (1/2) (min δ (min a b))
  have hd : d ∈ Ioo (0:ℝ) 1 := ⟨by unfold d; positivity,
    (min_le_left _ _).trans_lt (by norm_num)⟩
  have hδ' : d ≤ δ := (min_le_right _ _).trans (min_le_left _ _)
  have hab : d ≤ min a b := (min_le_right _ _).trans (min_le_right _ _)
  obtain ⟨ha',hb''⟩ := le_min_iff.mp hab
  refine ⟨Z,A + D + K * A, by positivity, d,hd, ?_⟩
  intro g hg
  have hg' : g < 1 := hg.2.trans hd.2
  have hv := hvalid g ⟨hg.1,hg.2.trans_le hδ'⟩
  obtain ⟨_, hs, hl₀, hb₀⟩ := hv 0 (by simpa using hδ.le)
  let f := arg k t r g
  have hf : DifferentiableAt ℝ f 0 := arg_diff k ht₀ hg.1 r
  have hF := hl₀.differentiableAt.comp 0 hf
  have hB := hb₀.differentiableAt.comp 0 hf
  have he : mainLog k t r g Z = fun v ↦ (B ∘ f) v * log g + (smoothLog t Z ∘ f) v := rfl
  rw [he]
  refine ⟨(hB.mul_const _).add hF, ?_⟩
  intro v hv'
  obtain ⟨hval,hsv,_⟩ := hv v (hv'.trans hδ')
  obtain ⟨hx,hx'⟩ := h₁ g ⟨hg.1,hg.2.trans_le ha'⟩ v (hv'.trans ha')
  have hy := (h₂ g ⟨hg.1,hg.2.trans_le hb''⟩ v (hv'.trans hb'')).1
  refine ⟨hval, ?_, ?_⟩
  · have H' := hL.dist_le_mul _ hsv _ hs
    rw [Real.dist_eq, dist_eq_norm] at H'
    exact H'.trans ((mul_le_mul_of_nonneg_left hx' (by positivity : 0 ≤ (K : ℝ))).trans
      (by nlinarith [norm_nonneg v]))
  have hlog : |log g| * g ≤ 1 := by
    rw [abs_of_neg (log_neg hg.1 hg'), ← log_inv]
    have h := mul_le_mul_of_nonneg_right (log_le_sub_one_of_pos (inv_pos.mpr hg.1)) hg.1.le
    rw [sub_mul, inv_mul_cancel₀ hg.1.ne'] at h
    linarith [hg.1]
  have hh := (hB.hasFDerivAt.mul_const (log g)).add hF.hasFDerivAt
  rw [show fderiv ℝ (fun v ↦ (B ∘ f) v * log g + (smoothLog t Z ∘ f) v) 0 = _ from hh.fderiv]
  rw [add_apply, smul_apply, smul_eq_mul, mul_comm (log g)]
  change |B (f v) * log g + smoothLog t Z (f v) - (B (f 0) * log g + smoothLog t Z (f 0)) -
      (fderiv ℝ (B ∘ f) 0 v * log g + fderiv ℝ (smoothLog t Z ∘ f) 0 v)| * g ≤ _
  rw [show ∀ x y a b c d l : ℝ, x*l+y-(a*l+b)-(c*l+d) = (x-a-c)*l+(y-b-d) by
    intros; ring]
  apply (mul_le_mul_of_nonneg_right (abs_add_le _ _) hg.1.le).trans
  rw [add_mul, abs_mul, mul_assoc]
  apply (add_le_add (mul_le_mul hy hlog (by have := hg.1; positivity) (by positivity))
    (mul_le_mul hx hg'.le hg.1.le (by positivity))).trans
  nlinarith [show 0 ≤ (K : ℝ) * A * ‖v‖ ^ 2 by positivity]

end Asymptotics.FKMLMixed.MultiEdge
