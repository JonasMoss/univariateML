module

public import Asymptotics.Families.FKMLContactGapBothGradient
import Mathlib.Tactic

set_option linter.style.header false

/-! # Evaluating the FKML curvature at the limiting direction, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint
namespace Asymptotics.FKMLContact

variable {t ε : ℝ}

theorem heldSlope_norm (L : Bool) (ht : t ∈ Ico (1/2:ℝ) 1) :
    ‖((1,heldSlope L 1 t) : Pair)‖ ≤ 1 := by
  have ht₀ : 0 < t := by linarith [ht.1]
  cases L <;> simp [Prod.norm_def,heldSlope,abs_of_pos ht₀] <;> nlinarith [ht.2]

private theorem held_population (ht : t ∈ Ico (1/2:ℝ) 1) {v : ℝ}
    (hv : ‖((1,v) : Pair)‖ ≤ 1) :
    (∫ p, (H 1 t p (1,v)).1 ∂unitLaw) + v*(∫ p, (H 1 t p (1,v)).2 ∂unitLaw) =
    -(∫ p, project (1,v) (score 1 t p)^2 ∂unitLaw) := by
  have h := integrable_H ht hv
  have hu := contact_outer_integrable ht (1,v)
  rw [← fst_integral h,← snd_integral h,population ht hv,Prod.fst_neg,Prod.snd_neg,
    fst_integral hu,snd_integral hu,mul_neg,← neg_add,← integral_const_mul,
    ← integral_add hu.fst (hu.snd.const_mul v)]
  congr 1
  apply integral_congr_ae
  filter_upwards with p
  simp only [project,Prod.smul_fst,Prod.smul_snd,smul_eq_mul]
  ring

private abbrev Input := ℝ × ℝ × ℝ × ℝ × ℝ × ℝ × ℝ

private def eval (L : Bool) (v : ℝ) (z : Input) :=
  let a := z.1
  let b := z.2.1
  let x := z.2.2.1
  let y := z.2.2.2.1
  let r := z.2.2.2.2.1
  let s := z.2.2.2.2.2.1
  let f := z.2.2.2.2.2.2
  let w := heldSlope L a b
  x+(w-v)*r+(heldSecond L a b*f+w*(y+(w-v)*s))

theorem held_eval (L : Bool) (ht : t ∈ Ico (1/2:ℝ) 1) (hε : 0 < ε) :
    let v := heldSlope L 1 t
    ∃ η > (0:ℝ), ∀ a b x y r s f : ℝ, |a-1| ≤ η → |b-t| ≤ η →
      |x-(∫ p, (H 1 t p (1,v)).1 ∂unitLaw)| ≤ η →
      |y-(∫ p, (H 1 t p (1,v)).2 ∂unitLaw)| ≤ η →
      |r-(∫ p, (H 1 t p (0,1)).1 ∂unitLaw)| ≤ η →
      |s-(∫ p, (H 1 t p (0,1)).2 ∂unitLaw)| ≤ η → |f| ≤ η →
      let w := heldSlope L a b
      |x+(w-v)*r+(heldSecond L a b*f+w*(y+(w-v)*s))+
        (∫ p, project (1,v) (score 1 t p)^2 ∂unitLaw)| ≤ ε := by
  intro v
  let z : Input := (1,t,∫ p, (H 1 t p (1,v)).1 ∂unitLaw,∫ p, (H 1 t p (1,v)).2 ∂unitLaw,
    ∫ p, (H 1 t p (0,1)).1 ∂unitLaw,∫ p, (H 1 t p (0,1)).2 ∂unitLaw,0)
  have hc : ContinuousAt (eval L v) z := by
    unfold eval heldSlope heldSecond
    cases L <;> simp only [Bool.false_eq_true,↓reduceIte] <;> fun_prop (disch := simp [z])
  have hid : eval L v z = -(∫ p, project (1,v) (score 1 t p)^2 ∂unitLaw) := by
    simpa [eval,z,v] using held_population ht (heldSlope_norm L ht)
  obtain ⟨δ,hδ,hd⟩ := Metric.continuousAt_iff.mp hc ε hε
  refine ⟨δ/2,by positivity,?_⟩
  intro a b x y r s f ha hb hx hy hr hs hf w
  have hz : dist (a,b,x,y,r,s,f) z < δ := by
    simp only [z,Prod.dist_eq,max_lt_iff,Real.dist_eq,sub_zero]
    exact ⟨ha.trans_lt (half_lt_self hδ),hb.trans_lt (half_lt_self hδ),
      hx.trans_lt (half_lt_self hδ),hy.trans_lt (half_lt_self hδ),
      hr.trans_lt (half_lt_self hδ),hs.trans_lt (half_lt_self hδ),hf.trans_lt (half_lt_self hδ)⟩
  have h := hd hz
  rw [hid,Real.dist_eq,sub_neg_eq_add] at h
  exact h.le

private theorem H_split (a b u w v : ℝ) :
    H a b u (1,w) = H a b u (1,v) + (w-v) • H a b u (0,1) := by
  rw [← H_smul]
  unfold H
  rw [← map_add]
  congr 1
  ext <;> simp [project]
  ring

theorem held_sum_eq (L : Bool) (a b v : ℝ) (u : ℕ → ℝ) (n : ℕ) :
    let w := heldSlope L a b
    let m := (n:ℝ)⁻¹
    let x := m * ∑ j ∈ Finset.range n, (H a b (u j) (1,v)).1
    let y := m * ∑ j ∈ Finset.range n, (H a b (u j) (1,v)).2
    let r := m * ∑ j ∈ Finset.range n, (H a b (u j) (0,1)).1
    let s := m * ∑ j ∈ Finset.range n, (H a b (u j) (0,1)).2
    let f := m * ∑ j ∈ Finset.range n, (score a b (u j)).2
    (∑ j ∈ Finset.range n,
      let h := H a b (u j) (1,w)
      h.1+(heldSecond L a b*(score a b (u j)).2+w*h.2))/(√(n:ℝ))^2 =
      x+(w-v)*r+(heldSecond L a b*f+w*(y+(w-v)*s)) := by
  intro w m x y r s f
  rw [sq_sqrt (Nat.cast_nonneg n),div_eq_inv_mul]
  dsimp only
  conv_lhs =>
    enter [2,2,j]
    rw [H_split a b (u j) w v]
  simp only [Prod.fst_add,Prod.snd_add,Prod.smul_fst,Prod.smul_snd,smul_eq_mul,
    Finset.sum_add_distrib,← Finset.mul_sum]
  unfold x y r s f m
  ring

theorem held_near (L : Bool) (ht : 0 < t) {δ : ℝ} (hδ : 0 < δ) :
    ∃ d ∈ Ioc (0:ℝ) (1/4), d ≤ δ ∧ ∀ a e h : ℝ, |a-1| ≤ d → |e| ≤ d → |h| ≤ d →
      let b := farShape t e h a (heldScale L e a)
      0 < b ∧ |b-t| ≤ δ := by
  let f := fun z : ℝ × ℝ × ℝ ↦ farShape t z.2.1 z.2.2 z.1 (heldScale L z.2.1 z.1)
  have he : f (1,0,0) = t := by cases L <;> simp [f,farShape,heldScale]
  have hc : ContinuousAt f (1,0,0) := by
    unfold f farShape heldScale
    cases L <;> simp only [Bool.false_eq_true,↓reduceIte] <;> fun_prop (disch := simp)
  obtain ⟨r,hr,h⟩ := Metric.continuousAt_iff.mp hc _ (lt_min ht hδ)
  let d := min (min (1/4) δ) (r/2)
  have hd := min_le_left (min (1/4) δ) (r/2)
  have hdr : d < r := (min_le_right _ _).trans_lt (half_lt_self hr)
  refine ⟨d,⟨by unfold d; positivity,hd.trans (min_le_left _ _)⟩,hd.trans (min_le_right _ _),?_⟩
  intro a e H ha he' hh b
  have h' := h (show dist (a,e,H) (1,0,0) < r by
    simp only [Prod.dist_eq,Real.dist_eq,sub_zero,max_lt_iff]
    exact ⟨ha.trans_lt hdr,he'.trans_lt hdr,hh.trans_lt hdr⟩)
  rw [he,Real.dist_eq,lt_min_iff] at h'
  change |b-t| < t ∧ |b-t| < δ at h'
  exact ⟨by linarith [(abs_lt.mp h'.1).1],h'.2.le⟩

end Asymptotics.FKMLContact
