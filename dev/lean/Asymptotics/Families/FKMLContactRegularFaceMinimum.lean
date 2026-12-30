module

public import Asymptotics.Families.FKMLContactRegularFacePath
import all Asymptotics.Families.FKMLContactGapProfile
import all Asymptotics.Families.FKMLContactClearanceMinimum
import all Asymptotics.Families.FKMLGlobalUSC
import all Asymptotics.Families.FKMLRegularScale
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The derivative at the true sample minimum

At a pinned minimum a slack test can only move the opposite shape,
which gives an exactly constant contact density. At interior minima use
the signed upper bound for the path derivative.

## Deviations
Only small clearance is needed. No deterministic lower cutoff on that
clearance is assumed.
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

variable {q : Chart} {b : Bool} {r y : ℝ}

private theorem interior (hq : Near t f q) (b : Bool) (r : ℝ) {p : ℝ}
    (hp : p ∈ Ioo (0:ℝ) 1) (hy : physical q p = y) :
    HasDerivAt (fun c : ℝ ↦ log (density y (curve t f b q (c*r))))
      (r * (if b then rightScore q.2.1 q.2.2 p else inwardScore f.loc q.2.1 q.2.2 p)) 0 := by
  have hs := hq.1.1.1
  have ha : 0 < q.2.1 := by linarith [hq.2.2.1]
  cases b
  · let k := if f.loc then 0 else -(q.1.2/q.2.1)
    have h := (hasDerivAt_id' (0:ℝ)).mul_const r
    have hσ := (h.mul_const k).const_add q.1.2
    have ha' := h.const_sub q.2.1
    have hμ := (hσ.div ha' (by simpa using ha.ne')).const_add (edge q)
    have hz := profile_deriv (t:=q.2.2) hμ hσ ha' (by simpa using hs) hp
      (x:=y) (by simpa [edge] using hy)
    simp only [fast,Bool.false_eq_true,↓reduceIte]
    convert hz using 1
    simp only [one_mul,zero_mul,add_zero,sub_zero,inwardScore]
    unfold k
    split <;> field_simp <;> ring
  let v : ScoreSpace := !₂[0,0,0,r]
  have h := logAt_deriv hs hp v
  rw [vector_inner] at h
  have h' : HasDerivAt (fun c : ℝ ↦ logAt q p (c • v)) (r * rightScore q.2.1 q.2.2 p) 0 := by
    simpa [v,fullScore,projection] using h
  apply h'.congr_of_eventuallyEq
  filter_upwards with c
  simp [slow,logAt,hy,move,v]

theorem minimum (hb : Enabled t f b) (hq : Near t f q) (hn : ¬binds b q) (hr : 0 < r)
    (hy : 0 < density y q) (hd : y - edge q ≤ 1/4) :
    ∃ D ≤ 64*r, HasDerivAt (fun c : ℝ ↦ log (density y (curve t f b q (c*r)))) D 0 ∧
      ∀ᶠ c : ℝ in 𝓝 0, 0 < density y (curve t f b q (c*r)) := by
  have hs := hq.1.1.1
  have ha : 0 < q.2.1 := by linarith [hq.2.2.1]
  have ht : q.2.2 ∈ Ico (-1:ℝ) 1 := ⟨hq.1.1.2.2.1,by linarith [hq.2.2.2]⟩
  have ha' : q.2.1 ∈ Icc (1/2:ℝ) 1 := ⟨hq.2.2.1,hq.1.1.2.1.2⟩
  by_cases he : ∃ p ∈ Ioo (0:ℝ) 1, physical q p = y
  · obtain ⟨p,hp,hp'⟩ := he
    have hu : p ≤ 2*(y - edge q) := by
      have hw := (tail_mvt _ (show 1-p ∈ Ioo (0:ℝ) 1 from
        ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩) ht.2.le).1
      have h₁ := self_le_rpow_of_le_one hp.1.le hp.2.le ha'.2
      have h₂ := le_div_self (hp.1.le.trans h₁) ha ha'.2
      rw [← hp', Clearance.distance_eq ha]
      nlinarith [hp.1,hq.2.1]
    have hu' : p ≤ 1/2 := by linarith
    refine ⟨_, ?_, interior hq b r hp hp', ?_⟩
    · rw [mul_comm (64:ℝ)]
      apply mul_le_mul_of_nonneg_left _ hr.le
      split
      · exact opposite_upper ht ha' hp hu'
      exact contact_upper _ ht ha' hp hu'
    have hl : edge q < y := by linarith [hp.1]
    have hm : y < q.1.1 := by
      unfold edge at hd
      linarith [le_div_self hs.le ha ha'.2,hq.2.1]
    have hc : Tendsto (fun c : ℝ ↦ (curve t f b q (c*r)).1.1) (𝓝 0) (𝓝 q.1.1) := by
      suffices ContinuousAt (fun c : ℝ ↦ (curve t f b q (c*r)).1.1) 0 by
        simpa using this.tendsto
      cases b
      · simp only [fast]
        fun_prop (disch := simpa using ha.ne')
      simp only [slow]
      fun_prop
    filter_upwards [nearby hb hq hn r,hc.eventually_const_lt hm] with c h hμ
    let z := curve t f b q (c*r)
    have hh : z.1.1-y < z.1.2/z.2.1 := by
      change edge q + z.1.2/z.2.1 - y < _
      linarith
    have hh' : z.2.2 ≤ 0 ∨ y-z.1.1 < z.1.2/z.2.2 := by
      by_cases hz : z.2.2 ≤ 0
      · exact Or.inl hz
      exact Or.inr ((sub_neg.mpr hμ).trans (div_pos h.1.1.1 (not_le.mp hz)))
    obtain ⟨v,hv,hv'⟩ := interior_witness h.1.1 (Or.inr hh) hh'
    rw [← hv',density_on h.1.1 hv]
    exact weight_pos h.1.1 hv
  have hx : contact q y := by
    by_contra hx
    rw [density,dite_eq_right he,ite_eq_right hx] at hy
    exact lt_irrefl _ hy
  obtain ⟨ha₁,hx⟩ := hx.resolve_right (fun h ↦ ht.2.ne h.1)
  cases b
  · exact (hn ha₁).elim
  have hh : ∀ᶠ c : ℝ in 𝓝 0, density y (curve t f true q (c*r)) = (2*q.1.2)⁻¹ := by
    filter_upwards [nearby hb hq hn r] with c hc
    rw [contact_eq hc.1.1 (Or.inl (by simp [slow,ha₁,hx])),slow]
  refine ⟨0,by positivity,(hasDerivAt_const _ (log ((2*q.1.2)⁻¹))).congr_of_eventuallyEq ?_,?_⟩
  · exact hh.mono fun c h ↦ congrArg log h
  exact hh.mono fun c h ↦ by rw [h]; positivity

end RegularFace
end Asymptotics.FKMLContact
