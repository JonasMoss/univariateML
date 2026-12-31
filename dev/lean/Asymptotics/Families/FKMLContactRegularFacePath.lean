module

public import Asymptotics.Families.FKMLContactRegularFacePoint
public import Asymptotics.Families.FKMLContactRegularFaceBinding
import all Asymptotics.Families.FKMLContactGapVectorMax
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Feasible tests for the two regular contact faces

An inward step keeps the observed left endpoint fixed. With held
location the physical scale changes in proportion to the contact shape.

## Deviations
For slack fits feasibility is two-sided locally. The uniform interval
for the finite difference is only asserted in the inward direction.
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

variable {q : Chart} {b : Bool} {r : ℝ}

def dir (f : Free) (b : Bool) (q : Chart) : V :=
  if b then !₂[0, 0, 1] else !₂[if f.loc then 0 else -(q.1.2 / q.2.1), -1, 0]

def line (t : ℝ) (f : Free) (b : Bool) (q : Chart) (r : ℝ) : V :=
  fitCoord t q + r • dir f b q

def curve (t : ℝ) (f : Free) (b : Bool) (q : Chart) (r : ℝ) : Chart :=
  let x := line t f b q r
  ((edge q + (1+x 0)/(1+x 1),1+x 0),1+x 1,t+x 2)

def Near (t : ℝ) (f : Free) (q : Chart) :=
  q ∈ holds t f ∧ 1/2 ≤ q.1.2 ∧ 1/2 ≤ q.2.1 ∧ q.2.2 ≤ 1/2

def Valid (t : ℝ) (f : Free) (b : Bool) (q : Chart) (r : ℝ) :=
  curve t f b q r ∈ holds t f ∧
    0 < (curve t f b q r).2.1 ∧ (curve t f b q r).2.2 < 1

@[simp] theorem curve_zero (t : ℝ) (f : Free) (b : Bool) (q : Chart) : curve t f b q 0 = q := by
  simp [curve,line,fitCoord,edge]

theorem slow (t : ℝ) (f : Free) (q : Chart) (r : ℝ) :
    curve t f true q r = (q.1,q.2.1,q.2.2+r) := by
  simp [curve,line,fitCoord,dir,edge]
  ring

theorem fast (t : ℝ) (f : Free) (q : Chart) (r : ℝ) :
    curve t f false q r =
      let σ := q.1.2 + r * (if f.loc then 0 else -(q.1.2 / q.2.1))
      ((edge q + σ / (q.2.1-r),σ),q.2.1-r,q.2.2) := by
  simp [curve,line,fitCoord,dir,← add_assoc, ← sub_eq_add_neg, ← add_sub_assoc]

private theorem path_feasible (hb : Enabled t f b) (hq : Near t f q)
    (hr : r < 1/4) (hl : (if b then -1-q.2.2 else q.2.1-1) ≤ r) :
    Valid t f b q r := by
  obtain ⟨⟨⟨hs,ha,ht⟩,hm,hσ,hf,ho⟩,_,ha₀,ht₀⟩ := hq
  cases b
  · change q.2.1-1 ≤ r at hl
    change f.fast = true ∧ (f.loc = true ∨ f.scale = true) at hb
    have h : 0 < q.2.1-r := by linarith
    have ha' : 0 < q.2.1 := by linarith
    unfold Valid
    rw [fast]
    by_cases hh : f.loc = true
    · simp only [hh,↓reduceIte,mul_zero,add_zero]
      exact ⟨⟨⟨hs, ⟨by linarith, by linarith⟩, ht⟩, by simp [hh], hσ,
        by simp [hb.1],ho⟩,h,by linarith⟩
    have hh' : f.scale = true := hb.2.resolve_left hh
    have hx : q.1.2 + r * -(q.1.2 / q.2.1) = (q.2.1-r)*(q.1.2/q.2.1) := by
      field_simp
      ring
    simp only [hh,Bool.false_eq_true,↓reduceIte,hx,mul_div_cancel_left₀ _ h.ne',edge,sub_add_cancel]
    exact ⟨⟨⟨mul_pos h (div_pos hs ha'),⟨by linarith,by linarith⟩,ht⟩,hm,
      by simp [hh'],by simp [hb.1],ho⟩,h,by linarith⟩
  change -1-q.2.2 ≤ r at hl
  change f.slow = true ∧ t = -1 at hb
  unfold Valid
  rw [slow]
  exact ⟨⟨⟨hs,ha,⟨by linarith,by linarith⟩⟩,hm,hσ,hf,by simp [hb.1]⟩,by linarith,by linarith⟩

theorem inward_valid (hb : Enabled t f b) (hq : Near t f q) (hr : r ∈ Ico (0:ℝ) (1/4)) :
    Valid t f b q r := by
  apply path_feasible hb hq hr.2
  split <;> linarith [hq.1.1.2.1.2,hq.1.1.2.2.1,hr.1]

theorem nearby (hb : Enabled t f b) (hq : Near t f q) (hn : ¬binds b q) (r : ℝ) :
    ∀ᶠ c : ℝ in 𝓝 0, Valid t f b q (c*r) := by
  have hl : (if b then -1-q.2.2 else q.2.1-1) < 0 := by
    cases b <;> simp [binds] at hn ⊢
    · exact lt_of_le_of_ne hq.1.1.2.1.2 hn
    linarith [lt_of_le_of_ne hq.1.1.2.2.1 (Ne.symm hn)]
  have hc : Tendsto (fun c : ℝ ↦ c*r) (𝓝 0) (𝓝 0) := by
    simpa using (tendsto_id : Tendsto id (𝓝 (0:ℝ)) (𝓝 0)).mul_const r
  filter_upwards [hc.eventually_const_lt hl, hc.eventually_lt_const
    (by norm_num : (0:ℝ) < 1/4)] with c h₁ h₂
  exact path_feasible hb hq h₂ h₁.le

def ok (t : ℝ) (z : V) := 0 < 1+z 0 ∧ 1+z 1 ∈ Ioc (0:ℝ) 1 ∧ t+z 2 ∈ Ico (-1:ℝ) 1

theorem Valid.ok (h : Valid t f b q r) : ok t (line t f b q r) :=
  ⟨h.1.1.1,⟨h.2.1,h.1.1.2.1.2⟩,h.1.1.2.2.1,h.2.2⟩

theorem ok.all {z : V} (h : ok t z) (m : ℝ) : admissible t m ⟨true,true,true,true⟩ z :=
  ⟨h.1,h.2.1,h.2.2,by simp⟩

theorem ok.domain {z : V} (h : ok t z) : Vector.shifted t z ∈ domain :=
  admissible_domain (h.all 0)

theorem Valid.density_eq (h : Valid t f b q r) (y : ℝ) :
    density y (curve t f b q r) = density (y-edge q) (Vector.shifted t (line t f b q r)) :=
  translated_density (h.ok.all (edge q)) y

end RegularFace
end Asymptotics.FKMLContact
