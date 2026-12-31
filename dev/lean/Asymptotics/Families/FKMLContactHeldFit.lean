module

public import Asymptotics.Families.FKMLContactBothGradient
public import Asymptotics.Families.FKMLContactGapBothGradient
import Mathlib.Tactic

set_option linter.style.header false

/-! # The fixed-location and fixed-scale paths at estimated endpoints, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

def heldMask (L : Bool) : Free := ⟨L,!L,true,true⟩

theorem held_free (L : Bool) : (heldMask L).loc = true ∨ (heldMask L).scale = true := by
  cases L <;> simp [heldMask]

def heldShape (L : Bool) (t e H a : ℝ) := farShape t e H a (heldScale L e a)

variable {t : ℝ}

theorem held_geometry (L : Bool) (ht : t ∈ Ico (1/2:ℝ) 1) :
    ∃ δ ∈ Ioc (0:ℝ) (1/4), ∀ {a e H : ℝ}, |e| ≤ δ → |H| ≤ δ → a ∈ Icc (1-δ) 1 →
      0 < a ∧ 0 < heldScale L e a ∧ heldShape L t e H a ∈ Ioo (0:ℝ) 1 ∧
      |heldShape L t e H a-t| ≤ 64*(|H|+|e|+|a-1|) := by
  obtain ⟨u,hu,hg⟩ := both_geometry ht
  let δ := min (1/4) (u/8)
  have hd : δ ≤ 1/4 := min_le_left _ _
  refine ⟨δ,⟨by unfold δ; positivity,hd⟩,?_⟩
  intro a e H he hH ha
  have ha0 : 0 < a := by linarith [ha.1]
  have h₁ : |a-1| ≤ δ := abs_le.mpr ⟨by linarith [ha.1],by linarith [ha.2,he,abs_nonneg e]⟩
  have h₂ : |heldScale L e a-1| ≤ |a-1|+|e| := by
    cases L
    · change |a*(1-e)-1| ≤ _
      rw [show a*(1-e)-1 = a-1-a*e by ring]
      apply (abs_sub _ _).trans
      rw [abs_mul,abs_of_pos ha0]
      exact add_le_add le_rfl (mul_le_of_le_one_left (abs_nonneg _) ha.2)
    simp [heldScale]; positivity
  obtain ⟨hb,_,hb',_,_,hs⟩ := hg a (heldScale L e a) e H
    (by linarith only [he,hH,h₁,h₂,hu,show δ ≤ u/8 from min_le_right _ _])
  refine ⟨ha0,by linarith [hs.1],⟨lt_trans (by norm_num) hb.1,hb.2⟩,?_⟩
  unfold heldShape
  linarith only [hb',h₂,abs_nonneg H]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {Q : ℕ → Ω → Chart}

theorem held_fit (L : Bool) (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t (heldMask L) Q) :
    ∃ B > (0:ℝ), ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      let e := fixedEdge s t n w
      let Y := bothShift t (Q n w)
      let a := spanShape s t Q n w
      a ∈ Icc (1/2:ℝ) 1 ∧ 1-a ≤ B*logWindow n ∧ |Y| ≤ B*logWindow n ∧
      openAt s t n w Y ∧ (Q n w).1.2 = heldScale L e a ∧
      ∀ b ∈ Ioc (0:ℝ) 1, 0 < heldScale L e b → heldShape L t e Y b ∈ Ioo (0:ℝ) 1 →
        bothTotal s t n w b (heldScale L e b) Y ≤
          bothTotal s t n w a (heldScale L e a) Y + marginCost n := by
  obtain ⟨B,hB,hf⟩ := both_fit s ht hm h rfl rfl (held_free L)
  refine ⟨B,hB,?_⟩
  filter_upwards [hf] with i hi
  intro n w e Y a
  obtain ⟨ha,ha',_,hy,ho,hl,hs,hmax⟩ := hi
  have he : (Q n w).1.2 = heldScale L e a := by
    cases L
    · have h₀ : 0 < a := by linarith [ha.1]
      have h₁ : e+(Q n w).1.2/a = 1 := hl rfl
      exact (div_eq_iff h₀.ne').mp (show (Q n w).1.2/a = 1-e by linarith) |>.trans (mul_comm _ _)
    exact hs rfl
  refine ⟨ha,ha',hy,ho,he,?_⟩
  intro b hb hσ hfar
  rw [← he]
  apply hmax b hb _ hσ Y ho hfar
  · cases L
    · change _ → e+b*(1-e)/b = 1
      intro _
      rw [mul_div_cancel_left₀ _ hb.1.ne']
      ring
    simp [heldMask]
  cases L <;> simp [heldMask,heldScale]

end Asymptotics.FKMLContact
