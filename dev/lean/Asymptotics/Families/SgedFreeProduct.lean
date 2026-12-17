module

public import Asymptotics.Families.SgedFreeChart
public import Asymptotics.Families.Rate2EdgeBalance

set_option linter.style.header false

/-! # Product structure of the free SGED limit

Every pair of endpoint trials is realized by a common total temperature
and a skew fraction, including pairs with one or both temperatures zero.
Profiling each displacement leaves two scalar temperature problems.

## Deviations

The decomposition is pathwise. The displacement profile uses the good
marked paths to ensure a finite, strictly positive sum on every soft side.
-/

@[expose] public section
open Real Set
namespace Asymptotics.SgedFree
open BhattRace BhattExperiment

def edgeSpace (w : Path) (b : Bool) : Set (ℝ × ℝ) :=
  {e | 0 ≤ e.2 ∧ (e.2 = 0 → 0 ≤ base false w b + e.1)}

noncomputable def edgeValue (w : Path) (b : Bool) (e : ℝ × ℝ) :=
  -e.1 + eulerMascheroniConstant * e.2 - penalty w b e.1 e.2

noncomputable def left (x : Trial) := (x.1.1, x.2.1 * x.2.2)

noncomputable def right (x : Trial) := (x.1.2, (1 - x.2.1) * x.2.2)

noncomputable def combine (l r : ℝ × ℝ) : Trial :=
  ((l.1, r.1), l.2 / (l.2 + r.2), l.2 + r.2)

variable {w : Path} {x : Trial} {l r : ℝ × ℝ}

theorem left_mem (hx : x ∈ space w) : left x ∈ edgeSpace w true :=
  ⟨mul_nonneg hx.1.1 hx.2.1, hx.2.2.1⟩

theorem right_mem (hx : x ∈ space w) : right x ∈ edgeSpace w false :=
  ⟨mul_nonneg (sub_nonneg.mpr hx.1.2) hx.2.1, hx.2.2.2⟩

theorem objective_eq (w : Path) (x : Trial) :
    objective w x = edgeValue w true (left x) + edgeValue w false (right x) := by
  unfold objective edgeValue left right
  dsimp only
  ring

theorem combine_spec (hl : l ∈ edgeSpace w true) (hr : r ∈ edgeSpace w false) :
    combine l r ∈ space w ∧ left (combine l r) = l ∧ right (combine l r) = r := by
  have ht := add_nonneg hl.1 hr.1
  have hh : l.2 / (l.2 + r.2) ≤ 1 ∧ l.2 / (l.2 + r.2) * (l.2 + r.2) = l.2 := by
    rcases ht.eq_or_lt with h | h
    · rw [← h, div_zero, zero_mul]
      exact ⟨zero_le_one, by linarith [hl.1,hr.1]⟩
    · exact ⟨(div_le_one h).mpr (le_add_of_nonneg_right hr.1), div_mul_cancel₀ _ h.ne'⟩
  have he : (1 - l.2 / (l.2 + r.2)) * (l.2 + r.2) = r.2 := by
    rw [sub_mul, one_mul, hh.2, add_sub_cancel_left]
  refine ⟨⟨⟨div_nonneg hl.1 ht, hh.1⟩, ht, ?_, ?_⟩, ?_, ?_⟩
  · simpa only [combine, hh.2] using! hl.2
  · simpa only [combine, he] using! hr.2
  · exact Prod.ext rfl hh.2
  · exact Prod.ext rfl he

theorem product_iff (hx : x ∈ space w) :
    IsMaxOn (objective w) (space w) x ↔
      IsMaxOn (edgeValue w true) (edgeSpace w true) (left x) ∧
      IsMaxOn (edgeValue w false) (edgeSpace w false) (right x) := by
  constructor
  · intro h
    constructor
    · intro l hl
      obtain ⟨hm,he,hf⟩ := combine_spec hl (right_mem hx)
      have hh := h hm
      simp only [Set.mem_ofPred_eq] at hh
      rw [objective_eq, he, hf, objective_eq] at hh
      exact le_of_add_le_add_right hh
    · intro r hr
      obtain ⟨hm,he,hf⟩ := combine_spec (left_mem hx) hr
      have hh := h hm
      simp only [Set.mem_ofPred_eq] at hh
      rw [objective_eq, he, hf, objective_eq] at hh
      exact le_of_add_le_add_left hh
  · rintro ⟨hl,hr⟩ y hy
    change objective w y ≤ objective w x
    rw [objective_eq, objective_eq]
    exact add_le_add (hl (left_mem hy)) (hr (right_mem hy))


open Rate2EdgeBalance

noncomputable def displacement (w : Path) (b : Bool) (p : ℝ) :=
  if p = 0 then -base false w b else optimalDisplacement p (GedMoving.limit w b 0 p)

noncomputable def profile (w : Path) (b : Bool) (p : ℝ) :=
  if p = 0 then base false w b
  else p * (eulerMascheroniConstant - 1 + log p - log (GedMoving.limit w b 0 p))

variable {b : Bool} {d p : ℝ}

theorem displacement_mem (w : Path) (b : Bool) (hp : 0 ≤ p) :
    (displacement w b p, p) ∈ edgeSpace w b :=
  ⟨hp, by intro h; simp [displacement, show p = 0 from h]⟩

theorem edge_soft (w : Path) (b : Bool) (d : ℝ) (hp : 0 < p) :
    edgeValue w b (d,p) = edge p (GedMoving.limit w b 0 p) d := by
  simp only [edgeValue, penalty, ite_eq_right hp.ne', edge, mul_comm eulerMascheroniConstant]
  congr 1
  rw [GedMoving.limit, GedMoving.limit, ← tsum_mul_right]
  apply tsum_congr
  intro i
  unfold GedMoving.term
  split
  · rw [← exp_add, add_zero]
    congr 1
    ring
  · rw [zero_mul]

theorem mass_pos (hw : Good w) (b : Bool) (hp : 0 < p) : 0 < GedMoving.limit w b 0 p := by
  apply (GedMoving.summable hw b 0 hp).tsum_pos _ (BhattSigns.first w.1 b)
  · simp only [GedMoving.term, BhattSigns.first_sign hw.1 b, ite_true]
    exact exp_pos _
  · intro i
    unfold GedMoving.term
    split
    · exact (exp_pos _).le
    · exact le_rfl

theorem profile_eq (hw : Good w) (b : Bool) (hp : 0 ≤ p) :
    edgeValue w b (displacement w b p, p) = profile w b p := by
  rcases hp.eq_or_lt with hp | hp
  · simp [← hp, displacement, edgeValue, penalty, profile]
  rw [edge_soft w b _ hp, displacement, profile, ite_eq_right hp.ne', ite_eq_right hp.ne']
  exact edge_profile hp (mass_pos hw b hp)

theorem profiled (hw : Good w) (he : (d, p) ∈ edgeSpace w b) :
    edgeValue w b (d, p) ≤ profile w b p ∧
      (edgeValue w b (d, p) = profile w b p → d = displacement w b p) := by
  rcases (show 0 ≤ p from he.1).eq_or_lt with hp | hp
  · subst p
    have hh : 0 ≤ base false w b + d := he.2 rfl
    simp only [edgeValue, profile, penalty, displacement, mul_zero, add_zero, ite_true, sub_zero]
    constructor <;> intros <;> linarith
  rw [← profile_eq hw b hp.le, edge_soft w b _ hp, edge_soft w b _ hp, displacement,
    ite_eq_right hp.ne']
  exact edge_unique hp (mass_pos hw b hp) d

theorem edge_iff (hw : Good w) {e : ℝ × ℝ} (he : e ∈ edgeSpace w b) :
    IsMaxOn (edgeValue w b) (edgeSpace w b) e ↔
      e.1 = displacement w b e.2 ∧ IsMaxOn (profile w b) (Ici 0) e.2 := by
  have hp : 0 ≤ e.2 := he.1
  constructor
  · intro h
    have hle : edgeValue w b (displacement w b e.2, e.2) ≤ edgeValue w b e :=
      h (displacement_mem w b hp)
    rw [profile_eq hw b hp] at hle
    have hEq := le_antisymm (profiled hw he).1 hle
    refine ⟨(profiled hw he).2 hEq, ?_⟩
    intro q hq
    change profile w b q ≤ profile w b e.2
    rw [← profile_eq hw b hq, ← hEq]
    exact h (displacement_mem w b hq)
  · rintro ⟨hd,hm⟩ y hy
    have heq : edgeValue w b e = profile w b e.2 := by
      rw [← profile_eq hw b hp, ← hd]
    exact (profiled hw hy).1.trans ((show profile w b y.2 ≤ profile w b e.2 from hm hy.1).trans_eq
      heq.symm)

end Asymptotics.SgedFree
