module

public import Asymptotics.Families.SgedMean
public import Asymptotics.Families.GedWinner
import all Asymptotics.Families.BhattUnique

set_option linter.style.header false

/-! # Uniqueness for the uniform SGED limit with mean held

Moving one arrival beyond both hard anchors leaves the feasible set
unchanged. Along that line every active trial touches the monotone
optimal value. An edge with zero temperature has zero slope, whereas
the slopes from a positive temperature identify both that temperature
and the common displacement. When both temperatures vanish, the
criterion itself identifies the displacement.

## Deviations

This proves uniqueness conditional on attainment. The measurable
supremum on good paths is supplied separately.
-/

@[expose] public section
open Set Real Filter Topology MeasureTheory
namespace Asymptotics.SgedMean
open BhattRace BhattDepth BhattSigns BhattExperiment BhattUnique SmoothingUnique

namespace Unique

variable {w : Path} {b : Bool} {i : ℕ} {u : ℝ} {p : Pt}

private theorem fixed_base (hw : Good w) (b c : Bool) (i : ℕ) (u : ℝ) :
    base false ((line b i).shift w u) c = base false w c := by
  have hn : rank w.1 b i ≠ idx w.1 c 0 := by
    intro e
    have hb : b = c := (idx_sign hw.1 b _).symm.trans
      ((congrArg w.1 e).trans (idx_sign hw.1 c _))
    subst c
    have := (idx_strictMono hw.1 b).injective e
    omega
  change arrival ((line b i).shift w u).2 (idx w.1 c 0) = arrival w.2 _
  rw [BhattUnique.shifted hw, ite_eq_right hn, zero_div, add_zero]
  rfl

private theorem fixed_space (hw : Good w) (b : Bool) (i : ℕ) (u : ℝ) :
    space ((line b i).shift w u) = space w := by
  simp only [space, fixed_base hw]

noncomputable def mark (w : Path) (b : Bool) (i : ℕ) :=
  2 * arrival w.2 (rank w.1 b i)

private theorem mark_diverges (hw : Good w) (b : Bool) :
    Tendsto (mark w b) atTop atTop := by
  apply (tendsto_atTop_add_const_right _ (2 * base false w b)
    (BhattUnique.diverges hw false b)).congr
  intro i
  unfold gap mark
  rw [show w.1 (rank w.1 b i) = b from idx_sign hw.1 _ _]
  ring

private theorem unchanged (hw : Good w) (i : ℕ) (u D t : ℝ) {c : Bool} (hne : b ≠ c) :
    SgedFree.penalty ((line b i).shift w u) c D t = SgedFree.penalty w c D t := by
  have he : GedMoving.term ((line b i).shift w u) c D t = GedMoving.term w c D t := by
    funext j
    unfold GedMoving.term
    rw [BhattUnique.shifted hw]
    change (if w.1 j = c then _ else _) = _
    by_cases e : rank w.1 b i = j
    · subst j
      have hs : w.1 (rank w.1 b i) = b := idx_sign hw.1 _ _
      rw [hs, ite_eq_right hne, ite_eq_right hne]
    rw [ite_eq_right e, zero_div, add_zero]
  simp only [SgedFree.penalty, GedMoving.limit, he]

private theorem moved (hw : Good w) (hy : Good ((line b i).shift w u))
    (z : ℝ) {t : ℝ} (ht : 0 ≤ t) :
    SgedFree.penalty ((line b i).shift w u) b (z + eulerMascheroniConstant*t) t =
      SgedFree.penalty w b (z + eulerMascheroniConstant*t) t -
        GedWinner.loss ((mark w b i - -(2*z)) / (2*t)) +
        GedWinner.loss ((mark w b i + u - -(2*z)) / (2*t)) := by
  rcases ht.eq_or_lt with h | h
  · simp [← h, SgedFree.penalty]
  let D := z + eulerMascheroniConstant*t
  let k := rank w.1 b i
  have he := gain_change 0 k (GedMoving.summable hw b D h)
    (GedMoving.summable hy b D h) (fun j hj ↦ by
      unfold GedMoving.term
      rw [BhattUnique.shifted hw, ite_eq_right (Ne.symm hj), zero_div, add_zero]
      rfl)
  have hs : w.1 k = b := idx_sign hw.1 _ _
  unfold GedMoving.term at he
  rw [BhattUnique.shifted hw, ite_eq_left (show rank w.1 b i = k from rfl), hs,
    show ((line b i).shift w u).1 k = b from hs, ite_eq_left rfl, ite_eq_left rfl] at he
  have h1 : GedWinner.loss ((mark w b i - -(2*z)) / (2*t)) =
      exp (-(arrival w.2 k + D) / t) := by
    unfold GedWinner.loss mark D k
    congr 1
    field_simp
    ring
  have h2 : GedWinner.loss ((mark w b i + u - -(2*z)) / (2*t)) =
      exp (-(arrival w.2 k + u/2 + D) / t) := by
    unfold GedWinner.loss mark D k
    congr 1
    field_simp
    ring
  rw [h1, h2, SgedFree.penalty, SgedFree.penalty, ite_eq_right h.ne', ite_eq_right h.ne']
  change GedMoving.limit _ b D t = GedMoving.limit _ b D t - _ + _
  unfold GedMoving.limit GedMoving.term
  linarith only [he]

private theorem response (hw : Good w) (hy : Good ((line b i).shift w u)) (hp : p ∈ space w) :
    criterion ((line b i).shift w u) p = criterion w p +
      GedWinner.loss ((mark w b i - -(2*p.1)) / (2*side p.2 b)) -
      GedWinner.loss ((mark w b i + u - -(2*p.1)) / (2*side p.2 b)) := by
  unfold criterion
  cases b
  · rw [unchanged (b := false) hw i u _ _ Bool.false_ne_true, moved hw hy _ hp.2.1]
    rw [show side p.2 false = p.2.2 from rfl]
    ring
  · rw [unchanged (b := true) hw i u _ _ (Ne.symm Bool.false_ne_true), moved hw hy _ hp.1]
    rw [show side p.2 true = p.2.1 from rfl]
    ring

private theorem temp_nonneg (hp : p ∈ space w) (b : Bool) : 0 ≤ 2 * side p.2 b := by
  apply mul_nonneg two_pos.le
  cases b
  · exact hp.2.1
  · exact hp.1

noncomputable def slope (w : Path) (p : Pt) (j : Bool × ℕ) :=
  GedWinner.loss ((mark w j.1 j.2 - -(2*p.1)) / (2*side p.2 j.1)) / (2*side p.2 j.1)

private theorem identify_edge (hw : Good w) {q : Pt} (hp : p ∈ space w) (hq : q ∈ space w)
    (he : slope w p = slope w q) (b : Bool) :
    side p.2 b = side q.2 b ∧ (side p.2 b = 0 ∨ p.1 = q.1) := by
  have heq (i : ℕ) :
      GedWinner.loss ((mark w b i - -(2*p.1)) / (2*side p.2 b)) / (2*side p.2 b) =
      GedWinner.loss ((mark w b i - -(2*q.1)) / (2*side q.2 b)) / (2*side q.2 b) :=
    congrFun he (b,i)
  have h₀ := heq 0
  rcases (temp_nonneg hp b).eq_or_lt with h | h <;>
    rcases (temp_nonneg hq b).eq_or_lt with k | k
  · exact ⟨by linarith, Or.inl (by linarith)⟩
  · rw [← h, div_zero] at h₀
    exact False.elim ((div_pos (GedWinner.loss_pos _) k).ne h₀)
  · rw [← k, div_zero] at h₀
    exact False.elim ((div_pos (GedWinner.loss_pos _) h).ne' h₀)
  obtain ⟨hd,ht⟩ := GedWinner.identifies h k (mark w b) (mark_diverges hw b)
    (Eventually.of_forall heq)
  exact ⟨by linarith, Or.inr (by linarith)⟩

private theorem separate (hw : Good w) :
    InjOn (slope w) {p | p ∈ space w ∧ IsMaxOn (criterion w) (space w) p} := by
  rintro p ⟨hp,hpm⟩ q ⟨hq,hqm⟩ he
  have hl : p.2.1 = q.2.1 ∧ (p.2.1 = 0 ∨ p.1 = q.1) := identify_edge hw hp hq he true
  have hr : p.2.2 = q.2.2 ∧ (p.2.2 = 0 ∨ p.1 = q.1) := identify_edge hw hp hq he false
  refine Prod.ext ?_ (Prod.ext hl.1 hr.1)
  rcases hl.2 with h | h
  · rcases hr.2 with k | k
    · have hv : criterion w p = criterion w q := le_antisymm (hqm hp) (hpm hq)
      simp only [criterion, SgedFree.penalty, ← hl.1, ← hr.1, h, k, ↓reduceIte] at hv
      linarith
    exact k
  exact h

variable {V : Path → ℝ} (hopt : ∀ w, Good w → IsLUB (criterion w '' space w) (V w))

include hopt in
private theorem mono (j : Bool × ℕ) (w : Path) (hw : w ∈ (line j.1 j.2).good) :
    MonotoneOn (fun u ↦ V ((line j.1 j.2).shift w u))
      {u | (line j.1 j.2).shift w u ∈ (line j.1 j.2).good} := by
  intro u hu v hv huv
  change Good w at hw
  change Good ((line j.1 j.2).shift w u) at hu
  change Good ((line j.1 j.2).shift w v) at hv
  apply (hopt _ hu).2
  rintro _ ⟨p,hp,rfl⟩
  rw [fixed_space hw] at hp
  apply le_trans _ ((hopt _ hv).1 (mem_image_of_mem _ (by rw [fixed_space hw]; exact hp)))
  rw [response hw hu hp, response hw hv hp]
  exact sub_le_sub le_rfl (GedWinner.kernel.decreasing
    (div_le_div_of_nonneg_right (sub_le_sub (add_le_add le_rfl huv) le_rfl)
      (temp_nonneg hp _)))

include hopt in
private theorem touch (hw : Good w) (hp : p ∈ space w) (hmax : IsMaxOn (criterion w) (space w) p)
    (j : Bool × ℕ) :
    Touch (fun u ↦ V ((line j.1 j.2).shift w u)) (slope w p j) := by
  let L := line j.1 j.2
  have h0 : L.shift w 0 ∈ L.good := by rw [L.zero_shift]; exact hw
  have hg : ∀ᶠ u in 𝓝 0, Good (L.shift w u) := (L.open_fiber w hw).mem_nhds h0
  refine ⟨fun u ↦ criterion (L.shift w u) p, ?_, ?_, ?_⟩
  · change criterion (L.shift w 0) p = V (L.shift w 0)
    rw [L.zero_shift]
    apply le_antisymm ((hopt _ hw).1 (mem_image_of_mem _ hp))
    apply (hopt _ hw).2
    rintro _ ⟨q,hq,rfl⟩
    exact hmax hq
  · filter_upwards [hg] with u hu
    apply (hopt _ hu).1
    exact mem_image_of_mem _ ((fixed_space hw j.1 j.2 u).symm ▸ hp)
  let d := -(2*p.1)
  let a := 2 * side p.2 j.1
  let m := mark w j.1 j.2
  have hz := (((hasDerivAt_id' (0 : ℝ)).const_add m).sub_const d).div_const a
  have hd := ((GedWinner.kernel.derivative ((m + 0 - d)/a)).comp 0 hz).const_sub
    (criterion w p + GedWinner.loss ((m - d)/a))
  rw [add_zero, neg_mul, neg_neg, ← mul_div_assoc, mul_one] at hd
  apply hd.congr_of_eventuallyEq
  filter_upwards [hg] with u hu using response hw hu hp

include hopt in
theorem subsingleton (hm : Measurable V) :
    ∀ᵐ w ∂law, {p | p ∈ space w ∧ IsMaxOn (criterion w) (space w) p}.Subsingleton := by
  apply SmoothingUnique.ae_unique (fun j : Bool × ℕ ↦ line j.1 j.2) hm (mono hopt) _ slope
  · filter_upwards [BhattExperiment.good_ae] with w hw p hp j using touch hopt hw hp.1 hp.2 j
  · filter_upwards [BhattExperiment.good_ae] with w hw using separate hw

end Unique

/-- All maximizers agree simultaneously, including ties across hard and soft edges. -/
theorem ae_unique {V : Path → ℝ} (hm : Measurable V)
    (hopt : ∀ w, Good w → IsLUB (criterion w '' space w) (V w)) :
    ∀ᵐ w ∂law, ∀ x y, x ∈ space w → IsMaxOn (criterion w) (space w) x →
      y ∈ space w → IsMaxOn (criterion w) (space w) y → x = y := by
  filter_upwards [Unique.subsingleton hopt hm] with w hw x y hx hxm hy hym
  exact hw ⟨hx,hxm⟩ ⟨hy,hym⟩

end Asymptotics.SgedMean
