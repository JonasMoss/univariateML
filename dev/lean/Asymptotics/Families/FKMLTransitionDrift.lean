module

public import Asymptotics.Families.FKMLTransitionCritical
import all Asymptotics.Families.FKMLMixedDrift
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Two endpoint poles for fixed FKML shapes

Issue #142. Subtract both inverse gaps before comparing fitted and true
scores. Each half of the quantile interval has only one singular pole.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLMixed
namespace Asymptotics.FKMLTransition

abbrev Range := Ico (1/2:ℝ) 1
variable {t r p u e : ℝ}

theorem pos (ht : t ∈ Range) : 0 < t := by linarith [ht.1]
theorem dom (ht : t ∈ Range) : t ∈ Icc (-1:ℝ) 1 := ⟨by linarith [ht.1],ht.2.le⟩
theorem rev (hp : p ∈ Ioo (0:ℝ) 1) : 1-p ∈ Ioo (0:ℝ) 1 :=
  ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩

theorem mirror (ht : t ∈ Range) (hr : r ∈ Range) (p : ℝ) :
    gap r t (1-p) = 1 + r/t - r/t * gap t r p := by
  have ht0 := pos ht
  have hr0 := pos hr
  rw [gap_reflect (p := p) ht0 hr0 (d := gap t r p) (L := 1+t/r)
    (by positivity) (by field_simp)]
  field_simp
  ring

def rest (t r p : ℝ) :=
  FKMLFractionalDensity.score t r p - basePole t r p + r/t * basePole r t (1-p)

theorem mirror_score (ht : t ∈ Range) (hr : r ∈ Range) (p : ℝ) :
    FKMLFractionalDensity.score t r p = -(r/t) * FKMLFractionalDensity.score r t (1-p) := by
  have ht0 := pos ht
  have hr0 := pos hr
  rw [shift_eq,shift_eq]
  simp only [FKMLRegular.locationScore,sub_sub_cancel]
  field_simp
  ring

private theorem mirror_rest (ht : t ∈ Range) (hr : r ∈ Range) (p : ℝ) :
    rest t r p = -(r/t) * rest r t (1-p) := by
  have ht0 := pos ht
  have hr0 := pos hr
  unfold rest
  rw [mirror_score ht hr,sub_sub_cancel]
  field_simp
  ring

private theorem near (ht : t ∈ Range) (hr : r ∈ Range) (he : 0 < e) :
    ∃ C > (0:ℝ), ∀ p ∈ Ioo (0:ℝ) 1, ∀ u ∈ Ioo (0:ℝ) 1, p ≤ u → u ≤ 1/2 →
      |rest t r u - rest t r p| ≤ C * (gap t r u - gap t r p) +
        e * (basePole t r p - basePole t r u) := by
  obtain ⟨C,hC,h⟩ := envelope ht (dom hr) he
  have ht0 := pos ht
  have hr0 := pos hr
  have hC' : 0 < C := by linarith
  refine ⟨C + 4*(r/t)^2, by positivity, fun p hp u hu hpu hu' ↦ ?_⟩
  have hg := (gap_strictMonoOn ht0 r).monotoneOn hp hu hpu
  have hb := sub_pos.mpr (exponent_closed ht).1
  have hp0 := (gap_inside ht0 hr0 hp).1
  have hA : basePole t r u ≤ basePole t r p := by
    unfold basePole poleTerm
    simp only [add_zero]
    exact mul_le_mul_of_nonneg_left (sub_le_sub (inv_anti₀ hp0 hg) le_rfl) hb.le
  let q : Chart := ((0,1),t,r)
  have hs (a : ℝ) (ha : a = 1 ∨ a = -1) :=
    step (q := q) ht (dom hr) hp hu hpu hC'.le he (a := a) (by
      intro v hv
      have hh := abs_le.mp (h v ⟨hp.1.trans_le hv.1,hv.2.trans_lt hu.2⟩ (hv.2.trans hu'))
      dsimp [q]
      rcases ha with rfl|rfl <;> linarith)
  have hs' : |regularPart q u - regularPart q p| ≤ C * (gap t r u-gap t r p) +
      e * (basePole t r p-basePole t r u) := by
    have h1 := hs 1 (.inl rfl)
    have h2 := hs (-1) (.inr rfl)
    rw [abs_of_nonneg (sub_nonneg.mpr hg), abs_of_nonpos (sub_nonpos.mpr hA)] at h1 h2
    rw [abs_le]
    constructor <;> linarith
  have lower (x : ℝ) (hx : x ∈ Ioo (0:ℝ) 1) (hx' : x ≤ 1/2) :
      1/2 ≤ gap r t (1-x) :=
    (show 1/2 ≤ 1-x by linarith).trans
      ((self_le_rpow_of_le_one (rev hx).1.le (rev hx).2.le hr.2.le).trans
       (power_le_gap hr0 (dom ht) ⟨(rev hx).1.le,(rev hx).2⟩))
  have h1 := lower p hp (hpu.trans hu')
  have h2 := lower u hu hu'
  have h3 := (gap_strictMonoOn hr0 t).monotoneOn (rev hu) (rev hp) (sub_le_sub_left hpu 1)
  have h4 : 0 < gap r t (1-u) := by linarith
  have h5 : 0 ≤ basePole r t (1-u) - basePole r t (1-p) ∧
      basePole r t (1-u) - basePole r t (1-p) ≤ 4 * (r/t) * (gap t r u-gap t r p) := by
    unfold basePole poleTerm
    rw [add_zero,add_zero,← mul_sub,sub_sub_sub_cancel_right]
    have hx := sub_nonneg.mpr (inv_anti₀ h4 h3)
    refine ⟨mul_nonneg (sub_pos.mpr (exponent_closed hr).1).le hx, ?_⟩
    apply (mul_le_of_le_one_left hx (by linarith [(exponent_closed hr).2] : 1/r-1 ≤ 1)).trans
    have hh : r/t * (gap t r u-gap t r p) = gap r t (1-p)-gap r t (1-u) := by
      rw [mirror ht hr,mirror ht hr]; ring
    rw [mul_assoc, hh, inv_sub_inv h4.ne' (h4.trans_le h3).ne', div_le_iff₀ (by positivity)]
    nlinarith [mul_le_mul_of_nonneg_left (show 1 ≤ 4 * gap r t (1-u)*gap r t (1-p) by
      nlinarith) (sub_nonneg.mpr h3)]
  rw [show rest t r u-rest t r p = regularPart q u-regularPart q p +
      r/t*(basePole r t (1-u)-basePole r t (1-p)) by
    simp only [rest,regularPart,q,basePole,poleTerm,add_zero]; ring]
  apply (abs_add_le _ _).trans
  rw [abs_of_nonneg (mul_nonneg (by positivity) h5.1)]
  linarith [mul_le_mul_of_nonneg_left h5.2 (div_pos hr0 ht0).le]

theorem increment (ht : t ∈ Range) (hr : r ∈ Range) (he : 0 < e) :
    ∃ C > (0:ℝ), ∀ p ∈ Ioo (0:ℝ) 1, ∀ u ∈ Ioo (0:ℝ) 1,
      |rest t r u - rest t r p| ≤ C * |gap t r u - gap t r p| +
        e * (|basePole t r u - basePole t r p| +
          r/t * |basePole r t (1-u) - basePole r t (1-p)|) := by
  obtain ⟨A,hA,ha⟩ := near ht hr he
  obtain ⟨B,hB,hb⟩ := near hr ht he
  have ht0 := pos ht
  have hr0 := pos hr
  let C := A + (r/t)^2 * B
  have hc : 0 < C := by unfold C; positivity
  let F := fun p ↦ C * gap t r p + e * (r/t * basePole r t (1-p)-basePole t r p)
  have hmon {a b x : ℝ} (ha : a ∈ Range) (hb : b ∈ Range)
      {y : ℝ} (hx : x ∈ Ioo (0:ℝ) 1) (hy : y ∈ Ioo (0:ℝ) 1) (h : x ≤ y) :
      basePole a b y ≤ basePole a b x := by
    unfold basePole poleTerm
    simp only [add_zero]
    exact mul_le_mul_of_nonneg_left (sub_le_sub (inv_anti₀ (gap_inside (pos ha) (pos hb) hx).1
      ((gap_strictMonoOn (pos ha) b).monotoneOn hx hy h)) le_rfl) (sub_pos.mpr (exponent_closed ha).1).le
  have left (p : ℝ) (hp : p ∈ Ioo (0:ℝ) 1) (u : ℝ) (hu : u ∈ Ioo (0:ℝ) 1)
      (h : p ≤ u) (hl : u ≤ 1/2) : |rest t r u-rest t r p| ≤ F u-F p := by
    apply (ha p hp u hu h hl).trans
    unfold F C
    linarith only [mul_nonneg (by positivity : 0 ≤ (r/t)^2*B)
      (sub_nonneg.mpr ((gap_strictMonoOn ht0 r).monotoneOn hp hu h)),
      mul_nonneg (by positivity : 0 ≤ e*(r/t))
        (sub_nonneg.mpr (hmon hr ht (rev hu) (rev hp) (sub_le_sub_left h 1)))]
  have right (p : ℝ) (hp : p ∈ Ioo (0:ℝ) 1) (u : ℝ) (hu : u ∈ Ioo (0:ℝ) 1)
      (h : p ≤ u) (hl : 1/2 ≤ p) : |rest t r u-rest t r p| ≤ F u-F p := by
    rw [mirror_rest ht hr u,mirror_rest ht hr p,← mul_sub,abs_mul,abs_neg,
      abs_of_pos (div_pos hr0 ht0),abs_sub_comm]
    apply (mul_le_mul_of_nonneg_left
      (hb _ (rev hu) _ (rev hp) (sub_le_sub_left h 1) (by linarith)) (div_pos hr0 ht0).le).trans
    rw [mirror ht hr,mirror ht hr]
    unfold F C
    linarith only [mul_nonneg hA.le (sub_nonneg.mpr ((gap_strictMonoOn ht0 r).monotoneOn hp hu h)),
      mul_nonneg he.le (sub_nonneg.mpr (hmon ht hr hp hu h))]
  have ordered (p : ℝ) (hp : p ∈ Ioo (0:ℝ) 1) (u : ℝ) (hu : u ∈ Ioo (0:ℝ) 1)
      (h : p ≤ u) : |rest t r u-rest t r p| ≤ F u-F p := by
    rcases le_total u (1/2) with hl|hl
    · exact left p hp u hu h hl
    rcases le_total (1/2) p with hr'|hr'
    · exact right p hp u hu h hr'
    have hm : (1/2:ℝ) ∈ Ioo (0:ℝ) 1 := by constructor <;> norm_num
    exact (abs_sub_le _ (rest t r (1/2)) _).trans (by
      linarith only [left p hp _ hm hr' le_rfl,right _ hm u hu hl le_rfl])
  refine ⟨C,hc,fun p hp u hu ↦ ?_⟩
  wlog h : p ≤ u generalizing p u
  · rw [abs_sub_comm,abs_sub_comm (gap _ _ _), abs_sub_comm (basePole t _ _),
      abs_sub_comm (basePole r _ _)]
    exact this u hu p hp (le_of_not_ge h)
  apply (ordered p hp u hu h).trans
  rw [abs_of_nonneg (sub_nonneg.mpr ((gap_strictMonoOn ht0 r).monotoneOn hp hu h)),
    abs_of_nonpos (sub_nonpos.mpr (hmon ht hr hp hu h)),
    abs_of_nonneg (sub_nonneg.mpr (hmon hr ht (rev hu) (rev hp) (sub_le_sub_left h 1)))]
  unfold F
  exact le_of_eq (by ring)

end Asymptotics.FKMLTransition
