module

public import Asymptotics.Families.FKMLPivotNet
public import Asymptotics.Families.FKMLPivotInfo
import all Asymptotics.Families.FKMLRegularLikelihood
import all Asymptotics.Families.FKMLShiftLeft
import all Asymptotics.Families.FKMLStretchLeft
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Inverse probability along a fixed-endpoint path

## Deviations
Issue #114. The slow shape is fixed. The variation holds either scale
or location fixed and keeps the observed point in the interior.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {a t r m p u : ℝ}

private theorem pivot_speed (k : Bool) (ha : 0 < a) (hu : u ∈ Ioo (0 : ℝ) 1) (r : ℝ) :
    speed a r u (pivotAxis k a) * displacement a r u = u * pivotSpeed k a r u := by
  have hu₀ := hu.1
  have hu₁ := sub_pos.mpr hu.2
  have hg : gap a r u = 1 + a * quantile a r u := (true_gap ha r u).symm
  have hden : u ^ (a - 1) + (1 - u) ^ (r - 1) =
      u ^ a / u * (1 + u ^ (1 - a) * (1 - u) ^ (r - 1)) := by
    rw [rpow_sub hu₀, rpow_sub hu₀, rpow_one]
    field_simp
  cases k <;>
    simp [speed, pivotAxis, locAxis, scaleAxisSS, fastAxisBoth, displacement,
      fast_velocity ha hu, pivotSpeed, hden, hg] <;> field_simp <;> ring

private theorem relative_deriv (k : Bool) (ha : 0 < a) :
    HasDerivAt (fun z : ℝ ↦ pivotStep k a 0 (z - a)) (pivotAxis k a) a := by
  have h := (hasDerivAt_id' a).sub_const a
  cases k
  · simp only [pivotStep, pivotAxis, Bool.false_eq_true, ↓reduceIte, neg_zero, zero_div,
      zero_add, add_sub_cancel]
    have h₁ := (hasDerivAt_const a (1 : ℝ)).div (hasDerivAt_id' a) ha.ne'
    convert ((h₁.sub_const (1/a)).smul_const locAxis).add (h.smul_const fastAxisBoth) using 1
    simp [div_eq_mul_inv]
  simp only [pivotStep, pivotAxis, ↓reduceIte, add_zero, log_one, zero_add]
  convert ((((h.div_const a).const_add 1).log (by simp)).smul_const scaleAxisSS).add
    (h.smul_const fastAxisBoth) using 1
  simp

def pivotChart (k : Bool) (q : Chart) (m a : ℝ) :=
  move q (pivotStep k q.2.1 m (a - q.2.1))

theorem pivot_chart (k : Bool) (ht : 0 < q.2.1) (hm : 0 < 1 + m) (ha : 0 < a) :
    pivotChart k q m a =
      ((if k then q.1.1 else q.1.1 + q.1.2 * (-m / q.2.1 + (1 / a - 1 / q.2.1)),
        if k then q.1.2 * ((1 + m) * (a / q.2.1)) else q.1.2), a, q.2.2) := by
  have e : 1 + (a - q.2.1) / q.2.1 = a / q.2.1 := by field_simp; ring
  rw [pivotChart, pivotStep_move k q hm (by rw [e]; positivity), e, add_sub_cancel]

theorem pivot_physical (k : Bool) (ht : 0 < q.2.1) (hm : 0 < 1 + m) (ha : 0 < a)
    (he : gap a q.2.2 u = (if k then 1 else a / q.2.1) *
      pivotGap k (gap q.2.1 q.2.2 p) m) :
    physical (pivotChart k q m a) u = physical q p := by
  have hx : 0 < (pivotChart k q m a).2.1 := by rwa [pivot_chart k ht hm ha]
  rw [gap_physical hx, gap_physical ht, pivot_chart k ht hm ha, lower, lower, unit, unit]
  cases k <;> simp only [pivotGap, Bool.false_eq_true, ↓reduceIte] at he ⊢ <;>
    rw [he] <;> field_simp <;> ring

private theorem pivot_relative (k : Bool) (ht : 0 < q.2.1) (hm : 0 < 1 + m) (ha : 0 < a)
    {z : ℝ} (hz : 0 < z) :
    move (pivotChart k q m a) (pivotStep k a 0 (z - a)) = pivotChart k q m z := by
  have he : (pivotChart k q m a).2.1 = a := by rw [pivot_chart k ht hm ha]
  have h : pivotChart k (pivotChart k q m a) 0 z = pivotChart k q m z := by
    rw [pivot_chart k (he.symm ▸ ha) (by norm_num) hz, pivot_chart k ht hm ha,
      pivot_chart k ht hm hz]
    cases k <;> simp only [Bool.false_eq_true, ↓reduceIte, Prod.mk.injEq, true_and, and_true,
      one_mul, add_zero, neg_zero, zero_div, zero_add]
    all_goals field_simp
    ring
  rwa [pivotChart, he] at h

private theorem choose_prob {z : Chart} (hz : z ∈ domain) {x : ℝ}
    (hu : u ∈ Ioo (0 : ℝ) 1) (he : physical z u = x) : fittedProb z x = u := by
  have h : ∃ v ∈ Ioo (0 : ℝ) 1, physical z v = x := ⟨_, hu, he⟩
  rw [fittedProb, dite_eq_left h]
  exact (physical_strictMono hz).injOn h.choose_spec.1 hu (h.choose_spec.2.trans he.symm)

theorem pivot_mem (k : Bool) (hq : q ∈ domain) (ht : 0 < q.2.1) (hm : 0 < 1 + m)
    (ha : a ∈ Ioo (0 : ℝ) 1) : pivotChart k q m a ∈ domain := by
  rw [pivot_chart k ht hm ha.1]
  refine ⟨?_, ⟨by linarith [ha.1], ha.2.le⟩, hq.2.2⟩
  have := hq.1
  have := ha.1
  cases k <;> simp only [Bool.false_eq_true, ↓reduceIte] <;> positivity

private theorem pivot_derivs (k : Bool) (hq : q ∈ domain) (ht : 0 < q.2.1) (hm : 0 < 1 + m)
    (ha : a ∈ Ioo (0 : ℝ) 1) (hu : u ∈ Ioo (0 : ℝ) 1)
    (he : physical (pivotChart k q m a) u = physical q p) :
    HasDerivAt (fun z ↦ fittedProb (pivotChart k q m z) (physical q p))
      (u * pivotSpeed k a q.2.2 u) a ∧
    HasDerivAt (fun z ↦ logAt q p (pivotStep k q.2.1 m (z - q.2.1)))
      (pivotScore k a q.2.2 u) a := by
  let y := pivotChart k q m a
  let h := fun z ↦ pivotStep k a 0 (z - a)
  let v := pivotAxis k a
  have hy : y ∈ domain := pivot_mem k hq ht hm ha
  have hya : y.2 = (a,q.2.2) := by unfold y; rw [pivot_chart k ht hm ha.1]
  have hd : HasDerivAt h v a := relative_deriv k ha.1
  have hz : h a = 0 := by simp [h, pivotStep]
  have heq (z : ℝ) (hz : 0 < z) : move y (h z) = pivotChart k q m z :=
    pivot_relative k ht hm ha.1 hz
  constructor
  · obtain ⟨G,hg,h₀,hG⟩ := local_inverse hy.1 hu
    have hl : HasDerivAt (fun z : ℝ ↦ z • v) v 0 := by
      simpa using (hasDerivAt_id (0 : ℝ)).smul_const v
    have hv := (hg.differentiableAt.hasFDerivAt.comp_hasDerivAt_of_eq 0 hl
      (by simp)).unique (inverse_speed hy.1 hu hg h₀ (hG.mono fun _ hz ↦ hz.2) v)
    rw [hya] at hv
    have hd' := hg.differentiableAt.hasFDerivAt.comp_hasDerivAt_of_eq a hd hz.symm
    rw [hv, show speed a q.2.2 u v * displacement a q.2.2 u =
      u * pivotSpeed k a q.2.2 u from pivot_speed k ha.1 hu _] at hd'
    apply hd'.congr_of_eventuallyEq
    have ht' := hd.continuousAt.tendsto
    rw [hz] at ht'
    filter_upwards [ht'.eventually hG, Ioo_mem_nhds ha.1 ha.2] with z hgz haz
    apply choose_prob (pivot_mem k hq ht hm haz) hgz.1
    rw [← heq z haz.1, hgz.2, he]
  have hd' := (logAt_analytic hy.1 hu).differentiableAt.hasFDerivAt.comp_hasDerivAt_of_eq
    a hd hz.symm
  rw [logAt_fderiv hy.1 hu, hya, show ⟪scoreVector a q.2.2 u, v⟫ = pivotScore k a q.2.2 u
    from pivot_inner k ha.1 _ _] at hd'
  apply hd'.congr_of_eventuallyEq
  filter_upwards [lt_mem_nhds ha.1] with z hz'
  change log (density (physical q p) (pivotChart k q m z)) =
    log (density (physical y u) (move y (h z)))
  rw [heq z hz', he]

private theorem path_radius_closed (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) {e : ℝ} (he : e ∈ Ioo (0 : ℝ) 1) :
    ∃ d ∈ Ioc (0 : ℝ) e, d ≤ 1 / 2 ∧ ∀ p ∈ Ioo (0 : ℝ) d,
      2 * (gap t r p + d) < min e (1 / 2) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr' : r ∈ Icc (-1 : ℝ) 1 := ⟨hr.1, by linarith [hr.2]⟩
  let M := min e (1 / 2) / 4
  have hM : 0 < M := div_pos (lt_min he.1 (by norm_num)) (by norm_num)
  have hl : Tendsto (fun p : ℝ ↦ p ^ t + t * (2 * p)) (𝓝 0) (𝓝 0) := by
    have h : Continuous (fun p : ℝ ↦ p ^ t + t * (2 * p)) :=
      (continuous_rpow_const ht0.le).add (continuous_const.mul (continuous_const.mul continuous_id))
    simpa [zero_rpow ht0.ne'] using h.tendsto 0
  obtain ⟨δ, hδ, h⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp
    (eventually_nhdsWithin_of_eventually_nhds (hl.eventually_lt_const hM))
  let d := min e (min δ M)
  have hd : d ≤ M := (min_le_right _ _).trans (min_le_right _ _)
  refine ⟨d, ⟨lt_min he.1 (lt_min hδ hM), min_le_left _ _⟩, ?_, ?_⟩
  · apply hd.trans
    unfold M
    linarith [min_le_right e (1 / 2 : ℝ)]
  intro p hp
  have hpδ := hp.2.trans_le ((min_le_right e _).trans (min_le_left δ M))
  have hpM := hp.2.trans_le hd
  have hp2 : p ≤ 1 / 2 := by
    unfold M at hpM
    linarith [min_le_right e (1 / 2 : ℝ)]
  have hgap := (gap_le_power_add ht0 hr' ⟨hp.1.le, hp2⟩).trans_lt
    (h (show p ∈ Ioo 0 δ from ⟨hp.1, hpδ⟩))
  unfold M at hgap hd
  linarith only [hgap, hd]

private theorem path_radius (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) {e : ℝ} (he : e ∈ Ioo (0 : ℝ) 1) :
    ∃ d ∈ Ioc (0 : ℝ) e, d ≤ 1 / 2 ∧ ∀ p ∈ Ioo (0 : ℝ) d,
      2 * (gap t r p + d) < min e (1 / 2) :=
  path_radius_closed ⟨ht.1.le, ht.2⟩ hr he

theorem pivot_path (k : Bool) (hq : q ∈ domain) (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (e : ℝ) (he : e ∈ Ioo (0 : ℝ) 1) :
    ∃ d > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) d, ∀ b : ℝ, |b| ≤ d → 0 < gap q.2.1 q.2.2 p + b →
      ∃ v : ℝ → ℝ, ∀ a : ℝ, |a - q.2.1| ≤ d → v a ∈ Ioo (0 : ℝ) e ∧
        gap a q.2.2 (v a) = (if k then 1 else a / q.2.1) * pivotGap k (gap q.2.1 q.2.2 p) b ∧
        HasDerivAt v (v a * pivotSpeed k a q.2.2 (v a)) a ∧
        HasDerivAt (fun z ↦ logAt q p (pivotStep k q.2.1 b (z - q.2.1)))
          (pivotScore k a q.2.2 (v a)) a := by
  obtain ⟨d, hd, hd', hsmall⟩ := path_radius ht hr he
  refine ⟨min d ((1 - q.2.1) / 2), lt_min hd.1 (by linarith [ht.2]), ?_⟩
  intro p hp b hb hg
  refine ⟨fun z ↦ fittedProb (pivotChart k q b z) (physical q p), ?_⟩
  intro a ha
  have ht₀ : 0 < q.2.1 := by linarith [ht.1]
  have ha' : a ∈ Ioo (0 : ℝ) 1 := by
    obtain ⟨h,h'⟩ := le_min_iff.mp ha
    constructor <;> linarith [ht.1, ht.2, abs_le.mp h, abs_le.mp h']
  have hb' := (le_min_iff.mp hb).1
  have hb₀ : 0 < 1 + b := by linarith [(abs_le.mp hb').1]
  let G := gap q.2.1 q.2.2 p
  have h₀ : 0 < (if k then 1 else a / q.2.1) * pivotGap k G b := by
    have := ha'.1
    cases k <;> simp only [pivotGap, Bool.false_eq_true, ↓reduceIte, G] <;> positivity
  have h₁ : (if k then 1 else a / q.2.1) * pivotGap k G b < gap a q.2.2 e := by
    have h₁ := hsmall p ⟨hp.1, (lt_min_iff.mp hp.2).1⟩
    have hb₁ : b ≤ d := (le_abs_self b).trans hb'
    have h₂ : e ≤ gap a q.2.2 e := by
      apply le_trans _ (power_le_gap ha'.1 hq.2.2 ⟨he.1.le, he.2⟩)
      simpa using rpow_le_rpow_of_exponent_ge he.1 he.2.le ha'.2.le
    have hg' : 0 < G + b := hg
    refine lt_of_le_of_lt ?_ ((lt_min_iff.mp h₁).1.trans_le h₂)
    cases k
    · have h₃ : a / q.2.1 ≤ 2 := (div_le_iff₀ ht₀).mpr (by linarith [ht.1, ha'.2])
      exact (mul_le_mul_of_nonneg_right h₃ hg'.le).trans (by unfold G; linarith)
    simp only [pivotGap, ↓reduceIte, one_mul, div_le_iff₀ hb₀]
    have h₃ : 1 / 2 ≤ 1 + b := by linarith [(abs_le.mp hb').1]
    unfold G at *
    linarith only [hb₁, mul_le_mul_of_nonneg_left h₃ hg'.le, mul_le_mul_of_nonneg_right hb₁ hb₀.le]
  obtain ⟨u,hu,hu'⟩ := shifted_exists ha'.1 q.2.2 he h₀ h₁
  have hu₁ : u ∈ Ioo (0 : ℝ) 1 := ⟨hu.1, hu.2.trans he.2⟩
  have hp' := pivot_physical k ht₀ hb₀ ha'.1 hu'
  dsimp only
  rw [choose_prob (pivot_mem k hq ht₀ hb₀ ha') hu₁ hp']
  exact ⟨hu, hu', pivot_derivs k hq ht₀ hb₀ ha' hu₁ hp'⟩

end Asymptotics.FKMLMixed
