module

public import Asymptotics.Families.NIGCauchyKernel
import Mathlib.Tactic

set_option linter.style.header false

/-! # The NIG Cauchy limit equation

Strict increase and continuity of the radial score suffice for solving
the shape equation. The score eventually exceeds any fixed threshold
because every finite subset of the absolute points can be activated
simultaneously. Summing the strict supporting line inequalities then
certifies global optimality without interchanging derivatives and sums.

## Deviations

This argument uses deterministic positive point sizes whose sum diverges
but whose powers of order three halves sum to a finite number.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.NIGCauchy

structure Sizes (w : ℕ → ℝ) : Prop where
  pos : ∀ i, 0 < w i
  small : Summable (fun i ↦ w i * √(w i))
  large : ¬ Summable w

noncomputable def score (w : ℕ → ℝ) (t : ℝ) := ∑' i, w i * g (t * w i)
noncomputable def penalty (w : ℕ → ℝ) (t : ℝ) := ∑' i, cost (t * w i)

variable {w : ℕ → ℝ} {t u H : ℝ}

theorem score_summable (hw : Sizes w) (ht : 0 ≤ t) :
    Summable (fun i ↦ w i * g (t * w i)) := by
  refine Summable.of_nonneg_of_le (fun i ↦ mul_nonneg (hw.pos i).le
    (g_nonneg (mul_nonneg ht (hw.pos i).le))) (fun i ↦ ?_) (hw.small.mul_left (√π * √t))
  have h := mul_le_mul_of_nonneg_left (g_bound (mul_nonneg ht (hw.pos i).le)) (hw.pos i).le
  rw [sqrt_mul ht] at h
  linarith only [h]

theorem penalty_summable (hw : Sizes w) (ht : 0 ≤ t) :
    Summable (fun i ↦ cost (t * w i)) := by
  refine Summable.of_nonneg_of_le (fun i ↦ (cost_bound (mul_nonneg ht (hw.pos i).le)).1)
    (fun i ↦ ?_) ((score_summable hw ht).mul_left t)
  linarith only [(cost_bound (mul_nonneg ht (hw.pos i).le)).2]

theorem score_zero (w : ℕ → ℝ) : score w 0 = 0 := by simp [score,g_zero]

theorem score_strict (hw : Sizes w) : StrictMonoOn (score w) (Ici 0) := by
  intro t ht u hu htu
  have h (i) : w i * g (t * w i) < w i * g (u * w i) :=
    mul_lt_mul_of_pos_left (g_strict (mul_nonneg ht (hw.pos i).le)
      (mul_nonneg hu (hw.pos i).le) (mul_lt_mul_of_pos_right htu (hw.pos i))) (hw.pos i)
  exact (score_summable hw ht).tsum_lt_tsum (fun i ↦ (h i).le) (h 0) (score_summable hw hu)

theorem score_continuous (hw : Sizes w) (ht : 0 ≤ t) : ContinuousOn (score w) (Icc 0 t) := by
  apply continuousOn_tsum (f := fun i u ↦ w i * g (u * w i)) _ (score_summable hw ht)
  · intro i u hu
    rw [Real.norm_eq_abs,abs_of_nonneg (mul_nonneg (hw.pos i).le
      (g_nonneg (mul_nonneg hu.1 (hw.pos i).le)))]
    exact mul_le_mul_of_nonneg_left (g_strict.monotoneOn
      (mul_nonneg hu.1 (hw.pos i).le) (mul_nonneg ht (hw.pos i).le)
      (mul_le_mul_of_nonneg_right hu.2 (hw.pos i).le)) (hw.pos i).le
  · intro i
    exact continuousOn_const.mul (g_continuous.comp (continuousOn_id.mul continuousOn_const)
      (fun _ h ↦ mul_nonneg h.1 (hw.pos i).le))

theorem score_unbounded (hw : Sizes w) (H : ℝ) : ∃ t ≥ 0, H < score w t := by
  by_contra! h
  apply hw.large
  have h1 := g_pos zero_lt_one
  apply summable_of_sum_le (c := H / g 1) (fun i ↦ (hw.pos i).le)
  intro s
  let t := ∑ i ∈ s, (w i)⁻¹
  have ht : 0 ≤ t := Finset.sum_nonneg fun i _ ↦ (inv_pos.mpr (hw.pos i)).le
  rw [le_div_iff₀ h1,Finset.sum_mul]
  refine le_trans ?_ (h t ht)
  refine le_trans ?_ ((score_summable hw ht).sum_le_tsum s
    (fun i _ ↦ mul_nonneg (hw.pos i).le (g_nonneg (mul_nonneg ht (hw.pos i).le))))
  apply Finset.sum_le_sum
  intro i hi
  have hti : (w i)⁻¹ ≤ t := Finset.single_le_sum (f := fun j ↦ (w j)⁻¹)
    (fun j _ ↦ (inv_pos.mpr (hw.pos j)).le) hi
  have hh : 1 ≤ t * w i := by rwa [← inv_le_iff_one_le_mul₀ (hw.pos i)]
  exact mul_le_mul_of_nonneg_left
    (g_strict.monotoneOn zero_le_one (zero_le_one.trans hh) hh) (hw.pos i).le

theorem unique_root (hw : Sizes w) (hH : 0 < H) : ∃! t, 0 < t ∧ score w t = H := by
  obtain ⟨k,hk,hk'⟩ := score_unbounded hw H
  obtain ⟨t,ht,he⟩ := intermediate_value_Icc hk (score_continuous hw hk)
    (show H ∈ Icc (score w 0) (score w k) from ⟨(score_zero w).trans_le hH.le,hk'.le⟩)
  have hp : 0 < t := ht.1.lt_of_ne (fun h ↦ hH.ne ((score_zero w).symm.trans
    ((congrArg (score w) h).trans he)))
  exact ⟨t,⟨hp,he⟩,fun _ h ↦ (score_strict hw).injOn h.1.le hp.le (h.2.trans he.symm)⟩

theorem radial_strict (hw : Sizes w) (ht : 0 < t) (he : score w t = H)
    (hu : 0 ≤ u) (hne : u ≠ t) :
    u * H - penalty w u < t * H - penalty w t := by
  have h (i) : cost (t * w i) + w i * g (t * w i) * (u-t) < cost (u * w i) := by
    have hp := hw.pos i
    linarith only [tangent (mul_pos ht hp).le (mul_nonneg hu hp.le)
      (fun heq ↦ hne (mul_right_cancel₀ hp.ne' heq.symm))]
  have hs := score_summable hw ht.le
  have hc := penalty_summable hw ht.le
  have hh := (hc.add (hs.mul_right (u-t))).tsum_lt_tsum (fun i ↦ (h i).le)
    (h 0) (penalty_summable hw hu)
  rw [Summable.tsum_add hc (hs.mul_right (u-t)),tsum_mul_right] at hh
  unfold score at he
  unfold penalty
  rw [he] at hh
  linarith only [hh]

theorem improvement (hw : Sizes w) (ht : 0 < t) (he : score w t = H) :
    0 < t * H - penalty w t := by
  simpa [penalty,cost_zero] using radial_strict hw ht he le_rfl ht.ne

end Asymptotics.NIGCauchy
