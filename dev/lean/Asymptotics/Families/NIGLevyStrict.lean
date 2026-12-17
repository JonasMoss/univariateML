module

public import Asymptotics.Families.NIGLevyEvents
public import Asymptotics.Families.NIGLevyBase
import Mathlib.Tactic

set_option linter.style.header false

/-! # Exclusion of an ordinary winner by its zero-noise competitor

The strict zero-rate comparison survives optimization over the rate.
The resulting inverse Gaussian trial is approachable by ordinary trials
with exactly the same threshold, including for a held location.

## Deviations

The tilt is nonnegative and the threshold lies below every observation.
The comparison is deterministic in the oriented sample.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
open UnivariateML.NIG2Escape UnivariateML.NIGFaces
namespace Asymptotics.NIGLevySelect
open NIGContinuationIGLaw NIGLevyExpansion NIGLevyProfile NIGSecondIGTrace
open NIGDistinctEscape NIGIGCompetitor

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem strict {h : ℝ} (s : IIDSample P (law h 0)) {n : ℕ} (hn : 0 < n) {ω : Ω}
    {p : Param} {held : Bool} (hp : RawFinite held 0 (data s n ω) p) (hb : 0 ≤ p.2.1)
    (hx : ∀ i : Fin n, p.2.2.2 < data s n ω i)
    (hc : ll s n ω (shift h (chart p)) < ll s n ω (setNoise (shift h (chart p)) 0)) :
    False := by
  let H := (chart p).1
  let r := (chart p).2.2.2
  let t := (chart p).2.1
  let x := fun i ↦ data s n ω i - p.2.2.2
  have hy (i) : 0 < x i := sub_pos.mpr (hx i)
  have ha : 0 < p.1 := (abs_nonneg _).trans_lt hp.1.1.2
  have hh : 0 < H := mul_pos ha (sq_pos_of_pos hp.1.1.1)
  have hr : 0 < r := inv_pos.mpr ha
  have ht : t ∈ domain r := by
    refine ⟨(sub_pos.mpr hp.1.1.2).le, ?_⟩
    change p.1⁻¹ * (p.1 - |p.2.1|) ≤ 1
    rw [← div_eq_inv_mul, div_le_iff₀ ha, one_mul]
    exact sub_le_self _ (abs_nonneg _)
  have he (d : ℝ) : logLik x H d 0 = ll s n ω (setNoise (shift h (chart p)) d) := by
    change _ = ∑ i ∈ Finset.range n, logOne (h + (H-h)) d 0 (s.obs i ω - p.2.2.2)
    rw [add_sub_cancel]
    exact Fin.sum_univ_eq_sum_range (fun i ↦ logOne H d 0 (s.obs i ω - p.2.2.2)) n
  have hc' : logLik x H r 0 ≤ logLik x H 0 0 := by
    rw [he, he]
    exact hc.le
  have hs := exclude_noise hn x hy hh hr ht hc'
  have hm : logLik x H r t = finLogLikelihood nigLog (data s n ω) p :=
    Finset.sum_congr rfl fun i _ ↦ logModel_chart hp.1.1 hb (data s n ω i)
  rw [hm] at hs
  let T := rate H 0 (average x)
  have hw : 0 < average x :=
    div_pos (Finset.sum_pos (fun i _ ↦ hy i)
      (Finset.univ_nonempty_iff.mpr (Fin.pos_iff_nonempty.mp hn))) (by positivity)
  have hT : 0 < T := (interior hh le_rfl hw).1
  let q (a : ℝ) : Param := (a, a - T, sqrt (H/a), p.2.2.2)
  have hl : Tendsto (fun a ↦ finLogLikelihood nigLog (data s n ω) (q a)) atTop
      (𝓝 (logLik x H 0 T)) := by
    apply tendsto_finsetSum
    intro i _
    have hz := (NIGContinuationIGIdentify.side_pos_iff (t := T) hh).mpr (hy i)
    rw [logOne, ite_eq_left rfl]
    exact (Real.continuousAt_log hz.ne').tendsto.comp (ig_face_path hh hT (x i)).2
  apply hs.not_ge
  apply le_of_tendsto hl
  filter_upwards [(ig_face_path hh hT 0).1] with a hq
  exact hp.2 (q a) ⟨hq,hp.1.2⟩

end Asymptotics.NIGLevySelect
