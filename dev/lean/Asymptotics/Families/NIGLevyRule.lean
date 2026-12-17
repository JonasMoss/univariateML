module

public import Asymptotics.Families.NIGLevySelector
public import Asymptotics.Families.NIGIGCompetitor
import Mathlib.Tactic

set_option linter.style.header false

/-! # Exact tempering from a raw Lévy selector

Finite winners take precedence over ties with an IG witness. A bound on
the finite likelihood carries over to every rate at the fitted base,
including the zero-rate endpoint by continuity. This gives an exact
rate maximizer without a sample mean condition.

## Deviations

The correctness result assumes attainment in at least one branch and
agreement of the winning tilt or witness with the supplied orientation.
-/

@[expose] public section
open Real Filter Topology MeasureTheory
open UnivariateML.NIG2Escape UnivariateML.NIGFaces
namespace Asymptotics.NIGLevySelect
open NIGDistinctEscape NIGLevyFit NIGIGOrientation NIGSecondIGTrace NIGLevyProfile

variable {held : Bool} {μ ε : ℝ} {n : ℕ}

private theorem bound_rate {H r u B : ℝ} (y : Fin n → ℝ) (hH : 0 < H) (hr : 0 ≤ r)
    (hu : held = true → u = 0) (hy : r = 0 → ∀ i, u < y i)
    (hb : ∀ p ∈ trials held 0, finLogLikelihood nigLog y p ≤ B) :
    ∀ t ∈ domain r, logLik (fun i ↦ y i - u) H r t ≤ B := by
  let x := fun i ↦ y i - u
  have pos : ∀ t ∈ domain r, 0 < t → logLik x H r t ≤ B := by
    intro t ht ht'
    rcases hr.eq_or_lt with he | he
    · subst r
      let q (a : ℝ) : Param := (a, a-t, sqrt (H/a), u)
      have hl : Tendsto (fun a ↦ finLogLikelihood nigLog y (q a)) atTop
          (𝓝 (logLik x H 0 t)) := by
        apply tendsto_finsetSum
        intro i _
        have hx := (NIGContinuationIGIdentify.side_pos_iff (t := t) hH).mpr
          (sub_pos.mpr (hy rfl i))
        rw [logOne, ite_eq_left rfl]
        exact (Real.continuousAt_log hx.ne').tendsto.comp (ig_face_path hH ht' (y i - u)).2
      apply le_of_tendsto hl
      filter_upwards [(ig_face_path hH ht' 0).1] with a ha
      exact hb (q a) ⟨ha, hu⟩
    · have hβ : 0 ≤ 1 / r - t := sub_nonneg.mpr ((le_div_iff₀ he).mpr (by
        rw [mul_comm]
        exact ht.2))
      let p : Param := (1 / r, 1 / r - t, sqrt (H*r), u)
      have hp : p ∈ feasible := by
        refine ⟨sqrt_pos.mpr (mul_pos hH he), ?_⟩
        change |1 / r - t| < 1 / r
        rw [abs_of_nonneg hβ]
        exact sub_lt_self _ ht'
      simp only [logLik, logOne, ite_eq_right he.ne']
      exact hb p ⟨hp, hu⟩
  intro t ht
  rcases ht.1.eq_or_lt with he | he
  · subst t
    have hd : ∀ᶠ a in 𝓝[>] (0 : ℝ), a ∈ domain r ∧ 0 < a := by
      filter_upwards [self_mem_nhdsWithin,
        (show ∀ᶠ a in 𝓝 (0 : ℝ), r*a < 1 from
          (continuous_const.mul continuous_id).continuousAt.eventually
            (gt_mem_nhds (by simp))).filter_mono nhdsWithin_le_nhds] with a ha hlt
      exact ⟨⟨le_of_lt ha, hlt.le⟩, ha⟩
    have hl : Tendsto (logLik x H r) (𝓝[>] 0) (𝓝 (logLik x H r 0)) := by
      apply tendsto_finsetSum
      intro i _
      have hc : Continuous (fun a ↦ contrast H r (x i) a + logOne H r 0 (x i)) := by
        unfold contrast eta
        fun_prop
      have hz : contrast H r (x i) 0 = 0 := by simp [contrast, eta]
      have hl' := (hc.continuousAt (x := 0)).continuousWithinAt (s := Set.Ioi 0)
      simp only [ContinuousWithinAt, hz, zero_add] at hl'
      apply hl'.congr'
      filter_upwards [hd] with a ha
      exact (sub_eq_iff_eq_add.mp (logOne_diff hH hr ha.1
        (fun h ↦ sub_pos.mpr (hy h i)))).symm
    exact le_of_tendsto hl (hd.mono fun a ha ↦ pos a ha.1 ha.2)
  exact pos t ht he

variable (m : Rule held μ)

open Classical in
noncomputable def Rule.base (ε : ℝ) (n : ℕ) (y : Fin n → ℝ) : Base :=
  if Finite held μ y then
    let p := chart (orient ε μ (m.ordinary n y))
    (p.1, p.2.2.1, p.2.2.2)
  else
    let p := m.face n y
    (p.2.1, ε * (p.2.2.2 - μ), 0)

open Classical in
noncomputable def Rule.rate (n : ℕ) (y : Fin n → ℝ) : ℝ :=
  if Finite held μ y then (chart (m.ordinary n y)).2.1 else (m.face n y).2.2.1

theorem Rule.measurable_base (ε : ℝ) (n : ℕ) : Measurable (m.base ε n) := by
  unfold base
  apply Measurable.ite (measurable_finite held μ n)
  · have := m.measurable_ordinary n
    simp only [chart, orient]
    fun_prop
  · have := m.measurable_face n
    fun_prop

theorem Rule.measurable_rate (n : ℕ) : Measurable (m.rate n) := by
  unfold rate
  apply Measurable.ite (measurable_finite held μ n)
  · have := m.measurable_ordinary n
    simp only [chart]
    fun_prop
  · exact (m.measurable_face n).snd.snd.fst

theorem RawFinite.fits {p : Param} {y : Fin n → ℝ} (hp : RawFinite held 0 y p)
    (hβ : 0 ≤ p.2.1) :
    fits y ((chart p).1, (chart p).2.2.1, (chart p).2.2.2) (chart p).2.1 := by
  have ha : 0 < p.1 := (abs_nonneg _).trans_lt hp.1.1.2
  have hh : 0 < (chart p).1 := mul_pos ha (sq_pos_of_pos hp.1.1.1)
  have hr : 0 < (chart p).2.2.2 := inv_pos.mpr ha
  have hy : (chart p).2.2.2 = 0 → ∀ i, (chart p).2.2.1 < y i :=
    fun he ↦ (hr.ne' he).elim
  refine ⟨hh, hr.le, hy, ⟨(sub_pos.mpr hp.1.1.2).le, ?_⟩, ?_⟩
  · change p.1⁻¹ * (p.1 - |p.2.1|) ≤ 1
    rw [← div_eq_inv_mul, div_le_iff₀ ha, one_mul]
    exact sub_le_self _ (abs_nonneg _)
  intro t ht
  exact (bound_rate y hh hr.le hp.1.2 hy hp.2 t ht).trans_eq
    (Finset.sum_congr rfl fun i _ ↦ (NIGIGCompetitor.logModel_chart hp.1.1 hβ (y i)).symm)

theorem RawIG.fits {H T u : ℝ} {y : Fin n → ℝ} (hp : RawIG held 0 y 1 H T u) :
    fits y (H,u,0) T := by
  obtain ⟨hh, ht, hu, hx, hb⟩ := hp
  simp only [one_mul] at hx hb
  have hy : (0 : ℝ) = 0 → ∀ i, u < y i := fun _ i ↦ sub_pos.mp (hx i)
  refine ⟨hh, le_rfl, hy, ⟨ht.le, by simp⟩, ?_⟩
  intro t h
  simpa only [Set.mem_ofPred_eq, logLik, logOne, ite_true] using bound_rate y hh le_rfl hu hy hb t h

theorem Rule.correct (he : ε = 1 ∨ ε = -1) (y : Fin n → ℝ)
    (hw : Finite held μ y ∨ IGWin held μ y)
    (hf : Finite held μ y → 0 ≤ ε * (m.ordinary n y).2.1)
    (hi : ¬ Finite held μ y → (m.face n y).1 = ε) :
    fits (fun j ↦ ε * (y j - μ)) (m.base ε n y) (m.rate n y) := by
  by_cases h : Finite held μ y
  · have hp := (rawFinite_iff he held μ y _).mpr (m.ordinary_spec n y h)
    have ht : (chart (m.ordinary n y)).2.1 =
        (chart (orient ε μ (m.ordinary n y))).2.1 := by
      rcases he with rfl | rfl <;> simp [chart, orient]
    simp only [base, rate, ite_eq_left h, ht]
    exact hp.fits (hf h)
  · have hp := (rawIG_iff he held μ y _ _ _ _).mpr (m.face_spec n y (hw.resolve_left h)).2
    have hε : ε * ε = 1 := by rcases he with rfl | rfl <;> norm_num
    rw [hi h, hε] at hp
    simp only [base, rate, ite_eq_right h]
    exact hp.fits

end Asymptotics.NIGLevySelect
