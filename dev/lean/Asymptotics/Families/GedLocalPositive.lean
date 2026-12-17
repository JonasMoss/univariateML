module

public import Asymptotics.Families.GedWinnerWindow
import all Asymptotics.Basic.SmoothingUniquePair
import Mathlib.Analysis.Normed.Group.Tannery

set_option linter.style.header false

/-! # Positive probability of smoothing at the uniform GED face

Keep the first arrival of each sign fixed. Stretch a later spacing.
Only a finite prefix contributes to the limiting penalty, so a trial
that moves both endpoints sufficiently far inward wins strictly.

## Deviations

The statement covers fixed positive weights with either mean mask.
This is a strict positivity result without a numerical lower bound.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.GedWinner
open BhattRace BhattDepth BhattExperiment BhattSigns SmoothingUnique

private theorem vary (s : ℕ → Bool) (held : Bool) (P : Path → Prop)
    (hP : ∀ᵐ x ∂stdExpSpace, P (s, x)) :
    ∃ (k : ℕ) (w : ℝ → Path) (v : ℝ), P (w v) ∧ (∀ᵐ u ∂expMeasure 1, P (w u)) ∧
      (∀ u, (w u).1 = s) ∧ ∀ u i, gap held (w u) i = gap held (w v) i +
        (if i < k then 0 else (u - v) / 2) := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  let k := max (anchor held s true) (anchor held s false) + 1
  have hk (b : Bool) : anchor held s b < k := by cases b <;> unfold k <;> omega
  have h0 : 0 ≠ k := by unfold k; omega
  rw [stdExpSpace_def, ← join_law h0] at hP
  obtain ⟨y,hy⟩ := (Measure.ae_ae_of_ae_prod
    (ae_of_ae_map (join_measurable 0 k).aemeasurable hP)).exists
  obtain ⟨x,hx⟩ := (Measure.ae_ae_of_ae_prod hy).exists
  obtain ⟨v,hv⟩ := hx.exists
  let w (u : ℝ) : Path := (s,joinPair 0 k (y,x,u))
  refine ⟨k,w,v,hv,hx,fun _ ↦ rfl,?_⟩
  intro u i
  have h (j : ℕ) : arrival (w u).2 j = arrival (w v).2 j +
      (if j < k then 0 else (u - v)/2) := by
    have he (l : ℕ) : (w u).2 l = (w v).2 l + if l = k then u - v else 0 := by
      by_cases hl : l = k
      · subst l; simp [w, joinPair, h0.symm]
      · simp [w,joinPair,hl]
    simp only [arrival, he, Finset.sum_add_distrib, Finset.sum_ite_eq', Finset.mem_range]
    split_ifs <;> first | omega | ring
  change arrival (w u).2 i - arrival (w u).2 (anchor held s (s i)) =
    arrival (w v).2 i - arrival (w v).2 (anchor held s (s i)) + _
  rw [h,h,ite_eq_left (hk _)]
  ring

private theorem gap_nonnegative {w : Path} (hw : Good w) (held : Bool) (i : ℕ) :
    0 ≤ gap held w i := by
  apply sub_nonneg.mpr
  apply arrival_mono hw.2
  cases held
  · exact first_le rfl
  · exact Nat.zero_le _

variable {a : Bool → ℝ} (ha : ∀ b, 0 < a b) (held : Bool)

include ha in
private theorem improve {w : ℝ → Path} {k : ℕ} {v : ℝ} {s : ℕ → Bool}
    (hw : Good (w v)) (hs : ∀ u, (w u).1 = s)
    (hg : ∀ u i, gap held (w u) i = gap held (w v) i +
        (if i < k then 0 else (u - v) / 2)) :
    ∃ p ∈ smooth held, ∀ᶠ u : ℝ in atTop, 0 < limit a held (w u) p := by
  let D := (k : ℝ) * exp 1 + 1
  have hD : 0 < D := by unfold D; positivity
  let t := D / min (a true) (a false)
  have ht : 0 < t := div_pos hD (lt_min (ha _) (ha _))
  let p : Point := ((D,D), t)
  refine ⟨p,⟨ht,fun _ ↦ rfl⟩,?_⟩
  let f (u : ℝ) := penalty a held (w u) p
  let g (i : ℕ) := if i < k then f v i else 0
  have he (u : ℝ) (i : ℕ) : f u i = exp (-eulerMascheroniConstant -
      (gap held (w u) i - D) / (a (s i) * t)) := by
    simp [f, penalty, loss, hs, side, p]
  have hl (i : ℕ) : Tendsto (fun u ↦ f u i) atTop (𝓝 (g i)) := by
    simp only [he, g]
    have heq : (fun u ↦ exp (-eulerMascheroniConstant -
        (gap held (w u) i - D) / (a (s i) * t))) = fun u ↦
        exp (-eulerMascheroniConstant - (gap held (w v) i +
          (if i < k then 0 else (u-v)/2) - D) / (a (s i)*t)) := by
      funext u
      rw [hg u i]
    rw [heq]
    by_cases hi : i < k
    · simp only [ite_eq_left hi, add_zero]
      exact tendsto_const_nhds
    simp only [ite_eq_right hi]
    apply tendsto_exp_atBot.comp
    apply tendsto_atBot.2
    intro b
    let c := a (s i) * t
    filter_upwards [eventually_ge_atTop
      (2 * ((-eulerMascheroniConstant - b) * c + D - gap held (w v) i) + v)] with u hu
    apply sub_le_comm.mp
    apply (le_div_iff₀ (mul_pos (ha _) ht)).mpr
    unfold c at hu
    linarith
  have hb : ∀ᶠ u in atTop, ∀ i, ‖f u i‖ ≤ f v i := by
    filter_upwards [eventually_ge_atTop v] with u hu i
    rw [he, he, norm_of_nonneg (exp_pos _).le, hg u i]
    apply exp_le_exp.mpr
    apply sub_le_sub_left
    apply div_le_div_of_nonneg_right _ (mul_pos (ha _) ht).le
    split <;> linarith
  have hlim := tendsto_tsum_of_dominated_convergence
    (show Summable (f v) from summable a held ha hw ht) hl hb
  have hsmall : ∑' i, g i < total p.1 := by
    rw [tsum_eq_sum (s := Finset.range k) (fun i hi ↦ ite_eq_right (mt Finset.mem_range.mpr hi))]
    have hle (i : ℕ) (hi : i ∈ Finset.range k) : g i ≤ exp 1 := by
      rw [show g i = f v i from ite_eq_left (Finset.mem_range.mp hi), he]
      have hd : D ≤ a (s i) * t := by
        have h : min (a true) (a false) ≤ a (s i) := by cases s i <;> simp
        exact (mul_div_cancel₀ D (lt_min (ha true) (ha false)).ne').ge.trans
          (mul_le_mul_of_nonneg_right h ht.le)
      have h := (le_div_iff₀ (mul_pos (ha (s i)) ht)).mpr
        (show -1 * (a (s i)*t) ≤ gap held (w v) i - D by
          linarith [gap_nonnegative hw held i])
      apply exp_le_exp.mpr
      linarith only [one_half_lt_eulerMascheroniConstant,h]
    refine lt_of_le_of_lt (Finset.sum_le_sum hle) ?_
    simp only [Finset.sum_const, Finset.card_range, nsmul_eq_mul, total, p]
    unfold D
    linarith [mul_nonneg (Nat.cast_nonneg (α := ℝ) k) (exp_pos 1).le]
  filter_upwards [hlim.eventually (gt_mem_nhds hsmall)] with u hu
  rw [limit, ite_eq_left (show 0 < p.2 from ht)]
  exact sub_pos.mpr hu


/-- Every fixed positive width ratio admits a strict smoothing win with
positive probability, with either a free or a held mean. -/
theorem smooth_positive : 0 < law {w | 0 < value a held ha w} := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  by_contra! h
  have he : ∀ᵐ w ∂law, ¬ 0 < value a held ha w := by
    rw [ae_iff]
    simpa using nonpos_iff_eq_zero.mp h
  obtain ⟨s,hs⟩ := (Measure.ae_ae_of_ae_prod (BhattExperiment.good_ae.and he)).exists
  obtain ⟨k,w,v,hv,hu,hws,hg⟩ :=
    vary s held (fun w ↦ Good w ∧ ¬ 0 < value a held ha w) hs
  obtain ⟨p,hp,hi⟩ := improve ha held hv.1 hws hg
  obtain ⟨N,hN⟩ := eventually_atTop.mp hi
  have hnull : expMeasure 1 (Ioi N) = 0 := by
    apply measure_mono_null _ (ae_iff.mp hu)
    intro u hu' hx
    exact hx.2 ((hN u (le_of_lt hu')).trans_le ((spec a held ha hx.1).2 (Or.inr hp)))
  rw [TauCeti.Probability.measure_Ioi_expMeasure one_pos] at hnull
  exact (ENNReal.ofReal_pos.mpr (by split <;> positivity)).ne' hnull

end Asymptotics.GedWinner
