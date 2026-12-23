module

public import Asymptotics.Families.FKMLGlobalBase
import Mathlib.Analysis.Calculus.DSlope
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint upper semicontinuity of the global FKML density

Use a divided difference of the exponential to remove the logarithmic
shape singularity. The inverse quantile graph is controlled on the compact
probability interval. At its endpoints the density either vanishes or is
bounded by the height attained at a contact of shape one.

## Deviations

Both shapes are restricted to the closed interval from minus one to one.
The physical scale is strictly positive.
-/

public section

open Set Filter Real Topology

namespace Asymptotics.FKMLGlobal
open FKMLFractional

variable {a u x : ℝ} {q : Chart}

private theorem tail_eq (a : ℝ) (hu : 0 < u) :
    tail a u = -(log u) * dslope Real.exp 0 (log u * a) := by
  unfold tail
  by_cases ha : a = 0
  · simp [ha, dslope_same, Real.deriv_exp]
  rw [ite_eq_right ha,Real.rpow_def_of_pos hu]
  by_cases he : log u * a = 0
  · rw [he,Real.exp_zero]
    simp [(mul_eq_zero.mp he).resolve_right ha]
  rw [dslope_of_ne _ he,slope_def_field,Real.exp_zero,sub_zero]
  have hl := left_ne_zero_of_mul he
  field_simp
  ring

theorem tail_continuousAt (ha : 0 < u ∨ 0 < a) :
    ContinuousAt (fun z : ℝ × ℝ ↦ tail z.1 z.2) (a,u) := by
  rcases ha with hu | ha
  · have hc : Continuous (dslope Real.exp 0) := by
      apply continuous_iff_continuousAt.mpr
      intro y
      rcases eq_or_ne y 0 with rfl | h
      · exact continuousAt_dslope_same.mpr (Real.differentiableAt_exp)
      exact (continuousAt_dslope_of_ne h).mpr Real.continuous_exp.continuousAt
    have hl : ContinuousAt (fun z : ℝ × ℝ ↦ log z.2) (a,u) :=
      continuousAt_snd.log hu.ne'
    apply (hl.neg.mul (hc.continuousAt.comp (hl.mul continuousAt_fst))).congr_of_eventuallyEq
    filter_upwards [continuousAt_snd (Ioi_mem_nhds hu)] with z hz
    exact tail_eq _ hz
  · have hc : ContinuousAt (fun z : ℝ × ℝ ↦ (1-z.2^z.1)/z.1) (a,u) :=
      (continuousAt_const.sub (continuousAt_snd.rpow continuousAt_fst (.inr ha))).div
        continuousAt_fst ha.ne'
    apply hc.congr_of_eventuallyEq
    filter_upwards [continuousAt_fst (Ioi_mem_nhds ha)] with z hz
    exact ite_eq_right (show z.1 ≠ 0 from (show 0 < z.1 from hz).ne')

private theorem physical_ext (ha : 0 < u ∨ 0 < q.2.1) (hb : 0 < 1 - u ∨ 0 < q.2.2) :
    ContinuousAt (fun z : Chart × ℝ ↦ physical z.1 z.2) (q,u) := by
  have hl := (tail_continuousAt ha).comp (f := fun z : Chart × ℝ ↦ (z.1.2.1,z.2))
    (show ContinuousAt (fun z : Chart × ℝ ↦ (z.1.2.1,z.2)) (q,u) by fun_prop)
  have hr := (tail_continuousAt hb).comp (f := fun z : Chart × ℝ ↦ (z.1.2.2,1-z.2))
    (show ContinuousAt (fun z : Chart × ℝ ↦ (z.1.2.2,1-z.2)) (q,u) by fun_prop)
  exact continuousAt_fst.fst.fst.add (continuousAt_fst.fst.snd.mul (hr.sub hl))

theorem physical_continuousAt (hu : u ∈ Ioo (0 : ℝ) 1) :
    ContinuousAt (fun z : Chart × ℝ ↦ physical z.1 z.2) (q,u) :=
  physical_ext (.inl hu.1) (.inl (sub_pos.mpr hu.2))

private theorem tail_one (a : ℝ) : tail a 1 = 0 := by simp [tail]
private theorem tail_linear (u : ℝ) : tail 1 u = 1-u := by simp [tail]

private theorem tail_pos_local (a : ℝ) (hu : u ∈ Ioo (0 : ℝ) 1) : 0 < tail a u := by
  unfold tail
  rcases lt_trichotomy a 0 with ha | ha | ha
  · rw [ite_eq_right ha.ne]
    exact div_pos_of_neg_of_neg (sub_neg.mpr
      (Real.one_lt_rpow_of_pos_of_lt_one_of_neg hu.1 hu.2 ha)) ha
  · rw [ite_eq_left ha]
    exact neg_pos.mpr (Real.log_neg hu.1 hu.2)
  rw [ite_eq_right ha.ne']
  exact div_pos (sub_pos.mpr (Real.rpow_lt_one hu.1.le hu.2 ha)) ha

private theorem contact_eq (hq : q ∈ domain) (hc : contact q x) :
    density x q = (2 * q.1.2)⁻¹ := by
  have hn : ¬ ∃ u ∈ Ioo (0 : ℝ) 1, physical q u = x := by
    rintro ⟨u,hu,he⟩
    have h := hq.1
    unfold physical at he
    rcases hc with ⟨ha,rfl⟩ | ⟨hb,rfl⟩
    · rw [ha,tail_linear] at he
      have hp := tail_pos_local q.2.2 (show 1-u ∈ Ioo (0 : ℝ) 1 from
        ⟨sub_pos.mpr hu.2,by linarith [hu.1]⟩)
      nlinarith [hu.1]
    rw [hb,tail_linear] at he
    nlinarith [tail_pos_local q.2.1 hu,hu.2]
  rw [density,dite_eq_right hn,ite_eq_left hc]

private theorem weight_cont (hq : q ∈ domain) (hu : u ∈ Ioo (0 : ℝ) 1) :
    ContinuousAt (fun z : Chart × ℝ ↦ weight z.1 z.2) (q,u) := by
  have h1 := hu.1
  have h2 := sub_pos.mpr hu.2
  have h3 := hq.1
  unfold weight
  apply ContinuousAt.inv₀
  · apply ContinuousAt.mul (by fun_prop)
    exact ((continuousAt_snd.rpow (by fun_prop) (.inl h1.ne')).add
      ((continuousAt_const.sub continuousAt_snd).rpow (by fun_prop) (.inl h2.ne')))
  · dsimp
    positivity

private theorem bound_left (hq : q ∈ domain) (hu : u ∈ Ioo (0 : ℝ) 1) :
    weight q u ≤ u ^ (1 - q.2.1) / q.1.2 := by
  have h := hq.1
  have h₁ := hu.1
  have h₂ := sub_pos.mpr hu.2
  unfold weight
  rw [show 1 - q.2.1 = -(q.2.1-1) by ring,rpow_neg h₁.le,div_eq_mul_inv,
    ← mul_inv, mul_comm (u ^ (q.2.1-1))]
  exact inv_anti₀ (by positivity) (mul_le_mul_of_nonneg_left
    (le_add_of_nonneg_right (by positivity)) h.le)

private theorem bound_right (hq : q ∈ domain) (hu : u ∈ Ioo (0 : ℝ) 1) :
    weight q u ≤ (1-u) ^ (1 - q.2.2) / q.1.2 := by
  have h := hq.1
  have h₁ := hu.1
  have h₂ := sub_pos.mpr hu.2
  unfold weight
  rw [show 1 - q.2.2 = -(q.2.2-1) by ring,rpow_neg h₂.le,div_eq_mul_inv,
    ← mul_inv, mul_comm ((1-u) ^ (q.2.2-1))]
  exact inv_anti₀ (by positivity) (mul_le_mul_of_nonneg_left
    (le_add_of_nonneg_left (by positivity)) h.le)

private theorem bound_cap (hq : q ∈ domain) (hu : u ∈ Ioo (0 : ℝ) 1) :
    weight q u ≤ (2*q.1.2)⁻¹ := by
  have h := hq.1
  have h₁ := Real.one_le_rpow_of_pos_of_le_one_of_nonpos hu.1 hu.2.le
    (sub_nonpos.mpr hq.2.1.2)
  have h₂ := Real.one_le_rpow_of_pos_of_le_one_of_nonpos (sub_pos.mpr hu.2)
    (sub_le_self _ hu.1.le) (sub_nonpos.mpr hq.2.2.2)
  unfold weight
  rw [mul_comm 2]
  exact inv_anti₀ (by positivity) (mul_le_mul_of_nonneg_left (by linarith) h.le)

private abbrev Point := ℝ × Chart

private def GraphBound (c : ℝ) (z : Point) (v : ℝ) :=
  z.2 ∈ domain → v ∈ Ioo (0 : ℝ) 1 → physical z.2 v = z.1 → weight z.2 v < c

variable {c : ℝ}

private theorem exclude (hc : ContinuousAt (fun z : Chart × ℝ ↦ physical z.1 z.2) (q,u))
    (hn : physical q u ≠ x) :
    ∀ᶠ z : Point × ℝ in 𝓝 ((x,q), u), GraphBound c z.1 z.2 := by
  have h : ContinuousAt (fun z : Point × ℝ ↦ physical z.1.2 z.2 - z.1.1) ((x,q),u) :=
    (hc.comp (x := ((x,q),u)) (f := fun z : Point × ℝ ↦ (z.1.2,z.2)) (by fun_prop)).sub
      continuousAt_fst.fst
  filter_upwards [h.eventually_ne (sub_ne_zero.mpr hn)] with z hz
  exact fun _ _ he ↦ (hz (sub_eq_zero.mpr he)).elim

private theorem graph_local (hq : q ∈ domain) (hc : density x q < c) (hn : ¬contact q x)
    (u : ℝ) (hu : u ∈ Icc (0 : ℝ) 1) :
    ∀ᶠ z : Point × ℝ in 𝓝 ((x,q), u), GraphBound c z.1 z.2 := by
  have hc0 := (density_nonneg hq x).trans_lt hc
  rcases hu.1.eq_or_lt with h | h₁
  · subst u
    rcases hq.2.1.2.eq_or_lt with h | h
    · apply exclude (physical_ext (.inr (by linarith)) (.inl (by norm_num)))
      intro e
      apply hn
      left
      refine ⟨h,e.symm.trans ?_⟩
      rw [physical,h,tail_linear,sub_zero,tail_one]
      ring
    have he : ContinuousAt (fun z : Point × ℝ ↦ z.2 ^ (1-z.1.2.2.1)/z.1.2.1.2)
        ((x,q),0) := by
      refine ContinuousAt.div ?_ (by fun_prop) (by exact hq.1.ne')
      exact continuousAt_snd.rpow (by fun_prop) (.inr (sub_pos.mpr h))
    have he' : (0 : ℝ) ^ (1-q.2.1)/q.1.2 < c := by
      rwa [zero_rpow (sub_pos.mpr h).ne',zero_div]
    filter_upwards [he (Iio_mem_nhds he')] with z hz
    exact fun hq' hv _ ↦ (bound_left hq' hv).trans_lt hz
  rcases hu.2.eq_or_lt with h | h₂
  · subst u
    rcases hq.2.2.2.eq_or_lt with h | h
    · apply exclude (physical_ext (.inl zero_lt_one) (.inr (by linarith)))
      intro e
      apply hn
      right
      refine ⟨h,e.symm.trans ?_⟩
      rw [physical,h,tail_linear,tail_one]
      ring
    have he : ContinuousAt (fun z : Point × ℝ ↦ (1-z.2) ^ (1-z.1.2.2.2)/z.1.2.1.2)
        ((x,q),1) := by
      refine ContinuousAt.div ?_ (by fun_prop) (by exact hq.1.ne')
      exact (continuousAt_const.sub continuousAt_snd).rpow (by fun_prop) (.inr (sub_pos.mpr h))
    have he' : (1-(1:ℝ)) ^ (1-q.2.2)/q.1.2 < c := by
      rwa [sub_self,zero_rpow (sub_pos.mpr h).ne',zero_div]
    filter_upwards [he (Iio_mem_nhds he')] with z hz
    exact fun hq' hv _ ↦ (bound_right hq' hv).trans_lt hz
  have hi : u ∈ Ioo (0 : ℝ) 1 := ⟨h₁,h₂⟩
  by_cases e : physical q u = x
  · have hw : weight q u < c := by rwa [← e,density_on hq hi] at hc
    have he := (weight_cont hq hi).comp (x := ((x,q),u))
      (f := fun z : Point × ℝ ↦ (z.1.2,z.2)) (by fun_prop)
    filter_upwards [he (Iio_mem_nhds hw)] with z hz
    exact fun _ _ _ ↦ hz
  exact exclude (physical_continuousAt hi) e

private theorem closed_contact : IsClosed {z : Point | contact z.2 z.1} := by
  unfold contact
  simp only [ofPred_or,ofPred_and]
  apply IsClosed.union <;> apply IsClosed.inter <;> apply isClosed_eq <;> fun_prop

/-- Joint upper semicontinuity includes finite endpoint contacts and zero shapes. -/
theorem density_usc :
    UpperSemicontinuousOn (fun z : ℝ × Chart ↦ density z.1 z.2) (univ ×ˢ domain) := by
  rintro ⟨x,q⟩ ⟨_,hq⟩ c hc
  change q ∈ domain at hq
  change density x q < c at hc
  have hc0 := (density_nonneg hq x).trans_lt hc
  by_cases hn : contact q x
  · rw [contact_eq hq hn] at hc
    have he : ContinuousAt (fun z : Point ↦ (2*z.2.1.2)⁻¹) (x,q) := by
      apply ContinuousAt.inv₀ (by fun_prop)
      exact (mul_pos two_pos hq.1).ne'
    filter_upwards [self_mem_nhdsWithin,
      mem_nhdsWithin_of_mem_nhds (he (Iio_mem_nhds hc))] with z hz he'
    have hz' : z.2 ∈ domain := hz.2
    change (2*z.2.1.2)⁻¹ < c at he'
    unfold density
    split
    · rename_i hu
      exact (bound_cap hz' hu.choose_spec.1).trans_lt he'
    split <;> assumption
  have hgraph : ∀ᶠ z : Point in 𝓝 (x,q), ∀ u ∈ Icc (0 : ℝ) 1, GraphBound c z u :=
    isCompact_Icc.eventually_forall_of_forall_eventually (graph_local hq hc hn)
  have hnc : ∀ᶠ z : Point in 𝓝 (x,q), ¬contact z.2 z.1 :=
    closed_contact.isOpen_compl.mem_nhds hn
  filter_upwards [self_mem_nhdsWithin,mem_nhdsWithin_of_mem_nhds hgraph,
    mem_nhdsWithin_of_mem_nhds hnc] with z hz h hz'
  unfold density
  split
  · rename_i hu
    exact h _ (Ioo_subset_Icc_self hu.choose_spec.1) hz.2 hu.choose_spec.1 hu.choose_spec.2
  simpa [hz'] using hc0

theorem density_measurable (hq : q ∈ domain) : Measurable (fun x ↦ density x q) :=
  (upperSemicontinuousOn_univ_iff.mp (density_usc.comp (g := fun x ↦ (x,q))
    (by fun_prop) (fun _ _ ↦ ⟨mem_univ _,hq⟩))).measurable

end Asymptotics.FKMLGlobal
