module

public import Asymptotics.Families.FKMLBothBasic
import all Asymptotics.Families.FKMLFastPath
import Asymptotics.Families.FKMLGlobalUSC
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Changes to the fast score away from the fractional endpoint

## Deviations
Issue #114. The two probabilities represent the same observation with the
slow shape fixed. The uniform constant depends on the cutoff.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {t r p u d : ℝ}

private theorem away_curvature (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) (hd : 0 < d) :
    ∃ C > (0 : ℝ), ∀ᶠ a in 𝓝 t, ∀ v ∈ Ioo (0 : ℝ) 1, d ≤ v → |fastH a r v| ≤ C := by
  let U := fun (S : Set ℝ) ↦ ∃ C > (0 : ℝ), ∀ᶠ a in 𝓝 t,
    ∀ v ∈ Ioo (0 : ℝ) 1, v ∈ S → |fastH a r v| ≤ C
  have hu : U (Icc d 1) := by
    apply isCompact_Icc.induction_on (p := U)
    · exact ⟨1, one_pos, Eventually.of_forall fun _ _ _ h ↦ False.elim h⟩
    · rintro S T h ⟨C, hC, hT⟩
      exact ⟨C, hC, hT.mono fun _ ha _ hp hs ↦ ha _ hp (h hs)⟩
    · rintro S T ⟨C,hC,hS⟩ ⟨D,hD,hT⟩
      refine ⟨C + D, add_pos hC hD, ?_⟩
      filter_upwards [hS,hT] with a ha hb v hv hh
      rcases hh with h|h
      · exact (ha v hv h).trans (le_add_of_nonneg_right hD.le)
      exact (hb v hv h).trans (le_add_of_nonneg_left hC.le)
    intro x hx
    have hloc : ∃ l, Tendsto (fun z : ℝ × ℝ ↦ fastH z.1 r z.2)
        ((𝓝 t) ×ˢ (𝓝[Ioo (0 : ℝ) 1] x)) (𝓝 l) := by
      rcases hx.2.eq_or_lt with h|h
      · subst x
        have hl : 𝓝[Ioo (0 : ℝ) 1] 1 ≤ 𝓝[<] 1 := nhdsWithin_mono _ Ioo_subset_Iio_self
        exact ⟨_, (far_fastH ht hr).mono_left (prod_mono le_rfl hl)⟩
      have hl : ((𝓝 t) ×ˢ (𝓝[Ioo (0 : ℝ) 1] x)) ≤ 𝓝 (t,x) := by
        rw [nhds_prod_eq]
        exact prod_mono le_rfl nhdsWithin_le_nhds
      exact ⟨_, (continuousAt_fastH ht hr ⟨hd.trans_le hx.1, h⟩).tendsto.mono_left hl⟩
    obtain ⟨l, hl⟩ := hloc
    obtain ⟨A,hA,B,hB,hAB⟩ := eventually_prod_iff.mp (hl.abs.eventually_lt_const (lt_add_one _))
    obtain ⟨S,hS,hsub⟩ := mem_nhdsWithin_iff_exists_mem_nhds_inter.mp hB
    exact ⟨S, mem_nhdsWithin_of_mem_nhds hS, |l| + 1, by positivity,
      hA.mono fun _ ha _ hp hs ↦ (hAB ha (hsub ⟨hs,hp⟩)).le⟩
  obtain ⟨C,hC,hU⟩ := hu
  exact ⟨C,hC,hU.mono fun _ ha _ hp h ↦ ha _ hp ⟨h,hp.2.le⟩⟩

/-- Off the fast endpoint, the change of the fast score at the same
observation is bounded uniformly by a constant times the shape change. -/
theorem both_reference_bound (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) (hd : d ∈ Ioo (0 : ℝ) 1) :
    ∃ C > (0 : ℝ), ∃ δ > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) 1, d ≤ p →
      ∀ u ∈ Ioo (0 : ℝ) 1, ∀ b : ℝ, |b| ≤ δ → quantile (t + b) r u = quantile t r p →
      |leftScore (t + b) r u - leftScore t r p| ≤ C * |b| := by
  have ht' : t ∈ Ioo (0 : ℝ) 1 := ⟨by linarith [ht.1], ht.2⟩
  have hr' : r ∈ Icc (-1 : ℝ) 1 := ⟨hr.1, by linarith [hr.2]⟩
  have hd' : d / 2 ∈ Ioo (0 : ℝ) 1 := ⟨half_pos hd.1, (half_lt_self hd.1).trans hd.2⟩
  have hc : ContinuousAt (fun a ↦ physical (std a r) (d / 2)) t := by
    have h : ContinuousAt (fun a ↦ (std a r, d / 2)) t := by unfold std; fun_prop
    exact (physical_continuousAt (q := std t r) hd').comp (f := fun a ↦ (std a r, d / 2)) h
  have hmono := physical_strictMono (std_mem ht' hr')
  have hlow := hc.tendsto.eventually_lt_const (hmono hd' hd (half_lt_self hd.1))
  obtain ⟨C,hC,hcurv⟩ := away_curvature ht hr hd'.1
  obtain ⟨ε,hε,hsub⟩ := Metric.mem_nhds_iff.mp
    (inter_mem (Ioo_mem_nhds ht'.1 ht'.2) (hlow.and hcurv))
  refine ⟨C,hC,ε / 2,half_pos hε,?_⟩
  intro p hp hdp u hu b hb hu'
  let x := physical (std t r) p
  have he : physical (std (t + b) r) u = x := by
    simpa [x,physical,std,quantile] using hu'
  have hball (a : ℝ) (ha : a ∈ uIcc t (t + b)) : a ∈ Metric.ball t ε := by
    rw [Metric.mem_ball, Real.dist_eq]
    have h : |a - t| ≤ ε / 2 := by
      rcases mem_uIcc.mp ha with h|h <;> apply abs_le.mpr <;>
        constructor <;> linarith only [h.1,h.2,abs_le.mp hb,hε]
    exact h.trans_lt (half_lt_self hε)
  let F (a : ℝ) := leftScore a r (prob r x a)
  let H (a : ℝ) := fastH a r (prob r x a)
  have hder (a : ℝ) (ha : a ∈ uIcc t (t + b)) :
      HasDerivWithinAt F (H a) (uIcc t (t + b)) a ∧ ‖H a‖ ≤ C := by
    obtain ⟨ha',hl,hk⟩ := hsub (hball a ha)
    obtain ⟨hv,hv'⟩ : prob r x a ∈ Ioo (0 : ℝ) 1 ∧ physical (std a r) (prob r x a) = x := by
      rcases mem_uIcc.mp ha with h|h
      · exact between_prob ha' hr' hp hu rfl he h
      · exact between_prob ha' hr' hu hp he rfl h
    have hvd : d / 2 < prob r x a := by
      apply (physical_strictMono (std_mem ha' hr') |>.lt_iff_lt hd' hv).mp
      rw [hv']
      exact hl.trans_le (hmono.monotoneOn hd hp hdp)
    refine ⟨(fastH_deriv ha'.1 hv (prob_derivative ha' hr' hv hv')).hasDerivWithinAt, ?_⟩
    rw [Real.norm_eq_abs]
    exact hk _ hv hvd.le
  have h := Convex.norm_image_sub_le_of_norm_hasDerivWithin_le
    (fun a ha ↦ (hder a ha).1) (fun a ha ↦ (hder a ha).2)
    (convex_uIcc t (t + b)) left_mem_uIcc right_mem_uIcc
  have hu0 := unique_prob (hsub (hball _ right_mem_uIcc)).1 hr' hu he
  have hp0 := unique_prob ht' hr' hp (x := x) rfl
  simpa only [F,hu0,hp0,Real.norm_eq_abs,add_sub_cancel_left] using h

end Asymptotics.FKMLMixed
