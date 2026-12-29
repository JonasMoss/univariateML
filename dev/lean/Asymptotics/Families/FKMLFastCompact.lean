module

public import Asymptotics.Families.FKMLFastFar
public import Asymptotics.Families.FKMLFastPath
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform fast-shape slope control

## Deviations
Issue #114. A normalized slope limit is assumed at the fast endpoint.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology
open Asymptotics.FKMLRegular Asymptotics.FKMLGlobal Asymptotics.FKMLFractional
namespace Asymptotics.FKMLMixed

variable {t r p : ℝ}

private theorem slope_limit (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (hr : r ∈ Icc (-1 : ℝ) 1) (hp : p ∈ Ioc (0 : ℝ) 1) :
    ∃ l : ℝ, Tendsto (fastSlope r) ((𝓝 t) ×ˢ (𝓝[Ioo (0 : ℝ) 1] p)) (𝓝 l) := by
  have ht' := sub_pos.mpr ht.2
  have h₁ : ContinuousAt fastFactor t := by unfold fastFactor; fun_prop (disch := positivity)
  have h₂ : ContinuousAt fastFactorD t := by unfold fastFactorD; fun_prop (disch := positivity)
  have ha : Tendsto Prod.fst ((𝓝 t) ×ˢ (𝓝[Ioo (0 : ℝ) 1] p)) (𝓝 t) := tendsto_fst
  have hL : ∃ L, Tendsto (fun z : ℝ × ℝ ↦ leftScore z.1 r z.2)
      ((𝓝 t) ×ˢ (𝓝[Ioo (0 : ℝ) 1] p)) (𝓝 L) ∧
      ∃ H, Tendsto (fun z : ℝ × ℝ ↦ fastH z.1 r z.2)
        ((𝓝 t) ×ˢ (𝓝[Ioo (0 : ℝ) 1] p)) (𝓝 H) := by
    rcases hp.2.eq_or_lt with h|h
    · subst p
      have hl : 𝓝[Ioo (0 : ℝ) 1] 1 ≤ 𝓝[<] 1 := nhdsWithin_mono _ Ioo_subset_Iio_self
      exact ⟨_, (far_leftScore_closed ht hr).mono_left (prod_mono le_rfl hl),
        _, (far_fastH_closed ht hr).mono_left (prod_mono le_rfl hl)⟩
    have hl : ((𝓝 t) ×ˢ (𝓝[Ioo (0 : ℝ) 1] p)) ≤ 𝓝 (t,p) := by
      rw [nhds_prod_eq]
      exact prod_mono le_rfl nhdsWithin_le_nhds
    exact ⟨_, (continuousAt_leftScore_closed ht hr ⟨hp.1,h⟩).tendsto.mono_left hl,
      _, (continuousAt_fastH_closed ht hr ⟨hp.1,h⟩).tendsto.mono_left hl⟩
  obtain ⟨L, hL, H, hH⟩ := hL
  exact ⟨_, ((h₂.tendsto.comp ha).mul hL).add ((h₁.tendsto.comp ha).mul hH)⟩

theorem fast_bound_closed (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1)
    (hne : Tendsto (fun z : ℝ × ℝ ↦ gap z.1 r z.2 ^ 2 * fastSlope r z)
      ((𝓝 t) ×ˢ (𝓝[>] (0 : ℝ))) (𝓝 1)) : FastSlopeBound t r := by
  intro k hk
  let F := fun (z : ℝ × ℝ) (C : ℝ) ↦
    |fastSlope r z - 1 / gap z.1 r z.2 ^ 2| ≤ k * (1 / gap z.1 r z.2 ^ 2) + C
  let U := fun (S : Set ℝ) ↦ ∃ C > (0 : ℝ), ∀ᶠ a in 𝓝 t,
    ∀ p ∈ Ioo (0 : ℝ) 1, p ∈ S → F (a,p) C
  have hu : U (Icc 0 1) := by
    apply isCompact_Icc.induction_on (p := U)
    · exact ⟨1, one_pos, Eventually.of_forall fun _ _ _ h ↦ False.elim h⟩
    · rintro S T h ⟨C, hC, hT⟩
      exact ⟨C, hC, hT.mono fun _ ha _ hp hs ↦ ha _ hp (h hs)⟩
    · rintro S T ⟨C,hC,hS⟩ ⟨D,hD,hT⟩
      refine ⟨C + D, add_pos hC hD, ?_⟩
      filter_upwards [hS,hT] with a ha hb p hp hh
      rcases hh with h|h
      · exact (ha p hp h).trans (add_le_add (le_refl _) (le_add_of_nonneg_right hD.le))
      exact (hb p hp h).trans (add_le_add (le_refl _) (le_add_of_nonneg_left hC.le))
    intro x hx
    have ht0 : (0 : ℝ) < t := by linarith [ht.1]
    have hr1 : r ∈ Icc (-1 : ℝ) 1 := ⟨hr.1, by linarith [hr.2]⟩
    have hloc : ∃ C > (0 : ℝ), ∀ᶠ z in (𝓝 t) ×ˢ (𝓝[Ioo (0 : ℝ) 1] x), F z C := by
      have ha : Tendsto Prod.fst ((𝓝 t) ×ˢ (𝓝[Ioo (0 : ℝ) 1] x)) (𝓝 t) := tendsto_fst
      have hp : ∀ᶠ z in (𝓝 t) ×ˢ (𝓝[Ioo (0 : ℝ) 1] x), z.2 ∈ Ioo (0 : ℝ) 1 :=
        tendsto_snd.eventually self_mem_nhdsWithin
      rcases hx.1.eq_or_lt with h|h
      · subst x
        refine ⟨1, one_pos, ?_⟩
        have hn : 𝓝[Ioo (0 : ℝ) 1] 0 ≤ 𝓝[>] 0 := nhdsWithin_mono _ Ioo_subset_Ioi_self
        have hh := hne.mono_left (prod_mono le_rfl hn)
        filter_upwards [hh.eventually (Metric.ball_mem_nhds _ hk), hp,
          ha.eventually_const_lt ht0] with z hz hp' ha'
        rw [Real.dist_eq] at hz
        have hg := (rpow_pos_of_pos hp'.1 z.1).trans_le (power_le_gap ha' hr1 ⟨hp'.1.le,hp'.2⟩)
        unfold F
        apply le_trans _ (le_add_of_nonneg_right zero_le_one)
        rw [← mul_div_assoc, mul_one, le_div_iff₀ (by positivity), mul_comm,
          ← abs_of_pos (sq_pos_of_pos hg), ← abs_mul, abs_of_pos (sq_pos_of_pos hg),
          mul_sub, mul_one_div_cancel (sq_pos_of_pos hg).ne']
        exact hz.le
      obtain ⟨l, hl⟩ := slope_limit ht hr ⟨h,hx.2⟩
      have hx' := half_pos h
      refine ⟨|l| + 1 + 1 / (x/2)^2, by positivity, ?_⟩
      have hy : Tendsto Prod.snd ((𝓝 t) ×ˢ (𝓝[Ioo (0 : ℝ) 1] x)) (𝓝 x) :=
        tendsto_snd.mono_right nhdsWithin_le_nhds
      filter_upwards [hl.abs.eventually_lt_const (lt_add_one _), hp, ha.eventually_const_lt ht0,
        ha.eventually_lt_const ht.2, hy.eventually_const_lt (half_lt_self h)]
        with z hz hp' ha' ht' hy'
      have hg := (hy'.le.trans (self_le_rpow_of_le_one hp'.1.le hp'.2.le ht'.le)).trans
        (power_le_gap ha' hr1 ⟨hp'.1.le,hp'.2⟩)
      unfold F
      apply le_trans _ (le_add_of_nonneg_left (by positivity))
      apply (abs_sub _ _).trans
      rw [abs_of_nonneg (by positivity : 0 ≤ 1 / gap z.1 r z.2 ^ 2)]
      exact add_le_add hz.le (one_div_le_one_div_of_le (by positivity)
        (pow_le_pow_left₀ hx'.le hg 2))
    obtain ⟨C,hC,hF⟩ := hloc
    obtain ⟨A,hA,B,hB,hAB⟩ := eventually_prod_iff.mp hF
    obtain ⟨S,hS,hsub⟩ := mem_nhdsWithin_iff_exists_mem_nhds_inter.mp hB
    exact ⟨S, mem_nhdsWithin_of_mem_nhds hS, C, hC,
      hA.mono fun _ ha _ hp hs ↦ hAB ha (hsub ⟨hs,hp⟩)⟩
  obtain ⟨C,hC,hU⟩ := hu
  exact ⟨C,hC,hU.mono fun _ ha _ hp ↦ ha _ hp ⟨hp.1.le,hp.2.le⟩⟩

theorem fast_bound_wide (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) 1)
    (hne : Tendsto (fun z : ℝ × ℝ ↦ gap z.1 r z.2 ^ 2 * fastSlope r z)
      ((𝓝 t) ×ˢ (𝓝[>] (0 : ℝ))) (𝓝 1)) : FastSlopeBound t r :=
  fast_bound_closed ht ⟨hr.1, hr.2.le⟩ hne

theorem fast_bound (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2))
    (hne : Tendsto (fun z : ℝ × ℝ ↦ gap z.1 r z.2 ^ 2 * fastSlope r z)
      ((𝓝 t) ×ˢ (𝓝[>] (0 : ℝ))) (𝓝 1)) : FastSlopeBound t r :=
  fast_bound_wide ⟨ht.1.le, ht.2⟩ ⟨hr.1, by linarith [hr.2]⟩ hne

end Asymptotics.FKMLMixed
