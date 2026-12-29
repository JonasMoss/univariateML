module

public import Asymptotics.Families.FKMLMixedDrift
public import Asymptotics.Families.FKMLMixedPeak
public import Asymptotics.Basic.RelativeArgmax
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Absorption of small shifts by the FKML fractional score

Issue #142. The reciprocal secant at a deterministic positive shift
bounds the slope at every smaller feasible shift. This transfers the
almost sure drift estimate without any measurability assumption on H.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLMixed Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ico (1/2:ℝ) 1)

private def secant (t x h : ℝ) := (1/t-1)/(x*(x+h))

private theorem pole_diff {p h : ℝ} (hx : 0 < gap t 1 p) (hy : 0 < gap t 1 p+h) :
    poleTerm t 1 p h - basePole t 1 p = -h * secant t (gap t 1 p) h := by
  rw [basePole,poleTerm,poleTerm,add_zero,← mul_sub,sub_sub_sub_cancel_right,secant]
  rw [inv_sub_inv hy.ne' hx.ne']
  ring

include ht in
private theorem secant_lower {M : ℝ} (hM : 0 < M) :
    ∃ δ > (0:ℝ), ∀ᶠ i in highProbability P, M*i.1 ≤
      ∑ j ∈ Finset.range i.1, secant t ((rightGaps s 1 t).obs j i.2) δ := by
  have hr : (1:ℝ) ∈ Icc (-1:ℝ) 1 := ⟨by norm_num,le_rfl⟩
  have ht0 : 0 < t := by linarith [ht.1]
  have hb := sub_pos.mpr ((one_lt_div ht0).mpr ht.2)
  let u := orientedRight s
  obtain ⟨δ,hδ,h⟩ := pole_dominates_closed u ht hr hM
  refine ⟨δ,hδ,?_⟩
  refine highProbability_of_ae_imp (Eventually.of_forall (fun _ ↦ True.intro)) ?_ ?_
  · intro n
    have hm (j) := ((rightGaps s 1 t).law j).aemeasurable
    dsimp only
    apply nullMeasurableSet_le aemeasurable_const
    unfold secant
    fun_prop
  filter_upwards [h,FKMLRegular.sample_interior u] with w hw hu
  have hx (j : ℕ) : 0 < gap t 1 (u.obs j w) := (rpow_pos_of_pos (hu j).1 t).trans_le
    (power_le_gap ht0 hr ⟨(hu j).1.le,(hu j).2⟩)
  filter_upwards [hw] with n hn _
  have hh := hn δ (abs_of_pos hδ).le (fun j _ ↦ ⟨hx j,add_pos (hx j) hδ⟩)
  rw [abs_of_pos hδ] at hh
  apply le_of_mul_le_mul_right _ hδ
  apply hh.trans
  rw [Finset.sum_mul]
  refine Finset.sum_le_sum fun j _ ↦ ?_
  have hg : (rightGaps s 1 t).obs j w = gap t 1 (u.obs j w) := rfl
  have hj := hx j
  have hs : 0 < secant t (gap t 1 (u.obs j w)) δ := by unfold secant; positivity
  rw [hg,pole_diff hj (add_pos hj hδ),abs_mul,abs_neg,abs_of_pos hδ,abs_of_pos hs,mul_comm]

include ht in
theorem fractional_absorb_closed {H : ℕ → Ω → ℝ}
    (hH : Tendsto (fun i ↦ H i.1 i.2) (highProbability P) (𝓝 0))
    (hf : ∀ᶠ i in highProbability P,
      (i.1:ℝ)^t*H i.1 i.2 ∈ FKMLJoint.region t 1 (rightGaps s 1 t) i.1 i.2)
    {k : ℝ} (hk : 0 < k) :
    ∀ᶠ i in highProbability P, (i.1:ℝ)*|H i.1 i.2|/(i.1:ℝ)^t ≤
      k * |residualAt (rightGaps s 1 t) i.1 i.2 ((i.1:ℝ)^t*H i.1 i.2) -
        residualAt (rightGaps s 1 t) i.1 i.2 0| := by
  obtain ⟨δ,hδ,hd⟩ := secant_lower s ht (inv_pos.mpr hk)
  have ht0 : 0 < t := by linarith [ht.1]
  have hb := sub_pos.mpr ((one_lt_div ht0).mpr ht.2)
  filter_upwards [hf,hd,hH.eventually (ge_mem_nhds hδ),highProbability_atTop P
    (eventually_gt_atTop 0)] with i hw hl hh hn
  let p := fun j ↦ (orientedRight s).obs j i.2
  let d := fun j ↦ gap t 1 (p j)
  let h := H i.1 i.2
  have hg (j : ℕ) : (rightGaps s 1 t).obs j i.2 = gap t 1 (p j) := rfl
  have hx (j : ℕ) : 0 < d j := by
    have hu : p j ∈ Ioo (0:ℝ) 1 := ⟨sub_pos.mpr (inside_mem _).2,sub_lt_self _ (inside_mem _).1⟩
    exact (rpow_pos_of_pos hu.1 _).trans_le
      (power_le_gap ht0 ⟨by norm_num,le_rfl⟩ ⟨hu.1.le,hu.2⟩)
  have ha := rpow_pos_of_pos (Nat.cast_pos.mpr hn : 0 < (i.1:ℝ)) t
  have hy (j) (hj : j ∈ Finset.range i.1) : 0 < d j + h := by
    have he := hw j (Finset.mem_range.mp hj)
    rw [rate,← mul_add] at he
    exact pos_of_mul_pos_right he ha.le
  have hl' : k⁻¹ * i.1 ≤ ∑ j ∈ Finset.range i.1, secant t (d j) h := by
    apply hl.trans
    refine Finset.sum_le_sum fun j hj ↦ ?_
    exact div_le_div_of_nonneg_left hb.le (mul_pos (hx j) (hy j hj))
      (mul_le_mul_of_nonneg_left (add_le_add_right hh _) (hx j).le)
  have he : (∑ j ∈ Finset.range i.1, (poleTerm t 1 (p j) h - poleTerm t 1 (p j) 0)) =
      -h * ∑ j ∈ Finset.range i.1, secant t (d j) h := by
    rw [Finset.mul_sum]
    exact Finset.sum_congr rfl fun j hj ↦ pole_diff (hx j) (hy j hj)
  unfold residualAt
  rw [score_identity _ hn _ _ hg,score_identity _ hn _ 0 hg,mul_div_cancel_left₀ _ ha.ne',
    zero_div,← sub_div,← Finset.sum_sub_distrib,he,abs_div,abs_of_pos ha,← mul_div_assoc]
  apply div_le_div_of_nonneg_right _ ha.le
  rw [abs_mul,abs_neg,← inv_mul_le_iff₀ hk,← mul_assoc,mul_comm |h|]
  exact mul_le_mul_of_nonneg_right (hl'.trans (le_abs_self _)) (abs_nonneg _)

end Asymptotics.FKMLContact
