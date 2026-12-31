module

public import Asymptotics.Families.FKMLRegularCone
import all Asymptotics.Families.FKMLRegularGlobal
import Asymptotics.Basic.RelativeArgmax
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Regular FKML maximum likelihood limits

## Deviations
Issue #114. The estimator is an a.e. measurable selection that eventually
maximizes the extended likelihood almost surely. Held values agree with truth.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLRegular

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {q : Chart} {b : Holds}

omit [IsProbabilityMeasure P] in
private theorem pathwise_comparison (s : IIDSample P unitLaw) (hq : q ∈ domain)
    (ha : q.2.1 ∈ Ico (-1 : ℝ) (1 / 2)) (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hK : q ∈ b.set) (z : ℕ → Ω → Chart)
    (hf : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, z n ω ∈ domain ∩ b.set ∧
      IsMaxOn (extendedTotal (observed s hq) logE n ω) (domain ∩ b.set) (z n ω))
    (R ε : ℝ) (hR : 0 < R) (he : 0 < ε) :
    ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ∀ v ∈ cone q b, ‖v‖ ≤ R →
      ‖√(n : ℝ) • offset q (z n ω)‖ ≤ R →
      Face.criterion (fisherOperator q) (normalizedScore s (scoreVector q.2.1 q.2.2) n ω)
        (√(n : ℝ) • offset q (z n ω)) ≤
      Face.criterion (fisherOperator q) (normalizedScore s (scoreVector q.2.1 q.2.2) n ω)
        v + ε := by
  filter_upwards [hf, fisher_expansion hq.1 ha hb s, all_regular_windows s hq.1 ha.2 hb.2]
    with ω hfit hLAN hwin
  filter_upwards [hfit, hLAN R hR _ (half_pos he), hwin R, recover ha hb hq.1 hK R,
    eventually_gt_atTop (0 : ℕ)] with n hn hl hw hd hn0 v hv hvR hxR
  let x := √(n : ℝ) • offset q (z n ω)
  have hx := scaled_mem hq hK hn.1 (Real.sqrt_nonneg (n : ℝ))
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn0
  have hxeq : move q ((√(n : ℝ))⁻¹ • x) = z n ω := by
    unfold x
    rw [inv_smul_smul₀ (by positivity), move_offset hq.1 hn.1.1]
  have hfinite (w : ScoreSpace) (hc : w ∈ cone q b) (hr : ‖w‖ ≤ R) :=
    hw ((√(n : ℝ))⁻¹ • w) (by
      rw [norm_smul, Real.norm_of_nonneg (by positivity), ← div_eq_inv_mul]
      exact div_le_div_of_nonneg_right hr (by positivity)) (hd w hc hr).1
  have hcomp := isMaxOn_iff.mp hn.2 _ (hd v hv hvR)
  rw [← hxeq, total_real (observed s hq) n ω _ (hfinite v hv hvR),
    total_real (observed s hq) n ω _ (hfinite x hx hxR), EReal.coe_le_coe_iff] at hcomp
  change (∑ i ∈ Finset.range n, logAt q (s.obs i ω) ((√(n : ℝ))⁻¹ • v)) ≤
    ∑ i ∈ Finset.range n, logAt q (s.obs i ω) ((√(n : ℝ))⁻¹ • x) at hcomp
  have h₁ := (abs_le.mp (hl x hxR)).2
  have h₂ := (abs_le.mp (hl v hvR)).1
  rw [Finset.sum_sub_distrib] at h₁ h₂
  unfold Face.criterion
  unfold x at hcomp h₁
  linarith only [hcomp, h₁, h₂]

/-- Simultaneous regular limit for all choices of held coordinates, including
one-sided free shapes on the lower edge of the shape square. -/
theorem regular_mle (s : IIDSample P unitLaw) (hq : q ∈ domain)
    (ha : q.2.1 ∈ Ico (-1 : ℝ) (1 / 2)) (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hK : q ∈ b.set) (z : ℕ → Ω → Chart)
    (hf : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, z n ω ∈ domain ∩ b.set ∧
      IsMaxOn (extendedTotal (observed s hq) logE n ω) (domain ∩ b.set) (z n ω))
    (hm : ∀ n, AEMeasurable (z n) P) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ √(n : ℝ) • offset q (z n ω) -
      optimizer b ha hb (normalizedScore s (scoreVector q.2.1 q.2.2) n ω)) atTop (fun _ ↦ 0) ∧
    TendstoInDistribution (fun (n : ℕ) ω ↦ √(n : ℝ) • offset q (z n ω)) atTop
      (optimizer b ha hb) (fun _ ↦ P) (multivariateGaussian 0 (information q.2.1 q.2.2)) := by
  let X := fun (n : ℕ) (ω : Ω) ↦ √(n : ℝ) • offset q (z n ω)
  let Y := fun n ω ↦ optimizer b ha hb (normalizedScore s (scoreVector q.2.1 q.2.2) n ω)
  have hclt := (vector_clt ha hb s).continuous_comp (optimizer_continuous ha hb b)
  have hx (n : ℕ) : AEMeasurable (X n) P :=
    (aemeasurable_const (b := √(n : ℝ))).smul ((offset_measurable q).comp_aemeasurable (hm n))
  have hy (n : ℕ) : AEMeasurable (Y n) P := hclt.forall_aemeasurable n
  have hxt : BoundedInProbability P X := restricted_mle_localization s hq ha hb hK z hm hf
  have hyt : BoundedInProbability P Y := boundedInProbability_of_limit hclt
  suffices H : TendstoInMeasure P (fun n ω ↦ X n ω - Y n ω) atTop (fun _ ↦ 0) from
    ⟨H, limit_of_sub_tendstoInMeasure hclt hx H⟩
  rw [tendstoInMeasure_iff_norm]
  intro ε he
  simp only [sub_zero]
  suffices hh : ∀ᶠ i in Face.highProbability P, ‖X i.1 i.2 - Y i.1 i.2‖ < ε by
    simpa only [not_lt] using Face.highProbability_iff.mp hh
  apply Face.highProbability_of_bounded hxt
  intro R hR
  apply Face.highProbability_of_bounded hyt
  intro T hT
  apply Face.highProbability_of_ae_imp (D := fun _ ↦ True) (Eventually.of_forall fun _ ↦ trivial)
  · intro n
    simp only [imp_iff_not_or, ofPred_or]
    exact (nullMeasurableSet_le (hy n).norm aemeasurable_const).compl.union
      ((nullMeasurableSet_le (hx n).norm aemeasurable_const).compl.union
        (nullMeasurableSet_lt ((hx n).sub (hy n)).norm aemeasurable_const))
  let H := fisherInfo ha hb
  have hpos := H.positive
  have hcmp := pathwise_comparison s hq ha hb hK z hf (max R T)
    (H.curvature / 4 * ε ^ 2) (by positivity) (by positivity)
  filter_upwards [hf, hcmp] with ω hw hω
  filter_upwards [hw, hω] with n hn hc _ hyT hxR
  obtain ⟨hyC, hymin⟩ := Face.argmax_spec (cone_closed q b) (cone_zero q b) H
    (normalizedScore s (scoreVector q.2.1 q.2.2) n ω)
  have hxC := scaled_mem hq hK hn.1 (Real.sqrt_nonneg (n : ℝ))
  have hg := Face.growth (cone_convex q b) H hyC hxC hymin
  have hc' := hc _ hyC (hyT.trans (le_max_right _ _)) (hxR.trans (le_max_left _ _))
  by_contra! hh
  have hle := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ he.le hh 2) hpos.le
  change H.curvature * ε ^ 2 ≤ H.curvature * ‖√(n : ℝ) • offset q (z n ω) -
    Face.argmax (cone_closed q b) (cone_zero q b) H
      (normalizedScore s (scoreVector q.2.1 q.2.2) n ω)‖ ^ 2 at hle
  linarith only [hc', hg, hle, mul_pos hpos (sq_pos_of_pos he)]

def allFree : Holds := ⟨none, none, none, none⟩

open Matrix in
theorem interior_optimizer (ha : q.2.1 ∈ Ioo (-1 : ℝ) (1 / 2))
    (hb : q.2.2 ∈ Ioo (-1 : ℝ) (1 / 2)) :
    optimizer allFree (Ioo_subset_Ico_self ha) (Ioo_subset_Ico_self hb) =
    ⇑(Matrix.toEuclideanCLM (𝕜 := ℝ) (information q.2.1 q.2.2)⁻¹) := by
  funext w
  let H := fisherInfo (q := q) (Ioo_subset_Ico_self ha) (Ioo_subset_Ico_self hb)
  let x := Matrix.toEuclideanCLM (𝕜 := ℝ) (information q.2.1 q.2.2)⁻¹ w
  have hx : x ∈ cone q allFree := by simp [cone, slot, allFree, ha.1.ne', hb.1.ne']
  have he : fisherOperator q x = w := by
    have hp := information_posDef (Ioo_subset_Ico_self ha) (Ioo_subset_Ico_self hb)
    unfold fisherOperator x
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv _ ((Matrix.isUnit_iff_isUnit_det _).mp hp.isUnit), map_one]
    rfl
  obtain ⟨hm, hmin⟩ := Face.argmax_spec (cone_closed q allFree) (cone_zero q allFree) H w
  refine Face.argmax_unique (cone_convex q allFree) H hm hx hmin (isMinOn_iff.mpr ?_)
  intro v _
  rw [← sub_nonneg, Face.criterion_projection H he]
  exact div_nonneg ((mul_nonneg H.positive.le (sq_nonneg _)).trans (H.lower _)) (by norm_num)

/-- Classical inverse-information law in standardized coordinates. -/
theorem interior_mle (s : IIDSample P unitLaw) (hq : q ∈ domain)
    (ha : q.2.1 ∈ Ioo (-1 : ℝ) (1 / 2)) (hb : q.2.2 ∈ Ioo (-1 : ℝ) (1 / 2))
    (z : ℕ → Ω → Chart) (hm : ∀ n, AEMeasurable (z n) P)
    (hf : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, z n ω ∈ domain ∧
      IsMaxOn (extendedTotal (observed s hq) logE n ω) domain (z n ω)) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ √(n : ℝ) • offset q (z n ω)) atTop id
      (fun _ ↦ P) (multivariateGaussian 0 (information q.2.1 q.2.2)⁻¹) := by
  have hu : allFree.set = univ := by
    ext
    simp [Holds.set, allFree, holds, allowed]
  have h := (regular_mle s hq (Ioo_subset_Ico_self ha) (Ioo_subset_Ico_self hb)
    (b := allFree) (by rw [hu]; exact mem_univ _) z (by simpa only [hu, inter_univ]) hm).1
  rw [interior_optimizer ha hb] at h
  exact limit_of_sub_tendstoInMeasure (inverse_clt (Ioo_subset_Ico_self ha)
    (Ioo_subset_Ico_self hb) s) (fun n ↦ (aemeasurable_const (b := √(n : ℝ))).smul
      ((offset_measurable q).comp_aemeasurable (hm n))) h

end Asymptotics.FKMLRegular
