module

public import Asymptotics.Families.FKMLJointLimit
public import Asymptotics.Families.FKMLJointGainLimit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Linearizing the shape equations at a global fit

The normalized score error may be small relative to one plus the size of
the fitted fluctuation. Invertibility and tightness of the linear prediction
then absorb this factor, so no root-n localization assumption is necessary.

## Deviations
The score expansion is a hypothesis. The endpoint gain comparison holds
without it and keeps the two shapes fixed at truth.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Face
namespace Asymptotics.FKMLJoint

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)

theorem global_fixed_gain (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    {Q : ℕ → Ω → Chart} (hm : ∀ n, AEMeasurable (Q n) P)
    (h : Maximizes (leftGaps s t r) Q) :
    Tendsto (fun i ↦ gainError s t r i.1 i.2 (toChart t r (Q i.1 i.2)).1.1
      (toChart t r (Q i.1 i.2)).1.2) (highProbability P) (𝓝 0) := by
  obtain ⟨S,hS,hmax⟩ := regular_max s ht hr h
  exact mle_gain_fixed s ht hr hS (fun n w ↦ toChart t r (Q n w))
    (fun n ↦ (measurable_toChart t r).comp_aemeasurable (hm n)) hmax

omit [IsProbabilityMeasure P] in
theorem influence_eq (s : IIDSample P unitLaw) (t r : ℝ) (n : ℕ) (w : Ω) :
    normalizedScore s (influence t r) n w =
      op (info t r)⁻¹ (normalizedScore s (central t r) n w) := by
  simp [normalizedScore,influence,map_smul,map_sum]

theorem inverse_info (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) (v : V) :
    op (info t r)⁻¹ (op (info t r) v) = v := by
  rw [← mul_apply_eq_comp, ← map_mul,
    Matrix.nonsing_inv_mul _ ((Matrix.isUnit_iff_isUnit_det _).mp (moments ht hr).posDef.isUnit),
    map_one]
  rfl

theorem linearize (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    {Y : ℕ → Ω → V}
    (he : ∀ ε : ℝ, 0 < ε → ∀ᶠ i in highProbability P,
      ‖normalizedScore s (central t r) i.1 i.2 - op (info t r) (Y i.1 i.2)‖ ≤
        ε * (1 + ‖Y i.1 i.2‖)) :
    TendstoInMeasure P (fun n w ↦ Y n w - normalizedScore s (influence t r) n w)
      atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro δ hδ
  simp only [sub_zero]
  have htight := boundedInProbability_of_limit (influence_clt s ht hr)
  suffices hh : ∀ᶠ i in highProbability P,
      ‖Y i.1 i.2 - normalizedScore s (influence t r) i.1 i.2‖ < δ by
    simpa only [not_lt] using highProbability_iff.mp hh
  apply highProbability_of_bounded htight
  intro R hR
  let A := op (info t r)⁻¹
  have hc : ContinuousAt (fun ε : ℝ ↦ ‖A‖ * ε * (1 + R + δ)) 0 := by fun_prop
  obtain ⟨ε,hε,hsmall⟩ := ((show ∀ᶠ x in 𝓝[>] (0:ℝ), 0 < x from self_mem_nhdsWithin).and
    (mem_nhdsWithin_of_mem_nhds (hc (Iio_mem_nhds
      (show ‖A‖ * 0 * (1 + R + δ) < δ by simpa using hδ))))).exists
  change ‖A‖ * ε * (1 + R + δ) < δ at hsmall
  change 0 < ε at hε
  filter_upwards [he ε hε] with i hi hR'
  let y := Y i.1 i.2
  let z := normalizedScore s (central t r) i.1 i.2
  rw [influence_eq] at hR' ⊢
  let D := ‖y - A z‖
  have hb : D ≤ ‖A‖ * ε * (1 + ‖y‖) := by
    have ha := (A.le_opNorm (z - op (info t r) y)).trans
      (mul_le_mul_of_nonneg_left hi (norm_nonneg A))
    rw [map_sub, show A (op (info t r) y) = y from inverse_info ht hr y,
      norm_sub_rev,← mul_assoc] at ha
    exact ha
  have hy : ‖y‖ ≤ D + R := (norm_le_norm_sub_add y (A z)).trans (add_le_add le_rfl hR')
  have ha : ‖A‖ * ε < 1 := by nlinarith [norm_nonneg A]
  change D < δ
  nlinarith [mul_le_mul_of_nonneg_left hy (show 0 ≤ ‖A‖ * ε by positivity)]

theorem joint_of_expansion (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    {Q : ℕ → Ω → Chart} (hm : ∀ n, AEMeasurable (Q n) P)
    (h : Maximizes (leftGaps s t r) Q)
    {Y : ℕ → Ω → V} (hy : ∀ n, AEMeasurable (Y n) P)
    (he : ∀ ε : ℝ, 0 < ε → ∀ᶠ i in highProbability P,
      ‖normalizedScore s (central t r) i.1 i.2 - op (info t r) (Y i.1 i.2)‖ ≤
        ε * (1 + ‖Y i.1 i.2‖)) :
    JointLimit t r P Q Y := by
  have hlim := global_influence s ht hr hm h
  have hsmall := linearize s ht hr he
  unfold JointLimit at hlim ⊢
  intro hQ hR hL hK
  dsimp only at hlim
  apply limit_of_sub_tendstoInMeasure hlim
  · exact fun n ↦ (hlim.forall_aemeasurable n).fst.prodMk (hy n)
  have h0 : TendstoInMeasure P (fun _ : ℕ ↦ fun _ ↦ (0 : ℝ × ℝ)) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp [hε.not_ge]
  have hh := pair_small h0 hsmall
  simpa only [Prod.mk_sub_mk,sub_self] using hh

end Asymptotics.FKMLJoint
