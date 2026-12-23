module

public import Asymptotics.Families.FKMLProfileFit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Shape gain under asymptotic projection

The projected influence is orthogonal in the information metric to the
discarded directions. Tightness allows replacing it by the fitted
fluctuation inside the shape gain.

## Deviations
Projection accuracy, tightness and the score expansion are inputs.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Face
open Asymptotics.FKMLGlobal Asymptotics.Endpoint
namespace Asymptotics.FKMLHeld

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {s : IIDSample P unitLaw} {Q : ℕ → Ω → Chart} {d : Pair}
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)

private theorem projection_error (ht : t ∈ Frac) (hr : r ∈ Frac) (d : Pair)
    (z v : V) {R B : ℝ} (hv : ‖v‖ ≤ R)
    (hb : ‖z - op (info t r) (FKMLProfile.projectScore t r d z)‖ ≤ B) :
    |⟪z,v⟫ - ⟪op (info t r) v,v⟫| ≤
      (B + ‖op (info t r)‖ * R) * ‖v - FKMLProfile.projectScore t r d z‖ := by
  let J := op (info t r)
  let y := FKMLProfile.projectScore t r d z
  have ho : ⟪z - J y,y⟫ = 0 := by
    have h : ⟪z - J y,vec d⟫ = 0 := FKMLProfile.project_orthogonal ht hr d z
    conv_rhs => rw [← mul_zero (⟪z,vec d⟫ / ⟪J (vec d),vec d⟫), ← h]
    exact real_inner_smul_right _ _ _
  have h₁ := (abs_real_inner_le_norm (z - J y) (v - y)).trans
    (mul_le_mul_of_nonneg_right hb (norm_nonneg _))
  have h₂ := (abs_real_inner_le_norm (J (v - y)) v).trans
    (mul_le_mul (J.le_opNorm _) hv (norm_nonneg _) (by positivity))
  rw [inner_sub_right,ho,sub_zero,inner_sub_left] at h₁
  rw [map_sub,inner_sub_left] at h₂
  change |⟪z,v⟫ - ⟪J v,v⟫| ≤ (B + ‖J‖ * R) * ‖v - y‖
  change |⟪z,v⟫ - ⟪J y,v⟫| ≤ B * ‖v - y‖ at h₁
  rw [abs_le]
  constructor <;> linarith only [(abs_le.mp h₁).1,(abs_le.mp h₁).2,
    (abs_le.mp h₂).1,(abs_le.mp h₂).2]

theorem shape_gain (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hlim : Tendsto (fun i ↦ toChart t r (Q i.1 i.2)) (highProbability P) (𝓝 (truth t r)))
    (hc : ∀ᶠ i in highProbability P, likelihood s t r i.1 i.2 (truth t r) ≤
      likelihood s t r i.1 i.2 (toChart t r (Q i.1 i.2)))
    (htight : BoundedInProbability P (fluctuation t r Q))
    (hl : TendstoInMeasure P (fun n w ↦ fluctuation t r Q n w -
      FKMLProfile.project t r d (normalizedScore s (influence t r) n w)) atTop (fun _ ↦ 0))
    (he : ScoreExpansion s t r Q) :
    Tendsto (fun i ↦ shapeGain s t r i.1 i.2 (toChart t r (Q i.1 i.2)) -
      quadratic t r (fluctuation t r Q i.1 i.2)) (highProbability P) (𝓝 0) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  let J := op (info t r)
  have hb := boundedInProbability_of_limit ((influence_clt s ht hr).continuous_comp
    (J.continuous.sub (J.continuous.comp (FKMLProfile.continuous_project t r d))))
  rw [Metric.tendsto_nhds]
  intro δ hδ
  apply highProbability_of_bounded htight
  intro R hR
  apply highProbability_of_bounded hb
  intro B hB
  let ε := δ / (4 * (1 + R) * R)
  have hε : 0 < ε := by unfold ε; positivity
  have herr := (highProbability_tendsto hl).norm.const_mul (B + ‖J‖ * R)
  rw [norm_zero,mul_zero] at herr
  filter_upwards [hc,he ε hε,herr.eventually (gt_mem_nhds (half_pos hδ)),
    hlim.eventually (localSet_mem ht hr),highProbability_atTop P (eventually_gt_atTop 0)]
    with i hi hs ha hq hn hz hv
  rw [Real.dist_eq,sub_zero]
  have hf := supported ht0 hr0 s hi
  let v := fluctuation t r Q i.1 i.2
  let Z := normalizedScore s (central t r) i.1 i.2
  let L := shapeGain s t r i.1 i.2 (toChart t r (Q i.1 i.2))
  have h1 : |L - (⟪Z,v⟫ - quadratic t r v)| ≤ ε * (1 + ‖v‖) * ‖v‖ :=
    shape_gain_taylor s ht0 hr0 hq hf hn hs
  let X := normalizedScore s (influence t r) i.1 i.2
  have hx : J X = Z := by
    unfold X J
    rw [influence_eq,FKMLProfile.info_inverse ht hr]
  change ‖J X - J (FKMLProfile.projectScore t r d (J X))‖ ≤ B at hz
  change (B + ‖J‖ * R) * ‖v - FKMLProfile.projectScore t r d (J X)‖ < δ / 2 at ha
  rw [hx] at hz ha
  have h2 := (projection_error ht hr d Z v hv hz).trans_lt ha
  have h3 : ε * (1 + ‖v‖) * ‖v‖ ≤ ε * (1 + R) * R := by
    change ‖v‖ ≤ R at hv
    gcongr
  have h4 : ε * (1 + R) * R = δ / 4 := by unfold ε; field_simp
  change |L - quadratic t r v| < δ
  unfold quadratic at h1 ⊢
  rw [abs_lt]
  constructor <;> linarith only [(abs_le.mp h1).1,(abs_le.mp h1).2,
    (abs_lt.mp h2).1,(abs_lt.mp h2).2,h3,h4,hδ]

end Asymptotics.FKMLHeld
