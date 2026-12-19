module

public import Asymptotics.Families.GB2CubicWidthLaw
public import Asymptotics.Face.Exponential
public import Asymptotics.Basic.RelativeArgmax

set_option linter.style.header false

/-! # Quadratic comparison at the fitted GB2 width

Compare the winning regular vector with the inverse information
update at the same width. The entire smoothing term cancels.
At zero width the same comparison identifies the gain of the
refitted sharp model over truth.

## Deviations

The coordinates are the centered log join and the two relative
rates. The estimates below are deterministic on a common event.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift SgedSubunit Face
noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {A B : ℝ}

def update (A B : ℝ) :=
  Matrix.toEuclideanCLM (𝕜 := ℝ) (fixedInformation (sharpModel A B))⁻¹

def sharpGain (A B : ℝ) (v : Triple) := ⟪v, update A B v⟫ / 2

open Matrix in
theorem info_update (hA : 0 < A) (hB : 0 < B) (v : Triple) :
    info A B (update A B v) = v := by
  have h := (fixedInformation_posDef (sharp_mem hA hB) (by norm_num [sharpModel])).isUnit
  unfold info update
  rw [← mul_apply_eq_comp,← map_mul,
    Matrix.mul_nonsing_inv _ ((Matrix.isUnit_iff_isUnit_det _).mp h),map_one]
  rfl

def shift (n : ℕ) (q : Triple) := sqrt (n : ℝ) • (q - center)
def trial (n : ℕ) (v : Triple) := center + (sqrt (n : ℝ))⁻¹ • v

theorem shift_trial {n : ℕ} (hn : 0 < n) (v : Triple) : shift n (trial n v) = v := by
  rw [shift,trial,add_sub_cancel_left,smul_inv_smul₀ (by positivity : sqrt (n : ℝ) ≠ 0)]

theorem trial_local {M : ℝ} :
    ∀ᶠ n : ℕ in atTop, ∀ v : Triple, ‖v‖ ≤ M →
      trial n v ∈ fixedRateDomain ∧ ‖trial n v - center‖ ≤ M / sqrt (n : ℝ) := by
  have ho : IsOpen fixedRateDomain := (fixedPoint (sharpModel 1 1)).isOpen_domain
  have hc : center ∈ fixedRateDomain := fixedTruth_mem (sharpModel 1 1)
  obtain ⟨δ,hδ,hb⟩ := Metric.mem_nhds_iff.mp (ho.mem_nhds hc)
  have ht : Tendsto (fun n : ℕ ↦ M / sqrt (n : ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  filter_upwards [ht.eventually (gt_mem_nhds hδ)] with n hn v hv
  have h : ‖trial n v - center‖ ≤ M / sqrt (n : ℝ) := by
    rw [trial,add_sub_cancel_left,norm_smul,Real.norm_of_nonneg (by positivity),← div_eq_inv_mul]
    exact div_le_div_of_nonneg_right hv (sqrt_nonneg _)
  exact ⟨hb (Metric.mem_ball.mpr (by rw [dist_eq_norm]; exact h.trans_lt hn)),h⟩

def linearFit (s : IIDSample P (law A B)) (n : ℕ) (ω : Ω) :=
  update A B (normalizedScore s (score A B) n ω)

theorem quadratic_gap (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B)) :
    ∃ k > (0 : ℝ), ∀ n ω q, k * ‖shift n q - linearFit s n ω‖ ^ 2 ≤
      sharpGain A B (normalizedScore s (score A B) n ω) - quad s n ω q := by
  let H : Information (info A B) :=
    matrixInformation (fixedInformation_posDef (sharp_mem hA hB) (by norm_num [sharpModel]))
  refine ⟨H.curvature / 2,half_pos H.positive,?_⟩
  intro n ω q
  let v := normalizedScore s (score A B) n ω
  have h := ambient_growth H (info_update hA hB v) (shift n q)
  rw [criterion,criterion,info_update hA hB] at h
  change _ ≤ ⟪v,update A B v⟫ / 2 -
    (⟪v,shift n q⟫ - ⟪info A B (shift n q),shift n q⟫ / 2)
  exact h.trans_eq (by ring)

theorem quad_trial (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B))
    {n : ℕ} (hn : 0 < n) (ω : Ω) :
    quad s n ω (trial n (linearFit s n ω)) = sharpGain A B (normalizedScore s (score A B) n ω) := by
  let v := normalizedScore s (score A B) n ω
  let a := shift n (trial n (linearFit s n ω))
  change ⟪v,a⟫ - ⟪info A B a,a⟫ / 2 = ⟪v,update A B v⟫ / 2
  rw [show a = update A B v from shift_trial hn _,info_update hA hB]
  ring

end
end Asymptotics.GB2Cubic
end
