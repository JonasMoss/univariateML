module

public import Asymptotics.Families.GenBetaGammaExpansion
public import Asymptotics.Families.GenBetaGammaReport
public import Asymptotics.Families.GenBetaGammaDensity
public import Asymptotics.Families.GenBetaGammaExist

set_option linter.style.header false

/-! # Nested fits on a gamma-face neighborhood

Both masks use one score. Holding the upper shape fixes its
displacement to zero. The comparison fit also fixes squared power.

## Deviations

At this stage maximization is on a closed ball inside the chart.
The limit theorem assumes consistency and a nonunit upper shape.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaGamma
noncomputable section

open ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal
open GenBetaGammaScore (V raw score information)
open GenBetaGammaFaceChart (correction)
variable {q r : ℝ} {h : V}
local notation "μ" => gammaMeasure q r

open GenBetaGammaScore (scoreMoments)
local notation "J" => Matrix.toEuclideanCLM (𝕜 := ℝ) (information q r)

open Face
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "L" => ell q r
local notation "S" => score q r

def cone (held restricted : Bool) : Set V :=
  {v | 0 ≤ v 2 ∧ (held = true → v 1 = 0) ∧ (restricted = true → v 2 = 0)}

def window (held restricted : Bool) (R : ℝ) :=
  Metric.closedBall (0 : V) R ∩ cone held restricted

variable {held restricted : Bool} {R : ℝ}

theorem cone_closed (held restricted : Bool) : IsClosed (cone held restricted) := by
  have he (i : Fin 3) : IsClosed {v : V | v i = 0} :=
    isClosed_eq (PiLp.continuous_apply 2 _ _) continuous_const
  have hp : IsClosed {v : V | 0 ≤ v 2} :=
    isClosed_le continuous_const (PiLp.continuous_apply 2 _ _)
  have hf (b : Bool) (i : Fin 3) : IsClosed {v : V | b = true → v i = 0} := by
    cases b <;> simp [he]
  exact hp.inter ((hf held 1).inter (hf restricted 2))

theorem cone_convex (held restricted : Bool) : Convex ℝ (cone held restricted) := by
  intro x hx y hy a b ha hb _
  refine ⟨add_nonneg (mul_nonneg ha hx.1) (mul_nonneg hb hy.1), ?_, ?_⟩
  · intro he
    simp [hx.2.1 he, hy.2.1 he]
  intro he
  simp [hx.2.2 he, hy.2.2 he]

theorem cone_smul (hc : h ∈ cone held restricted) {a : ℝ} (ha : 0 ≤ a) :
    a • h ∈ cone held restricted := by
  refine ⟨mul_nonneg ha hc.1, ?_, ?_⟩
  · intro he
    simp [hc.2.1 he]
  intro he
  simp [hc.2.2 he]

theorem window_zero (hR : 0 < R) : (0 : V) ∈ window held restricted R := by
  simp [window, cone, hR.le]

theorem window_convex (held restricted : Bool) (R : ℝ) : Convex ℝ (window held restricted R) :=
  (convex_closedBall _ _).inter (cone_convex _ _)

theorem window_tangent (held restricted : Bool) (hR : 0 < R) :
    tangent (window held restricted R) 0 = cone held restricted := by
  apply Subset.antisymm
  · apply closure_minimal _ (cone_closed _ _)
    intro x hx
    obtain ⟨n, hn⟩ := mem_iUnion.mp hx
    have hc : localMap 0 n x ∈ cone held restricted := hn.2
    rw [localMap_apply, zero_add] at hc
    simpa only [smul_inv_smul₀ (scale_pos n).ne'] using cone_smul hc (scale_pos n).le
  intro x hx
  have ht : Tendsto (fun n : ℕ ↦ (√(n : ℝ))⁻¹ * ‖x‖) atTop (𝓝 0) := by
    simpa using (tendsto_inv_atTop_zero.comp
      (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)).mul_const ‖x‖
  obtain ⟨n, hn, hu⟩ := ((eventually_gt_atTop (0 : ℕ)).and
    (ht.eventually (gt_mem_nhds hR))).exists
  apply local_subset_tangent _ _ n
  change localMap _ _ x ∈ window _ _ _
  rw [localMap_apply, zero_add]
  refine ⟨?_, cone_smul hx (inv_nonneg.mpr (scale_pos n).le)⟩
  rw [Metric.mem_closedBall, dist_zero_right, norm_smul,
    Real.norm_of_nonneg (inv_nonneg.mpr (scale_pos n).le), scale_eq hn]
  exact hu.le

theorem window_sub (held : Bool) (R : ℝ) :
    window held true R ⊆ window held false R :=
  fun _ hh ↦ ⟨hh.1, hh.2.1, hh.2.2.1, fun he ↦ by cases he⟩

theorem window_space (held restricted : Bool) (R : ℝ) :
    window held restricted R ⊆ space := fun _ hh ↦ hh.2.1

theorem window_valid {T : ℝ} (ht : Metric.closedBall 0 T ∩ space ⊆ trialDomain q r)
    (hl : R ≤ T) : window held restricted R ⊆ trialDomain q r :=
  fun _ hv ↦ ht ⟨Metric.closedBall_subset_closedBall hl hv.1, hv.2.1⟩

end
end Asymptotics.GenBetaGamma
end
