module

public import Asymptotics.Families.SkewTFaceJoint
public import Asymptotics.Face.SelectionChord

set_option linter.style.header false

/-! # Exact skew-normal selection from a single curvature bound

The inward direction is the last column of the inverse information.
Its score has a continuous centered normal limit. The full fit is
tight and both comparison steps are feasible near truth.

## Deviations

Finite nonzero slant. The probability and sign theorems are conditional
on the stated one-observation chord bound. The score limit and step
feasibility are unconditional under the model assumptions.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SkewTFace
open HalfSkewStudentConfine (D I selection density interior_subset density_interior)
open HalfNormalSelectionConfine (alpha)
open Singular.SkewNormal (directDomain density_pos)
open SkewNormalInterior (law)
open TwoPieceStudentRegular (V)
local notation "N" => SkewNormalInterior.V
local notation "f" => Singular.SkewNormal.density
noncomputable section
variable {p : N} {q : V}

open Twopiece3NormalDirect (domain ell truth truth_mem)
open Face Face.ExactSelection RealInnerProductSpace
open Supp3STDirectLip (local_feasible localRadius radius_pos expansion_nonsymmetric)
open SkewStudentNormalInformation (information score scoreMoments)
open scoped NNReal
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 4)
local notation "e" => EuclideanSpace.basisFun (Fin 4) ℝ 3
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {s : IIDSample P (law p)} {m : EstimatorSequence Ω V}

def inward (p : N) := op (information p)⁻¹ e

def decidingScore (s : IIDSample P (law p)) (n : ℕ) (ω : Ω) :=
  ⟪normalizedScore s (score p) n ω, inward p⟫

theorem inward_spec (hp : p ∈ directDomain) (ha : p 2 ≠ 0) :
    op (information p) (inward p) = e ∧ 0 < ⟪e, inward p⟫ := by
  have hM := (scoreMoments hp ha).posDef
  constructor
  · rw [inward,← mul_apply_eq_comp,← map_mul,Matrix.mul_nonsing_inv _
      ((Matrix.isUnit_iff_isUnit_det _).mp hM.isUnit),map_one]
    rfl
  rw [inward,Matrix.inner_toEuclideanCLM]
  have hv : e ≠ 0 := by simp
  simpa using (Matrix.posDef_inv_iff.mpr hM).dotProduct_mulVec_pos
    (show WithLp.ofLp e ≠ 0 from fun h ↦ hv (WithLp.ofLp_injective 2 h))

theorem score_limit (hp : p ∈ directDomain) (ha : p 2 ≠ 0) (s : IIDSample P (law p)) :
    ∃ σ : ℝ≥0, σ ≠ 0 ∧ TendstoInDistribution (decidingScore s) atTop id
      (fun _ ↦ P) (gaussianReal 0 σ) := by
  obtain ⟨hw,hj⟩ := inward_spec hp ha
  have hn := gaussian_information_coordinate
    (Matrix.posDef_inv_iff.mpr (scoreMoments hp ha).posDef).posSemidef e
  have ht := (expansion_nonsymmetric hp ha s).2.continuous_comp
    (show Continuous (fun z : V ↦ ⟪z, inward p⟫) by fun_prop)
  have he (z : V) : ⟪op (information p) z, inward p⟫ = ⟪e, z⟫ := by
    rw [(Chaining.faceInformation (scoreMoments hp ha).posDef).symmetric,hw]
  refine ⟨⟪e, inward p⟫.toNNReal,(Real.toNNReal_pos.mpr hj).ne',
    ht.forall_aemeasurable,aemeasurable_id,?_⟩
  simpa only [Function.comp_def,he,hn.map_eq,Measure.map_id] using! ht.tendsto

theorem feasible (hp : p ∈ directDomain) {w : V} (hw : 0 < ⟪e, w⟫)
    {R : ℝ} (hR : 0 < R) : ∃ ρ ∈ Ioc (0 : ℝ) R, Steps domain (truth p) e w ρ := by
  let ρ := min R (localRadius p / (1 + ‖w‖))
  have hρ : 0 < ρ := lt_min hR (div_pos (radius_pos hp) (by positivity))
  have hr : ρ * (1 + ‖w‖) ≤ localRadius p :=
    (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
  rw [EuclideanSpace.basisFun_inner] at hw
  refine ⟨ρ,⟨hρ,min_le_left _ _⟩,?_⟩
  intro q hq hd
  have hz : ⟪e, q - truth p⟫ = q 3 := by
    rw [EuclideanSpace.basisFun_inner,PiLp.sub_apply]
    exact sub_zero _
  rw [hz]
  refine ⟨hq.2.1,?_⟩
  intro a ha
  have hclose (u : ℝ) (hu : |u| ≤ a) : q + u • w ∈ Metric.closedBall (truth p) (localRadius p) := by
    rw [Metric.mem_closedBall,dist_eq_norm,add_sub_right_comm]
    rw [dist_eq_norm] at hd
    refine (norm_add_le _ _).trans ?_
    rw [norm_smul,Real.norm_eq_abs]
    exact (add_le_add hd.le (mul_le_mul_of_nonneg_right (hu.trans ha.2) (norm_nonneg _))).trans
      (by simpa only [mul_add,mul_one] using hr)
  constructor
  · exact local_feasible hp (hclose a (abs_of_pos ha.1).le)
      (add_nonneg hq.2.1 (mul_nonneg ha.1.le hw.le))
  intro hx
  let b := min a (q 3 / w 3)
  have hb : 0 < b := lt_min ha.1 (div_pos hx hw)
  have hb' : b ≤ a := min_le_left _ _
  refine ⟨b,⟨hb,hb'⟩,local_feasible hp ?_ ?_⟩
  · rw [sub_eq_add_neg,← neg_smul]
    exact hclose _ (by rw [abs_neg,abs_of_pos hb]; exact hb')
  exact sub_nonneg.mpr ((le_div_iff₀ hw).mp (min_le_right _ _))

def Curvature (p : N) :=
  ∃ R > 0, ∃ B : ℝ → ℝ, Measurable B ∧ Integrable B (law p) ∧
    Chord ell domain (truth p) e (inward p) R B

theorem decision (hp : p ∈ directDomain) (ha : p 2 ≠ 0)
    (hc : Curvature p) (hm : Choice univ s m) :
    (∀ᶠ i in highProbability P, m.estimate i.1 i.2 3 = 0 ↔ decidingScore s i.1 i.2 ≤ 0) ∧
    Tendsto (fun n ↦ P {ω | m.estimate n ω 3 = 0}) atTop (𝓝 (1 / 2)) := by
  obtain ⟨hw,hj⟩ := inward_spec hp ha
  obtain ⟨σ,hσ,hs⟩ := score_limit hp ha s
  let _ := nullSingletonClass_gaussianReal (μ := 0) hσ
  obtain ⟨R,hR,B,hB,hi,hc⟩ := hc
  obtain ⟨ρ,hr,hsteps⟩ := feasible hp hj hR
  obtain ⟨he,hu⟩ := expansion_nonsymmetric hp ha s
  have ht := full_max hp hm
  have hcons : Consistent P (reported m).estimate (truth p) := consistent hp (mem_univ _) hm
  let H := Chaining.faceInformation (scoreMoments hp ha).posDef
  have hb := bounded_of_peeling (truth_mem hp) H (boundedInProbability_of_limit hu) he
    (reported m) ht hcons
  have hch : Chord ell domain (truth p) e (inward p) ρ B :=
    fun q hq hd hv a h ↦ hc q hq (hd.trans_le hr.2) hv a ⟨h.1,h.2.trans hr.2⟩
  have h := chord_bridge H hw hj (uniform_of_peeling he) hb ht hcons hs
    (measure_singleton _) hr.1 hsteps hB hi hch
  have hh : ∀ᶠ i in highProbability P,
      m.estimate i.1 i.2 3 = 0 ↔ decidingScore s i.1 i.2 ≤ 0 := by
    filter_upwards [h] with i h'
    rw [EuclideanSpace.basisFun_inner,PiLp.sub_apply] at h'
    change m.estimate i.1 i.2 3 - 0 = 0 ↔ decidingScore s i.1 i.2 ≤ 0 at h'
    rwa [sub_zero] at h'
  exact ⟨hh,gaussian_probability hσ hs (B := fun n ↦ {ω | m.estimate n ω 3 = 0})
    (highProbability_iff.mp hh)⟩

end
end Asymptotics.SkewTFace
end
