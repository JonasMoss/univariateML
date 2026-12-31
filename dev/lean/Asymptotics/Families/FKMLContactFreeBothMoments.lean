module

public import Asymptotics.Families.FKMLContactFreeHessian
public import Asymptotics.Families.FKMLContactLeftInformation
public import Asymptotics.Families.FKMLContactGapFastScore
import Mathlib.Tactic

set_option linter.style.header false

/-! # Gaussian score vector at a free FKML contact, issue #142

Both score coordinates refer to shape variations with endpoints fixed.
In the probability variable they coincide with the contact score and
the reflected fast shape score, respectively.
-/

public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint
namespace Asymptotics.FKMLContact

variable {t : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem both_moments (ht : t ∈ Ico (1/2:ℝ) 1) :
    ScoreMoments unitLaw (central 1 t) (info 1 t) := by
  apply ScoreMoments.of_projections (measurable_central 1 t)
  · intro v
    simp only [projection]
    exact joint_projection_memLp ht (v 0,v 1)
  · intro v
    have hi := (joint_memLp ht).integrable one_le_two
    simp only [projection]
    rw [integral_add (hi.fst.const_mul _) (hi.snd.const_mul _),
      integral_const_mul,integral_const_mul,← fst_integral hi,← snd_integral hi,
      contact_score_mean ht]
    simp
  intro v hv
  by_contra h
  have hn : (v 0,v 1) ≠ (0 : ℝ × ℝ) := by
    intro he
    apply h
    ext i
    fin_cases i
    · exact congrArg Prod.fst he
    · exact congrArg Prod.snd he
  apply (joint_information_pos ht hn).ne'
  rw [← integral_zero (μ := unitLaw) (G := ℝ)]
  apply integral_congr_ae
  filter_upwards [hv] with x hx
  simp only [← projection, hx, sq, mul_zero]

theorem both_score_eq (ht : 0 < t) {p : ℝ} (hp : p ∈ Ioo (0:ℝ) 1) :
    score 1 t p = (J t p, Fast.S t p) := by
  rw [score,J_component ht hp, Fast.S,
    Fast.component_eq t (show 1-p ∈ Ioc (0:ℝ) 1 from ⟨sub_pos.mpr hp.2,sub_le_self _ hp.1.le⟩)]

theorem both_score_sum (s : IIDSample P unitLaw) (ht : 0 < t) :
    ∀ᵐ w ∂P, ∀ n, normalizedScore s (central 1 t) n w =
      vec (normalizedScore s (J t) n w, normalizedScore s (Fast.S t) n w) := by
  filter_upwards [FKMLRegular.sample_interior s] with w hw n
  ext i
  fin_cases i <;> simp [normalizedScore,central,fun j ↦ both_score_eq ht (hw j),vec]

theorem both_clt [IsProbabilityMeasure P] (s : IIDSample P unitLaw) (ht : t ∈ Ico (1/2:ℝ) 1) :
    TendstoInDistribution (normalizedScore s (central 1 t)) atTop id (fun _ ↦ P)
      (multivariateGaussian 0 (info 1 t)) :=
  (both_moments ht).clt s

end Asymptotics.FKMLContact
