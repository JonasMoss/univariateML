module

public import Asymptotics.Families.FKMLJointScore
public import Asymptotics.Basic.ScoreNorm
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Gaussian shape score and inverse information

Use Euclidean coordinates for the two derivatives at fixed endpoints.
The scalar projection identities give a nonsingular information matrix
and a Gaussian law for the linearized shape estimator.

## Deviations
The linearized estimator is a sum of influences evaluated at truth.
Identifying it with fitted shape fluctuations requires another argument.
-/

@[expose] public section
noncomputable section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional
namespace Asymptotics.FKMLJoint

abbrev V := EuclideanSpace ℝ (Fin 2)

def vec (x : ℝ × ℝ) : V := WithLp.toLp 2 ![x.1,x.2]

def central (t r u : ℝ) := vec (score t r u)

def info (t r : ℝ) := scoreCovariance unitLaw (central t r)

def influence (t r u : ℝ) := Matrix.toEuclideanCLM (𝕜 := ℝ) (info t r)⁻¹ (central t r u)

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem measurable_central (t r : ℝ) : Measurable (central t r) := by
  have hv : Continuous vec := by
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
    apply continuous_pi
    intro i
    fin_cases i <;> simp [continuous_fst,continuous_snd]
  exact hv.measurable.comp (measurable_score t r)

theorem projection (t r u : ℝ) (v : V) :
    ⟪central t r u,v⟫ = v 0 * (score t r u).1 + v 1 * (score t r u).2 := by
  simp [central,vec,PiLp.inner_apply,Fin.sum_univ_two,RCLike.inner_apply,mul_comm]

theorem moments_closed (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (1 / 2 : ℝ) 1) :
    ScoreMoments unitLaw (central t r) (info t r) := by
  apply ScoreMoments.of_projections (measurable_central t r)
  · intro v
    simp only [projection]
    exact projected_memLp_closed ht hr (v 0,v 1)
  · intro v
    have hi := (score_memLp_closed ht hr).integrable (by norm_num)
    have h1 := fst_integral hi
    have h2 := snd_integral hi
    simp only [projection]
    rw [integral_add (hi.fst.const_mul _) (hi.snd.const_mul _),
      integral_const_mul,integral_const_mul,← h1,← h2,score_mean_closed ht hr]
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
  apply (information_pos_closed ht hr hn).ne'
  rw [← integral_zero (μ := unitLaw) (G := ℝ)]
  apply integral_congr_ae
  filter_upwards [hv] with x hx
  simp only [← projection, hx, sq, mul_zero]

theorem influence_clt_closed (s : IIDSample P unitLaw)
    (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (1 / 2 : ℝ) 1) :
    TendstoInDistribution (normalizedScore s (influence t r)) atTop id (fun _ ↦ P)
      (multivariateGaussian 0 (info t r)⁻¹) := by
  have h := (moments_closed ht hr).inverse_information_clt s
  refine h.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp [normalizedScore,influence,map_smul,map_sum]

theorem influence_memLp_closed (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (1 / 2 : ℝ) 1) :
    MemLp (influence t r) 2 unitLaw :=
  (Matrix.toEuclideanCLM (𝕜 := ℝ) (info t r)⁻¹).comp_memLp' (moments_closed ht hr).memLp

theorem moments (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) :
    ScoreMoments unitLaw (central t r) (info t r) :=
  moments_closed ⟨ht.1.le, ht.2⟩ ⟨hr.1.le, hr.2⟩

theorem influence_clt (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) :
    TendstoInDistribution (normalizedScore s (influence t r)) atTop id (fun _ ↦ P)
      (multivariateGaussian 0 (info t r)⁻¹) :=
  influence_clt_closed s ⟨ht.1.le, ht.2⟩ ⟨hr.1.le, hr.2⟩

theorem influence_memLp (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) :
    MemLp (influence t r) 2 unitLaw :=
  influence_memLp_closed ⟨ht.1.le, ht.2⟩ ⟨hr.1.le, hr.2⟩

end Asymptotics.FKMLJoint
