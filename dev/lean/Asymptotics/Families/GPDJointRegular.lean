module

public import Asymptotics.Families.GPDLogMajorant
public import Asymptotics.Families.GPDSeamMajorant

set_option linter.style.header false

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.Endpoint.GPDJoint

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem negative_chart_parameters {σ ξ : ℝ} (hs : 0<σ) (hξ : ξ<0) :
    unchart (-σ/ξ) (-1/ξ)=(σ,ξ) := by
  apply Prod.ext
  · change (-σ/ξ)/(-1/ξ)=σ
    field_simp [hξ.ne]
  · change -1/(-1/ξ)=ξ
    simp

private noncomputable def regularConclusion (m : EstimatorSequence Ω (ℝ×ℝ)) (p : ℝ×ℝ) : Prop :=
  Consistent P m.estimate p ∧
    Efficient P (fun n w ↦ Lomax.report (m.estimate n w)) (Lomax.report p)
      (reportedInformation p.1 p.2)

private theorem negative_chart_exists {p : ℝ×ℝ} (hp : 0<p.1) (hξ : -1/2<p.2)
    (hn : p.2<0) : ∃ c α, 0<c ∧ 2<α ∧ p=unchart c α := by
  refine ⟨-p.1/p.2,-1/p.2,div_pos_of_neg_of_neg (neg_neg_of_pos hp) hn,?_,?_⟩
  · exact (lt_div_iff_of_neg hn).mpr (by linarith)
  · exact (negative_chart_parameters hp hn).symm

private theorem negative_joint_reported {p : ℝ×ℝ} (hp : 0<p.1) (hξ : -1/2<p.2)
    (hn : p.2<0) (s : IIDSample P (fittedLaw p)) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : ProductFitsInProbability s fitDomain m) : regularConclusion (P:=P) m p := by
  obtain ⟨c,α,hc,ha,rfl⟩ := negative_chart_exists hp hξ hn
  exact negative_joint_mle_limit hc ha s m hm

/-- At every regular truth with held threshold, the full-domain GPD
maximum has a joint Gaussian limit in reported (scale, shape) coordinates.
The fitted competitors may cross the exponential seam and their support
need not contain the truth support. -/
theorem joint_regular_mle_limit {σ ξ : ℝ} (hs : 0<σ) (hξ : -1/2<ξ)
    (s : IIDSample P (fittedLaw (σ,ξ))) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : ProductFitsInProbability s fitDomain m) :
    Consistent P m.estimate (σ,ξ) ∧
      Efficient P (fun n w ↦ Lomax.report (m.estimate n w)) (Lomax.report (σ,ξ))
        (reportedInformation σ ξ) := by
  rcases lt_trichotomy ξ 0 with hneg|rfl|hpos
  · exact negative_joint_reported hs hξ hneg s m hm
  · exact seam_joint_mle_limit hs s m hm
  · have hh := positive_joint_mle_limit (p:=(σ,ξ)) ⟨hs,hpos⟩ s m hm
    rw [positiveInformation_eq (p:=(σ,ξ)) ⟨hs,hpos⟩] at hh
    exact hh

end Asymptotics.Endpoint.GPDJoint
