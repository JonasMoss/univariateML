module

public import Asymptotics.Families.TwoPieceStudentExpectation
public import Asymptotics.Families.TwoPieceStudentConfine
import all Asymptotics.Families.FiniteNear
public import Asymptotics.Families.RelativeScoreHeld

set_option linter.style.header false

/-! # Two-piece Student exact and near likelihood limits -/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
namespace Asymptotics.TwoPieceStudentRegular

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

def parameter (p : V) (hp : p∈domain) : InteriorPoint V :=
  ⟨domain,domain_open,p,hp⟩

noncomputable def relativeLikelihood {p : V} (hp : p∈domain) :
    RelativeScoreLLN.LocalData (law p) (parameter p hp) logDensity gradient (fun x ↦ hessian x p) := by
  classical
  -- Build the witness using choice from the explicit joint envelopes.
  apply Classical.choice
  obtain ⟨r,hr,hball,a,b,C,B,hC,hB,hb,hab,hD,hE,hL⟩ := joint_envelopes hp
  refine ⟨{
    radius := r
    radius_pos := hr
    ball_subset := hball
    deriv_log := fun x q hq ↦ log_deriv x (hball hq)
    continuous_score := ?_
    measurable_score := fun q hq ↦ gradient_measurable (hball hq)
    measurable_hessian := hessian_measurable hp
    integrable_hessian := hessian_integrable hp
    deriv_score_ae := ?_
    envelope := fun x ↦ B*StudentSmallDf.weight b x
    integrable_envelope := (weight_integrable hp hC (b:=b) (by linarith)
      (fun x ↦ hD x p (Metric.mem_closedBall_self hr.le))).const_mul B
    bound := ae_of_all _ fun x q hq ↦ hL x q p hq (Metric.mem_closedBall_self hr.le) }⟩
  · intro x
    exact (gradient_joint.comp (continuousOn_const.prodMk continuousOn_id)
      (fun q hq ↦ ⟨mem_univ _,hball hq⟩))
  · exact (ae_off_join hp (μ:=law p) (fun x ↦ (law_null_iff hp _).2 (measure_singleton x))).mono
      (fun x hx ↦ gradient_deriv x hp hx)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem consistent_near {p : V} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    {slack : ℕ → Ω → ℝ} (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {w | ¬ (m.estimate n w ∈ domain ∧
      meanGap sample logDensity p n w (m.estimate n w) ≤ slack n w)}) atTop (𝓝 0)) :
    Consistent P m.estimate p := by
  apply consistent_of_positive_excludes m (K := domain) _ _ hs hfit
  · refine ⟨1,one_pos,fun _ ↦ univ,?_,?_⟩
    · simp
    · simp
  · intro ε hε
    obtain ⟨δ,hδ,h⟩ := excludes_outside_ball hp sample hε
    exact ⟨δ,hδ,h.mono (fun q hq ↦ ⟨hq.1,fun hh ↦ not_lt_of_ge hq.2 (Metric.mem_ball.mp hh)⟩) le_rfl⟩

theorem near_mle_consistent {p : V} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : FiniteNear.NearMaximizes sample logDensity domain m) :
    Consistent P m.estimate p := by
  apply consistent_near hp sample m (slack := fun n _ ↦ (n:ℝ)⁻¹)
  · rw [tendstoInMeasure_iff_dist]
    intro ε hε
    have ht : Tendsto (fun n : ℕ ↦ (n:ℝ)⁻¹) atTop (𝓝 0) :=
      tendsto_inv_atTop_zero.comp tendsto_natCast_atTop_atTop
    refine (tendsto_congr' (f₂ := fun _ ↦ (0:ℝ≥0∞)) ?_).mpr tendsto_const_nhds
    filter_upwards [Metric.tendsto_nhds.mp ht ε hε] with n hn
    have he : {x : Ω | ε ≤ dist ((n:ℝ)⁻¹) (0:ℝ)} = ∅ := by
      ext w
      simpa using hn
    rw [he,measure_empty]
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hfit 1 one_pos)
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw h
    apply hw
    refine ⟨h.1,?_⟩
    have hh := h.2 p hp
    unfold meanGap empiricalMean
    change (n:ℝ)⁻¹ * sampleLogLikelihood sample logDensity n w p -
      (n:ℝ)⁻¹ * sampleLogLikelihood sample logDensity n w (m.estimate n w) ≤ (n:ℝ)⁻¹
    have hmul := mul_le_mul_of_nonneg_left hh (show 0 ≤ (n:ℝ)⁻¹ by positivity)
    linarith only [hmul]

theorem near_mle_limit {p : V} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : FiniteNear.NearMaximizes sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  letI := probability hp
  have hcons := near_mle_consistent hp sample m hfit
  let J := Held.matrixEquiv (information_posDef hp)
  have hJ := Held.matrixEquiv_operator (information_posDef hp)
  exact ((relativeLikelihood hp).efficient_near_mle_limit J (by rw [hJ]; exact mean_hessian hp)
    (by intro u v; change ⟪(J : V →L[ℝ] V) u,v⟫_ℝ=⟪(J : V →L[ℝ] V) v,u⟫_ℝ; rw [hJ]; exact information_symmetric hp u v)
    (by intro v hv; change 0<⟪(J : V →L[ℝ] V) v,v⟫_ℝ; rw [hJ]; exact information_positive hp v hv)
    sample m (information p) (scoreMoments hp) hJ hcons hfit).2

theorem mle_limit {p : V} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  apply near_mle_limit hp sample m
  intro ε hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hfit
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
  intro w hw h
  exact hw ⟨h.1,fun q hq ↦ (h.2 hq).trans (le_add_of_nonneg_right hε.le)⟩


end Asymptotics.TwoPieceStudentRegular
