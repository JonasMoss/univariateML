module

public import Asymptotics.Families.TwoPieceNormalExpectation
public import Asymptotics.Families.TwoPieceNormalConfine
public import Asymptotics.Families.C1Near
import all Asymptotics.Families.FiniteNear
public import Asymptotics.Held.CoordinateGeneral

set_option linter.style.header false

/-! # Two-piece normal exact and near likelihood limits -/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
namespace Asymptotics.TwoPieceNormalRegular

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

def parameter (p : V) (hp : p∈domain) : InteriorPoint V :=
  ⟨domain,domain_open,p,hp⟩

noncomputable def informationEquiv {p : V} (hp : p∈domain) : V ≃L[ℝ] V := by
  let I := information p
  let A := op I
  let B := op I⁻¹
  have hd := (Matrix.isUnit_iff_isUnit_det _).mp (information_posDef hp).isUnit
  have hAB (x : V) : A (B x) = x := by
    dsimp [A,B,I]
    rw [← mul_apply_eq_comp, ← map_mul, Matrix.mul_nonsing_inv _ hd,map_one]
    rfl
  have hBA (x : V) : B (A x) = x := by
    dsimp [A,B,I]
    rw [← mul_apply_eq_comp, ← map_mul, Matrix.nonsing_inv_mul _ hd,map_one]
    rfl
  exact ContinuousLinearEquiv.ofBijective A
    (LinearMap.ker_eq_bot.mpr (Function.LeftInverse.injective hBA))
    (LinearMap.range_eq_top.mpr (Function.RightInverse.surjective hAB))

theorem informationEquiv_operator {p : V} (hp : p∈domain) :
    (informationEquiv hp : V →L[ℝ] V) = op (information p) := by
  unfold informationEquiv
  exact ContinuousLinearEquiv.coe_ofBijective _ _ _

theorem localLikelihood {p : V} (hp : p∈domain) :
    Nonempty (Chaining.C1LocalLikelihood (law p) (parameter p hp)
      logDensity (fun x ↦ gradient x p) (informationEquiv hp)) := by
  letI := probability hp
  obtain ⟨r,hr,hsub,hc,hm,hlp,K,hLip⟩ := remainder_class hp
  refine ⟨{
    radius := r
    radius_pos := hr
    ball_subset := hsub
    remainder := fun q x ↦ rem p q x
    expansion := ?_
    zero_remainder := ?_
    continuous_remainder := hc
    measurable_remainder := hm
    lp_remainder := hlp
    lipschitz := K
    lip_remainder := hLip
    mean_expansion := ?_
    symmetric := ?_
    positive := ?_ }⟩
  · intro q x
    exact C1RemainderCommon.expansion (logDensity x) p (innerSL ℝ (gradient x p)) q
  · intro x
    exact C1RemainderCommon.remainder_truth (logDensity x) p (innerSL ℝ (gradient x p))
  · intro ε hε
    obtain ⟨δ,hδ,hq⟩ := population_quadratic hp ε hε
    refine ⟨δ,hδ,fun q hqn ↦ ?_⟩
    change |‖(q:V)-p‖*(∫ x,rem p q x ∂law p)+
      ⟪informationEquiv hp ((q:V)-p),(q:V)-p⟫_ℝ/2|≤ε*‖(q:V)-p‖^2
    rw [mean_remainder_eq hp (hsub q.prop) ((hlp q).integrable (by norm_num))]
    have he := informationEquiv_operator hp
    change |expectedLog p q-expectedLog p p+
      ⟪(informationEquiv hp : V →L[ℝ] V) ((q:V)-p),(q:V)-p⟫_ℝ/2|≤_
    rw [he]
    exact hq q hqn
  · intro v w
    change ⟪(informationEquiv hp : V →L[ℝ] V) v,w⟫_ℝ=⟪(informationEquiv hp : V →L[ℝ] V) w,v⟫_ℝ
    rw [informationEquiv_operator hp]
    exact information_symmetric hp v w
  · intro v hv
    change 0<⟪(informationEquiv hp : V →L[ℝ] V) v,v⟫_ℝ
    rw [informationEquiv_operator hp]
    exact information_positive hp v hv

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
  obtain ⟨hl⟩ := localLikelihood hp
  exact (hl.efficient_near_mle_limit (by decide) (by decide) sample m (information p)
    (scoreMoments hp) (informationEquiv_operator hp) hcons hfit).2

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


end Asymptotics.TwoPieceNormalRegular
