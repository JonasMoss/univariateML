module

public import Asymptotics.Families.DiscreteGammaExpansion
public import Asymptotics.Basic.Gaussian

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.DiscreteGamma

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem good_inter {G H : ℕ → Set Ω}
    (hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0))
    (hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (G n ∩ H n)ᶜ) atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa using hG.add hH) (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ by rw [compl_inter]; exact measure_union_le _ _

/-- Both shape and rate free, in the reported physical coordinates.
Full-domain consistency comes from the separated count cells and compact
Wald. The local argument uses uniform directional second derivatives
and feasible quadratic comparison, rather than joint concavity. -/
theorem mle_limit {p : V} (hp : p∈vectorDomain)
    (s : IIDSample P (law (p 0) (p 1))) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s VLog vectorDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information (p 0) (p 1)) := by
  have hcons := vector_consistent_mle hp s m hm
  let I := information (p 0) (p 1)
  have M := jointScoreMoments hp.1 hp.2
  let u := normalizedScore s (jointScore (p 0) (p 1))
  let a := rootNError m.estimate p
  let b (n : ℕ) (w : Ω) := op I⁻¹ (u n w)
  have hCLT : TendstoInDistribution b atTop id (fun _ ↦ P) (multivariateGaussian 0 I⁻¹) :=
    M.inverse_information_clt s
  have hsym (x y : V) : ⟪op I x,y⟫_ℝ=⟪op I y,x⟫_ℝ :=
    (information_inner_comm M.posDef.isHermitian x y).trans (real_inner_comm _ _)
  have hpos (x : V) (hx : x≠0) : 0<⟪op I x,x⟫_ℝ := by
    rw [real_inner_comm,Matrix.inner_toEuclideanCLM]
    simpa using M.posDef.dotProduct_mulVec_pos
      (show WithLp.ofLp x≠0 from fun h ↦ hx (WithLp.ofLp_injective 2 h))
  obtain ⟨k,hk,hbound⟩ := exists_quadratic_lower_bound (op I) hpos
  have hunit := (Matrix.isUnit_iff_isUnit_det I).mp M.posDef.isUnit
  have hmid (n : ℕ) (w : Ω) : op I (b n w)=u n w := by
    unfold b
    rw [← mul_apply_eq_comp,← map_mul,Matrix.mul_nonsing_inv I hunit,map_one]
    rfl
  let θb (n : ℕ) (w : Ω) := p+(Real.sqrt (n:ℝ))⁻¹ • b n w
  let A (n : ℕ) (w : Ω) (θ : V) :=
    sampleLogLikelihood s VLog n w p-sampleLogLikelihood s VLog n w θ
  let q (n : ℕ) (w : Ω) (v : V) := ⟪op I v,v⟫_ℝ/2-⟪u n w,v⟫_ℝ
  have he := MovingSupport.limit_of_local_comparison
    (a:=a) (b:=b) (fun n ↦ (((m.measurable_estimate n).sub_const p).const_smul
      (Real.sqrt (n:ℝ))).aemeasurable) hCLT hk
    (qa:=fun n w ↦ q n w (a n w)) (qb:=fun n w ↦ q n w (b n w))
    (Aa:=fun n w ↦ A n w (m.estimate n w)) (Ab:=fun n w ↦ A n w (θb n w)) ?_
  · exact ⟨hcons,M.posDef,he.2⟩
  intro ε hε
  obtain ⟨r,hr,hrsub,G,hG,hcurv⟩ := vector_curvature_lln hp s hε
  let H (n : ℕ) : Set Ω := {w | dist (m.estimate n w) p<r}
  let J (n : ℕ) : Set Ω := {w | ‖b n w‖<Real.sqrt (n:ℝ)*r}
  let F (n : ℕ) : Set Ω := {w | m.estimate n w∈vectorDomain ∧
    IsMaxOn (sampleLogLikelihood s VLog n w) vectorDomain (m.estimate n w)}
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := by
    simpa only [H,compl_ofPred,not_lt] using (tendstoInMeasure_iff_dist.mp hcons) r hr
  have hrInf : Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)*r) atTop atTop := by
    apply Tendsto.atTop_mul_const hr
    exact Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  have hJ : Tendsto (fun n ↦ P (J n)ᶜ) atTop (𝓝 0) := by
    simpa only [J,compl_ofPred,not_lt] using MovingSupport.tight_shrinking_window
      (boundedInProbability_of_limit hCLT) hrInf
  have hF : Tendsto (fun n ↦ P (F n)ᶜ) atTop (𝓝 0) := hm
  refine ⟨fun n ↦ ((G n∩H n)∩J n)∩F n,
    good_inter (good_inter (good_inter hG hH) hJ) hF,?_⟩
  intro n w hw
  obtain ⟨⟨⟨hwG,hwH⟩,hwJ⟩,hwF⟩ := hw
  obtain ⟨hn,hcurv'⟩ := hcurv n w hwG
  have hs : 0<Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr (by exact_mod_cast hn)
  have hθb : θb n w∈Metric.closedBall p r := by
    rw [Metric.mem_closedBall,dist_eq_norm,show θb n w-p=(Real.sqrt (n:ℝ))⁻¹ • b n w by
      unfold θb; abel,norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr hs.le),← div_eq_inv_mul]
    apply (div_le_iff₀ hs).mpr
    change ‖b n w‖<Real.sqrt (n:ℝ)*r at hwJ
    linarith
  have hθa : m.estimate n w∈Metric.closedBall p r := Metric.mem_closedBall.mpr hwH.le
  have hbscale : Real.sqrt (n:ℝ) • (θb n w-p)=b n w := by
    unfold θb
    rw [add_sub_cancel_left,smul_smul,mul_inv_cancel₀ hs.ne',one_smul]
  have haexp := vector_relative_expansion hp s hr hε.le hrsub hn w hcurv' _ hθa
  have hbexp := vector_relative_expansion hp s hr hε.le hrsub hn w hcurv' _ hθb
  dsimp only at hbexp
  rw [hbscale] at hbexp
  refine ⟨quadratic_growth (op I) hsym hbound (hmid n w) (a n w),?_,?_,?_⟩
  · change |A n w (m.estimate n w)-q n w (a n w)|≤ε*‖a n w‖^2 at haexp
    exact haexp.trans (mul_le_mul_of_nonneg_left (le_add_of_nonneg_left (norm_nonneg _)) hε.le)
  · change |A n w (θb n w)-q n w (b n w)|≤ε*‖b n w‖^2 at hbexp
    exact hbexp.trans (mul_le_mul_of_nonneg_left (le_add_of_nonneg_left (norm_nonneg _)) hε.le)
  · have hh := hwF.2 (hrsub hθb)
    change sampleLogLikelihood s VLog n w (θb n w)≤sampleLogLikelihood s VLog n w (m.estimate n w) at hh
    unfold A
    linarith

end Asymptotics.DiscreteGamma

end
