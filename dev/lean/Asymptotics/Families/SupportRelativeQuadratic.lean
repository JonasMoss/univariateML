module

public import Asymptotics.Families.RelativeScoreLLN

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal InnerProductSpace
namespace Asymptotics.SupportRelativeQuadratic
variable {Ω X : Type*} {d : ℕ} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]
local notation "E" => EuclideanSpace ℝ (Fin d)

/-- Uniform quadratic expansion on root-n windows from the relative,
truth-only Hessian LLN. This applies to the smooth majorants of regular
moving-support densities without requiring a continuous Hessian away
from the truth. -/
theorem uniform_quadratic {p : InteriorPoint E} {ℓ : X→E→ℝ} {g : X→E→E}
    {H : X→E→L[ℝ] E} (h : RelativeScoreLLN.LocalData ν p ℓ g H)
    (s : IIDSample P ν) (J : E→L[ℝ] E)
    (hsym : ∀ u v,⟪J u,v⟫_ℝ=⟪J v,u⟫_ℝ)
    (hmean : (∫ x,H x ∂ν)= -J) (M ε : ℝ) (hM : 0<M) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ v : E,‖v‖≤M ∧
      ε≤|sampleLogLikelihood s ℓ n w (p.truth+(Real.sqrt (n:ℝ))⁻¹•v)-
        sampleLogLikelihood s ℓ n w p.truth-⟪normalizedScore s (fun x ↦ g x p.truth) n w,v⟫_ℝ+
        ⟪J v,v⟫_ℝ/2|}) atTop (𝓝 0) := by
  let δ := ε/(2*M^2)
  have hδ : 0<δ := div_pos hε (by positivity)
  obtain ⟨r,hr,hrh,hrP⟩ := RelativeScoreLLN.uniform_score h s J hmean hδ
  have hs : Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)) atTop atTop :=
    Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hrP
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [hs.eventually (eventually_gt_atTop (M/r)),eventually_gt_atTop (0:ℕ)] with n hN hn
  apply measure_mono
  rintro w ⟨v,hv,herr⟩
  by_contra hbad
  have hu : ∀ q∈Metric.closedBall p.truth r,
      ‖empiricalMean s (fun x ↦ g x q) n w-
        empiricalMean s (fun x ↦ g x p.truth) n w+J (q-p.truth)‖≤δ*‖q-p.truth‖ :=
    not_not.mp hbad
  have hs0 : 0<Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  let q := p.truth+(Real.sqrt (n:ℝ))⁻¹•v
  have hq : q∈Metric.closedBall p.truth r := by
    rw [Metric.mem_closedBall,dist_eq_norm]
    dsimp only [q]
    rw [add_sub_cancel_left,norm_smul,Real.norm_eq_abs,abs_of_pos (inv_pos.mpr hs0),← div_eq_inv_mul]
    apply (div_le_iff₀ hs0).mpr
    have hN' := (div_lt_iff₀ hr).mp hN
    linarith
  have H0 := RelativeScoreLLN.sample_expansion h s J hsym hn w hr hrh hδ.le hu hq
  have he : Real.sqrt (n:ℝ) • (q-p.truth)=v := by
    dsimp only [q]
    rw [add_sub_cancel_left,smul_smul,mul_inv_cancel₀ hs0.ne',one_smul]
  dsimp only at H0
  rw [he] at H0
  have he' : sampleLogLikelihood s ℓ n w p.truth-sampleLogLikelihood s ℓ n w q-
    (⟪J v,v⟫_ℝ/2-⟪normalizedScore s (fun x ↦ g x p.truth) n w,v⟫_ℝ)=
    -(sampleLogLikelihood s ℓ n w q-sampleLogLikelihood s ℓ n w p.truth-
      ⟪normalizedScore s (fun x ↦ g x p.truth) n w,v⟫_ℝ+⟪J v,v⟫_ℝ/2) := by ring
  rw [he',abs_neg] at H0
  have H1 := H0.trans (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (norm_nonneg _) hv 2) hδ.le)
  have hEq : δ*M^2=ε/2 := by dsimp [δ]; field_simp [hM.ne']
  rw [hEq] at H1
  change ε≤|sampleLogLikelihood s ℓ n w q-sampleLogLikelihood s ℓ n w p.truth-
      ⟪normalizedScore s (fun x ↦ g x p.truth) n w,v⟫_ℝ+⟪J v,v⟫_ℝ/2| at herr
  linarith

end Asymptotics.SupportRelativeQuadratic
