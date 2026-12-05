module

public import Asymptotics.Inference.LocalWilks
import Mathlib.Analysis.InnerProductSpace.Calculus

set_option linter.style.header false
public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal
namespace Asymptotics.SupportRegularQuadratic

variable {Ω X E : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}
  [NormedAddCommGroup E] [InnerProductSpace ℝ E] [FiniteDimensional ℝ E]
  [MeasurableSpace E] [BorelSpace E]

/-- Deterministic Taylor expansion for a regular block, without a
maximizer or concavity hypothesis. -/
theorem quadratic_bound {p : InteriorPoint E} {ℓ : X → E → ℝ} {g : X → E → E}
    {H : X → E → E →L[ℝ] E} (h : LocalLikelihood (ν:=ν) p ℓ g H)
    (s : IIDSample P ν) {n : ℕ} (hn : 0<n) (w : Ω) (v : E)
    (J : E →L[ℝ] E) {δ : ℝ} (hδ : 0≤δ)
    (hmem : ∀ t∈Icc (0:ℝ) 1,p.truth+t•((Real.sqrt (n:ℝ))⁻¹•v)∈Metric.closedBall p.truth h.radius)
    (hH : ∀ t∈Icc (0:ℝ) 1,
      ‖empiricalMean s (fun x ↦ H x (p.truth+t•((Real.sqrt (n:ℝ))⁻¹•v))) n w+J‖≤δ) :
    |sampleLogLikelihood s ℓ n w (p.truth+(Real.sqrt (n:ℝ))⁻¹•v)-
      sampleLogLikelihood s ℓ n w p.truth-⟪normalizedScore s (fun x ↦ g x p.truth) n w,v⟫+
      ⟪J v,v⟫/2|≤δ*‖v‖^2 := by
  let u := (Real.sqrt (n:ℝ))⁻¹•v
  let a (t : ℝ) := p.truth+t•u
  let L := sampleLogLikelihood s ℓ n w
  let S (q : E) := ∑ i ∈ Finset.range n,g (s.obs i w) q
  let B (q : E) := ∑ i ∈ Finset.range n,H (s.obs i w) q
  let F (t : ℝ) := L (a t)-t*⟪S p.truth,u⟫
  let G (t : ℝ) := ⟪S (a t),u⟫-⟪S p.truth,u⟫
  let D (t : ℝ) := ⟪B (a t) u,u⟫
  have ha (t : ℝ) : HasDerivAt a u t := by
    simpa [a] using ((hasDerivAt_id t).smul_const u).const_add p.truth
  have hF (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : HasDerivAt F (G t) t := by
    have hd : HasFDerivAt L (innerSL ℝ (S (a t))) (a t) := by
      unfold L sampleLogLikelihood S
      rw [map_sum]
      exact HasFDerivAt.fun_sum fun i _ ↦ h.deriv_log _ _ (hmem t ht)
    have hh := (hd.comp_hasDerivAt t (ha t)).sub ((hasDerivAt_id t).mul_const ⟪S p.truth,u⟫)
    convert hh using 1
    · rfl
    · simp [G]
  have hG (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : HasDerivAt G (D t) t := by
    have hd : HasFDerivAt S (B (a t)) (a t) :=
      HasFDerivAt.fun_sum fun i _ ↦ h.deriv_gradient _ _ (hmem t ht)
    have hh := (((hd.comp_hasDerivAt t (ha t)).inner ℝ (hasDerivAt_const t u)).sub_const ⟪S p.truth,u⟫)
    simpa [G,D,Function.comp_def] using hh
  have hb (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : ‖D t+⟪J v,v⟫‖≤δ*‖v‖^2 := by
    have hn' : (0:ℝ)<n := Nat.cast_pos.mpr hn
    have hs : 0<Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr hn'
    have he : B (a t) = (n:ℝ) • empiricalMean s (fun x ↦ H x (a t)) n w := by
      simp [B,empiricalMean,smul_smul,hn'.ne']
    have hu : (n:ℝ)*(Real.sqrt (n:ℝ))⁻¹*(Real.sqrt (n:ℝ))⁻¹=1 := by
      field_simp [hs.ne']
      exact (Real.sq_sqrt hn'.le).symm
    have hD : D t = ⟪empiricalMean s (fun x ↦ H x (a t)) n w v,v⟫ := by
      change ⟪B (a t) u,u⟫ = _
      rw [he]
      simp only [u,ContinuousLinearMap.smul_apply,map_smul,real_inner_smul_left,real_inner_smul_right]
      rw [← mul_assoc,← mul_assoc,show (Real.sqrt (n:ℝ))⁻¹*(Real.sqrt (n:ℝ))⁻¹*(n:ℝ)=1 by rw [← hu]; ring,one_mul]
    rw [hD,← inner_add_left,← ContinuousLinearMap.add_apply]
    have H' := norm_inner_le_norm (𝕜:=ℝ) ((empiricalMean s (fun x ↦ H x (a t)) n w+J) v) v
    apply H'.trans
    calc
      _ ≤ (‖empiricalMean s (fun x ↦ H x (a t)) n w+J‖*‖v‖)*‖v‖ :=
        mul_le_mul_of_nonneg_right (ContinuousLinearMap.le_opNorm _ _) (norm_nonneg _)
      _ ≤ δ*‖v‖^2 := by
        rw [pow_two,← mul_assoc]
        exact mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_right (hH t ht) (norm_nonneg _)) (norm_nonneg _)
  have hh := quadratic_error_of_second_derivative hF hG hb (mul_nonneg hδ (sq_nonneg _))
    (show G 0=0 by simp [G,a])
  simpa [F,G,L,a,u,S,normalizedScore,real_inner_smul_left,real_inner_smul_right,
    Real.norm_eq_abs,sub_sub,sub_add_eq_add_sub,add_comm,add_left_comm,add_assoc] using hh


theorem uniform_quadratic {p : InteriorPoint E} {ℓ : X → E → ℝ} {g : X → E → E}
    {H : X → E → E →L[ℝ] E} (h : LocalLikelihood (ν:=ν) p ℓ g H)
    (s : IIDSample P ν) (J : E →L[ℝ] E)
    (hmean : (∫ x,H x p.truth ∂ν)= -J) (M ε : ℝ) (hM : 0<M) (hε : 0<ε) :
    Tendsto (fun n : ℕ ↦ P {w | ∃ v : E, ‖v‖≤M ∧
      ε≤|sampleLogLikelihood s ℓ n w (p.truth+(Real.sqrt (n:ℝ))⁻¹•v)-
        sampleLogLikelihood s ℓ n w p.truth-⟪normalizedScore s (fun x ↦ g x p.truth) n w,v⟫+
          ⟪J v,v⟫/2|}) atTop (𝓝 0) := by
  let δ := ε/(2*M^2)
  have hδ : 0<δ := div_pos hε (by positivity)
  obtain ⟨r,hr,hrh,hrP⟩ := h.uniform_hessian_near_truth s J hmean hδ
  have hs : Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)) atTop atTop :=
    Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hrP
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [hs.eventually (eventually_gt_atTop (M/r)),eventually_gt_atTop (0:ℕ)] with n hn hn0
  apply measure_mono
  rintro w ⟨v,hv,herr⟩
  by_contra hb
  have hs' : 0<Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn0)
  have hm (t : ℝ) (ht : t∈Icc (0:ℝ) 1) :
      p.truth+t•((Real.sqrt (n:ℝ))⁻¹•v)∈Metric.closedBall p.truth r := by
    rw [Metric.mem_closedBall,dist_eq_norm,add_sub_cancel_left,norm_smul,norm_smul,
      Real.norm_eq_abs,abs_of_nonneg ht.1,Real.norm_eq_abs,abs_of_pos (inv_pos.mpr hs')]
    have hMr : M/(Real.sqrt (n:ℝ))<r := by
      apply (div_lt_iff₀ hs').mpr
      have H := (div_lt_iff₀ hr).mp hn
      linarith
    calc
      _ ≤ 1*((Real.sqrt (n:ℝ))⁻¹*‖v‖) :=
        mul_le_mul_of_nonneg_right ht.2 (by positivity)
      _ ≤ M/(Real.sqrt (n:ℝ)) := by rw [one_mul,div_eq_inv_mul]; exact mul_le_mul_of_nonneg_left hv (by positivity)
      _ ≤ _ := hMr.le
  have hmem (t : ℝ) (ht : t∈Icc (0:ℝ) 1) := Metric.closedBall_subset_closedBall hrh (hm t ht)
  have hH (t : ℝ) (ht : t∈Icc (0:ℝ) 1) :
      ‖empiricalMean s (fun x ↦ H x (p.truth+t•((Real.sqrt (n:ℝ))⁻¹•v))) n w+J‖≤δ :=
    (lt_of_not_ge fun hh ↦ hb ⟨_,hm t ht,hh⟩).le
  have H' := quadratic_bound h s hn0 w v J hδ.le hmem hH
  have HH := H'.trans (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (norm_nonneg _) hv 2) hδ.le)
  have hEq : δ*M^2=ε/2 := by dsimp [δ]; field_simp [hM.ne']
  rw [hEq] at HH
  linarith

end Asymptotics.SupportRegularQuadratic
