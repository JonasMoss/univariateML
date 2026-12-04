module

public import Asymptotics.Families.BhattMoments
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics
import Mathlib.Tactic.FinCases

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace UnivariateML.SkewLSGaussian
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.Bhatt

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

theorem mills_div_phi :
    Tendsto (fun y : ℝ ↦ Φ (-y)/φ y) atTop (𝓝 0) := by
  have h := UnivariateML.SkewLSGaussian.mills.mul tendsto_inv_atTop_zero
  have h' := h.const_mul (1/Real.sqrt (2*Real.pi))⁻¹
  simp only [mul_zero] at h'
  apply h'.congr'
  filter_upwards [eventually_gt_atTop (0:ℝ)] with y hy
  rw [phi_formula,Real.exp_neg]
  have hp : 0 < 1/Real.sqrt (2*Real.pi) := by positivity
  field_simp [hy.ne',hp.ne',Real.exp_ne_zero]

theorem interval_mass_div_phi {d : ℝ} (hd : 0<d) :
    Tendsto (fun y : ℝ ↦ (Φ (y+d)-Φ y)/φ y) atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds mills_div_phi
    (Eventually.of_forall fun y ↦ div_nonneg (sub_nonneg.mpr (cdf_strictMono.monotone (by linarith))) (phi_pos _).le)
  exact Eventually.of_forall fun y ↦ by
    apply div_le_div_of_nonneg_right _ (phi_pos _).le
    rw [cdf_reflect]
    linarith [cdf_lt_one (y+d)]

theorem phi_shift_ratio (d y : ℝ) :
    φ (y+d)/φ y=Real.exp (-d^2/2)*Real.exp (-d*y) := by
  rw [phi_formula,phi_formula]
  have hc : 1/Real.sqrt (2*Real.pi)≠0 := by positivity
  rw [mul_div_mul_left _ _ hc,← Real.exp_sub,← Real.exp_add]
  congr 1
  ring

theorem phi_shift_ratio_zero {d : ℝ} (hd : 0<d) :
    Tendsto (fun y : ℝ ↦ φ (y+d)/φ y) atTop (𝓝 0) := by
  simp_rw [phi_shift_ratio]
  have h := Real.tendsto_exp_atBot.comp (tendsto_id.const_mul_atTop_of_neg (neg_neg_of_pos hd))
  simpa [Function.comp_def] using h.const_mul (Real.exp (-d^2/2))

theorem linear_phi_shift_ratio_zero {d : ℝ} (hd : 0<d) :
    Tendsto (fun y : ℝ ↦ y*(φ (y+d)/φ y)) atTop (𝓝 0) := by
  have h := tendsto_rpow_mul_exp_neg_mul_atTop_nhds_zero 1 d hd
  have H := h.const_mul (Real.exp (-d^2/2))
  simp only [mul_zero] at H
  apply H.congr'
  exact Eventually.of_forall fun y ↦ by simp only [phi_shift_ratio,Real.rpow_one]; ring

theorem score_coords (p : V) (x : ℝ) :
    score x p = !₂[(R 1 x p+R (-1) x p)/p 2-(p 0)⁻¹,
      (R (-1) x p-R 1 x p)/p 2,
      (arg (-1) x p*R (-1) x p-arg 1 x p*R 1 x p)/p 2] := by
  ext i
  fin_cases i <;> simp [score,W,dir_coord,e0] <;> ring

/-- The positive tail determines the scale coefficient and the sum
of the width and location coefficients of any constant score projection. -/
theorem positive_tail_rank {p : V} (hp : p ∈ interior) {v : V} {c : ℝ}
    (hc : ∀ x, ⟪score x p,v⟫_ℝ=c) : v 2=0 ∧ v 0+v 1=0 := by
  let d := 2*p 0/p 2
  have hd : 0<d := by dsimp [d]; have := hp.1; have := hp.2; positivity
  let x (y : ℝ) := p 1+p 0+p 2*y
  have hargL (y : ℝ) : arg (-1) (x y) p=y := by
    unfold arg x
    field_simp [hp.2.ne']
    <;> ring
  have hargU (y : ℝ) : arg 1 (x y) p=y+d := by
    unfold arg x d
    field_simp [hp.2.ne']
    <;> ring
  have hEq (y : ℝ) :
      v 0+v 1+v 2*y =
        p 2*(c+(p 0)⁻¹*v 0)*((Φ (y+d)-Φ y)/φ y) -
          (v 0-v 1-v 2*(y+d))*(φ (y+d)/φ y) := by
    have h := hc (x y)
    rw [score_coords] at h
    simp only [PiLp.inner_apply,Fin.sum_univ_three] at h
    have hm : mass (x y) p=Φ (y+d)-Φ y := by rw [mass,hargL,hargU]
    simp [Real.inner_apply] at h
    simp only [R,hargL,hargU,hm] at h
    have hM : Φ (y+d)-Φ y≠0 := by rw [← hm]; exact (mass_pos hp _).ne'
    have hφ := (phi_pos y).ne'
    field_simp [hp.1.ne',hp.2.ne',hM,hφ] at h ⊢
    nlinarith only [h]
  have hU := (phi_shift_ratio_zero hd).const_mul (v 0-v 1-v 2*d)
  have hV := (linear_phi_shift_ratio_zero hd).const_mul (v 2)
  have hUV : Tendsto (fun y : ℝ ↦ (v 0-v 1-v 2*(y+d))*(φ (y+d)/φ y)) atTop (𝓝 0) := by
    have H := hU.sub hV
    simp only [mul_zero,sub_zero] at H
    apply H.congr'
    exact Eventually.of_forall fun y ↦ by ring
  have ht := ((interval_mass_div_phi hd).const_mul (p 2*(c+(p 0)⁻¹*v 0))).sub hUV
  simp only [mul_zero,sub_zero] at ht
  have hlin : Tendsto (fun y : ℝ ↦ v 0+v 1+v 2*y) atTop (𝓝 0) :=
    ht.congr' (Eventually.of_forall fun y ↦ (hEq y).symm)
  have hdiv := hlin.mul tendsto_inv_atTop_zero
  simp only [zero_mul] at hdiv
  have hconst : Tendsto (fun y : ℝ ↦ (v 0+v 1)*y⁻¹+v 2) atTop (𝓝 (v 2)) := by
    simpa using (tendsto_inv_atTop_zero.const_mul (v 0+v 1)).add_const (v 2)
  have he : (fun y : ℝ ↦ (v 0+v 1+v 2*y)*y⁻¹) =ᶠ[atTop]
      (fun y ↦ (v 0+v 1)*y⁻¹+v 2) := by
    filter_upwards [eventually_gt_atTop (0:ℝ)] with y hy
    field_simp [hy.ne']
  have hv2 : v 2=0 := (tendsto_nhds_unique (hdiv.congr' he) hconst).symm
  have hlin' := hlin
  simp only [hv2,zero_mul,add_zero] at hlin'
  exact ⟨hv2,tendsto_nhds_unique tendsto_const_nhds hlin'⟩

theorem score_reflect (p : V) (x : ℝ) :
    score (2*p 1-x) p = !₂[score x p 0,-score x p 1,score x p 2] := by
  have hU : arg 1 (2*p 1-x) p = -arg (-1) x p := by unfold arg; ring
  have hL : arg (-1) (2*p 1-x) p = -arg 1 x p := by unfold arg; ring
  have hm : mass (2*p 1-x) p=mass x p := by
    rw [mass,hU,hL,cdf_reflect,cdf_reflect,mass]
    ring
  have hrU : R 1 (2*p 1-x) p = R (-1) x p := by simp [R,hU,hm,phi_formula]
  have hrL : R (-1) (2*p 1-x) p = R 1 x p := by simp [R,hL,hm,phi_formula]
  rw [score_coords p (2*p 1-x),score_coords p x]  -- both score vectors
  ext i
  fin_cases i <;> simp [hrU,hrL,hU,hL] <;> ring

theorem score_projection_constant {p : V} (hp : p ∈ interior) {v : V} {c : ℝ}
    (hc : ∀ x, ⟪score x p,v⟫_ℝ=c) : v=0 := by
  have h := positive_tail_rank hp hc
  let w : V := !₂[v 0,-v 1,v 2]
  have hw (x : ℝ) : ⟪score x p,w⟫_ℝ=c := by
    have H := hc (2*p 1-x)
    rw [score_reflect] at H
    simpa [w,PiLp.inner_apply,Fin.sum_univ_three] using H
  have h' := positive_tail_rank hp hw
  have h' : v 0-v 1=0 := by simpa [w,sub_eq_add_neg] using h'.2
  have hv0 : v 0=0 := by linarith [h.2,h']
  have hv1 : v 1=0 := by linarith [h.2,h']
  ext i
  fin_cases i <;> simp [hv0,hv1,h.1]

theorem information_posDef {p : V} (hp : p ∈ interior) : (information p).PosDef := by
  let := law_probability (interior_subset hp)
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply,information,covariance_comm]
  intro x hx
  let v : V := WithLp.toLp 2 x
  suffices hv : 0 < Var[fun y ↦ ⟪score y p,v⟫_ℝ;law (physical p)] by
    rw [score_projection_variance hp,real_inner_comm,Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (score_projection_memLp hp v) hzero
  have hac : volume ≪ law (physical p) := by
    unfold law
    apply withDensity_absolutelyContinuous' (measurable_fitDensity (physical p)).ennreal_ofReal.aemeasurable
    exact ae_of_all _ fun x ↦ (ENNReal.ofReal_pos.mpr (fitDensity_pos (interior_subset hp) x)).ne'
  have heq : (fun y ↦ ⟪score y p,v⟫_ℝ) =ᵐ[volume.restrict (univ:Set ℝ)]
      (fun _ ↦ ∫ y,⟪score y p,v⟫_ℝ ∂law (physical p)) := by
    simpa using hac.ae_eq hae
  have he := Measure.eqOn_open_of_ae_eq heq isOpen_univ
    ((score_continuous hp).inner continuous_const).continuousOn continuous_const.continuousOn
  exact hx (congrArg WithLp.ofLp (score_projection_constant hp (fun x ↦ he (mem_univ x))))

theorem scoreMoments {p : V} (hp : p ∈ interior) :
    ScoreMoments (law (physical p)) (fun x ↦ score x p) (information p) :=
  ⟨information_posDef hp,(score_continuous hp).measurable,
    score_projection_memLp hp,score_projection_mean hp,score_projection_variance hp⟩

end Asymptotics.Bhatt

end
