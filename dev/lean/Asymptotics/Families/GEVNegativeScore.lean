module

public import Asymptotics.Families.GEVNegativeInformation
import all Asymptotics.Families.FrechetScore

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Real
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.GEVRegular.Negative

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
open Frechet

theorem score_projection_eq (k s : ℝ) (h : Param) (z : ℝ) :
    projectedS k s h z=⟪standardScore k s z,(!₂[h.1,h.2.1,h.2.2] : V)⟫_ℝ := by
  simp [projectedS,velocityZ,velocity,PiLp.inner_apply,Fin.sum_univ_three,standardScore]
  ring

theorem score_projection_eq_v (k s : ℝ) (v : V) (z : ℝ) :
    projectedS k s (v 0,v 1,v 2) z=⟪standardScore k s z,v⟫_ℝ := by
  rw [score_projection_eq]
  rfl

theorem negative_score_shapes_independent {k r : ℝ} (hk : k< -2) (hr : 0<r)
    {a b c D : ℝ}
    (h : ∀ t>0, a*(1+(1-t)*log t)+b*(t^(-r)*(1+k-k*t))+c*(1-t)=D) :
    a=0 ∧ b=0 ∧ c=0 ∧ D=0 := by
  have ht : Tendsto (fun t : ℝ ↦ t) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
  have hp : Tendsto (fun t : ℝ ↦ t^r) (𝓝[>] 0) (𝓝 0) := by
    simpa [Real.zero_rpow hr.ne'] using
      ((Real.continuous_rpow_const hr.le).continuousAt (x:=(0:ℝ))).tendsto.mono_left nhdsWithin_le_nhds
  have hl := tendsto_log_mul_rpow_nhdsGT_zero hr
  have hA : Tendsto (fun t : ℝ ↦ (1+(1-t)*log t)*t^r) (𝓝[>] 0) (𝓝 0) := by
    have H := hp.add (((tendsto_const_nhds (x:=(1:ℝ))).sub ht).mul hl)
    simpa only [sub_zero,mul_zero,add_zero] using H.congr (fun t ↦ by ring)
  have hB : Tendsto (fun t : ℝ ↦ 1+k-k*t) (𝓝[>] 0) (𝓝 (1+k)) := by
    simpa using (tendsto_const_nhds (x:=1+k)).sub (ht.const_mul k)
  have hC : Tendsto (fun t : ℝ ↦ (1-t)*t^r) (𝓝[>] 0) (𝓝 0) := by
    simpa using ((tendsto_const_nhds (x:=(1:ℝ))).sub ht).mul hp
  have hsum : Tendsto (fun t : ℝ ↦ a*((1+(1-t)*log t)*t^r)+b*(1+k-k*t)+c*((1-t)*t^r))
      (𝓝[>] 0) (𝓝 (b*(1+k))) := by
    simpa only [mul_zero,zero_add,add_zero] using ((hA.const_mul a).add (hB.const_mul b)).add (hC.const_mul c)
  have he : (fun t : ℝ ↦ a*((1+(1-t)*log t)*t^r)+b*(1+k-k*t)+c*((1-t)*t^r))=ᶠ[𝓝[>] 0]
      fun t ↦ D*t^r := by
    filter_upwards [self_mem_nhdsWithin] with t ht
    have ht' : 0<t := ht
    have hh := congrArg (fun z : ℝ ↦ z*t^r) (h t ht')
    have hpow : t^(-r)*t^r=1 := by rw [← Real.rpow_add ht',neg_add_cancel,Real.rpow_zero]
    calc
      _ = (a*(1+(1-t)*log t)+b*(t^(-r)*(1+k-k*t))+c*(1-t))*t^r := by
        -- expand all products after isolating the threshold term
        have he : b*(t^(-r)*(1+k-k*t))*t^r=b*(1+k-k*t) := by
          calc
            _=b*(1+k-k*t)*(t^(-r)*t^r) := by ring
            _=_ := by rw [hpow,mul_one]
        linear_combination -he
      _ = _ := hh
  have hDlim : Tendsto (fun t : ℝ ↦ D*t^r) (𝓝[>] 0) (𝓝 0) := by simpa using hp.const_mul D
  have hb0 : b*(1+k)=0 := tendsto_nhds_unique hsum (hDlim.congr' he.symm)
  have hb : b=0 := (mul_eq_zero.mp hb0).resolve_right (by linarith)
  have ha : a=0 := by
    by_contra ha
    have hC := (tendsto_const_nhds (x:=(1:ℝ))).sub ht
    have hn := (tendsto_const_nhds (x:=D-a)).sub (hC.const_mul c)
    have hd := hC.const_mul a
    have hf := hn.div hd (by simpa using ha)
    have heq : (fun t : ℝ ↦ log t)=ᶠ[𝓝[>] 0]
        fun t ↦ (D-a-c*(1-t))/(a*(1-t)) := by
      filter_upwards [self_mem_nhdsWithin,ht.eventually (Iio_mem_nhds (by norm_num : (0:ℝ)<1))] with t ht ht1
      apply (eq_div_iff (mul_ne_zero ha (sub_ne_zero.mpr (ne_of_gt ht1)))).mpr
      have hh := h t ht
      rw [hb,zero_mul,add_zero] at hh
      linarith only [show log t*(a*(1-t))=a*(1-t)*log t by ring,hh]
    have H := hf.congr' heq.symm
    exact not_tendsto_nhds_of_tendsto_atBot Real.tendsto_log_nhdsGT_zero _ H
  have hD : D=0 := by simpa [ha,hb] using (h 1 one_pos).symm
  have hc : c=0 := by
    have hh := h 2 (by norm_num)
    norm_num [ha,hb,hD] at hh
    linarith
  exact ⟨ha,hb,hc,hD⟩

theorem negative_projection_constant {k s : ℝ} (hk : k< -2) (hs : 0<s)
    {v : V} {C : ℝ} (h : ∀ z : ℝ, ⟪standardScore k s z,v⟫_ℝ=C) : v=0 := by
  have hk0 : k≠0 := by linarith
  have hr : 0< -k⁻¹ := neg_pos.mpr (inv_lt_zero.mpr (by linarith))
  have he (t : ℝ) (ht : 0<t) :
      (v 0/k)*(1+(1-t)*log t)+(v 1/s)*(t^(-(-k⁻¹))*(1+k-k*t))+
        (v 2*k/s)*(1-t)=C := by
    have hh := h (-log t)
    simp [standardScore,PiLp.inner_apply,Fin.sum_univ_three,Real.exp_log ht] at hh
    rw [Real.rpow_def_of_pos ht]
    have he : k⁻¹ * log t= log t * -(-k⁻¹) := by ring
    rw [he] at hh
    field_simp [hk0,hs.ne'] at hh ⊢
    linear_combination hh
  obtain ⟨h0,h1,h2,_⟩ := negative_score_shapes_independent hk hr he
  apply WithLp.ofLp_injective
  funext i
  fin_cases i
  · exact (div_eq_zero_iff.mp h0).resolve_right hk0
  · exact (div_eq_zero_iff.mp h1).resolve_right hs.ne'
  · exact (mul_eq_zero.mp ((div_eq_zero_iff.mp h2).resolve_right hs.ne')).resolve_right hk0

theorem score_projection_memLp {k s : ℝ} (hk : k< -2) (v : V) :
    MemLp (fun z ↦ ⟪standardScore k s z,v⟫_ℝ) 2 standardLaw := by
  have hk0 : k<0 := by linarith
  have H := neg_projectedS_poly (s:=s) hk0 (v 0,v 1,v 2)
  have H2 := expPoly_mul H H
  have hi := expPoly_integrable (neg_tilt_threshold hk) H2
  apply (memLp_two_iff_integrable_sq ((continuous_standardScore k s).inner continuous_const |>.aestronglyMeasurable : AEStronglyMeasurable
    (fun z ↦ ⟪standardScore k s z,v⟫_ℝ) standardLaw)).mpr
  simpa only [score_projection_eq_v,pow_two] using hi

theorem score_projection_mean {k s : ℝ} (hk : k< -2) (v : V) :
    (∫ z,⟪standardScore k s z,v⟫_ℝ ∂standardLaw)=0 := by
  simpa only [score_projection_eq_v] using negative_projectedS_mean (s:=s) hk (v 0,v 1,v 2)

theorem score_coord_memLp {k s : ℝ} (hk : k< -2) (i : Fin 3) :
    MemLp (fun z ↦ standardScore k s z i) 2 standardLaw := by
  simpa [EuclideanSpace.inner_single_right] using score_projection_memLp (s:=s) hk
    (EuclideanSpace.single i 1)

theorem score_variance {k s : ℝ} (hk : k< -2) (v : V) :
    Var[fun z ↦ ⟪standardScore k s z,v⟫_ℝ;standardLaw]=
      ⟪op (information k s) v,v⟫_ℝ := by
  let := standardLaw_probability
  have h := score_coord_memLp (s:=s) hk
  rw [← covariance_self (score_projection_memLp hk v).aemeasurable,
    real_inner_comm v (op (information k s) v),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,
    Finset.mul_sum,information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem negative_information_posDef {k s : ℝ} (hk : k< -2) (hs : 0<s) :
    (information k s).PosDef := by
  let := standardLaw_probability
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply,information,covariance_comm]
  intro x hx
  let v : V := WithLp.toLp 2 x
  suffices hv : 0<Var[fun z ↦ ⟪standardScore k s z,v⟫_ℝ;standardLaw] by
    rw [score_variance hk,real_inner_comm,Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (score_projection_memLp hk v) hzero
  have hac : (volume : Measure ℝ) ≪ standardLaw := by
    unfold standardLaw
    apply withDensity_absolutelyContinuous' (by unfold LocScale.baseDensity Gumbel.loss; fun_prop)
    exact ae_of_all _ fun z ↦ (ENNReal.ofReal_pos.mpr (Real.exp_pos _)).ne'
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae)
    ((continuous_standardScore k s).inner continuous_const) continuous_const
  exact hx (congrArg WithLp.ofLp (negative_projection_constant hk hs (congrFun he)))

theorem negative_scoreMoments {k s : ℝ} (hk : k< -2) (hs : 0<s) :
    ScoreMoments standardLaw (standardScore k s) (information k s) :=
  ⟨negative_information_posDef hk hs,(continuous_standardScore k s).measurable,
    score_projection_memLp hk,score_projection_mean hk,score_variance hk⟩

end Asymptotics.GEVRegular.Negative
end
