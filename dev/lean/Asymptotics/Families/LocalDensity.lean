module

public import Asymptotics.Local.Gaussian
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.MeasureTheory.Measure.OpenPos
import Mathlib.Analysis.InnerProductSpace.LinearMap

set_option linter.style.header false

/-! # Local likelihood from normalized positive densities

A fixed dominating reference law on each parameter neighborhood suffices
for both differentiations of the normalizer. The witness needs no
information identity or centered-score assumption.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace Matrix

namespace Asymptotics.LocalDensity

noncomputable section

variable {d : ℕ}
local notation "E" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)
local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin d ↦ ℝ)

def law (L : ℝ → E → ℝ) (q : E) : Measure ℝ :=
  volume.withDensity (fun y ↦ ENNReal.ofReal (Real.exp (L y q)))

def ratio (L : ℝ → E → ℝ) (r q : E) (y : ℝ) : ℝ :=
  Real.exp (L y q-L y r)

structure RegularDensity (D : Set E) (L : ℝ → E → ℝ)
    (S : ℝ → E → E) (H : ℝ → E → E →L[ℝ] E) where
  open_domain : IsOpen D
  normalized : ∀ q ∈ D, IsProbabilityMeasure (law L q)
  continuous_log : ∀ q, Continuous (fun y ↦ L y q)
  continuous_score : ∀ q, Continuous (fun y ↦ S y q)
  continuous_hessian : ∀ q, Continuous (fun y ↦ H y q)
  continuousOn_hessian : ∀ y, ContinuousOn (H y) D
  derivative_log : ∀ q ∈ D, ∀ y, HasFDerivAt (L y) (innerSL ℝ (S y q)) q
  derivative_score : ∀ q ∈ D, ∀ y, HasFDerivAt (S y) (H y q) q
  independent : ∀ q ∈ D, ∀ v : E,
    (∃ c : ℝ, ∀ y, ⟪S y q,v⟫_ℝ = c) → v = 0
  envelope : ∀ q ∈ D, ∃ ρ > 0, Metric.closedBall q ρ ⊆ D ∧
    ∃ r ∈ D, ∃ C > 0, ∃ B : ℝ → ℝ,
      Integrable B (law L q) ∧ Integrable (fun y ↦ B y^2) (law L q) ∧
      Integrable B (law L r) ∧ Integrable (fun y ↦ B y^2) (law L r) ∧
      ∀ y w, w ∈ Metric.closedBall q ρ →
        ratio L r w y ≤ C ∧ ‖S y w‖ ≤ B y ∧ ‖H y w‖ ≤ B y

variable {D : Set (EuclideanSpace ℝ (Fin d))}
  {L : ℝ → EuclideanSpace ℝ (Fin d) → ℝ}
  {S : ℝ → EuclideanSpace ℝ (Fin d) → EuclideanSpace ℝ (Fin d)}
  {H : ℝ → EuclideanSpace ℝ (Fin d) → EuclideanSpace ℝ (Fin d) →L[ℝ] EuclideanSpace ℝ (Fin d)}
  (R : RegularDensity (d := d) D L S H)

include R

theorem law_ratio (r q : E) :
    law L q = (law L r).withDensity (fun y ↦ ENNReal.ofReal (ratio L r q y)) := by
  have hm : Measurable (fun y ↦ ENNReal.ofReal (ratio L r q y)) :=
    (((R.continuous_log q).sub (R.continuous_log r)).measurable.exp.ennreal_ofReal)
  rw [show law L r = volume.withDensity (fun y ↦ ENNReal.ofReal (Real.exp (L y r))) from rfl,
    ← withDensity_mul volume ((R.continuous_log r).measurable.exp.ennreal_ofReal) hm]
  unfold law
  congr 1
  funext y
  change _ = ENNReal.ofReal (Real.exp (L y r))*ENNReal.ofReal (ratio L r q y)
  rw [← ENNReal.ofReal_mul (Real.exp_pos _).le]
  unfold ratio
  rw [← Real.exp_add]
  congr 2
  ring

theorem integral_ratio (r q : E)
    {F : Type*} [NormedAddCommGroup F] [NormedSpace ℝ F] [CompleteSpace F] (f : ℝ → F) :
    (∫ y, f y ∂law L q) = ∫ y, ratio L r q y • f y ∂law L r := by
  have hm : Measurable (fun y ↦ ENNReal.ofReal (ratio L r q y)) :=
    (((R.continuous_log q).sub (R.continuous_log r)).measurable.exp.ennreal_ofReal)
  rw [law_ratio R r q,integral_withDensity_eq_integral_toReal_smul hm
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  congr 1
  funext y
  rw [ENNReal.toReal_ofReal (show 0 ≤ ratio L r q y from (Real.exp_pos _).le)]

theorem ratio_continuous (r q : E) : Continuous (ratio L r q) :=
  Real.continuous_exp.comp ((R.continuous_log q).sub (R.continuous_log r))

theorem ratio_integral_one {r q : E} (hq : q ∈ D) :
    (∫ y, ratio L r q y ∂law L r) = 1 := by
  let := R.normalized q hq
  have h := integral_ratio R r q (fun _ ↦ (1:ℝ))
  simpa [smul_eq_mul] using h.symm

theorem ratio_integrable {r q : E} (hq : q ∈ D) :
    Integrable (ratio L r q) (law L r) := by
  have hn : (∫⁻ y, ENNReal.ofReal (ratio L r q y) ∂law L r) = 1 := by
    have h := (R.normalized q hq).measure_univ
    rw [law_ratio R r q,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ] at h
    exact h
  exact (lintegral_ofReal_ne_top_iff_integrable (ratio_continuous R r q).aestronglyMeasurable
    (ae_of_all _ fun _ ↦ (Real.exp_pos _).le)).mp (by rw [hn]; exact ENNReal.one_ne_top)

theorem score_integrable {q : E} (hq : q ∈ D) :
    Integrable (fun y ↦ S y q) (law L q) := by
  obtain ⟨ρ,hρ,hD,r,hr,C,hC,B,hBi,hB2i,hBr,hB2r,hb⟩ := R.envelope q hq
  exact hBi.mono' (R.continuous_score q).aestronglyMeasurable
    (ae_of_all _ fun y ↦ (hb y q (Metric.mem_closedBall_self hρ.le)).2.1)

theorem hessian_integrable {q : E} (hq : q ∈ D) :
    Integrable (fun y ↦ H y q) (law L q) := by
  obtain ⟨ρ,hρ,hD,r,hr,C,hC,B,hBi,hB2i,hBr,hB2r,hb⟩ := R.envelope q hq
  exact hBi.mono' (R.continuous_hessian q).aestronglyMeasurable
    (ae_of_all _ fun y ↦ (hb y q (Metric.mem_closedBall_self hρ.le)).2.2)

theorem score_integral_zero {q : E} (hq : q ∈ D) :
    (∫ y, S y q ∂law L q) = 0 := by
  obtain ⟨ρ,hρ,hD,r,hr,C,hC,B,hBi,hB2i,hBr,hB2r,hb⟩ := R.envelope q hq
  let A := Metric.closedBall q ρ
  have hqc : q ∈ A := Metric.mem_closedBall_self hρ.le
  let F' (w : E) (y : ℝ) := ratio L r w y • innerSL ℝ (S y w)
  have hder (y : ℝ) (w : E) (hw : w ∈ A) :
      HasFDerivAt (fun w ↦ ratio L r w y) (F' w y) w :=
    ((R.derivative_log w (hD hw) y).sub_const (L y r)).exp
  have hbound (y : ℝ) (w : E) (hw : w ∈ A) : ‖F' w y‖ ≤ C*B y := by
    rw [show F' w y = ratio L r w y • innerSL ℝ (S y w) from rfl,
      norm_smul,Real.norm_eq_abs,abs_of_pos (show 0 < ratio L r w y from Real.exp_pos _),
      innerSL_apply_norm]
    exact mul_le_mul (hb y w hw).1 (hb y w hw).2.1 (norm_nonneg _) hC.le
  have hd := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (μ := law L r) (F := fun w y ↦ ratio L r w y) (F' := F') (s := A)
    (bound := fun y ↦ C*B y) (Metric.closedBall_mem_nhds _ hρ)
    (Eventually.of_forall fun w ↦ (ratio_continuous R r w).aestronglyMeasurable)
    (ratio_integrable R hq)
    (((ratio_continuous R r q).smul ((innerSL ℝ).continuous.comp
      (R.continuous_score q))).aestronglyMeasurable)
    (ae_of_all _ hbound) (hBr.const_mul C) (ae_of_all _ hder)
  have he : (fun w ↦ ∫ y, ratio L r w y ∂law L r) =ᶠ[𝓝 q] fun _ ↦ 1 := by
    filter_upwards [R.open_domain.mem_nhds hq] with w hw
    exact ratio_integral_one R hw
  have hz := (hd.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_const (1:ℝ) q)
  have hh : (∫ y, innerSL ℝ (S y q) ∂law L q) = 0 := by
    rw [integral_ratio R r q]
    exact hz
  rw [(innerSL ℝ).integral_comp_comm (score_integrable R hq)] at hh
  have hv := congrArg (fun f : E →L[ℝ] ℝ ↦ f (∫ y, S y q ∂law L q)) hh
  exact inner_self_eq_zero.mp hv

omit R in
def outerScore (S : ℝ → E → E) (y : ℝ) (q : E) : E →L[ℝ] E :=
  InnerProductSpace.rankOne ℝ (S y q) (S y q)

theorem continuous_outerScore (q : E) : Continuous (fun y ↦ outerScore S y q) := by
  unfold outerScore
  exact ((InnerProductSpace.rankOne ℝ).continuous.comp (R.continuous_score q)).clm_apply
    (R.continuous_score q)

theorem outerScore_integrable {q : E} (hq : q ∈ D) :
    Integrable (fun y ↦ outerScore S y q) (law L q) := by
  obtain ⟨ρ,hρ,hD,r,hr,C,hC,B,hBi,hB2i,hBr,hB2r,hb⟩ := R.envelope q hq
  refine hB2i.mono' (continuous_outerScore R q).aestronglyMeasurable
    (ae_of_all _ fun y ↦ ?_)
  rw [outerScore,InnerProductSpace.norm_rankOne,← pow_two]
  exact pow_le_pow_left₀ (norm_nonneg _) (hb y q (Metric.mem_closedBall_self hρ.le)).2.1 2

theorem integral_hessian_add_outer_zero {q : E} (hq : q ∈ D) :
    (∫ y, H y q+outerScore S y q ∂law L q) = 0 := by
  obtain ⟨ρ,hρ,hD,r,hr,C,hC,B,hBi,hB2i,hBr,hB2r,hb⟩ := R.envelope q hq
  let A := Metric.closedBall q ρ
  have hqc : q ∈ A := Metric.mem_closedBall_self hρ.le
  let F' (w : E) (y : ℝ) := ratio L r w y • (H y w+outerScore S y w)
  have hder (y : ℝ) (w : E) (hw : w ∈ A) :
      HasFDerivAt (fun w ↦ ratio L r w y • S y w) (F' w y) w := by
    have h1 := ((R.derivative_log w (hD hw) y).sub_const (L y r)).exp
    refine (h1.smul (R.derivative_score w (hD hw) y)).congr_fderiv ?_
    ext v
    simp [F',ratio,outerScore,InnerProductSpace.rankOne_def,
      ContinuousLinearMap.smulRight_apply,smul_smul,smul_add]
  have hbound (y : ℝ) (w : E) (hw : w ∈ A) : ‖F' w y‖ ≤ C*(B y+B y^2) := by
    rw [show F' w y = ratio L r w y • (H y w+outerScore S y w) from rfl,
      norm_smul,Real.norm_eq_abs,abs_of_pos (show 0 < ratio L r w y from Real.exp_pos _)]
    apply mul_le_mul (hb y w hw).1 _ (norm_nonneg _) hC.le
    refine (norm_add_le _ _).trans ?_
    rw [outerScore,InnerProductSpace.norm_rankOne,← pow_two]
    exact add_le_add (hb y w hw).2.2
      (pow_le_pow_left₀ (norm_nonneg _) (hb y w hw).2.1 2)
  have hmeas (w : E) : AEStronglyMeasurable (fun y ↦ ratio L r w y • S y w) (law L r) :=
    ((ratio_continuous R r w).smul (R.continuous_score w)).aestronglyMeasurable
  have hi : Integrable (fun y ↦ ratio L r q y • S y q) (law L r) := by
    refine (hBr.const_mul C).mono' (hmeas q) (ae_of_all _ fun y ↦ ?_)
    rw [norm_smul,Real.norm_eq_abs,abs_of_pos (show 0 < ratio L r q y from Real.exp_pos _)]
    exact mul_le_mul (hb y q hqc).1 (hb y q hqc).2.1 (norm_nonneg _) hC.le
  have hd := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (μ := law L r) (F := fun w y ↦ ratio L r w y • S y w) (F' := F') (s := A)
    (bound := fun y ↦ C*(B y+B y^2)) (Metric.closedBall_mem_nhds _ hρ)
    (Eventually.of_forall hmeas) hi
    (((ratio_continuous R r q).smul ((R.continuous_hessian q).add
      (continuous_outerScore R q))).aestronglyMeasurable)
    (ae_of_all _ hbound) ((hBr.add hB2r).const_mul C) (ae_of_all _ hder)
  have he : (fun w ↦ ∫ y, ratio L r w y • S y w ∂law L r) =ᶠ[𝓝 q] fun _ ↦ 0 := by
    filter_upwards [R.open_domain.mem_nhds hq] with w hw
    rw [← integral_ratio R r w,score_integral_zero R hw]
  have hz := (hd.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_const (0:E) q)
  rw [integral_ratio R r q]
  exact hz

theorem score_memLp {q : E} (hq : q ∈ D) (i : Fin d) :
    MemLp (fun y ↦ S y q i) 2 (law L q) := by
  obtain ⟨ρ,hρ,hD,r,hr,C,hC,B,hBi,hB2i,hBr,hB2r,hb⟩ := R.envelope q hq
  have hm : Measurable (fun y ↦ S y q i) :=
    ((PiLp.continuous_apply 2 _ i).comp (R.continuous_score q)).measurable
  rw [memLp_two_iff_integrable_sq hm.aestronglyMeasurable]
  refine hB2i.mono' (hm.pow_const 2).aestronglyMeasurable (ae_of_all _ fun y ↦ ?_)
  rw [Real.norm_eq_abs,abs_of_nonneg (sq_nonneg _)]
  have he := (PiLp.norm_apply_le (S y q) i).trans (hb y q (Metric.mem_closedBall_self hρ.le)).2.1
  simpa [Real.norm_eq_abs,sq_abs] using pow_le_pow_left₀ (norm_nonneg (S y q i)) he 2

theorem score_projection_memLp {q : E} (hq : q ∈ D) (v : E) :
    MemLp (fun y ↦ ⟪S y q,v⟫_ℝ) 2 (law L q) := by
  simp only [PiLp.inner_apply,Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (score_memLp R hq i).mul_const (v i)

theorem score_coord_mean {q : E} (hq : q ∈ D) (i : Fin d) :
    (∫ y, S y q i ∂law L q) = 0 := by
  have h := congrArg (fun v : E ↦ v i) (score_integral_zero R hq)
  change (pr i) (∫ y, S y q ∂law L q) = 0 at h
  rw [← (pr i).integral_comp_comm (score_integrable R hq)] at h
  exact h

theorem score_mean {q : E} (hq : q ∈ D) (v : E) :
    (∫ y, ⟪S y q,v⟫_ℝ ∂law L q) = 0 := by
  simp_rw [show ∀ y, ⟪S y q,v⟫_ℝ = ⟪v,S y q⟫_ℝ from fun y ↦ real_inner_comm _ _]
  change (∫ y, (innerSL ℝ v) (S y q) ∂law L q) = 0
  rw [(innerSL ℝ v).integral_comp_comm (score_integrable R hq),score_integral_zero R hq,map_zero]

omit R in
def information (L : ℝ → E → ℝ) (S : ℝ → E → E) (q : E) : Matrix (Fin d) (Fin d) ℝ :=
  fun i j ↦ cov[fun y ↦ S y q i,fun y ↦ S y q j;law L q]

theorem score_variance {q : E} (hq : q ∈ D) (v : E) :
    Var[fun y ↦ ⟪S y q,v⟫_ℝ;law L q] = ⟪op (information L S q) v,v⟫_ℝ := by
  let := R.normalized q hq
  have h := score_memLp R hq
  rw [← covariance_self (score_projection_memLp R hq v).aemeasurable,
    real_inner_comm v (op (information L S q) v), Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,
    Finset.mul_sum,information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem information_posDef {q : E} (hq : q ∈ D) : (information L S q).PosDef := by
  let := R.normalized q hq
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply,information,covariance_comm]
  intro x hx
  let v : E := WithLp.toLp 2 x
  suffices hv : 0 < Var[fun y ↦ ⟪S y q,v⟫_ℝ;law L q] by
    rw [score_variance R hq,real_inner_comm,Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (score_projection_memLp R hq v) hzero
  have hac : (volume : Measure ℝ) ≪ law L q := by
    apply withDensity_absolutelyContinuous' ((R.continuous_log q).measurable.exp.ennreal_ofReal.aemeasurable)
    exact ae_of_all _ fun _ ↦ (ENNReal.ofReal_pos.mpr (Real.exp_pos _)).ne'
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae)
    ((R.continuous_score q).inner continuous_const) continuous_const
  exact hx (congrArg WithLp.ofLp (R.independent q hq v ⟨_,congrFun he⟩))

theorem scoreMoments {q : E} (hq : q ∈ D) :
    ScoreMoments (law L q) (fun y ↦ S y q) (information L S q) :=
  ⟨information_posDef R hq,(R.continuous_score q).measurable,
    score_projection_memLp R hq,score_mean R hq,score_variance R hq⟩

theorem information_eq_outer_integral {q : E} (hq : q ∈ D) :
    (∫ y, outerScore S y q ∂law L q) = op (information L S q) := by
  let := R.normalized q hq
  apply ContinuousLinearMap.ext
  intro v
  apply WithLp.ofLp_injective
  funext i
  let ev : (E →L[ℝ] E) →L[ℝ] ℝ :=
    (pr i).comp (ContinuousLinearMap.apply ℝ E v)
  change ev (∫ y, outerScore S y q ∂law L q) = (op (information L S q) v) i
  rw [← ev.integral_comp_comm (outerScore_integrable R hq)]
  change (∫ y, outerScore S y q v i ∂law L q) = _
  have he (y : ℝ) : outerScore S y q v i = ∑ j, (S y q i*S y q j)*v j := by
    simp only [outerScore,InnerProductSpace.rankOne_def,ContinuousLinearMap.smulRight_apply,
      innerSL_apply_apply,PiLp.smul_apply,PiLp.inner_apply,Real.inner_apply,smul_eq_mul,Finset.sum_mul]
    exact Finset.sum_congr rfl fun j _ ↦ by ring
  simp_rw [he]
  have hInt (j : Fin d) : Integrable (fun y ↦ S y q i*S y q j) (law L q) :=
    (score_memLp R hq i).integrable_mul (score_memLp R hq j)
  rw [integral_finsetSum _ (fun j _ ↦ (hInt j).mul_const (v j))]
  simp_rw [integral_mul_const]
  have hi (j : Fin d) : (∫ y, S y q i*S y q j ∂law L q) = information L S q i j := by
    rw [information,covariance_eq_sub (score_memLp R hq i) (score_memLp R hq j),
      score_coord_mean R hq i,zero_mul,sub_zero]
    rfl
  simp_rw [hi]
  rw [show (op (information L S q) v) i = (information L S q *ᵥ v.ofLp) i from
    congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
  rfl

theorem mean_hessian {q : E} (hq : q ∈ D) :
    (∫ y, H y q ∂law L q) = -op (information L S q) := by
  have h := integral_hessian_add_outer_zero R hq
  rw [integral_add (hessian_integrable R hq) (outerScore_integrable R hq),
    information_eq_outer_integral R hq] at h
  exact eq_neg_of_add_eq_zero_left h

def interior (q : E) (hq : q ∈ D) : InteriorPoint E :=
  ⟨D,R.open_domain,q,hq⟩

theorem local_nonempty {q : E} (hq : q ∈ D) :
    Nonempty (LocalLikelihood (ν := law L q) (interior R q hq) L S H) := by
  obtain ⟨ρ,hρ,hD,r,hr,C,hC,B,hBi,hB2i,hBr,hB2r,hb⟩ := R.envelope q hq
  exact ⟨⟨ρ,hρ,hD,fun y w hw ↦ R.derivative_log w (hD hw) y,
    fun y w hw ↦ R.derivative_score w (hD hw) y,
    fun y ↦ (R.continuousOn_hessian y).mono hD,
    fun w _ ↦ (R.continuous_hessian w).measurable,
    B,hBi,fun y w hw ↦ (hb y w hw).2.2⟩⟩

def localLikelihood {q : E} (hq : q ∈ D) :
    LocalLikelihood (ν := law L q) (interior R q hq) L S H :=
  Classical.choice (local_nonempty R hq)

end
end Asymptotics.LocalDensity
