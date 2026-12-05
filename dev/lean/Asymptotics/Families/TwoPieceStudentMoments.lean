module

public import Asymptotics.Families.TwoPieceStudentLocal
import Mathlib.Analysis.Calculus.ParametricIntegral

set_option linter.style.header false

/-! # Score moments in reported two-piece Student coordinates -/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.TwoPieceStudentRegular

open StudentSmallDf (weight weighted_kernel_integrable weight_continuous weight_one)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 4)

theorem weight_sq (b x : ℝ) : (weight b x)^2=weight (2*b) x := by
  unfold weight
  rw [pow_two,← Real.rpow_add (by positivity : 0<1+x^2)]
  congr 1 <;> ring

theorem joint_envelopes {p : V} (hp : p∈domain) :
    ∃ r>0, Metric.closedBall p r⊆domain ∧
      ∃ a b C B : ℝ, 0<C ∧ 0<B ∧ 0<b ∧ 1/2<a-2*b ∧
      (∀ x q, q∈Metric.closedBall p r → density x q≤C*(1+x^2)^(-a)) ∧
      (∀ x q, q∈Metric.closedBall p r → ‖gradient x q‖≤B*weight b x) ∧
      (∀ x q u, q∈Metric.closedBall p r → u∈Metric.closedBall p r →
        ‖gradient x q-gradient x u‖≤B*weight b x*‖q-u‖) := by
  obtain ⟨r,hr,hsub,B,hB,hE,hL⟩ := local_score_envelopes hp (b:=1) one_pos
  obtain ⟨a,ha,C,hC,hD⟩ := compact_density_envelope (isCompact_closedBall p r) hsub
  let b := (a-1/2)/4
  have hb : 0<b := by dsimp [b]; linarith
  obtain ⟨s,hs,hsub',D,hDpos,hE',hL'⟩ := local_score_envelopes hp hb
  have h1 : Metric.closedBall p (min r s)⊆Metric.closedBall p r :=
    Metric.closedBall_subset_closedBall (min_le_left _ _)
  have h2 : Metric.closedBall p (min r s)⊆Metric.closedBall p s :=
    Metric.closedBall_subset_closedBall (min_le_right _ _)
  exact ⟨min r s,lt_min hr hs,h1.trans hsub,a,b,C,D,hC,hDpos,hb,
    by dsimp [b]; linarith,fun x q hq ↦ hD x q (h1 hq),
    fun x q hq ↦ hE' x q (h2 hq),fun x q u hq hu ↦ hL' x q u (h2 hq) (h2 hu)⟩

theorem gradient_integrable {p : V} (hp : p∈domain) :
    Integrable (fun x ↦ gradient x p) (law p) := by
  obtain ⟨r,hr,hsub,a,b,C,B,hC,hB,hb,hab,hD,hE,hL⟩ := joint_envelopes hp
  exact ((weight_integrable hp hC (b:=b) (by linarith) (fun x ↦ hD x p (Metric.mem_closedBall_self hr.le))).const_mul B).mono' (gradient_continuous hp).aestronglyMeasurable
    (ae_of_all _ fun x ↦ hE x p (Metric.mem_closedBall_self hr.le))

theorem scoreCoord_square_integrable {p : V} (hp : p∈domain) (i : Fin 4) :
    Integrable (fun x ↦ (scoreCoord x p i)^2) (law p) := by
  obtain ⟨r,hr,hsub,a,b,C,B,hC,hB,hb,hab,hD,hE,hL⟩ := joint_envelopes hp
  apply ((weight_integrable hp hC (b:=2*b) hab (fun x ↦ hD x p (Metric.mem_closedBall_self hr.le))).const_mul (B^2)).mono'
    ((scoreCoord_continuous hp i).pow 2).aestronglyMeasurable
  filter_upwards [] with x
  change ‖(scoreCoord x p i)^2‖≤B^2*weight (2*b) x
  rw [Real.norm_of_nonneg (sq_nonneg _)]
  have hi := PiLp.norm_apply_le (gradient x p) i
  change ‖scoreCoord x p i‖ ≤ ‖gradient x p‖ at hi
  have hh := pow_le_pow_left₀ (norm_nonneg _) (hi.trans (hE x p (Metric.mem_closedBall_self hr.le))) 2
  rw [Real.norm_eq_abs,sq_abs] at hh
  nlinarith only [hh,show (B*weight b x)^2=B^2*weight (2*b) x by rw [mul_pow,weight_sq]]

theorem scoreCoord_memLp {p : V} (hp : p∈domain) (i : Fin 4) :
    MemLp (fun x ↦ scoreCoord x p i) 2 (law p) :=
  (memLp_two_iff_integrable_sq (scoreCoord_continuous hp i).aestronglyMeasurable).2
    (scoreCoord_square_integrable hp i)

theorem density_deriv (x : ℝ) {p : V} (hp : p∈domain) :
    HasFDerivAt (density x) (density x p • innerSL ℝ (gradient x p)) p :=
  (log_deriv x hp).exp

private noncomputable def scoreDensity (q : V) (x : ℝ) : V :=
  density x q • gradient x q

private theorem scoreDensity_measurable {q : V} (hq : q∈domain) : Measurable (scoreDensity q) :=
  (density_continuous hq).measurable.smul (gradient_measurable hq)

theorem centered_score {p : V} (hp : p ∈ domain) :
    (∫ x, gradient x p ∂law p) = 0 := by
  obtain ⟨r,hr,hball,a,b,C,B,hC,hB,hb,hab,hD,hE,hL⟩ := joint_envelopes hp
  let K := Metric.closedBall p r
  have hK : IsCompact K := isCompact_closedBall _ _
  have hpK : p ∈ K := Metric.mem_closedBall_self hr.le
  let F' (q : V) (x : ℝ) : V →L[ℝ] ℝ := density x q • innerSL ℝ (gradient x q)
  have hfm (q : V) (hq : q∈K) : Measurable (fun x ↦ density x q) := (density_continuous (hball hq)).measurable
  have hfmi : AEStronglyMeasurable (F' p) volume :=
    (((density_continuous hp).measurable).smul ((innerSL ℝ).continuous.measurable.comp
      (gradient_measurable hp))).aestronglyMeasurable
  let E (x : ℝ) := C*B*(weight b x*(1+x^2)^(-a))
  have hEi : Integrable E := (weighted_kernel_integrable (b:=b) (a:=a) (by linarith)).const_mul (C*B)
  have hbound (x : ℝ) (q : V) (hq : q ∈ K) : ‖F' q x‖ ≤ E x := by
    unfold F' E
    rw [norm_smul,Real.norm_of_nonneg (density_pos x q).le,innerSL_apply_norm]
    calc
      _ ≤ (C*(1+x^2)^(-a))*(B*weight b x) :=
        mul_le_mul (hD x q hq) (hE x q hq) (norm_nonneg _) (by positivity)
      _ = _ := by ring
  have hF'i : Integrable (F' p) := hEi.mono' hfmi (ae_of_all _ fun x ↦ hbound x p hpK)
  have hpD : p ∈ domain := hp
  have hder := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (F := fun q x ↦ density x q) (F' := F') (μ := volume) (x₀ := p) (s := K)
    (Metric.closedBall_mem_nhds p hr)
    (Filter.eventually_of_mem (Metric.closedBall_mem_nhds p hr) fun q hq ↦ (hfm q hq).aestronglyMeasurable) (density_integrable hpD)
    hfmi (ae_of_all _ hbound) hEi
    (ae_of_all _ fun x q hq ↦ density_deriv x (hball hq))
  have heq : (fun q ↦ ∫ x, density x q) =ᶠ[𝓝 p] fun _ ↦ (1:ℝ) := by
    filter_upwards [Metric.closedBall_mem_nhds p hr] with q hq
    exact density_integral (hball hq)
  have hz := (hder.congr_of_eventuallyEq heq.symm).unique (hasFDerivAt_const 1 p)
  have hweighted : Integrable (scoreDensity p) := by
    apply hEi.mono' (scoreDensity_measurable hp).aestronglyMeasurable
    filter_upwards [] with x
    have hh := hbound x p hpK
    change ‖density x p • gradient x p‖ ≤ E x
    rw [norm_smul]
    simpa only [F',norm_smul,innerSL_apply_norm] using hh
  rw [law,integral_withDensity_eq_integral_toReal_smul ((density_continuous hp).measurable).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have hE' (x : ℝ) : (ENNReal.ofReal (density x p)).toReal = density x p :=
    ENNReal.toReal_ofReal (density_pos _ p).le
  simp only [hE']
  have hh := (innerSL ℝ).integral_comp_comm hweighted
  simp only [scoreDensity,map_smul] at hh
  change (∫ x,F' p x) = innerSL ℝ (∫ x,density x p • gradient x p) at hh
  rw [hz] at hh
  have hn := congrArg norm hh.symm
  rw [innerSL_apply_norm,norm_zero] at hn
  exact norm_eq_zero.mp hn

noncomputable def information (p : V) : Matrix (Fin 4) (Fin 4) ℝ :=
  fun i j ↦ covariance (fun x ↦ scoreCoord x p i) (fun x ↦ scoreCoord x p j) (law p)

theorem score_projection_memLp {p : V} (hp : p ∈ domain) (v : V) :
    MemLp (fun x ↦ ⟪gradient x p,v⟫_ℝ) 2 (law p) := by
  simp only [PiLp.inner_apply, Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (scoreCoord_memLp hp i).mul_const (v i)

theorem score_projection_mean {p : V} (hp : p ∈ domain) (v : V) :
    (∫ x, ⟪gradient x p,v⟫_ℝ ∂law p) = 0 := by
  have h := (innerSL ℝ v).integral_comp_comm (gradient_integrable hp)
  rw [centered_score hp,map_zero] at h
  change (∫ x, ⟪v,gradient x p⟫_ℝ ∂law p) = 0 at h
  simpa only [real_inner_comm v] using h

theorem scoreCoord_mean {p : V} (hp : p ∈ domain) (i : Fin 4) :
    (∫ x, scoreCoord x p i ∂law p) = 0 := by
  have h := (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ) i).integral_comp_comm (gradient_integrable hp)
  rw [centered_score hp,map_zero] at h
  simpa [scoreCoord] using h

theorem score_variance {p : V} (hp : p ∈ domain) (v : V) :
    Var[fun x ↦ ⟪gradient x p,v⟫_ℝ; law p] = ⟪op (information p) v,v⟫_ℝ := by
  let := probability hp
  have h := scoreCoord_memLp hp
  rw [← covariance_self (score_projection_memLp hp v).aemeasurable,
    real_inner_comm v (op (information p) v), Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply, Real.inner_apply]
  change covariance (fun x ↦ ∑ i : Fin 4, scoreCoord x p i*v i)
    (fun x ↦ ∑ j : Fin 4, scoreCoord x p j*v j) (law p) = _
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left, covariance_mul_const_right, Matrix.mulVec, dotProduct,
    Finset.mul_sum, information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring


theorem information_posDef {p : V} (hp : p ∈ domain) :
    (information p).PosDef := by
  let := probability hp
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply, information, covariance_comm]
  intro x hx
  let v : V := WithLp.toLp 2 x
  suffices hv : 0 < Var[fun y ↦ ⟪gradient y p,v⟫_ℝ; law p] by
    rw [score_variance hp, real_inner_comm, Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (score_projection_memLp hp v) hzero
  have hac : (volume : Measure ℝ) ≪ law p := fun A hA ↦ (law_null_iff hp A).mp hA
  have hc := gradient_continuous hp
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae)
    (hc.inner continuous_const) continuous_const
  exact hx (congrArg WithLp.ofLp (gradient_independent hp (congrFun he)))

theorem scoreMoments {p : V} (hp : p ∈ domain) :
    ScoreMoments (law p) (fun x ↦ gradient x p) (information p) :=
  ⟨information_posDef hp,gradient_measurable hp,score_projection_memLp hp,
    score_projection_mean hp,score_variance hp⟩

theorem information_entry {p : V} (hp : p ∈ domain) (i j : Fin 4) :
    information p i j = ∫ x, scoreCoord x p i*scoreCoord x p j ∂law p := by
  let := probability hp
  unfold information
  rw [covariance_eq_sub (scoreCoord_memLp hp i) (scoreCoord_memLp hp j),
    scoreCoord_mean hp i,scoreCoord_mean hp j,zero_mul,sub_zero]
  rfl



end Asymptotics.TwoPieceStudentRegular
