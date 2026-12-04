module

public import Asymptotics.Families.DiscreteGammaIdentification
public import Asymptotics.Families.DiscreteGammaConfinement
import Mathlib.Tactic.FinCases
import all UnivariateML.Family.AllFreeDGamma
import all Asymptotics.Families.DiscreteGammaRegular

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.DiscreteGamma

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

@[expose] noncomputable def jointScore (a r : ℝ) (k : ℕ) : V :=
  !₂[shapeScore a r k 0,rateScore a (Real.log r) k 0/r]

theorem jointScore_memLp {a r : ℝ} (ha : 0 < a) (hr : 0 < r) (i : Fin 2) :
    MemLp (fun k ↦ jointScore a r k i) 2 (law a r) := by
  fin_cases i
  · simpa [jointScore] using scalarShape_memLp ha hr
  · have h := (scalarRate_memLp ha (Real.log r)).mul_const r⁻¹
    rw [Real.exp_log hr] at h
    simpa [jointScore,div_eq_mul_inv] using h

theorem jointScore_mean_coord {a r : ℝ} (ha : 0 < a) (hr : 0 < r) (i : Fin 2) :
    (∫ k,jointScore a r k i ∂law a r)=0 := by
  fin_cases i
  · simpa [jointScore] using scalarShape_centered ha hr
  · have h := scalarRate_centered ha (Real.log r)
    rw [Real.exp_log hr] at h
    simp [jointScore,integral_div,h]

/-- A continuous weighted score whose integral over a positive gamma cell
vanishes has a zero in that cell. -/
theorem loglinear_average_zero_crossing {a r : ℝ} (ha : 0 < a) (hr : 0 < r)
    {A B C : ℝ} {k : ℕ} (hk : 0 < k)
    (he : (gammaPartition ha hr).average (fun y ↦ A+B*Real.log y+C*y) k=0) :
    ∃ x ∈ Ioo ((k:ℝ)*r) (((k:ℝ)+1)*r), A+B*Real.log x+C*x=0 := by
  let l := (k:ℝ)*r
  let u := ((k:ℝ)+1)*r
  have hl : 0 < l := mul_pos (Nat.cast_pos.mpr hk) hr
  have hlu : l < u := by dsimp [l,u]; nlinarith
  let g (y : ℝ) := A+B*Real.log y+C*y
  let f (y : ℝ) := g y*gammaPDFReal a 1 y
  have hc (y : ℝ) (hy : 0 < y) : ContinuousAt f y := by
    have h1 : ContinuousAt g y := by
      unfold g
      fun_prop (disch := exact hy.ne')
    exact h1.mul (gammaPDF_continuousAt_pos a 1 hy)
  have hm : Measurable f := by
    unfold f g
    exact (by fun_prop : Measurable (fun y : ℝ ↦ A+B*Real.log y+C*y)).mul
      (measurable_gammaPDFReal a 1)
  let F (x : ℝ) := ∫ y in l..x, f y
  have hd (x : ℝ) (hx : 0 < x) : HasDerivAt F (f x) x := by
    apply intervalIntegral.integral_hasDerivAt_right
    · apply ContinuousOn.intervalIntegrable
      intro y hy
      exact (hc y ((lt_min hl hx).trans_le hy.1)).continuousWithinAt
    · exact hm.stronglyMeasurable.stronglyMeasurableAtFilter
    · exact hc x hx
  have hF : ContinuousOn F (Icc l u) := fun x hx ↦ (hd x (hl.trans_le hx.1)).continuousAt.continuousWithinAt
  have hEq : F l=F u := by
    unfold F
    rw [intervalIntegral.integral_same,intervalIntegral.integral_of_le hlu.le]
    rw [gammaPartition_average_eq] at he
    change (∫ y in Ioc l u,f y)/UnivariateML.Discrete3DGamma.cellProb a r k=0 at he
    exact ((div_eq_zero_iff.mp he).resolve_right
      (UnivariateML.AllFreeDGamma.cell_positive ha hr k).ne').symm
  obtain ⟨x,hx,hz⟩ := exists_hasDerivAt_eq_zero hlu hF hEq
    (fun x hx ↦ hd x (hl.trans hx.1))
  exact ⟨x,hx,(mul_eq_zero.mp hz).resolve_right (gammaPDFReal_pos ha one_pos (hl.trans hx.1)).ne'⟩

theorem jointScore_projection_zero {a r : ℝ} (ha : 0 < a) (hr : 0 < r) {v : V}
    (h : ∀ k, ⟪jointScore a r k,v⟫_ℝ=0) : v=0 := by
  let := isProbabilityMeasure_gammaMeasure ha one_pos
  let := law_probability ha hr
  let P := gammaPartition ha hr
  let A := -(∫ y, Real.log y ∂gammaMeasure a 1)*v 0+a*(v 1/r)
  let B := v 0
  let C := -(v 1/r)
  have hz (k : ℕ) : P.average (fun y ↦ A+B*Real.log y+C*y) k=0 := by
    have hh := h k
    simp only [PiLp.inner_apply,Real.inner_apply,Fin.sum_univ_two,jointScore,Fin.isValue,Matrix.cons_val_zero,
      Matrix.cons_val_one,Matrix.cons_val_fin_one] at hh
    rw [shapeScore_average ha hr] at hh
    have he := rateScore_average ha (Real.log r) k
    rw [gammaPartition_average_eq,Real.exp_log hr] at he
    rw [← gammaPartition_average_eq ha hr k] at he
    rw [he] at hh
    have hi := (latent_memLp ha).1.integrable (by norm_num)
    have hj := (latent_memLp ha).2.integrable (by norm_num)
    have hR : P.average (fun y ↦ a-y) k = a-P.average id k := by
      unfold CellPartition.Partition.average
      rw [integral_sub (integrable_const _) hj.integrableOn,integral_const,smul_eq_mul]
      have hme : ((gammaMeasure a 1).restrict (P.cell k)).real univ = (gammaMeasure a 1).real (P.cell k) := by
        simp [measureReal_def]
      rw [hme]
      field_simp [(P.mass_real_pos k).ne']
      rfl
    change _*v 0 + (P.average (fun y ↦ a-y) k/r)*v 1=0 at hh
    rw [hR] at hh
    unfold CellPartition.Partition.average at *
    let ρ := (gammaMeasure a 1).restrict (P.cell k)
    have hI : (∫ x, A+B*Real.log x+C*x ∂ρ) =
        (∫ x, A+B*Real.log x ∂ρ) + ∫ x, C*x ∂ρ := by
      exact integral_add (μ:=ρ) ((integrable_const A).add (hi.const_mul B).integrableOn)
        (hj.const_mul C).integrableOn
    have hJ : (∫ x, A+B*Real.log x ∂ρ) =
        (∫ _ : ℝ,A ∂ρ)+(∫ x,B*Real.log x ∂ρ) :=
      integral_add (μ:=ρ) (integrable_const A) (hi.const_mul B).integrableOn
    change (∫ x,A+B*Real.log x+C*x ∂ρ)/_ = 0
    rw [hI,hJ,integral_const,smul_eq_mul,integral_const_mul,integral_const_mul]
    unfold ρ
    have hme : ((gammaMeasure a 1).restrict (P.cell k)).real univ = (gammaMeasure a 1).real (P.cell k) := by
      simp [measureReal_def]
    rw [hme]
    dsimp [A,B,C]
    simp only [id_eq] at hh
    change ((∫ x in P.cell k, Real.log x ∂gammaMeasure a 1)/(gammaMeasure a 1).real (P.cell k) - _) * _ + _ = 0 at hh
    field_simp [(P.mass_real_pos k).ne',hr.ne'] at hh ⊢
    linarith
  obtain ⟨x,hx,hx0⟩ := loglinear_average_zero_crossing ha hr (k:=1) (by omega) (hz 1)
  obtain ⟨y,hy,hy0⟩ := loglinear_average_zero_crossing ha hr (k:=3) (by omega) (hz 3)
  obtain ⟨z,hz',hz0⟩ := loglinear_average_zero_crossing ha hr (k:=5) (by omega) (hz 5)
  norm_num at hx hy hz'
  obtain ⟨hB,hC⟩ := three_loglinear_zeros (by linarith [hx.1])
    (by linarith [hx.2,hy.1]) (by linarith [hy.2,hz'.1]) hx0 hy0 hz0
  have hv1 : v 1=0 := by dsimp [C] at hC; exact (div_eq_zero_iff.mp (neg_eq_zero.mp hC)).resolve_right hr.ne'
  ext i
  fin_cases i
  · exact hB
  · exact hv1

@[expose] noncomputable def information (a r : ℝ) : Matrix (Fin 2) (Fin 2) ℝ :=
  fun i j ↦ cov[fun z ↦ jointScore a r z i,fun z ↦ jointScore a r z j;(law a r)]

theorem jointScore_projection_memLp {a r : ℝ} (ha : 0 < a) (hr : 0 < r) (v : V) :
    MemLp (fun z ↦ ⟪jointScore a r z,v⟫_ℝ) 2 (law a r) := by
  simp only [PiLp.inner_apply,Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (jointScore_memLp ha hr i).mul_const (v i)

theorem jointScore_mean {a r : ℝ} (ha : 0 < a) (hr : 0 < r) (v : V) :
    (∫ z, ⟪jointScore a r z,v⟫_ℝ ∂(law a r)) = 0 := by
  let := law_probability ha hr
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [integral_finsetSum _ (fun i _ ↦ ((jointScore_memLp ha hr i).integrable
    (by norm_num)).mul_const (v i))]
  simp [integral_mul_const,jointScore_mean_coord ha hr]

theorem jointScore_variance {a r : ℝ} (ha : 0 < a) (hr : 0 < r) (v : V) :
    Var[fun z ↦ ⟪jointScore a r z,v⟫_ℝ;(law a r)] =
      ⟪op (information a r) v,v⟫_ℝ := by
  let := law_probability ha hr
  have h := jointScore_memLp ha hr
  rw [← covariance_self (jointScore_projection_memLp ha hr v).aemeasurable,
    real_inner_comm v (op (information a r) v),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,
    Finset.mul_sum,information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem information_posDef {a r : ℝ} (ha : 0 < a) (hr : 0 < r) :
    (information a r).PosDef := by
  let := law_probability ha hr
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply,information,covariance_comm]
  intro x hx
  let v : V := WithLp.toLp 2 x
  suffices hv : 0 < Var[fun z ↦ ⟪jointScore a r z,v⟫_ℝ;(law a r)] by
    rw [jointScore_variance ha hr,real_inner_comm,Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (jointScore_projection_memLp ha hr v) hzero
  have hzero' : ∀ k, ⟪jointScore a r k,v⟫_ℝ = 0 := by
    rw [jointScore_mean ha hr v] at hae
    intro k
    by_contra hneq
    have hsub : {k} ⊆ {j | ⟪jointScore a r j,v⟫_ℝ ≠ 0} := by
      intro j hj
      have he : j=k := mem_singleton_iff.mp hj
      subst j
      exact hneq
    have hh := measure_mono (μ:=law a r) hsub
    have hz : law a r {j | ⟪jointScore a r j,v⟫_ℝ ≠ 0}=0 := mem_ae_iff.mp hae
    rw [hz,law_cell] at hh
    exact (not_le_of_gt (ENNReal.ofReal_pos.mpr (UnivariateML.AllFreeDGamma.cell_positive ha hr k))) hh
  exact hx (congrArg WithLp.ofLp (jointScore_projection_zero ha hr hzero'))

theorem jointScoreMoments {a r : ℝ} (ha : 0 < a) (hr : 0 < r) :
    ScoreMoments (law a r) (jointScore a r) (information a r) :=
  ⟨information_posDef ha hr,Measurable.of_discrete,
    jointScore_projection_memLp ha hr,jointScore_mean ha hr,jointScore_variance ha hr⟩


end Asymptotics.DiscreteGamma

end
