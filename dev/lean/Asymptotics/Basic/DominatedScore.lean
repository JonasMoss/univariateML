module

public import Asymptotics.Basic.ScoreCovariance
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.InnerProductSpace.LinearMap

set_option linter.style.header false

/-! # Score identities under a common density envelope

## Deviations

Densities and their scores are differentiable throughout one neighborhood.
Observation measurability is only required there. The bound controls the density times the squared score and Hessian norm.
Neither nonsingularity nor a fourth moment is required.
-/
@[expose] public section
open Set Filter Topology MeasureTheory RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace

namespace Asymptotics
variable {d : ℕ} {X : Type*} [MeasurableSpace X] {μ ν : Measure X}
local notation "V" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

noncomputable def scoreOuter (v : V) : V →L[ℝ] V :=
  (innerSL ℝ v).smulRight v

theorem norm_scoreOuter (v : V) : ‖scoreOuter v‖ = ‖v‖^2 := by
  rw [scoreOuter,ContinuousLinearMap.norm_smulRight_apply,innerSL_apply_norm,pow_two]

/-- Consequences at the truth, before any rank or coordinate restriction. -/
structure ScoreIdentities (ν : Measure X) (s : X → V) (H : X → V →L[ℝ] V) : Prop where
  integrable : Integrable s ν
  outer : Integrable (fun x ↦ scoreOuter (s x)) ν
  hessian : Integrable H ν
  centered : (∫ x, s x ∂ν) = 0
  mean : (∫ x, H x ∂ν) = -(∫ x, scoreOuter (s x) ∂ν)

/-- Centering uses only the density derivative, even if a moving join
prevents differentiation of the score there. -/
theorem centeredWeightedScore (f : X → V → ℝ) (s : X → V → V)
    {p : V} {K : Set V} (hk : K ∈ 𝓝 p)
    (hf : ∀ q ∈ K, Measurable (fun x ↦ f x q))
    (hs : ∀ q ∈ K, Measurable (fun x ↦ s x q))
    (hn : ∀ q ∈ K, (∫ x, f x q ∂μ) = 1)
    (hd : ∀ x q, q ∈ K → HasFDerivAt (f x) (f x q • innerSL ℝ (s x q)) q)
    {W : X → ℝ} (hw : Integrable W μ)
    (hb : ∀ x q, q ∈ K → ‖f x q • s x q‖ ≤ W x) :
    (∫ x, f x p • s x p ∂μ) = 0 := by
  let F (q : V) (x : X) := f x q • s x q
  let D (q : V) (x : X) := f x q • innerSL ℝ (s x q)
  have hpk := mem_of_mem_nhds hk
  have hi : Integrable (F p) μ := hw.mono' ((hf p hpk).smul (hs p hpk)).aestronglyMeasurable
    (ae_of_all _ fun x ↦ hb x p hpk)
  have hder := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (F:=fun t x ↦ f x t) (F':=D) (μ:=μ) hk
    (eventually_of_mem hk fun t ht ↦ (hf t ht).aestronglyMeasurable)
    (Integrable.of_integral_ne_zero ((hn p hpk).trans_ne one_ne_zero))
    ((hf p hpk).smul ((innerSL ℝ).continuous.measurable.comp (hs p hpk))).aestronglyMeasurable
    (ae_of_all _ fun x t ht ↦ by
      simpa only [F,D,norm_smul,innerSL_apply_norm] using hb x t ht)
    hw (ae_of_all _ hd)
  have he : (fun t ↦ ∫ x, f x t ∂μ) =ᶠ[𝓝 p] fun _ ↦ (1:ℝ) :=
    eventually_of_mem hk hn
  have hzero := (hder.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_const 1 p)
  have hh := (innerSL ℝ).integral_comp_comm hi
  simp only [F,map_smul] at hh
  change (∫ x, D p x ∂μ) = innerSL ℝ (∫ x, F p x ∂μ) at hh
  rw [hzero] at hh
  change (∫ x, F p x ∂μ) = 0
  exact norm_eq_zero.mp (by rw [← innerSL_apply_norm ℝ,← hh,norm_zero])

/-- Differentiate the normalizer and then the centered density-weighted score.
Both steps use the same bound, evaluated at matching parameters. -/
theorem dominatedScore (f : X → V → ℝ) (s : X → V → V) (H : X → V → V →L[ℝ] V)
    {p : V} {K : Set V} (hk : K ∈ 𝓝 p)
    (hlaw : ν = μ.withDensity fun x ↦ ENNReal.ofReal (f x p))
    (hf : ∀ q ∈ K, Measurable (fun x ↦ f x q))
    (hs : ∀ q ∈ K, Measurable (fun x ↦ s x q))
    (hH : Measurable (fun x ↦ H x p))
    (hn : ∀ q ∈ K, (∫ x, f x q ∂μ) = 1)
    (hp : ∀ x q, q ∈ K → 0 ≤ f x q)
    (hd : ∀ x q, q ∈ K → HasFDerivAt (f x) (f x q • innerSL ℝ (s x q)) q)
    (hg : ∀ x q, q ∈ K → HasFDerivAt (s x) (H x q) q)
    {W : X → ℝ} (hw : Integrable W μ)
    (hb : ∀ x q, q ∈ K → f x q * (1 + ‖s x q‖^2 + ‖H x q‖) ≤ W x) :
    ScoreIdentities ν (fun x ↦ s x p) (fun x ↦ H x p) := by
  let F (q : V) (x : X) := f x q • s x q
  let G (q : V) (x : X) := f x q • (H x q + scoreOuter (s x q))
  have hpk := mem_of_mem_nhds hk
  have hm (q) (hq : q ∈ K) : Measurable (F q) := (hf q hq).smul (hs q hq)
  have ho : Measurable (fun x ↦ scoreOuter (s x p)) := by
    have hc : Continuous (scoreOuter (d:=d)) :=
      ((ContinuousLinearMap.smulRightL ℝ V V).continuous.comp
        (innerSL ℝ).continuous).clm_apply continuous_id
    exact hc.measurable.comp (hs p hpk)
  have hbound (x q) (hq : q ∈ K) : ‖F q x‖ ≤ W x := by
    rw [show F q x = f x q • s x q from rfl,norm_smul,Real.norm_of_nonneg (hp x q hq)]
    refine le_trans (mul_le_mul_of_nonneg_left ?_ (hp x q hq)) (hb x q hq)
    nlinarith [norm_nonneg (H x q),sq_nonneg (‖s x q‖-1)]
  have hi (q) (hq : q ∈ K) : Integrable (F q) μ :=
    hw.mono' (hm q hq).aestronglyMeasurable (ae_of_all _ fun x ↦ hbound x q hq)
  have hz (q) (hq : K ∈ 𝓝 q) : (∫ x, F q x ∂μ) = 0 :=
    centeredWeightedScore f s hq hf hs hn hd hw hbound
  have hbG (x q) (hq : q ∈ K) : ‖G q x‖ ≤ W x := by
    unfold G
    rw [norm_smul,Real.norm_of_nonneg (hp x q hq)]
    refine le_trans (mul_le_mul_of_nonneg_left ((norm_add_le _ _).trans ?_) (hp x q hq))
      (hb x q hq)
    rw [norm_scoreOuter]
    linarith
  have hder := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (F:=F) (F':=G) (μ:=μ) hk (eventually_of_mem hk fun q hq ↦ (hm q hq).aestronglyMeasurable)
    (hi p hpk) ((hf p hpk).smul (hH.add ho)).aestronglyMeasurable (ae_of_all _ hbG) hw
    (ae_of_all _ fun x q hq ↦ by
      refine ((hd x q hq).smul (hg x q hq)).congr_fderiv ?_
      ext v
      simp [G,scoreOuter,ContinuousLinearMap.smulRight_apply,smul_add,smul_smul,add_comm])
  have he : (fun t ↦ ∫ x, F t x ∂μ) =ᶠ[𝓝 p] fun _ ↦ (0:V) :=
    (eventually_eventually_nhds.mpr hk).mono hz
  have hzero := (hder.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_const 0 p)
  have hf' := (hf p hpk).ennreal_ofReal
  have ht := ae_of_all μ fun x ↦ ENNReal.ofReal_lt_top (r:=f x p)
  have hr (x) := ENNReal.toReal_ofReal (hp x p hpk)
  have hint {g : X → V →L[ℝ] V} (hm' : Measurable g)
      (hb' : ∀ x, ‖g x‖ ≤ 1 + ‖s x p‖^2 + ‖H x p‖) : Integrable g ν := by
    rw [hlaw,integrable_withDensity_iff_integrable_smul' hf' ht]
    apply hw.mono' ((hf'.ennreal_toReal.smul hm').aestronglyMeasurable)
    filter_upwards [] with x
    change ‖(ENNReal.ofReal (f x p)).toReal • g x‖ ≤ W x
    rw [norm_smul,hr,Real.norm_of_nonneg (hp x p hpk)]
    exact (mul_le_mul_of_nonneg_left (hb' x) (hp x p hpk)).trans (hb x p hpk)
  have io := hint ho (fun x ↦ by rw [norm_scoreOuter]; linarith [norm_nonneg (H x p)])
  have ih := hint hH (fun x ↦ by linarith [sq_nonneg ‖s x p‖])
  refine ⟨?_,io,ih,?_,?_⟩
  · rw [hlaw,integrable_withDensity_iff_integrable_smul' hf' ht]
    simpa only [hr,F] using hi p hpk
  · rw [hlaw,integral_withDensity_eq_integral_toReal_smul hf' ht]
    simpa only [hr,F] using hz p hk
  · apply eq_neg_of_add_eq_zero_left
    rw [← integral_add ih io,hlaw,integral_withDensity_eq_integral_toReal_smul hf' ht]
    simpa only [hr,G] using hzero

variable {s : X → EuclideanSpace ℝ (Fin d)} {H : X → EuclideanSpace ℝ (Fin d) →L[ℝ] EuclideanSpace ℝ (Fin d)}

theorem ScoreIdentities.coord_sq (h : ScoreIdentities ν s H) (i : Fin d) :
    Integrable (fun x ↦ (s x i)^2) ν := by
  apply h.outer.norm.mono' (((PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin d ↦ ℝ) i).continuous.comp_aestronglyMeasurable h.integrable.aestronglyMeasurable).pow 2)
  filter_upwards [] with x
  change ‖(s x i)^2‖ ≤ ‖scoreOuter (s x)‖
  rw [norm_scoreOuter,norm_pow]
  exact pow_le_pow_left₀ (norm_nonneg _) (PiLp.norm_apply_le (s x) i) 2

/-- Convert the operator integral to the reported matrix in any dimension. -/
theorem ScoreIdentities.matrix (h : ScoreIdentities ν s H) {I : Matrix (Fin d) (Fin d) ℝ}
    (he : ∀ i j, I i j = ∫ x, s x i * s x j ∂ν) :
    (∫ x, scoreOuter (s x) ∂ν) = op I := by
  ext v i
  rw [ContinuousLinearMap.integral_apply h.outer v]
  let pr := PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin d ↦ ℝ) i
  have hi := (ContinuousLinearMap.apply ℝ V v).integrable_comp h.outer
  have ha := pr.integral_comp_comm hi
  change (∫ x, scoreOuter (s x) v i ∂ν) = (∫ x, scoreOuter (s x) v ∂ν) i at ha
  rw [← ha]
  have hright : (op I v) i = ∑ j : Fin d, I i j*v j := by
    rw [show (op I v) i = (I*ᵥ v.ofLp) i from congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
    rfl
  rw [hright]
  have hleft (x : X) : scoreOuter (s x) v i =
      ∑ j : Fin d, (s x i*s x j)*v j := by
    simp [scoreOuter,ContinuousLinearMap.smulRight_apply,PiLp.inner_apply,
      smul_eq_mul,Finset.sum_mul]
    exact Finset.sum_congr rfl fun j _ ↦ by ring
  simp_rw [hleft,he]
  rw [integral_finsetSum]
  · exact Finset.sum_congr rfl fun j _ ↦ integral_mul_const _ _
  · intro j _
    have hm (k : Fin d) : MemLp (fun x ↦ s x k) 2 ν :=
      (memLp_two_iff_integrable_sq ((PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin d ↦ ℝ) k).continuous.comp_aestronglyMeasurable h.integrable.aestronglyMeasurable)).mpr (h.coord_sq k)
    exact ((hm i).integrable_mul (hm j)).mul_const _

end Asymptotics
end
