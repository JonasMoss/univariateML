module

public import Asymptotics.ExpFamily.Coordinates
public import Asymptotics.ExpFamily.DataTransform
public import UnivariateML.Family.Discrete2
import Mathlib.Analysis.SpecificLimits.Basic
import Mathlib.Topology.Algebra.InfiniteSum.NatInt
import Mathlib.Tactic.FinCases

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix InnerProductSpace
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.DiscreteLaplaceHeld

abbrev Parameter := EuclideanSpace ℝ (Fin 1)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 1)
def embed (r : ℝ) : Parameter := WithLp.toLp 2 (fun _ ↦ r)
def naturalDomain : Set Parameter := {p | p 0 < 0}
def domain : Set Parameter := {p | p 0 ∈ Ioo 0 1}
def statistic (x : ℤ) : Parameter := embed x.natAbs

theorem statistic_inner (x : ℤ) (p : Parameter) :
    ⟪statistic x,p⟫_ℝ = (x.natAbs:ℝ)*p 0 := by
  simp [statistic,embed,PiLp.inner_apply,Fin.sum_univ_one,mul_comm]

noncomputable def logDensity (x : ℤ) (p : Parameter) : ℝ :=
  UnivariateML.DiscreteLaplace.logLik (x.natAbs:ℝ) (p 0)

noncomputable def partition (q : Parameter) : ℝ :=
  Real.log (1+Real.exp (q 0))-Real.log (1-Real.exp (q 0))

noncomputable def report (q : Parameter) : Parameter := embed (Real.exp (q 0))
noncomputable def toNatural (p : Parameter) : Parameter := embed (Real.log (p 0))

theorem logDensity_eq (x : ℤ) (q : Parameter) :
    logDensity x (report q) = ⟪statistic x,q⟫_ℝ-partition q := by
  rw [statistic_inner]
  unfold logDensity partition UnivariateML.DiscreteLaplace.logLik report embed
  change Real.log (1-Real.exp (q 0))-Real.log (1+Real.exp (q 0))+
    (x.natAbs:ℝ)*Real.log (Real.exp (q 0)) = _
  rw [Real.log_exp]
  ring

theorem mass_sum {b : ℝ} (hb : b ∈ Ioo 0 1) :
    HasSum (fun x : ℤ ↦ ((1-b)/(1+b))*b^x.natAbs) 1 := by
  let C := (1-b)/(1+b)
  have hb0 : 0 < b := hb.1
  have hb1 : b < 1 := hb.2
  have h0 := (hasSum_geometric_of_lt_one hb0.le hb1).mul_left C
  have h1 := (hasSum_geometric_of_lt_one hb0.le hb1).mul_left (C*b)
  have hpos : HasSum (fun n : ℕ ↦ C*b^((n:ℤ).natAbs)) (C*(1-b)⁻¹) := by
    simpa using h0
  have hneg : HasSum (fun n : ℕ ↦ C*b^((-((n:ℤ)+1)).natAbs)) (C*b*(1-b)⁻¹) := by
    have he : (fun n : ℕ ↦ C*b^((-((n:ℤ)+1)).natAbs)) = fun n : ℕ ↦ C*b*b^n := by
      funext n
      have ha : (-((n:ℤ)+1)).natAbs = n+1 := by
        rw [Int.natAbs_neg]
        omega
      rw [ha,pow_succ]
      ring
    rw [he]
    exact h1
  have hsum := HasSum.of_nat_of_neg_add_one (f := fun x : ℤ ↦ C*b^x.natAbs) hpos hneg
  have he : C*(1-b)⁻¹+C*b*(1-b)⁻¹=1 := by dsimp [C]; field_simp [show 1-b ≠ 0 by linarith,show 1+b ≠ 0 by positivity]
  rwa [he] at hsum

theorem normalized {q : Parameter} (hq : q ∈ naturalDomain) :
    (∫⁻ x, ENNReal.ofReal (Real.exp (⟪statistic x,q⟫_ℝ-partition q)) ∂Measure.count) = 1 := by
  let b := Real.exp (q 0)
  have hb : b ∈ Ioo 0 1 := ⟨Real.exp_pos _,Real.exp_lt_one_iff.mpr hq⟩
  have he (x : ℤ) : Real.exp (⟪statistic x,q⟫_ℝ-partition q) = (1-b)/(1+b)*b^x.natAbs := by
    rw [← logDensity_eq]
    unfold logDensity UnivariateML.DiscreteLaplace.logLik report embed
    change Real.exp (Real.log (1-b)-Real.log (1+b)+(x.natAbs:ℝ)*Real.log b) = _
    have h0 : 0 < b := hb.1
    have h1 : 0 < 1-b := sub_pos.mpr hb.2
    rw [Real.exp_add,Real.exp_sub,Real.exp_log h1,Real.exp_log (by positivity),
      Real.exp_nat_mul,Real.exp_log h0]
  rw [lintegral_count]
  simp_rw [he]
  have hb0 : 0 < b := hb.1
  have hb1 : 0 < 1-b := sub_pos.mpr hb.2
  rw [← ENNReal.ofReal_tsum_of_nonneg
    (fun x ↦ by positivity : ∀ x : ℤ, 0 ≤ (1-b)/(1+b)*b^x.natAbs) (mass_sum hb).summable,
    (mass_sum hb).tsum_eq,ENNReal.ofReal_one]

noncomputable def model : ExpFamily.Model ℤ 1 where
  base := Measure.count
  statistic := statistic
  measurable_statistic := Measurable.of_discrete
  domain := naturalDomain
  isOpen_domain := isOpen_lt (PiLp.continuous_apply 2 _ 0) continuous_const
  convex_domain := by
    intro p hp q hq a b ha hb hab
    change a*p 0+b*q 0 < 0
    have hp0 : p 0<0 := hp
    have hq0 : q 0<0 := hq
    rcases eq_or_lt_of_le ha with rfl | h
    · have : b=1 := by linarith
      simpa [this] using hq0
    · exact add_neg_of_neg_of_nonpos (mul_neg_of_pos_of_neg h hp0) (mul_nonpos_of_nonneg_of_nonpos hb hq0.le)
  partition := partition
  normalized := fun _ h ↦ normalized h

theorem minimal {q : Parameter} (hq : q ∈ naturalDomain) : model.MinimalAt q := by
  letI := model.isProbabilityMeasure_law hq
  apply Matrix.posDef_iff_dotProduct_mulVec.mpr
  constructor
  · ext i j
    have hij : i=j := Subsingleton.elim _ _
    subst j
    simp
  · intro x hx
    let v : Parameter := WithLp.toLp 2 x
    rw [← Matrix.inner_toEuclideanCLM,real_inner_comm]
    change 0 < ⟪op (model.information q) v,v⟫_ℝ
    rw [model.information_form hq]
    apply lt_of_le_of_ne' (variance_nonneg _ _)
    intro hz
    have hae := ae_eq_integral_of_variance_eq_zero (model.directional_partition_moments hq v).1 hz
    have hac : (Measure.count : Measure ℤ) ≪ model.law q := by
      apply withDensity_absolutelyContinuous'
      · exact Measurable.of_discrete.aemeasurable
      · exact Eventually.of_forall fun _ ↦ (ENNReal.ofReal_pos.mpr (Real.exp_pos _)).ne'
    have he (z : ℤ) : model.projection v z = ∫ x, model.projection v x ∂model.law q :=
      (ae_iff_of_countable.mp (hac.ae_eq hae)) z (by simp)
    have h0 := he 0
    have h1 := he 1
    change ⟪statistic 0,v⟫_ℝ = _ at h0
    change ⟪statistic 1,v⟫_ℝ = _ at h1
    rw [statistic_inner] at h0 h1
    norm_num at h0 h1
    apply hx
    funext i
    have hi : i=0 := Subsingleton.elim _ _
    subst i
    change v 0=0
    linarith

theorem report_mem {q : Parameter} (hq : q ∈ naturalDomain) : report q ∈ domain :=
  ⟨Real.exp_pos _,Real.exp_lt_one_iff.mpr hq⟩
theorem natural_mem {p : Parameter} (hp : p ∈ domain) : toNatural p ∈ naturalDomain :=
  Real.log_neg hp.1 hp.2
theorem report_inverse {p : Parameter} (hp : p ∈ domain) : report (toNatural p) = p := by
  ext i
  have hi : i=0 := Subsingleton.elim _ _
  subst i
  change Real.exp (Real.log (p 0))=p 0
  exact Real.exp_log hp.1

theorem report_deriv (q : Parameter) :
    HasFDerivAt report (op (Matrix.diagonal (fun _ ↦ Real.exp (q 0)))) q := by
  let pr := EuclideanSpace.proj (𝕜 := ℝ) (0 : Fin 1)
  let lift : ℝ →L[ℝ] Parameter := (1 : ℝ →L[ℝ] ℝ).smulRight (embed 1)
  have he (r : ℝ) : lift r = embed r := by
    ext i
    change r*(1:ℝ)=r
    ring
  have h := lift.hasFDerivAt.comp q ((Real.hasDerivAt_exp (q 0)).comp_hasFDerivAt q pr.hasFDerivAt)
  convert h using 1
  · funext x
    exact (he _).symm
  · ext x i
    have hi : i=0 := Subsingleton.elim _ _
    subst i
    simp [lift,pr,Matrix.ofLp_toEuclideanCLM,Matrix.mulVec,dotProduct,embed,mul_comm]

/-- The true signed count law, with integer location fixed. -/
noncomputable def law (μ : ℤ) (p : Parameter) : Measure ℤ :=
  (model.law (toNatural p)).map (fun x ↦ x+μ)

noncomputable def physicalLogDensity (μ x : ℤ) (p : Parameter) : ℝ :=
  logDensity (x-μ) p

noncomputable def information (p : Parameter) : Matrix (Fin 1) (Fin 1) ℝ :=
  Reparam.targetInformation
    (Matrix.diagonal (fun _ ↦ Real.exp ((toNatural p) 0))) (model.information (toNatural p))

theorem mle_limit_centered {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (model.law (toNatural p)))
    (m : EstimatorSequence Ω Parameter) (hm : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  let q := toNatural p
  have hq : q ∈ model.domain := natural_mem hp
  have hA : IsUnit (Matrix.diagonal (fun _ : Fin 1 ↦ Real.exp (q 0))) := by
    apply (Matrix.isUnit_iff_isUnit_det _).mpr
    simp
  have hL (n : ℕ) : ∀ᵐ ω ∂P, ∃ c : ℝ, EqOn
      (sampleLogLikelihood sample logDensity n ω ∘ report)
      (fun q ↦ sampleLogLikelihood sample model.logDensity n ω q+c) model.domain := by
    apply ae_of_all
    intro ω
    refine ⟨0,fun u hu ↦ ?_⟩
    change (∑ i ∈ Finset.range n, logDensity (sample.obs i ω) (report u)) =
      (∑ i ∈ Finset.range n, model.logDensity (sample.obs i ω) u)+0
    rw [add_zero]
    exact Finset.sum_congr rfl fun i _ ↦ logDensity_eq _ _
  have hmeas (f : Parameter → ℝ) (hf : Measurable f) : Measurable (fun x ↦ embed (f x)) :=
    (WithLp.measurable_toLp 2 (Fin 1 → ℝ)).comp (Measurable.of_eval fun _ ↦ hf)
  have h := model.mle_limit_reparam hq (minimal hq) sample
    (fun _ h ↦ report_mem h) (fun _ h ↦ natural_mem h) (fun _ h ↦ report_inverse h)
    (hmeas _ (Real.measurable_exp.comp (PiLp.continuous_apply 2 _ 0).measurable))
    (hmeas _ (Real.measurable_log.comp (PiLp.continuous_apply 2 _ 0).measurable))
    hA (report_deriv q) hL m hm
  rw [report_inverse hp] at h
  exact h

theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (μ : ℤ) {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law μ p))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample (physicalLogDensity μ) domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  have he : (law μ p).map (fun x ↦ x-μ) = model.law (toNatural p) := by
    unfold law
    rw [Measure.map_map Measurable.of_discrete Measurable.of_discrete]
    simp [Function.comp_def]
  let s := sample.mapObservations (e := fun x ↦ x-μ) Measurable.of_discrete
  let t : IIDSample P (model.law (toNatural p)) := ⟨s.obs,s.independent,fun i ↦ he ▸ s.law i⟩
  apply mle_limit_centered hp t m
  exact hm

end Asymptotics.DiscreteLaplaceHeld
