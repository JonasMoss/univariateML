module

public import Asymptotics.Families.DiscreteLaplaceAtoms
public import Asymptotics.Basic.Limit
public import Asymptotics.Reparam.Delta
import Mathlib.Analysis.SpecialFunctions.Sqrt
import Mathlib.Analysis.SpecificLimits.Normed
import Mathlib.MeasureTheory.Integral.Bochner.SumMeasure
import all Asymptotics.Families.DiscreteLaplaceAtoms

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.DiscreteLaplaceAtoms

noncomputable def absDev (μ : ℤ) (x : ℤ) : ℝ := (x-μ).natAbs

theorem natMoment_sum {b : ℝ} (hb : b ∈ Ioo 0 1) (k : ℕ) :
    Summable (fun j : ℤ ↦ (j.natAbs:ℝ)^k*b^j.natAbs) := by
  rw [summable_int_iff_summable_nat_and_neg]
  have hs := summable_pow_mul_geometric_of_norm_lt_one (R := ℝ) k
    (show ‖b‖ < 1 by rw [Real.norm_of_nonneg hb.1.le]; exact hb.2)
  constructor <;> simpa using hs

theorem natMoment_tsum {b : ℝ} (hb : b ∈ Ioo 0 1) {k : ℕ} (hk : 0 < k) :
    (∑' j : ℤ, (j.natAbs:ℝ)^k*b^j.natAbs) =
      2*(∑' n : ℕ, (n:ℝ)^k*b^n) := by
  let f : ℤ → ℝ := fun j ↦ (j.natAbs:ℝ)^k*b^j.natAbs
  have he : Function.Even f := by intro j; simp [f]
  change (∑' j : ℤ, f j) = _
  rw [tsum_int_eq_zero_add_two_mul_tsum_pnat he (natMoment_sum hb k)]
  have hh : (∑' n : ℕ+, f n) = ∑' n : ℕ+, (fun j : ℕ ↦ (j:ℝ)^k*b^j) n := by
    apply tsum_congr
    intro n
    simp [f]
  rw [hh,tsum_pnat_eq_tsum_succ (f := fun j : ℕ ↦ (j:ℝ)^k*b^j)]
  have hs := summable_pow_mul_geometric_of_norm_lt_one (R := ℝ) k
    (show ‖b‖ < 1 by rw [Real.norm_of_nonneg hb.1.le]; exact hb.2)
  rw [hs.tsum_eq_zero_add]
  simp [f,zero_pow hk.ne']

theorem centeredMoment {b : ℝ} (hb : b ∈ Ioo 0 1) (k : ℕ) :
    Integrable (fun j : ℤ ↦ (j.natAbs:ℝ)^k) (centeredLaw b hb : Measure ℤ) ∧
    (∫ j : ℤ, (j.natAbs:ℝ)^k ∂(centeredLaw b hb : Measure ℤ)) =
      (1-b)/(1+b)*(∑' j : ℤ, (j.natAbs:ℝ)^k*b^j.natAbs) := by
  let μ : Measure ℤ := centeredLaw b hb
  have hm (j : ℤ) : μ.real {j} = ((1-b)/(1+b))*b^j.natAbs := by
    have h := law_mass 0 j b hb
    change ((centeredLaw b hb).map (fun j : ℤ ↦ j+0) : Measure ℤ).real {j} = _ at h
    rw [ProbabilityMeasure.toMeasure_map,show (fun j : ℤ ↦ j+0) = id by funext j; simp,
      Measure.map_id,sub_zero] at h
    exact h
  have hs : Summable (fun j : ℤ ↦ μ.real {j} * ‖(j.natAbs:ℝ)^k‖) := by
    have hh := (natMoment_sum hb k).mul_left ((1-b)/(1+b))
    convert hh using 1 <;> try rfl
    funext j
    rw [hm,Real.norm_of_nonneg (by positivity)]
    ring
  have hi : Integrable (fun j : ℤ ↦ (j.natAbs:ℝ)^k) μ := by
    rw [← Measure.sum_smul_dirac μ]
    exact integrable_sum_dirac (fun j ↦ measure_ne_top μ {j}) hs
  refine ⟨hi,?_⟩
  rw [integral_countable hi,← tsum_mul_left]
  apply tsum_congr
  intro j
  rw [hm,smul_eq_mul]
  ring

theorem absDev_moments (μ : ℤ) {b : ℝ} (hb : b ∈ Ioo 0 1) :
    MemLp (absDev μ) 2 (law μ b hb : Measure ℤ) ∧
      (∫ x, absDev μ x ∂(law μ b hb : Measure ℤ)) = 2*b/(1-b^2) ∧
      (∫ x, (absDev μ x)^2 ∂(law μ b hb : Measure ℤ)) = 2*b/(1-b)^2 := by
  have hnorm : ‖b‖ < 1 := by rw [Real.norm_of_nonneg hb.1.le]; exact hb.2
  have hi1 := centeredMoment hb 1
  have hi2 := centeredMoment hb 2
  have hmap (k : ℕ) :
      Integrable (fun x ↦ (absDev μ x)^k) (law μ b hb : Measure ℤ) ∧
        (∫ x, (absDev μ x)^k ∂(law μ b hb : Measure ℤ)) =
          ∫ j : ℤ, (j.natAbs:ℝ)^k ∂(centeredLaw b hb : Measure ℤ) := by
    have he : (fun j : ℤ ↦ (absDev μ (j+μ))^k) = fun j ↦ (j.natAbs:ℝ)^k := by
      funext j
      simp [absDev]
    unfold law
    rw [ProbabilityMeasure.toMeasure_map]
    refine ⟨?_,?_⟩
    · rw [integrable_map_measure (by fun_prop) (by fun_prop)]
      simpa only [Function.comp_def,he] using (centeredMoment hb k).1
    · rw [integral_map (by fun_prop) (by fun_prop)]
      exact congrArg (fun f : ℤ → ℝ ↦ ∫ x, f x ∂(centeredLaw b hb : Measure ℤ)) he
  refine ⟨(memLp_two_iff_integrable_sq (by fun_prop)).2 (hmap 2).1,?_⟩
  constructor
  · have hh := (hmap 1).2
    simp only [pow_one] at hh
    rw [hh,← show (∫ j : ℤ, (j.natAbs:ℝ)^1 ∂(centeredLaw b hb : Measure ℤ)) =
        ∫ j : ℤ, (j.natAbs:ℝ) ∂(centeredLaw b hb : Measure ℤ) by simp,hi1.2,
      natMoment_tsum hb (by norm_num : 0 < 1)]
    simp only [pow_one,tsum_coe_mul_geometric_of_norm_lt_one hnorm]
    field_simp [show 1+b ≠ 0 by linarith [hb.1], show 1-b ≠ 0 by linarith [hb.2],
      show 1-b^2 ≠ 0 by nlinarith [hb.1,hb.2]]
    <;> ring
  · rw [(hmap 2).2,hi2.2,natMoment_tsum hb (by norm_num : 0 < 2),tsum_sq_mul_geometric_of_norm_lt_one hnorm]
    field_simp [show 1+b ≠ 0 by linarith [hb.1], show 1-b ≠ 0 by linarith [hb.2],
      show 1-b^2 ≠ 0 by nlinarith [hb.1,hb.2]]
    <;> ring

theorem absDev_variance (μ : ℤ) {b : ℝ} (hb : b ∈ Ioo 0 1) :
    Var[absDev μ; (law μ b hb : Measure ℤ)] = 2*b*(1+b^2)/(1-b^2)^2 := by
  obtain ⟨hL,h1,h2⟩ := absDev_moments μ hb
  rw [variance_eq_sub hL,h1]
  change (∫ x, (absDev μ x)^2 ∂(law μ b hb : Measure ℤ)) - _ = _
  rw [h2]
  field_simp [show 1-b ≠ 0 by linarith [hb.2], show 1-b^2 ≠ 0 by nlinarith [hb.1,hb.2]]
  <;> ring

/-- Actual absolute deviations in an iid sample obey the explicit scalar CLT. -/
theorem absDev_clt {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (μ : ℤ) {b : ℝ} (hb : b ∈ Ioo 0 1)
    (s : IIDSample P (law μ b hb : Measure ℤ)) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ (Real.sqrt (n:ℝ))⁻¹ *
      ((∑ i ∈ Finset.range n, absDev μ (s.obs i ω)) - (n:ℝ)*(2*b/(1-b^2))))
      atTop id (fun _ ↦ P) (gaussianReal 0 (2*b*(1+b^2)/(1-b^2)^2).toNNReal) := by
  let X (i : ℕ) (ω : Ω) := absDev μ (s.obs i ω)
  obtain ⟨hL,h1,h2⟩ := absDev_moments μ hb
  have hx : MemLp (X 0) 2 P := (s.law 0).memLp_comp hL
  have hm : (∫ ω, X 0 ω ∂P) = 2*b/(1-b^2) :=
    ((s.law 0).integral_comp Measurable.of_discrete.aestronglyMeasurable).trans h1
  have hv : Var[X 0; P] = 2*b*(1+b^2)/(1-b^2)^2 := by
    rw [variance_eq_sub hx,hm]
    change (∫ ω, (absDev μ (s.obs 0 ω))^2 ∂P) - _ = _
    have hm2 := (s.law 0).integral_comp (f := fun x ↦ (absDev μ x)^2) Measurable.of_discrete.aestronglyMeasurable
    change (∫ ω, (absDev μ (s.obs 0 ω))^2 ∂P) = _ at hm2
    rw [hm2,h2]
    field_simp [show 1-b ≠ 0 by linarith [hb.2], show 1-b^2 ≠ 0 by nlinarith [hb.1,hb.2]]
    <;> ring
  have hy : HasLaw id (gaussianReal 0 Var[X 0;P].toNNReal)
      (gaussianReal 0 (2*b*(1+b^2)/(1-b^2)^2).toNNReal) := by
    rw [hv]
    exact ⟨aemeasurable_id,Measure.map_id⟩
  have hc := tendstoInDistribution_inv_sqrt_mul_sum_sub (X := X) hy hx
    (s.independent.comp (fun _ ↦ absDev μ) (fun _ ↦ Measurable.of_discrete))
    (fun i ↦ by
      change IdentDistrib (absDev μ ∘ s.obs i) (absDev μ ∘ s.obs 0) P P
      exact (s.identDistrib i 0).comp (show Measurable (absDev μ) from Measurable.of_discrete))
  rw [hm] at hc
  exact hc

/-- Derivative of the reported geometric probability as a function of
mean absolute deviation, and its exact inverse-information identity. -/
theorem scale_derivative_information {b : ℝ} (hb : b ∈ Ioo 0 1) :
    let d := 2*b/(1-b^2)
    let v := 2*b*(1+b^2)/(1-b^2)^2
    let D := (1-b^2)^2/(2*(1+b^2))
    UnivariateML.DiscreteLaplace.scale d = b ∧
      HasDerivAt UnivariateML.DiscreteLaplace.scale D d ∧
      D^2*v = (v/b^2)⁻¹ := by
  intro d v D
  have hs : 0 < 1-b^2 := by nlinarith [hb.1,hb.2]
  have hs' : 0 < (1+b^2)/(1-b^2) := div_pos (by positivity) hs
  have hroot : Real.sqrt (1+d^2) = (1+b^2)/(1-b^2) := by
    have he : ((1+b^2)/(1-b^2))^2 = 1+d^2 := by
      dsimp [d]
      field_simp
      ring
    have hsq := Real.sq_sqrt (show 0 ≤ 1+d^2 by positivity)
    have hnon := Real.sqrt_nonneg (1+d^2)
    nlinarith
  have hscale : UnivariateML.DiscreteLaplace.scale d = b := by
    unfold UnivariateML.DiscreteLaplace.scale
    rw [hroot]
    dsimp [d]
    field_simp (discharger := positivity)
    ring
  refine ⟨hscale,?_,?_⟩
  · have hd := ((hasDerivAt_id d).pow 2).const_add 1
    have hsqrt := hd.sqrt (by positivity : 1+d^2 ≠ 0)
    have hdiv := (hasDerivAt_id d).div (hsqrt.add_const 1)
      (by positivity : Real.sqrt (1+d^2)+1 ≠ 0)
    convert hdiv using 1
    · funext x
      rfl
    · simp only [id_eq,Pi.pow_apply, Nat.cast_ofNat, Nat.reduceSub, pow_one] 
      rw [hroot]
      dsimp [D,d]
      field_simp (discharger := positivity)
      <;> ring
  · dsimp [D,v]
    field_simp (discharger := positivity)
    <;> ring

/-- The closed-form geometric-scale fit based on the mean absolute
deviation has its inverse-information Gaussian limit. An arbitrary
measurable version of the empirical mean gives the same experiment. -/
theorem heldLocation_scale_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (μ : ℤ) {b : ℝ} (hb : b ∈ Ioo 0 1)
    (s : IIDSample P (law μ b hb : Measure ℤ))
    (m : EstimatorSequence Ω ℝ)
    (hm : ∀ n, m.estimate n =ᵐ[P] fun ω ↦ (∑ i ∈ Finset.range n, absDev μ (s.obs i ω))/(n:ℝ)) :
    let v := 2*b*(1+b^2)/(1-b^2)^2
    let D := (1-b^2)^2/(2*(1+b^2))
    TendstoInDistribution
      (rootNError (fun n ω ↦ UnivariateML.DiscreteLaplace.scale (m.estimate n ω)) b)
      atTop (fun z : ℝ ↦ D*z) (fun _ ↦ P) (gaussianReal 0 v.toNNReal) := by
  intro v D
  let d := 2*b/(1-b^2)
  have hclt := absDev_clt μ hb s
  have hclt' : TendstoInDistribution (rootNError m.estimate d) atTop id (fun _ ↦ P)
      (gaussianReal 0 v.toNNReal) := by
    apply hclt.congr
    · intro n
      filter_upwards [hm n] with ω hω
      rw [rootNError,smul_eq_mul,hω]
      by_cases hn : n = 0
      · subst n
        simp
      · have hnR : 0 < (n:ℝ) := Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn)
        have hs := Real.sq_sqrt hnR.le
        have hs0 := Real.sqrt_pos.2 hnR
        dsimp [d]
        field_simp [hnR.ne',hs0.ne']
        rw [hs]
    · exact ae_of_all _ fun x ↦ rfl
  obtain ⟨hscale,hD,_⟩ := scale_derivative_information hb
  change UnivariateML.DiscreteLaplace.scale d = b at hscale
  have hmeas : Measurable UnivariateML.DiscreteLaplace.scale := by
    unfold UnivariateML.DiscreteLaplace.scale
    apply Continuous.measurable
    apply continuous_id.div
    · fun_prop
    · intro x
      positivity
  have hh := Reparam.delta_method (m := m) (hD.hasFDerivAt) hmeas hclt'
  rw [hscale] at hh
  convert hh using 1 <;> try rfl
  funext z
  change D*z = z*D
  ring

/-- Exact joint argmax in the interior with probability one eventually:
the integer location is recovered and the scale is the explicit function
of the empirical absolute deviation. -/
theorem allFree_argmax_exact {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (μ : ℤ) {b : ℝ} (hb : b ∈ Ioo 0 1)
    (s : IIDSample P (law μ b hb : Measure ℤ)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ (z : ℤ × ℝ) (hz : z.2 ∈ Ioo 0 1),
      IsMaxOn (fun t : ℤ × ℝ ↦ UnivariateML.DiscreteLaplace.logLik
        (UnivariateML.DiscreteLaplace.deviation (fun i : Fin n ↦ s.obs i ω) t.1) t.2)
        {t | t.2 ∈ Ioo 0 1} z ↔
      z.1 = μ ∧ z.2 = UnivariateML.DiscreteLaplace.scale
        ((∑ i ∈ Finset.range n, absDev μ (s.obs i ω))/(n:ℝ)) := by
  haveI : IsProbabilityMeasure (law μ b hb : Measure ℤ) := inferInstance
  have hm := absDev_moments μ hb
  have hmean := s.empiricalMean_tendsto_ae (f := absDev μ) Measurable.of_discrete
    (hm.1.integrable (by norm_num))
  rw [hm.2.1] at hmean
  have hpos : 0 < 2*b/(1-b^2) := div_pos (by positivity [hb.1]) (by nlinarith [hb.1,hb.2])
  filter_upwards [location_exact μ b hb s,hmean] with ω hloc hmean
  filter_upwards [hloc,hmean.eventually (Ioi_mem_nhds hpos)] with n hn hd
  let x : Fin n → ℤ := fun i ↦ s.obs i ω
  let d := UnivariateML.DiscreteLaplace.deviation x μ
  have he : d = (∑ i ∈ Finset.range n, absDev μ (s.obs i ω))/(n:ℝ) := by
    unfold d UnivariateML.DiscreteLaplace.deviation UnivariateML.Laplace.meanAbsDev
    rw [← Fin.sum_univ_eq_sum_range]
    congr 1
    apply Finset.sum_congr rfl
    intro i _
    simp [absDev,Nat.cast_natAbs,Int.cast_abs,Int.cast_sub,x]
  have hd' : 0 < d := by
    rw [he,div_eq_inv_mul,← smul_eq_mul]
    exact hd
  obtain ⟨hscale,hbest⟩ := UnivariateML.DiscreteLaplace.scale_mle hd'
  intro z hz
  constructor
  · intro h
    have hloc' : z.1=μ := by
      by_contra hne
      have hh := h (show (μ,z.2) ∈ {t : ℤ × ℝ | t.2 ∈ Ioo 0 1} from hz)
      change UnivariateML.DiscreteLaplace.logLik d z.2 ≤
        UnivariateML.DiscreteLaplace.logLik (UnivariateML.DiscreteLaplace.deviation x z.1) z.2 at hh
      exact (hn z.1 hne).not_ge ((UnivariateML.DiscreteLaplace.scale_order hz).mp hh)
    refine ⟨hloc',?_⟩
    rw [← he]
    apply (hbest _ hz).1
    intro t ht
    have hh := h (show (μ,t) ∈ {t : ℤ × ℝ | t.2 ∈ Ioo 0 1} from ht)
    change UnivariateML.DiscreteLaplace.logLik d t ≤
      UnivariateML.DiscreteLaplace.logLik (UnivariateML.DiscreteLaplace.deviation x z.1) z.2 at hh
    rw [hloc'] at hh
    exact hh
  · rintro ⟨hloc',hfit⟩ t ht
    change UnivariateML.DiscreteLaplace.logLik (UnivariateML.DiscreteLaplace.deviation x t.1) t.2 ≤
      UnivariateML.DiscreteLaplace.logLik (UnivariateML.DiscreteLaplace.deviation x z.1) z.2
    rw [hloc',hfit,← he]
    have hle : d ≤ UnivariateML.DiscreteLaplace.deviation x t.1 := by
      by_cases hh : t.1 = μ
      · simp [d,hh]
      · exact (hn _ hh).le
    exact ((UnivariateML.DiscreteLaplace.scale_order ht).mpr hle).trans
      ((hbest _ hscale).2 rfl ht)

/-- The all-free sample maximization event implies exact equality with
the held-location explicit estimator with probability tending to one;
the root-n limit therefore transfers without a rate condition on the
exceptional location-selection event. -/
theorem allFree_scale_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (μ : ℤ) {b : ℝ} (hb : b ∈ Ioo 0 1)
    (s : IIDSample P (law μ b hb : Measure ℤ))
    (est : EstimatorSequence Ω (ℤ × ℝ))
    (hfit : Tendsto (fun n ↦ P {ω | ¬ ((est.estimate n ω).2 ∈ Ioo 0 1 ∧
       IsMaxOn (fun t : ℤ × ℝ ↦ UnivariateML.DiscreteLaplace.logLik
        (UnivariateML.DiscreteLaplace.deviation (fun i : Fin n ↦ s.obs i ω) t.1) t.2)
        {t | t.2 ∈ Ioo 0 1} (est.estimate n ω))}) atTop (𝓝 0)) :
    let v := 2*b*(1+b^2)/(1-b^2)^2
    let D := (1-b^2)^2/(2*(1+b^2))
    Tendsto (fun n ↦ P {ω | (est.estimate n ω).1 ≠ μ}) atTop (𝓝 0) ∧
    TendstoInDistribution (rootNError (fun n ω ↦ (est.estimate n ω).2) b)
      atTop (fun z : ℝ ↦ D*z) (fun _ ↦ P) (gaussianReal 0 v.toNNReal) := by
  intro v D
  let mean (n : ℕ) (ω : Ω) := (∑ i ∈ Finset.range n, absDev μ (s.obs i ω))/(n:ℝ)
  have hmeas (n : ℕ) : AEMeasurable (mean n) P := by
    unfold mean
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦
      (show Measurable (absDev μ) from Measurable.of_discrete).comp_aemeasurable (s.law i).aemeasurable).div_const _
  let m : EstimatorSequence Ω ℝ := ⟨fun n ↦ (hmeas n).mk (mean n),fun n ↦ (hmeas n).measurable_mk⟩
  have hm : ∀ n, m.estimate n =ᵐ[P] mean n := fun n ↦ (hmeas n).ae_eq_mk.symm
  let G (n : ℕ) : Set Ω := {ω | ∀ (z : ℤ × ℝ) (hz : z.2 ∈ Ioo 0 1),
      IsMaxOn (fun t : ℤ × ℝ ↦ UnivariateML.DiscreteLaplace.logLik
        (UnivariateML.DiscreteLaplace.deviation (fun i : Fin n ↦ s.obs i ω) t.1) t.2)
        {t | t.2 ∈ Ioo 0 1} z ↔
      z.1 = μ ∧ z.2 = UnivariateML.DiscreteLaplace.scale (mean n ω)}
  have hGe : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n := allFree_argmax_exact μ hb s
  have hG : ∀ n, NullMeasurableSet (G n) P := by
    intro n
    let H : Set (Fin n → ℤ) := {x | ∀ (z : ℤ × ℝ) (hz : z.2 ∈ Ioo 0 1),
      IsMaxOn (fun t : ℤ × ℝ ↦ UnivariateML.DiscreteLaplace.logLik
        (UnivariateML.DiscreteLaplace.deviation x t.1) t.2) {t | t.2 ∈ Ioo 0 1} z ↔
        z.1 = μ ∧ z.2 = UnivariateML.DiscreteLaplace.scale ((∑ i : Fin n, absDev μ (x i))/(n:ℝ))}
    have he : G n = (fun ω (i : Fin n) ↦ s.obs i ω) ⁻¹' H := by
      ext ω
      simp only [G,H,mem_setOf_eq,mem_preimage,mean]
      rw [Fin.sum_univ_eq_sum_range (f := fun i : ℕ ↦ absDev μ (s.obs i ω))]
    rw [he]
    exact (AEMeasurable.of_eval fun i : Fin n ↦ (s.law i).aemeasurable).nullMeasurableSet_preimage MeasurableSet.of_discrete
  have hsame : ∀ᵐ ω ∂P, ∀ n, (ω ∈ toMeasurable P (G n)) ↔ (ω ∈ G n) :=
    ae_all_iff.mpr fun n ↦ (hG n).toMeasurable_ae_eq
  have hGe' : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ toMeasurable P (G n) := by
    filter_upwards [hsame,hGe] with ω hh hg
    filter_upwards [hg] with n hn
    exact (hh n).mpr hn
  have hg' := tendsto_measure_compl_of_ae_eventually (fun n ↦ measurableSet_toMeasurable P (G n)) hGe'
  have hg : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    apply hg'.congr
    intro n
    exact measure_congr (hG n).toMeasurable_ae_eq.compl
  let B (n : ℕ) : Set Ω := {ω | ¬ ((est.estimate n ω).2 ∈ Ioo 0 1 ∧
       IsMaxOn (fun t : ℤ × ℝ ↦ UnivariateML.DiscreteLaplace.logLik
        (UnivariateML.DiscreteLaplace.deviation (fun i : Fin n ↦ s.obs i ω) t.1) t.2)
        {t | t.2 ∈ Ioo 0 1} (est.estimate n ω))}
  have hsum : Tendsto (fun n ↦ P (G n)ᶜ+P (B n)) atTop (𝓝 0) := by
    simpa [B] using hg.add hfit
  have hmatch (n : ℕ) (ω : Ω) (hG : ω ∈ G n) (hB : ω ∉ B n) :
      (est.estimate n ω).1 = μ ∧
      (est.estimate n ω).2 = UnivariateML.DiscreteLaplace.scale (mean n ω) := by
    have hh := not_not.mp hB
    exact (hG _ hh.1).mp hh.2
  constructor
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hsum
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ (measure_mono (t := (G n)ᶜ ∪ B n) (fun ω hw ↦ by
      by_contra h
      exact hw (hmatch n ω (not_not.mp (fun hn ↦ h (Or.inl hn))) (fun hn ↦ h (Or.inr hn))).1)).trans
      (measure_union_le _ _)
  · have hlim := heldLocation_scale_limit μ hb s m hm
    apply limit_of_sub_tendstoInMeasure hlim
    · intro n
      have hme : Measurable (fun ω ↦ (est.estimate n ω).2) := measurable_snd.comp (est.measurable_estimate n)
      unfold rootNError
      exact ((measurable_const (a := Real.sqrt (n:ℝ))).smul (hme.sub (measurable_const (a := b)))).aemeasurable
    · rw [tendstoInMeasure_iff_norm]
      intro ε hε
      apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hsum
        (Eventually.of_forall fun _ ↦ bot_le)
      apply Eventually.of_forall
      intro n
      have hsub : {ω | ε ≤ ‖rootNError (fun k ω ↦ (est.estimate k ω).2) b n ω -
        rootNError (fun k ω ↦ UnivariateML.DiscreteLaplace.scale (m.estimate k ω)) b n ω - 0‖} ≤ᵐ[P]
        ((G n)ᶜ ∪ B n) := by
        filter_upwards [hm n] with ω hω hbad
        by_contra h
        have hh := hmatch n ω (not_not.mp (fun hn ↦ h (Or.inl hn))) (fun hn ↦ h (Or.inr hn))
        simp [rootNError,hh.2,hω,hε.not_ge] at hbad
      exact (measure_mono_ae hsub).trans (measure_union_le _ _)

end Asymptotics.DiscreteLaplaceAtoms
end
