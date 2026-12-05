module

public import Asymptotics.Families.FoldnormLimit
public import Asymptotics.Face.StudentT
import all Asymptotics.Face.StudentT
public import Asymptotics.ExpFamily.DataTransform
import Mathlib.Analysis.Calculus.Taylor

set_option linter.style.header false

public section

open Real Set MeasureTheory ProbabilityTheory Filter Topology
open scoped ENNReal NNReal
namespace Asymptotics.FoldnormSymmetryExpansion
open Foldnorm

theorem T_zero : T 0 = 0 := by norm_num [T]

theorem T_smooth : ContDiff ℝ 5 T := by
  unfold T
  fun_prop (disch := intro; positivity)

noncomputable def D2 (z : ℝ) := -2*T z*(1-(T z)^2)
noncomputable def D3 (z : ℝ) := (-2+6*(T z)^2)*(1-(T z)^2)
noncomputable def D4 (z : ℝ) := (16*T z-24*(T z)^3)*(1-(T z)^2)
noncomputable def D5 (z : ℝ) := (16-120*(T z)^2+120*(T z)^4)*(1-(T z)^2)

theorem D2_deriv (z : ℝ) : HasDerivAt (fun y ↦ 1-(T y)^2) (D2 z) z := by
  convert (hasDerivAt_const z (1:ℝ)).sub ((hasDerivAt_T z).pow 2) using 1
  unfold D2
  ring

theorem D3_deriv (z : ℝ) : HasDerivAt D2 (D3 z) z := by
  unfold D2 D3
  convert (((hasDerivAt_T z).const_mul (-2)).mul (D2_deriv z)) using 1
  unfold D2
  ring

theorem D4_deriv (z : ℝ) : HasDerivAt D3 (D4 z) z := by
  unfold D3 D4
  have h := (((hasDerivAt_T z).pow 2).const_mul 6).const_add (-2)
  convert (h.mul (D2_deriv z)) using 1 <;> unfold D2 <;> simp only [Pi.pow_apply,Pi.sub_apply] <;> ring

theorem D5_deriv (z : ℝ) : HasDerivAt D4 (D5 z) z := by
  unfold D4 D5
  have h := ((hasDerivAt_T z).const_mul 16).sub (((hasDerivAt_T z).pow 3).const_mul 24)
  convert (h.mul (D2_deriv z)) using 1
  unfold D2
  simp only [Pi.pow_apply,Pi.sub_apply]
  ring

theorem iterated_T : iteratedDeriv 1 T = (fun z ↦ 1-(T z)^2) ∧
    iteratedDeriv 2 T = D2 ∧ iteratedDeriv 3 T = D3 ∧
    iteratedDeriv 4 T = D4 ∧ iteratedDeriv 5 T = D5 := by
  have h1 : iteratedDeriv 1 T = (fun z ↦ 1-(T z)^2) := by
    rw [iteratedDeriv_one]
    exact funext fun z ↦ (hasDerivAt_T z).deriv
  have h2 : iteratedDeriv 2 T = D2 := by
    rw [show 2=1+1 by decide,iteratedDeriv_succ,h1]
    exact funext fun z ↦ (D2_deriv z).deriv
  have h3 : iteratedDeriv 3 T = D3 := by
    rw [show 3=2+1 by decide,iteratedDeriv_succ,h2]
    exact funext fun z ↦ (D3_deriv z).deriv
  have h4 : iteratedDeriv 4 T = D4 := by
    rw [show 4=3+1 by decide,iteratedDeriv_succ,h3]
    exact funext fun z ↦ (D4_deriv z).deriv
  have h5 : iteratedDeriv 5 T = D5 := by
    rw [show 5=4+1 by decide,iteratedDeriv_succ,h4]
    exact funext fun z ↦ (D5_deriv z).deriv
  exact ⟨h1,h2,h3,h4,h5⟩

theorem D5_bound (z : ℝ) : |D5 z| ≤ 256 := by
  have ht := T_bounds z
  have ht2 : |T z|^2 ≤ 1 := by nlinarith [abs_nonneg (T z)]
  have ht4 : |T z|^4 ≤ 1 := by
    calc |T z|^4 = (|T z|^2)^2 := by ring
      _ ≤ 1 := by nlinarith [sq_nonneg (|T z|^2)]
  have hz2 : (T z)^2 = |T z|^2 := (sq_abs _).symm
  have hz4 : (T z)^4 = |T z|^4 := by calc
    (T z)^4 = ((T z)^2)^2 := by ring
    _ = (|T z|^2)^2 := by rw [hz2]
    _ = |T z|^4 := by ring
  have hb : |16-120*(T z)^2+120*(T z)^4| ≤ 256 := by
    rw [hz2,hz4,abs_le]
    constructor <;> nlinarith [sq_nonneg (|T z|),pow_nonneg (abs_nonneg (T z)) 4]
  have hc : |1-(T z)^2| ≤ 1 := by
    rw [hz2,abs_le]
    constructor <;> nlinarith
  unfold D5
  rw [abs_mul]
  exact (mul_le_mul hb hc (abs_nonneg _) (by norm_num)).trans (by norm_num)

theorem T_remainder_nonneg (z : ℝ) (hz : 0 ≤ z) :
    |T z-z+z^3/3| ≤ 256*z^5 := by
  rcases hz.eq_or_lt with h | h
  · subst z
    norm_num [T_zero]
  have h1 := iterated_T.1
  have h2 := iterated_T.2.1
  have h3 := iterated_T.2.2.1
  have h4 := iterated_T.2.2.2.1
  have h5 := iterated_T.2.2.2.2
  have hw (n : ℕ) (y : ℝ) (hy : y ∈ Icc 0 z) :
      iteratedDerivWithin n T (Icc 0 z) y = iteratedDeriv n T y := by
    apply iteratedDerivWithin_eq_iteratedDeriv (uniqueDiffOn_Icc h)
      (by unfold T; fun_prop (disch := positivity)) hy
  have ht := taylor_mean_remainder_bound (n:=4) (a:=0) (b:=z) (x:=z)
    (C:=256) T_smooth.contDiffOn (by simp [h.le]) (by
      intro y hy
      rw [hw 5 y hy,h5,Real.norm_eq_abs]
      exact D5_bound y)
  rw [taylorWithinEval_succ T 3,taylorWithinEval_succ T 2,
    taylorWithinEval_succ T 1,taylorWithinEval_succ T 0,taylor_within_zero_eval] at ht
  rw [hw 1 0 (by simp [h.le]),hw 2 0 (by simp [h.le]),
    hw 3 0 (by simp [h.le]),hw 4 0 (by simp [h.le]),
    h1,h2,h3,h4] at ht
  norm_num [T_zero,D2,D3,D4,Real.norm_eq_abs,abs_of_pos h] at ht
  have he : |T z-z+z^3/3| = |T z-(z-z^3/3)| := by congr 1; ring
  rw [he]
  have ht' : |T z-(z-z^3/3)| ≤ 256*z^5/24 := by
    convert ht using 1 <;> ring
  exact ht'.trans (by nlinarith [pow_nonneg h.le 5])

theorem T_remainder (z : ℝ) : |T z-z+z^3/3| ≤ 256*|z|^5 := by
  rcases le_total 0 z with hz | hz
  · simpa [abs_of_nonneg hz] using T_remainder_nonneg z hz
  · have h := T_remainder_nonneg (-z) (neg_nonneg.mpr hz)
    rw [T_odd] at h
    rw [abs_of_nonpos hz]
    convert h using 1
    rw [← abs_neg]
    congr 1
    ring

/-- At unit held scale the score equation divided by the positive
location has a linear term in squared location, with a global sixth
sample-moment remainder. -/
theorem scaled_score_expansion {n : ℕ} (x : Fin n → ℝ) (m : ℝ) (hm : 0 < m) :
    |(∑ i, (x i*T (m*x i)/m-1)) -
      ((∑ i, ((x i)^2-1)) - m^2/3*(∑ i, (x i)^4))| ≤
      256*m^4*(∑ i, |x i|^6) := by
  have he (i : Fin n) :
      |x i*T (m*x i)/m-1 - ((x i)^2-1-m^2/3*(x i)^4)| ≤
        256*m^4*|x i|^6 := by
    have h := T_remainder (m*x i)
    have h' := mul_le_mul_of_nonneg_left h (abs_nonneg (x i/m))
    have hEq : x i*T (m*x i)/m-1 - ((x i)^2-1-m^2/3*(x i)^4) =
        (x i/m)*(T (m*x i)-(m*x i)+(m*x i)^3/3) := by field_simp; ring
    rw [hEq,abs_mul]
    apply h'.trans_eq
    rw [abs_div,abs_mul,abs_of_pos hm,mul_pow]
    field_simp
  have h := Finset.abs_sum_le_sum_abs (fun i : Fin n ↦
    x i*T (m*x i)/m-1-((x i)^2-1-m^2/3*(x i)^4)) Finset.univ
  have h' := h.trans (Finset.sum_le_sum fun i _ ↦ he i)
  simpa only [Finset.sum_sub_distrib,Finset.mul_sum] using h'

/-- A deterministic oracle for the positive score root. This is the
higher-order local algebra required for the held-scale face. -/
theorem positive_root_bound {n : ℕ} (x : Fin n → ℝ) (m : ℝ) (hm : 0 < m)
    (hroot : ∑ i, (x i*T (m*x i)/m-1) = 0) :
    |(∑ i, ((x i)^2-1)) - m^2/3*(∑ i, (x i)^4)| ≤
      256*m^4*(∑ i, |x i|^6) := by
  have h := scaled_score_expansion x m hm
  rw [hroot,zero_sub,abs_neg] at h
  exact h

@[expose] noncomputable def point (m : ℝ) : Parameter := WithLp.toLp 2 ![m,1]

theorem held_log_deriv (x m : ℝ) :
    HasDerivAt (fun t ↦ logDensity x (point t)) (x*T (m*x)-m) m := by
  have h := ((hasDerivAt_id m).mul_const x)
  have hq := (((hasDerivAt_const m x).sub (hasDerivAt_id m)).pow 2).div_const 2
  have hc := (hasDerivAt_correction (m*x)).comp m h
  have hd := ((hasDerivAt_const m (-Real.log (2*Real.pi)/2)).sub hq).add hc
  convert hd using 1
  · funext t
    simp [Foldnorm.logDensity,point]
    congr 4 <;> ring
  · simp only [Pi.sub_apply,id_eq]
    ring

theorem held_score_root {n : ℕ} (x : Fin n → ℝ) (m : ℝ) (hm : 0 < m)
    (hmax : IsMaxOn (fun t ↦ ∑ i, logDensity (x i) (point t)) (Ici 0) m) :
    ∑ i, (x i*T (m*x i)/m-1) = 0 := by
  have hd : HasDerivAt (fun t ↦ ∑ i, logDensity (x i) (point t))
      (∑ i, (x i*T (m*x i)-m)) m :=
    HasDerivAt.fun_sum fun i _ ↦ held_log_deriv (x i) m
  have hlocal : IsLocalMax (fun t ↦ ∑ i, logDensity (x i) (point t)) m :=
    hmax.isLocalMax (Ici_mem_nhds hm)
  have hz := hlocal.deriv_eq_zero
  rw [hd.deriv] at hz
  have he (i : Fin n) : x i*T (m*x i)/m-1 = (x i*T (m*x i)-m)/m := by field_simp
  simp_rw [he,← Finset.sum_div,hz,zero_div]

/-- With positive fourth moment bounded below and controlled sixth moment,
a small positive score root has squared location bounded by the absolute
sample second-moment discrepancy. The bound also applies to a zero MLE. -/
theorem held_deterministic_rate {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (m : ℝ) (hm : 0 ≤ m)
    (hmax : IsMaxOn (fun t ↦ ∑ i, logDensity (x i) (point t)) (Ici 0) m)
    (h4 : (n:ℝ) ≤ ∑ i, (x i)^4)
    (h6 : ∑ i, |x i|^6 ≤ 32*(n:ℝ))
    (hsmall : m^2 ≤ 1/49152) :
    (n:ℝ)*m^2 ≤ 6*|∑ i, ((x i)^2-1)| := by
  rcases hm.eq_or_lt with h | h
  · rw [← h]
    simp
  have hroot := held_score_root x m h hmax
  have hb := positive_root_bound x m h hroot
  have hb' := (abs_le.mp hb).1
  have hA : m^2/3*(n:ℝ) ≤ m^2/3*(∑ i, (x i)^4) :=
    mul_le_mul_of_nonneg_left h4 (by positivity)
  have hB : 256*m^4*(∑ i, |x i|^6) ≤ 256*m^4*(32*(n:ℝ)) :=
    mul_le_mul_of_nonneg_left h6 (by positivity)
  have hC : 256*m^4*(32*(n:ℝ)) ≤ m^2*(n:ℝ)/6 := by
    have hh := mul_le_mul_of_nonneg_right hsmall (show 0 ≤ m^2*(n:ℝ) by positivity)
    nlinarith
  have hD := le_abs_self (∑ i : Fin n, ((x i)^2-1))
  linarith

theorem point_isometry : Isometry point := by
  apply Isometry.of_dist_eq
  intro x y
  rw [dist_eq_norm,dist_eq_norm]
  change ‖point x-point y‖ = ‖x-y‖
  rw [EuclideanSpace.norm_eq]
  simp [point,Fin.sum_univ_two,Real.norm_eq_abs,Real.sqrt_sq_eq_abs,sq_abs]

theorem even_moment (k : ℕ) :
    (∫ x, x^(2*k) ∂law (point 0)) = ∫ x, x^(2*k) ∂gaussianReal 0 1 := by
  rw [law_integral_even _ _ (by fun_prop) (fun x ↦ by rw [neg_pow,show (-1:ℝ)^(2*k)=1 by
    rw [pow_mul]; norm_num,one_mul])]
  congr 2
  simp [point]
  rfl

theorem moment2 : (∫ x, x^2 ∂law (point 0))=1 := by
  simpa using (even_moment 1).trans Face.StudentT.gaussian_even_moments.1

theorem moment4 : (∫ x, x^4 ∂law (point 0))=3 := by
  simpa using (even_moment 2).trans Face.StudentT.gaussian_even_moments.2.1

theorem moment6 : (∫ x, |x|^6 ∂law (point 0))=15 := by
  have he : (fun x : ℝ ↦ |x|^6) = fun x ↦ x^6 := by
    ext x
    rw [show (6:ℕ)=2*3 by decide,pow_mul,pow_mul,sq_abs]
  rw [he]
  simpa using (even_moment 3).trans Face.StudentT.gaussian_even_moments.2.2.1

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem held_consistent (sample : IIDSample P (law (point 0)))
    (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (point t)) (Ici 0) m) :
    Consistent P m.estimate 0 := by
  have hp : point 0 ∈ domain := by simp [point,domain]
  obtain ⟨a,b,B,ha,hab,hB,hconf⟩ := confined hp sample
  apply Held.consistent_of_excludes sample point_isometry hp (K := box a b B)
    ⟨1,one_pos,hconf⟩ (fun ε hε ↦ compact_separation hp sample ha ε hε) m
  have he : point ⁻¹' domain = Ici (0:ℝ) := by ext x; simp [point,domain]
  rwa [he]

theorem score_clt (sample : IIDSample P (law (point 0))) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ (sqrt (n:ℝ))⁻¹ *
      ∑ i ∈ Finset.range n, ((sample.obs i ω)^2-1)) atTop id (fun _ ↦ P) (gaussianReal 0 2) := by
  let f := fun x : ℝ ↦ x^2-1
  have hf : Measurable f := by unfold f; fun_prop
  have hx : Integrable (fun x : ℝ ↦ x^2) (law (point 0)) := by
    simpa [sq_abs] using integrable_abs_pow (point 0) 2
  have hfmean : (∫ x, f x ∂law (point 0)) = 0 := by
    unfold f
    rw [integral_sub hx (integrable_const _),moment2]
    simp
  have hLp : MemLp f 2 (law (point 0)) := by
    apply (memLp_two_iff_integrable_sq hf.aestronglyMeasurable).mpr
    have he : (fun x : ℝ ↦ (f x)^2) = fun x ↦ x^4-2*x^2+1 := by ext x; unfold f; ring
    rw [he]
    have h4 : Integrable (fun x : ℝ ↦ x^4) (law (point 0)) := by
      convert integrable_abs_pow (point 0) 4 using 1
      ext x; rw [show (4:ℕ)=2*2 by decide,pow_mul,pow_mul,sq_abs]
    exact (h4.sub (hx.const_mul 2)).add (integrable_const _)
  let X := fun n ω ↦ f (sample.obs n ω)
  have hLp' : MemLp (X 0) 2 P := by
    have h := sample.law 0
    rw [← h.map_eq] at hLp
    exact (memLp_map_measure_iff hf.aestronglyMeasurable h.aemeasurable).mp hLp
  have hmean : (∫ ω, X 0 ω ∂P)=0 := by
    change (∫ ω, (f ∘ sample.obs 0) ω ∂P)=0
    rw [(sample.law 0).integral_comp hLp.aestronglyMeasurable,hfmean]
  have hvar : Var[X 0;P] = 2 := by
    rw [variance_eq_sub hLp',hmean,zero_pow (by decide : 2 ≠ 0),sub_zero]
    change (∫ ω, (X 0 ω)^2 ∂P) = 2
    have he : (fun ω ↦ (X 0 ω)^2) = (fun x : ℝ ↦ (f x)^2) ∘ sample.obs 0 := rfl
    rw [he,(sample.law 0).integral_comp (by fun_prop)]
    have he' : (fun x : ℝ ↦ (f x)^2) = fun x ↦ x^4-2*x^2+1 := by ext x; unfold f; ring
    rw [he']
    have h4 : Integrable (fun x : ℝ ↦ x^4) (law (point 0)) := by
      convert integrable_abs_pow (point 0) 4 using 1
      ext x; rw [show (4:ℕ)=2*2 by decide,pow_mul,pow_mul,sq_abs]
    have h2 : Integrable (fun x : ℝ ↦ 2*x^2) (law (point 0)) := hx.const_mul 2
    have hsub : Integrable (fun x : ℝ ↦ x^4-2*x^2) (law (point 0)) := h4.sub h2
    rw [integral_add hsub (integrable_const _),integral_sub h4 h2,integral_const_mul,moment4,moment2]
    norm_num
  have hg : HasLaw (id : ℝ → ℝ) (gaussianReal 0 Var[X 0;P].toNNReal) (gaussianReal 0 2) := by
    refine ⟨measurable_id.aemeasurable,?_⟩
    rw [Measure.map_id,hvar]
    congr 1
    norm_num
  have hc := tendstoInDistribution_inv_sqrt_mul_sum_sub hg hLp'
    (sample.independent.comp (fun _ ↦ f) (fun _ ↦ hf))
    (fun i ↦ (sample.identDistrib i 0).comp hf)
  rw [hmean] at hc
  simpa [X,f] using hc

theorem score_tight (sample : IIDSample P (law (point 0))) :
    BoundedInProbability P (fun (n : ℕ) ω ↦ (sqrt (n:ℝ))⁻¹ *
      ∑ i ∈ Finset.range n, ((sample.obs i ω)^2-1)) :=
  boundedInProbability_of_limit (score_clt sample)

/-- Tightness at the quarter-root rate for every exact MLE sequence
with overwhelming success probability at the unit half-normal truth. -/
theorem held_quarter_rate (sample : IIDSample P (law (point 0)))
    (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (point t)) (Ici 0) m) :
    BoundedInProbability P (fun (n : ℕ) ω ↦ sqrt (sqrt (n:ℝ))*m.estimate n ω) := by
  have hc := held_consistent sample m hm
  have h4 : Integrable (fun x : ℝ ↦ x^4) (law (point 0)) := by
    convert integrable_abs_pow (point 0) 4 using 1
    ext x; rw [show (4:ℕ)=2*2 by decide,pow_mul,pow_mul,sq_abs]
  have h6 := integrable_abs_pow (point 0) 6
  have h4a := sample.empiricalMean_tendsto_ae (f := fun x ↦ x^4) (by fun_prop) h4
  have h6a := sample.empiricalMean_tendsto_ae (f := fun x ↦ |x|^6) (by fun_prop) h6
  rw [moment4] at h4a
  rw [moment6] at h6a
  let G (n : ℕ) : Set Ω := {ω | (n:ℝ) ≤ ∑ i ∈ Finset.range n, (sample.obs i ω)^4 ∧
      (∑ i ∈ Finset.range n, |sample.obs i ω|^6) ≤ 32*(n:ℝ)}
  have hG : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n := by
    filter_upwards [h4a,h6a] with ω hw4 hw6
    filter_upwards [hw4.eventually (Ioi_mem_nhds (by norm_num : (1:ℝ)<3)),
      hw6.eventually (Iio_mem_nhds (by norm_num : (15:ℝ)<32)),
      eventually_gt_atTop (0:ℕ)] with n h4 h6 hn
    have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
    change 1 < (n:ℝ)⁻¹ * ∑ i ∈ Finset.range n, (sample.obs i ω)^4 at h4
    change (n:ℝ)⁻¹ * ∑ i ∈ Finset.range n, |sample.obs i ω|^6 < 32 at h6
    rw [← div_eq_inv_mul] at h4 h6
    exact ⟨by linarith [(lt_div_iff₀ hn').mp h4],by linarith [(div_lt_iff₀ hn').mp h6]⟩
  have hGm (n : ℕ) : NullMeasurableSet (G n) P := by
    have h4m := Finset.aemeasurable_fun_sum (Finset.range n) (fun i _ ↦
      (sample.law i).aemeasurable.pow_const (4:ℕ))
    have h6m := Finset.aemeasurable_fun_sum (Finset.range n) (fun i _ ↦
      (continuous_abs.measurable.comp_aemeasurable (sample.law i).aemeasurable).pow_const (6:ℕ))
    exact (h4m.nullMeasurableSet_preimage measurableSet_Ici).inter
      (h6m.nullMeasurableSet_preimage measurableSet_Iic)
  have hgfail := nullEvent_failure hGm hG
  intro η hη
  have hη4 : 0 < η/4 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hRt⟩ := score_tight sample (η/4) hη4
  have hsmall := (tendstoInMeasure_iff_norm.mp hc) (1/256) (by norm_num)
  refine ⟨sqrt (6*R),sqrt_nonneg _,?_⟩
  filter_upwards [hRt,hgfail.eventually (Iio_mem_nhds hη4),
    hsmall.eventually (Iio_mem_nhds hη4),hm.eventually (Iio_mem_nhds hη4),
    eventually_gt_atTop (0:ℕ)] with n hRtail hGtail hCtail hMtail hn
  let A : Set Ω := {ω | R < ‖(sqrt (n:ℝ))⁻¹ *
      ∑ i ∈ Finset.range n, ((sample.obs i ω)^2-1)‖}
  let B := (G n)ᶜ
  let C : Set Ω := {ω | 1/256 ≤ ‖m.estimate n ω-0‖}
  let D : Set Ω := {ω | ¬ (m.estimate n ω ∈ Ici 0 ∧
    IsMaxOn (sampleLogLikelihood sample (fun x t ↦ logDensity x (point t)) n ω)
      (Ici 0) (m.estimate n ω))}
  have hsub : {ω | sqrt (6*R) < ‖sqrt (sqrt (n:ℝ))*m.estimate n ω‖} ⊆ A∪B∪C∪D := by
    intro ω hw
    by_contra hh
    simp only [mem_union,not_or] at hh
    have hgood : ω ∈ G n := by simpa [B] using hh.1.1.2
    have hfit := not_not.mp hh.2
    have hnonneg : 0 ≤ m.estimate n ω := hfit.1
    have hs : |m.estimate n ω| < 1/256 := by
      have hC : ¬ (1/256 ≤ ‖m.estimate n ω-0‖) := hh.1.2
      have h := not_le.mp hC
      simpa [Real.norm_eq_abs] using h
    have hss : (m.estimate n ω)^2 ≤ 1/49152 := by
      rw [abs_of_nonneg hnonneg] at hs
      nlinarith
    let x : Fin n → ℝ := fun i ↦ sample.obs i ω
    have hmax : IsMaxOn (fun t ↦ ∑ i, logDensity (x i) (point t)) (Ici 0) (m.estimate n ω) := by
      intro t ht
      have h := hfit.2 ht
      change sampleLogLikelihood sample (fun x t ↦ logDensity x (point t)) n ω t ≤ sampleLogLikelihood sample (fun x t ↦ logDensity x (point t)) n ω (m.estimate n ω) at h
      rw [sampleLogLikelihood_eq_fin,sampleLogLikelihood_eq_fin] at h
      exact h
    have h4 : (n:ℝ) ≤ ∑ i, (x i)^4 := by
      rw [show (∑ i : Fin n, (x i)^4) = ∑ i ∈ Finset.range n, (sample.obs i ω)^4 from
        (Finset.sum_range (fun i : ℕ ↦ (sample.obs i ω)^4)).symm]
      exact hgood.1
    have h6 : (∑ i, |x i|^6) ≤ 32*(n:ℝ) := by
      rw [show (∑ i : Fin n, |x i|^6) = ∑ i ∈ Finset.range n, |sample.obs i ω|^6 from
        (Finset.sum_range (fun i : ℕ ↦ |sample.obs i ω|^6)).symm]
      exact hgood.2
    have hb := held_deterministic_rate hn x _ hnonneg hmax h4 h6 hss
    have hA : ¬ (R < ‖(sqrt (n:ℝ))⁻¹ * ∑ i ∈ Finset.range n, ((sample.obs i ω)^2-1)‖) := hh.1.1.1
    have hr := not_lt.mp hA
    change ‖(sqrt (n:ℝ))⁻¹ * ∑ i ∈ Finset.range n, ((sample.obs i ω)^2-1)‖ ≤ R at hr
    have hroot : 0 < sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
    rw [Real.norm_eq_abs,abs_mul,abs_of_nonneg (inv_nonneg.mpr hroot.le)] at hr
    have hb' : sqrt (n:ℝ)*(m.estimate n ω)^2 ≤ 6*R := by
      have he := sq_sqrt (Nat.cast_nonneg n)
      have hsum : (∑ i : Fin n, ((x i)^2-1)) = ∑ i ∈ Finset.range n, ((sample.obs i ω)^2-1) :=
        (Finset.sum_range (fun i : ℕ ↦ (sample.obs i ω)^2-1)).symm
      rw [hsum] at hb
      have hb'' := (div_le_div_of_nonneg_right hb hroot.le)
      have hr' := (mul_le_mul_of_nonneg_left hr (show 0 ≤ (6:ℝ) by norm_num))
      calc
        _ = (n:ℝ)*(m.estimate n ω)^2/sqrt (n:ℝ) := by
          field_simp
          rw [he]
          ring
        _ ≤ 6*|∑ i ∈ Finset.range n, ((sample.obs i ω)^2-1)|/sqrt (n:ℝ) := hb''
        _ ≤ 6*R := by rw [div_eq_mul_inv]; linarith [hr']
    have he : (sqrt (sqrt (n:ℝ))*m.estimate n ω)^2 =
        sqrt (n:ℝ)*(m.estimate n ω)^2 := by rw [mul_pow,sq_sqrt hroot.le]
    have habs : ‖sqrt (sqrt (n:ℝ))*m.estimate n ω‖ ≤ sqrt (6*R) := by
      rw [Real.norm_eq_abs,← sqrt_sq_eq_abs,he]
      exact sqrt_le_sqrt hb'
    exact (not_lt_of_ge habs) hw
  calc
    _ ≤ P (A∪B∪C∪D) := measure_mono hsub
    _ ≤ P A+P B+P C+P D := (measure_union_le _ _).trans (add_le_add
      ((measure_union_le (A∪B) C).trans (add_le_add (measure_union_le A B) le_rfl)) le_rfl)
    _ < η := by
      have ht := ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add hRtail hGtail) hCtail) hMtail
      have he : η/4+η/4+η/4+η/4=η := by
        calc
          _ = (η/4)*4 := by ring
          _ = η := ENNReal.div_mul_cancel (by norm_num) (by simp)
      exact ht.trans_le he.le

@[expose] noncomputable def pointAt (σ m : ℝ) : Parameter := WithLp.toLp 2 ![m,σ]

theorem normalized_law {σ : ℝ} (hs : 0 < σ) :
    (law (pointAt σ 0)).map (fun x : ℝ ↦ σ⁻¹*x) = law (point 0) := by
  unfold law
  rw [Measure.map_map (by fun_prop) continuous_abs.measurable]
  have he : (fun x : ℝ ↦ σ⁻¹*x) ∘ abs = abs ∘ (fun x : ℝ ↦ σ⁻¹*x) := by
    funext x
    simp [abs_mul,abs_of_pos (inv_pos.mpr hs)]
  rw [he,← Measure.map_map continuous_abs.measurable (by fun_prop)]
  have h1 : (pointAt σ 0) 0 = 0 := rfl
  have h2 : (pointAt σ 0) 1 = σ := rfl
  have h3 : (point 0) 0 = 0 := rfl
  have h4 : (point 0) 1 = 1 := rfl
  let v : ℝ≥0 := ⟨σ^2,sq_nonneg _⟩
  have hleft : gaussianReal ((pointAt σ 0) 0) ⟨((pointAt σ 0) 1)^2,sq_nonneg _⟩ = gaussianReal 0 v := by
    congr 1
  have hright : gaussianReal ((point 0) 0) ⟨((point 0) 1)^2,sq_nonneg _⟩ = gaussianReal 0 1 := by
    congr 1
    apply NNReal.eq
    change ((point 0) 1)^2 = (1:ℝ)
    norm_num [h4]
  rw [hleft,hright,gaussianReal_map_const_mul]
  congr 2
  · simp
  · apply NNReal.eq
    change (σ⁻¹)^2*σ^2 = (1:ℝ)
    field_simp

theorem normalized_logDensity {σ : ℝ} (hs : 0 < σ) (x m : ℝ) :
    logDensity (σ⁻¹*x) (point (σ⁻¹*m)) =
      logDensity x (pointAt σ m)+log σ := by
  unfold logDensity
  simp [point,pointAt]
  have hq : (σ⁻¹*x-σ⁻¹*m)^2/2=(x-m)^2/(2*σ^2) := by field_simp
  have he : -(2*(σ⁻¹*m)*(σ⁻¹*x))= -(2*m*x)/(σ^2) := by field_simp
  rw [hq,he]
  ring

/-- Quarter-root tightness in the reported location at any positive
held scale. The normalization is an exact likelihood and law transfer. -/
theorem held_quarter_rate_scaled {σ : ℝ} (hs : 0 < σ)
    (sample : IIDSample P (law (pointAt σ 0)))
    (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (pointAt σ t)) (Ici 0) m) :
    BoundedInProbability P (fun (n : ℕ) ω ↦ sqrt (sqrt (n:ℝ))*m.estimate n ω) := by
  let s := sample.mapObservations (show Measurable (fun x : ℝ ↦ σ⁻¹*x) by fun_prop)
  let t : IIDSample P (law (point 0)) :=
    ⟨s.obs,s.independent,fun i ↦ normalized_law hs ▸ s.law i⟩
  let e : EstimatorSequence Ω ℝ := ⟨fun n ω ↦ σ⁻¹*m.estimate n ω,
    fun n ↦ measurable_const.mul (m.measurable_estimate n)⟩
  have he : MaximizesInProbability t (fun x a ↦ logDensity x (point a)) (Ici 0) e := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ measure_mono ?_
    intro ω hw hfit
    apply hw
    refine ⟨mul_nonneg (inv_nonneg.mpr hs.le) hfit.1,?_⟩
    intro a ha
    have hc := hfit.2 (show σ*a ∈ Ici (0:ℝ) from mul_nonneg hs.le ha)
    have hL (z : ℝ) :
        sampleLogLikelihood t (fun x a ↦ logDensity x (point a)) n ω (σ⁻¹*z) =
          sampleLogLikelihood sample (fun x a ↦ logDensity x (pointAt σ a)) n ω z+
          ∑ i ∈ Finset.range n, log σ := by
      unfold sampleLogLikelihood
      simp only [t,s,IIDSample.mapObservations,Function.comp_apply,normalized_logDensity hs,
        Finset.sum_add_distrib]
    have hEq : σ⁻¹*(σ*a)=a := by field_simp
    change sampleLogLikelihood t (fun x a ↦ logDensity x (point a)) n ω a ≤
      sampleLogLikelihood t (fun x a ↦ logDensity x (point a)) n ω (σ⁻¹*m.estimate n ω)
    rw [← hEq,hL,hL]
    exact add_le_add hc le_rfl
  have ht := held_quarter_rate t e he
  intro η hη
  obtain ⟨R,hR,hRtail⟩ := ht η hη
  refine ⟨σ*R,mul_nonneg hs.le hR,?_⟩
  filter_upwards [hRtail] with n hn
  apply (measure_mono (show {ω | σ*R < ‖sqrt (sqrt (n:ℝ))*m.estimate n ω‖} ⊆
    {ω | R < ‖sqrt (sqrt (n:ℝ))*e.estimate n ω‖} from ?_)).trans_lt hn
  intro ω hw
  change R < |sqrt (sqrt (n:ℝ))*(σ⁻¹*m.estimate n ω)|
  have h : sqrt (sqrt (n:ℝ))*(σ⁻¹*m.estimate n ω) =
    σ⁻¹*(sqrt (sqrt (n:ℝ))*m.estimate n ω) := by ring
  rw [h,abs_mul,abs_of_pos (inv_pos.mpr hs)]
  have h' : σ*R < |sqrt (sqrt (n:ℝ))*m.estimate n ω| := hw
  rw [← div_eq_inv_mul]
  exact (lt_div_iff₀ hs).mpr (by simpa [mul_comm] using h')

theorem zero_max_score_nonpos {n : ℕ} (x : Fin n → ℝ)
    (hmax : IsMaxOn (fun t ↦ ∑ i, logDensity (x i) (point t)) (Ici 0) 0) :
    ∑ i, ((x i)^2-1) ≤ 0 := by
  by_contra! h
  let A := ∑ i, ((x i)^2-1)
  let B := ∑ i, (x i)^4
  let C := ∑ i, |x i|^6
  let g := fun t : ℝ ↦ A-t^2/3*B-256*t^4*C
  have hg : Continuous g := by unfold g; fun_prop
  have hg0 : 0 < g 0 := by simpa [g,A] using h
  obtain ⟨r,hr,hgr⟩ := Metric.mem_nhds_iff.mp
    (hg.continuousAt.eventually (Ioi_mem_nhds hg0))
  let L := fun t : ℝ ↦ ∑ i, logDensity (x i) (point t)
  have hd (t : ℝ) : HasDerivAt L (∑ i, (x i*T (t*x i)-t)) t :=
    HasDerivAt.fun_sum fun i _ ↦ held_log_deriv (x i) t
  have hmono : StrictMonoOn L (Icc 0 (r/2)) := by
    apply strictMonoOn_of_deriv_pos (convex_Icc _ _) (fun t _ ↦ (hd t).continuousAt.continuousWithinAt)
    intro t ht
    rw [interior_Icc] at ht
    have hgt : 0 < g t := hgr (by
      rw [Metric.mem_ball,dist_eq_norm,sub_zero,Real.norm_eq_abs,abs_of_pos ht.1]
      linarith [ht.2])
    have hb := scaled_score_expansion x t ht.1
    have hpos : 0 < ∑ i, (x i*T (t*x i)/t-1) := by
      have he := (abs_le.mp hb).1
      change 0 < A-t^2/3*B-256*t^4*C at hgt
      change -(256*t^4*C) ≤ (∑ i, (x i*T (t*x i)/t-1))-(A-t^2/3*B) at he
      linarith
    rw [(hd t).deriv]
    have he : ∑ i, (x i*T (t*x i)-t) = t*(∑ i, (x i*T (t*x i)/t-1)) := by
      rw [Finset.mul_sum]
      apply Finset.sum_congr rfl
      intro i _
      field_simp [ht.1.ne']
    rw [he]
    exact mul_pos ht.1 hpos
  have hlt := hmono (show (0:ℝ) ∈ Icc 0 (r/2) from ⟨le_rfl,by positivity⟩)
    (show r/2 ∈ Icc 0 (r/2) from ⟨by positivity,le_rfl⟩) (by positivity : 0 < r/2)
  exact hlt.not_ge (hmax (show r/2 ∈ Ici (0:ℝ) from (by change 0 ≤ r/2; positivity)))

/-- A finite-data estimate of the discrepancy from the positive-part
quadratic approximation, also valid at the zero-location face. -/
theorem held_positive_part_bound {n : ℕ} (x : Fin n → ℝ) (m : ℝ)
    (hm : 0 ≤ m) (hmax : IsMaxOn (fun t ↦ ∑ i, logDensity (x i) (point t)) (Ici 0) m) :
    |m^2/3*(∑ i, (x i)^4)-max 0 (∑ i, ((x i)^2-1))| ≤
      256*m^4*(∑ i, |x i|^6) := by
  rcases hm.eq_or_lt with hm | hm
  · subst m
    have h := zero_max_score_nonpos x hmax
    rw [max_eq_left h]
    norm_num
  have h := positive_root_bound x m hm (held_score_root x m hm hmax)
  by_cases hA : 0 ≤ ∑ i, ((x i)^2-1)
  · rw [max_eq_right hA,abs_sub_comm]
    exact h
  · rw [max_eq_left (le_of_not_ge hA),sub_zero,abs_of_nonneg (by positivity)]
    have hh := (abs_le.mp h).1
    linarith

/-- The squared location has a positive-part Gaussian limit. The
deterministic error is controlled by the fourth and sixth sample moments,
with the quarter-root tightness already proved above. -/
theorem held_squared_limit (sample : IIDSample P (law (point 0)))
    (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (point t)) (Ici 0) m) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ sqrt (n:ℝ)*(m.estimate n ω)^2)
      atTop (fun z ↦ max 0 z) (fun _ ↦ P) (gaussianReal 0 2) := by
  let U (n : ℕ) (ω : Ω) := sqrt (n:ℝ)*(m.estimate n ω)^2
  let W (n : ℕ) (ω : Ω) := (sqrt (n:ℝ))⁻¹*∑ i ∈ Finset.range n, ((sample.obs i ω)^2-1)
  let V (n : ℕ) (ω : Ω) := max 0 (W n ω)
  have hv := (score_clt sample).continuous_comp (g:=fun z : ℝ ↦ max 0 z)
    (continuous_const.max continuous_id)
  have hv' : TendstoInDistribution V atTop (fun z ↦ max 0 z) (fun _ ↦ P) (gaussianReal 0 2) := hv
  apply limit_of_sub_tendstoInMeasure hv'
  · intro n
    exact ((m.measurable_estimate n).pow_const (2:ℕ)).aemeasurable.const_mul _
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le,?_⟩
  intro η hη
  have hη3 : 0 < η/3 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hRt⟩ := held_quarter_rate sample m hm (η/3) hη3
  let δ := ε/(2*(1+R^2))
  have hδ : 0 < δ := by unfold δ; positivity
  have h4 : Integrable (fun x : ℝ ↦ x^4) (law (point 0)) := by
    convert integrable_abs_pow (point 0) 4 using 1
    ext x; rw [show (4:ℕ)=2*2 by decide,pow_mul,pow_mul,sq_abs]
  have h6 := integrable_abs_pow (point 0) 6
  have h4a := sample.empiricalMean_tendsto_ae (f := fun x ↦ x^4) (by fun_prop) h4
  have h6a := sample.empiricalMean_tendsto_ae (f := fun x ↦ |x|^6) (by fun_prop) h6
  rw [moment4] at h4a
  rw [moment6] at h6a
  let G (n : ℕ) : Set Ω := {ω | |1-(n:ℝ)⁻¹*(∑ i ∈ Finset.range n, (sample.obs i ω)^4)/3| < δ ∧
      (n:ℝ)⁻¹*(∑ i ∈ Finset.range n, |sample.obs i ω|^6) ≤ 32}
  have hG : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n := by
    filter_upwards [h4a,h6a] with ω hw4 hw6
    have hr : Tendsto (fun n ↦ 1-empiricalMean sample (fun x ↦ x^4) n ω/3) atTop (𝓝 (1-(3:ℝ)/3)) :=
      tendsto_const_nhds.sub (hw4.div_const 3)
    have hr' : Tendsto (fun n ↦ |1-empiricalMean sample (fun x ↦ x^4) n ω/3|)
        atTop (𝓝 0) := by
      simpa using hr.abs
    filter_upwards [hr'.eventually (Iio_mem_nhds hδ),
      hw6.eventually (Iio_mem_nhds (by norm_num : (15:ℝ)<32))] with n hh4 hh6
    exact ⟨hh4,hh6.le⟩
  have hGm (n : ℕ) : NullMeasurableSet (G n) P := by
    have h4m := (Finset.aemeasurable_fun_sum (Finset.range n) (fun i _ ↦
      (sample.law i).aemeasurable.pow_const (4:ℕ))).const_mul ((n:ℝ)⁻¹)
    have h6m := (Finset.aemeasurable_fun_sum (Finset.range n) (fun i _ ↦
      (continuous_abs.measurable.comp_aemeasurable (sample.law i).aemeasurable).pow_const (6:ℕ))).const_mul ((n:ℝ)⁻¹)
    exact (continuous_abs.measurable.comp_aemeasurable
      (aemeasurable_const.sub (h4m.div_const 3))).nullMeasurableSet_preimage measurableSet_Iio |>.inter
      (h6m.nullMeasurableSet_preimage measurableSet_Iic)
  have hgfail := nullEvent_failure hGm hG
  have hnlarge : ∀ᶠ n : ℕ in atTop, 256*R^4*32/(ε/2) < sqrt (n:ℝ) :=
    ((tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).eventually
      (eventually_gt_atTop _))
  filter_upwards [hRt,hgfail.eventually (Iio_mem_nhds hη3),hm.eventually (Iio_mem_nhds hη3),
    hnlarge,eventually_gt_atTop (0:ℕ)] with n hRt hGt hMt hnlarge hn
  let A : Set Ω := {ω | R < ‖sqrt (sqrt (n:ℝ))*m.estimate n ω‖}
  let B := (G n)ᶜ
  let C : Set Ω := {ω | ¬ (m.estimate n ω ∈ Ici 0 ∧
    IsMaxOn (sampleLogLikelihood sample (fun x t ↦ logDensity x (point t)) n ω) (Ici 0) (m.estimate n ω))}
  have hsub : {ω | ε ≤ ‖U n ω-V n ω-0‖} ⊆ A∪B∪C := by
    intro ω hw
    by_contra hh
    simp only [mem_union,not_or] at hh
    have hfit := not_not.mp hh.2
    let x : Fin n → ℝ := fun i ↦ sample.obs i ω
    let q := m.estimate n ω
    have hmax : IsMaxOn (fun t ↦ ∑ i, logDensity (x i) (point t)) (Ici 0) q := by
      intro t ht
      have h := hfit.2 ht
      change sampleLogLikelihood sample (fun x t ↦ logDensity x (point t)) n ω t ≤
        sampleLogLikelihood sample (fun x t ↦ logDensity x (point t)) n ω q at h
      rw [sampleLogLikelihood_eq_fin,sampleLogLikelihood_eq_fin] at h
      exact h
    have hq : 0 ≤ q := hfit.1
    have hb := held_positive_part_bound x q hq hmax
    let S4 := ∑ i, (x i)^4
    let S6 := ∑ i, |x i|^6
    let S2 := ∑ i, ((x i)^2-1)
    have hs4 : S4 = ∑ i ∈ Finset.range n, (sample.obs i ω)^4 :=
      (Finset.sum_range (fun i : ℕ ↦ (sample.obs i ω)^4)).symm
    have hs6 : S6 = ∑ i ∈ Finset.range n, |sample.obs i ω|^6 :=
      (Finset.sum_range (fun i : ℕ ↦ |sample.obs i ω|^6)).symm
    have hs2 : S2 = ∑ i ∈ Finset.range n, ((sample.obs i ω)^2-1) :=
      (Finset.sum_range (fun i : ℕ ↦ (sample.obs i ω)^2-1)).symm
    have hG' : ω ∈ G n := by simpa [B] using hh.1.2
    have h4 : |1-(n:ℝ)⁻¹*S4/3| < δ := by rw [hs4]; exact hG'.1
    have h6 : (n:ℝ)⁻¹*S6 ≤ 32 := by rw [hs6]; exact hG'.2
    have hr : ‖sqrt (sqrt (n:ℝ))*q‖ ≤ R := by
      apply not_lt.mp; exact hh.1.1
    have hroot : 0 < sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
    have hqr : U n ω ≤ R^2 := by
      have hh := pow_le_pow_left₀ (norm_nonneg _) hr 2
      rw [Real.norm_eq_abs,sq_abs,mul_pow,sq_sqrt hroot.le] at hh
      exact hh
    have hU : 0 ≤ U n ω := by unfold U; positivity
    have hb' := mul_le_mul_of_nonneg_left hb (inv_nonneg.mpr hroot.le)
    have he : (sqrt (n:ℝ))⁻¹ * |q^2/3*S4-max 0 S2| =
      |U n ω*((n:ℝ)⁻¹*S4/3)-V n ω| := by
      rw [← abs_of_nonneg (inv_nonneg.mpr hroot.le),← abs_mul,mul_sub]
      have h1 : (sqrt (n:ℝ))⁻¹*(q^2/3*S4) = U n ω*((n:ℝ)⁻¹*S4/3) := by
        unfold U
        change _ = sqrt (n:ℝ)*q^2*((n:ℝ)⁻¹*S4/3)
        field_simp
        rw [sq_sqrt (Nat.cast_nonneg n)]
        ring
      have h2 : (sqrt (n:ℝ))⁻¹*max 0 S2=V n ω := by
        unfold V W
        rw [mul_max_of_nonneg _ _ (inv_nonneg.mpr hroot.le),mul_zero,hs2]
      rw [h1,h2]
    have hrem : |U n ω*((n:ℝ)⁻¹*S4/3)-V n ω| ≤
        256*(U n ω)^2*( (n:ℝ)⁻¹*S6)/sqrt (n:ℝ) := by
      rw [he] at hb'
      apply hb'.trans_eq
      unfold U
      change _ = 256*(sqrt (n:ℝ)*q^2)^2*((n:ℝ)⁻¹*S6)/sqrt (n:ℝ)
      field_simp
      rw [sq_sqrt (Nat.cast_nonneg n)]
      ring
    have hrem' : |U n ω*((n:ℝ)⁻¹*S4/3)-V n ω| < ε/2 := by
      have hS : 0 ≤ (n:ℝ)⁻¹*S6 := mul_nonneg (by positivity) (Finset.sum_nonneg fun _ _ ↦ by positivity)
      have hh := mul_le_mul (pow_le_pow_left₀ hU hqr 2) h6 hS (by positivity : 0 ≤ (R^2)^2)
      apply hrem.trans_lt
      apply (div_lt_iff₀ hroot).mpr
      have hhh := (div_lt_iff₀ (show 0 < ε/2 by positivity)).mp hnlarge
      nlinarith
    have hlin : |U n ω*(1-(n:ℝ)⁻¹*S4/3)| < ε/2 := by
      rw [abs_mul,abs_of_nonneg hU]
      have hh := mul_le_mul hqr h4.le (abs_nonneg _) (sq_nonneg R)
      apply hh.trans_lt
      dsimp [δ]
      rw [← mul_div_assoc]
      apply (div_lt_iff₀ (show 0 < 2*(1+R^2) by positivity)).mpr
      nlinarith
    have ht := abs_add_le (U n ω*(1-(n:ℝ)⁻¹*S4/3)) (U n ω*((n:ℝ)⁻¹*S4/3)-V n ω)
    rw [show U n ω*(1-(n:ℝ)⁻¹*S4/3)+(U n ω*((n:ℝ)⁻¹*S4/3)-V n ω) = U n ω-V n ω by ring] at ht
    have hbad : ε ≤ |U n ω-V n ω| := by simpa [Real.norm_eq_abs] using hw
    linarith
  calc
    _ ≤ P (A∪B∪C) := measure_mono hsub
    _ ≤ P A+P B+P C := (measure_union_le _ _).trans (add_le_add (measure_union_le A B) le_rfl)
    _ < η := by
      have ht := ENNReal.add_lt_add (ENNReal.add_lt_add hRt hGt) hMt
      have he : η/3+η/3+η/3=η := by
        calc
          _ = (η/3)*3 := by ring
          _ = η := ENNReal.div_mul_cancel (by norm_num) (by simp)
      exact ht.trans_le he.le

theorem held_location_limit (sample : IIDSample P (law (point 0)))
    (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (point t)) (Ici 0) m) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ sqrt (sqrt (n:ℝ))*m.estimate n ω)
      atTop (fun z ↦ sqrt (max 0 z)) (fun _ ↦ P) (gaussianReal 0 2) := by
  let A (n : ℕ) (ω : Ω) := sqrt (sqrt (n:ℝ))*m.estimate n ω
  have h := (held_squared_limit sample m hm).continuous_comp continuous_sqrt
  have ha : TendstoInDistribution (fun n ω ↦ |A n ω|)
      atTop (fun z ↦ sqrt (max 0 z)) (fun _ ↦ P) (gaussianReal 0 2) := by
    apply h.congr
    · intro n
      exact ae_of_all _ fun ω ↦ by
        change sqrt (sqrt (n:ℝ)*(m.estimate n ω)^2) = |A n ω|
        rw [← sqrt_sq_eq_abs (A n ω)]
        congr 1
        unfold A
        rw [mul_pow,sq_sqrt (sqrt_nonneg _)]
    · exact ae_of_all _ fun _ ↦ rfl
  apply limit_of_sub_tendstoInMeasure ha (fun n ↦ (m.measurable_estimate n).aemeasurable.const_mul _)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ measure_mono ?_
  intro ω hw hfit
  have hnonneg : 0 ≤ m.estimate n ω := hfit.1
  change ε ≤ ‖A n ω-|A n ω|-0‖ at hw
  rw [abs_of_nonneg (mul_nonneg (sqrt_nonneg _) hnonneg),sub_self,sub_zero,norm_zero] at hw
  exact hε.not_ge hw

theorem held_location_limit_scaled {σ : ℝ} (hs : 0 < σ)
    (sample : IIDSample P (law (pointAt σ 0)))
    (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (pointAt σ t)) (Ici 0) m) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ sqrt (sqrt (n:ℝ))*m.estimate n ω)
      atTop (fun z ↦ σ*sqrt (max 0 z)) (fun _ ↦ P) (gaussianReal 0 2) := by
  let s := sample.mapObservations (show Measurable (fun x : ℝ ↦ σ⁻¹*x) by fun_prop)
  let t : IIDSample P (law (point 0)) :=
    ⟨s.obs,s.independent,fun i ↦ normalized_law hs ▸ s.law i⟩
  let e : EstimatorSequence Ω ℝ := ⟨fun n ω ↦ σ⁻¹*m.estimate n ω,
    fun n ↦ measurable_const.mul (m.measurable_estimate n)⟩
  have he : MaximizesInProbability t (fun x a ↦ logDensity x (point a)) (Ici 0) e := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ measure_mono ?_
    intro ω hw hfit
    apply hw
    refine ⟨mul_nonneg (inv_nonneg.mpr hs.le) hfit.1,?_⟩
    intro a ha
    have hc := hfit.2 (show σ*a ∈ Ici (0:ℝ) from mul_nonneg hs.le ha)
    have hL (z : ℝ) :
        sampleLogLikelihood t (fun x a ↦ logDensity x (point a)) n ω (σ⁻¹*z) =
          sampleLogLikelihood sample (fun x a ↦ logDensity x (pointAt σ a)) n ω z+
          ∑ i ∈ Finset.range n, log σ := by
      unfold sampleLogLikelihood
      simp only [t,s,IIDSample.mapObservations,Function.comp_apply,normalized_logDensity hs,
        Finset.sum_add_distrib]
    have hEq : σ⁻¹*(σ*a)=a := by field_simp
    change sampleLogLikelihood t (fun x a ↦ logDensity x (point a)) n ω a ≤
      sampleLogLikelihood t (fun x a ↦ logDensity x (point a)) n ω (σ⁻¹*m.estimate n ω)
    rw [← hEq,hL,hL]
    exact add_le_add hc le_rfl
  have h := (held_location_limit t e he).continuous_comp (g:=fun z : ℝ ↦ σ*z) (by fun_prop)
  apply h.congr
  · intro n
    exact ae_of_all _ fun ω ↦ by
      change σ*(sqrt (sqrt (n:ℝ))*(σ⁻¹*m.estimate n ω)) =
        sqrt (sqrt (n:ℝ))*m.estimate n ω
      field_simp
  · exact ae_of_all _ fun _ ↦ rfl

/-- Higher odd jet for the all-free model. -/
noncomputable def D6 (z : ℝ) := 720*(T z)^7-1680*(T z)^5+1232*(T z)^3-272*T z
noncomputable def D7 (z : ℝ) := -5040*(T z)^8+13440*(T z)^6-12096*(T z)^4+3968*(T z)^2-272
noncomputable def D8 (z : ℝ) := 40320*(T z)^9-120960*(T z)^7+129024*(T z)^5-56320*(T z)^3+7936*T z
noncomputable def D9 (z : ℝ) := -362880*(T z)^10+1209600*(T z)^8-1491840*(T z)^6+
  814080*(T z)^4-176896*(T z)^2+7936

theorem D6_deriv (z : ℝ) : HasDerivAt D5 (D6 z) z := by
  have h := (((((hasDerivAt_T z).pow 4).const_mul 120).sub
    (((hasDerivAt_T z).pow 2).const_mul 120)).const_add 16).mul (D2_deriv z)
  unfold D5 D6
  convert h using 1
  · funext t; simp only [Pi.pow_apply,Pi.sub_apply,Pi.mul_apply]; ring
  · unfold D2; simp only [Pi.pow_apply,Pi.sub_apply]; ring

theorem D7_deriv (z : ℝ) : HasDerivAt D6 (D7 z) z := by
  unfold D6 D7
  have h := (((((hasDerivAt_T z).pow 7).const_mul 720).sub
    (((hasDerivAt_T z).pow 5).const_mul 1680)).add
    (((hasDerivAt_T z).pow 3).const_mul 1232)).sub ((hasDerivAt_T z).const_mul 272)
  convert h using 1 <;> (try simp only [Pi.pow_apply,Pi.sub_apply]) <;> ring

theorem D8_deriv (z : ℝ) : HasDerivAt D7 (D8 z) z := by
  unfold D7 D8
  have h := ((((((hasDerivAt_T z).pow 8).const_mul (-5040)).add
    (((hasDerivAt_T z).pow 6).const_mul 13440)).sub
    (((hasDerivAt_T z).pow 4).const_mul 12096)).add
    (((hasDerivAt_T z).pow 2).const_mul 3968)).sub_const 272
  convert h using 1 <;> (try simp only [Pi.pow_apply,Pi.sub_apply]) <;> ring

theorem D9_deriv (z : ℝ) : HasDerivAt D8 (D9 z) z := by
  unfold D8 D9
  have h := ((((((hasDerivAt_T z).pow 9).const_mul 40320).sub
    (((hasDerivAt_T z).pow 7).const_mul 120960)).add
    (((hasDerivAt_T z).pow 5).const_mul 129024)).sub
    (((hasDerivAt_T z).pow 3).const_mul 56320)).add ((hasDerivAt_T z).const_mul 7936)
  convert h using 1 <;> (try simp only [Pi.pow_apply,Pi.sub_apply]) <;> ring

theorem iterated_T_high : iteratedDeriv 6 T = D6 ∧ iteratedDeriv 7 T = D7 ∧
    iteratedDeriv 8 T = D8 ∧ iteratedDeriv 9 T = D9 := by
  have h6 : iteratedDeriv 6 T = D6 := by
    rw [show 6=5+1 by decide,iteratedDeriv_succ,iterated_T.2.2.2.2]
    exact funext fun z ↦ (D6_deriv z).deriv
  have h7 : iteratedDeriv 7 T = D7 := by
    rw [show 7=6+1 by decide,iteratedDeriv_succ,h6]
    exact funext fun z ↦ (D7_deriv z).deriv
  have h8 : iteratedDeriv 8 T = D8 := by
    rw [show 8=7+1 by decide,iteratedDeriv_succ,h7]
    exact funext fun z ↦ (D8_deriv z).deriv
  have h9 : iteratedDeriv 9 T = D9 := by
    rw [show 9=8+1 by decide,iteratedDeriv_succ,h8]
    exact funext fun z ↦ (D9_deriv z).deriv
  exact ⟨h6,h7,h8,h9⟩

theorem D9_bound (z : ℝ) : |D9 z| ≤ 4063232 := by
  have hp (k : ℕ) : |(T z)^k| ≤ 1 := by
    rw [abs_pow]
    exact pow_le_one₀ (abs_nonneg _) (T_bounds z)
  unfold D9
  have h10 := hp 10
  have h8 := hp 8
  have h6 := hp 6
  have h4 := hp 4
  have h2 := hp 2
  rw [abs_le] at h10 h8 h6 h4 h2 ⊢
  constructor <;> linarith [h10.1,h10.2,h8.1,h8.2,h6.1,h6.2,h4.1,h4.2,h2.1,h2.2]

theorem T_high_remainder_nonneg (z : ℝ) (hz : 0 ≤ z) :
    |T z-z+z^3/3-2*z^5/15+17*z^7/315| ≤ 4063232*z^9 := by
  rcases hz.eq_or_lt with h | h
  · subst z
    norm_num [T_zero]
  have hf : ContDiff ℝ 9 T := by unfold T; fun_prop (disch := intro; positivity)
  have hw (n : ℕ) (y : ℝ) (hy : y ∈ Icc 0 z) :
      iteratedDerivWithin n T (Icc 0 z) y = iteratedDeriv n T y := by
    apply iteratedDerivWithin_eq_iteratedDeriv (uniqueDiffOn_Icc h)
      (by have hh : ContDiff ℝ n T := by unfold T; fun_prop (disch := intro; positivity)
          exact hh.contDiffAt) hy
  have ht := taylor_mean_remainder_bound (n:=8) (a:=0) (b:=z) (x:=z)
    (C:=4063232) hf.contDiffOn (by simp [h.le]) (by
      intro y hy
      rw [hw 9 y hy,iterated_T_high.2.2.2,Real.norm_eq_abs]
      exact D9_bound y)
  rw [taylorWithinEval_succ T 7,taylorWithinEval_succ T 6,taylorWithinEval_succ T 5,
    taylorWithinEval_succ T 4,taylorWithinEval_succ T 3,taylorWithinEval_succ T 2,
    taylorWithinEval_succ T 1,taylorWithinEval_succ T 0,taylor_within_zero_eval] at ht
  rw [hw 1 0 (by simp [h.le]),hw 2 0 (by simp [h.le]),
    hw 3 0 (by simp [h.le]),hw 4 0 (by simp [h.le]),hw 5 0 (by simp [h.le]),
    hw 6 0 (by simp [h.le]),hw 7 0 (by simp [h.le]),hw 8 0 (by simp [h.le]),
    iterated_T.1,iterated_T.2.1,iterated_T.2.2.1,iterated_T.2.2.2.1,iterated_T.2.2.2.2,
    iterated_T_high.1,iterated_T_high.2.1,iterated_T_high.2.2.1] at ht
  norm_num [T_zero,D2,D3,D4,D5,D6,D7,D8,Real.norm_eq_abs,abs_of_pos h] at ht
  have he : |T z-z+z^3/3-2*z^5/15+17*z^7/315| =
      |T z-(z-z^3/3+2*z^5/15-17*z^7/315)| := by congr 1; ring
  rw [he]
  have ht' : |T z-(z-z^3/3+2*z^5/15-17*z^7/315)| ≤ 4063232*z^9/40320 := by
    convert ht using 1 <;> ring
  exact ht'.trans (by nlinarith [pow_nonneg h.le 9])

theorem T_high_remainder (z : ℝ) :
    |T z-z+z^3/3-2*z^5/15+17*z^7/315| ≤ 4063232*|z|^9 := by
  rcases le_total 0 z with hz | hz
  · simpa [abs_of_nonneg hz] using T_high_remainder_nonneg z hz
  · have h := T_high_remainder_nonneg (-z) (neg_nonneg.mpr hz)
    rw [T_odd] at h
    rw [abs_of_nonpos hz]
    convert h using 1
    rw [← abs_neg]
    congr 1
    ring

theorem score_location_deriv (x m s : ℝ) (hs : 0 < s) :
    HasDerivAt (fun t ↦ logDensity x (pointAt s t)) ((x*T (m*x/s^2)-m)/s^2) m := by
  have h := ((hasDerivAt_id m).mul_const x).div_const (s^2)
  have hq := (((hasDerivAt_const m x).sub (hasDerivAt_id m)).pow 2).div_const (2*s^2)
  have hc := (hasDerivAt_correction (m*x/s^2)).comp m h
  have hd := ((hasDerivAt_const m (-log s-log (2*π)/2)).sub hq).add hc
  convert hd using 1
  · funext t
    simp [Foldnorm.logDensity,pointAt]
    congr 4 <;> ring
  · simp only [Pi.sub_apply,id_eq]
    field_simp
    ring

theorem score_scale_deriv (x m s : ℝ) (hs : 0 < s) :
    HasDerivAt (fun t ↦ logDensity x (pointAt t m))
      (-s⁻¹+(x^2+m^2-2*m*x*T (m*x/s^2))/s^3) s := by
  have hn := ((hasDerivAt_id s).pow 2).inv (pow_ne_zero 2 hs.ne')
  have hq := hn.const_mul ((x-m)^2/2)
  have h := hn.const_mul (m*x)
  have hL := (hasDerivAt_log hs.ne').neg.sub_const (log (2*π)/2)
  have hc := (hasDerivAt_correction (m*x*(s^2)⁻¹)).comp s h
  have hd := (hL.sub hq).add hc
  convert hd using 1
  · funext t
    simp [Foldnorm.logDensity,pointAt,Pi.pow_apply,Pi.inv_apply,div_eq_mul_inv,mul_inv]
    ring_nf
  · rw [← div_eq_mul_inv]
    simp only [Pi.pow_apply,id_eq]
    field_simp
    ring

/-- The two score equations remove the second-moment nuisance exactly,
including fits on the zero-location face. -/
theorem allFree_variance_profile {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (m s : ℝ)
    (hm : 0 ≤ m) (hs : 0 < s)
    (hmax : IsMaxOn (fun p ↦ ∑ i, logDensity (x i) p) domain (pointAt s m)) :
    (n:ℝ)*(s^2+m^2) = ∑ i, (x i)^2 := by
  have hloc : ∑ i, m*x i*T (m*x i/s^2) = (n:ℝ)*m^2 := by
    rcases hm.eq_or_lt with h | h
    · subst m
      simp
    have hd : HasDerivAt (fun t ↦ ∑ i, logDensity (x i) (pointAt s t))
        (∑ i, (x i*T (m*x i/s^2)-m)/s^2) m :=
      HasDerivAt.fun_sum fun i _ ↦ score_location_deriv (x i) m s hs
    have hmax' : IsMaxOn (fun t ↦ ∑ i, logDensity (x i) (pointAt s t)) (Ici 0) m :=
      fun t ht ↦ hmax (show pointAt s t ∈ domain from ⟨ht,hs⟩)
    have hz := (hmax'.isLocalMax (Ici_mem_nhds h)).deriv_eq_zero
    rw [hd.deriv,← Finset.sum_div,div_eq_zero_iff] at hz
    have hh := hz.resolve_right (pow_ne_zero 2 hs.ne')
    rw [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,sub_eq_zero] at hh
    calc
      _ = m*(∑ i, x i*T (m*x i/s^2)) := by rw [Finset.mul_sum]; apply Finset.sum_congr rfl; intro i _; ring
      _ = _ := by rw [hh]; ring
  have hd : HasDerivAt (fun t ↦ ∑ i, logDensity (x i) (pointAt t m))
      (∑ i, (-s⁻¹+((x i)^2+m^2-2*m*x i*T (m*x i/s^2))/s^3)) s :=
    HasDerivAt.fun_sum fun i _ ↦ score_scale_deriv (x i) m s hs
  have hmax' : IsMaxOn (fun t ↦ ∑ i, logDensity (x i) (pointAt t m)) (Ioi 0) s :=
    fun t ht ↦ hmax (show pointAt t m ∈ domain from ⟨hm,ht⟩)
  have hz := (hmax'.isLocalMax (Ioi_mem_nhds hs)).deriv_eq_zero
  rw [hd.deriv] at hz
  have he : ∑ i, (-s⁻¹+((x i)^2+m^2-2*m*x i*T (m*x i/s^2))/s^3) =
      (-(n:ℝ)*s^2+(∑ i, (x i)^2)+(n:ℝ)*m^2-2*(∑ i, m*x i*T (m*x i/s^2)))/s^3 := by
    rw [show (-(n:ℝ)*s^2+(∑ i, (x i)^2)+(n:ℝ)*m^2-2*(∑ i, m*x i*T (m*x i/s^2)))/s^3 =
      ∑ i : Fin n, (-s^2+(x i)^2+m^2-2*m*x i*T (m*x i/s^2))/s^3 by
      simp only [← Finset.sum_div,Finset.sum_sub_distrib,Finset.sum_add_distrib,Finset.sum_const,
        Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
      have hsum : (∑ i : Fin n, 2*m*x i*T (m*x i/s^2)) =
          2*(∑ i : Fin n, m*x i*T (m*x i/s^2)) := by
        rw [Finset.mul_sum]
        apply Finset.sum_congr rfl
        intro i _
        ring
      rw [hsum]
      congr 1
      ring]
    apply Finset.sum_congr rfl
    intro i _
    field_simp <;> ring
  rw [he,hloc,div_eq_zero_iff] at hz
  have hh := hz.resolve_right (pow_ne_zero 3 hs.ne')
  linarith

theorem allFree_shape_equation {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (m s : ℝ) (hm : 0 < m) (hs : 0 < s)
    (hmax : IsMaxOn (fun p ↦ ∑ i, logDensity (x i) p) domain (pointAt s m)) :
    |(n:ℝ)*s^12-s^8/3*(∑ i, (x i)^4)+2*m^2*s^4/15*(∑ i, (x i)^6)-
      17*m^4/315*(∑ i, (x i)^8)| ≤ 4063232*m^6/s^4*(∑ i, |x i|^10) := by
  have hvariance := allFree_variance_profile hn x m s hm.le hs hmax
  have hd : HasDerivAt (fun t ↦ ∑ i, logDensity (x i) (pointAt s t))
      (∑ i, (x i*T (m*x i/s^2)-m)/s^2) m :=
    HasDerivAt.fun_sum fun i _ ↦ score_location_deriv (x i) m s hs
  have hmax' : IsMaxOn (fun t ↦ ∑ i, logDensity (x i) (pointAt s t)) (Ici 0) m :=
    fun t ht ↦ hmax (show pointAt s t ∈ domain from ⟨ht,hs⟩)
  have hz := (hmax'.isLocalMax (Ici_mem_nhds hm)).deriv_eq_zero
  rw [hd.deriv,← Finset.sum_div,div_eq_zero_iff] at hz
  have hh := hz.resolve_right (pow_ne_zero 2 hs.ne')
  rw [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,sub_eq_zero] at hh
  let A (i : Fin n) := x i*s^14/m^3*T (m*x i/s^2) -
      (s^12/m^2*(x i)^2-s^8/3*(x i)^4+2*m^2*s^4/15*(x i)^6-
        17*m^4/315*(x i)^8)
  have hb (i : Fin n) : |A i| ≤ 4063232*m^6/s^4*|x i|^10 := by
    have h := T_high_remainder (m*x i/s^2)
    have h' := mul_le_mul_of_nonneg_left h (abs_nonneg (x i*s^14/m^3))
    have he : A i = (x i*s^14/m^3)*(T (m*x i/s^2)-(m*x i/s^2)+
        (m*x i/s^2)^3/3-2*(m*x i/s^2)^5/15+17*(m*x i/s^2)^7/315) := by
      unfold A
      field_simp
      ring
    rw [he,abs_mul]
    apply h'.trans_eq
    rw [abs_div,abs_mul,abs_of_pos (pow_pos hs _),abs_of_pos (pow_pos hm _),
      abs_div,abs_mul,abs_of_pos hm,abs_of_pos (pow_pos hs _),div_pow,mul_pow]
    field_simp
  have hb' := (Finset.abs_sum_le_sum_abs A Finset.univ).trans
    (Finset.sum_le_sum fun i _ ↦ hb i)
  have hA : ∑ i, A i = -((n:ℝ)*s^12-s^8/3*(∑ i, (x i)^4)+
      2*m^2*s^4/15*(∑ i, (x i)^6)-17*m^4/315*(∑ i, (x i)^8)) := by
    unfold A
    have he : (∑ i : Fin n, x i*s^14/m^3*T (m*x i/s^2)) =
        s^14/m^3*(∑ i : Fin n, x i*T (m*x i/s^2)) := by
      rw [Finset.mul_sum]
      apply Finset.sum_congr rfl
      intro i _
      ring
    simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib,← Finset.mul_sum,he,hh,← hvariance]
    field_simp
    ring
  rw [hA,abs_neg,← Finset.mul_sum] at hb'
  exact hb'

/-- The remaining polynomial at the exact normal moments has a negative
leading coefficient in the fourth-power direction. -/
theorem normal_profile_polynomial (t : ℝ) (ht : t ∈ Icc 0 1) :
    (1-t)^6-(1-t)^4+2*t*(1-t)^2-17/3*t^2 ≤ -(2/3)*t^2 := by
  have h4 : t^4 ≤ t^3 := by
    calc t^4 = t^3*t := by ring
      _ ≤ t^3 := mul_le_of_le_one_right (pow_nonneg ht.1 _) ht.2
  have h6 : t^6 ≤ 6*t^5 := by
    calc t^6 = t^5*t := by ring
      _ ≤ t^5 := mul_le_of_le_one_right (pow_nonneg ht.1 _) ht.2
      _ ≤ 6*t^5 := by nlinarith [pow_nonneg ht.1 5]
  linarith [show (1-t)^6-(1-t)^4+2*t*(1-t)^2-17/3*t^2 =
    t^6-6*t^5+14*t^4-14*t^3-2/3*t^2 by ring]

/-- A power is uniformly Lipschitz on [0,2], with a deliberately
conservative finite algebraic constant. -/
theorem power_lipschitz_two (k : ℕ) (a b : ℝ) (ha : a ∈ Icc 0 2) (hb : b ∈ Icc 0 2) :
    |a^k-b^k| ≤ (k:ℝ)*2^k*|a-b| := by
  induction k with
  | zero => simp
  | succ k ih =>
    have he : a^(k+1)-b^(k+1)=a*(a^k-b^k)+(a-b)*b^k := by ring
    rw [he]
    refine (abs_add_le _ _).trans ?_
    rw [abs_mul,abs_mul,abs_of_nonneg ha.1,abs_of_nonneg (pow_nonneg hb.1 _)]
    have h1 := mul_le_mul ha.2 ih (abs_nonneg _) (by norm_num : (0:ℝ)≤2)
    have h2 := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hb.1 hb.2 k) (abs_nonneg (a-b))
    have h3 : 0 ≤ 2^k*|a-b| := by positivity
    rw [Nat.cast_succ,pow_succ]
    linarith only [h1,h2,h3]

/-- Deterministic eighth-root control after eliminating the variance.
Moment deviations enter only linearly; the tenth moment controls the
global Taylor remainder. -/
theorem allFree_deterministic_rate {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (m s d : ℝ) (hm : 0 ≤ m) (hs : 0 < s)
    (hmax : IsMaxOn (fun p ↦ ∑ i, logDensity (x i) p) domain (pointAt s m))
    (hs2 : s^2 ∈ Icc (1/4:ℝ) 2) (hd : 0 ≤ d)
    (h2 : |(n:ℝ)⁻¹*(∑ i, (x i)^2)-1| ≤ d)
    (h4 : |(n:ℝ)⁻¹*(∑ i, (x i)^4)-3| ≤ d)
    (h6 : |(n:ℝ)⁻¹*(∑ i, (x i)^6)-15| ≤ d)
    (h8 : |(n:ℝ)⁻¹*(∑ i, (x i)^8)-105| ≤ d)
    (h10 : (n:ℝ)⁻¹*(∑ i, |x i|^10) ≤ 2000)
    (hsmall : m^2 ≤ 1/1000000000000) :
    m^4 ≤ 2000*d := by
  rcases hm.eq_or_lt with hm | hm
  · subst m
    simp [hd]
  have hnR : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  let t := m^2
  let v := s^2
  let w := 1-t
  let A := (n:ℝ)⁻¹*(∑ i, (x i)^4)
  let B := (n:ℝ)⁻¹*(∑ i, (x i)^6)
  let C := (n:ℝ)⁻¹*(∑ i, (x i)^8)
  let D := (n:ℝ)⁻¹*(∑ i, |x i|^10)
  have ht : t ∈ Icc (0:ℝ) 1 := ⟨sq_nonneg _,by dsimp [t]; linarith⟩
  have hv : v ∈ Icc (0:ℝ) 2 := ⟨by positivity,hs2.2⟩
  have hw : w ∈ Icc (0:ℝ) 2 := ⟨by dsimp [w]; linarith [ht.2],by dsimp [w]; linarith [ht.1]⟩
  have hvar := allFree_variance_profile hn x m s hm.le hs hmax
  have hvw : |v-w| ≤ d := by
    have he : v-w = (n:ℝ)⁻¹*(∑ i, (x i)^2)-1 := by
      rw [← hvar]
      field_simp
      unfold v w t
      ring
    rwa [he]
  have hpoly := normal_profile_polynomial t ht
  have hp6 := (power_lipschitz_two 6 v w hv hw).trans (mul_le_mul_of_nonneg_left hvw (by positivity))
  have hp4 := (power_lipschitz_two 4 v w hv hw).trans (mul_le_mul_of_nonneg_left hvw (by positivity))
  have hp2 := (power_lipschitz_two 2 v w hv hw).trans (mul_le_mul_of_nonneg_left hvw (by positivity))
  norm_num at hp6 hp4 hp2
  have hv4 : 0 ≤ v^4 := by positivity
  have hv4b : v^4 ≤ 16 := by
    have hh := pow_le_pow_left₀ hv.1 hv.2 4
    norm_num at hh
    exact hh
  have hv2 : 0 ≤ v^2 := sq_nonneg _
  have hv2b : v^2 ≤ 4 := by nlinarith [hv.1,hv.2]
  have hA : |v^4/3*A-w^4| ≤ (16/3+64)*d := by
    rw [show v^4/3*A-w^4 = v^4/3*(A-3)+(v^4-w^4) by ring]
    refine (abs_add_le _ _).trans ?_
    rw [abs_mul,abs_of_nonneg (by positivity : 0 ≤ v^4/3)]
    have hh := mul_le_mul (show v^4/3 ≤ 16/3 by linarith) h4
      (abs_nonneg _) (by norm_num : (0:ℝ)≤16/3)
    linarith
  have hB : |2*t*v^2/15*B-2*t*w^2| ≤ (8/15+16)*d := by
    rw [show 2*t*v^2/15*B-2*t*w^2 = 2*t*v^2/15*(B-15)+2*t*(v^2-w^2) by ring]
    refine (abs_add_le _ _).trans ?_
    rw [abs_mul,abs_mul,abs_of_nonneg (by positivity : 0 ≤ 2*t*v^2/15),
      abs_of_nonneg (by positivity : 0 ≤ 2*t)]
    have htv : t*v^2 ≤ 4 := (mul_le_of_le_one_left hv2 ht.2).trans hv2b
    have h1 := mul_le_mul (show 2*t*v^2/15 ≤ 8/15 by linarith) h6
      (abs_nonneg _) (by norm_num : (0:ℝ)≤8/15)
    have h2 := mul_le_mul (show 2*t≤2 by linarith [ht.2]) hp2 (abs_nonneg _)
      (by norm_num : (0:ℝ)≤2)
    linarith
  have hC : |17*t^2/315*C-17/3*t^2| ≤ 17/315*d := by
    rw [show 17*t^2/315*C-17/3*t^2=17*t^2/315*(C-105) by ring,abs_mul,
      abs_of_nonneg (by positivity : 0 ≤ 17*t^2/315)]
    have hsq : t^2 ≤ 1 := by nlinarith [ht.1,ht.2]
    exact mul_le_mul (by linarith : 17*t^2/315 ≤ 17/315) h8
      (abs_nonneg _) (by norm_num)
  have hstat := allFree_shape_equation hn x m s hm hs hmax
  have hstat' := mul_le_mul_of_nonneg_left hstat (inv_nonneg.mpr hnR.le)
  have he : (n:ℝ)⁻¹*((n:ℝ)*s^12-s^8/3*(∑ i, (x i)^4)+2*m^2*s^4/15*(∑ i, (x i)^6)-
        17*m^4/315*(∑ i, (x i)^8)) = v^6-v^4/3*A+2*t*v^2/15*B-17*t^2/315*C := by
    unfold v t A B C
    field_simp
  rw [← abs_of_nonneg (inv_nonneg.mpr hnR.le),← abs_mul,he] at hstat'
  rw [abs_of_nonneg (inv_nonneg.mpr hnR.le)] at hstat'
  have hstat'' : |v^6-v^4/3*A+2*t*v^2/15*B-17*t^2/315*C| ≤ 4063232*t^3/(v^2)*D := by
    apply hstat'.trans_eq
    unfold t v D
    field_simp
  have hv2low : 1/16 ≤ v^2 := by
    have hh := pow_le_pow_left₀ (by norm_num : (0:ℝ)≤1/4) hs2.1 2
    norm_num at hh
    exact hh
  have hD : 0 ≤ D := by unfold D; positivity
  have hrem : 4063232*t^3/v^2*D ≤ t^2/4 := by
    have hD' := mul_le_mul_of_nonneg_left h10 (by positivity : 0 ≤ 4063232*t^3/v^2)
    have he : 4063232*t^3/v^2*2000 ≤ t^2/4 := by
      rw [div_mul_eq_mul_div]
      apply (div_le_iff₀ (show 0 < v^2 by positivity)).mpr
      have hsmall' : t ≤ 1/1000000000000 := hsmall
      have h1 := mul_le_mul_of_nonneg_right hsmall' (sq_nonneg t)
      have h2 := mul_le_mul_of_nonneg_right hv2low (sq_nonneg t)
      nlinarith
    exact hD'.trans he
  have hl := (abs_le.mp hp6).2
  have ha := (abs_le.mp hA).1
  have hb := (abs_le.mp hB).2
  have hc := (abs_le.mp hC).1
  have hh := (abs_le.mp hstat'').1
  have htbound : t^2 ≤ 2000*d := by
    change w^6-w^4+2*t*w^2-17/3*t^2 ≤ -(2/3)*t^2 at hpoly
    linarith
  change (m^2)^2 ≤ _ at htbound
  rw [← pow_mul] at htbound
  exact htbound

theorem even_integrable (k : ℕ) : Integrable (fun x : ℝ ↦ x^(2*k)) (law (point 0)) := by
  convert integrable_abs_pow (point 0) (2*k) using 1
  ext x
  rw [pow_mul,pow_mul,sq_abs]

theorem moment6_plain : (∫ x, x^6 ∂law (point 0))=15 := by
  simpa using (even_moment 3).trans Face.StudentT.gaussian_even_moments.2.2.1

theorem moment8 : (∫ x, x^8 ∂law (point 0))=105 := by
  simpa using (even_moment 4).trans Face.StudentT.gaussian_even_moments.2.2.2

theorem moment10 : (∫ x, |x|^10 ∂law (point 0))=945 := by
  have he : (fun x : ℝ ↦ |x|^10) = fun x ↦ x^10 := by
    ext x
    rw [show (10:ℕ)=2*5 by decide,pow_mul,pow_mul,sq_abs]
  rw [he]
  have h := even_moment 5
  rw [show 2*5=10 by decide,Face.StudentT.gaussian_moment] at h
  norm_num [Face.StudentT.normalMgfFactor] at h
  exact h

/-- Centered even sample moments are root-n tight under half-normal truth. -/
theorem moment_tight (sample : IIDSample P (law (point 0))) (k : ℕ) :
    BoundedInProbability P (fun (n : ℕ) ω ↦ (sqrt (n:ℝ))⁻¹ *
      ((∑ i ∈ Finset.range n, (sample.obs i ω)^(2*k)) -
        (n:ℝ)*(∫ x, x^(2*k) ∂law (point 0)))) := by
  let f := fun x : ℝ ↦ x^(2*k)
  have hf : Measurable f := by unfold f; fun_prop
  have hLp : MemLp f 2 (law (point 0)) := by
    apply (memLp_two_iff_integrable_sq hf.aestronglyMeasurable).mpr
    have he : (fun x : ℝ ↦ (f x)^2) = fun x ↦ x^(2*(2*k)) := by
      ext x
      unfold f
      rw [← pow_mul]
      congr 1
      omega
    rw [he]
    exact even_integrable (2*k)
  let X := fun n ω ↦ f (sample.obs n ω)
  have hLp' : MemLp (X 0) 2 P := by
    have h := sample.law 0
    rw [← h.map_eq] at hLp
    exact (memLp_map_measure_iff hf.aestronglyMeasurable h.aemeasurable).mp hLp
  have hmean : (∫ ω, X 0 ω ∂P)=(∫ x, f x ∂law (point 0)) := by
    change (∫ ω, (f ∘ sample.obs 0) ω ∂P) = _
    exact (sample.law 0).integral_comp hLp.aestronglyMeasurable
  let Q := gaussianReal 0 Var[X 0; P].toNNReal
  have hg : HasLaw (id : ℝ → ℝ) Q Q := ⟨measurable_id.aemeasurable,by simp⟩
  have hc := tendstoInDistribution_inv_sqrt_mul_sum_sub hg hLp'
    (sample.independent.comp (fun _ ↦ f) (fun _ ↦ hf))
    (fun i ↦ (sample.identDistrib i 0).comp hf)
  rw [hmean] at hc
  exact boundedInProbability_of_limit (by simpa [X,f] using hc : TendstoInDistribution
    (fun (n : ℕ) ω ↦ (sqrt (n:ℝ))⁻¹ * ((∑ i ∈ Finset.range n, (sample.obs i ω)^(2*k))-
      (n:ℝ)*(∫ x, x^(2*k) ∂law (point 0)))) atTop id (fun _ ↦ P) Q)

/-- Eighth-root tightness of the reported location when scale is also
estimated, at the standardized half-normal truth. -/
theorem allFree_eighth_rate (sample : IIDSample P (law (point 0)))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity domain m) :
    BoundedInProbability P (fun (n : ℕ) ω ↦ sqrt (sqrt (sqrt (n:ℝ)))*(m.estimate n ω 0)) := by
  have hp : point 0 ∈ domain := by simp [point,domain]
  have hc := consistent hp sample m hm
  have hC := (tendstoInMeasure_iff_norm.mp hc) (1/1000000) (by norm_num)
  have h10a := sample.empiricalMean_tendsto_ae (f:=fun x ↦ |x|^10) (by fun_prop)
    (integrable_abs_pow (point 0) 10)
  rw [moment10] at h10a
  let G (n : ℕ) : Set Ω := {ω | (n:ℝ)⁻¹*(∑ i ∈ Finset.range n, |sample.obs i ω|^10) ≤ 2000}
  have hG : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n := by
    filter_upwards [h10a] with ω hw
    filter_upwards [hw.eventually (Iio_mem_nhds (by norm_num : (945:ℝ)<2000))] with n hn
    exact hn.le
  have hGm (n : ℕ) : NullMeasurableSet (G n) P := by
    have hg := (Finset.aemeasurable_fun_sum (Finset.range n) (fun i _ ↦
      (continuous_abs.measurable.comp_aemeasurable (sample.law i).aemeasurable).pow_const (10:ℕ))).const_mul ((n:ℝ)⁻¹)
    exact hg.nullMeasurableSet_preimage measurableSet_Iic
  have hgfail := nullEvent_failure hGm hG
  intro η hη
  have hη7 : 0 < η/7 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  have h2 := moment_tight sample 1
  have h4 := moment_tight sample 2
  have h6 := moment_tight sample 3
  have h8 := moment_tight sample 4
  norm_num at h2 h4 h6 h8
  rw [moment2] at h2
  rw [moment4] at h4
  rw [moment6_plain] at h6
  rw [moment8] at h8
  obtain ⟨R2,hR2,hR2t⟩ := h2 (η/7) hη7
  obtain ⟨R4,hR4,hR4t⟩ := h4 (η/7) hη7
  obtain ⟨R6,hR6,hR6t⟩ := h6 (η/7) hη7
  obtain ⟨R8,hR8,hR8t⟩ := h8 (η/7) hη7
  let R := R2+R4+R6+R8
  have hR : 0 ≤ R := by unfold R; positivity
  refine ⟨sqrt (sqrt (2000*R)),sqrt_nonneg _,?_⟩
  filter_upwards [hR2t,hR4t,hR6t,hR8t,hgfail.eventually (Iio_mem_nhds hη7),
    hC.eventually (Iio_mem_nhds hη7),hm.eventually (Iio_mem_nhds hη7),
    eventually_gt_atTop (0:ℕ)] with n ht2 ht4 ht6 ht8 hg hc hm hn
  let A2 : Set Ω := {ω | R2 < ‖(sqrt (n:ℝ))⁻¹*((∑ i ∈ Finset.range n, (sample.obs i ω)^2)-(n:ℝ)*1)‖}
  let A4 : Set Ω := {ω | R4 < ‖(sqrt (n:ℝ))⁻¹*((∑ i ∈ Finset.range n, (sample.obs i ω)^4)-(n:ℝ)*3)‖}
  let A6 : Set Ω := {ω | R6 < ‖(sqrt (n:ℝ))⁻¹*((∑ i ∈ Finset.range n, (sample.obs i ω)^6)-(n:ℝ)*15)‖}
  let A8 : Set Ω := {ω | R8 < ‖(sqrt (n:ℝ))⁻¹*((∑ i ∈ Finset.range n, (sample.obs i ω)^8)-(n:ℝ)*105)‖}
  let B := (G n)ᶜ
  let C : Set Ω := {ω | 1/1000000 ≤ ‖m.estimate n ω - point 0‖}
  let D : Set Ω := {ω | ¬ (m.estimate n ω ∈ domain ∧
    IsMaxOn (sampleLogLikelihood sample logDensity n ω) domain (m.estimate n ω))}
  have hsub : {ω | sqrt (sqrt (2000*R)) <
      ‖sqrt (sqrt (sqrt (n:ℝ)))*(m.estimate n ω 0)‖} ⊆ A2∪A4∪A6∪A8∪B∪C∪D := by
    intro ω hw
    by_contra hh
    simp only [mem_union,not_or] at hh
    have hfit := not_not.mp hh.2
    let q := m.estimate n ω 0
    let s := m.estimate n ω 1
    let x : Fin n → ℝ := fun i ↦ sample.obs i ω
    have he : pointAt s q = m.estimate n ω := by
      ext i; fin_cases i <;> rfl
    have hq : 0 ≤ q := hfit.1.1
    have hs : 0 < s := hfit.1.2
    have hmax : IsMaxOn (fun p ↦ ∑ i, logDensity (x i) p) domain (pointAt s q) := by
      rw [he]
      intro p hp
      have h := hfit.2 hp
      change sampleLogLikelihood sample logDensity n ω p ≤
        sampleLogLikelihood sample logDensity n ω (m.estimate n ω) at h
      rw [sampleLogLikelihood_eq_fin,sampleLogLikelihood_eq_fin] at h
      exact h
    have hcon : ‖m.estimate n ω-point 0‖ < 1/1000000 := by
      apply not_le.mp; exact hh.1.2
    have hq' : |q| < 1/1000000 :=
      (show |q| ≤ ‖m.estimate n ω-point 0‖ from by
        simpa [point,Real.norm_eq_abs,q] using PiLp.norm_apply_le (m.estimate n ω-point 0) 0).trans_lt hcon
    have hs' : |s-1| < 1/1000000 :=
      (show |s-1| ≤ ‖m.estimate n ω-point 0‖ from by
        simpa [point,Real.norm_eq_abs,s] using PiLp.norm_apply_le (m.estimate n ω-point 0) 1).trans_lt hcon
    have hsmall : q^2 ≤ 1/1000000000000 := by rw [abs_of_nonneg hq] at hq'; nlinarith
    have hs2 : s^2 ∈ Icc (1/4:ℝ) 2 := by
      have h1 := (abs_lt.mp hs').1
      have h2 := (abs_lt.mp hs').2
      exact ⟨by nlinarith,by nlinarith⟩
    have hG' : ω ∈ G n := by simpa [B] using hh.1.1.2
    have h10 : (n:ℝ)⁻¹*(∑ i, |x i|^10)≤2000 := by
      rw [show (∑ i:Fin n, |x i|^10) = ∑ i ∈ Finset.range n, |sample.obs i ω|^10 from
        (Finset.sum_range (fun i:ℕ ↦ |sample.obs i ω|^10)).symm]
      exact hG'
    have hroot : 0 < sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
    let d := R/sqrt (n:ℝ)
    have hdiff (k : ℕ) (c r : ℝ) (hr : r≤R)
        (ht : ‖(sqrt (n:ℝ))⁻¹*((∑ i ∈ Finset.range n, (sample.obs i ω)^k)-(n:ℝ)*c)‖≤r) :
        |(n:ℝ)⁻¹*(∑ i, (x i)^k)-c| ≤ d := by
      rw [show (∑ i:Fin n, (x i)^k) = ∑ i ∈ Finset.range n, (sample.obs i ω)^k from
        (Finset.sum_range (fun i:ℕ ↦ (sample.obs i ω)^k)).symm]
      rw [Real.norm_eq_abs,abs_mul,abs_of_nonneg (inv_nonneg.mpr hroot.le)] at ht
      have he : (n:ℝ)⁻¹*(∑ i ∈ Finset.range n, (sample.obs i ω)^k)-c =
        (n:ℝ)⁻¹*((∑ i ∈ Finset.range n, (sample.obs i ω)^k)-(n:ℝ)*c) := by field_simp
      rw [he,abs_mul,abs_of_nonneg (inv_nonneg.mpr (Nat.cast_nonneg n))]
      have hh := mul_le_mul_of_nonneg_left (ht.trans hr) (inv_nonneg.mpr hroot.le)
      have hsq : (sqrt (n:ℝ))⁻¹*(sqrt (n:ℝ))⁻¹=(n:ℝ)⁻¹ := by
        calc
          _ = ((sqrt (n:ℝ))^2)⁻¹ := by rw [← inv_pow]; ring
          _ = _ := by rw [sq_sqrt (Nat.cast_nonneg n)]
      rw [← mul_assoc,hsq] at hh
      simpa [d,div_eq_mul_inv,mul_comm] using hh
    have hd2 := hdiff 2 1 R2 (by unfold R; linarith) (not_lt.mp (show ¬ R2 < _ from hh.1.1.1.1.1.1))
    have hd4 := hdiff 4 3 R4 (by unfold R; linarith) (not_lt.mp (show ¬ R4 < _ from hh.1.1.1.1.1.2))
    have hd6 := hdiff 6 15 R6 (by unfold R; linarith) (not_lt.mp (show ¬ R6 < _ from hh.1.1.1.1.2))
    have hd8 := hdiff 8 105 R8 (by unfold R; linarith) (not_lt.mp (show ¬ R8 < _ from hh.1.1.1.2))
    have hb := allFree_deterministic_rate hn x q s d hq hs hmax hs2 (by unfold d; positivity)
      hd2 hd4 hd6 hd8 h10 hsmall
    have hbound : sqrt (n:ℝ)*q^4 ≤ 2000*R := by
      unfold d at hb
      calc
        _ ≤ sqrt (n:ℝ)*(2000*(R/sqrt (n:ℝ))) := mul_le_mul_of_nonneg_left hb hroot.le
        _ = _ := by field_simp
    have hE : (sqrt (sqrt (sqrt (n:ℝ)))*q)^4 = sqrt (n:ℝ)*q^4 := by
      rw [mul_pow,show (4:ℕ)=2*2 by decide,pow_mul,pow_mul,sq_sqrt (sqrt_nonneg _),sq_sqrt (sqrt_nonneg _)]
    have hh' : ‖sqrt (sqrt (sqrt (n:ℝ)))*q‖ ≤ sqrt (sqrt (2000*R)) := by
      rw [Real.norm_eq_abs,← sqrt_sq_eq_abs]
      apply sqrt_le_sqrt
      apply (le_sqrt (sq_nonneg _) (by positivity)).mpr
      rw [← pow_mul,hE]
      exact hbound
    exact (not_lt_of_ge hh') hw
  calc
    _ ≤ P (A2∪A4∪A6∪A8∪B∪C∪D) := measure_mono hsub
    _ ≤ P A2+P A4+P A6+P A8+P B+P C+P D := by
      exact (measure_union_le _ _).trans (add_le_add
        ((measure_union_le _ _).trans (add_le_add
          ((measure_union_le _ _).trans (add_le_add
            ((measure_union_le _ _).trans (add_le_add
              ((measure_union_le _ _).trans (add_le_add (measure_union_le _ _) le_rfl)) le_rfl)) le_rfl)) le_rfl)) le_rfl)
    _ < η := by
      have hh := ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add
        (ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add ht2 ht4) ht6) ht8) hg) hc) hm
      have he : η/7+η/7+η/7+η/7+η/7+η/7+η/7=η := by
        calc
          _ = (η/7)*7 := by ring
          _ = η := ENNReal.div_mul_cancel (by norm_num) (by simp)
      exact hh.trans_le he.le

theorem allFree_normalized_log {σ : ℝ} (hs : 0 < σ) (x : ℝ) (p : Parameter)
    (hp : p ∈ domain) :
    logDensity (σ⁻¹*x) (σ⁻¹ • p) = logDensity x p+log σ := by
  have hscale : 0 < p 1 := hp.2
  unfold logDensity
  simp only [PiLp.smul_apply,smul_eq_mul]
  rw [Real.log_mul (inv_ne_zero hs.ne') hscale.ne',Real.log_inv]
  have he1 : (σ⁻¹*x-σ⁻¹*p 0)^2/(2*(σ⁻¹*p 1)^2)=(x-p 0)^2/(2*(p 1)^2) := by
    field_simp
  have he2 : -(2*(σ⁻¹*p 0)*(σ⁻¹*x))/(σ⁻¹*p 1)^2= -(2*p 0*x)/(p 1)^2 := by
    field_simp
  rw [he1,he2]
  ring

theorem scaled_mem {σ : ℝ} (hs : 0 < σ) {p : Parameter} (hp : p ∈ domain) :
    σ • p ∈ domain := by
  exact ⟨mul_nonneg hs.le hp.1,mul_pos hs hp.2⟩

/-- Transfer the standardized eighth-root rate to arbitrary positive
half-normal scale. -/
theorem allFree_eighth_rate_scaled {σ : ℝ} (hs : 0 < σ)
    (sample : IIDSample P (law (pointAt σ 0)))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity domain m) :
    BoundedInProbability P (fun (n : ℕ) ω ↦ sqrt (sqrt (sqrt (n:ℝ)))*(m.estimate n ω 0)) := by
  let s := sample.mapObservations (show Measurable (fun x : ℝ ↦ σ⁻¹*x) by fun_prop)
  let t : IIDSample P (law (point 0)) :=
    ⟨s.obs,s.independent,fun i ↦ normalized_law hs ▸ s.law i⟩
  let e : EstimatorSequence Ω Parameter := ⟨fun n ω ↦ σ⁻¹ • m.estimate n ω,
    fun n ↦ (show Continuous (fun p : Parameter ↦ σ⁻¹ • p) by fun_prop).measurable.comp (m.measurable_estimate n)⟩
  have he : MaximizesInProbability t logDensity domain e := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ measure_mono ?_
    intro ω hw hfit
    apply hw
    refine ⟨scaled_mem (inv_pos.mpr hs) hfit.1,?_⟩
    intro a ha
    have hc := hfit.2 (scaled_mem hs ha)
    have hL (z : Parameter) (hz : z ∈ domain) :
        sampleLogLikelihood t logDensity n ω (σ⁻¹ • z) =
          sampleLogLikelihood sample logDensity n ω z+
          ∑ i ∈ Finset.range n, log σ := by
      unfold sampleLogLikelihood
      simp only [t,s,IIDSample.mapObservations,Function.comp_apply,allFree_normalized_log hs _ _ hz,
        Finset.sum_add_distrib]
    have hEq : σ⁻¹ • (σ • a)=a := by rw [smul_smul,inv_mul_cancel₀ hs.ne',one_smul]
    change sampleLogLikelihood t logDensity n ω a ≤
      sampleLogLikelihood t logDensity n ω (σ⁻¹ • m.estimate n ω)
    rw [← hEq,hL _ (scaled_mem hs ha),hL _ hfit.1]
    exact add_le_add hc le_rfl
  have ht := allFree_eighth_rate t e he
  intro η hη
  obtain ⟨R,hR,hRtail⟩ := ht η hη
  refine ⟨σ*R,mul_nonneg hs.le hR,?_⟩
  filter_upwards [hRtail] with n hn
  apply (measure_mono (show {ω | σ*R < ‖sqrt (sqrt (sqrt (n:ℝ)))*m.estimate n ω 0‖} ⊆
    {ω | R < ‖sqrt (sqrt (sqrt (n:ℝ)))*e.estimate n ω 0‖} from ?_)).trans_lt hn
  intro ω hw
  change R < |sqrt (sqrt (sqrt (n:ℝ)))*(σ⁻¹*m.estimate n ω 0)|
  have h : sqrt (sqrt (sqrt (n:ℝ)))*(σ⁻¹*m.estimate n ω 0) =
    σ⁻¹*(sqrt (sqrt (sqrt (n:ℝ)))*m.estimate n ω 0) := by ring
  rw [h,abs_mul,abs_of_pos (inv_pos.mpr hs)]
  have h' : σ*R < |sqrt (sqrt (sqrt (n:ℝ)))*m.estimate n ω 0| := hw
  rw [← div_eq_inv_mul]
  exact (lt_div_iff₀ hs).mpr (by simpa [mul_comm] using h')

/-- The second moment is a root-n nuisance coordinate despite the
eighth-root location. The equality is exact on successful fits. -/
theorem allFree_second_moment_limit (sample : IIDSample P (law (point 0)))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity domain m) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ sqrt (n:ℝ)*
      ((m.estimate n ω 0)^2+(m.estimate n ω 1)^2-1))
      atTop id (fun _ ↦ P) (gaussianReal 0 2) := by
  apply limit_of_sub_tendstoInMeasure (score_clt sample)
  · intro n
    exact (((PiLp.continuous_apply 2 _ 0).measurable.comp (m.measurable_estimate n)).pow_const 2
      |>.add (((PiLp.continuous_apply 2 _ 1).measurable.comp (m.measurable_estimate n)).pow_const 2)
      |>.sub measurable_const).aemeasurable.const_mul _
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measure_mono
  intro ω hw hfit
  let x : Fin n → ℝ := fun i ↦ sample.obs i ω
  let p := m.estimate n ω
  have he : pointAt (p 1) (p 0) = p := by ext i; fin_cases i <;> rfl
  have hmax : IsMaxOn (fun q ↦ ∑ i, logDensity (x i) q) domain (pointAt (p 1) (p 0)) := by
    rw [he]
    intro q hq
    have h := hfit.2 hq
    change sampleLogLikelihood sample logDensity n ω q ≤ sampleLogLikelihood sample logDensity n ω p at h
    rwa [sampleLogLikelihood_eq_fin,sampleLogLikelihood_eq_fin] at h
  have hvar := allFree_variance_profile hn x (p 0) (p 1) hfit.1.1 hfit.1.2 hmax
  change ε ≤ ‖sqrt (n:ℝ)*((p 0)^2+(p 1)^2-1) -
    (sqrt (n:ℝ))⁻¹*(∑ i ∈ Finset.range n, ((sample.obs i ω)^2-1))-0‖ at hw
  rw [Finset.sum_range (fun i : ℕ ↦ (sample.obs i ω)^2-1),Finset.sum_sub_distrib,
    Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,← hvar] at hw
  have hzero : sqrt (n:ℝ)*((p 0)^2+(p 1)^2-1) -
    (sqrt (n:ℝ))⁻¹*((n:ℝ)*((p 1)^2+(p 0)^2)-(n:ℝ)*1)-0=0 := by
    have hs := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
    field_simp
    rw [sq_sqrt (Nat.cast_nonneg n)]
    ring
  rw [hzero,norm_zero] at hw
  exact hε.not_ge hw

end Asymptotics.FoldnormSymmetryExpansion
end
