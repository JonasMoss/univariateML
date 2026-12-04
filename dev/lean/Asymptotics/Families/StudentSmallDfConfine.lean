module

public import Asymptotics.Families.StudentSmallDf
import all Asymptotics.Families.StudentSmallDf
import all UnivariateML.Family.StudentFaces
import all Asymptotics.Families.StudentHeavy
import all Asymptotics.Face.StudentTUnconditional
public import Asymptotics.Families.StudentHeavyConsistency
import all Asymptotics.Families.StudentRegular
import all Asymptotics.Families.StudentCommon
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.InnerProductSpace.LinearMap

set_option linter.style.header false

/-! # Student local derivative data at arbitrary positive degrees of freedom -/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.StudentSmallDf

open Asymptotics.StudentCommon
open Asymptotics.StudentHeavy (scoreCoord_bound_log)

open Real
open Asymptotics.Face.StudentT (logDensity domain)

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3)



def closedDomain (T : ℝ) : Set V := {p | 0 ≤ p 2 ∧ p 2 ≤ T}
theorem closedDomain_closed (T : ℝ) : IsClosed (closedDomain T) :=
  (isClosed_le continuous_const (PiLp.continuous_apply 2 _ 2)).inter
    (isClosed_le (PiLp.continuous_apply 2 _ 2) continuous_const)

noncomputable def tailPenalty (x : ℝ) (p : V) : ℝ :=
  log (1+((x-p 0)*exp (-p 1))^2/2)

theorem penalty_nonneg (x : ℝ) (p : V) : 0 ≤ tailPenalty x p :=
  log_nonneg (by nlinarith [sq_nonneg ((x-p 0)*exp (-p 1))])

theorem logDensity_upper {T : ℝ} (hT : 1 ≤ T) :
    ∃ B : ℝ, ∀ x q, q ∈ closedDomain T →
      logDensity x q ≤ B-q 1-((T⁻¹+1)/2)*tailPenalty x q := by
  obtain ⟨B₀,hB₀⟩ := Face.StudentT.global_logDensity_upper
  have hN : ContinuousOn normalizer (Icc (1:ℝ) T) := fun x hx ↦
    (analytic_normalizer (zero_lt_one.trans_le hx.1)).continuousAt.continuousWithinAt
  obtain ⟨B₁,hB₁⟩ := (isCompact_Icc.image_of_continuousOn hN).isBounded.exists_norm_le
  let B := max B₀ B₁
  have hTp : 0 < T := zero_lt_one.trans_le hT
  have ha : (T⁻¹+1)/2 ≤ 1 := by linarith [inv_le_one_of_one_le₀ hT]
  refine ⟨B,?_⟩
  intro x q hq
  by_cases ht : q 2 ≤ 1
  · have hh := hB₀ x q ⟨hq.1,ht⟩
    have h := mul_le_mul_of_nonneg_right ha (penalty_nonneg x q)
    change logDensity x q ≤ B₀-q 1-tailPenalty x q at hh
    linarith only [hh,h,le_max_left B₀ B₁]
  · have hq1 : 1 < q 2 := lt_of_not_ge ht
    have hqp : 0 < q 2 := zero_lt_one.trans hq1
    have hB := hB₁ _ ⟨q 2,⟨hq1.le,hq.2⟩,rfl⟩
    rw [Real.norm_eq_abs] at hB
    have hlog : tailPenalty x q ≤ log (denominator x q) := by
      unfold tailPenalty denominator StudentCommon.residual
      apply log_le_log (by positivity)
      nlinarith [mul_nonneg (show 0 ≤ q 2-1/2 by linarith) (sq_nonneg ((x-q 0)*exp (-q 1)))]
    have hcoef : (T⁻¹+1)/2 ≤ ((q 2)⁻¹+1)/2 := by
      linarith [(inv_le_inv₀ hTp hqp).2 hq.2] -- corrected below
    have hprod := mul_le_mul hcoef hlog (penalty_nonneg x q) (by positivity : 0 ≤ ((q 2)⁻¹+1)/2)
    rw [← finiteLogDensity_eq x hqp]
    change normalizer (q 2)-q 1-((q 2)⁻¹+1)/2*log (denominator x q) ≤ _
    linarith only [hprod,hB,le_abs_self (normalizer (q 2)),le_max_right B₀ B₁]

theorem observationScore_deriv (x : ℝ) {p : V} (hp : 0 ≤ p 2) :
    HasDerivAt (fun u ↦ logDensity u p) (observationScore x p) x := by
  let z (u : ℝ) := (u-p 0)*Real.exp (-p 1)
  have hz : HasDerivAt z (Real.exp (-p 1)) x := by
    simpa using ((hasDerivAt_id x).sub_const (p 0)).mul_const (Real.exp (-p 1))
  by_cases ht : p 2 = 0
  · have h := ((hz.pow 2).div_const 2).const_sub (-p 1-Real.log (2*Real.pi)/2)
    have he : (fun u ↦ logDensity u p) = fun u ↦ -p 1-Real.log (2*Real.pi)/2-z u^2/2 := by
      funext u
      simp [logDensity, ht, z]
    rw [he]
    apply h.congr_deriv
    simp [observationScore, ht,z]
    ring
  · have hpos : 0 < 1+p 2*(z x)^2 :=
      lt_of_lt_of_le (by norm_num) (le_add_of_nonneg_right (mul_nonneg hp (sq_nonneg _)))
    have h := ((((hz.pow 2).const_mul (p 2)).const_add 1).log hpos.ne').const_mul
      ((p 2)⁻¹+1)
    have h' := (h.div_const 2).const_sub
      (-p 1-Real.log (2*Real.pi)/2 + Real.log (Real.Gamma (((p 2)⁻¹+1)/2)) -
        Real.log (Real.Gamma ((p 2)⁻¹/2)) - Real.log ((p 2)⁻¹/2)/2)
    have he : (fun u ↦ logDensity u p) = fun u ↦
      -p 1-Real.log (2*Real.pi)/2 + Real.log (Real.Gamma (((p 2)⁻¹+1)/2)) -
        Real.log (Real.Gamma ((p 2)⁻¹/2)) - Real.log ((p 2)⁻¹/2)/2 -
        ((p 2)⁻¹+1)*Real.log (1+p 2*z u^2)/2 := by
      funext u
      simp [logDensity, ht,z]
    rw [he]
    apply h'.congr_deriv
    unfold observationScore
    change _ = -(1+p 2)*(x-p 0)*Real.exp (-p 1)^2/(1+p 2*(z x)^2)
    simp only [Pi.pow_apply]
    field_simp [hpos.ne',ht]
    unfold z
    ring


/-- Identification holds on the entire closed shape interval, including the
normal seam and the Cauchy endpoint. -/
theorem identifiable {p q : V} (hp : 0 ≤ p 2) (hq : 0 ≤ q 2)
    (he : ∀ x, logDensity x p = logDensity x q) : p = q := by
  have hf : (fun x ↦ logDensity x p) = fun x ↦ logDensity x q := funext he
  have hd (x : ℝ) : observationScore x p = observationScore x q := by
    rw [← (observationScore_deriv x hp).deriv,hf,
      (observationScore_deriv x hq).deriv]
  let a := exp (-p 1)^2
  let b := exp (-q 1)^2
  have ha : 0 < a := sq_pos_of_pos (exp_pos _)
  have hb : 0 < b := sq_pos_of_pos (exp_pos _)
  have hP : 0 ≤ p 2 := hp
  have hQ : 0 ≤ q 2 := hq
  have hm : p 0 = q 0 := by
    have h := hd (p 0)
    simp [observationScore] at h
    have hdq : 0 < 1+q 2*((p 0-q 0)*exp (-q 1))^2 := by positivity
    have heq := (div_eq_zero_iff.mp h.symm).resolve_right hdq.ne'
    have hq' : 0 < 1+q 2 := by linarith
    have hb' : exp (-q 1)^2 ≠ 0 := (sq_pos_of_pos (exp_pos _)).ne'
    have hm' : p 0-q 0 = 0 := by
      rcases mul_eq_zero.mp heq with hz|hz
      · rcases mul_eq_zero.mp hz with hz|hz
        · linarith
        · exact hz
      · exact (hb' hz).elim
    linarith
  have h1 := hd (p 0+1)
  have h2 := hd (p 0+2)
  simp only [observationScore,← hm,add_sub_cancel_left,one_mul,
    mul_pow,one_pow,mul_one] at h1 h2
  change -(1+p 2)*a/(1+p 2*a) = -(1+q 2)*b/(1+q 2*b) at h1
  change -(1+p 2)*2*a/(1+p 2*(2^2*a)) = -(1+q 2)*2*b/(1+q 2*(2^2*b)) at h2
  have hd1 : 0 < 1+p 2*a := by positivity
  have hd2 : 0 < 1+q 2*b := by positivity
  have hd3 : 0 < 1+p 2*(2^2*a) := by positivity
  have hd4 : 0 < 1+q 2*(2^2*b) := by positivity
  have hA := (div_eq_div_iff hd1.ne' hd2.ne').mp h1
  have hB := (div_eq_div_iff hd3.ne' hd4.ne').mp h2
  have heA : (1+p 2)*a = (1+q 2)*b := by linarith only [hA,hB]
  have heT : p 2*a = q 2*b := by
    have hh : (1+p 2)*a*(p 2*a-q 2*b) = 0 := by
      calc
        _ = (1+q 2)*b*(p 2*a)-(1+p 2)*a*(q 2*b) := by rw [← heA]; ring
        _ = 0 := by nlinarith [hA,heA]
    exact sub_eq_zero.mp ((mul_eq_zero.mp hh).resolve_left (by positivity))
  have hab : a = b := by linarith only [heA,heT]
  have ht : p 2 = q 2 := mul_right_cancel₀ ha.ne' (by simpa [hab] using heT)
  have hs : p 1 = q 1 := by
    have he' : exp (-p 1-p 1) = exp (-q 1-q 1) := by
      simpa only [a,b,sub_eq_add_neg,exp_add,pow_two] using hab
    linarith [exp_injective he']
  apply WithLp.ofLp_injective
  funext i
  fin_cases i <;> assumption


theorem continuous_logDensity {p : V} (hp : 0 ≤ p 2) :
    Continuous (fun x ↦ logDensity x p) :=
  continuous_iff_continuousAt.mpr fun x ↦ (observationScore_deriv x hp).continuousAt

theorem logDensity_continuousOn (x : ℝ) (T : ℝ) :
    ContinuousOn (logDensity x) (closedDomain T) := by
  intro p hp
  by_cases ht : p 2 = 0
  · have hn : domain ∈ 𝓝[closedDomain T] p := by
      have h := (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2).continuousAt
        (show Iio (1:ℝ) ∈ 𝓝 (p 2) from Iio_mem_nhds (by rw [ht]; norm_num))
      exact mem_nhdsWithin_iff_exists_mem_nhds_inter.mpr
        ⟨_,h,fun q hq ↦ ⟨hq.2.1,le_of_lt hq.1⟩⟩
    have hc := Face.StudentT.logDensity_continuousOn x p (show p ∈ domain from ⟨hp.1,by rw [ht]; norm_num⟩)
    exact hc.mono_of_mem_nhdsWithin hn
  · exact (analytic_logDensity x (lt_of_le_of_ne hp.1 (Ne.symm ht))).continuousAt.continuousWithinAt

theorem logarithm_integrable_truth {p : V} (hp : p ∈ posDomain) :
    Integrable (fun x ↦ logDensity x p) (law p) := by
  obtain ⟨r,hr,hball,a,b,C,B,hb,hab,hC,hB,hD,hE⟩ := local_envelopes hp
  have hpk : p ∈ Metric.closedBall p r := Metric.mem_closedBall_self hr.le
  have hi := weight_integrable_of_compact hpk hC.le hab hD
  letI := law_isProbabilityMeasure hp.le
  let R := ‖p‖
  let J := 1+p 2 * (2*(1+R^2)*exp (2*R))
  have hJ : 0 < J := by dsimp [J,R]; positivity [show 0 < p 2 from hp]
  have hlog (x : ℝ) : |log (denominator x p)| ≤ J^b/b*weight b x := by
    have hz := residual_sq_bound x p (norm_nonneg p) (PiLp.norm_apply_le p 0) (PiLp.norm_apply_le p 1)
    have hD' : denominator x p ≤ J*(1+x^2) := by
      have hh := mul_le_mul_of_nonneg_left hz (show 0 ≤ p 2 from hp.le)
      unfold denominator
      dsimp [J,R]
      nlinarith only [hh,sq_nonneg x]
    have hD1 : 1 ≤ denominator x p := by unfold denominator; nlinarith [mul_nonneg hp.le (sq_nonneg (StudentCommon.residual x p))]
    rw [abs_of_nonneg (log_nonneg hD1)]
    refine (log_le_rpow_div (denominator_pos x hp).le hb).trans ?_
    calc
      _ ≤ (J*(1+x^2))^b/b := div_le_div_of_nonneg_right (rpow_le_rpow (denominator_pos x hp).le hD' hb.le) hb.le
      _ = _ := by rw [mul_rpow hJ.le (by positivity)]; unfold weight; ring
  have hil : Integrable (fun x ↦ log (denominator x p)) (law p) := by
    apply (hi.const_mul (J^b/b)).mono' (by
      exact (measurable_log.comp (by unfold denominator StudentCommon.residual; fun_prop)).aestronglyMeasurable)
    exact ae_of_all _ fun x ↦ by rw [Real.norm_eq_abs]; exact hlog x
  have h := (integrable_const (normalizer (p 2)-p 1)).sub
    (hil.const_mul (((p 2)⁻¹+1)/2))
  apply h.congr
  filter_upwards [] with x
  rw [← finiteLogDensity_eq x hp]
  rfl

theorem interval_bound {p : V} (hp : p ∈ posDomain) {C : ℝ}
    (hC : ∀ x, density p x ≤ C) (m d : ℝ) (hd : 0 < d) :
    (law p).real (Icc (m-2*d) (m+2*d)) ≤ C*(4*d) := by
  let S := Icc (m-2*d) (m+2*d)
  have hmeas : MeasurableSet S := measurableSet_Icc
  have hiv : IsFiniteMeasure (volume.restrict S) := isFiniteMeasure_restrict.mpr (by simp [S])
  have hi := (density_integrable hp.le).restrict (s := S)
  have hnon : 0 ≤ᵐ[volume.restrict S] density p := ae_of_all _ fun x ↦ (exp_pos _).le
  change (law p S).toReal ≤ _
  rw [law,withDensity_apply _ hmeas,← ofReal_integral_eq_lintegral_ofReal hi hnon,
    ENNReal.toReal_ofReal (integral_nonneg_of_ae hnon)]
  calc
    _ ≤ ∫ x in S, C := integral_mono hi (integrable_const C) hC
    _ = _ := by
      simp [S,Real.volume_Icc,show m+2*d-(m-2*d) = 4*d by ring,hd.le,mul_comm] <;> ring <;> simp

theorem awayWeight_mean {p : V} (hp : p ∈ posDomain)
    {u : ℝ} (hu : u < 1) : ∃ d > (0:ℝ), ∀ m, u ≤ ∫ x, awayWeight d m x ∂law p := by
  letI := law_isProbabilityMeasure hp.le
  obtain ⟨a,ha,C,hC,hD⟩ := compact_density_envelope (K := {p}) isCompact_singleton (singleton_subset_iff.mpr hp)
  have hbound (x : ℝ) : density p x ≤ C := by
    refine (hD x p (mem_singleton _)).trans ?_
    have hh : (1+x^2)^(-a) ≤ 1 := rpow_le_one_of_one_le_of_nonpos (by linarith [sq_nonneg x]) (by linarith)
    exact mul_le_of_le_one_right hC.le hh
  let d := (1-u)/(4*C)
  have hd : 0 < d := by dsimp [d]; positivity
  refine ⟨d,hd,fun m ↦ ?_⟩
  let S : Set ℝ := Icc (m-2*d) (m+2*d)
  have hmeas : MeasurableSet S := measurableSet_Icc
  have hle (x : ℝ) : 1-awayWeight d m x ≤ S.indicator (fun _ ↦ (1:ℝ)) x := by
    by_cases hx : x ∈ S
    · rw [Set.indicator_of_mem hx]
      linarith [(awayWeight_bounds d m x).1]
    · rw [Set.indicator_of_notMem hx]
      have ha : 2*d ≤ |x-m| := by
        by_contra! h
        apply hx
        exact ⟨by linarith [(abs_lt.mp h).1],by linarith [(abs_lt.mp h).2]⟩
      have hq : 2 ≤ |x-m|/d := (le_div_iff₀ hd).mpr ha
      unfold awayWeight
      rw [min_eq_left (by linarith),max_eq_right zero_le_one]
      norm_num
  have hi := (integrable_const (μ := law p) (1:ℝ)).sub (awayWeight_integrable d m)
  have h := integral_mono hi ((integrable_const (1:ℝ)).indicator hmeas) hle
  rw [integral_sub' (integrable_const 1) (awayWeight_integrable d m), integral_indicator hmeas] at h
  simp only [integral_const,measure_univ,ENNReal.toReal_one,smul_eq_mul,mul_one,
    Measure.restrict_apply_univ,measureReal_def] at h
  have hS := interval_bound hp hbound m d hd
  have he : C*(4*d) = 1-u := by dsimp [d]; field_simp
  change (law p S).toReal ≤ C*(4*d) at hS
  rw [he] at hS
  linarith


theorem bulkWeight_mean {p : V} (hp : p ∈ posDomain) {u : ℝ} (hu : u < 1) :
    ∃ M > (0:ℝ), u ≤ ∫ x, bulkWeight M x ∂law p := by
  letI := law_isProbabilityMeasure hp.le
  have hlim : Tendsto (fun n : ℕ ↦ ∫ x, bulkWeight ((n:ℝ)+1) x ∂law p) atTop
      (𝓝 (∫ x, (1:ℝ) ∂law p)) := by
    apply tendsto_integral_of_dominated_convergence (fun _ ↦ (1:ℝ))
    · intro n
      exact ((by unfold bulkWeight; fun_prop : Measurable (bulkWeight ((n:ℝ)+1))).aestronglyMeasurable)
    · exact integrable_const _
    · intro n
      exact ae_of_all _ fun x ↦ by rw [Real.norm_of_nonneg (bulkWeight_bounds _ _).1]; exact (bulkWeight_bounds _ _).2
    · filter_upwards [] with x
      have ht : Tendsto (fun n : ℕ ↦ ((n:ℝ)+1)^2) atTop atTop :=
        (tendsto_pow_atTop (by decide : (2:ℕ) ≠ 0)).comp (tendsto_atTop_add_const_right _ _ (tendsto_natCast_atTop_atTop : Tendsto (fun n : ℕ ↦ (n:ℝ)) atTop atTop))
      have hzero : Tendsto (fun n : ℕ ↦ x^2/((n:ℝ)+1)^2) atTop (𝓝 0) :=
        tendsto_const_nhds.div_atTop ht
      have hh := (tendsto_const_nhds (x := (0:ℝ))).max ((tendsto_const_nhds (x := (1:ℝ))).sub hzero)
      simpa [bulkWeight] using hh
  simp only [integral_const,probReal_univ,one_smul] at hlim
  obtain ⟨n,hn⟩ := eventually_atTop.mp (hlim.eventually (Ioi_mem_nhds hu))
  exact ⟨(n:ℝ)+1,by positivity,(hn n le_rfl).le⟩

private theorem weighted_scale_bound (p : V) (q : ℝ → ℝ)
    {d : ℝ} (hd : 0 < d) (hq : ∀ x, 0 ≤ q x ∧ q x ≤ 1)
    (hfar : ∀ x, 0 < q x → d ≤ |x-p 0|) (x : ℝ) :
    (Real.log (d^2/2)-2*p 1)*q x ≤ tailPenalty x p := by
  by_cases hq0 : q x = 0
  · simp [hq0, penalty_nonneg]
  have h := Face.StudentT.tail_penalty_lower (η := p 1) hd
    (hfar x (lt_of_le_of_ne (hq x).1 (Ne.symm hq0)))
  exact (mul_le_mul_of_nonneg_right h (hq x).1).trans
    (mul_le_of_le_one_right (penalty_nonneg x p) (hq x).2)

private theorem weighted_location_bound (p : V) {M : ℝ} (hM : 0 < M) (x : ℝ) :
    Real.log (1 + (max 0 (|p 0|-M)*Real.exp (-p 1))^2/2)*bulkWeight M x ≤ tailPenalty x p := by
  by_cases hq0 : bulkWeight M x = 0
  · simp [hq0, penalty_nonneg]
  have hx : |x| ≤ M := by
    have h : 0 < bulkWeight M x := lt_of_le_of_ne (bulkWeight_bounds M x).1 (Ne.symm hq0)
    unfold bulkWeight at h
    rw [lt_max_iff] at h
    have h' := h.resolve_left (lt_irrefl _)
    have hs : x^2 ≤ M^2 := by
      have hh := (sub_pos.mp h').le
      have hM2 : 0 < M^2 := by positivity
      have := (div_le_iff₀ hM2).mp hh
      linarith
    exact (sq_le_sq₀ (abs_nonneg x) hM.le).mp (by simpa only [sq_abs] using hs)
  have ha : |p 0|-M ≤ |x-p 0| := by
    have h := abs_sub_abs_le_abs_sub (p 0) x
    rw [abs_sub_comm] at h
    linarith
  have hv : max 0 (|p 0|-M) ≤ |x-p 0| := max_le (abs_nonneg _) ha
  have hm := mul_le_mul_of_nonneg_right hv (Real.exp_pos (-p 1)).le
  have hsq := pow_le_pow_left₀ (mul_nonneg (le_max_left _ _) (Real.exp_pos _).le) hm 2
  have hlog : Real.log (1+(max 0 (|p 0|-M)*Real.exp (-p 1))^2/2) ≤ tailPenalty x p := by
    unfold tailPenalty
    apply Real.log_le_log (by positivity)
    simp only [mul_pow, sq_abs] at hsq
    rw [mul_pow]
    linarith
  exact (mul_le_mul_of_nonneg_right hlog (bulkWeight_bounds M x).1).trans
    (mul_le_of_le_one_right (penalty_nonneg x p) (bulkWeight_bounds M x).2)

theorem compact_exclusion_bounded {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {ν : Measure ℝ} [IsProbabilityMeasure ν]
    (sample : IIDSample P ν) (truth : V)
    (hi : Integrable (fun x ↦ logDensity x truth) ν)
    {T : ℝ} (hT : 1 ≤ T) {b e : ℝ} (hbpos : 0 < b) (he : 0 < e)
    (hc : 1/2 < ((T⁻¹+1)/2)*b)
    {M0 d : ℝ} (hM0 : 0 < M0) (hd : 0 < d)
    (hbulk : b+e ≤ ∫ x, bulkWeight M0 x ∂ν)
    (haway : ∀ m, b+e ≤ ∫ x, awayWeight d m x ∂ν) :
    ∃ R : ℝ, 0 ≤ R ∧ Excludes P (meanGap sample logDensity truth)
      (closedDomain T \ Metric.closedBall 0 R) 1 := by
  obtain ⟨B,hB⟩ := logDensity_upper hT
  let L := (∫ x, logDensity x truth ∂ν)-2
  let a₀ := (T⁻¹+1)/2
  have ha₀ : 0 < a₀ := by dsimp [a₀]; positivity [show 0 < T by linarith]
  let c := a₀*b
  have hcp : 0 < c := by linarith [show 1/2 < c from hc]
  let lo := (L-B+c*Real.log (d^2/2))/(2*c-1)
  let M := M0+Real.sqrt (2*Real.exp ((B-L-lo)/c))*Real.exp (B-L)
  let H := |lo|+|B-L|
  let R := Real.sqrt (M^2+H^2+T^2)
  have hM : 0 ≤ M := by dsimp [M]; positivity
  have hH : 0 ≤ H := by dsimp [H]; positivity
  let K := Icc (-(M0+d)) (M0+d)
  let : CompactSpace K := isCompact_iff_compactSpace.mp isCompact_Icc
  let : Nonempty K := ⟨⟨0,by dsimp [K]; constructor <;> linarith⟩⟩
  let v (x : ℝ) : C(K,ℝ) := ⟨fun m ↦ awayWeight d m.val x, by unfold awayWeight; fun_prop⟩
  have hv : Measurable v := ContinuousMap.measurable_iff_eval.mpr (fun m ↦ by
    change Measurable (awayWeight d m.val)
    unfold awayWeight
    fun_prop)
  have hvi : Integrable v ν :=
    (integrable_const (1:ℝ)).mono' hv.aestronglyMeasurable (ae_of_all _ fun x ↦
      (ContinuousMap.norm_le (v x) zero_le_one).mpr fun m ↦ by
        change ‖awayWeight d m.val x‖ ≤ 1
        rw [Real.norm_of_nonneg (awayWeight_bounds d _ _).1]
        exact (awayWeight_bounds d _ _).2)
  have hb : Measurable (bulkWeight M0) := by unfold bulkWeight; fun_prop
  have ht : Measurable (fun x ↦ logDensity x truth) :=
    Face.StudentT.logDensity_measurable.comp (measurable_id.prodMk measurable_const)
  let G (n : ℕ) : Set Ω :=
    {w | 0 < n} ∩ {w | b ≤ empiricalMean sample (bulkWeight M0) n w} ∩
      {w | ‖empiricalMean sample v n w - ∫ x, v x ∂ν‖ < e} ∩
      {w | L+1 ≤ empiricalMean sample (fun x ↦ logDensity x truth) n w}
  have mm {F : Type} [NormedAddCommGroup F] [NormedSpace ℝ F] [MeasurableSpace F]
      [BorelSpace F] [SecondCountableTopology F] {f : ℝ → F}
      (hf : Measurable f) (n : ℕ) : AEMeasurable (empiricalMean sample f n) P := by
    unfold empiricalMean
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hf.comp_aemeasurable
      (sample.law i).aemeasurable).const_smul (n:ℝ)⁻¹
  have hmG (n : ℕ) : NullMeasurableSet (G n) P := by
    have h₀ : MeasurableSet {w : Ω | 0 < n} := by
      by_cases hn : 0 < n <;> simp [hn]
    exact ((h₀.nullMeasurableSet.inter (nullMeasurableSet_le aemeasurable_const (mm hb n))).inter
      (nullMeasurableSet_lt ((mm hv n).sub_const _).norm aemeasurable_const)).inter
      (nullMeasurableSet_le aemeasurable_const (mm ht n))
  have hev : ∀ᵐ w ∂P, ∀ᶠ n in atTop, w ∈ G n := by
    filter_upwards [sample.empiricalMean_tendsto_ae hb (bulkWeight_integrable M0),
      sample.empiricalMean_tendsto_ae hv hvi,
      sample.empiricalMean_tendsto_ae ht hi] with w hwB hwV hwT
    have hbc : b < ∫ x, bulkWeight M0 x ∂ν := by linarith [hbulk]
    have htc : L+1 < ∫ x, logDensity x truth ∂ν := by dsimp [L]; linarith
    filter_upwards [eventually_gt_atTop (0:ℕ), hwB.eventually_const_lt hbc,
      Metric.tendsto_nhds.mp hwV e he, hwT.eventually_const_lt htc] with n hn hbn hvn htn
    exact ⟨⟨⟨hn,hbn.le⟩,by simpa [dist_eq_norm] using hvn⟩,htn.le⟩
  refine ⟨R,Real.sqrt_nonneg _,G,nullEvent_failure hmG hev,?_⟩
  intro n w hw p hp
  by_contra! hcomp
  have hn := hw.1.1.1
  have hbmean := hw.1.1.2
  have htruth := hw.2
  let A₀ := empiricalMean sample (fun x ↦ tailPenalty x p) n w
  let A := a₀*A₀
  have hA₀ : 0 ≤ A₀ := mul_nonneg (by positivity)
    (Finset.sum_nonneg fun i _ ↦ penalty_nonneg _ p)
  have hA : 0 ≤ A := mul_nonneg ha₀.le hA₀
  have hupper := empirical_mono sample n w (fun x ↦ hB x p hp.1)
  change empiricalMean sample (fun x ↦ logDensity x p) n w ≤
    empiricalMean sample (fun x ↦ B-p 1-a₀*tailPenalty x p) n w at hupper
  rw [empirical_const_sub sample hn,empirical_weight] at hupper
  have hcomp' : L ≤ B-p 1-A := by
    change meanGap sample logDensity truth n w p ≤ 1 at hcomp
    unfold meanGap at hcomp
    change L+1 ≤ empiricalMean sample (fun x ↦ logDensity x truth) n w at htruth
    change _ ≤ B-p 1-A at hupper
    linarith
  have hscale₀ : b*(Real.log (d^2/2)-2*p 1) ≤ A₀ := by
    let q : ℝ → ℝ := if p 0 ∈ K then awayWeight d (p 0) else bulkWeight M0
    have hq : ∀ x, 0 ≤ q x ∧ q x ≤ 1 := by
      intro x
      by_cases h : p 0 ∈ K <;> simp [q,h,awayWeight_bounds,bulkWeight_bounds]
    have hfar : ∀ x, 0 < q x → d ≤ |x-p 0| := by
      intro x hx
      by_cases h : p 0 ∈ K
      · simp only [q,ite_eq_left h,awayWeight,lt_max_iff,lt_irrefl, false_or] at hx
        have ht := (lt_min_iff.mp hx).2
        have hh : 1 ≤ |x-p 0|/d := by linarith
        simpa using (le_div_iff₀ hd).mp hh
      · simp only [q,ite_eq_right h,bulkWeight,lt_max_iff,lt_irrefl,false_or] at hx
        have hxx : |x| ≤ M0 := by
          have hh := (sub_pos.mp hx).le
          have hM2 : 0 < M0^2 := by positivity
          have := (div_le_iff₀ hM2).mp hh
          exact (sq_le_sq₀ (abs_nonneg x) hM0.le).mp (by simpa only [sq_abs,one_mul] using this)
        have hm : M0+d ≤ |p 0| := by
          by_contra! hlt
          exact h ⟨by linarith [(abs_lt.mp hlt).1],by linarith [(abs_lt.mp hlt).2]⟩
        have ha := abs_sub_abs_le_abs_sub (p 0) x
        rw [abs_sub_comm] at ha
        linarith
    have hqmean : b ≤ empiricalMean sample q n w := by
      by_cases h : p 0 ∈ K
      · let m : K := ⟨p 0,h⟩
        let E : C(K,ℝ) →L[ℝ] ℝ := ContinuousMap.evalCLM ℝ m
        have he : E (∫ x, v x ∂ν) = ∫ x, awayWeight d (p 0) x ∂ν :=
          (E.integral_comp_comm hvi).symm
        have hvn : ‖empiricalMean sample v n w - ∫ x, v x ∂ν‖ < e := hw.1.2
        have hv' := (ContinuousMap.norm_coe_le_norm
          (empiricalMean sample v n w - ∫ x, v x ∂ν) m).trans_lt hvn
        have he' : E (empiricalMean sample v n w - ∫ x, v x ∂ν) =
            empiricalMean sample (awayWeight d (p 0)) n w - ∫ x, awayWeight d (p 0) x ∂ν := by
          rw [empiricalMean,map_sub,he,map_smul,map_sum]
          rfl
        have hvE : ‖E (empiricalMean sample v n w - ∫ x, v x ∂ν)‖ < e := hv'
        rw [he',Real.norm_eq_abs] at hvE
        simp only [q,ite_eq_left h]
        linarith [(abs_lt.mp hvE).1,haway (p 0)]
      · simpa [q,h] using hbmean
    let a := Real.log (d^2/2)-2*p 1
    by_cases ha : 0 ≤ a
    · have h := empirical_mono sample n w (weighted_scale_bound p q hd hq hfar)
      rw [empirical_weight] at h
      simpa only [mul_comm a b] using (mul_le_mul_of_nonneg_left hqmean ha).trans h
    · exact (mul_nonpos_of_nonneg_of_nonpos hbpos.le (le_of_not_ge ha)).trans hA₀
  have hloc₀ : b*Real.log (1+(max 0 (|p 0|-M0)*Real.exp (-p 1))^2/2) ≤ A₀ := by
    have h := empirical_mono sample n w (weighted_location_bound p hM0)
    rw [empirical_weight] at h
    have hz := (mul_le_mul_of_nonneg_left hbmean (Real.log_nonneg (by nlinarith [sq_nonneg (max 0 (|p 0|-M0)*Real.exp (-p 1))]))).trans h
    linarith only [hz, mul_comm b (Real.log (1 + (max 0 (|p 0|-M0)*Real.exp (-p 1))^2/2))]
  have hscale : c*(Real.log (d^2/2)-2*p 1) ≤ A := by
    have hh := mul_le_mul_of_nonneg_left hscale₀ ha₀.le
    dsimp [c,A]
    nlinarith only [hh]
  have hloc : c*Real.log (1+(max 0 (|p 0|-M0)*Real.exp (-p 1))^2/2) ≤ A := by
    have hh := mul_le_mul_of_nonneg_left hloc₀ ha₀.le
    dsimp [c,A]
    nlinarith only [hh]
  obtain ⟨hhi,hlo,hm⟩ := Face.StudentT.confinement_from_penalties (show 1/2 < c from hc) hA hcomp' hscale hloc
  have hp0 : |p 0| ≤ M := hm
  have hp1 : |p 1| ≤ H := by
    change lo ≤ p 1 at hlo
    rw [abs_le]
    constructor <;> dsimp [H] <;> linarith [le_abs_self (B-L),neg_abs_le lo,abs_nonneg lo,abs_nonneg (B-L)]
  have hp2 : |p 2| ≤ T := by rw [abs_of_nonneg hp.1.1]; exact hp.1.2
  have hnorm : ‖p‖ ≤ R := by
    apply (Real.le_sqrt (norm_nonneg _) (by positivity : 0 ≤ M^2+H^2+T^2)).mpr
    rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_three]
    have h0 := pow_le_pow_left₀ (abs_nonneg _) hp0 2
    have h1 := pow_le_pow_left₀ (abs_nonneg _) hp1 2
    have h2 := pow_le_pow_left₀ (abs_nonneg _) hp2 2
    simp only [sq_abs] at h0 h1 h2
    nlinarith
  exact hp.2 (by simpa [Metric.mem_closedBall,dist_zero_right] using hnorm)


theorem rootRatio_square_integrable {p q : V} (hq : 0 ≤ q 2) :
    Integrable (fun x ↦ (rootRatio p x q)^2) (law p) := by
  rw [integrable_law_iff]
  apply (density_integrable hq).congr
  filter_upwards [] with x
  rw [rootRatio_sq]
  field_simp [show density p x ≠ 0 from (exp_pos _).ne']

theorem rootRatio_square_mean {p q : V} (hq : 0 ≤ q 2) :
    (∫ x,(rootRatio p x q)^2 ∂law p) = 1 := by
  rw [integral_law]
  simp_rw [rootRatio_sq]
  have he : (fun x ↦ density p x*(density q x/density p x)) = density q := by
    funext x
    field_simp [show density p x ≠ 0 from (exp_pos _).ne']
  rw [he]
  exact density_integral hq

theorem rootRatio_integrable {p q : V} (hp : 0 ≤ p 2) (hq : 0 ≤ q 2) :
    Integrable (fun x ↦ rootRatio p x q) (law p) := by
  letI := law_isProbabilityMeasure hp
  apply ((integrable_const 1).add (rootRatio_square_integrable (p := p) hq)).mono'
    (rootRatio_measurable p q).aestronglyMeasurable
  filter_upwards [] with x
  change ‖rootRatio p x q‖ ≤ 1+(rootRatio p x q)^2
  rw [Real.norm_of_nonneg (rootRatio_pos p q x).le]
  nlinarith [sq_nonneg (rootRatio p x q-1)]

/-- A strict Hellinger comparison over the compactified shape chart. -/
theorem rootRatio_population_strict {p q : V} (hp : 0 ≤ p 2) (hq : 0 ≤ q 2)
    (hne : q ≠ p) : (∫ x,rootRatio p x q ∂law p) < 1 := by
  letI := law_isProbabilityMeasure hp
  let g (x : ℝ) := (rootRatio p x q-1)^2
  have hi : Integrable g (law p) := by
    have h := ((rootRatio_square_integrable (p := p) hq).sub
      ((rootRatio_integrable hp hq).const_mul 2)).add (integrable_const 1)
    apply h.congr
    filter_upwards [] with x
    change rootRatio p x q^2 - 2*rootRatio p x q+1 = (rootRatio p x q-1)^2
    ring
  have he : (∫ x,g x ∂law p) = 2*(1-∫ x,rootRatio p x q ∂law p) := by
    have h : g = fun x ↦ (rootRatio p x q)^2-2*rootRatio p x q+1 := by
      funext x; dsimp [g]; ring
    rw [h,integral_add] <;> try exact integrable_const _
    · rw [integral_sub (rootRatio_square_integrable hq) ((rootRatio_integrable hp hq).const_mul 2),
        integral_const_mul,rootRatio_square_mean hq]
      simp
      ring
    · exact (rootRatio_square_integrable hq).sub ((rootRatio_integrable hp hq).const_mul 2)
  have hpos : 0 < ∫ x,g x ∂law p := by
    by_contra! hz
    have hz' : (∫ x,g x ∂law p) = 0 :=
      le_antisymm hz (integral_nonneg fun x ↦ sq_nonneg _)
    have hae := (integral_eq_zero_iff_of_nonneg (fun x ↦ sq_nonneg _) hi).mp hz'
    have h1 : (fun x ↦ rootRatio p x q) =ᵐ[law p] fun _ ↦ 1 := by
      filter_upwards [hae] with x hx
      change (rootRatio p x q-1)^2 = 0 at hx
      exact sub_eq_zero.mp (mul_self_eq_zero.mp (by simpa only [pow_two] using hx))
    have hac : (volume : Measure ℝ) ≪ law p := fun A hA ↦ (law_null_iff p A).mp hA
    have hc : Continuous (fun x ↦ rootRatio p x q) :=
      (((continuous_logDensity (p := q) hq).sub (continuous_logDensity (p := p) hp)).div_const 2).rexp
    have hEq := (hc.ae_eq_iff_eq (μ := volume) continuous_const).mp (hac.ae_eq h1)
    apply hne
    apply identifiable hq hp
    intro x
    have hh := congrFun hEq x
    change exp ((logDensity x q-logDensity x p)/2) = 1 at hh
    have hh' := exp_injective (hh.trans exp_zero.symm)
    linarith
  rw [he] at hpos
  linarith


theorem compact_density_closed {T : ℝ} (hT : 1 ≤ T) {K : Set V}
    (hK : IsCompact K) (hKD : K ⊆ closedDomain T) :
    ∃ C > (0:ℝ), ∀ x q, q ∈ K → density q x ≤ C*(1+x^2)^(-((T⁻¹+1)/2)) := by
  obtain ⟨B,hB⟩ := logDensity_upper hT
  obtain ⟨R₀,hR₀⟩ := hK.isBounded.exists_norm_le
  let R := |R₀|
  have hR : 0 ≤ R := abs_nonneg _
  let a := (T⁻¹+1)/2
  have ha : 0 < a := by dsimp [a]; positivity [show 0 < T by linarith]
  let J := 1+2*R^2+4*exp (2*R)
  have hJ : 0 < J := by dsimp [J]; positivity
  let C := exp (B+R)*J^a
  refine ⟨C,by dsimp [C]; positivity,?_⟩
  intro x q hq
  have hnorm := (hR₀ q hq).trans (le_abs_self R₀)
  have hq0 : |q 0| ≤ R := (PiLp.norm_apply_le q 0).trans hnorm
  have hq1 : |q 1| ≤ R := (PiLp.norm_apply_le q 1).trans hnorm
  let D := 1+((x-q 0)*exp (-q 1))^2/2
  have hD1 : 1 ≤ D := by dsimp [D]; nlinarith [sq_nonneg ((x-q 0)*exp (-q 1))]
  have hD : 0 < D := zero_lt_one.trans_le hD1
  have he : 1 ≤ exp (2*R)*exp (-q 1)^2 := by
    rw [pow_two,← exp_add,← exp_add,← exp_zero]
    apply exp_le_exp.mpr
    linarith only [(abs_le.mp hq1).2]
  have hscale : (x-q 0)^2 ≤ 2*exp (2*R)*D := by
    have hh := mul_le_mul_of_nonneg_right he (sq_nonneg (x-q 0))
    have hD' : (x-q 0)^2*exp (-q 1)^2 ≤ 2*D := by dsimp [D]; rw [mul_pow]; linarith
    have hp := mul_le_mul_of_nonneg_left hD' (exp_pos (2*R)).le
    nlinarith only [hh,hp]
  have hq02 : (q 0)^2 ≤ R^2 := by
    simpa [sq_abs] using pow_le_pow_left₀ (abs_nonneg (q 0)) hq0 2
  have hx : 1+x^2 ≤ J*D := by
    have hx2 : x^2 ≤ 2*((x-q 0)^2+(q 0)^2) := by nlinarith only [sq_nonneg (x-2*q 0)]
    have h1 := mul_le_mul_of_nonneg_left hD1 (show 0 ≤ 1+2*R^2 by positivity)
    dsimp [J]
    nlinarith only [hx2,hq02,hscale,h1]
  have hpow : D^(-a) ≤ J^a*(1+x^2)^(-a) := by
    have hquot : (1+x^2)/J ≤ D := (div_le_iff₀ hJ).2 (by linarith only [hx])
    refine (rpow_le_rpow_of_nonpos (by positivity) hquot (by linarith)).trans_eq ?_
    rw [div_rpow (by positivity : 0 ≤ 1+x^2) hJ.le,rpow_neg hJ.le,div_eq_mul_inv,inv_inv]
    ring
  have hh := hB x q (hKD hq)
  change logDensity x q ≤ B-q 1-a*log D at hh
  have hden : density q x ≤ exp (B+R)*D^(-a) := by
    rw [density,rpow_def_of_pos hD,← exp_add,exp_le_exp]
    linarith only [hh,(abs_le.mp hq1).1]
  refine hden.trans ?_
  dsimp [C]
  calc
    _ ≤ exp (B+R)*(J^a*(1+x^2)^(-a)) := mul_le_mul_of_nonneg_left hpow (exp_pos _).le
    _ = _ := by ring

theorem compact_excludes_bounded {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p ∈ posDomain)
    (sample : IIDSample P (law p)) {T : ℝ} (hT : 1 ≤ T) {K A : Set V}
    (hK : IsCompact K) (hA : IsCompact A) (hAK : A ⊆ K)
    (hKD : K ⊆ closedDomain T) (hpA : p ∉ A) :
    ∃ δ > (0:ℝ), Excludes P (meanGap sample logDensity p) A δ := by
  letI := law_isProbabilityMeasure hp.le
  obtain ⟨C,hC,hD⟩ := compact_density_closed hT hK hKD
  let a := (T⁻¹+1)/2
  have ha : 1/2 < a := by dsimp [a]; linarith [inv_pos.mpr (show 0 < T by linarith)]
  let g (x : ℝ) := C*(1+x^2)^(-a)
  have hgi : Integrable g := by
    simpa [g,sub_zero,one_mul] using (kernel_integrable_shift (m := 0) (t := 1) ha one_pos).const_mul C
  have hratio : Integrable (fun x ↦ g x / density p x) (law p) := by
    rw [integrable_law_iff]
    apply hgi.congr
    filter_upwards [] with x
    field_simp [show density p x ≠ 0 from (exp_pos _).ne']
  obtain ⟨δ,hδ,hE⟩ := compact_excludes_of_continuous sample hA hAK hpA
    (rootRatio_measurable p p) (rootRatio_integrable hp.le hp.le)
    (fun q _ ↦ rootRatio_measurable p q)
    (fun q hq ↦ rootRatio_integrable hp.le (hKD hq).1)
    (fun x ↦ (((logDensity_continuousOn x T).sub continuousOn_const).div_const 2).rexp.mono hKD)
    (by
      intro q hq
      refine ⟨univ,fun x ↦ 1+g x/density p x,isOpen_univ,mem_univ q,
        (integrable_const 1).add hratio,?_⟩
      filter_upwards [] with x
      intro u hu
      have hh := div_le_div_of_nonneg_right (hD x u hu.1) (show 0 ≤ density p x from (exp_pos _).le)
      rw [← rootRatio_sq] at hh
      nlinarith [sq_nonneg (rootRatio p x u-1)])
    (fun q hq hne ↦ by
      have h := rootRatio_population_strict hp.le (hKD hq).1 hne
      simpa only [rootRatio_truth,integral_const,probReal_univ,one_smul] using h)
  exact ⟨2*δ,by positivity,rootRatio_exclusion_transfer sample hE⟩

theorem excludes_outside_ball {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p ∈ posDomain)
    (sample : IIDSample P (law p)) {T : ℝ} (hT : 1 ≤ T) {r : ℝ} (hr : 0 < r) :
    ∃ δ > (0:ℝ), Excludes P (meanGap sample logDensity p)
      (closedDomain T \ Metric.ball p r) δ := by
  letI := law_isProbabilityMeasure hp.le
  let a := (T⁻¹+1)/2
  have ha : 1/2 < a := by dsimp [a]; linarith [inv_pos.mpr (show 0 < T by linarith)]
  let b := (1+(2*a)⁻¹)/2
  have hb : 0 < b := by dsimp [b]; positivity
  have hb1 : b < 1 := by
    dsimp [b]
    linarith [inv_lt_one_of_one_lt₀ (show 1 < 2*a by linarith)]
  let e := (1-b)/2
  have he : 0 < e := by dsimp [e]; linarith
  have hbe : b+e < 1 := by dsimp [e]; linarith
  have hcoef : 1/2 < a*b := by
    have h : a*b = a/2+1/4 := by dsimp [b]; field_simp [show a ≠ 0 by linarith]; ring
    linarith
  obtain ⟨M,hM,hbulk⟩ := bulkWeight_mean hp hbe
  obtain ⟨d,hd,haway⟩ := awayWeight_mean hp hbe
  obtain ⟨R,hR,hE⟩ := compact_exclusion_bounded sample p (logarithm_integrable_truth hp)
    hT hb he hcoef hM hd hbulk haway
  let K := closedDomain T ∩ Metric.closedBall (0:V) R
  let A := K ∩ {q : V | r ≤ dist q p}
  have hK : IsCompact K := (isCompact_closedBall _ _).inter_left (closedDomain_closed T)
  have hA : IsCompact A := hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have hpA : p ∉ A := by
    intro hh
    have h := hh.2
    change r ≤ dist p p at h
    simp at h
    linarith
  obtain ⟨δ,hδ,hsep⟩ := compact_excludes_bounded hp sample hT hK hA inter_subset_left inter_subset_left hpA
  refine ⟨min 1 δ,lt_min one_pos hδ,(hE.union hsep).mono ?_ le_rfl⟩
  intro q hq
  by_cases h : q ∈ Metric.closedBall (0:V) R
  · exact Or.inr ⟨⟨hq.1,h⟩,show r ≤ dist q p from le_of_not_gt hq.2⟩
  · exact Or.inl ⟨hq.1,h⟩

noncomputable def spike (t : ℝ) : ℝ := max 0 (-log t)

private theorem measurable_spike : Measurable spike := by
  unfold spike
  fun_prop

private theorem integrable_spike : Integrable spike volume := by
  have hi : IntegrableOn (fun t : ℝ ↦ log t) (Icc (-1) 1) volume :=
    (intervalIntegrable_iff_integrableOn_Icc_of_le (by norm_num)).mp
      intervalIntegral.intervalIntegrable_log'
  have h : IntegrableOn spike (Icc (-1) 1) volume := by
    refine hi.norm.mono' measurable_spike.aestronglyMeasurable (ae_of_all _ fun t ↦ ?_)
    rw [Real.norm_eq_abs, Real.norm_eq_abs, abs_of_nonneg (le_max_left _ _)]
    exact max_le (abs_nonneg _) (neg_le_abs _)
  apply (integrable_indicator_iff measurableSet_Icc).mpr h |>.congr
  refine ae_of_all _ fun t ↦ ?_
  by_cases ht : t ∈ Icc (-1 : ℝ) 1
  · exact indicator_of_mem ht _
  rw [indicator_of_notMem ht]
  have ht' : 1 ≤ |t| := by
    by_contra! hh
    exact ht ⟨(abs_lt.mp hh).1.le, (abs_lt.mp hh).2.le⟩
  unfold spike
  rw [← Real.log_abs]
  exact (max_eq_left (neg_nonpos.mpr (Real.log_nonneg ht'))).symm


theorem spike_integrable_law {p : V} (hp : p ∈ posDomain) (m : ℝ) :
    Integrable (fun x ↦ spike (x-m)) (law p) := by
  obtain ⟨a,ha,C,hC,hD⟩ := compact_density_envelope (K := {p}) isCompact_singleton (singleton_subset_iff.mpr hp)
  have hbound (x : ℝ) : density p x ≤ C := by
    refine (hD x p (mem_singleton _)).trans ?_
    have hh : (1+x^2)^(-a) ≤ 1 := rpow_le_one_of_one_le_of_nonpos (by linarith [sq_nonneg x]) (by linarith)
    exact mul_le_of_le_one_right hC.le hh
  rw [integrable_law_iff]
  apply ((integrable_spike.comp_sub_right m).const_mul C).mono'
    ((measurable_density p).mul (measurable_spike.comp (measurable_id.sub_const m))).aestronglyMeasurable
  filter_upwards [] with x
  change ‖density p x*spike (x-m)‖ ≤ C*spike (x-m)
  have hn : 0 ≤ spike (x-m) := le_max_left _ _
  rw [Real.norm_of_nonneg (mul_nonneg (show 0 ≤ density p x from (exp_pos _).le) hn)]
  exact mul_le_mul_of_nonneg_right (hbound x) hn

theorem logDensity_eq_tdist (x : ℝ) {q : V} (ht : 0 < q 2) :
    exp (logDensity x q) = UnivariateML.TDist.density (q 0) ((q 2)⁻¹) (exp (q 1)) x := by
  have h := finLogLikelihood_eq_tdist (n := 1) (fun _ ↦ x) ht
  simp only [finLogLikelihood,Fin.sum_univ_one,UnivariateML.TDist.logLik] at h
  rw [h]
  rfl

theorem small_df_upper {q : V} (ht : 1 ≤ q 2) {x : ℝ} (hx : x ≠ q 0) :
    logDensity x q ≤ UnivariateML.TDist.logNormalizer ((q 2)⁻¹) + spike (x-q 0) := by
  have ht' : 0 < q 2 := zero_lt_one.trans_le ht
  have hh := UnivariateML.StudentFaces.density_residual_bound (q 0) x (inv_pos.mpr ht') (exp_pos (q 1)) hx
  rw [← logDensity_eq_tdist x ht',exp_le_exp] at hh
  have hl : log ((q 2)⁻¹) ≤ 0 := log_nonpos (inv_nonneg.mpr ht'.le) (inv_le_one_of_one_le₀ ht)
  have hsp : -log |x-q 0| ≤ spike (x-q 0) := by
    rw [log_abs]
    exact le_max_right _ _
  linarith only [hh,hl,hsp]

theorem small_df_exclusion {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p ∈ posDomain)
    (sample : IIDSample P (law p)) :
    ∃ T ≥ (1:ℝ), ∃ δ > (0:ℝ), Excludes P (meanGap sample logDensity p)
      {q | q 0 = p 0 ∧ T < q 2} δ := by
  letI := law_isProbabilityMeasure hp.le
  let B := (∫ x, logDensity x p ∂law p) - (∫ x, spike (x-p 0) ∂law p) - 1
  have hf : Tendsto (fun t : ℝ ↦ UnivariateML.TDist.logNormalizer t⁻¹) atTop atBot := by
    apply UnivariateML.StudentFaces.normalizer_small_df.comp
    rw [tendsto_nhdsWithin_iff]
    exact ⟨tendsto_inv_atTop_zero, (eventually_gt_atTop (0:ℝ)).mono (fun t ht ↦ inv_pos.mpr ht)⟩
  obtain ⟨T₀,hT₀⟩ := eventually_atTop.mp (hf.eventually (Iio_mem_atBot B))
  let T := max 1 T₀
  refine ⟨T,le_max_left _ _,?_⟩
  have hsp := spike_integrable_law hp (p 0)
  let g (x : ℝ) := B+spike (x-p 0)
  have hgi : Integrable g (law p) := (integrable_const _).add hsp
  have hgm : Measurable g := measurable_const.add (measurable_spike.comp (measurable_id.sub_const _))
  have hgap : (∫ x, g x ∂law p) < ∫ x, logDensity x p ∂law p := by
    unfold g
    rw [integral_add (integrable_const _) hsp,integral_const]
    simp [B] <;> linarith
  apply excludes_of_envelope sample (measurable_logDensity p) (logarithm_integrable_truth hp) hgm hgi _ hgap
  letI := law_noAtoms p
  have hne : ∀ᵐ x ∂law p, x ≠ p 0 := by
    rw [ae_iff]
    simp
  filter_upwards [hne] with x hx q hq
  have hT1 : 1 ≤ q 2 := (le_max_left 1 T₀).trans hq.2.le
  have hh := small_df_upper hT1 (x := x) (by rwa [hq.1])
  rw [hq.1] at hh
  have hB := hT₀ (q 2) ((le_max_right 1 T₀).trans hq.2.le)
  change UnivariateML.TDist.logNormalizer ((q 2)⁻¹) < B at hB
  exact hh.trans (add_le_add_left hB.le _)

/-- Full shape escape exclusion for a slice with the location held.
There is no lower df restriction in this theorem. -/
theorem excludes_fixed_location {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p ∈ posDomain)
    (sample : IIDSample P (law p)) {r : ℝ} (hr : 0 < r) :
    ∃ δ > (0:ℝ), Excludes P (meanGap sample logDensity p)
      ({q | 0 < q 2 ∧ q 0 = p 0} \ Metric.ball p r) δ := by
  obtain ⟨T,hT,δ,hδ,hE⟩ := small_df_exclusion hp sample
  obtain ⟨ε,hε,hB⟩ := excludes_outside_ball hp sample hT hr
  refine ⟨min δ ε,lt_min hδ hε,(hE.union hB).mono ?_ le_rfl⟩
  intro q hq
  by_cases h : q 2 ≤ T
  · exact Or.inr ⟨⟨hq.1.1.le,h⟩,hq.2⟩
  · exact Or.inl ⟨hq.1.2,lt_of_not_ge h⟩

end Asymptotics.StudentSmallDf
