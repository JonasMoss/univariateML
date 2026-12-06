module

public import Asymptotics.Families.SkewNormalInterior
import all Asymptotics.Singular.SkewNormalConsistency
import Mathlib.MeasureTheory.Integral.Bochner.Basic

set_option linter.style.header false

/-! # Uniform all-free skew-normal confinement at arbitrary finite truth -/
@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
open Real

namespace Asymptotics.SkewNormalInterior

open Singular.SkewNormal (directDomain density density_pos density_integral directDomain_open
  directLogDensity directLogDensity_formula directLogDensity_upper directLogDensity_measurable
  directLogDensity_continuousOn logConstant millsRatio millsRatio_hasDerivAt
  millsRatio_linear_bound logCDF_abs_bound)
open UnivariateML.SkewLSGaussian (φ Φ phi_formula phi_pos cdf_pos cdf_zero
  cdf_lt_one cdf_strictMono cdf_continuous cdf_hasDerivAt cdf_atBot cdf_atTop mills)

theorem memLp_id {p : V} (hp : p ∈ directDomain) : MemLp (fun x : ℝ ↦ x) 2 (law p) := by
  apply (memLp_two_iff_integrable_sq measurable_id.aestronglyMeasurable).2
  apply (power_integrable hp 1).mono' (continuous_id.pow 2).aestronglyMeasurable
  filter_upwards [] with x
  change ‖x^2‖ ≤ 1+x^(2*1)
  rw [Real.norm_of_nonneg (sq_nonneg x)]
  norm_num

theorem log_integrable {p q : V} (hp : p ∈ directDomain) (hq : q ∈ directDomain) :
    Integrable (fun x ↦ directLogDensity x q) (law p) := by
  letI := probability hp
  obtain ⟨C,hC,hlog⟩ := logCDF_abs_bound
  let z (x : ℝ) := (x-q 0)/q 1
  let u (x : ℝ) := q 2*z x
  have hz : MemLp z 2 (law p) := by
    simpa only [z,div_eq_mul_inv,Pi.sub_apply,id_eq] using
      ((memLp_id hp).sub (memLp_const (q 0))).mul_const (q 1)⁻¹
  have hu : MemLp u 2 (law p) := by convert hz.const_smul (q 2) using 1
  have hz2 := (memLp_two_iff_integrable_sq hz.aestronglyMeasurable).mp hz
  have hu' : MemLp (fun x ↦ 1+|u x|) 2 (law p) := (memLp_const (1:ℝ)).add hu.norm
  have hu2 := (memLp_two_iff_integrable_sq hu'.aestronglyMeasurable).mp hu'
  have hI : Integrable (fun x ↦ |logConstant-log (q 1)| + z x^2/2 + C*(1+|u x|)^2) (law p) :=
    ((integrable_const _).add (hz2.div_const 2)).add (hu2.const_mul C)
  refine hI.mono' (directLogDensity_measurable q).aestronglyMeasurable (ae_of_all _ fun x ↦ ?_)
  rw [Real.norm_eq_abs,directLogDensity_formula x hq]
  change |logConstant-log (q 1)-z x^2/2+log (Φ (u x))| ≤ _
  calc
    _ ≤ (|logConstant-log (q 1)|+|z x^2/2|)+|log (Φ (u x))| :=
      (abs_add_le _ _).trans (add_le_add (abs_sub _ _) le_rfl)
    _ ≤ _ := by
      rw [abs_of_nonneg (by positivity : 0 ≤ z x^2/2)]
      exact add_le_add le_rfl (hlog _)

theorem variance_positive {p : V} (hp : p ∈ directDomain) :
    0 < Var[fun x : ℝ ↦ x;law p] := by
  letI := probability hp
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hz
  have hae := ae_eq_integral_of_variance_eq_zero (memLp_id hp) hz
  have hac : (volume : Measure ℝ) ≪ law p := fun A hA ↦ (law_null_iff hp A).mp hA
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae) continuous_id continuous_const
  have h0 := congrFun he 0
  have h1 := congrFun he 1
  change (0:ℝ) = _ at h0
  change (1:ℝ) = _ at h1
  linarith

theorem tail_mass_positive {p : V} (hp : p ∈ directDomain) (a : ℝ) :
    0 < (law p).real (Iio a) ∧ 0 < (law p).real (Ioi a) := by
  letI := probability hp
  constructor
  · apply ENNReal.toReal_pos (fun h ↦ ?_) (measure_ne_top _ _)
    exact (isOpen_Iio.measure_pos volume ⟨a-1,by simp⟩).ne' ((law_null_iff hp _).mp h)
  · apply ENNReal.toReal_pos (fun h ↦ ?_) (measure_ne_top _ _)
    exact (isOpen_Ioi.measure_pos volume ⟨a+1,by simp⟩).ne' ((law_null_iff hp _).mp h)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem empirical_formula {p : V} (sample : IIDSample P (law p)) {n : ℕ} (hn : 0 < n)
    (w : Ω) {q : V} (hq : q ∈ directDomain) :
    let M := empiricalMean sample id n w
    let Q := empiricalMean sample (fun x : ℝ ↦ x^2) n w
    empiricalMean sample (fun x ↦ directLogDensity x q) n w =
      logConstant-log (q 1)-(Q-M^2+(M-q 0)^2)/(2*(q 1)^2) +
        empiricalMean sample (fun x ↦ log (Φ (q 2*((x-q 0)/q 1)))) n w := by
  let M := empiricalMean sample id n w
  let Q := empiricalMean sample (fun x : ℝ ↦ x^2) n w
  have hs : 0 < q 1 := hq
  let f (x : ℝ) := log (Φ (q 2*((x-q 0)/q 1)))
  have he (x : ℝ) : directLogDensity x q =
      (logConstant-log (q 1)-(q 0)^2/(2*(q 1)^2)) + (-(1/(2*(q 1)^2))*x^2 + (q 0/(q 1)^2*x + f x)) := by
    rw [directLogDensity_formula x hq]
    dsimp [f]
    field_simp [hs.ne']
    ring
  have hn' : (n:ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  simp only [he,empiricalMean,Finset.sum_add_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,smul_eq_mul]
  simp only [← Finset.mul_sum,id_eq]
  simp only [f]
  field_simp [hn',hs.ne']
  ring

/-- The deterministic nuisance confinement proof works with any
positive lower empirical variance, not just normal truth. -/
theorem nuisance_bounds {q : V} (hq : q ∈ directDomain)
    {M Q C v L : ℝ} (hv : 0 < v) (hvar : v ≤ Q-M^2) (hM : |M| ≤ L)
    (hcomp : log (q 1)+(Q-M^2+(M-q 0)^2)/(2*(q 1)^2) ≤ C) :
    let a := (4/v+|C|+2)⁻¹
    let A := exp C
    let R := L+1+2*A^2*(C-log a)
    a ≤ q 1 ∧ q 1 ≤ A ∧ |q 0| ≤ R := by
  let a := (4/v+|C|+2)⁻¹
  let A := exp C
  let R := L+1+2*A^2*(C-log a)
  have hω : 0 < q 1 := hq
  have hqnon : 0 ≤ (Q-M^2+(M-q 0)^2)/(2*(q 1)^2) := by positivity [show 0 ≤ Q-M^2 by linarith]
  have hhi : q 1 ≤ A := by
    rw [← exp_log hω]
    exact exp_le_exp.mpr (by linarith)
  have ha : 0 < a := by dsimp [a]; positivity
  have hlo : a ≤ q 1 := by
    by_contra! hh
    have hi := (inv_lt_inv₀ ha hω).2 hh
    have hu : 4/v+|C|+2 < (q 1)⁻¹ := by simpa [a] using hi
    have hvu : 4 ≤ v*(q 1)⁻¹ := by
      have h : 4/v ≤ (q 1)⁻¹ := by linarith [abs_nonneg C]
      exact (div_le_iff₀ hv).mp h |>.trans_eq (mul_comm _ _)
    have hq1 : v/(2*(q 1)^2) ≤ (Q-M^2+(M-q 0)^2)/(2*(q 1)^2) :=
      div_le_div_of_nonneg_right (by linarith [sq_nonneg (M-q 0)]) (by positivity)
    have hlog := log_le_sub_one_of_pos (inv_pos.mpr hω)
    rw [log_inv] at hlog
    have hq2 : v/(2*(q 1)^2) = v*((q 1)⁻¹)^2/2 := by ring
    rw [hq2] at hq1
    have hm := mul_le_mul_of_nonneg_right hvu (inv_pos.mpr hω).le
    nlinarith only [hq1,hlog,hcomp,hu,hm,le_abs_self C,show 0 ≤ 4/v by positivity]
  have hgap : 0 ≤ C-log a := by linarith [log_le_log ha hlo]
  have hsq : (M-q 0)^2 ≤ 2*A^2*(C-log a) := by
    have hh : (M-q 0)^2/(2*(q 1)^2) ≤ C-log a := by
      have h := div_le_div_of_nonneg_right (show (M-q 0)^2 ≤ Q-M^2+(M-q 0)^2 by linarith) (by positivity : 0 ≤ 2*(q 1)^2)
      linarith [log_le_log ha hlo]
    have h := (div_le_iff₀ (by positivity : 0 < 2*(q 1)^2)).mp hh
    have hscale := pow_le_pow_left₀ hω.le hhi 2
    have hb := mul_le_mul_of_nonneg_left hscale hgap
    nlinarith only [h,hb]
  have htriangle := abs_sub M (M-q 0)
  rw [show M-(M-q 0) = q 0 by ring] at htriangle
  have habs : |M-q 0| ≤ 1+(M-q 0)^2 := by nlinarith [sq_nonneg (|M-q 0|-1/2),sq_abs (M-q 0)]
  exact ⟨hlo,hhi,by dsimp [R]; linarith⟩


noncomputable def leftTail (R x : ℝ) : ℝ := (Iio (-R-1)).indicator (fun _ ↦ 1) x
noncomputable def rightTail (R x : ℝ) : ℝ := (Ioi (R+1)).indicator (fun _ ↦ 1) x

theorem shape_cutoff {a A c : ℝ} (hA : 0 < A) (hc : 0 < c) (C : ℝ) :
    ∃ T > (0:ℝ), ∀ t > T, c*log (Φ (-t/A)) < log a-C := by
  let D := (log a-C)/c
  have hlim : Tendsto (fun t : ℝ ↦ Φ (-t/A)) atTop (𝓝 0) := by
    have ht : Tendsto (fun t : ℝ ↦ t/A) atTop atTop := tendsto_id.atTop_div_const hA
    have hb : Tendsto (fun t : ℝ ↦ -(t/A)) atTop atBot := tendsto_neg_atTop_atBot.comp ht
    exact cdf_atBot.comp (by simpa only [neg_div] using hb)
  obtain ⟨r,hr⟩ := eventually_atTop.mp (hlim.eventually (Iio_mem_nhds (exp_pos D)))
  refine ⟨max 1 r,zero_lt_one.trans_le (le_max_left _ _),?_⟩
  intro t ht
  have hφ := hr t (ht.le.trans' (le_max_right _ _))
  have hlog : log (Φ (-t/A)) < D := by rw [← log_exp D]; exact log_lt_log (cdf_pos _) hφ
  have hh := mul_lt_mul_of_pos_left hlog hc
  dsimp [D] at hh
  rwa [mul_div_cancel₀ _ hc.ne'] at hh

theorem shape_bound {p q : V} (hp : p ∈ directDomain) (hq : q ∈ directDomain)
    (sample : IIDSample P (law p)) {n : ℕ} (hn : 0 < n) (w : Ω)
    {a A R c T C : ℝ} (hA : 0 < A) (ha : 0 < a) (hc : 0 < c)
    (hlo : a ≤ q 1) (hhi : q 1 ≤ A) (hR : |q 0| ≤ R)
    (hleft : c ≤ empiricalMean sample (leftTail R) n w)
    (hright : c ≤ empiricalMean sample (rightTail R) n w)
    (hcomp : logConstant-C ≤ empiricalMean sample (fun x ↦ directLogDensity x q) n w)
    (hvar : 0 ≤ empiricalMean sample (fun x : ℝ ↦ x^2) n w - (empiricalMean sample id n w)^2)
    (hcut : ∀ t > T, c*log (Φ (-t/A)) < log a-C) :
    |q 2| ≤ T := by
  let f (x : ℝ) := log (Φ (q 2*((x-q 0)/q 1)))
  let b := log (Φ (-|q 2|/A))
  have hb : b ≤ 0 := log_nonpos (cdf_pos _).le (cdf_lt_one _).le
  have hω : 0 < q 1 := hq
  have hpoint (x : ℝ) : f x ≤ b * (if 0 ≤ q 2 then leftTail R x else rightTail R x) := by
    by_cases hsign : 0 ≤ q 2
    · rw [ite_eq_left hsign]
      by_cases hx : x ∈ Iio (-R-1)
      · have hx' : x < -R-1 := hx
        have hξ : -R ≤ q 0 := (abs_le.mp hR).1
        have hz : (x-q 0)/q 1 ≤ -1/A := by
          apply (div_le_iff₀ hω).mpr
          have h' : q 1/A ≤ 1 := (div_le_iff₀ hA).mpr (by simpa using hhi)
          rw [neg_div]
          linarith [show -(1/A)*q 1 = -(q 1/A) by ring]
        have hu : q 2*((x-q 0)/q 1) ≤ -|q 2|/A := by
          rw [abs_of_nonneg hsign]
          have h := mul_le_mul_of_nonneg_left hz hsign
          convert h using 1 <;> ring
        simp only [leftTail,indicator_of_mem hx,mul_one]
        exact log_le_log (cdf_pos _) (cdf_strictMono.monotone hu)
      · simp only [leftTail,indicator_of_notMem hx,mul_zero]
        exact log_nonpos (cdf_pos _).le (cdf_lt_one _).le
    · rw [ite_eq_right hsign]
      have hsign' : q 2 ≤ 0 := le_of_lt (lt_of_not_ge hsign)
      by_cases hx : x ∈ Ioi (R+1)
      · have hx' : R+1 < x := hx
        have hξ : q 0 ≤ R := (abs_le.mp hR).2
        have hz : 1/A ≤ (x-q 0)/q 1 := by
          apply (le_div_iff₀ hω).mpr
          have h' : q 1/A ≤ 1 := (div_le_iff₀ hA).mpr (by simpa using hhi)
          linarith [show (1/A)*q 1 = q 1/A by ring]
        have hu : q 2*((x-q 0)/q 1) ≤ -|q 2|/A := by
          rw [abs_of_nonpos hsign',neg_neg]
          have h := mul_le_mul_of_nonpos_left hz hsign'
          convert h using 1 <;> ring
        simp only [rightTail,indicator_of_mem hx,mul_one]
        exact log_le_log (cdf_pos _) (cdf_strictMono.monotone hu)
      · simp only [rightTail,indicator_of_notMem hx,mul_zero]
        exact log_nonpos (cdf_pos _).le (cdf_lt_one _).le
  have havg : empiricalMean sample f n w ≤ c*b := by
    have h : empiricalMean sample f n w ≤ empiricalMean sample
        (fun x ↦ b*(if 0 ≤ q 2 then leftTail R x else rightTail R x)) n w :=
      mul_le_mul_of_nonneg_left (Finset.sum_le_sum fun i _ ↦ hpoint _) (by positivity)
    have he : empiricalMean sample (fun x ↦ b*(if 0 ≤ q 2 then leftTail R x else rightTail R x)) n w =
        b*empiricalMean sample (fun x ↦ if 0 ≤ q 2 then leftTail R x else rightTail R x) n w := by
      simp [empiricalMean,smul_eq_mul,← Finset.mul_sum]; ring
    rw [he] at h
    by_cases hsign : 0 ≤ q 2
    · simp only [hsign,ite_true] at h
      exact h.trans (by rw [mul_comm c b]; exact mul_le_mul_of_nonpos_left hleft hb)
    · simp only [hsign,ite_false] at h
      exact h.trans (by rw [mul_comm c b]; exact mul_le_mul_of_nonpos_left hright hb)
  let M := empiricalMean sample id n w
  let Q := empiricalMean sample (fun x : ℝ ↦ x^2) n w
  have hn' : 0 ≤ (Q-M^2+(M-q 0)^2)/(2*(q 1)^2) := by
    apply div_nonneg (by linarith [sq_nonneg (M-q 0)]) (by positivity)
  rw [empirical_formula sample hn w hq] at hcomp
  change logConstant-C ≤ logConstant-log (q 1)-(Q-M^2+(M-q 0)^2)/(2*(q 1)^2)+empiricalMean sample f n w at hcomp
  have hl := log_le_log ha hlo
  by_contra! hbad
  have h := hcut (|q 2|) hbad
  change c*b < log a-C at h
  linarith


theorem confines_at_truth {p : V} (hp : p ∈ directDomain)
    (sample : IIDSample P (law p)) :
    ∃ K : Set V, IsCompact K ∧ K ⊆ directDomain ∧
      Excludes P (meanGap sample directLogDensity p) (directDomain \ K) 1 := by
  letI := probability hp
  let μ := ∫ x : ℝ, x ∂law p
  let v := Var[fun x : ℝ ↦ x;law p]/2
  have hv : 0 < v := half_pos (variance_positive hp)
  let L := |μ|+1
  let B := (∫ x, directLogDensity x p ∂law p)-2
  let C := logConstant-B
  let a := (4/v+|C|+2)⁻¹
  let A := exp C
  let R := L+1+2*A^2*(C-log a)
  have hA : 0 < A := exp_pos _
  have ha : 0 < a := by dsimp [a]; positivity
  let l := ∫ x, leftTail R x ∂law p
  let r := ∫ x, rightTail R x ∂law p
  have hlm : Measurable (leftTail R) := measurable_const.indicator measurableSet_Iio
  have hrm : Measurable (rightTail R) := measurable_const.indicator measurableSet_Ioi
  have hli : Integrable (leftTail R) (law p) := (integrable_const _).indicator measurableSet_Iio
  have hri : Integrable (rightTail R) (law p) := (integrable_const _).indicator measurableSet_Ioi
  have hl : 0 < l := by
    unfold l leftTail
    rw [integral_indicator measurableSet_Iio,integral_const]
    simp only [smul_eq_mul,mul_one,Measure.real,Measure.restrict_apply_univ]
    exact (tail_mass_positive hp (-R-1)).1
  have hr : 0 < r := by
    unfold r rightTail
    rw [integral_indicator measurableSet_Ioi,integral_const]
    simp only [smul_eq_mul,mul_one,Measure.real,Measure.restrict_apply_univ]
    exact (tail_mass_positive hp (R+1)).2
  let c := min l r/2
  have hc : 0 < c := half_pos (lt_min hl hr)
  obtain ⟨T,hT,hcut⟩ := shape_cutoff (a := a) hA hc C
  let K := {q : V | a ≤ q 1 ∧ q 1 ≤ A ∧ |q 0| ≤ R ∧ |q 2| ≤ T}
  have hKD : K ⊆ directDomain := fun q hq ↦ ha.trans_le hq.1
  have hK : IsCompact K := by
    have hclosed : IsClosed K := by
      exact (isClosed_le continuous_const (PiLp.continuous_apply 2 _ 1)).inter
        ((isClosed_le (PiLp.continuous_apply 2 _ 1) continuous_const).inter
        ((isClosed_le (PiLp.continuous_apply 2 _ 0).abs continuous_const).inter
        (isClosed_le (PiLp.continuous_apply 2 _ 2).abs continuous_const)))
    apply (isCompact_closedBall (0:V) (sqrt (R^2+A^2+T^2))).of_isClosed_subset hclosed
    intro q hq
    rw [Metric.mem_closedBall,dist_zero_right]
    apply (le_sqrt (norm_nonneg _) (by positivity)).mpr
    rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_three]
    have h0 := pow_le_pow_left₀ (abs_nonneg _) hq.2.2.1 2
    have h1 := pow_le_pow_left₀ (show 0 ≤ q 1 from (hKD hq).le) hq.2.1 2
    have h2 := pow_le_pow_left₀ (abs_nonneg _) hq.2.2.2 2
    simp only [sq_abs] at h0 h2
    linarith
  let M (n : ℕ) (w : Ω) := empiricalMean sample id n w
  let Q (n : ℕ) (w : Ω) := empiricalMean sample (fun x : ℝ ↦ x^2) n w
  let G (n : ℕ) : Set Ω := {w | 0<n} ∩ {w | |M n w| ≤ L} ∩
    {w | v ≤ Q n w-(M n w)^2} ∩ {w | B+1 ≤ empiricalMean sample (fun x ↦ directLogDensity x p) n w} ∩
    {w | c ≤ empiricalMean sample (leftTail R) n w} ∩ {w | c ≤ empiricalMean sample (rightTail R) n w}
  have mm {f : ℝ → ℝ} (hf : Measurable f) (n : ℕ) : AEMeasurable (empiricalMean sample f n) P :=
    (Finset.aemeasurable_fun_sum _ fun i _ ↦ hf.comp_aemeasurable (sample.law i).aemeasurable).const_smul (n:ℝ)⁻¹
  have hmG (n : ℕ) : NullMeasurableSet (G n) P := by
    have h₀ : MeasurableSet {w : Ω | 0<n} := by by_cases hn : 0<n <;> simp [hn]
    exact ((((h₀.nullMeasurableSet.inter
      (nullMeasurableSet_le (continuous_abs.measurable.comp_aemeasurable (mm measurable_id n)) aemeasurable_const)).inter
      (nullMeasurableSet_le aemeasurable_const ((mm (measurable_id.pow_const 2) n).sub ((mm measurable_id n).pow_const 2)))).inter
      (nullMeasurableSet_le aemeasurable_const (mm (directLogDensity_measurable p) n))).inter
      (nullMeasurableSet_le aemeasurable_const (mm hlm n))).inter
      (nullMeasurableSet_le aemeasurable_const (mm hrm n))
  have hev : ∀ᵐ w ∂P, ∀ᶠ n in atTop, w ∈ G n := by
    have hi := memLp_id hp
    have hi2 := (memLp_two_iff_integrable_sq hi.aestronglyMeasurable).mp hi
    filter_upwards [sample.empiricalMean_tendsto_ae measurable_id (hi.integrable (by norm_num)),
      sample.empiricalMean_tendsto_ae (measurable_id.pow_const 2) hi2,
      sample.empiricalMean_tendsto_ae (directLogDensity_measurable p) (log_integrable hp hp),
      sample.empiricalMean_tendsto_ae hlm hli,sample.empiricalMean_tendsto_ae hrm hri]
      with w hM hQ hB hleft hright
    have hvlim := hQ.sub (hM.pow 2)
    have hv' : v < (∫ x, x^2 ∂law p) - μ^2 := by
      have h := variance_eq_sub hi
      change Var[fun x : ℝ ↦ x;law p] = _ at h
      simp only [Pi.pow_apply] at h
      dsimp [v,μ]
      linarith [variance_positive hp]
    have hL : |μ| < L := by dsimp [L]; linarith
    have hB' : B+1 < ∫ x, directLogDensity x p ∂law p := by dsimp [B]; linarith
    have hcl : c < l := by dsimp [c]; linarith [min_le_left l r]
    have hcr : c < r := by dsimp [c]; linarith [min_le_right l r]
    filter_upwards [eventually_gt_atTop (0:ℕ),hM.abs.eventually_lt_const hL,
      hvlim.eventually_const_lt hv',hB.eventually_const_lt hB',
      hleft.eventually_const_lt hcl,hright.eventually_const_lt hcr] with n hn hmn hvn hbn hln hrn
    exact ⟨⟨⟨⟨⟨hn,hmn.le⟩,hvn.le⟩,hbn.le⟩,hln.le⟩,hrn.le⟩
  refine ⟨K,hK,hKD,G,nullEvent_failure hmG hev,?_⟩
  intro n w hw q hq
  by_contra! hcomp
  obtain ⟨⟨⟨⟨⟨hn,hM⟩,hvar⟩,hB⟩,hleft⟩,hright⟩ := hw
  have hqcomp : B ≤ empiricalMean sample (fun x ↦ directLogDensity x q) n w := by
    change B+1 ≤ empiricalMean sample (fun x ↦ directLogDensity x p) n w at hB
    unfold meanGap at hcomp
    linarith
  have hlog : empiricalMean sample (fun x ↦ log (Φ (q 2*((x-q 0)/q 1)))) n w ≤ 0 := by
    exact mul_nonpos_of_nonneg_of_nonpos (by positivity : 0 ≤ (n:ℝ)⁻¹)
      (Finset.sum_nonpos fun i _ ↦ log_nonpos (cdf_pos _).le (cdf_lt_one _).le)
  have hcomp' : log (q 1)+(Q n w-(M n w)^2+(M n w-q 0)^2)/(2*(q 1)^2) ≤ C := by
    have h := hqcomp
    rw [empirical_formula sample hn w hq.1] at h
    change B ≤ logConstant-log (q 1)-(Q n w-(M n w)^2+(M n w-q 0)^2)/(2*(q 1)^2)+_ at h
    dsimp [C]
    linarith
  obtain ⟨hlo,hhi,hR⟩ := nuisance_bounds hq.1 hv hvar hM hcomp'
  have hshape := shape_bound hp hq.1 sample hn w hA ha hc hlo hhi hR hleft hright
    (by dsimp [C]; linarith [hqcomp]) (hv.le.trans hvar) hcut
  exact hq.2 ⟨hlo,hhi,hR,hshape⟩

theorem population_strict {p q : V} (hp : p ∈ directDomain)
    (hq : q ∈ directDomain) (hne : q ≠ p) :
    (∫ x, directLogDensity x q ∂law p) < ∫ x, directLogDensity x p ∂law p := by
  letI := probability hp
  let f (x : ℝ) := directLogDensity x q-directLogDensity x p
  let g (x : ℝ) := exp (f x)-1-f x
  have hr : Integrable (fun x ↦ exp (f x)) (law p) := by
    rw [integrable_law_iff hp]
    apply (density_integrable hq).congr
    filter_upwards [] with x
    have he : exp (f x) = density x q/density x p := by
      unfold f directLogDensity
      rw [exp_sub,exp_log (density_pos x hq),exp_log (density_pos x hp)]
    rw [he]
    field_simp [(density_pos x hp).ne']
  have hr1 : (∫ x, exp (f x) ∂law p) = 1 := by
    rw [integral_law hp]
    have he : (fun x ↦ density x p*exp (f x)) = fun x ↦ density x q := by
      funext x
      unfold f directLogDensity
      rw [exp_sub,exp_log (density_pos x hq),exp_log (density_pos x hp)]
      field_simp [(density_pos x hp).ne']
    rw [he]
    exact density_integral hq
  have hf : Integrable f (law p) := (log_integrable hp hq).sub
    (log_integrable hp hp)
  have hg : Integrable g (law p) := (hr.sub (integrable_const 1)).sub hf
  have hpos (x : ℝ) : 0 ≤ g x := by dsimp [g]; linarith [add_one_le_exp (f x)]
  have hstrict : 0 < ∫ x, g x ∂law p := by
    by_contra! h0
    have hz : (∫ x, g x ∂law p) = 0 := le_antisymm h0 (integral_nonneg hpos)
    have hAE := (integral_eq_zero_iff_of_nonneg hpos hg).mp hz
    have hf0 : f =ᵐ[law p] 0 := by
      filter_upwards [hAE] with x hx
      change f x = 0
      by_contra hn
      have hh := add_one_lt_exp hn
      change g x = 0 at hx
      dsimp [g] at hx
      linarith
    have hac : (volume : Measure ℝ) ≪ law p := fun A hA ↦ (law_null_iff hp A).mp hA
    have hfcont : Continuous f := (((density_continuous q).log (fun x ↦ (density_pos x hq).ne'))).sub (((density_continuous p).log (fun x ↦ (density_pos x hp).ne')))
    have heq := (hfcont.ae_eq_iff_eq (μ := volume) continuous_zero).mp (hac.ae_eq hf0)
    apply hne
    apply identifiable hq hp
    intro x
    have hh := congrFun heq x
    change directLogDensity x q-directLogDensity x p = 0 at hh
    linarith
  have he : (∫ x,g x ∂law p) =
      (∫ x,exp (f x) ∂law p)-1-(∫ x,f x ∂law p) := by
    have h₁ := integral_sub (hr.sub (integrable_const (1:ℝ))) hf
    have h₂ := integral_sub hr (integrable_const (1:ℝ))
    simp only [Pi.sub_apply] at h₁
    unfold g
    rw [h₁,h₂]
    simp
  rw [he,hr1,show (∫ x,f x ∂law p) =
    (∫ x,directLogDensity x q ∂law p)-(∫ x,directLogDensity x p ∂law p) from
      integral_sub (log_integrable hp hq) (log_integrable hp hp)] at hstrict
  linarith


theorem excludes_outside_ball {p : V} (hp : p ∈ directDomain)
    (sample : IIDSample P (law p)) {r : ℝ} (hr : 0 < r) :
    ∃ δ > (0:ℝ), Excludes P (meanGap sample directLogDensity p)
      (directDomain \ Metric.ball p r) δ := by
  letI := probability hp
  obtain ⟨K,hK,hKD,hE⟩ := confines_at_truth hp sample
  let A := K ∩ {q : V | r ≤ dist q p}
  have hA : IsCompact A := hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have hpA : p ∉ A := by
    intro h
    have hh := h.2
    change r ≤ dist p p at hh
    simp at hh
    linarith
  obtain ⟨C,c,hC,hc,hD⟩ := compact_density_envelope hK hKD
  obtain ⟨δ,hδ,hsep⟩ := compact_excludes_of_continuous sample hA inter_subset_left hpA
    (directLogDensity_measurable p) (log_integrable hp hp)
    (fun q _ ↦ directLogDensity_measurable q) (fun q hq ↦ log_integrable hp (hKD hq))
    (fun x ↦ (directLogDensity_continuousOn x).mono hKD)
    (by
      intro q hq
      refine ⟨univ,fun _ ↦ log C,isOpen_univ,mem_univ q,integrable_const _,?_⟩
      filter_upwards [] with x
      intro u hu
      have hh := (hD x u hu.1).trans (mul_le_of_le_one_right hC.le
        (exp_le_one_iff.mpr (by nlinarith [mul_nonneg hc.le (sq_nonneg x)])))
      exact log_le_log (density_pos x (hKD hu.1)) hh)
    (fun q hq hne ↦ population_strict hp (hKD hq) hne)
  refine ⟨min 1 δ,lt_min one_pos hδ,(hE.union hsep).mono ?_ le_rfl⟩
  intro q hq
  by_cases h : q ∈ K
  · exact Or.inr ⟨h,show r ≤ dist q p from le_of_not_gt hq.2⟩
  · exact Or.inl ⟨hq.1,h⟩

end Asymptotics.SkewNormalInterior
