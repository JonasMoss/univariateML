module

public import Asymptotics.Face.StudentTClosure
public import Asymptotics.Face.StudentTSecond
public import Asymptotics.Confine.Basic
public import Asymptotics.Equivariance.LocationScale
import Mathlib.Analysis.Real.Pi.Bounds

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal

namespace Asymptotics.Face.StudentT

local notation "V" => EuclideanSpace ℝ (Fin 3)

/-- A common log-density upper bound, uniform over the entire closed shape interval. -/
theorem global_logDensity_upper :
    ∃ B : ℝ, ∀ x : ℝ, ∀ p : V, p ∈ domain →
      logDensity x p ≤ B - p 1 -
        Real.log (1 + ((x-p 0)*Real.exp (-p 1))^2/2) := by
  have hc : ContinuousOn Binet.tRatioExt (Icc (0 : ℝ) 1) := fun t ht ↦
    (Binet.tRatioExt_hasDeriv (by linarith [ht.1] : -1 < t)).continuousAt.continuousWithinAt
  obtain ⟨M,hM⟩ := (isCompact_Icc.image_of_continuousOn hc).isBounded.exists_norm_le
  refine ⟨M - Real.log (2*Real.pi)/2, fun x p hp ↦ ?_⟩
  have hr : Binet.tRatioExt (p 2) ≤ M :=
    (le_abs_self _).trans (hM _ ⟨p 2,hp,rfl⟩)
  have hk := kernel_tail_upper ((x-p 0)*Real.exp (-p 1)) hp
  rw [← logDensityExt_eq x hp]
  unfold logDensityExt
  dsimp only
  linarith

/-- On any observation separated from the proposed location, the common
tail penalty is at least linear in negative log scale. -/
theorem tail_penalty_lower {x m η δ : ℝ} (hδ : 0 < δ)
    (hx : δ ≤ |x-m|) :
    Real.log (δ^2/2) - 2*η ≤
      Real.log (1 + ((x-m)*Real.exp (-η))^2/2) := by
  have hsq : δ^2 ≤ (x-m)^2 := by
    rcases le_or_gt 0 (x-m) with h | h
    · rw [abs_of_nonneg h] at hx
      nlinarith
    · rw [abs_of_neg h] at hx
      nlinarith
  have hpos : 0 < δ^2/2 := by positivity
  have he : 0 < Real.exp (-η) := Real.exp_pos _
  calc
    _ = Real.log ((δ^2/2)*Real.exp (-η)^2) := by
      rw [Real.log_mul hpos.ne' (pow_ne_zero _ he.ne'), show Real.exp (-η)^2 = Real.exp (-η)*Real.exp (-η) by ring,
        Real.log_mul he.ne' he.ne', Real.log_exp]
      ring
    _ ≤ _ := by
      apply Real.log_le_log (by positivity)
      rw [mul_pow]
      nlinarith [mul_le_mul_of_nonneg_right hsq (sq_nonneg (Real.exp (-η)))]

/-- Deterministic confinement once the average tail penalty has the two
lower bounds supplied by a majority away from the location and by a
positive fraction in a bounded observation interval. -/
theorem confinement_from_penalties {p : V}
    {B L A c d K : ℝ} (hc : 1/2 < c)
    (hA : 0 ≤ A)
    (hcomp : L ≤ B - p 1 - A)
    (hscale : c*(Real.log (d^2/2)-2*p 1) ≤ A)
    (hloc : c*Real.log (1 + (max 0 (|p 0|-K)*Real.exp (-p 1))^2/2) ≤ A) :
    p 1 ≤ B-L ∧
    (L-B+c*Real.log (d^2/2))/(2*c-1) ≤ p 1 ∧
    |p 0| ≤ K + Real.sqrt (2*Real.exp ((B-L-
        (L-B+c*Real.log (d^2/2))/(2*c-1))/c)) * Real.exp (B-L) := by
  let lo := (L-B+c*Real.log (d^2/2))/(2*c-1)
  have hhi : p 1 ≤ B-L := by linarith
  have hlo : lo ≤ p 1 := by
    dsimp [lo]
    apply (div_le_iff₀ (by linarith : 0 < 2*c-1)).mpr
    linarith
  refine ⟨hhi,hlo,?_⟩
  let v := max 0 (|p 0|-K)*Real.exp (-p 1)
  have hv : 0 ≤ v := mul_nonneg (le_max_left _ _) (Real.exp_pos _).le
  have hc0 : 0 < c := by linarith
  have hlog : Real.log (1+v^2/2) ≤ (B-L-lo)/c := by
    apply (le_div_iff₀ hc0).mpr
    change c*Real.log (1+v^2/2) ≤ A at hloc
    nlinarith
  have he := Real.exp_le_exp.mpr hlog
  rw [Real.exp_log (by positivity : 0 < 1+v^2/2)] at he
  have hvle : v ≤ Real.sqrt (2*Real.exp ((B-L-lo)/c)) := by
    apply (Real.le_sqrt hv (by positivity)).mpr
    linarith
  have hm : max 0 (|p 0|-K) = v*Real.exp (p 1) := by
    dsimp [v]
    rw [mul_assoc, ← Real.exp_add, neg_add_cancel, Real.exp_zero, mul_one]
  have he' := Real.exp_le_exp.mpr hhi
  have hh := mul_le_mul hvle he' (Real.exp_pos _).le (Real.sqrt_nonneg _)
  rw [← hm] at hh
  linarith [le_max_right 0 (|p 0|-K)]

private noncomputable def bulkWeight (x : ℝ) : ℝ := max 0 (1-x^2/16)

private noncomputable def awayWeight (m x : ℝ) : ℝ :=
  max 0 (min 1 (16*|x-m|-1))

private theorem bulkWeight_bounds (x : ℝ) : 0 ≤ bulkWeight x ∧ bulkWeight x ≤ 1 := by
  unfold bulkWeight
  exact ⟨le_max_left _ _, max_le zero_le_one (by nlinarith [sq_nonneg x])⟩

private theorem awayWeight_bounds (m x : ℝ) : 0 ≤ awayWeight m x ∧ awayWeight m x ≤ 1 := by
  unfold awayWeight
  exact ⟨le_max_left _ _, max_le zero_le_one (min_le_left _ _)⟩

private theorem bulkWeight_integrable : Integrable bulkWeight (gaussianReal 0 1) :=
  (integrable_const (1 : ℝ)).mono' (by unfold bulkWeight; fun_prop)
    (ae_of_all _ fun x ↦ by rw [Real.norm_of_nonneg (bulkWeight_bounds x).1]; exact (bulkWeight_bounds x).2)

private theorem awayWeight_integrable (m : ℝ) : Integrable (awayWeight m) (gaussianReal 0 1) :=
  (integrable_const (1 : ℝ)).mono' (by unfold awayWeight; fun_prop)
    (ae_of_all _ fun x ↦ by rw [Real.norm_of_nonneg (awayWeight_bounds m x).1]; exact (awayWeight_bounds m x).2)

private theorem bulkWeight_mean : (15/16 : ℝ) ≤ ∫ x, bulkWeight x ∂gaussianReal 0 1 := by
  have hi := (integrable_const (1 : ℝ)).sub ((gaussian_power_integrable 2).div_const 16)
  calc
    15/16 = ∫ x : ℝ, (1-x^2/16) ∂gaussianReal 0 1 := by
      rw [integral_sub (integrable_const 1) ((gaussian_power_integrable 2).div_const 16),
        integral_div, gaussian_even_moments.1]
      simp
      norm_num
    _ ≤ _ := integral_mono hi bulkWeight_integrable (fun x ↦ le_max_right _ _)

private theorem normal_interval_bound (m : ℝ) :
    (gaussianReal 0 1).real (Icc (m-1/8) (m+1/8)) ≤ 1/4 := by
  have hpdf (x : ℝ) : gaussianPDFReal 0 1 x ≤ 1 := by
    unfold gaussianPDFReal
    simp only [NNReal.coe_one, mul_one, sub_zero]
    have hp : 1 ≤ Real.sqrt (2*Real.pi) := by
      apply (Real.le_sqrt (by norm_num) (by positivity)).mpr
      nlinarith [Real.pi_gt_three]
    have hi : (Real.sqrt (2*Real.pi))⁻¹ ≤ 1 := inv_le_one_of_one_le₀ hp
    have he : Real.exp (-x^2/2) ≤ 1 := Real.exp_le_one_iff.mpr (by linarith [sq_nonneg x])
    nlinarith [mul_le_mul hi he (Real.exp_pos _).le (zero_le_one : (0:ℝ) ≤ 1)]
  rw [measureReal_def, gaussianReal_apply_eq_integral 0 (by norm_num)]
  rw [ENNReal.toReal_ofReal (integral_nonneg (fun x ↦ gaussianPDFReal_nonneg 0 1 x))]
  calc
    _ ≤ ∫ x in Icc (m-1/8) (m+1/8), (1:ℝ) :=
      integral_mono (integrable_gaussianPDFReal 0 1).restrict
        (integrable_const (1:ℝ)) hpdf
    _ = 1/4 := by simp; norm_num

private theorem awayWeight_mean (m : ℝ) : (3/4 : ℝ) ≤ ∫ x, awayWeight m x ∂gaussianReal 0 1 := by
  let S : Set ℝ := Icc (m-1/8) (m+1/8)
  have hmeas : MeasurableSet S := measurableSet_Icc
  have hbound (x : ℝ) : 1-awayWeight m x ≤ S.indicator (fun _ ↦ (1:ℝ)) x := by
    by_cases hx : x ∈ S
    · rw [Set.indicator_of_mem hx]
      linarith [(awayWeight_bounds m x).1]
    · rw [Set.indicator_of_notMem hx]
      have ha : 1/8 ≤ |x-m| := by
        by_contra! h
        apply hx
        exact ⟨by linarith [(abs_lt.mp h).1],by linarith [(abs_lt.mp h).2]⟩
      unfold awayWeight
      rw [min_eq_left (by linarith),max_eq_right (by norm_num : (0:ℝ) ≤ 1)]
      norm_num
  have hi := (integrable_const (1:ℝ)).sub (awayWeight_integrable m)
  have h := integral_mono hi ((integrable_const (1:ℝ)).indicator hmeas) hbound
  rw [integral_sub' (integrable_const 1) (awayWeight_integrable m), integral_indicator hmeas] at h
  simp only [integral_const, measure_univ, ENNReal.toReal_one, smul_eq_mul, mul_one,
    Measure.restrict_apply_univ, measureReal_def] at h
  have hS := normal_interval_bound m
  change ((gaussianReal 0 1) S).toReal ≤ 1/4 at hS
  linarith [hS]

theorem logDensity_integrable {p : V} (hp : p ∈ domain) :
    Integrable (fun x ↦ logDensity x p) (gaussianReal 0 1) := by
  obtain ⟨C,_,hC⟩ := compact_logDensity_envelope ‖p‖ (norm_nonneg p)
  exact (((integrable_const 1).add (gaussian_power_integrable 2)).const_mul C).mono'
    (logDensity_measurable.comp (measurable_id.prodMk measurable_const)).aestronglyMeasurable
    (ae_of_all _ fun x ↦ hC x p hp le_rfl)

private theorem empirical_mono {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (sample : IIDSample P (gaussianReal 0 1)) (n : ℕ) (w : Ω) {f g : ℝ → ℝ}
    (h : ∀ x, f x ≤ g x) :
    empiricalMean sample f n w ≤ empiricalMean sample g n w :=
  mul_le_mul_of_nonneg_left (Finset.sum_le_sum fun i _ ↦ h _) (by positivity)

private theorem empirical_weight {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (sample : IIDSample P (gaussianReal 0 1)) (n : ℕ) (w : Ω) (f : ℝ → ℝ) (a : ℝ) :
    empiricalMean sample (fun x ↦ a*f x) n w = a*empiricalMean sample f n w := by
  simp only [empiricalMean, smul_eq_mul, Finset.mul_sum]
  ring

private theorem empirical_const_sub {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (sample : IIDSample P (gaussianReal 0 1)) {n : ℕ} (hn : 0 < n) (w : Ω)
    (f : ℝ → ℝ) (a : ℝ) :
    empiricalMean sample (fun x ↦ a-f x) n w = a-empiricalMean sample f n w := by
  have hn' : (n:ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  simp [empiricalMean, Finset.sum_sub_distrib, smul_eq_mul, mul_sub, hn']

private noncomputable def tailPenalty (x : ℝ) (p : V) : ℝ :=
  Real.log (1 + ((x-p 0)*Real.exp (-p 1))^2/2)

private theorem penalty_nonneg (x : ℝ) (p : V) : 0 ≤ tailPenalty x p :=
  Real.log_nonneg (by nlinarith [sq_nonneg ((x-p 0)*Real.exp (-p 1))])

private theorem weighted_scale_bound (p : V) (q : ℝ → ℝ)
    (hq : ∀ x, 0 ≤ q x ∧ q x ≤ 1)
    (hfar : ∀ x, 0 < q x → 1/16 ≤ |x-p 0|) (x : ℝ) :
    (Real.log ((1/16:ℝ)^2/2)-2*p 1)*q x ≤ tailPenalty x p := by
  by_cases hq0 : q x = 0
  · simp [hq0, penalty_nonneg]
  have h := tail_penalty_lower (η := p 1) (by norm_num : 0 < (1/16:ℝ))
    (hfar x (lt_of_le_of_ne (hq x).1 (Ne.symm hq0)))
  exact (mul_le_mul_of_nonneg_right h (hq x).1).trans
    (mul_le_of_le_one_right (penalty_nonneg x p) (hq x).2)

private theorem weighted_location_bound (p : V) (x : ℝ) :
    Real.log (1 + (max 0 (|p 0|-4)*Real.exp (-p 1))^2/2)*bulkWeight x ≤ tailPenalty x p := by
  by_cases hq0 : bulkWeight x = 0
  · simp [hq0, penalty_nonneg]
  have hx : |x| ≤ 4 := by
    have h : 0 < bulkWeight x := lt_of_le_of_ne (bulkWeight_bounds x).1 (Ne.symm hq0)
    unfold bulkWeight at h
    rw [lt_max_iff] at h
    have h' := h.resolve_left (lt_irrefl _)
    rw [abs_le]
    constructor <;> nlinarith
  have ha : |p 0|-4 ≤ |x-p 0| := by
    have h := abs_sub_abs_le_abs_sub (p 0) x
    rw [abs_sub_comm] at h
    linarith
  have hv : max 0 (|p 0|-4) ≤ |x-p 0| := max_le (abs_nonneg _) ha
  have hm := mul_le_mul_of_nonneg_right hv (Real.exp_pos (-p 1)).le
  have hsq := pow_le_pow_left₀ (mul_nonneg (le_max_left _ _) (Real.exp_pos _).le) hm 2
  have hlog : Real.log (1+(max 0 (|p 0|-4)*Real.exp (-p 1))^2/2) ≤ tailPenalty x p := by
    unfold tailPenalty
    apply Real.log_le_log (by positivity)
    simp only [mul_pow, sq_abs] at hsq
    rw [mul_pow]
    linarith
  exact (mul_le_mul_of_nonneg_right hlog (bulkWeight_bounds x).1).trans
    (mul_le_of_le_one_right (penalty_nonneg x p) (bulkWeight_bounds x).2)

/-- Uniform exclusion of the complement of a deterministic compact ball. -/
theorem compact_exclusion {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1)) :
    ∃ R : ℝ, 0 ≤ R ∧ Excludes P (meanGap sample logDensity (0 : V))
      (domain \ Metric.closedBall 0 R) 1 := by
  obtain ⟨B,hB⟩ := global_logDensity_upper
  let L := (∫ x, logDensity x 0 ∂gaussianReal 0 1)-2
  let c : ℝ := 2/3
  let lo := (L-B+c*Real.log ((1/16:ℝ)^2/2))/(2*c-1)
  let M := 4+Real.sqrt (2*Real.exp ((B-L-lo)/c))*Real.exp (B-L)
  let H := |lo|+|B-L|
  let R := Real.sqrt (M^2+H^2+1)
  have hM : 0 ≤ M := by dsimp [M]; positivity
  have hH : 0 ≤ H := by dsimp [H]; positivity
  let K := Icc (-5:ℝ) 5
  let : CompactSpace K := isCompact_iff_compactSpace.mp isCompact_Icc
  let : Nonempty K := ⟨⟨0,by norm_num [K]⟩⟩
  let v (x : ℝ) : C(K,ℝ) := ⟨fun m ↦ awayWeight m.val x, by unfold awayWeight; fun_prop⟩
  have hv : Measurable v := ContinuousMap.measurable_iff_eval.mpr (fun m ↦ by
    change Measurable (awayWeight m.val)
    unfold awayWeight
    fun_prop)
  have hvi : Integrable v (gaussianReal 0 1) :=
    (integrable_const (1:ℝ)).mono' hv.aestronglyMeasurable (ae_of_all _ fun x ↦
      (ContinuousMap.norm_le (v x) zero_le_one).mpr fun m ↦ by
        change ‖awayWeight m.val x‖ ≤ 1
        rw [Real.norm_of_nonneg (awayWeight_bounds _ _).1]
        exact (awayWeight_bounds _ _).2)
  have hb : Measurable bulkWeight := by unfold bulkWeight; fun_prop
  have ht : Measurable (fun x ↦ logDensity x (0:V)) :=
    logDensity_measurable.comp (measurable_id.prodMk measurable_const)
  let G (n : ℕ) : Set Ω :=
    {w | 0 < n} ∩ {w | c ≤ empiricalMean sample bulkWeight n w} ∩
      {w | ‖empiricalMean sample v n w - ∫ x, v x ∂gaussianReal 0 1‖ < 1/12} ∩
      {w | L+1 ≤ empiricalMean sample (fun x ↦ logDensity x 0) n w}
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
    filter_upwards [sample.empiricalMean_tendsto_ae hb bulkWeight_integrable,
      sample.empiricalMean_tendsto_ae hv hvi,
      sample.empiricalMean_tendsto_ae ht (logDensity_integrable truth_mem)] with w hwB hwV hwT
    have hbc : c < ∫ x, bulkWeight x ∂gaussianReal 0 1 := by dsimp [c]; linarith [bulkWeight_mean]
    have htc : L+1 < ∫ x, logDensity x 0 ∂gaussianReal 0 1 := by dsimp [L]; linarith
    filter_upwards [eventually_gt_atTop (0:ℕ), hwB.eventually_const_lt hbc,
      Metric.tendsto_nhds.mp hwV (1/12) (by norm_num), hwT.eventually_const_lt htc] with n hn hbn hvn htn
    exact ⟨⟨⟨hn,hbn.le⟩,by simpa [dist_eq_norm] using hvn⟩,htn.le⟩
  refine ⟨R,Real.sqrt_nonneg _,G,nullEvent_failure hmG hev,?_⟩
  intro n w hw p hp
  by_contra! hcomp
  have hn := hw.1.1.1
  have hbmean := hw.1.1.2
  have htruth := hw.2
  let A := empiricalMean sample (fun x ↦ tailPenalty x p) n w
  have hA : 0 ≤ A := mul_nonneg (by positivity)
    (Finset.sum_nonneg fun i _ ↦ penalty_nonneg _ p)
  have hupper := empirical_mono sample n w (fun x ↦ hB x p hp.1)
  change empiricalMean sample (fun x ↦ logDensity x p) n w ≤
    empiricalMean sample (fun x ↦ B-p 1-tailPenalty x p) n w at hupper
  rw [empirical_const_sub sample hn] at hupper
  have hcomp' : L ≤ B-p 1-A := by
    change meanGap sample logDensity 0 n w p ≤ 1 at hcomp
    unfold meanGap at hcomp
    change L+1 ≤ empiricalMean sample (fun x ↦ logDensity x 0) n w at htruth
    change _ ≤ B-p 1-A at hupper
    linarith
  have hscale : c*(Real.log ((1/16:ℝ)^2/2)-2*p 1) ≤ A := by
    let q : ℝ → ℝ := if p 0 ∈ K then awayWeight (p 0) else bulkWeight
    have hq : ∀ x, 0 ≤ q x ∧ q x ≤ 1 := by
      intro x
      by_cases h : p 0 ∈ K <;> simp [q,h,awayWeight_bounds,bulkWeight_bounds]
    have hfar : ∀ x, 0 < q x → 1/16 ≤ |x-p 0| := by
      intro x hx
      by_cases h : p 0 ∈ K
      · simp only [q,ite_eq_left h,awayWeight,lt_max_iff,lt_irrefl, false_or] at hx
        have ht := (lt_min_iff.mp hx).2
        linarith
      · simp only [q,ite_eq_right h,bulkWeight,lt_max_iff,lt_irrefl,false_or] at hx
        have hxx : |x| ≤ 4 := by rw [abs_le]; constructor <;> nlinarith
        have hm : 5 ≤ |p 0| := by
          by_contra! hlt
          exact h ⟨by linarith [(abs_lt.mp hlt).1],by linarith [(abs_lt.mp hlt).2]⟩
        have ha := abs_sub_abs_le_abs_sub (p 0) x
        rw [abs_sub_comm] at ha
        linarith
    have hqmean : c ≤ empiricalMean sample q n w := by
      by_cases h : p 0 ∈ K
      · let m : K := ⟨p 0,h⟩
        let E : C(K,ℝ) →L[ℝ] ℝ := ContinuousMap.evalCLM ℝ m
        have he : E (∫ x, v x ∂gaussianReal 0 1) = ∫ x, awayWeight (p 0) x ∂gaussianReal 0 1 :=
          (E.integral_comp_comm hvi).symm
        have hvn : ‖empiricalMean sample v n w - ∫ x, v x ∂gaussianReal 0 1‖ < 1/12 := hw.1.2
        have hv' := (ContinuousMap.norm_coe_le_norm
          (empiricalMean sample v n w - ∫ x, v x ∂gaussianReal 0 1) m).trans_lt hvn
        have he' : E (empiricalMean sample v n w - ∫ x, v x ∂gaussianReal 0 1) =
            empiricalMean sample (awayWeight (p 0)) n w - ∫ x, awayWeight (p 0) x ∂gaussianReal 0 1 := by
          rw [empiricalMean,map_sub,he,map_smul,map_sum]
          rfl
        have hvE : ‖E (empiricalMean sample v n w - ∫ x, v x ∂gaussianReal 0 1)‖ < 1/12 := hv'
        rw [he',Real.norm_eq_abs] at hvE
        simp only [q,ite_eq_left h]
        dsimp [c]
        linarith [(abs_lt.mp hvE).1,awayWeight_mean (p 0)]
      · simpa [q,h] using hbmean
    let a := Real.log ((1/16:ℝ)^2/2)-2*p 1
    by_cases ha : 0 ≤ a
    · have h := empirical_mono sample n w (weighted_scale_bound p q hq hfar)
      rw [empirical_weight] at h
      simpa only [mul_comm a c] using (mul_le_mul_of_nonneg_left hqmean ha).trans h
    · exact (mul_nonpos_of_nonneg_of_nonpos (by norm_num [c]) (le_of_not_ge ha)).trans hA
  have hloc : c*Real.log (1+(max 0 (|p 0|-4)*Real.exp (-p 1))^2/2) ≤ A := by
    have h := empirical_mono sample n w (weighted_location_bound p)
    rw [empirical_weight] at h
    have hz := (mul_le_mul_of_nonneg_left hbmean (Real.log_nonneg (by nlinarith [sq_nonneg (max 0 (|p 0|-4)*Real.exp (-p 1))]))).trans h
    linarith only [hz, mul_comm c (Real.log (1 + (max 0 (|p 0|-4)*Real.exp (-p 1))^2/2))]
  obtain ⟨hhi,hlo,hm⟩ := confinement_from_penalties (by norm_num : 1/2 < c) hA hcomp' hscale hloc
  have hp0 : |p 0| ≤ M := hm
  have hp1 : |p 1| ≤ H := by
    change lo ≤ p 1 at hlo
    rw [abs_le]
    constructor <;> dsimp [H] <;> linarith [le_abs_self (B-L),neg_abs_le lo,abs_nonneg lo,abs_nonneg (B-L)]
  have hp2 : |p 2| ≤ 1 := by rw [abs_of_nonneg hp.1.1]; exact hp.1.2
  have hnorm : ‖p‖ ≤ R := by
    apply (Real.le_sqrt (norm_nonneg _) (by positivity : 0 ≤ M^2+H^2+1)).mpr
    rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_three]
    have h0 := pow_le_pow_left₀ (abs_nonneg _) hp0 2
    have h1 := pow_le_pow_left₀ (abs_nonneg _) hp1 2
    have h2 := pow_le_pow_left₀ (abs_nonneg _) hp2 2
    simp only [sq_abs] at h0 h1 h2
    nlinarith
  exact hp.2 (by simpa [Metric.mem_closedBall,dist_zero_right] using hnorm)

/-- Global deterministic compact localization of exact maximizers. -/
theorem compact_localization {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    ∃ R : ℝ, 0 ≤ R ∧
      Tendsto (fun n ↦ P {ω | R < ‖m.estimate n ω‖}) atTop (𝓝 0) := by
  obtain ⟨R,hR,hE⟩ := compact_exclusion sample
  obtain ⟨G,hG,hconf⟩ := hE.confines
  refine ⟨R,hR,?_⟩
  let F (n : ℕ) := {w | ¬ (m.estimate n w ∈ domain ∧
    IsMaxOn (sampleLogLikelihood sample logDensity n w) domain (m.estimate n w))}
  have hF : Tendsto (fun n ↦ P (F n)) atTop (𝓝 0) := hmax
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using hG.add hF) (Eventually.of_forall fun _ ↦ zero_le)
  refine Eventually.of_forall fun n ↦ ?_
  refine (measure_mono (t := (G n)ᶜ ∪ F n) ?_).trans
    (measure_union_le _ _)
  intro w hw
  by_contra hf
  simp only [mem_union,mem_compl_iff,F,mem_ofPred_eq,not_or,not_not] at hf
  have hle := hf.2.2 truth_mem
  have hgap : meanGap sample logDensity 0 n w (m.estimate n w) ≤ 1 := by
    unfold meanGap empiricalMean
    have hsum := mul_le_mul_of_nonneg_left hle (by positivity : 0 ≤ (n:ℝ)⁻¹)
    unfold sampleLogLikelihood at hsum
    simp only [smul_eq_mul]
    linarith
  have hm := hconf n w hf.1 _ hf.2.1 hgap
  have hnorm : ‖m.estimate n w‖ ≤ R := by simpa [Metric.mem_closedBall,dist_zero_right] using hm
  exact (not_lt_of_ge hnorm) hw

/-- Student kernel integral via the Gamma mixture and Tonelli. -/
theorem student_kernel_integral {a t : ℝ} (ha : 1/2 < a) (ht : 0 < t) :
    (∫ x : ℝ, (1+t*x^2)^(-a)) =
      Real.sqrt (Real.pi/t)*Real.Gamma (a-1/2)/Real.Gamma a := by
  let k (x : ℝ) : ℝ := (1+t*x^2)^(-a)
  let f (x s : ℝ) : ℝ := s^(a-1)*Real.exp (-((1+t*x^2)*s))
  let μ : Measure ℝ := volume.restrict (Ioi 0)
  have ha0 : 0 < a := by linarith
  have hg : 0 < Real.Gamma a := Real.Gamma_pos_of_pos ha0
  have hnon (x s : ℝ) (hs : 0 < s) : 0 ≤ f x s := by dsimp [f]; positivity
  have hmeas : Measurable (fun q : ℝ × ℝ ↦ ENNReal.ofReal (f q.1 q.2)) := by
    unfold f
    fun_prop
  have hslice (x : ℝ) : (∫ s, f x s ∂μ) = Real.Gamma a*k x := by
    have hpos : 0 < 1+t*x^2 := by positivity
    have h := Real.integral_rpow_mul_exp_neg_mul_Ioi ha0 hpos
    change (∫ s, f x s ∂μ) = _ at h
    dsimp [k]
    rw [h,one_div,Real.inv_rpow hpos.le,Real.rpow_neg hpos.le]
    ring
  have hsli (x : ℝ) : Integrable (f x) μ := by
    apply Integrable.of_integral_ne_zero
    rw [hslice]
    exact mul_ne_zero hg.ne' (Real.rpow_pos_of_pos (by positivity : 0 < 1+t*x^2) _).ne'
  have hs (s : ℝ) (hs : 0 < s) :
      (∫ x, f x s) = Real.sqrt (Real.pi/t)*(s^(a-1/2-1)*Real.exp (-s)) := by
    have he : (fun x ↦ f x s) =
        fun x ↦ (s^(a-1)*Real.exp (-s))*Real.exp (-(t*s)*x^2) := by
      funext x
      unfold f
      rw [show -((1+t*x^2)*s) = -s + (-(t*s)*x^2) by ring, Real.exp_add]
      ring
    rw [he,integral_const_mul,integral_gaussian]
    rw [show Real.pi/(t*s) = (Real.pi/t)/s by field_simp]
    rw [Real.sqrt_div (by positivity : 0 ≤ Real.pi/t),Real.sqrt_eq_rpow s]
    have hp : s^(a-1/2-1) = s^(a-1)/s^(1/2:ℝ) := by
      rw [← Real.rpow_sub hs]
      congr 1
      ring
    rw [hp]
    have hspos : 0 < s^(1/2:ℝ) := Real.rpow_pos_of_pos hs _
    field_simp
  have hsi (s : ℝ) (hs0 : 0 < s) : Integrable (fun x ↦ f x s) := by
    apply Integrable.of_integral_ne_zero
    rw [hs s hs0]
    positivity
  let g (s : ℝ) := Real.sqrt (Real.pi/t)*(s^(a-1/2-1)*Real.exp (-s))
  have hgi : Integrable g μ := by
    apply Integrable.of_integral_ne_zero
    unfold g
    rw [integral_const_mul]
    have he := Real.integral_rpow_mul_exp_neg_mul_Ioi (a := a-1/2) (r := 1)
      (by linarith) one_pos
    simp only [one_mul,div_one,Real.one_rpow] at he
    change (∫ s, s^(a-1/2-1)*Real.exp (-s) ∂μ) = _ at he
    rw [he]
    positivity
  have hgint : (∫ s, g s ∂μ) = Real.sqrt (Real.pi/t)*Real.Gamma (a-1/2) := by
    unfold g
    rw [integral_const_mul]
    have he := Real.integral_rpow_mul_exp_neg_mul_Ioi (a := a-1/2) (r := 1)
      (by linarith) one_pos
    simp only [one_mul,div_one,Real.one_rpow] at he
    exact congrArg (fun y ↦ Real.sqrt (Real.pi/t)*y) he
  have htotal : (∫⁻ x, ENNReal.ofReal (Real.Gamma a*k x)) =
      ENNReal.ofReal (Real.sqrt (Real.pi/t)*Real.Gamma (a-1/2)) := by
    calc
      _ = ∫⁻ x, (∫⁻ s, ENNReal.ofReal (f x s) ∂μ) ∂volume := by
        apply lintegral_congr
        intro x
        rw [← ofReal_integral_eq_lintegral_ofReal (hsli x)
          ((ae_restrict_iff' measurableSet_Ioi).mpr (ae_of_all _ fun s hs ↦ hnon x s hs)), hslice]
      _ = ∫⁻ s, (∫⁻ x, ENNReal.ofReal (f x s) ∂volume) ∂μ :=
        lintegral_lintegral_swap hmeas.aemeasurable
      _ = ∫⁻ s, ENNReal.ofReal (g s) ∂μ := by
        apply lintegral_congr_ae
        filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with s hs0
        rw [← ofReal_integral_eq_lintegral_ofReal (hsi s hs0)
          (ae_of_all _ fun x ↦ hnon x s hs0),hs s hs0]
      _ = _ := by
        rw [← ofReal_integral_eq_lintegral_ofReal hgi, hgint]
        filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with s hs0
        change 0 < s at hs0
        dsimp [g]
        positivity
  have hki : Integrable (fun x ↦ Real.Gamma a*k x) := by
    apply (lintegral_ofReal_ne_top_iff_integrable (by
        have hc : Continuous k := by
          apply continuous_iff_continuousAt.mpr
          intro x
          have hbase : ContinuousAt (fun y : ℝ ↦ 1+t*y^2) x := by fun_prop
          exact (Real.continuousAt_rpow_const (1+t*x^2) (-a)
            (Or.inl (by positivity))).comp (f := fun y : ℝ ↦ 1+t*y^2) (x := x) hbase
        exact (continuous_const.mul hc).measurable.aestronglyMeasurable)
      (ae_of_all _ fun x ↦ by dsimp [k]; positivity)).mp
    rw [htotal]
    exact ENNReal.ofReal_ne_top
  have hh := congrArg ENNReal.toReal htotal
  rw [← ofReal_integral_eq_lintegral_ofReal hki (ae_of_all _ fun x ↦ by dsimp [k]; positivity),
    ENNReal.toReal_ofReal (integral_nonneg fun x ↦ by dsimp [k]; positivity),
    ENNReal.toReal_ofReal (by positivity),integral_const_mul] at hh
  change (∫ x, k x) = _
  apply (eq_div_iff hg.ne').mpr
  linarith only [hh, mul_comm (Real.Gamma a) (∫ x, k x)]

private noncomputable def shapeParam (t : ℝ) : V := WithLp.toLp 2 ![0,0,t]

theorem truth_density (x : ℝ) :
    Real.exp (logDensity x (0 : V)) = gaussianPDFReal 0 1 x := by
  simp only [logDensity, PiLp.zero_apply, sub_zero, neg_zero, Real.exp_zero, mul_one,
    ite_true, zero_sub, gaussianPDFReal, NNReal.coe_one]
  rw [Real.exp_sub]
  rw [show -(Real.log (2*Real.pi)/2) = -Real.log (Real.sqrt (2*Real.pi)) by
    rw [Real.log_sqrt (by positivity)]]
  rw [Real.exp_neg,Real.exp_log (by positivity)]
  rw [show -x^2/2 = -(x^2/2) by ring,Real.exp_neg]
  rfl

private theorem shape_density_integral {t : ℝ} (ht : 0 ≤ t) :
    (∫ x, Real.exp (logDensity x (shapeParam t))) = 1 := by
  rcases ht.eq_or_lt with h | h
  · have hz : shapeParam t = 0 := by
      subst t
      apply WithLp.ofLp_injective
      funext i
      fin_cases i <;> rfl
    simp only [hz,truth_density]
    exact integral_gaussianPDFReal_eq_one 0 (by norm_num : (1:ℝ≥0) ≠ 0)
  let a := (t⁻¹+1)/2
  let b := t⁻¹/2
  have hb : 0 < b := by dsimp [b]; positivity
  have ha : 1/2 < a := by dsimp [a]; linarith [inv_pos.mpr h]
  have hab : a-1/2 = b := by dsimp [a,b]; ring
  have hGa : 0 < Real.Gamma a := Real.Gamma_pos_of_pos (by linarith)
  have hGb : 0 < Real.Gamma b := Real.Gamma_pos_of_pos hb
  let C := Real.Gamma a/(Real.Gamma b*Real.sqrt b*Real.sqrt (2*Real.pi))
  have he (x : ℝ) : Real.exp (logDensity x (shapeParam t)) = C*(1+t*x^2)^(-a) := by
    have hbase : 0 < 1+t*x^2 := by positivity
    have h0 : shapeParam t 0 = 0 := rfl
    have h1 : shapeParam t 1 = 0 := rfl
    have h2 : shapeParam t 2 = t := rfl
    simp only [logDensity,h0,h1,h2,sub_zero,neg_zero,Real.exp_zero,mul_one,
      ite_eq_right h.ne',zero_sub]
    change Real.exp (-(Real.log (2*Real.pi)/2) + Real.log (Real.Gamma a) -
      Real.log (Real.Gamma b) - Real.log b/2 - (t⁻¹+1)*Real.log (1+t*x^2)/2) = _
    rw [show -(Real.log (2*Real.pi)/2) = -Real.log (Real.sqrt (2*Real.pi)) by
      rw [Real.log_sqrt (by positivity)]]
    rw [show Real.log b/2 = Real.log (Real.sqrt b) by rw [Real.log_sqrt hb.le]]
    rw [Real.exp_sub,Real.exp_sub,Real.exp_sub,Real.exp_add,Real.exp_neg,
      Real.exp_log (by positivity),Real.exp_log hGa,Real.exp_log hGb,
      Real.exp_log (Real.sqrt_pos.mpr hb),Real.rpow_def_of_pos hbase]
    have heq : Real.exp ((t⁻¹+1)*Real.log (1+t*x^2)/2) =
        (Real.exp (Real.log (1+t*x^2)*(-a)))⁻¹ := by
      rw [← Real.exp_neg]
      congr 1
      dsimp [a]
      ring
    rw [heq]
    dsimp [C]
    field_simp
  simp_rw [he]
  rw [integral_const_mul,student_kernel_integral ha h,hab]
  have hsq : Real.sqrt b*Real.sqrt (2*Real.pi) = Real.sqrt (Real.pi/t) := by
    rw [← Real.sqrt_mul hb.le]
    congr 1
    dsimp [b]
    field_simp
  dsimp [C]
  rw [mul_assoc,hsq]
  field_simp [hGa.ne',hGb.ne', Real.sqrt_ne_zero'.mpr (by positivity : 0 < Real.pi/t)]

/-- All densities in the closed Student model have Lebesgue integral one. -/
theorem density_integral {p : V} (hp : p ∈ domain) :
    (∫ x, Real.exp (logDensity x p)) = 1 := by
  let f (x : ℝ) := Real.exp (logDensity x (shapeParam (p 2)))
  have hparam : standardizeParameter (p 0) (p 1) p = shapeParam (p 2) := by
    apply WithLp.ofLp_injective
    funext i
    fin_cases i <;> simp [standardizeParameter,shapeParam]
  have he (x : ℝ) : Real.exp (logDensity x p) =
      Real.exp (-p 1)*f ((x-p 0)*Real.exp (-p 1)) := by
    rw [logDensity_standardize (p 0) (p 1) x p,hparam,Real.exp_sub,Real.exp_neg]
    change f ((x-p 0)*Real.exp (-p 1)) / Real.exp (p 1) = _
    rw [Real.exp_neg]
    ring
  simp_rw [he]
  rw [integral_const_mul]
  have hshift : (∫ x, f ((x-p 0)*Real.exp (-p 1))) =
      ∫ x, f (x*Real.exp (-p 1)) := by
    simpa only [sub_eq_add_neg] using
      (integral_add_right_eq_self (μ := volume) (fun x ↦ f (x*Real.exp (-p 1))) (-p 0))
  rw [hshift,Measure.integral_comp_mul_right]
  simp only [smul_eq_mul,abs_of_pos (inv_pos.mpr (Real.exp_pos _))]
  have hh : (∫ x, f x) = 1 := shape_density_integral hp.1
  rw [hh,mul_one,mul_inv_cancel₀ (Real.exp_pos _).ne']

/-- The model density divided by the true normal density integrates to one
under the true law, including the normal seam. -/
theorem likelihood_ratio_normalized {p : V} (hp : p ∈ domain) :
    Integrable (fun x ↦ Real.exp (logDensity x p-logDensity x 0)) (gaussianReal 0 1) ∧
    (∫ x, Real.exp (logDensity x p-logDensity x 0) ∂gaussianReal 0 1) = 1 := by
  have he (x : ℝ) : gaussianPDFReal 0 1 x * Real.exp (logDensity x p-logDensity x 0) =
      Real.exp (logDensity x p) := by
    rw [← truth_density,Real.exp_sub]
    field_simp
  have hi : (∫ x, Real.exp (logDensity x p-logDensity x 0) ∂gaussianReal 0 1) = 1 := by
    rw [integral_gaussianReal_eq_integral_smul (by norm_num : (1:ℝ≥0) ≠ 0)]
    simp only [smul_eq_mul,he]
    exact density_integral hp
  exact ⟨Integrable.of_integral_ne_zero (by rw [hi]; norm_num),hi⟩

/-- Strict population comparison from normalization and identifiability. -/
theorem population_strict {p : V} (hp : p ∈ domain) (hne : p ≠ 0) :
    (∫ x, logDensity x p ∂gaussianReal 0 1) <
      (∫ x, logDensity x 0 ∂gaussianReal 0 1) := by
  let f (x : ℝ) := logDensity x p-logDensity x 0
  let g (x : ℝ) := Real.exp (f x)-1-f x
  obtain ⟨hr,hn⟩ := likelihood_ratio_normalized hp
  have hf : Integrable f (gaussianReal 0 1) :=
    (logDensity_integrable hp).sub (logDensity_integrable truth_mem)
  have hg : Integrable g (gaussianReal 0 1) := (hr.sub (integrable_const 1)).sub hf
  have hnon (x : ℝ) : 0 ≤ g x := by
    dsimp [g]
    linarith [Real.add_one_le_exp (f x)]
  have he : (∫ x, g x ∂gaussianReal 0 1) =
      -(∫ x, logDensity x p ∂gaussianReal 0 1) + (∫ x, logDensity x 0 ∂gaussianReal 0 1) := by
    have hfirst := integral_sub (hr.sub (integrable_const (1 : ℝ))) hf
    simp only [Pi.sub_apply] at hfirst
    have hsecond := integral_sub hr (integrable_const (1 : ℝ))
    have hthird := integral_sub (logDensity_integrable hp) (logDensity_integrable truth_mem)
    change (∫ x, Real.exp (logDensity x p-logDensity x 0)-1-f x ∂gaussianReal 0 1) =
      (∫ x, Real.exp (logDensity x p-logDensity x 0)-1 ∂gaussianReal 0 1) -
      (∫ x, f x ∂gaussianReal 0 1) at hfirst
    change (∫ x, f x ∂gaussianReal 0 1) = _ at hthird
    change (∫ x, Real.exp (logDensity x p-logDensity x 0)-1-f x ∂gaussianReal 0 1) = _
    rw [hfirst,hsecond,hthird,hn]
    simp
    ring
  have hpos : 0 < ∫ x, g x ∂gaussianReal 0 1 := by
    by_contra hc
    have hz : (∫ x, g x ∂gaussianReal 0 1) = 0 :=
      le_antisymm (not_lt.mp hc) (integral_nonneg hnon)
    have hae := (integral_eq_zero_iff_of_nonneg hnon hg).mp hz
    have hfe : f =ᵐ[gaussianReal 0 1] 0 := by
      filter_upwards [hae] with x hx
      change g x = 0 at hx
      by_contra h
      have hlt := Real.add_one_lt_exp h
      dsimp [g] at hx
      linarith
    have hv := (gaussianReal_absolutelyContinuous' 0 (by norm_num : (1 : ℝ≥0) ≠ 0)).ae_eq hfe
    have hfc : Continuous f :=
      (fun x ↦ (observationScore_deriv x hp).continuousAt) |> continuous_iff_continuousAt.mpr |>.sub
        (continuous_iff_continuousAt.mpr fun x ↦ (observationScore_deriv x truth_mem).continuousAt)
    have heq := (hfc.ae_eq_iff_eq (μ := volume) continuous_zero).mp hv
    apply hne
    apply logDensity_normal_identifiable hp
    intro x
    have hx := congrFun heq x
    change logDensity x p-logDensity x 0 = 0 at hx
    linarith
  linarith

/-- Dominated continuity on every compact parameter ball. -/
theorem population_continuousOn (R : ℝ) (hR : 0 ≤ R) :
    ContinuousOn (fun p : V ↦ ∫ x, logDensity x p ∂gaussianReal 0 1)
      (domain ∩ Metric.closedBall 0 R) := by
  obtain ⟨C, _, hC⟩ := compact_logDensity_envelope R hR
  intro p hp
  apply tendsto_integral_filter_of_dominated_convergence (fun x : ℝ ↦ C*(1+x^2))
  · exact Eventually.of_forall fun q ↦
      (logDensity_measurable.comp (measurable_id.prodMk measurable_const)).aestronglyMeasurable
  · filter_upwards [self_mem_nhdsWithin] with q hq
    exact ae_of_all _ fun x ↦ hC x q hq.1 (by simpa [Metric.mem_closedBall, dist_zero_right] using hq.2)
  · exact ((integrable_const 1).add (gaussian_power_integrable 2)).const_mul C
  · exact ae_of_all _ fun x ↦ (logDensity_continuousOn x p hp.1).mono_left
      (nhdsWithin_mono _ inter_subset_left)

/-- Continuity and compactness upgrade strict population comparison to the
separated maximum needed by the existing compact Wald argument. -/
theorem population_gap (R : ℝ) (hR : 0 ≤ R) :
    ∀ ε > (0 : ℝ), ∃ δ > (0 : ℝ), ∀ p : V, p ∈ domain → ‖p‖ ≤ R → ε ≤ ‖p‖ →
      (∫ x, logDensity x p ∂gaussianReal 0 1)+δ ≤ (∫ x, logDensity x 0 ∂gaussianReal 0 1) := by
  intro ε hε
  let K : Set V := domain ∩ Metric.closedBall 0 R ∩ {p | ε ≤ ‖p‖}
  let pop (p : V) := ∫ x, logDensity x p ∂gaussianReal 0 1
  have hK : IsCompact K := (isCompact_closedBall (0 : V) R).of_isClosed_subset
    ((domain_closed.inter Metric.isClosed_closedBall).inter (isClosed_le continuous_const continuous_norm))
    (fun _ hp ↦ hp.1.2)
  by_cases hn : K.Nonempty
  · obtain ⟨q,hq,hmax⟩ := hK.exists_isMaxOn hn ((population_continuousOn R hR).mono inter_subset_left)
    have hqne : q ≠ 0 := by
      intro he
      have hh := hq.2
      simp [he] at hh
      linarith
    have hlt : pop q < pop 0 := population_strict hq.1.1 hqne
    refine ⟨pop 0-pop q, sub_pos.mpr hlt, fun p hp hpR hpε ↦ ?_⟩
    have hmem : p ∈ K := ⟨⟨hp, by simpa [Metric.mem_closedBall, dist_zero_right] using hpR⟩,hpε⟩
    have hh : pop p ≤ pop q := hmax hmem
    change pop p + (pop 0-pop q) ≤ pop 0
    linarith
  · refine ⟨1,one_pos,fun p hp hpR hpε ↦ ?_⟩
    exact (hn ⟨p,⟨hp,by simpa [Metric.mem_closedBall, dist_zero_right] using hpR⟩,hpε⟩).elim

theorem consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate 0 := by
  obtain ⟨R,hR,hLoc⟩ := compact_localization sample m hmax
  exact consistent_of_localization_gap sample m hmax R hR hLoc (population_gap R hR)

/-- The sample quadratic coefficient has the correct almost-sure limit
in each fixed direction. The joint gradient argument below supplies
the additional uniform control. -/
theorem directional_hessian_lln {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1)) (h : V) :
    ∀ᵐ ω ∂P, Tendsto (fun n ↦ empiricalMean sample (fun x ↦ hessianQuadratic x h) n ω)
      atTop (𝓝 (-⟪information h,h⟫)) := by
  rw [← hessian_mean h]
  exact sample.empiricalMean_tendsto_ae (by unfold hessianQuadratic; fun_prop)
    (hessian_integrable h)

/-! ## Joint gradient, including the removable seam -/

@[expose] noncomputable def studentResidual (x : ℝ) (p : V) : ℝ :=
  (x-p 0)*Real.exp (-p 1)

@[expose] noncomputable def studentArg (x : ℝ) (p : V) : ℝ :=
  p 2*(studentResidual x p)^2

private theorem logQuot_product_derivative {u : ℝ} (hu : -1 < u) :
    Binet.logQuot u + u*deriv Binet.logQuot u = (1+u)⁻¹ := by
  have he : (fun t : ℝ ↦ t*Binet.logQuot t) = fun t ↦ Real.log (1+t) := by
    funext t
    by_cases ht : t = 0
    · simp [ht]
    · rw [Binet.logQuot_formula ht]
      field_simp
  have h := (hasDerivAt_id u).mul (Binet.logQuot_analytic hu).differentiableAt.hasDerivAt
  have h' := ((hasDerivAt_id u).const_add 1).log (by linarith : 1+u ≠ 0)
  change HasDerivAt (fun t : ℝ ↦ t*Binet.logQuot t) _ u at h
  rw [he] at h
  have hh := h.unique h'
  simpa only [id,one_mul,div_eq_mul_inv,mul_one] using hh

/-- All three likelihood gradient coordinates, defined using the ambient seam.
For feasible parameters this is a within-domain derivative. -/
@[expose] noncomputable def gradientCoord (x : ℝ) (p : V) (i : Fin 3) : ℝ :=
  let z := studentResidual x p
  let u := studentArg x p
  let t := p 2
  ![(1+t)*z*Real.exp (-p 1)/(1+u),
     -1+(1+t)*z^2/(1+u),
     deriv Binet.tRatioExt t-z^2*Binet.logQuot u/2-
       (1+t)*z^4*deriv Binet.logQuot u/2] i

@[expose] noncomputable def coordCLM (i : Fin 3) : V →L[ℝ] ℝ := innerSL ℝ (axis i)

private theorem coordCLM_apply (i : Fin 3) (p : V) : coordCLM i p = p i := axis_inner i p

private theorem coord_deriv (i : Fin 3) (p : V) :
    HasFDerivAt (fun q : V ↦ q i) (coordCLM i) p := by
  simp_rw [← coordCLM_apply i]
  exact (coordCLM i).hasFDerivAt

private theorem residual_deriv (x : ℝ) (p : V) :
    HasFDerivAt (studentResidual x)
      (-(Real.exp (-p 1)) • coordCLM 0 - studentResidual x p • coordCLM 1) p := by
  have h := ((coord_deriv 0 p).const_sub x).mul ((coord_deriv 1 p).neg.exp)
  convert h using 1 <;> first | rfl | (ext q; simp [studentResidual,coordCLM_apply]; ring)

private theorem arg_deriv (x : ℝ) (p : V) :
    HasFDerivAt (studentArg x)
      ((studentResidual x p)^2 • coordCLM 2 +
        (2*p 2*studentResidual x p) • (-(Real.exp (-p 1)) • coordCLM 0 - studentResidual x p • coordCLM 1)) p := by
  have h := (coord_deriv 2 p).mul ((residual_deriv x p).pow 2)
  convert h using 1 <;> first | rfl | (ext q; simp [coordCLM_apply]; ring)

private theorem logDensityExt_deriv_general (x : ℝ) (p : V)
    (ht : -1 < p 2) (hu : -1 < studentArg x p) :
    HasFDerivAt (logDensityExt x)
      (∑ i : Fin 3, gradientCoord x p i • coordCLM i) p := by
  have hq := (Binet.logQuot_analytic hu).differentiableAt.hasDerivAt.comp_hasFDerivAt p (arg_deriv x p)
  have hr := (Binet.tRatioExt_hasDeriv ht).comp_hasFDerivAt p (coord_deriv 2 p)
  have hk := (((coord_deriv 2 p).const_add 1).mul ((residual_deriv x p).pow 2)).mul hq
  have h := (((coord_deriv 1 p).neg.sub_const (Real.log (2*Real.pi)/2)).add hr).sub (hk.const_mul (1/2))
  convert h using 1
  · funext q
    simp [logDensityExt,studentResidual,studentArg,Function.comp_apply]
    ring
  · ext q
    have hden : 1+studentArg x p ≠ 0 := by linarith
    have hprod := logQuot_product_derivative hu
    simp only [Fin.sum_univ_three,smul_apply,
      smul_eq_mul,coordCLM_apply, gradientCoord,Matrix.cons_val_zero,Matrix.cons_val_one,
      Matrix.cons_val_two,add_apply,sub_apply,neg_apply,Pi.mul_apply,Function.comp_apply]
    -- Replace the two nuisance factors by the derivative of the log quotient product.
    have he : deriv Binet.tRatioExt (p 2) = deriv Binet.logQuot (p 2)/2 +
      deriv Binet.seam (2*p 2/(1+p 2))*(2/(1+p 2)^2)-deriv Binet.seam (2*p 2)*2 :=
      Binet.tRatioExt_derivative ht
    rw [← he]
    simp only [Matrix.head_cons, Matrix.tail_cons]
    have hd : (1+studentArg x p)⁻¹ = Binet.logQuot (studentArg x p)+studentArg x p*deriv Binet.logQuot (studentArg x p) := hprod.symm
    simp only [div_eq_mul_inv]
    rw [hd]
    unfold studentArg
    ring

theorem logDensity_gradient_within (x : ℝ) {p : V} (hp : p ∈ domain) :
    HasFDerivWithinAt (logDensity x)
      (∑ i : Fin 3, gradientCoord x p i • coordCLM i) domain p := by
  have ht : -1 < p 2 := by linarith [hp.1]
  have hu : -1 < studentArg x p := by unfold studentArg; nlinarith [mul_nonneg hp.1 (sq_nonneg (studentResidual x p))]
  exact (logDensityExt_deriv_general x p ht hu).hasFDerivWithinAt.congr
    (fun q hq ↦ (logDensityExt_eq x hq).symm) (logDensityExt_eq x hp).symm

/-- The Hessian rows at the normal seam. -/
@[expose] noncomputable def hessianRow (x : ℝ) (i : Fin 3) : V →L[ℝ] ℝ :=
  ![-coordCLM 0 - (2*x) • coordCLM 1 + (x-x^3) • coordCLM 2,
    -(2*x) • coordCLM 0 - (2*x^2) • coordCLM 1 + (x^2-x^4) • coordCLM 2,
    (x-x^3) • coordCLM 0 + (x^2-x^4) • coordCLM 1 +
      (x^4/2-x^6/3) • coordCLM 2] i

theorem gradientCoord_zero (x : ℝ) (i : Fin 3) : gradientCoord x 0 i = score x i := by
  fin_cases i <;>
    simp [gradientCoord,studentResidual,studentArg,score,Binet.logQuot_zero,Binet.logQuot_first.deriv,
      Binet.tRatioExt_first.deriv] <;> ring

theorem gradientCoord_deriv_zero (x : ℝ) (i : Fin 3) :
    HasFDerivAt (fun p ↦ gradientCoord x p i) (hessianRow x i) (0 : V) := by
  have hz := residual_deriv x (0 : V)
  have hu := arg_deriv x (0 : V)
  have hz0 : studentResidual x 0 = x := by simp [studentResidual]
  have hu0 : studentArg x 0 = 0 := by simp [studentArg]
  have hden := (hasDerivAt_inv (by simp [hu0] : 1+studentArg x 0 ≠ 0)).comp_hasFDerivAt 0 (hu.const_add 1)
  have ht := (coord_deriv 2 (0:V)).const_add 1
  have hη := (coord_deriv 1 (0:V)).neg.exp
  have hq : HasDerivAt Binet.logQuot (-1/2) (studentArg x 0) := by rw [hu0]; exact Binet.logQuot_first
  have hq' : HasDerivAt (deriv Binet.logQuot) (2/3) (studentArg x 0) := by rw [hu0]; exact Binet.logQuot_second
  have hr : HasDerivAt (deriv Binet.tRatioExt) 0 ((0:V) 2) := by simpa using Binet.tRatioExt_second
  fin_cases i
  · have h := ((ht.mul hz).mul hη).mul hden
    convert h using 1
    · funext p
      simp [gradientCoord,div_eq_mul_inv]
    · ext p
      simp [hessianRow,coordCLM_apply,hz0,hu0]
      ring
  · have h := ((ht.mul (hz.pow 2)).mul hden).const_add (-1)
    convert h using 1
    · funext p
      simp [gradientCoord,div_eq_mul_inv]
    · ext p
      simp [hessianRow,coordCLM_apply,hz0,hu0]
      ring
  · have h := ((hr.comp_hasFDerivAt 0 (coord_deriv 2 0)).sub
      (((hz.pow 2).mul (hq.comp_hasFDerivAt 0 hu)).const_mul (1/2))).sub
      (((ht.mul (hz.pow 4)).mul (hq'.comp_hasFDerivAt 0 hu)).const_mul (1/2))
    convert h using 1
    · funext p
      simp [gradientCoord]
      ring
    · ext p
      simp [hessianRow,coordCLM_apply,hz0,hu0,Binet.logQuot_zero,Binet.logQuot_first.deriv]
      ring

private theorem scalar_diff_bound {f : ℝ → ℝ} {S : Set ℝ}
    (hS : IsCompact S) (hc : ContinuousOn f S) (hd : DifferentiableAt ℝ f 0) :
    ∃ C ≥ (0:ℝ), ∀ u ∈ S, |f u-f 0| ≤ C * |u| := by
  have hcont : ContinuousOn (dslope f 0) S := by
    intro u hu
    by_cases he : u = 0
    · subst u
      exact (continuousAt_dslope_same.mpr hd).continuousWithinAt
    · exact (continuousWithinAt_dslope_of_ne he).mpr (hc u hu)
  obtain ⟨M,hM⟩ := (hS.image_of_continuousOn hcont).isBounded.exists_norm_le
  refine ⟨|M|,abs_nonneg _,fun u hu ↦ ?_⟩
  by_cases h : u = 0
  · simp [h]
  have hh := (hM _ ⟨u,hu,rfl⟩).trans (le_abs_self M)
  rw [dslope_of_ne _ h,slope_def_field,sub_zero,Real.norm_eq_abs,abs_div] at hh
  exact (div_le_iff₀ (abs_pos.mpr h)).mp hh

private theorem logQuot_cont {u : ℝ} (hu : -1 < u) :
    ContinuousAt Binet.logQuot u := (Binet.logQuot_analytic hu).continuousAt

private theorem logQuotDeriv_cont {u : ℝ} (hu : -1 < u) :
    ContinuousAt (deriv Binet.logQuot) u := (Binet.logQuot_analytic hu).deriv.continuousAt

private theorem ratioDeriv_cont {u : ℝ} (hu : -1 < u) :
    ContinuousAt (deriv Binet.tRatioExt) u := by
  have he : deriv Binet.tRatioExt =ᶠ[𝓝 u] fun t ↦ deriv Binet.logQuot t/2 +
      deriv Binet.seam (2*t/(1+t))*(2/(1+t)^2)-deriv Binet.seam (2*t)*2 := by
    filter_upwards [Ioi_mem_nhds hu] with t ht
    exact Binet.tRatioExt_derivative ht
  apply ContinuousAt.congr _ he.symm
  have h1 : ContinuousAt (fun t : ℝ ↦ 2*t/(1+t)) u := by fun_prop (disch := linarith)
  have h2 : ContinuousAt (fun t : ℝ ↦ 2*t) u := by fun_prop
  have h3 : ContinuousAt (fun t : ℝ ↦ 2/(1+t)^2) u := by fun_prop (disch := exact pow_ne_zero _ (by linarith))
  exact (((logQuotDeriv_cont hu).div_const 2).add
    (((Binet.seam_hasDeriv_deriv _).continuousAt.comp h1).mul h3)).sub
    (((Binet.seam_hasDeriv_deriv _).continuousAt.comp h2).mul continuousAt_const)

private theorem logQuot_global_diff :
    ∃ C ≥ (0:ℝ), ∀ u ≥ 0, |Binet.logQuot u-Binet.logQuot 0| ≤ C * |u| := by
  obtain ⟨C,hC,h⟩ := scalar_diff_bound (S := Icc 0 1) isCompact_Icc
    (fun u hu ↦ (logQuot_cont (by linarith [hu.1])).continuousWithinAt)
    Binet.logQuot_first.differentiableAt
  refine ⟨max C 1,le_trans hC (le_max_left _ _),fun u hu ↦ ?_⟩
  by_cases hsmall : u ≤ 1
  · exact (h u ⟨hu,hsmall⟩).trans (mul_le_mul_of_nonneg_right (le_max_left _ _) (abs_nonneg _))
  · have hq := logQuot_bounds hu
    rw [Binet.logQuot_zero,abs_of_nonpos (by linarith [hq.2]),abs_of_nonneg hu]
    have hh := mul_le_mul_of_nonneg_right (le_max_right C 1) hu
    linarith [hq.1]

private theorem logQuotDeriv_global_diff :
    ∃ C ≥ (0:ℝ), ∀ u ≥ 0, |deriv Binet.logQuot u-deriv Binet.logQuot 0| ≤ C * |u| := by
  obtain ⟨C,hC,h⟩ := scalar_diff_bound (S := Icc 0 1) isCompact_Icc
    (fun u hu ↦ (logQuotDeriv_cont (by linarith [hu.1])).continuousWithinAt)
    Binet.logQuot_second.differentiableAt
  refine ⟨max C 3,le_trans hC (le_max_left _ _),fun u hu ↦ ?_⟩
  by_cases hsmall : u ≤ 1
  · exact (h u ⟨hu,hsmall⟩).trans (mul_le_mul_of_nonneg_right (le_max_left _ _) (abs_nonneg _))
  have h₁ : 1 < u := lt_of_not_ge hsmall
  have hq := logQuot_bounds hu
  have he := logQuot_product_derivative (by linarith : -1 < u)
  have hnum : |(1+u)⁻¹ - Binet.logQuot u| ≤ 2 := by
    have hi : 0 ≤ (1+u)⁻¹ := by positivity
    have hil : (1+u)⁻¹ ≤ 1 := inv_le_one_of_one_le₀ (by linarith)
    rw [abs_le]
    constructor <;> linarith [hq.1,hq.2]
  have hd : deriv Binet.logQuot u = ((1+u)⁻¹-Binet.logQuot u)/u := by
    apply (eq_div_iff (by linarith : u ≠ 0)).mpr
    linarith [mul_comm u (deriv Binet.logQuot u)]
  rw [Binet.logQuot_first.deriv,hd]
  calc
    _ ≤ |((1+u)⁻¹-Binet.logQuot u)/u|+|-1/2| := abs_sub _ _
    _ ≤ 2+1/2 := by
      rw [abs_div,abs_of_pos (by linarith : 0 < u)]
      have hh : |(1+u)⁻¹-Binet.logQuot u|/u ≤ 2 :=
        (div_le_iff₀ (by linarith : 0 < u)).mpr (by linarith)
      norm_num
      linarith
    _ ≤ max C 3*|u| := by
      rw [abs_of_nonneg hu]
      have hmul := mul_le_mul_of_nonneg_right (le_max_right C (3:ℝ)) hu
      linarith

private theorem ratioDeriv_diff :
    ∃ C ≥ (0:ℝ), ∀ u ∈ Icc 0 1, |deriv Binet.tRatioExt u-deriv Binet.tRatioExt 0| ≤ C * |u| :=
  scalar_diff_bound isCompact_Icc
    (fun u hu ↦ (ratioDeriv_cont (by linarith [hu.1])).continuousWithinAt)
    Binet.tRatioExt_second.differentiableAt

private theorem exp_diff :
    ∃ C ≥ (0:ℝ), ∀ u ∈ Icc (-1) 1, |Real.exp u-Real.exp 0| ≤ C * |u| :=
  scalar_diff_bound isCompact_Icc Real.continuous_exp.continuousOn
    (Real.hasDerivAt_exp 0).differentiableAt

/-- Polynomial radial Lipschitz envelope on the feasible unit ball.
It bounds both the value at zero and the increment divided by the radius. -/
private def RadialBound (f : ℝ → V → ℝ) : Prop :=
  ∃ C ≥ (0:ℝ), ∃ k : ℕ, ∀ x : ℝ, ∀ p : V, p ∈ domain → ‖p‖ ≤ 1 →
    |f x 0| ≤ C*(1+x^2)^k ∧ |f x p-f x 0| ≤ C*(1+x^2)^k*‖p‖

private theorem RadialBound.const (a : ℝ) : RadialBound (fun _ _ ↦ a) := by
  refine ⟨|a|,abs_nonneg _,0,fun x p hp hn ↦ ?_⟩
  simp
  positivity

private theorem RadialBound.obs : RadialBound (fun x _ ↦ x) := by
  refine ⟨1,zero_le_one,1,fun x p hp hn ↦ ?_⟩
  have hx : |x| ≤ 1+x^2 := by
    rw [abs_le]
    constructor <;> nlinarith [sq_nonneg (x-1),sq_nonneg (x+1)]
  simp only [one_mul,pow_one,sub_self,abs_zero]
  exact ⟨hx,by positivity⟩

private theorem RadialBound.coord (i : Fin 3) : RadialBound (fun _ p ↦ p i) := by
  refine ⟨1,zero_le_one,0,fun x p hp hn ↦ ?_⟩
  simp only [pow_zero,one_mul,PiLp.zero_apply,abs_zero,zero_le_one,sub_zero,true_and]
  exact PiLp.norm_apply_le p i

private theorem RadialBound.add {f g : ℝ → V → ℝ} (hf : RadialBound f) (hg : RadialBound g) :
    RadialBound (fun x p ↦ f x p+g x p) := by
  obtain ⟨C,hC,k,hf⟩ := hf
  obtain ⟨D,hD,l,hg⟩ := hg
  refine ⟨C+D,add_nonneg hC hD,k+l, fun x p hp hn ↦ ?_⟩
  have hb : 1 ≤ 1+x^2 := by nlinarith [sq_nonneg x]
  have hk : (1+x^2)^k ≤ (1+x^2)^(k+l) := pow_le_pow_right₀ hb (by omega)
  have hl : (1+x^2)^l ≤ (1+x^2)^(k+l) := pow_le_pow_right₀ hb (by omega)
  have hC' := mul_le_mul_of_nonneg_left hk hC
  have hD' := mul_le_mul_of_nonneg_left hl hD
  refine ⟨(abs_add_le _ _).trans ?_,?_⟩
  · have h₁ := (hf x p hp hn).1.trans hC'
    have h₂ := (hg x p hp hn).1.trans hD'
    linarith [add_mul C D ((1+x^2)^(k+l))]
  · rw [show f x p+g x p-(f x 0+g x 0) = (f x p-f x 0)+(g x p-g x 0) by ring]
    refine (abs_add_le _ _).trans ?_
    have h₁ := (hf x p hp hn).2.trans (mul_le_mul_of_nonneg_right hC' (norm_nonneg p))
    have h₂ := (hg x p hp hn).2.trans (mul_le_mul_of_nonneg_right hD' (norm_nonneg p))
    linarith [show (C+D)*(1+x^2)^(k+l)*‖p‖ =
      C*(1+x^2)^(k+l)*‖p‖+D*(1+x^2)^(k+l)*‖p‖ by ring]

private theorem RadialBound.neg {f : ℝ → V → ℝ} (hf : RadialBound f) :
    RadialBound (fun x p ↦ -f x p) := by
  obtain ⟨C,hC,k,hf⟩ := hf
  refine ⟨C,hC,k,fun x p hp hn ↦ ?_⟩
  simpa only [abs_neg,neg_sub_neg,abs_sub_comm] using hf x p hp hn

private theorem RadialBound.sub {f g : ℝ → V → ℝ} (hf : RadialBound f) (hg : RadialBound g) :
    RadialBound (fun x p ↦ f x p-g x p) := by
  simpa only [sub_eq_add_neg] using hf.add hg.neg

private theorem RadialBound.mul {f g : ℝ → V → ℝ} (hf : RadialBound f) (hg : RadialBound g) :
    RadialBound (fun x p ↦ f x p*g x p) := by
  obtain ⟨C,hC,k,hf⟩ := hf
  obtain ⟨D,hD,l,hg⟩ := hg
  refine ⟨3*C*D,by positivity,k+l,fun x p hp hn ↦ ?_⟩
  let A := C*(1+x^2)^k
  let B := D*(1+x^2)^l
  have hA : 0 ≤ A := by dsimp [A]; positivity
  have hB : 0 ≤ B := by dsimp [B]; positivity
  have hfa : |f x 0| ≤ A := (hf x p hp hn).1
  have hga : |g x 0| ≤ B := (hg x p hp hn).1
  have hfd : |f x p-f x 0| ≤ A*‖p‖ := (hf x p hp hn).2
  have hgd : |g x p-g x 0| ≤ B*‖p‖ := (hg x p hp hn).2
  have hgp : |g x p| ≤ 2*B := by
    have ht := abs_add_le (g x p-g x 0) (g x 0)
    rw [sub_add_cancel] at ht
    nlinarith [mul_le_mul_of_nonneg_left hn hB]
  have he : 3*C*D*(1+x^2)^(k+l) = 3*A*B := by dsimp [A,B]; rw [pow_add]; ring
  rw [he]
  constructor
  · rw [abs_mul]
    have hh := mul_le_mul hfa hga (abs_nonneg _) hA
    nlinarith [mul_nonneg hA hB]
  · rw [show f x p*g x p-f x 0*g x 0 = (f x p-f x 0)*g x p+f x 0*(g x p-g x 0) by ring]
    refine (abs_add_le _ _).trans ?_
    rw [abs_mul,abs_mul]
    have h₁ := mul_le_mul hfd hgp (abs_nonneg _) (mul_nonneg hA (norm_nonneg _))
    have h₂ := mul_le_mul hfa hgd (abs_nonneg _) hA
    linarith only [h₁,h₂, show A*‖p‖*(2*B)+A*(B*‖p‖)=3*A*B*‖p‖ by ring]

private theorem RadialBound.pow {f : ℝ → V → ℝ} (hf : RadialBound f) (n : ℕ) :
    RadialBound (fun x p ↦ f x p ^ n) := by
  induction n with
  | zero => simpa using RadialBound.const 1
  | succ n ih => simpa only [pow_succ] using ih.mul hf

private theorem RadialBound.comp_zero {f : ℝ → V → ℝ} (hf : RadialBound f)
    {q : ℝ → ℝ} {S : Set ℝ} (hz : ∀ x, f x 0 = 0)
    (hS : ∀ x p, p ∈ domain → ‖p‖ ≤ 1 → f x p ∈ S)
    (h : ∃ D ≥ (0:ℝ), ∀ u ∈ S, |q u-q 0| ≤ D * |u|) :
    RadialBound (fun x p ↦ q (f x p)) := by
  obtain ⟨C,hC,k,hf⟩ := hf
  obtain ⟨D,hD,h⟩ := h
  refine ⟨|q 0| + D*C,by positivity,k,fun x p hp hn ↦ ?_⟩
  have hb : 1 ≤ (1+x^2)^k := one_le_pow₀ (by nlinarith [sq_nonneg x])
  have hq : |q 0| ≤ (|q 0| + D*C)*(1+x^2)^k := by
    exact (le_add_of_nonneg_right (mul_nonneg hD hC)).trans
      (le_mul_of_one_le_right (by positivity) hb)
  dsimp only
  rw [hz]
  refine ⟨hq,(h _ (hS x p hp hn)).trans ?_⟩
  have hh := (hf x p hp hn).2
  rw [hz,sub_zero] at hh
  have hh' := mul_le_mul_of_nonneg_left hh hD
  have hpos := mul_nonneg (abs_nonneg (q 0)) (mul_nonneg (by positivity : 0 ≤ (1+x^2)^k) (norm_nonneg p))
  linarith only [hh',hpos,show (|q 0| + D*C)*(1+x^2)^k*‖p‖ =
    D*(C*(1+x^2)^k*‖p‖)+|q 0| * ((1+x^2)^k*‖p‖) by ring]

private theorem radial_exp : RadialBound (fun _ p ↦ Real.exp (-p 1)) :=
  (RadialBound.coord 1).neg.comp_zero (by simp)
    (fun x p hp hn ↦ by
      have h := (PiLp.norm_apply_le p 1).trans hn
      exact ⟨by linarith [(abs_le.mp h).2],by linarith [(abs_le.mp h).1]⟩) exp_diff

private theorem radial_residual : RadialBound studentResidual :=
  (RadialBound.obs.sub (RadialBound.coord 0)).mul radial_exp

private theorem radial_arg : RadialBound studentArg :=
  (RadialBound.coord 2).mul (radial_residual.pow 2)

private theorem radial_grad (i : Fin 3) : RadialBound (fun x p ↦ gradientCoord x p i) := by
  have hu : ∀ x p, p ∈ domain → ‖p‖ ≤ 1 → studentArg x p ∈ Ici (0:ℝ) :=
    fun x p hp _ ↦ mul_nonneg hp.1 (sq_nonneg _)
  have hz : ∀ x, studentArg x 0 = 0 := by simp [studentArg]
  have hq := radial_arg.comp_zero hz hu logQuot_global_diff
  have hq' := radial_arg.comp_zero hz hu logQuotDeriv_global_diff
  have hr := (RadialBound.coord 2).comp_zero (by simp)
    (fun x p hp hn ↦ hp) ratioDeriv_diff
  have hinv : RadialBound (fun x p ↦ (1+studentArg x p)⁻¹) := by
    apply radial_arg.comp_zero (q := fun u ↦ (1+u)⁻¹) hz hu
    refine ⟨1,zero_le_one,fun u hu ↦ ?_⟩
    have hpos : 0 < 1+u := by linarith [show 0 ≤ u from hu]
    simp only [add_zero,inv_one,one_mul]
    have he : (1+u)⁻¹-1 = -u/(1+u) := by field_simp; ring
    rw [he,abs_div,abs_neg,abs_of_pos hpos]
    exact div_le_self (abs_nonneg _) (by linarith [show 0 ≤ u from hu])
  have hT := (RadialBound.const 1).add (RadialBound.coord 2)
  fin_cases i
  · simpa [gradientCoord,div_eq_mul_inv] using ((hT.mul radial_residual).mul radial_exp).mul hinv
  · simpa [gradientCoord,div_eq_mul_inv] using (RadialBound.const (-1)).add ((hT.mul (radial_residual.pow 2)).mul hinv)
  · simpa [gradientCoord,div_eq_mul_inv] using
      (hr.sub (((radial_residual.pow 2).mul hq).mul (RadialBound.const 2⁻¹))).sub
        ((((hT.mul (radial_residual.pow 4)).mul hq').mul (RadialBound.const 2⁻¹)))

private theorem radial_row (i : Fin 3) : RadialBound (fun x p ↦ hessianRow x i p) := by
  have hX := RadialBound.obs
  have h2 := (RadialBound.const 2).mul hX
  have h22 := (RadialBound.const 2).mul (hX.pow 2)
  have h13 := hX.sub (hX.pow 3)
  have h24 := (hX.pow 2).sub (hX.pow 4)
  have h46 := ((hX.pow 4).mul (RadialBound.const 2⁻¹)).sub
    ((hX.pow 6).mul (RadialBound.const 3⁻¹))
  have h0 := RadialBound.coord 0
  have h1 := RadialBound.coord 1
  have ht := RadialBound.coord 2
  fin_cases i
  · simpa [hessianRow,coordCLM_apply] using
      (h0.neg.sub (h2.mul h1)).add (h13.mul ht)
  · simpa [hessianRow,coordCLM_apply] using
      ((h2.neg.mul h0).sub (h22.mul h1)).add (h24.mul ht)
  · simpa [hessianRow,coordCLM_apply,div_eq_mul_inv] using
      ((h13.mul h0).add (h24.mul h1)).add (h46.mul ht)

private theorem powerEnvelope_integrable (k : ℕ) :
    Integrable (fun x : ℝ ↦ (1+x^2)^k) (gaussianReal 0 1) := by
  refine (((integrable_const (1:ℝ)).add (gaussian_power_integrable (2*k))).const_mul
    ((2:ℝ)^k)).mono' (by fun_prop) (ae_of_all _ fun x ↦ ?_)
  rw [Real.norm_of_nonneg (by positivity)]
  change (1+x^2)^k ≤ (2:ℝ)^k*(1+x^(2*k))
  rw [pow_mul]
  by_cases h : x^2 ≤ 1
  · have h1 := pow_le_pow_left₀ (by positivity : 0 ≤ 1+x^2) (by linarith : 1+x^2 ≤ 2) k
    exact h1.trans (le_mul_of_one_le_right (by positivity) (le_add_of_nonneg_right (by positivity : 0 ≤ (x^2)^k)))
  · have h1 := pow_le_pow_left₀ (by positivity : 0 ≤ 1+x^2) (by linarith : 1+x^2 ≤ 2*x^2) k
    rw [mul_pow] at h1
    exact h1.trans (mul_le_mul_of_nonneg_left (le_add_of_nonneg_left zero_le_one) (by positivity))

private theorem gradient_joint_continuousAt (x : ℝ) {p : V} (hp : p ∈ domain) (i : Fin 3) :
    ContinuousAt (fun q : ℝ × V ↦ gradientCoord q.1 q.2 i) (x,p) := by
  have ht : ContinuousAt (fun q : ℝ × V ↦ q.2 2) (x,p) := by fun_prop
  have hz : ContinuousAt (fun q : ℝ × V ↦ studentResidual q.1 q.2) (x,p) := by
    unfold studentResidual
    fun_prop
  have hu : ContinuousAt (fun q : ℝ × V ↦ studentArg q.1 q.2) (x,p) := by
    exact ht.mul (hz.pow 2)
  have heta : ContinuousAt (fun q : ℝ × V ↦ Real.exp (-q.2 1)) (x,p) := by fun_prop
  have hnon : 0 ≤ studentArg x p := mul_nonneg hp.1 (sq_nonneg _)
  have hden : 1+studentArg x p ≠ 0 := by linarith
  have hq := (logQuot_cont (by linarith : -1 < studentArg x p)).comp' (f := fun q : ℝ × V ↦ studentArg q.1 q.2) (x := (x,p)) hu
  have hq' := (logQuotDeriv_cont (by linarith : -1 < studentArg x p)).comp' (f := fun q : ℝ × V ↦ studentArg q.1 q.2) (x := (x,p)) hu
  have hr := (ratioDeriv_cont (by linarith [hp.1] : -1 < p 2)).comp' (f := fun q : ℝ × V ↦ q.2 2) (x := (x,p)) ht
  fin_cases i
  · change ContinuousAt (fun q : ℝ × V ↦ (1+q.2 2)*studentResidual q.1 q.2*
      Real.exp (-q.2 1)/(1+studentArg q.1 q.2)) (x,p)
    exact ((ht.const_add 1).mul hz |>.mul heta).div (hu.const_add 1) hden
  · change ContinuousAt (fun q : ℝ × V ↦ -1+(1+q.2 2)*studentResidual q.1 q.2^2/
      (1+studentArg q.1 q.2)) (x,p)
    exact (((ht.const_add 1).mul (hz.pow 2)).div (hu.const_add 1) hden).const_add (-1)
  · change ContinuousAt (fun q : ℝ × V ↦ deriv Binet.tRatioExt (q.2 2) -
      studentResidual q.1 q.2^2*Binet.logQuot (studentArg q.1 q.2)/2 -
      (1+q.2 2)*studentResidual q.1 q.2^4*deriv Binet.logQuot (studentArg q.1 q.2)/2) (x,p)
    exact (hr.sub (((hz.pow 2).mul hq).div_const 2)).sub
      ((((ht.const_add 1).mul (hz.pow 4)).mul hq').div_const 2)

private theorem gradient_continuousOn (x : ℝ) (i : Fin 3) :
    ContinuousOn (fun p ↦ gradientCoord x p i) domain := by
  intro p hp
  have hc : ContinuousAt (fun q : V ↦ (x,q)) p := by fun_prop
  exact ((gradient_joint_continuousAt x hp i).comp' (f := fun q : V ↦ (x,q)) (x := p) hc).continuousWithinAt

private theorem gradient_observation_continuous {p : V} (hp : p ∈ domain) (i : Fin 3) :
    Continuous (fun x ↦ gradientCoord x p i) := by
  apply continuous_iff_continuousAt.mpr
  intro x
  have hc : ContinuousAt (fun y : ℝ ↦ (y,p)) x := by fun_prop
  exact (gradient_joint_continuousAt x hp i).comp' (f := fun y : ℝ ↦ (y,p)) (x := x) hc

private theorem hessianRow_continuous (i : Fin 3) : Continuous (fun x ↦ hessianRow x i) := by
  fin_cases i <;> simp [hessianRow] <;> fun_prop

private theorem hessianRow_integrable (i : Fin 3) :
    Integrable (fun x ↦ hessianRow x i) (gaussianReal 0 1) := by
  have ix : Integrable (fun x : ℝ ↦ x) (gaussianReal 0 1) := by
    simpa using gaussian_power_integrable 1
  have i2 := ix.const_mul 2
  have i22 := (gaussian_power_integrable 2).const_mul 2
  have i13 := ix.sub (gaussian_power_integrable 3)
  have i24 := (gaussian_power_integrable 2).sub (gaussian_power_integrable 4)
  have i46 := ((gaussian_power_integrable 4).div_const 2).sub ((gaussian_power_integrable 6).div_const 3)
  fin_cases i
  · exact ((integrable_const (-coordCLM 0)).sub (i2.smul_const (coordCLM 1))).add (i13.smul_const (coordCLM 2))
  · exact (((i2.neg).smul_const (coordCLM 0)).sub (i22.smul_const (coordCLM 1))).add (i24.smul_const (coordCLM 2))
  · exact ((i13.smul_const (coordCLM 0)).add (i24.smul_const (coordCLM 1))).add (i46.smul_const (coordCLM 2))

private theorem axis_eq_single (i : Fin 3) : axis i = EuclideanSpace.single i 1 := by
  apply ext_inner_right ℝ
  intro v
  rw [axis_inner,EuclideanSpace.inner_single_left]
  simp

theorem hessianRow_mean (i : Fin 3) :
    (∫ x, hessianRow x i ∂gaussianReal 0 1) = -(coordCLM i).comp information := by
  ext p
  let E : (V →L[ℝ] ℝ) →L[ℝ] ℝ := ContinuousLinearMap.apply ℝ ℝ p
  change E (∫ x, hessianRow x i ∂gaussianReal 0 1) = _
  rw [← E.integral_comp_comm (hessianRow_integrable i)]
  have he (x : ℝ) : E (hessianRow x i) =
    (hessianQuadratic x (p+axis i)-hessianQuadratic x (p-axis i))/4 := by
    change hessianRow x i p = _
    fin_cases i <;> simp [hessianRow,hessianQuadratic,coordCLM_apply,axis_eq_single,PiLp.add_apply,PiLp.sub_apply ] <;> ring
  simp_rw [he]
  rw [integral_div,integral_sub (hessian_integrable _) (hessian_integrable _),
    hessian_mean,hessian_mean]
  change (-⟪information (p+axis i),p+axis i⟫ - -⟪information (p-axis i),p-axis i⟫)/4 =
    -(coordCLM i (information p))
  rw [coordCLM_apply,← axis_inner i (information p),real_inner_comm (information p) (axis i)]
  rw [information_inner,information_inner,information_inner]
  fin_cases i <;> simp [axis_eq_single,PiLp.add_apply,PiLp.sub_apply ] <;> ring

/-- A removable first-order gradient remainder, continuous even at the
normal truth by differentiability there. -/
private noncomputable def gradRem (i : Fin 3) (x : ℝ) (p : V) : ℝ :=
  (gradientCoord x p i-score x i-hessianRow x i p)/‖p‖

private theorem gradRem_zero (i : Fin 3) (x : ℝ) : gradRem i x 0 = 0 := by simp [gradRem]

private theorem gradRem_continuousOn (i : Fin 3) (x : ℝ) :
    ContinuousOn (gradRem i x) domain := by
  intro p hp
  by_cases h : p = 0
  · subst p
    apply ContinuousAt.continuousWithinAt
    rw [ContinuousAt,gradRem_zero,tendsto_zero_iff_norm_tendsto_zero]
    have hd := hasFDerivAt_iff_tendsto.mp (gradientCoord_deriv_zero x i)
    simpa [gradRem,gradientCoord_zero,Real.norm_eq_abs,abs_div,abs_of_nonneg (norm_nonneg _),
      div_eq_mul_inv,mul_comm] using hd
  · apply ContinuousWithinAt.div
    · exact (((gradient_continuousOn x i p hp).sub continuousWithinAt_const).sub
        (hessianRow x i).continuous.continuousWithinAt)
    · exact continuous_norm.continuousWithinAt
    · exact norm_ne_zero_iff.mpr h

private theorem gradRem_measurable (i : Fin 3) {p : V} (hp : p ∈ domain) :
    Measurable (fun x ↦ gradRem i x p) := by
  have hs : Continuous (fun x ↦ score x i) :=
    (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) i).comp score_continuous
  have hh : Continuous (fun x ↦ hessianRow x i p) :=
    (ContinuousLinearMap.apply ℝ ℝ p).continuous.comp (hessianRow_continuous i)
  exact ((((gradient_observation_continuous hp i).sub hs).sub hh).div_const ‖p‖).measurable

private theorem gradRem_envelope (i : Fin 3) :
    ∃ C ≥ (0:ℝ), ∃ k : ℕ, ∀ x p, p ∈ domain → ‖p‖ ≤ 1 →
      |gradRem i x p| ≤ C*(1+x^2)^k := by
  obtain ⟨C,hC,k,h⟩ := (radial_grad i).sub (radial_row i)
  refine ⟨C,hC,k,fun x p hp hn ↦ ?_⟩
  by_cases he : p = 0
  · simp [he,gradRem_zero]
    positivity
  have hh := (h x p hp hn).2
  simp only [map_zero,sub_zero,gradientCoord_zero] at hh
  rw [gradRem,abs_div,abs_of_nonneg (norm_nonneg _)]
  apply (div_le_iff₀ (norm_pos_iff.mpr he)).mpr
  simpa only [sub_right_comm] using hh

private theorem gradient_component_event {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1))
    (i : Fin 3) {ε : ℝ} (hε : 0 < ε) :
    ∃ r > (0:ℝ), r ≤ 1 ∧ ∃ G : ℕ → Set Ω,
      Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w ∈ G n → ∀ p : V, p ∈ domain → ‖p‖ ≤ r →
        |empiricalMean sample (fun x ↦ gradientCoord x p i) n w -
          empiricalMean sample (fun x ↦ score x i) n w + information p i| ≤ ε*‖p‖ := by
  let K := domain ∩ Metric.closedBall (0:V) 1
  have hK : IsCompact K := (isCompact_closedBall (0:V) 1).of_isClosed_subset
    (domain_closed.inter Metric.isClosed_closedBall) inter_subset_right
  let : CompactSpace K := isCompact_iff_compactSpace.mp hK
  let : Nonempty K := ⟨⟨0,truth_mem,Metric.mem_closedBall_self zero_le_one⟩⟩
  let z : K := ⟨0,truth_mem,Metric.mem_closedBall_self zero_le_one⟩
  let v (x : ℝ) : C(K,ℝ) :=
    ⟨fun p ↦ gradRem i x p, (gradRem_continuousOn i x).comp_continuous continuous_subtype_val (fun p ↦ p.2.1)⟩
  have hv : Measurable v := ContinuousMap.measurable_iff_eval.mpr (fun p ↦ gradRem_measurable i p.2.1)
  obtain ⟨C,hC,k,hbound⟩ := gradRem_envelope i
  have hvi : Integrable v (gaussianReal 0 1) :=
    ((powerEnvelope_integrable k).const_mul C).mono' hv.aestronglyMeasurable
      (ae_of_all _ fun x ↦ (ContinuousMap.norm_le (v x) (by positivity)).mpr fun p ↦
        hbound x p p.2.1 (by simpa [Metric.mem_closedBall,dist_zero_right] using p.2.2))
  let W : C(K,ℝ) := ∫ x, v x ∂gaussianReal 0 1
  have hW (p : K) : W p = ∫ x, gradRem i x p ∂gaussianReal 0 1 :=
    ((ContinuousMap.evalCLM ℝ p).integral_comp_comm hvi).symm
  have hW0 : W z = 0 := by rw [hW]; simp [z,gradRem_zero]
  obtain ⟨δ,hδ,hnear⟩ := Metric.continuousAt_iff.mp W.continuous.continuousAt
    (ε/3) (by positivity : 0 < ε/3)
  let r := min 1 (δ/2)
  have hr : 0 < r := lt_min one_pos (by positivity)
  let H (x : ℝ) := hessianRow x i
  let J : V →L[ℝ] ℝ := ∫ x, H x ∂gaussianReal 0 1
  have hJ : J = -(coordCLM i).comp information := hessianRow_mean i
  have hHm : Measurable H := (hessianRow_continuous i).measurable
  have hHi : Integrable H (gaussianReal 0 1) := hessianRow_integrable i
  let G (n : ℕ) : Set Ω :=
    {w | ‖empiricalMean sample v n w-W‖ < ε/3} ∩
      {w | ‖empiricalMean sample H n w-J‖ < ε/3}
  have mm {F : Type} [NormedAddCommGroup F] [NormedSpace ℝ F] [MeasurableSpace F]
      [BorelSpace F] [SecondCountableTopology F] {f : ℝ → F}
      (hf : Measurable f) (n : ℕ) : AEMeasurable (empiricalMean sample f n) P := by
    unfold empiricalMean
    exact (Finset.aemeasurable_fun_sum _ fun j _ ↦ hf.comp_aemeasurable
      (sample.law j).aemeasurable).const_smul (n:ℝ)⁻¹
  have hmG (n : ℕ) : NullMeasurableSet (G n) P :=
    (nullMeasurableSet_lt ((mm hv n).sub_const _).norm aemeasurable_const).inter
      (nullMeasurableSet_lt ((mm hHm n).sub_const _).norm aemeasurable_const)
  have hev : ∀ᵐ w ∂P, ∀ᶠ n in atTop, w ∈ G n := by
    filter_upwards [sample.empiricalMean_tendsto_ae hv hvi,
      sample.empiricalMean_tendsto_ae hHm hHi] with w hvw hHw
    filter_upwards [Metric.tendsto_nhds.mp hvw (ε/3) (by positivity),
      Metric.tendsto_nhds.mp hHw (ε/3) (by positivity)] with n h1 h2
    exact ⟨by simpa [dist_eq_norm,W] using h1,by simpa [dist_eq_norm,J] using h2⟩
  refine ⟨r,hr,min_le_left _ _,G,nullEvent_failure hmG hev,?_⟩
  intro n w hw p hp hpR
  by_cases hp0 : p = 0
  · simp [hp0,gradientCoord_zero]
  let p' : K := ⟨p,hp,by
    rw [Metric.mem_closedBall,dist_zero_right]
    exact hpR.trans (min_le_left _ _)⟩
  have hnear' : dist p' z < δ := by
    change dist p (0:V) < δ
    rw [dist_zero_right]
    exact hpR.trans_lt ((min_le_right _ _).trans_lt (by linarith))
  have hpop := hnear hnear'
  rw [hW0,dist_zero_right] at hpop
  have hV : ‖empiricalMean sample v n w-W‖ < ε/3 := hw.1
  have hE : ‖(empiricalMean sample v n w-W) p'‖ < ε/3 :=
    (ContinuousMap.norm_coe_le_norm _ p').trans_lt hV
  have he : (empiricalMean sample v n w-W) p' =
      empiricalMean sample (fun x ↦ gradRem i x p) n w-W p' := by
    let E : C(K,ℝ) →L[ℝ] ℝ := ContinuousMap.evalCLM ℝ p'
    change E (empiricalMean sample v n w-W) = _
    simp only [empiricalMean,map_sub,map_smul,map_sum]
    rfl
  rw [he] at hE
  have hRem : |empiricalMean sample (fun x ↦ gradRem i x p) n w| ≤ 2*ε/3 := by
    rw [Real.norm_eq_abs] at hE hpop
    have hh := abs_add_le
      (empiricalMean sample (fun x ↦ gradRem i x p) n w-W p') (W p')
    rw [sub_add_cancel] at hh
    linarith
  have hRow : |(empiricalMean sample H n w-J) p| ≤ ε/3*‖p‖ := by
    rw [← Real.norm_eq_abs]
    exact ((empiricalMean sample H n w-J).le_opNorm p).trans
      (mul_le_mul_of_nonneg_right (le_of_lt hw.2) (norm_nonneg p))
  have hlin : empiricalMean sample (fun x ↦ gradientCoord x p i) n w -
      empiricalMean sample (fun x ↦ score x i) n w - (empiricalMean sample H n w) p =
      ‖p‖*empiricalMean sample (fun x ↦ gradRem i x p) n w := by
    have hh : ∀ x : ℝ, gradientCoord x p i-score x i-H x p = ‖p‖*gradRem i x p := by
      intro x
      unfold gradRem H
      field_simp [norm_ne_zero_iff.mpr hp0]
    have he := congrArg (fun f : ℝ → ℝ ↦ empiricalMean sample f n w) (funext hh)
    change empiricalMean sample (fun x ↦ gradientCoord x p i-score x i-H x p) n w =
      empiricalMean sample (fun x ↦ ‖p‖*gradRem i x p) n w at he
    rw [empirical_weight] at he
    rw [← he]
    simp [empiricalMean,Finset.sum_sub_distrib,smul_eq_mul,mul_sub]
  have hR' : |empiricalMean sample (fun x ↦ gradientCoord x p i) n w -
      empiricalMean sample (fun x ↦ score x i) n w - (empiricalMean sample H n w) p| ≤
        (2*ε/3)*‖p‖ := by
    rw [hlin,abs_mul,abs_of_nonneg (norm_nonneg p),mul_comm ‖p‖]
    exact mul_le_mul_of_nonneg_right hRem (norm_nonneg p)
  have heJ : J p = -information p i := by rw [hJ]; simp [coordCLM_apply]
  have hsum := abs_add_le
    (empiricalMean sample (fun x ↦ gradientCoord x p i) n w -
      empiricalMean sample (fun x ↦ score x i) n w - (empiricalMean sample H n w) p)
    ((empiricalMean sample H n w-J) p)
  simp only [sub_apply,heJ] at hsum hRow
  rw [show empiricalMean sample (fun x ↦ gradientCoord x p i) n w -
      empiricalMean sample (fun x ↦ score x i) n w - (empiricalMean sample H n w) p +
      ((empiricalMean sample H n w) p - -information p i) =
      empiricalMean sample (fun x ↦ gradientCoord x p i) n w -
      empiricalMean sample (fun x ↦ score x i) n w + information p i by ring] at hsum
  linarith [show (2*ε/3)*‖p‖+ε/3*‖p‖=ε*‖p‖ by ring]

/-- Uniform relative gradient expansion on a fixed sufficiently small
feasible ball, simultaneously in all three coordinates. -/
theorem gradient_uniform_event {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1))
    {ε : ℝ} (hε : 0 < ε) :
    ∃ r > (0:ℝ), r ≤ 1 ∧ ∃ G : ℕ → Set Ω,
      Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w ∈ G n → ∀ p : V, p ∈ domain → ‖p‖ ≤ r → ∀ i : Fin 3,
        |empiricalMean sample (fun x ↦ gradientCoord x p i) n w -
          empiricalMean sample (fun x ↦ score x i) n w + information p i| ≤ ε*‖p‖ := by
  obtain ⟨r0,h0,h01,G0,hG0,hb0⟩ := gradient_component_event sample 0 hε
  obtain ⟨r1,h1,h11,G1,hG1,hb1⟩ := gradient_component_event sample 1 hε
  obtain ⟨r2,h2,h21,G2,hG2,hb2⟩ := gradient_component_event sample 2 hε
  let r := min r0 (min r1 r2)
  refine ⟨r,lt_min h0 (lt_min h1 h2),(min_le_left _ _).trans h01,
    fun n ↦ G0 n ∩ G1 n ∩ G2 n,?_,?_⟩
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa only [add_zero] using (hG0.add hG1).add hG2)
      (Eventually.of_forall fun _ ↦ zero_le)
    exact Eventually.of_forall fun n ↦ by
      rw [compl_inter,compl_inter]
      exact (measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)
  · intro n w hw p hp hn i
    fin_cases i
    · exact hb0 n w hw.1.1 p hp (hn.trans (min_le_left _ _))
    · exact hb1 n w hw.1.2 p hp (hn.trans ((min_le_right _ _).trans (min_le_left _ _)))
    · exact hb2 n w hw.2 p hp (hn.trans ((min_le_right _ _).trans (min_le_right _ _)))

private theorem real_inner_coordinates (p q : V) : ⟪p,q⟫ = ∑ i : Fin 3, p i*q i := by
  simp [PiLp.inner_apply,mul_comm]

private theorem empirical_score_coord {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (sample : IIDSample P (gaussianReal 0 1)) (n : ℕ) (w : Ω) (i : Fin 3) :
    empiricalMean sample (fun x ↦ score x i) n w = empiricalMean sample score n w i := by
  rw [← coordCLM_apply i (empiricalMean sample score n w)]
  simp [empiricalMean,map_smul,map_sum,coordCLM_apply]

private theorem meanLine_deriv {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (sample : IIDSample P (gaussianReal 0 1)) (n : ℕ) (w : Ω) (p : V) (t : ℝ)
    (ht : t • p ∈ domain) :
    HasDerivAt (fun u : ℝ ↦ empiricalMean sample (fun x ↦ logDensityExt x (u • p)) n w)
      (∑ i : Fin 3, empiricalMean sample (fun x ↦ gradientCoord x (t • p) i) n w*p i) t := by
  have hline : HasDerivAt (fun u : ℝ ↦ u • p) p t := by
    simpa using (hasDerivAt_id t).smul_const p
  have hobs (j : ℕ) : HasDerivAt (fun u : ℝ ↦ logDensityExt (sample.obs j w) (u • p))
      (∑ i : Fin 3, gradientCoord (sample.obs j w) (t • p) i * p i) t := by
    have hτ : -1 < (t • p) 2 := by linarith [ht.1]
    have harg : -1 < studentArg (sample.obs j w) (t • p) := by
      unfold studentArg
      nlinarith [mul_nonneg ht.1 (sq_nonneg (studentResidual (sample.obs j w) (t • p)))]
    have hh := (logDensityExt_deriv_general (sample.obs j w) (t • p) hτ harg).comp_hasDerivAt t hline
    convert hh using 1 <;> first | rfl | (rw [sum_apply]; simp only [smul_apply,smul_eq_mul,coordCLM_apply])
  have h := (HasDerivAt.fun_sum (u := Finset.range n) (fun j _ ↦ hobs j)).const_mul (n:ℝ)⁻¹
  convert h using 1
  · rfl
  · simp only [empiricalMean,smul_eq_mul]
    rw [Finset.sum_comm (s := Finset.range n)]
    rw [Finset.mul_sum]
    apply Finset.sum_congr rfl
    intro i hi
    rw [mul_assoc,Finset.sum_mul]

private theorem scale_ball_mem {p : V} (hp : p ∈ domain) {t : ℝ} (ht : t ∈ Icc (0:ℝ) 1) :
    t • p ∈ domain := by
  change 0 ≤ t*p 2 ∧ t*p 2 ≤ 1
  exact ⟨mul_nonneg ht.1 hp.1,(mul_le_mul_of_nonneg_right ht.2 hp.1).trans (by simpa using hp.2)⟩

/-- Integration along the feasible segment turns the uniform relative
gradient estimate into a joint likelihood remainder. -/
theorem mean_likelihood_remainder {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (sample : IIDSample P (gaussianReal 0 1)) (n : ℕ) (w : Ω)
    {p : V} (hp : p ∈ domain) {ε : ℝ} (hε : 0 ≤ ε)
    (hgrad : ∀ t ∈ Icc (0:ℝ) 1, ∀ i : Fin 3,
      |empiricalMean sample (fun x ↦ gradientCoord x (t • p) i) n w -
        empiricalMean sample (fun x ↦ score x i) n w + information (t • p) i| ≤ ε*‖t • p‖) :
    |empiricalMean sample (fun x ↦ logDensity x p) n w -
      empiricalMean sample (fun x ↦ logDensity x 0) n w -
      ⟪empiricalMean sample score n w,p⟫ + ⟪information p,p⟫/2| ≤ 3*ε*‖p‖^2 := by
  let U := empiricalMean sample score n w
  let F (t : ℝ) := empiricalMean sample (fun x ↦ logDensityExt x (t • p)) n w -
    t*⟪U,p⟫+t^2*⟪information p,p⟫/2
  let D (t : ℝ) := ∑ i : Fin 3,
    (empiricalMean sample (fun x ↦ gradientCoord x (t • p) i) n w -
      empiricalMean sample (fun x ↦ score x i) n w + information (t • p) i)*p i
  have hd (t : ℝ) (ht : t ∈ Icc (0:ℝ) 1) :
      HasDerivWithinAt F (D t) (Icc 0 1) t := by
    have h := ((meanLine_deriv sample n w p t (scale_ball_mem hp ht)).sub
      ((hasDerivAt_id t).mul_const ⟪U,p⟫)).add
      ((((hasDerivAt_id t).pow 2).mul_const ⟪information p,p⟫).div_const 2)
    apply h.hasDerivWithinAt.congr_deriv
    simp only [D,real_inner_coordinates,empirical_score_coord,U,map_smul,PiLp.smul_apply,
      smul_eq_mul,Fin.sum_univ_three,id]
    ring
  have hb (t : ℝ) (ht : t ∈ Ico (0:ℝ) 1) : ‖D t‖ ≤ 3*ε*‖p‖^2 := by
    have ht' : t ∈ Icc (0:ℝ) 1 := ⟨ht.1,ht.2.le⟩
    calc
      _ ≤ ∑ i : Fin 3, ‖(empiricalMean sample (fun x ↦ gradientCoord x (t • p) i) n w -
        empiricalMean sample (fun x ↦ score x i) n w + information (t • p) i)*p i‖ :=
        norm_sum_le _ _
      _ ≤ ∑ _ : Fin 3, ε*‖p‖^2 := by
        apply Finset.sum_le_sum
        intro i hi
        rw [Real.norm_eq_abs,abs_mul]
        have he := hgrad t ht' i
        have hnorm : ‖t • p‖ ≤ ‖p‖ := by
          rw [norm_smul,Real.norm_of_nonneg ht.1]
          exact mul_le_of_le_one_left (norm_nonneg p) ht.2.le
        have hh := mul_le_mul (he.trans (mul_le_mul_of_nonneg_left hnorm hε))
          (PiLp.norm_apply_le p i) (abs_nonneg _) (mul_nonneg hε (norm_nonneg _))
        simpa only [pow_two,mul_assoc,Real.norm_eq_abs] using hh
      _ = _ := by simp; ring
  have h := norm_image_sub_le_of_norm_deriv_le_segment_01' hd hb
  have hF : F 1-F 0 = empiricalMean sample (fun x ↦ logDensity x p) n w -
      empiricalMean sample (fun x ↦ logDensity x 0) n w - ⟪U,p⟫ + ⟪information p,p⟫/2 := by
    simp only [F,one_smul,zero_smul,one_mul,one_pow,zero_mul,zero_pow (by decide : 2 ≠ 0),
      zero_div,sub_zero,add_zero,logDensityExt_eq _ hp,logDensityExt_eq _ truth_mem]
    ring
  rw [hF,Real.norm_eq_abs] at h
  exact h

private theorem scale_squared {n : ℕ} (hn : 0 < n) : scale n ^ 2 = n := by
  rw [scale_eq hn,Real.sq_sqrt (by positivity)]

private theorem normalizedScore_mean {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (sample : IIDSample P (gaussianReal 0 1)) {n : ℕ} (hn : 0 < n) (w : Ω) :
    normalizedScore sample score n w = scale n • empiricalMean sample score n w := by
  unfold normalizedScore empiricalMean
  rw [scale_eq hn,smul_smul]
  congr 1
  have hs : Real.sqrt (n:ℝ) ≠ 0 := (Real.sqrt_pos.mpr (by exact_mod_cast hn)).ne'
  have hs2 : Real.sqrt (n:ℝ)^2 = n := Real.sq_sqrt (by positivity)
  field_simp [hs]
  nlinarith

/-- Sample contrast bound on both local scales, on the same gradient event. -/
theorem contrast_remainder_on_event {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (sample : IIDSample P (gaussianReal 0 1)) {n : ℕ} (hn : 0 < n) (w : Ω)
    {ε r : ℝ} (hε : 0 ≤ ε) {h : V} (hh : h ∈ localDomain domain 0 n)
    (hsmall : ‖h‖ ≤ scale n*r)
    (hgrad : ∀ p : V, p ∈ domain → ‖p‖ ≤ r → ∀ i : Fin 3,
      |empiricalMean sample (fun x ↦ gradientCoord x p i) n w -
        empiricalMean sample (fun x ↦ score x i) n w + information p i| ≤ ε*‖p‖) :
    |contrast sample logDensity 0 n w h -
      criterion information (normalizedScore sample score n w) h| ≤ 3*ε*‖h‖^2 := by
  let p := (scale n)⁻¹ • h
  have hp : p ∈ domain := by simpa [localDomain,p] using hh
  have hpnorm : ‖p‖ = ‖h‖/scale n := by
    simp [p,norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr (scale_pos n).le),div_eq_mul_inv,mul_comm]
  have hpr : ‖p‖ ≤ r := by rw [hpnorm]; exact (div_le_iff₀ (scale_pos n)).mpr (by linarith)
  have hrem := mean_likelihood_remainder sample n w hp hε (fun t ht i ↦
    hgrad (t • p) (scale_ball_mem hp ht)
      ((by rw [norm_smul,Real.norm_of_nonneg ht.1]; exact mul_le_of_le_one_left (norm_nonneg p) ht.2 :
        ‖t • p‖ ≤ ‖p‖).trans hpr) i)
  let E := empiricalMean sample (fun x ↦ logDensity x p) n w -
    empiricalMean sample (fun x ↦ logDensity x 0) n w -
    ⟪empiricalMean sample score n w,p⟫ + ⟪information p,p⟫/2
  have hnR : 0 < (n:ℝ) := by exact_mod_cast hn
  have hsc := scale_squared hn
  have hsc0 := (scale_pos n).ne'
  have hE : contrast sample logDensity 0 n w h -
      criterion information (normalizedScore sample score n w) h = -(n:ℝ)*E := by
    unfold contrast criterion E
    rw [normalizedScore_mean sample hn w]
    simp only [localMap_apply,zero_add]
    change sampleLogLikelihood sample logDensity n w 0 -
      sampleLogLikelihood sample logDensity n w p -
      (⟪information h,h⟫/2-⟪scale n • empiricalMean sample score n w,h⟫) = _
    simp only [empiricalMean,sampleLogLikelihood,smul_eq_mul,p,map_smul,
      real_inner_smul_left,real_inner_smul_right]
    field_simp
    ring_nf
    have hsc3 : scale n ^ 3 = (n:ℝ)*scale n := by rw [pow_succ,hsc]
    rw [hsc3]
    rw [hsc]
    ring
  rw [hE,abs_mul,abs_neg,abs_of_nonneg hnR.le]
  calc
    _ ≤ (n:ℝ)*(3*ε*‖p‖^2) := mul_le_mul_of_nonneg_left hrem hnR.le
    _ = _ := by rw [hpnorm,div_pow, hsc]; field_simp

/-- Both stochastic expansions required by the generic face theorem. -/
theorem joint_expansions {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1)) :
    UniformExpansion P (localDomain domain 0) (contrast sample logDensity 0)
      information (normalizedScore sample score) ∧
    RelativeExpansion P (localDomain domain 0) (contrast sample logDensity 0)
      information (normalizedScore sample score) positiveInformation.curvature := by
  have hscale : Tendsto scale atTop atTop := by
    refine (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact (scale_eq hn).symm
  constructor
  · intro R ε hε
    let R' := max 1 |R|
    have hR' : 0 < R' := zero_lt_one.trans_le (le_max_left _ _)
    let e := ε/(6*R'^2)
    have he : 0 < e := by positivity
    obtain ⟨r,hr,hr1,G,hG,hbound⟩ := gradient_uniform_event sample he
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
      (Eventually.of_forall fun _ ↦ zero_le)
    filter_upwards [eventually_gt_atTop (0:ℕ),hscale.eventually (eventually_gt_atTop (R'/r))] with n hn hnr
    apply measure_mono
    rintro w ⟨h,hh,hR,hbad⟩ hw
    have hR'' : ‖h‖ ≤ R' := hR.trans ((le_abs_self _).trans (le_max_right _ _))
    have hs : ‖h‖ ≤ scale n*r := hR''.trans (le_of_lt ((div_lt_iff₀ hr).mp hnr))
    have hb := contrast_remainder_on_event sample hn w he.le hh hs (hbound n w hw)
    have hsq : ‖h‖^2 ≤ R'^2 := pow_le_pow_left₀ (norm_nonneg _) hR'' 2
    have hh' := mul_le_mul_of_nonneg_left hsq (by positivity : 0 ≤ 3*e)
    have heq : 3*e*R'^2 = ε/2 := by dsimp [e]; field_simp; ring
    linarith [hbad.trans (hb.trans hh'),heq]
  · let κ := positiveInformation.curvature
    have hk : 0 < κ := positiveInformation.positive
    let e := κ/24
    have he : 0 < e := by positivity
    obtain ⟨r,hr,hr1,G,hG,hbound⟩ := gradient_uniform_event sample he
    refine ⟨r,hr,?_⟩
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
      (Eventually.of_forall fun _ ↦ zero_le)
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    apply measure_mono
    rintro w ⟨h,hh,hpos,hsmall,hbad⟩ hw
    have hb := contrast_remainder_on_event sample hn w he.le hh hsmall (hbound n w hw)
    have ht : 3*e*‖h‖^2 < κ/4*‖h‖^2 :=
      mul_lt_mul_of_pos_right (by dsimp [e]; linarith) (sq_pos_of_pos hpos)
    exact (not_lt_of_ge (hbad.trans hb)) ht

/-- The linearized KKT equations force the exact face decision outside
a strip of width proportional to the gradient approximation error.
Here h is the scaled fitted parameter, z the normalized score, and g
the scaled fitted gradient. The location coordinate cancels. -/
theorem membership_of_gradient_error (h z g : V) {ε : ℝ}
    (hh : 0 ≤ h 2) (_hε : 0 ≤ ε)
    (hnuis : g 1 = 0) (hshape : g 2 ≤ 0)
    (hinterior : 0 < h 2 → g 2 = 0)
    (he1 : |g 1 - (z 1 - (2*h 1+2*h 2))| ≤ ε)
    (he2 : |g 2 - (z 2 - (2*h 1+7/2*h 2))| ≤ ε)
    (haway : 2*ε < |z 2-z 1|) :
    h 2 = 0 ↔ z 2-z 1 ≤ 0 := by
  have h1 := abs_le.mp he1
  have h2 := abs_le.mp he2
  constructor
  · intro hz
    rw [hz, hnuis] at h1
    rw [hz] at h2
    by_contra hc
    have hp : 0 < z 2-z 1 := lt_of_not_ge hc
    rw [abs_of_pos hp] at haway
    linarith [h1.1,h1.2,h2.1,h2.2]
  · intro hz
    by_contra hc
    have hpos : 0 < h 2 := lt_of_le_of_ne hh (Ne.symm hc)
    rw [hnuis] at h1
    rw [hinterior hpos] at h2
    rw [abs_of_nonpos hz] at haway
    linarith [h1.1,h1.2,h2.1,h2.2]

private theorem information_coord_one (p : V) :
    information p 1 = 2*p 1+2*p 2 := by
  rw [← axis_inner 1 (information p),real_inner_comm (information p) (axis 1),information_inner]
  simp [axis_eq_single]
  ring

private theorem information_coord_two (p : V) :
    information p 2 = 2*p 1+7/2*p 2 := by
  rw [← axis_inner 2 (information p),real_inner_comm (information p) (axis 2),information_inner]
  simp [axis_eq_single]
  ring

/-- Exact first-order optimality for an exact maximizer on a convex part `D`
of the domain that contains every point with shape coordinate in
`[0, p 2 + t]` for some `t > 0`. No sample concavity is required. -/
theorem maximizer_gradient_signs_of {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (sample : IIDSample P (gaussianReal 0 1)) (n : ℕ) (w : Ω)
    {D : Set V} (hDsub : D ⊆ domain) (hDc : Convex ℝ D) {p : V} (hp : p ∈ D)
    {t : ℝ} (ht : 0 < t) (hD : ∀ q : V, 0 ≤ q 2 → q 2 ≤ p 2 + t → q ∈ D)
    (hmax : IsMaxOn (sampleLogLikelihood sample logDensity n w) D p) :
    empiricalMean sample (fun x ↦ gradientCoord x p 1) n w = 0 ∧
    empiricalMean sample (fun x ↦ gradientCoord x p 2) n w ≤ 0 ∧
    (0 < p 2 → empiricalMean sample (fun x ↦ gradientCoord x p 2) n w = 0) := by
  let A : V →L[ℝ] ℝ := ∑ j ∈ Finset.range n, ∑ i : Fin 3,
    gradientCoord (sample.obs j w) p i • coordCLM i
  have hp0 : 0 ≤ p 2 := (hDsub hp).1
  have hd : HasFDerivWithinAt (sampleLogLikelihood sample logDensity n w) A D p :=
    HasFDerivWithinAt.fun_sum (fun j _ ↦
      (logDensity_gradient_within (sample.obs j w) (hDsub hp)).mono hDsub)
  have hdir (d : V) (hdp : p+d ∈ D) : A d ≤ 0 := by
    have htan := sub_mem_posTangentConeAt_of_segment_subset (hDc.segment_subset hp hdp)
    rw [add_sub_cancel_left] at htan
    exact hmax.isLocalMaxOn.hasFDerivWithinAt_nonpos hd htan
  have hA (i : Fin 3) : A (axis i) = ∑ j ∈ Finset.range n, gradientCoord (sample.obs j w) p i := by
    unfold A
    rw [sum_apply]
    apply Finset.sum_congr rfl
    intro j hj
    rw [sum_apply]
    fin_cases i <;> simp [axis_eq_single,coordCLM_apply]
  have hmem (d : V) (h0 : 0 ≤ p 2 + d 2) (h1 : d 2 ≤ t) : p + d ∈ D :=
    hD _ (by rw [PiLp.add_apply]; exact h0) (by rw [PiLp.add_apply]; linarith)
  have c1 : (axis 1 : V) 2 = 0 := by simp [axis_eq_single]
  have c1' : (-axis 1 : V) 2 = 0 := by simp [axis_eq_single]
  have c2 (c : ℝ) : (c • axis 2 : V) 2 = c := by simp [axis_eq_single]
  have h1 : A (axis 1) = 0 := by
    have h := hdir (axis 1) (hmem _ (by rw [c1]; linarith) (by rw [c1]; exact ht.le))
    have h' := hdir (-axis 1) (hmem _ (by rw [c1']; linarith) (by rw [c1']; exact ht.le))
    rw [map_neg] at h'
    linarith
  have h2 : A (axis 2) ≤ 0 := by
    have h := hdir (t • axis 2) (hmem _ (by rw [c2]; linarith) (by rw [c2]))
    rw [map_smul,smul_eq_mul] at h
    exact nonpos_of_mul_nonpos_right h ht
  have h2' (hh : 0 < p 2) : A (axis 2) = 0 := by
    have h := hdir ((-p 2) • axis 2) (hmem _ (by rw [c2]; linarith) (by rw [c2]; linarith))
    rw [map_smul,smul_eq_mul,neg_mul] at h
    have he := nonneg_of_mul_nonneg_right (neg_nonpos.mp h) hh
    exact le_antisymm h2 he
  rw [hA] at h1 h2
  refine ⟨?_,?_,fun h ↦ ?_⟩
  · unfold empiricalMean
    rw [h1,smul_zero]
  · exact mul_nonpos_of_nonneg_of_nonpos (by positivity) h2
  · have hh := h2' h
    rw [hA] at hh
    unfold empiricalMean
    rw [hh,smul_zero]

/-- Exact first-order optimality for an exact maximizer away from the
upper shape endpoint. No sample concavity is required. -/
theorem maximizer_gradient_signs {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (sample : IIDSample P (gaussianReal 0 1)) (n : ℕ) (w : Ω)
    {p : V} (hp : p ∈ domain) (ht : p 2 < 1)
    (hmax : IsMaxOn (sampleLogLikelihood sample logDensity n w) domain p) :
    empiricalMean sample (fun x ↦ gradientCoord x p 1) n w = 0 ∧
    empiricalMean sample (fun x ↦ gradientCoord x p 2) n w ≤ 0 ∧
    (0 < p 2 → empiricalMean sample (fun x ↦ gradientCoord x p 2) n w = 0) :=
  maximizer_gradient_signs_of sample n w subset_rfl domain_convex hp (sub_pos.mpr ht)
    (fun _ h0 h1 ↦ show _ ∧ _ from ⟨h0, by linarith⟩) hmax

/-- The efficient score in explicit normalized-score coordinates.  The
earlier `efficientStatistic` definition is opaque across the module
boundary, so use an exposed definition here for the exact sign bridge. -/
@[expose] noncomputable def efficientScoreStat {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (sample : IIDSample P (gaussianReal 0 1)) (n : ℕ) (w : Ω) : ℝ :=
  (2/3)*(normalizedScore sample score n w 2-normalizedScore sample score n w 1)

theorem efficientScoreStat_clt {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1)) :
    TendstoInDistribution (efficientScoreStat sample) atTop id (fun _ ↦ P)
      (gaussianReal 0 (2/3)) := by
  have hc := (normalizedScore_clt sample).continuous_comp
    (show Continuous (fun z : V ↦ (2/3)*(z 2-z 1)) by fun_prop)
  have h : TendstoInDistribution (efficientScoreStat sample) atTop
      (fun z : V ↦ (2/3)*(z 2-z 1)) (fun _ ↦ P) gaussianScoreLaw := hc
  refine ⟨h.forall_aemeasurable, aemeasurable_id, ?_⟩
  convert h.tendsto using 2
  apply congrArg nhds
  apply ProbabilityMeasure.toMeasure_injective
  change (gaussianReal 0 (2/3)).map id = _
  calc
    _ = gaussianReal 0 (2/3) := Measure.map_id
    _ = gaussianScoreLaw.map (fun z : V ↦ (2/3)*(z 2-z 1)) := shape_gaussian.map_eq.symm

private theorem efficient_strip_small {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1))
    {η : ℝ≥0∞} (hη : 0 < η) :
    ∃ δ > (0:ℝ), ∀ᶠ n in atTop,
      P {w | |efficientScoreStat sample n w| ≤ δ} < η := by
  let ν := gaussianReal 0 (2/3)
  let : NullSingletonClass ν := nullSingletonClass_gaussianReal (by norm_num : (2/3:ℝ≥0) ≠ 0)
  let C (k : ℕ) : Set ℝ := {x | |x| ≤ ((k:ℝ)+1)⁻¹}
  have hC (k : ℕ) : IsClosed (C k) := isClosed_le continuous_abs continuous_const
  have hanti : Antitone C := by
    intro k l hkl x hx
    change |x| ≤ ((l:ℝ)+1)⁻¹ at hx
    exact hx.trans (inv_anti₀ (by positivity : 0 < (k:ℝ)+1) (by exact_mod_cast Nat.add_le_add_right hkl 1))
  have hi : (⋂ k, C k) = {0} := by
    ext x
    simp only [mem_iInter,mem_singleton_iff]
    constructor
    · intro hx
      by_contra hne
      have ha : 0 < |x| := abs_pos.mpr hne
      obtain ⟨k,hk⟩ := exists_nat_gt (|x|⁻¹)
      have hh : ((k:ℝ)+1)⁻¹ < |x| := by
        rw [← inv_inv |x|]
        exact (inv_lt_inv₀ (by positivity) (inv_pos.mpr ha)).mpr (by linarith)
      exact (not_lt_of_ge (hx k)) hh
    · rintro rfl k
      change |(0:ℝ)| ≤ ((k:ℝ)+1)⁻¹
      simp
      positivity
  have hlim : Tendsto (fun k ↦ ν (C k)) atTop (𝓝 0) := by
    have h := tendsto_measure_iInter_atTop (μ := ν)
      (fun k ↦ (hC k).measurableSet.nullMeasurableSet) hanti ⟨0,measure_ne_top _ _⟩
    simpa [hi,Function.comp_def] using h
  obtain ⟨k,hk⟩ := (hlim.eventually (Iio_mem_nhds hη)).exists
  let δ := ((k:ℝ)+1)⁻¹
  let s := efficientScoreStat sample
  have hclt := efficientScoreStat_clt sample
  have hlimsup := ProbabilityMeasure.limsup_measure_closed_le_of_tendsto hclt.tendsto (hC k)
  change Filter.limsup (fun n ↦ (P.map (s n)) (C k)) atTop ≤ (ν.map id) (C k) at hlimsup
  rw [Measure.map_id] at hlimsup
  have he := eventually_lt_of_limsup_lt (hlimsup.trans_lt hk)
    (show atTop.IsBoundedUnder (· ≤ ·) (fun n ↦ (P.map (s n)) (C k)) from
      ⟨⊤,Eventually.of_forall fun _ ↦ le_top⟩)
  refine ⟨δ,by dsimp [δ]; positivity,?_⟩
  filter_upwards [he] with n hn
  rw [Measure.map_apply_of_aemeasurable (hclt.forall_aemeasurable n) (hC k).measurableSet] at hn
  exact hn

/-- Exact face membership follows from the uniform gradient expansion,
tightness and the atomless efficient score, not from the atom in the
weak limit of the estimator. The fit may maximize over any convex part `D`
of the domain containing the shape coordinates `[0, 1/2)`. -/
theorem efficient_bridge_of {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1))
    (m : EstimatorSequence Ω V) {D : Set V} (hDsub : D ⊆ domain) (hDc : Convex ℝ D)
    (hD : ∀ q : V, 0 ≤ q 2 → q 2 < 1/2 → q ∈ D)
    (hmax : MaximizesInProbability sample logDensity D m)
    (hlim : TendstoInDistribution (rootNError m.estimate 0) atTop projected (fun _ ↦ P)
      gaussianScoreLaw) :
    Tendsto (fun n ↦
        P {ω | ¬ (m.estimate n ω 2 = 0 ↔ efficientScoreStat sample n ω ≤ 0)})
      atTop (𝓝 0) := by
  refine tendsto_order.mpr ⟨fun _ h ↦ Eventually.of_forall fun _ ↦ h.trans_le zero_le,?_⟩
  intro η hη
  have hquarter : 0 < η/4 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,htail⟩ := exists_eventually_norm_tail hlim hquarter
  obtain ⟨δ,hδ,hstrip⟩ := efficient_strip_small sample hquarter
  let e := δ/(4*(R+1))
  have he' : 0 < e := by positivity
  obtain ⟨r,hr',hr1,G,hG,hgrad⟩ := gradient_uniform_event sample he'
  have hscale : Tendsto scale atTop atTop := by
    refine (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact (scale_eq hn).symm
  let F (n : ℕ) := {w | ¬ (m.estimate n w ∈ D ∧
    IsMaxOn (sampleLogLikelihood sample logDensity n w) D (m.estimate n w))}
  have hF : Tendsto (fun n ↦ P (F n)) atTop (𝓝 0) := hmax
  filter_upwards [htail,hstrip,hG.eventually (Iio_mem_nhds hquarter),hF.eventually (Iio_mem_nhds hquarter),
    eventually_gt_atTop (0:ℕ),hscale.eventually (eventually_gt_atTop (R/r)),
    hscale.eventually (eventually_gt_atTop (2*R))] with n ht hs hg hf hn hnr hnR
  let A := {w | R ≤ ‖rootNError m.estimate 0 n w‖}
  let B := {w | |efficientScoreStat sample n w| ≤ δ}
  have hsub : {w | ¬ (m.estimate n w 2 = 0 ↔ efficientScoreStat sample n w ≤ 0)} ⊆
      A ∪ B ∪ (G n)ᶜ ∪ F n := by
    intro w hw
    by_contra hbad
    simp only [mem_union,not_or,mem_compl_iff,F,mem_ofPred_eq,not_not,A,B,not_le] at hbad
    obtain ⟨⟨⟨hRfit,hδfit⟩,hgood⟩,hp,hmax'⟩ := hbad
    let p := m.estimate n w
    let h := rootNError m.estimate 0 n w
    let z := normalizedScore sample score n w
    let g : V := WithLp.toLp 2 (fun i : Fin 3 ↦
      scale n * empiricalMean sample (fun x ↦ gradientCoord x p i) n w)
    have hscale' : h = scale n • p := by simp [h,p,rootNError,scale_eq hn]
    have hpn : scale n*‖p‖ < R := by
      change ‖h‖ < R at hRfit
      rw [hscale',norm_smul,Real.norm_of_nonneg (scale_pos n).le] at hRfit
      exact hRfit
    have hpr : ‖p‖ ≤ r := by
      have hh := (div_lt_iff₀ hr').mp hnr
      exact le_of_lt (lt_of_mul_lt_mul_left (show scale n*‖p‖ < scale n*r by linarith) (scale_pos n).le)
    have hpn' : ‖p‖ < 1/2 := by
      exact lt_of_mul_lt_mul_left (by linarith [hpn] : scale n*‖p‖ < scale n*(1/2)) (scale_pos n).le
    have hp0 : 0 ≤ p 2 := (hDsub hp).1
    have hp2 : p 2 < 1/2 := by
      have hh := PiLp.norm_apply_le p 2
      rw [Real.norm_of_nonneg hp0] at hh
      linarith
    obtain ⟨h1,h2,h2'⟩ := maximizer_gradient_signs_of sample n w hDsub hDc hp
      (t := (1/2 - p 2)/2) (by linarith) (fun q h0 h1 ↦ hD q h0 (by linarith)) hmax'
    have hnon : 0 ≤ h 2 := by rw [hscale',PiLp.smul_apply,smul_eq_mul]; exact mul_nonneg (scale_pos n).le hp0
    have hgn : g 1 = 0 := by change scale n * _ = 0; rw [h1,mul_zero]
    have hgs : g 2 ≤ 0 := mul_nonpos_of_nonneg_of_nonpos (scale_pos n).le h2
    have hgi : 0 < h 2 → g 2 = 0 := by
      intro ht'
      rw [hscale',PiLp.smul_apply,smul_eq_mul] at ht'
      have hh := h2' (pos_of_mul_pos_right ht' (scale_pos n).le)
      change scale n * _ = 0
      rw [hh,mul_zero]
    have herr (i : Fin 3) : |g i-(z i-information h i)| ≤ δ/4 := by
      have hh := hgrad n w hgood p (hDsub hp) hpr i
      have hh' := mul_le_mul_of_nonneg_left hh (scale_pos n).le
      have hz : z i = scale n*empiricalMean sample (fun x ↦ score x i) n w := by
        rw [show z = normalizedScore sample score n w from rfl,normalizedScore_mean sample hn w,
          PiLp.smul_apply,smul_eq_mul,empirical_score_coord]
      have hI : information h i = scale n*information p i := by
        rw [hscale',map_smul,PiLp.smul_apply,smul_eq_mul]
      rw [hz,hI,show g i = scale n*empiricalMean sample (fun x ↦ gradientCoord x p i) n w from rfl]
      rw [show scale n*empiricalMean sample (fun x ↦ gradientCoord x p i) n w -
        (scale n*empiricalMean sample (fun x ↦ score x i) n w-scale n*information p i) =
        scale n*(empiricalMean sample (fun x ↦ gradientCoord x p i) n w -
          empiricalMean sample (fun x ↦ score x i) n w+information p i) by ring,
        abs_mul,abs_of_pos (scale_pos n)]
      refine hh'.trans ?_
      have hm := mul_le_mul_of_nonneg_left hpn.le he'.le
      have hd : e*R ≤ δ/4 := by
        dsimp [e]
        rw [div_mul_eq_mul_div]
        apply (div_le_iff₀ (by positivity)).mpr
        nlinarith
      calc
        _ = e*(scale n*‖p‖) := by ring
        _ ≤ _ := hm.trans hd
    have haw : 2*(δ/4) < |z 2-z 1| := by
      change δ < |(2/3)*(z 2-z 1)| at hδfit
      rw [abs_mul,abs_of_pos (by norm_num : 0 < (2/3:ℝ))] at hδfit
      linarith
    have hmem := membership_of_gradient_error h z g (ε := δ/4) hnon (by positivity) hgn hgs hgi
      (by simpa only [information_coord_one] using herr 1)
      (by simpa only [information_coord_two] using herr 2) haw
    apply hw
    have hzero : h 2 = 0 ↔ p 2 = 0 := by
      rw [hscale',PiLp.smul_apply,smul_eq_mul,mul_eq_zero]
      simp [(scale_pos n).ne']
    have hsign : efficientScoreStat sample n w ≤ 0 ↔ z 2-z 1 ≤ 0 := by
      change (2/3)*(z 2-z 1) ≤ 0 ↔ _
      constructor <;> intro h <;> linarith
    exact hzero.symm.trans (hmem.trans hsign.symm)
  have hle : P {w | ¬ (m.estimate n w 2 = 0 ↔ efficientScoreStat sample n w ≤ 0)} ≤
      P A + P B + P (G n)ᶜ + P (F n) :=
    (measure_mono hsub).trans ((measure_union_le _ _).trans
      (add_le_add_left ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)) _))
  have ht' : P A + P B + P (G n)ᶜ + P (F n) < η := by
    have hh := ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add ht hs) hg) hf
    have eq : η/4+η/4+η/4+η/4 = η := by
      calc
        _ = (η/4)*4 := by ring
        _ = η := ENNReal.div_mul_cancel (by norm_num) (by norm_num)
    exact eq ▸ hh
  exact hle.trans_lt ht'

theorem efficient_bridge {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    Tendsto (fun n ↦
        P {ω | ¬ (m.estimate n ω 2 = 0 ↔ efficientScoreStat sample n ω ≤ 0)})
      atTop (𝓝 0) := by
  obtain ⟨he,hr⟩ := joint_expansions sample
  exact efficient_bridge_of sample m subset_rfl domain_convex
    (fun _ h0 h1 ↦ show _ ∧ _ from ⟨h0, by linarith⟩) hmax
    (mle_normal_face sample he hr m hmax (consistent sample m hmax))

/-- Mathematical MLE limit in the closed Student model, with no further
statistical hypotheses beyond exact maximization in probability. -/
theorem mle_unconditional {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate 0 ∧
    TendstoInDistribution (rootNError m.estimate 0) atTop projected (fun _ ↦ P)
      gaussianScoreLaw ∧
    Tendsto (fun n ↦ P {ω | m.estimate n ω 2 = 0}) atTop (𝓝 (1/2)) := by
  have hc := consistent sample m hmax
  obtain ⟨he,hr⟩ := joint_expansions sample
  exact ⟨hc, mle_normal_face sample he hr m hmax hc,
    escape_probability (efficientScoreStat sample) m (by norm_num) (efficientScoreStat_clt sample)
      (efficient_bridge sample m hmax)⟩

/-- The censored-normal limit in the explicit scalar Gaussian experiment. -/
theorem shape_unconditional {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    TendstoInDistribution (fun (n : ℕ) w ↦ Real.sqrt (n:ℝ)*m.estimate n w 2) atTop
      (fun z : ℝ ↦ max 0 z) (fun _ ↦ P) (gaussianReal 0 (2/3)) := by
  have h := shape_limit (mle_unconditional sample m hmax).2.1
  refine ⟨h.forall_aemeasurable,(show Measurable (fun z : ℝ ↦ max 0 z) by fun_prop).aemeasurable,?_⟩
  convert h.tendsto using 2
  apply congrArg nhds
  apply ProbabilityMeasure.toMeasure_injective
  change (gaussianReal 0 (2/3)).map (fun z : ℝ ↦ max 0 z) =
    gaussianScoreLaw.map (fun z : V ↦ max 0 ((2/3)*(z 2-z 1)))
  rw [← shape_gaussian.map_eq, Measure.map_map (by fun_prop) (by fun_prop)]
  rfl

/-! ## Equivariance to a general normal truth -/

private theorem jacobian_coord (η : ℝ) (p : V) (i : Fin 3) :
    normalJacobian η p i = if i = 0 then Real.exp (-η)*p 0 else p i := by
  rw [← axis_inner i (normalJacobian η p),real_inner_comm (normalJacobian η p) (axis i),
    normalJacobian_inner]
  fin_cases i <;> simp [axis_eq_single]

private noncomputable def normalParamEquiv (m η : ℝ) : V ≃ V where
  toFun p := normalTruth m η+normalJacobian (-η) p
  invFun := standardizeParameter m η
  left_inv p := by
    apply WithLp.ofLp_injective
    funext i
    fin_cases i
    · change ((normalTruth m η+normalJacobian (-η) p) 0-m)*Real.exp (-η) = p 0
      simp only [PiLp.add_apply,jacobian_coord,ite_true,neg_neg]
      change (m+Real.exp η*p 0-m)*Real.exp (-η) = p 0
      rw [add_sub_cancel_left,Real.exp_neg]
      field_simp
    · change (normalTruth m η+normalJacobian (-η) p) 1-η = p 1
      simp [PiLp.add_apply,jacobian_coord,normalTruth]
    · change (normalTruth m η+normalJacobian (-η) p) 2 = p 2
      simp [PiLp.add_apply,jacobian_coord,normalTruth]
  right_inv p := by
    apply WithLp.ofLp_injective
    funext i
    fin_cases i
    · change (normalTruth m η+normalJacobian (-η) (standardizeParameter m η p)) 0 = p 0
      simp only [PiLp.add_apply,jacobian_coord,ite_true,neg_neg]
      change m+Real.exp η*((p 0-m)*Real.exp (-η)) = p 0
      rw [Real.exp_neg]
      field_simp
      ring
    · change (normalTruth m η+normalJacobian (-η) (standardizeParameter m η p)) 1 = p 1
      simp [PiLp.add_apply,jacobian_coord,normalTruth,standardizeParameter]
    · change (normalTruth m η+normalJacobian (-η) (standardizeParameter m η p)) 2 = p 2
      simp [PiLp.add_apply,jacobian_coord,normalTruth,standardizeParameter]

private theorem normalParamEquiv_domain (m η : ℝ) (p : V) :
    normalParamEquiv m η p ∈ domain ↔ p ∈ domain := by
  change 0 ≤ (normalTruth m η+normalJacobian (-η) p) 2 ∧
    (normalTruth m η+normalJacobian (-η) p) 2 ≤ 1 ↔ _
  simp [PiLp.add_apply,jacobian_coord,normalTruth,domain]

private noncomputable def standardSample {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {m η : ℝ} (sample : IIDSample P (normalLaw m η)) : IIDSample P (gaussianReal 0 1) where
  obs i := standardizeObservation m η ∘ sample.obs i
  independent := sample.independent.comp (fun _ ↦ standardizeObservation m η)
    (fun _ ↦ by unfold standardizeObservation; fun_prop)
  law i := (show HasLaw (standardizeObservation m η) (gaussianReal 0 1) (normalLaw m η) from
    ⟨by unfold standardizeObservation; fun_prop,normalLaw_standardize m η⟩).comp (sample.law i)

private noncomputable def standardEstimator {Ω : Type*} [MeasurableSpace Ω]
    (m η : ℝ) (est : EstimatorSequence Ω V) : EstimatorSequence Ω V where
  estimate n w := standardizeParameter m η (est.estimate n w)
  measurable_estimate n := by
    have h : Continuous (standardizeParameter m η) := continuous_iff_continuousAt.mpr
      (fun p ↦ (standardizeParameter_hasFDeriv m η p).continuousAt)
    exact h.measurable.comp (est.measurable_estimate n)

private theorem standard_maximizes {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {m η : ℝ} (sample : IIDSample P (normalLaw m η)) (est : EstimatorSequence Ω V)
    {D : Set V} (hD : ∀ p,normalParamEquiv m η p∈D ↔ p∈D)
    (hmax : MaximizesInProbability sample logDensity D est) :
    MaximizesInProbability (standardSample sample) logDensity D (standardEstimator m η est) := by
  let e := normalParamEquiv m η
  let s := standardSample sample
  let u := standardEstimator m η est
  have hshift (n : ℕ) (w : Ω) (p : V) :
      sampleLogLikelihood sample logDensity n w (e p) =
        sampleLogLikelihood s logDensity n w p - (n:ℝ)*η := by
    have hparam : standardizeParameter m η (e p) = p := e.left_inv p
    unfold sampleLogLikelihood
    simp only [logDensity_standardize m η _ (e p),hparam,Finset.sum_sub_distrib,
      Finset.sum_const,Finset.card_range,nsmul_eq_mul]
    rfl
  apply hmax.congr
  intro n
  apply congrArg (fun S : Set Ω ↦ P S)
  ext w
  change (¬ (est.estimate n w ∈ D ∧
    IsMaxOn (sampleLogLikelihood sample logDensity n w) D (est.estimate n w))) ↔
    ¬ (u.estimate n w ∈ D ∧
    IsMaxOn (sampleLogLikelihood s logDensity n w) D (u.estimate n w))
  have hest : e (u.estimate n w) = est.estimate n w := e.right_inv _
  rw [← hest]
  apply not_congr
  have hdom := hD (u.estimate n w)
  constructor
  · rintro ⟨hp,hpmax⟩
    refine ⟨hdom.mp hp,?_⟩
    exact (Equivariance.maxOn_equiv e (hD)
      (sampleLogLikelihood s logDensity n w) (sampleLogLikelihood sample logDensity n w)
      (fun z ↦ z-(n:ℝ)*η) (fun _ _ h ↦ sub_lt_sub_right h _)
      (fun p _ ↦ hshift n w p) (hdom.mp hp)).mp hpmax
  · rintro ⟨hp,hpmax⟩
    refine ⟨hdom.mpr hp,?_⟩
    exact (Equivariance.maxOn_equiv e (hD)
      (sampleLogLikelihood s logDensity n w) (sampleLogLikelihood sample logDensity n w)
      (fun z ↦ z-(n:ℝ)*η) (fun _ _ h ↦ sub_lt_sub_right h _)
      (fun p _ ↦ hshift n w p) hp).mpr hpmax


/-- Full normal-face theorem at an arbitrary normal location and log-scale.
The location component rescales, and the log-scale and inverse-df
coordinates are unchanged by the chart. -/
theorem mle_unconditional_normal {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {m η : ℝ} (sample : IIDSample P (normalLaw m η))
    (est : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain est) :
    Consistent P est.estimate (normalTruth m η) ∧
    TendstoInDistribution (rootNError est.estimate (normalTruth m η)) atTop
      (fun z ↦ normalJacobian (-η) (projected z)) (fun _ ↦ P) gaussianScoreLaw ∧
    Tendsto (fun n ↦ P {w | est.estimate n w 2 = 0}) atTop (𝓝 (1/2)) ∧
    TendstoInDistribution (fun (n : ℕ) w ↦ Real.sqrt (n:ℝ)*est.estimate n w 2) atTop
      (fun z : ℝ ↦ max 0 z) (fun _ ↦ P) (gaussianReal 0 (2/3)) := by
  let s := standardSample sample
  let u := standardEstimator m η est
  have hu := standard_maximizes sample est (normalParamEquiv_domain m η) hmax
  obtain ⟨hc,hl,hface⟩ := mle_unconditional s u hu
  have hshape := shape_unconditional s u hu
  have he (n : ℕ) (w : Ω) :
      normalTruth m η+normalJacobian (-η) (u.estimate n w) = est.estimate n w :=
    (normalParamEquiv m η).right_inv _
  have hco := Equivariance.consistent_affine (normalJacobian (-η)) (normalTruth m η) hc
  have hlo := Equivariance.affine_limit u.estimate (0:V) (fun n ↦ Real.sqrt (n:ℝ))
    (normalJacobian (-η)) (normalTruth m η) projected hl
  have hcoord (n : ℕ) (w : Ω) : u.estimate n w 2 = est.estimate n w 2 := rfl
  refine ⟨?_,?_,?_,?_⟩
  · exact hco.congr (fun n ↦ ae_of_all _ fun w ↦ (he n w))
      (ae_of_all _ fun _ ↦ by simp)
  · refine hlo.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
    simp only [rootNError,map_zero,add_zero,he]
  · simpa only [hcoord] using hface
  · exact hshape.congr (fun n ↦ ae_of_all _ fun w ↦ by rw [hcoord]) (ae_of_all _ fun _ ↦ rfl)



end Asymptotics.Face.StudentT
