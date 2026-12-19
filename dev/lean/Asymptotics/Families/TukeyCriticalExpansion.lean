module

public import Asymptotics.Edge.CriticalCurvature
public import Asymptotics.Families.TukeyCriticalPair
public import Asymptotics.Edge.CriticalExpansion
public import Asymptotics.Families.TukeyCriticalShapeJoint
import all Asymptotics.Edge.General
import Asymptotics.Endpoint.GPDJointLimit
import Asymptotics.Endpoint.PowerBetaGaussian
import Asymptotics.Basic.RelativeArgmax
import all Asymptotics.Endpoint.TriangFit
import all Asymptotics.Families.TukeyCriticalPair
import all Asymptotics.Families.TukeyCriticalLocation
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyBoundedCap
import all Asymptotics.Families.TukeyLambdaBase

set_option linter.style.header false

/-!
# Critical Tukey likelihood for two moving endpoints

Use the exact density in endpoint coordinates. The two log-distance
terms have the generic critical expansion. The remaining log density
has a uniformly Lipschitz gradient on a fixed box. Its sample Taylor
error is therefore of order 1 / log n on each bounded local window.
We also prove joint convergence of the exact score in this expansion and
the shape score taken at fixed endpoints. Evaluating the expansion at
the fitted endpoints yields the joint limit of the fit and its gain.

## Deviations

The true support is normalized to (0,2). Shape is fixed at one half
in this likelihood expansion. We use the existing held-shape localization
and linearization. Likelihoods under shape perturbations remain
a separate problem.
-/

public section

open Set Filter Topology MeasureTheory Real
open Asymptotics.Endpoint Asymptotics.Edge.Gaussian

namespace Asymptotics.TukeyLambdaRegular

private noncomputable def smoothPart (q : ℝ × ℝ) (x : ℝ) :=
  -(2 * log (pairRadius q)) - (1 / 2) * log (pairRadicand q x)

private theorem smoothPart_deriv (a b t x : ℝ)
    (hq : (t * a, t * b) ∈ pairBox) (hx : x ∈ Icc (0 : ℝ) 2) :
    HasDerivAt (fun u ↦ smoothPart (u * a, u * b) x)
      (a * pairRemL (t * a, t * b) x + b * pairRemR (t * a, t * b) x) t := by
  let rr (u : ℝ) := pairRadius (u * a, u * b)
  let zz (u : ℝ) := x - pairCenter (u * a, u * b)
  have hrr : HasDerivAt rr ((a+b)/2) t := by
    unfold rr pairRadius
    simpa using ((((hasDerivAt_id' t).mul_const a).add
      ((hasDerivAt_id' t).mul_const b)).div_const 2).const_add 1
  have hzz : HasDerivAt zz (-((b-a)/2)) t := by
    unfold zz pairCenter
    simpa using (((((hasDerivAt_id' t).mul_const b).sub
      ((hasDerivAt_id' t).mul_const a)).div_const 2).const_add 1).const_sub x
  obtain ⟨hr,hD⟩ := pairBox_radicand hq hx
  have h := ((hrr.log hr.ne').const_mul 2).neg.sub
    (((((hrr.pow 2).const_mul 2).sub (hzz.pow 2)).log hD.ne').const_mul (1 / 2))
  convert h using 1
  · rfl
  · unfold pairRemL pairRemR pairRadicand
    dsimp [rr,zz]
    simp only [div_eq_mul_inv, mul_inv]
    ring

private theorem smoothPart_bound {C δ : ℝ} (hC : 0 ≤ C)
    (hLip : ∀ q ∈ pairBox, ∀ p ∈ pairBox, ∀ x ∈ Icc (0 : ℝ) 2,
      |pairRemL q x - pairRemL p x| ≤ C * ‖q - p‖ ∧
      |pairRemR q x - pairRemR p x| ≤ C * ‖q - p‖)
    (hδ : δ ≤ 1 / 16) {a b x : ℝ} (ha : |a| ≤ δ) (hb : |b| ≤ δ) (hx : x ∈ Icc (0 : ℝ) 2) :
    |smoothPart (a, b) x - smoothPart (0,0) x -
      (a * pairRemL (0,0) x + b * pairRemR (0,0) x)| ≤ 2 * C * δ ^ 2 := by
  have hbnd (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) :
      (t * a, t * b) ∈ pairBox ∧ ‖(t * a, t * b) - ((0,0) : ℝ × ℝ)‖ ≤ δ := by
    have h (u : ℝ) (hu : |u| ≤ δ) : |t*u| ≤ δ := by
      rw [abs_mul, abs_of_nonneg ht.1]
      exact (mul_le_of_le_one_left (abs_nonneg u) ht.2).trans hu
    constructor
    · constructor <;> rw [mem_Icc, neg_div, ←abs_le]
      · exact (h a ha).trans hδ
      · exact (h b hb).trans hδ
    · rw [show ((0,0) : ℝ × ℝ) = 0 by rfl, sub_zero, Prod.norm_def]
      exact max_le (by simpa using h a ha) (by simpa using h b hb)
  obtain ⟨t,ht,he⟩ := exists_hasDerivAt_eq_slope (fun t ↦ smoothPart (t * a, t * b) x)
    (fun t ↦ a * pairRemL (t * a, t * b) x + b * pairRemR (t * a, t * b) x) zero_lt_one
    (fun t ht ↦ (smoothPart_deriv a b t x (hbnd t ht).1 hx).continuousAt.continuousWithinAt)
    (fun t ht ↦ smoothPart_deriv a b t x (hbnd t (Ioo_subset_Icc_self ht)).1 hx)
  simp only [one_mul,zero_mul,sub_zero,div_one] at he
  obtain ⟨hq,hn⟩ := hbnd t (Ioo_subset_Icc_self ht)
  obtain ⟨hL,hR⟩ := hLip _ hq (0,0) (by norm_num [pairBox]) x hx
  rw [←he,show a * pairRemL (t * a, t * b) x + b * pairRemR (t * a, t * b) x -
    (a * pairRemL (0,0) x + b * pairRemR (0,0) x) =
    a * (pairRemL (t * a, t * b) x - pairRemL (0,0) x) +
    b * (pairRemR (t * a, t * b) x - pairRemR (0,0) x) by ring]
  have hδ0 := (abs_nonneg _).trans ha
  have hd := mul_le_mul_of_nonneg_left hn hC
  apply (abs_add_le _ _).trans
  rw [abs_mul,abs_mul,show 2*C*δ^2 = δ*(C*δ)+δ*(C*δ) by ring]
  exact add_le_add (mul_le_mul ha (hL.trans hd) (abs_nonneg _) hδ0)
    (mul_le_mul hb (hR.trans hd) (abs_nonneg _) hδ0)

private theorem pair_log_increment {a b x : ℝ} (hr : 0 < pairRadius (a, b))
    (hx : x ∈ Ioo (0 : ℝ) 2) (h : x ∈ Ioo (-a) (2 + b)) :
    log (density x (pairParam (a, b))) - log (density x (subuniformParam (1 / 2))) -
    (a * pairScoreL (0,0) x + b * pairScoreR (0,0) x) -
    ((log (1 + a/x) - a/x) + (log (1 + b/(2-x)) - b/(2-x))) =
    smoothPart (a, b) x - smoothPart (0,0) x -
      (a * pairRemL (0,0) x + b * pairRemR (0,0) x) := by
  have h₀ : 0 < pairRadius (0,0) := by norm_num [pairRadius]
  have hL : 0 < x+a := by linarith [h.1]
  have hR : 0 < 2+b-x := by linarith [h.2]
  have h2 : 0 < 2-x := by linarith [hx.2]
  rw [←pairParam_truth, pairLog_exact hr h, pairLog_exact h₀ (by simpa using hx)]
  rw [show 1+a/x = (x+a)/x by field_simp [hx.1.ne'],
    show 1+b/(2-x) = (2+b-x)/(2-x) by field_simp [h2.ne']; ring,
    log_div hL.ne' hx.1.ne',log_div hR.ne' h2.ne']
  unfold pairScoreL pairScoreR smoothPart
  simp only [add_zero]
  ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Actual log likelihood increment in the local outward coordinates. -/
@[expose] noncomputable def criticalPairContrast
    (s : IIDSample P (law (subuniformParam (1 / 2)))) (n : ℕ) (ω : Ω) (z w : ℝ) : ℝ :=
  ∑ i ∈ Finset.range n, (log (density (s.obs i ω)
    (pairParam (z / criticalRate n, w / criticalRate n))) -
    log (density (s.obs i ω) (subuniformParam (1 / 2))))

omit [IsProbabilityMeasure P] in
private theorem pair_contrast_bound (s : IIDSample P (law (subuniformParam (1 / 2))))
    (n : ℕ) (ω : Ω) {C K z w : ℝ} (hC : 0 ≤ C)
    (hLip : ∀ q ∈ pairBox, ∀ p ∈ pairBox, ∀ x ∈ Icc (0 : ℝ) 2,
      |pairRemL q x - pairRemL p x| ≤ C * ‖q - p‖ ∧
      |pairRemR q x - pairRemR p x| ≤ C * ‖q - p‖)
    (hr : 0 < criticalRate n) (hδ : K / criticalRate n ≤ 1 / 16)
    (hz : |z| ≤ K) (hw : |w| ≤ K)
    (hx : ∀ i, s.obs i ω ∈ Ioo (0 : ℝ) 2)
    (hL : Edge.feasible (criticalRate n) n (fun i ↦ s.obs i ω) z)
    (hR : Edge.feasible (criticalRate n) n (fun i ↦ (radiusReflectedSample s).obs i ω) w) :
    (∀ i < n, 0 < density (s.obs i ω) (pairParam (z / criticalRate n, w / criticalRate n))) ∧
    |criticalPairContrast s n ω z w -
      (z * (pairTruthScore s n ω).1 + w * (pairTruthScore s n ω).2) -
      (logRemainder (criticalRate n) n (fun i ↦ s.obs i ω) z +
      logRemainder (criticalRate n) n (fun i ↦ (radiusReflectedSample s).obs i ω) w)| ≤
        2 * C * K ^ 2 * ((n:ℝ) / (criticalRate n) ^ 2) := by
  let r := criticalRate n
  let a := z/r
  let b := w/r
  have ha : |a| ≤ K/r := by
    unfold a
    rw [abs_div, abs_of_pos hr]
    exact div_le_div_of_nonneg_right hz hr.le
  have hb : |b| ≤ K/r := by
    unfold b
    rw [abs_div, abs_of_pos hr]
    exact div_le_div_of_nonneg_right hw hr.le
  have hrad : 0 < pairRadius (a, b) := by
    unfold pairRadius
    linarith [(abs_le.mp (ha.trans hδ)).1,(abs_le.mp (hb.trans hδ)).1]
  have hsup (i : ℕ) (hi : i < n) : s.obs i ω ∈ Ioo (-a) (2 + b) := by
    have h1 : 0 < r*s.obs i ω+z := hL i hi
    have h2 : 0 < r*(2-s.obs i ω)+w := hR i hi
    constructor
    · unfold a
      rw [←neg_div,div_lt_iff₀ hr]
      linarith
    · rw [←sub_lt_iff_lt_add',lt_div_iff₀ hr]
      linarith
  refine ⟨fun i hi ↦ pairDensity_pos hrad (hsup i hi),?_⟩
  have he : z * (pairTruthScore s n ω).1 + w * (pairTruthScore s n ω).2 =
      ∑ i ∈ Finset.range n, (a * pairScoreL (0,0) (s.obs i ω) +
        b * pairScoreR (0,0) (s.obs i ω)) := by
    unfold pairTruthScore a b r
    rw [Finset.sum_add_distrib,←Finset.mul_sum,←Finset.mul_sum]
    ring
  rw [he]
  unfold criticalPairContrast logRemainder
  rw [←Finset.sum_add_distrib,←Finset.sum_sub_distrib,←Finset.sum_sub_distrib]
  apply (Finset.abs_sum_le_sum_abs _ _).trans
  have he' : 2*C*K^2*((n:ℝ)/(criticalRate n)^2) =
      ∑ _i ∈ Finset.range n, 2*C*(K/r)^2 := by
    rw [Finset.sum_const,Finset.card_range,nsmul_eq_mul]
    unfold r
    ring
  rw [he']
  apply Finset.sum_le_sum
  intro i hi
  rw [show z / (criticalRate n * s.obs i ω) = a / s.obs i ω by unfold a r; ring,
    show w / (criticalRate n * (radiusReflectedSample s).obs i ω) = b / (2-s.obs i ω) by
      change w / (r * (2-s.obs i ω)) = (w/r) / (2-s.obs i ω)
      simp only [div_eq_mul_inv,mul_inv,mul_assoc],
    pair_log_increment hrad (hx i) (hsup i (Finset.mem_range.mp hi))]
  exact smoothPart_bound hC hLip hδ ha hb (Ioo_subset_Icc_self (hx i))

/-- With probability tending to one the entire box is feasible and the full
local log likelihood has a uniform quadratic approximation. The driving
score has independent standard Gaussian limits by `pairTruthScore_limit`. -/
theorem criticalPair_uniform_likelihood (s : IIDSample P (law (subuniformParam (1 / 2))))
    {K ε : ℝ} (hK : 0 < K) (hε : 0 < ε) :
    Tendsto (fun n ↦ P {ω | ¬∀ z w : ℝ, |z| ≤ K → |w| ≤ K →
      (∀ i < n, 0 < density (s.obs i ω) (pairParam (z / criticalRate n, w / criticalRate n))) ∧
      |criticalPairContrast s n ω z w -
        (z * (pairTruthScore s n ω).1 + w * (pairTruthScore s n ω).2 -
          (z ^ 2 + w ^ 2) / 2)| < ε}) atTop (𝓝 0) := by
  let ν := law (subuniformParam (1 / 2))
  let _ : IsProbabilityMeasure ν := boundedCap_probability (by norm_num : (1/2:ℝ) < 1)
    (subuniformParam_cap (by norm_num) (by norm_num))
  have h := subuniform_edge_law (by norm_num : (0 : ℝ) < 1/2) (by norm_num)
  have he : Edge.EdgeLaw ν 1 2 ∧ Edge.EdgeDensity ν 1 2
      (fun d ↦ density d (subuniformParam (1 / 2))) := by norm_num at h; exact h
  have htail := critical_pair_log_expansion he.1 he.2 s he.1 he.2
    (radiusReflectedSample s) hK (half_pos hε)
  obtain ⟨C,hC,hLip⟩ := pairRem_lipschitz
  have hdet := critical_n_div_rate_sq.const_mul (2 * C * K ^ 2)
  rw [mul_zero] at hdet
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds htail
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [criticalRate_atTop.eventually (eventually_gt_atTop (16*K)),
    hdet.eventually (Iio_mem_nhds (half_pos hε))] with n hn hd
  have hr : 0 < criticalRate n := lt_trans (by positivity) hn
  have hδ : K / criticalRate n ≤ 1 / 16 := (div_le_iff₀ hr).mpr (by linarith)
  apply measure_mono_ae
  filter_upwards [criticalRadius_sample_support s] with ω hx
  intro hb hg
  apply hb
  intro z w hz hw
  obtain ⟨hL,hR,ht⟩ := hg z w hz hw
  obtain ⟨hpos,hbnd⟩ := pair_contrast_bound s n ω hC hLip hr hδ hz hw hx hL hR
  refine ⟨hpos,?_⟩
  have hh := hbnd.trans_lt (show 2*C*K^2*((n:ℝ)/(criticalRate n)^2) < ε / 2 from hd)
  simp only [one_mul] at ht
  exact abs_lt.mpr (by constructor <;>
    linarith only [(abs_lt.mp hh).1,(abs_lt.mp hh).2,(abs_lt.mp ht).1,(abs_lt.mp ht).2])

open ProbabilityTheory

/-- Joint score law in the same coordinates as the full endpoint expansion,
including the regular shape score at fixed endpoints. -/
theorem criticalPair_shape_joint (s : IIDSample P (law (subuniformParam (1 / 2)))) :
    let g := physicalFixedEndpointShapeScore (1 / 2) (by norm_num)
    TendstoInDistribution (fun n ω ↦ ((pairTruthScore s n ω).1,(pairTruthScore s n ω).2,
      normalizedScore s g n ω)) atTop id (fun _ ↦ P)
      ((gaussianReal 0 1).prod ((gaussianReal 0 1).prod
        (gaussianReal 0 Var[g;law (subuniformParam (1 / 2))].toNNReal))) := by
  intro g
  let := boundedCap_probability (by norm_num : (1/2:ℝ) < 1)
    (subuniformParam_cap (by norm_num) (by norm_num))
  have hj := subuniform_critical_shape_joint s
  apply limit_of_sub_tendstoInMeasure hj
  · intro n
    have hm := (pairTruthScore_limit s).forall_aemeasurable n
    exact hm.fst.prodMk (hm.snd.prodMk (hj.forall_aemeasurable n).snd.snd)
  · have hmL : Measurable (pairRemL (0,0)) := by unfold pairRemL pairRadicand; fun_prop
    have hmR : Measurable (pairRemR (0,0)) := by unfold pairRemR pairRadicand; fun_prop
    have h := pair_zero_of_coords (Edge.Gaussian.remainder_sum_negligible s hmL pairRemL_memLp)
      (Edge.Gaussian.remainder_sum_negligible s hmR pairRemR_memLp)
    rw [tendstoInMeasure_iff_norm] at h ⊢
    intro ε hε
    refine (h ε hε).congr fun n ↦ ?_
    congr 1
    ext ω
    have he : ((pairTruthScore s n ω).1,(pairTruthScore s n ω).2,normalizedScore s g n ω) -
        (Edge.score (law (subuniformParam (1 / 2))) 2 (criticalRate n) n
            (fun i ↦ s.obs i ω) 0,
         Edge.score (law (subuniformParam (1 / 2))) 2 (criticalRate n) n
            (fun i ↦ 2-s.obs i ω) 0,normalizedScore s g n ω) =
        (((∑ i ∈ Finset.range n,pairRemL (0,0) (s.obs i ω)) -
          (n:ℝ) * (∫ x,pairRemL (0,0) x ∂law (subuniformParam (1 / 2)))) / criticalRate n,
         ((∑ i ∈ Finset.range n,pairRemR (0,0) (s.obs i ω)) -
          (n:ℝ) * (∫ x,pairRemR (0,0) x ∂law (subuniformParam (1 / 2)))) / criticalRate n,0) := by
      ext <;> simp only [Prod.fst_sub,Prod.snd_sub,sub_self]
      · unfold pairTruthScore pairScoreL Edge.score
        simp only [show (2:ℝ)-1=1 by norm_num,one_mul,add_zero,mul_inv,Finset.sum_add_distrib,
          ←Finset.mul_sum,pairRem_center.1]
        ring
      · unfold pairTruthScore pairScoreR Edge.score
        simp only [show (2:ℝ)-1=1 by norm_num,one_mul,add_zero,mul_inv,Finset.sum_add_distrib,
          ←Finset.mul_sum,pairRem_center.2]
        ring
    unfold g at he ⊢
    simp only [Set.mem_ofPred_eq, sub_zero, he, Prod.norm_def, norm_zero,
      max_eq_left (norm_nonneg _), show ((0,0) : ℝ × ℝ) = 0 by rfl,
      show Triang.rate = criticalRate by rfl]


/-- The observed log likelihood at the selected pair minus the log
likelihood at the truth, without a factor of two. -/
@[expose] noncomputable def criticalPairOptimized
    (s : IIDSample P (law (subuniformParam (1 / 2)))) (m : EstimatorSequence Ω (ℝ × ℝ))
    (n : ℕ) (ω : Ω) : ℝ :=
  ∑ i ∈ Finset.range n, (log (density (s.obs i ω) (pairParam (m.estimate n ω))) -
    log (density (s.obs i ω) (subuniformParam (1 / 2))))

private theorem criticalPairOptimized_measurable (s : IIDSample P (law (subuniformParam (1 / 2))))
    (m : EstimatorSequence Ω (ℝ × ℝ)) (hm : CriticalPairFits s m) (n : ℕ) :
    AEMeasurable (criticalPairOptimized s m n) P := by
  apply Finset.aemeasurable_fun_sum
  intro i hi
  have hi' := Finset.mem_range.mp hi
  let F (ω : Ω) := log (s.obs i ω + (m.estimate n ω).1) +
    log (2 + (m.estimate n ω).2 - s.obs i ω) + smoothPart (m.estimate n ω) (s.obs i ω)
  have hf : AEMeasurable F P := by
    have hx := (s.law i).aemeasurable
    have hq := (m.measurable_estimate n).aemeasurable (μ := P)
    unfold F smoothPart pairRadicand pairRadius pairCenter
    fun_prop
  have ht := fitted_density_measurable
    (subuniformParam_cap (by norm_num : (0 : ℝ) < 1/2) (by norm_num)).1
  apply (hf.sub ((Real.measurable_log.comp ht).comp_aemeasurable (s.law i).aemeasurable)).congr
  filter_upwards [criticalPair_fit_root s m hm (Nat.zero_le i |>.trans_lt hi')] with ω h
  rw [pairLog_exact h.1 (h.2.1 ⟨i,hi'⟩)]
  unfold F smoothPart
  simp only [Pi.sub_apply,Function.comp_apply]
  ring

private theorem optimized_error {q u : ℝ × ℝ} {H ε : ℝ}
    (hl : ‖q - u‖ < min 1 (ε / 2))
    (ha : |H - (q.1 * u.1 + q.2 * u.2 - (q.1 ^ 2 + q.2 ^ 2) / 2)| < ε / 2) :
    ‖(q, H) - (u, (u.1 ^ 2 + u.2 ^ 2) / 2)‖ < ε := by
  rw [Prod.norm_def, Prod.fst_sub, Prod.snd_sub, max_lt_iff, Real.norm_eq_abs]
  refine ⟨by linarith [(lt_min_iff.mp hl).2, norm_nonneg (q - u)],?_⟩
  rw [Prod.norm_def,Prod.fst_sub,Prod.snd_sub,Real.norm_eq_abs,Real.norm_eq_abs] at hl
  have hsq {x : ℝ} (h : |x| < min 1 (ε / 2)) : x ^ 2 < ε / 2 := by
    obtain ⟨h1,h2⟩ := lt_min_iff.mp h
    rw [←sq_abs, sq]
    exact (mul_le_of_le_one_right (abs_nonneg x) h1.le).trans_lt h2
  obtain ⟨h1,h2⟩ := max_lt_iff.mp hl
  dsimp only
  apply abs_lt.mpr
  constructor <;> nlinarith only [hsq h1,hsq h2,(abs_lt.mp ha).1,(abs_lt.mp ha).2,
    sq_nonneg (q.1-u.1),sq_nonneg (q.2-u.2)]

/-- The normalized maximizing endpoints and their achieved log likelihood
gain converge jointly to the Gaussian vector and half its squared length.
This applies to every measurable global choice in `CriticalPairFits`. -/
theorem criticalPair_optimized_joint (s : IIDSample P (law (subuniformParam (1 / 2))))
    (m : EstimatorSequence Ω (ℝ × ℝ)) (hm : CriticalPairFits s m) :
    TendstoInDistribution (fun n ω ↦
      (criticalRate n • m.estimate n ω, criticalPairOptimized s m n ω))
      atTop (fun z : ℝ × ℝ ↦ (z, (z.1 ^ 2 + z.2 ^ 2) / 2)) (fun _ ↦ P)
      ((gaussianReal 0 1).prod (gaussianReal 0 1)) := by
  let f (z : ℝ × ℝ) := (z,(z.1^2+z.2^2)/2)
  let q (n : ℕ) (ω : Ω) := criticalRate n • m.estimate n ω
  have hh := (pairTruthScore_limit s).continuous_comp (show Continuous f by unfold f; fun_prop)
  apply limit_of_sub_tendstoInMeasure hh
  · intro n
    exact ((m.measurable_estimate n).const_smul (criticalRate n)).aemeasurable.prodMk
      (criticalPairOptimized_measurable s m hm n)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have hl : ∀ᶠ i in Face.highProbability P,
      ‖q i.1 i.2 - pairTruthScore s i.1 i.2‖ < min 1 (ε / 2) := by
    rw [Face.highProbability_iff]
    simpa only [not_lt,show ((0,0) : ℝ × ℝ) = 0 by rfl,sub_zero,q] using
      (tendstoInMeasure_iff_norm.mp (criticalPair_linearization s m hm)
        (min 1 (ε / 2)) (lt_min one_pos (half_pos hε)))
  have hgood : ∀ᶠ i in Face.highProbability P,
      ‖(q i.1 i.2,criticalPairOptimized s m i.1 i.2) - f (pairTruthScore s i.1 i.2)‖ < ε := by
    apply Face.highProbability_of_bounded (criticalPair_tight s m hm)
    intro K hK
    have hu : ∀ᶠ i in Face.highProbability P, ∀ z w : ℝ, |z| ≤ K → |w| ≤ K →
        (∀ j < i.1, 0 < density (s.obs j i.2)
          (pairParam (z / criticalRate i.1,w / criticalRate i.1))) ∧
        |criticalPairContrast s i.1 i.2 z w -
          (z * (pairTruthScore s i.1 i.2).1 + w * (pairTruthScore s i.1 i.2).2 -
            (z^2+w^2)/2)| < ε / 2 := criticalPair_uniform_likelihood s hK (half_pos hε)
    filter_upwards [hu,hl,Face.highProbability_atTop P
      (criticalRate_atTop.eventually (eventually_gt_atTop 0))] with i hU hL hr
    intro hbound
    change ‖q i.1 i.2‖ ≤ K at hbound
    rw [Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs,max_le_iff] at hbound
    have h := (hU _ _ hbound.1 hbound.2).2
    have he : criticalPairContrast s i.1 i.2 (q i.1 i.2).1 (q i.1 i.2).2 =
        criticalPairOptimized s m i.1 i.2 := by
      simp only [criticalPairContrast,criticalPairOptimized,q, Prod.smul_fst,Prod.smul_snd,
        smul_eq_mul,mul_div_cancel_left₀ _ hr.ne',Prod.mk.eta]
    rw [he] at h
    exact optimized_error hL h
  simpa only [not_lt,sub_zero,q,Function.comp_apply] using Face.highProbability_iff.mp hgood

end Asymptotics.TukeyLambdaRegular
