module

public import Asymptotics.Confine.Basic
public import Asymptotics.Local.Gaussian
public import Asymptotics.Held.Limit
public import UnivariateML.Family.FoldedNormal
import Mathlib.Probability.Distributions.Gaussian.Real
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.SpecialFunctions.Trigonometric.DerivHyp
import Mathlib.Analysis.SpecialFunctions.Gaussian.GaussianIntegral
import Mathlib.MeasureTheory.Integral.Bochner.Set
import Mathlib.Tactic.FinCases

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace BigOperators

namespace Asymptotics.Foldnorm

abbrev Parameter := EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

def domain : Set Parameter := {p | 0 ≤ p 0 ∧ 0 < p 1}
def regularDomain : Set Parameter := {p | 0 < p 0 ∧ 0 < p 1}

noncomputable def law (p : Parameter) : Measure ℝ :=
  (gaussianReal (p 0) ⟨(p 1)^2, sq_nonneg _⟩).map abs

noncomputable instance (p : Parameter) : IsProbabilityMeasure (law p) :=
  by
    unfold law
    exact (Measure.isProbabilityMeasure_map_iff (μ := gaussianReal (p 0) ⟨(p 1)^2, sq_nonneg _⟩) continuous_abs.measurable.aemeasurable).2 (instIsProbabilityMeasureGaussianReal _ _)

noncomputable def logDensity (x : ℝ) (p : Parameter) : ℝ :=
  - Real.log (p 1) - Real.log (2 * Real.pi) / 2
  - (x - p 0)^2 / (2*(p 1)^2)
  + Real.log (1 + Real.exp (-(2 * p 0 * x) / (p 1)^2))

theorem measurable_logDensity (p : Parameter) : Measurable (fun x ↦ logDensity x p) := by
  unfold logDensity
  fun_prop

theorem continuousOn_logDensity (x : ℝ) :
    ContinuousOn (logDensity x) domain := by
  intro p hp
  have hs : 0 < p 1 := hp.2
  unfold logDensity
  fun_prop (disch := positivity)

theorem ae_nonnegative (p : Parameter) : ∀ᵐ x ∂law p, 0 ≤ x := by
  unfold law
  rw [ae_map_iff continuous_abs.measurable.aemeasurable (measurableSet_Ici : MeasurableSet (Ici (0:ℝ)))]
  exact ae_of_all _ abs_nonneg

theorem logDensity_eq_log_atlas (p : Parameter) (hs : 0 < p 1) (x : ℝ) :
    logDensity x p = Real.log (UnivariateML.FoldedNormal.density x (p 0) ((p 1)^2)) := by
  have h := UnivariateML.FoldedNormal.avg_log_density (n := 1) (by decide) (fun _ ↦ x)
    (p 0) (sq_pos_of_pos hs)
  simp [UnivariateML.FoldedNormal.avg, UnivariateML.FoldedNormal.logLik, UnivariateML.FoldedNormal.D] at h
  unfold logDensity
  linarith

theorem logDensity_upper (p : Parameter) (hp : p ∈ domain) {x : ℝ} (hx : 0 ≤ x) :
    logDensity x p ≤ Real.log 2 - Real.log (2*Real.pi)/2 -
      Real.log (p 1) - (x-p 0)^2/(2*(p 1)^2) := by
  have he : Real.exp (-(2 * p 0 * x) / (p 1)^2) ≤ 1 :=
    Real.exp_le_one_iff.mpr (div_nonpos_of_nonpos_of_nonneg
      (neg_nonpos.mpr (mul_nonneg (mul_nonneg (by norm_num) hp.1) hx)) (sq_nonneg _))
  have h := Real.log_le_log (by positivity : 0 < 1 + Real.exp (-(2*p 0*x)/(p 1)^2)) (show _ ≤ 2 by linarith)
  unfold logDensity
  linarith

theorem integrable_abs_pow (p : Parameter) (k : ℕ) :
    Integrable (fun x : ℝ ↦ |x|^k) (law p) := by
  unfold law
  rw [integrable_map_measure (by fun_prop) continuous_abs.measurable.aemeasurable]
  letI : IsProbabilityMeasure (gaussianReal (p 0) ⟨(p 1)^2, sq_nonneg _⟩) :=
    instIsProbabilityMeasureGaussianReal _ _
  have h := (memLp_id_gaussianReal (μ := p 0) (v := ⟨(p 1)^2, sq_nonneg _⟩)
    (p := (k : ℝ≥0))).integrable_norm_pow' (p := k)
  simpa [Function.comp_def, Real.norm_eq_abs] using h

theorem density_even (p : Parameter) (hs : 0 < p 1) (x : ℝ) :
    logDensity (-x) p = logDensity x p := by
  rw [logDensity_eq_log_atlas p hs, logDensity_eq_log_atlas p hs]
  congr 1
  unfold UnivariateML.FoldedNormal.density
  rw [show (-x - p 0)^2 = (x + p 0)^2 by ring,
      show (-x + p 0)^2 = (x - p 0)^2 by ring, add_comm]

theorem law_integral_even (p : Parameter) (f : ℝ → ℝ) (hf : AEStronglyMeasurable f (law p))
    (hev : ∀ x, f (-x) = f x) :
    (∫ x, f x ∂law p) = ∫ x, f x ∂gaussianReal (p 0) ⟨(p 1)^2, sq_nonneg _⟩ := by
  rw [law, integral_map continuous_abs.measurable.aemeasurable hf]
  apply integral_congr_ae
  refine ae_of_all _ fun x ↦ ?_
  change f |x| = f x
  rcases le_total 0 x with hx | hx
  · rw [abs_of_nonneg hx]
  · rw [abs_of_nonpos hx, hev]

theorem memLp_id (p : Parameter) (q : ℝ≥0) : MemLp (fun x : ℝ ↦ x) q (law p) := by
  unfold law
  rw [memLp_map_measure_iff (by fun_prop) continuous_abs.measurable.aemeasurable]
  simpa only [Function.comp_def, Real.norm_eq_abs, id_eq] using
    (memLp_id_gaussianReal (μ := p 0) (v := ⟨(p 1)^2, sq_nonneg _⟩) q).norm

theorem law_singleton (p : Parameter) (hs : 0 < p 1) (x : ℝ) :
    law p {x} = 0 := by
  unfold law
  rw [Measure.map_apply continuous_abs.measurable (measurableSet_singleton x)]
  have hsub : abs ⁻¹' ({x} : Set ℝ) ⊆ {x, -x} := by
    intro y hy
    change |y| = x at hy
    rcases le_total 0 y with h | h
    · left
      simpa [abs_of_nonneg h] using hy
    · right
      simpa [abs_of_nonpos h] using congrArg Neg.neg hy
  haveI : NullSingletonClass (gaussianReal (p 0) ⟨(p 1)^2, sq_nonneg _⟩) :=
    nullSingletonClass_gaussianReal (by intro he; have hh := congrArg NNReal.toReal he; exact (sq_pos_of_pos hs).ne' hh)
  have hz : (gaussianReal (p 0) ⟨(p 1)^2, sq_nonneg _⟩) ({x} ∪ {-x}) = 0 := by
    apply le_antisymm _ bot_le
    exact (measure_union_le _ _).trans (by rw [measure_singleton, measure_singleton, add_zero]; exact bot_le)
  exact le_antisymm ((measure_mono hsub).trans (le_of_eq hz)) bot_le

theorem variance_pos (p : Parameter) (hs : 0 < p 1) :
    0 < Var[(fun x : ℝ ↦ x); law p] := by
  by_contra! h
  have he := ae_eq_integral_of_variance_eq_zero (memLp_id p 2)
    (le_antisymm h (variance_nonneg _ _))
  have hh : law p {x | x = ∫ y, y ∂law p}ᶜ = 0 := mem_ae_iff.mp he
  have hzero := law_singleton p hs (∫ y, y ∂law p)
  have hsum := measure_add_measure_compl (μ := law p) (measurableSet_singleton (∫ y, y ∂law p))
  rw [hzero] at hsum
  have he' : {x | x = ∫ y, y ∂law p} = {∫ y, y ∂law p} := rfl
  rw [he'] at hh
  rw [hh, add_zero, measure_univ] at hsum
  exact zero_ne_one hsum

theorem integrable_logDensity (p w : Parameter) (hw : w ∈ domain) :
    Integrable (fun x ↦ logDensity x w) (law p) := by
  have hs : 0 < w 1 := hw.2
  have hi := (memLp_id p 2).sub (memLp_const (w 0) : MemLp (fun _ : ℝ ↦ w 0) 2 (law p))
  have hquad : Integrable (fun x : ℝ ↦ (x-w 0)^2) (law p) :=
    hi.integrable_sq
  have hlog : Integrable (fun x : ℝ ↦ Real.log (1+Real.exp (-(2*w 0*x)/(w 1)^2))) (law p) := by
    apply (integrable_const (Real.log 2 : ℝ)).mono' ((Real.measurable_log.comp (by fun_prop)).aestronglyMeasurable)
    filter_upwards [ae_nonnegative p] with x hx
    have he : Real.exp (-(2*w 0*x)/(w 1)^2) ≤ 1 :=
      Real.exp_le_one_iff.mpr (div_nonpos_of_nonpos_of_nonneg
        (neg_nonpos.mpr (mul_nonneg (mul_nonneg (by norm_num) hw.1) hx)) (sq_nonneg _))
    change ‖Real.log (1+Real.exp (-(2*w 0*x)/(w 1)^2))‖ ≤ Real.log 2
    rw [Real.norm_of_nonneg (Real.log_nonneg (by linarith [Real.exp_pos (-(2*w 0*x)/(w 1)^2)]))]
    exact Real.log_le_log (by positivity) (by linarith)
  unfold logDensity
  exact ((integrable_const (-Real.log (w 1)-Real.log (2*Real.pi)/2)).sub
    (hquad.div_const _)).add hlog

/-- Uniform deterministic coercivity of the two-moment upper criterion.
This includes the case in which location and scale escape jointly. -/
theorem upper_confines (C D M V : ℝ) (hV : 0 < V) (hM : 0 ≤ M) :
    ∃ a b B : ℝ, 0 < a ∧ a ≤ b ∧ 0 ≤ B ∧
      ∀ (m v μ σ : ℝ), |m| ≤ M → V ≤ v → 0 ≤ μ → 0 < σ →
        -D ≤ C - Real.log σ - (v+(m-μ)^2)/(2*σ^2) →
          a ≤ σ ∧ σ ≤ b ∧ μ ≤ B := by
  let A := max (max 1 (4/V)) (|C+D|+1)
  have hA : 0 < A := lt_of_lt_of_le zero_lt_one
    ((le_max_left _ _).trans (le_max_left _ _))
  let a := A⁻¹
  let b := max a (Real.exp (C+D))
  let B := M + b * (|C+D-Real.log a|+2)
  have ha : 0 < a := inv_pos.mpr hA
  have hab : a ≤ b := le_max_left _ _
  have hb : 0 < b := ha.trans_le hab
  refine ⟨a,b,B,ha,hab,by dsimp [B]; positivity,?_⟩
  intro m v μ σ hm hv hμ hs hl
  have hsq : 0 ≤ v+(m-μ)^2 := add_nonneg (hV.le.trans hv) (sq_nonneg _)
  have hb' : σ ≤ b := by
    have hh := neg_nonpos.mpr (div_nonneg hsq (by positivity : 0 ≤ 2*σ^2))
    have hlog : Real.log σ ≤ C+D := by linarith
    exact ((Real.log_le_iff_le_exp hs).mp hlog).trans (le_max_right _ _)
  have ha' : a ≤ σ := by
    by_contra! h
    have ht : A < σ⁻¹ := by
      have hh := inv_lt_inv₀ ha hs |>.2 h
      simpa [a] using hh
    have h₁ : 4/V ≤ A := (le_max_right _ _).trans (le_max_left _ _)
    have h₂ : |C+D|+1 ≤ A := le_max_right _ _
    have hlog := Real.log_le_sub_one_of_pos (inv_pos.mpr hs)
    rw [Real.log_inv] at hlog
    have hmul : 4 ≤ V * σ⁻¹ := by
      have hh := (div_le_iff₀ hV).mp (h₁.trans ht.le)
      linarith
    have hmul' := mul_le_mul_of_nonneg_right hmul (inv_pos.mpr hs).le
    have hquad : V * (σ⁻¹)^2 / 2 ≤ (v+(m-μ)^2)/(2*σ^2) := by
      rw [inv_pow]
      have he : V * (σ^2)⁻¹ / 2 = V/(2*σ^2) := by ring
      rw [he]
      exact div_le_div_of_nonneg_right (hv.trans (le_add_of_nonneg_right (sq_nonneg _))) (by positivity)
    have ht' : C+D < σ⁻¹ := (lt_of_le_of_lt (le_abs_self _) (by linarith [h₂])).trans ht
    nlinarith only [hlog,hl,hquad,hmul',ht']
  refine ⟨ha',hb',?_⟩
  by_contra! hμB
  let R := |C+D-Real.log a|+2
  have hR : 0 < R := by dsimp [R]; positivity
  have hmb : m ≤ M := (abs_le.mp hm).2
  have hdist : σ*R < μ-m := by
    have hh := mul_le_mul_of_nonneg_right hb' hR.le
    change M+b*R < μ at hμB
    linarith
  have hratio : R < (μ-m)/σ := (lt_div_iff₀ hs).mpr (by simpa [mul_comm] using hdist)
  have hratio' : 0 < (μ-m)/σ := hR.trans hratio
  have hsq' := pow_lt_pow_left₀ hratio hR.le (n := 2) (by decide)
  have hlog := Real.log_le_log ha ha'
  have hquad : ((μ-m)/σ)^2/2 ≤ (v+(m-μ)^2)/(2*σ^2) := by
    rw [div_pow]
    have he : (μ-m)^2/σ^2/2 = (m-μ)^2/(2*σ^2) := by ring
    rw [he]
    exact div_le_div_of_nonneg_right (le_add_of_nonneg_left (hV.le.trans hv)) (by positivity)
  have hRbound : C+D-Real.log a < R^2/2 := by
    dsimp [R]
    nlinarith [le_abs_self (C+D-Real.log a), abs_nonneg (C+D-Real.log a)]
  linarith

local notation "C" => (Real.log 2 - Real.log (2*Real.pi)/2)

theorem empirical_upper {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {p : Parameter} (sample : IIDSample P (law p)) {n : ℕ} (hn : 0 < n) (ω : Ω)
    (hx : ∀ i, 0 ≤ sample.obs i ω) {w : Parameter} (hw : w ∈ domain) :
    empiricalMean sample (fun x ↦ logDensity x w) n ω ≤ C - Real.log (w 1) -
      (empiricalMean sample (fun x ↦ x^2) n ω -
      (empiricalMean sample id n ω)^2 +
        (empiricalMean sample id n ω - w 0)^2)/(2*(w 1)^2) := by
  have hnR : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  have hsum := Finset.sum_le_sum (s := Finset.range n)
    (fun i _ ↦ logDensity_upper w hw (hx i))
  have hh := mul_le_mul_of_nonneg_left hsum (inv_nonneg.mpr (Nat.cast_nonneg n : (0:ℝ) ≤ n))
  have hquad : ∑ i ∈ Finset.range n, (sample.obs i ω-w 0)^2 =
      (∑ i ∈ Finset.range n, (sample.obs i ω)^2) -
      2*(∑ i ∈ Finset.range n, sample.obs i ω)*(w 0) + n*(w 0)^2 := by
    simp only [sub_sq, Finset.sum_add_distrib, Finset.sum_sub_distrib,
      Finset.sum_const, Finset.card_range, nsmul_eq_mul]
    rw [← Finset.sum_mul, ← Finset.mul_sum]
  simp only [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_range, nsmul_eq_mul,
    ← Finset.sum_div] at hh
  rw [hquad] at hh
  unfold empiricalMean
  simp only [smul_eq_mul, id_eq]
  convert hh using 1
  · field_simp [hnR, hw.2.ne']
    ring


def box (a b B : ℝ) : Set Parameter :=
  {w | 0 ≤ w 0 ∧ w 0 ≤ B ∧ a ≤ w 1 ∧ w 1 ≤ b}

theorem box_subset (a b B : ℝ) (ha : 0 < a) : box a b B ⊆ domain :=
  fun _ hw ↦ ⟨hw.1, ha.trans_le hw.2.2.1⟩

private theorem empirical_aemeasurable {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {p : Parameter} (sample : IIDSample P (law p))
    {f : ℝ → ℝ} (hf : Measurable f) (n : ℕ) :
    AEMeasurable (empiricalMean sample f n) P := by
  unfold empiricalMean
  exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hf.comp_aemeasurable
    (sample.law i).aemeasurable).const_smul (n:ℝ)⁻¹

/-- Uniform physical-coordinate confinement, including the half-normal edge
and all simultaneous location/scale escapes. -/
theorem confined {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p)) :
    ∃ a b B : ℝ, 0 < a ∧ a ≤ b ∧ 0 ≤ B ∧
      Excludes P (meanGap sample logDensity p) (domain \ box a b B) 1 := by
  let u := ∫ x, x ∂law p
  let v := Var[(fun x : ℝ ↦ x); law p]
  let t := ∫ x, logDensity x p ∂law p
  let M := |u|+1
  let D := |t|+2
  have hv : 0 < v := variance_pos p hp.2
  have hM : 0 ≤ M := by dsimp [M]; positivity
  obtain ⟨a,b,B,ha,hab,hB,hbox⟩ := upper_confines C D M (v/2) (by positivity) hM
  let m n ω := empiricalMean sample id n ω
  let q n ω := empiricalMean sample (fun x ↦ x^2) n ω - (m n ω)^2
  let r n ω := empiricalMean sample (fun x ↦ logDensity x p) n ω
  let G n : Set Ω := {ω | |m n ω| < M ∧ v/2 < q n ω ∧ -D+1 < r n ω}
  have hGm (n : ℕ) : NullMeasurableSet (G n) P := by
    have hm := empirical_aemeasurable sample measurable_id n
    have hq := (empirical_aemeasurable sample (by fun_prop : Measurable (fun x : ℝ ↦ x^2)) n).sub (hm.pow_const 2)
    have hr := empirical_aemeasurable sample (measurable_logDensity p) n
    exact (((continuous_abs.measurable.comp_aemeasurable hm).nullMeasurableSet_preimage measurableSet_Iio).inter
      ((hq.nullMeasurableSet_preimage measurableSet_Ioi).inter
        (hr.nullMeasurableSet_preimage measurableSet_Ioi)))
  have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure hGm
    have h1 := sample.empiricalMean_tendsto_ae measurable_id ((memLp_id p 2).integrable (by norm_num))
    have h2 := sample.empiricalMean_tendsto_ae (by fun_prop : Measurable (fun x : ℝ ↦ x^2))
      (memLp_id p 2).integrable_sq
    have h3 := sample.empiricalMean_tendsto_ae (measurable_logDensity p) (integrable_logDensity p p hp)
    filter_upwards [h1,h2,h3] with ω h1 h2 h3
    have hq : Tendsto (fun n ↦ q n ω) atTop (𝓝 v) := by
      rw [show v = (∫ x, x^2 ∂law p) - u^2 by
        exact variance_eq_sub (memLp_id p 2)]
      exact h2.sub (h1.pow 2)
    filter_upwards [h1.abs.eventually (Iio_mem_nhds (show |u| < M by dsimp [M]; linarith)),
      hq.eventually (Ioi_mem_nhds (show v/2 < v by linarith)),
      h3.eventually (Ioi_mem_nhds (show -D+1 < t by dsimp [D]; linarith [neg_le_abs t]))]
      with n h₁ h₂ h₃
    exact ⟨h₁,h₂,h₃⟩
  let E : Set Ω := {ω | ∀ i, 0 ≤ sample.obs i ω}
  have hE : P Eᶜ = 0 := by
    apply mem_ae_iff.mp
    apply ae_all_iff.mpr
    intro i
    have h := ae_nonnegative p
    rw [← (sample.law i).map_eq] at h
    exact ae_of_ae_map (sample.law i).aemeasurable h
  refine ⟨a,b,B,ha,hab,hB,fun n ↦ if n=0 then ∅ else G n ∩ E,?_,?_⟩
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    rw [if_neg hn.ne', compl_inter]
    exact (measure_union_le _ _).trans_eq (by rw [hE,add_zero])
  · intro n ω hω w hw
    by_cases hn : n=0
    · simp [hn] at hω
    change ω ∈ (if n=0 then ∅ else G n ∩ E) at hω
    rw [if_neg hn] at hω
    have hGn : |m n ω| < M ∧ v/2 < q n ω ∧ -D+1 < r n ω := hω.1
    have hEn : ∀ i, 0 ≤ sample.obs i ω := hω.2
    have hu := empirical_upper sample (Nat.pos_of_ne_zero hn) ω hEn hw.1
    have hbad : empiricalMean sample (fun x ↦ logDensity x w) n ω < -D := by
      by_contra! h
      have hb' := hbox (m n ω) (q n ω) (w 0) (w 1) hGn.1.le hGn.2.1.le
        hw.1.1 hw.1.2 (h.trans hu)
      exact hw.2 ⟨hw.1.1,hb'.2.2,hb'.1,hb'.2.1⟩
    unfold meanGap
    change 1 < r n ω - _
    linarith [hGn.2.2]

theorem box_compact (a b B : ℝ) : IsCompact (box a b B) := by
  let S : Set (Fin 2 → ℝ) := univ.pi (fun i ↦ if i=0 then Icc 0 B else Icc a b)
  have hc : IsCompact S := isCompact_univ_pi fun i ↦ by split_ifs <;> exact isCompact_Icc
  have he : box a b B = WithLp.toLp 2 '' S := by
    ext p
    constructor
    · intro hp
      refine ⟨WithLp.ofLp p,?_,rfl⟩
      intro i _
      fin_cases i
      · simpa using And.intro hp.1 hp.2.1
      · simpa using And.intro hp.2.2.1 hp.2.2.2
    · rintro ⟨q,hq,rfl⟩
      have h0 : q 0 ∈ Icc 0 B := by simpa using hq 0 (mem_univ _)
      have h1 : q 1 ∈ Icc a b := by simpa using hq 1 (mem_univ _)
      exact ⟨h0.1,h0.2,h1.1,h1.2⟩
  rw [he]
  exact hc.image (PiLp.continuous_toLp _ _)

def varNN (p : Parameter) : ℝ≥0 := ⟨(p 1)^2,sq_nonneg _⟩
theorem varNN_ne (p : Parameter) (hs : 0 < p 1) : varNN p ≠ 0 := by
  intro he
  exact (sq_pos_of_pos hs).ne' (congrArg NNReal.toReal he)

noncomputable def symDensity (p : Parameter) (x : ℝ) : ℝ :=
  (gaussianPDFReal (p 0) (varNN p) x + gaussianPDFReal (-p 0) (varNN p) x)/2

theorem symDensity_pos (p : Parameter) (hs : 0 < p 1) (x : ℝ) :
    0 < symDensity p x := by
  unfold symDensity
  exact div_pos (add_pos (gaussianPDFReal_pos _ _ _ (varNN_ne p hs))
    (gaussianPDFReal_pos _ _ _ (varNN_ne p hs))) (by norm_num)

theorem symDensity_integrable (p : Parameter) : Integrable (symDensity p) := by
  unfold symDensity
  exact ((integrable_gaussianPDFReal _ _).add (integrable_gaussianPDFReal _ _)).div_const _

theorem symDensity_integral (p : Parameter) (hs : 0 < p 1) :
    (∫ x, symDensity p x) = 1 := by
  unfold symDensity
  rw [integral_div, integral_add (integrable_gaussianPDFReal _ _) (integrable_gaussianPDFReal _ _),
    integral_gaussianPDFReal_eq_one _ (varNN_ne p hs),
    integral_gaussianPDFReal_eq_one _ (varNN_ne p hs)]
  norm_num

theorem symDensity_eq (p : Parameter) (hs : 0 < p 1) (x : ℝ) :
    symDensity p x = UnivariateML.FoldedNormal.density x (p 0) ((p 1)^2)/2 := by
  unfold symDensity UnivariateML.FoldedNormal.density gaussianPDFReal
  rw [show (varNN p : ℝ) = (p 1)^2 from rfl]
  rw [show x - -p 0 = x+p 0 by ring]
  ring

theorem logDensity_eq_sym (p : Parameter) (hs : 0 < p 1) (x : ℝ) :
    logDensity x p = Real.log (symDensity p x) + Real.log 2 := by
  rw [logDensity_eq_log_atlas p hs, symDensity_eq p hs,
    Real.log_div (by
      unfold UnivariateML.FoldedNormal.density; positivity) (by norm_num)]
  ring

theorem continuous_symDensity (p : Parameter) : Continuous (symDensity p) := by
  unfold symDensity gaussianPDFReal
  fun_prop

theorem weighted_integrable {p : Parameter} (hs : 0 < p 1)
    (f : ℝ → ℝ) (hf : Integrable f (law p)) (hm : Measurable f)
    (hev : ∀ x, f (-x) = f x) :
    Integrable (fun x ↦ symDensity p x * f x) := by
  have hg : Integrable f (gaussianReal (p 0) (varNN p)) := by
    have hg' := (integrable_map_measure hf.aestronglyMeasurable continuous_abs.measurable.aemeasurable).mp hf
    apply hg'.congr
    apply ae_of_all _
    intro x
    change f |x| = f x
    rcases le_total 0 x with hx | hx
    · rw [abs_of_nonneg hx]
    · rw [abs_of_nonpos hx, hev]
  have hgneg : Integrable f (gaussianReal (-p 0) (varNN p)) := by
    rw [← gaussianReal_map_neg]
    apply (integrable_map_measure hm.aestronglyMeasurable (by fun_prop)).mpr
    exact hg.congr (ae_of_all _ fun x ↦ (hev x).symm)
  have h1 : Integrable (fun x ↦ gaussianPDFReal (p 0) (varNN p) x * f x) := by
    rw [gaussianReal_of_var_ne_zero _ (varNN_ne p hs), integrable_withDensity_iff_integrable_smul'
      (measurable_gaussianPDF _ _) (ae_of_all _ fun _ ↦ gaussianPDF_lt_top)] at hg
    simpa [gaussianPDF, ENNReal.toReal_ofReal (gaussianPDFReal_nonneg _ _ _), smul_eq_mul] using hg
  have h2 : Integrable (fun x ↦ gaussianPDFReal (-p 0) (varNN p) x * f x) := by
    rw [gaussianReal_of_var_ne_zero _ (varNN_ne p hs), integrable_withDensity_iff_integrable_smul'
      (measurable_gaussianPDF _ _) (ae_of_all _ fun _ ↦ gaussianPDF_lt_top)] at hgneg
    simpa [gaussianPDF, ENNReal.toReal_ofReal (gaussianPDFReal_nonneg _ _ _), smul_eq_mul] using hgneg
  apply ((h1.add h2).div_const 2).congr
  exact ae_of_all _ fun x ↦ by unfold symDensity; simp only [Pi.add_apply]; ring

theorem law_integral_sym {p : Parameter} (hs : 0 < p 1) (f : ℝ → ℝ)
    (hf : Integrable f (law p)) (hm : Measurable f)
    (hev : ∀ x, f (-x) = f x) :
    (∫ x, f x ∂law p) = ∫ x, symDensity p x * f x := by
  have hg : Integrable f (gaussianReal (p 0) (varNN p)) := by
    have hg' := (integrable_map_measure hf.aestronglyMeasurable continuous_abs.measurable.aemeasurable).mp hf
    apply hg'.congr
    apply ae_of_all _
    intro x
    change f |x| = f x
    rcases le_total 0 x with hx | hx
    · rw [abs_of_nonneg hx]
    · rw [abs_of_nonpos hx, hev]
  have hgneg : Integrable f (gaussianReal (-p 0) (varNN p)) := by
    rw [← gaussianReal_map_neg]
    apply (integrable_map_measure hm.aestronglyMeasurable (by fun_prop)).mpr
    exact hg.congr (ae_of_all _ fun x ↦ (hev x).symm)
  have h1 : Integrable (fun x ↦ gaussianPDFReal (p 0) (varNN p) x * f x) := by
    rw [gaussianReal_of_var_ne_zero _ (varNN_ne p hs), integrable_withDensity_iff_integrable_smul'
      (measurable_gaussianPDF _ _) (ae_of_all _ fun _ ↦ gaussianPDF_lt_top)] at hg
    simpa [gaussianPDF, ENNReal.toReal_ofReal (gaussianPDFReal_nonneg _ _ _), smul_eq_mul] using hg
  have h2 : Integrable (fun x ↦ gaussianPDFReal (-p 0) (varNN p) x * f x) := by
    rw [gaussianReal_of_var_ne_zero _ (varNN_ne p hs), integrable_withDensity_iff_integrable_smul'
      (measurable_gaussianPDF _ _) (ae_of_all _ fun _ ↦ gaussianPDF_lt_top)] at hgneg
    simpa [gaussianPDF, ENNReal.toReal_ofReal (gaussianPDFReal_nonneg _ _ _), smul_eq_mul] using hgneg
  have he : (∫ x, f x ∂gaussianReal (-p 0) (varNN p)) = ∫ x, f x ∂gaussianReal (p 0) (varNN p) := by
    rw [← gaussianReal_map_neg, integral_map (by fun_prop) hm.aestronglyMeasurable]
    exact integral_congr_ae (ae_of_all _ hev)
  have h₁ := integral_gaussianReal_eq_integral_smul (μ := p 0) (f := f) (varNN_ne p hs)
  have h₂ := integral_gaussianReal_eq_integral_smul (μ := -p 0) (f := f) (varNN_ne p hs)
  simp only [smul_eq_mul] at h₁ h₂
  rw [law_integral_even p f hf.aestronglyMeasurable hev]
  change (∫ x, f x ∂gaussianReal (p 0) (varNN p)) = _
  simp_rw [show ∀ x, symDensity p x * f x =
    (gaussianPDFReal (p 0) (varNN p) x * f x + gaussianPDFReal (-p 0) (varNN p) x * f x)/2
    from fun x ↦ by unfold symDensity; ring]
  rw [integral_div, integral_add h1 h2, ← h₁, ← h₂, he]
  ring

theorem correction_bound (p : Parameter) (hp : p ∈ domain) {x : ℝ} (hx : 0 ≤ x) :
    Real.log (1 + Real.exp (-(2*p 0*x)/(p 1)^2)) ∈ Icc 0 (Real.log 2) := by
  have he := Real.exp_le_one_iff.mpr (div_nonpos_of_nonpos_of_nonneg
    (neg_nonpos.mpr (mul_nonneg (mul_nonneg (by norm_num : (0:ℝ) ≤ 2) hp.1) hx))
    (sq_nonneg (p 1)))
  constructor
  · exact Real.log_nonneg (by linarith [Real.exp_pos (-(2*p 0*x)/(p 1)^2)])
  · exact Real.log_le_log (by positivity) (by linarith)

theorem bounded_quadratic_coefficients {A B C0 D : ℝ}
    (h : ∀ x ≥ (0:ℝ), |A*x^2+B*x+C0| ≤ D) : A = 0 ∧ B = 0 := by
  let f := fun x : ℝ ↦ A*x^2+B*x+C0
  have hA : ∀ x ≥ (0:ℝ), |2*A*x^2| ≤ 4*D := by
    intro x hx
    have he : 2*A*x^2 = f (2*x) - f x - f x + f 0 := by dsimp [f]; ring
    rw [he]
    have h1 := abs_add_le (f (2*x) - f x - f x) (f 0)
    have h2 := abs_sub (f (2*x) - f x) (f x)
    have h3 := abs_sub (f (2*x)) (f x)
    linarith [h1,h2,h3,h (2*x) (by positivity),h x hx,h 0 le_rfl]
  have ha : A = 0 := by
    by_contra hne
    have hpos : 0 < |A| := abs_pos.mpr hne
    obtain ⟨x,hx⟩ := exists_gt (max 1 (4*D/|A|))
    have hx1 : 1 < x := (le_max_left _ _).trans_lt hx
    have hx2 : 4*D < x*|A| := (div_lt_iff₀ hpos).mp ((le_max_right _ _).trans_lt hx)
    have h' := hA x (by linarith)
    rw [abs_mul,abs_mul,abs_of_nonneg (by norm_num : (0:ℝ) ≤ 2),
      abs_of_nonneg (sq_nonneg x)] at h'
    have hmul := mul_le_mul_of_nonneg_right (show x ≤ x^2 by nlinarith) hpos.le
    nlinarith
  refine ⟨ha,?_⟩
  by_contra hne
  have hpos : 0 < |B| := abs_pos.mpr hne
  obtain ⟨x,hx⟩ := exists_gt (max 1 (2*D/|B|))
  have hx1 : 0 < x := zero_lt_one.trans ((le_max_left _ _).trans_lt hx)
  have hx2 : 2*D < x*|B| := (div_lt_iff₀ hpos).mp ((le_max_right _ _).trans_lt hx)
  have h' := abs_sub (B*x+C0) C0
  rw [add_sub_cancel_right,abs_mul,abs_of_pos hx1] at h'
  have h0 := h 0 le_rfl
  have h1 := h x hx1.le
  simp [ha] at h0 h1
  linarith

theorem logDensity_identifiable {p w : Parameter} (hp : p ∈ domain) (hw : w ∈ domain)
    (h : ∀ x : ℝ, logDensity x p = logDensity x w) : p = w := by
  let a := 1/(2*(w 1)^2)-1/(2*(p 1)^2)
  let b := p 0/(p 1)^2-w 0/(w 1)^2
  let c := -Real.log (p 1) + Real.log (w 1) -(p 0)^2/(2*(p 1)^2)+(w 0)^2/(2*(w 1)^2)
  have hb : ∀ x ≥ (0:ℝ), |a*x^2+b*x+c| ≤ Real.log 2 := by
    intro x hx
    have hp' := correction_bound p hp hx
    have hw' := correction_bound w hw hx
    have he : a*x^2+b*x+c = Real.log (1+Real.exp (-(2*w 0*x)/(w 1)^2)) -
        Real.log (1+Real.exp (-(2*p 0*x)/(p 1)^2)) := by
      have hh := h x
      unfold logDensity at hh
      dsimp [a,b,c]
      ring_nf at hh ⊢
      linarith
    rw [he,abs_le]
    exact ⟨by linarith [hp'.2,hw'.1],by linarith [hp'.1,hw'.2]⟩
  obtain ⟨ha,hb⟩ := bounded_quadratic_coefficients hb
  have hs : p 1 = w 1 := by
    dsimp [a] at ha
    field_simp [hp.2.ne',hw.2.ne'] at ha
    nlinarith [hp.2,hw.2]
  have hm : p 0 = w 0 := by
    dsimp [b] at hb
    rw [hs] at hb
    field_simp [hw.2.ne'] at hb
    linarith
  ext i
  fin_cases i
  · exact hm
  · exact hs

theorem integral_logDensity_lt {p w : Parameter} (hp : p ∈ domain) (hw : w ∈ domain)
    (hne : w ≠ p) :
    (∫ x, logDensity x w ∂law p) < ∫ x, logDensity x p ∂law p := by
  let f := symDensity p
  let g := symDensity w
  let R := fun x ↦ logDensity x w - logDensity x p
  let F := fun x ↦ g x - f x - f x * R x
  have hf (x : ℝ) : 0 < f x := symDensity_pos p hp.2 x
  have hg (x : ℝ) : 0 < g x := symDensity_pos w hw.2 x
  have hR : Integrable R (law p) := (integrable_logDensity p w hw).sub (integrable_logDensity p p hp)
  have hmR : Measurable R := (measurable_logDensity w).sub (measurable_logDensity p)
  have hev : ∀ x, R (-x) = R x := fun x ↦ by dsimp [R]; rw [density_even w hw.2, density_even p hp.2]
  have hi := weighted_integrable hp.2 R hR hmR hev
  have hfi := symDensity_integrable p
  have hgi := symDensity_integrable w
  have hF : Continuous F := by
    have hlog (z : Parameter) (hz : z ∈ domain) : Continuous (fun x ↦ logDensity x z) := by
      simp_rw [logDensity_eq_sym z hz.2]
      exact ((continuous_symDensity z).log fun x ↦ (symDensity_pos z hz.2 x).ne').add continuous_const
    exact ((continuous_symDensity w).sub (continuous_symDensity p)).sub
      ((continuous_symDensity p).mul ((hlog w hw).sub (hlog p hp)))
  have he (x : ℝ) : F x = f x * (g x / f x - 1 - Real.log (g x/f x)) := by
    dsimp [F,R,f,g]
    rw [logDensity_eq_sym p hp.2, logDensity_eq_sym w hw.2,
      Real.log_div (hg x).ne' (hf x).ne']
    dsimp [f,g]
    field_simp [(symDensity_pos p hp.2 x).ne']
    ring
  have hn (x : ℝ) : 0 ≤ F x := by
    rw [he]
    exact mul_nonneg (hf x).le (sub_nonneg.mpr (Real.log_le_sub_one_of_pos (div_pos (hg x) (hf x))))
  obtain ⟨x,hx⟩ : ∃ x, f x ≠ g x := by
    by_contra! h
    apply hne.symm
    apply logDensity_identifiable hp hw
    intro x
    rw [logDensity_eq_sym p hp.2,logDensity_eq_sym w hw.2]
    exact congrArg (fun a : ℝ ↦ Real.log a + Real.log 2) (h x)
  have hs : 0 < F x := by
    rw [he]
    exact mul_pos (hf x) (sub_pos.mpr (Real.log_lt_sub_one_of_pos
      (div_pos (hg x) (hf x)) (by intro h; exact hx ((div_eq_iff (hf x).ne').mp h |>.trans (one_mul _) |>.symm))))
  have hpos := integral_pos_of_integrable_nonneg_ne_zero hF
    ((hgi.sub hfi).sub hi) hn (x := x) hs.ne'
  rw [show (∫ x, F x) = (∫ x, g x-f x) - ∫ x, f x*R x from integral_sub (hgi.sub hfi) hi,
    integral_sub hgi hfi, show (∫ x, g x) = 1 from symDensity_integral w hw.2,
    show (∫ x, f x) = 1 from symDensity_integral p hp.2,
    ← law_integral_sym hp.2 R hR hmR hev] at hpos
  have he' : (∫ x, R x ∂law p) = (∫ x, logDensity x w ∂law p) - ∫ x, logDensity x p ∂law p :=
    integral_sub (integrable_logDensity p w hw) (integrable_logDensity p p hp)
  rw [he'] at hpos
  linarith

theorem compact_separation {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    {a b B : ℝ} (ha : 0 < a) (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap sample logDensity p)
      (box a b B ∩ {z | ε ≤ dist z p}) δ := by
  apply compact_excludes sample ((box_compact a b B).inter_right
    (isClosed_le continuous_const (continuous_id.dist continuous_const))) inter_subset_left
    (measurable_logDensity p) (integrable_logDensity p p hp)
  intro z hz
  have hzdom := box_subset a b B ha hz.1
  have hne : z ≠ p := by
    intro e
    have h := hz.2
    change ε ≤ dist z p at h
    rw [e,dist_self] at h
    linarith
  have hgap := integral_logDensity_lt hp hzdom hne
  apply exists_integrable_neighborhood_envelope
    (domain := box a b B) (embed := id) (z := z)
    (floor := fun x ↦ logDensity x z) (upper := fun _ ↦ C - Real.log a)
    (fun θ hθ ↦ measurable_logDensity θ)
    (fun x ↦ (continuousOn_logDensity x).mono (box_subset a b B ha))
    (measurable_logDensity z) (integrable_logDensity p z hzdom) (integrable_const _)
    ?_ ?_ hgap
  · filter_upwards [ae_nonnegative p] with x hx θ hθ
    have hu := logDensity_upper θ (box_subset a b B ha hθ) hx
    have hlog := Real.log_le_log ha hθ.2.2.1
    have hh : 0 ≤ (x-θ 0)^2/(2*(θ 1)^2) := by positivity
    linarith
  · apply ae_of_all _
    intro x η hη
    have hcont := (continuousOn_logDensity x).mono (box_subset a b B ha) z hz.1
    have he := hcont.eventually (Iio_mem_nhds (show logDensity x z < logDensity x z+η by linarith))
    rw [eventually_nhdsWithin_iff] at he
    let W : Set Parameter := {θ | θ ∈ box a b B → logDensity x θ < logDensity x z+η}
    refine ⟨W,he,?_⟩
    intro θ hθ
    exact (hθ.2 hθ.1).le

/-- The physical folded-normal MLE is consistent even when the fit is
allowed to land on the half-normal edge; no sign restriction is imposed
beyond the actual reported nonnegative location. -/
theorem consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p := by
  obtain ⟨a,b,B,ha,hab,hB,hconf⟩ := confined hp sample
  apply consistent_of_positive_excludes m (K := box a b B)
    (slack := fun _ _ ↦ 0) ⟨1,one_pos,hconf⟩
    (fun ε hε ↦ compact_separation hp sample ha ε hε)
    (by rw [tendstoInMeasure_iff_dist]; intro ε hε; simp [not_le.mpr hε])
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ measure_mono ?_
  intro ω hω hfit
  apply hω
  refine ⟨hfit.1,?_⟩
  unfold meanGap empiricalMean
  change (n:ℝ)⁻¹ * sampleLogLikelihood sample logDensity n ω p -
    (n:ℝ)⁻¹ * sampleLogLikelihood sample logDensity n ω (m.estimate n ω) ≤ _
  exact sub_nonpos.mpr (mul_le_mul_of_nonneg_left (hfit.2 hp) (by positivity))

local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ)

noncomputable def T (z : ℝ) : ℝ := 1 - 2/(1+Real.exp (2*z))

theorem T_bounds (z : ℝ) : |T z| ≤ 1 := by
  have hp : 0 < 1+Real.exp (2*z) := by positivity
  have h : 2/(1+Real.exp (2*z)) ≤ 2 := (div_le_iff₀ hp).mpr (by linarith [Real.exp_pos (2*z)])
  have h₀ : 0 ≤ 2/(1+Real.exp (2*z)) := by positivity
  unfold T
  rw [abs_le]
  constructor <;> linarith

theorem T_odd (z : ℝ) : T (-z) = -T z := by
  unfold T
  rw [show 2*(-z) = -(2*z) by ring,Real.exp_neg]
  field_simp [Real.exp_ne_zero (2*z), show 1+Real.exp (2*z) ≠ 0 by positivity,
    show 1+(Real.exp (2*z))⁻¹ ≠ 0 by positivity]
  ring

theorem hasDerivAt_T (z : ℝ) : HasDerivAt T (1-(T z)^2) z := by
  have hp : 0 < 1+Real.exp (2*z) := by positivity
  have h := (hasDerivAt_const z 1).sub ((hasDerivAt_const z 2).div
    ((((hasDerivAt_id z).const_mul 2).exp).const_add 1) hp.ne')
  convert h using 1
  · rfl
  · unfold T
    simp only [id_eq]
    field_simp [hp.ne']
    ring

theorem hasDerivAt_correction (z : ℝ) :
    HasDerivAt (fun z ↦ Real.log (1+Real.exp (-2*z))) (T z-1) z := by
  have hp : 0 < 1+Real.exp (-2*z) := by positivity
  have h := ((((hasDerivAt_id z).const_mul (-2)).exp).const_add 1).log hp.ne'
  convert h using 1
  · rfl
  · unfold T
    simp only [id_eq, one_mul, show -2*z = -(2*z) by ring,Real.exp_neg]
    field_simp [Real.exp_ne_zero (2*z), show 1+Real.exp (2*z) ≠ 0 by positivity,
      show 1+(Real.exp (2*z))⁻¹ ≠ 0 by positivity]
    ring

noncomputable def z (x : ℝ) (p : Parameter) : ℝ := p 0*x/(p 1)^2

theorem hasFDerivAt_z (x : ℝ) (p : Parameter) (hs : 0 < p 1) :
    HasFDerivAt (z x) ((x/(p 1)^2) • pr 0 - (2*p 0*x/(p 1)^3) • pr 1) p := by
  have h₀ := (pr 0).hasFDerivAt (x := p)
  have h₁ := (pr 1).hasFDerivAt (x := p)
  have h := (h₀.mul_const x).mul ((hasDerivAt_inv (pow_ne_zero 2 hs.ne')).comp_hasFDerivAt p (h₁.pow 2))
  apply h.congr_fderiv
  apply ContinuousLinearMap.ext
  intro v
  simp [smul_apply, sub_apply]
  field_simp [hs.ne']
  ring

noncomputable def score (x : ℝ) (p : Parameter) : Parameter :=
  let t := T (z x p)
  WithLp.toLp 2 ![(x*t-p 0)/(p 1)^2,
    -(p 1)⁻¹+(x^2+(p 0)^2-2*p 0*x*t)/(p 1)^3]

noncomputable def hessianMatrix (x : ℝ) (p : Parameter) : Matrix (Fin 2) (Fin 2) ℝ :=
  let t := T (z x p)
  let d := 1-t^2
  let a := -(p 1)⁻¹^2 + x^2*d/(p 1)^4
  let b := -2*(x*t-p 0)/(p 1)^3 - 2*p 0*x^2*d/(p 1)^5
  let c := (p 1)⁻¹^2-3*(x^2+(p 0)^2-2*p 0*x*t)/(p 1)^4+4*(p 0)^2*x^2*d/(p 1)^6
  !![a,b;b,c]

noncomputable def hessian (x : ℝ) (p : Parameter) : Parameter →L[ℝ] Parameter :=
  op (hessianMatrix x p)

theorem op_apply (A : Matrix (Fin 2) (Fin 2) ℝ) (v : Parameter) (i : Fin 2) :
    (op A v) i = A i 0 * v 0 + A i 1 * v 1 := by
  rw [show (op A v) i = (A *ᵥ v.ofLp) i from congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
  simp [Matrix.mulVec, dotProduct, Fin.sum_univ_two]

theorem local_logDensity_deriv (x : ℝ) (p : Parameter) (hs : 0 < p 1) :
    HasFDerivAt (logDensity x) (innerSL ℝ (score x p)) p := by
  have h₀ := (pr 0).hasFDerivAt (x := p)
  have h₁ := (pr 1).hasFDerivAt (x := p)
  have hq := (((hasFDerivAt_const x p).sub h₀).pow 2).mul
    ((hasDerivAt_inv (show 2*(p 1)^2 ≠ 0 by positivity)).comp_hasFDerivAt p ((h₁.pow 2).const_mul 2))
  have hc := (hasDerivAt_correction (z x p)).comp_hasFDerivAt p (hasFDerivAt_z x p hs)
  have h := (((h₁.log hs.ne').neg.sub_const (Real.log (2*Real.pi)/2)).sub hq).add hc
  have he : (fun v : Parameter ↦ -Real.log (v 1)-Real.log (2*Real.pi)/2 -
      (x-v 0)^2/(2*(v 1)^2) + Real.log (1+Real.exp (-2*z x v))) = logDensity x := by
    funext v
    unfold logDensity z
    rw [show -2*(v 0*x/(v 1)^2) = -(2*v 0*x)/(v 1)^2 by ring]
  rw [← he]
  refine h.congr_fderiv ?_
  apply ContinuousLinearMap.ext
  intro v
  simp [score, z, PiLp.inner_apply, Fin.sum_univ_two, sub_apply, smul_apply]
  field_simp [hs.ne']
  ring

theorem local_score_deriv (x : ℝ) (p : Parameter) (hs : 0 < p 1) :
    HasFDerivAt (score x) (hessian x p) p := by
  have h₀ := (pr 0).hasFDerivAt (x := p)
  have h₁ := (pr 1).hasFDerivAt (x := p)
  have ht := (hasDerivAt_T (z x p)).comp_hasFDerivAt p (hasFDerivAt_z x p hs)
  rw [← hasFDerivWithinAt_univ, hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    have h := ((ht.const_mul x).sub h₀).mul ((hasDerivAt_inv (pow_ne_zero 2 hs.ne')).comp_hasFDerivAt p (h₁.pow 2))
    change HasFDerivAt (fun v : Parameter ↦ (x*T (z x v)-v 0)/(v 1)^2) _ p
    refine h.congr_fderiv ?_
    apply ContinuousLinearMap.ext
    intro v
    change _ = (hessian x p v) 0
    simp [hessian, hessianMatrix, op_apply, smul_apply, sub_apply]
    field_simp [hs.ne']
    ring
  · apply HasFDerivAt.hasFDerivWithinAt
    have hq := ((h₀.pow 2).const_add (x^2)).sub ((h₀.mul_const (2*x)).mul ht)
    have h := (((hasDerivAt_inv hs.ne').comp_hasFDerivAt p h₁).neg).add
      (hq.mul ((hasDerivAt_inv (pow_ne_zero 3 hs.ne')).comp_hasFDerivAt p (h₁.pow 3)))
    change HasFDerivAt (fun v : Parameter ↦ -(v 1)⁻¹+
      (x^2+(v 0)^2-2*v 0*x*T (z x v))/(v 1)^3) _ p
    convert h using 1
    · funext v; simp [Pi.add_apply, Pi.sub_apply, Pi.mul_apply, Pi.neg_apply, Function.comp_def]; ring
    · apply ContinuousLinearMap.ext
      intro v
      change (hessian x p v) 1 = _
      simp [hessian, hessianMatrix, op_apply, smul_apply, sub_apply]
      field_simp [hs.ne']
      ring

theorem score_even (p : Parameter) (x : ℝ) : score (-x) p = score x p := by
  have hz : z (-x) p = -z x p := by unfold z; ring
  ext i
  fin_cases i <;> simp [score,hz,T_odd] <;> ring

theorem hessianMatrix_even (p : Parameter) (x : ℝ) :
    hessianMatrix (-x) p = hessianMatrix x p := by
  have hz : z (-x) p = -z x p := by unfold z; ring
  ext i j
  fin_cases i <;> fin_cases j <;> simp [hessianMatrix,hz,T_odd] <;> ring

theorem continuous_score (p : Parameter) : Continuous (fun x ↦ score x p) := by
  simp only [score]
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  have hT : Continuous T := continuous_iff_continuousAt.mpr fun t ↦ (hasDerivAt_T t).continuousAt
  have hz : Continuous (fun x : ℝ ↦ z x p) := by unfold z; fun_prop
  have ht := hT.comp hz
  fin_cases i
  · exact ((continuous_id.mul ht).sub continuous_const).div_const _
  · exact continuous_const.add (((continuous_id.pow 2).add continuous_const).sub
      ((continuous_id.const_mul (2*p 0)).mul ht) |>.div_const _)

open scoped Matrix.Norms.Elementwise in
theorem hessian_continuousOn :
    ContinuousOn (fun z : ℝ × Parameter ↦ hessian z.1 z.2)
      (univ ×ˢ {p | 0 < p 1}) := by
  have hOp : Continuous (op : Matrix (Fin 2) (Fin 2) ℝ → _) :=
    (op : Matrix (Fin 2) (Fin 2) ℝ ≃⋆ₐ[ℝ] _).toAlgEquiv.toLinearEquiv.toLinearMap
      |>.continuous_of_finiteDimensional
  apply hOp.comp_continuousOn
  apply continuousOn_pi.mpr
  intro i
  apply continuousOn_pi.mpr
  intro j
  let S : Set (ℝ × Parameter) := univ ×ˢ {p | 0 < p 1}
  have hs (p : ℝ × Parameter) (hp : p ∈ S) : p.2 1 ≠ 0 :=
    (show 0 < p.2 1 from hp.2).ne'
  have hc (k : Fin 2) : ContinuousOn (fun z : ℝ × Parameter ↦ z.2 k) S :=
    ((PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) k).comp continuous_snd).continuousOn
  have hx : ContinuousOn (fun z : ℝ × Parameter ↦ z.1) S := continuous_fst.continuousOn
  have hi (k : ℕ) : ContinuousOn (fun z : ℝ × Parameter ↦ ((z.2 1)^k)⁻¹) S :=
    ((hc 1).pow k).inv₀ (fun z hz ↦ pow_ne_zero _ (hs z hz))
  have hZ : ContinuousOn (fun v : ℝ × Parameter ↦ z v.1 v.2) S :=
    ((hc 0).mul hx).div₀ ((hc 1).pow 2) (fun v hv ↦ pow_ne_zero _ (hs v hv))
  have hT : Continuous T := continuous_iff_continuousAt.mpr fun t ↦ (hasDerivAt_T t).continuousAt
  have ht := hT.comp_continuousOn hZ
  have hd := (continuousOn_const (c := (1:ℝ)) (s := S)).sub (ht.pow 2)
  have hq := ((hx.pow 2).add ((hc 0).pow 2)).sub ((((hc 0).const_mul 2).mul hx).mul ht)
  have h00 := (hi 2).neg.add (((hx.pow 2).mul hd).mul (hi 4))
  have h01 := (((hx.mul ht).sub (hc 0)).const_mul (-2)).mul (hi 3) |>.sub
    ((((hc 0).const_mul 2).mul (hx.pow 2)).mul hd |>.mul (hi 5))
  have h11 := (hi 2).sub ((hq.const_mul 3).mul (hi 4)) |>.add
    ((((((hc 0).pow 2).const_mul 4).mul (hx.pow 2)).mul hd).mul (hi 6))
  fin_cases i <;> fin_cases j
  · apply h00.congr; intro v _; simp [hessianMatrix,div_eq_mul_inv,inv_pow,Pi.pow_apply,Pi.mul_apply,Pi.add_apply,Pi.sub_apply,Pi.neg_apply,Function.comp_def]
  · apply h01.congr; intro v _; simp [hessianMatrix,div_eq_mul_inv,inv_pow,Pi.pow_apply,Pi.mul_apply,Pi.add_apply,Pi.sub_apply,Pi.neg_apply,Function.comp_def]
  · apply h01.congr; intro v _; simp [hessianMatrix,div_eq_mul_inv,inv_pow,Pi.pow_apply,Pi.mul_apply,Pi.add_apply,Pi.sub_apply,Pi.neg_apply,Function.comp_def]
  · apply h11.congr; intro v _; simp [hessianMatrix,div_eq_mul_inv,inv_pow,Pi.pow_apply,Pi.mul_apply,Pi.add_apply,Pi.sub_apply,Pi.neg_apply,Function.comp_def]


theorem hessian_measurable (p : Parameter) (hs : 0 < p 1) :
    Measurable (fun x ↦ hessian x p) :=
  (hessian_continuousOn.comp_continuous (continuous_id.prodMk continuous_const)
    (fun _ ↦ ⟨mem_univ _, hs⟩)).measurable

theorem score_hessian_bounds (x : ℝ) (p : Parameter) (hs : 0 < p 1)
    {A : ℝ} (hA : 1 ≤ A) (hm : |p 0| ≤ A) (hinv : (p 1)⁻¹ ≤ A) :
    (∀ i, ‖score x p i‖ ≤ 5*A^5*(1+x^2)) ∧
    (∀ i j, ‖hessianMatrix x p i j‖ ≤ 20*A^8*(1+x^2)) := by
  let u := T (z x p)
  let d := 1-u^2
  let Q := x^2+(p 0)^2-2*p 0*x*u
  have hA0 : 0 ≤ A := by linarith
  have hu := T_bounds (z x p)
  have hu0 : 0 ≤ u^2 := sq_nonneg _
  have hd : 0 ≤ d ∧ d ≤ 1 := by
    dsimp [d]
    have h := pow_le_pow_left₀ (abs_nonneg u) hu 2
    rw [sq_abs] at h
    constructor <;> linarith
  have hX : |x| ≤ 1+x^2 := by nlinarith [sq_abs x, sq_nonneg (|x|-1)]
  have hE : 0 ≤ 1+x^2 := by positivity
  have hd0 := hd.1
  have hd1 := hd.2
  have hI : 0 ≤ (p 1)⁻¹ := inv_nonneg.mpr hs.le
  have hpow (k : ℕ) : (p 1)⁻¹^k ≤ A^k := pow_le_pow_left₀ hI hinv _
  have hpowA (i j : ℕ) (h : i ≤ j) : A^i ≤ A^j := pow_le_pow_right₀ hA h
  have hxT : |x*u-p 0| ≤ 2*A*(1+x^2) := by
    calc
      _ ≤ |x*u|+|p 0| := abs_sub _ _
      _ ≤ |x|+A := by
        rw [abs_mul]
        have h := mul_le_mul_of_nonneg_left (show |u| ≤ 1 from hu) (abs_nonneg x)
        linarith
      _ ≤ _ := by nlinarith [mul_nonneg (sub_nonneg.mpr hA) (sq_nonneg x)]
  have hQ : |Q| ≤ 4*A^2*(1+x^2) := by
    dsimp [Q]
    calc
      _ ≤ |x^2+(p 0)^2|+|2*p 0*x*u| := abs_sub _ _
      _ ≤ x^2+A^2+2*A*|x| := by
        rw [abs_of_nonneg (by positivity : 0 ≤ x^2+(p 0)^2),abs_mul,abs_mul,abs_mul,
          abs_of_nonneg (by norm_num : 0 ≤ (2:ℝ))]
        have hm2 := pow_le_pow_left₀ (abs_nonneg (p 0)) hm 2
        rw [sq_abs] at hm2
        have hprod : 2 * |p 0| * |x| * |u| ≤ 2*A * |x| * 1 := by gcongr
        linarith
      _ ≤ _ := by
        have hA2 : A ≤ A^2 := by nlinarith
        have h1 := mul_le_mul_of_nonneg_left hX (by positivity : 0 ≤ 2*A)
        have h2 := mul_le_mul_of_nonneg_right hA2 hE
        have h3 := mul_le_mul_of_nonneg_right (show 1 ≤ A^2 by nlinarith) (sq_nonneg x)
        nlinarith
  have hterm (k : ℕ) (a b : ℝ) (hb : 0 ≤ b) (ha : |a| ≤ b) :
      |a/(p 1)^k| ≤ b*A^k := by
    rw [div_eq_mul_inv,abs_mul,← inv_pow,abs_of_nonneg (pow_nonneg hI _)]
    exact mul_le_mul ha (hpow k) (pow_nonneg hI _) hb
  constructor
  · intro i
    fin_cases i
    · change |(x*u-p 0)/(p 1)^2| ≤ _
      have h := hterm 2 _ _ (by positivity) hxT
      have hh := mul_le_mul_of_nonneg_right (hpowA 3 5 (by decide)) hE
      nlinarith [mul_nonneg (pow_nonneg hA0 5) hE]
    · change |-(p 1)⁻¹+Q/(p 1)^3| ≤ _
      have h := hterm 3 _ _ (by positivity) hQ
      have hh := abs_add_le (-(p 1)⁻¹) (Q/(p 1)^3)
      rw [abs_neg,abs_of_nonneg hI] at hh
      have hA5 := hpowA 1 5 (by decide)
      simp only [pow_one] at hA5
      have hh' := mul_le_mul_of_nonneg_left (show 1 ≤ 1+x^2 by linarith [sq_nonneg x]) (by positivity : 0 ≤ A^5)
      nlinarith
  · intro i j
    have h00 : |-(p 1)⁻¹^2+x^2*d/(p 1)^4| ≤ 20*A^8*(1+x^2) := by
      have hd' : |x^2*d| ≤ x^2 := by rw [abs_of_nonneg (mul_nonneg (sq_nonneg x) hd0)]; nlinarith [mul_le_mul_of_nonneg_left hd.2 (sq_nonneg x)]
      have h := hterm 4 _ _ (sq_nonneg x) hd'
      have hh := abs_add_le (-(p 1)⁻¹^2) (x^2*d/(p 1)^4)
      rw [abs_neg,abs_of_nonneg (sq_nonneg ((p 1)⁻¹))] at hh
      have h1 := hpow 2
      have h2 := hpowA 2 8 (by decide)
      have h3 := mul_le_mul_of_nonneg_left (hpowA 4 8 (by decide)) (sq_nonneg x)
      nlinarith [mul_nonneg (pow_nonneg hA0 8) (sq_nonneg x), pow_nonneg hA0 8, mul_nonneg (pow_nonneg hA0 8) hE]
    have h01 : |-2*(x*u-p 0)/(p 1)^3-2*p 0*x^2*d/(p 1)^5| ≤ 20*A^8*(1+x^2) := by
      have h₁ : |-2*(x*u-p 0)| ≤ 4*A*(1+x^2) := by
        rw [abs_mul,show |(-2:ℝ)| = 2 by norm_num]; linarith
      have h₂ : |2*p 0*x^2*d| ≤ 2*A*x^2 := by
        rw [abs_mul,abs_mul,abs_mul,abs_of_nonneg (by norm_num : 0 ≤ (2:ℝ)),abs_of_nonneg (sq_nonneg x),
          abs_of_nonneg hd.1]
        calc
          _ ≤ 2*A*x^2*1 := by gcongr
          _ = _ := by ring
      have h1 := hterm 3 _ _ (by positivity) h₁
      have h2 := hterm 5 _ _ (by positivity) h₂
      have h3 := abs_sub (-2*(x*u-p 0)/(p 1)^3) (2*p 0*x^2*d/(p 1)^5)
      have h4 := mul_le_mul_of_nonneg_right (hpowA 4 8 (by decide)) hE
      have h5 := mul_le_mul_of_nonneg_right (hpowA 6 8 (by decide)) (sq_nonneg x)
      nlinarith [mul_nonneg (pow_nonneg hA0 8) (sq_nonneg x), pow_nonneg hA0 8, mul_nonneg (pow_nonneg hA0 8) hE]
    have h11 : |(p 1)⁻¹^2-3*Q/(p 1)^4+4*(p 0)^2*x^2*d/(p 1)^6| ≤ 20*A^8*(1+x^2) := by
      have h₁ : |3*Q| ≤ 12*A^2*(1+x^2) := by rw [abs_mul,abs_of_nonneg (by norm_num : 0 ≤ (3:ℝ))]; linarith
      have h₂ : |4*(p 0)^2*x^2*d| ≤ 4*A^2*x^2 := by
        rw [abs_of_nonneg (mul_nonneg (by positivity : 0 ≤ 4*(p 0)^2*x^2) hd0)]
        have hm2 := pow_le_pow_left₀ (abs_nonneg (p 0)) hm 2
        rw [sq_abs] at hm2
        calc
          _ ≤ 4*A^2*x^2*1 := by gcongr
          _ = _ := by ring
      have h1 := hterm 4 _ _ (by positivity) h₁
      have h2 := hterm 6 _ _ (by positivity) h₂
      have h3 := abs_add_le ((p 1)⁻¹^2-3*Q/(p 1)^4) (4*(p 0)^2*x^2*d/(p 1)^6)
      have h4 := abs_sub ((p 1)⁻¹^2) (3*Q/(p 1)^4)
      rw [abs_of_nonneg (sq_nonneg ((p 1)⁻¹))] at h4
      have h5 := hpow 2
      have h6 := hpowA 2 8 (by decide)
      have h7 := mul_le_mul_of_nonneg_right (hpowA 6 8 (by decide)) hE
      nlinarith [mul_nonneg (pow_nonneg hA0 8) (sq_nonneg x), pow_nonneg hA0 8, mul_nonneg (pow_nonneg hA0 8) hE]
    fin_cases i <;> fin_cases j
    · exact h00
    · exact h01
    · exact h01
    · exact h11

theorem norm_hessian_bound (x : ℝ) (p : Parameter) (hs : 0 < p 1)
    {A : ℝ} (hA : 1 ≤ A) (hm : |p 0| ≤ A) (hinv : (p 1)⁻¹ ≤ A) :
    ‖hessian x p‖ ≤ 80*A^8*(1+x^2) := by
  let B := 20*A^8*(1+x^2)
  have hB : 0 ≤ B := by dsimp [B]; positivity
  have he : 80*A^8*(1+x^2) = 4*B := by dsimp [B]; ring
  rw [he]
  apply ContinuousLinearMap.opNorm_le_bound _ (by positivity)
  intro v
  have hrow (i : Fin 2) : ‖hessian x p v i‖ ≤ 2*B*‖v‖ := by
    rw [hessian, op_apply]
    refine (norm_add_le _ _).trans ?_
    rw [norm_mul,norm_mul]
    have h (j : Fin 2) : ‖hessianMatrix x p i j‖ * ‖v j‖ ≤ B * ‖v‖ :=
      mul_le_mul ((score_hessian_bounds x p hs hA hm hinv).2 i j) (PiLp.norm_apply_le v j)
        (norm_nonneg _) hB
    linarith [h 0,h 1]
  apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
  rw [EuclideanSpace.norm_sq_eq, Fin.sum_univ_two]
  have h (i : Fin 2) := pow_le_pow_left₀ (norm_nonneg _) (hrow i) 2
  nlinarith [h 0,h 1,sq_nonneg (B*‖v‖)]

def localDomain : Set Parameter := {p | 0 < p 1}

def interior (p : Parameter) (hp : p ∈ domain) : InteriorPoint Parameter where
  domain := localDomain
  isOpen_domain := isOpen_lt continuous_const (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1)
  truth := p
  truth_mem := hp.2

theorem ball_bounds {p w : Parameter} (hp : p ∈ domain)
    (hw : w ∈ Metric.closedBall p (p 1/2)) :
    |w 0| ≤ |p 0|+p 1/2 ∧ p 1/2 ≤ w 1 ∧ w 1 ≤ 3*p 1/2 := by
  have hd := Metric.mem_closedBall.mp hw
  rw [dist_eq_norm] at hd
  have h (i : Fin 2) : |w i-p i| ≤ p 1/2 := (PiLp.norm_apply_le (w-p) i).trans hd
  have h' := abs_sub_abs_le_abs_sub (w 0) (p 0)
  have hs := abs_le.mp (h 1)
  exact ⟨by linarith [h 0],by linarith [hs.1],by linarith [hs.2]⟩

theorem integrable_envelope (p : Parameter) (A : ℝ) :
    Integrable (fun x : ℝ ↦ A*(1+x^2)) (law p) :=
  ((integrable_const (1:ℝ)).add (memLp_id p 2).integrable_sq).const_mul A

set_option maxHeartbeats 600000 in
noncomputable def localLikelihood {p : Parameter} (hp : p ∈ domain) :
    LocalLikelihood (ν := law p) (interior p hp) logDensity score hessian := by
  let A := max 1 (max (|p 0|+p 1/2) (p 1/2)⁻¹)
  have hA : 1 ≤ A := le_max_left _ _
  have hpos : 0 < p 1/2 := by linarith [hp.2]
  have hsub : Metric.closedBall p (p 1/2) ⊆ localDomain :=
    fun _ hw ↦ hpos.trans_le (ball_bounds hp hw).2.1
  refine ⟨p 1/2,hpos,hsub,fun x w hw ↦ local_logDensity_deriv x w (hsub hw),
    fun x w hw ↦ local_score_deriv x w (hsub hw),?_,
    fun w hw ↦ hessian_measurable w (hsub hw),
    fun x ↦ 80*A^8*(1+x^2),integrable_envelope p _,?_⟩
  · intro x
    let f : Parameter → ℝ × Parameter := fun w ↦ (x,w)
    have hf : Continuous f := continuous_const.prodMk continuous_id
    have hmaps : MapsTo f (Metric.closedBall p (p 1/2)) (univ ×ˢ {p | 0 < p 1}) :=
      fun w hw ↦ ⟨mem_univ x,hsub hw⟩
    exact ContinuousOn.comp' (f := f)
      (g := fun z : ℝ × Parameter ↦ hessian z.1 z.2)
      hessian_continuousOn hf.continuousOn hmaps
  · intro x w hw
    have h := ball_bounds hp hw
    have hm : |w 0| ≤ A := h.1.trans ((le_max_left _ _).trans (le_max_right _ _))
    have hi := (inv_le_inv₀ (hsub hw) hpos).mpr h.2.1
    have hi' : (w 1)⁻¹ ≤ A := hi.trans ((le_max_right _ _).trans (le_max_right _ _))
    exact norm_hessian_bound x w (hsub hw) hA hm hi'

theorem score_memLp {p : Parameter} (hp : p ∈ domain) (i : Fin 2) :
    MemLp (fun x ↦ score x p i) 2 (law p) := by
  let A := max 1 (max |p 0| (p 1)⁻¹)
  have hA : 1 ≤ A := le_max_left _ _
  have hμ : |p 0| ≤ A := (le_max_left _ _).trans (le_max_right _ _)
  have hσ : (p 1)⁻¹ ≤ A := (le_max_right _ _).trans (le_max_right _ _)
  have h2 : MemLp (fun x : ℝ ↦ x^2) 2 (law p) := by
    rw [memLp_two_iff_integrable_sq (by fun_prop)]
    apply (integrable_abs_pow p 4).congr
    exact ae_of_all _ fun x ↦ by change |x|^4 = (x^2)^2; rw [show (4:ℕ) = 2*2 by decide,pow_mul,sq_abs]
  have hb : MemLp (fun x : ℝ ↦ 5*A^5*(1+x^2)) 2 (law p) :=
    ((memLp_const (1:ℝ)).add h2).const_mul _
  apply hb.mono' ((PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) i).comp
      (continuous_score p)).measurable.aestronglyMeasurable
  exact ae_of_all _ fun x ↦ (score_hessian_bounds x p hp.2 hA hμ hσ).1 i

theorem score_projection_memLp {p : Parameter} (hp : p ∈ domain) (v : Parameter) :
    MemLp (fun x ↦ ⟪score x p,v⟫_ℝ) 2 (law p) := by
  simp only [PiLp.inner_apply,Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (score_memLp hp i).mul_const (v i)

noncomputable def information (p : Parameter) : Matrix (Fin 2) (Fin 2) ℝ :=
  fun i j ↦ cov[fun x ↦ score x p i,fun x ↦ score x p j;law p]

theorem score_variance {p : Parameter} (hp : p ∈ domain) (v : Parameter) :
    Var[fun x ↦ ⟪score x p,v⟫_ℝ;law p] = ⟪op (information p) v,v⟫_ℝ := by
  have h := score_memLp hp
  rw [← covariance_self (score_projection_memLp hp v).aemeasurable,
    real_inner_comm v (op (information p) v),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,
    Finset.mul_sum,information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem correction_score_bound {p : Parameter} (hp : p ∈ regularDomain) {x : ℝ} (hx : 0 ≤ x) :
    |x*(T (z x p)-1)| ≤ (p 1)^2/(p 0) := by
  have hm : 0 < p 0 := hp.1
  have hs : 0 < p 1 := hp.2
  let a := 2*p 0/(p 1)^2
  have ha : 0 < a := by dsimp [a]; positivity
  have he : 2*z x p = a*x := by unfold z a; ring
  unfold T
  rw [he,show 1-2/(1+Real.exp (a*x))-1 = -(2/(1+Real.exp (a*x))) by ring,
    abs_mul,abs_neg,abs_of_nonneg hx,abs_of_nonneg (by positivity : 0 ≤ 2/(1+Real.exp (a*x)))]
  have hpos : 0 < 1+Real.exp (a*x) := by positivity
  have h := Real.add_one_le_exp (a*x)
  have h' : a*x ≤ 1+Real.exp (a*x) := by linarith
  have hb : x*(2/(1+Real.exp (a*x))) ≤ 2/a := by
    rw [← mul_div_assoc]
    apply (div_le_div_iff₀ hpos ha).mpr
    nlinarith
  have he' : 2/a = (p 1)^2/(p 0) := by dsimp [a]; field_simp
  rwa [he'] at hb

theorem score_projection_constant {p : Parameter} (hp : p ∈ regularDomain)
    {v : Parameter} {c : ℝ} (h : ∀ x : ℝ, ⟪score x p,v⟫_ℝ = c) : v = 0 := by
  let A := v 1/(p 1)^3
  let B := v 0/(p 1)^2-2*p 0*v 1/(p 1)^3
  let C0 := -v 0*p 0/(p 1)^2 + v 1*(-(p 1)⁻¹+(p 0)^2/(p 1)^3)-c
  have hpoly : ∀ x ≥ (0:ℝ), |A*x^2+B*x+C0| ≤ |B| *((p 1)^2/(p 0)) := by
    intro x hx
    have hh := h x
    have he : A*x^2+B*x+C0 = -B*(x*(T (z x p)-1)) := by
      simp [score,PiLp.inner_apply,Fin.sum_univ_two,Real.inner_apply] at hh
      dsimp [A,B,C0]
      ring_nf at hh ⊢
      linarith only [hh]
    rw [he,abs_mul,abs_neg]
    exact mul_le_mul_of_nonneg_left (correction_score_bound hp hx) (abs_nonneg _)
  obtain ⟨hA,hB⟩ := bounded_quadratic_coefficients hpoly
  have h1 : v 1 = 0 := (div_eq_zero_iff.mp hA).resolve_right (pow_ne_zero _ hp.2.ne')
  have h0 : v 0 = 0 := by
    dsimp [B] at hB
    simp [h1] at hB
    exact hB.resolve_right hp.2.ne'
  ext i
  fin_cases i <;> assumption

theorem information_posDef {p : Parameter} (hp : p ∈ regularDomain) :
    (information p).PosDef := by
  have hp' : p ∈ domain := ⟨hp.1.le,hp.2⟩
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply,information,covariance_comm]
  intro x hx
  let v : Parameter := WithLp.toLp 2 x
  suffices hv : 0 < Var[fun y ↦ ⟪score y p,v⟫_ℝ;law p] by
    rw [score_variance hp' v,real_inner_comm,Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (score_projection_memLp hp' v) hzero
  let c := ∫ y, ⟪score y p,v⟫_ℝ ∂law p
  have ham : MeasurableSet {y : ℝ | ⟪score y p,v⟫_ℝ = c} :=
    measurableSet_eq_fun ((continuous_score p).inner continuous_const).measurable measurable_const
  have hgauss : ∀ᵐ y ∂gaussianReal (p 0) (varNN p), ⟪score y p,v⟫_ℝ = c := by
    change ∀ᵐ y ∂(gaussianReal (p 0) (varNN p)).map abs, ⟪score y p,v⟫_ℝ = c at hae
    rw [ae_map_iff continuous_abs.measurable.aemeasurable ham] at hae
    filter_upwards [hae] with y hy
    rcases le_total 0 y with h | h
    · simpa [abs_of_nonneg h] using hy
    · simpa [abs_of_nonpos h,score_even] using hy
  have hac : (volume : Measure ℝ) ≪ gaussianReal (p 0) (varNN p) := by
    rw [gaussianReal_of_var_ne_zero _ (varNN_ne p hp.2)]
    apply withDensity_absolutelyContinuous' (measurable_gaussianPDF _ _).aemeasurable
    exact ae_of_all _ fun y ↦ (gaussianPDF_pos _ (varNN_ne p hp.2) y).ne'
  have he := Measure.eq_of_ae_eq (hac.ae_eq hgauss)
    ((continuous_score p).inner continuous_const) continuous_const
  exact hx (congrArg WithLp.ofLp (score_projection_constant hp (congrFun he)))

end Asymptotics.Foldnorm
end
