module

public import Asymptotics.Families.FKMLMixedLocation
import all Asymptotics.Families.FKMLMixedDrift
import all Asymptotics.Edge.Poisson
public import Asymptotics.Families.FKMLGlobalSelector
import all Asymptotics.Families.FKMLFractionalCentered
import all Asymptotics.Families.FKMLMixedStationary
public import Asymptotics.Families.FKMLRegularGlobal
import all Asymptotics.Families.FKMLRegularGlobal
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Comparing free and fixed scale fits at a fractional FKML endpoint

## Deviations
Issue #114. The score equations apply with both shapes fixed. The scale
comparison uses positive shapes below one, so both ends are finite.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q z : Chart} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {σ a b : Option ℝ} {n : ℕ}

private theorem scale_stationary {ν : Measure ℝ} (s : IIDSample P ν) {w : Ω}
    (hz : z ∈ domain ∩ holds none none a b)
    (hm : IsMaxOn (extendedTotal s logE n w) (domain ∩ holds none none a b) z)
    {u : ℕ → ℝ} (hu : ∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧ physical z (u i) = s.obs i w) :
    ∑ i ∈ Finset.range n, scaleScore z.2.1 z.2.2 (u i) = 0 := by
  let v : ScoreSpace := WithLp.toLp 2 ![0, 1, 0, 0]
  let U : Fin n → ℝ := fun i ↦ u i
  have hi (i : Fin n) : U i ∈ Ioo (0 : ℝ) 1 := (hu i i.isLt).1
  have hsum (y : Chart) : extendedTotal s logE n w y =
      ∑ i : Fin n, logE (physical z (U i)) y := by
    rw [extendedTotal, ← Fin.sum_univ_eq_sum_range]
    exact Finset.sum_congr rfl fun i _ ↦ by rw [show physical z (U i) = _ from (hu i i.isLt).2]
  have hf := sample_finite hz.1.1 hi
  have h0 := hf.self_of_nhds.2
  rw [move_zero] at h0
  have hmax : IsLocalMax (fun c : ℝ ↦ sampleLog z U (c • v)) 0 := by
    have ht : Tendsto (fun c : ℝ ↦ c • v) (𝓝 0) (𝓝 0) := by
      simpa using (show Continuous (fun c : ℝ ↦ c • v) by fun_prop).tendsto 0
    filter_upwards [ht.eventually hf] with c hc
    have hmove : move z (c • v) ∈ domain ∩ holds none none a b := by
      have hpos := mul_pos hz.1.1 (exp_pos c)
      simpa [move, v, domain, holds, allowed, hz.1.1, hpos] using hz
    have h := isMaxOn_iff.mp hm _ hmove
    rw [hsum, hsum, hc.2, h0, EReal.coe_le_coe_iff] at h
    simpa only [zero_smul] using h
  have h := hmax.hasDerivAt_eq_zero (sample_deriv hz.1.1 hi v)
  rw [totalScore, sum_inner] at h
  rw [← Fin.sum_univ_eq_sum_range]
  simpa [vector_inner, fullScore, projection, v, U] using h

variable {t r : ℝ}

local notation "A" => FKMLFractionalDensity.score

theorem scale_gap (ht : 0 < t) (r p : ℝ) :
    score t r p 0 = -1 - gap t r p * A t r p := by
  rw [shift_eq, ← true_gap ht]
  simp [score, scaleScore, quantile, physical, trueParam]
  field_simp
  ring

/-- Both fitted score equations expressed in gap units. -/
theorem gap_equations {ν : Measure ℝ} (s : IIDSample P ν) {w : Ω}
    (d : Bool) (ht : 0 < (orient d z).2.1)
    (hz : z ∈ domain ∩ holds none none a b)
    (hm : IsMaxOn (extendedTotal s logE n w) (domain ∩ holds none none a b) z)
    {u : ℕ → ℝ} (hu : ∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧ physical z (u i) = s.obs i w) :
    let y := orient d z
    (∑ i ∈ Finset.range n, A y.2.1 y.2.2 (mark d (u i))) = 0 ∧
    (∑ i ∈ Finset.range n, score y.2.1 y.2.2 (mark d (u i)) 0) = 0 := by
  have hl := stationary s hz hm hu
  have hs := scale_stationary s hz hm hu
  refine ⟨orient_zero d hl, ?_⟩
  have he (p : ℝ) : scaleScore z.2.2 z.2.1 (1 - p) = scaleScore z.2.1 z.2.2 p := by
    simp [scaleScore,quantile,locationScore]
    ring
  have ha (p : ℝ) : locationScore z.2.2 z.2.1 (1 - p) = -locationScore z.2.1 z.2.2 p := by
    simp [locationScore]
  cases d <;> simp [score,orient,mark,he,ha,Finset.sum_add_distrib,← Finset.sum_div,
    Finset.sum_neg_distrib,hl,hs]

theorem gap_antitone (ht : t ∈ Ioo (0 : ℝ) 1) (hr : r ∈ Ioo (0 : ℝ) 1) :
    AntitoneOn (A t r) (Ioo (0 : ℝ) 1) := by
  have h (x) (hx : x ∈ Ioo (0 : ℝ) 1) :
      HasDerivAt (A t r) (FKMLFractionalDensity.curvature t r x * jac t r x) x :=
    FKMLFractionalDensity.curvature_derivative ht.1 hx
  have hd : DifferentiableOn ℝ (A t r) (Ioo (0 : ℝ) 1) :=
    fun x hx ↦ (h x hx).differentiableAt.differentiableWithinAt
  apply antitoneOn_of_deriv_nonpos (convex_Ioo _ _) hd.continuousOn (hd.mono interior_subset)
  intro x hx
  have hx' := interior_subset hx
  rw [(h x hx').deriv]
  exact mul_nonpos_of_nonpos_of_nonneg (curvature_nonpos ht hr hx') (jac_pos ht.1 hx').le

/-- With k the ratio of reference to fitted scale, the profile comparison
bounds the relative scale change by the average reference scale score. -/
theorem profile_scale (ht : t ∈ Ioo (0 : ℝ) 1) (hr : r ∈ Ioo (0 : ℝ) 1)
    {u v : ℕ → ℝ} {k c : ℝ} (hk : 0 < k)
    (hu : ∀ i < n, u i ∈ Ioo (0 : ℝ) 1) (hv : ∀ i < n, v i ∈ Ioo (0 : ℝ) 1)
    (he : ∀ i < n, gap t r (v i) = k * gap t r (u i) + c)
    (h₁ : ∑ i ∈ Finset.range n, A t r (u i) = 0)
    (h₂ : ∑ i ∈ Finset.range n, A t r (v i) = 0)
    (h₃ : ∑ i ∈ Finset.range n, score t r (v i) 0 = 0) :
    n * |1 / k - 1| ≤ |∑ i ∈ Finset.range n, score t r (u i) 0| := by
  let S := ∑ i ∈ Finset.range n, score t r (u i) 0
  have h (i) (hi : i < n) :
      (gap t r (v i) - gap t r (u i)) * (A t r (v i) - A t r (u i)) ≤ 0 := by
    have hg := (gap_strictMonoOn ht.1 r).monotoneOn
    have ha := gap_antitone ht hr
    rcases le_total (u i) (v i) with hl|hl
    · exact mul_nonpos_of_nonneg_of_nonpos (sub_nonneg.mpr (hg (hu i hi) (hv i hi) hl))
        (sub_nonpos.mpr (ha (hu i hi) (hv i hi) hl))
    exact mul_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr (hg (hv i hi) (hu i hi) hl))
      (sub_nonneg.mpr (ha (hv i hi) (hu i hi) hl))
  have hb (i) (hi : i ∈ Finset.range n) :
      (k-1) * ((k-1) + k * score t r (u i) 0 - score t r (v i) 0) +
        c * A t r (v i) - k*c * A t r (u i) ≤ 0 := by
    have hh := mul_nonpos_of_nonneg_of_nonpos hk.le (h i (Finset.mem_range.mp hi))
    rw [scale_gap ht.1, scale_gap ht.1,he i (Finset.mem_range.mp hi)]
    rw [he i (Finset.mem_range.mp hi)] at hh
    linarith
  have H := Finset.sum_nonpos hb
  simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib,← Finset.mul_sum,Finset.sum_const,
    Finset.card_range,nsmul_eq_mul,h₁,h₂,h₃,mul_zero,sub_zero,add_zero] at H
  rw [← mul_sub] at H
  change (k-1) * (↑n * (k-1) + k * S) ≤ 0 at H
  change (n : ℝ) * |1/k-1| ≤ |S|
  rcases lt_trichotomy k 1 with hl|hl|hl
  · have hpos := nonneg_of_mul_nonpos_right H (sub_neg.mpr hl)
    rw [abs_of_nonneg (sub_nonneg.mpr ((le_div_iff₀ hk).mpr (by linarith)))]
    apply le_trans _ (le_abs_self S)
    field_simp
    linarith
  · simp [hl]
  have hneg := nonpos_of_mul_nonpos_right H (sub_pos.mpr hl)
  rw [abs_of_nonpos (sub_nonpos.mpr ((div_le_iff₀ hk).mpr (by linarith)))]
  apply le_trans _ (neg_le_abs S)
  field_simp
  linarith

private theorem increment_algebra {g y U V β C : ℝ} (hg : 0 < g) (hy : 0 < y)
    (h : |(V - β * y⁻¹) - (U - β * g⁻¹)| ≤ C * |y - g| + |β * y⁻¹ - β * g⁻¹|) :
    |(-1 - y * V) - (-1 - g * U)| ≤
      (y*C + 2*|β*g⁻¹| + |U|) * |y-g| := by
  have he : y * |β*y⁻¹ - β*g⁻¹| = |β*g⁻¹| * |y-g| := by
    rw [← abs_of_pos hy, ← abs_mul, ← abs_mul, abs_of_pos hy, ← abs_neg (β*g⁻¹ * (y-g))]
    congr 1
    field_simp
    ring
  have h' := mul_le_mul_of_nonneg_left h hy.le
  rw [mul_add,he] at h'
  rw [show (-1-y*V)-(-1-g*U) = -(y*((V-β*y⁻¹)-(U-β*g⁻¹)) + y*(β*y⁻¹-β*g⁻¹) +
    U*(y-g)) by ring, abs_neg]
  apply (abs_add_le _ _).trans
  apply (add_le_add_left (abs_add_le _ _) _).trans
  rw [abs_mul,abs_mul y,abs_of_pos hy,he,abs_mul U]
  linarith

/-- The log-scale score at a displaced endpoint has an integrable Lipschitz
bound when the opposite gap keeps at least half of its power lower bound. -/
theorem scale_increment (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : q.2.2 ∈ Ioo (0 : ℝ) (1 / 2)) :
    ∃ W : ℝ → ℝ, Measurable W ∧ Integrable W unitLaw ∧
      ∀ p ∈ Ioo (0 : ℝ) 1, ∀ u ∈ Ioo (0 : ℝ) 1,
      gap q.2.1 q.2.2 u - gap q.2.1 q.2.2 p ≤ (1-p)^q.2.2 / 2 →
      |score q.2.1 q.2.2 u 0 - score q.2.1 q.2.2 p 0| ≤
        W p * |gap q.2.1 q.2.2 u - gap q.2.1 q.2.2 p| := by
  let t := q.2.1
  let r := q.2.2
  have ht0 : 0 < t := by unfold t; linarith [ht.1]
  have hr0 : 0 < r := hr.1
  have hr' : r ∈ Ico (-1 : ℝ) (1 / 2) := ⟨by linarith,hr.2⟩
  have ht' : t ∈ Ioo (0 : ℝ) 1 := ⟨ht0,ht.2⟩
  have hr1 : r ∈ Icc (-1 : ℝ) 1 := ⟨hr'.1,by linarith [hr'.2]⟩
  obtain ⟨C,hC,h⟩ := signed_increment ht hr' zero_lt_one
  let W := fun p ↦ (1+t/r)*(C + 300 * weight r p) +
    2*|(1/t-1)*(gap t r p)⁻¹| + |A t r p|
  refine ⟨W,?_,?_,fun p hp u hu hh ↦ ?_⟩
  · have hm := measurable_gap t r
    unfold W weight FKMLFractionalDensity.score
    fun_prop
  · have hi : Integrable (weight r) unitLaw :=
      ((power_memLp hr'.2).comp_measurePreserving reflection).integrable_sq
    have hj := (inv_integrable ht' hr1).const_mul (1/t-1)
    have ha : Integrable (A t r) unitLaw := by
      have hs := (FKMLMixed.remainder_moment ht hr').2.1.add (basePole_integrable ht' hr1)
      simpa [remainder,t,r,Pi.add_def] using hs
    exact (((((integrable_const C).add (hi.const_mul 300)).const_mul (1+t/r))).add
      (hj.abs.const_mul 2)).add ha.abs
  have h₁ := h p hp u hu 1 (.inl rfl) (.inl rfl)
  have h₂ := h p hp u hu (-1) (.inr rfl) (.inr (.inr hh))
  simp only [one_mul, neg_mul, basePole,poleTerm,add_zero,mul_sub,sub_sub_sub_cancel_right] at h₁ h₂
  rw [scale_gap ht0,scale_gap ht0]
  have hg := gap_inside ht0 hr0 hu
  apply (increment_algebra (β := 1/t-1) (C := C + 300 * weight r p)
    (gap_inside ht0 hr0 hp).1 hg.1
    (abs_le.mpr ⟨by unfold regularPart at h₂; dsimp [t,r]; linarith,h₁⟩)).trans
  have hw : 0 ≤ weight r p := sq_nonneg _
  unfold W
  gcongr
  exact hg.2.le

variable [IsProbabilityMeasure P]

/-- A measurable location-only fit can be chosen on a compact interval.
Almost sure consistency makes it globally optimal eventually. -/
theorem location_reference (s : IIDSample P unitLaw) (hq : q ∈ domain) :
    ∃ Q : ℕ → Ω → Chart, (∀ n, AEMeasurable (Q n) P) ∧
      GlobalFit s hq (some q.1.2) (some q.2.1) (some q.2.2) Q := by
  let H := holds none (some q.1.2) (some q.2.1) (some q.2.2)
  let I := Icc (q.1.1 - 1) (q.1.1 + 1)
  let K := (I ×ˢ {q.1.2}) ×ˢ {q.2}
  have hk : IsCompact K := (isCompact_Icc.prod isCompact_singleton).prod isCompact_singleton
  have hq' : q ∈ K := ⟨⟨⟨by linarith,by linarith⟩,rfl⟩,rfl⟩
  have hs : K ⊆ domain ∩ H := by
    rintro ⟨⟨m,S⟩,a,b⟩ ⟨⟨_,hS⟩,he⟩
    change S = q.1.2 at hS
    change (a,b) = q.2 at he
    have ha := congrArg Prod.fst he
    have hb := congrArg Prod.snd he
    exact ⟨by simpa [domain,hS,show a = _ from ha,show b = _ from hb] using hq,
      ⟨mem_univ _,hS⟩,ha,hb⟩
  obtain ⟨m,hm⟩ := compact_selection (observed s hq) hk ⟨q,hq'⟩ (fun _ h ↦ (hs h).1)
  refine ⟨m.estimate,fun n ↦ (m.measurable_estimate n).aemeasurable,?_⟩
  filter_upwards [ae_all_iff.mpr hm,Strong.held_mle hq (observed s hq)] with w hw hc
  obtain ⟨hx,ht⟩ := hc _ _ _ _ (hs hq').2
  let L := fun n ↦ extendedTotal (observed s hq) logE n w
  have hex (n : ℕ) : ∃ z ∈ domain ∩ H, 3 ≤ n → IsMaxOn (L n) (domain ∩ H) z := by
    by_cases hn : 3 ≤ n
    · obtain ⟨z,hz,h⟩ := hx n hn
      exact ⟨z,hz,fun _ ↦ h⟩
    exact ⟨q,hs hq',fun h ↦ (hn h).elim⟩
  choose z hz hmax using hex
  have hconv := ht z (by filter_upwards [eventually_ge_atTop 3] with n hn using ⟨hz n,hmax n hn⟩)
  filter_upwards [hconv.fst_nhds.fst_nhds.eventually
    (Icc_mem_nhds (by linarith : q.1.1-1 < q.1.1) (by linarith : q.1.1 < q.1.1+1)),
    eventually_ge_atTop 3] with n hn hn'
  have hz' : z n ∈ K := ⟨⟨hn,(hz n).2.1.2⟩,Prod.ext (hz n).2.2.1 (hz n).2.2.2⟩
  refine ⟨hs (hw n).1,isMaxOn_iff.mpr fun v hv ↦ ?_⟩
  exact (isMaxOn_iff.mp (hmax n hn') v hv).trans (isMaxOn_iff.mp (hw n).2 _ hz')

variable {Q B : ℕ → Ω → Chart}

/-- Compare the joint fit Q to the fit B with only location free. -/
theorem global_scale_comparison (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ioo (0 : ℝ) (1 / 2))
    (hf : GlobalFit s hq none (some q.2.1) (some q.2.2) Q)
    (hb : GlobalFit s hq (some q.1.2) (some q.2.1) (some q.2.2) B) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      let x := orient d q
      let u := fun i ↦ mark d (fittedProb (B n w) (physical q (s.obs i w)))
      (∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧ gap x.2.1 x.2.2 (u i) =
        gap x.2.1 x.2.2 (mark d (s.obs i w)) + shift x (orient d (B n w))) ∧
      n * |(Q n w).1.2 / q.1.2 - 1| ≤ |∑ i ∈ Finset.range n, score x.2.1 x.2.2 (u i) 0| := by
  let x := orient d q
  have ht0 : 0 < x.2.1 := by unfold x; linarith [ht.1]
  have hr1 : x.2.2 < 1 := by unfold x; linarith [hr.2]
  have h₁ : q.2.1 < 1 ∧ q.2.2 < 1 := by
    cases d
    · exact ⟨ht.2,hr1⟩
    exact ⟨hr1,ht.2⟩
  filter_upwards [hf,hb,
    global_stationary s hq h₁.1 h₁.2 (by simp [holds,allowed]) hf,
    global_stationary s hq h₁.1 h₁.2 (by simp [holds,allowed]) hb] with w hw hb' hq' hu'
  filter_upwards [hw,hb',hq',hu'] with n hz hy hv hu
  let y := orient d (B n w)
  let z := orient d (Q n w)
  let u := fun i ↦ mark d (fittedProb (B n w) (physical q (s.obs i w)))
  let v := fun i ↦ mark d (fittedProb (Q n w) (physical q (s.obs i w)))
  have he (m : Chart) (ha : m.2.1 = q.2.1) (hb : m.2.2 = q.2.2) :
      (orient d m).2 = x.2 := by cases d <;> simp [x,orient,ha,hb,Prod.ext_iff]
  have hey : y.2 = x.2 := he _ hy.1.2.2.1 hy.1.2.2.2
  have hez : z.2 = x.2 := he _ hz.1.2.2.1 hz.1.2.2.2
  have hscale (m : Chart) : (orient d m).1.2 = m.1.2 := by cases d <;> rfl
  have hys : unit y = unit x := by
    unfold unit
    rw [hey,show y.1.2 = q.1.2 from (hscale _).trans hy.1.2.1.2,hscale q]
  have hx := orient_domain d hq
  have hdx : 0 < unit x := div_pos hx.1 ht0
  have hty : 0 < y.2.1 := by rw [hey]; exact ht0
  have htz : 0 < z.2.1 := by rw [hez]; exact ht0
  have hdz : 0 < unit z := div_pos (orient_domain d hz.1.1).1 htz
  have hpy (i) (hi : i < n) : physical y (u i) = physical x (mark d (s.obs i w)) := by
    unfold u x y
    rw [orient_physical,orient_physical,(hu.1 i hi).2]
  have hpz (i) (hi : i < n) : physical z (v i) = physical y (u i) := by
    rw [hpy i hi]
    unfold v x z
    rw [orient_physical,orient_physical,(hv.1 i hi).2]
  constructor
  · intro i hi
    refine ⟨mark_mem d (hu.1 i hi).1,?_⟩
    rw [fit_gap hx ht0 hty (hpy i hi),hys,hey,mul_div_cancel_left₀ _ hdx.ne']
  have hl := orient_zero (z := B n w) d hu.2
  have hs := gap_equations (observed s hq) d htz hz.1 hz.2 hv.1
  change (∑ i ∈ Finset.range n, A y.2.1 y.2.2 (u i)) = 0 at hl
  change (∑ i ∈ Finset.range n, A z.2.1 z.2.2 (v i)) = 0 ∧
    (∑ i ∈ Finset.range n, score z.2.1 z.2.2 (v i) 0) = 0 at hs
  rw [hey] at hl
  rw [hez] at hs
  have hratio : 1 / (unit x / unit z) = (Q n w).1.2 / q.1.2 := by
    rw [one_div, inv_div,unit,unit,hez,div_div_div_cancel_right₀ ht0.ne',hscale q,hscale (Q n w)]
  rw [← hratio]
  refine profile_scale ⟨ht0,ht.2⟩ ⟨hr.1,hr1⟩ (v := v) (c := (lower y - lower z) / unit z)
    (div_pos hdx hdz) (fun i hi ↦ mark_mem d (hu.1 i hi).1)
    (fun i hi ↦ mark_mem d (hv.1 i hi).1) ?_ hl hs.1 hs.2
  intro i hi
  have h := hpz i hi
  rw [gap_physical htz,gap_physical hty,hez,hey,hys] at h
  field_simp
  linarith

open Asymptotics.Endpoint Asymptotics.Face
attribute [local instance] poissonLaw_probability

omit [IsProbabilityMeasure P] in
private theorem gap_rate (ht : 1 / 2 < t) {R M ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ n : ℕ in atTop, ∀ h : ℝ, |(n : ℝ)^t * h| ≤ R →
      M * n * |h| ≤ √(n : ℝ) * ε := by
  have hl := ((tendsto_rpow_atTop (sub_pos.mpr ht)).comp
    (tendsto_natCast_atTop_atTop (R := ℝ))).eventually (eventually_ge_atTop (|M| * R / ε))
  filter_upwards [hl,eventually_gt_atTop 0] with n hn hn' h hh
  have hn0 : (0 : ℝ) < n := Nat.cast_pos.mpr hn'
  have hp := rpow_pos_of_pos hn0 t
  change |M| * R / ε ≤ (n : ℝ)^(t-1/2) at hn
  rw [rpow_sub hn0,← sqrt_eq_rpow,div_le_div_iff₀ hε (by positivity)] at hn
  rw [abs_mul,abs_of_pos hp] at hh
  apply le_of_mul_le_mul_left _ hp
  calc
    _ ≤ (n : ℝ) * (|M| * R) := by
      nlinarith only [mul_le_mul_of_nonneg_left
        (mul_le_mul (le_abs_self M) hh (by positivity) (by positivity)) hn0.le]
    _ ≤ _ := by
      have hs := mul_le_mul_of_nonneg_left hn (sqrt_nonneg (n : ℝ))
      rw [← mul_assoc, mul_comm (√(n : ℝ)), mul_assoc, mul_self_sqrt hn0.le] at hs
      linarith

omit [IsProbabilityMeasure P] in
private theorem norm_central (s : IIDSample P unitLaw) (d : Bool) (q : Chart)
    (n : ℕ) (w : Ω) :
    central s d q n w 0 = (√(n : ℝ))⁻¹ * ∑ i ∈ Finset.range n,
      score (orient d q).2.1 (orient d q).2.2 ((fromSide s d).obs i w) 0 := by
  simp [central,normalizedScore]

/-- For every positive tolerance, the root-n relative scale error is bounded
by the absolute normalized scale score at truth plus that tolerance with
probability tending to one. -/
theorem scale_control (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ioo (0 : ℝ) (1 / 2))
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : GlobalFit s hq none (some q.2.1) (some q.2.2) Q)
    {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ j in highProbability P, √(j.1 : ℝ) * |(Q j.1 j.2).1.2 / q.1.2 - 1| ≤
      |central s d q j.1 j.2 0| + ε := by
  obtain ⟨B,hbm,hb⟩ := location_reference s hq
  have hp := location_peak s d hq ht ⟨by linarith [hr.1],hr.2⟩ hbm hb
  unfold PeakLaw at hp
  apply highProbability_of_bounded (boundedInProbability_of_limit
    (hp.continuous_comp continuous_fst.fst))
  intro R hR
  obtain ⟨W,hWm,hWi,hW⟩ := scale_increment ht hr
  let M := (∫ v, W v ∂unitLaw) + 1
  obtain ⟨_,_,hg⟩ := weight_control (fromSide s d) hr.2 ht hR zero_lt_one
  refine highProbability_of_ae_imp (Eventually.of_forall (fun _ ↦ True.intro)) ?_ ?_
  · intro n
    have hy := shift_measurable d q hbm n
    have hc : AEMeasurable (fun w ↦ central s d q n w 0) P :=
      (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0).measurable.comp_aemeasurable
        (hp.forall_aemeasurable n).snd
    simp only [Function.comp_apply,imp_iff_not_or,ofPred_or]
    apply (nullMeasurableSet_le hy.norm aemeasurable_const).compl.union
    apply nullMeasurableSet_le <;> fun_prop
  filter_upwards [global_scale_comparison s d hq ht hr hf hb, hg,
    (fromSide s d).empiricalMean_tendsto_ae hWm hWi,sample_interior s] with w hprof hw hs hi
  have hlt : (∫ v, W v ∂unitLaw) < M := by unfold M; linarith
  filter_upwards [hprof, hw,hs.eventually (ge_mem_nhds hlt),eventually_gt_atTop 0,
    gap_rate (R := R) (M := M) ht.1 hε] with n hprof hn hsum hn' hrate _ hbound
  let x := orient d q
  let H := shift x (orient d (B n w))
  let u := fun i ↦ mark d (fittedProb (B n w) (physical q (s.obs i w)))
  let p := fun i ↦ (fromSide s d).obs i w
  let S := fun v ↦ score x.2.1 x.2.2 v 0
  have hn0 : (0 : ℝ) < n := Nat.cast_pos.mpr hn'
  change ‖(n : ℝ)^x.2.1 * H‖ ≤ R at hbound
  rw [Real.norm_eq_abs] at hbound
  have hdiff (i) (hil : i ∈ Finset.range n) : |S (u i) - S (p i)| ≤ W (p i) * |H| := by
    have hil' := Finset.mem_range.mp hil
    have hpi : p i ∈ Ioo (0 : ℝ) 1 := by
      rw [show p i = _ from fromSide_obs s d hi i]
      exact mark_mem d (hi i)
    have he : gap x.2.1 x.2.2 (u i) - gap x.2.1 x.2.2 (p i) = H := by
      rw [show p i = _ from fromSide_obs s d hi i,(hprof.1 i hil').2]
      exact add_sub_cancel_left _ _
    have hf' := hW _ hpi _ (hprof.1 i hil').1
    rw [he] at hf'
    exact hf' (hn.2 i hil' H ((le_abs_self _).trans hbound))
  have htotal : |(∑ i ∈ Finset.range n, S (u i)) - ∑ i ∈ Finset.range n, S (p i)| ≤
      √(n : ℝ) * ε := by
    rw [← Finset.sum_sub_distrib]
    apply (Finset.abs_sum_le_sum_abs _ _).trans
    apply (Finset.sum_le_sum hdiff).trans
    rw [← Finset.sum_mul]
    apply le_trans _ (hrate H hbound)
    apply mul_le_mul_of_nonneg_right _ (abs_nonneg _)
    rw [mul_comm M]
    simpa only [empiricalMean,smul_eq_mul,inv_mul_le_iff₀ hn0] using hsum
  rw [norm_central,abs_mul,abs_of_pos (inv_pos.mpr (sqrt_pos.mpr hn0))]
  apply le_of_mul_le_mul_left _ (sqrt_pos.mpr hn0)
  rw [← mul_assoc,mul_self_sqrt hn0.le,mul_add,mul_inv_cancel_left₀ (sqrt_pos.mpr hn0).ne']
  apply hprof.2.trans
  exact sub_le_iff_le_add'.mp ((abs_sub_abs_le_abs_sub _ _).trans htotal)


/-- Root-n localization of scale in the joint location and scale fit. -/
theorem scale_tight (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ioo (0 : ℝ) (1 / 2))
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : GlobalFit s hq none (some q.2.1) (some q.2.2) Q) :
    BoundedInProbability P (fun n w ↦ √(n : ℝ) * ((Q n w).1.2 / q.1.2 - 1)) := by
  have h := moments ht ⟨by linarith [hr.1],hr.2⟩
  have hZ : BoundedInProbability P (fun n w ↦ central s d q n w 0) :=
    boundedInProbability_of_limit ((h.clt (fromSide s d)).continuous_comp
      (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0))
  intro η hη
  have hη' := ENNReal.half_pos hη.ne'
  obtain ⟨R,hR,hr'⟩ := hZ _ hη'
  refine ⟨R+1,by positivity,?_⟩
  have hh := highProbability_iff.mp (scale_control s d hq ht hr hm hf zero_lt_one)
  filter_upwards [hr',hh.eventually (Iio_mem_nhds hη')] with n hn he
  refine lt_of_le_of_lt (le_trans (measure_mono ?_) (measure_union_le _ _))
    ((ENNReal.add_lt_add hn he).trans_le (ENNReal.add_halves η).le)
  intro w hw
  by_cases hb : R < ‖central s d q n w 0‖
  · exact Or.inl hb
  refine Or.inr fun hq' ↦ ?_
  change R+1 < ‖√(n : ℝ) * ((Q n w).1.2 / q.1.2 - 1)‖ at hw
  rw [Real.norm_eq_abs,abs_mul,abs_of_nonneg (sqrt_nonneg _)] at hw
  rw [Real.norm_eq_abs] at hb
  exact hw.not_ge (hq'.trans (add_le_add_left (le_of_not_gt hb) _))

private theorem log_linear {x : ℝ} (hx : 1 / 2 ≤ x) :
    |log x - (x - 1)| ≤ 2 * (x - 1)^2 := by
  have hx0 : 0 < x := by linarith
  have hl := log_le_sub_one_of_pos (inv_pos.mpr hx0)
  rw [log_inv] at hl
  rw [abs_of_nonpos (sub_nonpos.mpr (log_le_sub_one_of_pos hx0))]
  calc
    _ ≤ x⁻¹ - 1 + (x-1) := by linarith
    _ = (x-1)^2 / x := by field_simp; ring
    _ ≤ _ := by
      rw [div_le_iff₀ hx0]
      nlinarith [mul_le_mul_of_nonneg_right hx (sq_nonneg (x-1))]

/-- The log-scale coordinate used in the joint theorem and the relative
scale error agree to first order even with the endpoint fitted. -/
theorem log_scale_equivalent (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ioo (0 : ℝ) (1 / 2))
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : GlobalFit s hq none (some q.2.1) (some q.2.2) Q) :
    Tendsto (fun i ↦ block d q Q i.1 i.2 0 -
      √(i.1 : ℝ) * ((Q i.1 i.2).1.2 / q.1.2 - 1)) (highProbability P) (𝓝 0) := by
  rw [Metric.tendsto_nhds]
  intro ε hε
  apply highProbability_of_bounded (scale_tight s d hq ht hr hm hf)
  intro R hR
  have hs := tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  filter_upwards [highProbability_atTop P (hs.eventually
    (eventually_gt_atTop (max (2*R) (2*R^2/ε))))] with i hi hb
  let a := √(i.1 : ℝ)
  let x := (Q i.1 i.2).1.2 / q.1.2
  have h₁ : 2*R < a := (le_max_left _ _).trans_lt hi
  have h₂ : 2*R^2/ε < a := (le_max_right _ _).trans_lt hi
  have ha : 0 < a := by linarith
  change ‖a * (x-1)‖ ≤ R at hb
  rw [Real.norm_eq_abs] at hb
  have hx : 1 / 2 ≤ x := by
    apply le_of_mul_le_mul_left _ ha
    linarith [(abs_le.mp hb).1]
  have he : block d q Q i.1 i.2 0 = a * log x := by
    cases d <;> simp [block,vector,orient,a,x]
  rw [Real.dist_eq,sub_zero,he,← mul_sub,abs_mul,abs_of_pos ha]
  apply (mul_le_mul_of_nonneg_left (log_linear hx) ha.le).trans_lt
  apply lt_of_mul_lt_mul_left _ ha.le
  have hb' := pow_le_pow_left₀ (abs_nonneg _) hb 2
  rw [sq_abs,mul_pow] at hb'
  nlinarith only [hb',(div_lt_iff₀ hε).mp h₂]

end Asymptotics.FKMLMixed
