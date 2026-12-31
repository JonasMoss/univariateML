module

public import Asymptotics.Families.FKMLMixedScaleInfo
import all Asymptotics.Families.FKMLMixedScale
import all Asymptotics.Families.FKMLMixedScalePeak
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint fractional endpoint and Gaussian scale limit

## Deviations
Issue #114. Location and scale are free and the shapes are held fixed.
The opposite shape is strictly between zero and one half. We linearize
the scale equation directly, without a likelihood comparison hypothesis.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLRegular Asymptotics.FKMLGlobal Asymptotics.FKMLFractional
open Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLMixed

attribute [local instance] poissonLaw_probability
variable {t r p : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

private def err (t r p u : ℝ) :=
  S t r u - S t r p - (gap t r u - gap t r p) * slopeS t r p

private def bad (t r η δ : ℝ) := {p ∈ Ioo (0 : ℝ) 1 | ∃ u ∈ Ioo (0 : ℝ) 1,
  |gap t r u - gap t r p| < δ ∧ η * |gap t r u - gap t r p| < |err t r p u|}

private theorem bad_open (ht : 0 < t) (r η δ : ℝ) : IsOpen (bad t r η δ) := by
  apply isOpen_iff_mem_nhds.mpr
  rintro p ⟨hp,u,hu,hg,he⟩
  have h := gap_continuousAt t r hp
  have hd := (continuousAt_const (y := gap t r u) |>.sub h).abs
  have hx := hp.1
  have hy := sub_pos.mpr hp.2
  have hs : ContinuousAt (S t r) p := (derivS ht hp).continuousAt
  have ha : ContinuousAt (slopeS t r) p := by
    have hA := (FKMLFractionalDensity.curvature_derivative (r := r) ht hp).continuousAt
    unfold slopeS FKMLFractionalDensity.curvature
    fun_prop (disch := first | positivity | exact Or.inl hx.ne' | exact Or.inl hy.ne')
  have hf : ContinuousAt (fun x ↦ |err t r x u|) p :=
    (((continuousAt_const (y := S t r u)).sub hs).sub
      (((continuousAt_const (y := gap t r u)).sub h).mul ha)).abs
  filter_upwards [isOpen_Ioo.mem_nhds hp,hd.eventually (gt_mem_nhds hg),
    ((continuousAt_const (y := η)).mul hd).eventually_lt hf he] with x hx h₁ h₂
  exact ⟨hx,u,hu,h₁,h₂⟩

private theorem eventually_good (ht : 0 < t) {η : ℝ} (hη : 0 < η)
    (hp : p ∈ Ioo (0 : ℝ) 1) :
    ∀ᶠ δ in 𝓝 (0 : ℝ), p ∉ bad t r η δ := by
  have h := (gap_derivS (r := r) ht hp).isLittleO.def hη
  obtain ⟨d,hd,hs⟩ := Metric.eventually_nhds_iff.mp h
  filter_upwards [gt_mem_nhds hd] with δ hδ
  rintro ⟨_,u,hu,hg,he⟩
  have hh := hs (y := gap t r u) (by rw [Real.dist_eq]; exact hg.trans hδ)
  simp only [Real.norm_eq_abs,smul_eq_mul,Function.comp_apply,cdfGap,gap_cdf_eq ht r hp,
    gap_cdf_eq ht r hu] at hh
  exact he.not_ge hh

/-- A deterministic radius and an arbitrarily small mean error envelope
work for every trial that preserves the opposite gap. -/
private theorem envelope (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (0 : ℝ) (1 / 2))
    {η : ℝ} (hη : 0 < η) :
    ∃ δ > (0 : ℝ), ∃ B : ℝ → ℝ, Measurable B ∧ Integrable B unitLaw ∧
      (∀ p, 0 ≤ B p) ∧ (∫ p, B p ∂unitLaw) < 2*η ∧
      ∀ p ∈ Ioo (0 : ℝ) 1, ∀ u ∈ Ioo (0 : ℝ) 1,
        gap t r u - gap t r p ≤ (1-p)^r / 2 → |gap t r u - gap t r p| < δ →
        |err t r p u| ≤ B p * |gap t r u - gap t r p| := by
  have ht0 : 0 < t := by linarith [ht.1]
  obtain ⟨W,hm,hi,h⟩ := scale_increment (q := ((0,1),t,r)) ht hr
  let G := fun p ↦ 2 * |W p|
  have hG : Integrable G unitLaw := hi.abs.const_mul 2
  obtain ⟨δ,_,hp,hl⟩ := exists_seq_strictAnti_tendsto (0 : ℝ)
  have hlim : Tendsto (fun n ↦ ∫ p, (bad t r η (δ n)).indicator G p ∂unitLaw)
      atTop (𝓝 0) := by
    rw [← integral_zero ℝ ℝ (μ := unitLaw)]
    apply tendsto_integral_of_dominated_convergence (fun p ↦ ‖G p‖)
      (fun n ↦ (hG.indicator (bad_open ht0 _ _ _).measurableSet).aestronglyMeasurable) hG.norm
    · intro n
      exact Eventually.of_forall fun p ↦ norm_indicator_le_norm_self _ _
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hpi
    apply tendsto_const_nhds.congr'
    filter_upwards [hl.eventually (eventually_good (r := r) ht0 hη hpi)] with n hn
    exact (indicator_of_notMem hn G).symm
  obtain ⟨n,hn⟩ := (hlim.eventually (gt_mem_nhds hη)).exists
  have hb := (bad_open ht0 r η (δ n)).measurableSet
  let B := (bad t r η (δ n)).indicator G
  have hB : Integrable B unitLaw := hG.indicator hb
  have hpos (p) : 0 ≤ B p := indicator_nonneg (fun x _ ↦ by unfold G; positivity) _
  refine ⟨δ n,hp n,fun p ↦ η + B p,measurable_const.add
    ((show Measurable G by unfold G; fun_prop).indicator hb),(integrable_const η).add hB,
    fun p ↦ add_nonneg hη.le (hpos p),?_,fun p hpi u hu h₁ h₂ ↦ ?_⟩
  · rw [integral_add (integrable_const η) hB,integral_const]
    simp only [probReal_univ,one_smul]
    change (∫ p, B p ∂unitLaw) < η at hn
    linarith
  by_cases he : p ∈ bad t r η (δ n)
  · have hw : |S t r u - S t r p| ≤ W p * |gap t r u - gap t r p| := h p hpi u hu h₁
    have ha := slopeS_bound ht0 hr.1 hpi (h p hpi)
    change |err t r p u| ≤ (η + B p) * _
    rw [show B p = 2 * |W p| from indicator_of_mem he G,err]
    apply (abs_sub _ _).trans
    rw [abs_mul]
    linarith [mul_le_mul_of_nonneg_left ha (abs_nonneg (gap t r u - gap t r p)),
      mul_le_mul_of_nonneg_right (le_abs_self (W p)) (abs_nonneg (gap t r u - gap t r p)),
      mul_nonneg hη.le (abs_nonneg (gap t r u - gap t r p))]
  exact (le_of_not_gt fun he' ↦ he ⟨hpi,u,hu,h₂,he'⟩).trans
    (mul_le_mul_of_nonneg_right (le_add_of_nonneg_right (hpos p)) (abs_nonneg _))

private theorem linear_bound {a h ρ R L η δ u b : ℝ} (ha : 0 < a) (hb : 0 ≤ b)
    (hR : 0 < R) (hρ : |a * (ρ - 1)| ≤ R) (hh : a * |h| ≤ min 1 (η / 2))
    (hL : L = 1 + R * (1 + t / r)) (hd : R * (L / a) ≤ η / 2) (hd' : L / a < δ)
    (hu : gap t r u ∈ Ioo 0 (1 + t / r)) (he : gap t r p + h = ρ * gap t r u)
    (hguard : L / a ≤ (1 - p) ^ r / 2)
    (herr : gap t r u - gap t r p ≤ (1 - p) ^ r / 2 → |gap t r u - gap t r p| < δ →
      |err t r p u| ≤ b * |gap t r u - gap t r p|) :
    |a * S t r p - a * (ρ-1) * scaleCurv t r p - a * S t r u| ≤
      L * b + η * |slopeS t r p| := by
  let D := gap t r u - gap t r p
  have hi : a * D = a * h - a * (ρ-1) * gap t r u := by unfold D; linarith [congrArg (a * ·) he]
  have hD : a * |D| ≤ L := by
    rw [← abs_of_pos ha, ← abs_mul,hi,hL]
    apply (abs_sub _ _).trans
    rw [abs_mul,abs_mul,abs_of_pos ha,abs_of_pos hu.1]
    exact add_le_add (le_min_iff.mp hh).1 (mul_le_mul hρ hu.2.le hu.1.le hR.le)
  have hD' : |D| ≤ L/a := (le_div_iff₀ ha).mpr (by linarith)
  have h₁ : |a * err t r p u| ≤ L * b := by
    rw [abs_mul, abs_of_pos ha]
    have h := herr ((le_abs_self _).trans (hD'.trans hguard)) (hD'.trans_lt hd')
    exact (mul_le_mul_of_nonneg_left h ha.le).trans (by
      change a * (b * |D|) ≤ L * b
      linarith [mul_le_mul_of_nonneg_right hD hb])
  have h₂ : |a*h - a*(ρ-1)*D| ≤ η := by
    apply (abs_sub _ _).trans
    rw [abs_mul,abs_mul,abs_of_pos ha]
    linarith [(le_min_iff.mp hh).2,mul_le_mul hρ hD' (abs_nonneg D) hR.le]
  rw [show a * S t r p - a * (ρ-1) * scaleCurv t r p - a * S t r u =
      -(a * err t r p u + (a*h - a*(ρ-1)*D) * slopeS t r p) by
        unfold err scaleCurv D
        linear_combination a * slopeS t r p * he,abs_neg]
  apply (abs_add_le _ _).trans
  rw [abs_mul (a*h - _)]
  exact add_le_add h₁ (mul_le_mul_of_nonneg_right h₂ (abs_nonneg _))

private theorem linear_sum {n : ℕ} {p v : ℕ → ℝ} {G : ℝ → ℝ} {z : ℝ}
    (hn : 0 < n) (hz : ∑ i ∈ Finset.range n, S t r (v i) = 0)
    (he : ∀ i < n, |√(n : ℝ) * S t r (p i) - z * scaleCurv t r (p i) -
      √(n : ℝ) * S t r (v i)| ≤ G (p i)) :
    |(√(n : ℝ))⁻¹ * (∑ i ∈ Finset.range n, S t r (p i)) -
      z * ((n : ℝ)⁻¹ * ∑ i ∈ Finset.range n, scaleCurv t r (p i))| ≤
        (n : ℝ)⁻¹ * ∑ i ∈ Finset.range n, G (p i) := by
  have h := (Finset.abs_sum_le_sum_abs _ _).trans
    (Finset.sum_le_sum (s := Finset.range n) fun i hi ↦ he i (Finset.mem_range.mp hi))
  rw [Finset.sum_sub_distrib,Finset.sum_sub_distrib,← Finset.mul_sum,← Finset.mul_sum,
    ← Finset.mul_sum,hz,mul_zero,sub_zero] at h
  have hn0 : (0 : ℝ) < n := Nat.cast_pos.mpr hn
  apply le_trans _ (mul_le_mul_of_nonneg_left h (inv_nonneg.mpr hn0.le))
  rw [← abs_of_pos (inv_pos.mpr hn0),← abs_mul,abs_of_pos (inv_pos.mpr hn0)]
  apply le_of_eq
  congr 1
  field_simp
  linear_combination (-(∑ i ∈ Finset.range n, S t r (p i))) * (sq_sqrt hn0.le)

variable {q : Chart} {Q : ℕ → Ω → Chart} [IsProbabilityMeasure P]

theorem joint_equations (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 < 1)
    (hf : GlobalFit s hq none (some q.2.1) (some q.2.2) Q) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      let x := orient d q
      let v := fun i ↦ mark d (fittedProb (Q n w) (physical q (s.obs i w)))
      (∑ i ∈ Finset.range n, FKMLFractionalDensity.score x.2.1 x.2.2 (v i)) = 0 ∧
      (∑ i ∈ Finset.range n, S x.2.1 x.2.2 (v i)) = 0 ∧
      ∀ i < n, v i ∈ Ioo (0 : ℝ) 1 ∧
        gap x.2.1 x.2.2 ((fromSide s d).obs i w) + shift x (orient d (Q n w)) =
          (Q n w).1.2 / q.1.2 * gap x.2.1 x.2.2 (v i) := by
  let x := orient d q
  have ht0 : 0 < x.2.1 := by unfold x; linarith [ht.1]
  have hr1 : x.2.2 < 1 := hr
  have h₁ : q.2.1 < 1 ∧ q.2.2 < 1 := by
    cases d
    · exact ⟨ht.2,hr1⟩
    exact ⟨hr1,ht.2⟩
  filter_upwards [hf,sample_interior s,
    global_stationary s hq h₁.1 h₁.2 (by simp [holds,allowed]) hf] with w hw hi hs
  filter_upwards [hw,hs] with n hz hv
  let z := orient d (Q n w)
  let v := fun i ↦ mark d (fittedProb (Q n w) (physical q (s.obs i w)))
  have hez : z.2 = x.2 := by
    have ha : (Q n w).2.1 = q.2.1 := hz.1.2.2.1
    have hb : (Q n w).2.2 = q.2.2 := hz.1.2.2.2
    cases d <;> simp [x,z,orient,ha,hb,Prod.ext_iff]
  have htz : 0 < z.2.1 := by rw [hez]; exact ht0
  have hscale (m : Chart) : (orient d m).1.2 = m.1.2 := by cases d <;> rfl
  have hratio : unit z / unit x = (Q n w).1.2 / q.1.2 := by
    rw [unit,unit,hez,div_div_div_cancel_right₀ ht0.ne',hscale q,hscale (Q n w)]
  have he := (gap_equations (observed s hq) d htz hz.1 hz.2 hv.1)
  change (∑ i ∈ Finset.range n, FKMLFractionalDensity.score z.2.1 z.2.2 (v i)) = 0 ∧
    (∑ i ∈ Finset.range n, S z.2.1 z.2.2 (v i)) = 0 at he
  rw [hez] at he
  refine ⟨he.1,he.2,fun i hil ↦ ⟨mark_mem d (hv.1 i hil).1,?_⟩⟩
  have hph : physical z (v i) = physical x (mark d (s.obs i w)) := by
    unfold v x z
    rw [orient_physical,orient_physical,(hv.1 i hil).2]
  rw [fromSide_obs s d hi,fit_gap (orient_domain d hq) ht0 htz hph,hez,← hratio,div_mul_eq_mul_div]

theorem scale_equation (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 < 1)
    (hf : GlobalFit s hq none (some q.2.1) (some q.2.2) Q) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      let x := orient d q
      let v := fun i ↦ mark d (fittedProb (Q n w) (physical q (s.obs i w)))
      (∑ i ∈ Finset.range n, S x.2.1 x.2.2 (v i)) = 0 ∧
      ∀ i < n, v i ∈ Ioo (0 : ℝ) 1 ∧
        gap x.2.1 x.2.2 ((fromSide s d).obs i w) + shift x (orient d (Q n w)) =
          (Q n w).1.2 / q.1.2 * gap x.2.1 x.2.2 (v i) := by
  filter_upwards [joint_equations s d hq ht hr hf] with w hw
  filter_upwards [hw] with n hn
  exact hn.2

private theorem scale_window (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ioo (0 : ℝ) (1 / 2))
    (hf : GlobalFit s hq none (some q.2.1) (some q.2.2) Q)
    {R K ε : ℝ} (hR : 0 < R) (_hK : 0 < K) (hε : 0 < ε) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, |scaledShift d q Q n w| ≤ K →
      |√(n : ℝ) * ((Q n w).1.2 / q.1.2 - 1)| ≤ R →
      |central s d q n w 0 - √(n : ℝ) * ((Q n w).1.2 / q.1.2 - 1) *
        info (orient d q).2.1 (orient d q).2.2 0 0| < ε := by
  let t := (orient d q).2.1
  let r := (orient d q).2.2
  have ht0 : 0 < t := by unfold t; linarith [ht.1]
  have hr0 : 0 < r := hr.1
  let L := 1 + R*(1+t/r)
  have hL : 0 < L := by unfold L; positivity
  let M := ∫ p, |slopeS t r p| ∂unitLaw
  let η := ε/2/(1+2*L+|M|+R)
  have hη : 0 < η := by unfold η; positivity
  obtain ⟨δ,hδ,B,hBm,hBi,hBp,hBmean,hB⟩ := envelope ht hr hη
  let G := fun p ↦ L*B p + η*|slopeS t r p|
  have hGi : Integrable G unitLaw :=
    (hBi.const_mul L).add ((slopeS_int ht hr).abs.const_mul η)
  have hGm : Measurable G := by
    have hs := measurable_slopeS t r
    unfold G
    fun_prop
  have hGmean : (∫ p, G p ∂unitLaw) < ε - R*η := by
    unfold G
    rw [integral_add (hBi.const_mul L) ((slopeS_int ht hr).abs.const_mul η),
      integral_const_mul,integral_const_mul]
    have hb : η * (1+2*L+|M|+R) = ε/2 := div_mul_cancel₀ _ (by positivity)
    change L * _ + η * M < _
    linarith [mul_lt_mul_of_pos_left hBmean hL,mul_le_mul_of_nonneg_left (le_abs_self M) hη.le]
  have hc : Measurable (scaleCurv t r) := (measurable_gap t r).mul (measurable_slopeS t r)
  have hl : Tendsto (fun n : ℕ ↦ L/√(n : ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  have hl' := hl.const_mul R
  rw [mul_zero] at hl'
  filter_upwards [scale_equation s d hq ht (by linarith [hr.2]) hf,sample_interior (fromSide s d),
    window (fromSide s d) hr.2 hL,(fromSide s d).empiricalMean_tendsto_ae hGm hGi,
    (fromSide s d).empiricalMean_tendsto_ae hc (scaleCurv_int ht hr)] with w he hp hg hm hu
  rw [scale_information ht hr] at hu
  filter_upwards [he,hg,hm.eventually (gt_mem_nhds hGmean),
    hu.eventually (Metric.ball_mem_nhds _ hη),hl.eventually (gt_mem_nhds hδ),
    hl'.eventually (ge_mem_nhds (half_pos hη)),
    gap_rate (R := K) (M := 1) ht.1 (lt_min zero_lt_one (half_pos hη)),
    eventually_gt_atTop 0] with n he' hg' hm' hc' hδ' hd hrate hn hH hρ
  have hn0 : (0 : ℝ) < n := Nat.cast_pos.mpr hn
  have hh : √(n : ℝ) * |shift (orient d q) (orient d (Q n w))| ≤ min 1 (η/2) := by
    apply le_of_mul_le_mul_left _ (sqrt_pos.mpr hn0)
    rw [← mul_assoc,mul_self_sqrt hn0.le]
    simpa only [one_mul] using hrate _ hH
  let z := √(n : ℝ) * ((Q n w).1.2 / q.1.2 - 1)
  have hs : |central s d q n w 0 - z * empiricalMean (fromSide s d) (scaleCurv t r) n w| ≤
      empiricalMean (fromSide s d) G n w := by
    rw [norm_central]
    apply linear_sum (t := t) (r := r) (p := fun i ↦ (fromSide s d).obs i w) (G := G) hn he'.1
    intro i hi
    obtain ⟨hu,heq⟩ := he'.2 i hi
    exact linear_bound (sqrt_pos.mpr hn0) (hBp _) hR hρ hh rfl hd hδ'
      (gap_inside ht0 hr.1 hu) heq (hg' i hi) (hB _ (hp i) _ hu)
  rw [Real.dist_eq] at hc'
  have hz : |z * (empiricalMean (fromSide s d) (scaleCurv t r) n w - info t r 0 0)| ≤ R*η := by
    rw [abs_mul]
    exact mul_le_mul hρ hc'.le (abs_nonneg _) hR.le
  change |central s d q n w 0 - z * info t r 0 0| < ε
  change empiricalMean (fromSide s d) G n w < ε - R*η at hm'
  apply abs_lt.mpr; constructor <;> linarith [abs_le.mp hs,abs_le.mp hz]

/-- The central scale score equals information times the root-n relative
scale error up to a term tending to zero in probability. -/
theorem scale_linear (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ioo (0 : ℝ) (1 / 2))
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : GlobalFit s hq none (some q.2.1) (some q.2.2) Q) :
    Tendsto (fun i ↦ central s d q i.1 i.2 0 - √(i.1 : ℝ) *
      ((Q i.1 i.2).1.2 / q.1.2 - 1) * info (orient d q).2.1 (orient d q).2.2 0 0)
      (highProbability P) (𝓝 0) := by
  rw [Metric.tendsto_nhds]
  intro ε hε
  simp only [Real.dist_eq,sub_zero]
  have hp := scale_peak s d hq ht hr hm hf
  unfold PeakLaw at hp
  apply highProbability_of_bounded (scale_tight s d hq ht hr hm hf)
  intro R hR
  apply highProbability_of_bounded (boundedInProbability_of_limit
    (hp.continuous_comp continuous_fst.fst))
  intro K hK
  refine highProbability_of_ae_imp (Eventually.of_forall (fun _ ↦ True.intro)) ?_ ?_
  · intro n
    have hc : AEMeasurable (fun w ↦ central s d q n w 0) P :=
      (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0).measurable.comp_aemeasurable
        (hp.forall_aemeasurable n).snd
    have hy := shift_measurable d q hm n
    have hz : AEMeasurable (fun w ↦ √(n : ℝ)*((Q n w).1.2/q.1.2-1)) P := by fun_prop
    simp only [Function.comp_apply,imp_iff_not_or,ofPred_or]
    apply (nullMeasurableSet_le hy.norm aemeasurable_const).compl.union
    apply (nullMeasurableSet_le hz.norm aemeasurable_const).compl.union
    apply nullMeasurableSet_lt _ aemeasurable_const
    apply continuous_abs.measurable.comp_aemeasurable
    exact hc.sub (hz.mul aemeasurable_const)
  filter_upwards [scale_window s d hq ht hr hf hR hK hε] with w hw
  filter_upwards [hw] with n hn _ h₁ h₂
  exact hn (by rwa [Real.norm_eq_abs] at h₁) (by rwa [Real.norm_eq_abs] at h₂)

/-- For fixed shapes, the global endpoint and log-scale errors converge
jointly to the Poisson root and an independent normal score divided by
its information. Either end may be the fractional one. -/
theorem scale_joint (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ioo (0 : ℝ) (1 / 2))
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : GlobalFit s hq none (some q.2.1) (some q.2.2) Q) :
    TendstoInDistribution (fun n w ↦ (scaledShift d q Q n w, block d q Q n w 0)) atTop
      (fun z : PoissonSpace × V ↦ (poissonRoot (1 / (orient d q).2.1) z.1,
        z.2 0 / info (orient d q).2.1 (orient d q).2.2 0 0)) (fun _ ↦ P)
      ((poissonLaw (1 / (orient d q).2.1)).prod
        (multivariateGaussian 0 (info (orient d q).2.1 (orient d q).2.2))) := by
  have hp := scale_peak s d hq ht hr hm hf
  unfold PeakLaw at hp
  let I := info (orient d q).2.1 (orient d q).2.2 0 0
  have ha := PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0
  have hj := hp.continuous_comp (continuous_fst.fst.prodMk ((ha.comp continuous_snd).div_const I))
  refine limit_of_sub_tendstoInMeasure hj (fun n ↦
    (shift_measurable d q hm n).prodMk (ha.measurable.comp_aemeasurable
      (block_measurable d q hm n))) ?_
  have he := (log_scale_equivalent s d hq ht hr hm hf).sub
    ((scale_linear s d hq ht hr hm hf).div_const I)
  have hs : Tendsto (fun i ↦ block d q Q i.1 i.2 0 - central s d q i.1 i.2 0 / I)
      (highProbability P) (𝓝 0) := by
    simpa only [I,sub_div,mul_div_cancel_right₀ _ (scale_info_pos ht hr).ne',
      sub_sub_sub_cancel_right,zero_div,sub_zero] using he
  have hm' : TendstoInMeasure P (fun n w ↦ block d q Q n w 0 - central s d q n w 0 / I)
      atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_dist]
    intro ε hε
    simpa only [not_lt] using highProbability_iff.mp (Metric.tendsto_nhds.mp hs ε hε)
  have h0 : TendstoInMeasure P (fun (_ : ℕ) (_ : Ω) ↦ (0 : ℝ)) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp [hε.not_ge]
  simpa only [Function.comp_def, Prod.mk_sub_mk, sub_self] using pair_small h0 hm'

end Asymptotics.FKMLMixed
