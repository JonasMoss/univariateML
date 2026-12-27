module

public import Asymptotics.Families.FKMLScaleUnboundedInfo
import all Asymptotics.Families.FKMLMixedScaleJoint
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Scale equation at a moving fractional endpoint with an infinite opposite tail

## Deviations
Issue #114. The location and scale are free, the two shapes are fixed.
Linearization uses a relative gap window, without any assumed rate.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLRegular Asymptotics.FKMLGlobal Asymptotics.FKMLFractional
namespace Asymptotics.FKMLMixed

variable {t r p : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

private def miss (t r η δ : ℝ) := {p ∈ Ioo (0 : ℝ) 1 | ∃ u ∈ Ioo (0 : ℝ) 1,
  |gap t r u - gap t r p| < δ * (1 + gap t r p) ∧
  η * |gap t r u - gap t r p| < |err t r p u| * (1 + gap t r p)}

private theorem miss_open (ht : 0 < t) (r η δ : ℝ) : IsOpen (miss t r η δ) := by
  apply isOpen_iff_mem_nhds.mpr
  rintro p ⟨hp,u,hu,hg,he⟩
  have h := gap_continuousAt t r hp
  have hh := (continuousAt_const (y := (1 : ℝ))).add h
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
  filter_upwards [isOpen_Ioo.mem_nhds hp,
    hd.eventually_lt ((continuousAt_const (y := δ)).mul hh) hg,
    ((continuousAt_const (y := η)).mul hd).eventually_lt (hf.mul hh) he] with x hx h₁ h₂
  exact ⟨hx,u,hu,h₁,h₂⟩

private theorem miss_eventually (ht : 0 < t) {η : ℝ} (hη : 0 < η)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hg₀ : 0 < 1 + gap t r p) :
    ∀ᶠ δ in 𝓝 (0 : ℝ), p ∉ miss t r η δ := by
  have h := (gap_derivS (r := r) ht hp).isLittleO.def (div_pos hη hg₀)
  obtain ⟨d,hd,hs⟩ := Metric.eventually_nhds_iff.mp h
  filter_upwards [gt_mem_nhds (div_pos hd hg₀)] with δ hδ
  rintro ⟨_,u,hu,hg,he⟩
  have hh := hs (y := gap t r u) (by rw [Real.dist_eq]; exact hg.trans ((lt_div_iff₀ hg₀).mp hδ))
  simp only [Real.norm_eq_abs,smul_eq_mul,Function.comp_apply,cdfGap,gap_cdf_eq ht r hp,
    gap_cdf_eq ht r hu] at hh
  rw [div_mul_eq_mul_div, le_div_iff₀ hg₀] at hh
  exact he.not_ge hh

private def coeff (t r p : ℝ) := |slopeS t r p| + |scaleCurv t r p|

private theorem coeff_meas (t r : ℝ) : Measurable (coeff t r) := by
  have h := measurable_slopeS t r
  have hf : Measurable (scaleCurv t r) := (measurable_gap t r).mul h
  unfold coeff
  fun_prop

private theorem weighted_abs {D : ℝ} (hg : 0 < gap t r p) :
    |D * slopeS t r p| = coeff t r p * (|D| / (1 + gap t r p)) := by
  rw [coeff,scaleCurv,abs_mul,abs_mul,abs_of_pos hg]
  field_simp

/-- A relative radius and an arbitrarily small mean error bound,
simultaneously valid for all trial probabilities in the window. -/
private theorem small_mean (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 0)
    (hci : Integrable (coeff t r) unitLaw)
    (hL : ∃ W : ℝ → ℝ, Measurable W ∧ Integrable W unitLaw ∧
      ∀ p ∈ Ioo (0 : ℝ) 1, ∀ u ∈ Ioo (0 : ℝ) 1,
      |gap t r u - gap t r p| ≤ (1 + gap t r p) / 2 →
        |S t r u - S t r p| ≤ W p * (|gap t r u - gap t r p| / (1 + gap t r p)))
    {η : ℝ} (hη : 0 < η) :
    ∃ δ > (0 : ℝ), ∃ B : ℝ → ℝ, Measurable B ∧ Integrable B unitLaw ∧
      (∀ p, 0 ≤ B p) ∧ (∫ p, B p ∂unitLaw) < 2*η ∧
      ∀ p ∈ Ioo (0 : ℝ) 1, ∀ u ∈ Ioo (0 : ℝ) 1,
        |gap t r u - gap t r p| / (1 + gap t r p) < δ →
        |err t r p u| ≤ B p * (|gap t r u - gap t r p| / (1 + gap t r p)) := by
  have ht0 : 0 < t := by linarith [ht.1]
  obtain ⟨W,hm,hi,h⟩ := hL
  let G := fun p ↦ |W p| + coeff t r p
  have hG : Integrable G unitLaw := hi.abs.add hci
  have hcm := coeff_meas t r
  obtain ⟨δ,_,hp,hl⟩ := exists_seq_strictAnti_tendsto (0 : ℝ)
  have hlim : Tendsto (fun n ↦ ∫ p, (miss t r η (δ n)).indicator G p ∂unitLaw)
      atTop (𝓝 0) := by
    rw [← integral_zero ℝ ℝ (μ := unitLaw)]
    apply tendsto_integral_of_dominated_convergence (fun p ↦ ‖G p‖)
      (fun n ↦ (hG.indicator (miss_open ht0 _ _ _).measurableSet).aestronglyMeasurable) hG.norm
    · intro n
      exact Eventually.of_forall fun p ↦ norm_indicator_le_norm_self _ _
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hpi
    have hg := unbounded_gap_pos ht hr hpi
    apply tendsto_const_nhds.congr'
    filter_upwards [hl.eventually (miss_eventually (r := r) ht0 hη hpi (by positivity))]
      with n hn
    exact (indicator_of_notMem hn G).symm
  obtain ⟨n,hn⟩ := (hlim.eventually (gt_mem_nhds hη)).exists
  have hb := (miss_open ht0 r η (δ n)).measurableSet
  let B := (miss t r η (δ n)).indicator G
  have hB : Integrable B unitLaw := hG.indicator hb
  have hpos (p) : 0 ≤ B p := indicator_nonneg (fun x _ ↦ by unfold G coeff; positivity) _
  refine ⟨min (δ n) (1/2),lt_min (hp n) (by norm_num),fun p ↦ η + B p,measurable_const.add
    ((show Measurable G by unfold G; fun_prop).indicator hb),(integrable_const η).add hB,
    fun p ↦ add_nonneg hη.le (hpos p),?_,fun p hpi u hu h₁ ↦ ?_⟩
  · rw [integral_add (integrable_const η) hB,integral_const]
    simp only [probReal_univ,one_smul]
    change (∫ p, B p ∂unitLaw) < η at hn
    linarith
  have hg := unbounded_gap_pos ht hr hpi
  have hg' : 0 < 1 + gap t r p := by positivity
  obtain ⟨h₂,h₃⟩ := lt_min_iff.mp h₁
  have hd : 0 ≤ |gap t r u - gap t r p| / (1 + gap t r p) := by positivity
  by_cases he : p ∈ miss t r η (δ n)
  · have hw := h p hpi u hu (by linarith [(div_lt_iff₀ hg').mp h₃])
    change |err t r p u| ≤ (η + B p) * _
    rw [show B p = |W p| + coeff t r p from indicator_of_mem he G,err]
    apply (abs_sub _ _).trans
    rw [weighted_abs hg]
    linarith [mul_le_mul_of_nonneg_right (le_abs_self (W p)) hd,mul_nonneg hη.le hd]
  have hx := le_of_not_gt fun he' ↦ he ⟨hpi,u,hu,(div_lt_iff₀ hg').mp h₂,he'⟩
  rw [← le_div_iff₀ hg',mul_div_assoc] at hx
  exact hx.trans (mul_le_mul_of_nonneg_right (le_add_of_nonneg_right (hpos p)) hd)

private theorem pointwise {H ρ δ τ b u : ℝ}
    (hg : 0 < gap t r p) (he : gap t r p + H = ρ * gap t r u)
    (hρ : 1 / 2 ≤ ρ) (hd : 2 * (|H| + |ρ - 1|) < δ) (hτ : |ρ - 1| ≤ τ)
    (hb : 0 ≤ b)
    (herr : |gap t r u - gap t r p| / (1 + gap t r p) < δ →
      |err t r p u| ≤ b * (|gap t r u - gap t r p| / (1 + gap t r p))) :
    |S t r p - (ρ - 1) * scaleCurv t r p - S t r u| ≤
      coeff t r p * |H| + 2 * (b + τ * coeff t r p) * (|H| + |ρ - 1|) := by
  let D := gap t r u - gap t r p
  let d := |D| / (1 + gap t r p)
  have hρ' : 0 < ρ := by linarith
  have hD : ρ * D = H - (ρ - 1) * gap t r p := by unfold D; linarith
  have hx : ρ * |D| ≤ |H| + |ρ - 1| * gap t r p := by
    rw [← abs_of_pos hρ', ← abs_mul, hD, abs_of_pos hρ']
    exact (abs_sub _ _).trans_eq (by rw [abs_mul, abs_of_pos hg])
  have h : d ≤ 2 * (|H| + |ρ - 1|) := by
    apply (div_le_iff₀ (by positivity : 0 < 1 + gap t r p)).mpr
    linarith [mul_nonneg (abs_nonneg H) hg.le, abs_nonneg (ρ - 1),
      mul_le_mul_of_nonneg_right hρ (abs_nonneg D)]
  have hco : 0 ≤ coeff t r p := by unfold coeff; positivity
  have hl : |D * slopeS t r p| = coeff t r p * d := weighted_abs hg
  have hτ' : 0 ≤ τ := (abs_nonneg _).trans hτ
  have h₁ : |H * slopeS t r p| ≤ coeff t r p * |H| := by
    rw [abs_mul, mul_comm]
    exact mul_le_mul_of_nonneg_right (le_add_of_nonneg_right (abs_nonneg _)) (abs_nonneg _)
  have h₂ : |(ρ-1) * (D * slopeS t r p)| ≤ τ * (coeff t r p * d) := by
    rw [abs_mul, hl]
    exact mul_le_mul_of_nonneg_right hτ (by unfold d; positivity)
  rw [show S t r p - (ρ-1) * scaleCurv t r p - S t r u =
      -((err t r p u + H * slopeS t r p) - (ρ-1) * (D * slopeS t r p)) by
        unfold err scaleCurv D
        linear_combination slopeS t r p * he, abs_neg]
  apply (abs_sub _ _).trans
  apply (add_le_add (abs_add_le _ _) h₂).trans
  have her : |err t r p u| ≤ b*d := herr (h.trans_lt hd)
  linarith only [h₁,her,mul_le_mul_of_nonneg_left h
    (show 0 ≤ b + τ * coeff t r p by positivity)]

private theorem sum_bound {n : ℕ} {p v : ℕ → ℝ} {B : ℝ → ℝ} {H z I M ε : ℝ}
    (hn : 0 < n) (hz : ∑ i ∈ Finset.range n, S t r (v i) = 0)
    (hc : (n : ℝ)⁻¹ * ∑ i ∈ Finset.range n, coeff t r (p i) ≤ M)
    (hb : (n : ℝ)⁻¹ * ∑ i ∈ Finset.range n, B (p i) ≤ ε / 2)
    (hi : |(n : ℝ)⁻¹ * (∑ i ∈ Finset.range n, scaleCurv t r (p i)) - I| ≤ ε / 2)
    (he : ∀ i < n, |S t r (p i) - z * scaleCurv t r (p i) - S t r (v i)| ≤
      coeff t r (p i) * |H| + B (p i) * (|H| + |z|)) :
    |(∑ i ∈ Finset.range n, S t r (p i)) - n * z * I| ≤ n * ((M + ε / 2) * |H| + ε * |z|) := by
  have hn0 : (0 : ℝ) < n := Nat.cast_pos.mpr hn
  have h := (Finset.abs_sum_le_sum_abs _ _).trans
    (Finset.sum_le_sum (s := Finset.range n) fun i hi ↦ he i (Finset.mem_range.mp hi))
  rw [Finset.sum_sub_distrib,Finset.sum_sub_distrib,← Finset.mul_sum,hz,sub_zero,
    Finset.sum_add_distrib,← Finset.sum_mul,← Finset.sum_mul] at h
  rw [inv_mul_le_iff₀ hn0] at hc hb
  have hu := mul_le_mul_of_nonneg_left hi (show 0 ≤ |(n : ℝ)*z| from abs_nonneg _)
  rw [← abs_mul, show (n : ℝ)*z * ((n : ℝ)⁻¹ *
      (∑ i ∈ Finset.range n, scaleCurv t r (p i)) - I) =
      z * (∑ i ∈ Finset.range n, scaleCurv t r (p i)) - n*z*I by field_simp,
    abs_mul,abs_of_pos hn0] at hu
  apply (abs_sub_le _ (z * ∑ i ∈ Finset.range n, scaleCurv t r (p i)) _).trans
  linarith only [h,hu,mul_le_mul_of_nonneg_right hc (abs_nonneg H),
    mul_le_mul_of_nonneg_right hb (add_nonneg (abs_nonneg H) (abs_nonneg z))]

/-- Uniform linearization at the global fit. The change induced by the
endpoint is bounded by a deterministic multiple of its displacement. -/
theorem scale_relative {q : Chart} {Q : ℕ → Ω → Chart} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Icc (-1 : ℝ) 0)
    (hf : GlobalFit s hq none (some q.2.1) (some q.2.2) Q)
    {ε : ℝ} (hε : 0 < ε) :
    ∃ M > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      let x := orient d q
      let H := shift x (orient d (Q n w))
      let z := (Q n w).1.2 / q.1.2 - 1
      |(∑ i ∈ Finset.range n, S x.2.1 x.2.2 ((fromSide s d).obs i w)) -
        n * z * info x.2.1 x.2.2 0 0| ≤ n * (M * |H| + ε * |z|) := by
  let t := (orient d q).2.1
  let r := (orient d q).2.2
  let a := fromSide s d
  have ht0 : 0 < t := by unfold t; linarith [ht.1]
  have hcm := coeff_meas t r
  have hci : Integrable (coeff t r) unitLaw :=
    (unbounded_slope_int ht hr).abs.add (unbounded_curv_int ht hr).abs
  let M := |∫ p, coeff t r p ∂unitLaw| + 1
  have hM : 0 < M := by unfold M; positivity
  have hmean : (∫ p, coeff t r p ∂unitLaw) < M :=
    (le_abs_self _).trans_lt (lt_add_one _)
  let τ := ε / 16 / M
  have hτ : 0 < τ := by unfold τ; positivity
  obtain ⟨W,hWm,hWi,_,hW⟩ := scale_lipschitz ht hr
  obtain ⟨δ,hδ,B,hBm,hBi,hBp,hBmean,hB⟩ := small_mean ht hr hci
    ⟨W,hWm,hWi,fun p hp u hu h ↦ (hW p hp u hu h).1⟩ (show 0 < ε/16 by positivity)
  let G := fun p ↦ 2 * (B p + τ * coeff t r p)
  have hGi : Integrable G unitLaw := (hBi.add (hci.const_mul τ)).const_mul 2
  have hGm : Measurable G := by unfold G; fun_prop
  have hGmean : (∫ p, G p ∂unitLaw) < ε/2 := by
    unfold G
    rw [integral_const_mul, integral_add hBi (hci.const_mul τ), integral_const_mul]
    have hτ' : τ*M = ε/16 := div_mul_cancel₀ _ hM.ne'
    linarith [mul_lt_mul_of_pos_left hmean hτ]
  have hc : Measurable (scaleCurv t r) := (measurable_gap t r).mul (measurable_slopeS t r)
  refine ⟨M+ε/2,by positivity,?_⟩
  filter_upwards [scale_equation s d hq ht (by linarith [hr.2]) hf, sample_interior a,
    a.empiricalMean_tendsto_ae hcm hci, a.empiricalMean_tendsto_ae hGm hGi,
    a.empiricalMean_tendsto_ae hc (unbounded_curv_int ht hr),
    Strong.held_mle hq (observed s hq), hf] with w he hp hc' hg hu hcons hw
  rw [unbounded_information ht hr] at hu
  have hl := (hcons none none (some q.2.1) (some q.2.2)
    (by simp [holds, allowed])).2 (fun n ↦ Q n w) hw
  have hρ := hl.fst_nhds.snd_nhds.div_const q.1.2
  rw [div_self hq.1.ne'] at hρ
  have hz := (hρ.sub_const 1).abs
  rw [sub_self, abs_zero] at hz
  have ho : Continuous (orient d) := by
    cases d <;> unfold orient <;> simp only [Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  have hs : ContinuousAt (shift (orient d q)) (orient d q) := by
    unfold shift lower
    fun_prop (disch := exact ht0.ne')
  have hH := (hs.tendsto.comp ((ho.tendsto q).comp hl)).abs
  rw [show shift (orient d q) (orient d q) = 0 by simp [shift], abs_zero] at hH
  have hd := (hH.add hz).const_mul 2
  rw [zero_add, mul_zero] at hd
  filter_upwards [he, hc'.eventually (ge_mem_nhds hmean), hg.eventually (ge_mem_nhds hGmean),
    hu.eventually (Metric.ball_mem_nhds _ (half_pos hε)), hd.eventually (gt_mem_nhds hδ),
    hz.eventually (ge_mem_nhds hτ), hρ.eventually (le_mem_nhds (show (1:ℝ)/2 < 1 by norm_num)),
    eventually_gt_atTop 0] with n he' hC hG hI hδ' hτ' hρ' hn
  rw [Real.dist_eq] at hI
  apply sum_bound (p := fun i ↦ a.obs i w) (B := G) hn he'.1 hC hG hI.le
  intro i hi
  obtain ⟨hv,heq⟩ := he'.2 i hi
  exact pointwise (unbounded_gap_pos ht hr (hp i)) heq hρ' hδ' hτ' (hBp _) (hB _ (hp i) _ hv)

end Asymptotics.FKMLMixed
