module

public import UnivariateML.Family.SS3Collapse
public import UnivariateML.Family.SS3HeldMomentsShape
import Mathlib.Analysis.SpecialFunctions.Log.NegMulLog

set_option linter.style.header false

/-! # Joint lower-shape and width limits with standard deviation held -/

@[expose] public section

open Set Filter Real
open scoped Topology

namespace UnivariateML.SS3LowerShape

open SS3HeldShapeSkew SS3HeldMomentsShape TwoPieceStudent SS3Collapse

noncomputable section

variable {n : ℕ}

private def scaledVariance (q w : ℝ) : ℝ :=
  (1-(q-2)*halfMoment q^2)*(1-2*w)^2 + w*(1-w)

private theorem scaled_eq {q w : ℝ} (hq : q ≠ 2) :
    scaledVariance q w = (q-2)*varianceFraction q w := by
  unfold scaledVariance varianceFraction
  field_simp [sub_ne_zero.mpr hq]

private theorem floor_pos {a : ℝ} (ha : a ∈ Icc (0 : ℝ) 1) :
    0 < scaledVariance 2 a := by
  unfold scaledVariance
  simp only [sub_self,zero_mul,sub_zero,one_mul]
  rcases eq_endpoints_or_mem_Ioo_of_mem_Icc ha with rfl | rfl | h
  · norm_num
  · norm_num
  · exact add_pos_of_nonneg_of_pos (sq_nonneg _) (mul_pos h.1 (sub_pos.mpr h.2))

/-- As shape approaches two, held standard deviation forces width to
shrink at square-root rate. This holds jointly with the skew limit,
including either half corner. The shape gap times the log width vanishes. -/
theorem width_rate {ι : Type*} {l : Filter ι} {q w : ι → ℝ} {σ a : ℝ}
    (hσ : 0 < σ) (ha : a ∈ Icc (0 : ℝ) 1) (hq : Tendsto q l (𝓝[>] 2))
    (hw : Tendsto w l (𝓝 a)) (hmem : ∀ᶠ t in l, w t ∈ Icc (0 : ℝ) 1) :
    Tendsto (fun t ↦ inverseWidth (q t) σ (w t)) l atTop ∧
      Tendsto (fun t ↦ (q t-2)*log (inverseWidth (q t) σ (w t))) l (𝓝 0) := by
  obtain ⟨hq',hq₀⟩ := tendsto_nhdsWithin_iff.mp hq
  have hd : Tendsto (fun t ↦ q t-2) l (𝓝 0) := by
    simpa only [sub_self] using hq'.sub_const 2
  have hM := ((halfMoment_continuousAt (by norm_num : 1 < (2 : ℝ))).tendsto.comp hq').pow 2
  have hm := (tendsto_const_nhds (x := (1 : ℝ))).sub (hd.mul hM)
  have hz := ((hw.const_mul 2).const_sub 1).pow 2
  have hV : Tendsto (fun t ↦ scaledVariance (q t) (w t)) l (𝓝 (scaledVariance 2 a)) := by
    unfold scaledVariance
    simpa only [zero_mul, sub_self, sub_zero, Function.comp_apply] using (hm.mul hz).add (hw.mul (hw.const_sub 1))
  let A (t : ι) := sqrt (scaledVariance (q t) (w t)) / σ
  have hA : Tendsto A l (𝓝 (sqrt (scaledVariance 2 a) / σ)) := hV.sqrt.div_const _
  have hA₀ : 0 < sqrt (scaledVariance 2 a) / σ := div_pos (sqrt_pos.2 (floor_pos ha)) hσ
  have hwid : ∀ᶠ t in l, inverseWidth (q t) σ (w t) = A t / sqrt (q t-2) := by
    filter_upwards [hq₀,hmem] with t ht hw
    change 2 < q t at ht
    have hv : 0 < varianceFraction (q t) (w t) := varianceFraction_pos ht hw
    have hd' : 0 < q t-2 := sub_pos.mpr ht
    unfold inverseWidth A
    rw [scaled_eq ht.ne',sqrt_mul hd'.le]
    field_simp [(sqrt_pos.2 hd').ne',hσ.ne']
  have hs : Tendsto (fun t ↦ sqrt (q t-2)) l (𝓝[>] 0) := by
    refine tendsto_nhdsWithin_iff.mpr ⟨?_, hq₀.mono fun _ h ↦ sqrt_pos.2 (sub_pos.mpr h)⟩
    simpa only [sqrt_zero] using hd.sqrt
  constructor
  · apply (hA.pos_mul_atTop hA₀ hs.inv_tendsto_nhdsGT_zero).congr'
    filter_upwards [hwid] with t ht
    rw [ht,div_eq_mul_inv]
    rfl
  · have hlogA := (continuousAt_log hA₀.ne').tendsto.comp hA
    have hδ : Tendsto (fun t ↦ (q t-2)*log (q t-2)) l (𝓝 0) := by
      change Tendsto ((fun z : ℝ ↦ z*log z) ∘ fun t ↦ q t-2) l (𝓝 0)
      have hh := continuous_mul_log.continuousAt.tendsto.comp hd
      rwa [zero_mul] at hh
    have h := (hd.mul hlogA).sub (hδ.div_const 2)
    simp only [zero_mul,zero_div,sub_self] at h
    apply h.congr'
    filter_upwards [hwid,hq₀,hA.eventually (lt_mem_nhds hA₀)] with t ht hq hA
    change 2 < q t at hq
    change 0 < A t at hA
    simp only [Function.comp_apply]
    rw [ht,log_div hA.ne' (sqrt_pos.2 (sub_pos.mpr hq)).ne',log_sqrt (sub_nonneg.mpr hq.le)]
    ring

private theorem rate_factor {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (y : ℝ)
    {q u : ι → ℝ} (h : Tendsto (fun t ↦ (q t-2)*log (u t)) l (𝓝 0)) :
    Tendsto (fun t ↦ exp (-(q t-2)*((n : ℝ)-TDist.multiplicity x y)*log (u t))) l (𝓝 1) := by
  have he := h.const_mul (-((n : ℝ)-TDist.multiplicity x y))
  rw [mul_zero] at he
  have he' := continuous_exp.continuousAt.tendsto.comp he
  rw [exp_zero] at he'
  apply he'.congr
  intro t
  simp only [Function.comp_apply]
  congr 1
  ring

/-- For held mean and standard deviation the shape-two endpoint has the
three multiplicity branches. At criticality the broad-side tie factor
and off-atom weights give the full joint product, including half corners. -/
theorem heldMean_lower_shape {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (μ : ℝ)
    {q w : ι → ℝ} {σ a : ℝ} (hσ : 0 < σ) (ha : a ∈ Icc (0 : ℝ) 1)
    (hq : Tendsto q l (𝓝[>] 2)) (hw : Tendsto w l (𝓝 a))
    (hmem : ∀ᶠ t in l, w t ∈ Ioo (0 : ℝ) 1) :
    let E := TDist.exponent x μ 2
    let f (t : ι) := SS3HeldMomentsShape.objective x μ (q t) σ (w t)
    (0 < E → Tendsto f l (𝓝 0)) ∧
    (E = 0 → Tendsto f l (𝓝 (heldMeanHeight x μ 2 a))) ∧
    (E < 0 → a ∈ Ioo 0 1 → Tendsto f l atTop) := by
  intro E f
  let u (t : ι) := inverseWidth (q t) σ (w t)
  let c (t : ι) := heldMeanJoin μ (q t) (u t) (w t)
  let g (t : ι) := exp (-(q t-2)*((n : ℝ)-TDist.multiplicity x μ)*log (u t)) *
    remnant x μ (q t) (w t) (c t) (u t)
  obtain ⟨hu,hr⟩ := width_rate hσ ha hq hw (hmem.mono fun _ h ↦ ⟨h.1.le,h.2.le⟩)
  obtain ⟨hq',hq₀⟩ := tendsto_nhdsWithin_iff.mp hq
  have hg : Tendsto g l (𝓝 (heldMeanHeight x μ 2 a)) := by
    have hh := (rate_factor x μ hr).mul
      (heldMean_remnant_limit_moving x μ (by norm_num : (1 : ℝ) < 2) hu hw hq')
    rwa [one_mul] at hh
  have hfac : (fun t ↦ exp (-E * log (u t)) * g t) =ᶠ[l] f := by
    filter_upwards [hmem,hu.eventually_gt_atTop 0] with t ht ht'
    have he : TDist.exponent x μ (q t) = E + (q t-2)*((n : ℝ)-TDist.multiplicity x μ) := by
      unfold E TDist.exponent
      ring
    change _ = value x (q t) (w t) (c t,u t)
    rw [factorization x μ _ _ _ _ ht' ht,he]
    unfold g
    rw [← mul_assoc, ← exp_add]
    congr 2
    ring
  refine ⟨?_,?_,?_⟩
  · intro he
    have ht := tendsto_exp_atBot.comp ((tendsto_log_atTop.comp hu).const_mul_atTop_of_neg (neg_lt_zero.mpr he))
    have h := (ht.mul hg).congr' hfac
    simpa only [zero_mul] using h
  · intro he
    apply hg.congr'
    filter_upwards [hfac] with t ht
    simpa only [he,neg_zero,zero_mul,exp_zero,one_mul] using ht
  · intro he ha'
    have hp : 0 < heldMeanHeight x μ 2 a := by
      unfold heldMeanHeight meanTie
      refine mul_pos (exp_pos _) (Finset.prod_pos fun i _ ↦ ?_)
      by_cases hi : x i = μ
      · simp [hi,exp_pos]
      · simp only [hi,ite_false]
        have hs : 0 < side a (x i-μ) := by
          unfold side
          split
          · exact ha'.1
          · exact sub_pos.mpr ha'.2
        exact rpow_pos_of_pos (div_pos (sq_pos_of_pos hs) (sq_pos_of_ne_zero (sub_ne_zero.mpr hi))) _
    have ht := tendsto_exp_atTop.comp ((tendsto_log_atTop.comp hu).const_mul_atTop (neg_pos.mpr he))
    refine (hg.pos_mul_atTop hp ht).congr' ?_
    filter_upwards [hfac] with t ht
    exact (mul_comm _ _).trans ht


/-- With standard deviation held and join free, lower-shape collapse
has a sharp upper value at every atom and limiting skew. The exact join
realizes the critical value and diverges when the exponent is negative
and the limiting skew is interior. -/
theorem freeMean_lower_shape {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (y : ℝ)
    {q w c : ι → ℝ} {σ a : ℝ} (hσ : 0 < σ) (ha : a ∈ Icc (0 : ℝ) 1)
    (hq : Tendsto q l (𝓝[>] 2)) (hw : Tendsto w l (𝓝 a))
    (hmem : ∀ᶠ t in l, w t ∈ Ioo (0 : ℝ) 1) (hc : Tendsto c l (𝓝 y)) :
    let E := TDist.exponent x y 2
    let f (b : ι → ℝ) (t : ι) := value x (q t) (w t) (b t,inverseWidth (q t) σ (w t))
    (0 < E → Tendsto (f c) l (𝓝 0)) ∧
    (E = 0 → Tendsto (f (fun _ ↦ y)) l (𝓝 (freeMeanHeight x y 2 a)) ∧
      ∀ B > freeMeanHeight x y 2 a, ∀ᶠ t in l, f c t < B) ∧
    (E < 0 → a ∈ Ioo 0 1 → Tendsto (f (fun _ ↦ y)) l atTop) := by
  intro E f
  let u (t : ι) := inverseWidth (q t) σ (w t)
  let d (t : ι) := exp (-(q t-2)*((n : ℝ)-TDist.multiplicity x y)*log (u t))
  obtain ⟨hu,hr⟩ := width_rate hσ ha hq hw (hmem.mono fun _ h ↦ ⟨h.1.le,h.2.le⟩)
  have hq' := (tendsto_nhdsWithin_iff.mp hq).1
  have hd : Tendsto d l (𝓝 1) := rate_factor x y hr
  obtain ⟨g,hg,hg'⟩ := freeMean_remnant_upper x y (by norm_num : 0 < (2 : ℝ)) hc hu hw hq'
  obtain ⟨j,hj,hj'⟩ := freeMean_remnant_upper x y (by norm_num : 0 < (2 : ℝ))
    (c := fun _ ↦ y) tendsto_const_nhds hu hw hq'
  have hgD : Tendsto (fun t ↦ d t * g t) l (𝓝 (freeMeanHeight x y 2 a)) := by simpa using hd.mul hg
  have hjD : Tendsto (fun t ↦ d t * j t) l (𝓝 (freeMeanHeight x y 2 a)) := by simpa using hd.mul hj
  have hfac (b : ι → ℝ) :
      (fun t ↦ exp (-E * log (u t)) * (d t * remnant x y (q t) (w t) (b t) (u t))) =ᶠ[l] f b := by
    filter_upwards [hmem,hu.eventually_gt_atTop 0] with t ht ht'
    have he : TDist.exponent x y (q t) = E + (q t-2)*((n : ℝ)-TDist.multiplicity x y) := by
      unfold E TDist.exponent
      ring
    change _ = value x (q t) (w t) (b t,u t)
    rw [factorization x y _ _ _ _ ht' ht,he]
    unfold d
    rw [← mul_assoc, ← exp_add]
    congr 2
    ring
  have hjFact : (fun t ↦ exp (-E * log (u t)) * (d t * j t)) =ᶠ[l] f (fun _ ↦ y) := by
    filter_upwards [hfac (fun _ ↦ y),hj'] with t ht ht'
    rw [← ht,ht'.2 rfl]
  have hbound : ∀ᶠ t in l, f c t ≤ exp (-E*log (u t)) * (d t*g t) := by
    filter_upwards [hfac c,hg'] with t ht ht'
    rw [← ht]
    exact mul_le_mul_of_nonneg_left
      (mul_le_mul_of_nonneg_left ht'.1 (exp_nonneg _)) (exp_nonneg _)
  refine ⟨?_,?_,?_⟩
  · intro he
    have ht := tendsto_exp_atBot.comp ((tendsto_log_atTop.comp hu).const_mul_atTop_of_neg
      (neg_lt_zero.mpr he))
    have ht' := ht.mul hgD
    rw [zero_mul] at ht'
    exact squeeze_zero' (.of_forall fun _ ↦ exp_nonneg _) hbound ht'
  · intro he
    refine ⟨hjD.congr' (hjFact.mono fun t ht ↦ by
      simpa only [he,neg_zero,zero_mul,exp_zero,one_mul] using ht),?_⟩
    intro B hB
    filter_upwards [hbound,hgD.eventually (gt_mem_nhds hB)] with t ht hl
    rw [he,neg_zero,zero_mul,exp_zero,one_mul] at ht
    exact ht.trans_lt hl
  · intro he ha'
    have hp : 0 < freeMeanHeight x y 2 a := by
      unfold freeMeanHeight
      refine mul_pos (exp_pos _) (Finset.prod_pos fun i _ ↦ ?_)
      by_cases hi : x i = y
      · simp [hi]
      · simp only [hi,ite_false]
        have hs : 0 < side a (x i-y) := by
          unfold side
          split
          · exact ha'.1
          · exact sub_pos.mpr ha'.2
        exact rpow_pos_of_pos (div_pos (sq_pos_of_pos hs) (sq_pos_of_ne_zero (sub_ne_zero.mpr hi))) _
    have ht := tendsto_exp_atTop.comp ((tendsto_log_atTop.comp hu).const_mul_atTop (neg_pos.mpr he))
    refine (hjD.pos_mul_atTop hp ht).congr' ?_
    filter_upwards [hjFact] with t ht
    exact (mul_comm _ _).trans ht

end
end UnivariateML.SS3LowerShape

end
