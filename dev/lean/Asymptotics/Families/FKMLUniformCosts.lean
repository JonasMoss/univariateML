module

public import Asymptotics.Families.FKMLUniformSelection
import all Asymptotics.Families.FKMLUniformTrial
import all Asymptotics.Families.FKMLUniform
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Bounds for a single free shape at uniform truth

Write s for the held-side radius (scale) and L for the free-side radius.
The displacement of a fitted probability relative to the true uniform
coordinate can be absorbed in an integrable logarithmic error.

## Deviations
The fitted free shape s/L is positive. Consistency ensures this eventually.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology Asymptotics.FKMLFractional
namespace Asymptotics.FKMLGlobal.Uniform

def coord (b : Bool) (m S x : ℝ) := (S + orient b m x) / (2 * S)

def err (b : Bool) (m S δ x : ℝ) := log (1 + δ / coord b m S x)

def fit (b : Bool) (m s L : ℝ) := tilt b m s (s / L)

variable {m S s L x δ u p : ℝ} {b : Bool}

theorem coord_mem (b : Bool) (hs : 0 < S) (hx : x ∈ Ioo (m - S) (m + S)) :
    coord b m S x ∈ Ioo (0:ℝ) 1 := by
  cases b <;> simp only [coord,orient,Bool.false_eq_true,ite_false,ite_true,mem_Ioo] <;>
    rw [div_lt_iff₀ (by positivity)] <;>
    exact ⟨div_pos (by linarith [hx.1,hx.2]) (by positivity),by linarith [hx.1,hx.2]⟩

private theorem soft_lower (z : ℝ) : z / 2 ≤ log ((exp z + 1) / 2) := by
  rw [← exp_le_exp, exp_log (by positivity)]
  have h := sq_nonneg (exp (z / 2) - 1)
  rw [show exp z = exp (z / 2) * exp (z / 2) by rw [← exp_add]; ring_nf]
  linarith

private theorem soft_upper {z Z : ℝ} (hz : 0 ≤ z) (hZ : z ≤ Z) :
    log ((exp z + 1) / 2) ≤ exp Z / 2 * z := by
  have h := add_one_le_exp (-z)
  rw [exp_neg,← one_div,le_div_iff₀ (exp_pos z)] at h
  linarith [log_le_sub_one_of_pos (show 0 < (exp z + 1) / 2 by positivity),
    mul_le_mul_of_nonneg_right (exp_le_exp.mpr hZ) hz]

private theorem repr_cost (b : Bool) (hs : 0 < s) (hL : s ≤ L)
    (hl : -orient b m x < L) (hu : orient b m x ≤ s) :
    ∃ p ∈ Ioc (0:ℝ) 1, p * (L + s) ≤ orient b m x + L ∧
      orient b m x + L ≤ p ^ (s / L) * (L + s) ∧ 0 < density x (fit b m s L) ∧
      log (density x (fit b m s L)) =
        -log (2 * s) - log ((exp ((1 - s / L) * (-log p)) + 1) / 2) := by
  have h0 := hs.trans_le hL
  have ha := (div_le_one h0).mpr hL
  have he : s / (s / L) = L := by field_simp
  obtain ⟨p,hp,h,hd⟩ := inverse b hs (div_pos hs h0) ha (by rwa [he]) hu
  rw [he] at h
  have hpa : p ≤ p ^ (s / L) := by simpa using rpow_le_rpow_of_exponent_ge hp.1 hp.2 ha
  refine ⟨p,hp,by nlinarith,by nlinarith,?_⟩
  unfold fit
  rw [hd,rpow_def_of_pos hp.1,show log p * (s / L - 1) = (1 - s / L) * (-log p) by ring]
  let z := (1 - s / L) * (-log p)
  refine ⟨by positivity,?_⟩
  change log (s * (exp z + 1))⁻¹ = _
  rw [log_inv,show s * (exp z + 1) = 2 * s * ((exp z + 1) / 2) by ring,
    log_mul (show 2 * s ≠ 0 by positivity) (by positivity)]
  ring

/-- Log density upper bound for any positive fitted density. -/
theorem point_upper (hs : 0 < s) (hL : s ≤ L) (hS : 0 < S)
    (hx : x ∈ Ioo (m - S) (m + S)) (hd : 0 ≤ δ)
    (he : |L - S| + |s - S| ≤ δ * (L + s))
    (hp : 0 < density x (fit b m s L)) :
    log (density x (fit b m s L)) ≤ -log (2 * s) -
      ((L - s) / (2 * L)) * (depth b m S x - err b m S δ x) := by
  have h0 := hs.trans_le hL
  by_cases h : s = L
  · subst L
    have hb := (peak (tilt_mem b m hs (div_pos hs hs) ((div_le_one hs).mpr le_rfl)) x).1
    change density x (fit b m s s) ≤ (2 * s)⁻¹ at hb
    simpa only [log_inv,sub_self,zero_div,zero_mul,sub_zero] using log_le_log hp hb
  have hlt := hL.lt_of_ne h
  have H := (density_pos_iff (tilt_mem b m hs (div_pos hs h0) ((div_le_one h0).mpr hL))).mp hp
  have hpair : -orient b m x < L ∧ orient b m x ≤ s := by
    have hn := (div_lt_one h0).mpr hlt
    have hc : s / (s / L) = L := by field_simp
    have ha := div_pos hs h0
    cases b <;> simp [side,tilt,orient,ha.not_ge,hn.ne,hc] at H ⊢ <;>
      grind
  obtain ⟨p,hp',hl,_,_,hv⟩ := repr_cost b hs hL hpair.1 hpair.2
  let u := coord b m S x
  have hu : u ∈ Ioo (0:ℝ) 1 := coord_mem b hS hx
  have heq : u * (2 * S) = S + orient b m x := div_mul_cancel₀ _ (by positivity)
  have hpu : p ≤ u + δ := by
    apply le_of_mul_le_mul_right _ (show 0 < L + s by positivity)
    have h₁ := mul_le_mul_of_nonneg_left (le_abs_self (L - S)) (sub_nonneg.mpr hu.2.le)
    have h₂ := mul_le_mul_of_nonneg_left (neg_le_abs (s - S)) hu.1.le
    nlinarith [mul_nonneg hu.1.le (abs_nonneg (L - S)),
      mul_nonneg (sub_nonneg.mpr hu.2.le) (abs_nonneg (s - S))]
  have hlog := log_le_log hp'.1 hpu
  rw [show u + δ = u * (1 + δ / u) by have := hu.1; field_simp,
    log_mul hu.1.ne' (by have := hu.1; positivity)] at hlog
  rw [hv]
  change _ ≤ -log (2 * s) - _ * (-log u - log (1 + δ / u))
  have hmul := mul_le_mul_of_nonneg_left (neg_le_neg hlog) (sub_nonneg.mpr
    ((div_le_one h0).mpr hL))
  rw [show (L - s) / (2 * L) = (1 - s / L) / 2 by field_simp]
  linarith [soft_lower ((1 - s / L) * (-log p))]

def penalty (s L c : ℝ) := (L - s) / s * (-log c)

/-- Log density lower bound for a trial with positive fractional clearance c. -/
theorem point_lower {D c : ℝ} (hs : 0 < s) (hL : s ≤ L) (hS : 0 < S)
    (hx : x ∈ Ioo (m - S) (m + S)) (hd : 0 ≤ D) (hc : 0 < c)
    (he : |L - S| + |s - S| ≤ D * (L + s)) (hδ : D * (1 + D / c) ≤ δ)
    (hl : c * (L + s) ≤ orient b m x + L) (hu : orient b m x ≤ s) :
    0 < density x (fit b m s L) ∧
    -log (2 * s) - (exp (penalty s L c) / (2 * s) * (L - s)) *
      (depth b m S x + err b m S δ x) ≤ log (density x (fit b m s L)) := by
  have h0 := hs.trans_le hL
  have hls : 0 < L + s := by positivity
  obtain ⟨p,hp,_,hv,hpos,hval⟩ := repr_cost b hs hL (by linarith [mul_pos hc hls]) hu
  let u := coord b m S x
  let v := (orient b m x + L) / (L + s)
  have hcv : c ≤ v := (le_div_iff₀ hls).mpr hl
  have hv0 := hc.trans_le hcv
  have hvp : v ≤ p ^ (s / L) := (div_le_iff₀ hls).mpr hv
  have hmem : u ∈ Ioo (0:ℝ) 1 := coord_mem b hS hx
  have hu0 := hmem.1
  have h₁ := sub_nonneg.mpr hmem.2.le
  have huv : u - v ≤ D := by
    apply le_of_mul_le_mul_right _ hls
    have heq : u * (2 * S) = S + orient b m x := div_mul_cancel₀ _ (by positivity)
    have heq' : v * (L + s) = orient b m x + L := div_mul_cancel₀ _ hls.ne'
    nlinarith [mul_le_mul_of_nonneg_left (neg_le_abs (L - S)) h₁,
      mul_le_mul_of_nonneg_left (le_abs_self (s - S)) hu0.le,
      mul_nonneg hu0.le (abs_nonneg (L - S)),mul_nonneg h₁ (abs_nonneg (s - S))]
  have hr : u ≤ v * (1 + δ / u) := by
    have hh := (div_le_iff₀ hc).mp (le_refl (D / c))
    have hD : u ≤ (1 + D / c) * v := by
      nlinarith [mul_le_mul_of_nonneg_left hcv (div_nonneg hd hc.le)]
    have h := mul_le_mul_of_nonneg_left hD hd
    field_simp
    nlinarith [mul_le_mul_of_nonneg_right huv hu0.le,mul_le_mul_of_nonneg_right hδ hv0.le]
  have hδ0 : 0 ≤ δ := le_trans (by positivity) hδ
  have hh := log_le_log hu0 hr
  rw [log_mul hv0.ne' (by positivity)] at hh
  let z := (1 - s / L) * (-log p)
  have hz : 0 ≤ z := mul_nonneg (sub_nonneg.mpr ((div_le_one h0).mpr hL))
    (neg_nonneg.mpr (log_nonpos hp.1.le hp.2))
  have hlog := log_le_log hv0 hvp
  rw [log_rpow hp.1] at hlog
  have hcoef := div_nonneg (sub_nonneg.mpr hL) hs.le
  have hzv : z ≤ (L - s) / s * (-log v) := by
    rw [show z = (L - s) / s * (-(s / L * log p)) by unfold z; field_simp]
    exact mul_le_mul_of_nonneg_left (neg_le_neg hlog) hcoef
  have hZ : z ≤ penalty s L c :=
    hzv.trans (mul_le_mul_of_nonneg_left (neg_le_neg (log_le_log hc hcv)) hcoef)
  have hb : z ≤ (L - s) / s * (-log u + log (1 + δ / u)) :=
    hzv.trans (mul_le_mul_of_nonneg_left (by linarith) hcoef)
  refine ⟨hpos,?_⟩
  rw [hval]
  apply sub_le_sub_left
  apply (soft_upper hz hZ).trans
  apply (mul_le_mul_of_nonneg_left hb (by positivity : 0 ≤ exp (penalty s L c) / 2)).trans_eq
  change _ = _ * (-log u + log (1 + δ / u))
  ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (y : IIDSample P (Strong.law (param m S)))

theorem regular_sample (b : Bool) (hS : 0 < S) :
    ∀ᵐ w ∂P, (∀ i, y.obs i w ∈ Ioo (m - S) (m + S)) ∧
      Tendsto (fun n ↦ empiricalMean y (depth b m S) n w) atTop (𝓝 1) ∧
      ∀ N : ℕ → ℕ, Tendsto N atTop atTop → ∀ d : ℕ → ℝ, Tendsto d atTop (𝓝 0) →
        (∀ᶠ j in atTop, 0 ≤ d j) →
        Tendsto (fun j ↦ empiricalMean y (err b m S (d j)) (N j) w) atTop (𝓝 0) := by
  let μ := Strong.law (param m S)
  let : IsProbabilityMeasure μ := Strong.probability (mem m hS)
  have hi : ∀ᵐ x ∂μ, x ∈ Ioo (m - S) (m + S) := by
    rw [show μ = _ from law_eq m hS,Threshold.uniformLaw,ae_iff]
    change ((ENNReal.ofReal (m + S - (m - S)))⁻¹ • (volume.restrict (Ioo (m - S) (m + S))))
      (Ioo (m - S) (m + S))ᶜ = 0
    rw [smul_apply,Measure.restrict_apply measurableSet_Ioo.compl,compl_inter_self,
      measure_empty,smul_zero]
  have hm : Measurable (depth b m S) := by
    unfold depth; cases b <;> simp only [orient,Bool.false_eq_true,ite_false,ite_true] <;> fun_prop
  have hm' (a : ℝ) : Measurable (err b m S a) := by
    unfold err coord
    cases b <;> simp only [orient,Bool.false_eq_true,ite_false,ite_true] <;> fun_prop
  have hd := depth_mean b m hS
  have hid := Integrable.of_integral_ne_zero (hd.trans_ne one_ne_zero)
  let t := fun k : ℕ ↦ 1 / ((k:ℝ) + 1)
  have ht : Tendsto t atTop (𝓝 0) := tendsto_one_div_add_atTop_nhds_zero_nat
  have ht0 (k) : 0 < t k := by unfold t; positivity
  have hdom : Integrable (fun x ↦ log 2 + depth b m S x) μ :=
    (integrable_const _).add hid
  have hb (k : ℕ) : ∀ᵐ x ∂μ, ‖err b m S (t k) x‖ ≤ log 2 + depth b m S x := by
    filter_upwards [hi] with x hx
    have hu := coord_mem b hS hx
    have h0 := hu.1
    have hk : t k ≤ 1 := (div_le_one (by positivity : 0 < (k:ℝ) + 1)).mpr (by simp)
    have h := ht0 k
    rw [Real.norm_eq_abs,err,abs_of_nonneg (log_nonneg (le_add_of_nonneg_right (by positivity)))]
    change _ ≤ log 2 + -log (coord b m S x)
    rw [← sub_eq_add_neg,← log_div (by norm_num) h0.ne']
    apply log_le_log (by positivity)
    field_simp
    linarith [hu.2]
  have hlim : Tendsto (fun k ↦ ∫ x, err b m S (t k) x ∂μ) atTop (𝓝 0) := by
    rw [show (0:ℝ) = ∫ _x : ℝ, (0:ℝ) ∂μ by simp]
    apply tendsto_integral_of_dominated_convergence _ (fun k ↦ (hm' _).aestronglyMeasurable)
      hdom hb
    filter_upwards [hi] with x hx
    simpa [err] using (((ht.div_const (coord b m S x)).const_add 1).log
      (by simp : (1:ℝ) + 0 / coord b m S x ≠ 0))
  have hmean := y.empiricalMean_tendsto_ae hm hid
  rw [hd] at hmean
  have hall := ae_all_iff.mpr (fun k ↦ y.empiricalMean_tendsto_ae (hm' (t k))
    (hdom.mono' (hm' _).aestronglyMeasurable (hb k)))
  filter_upwards [StrongExcludes.observations y hi,hmean,hall] with w hw h1 hw'
  refine ⟨hw,h1,?_⟩
  intro N hN d hd' hpos
  apply Metric.tendsto_nhds.mpr
  intro ε hε
  obtain ⟨k,hk⟩ := (hlim.eventually (gt_mem_nhds hε)).exists
  filter_upwards [hpos,hd'.eventually (gt_mem_nhds (ht0 k)),
    ((hw' k).comp hN).eventually (gt_mem_nhds hk)] with j hj hj' hu
  rw [Real.dist_eq,sub_zero,abs_lt]
  have ha (i : ℕ) := (coord_mem b hS (hw i)).1
  have hn : 0 ≤ empiricalMean y (err b m S (d j)) (N j) w :=
    mul_nonneg (by positivity) (Finset.sum_nonneg fun i _ ↦ log_nonneg
      (le_add_of_nonneg_right (div_nonneg hj (ha i).le)))
  refine ⟨by linarith,lt_of_le_of_lt ?_ hu⟩
  exact mul_le_mul_of_nonneg_left (Finset.sum_le_sum fun i _ ↦
    log_le_log (add_pos_of_pos_of_nonneg one_pos (div_nonneg hj (ha i).le))
      (add_le_add le_rfl (div_le_div_of_nonneg_right hj'.le (ha i).le))) (by positivity)

end Asymptotics.FKMLGlobal.Uniform
