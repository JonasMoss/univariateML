module

public import Asymptotics.Families.FKMLRegularInverse
import all Asymptotics.Families.FKMLRegularShape
import all Asymptotics.Families.FKMLRegularLikelihood
import all Asymptotics.Families.FKMLRegularInverse
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Second-order bounds for the two FKML tails

## Deviations
Issue #114. The estimates are pointwise in the true shapes. The constants
are conservative and do not assert uniformity across the half boundary.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLRegular

variable {a b p u r l x E : ℝ}

/-- Integrate the exponential remainder. This works across shape zero. -/
theorem fixed_tail_error (hp : p ∈ Ioo (0 : ℝ) 1) (a : ℝ)
    (hl : |l| ≤ r) (hx : |x| ≤ r) (hr : r * (1 + |log p|) ≤ E) (he : E ≤ 1) :
    |exp l * tail (a + x) p - tail a p - l * tail a p + x * velocity a p| ≤
      E * r * cost a p := by
  have h : p ∈ Ioc (0 : ℝ) 1 := ⟨hp.1, hp.2.le⟩
  have ht (b : ℝ) : (∫ u in p..1, u ^ (b - 1)) = tail b p := by
    rw [intervalIntegral.integral_symm, tail_int h, neg_neg]
  have hn := (abs_nonneg l).trans hl
  have hE : 0 ≤ E := (by positivity : 0 ≤ r * (1 + |log p|)).trans hr
  let C := E * (r * (1 + |log p|))
  have hc : C * tail a p ≤ E * r * cost a p := by
    refine (mul_le_mul_of_nonneg_left (tail_log_bound hp a)
      (show 0 ≤ C by unfold C; positivity)).trans ?_
    unfold cost C
    have := hp.1
    linarith only [show 0 ≤ E * r * (1 + |log p|) * (|log p| * (1 + p ^ a)) by positivity]
  have hv : velocity a p = -(∫ u in p..1, u ^ (a - 1) * log u) := by
    rw [velocity, intervalIntegral.integral_symm]
  refine le_trans ?_ hc
  let f := (intPower h (a + x)).symm.const_mul l.exp
  let g := (intPower h a).symm
  rw [hv, mul_neg, ← sub_eq_add_neg, ← ht, ← ht, ← intervalIntegral.integral_const_mul,
    ← intervalIntegral.integral_const_mul, ← intervalIntegral.integral_const_mul,
    ← intervalIntegral.integral_sub f g,
    ← intervalIntegral.integral_sub (f.sub g) (g.const_mul l),
    ← intervalIntegral.integral_sub ((f.sub g).sub (g.const_mul l)) ((intLog h a).symm.const_mul x),
    ← intervalIntegral.integral_const_mul, ← Real.norm_eq_abs]
  refine (intervalIntegral.norm_integral_le_integral_norm hp.2.le).trans ?_
  apply intervalIntegral.integral_mono_on hp.2.le
    ((((f.sub g).sub (g.const_mul l)).sub ((intLog h a).symm.const_mul x)).norm)
    (g.const_mul _)
  intro t hu
  have hu0 := hp.1.trans_le hu.1
  have hu' : |log t| ≤ |log p| := by
    rw [abs_of_nonpos (log_nonpos hu0.le hu.2), abs_of_nonpos (log_nonpos hp.1.le hp.2.le)]
    exact neg_le_neg (log_le_log hp.1 hu.1)
  have hz : |l + log t * x| ≤ r * (1 + |log p|) := by
    refine (abs_add_le _ _).trans ?_
    rw [abs_mul, mul_add, mul_one, mul_comm r]
    exact add_le_add hl (mul_le_mul hu' hx (abs_nonneg _) (abs_nonneg _))
  have hi : |exp (l + log t * x) - 1 - (l + log t * x)| ≤ C := by
    refine (abs_exp_sub_one_sub_id_le (hz.trans (hr.trans he))).trans ?_
    rw [← sq_abs, sq]
    exact mul_le_mul (hz.trans hr) hz (abs_nonneg _) hE
  have hid : exp l * t ^ (a + x - 1) - t ^ (a - 1) - l * t ^ (a - 1) -
      x * (t ^ (a - 1) * log t) =
      (exp (l + log t * x) - 1 - (l + log t * x)) * t ^ (a - 1) := by
    rw [show a + x - 1 = x + (a - 1) by ring, rpow_add hu0, exp_add, ← rpow_def_of_pos hu0]
    ring
  rw [hid, norm_mul, Real.norm_eq_abs, Real.norm_of_nonneg (rpow_nonneg hu0.le _)]
  exact mul_le_mul_of_nonneg_right hi (rpow_nonneg hu0.le _)

private theorem rel_exp (hp : 0 < p) (hu : 0 < u) (hd : |log u - log p| ≤ E)
    (he : E ≤ 1) : |u - p| ≤ 2 * E * p ∧ |log u - log p - (u - p) / p| ≤ E ^ 2 := by
  have h₁ := (abs_exp_sub_one_le (hd.trans he)).trans (mul_le_mul_of_nonneg_left hd
    (by norm_num : (0 : ℝ) ≤ 2))
  have h₂ := (abs_exp_sub_one_sub_id_le (hd.trans he)).trans
    (by simpa using pow_le_pow_left₀ (abs_nonneg _) hd 2 : (log u - log p) ^ 2 ≤ E ^ 2)
  rw [exp_sub, exp_log hu, exp_log hp, div_sub_one hp.ne', abs_div, abs_of_pos hp] at h₁
  rw [exp_sub, exp_log hu, exp_log hp, div_sub_one hp.ne', abs_sub_comm] at h₂
  exact ⟨(div_le_iff₀ hp).mp h₁, h₂⟩

private theorem exponent_bound (ha : |a - 1| ≤ 2) (hl : |l| ≤ r) (hx : |x| ≤ r)
    (hr : r * (1 + |log p|) ≤ E) (he : E ≤ 1) (hd : |log u - log p| ≤ E) :
    |l + log u * (a + x - 1) - log p * (a - 1)| ≤ 4 * E := by
  have hn := (abs_nonneg l).trans hl
  have hx' : |x| ≤ E := hx.trans ((le_mul_of_one_le_right hn
    (le_add_of_nonneg_right (abs_nonneg _))).trans hr)
  have h₁ : |l + x * log p| ≤ E := by
    refine (abs_add_le _ _).trans (le_trans ?_ hr)
    rw [abs_mul, mul_add, mul_one]
    exact add_le_add hl (mul_le_mul_of_nonneg_right hx (abs_nonneg _))
  have h₂ : |a + x - 1| ≤ 3 := by
    rw [show a + x - 1 = a - 1 + x by ring]
    exact (abs_add_le _ _).trans (by linarith)
  rw [show l + log u * (a + x - 1) - log p * (a - 1) =
    l + x * log p + (a + x - 1) * (log u - log p) by ring]
  refine (abs_add_le _ _).trans ?_
  rw [abs_mul]
  exact (add_le_add h₁ (mul_le_mul h₂ hd (abs_nonneg _) (by norm_num))).trans_eq (by ring)

private theorem moving_tail (hp : 0 < p) (hu : 0 < u) (ha : |a - 1| ≤ 2)
    (hl : |l| ≤ r) (hx : |x| ≤ r) (hr : r * (1 + |log p|) ≤ E)
    (he : E ≤ 1 / 100) (hd : |log u - log p| ≤ E) :
    |exp l * tail (a + x) u - exp l * tail (a + x) p + p ^ (a - 1) * (u - p)| ≤
      8 * E * p ^ (a - 1) * |u - p| := by
  let F (z : ℝ) := exp l * tail (a + x) z + p ^ (a - 1) * z
  let G (z : ℝ) := exp l * -(z ^ (a + x - 1)) + p ^ (a - 1)
  have hz (z : ℝ) (h : z ∈ uIcc p u) : 0 < z := (lt_min hp hu).trans_le h.1
  have hf (z : ℝ) (h : z ∈ uIcc p u) : HasDerivWithinAt F (G z) (uIcc p u) z := by
    simpa [F, G, Pi.add_def] using (((tail_deriv (a + x) (hz z h)).const_mul (exp l)).add
      ((hasDerivAt_id' z).const_mul (p ^ (a - 1)))).hasDerivWithinAt (s := uIcc p u)
  have hg (z : ℝ) (h : z ∈ uIcc p u) : ‖G z‖ ≤ 8 * E * p ^ (a - 1) := by
    have h0 := hz z h
    have hlog : |log z - log p| ≤ E := by
      rw [abs_le] at hd ⊢
      rcases mem_uIcc.mp h with h|h
      · constructor <;> linarith [log_le_log hp h.1, log_le_log h0 h.2]
      · constructor <;> linarith [log_le_log hu h.1, log_le_log h0 h.2]
    let w := l + log z * (a + x - 1) - log p * (a - 1)
    have hw : |w| ≤ 4 * E := exponent_bound ha hl hx hr (by linarith) hlog
    have hid : G z = -(exp w - 1) * p ^ (a - 1) := by
      unfold G w
      rw [rpow_def_of_pos hp, rpow_def_of_pos h0, exp_sub, exp_add]
      field_simp
      ring
    rw [hid, norm_mul, norm_neg, Real.norm_eq_abs, Real.norm_of_nonneg (by positivity)]
    exact mul_le_mul_of_nonneg_right ((abs_exp_sub_one_le (hw.trans (by linarith))).trans
      (by linarith)) (by positivity)
  have H := Convex.norm_image_sub_le_of_norm_hasDerivWithin_le hf hg
    (convex_uIcc p u) left_mem_uIcc right_mem_uIcc
  rw [Real.norm_eq_abs, Real.norm_eq_abs, show F u - F p = exp l * tail (a + x) u -
    exp l * tail (a + x) p + p ^ (a - 1) * (u - p) by unfold F; ring] at H
  exact H

def linearSlope (a p x d : ℝ) := d * (a - 1) * p ^ (a - 2) + x * p ^ (a - 1) * log p

private theorem slope_error {d : ℝ} (hp : 0 < p) (hu : 0 < u) (ha : |a - 1| ≤ 2)
    (hx : |x| ≤ r) (hr : r * (1 + |log p|) ≤ E)
    (he : E ≤ 1 / 100) (hd : |log u - log p| ≤ E)
    (hi : |u - p - d| ≤ 17 * E ^ 2 * p) :
    |u ^ (a + x - 1) - p ^ (a - 1)| ≤ 8 * E * p ^ (a - 1) ∧
    |u ^ (a + x - 1) - p ^ (a - 1) - linearSlope a p x d| ≤ 53 * E ^ 2 * p ^ (a - 1) := by
  let w := (0 : ℝ) + log u * (a + x - 1) - log p * (a - 1)
  have hn := (abs_nonneg _).trans hx
  have hw : |w| ≤ 4 * E := exponent_bound ha (by simpa using hn : |(0 : ℝ)| ≤ r)
    hx hr (by linarith) hd
  have hw' : |w| ≤ 1 := by linarith
  have hId : u ^ (a + x - 1) - p ^ (a - 1) = (exp w - 1) * p ^ (a - 1) := by
    unfold w
    rw [zero_add, exp_sub, ← rpow_def_of_pos hp, ← rpow_def_of_pos hu, sub_mul,
      div_mul_cancel₀ _ (rpow_pos_of_pos hp _).ne', one_mul]
  rw [hId, abs_mul, abs_of_pos (rpow_pos_of_pos hp _)]
  refine ⟨mul_le_mul_of_nonneg_right ((abs_exp_sub_one_le hw').trans (by linarith))
    (by positivity), ?_⟩
  have hlog : |log u - log p - d / p| ≤ 18 * E ^ 2 := by
    have h₁ := (rel_exp hp hu hd (by linarith)).2
    have h₂ : |(u - p - d) / p| ≤ 17 * E ^ 2 := by
      rwa [abs_div, abs_of_pos hp, div_le_iff₀ hp]
    rw [sub_div, abs_le] at h₂
    rw [abs_le] at h₁ ⊢
    constructor <;> linarith only [h₁, h₂]
  have hx' := hx.trans ((le_mul_of_one_le_right hn
    (le_add_of_nonneg_right (abs_nonneg _))).trans hr)
  have hlin : |w - ((a - 1) * (d / p) + x * log p)| ≤ 37 * E ^ 2 := by
    rw [show w - ((a - 1) * (d / p) + x * log p) =
      (a - 1) * (log u - log p - d / p) + x * (log u - log p) by unfold w; ring]
    refine (abs_add_le _ _).trans ?_
    rw [abs_mul, abs_mul]
    exact (add_le_add (mul_le_mul ha hlog (abs_nonneg _) (by norm_num))
      (mul_le_mul hx' hd (abs_nonneg _) ((abs_nonneg _).trans hx'))).trans_eq (by ring)
  have hsq : |exp w - 1 - w| ≤ 16 * E ^ 2 :=
    (abs_exp_sub_one_sub_id_le hw').trans (by
      have := pow_le_pow_left₀ (abs_nonneg _) hw 2
      rw [sq_abs] at this
      linarith)
  have hL : linearSlope a p x d = ((a - 1) * (d / p) + x * log p) * p ^ (a - 1) := by
    rw [linearSlope, show a - 2 = a - 1 - 1 by ring, rpow_sub_one hp.ne']
    ring
  rw [hL, ← sub_mul, abs_mul, abs_of_pos (rpow_pos_of_pos hp _)]
  apply mul_le_mul_of_nonneg_right _ (by positivity)
  rw [abs_le] at hlin hsq ⊢
  constructor <;> linarith only [hlin, hsq]

private theorem log_ratio {D T : ℝ} (hD : 0 < D) (hT : 0 < T)
    (he : E ≤ 1 / 100) (hd : |T - D| ≤ 8 * E * D) :
    |log T - log D - (T - D) / D| ≤ 128 * E ^ 2 := by
  have h₁ := log_le_sub_one_of_pos (div_pos hT hD)
  have h₂ := log_le_sub_one_of_pos (div_pos hD hT)
  rw [log_div hT.ne' hD.ne', div_sub_one hD.ne'] at h₁
  rw [log_div hD.ne' hT.ne', div_sub_one hT.ne'] at h₂
  have h₃ := pow_le_pow_left₀ (abs_nonneg _) hd 2
  rw [sq_abs] at h₃
  have hhalf : D ≤ 2 * T := by
    rw [abs_le] at hd
    nlinarith
  have h₄ : (D - T) / T + (T - D) / D ≤ 128 * E ^ 2 := by
    field_simp
    nlinarith only [h₃, mul_le_mul_of_nonneg_left hhalf (show 0 ≤ E ^ 2 * D by positivity)]
  rw [abs_le]
  constructor <;> linarith only [h₁,h₂,h₄,sq_nonneg E]

variable {q : Chart} {h : ScoreSpace}

private theorem inverse_error (hp : p ∈ Ioo (0 : ℝ) 1) (hu : u ∈ Ioo (0 : ℝ) 1)
    (ha : |a - 1| ≤ 2) (hb : |b - 1| ≤ 2)
    (ht : trial a b (h 0) (h 1) (h 2) (h 3) u = quantile a b p)
    (hl : |log u - log p| ≤ E) (hr : |log (1 - u) - log (1 - p)| ≤ E)
    (hL : ‖h‖ * (1 + |log p|) ≤ E) (hR : ‖h‖ * (1 + |log (1 - p)|) ≤ E)
    (he : E ≤ 1 / 100)
    (hc : ‖h‖ * drift a b p ≤ E * min p (1 - p) * slopeQ a b p) :
    |u - p - speed a b p h * displacement a b p| ≤ 17 * E ^ 2 * min p (1 - p) := by
  have hp' : 1 - p ∈ Ioo (0 : ℝ) 1 := ⟨sub_pos.mpr hp.2, sub_lt_self _ hp.1⟩
  have hu' := sub_pos.mpr hu.2
  have hn := (abs_nonneg _).trans hl
  have hD := slopeQ_pos a b hp
  have hi : E ≤ 1 := by linarith
  have hh (i : Fin 4) : |h i| ≤ ‖h‖ := PiLp.norm_apply_le h i
  have h₁ := fixed_tail_error hp a (hh 1) (hh 2) hL hi
  have h₂ := fixed_tail_error hp' b (hh 1) (hh 3) hR hi
  have h₃ := moving_tail hp.1 hu.1 ha (hh 1) (hh 2) hL he hl
  have h₄ := moving_tail hp'.1 hu' hb (hh 1) (hh 3) hR he hr
  have hm : |u - p| ≤ 2 * E * min p (1 - p) := by
    have ht' := (rel_exp hp'.1 hu' hr hi).1
    rw [show 1 - u - (1 - p) = -(u - p) by ring, abs_neg] at ht'
    rcases le_total p (1 - p) with H|H
    · rw [min_eq_left H]; exact (rel_exp hp.1 hu.1 hl hi).1
    rw [min_eq_right H]; exact ht'
  rw [show 1 - u - (1 - p) = -(u - p) by ring, abs_neg] at h₄
  have hc' := mul_le_mul_of_nonneg_left hc hn
  have hm' := mul_le_mul_of_nonneg_left hm (show 0 ≤ 8 * E * slopeQ a b p by positivity)
  have hw : |(u - p) * slopeQ a b p + speed a b p h| ≤
      17 * E ^ 2 * min p (1 - p) * slopeQ a b p := by
    unfold drift at hc'
    unfold trial quantile at ht
    unfold speed quantile
    unfold slopeQ at hc' hm' ⊢
    rw [abs_le] at h₁ h₂ h₃ h₄ ⊢
    constructor <;> linarith only [ht, h₁, h₂, h₃, h₄, hc', hm', mul_nonneg hn (norm_nonneg h)]
  rw [displacement, mul_neg, sub_neg_eq_add, ← div_eq_mul_inv]
  change |u - p + speed a b p h / slopeQ a b p| ≤ _
  rwa [add_div' _ _ _ hD.ne', abs_div, abs_of_pos hD, div_le_iff₀ hD]

private theorem log_at_formula (hs : 0 < q.1.2) (hu : u ∈ Ioo (0 : ℝ) 1)
    (he : physical (move q h) u = physical q p) :
    logAt q p h = -(log q.1.2 + h 1) -
      log (slopeQ (q.2.1 + h 2) (q.2.2 + h 3) u) := by
  have hscale : 0 < (move q h).1.2 := mul_pos hs (exp_pos _)
  erw [logAt, ← he, density_formula hscale hu, FKMLGlobal.weight, log_inv,
    log_mul hscale.ne' (slopeQ_pos (move q h).2.1 (move q h).2.2 hu).ne']
  simp only [move, log_mul hs.ne' (exp_pos _).ne', log_exp, slopeQ]
  ring

/-- The inverse displacement and the forward quantile bound suffice
to control the likelihood after subtracting its exact score. -/
theorem residual_bound (hs : 0 < q.1.2) (hp : p ∈ Ioo (0 : ℝ) 1)
    (ha : |q.2.1 - 1| ≤ 2) (hb : |q.2.2 - 1| ≤ 2)
    (hi : inverseAt q h p E)
    (hL : ‖h‖ * (1 + |log p|) ≤ E) (hR : ‖h‖ * (1 + |log (1 - p)|) ≤ E)
    (he : E ≤ 1 / 100)
    (hc : ‖h‖ * drift q.2.1 q.2.2 p ≤ E * min p (1 - p) * slopeQ q.2.1 q.2.2 p) :
    |residual q h p| ≤ 181 * E ^ 2 := by
  obtain ⟨u, hu, heq, hl, hr⟩ := hi
  have ht : trial q.2.1 q.2.2 (h 0) (h 1) (h 2) (h 3) u = quantile q.2.1 q.2.2 p := by
    apply mul_left_cancel₀ hs.ne'
    simp only [physical, move] at heq
    unfold trial quantile
    linarith only [heq]
  let d := speed q.2.1 q.2.2 p h * displacement q.2.1 q.2.2 p
  have hinv := inverse_error hp hu ha hb ht hl hr hL hR he hc
  have hleft := slope_error (d := d) hp.1 hu.1 ha (PiLp.norm_apply_le h 2) hL he hl
    (hinv.trans (mul_le_mul_of_nonneg_left (min_le_left _ _) (by positivity)))
  have hd : |1 - u - (1 - p) - -d| ≤ 17 * E ^ 2 * (1 - p) := by
    rw [show 1 - u - (1 - p) - -d = -(u - p - d) by ring, abs_neg]
    exact hinv.trans (mul_le_mul_of_nonneg_left (min_le_right _ _) (by positivity))
  have hright := slope_error (sub_pos.mpr hp.2) (sub_pos.mpr hu.2) hb
    (PiLp.norm_apply_le h 3) hR he hr hd
  let D := slopeQ q.2.1 q.2.2 p
  let T := slopeQ (q.2.1 + h 2) (q.2.2 + h 3) u
  let V := slopeSpeed q.2.1 q.2.2 p h d
  have hD : 0 < D := slopeQ_pos _ _ hp
  have hT : 0 < T := slopeQ_pos _ _ hu
  obtain ⟨hl₁, hl₂⟩ := hleft
  obtain ⟨hr₁, hr₂⟩ := hright
  rw [abs_le] at hl₁ hl₂ hr₁ hr₂
  have htd : |T - D| ≤ 8 * E * D := by
    unfold T D slopeQ
    rw [abs_le]
    constructor <;> linarith only [hl₁, hr₁]
  have hv : |(T - D) / D - V / D| ≤ 53 * E ^ 2 := by
    rw [← sub_div, abs_div, abs_of_pos hD, div_le_iff₀ hD, abs_le]
    unfold V slopeSpeed T D slopeQ
    unfold linearSlope at hl₂ hr₂
    constructor <;> linarith only [hl₂, hr₂]
  have H := log_ratio hD hT he htd
  have hz := log_at_formula (h := 0) (p := p) hs hp (by simp)
  simp only [PiLp.zero_apply, add_zero] at hz
  rw [residual, log_at_formula hs hu heq, hz, ← score_formula]
  change |-(log q.1.2 + h 1) - log T - (-log q.1.2 - log D) - (-h 1 - V / D)| ≤ _
  rw [abs_le] at H hv ⊢
  constructor <;> linarith only [H, hv]

end Asymptotics.FKMLRegular
