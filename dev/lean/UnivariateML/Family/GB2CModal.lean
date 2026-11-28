module

public import UnivariateML.Family.GBTGB2
public import Mathlib.Analysis.Convex.Quasiconvex

import Mathlib.Tactic

set_option linter.style.header false

/-! # GB2 potential in the modal chart

## Deviations

The derivative formula identifies the potential to which the joint
curvature and large-power estimates apply. The concentration result treats
constant samples. Classification of normalized limits on nonconstant samples
and their height comparison require further estimates.
-/

@[expose] public section

open Real Filter Set MeasureTheory
open scoped Topology

namespace UnivariateML.GB2CModal

private theorem logDensity_hasDeriv (v a p q y : ℝ) :
    HasDerivAt (GBTGB2.logDensity v a p q)
      (a * (p - (p + q) * sigmoid (a * (y - v)))) y := by
  let u (t : ℝ) := sigmoid (a * (t - v))
  have hu : HasDerivAt u (u y * (1 - u y) * a) y :=
    (hasDerivAt_sigmoid _).comp y (((hasDerivAt_id y).sub_const v).const_mul a)
      |>.congr_deriv (by change u y * (1 - u y) * (a * 1) = _; rw [mul_one])
  have h₁ : 0 < u y := sigmoid_pos _
  have h₂ : 0 < 1 - u y := sub_pos.mpr (sigmoid_lt_one _)
  have he := (((hu.log h₁.ne').const_mul p).const_add
    (log a - Beta.logBeta (p, q))).add
    (((hu.const_sub 1).log h₂.ne').const_mul q)
  convert he using 1
  · rfl
  · change a * (p - (p + q) * u y) =
      p * (u y * (1 - u y) * a / u y) + q * (-(u y * (1 - u y) * a) / (1 - u y))
    field_simp [h₁.ne', h₂.ne']
    ring

private theorem modal_sigmoid (v : ℝ) {a p q : ℝ} (ha : 0 < a) (hp : 0 < p)
    (hq : 0 < q) (d : ℝ) :
    let m := v + log (p / q) / a
    sigmoid (a * (m + d - v)) = p * exp (a * d) / (q + p * exp (a * d)) := by
  intro m
  have hx : a * (m + d - v) = log (p / q) + a * d := by
    dsimp [m]
    field_simp
    ring
  rw [hx, sigmoid_def, neg_add, exp_add, exp_neg, exp_log (div_pos hp hq),
    exp_neg, inv_div]
  have he := exp_pos (a * d)
  have hden : 0 < 1 + (q / p) * (exp (a * d))⁻¹ := by positivity
  field_simp [hp.ne', he.ne', hden.ne', (add_pos hq (mul_pos hp he)).ne']
  ring

/-- The centered log-density loss has the outward slope in the
all-free chart, with tail rates (A=ap) and (D=aq). -/
theorem modal_potential_deriv (v : ℝ) {a p q : ℝ} (ha : 0 < a) (hp : 0 < p)
    (hq : 0 < q) (d : ℝ) :
    let m := v + log (p / q) / a
    let A := a * p
    let D := a * q
    HasDerivAt (fun t ↦ GBTGB2.logDensity v a p q m - GBTGB2.logDensity v a p q (m + t))
      (A * D * (exp (a * d) - 1) / (D + A * exp (a * d))) d := by
  intro m A D
  have hm : HasDerivAt (fun t : ℝ ↦ m + t) 1 d := (hasDerivAt_id d).const_add m
  have ht := ((logDensity_hasDeriv v a p q (m + d)).comp d hm).const_sub
    (GBTGB2.logDensity v a p q m)
  convert ht using 1
  · rfl
  · change A * D * (exp (a * d) - 1) / (D + A * exp (a * d)) =
      -(a * (p - (p + q) * sigmoid (a * (m + d - v))) * 1)
    rw [mul_one, modal_sigmoid v ha hp hq d]
    dsimp [A, D]
    have he := exp_pos (a * d)
    field_simp [(add_pos hq (mul_pos hp he)).ne',
      (add_pos (mul_pos ha hq) (mul_pos (mul_pos ha hp) he)).ne']
    ring

private theorem density_concave (v : ℝ) {a p q : ℝ}
    (ha : 0 < a) (hp : 0 < p) (hq : 0 < q) :
    ConcaveOn ℝ univ (GBTGB2.logDensity v a p q) := by
  apply Antitone.concaveOn_univ_of_deriv
    (fun y ↦ (logDensity_hasDeriv v a p q y).differentiableAt)
  intro x y hxy
  rw [(logDensity_hasDeriv v a p q x).deriv, (logDensity_hasDeriv v a p q y).deriv]
  gcongr

private theorem modal_peak (v : ℝ) {a p q : ℝ}
    (ha : 0 < a) (hp : 0 < p) (hq : 0 < q) (y : ℝ) :
    GBTGB2.logDensity v a p q y ≤ GBTGB2.logDensity v a p q (v + log (p / q) / a) := by
  let m := v + log (p / q) / a
  let f := GBTGB2.logDensity v a p q
  have hsig : sigmoid (a * (m - v)) = p / (p + q) := by
    simpa only [add_zero, mul_zero, exp_zero, mul_one, add_comm p q] using
      modal_sigmoid v ha hp hq 0
  have hd : HasDerivAt f 0 m := by
    have h := logDensity_hasDeriv v a p q m
    rwa [hsig, mul_div_cancel₀ _ (add_pos hp hq).ne', sub_self, mul_zero] at h
  have hc := density_concave v ha hp hq
  change f y ≤ f m
  rcases lt_trichotomy y m with hy | rfl | hy
  · have h := hc.deriv_le_slope (mem_univ y) (mem_univ m) hy hd.differentiableAt
    rw [hd.deriv, slope_def_field] at h
    exact sub_nonneg.mp (by simpa using (le_div_iff₀ (sub_pos.mpr hy)).mp h)
  · exact le_rfl
  · have h := hc.slope_le_deriv (mem_univ m) (mem_univ y) hy hd.differentiableAt
    rw [hd.deriv, slope_def_field] at h
    exact sub_nonpos.mp (by simpa using (div_le_iff₀ (sub_pos.mpr hy)).mp h)

/-- Along any path whose density diverges at a constant log observation,
the log density at every other fixed log point tends to minus infinity.
The parameters may move jointly and either beta shape may be held. -/
theorem constant_path_off_point {ι : Type*} {l : Filter ι} {a p q v : ι → ℝ}
    {y x : ℝ} (hxy : x ≠ y)
    (ha : ∀ᶠ j in l, 0 < a j) (hp : ∀ᶠ j in l, 0 < p j) (hq : ∀ᶠ j in l, 0 < q j)
    (hy : Tendsto (fun j ↦ GBTGB2.logDensity (v j) (a j) (p j) (q j) y) l atTop) :
    Tendsto (fun j ↦ GBTGB2.logDensity (v j) (a j) (p j) (q j) x) l atBot := by
  apply tendsto_atBot.2
  intro c
  let s : Fin 2 → ℝ := ![x, y]
  have hs : ∃ i j, s i ≠ s j := ⟨0, 1, by simpa [s] using hxy⟩
  obtain ⟨B, _, hB⟩ := GBTGB2.log_sample_superlevel (by decide : 0 < 2) s hs c
  have hbig : ∀ᶠ j in l, B < exp (GBTGB2.logDensity (v j) (a j) (p j) (q j) y) :=
    (tendsto_exp_atTop.comp hy).eventually (eventually_gt_atTop B)
  filter_upwards [ha, hp, hq, hy.eventually (eventually_ge_atTop c), hbig]
    with j haj hpj hqj hyj hb
  by_contra! hx
  have hlevel : c ≤ (∑ i, GBTGB2.logDensity (v j) (a j) (p j) (q j) (s i)) / 2 := by
    simp only [Fin.sum_univ_two, s, Matrix.cons_val_zero, Matrix.cons_val_one]
    linarith only [hx, hyj]
  have hpeak := (hB (v j) haj hpj hqj (by simpa using hlevel)).2.1
  exact hb.not_ge ((exp_le_exp.mpr (modal_peak (v j) haj hpj hqj y)).trans hpeak)

/-- Divergence of likelihood on a constant sample forces the log mode
to converge to that observed level. -/
theorem constant_path_mode {ι : Type*} {l : Filter ι} {a p q v : ι → ℝ}
    {y : ℝ} (ha : ∀ᶠ j in l, 0 < a j) (hp : ∀ᶠ j in l, 0 < p j)
    (hq : ∀ᶠ j in l, 0 < q j)
    (hy : Tendsto (fun j ↦ GBTGB2.logDensity (v j) (a j) (p j) (q j) y) l atTop) :
    Tendsto (fun j ↦ v j + log (p j / q j) / a j) l (𝓝 y) := by
  let f (j : ι) := GBTGB2.logDensity (v j) (a j) (p j) (q j)
  let m (j : ι) := v j + log (p j / q j) / a j
  have hbetween {j : ι} {x : ℝ} (haj : 0 < a j) (hpj : 0 < p j) (hqj : 0 < q j)
      (hx : f j x < f j y) : x ∉ uIcc y (m j) := by
    intro h
    have hpre := (density_concave (v j) haj hpj hqj).quasiconcaveOn (f j y)
    have hpeak : f j y ≤ f j (m j) := modal_peak (v j) haj hpj hqj y
    rw [← segment_eq_uIcc] at h
    have hmem := hpre.segment_subset (x := y) (y := m j)
      ⟨mem_univ _, le_rfl⟩ ⟨mem_univ _, hpeak⟩ h
    exact hx.not_ge hmem.2
  apply tendsto_order.2
  constructor
  · intro x hx
    have hoff := constant_path_off_point hx.ne ha hp hq hy
    filter_upwards [ha, hp, hq, hy.eventually (eventually_ge_atTop 1),
      hoff.eventually (eventually_le_atBot 0)] with j haj hpj hqj hyj hxj
    by_contra! hm
    have hq' := hbetween haj hpj hqj (x := x) (by linarith only [hyj, hxj])
    exact hq' (Icc_subset_uIcc' ⟨hm, hx.le⟩)
  · intro x hx
    have hoff := constant_path_off_point hx.ne' ha hp hq hy
    filter_upwards [ha, hp, hq, hy.eventually (eventually_ge_atTop 1),
      hoff.eventually (eventually_le_atBot 0)] with j haj hpj hqj hyj hxj
    by_contra! hm
    have hq' := hbetween haj hpj hqj (x := x) (by linarith only [hyj, hxj])
    exact hq' (Icc_subset_uIcc ⟨hx.le, hm⟩)

private theorem right_tail_bound {f : ℝ → ℝ} {y ε : ℝ}
    (hconc : ConcaveOn ℝ univ f) (hε : 0 < ε) (hgap : f (y + ε) + 1 ≤ f y) :
    (∫ x in Ioi (y + ε), exp (f x)) ≤ ε * exp (f (y + ε)) := by
  let b := y + ε
  let k := -1 / ε
  have hk : k < 0 := div_neg_of_neg_of_pos (by norm_num) hε
  let g (x : ℝ) := exp (f b - k * b) * exp (k * x)
  have hI : IntegrableOn g (Ioi b) :=
    (integrableOn_exp_mul_Ioi hk b).const_mul _
  have hbound (x : ℝ) (hx : x ∈ Ioi b) : exp (f x) ≤ g x := by
    have hsec := hconc.slope_anti_adjacent (mem_univ y) (mem_univ x)
      (show y < b by dsimp [b]; linarith) hx
    have hb : b - y = ε := by dsimp [b]; ring
    rw [hb] at hsec
    have hsec' : (f x - f b) / (x - b) ≤ k :=
      hsec.trans ((div_le_div_iff_of_pos_right hε).mpr (by change f b - f y ≤ -1; linarith))
    have hl := (div_le_iff₀ (sub_pos.mpr hx)).mp hsec'
    dsimp [g]
    rw [← exp_add]
    exact exp_le_exp.mpr (by linarith only [hl, mul_sub k x b])
  calc
    (∫ x in Ioi b, exp (f x)) ≤ ∫ x in Ioi b, g x :=
      integral_mono_of_nonneg (ae_of_all _ fun x ↦ (exp_pos (f x)).le) hI
        ((ae_restrict_mem measurableSet_Ioi).mono hbound)
    _ = ε * exp (f b) := by
      simp only [g, integral_const_mul, integral_exp_mul_Ioi hk]
      rw [show exp (f b - k * b) * (-exp (k * b) / k) =
        -(exp (f b - k * b) * exp (k * b)) / k by ring,
        ← exp_add, sub_add_cancel]
      dsimp [k]
      field_simp

private theorem right_tail_tendsto {ι : Type*} {l : Filter ι} {f : ι → ℝ → ℝ}
    {y ε : ℝ} (hε : 0 < ε) (hconc : ∀ᶠ j in l, ConcaveOn ℝ univ (f j))
    (hy : Tendsto (fun j ↦ f j y) l atTop)
    (hoff : Tendsto (fun j ↦ f j (y + ε)) l atBot) :
    Tendsto (fun j ↦ ∫ x in Ioi (y + ε), exp (f j x)) l (𝓝 0) := by
  have ht := (tendsto_exp_atBot.comp hoff).const_mul ε
  simp only [mul_zero] at ht
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
  · exact .of_forall fun j ↦ integral_nonneg fun x ↦ (exp_pos (f j x)).le
  · filter_upwards [hconc, hy.eventually (eventually_ge_atTop 1),
      hoff.eventually (eventually_le_atBot 0)] with j hj h1 h0
    exact right_tail_bound hj hε (by linarith)

private theorem concave_reflect {f : ℝ → ℝ} (h : ConcaveOn ℝ univ f) :
    ConcaveOn ℝ univ (fun x ↦ f (-x)) := by
  have h' := h.comp_affineMap (-(AffineMap.id ℝ ℝ))
  simpa only [preimage_univ, Function.comp_def, FunLike.coe_neg, Pi.neg_apply,
    AffineMap.id_apply] using h'

/-- Any GB2 sequence with diverging density at a common observation
has vanishing integrated mass outside each neighborhood of that log
observation. This applies with either shape fixed or with all shapes free. -/
theorem constant_path_concentration {ι : Type*} {l : Filter ι} {a p q v : ι → ℝ}
    {y ε : ℝ} (hε : 0 < ε)
    (ha : ∀ᶠ j in l, 0 < a j) (hp : ∀ᶠ j in l, 0 < p j) (hq : ∀ᶠ j in l, 0 < q j)
    (hy : Tendsto (fun j ↦ GBTGB2.logDensity (v j) (a j) (p j) (q j) y) l atTop) :
    Tendsto (fun j ↦ ∫ x in Iic (y - ε),
      exp (GBTGB2.logDensity (v j) (a j) (p j) (q j) x)) l (𝓝 0) ∧
    Tendsto (fun j ↦ ∫ x in Ioi (y + ε),
      exp (GBTGB2.logDensity (v j) (a j) (p j) (q j) x)) l (𝓝 0) := by
  let f (j : ι) := GBTGB2.logDensity (v j) (a j) (p j) (q j)
  have hconc : ∀ᶠ j in l, ConcaveOn ℝ univ (f j) := by
    filter_upwards [ha, hp, hq] with j haj hpj hqj
    exact density_concave (v j) haj hpj hqj
  have hleft : y - ε ≠ y := by linarith
  have hright : y + ε ≠ y := by linarith
  have hl := constant_path_off_point hleft ha hp hq hy
  have hr := constant_path_off_point hright ha hp hq hy
  refine ⟨?_, right_tail_tendsto (f := f) hε hconc hy hr⟩
  have hy' : Tendsto (fun j ↦ f j (- -y)) l atTop := by simpa only [neg_neg] using hy
  have he : -(-y + ε) = y - ε := by ring
  have hl' : Tendsto (fun j ↦ f j (-(-y + ε))) l atBot := by
    simpa only [he] using hl
  have ht := right_tail_tendsto (f := fun j x ↦ f j (-x)) hε
    (hconc.mono fun _ h ↦ concave_reflect h) hy' hl'
  apply ht.congr
  intro j
  simpa only [he, f] using integral_comp_neg_Ioi (-y + ε) (fun x ↦ exp (f j x))

/-- With any positive beta shapes fixed, holding log scale at the
common observed level and increasing power makes the total log
likelihood diverge. This path is feasible under all three hold masks. -/
theorem constant_sample_unbounded {n : ℕ} (hn : 0 < n) (y p q : ℝ) :
    Tendsto (fun a : ℝ ↦ ∑ _i : Fin n, GBTGB2.logDensity y a p q y) atTop atTop := by
  let C := -Beta.logBeta (p, q) + p * log (sigmoid 0) + q * log (1 - sigmoid 0)
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have h := (tendsto_atTop_add_const_right _ C tendsto_log_atTop).const_mul_atTop hn'
  apply h.congr
  intro a
  simp only [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul,
    GBTGB2.logDensity, sub_self, mul_zero, C]
  ring

end UnivariateML.GB2CModal
end
