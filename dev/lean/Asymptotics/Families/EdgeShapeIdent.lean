module

public import Asymptotics.Families.EdgeShapeKernel

set_option linter.style.header false

/-! # Identifiability in the compact reciprocal-shape chart

The support determines the hard face and the join. Comparison at the
right endpoint cancels the normalizing constants, leaving a rescaled
kernel identity. Two evaluations identify power losses. Two derivatives
do the same for Student losses including the Gaussian limit.

## Deviations

The reference has finite shape, join zero and unit broad width. The
power closure also contains the bounded uniform kernel, ruled out here
by the unbounded right support of the reference.
-/

public section

open Set Filter Topology MeasureTheory Real
namespace Asymptotics.ThinEdge

variable {L φ k : ℝ → ℝ} {K : ℝ → ℝ → ℝ} {d a b t c m : ℝ}

private theorem shape_witness {f g : ℝ → ℝ} (h : f =ᵐ[volume] g)
    (s t : ℝ) (hst : s < t) : ∃ x ∈ Ioo s t, f x = g x :=
  Measure.exists_mem_of_measure_ne_zero_of_ae (show volume (Ioo s t) ≠ 0 by
    rw [Real.volume_Ioo]; exact (ENNReal.ofReal_pos.mpr (sub_pos.mpr hst)).ne')
    (ae_restrict_of_ae h)

private theorem shape_profile (h : RadialLoss L φ c) (hz : ValidShape m (d, a, b, t))
    (hk : ∀ x, K t x = exp (-k x)) (h0 : k 0 = 0) (hcont : Continuous k)
    (he : (fun x ↦ shapeDensity K x (d, a, b, t)) =ᵐ[volume]
      (fun x ↦ if 0 < x then halfDensity L c x else 0)) :
    d = 0 ∧ a = 0 ∧ 0 < b ∧ ∀ x ≥ 0, k (x / b) = φ x := by
  have hp (x : ℝ) : 0 < halfDensity L c x := mul_pos h.peak (exp_pos _)
  have hn : shapePeak K t / (a + b) ≠ 0 := by
    obtain ⟨x, hx, hh⟩ := shape_witness he 0 1 one_pos
    intro hzero
    simp [shapeDensity, hzero, hx.1, (hp x).ne] at hh
  have ha : a = 0 := by
    obtain ⟨x, hx, hh⟩ := shape_witness he (min d 0 - 1) (min d 0) (by linarith)
    obtain ⟨hxd, hx0⟩ := lt_min_iff.mp hx.2
    by_contra hne
    simp only [shapeDensity, hne, hxd.not_gt, hx0.not_gt, false_and, and_false, or_self,
      ite_false, hk] at hh
    exact mul_ne_zero hn (exp_pos _).ne' hh
  subst a
  have hb : 0 < b := by simpa using hz.2.2.1
  have hd : d = 0 := by
    rcases lt_trichotomy d 0 with hd|hd|hd
    · obtain ⟨x, hx, hh⟩ := shape_witness he d 0 hd
      simp only [shapeDensity, hx.1.not_gt, hx.2.not_gt, hb.ne', false_and, and_false,
        or_self, ite_false, hk] at hh
      exact (mul_ne_zero hn (exp_pos _).ne' hh).elim
    · exact hd
    obtain ⟨x, hx, hh⟩ := shape_witness he 0 d hd
    simp [shapeDensity, hx.1, hx.2, (hp x).ne] at hh
  subst d
  have hae : (fun x ↦ shapePeak K t / b * exp (-k (x / b))) =ᵐ[volume.restrict (Ici 0)]
      fun x ↦ c * exp (-φ x) := by
    apply (ae_restrict_iff' measurableSet_Ici).mpr
    filter_upwards [he, volume.ae_ne (0 : ℝ)] with x hx hx0 hxi
    have hx' : 0 < x := lt_of_le_of_ne hxi hx0.symm
    simpa [shapeDensity, hx', hx'.not_gt, hb.ne', hk, max_eq_left hx'.le, h.density] using hx
  have hleft : Continuous (fun x ↦ shapePeak K t / b * exp (-k (x / b))) := by fun_prop
  have hright : Continuous (fun x ↦ c * exp (-φ x)) := by have := h.cont; fun_prop
  have heq := Measure.eqOn_of_ae_eq hae hleft.continuousOn hright.continuousOn
    (by rw [interior_Ici, closure_Ioi])
  have hs : shapePeak K t / b = c := by
    simpa [h0, h.zero] using heq (mem_Ici.mpr (le_refl 0))
  refine ⟨rfl, rfl, hb, fun x hx ↦ ?_⟩
  have hval := heq (mem_Ici.mpr hx)
  rw [hs] at hval
  exact neg_injective (exp_injective (mul_left_cancel₀ h.peak.ne' hval))

theorem power_shape_ident {v : ℝ} (hv : 1 ≤ v) {z : ShapeTrial} (hz : ValidShape 1 z)
    (he : (fun x ↦ shapeDensity powerK x z) =ᵐ[volume]
      (fun x ↦ if 0 < x then halfDensity (power (powerScale v) v) (powerScale v) x else 0)) :
    z = (0, 0, 1, v⁻¹) := by
  obtain ⟨d, a, b, t⟩ := z
  have hv' := zero_lt_one.trans_le hv
  have ht : 0 < t := by
    refine lt_of_le_of_ne hz.2.2.2.1 ?_
    intro ht
    subst t
    obtain ⟨x, hx, hh⟩ := shape_witness he (max (d + b) 0) (max (d + b) 0 + 1) (lt_add_one _)
    obtain ⟨hxb, hx0⟩ := max_lt_iff.mp hx.1
    have hb : 0 ≤ b := hz.2.1
    have ha : 0 ≤ a := hz.1
    have hxd : d < x := by linarith
    have hp : 0 < halfDensity (power (powerScale v) v) (powerScale v) x :=
      mul_pos (powerScale_pos hv') (exp_pos _)
    rcases hb.eq_or_lt with hb|hb
    · subst b
      simp [shapeDensity, hx0, hxd, hp.ne] at hh
    have hgt : 1 < max (x - d) 0 / b + max (d - x) 0 / a := by
      apply lt_add_of_lt_of_nonneg _ (div_nonneg (le_max_right _ _) ha)
      exact (lt_div_iff₀ hb).mpr (lt_of_lt_of_le (by linarith) (le_max_left _ _))
    simp [shapeDensity, powerK, hgt.not_ge, hx0, hp.ne] at hh
  have hu := inv_pos.mpr ht
  obtain ⟨rfl, rfl, hb, hk⟩ := shape_profile (power_radial hv') hz
    (K := powerK) (k := powPhi t⁻¹) (fun x ↦ by simp [powerK, ht.ne'])
    (power_kernel_zero hu) (continuous_rpow_const hu.le) he
  have h1 : (1 / b) ^ t⁻¹ = (1 : ℝ) ^ t⁻¹ := by
    simpa [powPhi] using hk 1 zero_le_one
  have heq := (rpow_left_inj (by positivity) zero_le_one hu.ne').mp h1
  have hb1 : b = 1 := by simpa using heq
  subst b
  have h2 : (2 : ℝ) ^ t⁻¹ = (2 : ℝ) ^ v := by simpa [powPhi] using hk 2 zero_le_two
  have htv := (rpow_right_inj two_pos (by norm_num)).mp h2
  rw [← htv, inv_inv]

private noncomputable def studentCurve (t x : ℝ) :=
  if t = 0 then x^2 / 2 else stuPhi t⁻¹ x

private theorem studentCurve_deriv (ht : 0 ≤ t) {x : ℝ} (hx : 0 < x) :
    HasDerivAt (studentCurve t) ((1 + t) * x / (1 + t * x^2)) x := by
  rcases ht.eq_or_lt with ht|ht
  · subst t
    convert ((hasDerivAt_id' x).pow 2).div_const 2 using 1
    · ext y
      simp [studentCurve]
    · ring
  rw [show studentCurve t = stuPhi t⁻¹ by ext y; simp [studentCurve, ht.ne']]
  apply (student_smooth.deriv _ (inv_pos.mpr ht) x hx).congr_deriv
  unfold stuGrad
  field_simp

private theorem student_eval {v : ℝ} (hv : 0 < v) (ht : 0 ≤ t) (hb : 0 < b)
    (he : ∀ x ≥ 0, studentCurve t (x / b) = stuPhi v x) {x : ℝ} (hx : 0 < x) :
    (1 + t) * (v + x^2) = (v + 1) * (b^2 + t * x^2) := by
  have hd : HasDerivAt (fun y ↦ studentCurve t (y / b))
      ((1 + t) * x / (b^2 + t * x^2)) x := by
    apply ((studentCurve_deriv ht (div_pos hx hb)).comp x
      ((hasDerivAt_id' x).div_const b)).congr_deriv
    field_simp
  have heq : (fun y ↦ studentCurve t (y / b)) =ᶠ[𝓝 x] stuPhi v := by
    filter_upwards [Ioi_mem_nhds hx] with y hy
    exact he y (mem_Ioi.mp hy).le
  have hs := hd.unique ((student_smooth.deriv v hv x hx).congr_of_eventuallyEq heq)
  unfold stuGrad at hs
  field_simp at hs
  exact hs.trans (mul_comm _ _)

theorem student_shape_ident {v : ℝ} (hv : 2 ≤ v) {z : ShapeTrial} (hz : ValidShape 2 z)
    (he : (fun x ↦ shapeDensity studentK x z) =ᵐ[volume]
      (fun x ↦ if 0 < x then halfDensity (student (studentScale v) v) (studentScale v) x
        else 0)) :
    z = (0, 0, 1, v⁻¹) := by
  obtain ⟨d, a, b, t⟩ := z
  have hv' := two_pos.trans_le hv
  have ht : 0 ≤ t := hz.2.2.2.1
  have hc : Continuous (studentCurve t) := by
    unfold studentCurve
    rcases ht.eq_or_lt with ht|ht
    · subst t
      simp only [ite_true]
      fun_prop
    simp only [ite_eq_right ht.ne', stuPhi]
    fun_prop (disch := intros; positivity)
  obtain ⟨rfl, rfl, hb, hk⟩ := shape_profile (student_radial hv') hz
    (K := studentK) (k := studentCurve t)
    (fun x ↦ by unfold studentK studentCurve; split <;> rfl)
    (by simp [studentCurve, stuPhi]) hc he
  have h1 := student_eval hv' ht hb hk one_pos
  have h2 := student_eval hv' ht hb hk two_pos
  have htv : t * v = 1 := by linarith only [h1, h2]
  have hb' : (v + 1) * b^2 = (v + 1) * 1 := by linarith only [h1]
  have hb2 : b^2 = 1 := mul_left_cancel₀ (by positivity) hb'
  have hb1 : b = 1 := by nlinarith
  have ht' : t = v⁻¹ := by rw [← one_div, eq_div_iff hv'.ne', htv]
  rw [hb1, ht']

end Asymptotics.ThinEdge
