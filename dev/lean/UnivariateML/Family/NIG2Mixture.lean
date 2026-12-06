module

public import UnivariateML.Generic.NIGBessel
public import Mathlib.MeasureTheory.Integral.Prod
public import Mathlib.MeasureTheory.Integral.Bochner.ContinuousLinearMap
public import UnivariateML.Family.NIGFaces
public import UnivariateML.Family.NIGNormal
public import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals

import Mathlib.Tactic

set_option linter.style.header false

/-! Positive-half-line integrals used for the Gaussian variance mixture. -/

@[expose] public section

namespace UnivariateML.NIG2Mixture

open Real Set MeasureTheory Filter
open scoped ENNReal

noncomputable section

private theorem roots {A B u : ℝ} (hA : 0 < A) (hB : 0 < B) (hu : 0 < u) :
    let z := 2*√(A*B)
    let d := √(u*(u+2*z))
    let l := (u+z-d)/(2*A)
    let r := (u+z+d)/(2*A)
    0 < l ∧ l < r ∧ l*r = B/A ∧
      ∀ w > 0, A*w+B/w-z < u ↔ w ∈ Ioo l r := by
  dsimp only
  let z := 2*√(A*B)
  let d := √(u*(u+2*z))
  let l := (u+z-d)/(2*A)
  let r := (u+z+d)/(2*A)
  change 0 < l ∧ l < r ∧ l*r = B/A ∧ _
  have hz : 0 < z := by dsimp [z]; positivity
  have hd : 0 < d := by dsimp [d]; positivity
  have hz2 : z^2 = 4*A*B := by
    dsimp [z]
    rw [mul_pow, sq_sqrt (by positivity)]
    ring
  have hd2 : d^2 = u*(u+2*z) := sq_sqrt (by positivity)
  have hs : l+r = (u+z)/A := by dsimp [l,r]; ring
  have hp : l*r = B/A := by
    dsimp [l,r]
    field_simp [hA.ne']
    nlinarith only [hz2, hd2]
  have hlt : l < r := by
    dsimp [l,r]
    exact (div_lt_div_iff_of_pos_right (by positivity)).2 (by linarith)
  have hr : 0 < r := by dsimp [r]; positivity
  refine ⟨(mul_pos_iff_of_pos_right hr).mp (hp ▸ div_pos hB hA), hlt, hp, ?_⟩
  intro w hw
  change A*w+B/w-z < u ↔ w ∈ Ioo l r
  have he : A*((w-l)*(w-r)) = (A*w+B/w-z-u)*w := by
    have h1 : B/w*w = B := div_mul_cancel₀ _ hw.ne'
    have h2 : A*(l+r) = u+z := by rw [hs]; field_simp
    have h3 : A*(l*r) = B := by rw [hp]; field_simp
    calc
      _ = A*w^2 - A*(l+r)*w + A*(l*r) := by ring
      _ = _ := by rw [h2,h3]; linear_combination -h1
  have he' : A*w+B/w-z < u ↔ (w-l)*(w-r) < 0 := by
    constructor
    · intro h
      have hmul := mul_neg_of_neg_of_pos (sub_neg.mpr h) hw
      rw [← he] at hmul
      exact neg_of_mul_neg_right hmul hA.le
    · intro h
      have hmul := mul_neg_of_pos_of_neg hA h
      rw [he] at hmul
      exact sub_neg.mp (neg_of_mul_neg_left hmul hw.le)
  rw [he', mul_neg_iff]
  simp only [mem_Ioo, sub_neg, sub_pos]
  constructor
  · rintro (⟨h₁,h₂⟩ | ⟨h₁,h₂⟩)
    · exact ⟨h₁,h₂⟩
    · exact False.elim (not_lt_of_ge hlt.le (h₂.trans h₁))
  · exact Or.inl


private theorem integral_by_levels {F W : ℝ → ℝ} (hm : Measurable F)
    (hF : ∀ w > 0, 0 ≤ F w)
    (hW : ∀ u > 0, (volume.restrict (Ioi 0)).real {w | F w < u} = W u)
    (hfin : ∀ u > 0, volume.restrict (Ioi 0) {w | F w < u} < ∞)
    (hi : IntegrableOn (fun w ↦ exp (-F w)) (Ioi 0))
    (hWi : IntegrableOn (fun u ↦ exp (-u)*W u) (Ioi 0)) :
    (∫ w in Ioi 0, exp (-F w)) = ∫ u in Ioi 0, exp (-u)*W u := by
  let ν : Measure ℝ := volume.restrict (Ioi 0)
  let H (w u : ℝ) := (Ioi (F w)).indicator (fun u ↦ ENNReal.ofReal (exp (-u))) u
  have hH : Measurable (Function.uncurry H) := by
    change Measurable ({p : ℝ × ℝ | F p.1 < p.2}.indicator
      (fun p ↦ ENNReal.ofReal (exp (-p.2))))
    exact (ENNReal.measurable_ofReal.comp (continuous_exp.measurable.comp
      measurable_snd.neg)).indicator (measurableSet_lt (hm.comp measurable_fst) measurable_snd)
  have hleft : ∫⁻ w, ∫⁻ u, H w u ∂ν ∂ν = ∫⁻ w, ENNReal.ofReal (exp (-F w)) ∂ν := by
    apply lintegral_congr_ae
    filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with w hw
    simp only [H, lintegral_indicator measurableSet_Ioi, ν, Measure.restrict_restrict measurableSet_Ioi,
      inter_eq_left.mpr (Ioi_subset_Ioi (hF w hw))]
    rw [← ofReal_integral_eq_lintegral_ofReal (integrableOn_exp_neg_Ioi _)
      (Eventually.of_forall fun _ ↦ exp_nonneg _), integral_exp_neg_Ioi]
  have hright : ∫⁻ u, ∫⁻ w, H w u ∂ν ∂ν =
      ∫⁻ u, ENNReal.ofReal (exp (-u)*W u) ∂ν := by
    apply lintegral_congr_ae
    filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with u hu
    change (∫⁻ w, ({w | F w < u} : Set ℝ).indicator
      (fun _ ↦ ENNReal.ofReal (exp (-u))) w ∂ν) = _
    rw [lintegral_indicator (measurableSet_lt hm measurable_const),
      lintegral_const, Measure.restrict_apply_univ, ENNReal.ofReal_mul (exp_nonneg _),
      ← hW u hu, measureReal_def, ENNReal.ofReal_toReal (hfin u hu).ne]
  have hn : ∀ᵐ u ∂ν, 0 ≤ exp (-u)*W u := by
    filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with u hu
    rw [← hW u hu]
    positivity
  change (∫ w, exp (-F w) ∂ν) = ∫ u, exp (-u)*W u ∂ν
  rw [integral_eq_lintegral_of_nonneg_ae (Eventually.of_forall fun _ ↦ exp_nonneg _)
      hi.aestronglyMeasurable, integral_eq_lintegral_of_nonneg_ae hn hWi.aestronglyMeasurable,
      ← hleft, ← hright, lintegral_lintegral_swap hH.aemeasurable]

private theorem integral_power {A B : ℝ} (hA : 0 < A) (hB : 0 < B) (b : Bool) :
    let z := 2*√(A*B)
    (∫ w in Ioi 0, exp (-(A*(if b then w^2 else w)+B/(if b then w^2 else w)))) =
      exp (-z)*(if b then √π/(2*√A) else NIGBessel.scaled z/A) := by
  let z := 2*√(A*B)
  let p (w : ℝ) := if b then w^2 else w
  let F (w : ℝ) := A*p w+B/p w-z
  let W (u : ℝ) := if b then √u/√A else √(u*(u+2*z))/A
  change (∫ w in Ioi 0, exp (-(A*p w+B/p w))) =
    exp (-z)*(if b then √π/(2*√A) else NIGBessel.scaled z/A)
  have hz : 0 < z := by dsimp [z]; positivity
  have hp (w : ℝ) (hw : 0 < w) : 0 < p w := by
    dsimp [p]
    split <;> positivity
  have hm : Measurable F := by
    unfold F p
    cases b <;> simp <;> fun_prop
  have hF (w : ℝ) (hw : 0 < w) : 0 ≤ F w := by
    dsimp [F,z]
    have hep : (√(A*p w)*√(B/p w)) = √(A*B) := by
      rw [← sqrt_mul (by positivity)]
      congr 1
      field_simp [(hp w hw).ne']
    nlinarith only [sq_nonneg (√(A*p w)-√(B/p w)), hep,
      sq_sqrt (show 0 ≤ A*p w by positivity),
      sq_sqrt (show 0 ≤ B/p w by positivity)]
  have hwidth (u : ℝ) (hu : 0 < u) :
      (volume.restrict (Ioi 0)).real {w | F w < u} = W u ∧
      volume.restrict (Ioi 0) {w | F w < u} < ∞ := by
    let d := √(u*(u+2*z))
    let l := (u+z-d)/(2*A)
    let r := (u+z+d)/(2*A)
    obtain ⟨hl, hlr, hlrp, he⟩ := roots hA hB hu
    change 0 < l at hl
    change l < r at hlr
    change l*r = B/A at hlrp
    change ∀ w > 0, A*w+B/w-z < u ↔ w ∈ Ioo l r at he
    have hr := hl.trans hlr
    rw [measureReal_def, Measure.restrict_apply (measurableSet_lt hm measurable_const)]
    cases b
    · have hs : {w | F w < u} ∩ Ioi 0 = Ioo l r := by
        ext w
        simp only [mem_inter_iff, mem_ofPred_eq, mem_Ioi]
        exact ⟨fun h ↦ (he w h.2).mp h.1,
          fun h ↦ ⟨(he w (hl.trans h.1)).mpr h, hl.trans h.1⟩⟩
      rw [hs, Real.volume_Ioo, ENNReal.toReal_ofReal (sub_nonneg.mpr hlr.le)]
      refine ⟨?_, ENNReal.ofReal_lt_top⟩
      dsimp [W,l,r,d]
      ring
    · have hs : {w | F w < u} ∩ Ioi 0 = Ioo (√l) (√r) := by
        ext w
        simp only [mem_inter_iff, mem_ofPred_eq, mem_Ioi]
        constructor
        · rintro ⟨hw, hw₀⟩
          obtain ⟨h₁,h₂⟩ := (he (w^2) (by positivity)).mp hw
          exact ⟨(sqrt_lt' hw₀).2 h₁, (lt_sqrt (by positivity)).2 h₂⟩
        · intro hw
          have hw₀ := (sqrt_pos.2 hl).trans hw.1
          exact ⟨(he (w^2) (by positivity)).mpr
            ⟨(sqrt_lt' hw₀).1 hw.1, (lt_sqrt (by positivity)).1 hw.2⟩, hw₀⟩
      have hsqr : √l < √r := sqrt_lt_sqrt hl.le hlr
      rw [hs, Real.volume_Ioo, ENNReal.toReal_ofReal (sub_nonneg.mpr hsqr.le)]
      refine ⟨?_, ENNReal.ofReal_lt_top⟩
      change √r-√l = √u/√A
      have hsum : l+r = (u+z)/A := by dsimp [l,r]; ring
      have hmul : √l*√r = z/(2*A) := by
        rw [← sqrt_mul hl.le, hlrp, sqrt_div hB.le]
        dsimp [z]
        rw [sqrt_mul hA.le]
        have hsq := sq_sqrt hA.le
        field_simp
        nlinarith
      have hsq : (√r-√l)^2 = u/A := by
        rw [sub_sq, sq_sqrt hr.le, sq_sqrt hl.le]
        have h : 2*(√r*√l) = z/A := by rw [mul_comm (√r), hmul]; ring
        rw [show r - 2 * √r * √l + l = l + r - 2 * (√r * √l) by ring, h, hsum]
        ring
      rw [← sqrt_div hu.le, ← hsq, sqrt_sq (sub_nonneg.mpr hsqr.le)]
  have hGamma : IntegrableOn (fun u : ℝ ↦ exp (-u)*√u) (Ioi 0) := by
    simpa only [show (3/2:ℝ)-1 = 1/2 by norm_num, ← sqrt_eq_rpow] using
      GammaIntegral_convergent (show (0:ℝ) < 3/2 by norm_num)
  have hGammaVal : (∫ u in Ioi (0:ℝ), exp (-u)*√u) = √π/2 := by
    have h := Gamma_eq_integral (show (0:ℝ) < 3/2 by norm_num)
    rw [show (3/2:ℝ)-1 = 1/2 by norm_num] at h
    simp_rw [← sqrt_eq_rpow] at h
    rw [
      show (3/2:ℝ) = 1/2+1 by norm_num, Gamma_add_one (by norm_num),
      Gamma_one_half_eq] at h
    linarith
  have hscaled : IntegrableOn (fun u : ℝ ↦ exp (-u)*√(u*(u+2*z))) (Ioi 0) := by
    have hlinear : IntegrableOn (fun u : ℝ ↦ exp (-u)*u) (Ioi 0) := by
      simpa only [show (2:ℝ)-1 = 1 by norm_num, rpow_one] using
        GammaIntegral_convergent (show (0:ℝ) < 2 by norm_num)
    have hupper : IntegrableOn (fun u : ℝ ↦ exp (-u)*(u+z)) (Ioi 0) := by
      simp_rw [mul_add]
      exact hlinear.add ((integrableOn_exp_neg_Ioi 0).mul_const z)
    refine hupper.mono' (by fun_prop) ?_
    filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with u hu
    have hu' := mem_Ioi.mp hu
    rw [Real.norm_eq_abs, abs_of_nonneg (by positivity)]
    refine mul_le_mul_of_nonneg_left ?_ (exp_nonneg _)
    rw [sqrt_le_left (by positivity)]
    nlinarith [sq_nonneg z]
  have hWi : IntegrableOn (fun u ↦ exp (-u)*W u) (Ioi 0) := by
    cases b
    · change IntegrableOn (fun u ↦ exp (-u)*(√(u*(u+2*z))/A)) (Ioi 0)
      simp_rw [← mul_div_assoc]
      exact hscaled.div_const A
    · change IntegrableOn (fun u ↦ exp (-u)*(√u/√A)) (Ioi 0)
      simp_rw [← mul_div_assoc]
      exact hGamma.div_const (√A)
  have hi : IntegrableOn (fun w ↦ exp (-F w)) (Ioi 0) := by
    have hd : IntegrableOn (fun w ↦ exp (-A*p w)) (Ioi 0) := by
      cases b
      · exact integrableOn_exp_mul_Ioi (neg_lt_zero.mpr hA) 0
      · exact (integrable_exp_neg_mul_sq hA).integrableOn
    have hd := hd.mul_const (exp z)
    refine hd.mono' (continuous_exp.measurable.comp hm.neg).aestronglyMeasurable ?_
    filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with w hw
    rw [Real.norm_eq_abs, abs_of_pos (exp_pos _), ← exp_add]
    exact exp_le_exp.mpr (by dsimp [F]; linarith [div_pos hB (hp w hw)])
  calc
    _ = exp (-z)*(∫ w in Ioi 0, exp (-F w)) := by
      rw [← integral_const_mul]
      apply setIntegral_congr_fun measurableSet_Ioi
      intro w _
      change exp (-(A*p w+B/p w)) = exp (-z)*exp (-F w)
      rw [← exp_add]
      congr 1
      dsimp [F]
      ring
    _ = _ := by
      rw [integral_by_levels hm hF (fun u hu ↦ (hwidth u hu).1)
        (fun u hu ↦ (hwidth u hu).2) hi hWi]
      congr 1
      cases b
      · change (∫ u in Ioi 0, exp (-u)*(√(u*(u+2*z))/A)) = NIGBessel.scaled z/A
        simp_rw [← mul_div_assoc, integral_div, NIGBessel.scaled]
      · change (∫ u in Ioi 0, exp (-u)*(√u/√A)) = √π/(2*√A)
        simp_rw [← mul_div_assoc, integral_div, hGammaVal]
        ring

/-- The variance integral with weight (w^{-2}) in the Gaussian mixture. -/
private theorem integral_inv_sq {A B : ℝ} (hA : 0 < A) (hB : 0 < B) :
    (∫ w in Ioi 0, w⁻¹^2*exp (-(A*w+B/w))) =
      exp (-(2*√(A*B)))*NIGBessel.scaled (2*√(A*B))/B := by
  calc
    _ = ∫ r in Ioi 0, exp (-(B*r+A/r)) := by
      rw [← integral_comp_rpow_Ioi _ (show (-1:ℝ) ≠ 0 by norm_num)]
      refine setIntegral_congr_fun measurableSet_Ioi ?_
      intro r hr
      have hr₀ : r ≠ 0 := (mem_Ioi.mp hr).ne'
      dsimp only [smul_eq_mul]
      rw [show (-1:ℝ)-1 = -(2:ℝ) by norm_num, rpow_neg (mem_Ioi.mp hr).le,
        show r^(2:ℝ) = r^2 from rpow_ofNat r 2, rpow_neg_one, inv_inv]
      simp [hr₀, div_eq_mul_inv, add_comm, mul_comm]
    _ = _ := by
      convert integral_power hB hA false using 1 <;> simp [mul_comm, mul_div_assoc]

/-- The variance integral with weight (w^{-3/2}) in the mixing law. -/
private theorem integral_inv_three_halves {A B : ℝ} (hA : 0 < A) (hB : 0 < B) :
    (∫ w in Ioi 0, w^(-(3/2):ℝ)*exp (-(A*w+B/w))) =
      exp (-(2*√(A*B)))*(√π/√B) := by
  calc
    _ = 2*(∫ r in Ioi 0, exp (-(B*r^2+A/r^2))) := by
      rw [← integral_comp_rpow_Ioi _ (show (-2:ℝ) ≠ 0 by norm_num), ← integral_const_mul]
      refine setIntegral_congr_fun measurableSet_Ioi ?_
      intro r hr
      have hr₀ : 0 < r := mem_Ioi.mp hr
      dsimp only [smul_eq_mul]
      rw [show (-2:ℝ)-1 = -(3:ℝ) by norm_num, ← rpow_mul hr₀.le,
        show (-2:ℝ)*(-(3/2)) = 3 by norm_num, rpow_neg hr₀.le 3,
        rpow_neg hr₀.le 2, rpow_ofNat, rpow_ofNat]
      have hr2 : r^2 ≠ 0 := pow_ne_zero _ hr₀.ne'
      rw [div_inv_eq_mul, div_eq_mul_inv A, add_comm (A*(r^2)⁻¹)]
      rw [show (|-2|:ℝ) = 2 by norm_num]
      field_simp
    _ = _ := by
      rw [show (∫ r in Ioi 0, exp (-(B*r^2+A/r^2))) =
        exp (-(2*√(B*A)))*(√π/(2*√B)) from integral_power hB hA true]
      rw [mul_comm B A]
      ring

open UnivariateML.NIGExponent UnivariateML.NIGCollapse

private theorem mixing_integral {δ γ : ℝ} (hd : 0 < δ) (hg : 0 < γ) :
    (∫ w in Ioi 0, NIGFaces.igDensity (δ^2) (γ^2/2) w) = 1 := by
  let A := γ^2/2
  let B := δ^2/2
  have hA : 0 < A := by dsimp [A]; positivity
  have hB : 0 < B := by dsimp [B]; positivity
  have hroot : 2*√(A*B) = δ*γ := by
    have hs : A*B = (δ*γ/2)^2 := by dsimp [A,B]; ring
    rw [hs, sqrt_sq (by positivity)]
    ring
  have hroot' : √(2*δ^2*A) = δ*γ := by
    have he : 2*δ^2*A = (δ*γ)^2 := by dsimp [A]; ring
    rw [he, sqrt_sq (by positivity)]
  calc
    _ = (√B/√π*exp (δ*γ)) *
        (∫ w in Ioi 0, w^(-(3/2):ℝ)*exp (-(A*w+B/w))) := by
      rw [← integral_const_mul]
      refine setIntegral_congr_fun measurableSet_Ioi ?_
      intro w hw
      have hw₀ : 0 < w := mem_Ioi.mp hw
      have hs : √(δ^2/(2*π*w^3)) = √B/√π*w^(-(3/2):ℝ) := by
        have he : δ^2/(2*π*w^3) = B/π/(w^3) := by dsimp [B]; ring
        rw [he, sqrt_div (by positivity), sqrt_div hB.le, rpow_neg hw₀.le]
        have hpow : √(w^3) = w^(3/2:ℝ) := by
          rw [sqrt_eq_rpow, ← rpow_ofNat w 3, ← rpow_mul hw₀.le]
          congr 1
          norm_num
        rw [hpow, div_eq_mul_inv]
      have he : √(2*δ^2*(γ^2/2))-δ^2/(2*w)-(γ^2/2)*w =
          δ*γ + (-(A*w+B/w)) := by
        change √(2*δ^2*A)-δ^2/(2*w)-A*w = _
        rw [hroot']
        dsimp [B]
        ring
      simp only [NIGFaces.igDensity, hw₀, ↓reduceIte, hs, he, exp_add]
      ring
    _ = _ := by
      rw [integral_inv_three_halves hA hB, hroot, exp_neg]
      field_simp [ne_of_gt (sqrt_pos.2 hB), ne_of_gt (sqrt_pos.2 pi_pos), exp_ne_zero]

/-- The variance mixing law with inverse Gaussian shape `δ²` and rate `γ²/2`. -/
def mixingLaw (δ γ : ℝ) : Measure ℝ :=
  (volume.restrict (Ioi 0)).withDensity
    (fun w ↦ ENNReal.ofReal (NIGFaces.igDensity (δ^2) (γ^2/2) w))

private theorem measurable_ig (h t : ℝ) : Measurable (NIGFaces.igDensity h t) := by
  unfold NIGFaces.igDensity
  exact (by fun_prop : Measurable (fun y : ℝ ↦
    √(h/(2*π*y^3))*exp (√(2*h*t)-h/(2*y)-t*y))).ite measurableSet_Ioi measurable_const

/-- The inverse Gaussian variance measure has mass one. -/
theorem mixingLaw_probability {δ γ : ℝ} (hd : 0 < δ) (hg : 0 < γ) :
    IsProbabilityMeasure (mixingLaw δ γ) := by
  have hi := mixing_integral hd hg
  have hint : IntegrableOn (NIGFaces.igDensity (δ^2) (γ^2/2)) (Ioi 0) := by
    by_contra hn
    rw [integral_undef hn] at hi
    norm_num at hi
  constructor
  rw [mixingLaw, withDensity_apply _ MeasurableSet.univ, Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal hint, hi, ENNReal.ofReal_one]
  exact Eventually.of_forall (fun w ↦ by unfold NIGFaces.igDensity; split <;> positivity)

/-- The tilted Gaussian mixture with the inverse Gaussian variance has exactly the
Laplace-integral density of the first-pass NIG modules. -/
theorem gaussianMixture_eq_density {α β δ : ℝ} (hd : 0 < δ) (hβ : |β| < α) (y : ℝ) :
    NIGNormal.gaussianMixture (mixingLaw δ (√(α^2-β^2))) β y = density α β δ y := by
  let γ := √(α^2-β^2)
  let Q := q δ y
  let A := α^2/2
  let B := Q^2/2
  have ha := (abs_nonneg _).trans_lt hβ
  have hγsq : 0 < α^2-β^2 := by
    have h := pow_lt_pow_left₀ hβ (abs_nonneg _) (by decide : 2 ≠ 0)
    simpa only [sq_abs, sub_pos] using h
  have hγ : 0 < γ := sqrt_pos.2 hγsq
  have hγ2 : γ^2 = α^2-β^2 := sq_sqrt hγsq.le
  have hQ : 0 < Q := by dsimp [Q,q]; positivity
  have hQ2 : Q^2 = δ^2+y^2 := sq_sqrt (by positivity)
  have hA : 0 < A := by dsimp [A]; positivity
  have hB : 0 < B := by dsimp [B]; positivity
  have hAB : 2*√(A*B) = α*Q := by
    have hs : A*B = (α*Q/2)^2 := by dsimp [A,B]; ring
    rw [hs, sqrt_sq (by positivity)]
    ring
  change NIGNormal.gaussianMixture (mixingLaw δ γ) β y = _
  unfold NIGNormal.gaussianMixture mixingLaw
  rw [integral_withDensity_eq_integral_toReal_smul ((measurable_ig _ _).ennreal_ofReal)
    (Eventually.of_forall fun _ ↦ ENNReal.ofReal_lt_top)]
  calc
    _ = (δ/(2*π)*exp (δ*γ+β*y)) *
        (∫ w in Ioi 0, w⁻¹^2*exp (-(A*w+B/w))) := by
      rw [← integral_const_mul]
      refine setIntegral_congr_fun measurableSet_Ioi ?_
      intro w hw
      have hw₀ : 0 < w := mem_Ioi.mp hw
      have hsq : 0 < 2*π*w := by positivity
      have hnorm : exp (-(log (2*π*w))/2) = (√(2*π*w))⁻¹ := by
        rw [show -(log (2*π*w))/2 = log (2*π*w)*(-(1/2)) by ring,
          ← rpow_def_of_pos hsq, rpow_neg hsq.le, ← sqrt_eq_rpow]
      have hcoef : √(δ^2/(2*π*w^3))*(√(2*π*w))⁻¹ = δ/(2*π)*w⁻¹^2 := by
        rw [← div_eq_mul_inv, ← sqrt_div (by positivity)]
        have he : δ^2/(2*π*w^3)/(2*π*w) = (δ/(2*π)*w⁻¹^2)^2 := by
          field_simp
        rw [he, sqrt_sq (by positivity)]
      have hroot : √(2*δ^2*(γ^2/2)) = δ*γ := by
        rw [show 2*δ^2*(γ^2/2) = (δ*γ)^2 by ring, sqrt_sq (by positivity)]
      have he : (√(2*δ^2*(γ^2/2))-δ^2/(2*w)-(γ^2/2)*w) +
          (β*y + (-|y|^2/(2*w)-β^2*w/2)) = δ*γ+β*y + (-(A*w+B/w)) := by
        rw [hroot, sq_abs]
        dsimp [A,B]
        rw [hγ2,hQ2]
        ring
      simp only [smul_eq_mul, NIGFaces.igDensity, NIGNormal.kernel, hw₀, ↓reduceIte,
        ENNReal.toReal_ofReal (by positivity : 0 ≤ √(δ^2/(2*π*w^3)) *
          exp (√(2*δ^2*(γ^2/2))-δ^2/(2*w)-(γ^2/2)*w))]
      rw [show -(log (2*π*w))/2 - |y|^2/(2*w) - β^2*w/2 =
        -(log (2*π*w))/2 + (-|y|^2/(2*w)-β^2*w/2) by ring, exp_add, hnorm]
      calc
        _ = (√(δ^2/(2*π*w^3))*(√(2*π*w))⁻¹) *
            exp ((√(2*δ^2*(γ^2/2))-δ^2/(2*w)-(γ^2/2)*w) +
              (β*y + (-|y|^2/(2*w)-β^2*w/2))) := by
          simp only [exp_add]
          ring
        _ = _ := by rw [hcoef,he,exp_add]; ring
    _ = _ := by
      rw [integral_inv_sq hA hB, hAB, density, NIGBessel.prefactor]
      change δ/(2*π)*exp (δ*γ+β*y)*(exp (-(α*Q))*NIGBessel.scaled (α*Q)/B) =
        δ*NIGBessel.scaled (α*Q)/(π*Q^2)*exp (-(α*Q-β*y-δ*γ))
      have he : exp (-(α*Q-β*y-δ*γ)) = exp (δ*γ+β*y)*exp (-(α*Q)) := by
        rw [← exp_add]
        congr 1
        ring
      rw [he]
      dsimp [B]
      ring

end
end UnivariateML.NIG2Mixture
end
