module

public import UnivariateML.Generic.NIGBessel
public import Mathlib.Analysis.Calculus.Deriv.MeanValue

import Mathlib.Tactic

set_option linter.style.header false

/-! Sharp one-third finite-offset bound and held-contact score criterion. -/

@[expose] public section

namespace UnivariateML.NIGContactPeak

open Real Filter Set
open UnivariateML.NIGBessel
open scoped Topology

noncomputable section

private theorem powerEnvelope {x y : ℝ} (hx : 0 < x) (hy : 0 < y) (m : ℕ)
    (h : ((m : ℝ)/y-2)*(x-y) ≤ 0) :
    x^m*exp (-2*x) ≤ y^m*exp (-2*y) := by
  have hl := log_le_sub_one_of_pos (div_pos hx hy)
  rw [log_div hx.ne' hy.ne'] at hl
  have hh := mul_le_mul_of_nonneg_left hl (Nat.cast_nonneg m)
  have he : (m : ℝ)*(x/y-1)-2*(x-y) = ((m : ℝ)/y-2)*(x-y) := by
    field_simp [hy.ne']
  have he' : m*log x-2*x ≤ m*log y-2*y := by
    linarith only [hh, h, he, mul_sub (m:ℝ) (log x) (log y)]
  simpa only [exp_sub, exp_nat_mul, exp_log hx, exp_log hy, exp_neg, div_eq_mul_inv,
    neg_mul] using exp_le_exp.mpr he'

theorem jensen_scalar_bound {S V : ℝ} (hS₁ : 1 ≤ S) (hS₂ : S ≤ 2) (hV : 0 < V) :
    (S*V)^3*exp (-2*V)*(1+3*(2-S)/(4*V)) ≤ 27*exp (-3) := by
  have hp (w : ℝ) (hw : 0 < w) :
      (S*w)^3*exp (-2*w)*(1+3*(2-S)/(4*w)) =
        S^3*(w^3*exp (-2*w)+3*(2-S)/4*(w^2*exp (-2*w))) := by
    field_simp [hw.ne']
  have hlarge (w : ℝ) (hw : 1/2 ≤ w) :
      (S*w)^3*exp (-2*w)*(1+3*(2-S)/(4*w)) ≤ 27*exp (-3) := by
    have hw' : 0 < w := by linarith
    have hS : 0 ≤ S := by linarith
    have hpoly : 0 ≤ w*(4+2*S+S^2)-3*S^3/4 := by
      have ha : 0 ≤ (w-1/2)*(4+2*S+S^2) := by positivity
      have hb := mul_nonneg (sub_nonneg.mpr hS₂) (sq_nonneg S)
      have hc := mul_nonneg (sub_nonneg.mpr hS₂) (show 0 ≤ S+1 by positivity)
      nlinarith only [ha, hb, hc]
    have hpoly' : S^3*(w+3*(2-S)/4) ≤ 8*w := by
      nlinarith only [mul_nonneg (sub_nonneg.mpr hS₂) hpoly]
    have hscale := mul_le_mul_of_nonneg_right hpoly'
      (show 0 ≤ w^2*exp (-2*w) by positivity)
    have hm := powerEnvelope hw' (by norm_num : (0:ℝ)<3/2) 3 (by norm_num)
    have hm' : 8*(w^3*exp (-2*w)) ≤ 27*exp (-3) := by
      norm_num at hm
      rw [show -(2*w) = -2*w by ring] at hm
      linarith only [hm]
    rw [hp w hw']
    calc
      _ = S^3*(w+3*(2-S)/4)*(w^2*exp (-2*w)) := by ring
      _ ≤ (8*w)*(w^2*exp (-2*w)) := hscale
      _ = 8*(w^3*exp (-2*w)) := by ring
      _ ≤ _ := hm'
  by_cases h : 1/2 ≤ V
  · exact hlarge V h
  · have h' : V ≤ 1/2 := le_of_not_ge h
    have hm₂ := powerEnvelope hV (by norm_num : (0:ℝ)<1/2) 2
      (mul_nonpos_of_nonneg_of_nonpos (by norm_num) (sub_nonpos.mpr h'))
    have hm₃ := powerEnvelope hV (by norm_num : (0:ℝ)<1/2) 3
      (mul_nonpos_of_nonneg_of_nonpos (by norm_num) (sub_nonpos.mpr h'))
    rw [hp V hV]
    apply le_trans _ (hlarge (1/2) (by norm_num))
    rw [hp (1/2) (by norm_num)]
    apply mul_le_mul_of_nonneg_left _ (by positivity : 0 ≤ S^3)
    exact add_le_add hm₃ (mul_le_mul_of_nonneg_left hm₂ (by positivity))

/-- The contact-factor expression in the finite-`a` regime. -/
def finitePeak (a u : ℝ) : ℝ :=
  a^2/(π*√(1+u^2))*K1 (a*√(1+u^2))*exp (a*u)

theorem finite_peak_upper {a : ℝ} (ha : 0 < a) (u : ℝ) :
    finitePeak a u ≤ √(27*exp (-3)/(2*π)) := by
  let Q := √(1+u^2)
  let r := |u|/Q
  let S := 1+r
  let V := a*Q*(1-r)
  let z := a*Q
  have hQ : 0 < Q := by dsimp [Q]; positivity
  have hQ2 : Q^2 = 1+u^2 := sq_sqrt (by positivity)
  have hru : |u| < Q := by
    by_contra! h
    have hh := pow_le_pow_left₀ hQ.le h 2
    nlinarith only [hh, hQ2, sq_abs u]
  have hr : 0 ≤ r := div_nonneg (abs_nonneg _) hQ.le
  have hr1 : r < 1 := (div_lt_iff₀ hQ).2 (by simpa using hru)
  have hV : 0 < V := mul_pos (mul_pos ha hQ) (sub_pos.mpr hr1)
  have hz : 0 < z := mul_pos ha hQ
  have hS : 1 ≤ S := by dsimp only [S]; linarith
  have hS' : S ≤ 2 := by dsimp only [S]; linarith
  have hr2 : 1-r^2 = (Q^2)⁻¹ := by
    dsimp only [r]
    rw [div_pow, sq_abs]
    field_simp [hQ.ne']
    linarith only [hQ2]
  have hSV : S*V = a/Q := by
    change (1+r)*(a*Q*(1-r)) = _
    rw [show (1+r)*(a*Q*(1-r)) = a*Q*(1-r^2) by ring, hr2]
    field_simp [hQ.ne']
  have he : -z+a*|u| = -V := by
    dsimp only [z,V,r]
    field_simp [hQ.ne']
    ring
  have hu : finitePeak a u ≤ finitePeak a |u| := by
    unfold finitePeak
    rw [sq_abs]
    apply mul_le_mul_of_nonneg_left (exp_le_exp.mpr
      (mul_le_mul_of_nonneg_left (le_abs_self u) ha.le))
    apply mul_nonneg (by positivity)
    unfold K1
    exact div_nonneg (mul_nonneg (exp_nonneg _) ((zero_le_one' ℝ).trans
      (scaled_small_bounds hz.le).1)) hz.le
  apply hu.trans
  have hp : finitePeak a |u| = (a/(π*Q^2))*scaled z*exp (-V) := by
    unfold finitePeak
    rw [sq_abs]
    change a^2/(π*Q)*K1 z*exp (a*|u|) = _
    rw [K1, ← neg_neg V, neg_neg]
    rw [← he, exp_add]
    dsimp only [z]
    field_simp [ha.ne', hQ.ne', pi_ne_zero]
  rw [hp]
  let U := a/(π*Q^2)*(√π/2*√(2*z+3/2))*exp (-V)
  have hU : 0 ≤ U := by dsimp [U]; positivity
  apply (mul_le_mul_of_nonneg_right
    (mul_le_mul_of_nonneg_left (scaled_jensen_bounds hz).2 (by positivity))
    (exp_nonneg _)).trans
  change U ≤ _
  apply (le_sqrt hU (by positivity)).2
  have hu2 : 2*π*U^2 = (S*V)^3*exp (-2*V)*(1+3*(2-S)/(4*V)) := by
    dsimp only [U]
    simp only [mul_pow, div_pow, sq_sqrt pi_pos.le, sq_sqrt (by positivity : 0 ≤ 2*z+3/2),
      ← exp_nat_mul, Nat.cast_ofNat]
    rw [← mul_pow S V, hSV, show 2-S = 1-r by dsimp only [S]; ring]
    rw [show 3*(1-r)/(4*V) = 3/(4*z) by
      change _ = 3/(4*(a*Q))
      dsimp only [V]
      have hh : 1-r ≠ 0 := (sub_pos.mpr hr1).ne'
      field_simp [ha.ne', hQ.ne', hh]]
    rw [show (2:ℝ)*(-V) = -2*V by ring]
    dsimp only [z]
    field_simp [ha.ne', hQ.ne', pi_ne_zero]
    ring
  exact (le_div_iff₀ (show 0 < 2*π by positivity)).2 (by
    rw [mul_comm, hu2]
    exact jensen_scalar_bound hS hS' hV)

theorem large_peak_upper {w : ℝ} (hw : 0 < w) :
    √(1/(2*π*w^3))*exp (-(1/(2*w))) ≤ √(27*exp (-3)/(2*π)) := by
  let V := 1/(2*w)
  have hV : 0 < V := by dsimp [V]; positivity
  apply (le_sqrt (by positivity) (by positivity)).2
  apply (le_div_iff₀ (show 0 < 2*π by positivity)).2
  have h := jensen_scalar_bound (S := 2) (by norm_num) le_rfl hV
  have he : (√(1/(2*π*w^3))*exp (-V))^2*(2*π) =
      (2*V)^3*exp (-2*V)*(1+3*(2-2)/(4*V)) := by
    rw [mul_pow, sq_sqrt (by positivity), ← exp_nat_mul]
    norm_num only [Nat.cast_ofNat, sub_self, mul_zero, zero_div, add_zero, mul_one]
    rw [show (2:ℝ)*(-V) = -2*V by ring]
    dsimp only [V]
    field_simp [pi_ne_zero, hw.ne']
  exact he.trans_le h


private def score (a : ℝ) : ℝ := (1-1/a)*scaled a-slope a

private theorem score_lt_zero {a : ℝ} (ha : 0 < a) (ha' : a ≤ 1) :
    score a < 0 := by
  have h : 1 ≤ 1/a := (le_div_iff₀ ha).2 (by simpa using ha')
  have h' := mul_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr h)
    ((zero_le_one' ℝ).trans (scaled_small_bounds ha.le).1)
  exact sub_neg.mpr (h'.trans_lt (slope_bounds ha).1)

private theorem score_strictMonoOn : StrictMonoOn score (Ici 1) := by
  intro a ha b hb hab
  have ha' : 0 < a := zero_lt_one.trans_le ha
  have hb' : 0 < b := ha'.trans hab
  have h := scaled_mono ha'.le hb'.le hab.le
  have hs := slope_antitone ha'.le hb'.le hab.le
  have hl : 1-1/a < 1-1/b := by
    rw [sub_lt_sub_iff_left, div_lt_div_iff₀ hb' ha', one_mul, one_mul]
    exact hab
  have hp : 0 ≤ 1-1/a := sub_nonneg.mpr ((div_le_iff₀ ha').2 (by simpa using ha))
  have hbpos : 0 < scaled b := zero_lt_one.trans_le (scaled_small_bounds hb'.le).1
  have ht := (mul_le_mul_of_nonneg_left h hp).trans_lt (mul_lt_mul_of_pos_right hl hbpos)
  unfold score
  linarith only [ht, hs]

private theorem score_root_iff {a : ℝ} (ha : 0 < a) :
    score a = 0 ↔ a*K0 a/K1 a = 1 := by
  have hs : 0 < scaled a := zero_lt_one.trans_le (scaled_small_bounds ha.le).1
  have hk : 0 < K1 a := by unfold K1; positivity
  rw [div_eq_iff hk.ne', one_mul, K0, K1]
  have he := scaled_sub_slope ha
  constructor
  · intro h
    change (1-1/a)*scaled a-slope a = 0 at h
    have h' : a*scaledK0 a = scaled a/a := by
      rw [show scaled a/a = (1/a)*scaled a by ring]
      linarith only [he, h, sub_mul 1 (1/a) (scaled a)]
    calc
      _ = exp (-a)*(a*scaledK0 a) := by ring
      _ = _ := by rw [h', mul_div_assoc]
  · intro h
    have h' : exp (-a)*(a*scaledK0 a) = exp (-a)*(scaled a/a) := by
      calc
        _ = a*(exp (-a)*scaledK0 a) := by ring
        _ = exp (-a)*scaled a/a := h
        _ = _ := mul_div_assoc _ _ _
    have hh := mul_left_cancel₀ (exp_pos (-a)).ne' h'
    rw [show scaled a/a = (1/a)*scaled a by ring] at hh
    change (1-1/a)*scaled a-slope a = 0
    linarith only [he, hh, sub_mul 1 (1/a) (scaled a)]

private theorem peak_deriv {a : ℝ} (ha : 0 < a) :
    HasDerivAt (fun b ↦ b*exp (-b)*scaled b/π) (-a*exp (-a)/π*score a) a := by
  have h := (((hasDerivAt_id a).mul (hasDerivAt_id a).neg.exp).mul
    (scaled_hasDerivAt ha)).div_const π
  convert h using 1
  · rfl
  · dsimp [score]
    field_simp [ha.ne', pi_ne_zero]
    ring

theorem held_contact_unique_root :
    ∃ a ∈ Ioo (1:ℝ) 2, a*K0 a/K1 a = 1 ∧
      (∀ b > 0, b*K0 b/K1 b = 1 → b = a) ∧
      ∀ b > 0, b ≠ a → b^2*K1 b/π < a^2*K1 a/π := by
  have h1 := score_lt_zero (by norm_num : (0:ℝ)<1) le_rfl
  have h2 : 0 < score 2 := by
    have h := slope_bounds (by norm_num : (0:ℝ)<2)
    have hp : 0 < scaled 2 := zero_lt_one.trans_le (scaled_small_bounds (by norm_num)).1
    unfold score
    norm_num at *
    linarith only [h.2, hp]
  have hc : ContinuousOn score (Icc 1 2) := by
    intro x hx
    have hp : 0 < x := zero_lt_one.trans_le hx.1
    have hsub : Icc (1:ℝ) 2 ⊆ Ici 0 := fun u hu ↦ zero_le_one.trans hu.1
    exact ((continuousWithinAt_const.sub
      (continuousWithinAt_const.div continuousWithinAt_id hp.ne')).mul
      ((scaled_hasDerivAt hp).continuousAt.continuousWithinAt)).sub
      ((slope_continuousWithinAt hp.le).mono hsub)
  obtain ⟨a, ha, hroot⟩ := intermediate_value_Icc (by norm_num : (1:ℝ) ≤ 2) hc
    (show (0:ℝ) ∈ Icc (score 1) (score 2) from ⟨h1.le,h2.le⟩)
  have ha' : a ∈ Ioo (1:ℝ) 2 := by
    refine ⟨lt_of_le_of_ne ha.1 ?_, lt_of_le_of_ne ha.2 ?_⟩
    · intro h
      rw [← h] at hroot
      linarith only [hroot, h1]
    · intro h
      rw [h] at hroot
      linarith only [hroot, h2]
  have hap : 0 < a := zero_lt_one.trans ha'.1
  have hbelow {b : ℝ} (hb : 0 < b) (hba : b < a) : score b < 0 := by
    by_cases h : b ≤ 1
    · exact score_lt_zero hb h
    · exact (score_strictMonoOn (le_of_not_ge h) ha.1 hba).trans_eq hroot
  have habove {b : ℝ} (hab : a < b) : 0 < score b :=
    hroot ▸ score_strictMonoOn ha.1 (ha.1.trans hab.le) hab
  refine ⟨a, ha', (score_root_iff hap).1 hroot, ?_, ?_⟩
  · intro b hb h
    have hz := (score_root_iff hb).2 h
    rcases lt_trichotomy b a with hlt | he | hgt
    · exact False.elim ((hbelow hb hlt).ne hz)
    · exact he
    · exact False.elim ((habove hgt).ne hz.symm)
  · intro b hb hne
    let F (x : ℝ) := x*exp (-x)*scaled x/π
    have he (x : ℝ) (hx : 0 < x) : x^2*K1 x/π = F x := by
      unfold K1 F
      field_simp [hx.ne', pi_ne_zero]
    rw [he b hb, he a hap]
    rcases lt_or_gt_of_ne hne with h | h
    · have hm : StrictMonoOn F (Ioc 0 a) := by
        apply strictMonoOn_of_deriv_pos (convex_Ioc _ _)
          (fun x hx ↦ (peak_deriv hx.1).continuousAt.continuousWithinAt)
        intro x hx
        rw [interior_Ioc] at hx
        rw [(peak_deriv hx.1).deriv]
        apply mul_pos_of_neg_of_neg _ (hbelow hx.1 hx.2)
        exact div_neg_of_neg_of_pos (mul_neg_of_neg_of_pos (neg_neg_of_pos hx.1) (exp_pos _))
          pi_pos
      exact hm ⟨hb,h.le⟩ ⟨hap,le_rfl⟩ h
    · have hm : StrictAntiOn F (Ici a) := by
        apply strictAntiOn_of_deriv_neg (convex_Ici _)
          (fun x hx ↦ (peak_deriv (hap.trans_le hx)).continuousAt.continuousWithinAt)
        intro x hx
        rw [interior_Ici] at hx
        rw [(peak_deriv (hap.trans hx)).deriv]
        apply mul_neg_of_neg_of_pos _ (habove hx)
        exact div_neg_of_neg_of_pos
          (mul_neg_of_neg_of_pos (neg_neg_of_pos (hap.trans hx)) (exp_pos _)) pi_pos
      exact hm le_rfl h.le h

end
end UnivariateML.NIGContactPeak
end
