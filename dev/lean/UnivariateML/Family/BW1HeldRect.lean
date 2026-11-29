module

public import UnivariateML.Family.BW1HeldPower
public import UnivariateML.Generic.BW1Bounds

import Mathlib.Tactic

set_option linter.style.header false
set_option linter.style.whitespace false
set_option linter.style.longLine false

@[expose] public section

open Real Set
open UnivariateML.BW1HeldPower

namespace UnivariateML.BW1HeldRect

noncomputable section

/-- Linear interpolation, with zero giving the first endpoint. -/
def mix (q a b : ℝ) : ℝ := (1-q)*a+q*b

private theorem mix_lt {q a₀ a₁ b₀ b₁ : ℝ} (hq : q ∈ Icc (0 : ℝ) 1)
    (h₀ : a₀ < b₀) (h₁ : a₁ < b₁) : mix q a₀ a₁ < mix q b₀ b₁ := by
  unfold mix
  by_cases h : q = 0
  · simpa [h] using h₀
  · exact add_lt_add_of_le_of_lt (mul_le_mul_of_nonneg_left h₀.le (sub_nonneg.mpr hq.2))
      (mul_lt_mul_of_pos_left h₁ (lt_of_le_of_ne hq.1 (Ne.symm h)))

private theorem fraction_mem {a b x : ℝ} (hab : a < b) (hx : x ∈ Icc a b) :
    (x-a)/(b-a) ∈ Icc (0 : ℝ) 1 :=
  ⟨div_nonneg (sub_nonneg.mpr hx.1) (sub_pos.mpr hab).le,
    (div_le_one (sub_pos.mpr hab)).mpr (by linarith [hx.2])⟩

private theorem mix_fraction {a b : ℝ} (hab : a < b) (x : ℝ) :
    mix ((x-a)/(b-a)) a b = x := by
  unfold mix
  field_simp [(sub_pos.mpr hab).ne']
  ring

private theorem avg_mono {f g : Fin 4 → ℝ} (h : ∀ i, f i ≤ g i) :
    Lomax.avg f ≤ Lomax.avg g :=
  div_le_div_of_nonneg_right (Finset.sum_le_sum fun i _ ↦ h i) (by norm_num)

private theorem G_pos (r t : ℝ) : 0 < G r t := by
  unfold G Lomax.avg
  exact div_pos (Finset.sum_pos (fun _ _ ↦ log_pos (lt_add_of_pos_right 1 (exp_pos _)))
    Finset.univ_nonempty) (by norm_num)

/-- The four entropy supports give one affine lower bound for the
softplus mean over the whole rectangle. -/
theorem affine_support {a s rc tc v : ℝ} (p : Fin 4 → ℝ)
    (hp : ∀ i, p i ∈ Icc (0 : ℝ) 1) (hs : Lomax.avg p = s) (hv : p 2 / 4 = v)
    (ha : a ≤ Lomax.avg (fun i ↦ p i*(tc+logData rc i) + binEntropy (p i))) :
    ∀ r t, a+s*(t-tc)+v*(r-rc) ≤ G r t := by
  intro r t
  have H : Lomax.avg (fun i ↦ p i*(t+logData r i)+binEntropy (p i)) ≤ G r t :=
    avg_mono (fun i ↦ BW1Bounds.softplus_entropy (hp i) (t+logData r i))
  have he : Lomax.avg (fun i ↦ p i*(t+logData r i)+binEntropy (p i)) =
      Lomax.avg (fun i ↦ p i*(tc+logData rc i)+binEntropy (p i))+
        s*(t-tc)+v*(r-rc) := by
    rw [← hs, ← hv]
    norm_num [Lomax.avg, logData, Fin.sum_univ_succ]
    ring
  rw [he] at H
  linarith only [H,ha]

private theorem softplus_convex : ConvexOn ℝ univ BurrHeld.softplus := by
  have hd (t : ℝ) : HasDerivAt BurrHeld.softplus (exp t / (1 + exp t)) t :=
    ((hasDerivAt_exp t).const_add 1).log (by positivity)
  apply MonotoneOn.convexOn_of_deriv (convex_univ (𝕜 := ℝ))
    (fun t _ ↦ (hd t).continuousAt.continuousWithinAt)
    (fun t _ ↦ (hd t).differentiableAt.differentiableWithinAt)
  intro s _ t _ hst
  rw [(hd s).deriv, (hd t).deriv]
  apply (div_le_div_iff₀ (by positivity) (by positivity)).2
  nlinarith [exp_le_exp.mpr hst]

private theorem G_convex (r₀ r₁ t q : ℝ) (hq : q ∈ Icc (0 : ℝ) 1) :
    G (mix q r₀ r₁) t ≤ mix q (G r₀ t) (G r₁ t) := by
  have H := softplus_convex.2 (mem_univ (t+r₀)) (mem_univ (t+r₁))
    (sub_nonneg.mpr hq.2) hq.1 (by ring : 1-q+q=1)
  simp only [smul_eq_mul] at H
  rw [show (1-q)*(t+r₀)+q*(t+r₁) = t+mix q r₀ r₁ by unfold mix; ring] at H
  norm_num [G, mix, Lomax.avg, logData, Fin.sum_univ_succ] at H ⊢
  nlinarith only [H]

/-- An affine lower bound for the trial profile comes from the softplus
chord in the deformation parameter and a supporting line to the negative logarithm. -/
theorem trial_line {r₀ r₁ t g₀ g₁ g T₀ T₁ : ℝ} (hr : r₀ < r₁) (hg : 0 < g)
    (h₀ : G r₀ t ≤ g₀) (h₁ : G r₁ t ≤ g₁)
    (hT₀ : T₀ ≤ t-log g+1-(1+1/g)*g₀) (hT₁ : T₁ ≤ t-log g+1-(1+1/g)*g₁) :
    ∀ r ∈ Icc r₀ r₁, mix ((r-r₀)/(r₁-r₀)) T₀ T₁ ≤ t-log (G r t)-G r t := by
  intro r hr'
  let q := (r-r₀)/(r₁-r₀)
  have hq := fraction_mem hr hr'
  have hG := G_convex r₀ r₁ t q hq
  rw [mix_fraction hr r] at hG
  have HU : G r t ≤ mix q g₀ g₁ := by
    apply hG.trans
    unfold mix
    linarith only [mul_le_mul_of_nonneg_left h₀ (sub_nonneg.mpr hq.2),
      mul_le_mul_of_nonneg_left h₁ hq.1]
  have H := log_le_sub_one_of_pos (div_pos (G_pos r t) hg)
  rw [log_div (G_pos r t).ne' hg.ne'] at H
  have HU' := mul_le_mul_of_nonneg_left HU (show 0 ≤ 1+1/g by positivity)
  have ht₀ := mul_le_mul_of_nonneg_left hT₀ (sub_nonneg.mpr hq.2)
  have ht₁ := mul_le_mul_of_nonneg_left hT₁ hq.1
  change (1-q)*T₀ ≤ (1-q)*(t-log g+1-(1+1/g)*g₀) at ht₀
  change q*T₁ ≤ q*(t-log g+1-(1+1/g)*g₁) at ht₁
  change mix q T₀ T₁ ≤ _
  unfold mix at HU' ⊢
  simp only [div_eq_mul_inv, one_mul] at H HU' ht₀ ht₁
  nlinarith only [H,HU',ht₀,ht₁]

private theorem chord_lt {q x₀ x₁ y₀ y₁ z₀ z₁ : ℝ}
    (hq : q ∈ Icc (0 : ℝ) 1) (hx₀ : 0 < x₀) (hx₁ : 0 < x₁)
    (h₀ : y₀-log x₀-x₀ < z₀) (h₁ : y₁-log x₁-x₁ < z₁) :
    0 < mix q x₀ x₁ ∧ mix q y₀ y₁ - log (mix q x₀ x₁) - mix q x₀ x₁ < mix q z₀ z₁ := by
  have hp : 0 < mix q x₀ x₁ := by
    simpa [mix] using (mix_lt hq hx₀ hx₁)
  have H := strictConcaveOn_log_Ioi.concaveOn.2 (show x₀ ∈ Ioi 0 from hx₀)
    (show x₁ ∈ Ioi 0 from hx₁) (sub_nonneg.mpr hq.2) hq.1 (by ring : 1-q+q=1)
  simp only [smul_eq_mul] at H
  have hK := mix_lt hq h₀ h₁
  unfold mix at hK ⊢
  exact ⟨hp, by nlinarith only [H,hK]⟩

/-- Strict corner comparisons certify the entire closed rectangle. -/
theorem rectangle_loses {r₀ r₁ t₀ t₁ rc tc a s v W T₀ T₁ : ℝ}
    (hr : r₀ < r₁) (ht : t₀ < t₁)
    (hG : ∀ r t, a+s*(t-tc)+v*(r-rc) ≤ G r t)
    (hW : ∀ r ∈ Icc r₀ r₁, mix ((r-r₀)/(r₁-r₀)) T₀ T₁ ≤ W-log (G r W)-G r W)
    (h₀₀ : let x := a+s*(t₀-tc)+v*(r₀-rc); 0 < x ∧ t₀-log x-x < T₀)
    (h₀₁ : let x := a+s*(t₁-tc)+v*(r₀-rc); 0 < x ∧ t₁-log x-x < T₀)
    (h₁₀ : let x := a+s*(t₀-tc)+v*(r₁-rc); 0 < x ∧ t₀-log x-x < T₁)
    (h₁₁ : let x := a+s*(t₁-tc)+v*(r₁-rc); 0 < x ∧ t₁-log x-x < T₁) :
    ∀ r ∈ Icc r₀ r₁, ∀ t ∈ Icc t₀ t₁, profile r t < profile r W := by
  intro r hr' t ht'
  let x (r t : ℝ) := a+s*(t-tc)+v*(r-rc)
  let q := (r-r₀)/(r₁-r₀)
  let z := (t-t₀)/(t₁-t₀)
  have hq := fraction_mem hr hr'
  have hz := fraction_mem ht ht'
  have hre : mix q r₀ r₁ = r := mix_fraction hr r
  have hte : mix z t₀ t₁ = t := mix_fraction ht t
  have hrx (b : ℝ) : mix q (x r₀ b) (x r₁ b) = x r b := by
    unfold mix at hre
    unfold x mix
    linear_combination v*hre
  have htx : mix z (x r t₀) (x r t₁) = x r t := by
    unfold mix at hte
    unfold x mix
    linear_combination s*hte
  have h0 : 0 < x r t₀ ∧ t₀-log (x r t₀)-x r t₀ < mix q T₀ T₁ := by
    have h := chord_lt hq h₀₀.1 h₁₀.1 h₀₀.2 h₁₀.2
    change 0 < mix q (x r₀ t₀) (x r₁ t₀) ∧ mix q t₀ t₀ -
      log (mix q (x r₀ t₀) (x r₁ t₀))-mix q (x r₀ t₀) (x r₁ t₀) < _ at h
    simpa only [hrx, show mix q t₀ t₀ = t₀ by unfold mix; ring] using h
  have h1 : 0 < x r t₁ ∧ t₁-log (x r t₁)-x r t₁ < mix q T₀ T₁ := by
    have h := chord_lt hq h₀₁.1 h₁₁.1 h₀₁.2 h₁₁.2
    change 0 < mix q (x r₀ t₁) (x r₁ t₁) ∧ mix q t₁ t₁ -
      log (mix q (x r₀ t₁) (x r₁ t₁))-mix q (x r₀ t₁) (x r₁ t₁) < _ at h
    simpa only [hrx, show mix q t₁ t₁ = t₁ by unfold mix; ring] using h
  have hl := chord_lt hz h0.1 h1.1 h0.2 h1.2
  rw [htx,hte,show mix z (mix q T₀ T₁) (mix q T₀ T₁) = mix q T₀ T₁ by unfold mix; ring] at hl
  have hu := hG r t
  change x r t ≤ G r t at hu
  have hlog := log_le_log hl.1 hu
  have hw := hW r hr'
  change mix q T₀ T₁ ≤ _ at hw
  unfold profile
  linarith only [hl.2,hu,hlog,hw]

end

end UnivariateML.BW1HeldRect

end
