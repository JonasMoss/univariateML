module

public import Asymptotics.Families.NIGNormalScaled
import Mathlib.Tactic

set_option linter.style.header false

/-! # Deterministic decision in the normal tangent cone

A quadratic approximation controls the error of every maximizer.
To decide exact attainment at negative inward score one needs more
than norm convergence. Use a short chord in the efficient direction
through the nuisance coordinates of the candidate.

## Deviations

The sign comparison requires a margin from zero. The approximation and
chord bounds are hypotheses on a fixed ball.
-/

@[expose] public section
open Real Set Filter Topology RealInnerProductSpace
namespace Asymptotics.NIGNormalFit
open NIGNormalDecision NIGBoundaryNormalInformation

private theorem transverse {m : Mask} {b : V} (ht : tangent m b) (hb : b 3 = 0) :
    bil b (direction m) = 0 := by
  cases m with
  | free => simp [bil,direction,hb]
  | location k =>
    change b 2 = k*b 3 at ht
    simp [bil,direction,ht,hb]
  | both k =>
    simp only [tangent] at ht
    have hp : 0 < 1+2*k^2 := by positivity
    simp [bil,direction,ht.1,ht.2,hb]
    field_simp
    ring

theorem objective_line {m : Mask} {b : V} (ht : tangent m b) (hb : b 3 = 0)
    (z : V) (t : ℝ) :
    objective z (b + t • direction m) - objective z b =
      t * inward m z - t^2 * info m / 2 := by
  have he (w : V) : bil (b+t • w) (b+t • w) =
      bil b b + 2*t*bil b w + t^2*bil w w := by
    simp only [bil,PiLp.add_apply,PiLp.smul_apply,smul_eq_mul]
    ring
  rw [objective,objective,he,transverse ht hb,direction_info,inner_add_right,
    real_inner_smul_right,inward,real_inner_comm (direction m)]
  ring

def Good (m : Mask) (F : V → ℝ) (z : V) (Q ε : ℝ) : Prop :=
  ∀ v ∈ cone m, ‖v‖ ≤ Q → |F v - objective z v| ≤ ε

def Chord (m : Mask) (F : V → ℝ) (Q C : ℝ) : Prop :=
  ∀ (v : V) (a d : ℝ), ‖v‖ ≤ Q → v 3 = 0 → 0 < a → a ≤ d → d ≤ 1 →
    let L := fun t : ℝ ↦ F (v + t • direction m)
    d * (L a - L 0) ≤ a * (L d - L 0 + C * d^2)

variable {m : Mask} {F : V → ℝ} {z v : V} {Q C a ε ρ : ℝ}

theorem near_fit (hv : v ∈ cone m) (hr : ‖v‖ ≤ Q) (hz : ‖fit m z‖ ≤ Q)
    (hm : F (fit m z) ≤ F v) (hg : Good m F z Q ε)
    (hp : 0 < ρ) (he : ε ≤ curvature * ρ ^ 2 / 8) :
    ‖v-fit m z‖ < ρ ∧ |F v - objective z (fit m z)| ≤ ε := by
  have hx := abs_le.mp (hg _ hv hr)
  have hy := abs_le.mp (hg _ (fit_mem m z) hz)
  have hb := separation m z hv
  have hu := curved (v-fit m z)
  have hk := curvature_pos
  constructor
  · by_contra! h
    have hs := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hp.le h 2) hk.le
    linarith only [hs,hm,hb,hu,hx.2,hy.1,he,mul_pos hk (sq_pos_of_pos hp)]
  · rw [abs_le]
    constructor <;> linarith only [hx.2,hy.1,hm,hb,hu,mul_nonneg hk.le (sq_nonneg ‖v-fit m z‖)]

private theorem reject {d : ℝ} (ha : 0 < a) (hd : 0 < d) (hd1 : d ≤ 1)
    (hdC : C * d ≤ a / 4) (he : ε ≤ a * d / 8) (hz : inward m z ≤ -a)
    (hg : Good m F z Q ε) (hc : Chord m F Q C)
    (hv : v ∈ cone m) (hr : ‖v‖ + 2 * ‖direction m‖ ≤ Q)
    (hm : ∀ w : V, ‖w‖ ≤ Q → 0 ≤ w 3 → F w ≤ F v)
    (hvd : v 3 ≤ d) : v 3 = 0 := by
  by_contra hn
  have hp := lt_of_le_of_ne hv.2 (Ne.symm hn)
  let b := v + (-v 3) • direction m
  have hb : b 3 = 0 := by simp [b,direction_last]
  have ht := along hv.1 (-v 3)
  have hr' : ‖b‖ + ‖direction m‖ ≤ Q := by
    have hl := norm_add_le v ((-v 3) • direction m)
    rw [norm_smul,Real.norm_eq_abs,abs_neg,abs_of_pos hp] at hl
    unfold b
    linarith only [hr,hl,mul_le_of_le_one_left (norm_nonneg (direction m)) (hvd.trans hd1)]
  have hq : ‖b‖ ≤ Q := by linarith only [hr',norm_nonneg (direction m)]
  have hq' : ‖b + d • direction m‖ ≤ Q := by
    apply (norm_add_le _ _).trans
    rw [norm_smul,Real.norm_eq_abs,abs_of_pos hd]
    exact (add_le_add_right (mul_le_of_le_one_left (norm_nonneg _) hd1) _).trans hr'
  have h0 := (abs_le.mp (hg b ⟨ht,hb.ge⟩ hq)).1
  have h1 := (abs_le.mp (hg (b + d • direction m) ⟨along ht d,by
    simp only [PiLp.add_apply,hb,PiLp.smul_apply,direction_last,smul_eq_mul,mul_one,zero_add]
    exact hd.le⟩ hq')).2
  have hneg : F (b + d • direction m) - F b + C*d^2 < 0 := by
    have hi := mul_pos (sq_pos_of_pos hd) (info_pos m)
    linarith only [h0,h1,objective_line ht hb z d,hi,he,mul_pos ha hd,
      mul_le_mul_of_nonneg_left hz hd.le,mul_le_mul_of_nonneg_right hdC hd.le]
  have hch := hc b _ _ hq hb hp hvd hd1
  have heq : b + v 3 • direction m = v := by simp [b,add_assoc]
  simp only [heq,zero_smul,add_zero] at hch
  exact (mul_neg_of_pos_of_neg hp hneg).not_ge
    ((mul_nonneg hd.le (sub_nonneg.mpr (hm b hq hb.ge))).trans hch)

theorem decision_tolerance (m : Mask) (ha : 0 < a) (hC : 0 < C) {η : ℝ} (hη : 0 < η) :
    ∃ ε > 0, ε ≤ η ∧ ∀ (F : V → ℝ) (z v : V) (Q : ℝ),
      a ≤ |inward m z| → ‖fit m z‖ ≤ Q → v ∈ cone m → ‖v‖ + 2 * ‖direction m‖ ≤ Q →
      Good m F z Q ε → Chord m F Q C →
      (∀ w : V, ‖w‖ ≤ Q → 0 ≤ w 3 → F w ≤ F v) →
      ‖v-fit m z‖ < η ∧ |F v - objective z (fit m z)| ≤ η ∧
        (0 < v 3 ↔ 0 < inward m z) := by
  let d := min 1 (a/4/C)
  have hd : 0 < d := by unfold d; positivity
  have hi := info_pos m
  let r := min η (min d (a / info m))
  have hr : 0 < r := by unfold r; positivity
  have hk := curvature_pos
  refine ⟨min η (min (a*d/8) (curvature*r^2/8)),by positivity,min_le_left _ _,?_⟩
  intro F z v Q hz hq hv hb hg hc hm
  obtain ⟨hl,hu⟩ := near_fit hv (by linarith [norm_nonneg (direction m)]) hq
    (hm _ hq (fit_mem m z).2) hg hr ((min_le_right _ _).trans (min_le_right _ _))
  have h3 : |v 3 - fit m z 3| < r := (PiLp.norm_apply_le (v-fit m z) 3).trans_lt hl
  refine ⟨hl.trans_le (min_le_left _ _),hu.trans (min_le_left _ _),?_⟩
  rcases le_abs.mp hz with h | h
  · have hf : a/info m ≤ fit m z 3 := by
      rw [fit_height,height]
      exact div_le_div_of_nonneg_right (h.trans (le_max_left _ _)) hi.le
    have hi' := h3.trans_le ((min_le_right _ _).trans (min_le_right _ _))
    exact iff_of_true (by linarith only [(abs_lt.mp hi').1,hf]) (ha.trans_le h)
  · have hz' : inward m z ≤ -a := by linarith
    have h0 : fit m z 3 = 0 := by
      rw [fit_height,height,max_eq_right (by linarith),zero_div]
    have hvd : v 3 ≤ d := by
      rw [h0,sub_zero,abs_of_nonneg hv.2] at h3
      exact h3.le.trans ((min_le_right _ _).trans (min_le_left _ _))
    have he := reject ha hd (min_le_left _ _)
      (by rw [mul_comm]; exact (le_div_iff₀ hC).mp (min_le_right _ _))
      ((min_le_right _ _).trans (min_le_left _ _)) hz' hg hc hv hb hm hvd
    simp [he,show ¬0 < inward m z by linarith]

end Asymptotics.NIGNormalFit
