module

public import Asymptotics.Families.GB2SmallPower
import all Asymptotics.Special.Binet
import all UnivariateML.Family.GBTGB2
import Mathlib.Analysis.Calculus.MeanValue

set_option linter.style.header false

/-! # The GB2 modal normalizer at the lognormal corner

Use the reciprocal shapes rather than the diverging physical shapes.
Their sum is exactly four times the squared chart radius. In a comparison
at fixed skew the change in each reciprocal shape is at most three
times the change in height. Thus the remainder in the modal normalizer
stays small even after division by the distance to the gamma face.

## Deviations

This concerns the value at the mode in log observation coordinates.
The sample-dependent loss away from the mode is separate.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.GB2Normal
open GB2 Binet
noncomputable section

def radius (x h : ℝ) := √(x^2 + h)
def invShape (x h : ℝ) := 2 * radius x h * (radius x h - x)
def cost (x h : ℝ) := seam (invShape x h) + seam (invShape (-x) h) - seam h
def residual (x h : ℝ) := cost x h - (x^2 / 3 + h / 4)

variable {x h : ℝ}

@[simp] theorem radius_neg (x h : ℝ) : radius (-x) h = radius x h := by
  simp [radius]

theorem radius_sq (x : ℝ) (hh : 0 ≤ h) : radius x h ^ 2 = x^2 + h :=
  sq_sqrt (by positivity)

theorem radius_le (x : ℝ) (hh : 0 ≤ h) : |x| ≤ radius x h := by
  rw [← Real.sqrt_sq_eq_abs]
  exact Real.sqrt_le_sqrt (le_add_of_nonneg_right hh)

theorem invShape_nonneg (x : ℝ) (hh : 0 ≤ h) : 0 ≤ invShape x h :=
  mul_nonneg (mul_nonneg (by norm_num) (sqrt_nonneg _))
    (sub_nonneg.mpr ((le_abs_self x).trans (radius_le x hh)))

theorem invShape_pos (x : ℝ) (hh : 0 < h) : 0 < invShape x h := by
  have h1 : |x| < radius x h := by
    rw [← Real.sqrt_sq_eq_abs]
    exact Real.sqrt_lt_sqrt (sq_nonneg x) (by linarith)
  exact mul_pos (mul_pos (by norm_num) ((abs_nonneg x).trans_lt h1))
    (sub_pos.mpr ((le_abs_self x).trans_lt h1))

theorem invShape_sum (x : ℝ) (hh : 0 ≤ h) :
    invShape x h + invShape (-x) h = 4 * (x^2 + h) := by
  simp only [invShape,radius_neg]
  nlinarith only [radius_sq x hh]

theorem invShape_mul (x : ℝ) (hh : 0 ≤ h) :
    invShape x h * invShape (-x) h = 4 * (x^2 + h) * h := by
  simp only [invShape,radius_neg]
  calc
    _ = 4 * radius x h ^ 2 * (radius x h ^ 2 - x^2) := by ring
    _ = _ := by rw [radius_sq x hh]; ring

theorem invShape_move (x : ℝ) (hh : 0 ≤ h) :
    |invShape x h - invShape x 0| ≤ 3*h := by
  have h0 : radius x 0 = |x| := by simp [radius,Real.sqrt_sq_eq_abs]
  have hr := radius_le x hh
  have he : (radius x h - |x|) * (radius x h + |x|) = h := by
    nlinarith only [radius_sq x hh,sq_abs x]
  have hu : |2*x*(radius x h - |x|)| ≤ h := by
    rw [abs_mul,abs_mul,abs_of_nonneg (sub_nonneg.mpr hr),abs_of_pos (by norm_num : (0:ℝ)<2)]
    nlinarith only [he,sq_nonneg (radius x h - |x|)]
  rw [invShape,invShape,h0]
  apply abs_le.mpr
  constructor <;> nlinarith only [radius_sq x hh,sq_abs x,(abs_le.mp hu).1,(abs_le.mp hu).2,hh]

private def rem (a : ℝ) := seam a - a/12

private theorem residual_eq (x : ℝ) (hh : 0 ≤ h) :
    residual x h = rem (invShape x h) + rem (invShape (-x) h) - rem h := by
  unfold residual cost rem
  linarith only [invShape_sum x hh]

theorem residual_cubic :
    ∃ C : ℝ, 0 ≤ C ∧ ∀ x h : ℝ, 0 ≤ h → |residual x h| ≤ C * (x^2 + h)^3 := by
  obtain ⟨C,hC,H⟩ := seam_cubic_bound
  refine ⟨129*C,by positivity,fun x h hh ↦ ?_⟩
  have ha := invShape_nonneg x hh
  have hb := invShape_nonneg (-x) hh
  have hs := invShape_sum x hh
  have hd (t : ℝ) (ht : 0 ≤ t) (hu : t ≤ 4*(x^2+h)) :
      |rem t| ≤ C * (4*(x^2+h))^3 := (H t ht).trans (by gcongr)
  have he : |rem h| ≤ C*(x^2+h)^3 := (H h hh).trans (by gcongr; nlinarith)
  rw [residual_eq x hh]
  refine (abs_sub _ _).trans ((add_le_add (abs_add_le _ _) he).trans ?_)
  linarith only [hd _ ha (by linarith),hd _ hb (by linarith)]

private theorem rem_move {ε : ℝ} (he : 0 < ε) :
    ∃ δ > (0:ℝ), ∀ R a b : ℝ, R < δ → a ∈ Icc 0 R → b ∈ Icc 0 R →
      |rem a - rem b| ≤ ε * R * |a-b| := by
  obtain ⟨δ,hd,H⟩ := Metric.eventually_nhds_iff.mp
    ((hasDerivAt_iff_isLittleO.mp seam_second).def he)
  refine ⟨δ,hd,fun R a b hr ha hb ↦ ?_⟩
  have D (t : ℝ) : HasDerivAt rem (deriv seam t - 1/12) t := by
    have hs : HasDerivAt seam (deriv seam t) t := by
      rw [seam_derivative]; exact seam_hasDeriv t
    exact hs.sub ((hasDerivAt_id' t).div_const 12)
  have B (t : ℝ) (ht : t ∈ Icc 0 R) : ‖deriv rem t‖ ≤ ε * R := by
    have h := H (y := t) (by simpa [Real.dist_eq,abs_of_nonneg ht.1] using ht.2.trans_lt hr)
    rw [(D t).deriv]
    simp only [seam_first.deriv,smul_zero,sub_zero,Real.norm_of_nonneg ht.1] at h
    exact h.trans (mul_le_mul_of_nonneg_left ht.2 he.le)
  exact Convex.norm_image_sub_le_of_norm_deriv_le (fun t _ ↦ (D t).differentiableAt) B
    (convex_Icc _ _) hb ha

/-- The cost error in a retraction is little-o of height times squared
radius, uniformly over all ratios of the beta shapes. -/
theorem residual_retract {ε : ℝ} (he : 0 < ε) :
    ∃ δ > (0:ℝ), ∀ x h : ℝ, 0 ≤ h → x^2+h < δ →
      |residual x h - residual x 0| ≤ ε * (x^2+h) * h := by
  obtain ⟨δ,hd,H⟩ := rem_move (show 0 < ε/28 by positivity)
  refine ⟨δ/4,by positivity,fun x h hh hr ↦ ?_⟩
  let R := 4*(x^2+h)
  have hR : R < δ := by unfold R; linarith
  have hR0 : 0 ≤ R := by unfold R; positivity
  have h1 := invShape_sum x hh
  have h2 := invShape_sum x le_rfl
  have h3 := invShape_nonneg x hh
  have h4 := invShape_nonneg (-x) hh
  have h5 := invShape_nonneg x le_rfl
  have h6 := invShape_nonneg (-x) le_rfl
  have B (y : ℝ) (ha : invShape y h ≤ R) (hb : invShape y 0 ≤ R) :
      |rem (invShape y h) - rem (invShape y 0)| ≤ ε/28*R*(3*h) :=
    (H R _ _ hR ⟨invShape_nonneg y hh,ha⟩ ⟨invShape_nonneg y le_rfl,hb⟩).trans
      (mul_le_mul_of_nonneg_left (invShape_move y hh) (by positivity))
  have A := abs_le.mp (B x (by unfold R; linarith) (by unfold R; linarith))
  have D := abs_le.mp (B (-x) (by unfold R; linarith) (by unfold R; linarith))
  have E := H R h 0 hR ⟨hh,by unfold R; nlinarith⟩ ⟨le_rfl,hR0⟩
  rw [sub_zero,abs_of_nonneg hh,abs_le] at E
  rw [residual_eq x hh,residual_eq x le_rfl,abs_le]
  unfold R at A D E
  constructor <;> linarith only [A.1,A.2,D.1,D.2,E.1,E.2]

end
end Asymptotics.GB2Normal
end
