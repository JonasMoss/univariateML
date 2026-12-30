module

public import Asymptotics.Families.GandhSkewCompact
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Tukey likelihood with scale and skew free and a positive fixed tail

Translate observations by the held median. Reflection reduces the analysis
to nonnegative skew. For an oriented observation `y`, `central` is the gain
at median collapse in units of the fixed tail h. The contribution `edge`
describes a spike at distance c on the opposite side. Their sums are
differences of multiplicities, with the median count weighted by h.

## Deviations

These definitions use h strictly positive. With h zero the support and
the attainment problem are different. Gaussian normalizing constants are
omitted throughout, as in the other Tukey log likelihoods.
-/

@[expose] public section

open Real Set Filter Topology UnivariateML GQuantile
open UnivariateML.Gandh UnivariateML.GandhTail UnivariateML.GandhSkew

namespace Asymptotics.GandhScaleSkew

noncomputable section

variable {n : ℕ} {h v y σ z r c : ℝ}

def W (h z : ℝ) := exp (h * (z^2/2))
def F (h v σ : ℝ) := forward (shape v) 0 σ h
def J (h v σ : ℝ) := jac (shape v) σ h
def Z (h y v σ : ℝ) := Function.invFun (F h v σ) y
def L (h y v σ : ℝ) := score (shape v) σ h (Z h y v σ)
def total (h : ℝ) (x : Fin n → ℝ) (v σ : ℝ) := ∑ i, L h (x i) v σ

def central (h y : ℝ) : ℝ := if y = 0 then h else if y < 0 then -1 else 0

def edge (c y : ℝ) : ℝ := if y = -c then 1 else if -c < y then -1 else 0

structure Pass (h : ℝ) (x : Fin n → ℝ) : Prop where
  median : ∑ i, central h (x i) ≤ 0
  spike : ∀ c : ℝ, 0 < c → ∑ i, edge c (x i) ≤ 0

def Safe (h : ℝ) (x : Fin n → ℝ) := Pass h x ∧ Pass h (-x)

theorem wpos (h z : ℝ) : 0 < W h z := exp_pos _

theorem wge (hh : 0 < h) (z : ℝ) : 1 ≤ W h z := one_le_exp_iff.mpr (by positivity)

theorem evaluate (hh : 0 < h) (hs : 0 < σ) (v y : ℝ) :
    F h v σ (Z h y v σ) = y :=
  Function.invFun_eq (show y ∈ range (F h v σ) from inverse_exists y 0 v hs hh)

theorem inject (hh : 0 < h) (hs : 0 < σ) (hv : F h v σ z = y) :
    Z h y v σ = z :=
  (increasing v 0 hs hh.le).injective ((evaluate hh hs v y).trans hv.symm)

theorem log_at (hh : 0 < h) (hs : 0 < σ) (hz : F h v σ z = y) :
    L h y v σ = -z^2/2 - log (J h v σ z) := by
  rw [L, inject hh hs hz]
  rfl

theorem center (hh : 0 < h) (hs : 0 < σ) (v : ℝ) : L h 0 v σ = -log σ := by
  have hz : F h v σ 0 = 0 := by simp [F, forward, shape, Gandh.base]
  simp [log_at hh hs hz, J, jac, shape]

theorem identity (hz : F h v σ z = y) : σ * W h z * exp (v*z) = σ * W h z + v*y := by
  simpa only [sub_zero, W, shape] using
    skew_identity (show forward (shape v) 0 σ h z = y from hz)

theorem jacobian (hz : F h v σ z = y) :
    J h v σ z = σ * W h z * exp (v*z) + h*z*y := by
  change 0 + σ * W h z * Gandh.base v z = y at hz
  change σ * W h z * (exp (v*z) + h*(z * Gandh.base v z)) = _
  rw [← hz]
  ring

theorem jpos (hh : 0 < h) (hs : 0 < σ) (v z : ℝ) : 0 < J h v σ z :=
  (regular v).positive hs hh.le z

theorem jbound (hh : 0 < h) (hs : 0 < σ) (hz : F h v σ z = y) :
    σ + v*y ≤ J h v σ z := by
  apply le_trans _ (jac_floor v z hs hh.le)
  change _ ≤ σ * W h z * exp (v*z)
  rw [identity hz]
  exact add_le_add_left (le_mul_of_one_le_right hs.le (wge hh z)) _

theorem jtail (hs : 0 < σ) (hz : F h v σ z = y) :
    h * |y| * |z| ≤ J h v σ z := by
  simpa only [sub_zero, J] using tail_part hs (show forward (shape v) 0 σ h z = y from hz)

theorem flip (hh : 0 < h) (hs : 0 < σ) (v y : ℝ) :
    L h (-y) (-v) σ = L h y v σ := by
  let z := Z h y v σ
  have hz : F h v σ z = y := evaluate hh hs v y
  have hm : F h (-v) σ (-z) = -y := by
    rw [← hz]
    by_cases hv : v = 0
    · simp [hv, F, forward, shape, Gandh.base]
    simp [F, forward, shape, Gandh.base, hv, div_neg]
  rw [log_at hh hs hm, log_at hh hs hz, jacobian hm, jacobian hz]
  simp [W]

theorem total_flip (hh : 0 < h) (hs : 0 < σ) (v : ℝ) (x : Fin n → ℝ) :
    total h (-x) (-v) σ = total h x v σ :=
  Finset.sum_congr rfl fun _ _ ↦ flip hh hs _ _

theorem scaled_eq (hv : 0 < v) (hz : F h v (v * r) z = y) :
    r * W h z * exp (v*z) = r * W h z + y := by
  apply mul_left_cancel₀ hv.ne'
  linarith only [identity hz]

theorem scaled_jac (hz : F h v (v * r) z = y) :
    J h v (v * r) z = v * (r * W h z + y) + h*z*y := by
  rw [jacobian hz, identity hz]
  ring

theorem neg_side (hh : 0 < h) (hs : 0 < σ) (hz : F h v σ z = y) (hy : y < 0) :
    z < 0 := by
  apply (increasing v 0 hs hh.le).lt_iff_lt.mp
  change F h v σ z < F h v σ 0
  simpa [hz, show F h v σ 0 = 0 by simp [F, forward, shape, Gandh.base]] using hy

theorem pos_side (hh : 0 < h) (hs : 0 < σ) (hz : F h v σ z = y) (hy : 0 < y) :
    0 < z := by
  apply (increasing v 0 hs hh.le).lt_iff_lt.mp
  change F h v σ 0 < F h v σ z
  simpa [hz, show F h v σ 0 = 0 by simp [F, forward, shape, Gandh.base]] using hy

theorem cover (hv : 0 < v) (hr : 0 < r) (hz : F h v (v * r) z = y) (hy : y < 0) :
    |y| < r * W h z := by
  rw [abs_of_neg hy]
  linarith [scaled_eq hv hz, mul_pos (mul_pos hr (wpos h z)) (exp_pos (v*z))]

theorem gap (hh : 0 < h) (hv : 0 < v) (hr : 0 < r) (hz : F h v (v * r) z = y)
    (hy : y < 0) {d : ℝ} (_hd : 0 < d) (he : r * W h d ≤ |y|) :
    d < |z| := by
  by_contra! hb
  apply (cover hv hr hz hy).not_ge
  apply le_trans _ he
  have hw : W h z ≤ W h d := by
    unfold W
    rw [← sq_abs z]
    gcongr
  exact mul_le_mul_of_nonneg_left hw hr.le

/-- Every passing orientation has a nonnegative displacement. If all
observations were negative, the closest one would be a profitable spike. -/
theorem Pass.side {x : Fin n → ℝ} (hp : Pass h x) (hn : 0 < n) :
    ∃ i, 0 ≤ x i := by
  by_contra! he
  let _ : Nonempty (Fin n) := ⟨⟨0, hn⟩⟩
  obtain ⟨j, _, hj⟩ := Finset.exists_max_image Finset.univ x Finset.univ_nonempty
  apply (hp.spike (-(x j)) (neg_pos.mpr (he j))).not_gt
  refine Finset.sum_pos' (fun i _ ↦ ?_) ⟨j, Finset.mem_univ _, ?_⟩
  · simp [edge, not_lt.mpr (hj i (Finset.mem_univ _))]
    split <;> norm_num
  · simp [edge]

theorem Safe.off_center {x : Fin n → ℝ} (hp : Safe h x) (hn : 0 < n) (hh : 0 < h) :
    ∃ i, x i ≠ 0 := by
  by_contra! he
  apply (mul_pos (by exact_mod_cast hn : (0 : ℝ) < n) hh).not_ge
  simpa [central, he] using hp.1.median

theorem log_density (hh : 0 < h) (hs : 0 < σ) (m x v : ℝ) :
    GandhSkew.f x (((m, σ), h), v) = exp (L h (x-m) v σ) := by
  let z := Z h (x-m) v σ
  have he : GandhTail.Q v ((m, σ), h) z = x := by
    have hz := evaluate hh hs v (x-m)
    change 0 + σ * W h z * Gandh.base v z = x-m at hz
    change m + σ * W h z * Gandh.base v z = x
    linarith
  have hp : ((m, σ), h) ∈ GandhTail.D := ⟨hs, hh.le⟩
  unfold GandhSkew.f
  exact (congrArg (fun u ↦ GandhTail.pdf v u ((m, σ), h)) he.symm).trans
    (GandhTail.pdf_eq hp v z)

theorem log_product (hh : 0 < h) (hs : 0 < σ) (m v : ℝ) (x : Fin n → ℝ) :
    GandhSkew.likelihood n x (((m, σ), h), v) =
      exp (total h (fun i ↦ x i - m) v σ) := by
  simp only [GandhSkew.likelihood, log_density hh hs, total, Real.exp_sum]

end
end Asymptotics.GandhScaleSkew
end
