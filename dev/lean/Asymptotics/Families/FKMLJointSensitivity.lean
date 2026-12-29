module

public import Asymptotics.Families.FKMLJointScore
import all Asymptotics.Families.FKMLJointScore
import Mathlib.Tactic

set_option linter.style.header false

/-! # Sensitivity of the fixed-endpoint FKML shape score

Write the curvature contribution as a difference of products of bounded
Jacobian shares with the numerator divided by the corresponding endpoint
power. A common directional estimate then controls quantile and shape
derivatives, including at probabilities arbitrarily close to either edge.

## Deviations

Both shape parameters lie in the open interval (1/3, 1). These are
bounds on the partial derivatives at fixed probability or fixed shapes.
-/

public section
noncomputable section
open Real Set Filter Topology Asymptotics.FKMLFractional

namespace Asymptotics.FKMLJoint
namespace Sensitivity

variable {z w a b A B m H L K : ℝ} {f g x y t r : ℝ → ℝ}

/-- Bound on a derivative after multiplying by the direction scale. -/
private structure D (z w : ℝ) (f : ℝ → ℝ) (A : ℝ) : Prop where
  diff : DifferentiableAt ℝ f z
  le : |deriv f z| * w ≤ A

private theorem D.mono (hf : D z w f A) (h : A ≤ B) : D z w f B :=
  ⟨hf.diff,hf.le.trans h⟩

private theorem D.add (hf : D z w f A) (hg : D z w g B) (hw : 0 ≤ w) :
    D z w (fun s ↦ f s + g s) (A + B) := by
  refine ⟨hf.diff.add hg.diff,?_⟩
  rw [(hf.diff.hasDerivAt.fun_add hg.diff.hasDerivAt).deriv]
  exact (mul_le_mul_of_nonneg_right (abs_add_le _ _) hw).trans
    (by rw [add_mul]; exact add_le_add hf.le hg.le)

private theorem D.sub (hf : D z w f A) (hg : D z w g B) (hw : 0 ≤ w) :
    D z w (fun s ↦ f s - g s) (A + B) := by
  refine ⟨hf.diff.sub hg.diff,?_⟩
  rw [(hf.diff.hasDerivAt.fun_sub hg.diff.hasDerivAt).deriv]
  exact (mul_le_mul_of_nonneg_right (abs_sub _ _) hw).trans
    (by rw [add_mul]; exact add_le_add hf.le hg.le)

private theorem D.mul (hf : D z w f A) (hg : D z w g B) (hw : 0 ≤ w)
    (ha : |f z| ≤ a) (hb : |g z| ≤ b) :
    D z w (fun s ↦ f s * g s) (A * b + a * B) := by
  refine ⟨hf.diff.mul hg.diff,?_⟩
  rw [(hf.diff.hasDerivAt.fun_mul hg.diff.hasDerivAt).deriv]
  refine (mul_le_mul_of_nonneg_right (abs_add_le _ _) hw).trans ?_
  rw [add_mul,abs_mul,abs_mul,mul_right_comm _ |g z|,mul_assoc |f z|]
  exact add_le_add (mul_le_mul hf.le hb (abs_nonneg _)
      ((by positivity : 0 ≤ |deriv f z| * w).trans hf.le))
    (mul_le_mul ha hg.le (by positivity) ((abs_nonneg _).trans ha))

private theorem D.div (hf : D z w f A) (hg : D z w g B) (hw : 0 ≤ w)
    (hm : 0 < g z) (ha : |f z / g z| ≤ a) (h : A + a * B ≤ b * g z) :
    D z w (fun s ↦ f s / g s) b := by
  refine ⟨hf.diff.div hg.diff hm.ne',?_⟩
  rw [(hf.diff.hasDerivAt.fun_div hg.diff.hasDerivAt hm.ne').deriv,
    show (deriv f z * g z - f z * deriv g z) / g z ^ 2 =
      (deriv f z - f z / g z * deriv g z) / g z by field_simp,
    abs_div,abs_of_pos hm,div_mul_eq_mul_div,div_le_iff₀ hm]
  refine (mul_le_mul_of_nonneg_right (abs_sub _ _) hw).trans (le_trans ?_ h)
  rw [add_mul,abs_mul,mul_assoc]
  exact add_le_add hf.le (mul_le_mul ha hg.le (by positivity) ((abs_nonneg _).trans ha))

private theorem oneD (z w : ℝ) : D z w (fun _ ↦ 1) 0 :=
  ⟨differentiableAt_const _,by simp⟩

private theorem log_power_of_lower {a b x : ℝ} (hb0 : 0 ≤ b) (hb : b ≤ 1) (ha : b ≤ a) (hx : x ∈ Ioo (0 : ℝ) 1) :
    b * (x ^ a * |log x|) ≤ 1 - x := by
  have hp := hx.1
  have h := log_le_sub_one_of_pos (rpow_pos_of_pos hp (-b))
  rw [log_rpow hp,rpow_neg hp.le] at h
  have h' := mul_le_mul_of_nonneg_left h (rpow_pos_of_pos hp b).le
  rw [mul_sub,mul_inv_cancel₀ (rpow_pos_of_pos hp _).ne'] at h'
  have hle := mul_le_mul_of_nonneg_right (rpow_le_rpow_of_exponent_ge hp hx.2.le ha)
    (abs_nonneg (log x))
  have hi := mul_le_mul_of_nonneg_left hle hb0
  rw [abs_of_nonpos (log_nonpos hp.le hx.2.le)] at hi ⊢
  linarith [self_le_rpow_of_le_one hp.le hx.2.le hb]

private theorem log_power {a x : ℝ} (ha : 1 / 2 ≤ a) (hx : x ∈ Ioo (0 : ℝ) 1) :
    x ^ a * |log x| ≤ 2 * (1 - x) := by
  linarith only [log_power_of_lower (by norm_num) (by norm_num) ha hx]

private theorem log_power_wide {a x : ℝ} (ha : 1 / 3 ≤ a) (hx : x ∈ Ioo (0 : ℝ) 1) :
    x ^ a * |log x| ≤ 3 * (1 - x) := by
  linarith only [log_power_of_lower (by norm_num) (by norm_num) ha hx]

private theorem power_deriv (hw : 0 ≤ w) (hx : 0 < x z) (ht : |t z| ≤ 1)
    (dx : D z w x (x z * a)) (dt : D z w t 1)
    (h₁ : x z ^ t z * a ≤ A)
    (h₂ : x z ^ t z * (|deriv t z| * w * |log (x z)|) ≤ B) :
    D z w (fun s ↦ x s ^ t s) (A + B) := by
  have hd := dx.diff.hasDerivAt.rpow dt.diff.hasDerivAt hx
  refine ⟨hd.differentiableAt,?_⟩
  rw [hd.deriv]
  refine (mul_le_mul_of_nonneg_right (abs_add_le _ _) hw).trans ?_
  rw [add_mul,abs_mul,abs_mul,abs_mul,abs_mul,
    abs_of_pos (rpow_pos_of_pos hx _),abs_of_pos (rpow_pos_of_pos hx _)]
  refine add_le_add ?_ (le_trans (le_of_eq (by ring)) h₂)
  rw [Real.rpow_sub_one hx.ne']
  calc
    _ = (|deriv x z| * w) * |t z| * (x z ^ t z / x z) := by ring
    _ ≤ (x z * a) * 1 * (x z ^ t z / x z) :=
      mul_le_mul_of_nonneg_right (mul_le_mul dx.le ht (abs_nonneg _)
        ((mul_nonneg (abs_nonneg _) hw).trans dx.le)) (by positivity)
    _ = x z ^ t z * a := by field_simp
    _ ≤ A := h₁

private structure Axis (z w H L K : ℝ) (x t : ℝ → ℝ) : Prop where
  hx : x z ∈ Ioo (0 : ℝ) 1
  ht : t z ∈ ShapeRange
  dx : D z w x (x z * (1 - x z))
  dt : D z w t 1
  logdir : |deriv t z| * w * |log (x z)| ≤ H
  logval : |log (x z)| ≤ L
  lower : K ≤ x z ^ t z
  cross : x z ^ t z * (1 - x z) ≤ K
  lcross : x z ^ t z * |log (x z)| ≤ 3 * H * K ∨ deriv t z = 0

private theorem Axis.jacobian (h : Axis z w H L K x t) (hw : 0 ≤ w) (hH : 1 ≤ H) :
    D z w (fun s ↦ x s ^ (t s - 1)) (2 * H * x z ^ (t z - 1)) := by
  have h₁ : D z w (fun s ↦ t s - 1) 1 :=
    (h.dt.sub (oneD z w) hw).mono (by norm_num)
  have h₂ : |deriv (fun s ↦ t s - 1) z| * w * |log (x z)| ≤ H := by
    rw [(h.dt.diff.hasDerivAt.sub_const 1).deriv]
    exact h.logdir
  have hp := rpow_pos_of_pos h.hx.1 (t z - 1)
  refine (power_deriv hw h.hx.1 (t := fun s ↦ t s - 1) ?_ h.dx h₁ le_rfl
    (mul_le_mul_of_nonneg_left h₂ hp.le)).mono ?_
  · rw [abs_le]
    constructor <;> linarith [h.ht.1,h.ht.2]
  · nlinarith only [mul_le_mul_of_nonneg_left (show 1 - x z ≤ H by linarith [h.hx.1]) hp.le]

private theorem Axis.power (h : Axis z w H L K x t) (hw : 0 ≤ w)
    (hH : 1 ≤ H) (hK : 0 < K) :
    D z w (fun s ↦ x s ^ t s) (4 * H * K) := by
  have h₂ : x z ^ t z * (|deriv t z| * w * |log (x z)|) ≤ 3 * H * K := by
    rcases h.lcross with hh | hh
    · rw [mul_left_comm]
      exact (mul_le_of_le_one_left (mul_nonneg (rpow_pos_of_pos h.hx.1 _).le
        (abs_nonneg _)) h.dt.le).trans hh
    rw [hh,abs_zero,zero_mul,zero_mul,mul_zero]
    positivity
  refine (power_deriv hw h.hx.1 ?_ h.dx h.dt h.cross h₂).mono ?_
  · rw [abs_le]
    constructor <;> linarith [h.ht.1,h.ht.2]
  nlinarith

private theorem axis (hx : x z ∈ Ioo (0 : ℝ) 1) (ht : t z ∈ ShapeRange)
    (dx : D z w x (x z * (1 - x z))) (dt : D z w t 1)
    (hH : 1 ≤ H) (hd : |log (x z)| ≤ H ∨ deriv t z = 0) (hl : |log (x z)| ≤ L)
    (hy : 1 - x z ≤ b) (hk : K = min (x z ^ t z) b) : Axis z w H L K x t := by
  have hp := hx.1
  have ht' : 0 < t z := by linarith [ht.1]
  have hu := rpow_le_one hp.le hx.2.le ht'.le
  subst K
  refine ⟨hx,ht,dx,dt,?_,hl,min_le_left _ _,le_min ?_ ?_,?_⟩
  · rcases hd with h | h
    · exact (mul_le_of_le_one_left (abs_nonneg _) dt.le).trans h
    simp [h,show 0 ≤ H by linarith]
  · exact mul_le_of_le_one_right (by positivity) (by linarith)
  · exact (mul_le_of_le_one_left (sub_nonneg.mpr hx.2.le) hu).trans hy
  rcases hd with h | h
  · left
    rcases le_total (x z ^ t z) b with e|e
    · rw [min_eq_left e,mul_comm (3*H)]
      exact mul_le_mul_of_nonneg_left (by linarith) (by positivity)
    rw [min_eq_right e]
    exact (log_power_wide ht.1.le hx).trans (by nlinarith [hx.2])
  exact Or.inr h

private theorem Axis.logD (h : Axis z w H L K x t) :
    D z w (fun s ↦ log (x s)) (1-x z) := by
  have hd := h.dx.diff.hasDerivAt.log h.hx.1.ne'
  refine ⟨hd.differentiableAt,?_⟩
  rw [hd.deriv,abs_div,abs_of_pos h.hx.1,div_mul_eq_mul_div,div_le_iff₀ h.hx.1,mul_comm]
  exact (mul_comm _ _).le.trans (h.dx.le.trans (mul_comm _ _).le)

private theorem numD (h : Axis z w H L K x t) (j : Axis z w H L K y r)
    (hw : 0 ≤ w) (hH : 1 ≤ H) (hL : 1 ≤ L) (hk : 0 < K)
    (hc : x z ^ t z + y z ^ r z - 1 ≤ K) (he : x z + y z = 1) :
    D z w (fun s ↦ (x s ^ t s + y s ^ r s - 1)/(t s+r s) - x s ^ t s * log (x s))
      (30*H*L*K) := by
  have hs : 2/3 ≤ t z + r z := by linarith [h.ht.1,j.ht.1]
  have hp := h.power hw hH hk
  have hq := j.power hw hH hk
  have hn : |(x z ^ t z + y z ^ r z - 1)/(t z+r z)| ≤ 2*K := by
    have ht : 0 < t z+r z := by linarith
    rw [abs_div,abs_of_pos ht,abs_of_nonneg (by
      linarith [self_le_rpow_of_le_one h.hx.1.le h.hx.2.le h.ht.2.le,
        self_le_rpow_of_le_one j.hx.1.le j.hx.2.le j.ht.2.le] :
        0 ≤ x z ^ t z + y z ^ r z - 1),div_le_iff₀ ht]
    nlinarith
  have hd := ((hp.add hq hw).sub (oneD z w) hw).div (h.dt.add j.dt hw) hw
    (by linarith) hn (b := 20*H*K) (by
      have hh := mul_le_mul_of_nonneg_left hs (by positivity : 0 ≤ 20*H*K)
      nlinarith [le_mul_of_one_le_left hk.le hH])
  refine (hd.sub (hp.mul h.logD hw (abs_of_pos (rpow_pos_of_pos h.hx.1 (t z))).le
    h.logval) hw).mono ?_
  linarith only [hk,h.cross,le_mul_of_one_le_left hk.le hH,
    le_mul_of_one_le_right (by positivity : 0 ≤ H*K) hL]


private def J (x t : ℝ → ℝ) (z : ℝ) := x z ^ (t z - 1)
private def S (x t g : ℝ → ℝ) (z : ℝ) := J x t z / g z
private def T (x t f g : ℝ → ℝ) (z : ℝ) :=
  f z / x z ^ t z * (1 - t z) * S x t g z * S x t g z

private theorem share (h : Axis z w H L K x t) (hw : 0 ≤ w) (hH : 1 ≤ H)
    (dg : D z w g (2 * H * g z)) (hg : J x t z ≤ g z) :
    D z w (S x t g) (4 * H) ∧ |S x t g z| ≤ 1 := by
  have hj : 0 < J x t z := rpow_pos_of_pos h.hx.1 _
  have eg := hj.trans_le hg
  have hs : |J x t z / g z| ≤ 1 := by
    rw [abs_of_pos (div_pos hj eg),div_le_iff₀ eg,one_mul]
    exact hg
  refine ⟨(h.jacobian hw hH).div dg hw eg hs ?_,hs⟩
  change 2 * H * J x t z + _ ≤ _
  linarith only [mul_le_mul_of_nonneg_left hg (by positivity : 0 ≤ H)]

private theorem term (h : Axis z w H L K x t)
    (hw : 0 ≤ w) (hH : 1 ≤ H) (hL : 1 ≤ L) (hk : 0 < K)
    (ds : D z w (S x t g) (4 * H) ∧ |S x t g z| ≤ 1)
    (df : D z w f (30 * H * L * K)) (hf : |f z| ≤ 4 * L * K) :
    D z w (T x t f g) (90*H*L) ∧ |T x t f g z| ≤ 4*L := by
  have hv : |f z / x z ^ t z| ≤ 4*L := by
    rw [abs_div,abs_of_pos (hk.trans_le h.lower),div_le_iff₀ (hk.trans_le h.lower)]
    exact hf.trans (mul_le_mul_of_nonneg_left h.lower (by positivity))
  have dd := df.div (h.power hw hH hk) hw (hk.trans_le h.lower) hv (b := 46*H*L)
    (by linarith only [mul_le_mul_of_nonneg_left h.lower (by positivity : 0 ≤ 46*H*L)])
  have ht : |1-t z| ≤ 1 := by rw [abs_le]; constructor <;> linarith [h.ht.1,h.ht.2]
  have small {a b : ℝ} (ha : |a| ≤ 4*L) (hb : |b| ≤ 1) : |a*b| ≤ 4*L := by
    rw [abs_mul]
    exact (mul_le_of_le_one_right (abs_nonneg _) hb).trans ha
  have h1 := small hv ht
  have h2 := small h1 ds.2
  refine ⟨(((dd.mul ((oneD z w).sub h.dt hw) hw hv ht).mul ds.1 hw h1 ds.2).mul
    ds.1 hw h2 ds.2).mono ?_,small h2 ds.2⟩
  nlinarith only [hL,le_mul_of_one_le_left (by positivity : 0 ≤ L) hH]


private theorem term_eq (hx : 0 < x z) :
    T x t f g z = f z * ((1-t z) * x z ^ (t z - 2)) / g z ^ 2 := by
  unfold T S J
  rw [show t z - 2 = t z - 1 - 1 by ring,rpow_sub_one hx.ne' (t z-1),rpow_sub_one hx.ne' (t z)]
  by_cases hg : g z = 0
  · simp [hg]
  field_simp

private theorem baseD (ht : t z ∈ ShapeRange) (hr : r z ∈ ShapeRange)
    (dt : D z w t 1) (dr : D z w r 1) (hw : 0 ≤ w) :
    D z w (fun s ↦ -(r s / t s / (t s + r s))) 36 := by
  have ht' : 0 < t z := by linarith [ht.1]
  have hr' : 0 < r z := by linarith [hr.1]
  have hs : 2/3 ≤ t z + r z := by linarith [ht.1,hr.1]
  have ha : |r z / t z| ≤ 3 := by
    rw [abs_of_pos (by positivity),div_le_iff₀ ht']
    linarith [hr.2,ht.1]
  have hb : |r z / t z / (t z + r z)| ≤ 5 := by
    rw [abs_div,abs_of_pos (add_pos ht' hr'),div_le_iff₀ (by positivity)]
    linarith
  have dd := (dr.div dt hw ht' ha (b := 12) (by linarith [ht.1])).div (dt.add dr hw) hw
    (by positivity) hb (b := 36) (by linarith)
  exact ⟨dd.diff.neg,by rw [dd.diff.hasDerivAt.fun_neg.deriv, abs_neg]; exact dd.le⟩

private theorem D.replace (df : D z w f A) (he : f =ᶠ[𝓝 z] g) : D z w g A :=
  ⟨he.differentiableAt_iff.mp df.diff,by rw [← he.deriv_eq]; exact df.le⟩

private theorem combine (h : Axis z w H L K x t)
    (j : Axis z w H L K (fun s ↦ 1 - x s) r) (hw : 0 ≤ w) (hH : 1 ≤ H)
    (hL : 1 + |log (x z)| ≤ L) (hk : K = min (x z ^ t z) ((1 - x z) ^ r z)) :
    D z w (fun s ↦ component (t s) (r s) (x s)) (1000*H*L) := by
  let y (s : ℝ) := 1-x s
  let g (s : ℝ) := J x t s + J y r s
  let f (s : ℝ) := numerator (t s) (r s) (x s)
  have hp := h.hx.1
  have hq : 0 < y z := j.hx.1
  have hL' : 1 ≤ L := by linarith [abs_nonneg (log (x z))]
  have hK : 0 < K := hk ▸ lt_min (rpow_pos_of_pos hp _) (rpow_pos_of_pos hq _)
  have df : D z w f (30*H*L*K) := by
    refine numD h j hw hH hL' hK ?_ (by ring)
    rw [hk]
    exact le_min (by linarith [rpow_le_one j.hx.1.le j.hx.2.le (show 0 ≤ r z by
      linarith [j.ht.1])]) (by linarith [rpow_le_one hp.le h.hx.2.le (show 0 ≤ t z by
      linarith [h.ht.1])])
  have hf : |f z| ≤ 4*L*K := by
    obtain ⟨hn,hu,hv⟩ := numerator_wide h.ht j.ht h.hx
    rw [abs_of_nonneg hn,hk]
    rcases le_total (x z ^ t z) (y z ^ r z) with e|e
    · rw [min_eq_left e]
      exact hu.trans (mul_le_mul_of_nonneg_right (by linarith) (by positivity))
    rw [min_eq_right e]
    exact hv.trans (mul_le_mul_of_nonneg_right (by linarith) (rpow_pos_of_pos hq _).le)
  have dg : D z w g (2*H*g z) := by
    unfold g J
    rw [mul_add]
    exact (h.jacobian hw hH).add (j.jacobian hw hH) hw
  have sx := share h hw hH dg (le_add_of_nonneg_right (rpow_pos_of_pos hq _).le)
  have sy := share j hw hH dg (le_add_of_nonneg_left (rpow_pos_of_pos hp _).le)
  have tx := term h hw hH hL' hK sx df hf
  have ty := term j hw hH hL' hK sy df hf
  have ht : 0 < t z := by linarith [h.ht.1]
  have hu : |(T x t f g z - T y r f g z)/t z| ≤ 24*L := by
    rw [abs_div,abs_of_pos ht,div_le_iff₀ ht]
    refine (abs_sub _ _).trans ?_
    linarith only [tx.2,ty.2,mul_le_mul_of_nonneg_right h.ht.1.le (by positivity : 0 ≤ L)]
  have dv := (tx.1.sub ty.1 hw).div h.dt hw ht hu (b := 620*H*L) (by
    linarith only [hL',mul_le_mul_of_nonneg_right h.ht.1.le (by positivity : 0 ≤ H*L),
      le_mul_of_one_le_left (by positivity : 0 ≤ L) hH])
  have dl := sx.1.mul (h.logD.mono (show 1-x z ≤ 1 by linarith)) hw sx.2 h.logval
  refine (((baseD h.ht j.ht h.dt j.dt hw).sub dl hw).add dv hw).mono
    (by linarith only [one_le_mul_of_one_le_of_one_le hH hL']) |>.replace ?_
  filter_upwards [h.dx.diff.continuousAt.eventually (Ioo_mem_nhds h.hx.1 h.hx.2)]
    with s hs
  rw [term_eq hs.1,term_eq (x := fun s ↦ 1-x s) (z := s) (sub_pos.mpr hs.2)]
  unfold component FKMLFractionalDensity.score
  simp only [S,g,J,y,f,div_eq_mul_inv,mul_inv_rev,neg_mul]
  ring


private theorem direction (hx : x z ∈ Ioo (0 : ℝ) 1) (ht : t z ∈ ShapeRange)
    (hr : r z ∈ ShapeRange) (dx : D z w x (x z * (1 - x z)))
    (dt : D z w t 1) (dr : D z w r 1) (hw : 0 ≤ w) (hH : 1 ≤ H)
    (hd : |log (x z)| ≤ H ∨ deriv t z = 0) (he : |log (1 - x z)| ≤ H ∨ deriv r z = 0) :
    D z w (fun s ↦ component (t s) (r s) (x s))
      (1000*H*(1+|log (x z)|+|log (1-x z)|)) := by
  have hy : 1 - x z ∈ Ioo (0 : ℝ) 1 := ⟨sub_pos.mpr hx.2,sub_lt_self _ hx.1⟩
  have dy : D z w (fun s ↦ 1-x s) ((1-x z)*(1-(1-x z))) := by
    refine ((oneD z w).sub dx hw).mono ?_
    exact le_of_eq (by ring)
  refine combine ?_ ?_ hw hH (by linarith [abs_nonneg (log (1-x z))]) rfl
  · exact axis hx ht dx dt hH hd (by linarith [abs_nonneg (log (1-x z))])
      (self_le_rpow_of_le_one hy.1.le hy.2.le hr.2.le) rfl
  exact axis hy hr dy dr hH he (by linarith [abs_nonneg (log (x z))])
    (by rw [sub_sub_cancel]; exact self_le_rpow_of_le_one hx.1.le hx.2.le ht.2.le) (min_comm _ _)

end Sensitivity
open Sensitivity
variable {t r p : ℝ}

private theorem quantileD (ht : t ∈ ShapeRange) (hr : r ∈ ShapeRange)
    (hp : p ∈ Ioo (0 : ℝ) 1) :
    D p (p*(1-p)) (component t r) (1000 * (1 + |log p| + |log (1-p)|)) := by
  simpa only [mul_one] using direction (x := fun s ↦ s) (t := fun _ ↦ t) (r := fun _ ↦ r)
    hp ht hr (w := p*(1-p)) ⟨differentiableAt_id,by simp⟩
    ⟨differentiableAt_const _,by simp⟩ ⟨differentiableAt_const _,by simp⟩
    (mul_nonneg hp.1.le (sub_nonneg.mpr hp.2.le)) le_rfl (.inr (by simp)) (.inr (by simp))

theorem component_quantile_diff (ht : t ∈ ShapeRange) (hr : r ∈ ShapeRange)
    (hp : p ∈ Ioo (0 : ℝ) 1) : DifferentiableAt ℝ (component t r) p :=
  (quantileD ht hr hp).diff

theorem component_quantile_bound (ht : t ∈ ShapeRange) (hr : r ∈ ShapeRange)
    (hp : p ∈ Ioo (0 : ℝ) 1) :
    |deriv (component t r) p| * p * (1-p) ≤ 1000 * (1 + |log p| + |log (1-p)|) := by
  rw [mul_assoc]
  exact (quantileD ht hr hp).le


theorem component_shape_bound {a b : ℝ → ℝ} {z : ℝ}
    (ht : a z ∈ ShapeRange) (hr : b z ∈ ShapeRange)
    (hp : p ∈ Ioo (0 : ℝ) 1) (ha : DifferentiableAt ℝ a z)
    (hb : DifferentiableAt ℝ b z) (da : |deriv a z| ≤ 1) (db : |deriv b z| ≤ 1) :
    DifferentiableAt ℝ (fun s ↦ component (a s) (b s) p) z ∧
    |deriv (fun s ↦ component (a s) (b s) p) z| ≤ 1000 * (1 + |log p| + |log (1-p)|)^2 := by
  have hl := abs_nonneg (log p)
  have hk := abs_nonneg (log (1-p))
  have h := direction (x := fun _ ↦ p) (t := a) (r := b) (z := z) hp ht hr (w := 1)
    ⟨differentiableAt_const _,by simpa using mul_nonneg hp.1.le (sub_nonneg.mpr hp.2.le)⟩
    ⟨ha,by simpa using da⟩ ⟨hb,by simpa using db⟩ zero_le_one
    (H := 1 + |log p| + |log (1-p)|) (by linarith) (.inl (by linarith)) (.inl (by linarith))
  exact ⟨h.diff,by simpa only [mul_one,mul_assoc,sq] using h.le⟩

theorem component_left_diff (ht : t ∈ ShapeRange) (hr : r ∈ ShapeRange)
    (hp : p ∈ Ioo (0 : ℝ) 1) :
    DifferentiableAt ℝ (fun s ↦ component s r p) t :=
  (component_shape_bound (a := fun s ↦ s) (b := fun _ ↦ r) (z := t) ht hr hp
    (by fun_prop) (by fun_prop) (by simp) (by simp)).1

theorem component_left_bound (ht : t ∈ ShapeRange) (hr : r ∈ ShapeRange)
    (hp : p ∈ Ioo (0 : ℝ) 1) :
    |deriv (fun s ↦ component s r p) t| ≤ 1000 * (1 + |log p| + |log (1-p)|)^2 :=
  (component_shape_bound (a := fun s ↦ s) (b := fun _ ↦ r) (z := t) ht hr hp
    (by fun_prop) (by fun_prop) (by simp) (by simp)).2

theorem component_right_diff (ht : t ∈ ShapeRange) (hr : r ∈ ShapeRange)
    (hp : p ∈ Ioo (0 : ℝ) 1) :
    DifferentiableAt ℝ (fun s ↦ component t s p) r :=
  (component_shape_bound (a := fun _ ↦ t) (b := fun s ↦ s) (z := r) ht hr hp
    (by fun_prop) (by fun_prop) (by simp) (by simp)).1

theorem component_right_bound (ht : t ∈ ShapeRange) (hr : r ∈ ShapeRange)
    (hp : p ∈ Ioo (0 : ℝ) 1) :
    |deriv (fun s ↦ component t s p) r| ≤ 1000 * (1 + |log p| + |log (1-p)|)^2 :=
  (component_shape_bound (a := fun _ ↦ t) (b := fun s ↦ s) (z := r) ht hr hp
    (by fun_prop) (by fun_prop) (by simp) (by simp)).2

end Asymptotics.FKMLJoint
