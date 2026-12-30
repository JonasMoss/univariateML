module

public import Asymptotics.Families.PowbendStableTilt
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform drift at a root-n estimated exponent

At each fixed rescaled cutoff the power perturbation contributes
a vanishing error. The proof first treats arbitrary deterministic
sequences and then takes the uniform version on root-n windows.

## Deviations

Uniformity is over the exponent window only. The rescaled cutoff
is held fixed and positive, or zero with exponent above two.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Stable

noncomputable section

open Boundary Heavy

variable {n : ℕ}

variable {s a b u q d R : ℝ}

def inverse (s : ℝ) (n : ℕ) := (scale s n ^ beta s)⁻¹
def root (n : ℕ) := sqrt (n : ℝ)

theorem abs_small {f g : ℕ → ℝ} (hg : Tendsto g atTop (𝓝 0))
    (h : ∀ᶠ n in atTop, |f n| ≤ g n) : Tendsto f atTop (𝓝 0) := by
  rw [tendsto_zero_iff_abs_tendsto_zero]
  exact squeeze_zero' (.of_forall fun n ↦ abs_nonneg _) h hg

theorem root_limit : Tendsto root atTop atTop :=
  tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop

theorem root_sq (n : ℕ) : root n * root n = (n : ℝ) :=
  Real.mul_self_sqrt (Nat.cast_nonneg n)

theorem root_pos (hn : 0 < n) : 0 < root n := by unfold root; positivity

theorem root_inverse (hs : 1 < s) (hu : s < 3) :
    Tendsto (fun n ↦ root n * inverse s n) atTop (𝓝 0) := by
  have hp : 0 < 2 * beta s - (s - 1) := sub_pos.mpr (beta_spec hs hu).2.2.2
  have ht := ((tendsto_rpow_atTop hp).comp (scale_limit hs)).inv_tendsto_atTop
  have h' := ht.sqrt
  rw [sqrt_zero] at h'
  apply h'.congr'
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  have hsc := scale_pos s hn
  change sqrt ((scale s n ^ (2 * beta s - (s - 1)))⁻¹) = _
  rw [rpow_sub hsc,scale_pow hs,mul_comm 2,rpow_mul hsc.le,rpow_ofNat,inv_div,
    sqrt_div (Nat.cast_nonneg _),sqrt_sq (rpow_nonneg hsc.le _)]
  rfl

theorem root_baseline (hs : 1 < s) (hu : s < 3) :
    Tendsto (fun n ↦ root n * baseline s n) atTop (𝓝 0) := by
  have h := (baseline_square hs hu).sqrt
  rw [sqrt_zero] at h
  apply h.congr'
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  rw [sqrt_mul (Nat.cast_nonneg _),sqrt_sq (baseline_nonneg s hn)]
  rfl

theorem shape_limit {q : ℕ → ℝ} (h : ∀ᶠ n in atTop, root n * |q n - s| ≤ R) :
    Tendsto q atTop (𝓝 s) := by
  apply tendsto_sub_nhds_zero_iff.mp
  apply abs_small ((tendsto_const_nhds (x := R)).div_atTop root_limit)
  filter_upwards [h,eventually_gt_atTop (0 : ℕ)] with n hn hp
  exact (le_div_iff₀' (root_pos hp)).mpr hn

theorem small_mul {f g : ℕ → ℝ} {C : ℝ} (hf : Tendsto f atTop (𝓝 0))
    (hg : ∀ᶠ n in atTop, |g n| ≤ C) :
    Tendsto (fun n ↦ f n * g n) atTop (𝓝 0) := by
  have h := hf.abs.mul_const C
  rw [_root_.abs_zero,zero_mul] at h
  apply abs_small h
  filter_upwards [hg] with n hn
  rw [abs_mul]
  exact mul_le_mul_of_nonneg_left hn (abs_nonneg _)

theorem bottom_bound (hs : 1 < s) (hu : s < 3) (h : 0 ≤ u)
    (hd : 1 < d) (hd' : d < s) {q : ℕ → ℝ}
    (hr : ∀ᶠ n in atTop, root n * |q n - s| ≤ R) :
    ∀ᶠ n in atTop, |root n * (bottom s u (q n) n - Z (s, 0))| ≤
      Singular.B d 0 * R + Z (s - beta s, 0) * (1 + u) := by
  filter_upwards [(shape_limit hr).eventually (Ici_mem_nhds hd'),hr,
    (root_inverse hs hu).eventually (Iic_mem_nhds zero_lt_one),
    eventually_gt_atTop (0 : ℕ)] with n hq hb hm hn
  have hp := root_pos hn
  rw [abs_mul,abs_of_pos hp]
  refine (mul_le_mul_of_nonneg_left ((abs_sub_le _ (bottom s u s n) _).trans
    (add_le_add (bottom_lip hd hd'.le hq h hn) (bottom_error hs hu h hn))) hp.le).trans ?_
  have hz := Z_pos (valid (show 1 < s - beta s by linarith [(beta_spec hs hu).2.2.1]) le_rfl)
  rw [mul_add,mul_left_comm]
  refine add_le_add (mul_le_mul_of_nonneg_left hb (Singular.B_nonneg _ _)) ?_
  rw [div_eq_mul_inv,mul_left_comm]
  exact mul_le_of_le_one_right (by positivity) hm

theorem top_limit (hs : 1 < s) (hu : s < 3) (h : Window s a b u)
    (hd : 1 < d - beta s) (hd' : d < s) {q : ℕ → ℝ}
    (hr : ∀ᶠ n in atTop, root n * |q n - s| ≤ R) :
    Tendsto (fun n : ℕ ↦ n * (top s u (q n) n - top s u s n)) atTop (𝓝 0) := by
  have ht := (root_inverse hs hu).mul_const (Singular.B (d - beta s) 0 * R * (1 + a⁻¹))
  rw [zero_mul] at ht
  have hq' : ∀ᶠ n in atTop, 2 < q n ∨ 0 < a := by
    rcases h.2.2.2 with h'|h'
    · exact ((shape_limit hr).eventually (Ioi_mem_nhds h')).mono fun _ hq ↦ Or.inl hq
    exact .of_forall fun _ ↦ Or.inr h'
  apply abs_small ht
  filter_upwards [(shape_limit hr).eventually (Ici_mem_nhds hd'),hr,hq',
    eventually_gt_atTop (0 : ℕ)] with n hq hb hq'' hn
  rw [abs_mul,abs_of_nonneg (Nat.cast_nonneg n)]
  refine (mul_le_mul_of_nonneg_left (top_lip hs hu h hd hd'.le hq hq'' hn)
    (Nat.cast_nonneg n)).trans ?_
  have hi : 0 ≤ inverse s n := inv_nonneg.mpr (rpow_nonneg (scale_pos _ hn).le _)
  have hp := root_pos hn
  have hm := mul_le_mul_of_nonneg_left hb (show 0 ≤ root n * inverse s n *
    Singular.B (d - beta s) 0 * (1 + a⁻¹) from by
      have := inv_nonneg.mpr h.1
      have := Singular.B_nonneg (d - beta s) 0
      positivity)
  rw [← root_sq n,div_eq_mul_inv]
  unfold inverse at *
  linarith

def shift (s u q : ℝ) (n : ℕ) :=
  (n : ℝ) * (baseline s n - mean q (u / scale s n) / scale s n)

theorem shift_limit (hs : 1 < s) (hu : s < 3) (h : Window s a b u) {q : ℕ → ℝ}
    (hr : ∀ᶠ n in atTop, root n * |q n - s| ≤ R) :
    Tendsto (fun n ↦ shift s u (q n) n) atTop (𝓝 (drift s u)) := by
  obtain ⟨d,hd,hd'⟩ := exists_between (show 1 + beta s < s by linarith [(beta_spec hs hu).2.2.1])
  have hdp : 1 < d := by linarith [(power_le s).1,(beta_spec hs hu).1]
  have hb := bottom_bound hs hu h.nonneg hdp hd' hr
  have hden : Tendsto (fun n ↦ bottom s u (q n) n) atTop (𝓝 (Z (s, 0))) := by
    apply tendsto_sub_nhds_zero_iff.mp
    apply (small_mul root_limit.inv_tendsto_atTop hb).congr'
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    rw [Pi.inv_apply,inv_mul_cancel_left₀ (root_pos hn).ne']
  have htop := top_limit hs hu h (show 1 < d - beta s by linarith) hd' hr
  have hnum := (((diff_limit hs hu h).mul_const (Z (s, 0))).add
    (small_mul (root_baseline hs hu) hb)).sub htop
  have hz := Z_pos (valid hs le_rfl)
  have ht := hnum.div hden hz.ne'
  rw [add_zero,sub_zero,mul_div_cancel_right₀ _ hz.ne'] at ht
  apply ht.congr'
  filter_upwards [eventually_gt_atTop (0 : ℕ),
    hden.eventually (Ioi_mem_nhds hz)] with n hn hz'
  have hz'' : 0 < bottom s u (q n) n := hz'
  have he : mean (q n) (u / scale s n) / scale s n =
      top s u (q n) n / bottom s u (q n) n := div_right_comm _ _ _
  rw [Pi.div_apply,shift,he]
  set A := bottom s u (q n) n
  set B := baseline s n
  set T := top s u s n
  set V := top s u (q n) n
  set J := Z (s, 0)
  rw [← root_sq n]
  field_simp
  ring

theorem uniform (hs : 1 < s) (hu : s < 3) (h : Window s a b u)
    (hR : 0 ≤ R) {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ n in atTop, ∀ q : ℝ, root n * |q - s| ≤ R →
      |shift s u q n - drift s u| < ε := by
  classical
  let bad (n : ℕ) (q : ℝ) :=
    root n * |q - s| ≤ R ∧ ¬ |shift s u q n - drift s u| < ε
  let q (n : ℕ) := if h : ∃ z, bad n z then h.choose else s
  have hb : ∀ᶠ n in atTop, root n * |q n - s| ≤ R := by
    refine .of_forall fun n ↦ ?_
    unfold q
    split
    next h' => exact h'.choose_spec.1
    simpa using hR
  filter_upwards [(shift_limit hs hu h hb).eventually (Metric.ball_mem_nhds _ hε)]
    with n hn
  intro z hz
  by_contra he
  have he' : ∃ z, bad n z := ⟨z,hz,he⟩
  rw [Real.dist_eq,show q n = he'.choose by simp [q,he']] at hn
  exact he'.choose_spec.2 hn

end
end Asymptotics.Powbend.Stable
end
