module

public import UnivariateML.Generic.DigammaExpansion
import Mathlib.Analysis.Analytic.Order
import Mathlib.Analysis.Complex.CauchyIntegral
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Digamma after multiplication by an analytic unit

We Taylor-expand the entire finite truncation in the analytic argument
in one step. The coefficient of degree j stabilizes as soon
as the next omitted power of the argument vanishes to order greater than j.

## Deviations

As in DigammaExpansion, the even-order sector estimate is an explicit input.
The constants are uniform in the transverse variable on an open disc.
-/

@[expose] public section

namespace UnivariateML.DigammaSubstitution

open Real Filter Metric Set DigammaExpansion FlatExpansion
open scoped Nat Topology NNReal
noncomputable section

def taylor (f : ℂ → ℂ) (n : ℕ) : ℂ := iteratedDeriv n f 0 / n !

/-- Uniform Cauchy estimate on the half-radius disc. -/
theorem taylor_bound {f : ℂ → ℂ} {R B : ℝ} (hR : 0 < R) (hB : 0 ≤ B)
    (hf : DifferentiableOn ℂ f (closedBall 0 R))
    (hb : ∀ z ∈ sphere (0 : ℂ) R, ‖f z‖ ≤ B)
    {x : ℂ} (hx : ‖x‖ < R / 2) (k : ℕ) :
    ‖f x - ∑ j ∈ Finset.range k, taylor f j * x ^ j‖ ≤ 2 * B * (‖x‖ / R) ^ k := by
  lift R to ℝ≥0 using hR.le
  have hR' : 0 < (R : ℝ) := hR
  have hp := hf.hasFPowerSeriesOnBall hR
  have he (j : ℕ) : taylor f j * x ^ j = cauchyPowerSeries f 0 R j (fun _ ↦ x) := by
    have h := hp.factorial_smul (1 : ℂ) j
    rw [← iteratedDeriv_eq_iteratedFDeriv, nsmul_eq_mul] at h
    have hn : (j ! : ℂ) ≠ 0 := by exact_mod_cast j.factorial_ne_zero
    rw [taylor, ← h, mul_div_cancel_left₀ _ hn]
    simp only [cauchyPowerSeries, ContinuousMultilinearMap.mkPiRing_apply, Fin.prod_const,
      one_pow, smul_eq_mul]
    ring
  have hx' : ‖x‖ / (R : ℝ) < 1 / 2 := by rw [div_lt_iff₀ hR']; linarith
  have hm : x ∈ Metric.eball (0 : ℂ) R := by
    rw [Metric.eball_coe, mem_ball_iff_norm, sub_zero]
    linarith
  have hs : HasSum (fun j ↦ taylor f j * x ^ j) (f x) := by
    simp only [he]
    simpa only [zero_add] using hp.hasSum hm
  have ht (j : ℕ) : ‖taylor f j * x ^ j‖ ≤ B * (‖x‖ / (R : ℝ)) ^ j := by
    rw [he, cauchyPowerSeries_apply]
    refine (circleIntegral.norm_two_pi_i_inv_smul_integral_le_of_norm_le_const
      (C := (‖x‖ / R) ^ j * ((R : ℝ)⁻¹ * B)) hR'.le ?_).trans_eq ?_
    · intro z hz
      simp only [norm_smul, norm_pow, norm_div, norm_inv, mem_sphere_iff_norm.mp hz]
      exact mul_le_mul_of_nonneg_left
        (mul_le_mul_of_nonneg_left (hb z hz) (by positivity)) (by positivity)
    · field_simp
  rw [norm_sub_rev]
  refine (norm_sub_le_of_geometric_bound_of_hasSum (by linarith : ‖x‖ / (R : ℝ) < 1)
    ht hs k).trans ?_
  rw [div_le_iff₀ (by linarith : 0 < 1 - ‖x‖ / (R : ℝ))]
  nlinarith only [mul_le_mul_of_nonneg_left hx'.le
    (show 0 ≤ B * (‖x‖ / (R : ℝ)) ^ k by positivity)]

private theorem iterated_partial {F : ℂ × ℂ → ℂ} {z : ℂ × ℂ}
    (hf : AnalyticAt ℂ F z) (j : ℕ) :
    AnalyticAt ℂ (fun w : ℂ × ℂ ↦ iteratedDeriv j (fun t ↦ F (t, w.2)) w.1) z := by
  induction j with
  | zero => simpa only [iteratedDeriv_zero, Prod.mk.eta] using hf
  | succ j ih =>
    let G := fun w : ℂ × ℂ ↦ iteratedDeriv j (fun t ↦ F (t, w.2)) w.1
    have h := ((ContinuousLinearMap.apply ℂ ℂ ((1, 0) : ℂ × ℂ)).analyticAt
      (x := fderiv ℂ G z)).comp ih.fderiv
    apply h.congr
    filter_upwards [ih.eventually_analyticAt] with w hw
    have hd : HasDerivAt (fun t : ℂ ↦ (t, w.2)) (1, 0) w.1 :=
      (hasDerivAt_id w.1).prodMk (hasDerivAt_const w.1 w.2)
    rw [iteratedDeriv_succ]
    exact (hw.differentiableAt.hasFDerivAt.comp_hasDerivAt w.1 hd).deriv.symm

def trunc (r : ℕ) (W : ℂ × ℂ → ℂ) (N : ℕ) (z : ℂ × ℂ) : ℂ :=
  ∑ i ∈ Finset.range N, coeff i * (z.1 ^ r * W z) ^ i

def series (r : ℕ) (W : ℂ × ℂ → ℂ) (j : ℕ) (y : ℂ) : ℂ :=
  taylor (fun x ↦ trunc r W (j + 1) (x, y)) j

variable {W : ℂ × ℂ → ℂ} {r : ℕ} {y : ℂ}

private theorem trunc_analytic {z : ℂ × ℂ} (hw : AnalyticAt ℂ W z) (r N : ℕ) :
    AnalyticAt ℂ (trunc r W N) z := by
  unfold trunc
  apply Finset.analyticAt_fun_sum
  intro i _
  have h₁ : AnalyticAt ℂ (fun w : ℂ × ℂ ↦ w.1) z := (ContinuousLinearMap.fst ℂ ℂ ℂ).analyticAt z
  exact analyticAt_const.mul (((h₁.pow r).mul hw).pow i)

theorem series_analytic (hw : AnalyticAt ℂ W (0, y)) (r j : ℕ) :
    AnalyticAt ℂ (series r W j) y := by
  have ht := iterated_partial (trunc_analytic hw r (j + 1)) j
  have h := ht.comp (f := fun t : ℂ ↦ ((0 : ℂ), t))
    (by fun_prop : AnalyticAt ℂ (fun t : ℂ ↦ ((0 : ℂ), t)) y)
  exact h.div_const

private theorem stable (hw : AnalyticAt ℂ W (0, y)) {j N : ℕ} (hj : j < r * N) :
    taylor (fun x ↦ trunc r W (N + 1) (x, y)) j =
      taylor (fun x ↦ trunc r W N (x, y)) j := by
  let f := fun x ↦ trunc r W N (x, y)
  let g := fun x ↦ coeff N * (x ^ r * W (x, y)) ^ N
  have hf : AnalyticAt ℂ f 0 :=
    (trunc_analytic hw r N).comp (f := fun x : ℂ ↦ (x, y)) (by fun_prop)
  have hu : AnalyticAt ℂ (fun x ↦ W (x, y)) 0 :=
    hw.comp (f := fun x : ℂ ↦ (x, y)) (by fun_prop)
  have hg : AnalyticAt ℂ g 0 := by unfold g; fun_prop
  have ho : (↑(r * N) : ℕ∞) ≤ analyticOrderAt g 0 := by
    refine (natCast_le_analyticOrderAt hg).mpr ⟨fun x ↦ coeff N * W (x, y) ^ N,
      by fun_prop, Eventually.of_forall fun x ↦ ?_⟩
    simp only [g, sub_zero, smul_eq_mul, pow_mul, mul_pow]
    ring
  have hz := (natCast_le_analyticOrderAt_iff_iteratedDeriv_eq_zero hg).mp ho j hj
  have he : (fun x ↦ trunc r W (N + 1) (x, y)) = fun x ↦ f x + g x := by
    ext x
    exact Finset.sum_range_succ _ N
  rw [he, taylor, iteratedDeriv_fun_add hf.contDiffAt hg.contDiffAt, hz, add_zero]
  rfl

private theorem series_eq (hw : AnalyticAt ℂ W (0, y)) {j N : ℕ} (hj : j < r * N) :
    series r W j y = taylor (fun x ↦ trunc r W N (x, y)) j := by
  have h (m n : ℕ) (hm : j < r * m) (hmn : m ≤ n) :
      taylor (fun x ↦ trunc r W m (x, y)) j =
      taylor (fun x ↦ trunc r W n (x, y)) j := by
    induction n, hmn using Nat.le_induction with
    | base => rfl
    | succ n hn ih =>
      rw [stable hw (lt_of_lt_of_le hm (Nat.mul_le_mul_left r hn))]
      exact ih
  have hr : 1 ≤ r := Nat.pos_of_ne_zero (by intro e; simp [e] at hj)
  exact (h (j + 1) (max (j + 1) N)
    (lt_of_lt_of_le (Nat.lt_succ_self _) (Nat.le_mul_of_pos_left _ hr)) (le_max_left _ _)).trans
    (h N _ hj (le_max_right _ _)).symm

private def approx (s : ℂ) (j : ℕ) : ℂ :=
  ∑ i ∈ Finset.range j, coeff i * s ^ i

private theorem coeff_bound {C A : ℝ} (hA : 1 ≤ A)
    (hall : ∀ t : ℝ, 0 < t → t ≤ 1 → ∀ j : ℕ,
      ‖U t - approx t j‖ ≤ C * A ^ j * j ! * t ^ j) (j : ℕ) :
    ‖coeff j‖ ≤ 2 * C * A ^ j * j ! := by
  have hA₀ : 0 < A := by linarith
  let t := (A * ((j : ℝ) + 1))⁻¹
  have ht : 0 < t := by unfold t; positivity
  have ht' : t ≤ 1 :=
    (inv_le_one₀ (by positivity : 0 < A * ((j : ℝ) + 1))).mpr
      (one_le_mul_of_one_le_of_one_le hA (by simp))
  have h := hall t ht ht'
  have hd : coeff j * (t : ℂ) ^ j =
      (U t - approx t j) - (U t - approx t (j + 1)) := by
    unfold approx
    rw [Finset.sum_range_succ]
    ring
  apply (mul_le_mul_iff_left₀ (pow_pos ht j)).mp
  calc
    _ = ‖coeff j * (t : ℂ) ^ j‖ := by
      rw [norm_mul, norm_pow, Complex.norm_real, Real.norm_eq_abs, abs_of_pos ht]
    _ ≤ _ := hd ▸ (norm_sub_le _ _).trans (add_le_add (h j) (h (j + 1)))
    _ = 2 * C * A ^ j * j ! * t ^ j := by
      rw [pow_succ, Nat.factorial_succ, Nat.cast_mul, Nat.cast_add, Nat.cast_one, pow_succ t]
      unfold t
      field_simp
      ring

private theorem approx_bound {C A : ℝ} (hC : 0 ≤ C) (hA : 1 ≤ A)
    (hc : ∀ j : ℕ, ‖coeff j‖ ≤ 2 * C * A ^ j * j !) {s : ℂ} (hs : ‖s‖ ≤ 1)
    {N k : ℕ} (hk : N ≤ k) :
    ‖approx s N‖ ≤ 2 * C * (2 * A) ^ k * N ! := by
  have hA₀ : 0 < A := by linarith
  refine (norm_sum_le _ _).trans ?_
  calc
    _ ≤ ∑ _j ∈ Finset.range N, 2 * C * A ^ k * N ! := by
      refine Finset.sum_le_sum fun j hj ↦ ?_
      have hj' := Finset.mem_range.mp hj
      rw [norm_mul, norm_pow]
      refine (mul_le_of_le_one_right (norm_nonneg _) (pow_le_one₀ (norm_nonneg _) hs)).trans ?_
      refine (hc j).trans ?_
      gcongr
      · exact hj'.le.trans hk
    _ = N * (2 * C * A ^ k * N !) := by simp
    _ ≤ (2 : ℝ) ^ k * (2 * C * A ^ k * N !) := by
      gcongr
      exact_mod_cast hk.trans (Nat.lt_two_pow_self (n := k)).le
    _ = _ := by rw [mul_pow]; ring

private lemma factorial_pair (j : ℕ) : j ! ^ 2 ≤ (j + j)! := by
  rw [← Nat.add_choose_mul_factorial_mul_factorial, sq, mul_assoc]
  exact Nat.le_mul_of_pos_left _ (Nat.choose_pos (Nat.le_add_left _ _))

private lemma choose_order (hr : r = 1 ∨ r = 2) (k : ℕ) :
    ∃ N : ℕ, N ≤ k ∧ k ≤ r * N ∧ (N ! : ℝ) ^ r ≤ 4 ^ k * k ! := by
  rcases hr with rfl | rfl
  · refine ⟨k, le_rfl, by omega, ?_⟩
    rw [pow_one]
    exact le_mul_of_one_le_left (by positivity) (one_le_pow₀ (by norm_num))
  rcases Nat.even_or_odd k with ⟨j, rfl⟩ | ⟨j, rfl⟩
  · refine ⟨j, by omega, by omega, ?_⟩
    exact (show (j ! : ℝ) ^ 2 ≤ (j + j)! by exact_mod_cast factorial_pair j).trans
      (le_mul_of_one_le_left (by positivity) (one_le_pow₀ (by norm_num)))
  · refine ⟨j + 1, by omega, by omega, ?_⟩
    have hk : (j + 1) ^ 2 ≤ 4 ^ (2 * j + 1) := by
      rw [show 4 = 2 ^ 2 from rfl, ← pow_mul, mul_comm 2 (2 * j + 1), pow_mul]
      exact Nat.pow_le_pow_left
        (le_trans (by omega : j + 1 ≤ (2 * j + 1) + 1) (Nat.lt_two_pow_self (n := 2 * j + 1))) 2
    have hf := (factorial_pair j).trans (Nat.factorial_le (by omega : j + j ≤ 2 * j + 1))
    rw [Nat.factorial_succ, Nat.cast_mul, mul_pow]
    exact_mod_cast Nat.mul_le_mul hk hf

private lemma powered {B C t v : ℝ} (hC : 0 ≤ C) (hB : 0 ≤ B) (ht : 0 ≤ t)
    (hv : 0 ≤ v) {N k : ℕ} (hN : (N ! : ℝ) ^ r ≤ 4 ^ k * k !)
    (h : v ≤ 5 * C * B ^ k * N ! * t ^ k) :
    v ^ r ≤ (5 * C) ^ r * (4 * B ^ r) ^ k * k ! * (t ^ r) ^ k := by
  refine (pow_le_pow_left₀ hv h r).trans ?_
  rw [mul_pow, mul_pow, mul_pow, pow_right_comm B, pow_right_comm t]
  refine (mul_le_mul_of_nonneg_right
    (mul_le_mul_of_nonneg_left hN (by positivity : 0 ≤ (5 * C) ^ r * (B ^ r) ^ k))
    (by positivity : 0 ≤ (t ^ r) ^ k)).trans_eq ?_
  rw [mul_pow]
  ring

private theorem pointwise {R M C A : ℝ} (hR : 0 < R) (hM : 1 ≤ M)
    (hC : 0 ≤ C) (hA : 1 ≤ A) (hr : r = 1 ∨ r = 2)
    (hc : ∀ j : ℕ, ‖coeff j‖ ≤ 2 * C * A ^ j * j !)
    (hw : ∀ z ∈ closedBall (0 : ℂ) R, AnalyticAt ℂ W (z, y))
    (hs : ∀ z ∈ closedBall (0 : ℂ) R, ‖z ^ r * W (z, y)‖ ≤ 1)
    {x : ℂ} (hx : ‖x‖ < R / 2) (hx' : ‖x‖ ≤ 1) (hW : ‖W (x, y)‖ ≤ M)
    (hu : ∀ n : ℕ, ‖U (x ^ r * W (x, y)) - approx (x ^ r * W (x, y)) n‖ ≤
      C * A ^ n * n ! * ‖x ^ r * W (x, y)‖ ^ n) (k : ℕ) :
    ‖U (x ^ r * W (x, y)) - ∑ j ∈ Finset.range k, series r W j y * x ^ j‖ ^ r ≤
    (5 * C) ^ r * (4 * (A * M + 2 * A / R) ^ r) ^ k * k ! * (‖x‖ ^ r) ^ k := by
  obtain ⟨N, h₁, h₂, h₃⟩ := choose_order hr k
  let F := fun z ↦ trunc r W N (z, y)
  let B := A * M + 2 * A / R
  have hA₀ : 0 < A := by linarith
  have hM₀ : 0 < M := by linarith
  have hB : 0 ≤ B := by unfold B; positivity
  have hb : A * M ≤ B := le_add_of_nonneg_right (by positivity)
  have hb' : 2 * A / R ≤ B := le_add_of_nonneg_left (by positivity)
  have he : ‖U (x ^ r * W (x, y)) - F x‖ ≤ C * B ^ k * N ! * ‖x‖ ^ k := by
    apply (hu N).trans
    rw [norm_mul, norm_pow, mul_pow, ← pow_mul]
    calc
      _ ≤ C * A ^ k * N ! * (‖x‖ ^ k * M ^ k) := by
        have hxk : ‖x‖ ^ (r * N) ≤ ‖x‖ ^ k :=
          pow_le_pow_of_le_one (norm_nonneg x) hx' h₂
        have hwk : ‖W (x, y)‖ ^ N ≤ M ^ k :=
          (pow_le_pow_left₀ (norm_nonneg _) hW _).trans (pow_le_pow_right₀ hM h₁)
        gcongr
      _ = C * (A * M) ^ k * N ! * ‖x‖ ^ k := by rw [mul_pow]; ring
      _ ≤ _ := by gcongr
  have hf : DifferentiableOn ℂ F (closedBall 0 R) := by
    intro z hz
    have ht := (trunc_analytic (hw z hz) r N).comp (f := fun w : ℂ ↦ (w, y))
      (by fun_prop : AnalyticAt ℂ (fun w : ℂ ↦ (w, y)) z)
    exact ht.differentiableAt.differentiableWithinAt
  have hT := taylor_bound hR (by positivity : 0 ≤ 2 * C * (2 * A) ^ k * N !) hf
    (fun z hz ↦ approx_bound hC hA hc (hs z (sphere_subset_closedBall hz)) h₁) hx k
  have ht : ‖F x - ∑ j ∈ Finset.range k, series r W j y * x ^ j‖ ≤
      4 * C * B ^ k * N ! * ‖x‖ ^ k := by
    have hw₀ := hw 0 (mem_closedBall_self hR.le)
    have heq : (∑ j ∈ Finset.range k, series r W j y * x ^ j) =
        ∑ j ∈ Finset.range k, taylor F j * x ^ j := by
      apply Finset.sum_congr rfl
      intro j hj
      rw [series_eq hw₀ ((Finset.mem_range.mp hj).trans_le h₂)]
    rw [heq]
    refine hT.trans ?_
    calc
      _ = 4 * C * (2 * A / R) ^ k * N ! * ‖x‖ ^ k := by
        rw [div_pow, div_pow]
        ring
      _ ≤ _ := by gcongr
  apply powered hC hB (norm_nonneg x) (norm_nonneg _) h₃
  refine (norm_sub_le_norm_sub_add_norm_sub _ (F x) _).trans ?_
  exact (add_le_add he ht).trans_eq (by ring)

private lemma angle_bound {a δ : ℝ} {x w : ℂ} (hδ : 0 < δ)
    (hgap : r * (a * (π / 2)) + δ = π - δ)
    (hx : x ≠ 0) (hax : |x.arg| < a * (π / 2))
    (hw : w ≠ 0) (haw : |w.arg| < δ) :
    |(x ^ r * w).arg| ≤ π - δ := by
  have hu : |(r : ℝ) * x.arg + w.arg| ≤ π - δ := by
    refine (abs_add_le _ _).trans ?_
    rw [← hgap, abs_mul, abs_of_nonneg (Nat.cast_nonneg r)]
    exact add_le_add (mul_le_mul_of_nonneg_left hax.le (Nat.cast_nonneg r)) haw.le
  have hi := abs_lt.mp (hu.trans_lt (sub_lt_self π hδ))
  rw [← Complex.arg_coe_angle_toReal_eq_arg, Complex.arg_mul_coe_angle (pow_ne_zero _ hx) hw,
    Complex.arg_pow_coe_angle, ← Real.Angle.coe_nsmul, ← Real.Angle.coe_add, nsmul_eq_mul,
    Real.Angle.toReal_coe_eq_self_iff_mem_Ioc.mpr ⟨hi.1, hi.2.le⟩]
  exact hu

variable {y₀ : ℂ}

private lemma small_disc (hr : 0 < r) {δ : ℝ} (hδ : 0 < δ)
    (hw : AnalyticAt ℂ W (0, y₀)) (hw₀ : 0 < (W (0, y₀)).re)
    (hw₁ : (W (0, y₀)).im = 0) :
    ∃ R M : ℝ, 0 < R ∧ 1 ≤ M ∧ ∀ z ∈ closedBall (0, y₀) R,
      AnalyticAt ℂ W z ∧ W z ≠ 0 ∧ ‖W z‖ ≤ M ∧ |(W z).arg| < δ ∧
        ‖z.1 ^ r * W z‖ ≤ 1 := by
  have hW : W (0, y₀) ∈ Complex.slitPlane := Complex.mem_slitPlane_iff.mpr (Or.inl hw₀)
  let M := ‖W (0, y₀)‖ + 1
  have hm : ∀ᶠ z in 𝓝 (0, y₀), ‖W z‖ < M :=
    hw.continuousAt.norm.eventually (gt_mem_nhds (lt_add_one _))
  have ha : ∀ᶠ z in 𝓝 (0, y₀), |(W z).arg| < δ :=
    ((Complex.continuousAt_arg hW).comp hw.continuousAt).abs.eventually
      (gt_mem_nhds (by simp [Complex.arg_eq_zero_iff.mpr ⟨hw₀.le, hw₁⟩, hδ]))
  have hV : ContinuousAt (fun z : ℂ × ℂ ↦ ‖z.1 ^ r * W z‖) (0, y₀) :=
    ((continuousAt_fst.pow r).mul hw.continuousAt).norm
  have hv : ∀ᶠ z in 𝓝 (0, y₀), ‖z.1 ^ r * W z‖ < 1 :=
    hV.eventually (gt_mem_nhds (by simp [zero_pow hr.ne']))
  obtain ⟨R, hR, hall⟩ := Metric.nhds_basis_closedBall.eventually_iff.mp
    (hw.eventually_analyticAt.and
      ((hw.continuousAt.eventually_ne (Complex.slitPlane_ne_zero hW)).and
        (hm.and (ha.and hv))))
  refine ⟨R, M, hR, le_add_of_nonneg_left (norm_nonneg _), ?_⟩
  intro z hz
  obtain ⟨h₁, h₂, h₃, h₄, h₅⟩ := hall hz
  exact ⟨h₁, h₂, h₃.le, h₄, h₅.le⟩

/-- Uniform factorial bounds for U(x^r W(x,y)) on a smaller product domain.
The half-angle aπ/2 is preserved. Both the linear and quadratic charts are
allowed. The coefficients are Taylor coefficients of finite truncations in
the inner variable, evaluated along the whole transverse disc. -/
private theorem uniform_data (he : DigammaExpansion.EvenBound) (hr : r = 1 ∨ r = 2) {a : ℝ}
    (ha : 0 < a) (ha' : a * r < 2)
    (hw : AnalyticAt ℂ W (0, y₀)) (hw₀ : 0 < (W (0, y₀)).re)
    (hw₁ : (W (0, y₀)).im = 0) :
    ∃ ε ρ C A : ℝ, ∃ c : ℕ → ℂ → ℂ, 0 < ε ∧ 0 < ρ ∧ 0 ≤ C ∧ 0 < A ∧
      ((∀ s : ℂ, s⁻¹ ∈ Complex.slitPlane → DifferentiableAt ℂ U s) →
        AnalyticOnNhd ℂ (fun z ↦ U (z.1 ^ r * W z)) (sector a ε ×ˢ ball y₀ ρ)) ∧
      (∀ j, AnalyticOnNhd ℂ (c j) (ball y₀ ρ)) ∧
      ∀ x ∈ sector a ε, ∀ y ∈ ball y₀ ρ, ∀ k : ℕ,
        ‖U (x ^ r * W (x, y)) - ∑ j ∈ Finset.range k, c j y * x ^ j‖ ^ r ≤
          C * A ^ k * k ! * (‖x‖ ^ r) ^ k := by
  have hr' : 0 < r := by omega
  let δ := (π - r * (a * (π / 2))) / 2
  have hδ : 0 < δ := by
    unfold δ
    linarith [mul_lt_mul_of_pos_right ha' pi_pos]
  have hδ' : δ < π := by
    unfold δ
    linarith [pi_pos, show 0 < (r : ℝ) * (a * (π / 2)) by positivity]
  have hsin : 0 < sin (δ / 2) := sin_pos_of_pos_of_lt_pi (by positivity) (by linarith)
  let A := 2 * (sin (δ / 2))⁻¹
  let C := evenConstant coeff (4 / sin (δ / 2)) (sin (δ / 2))⁻¹
  have hA : 1 ≤ A := by
    have : 1 ≤ (sin (δ / 2))⁻¹ := (one_le_inv₀ hsin).mpr (sin_le_one _)
    unfold A
    linarith
  have hC : 0 ≤ C := by unfold C evenConstant; positivity
  have hc : ∀ j : ℕ, ‖coeff j‖ ≤ 2 * C * A ^ j * j ! := by
    apply coeff_bound hA
    intro t ht ht' j
    have normt : ‖(t : ℂ)‖ = t := by rw [Complex.norm_real, Real.norm_eq_abs, abs_of_pos ht]
    have harg : |(t : ℂ).arg| ≤ π - δ := by
      rw [Complex.arg_eq_zero_iff.mpr (by simp [ht.le]), abs_zero]
      exact sub_nonneg.mpr hδ'.le
    simpa only [normt] using! all_orders he hδ harg (by exact_mod_cast ht.ne')
      (normt.trans_le ht') j
  obtain ⟨R, M, hR, hM, hdisc⟩ := small_disc hr' hδ hw hw₀ hw₁
  have hA₀ : 0 < A := by linarith
  have hM₀ : 0 < M := by linarith
  refine ⟨min 1 (R / 2), R, (5 * C) ^ r, 4 * (A * M + 2 * A / R) ^ r,
    series r W, by positivity, hR, by positivity, by positivity, ?_, ?_, ?_⟩
  · rintro hd ⟨x, y⟩ ⟨hx, hy⟩
    change x ∈ sector a (min 1 (R / 2)) at hx
    have hx' := lt_min_iff.mp hx.2.1
    have hz : (x, y) ∈ closedBall (0, y₀) R := by
      rw [← closedBall_prod_same]
      refine ⟨?_, ball_subset_closedBall hy⟩
      rw [mem_closedBall_iff_norm, sub_zero]
      linarith
    obtain ⟨hw', hn, _, harg, _⟩ := hdisc (x, y) hz
    let s := x ^ r * W (x, y)
    have hs : s ≠ 0 := mul_ne_zero (pow_ne_zero _ hx.1) hn
    have hsi : s⁻¹ ∈ Complex.slitPlane := by
      refine Complex.mem_slitPlane_iff_arg.mpr ⟨?_, inv_ne_zero hs⟩
      have hlt : |s⁻¹.arg| < π := by
        rw [Complex.abs_arg_inv]
        exact (angle_bound (r := r) hδ (by unfold δ; ring)
          hx.1 hx.2.2 hn harg).trans_lt (sub_lt_self _ hδ)
      exact (abs_lt.mp hlt).2.ne
    have hU : AnalyticAt ℂ U s := by
      have hD : DifferentiableOn ℂ U {z : ℂ | z⁻¹ ∈ Complex.slitPlane} :=
        fun z hz ↦ (hd z hz).differentiableWithinAt
      exact hD.analyticAt ((continuousAt_inv₀ hs).preimage_mem_nhds
        (Complex.isOpen_slitPlane.mem_nhds hsi))
    have h₁ : AnalyticAt ℂ (fun z : ℂ × ℂ ↦ z.1) (x, y) :=
      (ContinuousLinearMap.fst ℂ ℂ ℂ).analyticAt _
    exact hU.comp (f := fun z : ℂ × ℂ ↦ z.1 ^ r * W z) ((h₁.pow r).mul hw')
  · intro j y hy
    apply series_analytic
    apply (hdisc (0, y) ?_).1
    rw [← closedBall_prod_same]
    exact ⟨mem_closedBall_self hR.le, ball_subset_closedBall hy⟩
  · intro x hx y hy k
    have hx' := lt_min_iff.mp hx.2.1
    have hd (z : ℂ) (hz : z ∈ closedBall (0 : ℂ) R) := hdisc (z, y)
      (by rw [← closedBall_prod_same]; exact ⟨hz, ball_subset_closedBall hy⟩)
    obtain ⟨_, hW₀, hW, harg, hs⟩ := hd x (by rw [mem_closedBall_iff_norm, sub_zero]; linarith)
    apply pointwise hR hM hC hA hr hc (fun z hz ↦ (hd z hz).1)
      (fun z hz ↦ (hd z hz).2.2.2.2) hx'.2 hx'.1.le hW _ k
    exact fun n ↦ all_orders he hδ (angle_bound (r := r) hδ (by unfold δ; ring)
      hx.1 hx.2.2 hW₀ harg) (mul_ne_zero (pow_ne_zero _ hx.1) hW₀) hs n

/-- Uniform factorial bounds for U(x^r W(x,y)) on a smaller product domain.
The half-angle aπ/2 is preserved. Both the linear and quadratic charts are
allowed. The coefficients are Taylor coefficients of finite truncations in
the inner variable, evaluated along the whole transverse disc. -/
theorem uniform (he : DigammaExpansion.EvenBound) (hr : r = 1 ∨ r = 2) {a : ℝ}
    (ha : 0 < a) (ha' : a * r < 2)
    (hw : AnalyticAt ℂ W (0, y₀)) (hw₀ : 0 < (W (0, y₀)).re)
    (hw₁ : (W (0, y₀)).im = 0) :
    ∃ ε ρ C A : ℝ, ∃ c : ℕ → ℂ → ℂ, 0 < ε ∧ 0 < ρ ∧ 0 ≤ C ∧ 0 < A ∧
      (∀ j, AnalyticOnNhd ℂ (c j) (ball y₀ ρ)) ∧
      ∀ x ∈ sector a ε, ∀ y ∈ ball y₀ ρ, ∀ k : ℕ,
        ‖U (x ^ r * W (x, y)) - ∑ j ∈ Finset.range k, c j y * x ^ j‖ ^ r ≤
          C * A ^ k * k ! * (‖x‖ ^ r) ^ k := by
  obtain ⟨ε, ρ, C, A, c, hε, hρ, hC, hA, _, hc, hb⟩ :=
    uniform_data he hr ha ha' hw hw₀ hw₁
  exact ⟨ε, ρ, C, A, c, hε, hρ, hC, hA, hc, hb⟩

/-- The same estimate, together with joint holomorphy on the same product domain. -/
theorem uniform_analytic (he : DigammaExpansion.EvenBound)
    (hd : ∀ s : ℂ, s⁻¹ ∈ Complex.slitPlane → DifferentiableAt ℂ U s)
    (hr : r = 1 ∨ r = 2) {a : ℝ}
    (ha : 0 < a) (ha' : a * r < 2)
    (hw : AnalyticAt ℂ W (0, y₀)) (hw₀ : 0 < (W (0, y₀)).re)
    (hw₁ : (W (0, y₀)).im = 0) :
    ∃ ε ρ C A : ℝ, ∃ c : ℕ → ℂ → ℂ, 0 < ε ∧ 0 < ρ ∧ 0 ≤ C ∧ 0 < A ∧
      AnalyticOnNhd ℂ (fun z ↦ U (z.1 ^ r * W z)) (sector a ε ×ˢ ball y₀ ρ) ∧
      (∀ j, AnalyticOnNhd ℂ (c j) (ball y₀ ρ)) ∧
      ∀ x ∈ sector a ε, ∀ y ∈ ball y₀ ρ, ∀ k : ℕ,
        ‖U (x ^ r * W (x, y)) - ∑ j ∈ Finset.range k, c j y * x ^ j‖ ^ r ≤
          C * A ^ k * k ! * (‖x‖ ^ r) ^ k := by
  obtain ⟨ε, ρ, C, A, c, hε, hρ, hC, hA, hu, hc, hb⟩ :=
    uniform_data he hr ha ha' hw hw₀ hw₁
  exact ⟨ε, ρ, C, A, c, hε, hρ, hC, hA, hu hd, hc, hb⟩

/-- Ordinary analytic terms obey the same powered estimates with no factorial
loss. This also covers analytic terms with nonzero constant coefficient. -/
theorem analytic (r : ℕ) (a : ℝ) (hw : AnalyticAt ℂ W (0, y₀)) :
    ∃ ε ρ C A : ℝ, ∃ c : ℕ → ℂ → ℂ, 0 < ε ∧ 0 < ρ ∧ 0 ≤ C ∧ 0 < A ∧
      AnalyticOnNhd ℂ W (sector a ε ×ˢ ball y₀ ρ) ∧
      (∀ j, AnalyticOnNhd ℂ (c j) (ball y₀ ρ)) ∧
      ∀ x ∈ sector a ε, ∀ y ∈ ball y₀ ρ, ∀ k : ℕ,
        ‖W (x, y) - ∑ j ∈ Finset.range k, c j y * x ^ j‖ ^ r ≤
          C * A ^ k * k ! * (‖x‖ ^ r) ^ k := by
  let M := ‖W (0, y₀)‖ + 1
  have hm : ∀ᶠ z in 𝓝 (0, y₀), ‖W z‖ < M :=
    hw.continuousAt.norm.eventually (gt_mem_nhds (lt_add_one _))
  obtain ⟨R, hR, hall⟩ := Metric.nhds_basis_closedBall.eventually_iff.mp
    (hw.eventually_analyticAt.and hm)
  have hM : 0 < M := by unfold M; positivity
  have hd (y : ℂ) (hy : y ∈ ball y₀ R) (z : ℂ) (hz : z ∈ closedBall (0 : ℂ) R) :=
    hall (show (z, y) ∈ closedBall (0, y₀) R by
      rw [← closedBall_prod_same]
      exact ⟨hz, ball_subset_closedBall hy⟩)
  refine ⟨R / 2, R, (2 * M) ^ r, (R⁻¹) ^ r,
    (fun j y ↦ taylor (fun x ↦ W (x, y)) j), by positivity, hR, by positivity,
    by positivity, ?_, ?_, ?_⟩
  · rintro ⟨x, y⟩ ⟨hx, hy⟩
    have hx' : ‖x‖ < R / 2 := hx.2.1
    exact (hd y hy x (by rw [mem_closedBall_iff_norm, sub_zero]; linarith)).1
  · intro j y hy
    have ht := iterated_partial (hd y hy 0 (mem_closedBall_self hR.le)).1 j
    have h := ht.comp (f := fun t : ℂ ↦ ((0 : ℂ), t))
      (by fun_prop : AnalyticAt ℂ (fun t : ℂ ↦ ((0 : ℂ), t)) y)
    exact h.div_const
  · intro x hx y hy k
    have hf : DifferentiableOn ℂ (fun z ↦ W (z, y)) (closedBall 0 R) := by
      intro z hz
      have ht := (hd y hy z hz).1.comp (f := fun w : ℂ ↦ (w, y))
        (by fun_prop : AnalyticAt ℂ (fun w : ℂ ↦ (w, y)) z)
      exact ht.differentiableAt.differentiableWithinAt
    have ht := taylor_bound hR hM.le hf
      (fun z hz ↦ (hd y hy z (sphere_subset_closedBall hz)).2.le) hx.2.1 k
    refine (pow_le_pow_left₀ (norm_nonneg _) ht r).trans ?_
    rw [mul_pow (2 * M), div_eq_mul_inv ‖x‖ R, pow_right_comm (‖x‖ * R⁻¹),
      mul_pow ‖x‖, mul_pow (‖x‖ ^ r)]
    calc
      _ = (2 * M) ^ r * (R⁻¹ ^ r) ^ k * (‖x‖ ^ r) ^ k := by ring
      _ ≤ _ := mul_le_mul_of_nonneg_right (le_mul_of_one_le_right (by positivity)
        (show (1 : ℝ) ≤ k.factorial by exact_mod_cast Nat.succ_le_of_lt k.factorial_pos))
          (by positivity)

end
end UnivariateML.DigammaSubstitution
