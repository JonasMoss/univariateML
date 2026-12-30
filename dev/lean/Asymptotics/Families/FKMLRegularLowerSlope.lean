module

public import Asymptotics.Families.FKMLRegularLowerStationary
public import Asymptotics.Face.ActiveSelection
import Mathlib.Tactic

set_option linter.style.header false

/-!
# From the inward FKML step to a one-sided residual

Apply the uniform quadratic expansion at the fitted and perturbed
points. The step size is fixed on the root-n scale before choosing
the expansion accuracy, independently of the fitted slack.

## Deviations
The two physical shapes must both be below one half. The direction
has zero location component and is locally feasible on both sides.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal RealInnerProductSpace
open Asymptotics.Face
namespace Asymptotics.FKMLRegular.Lower

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (s : IIDSample P unitLaw) {q z : Chart} {b : Holds} {w : Ω} {n : ℕ} {v : ScoreSpace}

theorem step_size {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
    {J : E →L[ℝ] E} (H : Information J) (d : E) (B : ℝ) {ε : ℝ} (he : 0 < ε) :
    ∃ δ ∈ Ioc (0 : ℝ) 1, ∃ η > (0 : ℝ), ∀ Z x : E,
      criterion J Z (x + δ • d) ≤ criterion J Z x + B * δ ^ 2 + 3 * η →
      -ε ≤ ⟪Z - J x, d⟫ := by
  let C := B + |⟪J d, d⟫| + 1
  have ht : Tendsto (fun y : ℝ ↦ C * y) (𝓝[>] 0) (𝓝 0) := by
    have hc : Continuous (fun y : ℝ ↦ C * y) := by fun_prop
    simpa using hc
      |>.continuousWithinAt (x := 0) (s := Ioi 0) |>.tendsto
  obtain ⟨δ, hd, hc⟩ := ((show ∀ᶠ x : ℝ in 𝓝[>] 0, x ∈ Ioo 0 1 from
    (Ioo_mem_nhdsGT (by norm_num : (0 : ℝ) < 1))).and
    (ht.eventually_lt_const (half_pos he))).exists
  have hδ := hd.1
  refine ⟨δ, ⟨hδ, hd.2.le⟩, δ * ε / 6, by positivity, fun Z x h ↦ ?_⟩
  have hi := criterion_sub H Z (x + δ • d) x
  rw [add_sub_cancel_left, map_smul, real_inner_smul_left, real_inner_smul_right,
    real_inner_smul_right, ← neg_sub Z (J x), inner_neg_left] at hi
  have hh := mul_le_mul_of_nonneg_right hc.le hδ.le
  unfold C at hh
  apply le_of_mul_le_mul_left _ hδ
  linarith only [hh, hi, h, mul_le_mul_of_nonneg_right (neg_le_abs ⟪J d, d⟫) (sq_nonneg δ),
    mul_nonneg (abs_nonneg ⟪J d, d⟫) (sq_nonneg δ), sq_nonneg δ]

def scaled (q z : Chart) (n : ℕ) := √(n : ℝ) • offset q z

def likelihood (q : Chart) (n : ℕ) (w : Ω) (x : ScoreSpace) :=
  ∑ i ∈ Finset.range n, logAt q (s.obs i w) ((√(n : ℝ))⁻¹ • x)

private theorem move_add (q : Chart) (x : ScoreSpace) (hv : v 0 = 0) (r : ℝ) :
    move q (x + r • v) = move (move q x) (r • v) := by
  simp [move, exp_add, hv, mul_assoc, add_assoc]

private theorem compare (hq : q ∈ domain) (hz : z ∈ domain ∩ b.set)
    (hm : IsMaxOn (extendedTotal (observed s hq) logE n w) (domain ∩ b.set) z)
    (hv : ∀ᶠ r : ℝ in 𝓝 0, move z (r • v) ∈ domain ∩ b.set) (hd : v 0 = 0)
    {W : ℕ → ℝ} {K δ : ℝ} (hn : 0 < n) (hδ : 0 < δ)
    (hc : ∀ i < n, Window.Center q (s.obs i w) z (W i))
    (hw : (∑ i ∈ Finset.range n, W i ^ 2) ≤ n * K)
    (hs : ∀ i < n, ‖((√(n : ℝ))⁻¹ * δ) • v‖ * W i ≤ 1 / 100) :
    likelihood s q n w (scaled q z n) ≤ likelihood s q n w (scaled q z n + δ • v) +
      181 * ‖v‖ ^ 2 * K * δ ^ 2 := by
  have h₀ : 0 < (n : ℝ) := by positivity
  have h₁ : 0 < √(n : ℝ) := by positivity
  have hy := trial_bound s hq hz hm hv hc hs
  have hx : (√(n : ℝ))⁻¹ • scaled q z n = offset q z := inv_smul_smul₀ h₁.ne' _
  simp only [likelihood, smul_add, smul_smul, hx, logAt, move_add q _ hd, move_offset hq.1 hz.1]
  apply hy.trans
  apply add_le_add le_rfl
  apply (mul_le_mul_of_nonneg_left hw (by positivity)).trans
  rw [norm_smul, Real.norm_of_nonneg (by positivity), mul_pow, mul_pow, inv_pow, sq_sqrt h₀.le]
  exact le_of_eq (by field_simp)


theorem slope (hq : q ∈ domain)
    (ha : q.2.1 ∈ Ico (-1 : ℝ) (1 / 2)) (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    {R ε : ℝ} (hR : 0 < R) (he : 0 < ε) (hd : v 0 = 0) :
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ z ∈ domain ∩ b.set,
      IsMaxOn (extendedTotal (observed s hq) logE n w) (domain ∩ b.set) z →
      ‖scaled q z n‖ ≤ R → (∀ᶠ r : ℝ in 𝓝 0, move z (r • v) ∈ domain ∩ b.set) →
      -ε ≤ ⟪normalizedScore s (scoreVector q.2.1 q.2.2) n w -
        fisherOperator q (scaled q z n), v⟫ := by
  let T := R + ‖v‖
  have ht : 0 < T := by unfold T; positivity
  obtain ⟨K, _, hk⟩ := Window.sample s hq (d := 1 / 2) ⟨by norm_num, by norm_num⟩
    (max_lt ha.2 hb.2) ht
  obtain ⟨δ, hδ, η, hη, hh⟩ := step_size (fisherInfo ha hb) v (181 * ‖v‖ ^ 2 * K) he
  filter_upwards [hk, fisher_expansion hq.1 ha hb s] with w hw hLAN
  filter_upwards [hw, hLAN T ht η hη, eventually_gt_atTop 0] with n hn hl hn₀ z hz hm hr hv
  obtain ⟨W, hw, hs, hc⟩ := hn
  have h₀ : 0 < √(n : ℝ) := by positivity
  let x := scaled q z n
  have hx : ‖x‖ ≤ T := hr.trans (le_add_of_nonneg_right (norm_nonneg _))
  have hdv : ‖δ • v‖ ≤ ‖v‖ := by
    rw [norm_smul, Real.norm_of_nonneg hδ.1.le]
    exact mul_le_of_le_one_left (norm_nonneg _) hδ.2
  have hy : ‖x + δ • v‖ ≤ T := (norm_add_le _ _).trans (add_le_add hr hdv)
  have hoff : ‖offset q z‖ ≤ T / √(n : ℝ) := by
    rw [le_div_iff₀ h₀, mul_comm]
    simpa only [x, scaled, norm_smul, Real.norm_of_nonneg h₀.le] using hx
  have hcent := hc _ hoff (by rw [move_offset hq.1 hz.1]; exact hz.1)
  rw [move_offset hq.1 hz.1] at hcent
  have hstep : ‖((√(n : ℝ))⁻¹ * δ) • v‖ ≤ T / √(n : ℝ) := by
    rw [← smul_smul, norm_smul, Real.norm_of_nonneg (by positivity), div_eq_inv_mul]
    exact mul_le_mul_of_nonneg_left (hdv.trans (le_add_of_nonneg_left hR.le)) (by positivity)
  have hcomp := compare s hq hz hm hv hd hn₀ hδ.1 (W := W) (fun i hi ↦ hcent i hi
    (by rcases le_total (s.obs i w) (1 / 2) with h | h
        · exact .inl ⟨le_max_left _ _, by linarith⟩
        · exact .inr ⟨le_max_right _ _, h⟩)) hw
    (fun i hi ↦ (mul_le_mul_of_nonneg_right hstep (zero_le_one.trans (hs i hi).1)).trans
      (hs i hi).2)
  apply hh
  have h₁ := (abs_le.mp (hl x hx)).1
  have h₂ := (abs_le.mp (hl _ hy)).2
  rw [Finset.sum_sub_distrib] at h₁ h₂
  unfold likelihood at hcomp
  unfold criterion
  unfold x at h₁ h₂
  linarith only [h₁, h₂, hcomp, hη]

end Asymptotics.FKMLRegular.Lower
