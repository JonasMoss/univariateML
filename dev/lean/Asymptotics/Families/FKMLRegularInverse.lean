module

public import Asymptotics.Families.FKMLRegularTaylor
import all Asymptotics.Families.FKMLRegularLikelihood
import all Asymptotics.Families.FKMLRegularShape
import all Asymptotics.Families.FKMLGlobalUSC
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Relative displacement of the FKML inverse at an endpoint

## Deviations
Issue #114. The estimates concern fixed observations under local changes
of all four parameters. They control the inverse probability itself,
not yet its second derivatives.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLRegular

variable {a b p α : ℝ}

/-- Bound on the combined shape and scale variation of a single tail. -/
def cost (a p : ℝ) := 2 * (1 + |log p|) * (|log p| * (1 + p ^ a))

theorem scaled_tail (hp : p ∈ Ioo (0 : ℝ) 1) (a : ℝ) {r l x : ℝ}
    (hl : |l| ≤ r) (hx : |x| ≤ r) (hr : r * (1 + |log p|) ≤ 1) :
    |exp l * tail (a + x) p - tail a p| ≤ r * cost a p := by
  have h : p ∈ Ioc (0 : ℝ) 1 := ⟨hp.1, hp.2.le⟩
  have ht (b : ℝ) : (∫ u in p..1, u ^ (b - 1)) = tail b p := by
    rw [intervalIntegral.integral_symm, tail_int h, neg_neg]
  have hn := (abs_nonneg l).trans hl
  let C := 2 * (r * (1 + |log p|))
  have hc : C * tail a p ≤ r * cost a p := by
    refine (mul_le_mul_of_nonneg_left (tail_log_bound hp a)
      (show 0 ≤ C by unfold C; positivity)).trans_eq ?_
    unfold cost C
    ring
  refine le_trans ?_ hc
  rw [← ht, ← ht, ← intervalIntegral.integral_const_mul,
    ← intervalIntegral.integral_sub ((intPower h _).symm.const_mul _) (intPower h _).symm,
    ← intervalIntegral.integral_const_mul, ← Real.norm_eq_abs]
  refine (intervalIntegral.norm_integral_le_integral_norm hp.2.le).trans ?_
  apply intervalIntegral.integral_mono_on hp.2.le
    (((intPower h _).symm.const_mul _).sub (intPower h _).symm).norm
    ((intPower h _).symm.const_mul _)
  intro u hu
  have hu0 := hp.1.trans_le hu.1
  have hu' : |log u| ≤ |log p| := by
    rw [abs_of_nonpos (log_nonpos hu0.le hu.2), abs_of_nonpos (log_nonpos hp.1.le hp.2.le)]
    exact neg_le_neg (log_le_log hp.1 hu.1)
  have he : |l + log u * x| ≤ r * (1 + |log p|) := by
    refine (abs_add_le _ _).trans ?_
    rw [abs_mul, mul_add, mul_one, mul_comm r]
    exact add_le_add hl (mul_le_mul hu' hx (abs_nonneg _) (abs_nonneg _))
  have hi : |exp (l + log u * x) - 1| ≤ C :=
    (abs_exp_sub_one_le (he.trans hr)).trans (mul_le_mul_of_nonneg_left he (by norm_num))
  have hid : exp l * u ^ (a + x - 1) - u ^ (a - 1) =
      (exp (l + log u * x) - 1) * u ^ (a - 1) := by
    rw [show a + x - 1 = x + (a - 1) by ring, rpow_add hu0, exp_add,
      ← rpow_def_of_pos hu0]
    ring
  rw [hid, norm_mul, Real.norm_eq_abs, Real.norm_of_nonneg (rpow_nonneg hu0.le _)]
  exact mul_le_mul_of_nonneg_right hi (rpow_nonneg hu0.le _)

def drift (a b p : ℝ) := 1 + cost b (1 - p) + cost a p

def trial (a b m l x y u : ℝ) := m + exp l * quantile (a + x) (b + y) u

theorem drift_bound (hp : p ∈ Ioo (0 : ℝ) 1) (a b : ℝ) {r m l x y : ℝ}
    (hm : |m| ≤ r) (hl : |l| ≤ r) (hx : |x| ≤ r) (hy : |y| ≤ r)
    (hr : r * (1 + |log p|) ≤ 1) (hr' : r * (1 + |log (1 - p)|) ≤ 1) :
    |trial a b m l x y p - quantile a b p| ≤ r * drift a b p := by
  have hp' : 1 - p ∈ Ioo (0 : ℝ) 1 := ⟨sub_pos.mpr hp.2, sub_lt_self _ hp.1⟩
  have h₁ := abs_le.mp (scaled_tail hp a hl hx hr)
  have h₂ := abs_le.mp (scaled_tail hp' b hl hy hr')
  unfold trial quantile drift
  rw [abs_le] at hm ⊢
  constructor <;> linarith

private theorem power_zero (ha : 0 < α) :
    Tendsto (fun p : ℝ ↦ p ^ α) (𝓝[>] 0) (𝓝 0) := by
  simpa [zero_rpow ha.ne'] using
    ((continuous_id.rpow_const (fun _ ↦ Or.inr ha.le)).tendsto (0 : ℝ)).mono_left
      (nhdsWithin_le_nhds (s := Ioi 0))

private theorem power_log (ha : 0 < α) :
    Tendsto (fun p : ℝ ↦ p ^ α * (1 + |log p|)) (𝓝[>] 0) (𝓝 0) := by
  have h := (power_zero ha).add (tendsto_log_mul_rpow_nhdsGT_zero ha).abs
  rw [abs_zero, add_zero] at h
  refine h.congr' ?_
  filter_upwards [self_mem_nhdsWithin] with p (hp : 0 < p)
  rw [abs_mul, abs_of_pos (rpow_pos_of_pos hp _)]
  ring

private theorem power_logs (ha : 0 < α) :
    Tendsto (fun p : ℝ ↦ p ^ α * (1 + |log p|) * |log p|) (𝓝[>] 0) (𝓝 0) := by
  have h := (power_log (half_pos ha)).mul (tendsto_log_mul_rpow_nhdsGT_zero (half_pos ha)).abs
  rw [zero_mul] at h
  refine h.congr' ?_
  filter_upwards [self_mem_nhdsWithin] with p (hp : 0 < p)
  rw [abs_mul, abs_of_pos (rpow_pos_of_pos hp _),
    show p ^ α = p ^ (α / 2) * p ^ (α / 2) by rw [← rpow_add hp, add_halves]]
  ring

theorem drift_small (b : ℝ) (hα : 0 < α) (ha : a < α) :
    Tendsto (fun p : ℝ ↦ p ^ (α - a) * drift a b p) (𝓝[>] 0) (𝓝 0) := by
  have hc : ContinuousAt (fun p : ℝ ↦ 1 + cost b (1 - p)) 0 := by
    unfold cost
    fun_prop (disch := norm_num)
  have h := ((power_zero (sub_pos.mpr ha)).mul
    (hc.tendsto.mono_left (nhdsWithin_le_nhds (s := Ioi 0)))).add
      (((power_logs (sub_pos.mpr ha)).add (power_logs hα)).const_mul 2)
  simp only [zero_mul, add_zero, mul_zero] at h
  refine h.congr' ?_
  filter_upwards [self_mem_nhdsWithin] with p (hp : 0 < p)
  unfold drift cost
  rw [show p ^ α = p ^ (α - a) * p ^ a by rw [← rpow_add hp, sub_add_cancel]]
  ring

def slopeFloor (a : ℝ) := exp (-1) * (2 : ℝ) ^ (a - 1)

theorem slopeFloor_pos (a : ℝ) : 0 < slopeFloor a := by unfold slopeFloor; positivity

variable {r m l x y u v : ℝ}

private theorem trial_deriv (a b m l x y : ℝ) (hu : u ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (trial a b m l x y)
      (exp l * (u ^ (a + x - 1) + (1 - u) ^ (b + y - 1))) u :=
  ((quantile_deriv hu).const_mul _).const_add _

private theorem trial_gap (hp : 0 < p) (hp' : 2 * p < 1)
    (ha : a + x ≤ 1) (hl : |l| ≤ r) (hx : |x| ≤ r)
    (hr : r * (1 + |log p|) ≤ 1)
    (b m y : ℝ) (hu : 0 < u) (hv : v ≤ 2 * p) (huv : u < v) :
    slopeFloor a * p ^ (a - 1) * (v - u) ≤
      trial a b m l x y v - trial a b m l x y u := by
  have hi : Icc u v ⊆ Ioo (0 : ℝ) 1 :=
    fun _ h ↦ ⟨hu.trans_le h.1, h.2.trans_lt (hv.trans_lt hp')⟩
  obtain ⟨z, hz, he⟩ := exists_hasDerivAt_eq_slope (trial a b m l x y)
    (fun z ↦ exp l * (z ^ (a + x - 1) + (1 - z) ^ (b + y - 1))) huv
    (fun _ h ↦ (trial_deriv _ _ _ _ _ _ (hi h)).continuousAt.continuousWithinAt)
    (fun _ h ↦ trial_deriv _ _ _ _ _ _ (hi (Ioo_subset_Icc_self h)))
  rw [eq_div_iff (sub_pos.mpr huv).ne'] at he
  rw [← he]
  apply mul_le_mul_of_nonneg_right _ (sub_nonneg.mpr huv.le)
  have h2 : 0 < 2 * p := by positivity
  have hlog : |log (2 * p)| ≤ |log p| := by
    rw [abs_of_nonpos (log_nonpos h2.le hp'.le), abs_of_nonpos (log_nonpos hp.le (by linarith))]
    exact neg_le_neg (log_le_log hp (by linarith))
  have harg : |l + log (2 * p) * x| ≤ 1 := by
    refine (abs_add_le _ _).trans (le_trans ?_ hr)
    rw [abs_mul, mul_add, mul_one, mul_comm r]
    exact add_le_add hl (mul_le_mul hlog hx (abs_nonneg _) (abs_nonneg _))
  calc
    _ = exp (-1) * (2 * p) ^ (a - 1) := by
      rw [mul_rpow (by norm_num : (0 : ℝ) ≤ 2) hp.le, slopeFloor, mul_assoc]
    _ ≤ exp (l + log (2 * p) * x) * (2 * p) ^ (a - 1) :=
      mul_le_mul_of_nonneg_right (exp_le_exp.mpr (abs_le.mp harg).1) (by positivity)
    _ = exp l * (2 * p) ^ (a + x - 1) := by
      rw [exp_add, ← rpow_def_of_pos h2, mul_assoc, ← rpow_add h2,
        show x + (a - 1) = a + x - 1 by ring]
    _ ≤ _ := mul_le_mul_of_nonneg_left
      ((rpow_le_rpow_of_nonpos (hu.trans hz.1) (hz.2.le.trans hv) (sub_nonpos.mpr ha)).trans
        (le_add_of_nonneg_right (rpow_nonneg (sub_nonneg.mpr (hz.2.le.trans
          (hv.trans hp'.le))) _))) (exp_pos _).le

private theorem bracket {f : ℝ → ℝ} {L D t : ℝ}
    (hp : 0 < p) (_hL : 0 < L) (hd : |f p - t| ≤ D) (hs : D ≤ L * (p / 2))
    (hc : ContinuousOn f (Icc (p / 2) (2 * p)))
    (hg : ∀ u v, 0 < u → v ≤ 2 * p → u < v → L * (v - u) ≤ f v - f u) :
    ∃ u ∈ Icc (p / 2) (2 * p), f u = t ∧ L * |u - p| ≤ D := by
  rw [abs_le] at hd
  have hl := hg (p / 2) p (by positivity) (by linarith) (by linarith)
  have hr := hg p (2 * p) hp le_rfl (by linarith)
  obtain ⟨u, hu, he⟩ := intermediate_value_Icc (show p / 2 ≤ 2 * p by linarith) hc
    (show t ∈ Icc (f (p / 2)) (f (2 * p)) from ⟨by linarith, by nlinarith⟩)
  refine ⟨u, hu, he, ?_⟩
  rcases lt_trichotomy u p with h|h|h
  · rw [abs_of_neg (sub_neg.mpr h)]
    have := hg u p ((half_pos hp).trans_le hu.1) (by linarith) h
    linarith
  · rw [h, sub_self, abs_zero, mul_zero]
    linarith
  · rw [abs_of_pos (sub_pos.mpr h)]
    have := hg p u hp hu.2 h
    linarith

/-- At the left endpoint the inverse radius, relative to the probability,
is little-o of the parameter step divided by p^α. -/
theorem left_trial (b : ℝ) (ha : a < 1) (hα : 0 < α) (haα : a < α)
    {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ p : ℝ in 𝓝[>] 0, ∀ r m l x y : ℝ, r ≤ p ^ α →
      |m| ≤ r → |l| ≤ r → |x| ≤ r → |y| ≤ r →
      ∃ u ∈ Ioo (0 : ℝ) 1, trial a b m l x y u = quantile a b p ∧
        |u - p| ≤ ε * (r / p ^ α) * p := by
  have hc : ContinuousAt (fun t : ℝ ↦ 1 + |log (1 - t)|) 0 := by
    fun_prop (disch := norm_num)
  have ht := (power_zero hα).mul (hc.tendsto.mono_left (nhdsWithin_le_nhds (s := Ioi 0)))
  rw [zero_mul] at ht
  have hL := slopeFloor_pos a
  have hδ := lt_min he (by norm_num : (0 : ℝ) < 1 / 2)
  filter_upwards [self_mem_nhdsWithin, eventually_nhdsWithin_of_eventually_nhds
    (gt_mem_nhds (by norm_num : (0 : ℝ) < 1 / 2)),
    (power_zero hα).eventually_lt_const (sub_pos.mpr ha),
    (power_log hα).eventually_lt_const zero_lt_one, ht.eventually_lt_const zero_lt_one,
    (drift_small b hα haα).eventually_lt_const (mul_pos hL hδ)]
    with p (hp : 0 < p) hp' hpa hlog hlog' hcost r m l x y hR hm hl hx hy
  have h2 : 2 * p < 1 := by linarith
  have h₁ : r * (1 + |log p|) ≤ 1 :=
    (mul_le_mul_of_nonneg_right hR (by positivity)).trans hlog.le
  have h₂ : r * (1 + |log (1 - p)|) ≤ 1 :=
    (mul_le_mul_of_nonneg_right hR (by positivity)).trans hlog'.le
  have hD := drift_bound (p := p) ⟨hp, by linarith⟩ a b hm hl hx hy h₁ h₂
  have hax : a + x ≤ 1 := by linarith [(le_abs_self x).trans hx]
  let L := slopeFloor a * p ^ (a - 1)
  have hpos : 0 < L := by unfold L; positivity
  have hr := (abs_nonneg m).trans hm
  have ht' : r * drift a b p ≤ L * (min ε (1/2) * (r / p ^ α) * p) := by
    rw [rpow_sub hp] at hcost
    have hh := mul_le_mul_of_nonneg_right hcost.le hr
    unfold L
    rw [rpow_sub_one hp.ne']
    field_simp at hh ⊢
    linarith
  have hratio : r / p ^ α ≤ 1 := (div_le_one (by positivity)).mpr hR
  have hsmall : min ε (1/2) * (r / p ^ α) * p ≤ p / 2 := by
    have hle := mul_le_of_le_one_right hδ.le hratio
    exact (mul_le_mul_of_nonneg_right (hle.trans (min_le_right _ _)) hp.le).trans_eq (by ring)
  obtain ⟨u, hu, hu', hub⟩ := bracket hp hpos hD
    (ht'.trans (mul_le_mul_of_nonneg_left hsmall hpos.le))
    (fun _ h ↦ (trial_deriv _ _ _ _ _ _
      ⟨(half_pos hp).trans_le h.1, h.2.trans_lt h2⟩).continuousAt.continuousWithinAt)
    (fun _ _ ↦ trial_gap hp h2 hax hl hx h₁ b m y)
  refine ⟨u, ⟨(half_pos hp).trans_le hu.1, hu.2.trans_lt h2⟩, hu', ?_⟩
  refine (le_of_mul_le_mul_left (hub.trans ht') hpos).trans ?_
  exact mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_right (min_le_left _ _)
    (by positivity)) hp.le

private theorem log_relative (hp : 0 < p) (hu : 0 < u) (hr : 0 ≤ r)
    (hr' : r ≤ 1 / 2) (h : |u - p| ≤ r * p) : |log u - log p| ≤ 2 * r := by
  have h1 := log_le_sub_one_of_pos (div_pos hu hp)
  have h2 := log_le_sub_one_of_pos (div_pos hp hu)
  rw [log_div hu.ne' hp.ne'] at h1
  rw [log_div hp.ne' hu.ne'] at h2
  rw [abs_le] at h ⊢
  have hl : p / 2 ≤ u := by nlinarith
  have h3 : p / u ≤ 1 + 2 * r := (div_le_iff₀ hu).mpr (by nlinarith)
  have h4 : u / p ≤ 1 + r := (div_le_iff₀ hp).mpr (by linarith)
  constructor <;> linarith

/-- Control both logs entering the log density, including the opposite end. -/
theorem left_logs (b : ℝ) (ha : a < 1) (hα : 0 < α) (haα : a < α)
    {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ p : ℝ in 𝓝[>] 0, ∀ r m l x y : ℝ, r ≤ p ^ α →
      |m| ≤ r → |l| ≤ r → |x| ≤ r → |y| ≤ r →
      ∃ u ∈ Ioo (0 : ℝ) 1, trial a b m l x y u = quantile a b p ∧
        |log u - log p| ≤ ε * (r / p ^ α) ∧
        |log (1 - u) - log (1 - p)| ≤ ε * (r / p ^ α) := by
  let δ := min (ε / 2) (1 / 2)
  have hd : 0 < δ := lt_min (half_pos he) (by norm_num)
  filter_upwards [self_mem_nhdsWithin, eventually_nhdsWithin_of_eventually_nhds
    (gt_mem_nhds (by norm_num : (0 : ℝ) < 1 / 2)), left_trial b ha hα haα hd]
    with p (hp : 0 < p) hp' hh r m l x y hR hm hl hx hy
  obtain ⟨u, hu, hu', hub⟩ := hh r m l x y hR hm hl hx hy
  have hr := (abs_nonneg m).trans hm
  have hn : 0 ≤ r / p ^ α := by positivity
  have hδ : δ * (r / p ^ α) ≤ 1 / 2 :=
    (mul_le_of_le_one_right hd.le ((div_le_one (by positivity)).mpr hR)).trans (min_le_right _ _)
  have ht : 2 * (δ * (r / p ^ α)) ≤ ε * (r / p ^ α) := by
    rw [← mul_assoc]
    exact mul_le_mul_of_nonneg_right (by linarith [show δ ≤ ε / 2 from min_le_left _ _]) hn
  have hv : |1 - u - (1 - p)| ≤ δ * (r / p ^ α) * (1 - p) := by
    rw [show 1 - u - (1 - p) = -(u - p) by ring, abs_neg]
    exact hub.trans (mul_le_mul_of_nonneg_left (by linarith) (by positivity))
  exact ⟨u, hu, hu', (log_relative hp hu.1 (by positivity) hδ hub).trans ht,
    (log_relative (by linarith) (sub_pos.mpr hu.2) (by positivity) hδ hv).trans ht⟩

variable {q : Chart}

/-- Physical observation and simultaneous bounds on both log probabilities. -/
def inverseAt (q : Chart) (h : ScoreSpace) (p B : ℝ) :=
  ∃ u ∈ Ioo (0 : ℝ) 1, physical (move q h) u = physical q p ∧
    |log u - log p| ≤ B ∧ |log (1 - u) - log (1 - p)| ≤ B

theorem inverse_left (ha : q.2.1 < 1) (hα : 0 < α) (haα : q.2.1 < α)
    {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ p : ℝ in 𝓝[>] 0, ∀ h : ScoreSpace, ‖h‖ ≤ p ^ α →
      inverseAt q h p (ε * (‖h‖ / p ^ α)) := by
  filter_upwards [left_logs q.2.2 ha hα haα he] with p hh h hr
  obtain ⟨u, hu, heq, hl⟩ := hh _ (h 0) (h 1) (h 2) (h 3) hr
    (PiLp.norm_apply_le h 0) (PiLp.norm_apply_le h 1)
    (PiLp.norm_apply_le h 2) (PiLp.norm_apply_le h 3)
  refine ⟨u, hu, ?_, hl⟩
  unfold trial quantile at heq
  simp only [physical, move]
  linear_combination q.1.2 * heq

theorem inverse_right (hb : q.2.2 < 1) (hα : 0 < α) (hbα : q.2.2 < α)
    {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ p : ℝ in 𝓝[>] 0, ∀ h : ScoreSpace, ‖h‖ ≤ p ^ α →
      inverseAt q h (1 - p) (ε * (‖h‖ / p ^ α)) := by
  filter_upwards [left_logs q.2.1 hb hα hbα he] with p hh h hr
  obtain ⟨u, hu, heq, hl, hr'⟩ := hh _ (-h 0) (h 1) (h 3) (h 2) hr
    (by rw [abs_neg]; exact PiLp.norm_apply_le h 0) (PiLp.norm_apply_le h 1)
    (PiLp.norm_apply_le h 3) (PiLp.norm_apply_le h 2)
  refine ⟨1 - u, ⟨sub_pos.mpr hu.2, sub_lt_self _ hu.1⟩, ?_, hr', by simpa using hl⟩
  unfold trial quantile at heq
  simp only [physical, move, sub_sub_cancel]
  linear_combination -q.1.2 * heq

private theorem log_sum_bound {s t S T B : ℝ} (hs : 0 < s) (ht : 0 < t)
    (hS : 0 < S) (hT : 0 < T) (h₁ : log S - log s ≤ B) (h₂ : log T - log t ≤ B) :
    log (S + T) - log (s + t) ≤ B := by
  have aux {z w : ℝ} (hz : 0 < z) (hw : 0 < w) (h : log z - log w ≤ B) :
      z ≤ exp B * w := by
    have := exp_le_exp.mpr (sub_le_iff_le_add.mp h)
    rwa [exp_log hz, exp_add, exp_log hw] at this
  rw [sub_le_iff_le_add, ← log_exp B, ← log_mul (exp_pos _).ne' (add_pos hs ht).ne', mul_add]
  exact log_le_log (add_pos hS hT) (add_le_add (aux hS hs h₁) (aux hT ht h₂))

private theorem log_term {B : ℝ} (hp : 0 < p) (hu : 0 < u)
    (h : |log u - log p| ≤ B) (a x : ℝ) :
    |log (u ^ (a + x - 1)) - log (p ^ (a - 1))| ≤
      |a + x - 1| * B + |x| * |log p| := by
  rw [log_rpow hu, log_rpow hp, show (a + x - 1) * log u - (a - 1) * log p =
    (a + x - 1) * (log u - log p) + x * log p by ring]
  refine (abs_add_le _ _).trans ?_
  rw [abs_mul, abs_mul]
  exact add_le_add (mul_le_mul_of_nonneg_left h (abs_nonneg _)) le_rfl

/-- Transfer inverse control directly to the log density. The log of
the sum of the two slope terms is 1-Lipschitz in their log coordinates
with respect to the maximum norm. -/
theorem inverseAt.log_bound {h : ScoreSpace} {B : ℝ}
    (hi : inverseAt q h p B) (hs : 0 < q.1.2) (hp : p ∈ Ioo (0 : ℝ) 1) :
    |logAt q p h - logAt q p 0| ≤ |h 1| +
      max (|q.2.1 + h 2 - 1| * B + |h 2| * |log p|)
        (|q.2.2 + h 3 - 1| * B + |h 3| * |log (1 - p)|) := by
  obtain ⟨u, hu, he, hl, hr⟩ := hi
  have h₁ := abs_le.mp (log_term hp.1 hu.1 hl q.2.1 (h 2))
  have h₂ := abs_le.mp (log_term (sub_pos.mpr hp.2) (sub_pos.mpr hu.2) hr q.2.2 (h 3))
  have hscale : 0 < (move q h).1.2 := mul_pos hs (exp_pos _)
  have hm : logAt q p h = -(log q.1.2 + h 1) -
      log (slopeQ (q.2.1 + h 2) (q.2.2 + h 3) u) := by
    erw [logAt, ← he, density_formula hscale hu, FKMLGlobal.weight, log_inv,
      log_mul hscale.ne' (slopeQ_pos (move q h).2.1 (move q h).2.2 hu).ne']
    simp only [move, log_mul hs.ne' (exp_pos _).ne', log_exp, slopeQ]
    ring
  have hz : logAt q p 0 = -log q.1.2 - log (slopeQ q.2.1 q.2.2 p) := by
    erw [logAt, move_zero, density_formula hs hp, FKMLGlobal.weight, log_inv,
      log_mul hs.ne' (slopeQ_pos q.2.1 q.2.2 hp).ne']
    unfold slopeQ
    ring
  rw [hm, hz, show ∀ a b c d : ℝ, -(a + b) - c - (-a - d) = -(b + (c - d)) from
    fun _ _ _ _ ↦ by ring, abs_neg]
  refine (abs_add_le _ _).trans (add_le_add le_rfl ?_)
  unfold slopeQ
  rw [abs_le, neg_le, neg_sub]
  constructor
  · exact log_sum_bound (rpow_pos_of_pos hu.1 _) (rpow_pos_of_pos (sub_pos.mpr hu.2) _)
      (rpow_pos_of_pos hp.1 _) (rpow_pos_of_pos (sub_pos.mpr hp.2) _)
      (le_max_of_le_left (by linarith only [h₁.1])) (le_max_of_le_right (by linarith only [h₂.1]))
  · exact log_sum_bound (rpow_pos_of_pos hp.1 _) (rpow_pos_of_pos (sub_pos.mpr hp.2) _)
      (rpow_pos_of_pos hu.1 _) (rpow_pos_of_pos (sub_pos.mpr hu.2) _)
      (le_max_of_le_left h₁.2) (le_max_of_le_right h₂.2)

end Asymptotics.FKMLRegular
