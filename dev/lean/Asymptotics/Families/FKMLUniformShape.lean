module

public import Asymptotics.Families.FKMLUniformScore
public import Asymptotics.Families.FKMLUniformSlice
import all Asymptotics.Families.TukeyAliasEnvelope
import all Asymptotics.Families.FKMLUniformSlice
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Two independent FKML shape perturbations at fixed endpoints

## Deviations
The quadratic bound controls the order of the remainder for strictly
interior data without identifying its limiting coefficient.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.Threshold
namespace Asymptotics.FKMLGlobal.Uniform.Cone
open TukeyLambdaRegular

variable {c d p u : ℝ}

def cost (c p : ℝ) := ((1 + c)⁻¹ - 1) * log p

private theorem bounds_cost (hc : 0 ≤ c) (hd : 0 ≤ d)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hu : u ∈ Ioo (0 : ℝ) 1)
    (he : (2 + c + d) * u = (1 + c) * p ^ ((1 + c)⁻¹) + (1 + d) * (1 - (1 - p) ^ ((1 + d)⁻¹))) :
    0 ≤ cost c p ∧ cost c p ≤ c * (-log u) ∧
    c * (-log u) - cost c p ≤ c * (c * (-log u) + d) := by
  have ha : 0 < (1 + c)⁻¹ := by positivity
  have hb : 0 < (1 + d)⁻¹ := by positivity
  have ha1 : (1 + c)⁻¹ ≤ 1 := inv_le_one_of_one_le₀ (by linarith)
  have hb1 : (1 + d)⁻¹ ≤ 1 := inv_le_one_of_one_le₀ (by linarith)
  have ht : p ≤ p ^ ((1 + c)⁻¹) := by
    simpa using rpow_le_rpow_of_exponent_ge hp.1 hp.2.le ha1
  have hv : 1 - p ≤ (1 - p) ^ ((1 + d)⁻¹) := by
    simpa using rpow_le_rpow_of_exponent_ge (sub_pos.mpr hp.2) (sub_le_self 1 hp.1.le) hb1
  have hl : u ≤ p ^ ((1 + c)⁻¹) := by
    apply le_of_mul_le_mul_left _ (show 0 < 2 + c + d by positivity)
    nlinarith [mul_le_mul_of_nonneg_left (show 1 - (1 - p) ^ ((1 + d)⁻¹) ≤ p ^ ((1 + c)⁻¹)
      by linarith) (show 0 ≤ 1 + d by positivity)]
  have hw := rpow_one_add_le_one_add_mul_self (show -1 ≤ -p by linarith [hp.2]) hb.le hb1
  rw [← sub_eq_add_neg] at hw
  have hq : p ≤ (1 + d) * u := by
    have hk := mul_le_mul_of_nonneg_left hw (show 0 ≤ 1 + d by positivity)
    rw [mul_add, ← mul_assoc (1 + d) _ (-p), mul_inv_cancel₀ (by positivity)] at hk
    have h : (2 + c) * p ≤ (2 + c + d) * u := by nlinarith [mul_le_mul_of_nonneg_left ht hc]
    apply le_of_mul_le_mul_left _ (show 0 < 2 + c by positivity)
    nlinarith [mul_nonneg (mul_nonneg hc hd) hu.1.le, mul_nonneg hd hu.1.le]
  have h1 := log_le_log hu.1 hl
  rw [log_rpow hp.1] at h1
  have h2 := log_le_log hp.1 hq
  rw [log_mul (by positivity) hu.1.ne'] at h2
  have h3 : log p ≤ d + log u := by linarith [log_le_sub_one_of_pos (show 0 < 1 + d by positivity)]
  have h4 : cost c p = c * (-((1 + c)⁻¹ * log p)) := by
    unfold cost
    field_simp
    ring
  rw [h4]
  refine ⟨mul_nonneg hc (neg_nonneg.mpr (mul_nonpos_of_nonneg_of_nonpos ha.le
    (log_nonpos hp.1.le hp.2.le))), mul_le_mul_of_nonneg_left (neg_le_neg h1) hc, ?_⟩
  rw [← mul_sub]
  apply mul_le_mul_of_nonneg_left _ hc
  have hi : 1 - c ≤ (1 + c)⁻¹ := by
    rw [← one_div, le_div_iff₀ (by positivity)]
    nlinarith [sq_nonneg c]
  nlinarith [mul_le_mul_of_nonpos_right hi (log_nonpos hu.1.le hu.2.le),
    mul_le_mul_of_nonneg_left h3 ha.le, mul_le_mul_of_nonneg_right ha1 hd]

private theorem envelope {a b x y : ℝ} (hc : 0 ≤ c) (hd : 0 ≤ d)
    (hx : 0 ≤ x) (hy : 0 ≤ y)
    (ha : 0 ≤ a ∧ a ≤ c * x ∧ c * x - a ≤ c * (c * x + d))
    (hb : 0 ≤ b ∧ b ≤ d * y ∧ d * y - b ≤ d * (d * y + c)) :
    let z := (c + d) / 2
    let g := log (1 + z) - (log (exp a + exp b) - log 2)
    |g - (c * (1 - x) / 2 + d * (1 - y) / 2)| ≤ 2 * (c + d) ^ 2 * (1 + x + y) ^ 2 := by
  intro z g
  obtain ⟨hl, _, hr⟩ := Alias.log_pair ha.1 hb.1
  have hz : 0 ≤ z := by unfold z; positivity
  have hh := log_le_sub_one_of_pos (show 0 < 1 + z by positivity)
  have hq : z - z ^ 2 ≤ log (1 + z) := by
    have h := log_le_sub_one_of_pos (show 0 < (1 + z)⁻¹ by positivity)
    rw [log_inv] at h
    have he : (1 + z)⁻¹ ≤ 1 - z + z ^ 2 := by
      rw [← one_div, div_le_iff₀ (by positivity)]
      nlinarith [pow_nonneg hz 3]
    linarith
  have h1 : 1 ≤ (1 + x + y) ^ 2 := by nlinarith
  have h2 : (a + b) ^ 2 ≤ ((c + d) * (1 + x + y)) ^ 2 := by
    apply pow_le_pow_left₀ (add_nonneg ha.1 hb.1)
    nlinarith [ha.2.1, hb.2.1, mul_nonneg hc hy, mul_nonneg hd hx]
  rw [mul_pow] at h2
  have h3 : c * (c * x + d) + d * (d * y + c) ≤ (c + d) ^ 2 * (1 + x + y) ^ 2 := by
    apply le_trans _ (mul_le_mul_of_nonneg_left
      (show 1 + x + y ≤ (1 + x + y) ^ 2 by nlinarith) (sq_nonneg (c + d)))
    nlinarith [mul_nonneg (sq_nonneg c) hy, mul_nonneg (sq_nonneg d) hx,
      mul_nonneg (mul_nonneg hc hd) hx, mul_nonneg (mul_nonneg hc hd) hy]
  unfold g
  unfold z at *
  have hh' := mul_le_mul_of_nonneg_left h1 (sq_nonneg (c + d))
  rw [abs_le]
  constructor <;> linarith [ha.2.1, hb.2.1, ha.2.2, hb.2.2, sq_nonneg (c + d)]

abbrev UnitI := Set.Icc (0 : ℝ) 1
abbrev Box := UnitI × UnitI
def radius (k : Box) : ℝ := k.1
def a (k : Box) : ℝ := k.2
def b (k : Box) : ℝ := 1 - a k
def dir (k : Box) : Pair := fun i ↦ if i then b k else a k
def delta (k : Box) := radius k • dir k
def model (k : Box) := chart 0 1 (delta k)
def rel (k : Box) (u : ℝ) := density u (model k)
def lin (k : Box) (u : ℝ) := a k * left u + b k * right u

variable (k : Box)

theorem valid : delta k ∈ feasible (fun _ ↦ true) := by
  have ht := k.1.2.1
  have hl := k.2.2.1
  have hr := k.2.2.2
  intro i
  simp only [delta, Pi.smul_apply, smul_eq_mul, radius, dir, a, b]
  exact ⟨mul_nonneg ht (by split <;> first | exact sub_nonneg.mpr hr | exact hl), by simp⟩

theorem dom : model k ∈ domain := (chart_mem zero_lt_one (valid k)).1

theorem witness (hu : u ∈ Ioo (0 : ℝ) 1) :
    ∃ p ∈ Ioo (0 : ℝ) 1, FKMLGlobal.physical (model k) p = u := by
  obtain ⟨hl, hr⟩ := chart_ends (valid k) 0 1
  change (model k).1.1 - (model k).1.2 / (model k).2.1 = 0 at hl
  change (model k).1.1 + (model k).1.2 / (model k).2.2 = 1 at hr
  exact interior_witness (dom k) (.inr (by linarith [hu.1])) (.inr (by linarith [hu.2]))

open Classical in
def rank (k : Box) (u : ℝ) := if h : u ∈ Ioo (0 : ℝ) 1 then (witness k h).choose else 0

theorem spec (hu : u ∈ Ioo (0 : ℝ) 1) :
    rank k u ∈ Ioo (0 : ℝ) 1 ∧ FKMLGlobal.physical (model k) (rank k u) = u := by
  rw [rank, dite_eq_left hu]
  exact (witness k hu).choose_spec

theorem eqn (h : FKMLGlobal.physical (model k) p = u) :
    (2 + delta k false + delta k true) * u =
      (1 + delta k false) * p ^ ((1 + delta k false)⁻¹) +
      (1 + delta k true) * (1 - (1 - p) ^ ((1 + delta k true)⁻¹)) := by
  have hl := (valid k false).1
  have hr := (valid k true).1
  rw [← h]
  simp only [FKMLGlobal.physical, model, chart, tail,
    ite_eq_right (show (1 + delta k false)⁻¹ ≠ 0 by positivity),
    ite_eq_right (show (1 + delta k true)⁻¹ ≠ 0 by positivity), div_inv_eq_mul]
  field_simp
  ring

def meanExp (k : Box) (p : ℝ) :=
  (exp (cost (delta k false) p) + exp (cost (delta k true) (1 - p))) / 2

theorem decomp (hp : p ∈ Ioo (0 : ℝ) 1) (h : FKMLGlobal.physical (model k) p = u) :
    rel k u = (1 + radius k / 2) / meanExp k p := by
  have hsum : delta k false + delta k true = radius k := by
    simp [delta, dir, b];ring
  have hl := (valid k false).1
  have hr := (valid k true).1
  rw [rel, ← h, density_on (dom k) hp, ← hsum]
  simp only [weight, model, chart, meanExp, cost, rpow_def_of_pos hp.1,
    rpow_def_of_pos (sub_pos.mpr hp.2), mul_comm (log p), mul_comm (log (1 - p))]
  field_simp
  ring

theorem log_bound (hu : u ∈ Ioo (0 : ℝ) 1) :
    |log (rel k u) - radius k * lin k u| ≤
      2 * radius k ^ 2 * Alias.weight u ^ 2 := by
  obtain ⟨hp, he⟩ := spec k hu
  have hl := (valid k false).1
  have hr := (valid k true).1
  have ha := bounds_cost hl hr hp hu (eqn k he)
  have hb := bounds_cost hr hl
    (show 1 - rank k u ∈ Ioo (0 : ℝ) 1 from ⟨sub_pos.mpr hp.2, sub_lt_self _ hp.1⟩)
    (show 1 - u ∈ Ioo (0 : ℝ) 1 from ⟨sub_pos.mpr hu.2, sub_lt_self _ hu.1⟩) (by
      rw [sub_sub_cancel]
      linarith [eqn k he])
  have ht := envelope hl hr (neg_nonneg.mpr (log_nonpos hu.1.le hu.2.le))
    (neg_nonneg.mpr (log_nonpos (sub_nonneg.mpr hu.2.le) (sub_le_self _ hu.1.le))) ha hb
  have hsum : delta k false + delta k true = radius k := by
    simp [delta, dir, b];ring
  have h0 : 0 ≤ radius k := k.1.2.1
  rw [decomp k hp he, log_div (by positivity) (by unfold meanExp; positivity),
    meanExp, log_div (by positivity) (by norm_num)]
  dsimp only at ht
  rw [hsum] at ht
  convert ht using 2
  · simp only [lin, left, right, delta, Pi.smul_apply, smul_eq_mul, dir,
      Bool.false_eq_true, ite_false, ite_true]
    ring
  · unfold Alias.weight; ring

@[fun_prop] theorem radius_cont : Continuous radius := by unfold radius;fun_prop
@[fun_prop] theorem a_cont : Continuous a := by unfold a;fun_prop
@[fun_prop] theorem b_cont : Continuous b := by unfold b;fun_prop
@[fun_prop] theorem delta_cont (i : Bool) : Continuous (fun k ↦ delta k i) := by
  simp only [delta, dir, Pi.smul_apply, smul_eq_mul]
  split <;> fun_prop

@[fun_prop] theorem model_cont : Continuous model := by
  have h (k : Box) (i : Bool) := (valid k i).1
  unfold model chart
  dsimp only
  fun_prop (disch := intro k; have hl := h k false; have hr := h k true; positivity)

theorem rank_cont (hu : u ∈ Ioo (0 : ℝ) 1) : Continuous (fun k ↦ rank k u) := by
  apply continuous_iff_continuousAt.mpr
  intro z
  obtain ⟨hp, he⟩ := spec z hu
  have hc (p : ℝ) (h : p ∈ Ioo (0 : ℝ) 1) :
      Tendsto (fun k ↦ FKMLGlobal.physical (model k) p) (𝓝 z)
        (𝓝 (FKMLGlobal.physical (model z) p)) :=
    (physical_continuousAt h).tendsto.comp
      ((model_cont.tendsto z).prodMk_nhds tendsto_const_nhds)
  apply tendsto_order.mpr
  constructor
  · intro x hx
    obtain ⟨y, hy, hy'⟩ := exists_between (max_lt hx hp.1)
    have hm : y ∈ Ioo (0 : ℝ) 1 := ⟨(max_lt_iff.mp hy).2, hy'.trans hp.2⟩
    have hl := (physical_strictMono (dom z) hm hp hy').trans_eq he
    filter_upwards [(hc y hm).eventually (gt_mem_nhds hl)] with k hk
    exact (max_lt_iff.mp hy).1.trans ((physical_strictMono (dom k)).lt_iff_lt
      hm (spec k hu).1 |>.mp (hk.trans_eq (spec k hu).2.symm))
  intro x hx
  obtain ⟨y, hy, hy'⟩ := exists_between (lt_min hx hp.2)
  have hm : y ∈ Ioo (0 : ℝ) 1 := ⟨hp.1.trans hy, (lt_min_iff.mp hy').2⟩
  have hl := he.symm.trans_lt (physical_strictMono (dom z) hp hm hy)
  filter_upwards [(hc y hm).eventually (lt_mem_nhds hl)] with k hk
  exact ((physical_strictMono (dom k)).lt_iff_lt (spec k hu).1 hm |>.mp
    ((spec k hu).2.trans_lt hk)).trans (lt_min_iff.mp hy').1

theorem rank_zero (hu : u ∈ Ioo (0 : ℝ) 1) (ht : radius k = 0) : rank k u = u := by
  have h := eqn k (spec k hu).2
  simp [delta, ht] at h
  linarith

theorem rel_pos (hu : u ∈ Ioo (0 : ℝ) 1) : 0 < rel k u :=
  (chart_density zero_lt_one (valid k) u).mpr ⟨.inl hu.1, .inl hu.2⟩

theorem rel_mass : (∫ u, rel k u ∂uniformLaw 0 1) = 1 := by
  have h := density_integral (dom k)
  rw [uniformLaw, sub_zero, ENNReal.ofReal_one, inv_one, one_smul,
    ← integral_Icc_eq_integral_Ioo]
  refine Eq.trans (setIntegral_eq_integral_of_forall_compl_eq_zero fun x hx ↦ ?_) h
  exact le_antisymm (le_of_not_gt fun hp ↦ hx (by
    obtain ⟨hl, hr⟩ := (chart_density zero_lt_one (valid k) x).mp hp
    exact ⟨hl.elim le_of_lt (fun e ↦ e.1.le), hr.elim le_of_lt (fun e ↦ e.1.le)⟩))
    (density_nonneg (dom k) x)

theorem log_linear (hu : u ∈ Ioo (0 : ℝ) 1) :
    |log (rel k u)| ≤ radius k * Alias.weight u ∧ rel k u ≤ 2 := by
  obtain ⟨hp, he⟩ := spec k hu
  have hl := (valid k false).1
  have hr := (valid k true).1
  have ha := bounds_cost hl hr hp hu (eqn k he)
  have hb := bounds_cost hr hl
    (show 1 - rank k u ∈ Ioo (0 : ℝ) 1 from ⟨sub_pos.mpr hp.2, sub_lt_self _ hp.1⟩)
    (show 1 - u ∈ Ioo (0 : ℝ) 1 from ⟨sub_pos.mpr hu.2, sub_lt_self _ hu.1⟩) (by
      rw [sub_sub_cancel]
      linarith [eqn k he])
  have hsum : delta k false + delta k true = radius k := by
    simp [delta, dir, b];ring
  have h0 : 0 ≤ radius k := k.1.2.1
  have h1 : radius k ≤ 1 := k.1.2.2
  have hm : 1 ≤ meanExp k (rank k u) := by
    unfold meanExp
    linarith [Real.one_le_exp_iff.mpr ha.1, Real.one_le_exp_iff.mpr hb.1]
  rw [decomp k hp he]
  refine ⟨?_,(div_le_iff₀ (by linarith : 0 < meanExp k (rank k u))).mpr (by linarith)⟩
  rw [log_div (by positivity) (by linarith)]
  have hh := (Alias.log_pair ha.1 hb.1).2.1
  have ht : log (meanExp k (rank k u)) ≤ radius k * (Alias.weight u - 1) := by
    unfold meanExp Alias.weight
    rw [log_div (by positivity) (by norm_num), ← hsum]
    linarith [ha.2.1,hb.2.1,mul_nonpos_of_nonneg_of_nonpos hl
      (log_nonpos (sub_nonneg.mpr hu.2.le) (sub_le_self _ hu.1.le)),
      mul_nonpos_of_nonneg_of_nonpos hr (log_nonpos hu.1.le hu.2.le)]
  rw [abs_le]
  constructor <;> linarith [log_nonneg hm,log_nonneg (show 1 ≤ 1 + radius k / 2 by linarith),
    log_le_sub_one_of_pos (show 0 < 1 + radius k / 2 by positivity),
    mul_le_mul_of_nonneg_left (Alias.weight_one hu) h0]

end Asymptotics.FKMLGlobal.Uniform.Cone
