module

public import Asymptotics.Families.FKMLBothNear
public import Asymptotics.Families.FKMLBothSlope
public import Asymptotics.Families.FKMLBothPenalty
import all Asymptotics.Families.FKMLBothPenalty
import all Asymptotics.Families.FKMLShiftLeft
import all Asymptotics.Families.FKMLFastPath
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Likelihood comparison near the fast endpoint with both shapes free

## Deviations
Issue #114. The fast end is on the left. Location and scale are fixed.
The fitted observation may be arbitrarily close to its support limit.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {t r p u v m b x : ℝ}

private theorem gap_both (ht : 0 < t) (r p : ℝ) :
    gap t r p = 1 + t * quantile t r p :=
  gap_eq ht (by simp [std, physical, quantile])

/-- Existence of a nearby fast-only probability uses just positivity of
the fitted fast gap. Its position does not depend on the fitted slow shape. -/
private theorem fast_only (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1)
    {e : ℝ} (he : e ∈ Ioo (0 : ℝ) 1) :
    ∃ d ∈ Ioc (0 : ℝ) e, ∀ p ∈ Ioo (0 : ℝ) d, ∀ m : ℝ, |m| ≤ d →
      0 < t + m ∧ (0 < 1 + (t + m) * quantile t r p →
        ∃ v ∈ Ioo (0 : ℝ) e, quantile (t + m) r v = quantile t r p) := by
  obtain ⟨d, hd, h⟩ := fast_radius ht hr he.1
  have h0 : 0 < e := he.1
  refine ⟨min d ((1 - t) / 2), ⟨lt_min hd.1 (half_pos (sub_pos.mpr ht.2)),
    (min_le_left _ _).trans (by linarith [hd.2])⟩, ?_⟩
  intro p hp m hm
  have hm' := (le_min_iff.mp hm).1
  have ha : 0 < t + m := by linarith [ht.1, (abs_le.mp hm').1, hd.2, he.2]
  have ha' : t + m ≤ 1 := by linarith [ht.2, (abs_le.mp (le_min_iff.mp hm).2).2]
  refine ⟨ha, fun hpos ↦ ?_⟩
  obtain ⟨_, hsmall, hx⟩ := h p ⟨hp.1, (lt_min_iff.mp hp.2).1⟩
  have hmQ : m * quantile t r p ≤ d * 2 := by
    apply (le_abs_self _).trans
    rw [abs_mul]
    exact mul_le_mul hm' hx (abs_nonneg _) hd.1.le
  have hge : e ≤ gap (t + m) r e :=
    (self_le_rpow_of_le_one he.1.le he.2.le ha').trans (power_le_gap ha hr ⟨he.1.le, he.2⟩)
  rw [gap_both (show 0 < t by linarith [ht.1])] at hsmall
  obtain ⟨v, hv, hq⟩ := shifted_exists ha r he hpos (by linarith [hd.2])
  rw [gap_both ha, add_right_inj] at hq
  exact ⟨v, hv, mul_left_cancel₀ ha.ne' hq⟩

private theorem slow_at_moved (hq : q ∈ domain) (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ K > (0 : ℝ), ∃ e > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) e, ∀ v ∈ Ioo (0 : ℝ) e,
      ∀ m x : ℝ, |m| ≤ e → |x| ≤ e →
      quantile (q.2.1 + m) q.2.2 v = quantile q.2.1 q.2.2 p →
      |logAt q p (stepBoth m x) - logAt q p (stepBoth m 0) - x * rightScore q.2.1 q.2.2 p| ≤
        K * (m ^ 2 + x ^ 2) := by
  obtain ⟨C,hC,d,hd,h⟩ := both_near hq.1 ht hr
  obtain ⟨L,hL,a,ha,H⟩ := both_slope ht hr
  refine ⟨C + L, by positivity, min d a, lt_min hd ha, ?_⟩
  intro p hp v hv m x hm hx he
  let z : Chart := (q.1, q.2.1 + m, q.2.2)
  have hphys : physical q p = physical z v := by
    change q.1.1 + q.1.2 * quantile q.2.1 q.2.2 p =
      q.1.1 + q.1.2 * quantile (q.2.1 + m) q.2.2 v
    rw [he]
  have hlog (y : ℝ) : logAt q p (stepBoth m y) = logAt z v (y • slowAxis) := by
    rw [logAt, logAt, hphys, stepBoth_move]
    simp [z, move, slowAxis]
  have hres := (h v ⟨hv.1, (lt_min_iff.mp hv.2).1⟩ m x
    (le_min_iff.mp hm).1 (le_min_iff.mp hx).1).1
  rw [FKMLRegular.residual, real_inner_smul_right, slow_inner] at hres
  have hs := H p ⟨hp.1, (lt_min_iff.mp hp.2).2⟩ v ⟨hv.1, (lt_min_iff.mp hv.2).2⟩ m
    (le_min_iff.mp hm).2 he
  have hb := mul_le_mul_of_nonneg_left hs (abs_nonneg x)
  rw [← abs_mul] at hb
  rw [hlog, hlog 0, zero_smul, abs_le]
  have hmx : |x| * |m| ≤ m ^ 2 + x ^ 2 := by
    nlinarith [sq_nonneg (|x| - |m|), sq_abs x, sq_abs m]
  unfold z
  constructor <;> linarith only [abs_le.mp hres, abs_le.mp hb,
    mul_le_mul_of_nonneg_left hmx hL.le, mul_nonneg hC.le (sq_nonneg m)]

/-- The penalty survives the additional change of slow shape, uniformly
in the two positive fast gaps. -/
theorem both_left (hq : q ∈ domain) (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ c > (0 : ℝ), ∃ K > (0 : ℝ), ∃ d > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) d,
      ∀ u ∈ Ioo (0 : ℝ) 1, ∀ m b x : ℝ, |m| ≤ d → |b| ≤ d → |x| ≤ d →
      quantile (q.2.1 + b) q.2.2 u = quantile q.2.1 q.2.2 p →
      0 < 1 + (q.2.1 + m) * quantile q.2.1 q.2.2 p →
      bothNet q p u m b x + c * charge q.2.1 q.2.2 p m b ≤ K * (m ^ 2 + b ^ 2 + x ^ 2) ∧
      -bothNet q p u b b x ≤ K * (b ^ 2 + x ^ 2) := by
  obtain ⟨c,hc,a,ha,hpen⟩ := both_penalty hq ht hr
  obtain ⟨K,hK,k,hk,h⟩ := slow_at_moved hq ht hr
  let e := min k (1 / 2)
  have he : e ∈ Ioo (0 : ℝ) 1 := ⟨lt_min hk (by norm_num),
    lt_of_le_of_lt (min_le_right _ _) (by norm_num)⟩
  obtain ⟨δ,hδ,H⟩ := fast_only ht hq.2.2 he
  refine ⟨c,hc,K,hK,min a δ,lt_min ha hδ.1,?_⟩
  intro p hp u hu m b x hm hb hx heq hg
  have hpδ : p ∈ Ioo (0 : ℝ) δ := ⟨hp.1,(lt_min_iff.mp hp.2).2⟩
  have hdk : min a δ ≤ k :=
    (min_le_right _ _).trans (hδ.2.trans (min_le_left _ _))
  obtain ⟨v,hv,hve⟩ := (H p hpδ m (le_min_iff.mp hm).2).2 hg
  have htb := (H p hpδ b (le_min_iff.mp hb).2).1
  have he' : 0 < 1 + (q.2.1 + b) * quantile q.2.1 q.2.2 p := by
    rw [← heq, ← gap_both htb]
    exact (rpow_pos_of_pos hu.1 _).trans_le (power_le_gap htb hq.2.2 ⟨hu.1.le, hu.2⟩)
  obtain ⟨w,hw,hwe⟩ := (H p hpδ b (le_min_iff.mp hb).2).2 he'
  have hwu : w = u := by
    apply (gap_strictMonoOn htb q.2.2).injOn ⟨hw.1, hw.2.trans he.2⟩ hu
    rw [gap_both htb, gap_both htb, hwe, heq]
  subst w
  have hshape := h p ⟨hp.1, hp.2.trans_le hdk⟩
  have h₁ := hshape v ⟨hv.1, (lt_min_iff.mp hv.2).1⟩ m x
    (hm.trans hdk) (hx.trans hdk) hve
  have h₂ := hshape u ⟨hu.1, (lt_min_iff.mp hw.2).1⟩ b x
    (hb.trans hdk) (hx.trans hdk) heq
  have hcost := hpen p ⟨hp.1, (lt_min_iff.mp hp.2).1⟩ u hu v ⟨hv.1, hv.2.trans he.2⟩ m b
    (le_min_iff.mp hm).1 (le_min_iff.mp hb).1 heq hve
  unfold bothNet
  constructor
  · linarith only [hcost, (abs_le.mp h₁).2, mul_nonneg hK.le (sq_nonneg b)]
  simpa only [sub_self, zero_mul, sub_zero] using (neg_le_abs _).trans h₂

end Asymptotics.FKMLMixed
