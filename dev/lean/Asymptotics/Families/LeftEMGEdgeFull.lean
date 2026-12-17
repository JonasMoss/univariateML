module

public import Asymptotics.Families.LeftEMGEdgeSampleFit
import Mathlib.Tactic.FinCases

set_option linter.style.header false

/-!
# Global EMG fitting at a translated exponential truth

The closure compares every positive-scale EMG law with the translated
exponential and Gaussian faces. A finite-coordinate exclusion on the
shifted location suffices for global maximality of the chart fit. Every
Gaussian likelihood is a limit along this excluded part of the EMG
family, so the same bound applies there. With a strict gap between the
true endpoint and the minimum, every global winner lies in the chart.

## Deviations

This is a deterministic reduction. The hypotheses on the sample and
the likelihood beyond the shifted-location cutoff must be verified by
the probabilistic argument. Hard support includes the value at contact.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.LeftEMGEdgeFull
open EMGRegular LeftEMGEdge LeftEMGEdgeSample Twopiece4GedProfilePath

inductive Model where
  | smooth (p : Parameter)
  | hard (L a : ℝ)
  | gaussian (m s : ℝ)

variable {n : ℕ} {e c : ℝ} {y : Fin n → ℝ}

def feasible (hn : 0 < n) (y : Fin n → ℝ) : Set Model := {model |
  match model with
  | .smooth p => p ∈ domain
  | .hard L a => L ≤ first hn y ∧ 0 < a
  | .gaussian _ s => 0 < s}

noncomputable def likelihood (y : Fin n → ℝ) : Model → ℝ
  | .smooth p => ∑ i, logDensity (y i) p
  | .hard L a => ∑ i, (log a - a * (y i - L))
  | .gaussian m s => ∑ i, log (normalDensity m s (y i))

abbrev Trial := LeftEMGEdgeWindow.Point × ℝ

noncomputable def decode (c : ℝ) (hn : 0 < n) (y : Fin n → ℝ) (q : Trial) : Model :=
  if 0 < q.1.2 then
    .smooth (edgeParam (first hn y) (c * q.2)
      (q.1.1 - q.2 * q.1.2 ^ 2 / n) q.1.2 ((n : ℝ) * c))
  else .hard (first hn y + q.1.1 / (n * c)) (c * q.2)

noncomputable def estimate (c : ℝ) (hn : 0 < n) (y : Fin n → ℝ) : Model :=
  decode c hn y (liftPoint n (mean c hn y) (fit c n y))

theorem decode_value (c : ℝ) (hn : 0 < n) (y : Fin n → ℝ) (q : Trial) :
    likelihood y (decode c hn y q) = raw c hn y q := by
  unfold decode raw
  split <;> rfl

theorem decode_feasible (hc : 0 < c) (hn : 0 < n) (y : Fin n → ℝ)
    {q : Trial} (hq : q ∈ rawChart n) : decode c hn y q ∈ feasible hn y := by
  have ha := mul_pos hc hq.1
  unfold decode
  split
  next ht => exact edgeParam_domain ha ht (mul_pos (Nat.cast_pos.mpr hn) hc)
  next ht =>
    have h := hq.2.resolve_left fun hp ↦ ht hp.1
    exact ⟨add_le_of_nonpos_right (div_nonpos_of_nonpos_of_nonneg h.2 (by positivity)), ha⟩

theorem hard_trial (hc : 0 < c) (hn : 0 < n) {L a : ℝ}
    (hL : L ≤ first hn y) (ha : 0 < a) :
    ∃ q ∈ rawChart n, decode c hn y q = .hard L a := by
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  refine ⟨(((n : ℝ) * c * (L - first hn y), 0), a / c),
    ⟨div_pos ha hc, Or.inr ⟨rfl, mul_nonpos_of_nonneg_of_nonpos
      (mul_pos hN hc).le (sub_nonpos.mpr hL)⟩⟩, ?_⟩
  simp only [decode, lt_self_iff_false, ite_false, mul_div_cancel₀ _ hc.ne',
    mul_div_cancel_left₀ _ (mul_pos hN hc).ne', add_sub_cancel]

theorem smooth_trial (hc : 0 < c) (hn : 0 < n) (he : e ≤ first hn y)
    {p : Parameter} (hp : p ∈ domain) (hu : p 0 + p 2 * p 1 ^ 2 ≤ e + 1 / (40 * c)) :
    ∃ q ∈ rawChart n, decode c hn y q = .smooth p := by
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  let d := (n : ℝ) * c * (p 0 + p 2 * p 1 ^ 2 - first hn y)
  let t := (n : ℝ) * c * p 1
  have ht : 0 < t := mul_pos (mul_pos hN hc) hp.1
  have hd : d ≤ (n : ℝ) / 40 := by
    calc
      d ≤ (n : ℝ) * c * (1 / (40 * c)) :=
        mul_le_mul_of_nonneg_left (by linarith only [he, hu]) (mul_pos hN hc).le
      _ = _ := by field_simp
  refine ⟨((d, t), p 2 / c), ⟨div_pos hp.2 hc, Or.inl ⟨ht, hd⟩⟩, ?_⟩
  simp only [decode, ite_eq_left ht, mul_div_cancel₀ _ hc.ne']
  congr 1
  ext i
  fin_cases i
  · change first hn y + (d - p 2 / c * t ^ 2 / n) / (n * c) = p 0
    unfold d t
    field_simp
    ring
  · change t / (n * c) = p 1
    exact mul_div_cancel_left₀ _ (mul_pos hN hc).ne'
  · rfl

/-- This is the only comparison against the truth needed outside the chart. -/
def FarLoss (e c : ℝ) (y : Fin n → ℝ) : Prop :=
  ∀ p ∈ domain, e + 1 / (40 * c) < p 0 + p 2 * p 1 ^ 2 →
    (∑ i, logDensity (y i) p) < ∑ i, (log c - c * (y i - e))

/-- Letting the exponential rate diverge at fixed location and scale
places every Gaussian in the closure of the excluded region. -/
theorem gaussian_le (hfar : FarLoss e c y) (m : ℝ) {s : ℝ} (hs : 0 < s) :
    likelihood y (.gaussian m s) ≤ likelihood y (.hard e c) := by
  let p (r : ℝ) : Parameter := WithLp.toLp 2 ![m, s, r]
  have hp : ∀ᶠ r : ℝ in atTop, p r ∈ domain :=
    (eventually_gt_atTop 0).mono fun _ hr ↦ ⟨hs, hr⟩
  have h (i : Fin n) : Tendsto (fun r ↦ logDensity (y i) (p r)) atTop
      (𝓝 (log (normalDensity m s (y i)))) :=
    (normal_joint_limit hp tendsto_const_nhds tendsto_const_nhds hs tendsto_id
      (y i)).log (normalDensity_pos m hs _).ne'
  have hu : Tendsto (fun r : ℝ ↦ m + r * s ^ 2) atTop atTop :=
    tendsto_atTop_add_const_left _ m (tendsto_id.atTop_mul_const (by positivity))
  refine le_of_tendsto (tendsto_finsetSum Finset.univ (fun i _ ↦ h i)) ?_
  filter_upwards [hp, hu.eventually (eventually_gt_atTop (e + 1 / (40 * c)))] with r hr h'
  exact (hfar (p r) hr h').le

/-- Every feasible model is represented inside the chart or is no better
than the feasible translated exponential at truth. -/
theorem reduction (hc : 0 < c) (hn : 0 < n) (he : e ≤ first hn y)
    (hfar : FarLoss e c y) {z : Model} (hz : z ∈ feasible hn y) :
    (∃ q ∈ rawChart n, decode c hn y q = z) ∨ likelihood y z ≤ likelihood y (.hard e c) := by
  cases z with
  | hard L a => exact Or.inl (hard_trial hc hn hz.1 hz.2)
  | gaussian m s => exact Or.inr (gaussian_le hfar m hz)
  | smooth p =>
    rcases le_or_gt (p 0 + p 2 * p 1 ^ 2) (e + 1 / (40 * c)) with hu|hu
    · exact Or.inl (smooth_trial hc hn he hz hu)
    · exact Or.inr (hfar p hz hu).le

theorem decode_global (hc : 0 < c) (hn : 0 < n) (he : e ≤ first hn y)
    (hfar : FarLoss e c y) {q : Trial} (hq : q ∈ rawChart n)
    (hmax : IsMaxOn (raw c hn y) (rawChart n) q) :
    decode c hn y q ∈ feasible hn y ∧
      IsMaxOn (likelihood y) (feasible hn y) (decode c hn y q) := by
  refine ⟨decode_feasible hc hn y hq, ?_⟩
  have h (r : Trial) (hr : r ∈ rawChart n) :
      likelihood y (decode c hn y r) ≤ likelihood y (decode c hn y q) := by
    rw [decode_value, decode_value]
    exact hmax hr
  intro z hz
  rcases reduction hc hn he hfar hz with ⟨r,hr,rfl⟩|hl
  · exact h r hr
  · obtain ⟨r,hr,heq⟩ := hard_trial hc hn he hc
    exact hl.trans (heq ▸ h r hr)

/-- The symmetric chart selector, with its profiled rate restored, is a
global maximizer on the entire three-branch closure. -/
theorem global_max (hc : 0 < c) (hn : 0 < n) (he : e ≤ first hn y)
    (hm : 19 / 20 ≤ mean c hn y)
    (hfar : ∀ p ∈ domain, e + 1 / (40 * c) < p 0 + p 2 * p 1 ^ 2 →
      (∑ i, logDensity (y i) p) < ∑ i, (log c - c * (y i - e))) :
    estimate c hn y ∈ feasible hn y ∧ IsMaxOn (likelihood y) (feasible hn y) (estimate c hn y) :=
  decode_global hc hn he hfar (raw_max hc hn hm).1 (raw_max hc hn hm).2

#print axioms global_max

end Asymptotics.LeftEMGEdgeFull
