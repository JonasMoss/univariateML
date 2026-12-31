module

public import Mathlib.Analysis.PSeries
public import Mathlib.Analysis.SpecificLimits.Normed
public import Mathlib.Analysis.Convex.SpecificFunctions.Basic
public import Mathlib.Analysis.Normed.Module.FiniteDimension
public import Mathlib.Topology.Semicontinuity.Basic
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.FunProp

set_option linter.style.header false

/-!
# Power-bend on the positive integers

Index `k : ℕ` denotes rank `k + 1`. Both the signed exponent and the cutoff
are in the public coordinates. The zeta face belongs to the model.

## Deviations

The results describe exact likelihood maximizers. They do not analyze
floating point arithmetic or a stopping rule.
-/

@[expose] public section

open Set Filter Topology Real

namespace UnivariateML.Powbend

noncomputable section

abbrev Param := ℝ × ℝ

def rank (k : ℕ) : ℝ := ((k + 1 : ℕ) : ℝ)
def potential (p : Param) (k : ℕ) : ℝ := -p.1 * log (rank k) - p.2 * rank k
def weight (p : Param) (k : ℕ) : ℝ := exp (potential p k)
def Z (p : Param) : ℝ := ∑' k, weight p k
def domain : Set Param := {p | 0 < p.2 ∨ p.2 = 0 ∧ 1 < p.1}
def logMass (k : ℕ) (p : Param) : ℝ := potential p k - log (Z p)

variable {n : ℕ} {p q : Param}

def logLik (x : Fin n → ℕ) (p : Param) : ℝ := ∑ i, logMass (x i) p

theorem rank_pos (k : ℕ) : 0 < rank k := by unfold rank; positivity

theorem weight_pos (p : Param) (k : ℕ) : 0 < weight p k := exp_pos _

theorem weight_formula (p : Param) (k : ℕ) :
    weight p k = rank k ^ (-p.1) * exp (-p.2 * rank k) := by
  rw [weight, potential, Real.rpow_def_of_pos (rank_pos k), ← exp_add]
  congr 1
  ring

def slope (k : ℕ) := log (rank (k + 1)) - log (rank k)

theorem rank_step (k : ℕ) : rank (k + 1) = rank k + 1 := Nat.cast_succ _

theorem slope_pos (k : ℕ) : 0 < slope k :=
  sub_pos.mpr (log_lt_log (rank_pos k) (by rw [rank_step]; linarith))

theorem slope_antitone : StrictAnti slope := by
  intro i j hij
  have hr : rank i < rank j := by unfold rank; exact_mod_cast Nat.succ_lt_succ hij
  unfold slope
  rw [← log_div (rank_pos _).ne' (rank_pos _).ne',
    ← log_div (rank_pos _).ne' (rank_pos _).ne']
  apply log_lt_log (div_pos (rank_pos _) (rank_pos _))
  rw [rank_step, rank_step, div_lt_div_iff₀ (rank_pos _) (rank_pos _)]
  nlinarith

theorem step (p : Param) (k : ℕ) :
    potential p (k + 1) = potential p k - p.1 * slope k - p.2 := by
  unfold potential slope
  rw [rank_step]
  ring

theorem slope_le (k : ℕ) : slope k ≤ 1 / rank k := by
  unfold slope
  rw [← log_div (rank_pos _).ne' (rank_pos _).ne']
  refine (log_le_sub_one_of_pos (div_pos (rank_pos _) (rank_pos _))).trans ?_
  rw [rank_step, div_sub_one (rank_pos _).ne']
  simp

theorem summable_cutoff (s w : ℝ) (hw : 0 < w) : Summable (weight (s, w)) := by
  obtain ⟨N, hN⟩ := exists_nat_gt (|s| / (w/2))
  apply summable_of_ratio_norm_eventually_le (r := exp (-(w/2))) (exp_lt_one_iff.mpr (by linarith))
  refine eventually_atTop.2 ⟨N, fun k hk ↦ ?_⟩
  have hlt : |s| / (w / 2) < rank k :=
    hN.trans_le (by unfold rank; exact_mod_cast Nat.le_succ_of_le hk)
  have hbound : -s * slope k ≤ w / 2 := by
    refine (mul_le_mul (neg_le_abs s) (slope_le k) (slope_pos k).le (abs_nonneg s)).trans ?_
    rw [← mul_div_assoc, mul_one, div_le_iff₀ (rank_pos k), mul_comm (w/2)]
    exact ((div_lt_iff₀ (by positivity : 0 < w/2)).mp hlt).le
  rw [Real.norm_of_nonneg (weight_pos _ _).le, Real.norm_of_nonneg (weight_pos _ _).le,
    weight, weight, ← exp_add, exp_le_exp, step]
  dsimp
  linarith

theorem summable_face (s : ℝ) : Summable (weight (s, 0)) ↔ 1 < s := by
  have he : weight (s, 0) = fun k : ℕ ↦ ((k + 1 : ℕ) : ℝ) ^ (-s) := by
    funext k
    simp [weight_formula, rank]
  rw [he, summable_nat_add_iff (f := fun k : ℕ ↦ (k:ℝ) ^ (-s)) 1, Real.summable_nat_rpow]
  constructor <;> intro h <;> linarith

theorem mem_domain : p ∈ domain ↔ 0 ≤ p.2 ∧ Summable (weight p) := by
  obtain ⟨s, w⟩ := p
  change (0 < w ∨ w = 0 ∧ 1 < s) ↔ 0 ≤ w ∧ Summable (weight (s, w))
  rcases lt_trichotomy w 0 with hw|rfl|hw
  · simp [hw.not_gt, hw.ne, hw.not_ge]
  · simp [summable_face]
  · simp [hw, hw.le, summable_cutoff s w hw]

theorem summable_weight (hp : p ∈ domain) : Summable (weight p) := (mem_domain.mp hp).2

theorem Z_pos (hp : p ∈ domain) : 0 < Z p :=
  (summable_weight hp).tsum_pos (fun k ↦ (weight_pos p k).le) 0 (weight_pos p 0)

theorem normalized (hp : p ∈ domain) : (∑' k, exp (logMass k p)) = 1 := by
  simp_rw [logMass, exp_sub, exp_log (Z_pos hp)]
  rw [tsum_div_const]
  exact div_self (Z_pos hp).ne'

theorem potential_add (p q : Param) (k : ℕ) :
    potential (p + q) k = potential p k + potential q k := by
  simp only [potential, Prod.fst_add, Prod.snd_add]
  ring

/-- A supporting line through adjacent statistics has all the other ranks
strictly on the same side. -/
theorem adjacent_tilt (c : ℕ) :
    let d : Param := (-1, slope c)
    (∀ k, potential d k ≤ potential d c) ∧
    potential d (c + 1) = potential d c ∧
    potential d (c + 2) < potential d c := by
  let d : Param := (-1, slope c)
  have hs (k : ℕ) : potential d (k + 1) = potential d k + (slope k - slope c) := by
    rw [step]
    simp [d]
    ring
  have he : potential d (c + 1) = potential d c := by rw [hs]; ring
  refine ⟨fun k ↦ ?_, he, ?_⟩
  · change potential d k ≤ potential d c
    rcases le_total k c with h|h
    · have hm (j : ℕ) (hj : j ≤ c) : potential d j ≤ potential d c := by
        induction hj using Nat.decreasingInduction with
        | self => exact le_rfl
        | of_succ j hj ih =>
          rw [hs] at ih
          linarith [slope_antitone hj]
      exact hm k h
    · induction k, h using Nat.le_induction with
      | base => exact le_rfl
      | succ k h ih =>
        rw [hs]
        linarith [slope_antitone.antitone h]
  · change potential d (c + 1 + 1) < potential d c
    rw [hs, he]
    linarith [slope_antitone (Nat.lt_succ_self c)]

theorem improves (x : Fin n → ℕ) (hn : 0 < n) (hp : p ∈ domain)
    (d : Param) (hd : p + d ∈ domain) (a : ℝ)
    (hle : ∀ k, potential d k ≤ a) (hlt : ∃ k, potential d k < a)
    (he : ∀ i, potential d (x i) = a) :
    logLik x p < logLik x (p + d) := by
  obtain ⟨k, hk⟩ := hlt
  have hz : Z (p + d) < Z p * exp a := by
    unfold Z
    rw [← tsum_mul_right]
    refine (summable_weight hd).tsum_lt_tsum (i := k) ?_ ?_ ((summable_weight hp).mul_right _)
    · intro i
      change weight (p + d) i ≤ weight p i * exp a
      rw [weight, weight, potential_add, ← exp_add, exp_le_exp]
      exact add_le_add_right (hle i) _
    · rw [weight, weight, potential_add, ← exp_add, exp_lt_exp]
      exact add_lt_add_right hk _
  have hlog := log_lt_log (Z_pos hd) hz
  rw [log_mul (Z_pos hp).ne' (exp_pos _).ne', log_exp] at hlog
  have : Nonempty (Fin n) := ⟨⟨0, hn⟩⟩
  apply Finset.sum_lt_sum_of_nonempty Finset.univ_nonempty
  intro i _
  simp only [logMass, potential_add, he i]
  linarith

theorem no_mle_adjacent (x : Fin n → ℕ) (hn : 0 < n) (c : ℕ)
    (hx : ∀ i, x i = c ∨ x i = c + 1) (hp : p ∈ domain) :
    ¬ IsMaxOn (logLik x) domain p := by
  let d : Param := (-1, slope c)
  have hd : p + d ∈ domain := Or.inl (add_pos_of_nonneg_of_pos
    (mem_domain.mp hp).1 (slope_pos c))
  obtain ⟨hle, he, hlt⟩ := adjacent_tilt c
  intro h
  refine (improves x hn hp d hd (potential d c) hle ⟨c + 2, hlt⟩ ?_).not_ge (h hd)
  intro i
  rcases hx i with hi|hi
  · rw [hi]
  · rw [hi]; exact he

def fixS (s : ℝ) : Set Param := {p | p.1 = s}
def fixW (w : ℝ) : Set Param := {p | p.2 = w}

/-- All ranks equal one. Raising the cutoff strictly improves the likelihood. -/
theorem no_mle_fixS (x : Fin n → ℕ) (hn : 0 < n) (hx : ∀ i, x i = 0)
    {s : ℝ} (hp : p ∈ domain ∩ fixS s) :
    ¬ IsMaxOn (logLik x) (domain ∩ fixS s) p := by
  have hd : p + (0, 1) ∈ domain ∩ fixS s :=
    ⟨Or.inl (add_pos_of_nonneg_of_pos (mem_domain.mp hp.1).1 one_pos),
      (add_zero _).trans hp.2⟩
  intro h
  refine (improves x hn hp.1 (0, 1) hd.1 (-1) ?_ ?_ ?_).not_ge (h hd)
  · intro k
    have hr : 1 ≤ rank k := by unfold rank; exact_mod_cast Nat.succ_pos k
    simp [potential, hr]
  · exact ⟨1, by norm_num [potential, rank]⟩
  · intro i
    simp [potential, hx, rank]

/-- All ranks equal one. Raising the exponent strictly improves the likelihood. -/
theorem no_mle_fixW (x : Fin n → ℕ) (hn : 0 < n) (hx : ∀ i, x i = 0)
    {w : ℝ} (hp : p ∈ domain ∩ fixW w) :
    ¬ IsMaxOn (logLik x) (domain ∩ fixW w) p := by
  have hd : p + (1, 0) ∈ domain ∩ fixW w := by
    refine ⟨?_, (add_zero _).trans hp.2⟩
    rcases hp.1 with h|⟨h, h'⟩
    · exact Or.inl (by simpa using h)
    · exact Or.inr ⟨by simpa using h, by simpa using h'.trans (lt_add_one p.1)⟩
  intro h
  refine (improves x hn hp.1 (1, 0) hd.1 0 ?_ ?_ ?_).not_ge (h hd)
  · intro k
    have hr : 1 ≤ rank k := by unfold rank; exact_mod_cast Nat.succ_pos k
    simp [potential, log_nonneg hr]
  · exact ⟨1, by simpa [potential, rank] using log_pos (by norm_num : (1:ℝ)<2)⟩
  · intro i
    simp [potential, hx, rank]

/-- The likelihood upper sets are closed in the *ambient* plane, including
limits at the edge of summability. Each finite partial sum gives one
continuous inequality. -/
theorem closed_level (x : Fin n → ℕ) (hn : 0 < n) (c : ℝ) :
    IsClosed {p | p ∈ domain ∧ c ≤ logLik x p} := by
  let B (p : Param) := exp (((∑ i, potential p (x i)) - c) / n)
  have he (p : Param) (hp : p ∈ domain) : c ≤ logLik x p ↔ Z p ≤ B p := by
    have hn' : 0 < (n : ℝ) := by positivity
    simp only [logLik, logMass, Finset.sum_sub_distrib, Finset.sum_const,
      Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, B]
    rw [← log_le_iff_le_exp (Z_pos hp), le_div_iff₀ hn']
    constructor <;> intro h <;> linarith
  have hs : {p | p ∈ domain ∧ c ≤ logLik x p} =
      {p : Param | 0 ≤ p.2} ∩
      ⋂ u : Finset ℕ, {p | (∑ k ∈ u, weight p k) ≤ B p} := by
    ext p
    simp only [mem_ofPred_eq, mem_inter_iff, mem_iInter]
    constructor
    · rintro ⟨hp, h⟩
      exact ⟨(mem_domain.mp hp).1, fun u ↦
        ((summable_weight hp).sum_le_tsum u (fun k _ ↦ (weight_pos p k).le)).trans
          ((he p hp).mp h)⟩
    · rintro ⟨hw, h⟩
      have hs : Summable (weight p) :=
        summable_of_sum_le (fun k ↦ (weight_pos p k).le) h
      have hp := mem_domain.mpr ⟨hw, hs⟩
      exact ⟨hp, (he p hp).mpr (hs.tsum_le_of_sum_le h)⟩
  rw [hs]
  refine (isClosed_le continuous_const continuous_snd).inter (isClosed_iInter fun u ↦ ?_)
  unfold B weight potential
  exact isClosed_le (by fun_prop) (by fun_prop)

theorem upper_logLik (x : Fin n → ℕ) (hn : 0 < n) :
    UpperSemicontinuousOn (logLik x) domain := by
  intro p hp b hb
  have hm : {q | q ∈ domain ∧ b ≤ logLik x q}ᶜ ∈ 𝓝 p :=
    (closed_level x hn b).isOpen_compl.mem_nhds (fun h ↦ hb.not_ge h.2)
  filter_upwards [self_mem_nhdsWithin, mem_nhdsWithin_of_mem_nhds hm] with q hq h
  exact lt_of_not_ge (fun h' ↦ h ⟨hq, h'⟩)

theorem potential_le (hp : p ∈ domain) (k : ℕ) : potential p k ≤ log (Z p) := by
  rw [le_log_iff_exp_le (Z_pos hp)]
  exact (summable_weight hp).le_tsum k (fun j _ ↦ (weight_pos p j).le)

/-- A lower bound on the likelihood bounds every single observed-to-possible
rank log weight ratio, irrespective of the other observations. -/
theorem ratio_bound (x : Fin n → ℕ) (hp : p ∈ domain) {c : ℝ} (hc : c ≤ logLik x p)
    (i : Fin n) (k : ℕ) : c ≤ potential p (x i) - potential p k := by
  have he : (∑ j ∈ Finset.univ.erase i, logMass (x j) p) ≤ 0 :=
    Finset.sum_nonpos fun j _ ↦ sub_nonpos.mpr (potential_le hp _)
  rw [logLik, ← Finset.sum_erase_add _ _ (Finset.mem_univ i)] at hc
  have hi : logMass (x i) p ≤ potential p (x i) - potential p k :=
    sub_le_sub_left (potential_le hp k) _
  exact hc.trans ((add_le_of_nonpos_left he).trans hi)

/-- Closed upper levels stay bounded for a sample spanning at least two
steps, or with either coordinate held and a rank exceeding one. -/
theorem compact_level (x : Fin n → ℕ) {H : Set Param} (hH : IsClosed H)
    (i j : Fin n) (hj : 0 < x j)
    (h : x i + 1 < x j ∨ (∃ s, H ⊆ fixS s) ∨ (∃ w, H ⊆ fixW w)) (c : ℝ) :
    IsCompact (H ∩ {p | p ∈ domain ∧ c ≤ logLik x p}) := by
  let D := H ∩ {p | p ∈ domain ∧ c ≤ logLik x p}
  let b := x j - 1
  have hb : x j = b + 1 := by unfold b; omega
  have left (p : Param) (hp : p ∈ D) : p.1 * slope b + p.2 ≤ -c := by
    have hl := ratio_bound x hp.2.1 hp.2.2 j b
    rw [hb, step] at hl
    linarith
  have right (p : Param) (hp : p ∈ D) : c ≤ p.1 * slope (x i) + p.2 := by
    have hr := ratio_bound x hp.2.1 hp.2.2 i (x i + 1)
    rw [step] at hr
    linarith
  have hlower : ∃ L, ∀ p ∈ D, L ≤ p.1 := by
    rcases h with h|⟨s, hs⟩|⟨w, hw⟩
    · have hgap := sub_pos.mpr (slope_antitone (show x i < b by omega))
      refine ⟨(2*c) / (slope (x i) - slope b), fun p hp ↦ (div_le_iff₀ hgap).mpr ?_⟩
      linarith [left p hp, right p hp]
    · exact ⟨s, fun p hp ↦ le_of_eq (Eq.symm (hs hp.1))⟩
    · refine ⟨(c-w) / slope (x i), fun p hp ↦ (div_le_iff₀ (slope_pos _)).mpr ?_⟩
      have he : p.2 = w := hw hp.1
      linarith [right p hp]
  obtain ⟨L, hL⟩ := hlower
  apply (isCompact_Icc (a := (L, 0)) (b := (-c / slope b, -c - L * slope b))).of_isClosed_subset
    (hH.inter (closed_level x (Nat.zero_lt_of_lt i.isLt) c))
  intro p hp
  have hw := (mem_domain.mp hp.2.1).1
  refine ⟨⟨hL p hp, hw⟩, (le_div_iff₀ (slope_pos b)).mpr ?_, ?_⟩
  · linarith [left p hp]
  · change p.2 ≤ -c - L * slope b
    linarith [left p hp, mul_le_mul_of_nonneg_right (hL p hp) (slope_pos b).le]

theorem attains (x : Fin n → ℕ) {H : Set Param} (hH : IsClosed H)
    (hne : (domain ∩ H).Nonempty) (i j : Fin n) (hj : 0 < x j)
    (h : x i + 1 < x j ∨ (∃ s, H ⊆ fixS s) ∨ (∃ w, H ⊆ fixW w)) :
    ∃ p ∈ domain ∩ H, IsMaxOn (logLik x) (domain ∩ H) p := by
  obtain ⟨p, hp, hH'⟩ := hne
  have hc := compact_level x hH i j hj h (logLik x p)
  obtain ⟨q, hq, hm⟩ := UpperSemicontinuousOn.exists_isMaxOn
    (s := H ∩ {q | q ∈ domain ∧ logLik x p ≤ logLik x q}) (f := logLik x) ⟨p, hH', hp, le_rfl⟩ hc
    ((upper_logLik x (Nat.zero_lt_of_lt i.isLt)).mono (fun _ h ↦ h.2.1))
  refine ⟨q, ⟨hq.2.1, hq.1⟩, fun r hr ↦ ?_⟩
  rcases le_total (logLik x p) (logLik x r) with hl|hl
  · exact hm ⟨hr.2, hr.1, hl⟩
  · exact hl.trans hq.2.2

/-- Minimality follows from the first three ranks. -/
theorem identifies {a : ℝ} (h : ∀ k, potential p k - potential q k = a) : p = q := by
  have hs (k : ℕ) : (p.1 - q.1) * slope k = q.2 - p.2 := by
    have ht := h (k + 1)
    rw [step, step] at ht
    linarith [h k]
  have h1 : p.1 - q.1 = 0 := by
    apply (mul_eq_zero.mp (show (p.1 - q.1) * (slope 0 - slope 1) = 0 by
      linarith [hs 0, hs 1])).resolve_right
    exact (sub_pos.mpr (slope_antitone (by norm_num : 0 < 1))).ne'
  have h2 := hs 0
  rw [h1, zero_mul] at h2
  exact Prod.ext (sub_eq_zero.mp h1) (by linarith)

theorem convex_domain : Convex ℝ domain := by
  intro p hp q hq a b ha hb hab
  have hw := (mem_domain.mp hp).1
  have hw' := (mem_domain.mp hq).1
  change 0 < a * p.2 + b * q.2 ∨ a * p.2 + b * q.2 = 0 ∧ 1 < a * p.1 + b * q.1
  rcases eq_or_lt_of_le ha with rfl|ha
  · simpa [domain, show b = 1 by linarith] using hq
  rcases eq_or_lt_of_le hb with rfl|hb
  · simpa [domain, show a = 1 by linarith] using hp
  rcases hp with hp|⟨hp, hs⟩
  · exact Or.inl (add_pos_of_pos_of_nonneg (mul_pos ha hp) (mul_nonneg hb.le hw'))
  rcases hq with hq|⟨hq, ht⟩
  · exact Or.inl (add_pos_of_nonneg_of_pos (mul_nonneg ha.le hw) (mul_pos hb hq))
  refine Or.inr ⟨by simp [hp, hq], ?_⟩
  linarith [mul_lt_mul_of_pos_left hs ha, mul_lt_mul_of_pos_left ht hb]

theorem potential_combo (p q : Param) (a b : ℝ) (k : ℕ) :
    potential (a • p + b • q) k = a * potential p k + b * potential q k := by
  simp only [potential, Prod.fst_add, Prod.snd_add, Prod.smul_fst, Prod.smul_snd, smul_eq_mul]
  ring

theorem strict_logZ : StrictConvexOn ℝ domain (fun p ↦ log (Z p)) := by
  refine ⟨convex_domain, ?_⟩
  intro p hp q hq hne a b ha hb hab
  let r := a • p + b • q
  have hr := convex_domain hp hq ha.le hb.le hab
  let c := a * log (Z p) + b * log (Z q)
  have hd : ∃ k, logMass k p ≠ logMass k q := by
    by_contra! hc
    apply hne
    apply identifies (a := log (Z p) - log (Z q))
    intro k
    have hk := hc k
    unfold logMass at hk
    linarith
  obtain ⟨k, hk⟩ := hd
  have he (i : ℕ) : potential r i - c = a * logMass i p + b * logMass i q := by
    simp only [r, c, logMass, potential_combo]
    ring
  let f (p : Param) (i : ℕ) := exp (logMass i p)
  have hs (p : Param) (hp : p ∈ domain) : Summable (f p) := by
    simp only [f, logMass, exp_sub, exp_log (Z_pos hp)]
    exact (summable_weight hp).div_const _
  have hl : (∑' i, weight r i / exp c) <
      ∑' i, (a * f p i + b * f q i) := by
    refine ((summable_weight hr).div_const _).tsum_lt_tsum (i := k) ?_ ?_
      (((hs p hp).mul_left a).add ((hs q hq).mul_left b))
    · intro i
      change weight r i / exp c ≤ a * f p i + b * f q i
      rw [weight, ← exp_sub, he]
      exact convexOn_exp.2 (mem_univ _) (mem_univ _) ha.le hb.le hab
    · rw [weight, ← exp_sub, he]
      exact strictConvexOn_exp.2 (mem_univ _) (mem_univ _) hk ha hb hab
  rw [tsum_div_const, ((hs p hp).mul_left a).tsum_add ((hs q hq).mul_left b),
    tsum_mul_left, tsum_mul_left, show ∑' i, f p i = 1 from normalized hp,
    show ∑' i, f q i = 1 from normalized hq, mul_one, mul_one, hab, div_lt_one (exp_pos _)] at hl
  exact (log_lt_iff_lt_exp (Z_pos hr)).mpr hl

theorem strict_logLik (x : Fin n → ℕ) (hn : 0 < n) :
    StrictConcaveOn ℝ domain (logLik x) := by
  refine ⟨convex_domain, ?_⟩
  intro p hp q hq hne a b ha hb hab
  have h := strict_logZ.2 hp hq hne ha hb hab
  have : Nonempty (Fin n) := ⟨⟨0, hn⟩⟩
  simp only [logLik, smul_eq_mul, Finset.mul_sum, ← Finset.sum_add_distrib]
  apply Finset.sum_lt_sum_of_nonempty Finset.univ_nonempty
  intro i _
  simp only [logMass, potential_combo]
  simp only [smul_eq_mul] at h
  linarith

theorem unique_mle (x : Fin n → ℕ) (hn : 0 < n) {H : Set Param} (hH : Convex ℝ H)
    (hp : p ∈ domain ∩ H) (hq : q ∈ domain ∩ H)
    (hp' : IsMaxOn (logLik x) (domain ∩ H) p)
    (hq' : IsMaxOn (logLik x) (domain ∩ H) q) : p = q :=
  ((strict_logLik x hn).subset inter_subset_left
    (convex_domain.inter hH)).eq_of_isMaxOn hp' hq' hp hq

theorem unique_attainment (x : Fin n → ℕ) {H : Set Param} (hH : IsClosed H)
    (hconv : Convex ℝ H) (hne : (domain ∩ H).Nonempty) (i j : Fin n) (hj : 0 < x j)
    (h : x i + 1 < x j ∨ (∃ s, H ⊆ fixS s) ∨ (∃ w, H ⊆ fixW w)) :
    ∃! p, p ∈ domain ∩ H ∧ IsMaxOn (logLik x) (domain ∩ H) p := by
  obtain ⟨p, hp, hm⟩ := attains x hH hne i j hj h
  exact ⟨p, ⟨hp, hm⟩, fun q hq ↦ unique_mle x (Nat.zero_lt_of_lt i.isLt) hconv hq.1 hp hq.2 hm⟩

/-- With both parameters free, a unique maximizer exists exactly when
two observations are at least two steps apart. -/
theorem joint_iff (x : Fin n → ℕ) (hn : 0 < n) :
    (∃! p, p ∈ domain ∧ IsMaxOn (logLik x) domain p) ↔ ∃ i j, x i + 1 < x j := by
  constructor
  · rintro ⟨p, ⟨hp, hm⟩, _⟩
    by_contra! h
    have : Nonempty (Fin n) := ⟨⟨0, hn⟩⟩
    obtain ⟨i, _, hi⟩ := Finset.univ.exists_min_image x Finset.univ_nonempty
    refine no_mle_adjacent x hn (x i) ?_ hp hm
    intro j
    have hl := hi j (Finset.mem_univ j)
    have hu := h i j
    omega
  · rintro ⟨i, j, h⟩
    have h0 : (domain ∩ univ).Nonempty := ⟨(0, 1), Or.inl one_pos, mem_univ _⟩
    simpa using unique_attainment x isClosed_univ convex_univ h0 i j (by omega) (.inl h)

theorem convex_fixS (s : ℝ) : Convex ℝ (fixS s) := by
  intro p hp q hq a b _ _ hab
  change a * p.1 + b * q.1 = s
  rw [show p.1 = s from hp, show q.1 = s from hq, ← add_mul, hab, one_mul]

theorem convex_fixW (w : ℝ) : Convex ℝ (fixW w) := by
  intro p hp q hq a b _ _ hab
  change a * p.2 + b * q.2 = w
  rw [show p.2 = w from hp, show q.2 = w from hq, ← add_mul, hab, one_mul]

/-- Held exponent, including zero and negative exponents. -/
theorem fixS_iff (x : Fin n → ℕ) (hn : 0 < n) (s : ℝ) :
    (∃! p, p ∈ domain ∩ fixS s ∧ IsMaxOn (logLik x) (domain ∩ fixS s) p) ↔
      ∃ j, 0 < x j := by
  constructor
  · rintro ⟨p, ⟨hp, hm⟩, _⟩
    by_contra! h
    exact no_mle_fixS x hn (fun i ↦ Nat.eq_zero_of_le_zero (h i)) hp hm
  · rintro ⟨j, hj⟩
    exact unique_attainment x (isClosed_eq continuous_fst continuous_const)
      (convex_fixS s) ⟨(s, 1), Or.inl one_pos, rfl⟩ j j hj (.inr (.inl ⟨s, subset_rfl⟩))

/-- Held nonnegative cutoff, including the zeta family. -/
theorem fixW_iff (x : Fin n → ℕ) (hn : 0 < n) {w : ℝ} (hw : 0 ≤ w) :
    (∃! p, p ∈ domain ∩ fixW w ∧ IsMaxOn (logLik x) (domain ∩ fixW w) p) ↔
      ∃ j, 0 < x j := by
  constructor
  · rintro ⟨p, ⟨hp, hm⟩, _⟩
    by_contra! h
    exact no_mle_fixW x hn (fun i ↦ Nat.eq_zero_of_le_zero (h i)) hp hm
  · rintro ⟨j, hj⟩
    have h : (2, w) ∈ domain :=
      hw.eq_or_lt.elim (fun h ↦ Or.inr ⟨h.symm, by norm_num⟩) Or.inl
    exact unique_attainment x (isClosed_eq continuous_snd continuous_const)
      (convex_fixW w) ⟨(2, w), h, rfl⟩ j j hj (.inr (.inr ⟨w, subset_rfl⟩))

theorem all_fixed (x : Fin n → ℕ) (hp : p ∈ domain) :
    ∃! q, q ∈ domain ∩ {p} ∧ IsMaxOn (logLik x) (domain ∩ {p}) q := by
  refine ⟨p, ⟨⟨hp, rfl⟩, fun q hq ↦ ?_⟩, fun q hq ↦ hq.1.2⟩
  exact le_of_eq (congrArg (logLik x) (show q = p from hq.2))

end
end UnivariateML.Powbend
end
