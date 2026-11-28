module

public import UnivariateML.Family.JoinsDiscreteWeibull

import Mathlib.Tactic.ByContra
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring

set_option linter.style.header false

@[expose] public section

open Real Set Filter
open scoped Topology

namespace UnivariateML.DiscreteWeibull

variable {n : ℕ}

/-- Atlas discrete Weibull, shape1, criterion and uniqueness. At fixed
probability all zeros identify no shape, a count at least two gives a
unique fit, and the remaining zero–one samples do not attain. -/
theorem j5_heldProbability_classification (x : Fin n → ℕ) (α : ℝ) :
    ((∃ p ∈ fixedProbability α, IsMaxOn (logLik x) (fixedProbability α) p) ↔
      (∀ i, x i = 0) ∨ ∃ i, 2 ≤ x i) ∧
    ((∀ i, x i = 0) → ∀ p ∈ fixedProbability α,
      IsMaxOn (logLik x) (fixedProbability α) p) ∧
    ((∃ i, 2 ≤ x i) → ∃! p, p ∈ fixedProbability α ∧
      IsMaxOn (logLik x) (fixedProbability α) p) := by
  have hz (h : ∀ i, x i = 0) (p : ℝ × ℝ) (hp : p ∈ fixedProbability α) :=
    (fixedProbability_all_zero h α hp).2
  have hu (h : ∃ i, 2 ≤ x i) :
      ∃! p, p ∈ fixedProbability α ∧ IsMaxOn (logLik x) (fixedProbability α) p := by
    obtain ⟨i, hi⟩ := h
    exact (fixedProbability_existsUnique_iff α ⟨i, by omega⟩).mpr ⟨i, hi⟩
  refine ⟨⟨?_, ?_⟩, hz, hu⟩
  · rintro ⟨p, hp, hm⟩
    by_cases h : ∀ i, x i = 0
    · exact .inl h
    · right
      obtain ⟨i, hi⟩ := not_forall.mp h
      have hx : ∃ j, 0 < x j := ⟨i, Nat.pos_of_ne_zero hi⟩
      have hconv : Convex ℝ (fixedProbability α) :=
        (convex_univ.prod (convex_Ioi 0)).inter ((convex_singleton α).prod convex_univ)
      have hc := (strictConcave_logLik hx).subset (show fixedProbability α ⊆ domain from
        inter_subset_left) hconv
      exact (fixedProbability_existsUnique_iff α hx).mp
        ⟨p, ⟨hp, hm⟩, fun q hq ↦ hc.eq_of_isMaxOn hq.2 hm hq.1 hp⟩
  · rintro (h | h)
    · have hp : (α, (1 : ℝ)) ∈ fixedProbability α :=
        ⟨⟨mem_univ _, zero_lt_one⟩, rfl, mem_univ _⟩
      exact ⟨(α, 1), hp, hz h _ hp⟩
    · exact (hu h).exists

/-- Atlas discrete Weibull, shape2, criterion. The held-shape fit attains
exactly when at least one count is positive. -/
theorem j5_heldShape_exists_iff (hn : 0 < n) (x : Fin n → ℕ) {β : ℝ} (hβ : 0 < β) :
    (∃ p ∈ fixedShape β, IsMaxOn (logLik x) (fixedShape β) p) ↔ ∃ i, 0 < x i := by
  constructor
  · rintro ⟨p, hp, hm⟩
    by_contra h
    have hz (i : Fin n) : x i = 0 :=
      Nat.eq_zero_of_not_pos (fun hi ↦ h ⟨i, hi⟩)
    let q := (p.1 + 1, p.2)
    have hq : q ∈ fixedShape β := ⟨⟨mem_univ _, hp.1.2⟩, hp.2⟩
    have hmass (r : ℝ × ℝ) : mass 0 r = 1 - exp (-exp r.1) := by
      simp [mass, survival, endpoint]
    have hpos : 0 < mass 0 p := by
      rw [hmass, sub_pos]
      exact exp_lt_one_iff.mpr (neg_neg_of_pos (exp_pos _))
    have hl : mass 0 p < mass 0 q := by
      rw [hmass, hmass]
      exact sub_lt_sub_left (exp_lt_exp.mpr (neg_lt_neg (exp_lt_exp.mpr (by
        change p.1 < p.1 + 1
        linarith)))) _
    have hlt : logLik x p < logLik x q := by
      unfold logLik
      simp only [hz, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
      exact mul_lt_mul_of_pos_left (log_lt_log hpos hl) (Nat.cast_pos.mpr hn)
    exact hlt.not_ge (hm hq)
  · intro h
    exact ((fixedShape_existsUnique_iff hn hβ).mpr h).exists

private theorem j5_survival_below (a v : ℝ) (k : ℕ)
    (hk : k = 0 ∨ log (k : ℝ) < v) :
    Tendsto (fun b : ℝ ↦ survival k (a - b * v, b)) atTop (𝓝 1) := by
  by_cases hzero : k = 0
  · subst k
    simpa only [survival, ite_true, eq_self] using
      (tendsto_const_nhds (x := (1 : ℝ)) (f := atTop (α := ℝ)))
  have hcoef : log (k : ℝ) - v < 0 := sub_neg.mpr (hk.resolve_left hzero)
  have harg : Tendsto (fun b : ℝ ↦ a + (log (k : ℝ) - v) * b) atTop atBot :=
    tendsto_atBot_add_const_left _ _ (tendsto_const_mul_atBot_of_neg hcoef |>.mpr tendsto_id)
  have h := continuous_exp.continuousAt.tendsto.comp (tendsto_exp_atBot.comp harg).neg
  simpa only [Function.comp_def, neg_zero, exp_zero, survival, hzero, ite_false, endpoint,
    show ∀ b : ℝ, a - b * v + b * log (k : ℝ) = a + (log (k : ℝ) - v) * b by
      intro; ring] using h

private theorem j5_survival_above (a v : ℝ) (k : ℕ) (hk : k ≠ 0) (hv : v < log (k : ℝ)) :
    Tendsto (fun b : ℝ ↦ survival k (a - b * v, b)) atTop (𝓝 0) := by
  have hcoef := sub_pos.mpr hv
  have harg : Tendsto (fun b : ℝ ↦ a + (log (k : ℝ) - v) * b) atTop atTop :=
    tendsto_atTop_add_const_left _ _ (tendsto_const_mul_atTop_of_pos hcoef |>.mpr tendsto_id)
  have h := tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp (tendsto_exp_atTop.comp harg))
  simpa only [Function.comp_def, survival, hk, ite_false, endpoint,
    show ∀ b : ℝ, a - b * v + b * log (k : ℝ) = a + (log (k : ℝ) - v) * b by
      intro; ring] using h

private theorem j5_log_count_lt {k l : ℕ} (hk : 0 < k) (hkl : k < l) :
    log (k : ℝ) < log (l : ℝ) :=
  log_lt_log (Nat.cast_pos.mpr hk) (Nat.cast_lt.mpr hkl)

private theorem j5_constant_law (m : ℕ) :
    ∃ f : ℝ → ℝ × ℝ, (∀ᶠ b in atTop, f b ∈ domain) ∧
      ∀ k, Tendsto (fun b ↦ mass k (f b)) atTop (𝓝 (if k = m then 1 else 0)) := by
  let v := if m = 0 then -1 else (log (m : ℝ) + log ((m + 1 : ℕ) : ℝ)) / 2
  let f := fun b : ℝ ↦ (0 - b * v, b)
  refine ⟨f, (eventually_gt_atTop (0 : ℝ)).mono (fun _ hb ↦ ⟨mem_univ _, hb⟩), ?_⟩
  have hlo : ∀ k ≤ m, k = 0 ∨ log (k : ℝ) < v := by
    intro k hk
    by_cases hz : k = 0
    · exact .inl hz
    have hkpos := Nat.pos_of_ne_zero hz
    have hmpos := hkpos.trans_le hk
    have hle := log_le_log (Nat.cast_pos.mpr hkpos) (Nat.cast_le.mpr hk)
    right
    simp only [v, hmpos.ne', ite_false]
    linarith [j5_log_count_lt hmpos (Nat.lt_succ_self m)]
  have hhi : ∀ k, m < k → v < log (k : ℝ) := by
    intro k hk
    have hle := log_le_log (Nat.cast_pos.mpr (Nat.succ_pos m))
      (Nat.cast_le.mpr (show m + 1 ≤ k from hk))
    by_cases hm : m = 0
    · subst m
      simp at hle
      simpa [v] using (show (-1 : ℝ) < log (k : ℝ) by linarith)
    · simp only [v, hm, ite_false]
      linarith [j5_log_count_lt (Nat.pos_of_ne_zero hm) (Nat.lt_succ_self m)]
  intro k
  rcases lt_trichotomy k m with hk | rfl | hk
  · simpa only [mass, ite_eq_right hk.ne, sub_self] using
      (j5_survival_below 0 v k (hlo k hk.le)).sub
        (j5_survival_below 0 v (k + 1) (hlo (k + 1) hk))
  · simpa only [mass, ite_true, eq_self, sub_zero] using
      (j5_survival_below 0 v k (hlo k le_rfl)).sub
        (j5_survival_above 0 v (k + 1) (Nat.succ_ne_zero k) (hhi _ (Nat.lt_succ_self k)))
  · simpa only [mass, ite_eq_right hk.ne', sub_self] using
      (j5_survival_above 0 v k ((Nat.zero_le _).trans_lt hk).ne' (hhi k hk)).sub
        (j5_survival_above 0 v (k + 1) (Nat.succ_ne_zero k) (hhi _ (hk.trans (Nat.lt_succ_self k))))

private theorem j5_adjacent_law (m : ℕ) (w : ℝ) (hw : 0 < w) (hw₁ : w < 1) :
    ∃ f : ℝ → ℝ × ℝ, (∀ᶠ b in atTop, f b ∈ domain) ∧
      ∀ k, Tendsto (fun b ↦ mass k (f b)) atTop
        (𝓝 (if k = m then 1 - w else if k = m + 1 then w else 0)) := by
  let a := log (-log w)
  let v := log ((m + 1 : ℕ) : ℝ)
  let f := fun b : ℝ ↦ (a - b * v, b)
  refine ⟨f, (eventually_gt_atTop (0 : ℝ)).mono (fun _ hb ↦ ⟨mem_univ _, hb⟩), ?_⟩
  have hlo (k : ℕ) (hk : k ≤ m) : k = 0 ∨ log (k : ℝ) < v := by
    by_cases hz : k = 0
    · exact .inl hz
    exact .inr (j5_log_count_lt (Nat.pos_of_ne_zero hz) (hk.trans_lt (Nat.lt_succ_self m)))
  have hhi (k : ℕ) (hk : m + 1 < k) :=
    j5_survival_above a v k ((Nat.zero_le _).trans_lt hk).ne' (j5_log_count_lt (Nat.succ_pos m) hk)
  have hmid : Tendsto (fun b ↦ survival (m + 1) (f b)) atTop (𝓝 w) := by
    have he (b : ℝ) : survival (m + 1) (f b) = w := by
      simp only [f, survival, Nat.add_one_ne_zero, ite_false, endpoint, v]
      rw [sub_add_cancel, show exp a = -log w from exp_log (neg_pos.mpr (log_neg hw hw₁)),
        neg_neg, exp_log hw]
    simpa only [he] using (tendsto_const_nhds (x := w) (f := atTop (α := ℝ)))
  intro k
  rcases lt_trichotomy k m with hk | rfl | hk
  · simpa only [mass, ite_eq_right hk.ne, ite_eq_right (hk.trans (Nat.lt_succ_self m)).ne, sub_self] using
      (j5_survival_below a v k (hlo k hk.le)).sub (j5_survival_below a v (k + 1) (hlo _ hk))
  · simpa only [mass, ite_true, eq_self] using (j5_survival_below a v k (hlo _ le_rfl)).sub hmid
  · rcases (show m + 1 ≤ k from hk).eq_or_lt with he | ht
    · subst k
      simpa only [mass, Nat.succ_ne_self, ite_false, ite_true, eq_self, sub_zero] using
        hmid.sub (hhi (m + 1 + 1) (Nat.lt_succ_self (m + 1)))
    · simpa only [mass, ite_eq_right hk.ne', ite_eq_right ht.ne', sub_self] using
        (hhi k ht).sub (hhi (k + 1) (ht.trans (Nat.lt_succ_self k)))

/-- Atlas discrete Weibull, all free, criterion and failure. A gap of two
gives attainment. Otherwise the point mass or the fitted adjacent-cell
law sets the unattained supremum. -/
theorem j5_joint_classification (hn : 0 < n) (x : Fin n → ℕ) :
    let M := ∃ p ∈ domain, IsMaxOn (logLik x) domain p
    (M ↔ ∃ i j, x i + 2 ≤ x j) ∧
    (¬ (∃ i j, x i + 2 ≤ x j) →
      ((∃ m, (∀ i, x i = m) ∧ sSup (logLik x '' domain) = 0 ∧
          ∃ f : ℝ → ℝ × ℝ, (∀ᶠ b in atTop, f b ∈ domain) ∧
            ∀ k, Tendsto (fun b ↦ mass k (f b)) atTop (𝓝 (if k = m then 1 else 0))) ∨
        ∃ m, (∀ i, x i = m ∨ x i = m + 1) ∧ (∃ i, x i = m) ∧ (∃ i, x i = m + 1) ∧
          sSup (logLik x '' domain) =
            (∑ i, log (if x i = m + 1 then upperFraction x m else 1 - upperFraction x m)) ∧
          ∃ f : ℝ → ℝ × ℝ, (∀ᶠ b in atTop, f b ∈ domain) ∧
            ∀ k, Tendsto (fun b ↦ mass k (f b)) atTop
              (𝓝 (if k = m then 1 - upperFraction x m
                else if k = m + 1 then upperFraction x m else 0)))) := by
  intro M
  obtain ⟨hu, hf⟩ := JoinsDiscreteWeibull.all_free_classification x hn
  refine ⟨⟨?_, fun h ↦ (hu h).exists⟩, ?_⟩
  · intro h
    by_contra hc
    exact (hf hc).1 h
  · intro h
    rcases (hf h).2 with ⟨m, hx, hsup⟩ | ⟨m, hx, hlo, hhi, hsup⟩
    · exact .inl ⟨m, hx, hsup, j5_constant_law m⟩
    · right
      let U := Finset.univ.filter fun i ↦ x i = m + 1
      let L := Finset.univ.filter fun i ↦ x i ≠ m + 1
      obtain ⟨i, hi⟩ := hlo
      obtain ⟨j, hj⟩ := hhi
      have hL : 0 < L.card := Finset.card_pos.mpr ⟨i, by simp [L, hi]⟩
      have hU : 0 < U.card := Finset.card_pos.mpr ⟨j, by simp [U, hj]⟩
      have hcard : L.card + U.card = n := by
        simpa [U, L, add_comm] using
          (Finset.card_filter_add_card_filter_not (s := Finset.univ) (fun i ↦ x i = m + 1))
      have hUn : U.card < n := by omega
      exact ⟨m, hx, ⟨i, hi⟩, ⟨j, hj⟩, hsup,
        j5_adjacent_law m (upperFraction x m)
          (div_pos (Nat.cast_pos.mpr hU) (Nat.cast_pos.mpr hn))
          ((div_lt_one (Nat.cast_pos.mpr hn)).mpr (Nat.cast_lt.mpr hUn))⟩

end UnivariateML.DiscreteWeibull

end
