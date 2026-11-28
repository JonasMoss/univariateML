module

public import UnivariateML.Family.Base8bBBinom

-- The repository license applies to this downstream module.
set_option linter.style.header false

/-! All held-size beta-binomial sample branches. -/

@[expose] public section

namespace UnivariateML.J4BBinom

open Set Filter Real
open scoped Topology

open BetaBinomial Base8bBBinom

/-- Atlas bbinom / size / criterion. Mixed binary data
attain on the empirical-proportion ray, with the higher-size dispersion test
and the flat size-zero case included. -/
theorem held_size {m n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) (hx : ∀ i, x i ≤ m) :
    ((∃ q ∈ domain, IsMaxOn (fun q : ℝ × ℝ ↦ logLik m x q.1 q.2) domain q) ↔
      m = 0 ∨
      (m = 1 ∧ (∃ i, x i = 0) ∧ ∃ i, x i = 1) ∨
      (2 ≤ m ∧ (∃ i, 0 < x i ∧ x i < m) ∧
        (m : ℝ) * proportion m x * (1 - proportion m x) < variance x)) ∧
    (m = 1 → (∃ i, x i = 0) → (∃ i, x i = 1) → ∀ q ∈ domain,
      IsMaxOn (fun t : ℝ × ℝ ↦ logLik m x t.1 t.2) domain q ↔
        q.1 / (q.1 + q.2) = proportion 1 x) := by
  refine ⟨held_size_criterion hn x hx, ?_⟩
  intro hm h0 h1 q hq
  subst m
  have H := mixed_binary_maximizers hn x hx h0 h1
  let D : Set (ℕ × ℝ × ℝ) := {t | (∀ i, x i ≤ t.1) ∧ t.2 ∈ domain}
  let L := fun t : ℕ × ℝ × ℝ ↦ logLik t.1 x t.2.1 t.2.2
  have hq' : (1, q.1, q.2) ∈ D := ⟨hx, hq⟩
  constructor
  · intro h
    obtain ⟨b, ⟨hd, hb⟩, _⟩ := H.2 1 one_pos
    have he : IsMaxOn L D (1, q.1, q.2) :=
      fun t ht ↦ (hb ht).trans (h (show (1, b) ∈ domain from hd.2))
    exact ((H.1 _ hq').mp he).2
  · intro h t ht
    exact ((H.1 _ hq').mpr ⟨rfl, h⟩) (a := (1, t.1, t.2))
      (show (1, t.1, t.2) ∈ D from ⟨hx, ht⟩)

/-- Atlas bbinom / size / failure. The excluded heights
at sizes two and above, the size-one point masses, and the flat attained
size-zero case are in one statement. -/
theorem held_size_ends {m n : ℕ} (hn : 0 < n)
    (x : Fin n → ℕ) (hx : ∀ i, x i ≤ m) :
    let L := fun q : ℝ × ℝ ↦ logLik m x q.1 q.2
    let Excluded := fun v ↦ IsLUB (L '' domain) v ∧ ∀ q ∈ domain, L q < v
    (m = 0 → (∀ q ∈ domain, L q = 0 ∧ IsMaxOn L domain q)) ∧
    (m = 1 → (((∀ i, x i = 0) ∨ (∀ i, x i = 1)) → Excluded 0)) ∧
    (2 ≤ m →
      ((∃ i, 0 < x i ∧ x i < m) →
      variance x ≤ (m : ℝ) * proportion m x * (1 - proportion m x) →
      Excluded (binomialLogLik m x (proportion m x)) ∧
      Tendsto (fun s : ℝ ↦ logLik m x (proportion m x / s)
        ((1 - proportion m x) / s)) (𝓝[>] 0) (𝓝 (binomialLogLik m x (proportion m x)))) ∧
    ((∀ i, x i = 0) → Excluded 0 ∧
      ∀ b > 0, Tendsto (fun a ↦ L (a,b)) (𝓝[>] 0) (𝓝 0)) ∧
    ((∀ i, x i = m) → Excluded 0 ∧
      ∀ b > 0, Tendsto (fun a ↦ L (a,b)) atTop (𝓝 0)) ∧
    ((∀ i, x i = 0 ∨ x i = m) → (∃ i, x i = 0) → (∃ i, x i = m) →
      let y : Fin n → ℕ := fun i ↦ if x i = 0 then 0 else 1
      let p := proportion 1 y
      let B := binomialLogLik 1 y p
      Excluded B ∧
        Tendsto (fun s : ℝ ↦ logLik m x (p*s) ((1-p)*s)) (𝓝[>] 0) (𝓝 B))) := by
  intro L Excluded
  refine ⟨?_, ?_, fun hm ↦ held_size_failure hm hn x hx⟩
  · intro hm
    have hz (i : Fin n) : x i = 0 := Nat.eq_zero_of_le_zero (hm ▸ hx i)
    have hL (q : ℝ × ℝ) : L q = 0 := by simp [L, hm, hz, logLik, risingLog]
    exact fun q _ ↦ ⟨hL q, fun t _ ↦ (hL t).trans_le (hL q).ge⟩
  · intro hm he
    have hpos : 0 < m := by omega
    have H : sSup (L '' domain) = 0 ∧ ∀ q ∈ domain, L q < 0 := by
      rcases he with hz | hs
      · exact allZero_sup hpos hn hz
      · exact allSize_sup hpos hn (fun i ↦ (hs i).trans hm.symm)
    refine ⟨?_, H.2⟩
    rw [← H.1]
    exact isLUB_csSup ⟨_, ⟨(1, 1), ⟨one_pos, one_pos⟩, rfl⟩⟩
      ⟨0, by rintro _ ⟨q, hq, rfl⟩; exact (H.2 q hq).le⟩

end UnivariateML.J4BBinom
end
