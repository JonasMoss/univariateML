module

public import UnivariateML.Family.PGWEnvelope

-- The repository license applies to this downstream module.
set_option linter.style.header false

/-! Maximum-height escape classification, including finite ties. -/

@[expose] public section

namespace UnivariateML.J4PGW

open Set Filter Real
open scoped Topology

open PGWEnvelope

variable {n : ℕ}

private theorem loss_strict {u v : ℝ} (hv : 0 ≤ v) (hvu : v < u) :
    loss u < loss v := by
  have he := mul_lt_mul_of_pos_right (add_one_lt_exp (sub_ne_zero.mpr hvu.ne'))
    (exp_pos v)
  rw [← exp_add, sub_add_cancel] at he
  have hv' : 1 ≤ exp v := by simpa using exp_le_exp.mpr hv
  have hh := mul_le_mul_of_nonneg_right hv' (sub_nonneg.mpr hvu.le)
  unfold loss
  nlinarith only [he, hh]

private theorem threshold_strict_location {y : Fin n → ℝ} {i : Fin n}
    (hmin : ∀ l, y i ≤ y l) {s k : ℝ} (hs : s < y i) (hk : 0 < k) :
    thresholdProduct y s k < thresholdProduct y (y i) k := by
  unfold thresholdProduct
  have h (l : Fin n) : log k + loss (k * (y l - s)) <
      log k + loss (k * (y l - y i)) := by
    apply add_lt_add_right
    exact loss_strict (mul_nonneg hk.le (sub_nonneg.mpr (hmin l)))
      (mul_lt_mul_of_pos_left (sub_lt_sub_left hs _) hk)
  exact Finset.sum_lt_sum (fun l _ ↦ (h l).le) ⟨i, Finset.mem_univ _, h i⟩

/-- Atlas pgw / all free / failure. An escaping maximizing
sequence has a winning Gompertz or threshold subsequence, even when a
finite point ties the boundary. -/
theorem all_free (hn : 0 < n) (y : Fin n → ℝ) :
    let L := fun p : ℝ × ℝ × ℝ ↦ logProduct y p.1 p.2.1 p.2.2
    let V := L '' physicalDomain
    ((∀ i j, y i = y j) →
      Tendsto (fun b ↦ logProduct y b 1 (y ⟨0, hn⟩)) atTop atTop ∧ ¬ BddAbove V) ∧
    ((∃ i j, y i ≠ y j) →
      ∃ i : Fin n, (∀ j, y i ≤ y j) ∧
      ∃ g ∈ Weibull.domain, ∃ k > 0,
        IsMaxOn (fun q : ℝ × ℝ ↦ gompertzProduct y q.1 q.2) Weibull.domain g ∧
        IsMaxOn (thresholdProduct y (y i)) (Ioi 0) k ∧
        let G := gompertzProduct y g.1 g.2
        let T := thresholdProduct y (y i) k
        BddAbove V ∧
        ((¬ ∃ p ∈ physicalDomain, IsMaxOn L physicalDomain p) ↔
          (∀ p ∈ physicalDomain, L p < max G T) ∧ sSup V = max G T) ∧
        (∀ {b c μ : ℕ → ℝ}, (∀ᶠ t in atTop, 0 < b t) → (∀ᶠ t in atTop, 0 < c t) →
          Tendsto (fun t ↦ logProduct y (b t) (c t) (μ t)) atTop (𝓝 (sSup V)) →
          (¬ ∃ p ∈ chartDomain, 0 < p.2.2 ∧ ∃ φ : ℕ → ℕ, StrictMono φ ∧
            Tendsto (fun t ↦ (b (φ t), c (φ t) * exp (-b (φ t) * μ (φ t)), (c (φ t))⁻¹))
              atTop (𝓝 p)) →
          (∃ p ∈ Weibull.domain, ∃ φ : ℕ → ℕ, StrictMono φ ∧
            Tendsto (fun t ↦ (b (φ t), c (φ t) * exp (-b (φ t) * μ (φ t)), (c (φ t))⁻¹))
              atTop (𝓝 (p.1, p.2, 0)) ∧ gompertzProduct y p.1 p.2 = sSup V) ∨
          (∃ v > 0, ∃ φ : ℕ → ℕ, StrictMono φ ∧ Tendsto (b ∘ φ) atTop atTop ∧
            Tendsto (μ ∘ φ) atTop (𝓝 (y i)) ∧
            Tendsto (fun t ↦ b (φ t) * c (φ t)) atTop (𝓝 v) ∧
            Tendsto (fun t ↦ logistic (b (φ t) * (y i - μ (φ t)))) atTop (𝓝 1) ∧
            thresholdProduct y (y i) v = sSup V))) := by
  intro L V
  obtain ⟨hcst, hnc⟩ := all_free_escape_classification hn y
  refine ⟨hcst, ?_⟩
  intro hne
  obtain ⟨i, hmin, g, hg, k, hk, hGmax, hTmax, hV, hcrit, _⟩ := hnc hne
  refine ⟨i, hmin, g, hg, k, hk, hGmax, hTmax, hV, hcrit, ?_⟩
  intro b c μ hb hc ht hescape
  obtain ⟨v, w, hvw⟩ := hne
  obtain ⟨j, _, hj⟩ := Finset.exists_max_image Finset.univ y ⟨v, Finset.mem_univ _⟩
  have hmax (t : Fin n) := hj t (Finset.mem_univ t)
  have hij : y i < y j := by
    by_contra! h
    exact hvw ((le_antisymm (hmax v) (h.trans (hmin v))).trans
      (le_antisymm (hmax w) (h.trans (hmin w))).symm)
  let C := sSup V
  have hub (p : ℝ × ℝ × ℝ) (hp : p ∈ physicalDomain) : L p ≤ C :=
    le_csSup hV (mem_image_of_mem _ hp)
  obtain ⟨_, hT⟩ := faces_le_of_upper_bound hmin hub
  have hM : ∀ᶠ t in atTop, C - 1 ≤ logProduct y (b t) (c t) (μ t) :=
    ht.eventually (Ici_mem_nhds (by dsimp [C]; linarith))
  rcases competitive_subsequence hij hmin (C - 1) hb hc hM with
    ⟨⟨B, r, h⟩, hp, φ, hφ, hpL, hL⟩ | ⟨s, k, ρ, φ, hφ, hs, hk, hρ, hbφ, hμφ, hkφ, hqφ, hL⟩
  · have hval : chart y (B, r, h) = C := tendsto_nhds_unique hL (ht.comp hφ.tendsto_atTop)
    have h₀ : h = 0 := by
      by_contra hh
      exact hescape ⟨(B, r, h), hp, lt_of_le_of_ne hp.2.2 (Ne.symm hh), φ, hφ, hpL⟩
    subst h
    have hv : gompertzProduct y B r = C := hval
    refine Or.inl ⟨(B, r), ⟨hp.1, hp.2.1⟩, φ, hφ, hpL, hv⟩
  · have hv : thresholdProduct y s k +
        (if s = y i then ((Finset.univ.filter fun l ↦ y l = y i).card : ℝ) * log ρ else 0) = C :=
      tendsto_nhds_unique hL (ht.comp hφ.tendsto_atTop)
    have hsy : s = y i := by
      by_contra! h
      have hlt := threshold_strict_location hmin (lt_of_le_of_ne hs h) hk
      simp [h] at hv
      exact hlt.not_ge ((hT k hk).trans_eq hv.symm)
    subst s
    have hm : 0 < ((Finset.univ.filter fun l ↦ y l = y i).card : ℝ) := by
      exact_mod_cast Finset.card_pos.mpr ⟨i, by simp⟩
    have hρ₁ : ρ = 1 := by
      by_contra! h
      have hl : log ρ < 0 := log_neg hρ.1 (lt_of_le_of_ne hρ.2 h)
      have hneg := mul_neg_of_pos_of_neg hm hl
      have hle := hT k hk
      simp only [ite_true] at hv
      linarith only [hv, hneg, hle]
    simp only [hρ₁, log_one, mul_zero, ite_true, add_zero] at hv
    refine Or.inr ⟨k, hk, φ, hφ, hbφ, hμφ, hkφ, hρ₁ ▸ hqφ, hv⟩

end UnivariateML.J4PGW
end
