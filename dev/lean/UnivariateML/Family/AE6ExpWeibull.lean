module

public import UnivariateML.Generic.AE6Counts
public import UnivariateML.Family.AE3ExpWeibull
public import UnivariateML.Family.EVExpWeibull
public import UnivariateML.Family.Shape2ExpWeibull
public import UnivariateML.Family.Shape3ExpWeibull

set_option linter.style.header false

/-! Fixed-count attainment and uniqueness for exponentiated Weibull.

## Deviations

The all-free statement includes the exact comparison against both escape heights.
The exact replicated nonuniqueness example is not established here.
-/

@[expose] public section

open Set Filter MeasureTheory Real
open UnivariateML.AE5Lomax (expanded)

namespace UnivariateML.AE6ExpWeibull

noncomputable section

variable {n m : ℕ}

private theorem physical_eq {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    {w : Fin n → ℕ} {param : (Fin m → ℝ) → AE3ExpWeibull.Parameters} (p : Fin m → ℝ)
    (ha : 0 < (param p).2.1) :
    AE3WeightedChart.likelihood (AE3ExpWeibull.density param) (fun _ ↦ 0) w p x =
      ShapeFacesExpWeibull.logLik (expanded w x) (param p).1 (param p).2.1 (param p).2.2 := by
  have he := AE6Counts.sum_expanded w x (fun t ↦ AE3ExpWeibull.density param (p, t))
  simp only [AE3WeightedChart.likelihood, zero_add]
  rw [← he]
  unfold ShapeFacesExpWeibull.logLik Weibull.logLik
  have hconst : (Fintype.card (Σ i, Fin (w i)) : ℝ) * log (param p).2.2 =
      ∑ _ : Fin (Fintype.card (Σ i, Fin (w i))), log (param p).2.2 := by
    simp [nsmul_eq_mul]
  rw [hconst, Finset.mul_sum, ← Finset.sum_add_distrib, ← Finset.sum_add_distrib]
  apply Finset.sum_congr rfl
  intro j _
  have hj : 0 < expanded w x j := hx _
  simp only [AE3ExpWeibull.density, Weibull.logDensity]
  rw [Real.rpow_def_of_pos (div_pos hj ha),
    mul_comm (log (expanded w x j / (param p).2.1)) (param p).1,
    Real.log_div hj.ne' ha.ne']
  ring

private theorem wins_iff {P : Type*} {D : Set P} {param : (Fin m → ℝ) → AE3ExpWeibull.Parameters}
    {w : Fin n → ℕ} {x : Fin n → ℝ} (hn : 0 < n) (hx : ∀ i, 0 < x i)
    (e : (Fin m → ℝ) ≃ P) (b a c : P → ℝ)
    (he : ∀ p, param p = (b (e p), a (e p), c (e p)))
    (hD : ∀ v, v ∈ D ↔ 0 < b v ∧ 0 < a v ∧ 0 < c v) (v : P) :
    UniqueAE.Winner (AE3WeightedChart.domain (AE3ExpWeibull.support param))
      (AE3WeightedChart.likelihood (AE3ExpWeibull.density param) (fun _ ↦ 0) w) x (e.symm v) ↔
    v ∈ D ∧ IsMaxOn (fun q ↦ ShapeFacesExpWeibull.logLik (expanded w x) (b q) (a q) (c q)) D v := by
  have hd (q : P) :
      (e.symm q, x) ∈ AE3WeightedChart.domain (AE3ExpWeibull.support param) ↔ q ∈ D := by
    change (∀ i, (e.symm q, x i) ∈ AE3ExpWeibull.support param) ↔ q ∈ D
    simp only [AE3ExpWeibull.support, mem_ofPred_eq, he, Equiv.apply_symm_apply]
    constructor
    · intro h
      obtain ⟨hb, ha, hc, _⟩ := h ⟨0, hn⟩
      exact (hD q).mpr ⟨hb, ha, hc⟩
    · intro h i
      obtain ⟨hb, ha, hc⟩ := (hD q).mp h
      exact ⟨hb, ha, hc, hx i⟩
  have hl (q : P) (hq : q ∈ D) := physical_eq hx (w := w) (param := param) (e.symm q)
    (by simpa only [he, Equiv.apply_symm_apply] using ((hD q).mp hq).2.1)
  simp only [he, Equiv.apply_symm_apply] at hl
  exact AE6Counts.winner_equiv e id strictMono_id hd hl v

/-- At held positive scale the exact test characterizes attainment on every
positive sample, and characterizes singleton attainment almost everywhere
on the fixed-count chart with five or more free levels. -/
theorem held_scale (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) {a : ℝ} (ha : 0 < a) :
    (∀ x : Fin n → ℝ, 0 < n → (∀ i, 0 < x i) →
      ((∃ p ∈ Weibull.domain,
        IsMaxOn (fun q : ℝ × ℝ ↦ ShapeFacesExpWeibull.logLik (expanded w x) q.1 a q.2)
          Weibull.domain p) ↔
        (∃ i j, x i ≠ x j) ∧ ∃ i, a < x i)) ∧
    (∀ x : Fin n → ℝ, 0 < n → (∀ i, 0 < x i) →
      (∀ v ≥ a, (∀ i, x i = v) →
        Tendsto (fun b ↦ ShapeFacesExpWeibull.logLik (expanded w x) b a
          (exp (exp (b * log (v / a))))) atTop atTop) ∧
      ((∀ i, x i ≤ a) → (∃ i, x i < a) →
        let y := expanded w x
        let P := Shape2ExpWeibull.heldPowerTrace y a
          ((Fintype.card (Σ i, Fin (w i)) : ℝ) / ∑ j, -log (y j / a))
        let ell := fun p : ℝ × ℝ ↦ ShapeFacesExpWeibull.logLik y p.1 a p.2
        IsLUB (ell '' Weibull.domain) P ∧ ∀ p ∈ Weibull.domain, ell p < P) ∧
      ((∃ i j, x i ≠ x j) → (∃ i, a < x i) →
        let y := expanded w x
        let d := fun i ↦ log (y i / a)
        let W := {b ∈ Ioi (0 : ℝ) | Shape2ExpWeibull.heldScaleProfile d 1 ≤
          Shape2ExpWeibull.heldScaleProfile d b}
        let S := {b ∈ W | deriv (Shape2ExpWeibull.heldScaleProfile d) b = 0}
        IsCompact W ∧ S.Finite ∧ S.Nonempty ∧
          ∀ p ∈ Weibull.domain,
            IsMaxOn (fun q : ℝ × ℝ ↦ ShapeFacesExpWeibull.logLik y q.1 a q.2) Weibull.domain p ↔
            p.1 ∈ S ∧ p.2 = (Fintype.card (Σ i, Fin (w i)) : ℝ) /
              Shape2ExpWeibull.heldScaleRate d p.1 ∧
            IsMaxOn (Shape2ExpWeibull.heldScaleProfile d) S p.1)) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      ((∃! p : ℝ × ℝ, p ∈ Weibull.domain ∧
        IsMaxOn (fun q : ℝ × ℝ ↦ ShapeFacesExpWeibull.logLik (expanded w x) q.1 a q.2)
          Weibull.domain p) ↔ (∃ i j, x i ≠ x j) ∧ ∃ i, a < x i)) := by
  have criterion (x : Fin n → ℝ) (hn : 0 < n) (hx : ∀ i, 0 < x i) :=
    Shape2ExpWeibull.held_scale_attains_iff (AE6Counts.expanded_card_pos hw hn)
      (x := expanded w x) (fun i ↦ hx _) ha
  refine ⟨?_, ?_, ?_⟩
  · intro x hn hx
    have hc := criterion x hn hx
    rw [AE6Counts.nonconstant_expanded_iff hw, AE6Counts.exists_expanded_iff hw] at hc
    exact hc
  · intro x hn hx
    have hN := AE6Counts.expanded_card_pos hw hn
    have hy (i) : 0 < expanded w x i := hx _
    obtain ⟨_, hc, hf⟩ := Shape3ExpWeibull.held_scale_classification hN hy ha
    refine ⟨fun v hv he ↦ hc v hv (fun i ↦ he _), ?_, ?_⟩
    · intro hle hlt
      exact hf (fun i ↦ hle _)
        ((AE6Counts.exists_expanded_iff hw x (· < a)).mpr hlt)
    · intro hne habove
      exact Shape2ExpWeibull.held_scale_maximizer_set hN hy ha
        ((AE6Counts.nonconstant_expanded_iff hw x).mpr hne)
        ((AE6Counts.exists_expanded_iff hw x (fun t ↦ a < t)).mpr habove)
  intro hn
  filter_upwards [AE3ExpWeibull.held_scale_ae_unique a hn w hw] with x h hx
  have hc := criterion x (by omega) hx
  rw [AE6Counts.nonconstant_expanded_iff hw, AE6Counts.exists_expanded_iff hw] at hc
  let e := finTwoArrowEquiv ℝ
  have ht := wins_iff (by omega : 0 < n) hx (w := w) e Prod.fst (fun _ ↦ a) Prod.snd
    (fun _ ↦ rfl) (D := Weibull.domain) (fun v ↦ by
      change (0 < v.1 ∧ 0 < v.2) ↔ _
      simp [ha])
  exact (AE6Counts.existsUnique_iff_exists (fun p q hp hq ↦
    e.symm.injective (h _ _ ((ht p).mpr hp) ((ht q).mpr hq)))).trans hc

private def triple : (Fin 3 → ℝ) ≃ (ℝ × ℝ × ℝ) where
  toFun p := (p 0, p 1, p 2)
  invFun p := ![p.1, p.2.1, p.2.2]
  left_inv p := by funext i; fin_cases i <;> rfl
  right_inv p := rfl

private def positive : Set (ℝ × ℝ × ℝ) :=
  {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}

private theorem values_eq (y : Fin m → ℝ) :
    EVExpWeibull.finiteValues y =
      (fun p ↦ ShapeFacesExpWeibull.logLik y p.1 p.2.1 p.2.2) '' positive := by
  ext v
  constructor
  · rintro ⟨b, hb, p, hp, hv⟩
    exact ⟨(b, p), ⟨hb, hp.1, hp.2⟩, hv⟩
  · rintro ⟨p, hp, hv⟩
    exact ⟨p.1, hp.1, p.2, ⟨hp.2.1, hp.2.2⟩, hv⟩

private theorem greatest_iff {P : Type*} (L : P → ℝ) (D : Set P) :
    (∃ v, IsGreatest (L '' D) v) ↔ ∃ p ∈ D, IsMaxOn L D p := by
  constructor
  · rintro ⟨_, ⟨p, hp, rfl⟩, hm⟩
    exact ⟨p, hp, fun q hq ↦ hm ⟨q, hq, rfl⟩⟩
  · rintro ⟨p, hp, hm⟩
    exact ⟨L p, ⟨p, hp, rfl⟩, by rintro _ ⟨q, hq, rfl⟩; exact hm hq⟩

/-- The all-free singleton criterion compares a finite witness with the
optimized inverse-Weibull and cutoff power heights. Equality is retained. -/
theorem all_free (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 7 ≤ n) :
    ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      let y := expanded w x
      let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
      let ell := fun p : ℝ × ℝ × ℝ ↦ ShapeFacesExpWeibull.logLik y p.1 p.2.1 p.2.2
      ∀ M, (∀ i, log (y i) ≤ M) → (∃ i, log (y i) = M) →
        ((∀ i j, x i = x j) → ¬ BddAbove (ell '' D) ∧
          ¬ ∃ p ∈ D, IsMaxOn ell D p) ∧
        ((∃ i j, x i ≠ x j) → ∃ p ∈ Weibull.domain,
          IsMaxOn (fun q : ℝ × ℝ ↦ Weibull.Inverse.logLik y q.1 q.2) Weibull.domain p ∧
          let F := max (Weibull.Inverse.logLik y p.1 p.2) (EVExpWeibull.physicalPowerValue y M)
          BddAbove (ell '' D) ∧
          ((∃! q, q ∈ D ∧ IsMaxOn ell D q) ↔ ∃ q ∈ D, F ≤ ell q) ∧
          ((∀ q ∈ D, ell q < F) ↔ IsLUB (ell '' D) F ∧ ¬ ∃ q ∈ D, IsMaxOn ell D q)) := by
  filter_upwards [AE3ExpWeibull.all_free_ae_unique hn w hw] with x h hx y D ell M hM htop
  have ht := wins_iff (by omega : 0 < n) hx (w := w) triple
    Prod.fst (fun p ↦ p.2.1) (fun p ↦ p.2.2) (fun _ ↦ rfl) (D := D) (fun _ ↦ Iff.rfl)
  have hu : (∃! q, q ∈ D ∧ IsMaxOn ell D q) ↔ ∃ q ∈ D, IsMaxOn ell D q :=
    AE6Counts.existsUnique_iff_exists fun p q hp hq ↦
      triple.symm.injective (h _ _ ((ht p).mpr hp) ((ht q).mpr hq))
  have ⟨hc, hv⟩ := EVExpWeibull.all_free_classification
    (AE6Counts.expanded_card_pos hw (by omega)) (x := y) (fun i ↦ hx _) hM htop
  constructor
  · intro he
    have hh := hc (by rintro ⟨i, j, hij⟩; exact hij (he _ _))
    rw [values_eq y, greatest_iff] at hh
    exact hh
  · intro he
    obtain ⟨p, hp, hm, hb, ha, hf, _⟩ :=
      hv ((AE6Counts.nonconstant_expanded_iff hw x).mpr he)
    rw [values_eq y] at hb
    rw [values_eq y, greatest_iff] at ha hf
    refine ⟨p, hp, hm, hb, hu.trans (ha.trans ?_), ?_⟩
    · constructor
      · rintro ⟨_, ⟨q, hq, rfl⟩, hh⟩
        exact ⟨q, hq, hh⟩
      · rintro ⟨q, hq, hh⟩
        exact ⟨ell q, ⟨q, hq, rfl⟩, hh⟩
    · exact (show (∀ q ∈ D, ell q < _) ↔ ∀ v ∈ ell '' D, v < _ from
        ⟨by rintro h _ ⟨q, hq, rfl⟩; exact h q hq,
         fun h q hq ↦ h _ ⟨q, hq, rfl⟩⟩).trans hf

end

end UnivariateML.AE6ExpWeibull

end
