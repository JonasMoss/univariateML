module

public import UnivariateML.Family.TP3GEDSd

-- Use the body of the public contact height to display its log form.
import all UnivariateML.Family.TP3GEDSd
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Ring

set_option linter.style.header false

@[expose] public section

open Set Real

namespace UnivariateML.MC1Ged

open Classical in
/-- At held standard deviation and fitted shape at least one, failure
requires exact width contact and has the stated multiplicity penalty.
A rational sample and rational positive deviation always attain. -/
theorem held_sd_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {σ : ℝ} (hσ : 0 < σ) :
    let D : Set (ℝ × ℝ) := Ioc (0 : ℝ) 1 ×ˢ univ
    let F := fun p : ℝ × ℝ ↦ log (TP3GEDSd.height x σ p)
    let r := sqrt 3 * σ
    ((¬ ∃ p ∈ D, IsMaxOn F D p) →
      ∃ a b : ℝ, (∀ i, x i ∈ Icc a b) ∧ (∃ i, x i = a) ∧ (∃ i, x i = b) ∧
        (b - a) / 2 = r ∧
        let k : ℝ := ((Finset.univ.filter fun i ↦ x i = a).card : ℕ)
        let l : ℝ := ((Finset.univ.filter fun i ↦ x i = b).card : ℕ)
        let B := -(n : ℝ) * log (2 * r) -
          2 * exp (-eulerMascheroniConstant) * sqrt (k * l)
        IsLUB (F '' D) B ∧ ∀ p ∈ D, F p < B) ∧
    ((∃ q : Fin n → ℚ, ∀ i, x i = q i) → (∃ s : ℚ, σ = s) →
      (∀ i j, (x j - x i) / 2 ≠ r) ∧ ∃ p ∈ D, IsMaxOn F D p) := by
  intro D F r
  let H := TP3GEDSd.height x σ
  have hp (p : ℝ × ℝ) (h : p ∈ D) : 0 < H p := by
    change 0 < TP3GEDSd.height x σ (p.1,p.2)
    rw [TP3GEDSd.height_eq_exp_logLik x p.2 hσ h.1.1]
    exact exp_pos _
  have he : (∃ p ∈ D, IsMaxOn F D p) ↔ ∃ p ∈ D, IsMaxOn H D p := by
    constructor <;> rintro ⟨p, h, hm⟩ <;> refine ⟨p,h,fun q hq ↦ ?_⟩
    · exact (log_le_log_iff (hp q hq) (hp p h)).mp (hm hq)
    · exact log_le_log (hp q hq) (hm hq)
  constructor
  · intro hf
    have hno := fun h ↦ hf (he.mpr h)
    obtain ⟨a,b,hx,ha,hb,hr,hB⟩ := TP3GEDSd.failure hn x hσ hno
    refine ⟨a,b,hx,ha,hb,hr,?_⟩
    let k : ℝ := ((Finset.univ.filter fun i ↦ x i = a).card : ℕ)
    let l : ℝ := ((Finset.univ.filter fun i ↦ x i = b).card : ℕ)
    have hform : TP3GEDSd.contactHeight x σ a b =
        (1 / (2 * r)) ^ n *
          exp (-(exp (-eulerMascheroniConstant) * (2 * sqrt (k * l)))) := rfl
    have hbase : 0 < 2 * r := by dsimp [r]; positivity
    have hpos : 0 < TP3GEDSd.contactHeight x σ a b := by
      rw [hform]
      positivity
    have hlog : log (TP3GEDSd.contactHeight x σ a b) =
        -(n : ℝ) * log (2 * r) -
        2 * exp (-eulerMascheroniConstant) * sqrt (k * l) := by
      rw [hform, log_mul (pow_ne_zero _ (one_div_ne_zero hbase.ne')) (exp_ne_zero _),
        log_pow, one_div, log_inv, log_exp]
      ring
    change IsLUB (F '' D) (-(n : ℝ) * log (2 * r) -
      2 * exp (-eulerMascheroniConstant) * sqrt (k*l)) ∧
      ∀ p ∈ D, F p < -(n : ℝ) * log (2 * r) -
        2 * exp (-eulerMascheroniConstant) * sqrt (k*l)
    rw [← hlog]
    refine ⟨⟨?_, ?_⟩, ?_⟩
    · rintro _ ⟨p,hp',rfl⟩
      exact log_le_log (hp p hp') (hB.1 (mem_image_of_mem H hp'))
    · intro M hM
      have hupper : exp M ∈ upperBounds (H '' D) := by
        rintro _ ⟨p,hp',rfl⟩
        exact (log_le_iff_le_exp (hp p hp')).mp (hM (mem_image_of_mem F hp'))
      exact (log_le_iff_le_exp hpos).mpr (hB.2 hupper)
    · intro p hp'
      apply log_lt_log (hp p hp')
      exact lt_of_le_of_ne (hB.1 (mem_image_of_mem H hp')) (fun eq ↦
        hno ⟨p,hp',fun q hq ↦ by rw [eq]; exact hB.1 (mem_image_of_mem H hq)⟩)
  · rintro ⟨q,hq⟩ ⟨s,hs⟩
    have hwidth (i j : Fin n) : (x j - x i) / 2 ≠ r := by
      dsimp [r]
      rw [hq i, hq j, hs]
      exact TP3GEDSd.rational_halfRange_noContact (q i) (q j) s (by
        intro hz
        simp [hz] at hs
        exact hσ.ne' hs)
    refine ⟨hwidth, he.mpr ?_⟩
    obtain ⟨a,b,_,⟨i,hi⟩,⟨j,hj⟩,hc⟩ := TP3GEDSd.criterion hn x hσ
    apply hc.mpr
    exact Or.inl (hi ▸ hj ▸ hwidth i j)

end UnivariateML.MC1Ged

end
