module

public import Asymptotics.Families.EdgeBothFit

set_option linter.style.header false

/-! # Measuring the existence of competing trials outside a window

Split the trial domain into zero width and countably many regions
of width bounded away from zero. Each piece gives a closed set of
samples and competing trials. Its projection is sigma compact.

## Deviations

The data are nonnegative. The shape lower bound is positive.
-/

@[expose] public section

open Real Set MeasureTheory Filter Topology
namespace Asymptotics.ThinEdge

variable {L φ : ℝ → ℝ → ℝ} {N : ℝ → ℝ} {v c m : ℝ} {n : ℕ}

local notation "X" => (Fin n → ℝ) × ℝ × ℝ × JointParam

private def sheet (c : ℝ) (k : ℕ) (p : X) : Prop :=
  if k = 0 then p.2.2.1 = 0 ∧ ∀ i, p.2.1 ≤ c * n * p.1 i
  else 1 / (k : ℝ) ≤ p.2.2.1

private theorem sheet_adm (c : ℝ) (p : X) :
    (∃ k, sheet c k p) ↔ Admissible (fun i ↦ c * n * p.1 i) p.2.1 p.2.2.1 := by
  constructor
  · rintro ⟨k, hk⟩
    unfold sheet at hk
    split at hk
    · exact ⟨hk.1.ge, fun _ ↦ hk.2⟩
    · have hp := lt_of_lt_of_le (by positivity : 0 < 1 / (k : ℝ)) hk
      exact ⟨hp.le, fun h ↦ (hp.ne' h).elim⟩
  rintro ⟨ha, hh⟩
  rcases ha.eq_or_lt with hz | hp
  · exact ⟨0, by simp [sheet, hz.symm, hh hz.symm]⟩
  obtain ⟨k, hk⟩ := exists_nat_gt (1 / p.2.2.1)
  have hk' : 0 < k := by exact_mod_cast (lt_trans (by positivity : 0 < 1 / p.2.2.1) hk)
  refine ⟨k, ?_⟩
  rw [sheet, ite_eq_right hk'.ne', div_le_iff₀ (by positivity), mul_comm]
  exact ((div_lt_iff₀ hp).mp hk).le

private def inSheet (v c m B t : ℝ) (k : ℕ) : Set X :=
  {p | (∀ i, 0 ≤ p.1 i) ∧ sheet c k p ∧ m ≤ jointTrial v n p.2.2.2 1 ∧
    (B ≤ |p.2.1| ∨ B ≤ p.2.2.1 ∨ B ≤ ‖p.2.2.2‖) ∧
    |p.2.1 / (n * c)| ≤ t ∧ p.2.2.1 / n ≤ t ∧
    ‖jointTrial v n p.2.2.2 - (jointPoint v).truth‖ ≤ t}

private theorem closed_sheet (v c m B t : ℝ) (k : ℕ) :
    IsClosed (inSheet (n := n) v c m B t k) := by
  have hs : IsClosed {p : X | sheet c k p} := by
    by_cases hk : k = 0
    · simp only [sheet, hk, ite_true, ofPred_and, ofPred_forall]
      exact (isClosed_eq (by fun_prop) continuous_const).inter
        (isClosed_iInter fun _ ↦ isClosed_le (by fun_prop) (by fun_prop))
    simp only [sheet, ite_eq_right hk]
    exact isClosed_le continuous_const (by fun_prop)
  simp only [inSheet, ofPred_and, ofPred_forall, ofPred_or, jointTrial_one, jointTrial_norm]
  refine IsClosed.inter (isClosed_iInter fun i ↦ isClosed_le continuous_const (by fun_prop))
    (hs.inter ?_)
  repeat' first | apply IsClosed.inter | apply IsClosed.union | apply isClosed_le | fun_prop

private theorem gain_sheet (h : Family L c v) (hm : 0 < m)
    (hN : ContinuousOn N (Ioi 0)) (hφ : ContinuousOn (Function.uncurry φ) (Ioi 0 ×ˢ Ici 0))
    (B t : ℝ) (k : ℕ) :
    ContinuousOn (fun p : X ↦ freeGain L N φ v c p.1 p.2.1 p.2.2.1 p.2.2.2)
      (inSheet v c m B t k) := by
  let U := inSheet (n := n) v c m B t k
  let u := fun p : X ↦ jointTrial v n p.2.2.2 1
  let z := fun p : X ↦ jointTrial v n p.2.2.2 0
  have hu : Continuous u := by unfold u; simp only [jointTrial_one]; fun_prop
  have hz : Continuous z := by unfold z; simp only [jointTrial_zero]; fun_prop
  have hp (p : X) (hx : p ∈ U) : 0 < u p := hm.trans_le hx.2.2.1
  have ha (p : X) (hx : p ∈ U) : 0 ≤ p.2.2.1 := ((sheet_adm c p).mp ⟨k, hx.2.1⟩).1
  have hc : ContinuousOn (fun p ↦ N (u p)) U :=
    hN.comp hu.continuousOn (fun p hx ↦ hp p hx)
  have hb (i : Fin n) : ContinuousOn (fun p : X ↦ jointGain N φ v (p.1 i)
      (p.2.1 / (n * c)) (jointTrial v n p.2.2.2)) U := by
    have h₁ : ContinuousOn (fun p : X ↦ φ v (p.1 i)) U :=
      hφ.comp (f := fun p : X ↦ (v, p.1 i)) (by fun_prop) (fun p hx ↦ ⟨h.shape, hx.1 i⟩)
    have h₂ : ContinuousOn (fun p : X ↦
        φ (u p) (max (p.1 i - p.2.1 / (n * c)) 0 / exp (z p))) U :=
      hφ.comp (f := fun p : X ↦ (u p, max (p.1 i - p.2.1 / (n * c)) 0 / exp (z p)))
        (by fun_prop (disch := intros; positivity))
        (fun p hx ↦ ⟨hp p hx, div_nonneg (le_max_right _ _) (exp_pos _).le⟩)
    exact ((hc.sub hz.continuousOn).sub h₂).sub (continuousOn_const.sub h₁)
  have ht (i : Fin n) : ContinuousOn (fun p : X ↦
      L (u p) (max ((p.2.1 - c * n * p.1 i) / p.2.2.1) 0)) U := by
    have hq : ContinuousOn (fun p : X ↦ (p.2.1 - c * n * p.1 i) / p.2.2.1) U := by
      by_cases hk : k = 0
      · apply (continuousOn_const (c := (0 : ℝ))).congr
        intro p hx
        have he := hx.2.1
        rw [sheet, ite_eq_left hk] at he
        simp [he.1]
      refine ContinuousOn.div (by fun_prop) (by fun_prop) ?_
      intro p hx
      have he := hx.2.1
      rw [sheet, ite_eq_right hk] at he
      exact (lt_of_lt_of_le (by positivity) he).ne'
    exact h.joint.comp (f := fun p : X ↦ (u p, max ((p.2.1 - c * n * p.1 i) / p.2.2.1) 0))
      (hu.continuousOn.prodMk (continuous_max.comp_continuousOn
        (hq.prodMk continuousOn_const)))
      (fun p hx ↦ ⟨hp p hx, le_max_right _ _⟩)
  have hl : ContinuousOn (fun p : X ↦ log (1 + p.2.2.1 / (n * exp (z p)))) U := by
    by_cases hn : n = 0
    · simp only [hn, Nat.cast_zero, zero_mul, div_zero]
      exact continuousOn_const
    refine ContinuousOn.log (by fun_prop (disch := intros; positivity)) ?_
    intro p hx
    have := ha p hx
    positivity
  exact ((continuousOn_finsetSum _ fun i _ ↦ hb i).sub (continuousOn_const.mul hl)).sub
    (continuousOn_finsetSum _ fun i _ ↦ ht i)

def FreeEscape (L : ℝ → ℝ → ℝ) (N : ℝ → ℝ) (φ : ℝ → ℝ → ℝ)
    (v c m B t : ℝ) {n : ℕ} (x : Fin n → ℝ) : Prop :=
  ∃ D A r, (∀ i, 0 ≤ x i) ∧ Admissible (fun i ↦ c * n * x i) D A ∧
    m ≤ jointTrial v n r 1 ∧ (B ≤ |D| ∨ B ≤ A ∨ B ≤ ‖r‖) ∧
    (|D / (n * c)| ≤ t ∧ A / n ≤ t ∧ ‖jointTrial v n r - (jointPoint v).truth‖ ≤ t) ∧
    0 ≤ freeGain L N φ v c x D A r

theorem Family.escape_meas (h : Family L c v) (hm : 0 < m)
    (hN : ContinuousOn N (Ioi 0)) (hφ : ContinuousOn (Function.uncurry φ) (Ioi 0 ×ˢ Ici 0))
    (B t : ℝ) (n : ℕ) :
    MeasurableSet {x : Fin n → ℝ | FreeEscape L N φ v c m B t x} := by
  let E (k : ℕ) := {p : (Fin n → ℝ) × ℝ × ℝ × JointParam | p ∈ inSheet v c m B t k ∧
    0 ≤ freeGain L N φ v c p.1 p.2.1 p.2.2.1 p.2.2.2}
  have hc (k : ℕ) : IsClosed (E k) :=
    (closed_sheet v c m B t k).isClosed_le continuousOn_const (gain_sheet h hm hN hφ B t k)
  have he : {x : Fin n → ℝ | FreeEscape L N φ v c m B t x} = ⋃ k, Prod.fst '' E k := by
    ext x
    constructor
    · rintro ⟨D, A, r, hx, ha, hu, hh, ht, hg⟩
      obtain ⟨k, hk⟩ := (sheet_adm c (x, D, A, r)).mpr ha
      exact mem_iUnion.mpr ⟨k, (x, D, A, r), ⟨⟨hx, hk, hu, hh, ht⟩, hg⟩, rfl⟩
    intro ht
    obtain ⟨k, ⟨x, D, A, r⟩, ⟨⟨hx, hk, hu, hh, ht'⟩, hg⟩, rfl⟩ := mem_iUnion.mp ht
    exact ⟨D, A, r, hx, (sheet_adm c (x, D, A, r)).mp ⟨k, hk⟩, hu, hh, ht', hg⟩
  rw [he]
  apply MeasurableSet.iUnion
  intro k
  have hσ : IsSigmaCompact (E k) :=
    isSigmaCompact_univ.of_isClosed_subset (hc k) (subset_univ _)
  obtain ⟨K, hK, he⟩ := hσ.image continuous_fst
  rw [← he]
  exact MeasurableSet.iUnion fun i ↦ (hK i).measurableSet

end Asymptotics.ThinEdge
