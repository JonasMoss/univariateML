module

public import Asymptotics.Families.GenBetaRidgeContest
public import Asymptotics.Families.GenBetaRidgeWitness

set_option linter.style.header false

/-! # Transferring a signed grid contest to the fitted mark

An excursion above the higher threshold forces the fitted scan above
an intermediate threshold. Its nearby retained witness beats the lower
threshold, so the contest determines the group of that witness. Moving
the block cut by a fixed margin absorbs the location error.

## Deviations

The implications hold with probability tending to one for any choice
that is a global winner with probability tending to one. Ties are allowed.
-/

public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge
open Face

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P (expMeasure 1)) {a l q : ℕ → Ω → ℝ}
  (hw : ∀ᶠ i in highProbability P, Winner (fun j : Fin i.1 ↦ s.obs j i.2)
    (a i.1 i.2) (l i.1 i.2) (q i.1 i.2))

private def Located {n : ℕ} (w : Fin n → ℝ) (a q u h δ : ℝ) :=
  ∃ j : RaceIndex n, level u n < signedPoint w j ∧
    0 < signs j.1 * (q - 1) ∧
    (j.2.1.val < cut h n → log a / log n ≤ h + 2 * δ) ∧
    (cut h n ≤ j.2.1.val → h - 2 * δ ≤ log a / log n)

include hw

private theorem force_point {h : ℝ} (hh : h ∈ Icc (0 : ℝ) 1)
    {u v : ℝ} (huv : u < v) (z : ℝ) {δ : ℝ} (hd : 0 < δ) :
    ∀ᶠ i in highProbability P, let w := fun j : Fin i.1 ↦ s.obs j i.2
      bulk w ≤ z → i.2 ∉ total s v z i.1 →
      Located w (a i.1 i.2) (q i.1 i.2) u h δ := by
  obtain ⟨err, he, _, hs⟩ := selection s
  obtain ⟨b, hb, hb'⟩ := exists_between huv
  filter_upwards [hw, hs 1 one_pos, witness s hb hd,
    highProbability_atTop P (he.eventually (gt_mem_nhds (show 0 < (v - b) / 2 by linarith))),
    highProbability_atTop P window_cover, highProbability_atTop P lattice_spec,
    highProbability_atTop P (level_sq v), highProbability_atTop P (cut_position hh hd)]
    with i hi hsel hwit herr hc hl hv hcut
  intro w hz ht
  have hnot : ¬ ∀ j : RaceIndex i.1, signedPoint w j ≤ level v i.1 :=
    fun h ↦ ht ⟨h, hz⟩
  obtain ⟨k, hk⟩ := not_forall.mp hnot
  have hmem : lattice i.1 k.2.2 + origin i.1 k.2.1 ∈ window i.1 := hc.1 k.2.1
    ⟨by linarith only [(hl.1 k.2.2).1], by linarith only [(hl.1 k.2.2).2]⟩
  have hgap := (hsel.2 _ _ _ hi).comparison.scan_gap _ hmem
  have hsqr := pow_lt_pow_left₀ (lt_of_not_ge hk) (show 0 ≤ level v i.1 from sqrt_nonneg _)
    (show (2 : ℕ) ≠ 0 by decide)
  have hsign : (signs k.1)^2 = 1 := by rw [← sq_abs, signs_abs, one_pow]
  rw [hv, signedPoint, mul_pow, hsign, one_mul, retainedPower] at hsqr
  have hhigh : centering i.1 + b < (scan w (a i.1 i.2))^2 / 2 := by
    unfold centering
    dsimp only [w] at hsqr ⊢
    linarith only [herr, hsqr, hgap]
  obtain ⟨j, hq, hj, t, ht, hdist⟩ := hwit _ _ _ hi hhigh
  obtain ⟨hlo, hhi⟩ := abs_le.mp hdist
  obtain ⟨hl, hr⟩ := hcut j.2.1 t ht
  exact ⟨j, hj, hq, fun hk ↦ by linarith only [hl hk, hhi],
    fun hk ↦ by linarith only [hr hk, hlo]⟩

theorem force_left {r h : ℝ} (hh : h ∈ Icc (0 : ℝ) 1) (hr : h < r)
    (e : Bool) {u v : ℝ} (huv : u < v) (x z : ℝ) :
    ∀ᶠ i in highProbability P, i.2 ∈ contest s h e x u z i.1 → i.2 ∉ total s v z i.1 →
      marked r e i.1 (a i.1 i.2) (q i.1 i.2) := by
  filter_upwards [force_point s hw hh huv z (show 0 < (r - h) / 3 by linarith)]
    with i hi hc ht
  obtain ⟨j, hj, hq, hl, _⟩ := hi hc.2 ht
  have htag : tag h e i.1 j := by
    by_contra hnot
    exact hj.not_ge (by simpa only [ite_eq_right hnot] using hc.1 j)
  rw [htag.2] at hq
  exact ⟨by linarith only [hl htag.1, hr], hq⟩

theorem force_right {r h : ℝ} (hh : h ∈ Icc (0 : ℝ) 1) (hr : r < h)
    (e : Bool) {u v : ℝ} (huv : u < v) (x z : ℝ) :
    ∀ᶠ i in highProbability P, i.2 ∈ contest s h e u x z i.1 → i.2 ∉ total s v z i.1 →
      ¬ marked r e i.1 (a i.1 i.2) (q i.1 i.2) := by
  filter_upwards [force_point s hw hh huv z (show 0 < (h - r) / 3 by linarith)]
    with i hi hc ht hm
  obtain ⟨j, hj, hq, _, hu⟩ := hi hc.2 ht
  have htag : tag h e i.1 j := by
    constructor
    · by_contra! h'
      linarith only [hu h', hm.1, hr]
    · have he := hm.2
      revert hq
      generalize j.1 = b
      cases b <;> cases e <;> simp [signs] at he ⊢ <;> linarith
  exact hj.not_ge (by simpa only [ite_eq_left htag] using hc.1 j)

end Asymptotics.GenBetaRidge
end
