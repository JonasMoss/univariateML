module
public import Asymptotics.Families.BhattSelector
public import Asymptotics.Families.BhattLocalization

set_option linter.style.header false

/-! # Two-edge winners and the pooled one-edge identity

With either fit mask there is almost surely a unique limiting maximizer.
With the centre held, doubling the common displacement and width gives
the entire one-edge experiment on the very same exponential path.

## Deviations

The hard comparison uses gains over the shortest covering interval.
The factor two in the pooled identity applies to both coordinates,
not to the log likelihood gain.
-/

@[expose] public section
open Real Set MeasureTheory ProbabilityTheory Filter Topology

namespace Asymptotics.BhattWinner
open BhattRace BhattDepth BhattExperiment BhattSelector
open LeftEMGEdgeRace

variable {w : Path}

theorem spec (hw : Good w) (held : Bool) :
    winner held w ∈ insert 0 (smooth held) ∧
      IsMaxOn (limit held w) (insert 0 (smooth held)) (winner held w) := by
  obtain ⟨_,W,hc⟩ := BhattLocalization.localization hw held
  exact ⟨((choose held).choose_spec.2 w).1,
    ((choose held).choose_spec.2 w).2 hw (W.exists_limit (W.attain hc))⟩

theorem unique (held : Bool) : ∀ᵐ w ∂law, {p | p ∈ insert (0 : Point) (smooth held) ∧
    IsMaxOn (limit held w) (insert 0 (smooth held)) p}.Subsingleton :=
  (BhattUnique.experiment held (measurable_value held) fun _ hw ↦
    (spec hw held).2.isLUB (spec hw held).1).ae_smoothing_unique

noncomputable def double (p : Point) : LeftEMGEdgeWindow.Point := (2 * p.1.1, 2 * p.2)

theorem pool (hw : Good w) {p : Point} (hp : p ∈ insert 0 (smooth true)) :
    limit true w p = LeftEMGEdgeWindow.limit w.2 (double p) := by
  rcases hp with rfl | hp
  · simp [limit, LeftEMGEdgeWindow.limit, double]
  have ht := hp.1
  have he := hp.2 rfl
  have hg (i : ℕ) : gap true w (i + 1) = Twopiece4GedRaceConvergence.gap w.2 i / 2 := by
    simp only [gap, base, anchor, ↓reduceIte, arrival, Twopiece4GedRaceConvergence.gap,
      Finset.sum_range_succ' w.2 (i + 1), Nat.zero_add, Finset.range_one, Finset.sum_singleton]
    ring
  have hs (b : Bool) : side p.1 b = p.1.1 := by cases b <;> simp [side, he]
  have h0 : penalty true w p 0 = loss (-(2 * p.1.1) / (2 * p.2)) := by
    unfold penalty
    rw [hs, show gap true w 0 = 0 by simp [gap, base, anchor]]
    congr 1
    ring
  have h1 (i : ℕ) : penalty true w p (i+1) =
      loss ((Twopiece4GedRaceConvergence.gap w.2 i - 2 * p.1.1) / (2 * p.2)) := by
    unfold penalty
    rw [hg, hs]
    congr 1
    ring
  rw [limit, ite_eq_left ht, (summable hw true ht).tsum_eq_zero_add, h0]
  simp only [h1, double, LeftEMGEdgeWindow.limit, ite_eq_left (mul_pos two_pos ht),
    criterion, total, he]
  ring

theorem pooled_winner : ∀ᵐ w ∂law,
    double (winner true w) = LeftEMGEdgeWinner.winner w.2 ∧
    value true w = LeftEMGEdgeWinner.value w.2 := by
  have hm : MeasurePreserving Prod.snd law stdExpSpace := measurePreserving_snd
  filter_upwards [BhattExperiment.good_ae,
    hm.quasiMeasurePreserving.ae LeftEMGEdgeWinner.unique_winner] with w hw hu
  obtain ⟨hp,hop⟩ := spec hw true
  have he : double (winner true w) = LeftEMGEdgeWinner.winner w.2 := by
    apply (hu _).mp
    constructor
    · rcases hp with he | hs
      · simp [he, double]
      · exact Or.inr (mul_pos two_pos hs.1)
    intro q hq
    let p : Point := ((q.1/2, q.1/2), q.2/2)
    have h : p ∈ insert 0 (smooth true) := by
      rcases hq with rfl | hq
      · simp [p]
      · exact Or.inr ⟨div_pos hq two_pos, fun _ ↦ rfl⟩
    have hd : double p = q := Prod.ext (by simp [p, double]; ring) (by simp [p, double]; ring)
    have hl : limit true w p ≤ limit true w (winner true w) := hop h
    rwa [pool hw h, hd, pool hw hp] at hl
  exact ⟨he, by rw [value, pool hw hp, he]; rfl⟩

theorem pooled_probability :
    law {w | winner true w = 0} = stdExpSpace {x | LeftEMGEdgeWinner.winner x = 0} := by
  have hm : MeasurePreserving Prod.snd law stdExpSpace := measurePreserving_snd
  rw [← hm.measure_preimage (measurableSet_eq_fun LeftEMGEdgeWinner.measurable_winner
    measurable_const).nullMeasurableSet]
  apply measure_congr
  filter_upwards [pooled_winner, BhattExperiment.good_ae] with w he hw
  change (winner true w = 0) ↔ (LeftEMGEdgeWinner.winner w.2 = 0)
  rw [← he.1]
  rcases (spec hw true).1 with hp | hp
  · simp [hp, double]
  have ht : 0 < (winner true w).2 := hp.1
  exact iff_of_false (fun h ↦ ht.ne' (congrArg Prod.snd h))
    (fun h ↦ (mul_pos two_pos ht).ne' (congrArg Prod.snd h))

end Asymptotics.BhattWinner
