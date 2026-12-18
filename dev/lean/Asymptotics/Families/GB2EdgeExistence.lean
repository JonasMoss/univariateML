module

public import Asymptotics.Families.GB2EdgeCompact
public import Asymptotics.Families.GB2EdgeLimit
public import Asymptotics.Families.GB2EdgeAttain
import Mathlib.Analysis.Asymptotics.SpecificAsymptotics
import Mathlib.Tactic.FieldSimp

set_option linter.style.header false

/-! # Attainment in the two-width GB2 edge experiment

The first arrival is the reference point and the hard gain is zero.
A trial with nonnegative gain still competes after truncating its series
of nonnegative penalties. Choosing sufficiently long prefixes therefore
transfers the finite rank compactness theorem to the infinite experiment.

## Deviations

The arrival path must be strictly increasing and satisfy its strong law.
This pathwise result proves existence. Uniqueness and measurable selection
are separate questions.
-/

@[expose] public section
open Real Filter Topology
namespace Asymptotics.GB2Edge
variable {E : ℕ → ℝ}

private theorem arrival_rank (hE : Tendsto (fun n ↦ E n / (n : ℝ)) atTop (𝓝 1))
    {w : ℕ → ℝ} (hw : Tendsto w atTop atTop) (v : ℝ) (hv : 0 < v) :
    Tendsto (fun n ↦ (E ⌊w n * v⌋₊ - E 0) / w n) atTop (𝓝 v) := by
  let j (n : ℕ) := ⌊w n * v⌋₊
  have t := hw.atTop_mul_const hv
  have tj : Tendsto j atTop atTop := tendsto_nat_floor_atTop.comp t
  have h := (((hE.comp tj).mul (tendsto_nat_floor_div_atTop.comp t)).mul_const v).sub
    ((tendsto_const_nhds (x := E 0)).div_atTop hw)
  rw [one_mul, one_mul, sub_zero] at h
  apply h.congr'
  filter_upwards [tj.eventually (eventually_gt_atTop (0:ℕ)),
    hw.eventually (eventually_gt_atTop (0:ℝ))] with n hnj hn
  change E (j n) / (j n : ℝ) * ((j n : ℝ) / (w n * v)) * v - E 0 / w n = (E (j n) - E 0) / w n
  have hj : 0 < (j n : ℝ) := Nat.cast_pos.mpr hnj
  field_simp

theorem compact_limit (h : StrictMono E) (hE : Tendsto (fun n ↦ E n / (n : ℝ)) atTop (𝓝 1))
    (p : ℕ → Trial) (hp : ∀ n, 0 ≤ score E (p n).w (p n).u (p n).k (p n).b) :
    ∃ q : Trial, ∃ φ : ℕ → ℕ, StrictMono φ ∧ Approaches (p ∘ φ) q := by
  choose N hN using fun n : ℕ ↦ exists_nat_gt (max (n : ℝ) (n * (p n).w))
  have h1 (n : ℕ) : n ≤ N n :=
    Nat.cast_le.mp ((le_max_left _ _).trans (hN n).le : (n : ℝ) ≤ N n)
  have h2 (n : ℕ) : (n : ℝ) ≤ (N n : ℝ) / (p n).w :=
    (le_div_iff₀ (p n).pos).mpr ((le_max_right _ _).trans (hN n).le)
  let Y (_ i : ℕ) := E i - E 0
  have hr : RankPath N Y (fun n ↦ (p n).w) := by
    refine ⟨tendsto_atTop_mono h1 tendsto_id, fun _ ↦ sub_self _, ?_,
      fun i ↦ ⟨E i - E 0, tendsto_const_nhds⟩,
      tendsto_atTop_mono h2 tendsto_natCast_atTop_atTop, ?_⟩
    · intro n i _ j _ hij
      exact sub_le_sub_right (h.monotone hij) _
    · intro φ _ ht
      exact arrival_rank hE ht
  apply compact_competitors hr (r := fun _ ↦ 0) (fun _ ↦ le_rfl) tendsto_const_nhds
  refine Eventually.of_forall fun n ↦ ?_
  simp only [Competes, zero_mul, add_zero, one_mul, drift, lt_self_iff_false, ite_false]
  have hs := cost_summable h hE (p n).pos (p n).left (p n).right (p n).unit (p n).b
  exact (hs.sum_le_tsum (Finset.range (N n))
    (fun _ _ ↦ penalty_nonneg (p n).left (p n).right _)).trans (sub_nonneg.mp (hp n))

theorem exists_winner (h : StrictMono E) (hE : Tendsto (fun n ↦ E n / (n : ℝ)) atTop (𝓝 1)) :
    (∀ q : Trial, score E q.w q.u q.k q.b ≤ 0) ∨
    ∃ q : Trial, 0 < score E q.w q.u q.k q.b ∧
      ∀ p : Trial, score E p.w p.u p.k p.b ≤ score E q.w q.u q.k q.b := by
  apply attain_or_hard (fun q : Trial ↦ score E q.w q.u q.k q.b)
  intro p hp
  obtain ⟨q,φ,hφ,tw,tu,tk,tb⟩ := compact_limit h hE p hp
  exact ⟨q,φ,hφ,score_limit h hE (fun n ↦ (p (φ n)).pos) (fun n ↦ (p (φ n)).left)
    (fun n ↦ (p (φ n)).right) (fun n ↦ (p (φ n)).unit) q.pos tw tu tk tb⟩

end Asymptotics.GB2Edge
end
