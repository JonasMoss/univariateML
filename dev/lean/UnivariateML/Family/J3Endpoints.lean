module

public import UnivariateML.Family.Cauchy
public import UnivariateML.Family.HeldSweepDoublePareto
public import UnivariateML.Family.Endpoint
public import UnivariateML.Family.Laplace
import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section

open Set Filter Real
open scoped Topology

namespace UnivariateML.J3Endpoints

variable {n : ℕ}

/-- Atlas cauchy, location, failure: half mass has a finite, strictly
unattained scale-zero supremum, and majority mass diverges at scale zero. -/
theorem cauchy_failure (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) :
    let L := Cauchy.logLik x μ
    let k := Cauchy.multiplicity x μ
    let c := Cauchy.collapseValue x μ
    (2 * k = n → Tendsto L (𝓝[>] 0) (𝓝 c) ∧
      IsLUB (L '' Ioi 0) c ∧ (∀ s > 0, L s < c)) ∧
    (n < 2 * k → Tendsto L (𝓝[>] 0) atTop) := by
  dsimp only
  refine ⟨fun he ↦ ?_, Cauchy.majority_collapse x⟩
  have hl := Cauchy.half_collapse x he
  have ha := (Cauchy.heldLocation_noMLE hn x μ he.ge).1
  have hub (s : ℝ) (hs : 0 < s) : Cauchy.logLik x μ s ≤ Cauchy.collapseValue x μ := by
    apply ge_of_tendsto hl
    filter_upwards [self_mem_nhdsWithin,
      (nhdsWithin_le_nhds : 𝓝[>] (0 : ℝ) ≤ 𝓝 0) (Iio_mem_nhds hs)] with u hu hus
    exact ha.antitoneOn hu hs hus.le
  refine ⟨hl, ⟨?_, ?_⟩, fun s hs ↦
    (ha (half_pos hs) hs (half_lt_self hs)).trans_le (hub (s / 2) (half_pos hs))⟩
  · rintro _ ⟨s, hs, rfl⟩
    exact hub s hs
  · intro M hM
    apply le_of_tendsto hl
    filter_upwards [self_mem_nhdsWithin] with s hs
    exact hM ⟨s, hs, rfl⟩

/-- Atlas dblpareto, right_rate+scale, failure: a zero left deviation gives the
finite, strictly unattained Pareto height as the left rate diverges. -/
theorem double_pareto_failure {R b : ℝ} (hb : 0 < b) :
    let f := fun a ↦ DoublePareto.objective 0 R a b
    Tendsto f atTop (𝓝 (log b - b * R)) ∧
      IsLUB (f '' Ioi 0) (log b - b * R) ∧ ∀ a > 0, f a < log b - b * R :=
  HeldSweepDoublePareto.held_right_rate_zero_deviation hb

open Endpoint Endpoint.ParetoPower in
/-- Atlas power, beta, uniqueness: the exact maximizing set is the singleton
given by the sample maximum and the held positive shape. -/
theorem power_held_shape (hn : 0 < n) (x : Fin n → ℝ) (hx : ∀ i, 0 < x i)
    {β : ℝ} (hβ : 0 < β) :
    {p ∈ Endpoint.ParetoPower.domain none (some β) |
      IsMaxOn (Endpoint.ParetoPower.likelihood .power x)
        (Endpoint.ParetoPower.domain none (some β)) p} = {(Endpoint.sampleMax hn x, β)} := by
  let : Nonempty (Fin n) := ⟨⟨0, hn⟩⟩
  have hmax (i : Fin n) : x i ≤ sampleMax hn x :=
    Finset.le_max' _ _ (Finset.mem_image.mpr ⟨i, Finset.mem_univ _, rfl⟩)
  have hp := (mle .power hn (x := x) (endpoint := none) (shape := some β)
    ((hx ⟨0, hn⟩).trans_le (hmax ⟨0, hn⟩))
    (fun i ↦ ⟨hx i, neg_le_neg (hmax i)⟩) hβ)
  obtain ⟨w, _, hu⟩ := hp.2
  ext q
  constructor
  · intro hq
    exact (hu q hq).trans (hu _ hp.1).symm
  · intro hq
    rw [mem_singleton_iff] at hq
    subst q
    exact hp.1

/-- Atlas laplace, mu, criterion: a held location admits a scale winner
exactly when at least one residual is nonzero. -/
theorem laplace_held_location (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) :
    (∃ b ∈ Ioi (0 : ℝ), IsMaxOn (Laplace.logLik x μ) (Ioi 0) b) ↔
      ∃ i, x i ≠ μ := by
  constructor
  · rintro ⟨b, _, hb⟩
    by_contra h
    have hz := (Laplace.meanAbsDev_zero_iff hn x μ).mpr
      (fun i ↦ not_ne_iff.mp fun hi ↦ h ⟨i, hi⟩)
    obtain ⟨s, hs, hlt⟩ := Laplace.heldLocation_unbounded hn hz (Laplace.logLik x μ b)
    exact hlt.not_ge (hb hs)
  · intro h
    have hp : 0 < Laplace.meanAbsDev x μ := by
      apply lt_of_le_of_ne
      · exact div_nonneg (Finset.sum_nonneg fun _ _ ↦ abs_nonneg _) (Nat.cast_nonneg _)
      · intro hz
        obtain ⟨i, hi⟩ := h
        exact hi ((Laplace.meanAbsDev_zero_iff hn x μ).mp hz.symm i)
    have hw : Laplace.meanAbsDev x μ ∈ {b ∈ Ioi (0 : ℝ) |
        IsMaxOn (Laplace.logLik x μ) (Ioi 0) b} := by
      rw [Laplace.heldLocation hn hp]
      exact mem_singleton _
    exact ⟨_, hw.1, hw.2⟩

/-- Atlas laplace, all free, uniqueness: all medians pair with one positive
scale, and the maximizing set is a singleton precisely for a degenerate median interval. -/
theorem laplace_joint (hn : 0 < n) (x : Fin n → ℝ) :
    let d := Laplace.meanAbsDev x (Laplace.lowerMedian x hn)
    ((∃ i j, x i ≠ x j) →
      0 < d ∧ Laplace.jointMaximizers x = Laplace.medianSet x hn ×ˢ {d} ∧
      ((∃! p, p ∈ Laplace.jointMaximizers x) ↔
        Laplace.lowerMedian x hn = Laplace.upperMedian x hn)) ∧
    ((¬ ∃ i j, x i ≠ x j) → Laplace.jointMaximizers x = ∅) := by
  dsimp only
  constructor
  · intro hx
    have hd : 0 < Laplace.meanAbsDev x (Laplace.lowerMedian x hn) := by
      apply lt_of_le_of_ne
      · exact div_nonneg (Finset.sum_nonneg fun _ _ ↦ abs_nonneg _) (Nat.cast_nonneg _)
      · intro h
        have h0 := (Laplace.meanAbsDev_zero_iff hn x _).mp h.symm
        obtain ⟨i, j, hij⟩ := hx
        exact hij ((h0 i).trans (h0 j).symm)
    exact ⟨hd, Laplace.joint hn hd, Laplace.joint_unique_iff hn hd⟩
  · intro hx
    have hc : ∃ c : ℝ, ∀ i, x i = c :=
      ⟨x ⟨0, hn⟩, fun i ↦ not_ne_iff.mp fun hi ↦ hx ⟨i, ⟨0, hn⟩, hi⟩⟩
    exact not_nonempty_iff_eq_empty.mp
      (fun hw ↦ (Laplace.joint_exists_iff hn x).mp hw hc)

end UnivariateML.J3Endpoints

end
