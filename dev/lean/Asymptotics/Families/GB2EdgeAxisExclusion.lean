module

public import Asymptotics.Families.GB2EdgeAxisFit
public import Asymptotics.Families.GB2EdgeAxisStrict
public import Asymptotics.Families.GB2EdgeAxisCompare
public import Asymptotics.Families.GB2EdgeGammaSign

set_option linter.style.header false

/-! # When can an interior GB2 fit converge to an open axis?

A double Pareto winner excludes interior sequences. At an inverse
transformed gamma winner such a sequence forces an exactly zero inward
derivative, by opposite likelihood comparisons in the sample and limit.

## Deviations

These are pathwise implications. Excluding a stationary gamma winner
almost surely is a separate problem.
-/

@[expose] public section
open Filter Topology
namespace Asymptotics.GB2Edge
noncomputable section

variable {E : Path} {q : Trial} {D U K : ℝ}

theorem exclude_kink (h : Arrival E) (hu : q.u = 0) (hq : Wins (limit E) (some q))
    (s : InteriorSequence E 0 q.w D) : False := by
  obtain ⟨j,_,hl,hh⟩ := kink_strict h hu hq
  obtain ⟨i,hi⟩ := (join_eventually s.size s.large s.left s.right s.tu s.tk hl hh).exists
  let y := scaledDepth E (s.N i) (s.ρ i)
  have hb := hi y (scaledDepth_mono h _ (s.pos i)) ((s.p i).w * (s.p i).b)
  have hw := s.win i (some (joinTrial (y j) (s.right i)))
  rw [sample_join E (s.large i), sample_axis E (s.large i)] at hw
  exact hb.not_ge hw

private def gammaTrial (d : ℝ) {u : ℝ} (hu : 0 < u) : Trial :=
  ⟨u,1,0,d/u,hu,zero_le_one,le_rfl,add_zero _⟩

private theorem sample_gamma (E : Path) {n : ℕ} (hn : 0 < n) (ρ d : ℝ) {u : ℝ} (hu : 0 < u) :
    sample E n ρ (some (gammaTrial d hu)) = axisScore (scaledDepth E n ρ) n (1/n) d u 0 := by
  rw [sample_axis E hn]
  simp [gammaTrial,mul_div_cancel₀ _ hu.ne']

theorem InteriorSequence.inward_nonneg (s : InteriorSequence E U 0 D)
    (h : Arrival E) (hU : 0 < U) : 0 ≤ inward E U D := by
  have ht := gamma_secant h s.size s.large s.left s.right hU s.rate s.tu s.tk s.td
  apply ge_of_tendsto ht
  filter_upwards with i
  apply div_nonneg _ (s.right i).le
  have hw := s.win i (some (gammaTrial ((s.p i).w * (s.p i).b) (s.left i)))
  rw [sample_gamma E (s.large i), sample_axis E (s.large i)] at hw
  exact sub_nonneg.mpr hw

theorem stationary_of_interior (h : Arrival E) (hk : q.k = 0)
    (hq : Wins (limit E) (some q)) (s : InteriorSequence E q.w 0 (q.w * q.b)) :
    inward E q.w (q.w * q.b) = 0 :=
  le_antisymm (inward_nonpos h hk hq) (s.inward_nonneg h q.pos)

end
end Asymptotics.GB2Edge
end
