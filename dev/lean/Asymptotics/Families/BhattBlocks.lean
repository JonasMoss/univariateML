module

public import Asymptotics.Families.BhattExperiment

set_option linter.style.header false

/-! # Prefixes on the two sides of a uniform Bhattacharjee sample

A fixed fraction of the sample can be retained on each side. The depths
relative to the hard anchors admit a common affine upper bound. Summing
a nonnegative loss over these disjoint prefixes gives a lower bound on
the loss of the whole sample.

## Deviations

The retained fraction 1/256 is chosen to stay within the range of the
early depth comparison. The bounds are pathwise and the intercept can
depend on the path.
-/

@[expose] public section
open Filter Topology Finset

namespace Asymptotics.BhattBlocks
open BhattRace (Path)
open BhattDepth (depth depth_pos)
open BhattSigns (good idx idx_sign idx_strictMono idx_bound first_le)
open BhattExperiment (Good start anchor)

noncomputable def y (held : Bool) (w : Path) (n : ℕ) (b : Bool) (i : ℕ) :=
  depth n (idx w.1 b i) w.2 - start held w n b

theorem upper {w : Path} (hw : Good w) (held : Bool) :
    ∃ A : ℝ, 0 ≤ A ∧ ∀ᶠ n in atTop, ∀ b i, i < n / 256 →
      idx w.1 b i < n ∧ y held w n b i ≤ A + 6 / 5 * i := by
  obtain ⟨B,hB,hidx⟩ := idx_bound hw.1
  obtain ⟨C,hC,hdepth⟩ := BhattDepth.upper hw.2
  refine ⟨C + 4 / 7 * B, by positivity, ?_⟩
  filter_upwards [tendsto_natCast_atTop_atTop.eventually
    (eventually_ge_atTop (256 * B))] with n hn
  intro b i hi
  have hi' : 256 * ((i : ℝ) + 1) ≤ n := by
    exact_mod_cast (show 256 * (i + 1) ≤ n by omega)
  have hj : idx w.1 b i < n / 64 := by
    have h : 64 * ((idx w.1 b i : ℝ) + 1) ≤ n := by
      linarith only [hidx b i, hn, hi', Nat.cast_nonneg (α := ℝ) i]
    have h' : 64 * (idx w.1 b i + 1) ≤ n := by exact_mod_cast h
    omega
  have hjn : idx w.1 b i < n := by omega
  have ha : anchor held w.1 b < n := by
    unfold anchor
    split
    · omega
    exact (first_le (idx_sign hw.1 b i)).trans_lt hjn
  refine ⟨hjn, ?_⟩
  unfold y start
  linarith only [hidx b i, hdepth n _ hj, depth_pos hw.2 ha]

theorem prefix_le {s : ℕ → Bool} (hs : good s) {n m : ℕ} {f : ℕ → ℝ}
    (hf : ∀ i < n, 0 ≤ f i) (hi : ∀ b i, i < m → idx s b i < n) :
    (∑ i ∈ range m, f (idx s true i)) + (∑ i ∈ range m, f (idx s false i)) ≤
      ∑ i ∈ range n, f i := by
  have hm (b : Bool) : (range m).image (idx s b) ⊆ range n := by
    intro j hj
    obtain ⟨i,hi',rfl⟩ := mem_image.mp hj
    exact mem_range.mpr (hi b i (mem_range.mp hi'))
  have hd : Disjoint ((range m).image (idx s true)) ((range m).image (idx s false)) := by
    rw [disjoint_left]
    intro j hj hk
    obtain ⟨i,_,rfl⟩ := mem_image.mp hj
    obtain ⟨k,_,he⟩ := mem_image.mp hk
    have h := congrArg s he
    rw [idx_sign hs false k, idx_sign hs true i] at h
    contradiction
  rw [← sum_image (idx_strictMono hs true).injective.injOn,
    ← sum_image (idx_strictMono hs false).injective.injOn, ← sum_union hd]
  exact sum_le_sum_of_subset_of_nonneg (union_subset (hm true) (hm false))
    (fun i hi _ ↦ hf i (mem_range.mp hi))

end Asymptotics.BhattBlocks
end
