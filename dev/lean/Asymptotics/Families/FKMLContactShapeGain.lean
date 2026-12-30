module

public import Asymptotics.Families.FKMLShapeGain
public import Asymptotics.Families.FKMLContactShapePair
public import Asymptotics.Families.FKMLContactRegularCompare
public import Asymptotics.Families.FKMLCanonical
public import Asymptotics.Families.FKMLUniqueSample
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Contact contrasts with location and scale held

Completion in gap units identifies the contact shape exactly, after
which the physical maximizer also solves the opposite-shape problem.
The two choices eventually agree on the same observations.

## Deviations
One shape is one, the other is strictly below one. The equality of
the two choices needs no regularity of the opposite shape. Its scalar
Gaussian gain law additionally requires that shape to be below one half.
Both physical coefficients are held at truth.
-/

@[expose] public section
noncomputable section
open Set Filter MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.FKMLUnits Asymptotics.FKMLMixed
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {q : Chart} {Q T : ℕ → Ω → Chart}

theorem physical_pin (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 = 1) (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) 1)
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : MultiFit s hq d bothShapes Q) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, (orient d (Q n w)).2.1 = 1 := by
  rcases q with ⟨⟨m, σ⟩, l, r⟩
  cases d
  · change l = 1 at ht
    subst l
    obtain ⟨M, _, hM, he⟩ := contact_left s hm hf
    filter_upwards [reduce_both_shapes s (r := r) ⟨hr.1, hr.2.le⟩ hM, he] with w hw hi
    filter_upwards [eventually_ge_atTop 3, hi] with n hn he'
    have h : (M n w).2.1 = 1 := (hw n hn).1.2.2.2.1 rfl
    rw [he'] at h
    exact h
  change r = 1 at ht
  subst r
  obtain ⟨M, _, hM, he⟩ := contact_right s hm hf
  filter_upwards [right_reduce_both_shapes s (r := l) ⟨hr.1, hr.2.le⟩ hM, he] with w hw hi
  filter_upwards [eventually_ge_atTop 3, hi] with n hn he'
  have h : (M n w).2.2 = 1 := (hw n hn).1.2.2.2.1 rfl
  rw [he'] at h
  exact h

private theorem reduced (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 = 1) (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) 1)
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : MultiFit s hq d bothShapes Q) :
    MultiFit s hq d oppositeOnly Q := by
  filter_upwards [hf, physical_pin s d hq ht hr hm hf] with w hw hi
  filter_upwards [hw, hi] with n hn hj
  obtain ⟨hl, hs, _, _⟩ := multiHolds_iff.mp hn.1.2
  refine ⟨⟨hn.1.1, multiHolds_iff.mpr ⟨hl, hs, fun _ ↦ hj.trans ht.symm, by simp [oppositeOnly]⟩⟩,
    ?_⟩
  intro y hy
  obtain ⟨hl', hs', _, _⟩ := multiHolds_iff.mp hy.2
  exact hn.2 ⟨hy.1, multiHolds_iff.mpr ⟨hl', hs', by simp [bothShapes], by simp [bothShapes]⟩⟩

omit [IsProbabilityMeasure P] in
private theorem held_opposite (d : Bool) (hq : q ∈ domain) (h : MultiFit s hq d oppositeOnly Q) :
    HeldFit s hq q.1.1 (some q.1.2) (if d then none else some q.2.1)
      (if d then some q.2.2 else none) Q := by
  have he : multiRegion d oppositeOnly q = FKMLGlobal.holds (some q.1.1) (some q.1.2)
      (if d then none else some q.2.1) (if d then some q.2.2 else none) := by
    ext p
    cases d <;> simp [multiRegion, multiHolds_iff, oppositeOnly, orient,
      FKMLGlobal.holds, FKMLGlobal.allowed, Prod.ext_iff, and_assoc]
  unfold MultiFit at h
  rwa [he] at h

theorem same_shape_fit (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 = 1) (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) 1)
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : MultiFit s hq d bothShapes Q)
    (hg : MultiFit s hq d oppositeOnly T) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, Q n w = T n w := by
  have hk : q ∈ FKMLGlobal.holds (some q.1.1) (some q.1.2)
      (if d then none else some q.2.1) (if d then some q.2.2 else none) := by
    cases d <;> simp [FKMLGlobal.holds, FKMLGlobal.allowed]
  have hu := FKMLUnique.eventual_unique hq (observed s hq) hk (by simp)
  filter_upwards [hu, held_opposite s d hq (reduced s d hq ht hr hm hf), held_opposite s d hq hg]
    with w hw hx hy
  filter_upwards [hw, hx, hy] with n hn h₁ h₂ using hn.unique h₁ h₂

theorem zero_contrast (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 = 1) (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) 1)
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : MultiFit s hq d bothShapes Q)
    (hg : MultiFit s hq d oppositeOnly T) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, 2 * (sampleGain s q Q n w - sampleGain s q T n w) = 0 := by
  filter_upwards [same_shape_fit s d hq ht hr hm hf hg] with w hw
  filter_upwards [hw] with n hn
  simp [sampleGain, hn]

theorem both_gain (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 = 1) (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : MultiFit s hq d bothShapes Q) :
    let r := (orient d q).2.2
    let J := SingleShape.variance 1 r
    TendstoInDistribution (sampleGain s q Q) atTop (SingleShape.gain J r) (fun _ ↦ P)
      (gaussianReal 0 J.toNNReal) := by
  have h := held_opposite s d hq (reduced s d hq ht
    ⟨hr.1, hr.2.trans (by norm_num : (1 : ℝ) / 2 < 1)⟩ hm hf)
  have hl := SingleShape.gain_law s d hq hr
    (a := if d then none else some q.2.1) (b := if d then some q.2.2 else none)
    (by cases d <;> simp [FKMLMixed.side, orient]) (by cases d <;> simp [FKMLMixed.side]) h hm
  dsimp only at hl
  rw [ht] at hl
  exact hl

end Asymptotics.FKMLContact
