module

public import Asymptotics.Families.TukeyAliasPhysical
public import Asymptotics.Families.TukeyAliasSpatial
public import Asymptotics.Families.TukeyAliasProfile
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Best uniform interval and changes of coordinates for Tukey profiles

## Deviations

All distances are divided by the true halfwidth. The admissible centers
are either unrestricted or fixed at zero. The interval is defined by
containment in every admissible enclosing interval.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular.Alias
open Threshold TukeyUniformShapeScore

variable {n : ℕ} {w : ℕ → ℝ} {F : Prop} {m r c h d : ℝ}

def encloses (w : ℕ → ℝ) (n : ℕ) (m r : ℝ) := ∀ i < n, |w i - m| ≤ r

structure Hull (F : Prop) (w : ℕ → ℝ) (n : ℕ) (c h : ℝ) : Prop where
  center : ¬ F → c = 0
  cover : encloses w n c h
  least : ∀ m r, (¬ F → m = 0) → encloses w n m r → h + |m-c| ≤ r

theorem hull_exists (F : Prop) (w : ℕ → ℝ) (hn : 0 < n) :
    ∃ c h, Hull F w n c h := by
  have hn' : (Finset.range n).Nonempty := ⟨0, Finset.mem_range.mpr hn⟩
  by_cases hf : F
  · obtain ⟨i, hi, hl⟩ := Finset.exists_min_image _ w hn'
    obtain ⟨j, hj, hr⟩ := Finset.exists_max_image _ w hn'
    refine ⟨(w i+w j)/2, (w j-w i)/2, fun hh ↦ (hh hf).elim, ?_, ?_⟩
    · intro k hk
      have hk' := Finset.mem_range.mpr hk
      exact abs_le.mpr ⟨by linarith [hl k hk'], by linarith [hr k hk']⟩
    · intro m r _ he
      rw [← le_sub_iff_add_le', abs_le]
      constructor <;> linarith [(abs_le.mp (he i (Finset.mem_range.mp hi))).1,
        (abs_le.mp (he j (Finset.mem_range.mp hj))).2]
  obtain ⟨i, hi, hm⟩ := Finset.exists_max_image _ (fun i ↦ |w i|) hn'
  refine ⟨0, |w i|, fun _ ↦ rfl, ?_, ?_⟩
  · intro j hj
    simpa using hm j (Finset.mem_range.mpr hj)
  · intro m r he h
    simpa [he hf] using h i (Finset.mem_range.mp hi)

theorem Hull.radius {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (U : IIDSample P (uniformLaw 0 1)) {ω : Ω} (hn : 0 < n)
    (hw : ∀ i, w i = 2 * U.obs i ω - 1) (H : Hull F w n c h)
    (hl : 2 * sampleMin U n ω ≤ d) (hr : 2 * (1 - sampleMax U n ω) ≤ d) :
    1 - d ≤ h := by
  have l : (1+c-h)/2 ≤ sampleMin U n ω := by
    by_contra! hh
    obtain ⟨x, hx', hx⟩ := exists_between hh
    apply hx'.not_ge
    apply le_of_lt
    apply (lt_sampleMin_iff U hn ω x).mpr
    intro i hi
    linarith [hw i, (abs_le.mp (H.cover i hi)).1]
  have u : sampleMax U n ω ≤ (1+c+h)/2 := by
    by_contra! hh
    obtain ⟨x, hx, hx'⟩ := exists_between hh
    apply hx'.not_ge
    apply le_of_lt
    apply (sampleMax_lt_iff U hn ω x).mpr
    intro i hi
    linarith [hw i, (abs_le.mp (H.cover i hi)).2]
  linarith

def moved (m r x : ℝ) := 1 + (x-m)/r

theorem moved_mem {x : ℝ} (hx : |x - m| < r) : moved m r x ∈ Ioo (0:ℝ) 2 := by
  have hr := lt_of_le_of_lt (abs_nonneg _) hx
  rw [moved, mem_Ioo, ← sub_lt_iff_lt_add', ← lt_sub_iff_add_lt',
    lt_div_iff₀ hr, div_lt_iff₀ hr]
  constructor <;> linarith [(abs_lt.mp hx).1, (abs_lt.mp hx).2]

theorem moved_bound {x t : ℝ} (hx : |x| ≤ 1) (hr : 1 / 2 ≤ r)
    (hm : |m| ≤ t) (ht : |1 - r| ≤ t) : |moved m r x - (1+x)| ≤ 4*t := by
  have hpos : 0 < r := by linarith
  rw [show moved m r x - (1+x) = ((1-r)*x-m)/r by unfold moved; field_simp; ring,
    abs_div, abs_of_pos hpos, div_le_iff₀ hpos]
  have ht' := (abs_nonneg m).trans hm
  calc
    _ ≤ |(1-r)*x| + |m| := abs_sub _ _
    _ ≤ t*1+t := by rw [abs_mul]; gcongr
    _ ≤ _ := by nlinarith

theorem moved_margin {x a : ℝ} (hx : |x - c| ≤ h) (ha : 0 < a) (hr : h + a ≤ 2) :
    a/2 ≤ edge (moved c (h+a) x) := by
  have hp : 0 < h+a := by linarith [abs_nonneg (x-c)]
  rw [edge, moved, le_min_iff, ← sub_le_iff_le_add', le_sub_comm,
    ← le_sub_iff_add_le', le_div_iff₀ hp, div_le_iff₀ hp]
  constructor <;> nlinarith [(abs_le.mp hx).1, (abs_le.mp hx).2]

theorem Hull.motion {x : ℝ} (H : Hull F w n c h) (hx : |x| ≤ 1)
    (hw : ∀ i, |w i| ≤ 1) (hd : 1 - d ≤ h)
    (hm : ¬ F → m = 0) (he : encloses w n m r) (hr : 1 / 2 ≤ r) :
    |moved m r x - (1+x)| ≤ 4*(r-h+d) := by
  have ht := H.least 0 1 (fun _ ↦ rfl) (fun i _ ↦ by simpa using hw i)
  rw [zero_sub, abs_neg] at ht
  have hu := H.least m r hm he
  apply moved_bound hx hr
  · linarith [abs_sub_le m c 0, show |m| ≤ |m-c| + |c| by simpa using abs_sub_le m c 0]
  · exact abs_le.mpr ⟨by linarith [abs_nonneg c, abs_nonneg (m-c)],
      by linarith [abs_nonneg (m-c)]⟩

end Asymptotics.TukeyLambdaRegular.Alias
end
end
