module

public import Asymptotics.Families.NIGCauchyOptimum
public import Asymptotics.Families.BhattDepth
import Mathlib.Analysis.PSeries
import Mathlib.Tactic

set_option linter.style.header false

/-! # The Cauchy optimum on the exponential race

The absolute points are twice the reciprocal of π times the rank-ordered
Poisson arrivals. Their almost sure linear bounds give the two series
conditions for a positive shape solution. Inverting the score gives
a measurable optimizing pair for any measurable signed sum.

## Deviations

This proves the limiting optimization, including positivity and
uniqueness. The signed sum is an input. Its Cauchy law and the joint
convergence of sample objectives remain separate questions.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.NIGCauchy
open BhattDepth (arrival arrival_pos)
open LeftEMGEdgeUnique (good)
open Twopiece4ExponentialRace

abbrev Input := (ℕ → ℝ) × ℝ

/-- The arrival in BhattDepth is half a unit-rate Poisson arrival. -/
noncomputable def points (x : ℕ → ℝ) (i : ℕ) := |1 / (π * arrival x i)|

theorem points_eq {x : ℕ → ℝ} (hx : x ∈ good) (i : ℕ) :
    points x i = 2 / (π * ∑ j ∈ Finset.range (i+1), x j) := by
  rw [points,abs_of_pos (by positivity [arrival_pos hx i]),arrival]
  ring

theorem sizes {x : ℕ → ℝ} (hx : x ∈ good) : Sizes (points x) := by
  have hp (i) : 0 < points x i := by unfold points; positivity [arrival_pos hx i]
  refine ⟨hp,?_,?_⟩
  · obtain ⟨C,_,_,hl⟩ := BhattDepth.lower hx
    let A := 20 / π
    have hA : 0 < A := by unfold A; positivity
    apply Summable.of_norm_bounded_eventually_nat
      ((Real.summable_one_div_nat_rpow.mpr (show (1:ℝ) < 3/2 by norm_num)).mul_left (A * √A))
    filter_upwards [tendsto_natCast_atTop_atTop.eventually (eventually_ge_atTop (20*C)),
      eventually_gt_atTop 0] with i hi hi'
    have hI : 0 < (i:ℝ) := by exact_mod_cast hi'
    have hui : points x i ≤ A / i := by
      change 20*C ≤ (i : ℝ) at hi
      have hP := arrival_pos hx i
      rw [points,abs_of_pos (by positivity)]
      unfold A
      field_simp
      linarith only [hl i, hi]
    rw [Real.norm_eq_abs,abs_of_pos (mul_pos (hp i) (sqrt_pos.mpr (hp i)))]
    calc
      _ ≤ (A / i) * √(A / i) := mul_le_mul hui (sqrt_le_sqrt hui) (sqrt_nonneg _) (by positivity)
      _ = _ := by
        rw [sqrt_div hA.le,show (3:ℝ)/2 = 1 + 1/2 by norm_num,rpow_add hI,rpow_one,
          ← sqrt_eq_rpow]
        ring
  · intro hs
    obtain ⟨A,_,hu⟩ := BhattDepth.arrival_upper hx
    apply Real.not_summable_one_div_natCast
    apply Summable.of_norm_bounded_eventually_nat (hs.mul_left (2 * π))
    filter_upwards [tendsto_natCast_atTop_atTop.eventually (eventually_ge_atTop A),
      eventually_gt_atTop 0] with i hi hi'
    change A ≤ (i:ℝ) at hi
    have hI : 0 < (i:ℝ) := by exact_mod_cast hi'
    have hP := arrival_pos hx i
    rw [Real.norm_eq_abs,abs_of_pos (by positivity),points,abs_of_pos (by positivity)]
    field_simp
    linarith only [hu i, hi, hI]

open Classical in
noncomputable def shape (held : Bool) (a : Input) : ℝ :=
  if h : a.1 ∈ good then (unique_root (sizes h) (height_pos held a.2)).exists.choose else 0

theorem shape_spec (held : Bool) {a : Input} (h : a.1 ∈ good) :
    0 < shape held a ∧ score (points a.1) (shape held a) = height held a.2 := by
  rw [shape,dite_eq_left h]
  exact (unique_root (sizes h) (height_pos held a.2)).exists.choose_spec

theorem shape_measurable (held : Bool) : Measurable (shape held) := by
  apply measurable_of_Ioi
  intro t
  rcases le_or_gt 0 t with ht | ht
  · have he : shape held ⁻¹' Ioi t =
        {a : Input | a.1 ∈ good} ∩ {a | score (points a.1) t < height held a.2} := by
      ext a
      by_cases h : a.1 ∈ good
      · obtain ⟨hp,hq⟩ := shape_spec held h
        simp only [mem_preimage, mem_Ioi, mem_inter_iff, mem_ofPred_eq,h,true_and,← hq]
        exact ((score_strict (sizes h)).lt_iff_lt ht hp.le).symm
      · simp [shape,h,ht.not_gt]
    rw [he]
    refine (LeftEMGEdgeUnique.good_measurable.preimage measurable_fst).inter
      (measurableSet_lt ?_ ?_)
    · apply Measurable.tsum (f := fun i (a : Input) ↦ points a.1 i * g (t * points a.1 i))
      intro i
      have hm : Measurable (fun a : Input ↦ points a.1 i) := by
        unfold points arrival
        fun_prop
      have hg : Continuous (fun x : ℝ ↦ g (max x 0)) :=
        g_continuous.comp_continuous (by fun_prop) (fun _ ↦ le_max_right _ _)
      apply hm.mul
      have h : (fun a : Input ↦ g (t * points a.1 i)) =
          (fun x ↦ g (max x 0)) ∘ (fun a : Input ↦ t * points a.1 i) := by
        funext a
        exact congrArg g (max_eq_left (mul_nonneg ht (abs_nonneg _))).symm
      rw [h]
      exact hg.measurable.comp (hm.const_mul t)
    · cases held <;> simp only [height,signal,Bool.false_eq_true,↓reduceIte] <;> fun_prop
  · have he : shape held ⁻¹' Ioi t = univ := by
      ext a
      simp only [mem_preimage,mem_Ioi,mem_univ,iff_true]
      by_cases h : a.1 ∈ good
      · exact ht.trans (shape_spec held h).1
      · simpa [shape,h] using ht
    rw [he]
    exact MeasurableSet.univ

noncomputable def winner (held : Bool) (a : Input) := fit held a.2 (shape held a)

theorem winner_measurable (held : Bool) : Measurable (winner held) := by
  have ht := shape_measurable held
  unfold winner fit height signal
  cases held <;> simp only [Bool.false_eq_true,↓reduceIte] <;> fun_prop

theorem ae_winner : ∀ᵐ x ∂stdExpSpace, ∀ held s,
    let p := winner held (x,s)
    0 < p.1 ∧ score (points x) p.1 = height held s ∧ |p.2| < p.1 ∧
    0 < objective (points x) s p ∧
    ∀ q, q ∈ cone held ∧ IsMaxOn (objective (points x) s) (cone held) q ↔ q = p := by
  filter_upwards [LeftEMGEdgeUnique.good_ae LeftEMGEdgeWindow.gap_upper_ae] with x hx held s
  obtain ⟨t,ht,he,hb,hv,hm⟩ := optimum (sizes hx) held s
  have h : shape held (x,s) = t := (unique_root (sizes hx) (height_pos held s)).unique
    (shape_spec held (a := (x,s)) hx) ⟨ht,he⟩
  unfold winner
  rw [h]
  exact ⟨ht,he,hb,hv,hm⟩

end Asymptotics.NIGCauchy
