module

public import Asymptotics.Families.GB2EdgeGrid
public import Asymptotics.Families.GB2EdgeHardMass
import all Asymptotics.Families.GB2EdgePopulation
import all Asymptotics.Families.GB2EdgeCompress

set_option linter.style.header false

/-! # Realizing the GB2 grid by changing finitely many spacings

On a typical path the centered arrivals are within ten percent of the
rank eventually. Replace a sufficiently long prefix by spacings in
open intervals around a prescribed pattern. The tail still has its
original increments. By independent refresh this construction can be
made inside any event of probability one.

## Deviations

The prefix length may depend on the path. We need existence only,
without a measurable choice of the modified path.
-/

@[expose] public section
open Filter Topology MeasureTheory ProbabilityTheory Set
namespace Asymptotics.GB2Edge
noncomputable section

private theorem prefix_fill {P : Path → Prop} (h : ∀ᵐ x ∂stdExpSpace, P x)
    (a b : Path) (ha : ∀ j, 0 < a j) (hab : ∀ j, a j < b j) (N : ℕ) :
    ∀ᵐ x ∂stdExpSpace, ∃ y : Path, P y ∧ (∀ j < N, y (j+1) ∈ Ioo (a j) (b j)) ∧
      (∀ j, N ≤ j → y (j+1) = x (j+1)) := by
  induction N generalizing P with
  | zero =>
    filter_upwards [h] with x hx
    exact ⟨x,hx,by simp,fun _ _ ↦ rfl⟩
  | succ n ih =>
    filter_upwards [ih (refresh h (n+1))] with x hx
    obtain ⟨y,hy,hs,he⟩ := hx
    have ht : ∃ t ∈ Ioo (a n) (b n), P (Function.update y (n+1) t) := by
      by_contra! hn
      exact (window_pos (ha n) (hab n)).ne' (measure_eq_zero_iff_ae_notMem.mpr
        (hy.mono fun t hp hm ↦ hn t hm hp))
    obtain ⟨t,ht,hp⟩ := ht
    refine ⟨Function.update y (n+1) t,hp,?_,?_⟩
    · intro i hi
      rcases (Nat.lt_succ_iff.mp hi).eq_or_lt with rfl|hlt
      · simpa using ht
      rw [Function.update_of_ne (by omega : i+1 ≠ n+1)]
      exact hs i hlt
    · intro i hi
      rw [Function.update_of_ne (by omega : i+1 ≠ n+1)]
      exact he i (by omega)

private def target (i : ℕ) : ℝ :=
  if i = 0 then 0 else gapSize + min (2*(i:ℝ)) (20000000 + i)

private theorem step_ge (i : ℕ) : 1 ≤ target (i+1) - target i := by
  cases i with
  | zero => norm_num [target,gapSize]
  | succ i =>
    simp only [target,Nat.succ_ne_zero,ite_false,min_def]
    push_cast
    split_ifs <;> linarith

private theorem follow_target {P : Path → Prop} (h : ∀ᵐ x ∂stdExpSpace, P x) (N : ℕ) :
    ∀ᵐ x ∂stdExpSpace, ∃ y : Path, P y ∧
      (∀ i ≤ N, marks y i - marks y 0 ∈ Icc (target i - 1) (target i)) ∧
      (∀ i, N ≤ i → marks y i - marks y N = marks x i - marks x N) := by
  let ε := 1 / ((N:ℝ)+2)
  have hε : 0 < ε := by unfold ε; positivity
  have he : ε < 1 := (div_lt_one (by positivity)).mpr (by linarith)
  let b (j : ℕ) := target (j+1) - target j
  have ha (j : ℕ) : 0 < b j - ε := sub_pos.mpr (he.trans_le (step_ge j))
  filter_upwards [prefix_fill h (fun j ↦ b j - ε) b ha
    (fun j ↦ sub_lt_self _ hε) N] with x hx
  obtain ⟨y,hy,hs,ht⟩ := hx
  refine ⟨y,hy,?_,?_⟩
  · intro i hi
    have htarg : ∑ j ∈ Finset.range i, b j = target i := by
      unfold b
      rw [Finset.sum_range_sub,show target 0 = 0 by simp [target],sub_zero]
    rw [centered_mark]
    constructor
    · have he' : (i:ℝ)*ε ≤ 1 := by
        rw [show (i:ℝ)*ε = i / ((N:ℝ)+2) by unfold ε; ring]
        exact (div_le_one (by positivity)).mpr (by linarith [show (i:ℝ) ≤ N by exact_mod_cast hi])
      have hl := Finset.sum_le_sum (s := Finset.range i)
        (fun j hj ↦ (hs j ((Finset.mem_range.mp hj).trans_le hi)).1.le)
      rw [Finset.sum_sub_distrib,htarg,Finset.sum_const,Finset.card_range,nsmul_eq_mul] at hl
      linarith
    · rw [← htarg]
      exact Finset.sum_le_sum (fun j hj ↦ (hs j ((Finset.mem_range.mp hj).trans_le hi)).2.le)
  · intro i hi
    have heq : ∑ j ∈ Finset.Ico N i, y (j+1) = ∑ j ∈ Finset.Ico N i, x (j+1) :=
      Finset.sum_congr rfl (fun j hj ↦ ht j (Finset.mem_Ico.mp hj).1)
    have ht' (z : Path) : marks z i - marks z N = ∑ j ∈ Finset.Ico N i, z (j+1) := by
      rw [← sub_sub_sub_cancel_right (marks z i) (marks z N) (marks z 0),
        centered_mark,centered_mark,← Finset.sum_range_add_sum_Ico _ hi,add_sub_cancel_left]
    rw [ht',ht',heq]

private theorem tail_control {x : Path} (hx : Arrival (marks x)) :
    ∃ N : ℕ, 40000000 ≤ (N:ℝ) ∧ ∀ i ≥ N,
      9/10*(i:ℝ) ≤ marks x i ∧ marks x i ≤ 11/10*(i:ℝ) := by
  have ht : ∀ᶠ i : ℕ in atTop, 9/10*(i:ℝ) ≤ marks x i ∧ marks x i ≤ 11/10*(i:ℝ) := by
    filter_upwards [eventually_gt_atTop 0,hx.growth.eventually
      (Ioo_mem_nhds (show (9:ℝ)/10 < 1 by norm_num) (show (1:ℝ) < 11/10 by norm_num))]
      with i hi hr
    have hp : 0 < (i:ℝ) := by exact_mod_cast hi
    exact ⟨((lt_div_iff₀ hp).mp hr.1).le,((div_lt_iff₀ hp).mp hr.2).le⟩
  obtain ⟨N,hN⟩ := eventually_atTop.1 ht
  exact ⟨max N 40000000,by exact_mod_cast le_max_right N 40000000,
    fun i hi ↦ hN i ((le_max_left _ _).trans hi)⟩

/-- A grid path can be found inside every full-measure event. -/
theorem realize_grid {P : Path → Prop} (h : ∀ᵐ x ∂stdExpSpace, P x) :
    ∃ y, P y ∧ Grid (marks y) := by
  obtain ⟨x,hx,hf⟩ := (arrival_ae.and (ae_all_iff.mpr (follow_target h))).exists
  obtain ⟨N,hN,ht⟩ := tail_control hx
  obtain ⟨y,hy,hs,he⟩ := hf N
  have hb (i : ℕ) (hi : N ≤ i) :
      gapSize + 20000000 + 4/5*i - 1 ≤ marks y i - marks y 0 ∧
      marks y i - marks y 0 ≤ gapSize + 20000000 + 6/5*i := by
    have hp := hs N le_rfl
    have hn : N ≠ 0 := by intro hn; rw [hn,Nat.cast_zero] at hN; linarith
    rw [target,ite_eq_right hn,min_eq_right (by linarith)] at hp
    have hi' : (N:ℝ) ≤ i := by exact_mod_cast hi
    constructor <;> linarith only [hp.1,hp.2,he i hi,hi',(ht i hi).1,(ht i hi).2,
      (ht N le_rfl).1,(ht N le_rfl).2]
  have hu (i : ℕ) : marks y i - marks y 0 ≤ gapSize + 2*i ∧
      marks y i - marks y 0 ≤ gapSize + 20000000 + 5/4*i := by
    have hi' : 0 ≤ (i:ℝ) := Nat.cast_nonneg _
    rcases le_total i N with hi|hi
    · have hp := (hs i hi).2
      unfold target at hp
      split at hp
      · unfold gapSize at *
        constructor <;> linarith
      rw [← sub_le_iff_le_add',le_min_iff] at hp
      constructor <;> linarith [hp.1,hp.2]
    · have hn : (N:ℝ) ≤ i := by exact_mod_cast hi
      constructor <;> linarith [(hb i hi).2]
  refine ⟨y,hy,fun i ↦ (hu i).1,fun i ↦ (hu i).2,?_⟩
  intro i
  have hi' : 0 ≤ (i:ℝ) := Nat.cast_nonneg _
  rcases le_total (i+1) N with hi|hi
  · have hp := (hs _ hi).1
    rw [target,ite_eq_right (Nat.succ_ne_zero i),min_def] at hp
    push_cast at hp
    split at hp
    · left; linarith
    · right; linarith
  · right
    have hp := (hb _ hi).1
    push_cast at hp
    linarith

end
end Asymptotics.GB2Edge
end
