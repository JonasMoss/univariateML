module

public import UnivariateML.Family.EVGEV

-- The repository license applies to this downstream module.
set_option linter.style.header false

/-! Fitted and unrestricted GEV failure. -/

@[expose] public section

namespace UnivariateML.J4GEV

open Set Filter Real
open scoped Topology

open Frechet

private theorem upper_contact {n : ℕ} (x : Fin n → ℝ) {i : Fin n}
    (hi : ∀ j, x j ≤ x i) {ξ : ℝ} (hξ : ξ < -1) :
    (∀ e > 0, (x i + e - 1, -ξ) ∈ GEV.domain x ξ) ∧
    Tendsto (fun e ↦ GEV.logLik x ξ (x i + e - 1, -ξ)) (𝓝[>] 0) atTop := by
  have hξn : ξ < 0 := by linarith
  let a := -1 / ξ
  have ha : 0 < a := div_pos_of_neg_of_neg (by norm_num) hξn
  have ha' : a < 1 := by dsimp [a]; rw [div_lt_iff_of_neg hξn]; linarith
  have harg (j : Fin n) (e : ℝ) :
      GEV.supportArg ξ (x j) (x i + e - 1, -ξ) = e + (x i - x j) := by
    unfold GEV.supportArg
    field_simp [hξn.ne]
    ring
  have hg (j : Fin n) : 0 ≤ x i - x j := sub_nonneg.mpr (hi j)
  refine ⟨?_, ?_⟩
  · intro e he
    refine ⟨neg_pos.mpr hξn, fun j ↦ ?_⟩
    rw [ite_eq_right hξ.ne, harg]
    exact add_pos_of_pos_of_nonneg he (hg j)
  let f (e : ℝ) (j : Fin n) := -log (-ξ) + (a - 1) * log (e + (x i - x j)) -
    (e + (x i - x j)) ^ a
  have hf : (fun e ↦ GEV.logLik x ξ (x i + e - 1, -ξ)) = fun e ↦ ∑ j, f e j := by
    funext e
    unfold GEV.logLik
    simp only [ite_eq_right hξn.ne, harg, f, a]
  have ht : Tendsto (fun e ↦ f e i) (𝓝[>] 0) atTop := by
    have hp : Tendsto (fun e : ℝ ↦ e ^ a) (𝓝[>] 0) (𝓝 0) := by
      simpa only [zero_rpow ha.ne'] using
        (continuousAt_rpow_const 0 a (.inr ha.le)).tendsto.mono_left nhdsWithin_le_nhds
    have hl := tendsto_log_nhdsGT_zero.const_mul_atBot_of_neg (sub_neg.mpr ha')
    have h := hl.atTop_add (tendsto_const_nhds.sub hp :
      Tendsto (fun e ↦ -log (-ξ) - e ^ a) (𝓝[>] 0) (𝓝 (-log (-ξ) - 0)))
    convert h using 1
    funext e
    simp only [f, sub_self, add_zero]
    ring
  have hm (e : ℝ) (he : 0 < e) (he' : e ≤ 1) (j : Fin n) : f 1 j ≤ f e j := by
    have he₀ := add_pos_of_pos_of_nonneg he (hg j)
    have hle : e + (x i - x j) ≤ 1 + (x i - x j) := by linarith
    have hp := rpow_le_rpow he₀.le hle ha.le
    have hl := log_le_log he₀ hle
    dsimp [f]
    linarith only [hp, mul_le_mul_of_nonpos_left hl (sub_nonpos.mpr ha'.le)]
  rw [hf]
  apply tendsto_atTop.mpr
  intro B
  let C := ∑ j ∈ Finset.univ.erase i, f 1 j
  filter_upwards [self_mem_nhdsWithin, mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds zero_lt_one),
    ht.eventually (eventually_ge_atTop (B - C))] with e he he' hB
  rw [← Finset.sum_erase_add (f := f e) _ (Finset.mem_univ i)]
  have hC : C ≤ ∑ j ∈ Finset.univ.erase i, f e j :=
    Finset.sum_le_sum fun j _ ↦ hm e he he'.le j
  linarith

/-- Atlas gev / all free / failure. The fitted majority
and critical branches are joined to the fixed sub-minus-one singularity. -/
theorem all_free {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) :
    let D : Set (ℝ × (ℝ × ℝ)) := {q | q.1 ∈ Icc (-1 : ℝ) 1 ∧ q.2 ∈ GEV.domain x q.1}
    let L := fun q : ℝ × (ℝ × ℝ) ↦ GEV.logLik x q.1 q.2
    (∀ ξ < -1, ¬ BddAbove (GEV.logLik x ξ '' GEV.domain x ξ) ∧
      ∀ (i : Fin n), (∀ j, x j ≤ x i) →
        (∀ e > 0, (x i + e - 1, -ξ) ∈ GEV.domain x ξ) ∧
        Tendsto (fun e ↦ GEV.logLik x ξ (x i + e - 1, -ξ)) (𝓝[>] 0) atTop) ∧
    (∀ m : ℝ, (∀ i, m ≤ x i) → (∃ i, x i = m) →
      let k := Frechet.minimumCount (GEV.lowerGaps x m)
      let A := (n : ℝ) * (log 2 - 1) - 2 * ∑ i, log (x i - m)
      (n < 2 * k →
        Tendsto (fun e ↦ GEV.logLik x 1 (GEV.collapsePath x m 1 e)) (𝓝[>] 0) atTop ∧
        ¬ BddAbove (L '' D) ∧ ¬ ∃ q ∈ D, IsMaxOn L D q) ∧
      (n = 2 * k →
        Tendsto (fun e ↦ GEV.logLik x 1 (GEV.collapsePath x m 1 e)) (𝓝[>] 0) (𝓝 A) ∧
        IsLUB (L '' D) A ∧
        ((∃ q ∈ D, IsMaxOn L D q) ↔ ∃ d > 0, ∀ j, m < x j → x j - m = d))) := by
  intro D L
  refine ⟨?_, (EVGEV.all_free_failure hn x).2⟩
  intro ξ hξ
  obtain ⟨i, _, hi⟩ := Finset.exists_max_image Finset.univ x
    ⟨⟨0, hn⟩, Finset.mem_univ _⟩
  exact ⟨GEV.negative_unbounded hξ (fun j ↦ hi j (Finset.mem_univ _)) ⟨i, rfl⟩,
    fun j hj ↦ upper_contact x hj hξ⟩

end UnivariateML.J4GEV
end
