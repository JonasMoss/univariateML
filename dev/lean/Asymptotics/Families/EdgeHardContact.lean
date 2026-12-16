module

public import Asymptotics.Families.EdgeHeld

set_option linter.style.header false

/-! # Hard-width winners meet the first depth

At zero width the normalizer and crossing costs are constant on the
admissible interval. Increasing the join on this interval shortens every
residual strictly, so the unique maximizing join is the first depth.

## Deviations

The comparison holds at fixed broad scale and shape. The first depth
is assumed to exist, which excludes the empty sample but allows ties.
-/

@[expose] public section

open Real Set
namespace Asymptotics.ThinEdge

variable {L φ : ℝ → ℝ} {c v : ℝ} {n : ℕ} {x : Fin n → ℝ} {Y : ℝ}

theorem powPhi_strict (hv : 0 < v) : StrictMonoOn (powPhi v) (Ici 0) :=
  fun _ ha _ _ hab ↦ Real.rpow_lt_rpow ha hab hv

theorem stuPhi_strict (hv : 0 < v) : StrictMonoOn (stuPhi v) (Ici 0) := by
  intro a ha b _ hab
  have ha' : 0 ≤ a := ha
  unfold stuPhi
  apply mul_lt_mul_of_pos_left _ (by positivity)
  apply Real.log_lt_log (by positivity)
  exact add_lt_add_right (div_lt_div_of_pos_right (pow_lt_pow_left₀ hab ha' two_ne_zero) hv) _

theorem hard_strict (hc : 0 < c) (hφ : StrictMonoOn φ (Ici 0))
    (hy : IsLeast (range (fun i ↦ c * n * x i)) Y) (r : ℝ) :
    StrictMonoOn (fun D ↦ heldGain L φ c x D 0 r) (Iic Y) := by
  obtain ⟨j,_⟩ := hy.1
  have hn : 0 < n := Nat.zero_lt_of_lt j.isLt
  have hnc : 0 < (n : ℝ) * c := by positivity
  intro D _ F hF hDF
  simp only [heldGain,sampleGain,div_zero,sub_lt_sub_iff_right]
  apply Finset.sum_lt_sum_of_nonempty ⟨j,Finset.mem_univ j⟩
  intro i _
  have hFi : F / (n * c) ≤ x i := by
    apply (div_le_iff₀ hnc).mpr
    exact (le_trans hF (hy.2 (mem_range_self i))).trans_eq (by ring)
  have hDi := (div_lt_div_of_pos_right hDF hnc).trans_le hFi
  rw [broadGain,broadGain,max_eq_left (sub_nonneg.mpr hFi),
    max_eq_left (sub_nonneg.mpr hDi.le)]
  apply add_lt_add_left
  apply sub_lt_sub_left
  exact hφ (div_nonneg (sub_nonneg.mpr hFi) (exp_pos _).le)
    (div_nonneg (sub_nonneg.mpr hDi.le) (exp_pos _).le)
    (div_lt_div_of_pos_right (sub_lt_sub_left (div_lt_div_of_pos_right hDF hnc) _) (exp_pos _))

theorem hard_best (hc : 0 < c) (hφ : StrictMonoOn φ (Ici 0))
    (hy : IsLeast (range (fun i ↦ c * n * x i)) Y) (D r : ℝ) :
    heldGain L φ c x (min D Y) 0 r ≤ heldGain L φ c x Y 0 r :=
  (hard_strict hc hφ hy r).monotoneOn (min_le_right _ _) le_rfl (min_le_right _ _)

theorem hard_contact (hc : 0 < c) (hφ : StrictMonoOn φ (Ici 0))
    (hy : IsLeast (range (fun i ↦ c * n * x i)) Y) {D r : ℝ}
    (hd : Admissible (fun i ↦ c * n * x i) D 0)
    (hbest : heldGain L φ c x Y 0 r ≤ heldGain L φ c x D 0 r) :
    D = Y := by
  obtain ⟨j,hj⟩ := hy.1
  have hle : D ≤ Y := (hd.2 rfl j).trans_eq hj
  exact hle.eq_or_lt.resolve_right fun hlt ↦
    (hard_strict hc hφ hy r hle le_rfl hlt).not_ge hbest

end Asymptotics.ThinEdge
