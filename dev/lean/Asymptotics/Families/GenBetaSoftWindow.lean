module

public import Asymptotics.Families.GenBetaSoftProfile

set_option linter.style.header false

/-! # Uniform comparison in the generalized beta width coordinate

Translation of the observations does not affect the left gamma profile.
The generalized beta error, divided by width, vanishes uniformly for
large powers when the original observations have a fixed positive lower
bound. This remains useful for arbitrarily small positive widths.

## Deviations

This is a deterministic comparison for the finite branch. The ordinary
rate is bounded above in the bounded-window corollary.
-/

@[expose] public section
open Real Filter Topology Set
namespace Asymptotics.GenBetaSoft
open LeftGammaRace (profiled contact rawMarks localCriterion)
open Twopiece4GedProfilePath (first first_eq first_le first_witness normalizedSum)
noncomputable section

variable {n : ℕ} {a p q c r d : ℝ} {x : Fin n → ℝ}


theorem profiled_shift (hn : 0 < n) (hr : 0 < r) (x : Fin n → ℝ) (c : ℝ) (v : ℝ × ℝ) :
    profiled hn r (fun i ↦ c + x i) v = profiled hn r x v := by
  obtain ⟨i, hi⟩ := first_witness hn (rawMarks r x)
  have hs (j : Fin n) :
      rawMarks r (fun k ↦ c + x k) j = n*r*c + rawMarks r x j := mul_add _ _ _
  have hf : first hn (rawMarks r (fun k ↦ c + x k)) = n*r*c + first hn (rawMarks r x) := by
    rw [hi, ← hs]
    apply first_eq
    intro j
    rw [hs, hs, ← hi]
    exact add_le_add_right (first_le hn _ _) _
  have hnorm : normalizedSum hn (rawMarks r (fun k ↦ c + x k)) v.2 =
      normalizedSum hn (rawMarks r x) v.2 := by
    unfold normalizedSum
    simp only [hf, hs, add_sub_add_left_eq_sub]
  have hsum : (∑ i, (log v.1 - v.1*(c+x i))) =
      (∑ i, (log v.1 - v.1*x i)) - n*(v.1*c) := by
    simp [mul_add, Finset.sum_sub_distrib, Finset.sum_add_distrib, nsmul_eq_mul]
    ring
  unfold profiled localCriterion
  rw [hsum, hnorm, hf]
  field_simp
  ring

theorem comparison (hn : 0 < n) (hr : 0 < r) (hc : 0 < c)
    (hx : ∀ i, 0 ≤ x i) (ha : 0 < a) (hp : 0 < p) (hp' : p ≤ 1)
    (hd : exp (-(a * c)) ≤ 1 / 2) :
    let y := fun i ↦ c + x i
    let L := profiled hn r x (p*a,n*r/a)
    let δ := 3*n*exp (-(a*c))
    L - δ ≤ sample y a p (trial y a p) ∧ ∀ q > 0, sample y a p q ≤ L + δ := by
  have h₁ (i : Fin n) := add_pos_of_pos_of_nonneg hc (hx i)
  have h₂ (i : Fin n) : exp (-(a*(c+x i))) ≤ exp (-(a*c)) :=
    exp_le_exp.mpr (neg_le_neg (mul_le_mul_of_nonneg_left (le_add_of_nonneg_right (hx i)) ha.le))
  have h := profile_bounds hn hr ha hp hp' h₁ h₂ hd
  rw [profiled_shift hn hr] at h
  refine ⟨h.1, fun q hq ↦ (h.2 q hq).trans ?_⟩
  linarith [mul_nonneg (Nat.cast_nonneg (α := ℝ) n) (exp_pos (-(a*c))).le]

theorem error_small (hr : 0 < r) (hc : 0 < c) {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ a : ℝ in atTop, exp (-(a*c)) ≤ 1/2 ∧
      ∀ n : ℕ, 3*n*exp (-(a*c)) ≤ ε*(n*r/a) := by
  have hlim : Tendsto (fun a : ℝ ↦ a*exp (-(a*c))) atTop (𝓝 0) := by
    simpa [Real.rpow_one, neg_mul, mul_comm c] using
      tendsto_rpow_mul_exp_neg_mul_atTop_nhds_zero 1 c hc
  have hd : Tendsto (fun a : ℝ ↦ exp (-(a*c))) atTop (𝓝 0) :=
    Real.tendsto_exp_neg_atTop_nhds_zero.comp (tendsto_id.atTop_mul_const hc)
  filter_upwards [eventually_gt_atTop (0:ℝ), hd.eventually (gt_mem_nhds
    (show (0 : ℝ) < 1 / 2 by norm_num)), hlim.eventually (gt_mem_nhds
    (show 0 < ε*r/3 by positivity))] with a ha hb he
  refine ⟨le_of_lt hb, fun n ↦ ?_⟩
  rw [← mul_div_assoc, le_div_iff₀ ha]
  have h : a*exp (-(a*c)) < ε*r/3 := he
  linarith [mul_le_mul_of_nonneg_left h.le (Nat.cast_nonneg (α := ℝ) n)]

theorem bounded_window (hr : 0 < r) (hc : 0 < c) {R ε : ℝ} (hR : 0 < R) (hε : 0 < ε) :
    ∀ᶠ n : ℕ in atTop, ∀ hn : 0 < n, ∀ x : Fin n → ℝ, (∀ i, 0 ≤ x i) →
      ∀ A ∈ Ioc (0:ℝ) R, ∀ τ ∈ Ioc (0:ℝ) R,
      let a := n*r/τ
      let p := A/a
      let y := fun i ↦ c + x i
      let L := profiled hn r x (A,τ)
      L - ε*τ ≤ sample y a p (trial y a p) ∧ ∀ q > 0, sample y a p q ≤ L + ε*τ := by
  obtain ⟨B,hB⟩ := eventually_atTop.1 (error_small hr hc hε)
  have ht : Tendsto (fun n : ℕ ↦ n*r/R) atTop atTop :=
    (tendsto_natCast_atTop_atTop.atTop_mul_const hr).atTop_div_const hR
  filter_upwards [ht.eventually (eventually_ge_atTop (max B R))] with n hn'
  intro hn x hx A hA τ hτ a p y L
  have hτ' := hτ.1
  have ha : 0 < a := by unfold a; positivity
  have hba : max B R ≤ a := hn'.trans (div_le_div_of_nonneg_left (by positivity) hτ' hτ.2)
  have hp : 0 < p := div_pos hA.1 ha
  have hp' : p ≤ 1 := (div_le_one ha).mpr (hA.2.trans ((le_max_right _ _).trans hba))
  obtain ⟨hd, hδ⟩ := hB a ((le_max_left _ _).trans hba)
  have he : n*r/a = τ := by unfold a; field_simp
  have hh := comparison hn hr hc hx ha hp hp' hd
  dsimp only at hh
  rw [he, show p*a = A from div_mul_cancel₀ _ ha.ne'] at hh
  have hd' := hδ n
  rw [he] at hd'
  exact ⟨(sub_le_sub_left hd' L).trans hh.1,
    fun q hq ↦ (hh.2 q hq).trans (add_le_add_right hd' L)⟩

end
end Asymptotics.GenBetaSoft
end
