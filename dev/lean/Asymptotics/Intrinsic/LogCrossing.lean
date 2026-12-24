module

public import Asymptotics.Intrinsic.Crossing
public import Mathlib.Analysis.Calculus.LocalExtr.Rolle

set_option linter.style.header false

/-!
# Crossing certificates for two-statistic log densities

## Deviations

The family lemmas verify only the comparison and VC assumptions. They
use actual functions on the line, with a common version off the support.
No restrictions on the normalizing constants are needed.
-/

@[expose] public section
open Finset Real
namespace Asymptotics.Intrinsic

variable {ι : Type*}

/-- Three distinct zeros would give two distinct stationary points. -/
theorem two_zeros {U : Set ℝ} (hu : Set.OrdConnected U)
    {f f' : ℝ → ℝ} (hf : ∀ x ∈ U, HasDerivAt f (f' x) x)
    (hn : ∀ x ∈ U, ∀ y ∈ U, x < y → f' x = 0 → f' y = 0 → False) :
    ∃ Z : Finset ℝ, Z.card ≤ 2 ∧ ∀ x ∈ U, f x = 0 → x ∈ Z := by
  have hc : ContinuousOn f U := fun x hx ↦ (hf x hx).continuousAt.continuousWithinAt
  let root := fun x ↦ x ∈ U ∧ f x = 0
  have hrolle (x y) (hx : root x) (hy : root y) (hxy : x < y) :
      ∃ u ∈ Set.Ioo x y, f' u = 0 := by
    have hs := hu.out hx.1 hy.1
    exact exists_hasDerivAt_eq_zero hxy (hc.mono hs) (hx.2.trans hy.2.symm)
      (fun u h ↦ hf u (hs (Set.Ioo_subset_Icc_self h)))
  have hthree (x y z) (hx : root x) (hy : root y) (hz : root z)
      (hxy : x < y) (hyz : y < z) : False := by
    obtain ⟨u, h1, h2⟩ := hrolle x y hx hy hxy
    obtain ⟨v, h3, h4⟩ := hrolle y z hy hz hyz
    exact hn u (hu.out hx.1 hy.1 (Set.Ioo_subset_Icc_self h1))
      v (hu.out hy.1 hz.1 (Set.Ioo_subset_Icc_self h3)) (h1.2.trans h3.1) h2 h4
  by_cases h : ∃ x y, root x ∧ root y ∧ x < y
  · obtain ⟨x,y,hx,hy,hxy⟩ := h
    refine ⟨{x,y}, by simp [hxy.ne], fun z hz he ↦ ?_⟩
    have hr : root z := ⟨hz,he⟩
    simp only [mem_insert, mem_singleton]
    grind
  by_cases h' : ∃ x, root x
  · obtain ⟨x,hx⟩ := h'
    refine ⟨{x}, by simp, fun z hz he ↦ mem_singleton.mpr ?_⟩
    have hr : root z := ⟨hz,he⟩
    exact le_antisymm (le_of_not_gt fun ht ↦ h ⟨x,z,hx,hr,ht⟩)
      (le_of_not_gt fun ht ↦ h ⟨z,x,hr,hx,ht⟩)
  exact ⟨∅, by simp, fun z hz he ↦ (h' ⟨z,hz,he⟩).elim⟩

/-- An arbitrary subfamily on an interval, with two sufficient statistics
whose derivative vectors at any two distinct points span the plane. -/
theorem log_pair_roots {g : ι → ℝ → ℝ} {U : Set ℝ} (hu : Set.OrdConnected U)
    {F H F' H' : ℝ → ℝ} (hf : ∀ x ∈ U, HasDerivAt F (F' x) x)
    (hh : ∀ x ∈ U, HasDerivAt H (H' x) x)
    (hind : ∀ x ∈ U, ∀ y ∈ U, x < y → ∀ b c : ℝ,
      b * F' x + c * H' x = 0 → b * F' y + c * H' y = 0 → b = 0 ∧ c = 0)
    (hform : ∀ t, ∃ b c a : ℝ, ∀ x ∈ U, g t x = exp (b * F x + c * H x + a))
    (hoff : ∀ t w x, x ∉ U → g t x = g w x) : ComparisonRoots g 2 := by
  intro t w
  by_cases heq : g t = g w
  · exact Or.inl heq
  right
  obtain ⟨b,c,a,ht⟩ := hform t
  obtain ⟨d,e,l,hw⟩ := hform w
  let f (x : ℝ) := (b-d) * F x + (c-e) * H x + (a-l)
  let v (x : ℝ) := (b-d) * F' x + (c-e) * H' x
  have hder (x) (hx : x ∈ U) : HasDerivAt f (v x) x :=
    (((hf x hx).const_mul (b-d)).add ((hh x hx).const_mul (c-e))).add_const _
  have hzero : ∃ Z : Finset ℝ, Z.card ≤ 2 ∧ ∀ x ∈ U, f x = 0 → x ∈ Z := by
    by_cases hz : b = d ∧ c = e
    · obtain ⟨rfl,rfl⟩ := hz
      refine ⟨∅, by simp, fun x _ hx ↦ ?_⟩
      have hal : a = l := by simpa [f, sub_eq_zero] using hx
      apply (heq _).elim
      funext y
      by_cases hy : y ∈ U
      · rw [ht y hy, hw y hy, hal]
      exact hoff t w y hy
    apply two_zeros hu hder
    intro x hx y hy hxy h1 h2
    obtain ⟨h3,h4⟩ := hind x hx y hy hxy (b-d) (c-e) h1 h2
    exact hz ⟨sub_eq_zero.mp h3, sub_eq_zero.mp h4⟩
  obtain ⟨Z,hz,hroot⟩ := hzero
  refine ⟨U, f, Z, hu, fun x hx ↦ (hder x hx).continuousAt.continuousWithinAt, hz,
    hroot, ?_, ?_⟩
  · intro x h
    have hx : x ∈ U := Classical.byContradiction fun hn ↦ h.ne (hoff w t x hn)
    rw [ht x hx, hw x hx, exp_lt_exp] at h
    exact ⟨hx, by unfold f; linarith⟩
  · intro x h
    have hx : x ∈ U := Classical.byContradiction fun hn ↦ h.ne (hoff t w x hn)
    rw [ht x hx, hw x hx, exp_lt_exp] at h
    exact ⟨hx, by unfold f; linarith⟩

/-- Beta shapes, with the normalization absorbed into the intercept. -/
theorem beta_comparisons {g : ι → ℝ → ℝ}
    (h : ∀ t, ∃ b c a : ℝ, ∀ x ∈ Set.Ioo (0 : ℝ) 1,
      g t x = exp (b * log x + c * log (1 - x) + a))
    (hoff : ∀ t w x, x ∉ Set.Ioo (0 : ℝ) 1 → g t x = g w x) :
    ComparisonRoots g 2 := by
  refine log_pair_roots (F := log) (H := fun x ↦ log (1-x)) (F' := Inv.inv)
    (H' := fun x ↦ (-1) / (1-x)) Set.ordConnected_Ioo
    (fun x hx ↦ hasDerivAt_log hx.1.ne') ?_ ?_ h hoff
  · intro x hx
    simpa using ((hasDerivAt_id' x).const_sub (1 : ℝ)).log (sub_pos.mpr hx.2).ne'
  intro x hx y hy hxy b c h1 h2
  have hx0 := hx.1.ne'
  have hy0 := hy.1.ne'
  have hx1 := (sub_pos.mpr hx.2).ne'
  have hy1 := (sub_pos.mpr hy.2).ne'
  field_simp at h1 h2
  have hbc : b + c = 0 := by
    apply (mul_eq_zero.mp (show (b+c) * (y-x) = 0 by linarith)).resolve_right
    exact (sub_pos.mpr hxy).ne'
  have hb : b = 0 := by linarith [congrArg (fun z : ℝ ↦ z*x) hbc]
  exact ⟨hb, by linarith⟩

/-- Gamma shape and rate or scale. -/
theorem gamma_comparisons {g : ι → ℝ → ℝ}
    (h : ∀ t, ∃ b c a : ℝ, ∀ x ∈ Set.Ioi (0 : ℝ),
      g t x = exp (b * log x + c * x + a))
    (hoff : ∀ t w x, x ∉ Set.Ioi (0 : ℝ) → g t x = g w x) :
    ComparisonRoots g 2 := by
  refine log_pair_roots (F := log) (H := id) (F' := Inv.inv) (H' := fun _ ↦ 1)
    Set.ordConnected_Ioi (fun x hx ↦ hasDerivAt_log (ne_of_gt hx))
    (fun x _ ↦ hasDerivAt_id x) ?_ h hoff
  intro x hx y hy hxy b c h1 h2
  have hx0 : x ≠ 0 := ne_of_gt hx
  have hy0 : y ≠ 0 := ne_of_gt hy
  field_simp at h1 h2
  have hc := (mul_eq_zero.mp (show c * (y-x) = 0 by linarith)).resolve_right
    (sub_pos.mpr hxy).ne'
  exact ⟨by simpa [hc] using h1, hc⟩

/-- Quadratic log densities, including the full normal family. -/
theorem normal_comparisons {g : ι → ℝ → ℝ}
    (h : ∀ t, ∃ b c a : ℝ, ∀ x, g t x = exp (b * x + c * x ^ 2 + a)) :
    ComparisonRoots g 2 := by
  refine log_pair_roots (U := Set.univ) (F := id) (H := fun x ↦ x ^ 2)
    (F' := fun _ ↦ 1) (H' := fun x ↦ 2 * x) Set.ordConnected_univ
    (fun x _ ↦ hasDerivAt_id x) ?_ ?_ ?_ (by simp)
  · intro x _
    simpa using hasDerivAt_pow 2 x
  · intro x _ y _ hxy b c h1 h2
    have hc := (mul_eq_zero.mp (show c * (y-x) = 0 by linarith)).resolve_right
      (sub_pos.mpr hxy).ne'
    exact ⟨by simpa [hc] using h1, hc⟩
  · intro t
    obtain ⟨b,c,a,ht⟩ := h t
    exact ⟨b,c,a,fun x _ ↦ ht x⟩

/-- For unequal shapes, rescale the log ratio derivative by x^(1-l).
The two varying terms then move in opposite directions across the equality. -/
theorem weibull_stationary {b c k l x y : ℝ} (hb : 0 < b) (hk : 0 < k)
    (hl : 0 < l) (hx : 0 < x) (hxy : x < y)
    (h : ∀ z ∈ ({x, y} : Set ℝ),
      (k - l) - b * k * exp (k * log z) + c * l * exp (l * log z) = 0) :
    k = l ∧ b = c := by
  have ht (z) (hz : z ∈ ({x, y} : Set ℝ)) :
      (k - l) * exp (-(l * log z)) + c * l = b * k * exp ((k - l) * log z) := by
    have he := congrArg (fun r ↦ r * exp (-(l * log z))) (h z hz)
    rw [sub_mul k l (log z), exp_sub, exp_neg]
    simp only [exp_neg] at he
    field_simp at he ⊢
    linarith
  have h1 := ht x (by simp)
  have h2 := ht y (by simp)
  have hlog := Real.log_lt_log hx hxy
  have he : exp (-(l * log y)) < exp (-(l * log x)) :=
    exp_lt_exp.mpr (neg_lt_neg (mul_lt_mul_of_pos_left hlog hl))
  have hkl : k = l := by
    rcases lt_trichotomy k l with hu|hu|hu
    · have h3 := mul_lt_mul_of_neg_left he (sub_neg.mpr hu)
      have h4 := mul_lt_mul_of_pos_left
        (exp_lt_exp.mpr (mul_lt_mul_of_neg_left hlog (sub_neg.mpr hu))) (mul_pos hb hk)
      linarith
    · exact hu
    · have h3 := mul_lt_mul_of_pos_left he (sub_pos.mpr hu)
      have h4 := mul_lt_mul_of_pos_left
        (exp_lt_exp.mpr (mul_lt_mul_of_pos_left hlog (sub_pos.mpr hu))) (mul_pos hb hk)
      linarith
  subst l
  simp only [sub_self, zero_mul, zero_add, exp_zero, mul_one] at h1
  exact ⟨rfl, mul_right_cancel₀ hk.ne' h1.symm⟩

/-- Weibull shape and scale, with arbitrary log intercepts. -/
theorem weibull_comparisons {g : ι → ℝ → ℝ}
    (h : ∀ t, ∃ k b a : ℝ, 0 < k ∧ 0 < b ∧ ∀ x ∈ Set.Ioi (0 : ℝ),
      g t x = exp ((k - 1) * log x - b * exp (k * log x) + a))
    (hoff : ∀ t w x, x ∉ Set.Ioi (0 : ℝ) → g t x = g w x) :
    ComparisonRoots g 2 := by
  intro t w
  by_cases heq : g t = g w
  · exact Or.inl heq
  right
  obtain ⟨k,b,a,hk,hb,ht⟩ := h t
  obtain ⟨l,c,d,hl,_,hw⟩ := h w
  let f (x : ℝ) := (k - l) * log x - b * exp (k * log x) + c * exp (l * log x) + (a - d)
  let v (x : ℝ) := ((k - l) - b * k * exp (k * log x) + c * l * exp (l * log x)) * x⁻¹
  have hder (x : ℝ) (hx : x ∈ Set.Ioi (0 : ℝ)) : HasDerivAt f (v x) x := by
    have hlog := hasDerivAt_log (show x ≠ 0 from ne_of_gt hx)
    have hh := ((((hlog.const_mul (k - l)).sub ((hlog.const_mul k).exp.const_mul b)).add
      ((hlog.const_mul l).exp.const_mul c)).add_const (a - d))
    convert hh using 1
    unfold v
    ring
  have hzero : ∃ Z : Finset ℝ, Z.card ≤ 2 ∧ ∀ x ∈ Set.Ioi (0 : ℝ), f x = 0 → x ∈ Z := by
    by_cases hz : k = l ∧ b = c
    · obtain ⟨rfl,rfl⟩ := hz
      refine ⟨∅, by simp, fun x _ hx ↦ ?_⟩
      have had : a = d := by unfold f at hx; linarith
      apply (heq _).elim
      funext y
      by_cases hy : y ∈ Set.Ioi (0 : ℝ)
      · rw [ht y hy, hw y hy, had]
      exact hoff t w y hy
    apply two_zeros Set.ordConnected_Ioi hder
    intro x hx y hy hxy h1 h2
    apply hz
    apply weibull_stationary hb hk hl (show 0 < x from hx) hxy
    rintro z (rfl | hz')
    · exact (mul_eq_zero.mp h1).resolve_right (inv_ne_zero (ne_of_gt hx))
    rw [Set.mem_singleton_iff] at hz'
    subst z
    exact (mul_eq_zero.mp h2).resolve_right (inv_ne_zero (ne_of_gt hy))
  obtain ⟨Z,hz,hroot⟩ := hzero
  refine ⟨Set.Ioi 0, f, Z, Set.ordConnected_Ioi,
    fun x hx ↦ (hder x hx).continuousAt.continuousWithinAt, hz, hroot, ?_, ?_⟩
  · intro x hlt
    have hx := Classical.byContradiction fun hn ↦ hlt.ne (hoff w t x hn)
    rw [ht x hx, hw x hx, exp_lt_exp] at hlt
    exact ⟨hx, by unfold f; linarith⟩
  · intro x hlt
    have hx := Classical.byContradiction fun hn ↦ hlt.ne (hoff t w x hn)
    rw [ht x hx, hw x hx, exp_lt_exp] at hlt
    exact ⟨hx, by unfold f; linarith⟩

end Asymptotics.Intrinsic
end
