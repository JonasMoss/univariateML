module

public import Mathlib.Analysis.SpecialFunctions.Exp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-! # Gumbel increments and the probability of winning a race

Two independent maxima have Gumbel intensities in proportions
`p` and `1 - p`. Moving the first threshold from a shared level
increases the joint distribution by approximately the fraction
`p` of the corresponding Gumbel increment. Subdivision turns a
one-sided version of this estimate into a sharp global lower bound.

## Deviations

The lower bound assumes only nonnegativity and increment inequalities
for the function being bounded. It requires no differentiability of
that function and includes the cases of zero intensity.
-/

@[expose] public section
open Real Filter Topology Set
namespace Asymptotics
noncomputable section

def gumbelCDF (x : ℝ) := exp (-exp (-x))

def raceCDF (p x y : ℝ) := exp (-(p * exp (-x) + (1 - p) * exp (-y)))

theorem race_diag (p x : ℝ) : raceCDF p x x = gumbelCDF x := by
  unfold raceCDF gumbelCDF
  congr 1
  ring

theorem race_swap (p x y : ℝ) : raceCDF (1 - p) x y = raceCDF p y x := by
  unfold raceCDF
  congr 1
  ring

theorem gum_atBot : Tendsto gumbelCDF atBot (𝓝 0) :=
  tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp
    (tendsto_exp_atTop.comp tendsto_neg_atBot_atTop))

theorem gum_atTop : Tendsto gumbelCDF atTop (𝓝 1) := by
  unfold gumbelCDF
  simpa only [Function.comp_def, neg_zero, exp_zero] using
    (tendsto_exp_atBot.comp tendsto_neg_atTop_atBot).neg.rexp

private theorem exp_diff_bound {u v : ℝ} :
    exp (-u) - exp (-v) ≤ exp (-u) * (v - u) := by
  have h := mul_le_mul_of_nonneg_left (add_one_le_exp (u - v)) (exp_pos (-u)).le
  rw [← exp_add, show -u + (u - v) = -v by ring] at h
  linarith only [h]

private theorem exp_increment {p c t : ℝ} (hp : 0 ≤ p) (ht : 0 ≤ t) (hc : c * exp t ≤ p) :
    c * (exp t - 1) ≤ exp (p * t) - 1 := by
  rcases le_total c 0 with h | h
  · exact (mul_nonpos_of_nonpos_of_nonneg h (sub_nonneg.mpr (one_le_exp_iff.mpr ht))).trans
      (sub_nonneg.mpr (one_le_exp_iff.mpr (mul_nonneg hp ht)))
  have he : exp t - 1 ≤ exp t * t := by
    simpa using (exp_diff_bound (u := -t) (v := 0))
  have h₁ := mul_le_mul_of_nonneg_left he h
  linarith only [h₁, mul_le_mul_of_nonneg_right hc ht, add_one_le_exp (p * t)]

theorem gum_increment {p c a x : ℝ} (hp : p ∈ Icc (0 : ℝ) 1) (hc : c < p) :
    ∃ δ > (0 : ℝ), ∀ u v : ℝ, a ≤ u → u ≤ v → v ≤ x → v ≤ u + δ →
      c * (gumbelCDF v - gumbelCDF u) ≤ raceCDF p v u - gumbelCDF u := by
  have hcont : Continuous (fun h : ℝ ↦ c * exp (exp (-a) * h)) := by fun_prop
  have hzero : c * exp (exp (-a) * 0) < p := by simpa using hc
  obtain ⟨δ, hd, hδ⟩ := ((eventually_mem_nhdsWithin (s := Ioi (0 : ℝ))).and
    (hcont.continuousWithinAt.tendsto.eventually (gt_mem_nhds hzero))).exists
  refine ⟨δ, hd, ?_⟩
  intro u v hu huv _ hv
  let t := exp (-u) - exp (-v)
  have ht : 0 ≤ t := sub_nonneg.mpr (exp_le_exp.mpr (neg_le_neg huv))
  have ht' : t ≤ exp (-a) * δ := exp_diff_bound.trans (mul_le_mul
    (exp_le_exp.mpr (neg_le_neg hu)) (by linarith) (sub_nonneg.mpr huv) (exp_pos _).le)
  have he : c * exp t ≤ p := by
    rcases le_total c 0 with h | h
    · exact (mul_nonpos_of_nonpos_of_nonneg h (exp_pos _).le).trans hp.1
    exact (mul_le_mul_of_nonneg_left (exp_le_exp.mpr ht') h).trans hδ.le
  have h₁ : gumbelCDF v = gumbelCDF u * exp t := by
    unfold gumbelCDF t
    rw [← exp_add]
    congr 1
    ring
  have h₂ : raceCDF p v u = gumbelCDF u * exp (p * t) := by
    unfold raceCDF gumbelCDF t
    rw [← exp_add]
    congr 1
    ring
  rw [h₁, h₂]
  linarith only [mul_le_mul_of_nonneg_left (exp_increment hp.1 ht he)
    (show 0 ≤ gumbelCDF u from (exp_pos _).le)]

private theorem subdivision {a x δ : ℝ} (ha : a ≤ x) (hδ : 0 < δ) (g : ℝ → ℝ)
    (h : ∀ u v : ℝ, a ≤ u → u < v → v ≤ x → v ≤ u + δ → g u ≤ g v) :
    g a ≤ g x := by
  have aux (n : ℕ) (v : ℝ) (hv : a ≤ v) (hx : v ≤ x) (hn : v ≤ a + n * δ) :
      g a ≤ g v := by
    induction n generalizing v with
    | zero =>
      simp only [Nat.cast_zero, zero_mul, add_zero] at hn
      rw [le_antisymm hv hn]
    | succ n ih =>
      rw [Nat.cast_succ] at hn
      rcases eq_or_lt_of_le hv with rfl | hav
      · exact le_rfl
      let u := max a (v - δ)
      have hu : u < v := max_lt hav (by linarith)
      refine (ih u (le_max_left _ _) (hu.le.trans hx) ?_).trans
        (h u v (le_max_left _ _) hu hx (by linarith [show v - δ ≤ u from le_max_right _ _]))
      exact max_le (le_add_of_nonneg_right (by positivity)) (by linarith)
  obtain ⟨n, hn⟩ := exists_nat_gt ((x - a) / δ)
  exact aux n x ha le_rfl (by linarith only [(div_lt_iff₀ hδ).mp hn])

theorem gum_lower {p d : ℝ} (hp : p ∈ Icc (0 : ℝ) 1) (hd : 0 ≤ d)
    (f : ℝ → ℝ) (hn : ∀ x, 0 ≤ f x)
    (hi : ∀ u v : ℝ, u < v → (raceCDF p v u - gumbelCDF u) * d ≤ f v - f u) (x : ℝ) :
    p * gumbelCDF x * d ≤ f x := by
  refine le_of_tendsto (((tendsto_id.mono_left (nhdsWithin_le_nhds (s := Iio p))).mul_const
    (gumbelCDF x)).mul_const d) ?_
  filter_upwards [eventually_mem_nhdsWithin] with c hc
  have ht := ((gum_atBot.const_sub (gumbelCDF x)).const_mul c).mul_const d
  rw [sub_zero] at ht
  refine le_of_tendsto ht ?_
  filter_upwards [eventually_le_atBot x] with a ha
  obtain ⟨δ, hδ, h⟩ := gum_increment (a := a) (x := x) hp hc
  have hm := subdivision ha hδ (fun u ↦ f u - c * gumbelCDF u * d) (by
    intro u v hu huv hv hδ'
    linarith only [mul_le_mul_of_nonneg_right (h u v hu huv.le hv hδ') hd, hi u v huv])
  linarith only [hm, hn a]

end
end Asymptotics
end
