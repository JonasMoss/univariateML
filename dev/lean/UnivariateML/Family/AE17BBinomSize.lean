module

public import UnivariateML.Family.D7BBinom
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Fixed-size beta-binomial: uniqueness from stationary curvature

Size `N` is held and both shapes `a, b > 0` are free; the likelihood and domain are
`BetaBinomial.logLik N x` and `BetaBinomial.domain`, as in `D7BBinom.held_size_criterion`
and `D8BBinomSize.size_two_maximizers`.

The written proof (`dev/research/evaluations/2026-12-13-bbinom-uniqueness.md`) has two
parts: a local step, that every stationary point has a negative definite Hessian, and a
global count. This file formalizes the global count, in the form needed for uniqueness of
the global maximizer, and states the local step as the explicit hypothesis
`StationaryCurvature N x`.

* `maximizer_unique_of_curvature`: with an interior count, any two maximizers are equal.
* `attained_iff_existsUnique_of_curvature`: at `N ≥ 2`, attained iff `∃!`.

The argument profiles out the mean at fixed total `t = a + b`. The inner problem is
strictly concave, its maximizer `A t` is unique, and `A t` and `t - A t` are both
nondecreasing in `t`, so `A` is `1`-Lipschitz. If two maximizers had totals `t₁ < t₂`, the
profile would attain its minimum over `[t₁, t₂]` at an interior point. A one-sided
mean-value argument shows that this point is stationary for the full likelihood. The
curvature hypothesis then makes it a strict local maximum, which contradicts the minimum.

## Deviations

* **Conditional.** Every theorem that concludes uniqueness takes
  `StationaryCurvature N x` as a hypothesis. This is the note's inequality
  `1/U + 1/V < 1/D` at stationary points, written as `D (U + V) < U V`. The note proves it
  for every `N ≥ 2` through its interpolation lemma for `F_a(z) = H_a(x) / (a J_a(x))`. That
  lemma is not formalized here, so uniqueness at a general held size is not proved
  unconditionally in Lean. Size two is unconditional in `D8BBinomSize.size_two_maximizers`.

The hypothesis is discharged in `AE17BBinomSizeUnique`, which states the unconditional result.
-/

@[expose] public section

open Real Set Filter
open scoped Topology BigOperators

namespace UnivariateML.AE17BBinomSize
open BetaBinomial

/-- Shifted harmonic sum `H_a(k) = ∑_{j<k} 1/(a+j)`. -/
noncomputable def harm (k : ℕ) (a : ℝ) : ℝ := ∑ j ∈ Finset.range k, 1 / (a + j)

/-- Shifted second-order sum `J_a(k) = ∑_{j<k} 1/(a+j)^2`. -/
noncomputable def harm2 (k : ℕ) (a : ℝ) : ℝ := ∑ j ∈ Finset.range k, 1 / (a + j) ^ 2

/-- The note's curvature step at fixed size: at every stationary point the
Hessian `D 1 1ᵀ - diag(U, V)` of the log likelihood is negative definite. -/
def StationaryCurvature (N : ℕ) {n : ℕ} (x : Fin n → ℕ) : Prop :=
  ∀ a b : ℝ, 0 < a → 0 < b →
    ∑ i, harm (x i) a = n * harm N (a + b) →
    ∑ i, harm (N - x i) b = n * harm N (a + b) →
    n * harm2 N (a + b) * (∑ i, harm2 (x i) a + ∑ i, harm2 (N - x i) b) <
      (∑ i, harm2 (x i) a) * ∑ i, harm2 (N - x i) b

variable {n N : ℕ}

private noncomputable def score (N : ℕ) (x : Fin n → ℕ) (a b u v : ℝ) : ℝ :=
  ∑ i, (u * harm (x i) a + v * harm (N - x i) b - (u + v) * harm N (a + b))

private noncomputable def curv (N : ℕ) (x : Fin n → ℕ) (a b u v : ℝ) : ℝ :=
  ∑ i, ((u + v) ^ 2 * harm2 N (a + b) - u ^ 2 * harm2 (x i) a - v ^ 2 * harm2 (N - x i) b)

private theorem hasDerivAt_risingLog (k : ℕ) {c w s : ℝ} (h : 0 < c + s * w) :
    HasDerivAt (fun s ↦ risingLog k (c + s * w)) (w * harm k (c + s * w)) s := by
  unfold risingLog harm
  rw [Finset.mul_sum]
  have H : ∀ j ∈ Finset.range k, HasDerivAt (fun s ↦ log (c + s * w + j))
      (w * (1 / (c + s * w + j))) s := by
    intro j _
    have hp : 0 < c + s * w + j := by positivity
    have := ((((hasDerivAt_id' s).mul_const w).const_add c).add_const (j : ℝ)).log hp.ne'
    convert this using 1
    ring
  exact HasDerivAt.fun_sum H

private theorem hasDerivAt_harm (k : ℕ) {c w s : ℝ} (h : 0 < c + s * w) :
    HasDerivAt (fun s ↦ harm k (c + s * w)) (-(w * harm2 k (c + s * w))) s := by
  unfold harm harm2
  rw [Finset.mul_sum, ← Finset.sum_neg_distrib]
  have H : ∀ j ∈ Finset.range k, HasDerivAt (fun s ↦ 1 / (c + s * w + j))
      (-(w * (1 / (c + s * w + j) ^ 2))) s := by
    intro j _
    have hp : 0 < c + s * w + j := by positivity
    have := ((((hasDerivAt_id' s).mul_const w).const_add c).add_const (j : ℝ)).inv hp.ne'
    convert this using 1
    · ext s; simp
    · simp [div_eq_mul_inv]
  exact HasDerivAt.fun_sum H

private theorem line_hasDerivAt (x : Fin n → ℕ) {a b u v s : ℝ} (ha : 0 < a + s * u)
    (hb : 0 < b + s * v) :
    HasDerivAt (fun s ↦ logLik N x (a + s * u) (b + s * v))
      (score N x (a + s * u) (b + s * v) u v) s := by
  unfold logLik score
  have hab : 0 < (a + b) + s * (u + v) := by linarith
  have H : ∀ i ∈ (Finset.univ : Finset (Fin n)), HasDerivAt
      (fun s ↦ log (N.choose (x i)) + risingLog (x i) (a + s * u) +
        risingLog (N - x i) (b + s * v) - risingLog N ((a + b) + s * (u + v)))
      (u * harm (x i) (a + s * u) + v * harm (N - x i) (b + s * v) -
        (u + v) * harm N ((a + s * u) + (b + s * v))) s := by
    intro i _
    have := (((hasDerivAt_risingLog (x i) ha).const_add (log (N.choose (x i)))).add
      (hasDerivAt_risingLog (N - x i) hb)).sub (hasDerivAt_risingLog N hab)
    convert this using 3
    ring_nf
  convert HasDerivAt.fun_sum H using 1
  ext s
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  ring_nf

private theorem score_hasDerivAt (x : Fin n → ℕ) {a b u v s : ℝ} (ha : 0 < a + s * u)
    (hb : 0 < b + s * v) :
    HasDerivAt (fun s ↦ score N x (a + s * u) (b + s * v) u v)
      (curv N x (a + s * u) (b + s * v) u v) s := by
  unfold score curv
  have hab : 0 < (a + b) + s * (u + v) := by linarith
  have H : ∀ i ∈ (Finset.univ : Finset (Fin n)), HasDerivAt
      (fun s ↦ u * harm (x i) (a + s * u) + v * harm (N - x i) (b + s * v) -
        (u + v) * harm N ((a + b) + s * (u + v)))
      ((u + v) ^ 2 * harm2 N ((a + s * u) + (b + s * v)) - u ^ 2 * harm2 (x i) (a + s * u) -
        v ^ 2 * harm2 (N - x i) (b + s * v)) s := by
    intro i _
    have := (((hasDerivAt_harm (x i) ha).const_mul u).add
      ((hasDerivAt_harm (N - x i) hb).const_mul v)).sub ((hasDerivAt_harm N hab).const_mul (u + v))
    convert this using 1
    have e : (a + b) + s * (u + v) = (a + s * u) + (b + s * v) := by ring
    rw [e]; ring
  convert HasDerivAt.fun_sum H using 1
  ext s
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  ring_nf


private theorem score_eq (x : Fin n → ℕ) (a b u v : ℝ) :
    score N x a b u v = u * score N x a b 1 0 + v * score N x a b 0 1 := by
  simp only [score, Finset.mul_sum, ← Finset.sum_add_distrib]
  exact Finset.sum_congr rfl fun i _ ↦ by ring

private theorem curv_eq (x : Fin n → ℕ) (a b u v : ℝ) :
    curv N x a b u v = (n : ℝ) * harm2 N (a + b) * (u + v) ^ 2 -
      u ^ 2 * ∑ i, harm2 (x i) a - v ^ 2 * ∑ i, harm2 (N - x i) b := by
  simp only [curv, Finset.sum_sub_distrib, Finset.mul_sum, Finset.sum_const,
    Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
  ring

private theorem harm_nonneg (k : ℕ) {a : ℝ} (ha : 0 < a) : 0 ≤ harm k a :=
  Finset.sum_nonneg fun j _ ↦ by positivity

private theorem harm2_nonneg (k : ℕ) {a : ℝ} (ha : 0 < a) : 0 ≤ harm2 k a :=
  Finset.sum_nonneg fun j _ ↦ by positivity

private theorem harm2_pos {k : ℕ} (hk : 0 < k) {a : ℝ} (ha : 0 < a) : 0 < harm2 k a :=
  Finset.sum_pos' (fun j _ ↦ by positivity) ⟨0, Finset.mem_range.mpr hk, by positivity⟩

private theorem harm_ge {k : ℕ} (hk : 0 < k) {a : ℝ} (ha : 0 < a) : 1 / a ≤ harm k a := by
  have := Finset.single_le_sum (f := fun j : ℕ ↦ 1 / (a + j)) (fun j _ ↦ by positivity)
    (Finset.mem_range.mpr hk)
  simpa [harm] using this

private theorem harm_le (k : ℕ) {a : ℝ} (ha : 0 < a) : harm k a ≤ k / a := by
  have : harm k a ≤ ∑ _j ∈ Finset.range k, 1 / a :=
    Finset.sum_le_sum fun j _ ↦ one_div_le_one_div_of_le ha (by simp)
  simpa [div_eq_mul_inv] using this

private theorem harm_anti (k : ℕ) {a a' : ℝ} (ha : 0 < a) (h : a ≤ a') :
    harm k a' ≤ harm k a :=
  Finset.sum_le_sum fun j _ ↦ one_div_le_one_div_of_le (by positivity) (by linarith)

private theorem harm_strictAnti {k : ℕ} (hk : 0 < k) {a a' : ℝ} (ha : 0 < a) (h : a < a') :
    harm k a' < harm k a :=
  Finset.sum_lt_sum (fun j _ ↦ one_div_le_one_div_of_le (by positivity) (by linarith))
    ⟨0, Finset.mem_range.mpr hk, one_div_lt_one_div_of_lt (by positivity) (by simpa using h)⟩

private theorem sum_harm_strictAnti {x : Fin n → ℕ} (h0 : ∃ i, 0 < x i) {a a' : ℝ} (ha : 0 < a)
    (h : a < a') : ∑ i, harm (x i) a' < ∑ i, harm (x i) a := by
  obtain ⟨i, hi⟩ := h0
  exact Finset.sum_lt_sum (fun j _ ↦ harm_anti _ ha h.le)
    ⟨i, Finset.mem_univ _, harm_strictAnti hi ha h⟩

private theorem line_lt (x : Fin n → ℕ) {a b u v T : ℝ} (hT : 0 < T)
    (hpos : ∀ s ∈ Icc 0 T, 0 < a + s * u ∧ 0 < b + s * v)
    (hneg : ∀ s ∈ Ioo 0 T, score N x (a + s * u) (b + s * v) u v < 0) :
    logLik N x (a + T * u) (b + T * v) < logLik N x a b := by
  have hd (s : ℝ) (hs : s ∈ Icc 0 T) := line_hasDerivAt (N := N) x (hpos s hs).1 (hpos s hs).2
  have hanti : StrictAntiOn (fun s ↦ logLik N x (a + s * u) (b + s * v)) (Icc 0 T) := by
    apply strictAntiOn_of_deriv_neg (convex_Icc 0 T)
    · exact fun s hs ↦ (hd s hs).continuousAt.continuousWithinAt
    · intro s hs
      rw [interior_Icc] at hs
      rw [(hd s (Ioo_subset_Icc_self hs)).deriv]
      exact hneg s hs
  have := hanti (left_mem_Icc.mpr hT.le) (right_mem_Icc.mpr hT.le) hT
  simpa using this

private theorem score_lt (x : Fin n → ℕ) {a b u v T : ℝ}
    (hpos : ∀ s ∈ Icc 0 T, 0 < a + s * u ∧ 0 < b + s * v)
    (hneg : ∀ s ∈ Ioo 0 T, curv N x (a + s * u) (b + s * v) u v < 0) {s : ℝ}
    (hs : s ∈ Ioc 0 T) :
    score N x (a + s * u) (b + s * v) u v < score N x a b u v := by
  have hd (s : ℝ) (hs : s ∈ Icc 0 T) := score_hasDerivAt (N := N) x (hpos s hs).1 (hpos s hs).2
  have hanti : StrictAntiOn (fun s ↦ score N x (a + s * u) (b + s * v) u v) (Icc 0 T) := by
    apply strictAntiOn_of_deriv_neg (convex_Icc 0 T)
    · exact fun s hs ↦ (hd s hs).continuousAt.continuousWithinAt
    · intro s hs
      rw [interior_Icc] at hs
      rw [(hd s (Ioo_subset_Icc_self hs)).deriv]
      exact hneg s hs
  have := hanti (left_mem_Icc.mpr (hs.1.le.trans hs.2)) ⟨hs.1.le, hs.2⟩ hs.1
  simpa using this

private theorem harm_continuousAt (k : ℕ) {a : ℝ} (ha : 0 < a) : ContinuousAt (harm k) a := by
  have : ContinuousAt (fun a : ℝ ↦ ∑ j ∈ Finset.range k, 1 / (a + j)) a :=
    tendsto_finsetSum _ fun j _ ↦
      continuousAt_const.div (continuousAt_id.add continuousAt_const)
        (by positivity : a + (j : ℝ) ≠ 0)
  exact this

private theorem harm2_continuousAt (k : ℕ) {a : ℝ} (ha : 0 < a) :
    ContinuousAt (harm2 k) a := by
  have : ContinuousAt (fun a : ℝ ↦ ∑ j ∈ Finset.range k, 1 / (a + j) ^ 2) a :=
    tendsto_finsetSum _ fun j _ ↦
      continuousAt_const.div ((continuousAt_id.add continuousAt_const).pow 2)
        (by positivity : (a + (j : ℝ)) ^ 2 ≠ 0)
  exact this

private theorem harm_comp (k : ℕ) {f : ℝ × ℝ → ℝ} {p : ℝ × ℝ} (hf : ContinuousAt f p)
    (h : 0 < f p) : ContinuousAt (fun q ↦ harm k (f q)) p :=
  ContinuousAt.comp (g := harm k) (harm_continuousAt k h) hf

private theorem harm2_comp (k : ℕ) {f : ℝ × ℝ → ℝ} {p : ℝ × ℝ} (hf : ContinuousAt f p)
    (h : 0 < f p) : ContinuousAt (fun q ↦ harm2 k (f q)) p :=
  ContinuousAt.comp (g := harm2 k) (harm2_continuousAt k h) hf

private theorem score_continuousAt (x : Fin n → ℕ) (u v : ℝ) {a b : ℝ} (ha : 0 < a)
    (hb : 0 < b) : ContinuousAt (fun p : ℝ × ℝ ↦ score N x p.1 p.2 u v) (a, b) := by
  have h1 (k : ℕ) : ContinuousAt (fun p : ℝ × ℝ ↦ harm k p.1) (a, b) :=
    harm_comp k continuous_fst.continuousAt ha
  have h2 (k : ℕ) : ContinuousAt (fun p : ℝ × ℝ ↦ harm k p.2) (a, b) :=
    harm_comp k continuous_snd.continuousAt hb
  have h3 : ContinuousAt (fun p : ℝ × ℝ ↦ harm N (p.1 + p.2)) (a, b) :=
    harm_comp N (continuous_fst.add continuous_snd).continuousAt (add_pos ha hb)
  unfold score
  exact tendsto_finsetSum _ fun i _ ↦
    (((h1 _).const_mul u).add ((h2 _).const_mul v)).sub (h3.const_mul (u + v))

private theorem margin_continuousAt (x : Fin n → ℕ) {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    ContinuousAt (fun p : ℝ × ℝ ↦ (∑ i, harm2 (x i) p.1) * (∑ i, harm2 (N - x i) p.2) -
      n * harm2 N (p.1 + p.2) * ((∑ i, harm2 (x i) p.1) + ∑ i, harm2 (N - x i) p.2)) (a, b) := by
  have hU : ContinuousAt (fun p : ℝ × ℝ ↦ ∑ i, harm2 (x i) p.1) (a, b) :=
    tendsto_finsetSum _ fun i _ ↦ harm2_comp _ continuous_fst.continuousAt ha
  have hV : ContinuousAt (fun p : ℝ × ℝ ↦ ∑ i, harm2 (N - x i) p.2) (a, b) :=
    tendsto_finsetSum _ fun i _ ↦ harm2_comp _ continuous_snd.continuousAt hb
  have hD : ContinuousAt (fun p : ℝ × ℝ ↦ harm2 N (p.1 + p.2)) (a, b) :=
    harm2_comp N (continuous_fst.add continuous_snd).continuousAt (add_pos ha hb)
  exact (hU.mul hV).sub ((hD.const_mul (n : ℝ)).mul (hU.add hV))

private theorem negdef {U V D u v : ℝ} (hU : 0 < U) (hV : 0 < V)
    (h : D * (U + V) < U * V) (huv : u + v ≠ 0) :
    D * (u + v) ^ 2 - u ^ 2 * U - v ^ 2 * V < 0 := by
  have key : (U + V) * (u ^ 2 * U + v ^ 2 * V - D * (u + v) ^ 2) =
      (u * U - v * V) ^ 2 + (U * V - D * (U + V)) * (u + v) ^ 2 := by ring
  have hpos : 0 < (U + V) * (u ^ 2 * U + v ^ 2 * V - D * (u + v) ^ 2) := by
    rw [key]
    exact add_pos_of_nonneg_of_pos (sq_nonneg _)
      (mul_pos (by linarith) (by positivity))
  have := (pos_iff_pos_of_mul_pos hpos).mp (by linarith)
  linarith


private theorem score_one_zero (x : Fin n → ℕ) (a b : ℝ) :
    score N x a b 1 0 = ∑ i, harm (x i) a - n * harm N (a + b) := by
  simp [score, Finset.sum_sub_distrib]

private theorem score_zero_one (x : Fin n → ℕ) (a b : ℝ) :
    score N x a b 0 1 = ∑ i, harm (N - x i) b - n * harm N (a + b) := by
  simp [score, Finset.sum_sub_distrib]

private noncomputable def gap (N : ℕ) (x : Fin n → ℕ) (a t : ℝ) : ℝ :=
  ∑ i, harm (x i) a - ∑ i, harm (N - x i) (t - a)

private theorem score_inner (x : Fin n → ℕ) (a t : ℝ) :
    score N x a (t - a) 1 (-1) = gap N x a t := by
  unfold score gap
  rw [← Finset.sum_sub_distrib]
  exact Finset.sum_congr rfl fun i _ ↦ by ring

private theorem gap_strictAnti {x : Fin n → ℕ} (h0 : ∃ i, 0 < x i) {a a' t : ℝ} (ha : 0 < a)
    (h : a < a') (h' : a' < t) : gap N x a' t < gap N x a t := by
  have h1 := sum_harm_strictAnti h0 ha h
  have h2 : ∑ i, harm (N - x i) (t - a) ≤ ∑ i, harm (N - x i) (t - a') :=
    Finset.sum_le_sum fun i _ ↦ harm_anti _ (by linarith) (by linarith)
  unfold gap
  linarith

private theorem gap_mono {x : Fin n → ℕ} {a t t' : ℝ} (h : a < t) (h' : t ≤ t') :
    gap N x a t ≤ gap N x a t' := by
  have h2 : ∑ i, harm (N - x i) (t' - a) ≤ ∑ i, harm (N - x i) (t - a) :=
    Finset.sum_le_sum fun i _ ↦ harm_anti _ (by linarith) (by linarith)
  unfold gap
  linarith

private theorem gap_root {x : Fin n → ℕ} (hx : ∀ i, x i ≤ N) (h0 : ∃ i, 0 < x i)
    (h1 : ∃ i, x i < N) {t : ℝ} (ht : 0 < t) : ∃ a ∈ Ioo 0 t, gap N x a t = 0 := by
  set K : ℝ := n * N
  have hK : 0 < K := by
    obtain ⟨i, hi⟩ := h1
    have hn : 0 < n := i.pos
    have hN : 0 < N := by omega
    positivity
  have hK2 : 0 < K + 2 := by linarith
  set a0 := t / (K + 2)
  set a1 := t - a0
  have ha0 : 0 < a0 := div_pos ht hK2
  have hKa : K * a0 = t - 2 * a0 := by simp only [a0]; field_simp; ring
  have ha01 : a0 < a1 := by nlinarith
  have ha1 : a1 < t := by linarith
  have hcont : ContinuousOn (fun a ↦ gap N x a t) (Icc a0 a1) := by
    intro a ha
    have hpos : 0 < 0 + a * 1 := by linarith [ha.1]
    have hpos' : 0 < t + a * (-1) := by linarith [ha.2]
    have := (score_hasDerivAt (N := N) x hpos hpos').continuousAt.continuousWithinAt
      (s := Icc a0 a1)
    refine this.congr (fun y _ ↦ ?_) ?_ <;>
    · rw [← score_inner]; congr 1 <;> ring
  -- upper bound of each harm by N / a
  have hsum_le (b : ℝ) (hb : 0 < b) (f : Fin n → ℕ) (hf : ∀ i, f i ≤ N) :
      ∑ i, harm (f i) b ≤ K / b := by
    calc ∑ i, harm (f i) b ≤ ∑ _i : Fin n, (N : ℝ) / b :=
          Finset.sum_le_sum fun i _ ↦ (harm_le _ hb).trans
            (div_le_div_of_nonneg_right (by exact_mod_cast hf i) hb.le)
      _ = K / b := by simp [K]; ring
  have hsum_ge (b : ℝ) (hb : 0 < b) (f : Fin n → ℕ) (hf : ∃ i, 0 < f i) :
      1 / b ≤ ∑ i, harm (f i) b := by
    obtain ⟨i, hi⟩ := hf
    exact (harm_ge hi hb).trans (Finset.single_le_sum (f := fun i ↦ harm (f i) b)
      (fun j _ ↦ harm_nonneg _ hb) (Finset.mem_univ i))
  have hpos0 : 0 < gap N x a0 t := by
    have e1 := hsum_ge a0 ha0 x h0
    have e2 := hsum_le (t - a0) (by linarith) (fun i ↦ N - x i) (fun i ↦ Nat.sub_le _ _)
    have e3 : K / (t - a0) < 1 / a0 := by
      rw [div_lt_div_iff₀ (by linarith) ha0, one_mul]
      linarith
    unfold gap
    linarith
  have hneg1 : gap N x a1 t < 0 := by
    have e1 := hsum_le a1 (by linarith) x hx
    have e2 := hsum_ge (t - a1) (by linarith) (fun i ↦ N - x i)
      (by obtain ⟨i, hi⟩ := h1; exact ⟨i, by omega⟩)
    have e3 : K / a1 < 1 / (t - a1) := by
      rw [div_lt_div_iff₀ (by linarith) (by linarith), one_mul]
      have : t - a1 = a0 := by simp only [a1]; ring
      rw [this]
      linarith
    unfold gap
    linarith
  obtain ⟨a, ha, hga⟩ := intermediate_value_Icc' ha01.le hcont ⟨hneg1.le, hpos0.le⟩
  exact ⟨a, ⟨ha0.trans_le ha.1, ha.2.trans_lt ha1⟩, hga⟩



private theorem root_unique {x : Fin n → ℕ} (h0 : ∃ i, 0 < x i) {A : ℝ → ℝ}
    (hA : ∀ t, 0 < t → A t ∈ Ioo 0 t ∧ gap N x (A t) t = 0) {t a : ℝ} (ht : 0 < t)
    (ha : a ∈ Ioo 0 t)
    (hg : gap N x a t = 0) : a = A t := by
  obtain ⟨hAt, hgA⟩ := hA t ht
  rcases lt_trichotomy a (A t) with h | h | h
  · have := gap_strictAnti (N := N) h0 ha.1 h hAt.2; linarith
  · exact h
  · have := gap_strictAnti (N := N) h0 hAt.1 h ha.2; linarith

private theorem root_mono {x : Fin n → ℕ} (h0 : ∃ i, 0 < x i) (h1 : ∃ i, x i < N)
    {A : ℝ → ℝ}
    (hA : ∀ t, 0 < t → A t ∈ Ioo 0 t ∧ gap N x (A t) t = 0) {t t' : ℝ} (ht : 0 < t) (htt : t ≤ t') :
    A t ≤ A t' ∧ t - A t ≤ t' - A t' := by
  have ht' : 0 < t' := by linarith
  obtain ⟨hAt, hgA⟩ := hA t ht
  obtain ⟨hAt', hgA'⟩ := hA t' ht'
  have hmono : A t ≤ A t' := by
    by_contra h
    push Not at h
    have e1 := gap_strictAnti (N := N) h0 hAt'.1 h (hAt.2.trans_le htt)
    have e2 := gap_mono (N := N) (x := x) hAt.2 htt
    linarith
  refine ⟨hmono, ?_⟩
  by_contra h
  push Not at h
  have e1 : ∑ i, harm (x i) (A t') ≤ ∑ i, harm (x i) (A t) :=
    Finset.sum_le_sum fun i _ ↦ harm_anti _ hAt.1 hmono
  have e2 : ∑ i, harm (N - x i) (t - A t) < ∑ i, harm (N - x i) (t' - A t') := by
    obtain ⟨i, hi⟩ := h1
    exact Finset.sum_lt_sum (fun j _ ↦ harm_anti _ (by linarith [hAt'.2]) h.le)
      ⟨i, Finset.mem_univ _, harm_strictAnti (by omega) (by linarith [hAt'.2]) h⟩
  unfold gap at hgA hgA'
  linarith

private theorem root_lipschitz {x : Fin n → ℕ} (h0 : ∃ i, 0 < x i) (h1 : ∃ i, x i < N)
    {A : ℝ → ℝ}
    (hA : ∀ t, 0 < t → A t ∈ Ioo 0 t ∧ gap N x (A t) t = 0) {t t' : ℝ} (ht : 0 < t) (ht' : 0 < t') :
    |A t' - A t| ≤ |t' - t| := by
  rcases le_total t t' with h | h
  · obtain ⟨e1, e2⟩ := root_mono h0 h1 hA ht h
    rw [abs_of_nonneg (by linarith), abs_of_nonneg (by linarith)]
    linarith
  · obtain ⟨e1, e2⟩ := root_mono h0 h1 hA ht' h
    rw [abs_of_nonpos (by linarith), abs_of_nonpos (by linarith)]
    linarith

private theorem inner_lt {x : Fin n → ℕ} (h0 : ∃ i, 0 < x i) {A : ℝ → ℝ}
    (hA : ∀ t, 0 < t → A t ∈ Ioo 0 t ∧ gap N x (A t) t = 0) {t a : ℝ} (ht : 0 < t)
    (ha : a ∈ Ioo 0 t) (hne : a ≠ A t) :
    logLik N x a (t - a) < logLik N x (A t) (t - A t) := by
  obtain ⟨hAt, hgA⟩ := hA t ht
  rcases lt_or_gt_of_ne hne with h | h
  · -- move left from the root
    have key := line_lt (N := N) x (a := A t) (b := t - A t) (u := -1) (v := 1)
      (T := A t - a) (by linarith)
      (fun s hs ↦ ⟨by linarith [hs.2, ha.1], by linarith [hs.1, hAt.2]⟩)
      (fun s hs ↦ by
        have e := score_eq (N := N) x (A t + s * (-1)) (t - A t + s * 1) (-1) 1
        have e' := score_eq (N := N) x (A t + s * (-1)) (t - A t + s * 1) 1 (-1)
        have hin : t - A t + s * 1 = t - (A t + s * (-1)) := by ring
        rw [hin, score_inner] at e'
        rw [hin] at e ⊢
        have := gap_strictAnti (N := N) h0 (a := A t + s * (-1)) (a' := A t) (t := t)
          (by linarith [hs.2, ha.1]) (by linarith [hs.1]) hAt.2
        linarith)
    have e1 : A t + (A t - a) * (-1) = a := by ring
    have e2 : t - A t + (A t - a) * 1 = t - a := by ring
    rwa [e1, e2] at key
  · have key := line_lt (N := N) x (a := A t) (b := t - A t) (u := 1) (v := -1)
      (T := a - A t) (by linarith)
      (fun s hs ↦ ⟨by linarith [hs.1, hAt.1], by linarith [hs.2, ha.2]⟩)
      (fun s hs ↦ by
        have hin : t - A t + s * (-1) = t - (A t + s * 1) := by ring
        rw [hin, score_inner]
        have := gap_strictAnti (N := N) h0 (a := A t) (a' := A t + s * 1) (t := t)
          hAt.1 (by linarith [hs.1]) (by linarith [hs.2, ha.2])
        linarith)
    have e1 : A t + (a - A t) * 1 = a := by ring
    have e2 : t - A t + (a - A t) * (-1) = t - a := by ring
    rwa [e1, e2] at key

private theorem inner_le {x : Fin n → ℕ} (h0 : ∃ i, 0 < x i) {A : ℝ → ℝ}
    (hA : ∀ t, 0 < t → A t ∈ Ioo 0 t ∧ gap N x (A t) t = 0) {t a : ℝ} (ht : 0 < t)
    (ha : a ∈ Ioo 0 t) :
    logLik N x a (t - a) ≤ logLik N x (A t) (t - A t) := by
  by_cases h : a = A t
  · rw [h]
  · exact (inner_lt h0 hA ht ha h).le

private theorem max_root {x : Fin n → ℕ} (h0 : ∃ i, 0 < x i) {A : ℝ → ℝ}
    (hA : ∀ t, 0 < t → A t ∈ Ioo 0 t ∧ gap N x (A t) t = 0) {q : ℝ × ℝ} (hq : q ∈ domain)
    (hm : IsMaxOn (fun q : ℝ × ℝ ↦ logLik N x q.1 q.2) domain q) :
    q.1 = A (q.1 + q.2) := by
  have hq1 : 0 < q.1 := hq.1
  have hq2 : 0 < q.2 := hq.2
  have ht : 0 < q.1 + q.2 := add_pos hq1 hq2
  obtain ⟨hAt, _⟩ := hA _ ht
  by_contra hne
  have h := inner_lt h0 hA ht ⟨hq1, by linarith⟩ hne
  have hmem : (A (q.1 + q.2), q.1 + q.2 - A (q.1 + q.2)) ∈ domain :=
    ⟨hAt.1, show 0 < q.1 + q.2 - A (q.1 + q.2) by linarith [hAt.2]⟩
  have h' := isMaxOn_iff.mp hm _ hmem
  simp only at h'
  have e : q.1 + q.2 - q.1 = q.2 := by ring
  rw [e] at h
  linarith


private theorem risingLog_continuousAt (k : ℕ) {a : ℝ} (ha : 0 < a) :
    ContinuousAt (risingLog k) a := by
  have : ContinuousAt (fun a : ℝ ↦ ∑ j ∈ Finset.range k, log (a + j)) a :=
    tendsto_finsetSum _ fun j _ ↦
      (continuousAt_id.add continuousAt_const).log (by positivity : a + (j : ℝ) ≠ 0)
  exact this

private theorem logLik_continuousAt (x : Fin n → ℕ) {f g : ℝ → ℝ} {t : ℝ}
    (hf : ContinuousAt f t) (hg : ContinuousAt g t) (hf0 : 0 < f t) (hg0 : 0 < g t) :
    ContinuousAt (fun t ↦ logLik N x (f t) (g t)) t := by
  have r1 (k : ℕ) : ContinuousAt (fun t ↦ risingLog k (f t)) t :=
    ContinuousAt.comp (g := risingLog k) (risingLog_continuousAt k hf0) hf
  have r2 (k : ℕ) : ContinuousAt (fun t ↦ risingLog k (g t)) t :=
    ContinuousAt.comp (g := risingLog k) (risingLog_continuousAt k hg0) hg
  have r3 : ContinuousAt (fun t ↦ risingLog N (f t + g t)) t :=
    ContinuousAt.comp (g := risingLog N) (risingLog_continuousAt N (add_pos hf0 hg0)) (hf.add hg)
  unfold logLik
  exact tendsto_finsetSum _ fun i _ ↦ ((continuousAt_const.add (r1 _)).add (r2 _)).sub r3

private theorem ball_mem {ε δ a b a' b' : ℝ} (hδ : δ ≤ ε / 3) (hε : 0 < ε)
    (h1 : |a' - a| ≤ δ) (h2 : |b' - b| ≤ 2 * δ) : dist (a', b') (a, b) < ε := by
  rw [Prod.dist_eq, Real.dist_eq, Real.dist_eq]
  exact max_lt (by linarith) (by linarith)

private theorem sum_harm2_pos {x : Fin n → ℕ} (h0 : ∃ i, 0 < x i) {a : ℝ} (ha : 0 < a) :
    0 < ∑ i, harm2 (x i) a := by
  obtain ⟨i, hi⟩ := h0
  exact Finset.sum_pos' (fun j _ ↦ harm2_nonneg _ ha) ⟨i, Finset.mem_univ _, harm2_pos hi ha⟩

private theorem no_two_levels {x : Fin n → ℕ} (h0 : ∃ i, 0 < x i) (h1 : ∃ i, x i < N)
    (hc : StationaryCurvature N x) {A : ℝ → ℝ}
    (hA : ∀ t, 0 < t → A t ∈ Ioo 0 t ∧ gap N x (A t) t = 0)
    {q r : ℝ × ℝ} (hq : q ∈ domain) (hr : r ∈ domain)
    (hmq : IsMaxOn (fun q : ℝ × ℝ ↦ logLik N x q.1 q.2) domain q)
    (hmr : IsMaxOn (fun q : ℝ × ℝ ↦ logLik N x q.1 q.2) domain r)
    (hlt : q.1 + q.2 < r.1 + r.2) : False := by
  have hq1 : 0 < q.1 := hq.1
  have hq2 : 0 < q.2 := hq.2
  have hr1 : 0 < r.1 := hr.1
  have hr2 : 0 < r.2 := hr.2
  set tq := q.1 + q.2 with htq_def
  set tr := r.1 + r.2 with htr_def
  have htq : 0 < tq := add_pos hq1 hq2
  let M : ℝ → ℝ := fun t ↦ logLik N x (A t) (t - A t)
  have hmem (t : ℝ) (ht : 0 < t) : (A t, t - A t) ∈ domain :=
    ⟨(hA t ht).1.1, show 0 < t - A t by linarith [(hA t ht).1.2]⟩
  have hMle (t : ℝ) (ht : 0 < t) : M t ≤ logLik N x q.1 q.2 := by
    have := isMaxOn_iff.mp hmq _ (hmem t ht)
    simpa using this
  have hq' := max_root h0 hA hq hmq
  have hr' := max_root h0 hA hr hmr
  have hMq : M tq = logLik N x q.1 q.2 := by
    simp only [M]
    rw [← hq']
    congr 1
    simp [tq]
  have hMr : M tr = logLik N x q.1 q.2 := by
    have e1 : M tr = logLik N x r.1 r.2 := by
      simp only [M]
      rw [← hr']
      congr 1
      simp [tr]
    have e2 := isMaxOn_iff.mp hmq _ hr
    have e3 := isMaxOn_iff.mp hmr _ hq
    linarith
  have hAcont (t : ℝ) (ht : 0 < t) : ContinuousAt A t := by
    rw [Metric.continuousAt_iff]
    intro ε hε
    refine ⟨min ε t, lt_min hε ht, fun s hs ↦ ?_⟩
    rw [Real.dist_eq] at hs ⊢
    have hs0 : 0 < s := by
      have := (abs_lt.mp hs).1
      linarith [min_le_right ε t]
    exact (root_lipschitz h0 h1 hA ht hs0).trans_lt (hs.trans_le (min_le_left _ _))
  have hMcont : ContinuousOn M (Icc tq tr) := fun t ht ↦ by
    have ht0 : 0 < t := htq.trans_le ht.1
    exact (logLik_continuousAt x (hAcont t ht0) (continuousAt_id.sub (hAcont t ht0))
      (hA t ht0).1.1 (by simp; linarith [(hA t ht0).1.2])).continuousWithinAt
  obtain ⟨t0, ht0, hmin⟩ := isCompact_Icc.exists_isMinOn (nonempty_Icc.mpr hlt.le) hMcont
  obtain ⟨ts, hts, hmin'⟩ : ∃ ts ∈ Ioo tq tr, ∀ t ∈ Icc tq tr, M ts ≤ M t := by
    by_cases h : t0 ∈ Ioo tq tr
    · exact ⟨t0, h, fun t ht ↦ isMinOn_iff.mp hmin t ht⟩
    · have hM0 : M t0 = logLik N x q.1 q.2 := by
        rcases eq_or_lt_of_le ht0.1 with e | e
        · rw [← e]
          exact hMq
        · have : t0 = tr := by
            by_contra hne
            exact h ⟨e, lt_of_le_of_ne ht0.2 hne⟩
          rw [this]
          exact hMr
      refine ⟨(tq + tr) / 2, ⟨by linarith, by linarith⟩, fun t ht ↦ ?_⟩
      have e1 := hMle ((tq + tr) / 2) (by linarith)
      have e2 := isMinOn_iff.mp hmin t ht
      linarith
  have hts0 : 0 < ts := htq.trans hts.1
  obtain ⟨⟨has, hasts⟩, hgs⟩ := hA ts hts0
  set as := A ts with has_def
  set bs := ts - as with hbs_def
  have hbs : 0 < bs := by simp only [bs]; linarith
  have hlip (t : ℝ) (ht : 0 < t) : |A t - as| ≤ |t - ts| := root_lipschitz h0 h1 hA hts0 ht
  -- the profile minimizer is a stationary point
  have hβ : score N x as bs 0 1 = 0 := by
    by_contra hne
    rcases lt_or_gt_of_ne hne with hneg | hpos
    · have hev : ∀ᶠ p : ℝ × ℝ in 𝓝 (as, bs),
          0 < p.1 ∧ 0 < p.2 ∧ score N x p.1 p.2 0 1 < 0 :=
        (continuous_fst.continuousAt.eventually (lt_mem_nhds has)).and
          ((continuous_snd.continuousAt.eventually (lt_mem_nhds hbs)).and
            ((score_continuousAt x 0 1 has hbs).eventually (gt_mem_nhds hneg)))
      obtain ⟨ε, hε, hball⟩ := Metric.eventually_nhds_iff.mp hev
      set δ := min (ε / 3) ((tr - ts) / 2)
      have hδ : 0 < δ := lt_min (by linarith) (by linarith [hts.2])
      have hδε : δ ≤ ε / 3 := min_le_left _ _
      have hδr : δ ≤ (tr - ts) / 2 := min_le_right _ _
      set t := ts + δ with ht_def
      have ht0 : 0 < t := by linarith
      have hAt : |A t - as| ≤ δ := by
        have := hlip t ht0
        rwa [show t - ts = δ by simp [t], abs_of_pos hδ] at this
      have hin (s : ℝ) (hs : s ∈ Icc 0 δ) := hball (y := (A t + s * 0, ts - A t + s * 1))
        (ball_mem hδε hε (by simpa using hAt) (by
          have e : ts - A t + s * 1 - bs = -(A t - as) + s := by simp only [bs]; ring
          rw [e]
          have := abs_le.mp hAt
          rw [abs_le]
          constructor <;> linarith [hs.1, hs.2]))
      have key := line_lt (N := N) x (a := A t) (b := ts - A t) (u := 0) (v := 1) hδ
        (fun s hs ↦ ⟨(hin s hs).1, (hin s hs).2.1⟩)
        (fun s hs ↦ (hin s (Ioo_subset_Icc_self hs)).2.2)
      have e1 : logLik N x (A t + δ * 0) (ts - A t + δ * 1) = M t := by
        simp only [M, t]
        congr 1 <;> ring
      have hAts : A t < ts := by
        have := (hin 0 (left_mem_Icc.mpr hδ.le)).2.1
        simp at this
        linarith
      have e2 : logLik N x (A t) (ts - A t) ≤ M ts :=
        inner_le h0 hA hts0 ⟨(hA t ht0).1.1, hAts⟩
      have e3 := hmin' t ⟨by linarith [hts.1], by linarith⟩
      linarith
    · have hev : ∀ᶠ p : ℝ × ℝ in 𝓝 (as, bs),
          0 < p.1 ∧ 0 < p.2 ∧ 0 < score N x p.1 p.2 0 1 :=
        (continuous_fst.continuousAt.eventually (lt_mem_nhds has)).and
          ((continuous_snd.continuousAt.eventually (lt_mem_nhds hbs)).and
            ((score_continuousAt x 0 1 has hbs).eventually (lt_mem_nhds hpos)))
      obtain ⟨ε, hε, hball⟩ := Metric.eventually_nhds_iff.mp hev
      set δ := min (ε / 3) ((ts - tq) / 2)
      have hδ : 0 < δ := lt_min (by linarith) (by linarith [hts.1])
      have hδε : δ ≤ ε / 3 := min_le_left _ _
      have hδr : δ ≤ (ts - tq) / 2 := min_le_right _ _
      set t := ts - δ with ht_def
      have ht0 : 0 < t := by linarith
      have hAt : |A t - as| ≤ δ := by
        have := hlip t ht0
        rwa [show t - ts = -δ by simp [t], abs_neg, abs_of_pos hδ] at this
      have hin (s : ℝ) (hs : s ∈ Icc 0 δ) := hball (y := (A t + s * 0, ts - A t + s * (-1)))
        (ball_mem hδε hε (by simpa using hAt) (by
          have e : ts - A t + s * (-1) - bs = -(A t - as) - s := by simp only [bs]; ring
          rw [e]
          have := abs_le.mp hAt
          rw [abs_le]
          constructor <;> linarith [hs.1, hs.2]))
      have key := line_lt (N := N) x (a := A t) (b := ts - A t) (u := 0) (v := -1) hδ
        (fun s hs ↦ ⟨(hin s hs).1, (hin s hs).2.1⟩)
        (fun s hs ↦ by
          have h := (hin s (Ioo_subset_Icc_self hs)).2.2
          rw [score_eq]
          linarith)
      have e1 : logLik N x (A t + δ * 0) (ts - A t + δ * (-1)) = M t := by
        simp only [M, t]
        congr 1 <;> ring
      have hAts : A t < ts := by linarith [(hA t ht0).1.2]
      have e2 : logLik N x (A t) (ts - A t) ≤ M ts :=
        inner_le h0 hA hts0 ⟨(hA t ht0).1.1, hAts⟩
      have e3 := hmin' t ⟨by linarith, by linarith [hts.2]⟩
      linarith
  have hgs' : score N x as bs 1 (-1) = 0 := by
    rw [hbs_def, score_inner]
    exact hgs
  have hα : score N x as bs 1 0 = 0 := by
    have e := score_eq (N := N) x as bs 1 (-1)
    rw [hβ, hgs'] at e
    linarith
  have hsA : ∑ i, harm (x i) as = n * harm N (as + bs) := by
    rw [score_one_zero] at hα
    linarith
  have hsB : ∑ i, harm (N - x i) bs = n * harm N (as + bs) := by
    rw [score_zero_one] at hβ
    linarith
  have hcurv := hc as bs has hbs hsA hsB
  -- the stationary point is a strict local maximum, which the profile minimum forbids
  have hev : ∀ᶠ p : ℝ × ℝ in 𝓝 (as, bs), 0 < p.1 ∧ 0 < p.2 ∧
      0 < (∑ i, harm2 (x i) p.1) * (∑ i, harm2 (N - x i) p.2) -
        n * harm2 N (p.1 + p.2) * ((∑ i, harm2 (x i) p.1) + ∑ i, harm2 (N - x i) p.2) :=
    (continuous_fst.continuousAt.eventually (lt_mem_nhds has)).and
      ((continuous_snd.continuousAt.eventually (lt_mem_nhds hbs)).and
        ((margin_continuousAt (N := N) x has hbs).eventually (lt_mem_nhds (by linarith))))
  obtain ⟨ε, hε, hball⟩ := Metric.eventually_nhds_iff.mp hev
  set δ := min (ε / 3) ((tr - ts) / 2)
  have hδ : 0 < δ := lt_min (by linarith) (by linarith [hts.2])
  have hδε : δ ≤ ε / 3 := min_le_left _ _
  have hδr : δ ≤ (tr - ts) / 2 := min_le_right _ _
  set t := ts + δ with ht_def
  have ht0 : 0 < t := by linarith
  have hd1 : |A t - as| ≤ δ := by
    have := hlip t ht0
    rwa [show t - ts = δ by simp [t], abs_of_pos hδ] at this
  set d1 := A t - as with hd1_def
  set d2 := (t - A t) - bs with hd2_def
  have hsum : d1 + d2 = δ := by simp only [d1, d2, bs, t]; ring
  have hd2 : |d2| ≤ 2 * δ := by
    have := abs_le.mp hd1
    rw [abs_le]
    constructor <;> linarith
  have hin (s : ℝ) (hs : s ∈ Icc 0 1) := hball (y := (as + s * d1, bs + s * d2))
    (ball_mem hδε hε
      (by
        rw [show as + s * d1 - as = s * d1 by ring, abs_mul, abs_of_nonneg hs.1]
        nlinarith [abs_nonneg d1, hs.2])
      (by
        rw [show bs + s * d2 - bs = s * d2 by ring, abs_mul, abs_of_nonneg hs.1]
        nlinarith [abs_nonneg d2, hs.2]))
  have hpos (s : ℝ) (hs : s ∈ Icc 0 1) : 0 < as + s * d1 ∧ 0 < bs + s * d2 :=
    ⟨(hin s hs).1, (hin s hs).2.1⟩
  have hcneg (s : ℝ) (hs : s ∈ Ioo 0 1) : curv N x (as + s * d1) (bs + s * d2) d1 d2 < 0 := by
    obtain ⟨hp1, hp2, hm⟩ := hin s (Ioo_subset_Icc_self hs)
    rw [curv_eq]
    exact negdef (sum_harm2_pos h0 hp1)
      (sum_harm2_pos (x := fun i ↦ N - x i) (by obtain ⟨i, hi⟩ := h1; exact ⟨i, by omega⟩) hp2)
      (by linarith) (by rw [hsum]; exact hδ.ne')
  have key := line_lt (N := N) x (a := as) (b := bs) (u := d1) (v := d2) one_pos hpos
    (fun s hs ↦ by
      have h := score_lt (N := N) x hpos hcneg ⟨hs.1, hs.2.le⟩
      rw [score_eq x as bs d1 d2, hα, hβ] at h
      linarith)
  have e1 : logLik N x (as + 1 * d1) (bs + 1 * d2) = M t := by
    simp only [M, d1, d2]
    congr 1 <;> ring
  have e3 := hmin' t ⟨by linarith [hts.1], by linarith⟩
  have e2 : logLik N x as bs = M ts := rfl
  linarith

/-- Under the stationary curvature hypothesis, two maximizers of the fixed-size
beta-binomial likelihood with an interior count are equal. -/
theorem maximizer_unique_of_curvature {x : Fin n → ℕ} (hx : ∀ i, x i ≤ N)
    (h0 : ∃ i, 0 < x i) (h1 : ∃ i, x i < N) (hc : StationaryCurvature N x)
    {q r : ℝ × ℝ} (hq : q ∈ domain) (hr : r ∈ domain)
    (hmq : IsMaxOn (fun q : ℝ × ℝ ↦ logLik N x q.1 q.2) domain q)
    (hmr : IsMaxOn (fun q : ℝ × ℝ ↦ logLik N x q.1 q.2) domain r) : q = r := by
  have hroot : ∀ t, ∃ a, 0 < t → a ∈ Ioo 0 t ∧ gap N x a t = 0 := fun t ↦ by
    by_cases ht : 0 < t
    · obtain ⟨a, ha, hg⟩ := gap_root hx h0 h1 ht
      exact ⟨a, fun _ ↦ ⟨ha, hg⟩⟩
    · exact ⟨0, fun h ↦ (ht h).elim⟩
  choose A hA using hroot
  rcases lt_trichotomy (q.1 + q.2) (r.1 + r.2) with h | h | h
  · exact (no_two_levels h0 h1 hc hA hq hr hmq hmr h).elim
  · have e1 := max_root h0 hA hq hmq
    have e2 := max_root h0 hA hr hmr
    rw [h] at e1
    have e3 : q.1 = r.1 := e1.trans e2.symm
    exact Prod.ext e3 (by linarith)
  · exact (no_two_levels h0 h1 hc hA hr hq hmr hmq h).elim

/-- Under the stationary curvature hypothesis at a held size `N ≥ 2`, a finite
maximum of the beta-binomial likelihood is attained exactly when it is unique. -/
theorem attained_iff_existsUnique_of_curvature (hN : 2 ≤ N) (hn : 0 < n) (x : Fin n → ℕ)
    (hx : ∀ i, x i ≤ N) (hc : StationaryCurvature N x) :
    let L := fun q : ℝ × ℝ ↦ logLik N x q.1 q.2
    (∃ q ∈ domain, IsMaxOn L domain q) ↔ ∃! q, q ∈ domain ∧ IsMaxOn L domain q := by
  intro L
  constructor
  · rintro ⟨q, hq, hm⟩
    have hcrit := (D7BBinom.held_size_criterion hn x hx).1.mp ⟨q, hq, hm⟩
    obtain ⟨i, hi0, hiN⟩ : ∃ i, 0 < x i ∧ x i < N := by
      rcases hcrit with h | ⟨h, _⟩ | ⟨_, h, _⟩
      · omega
      · omega
      · exact h
    exact ⟨q, ⟨hq, hm⟩, fun r ⟨hr, hmr⟩ ↦
      maximizer_unique_of_curvature hx ⟨i, hi0⟩ ⟨i, hiN⟩ hc hr hq hmr hm⟩
  · rintro ⟨q, ⟨hq, hm⟩, _⟩
    exact ⟨q, hq, hm⟩

end UnivariateML.AE17BBinomSize

end
