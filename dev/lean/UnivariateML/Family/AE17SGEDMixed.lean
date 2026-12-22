module

public import UnivariateML.Family.AE13SGED
public import UnivariateML.Family.AE17SGEDSubunit
public import UnivariateML.Family.TwoPiece2SGED

import Mathlib.Analysis.Calculus.Deriv.Pi
import Mathlib.Tactic.ByContra
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.FunProp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-!
# Skewed generalized error: shape above one against shape one, under holds

The fitted domain has shape at least one. A likelihood at shape one has a
corner in \(x_j\) when its join sits on \(x_j\), so the smooth comparison of
`AE4SGED` does not apply to it. Here the global value is compared to each
winner one level at a time. The value of a countable family of small
parameter pieces is Lipschitz in the sample, hence differentiable almost
everywhere, and each winner touches it from below. A winner therefore has
the partial derivative of the value in every level where it has a partial
derivative at all, that is, for a shape-one winner, in every level except
the one at its join. No chart for a moving join is needed, so the argument
is the same under every hold.

At shape one the score is constant on each side of the join. Above one it is
strictly decreasing. The two agree at no more than two levels away from the
join, and four levels exclude a tie.

* `superunit_sole_winner`: under any closed holds on mean, variance and skew,
  a winner with shape above one is the only winner.
* `held_mean_skew_ae_unique`: with mean and skew held, the winner is unique.
* `held_skew_ae_class`: with skew held and mean free, the winners are one
  point with shape above one, or the weighted medians at shape one with one
  common scale.

Holds use the coordinates of `AE4SGED`: join \(c\), half widths \(a,b\),
mean, variance \(\sigma^2\) and squared skew \(k=\xi^2=b/a\). The likelihood is
`AE4SGED.logLik` with fixed positive counts on the levels.

## Deviations

Two winners of shape one with skew free are not compared here. All
statements are about samples at which a maximizer exists, and existence is
not decided here.
-/

@[expose] public section

open Set Filter MeasureTheory Real
open scoped Topology NNReal
open UnivariateML.AE4SGED (Parameter spatialScore logLik momentDomain)

namespace UnivariateML.AE17SGEDMixed

noncomputable section

private theorem touch {V f : ℝ → ℝ} {t v d : ℝ} (hV : HasDerivAt V v t)
    (hf : HasDerivAt f d t) (he : f t = V t) (hle : ∀ᶠ u in 𝓝 t, f u ≤ V u) : d = v := by
  have hm : IsLocalMin (fun u ↦ V u - f u) t :=
    hle.mono fun u hu ↦ by change V t - f t ≤ V u - f u; linarith
  linarith [hm.hasDerivAt_eq_zero (hV.fun_sub hf)]

/-- At almost every sample, all global maximizers of a locally uniformly
Lipschitz likelihood have the same partial derivative in each coordinate in
which they have one. No candidate needs to be differentiable at the sample. -/
theorem ae_winners_partial {P : Type*} [TopologicalSpace P] [SecondCountableTopology P]
    {n : ℕ} {L : P → (Fin n → ℝ) → ℝ} (hc : ∀ x, Continuous fun p ↦ L p x)
    (hL : ∀ p x, ∃ U ∈ 𝓝 p, ∃ C ∈ 𝓝 x, ∃ M : ℝ≥0, ∀ q ∈ U, LipschitzOnWith M (L q) C) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ p q, (∀ r, L r x ≤ L p x) → (∀ r, L r x ≤ L q x) →
      ∀ i d e, HasDerivAt (fun t ↦ L p (Function.update x i t)) d (x i) →
        HasDerivAt (fun t ↦ L q (Function.update x i t)) e (x i) → d = e := by
  have hb (z : P × (Fin n → ℝ)) : ∃ U ∈ 𝓝 z.1, ∃ C ∈ 𝓝 z.2, ∃ M : ℝ≥0,
      (∀ q ∈ U, LipschitzOnWith M (L q) C) ∧ ∀ y ∈ C, BddAbove ((fun q ↦ L q y) '' U) := by
    obtain ⟨U,hU,C,hC,M,hM⟩ := hL z.1 z.2
    refine ⟨U ∩ {q | L q z.2 < L z.1 z.2 + 1}, inter_mem hU
      ((hc z.2).continuousAt.eventually_lt continuousAt_const (by simp)),
      C, hC, M, fun q hq ↦ hM q hq.1, fun y hy ↦ ⟨L z.1 z.2 + 1 + M * dist y z.2, ?_⟩⟩
    rintro _ ⟨q,hq,rfl⟩
    have h := (hM q hq.1).dist_le_mul y hy z.2 (mem_of_mem_nhds hC)
    rw [Real.dist_eq] at h
    have h' : L q z.2 < L z.1 z.2 + 1 := hq.2
    change L q y ≤ _
    linarith [le_abs_self (L q y - L q z.2)]
  choose U hU C hC M hM hB using hb
  obtain ⟨s,hs,hcov⟩ := TopologicalSpace.countable_cover_nhds
    (f := fun z : P × (Fin n → ℝ) ↦ U z ×ˢ interior (C z))
    (fun z ↦ prod_mem_nhds (hU z) (interior_mem_nhds.mpr (hC z)))
  let _ : Countable s := hs.to_subtype
  let V (j k : P × (Fin n → ℝ)) (y : Fin n → ℝ) := sSup ((fun q ↦ L q y) '' (U j ∪ U k))
  have hbd (j k) {y : Fin n → ℝ} (hy : y ∈ C j ∩ C k) :
      BddAbove ((fun q ↦ L q y) '' (U j ∪ U k)) := by
    rw [image_union]
    exact (hB j y hy.1).union (hB k y hy.2)
  have hae (jk : s × s) : ∀ᵐ x : Fin n → ℝ ∂volume, x ∈ C jk.1 ∩ C jk.2 →
      DifferentiableWithinAt ℝ (V jk.1 jk.2) (C jk.1 ∩ C jk.2) x := by
    have hl : LipschitzOnWith (max (M jk.1) (M jk.2)) (V jk.1 jk.2) (C jk.1 ∩ C jk.2) := by
      apply LipschitzOnWith.of_le_add_mul
      intro y hy z hz
      have hne : (U jk.1 ∪ U jk.2 : Set P).Nonempty :=
        ⟨jk.1.val.1, Or.inl (mem_of_mem_nhds (hU jk.1))⟩
      apply csSup_le (hne.image _)
      rintro _ ⟨q,hq,rfl⟩
      have hq' : LipschitzOnWith (max (M jk.1) (M jk.2)) (L q) (C jk.1 ∩ C jk.2) := by
        rcases hq with hq | hq
        · exact ((hM _ q hq).mono inter_subset_left).weaken (le_max_left _ _)
        · exact ((hM _ q hq).mono inter_subset_right).weaken (le_max_right _ _)
      have h := hq'.dist_le_mul y hy z hz
      rw [Real.dist_eq] at h
      have h' : L q z ≤ V jk.1 jk.2 z := le_csSup (hbd _ _ hz) (mem_image_of_mem _ hq)
      change L q y ≤ _
      linarith [le_abs_self (L q y - L q z)]
    exact hl.ae_differentiableWithinAt_of_mem
  filter_upwards [ae_all_iff.mpr hae] with x hx p q hp hq i d e hd he
  have find (r : P) : ∃ j : s, r ∈ U j ∧ C j ∈ 𝓝 x := by
    obtain ⟨j,hj,hrj⟩ := mem_iUnion₂.mp (hcov.symm ▸ mem_univ (r,x))
    exact ⟨⟨j,hj⟩,hrj.1,mem_interior_iff_mem_nhds.mp hrj.2⟩
  obtain ⟨j,hpj,hxj⟩ := find p
  obtain ⟨k,hqk,hxk⟩ := find q
  have hn : C j ∩ C k ∈ 𝓝 x := inter_mem hxj hxk
  have hdiff := (hx (j,k) (mem_of_mem_nhds hn)).differentiableAt hn
  have hup : HasDerivAt (Function.update x i) (Pi.single i 1) (x i) := hasDerivAt_update x i (x i)
  have hself : Function.update x i (x i) = x := Function.update_eq_self i x
  have hV : HasDerivAt (fun t ↦ V j k (Function.update x i t))
      (fderiv ℝ (V j k) x (Pi.single i 1)) (x i) := by
    have h := hdiff.hasFDerivAt
    exact HasFDerivAt.comp_hasDerivAt (x i) (by rw [hself]; exact h) hup
  have hcont : ∀ᶠ t in 𝓝 (x i), Function.update x i t ∈ C j ∩ C k :=
    hup.continuousAt.eventually_mem (by rw [hself]; exact hn)
  have key (r : P) (hr : ∀ r', L r' x ≤ L r x) (hrU : r ∈ U j ∪ U k) (g : ℝ)
      (hg : HasDerivAt (fun t ↦ L r (Function.update x i t)) g (x i)) :
      g = fderiv ℝ (V j k) x (Pi.single i 1) := by
    refine touch hV hg ?_ (hcont.mono fun t ht ↦ le_csSup (hbd _ _ ht) (mem_image_of_mem _ hrU))
    simp only [hself]
    exact le_antisymm (le_csSup (hbd _ _ (mem_of_mem_nhds hn)) (mem_image_of_mem _ hrU))
      (csSup_le ⟨_, mem_image_of_mem _ hrU⟩ (by rintro _ ⟨r',_,rfl⟩; exact hr r'))
  exact (key p hp (Or.inl hpj) d hd).trans (key q hq (Or.inr hqk) e he).symm

/-! ### The likelihood is locally Lipschitz uniformly in the parameter -/

private theorem power_lipschitz {R Q s u v : ℝ} (hR : 1 ≤ R) (hs : 1 ≤ s) (hsQ : s ≤ Q)
    (hu : u ∈ Icc 0 R) (hv : v ∈ Icc 0 R) : |u^s - v^s| ≤ Q*R^Q*|u-v| := by
  have h := Convex.norm_image_sub_le_of_norm_hasDerivWithin_le (𝕜 := ℝ)
    (f := fun t : ℝ ↦ t^s) (f' := fun t ↦ s*t^(s-1)) (C := Q*R^Q) (s := Icc 0 R)
    (fun t _ ↦ (hasDerivAt_rpow_const (Or.inr hs)).hasDerivWithinAt)
    (fun t ht ↦ by
      have h0 : 0 ≤ s*t^(s-1) := mul_nonneg (by linarith) (rpow_nonneg ht.1 _)
      rw [Real.norm_of_nonneg h0]
      apply mul_le_mul hsQ _ (rpow_nonneg ht.1 _) (by linarith)
      exact (rpow_le_rpow ht.1 ht.2 (by linarith)).trans
        (rpow_le_rpow_of_exponent_le hR (by linarith)))
    (convex_Icc 0 R) hv hu
  simpa only [Real.norm_eq_abs] using h

private theorem abs_max_sub (u v : ℝ) : |max u 0 - max v 0| ≤ |u-v| := by
  simpa using abs_max_sub_max_le_abs u v 0

private theorem side_lipschitz {R Q s u v a A : ℝ} (hR : 1 ≤ R) (hs : 1 ≤ s) (hsQ : s ≤ Q)
    (ha : 0 < a) (hA : 1 / a ≤ A) (hu : |u| * A ≤ R) (hv : |v| * A ≤ R) :
    |(max u 0/a)^s - (max v 0/a)^s| ≤ Q*R^Q*(A*|u-v|) := by
  have hmem {t : ℝ} (ht : |t| * A ≤ R) : max t 0/a ∈ Icc 0 R := by
    refine ⟨div_nonneg (le_max_right _ _) ha.le, le_trans ?_ ht⟩
    rw [div_eq_mul_one_div]
    exact mul_le_mul (max_le (le_abs_self _) (abs_nonneg _)) hA (one_div_pos.mpr ha).le
      (abs_nonneg _)
  refine (power_lipschitz hR hs hsQ (hmem hu) (hmem hv)).trans ?_
  apply mul_le_mul_of_nonneg_left _
    (mul_nonneg (by linarith) (rpow_nonneg (by linarith) _))
  rw [← sub_div, abs_div, abs_of_pos ha, div_eq_mul_one_div, mul_comm]
  exact mul_le_mul hA (abs_max_sub u v) (abs_nonneg _) ((one_div_pos.mpr ha).le.trans hA)

private theorem logLik_lipschitz {n : ℕ} (w : Fin n → ℕ) (p₀ : Parameter)
    (ha : 0 < p₀.2.2.1) (hb : 0 < p₀.2.2.2) (x₀ : Fin n → ℝ) :
    ∃ U ∈ 𝓝 p₀, ∃ C ∈ 𝓝 x₀, ∃ M : ℝ≥0, ∀ q ∈ U, 1 ≤ q.1 → LipschitzOnWith M (logLik w q) C := by
  let A := 2/p₀.2.2.1 + 2/p₀.2.2.2
  let R := 1 + (|p₀.2.1| + ‖x₀‖ + 2)*A
  let Q := p₀.1 + 1
  have hA : 0 < A := by unfold A; positivity
  have hR : 1 ≤ R := by unfold R; linarith [show 0 ≤ (|p₀.2.1| + ‖x₀‖ + 2)*A by positivity]
  let U : Set Parameter := {q | q.1 < Q} ∩ ({q | |q.2.1| < |p₀.2.1| + 1} ∩
    ({q | p₀.2.2.1/2 < q.2.2.1} ∩ {q | p₀.2.2.2/2 < q.2.2.2}))
  have hU : U ∈ 𝓝 p₀ := by
    have ho : IsOpen U := (isOpen_lt (by fun_prop) (by fun_prop)).inter
      ((isOpen_lt (by fun_prop) (by fun_prop)).inter
        ((isOpen_lt (by fun_prop) (by fun_prop)).inter (isOpen_lt (by fun_prop) (by fun_prop))))
    exact ho.mem_nhds ⟨by simp [Q], by simp, by simp [ha], by simp [hb]⟩
  let B := (|Q|)*R^Q*(2*A)
  have hB : 0 ≤ B := by unfold B; positivity
  let W := ∑ i, (w i : ℝ)*B
  have hW : 0 ≤ W := Finset.sum_nonneg fun i _ ↦ by positivity
  refine ⟨U,hU,Metric.closedBall x₀ 1,Metric.closedBall_mem_nhds _ one_pos,W.toNNReal,?_⟩
  intro q hq hq1
  apply LipschitzOnWith.of_dist_le_mul
  intro x hx y hy
  rw [coe_toNNReal _ hW, Real.dist_eq]
  have hq2 : |q.2.1| < |p₀.2.1| + 1 := hq.2.1
  have hqa : p₀.2.2.1/2 < q.2.2.1 := hq.2.2.1
  have hqb : p₀.2.2.2/2 < q.2.2.2 := hq.2.2.2
  have hqa' := (half_pos ha).trans hqa
  have hqb' := (half_pos hb).trans hqb
  have hAa : 1/q.2.2.1 ≤ A := by
    have h := one_div_le_one_div_of_le (half_pos ha) hqa.le
    rw [one_div_div] at h
    unfold A
    linarith [show 0 < 2/p₀.2.2.2 by positivity]
  have hAb : 1/q.2.2.2 ≤ A := by
    have h := one_div_le_one_div_of_le (half_pos hb) hqb.le
    rw [one_div_div] at h
    unfold A
    linarith [show 0 < 2/p₀.2.2.1 by positivity]
  have hres {z : Fin n → ℝ} (hz : z ∈ Metric.closedBall x₀ 1) (i : Fin n) :
      |q.2.1 - z i| * A ≤ R := by
    have h₁ : ‖z‖ ≤ ‖x₀‖ + 1 := by
      have := norm_le_norm_add_norm_sub' z x₀
      rw [mem_closedBall_iff_norm] at hz
      linarith
    have h₂ : |z i| ≤ ‖z‖ := norm_le_pi_norm z i
    have h₃ := abs_sub q.2.1 (z i)
    unfold R
    nlinarith
  have hterm (i : Fin n) :
      |((max (q.2.1-x i) 0/q.2.2.1)^q.1 + (max (x i-q.2.1) 0/q.2.2.2)^q.1) -
        ((max (q.2.1-y i) 0/q.2.2.1)^q.1 + (max (y i-q.2.1) 0/q.2.2.2)^q.1)| ≤ B * dist x y := by
    have hd : |x i - y i| ≤ dist x y := by
      rw [← Real.dist_eq]; exact dist_le_pi_dist x y i
    have h₁ := side_lipschitz hR hq1 (hq.1 : q.1 < Q).le hqa' hAa (hres hx i) (hres hy i)
    have h₂ := side_lipschitz hR hq1 (hq.1 : q.1 < Q).le hqb' hAb
      (by rw [abs_sub_comm]; exact hres hx i) (by rw [abs_sub_comm]; exact hres hy i)
    rw [show q.2.1-x i-(q.2.1-y i) = -(x i-y i) by ring, abs_neg] at h₁
    rw [show x i-q.2.1-(y i-q.2.1) = x i-y i by ring] at h₂
    have hQ : Q ≤ |Q| := le_abs_self Q
    have hRQ : 0 ≤ R^Q := rpow_nonneg (by linarith) _
    have hup : Q*R^Q*(A*|x i-y i|) ≤ (|Q|)*R^Q*(A*dist x y) := by gcongr
    calc
      _ = |((max (q.2.1-x i) 0/q.2.2.1)^q.1 - (max (q.2.1-y i) 0/q.2.2.1)^q.1) +
          ((max (x i-q.2.1) 0/q.2.2.2)^q.1 - (max (y i-q.2.1) 0/q.2.2.2)^q.1)| := by ring_nf
      _ ≤ _ := (abs_add_le _ _).trans (by unfold B; linarith)
  unfold logLik W
  rw [← Finset.sum_sub_distrib, Finset.sum_mul]
  refine (Finset.abs_sum_le_sum_abs _ _).trans (Finset.sum_le_sum fun i _ ↦ ?_)
  rw [← mul_sub, abs_mul, abs_of_nonneg (Nat.cast_nonneg (w i)), mul_assoc]
  apply mul_le_mul_of_nonneg_left _ (Nat.cast_nonneg _)
  rw [sub_sub_sub_cancel_left, abs_sub_comm]
  exact hterm i

private theorem logLik_continuous {n : ℕ} (w : Fin n → ℕ) (x : Fin n → ℝ) (A : Set Parameter)
    (hA : ∀ p ∈ A, 1 ≤ p.1 ∧ 0 < p.2.2.1 ∧ 0 < p.2.2.2) :
    Continuous fun p : A ↦ logLik w p.val x := by
  have hp (p : A) : 0 < p.val.1 := zero_lt_one.trans_le (hA _ p.property).1
  have ha (p : A) : 0 < p.val.2.2.1 := (hA _ p.property).2.1
  have hb (p : A) : 0 < p.val.2.2.2 := (hA _ p.property).2.2
  have hP : Continuous fun p : A ↦ p.val.1 := by fun_prop
  have hac : Continuous fun p : A ↦ p.val.2.2.1 := by fun_prop
  have hbc : Continuous fun p : A ↦ p.val.2.2.2 := by fun_prop
  have hG : Continuous fun p : A ↦ 1+1/p.val.1 :=
    continuous_const.add (continuous_const.div hP fun p ↦ (hp p).ne')
  have hpos (p : A) : 0 < 1+1/p.val.1 := add_pos one_pos (one_div_pos.mpr (hp p))
  have hγ : Continuous fun p : A ↦ Gamma (1+1/p.val.1) := by
    rw [continuous_iff_continuousAt]
    intro p
    exact ContinuousAt.comp (g := Gamma) (differentiableAt_Gamma (fun m ↦ by
      have hm : 0 ≤ (m : ℝ) := Nat.cast_nonneg m
      linarith [hpos p])).continuousAt hG.continuousAt
  unfold logLik
  apply continuous_finsetSum Finset.univ
  intro i _
  have hd := ((hac.add hbc).log (fun p ↦ (add_pos (ha p) (hb p)).ne')).neg
  have hg := hγ.log (fun p ↦ (Gamma_pos_of_pos (hpos p)).ne')
  have hl := (Continuous.div (by fun_prop : Continuous fun p : A ↦ max (p.val.2.1-x i) 0) hac
    (fun p ↦ (ha p).ne')).rpow hP (fun p ↦ Or.inr (hp p))
  have hr := (Continuous.div (by fun_prop : Continuous fun p : A ↦ max (x i-p.val.2.1) 0) hbc
    (fun p ↦ (hb p).ne')).rpow hP (fun p ↦ Or.inr (hp p))
  exact ((hd.sub hg).sub (hl.add hr)).const_mul (w i : ℝ)

/-! ### Partial derivatives in one level -/

private theorem partial_logLik {n : ℕ} (w : Fin n → ℕ) (p : Parameter) (x : Fin n → ℝ)
    (i : Fin n) {d : ℝ}
    (h : HasDerivAt (fun t ↦ -log (p.2.2.1 + p.2.2.2) - log (Gamma (1 + 1 / p.1)) -
      ((max (p.2.1 - t) 0 / p.2.2.1) ^ p.1 + (max (t - p.2.1) 0 / p.2.2.2) ^ p.1)) d (x i)) :
    HasDerivAt (fun t ↦ logLik w p (Function.update x i t)) ((w i : ℝ)*d) (x i) := by
  classical
  have hs := HasDerivAt.fun_sum (u := Finset.univ) (x := x i)
    (A := fun (j : Fin n) (t : ℝ) ↦ (w j : ℝ) *
      (-log (p.2.2.1+p.2.2.2) - log (Gamma (1+1/p.1)) -
        ((max (p.2.1-Function.update x i t j) 0 / p.2.2.1) ^ p.1 +
          (max (Function.update x i t j-p.2.1) 0 / p.2.2.2) ^ p.1)))
    (A' := fun j ↦ if j = i then (w i : ℝ)*d else 0) (fun j _ ↦ by
      by_cases hj : j = i
      · subst hj
        simpa only [Function.update_self, ite_true] using h.const_mul (w j : ℝ)
      · simp only [Function.update_of_ne hj, ite_eq_right hj]
        exact hasDerivAt_const _ _)
  simp only [Finset.sum_ite_eq', Finset.mem_univ, ite_true] at hs
  exact hs

private theorem max_rpow_deriv {p : ℝ} (hp : 1 < p) (x : ℝ) :
    HasDerivAt (fun t : ℝ ↦ (max t 0)^p) (p*(max x 0)^(p-1)) x := by
  have hz : (0 : ℝ)^(p-1) = 0 := zero_rpow (sub_ne_zero.mpr hp.ne')
  have hz' : (0 : ℝ)^p = 0 := zero_rpow (zero_lt_one.trans hp).ne'
  have h (t : ℝ) := hasDerivAt_rpow_const (x := t) (Or.inr hp.le)
  rcases lt_trichotomy x 0 with hx | rfl | hx
  · rw [max_eq_right hx.le, hz, mul_zero]
    apply (hasDerivAt_const x (0 : ℝ)).congr_of_eventuallyEq
    filter_upwards [Iio_mem_nhds hx] with t ht
    simp [max_eq_right ht.le,hz']
  · simp only [max_self, hz, mul_zero]
    have h₀ : HasDerivWithinAt (fun t : ℝ ↦ (max t 0)^p) 0 (Ici 0) 0 := by
      have h' : HasDerivAt (fun t : ℝ ↦ t^p) 0 0 := by simpa only [hz, mul_zero] using h 0
      apply h'.hasDerivWithinAt.congr_of_mem _ (by simp)
      intro t ht
      rw [max_eq_left ht]
    have h₁ : HasDerivWithinAt (fun t : ℝ ↦ (max t 0)^p) 0 (Iic 0) 0 := by
      apply (hasDerivAt_const 0 (0 : ℝ)).hasDerivWithinAt.congr_of_mem _ (by simp)
      intro t ht
      simp [max_eq_right ht,hz']
    exact (h₀.union h₁).hasDerivAt (by simp)
  · rw [max_eq_left hx.le]
    apply (h x).congr_of_eventuallyEq
    filter_upwards [Ioi_mem_nhds hx] with t ht
    rw [max_eq_left ht.le]

private theorem superunit_term {p : Parameter}
    (hp : 1 < p.1 ∧ 0 < p.2.2.1 ∧ 0 < p.2.2.2) (t : ℝ) :
    HasDerivAt (fun y ↦ -log (p.2.2.1+p.2.2.2) - log (Gamma (1+1/p.1)) -
      ((max (p.2.1-y) 0 / p.2.2.1) ^ p.1 + (max (y-p.2.1) 0 / p.2.2.2) ^ p.1))
      (spatialScore p t) t := by
  have hl := ((max_rpow_deriv hp.1 (p.2.1-t)).div_const (p.2.2.1 ^ p.1)).comp t
    ((hasDerivAt_id t).const_sub p.2.1)
  have hr := ((max_rpow_deriv hp.1 (t-p.2.1)).div_const (p.2.2.2 ^ p.1)).comp t
    ((hasDerivAt_id t).sub_const p.2.1)
  convert (hl.add hr).const_sub (-log (p.2.2.1+p.2.2.2) - log (Gamma (1+1/p.1))) using 1
  · ext y
    simp only [Function.comp_def, div_rpow (le_max_right _ _) hp.2.1.le,
      div_rpow (le_max_right _ _) hp.2.2.le]
    rfl
  · unfold spatialScore
    simp only [mul_neg, mul_one, neg_add_rev, neg_neg]
    ring

private theorem unit_term {p : Parameter} (hp : p.1 = 1) {t : ℝ} (ht : t ≠ p.2.1) :
    HasDerivAt (fun y ↦ -log (p.2.2.1+p.2.2.2) - log (Gamma (1+1/p.1)) -
      ((max (p.2.1-y) 0 / p.2.2.1) ^ p.1 + (max (y-p.2.1) 0 / p.2.2.2) ^ p.1))
      (if t < p.2.1 then 1/p.2.2.1 else -(1/p.2.2.2)) t := by
  simp only [hp, rpow_one]
  rcases lt_or_gt_of_ne ht with h | h
  · rw [ite_eq_left h]
    have hd := (((hasDerivAt_id t).const_sub p.2.1).div_const p.2.2.1).const_sub
      (-log (p.2.2.1+p.2.2.2) - log (Gamma (1+1/(1:ℝ))))
    refine (hd.congr_deriv (by ring)).congr_of_eventuallyEq ?_
    filter_upwards [Iio_mem_nhds h] with y hy
    have hy' : y < p.2.1 := hy
    simp [max_eq_left (sub_nonneg.mpr hy'.le), max_eq_right (sub_nonpos.mpr hy'.le)]
  · rw [ite_eq_right h.not_gt]
    have hd := (((hasDerivAt_id t).sub_const p.2.1).div_const p.2.2.2).const_sub
      (-log (p.2.2.1+p.2.2.2) - log (Gamma (1+1/(1:ℝ))))
    refine (hd.congr_deriv (by ring)).congr_of_eventuallyEq ?_
    filter_upwards [Ioi_mem_nhds h] with y hy
    have hy' : p.2.1 < y := hy
    simp [max_eq_left (sub_nonneg.mpr hy'.le), max_eq_right (sub_nonpos.mpr hy'.le)]

private theorem score_injective {p : Parameter}
    (hp : 1 < p.1 ∧ 0 < p.2.2.1 ∧ 0 < p.2.2.2) : Function.Injective (spatialScore p) := by
  have h := AE13Power.strictAnti_joined_score (c := p.2.1) (p := p.1)
    (div_pos (zero_lt_one.trans hp.1) (rpow_pos_of_pos hp.2.1 p.1))
    (div_pos (zero_lt_one.trans hp.1) (rpow_pos_of_pos hp.2.2 p.1)) hp.1
  have he : spatialScore p = fun x : ℝ ↦
      p.1/p.2.2.1^p.1 * (max (p.2.1-x) 0) ^ (p.1-1) -
        p.1/p.2.2.2^p.1 * (max (x-p.2.1) 0) ^ (p.1-1) := by
    ext t
    unfold spatialScore
    ring
  exact he ▸ h.injective

/-- On any set of positive-width parameters with shape at least one, whatever
the holds, a global maximizer with shape above one excludes every global
maximizer of shape one, at almost every sample with four levels. -/
theorem superunit_excludes_unit {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 4 ≤ n)
    (A : Set Parameter) (hA : ∀ p ∈ A, 1 ≤ p.1 ∧ 0 < p.2.2.1 ∧ 0 < p.2.2.2) :
    ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ∀ p ∈ A, ∀ q ∈ A, IsMaxOn (fun r ↦ logLik w r x) A p →
        IsMaxOn (fun r ↦ logLik w r x) A q → 1 < p.1 → q.1 ≠ 1 := by
  have h := ae_winners_partial (P := A) (L := fun p x ↦ logLik w p.val x)
    (fun x ↦ logLik_continuous w x A hA) (fun p x ↦ by
      obtain ⟨U,hU,C,hC,M,hM⟩ := logLik_lipschitz w p.val (hA _ p.property).2.1
        (hA _ p.property).2.2 x
      exact ⟨Subtype.val ⁻¹' U, continuous_subtype_val.continuousAt hU, C, hC, M,
        fun q hq ↦ hM q.val hq (hA _ q.property).1⟩)
  filter_upwards [h] with x hx hi p hp q hq hmp hmq hp1 hq1
  have hp' : 1 < p.1 ∧ 0 < p.2.2.1 ∧ 0 < p.2.2.2 := ⟨hp1,(hA p hp).2⟩
  have heq (i : Fin n) (hc : x i ≠ q.2.1) :
      spatialScore p (x i) = if x i < q.2.1 then 1/q.2.2.1 else -(1/q.2.2.2) :=
    mul_left_cancel₀ (by exact_mod_cast (hw i).ne' : (w i : ℝ) ≠ 0)
      (hx ⟨p,hp⟩ ⟨q,hq⟩ (fun r ↦ hmp r.property) (fun r ↦ hmq r.property) i _ _
        (partial_logLik w p x i (superunit_term hp' (x i)))
        (partial_logLik w q x i (unit_term hq1 hc)))
  obtain ⟨j,hj⟩ : ∃ j : Fin n, ∀ i ≠ j, x i ≠ q.2.1 := by
    by_cases hc : ∃ j, x j = q.2.1
    · obtain ⟨j,hj⟩ := hc
      exact ⟨j,fun i hij he ↦ hij (hi (he.trans hj.symm))⟩
    · exact ⟨⟨0,by omega⟩,fun i _ he ↦ hc ⟨i,he⟩⟩
  obtain ⟨i,hij,hne⟩ := AE13Power.differs_off_contact hn hi (score_injective hp')
    (fun i ↦ if x i < q.2.1 then 1/q.2.2.1 else -(1/q.2.2.2)) j (1/q.2.2.1) (-(1/q.2.2.2))
    (fun i _ ↦ by split <;> simp)
  exact hne (heq i (hj i hij))

/-! ### The fitted domain with holds -/

/-- The fitted SGED domain: shape at least one, positive half widths, and
restrictions on the mean, the variance and the squared skew \(b/a=\xi^2\).
Use a singleton for a hold and `univ` for a free coefficient. The part with
shape above one is `AE4SGED.momentDomain univ M V K`. -/
def fittedDomain (M V K : Set ℝ) : Set Parameter :=
  {p | 1 ≤ p.1 ∧ 0 < p.2.2.1 ∧ 0 < p.2.2.2 ∧
    p.2.1 + (Gamma (2/p.1)/Gamma (1/p.1))*(p.2.2.2-p.2.2.1) ∈ M ∧
    (Gamma (3/p.1)/Gamma (1/p.1))*(p.2.2.1^2-p.2.2.1*p.2.2.2+p.2.2.2^2) -
      ((Gamma (2/p.1)/Gamma (1/p.1))*(p.2.2.2-p.2.2.1))^2 ∈ V ∧
    p.2.2.2/p.2.2.1 ∈ K}

/-- All global maximizers of the weighted log likelihood on the fitted domain. -/
def maximizers {n : ℕ} (w : Fin n → ℕ) (M V K : Set ℝ) (x : Fin n → ℝ) : Set Parameter :=
  {p ∈ fittedDomain M V K | IsMaxOn (fun r ↦ logLik w r x) (fittedDomain M V K) p}

/-- The superunit domain of `AE4SGED` is the part of the fitted domain with
shape above one. -/
theorem momentDomain_eq (M V K : Set ℝ) :
    momentDomain univ M V K = {p ∈ fittedDomain M V K | 1 < p.1} := by
  ext p
  constructor
  · rintro ⟨h,ha,hb,_,hr⟩
    exact ⟨⟨h.le,ha,hb,hr⟩,h⟩
  · rintro ⟨⟨_,ha,hb,hr⟩,h⟩
    exact ⟨h,ha,hb,mem_univ _,hr⟩

/-- The fitted domain is the SGED domain of `AE17SGEDSubunit` with shape
restricted to at least one. -/
theorem fittedDomain_eq (M V K : Set ℝ) :
    fittedDomain M V K = AE17SGEDSubunit.domain (Ici 1) M V K := by
  ext p
  constructor
  · rintro ⟨h,ha,hb,hr⟩
    exact ⟨zero_lt_one.trans_le h,ha,hb,h,hr⟩
  · rintro ⟨_,ha,hb,h,hr⟩
    exact ⟨h,ha,hb,hr⟩

private theorem ae_injective (n : ℕ) : ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x := by
  have h (i j : Fin n) : ∀ᵐ x : Fin n → ℝ ∂volume, i ≠ j → x i ≠ x j := by
    by_cases hij : i = j
    · exact Filter.Eventually.of_forall fun _ h ↦ (h hij).elim
    · let L : (Fin n → ℝ) →L[ℝ] ℝ :=
        (ContinuousLinearMap.proj (R := ℝ) (φ := fun _ : Fin n ↦ ℝ) i) -
          ContinuousLinearMap.proj j
      let K : Submodule ℝ (Fin n → ℝ) := LinearMap.ker L.toLinearMap
      have hK : K ≠ ⊤ := by
        intro h
        have he : Pi.single i (1 : ℝ) ∈ K := h ▸ Submodule.mem_top
        change L (Pi.single i 1) = 0 at he
        simp [L,Ne.symm (show i ≠ j from hij)] at he
      have hne : ∀ᵐ x : Fin n → ℝ ∂volume, x i ≠ x j := by
        rw [ae_iff, show {x : Fin n → ℝ | ¬ x i ≠ x j} = (K : Set _) by
          ext x
          simp [K,L,sub_eq_zero]]
        exact Measure.addHaar_submodule volume K hK
      exact hne.mono fun _ h _ ↦ h
  filter_upwards [eventually_all.mpr (fun i ↦ eventually_all.mpr (h i))] with x hx i j he
  by_contra hij
  exact hx i j hij he

/-- Under any closed holds on mean, variance and skew, at almost every
sample with at least four levels and any fixed positive counts, a global
maximizer with shape above one is the only global maximizer over the whole
fitted domain. -/
theorem superunit_sole_winner {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 4 ≤ n)
    (M V K : Set ℝ) (hM : IsClosed M) (hV : IsClosed V) (hK : IsClosed K) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ p ∈ maximizers w M V K x, 1 < p.1 →
      maximizers w M V K x = {p} := by
  filter_upwards [ae_injective n, AE4SGED.superunit_ae_unique_with_holds w hw hn M V K hM hV hK,
    superunit_excludes_unit w hw hn (fittedDomain M V K) (fun _ h ↦ ⟨h.1,h.2.1,h.2.2.1⟩)]
    with x hi hsup hmix p hp hp1
  refine Subset.antisymm (fun q hq ↦ ?_) (singleton_subset_iff.mpr hp)
  have hq1 := lt_of_le_of_ne hq.1.1 (hmix hi p hp.1 q hq.1 hp.2 hq.2 hp1).symm
  rw [momentDomain_eq] at hsup
  exact hsup hi q ⟨hq.1,hq1⟩ p ⟨hp.1,hp1⟩ (hq.2.of_subset (sep_subset _ _))
    (hp.2.of_subset (sep_subset _ _))

/-! ### Shape-one maximizers with skew held -/

private theorem unit_penalty {a b : ℝ} (ha : 0 < a) (hb : 0 < b) (r : ℝ) :
    TwoPieceSGED.powerPenalty 1 (a/(a+b)) (r/(a+b)) = max (-r) 0/a + max r 0/b := by
  have hS : 0 < a+b := add_pos ha hb
  have h1 : 1-a/(a+b) = b/(a+b) := by field_simp; ring
  unfold TwoPieceSGED.powerPenalty
  rw [rpow_one, h1]
  rcases lt_or_ge r 0 with h | h
  · rw [ite_eq_left (div_neg_of_neg_of_pos h hS), abs_div, abs_of_neg h, abs_of_pos hS,
      max_eq_left (neg_nonneg.mpr h.le), max_eq_right h.le]
    field_simp
    simp
  · rw [ite_eq_right (div_nonneg h hS.le).not_gt, abs_div, abs_of_nonneg h, abs_of_pos hS,
      max_eq_right (neg_nonpos.mpr h), max_eq_left h]
    field_simp
    simp

private theorem unit_height {n : ℕ} (w : Fin n → ℕ) (x : Fin n → ℝ) {a b : ℝ}
    (ha : 0 < a) (hb : 0 < b) (c : ℝ) :
    logLik w (1,c,a,b) x =
      TwoPieceSGED.fixedSkewLogLik (AE5Lomax.expanded w x) 1 (a/(a+b)) (c,a+b) -
        (Fintype.card (Σ i, Fin (w i)) : ℝ) * log (Gamma (1+1/(1:ℝ))) := by
  unfold logLik TwoPieceSGED.fixedSkewLogLik LocationScale.logLik
  simp only [rpow_one, unit_penalty ha hb, neg_sub]
  rw [← AE6Counts.sum_expanded w x (fun y ↦ -log (a+b) - log (Gamma (1+1/(1:ℝ))) -
    (max (c-y) 0/a + max (y-c) 0/b))]
  simp only [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
    nsmul_eq_mul]
  ring

/-- The weighted medians of the levels `x` with counts `w` at quantile level
\(1/(1+k)\): the counts strictly below do not exceed that share of the total,
and the counts at or below reach it. This is a point or a closed gap. -/
def medianSet {n : ℕ} (w : Fin n → ℕ) (k : ℝ) (x : Fin n → ℝ) : Set ℝ :=
  {c | ∑ i with x i < c, (w i : ℝ) ≤ (∑ i, (w i : ℝ))/(1+k) ∧
    (∑ i, (w i : ℝ))/(1+k) ≤ ∑ i with x i ≤ c, (w i : ℝ)}

private theorem count_expanded {n : ℕ} (w : Fin n → ℕ) (x : Fin n → ℝ) (P : ℝ → Prop)
    [DecidablePred P] :
    ((Finset.univ.filter fun j ↦ P (AE5Lomax.expanded w x j)).card : ℝ) =
      ∑ i with P (x i), (w i : ℝ) := by
  have h := AE6Counts.sum_expanded w x (fun y ↦ if P y then (1:ℝ) else 0)
  simpa only [Finset.sum_boole, mul_ite, mul_one, mul_zero, ← Finset.sum_filter] using h

private theorem medianSet_eq {n : ℕ} (w : Fin n → ℕ) (k : ℝ) (x : Fin n → ℝ) :
    {c | ((Finset.univ.filter fun j ↦ AE5Lomax.expanded w x j < c).card : ℝ) ≤
        (Fintype.card (Σ i, Fin (w i)) : ℝ) * (1/(1+k)) ∧
      (Fintype.card (Σ i, Fin (w i)) : ℝ) * (1/(1+k)) ≤
        ((Finset.univ.filter fun j ↦ AE5Lomax.expanded w x j ≤ c).card : ℝ)} =
      medianSet w k x := by
  have hN : (Fintype.card (Σ i, Fin (w i)) : ℝ) = ∑ i, (w i : ℝ) := by simp
  ext c
  simp only [medianSet, mem_ofPred_eq, count_expanded w x (· < c), count_expanded w x (· ≤ c), hN,
    mul_one_div]

private theorem share {a b k : ℝ} (ha : 0 < a) (hk : 0 < k) (hb : b / a = k) :
    b = k*a ∧ a/(a+b) = 1/(1+k) := by
  have h : b = k*a := (div_eq_iff ha.ne').mp hb
  refine ⟨h,?_⟩
  rw [h]
  field_simp

private theorem unit_variance (a b : ℝ) :
    (Gamma (3/(1:ℝ))/Gamma (1/(1:ℝ)))*(a^2-a*b+b^2) -
      ((Gamma (2/(1:ℝ))/Gamma (1/(1:ℝ)))*(b-a))^2 = a^2+b^2 := by
  have h3 : Gamma (3:ℝ) = 2 := by
    rw [show (3:ℝ) = (2:ℕ)+1 by norm_num, Gamma_nat_eq_factorial]; norm_num
  simp only [div_one, h3, Gamma_two, Gamma_one]
  ring

private theorem unit_widths_of_variance {M : Set ℝ} {v k : ℝ} (hk : 0 < k) {p q : Parameter}
    (hp : p ∈ fittedDomain M {v} {k}) (hq : q ∈ fittedDomain M {v} {k})
    (hp1 : p.1 = 1) (hq1 : q.1 = 1) : q.2.2 = p.2.2 := by
  obtain ⟨_,ha,_,_,hv,hs⟩ := hp
  obtain ⟨_,ha',_,_,hv',hs'⟩ := hq
  rw [hp1, mem_singleton_iff, unit_variance] at hv
  rw [hq1, mem_singleton_iff, unit_variance] at hv'
  have h := (share ha hk hs).1
  have h' := (share ha' hk hs').1
  have he : (1+k^2)*q.2.2.1^2 = (1+k^2)*p.2.2.1^2 := by
    rw [h] at hv; rw [h'] at hv'; linarith
  have h2 := (pow_left_inj₀ ha'.le ha.le two_ne_zero).mp
    (mul_left_cancel₀ (by positivity : 1+k^2 ≠ 0) he)
  exact Prod.ext h2 (by rw [h,h',h2])

private theorem unit_widths_of_total {k a b a' b' : ℝ} (hk : 0 < k) (hb : b = k * a)
    (hb' : b' = k * a') (h : a' + b' = a + b) : a' = a ∧ b' = b := by
  have he : (1+k)*a' = (1+k)*a := by rw [hb,hb'] at h; linarith
  have := mul_left_cancel₀ (by positivity : 1+k ≠ 0) he
  exact ⟨this, by rw [hb,hb',this]⟩

/-- With squared skew held at `k` and the mean free, and the variance free
or held, at every sample: if one global maximizer has shape one, then the
global maximizers of shape one are exactly the weighted medians, all with
the same half widths. -/
theorem unit_class {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) {k : ℝ}
    (hk : 0 < k) (V : Set ℝ) (hV : V = univ ∨ ∃ v, V = {v}) (x : Fin n → ℝ) {p : Parameter}
    (hp : p ∈ maximizers w univ V {k} x) (hp1 : p.1 = 1) :
    {q ∈ maximizers w univ V {k} x | q.1 = 1} =
      {q | q.1 = 1 ∧ q.2.1 ∈ medianSet w k x ∧ q.2.2 = p.2.2} := by
  have hN := AE6Counts.expanded_card_pos hw hn
  have hw0 : 1/(1+k) ∈ Ioo (0:ℝ) 1 := ⟨by positivity,(div_lt_one (by positivity)).mpr (by linarith)⟩
  let Y := AE5Lomax.expanded w x
  let f := TwoPieceSGED.fixedSkewLogLik Y 1 (1/(1+k))
  let G := (Fintype.card (Σ i, Fin (w i)) : ℝ) * log (Gamma (1+1/(1:ℝ)))
  have height {q : Parameter} (hq : q ∈ fittedDomain univ V {k}) (hq1 : q.1 = 1) :
      logLik w q x = f (q.2.1,q.2.2.1+q.2.2.2) - G := by
    have h := unit_height w x hq.2.1 hq.2.2.1 q.2.1
    rw [(share hq.2.1 hk hq.2.2.2.2.2).2] at h
    rw [← h, ← hq1]
  have lift {q : Parameter} (hq : q ∈ fittedDomain univ V {k}) (hq1 : q.1 = 1)
      (he : f (q.2.1,q.2.2.1+q.2.2.2) = f (p.2.1,p.2.2.1+p.2.2.2)) :
      q ∈ maximizers w univ V {k} x := by
    refine ⟨hq,fun r hr ↦ (hp.2 hr).trans (le_of_eq ?_)⟩
    change logLik w p x = logLik w q x
    rw [height hp.1 hp1, height hq hq1, he]
  have move (c : ℝ) : ((1 : ℝ),c,p.2.2) ∈ fittedDomain univ V {k} := by
    obtain ⟨_,ha,hb,_,hv,hs⟩ := hp.1
    exact ⟨le_rfl,ha,hb,mem_univ _,hp1 ▸ hv,hs⟩
  have hsp := share hp.1.2.1 hk hp.1.2.2.2.2.2
  have hSp : 0 < p.2.2.1+p.2.2.2 := add_pos hp.1.2.1 hp.1.2.2.1
  rcases hV with rfl | ⟨v,rfl⟩
  · let D := {cs ∈ LocationScale.domain | IsMaxOn f LocationScale.domain cs}
    have toD {q : Parameter} (hq : q ∈ maximizers w univ univ {k} x) (hq1 : q.1 = 1) :
        (q.2.1,q.2.2.1+q.2.2.2) ∈ D := by
      refine ⟨⟨mem_univ _,add_pos hq.1.2.1 hq.1.2.2.1⟩,fun cs hcs ↦ ?_⟩
      have hS : 0 < cs.2 := hcs.2
      have hr : ((1 : ℝ),cs.1,cs.2/(1+k),k*(cs.2/(1+k))) ∈ fittedDomain univ univ {k} := by
        have : 0 < cs.2/(1+k) := by positivity
        exact ⟨le_rfl,this,mul_pos hk this,mem_univ _,mem_univ _,mul_div_cancel_right₀ _ this.ne'⟩
      have h : logLik w _ x ≤ logLik w q x := hq.2 hr
      rw [height hr rfl, height hq.1 hq1] at h
      have he : cs.2/(1+k)+k*(cs.2/(1+k)) = cs.2 := by field_simp
      simp only [he] at h
      change f cs ≤ f (q.2.1,q.2.2.1+q.2.2.2)
      linarith
    have hpD := toD hp hp1
    obtain ⟨hconst,hnon⟩ := TwoPiece2SGED.heldSkew_maximizers hN Y one_pos hw0
    have hY : LocationScale.Nonconstant Y := by
      by_contra h
      have hd : D = ∅ := hconst h
      rw [hd] at hpD
      exact hpD
    obtain ⟨s,_,_,_,hmed,_⟩ := hnon hY
    have hD : D = medianSet w k x ×ˢ {s} := (hmed rfl).trans (by rw [← medianSet_eq w k x])
    have hps : p.2.2.1+p.2.2.2 = s := by
      rw [hD] at hpD; exact hpD.2
    ext q
    constructor
    · rintro ⟨hq,hq1⟩
      have h : _ ∈ medianSet w k x ×ˢ {s} := hD ▸ toD hq hq1
      have hsq := share hq.1.2.1 hk hq.1.2.2.2.2.2
      obtain ⟨h1,h2⟩ := unit_widths_of_total hk hsp.1 hsq.1 ((h.2 : _ = s).trans hps.symm)
      exact ⟨hq1,h.1,Prod.ext h1 h2⟩
    · rintro ⟨hq1,hc,hs⟩
      obtain ⟨t,c,ab⟩ := q
      change t = 1 at hq1
      change ab = p.2.2 at hs
      subst hq1 hs
      have hqD : (c,p.2.2.1+p.2.2.2) ∈ D := hD ▸ ⟨hc,hps⟩
      exact ⟨lift (move c) rfl (le_antisymm (hpD.2 hqD.1) (hqD.2 hpD.1)),rfl⟩
  · have hmed := (TwoPiece2SGED.heldWidth_maximizers hN Y one_pos hw0 hSp).2.1 rfl
    have hD : {c | IsMaxOn (fun d ↦ f (d,p.2.2.1+p.2.2.2)) univ c} = medianSet w k x :=
      hmed.trans (medianSet_eq w k x)
    have toD {q : Parameter} (hq : q ∈ maximizers w univ {v} {k} x) (hq1 : q.1 = 1) :
        q.2.1 ∈ medianSet w k x ∧ q.2.2 = p.2.2 := by
      have hs := unit_widths_of_variance hk hp.1 hq.1 hp1 hq1
      refine ⟨hD ▸ fun d _ ↦ ?_,hs⟩
      have h : logLik w _ x ≤ logLik w q x := hq.2 (move d)
      rw [height (move d) rfl, height hq.1 hq1, hs] at h
      change f (d,p.2.2.1+p.2.2.2) ≤ f (q.2.1,p.2.2.1+p.2.2.2)
      linarith
    ext q
    constructor
    · rintro ⟨hq,hq1⟩
      exact ⟨hq1,toD hq hq1⟩
    · rintro ⟨hq1,hc,hs⟩
      obtain ⟨t,c,ab⟩ := q
      change t = 1 at hq1
      change ab = p.2.2 at hs
      subst hq1 hs
      have hm : IsMaxOn (fun d ↦ f (d,p.2.2.1+p.2.2.2)) univ c := by
        rw [← hD] at hc; exact hc
      have hm' : IsMaxOn (fun d ↦ f (d,p.2.2.1+p.2.2.2)) univ p.2.1 := by
        have := (toD hp hp1).1
        rw [← hD] at this; exact this
      exact ⟨lift (move c) rfl (le_antisymm (hm' (mem_univ _)) (hm (mem_univ _))),rfl⟩

/-- Regimes `xi` and `sd+xi`. With squared skew held at `k`, the mean free,
and the variance free or held, at almost every sample with at least four
levels: a global maximizer with shape above one is the only one. If one
global maximizer has shape one, then all do, and they are exactly the
weighted medians with one common pair of half widths. -/
theorem held_skew_ae_class {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 4 ≤ n) {k : ℝ}
    (hk : 0 < k) (V : Set ℝ) (hV : V = univ ∨ ∃ v, V = {v}) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ p ∈ maximizers w univ V {k} x,
      (1 < p.1 ∧ maximizers w univ V {k} x = {p}) ∨
      (p.1 = 1 ∧ maximizers w univ V {k} x =
        {q | q.1 = 1 ∧ q.2.1 ∈ medianSet w k x ∧ q.2.2 = p.2.2}) := by
  have hVc : IsClosed V := by
    rcases hV with rfl | ⟨v,rfl⟩
    · exact isClosed_univ
    · exact isClosed_singleton
  filter_upwards [superunit_sole_winner w hw hn univ V {k} isClosed_univ hVc isClosed_singleton]
    with x hx p hp
  rcases hp.1.1.eq_or_lt with hp1 | hp1
  · refine Or.inr ⟨hp1.symm,?_⟩
    rw [← unit_class w hw (by omega) hk V hV x hp hp1.symm]
    refine Subset.antisymm (fun q hq ↦ ⟨hq,?_⟩) (sep_subset _ _)
    rcases hq.1.1.eq_or_lt with hq1 | hq1
    · exact hq1.symm
    · have h : p ∈ ({q} : Set Parameter) := hx q hq hq1 ▸ hp
      rw [mem_singleton_iff] at h
      exact absurd (h ▸ hp1) hq1.ne
  · exact Or.inl ⟨hp1,hx p hp hp1⟩

/-- With mean and squared skew held, and the variance free or held, two
global maximizers of shape one are equal at every nonconstant sample. -/
theorem unit_unique_held_mean_skew {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    (m : ℝ) {k : ℝ} (hk : 0 < k) (V : Set ℝ) (hV : V = univ ∨ ∃ v, V = {v}) (x : Fin n → ℝ)
    (hx : ∃ i j, x i ≠ x j) {p q : Parameter} (hp : p ∈ maximizers w {m} V {k} x)
    (hq : q ∈ maximizers w {m} V {k} x) (hp1 : p.1 = 1) (hq1 : q.1 = 1) : p = q := by
  let g := Gamma (2/(1:ℝ))/Gamma (1/(1:ℝ))
  have join {r : Parameter} (hr : r ∈ fittedDomain {m} V {k}) (hr1 : r.1 = 1) :
      r.2.1 + g*(r.2.2.2-r.2.2.1) = m := by
    have h : _ = m := hr.2.2.2.1
    rwa [hr1] at h
  have finish (h : q.2.2 = p.2.2) : p = q := by
    have h1 := join hp.1 hp1
    have h2 := join hq.1 hq1
    rw [h] at h2
    exact Prod.ext (hp1.trans hq1.symm) (Prod.ext (by linarith) h.symm)
  rcases hV with rfl | ⟨v,rfl⟩
  · have hN := AE6Counts.expanded_card_pos hw hn
    have hw0 : 1/(1+k) ∈ Ioo (0:ℝ) 1 :=
      ⟨by positivity,(div_lt_one (by positivity)).mpr (by linarith)⟩
    let Y := AE5Lomax.expanded w x
    let F := TwoPieceSGED.heldMeanSkew Y m 1 (1/(1+k))
    have height {r : Parameter} (hr : r ∈ fittedDomain {m} univ {k}) (hr1 : r.1 = 1) :
        logLik w r x = F (1/(r.2.2.1+r.2.2.2)) := by
      have hS : 0 < r.2.2.1+r.2.2.2 := add_pos hr.2.1 hr.2.2.1
      have hs := share hr.2.1 hk hr.2.2.2.2.2
      have h := unit_height w x hr.2.1 hr.2.2.1 r.2.1
      rw [hs.2] at h
      have he (y : ℝ) : (y-r.2.1)/(r.2.2.1+r.2.2.2) =
          (y-m)*(1/(r.2.2.1+r.2.2.2)) + TwoPieceSGED.halfMoment 1*(1-2*(1/(1+k))) := by
        have hj := join hr hr1
        change _ = (y-m)*(1/(r.2.2.1+r.2.2.2)) + g*(1-2*(1/(1+k)))
        rw [← hs.2, ← hj]
        field_simp
        ring
      calc
        logLik w r x = logLik w (1,r.2.1,r.2.2.1,r.2.2.2) x := by rw [← hr1]
        _ = _ := by
          rw [h]
          unfold F TwoPieceSGED.heldMeanSkew TwoPieceSGED.fixedSkewLogLik LocationScale.logLik
          simp only [he, Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ,
            Fintype.card_fin, nsmul_eq_mul, one_div (r.2.2.1+r.2.2.2), log_inv]
          ring
    have maxF {r : Parameter} (hr : r ∈ maximizers w {m} univ {k} x) (hr1 : r.1 = 1) :
        1/(r.2.2.1+r.2.2.2) ∈ Ioi (0:ℝ) ∧ IsMaxOn F (Ioi 0) (1/(r.2.2.1+r.2.2.2)) := by
      refine ⟨one_div_pos.mpr (add_pos hr.1.2.1 hr.1.2.2.1),fun u hu ↦ ?_⟩
      have hu' : 0 < u := hu
      let a := 1/((1+k)*u)
      have ha : 0 < a := by unfold a; positivity
      have hd : ((1 : ℝ),m-g*(k*a-a),a,k*a) ∈ fittedDomain {m} univ {k} :=
        ⟨le_rfl,ha,mul_pos hk ha,sub_add_cancel _ _,mem_univ _,mul_div_cancel_right₀ _ ha.ne'⟩
      have h : logLik w _ x ≤ logLik w r x := hr.2 hd
      rw [height hd rfl, height hr.1 hr1] at h
      have he : 1/(a+k*a) = u := by unfold a; field_simp
      simp only [he] at h
      exact h
    have hY : ∃ i, Y i ≠ m := by
      obtain ⟨i,j,hij⟩ := (AE6Counts.nonconstant_expanded_iff hw x).mpr hx
      by_contra! h
      exact hij ((h i).trans (h j).symm)
    have hu := (TwoPieceSGED.heldMeanSkew_unique hN le_rfl hw0 hY).unique (maxF hq hq1)
      (maxF hp hp1)
    rw [one_div, one_div, inv_inj] at hu
    obtain ⟨h1,h2⟩ := unit_widths_of_total hk (share hp.1.2.1 hk hp.1.2.2.2.2.2).1
      (share hq.1.2.1 hk hq.1.2.2.2.2.2).1 hu
    exact finish (Prod.ext h1 h2)
  · exact finish (unit_widths_of_variance hk hp.1 hq.1 hp1 hq1)

/-- Regimes `mean+xi` and `mean+sd+xi`. With mean and squared skew held, and
the variance free or held, at almost every sample with at least four levels
the global maximizer over the whole fitted domain is unique, so the maximum
is attained exactly when there is one and only one maximizer. -/
theorem held_mean_skew_ae_unique {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 4 ≤ n)
    (m : ℝ) {k : ℝ} (hk : 0 < k) (V : Set ℝ) (hV : V = univ ∨ ∃ v, V = {v}) :
    ∀ᵐ x : Fin n → ℝ ∂volume,
      (∀ p ∈ maximizers w {m} V {k} x, ∀ q ∈ maximizers w {m} V {k} x, p = q) ∧
      ((∃ p, p ∈ maximizers w {m} V {k} x) ↔ ∃! p, p ∈ maximizers w {m} V {k} x) := by
  have hVc : IsClosed V := by
    rcases hV with rfl | ⟨v,rfl⟩
    · exact isClosed_univ
    · exact isClosed_singleton
  filter_upwards [ae_injective n, superunit_sole_winner w hw hn {m} V {k} isClosed_singleton hVc
    isClosed_singleton] with x hi hx
  have h : ∀ p ∈ maximizers w {m} V {k} x, ∀ q ∈ maximizers w {m} V {k} x, p = q := by
    intro p hp q hq
    rcases hp.1.1.eq_or_lt with hp1 | hp1
    · rcases hq.1.1.eq_or_lt with hq1 | hq1
      · refine unit_unique_held_mean_skew w hw (by omega) m hk V hV x
          ⟨⟨0,by omega⟩,⟨1,by omega⟩,fun he ↦ ?_⟩ hp hq hp1.symm hq1.symm
        simpa using hi he
      · exact mem_singleton_iff.mp (hx q hq hq1 ▸ hp)
    · exact (mem_singleton_iff.mp (hx p hp hp1 ▸ hq)).symm
  exact ⟨h,(AE6Counts.existsUnique_iff_exists fun p q hp hq ↦ h p hp q hq).symm⟩

end
end UnivariateML.AE17SGEDMixed
end
