module

public import UnivariateML.Family.AE2Fatigue
public import UnivariateML.Family.Shape3Fatigue
public import UnivariateML.Generic.AE6Counts

import Mathlib.Algebra.Polynomial.Roots

set_option linter.style.header false

/-!
# Fixed-count Birnbaum–Saunders likelihoods at held shape

The greatest-height comparison on the finite polynomial root set is exact as
a real-valued statement. The algebraic equality algorithm is separate.
-/


@[expose] public section

open Set Filter MeasureTheory Polynomial Real
open scoped Topology

namespace UnivariateML.AE9Fatigue

noncomputable section

variable {n : ℕ}

private theorem height (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    (x : Fin n → ℝ) {a : ℝ} (ha : 0 < a) (b c : ℝ) :
    let z := AE5Lomax.expanded w x
    let N := Fintype.card (Σ i, Fin (w i))
    AE2Fatigue.likelihood (fun _ : ℝ ↦ ⟨a, b, c⟩) w 0 x =
      (N : ℝ) * Fatigue.logLik (fun i ↦ z i - c) a b +
        (∑ i, (w i : ℝ)) * (Real.log 2 + Real.log (2 * Real.pi) / 2) := by
  intro z N
  have hN : (N : ℝ) ≠ 0 := by exact_mod_cast (AE6Counts.expanded_card_pos hw hn).ne'
  rw [Fatigue.logLik_eq_avg_logDensity (AE6Counts.expanded_card_pos hw hn) _ ha]
  unfold Fatigue.avg
  rw [mul_div_cancel₀ _ hN]
  change _ = (∑ j, Fatigue.logDensity a b (AE5Lomax.expanded w x j - c)) + _
  rw [AE6Counts.sum_expanded w x (fun t ↦ Fatigue.logDensity a b (t - c))]
  rw [Finset.sum_mul, ← Finset.sum_add_distrib]
  unfold AE2Fatigue.likelihood
  apply Finset.sum_congr rfl
  intro i _
  -- The individual terms differ by the universal density normalization.
  unfold Fatigue.logDensity
  rw [Real.log_mul (by norm_num : (2 : ℝ) ≠ 0) ha.ne']
  ring

private theorem winner_iff (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    (x : Fin n → ℝ) (p : ℝ → AE2Fatigue.Coordinates) (ha : ∀ v, 0 < (p v).shape)
    (v : ℝ) :
    let S := {r | 0 < (p r).scale ∧ ∀ i, (p r).threshold < x i}
    let L := fun r ↦ Fatigue.logLik
      (fun i ↦ AE5Lomax.expanded w x i - (p r).threshold) (p r).shape (p r).scale
    UniqueAE.Winner (AE2Fatigue.domain p) (AE2Fatigue.likelihood p w) x v ↔
      v ∈ S ∧ IsMaxOn L S v := by
  intro S L
  have hS (r : ℝ) : (r, x) ∈ AE2Fatigue.domain p ↔ r ∈ S :=
    ⟨fun h ↦ h.2, fun h ↦ ⟨ha r, h⟩⟩
  have hpos : 0 < (Fintype.card (Σ i, Fin (w i)) : ℝ) := by
    exact_mod_cast AE6Counts.expanded_card_pos hw hn
  exact AE6Counts.winner_equiv (D := S) (K := L) (Equiv.refl ℝ)
    (fun t ↦ (Fintype.card (Σ i, Fin (w i)) : ℝ) * t +
      (∑ i, (w i : ℝ)) * (Real.log 2 + Real.log (2 * Real.pi) / 2))
    (fun u t hut ↦ add_lt_add_left (mul_lt_mul_of_pos_left hut hpos) _)
    hS (fun r _ ↦ height w hw hn x (ha r) (p r).scale (p r).threshold) v

private theorem rational_inventory (L : ℝ → ℝ) (P Q : ℝ[X])
    (hq : ∀ d > 0, Q.eval d ≠ 0)
    (hD : ∀ d > 0, HasDerivAt L (P.eval d / Q.eval d) d)
    (hEnd : Tendsto L atTop atBot) (hMax : ∃ d ∈ Ioi (0 : ℝ), IsMaxOn L (Ioi 0) d) :
    let R := {d ∈ Ioi (0 : ℝ) | P.eval d = 0}
    P ≠ 0 ∧ R.Finite ∧
      {d ∈ Ioi (0 : ℝ) | IsMaxOn L (Ioi 0) d} = {d ∈ R | IsMaxOn L R d} := by
  intro R
  obtain ⟨p,hp,hm⟩ := hMax
  have hP : P ≠ 0 := by
    intro he
    obtain ⟨d,hd,hlt⟩ := ((eventually_gt_atTop (0 : ℝ)).and
      (hEnd.eventually_lt_atBot (L p))).exists
    have E : L d = L p := isOpen_Ioi.is_const_of_deriv_eq_zero (convex_Ioi (0 : ℝ)).isPreconnected
      (fun t ht ↦ (hD t ht).differentiableAt.differentiableWithinAt)
      (fun t ht ↦ by rw [(hD t ht).deriv, he, eval_zero, zero_div, Pi.zero_apply]) hd hp
    exact hlt.ne E
  have hR : R.Finite := (P.rootSet_finite ℝ).subset (fun d hd ↦ by
    simpa [Polynomial.mem_rootSet, hP, Polynomial.IsRoot] using hd.2)
  have critical (d : ℝ) (hd : d ∈ Ioi (0 : ℝ)) (hm : IsMaxOn L (Ioi 0) d) :
      d ∈ R := by
    have hzero : deriv L d = 0 := (hm.isLocalMax (isOpen_Ioi.mem_nhds hd)).deriv_eq_zero
    rw [(hD d hd).deriv, div_eq_zero_iff] at hzero
    exact ⟨hd, hzero.resolve_right (hq d hd)⟩
  refine ⟨hP,hR,?_⟩
  ext d
  constructor
  · rintro ⟨hd, hm⟩
    exact ⟨critical d hd hm, fun q hq ↦ hm hq.1⟩
  · rintro ⟨hd, hcmp⟩
    exact ⟨hd.1, fun q hq ↦ (hm hq).trans (hcmp (critical p hp hm))⟩

private theorem polynomial_sum (n : ℕ) (p q : Fin n → ℝ[X]) (x : ℝ)
    (h : ∀ j, (q j).eval x ≠ 0) :
    (∑ j, (p j).eval x / (q j).eval x) =
      (∑ j, p j * ∏ i ∈ Finset.univ.erase j, q i).eval x / (∏ j, q j).eval x := by
  classical
  simp only [eval_finsetSum, eval_prod, eval_mul, Finset.sum_div]
  apply Finset.sum_congr rfl
  intro j _
  have hprod : (∏ i ∈ Finset.univ.erase j, (q i).eval x) ≠ 0 :=
    Finset.prod_ne_zero_iff.mpr fun i _ ↦ h i
  rw [← Finset.mul_prod_erase Finset.univ (fun i ↦ (q i).eval x) (Finset.mem_univ j)]
  field_simp [h j, hprod]

private theorem from_terms (hn : 0 < n) (f : Fin n → ℝ → ℝ)
    (p q : Fin n → ℝ[X])
    (hq : ∀ x > 0, ∀ i, (q i).eval x ≠ 0)
    (hD : ∀ x > 0, ∀ i, HasDerivAt (f i) ((p i).eval x / (q i).eval x) x)
    (L : ℝ → ℝ) (hL : ∀ x, L x = (∑ i, f i x) / (n : ℝ))
    (hEnd : Tendsto L atTop atBot) (hMax : ∃ x ∈ Ioi (0 : ℝ), IsMaxOn L (Ioi 0) x) :
    ∃ P : ℝ[X], P ≠ 0 ∧
      let R := {d ∈ Ioi (0 : ℝ) | P.eval d = 0}
      R.Finite ∧ {d ∈ Ioi (0 : ℝ) | IsMaxOn L (Ioi 0) d} = {d ∈ R | IsMaxOn L R d} := by
  classical
  let P := ∑ j, p j * ∏ i ∈ Finset.univ.erase j, q i
  let Q := Polynomial.C (n : ℝ) * ∏ j, q j
  have hN : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  have hq' (x : ℝ) (hx : 0 < x) : Q.eval x ≠ 0 := by
    simp only [Q, eval_mul, eval_C, eval_prod]
    exact mul_ne_zero hN (Finset.prod_ne_zero_iff.mpr fun i _ ↦ hq x hx i)
  have hD' (x : ℝ) (hx : 0 < x) : HasDerivAt L (P.eval x / Q.eval x) x := by
    rw [show L = fun x ↦ (∑ i, f i x) / (n : ℝ) from funext hL]
    have H := (HasDerivAt.fun_sum (u := Finset.univ) (fun i _ ↦ hD x hx i)).div_const (n : ℝ)
    rw [polynomial_sum n p q x (hq x hx)] at H
    simpa only [P, Q, eval_mul, eval_C, div_eq_mul_inv, mul_inv_rev, mul_assoc] using H
  exact ⟨P, rational_inventory L P Q hq' hD' hEnd hMax⟩

/-- With shape and threshold held, the global scales are exactly the
highest-likelihood positive roots of one nonzero polynomial. -/
private theorem held_alpha_mu_stationary {n : ℕ} (hn : 0 < n) {t : Fin n → ℝ}
    (ht : ∀ i, 0 < t i) {a : ℝ} (ha : 0 < a) :
    let L := Fatigue.logLik t a
    ∃ P : ℝ[X], P ≠ 0 ∧
      let R := {b ∈ Ioi (0 : ℝ) | P.eval b = 0}
      R.Finite ∧ {b ∈ Ioi (0 : ℝ) | IsMaxOn L (Ioi 0) b} = {b ∈ R | IsMaxOn L R b} := by
  intro L
  let q (i : Fin n) : ℝ[X] := X ^ 2 * (X + Polynomial.C (t i))
  let p (i : Fin n) : ℝ[X] := X ^ 2 - Polynomial.C (1/2) * X * (X + Polynomial.C (t i)) +
    Polynomial.C (t i / (2*a^2)) * (X + Polynomial.C (t i)) -
    Polynomial.C (1 / (2*a^2*t i)) * q i
  apply from_terms hn (fun i b ↦ Fatigue.logDensity a b (t i)) p q _ _ L
    (fun b ↦ Fatigue.logLik_eq_avg_logDensity hn t ha b)
    (Shape2Fatigue.held_alpha_mu_scale_ends hn ht ha).2
    (Shape2Fatigue.held_alpha_mu_attains hn ht ha)
  · intro b hb i
    simp only [q, eval_mul, eval_pow, eval_X, eval_add, eval_C]
    exact (mul_pos (sq_pos_of_pos hb) (add_pos hb (ht i))).ne'
  · intro b hb i
    have h : HasDerivAt id 1 b := hasDerivAt_id b
    have hh := (h.const_add (t i)).log (add_pos (ht i) hb).ne'
    have hp := (h.log hb.ne').div_const 2
    have hr := (((hasDerivAt_const b (t i)).div h hb.ne').add
      (h.div_const (t i))).sub_const 2 |>.div_const (2*a^2)
    unfold Fatigue.logDensity
    convert (((hh.sub_const (3 * log (t i) / 2)).sub hp).sub_const
      (log (2*a))).sub_const (log (2*Real.pi)/2) |>.sub hr using 1
    · rfl
    · simp only [p,q,eval_add,eval_sub,eval_mul,eval_pow,eval_X,eval_C,id_eq,zero_mul,zero_sub]
      field_simp [hb.ne', (ht i).ne', ha.ne', (add_pos hb (ht i)).ne', (add_pos (ht i) hb).ne']
      ring

/-- With shape and scale held, the global threshold gaps are exactly the
highest-likelihood positive roots of one nonzero polynomial. -/
private theorem held_alpha_beta_stationary {n : ℕ} (hn : 0 < n) {g : Fin n → ℝ}
    (hg : ∀ i, 0 ≤ g i) (hz : ∃ i, g i = 0) {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    let L := fun d ↦ Fatigue.logLik (fun i ↦ d + g i) a b
    ∃ P : ℝ[X], P ≠ 0 ∧
      let R := {d ∈ Ioi (0 : ℝ) | P.eval d = 0}
      R.Finite ∧ {d ∈ Ioi (0 : ℝ) | IsMaxOn L (Ioi 0) d} = {d ∈ R | IsMaxOn L R d} := by
  intro L
  let t (i : Fin n) : ℝ[X] := X + Polynomial.C (g i)
  let q (i : Fin n) : ℝ[X] := (t i)^2 * (t i + Polynomial.C b)
  let p (i : Fin n) : ℝ[X] := (t i)^2 -
    Polynomial.C (3/2) * t i * (t i + Polynomial.C b) -
    Polynomial.C (1 / (2*a^2*b)) * q i +
    Polynomial.C (b / (2*a^2)) * (t i + Polynomial.C b)
  apply from_terms hn (fun i d ↦ Fatigue.logDensity a b (d + g i)) p q _ _ L
    (fun d ↦ Fatigue.logLik_eq_avg_logDensity hn _ ha b)
    (Shape2Fatigue.held_alpha_beta_threshold_ends hn hg hz ha hb).2
    (Shape2Fatigue.held_alpha_beta_attains hn hg hz ha hb)
  · intro d hd i
    simp only [q,t,eval_add,eval_mul,eval_pow,eval_X,eval_C]
    have h : 0 < d + g i := add_pos_of_pos_of_nonneg hd (hg i)
    exact (mul_pos (sq_pos_of_pos h) (add_pos h hb)).ne'
  · intro d hd i
    have hd' : 0 < d + g i := add_pos_of_pos_of_nonneg hd (hg i)
    have h : HasDerivAt (fun x ↦ x + g i) 1 d := (hasDerivAt_id d).add_const (g i)
    have hh := (h.add_const b).log (add_pos hd' hb).ne'
    have hp := ((h.log hd'.ne').const_mul 3).div_const 2
    have hr := (((h.div_const b).add ((hasDerivAt_const d b).div h hd'.ne')).sub_const 2)
      |>.div_const (2*a^2)
    unfold Fatigue.logDensity
    convert ((((hh.sub hp).sub_const (log b / 2)).sub_const
      (log (2*a))).sub_const (log (2*Real.pi)/2)).sub hr using 1
    simp only [p,q,t,eval_add,eval_sub,eval_mul,eval_pow,eval_X,eval_C,zero_mul,zero_sub]
    field_simp [hd'.ne', hb.ne', ha.ne', (add_pos hd' hb).ne']
    ring

/-- Held shape and threshold give attainment on positive excesses, an a.e.
singleton at three distinct levels, and the exact constant and tie branches. -/
theorem held_alpha_mu (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    {a c : ℝ} (ha : 0 < a) :
    (∀ x : Fin n → ℝ, (∀ i, c < x i) →
      let L := Fatigue.logLik (fun j ↦ AE5Lomax.expanded w x j - c) a
      ∃ b ∈ Ioi 0, IsMaxOn L (Ioi 0) b) ∧
    (∀ᵐ x : Fin n → ℝ ∂volume,
      (∀ i, c < x i) → (∃ i j k, x i < x j ∧ x j < x k) →
      let L := Fatigue.logLik (fun j ↦ AE5Lomax.expanded w x j - c) a
      ∃! b, b ∈ Ioi 0 ∧ IsMaxOn L (Ioi 0) b) ∧
    (∀ t > 0,
      let r := a ^ 2 - 2
      let L := Fatigue.logLik (fun _ : Fin (Fintype.card (Σ i, Fin (w i))) ↦ t) a
      {b ∈ Ioi (0 : ℝ) | IsMaxOn L (Ioi 0) b} =
        if a ≤ 2 then {t} else
          {t * ((r - Real.sqrt (r ^ 2 - 4)) / 2), t * ((r + Real.sqrt (r ^ 2 - 4)) / 2)}) ∧
    {b ∈ Ioi (0 : ℝ) | IsMaxOn (Fatigue.logLik ![(1 : ℝ) / 2, 2] 3) (Ioi 0) b} =
      {((47 : ℝ) - Real.sqrt 1809) / 20, ((47 : ℝ) + Real.sqrt 1809) / 20} ∧
    (∀ x : Fin n → ℝ, (∀ i, c < x i) →
      let L := Fatigue.logLik (fun j ↦ AE5Lomax.expanded w x j - c) a
      ∃ P : ℝ[X], P ≠ 0 ∧
        let R := {b ∈ Ioi (0 : ℝ) | P.eval b = 0}
        R.Finite ∧ {b ∈ Ioi (0 : ℝ) | IsMaxOn L (Ioi 0) b} = {b ∈ R | IsMaxOn L R b}) := by
  have hN := AE6Counts.expanded_card_pos hw hn
  have ht (x : Fin n → ℝ) (hx : ∀ i, c < x i) (j) :
      0 < AE5Lomax.expanded w x j - c := by
    exact sub_pos.mpr (hx _)
  refine ⟨fun x hx ↦ Shape2Fatigue.held_alpha_mu_attains hN (ht x hx) ha, ?_, ?_, ?_,
    fun x hx ↦ held_alpha_mu_stationary hN (ht x hx) ha⟩
  · filter_upwards [AE2Fatigue.held_alpha_mu_ae_unique ha w hw] with x H hx hlevels
    apply (AE6Counts.existsUnique_iff_exists ?_).mpr
      (Shape2Fatigue.held_alpha_mu_attains hN (ht x hx) ha)
    intro b d hb hd
    have W (v : ℝ) := winner_iff w hw hn x (fun s ↦ ⟨a, s, c⟩) (fun _ ↦ ha) v
    exact H hlevels b d ((W b).2 ⟨⟨hb.1, hx⟩, fun q hq ↦ hb.2 hq.1⟩)
      ((W d).2 ⟨⟨hd.1, hx⟩, fun q hq ↦ hd.2 hq.1⟩)
  · exact fun t ht ↦ Shape3Fatigue.held_shape_threshold_constant_scales hN ha ht
  · rw [← AE2Fatigue.held_alpha_mu_two_level_tie]
    ext b
    have hn₂ : 0 < (2 : ℕ) := by decide
    let p (s : ℝ) : AE2Fatigue.Coordinates := ⟨3, s, 0⟩
    let x : Fin 2 → ℝ := ![(1 : ℝ) / 2, 2]
    let v : Fin 2 → ℕ := fun _ ↦ 1
    have hx (i : Fin 2) : 0 < x i := by fin_cases i <;> norm_num [x]
    change (_ ∧ _) ↔ UniqueAE.Winner (AE2Fatigue.domain p) (AE2Fatigue.likelihood p v) x b
    have h (s : ℝ) : AE2Fatigue.likelihood p v s x =
        2 * Fatigue.logLik x 3 s + 2 * (Real.log 2 + Real.log (2 * Real.pi) / 2) := by
      rw [Fatigue.logLik_eq_avg_logDensity hn₂ x (by norm_num : (0 : ℝ) < 3)]
      norm_num [Fatigue.avg, Fatigue.logDensity, AE2Fatigue.likelihood, p, v, Fin.sum_univ_two,
        by convert Real.log_mul (by norm_num : (2 : ℝ) ≠ 0) (by norm_num : (3 : ℝ) ≠ 0)]
      rw [show Real.log (6 : ℝ) = Real.log 2 + Real.log 3 from
        by convert Real.log_mul (by norm_num : (2 : ℝ) ≠ 0) (by norm_num : (3 : ℝ) ≠ 0) using 1 ; norm_num]
      ring
    constructor
    · rintro ⟨hb, hm⟩
      refine ⟨⟨by norm_num [p], hb, hx⟩, fun q hq ↦ ?_⟩
      rw [h q, h b]
      have hh : Fatigue.logLik x 3 q ≤ Fatigue.logLik x 3 b := hm (show q ∈ Ioi (0 : ℝ) from hq.2.1)
      exact (mul_le_mul_iff_right₀ (by norm_num : (0 : ℝ) < 2)).mpr hh |> fun hle ↦ add_le_add_left hle _
    · intro hb
      refine ⟨hb.1.2.1, fun q hq ↦ ?_⟩
      have hh := hb.2 q ⟨by norm_num [p], hq, hx⟩
      rw [h q, h b] at hh
      change Fatigue.logLik x 3 q ≤ Fatigue.logLik x 3 b
      exact (mul_le_mul_iff_right₀ (by norm_num : (0 : ℝ) < 2)).mp (le_of_add_le_add_right hh)

/-- At held shape and scale the threshold is attained below the sample minimum.
It is unique almost everywhere at three levels and pointwise for small shape
or constant observations. -/
theorem held_alpha_beta (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    let S := fun x : Fin n → ℝ ↦ {c | ∀ i, c < x i}
    let L := fun (x : Fin n → ℝ) (c : ℝ) ↦
      Fatigue.logLik (fun j ↦ AE5Lomax.expanded w x j - c) a b
    (∀ x, ∃ c ∈ S x, IsMaxOn (L x) (S x) c) ∧
    (∀ᵐ x : Fin n → ℝ ∂volume, (∃ i j k, x i < x j ∧ x j < x k) →
      ∃! c, c ∈ S x ∧ IsMaxOn (L x) (S x) c) ∧
    (∀ x, (a ^ 2 ≤ 1 / 2 ∨ ∀ i j, x i = x j) →
      ∃! c, c ∈ S x ∧ IsMaxOn (L x) (S x) c) ∧
    (∀ x (m : Fin n), (∀ i, x m ≤ x i) →
      let K := fun d : ℝ ↦ L x (x m - d)
      ∃ P : ℝ[X], P ≠ 0 ∧
        let R := {d ∈ Ioi (0 : ℝ) | P.eval d = 0}
        R.Finite ∧ {d ∈ Ioi (0 : ℝ) | IsMaxOn K (Ioi 0) d} = {d ∈ R | IsMaxOn K R d}) := by
  intro S L
  classical
  have hN := AE6Counts.expanded_card_pos hw hn
  have branches (x : Fin n → ℝ) :
      (∃ c ∈ S x, IsMaxOn (L x) (S x) c) ∧
      ((a ^ 2 ≤ 1 / 2 ∨ ∀ i j, x i = x j) → ∃! c, c ∈ S x ∧ IsMaxOn (L x) (S x) c) := by
    obtain ⟨m, -, hm⟩ := Finset.exists_min_image Finset.univ x
      (Finset.univ_nonempty_iff.mpr ⟨⟨0, hn⟩⟩)
    let g := fun j ↦ AE5Lomax.expanded w x j - x m
    have hg : ∀ j, 0 ≤ g j := fun j ↦ sub_nonneg.mpr (hm _ (Finset.mem_univ _))
    have hz : ∃ j, g j = 0 := by
      obtain ⟨j, hj⟩ := (AE6Counts.exists_expanded_iff hw x (· = x m)).mpr ⟨m, rfl⟩
      exact ⟨j, sub_eq_zero.mpr hj⟩
    let K := fun d : ℝ ↦ Fatigue.logLik (fun j ↦ d + g j) a b
    have T (c : ℝ) : c ∈ S x ↔ x m - c ∈ Ioi 0 := by
      constructor
      · exact fun hc ↦ sub_pos.mpr (hc m)
      · exact fun hc i ↦ (sub_pos.mp hc).trans_le (hm i (Finset.mem_univ i))
    have E (c : ℝ) : L x c = K (x m - c) := by
      change Fatigue.logLik _ _ _ = Fatigue.logLik _ _ _
      congr 1
      funext j
      dsimp [g]
      ring
    have W (c : ℝ) : (c ∈ S x ∧ IsMaxOn (L x) (S x) c) ↔
        (x m - c ∈ Ioi 0 ∧ IsMaxOn K (Ioi 0) (x m - c)) := by
      constructor
      · rintro ⟨hc, hmax⟩
        refine ⟨(T c).mp hc, fun d hd ↦ ?_⟩
        have hq : x m - (x m - d) = d := by ring
        have hh := hmax (show x m - d ∈ S x from (T (x m - d)).mpr (by rwa [hq]))
        change L x (x m - d) ≤ L x c at hh
        change K d ≤ K (x m - c)
        simpa only [E, hq] using hh
      · rintro ⟨hc, hmax⟩
        refine ⟨(T c).mpr hc, fun q hq ↦ ?_⟩
        change L x q ≤ L x c
        rw [E, E]
        exact hmax ((T q).mp hq)
    have fromGap (d : ℝ) (hd : d ∈ Ioi 0 ∧ IsMaxOn K (Ioi 0) d) :
        x m - d ∈ S x ∧ IsMaxOn (L x) (S x) (x m - d) :=
      (W _).mpr (by rwa [show x m - (x m - d) = d by ring])
    refine ⟨?_, ?_⟩
    · obtain ⟨d, hd⟩ := Shape2Fatigue.held_alpha_beta_attains hN hg hz ha hb
      exact ⟨_, fromGap d hd⟩
    · intro h
      have h' : a ^ 2 ≤ 1 / 2 ∨ ∀ j, g j = 0 :=
        h.imp_right (fun hc j ↦ sub_eq_zero.mpr (hc _ m))
      obtain ⟨d, hd, huniq⟩ := Shape3Fatigue.held_shape_scale_threshold_unique hN hg hz ha hb h'
      refine ⟨_, fromGap d hd, fun q hq ↦ ?_⟩
      have he := huniq _ ((W q).mp hq)
      linarith
  refine ⟨fun x ↦ (branches x).1, ?_, fun x ↦ (branches x).2, ?_⟩
  · filter_upwards [AE2Fatigue.held_alpha_beta_ae_unique ha hb w hw] with x H hlevels
    apply (AE6Counts.existsUnique_iff_exists ?_).mpr (branches x).1
    intro c d hc hd
    have W (v : ℝ) := winner_iff w hw hn x (fun r ↦ ⟨a, b, r⟩) (fun _ ↦ ha) v
    exact H hlevels c d ((W c).mpr ⟨⟨hb, hc.1⟩, fun _ hq ↦ hc.2 hq.2⟩)
      ((W d).mpr ⟨⟨hb, hd.1⟩, fun _ hq ↦ hd.2 hq.2⟩)
  · intro x m hm
    let g := fun j ↦ AE5Lomax.expanded w x j - x m
    have hg : ∀ j, 0 ≤ g j := fun j ↦ sub_nonneg.mpr (hm _)
    have hz : ∃ j, g j = 0 := by
      obtain ⟨j,hj⟩ := (AE6Counts.exists_expanded_iff hw x (· = x m)).mpr ⟨m,rfl⟩
      exact ⟨j,sub_eq_zero.mpr hj⟩
    have H := held_alpha_beta_stationary hN hg hz ha hb
    have Eq (d : ℝ) : L x (x m - d) = Fatigue.logLik (fun j ↦ d + g j) a b := by
      change Fatigue.logLik _ _ _ = Fatigue.logLik _ _ _
      congr 1
      funext j
      dsimp [g]
      ring
    simpa only [show (fun d ↦ L x (x m - d)) =
      (fun d ↦ Fatigue.logLik (fun j ↦ d + g j) a b) from funext Eq] using H


end

end UnivariateML.AE9Fatigue

end
