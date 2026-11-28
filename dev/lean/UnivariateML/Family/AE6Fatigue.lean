module

public import UnivariateML.Generic.AE6Counts
public import UnivariateML.Family.AE3Fatigue
public import UnivariateML.Family.AE3FatigueCritical
public import UnivariateML.Family.Shape3Fatigue
public import UnivariateML.Family.PGWFatigue
public import Mathlib.Analysis.Calculus.Deriv.Polynomial
public import Mathlib.Algebra.Polynomial.Roots

set_option linter.style.header false

/-! Fixed-count Birnbaum–Saunders likelihoods with a free threshold.

## Deviations

The joined statements give the exact escape or attainment tests and the
critical singleton. At held scale the rational stationary roots are finite
and give the maximizing set on the attaining branch. The semialgebraic
component inventory at held shape and critical-face separation at held
scale remain open.
-/

@[expose] public section

open Set Filter MeasureTheory Real
open scoped Topology
open UnivariateML.AE5Lomax (expanded)

namespace UnivariateML.AE6Fatigue

noncomputable section

variable {n : ℕ}

private def gaps (w : Fin n → ℕ) (x : Fin n → ℝ) (m : ℝ) :=
  expanded w (fun i ↦ x i - m)

private theorem winner {w : Fin n → ℕ} {x : Fin n → ℝ} {m : ℝ}
    (hn : 0 < n) (hw : ∀ i, 0 < w i) (hmin : ∀ i, m ≤ x i) (hm : ∃ i, x i = m)
    (a b : ℝ × ℝ → ℝ)
    (hD : ∀ p : ℝ × ℝ, p ∈ Fatigue.domain ↔ 0 < a p ∧ 0 < b p ∧ 0 < p.1)
    (e : (Fin 2 → ℝ) ≃ (ℝ × ℝ))
    (param : (Fin 2 → ℝ) → AE2Fatigue.Coordinates)
    (he : ∀ p, param (e.symm p) = ⟨a p, b p, m - p.1⟩) (p : ℝ × ℝ) :
    UniqueAE.Winner (AE2Fatigue.domain param) (AE2Fatigue.likelihood param w) x (e.symm p) ↔
      p ∈ Fatigue.domain ∧ IsMaxOn
        (fun q ↦ Fatigue.logLik (PGWFatigue.shifted (gaps w x m) q.1) (a q) (b q))
        Fatigue.domain p := by
  let N : ℝ := Fintype.card (Σ i, Fin (w i))
  let C := log 2 + log (2 * π) / 2
  have hN := AE6Counts.expanded_card_pos hw hn
  have hNr : 0 < N := by dsimp [N]; exact_mod_cast hN
  apply AE6Counts.winner_equiv e (fun v ↦ N * (v + C))
    (fun _ _ h ↦ mul_lt_mul_of_pos_left (add_lt_add_left h C) hNr) _ _ p
  · intro q
    change (0 < (param (e.symm q)).shape ∧ 0 < (param (e.symm q)).scale ∧
      ∀ i, (param (e.symm q)).threshold < x i) ↔ _
    rw [he, hD]
    obtain ⟨i, hi⟩ := hm
    exact ⟨fun h ↦ ⟨h.1, h.2.1, by linarith [h.2.2 i]⟩,
      fun h ↦ ⟨h.1, h.2.1, fun j ↦ by linarith [hmin j, h.2.2]⟩⟩
  · intro q hq
    have ha := ((hD q).mp hq).1
    rw [Fatigue.logLik_eq_avg_logDensity hN _ ha]
    let f (t : ℝ) := Fatigue.logDensity (a q) (b q) (q.1 + (t - m)) + C
    have hf (i : Fin n) : f (x i) =
        log (x i - (m - q.1) + b q) - 3 * log (x i - (m - q.1)) / 2 -
          log (b q) / 2 - log (a q) -
          ((x i - (m - q.1)) / b q + b q / (x i - (m - q.1)) - 2) /
            (2 * (a q) ^ 2) := by
      have ht : q.1 + (x i - m) = x i - (m - q.1) := by ring
      unfold f Fatigue.logDensity C
      rw [ht, log_mul two_ne_zero ha.ne']
      ring
    unfold AE2Fatigue.likelihood
    rw [he]
    change (∑ i, (w i : ℝ) * _) = _
    simp_rw [← hf]
    rw [← AE6Counts.sum_expanded w x f]
    dsimp only [f]
    rw [Finset.sum_add_distrib]
    have hconst : ∑ _ : Fin (Fintype.card (Σ i, Fin (w i))), C = N * C := by
      simp [N, nsmul_eq_mul]
    simp only [hconst]
    unfold Fatigue.avg
    let A := ∑ i, Fatigue.logDensity (a q) (b q) (q.1 + (expanded w x i - m))
    change A + N * C = N * (A / N + C)
    field_simp [hNr.ne']

private def thresholdEquiv (m : ℝ) : (Fin 2 → ℝ) ≃ (ℝ × ℝ) :=
  (finTwoArrowEquiv ℝ).trans
    { toFun := fun p ↦ (m - p.2, p.1)
      invFun := fun p ↦ (p.2, m - p.1)
      left_inv := fun _p ↦ Prod.ext rfl (sub_sub_cancel _ _)
      right_inv := fun _p ↦ Prod.ext (sub_sub_cancel _ _) rfl }

private theorem gap_nonconst_iff {w : Fin n → ℕ} (hw : ∀ i, 0 < w i) (x : Fin n → ℝ) (m : ℝ) :
    (∃ i j, gaps w x m i ≠ gaps w x m j) ↔ ∃ i j, x i ≠ x j := by
  rw [gaps, AE6Counts.nonconstant_expanded_iff hw]
  constructor
  · rintro ⟨i, j, hij⟩
    exact ⟨i, j, fun h ↦ hij (congrArg (· - m) h)⟩
  · rintro ⟨i, j, hij⟩
    exact ⟨i, j, fun h ↦ hij (by linarith)⟩

/-- Exact attainment and escape for held shape, with an almost-everywhere
singleton whenever the nonconstant-sample attainment test succeeds. -/
theorem held_alpha (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) {a : ℝ} (ha : 0 < a) :
    (∀ (x : Fin n → ℝ) (m : ℝ), (∀ i, m ≤ x i) → (∃ i, x i = m) →
      let g := expanded w (fun i ↦ x i - m)
      let ell := fun p : ℝ × ℝ ↦ Fatigue.logLik (PGWFatigue.shifted g p.1) a p.2
      ((∃ p ∈ Fatigue.domain, IsMaxOn ell Fatigue.domain p) ↔ ∃ i, m < x i) ∧
      ((∀ i, x i = m) →
        Tendsto (fun d ↦ Fatigue.logLik (PGWFatigue.shifted g d) a d) (𝓝[>] 0) atTop) ∧
      ((∃ i, m < x i) →
        Tendsto (fun p : Fatigue.domain ↦ ell p.val) (cocompact Fatigue.domain) atBot)) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ∀ m, (∀ i, m ≤ x i) → (∃ i, x i = m) →
      let g := expanded w (fun i ↦ x i - m)
      let ell := fun p : ℝ × ℝ ↦ Fatigue.logLik (PGWFatigue.shifted g p.1) a p.2
      (∃! p, p ∈ Fatigue.domain ∧ IsMaxOn ell Fatigue.domain p) ↔ ∃ i, m < x i) := by
  have criterion (x : Fin n → ℝ) (m : ℝ) (hmin : ∀ i, m ≤ x i) (hm : ∃ i, x i = m) :
      let g := gaps w x m
      let ell := fun p : ℝ × ℝ ↦ Fatigue.logLik (PGWFatigue.shifted g p.1) a p.2
      ((∃ p ∈ Fatigue.domain, IsMaxOn ell Fatigue.domain p) ↔ ∃ i, m < x i) ∧
      ((∀ i, x i = m) →
        Tendsto (fun d ↦ Fatigue.logLik (PGWFatigue.shifted g d) a d) (𝓝[>] 0) atTop) ∧
      ((∃ i, m < x i) →
        Tendsto (fun p : Fatigue.domain ↦ ell p.val) (cocompact Fatigue.domain) atBot) := by
    intro g ell
    have hN := AE6Counts.expanded_card_pos hw hn
    have hg (i) : 0 ≤ g i := sub_nonneg.mpr (hmin _)
    have hz : ∃ i, g i = 0 := (AE6Counts.exists_expanded_iff hw _ (· = 0)).mpr
      (by obtain ⟨i, hi⟩ := hm; exact ⟨i, sub_eq_zero.mpr hi⟩)
    have hp : (∃ j, 0 < g j) ↔ ∃ j, m < x j :=
      (AE6Counts.exists_expanded_iff hw _ (0 < ·)).trans (by simp only [sub_pos])
    have hc := Shape3Fatigue.held_alpha_attains_iff hN hg hz ha
    obtain ⟨hd, ht⟩ := Shape3Fatigue.held_alpha_escape_classification hN hg hz ha
    exact ⟨hc.trans hp, fun he ↦ hd (fun i ↦ sub_eq_zero.mpr (he _)),
      fun he ↦ ht (hp.mpr he)⟩
  refine ⟨criterion, ?_⟩
  intro hfive
  filter_upwards [AE3Fatigue.held_alpha_ae_unique a hfive w hw] with x hu m hm ht g ell
  have he := winner hn hw hm ht (fun _ ↦ a) Prod.snd (fun p ↦ by
    change (0 < p.1 ∧ 0 < p.2) ↔ _
    simp only [ha, true_and, and_comm])
    (thresholdEquiv m) (AE3Fatigue.heldAlpha a) (fun _ ↦ rfl)
  exact (AE6Counts.existsUnique_iff_exists (fun p q hp hq ↦
    (thresholdEquiv m).symm.injective (hu _ _ ((he p).mpr hp) ((he q).mpr hq)))).trans
      (criterion x m hm ht).1

private def RationalPositive (f : ℝ → ℝ) : Prop :=
  ∃ A B : Polynomial ℝ, ∀ d > 0, B.eval d ≠ 0 ∧ f d = A.eval d / B.eval d

private theorem rational_poly (A : Polynomial ℝ) : RationalPositive (fun t ↦ A.eval t) :=
  ⟨A, 1, fun _ _ ↦ by simp⟩

private theorem rational_congr {f g : ℝ → ℝ} (he : ∀ x > 0, f x = g x)
    (hf : RationalPositive f) : RationalPositive g := by
  obtain ⟨A, B, h⟩ := hf
  exact ⟨A, B, fun x hx ↦ ⟨(h x hx).1, (he x hx).symm.trans (h x hx).2⟩⟩

private theorem rational_add {f g : ℝ → ℝ} (hf : RationalPositive f) (hg : RationalPositive g) :
    RationalPositive (fun t ↦ f t + g t) := by
  obtain ⟨A, B, hA⟩ := hf
  obtain ⟨C, D, hC⟩ := hg
  refine ⟨A*D+C*B, B*D, fun x hx ↦ ?_⟩
  obtain ⟨hB, hAB⟩ := hA x hx
  obtain ⟨hD, hCD⟩ := hC x hx
  simp only [Polynomial.eval_add, Polynomial.eval_mul, hAB, hCD]
  exact ⟨mul_ne_zero hB hD, by field_simp⟩

private theorem rational_mul {f g : ℝ → ℝ} (hf : RationalPositive f) (hg : RationalPositive g) :
    RationalPositive (fun t ↦ f t * g t) := by
  obtain ⟨A, B, hA⟩ := hf
  obtain ⟨C, D, hC⟩ := hg
  refine ⟨A*C, B*D, fun x hx ↦ ?_⟩
  obtain ⟨hB, hAB⟩ := hA x hx
  obtain ⟨hD, hCD⟩ := hC x hx
  simp only [Polynomial.eval_mul, hAB, hCD]
  exact ⟨mul_ne_zero hB hD, by rw [div_mul_div_comm]⟩

private theorem rational_inv {f : ℝ → ℝ} (hf : RationalPositive f) (hz : ∀ x > 0, f x ≠ 0) :
    RationalPositive (fun t ↦ (f t)⁻¹) := by
  obtain ⟨A, B, h⟩ := hf
  refine ⟨B, A, fun x hx ↦ ?_⟩
  change A.eval x ≠ 0 ∧ (f x)⁻¹ = B.eval x / A.eval x
  rw [(h x hx).2]
  exact ⟨fun he ↦ hz x hx (by rw [(h x hx).2, he, zero_div]), inv_div _ _⟩

private theorem rational_const (c : ℝ) : RationalPositive (fun _ ↦ c) :=
  rational_congr (fun _ _ ↦ Polynomial.eval_C) (rational_poly (Polynomial.C c))

private theorem rational_shift (c : ℝ) : RationalPositive (fun x ↦ x + c) :=
  rational_congr (fun _ _ ↦ by simp) (rational_poly (Polynomial.X + Polynomial.C c))

private theorem rational_pow {f : ℝ → ℝ} (hf : RationalPositive f) (k : ℕ) :
    RationalPositive (fun t ↦ (f t)^k) := by
  induction k with
  | zero => simpa only [pow_zero] using rational_const 1
  | succ k hk => simpa only [pow_succ] using rational_mul hk hf

private theorem rational_sum {J : Type*} {f : J → ℝ → ℝ} (S : Finset J)
    (hf : ∀ i ∈ S, RationalPositive (f i)) :
    RationalPositive (fun t ↦ ∑ i ∈ S, f i t) := by
  classical
  induction S using Finset.induction_on with
  | empty => simpa only [Finset.sum_empty] using rational_const 0
  | insert i S hi ih =>
    simp only [Finset.sum_insert hi]
    exact rational_add (hf i (Finset.mem_insert_self i S))
      (ih fun j hj ↦ hf j (Finset.mem_insert_of_mem hj))

private theorem rational_prod {J : Type*} {f : J → ℝ → ℝ} (S : Finset J)
    (hf : ∀ i ∈ S, RationalPositive (f i)) :
    RationalPositive (fun t ↦ ∏ i ∈ S, f i t) := by
  classical
  induction S using Finset.induction_on with
  | empty => simpa only [Finset.prod_empty] using rational_const 1
  | insert i S hi ih =>
    simp only [Finset.prod_insert hi]
    exact rational_mul (hf i (Finset.mem_insert_self i S)) (ih fun j hj ↦ hf j (Finset.mem_insert_of_mem hj))

private theorem stationarity_rational {f : ℝ → ℝ} (hf : RationalPositive f)
    (hne : ¬ EqOn f (fun _ ↦ f 1) (Ioi 0)) :
    ∃ P : Polynomial ℝ, P ≠ 0 ∧ (∀ d > 0, deriv f d = 0 ↔ P.eval d = 0) ∧
      {d ∈ Ioi (0 : ℝ) | deriv f d = 0}.Finite := by
  obtain ⟨A,B,hAB⟩ := hf
  let P := A.derivative * B - A * B.derivative
  have hd (d : ℝ) (hd : 0 < d) :
      HasDerivAt f (P.eval d / (B.eval d)^2) d := by
    have h := (A.hasDerivAt d).div (B.hasDerivAt d) (hAB d hd).1
    have he : (fun t ↦ A.eval t / B.eval t) =ᶠ[𝓝 d] f :=
      (show ∀ᶠ t : ℝ in 𝓝 d, 0 < t from Ioi_mem_nhds hd).mono fun t ht ↦ (hAB t ht).2.symm
    simpa only [P, Polynomial.eval_sub, Polynomial.eval_mul] using h.congr_of_eventuallyEq he.symm
  have hiff (d : ℝ) (h : 0 < d) : deriv f d = 0 ↔ P.eval d = 0 := by
    rw [(hd d h).deriv, div_eq_zero_iff]
    exact or_iff_left (pow_ne_zero _ (hAB d h).1)
  have hP : P ≠ 0 := by
    intro h
    apply hne
    exact isOpen_Ioi.eqOn_of_deriv_eq (convex_Ioi (0 : ℝ)).isPreconnected
      (fun d h ↦ (hd d h).differentiableAt.differentiableWithinAt)
      (differentiableOn_const _) (fun d h' ↦ by
        rw [deriv_const]
        exact (hiff d h').mpr (by rw [h, Polynomial.eval_zero])) one_pos rfl
  exact ⟨P, hP, hiff, (Polynomial.finite_setOfPred_isRoot hP).subset
    (fun d hd ↦ (hiff d hd.1).mp hd.2)⟩

private theorem rationalProfile_rational (hn : 0 < n) {g : Fin n → ℝ} (hg : ∀ i, 0 ≤ g i)
    (hne : ∃ i j, g i ≠ g j) {b : ℝ} (hb : 0 < b) :
    RationalPositive (PGWFatigue.rationalProfile g b) := by
  have hp (d : ℝ) (hd : 0 < d) (i : Fin n) : 0 < PGWFatigue.shifted g d i :=
    add_pos_of_pos_of_nonneg hd (hg i)
  have hQ (d : ℝ) (hd : 0 < d) : 0 < PGWFatigue.Q g b d := by
    obtain ⟨i,j,hij⟩ := hne
    exact Fatigue.shapeSq_pos hn (hp d hd) ⟨i,j,fun he ↦ hij (add_left_cancel he)⟩ hb
  have hden : RationalPositive (fun d ↦ b * PGWFatigue.Q g b d) := by
    apply rational_mul (rational_const b)
    apply rational_congr (f := fun d ↦ Fatigue.avg (fun i ↦ (PGWFatigue.shifted g d i-b)^2 /
      (PGWFatigue.shifted g d i*b)))
    · intro d hd
      exact (Fatigue.shapeSq_eq_mean_square hn (hp d hd) hb).symm
    · unfold Fatigue.avg
      simp only [div_eq_mul_inv]
      apply rational_mul _ (rational_const ((n : ℝ)⁻¹))
      apply rational_sum
      intro i _
      refine rational_mul (rational_pow ?_ 2) (rational_inv
        (rational_mul (rational_shift (g i)) (rational_const b))
        (fun d hd ↦ (mul_pos (hp d hd i) hb).ne'))
      exact rational_congr (f := fun d ↦ d + (g i-b)) (fun d hd ↦ by
        unfold PGWFatigue.shifted
        ring) (rational_shift (g i-b))
  unfold PGWFatigue.rationalProfile
  simp only [div_eq_mul_inv]
  apply rational_mul _ (rational_inv (rational_pow hden n)
    (fun d hd ↦ (pow_pos (mul_pos hb (hQ d hd)) _).ne'))
  apply rational_prod
  intro i _
  refine rational_mul (rational_pow ?_ 2)
    (rational_inv (rational_pow (rational_shift (g i)) 3) (fun d hd ↦ (pow_pos (hp d hd i) _).ne'))
  exact rational_congr (f := fun d ↦ d+(g i+b)) (fun d hd ↦ by
    unfold PGWFatigue.shifted
    ring) (rational_shift (g i+b))

private theorem stationary_list (hn : 0 < n) {g : Fin n → ℝ} (hg : ∀ i, 0 ≤ g i)
    (hne : ∃ i j, g i ≠ g j) {b : ℝ} (hb : 0 < b) :
    let F := PGWFatigue.rationalProfile g b
    ∃ P : Polynomial ℝ, P ≠ 0 ∧ (∀ d > 0, deriv F d = 0 ↔ P.eval d = 0) ∧
      {d ∈ Ioi (0 : ℝ) | deriv F d = 0}.Finite := by
  intro F
  apply stationarity_rational (rationalProfile_rational hn hg hne hb)
  intro hconst
  have ht : Tendsto F atTop (𝓝 0) := PGWFatigue.infinite_threshold hn hg hb
  have he : F =ᶠ[atTop] fun _ ↦ F 1 :=
    (eventually_gt_atTop (0 : ℝ)).mono fun d hd ↦ hconst hd
  have hz := tendsto_nhds_unique ht (tendsto_const_nhds.congr' he.symm)
  have hp (i : Fin n) : 0 < PGWFatigue.shifted g 1 i :=
    add_pos_of_pos_of_nonneg one_pos (hg i)
  have hQ : 0 < PGWFatigue.Q g b 1 := by
    obtain ⟨i,j,hij⟩ := hne
    exact Fatigue.shapeSq_pos hn hp ⟨i,j,fun he ↦ hij (add_left_cancel he)⟩ hb
  have hpos : 0 < F 1 := div_pos
    (Finset.prod_pos fun i _ ↦ div_pos (sq_pos_of_pos (add_pos (hp i) hb)) (pow_pos (hp i) _))
    (pow_pos (mul_pos hb hQ) _)
  exact hpos.ne' hz.symm



private theorem stationary_comparison (hn : 0 < n) {g : Fin n → ℝ}
    (hg : ∀ i, 0 ≤ g i) (hne : ∃ i j, g i ≠ g j) {b : ℝ} (hb : 0 < b) :
    let L := fun p : ℝ × ℝ ↦ Fatigue.logLik (PGWFatigue.shifted g p.1) p.2 b
    let F := PGWFatigue.rationalProfile g b
    let S := {d ∈ Ioi (0 : ℝ) | deriv F d = 0}
    (∃ p ∈ Fatigue.domain, IsMaxOn L Fatigue.domain p) →
    S.Nonempty ∧ ∀ p ∈ Fatigue.domain, IsMaxOn L Fatigue.domain p ↔
      p.1 ∈ S ∧ p.2 = Fatigue.shape (PGWFatigue.shifted g p.1) b ∧ IsMaxOn F S p.1 := by
  intro L F S hex
  have hQ (d : ℝ) (hd : 0 < d) : 0 < PGWFatigue.Q g b d := by
    obtain ⟨i,j,hij⟩ := hne
    exact Fatigue.shapeSq_pos hn (fun i ↦ add_pos_of_pos_of_nonneg hd (hg i))
      ⟨i,j,fun he ↦ hij (add_left_cancel he)⟩ hb
  let opt (d : ℝ) := Fatigue.shape (PGWFatigue.shifted g d) b
  have hopt (d : ℝ) (hd : 0 < d) : 0 < opt d ∧ (opt d)^2 = PGWFatigue.Q g b d :=
    ⟨(Fatigue.heldScale_unique _ (hQ d hd)).1, (Fatigue.heldScale_unique _ (hQ d hd)).2.1⟩
  have hprofile (d : ℝ) (hd : 0 < d) : PGWFatigue.squaredLik g b (d,opt d) = F d := by
    rw [PGWFatigue.squared_identity hn hg hb hd (hopt d hd).1 (hQ d hd)]
    simp only [(hopt d hd).2, div_self (hQ d hd).ne', sub_self, exp_zero, mul_one, one_pow]
    rfl
  have hmono {p q : ℝ × ℝ} : L p ≤ L q ↔
      PGWFatigue.squaredLik g b p ≤ PGWFatigue.squaredLik g b q := by
    unfold PGWFatigue.squaredLik
    rw [exp_le_exp]
    have hnR : (0 : ℝ) < 2*n := by
      exact mul_pos two_pos (Nat.cast_pos.mpr hn)
    exact ⟨fun h ↦ mul_le_mul_of_nonneg_left (by dsimp [L] at h; linarith) hnR.le,
      fun h ↦ by have hh := (mul_le_mul_iff_right₀ hnR).mp h; dsimp [L]; linarith⟩
  have hwin (p : ℝ × ℝ) (hp : p ∈ Fatigue.domain) (hm : IsMaxOn L Fatigue.domain p) :
      p.1 ∈ S ∧ p.2 = opt p.1 ∧ IsMaxOn F S p.1 := by
    have hpos := (hopt p.1 hp.1).1
    have he : p.2 = opt p.1 := by
      by_contra hne'
      apply (Fatigue.heldScale_unique _ (hQ p.1 hp.1)).2.2 p.2 hp.2 hne' |>.not_ge
      exact hm (show (p.1,opt p.1) ∈ Fatigue.domain from ⟨hp.1,hpos⟩)
    have hmax : IsMaxOn F (Ioi 0) p.1 := by
      intro d hd
      have hh := hmono.mp (isMaxOn_iff.mp hm (d,opt d) ⟨hd,(hopt d hd).1⟩)
      rw [hprofile d hd, show p = (p.1,opt p.1) from Prod.ext rfl he,
        hprofile p.1 hp.1] at hh
      exact hh
    exact ⟨⟨hp.1,(hmax.isLocalMax (Ioi_mem_nhds hp.1)).deriv_eq_zero⟩,
      he, fun d hd ↦ hmax hd.1⟩
  obtain ⟨q,hq,hqm⟩ := hex
  have hqw := hwin q hq hqm
  refine ⟨⟨q.1,hqw.1⟩, fun p hp ↦ ⟨hwin p hp, ?_⟩⟩
  rintro ⟨hpS,he,hpm⟩ r hr
  apply (isMaxOn_iff.mp hqm r hr).trans
  apply hmono.mpr
  rw [show q = (q.1,opt q.1) from Prod.ext rfl hqw.2.1,
    show p = (p.1,opt p.1) from Prod.ext rfl he, hprofile _ hq.1, hprofile _ hp.1]
  exact hpm hqw.1

/-- With scale held, attainment follows the minimum-multiplicity test and
its critical rational comparison. The exceptional two-level critical
sample has a singleton even below the incidence threshold. -/
theorem held_beta (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) {b : ℝ} (hb : 0 < b) :
    (∀ (x : Fin n → ℝ) (m : ℝ), (∀ i, m ≤ x i) → (∃ i, x i = m) →
      let g := expanded w (fun i ↦ x i - m)
      let ell := fun p : ℝ × ℝ ↦ Fatigue.logLik (PGWFatigue.shifted g p.1) p.2 b
      let N := Fintype.card (Σ i, Fin (w i))
      let k := PGWFatigue.multiplicity g
      ((∃ p ∈ Fatigue.domain, IsMaxOn ell Fatigue.domain p) ↔
        (∃ i j, x i ≠ x j) ∧
          (3 * k < N ∨ (3 * k = N ∧
            ∃ d > 0, PGWFatigue.rationalProfile g b d = PGWFatigue.edgeFactor g b 0))) ∧
      ((∀ i, x i = m) →
        Tendsto (fun a ↦ Fatigue.logLik (PGWFatigue.shifted g b) a b) (𝓝[>] 0) atTop) ∧
      (N < 3 * k → Tendsto (PGWFatigue.rationalProfile g b) (𝓝[>] 0) atTop) ∧
      (N = 3 * k → 0 < PGWFatigue.edgeFactor g b 0 ∧
        Tendsto (PGWFatigue.rationalProfile g b) (𝓝[>] 0) (𝓝 (PGWFatigue.edgeFactor g b 0))) ∧
      ((∃ i j, x i ≠ x j) →
        let F := PGWFatigue.rationalProfile g b
        let S := {d ∈ Ioi (0 : ℝ) | deriv F d = 0}
        (∃ P : Polynomial ℝ, P ≠ 0 ∧ ∀ d > 0, deriv F d = 0 ↔ P.eval d = 0) ∧ S.Finite ∧
        ((∃ p ∈ Fatigue.domain, IsMaxOn ell Fatigue.domain p) →
          S.Nonempty ∧ ∀ p ∈ Fatigue.domain, IsMaxOn ell Fatigue.domain p ↔
            p.1 ∈ S ∧ p.2 = Fatigue.shape (PGWFatigue.shifted g p.1) b ∧
              IsMaxOn F S p.1))) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ∀ m, (∀ i, m ≤ x i) → (∃ i, x i = m) →
      let g := expanded w (fun i ↦ x i - m)
      let ell := fun p : ℝ × ℝ ↦ Fatigue.logLik (PGWFatigue.shifted g p.1) p.2 b
      (∃! p, p ∈ Fatigue.domain ∧ IsMaxOn ell Fatigue.domain p) ↔
        ∃ p ∈ Fatigue.domain, IsMaxOn ell Fatigue.domain p) ∧
    (b = 1 →
      let S : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0
      let L := fun z : ℝ × ℝ ↦ AE2Fatigue.likelihood (fun p : ℝ × ℝ ↦ ⟨p.1, b, -p.2⟩)
        (fun i : Fin 2 ↦ if i = 0 then 1 else 2) z (fun i ↦ if i = 0 then 0 else 1)
      ∃! z, z ∈ S ∧ IsMaxOn L S z) := by
  refine ⟨?_, ?_, ?_⟩
  · intro x m hmin hm g ell N k
    have hN := AE6Counts.expanded_card_pos hw hn
    have hg (i) : 0 ≤ g i := sub_nonneg.mpr (hmin _)
    have hz : ∃ i, g i = 0 := (AE6Counts.exists_expanded_iff hw _ (· = 0)).mpr
      (by obtain ⟨i, hi⟩ := hm; exact ⟨i, sub_eq_zero.mpr hi⟩)
    have hc := PGWFatigue.held_beta_criterion hN hg hz hb
    have hne : (∃ i j, g i ≠ g j) ↔ ∃ i j, x i ≠ x j := gap_nonconst_iff hw x m
    rw [hne] at hc
    obtain ⟨_, _, _, _, hcritical, hcollapse, _, hconst⟩ :=
      PGWFatigue.held_beta_failure hN hg hz hb
    refine ⟨hc, fun he ↦ (hconst (fun i ↦ sub_eq_zero.mpr (he _))).1,
      hcollapse, (fun he ↦ hcritical he.symm), ?_⟩
    intro hne'
    obtain ⟨P, hP, hzP, hfin⟩ := stationary_list hN hg (hne.mpr hne') hb
    exact ⟨⟨P, hP, hzP⟩, hfin, stationary_comparison hN hg (hne.mpr hne') hb⟩
  · intro hfive
    filter_upwards [AE3Fatigue.held_beta_ae_unique b hfive w hw] with x hu m hm ht g ell
    have he := winner hn hw hm ht Prod.snd (fun _ ↦ b) (fun p ↦ by
      change (0 < p.1 ∧ 0 < p.2) ↔ _
      simp only [hb, true_and, and_comm])
      (thresholdEquiv m) (AE3Fatigue.heldBeta b) (fun _ ↦ rfl)
    exact AE6Counts.existsUnique_iff_exists fun p q hp hq ↦
      (thresholdEquiv m).symm.injective (hu _ _ ((he p).mpr hp) ((he q).mpr hq))
  · rintro rfl
    exact AE3FatigueCritical.held_beta_critical_sample_unique

end

end UnivariateML.AE6Fatigue

end
