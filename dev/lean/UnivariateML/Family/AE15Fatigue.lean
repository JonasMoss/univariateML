module

public import UnivariateML.Family.AE6Fatigue
public import UnivariateML.Generic.AE11Occupied
public import Mathlib.FieldTheory.AlgebraicClosure

set_option linter.style.header false

/-!
# Algebraic height comparisons for held-scale Birnbaum–Saunders

Deviations: the theorem proves that the stationary gaps, profile heights and
critical trace lie in the ordered field of real algebraic numbers. It does
not implement a root-isolation algorithm or a representation of algebraic inputs.
-/

@[expose] public section

open Set Filter MeasureTheory Polynomial Real
open scoped Topology

namespace UnivariateML.AE15Fatigue

noncomputable section

private abbrev alg := algebraicClosure ℚ ℝ

private theorem avg_mem {n : ℕ} {f : Fin n → ℝ} (hf : ∀ i, f i ∈ alg) :
    Fatigue.avg f ∈ alg :=
  alg.div_mem (alg.sum_mem fun i _ ↦ hf i) (alg.natCast_mem n)

private theorem profile_mem {n : ℕ} {g : Fin n → ℝ} {b d : ℝ}
    (hg : ∀ i, g i ∈ alg) (hb : b ∈ alg) (hd : d ∈ alg) :
    PGWFatigue.rationalProfile g b d ∈ alg := by
  have ht (i : Fin n) : PGWFatigue.shifted g d i ∈ alg := alg.add_mem hd (hg i)
  have hh : Fatigue.H (PGWFatigue.shifted g d) ∈ alg := by
    unfold Fatigue.H Fatigue.reciprocalMean
    exact alg.inv_mem (avg_mem fun i ↦ alg.inv_mem (alg.add_mem (ht i) alg.zero_mem))
  have hq : PGWFatigue.Q g b d ∈ alg := by
    unfold PGWFatigue.Q Fatigue.shapeSq Fatigue.A
    exact alg.sub_mem (alg.add_mem (alg.div_mem (avg_mem ht) hb) (alg.div_mem hb hh))
      (alg.natCast_mem 2)
  unfold PGWFatigue.rationalProfile
  exact alg.div_mem (alg.prod_mem fun i _ ↦
    alg.div_mem (pow_mem (alg.add_mem (ht i) hb) 2) (pow_mem (ht i) 3))
    (pow_mem (alg.mul_mem hb hq) n)

private theorem edge_mem {n : ℕ} {g : Fin n → ℝ} {b d : ℝ}
    (hg : ∀ i, g i ∈ alg) (hb : b ∈ alg) (hd : d ∈ alg) :
    PGWFatigue.edgeFactor g b d ∈ alg := by
  classical
  have ht (i : Fin n) : PGWFatigue.shifted g d i ∈ alg := alg.add_mem hd (hg i)
  have hs (i : Fin n) : PGWFatigue.safeShift g d i ∈ alg := by
    unfold PGWFatigue.safeShift
    split
    · exact alg.one_mem
    · exact ht i
  have hr (i : Fin n) : (if g i = 0 then 1 else d / PGWFatigue.shifted g d i) ∈ alg := by
    split
    · exact alg.one_mem
    · exact alg.div_mem hd (ht i)
  unfold PGWFatigue.edgeFactor PGWFatigue.scaledResidual
  exact alg.div_mem (alg.prod_mem fun i _ ↦
    alg.div_mem (pow_mem (alg.add_mem (ht i) hb) 2) (pow_mem (hs i) 3))
    (pow_mem (avg_mem fun i ↦ alg.mul_mem (pow_mem (alg.sub_mem (ht i) hb) 2) (hr i)) n)

private def evalAlg (P : Polynomial alg) (d : ℝ) : ℝ :=
  (P.map (algebraMap alg ℝ)).eval d

private def RationalPositive (f : ℝ → ℝ) : Prop :=
  ∃ A B : Polynomial alg, ∀ d > 0, evalAlg B d ≠ 0 ∧ f d = evalAlg A d / evalAlg B d

private theorem rational_poly (A : Polynomial alg) : RationalPositive (fun t ↦ evalAlg A t) :=
  ⟨A, 1, fun _ _ ↦ by simp [evalAlg]⟩

private theorem rational_congr {f g : ℝ → ℝ} (he : ∀ x > 0, f x = g x)
    (hf : RationalPositive f) : RationalPositive g := by
  obtain ⟨A, B, h⟩ := hf
  exact ⟨A, B, fun x hx ↦ ⟨(h x hx).1, (he x hx).symm.trans (h x hx).2⟩⟩

private theorem rational_add {f g : ℝ → ℝ} (hf : RationalPositive f) (hg : RationalPositive g) :
    RationalPositive (fun t ↦ f t + g t) := by
  obtain ⟨A, B, hA⟩ := hf
  obtain ⟨C, D, hC⟩ := hg
  refine ⟨A * D + C * B, B * D, fun x hx ↦ ?_⟩
  obtain ⟨hB, hAB⟩ := hA x hx
  obtain ⟨hD, hCD⟩ := hC x hx
  unfold evalAlg at hB hD hAB hCD
  simp only [evalAlg, Polynomial.map_add, Polynomial.map_mul, Polynomial.eval_add,
    Polynomial.eval_mul, hAB, hCD]
  exact ⟨mul_ne_zero hB hD, by field_simp⟩

private theorem rational_mul {f g : ℝ → ℝ} (hf : RationalPositive f) (hg : RationalPositive g) :
    RationalPositive (fun t ↦ f t * g t) := by
  obtain ⟨A, B, hA⟩ := hf
  obtain ⟨C, D, hC⟩ := hg
  refine ⟨A * C, B * D, fun x hx ↦ ?_⟩
  obtain ⟨hB, hAB⟩ := hA x hx
  obtain ⟨hD, hCD⟩ := hC x hx
  unfold evalAlg at hB hD hAB hCD
  simp only [evalAlg, Polynomial.map_mul, Polynomial.eval_mul, hAB, hCD]
  exact ⟨mul_ne_zero hB hD, by rw [div_mul_div_comm]⟩

private theorem rational_inv {f : ℝ → ℝ} (hf : RationalPositive f) (hz : ∀ x > 0, f x ≠ 0) :
    RationalPositive (fun t ↦ (f t)⁻¹) := by
  obtain ⟨A, B, h⟩ := hf
  refine ⟨B, A, fun x hx ↦ ?_⟩
  change evalAlg A x ≠ 0 ∧ (f x)⁻¹ = evalAlg B x / evalAlg A x
  rw [(h x hx).2]
  exact ⟨fun he ↦ hz x hx (by rw [(h x hx).2, he, zero_div]), inv_div _ _⟩

private theorem rational_const (c : ℝ) (hc : c ∈ alg) : RationalPositive (fun _ ↦ c) :=
  rational_congr (fun _ _ ↦ by simp [evalAlg]) (rational_poly (Polynomial.C (⟨c, hc⟩ : alg)))

private theorem rational_shift (c : ℝ) (hc : c ∈ alg) :
    RationalPositive (fun x ↦ x + c) :=
  rational_congr (fun _ _ ↦ by simp [evalAlg])
    (rational_poly (Polynomial.X + Polynomial.C (⟨c, hc⟩ : alg)))

private theorem rational_pow {f : ℝ → ℝ} (hf : RationalPositive f) (k : ℕ) :
    RationalPositive (fun t ↦ (f t) ^ k) := by
  induction k with
  | zero => simpa only [pow_zero] using rational_const 1 alg.one_mem
  | succ k hk => simpa only [pow_succ] using rational_mul hk hf

private theorem rational_sum {J : Type*} {f : J → ℝ → ℝ} (S : Finset J)
    (hf : ∀ i ∈ S, RationalPositive (f i)) :
    RationalPositive (fun t ↦ ∑ i ∈ S, f i t) := by
  classical
  induction S using Finset.induction_on with
  | empty => simpa only [Finset.sum_empty] using rational_const 0 alg.zero_mem
  | insert i S hi ih =>
    simp only [Finset.sum_insert hi]
    exact rational_add (hf i (Finset.mem_insert_self i S))
      (ih fun j hj ↦ hf j (Finset.mem_insert_of_mem hj))

private theorem rational_prod {J : Type*} {f : J → ℝ → ℝ} (S : Finset J)
    (hf : ∀ i ∈ S, RationalPositive (f i)) :
    RationalPositive (fun t ↦ ∏ i ∈ S, f i t) := by
  classical
  induction S using Finset.induction_on with
  | empty => simpa only [Finset.prod_empty] using rational_const 1 alg.one_mem
  | insert i S hi ih =>
    simp only [Finset.prod_insert hi]
    exact rational_mul (hf i (Finset.mem_insert_self i S))
      (ih fun j hj ↦ hf j (Finset.mem_insert_of_mem hj))

private theorem rationalProfile_rational (hn : 0 < n) {g : Fin n → ℝ} (hg : ∀ i, 0 ≤ g i)
    (hne : ∃ i j, g i ≠ g j) {b : ℝ} (hb : 0 < b)
    (hgalg : ∀ i, g i ∈ alg) (hbalg : b ∈ alg) :
    RationalPositive (PGWFatigue.rationalProfile g b) := by
  have hp (d : ℝ) (hd : 0 < d) (i : Fin n) : 0 < PGWFatigue.shifted g d i :=
    add_pos_of_pos_of_nonneg hd (hg i)
  have hQ (d : ℝ) (hd : 0 < d) : 0 < PGWFatigue.Q g b d := by
    obtain ⟨i,j,hij⟩ := hne
    exact Fatigue.shapeSq_pos hn (hp d hd) ⟨i,j,fun he ↦ hij (add_left_cancel he)⟩ hb
  have hden : RationalPositive (fun d ↦ b * PGWFatigue.Q g b d) := by
    apply rational_mul (rational_const b hbalg)
    apply rational_congr (f := fun d ↦ Fatigue.avg (fun i ↦ (PGWFatigue.shifted g d i - b) ^ 2 /
      (PGWFatigue.shifted g d i * b)))
    · intro d hd
      exact (Fatigue.shapeSq_eq_mean_square hn (hp d hd) hb).symm
    · unfold Fatigue.avg
      simp only [div_eq_mul_inv]
      apply rational_mul _ (rational_const ((n : ℝ)⁻¹) (alg.inv_mem (alg.natCast_mem n)))
      apply rational_sum
      intro i _
      refine rational_mul (rational_pow ?_ 2) (rational_inv
        (rational_mul (rational_shift (g i) (hgalg i)) (rational_const b hbalg))
        (fun d hd ↦ (mul_pos (hp d hd i) hb).ne'))
      exact rational_congr (f := fun d ↦ d + (g i - b)) (fun d hd ↦ by
        unfold PGWFatigue.shifted
        ring) (rational_shift (g i - b) (alg.sub_mem (hgalg i) hbalg))
  unfold PGWFatigue.rationalProfile
  simp only [div_eq_mul_inv]
  apply rational_mul _ (rational_inv (rational_pow hden n)
    (fun d hd ↦ (pow_pos (mul_pos hb (hQ d hd)) _).ne'))
  apply rational_prod
  intro i _
  refine rational_mul (rational_pow ?_ 2)
    (rational_inv (rational_pow (rational_shift (g i) (hgalg i)) 3)
      (fun d hd ↦ (pow_pos (hp d hd i) _).ne'))
  exact rational_congr (f := fun d ↦ d + (g i + b)) (fun d hd ↦ by
    unfold PGWFatigue.shifted
    ring) (rational_shift (g i + b) (alg.add_mem (hgalg i) hbalg))

private theorem stationary_polynomial {f : ℝ → ℝ} (hf : RationalPositive f)
    (hne : ¬ EqOn f (fun _ ↦ f 1) (Ioi 0)) :
    ∃ P : Polynomial alg, P ≠ 0 ∧ (∀ d > 0, deriv f d = 0 ↔ evalAlg P d = 0) := by
  obtain ⟨U, V, hUV⟩ := hf
  let P := U.derivative * V - U * V.derivative
  have hd (d : ℝ) (hd : 0 < d) :
      HasDerivAt f (evalAlg P d / evalAlg V d ^ 2) d := by
    have h := ((U.map (algebraMap alg ℝ)).hasDerivAt d).div
      ((V.map (algebraMap alg ℝ)).hasDerivAt d) (hUV d hd).1
    have he : (fun t ↦ evalAlg U t / evalAlg V t) =ᶠ[𝓝 d] f :=
      (show ∀ᶠ t : ℝ in 𝓝 d, 0 < t from Ioi_mem_nhds hd).mono fun t ht ↦ (hUV t ht).2.symm
    simpa only [P, evalAlg, Polynomial.map_sub, Polynomial.map_mul, Polynomial.eval_sub,
      Polynomial.eval_mul, Polynomial.derivative_map] using h.congr_of_eventuallyEq he.symm
  have hiff (d : ℝ) (h : 0 < d) : deriv f d = 0 ↔ evalAlg P d = 0 := by
    rw [(hd d h).deriv, div_eq_zero_iff]
    exact or_iff_left (pow_ne_zero _ (hUV d h).1)
  refine ⟨P, ?_, hiff⟩
  intro h
  apply hne
  exact isOpen_Ioi.eqOn_of_deriv_eq (convex_Ioi (0 : ℝ)).isPreconnected
    (fun d h ↦ (hd d h).differentiableAt.differentiableWithinAt)
    (differentiableOn_const _) (fun d h' ↦ by
      rw [deriv_const]
      exact (hiff d h').mpr (by simp [h, evalAlg])) one_pos rfl

private theorem algebraic_of_root {P : Polynomial alg} (hP : P ≠ 0) {d : ℝ}
    (hd : evalAlg P d = 0) : IsAlgebraic ℚ d := by
  have h : IsAlgebraic alg d := ⟨P, hP, by rwa [Polynomial.aeval_def, Polynomial.eval₂_eq_eval_map]⟩
  by_contra hn
  exact ((Algebra.IsAlgebraic.transcendental_iff ℚ alg).mp hn) h

/-- The squared profiled heights at algebraic gaps, and the normalized critical
face at gap zero, are algebraic over the rationals. -/
private theorem held_beta_algebraic_heights {n : ℕ} {g : Fin n → ℝ} {b : ℝ}
    (hg : ∀ i, IsAlgebraic ℚ (g i)) (hb : IsAlgebraic ℚ b) :
    (∀ d : ℝ, IsAlgebraic ℚ d → IsAlgebraic ℚ (PGWFatigue.rationalProfile g b d)) ∧
    IsAlgebraic ℚ (PGWFatigue.edgeFactor g b 0) := by
  have hg' i : g i ∈ alg := mem_algebraicClosure_iff.mpr (hg i)
  have hb' : b ∈ alg := mem_algebraicClosure_iff.mpr hb
  exact ⟨fun d hd ↦ mem_algebraicClosure_iff.mp
    (profile_mem hg' hb' (mem_algebraicClosure_iff.mpr hd)),
    mem_algebraicClosure_iff.mp (edge_mem hg' hb' alg.zero_mem)⟩


private theorem isolate_root {P : Polynomial ℝ} (hP : P ≠ 0) (d : ℝ) :
    ∃ u v : ℚ, (u : ℝ) < d ∧ d < (v : ℝ) ∧
      ∀ t ∈ Ioo (u : ℝ) (v : ℝ), P.eval t = 0 → t = d := by
  let T := {t : ℝ | P.eval t = 0} \ {d}
  have hT : T.Finite := (Polynomial.finite_setOfPred_isRoot hP).subset
    (fun _ ht ↦ ht.1)
  have hd : d ∈ Tᶜ := fun ht ↦ ht.2 rfl
  obtain ⟨r, hr, hball⟩ := Metric.isOpen_iff.mp hT.isClosed.isOpen_compl d hd
  obtain ⟨u, hlu, hud⟩ := exists_rat_btwn (show d - r < d by linarith)
  obtain ⟨v, hdv, hvu⟩ := exists_rat_btwn (show d < d + r by linarith)
  refine ⟨u, v, hud, hdv, fun t ht hz ↦ ?_⟩
  have htb : t ∈ Metric.ball d r := by
    rw [Metric.mem_ball, Real.dist_eq, abs_lt]
    exact ⟨by linarith [ht.1], by linarith [ht.2]⟩
  by_contra htd
  exact (hball htb) ⟨hz, htd⟩

/-- For algebraic data and held scale every positive stationary gap, its
profile height, and the normalized critical face are algebraic over ℚ. -/
private theorem held_beta_algebraic_stationary {n : ℕ} (hn : 0 < n)
    {g : Fin n → ℝ} (hg : ∀ i, 0 ≤ g i) (hne : ∃ i j, g i ≠ g j)
    {b : ℝ} (hb : 0 < b) (hga : ∀ i, IsAlgebraic ℚ (g i)) (hba : IsAlgebraic ℚ b) :
    (∀ d > 0, deriv (PGWFatigue.rationalProfile g b) d = 0 →
      IsAlgebraic ℚ d ∧ IsAlgebraic ℚ (PGWFatigue.rationalProfile g b d)) ∧
      IsAlgebraic ℚ (PGWFatigue.edgeFactor g b 0) ∧
    (∃ P : Polynomial ℝ, P ≠ 0 ∧ (∀ j, IsAlgebraic ℚ (P.coeff j)) ∧
      (∀ d > 0, deriv (PGWFatigue.rationalProfile g b) d = 0 ↔ P.eval d = 0) ∧
      ∀ d : ℝ, ∃ u v : ℚ, (u : ℝ) < d ∧ d < (v : ℝ) ∧
        ∀ t ∈ Ioo (u : ℝ) (v : ℝ), P.eval t = 0 → t = d) := by
  let F := PGWFatigue.rationalProfile g b
  have hnonconst : ¬ EqOn F (fun _ ↦ F 1) (Ioi 0) := by
    intro hconst
    have ht : Tendsto F atTop (𝓝 0) := PGWFatigue.infinite_threshold hn hg hb
    have he : F =ᶠ[atTop] fun _ ↦ F 1 :=
      (eventually_gt_atTop (0 : ℝ)).mono fun d hd ↦ hconst hd
    have hz := tendsto_nhds_unique ht (tendsto_const_nhds.congr' he.symm)
    have hp (i : Fin n) : 0 < PGWFatigue.shifted g 1 i :=
      add_pos_of_pos_of_nonneg one_pos (hg i)
    have hQ : 0 < PGWFatigue.Q g b 1 := by
      obtain ⟨i, j, hij⟩ := hne
      exact Fatigue.shapeSq_pos hn hp ⟨i, j, fun he ↦ hij (add_left_cancel he)⟩ hb
    have hpos : 0 < F 1 := div_pos
      (Finset.prod_pos fun i _ ↦ div_pos (sq_pos_of_pos (add_pos (hp i) hb)) (pow_pos (hp i) _))
      (pow_pos (mul_pos hb hQ) _)
    exact hpos.ne' hz.symm
  obtain ⟨P, hP, hroots⟩ := stationary_polynomial
    (rationalProfile_rational hn hg hne hb
      (fun i ↦ mem_algebraicClosure_iff.mpr (hga i)) (mem_algebraicClosure_iff.mpr hba)) hnonconst
  obtain ⟨hval, hedge⟩ := held_beta_algebraic_heights hga hba
  refine ⟨?_, hedge, ?_⟩
  · intro d hd hs
    have ha := algebraic_of_root hP ((hroots d hd).mp hs)
    exact ⟨ha, hval d ha⟩
  · have hmap : P.map (algebraMap alg ℝ) ≠ 0 := Polynomial.map_ne_zero hP
    refine ⟨_, hmap, ?_, hroots, isolate_root hmap⟩
    intro j
    rw [Polynomial.coeff_map]
    exact mem_algebraicClosure_iff.mp (P.coeff j).property


/-- The held-scale attainment, stationary comparison and uniqueness branches,
with algebraic stationary gaps, heights and critical trace on algebraic input. -/
theorem held_beta {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts)) {b : ℝ} (hb : 0 < b) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    (∀ (x : Fin n → ℝ) (m : ℝ), (∀ i, m ≤ x i) → (∃ i, x i = m) →
      let g := AE5Lomax.expanded w (fun i ↦ x i - m)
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
    (∀ (x : Fin n → ℝ) (m : ℝ), (∀ i, m ≤ x i) → (∃ i, x i = m) →
      (∃ i j, x i ≠ x j) → (∀ i, IsAlgebraic ℚ (x i)) → IsAlgebraic ℚ b →
      let g := AE5Lomax.expanded w (fun i ↦ x i - m)
      (∀ d > 0, deriv (PGWFatigue.rationalProfile g b) d = 0 →
        IsAlgebraic ℚ d ∧ IsAlgebraic ℚ (PGWFatigue.rationalProfile g b d)) ∧
        IsAlgebraic ℚ (PGWFatigue.edgeFactor g b 0) ∧
      (∃ P : Polynomial ℝ, P ≠ 0 ∧ (∀ j, IsAlgebraic ℚ (P.coeff j)) ∧
        (∀ d > 0, deriv (PGWFatigue.rationalProfile g b) d = 0 ↔ P.eval d = 0) ∧
        ∀ d : ℝ, ∃ u v : ℚ, (u : ℝ) < d ∧ d < (v : ℝ) ∧
          ∀ t ∈ Ioo (u : ℝ) (v : ℝ), P.eval t = 0 → t = d) ∧
      (3 * PGWFatigue.multiplicity g = Fintype.card (Σ i, Fin (w i)) →
        let F := PGWFatigue.rationalProfile g b
        let L := fun p : ℝ × ℝ ↦ Fatigue.logLik (PGWFatigue.shifted g p.1) p.2 b
        (∃ p ∈ Fatigue.domain, IsMaxOn L Fatigue.domain p) ↔
          ∃ d > 0, deriv F d = 0 ∧ PGWFatigue.edgeFactor g b 0 ≤ F d)) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ∀ m, (∀ i, m ≤ x i) → (∃ i, x i = m) →
      let g := AE5Lomax.expanded w (fun i ↦ x i - m)
      let ell := fun p : ℝ × ℝ ↦ Fatigue.logLik (PGWFatigue.shifted g p.1) p.2 b
      (∃! p, p ∈ Fatigue.domain ∧ IsMaxOn ell Fatigue.domain p) ↔
        ∃ p ∈ Fatigue.domain, IsMaxOn ell Fatigue.domain p) ∧
    (b = 1 →
      let S : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0
      let L := fun z : ℝ × ℝ ↦ AE2Fatigue.likelihood (fun p : ℝ × ℝ ↦ ⟨p.1, b, -p.2⟩)
        (fun i : Fin 2 ↦ if i = 0 then 1 else 2) z (fun i ↦ if i = 0 then 0 else 1)
      ∃! z, z ∈ S ∧ IsMaxOn L S z) := by
  intro n w
  have hw : ∀ i, 0 < w i := AE11Occupied.counts_pos counts
  obtain ⟨hbranches, hae, hsample⟩ := AE6Fatigue.held_beta w hw hn hb
  refine ⟨hbranches, ?_, hae, hsample⟩
  intro x m hmin hm hne hx hba g
  have hma : IsAlgebraic ℚ m := by
    obtain ⟨i, hi⟩ := hm
    exact hi ▸ hx i
  have hga : ∀ j, IsAlgebraic ℚ (g j) := by
    intro j
    refine mem_algebraicClosure_iff.mp (alg.sub_mem ?_ (mem_algebraicClosure_iff.mpr hma))
    exact mem_algebraicClosure_iff.mpr (hx _)
  have hgp (j) : 0 ≤ g j := sub_nonneg.mpr (hmin _)
  have hgn : ∃ i j, g i ≠ g j := by
    obtain ⟨i, j, hij⟩ := (AE6Counts.nonconstant_expanded_iff hw x).mpr hne
    refine ⟨i, j, fun h ↦ hij ?_⟩
    change AE5Lomax.expanded w x i - m = AE5Lomax.expanded w x j - m at h
    linarith
  have hN := AE6Counts.expanded_card_pos hw hn
  obtain ⟨hvals, hface, hpoly⟩ := held_beta_algebraic_stationary hN hgp hgn hb hga hba
  refine ⟨hvals, hface, hpoly, ?_⟩
  intro hcritical F L
  have hzero : ∃ i, g i = 0 :=
    (AE6Counts.exists_expanded_iff hw _ (· = 0)).mpr
      (by obtain ⟨i, hi⟩ := hm; exact ⟨i, sub_eq_zero.mpr hi⟩)
  obtain ⟨_, hInf, _, _, hEdge, _, hfailure, _⟩ :=
    PGWFatigue.held_beta_failure hN hgp hzero hb
  obtain ⟨hepos, hlim⟩ := hEdge hcritical
  have henv := (hfailure hgn).1
  have hbranch := hbranches x m hmin hm
  constructor
  · rintro ⟨p, hp, hmax⟩
    have hs := ((hbranch.2.2.2.2 hne).2.2 ⟨p, hp, hmax⟩).2 p hp
    refine ⟨p.1, hp.1, ((hs.mp hmax).1).2, ?_⟩
    apply le_of_tendsto hlim
    filter_upwards [(show ∀ᶠ d : ℝ in 𝓝[>] 0, d ∈ Ioi 0 from self_mem_nhdsWithin)] with d hd
    obtain ⟨a, ha, he⟩ := (henv d hd).2
    have hq : (d, a) ∈ Fatigue.domain := ⟨hd, ha⟩
    have hL : L (d, a) ≤ L p := hmax hq
    have hscaled : PGWFatigue.squaredLik g b (d, a) ≤ PGWFatigue.squaredLik g b p := by
      unfold PGWFatigue.squaredLik
      apply Real.exp_le_exp.mpr
      apply mul_le_mul_of_nonneg_left _ (by positivity)
      dsimp [L] at hL
      linarith
    calc
      F d = PGWFatigue.squaredLik g b (d, a) := he.symm
      _ ≤ PGWFatigue.squaredLik g b p := hscaled
      _ ≤ F p.1 := (henv p.1 hp.1).1 p.2 hp.2
  · rintro ⟨d, hd, _, hcmp⟩
    apply hbranch.1.mpr
    refine ⟨hne, Or.inr ⟨hcritical, ?_⟩⟩
    change PGWFatigue.edgeFactor g b 0 ≤ F d at hcmp
    rcases hcmp.eq_or_lt with heq | hlt
    · exact ⟨d, hd, heq.symm⟩
    obtain ⟨U, hU⟩ := eventually_atTop.mp (hInf.eventually (Iio_mem_nhds hepos))
    let R := max U d
    have hdR : d ≤ R := le_max_right _ _
    have hR : F R < PGWFatigue.edgeFactor g b 0 := hU R (le_max_left _ _)
    obtain ⟨P, Q, hPQ⟩ := rationalProfile_rational hN hgp hgn hb
      (fun j ↦ mem_algebraicClosure_iff.mpr (hga j)) (mem_algebraicClosure_iff.mpr hba)
    have hc : ContinuousOn F (Icc d R) := by
      have hcont (U : Polynomial alg) : Continuous (evalAlg U) :=
        Differentiable.continuous fun t ↦
          ((U.map (algebraMap alg ℝ)).hasDerivAt t).differentiableAt
      have hquotient : ContinuousOn (fun t ↦ evalAlg P t / evalAlg Q t) (Icc d R) :=
        (hcont P).continuousOn.div (hcont Q).continuousOn
          (fun t ht ↦ (hPQ t (hd.trans_le ht.1)).1)
      exact hquotient.congr (fun t ht ↦ (hPQ t (hd.trans_le ht.1)).2)
    obtain ⟨t, ht, hte⟩ := intermediate_value_Icc' hdR hc
      (show PGWFatigue.edgeFactor g b 0 ∈ Icc (F R) (F d) from ⟨hR.le, hlt.le⟩)
    exact ⟨t, hd.trans_le ht.1, hte⟩

end

end UnivariateML.AE15Fatigue

end
