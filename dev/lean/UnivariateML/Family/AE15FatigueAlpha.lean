module

public import UnivariateML.Family.AE6Fatigue
public import UnivariateML.Generic.AE11Occupied
public import Mathlib.Algebra.MvPolynomial.Eval
public import Mathlib.Analysis.Calculus.Deriv.Prod

set_option linter.style.header false

/-!
# Stationary set at held Birnbaum–Saunders shape

Deviations: the two polynomial equations and constancy along differentiable
arcs are formalized. Finiteness of the semialgebraically connected component
decomposition and the construction of piecewise differentiable arcs remain open.
-/

@[expose] public section

open Set Filter MeasureTheory Real
open scoped Topology

namespace UnivariateML.AE15FatigueAlpha

noncomputable section

private theorem gap_score (a d b g : ℝ) (ha : 0 < a) (hb : 0 < b) (ht : 0 < d+g) :
    HasDerivAt (fun z ↦ Fatigue.logDensity a b (z+g))
      (1/(d+g+b) - 3/(2*(d+g)) - (1/b - b/(d+g)^2)/(2*a^2)) d := by
  have hd : HasDerivAt (fun z : ℝ ↦ z+g) 1 d := (hasDerivAt_id d).add_const g
  have h1 := (hd.add_const b).log (add_pos ht hb).ne'
  have h2 := ((hd.log ht.ne').const_mul 3).div_const 2
  have h3 := (((hd.div_const b).add ((hasDerivAt_const d b).div hd ht.ne')).sub_const 2)
    |>.div_const (2*a^2)
  unfold Fatigue.logDensity
  convert ((((h1.sub h2).sub_const (log b / 2)).sub_const (log (2*a))).sub_const
    (log (2*π)/2)).sub h3 using 1
  field_simp [ha.ne', hb.ne', ht.ne', (add_pos ht hb).ne']
  ring

private theorem scale_score (a t b : ℝ) (ha : 0 < a) (hb : 0 < b) (ht : 0 < t) :
    HasDerivAt (fun z ↦ Fatigue.logDensity a z t)
      (1/(t+b) - 1/(2*b) - (1/t - t/b^2)/(2*a^2)) b := by
  have hd := hasDerivAt_id b
  have h1 := (hd.const_add t).log (add_pos ht hb).ne'
  have h2 := (hd.log hb.ne').div_const 2
  have h3 := ((((hasDerivAt_const b t).div hd hb.ne').add (hd.div_const t)).sub_const 2)
    |>.div_const (2*a^2)
  unfold Fatigue.logDensity
  convert ((((h1.sub_const (3*log t/2)).sub h2).sub_const (log (2*a))).sub_const
    (log (2*π)/2)).sub h3 using 1
  · rfl
  · simp only [id_eq, zero_mul, mul_one, zero_sub]
    field_simp [ha.ne', hb.ne', ht.ne', (add_pos ht hb).ne']
    ring

private theorem sum_numerator {n : ℕ} (p q : Fin n → ℝ) (hq : ∀ i, q i ≠ 0) :
    (∑ i, p i / q i) = (∑ j, p j * ∏ i ∈ Finset.univ.erase j, q i) / (∏ i, q i) := by
  classical
  rw [Finset.sum_div]
  apply Finset.sum_congr rfl
  intro j _
  rw [← Finset.mul_prod_erase Finset.univ q (Finset.mem_univ j)]
  field_simp [hq j, Finset.prod_ne_zero_iff.mpr (fun i _ ↦ hq i :
    ∀ i ∈ Finset.univ.erase j, q i ≠ 0)]

private def likelihood {n : ℕ} (g : Fin n → ℝ) (a : ℝ) (p : ℝ × ℝ) : ℝ :=
  Fatigue.logLik (PGWFatigue.shifted g p.1) a p.2

private theorem likelihood_diff {n : ℕ} (hn : 0 < n) {g : Fin n → ℝ}
    (hg : ∀ i, 0 ≤ g i) {a : ℝ} (ha : 0 < a) {p : ℝ × ℝ}
    (hp : p ∈ Fatigue.domain) : DifferentiableAt ℝ (likelihood g a) p := by
  have hd : 0 < p.1 := hp.1
  have hb : 0 < p.2 := hp.2
  have he : likelihood g a = fun q ↦ (∑ i, Fatigue.logDensity a q.2 (q.1+g i)) / n := by
    funext q
    exact Fatigue.logLik_eq_avg_logDensity hn _ ha _
  rw [he]
  have h (i : Fin n) :
      DifferentiableAt ℝ (fun q : ℝ × ℝ ↦ Fatigue.logDensity a q.2 (q.1+g i)) p := by
    have ht : 0 < p.1 + g i := add_pos_of_pos_of_nonneg hd (hg i)
    have htb := add_pos ht hb
    unfold Fatigue.logDensity
    fun_prop (disch := positivity)
  have hs : DifferentiableAt ℝ
      (fun q : ℝ × ℝ ↦ ∑ i, Fatigue.logDensity a q.2 (q.1+g i)) p :=
    DifferentiableAt.fun_sum (fun i _ ↦ h i)
  simpa only [div_eq_mul_inv] using hs.mul_const ((n : ℝ)⁻¹)

private theorem partials_iff {L : ℝ × ℝ → ℝ} {p : ℝ × ℝ}
    (hL : DifferentiableAt ℝ L p) :
    fderiv ℝ L p = 0 ↔
      deriv (fun d ↦ L (d,p.2)) p.1 = 0 ∧ deriv (fun b ↦ L (p.1,b)) p.2 = 0 := by
  have hd := ((hasDerivAt_id p.1).prodMk (hasDerivAt_const p.1 p.2))
  have hb := ((hasDerivAt_const p.2 p.1).prodMk (hasDerivAt_id p.2))
  have h1 : HasDerivAt (fun d ↦ L (d,p.2)) (fderiv ℝ L p (1,0)) p.1 := by
    exact hL.hasFDerivAt.comp_hasDerivAt p.1 hd
  have h2 : HasDerivAt (fun b ↦ L (p.1,b)) (fderiv ℝ L p (0,1)) p.2 := by
    exact hL.hasFDerivAt.comp_hasDerivAt p.2 hb
  rw [h1.deriv, h2.deriv]
  constructor
  · intro hz
    rw [hz]
    simp
  · rintro ⟨h1,h2⟩
    apply ContinuousLinearMap.ext
    intro q
    have hq : q = q.1 • ((1 : ℝ), (0 : ℝ)) + q.2 • ((0 : ℝ), (1 : ℝ)) := by
      ext <;> simp
    calc
      fderiv ℝ L p q = fderiv ℝ L p (q.1 • (1,0) + q.2 • (0,1)) := congrArg _ hq
      _ = 0 := by rw [map_add, map_smul, map_smul, h1, h2, smul_zero, smul_zero, add_zero]

private theorem stationary_polynomials {n : ℕ} (hn : 0 < n) (g : Fin n → ℝ)
    (hg : ∀ i, 0 ≤ g i) {a : ℝ} (ha : 0 < a) :
    ∃ P Q : MvPolynomial (Fin 2) ℝ, ∀ p : ℝ × ℝ, p ∈ Fatigue.domain →
      (fderiv ℝ (likelihood g a) p = 0 ↔
        MvPolynomial.eval ![p.1,p.2] P = 0 ∧ MvPolynomial.eval ![p.1,p.2] Q = 0) := by
  classical
  let b : MvPolynomial (Fin 2) ℝ := MvPolynomial.X 1
  let t (i : Fin n) : MvPolynomial (Fin 2) ℝ := MvPolynomial.X 0 + MvPolynomial.C (g i)
  let c : MvPolynomial (Fin 2) ℝ := MvPolynomial.C (a^2)
  let den (i : Fin n) := 2*c*b^2*(t i)^2*(t i+b)
  let pd (i : Fin n) := 2*c*b^2*(t i)^2 - 3*c*b^2*t i*(t i+b) -
    b*(t i)^2*(t i+b) + b^3*(t i+b)
  let pb (i : Fin n) := 2*c*b^2*(t i)^2 - c*b*(t i)^2*(t i+b) +
    (t i)^3*(t i+b) - b^2*t i*(t i+b)
  let clear (f : Fin n → MvPolynomial (Fin 2) ℝ) :=
    ∑ j, f j * ∏ i ∈ Finset.univ.erase j, den i
  refine ⟨clear pd, clear pb, ?_⟩
  intro p hp
  have hd : 0 < p.1 := hp.1
  have hb : 0 < p.2 := hp.2
  have ht (i : Fin n) : 0 < p.1 + g i := add_pos_of_pos_of_nonneg hd (hg i)
  have hs (i : Fin n) : 0 < p.1 + g i + p.2 := add_pos (ht i) hb
  let E := MvPolynomial.eval ![p.1,p.2]
  have hden (i : Fin n) : E (den i) ≠ 0 := by
    dsimp [E, den, b, t, c]
    simp only [map_mul, map_pow, map_ofNat, MvPolynomial.eval_C, MvPolynomial.eval_X,
      map_add, Matrix.cons_val_zero, Matrix.cons_val_one]
    exact (mul_pos (mul_pos (mul_pos (mul_pos two_pos (sq_pos_of_pos ha))
      (sq_pos_of_pos hb)) (sq_pos_of_pos (ht i))) (hs i)).ne'
  have hD (i : Fin n) :
      HasDerivAt (fun d ↦ Fatigue.logDensity a p.2 (d+g i)) (E (pd i) / E (den i)) p.1 := by
    convert gap_score a p.1 p.2 (g i) ha hb (ht i) using 1
    dsimp [E, den, pd, b, t, c]
    simp only [map_add, map_sub, map_mul, map_pow, map_ofNat, MvPolynomial.eval_C,
      MvPolynomial.eval_X, Matrix.cons_val_zero, Matrix.cons_val_one]
    field_simp [hb.ne', (ht i).ne', (hs i).ne', ha.ne']
    ring
  have hB (i : Fin n) :
      HasDerivAt (fun b ↦ Fatigue.logDensity a b (p.1+g i)) (E (pb i) / E (den i)) p.2 := by
    convert scale_score a (p.1+g i) p.2 ha hb (ht i) using 1
    dsimp [E, den, pb, b, t, c]
    simp only [map_add, map_sub, map_mul, map_pow, map_ofNat, MvPolynomial.eval_C,
      MvPolynomial.eval_X, Matrix.cons_val_zero, Matrix.cons_val_one]
    field_simp [hb.ne', (ht i).ne', (hs i).ne', ha.ne']
    ring
  have he : likelihood g a = fun q ↦ (∑ i, Fatigue.logDensity a q.2 (q.1+g i)) / n := by
    funext q
    exact Fatigue.logLik_eq_avg_logDensity hn _ ha _
  have hdn : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  have hnorm : (∏ i, E (den i)) ≠ 0 := Finset.prod_ne_zero_iff.mpr fun i _ ↦ hden i
  have hsum (f : Fin n → MvPolynomial (Fin 2) ℝ) :
      (∑ i, E (f i) / E (den i)) / (n : ℝ) = 0 ↔ E (clear f) = 0 := by
    rw [sum_numerator _ _ hden, div_eq_zero_iff, or_iff_left hdn,
      div_eq_zero_iff, or_iff_left hnorm]
    simp only [clear, map_sum, map_mul, map_prod]
  rw [partials_iff (likelihood_diff hn hg ha hp)]
  exact and_congr
    (by rw [he, ((HasDerivAt.fun_sum (fun i _ ↦ hD i)).div_const (n : ℝ)).deriv]; exact hsum pd)
    (by rw [he, ((HasDerivAt.fun_sum (fun i _ ↦ hB i)).div_const (n : ℝ)).deriv]; exact hsum pb)

private theorem constant_on_arc {n : ℕ} (hn : 0 < n) (g : Fin n → ℝ)
    (hg : ∀ i, 0 ≤ g i) {a : ℝ} (ha : 0 < a) (u v : ℝ) (h : u ≤ v)
    (p : ℝ → ℝ × ℝ) (hD : DifferentiableOn ℝ p (Icc u v))
    (hS : ∀ t ∈ Icc u v, p t ∈ Fatigue.domain ∧ fderiv ℝ (likelihood g a) (p t) = 0) :
    likelihood g a (p u) = likelihood g a (p v) := by
  have hder (t : ℝ) (ht : t ∈ Icc u v) :
      HasDerivWithinAt (likelihood g a ∘ p) 0 (Icc u v) t := by
    have H := (likelihood_diff hn hg ha (hS t ht).1).hasFDerivAt
    have H' := H.comp_hasDerivWithinAt t (hD t ht).hasDerivWithinAt
    simpa only [(hS t ht).2, zero_apply] using H'
  have ht : v ∈ Icc u v := ⟨h, le_rfl⟩
  exact (constant_of_has_deriv_right_zero (f := likelihood g a ∘ p)
    (fun t ht ↦ (hder t ht).continuousWithinAt)
    (fun t ht ↦ (hder t (mem_Icc_of_Ico ht)).mono_of_mem_nhdsWithin
      (Icc_mem_nhdsGE_of_mem ht)) v ht).symm

/-- The held-shape stationary locus is cut out by two polynomials on the
finite domain. The likelihood is constant along every differentiable
stationary arc. The existence and five-level uniqueness assertions are
included on the occupied count chart. -/
theorem held_alpha {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts)) {a : ℝ} (ha : 0 < a) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let G := fun (x : Fin n → ℝ) (m : ℝ) ↦ AE5Lomax.expanded w (fun i ↦ x i - m)
    let L := fun (x : Fin n → ℝ) (m : ℝ) (p : ℝ × ℝ) ↦
      Fatigue.logLik (PGWFatigue.shifted (G x m) p.1) a p.2
    (∀ (x : Fin n → ℝ) m, (∀ i, m ≤ x i) → (∃ i, x i = m) →
      ((∃ p ∈ Fatigue.domain, IsMaxOn (L x m) Fatigue.domain p) ↔ ∃ i, m < x i) ∧
      ((∀ i, x i = m) →
        Tendsto (fun d ↦ Fatigue.logLik (PGWFatigue.shifted (G x m) d) a d) (𝓝[>] 0) atTop) ∧
      (∃ P Q : MvPolynomial (Fin 2) ℝ, ∀ p : ℝ × ℝ, p ∈ Fatigue.domain →
        (fderiv ℝ (L x m) p = 0 ↔
          MvPolynomial.eval ![p.1,p.2] P = 0 ∧ MvPolynomial.eval ![p.1,p.2] Q = 0)) ∧
      (∀ u v, u ≤ v → ∀ p : ℝ → ℝ × ℝ, DifferentiableOn ℝ p (Icc u v) →
        (∀ t ∈ Icc u v, p t ∈ Fatigue.domain ∧ fderiv ℝ (L x m) (p t) = 0) →
        L x m (p u) = L x m (p v))) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ∀ m, (∀ i, m ≤ x i) → (∃ i, x i = m) →
      ((∃! p, p ∈ Fatigue.domain ∧ IsMaxOn (L x m) Fatigue.domain p) ↔ ∃ i, m < x i)) := by
  intro n w G L
  have hw : ∀ i, 0 < w i := AE11Occupied.counts_pos counts
  have hN := AE6Counts.expanded_card_pos hw hn
  have H := AE6Fatigue.held_alpha w hw hn ha
  refine ⟨?_, H.2⟩
  intro x m hm he
  have hg (i) : 0 ≤ G x m i := sub_nonneg.mpr (hm _)
  have hb := H.1 x m hm he
  exact ⟨hb.1, hb.2.1, stationary_polynomials hN _ hg ha, constant_on_arc hN _ hg ha⟩

end

end UnivariateML.AE15FatigueAlpha

end
