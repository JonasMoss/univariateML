module

public import UnivariateML.Family.AE4SSTD
public import UnivariateML.Family.SS3AllFree
public import UnivariateML.Family.SS3HeldMean
public import UnivariateML.Family.SS3HeldSd
public import UnivariateML.Family.SS3HeldShape
public import UnivariateML.Family.SS3HeldMeanShape
public import UnivariateML.Family.SS3HeldShapeSd
public import UnivariateML.Family.SS3HeldMoments
public import UnivariateML.Family.SS3HeldMomentsSkew
public import UnivariateML.Family.SS3HeldSdSkew
public import UnivariateML.Family.Student2WidthWitness
public import UnivariateML.Family.Student2HeldDf
public import UnivariateML.Family.TwoPiece2Student
public import UnivariateML.Generic.AE11Occupied
public import UnivariateML.Generic.AE7Envelope
public import UnivariateML.Generic.AE12Spacing

import Mathlib.Analysis.SpecialFunctions.Gamma.Deriv
import Mathlib.Data.Fin.Tuple.Sort
import Mathlib.MeasureTheory.Measure.Lebesgue.EqHaar
import Mathlib.Tactic

set_option linter.style.header false

/-! # Fixed-count skew Student likelihoods

## Deviations

The level coordinates run over the occupied counts, with their own
Lebesgue measure. The fraction `a` is the left share of the total
width, so a held public skew `ξ` corresponds to `a = 1 / (1 + ξ^2)`.

The criteria use exact finite-score and boundary-height comparisons.
The finite stationary-component enumeration for multivariate fixed
shape, several strict face comparisons, and the exact six-level
reflection witness are open.
-/

@[expose] public section

open Set Real MeasureTheory Filter ContinuousLinearMap
open scoped Topology

namespace UnivariateML.AE12SSTD

noncomputable section

private def widths (q c u a : ℝ) : ℝ × ℝ × ℝ × ℝ :=
  (q,c,a/u,(1-a)/u)

open AE5Lomax (expanded)
open AE6Counts (sum_expanded expanded_card_pos)

private theorem loss_widths (u a c t : ℝ) (hu : 0 < u)
    (ha : a ∈ Ioo (0 : ℝ) 1) :
    SS3HeldShapeSkew.loss a ((t-c)*u) =
      log (1 + (max (c-t) 0 / (a/u))^2) +
      log (1 + (max (t-c) 0 / ((1-a)/u))^2) := by
  by_cases h : t < c
  · have ht := sub_neg.mpr h
    rw [SS3HeldShapeSkew.loss, TwoPieceStudent.side, if_pos (mul_neg_of_neg_of_pos ht hu),
      max_eq_left (sub_nonneg.mpr h.le), max_eq_right ht.le]
    simp only [zero_div, zero_pow (by decide : 2 ≠ 0), add_zero, log_one]
    rw [div_div_eq_mul_div]
    rw [show (c-t)*u = -((t-c)*u) by ring, neg_div, neg_sq]
  · have ht := sub_nonneg.mpr (le_of_not_gt h)
    rw [SS3HeldShapeSkew.loss, TwoPieceStudent.side,
      if_neg (not_lt_of_ge (mul_nonneg ht hu.le)),
      max_eq_right (sub_nonpos.mpr (le_of_not_gt h)), max_eq_left ht]
    simp [div_div_eq_mul_div, mul_comm]

private theorem weighted_logLik {n : ℕ} (w : Fin n → ℕ) (x : Fin n → ℝ)
    (q c u a : ℝ) (hu : 0 < u) (ha : a ∈ Ioo (0 : ℝ) 1) :
    SS3HeldShapeSkew.logLik (expanded w x) q a (c,u) =
      AE4SSTD.logLik w (widths q c u a) x := by
  have hN := sum_expanded w x (fun _ ↦ (1 : ℝ))
  simp only [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, mul_one] at hN
  unfold SS3HeldShapeSkew.logLik AE4SSTD.logLik AE1SSTD.fixedShapeLogLik widths
  dsimp only
  rw [sum_expanded w x (fun t ↦ SS3HeldShapeSkew.loss a ((t-c)*u)), hN]
  simp_rw [loss_widths u a c _ hu ha]
  rw [show a/u+(1-a)/u = u⁻¹ by rw [← add_div, show a+(1-a)=1 by ring, one_div],
    log_inv, neg_neg]
  simp only [Finset.mul_sum, Finset.sum_mul, ← Finset.sum_sub_distrib, ← Finset.sum_add_distrib]
  apply Finset.sum_congr rfl
  intro i _
  ring

private def allFreeChart (p : ℝ × ℝ × ℝ × ℝ) : ℝ × ℝ × ℝ × ℝ :=
  widths p.2.2.1 p.1 (SS3HeldSkew.denominatorInverse p.2.1 p.2.2.1) p.2.2.2

private theorem allFree_pos {p : ℝ × ℝ × ℝ × ℝ} (hp : p ∈ SS3AllFree.domain) :
    0 < SS3HeldSkew.denominatorInverse p.2.1 p.2.2.1 := by
  have hs : 0 < p.2.1 := hp.2.1
  have hq : 2 < p.2.2.1 := hp.2.2.1
  exact one_div_pos.mpr (mul_pos (sqrt_pos.mpr (by linarith)) hs)

private def allFreeInverse (p : ℝ × ℝ × ℝ × ℝ) : ℝ × ℝ × ℝ × ℝ :=
  (p.2.1,(p.2.2.1+p.2.2.2)/sqrt p.1,p.1,p.2.2.1/(p.2.2.1+p.2.2.2))

private theorem allFree_left {p : ℝ × ℝ × ℝ × ℝ} (hp : p ∈ SS3AllFree.domain) :
    allFreeInverse (allFreeChart p) = p := by
  obtain ⟨c,s,q,a⟩ := p
  have hs : 0 < s := hp.2.1
  have hq : 2 < q := hp.2.2.1
  have hr := (sqrt_pos.mpr (show 0 < q by linarith)).ne'
  have hsr := (mul_pos (sqrt_pos.mpr (show 0 < q by linarith)) hs).ne'
  unfold allFreeInverse allFreeChart widths SS3HeldSkew.denominatorInverse
  dsimp only
  rw [← add_div, show a+(1-a)=1 by ring]
  refine Prod.ext rfl (Prod.ext ?_ (Prod.ext rfl ?_))
  · field_simp
  · field_simp

private theorem allFree_surj {p : ℝ × ℝ × ℝ × ℝ}
    (hp : p ∈ AE4SSTD.domain univ univ univ) :
    ∃ r ∈ SS3AllFree.domain, allFreeChart r = p := by
  obtain ⟨q,c,a,b⟩ := p
  have hq : 2 < q := hp.1
  have ha : 0 < a := hp.2.1
  have hb : 0 < b := hp.2.2.1
  have hr := sqrt_pos.mpr (show 0 < q by linarith)
  have ht := add_pos ha hb
  refine ⟨allFreeInverse (q,c,a,b), ⟨mem_univ _, div_pos ht hr,hq,div_pos ha ht,
    (div_lt_one ht).mpr (by linarith)⟩, ?_⟩
  unfold allFreeChart allFreeInverse widths SS3HeldSkew.denominatorInverse
  dsimp only
  rw [show sqrt q * ((a+b)/sqrt q) = a+b by field_simp <;> ring]
  refine Prod.ext ?_ (Prod.ext ?_ (Prod.ext ?_ ?_)) <;> first | rfl | (field_simp <;> ring)


private theorem allFree_mem {p : ℝ × ℝ × ℝ × ℝ} (hp : p ∈ SS3AllFree.domain) :
    allFreeChart p ∈ AE4SSTD.domain univ univ univ := by
  have hu := allFree_pos hp
  exact ⟨hp.2.2.1,div_pos hp.2.2.2.1 hu,div_pos (sub_pos.mpr hp.2.2.2.2) hu,
    mem_univ _,mem_univ _,mem_univ _⟩

private theorem allFree_value {n : ℕ} (w : Fin n → ℕ) (x : Fin n → ℝ)
    {p : ℝ × ℝ × ℝ × ℝ} (hp : p ∈ SS3AllFree.domain) :
    SS3AllFree.objective (expanded w x) p = exp (AE4SSTD.logLik w (allFreeChart p) x) :=
  congrArg exp (weighted_logLik w x _ _ _ _ (allFree_pos hp) hp.2.2.2)

/-- Four distinct occupied levels give almost-everywhere uniqueness on
each fixed-count stratum when the unrestricted boundary criterion holds. -/
private theorem allFree_four_levels {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 4 ≤ n) :
    ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      let y := expanded w x
      let hy := expanded_card_pos hw (show 0 < n by omega)
      (∃! p, p ∈ SS3AllFree.domain ∧ IsMaxOn (SS3AllFree.objective y) SS3AllFree.domain p) ↔
        BddAbove (SS3AllFree.objective y '' SS3AllFree.domain) ∧
          ∃ p ∈ SS3AllFree.domain, fderiv ℝ (SS3AllFree.objective y) p = 0 ∧
            ∀ B, SS3AllFree.boundaryValue y hy B → B ≤ SS3AllFree.objective y p := by
  filter_upwards [AE4SSTD.ae_unique_with_holds w hw hn univ univ univ
    isClosed_univ isClosed_univ isClosed_univ] with x hx hinj
  dsimp only
  rw [← SS3AllFree.envelope_criterion (expanded w x) (expanded_card_pos hw (by omega))]
  refine AE6Counts.existsUnique_iff_exists ?_
  rintro p r ⟨hp,hmp⟩ ⟨hr,hmr⟩
  have transfer {z : ℝ × ℝ × ℝ × ℝ} (hz : z ∈ SS3AllFree.domain)
      (hm : IsMaxOn (SS3AllFree.objective (expanded w x)) SS3AllFree.domain z) :
      IsMaxOn (fun t ↦ AE4SSTD.logLik w t x) (AE4SSTD.domain univ univ univ) (allFreeChart z) := by
    intro t ht
    obtain ⟨s,hs,rfl⟩ := allFree_surj ht
    apply exp_le_exp.mp
    rw [← allFree_value w x hs, ← allFree_value w x hz]
    exact hm hs
  have he := hx hinj _ (allFree_mem hp) _ (allFree_mem hr) (transfer hp hmp) (transfer hr hmr)
  rw [← allFree_left hp, ← allFree_left hr, he]

-- The sample-score chart also serves the three-level stationary comparison.
variable {n : ℕ}

private def score (ν : ℝ) (p : ℝ × ℝ × ℝ) (t : ℝ) : ℝ :=
  (ν + 1) * (max (p.1 - t) 0 / (p.2.1^2 + (max (p.1 - t) 0)^2) -
    max (t - p.1) 0 / (p.2.2^2 + (max (t - p.1) 0)^2))

private def sampleDeriv (w : Fin n → ℕ) (ν : ℝ) (p : ℝ × ℝ × ℝ)
    (x : Fin n → ℝ) : (Fin n → ℝ) →L[ℝ] ℝ :=
  ∑ i, ((w i : ℝ) * score ν p (x i)) • proj i

private theorem square_max_deriv (z : ℝ) :
    HasDerivAt (fun t : ℝ ↦ (max t 0)^2) (2 * max z 0) z := by
  have hs (t : ℝ) : HasDerivAt (fun u : ℝ ↦ u^2) (2*t) t := by
    simpa only [Pi.pow_def, id_eq, Nat.cast_ofNat, pow_one, mul_one, Nat.reduceSub] using
      (hasDerivAt_id t).pow 2
  rcases lt_trichotomy z 0 with h | rfl | h
  · rw [max_eq_right h.le, mul_zero]
    apply (hasDerivAt_const z (0 : ℝ)).congr_of_eventuallyEq
    filter_upwards [Iio_mem_nhds h] with t ht
    simp [max_eq_right ht.le]
  · simp only [max_self, mul_zero]
    have h₁ : HasDerivWithinAt (fun t : ℝ ↦ (max t 0)^2) 0 (Ici 0) 0 := by
      apply (by simpa using (hs 0).hasDerivWithinAt (s := Ici 0) :
        HasDerivWithinAt (fun u : ℝ ↦ u^2) 0 (Ici 0) 0).congr_of_mem _ (by simp)
      intro t ht
      rw [max_eq_left ht]
    have h₂ : HasDerivWithinAt (fun t : ℝ ↦ (max t 0)^2) 0 (Iic 0) 0 := by
      apply (hasDerivAt_const 0 (0 : ℝ)).hasDerivWithinAt.congr_of_mem _ (by simp)
      intro t ht
      simp [max_eq_right ht]
    exact (h₁.union h₂).hasDerivAt (by simp)
  · rw [max_eq_left h.le]
    apply (hs z).congr_of_eventuallyEq
    filter_upwards [Ioi_mem_nhds h] with t ht
    rw [max_eq_left ht.le]

private theorem term_deriv (ν : ℝ) (p : ℝ × ℝ × ℝ) (t : ℝ)
    (ha : 0 < p.2.1) (hb : 0 < p.2.2) :
    HasDerivAt (fun u ↦ -log (p.2.1 + p.2.2) - (ν + 1) / 2 *
      (log (1 + (max (p.1 - u) 0 / p.2.1)^2) +
       log (1 + (max (u - p.1) 0 / p.2.2)^2))) (score ν p t) t := by
  have aux (s z : ℝ) (hs : 0 < s) :
      HasDerivAt (fun y ↦ log (1 + (max y 0 / s)^2))
        (2 * max z 0 / (s^2 + (max z 0)^2)) z := by
    have h := ((hasDerivAt_const z (1 : ℝ)).add
        ((square_max_deriv z).div_const (s^2))).log
      (show 1 + (max z 0)^2 / s^2 ≠ 0 by positivity)
    convert h using 1
    · ext y
      simp [div_pow]
    · change 2 * max z 0 / (s^2 + (max z 0)^2) =
        (0 + 2 * max z 0 / s^2) / (1 + (max z 0)^2 / s^2)
      have hden : 0 < 1 + (max z 0)^2 / s^2 := by positivity
      have hsum : 0 < s^2 + (max z 0)^2 := by positivity
      apply (div_eq_div_iff hsum.ne' hden.ne').mpr
      field_simp [hs.ne']
      ring
  have hl := (aux p.2.1 (p.1 - t) ha).comp t ((hasDerivAt_id t).const_sub p.1)
  have hr := (aux p.2.2 (t - p.1) hb).comp t ((hasDerivAt_id t).sub_const p.1)
  convert (((hl.add hr).const_mul ((ν + 1) / 2)).const_sub
    (-log (p.2.1 + p.2.2))) using 1
  · rfl
  · unfold score
    ring

private theorem log_gamma_continuous {P : Type*} [TopologicalSpace P]
    {f : P → ℝ} (hf : Continuous f) (hp : ∀ p, 0 < f p) :
    Continuous (fun p ↦ log (Gamma (f p))) := by
  apply Continuous.log _ (fun p ↦ (Gamma_pos_of_pos (hp p)).ne')
  rw [continuous_iff_continuousAt]
  intro p
  exact ((differentiableAt_Gamma (fun m ↦ by
    have hm : 0 ≤ (m : ℝ) := Nat.cast_nonneg m
    linarith [hp p])).continuousAt).comp hf.continuousAt

private theorem student_sample_regularity (w : Fin n → ℕ) (A : Set AE4SSTD.Parameter)
    (hparam : ∀ p ∈ A, 2 < p.1 ∧ 0 < p.2.2.1 ∧ 0 < p.2.2.2) :
    Continuous (fun z : A × (Fin n → ℝ) ↦ AE4SSTD.logLik w z.1.val z.2) ∧
    Continuous (fun z : A × (Fin n → ℝ) ↦ sampleDeriv w z.1.val.1 z.1.val.2 z.2) ∧
    ∀ (p : A) (x : Fin n → ℝ), HasFDerivAt (AE4SSTD.logLik w p.val)
      (sampleDeriv w p.val.1 p.val.2 x) x := by
  let L (p : A) := AE4SSTD.logLik w p.val
  let D (p : A) := sampleDeriv w p.val.1 p.val.2
  have hwidth (p : A) := (hparam p.val p.property).2
  have hν (p : A) := (hparam p.val p.property).1
  have hpeak : Continuous (fun z : A × (Fin n → ℝ) ↦ TwoPieceStudent.logPeak z.1.val.1) := by
    have hq : Continuous (fun z : A × (Fin n → ℝ) ↦ z.1.val.1) := by fun_prop
    have h₁ := log_gamma_continuous ((hq.add continuous_const).div_const 2)
      (fun z ↦ show 0 < (z.1.val.1 + 1) / 2 by linarith [hν z.1])
    have h₂ := log_gamma_continuous (hq.div_const 2)
      (fun z ↦ show 0 < z.1.val.1 / 2 by linarith [hν z.1])
    have h₃ := (hq.mul continuous_const).log
      (fun z ↦ (mul_pos (lt_trans (by norm_num) (hν z.1)) pi_pos).ne')
    have h₄ := hq.log (fun z ↦ (lt_trans (by norm_num) (hν z.1)).ne')
    exact (continuous_const.add ((h₁.sub h₂).sub (h₃.div_const 2))).add (h₄.div_const 2)
  have hL : Continuous (fun z : A × (Fin n → ℝ) ↦ L z.1 z.2) := by
    unfold L AE4SSTD.logLik AE1SSTD.fixedShapeLogLik
    apply (hpeak.const_mul _).add
    apply continuous_finsetSum Finset.univ
    intro i _
    have ha : Continuous (fun z : A × (Fin n → ℝ) ↦ z.1.val.2.2.1) := by fun_prop
    have hb : Continuous (fun z : A × (Fin n → ℝ) ↦ z.1.val.2.2.2) := by fun_prop
    have hl : Continuous (fun z : A × (Fin n → ℝ) ↦ max (z.1.val.2.1 - z.2 i) 0 / z.1.val.2.2.1) :=
      (by fun_prop : Continuous fun z : A × (Fin n → ℝ) ↦ max (z.1.val.2.1 - z.2 i) 0).div
        ha (fun z ↦ (hwidth z.1).1.ne')
    have hr : Continuous (fun z : A × (Fin n → ℝ) ↦ max (z.2 i - z.1.val.2.1) 0 / z.1.val.2.2.2) :=
      (by fun_prop : Continuous fun z : A × (Fin n → ℝ) ↦ max (z.2 i - z.1.val.2.1) 0).div
        hb (fun z ↦ (hwidth z.1).2.ne')
    have hl' := ((hl.pow 2).const_add 1).log (fun _ ↦
      (add_pos_of_pos_of_nonneg one_pos (sq_nonneg _)).ne')
    have hr' := ((hr.pow 2).const_add 1).log (fun _ ↦
      (add_pos_of_pos_of_nonneg one_pos (sq_nonneg _)).ne')
    have hnorm := ((ha.add hb).log (fun z ↦ (add_pos (hwidth z.1).1 (hwidth z.1).2).ne')).neg
    have hs : Continuous (fun z : A × (Fin n → ℝ) ↦ (z.1.val.1 + 1) / 2) := by fun_prop
    exact (hnorm.sub (hs.mul (hl'.add hr'))).const_mul (w i : ℝ)
  have hD : Continuous (fun z : A × (Fin n → ℝ) ↦ D z.1 z.2) := by
    unfold D sampleDeriv score
    apply continuous_finsetSum Finset.univ
    intro i _
    have hl : Continuous (fun z : A × (Fin n → ℝ) ↦ max (z.1.val.2.1 - z.2 i) 0) := by fun_prop
    have hr : Continuous (fun z : A × (Fin n → ℝ) ↦ max (z.2 i - z.1.val.2.1) 0) := by fun_prop
    have ha : Continuous (fun z : A × (Fin n → ℝ) ↦ z.1.val.2.2.1) := by fun_prop
    have hb : Continuous (fun z : A × (Fin n → ℝ) ↦ z.1.val.2.2.2) := by fun_prop
    have hl' := hl.div ((ha.pow 2).add (hl.pow 2)) (fun z ↦
      (add_pos_of_pos_of_nonneg (sq_pos_of_pos (hwidth z.1).1) (sq_nonneg _)).ne')
    have hr' := hr.div ((hb.pow 2).add (hr.pow 2)) (fun z ↦
      (add_pos_of_pos_of_nonneg (sq_pos_of_pos (hwidth z.1).2) (sq_nonneg _)).ne')
    have hs : Continuous (fun z : A × (Fin n → ℝ) ↦ z.1.val.1 + 1) := by fun_prop
    exact ((hs.mul (hl'.sub hr')).const_mul (w i : ℝ)).smul continuous_const
  have hd (p : A) (x : Fin n → ℝ) : HasFDerivAt (L p) (D p x) x := by
    unfold L D AE4SSTD.logLik AE1SSTD.fixedShapeLogLik sampleDeriv
    apply HasFDerivAt.const_add
    apply HasFDerivAt.fun_sum
    intro i _
    let f : (Fin n → ℝ) →L[ℝ] ℝ := proj i
    have h := ((term_deriv p.val.1 p.val.2 (x i) (hwidth p).1
      (hwidth p).2).const_mul (w i : ℝ)).comp_hasFDerivAt x (f.hasFDerivAt (x := x))
    exact h
  exact ⟨hL,hD,hd⟩

private theorem chart (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (A : Set AE4SSTD.Parameter) (hA : IsLocallyClosed A)
    (hparam : ∀ p ∈ A, 2 < p.1 ∧ 0 < p.2.2.1 ∧ 0 < p.2.2.2) :
    ∀ᵐ x : Fin n → ℝ ∂volume,
      ∀ p ∈ A, ∀ q ∈ A, IsMaxOn (fun r ↦ AE4SSTD.logLik w r x) A p →
        IsMaxOn (fun r ↦ AE4SSTD.logLik w r x) A q →
        ∀ i, score p.1 p.2 (x i) = score q.1 q.2 (x i) := by
  let _ : LocallyCompactSpace A := hA.locallyCompactSpace
  let L (p : A) := AE4SSTD.logLik w p.val
  let D (p : A) := sampleDeriv w p.val.1 p.val.2
  obtain ⟨hL,hD,hd⟩ := student_sample_regularity w A hparam
  have hae := UniqueAE.ae_winners_derivative (μ := volume) (S := (univ : Set (A × (Fin n → ℝ))))
    isOpen_univ hL.continuousOn hD.continuousOn (fun p x _ ↦ hd p x)
  filter_upwards [hae] with x hx p hp q hq hmp hmq i
  have he := hx ⟨p, hp⟩ ⟨q, hq⟩ ⟨mem_univ _, fun r _ ↦ hmp r.property⟩
     ⟨mem_univ _, fun r _ ↦ hmq r.property⟩
  have eval (r : A) :
      D r x (Pi.single i 1) = (w i : ℝ) * score r.val.1 r.val.2 (x i) := by
    simp only [D, sampleDeriv, sum_apply, smul_apply, proj_apply, smul_eq_mul]
    rw [Finset.sum_eq_single i]
    · simp
    · intro j _ hj
      simp [Pi.single_eq_of_ne hj]
    · simp
  have h := congrArg (fun f : (Fin n → ℝ) →L[ℝ] ℝ ↦ f (Pi.single i 1)) he
  rw [eval, eval] at h
  exact mul_left_cancel₀ (by exact_mod_cast (hw i).ne') h

private def leftResidual (c t : ℝ) : ℝ := max (c-t) 0
private def rightResidual (c t : ℝ) : ℝ := max (t-c) 0

private def spatialMagnitude (q a z : ℝ) : ℝ := (q+1) * z/(a^2+z^2)

private theorem location_score {n : ℕ} (x : Fin n → ℝ)
    {q c a b : ℝ} (hq : 2 < q) (ha : 0 < a) (hb : 0 < b)
    (hm : IsMaxOn (fun p ↦ AE4SSTD.logLik (fun _ ↦ 1) p x)
      (AE4SSTD.domain univ univ univ) (q,c,a,b)) :
    ∑ i, score q (c,a,b) (x i) = 0 := by
  let f (t : ℝ) := AE4SSTD.logLik (fun _ : Fin n ↦ 1) (q,t,a,b) x
  have hlocal : IsLocalMax f c :=
    (show IsMaxOn f univ c from fun t _ ↦
      hm (show (q,t,a,b) ∈ AE4SSTD.domain univ univ univ from
        ⟨hq,ha,hb,mem_univ _,mem_univ _,mem_univ _⟩)).isLocalMax (by simp)
  have hd : HasDerivAt f (∑ i, -(score q (c,a,b) (x i))) c := by
    unfold f AE4SSTD.logLik AE1SSTD.fixedShapeLogLik
    dsimp only
    apply HasDerivAt.const_add
    apply HasDerivAt.fun_sum
    intro i _
    have ht := (term_deriv q (c,a,b) (c+x i-c) ha hb).comp c
      ((hasDerivAt_id c).const_sub (c+x i))
    have he : c+x i-c = x i := by ring
    rw [he] at ht
    change HasDerivAt _ (-(score q (c,a,b) (x i))) c
    convert ht using 1
    · ext t
      dsimp only [Function.comp_apply]
      push_cast
      rw [show c-(c+x i-t)=t-x i by ring, show c+x i-t-c=x i-t by ring]
      simp
    · ring
  have h := hlocal.hasDerivAt_eq_zero hd
  simpa only [Finset.sum_neg_distrib, neg_eq_zero] using h

private theorem width_penalty_deriv (z a : ℝ) (ha : 0 < a) :
    HasDerivAt (fun v ↦ log (1+(z/v)^2)) (-2*z^2/(a*(a^2+z^2))) a := by
  have hz : 0 < 1+(z/a)^2 := by positivity
  have h := (((hasDerivAt_const a z).div (hasDerivAt_id a) ha.ne').pow 2).const_add 1
  convert h.log hz.ne' using 1
  · rfl
  · have hden : 0 < a^2+z^2 := by positivity
    simp only [id_eq, Pi.mul_apply, Pi.div_apply, Pi.pow_apply, mul_one, one_mul, zero_mul, zero_sub]
    rw [div_pow]
    have hd : 0 < 1+z^2/a^2 := by positivity
    field_simp <;> ring

private theorem left_width_score {n : ℕ} (x : Fin n → ℝ)
    {q c a b : ℝ} (hq : 2 < q) (ha : 0 < a) (hb : 0 < b)
    (hm : IsMaxOn (fun p ↦ AE4SSTD.logLik (fun _ ↦ 1) p x)
      (AE4SSTD.domain univ univ univ) (q,c,a,b)) :
    (n : ℝ)*a/(a+b) =
      ∑ i, spatialMagnitude q a (leftResidual c (x i)) * leftResidual c (x i) := by
  let f (t : ℝ) := AE4SSTD.logLik (fun _ : Fin n ↦ 1) (q,c,t,b) x
  have hlocal : IsLocalMax f a :=
    (show IsMaxOn f (Ioi 0) a from fun _ ht ↦
      hm ⟨hq,ht,hb,mem_univ _,mem_univ _,mem_univ _⟩).isLocalMax (Ioi_mem_nhds ha)
  let g (i : Fin n) := spatialMagnitude q a (leftResidual c (x i)) * leftResidual c (x i)
  have hab := add_pos ha hb
  have hd : HasDerivAt f (∑ i, (-1/(a+b) + g i/a)) a := by
    unfold f AE4SSTD.logLik AE1SSTD.fixedShapeLogLik
    dsimp only
    apply HasDerivAt.const_add
    apply HasDerivAt.fun_sum
    intro i _
    let z := leftResidual c (x i)
    have hs := (((hasDerivAt_id a).add_const b).log hab.ne').neg
    have hw := ((width_penalty_deriv z a ha).add
      (hasDerivAt_const a (log (1+(rightResidual c (x i)/b)^2)))).const_mul ((q+1)/2)
    convert hs.sub hw using 1
    · ext t
      simp [z, leftResidual, rightResidual]
    · have hden : 0 < a^2+z^2 := by positivity
      change -1/(a+b) + (q+1)*z/(a^2+z^2)*z/a =
        -(1/(a+b)) - ((q+1)/2)*(-2*z^2/(a*(a^2+z^2))+0)
      field_simp <;> ring
  have he := hlocal.hasDerivAt_eq_zero hd
  simp only [Finset.sum_add_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
    nsmul_eq_mul, ← Finset.sum_div] at he
  have hs : (∑ i, g i) / a = (n : ℝ)/(a+b) := by linear_combination he
  have hs' := (div_eq_div_iff ha.ne' hab.ne').mp hs
  apply (div_eq_iff hab.ne').mpr
  linarith

private theorem reflect_logLik {n : ℕ} (w : Fin n → ℕ) (x : Fin n → ℝ)
    (q c a b : ℝ) :
    AE4SSTD.logLik w (q,-c,b,a) (fun i ↦ -x i) = AE4SSTD.logLik w (q,c,a,b) x := by
  unfold AE4SSTD.logLik AE1SSTD.fixedShapeLogLik
  dsimp only
  congr 1
  apply Finset.sum_congr rfl
  intro i _
  rw [show -c - -x i = x i-c by ring, show -x i - -c = c-x i by ring, add_comm b a]
  rw [add_comm (log (1+(max (x i-c) 0/b)^2))]

private theorem right_width_score {n : ℕ} (x : Fin n → ℝ)
    {q c a b : ℝ} (hq : 2 < q) (ha : 0 < a) (hb : 0 < b)
    (hm : IsMaxOn (fun p ↦ AE4SSTD.logLik (fun _ ↦ 1) p x)
      (AE4SSTD.domain univ univ univ) (q,c,a,b)) :
    (n : ℝ)*b/(a+b) =
      ∑ i, spatialMagnitude q b (rightResidual c (x i)) * rightResidual c (x i) := by
  have hm' : IsMaxOn (fun p ↦ AE4SSTD.logLik (fun _ ↦ 1) p (fun i ↦ -x i))
      (AE4SSTD.domain univ univ univ) (q,-c,b,a) := by
    rintro ⟨s,t,l,r⟩ ht
    change AE4SSTD.logLik _ (s,t,l,r) (fun i ↦ -x i) ≤ AE4SSTD.logLik _ (q,-c,b,a) (fun i ↦ -x i)
    rw [reflect_logLik _ _ q c a b, ← neg_neg t,
      reflect_logLik _ _ s (-t) r l]
    exact hm ⟨ht.1,ht.2.2.1,ht.2.1,mem_univ _,mem_univ _,mem_univ _⟩
  have h := left_width_score (fun i ↦ -x i) hq hb ha hm'
  simpa only [add_comm b a, leftResidual, rightResidual, neg_sub_neg] using h

private theorem score_eq_left {q c a b t : ℝ} (ht : t ≤ c) :
    score q (c,a,b) t = spatialMagnitude q a (c-t) := by
  simp [score, spatialMagnitude, max_eq_left (sub_nonneg.mpr ht),
    max_eq_right (sub_nonpos.mpr ht), mul_div_assoc]

private theorem score_eq_right {q c a b t : ℝ} (ht : c ≤ t) :
    score q (c,a,b) t = -spatialMagnitude q b (t-c) := by
  simp [score, spatialMagnitude, max_eq_left (sub_nonneg.mpr ht),
    max_eq_right (sub_nonpos.mpr ht), mul_div_assoc]

private theorem spatialMagnitude_pos {q a z : ℝ} (hq : 2 < q) (ha : 0 < a) (hz : 0 < z) :
    0 < spatialMagnitude q a z :=
  div_pos (mul_pos (by linarith) hz) (by positivity)

private theorem score_sign {q c a b t : ℝ} (hq : 2 < q) (ha : 0 < a) (hb : 0 < b) :
    (0 < score q (c,a,b) t ↔ t < c) ∧
    (score q (c,a,b) t < 0 ↔ c < t) := by
  rcases lt_trichotomy t c with h | rfl | h
  · rw [score_eq_left h.le]
    have hp := spatialMagnitude_pos hq ha (sub_pos.mpr h)
    simp [h,hp,hp.not_gt,h.not_gt]
  · simp [score]
  · rw [score_eq_right h.le]
    have hp := spatialMagnitude_pos hq hb (sub_pos.mpr h)
    have hn := neg_neg_of_pos hp
    simp [h,h.not_gt,hn,hn.not_gt]

private theorem occupied_sides (x : Fin 3 → ℝ) (hx : StrictMono x)
    {q c a b : ℝ} (hq : 2 < q) (ha : 0 < a) (hb : 0 < b)
    (hm : IsMaxOn (fun p ↦ AE4SSTD.logLik (fun _ ↦ 1) p x)
      (AE4SSTD.domain univ univ univ) (q,c,a,b)) : x 0 < c ∧ c < x 2 := by
  constructor
  · by_contra! h
    have hz (i : Fin 3) : leftResidual c (x i) = 0 := by
      unfold leftResidual
      exact max_eq_right (sub_nonpos.mpr (h.trans (hx.monotone (Fin.zero_le i))))
    have hL := left_width_score x hq ha hb hm
    simp only [hz, mul_zero, Finset.sum_const_zero] at hL
    exact (div_pos (mul_pos (by norm_num : (0:ℝ) < 3) ha) (add_pos ha hb)).ne' (by exact_mod_cast hL)
  · by_contra! h
    have hz (i : Fin 3) : rightResidual c (x i) = 0 := by
      unfold rightResidual
      have hi : i ≤ 2 := by omega
      exact max_eq_right (sub_nonpos.mpr ((hx.monotone hi).trans h))
    have hR := right_width_score x hq ha hb hm
    simp only [hz, mul_zero, Finset.sum_const_zero] at hR
    exact (div_pos (mul_pos (by norm_num : (0:ℝ) < 3) hb) (add_pos ha hb)).ne' (by exact_mod_cast hR)

private theorem no_midpoint_contact (x : Fin 3 → ℝ)
    (hmid : x 0+x 2 ≠ 2*x 1)
    {q c a b : ℝ} (hq : 2 < q) (ha : 0 < a) (hb : 0 < b)
    (hl : x 0 < c) (hr : c < x 2)
    (hm : IsMaxOn (fun p ↦ AE4SSTD.logLik (fun _ ↦ 1) p x)
      (AE4SSTD.domain univ univ univ) (q,c,a,b)) : c ≠ x 1 := by
  intro h
  have h0 := location_score x hq ha hb hm
  rw [Fin.sum_univ_three, score_eq_left hl.le, score_eq_right hr.le] at h0
  have hz : score q (c,a,b) (x 1) = 0 := by simp [← h, score]
  rw [hz, add_zero] at h0
  let H := spatialMagnitude q a (c-x 0)
  have hH : 0 < H := spatialMagnitude_pos hq ha (sub_pos.mpr hl)
  have hh : H = spatialMagnitude q b (x 2-c) := by dsimp [H]; linarith
  have hL := left_width_score x hq ha hb hm
  have hR := right_width_score x hq ha hb hm
  simp only [Fin.sum_univ_three, leftResidual, rightResidual, ← h, sub_self, max_self,
    max_eq_right (sub_nonpos.mpr hr.le), max_eq_right (sub_nonpos.mpr hl.le),
    max_eq_left (sub_nonneg.mpr hl.le), max_eq_left (sub_nonneg.mpr hr.le),
    mul_zero, add_zero, zero_add, Nat.cast_ofNat] at hL hR
  rw [← hh] at hR
  have he := (AE12Spacing.contact_square hq ha hb (sub_pos.mpr hl) (sub_pos.mpr hr)
    hH hL hR rfl hh).2.2
  apply hmid
  linarith

private theorem normalized_score {q a z δ H g : ℝ} (hq : 2 < q) (ha : 0 < a)
    (hδ : 0 < δ) (hH : 0 < H) (hg : g = spatialMagnitude q a z) :
    g/H*((a/δ)^2+(z/δ)^2) = (q+1)/(H*δ)*(z/δ) := by
  have hd : 0 < a^2+z^2 := by positivity
  rw [hg]
  unfold spatialMagnitude
  field_simp <;> ring

private theorem one_left_equations (x : Fin 3 → ℝ) {q c a b H g₂ g₃ : ℝ}
    (hq : 2 < q) (ha : 0 < a) (hb : 0 < b)
    (hl : x 0 < c) (hm : c < x 1) (hr : x 1 < x 2)
    (hH : 0 < H) (h₂ : 0 < g₂) (h₃ : 0 < g₃)
    (he : H = g₂+g₃)
    (h0 : H = spatialMagnitude q a (c-x 0))
    (h1 : g₂ = spatialMagnitude q b (x 1-c))
    (h2 : g₃ = spatialMagnitude q b (x 2-c))
    (hmax : IsMaxOn (fun p ↦ AE4SSTD.logLik (fun _ ↦ 1) p x)
      (AE4SSTD.domain univ univ univ) (q,c,a,b)) :
    let δ := x 2-x 1
    let d := (c-x 0)/δ
    let u := (x 1-c)/δ
    let k := g₃/H
    let A := (a/δ)^2
    let B := (b/δ)^2
    let P := (q+1)/(H*δ)
    A+d^2 = P*d ∧ (1-k)*(B+u^2) = P*u ∧ k*(B+(u+1)^2) = P*(u+1) ∧
      A*(u+k)^2 = B*d^2 := by
  intro δ d u k A B P
  have hδ : 0 < δ := sub_pos.mpr hr
  have hker : 1-k = g₂/H := by
    dsimp [k]
    rw [sub_div' hH.ne', one_mul]
    congr 1
    linarith
  have hr' : u+1 = (x 2-c)/δ := by
    dsimp [u]
    rw [add_comm, add_div' _ _ _ hδ.ne', one_mul]
    congr 1
    dsimp [δ]
    ring
  refine ⟨?_,?_,?_,?_⟩
  · simpa only [div_self hH.ne',one_mul] using normalized_score hq ha hδ hH h0
  · rw [hker]
    exact normalized_score hq hb hδ hH h1
  · rw [hr']
    exact normalized_score hq hb hδ hH h2
  · have hL := left_width_score x hq ha hb hmax
    have hR := right_width_score x hq ha hb hmax
    have hc : c < x 2 := hm.trans hr
    simp only [Fin.sum_univ_three, leftResidual, rightResidual,
      max_eq_right (sub_nonpos.mpr hl.le), max_eq_right (sub_nonpos.mpr hm.le),
      max_eq_right (sub_nonpos.mpr hc.le), max_eq_left (sub_nonneg.mpr hl.le),
      max_eq_left (sub_nonneg.mpr hm.le), max_eq_left (sub_nonneg.mpr hc.le),
      mul_zero, add_zero, zero_add, Nat.cast_ofNat] at hL hR
    rw [← h0] at hL
    rw [← h1, ← h2] at hR
    have hX : H * δ * d = H * (c-x 0) := by dsimp [d]; field_simp
    have hY : H * δ * (u+k) = g₂*(x 1-c)+g₃*(x 2-c) := by
      calc
        _ = H*(x 1-c)+g₃*δ := by dsimp [u,k]; field_simp <;> ring
        _ = _ := by dsimp [δ]; linear_combination (x 1-c)*he
    rw [← hX] at hL
    rw [← hY] at hR
    have nonzero : 3/(a+b) ≠ 0 := (div_pos (by norm_num) (add_pos ha hb)).ne'
    have hab : a*(u+k) = b*d := by
      apply mul_left_cancel₀ nonzero
      linear_combination (u+k)*hL-d*hR
    dsimp [A,B]
    rw [← mul_pow, ← mul_pow, div_mul_eq_mul_div, div_mul_eq_mul_div, hab]

private theorem score_reconstruction_one_left (x : Fin 3 → ℝ)
    {q c a b Q C A B : ℝ}
    (hq : 2 < q) (hQ : 2 < Q) (ha : 0 < a) (hb : 0 < b) (hA : 0 < A) (hB : 0 < B)
    (hl : x 0 < c) (hm : c < x 1) (hL : x 0 < C) (hM : C < x 1) (hr : x 1 < x 2)
    (hmax : IsMaxOn (fun p ↦ AE4SSTD.logLik (fun _ ↦ 1) p x)
      (AE4SSTD.domain univ univ univ) (q,c,a,b))
    (hmax' : IsMaxOn (fun p ↦ AE4SSTD.logLik (fun _ ↦ 1) p x)
      (AE4SSTD.domain univ univ univ) (Q,C,A,B))
    (he : ∀ i, score q (c,a,b) (x i) = score Q (C,A,B) (x i)) :
    (q,c,a,b) = (Q,C,A,B) := by
  let H := spatialMagnitude q a (c-x 0)
  let g₂ := spatialMagnitude q b (x 1-c)
  let g₃ := spatialMagnitude q b (x 2-c)
  have hH : 0 < H := spatialMagnitude_pos hq ha (sub_pos.mpr hl)
  have hg₂ : 0 < g₂ := spatialMagnitude_pos hq hb (sub_pos.mpr hm)
  have hg₃ : 0 < g₃ := spatialMagnitude_pos hq hb (sub_pos.mpr (hm.trans hr))
  have loc := location_score x hq ha hb hmax
  rw [Fin.sum_univ_three, score_eq_left hl.le, score_eq_right hm.le,
    score_eq_right (hm.trans hr).le] at loc
  have hsum : H = g₂+g₃ := by dsimp [H,g₂,g₃]; linarith
  have hH' : H = spatialMagnitude Q A (C-x 0) := by
    have e := he 0
    rwa [score_eq_left hl.le, score_eq_left hL.le] at e
  have hg₂' : g₂ = spatialMagnitude Q B (x 1-C) := by
    have e := he 1
    rw [score_eq_right hm.le, score_eq_right hM.le] at e
    exact neg_inj.mp e
  have hg₃' : g₃ = spatialMagnitude Q B (x 2-C) := by
    have e := he 2
    rw [score_eq_right (hm.trans hr).le, score_eq_right (hM.trans hr).le] at e
    exact neg_inj.mp e
  obtain ⟨h1,h2,h3,h4⟩ := one_left_equations x hq ha hb hl hm hr hH hg₂ hg₃ hsum
    rfl rfl rfl hmax
  obtain ⟨h1',h2',h3',h4'⟩ := one_left_equations x hQ hA hB hL hM hr hH hg₂ hg₃ hsum
    hH' hg₂' hg₃' hmax'
  let δ := x 2-x 1
  let k := g₃/H
  have hδ : 0 < δ := sub_pos.mpr hr
  have hk : 0 < k := div_pos hg₃ hH
  have hk' : k < 1 := (div_lt_one hH).mpr (by linarith)
  have hd : 0 < (c-x 0)/δ := div_pos (sub_pos.mpr hl) hδ
  have hd' : 0 < (C-x 0)/δ := div_pos (sub_pos.mpr hL) hδ
  have hu : 0 < (x 1-c)/δ := div_pos (sub_pos.mpr hm) hδ
  have hu' : 0 < (x 1-C)/δ := div_pos (sub_pos.mpr hM) hδ
  have f := AE12Spacing.stationary_spacing hd hu hk hk' h1 h2 h3 h4
  have f' := AE12Spacing.stationary_spacing hd' hu' hk hk' h1' h2' h3' h4'
  have heq : (c-x 0)/δ+(x 1-c)/δ = (C-x 0)/δ+(x 1-C)/δ := by ring
  have hj : c = C := by
    have h := (AE12Spacing.spacing_strictMono hk).injOn hu hu' (f.symm.trans (heq.trans f'))
    exact sub_right_injective ((div_left_inj₀ hδ.ne').mp h)
  subst C
  obtain ⟨ha',hb',hq'⟩ := AE12Spacing.stationary_coefficients hu hk hk'
    h1 h1' h2 h2' h3 h3'
  have hp (a A : ℝ) (ha : 0 < a) (hA : 0 < A) (hh : (a/δ)^2 = (A/δ)^2) : a = A :=
    (div_left_inj₀ hδ.ne').mp ((sq_eq_sq_iff_eq_or_eq_neg.mp hh).resolve_right
      (by linarith [div_pos ha hδ,div_pos hA hδ]))
  exact Prod.ext (add_right_cancel ((div_left_inj₀ (mul_pos hH hδ).ne').mp hq'))
    (Prod.ext rfl (Prod.ext (hp a A ha hA ha') (hp b B hb hB hb')))

private def reflectThree (x : Fin 3 → ℝ) (i : Fin 3) : ℝ := -x (Fin.rev i)

private theorem reflect_three_logLik (x : Fin 3 → ℝ) (q c a b : ℝ) :
    AE4SSTD.logLik (fun _ ↦ 1) (q,-c,b,a) (reflectThree x) =
      AE4SSTD.logLik (fun _ ↦ 1) (q,c,a,b) x := by
  rw [← reflect_logLik _ _ q c a b]
  unfold AE4SSTD.logLik AE1SSTD.fixedShapeLogLik
  simp only [reflectThree, Fin.sum_univ_three,
    show Fin.rev (0 : Fin 3) = 2 by decide, show Fin.rev (1 : Fin 3) = 1 by decide,
    show Fin.rev (2 : Fin 3) = 0 by decide]
  change _ + (_ + _ + _) = _ + (_ + _ + _)
  ring

private theorem reflect_three_max (x : Fin 3 → ℝ) {q c a b : ℝ}
    (hm : IsMaxOn (fun p ↦ AE4SSTD.logLik (fun _ ↦ 1) p x)
      (AE4SSTD.domain univ univ univ) (q,c,a,b)) :
    IsMaxOn (fun p ↦ AE4SSTD.logLik (fun _ ↦ 1) p (reflectThree x))
      (AE4SSTD.domain univ univ univ) (q,-c,b,a) := by
  rintro ⟨s,t,l,r⟩ ht
  change AE4SSTD.logLik _ (s,t,l,r) (reflectThree x) ≤ AE4SSTD.logLik _ (q,-c,b,a) (reflectThree x)
  rw [reflect_three_logLik x q c a b, ← neg_neg t, reflect_three_logLik x s (-t) r l]
  exact hm ⟨ht.1,ht.2.2.1,ht.2.1,mem_univ _,mem_univ _,mem_univ _⟩

private theorem reflect_score (q c a b t : ℝ) :
    score q (-c,b,a) (-t) = -score q (c,a,b) t := by
  unfold score
  dsimp only
  rw [neg_sub_neg, neg_sub_neg]
  ring

private theorem three_levels_separate (x : Fin 3 → ℝ) (hx : StrictMono x)
    (hmid : x 0+x 2 ≠ 2*x 1) {p r : AE4SSTD.Parameter}
    (hp : p ∈ AE4SSTD.domain univ univ univ)
    (hr : r ∈ AE4SSTD.domain univ univ univ)
    (hmp : IsMaxOn (fun z ↦ AE4SSTD.logLik (fun _ ↦ 1) z x)
      (AE4SSTD.domain univ univ univ) p)
    (hmr : IsMaxOn (fun z ↦ AE4SSTD.logLik (fun _ ↦ 1) z x)
      (AE4SSTD.domain univ univ univ) r)
    (he : ∀ i, score p.1 p.2 (x i) = score r.1 r.2 (x i)) : p = r := by
  obtain ⟨q,c,a,b⟩ := p
  obtain ⟨Q,C,A,B⟩ := r
  have hq : 2 < q := hp.1
  have ha : 0 < a := hp.2.1
  have hb : 0 < b := hp.2.2.1
  have hQ : 2 < Q := hr.1
  have hA : 0 < A := hr.2.1
  have hB : 0 < B := hr.2.2.1
  obtain ⟨hpL,hpR⟩ := occupied_sides x hx hq ha hb hmp
  obtain ⟨hrL,hrR⟩ := occupied_sides x hx hQ hA hB hmr
  have hgap : x 1 < x 2 := hx (by decide)
  have hgap' : x 0 < x 1 := hx (by decide)
  have hneq := no_midpoint_contact x hmid hq ha hb hpL hpR hmp
  rcases hneq.lt_or_gt with hc | hc
  · have h' : score q (c,a,b) (x 1) < 0 := (score_sign hq ha hb).2.mpr hc
    have hc' : C < x 1 := (score_sign hQ hA hB).2.mp (by rwa [← he 1])
    exact score_reconstruction_one_left x hq hQ ha hb hA hB hpL hc hrL hc' hgap hmp hmr he
  · have h' : 0 < score q (c,a,b) (x 1) := (score_sign hq ha hb).1.mpr hc
    have hc' : x 1 < C := (score_sign hQ hA hB).1.mp (by rwa [← he 1])
    let y := reflectThree x
    have h0 : y 0 < -c := neg_lt_neg hpR
    have h1 : -c < y 1 := neg_lt_neg hc
    have h0' : y 0 < -C := neg_lt_neg hrR
    have h1' : -C < y 1 := neg_lt_neg hc'
    have h2 : y 1 < y 2 := neg_lt_neg hgap'
    have e (i : Fin 3) : score q (-c,b,a) (y i) = score Q (-C,B,A) (y i) := by
      dsimp [y,reflectThree]
      rw [reflect_score,reflect_score]
      exact congrArg Neg.neg (he (Fin.rev i))
    have h := score_reconstruction_one_left y hq hQ hb ha hB hA h0 h1 h0' h1' h2
      (reflect_three_max x hmp) (reflect_three_max x hmr) e
    have h' := congrArg (fun p : AE4SSTD.Parameter ↦ (p.1,-p.2.1,p.2.2.2,p.2.2.1)) h
    simpa only [neg_neg] using h'


private theorem ae_no_midpoint (e : Equiv.Perm (Fin 3)) :
    ∀ᵐ x : Fin 3 → ℝ ∂volume, x (e 0)+x (e 2) ≠ 2*x (e 1) := by
  let L : (Fin 3 → ℝ) →L[ℝ] ℝ := proj (R := ℝ) (φ := fun _ : Fin 3 ↦ ℝ) (e 0) + proj (e 2) -
    (2:ℝ) • proj (e 1)
  let K : Submodule ℝ (Fin 3 → ℝ) := LinearMap.ker L.toLinearMap
  have hK : K ≠ ⊤ := by
    intro h
    have he : Pi.single (e 0) (1 : ℝ) ∈ K := h ▸ Submodule.mem_top
    change L (Pi.single (e 0) 1) = 0 at he
    have h₂ : e 2 ≠ e 0 := fun he ↦ (by decide : (2 : Fin 3) ≠ 0) (e.injective he)
    have h₁ : e 1 ≠ e 0 := fun he ↦ (by decide : (1 : Fin 3) ≠ 0) (e.injective he)
    norm_num [L,Pi.single_apply,h₂,h₁] at he
  rw [ae_iff, show {x : Fin 3 → ℝ | ¬ x (e 0)+x (e 2) ≠ 2*x (e 1)} = (K : Set _) by
    ext x
    simp [K,L,sub_eq_zero]]
  exact Measure.addHaar_submodule volume K hK

private theorem permute_three_logLik (x : Fin 3 → ℝ) (e : Equiv.Perm (Fin 3))
    (p : AE4SSTD.Parameter) :
    AE4SSTD.logLik (fun _ ↦ 1) p (x ∘ e) = AE4SSTD.logLik (fun _ ↦ 1) p x := by
  unfold AE4SSTD.logLik AE1SSTD.fixedShapeLogLik
  congr 1
  exact Fintype.sum_equiv e _ _ (fun _ ↦ rfl)

private theorem allFree_three_levels (k : ℕ) (hk : 0 < k) :
    ∀ᵐ x : Fin 3 → ℝ ∂volume, Function.Injective x →
      let w : Fin 3 → ℕ := fun _ ↦ k
      let y := expanded w x
      let hy := expanded_card_pos (fun _ ↦ hk) (show 0 < 3 by decide)
      let L := SS3AllFree.objective y
      (∃! p, p ∈ SS3AllFree.domain ∧ IsMaxOn L SS3AllFree.domain p) ↔
        BddAbove (L '' SS3AllFree.domain) ∧ ∃ p ∈ SS3AllFree.domain,
          fderiv ℝ L p = 0 ∧ ∀ B, SS3AllFree.boundaryValue y hy B → B ≤ L p := by
  let D := AE4SSTD.domain univ univ univ
  let w : Fin 3 → ℕ := fun _ ↦ k
  have hD : D = (Ioi (2:ℝ) ×ˢ ((univ : Set ℝ) ×ˢ (Ioi (0:ℝ) ×ˢ Ioi 0))) := by
    ext p
    simp [D,AE4SSTD.domain]
  have hOpen : IsOpen D := hD ▸ isOpen_Ioi.prod (isOpen_univ.prod (isOpen_Ioi.prod isOpen_Ioi))
  have hmids : ∀ᵐ x : Fin 3 → ℝ ∂volume,
      ∀ e : Equiv.Perm (Fin 3), x (e 0)+x (e 2) ≠ 2*x (e 1) :=
    eventually_all.mpr ae_no_midpoint
  filter_upwards [chart (fun _ : Fin 3 ↦ 1) (fun _ ↦ by decide) D hOpen.isLocallyClosed
      (fun _ h ↦ ⟨h.1,h.2.1,h.2.2.1⟩), hmids] with x hx hmid hinj
  dsimp only
  rw [← SS3AllFree.envelope_criterion (expanded w x)
    (expanded_card_pos (fun _ ↦ hk) (show 0 < 3 by decide))]
  refine AE6Counts.existsUnique_iff_exists ?_
  rintro p r ⟨hp,hmp⟩ ⟨hr,hmr⟩
  have hscale (t : AE4SSTD.Parameter) :
      AE4SSTD.logLik w t x = (k : ℝ)*AE4SSTD.logLik (fun _ ↦ 1) t x := by
    unfold AE4SSTD.logLik AE1SSTD.fixedShapeLogLik
    simp only [w,Fin.sum_univ_three,Nat.cast_one,one_mul]
    ring
  have hk' : 0 < (k : ℝ) := by exact_mod_cast hk
  have transfer {z : ℝ × ℝ × ℝ × ℝ} (hz : z ∈ SS3AllFree.domain)
      (hm : IsMaxOn (SS3AllFree.objective (expanded w x)) SS3AllFree.domain z) :
      IsMaxOn (fun t ↦ AE4SSTD.logLik (fun _ ↦ 1) t x) D (allFreeChart z) := by
    intro t ht
    obtain ⟨s,hs,rfl⟩ := allFree_surj ht
    have h : SS3AllFree.objective (expanded w x) s ≤ SS3AllFree.objective (expanded w x) z := hm hs
    rw [allFree_value w x hs, allFree_value w x hz, hscale, hscale] at h
    exact (mul_le_mul_iff_of_pos_left hk').mp (exp_le_exp.mp h)
  let e := Tuple.sort x
  let y := x ∘ e
  have horder : StrictMono y := (Tuple.monotone_sort x).strictMono_of_injective
    (hinj.comp e.injective)
  have sortMax {z : AE4SSTD.Parameter}
      (hm : IsMaxOn (fun t ↦ AE4SSTD.logLik (fun _ ↦ 1) t x) D z) :
      IsMaxOn (fun t ↦ AE4SSTD.logLik (fun _ ↦ 1) t y) D z := by
    intro p hp
    change AE4SSTD.logLik _ p (x ∘ e) ≤ AE4SSTD.logLik _ z (x ∘ e)
    rw [permute_three_logLik x e p, permute_three_logLik x e z]
    exact hm hp
  have he := three_levels_separate y horder (hmid e) (allFree_mem hp) (allFree_mem hr)
    (sortMax (transfer hp hmp)) (sortMax (transfer hr hmr))
    (fun i ↦ hx _ (allFree_mem hp) _ (allFree_mem hr) (transfer hp hmp) (transfer hr hmr) (e i))
  rw [← allFree_left hp, ← allFree_left hr, he]

private theorem allFree_three_chart {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (hn : 0 < n) (h3 : n = 3) (heq : ∃ c > 0, ∀ i, w i = c) :
    ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      let y := expanded w x
      let hy := expanded_card_pos hw hn
      let L := SS3AllFree.objective y
      (∃! p, p ∈ SS3AllFree.domain ∧ IsMaxOn L SS3AllFree.domain p) ↔
        BddAbove (L '' SS3AllFree.domain) ∧ ∃ p ∈ SS3AllFree.domain,
          fderiv ℝ L p = 0 ∧ ∀ B, SS3AllFree.boundaryValue y hy B → B ≤ L p := by
  subst n
  obtain ⟨c,hc,hc'⟩ := heq
  have he : w = fun _ ↦ c := funext hc'
  subst w
  exact allFree_three_levels c hc

private def penalty (c a b t : ℝ) : ℝ :=
  log (1 + (max (c-t) 0 / a)^2) + log (1 + (max (t-c) 0 / b)^2)

private theorem log_square_mono {u v : ℝ} (hu : 0 ≤ u) (h : u ≤ v) :
    log (1+u^2) ≤ log (1+v^2) := by
  apply strictMonoOn_log.monotoneOn (show 0 < 1+u^2 by positivity)
    (show 0 < 1+v^2 by positivity)
  nlinarith [mul_nonneg (sub_nonneg.mpr h) (show 0 ≤ v+u by linarith)]

private theorem log_square_pos {u : ℝ} (hu : 0 < u) : 0 < log (1+u^2) :=
  log_pos (by nlinarith [sq_pos_of_pos hu])

private theorem penalty_nonneg (c a b t : ℝ) : 0 ≤ penalty c a b t :=
  add_nonneg (log_nonneg (by nlinarith [sq_nonneg (max (c-t) 0/a)]))
    (log_nonneg (by nlinarith [sq_nonneg (max (t-c) 0/b)]))

private theorem compare_two_levels {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (x : Fin n → ℝ) {l r : ℝ} (hlr : l < r) (hs : ∀ i, x i = l ∨ x i = r)
    (hl : ∃ i, x i = l) (hr : ∃ i, x i = r) {q c a b : ℝ}
    (hq : 2 < q) (ha : 0 < a) (hb : 0 < b) :
    ¬ IsMaxOn (fun p ↦ AE4SSTD.logLik w p x) (AE4SSTD.domain univ univ univ) (q,c,a,b) := by
  let S := a+b
  have hS : 0 < S := add_pos ha hb
  let left := max (c-l) 0/a
  let right := max (r-c) 0/b
  have hleft : 0 ≤ left := div_nonneg (le_max_right _ _) ha.le
  have hright : 0 ≤ right := div_nonneg (le_max_right _ _) hb.le
  let R := (r-l)/S
  have hR : 0 < R := div_pos (sub_pos.mpr hlr) hS
  have hgap : r-l ≤ a*left + b*right := by
    unfold left right
    rw [mul_comm a, div_mul_cancel₀ _ ha.ne', mul_comm b, div_mul_cancel₀ _ hb.ne']
    linarith [le_max_left (c-l) 0, le_max_left (r-c) 0]
  have hshape : 0 < (q+1)/2 := by linarith
  let old := ∑ i, (w i : ℝ) * penalty c a b (x i)
  have move (anchor away : ℝ) (haw : away ≠ anchor)
      (hs' : ∀ i, x i = anchor ∨ x i = away) (hd : |away-anchor| = r-l)
      (he : ∑ i, (w i : ℝ) * (if x i = anchor then 0 else log (1+R^2)) < old) :
      ∃ p ∈ AE4SSTD.domain univ univ univ,
        AE4SSTD.logLik w (q,c,a,b) x < AE4SSTD.logLik w p x := by
    let cost (v : ℝ) := ∑ i, (w i : ℝ) *
      (if x i = anchor then 0 else log (1+(|away-anchor|/v)^2))
    have hcost : ContinuousAt cost S := by
      apply (show ContinuousOn cost (Ioi 0) from ?_).continuousAt (Ioi_mem_nhds hS)
      apply continuousOn_finsetSum Finset.univ
      intro i _
      by_cases h : x i = anchor
      · simpa only [if_pos h, mul_zero] using
          (continuousOn_const : ContinuousOn (fun _ : ℝ ↦ (0 : ℝ)) (Ioi 0))
      · simp only [h, ↓reduceIte]
        have hf : ContinuousOn (fun v : ℝ ↦ |away-anchor|/v) (Ioi 0) :=
          continuousOn_const.div continuousOn_id (fun v hv ↦ (show 0 < v from hv).ne')
        exact (((hf.pow 2).const_add 1).log (fun v _ ↦
          (show 0 < 1+(|away-anchor|/v)^2 by positivity).ne')).const_mul _
    have hval : cost S < old := by simpa only [cost, hd, R] using he
    have hnhd : ∀ᶠ v : ℝ in 𝓝[<] S, cost v < old :=
      (hcost.eventually_lt continuousAt_const hval).filter_mono nhdsWithin_le_nhds
    have hpos : ∀ᶠ v : ℝ in 𝓝[<] S, 0 < v :=
      Filter.Eventually.filter_mono nhdsWithin_le_nhds (Ioi_mem_nhds hS)
    have hlt : ∀ᶠ v : ℝ in 𝓝[<] S, v < S := self_mem_nhdsWithin
    obtain ⟨v,hv,hvpos,hvlt⟩ := (hnhd.and (hpos.and hlt)).exists
    let L := if away < anchor then v else S-v
    let B := if away < anchor then S-v else v
    have hL : 0 < L := by unfold L; split <;> linarith
    have hB : 0 < B := by unfold B; split <;> linarith
    have hsum : L+B = a+b := by unfold L B; split <;> dsimp [S] <;> ring
    have hc : ∑ i, (w i : ℝ) * penalty anchor L B (x i) = cost v := by
      apply Finset.sum_congr rfl
      intro i _
      rcases hs' i with hi | hi
      · simp [hi, penalty]
      · by_cases h : away < anchor
        · simp [hi, haw, penalty, L, B, h, max_eq_right (sub_nonpos.mpr h.le),
            max_eq_left (sub_nonneg.mpr h.le), abs_of_neg (sub_neg.mpr h),
            neg_sub]
        · have hh := le_of_not_gt h
          simp [hi, haw, penalty, L, B, h, max_eq_right (sub_nonpos.mpr hh),
            max_eq_left (sub_nonneg.mpr hh), abs_of_nonneg (sub_nonneg.mpr hh)]
    refine ⟨(q,anchor,L,B),⟨hq,hL,hB,mem_univ _,mem_univ _,mem_univ _⟩,?_⟩
    have form (t L B : ℝ) :
        AE4SSTD.logLik w (q,t,L,B) x = (∑ i, (w i : ℝ)) *
          (TwoPieceStudent.logPeak q - log (L+B)) -
          (q+1)/2 * ∑ i, (w i : ℝ) * penalty t L B (x i) := by
      unfold AE4SSTD.logLik AE1SSTD.fixedShapeLogLik penalty
      dsimp only
      simp only [Finset.mul_sum, Finset.sum_mul, ← Finset.sum_add_distrib,
        ← Finset.sum_sub_distrib]
      apply Finset.sum_congr rfl
      intro i _
      ring
    rw [form, form, hsum, hc]
    exact sub_lt_sub_left (mul_lt_mul_of_pos_left hv hshape) _
  have right_case (h : left ≤ right) :
      ∃ p ∈ AE4SSTD.domain univ univ univ,
        AE4SSTD.logLik w (q,c,a,b) x < AE4SSTD.logLik w p x := by
    have hge : R ≤ right := (div_le_iff₀ hS).mpr (by
      dsimp [S]
      nlinarith [mul_nonneg ha.le (sub_nonneg.mpr h)])
    have hpen : log (1+R^2) ≤ penalty c a b r := by
      unfold penalty
      exact (log_square_mono hR.le hge).trans (le_add_of_nonneg_left (log_nonneg
        (by nlinarith [sq_nonneg (max (c-r) 0/a)])))
    refine move l r hlr.ne' hs (abs_of_pos (sub_pos.mpr hlr)) (Finset.sum_lt_sum ?_ ?_)
    · intro i _
      apply mul_le_mul_of_nonneg_left _ (by exact_mod_cast (hw i).le)
      rcases hs i with hi | hi
      · simp [hi, penalty_nonneg]
      · simp [hi, hlr.ne', hpen]
    · by_cases he : R = right
      · have hle : right ≤ left := by
          by_contra! hh
          have hmul := mul_pos ha (sub_pos.mpr hh)
          have hRS : R*S = r-l := div_mul_cancel₀ (r-l) hS.ne'
          rw [he] at hRS
          dsimp [S] at hRS
          nlinarith
        obtain ⟨i,hi⟩ := hl
        refine ⟨i,Finset.mem_univ i,mul_lt_mul_of_pos_left ?_ (by exact_mod_cast hw i)⟩
        rw [hi, if_pos rfl]
        unfold penalty
        exact add_pos_of_pos_of_nonneg (log_square_pos (hR.trans_le (by simpa only [he] using hle)))
          (log_nonneg (by nlinarith [sq_nonneg (max (l-c) 0/b)]))
      · obtain ⟨i,hi⟩ := hr
        refine ⟨i,Finset.mem_univ i,mul_lt_mul_of_pos_left ?_ (by exact_mod_cast hw i)⟩
        rw [hi, if_neg hlr.ne', penalty]
        apply lt_of_lt_of_le _ (le_add_of_nonneg_left (log_nonneg
          (by nlinarith [sq_nonneg (max (c-r) 0/a)])))
        apply log_lt_log (by positivity)
        nlinarith [mul_pos (sub_pos.mpr (lt_of_le_of_ne hge he))
          (show 0 < right+R by linarith)]
  have left_case (h : right < left) :
      ∃ p ∈ AE4SSTD.domain univ univ univ,
        AE4SSTD.logLik w (q,c,a,b) x < AE4SSTD.logLik w p x := by
    have hlt : R < left := (div_lt_iff₀ hS).mpr (by
      dsimp [S]
      nlinarith [mul_pos hb (sub_pos.mpr h)])
    have hpen : log (1+R^2) < penalty c a b l := by
      unfold penalty
      apply lt_of_lt_of_le _ (le_add_of_nonneg_right (log_nonneg
        (by nlinarith [sq_nonneg (max (l-c) 0/b)])))
      apply log_lt_log (by positivity)
      nlinarith [mul_pos (sub_pos.mpr hlt) (show 0 < left+R by linarith)]
    refine move r l hlr.ne (fun i ↦ (hs i).symm) (by rw [abs_of_neg (sub_neg.mpr hlr), neg_sub]) (Finset.sum_lt_sum ?_ ?_)
    · intro i _
      apply mul_le_mul_of_nonneg_left _ (by exact_mod_cast (hw i).le)
      rcases hs i with hi | hi
      · simp [hi, hlr.ne, hpen.le]
      · simp [hi, penalty_nonneg]
    · obtain ⟨i,hi⟩ := hl
      refine ⟨i,Finset.mem_univ i,mul_lt_mul_of_pos_left ?_ (by exact_mod_cast hw i)⟩
      simpa only [hi, if_neg hlr.ne] using hpen
  intro hm
  obtain ⟨p,hp,hlt⟩ := (le_or_gt left right).elim right_case left_case
  exact hlt.not_ge (hm hp)

/-- With unrestricted parameters, a nonempty sample on at most two
occupied levels never has a finite maximizer. -/
private theorem allFree_two_level_nonattainment {n : ℕ} (w : Fin n → ℕ)
    (hw : ∀ i, 0 < w i) (hn : 0 < n) (x : Fin n → ℝ) {l r : ℝ}
    (hs : ∀ i, x i = l ∨ x i = r) :
    ¬ ∃ p ∈ SS3AllFree.domain, IsMaxOn (SS3AllFree.objective (expanded w x)) SS3AllFree.domain p := by
  rintro ⟨p,hp,hm⟩
  have hmem := allFree_mem hp
  have hmax : IsMaxOn (fun t ↦ AE4SSTD.logLik w t x) (AE4SSTD.domain univ univ univ)
      (allFreeChart p) := by
    intro t ht
    obtain ⟨s,hs',rfl⟩ := allFree_surj ht
    apply exp_le_exp.mp
    rw [← allFree_value w x hs', ← allFree_value w x hp]
    exact hm hs'
  rcases lt_trichotomy l r with h | h | h
  · by_cases hl : ∃ i, x i = l
    · by_cases hr : ∃ i, x i = r
      · exact compare_two_levels w hw x h hs hl hr hmem.1 hmem.2.1 hmem.2.2.1 hmax
      · exact AE4SSTD.constant_nonattainment w hw hn x l (fun i ↦
          (hs i).resolve_right fun hi ↦ hr ⟨i,hi⟩) _ hmem hmax
    · exact AE4SSTD.constant_nonattainment w hw hn x r (fun i ↦
        (hs i).resolve_left fun hi ↦ hl ⟨i,hi⟩) _ hmem hmax
  · exact AE4SSTD.constant_nonattainment w hw hn x r (fun i ↦ by simpa only [h, or_self] using hs i)
      _ hmem hmax
  · by_cases hl : ∃ i, x i = l
    · by_cases hr : ∃ i, x i = r
      · exact compare_two_levels w hw x h (fun i ↦ (hs i).symm) hr hl
          hmem.1 hmem.2.1 hmem.2.2.1 hmax
      · exact AE4SSTD.constant_nonattainment w hw hn x l (fun i ↦
          (hs i).resolve_right fun hi ↦ hr ⟨i,hi⟩) _ hmem hmax
    · exact AE4SSTD.constant_nonattainment w hw hn x r (fun i ↦
        (hs i).resolve_left fun hi ↦ hl ⟨i,hi⟩) _ hmem hmax


private theorem ae_injective_levels (n : ℕ) : ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x := by
  have h (i j : Fin n) : ∀ᵐ x : Fin n → ℝ ∂volume, i ≠ j → x i ≠ x j := by
    by_cases hij : i = j
    · exact Filter.Eventually.of_forall fun _ h ↦ (h hij).elim
    · let L : (Fin n → ℝ) →L[ℝ] ℝ := (proj (R := ℝ) (φ := fun _ : Fin n ↦ ℝ) i) - proj j
      let K : Submodule ℝ (Fin n → ℝ) := LinearMap.ker L.toLinearMap
      have hK : K ≠ ⊤ := by
        intro h
        have he : Pi.single i (1 : ℝ) ∈ K := h ▸ Submodule.mem_top
        change L (Pi.single i 1) = 0 at he
        simp [L,Pi.single_apply,Ne.symm (show i ≠ j from hij)] at he
      have hne : ∀ᵐ x : Fin n → ℝ ∂volume, x i ≠ x j := by
        rw [ae_iff, show {x : Fin n → ℝ | ¬ x i ≠ x j} = (K : Set _) by
          ext x
          simp [K,L,sub_eq_zero]]
        exact Measure.addHaar_submodule volume K hK
      exact hne.mono fun _ h _ ↦ h
  filter_upwards [eventually_all.mpr (fun i ↦ eventually_all.mpr (h i))] with x hx i j he
  by_contra hij
  exact hx i j hij he

private theorem unweighted_objective {n : ℕ} (x : Fin n → ℝ) (p : ℝ × ℝ × ℝ × ℝ) :
    SS3AllFree.objective (expanded (fun _ ↦ 1) x) p = SS3AllFree.objective x p := by
  have hN := sum_expanded (fun _ ↦ 1) x (fun _ ↦ (1 : ℝ))
  simp only [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, mul_one,
    Nat.cast_one, one_mul] at hN
  unfold SS3AllFree.objective SS3HeldSkew.objective SS3HeldShapeSkew.value SS3HeldShapeSkew.logLik
  rw [hN, sum_expanded (fun _ ↦ 1) x (fun t ↦ SS3HeldShapeSkew.loss p.2.2.2
    ((t-p.1)*SS3HeldSkew.denominatorInverse p.2.1 p.2.2.1))]
  simp

private theorem ae_allFree_ordinary {n : ℕ} (hn : 0 < n) :
    ∀ᵐ x : Fin n → ℝ ∂volume,
      (∃! p, p ∈ SS3AllFree.domain ∧ IsMaxOn (SS3AllFree.objective x) SS3AllFree.domain p) ↔
        ∃ p ∈ SS3AllFree.domain, IsMaxOn (SS3AllFree.objective x) SS3AllFree.domain p := by
  let w : Fin n → ℕ := fun _ ↦ 1
  have hw : ∀ i, 0 < w i := fun _ ↦ by decide
  have hL (x : Fin n → ℝ) : SS3AllFree.objective (expanded w x) = SS3AllFree.objective x :=
    funext (unweighted_objective x)
  by_cases hn4 : 4 ≤ n
  · filter_upwards [allFree_four_levels w hw hn4, ae_injective_levels n] with x hx hinj
    have h := hx hinj
    dsimp only at h
    rw [← SS3AllFree.envelope_criterion] at h
    simpa only [hL x] using h
  by_cases hn3 : n = 3
  · have hrep : ∃ c > 0, ∀ i, w i = c := ⟨1,by decide,fun _ ↦ rfl⟩
    filter_upwards [allFree_three_chart w hw hn hn3 hrep, ae_injective_levels n] with x hx hinj
    have h := hx hinj
    dsimp only at h
    rw [← SS3AllFree.envelope_criterion] at h
    simpa only [hL x] using h
  · apply Filter.Eventually.of_forall
    intro x
    let l := x ⟨0,hn⟩
    let r := if ht : 1 < n then x ⟨1,ht⟩ else l
    have hlevels (i : Fin n) : x i = l ∨ x i = r := by
      by_cases hi : i.val = 0
      · exact Or.inl (congrArg x (Fin.ext hi))
      · have h1 : i.val = 1 := by have := i.isLt; omega
        have ht : 1 < n := by have := i.isLt; omega
        right
        rw [show r = x ⟨1,ht⟩ by simp [r,ht]]
        exact congrArg x (Fin.ext h1)
    have hnone := allFree_two_level_nonattainment w hw hn x hlevels
    rw [hL x] at hnone
    exact ⟨ExistsUnique.exists,fun h ↦ (hnone h).elim⟩

private theorem winner_transport {P Q : Type*} {A : Set P} {D : Set Q}
    {f : P → ℝ} {g : Q → ℝ} {e : P → Q}
    (he : MapsTo e A D) (hs : SurjOn e A D) (hi : InjOn e A)
    (hf : ∀ p ∈ A, f p = g (e p))
    (hu : ∀ p ∈ D, ∀ q ∈ D, IsMaxOn g D p → IsMaxOn g D q → p = q) :
    ∀ p q, p ∈ A ∧ IsMaxOn f A p → q ∈ A ∧ IsMaxOn f A q → p = q := by
  rintro p q ⟨hp,hmp⟩ ⟨hq,hmq⟩
  have transfer {z : P} (hz : z ∈ A) (hm : IsMaxOn f A z) : IsMaxOn g D (e z) := by
    intro t ht
    obtain ⟨r,hr,rfl⟩ := hs ht
    change g (e r) ≤ g (e z)
    rw [← hf r hr, ← hf z hz]
    exact hm hr
  exact hi hp hq (hu _ (he hp) _ (he hq) (transfer hp hmp) (transfer hq hmq))

private theorem width_sum (u a : ℝ) : a/u + (1-a)/u = 1/u := by
  rw [← add_div]
  congr 1
  ring

private theorem mean_widths {u : ℝ} (hu : 0 < u) (q a m : ℝ) :
    AE1SSTD.mean q (widths q (SS3Collapse.heldMeanJoin m q u a) u a).2 = m := by
  unfold widths AE1SSTD.mean SS3Collapse.heldMeanJoin SS3Collapse.meanOffset
  dsimp only
  field_simp <;> ring

private theorem ratio_widths {u a : ℝ} (hu : 0 < u) (ha : 0 < a) (q c : ℝ) :
    AE1SSTD.skewRatio (widths q c u a).2 = (1-a)/a := by
  unfold AE1SSTD.skewRatio widths
  dsimp only
  field_simp

private theorem scaleChart_bij {q m a : ℝ} (ha : a ∈ Ioo (0 : ℝ) 1) :
    let e (u : ℝ) := (widths q (SS3Collapse.heldMeanJoin m q u a) u a).2
    let D := AE1SSTD.heldNuDomain q {m} univ {(1-a)/a}
    MapsTo e (Ioi 0) D ∧ SurjOn e (Ioi 0) D ∧ InjOn e (Ioi 0) := by
  dsimp only
  refine ⟨?_,?_,?_⟩
  · intro u hu
    have hu' : 0 < u := hu
    exact ⟨div_pos ha.1 hu',div_pos (sub_pos.mpr ha.2) hu',mean_widths hu' q a m,
      mem_univ _,ratio_widths hu' ha.1 q _⟩
  · rintro ⟨c,l,r⟩ hp
    obtain ⟨hl,hr,hm,_,hk⟩ := hp
    change 0 < l at hl
    change 0 < r at hr
    change c + TwoPieceStudent.halfMoment q * (r-l) = m at hm
    change r/l = (1-a)/a at hk
    have h := (div_eq_div_iff hl.ne' ha.1.ne').mp hk
    let u := a/l
    refine ⟨u,div_pos ha.1 hl,?_⟩
    have hL : a/u = l := by dsimp [u]; field_simp [ha.1.ne']
    have hR : (1-a)/u = r := by
      dsimp [u]
      rw [div_div_eq_mul_div]
      exact (div_eq_iff ha.1.ne').mpr h.symm
    apply Prod.ext
    · change SS3Collapse.heldMeanJoin m q u a = c
      unfold SS3Collapse.heldMeanJoin SS3Collapse.meanOffset
      have hh : (1-2*a)/u = r-l := by rw [← hL, ← hR, ← sub_div]; congr 1; ring
      rw [mul_div_assoc, hh]
      linarith
    · exact Prod.ext hL hR
  · intro u hu v hv h
    have h' := congrArg (fun p : ℝ × ℝ × ℝ ↦ p.2.1 + p.2.2) h
    change a/u+(1-a)/u = a/v+(1-a)/v at h'
    rw [width_sum, width_sum] at h'
    exact inv_injective (by simpa only [one_div] using h')

private def inverseWidth (l r : ℝ) : ℝ := 1/(l+r)
private def leftFraction (l r : ℝ) : ℝ := l/(l+r)
private def momentWidth := SS3HeldMomentsShape.inverseWidth

private theorem inverseWidth_pos {l r : ℝ} (hl : 0 < l) (hr : 0 < r) :
    0 < inverseWidth l r := one_div_pos.mpr (add_pos hl hr)

private theorem leftFraction_mem {l r : ℝ} (hl : 0 < l) (hr : 0 < r) :
    leftFraction l r ∈ Ioo (0 : ℝ) 1 :=
  ⟨div_pos hl (add_pos hl hr), (div_lt_one (add_pos hl hr)).mpr (by linarith)⟩

private theorem widths_right (q c l r : ℝ) (hl : 0 < l) (hr : 0 < r) :
    widths q c (inverseWidth l r) (leftFraction l r) = (q,c,l,r) := by
  have h := (add_pos hl hr).ne'
  unfold widths inverseWidth leftFraction
  refine Prod.ext ?_ (Prod.ext ?_ (Prod.ext ?_ ?_)) <;> first | rfl | (field_simp <;> ring)


private theorem inverseWidth_left {u a : ℝ} (hu : 0 < u) :
    inverseWidth (a/u) ((1-a)/u) = u := by
  unfold inverseWidth
  rw [width_sum, one_div_one_div]

private theorem leftFraction_left {u a : ℝ} (hu : 0 < u) :
    leftFraction (a/u) ((1-a)/u) = a := by
  unfold leftFraction
  rw [width_sum]
  field_simp

private theorem mean_repr {q c l r m : ℝ}
    (hl : 0 < l) (hr : 0 < r) (hm : AE1SSTD.mean q (c,l,r) = m) :
    SS3Collapse.heldMeanJoin m q (inverseWidth l r) (leftFraction l r) = c := by
  have h := (add_pos hl hr).ne'
  unfold SS3Collapse.heldMeanJoin SS3Collapse.meanOffset inverseWidth leftFraction
  unfold AE1SSTD.mean at hm
  dsimp only at hm
  rw [← hm]
  field_simp <;> ring

private theorem fraction_repr {c l r a : ℝ}
    (hl : 0 < l) (hr : 0 < r) (ha : 0 < a)
    (hk : AE1SSTD.skewRatio (c,l,r) = (1-a)/a) :
    leftFraction l r = a := by
  change r/l = (1-a)/a at hk
  have he := (div_eq_div_iff hl.ne' ha.ne').mp hk
  exact (div_eq_iff (add_pos hl hr).ne').mpr (by linarith)

private theorem variance_widths {u q : ℝ} (hu : 0 < u) (hq : 2 < q) (a c : ℝ) :
    AE1SSTD.variance q (widths q c u a).2 =
      SS3HeldMomentsShape.varianceFraction q a / u^2 := by
  unfold AE1SSTD.variance widths SS3HeldMomentsShape.varianceFraction
  dsimp only
  rw [width_sum]
  have he : (1-a)/u-a/u = (1-2*a)/u := by rw [← sub_div]; congr 1; ring
  rw [he]
  have hq' : q-2 ≠ 0 := (sub_pos.mpr hq).ne'
  field_simp <;> ring

private theorem momentWidth_pos {q σ a : ℝ} (hq : 2 < q) (hσ : 0 < σ)
    (ha : a ∈ Ioo (0 : ℝ) 1) : 0 < momentWidth q σ a :=
  div_pos (sqrt_pos.mpr (SS3HeldMomentsShape.varianceFraction_pos hq ⟨ha.1.le,ha.2.le⟩)) hσ

private theorem variance_momentWidth {q σ a : ℝ} (hq : 2 < q) (hσ : 0 < σ)
    (ha : a ∈ Ioo (0 : ℝ) 1) (c : ℝ) :
    AE1SSTD.variance q (widths q c (momentWidth q σ a) a).2 = σ^2 := by
  have hV := SS3HeldMomentsShape.varianceFraction_pos hq ⟨ha.1.le,ha.2.le⟩
  rw [variance_widths (momentWidth_pos hq hσ ha) hq]
  change _ / (sqrt (SS3HeldMomentsShape.varianceFraction q a) / σ)^2 = _
  rw [div_pow, sq_sqrt hV.le]
  field_simp

private theorem momentWidth_repr {q c l r σ : ℝ}
    (hq : 2 < q) (hσ : 0 < σ) (hl : 0 < l) (hr : 0 < r)
    (hV : AE1SSTD.variance q (c,l,r) = σ^2) :
    momentWidth q σ (leftFraction l r) = inverseWidth l r := by
  have hu := inverseWidth_pos hl hr
  have ha := leftFraction_mem hl hr
  have he := variance_momentWidth hq hσ ha c
  have hV' := variance_widths hu hq (leftFraction l r) c
  rw [widths_right q c l r hl hr, hV] at hV'
  rw [variance_widths (momentWidth_pos hq hσ ha) hq] at he
  have h1 := (div_eq_iff (pow_ne_zero 2 hu.ne')).mp hV'.symm
  have h2 := (div_eq_iff (pow_ne_zero 2 (momentWidth_pos hq hσ ha).ne')).mp he
  have hsq : (momentWidth q σ (leftFraction l r))^2 = (inverseWidth l r)^2 :=
    mul_left_cancel₀ (pow_ne_zero 2 hσ.ne') (h2.symm.trans h1)
  have hpos := momentWidth_pos hq hσ ha
  exact (sq_eq_sq_iff_eq_or_eq_neg.mp hsq).resolve_right (by linarith)

private theorem ordinaryWidth_join {s q : ℝ} (hs : 0 < s) (hq : 2 < q) (m a : ℝ) :
    SS3HeldMeanSkew.join m a s q =
      SS3Collapse.heldMeanJoin m q (SS3HeldSkew.denominatorInverse s q) a := by
  unfold SS3HeldMeanSkew.join SS3Collapse.heldMeanJoin SS3Collapse.meanOffset
    SS3HeldSkew.denominatorInverse
  rw [div_div_eq_mul_div, div_one]
  ring

private theorem fixedShape_transfer {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (hn : 3 ≤ n) {q : ℝ} (hq : 2 < q) {P : Type*} {A : Set P}
    (M V K : Set ℝ) (hM : IsClosed M) (hV : IsClosed V) (hK : IsClosed K)
    (c u a : P → ℝ) (hu : ∀ p ∈ A, 0 < u p) (ha : ∀ p ∈ A, a p ∈ Ioo 0 1)
    (he : MapsTo (fun p ↦ (widths q (c p) (u p) (a p)).2) A (AE1SSTD.heldNuDomain q M V K))
    (hs : SurjOn (fun p ↦ (widths q (c p) (u p) (a p)).2) A (AE1SSTD.heldNuDomain q M V K))
    (hi : InjOn (fun p ↦ (widths q (c p) (u p) (a p)).2) A) :
    ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ∀ p r, p ∈ A ∧ IsMaxOn (fun t ↦ SS3HeldShapeSkew.value (expanded w x) q (a t)
        (c t,u t)) A p → r ∈ A ∧ IsMaxOn (fun t ↦
        SS3HeldShapeSkew.value (expanded w x) q (a t) (c t,u t)) A r → p = r := by
  filter_upwards [AE1SSTD.held_nu_with_holds_ae_unique w hw hq hn M V K hM hV hK]
    with x hx hinj
  let k := (∑ i, (w i : ℝ)) * TwoPieceStudent.logPeak q
  refine winner_transport (g := fun p ↦ exp (k + AE1SSTD.fixedShapeLogLik w q p x))
    he hs hi ?_ ?_
  · intro p hp
    exact congrArg exp (weighted_logLik w x _ _ _ _ (hu p hp) (ha p hp))
  · intro p hp r hr hmp hmr
    exact hx hinj p hp r hr
      (fun _ hz ↦ (add_le_add_iff_left k).mp (exp_le_exp.mp (hmp hz)))
      (fun _ hz ↦ (add_le_add_iff_left k).mp (exp_le_exp.mp (hmr hz)))

private theorem movingShape_transfer_with {n : ℕ} (w : Fin n → ℕ)
    {P : Type*} {A : Set P}
    (M V K : Set ℝ) {H : (Fin n → ℝ) → Prop}
    (hun : ∀ᵐ x : Fin n → ℝ ∂volume, H x →
      ∀ p ∈ AE4SSTD.domain M V K, ∀ r ∈ AE4SSTD.domain M V K,
        IsMaxOn (fun t ↦ AE4SSTD.logLik w t x) (AE4SSTD.domain M V K) p →
        IsMaxOn (fun t ↦ AE4SSTD.logLik w t x) (AE4SSTD.domain M V K) r → p = r)
    (q c u a : P → ℝ) (hu : ∀ p ∈ A, 0 < u p) (ha : ∀ p ∈ A, a p ∈ Ioo 0 1)
    (he : MapsTo (fun p ↦ widths (q p) (c p) (u p) (a p)) A (AE4SSTD.domain M V K))
    (hs : SurjOn (fun p ↦ widths (q p) (c p) (u p) (a p)) A (AE4SSTD.domain M V K))
    (hi : InjOn (fun p ↦ widths (q p) (c p) (u p) (a p)) A) :
    ∀ᵐ x : Fin n → ℝ ∂volume, H x →
      ∀ p r, p ∈ A ∧ IsMaxOn (fun t ↦ SS3HeldShapeSkew.value (expanded w x) (q t) (a t)
        (c t,u t)) A p → r ∈ A ∧ IsMaxOn (fun t ↦
        SS3HeldShapeSkew.value (expanded w x) (q t) (a t) (c t,u t)) A r → p = r := by
  filter_upwards [hun] with x hx hinj
  refine winner_transport (g := fun p ↦ exp (AE4SSTD.logLik w p x)) he hs hi ?_ ?_
  · intro p hp
    exact congrArg exp (weighted_logLik w x _ _ _ _ (hu p hp) (ha p hp))
  · intro p hp r hr hmp hmr
    exact hx hinj p hp r hr (fun _ hz ↦ exp_le_exp.mp (hmp hz))
      (fun _ hz ↦ exp_le_exp.mp (hmr hz))

private theorem movingShape_transfer {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (hn : 4 ≤ n) {P : Type*} {A : Set P}
    (M V K : Set ℝ) (hM : IsClosed M) (hV : IsClosed V) (hK : IsClosed K)
    (q c u a : P → ℝ) (hu : ∀ p ∈ A, 0 < u p) (ha : ∀ p ∈ A, a p ∈ Ioo 0 1)
    (he : MapsTo (fun p ↦ widths (q p) (c p) (u p) (a p)) A (AE4SSTD.domain M V K))
    (hs : SurjOn (fun p ↦ widths (q p) (c p) (u p) (a p)) A (AE4SSTD.domain M V K))
    (hi : InjOn (fun p ↦ widths (q p) (c p) (u p) (a p)) A) :
    ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ∀ p r, p ∈ A ∧ IsMaxOn (fun t ↦ SS3HeldShapeSkew.value (expanded w x) (q t) (a t)
        (c t,u t)) A p → r ∈ A ∧ IsMaxOn (fun t ↦
        SS3HeldShapeSkew.value (expanded w x) (q t) (a t) (c t,u t)) A r → p = r :=
  movingShape_transfer_with w M V K
    (AE4SSTD.ae_unique_with_holds w hw hn M V K hM hV hK) q c u a hu ha he hs hi

private theorem mean_skew_separation {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (m a : ℝ) (V : Set ℝ) (hV : IsClosed V) :
    ∀ᵐ x : Fin n → ℝ ∂volume,
      (4 ≤ n ∧ Function.Injective x ∨
        a = 1/2 ∧ ∃ i j, x i ≠ m ∧ x j ≠ m ∧ (x i-m)^2 ≠ (x j-m)^2) →
      ∀ p ∈ AE4SSTD.domain {m} V {(1-a)/a}, ∀ r ∈ AE4SSTD.domain {m} V {(1-a)/a},
        IsMaxOn (fun t ↦ AE4SSTD.logLik w t x) (AE4SSTD.domain {m} V {(1-a)/a}) p →
        IsMaxOn (fun t ↦ AE4SSTD.logLik w t x) (AE4SSTD.domain {m} V {(1-a)/a}) r →
        p = r := by
  have hfour : ∀ᵐ x : Fin n → ℝ ∂volume, 4 ≤ n → Function.Injective x →
      ∀ p ∈ AE4SSTD.domain {m} V {(1-a)/a}, ∀ r ∈ AE4SSTD.domain {m} V {(1-a)/a},
        IsMaxOn (fun t ↦ AE4SSTD.logLik w t x) (AE4SSTD.domain {m} V {(1-a)/a}) p →
        IsMaxOn (fun t ↦ AE4SSTD.logLik w t x) (AE4SSTD.domain {m} V {(1-a)/a}) r →
        p = r := by
    by_cases hn : 4 ≤ n
    · filter_upwards [AE4SSTD.ae_unique_with_holds w hw hn {m} V {(1-a)/a}
        isClosed_singleton hV isClosed_singleton] with x hx _
      exact hx
    · exact Filter.Eventually.of_forall fun _ h ↦ (hn h).elim
  filter_upwards [hfour, AE4SSTD.held_mean_unit_skew_ae_unique w hw m V hV] with x hx hu h
  rcases h with ⟨hn,hx'⟩ | ⟨rfl,hx'⟩
  · exact hx hn hx'
  · simpa only [show (1-(1/2:ℝ))/(1/2)=1 by norm_num] using hu hx'

private theorem ordered_levels {x : Fin n → ℝ} (hx : Function.Injective x) (hn : 4 ≤ n) :
    ∃ a b c d : ℝ, a < b ∧ b < c ∧ c < d ∧
      a ∈ Set.range x ∧ b ∈ Set.range x ∧ c ∈ Set.range x ∧ d ∈ Set.range x := by
  classical
  let S := Finset.univ.image x
  have hS : 4 ≤ S.card := by simpa [S, Finset.card_image_of_injective _ hx] using hn
  let f := S.orderEmbOfCardLe hS
  have mem (i : Fin 4) : f i ∈ Set.range x := by
    have h := Finset.orderEmbOfCardLe_mem S hS i
    simpa [S, f] using h
  exact ⟨f 0, f 1, f 2, f 3, f.strictMono (by decide), f.strictMono (by decide),
    f.strictMono (by decide), mem 0, mem 1, mem 2, mem 3⟩

private def normalScore (c a b t : ℝ) : ℝ :=
  max (c-t) 0/a^2 - max (t-c) 0/b^2

private theorem normal_score_sign {c a b t : ℝ} (ha : 0 < a) (hb : 0 < b) :
    (0 < normalScore c a b t ↔ t < c) ∧ (normalScore c a b t < 0 ↔ c < t) := by
  rcases lt_trichotomy t c with h | rfl | h
  · have hs := div_pos (sub_pos.mpr h) (sq_pos_of_pos ha)
    simp [normalScore,max_eq_left (sub_nonneg.mpr h.le),max_eq_right (sub_nonpos.mpr h.le),
      h,h.not_gt,hs,hs.not_gt]
  · simp [normalScore]
  · have hs := neg_neg_of_pos (div_pos (sub_pos.mpr h) (sq_pos_of_pos hb))
    simp [normalScore,max_eq_right (sub_nonpos.mpr h.le),max_eq_left (sub_nonneg.mpr h.le),
      h,h.not_gt,hs,hs.not_gt]

private theorem monic_one_root {B C D x y : ℝ} (hB : 0 ≤ B) (hD : D < 0)
    (hx : 0 < x) (hy : 0 < y)
    (h1 : x^3+B*x^2+C*x+D = 0) (h2 : y^3+B*y^2+C*y+D = 0) : x = y := by
  have h : (x-y)*(x*y*(x+y+B)-D) = 0 := by linear_combination y*h1-x*h2
  have hp : 0 < x*y*(x+y+B)-D :=
    sub_pos.mpr (hD.trans (mul_pos (mul_pos hx hy) (by linarith)))
  exact sub_eq_zero.mp ((mul_eq_zero.mp h).resolve_right hp.ne')

private theorem monic_not_three_roots {B C D x y z : ℝ} (hB : 0 ≤ B)
    (hx : 0 < x) (hy : 0 < y) (hz : 0 < z) (hxy : x ≠ y) (hyz : y ≠ z) (hxz : x ≠ z)
    (h1 : x^3+B*x^2+C*x+D = 0) (h2 : y^3+B*y^2+C*y+D = 0)
    (h3 : z^3+B*z^2+C*z+D = 0) : False := by
  have quad {s t : ℝ} (hne : s ≠ t)
      (hs : s^3+B*s^2+C*s+D = 0) (ht : t^3+B*t^2+C*t+D = 0) :
      s^2+s*t+t^2+B*(s+t)+C = 0 := by
    apply mul_left_cancel₀ (sub_ne_zero.mpr hne)
    linear_combination hs-ht
  have h : (x-z)*(x+y+z+B) = 0 := by
    linear_combination quad hxy h1 h2 - quad hyz h2 h3
  exact (show 0 < x+y+z+B by linarith).ne'
    ((mul_eq_zero.mp h).resolve_left (sub_ne_zero.mpr hxz))

private theorem normal_same_join {q c a b A B t s : ℝ}
    (ha : 0 < a) (hb : 0 < b) (hA : 0 < A) (hB : 0 < B)
    (hts : (t-c)^2 ≠ (s-c)^2)
    (hside : t < c ∧ s < c ∨ c < t ∧ c < s)
    (ht : score q (c,a,b) t = normalScore c A B t)
    (hs : score q (c,a,b) s = normalScore c A B s) : False := by
  have eqn {d l L : ℝ} (hd : 0 < d) (hl : 0 < l) (hL : 0 < L)
      (h : spatialMagnitude q l d = d/L^2) : l^2+d^2 = (q+1)*L^2 := by
    unfold spatialMagnitude at h
    have e := (div_eq_div_iff (by positivity) (pow_ne_zero 2 hL.ne')).mp h
    apply mul_left_cancel₀ hd.ne'
    linear_combination -e
  rcases hside with ⟨htl,hsl⟩ | ⟨htr,hsr⟩
  · have eq (z : ℝ) (hz : z < c) (he : score q (c,a,b) z = normalScore c A B z) :
        a^2+(c-z)^2 = (q+1)*A^2 := by
      rw [score_eq_left hz.le] at he
      have hn := max_eq_left (sub_nonneg.mpr hz.le : 0 ≤ c-z)
      have hz' := max_eq_right (sub_nonpos.mpr hz.le : z-c ≤ 0)
      exact eqn (sub_pos.mpr hz) ha hA (by simpa [normalScore,hn,hz'] using he)
    have e1 := eq t htl ht
    have e2 := eq s hsl hs
    exact hts (by nlinarith only [e1,e2])
  · have eq (z : ℝ) (hz : c < z) (he : score q (c,a,b) z = normalScore c A B z) :
        b^2+(z-c)^2 = (q+1)*B^2 := by
      rw [score_eq_right hz.le] at he
      apply eqn (sub_pos.mpr hz) hb hB
      apply neg_inj.mp
      simpa [normalScore,max_eq_left (sub_nonneg.mpr hz.le),
        max_eq_right (sub_nonpos.mpr hz.le)] using he
    have e1 := eq t htr ht
    have e2 := eq s hsr hs
    exact hts (by linarith only [e1,e2])

private theorem normal_unit_skew {q c a A t s : ℝ}
    (ha : 0 < a) (hA : 0 < A) (ht : t ≠ c) (hs : s ≠ c) (hrad : (t-c)^2 ≠ (s-c)^2)
    (he : score q (c,a,a) t = normalScore c A A t)
    (hf : score q (c,a,a) s = normalScore c A A s) : False := by
  have eq (z : ℝ) (hz : z ≠ c) (hg : score q (c,a,a) z = normalScore c A A z) :
      a^2+(z-c)^2 = (q+1)*A^2 := by
    have hA' : 0 < A^2 := sq_pos_of_pos hA
    have hD : 0 < a^2+(z-c)^2 := by positivity
    have h : (q+1)*(z-c)/(a^2+(z-c)^2) = (z-c)/A^2 := by
      rcases hz.lt_or_gt with hl | hr
      · rw [score_eq_left hl.le] at hg
        simp only [normalScore,max_eq_left (sub_nonneg.mpr hl.le),
          max_eq_right (sub_nonpos.mpr hl.le),zero_div,sub_zero] at hg
        unfold spatialMagnitude at hg
        rw [show z-c = -(c-z) by ring,neg_sq,mul_neg,neg_div,neg_div]
        exact congrArg Neg.neg hg
      · rw [score_eq_right hr.le] at hg
        simp only [normalScore,max_eq_left (sub_nonneg.mpr hr.le),
          max_eq_right (sub_nonpos.mpr hr.le),zero_div,zero_sub] at hg
        exact neg_inj.mp hg
    have h' := (div_eq_div_iff hD.ne' hA'.ne').mp h
    apply mul_left_cancel₀ (sub_ne_zero.mpr hz)
    linear_combination -h'
  exact hrad (by linarith [eq t ht he,eq s hs hf])

private theorem normal_exterior {q c d a b A B : ℝ}
    (hq : 2 < q) (ha : 0 < a) (hb : 0 < b) (hA : 0 < A) (hB : 0 < B)
    (hcd : c < d) {t₀ t₁ t₂ t₃ : ℝ}
    (h01 : t₀ < t₁) (h12 : t₁ < t₂) (h23 : t₂ < t₃)
    (he : ∀ t ∈ ({t₀,t₁,t₂,t₃} : Finset ℝ), score q (c,a,b) t = normalScore d A B t) :
    False := by
  have hgap (t : ℝ) (ht : t ∈ ({t₀,t₁,t₂,t₃} : Finset ℝ)) : t < c ∨ d < t := by
    by_contra! hg
    rcases hg.1.eq_or_lt with h | h
    · subst t
      have hn := (normal_score_sign hA hB).1.mpr hcd
      rw [← he c ht] at hn
      simpa [score] using hn
    · have hz := (score_sign hq ha hb).2.mpr h
      rw [he t ht] at hz
      exact (hg.2.not_gt ((normal_score_sign hA hB).2.mp hz)).elim
  let Δ := d-c
  have hΔ : 0 < Δ := sub_pos.mpr hcd
  have left (t : ℝ) (ht : t < c) (h : score q (c,a,b) t = normalScore d A B t) :
      let r := c-t
      r^3+Δ*r^2+(a^2-(q+1)*A^2)*r+Δ*a^2 = 0 := by
    intro r
    have hd := ht.trans hcd
    rw [score_eq_left ht.le] at h
    simp only [spatialMagnitude,normalScore,max_eq_left (sub_nonneg.mpr hd.le),
      max_eq_right (sub_nonpos.mpr hd.le),zero_div,sub_zero] at h
    have h' := (div_eq_div_iff (by positivity) (pow_ne_zero 2 hA.ne')).mp h
    dsimp [r,Δ]
    linear_combination -h'
  have right (t : ℝ) (ht : d < t) (h : score q (c,a,b) t = normalScore d A B t) :
      let r := t-d
      r^3+2*Δ*r^2+(Δ^2+b^2-(q+1)*B^2)*r-(q+1)*B^2*Δ = 0 := by
    intro r
    have hc := hcd.trans ht
    rw [score_eq_right hc.le] at h
    simp only [normalScore,max_eq_left (sub_nonneg.mpr ht.le),
      max_eq_right (sub_nonpos.mpr ht.le),zero_div,zero_sub] at h
    have h' := (div_eq_div_iff (by positivity) (pow_ne_zero 2 hB.ne')).mp
      (neg_inj.mp h : spatialMagnitude q b (t-c) = (t-d)/B^2)
    dsimp [r,Δ] at *
    unfold spatialMagnitude at *
    linear_combination -h'
  rcases hgap t₂ (by simp) with h | h
  · have h0 := (h01.trans h12).trans h
    have h1 := h12.trans h
    apply monic_not_three_roots hΔ.le (sub_pos.mpr h0) (sub_pos.mpr h1) (sub_pos.mpr h)
      (by linarith) (by linarith) (by linarith)
      (left t₀ h0 (he _ (by simp))) (left t₁ h1 (he _ (by simp))) (left t₂ h (he _ (by simp)))
  · have h' := h.trans h23
    have hD : -((q+1)*B^2*Δ) < 0 := neg_neg_of_pos
      (mul_pos (mul_pos (by linarith) (sq_pos_of_pos hB)) hΔ)
    have hx := monic_one_root (by positivity : 0 ≤ 2*Δ) (by simpa [neg_mul] using hD)
      (sub_pos.mpr h) (sub_pos.mpr h') (right t₂ h (he _ (by simp)))
      (right t₃ h' (he _ (by simp)))
    linarith

private theorem normal_reflect (c a b t : ℝ) :
    normalScore (-c) b a (-t) = -normalScore c a b t := by
  unfold normalScore
  rw [neg_sub_neg,neg_sub_neg]
  ring

private theorem normal_four_levels {q c d a b A B : ℝ}
    (hq : 2 < q) (ha : 0 < a) (hb : 0 < b) (hA : 0 < A) (hB : 0 < B)
    {x : Fin n → ℝ} (hx : Function.Injective x) (hn : 4 ≤ n)
    (he : ∀ i, score q (c,a,b) (x i) = normalScore d A B (x i)) : False := by
  obtain ⟨t₀,t₁,t₂,t₃,h01,h12,h23,h0,h1,h2,h3⟩ := ordered_levels hx hn
  have equal (t : ℝ) (ht : t ∈ ({t₀,t₁,t₂,t₃} : Finset ℝ)) :
      score q (c,a,b) t = normalScore d A B t := by
    have ht' : t ∈ range x := by
      simp only [Finset.mem_insert,Finset.mem_singleton] at ht
      rcases ht with rfl | rfl | rfl | rfl <;> assumption
    obtain ⟨i,rfl⟩ := ht'
    exact he i
  rcases lt_trichotomy c d with h | rfl | h
  · exact normal_exterior hq ha hb hA hB h h01 h12 h23 equal
  · by_cases h : t₁ < c
    · have h' := h01.trans h
      have hrad : (t₀-c)^2 ≠ (t₁-c)^2 := by
        have hh := (sq_lt_sq.mpr (by rw [abs_of_neg (sub_neg.mpr h),
          abs_of_neg (sub_neg.mpr h')]; linarith) : (t₁-c)^2 < (t₀-c)^2)
        exact hh.ne'
      exact normal_same_join ha hb hA hB hrad (Or.inl ⟨h',h⟩)
        (equal _ (by simp)) (equal _ (by simp))
    · have h' := (le_of_not_gt h).trans_lt h12
      have h'' := h'.trans h23
      have hrad : (t₂-c)^2 ≠ (t₃-c)^2 := by
        have hh := (sq_lt_sq.mpr (by rw [abs_of_pos (sub_pos.mpr h'),
          abs_of_pos (sub_pos.mpr h'')]; linarith) : (t₂-c)^2 < (t₃-c)^2)
        exact hh.ne
      exact normal_same_join ha hb hA hB hrad (Or.inr ⟨h',h''⟩)
        (equal _ (by simp)) (equal _ (by simp))
  · refine normal_exterior hq hb ha hB hA (neg_lt_neg h) (neg_lt_neg h23) (neg_lt_neg h12)
      (neg_lt_neg h01) ?_
    intro t ht
    simp only [Finset.mem_insert,Finset.mem_singleton] at ht
    rcases ht with rfl | rfl | rfl | rfl <;>
      rw [reflect_score, normal_reflect] <;>
      exact congrArg Neg.neg (equal _ (by simp))

private def normalTerm (c a b t : ℝ) : ℝ :=
  log 2 - log (2*π)/2 - log (a+b) - ((max (c-t) 0/a)^2+(max (t-c) 0/b)^2)/2

private def normalLogLik (w : Fin n → ℕ) (c a b : ℝ) (x : Fin n → ℝ) : ℝ :=
  ∑ i, (w i : ℝ) * normalTerm c a b (x i)

private def normalDeriv (w : Fin n → ℕ) (c a b : ℝ)
    (x : Fin n → ℝ) : (Fin n → ℝ) →L[ℝ] ℝ :=
  ∑ i, ((w i : ℝ)*normalScore c a b (x i)) • proj i

private theorem normal_term_deriv (c a b t : ℝ) :
    HasDerivAt (normalTerm c a b) (normalScore c a b t) t := by
  have hl := ((square_max_deriv (c-t)).div_const (a^2)).comp t
    ((hasDerivAt_id t).const_sub c)
  have hr := ((square_max_deriv (t-c)).div_const (b^2)).comp t
    ((hasDerivAt_id t).sub_const c)
  convert ((hl.add hr).div_const 2).const_sub (log 2-log (2*π)/2-log (a+b)) using 1
  · ext u
    simp [normalTerm,div_pow]
  · unfold normalScore
    ring

private theorem normal_regularity (w : Fin n → ℕ) (c a b : ℝ) :
    Continuous (normalLogLik w c a b) ∧ Continuous (normalDeriv w c a b) ∧
    ∀ x, HasFDerivAt (normalLogLik w c a b) (normalDeriv w c a b x) x := by
  refine ⟨?_,?_,?_⟩
  · unfold normalLogLik
    apply continuous_finsetSum Finset.univ
    intro i _
    unfold normalTerm
    fun_prop
  · unfold normalDeriv
    apply continuous_finsetSum Finset.univ
    intro i _
    unfold normalScore
    have hcont : Continuous (fun x : Fin n → ℝ ↦
        (w i : ℝ)*(max (c-x i) 0/a^2-max (x i-c) 0/b^2)) := by fun_prop
    exact hcont.smul continuous_const
  · intro x
    unfold normalLogLik normalDeriv
    apply HasFDerivAt.fun_sum
    intro i _
    let f : (Fin n → ℝ) →L[ℝ] ℝ := proj i
    have ht := ((normal_term_deriv c a b (x i)).const_mul (w i : ℝ)).comp_hasFDerivAt x
      (f.hasFDerivAt (x := x))
    exact ht

private theorem normal_value_eq (w : Fin n → ℕ) (x : Fin n → ℝ)
    (c u a : ℝ) (hu : 0 < u) :
    SS3Normal.normalValue (expanded w x) a c u =
      exp (normalLogLik w c (a/u) ((1-a)/u) x) := by
  have hN := sum_expanded w x (fun _ ↦ (1 : ℝ))
  simp only [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, mul_one] at hN
  have hsplit (t : ℝ) :
      (((t-c)*u)/TwoPieceStudent.side a ((t-c)*u))^2 =
        (max (c-t) 0/(a/u))^2+(max (t-c) 0/((1-a)/u))^2 := by
    by_cases h : t < c
    · rw [TwoPieceStudent.side, if_pos (mul_neg_of_neg_of_pos (sub_neg.mpr h) hu),
        max_eq_left (sub_nonneg.mpr h.le),max_eq_right (sub_nonpos.mpr h.le)]
      simp only [zero_div,zero_pow (by decide : 2 ≠ 0),add_zero]
      rw [div_div_eq_mul_div, show (c-t)*u = -((t-c)*u) by ring, neg_div,neg_sq]
    · have ht := sub_nonneg.mpr (le_of_not_gt h)
      rw [TwoPieceStudent.side, if_neg (not_lt_of_ge (mul_nonneg ht hu.le)),
        max_eq_right (sub_nonpos.mpr (le_of_not_gt h)),max_eq_left ht]
      simp [div_div_eq_mul_div]
  unfold SS3Normal.normalValue normalLogLik normalTerm
  congr 1
  rw [sum_expanded w x (fun t ↦ (((t-c)*u)/TwoPieceStudent.side a ((t-c)*u))^2), hN]
  simp_rw [hsplit]
  simp only [width_sum, one_div, log_inv]
  simp only [Finset.mul_sum, Finset.sum_mul, ← Finset.sum_sub_distrib]
  apply Finset.sum_congr rfl
  intro i _
  ring

private theorem ae_normal_tie_scores (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (A : Set AE4SSTD.Parameter) (hA : IsLocallyClosed A)
    (hparam : ∀ p ∈ A, 2 < p.1 ∧ 0 < p.2.2.1 ∧ 0 < p.2.2.2) (c a b : ℝ) :
    ∀ᵐ x : Fin n → ℝ ∂volume,
      ∀ p ∈ A, IsMaxOn (fun r ↦ AE4SSTD.logLik w r x) A p →
        AE4SSTD.logLik w p x = normalLogLik w c a b x →
          ∀ i, score p.1 p.2 (x i) = normalScore c a b (x i) := by
  let _ : LocallyCompactSpace A := hA.locallyCompactSpace
  let L (p : A) := AE4SSTD.logLik w p.val
  let D (p : A) := sampleDeriv w p.val.1 p.val.2
  let G (_ : ℝ) := normalLogLik w c a b
  let B (_ : ℝ) := normalDeriv w c a b
  obtain ⟨hL,hD,hd⟩ := student_sample_regularity w A hparam
  obtain ⟨hG,hB,hb⟩ := normal_regularity w c a b
  have hG' : Continuous (fun z : ℝ × (Fin n → ℝ) ↦ G z.1 z.2) := hG.comp continuous_snd
  have hB' : Continuous (fun z : ℝ × (Fin n → ℝ) ↦ B z.1 z.2) := hB.comp continuous_snd
  have H := AE7Envelope.ae_cross_derivative
    (S := (univ : Set (A × (Fin n → ℝ)))) (T := (univ : Set (ℝ × (Fin n → ℝ))))
    isOpen_univ isOpen_univ hL.continuousOn hG'.continuousOn hD.continuousOn hB'.continuousOn
    (fun p x _ ↦ hd p x) (fun _ x _ ↦ hb x) volume
  filter_upwards [H] with x hx p hp hm he i
  have he' := hx ⟨p,hp⟩ (0:ℝ) ⟨mem_univ _,fun r _ ↦ hm r.property⟩
    ⟨mem_univ _,fun _ _ ↦ le_rfl⟩ he
  have evalD :
      D ⟨p,hp⟩ x (Pi.single i 1) = (w i : ℝ)*score p.1 p.2 (x i) := by
    simp only [D,sampleDeriv,sum_apply,smul_apply,proj_apply,smul_eq_mul]
    rw [Finset.sum_eq_single i]
    · simp
    · intro j _ hj
      simp [Pi.single_eq_of_ne hj]
    · simp
  have evalB :
      B 0 x (Pi.single i 1) = (w i : ℝ)*normalScore c a b (x i) := by
    simp only [B,normalDeriv,sum_apply,smul_apply,proj_apply,smul_eq_mul]
    rw [Finset.sum_eq_single i]
    · simp
    · intro j _ hj
      simp [Pi.single_eq_of_ne hj]
    · simp
  have h := congrArg (fun f : (Fin n → ℝ) →L[ℝ] ℝ ↦ f (Pi.single i 1)) he'
  rw [evalD,evalB] at h
  exact mul_left_cancel₀ (by exact_mod_cast (hw i).ne') h

private theorem normal_chart_continuity {Q : Type*} [TopologicalSpace Q]
    (w : Fin n → ℕ) {c a b : Q → ℝ} (hc : Continuous c) (ha : Continuous a) (hb : Continuous b)
    (hpos : ∀ p, 0 < a p ∧ 0 < b p) :
    Continuous (fun z : Q × (Fin n → ℝ) ↦ normalLogLik w (c z.1) (a z.1) (b z.1) z.2) ∧
    Continuous (fun z : Q × (Fin n → ℝ) ↦ normalDeriv w (c z.1) (a z.1) (b z.1) z.2) := by
  have hw : Continuous (fun z : Q × (Fin n → ℝ) ↦ log (a z.1+b z.1)) :=
    ((ha.add hb).comp continuous_fst).log (fun z ↦
      (add_pos (hpos z.1).1 (hpos z.1).2).ne')
  have hl (i : Fin n) : Continuous (fun z : Q × (Fin n → ℝ) ↦ max (c z.1-z.2 i) 0) := by
    fun_prop
  have hr (i : Fin n) : Continuous (fun z : Q × (Fin n → ℝ) ↦ max (z.2 i-c z.1) 0) := by
    fun_prop
  constructor
  · unfold normalLogLik normalTerm
    apply continuous_finsetSum Finset.univ
    intro i _
    have L := (hl i).div (ha.comp continuous_fst) (fun z ↦ (hpos z.1).1.ne')
    have R := (hr i).div (hb.comp continuous_fst) (fun z ↦ (hpos z.1).2.ne')
    exact ((continuous_const.sub hw).sub (((L.pow 2).add (R.pow 2)).div_const 2)).const_mul _
  · unfold normalDeriv normalScore
    apply continuous_finsetSum Finset.univ
    intro i _
    have L := (hl i).div ((ha.pow 2).comp continuous_fst)
      (fun z ↦ (sq_pos_of_pos (hpos z.1).1).ne')
    have R := (hr i).div ((hb.pow 2).comp continuous_fst)
      (fun z ↦ (sq_pos_of_pos (hpos z.1).2).ne')
    exact ((L.sub R).const_mul (w i : ℝ)).smul continuous_const

private theorem ae_normal_profile_scores {Q : Type*} [TopologicalSpace Q]
    [LocallyCompactSpace Q] [SecondCountableTopology Q]
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (A : Set AE4SSTD.Parameter) (hA : IsLocallyClosed A)
    (hparam : ∀ p ∈ A, 2 < p.1 ∧ 0 < p.2.2.1 ∧ 0 < p.2.2.2)
    (D : Set Q) (hD : IsLocallyClosed D) (c a b : Q → ℝ)
    (hc : ContinuousOn c D) (ha : ContinuousOn a D) (hb : ContinuousOn b D)
    (hpos : ∀ r ∈ D, 0 < a r ∧ 0 < b r) :
    ∀ᵐ x : Fin n → ℝ ∂volume,
      ∀ p ∈ A, IsMaxOn (fun t ↦ AE4SSTD.logLik w t x) A p →
        (∀ t ∈ D, normalLogLik w (c t) (a t) (b t) x ≤ AE4SSTD.logLik w p x) →
        ∀ r ∈ D, AE4SSTD.logLik w p x = normalLogLik w (c r) (a r) (b r) x →
          ∀ i, score p.1 p.2 (x i) = normalScore (c r) (a r) (b r) (x i) := by
  let _ : LocallyCompactSpace A := hA.locallyCompactSpace
  let _ : LocallyCompactSpace D := hD.locallyCompactSpace
  let L (p : A) := AE4SSTD.logLik w p.val
  let E (p : A) := sampleDeriv w p.val.1 p.val.2
  let G (r : D) := normalLogLik w (c r.val) (a r.val) (b r.val)
  let B (r : D) := normalDeriv w (c r.val) (a r.val) (b r.val)
  obtain ⟨hL,hE,he⟩ := student_sample_regularity w A hparam
  obtain ⟨hG,hB⟩ := normal_chart_continuity w
    (continuousOn_iff_continuous_restrict.mp hc) (continuousOn_iff_continuous_restrict.mp ha)
    (continuousOn_iff_continuous_restrict.mp hb) (fun r : D ↦ hpos r.val r.property)
  have H := AE7Envelope.ae_cross_derivative
    (S := (univ : Set (A × (Fin n → ℝ)))) (T := (univ : Set (D × (Fin n → ℝ))))
    isOpen_univ isOpen_univ hL.continuousOn hG.continuousOn hE.continuousOn hB.continuousOn
    (fun p x _ ↦ he p x)
    (fun r x _ ↦ (normal_regularity w (c r.val) (a r.val) (b r.val)).2.2 x) volume
  filter_upwards [H] with x hx p hp hm hbound r hr eq i
  have eq' := hx ⟨p,hp⟩ ⟨r,hr⟩ ⟨mem_univ _,fun t _ ↦ hm t.property⟩
    ⟨mem_univ _,fun t _ ↦ (hbound t.val t.property).trans_eq eq⟩ eq
  have evalE :
      E ⟨p,hp⟩ x (Pi.single i 1) = (w i : ℝ)*score p.1 p.2 (x i) := by
    simp only [E,sampleDeriv,sum_apply,smul_apply,proj_apply,smul_eq_mul]
    rw [Finset.sum_eq_single i]
    · simp
    · intro j _ hj
      simp [Pi.single_eq_of_ne hj]
    · simp
  have evalB :
      B ⟨r,hr⟩ x (Pi.single i 1) = (w i : ℝ)*normalScore (c r) (a r) (b r) (x i) := by
    simp only [B,normalDeriv,sum_apply,smul_apply,proj_apply,smul_eq_mul]
    rw [Finset.sum_eq_single i]
    · simp
    · intro j _ hj
      simp [Pi.single_eq_of_ne hj]
    · simp
  have h := congrArg (fun f : (Fin n → ℝ) →L[ℝ] ℝ ↦ f (Pi.single i 1)) eq'
  rw [evalE,evalB] at h
  exact mul_left_cancel₀ (by exact_mod_cast (hw i).ne') h


private theorem ae_normal_fraction_profiles {Q : Type*} [TopologicalSpace Q]
    [LocallyCompactSpace Q] [SecondCountableTopology Q]
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (A : Set AE4SSTD.Parameter) (hA : IsLocallyClosed A)
    (hparam : ∀ p ∈ A, 2 < p.1 ∧ 0 < p.2.2.1 ∧ 0 < p.2.2.2)
    (D : Set Q) (hD : IsLocallyClosed D) (c u a : Q → ℝ)
    (hc : ContinuousOn c D) (hu : ContinuousOn u D) (ha : ContinuousOn a D)
    (hU : ∀ r ∈ D, 0 < u r) (hA' : ∀ r ∈ D, a r ∈ Ioo 0 1) :
    ∀ᵐ x : Fin n → ℝ ∂volume,
      ∀ p ∈ A, IsMaxOn (fun t ↦ AE4SSTD.logLik w t x) A p →
        (∀ t ∈ D, SS3Normal.normalValue (expanded w x) (a t) (c t) (u t) ≤
          exp (AE4SSTD.logLik w p x)) →
        ∀ r ∈ D, exp (AE4SSTD.logLik w p x) =
          SS3Normal.normalValue (expanded w x) (a r) (c r) (u r) →
          ∀ i, score p.1 p.2 (x i) = normalScore (c r) (a r/u r) ((1-a r)/u r) (x i) := by
  have hU' (r : Q) (hr : r ∈ D) : u r ≠ 0 := (hU r hr).ne'
  have h := ae_normal_profile_scores w hw A hA hparam D hD c
    (fun r ↦ a r/u r) (fun r ↦ (1-a r)/u r) hc (ha.div hu hU')
    ((continuousOn_const.sub ha).div hu hU') (fun r hr ↦
      ⟨div_pos (hA' r hr).1 (hU r hr),div_pos (sub_pos.mpr (hA' r hr).2) (hU r hr)⟩)
  filter_upwards [h] with x hx p hp hm hB r hr he
  refine hx p hp hm (fun t ht ↦ ?_) r hr ?_
  · apply exp_le_exp.mp
    rw [← normal_value_eq w x _ _ _ (hU t ht)]
    exact hB t ht
  · apply exp_injective
    rw [← normal_value_eq w x _ _ _ (hU r hr)]
    exact he

private theorem normal_inverse_continuous (σ : ℝ) : Continuous (SS3Normal.normalInverseWidth σ) := by
  unfold SS3Normal.normalInverseWidth SS3Normal.normalVariance
  fun_prop

private theorem side_pos {a : ℝ} (ha : a ∈ Ioo (0 : ℝ) 1) (r : ℝ) :
    0 < TwoPieceStudent.side a r := by
  unfold TwoPieceStudent.side
  split
  · exact ha.1
  · exact sub_pos.mpr ha.2

private theorem collapse_term_deriv {a r : ℝ} (ha : a ∈ Ioo (0 : ℝ) 1) (hr : r ≠ 0) :
    HasDerivAt (fun t ↦ log ((t/TwoPieceStudent.side a t)^2)) (2/r) r := by
  let b := TwoPieceStudent.side a r
  have hb : 0 < b := side_pos ha r
  have H := (((hasDerivAt_id r).div_const b).pow 2).log
    (pow_ne_zero 2 (div_ne_zero hr hb.ne'))
  have h : ∀ᶠ t in 𝓝 r, TwoPieceStudent.side a t = b := by
    rcases hr.lt_or_gt with hn | hp
    · filter_upwards [Iio_mem_nhds hn] with t ht
      simp [TwoPieceStudent.side,b,hn,show t < 0 from ht]
    · filter_upwards [Ioi_mem_nhds hp] with t ht
      simp [TwoPieceStudent.side,b,hp.not_gt,(show 0 < t from ht).not_gt]
  have he : (fun t : ℝ ↦ log ((t/TwoPieceStudent.side a t)^2)) =ᶠ[𝓝 r]
      (fun t ↦ log ((t/b)^2)) := by
    filter_upwards [h] with t ht
    rw [ht]
  convert H.congr_of_eventuallyEq he using 1
  simp only [id_eq, Pi.pow_apply, Nat.cast_ofNat, pow_one, Nat.reduceSub]
  field_simp <;> ring

private def atomChart (j : Fin n) : Set (Fin n → ℝ) :=
  {x | ∀ i : Fin n, i ≠ j → x i ≠ x j}

private def atomLog (w : Fin n → ℕ) (q a : ℝ) (j : Fin n) (x : Fin n → ℝ) : ℝ :=
  (∑ i, (w i : ℝ))*TwoPieceStudent.logPeak q -
    (q+1)/2 * ∑ i ∈ Finset.univ.erase j, (w i : ℝ) *
      log (((x i-x j)/TwoPieceStudent.side a (x i-x j))^2)

private def atomDeriv (w : Fin n → ℕ) (q : ℝ) (j : Fin n) (x : Fin n → ℝ) :
    (Fin n → ℝ) →L[ℝ] ℝ :=
  ∑ i ∈ Finset.univ.erase j, ((w i : ℝ)*(-(q+1)/(x i-x j))) •
    ((proj i : (Fin n → ℝ) →L[ℝ] ℝ) - proj j)

private theorem atom_open (j : Fin n) : IsOpen (atomChart j) := by
  have he : atomChart j = ⋂ i : {i : Fin n // i ≠ j}, {x | x i.val ≠ x j} := by
    ext x
    simp [atomChart]
  rw [he]
  exact isOpen_iInter_of_finite fun _ ↦ isOpen_ne_fun (continuous_apply _) (continuous_apply _)

private theorem atom_deriv (w : Fin n → ℕ) (q a : ℝ) (ha : a ∈ Ioo (0 : ℝ) 1)
    (j : Fin n) (x : Fin n → ℝ) (hx : x ∈ atomChart j) :
    HasFDerivAt (atomLog w q a j) (atomDeriv w q j x) x := by
  unfold atomLog atomDeriv
  -- Distribute the constant shape coefficient before differentiating each term.
  have H (i : Fin n) (hi : i ∈ Finset.univ.erase j) :
      HasFDerivAt (fun x : Fin n → ℝ ↦ -((q+1)/2) * ((w i : ℝ) *
        log (((x i-x j)/TwoPieceStudent.side a (x i-x j))^2)))
        (((w i : ℝ)*(-(q+1)/(x i-x j))) •
          ((proj i : (Fin n → ℝ) →L[ℝ] ℝ) - proj j)) x := by
    let r : (Fin n → ℝ) →L[ℝ] ℝ := (proj i : (Fin n → ℝ) →L[ℝ] ℝ) - proj j
    have hr : x i-x j ≠ 0 := sub_ne_zero.mpr (hx i (Finset.mem_erase.mp hi).1)
    have hd := (((collapse_term_deriv ha hr).const_mul (w i : ℝ)).const_mul
      (-((q+1)/2))).comp_hasFDerivAt x (r.hasFDerivAt (x := x))
    convert hd using 1
    · rfl
    · ext v
      simp only [r, smul_apply, smul_eq_mul, sub_apply, proj_apply]
      ring
  have J := HasFDerivAt.fun_sum (u := Finset.univ.erase j) H
  convert J.const_add ((∑ i, (w i : ℝ))*TwoPieceStudent.logPeak q) using 1
  ext z
  rw [← Finset.mul_sum, neg_mul, sub_eq_add_neg]

private theorem atom_deriv_continuous (w : Fin n → ℕ) (q : ℝ) (j : Fin n) :
    ContinuousOn (atomDeriv w q j) (atomChart j) := by
  unfold atomDeriv
  apply continuousOn_finsetSum
  intro i hi
  have hc : Continuous (fun x : Fin n → ℝ ↦ x i-x j) := by fun_prop
  have h : ContinuousOn (fun x : Fin n → ℝ ↦ -(q+1)/(x i-x j)) (atomChart j) :=
    continuousOn_const.div hc.continuousOn
      (fun x hx ↦ sub_ne_zero.mpr (hx i (Finset.mem_erase.mp hi).1))
  exact (continuousOn_const.mul h).smul continuousOn_const

private theorem atom_value_eq (w : Fin n → ℕ) (x : Fin n → ℝ)
    (q a : ℝ) (j : Fin n) (hx : x ∈ atomChart j) :
    TwoPieceStudent.collapseLogHeight (expanded w x) (x j) q a 0 = atomLog w q a j x := by
  have hN := sum_expanded w x (fun _ ↦ (1 : ℝ))
  simp only [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, mul_one] at hN
  unfold TwoPieceStudent.collapseLogHeight atomLog
  rw [hN, sum_expanded w x (fun t ↦ if t = x j then
    log (1 + (0 / TwoPieceStudent.side a 0)^2)
    else log (((t-x j)/TwoPieceStudent.side a (t-x j))^2))]
  congr 2
  rw [← Finset.sum_erase_add _ _ (Finset.mem_univ j)]
  simp only [ite_true,eq_self,zero_div,zero_pow (by decide : 2 ≠ 0),add_zero,log_one,mul_zero]
  apply Finset.sum_congr rfl
  intro i hi
  rw [if_neg (hx i (Finset.mem_erase.mp hi).1)]

private theorem collapse_value_eq {N : ℕ} (y : Fin N → ℝ) (z q a : ℝ)
    (ha : a ∈ Ioo (0 : ℝ) 1) :
    SS3Collapse.freeMeanHeight y z q a =
      exp (TwoPieceStudent.collapseLogHeight y z q a 0) := by
  unfold SS3Collapse.freeMeanHeight TwoPieceStudent.collapseLogHeight
  rw [sub_eq_add_neg,exp_add]
  congr 1
  rw [← neg_mul, Finset.mul_sum, exp_sum]
  apply Finset.prod_congr rfl
  intro i _
  by_cases h : y i = z
  · simp [h]
  · simp only [if_neg h]
    let b := TwoPieceStudent.side a (y i-z)
    have hb : 0 < b := side_pos ha _
    have hd : y i-z ≠ 0 := sub_ne_zero.mpr h
    have he : 0 < b^2/(y i-z)^2 := div_pos (sq_pos_of_pos hb) (sq_pos_of_ne_zero hd)
    rw [Real.rpow_def_of_pos he]
    congr 1
    rw [show b^2/(y i-z)^2 = (((y i-z)/b)^2)⁻¹ by
      rw [← div_pow, ← inv_pow, inv_div]]
    rw [log_inv]
    ring

private theorem quadratic_one_pos_root {A B C x y : ℝ} (hA : 0 ≤ A) (hC : C < 0)
    (hx : 0 < x) (hy : 0 < y) (h1 : A*x^2+B*x+C = 0) (h2 : A*y^2+B*y+C = 0) :
    x = y := by
  have h : (x-y)*(A*x*y-C) = 0 := by linear_combination y*h1-x*h2
  have hp : 0 < A*x*y-C := sub_pos.mpr (hC.trans_le (by positivity))
  exact sub_eq_zero.mp ((mul_eq_zero.mp h).resolve_right hp.ne')

private theorem collapse_left_roots {q α c z a b x y : ℝ}
    (hq : 2 < q) (hα : 0 < α) (hP : α ≤ q+1) (ha : 0 < a)
    (hx : x < c) (hy : y < c) (hx' : x < z) (hy' : y < z)
    (h1 : score q (c,a,b) x = -α/(x-z))
    (h2 : score q (c,a,b) y = -α/(y-z)) : x = y := by
  have eqn (t : ℝ) (ht : t < c) (ht' : t < z)
      (he : score q (c,a,b) t = -α/(t-z)) :
      (q+1)*(c-t)*(z-t) = α*(a^2+(c-t)^2) := by
    rw [score_eq_left ht.le, show t-z = -(z-t) by ring, div_neg, neg_div, neg_neg] at he
    unfold spatialMagnitude at he
    exact (div_eq_div_iff (by positivity) (sub_pos.mpr ht').ne').mp he
  rcases le_or_gt c z with h | h
  · let D := z-c
    have he (t : ℝ) (ht : t < c) (ht' : t < z)
        (he : score q (c,a,b) t = -α/(t-z)) :
        (q+1-α)*(c-t)^2+(q+1)*D*(c-t)-α*a^2 = 0 := by
      dsimp [D]
      linear_combination eqn t ht ht' he
    have hC : -(α*a^2) < 0 := neg_neg_of_pos (mul_pos hα (sq_pos_of_pos ha))
    have hh := quadratic_one_pos_root (sub_nonneg.mpr hP) hC
      (sub_pos.mpr hx) (sub_pos.mpr hy)
      (by simpa only [neg_mul,sub_eq_add_neg] using he x hx hx' h1)
      (by simpa only [neg_mul,sub_eq_add_neg] using he y hy hy' h2)
    linarith
  · let D := c-z
    have he (t : ℝ) (ht : t < c) (ht' : t < z)
        (he : score q (c,a,b) t = -α/(t-z)) :
        (q+1-α)*(z-t)^2+(q+1-2*α)*D*(z-t)-α*(a^2+D^2) = 0 := by
      dsimp [D]
      linear_combination eqn t ht ht' he
    have hd : 0 < D := sub_pos.mpr h
    have hC : -(α*(a^2+D^2)) < 0 := neg_neg_of_pos (mul_pos hα (by positivity))
    have hh := quadratic_one_pos_root (sub_nonneg.mpr hP) hC
      (sub_pos.mpr hx') (sub_pos.mpr hy')
      (by simpa only [neg_mul,sub_eq_add_neg] using he x hx hx' h1)
      (by simpa only [neg_mul,sub_eq_add_neg] using he y hy hy' h2)
    linarith

private theorem collapse_four_levels {q α c z a b : ℝ}
    (hq : 2 < q) (hα : 0 < α) (hP : α ≤ q+1) (ha : 0 < a) (hb : 0 < b)
    {x : Fin n → ℝ} {j : Fin n} (hz : z = x j) (hn : 4 ≤ n) (hx : Function.Injective x)
    (h : ∀ i : Fin n, i ≠ j → score q (c,a,b) (x i) = -α/(x i-z)) : False := by
  classical
  let J := Finset.univ.erase j
  let F (i : J) := decide (x i.val < c)
  have hj (i : J) : i.val ≠ j := (Finset.mem_erase.mp i.property).1
  have hneq (i : J) : x i.val ≠ c := by
    intro hh
    have he := h i.val (hj i)
    rw [hh] at he
    have he' : c-z ≠ 0 := by
      rw [← hh,hz]
      exact sub_ne_zero.mpr (fun ee ↦ hj i (hx ee))
    simp only [score,sub_self,max_self,zero_div,sub_zero,mul_zero] at he
    exact (div_ne_zero (neg_ne_zero.mpr hα.ne') he') he.symm
  have left (i : J) (hi : x i.val < c) : x i.val < z := by
    by_contra! hh
    have he := (score_sign hq ha hb).1.mpr hi
    rw [h i.val (hj i)] at he
    exact (div_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr hα.le)
      (sub_nonneg.mpr hh)).not_gt he
  have right (i : J) (hi : c < x i.val) : z < x i.val := by
    by_contra! hh
    have he := (score_sign hq ha hb).2.mpr hi
    rw [h i.val (hj i)] at he
    exact (div_nonneg_of_nonpos (neg_nonpos.mpr hα.le)
      (sub_nonpos.mpr hh)).not_gt he
  have inj : Function.Injective F := by
    intro i k h'
    apply Subtype.ext
    apply hx
    by_cases hi : x i.val < c <;> by_cases hk : x k.val < c
    · exact collapse_left_roots hq hα hP ha hi hk (left i hi) (left k hk)
        (h i.val (hj i)) (h k.val (hj k))
    · simp [F,hi,hk] at h'
    · simp [F,hi,hk] at h'
    · have hi' := lt_of_le_of_ne (le_of_not_gt hi) (hneq i).symm
      have hk' := lt_of_le_of_ne (le_of_not_gt hk) (hneq k).symm
      have reflect (l : J) :
          score q (-c,b,a) (-x l.val) = -α/(-x l.val-(-z)) := by
        rw [reflect_score,h l.val (hj l),neg_sub_neg,
          show z-x l.val = -(x l.val-z) by ring,div_neg]
      have eq := collapse_left_roots hq hα hP hb (neg_lt_neg hi') (neg_lt_neg hk')
        (neg_lt_neg (right i hi')) (neg_lt_neg (right k hk')) (reflect i) (reflect k)
      exact neg_inj.mp eq
  have hc := Fintype.card_le_of_injective F inj
  rw [Fintype.card_coe, Finset.card_erase_of_mem (Finset.mem_univ j),
    Finset.card_univ,Fintype.card_fin,Fintype.card_bool] at hc
  omega

private theorem sameShape_collapse_left {q c z a b t : ℝ}
    (hq : 2 < q) (ha : 0 < a) (ht : t < c) (ht' : t < z)
    (he : score q (c,a,b) t = -(q+1)/(t-z)) : c < z := by
  rw [score_eq_left ht.le,show t-z = -(z-t) by ring,div_neg,neg_div,neg_neg] at he
  unfold spatialMagnitude at he
  have h := (div_eq_div_iff (by positivity) (sub_pos.mpr ht').ne').mp he
  have eq : (c-t)*(z-c) = a^2 := by
    apply mul_left_cancel₀ (show 0 < q+1 by linarith).ne'
    linear_combination h
  by_contra! hn
  have bad := mul_nonpos_of_nonneg_of_nonpos (sub_pos.mpr ht).le (sub_nonpos.mpr hn)
  nlinarith [sq_pos_of_pos ha]

private theorem collapse_three_levels {q c a b : ℝ}
    (hq : 2 < q) (ha : 0 < a) (hb : 0 < b)
    {x : Fin n → ℝ} (j : Fin n) (hn : 3 ≤ n) (hx : Function.Injective x)
    (h : ∀ i : Fin n, i ≠ j → score q (c,a,b) (x i) = -(q+1)/(x i-x j)) : False := by
  let α := q+1
  have hα : 0 < α := by dsimp [α]; linarith
  have hne (i : Fin n) (hi : i ≠ j) : x i ≠ c := by
    intro he
    have eq := h i hi
    rw [he] at eq
    simp only [score,sub_self,max_self,zero_div,mul_zero] at eq
    have hnz : c-x j ≠ 0 := sub_ne_zero.mpr (fun hj ↦ hi (hx (he.trans hj)))
    exact (div_ne_zero (neg_ne_zero.mpr hα.ne') hnz) eq.symm
  have left (i : Fin n) (hi : i ≠ j) (ht : x i < c) : x i < x j := by
    by_contra! hh
    have eq := (score_sign hq ha hb).1.mpr ht
    rw [h i hi] at eq
    exact (div_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr hα.le) (sub_nonneg.mpr hh)).not_gt eq
  have right (i : Fin n) (hi : i ≠ j) (ht : c < x i) : x j < x i := by
    by_contra! hh
    have eq := (score_sign hq ha hb).2.mpr ht
    rw [h i hi] at eq
    exact (div_nonneg_of_nonpos (neg_nonpos.mpr hα.le) (sub_nonpos.mpr hh)).not_gt eq
  have refl (i : Fin n) (hi : i ≠ j) :
      score q (-c,b,a) (-x i) = -(q+1)/(-x i-(-x j)) := by
    rw [reflect_score,h i hi,neg_sub_neg,show x j-x i = -(x i-x j) by ring,div_neg]
  have hcard : 1 < (Finset.univ.erase j).card := by
    rw [Finset.card_erase_of_mem (Finset.mem_univ j),Finset.card_univ,Fintype.card_fin]
    omega
  obtain ⟨i,hi,k,hk,hik⟩ := Finset.one_lt_card.mp hcard
  have hi' := (Finset.mem_erase.mp hi).1
  have hk' := (Finset.mem_erase.mp hk).1
  rcases (hne i hi').lt_or_gt with hl | hr <;> rcases (hne k hk').lt_or_gt with hl' | hr'
  · exact hik (hx (collapse_left_roots hq hα le_rfl ha hl hl'
      (left i hi' hl) (left k hk' hl') (h i hi') (h k hk')))
  · have h1 := sameShape_collapse_left hq ha hl (left i hi' hl) (h i hi')
    have h2 := sameShape_collapse_left hq hb (neg_lt_neg hr')
      (neg_lt_neg (right k hk' hr')) (refl k hk')
    linarith
  · have h1 := sameShape_collapse_left hq ha hl' (left k hk' hl') (h k hk')
    have h2 := sameShape_collapse_left hq hb (neg_lt_neg hr)
      (neg_lt_neg (right i hi' hr)) (refl i hi')
    linarith
  · exact hik (hx (neg_inj.mp (collapse_left_roots hq hα le_rfl hb
      (neg_lt_neg hr) (neg_lt_neg hr') (neg_lt_neg (right i hi' hr))
      (neg_lt_neg (right k hk' hr')) (refl i hi') (refl k hk'))))

private theorem ae_atom_tie_scores (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (A : Set AE4SSTD.Parameter) (hA : IsLocallyClosed A)
    (hparam : ∀ p ∈ A, 2 < p.1 ∧ 0 < p.2.2.1 ∧ 0 < p.2.2.2)
    (q a : ℝ) (ha : a ∈ Ioo 0 1) (j : Fin n) :
    ∀ᵐ x : Fin n → ℝ ∂volume, x ∈ atomChart j →
      ∀ p ∈ A, IsMaxOn (fun t ↦ AE4SSTD.logLik w t x) A p →
        AE4SSTD.logLik w p x = atomLog w q a j x →
          ∀ i : Fin n, i ≠ j → score p.1 p.2 (x i) = -(q+1)/(x i-x j) := by
  let _ : LocallyCompactSpace A := hA.locallyCompactSpace
  let D (p : A) := sampleDeriv w p.val.1 p.val.2
  let B := atomDeriv w q j
  obtain ⟨hL,hD,hd⟩ := student_sample_regularity w A hparam
  have hG : ContinuousOn (atomLog w q a j) (atomChart j) := fun x hx ↦
    (atom_deriv w q a ha j x hx).continuousAt.continuousWithinAt
  have hf : Continuous (Prod.snd : ℝ × (Fin n → ℝ) → Fin n → ℝ) := continuous_snd
  have hT : IsOpen ((univ : Set ℝ) ×ˢ atomChart j) := isOpen_univ.prod (atom_open j)
  have hT' : MapsTo (Prod.snd : ℝ × (Fin n → ℝ) → Fin n → ℝ)
      ((univ : Set ℝ) ×ˢ atomChart j) (atomChart j) := fun _ h ↦ h.2
  have H := AE7Envelope.ae_cross_derivative
    (S := (univ : Set (A × (Fin n → ℝ)))) (T := (univ : Set ℝ) ×ˢ atomChart j)
    isOpen_univ hT hL.continuousOn (hG.comp hf.continuousOn hT')
    hD.continuousOn ((atom_deriv_continuous w q j).comp hf.continuousOn hT')
    (fun p x _ ↦ hd p x) (fun _ x hx ↦ atom_deriv w q a ha j x hx.2) volume
  filter_upwards [H] with x hx hxW p hp hm eq i hi
  have eq' := hx ⟨p,hp⟩ (0:ℝ) ⟨mem_univ _,fun t _ ↦ hm t.property⟩
    ⟨⟨mem_univ _,hxW⟩,fun _ _ ↦ le_rfl⟩ eq
  have evalD : D ⟨p,hp⟩ x (Pi.single i 1) = (w i : ℝ)*score p.1 p.2 (x i) := by
    simp only [D,sampleDeriv,sum_apply,smul_apply,proj_apply,smul_eq_mul]
    rw [Finset.sum_eq_single i]
    · simp
    · intro t _ ht
      simp [Pi.single_eq_of_ne ht]
    · simp
  have evalB : B x (Pi.single i 1) = (w i : ℝ)*(-(q+1)/(x i-x j)) := by
    simp only [B,atomDeriv,sum_apply,smul_apply,sub_apply,proj_apply,smul_eq_mul,
      Pi.single_eq_of_ne (Ne.symm hi),sub_zero]
    rw [Finset.sum_eq_single i]
    · simp
    · intro t _ ht
      simp [Pi.single_eq_of_ne ht]
    · simp [hi]
  have h := congrArg (fun f : (Fin n → ℝ) →L[ℝ] ℝ ↦ f (Pi.single i 1)) eq'
  rw [evalD,evalB] at h
  exact mul_left_cancel₀ (by exact_mod_cast (hw i).ne') h

private def relativeLevels (j : Fin n) : (Fin n → ℝ) →L[ℝ] (Fin n → ℝ) :=
  ContinuousLinearMap.pi
    (fun i ↦ (proj i : (Fin n → ℝ) →L[ℝ] ℝ) - proj j)

private def broadLog (w : Fin n → ℕ) (q d : ℝ) (j : Fin n) (x : Fin n → ℝ) : ℝ :=
  AE4SSTD.logLik w (q,0,d,d) (relativeLevels j x)+(∑ i, (w i : ℝ))*log 2

private theorem broad_log_repr (w : Fin n → ℕ) (q u : ℝ) (hu : 0 < u)
    (x : Fin n → ℝ) (j : Fin n) :
    SS3HeldShapeSd.broadValue (expanded w x) q (x j) u = exp (broadLog w q (1/u) j x) := by
  have hN := sum_expanded w x (fun _ ↦ (1 : ℝ))
  simp only [Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,mul_one] at hN
  unfold SS3HeldShapeSd.broadValue broadLog AE4SSTD.logLik AE1SSTD.fixedShapeLogLik
  dsimp only
  congr 1
  rw [sum_expanded w x (fun t ↦ log (1+((t-x j)*u)^2)),hN]
  simp only [relativeLevels, pi_apply, sub_apply, proj_apply, zero_sub, sub_zero]
  have he (t : ℝ) : log (1+(max (-t) 0/(1/u))^2) + log (1+(max t 0/(1/u))^2) =
      log (1+(t*u)^2) := by
    by_cases h : t < 0
    · simp [max_eq_left (neg_nonneg.mpr h.le), max_eq_right h.le, div_div_eq_mul_div,
        neg_mul]
    · have hp := le_of_not_gt h
      simp [max_eq_right (neg_nonpos.mpr hp), max_eq_left hp, div_div_eq_mul_div]
  simp_rw [he]
  rw [show 1/u+1/u=2/u by ring, log_div (by norm_num : (2:ℝ) ≠ 0) hu.ne']
  simp only [Finset.mul_sum, Finset.sum_mul, ← Finset.sum_sub_distrib, ← Finset.sum_add_distrib]
  apply Finset.sum_congr rfl
  intro i _
  ring

private theorem broad_reflect {N : ℕ} (y : Fin N → ℝ) (q c u : ℝ) :
    SS3HeldShapeSd.broadValue (fun i ↦ -y i) q (-c) u =
      SS3HeldShapeSd.broadValue y q c u := by
  unfold SS3HeldShapeSd.broadValue
  have h (i : Fin N) : (-y i - -c)*u = -((y i-c)*u) := by ring
  simp_rw [h,neg_sq]

private theorem shift_score (q d : ℝ) (x : Fin n → ℝ) (i j : Fin n) :
    score q (0,d,d) (relativeLevels j x i) = score q (x j,d,d) (x i) := by
  simp [relativeLevels,score,neg_sub]

private theorem ae_half_profile_scores (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (A : Set AE4SSTD.Parameter) (hA : IsLocallyClosed A)
    (hparam : ∀ p ∈ A, 2 < p.1 ∧ 0 < p.2.2.1 ∧ 0 < p.2.2.2)
    (D : Set ℝ) (hD : IsLocallyClosed D) (q : ℝ) (hq : 2 < q)
    (hpos : ∀ d ∈ D, 0 < d) (j : Fin n) :
    ∀ᵐ x : Fin n → ℝ ∂volume,
      ∀ p ∈ A, IsMaxOn (fun t ↦ AE4SSTD.logLik w t x) A p →
        (∀ d ∈ D, broadLog w q d j x ≤ AE4SSTD.logLik w p x) →
        ∀ d ∈ D, AE4SSTD.logLik w p x = broadLog w q d j x →
          ∀ i : Fin n, i ≠ j → score p.1 p.2 (x i) = score q (x j,d,d) (x i) := by
  let A₂ := AE4SSTD.domain univ univ univ
  let _ : LocallyCompactSpace A := hA.locallyCompactSpace
  let _ : LocallyCompactSpace D := hD.locallyCompactSpace
  let lift (d : D) : A₂ := ⟨(q,0,d.val,d.val),
    ⟨hq,hpos _ d.property,hpos _ d.property,mem_univ _,mem_univ _,mem_univ _⟩⟩
  let T := relativeLevels j
  let L (p : A) := AE4SSTD.logLik w p.val
  let E (p : A) := sampleDeriv w p.val.1 p.val.2
  let G (d : D) := broadLog w q d.val j
  let B (d : D) (x : Fin n → ℝ) := (sampleDeriv w q (0,d.val,d.val) (T x)).comp T
  have hLift : Continuous lift := Continuous.subtype_mk (by
    change Continuous (fun d : D ↦ (q,0,d.val,d.val))
    fun_prop) _
  have hMap : Continuous (fun z : D × (Fin n → ℝ) ↦ (lift z.1,T z.2)) :=
    (hLift.comp continuous_fst).prodMk (T.continuous.comp continuous_snd)
  obtain ⟨hL,hE,he⟩ := student_sample_regularity w A hparam
  obtain ⟨hG,hB,hb⟩ := student_sample_regularity w A₂
    (fun _ hp ↦ ⟨hp.1,hp.2.1,hp.2.2.1⟩)
  have hG' : Continuous (fun z : D × (Fin n → ℝ) ↦ G z.1 z.2) :=
    (hG.comp hMap).add continuous_const
  have hB' : Continuous (fun z : D × (Fin n → ℝ) ↦ B z.1 z.2) :=
    (hB.comp hMap).clm_comp continuous_const
  have hb' (d : D) (x : Fin n → ℝ) : HasFDerivAt (G d) (B d x) x := by
    exact ((hb (lift d) (T x)).comp x T.hasFDerivAt).add_const _
  have H := AE7Envelope.ae_cross_derivative
    (S := (univ : Set (A × (Fin n → ℝ)))) (T := (univ : Set (D × (Fin n → ℝ))))
    isOpen_univ isOpen_univ hL.continuousOn hG'.continuousOn hE.continuousOn hB'.continuousOn
    (fun p x _ ↦ he p x) (fun d x _ ↦ hb' d x) volume
  filter_upwards [H] with x hx p hp hm hbound d hd eq i hi
  have eq' := hx ⟨p,hp⟩ ⟨d,hd⟩ ⟨mem_univ _,fun t _ ↦ hm t.property⟩
    ⟨mem_univ _,fun t _ ↦ (hbound t.val t.property).trans_eq eq⟩ eq
  have hT : T (Pi.single i (1:ℝ)) = Pi.single i 1 := by
    ext k
    simp [T,relativeLevels,Pi.single_eq_of_ne (Ne.symm hi)]
  have eval (q : ℝ) (p : ℝ × ℝ × ℝ) (y : Fin n → ℝ) :
      sampleDeriv w q p y (Pi.single i 1) = (w i : ℝ)*score q p (y i) := by
    simp only [sampleDeriv,sum_apply,smul_apply,proj_apply,smul_eq_mul]
    rw [Finset.sum_eq_single i]
    · simp
    · intro t _ ht
      simp [Pi.single_eq_of_ne ht]
    · simp
  have h := congrArg (fun f : (Fin n → ℝ) →L[ℝ] ℝ ↦ f (Pi.single i 1)) eq'
  change sampleDeriv w p.1 p.2 x (Pi.single i 1) =
    sampleDeriv w q (0,d,d) (T x) (T (Pi.single i 1)) at h
  rw [hT,eval,eval,shift_score] at h
  exact mul_left_cancel₀ (by exact_mod_cast (hw i).ne') h

private theorem fixedShape_exterior {A B d r s : ℝ}
    (hA : 0 < A) (hB : 0 < B) (hd : 0 < d) (hr : 0 < r) (hs : 0 < s)
    (er : r/(A+r^2) = (r+d)/(B+(r+d)^2))
    (es : s/(A+s^2) = (s+d)/(B+(s+d)^2)) : r = s := by
  have quad (z : ℝ) (eq : z/(A+z^2) = (z+d)/(B+(z+d)^2)) :
      d*z^2+(d^2+B-A)*z-d*A = 0 := by
    have h := (div_eq_div_iff (by positivity) (by positivity)).mp eq
    linear_combination h
  have h : (r-s)*(d*r*s+d*A) = 0 := by
    linear_combination s*quad r er-r*quad s es
  exact sub_eq_zero.mp ((mul_eq_zero.mp h).resolve_right (by positivity))

private theorem right_half_shape_separation (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    {q c a b d : ℝ} (hq : 2 < q) (ha : 0 < a) (hb : 0 < b) (hd : 0 < d)
    (hn : 3 ≤ n) {x : Fin n → ℝ} (hx : Function.Injective x) (j : Fin n)
    (hside : ∀ i, x j ≤ x i)
    (he : ∀ i : Fin n, i ≠ j → score q (c,a,b) (x i) = score q (x j,d,d) (x i)) :
    AE4SSTD.logLik w (q,c,a,b) x < broadLog w q d j x := by
  have hnon (i : Fin n) (hi : i ≠ j) : x j < x i :=
    lt_of_le_of_ne (hside i) (fun h ↦ hi (hx h.symm))
  have hside' (i : Fin n) (hi : i ≠ j) : c < x i :=
    (score_sign hq ha hb).2.mp ((he i hi).symm ▸
      (score_sign hq hd hd).2.mpr (hnon i hi))
  have hcard : 1 < (Finset.univ.erase j).card := by
    rw [Finset.card_erase_of_mem (Finset.mem_univ j),Finset.card_univ,Fintype.card_fin]
    omega
  obtain ⟨i,hi,k,hk,hik⟩ := Finset.one_lt_card.mp hcard
  have hi' := (Finset.mem_erase.mp hi).1
  have hk' := (Finset.mem_erase.mp hk).1
  have hq' : q+1 ≠ 0 := by linarith
  have ratios (i : Fin n) (hi : i ≠ j) :
      (x i-c)/(b^2+(x i-c)^2) = (x i-x j)/(d^2+(x i-x j)^2) := by
    have h := he i hi
    rw [score_eq_right (hside' i hi).le, score_eq_right (hnon i hi).le] at h
    unfold spatialMagnitude at h
    simpa only [mul_div_assoc] using
      mul_left_cancel₀ hq' (by simpa only [← mul_div_assoc] using neg_inj.mp h)
  have hc : c = x j := by
    rcases lt_trichotomy c (x j) with h | h | h
    · exfalso
      have eq (t : Fin n) (ht : t ≠ j) :
          (x t-x j)/(d^2+(x t-x j)^2) =
            (x t-x j+(x j-c))/(b^2+(x t-x j+(x j-c))^2) := by
        rw [show x t-x j+(x j-c) = x t-c by ring]
        exact (ratios t ht).symm
      have hr := fixedShape_exterior (sq_pos_of_pos hd) (sq_pos_of_pos hb) (sub_pos.mpr h)
        (sub_pos.mpr (hnon i hi')) (sub_pos.mpr (hnon k hk')) (eq i hi') (eq k hk')
      exact hik (hx (by linarith))
    · exact h
    · exfalso
      have eq (t : Fin n) (ht : t ≠ j) :
          (x t-c)/(b^2+(x t-c)^2) =
            (x t-c+(c-x j))/(d^2+(x t-c+(c-x j))^2) := by
        rw [show x t-c+(c-x j) = x t-x j by ring]
        exact ratios t ht
      have hr := fixedShape_exterior (sq_pos_of_pos hb) (sq_pos_of_pos hd) (sub_pos.mpr h)
        (sub_pos.mpr (hside' i hi')) (sub_pos.mpr (hside' k hk')) (eq i hi') (eq k hk')
      exact hik (hx (by linarith))
  have hb' : b = d := by
    have h := ratios i hi'
    rw [hc] at h
    have h' := (div_eq_div_iff (by positivity) (by positivity)).mp h
    have hsq : b^2 = d^2 := by
      apply mul_left_cancel₀ (sub_pos.mpr (hnon i hi')).ne'
      linear_combination -h'
    exact (sq_eq_sq_iff_eq_or_eq_neg.mp hsq).resolve_right (by linarith)
  subst d
  have hlog : log b < log (a+b) := log_lt_log hb (by linarith)
  unfold broadLog AE4SSTD.logLik AE1SSTD.fixedShapeLogLik
  dsimp only
  simp only [relativeLevels,pi_apply,sub_apply,proj_apply,zero_sub,sub_zero,hc]
  have hL (i : Fin n) : max (x j-x i) 0 = 0 :=
    max_eq_right (sub_nonpos.mpr (hside i))
  have hL' (i : Fin n) : max (-(x i-x j)) 0 = 0 :=
    max_eq_right (neg_nonpos.mpr (sub_nonneg.mpr (hside i)))
  have hR (i : Fin n) : max (x i-x j) 0 = x i-x j :=
    max_eq_left (sub_nonneg.mpr (hside i))
  simp_rw [hL,hL',hR]
  simp only [zero_div,zero_pow (by decide : 2 ≠ 0),add_zero,log_one,zero_add]
  rw [show b+b=2*b by ring,log_mul (by norm_num : (2:ℝ) ≠ 0) hb.ne']
  rw [add_assoc]
  simp only [Finset.sum_mul,← Finset.sum_add_distrib]
  let _ : Nonempty (Fin n) := ⟨⟨0,by omega⟩⟩
  apply Finset.sum_lt_sum_of_nonempty Finset.univ_nonempty
  intro t _
  have ht : (0 : ℝ) < w t := by exact_mod_cast hw t
  linarith only [mul_lt_mul_of_pos_left hlog ht]

private theorem domain_locallyClosed (M V K : Set ℝ)
    (hM : IsClosed M) (hV : IsClosed V) (hK : IsClosed K) :
    IsLocallyClosed (AE4SSTD.domain M V K) := by
  let O : Set AE4SSTD.Parameter := Ioi 2 ×ˢ (univ ×ˢ Ioi 0 ×ˢ Ioi 0)
  have hO : IsOpen O := isOpen_Ioi.prod (isOpen_univ.prod (isOpen_Ioi.prod isOpen_Ioi))
  have hν (p : O) : 2 < p.val.1 := p.property.1
  have ha (p : O) : 0 < p.val.2.2.1 := p.property.2.2.1
  have hb (p : O) : 0 < p.val.2.2.2 := p.property.2.2.2
  have hνc : Continuous (fun p : O ↦ p.val.1) := by fun_prop
  have hγ {f : O → ℝ} (hc : Continuous f) (hp : ∀ p, 0 < f p) :
      Continuous (fun p ↦ Gamma (f p)) := by
    rw [continuous_iff_continuousAt]
    intro p
    exact (differentiableAt_Gamma (fun m ↦ by
      have hm : 0 ≤ (m : ℝ) := Nat.cast_nonneg m
      linarith [hp p])).continuousAt.comp hc.continuousAt
  have hh : Continuous (fun p : O ↦ TwoPieceStudent.halfMoment p.val.1) := by
    unfold TwoPieceStudent.halfMoment
    have h₁ := hγ ((hνc.sub continuous_const).div_const 2)
      (fun p ↦ show 0 < (p.val.1 - 1) / 2 by linarith [hν p])
    have h₂ := hγ (hνc.div_const 2)
      (fun p ↦ show 0 < p.val.1 / 2 by linarith [hν p])
    exact h₁.div (h₂.const_mul _) (fun p ↦
      (mul_pos (sqrt_pos.mpr pi_pos) (Gamma_pos_of_pos (by linarith [hν p]))).ne')
  have hm : Continuous (fun p : O ↦ AE1SSTD.mean p.val.1 p.val.2) := by
    unfold AE1SSTD.mean
    fun_prop
  have hv : Continuous (fun p : O ↦ AE1SSTD.variance p.val.1 p.val.2) := by
    unfold AE1SSTD.variance
    apply Continuous.sub _ (by fun_prop)
    exact Continuous.div (by fun_prop) (by fun_prop) (fun p ↦
      (mul_pos (by norm_num) (sub_pos.mpr (hν p))).ne')
  have hk : Continuous (fun p : O ↦ AE1SSTD.skewRatio p.val.2) := by
    unfold AE1SSTD.skewRatio
    exact Continuous.div (by fun_prop) (by fun_prop) (fun p ↦ (ha p).ne')
  let C : Set O := {p | AE1SSTD.mean p.val.1 p.val.2 ∈ M ∧
    AE1SSTD.variance p.val.1 p.val.2 ∈ V ∧ AE1SSTD.skewRatio p.val.2 ∈ K}
  have hC : IsClosed C := (hM.preimage hm).inter ((hV.preimage hv).inter (hK.preimage hk))
  obtain ⟨F, hF, hEq⟩ := isClosed_induced_iff.mp hC
  have hD : AE4SSTD.domain M V K = O ∩ F := by
    ext p
    constructor
    · intro h
      have ho : p ∈ O := ⟨h.1, mem_univ _, h.2.1, h.2.2.1⟩
      have hc : (⟨p, ho⟩ : O) ∈ C := h.2.2.2
      rw [← hEq] at hc
      exact ⟨ho, hc⟩
    · rintro ⟨ho, hf⟩
      have hc : (⟨p, ho⟩ : O) ∈ Subtype.val ⁻¹' F := hf
      rw [hEq] at hc
      exact ⟨ho.1, ho.2.2.1, ho.2.2.2, hc⟩
  exact hD ▸ hO.isLocallyClosed.inter hF.isLocallyClosed


private theorem broadLog_reflect (w : Fin n → ℕ) (q d : ℝ) (j : Fin n) (x : Fin n → ℝ) :
    broadLog w q d j (fun i ↦ -x i) = broadLog w q d j x := by
  have he : (fun i : Fin n ↦ -x i) = -x := rfl
  unfold broadLog
  rw [he,map_neg]
  have h := reflect_logLik w (relativeLevels j x) q 0 d d
  rw [neg_zero] at h
  exact congrArg (· + (∑ i, (w i : ℝ))*log 2) h

private theorem left_half_shape_separation (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    {q c a b d : ℝ} (hq : 2 < q) (ha : 0 < a) (hb : 0 < b) (hd : 0 < d)
    (hn : 3 ≤ n) {x : Fin n → ℝ} (hx : Function.Injective x) (j : Fin n)
    (hside : ∀ i, x i ≤ x j)
    (he : ∀ i : Fin n, i ≠ j → score q (c,a,b) (x i) = score q (x j,d,d) (x i)) :
    AE4SSTD.logLik w (q,c,a,b) x < broadLog w q d j x := by
  have h := right_half_shape_separation w hw hq hb ha hd hn (x := fun i ↦ -x i)
    (fun _ _ h ↦ hx (neg_inj.mp h)) j (fun i ↦ neg_le_neg (hside i)) (by
      intro i hi
      change score q (-c,b,a) (-x i) = score q (-x j,d,d) (-x i)
      rw [reflect_score,reflect_score,he i hi])
  rw [reflect_logLik,broadLog_reflect] at h
  exact h

private theorem low_expanded_level (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (hn : 0 < n) (x : Fin n → ℝ) :
    ∃ j : Fin n, SS3HeldShapeSd.low (expanded w x) (expanded_card_pos hw hn) = x j ∧
      ∀ i, x j ≤ x i := by
  let y := expanded w x
  have hy := expanded_card_pos hw hn
  have hs : (Finset.univ.image y).Nonempty := ⟨y ⟨0,hy⟩,Finset.mem_image_of_mem _ (by simp)⟩
  obtain ⟨j,_,hj⟩ := Finset.mem_image.mp (Finset.min'_mem _ hs)
  let i : Fin n := ((Fintype.equivFin _).symm j).1
  refine ⟨i,hj.symm,?_⟩
  intro k
  obtain ⟨t,ht⟩ := (AE6Counts.exists_expanded_iff hw x (· = x k)).mpr ⟨k,rfl⟩
  have hle := Finset.min'_le (Finset.univ.image y) (y t) (Finset.mem_image_of_mem y (Finset.mem_univ t))
  change x i = (Finset.univ.image y).min' hs at hj
  rw [hj,← ht]
  exact hle

private def halfAtExtreme (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    (q u : ℝ) (left : Bool) (x : Fin n → ℝ) : ℝ :=
  let y := if left then fun i ↦ -expanded w x i else expanded w x
  SS3HeldShapeSd.broadValue y q (SS3HeldShapeSd.low y (expanded_card_pos hw hn)) u

private theorem half_at_level (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    (q u : ℝ) (hu : 0 < u) (left : Bool) (x : Fin n → ℝ) :
    ∃ j : Fin n, (if left then ∀ i, x i ≤ x j else ∀ i, x j ≤ x i) ∧
      halfAtExtreme w hw hn q u left x = exp (broadLog w q (1/u) j x) := by
  cases left
  · obtain ⟨j,hj,hs⟩ := low_expanded_level w hw hn x
    refine ⟨j,hs,?_⟩
    unfold halfAtExtreme
    simp only [Bool.false_eq_true,↓reduceIte,hj]
    exact broad_log_repr w q u hu x j
  · let z : Fin n → ℝ := fun i ↦ -x i
    obtain ⟨j,hj,hs⟩ := low_expanded_level w hw hn z
    refine ⟨j,fun i ↦ neg_le_neg_iff.mp (hs i),?_⟩
    change SS3HeldShapeSd.broadValue (expanded w z) q
      (SS3HeldShapeSd.low (expanded w z) (expanded_card_pos hw hn)) u = _
    rw [hj, broad_log_repr w q u hu z j]
    rw [show broadLog w q (1/u) j z = broadLog w q (1/u) j x from broadLog_reflect w q _ j x]

private theorem ae_half_extreme_strict (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (hn : 3 ≤ n) (q : ℝ) (hq : 2 < q)
    (A : Set AE4SSTD.Parameter) (hA : IsLocallyClosed A)
    (hparam : ∀ p ∈ A, p.1 = q ∧ 0 < p.2.2.1 ∧ 0 < p.2.2.2)
    (D : Set ℝ) (hD : IsLocallyClosed D) (hpos : ∀ d ∈ D, 0 < d) :
    ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ∀ p ∈ A, IsMaxOn (fun t ↦ AE4SSTD.logLik w t x) A p →
        (∀ d ∈ D, ∀ left, halfAtExtreme w hw (by omega) q (1/d) left x ≤
          exp (AE4SSTD.logLik w p x)) →
        ∀ d ∈ D, ∀ left, halfAtExtreme w hw (by omega) q (1/d) left x <
          exp (AE4SSTD.logLik w p x) := by
  have hP (p : AE4SSTD.Parameter) (hp : p ∈ A) :
      2 < p.1 ∧ 0 < p.2.2.1 ∧ 0 < p.2.2.2 :=
    ⟨(hparam p hp).1.symm ▸ hq,(hparam p hp).2⟩
  have H := ae_all_iff.mpr (fun j : Fin n ↦ ae_half_profile_scores w hw A hA hP D hD q hq hpos j)
  filter_upwards [H] with x hx hinj p hp hm hbound d hd left
  apply lt_of_le_of_ne (hbound d hd left)
  intro he
  obtain ⟨j,hside,hheight⟩ := half_at_level w hw (show 0 < n by omega) q (1/d)
    (one_div_pos.mpr (hpos d hd)) left x
  rw [one_div_one_div] at hheight
  have hbound' (u : ℝ) (hu : u ∈ D) : broadLog w q u j x ≤ AE4SSTD.logLik w p x := by
    obtain ⟨k,hs,hK⟩ := half_at_level w hw (show 0 < n by omega) q (1/u)
      (one_div_pos.mpr (hpos u hu)) left x
    have hkj : k = j := by
      cases left
      · exact hinj (le_antisymm (hs j) (hside k))
      · exact hinj (le_antisymm (hside k) (hs j))
    subst k
    rw [one_div_one_div] at hK
    exact exp_le_exp.mp (hK ▸ hbound u hu left)
  have hLog := exp_injective (he.symm.trans hheight)
  have hS := hx j p hp hm hbound' d hd hLog
  obtain ⟨Q,c,a,b⟩ := p
  obtain ⟨hQ,ha,hb⟩ := hparam (Q,c,a,b) hp
  change Q = q at hQ
  subst Q
  have hlt : AE4SSTD.logLik w (q,c,a,b) x < broadLog w q d j x := by
    cases left
    · exact right_half_shape_separation w hw hq ha hb (hpos d hd) hn hinj j hside hS
    · exact left_half_shape_separation w hw hq ha hb (hpos d hd) hn hinj j hside hS
  exact hlt.ne hLog

private def shapeSection (q : ℝ) (M V K : Set ℝ) : Set AE4SSTD.Parameter :=
  {p | p.1 = q ∧ p.2 ∈ AE1SSTD.heldNuDomain q M V K}

private theorem shapeSection_locallyClosed {q : ℝ} (hq : 2 < q) (M V K : Set ℝ)
    (hM : IsClosed M) (hV : IsClosed V) (hK : IsClosed K) :
    IsLocallyClosed (shapeSection q M V K) := by
  have h : shapeSection q M V K = (Prod.fst ⁻¹' {q}) ∩ AE4SSTD.domain M V K := by
    ext p
    constructor
    · rintro ⟨he,h⟩
      refine ⟨he, ?_⟩
      rcases p with ⟨r,c,a,b⟩
      change r = q at he
      subst r
      exact ⟨hq,h⟩
    · rintro ⟨he,h⟩
      rcases p with ⟨r,c,a,b⟩
      change r = q at he
      subst r
      exact ⟨rfl,h.2⟩
  rw [h]
  exact (isClosed_singleton.preimage continuous_fst).isLocallyClosed.inter
    (domain_locallyClosed M V K hM hV hK)

private theorem allFree_normal_strict (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 4 ≤ n) :
    ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      let y := expanded w x
      let L := SS3AllFree.objective y
      ∀ p ∈ SS3AllFree.domain, IsMaxOn L SS3AllFree.domain p →
        ∀ c s, 0 < s → ∀ a ∈ Ioo (0 : ℝ) 1,
          SS3Normal.normalValue y a c (1/s) < L p := by
  let D := AE4SSTD.domain univ univ univ
  let ND : Set (ℝ × ℝ × ℝ) := univ ×ˢ (Ioi 0 ×ˢ Ioo 0 1)
  let u (t : ℝ × ℝ × ℝ) := 1/t.2.1
  have hN := ae_normal_fraction_profiles w hw D
    (domain_locallyClosed univ univ univ isClosed_univ isClosed_univ isClosed_univ)
    (fun _ hp ↦ ⟨hp.1,hp.2.1,hp.2.2.1⟩) ND
    (isOpen_univ.prod (isOpen_Ioi.prod isOpen_Ioo)).isLocallyClosed
    Prod.fst u (fun t ↦ t.2.2) continuous_fst.continuousOn
    (continuousOn_const.div (continuous_fst.comp continuous_snd).continuousOn
      (fun t ht ↦ (show 0 < t.2.1 from ht.2.1).ne'))
    (continuous_snd.comp continuous_snd).continuousOn
    (fun _ ht ↦ one_div_pos.mpr ht.2.1) (fun _ ht ↦ ht.2.2)
  filter_upwards [hN] with x hx hinj
  dsimp only
  let y := expanded w x
  intro p hp hm c s hs a ha
  obtain ⟨_,r,hr,_,hface⟩ := (SS3AllFree.envelope_criterion y
    (expanded_card_pos hw (show 0 < n by omega))).mp ⟨p,hp,hm⟩
  have hb (t : ℝ × ℝ × ℝ) (ht : t ∈ ND) :
      SS3Normal.normalValue y t.2.2 t.1 (u t) ≤ SS3AllFree.objective y p :=
    (hface _ (Or.inr (Or.inl ⟨t.1,t.2.1,ht.2.1,t.2.2,ht.2.2,rfl⟩))).trans (hm hr)
  have hm' : IsMaxOn (fun t ↦ AE4SSTD.logLik w t x) D (allFreeChart p) := by
    intro t ht
    obtain ⟨r,hr,rfl⟩ := allFree_surj ht
    apply exp_le_exp.mp
    rw [← allFree_value w x hr, ← allFree_value w x hp]
    exact hm hr
  have ht : (c,s,a) ∈ ND := ⟨mem_univ _,hs,ha⟩
  apply lt_of_le_of_ne (hb (c,s,a) ht)
  intro he
  have h := hx _ (allFree_mem hp) hm'
    (fun t ht ↦ (hb t ht).trans_eq (allFree_value w x hp)) (c,s,a) ht
    ((allFree_value w x hp).symm.trans he.symm)
  have hp' := allFree_mem hp
  exact normal_four_levels hp'.1 hp'.2.1 hp'.2.2.1 (div_pos ha.1 (one_div_pos.mpr hs))
    (div_pos (sub_pos.mpr ha.2) (one_div_pos.mpr hs)) hinj hn h

/-- The all-free boundary criterion and the two small-support branches,
with almost-everywhere uniqueness at four or more levels and at three
equally replicated levels. -/
theorem allFree {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts)) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let hw := AE11Occupied.counts_pos counts
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let hy := expanded_card_pos hw hn
      let L := SS3AllFree.objective y
      (∃ p ∈ SS3AllFree.domain, IsMaxOn L SS3AllFree.domain p) ↔
        BddAbove (L '' SS3AllFree.domain) ∧ ∃ p ∈ SS3AllFree.domain,
          fderiv ℝ L p = 0 ∧ ∀ B, SS3AllFree.boundaryValue y hy B → B ≤ L p) ∧
    (∀ (x : Fin n → ℝ) (l r : ℝ), (∀ i, x i = l ∨ x i = r) →
      ¬ ∃ p ∈ SS3AllFree.domain,
        IsMaxOn (SS3AllFree.objective (expanded w x)) SS3AllFree.domain p) ∧
    (4 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      let y := expanded w x
      let hy := expanded_card_pos hw hn
      let L := SS3AllFree.objective y
      (∃! p, p ∈ SS3AllFree.domain ∧ IsMaxOn L SS3AllFree.domain p) ↔
        BddAbove (L '' SS3AllFree.domain) ∧ ∃ p ∈ SS3AllFree.domain,
          fderiv ℝ L p = 0 ∧ ∀ B, SS3AllFree.boundaryValue y hy B → B ≤ L p) ∧
    (n = 3 → (∃ c > 0, ∀ i, w i = c) →
      ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      let y := expanded w x
      let hy := expanded_card_pos hw hn
      let L := SS3AllFree.objective y
      (∃! p, p ∈ SS3AllFree.domain ∧ IsMaxOn L SS3AllFree.domain p) ↔
        BddAbove (L '' SS3AllFree.domain) ∧ ∃ p ∈ SS3AllFree.domain,
          fderiv ℝ L p = 0 ∧ ∀ B, SS3AllFree.boundaryValue y hy B → B ≤ L p) ∧
    (∀ (N : ℕ), 0 < N → ∀ᵐ x : Fin N → ℝ ∂volume,
      (∃! p, p ∈ SS3AllFree.domain ∧ IsMaxOn (SS3AllFree.objective x) SS3AllFree.domain p) ↔
        ∃ p ∈ SS3AllFree.domain, IsMaxOn (SS3AllFree.objective x) SS3AllFree.domain p) ∧
    (4 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      let y := expanded w x
      let L := SS3AllFree.objective y
      ∀ p ∈ SS3AllFree.domain, IsMaxOn L SS3AllFree.domain p →
        ∀ c s, 0 < s → ∀ a ∈ Ioo (0 : ℝ) 1, SS3Normal.normalValue y a c (1/s) < L p) := by
  intro n w hw
  exact ⟨fun x ↦ SS3AllFree.envelope_criterion (expanded w x) (expanded_card_pos hw hn),
    fun x _ _ h ↦ allFree_two_level_nonattainment w hw hn x h, allFree_four_levels w hw, allFree_three_chart w hw hn, fun _ hN ↦ ae_allFree_ordinary hN, allFree_normal_strict w hw⟩

private theorem ordinary_inverse_pos {s q : ℝ} (hs : 0 < s) (hq : 2 < q) :
    0 < SS3HeldSkew.denominatorInverse s q :=
  one_div_pos.mpr (mul_pos (sqrt_pos.mpr (by linarith)) hs)

private theorem ordinary_scale_left {s q : ℝ} (hs : 0 < s) (hq : 2 < q) :
    (1/SS3HeldSkew.denominatorInverse s q)/sqrt q = s := by
  have hq' := sqrt_pos.mpr (show 0 < q by linarith)
  unfold SS3HeldSkew.denominatorInverse
  rw [one_div_one_div]
  field_simp <;> ring

private theorem ordinary_inverse_repr {q l r : ℝ} (hq : 2 < q) (hl : 0 < l) (hr : 0 < r) :
    SS3HeldSkew.denominatorInverse ((l+r)/sqrt q) q = inverseWidth l r := by
  have hq' := sqrt_pos.mpr (show 0 < q by linarith)
  unfold SS3HeldSkew.denominatorInverse inverseWidth
  congr 1
  field_simp <;> ring


private theorem unitSkew_logLik {n : ℕ} (x : Fin n → ℝ) {q c u : ℝ}
    (hq : 0 < q) (hu : 0 < u) :
    SS3HeldShapeSkew.logLik x q (1/2) (c,u) =
      TDist.logLik x c q (1/(2*sqrt q*u)) := by
  have hrt := sqrt_pos.mpr hq
  have h2u : 0 < 2 * sqrt q * u := by positivity
  have hscale : q * (1/(2*sqrt q*u))^2 = 1/(4*u^2) := by
    rw [div_pow, one_pow, mul_pow, mul_pow, sq_sqrt hq.le]
    field_simp <;> ring
  have hn : TwoPieceStudent.logPeak q + log u =
      TDist.logNormalizer q - log (1/(2*sqrt q*u)) := by
    rw [TwoPieceStudent.logPeak, one_div, log_inv, log_mul (by positivity) hu.ne',
      log_mul (by norm_num : (2:ℝ) ≠ 0) hrt.ne', log_sqrt hq.le]
    ring
  unfold SS3HeldShapeSkew.logLik TDist.logLik
  dsimp only
  rw [hn, Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
    nsmul_eq_mul, ← Finset.mul_sum]
  congr 2
  apply Finset.sum_congr rfl
  intro i _
  have hside (r : ℝ) : TwoPieceStudent.side (1/2) r = 1/2 := by
    unfold TwoPieceStudent.side
    split <;> norm_num
  unfold SS3HeldShapeSkew.loss
  rw [hside, hscale]
  congr 2
  field_simp <;> ring


private theorem unitSkew_fixedShape_unique {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    {q : ℝ} (hq : 2 < q) :
    let S := ∀ i, (TDist.multiplicity x (x i) : ℝ) < q * ((n : ℝ) - TDist.multiplicity x (x i))
    let D := SS3HeldShapeSkew.domain
    let f := SS3HeldShapeSkew.value x q (1/2)
    ((∃! p, p ∈ D ∧ IsMaxOn f D p) ↔ S) ∧
    ((∃ p ∈ D, IsMaxOn f D p) ↔ S) := by
  intro S D f
  let g (p : ℝ × ℝ) := TDist.stdLogLik x p.1 q p.2
  let v := sqrt ((q-2)/q)
  let k := (2*sqrt q)*v
  have hv : 0 < v := sqrt_pos.mpr (div_pos (sub_pos.mpr hq) (by linarith))
  have hrt : 0 < sqrt q := sqrt_pos.mpr (by linarith)
  have hk : 0 < k := mul_pos (mul_pos (by norm_num) hrt) hv
  let e (p : ℝ × ℝ) := (p.1,1/(k*p.2))
  have hj : MapsTo e D D := fun _ h ↦ ⟨mem_univ _,one_div_pos.mpr (mul_pos hk h.2)⟩
  have hf : ∀ p ∈ D, f p = exp (g (e p)) := by
    intro p hp
    have hp' : 0 < p.2 := hp.2
    change exp (SS3HeldShapeSkew.logLik x q (1/2) p) = exp (g (e p))
    rcases p with ⟨c,u⟩
    rw [unitSkew_logLik x (by linarith) hp']
    unfold g
    rw [TDist.stdLogLik_eq _ _ hq (hj hp).2]
    congr 2
    unfold e TDist.ordinaryScale
    dsimp only [k, v]
    field_simp <;> ring
  have he (p : ℝ × ℝ) (hp : p ∈ D) : e (e p) = p := by
    have hp' : 0 < p.2 := hp.2
    refine Prod.ext rfl ?_
    dsimp [e]
    field_simp
  have hs : SurjOn e D D := fun p hp ↦ ⟨e p,hj hp,he p hp⟩
  have hi : InjOn e D := fun p hp r hr h ↦ (he p hp).symm.trans ((congrArg e h).trans (he r hr))
  have ht (p : ℝ × ℝ) (hp : p ∈ D) : IsMaxOn f D p ↔ IsMaxOn g D (e p) := by
    constructor
    · intro hm z hz
      obtain ⟨r,hr,rfl⟩ := hs hz
      apply exp_le_exp.mp
      rw [← hf r hr, ← hf p hp]
      exact hm hr
    · intro hm z hz
      change f z ≤ f p
      rw [hf z hz, hf p hp]
      exact exp_le_exp.mpr (hm (hj hz))
  have hU : (∃! p, p ∈ D ∧ IsMaxOn f D p) ↔ S := by
    dsimp only [S]
    rw [← (Student2HeldDf.std_held_df_cardinality x hn hq).1]
    constructor
    · rintro ⟨p,⟨hp,hm⟩,huniq⟩
      refine ⟨e p, ⟨hj hp,(ht p hp).mp hm⟩,?_⟩
      rintro t ⟨htm,hmax⟩
      obtain ⟨r,hr,rfl⟩ := hs htm
      exact congrArg e (huniq r ⟨hr,(ht r hr).mpr hmax⟩)
    · rintro ⟨z,⟨hz,hm⟩,huniq⟩
      obtain ⟨p,hp,rfl⟩ := hs hz
      refine ⟨p,⟨hp,(ht p hp).mpr hm⟩,?_⟩
      rintro r ⟨hr,hm'⟩
      exact hi hr hp (huniq _ ⟨hj hr,(ht r hr).mp hm'⟩)
  refine ⟨hU,?_⟩
  constructor
  · rintro ⟨p,hp,hm⟩
    by_contra h
    exact ((Student2HeldDf.std_held_df_cardinality x hn hq).2.mpr h)
      (e p) (hj hp) ((ht p hp).mp hm)
  · intro h
    obtain ⟨p,hp,_⟩ := hU.mpr h
    exact ⟨p,hp.1,hp.2⟩

private theorem unitSkew_std {n : ℕ} (x : Fin n → ℝ) {σ q c : ℝ} (hσ : 0 < σ) (hq : 2 < q) :
    SS3HeldSdSkew.objective x σ (1/2) (c,q) = exp (TDist.stdLogLik x c q σ) := by
  have hu := momentWidth_pos hq hσ (show (1/2:ℝ) ∈ Ioo 0 1 from ⟨by norm_num,by norm_num⟩)
  have hv := TDist.stdLogLik_eq x c hq hσ
  unfold SS3HeldSdSkew.objective SS3HeldShapeSkew.value
  change exp (SS3HeldShapeSkew.logLik x q (1/2) (c,momentWidth q σ (1/2))) = _
  rw [unitSkew_logLik x (by linarith) hu, hv]
  have hh : SS3HeldMomentsShape.varianceFraction q (1/2) = 1/(4*(q-2)) := by
    unfold SS3HeldMomentsShape.varianceFraction
    norm_num
    ring
  congr 2
  have h1 : 0 < 1/(2*sqrt q*momentWidth q σ (1/2)) :=
    one_div_pos.mpr (by have := sqrt_pos.mpr (show 0 < q by linarith); positivity)
  have h2 : 0 < TDist.ordinaryScale q σ :=
    mul_pos hσ (sqrt_pos.mpr (div_pos (sub_pos.mpr hq) (by linarith)))
  apply (sq_eq_sq_iff_eq_or_eq_neg.mp ?_).resolve_right (by linarith)
  have ht : 0 < q-2 := sub_pos.mpr hq
  have hq' : 0 < q := by linarith
  have hV := SS3HeldMomentsShape.varianceFraction_pos hq
    (show (1/2:ℝ) ∈ Icc 0 1 by constructor <;> norm_num)
  unfold TDist.ordinaryScale momentWidth SS3HeldMomentsShape.inverseWidth
  rw [div_pow, one_pow, mul_pow, mul_pow, sq_sqrt hq'.le, div_pow,
    sq_sqrt hV.le,
    mul_pow, sq_sqrt (div_nonneg ht.le hq'.le), hh]
  field_simp <;> ring

set_option maxHeartbeats 800000 in
-- Elaboration unfolds the two finite-vector objectives at reflected maxima.
private theorem unitSkew_sd_witness :
    ∃ m q : ℝ, m ≠ 0 ∧ 2 < q ∧
      IsMaxOn (SS3HeldSdSkew.objective ![-100,100] 1 (1/2)) SS3HeldSdSkew.domain (m,q) ∧
      IsMaxOn (SS3HeldSdSkew.objective ![-100,100] 1 (1/2)) SS3HeldSdSkew.domain (-m,q) := by
  obtain ⟨m,q,hm,hq,hmax,href⟩ := Student2WidthWitness.std_fixed_sd_reflected_maxima
  have transfer (c : ℝ) (h : IsMaxOn (fun p : ℝ × ℝ ↦ exp (TDist.stdLogLik ![-100,100] p.1 p.2 1))
        SS3HeldSdSkew.domain (c,q)) :
      IsMaxOn (SS3HeldSdSkew.objective ![-100,100] 1 (1/2)) SS3HeldSdSkew.domain (c,q) := by
    rintro ⟨d,v⟩ ht
    have ht' : 2 < v := ht.2
    change SS3HeldSdSkew.objective _ _ _ (d,v) ≤ SS3HeldSdSkew.objective _ _ _ (c,q)
    rw [unitSkew_std _ one_pos ht', unitSkew_std _ one_pos hq]
    exact @h (d,v) ht
  exact ⟨m,q,hm,hq,transfer m hmax,transfer (-m) href⟩

private theorem pair_normal_bound (h m : ℝ) :
    (∏ i, TDist.normalDensity m 1 ((![-h,h] : Fin 2 → ℝ) i)) ≤ exp (-h^2) := by
  simp only [Fin.prod_univ_two, Matrix.cons_val_zero, Matrix.cons_val_one,
    TDist.normalDensity, log_one, sub_zero, one_pow, div_one, ← exp_add, exp_le_exp]
  have H : 0 ≤ log (2*π) := log_nonneg (by linarith [pi_gt_three])
  nlinarith [sq_nonneg m]

private theorem pair_std_shift (b h m q : ℝ) :
    TDist.stdLogLik ![b-h,b+h] (b+m) q 1 = TDist.stdLogLik ![-h,h] m q 1 := by
  unfold TDist.stdLogLik
  simp only [Fin.sum_univ_two, Matrix.cons_val_zero, Matrix.cons_val_one]
  rw [show b-h-(b+m) = -h-m by ring, show b+h-(b+m) = h-m by ring]

private theorem pair_std_reflect (h m q : ℝ) :
    TDist.stdLogLik ![-h,h] (-m) q 1 = TDist.stdLogLik ![-h,h] m q 1 := by
  unfold TDist.stdLogLik
  simp only [Fin.sum_univ_two, Matrix.cons_val_zero, Matrix.cons_val_one]
  rw [show -h - -m = -(h-m) by ring, show h - -m = -(-h-m) by ring, neg_sq, neg_sq]
  exact add_comm _ _


private theorem pair_std_rescale (b h c : ℝ) {σ q : ℝ} (hσ : 0 < σ) (hq : 2 < q) :
    TDist.stdLogLik ![b-σ*h,b+σ*h] c q σ =
      TDist.stdLogLik ![b/σ-h,b/σ+h] (c/σ) q 1 - 2*log σ := by
  have hq' : 0 < q-2 := sub_pos.mpr hq
  have hminus : (b-σ*h-c)^2/((q-2)*σ^2) =
      (b/σ-h-c/σ)^2/(q-2) := by
    field_simp <;> ring
  have hplus : (b+σ*h-c)^2/((q-2)*σ^2) =
      (b/σ+h-c/σ)^2/(q-2) := by
    field_simp <;> ring
  unfold TDist.stdLogLik
  simp only [Fin.sum_univ_two, Matrix.cons_val_zero, Matrix.cons_val_one, one_pow, mul_one,
    log_one, sub_zero, hminus,hplus]
  ring

private theorem pair_std_shape_three (h : ℝ) :
    exp (TDist.stdLogLik ![-h,h] h 3 1) = (2/π)^2/(1+4*h^2)^2 := by
  have hG : Gamma (3/2) = sqrt π/2 := by
    rw [show (3/2:ℝ)=1/2+1 by norm_num,Gamma_add_one (by norm_num),Gamma_one_half_eq]
    ring
  have hlogG : log (Gamma (3/2)) = log π/2-log 2 := by
    rw [hG,log_div (by positivity) (by norm_num),log_sqrt pi_pos.le]
  have hval : TDist.stdLogLik ![-h,h] h 3 1 =
      (2:ℕ)*(log 2-log π)-(2:ℕ)*log (1+4*h^2) := by
    unfold TDist.stdLogLik
    norm_num [Fin.sum_univ_two, Gamma_two, hlogG, show (-h-h)^2 = 4*h^2 by ring]
    ring
  rw [hval,exp_sub,exp_nat_mul,exp_nat_mul,exp_sub,exp_log (by norm_num),exp_log pi_pos,
    exp_log (by positivity)]

private theorem pair_open_width_ties :
    ∀ᶠ h in 𝓝 (100 : ℝ), ∀ b : ℝ,
      let D := (univ : Set ℝ) ×ˢ Ioi (2 : ℝ)
      let L := fun p : ℝ × ℝ ↦ exp (TDist.stdLogLik ![b-h,b+h] p.1 p.2 1)
      ∃ m q : ℝ, m ≠ 0 ∧ 2 < q ∧ IsMaxOn L D (b+m,q) ∧ IsMaxOn L D (b-m,q) := by
  let B := (81:ℝ)/99^6
  let W (h : ℝ) := (2/π)^2/(1+4*h^2)^2
  have hB : B < W 100 := by
    change B < (2/π)^2/(1+4*(100:ℝ)^2)^2
    rw [show 1+4*(100:ℝ)^2 = 40001 by norm_num]
    have h : (1:ℝ)/2 < 2/π := (lt_div_iff₀ pi_pos).2 (by linarith [pi_lt_four])
    have hp := pow_lt_pow_left₀ h (by norm_num) (by decide : 2 ≠ 0)
    exact (by norm_num : (81:ℝ)/99^6 < (1/2)^2/40001^2).trans
      (div_lt_div_of_pos_right hp (by norm_num : 0 < (40001 : ℝ)^2))
  have hW : Continuous W := by
    unfold W
    exact continuous_const.div (by fun_prop) (fun _ ↦ by positivity)
  have hWt : Tendsto W (𝓝 100) (𝓝 (W 100)) := hW.continuousAt
  have hev : ∀ᶠ h in 𝓝 (100 : ℝ), B < W h := hWt.eventually (Ioi_mem_nhds hB)
  filter_upwards [hev, Ioi_mem_nhds (show (99 : ℝ) < 100 by norm_num)] with h hw hh b
  change 99 < h at hh
  let y : Fin 2 → ℝ := ![-h,h]
  let D := (univ : Set ℝ) ×ˢ Ioi (2 : ℝ)
  let L := fun p : ℝ × ℝ ↦ exp (TDist.stdLogLik y p.1 p.2 1)
  have hh' : 0 < h := by linarith
  have hwit : B < L (h,3) := by
    rw [show L (h,3) = W h from pair_std_shape_three h]
    exact hw
  have hmass (b : ℝ) : 0 < TDist.exponent y b 2 := by
    classical
    have hc : TDist.multiplicity y b ≤ 1 := by
      unfold TDist.multiplicity
      rw [Finset.card_le_one_iff]
      intro i j hi hj
      have e := (Finset.mem_filter.mp hi).2.trans (Finset.mem_filter.mp hj).2.symm
      fin_cases i <;> fin_cases j <;> simp [y] at e ⊢ <;> linarith
    have he : (TDist.multiplicity y b : ℝ) ≤ 1 := by exact_mod_cast hc
    unfold TDist.exponent
    norm_num
    linarith
  have hnorm (b : ℝ) : (∏ i, TDist.normalDensity b 1 (y i)) ≤ B := by
    refine (pair_normal_bound h b).trans ?_
    have he : exp (-9801 : ℝ) ≤ B := by
      rw [exp_neg,inv_le_iff_one_le_mul₀ (exp_pos _)]
      have H := sum_le_exp_of_nonneg (by norm_num : (0:ℝ)≤9801) 4
      norm_num [B,Finset.sum_range_succ,Nat.factorial_succ] at H ⊢
      linarith
    exact (exp_le_exp.mpr (by nlinarith)).trans he
  have hcenter (q : ℝ) (hq : 2 < q) : L (0,q) ≤ B := by
    change exp (TDist.stdLogLik y 0 q 1) ≤ B
    rw [TDist.stdLogLik_eq y 0 hq zero_lt_one, TDist.logLik, exp_sum]
    change (∏ i, TDist.density 0 q (TDist.ordinaryScale q 1) (y i)) ≤ B
    simp only [Fin.prod_univ_two, y, Matrix.cons_val_zero, Matrix.cons_val_one]
    rw [show TDist.density 0 q (TDist.ordinaryScale q 1) (-h) =
        TDist.density 0 q (TDist.ordinaryScale q 1) h by simp [TDist.density], ← pow_two]
    have H := Student2Normal.std_unit_density_remote_upper hq hh'
    have hz : 0 ≤ TDist.density 0 q (TDist.ordinaryScale q 1) h := (exp_pos _).le
    refine (pow_le_pow_left₀ hz H 2).trans ?_
    have hc : 9/h^3 ≤ (9 : ℝ)/99^3 :=
      div_le_div_of_nonneg_left (by norm_num) (by norm_num)
        (pow_le_pow_left₀ (by norm_num) hh.le 3)
    exact (pow_le_pow_left₀ (by positivity) hc 2).trans (by norm_num [B])
  obtain ⟨⟨m,q⟩,hp,hm⟩ : ∃ p ∈ D, IsMaxOn L D p := by
    by_contra hn
    let F := {z : ℝ | (∃ b, z = ∏ i, TDist.normalDensity b 1 (y i)) ∨
      (∃ b, TDist.exponent y b 2 = 0 ∧ z = exp (StudentFaces.fixedSdCollapseLog y b))}
    have hSup : sSup F ≤ B := csSup_le ⟨_,Or.inl ⟨0,rfl⟩⟩ (by
      rintro _ (⟨b,rfl⟩ | ⟨b,hb,_⟩)
      · exact hnorm b
      · exact ((hmass b).ne' hb).elim)
    have H := (Student2Free.std_held_sd_decision y (by decide) zero_lt_one).2.2
      (fun b ↦ (hmass b).le)
    exact hwit.not_ge (((H.2.mp hn).2 (h,3) ⟨trivial,by norm_num⟩).le.trans hSup)
  have hm0 : m ≠ 0 := by
    intro he
    subst m
    exact hwit.not_ge ((@hm (h,3) ⟨trivial,by norm_num⟩).trans (hcenter q hp.2))
  have hq : 2 < q := hp.2
  refine ⟨m,q,hm0,hq,?_,?_⟩
  · intro p hp'
    change exp (TDist.stdLogLik ![b-h,b+h] p.1 p.2 1) ≤
      exp (TDist.stdLogLik ![b-h,b+h] (b+m) q 1)
    rw [← show b+(p.1-b) = p.1 by ring, pair_std_shift b h (p.1-b), pair_std_shift b h m]
    exact @hm (p.1-b,p.2) hp'
  · intro p hp'
    change exp (TDist.stdLogLik ![b-h,b+h] p.1 p.2 1) ≤
      exp (TDist.stdLogLik ![b-h,b+h] (b-m) q 1)
    rw [← show b+(p.1-b) = p.1 by ring, pair_std_shift b h (p.1-b),
      show b-m = b+(-m) by ring, pair_std_shift b h (-m), pair_std_reflect]
    exact @hm (p.1-b,p.2) hp'



private theorem ae_away_from_pinned_atom {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (hn : 0 < n) (m : ℝ) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ q > 0, 0 < TDist.exponent (expanded w x) m q := by
  have hm : ∀ᵐ t : ℝ ∂volume, t ≠ m := by
    rw [ae_iff]
    simp only [not_not]
    exact measure_singleton m
  have hdata : ∀ᵐ x : Fin n → ℝ ∂volume, ∀ i, x i ≠ m := ae_all_iff.mpr fun i ↦
    (Measure.quasiMeasurePreserving_eval (fun _ : Fin n ↦ (volume : Measure ℝ)) i).ae hm
  have hN : (0 : ℝ) < Fintype.card (Σ i, Fin (w i)) := by
    exact_mod_cast expanded_card_pos hw hn
  filter_upwards [hdata] with x hx q hq
  have hy : ∀ j, expanded w x j ≠ m := fun j ↦ hx ((Fintype.equivFin _).symm j).1
  simpa [TDist.exponent,TDist.multiplicity,hy] using mul_pos hq hN

private theorem stationary_winners {P : Type*} {D : Set P} {L : P → ℝ}
    {S H : P → Prop} {E : Prop}
    (hcrit : (∃ p ∈ D, IsMaxOn L D p) ↔ E ∧ ∃ p ∈ D, S p ∧ H p)
    (hstat : ∀ p ∈ D, IsMaxOn L D p → S p)
    (hheight : ∀ p q, L p ≤ L q → H p → H q)
    (p : P) (hp : p ∈ D) :
    IsMaxOn L D p ↔ E ∧ S p ∧ H p ∧ ∀ q ∈ D, S q → L q ≤ L p := by
  constructor
  · intro hm
    obtain ⟨hE,r,hr,_,hH⟩ := hcrit.mp ⟨p,hp,hm⟩
    exact ⟨hE,hstat p hp hm,hheight r p (hm hr) hH,fun _ hq _ ↦ hm hq⟩
  · rintro ⟨hE,hpS,hpH,hdom⟩ q hq
    obtain ⟨r,hr,hm⟩ := hcrit.mpr ⟨hE,p,hp,hpS,hpH⟩
    exact (hm hq).trans (hdom r hr (hstat r hr hm))

/-- Fixed-count uniqueness joined to the nu attainment criterion. -/
theorem heldShape {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts))
    (q : ℝ) (hq : 2 < q) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let hw := AE11Occupied.counts_pos counts
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let N := expanded_card_pos hw hn
      let L := SS3HeldShape.objective y q
      let H := fun p ↦ ∀ B, SS3HeldShape.boundaryValue y N q B → B ≤ L p
      ((∃ p ∈ SS3HeldShape.domain, IsMaxOn L SS3HeldShape.domain p) ↔
        BddAbove (L '' SS3HeldShape.domain) ∧ ∃ p ∈ SS3HeldShape.domain, fderiv ℝ L p = 0 ∧ H p) ∧
      ∀ p ∈ SS3HeldShape.domain, IsMaxOn L SS3HeldShape.domain p ↔
        BddAbove (L '' SS3HeldShape.domain) ∧ fderiv ℝ L p = 0 ∧ H p ∧
          ∀ r ∈ SS3HeldShape.domain, fderiv ℝ L r = 0 → L r ≤ L p) ∧
    (3 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      let L := SS3HeldShape.objective (expanded w x) q
      ((∃! p, p ∈ SS3HeldShape.domain ∧ IsMaxOn L SS3HeldShape.domain p) ↔
        (∃ p ∈ SS3HeldShape.domain, IsMaxOn L SS3HeldShape.domain p)) ∧
      ∀ p ∈ SS3HeldShape.domain, IsMaxOn L SS3HeldShape.domain p →
        ∀ u > 0, ∀ left,
          SS3HeldShape.halfProfile (expanded w x) (expanded_card_pos hw hn) q u left < L p) := by
  intro n w hw
  refine ⟨?_,?_⟩
  · intro x
    dsimp only
    have hcrit := SS3HeldShape.criterion (expanded w x) (expanded_card_pos hw hn) hq
    have hD : IsOpen SS3HeldShape.domain := isOpen_univ.prod (isOpen_Ioi.prod isOpen_Ioo)
    refine ⟨hcrit,stationary_winners hcrit
      (fun _ hp hm ↦ (hm.isLocalMax (hD.mem_nhds hp)).fderiv_eq_zero)
      (fun _ _ hp hH _ ht ↦ (hH _ ht).trans hp)⟩
  intro hkLevel
  let c := (fun p : ℝ × ℝ × ℝ ↦ p.1)
  let u := (fun p : ℝ × ℝ × ℝ ↦ p.2.1)
  let a' := (fun p : ℝ × ℝ × ℝ ↦ p.2.2)
  have hu : ∀ p ∈ SS3HeldShape.domain, 0 < u p := (fun p hp ↦ hp.2.1)
  have ha' : ∀ p ∈ SS3HeldShape.domain, a' p ∈ Ioo (0 : ℝ) 1 := (fun p hp ↦ hp.2.2)
  let e (p : ℝ × ℝ × ℝ) := (widths q (c p) (u p) (a' p)).2
  let D := AE1SSTD.heldNuDomain q univ univ univ
  let decode (r : ℝ × ℝ × ℝ) : ℝ × ℝ × ℝ := (r.1,inverseWidth r.2.1 r.2.2,leftFraction r.2.1 r.2.2)
  have he : MapsTo e SS3HeldShape.domain D := by
    intro p hp
    have hU := hu p hp
    have hA := ha' p hp
    refine ⟨div_pos hA.1 hU,div_pos (sub_pos.mpr hA.2) hU,
      mem_univ _,mem_univ _,mem_univ _⟩
  have hs : SurjOn e SS3HeldShape.domain D := by
    rintro r ⟨hl,hb,hm,hv,hk⟩
    have hl' : 0 < r.2.1 := hl
    have hb' : 0 < r.2.2 := hb
    have hU := inverseWidth_pos hl' hb'
    have hA := leftFraction_mem hl' hb'
    refine ⟨decode r,⟨mem_univ _,hU,hA⟩,?_⟩
    dsimp only [e, decode, c, u, a']
    exact congrArg Prod.snd (widths_right q r.1 _ _ hl' hb')
  have hinv (p : ℝ × ℝ × ℝ) (hp : p ∈ SS3HeldShape.domain) : decode (e p) = p := by
    have hU := hu p hp
    dsimp only [decode, e, widths, c, u, a']
    rw [inverseWidth_left hU]
    rw [leftFraction_left hU]
    all_goals rfl
  have hi : InjOn e SS3HeldShape.domain := fun p hp r hr h ↦
    (hinv p hp).symm.trans ((congrArg decode h).trans (hinv r hr))
  have h := fixedShape_transfer w hw hkLevel hq
    univ univ univ isClosed_univ isClosed_univ isClosed_univ
    c u a' hu ha' he hs hi
  let A := shapeSection q univ univ univ
  have hA := shapeSection_locallyClosed hq univ univ univ isClosed_univ isClosed_univ isClosed_univ
  have hP (p : AE4SSTD.Parameter) (hp : p ∈ A) :
      p.1 = q ∧ 0 < p.2.2.1 ∧ 0 < p.2.2.2 := ⟨hp.1,hp.2.1,hp.2.2.1⟩
  let Q := Ioi (0 : ℝ)
  have hHalf := ae_half_extreme_strict w hw hkLevel q hq A hA hP Q
    isOpen_Ioi.isLocallyClosed (fun _ h ↦ h)
  filter_upwards [h,hHalf] with x hx hH hinj
  refine ⟨AE6Counts.existsUnique_iff_exists (hx hinj),?_⟩
  let y := expanded w x
  let L := SS3HeldShape.objective y q
  intro p hp hm
  obtain ⟨_,r,hr,_,hface⟩ :=
    (SS3HeldShape.criterion y (expanded_card_pos hw hn) hq).mp ⟨p,hp,hm⟩
  have form (r : ℝ × ℝ × ℝ) (hr : r ∈ SS3HeldShape.domain) :
      L r = exp (AE4SSTD.logLik w (q,e r) x) :=
    congrArg exp (weighted_logLik w x _ _ _ _ (hu r hr) (ha' r hr))
  have hmem : (q,e p) ∈ A := ⟨rfl,he hp⟩
  have hm' : IsMaxOn (fun t ↦ AE4SSTD.logLik w t x) A (q,e p) := by
    intro t ht
    obtain ⟨r,hr,hEq⟩ := hs ht.2
    have hEq' : ((q,e r) : AE4SSTD.Parameter) = t := Prod.ext ht.1.symm hEq
    apply exp_le_exp.mp
    rw [← hEq', ← form r hr, ← form p hp]
    exact hm hr
  have hbound (d : ℝ) (hd : d ∈ Q) (left : Bool) :
      halfAtExtreme w hw hn q (1/d) left x ≤ exp (AE4SSTD.logLik w (q,e p) x) := by
    rw [← form p hp]
    exact (hface _ (Or.inr (Or.inl ⟨1/d,one_div_pos.mpr hd,left,rfl⟩))).trans (hm hr)
  intro u hu left
  have H := hH hinj (q,e p) hmem hm' hbound (1/u) (one_div_pos.mpr hu) left
  rw [one_div_one_div, ← form p hp] at H
  exact H

/-- Fixed-count uniqueness joined to the mean+nu attainment criterion. -/
theorem heldMeanShape {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts))
    (m q : ℝ) (hq : 2 < q) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let hw := AE11Occupied.counts_pos counts
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let N := expanded_card_pos hw hn
      let L := SS3HeldMeanShape.objective y m q
      let H := fun p ↦ ∀ B, SS3HeldMeanShape.boundaryValue y m q B → B ≤ L p
      ((∃ p ∈ SS3HeldMeanShape.domain, IsMaxOn L SS3HeldMeanShape.domain p) ↔
        BddAbove (L '' SS3HeldMeanShape.domain) ∧ ∃ p ∈ SS3HeldMeanShape.domain, fderiv ℝ L p = 0 ∧ H p) ∧
      ∀ p ∈ SS3HeldMeanShape.domain, IsMaxOn L SS3HeldMeanShape.domain p ↔
        BddAbove (L '' SS3HeldMeanShape.domain) ∧ fderiv ℝ L p = 0 ∧ H p ∧
          ∀ r ∈ SS3HeldMeanShape.domain, fderiv ℝ L r = 0 → L r ≤ L p) ∧
    (3 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      let L := SS3HeldMeanShape.objective (expanded w x) m q
      0 < TDist.exponent (expanded w x) m q ∧
      ((∃! p, p ∈ SS3HeldMeanShape.domain ∧ IsMaxOn L SS3HeldMeanShape.domain p) ↔
        (∃ p ∈ SS3HeldMeanShape.domain, IsMaxOn L SS3HeldMeanShape.domain p))) := by
  intro n w hw
  refine ⟨?_,?_⟩
  · intro x
    dsimp only
    have hcrit := SS3HeldMeanShape.criterion (expanded w x) m q hq (expanded_card_pos hw hn)
    have hD : IsOpen SS3HeldMeanShape.domain := isOpen_Ioi.prod isOpen_Ioo
    refine ⟨hcrit,stationary_winners hcrit
      (fun _ hp hm ↦ (hm.isLocalMax (hD.mem_nhds hp)).fderiv_eq_zero)
      (fun _ _ hp hH _ ht ↦ (hH _ ht).trans hp)⟩
  intro hkLevel
  let c := (fun p : ℝ × ℝ ↦ SS3Collapse.heldMeanJoin m q (p.1) p.2)
  let u := (fun p : ℝ × ℝ ↦ p.1)
  let a' := (fun p : ℝ × ℝ ↦ p.2)
  have hu : ∀ p ∈ SS3HeldMeanShape.domain, 0 < u p := (fun p hp ↦ hp.1)
  have ha' : ∀ p ∈ SS3HeldMeanShape.domain, a' p ∈ Ioo (0 : ℝ) 1 := (fun p hp ↦ hp.2)
  let e (p : ℝ × ℝ) := (widths q (c p) (u p) (a' p)).2
  let D := AE1SSTD.heldNuDomain q {m} univ univ
  let decode (r : ℝ × ℝ × ℝ) : ℝ × ℝ := (inverseWidth r.2.1 r.2.2,leftFraction r.2.1 r.2.2)
  have he : MapsTo e SS3HeldMeanShape.domain D := by
    intro p hp
    have hU := hu p hp
    have hA := ha' p hp
    refine ⟨div_pos hA.1 hU,div_pos (sub_pos.mpr hA.2) hU,
      ?_,mem_univ _,mem_univ _⟩
    · exact mean_widths hU _ _ _
  have hs : SurjOn e SS3HeldMeanShape.domain D := by
    rintro r ⟨hl,hb,hm,hv,hk⟩
    have hl' : 0 < r.2.1 := hl
    have hb' : 0 < r.2.2 := hb
    have hU := inverseWidth_pos hl' hb'
    have hA := leftFraction_mem hl' hb'
    have hjoin := mean_repr hl' hb' hm
    refine ⟨decode r,⟨hU,hA⟩,?_⟩
    dsimp only [e, decode, c, u, a']
    rw [hjoin]
    exact congrArg Prod.snd (widths_right q r.1 _ _ hl' hb')
  have hinv (p : ℝ × ℝ) (hp : p ∈ SS3HeldMeanShape.domain) : decode (e p) = p := by
    have hU := hu p hp
    dsimp only [decode, e, widths, c, u, a']
    rw [inverseWidth_left hU]
    rw [leftFraction_left hU]
    all_goals rfl
  have hi : InjOn e SS3HeldMeanShape.domain := fun p hp r hr h ↦
    (hinv p hp).symm.trans ((congrArg decode h).trans (hinv r hr))
  have h := fixedShape_transfer w hw hkLevel hq
    {m} univ univ isClosed_singleton isClosed_univ isClosed_univ
    c u a' hu ha' he hs hi
  filter_upwards [h, ae_away_from_pinned_atom w hw hn m] with x hx hP hx'
  refine ⟨hP q (by linarith [hq]), ?_⟩
  apply AE6Counts.existsUnique_iff_exists
  exact hx hx'


/-- Fixed-count uniqueness joined to the nu+sd attainment criterion. -/
theorem heldShapeSd {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts))
    (q σ : ℝ) (hq : 2 < q) (hσ : 0 < σ) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let hw := AE11Occupied.counts_pos counts
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let N := expanded_card_pos hw hn
      let L := SS3HeldShapeSd.objective y q σ
      let H := fun p ↦ ∀ left, SS3HeldShapeSd.halfPeak y N q σ left ≤ L p
      ((∃ p ∈ SS3HeldShapeSd.domain, IsMaxOn L SS3HeldShapeSd.domain p) ↔
        BddAbove (L '' SS3HeldShapeSd.domain) ∧ ∃ p ∈ SS3HeldShapeSd.domain, fderiv ℝ L p = 0 ∧ H p) ∧
      ∀ p ∈ SS3HeldShapeSd.domain, IsMaxOn L SS3HeldShapeSd.domain p ↔
        BddAbove (L '' SS3HeldShapeSd.domain) ∧ fderiv ℝ L p = 0 ∧ H p ∧
          ∀ r ∈ SS3HeldShapeSd.domain, fderiv ℝ L r = 0 → L r ≤ L p) ∧
    (3 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      let L := SS3HeldShapeSd.objective (expanded w x) q σ
      ((∃! p, p ∈ SS3HeldShapeSd.domain ∧ IsMaxOn L SS3HeldShapeSd.domain p) ↔
        (∃ p ∈ SS3HeldShapeSd.domain, IsMaxOn L SS3HeldShapeSd.domain p)) ∧
      ∀ p ∈ SS3HeldShapeSd.domain, IsMaxOn L SS3HeldShapeSd.domain p →
        ∀ left,
          SS3HeldShapeSd.halfPeak (expanded w x) (expanded_card_pos hw hn) q σ left < L p) := by
  intro n w hw
  refine ⟨?_,?_⟩
  · intro x
    dsimp only
    have hcrit := SS3HeldShapeSd.criterion (expanded w x) (expanded_card_pos hw hn) hq hσ
    have hD : IsOpen SS3HeldShapeSd.domain := isOpen_univ.prod isOpen_Ioo
    refine ⟨hcrit,stationary_winners hcrit
      (fun _ hp hm ↦ (hm.isLocalMax (hD.mem_nhds hp)).fderiv_eq_zero)
      (fun _ _ hp hH left ↦ (hH left).trans hp)⟩
  intro hkLevel
  let c := (fun p : ℝ × ℝ ↦ p.1)
  let u := (fun p : ℝ × ℝ ↦ momentWidth q σ p.2)
  let a' := (fun p : ℝ × ℝ ↦ p.2)
  have hu : ∀ p ∈ SS3HeldShapeSd.domain, 0 < u p := (fun p hp ↦ momentWidth_pos hq hσ hp.2)
  have ha' : ∀ p ∈ SS3HeldShapeSd.domain, a' p ∈ Ioo (0 : ℝ) 1 := (fun p hp ↦ hp.2)
  let e (p : ℝ × ℝ) := (widths q (c p) (u p) (a' p)).2
  let D := AE1SSTD.heldNuDomain q univ {σ^2} univ
  let decode (r : ℝ × ℝ × ℝ) : ℝ × ℝ := (r.1,leftFraction r.2.1 r.2.2)
  have he : MapsTo e SS3HeldShapeSd.domain D := by
    intro p hp
    have hU := hu p hp
    have hA := ha' p hp
    refine ⟨div_pos hA.1 hU,div_pos (sub_pos.mpr hA.2) hU,
      mem_univ _,?_,mem_univ _⟩
    · exact variance_momentWidth hq hσ hA _
  have hs : SurjOn e SS3HeldShapeSd.domain D := by
    rintro r ⟨hl,hb,hm,hv,hk⟩
    have hl' : 0 < r.2.1 := hl
    have hb' : 0 < r.2.2 := hb
    have hU := inverseWidth_pos hl' hb'
    have hA := leftFraction_mem hl' hb'
    have hwidth := momentWidth_repr (c := r.1) hq hσ hl' hb' hv
    refine ⟨decode r,⟨mem_univ _,hA⟩,?_⟩
    dsimp only [e, decode, c, u, a']
    rw [hwidth]
    exact congrArg Prod.snd (widths_right q r.1 _ _ hl' hb')
  have hinv (p : ℝ × ℝ) (hp : p ∈ SS3HeldShapeSd.domain) : decode (e p) = p := by
    have hU := hu p hp
    dsimp only [decode, e, widths, c, u, a']
    rw [leftFraction_left hU]
    all_goals rfl
  have hi : InjOn e SS3HeldShapeSd.domain := fun p hp r hr h ↦
    (hinv p hp).symm.trans ((congrArg decode h).trans (hinv r hr))
  have h := fixedShape_transfer w hw hkLevel hq
    univ {σ^2} univ isClosed_univ isClosed_singleton isClosed_univ
    c u a' hu ha' he hs hi
  let A := shapeSection q univ {σ^2} univ
  have hA := shapeSection_locallyClosed hq univ {σ^2} univ isClosed_univ isClosed_singleton isClosed_univ
  have hP (p : AE4SSTD.Parameter) (hp : p ∈ A) :
      p.1 = q ∧ 0 < p.2.2.1 ∧ 0 < p.2.2.2 := ⟨hp.1,hp.2.1,hp.2.2.1⟩
  let u₀ := momentWidth q σ 0
  have hu₀ : 0 < u₀ := div_pos
    (sqrt_pos.mpr (SS3HeldMomentsShape.varianceFraction_pos hq (by constructor <;> norm_num))) hσ
  let Q : Set ℝ := {1/u₀}
  have hHalf := ae_half_extreme_strict w hw hkLevel q hq A hA hP Q
    isClosed_singleton.isLocallyClosed (fun d hd ↦
      (show d = 1/u₀ from hd).symm ▸ one_div_pos.mpr hu₀)
  filter_upwards [h,hHalf] with x hx hH hinj
  refine ⟨AE6Counts.existsUnique_iff_exists (hx hinj),?_⟩
  let y := expanded w x
  let L := SS3HeldShapeSd.objective y q σ
  intro p hp hm
  obtain ⟨_,r,hr,_,hface⟩ :=
    (SS3HeldShapeSd.criterion y (expanded_card_pos hw hn) hq hσ).mp ⟨p,hp,hm⟩
  have form (r : ℝ × ℝ) (hr : r ∈ SS3HeldShapeSd.domain) :
      L r = exp (AE4SSTD.logLik w (q,e r) x) :=
    congrArg exp (weighted_logLik w x _ _ _ _ (hu r hr) (ha' r hr))
  have hmem : (q,e p) ∈ A := ⟨rfl,he hp⟩
  have hm' : IsMaxOn (fun t ↦ AE4SSTD.logLik w t x) A (q,e p) := by
    intro t ht
    obtain ⟨r,hr,hEq⟩ := hs ht.2
    have hEq' : ((q,e r) : AE4SSTD.Parameter) = t := Prod.ext ht.1.symm hEq
    apply exp_le_exp.mp
    rw [← hEq', ← form r hr, ← form p hp]
    exact hm hr
  have hbound (d : ℝ) (hd : d ∈ Q) (left : Bool) :
      halfAtExtreme w hw hn q (1/d) left x ≤ exp (AE4SSTD.logLik w (q,e p) x) := by
    rw [show d = 1/u₀ from hd, one_div_one_div, ← form p hp]
    exact (hface left).trans (hm hr)
  intro left
  have H := hH hinj (q,e p) hmem hm' hbound (1/u₀) rfl left
  rw [one_div_one_div, ← form p hp] at H
  exact H

/-- Fixed-count uniqueness joined to the mean+nu+sd attainment criterion. -/
theorem heldMeanShapeSd {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts))
    (m q σ : ℝ) (hq : 2 < q) (hσ : 0 < σ) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let hw := AE11Occupied.counts_pos counts
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let L := SS3HeldMomentsShape.objective y m q σ
      let H := fun p ↦ max (SS3HeldMomentsShape.halfFace y m q σ false) (SS3HeldMomentsShape.halfFace y m q σ true) ≤ L p
      ((∃ p ∈ (Ioo (0 : ℝ) 1), IsMaxOn L (Ioo (0 : ℝ) 1) p) ↔
        BddAbove (L '' (Ioo (0 : ℝ) 1)) ∧ ∃ p ∈ (Ioo (0 : ℝ) 1), deriv L p = 0 ∧ H p) ∧
      ∀ p ∈ (Ioo (0 : ℝ) 1), IsMaxOn L (Ioo (0 : ℝ) 1) p ↔
        BddAbove (L '' (Ioo (0 : ℝ) 1)) ∧ deriv L p = 0 ∧ H p ∧
          ∀ r ∈ (Ioo (0 : ℝ) 1), deriv L r = 0 → L r ≤ L p) ∧
    (3 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      let L := SS3HeldMomentsShape.objective (expanded w x) m q σ
      (∃! p, p ∈ (Ioo (0 : ℝ) 1) ∧ IsMaxOn L (Ioo (0 : ℝ) 1) p) ↔
        (∃ p ∈ (Ioo (0 : ℝ) 1), IsMaxOn L (Ioo (0 : ℝ) 1) p)) := by
  intro n w hw
  refine ⟨?_,?_⟩
  · intro x
    dsimp only
    have hcrit := SS3HeldMomentsShape.criterion (expanded w x) m q σ hq hσ
    have hD : IsOpen (Ioo (0 : ℝ) 1) := isOpen_Ioo
    refine ⟨hcrit,stationary_winners hcrit
      (fun _ hp hm ↦ (hm.isLocalMax (hD.mem_nhds hp)).deriv_eq_zero)
      (fun _ _ hp hH ↦ hH.trans hp)⟩
  intro hkLevel
  let c := (fun p : ℝ ↦ SS3Collapse.heldMeanJoin m q (momentWidth q σ p) p)
  let u := (fun p : ℝ ↦ momentWidth q σ p)
  let a' := (fun p : ℝ ↦ p)
  have hu : ∀ p ∈ (Ioo (0 : ℝ) 1), 0 < u p := (fun p hp ↦ momentWidth_pos hq hσ hp)
  have ha' : ∀ p ∈ (Ioo (0 : ℝ) 1), a' p ∈ Ioo (0 : ℝ) 1 := (fun p hp ↦ hp)
  let e (p : ℝ) := (widths q (c p) (u p) (a' p)).2
  let D := AE1SSTD.heldNuDomain q {m} {σ^2} univ
  let decode (r : ℝ × ℝ × ℝ) : ℝ := leftFraction r.2.1 r.2.2
  have he : MapsTo e (Ioo (0 : ℝ) 1) D := by
    intro p hp
    have hU := hu p hp
    have hA := ha' p hp
    refine ⟨div_pos hA.1 hU,div_pos (sub_pos.mpr hA.2) hU,
      ?_,?_,mem_univ _⟩
    · exact mean_widths hU _ _ _
    · exact variance_momentWidth hq hσ hA _
  have hs : SurjOn e (Ioo (0 : ℝ) 1) D := by
    rintro r ⟨hl,hb,hm,hv,hk⟩
    have hl' : 0 < r.2.1 := hl
    have hb' : 0 < r.2.2 := hb
    have hU := inverseWidth_pos hl' hb'
    have hA := leftFraction_mem hl' hb'
    have hwidth := momentWidth_repr (c := r.1) hq hσ hl' hb' hv
    have hjoin := mean_repr hl' hb' hm
    refine ⟨decode r,hA,?_⟩
    dsimp only [e, decode, c, u, a']
    rw [hwidth]
    rw [hjoin]
    exact congrArg Prod.snd (widths_right q r.1 _ _ hl' hb')
  have hinv (p : ℝ) (hp : p ∈ (Ioo (0 : ℝ) 1)) : decode (e p) = p := by
    have hU := hu p hp
    dsimp only [decode, e, widths, c, u, a']
    rw [leftFraction_left hU]
  have hi : InjOn e (Ioo (0 : ℝ) 1) := fun p hp r hr h ↦
    (hinv p hp).symm.trans ((congrArg decode h).trans (hinv r hr))
  have h := fixedShape_transfer w hw hkLevel hq
    {m} {σ^2} univ isClosed_singleton isClosed_singleton isClosed_univ
    c u a' hu ha' he hs hi
  filter_upwards [h] with x hx hx'
  apply AE6Counts.existsUnique_iff_exists
  exact hx hx'


/-- Fixed-count uniqueness joined to the nu+xi attainment criterion. -/
theorem heldShapeSkew {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts))
    (q a : ℝ) (hq : 2 < q) (ha : a ∈ Ioo (0 : ℝ) 1) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let hw := AE11Occupied.counts_pos counts
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let N := expanded_card_pos hw hn
      let L := SS3HeldShapeSkew.value y q a
      (∃ p ∈ SS3HeldShapeSkew.domain, IsMaxOn L SS3HeldShapeSkew.domain p) ↔
        (∀ z, 0 ≤ TDist.exponent y z q) ∧ ∃ p ∈ SS3HeldShapeSkew.domain,
        DifferentiableAt ℝ (SS3HeldShapeSkew.logLik y q a) p ∧
        fderiv ℝ (SS3HeldShapeSkew.logLik y q a) p = 0 ∧
        ∀ z, TDist.exponent y z q = 0 →
          exp (TwoPieceStudent.collapseLogHeight y z q a 0) ≤ L p) ∧
    (3 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      let L := SS3HeldShapeSkew.value (expanded w x) q a
      ((∃! p, p ∈ SS3HeldShapeSkew.domain ∧ IsMaxOn L SS3HeldShapeSkew.domain p) ↔
        (∃ p ∈ SS3HeldShapeSkew.domain, IsMaxOn L SS3HeldShapeSkew.domain p)) ∧
      ∀ p ∈ SS3HeldShapeSkew.domain, IsMaxOn L SS3HeldShapeSkew.domain p →
        ∀ z, TDist.exponent (expanded w x) z q = 0 →
          exp (TwoPieceStudent.collapseLogHeight (expanded w x) z q a 0) < L p) ∧
    (a = 1/2 → ∀ x : Fin n → ℝ,
      let y := expanded w x
      let N := Fintype.card (Σ j, Fin (w j))
      let S := ∀ i, (TDist.multiplicity y (y i) : ℝ) < q * ((N : ℝ) - TDist.multiplicity y (y i))
      let D := SS3HeldShapeSkew.domain
      let L := SS3HeldShapeSkew.value y q a
      ((∃! p, p ∈ D ∧ IsMaxOn L D p) ↔ S) ∧ ((∃ p ∈ D, IsMaxOn L D p) ↔ S)) := by
  intro n w hw
  refine ⟨fun x ↦ SS3HeldShapeSkew.criterion (expanded w x) (expanded_card_pos hw hn) hq ha,
    ?_, ?_⟩
  swap
  · rintro rfl x
    exact unitSkew_fixedShape_unique (expanded w x) (expanded_card_pos hw hn) hq
  intro hkLevel
  let c := (fun p : ℝ × ℝ ↦ p.1)
  let u := (fun p : ℝ × ℝ ↦ p.2)
  let a' := (fun p : ℝ × ℝ ↦ a)
  have hu : ∀ p ∈ SS3HeldShapeSkew.domain, 0 < u p := (fun p hp ↦ hp.2)
  have ha' : ∀ p ∈ SS3HeldShapeSkew.domain, a' p ∈ Ioo (0 : ℝ) 1 := (fun _ _ ↦ ha)
  let e (p : ℝ × ℝ) := (widths q (c p) (u p) (a' p)).2
  let D := AE1SSTD.heldNuDomain q univ univ {(1-a)/a}
  let decode (r : ℝ × ℝ × ℝ) : ℝ × ℝ := (r.1,inverseWidth r.2.1 r.2.2)
  have he : MapsTo e SS3HeldShapeSkew.domain D := by
    intro p hp
    have hU := hu p hp
    have hA := ha' p hp
    refine ⟨div_pos hA.1 hU,div_pos (sub_pos.mpr hA.2) hU,
      mem_univ _,mem_univ _,?_⟩
    · exact ratio_widths hU ha.1 _ _
  have hs : SurjOn e SS3HeldShapeSkew.domain D := by
    rintro r ⟨hl,hb,hm,hv,hk⟩
    have hl' : 0 < r.2.1 := hl
    have hb' : 0 < r.2.2 := hb
    have hU := inverseWidth_pos hl' hb'
    have hA := leftFraction_mem hl' hb'
    have hfrac := fraction_repr (c := r.1) hl' hb' ha.1 hk
    refine ⟨decode r,⟨mem_univ _,hU⟩,?_⟩
    dsimp only [e, decode, c, u, a']
    rw [← hfrac]
    exact congrArg Prod.snd (widths_right q r.1 _ _ hl' hb')
  have hinv (p : ℝ × ℝ) (hp : p ∈ SS3HeldShapeSkew.domain) : decode (e p) = p := by
    have hU := hu p hp
    dsimp only [decode, e, widths, c, u, a']
    rw [inverseWidth_left hU]
    all_goals rfl
  have hi : InjOn e SS3HeldShapeSkew.domain := fun p hp r hr h ↦
    (hinv p hp).symm.trans ((congrArg decode h).trans (hinv r hr))
  have h := fixedShape_transfer w hw hkLevel hq
    univ univ {(1-a)/a} isClosed_univ isClosed_univ isClosed_singleton
    c u a' hu ha' he hs hi
  let A := shapeSection q univ univ {(1-a)/a}
  have hA := shapeSection_locallyClosed hq univ univ {(1-a)/a}
    isClosed_univ isClosed_univ isClosed_singleton
  have hpar (p : AE4SSTD.Parameter) (hp : p ∈ A) :
      2 < p.1 ∧ 0 < p.2.2.1 ∧ 0 < p.2.2.2 := ⟨hp.1.symm ▸ hq,hp.2.1,hp.2.2.1⟩
  have hAt := ae_all_iff.mpr (fun j : Fin n ↦ ae_atom_tie_scores w hw A hA hpar q a ha j)
  filter_upwards [h,hAt] with x hx hAtom hinj
  refine ⟨AE6Counts.existsUnique_iff_exists (hx hinj),?_⟩
  let y := expanded w x
  let L := SS3HeldShapeSkew.value y q a
  intro p hp hm z hz
  obtain ⟨_,r,hr,_,_,hface⟩ :=
    (SS3HeldShapeSkew.criterion y (expanded_card_pos hw hn) hq ha).mp ⟨p,hp,hm⟩
  have hbound : exp (TwoPieceStudent.collapseLogHeight y z q a 0) ≤ L p :=
    (hface z hz).trans (hm hr)
  have hExists : ∃ j, x j = z := by
    by_contra! h
    have hy : ∀ i, y i ≠ z := fun i ↦ h ((Fintype.equivFin _).symm i).1
    have hpos : 0 < TDist.exponent y z q := by
      have hN : (0 : ℝ) < Fintype.card (Σ i, Fin (w i)) := by
        exact_mod_cast expanded_card_pos hw hn
      simpa [TDist.exponent,TDist.multiplicity,hy] using mul_pos (show 0 < q by linarith) hN
    exact hpos.ne' hz
  obtain ⟨j,rfl⟩ := hExists
  have hchart : x ∈ atomChart j := fun _ hne he ↦ hne (hinj he)
  have form (r : ℝ × ℝ) (hr : r ∈ SS3HeldShapeSkew.domain) :
      L r = exp (AE4SSTD.logLik w (q,e r) x) :=
    congrArg exp (weighted_logLik w x _ _ _ _ (hu r hr) (ha' r hr))
  have hm' : IsMaxOn (fun t ↦ AE4SSTD.logLik w t x) A (q,e p) := by
    intro t ht
    obtain ⟨r,hr,hEq⟩ := hs ht.2
    have hEq' : ((q,e r) : AE4SSTD.Parameter) = t := Prod.ext ht.1.symm hEq
    apply exp_le_exp.mp
    rw [← hEq', ← form r hr, ← form p hp]
    exact hm hr
  apply lt_of_le_of_ne hbound
  intro heq
  have hLog : AE4SSTD.logLik w (q,e p) x = atomLog w q a j x := by
    apply exp_injective
    rw [← form p hp, ← atom_value_eq w x q a j hchart]
    exact heq.symm
  have hS := hAtom j hchart (q,e p) ⟨rfl,he hp⟩ hm' hLog
  exact collapse_three_levels hq (div_pos ha.1 (hu p hp))
    (div_pos (sub_pos.mpr ha.2) (hu p hp)) j hkLevel hinj hS


/-- Fixed-count uniqueness joined to the mean attainment criterion. -/
theorem heldMean {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts))
    (m : ℝ) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let hw := AE11Occupied.counts_pos counts
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let N := expanded_card_pos hw hn
      let L := SS3HeldMean.objective y m
      (∃ p ∈ SS3HeldMean.domain, IsMaxOn L SS3HeldMean.domain p) ↔
        BddAbove (L '' SS3HeldMean.domain) ∧ ∃ p ∈ SS3HeldMean.domain, fderiv ℝ L p = 0 ∧
        ∀ B, SS3HeldMean.boundaryValue y m B → B ≤ L p) ∧
    (4 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      let L := SS3HeldMean.objective (expanded w x) m
      0 < TDist.exponent (expanded w x) m 2 ∧
      ((∃! p, p ∈ SS3HeldMean.domain ∧ IsMaxOn L SS3HeldMean.domain p) ↔
        (∃ p ∈ SS3HeldMean.domain, IsMaxOn L SS3HeldMean.domain p)) ∧
      ∀ p ∈ SS3HeldMean.domain, IsMaxOn L SS3HeldMean.domain p →
        ∀ t : ℝ × ℝ, t ∈ (Ioi 0 ×ˢ Ioo 0 1 : Set (ℝ × ℝ)) →
          SS3Normal.normalValue (expanded w x) (t.2) (m-SS3Normal.normalHalfMoment*(1-2*t.2)*t.1) (1/t.1) < L p) := by
  intro n w hw
  refine ⟨fun x ↦ SS3HeldMean.criterion (expanded w x) (expanded_card_pos hw hn) m, ?_⟩
  intro hkLevel
  let c := (fun p : ℝ × ℝ × ℝ ↦ SS3Collapse.heldMeanJoin m p.2.1 (SS3HeldSkew.denominatorInverse p.1 p.2.1) p.2.2)
  let u := (fun p : ℝ × ℝ × ℝ ↦ SS3HeldSkew.denominatorInverse p.1 p.2.1)
  let a' := (fun p : ℝ × ℝ × ℝ ↦ p.2.2)
  have hu : ∀ p ∈ SS3HeldMean.domain, 0 < u p := (fun p hp ↦ ordinary_inverse_pos hp.1 hp.2.1)
  have ha' : ∀ p ∈ SS3HeldMean.domain, a' p ∈ Ioo (0 : ℝ) 1 := (fun p hp ↦ hp.2.2)
  let e (p : ℝ × ℝ × ℝ) := widths (p.2.1) (c p) (u p) (a' p)
  let D := AE4SSTD.domain {m} univ univ
  let decode (r : ℝ × ℝ × ℝ × ℝ) : ℝ × ℝ × ℝ := ((r.2.2.1+r.2.2.2)/sqrt r.1,r.1,leftFraction r.2.2.1 r.2.2.2)
  have he : MapsTo e SS3HeldMean.domain D := by
    intro p hp
    have hU := hu p hp
    have hA := ha' p hp
    refine ⟨hp.2.1,div_pos hA.1 hU,div_pos (sub_pos.mpr hA.2) hU,
      ?_,mem_univ _,mem_univ _⟩
    · exact mean_widths hU _ _ _
  have hs : SurjOn e SS3HeldMean.domain D := by
    rintro r ⟨hq',hl,hb,hm,hv,hk⟩
    have hl' : 0 < r.2.2.1 := hl
    have hb' : 0 < r.2.2.2 := hb
    have hU := inverseWidth_pos hl' hb'
    have hA := leftFraction_mem hl' hb'
    have hQ : 2 < r.1 := hq'
    have hjoin := mean_repr hl' hb' hm
    have hs0 : 0 < (r.2.2.1+r.2.2.2)/sqrt r.1 :=
      div_pos (add_pos hl' hb') (sqrt_pos.mpr (by linarith))
    refine ⟨decode r,⟨hs0,hQ,hA⟩,?_⟩
    dsimp only [e, decode, c, u, a']
    rw [ordinary_inverse_repr hQ hl' hb']
    rw [hjoin]
    exact (widths_right r.1 r.2.1 _ _ hl' hb').trans (by cases r; rfl)
  have hinv (p : ℝ × ℝ × ℝ) (hp : p ∈ SS3HeldMean.domain) : decode (e p) = p := by
    have hU := hu p hp
    dsimp only [decode, e, widths, c, u, a']
    rw [leftFraction_left hU]
    rw [width_sum, ordinary_scale_left hp.1 hp.2.1]
    all_goals rfl
  have hi : InjOn e SS3HeldMean.domain := fun p hp r hr h ↦
    (hinv p hp).symm.trans ((congrArg decode h).trans (hinv r hr))
  have h := movingShape_transfer w hw hkLevel
    {m} univ univ isClosed_singleton isClosed_univ isClosed_univ
    (fun p : ℝ × ℝ × ℝ ↦ p.2.1) c u a' hu ha' he hs hi
  let ND : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioo 0 1
  let Nc (t : ℝ × ℝ) := m-SS3Normal.normalHalfMoment*(1-2*t.2)*t.1
  let Nu (t : ℝ × ℝ) := 1/t.1
  let Na (t : ℝ × ℝ) := t.2
  have hNA : ∀ t ∈ ND, Na t ∈ Ioo 0 1 := by
    exact fun _ ht ↦ ht.2
  have hNu : ContinuousOn Nu ND := by
    exact continuousOn_const.div continuous_fst.continuousOn
      (fun t ht ↦ (show 0 < t.1 from ht.1).ne')
  have hNU : ∀ t ∈ ND, 0 < Nu t := by
    exact fun _ ht ↦ one_div_pos.mpr ht.1
  have hNc : ContinuousOn Nc ND := by
    unfold Nc
    fun_prop
  have hNa : ContinuousOn Na ND := by unfold Na; fun_prop
  have hND : IsOpen ND := isOpen_Ioi.prod isOpen_Ioo
  have hN := ae_normal_fraction_profiles w hw D
    (domain_locallyClosed {m} univ univ isClosed_singleton isClosed_univ isClosed_univ)
    (fun _ hp ↦ ⟨hp.1,hp.2.1,hp.2.2.1⟩) ND hND.isLocallyClosed Nc Nu Na hNc hNu hNa hNU hNA
  filter_upwards [h,hN,ae_away_from_pinned_atom w hw hn m] with x hx hNormal hP hx'
  refine ⟨hP 2 (by norm_num),?_,?_⟩
  · apply AE6Counts.existsUnique_iff_exists
    have hjoin (p : ℝ × ℝ × ℝ) (hp : p ∈ SS3HeldMean.domain) :
        c p = SS3HeldMeanSkew.join m p.2.2 p.1 p.2.1 :=
      (ordinaryWidth_join hp.1 hp.2.1 m p.2.2).symm
    refine winner_transport (e := id) (D := SS3HeldMean.domain)
      (g := fun t ↦ SS3HeldShapeSkew.value (expanded w x) t.2.1 (a' t) (c t,u t))
      (fun _ h ↦ h) (fun p hp ↦ ⟨p,hp,rfl⟩) (fun _ _ _ _ h ↦ h) ?_ ?_
    swap
    · exact fun p hp r hr hmp hmr ↦ hx hx' p r ⟨hp,hmp⟩ ⟨hr,hmr⟩
    intro p hp
    unfold SS3HeldMean.objective
    unfold SS3HeldMeanSkew.objective
    unfold SS3HeldSkew.objective
    simp only [id, ← hjoin p hp, a', u]
  · let y := expanded w x
    let L := SS3HeldMean.objective y m
    intro p hp hm t ht
    obtain ⟨_,r,hr,_,hface⟩ := (SS3HeldMean.criterion y (expanded_card_pos hw hn) m).mp ⟨p,hp,hm⟩
    have hB (t : ℝ × ℝ) (ht : t ∈ ND) : SS3Normal.normalValue y (Na t) (Nc t) (Nu t) ≤ L p :=
      (hface _ (Or.inr (Or.inl ⟨t.1,ht.1,t.2,ht.2,rfl⟩))).trans (hm hr)
    have form (r : ℝ × ℝ × ℝ) (hr : r ∈ SS3HeldMean.domain) :
        L r = exp (AE4SSTD.logLik w (e r) x) := by
      unfold L SS3HeldMean.objective SS3HeldMeanSkew.objective SS3HeldSkew.objective
      rw [ordinaryWidth_join hr.1 hr.2.1]
      exact congrArg exp (weighted_logLik w x _ _ _ _ (hu r hr) (ha' r hr))
    have hm' : IsMaxOn (fun t ↦ AE4SSTD.logLik w t x) D (e p) := by
      intro t ht
      obtain ⟨r,hr,rfl⟩ := hs ht
      apply exp_le_exp.mp
      rw [← form r hr, ← form p hp]
      exact hm hr
    have hleft := div_pos (hNA t ht).1 (hNU t ht)
    have hright := div_pos (sub_pos.mpr (hNA t ht).2) (hNU t ht)
    apply lt_of_le_of_ne (hB t ht)
    intro hef
    have hlog : exp (AE4SSTD.logLik w (e p) x) =
        SS3Normal.normalValue y (Na t) (Nc t) (Nu t) := (form p hp).symm.trans hef.symm
    have hScore := hNormal (e p) (he hp) hm'
      (fun t ht ↦ (hB t ht).trans_eq (form p hp)) t ht hlog
    exact normal_four_levels (show 2 < p.2.1 from hp.2.1)
      (div_pos (ha' p hp).1 (hu p hp)) (div_pos (sub_pos.mpr (ha' p hp).2) (hu p hp))
      hleft hright hx' hkLevel hScore



/-- Fixed-count uniqueness joined to the mean+xi attainment criterion. -/
theorem heldMeanSkew {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts))
    (m a : ℝ) (ha : a ∈ Ioo (0 : ℝ) 1) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let hw := AE11Occupied.counts_pos counts
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let N := expanded_card_pos hw hn
      let L := SS3HeldMeanSkew.objective y m a
      (∃ p ∈ SS3HeldMeanSkew.domain, IsMaxOn L SS3HeldMeanSkew.domain p) ↔
        BddAbove (L '' SS3HeldMeanSkew.domain) ∧ ∃ p ∈ SS3HeldMeanSkew.domain, fderiv ℝ L p = 0 ∧
        ∀ B, SS3HeldMeanSkew.boundaryValue y m a B → B ≤ L p) ∧
    (∀ᵐ x : Fin n → ℝ ∂volume,
      (4 ≤ n ∧ Function.Injective x ∨
        a = 1/2 ∧ ∃ i j, x i ≠ m ∧ x j ≠ m ∧ (x i-m)^2 ≠ (x j-m)^2) →
      let L := SS3HeldMeanSkew.objective (expanded w x) m a
      0 < TDist.exponent (expanded w x) m 2 ∧
      ((∃! p, p ∈ SS3HeldMeanSkew.domain ∧ IsMaxOn L SS3HeldMeanSkew.domain p) ↔
        (∃ p ∈ SS3HeldMeanSkew.domain, IsMaxOn L SS3HeldMeanSkew.domain p)) ∧
      ∀ p ∈ SS3HeldMeanSkew.domain, IsMaxOn L SS3HeldMeanSkew.domain p →
        ∀ t : ℝ, t ∈ (Ioi 0 : Set (ℝ)) →
          SS3Normal.normalValue (expanded w x) (a) (m-SS3Normal.normalHalfMoment*(1-2*a)*t) (1/t) < L p) := by
  intro n w hw
  refine ⟨fun x ↦ SS3HeldMeanSkew.criterion (expanded w x) (expanded_card_pos hw hn) m ha, ?_⟩
  let c := (fun p : ℝ × ℝ ↦ SS3Collapse.heldMeanJoin m p.2 (SS3HeldSkew.denominatorInverse p.1 p.2) a)
  let u := (fun p : ℝ × ℝ ↦ SS3HeldSkew.denominatorInverse p.1 p.2)
  let a' := (fun p : ℝ × ℝ ↦ a)
  have hu : ∀ p ∈ SS3HeldMeanSkew.domain, 0 < u p := (fun p hp ↦ ordinary_inverse_pos hp.1 hp.2)
  have ha' : ∀ p ∈ SS3HeldMeanSkew.domain, a' p ∈ Ioo (0 : ℝ) 1 := (fun _ _ ↦ ha)
  let e (p : ℝ × ℝ) := widths (p.2) (c p) (u p) (a' p)
  let D := AE4SSTD.domain {m} univ {(1-a)/a}
  let decode (r : ℝ × ℝ × ℝ × ℝ) : ℝ × ℝ := ((r.2.2.1+r.2.2.2)/sqrt r.1,r.1)
  have he : MapsTo e SS3HeldMeanSkew.domain D := by
    intro p hp
    have hU := hu p hp
    have hA := ha' p hp
    refine ⟨hp.2,div_pos hA.1 hU,div_pos (sub_pos.mpr hA.2) hU,
      ?_,mem_univ _,?_⟩
    · exact mean_widths hU _ _ _
    · exact ratio_widths hU ha.1 _ _
  have hs : SurjOn e SS3HeldMeanSkew.domain D := by
    rintro r ⟨hq',hl,hb,hm,hv,hk⟩
    have hl' : 0 < r.2.2.1 := hl
    have hb' : 0 < r.2.2.2 := hb
    have hU := inverseWidth_pos hl' hb'
    have hA := leftFraction_mem hl' hb'
    have hQ : 2 < r.1 := hq'
    have hjoin := mean_repr hl' hb' hm
    have hfrac := fraction_repr (c := r.2.1) hl' hb' ha.1 hk
    have hs0 : 0 < (r.2.2.1+r.2.2.2)/sqrt r.1 :=
      div_pos (add_pos hl' hb') (sqrt_pos.mpr (by linarith))
    refine ⟨decode r,⟨hs0,hQ⟩,?_⟩
    dsimp only [e, decode, c, u, a']
    rw [← hfrac]
    rw [ordinary_inverse_repr hQ hl' hb']
    rw [hjoin]
    exact (widths_right r.1 r.2.1 _ _ hl' hb').trans (by cases r; rfl)
  have hinv (p : ℝ × ℝ) (hp : p ∈ SS3HeldMeanSkew.domain) : decode (e p) = p := by
    have hU := hu p hp
    dsimp only [decode, e, widths, c, u, a']
    rw [width_sum, ordinary_scale_left hp.1 hp.2]
    all_goals rfl
  have hi : InjOn e SS3HeldMeanSkew.domain := fun p hp r hr h ↦
    (hinv p hp).symm.trans ((congrArg decode h).trans (hinv r hr))
  have h := movingShape_transfer_with w {m} univ {(1-a)/a}
    (mean_skew_separation w hw m a univ isClosed_univ)
    (fun p : ℝ × ℝ ↦ p.2) c u a' hu ha' he hs hi
  let ND : Set (ℝ) := Ioi 0
  let Nc (t : ℝ) := m-SS3Normal.normalHalfMoment*(1-2*a)*t
  let Nu (t : ℝ) := 1/t
  let Na (t : ℝ) := a
  have hNA : ∀ t ∈ ND, Na t ∈ Ioo 0 1 := by
    exact fun _ _ ↦ ha
  have hNu : ContinuousOn Nu ND := by
    exact continuousOn_const.div continuous_id.continuousOn
      (fun t ht ↦ (show 0 < t from ht).ne')
  have hNU : ∀ t ∈ ND, 0 < Nu t := by
    exact fun _ ht ↦ one_div_pos.mpr ht
  have hNc : ContinuousOn Nc ND := by
    unfold Nc
    fun_prop
  have hNa : ContinuousOn Na ND := by unfold Na; fun_prop
  have hND : IsOpen ND := isOpen_Ioi
  have hN := ae_normal_fraction_profiles w hw D
    (domain_locallyClosed {m} univ {(1-a)/a} isClosed_singleton isClosed_univ isClosed_singleton)
    (fun _ hp ↦ ⟨hp.1,hp.2.1,hp.2.2.1⟩) ND hND.isLocallyClosed Nc Nu Na hNc hNu hNa hNU hNA
  filter_upwards [h,hN,ae_away_from_pinned_atom w hw hn m] with x hx hNormal hP hx'
  refine ⟨hP 2 (by norm_num),?_,?_⟩
  · apply AE6Counts.existsUnique_iff_exists
    have hjoin (p : ℝ × ℝ) (hp : p ∈ SS3HeldMeanSkew.domain) :
        c p = SS3HeldMeanSkew.join m a p.1 p.2 :=
      (ordinaryWidth_join hp.1 hp.2 m a).symm
    refine winner_transport (e := id) (D := SS3HeldMeanSkew.domain)
      (g := fun t ↦ SS3HeldShapeSkew.value (expanded w x) t.2 (a' t) (c t,u t))
      (fun _ h ↦ h) (fun p hp ↦ ⟨p,hp,rfl⟩) (fun _ _ _ _ h ↦ h) ?_ ?_
    swap
    · exact fun p hp r hr hmp hmr ↦ hx hx' p r ⟨hp,hmp⟩ ⟨hr,hmr⟩
    intro p hp
    unfold SS3HeldMeanSkew.objective
    unfold SS3HeldSkew.objective
    simp only [id, ← hjoin p hp, a', u]
  · let y := expanded w x
    let L := SS3HeldMeanSkew.objective y m a
    intro p hp hm t ht
    obtain ⟨_,r,hr,_,hface⟩ := (SS3HeldMeanSkew.criterion y (expanded_card_pos hw hn) m ha).mp ⟨p,hp,hm⟩
    have hB (t : ℝ) (ht : t ∈ ND) : SS3Normal.normalValue y (Na t) (Nc t) (Nu t) ≤ L p :=
      (hface _ (Or.inr (Or.inl ⟨t,ht,rfl⟩))).trans (hm hr)
    have form (r : ℝ × ℝ) (hr : r ∈ SS3HeldMeanSkew.domain) :
        L r = exp (AE4SSTD.logLik w (e r) x) := by
      unfold L SS3HeldMeanSkew.objective SS3HeldSkew.objective
      rw [ordinaryWidth_join hr.1 hr.2]
      exact congrArg exp (weighted_logLik w x _ _ _ _ (hu r hr) (ha' r hr))
    have hm' : IsMaxOn (fun t ↦ AE4SSTD.logLik w t x) D (e p) := by
      intro t ht
      obtain ⟨r,hr,rfl⟩ := hs ht
      apply exp_le_exp.mp
      rw [← form r hr, ← form p hp]
      exact hm hr
    have hleft := div_pos (hNA t ht).1 (hNU t ht)
    have hright := div_pos (sub_pos.mpr (hNA t ht).2) (hNU t ht)
    apply lt_of_le_of_ne (hB t ht)
    intro hef
    have hlog : exp (AE4SSTD.logLik w (e p) x) =
        SS3Normal.normalValue y (Na t) (Nc t) (Nu t) := (form p hp).symm.trans hef.symm
    have hScore := hNormal (e p) (he hp) hm'
      (fun t ht ↦ (hB t ht).trans_eq (form p hp)) t ht hlog
    rcases hx' with ⟨hn4,hinj⟩ | ⟨hk,i,j,hi,hj,hij⟩
    · exact normal_four_levels (show 2 < p.2 from hp.2)
        (div_pos (ha' p hp).1 (hu p hp)) (div_pos (sub_pos.mpr (ha' p hp).2) (hu p hp))
        hleft hright hinj hn4 hScore
    · have hc : c p = m := by
        dsimp [c,SS3Collapse.heldMeanJoin,SS3Collapse.meanOffset]
        rw [hk]
        norm_num
      have hC : Nc t = m := by
        dsimp [Nc]
        rw [hk]
        norm_num
      have hs' : 1-a = a := by linarith
      change ∀ i, score p.2 (c p,a/u p,(1-a)/u p) (x i) =
        normalScore (Nc t) (a/Nu t) ((1-a)/Nu t) (x i) at hScore
      rw [hc,hC,hs'] at hScore
      exact normal_unit_skew (div_pos ha.1 (hu p hp)) hleft hi hj hij (hScore i) (hScore j)



/-- Fixed-count uniqueness joined to the sd attainment criterion. -/
theorem heldSd {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts))
    (σ : ℝ) (hσ : 0 < σ) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let hw := AE11Occupied.counts_pos counts
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let N := expanded_card_pos hw hn
      let L := SS3HeldSd.objective y σ
      (∃ p ∈ SS3HeldSd.domain, IsMaxOn L SS3HeldSd.domain p) ↔
        BddAbove (L '' SS3HeldSd.domain) ∧ ∃ p ∈ SS3HeldSd.domain, fderiv ℝ L p = 0 ∧
        ∀ B, SS3HeldSd.boundaryValue y N σ B → B ≤ L p) ∧
    (4 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      let L := SS3HeldSd.objective (expanded w x) σ
      ((∃! p, p ∈ SS3HeldSd.domain ∧ IsMaxOn L SS3HeldSd.domain p) ↔
        (∃ p ∈ SS3HeldSd.domain, IsMaxOn L SS3HeldSd.domain p)) ∧
      ∀ p ∈ SS3HeldSd.domain, IsMaxOn L SS3HeldSd.domain p →
        ∀ t : ℝ × ℝ, t ∈ (univ ×ˢ Ioo 0 1 : Set (ℝ × ℝ)) →
          SS3Normal.normalValue (expanded w x) (t.2) (t.1) (SS3Normal.normalInverseWidth σ t.2) < L p) := by
  intro n w hw
  refine ⟨fun x ↦ SS3HeldSd.criterion (expanded w x) (expanded_card_pos hw hn) hσ, ?_⟩
  intro hkLevel
  let c := (fun p : ℝ × ℝ × ℝ ↦ p.1)
  let u := (fun p : ℝ × ℝ × ℝ ↦ momentWidth p.2.1 σ p.2.2)
  let a' := (fun p : ℝ × ℝ × ℝ ↦ p.2.2)
  have hu : ∀ p ∈ SS3HeldSd.domain, 0 < u p := (fun p hp ↦ momentWidth_pos hp.2.1 hσ hp.2.2)
  have ha' : ∀ p ∈ SS3HeldSd.domain, a' p ∈ Ioo (0 : ℝ) 1 := (fun p hp ↦ hp.2.2)
  let e (p : ℝ × ℝ × ℝ) := widths (p.2.1) (c p) (u p) (a' p)
  let D := AE4SSTD.domain univ {σ^2} univ
  let decode (r : ℝ × ℝ × ℝ × ℝ) : ℝ × ℝ × ℝ := (r.2.1,r.1,leftFraction r.2.2.1 r.2.2.2)
  have he : MapsTo e SS3HeldSd.domain D := by
    intro p hp
    have hU := hu p hp
    have hA := ha' p hp
    refine ⟨hp.2.1,div_pos hA.1 hU,div_pos (sub_pos.mpr hA.2) hU,
      mem_univ _,?_,mem_univ _⟩
    · exact variance_momentWidth hp.2.1 hσ hA _
  have hs : SurjOn e SS3HeldSd.domain D := by
    rintro r ⟨hq',hl,hb,hm,hv,hk⟩
    have hl' : 0 < r.2.2.1 := hl
    have hb' : 0 < r.2.2.2 := hb
    have hU := inverseWidth_pos hl' hb'
    have hA := leftFraction_mem hl' hb'
    have hQ : 2 < r.1 := hq'
    have hwidth := momentWidth_repr (c := r.2.1) hQ hσ hl' hb' hv
    refine ⟨decode r,⟨mem_univ _,hQ,hA⟩,?_⟩
    dsimp only [e, decode, c, u, a']
    rw [hwidth]
    exact (widths_right r.1 r.2.1 _ _ hl' hb').trans (by cases r; rfl)
  have hinv (p : ℝ × ℝ × ℝ) (hp : p ∈ SS3HeldSd.domain) : decode (e p) = p := by
    have hU := hu p hp
    dsimp only [decode, e, widths, c, u, a']
    rw [leftFraction_left hU]
    all_goals rfl
  have hi : InjOn e SS3HeldSd.domain := fun p hp r hr h ↦
    (hinv p hp).symm.trans ((congrArg decode h).trans (hinv r hr))
  have h := movingShape_transfer w hw hkLevel
    univ {σ^2} univ isClosed_univ isClosed_singleton isClosed_univ
    (fun p : ℝ × ℝ × ℝ ↦ p.2.1) c u a' hu ha' he hs hi
  let ND : Set (ℝ × ℝ) := univ ×ˢ Ioo 0 1
  let Nc (t : ℝ × ℝ) := t.1
  let Nu (t : ℝ × ℝ) := SS3Normal.normalInverseWidth σ t.2
  let Na (t : ℝ × ℝ) := t.2
  have hNA : ∀ t ∈ ND, Na t ∈ Ioo 0 1 := by
    exact fun _ ht ↦ ht.2
  have hNu : ContinuousOn Nu ND := by
    exact ((normal_inverse_continuous σ).comp continuous_snd).continuousOn
  have hNU : ∀ t ∈ ND, 0 < Nu t := by
    exact fun t ht ↦ div_pos
      (sqrt_pos.mpr (SS3Normal.normalVariance_pos ⟨(hNA t ht).1.le,(hNA t ht).2.le⟩)) hσ
  have hNc : ContinuousOn Nc ND := by
    unfold Nc
    fun_prop
  have hNa : ContinuousOn Na ND := by unfold Na; fun_prop
  have hND : IsOpen ND := isOpen_univ.prod isOpen_Ioo
  have hN := ae_normal_fraction_profiles w hw D
    (domain_locallyClosed univ {σ^2} univ isClosed_univ isClosed_singleton isClosed_univ)
    (fun _ hp ↦ ⟨hp.1,hp.2.1,hp.2.2.1⟩) ND hND.isLocallyClosed Nc Nu Na hNc hNu hNa hNU hNA
  filter_upwards [h,hN] with x hx hNormal hx'
  refine ⟨AE6Counts.existsUnique_iff_exists (hx hx'),?_⟩
  let y := expanded w x
  let L := SS3HeldSd.objective y σ
  intro p hp hm t ht
  obtain ⟨_,r,hr,_,hface⟩ := (SS3HeldSd.criterion y (expanded_card_pos hw hn) hσ).mp ⟨p,hp,hm⟩
  have hB (t : ℝ × ℝ) (ht : t ∈ ND) : SS3Normal.normalValue y (Na t) (Nc t) (Nu t) ≤ L p :=
    (hface _ (Or.inr (Or.inl ⟨t.1,t.2,ht.2,rfl⟩))).trans (hm hr)
  have form (r : ℝ × ℝ × ℝ) (hr : r ∈ SS3HeldSd.domain) :
      L r = exp (AE4SSTD.logLik w (e r) x) := by
    exact congrArg exp (weighted_logLik w x _ _ _ _ (hu r hr) (ha' r hr))
  have hm' : IsMaxOn (fun t ↦ AE4SSTD.logLik w t x) D (e p) := by
    intro t ht
    obtain ⟨r,hr,rfl⟩ := hs ht
    apply exp_le_exp.mp
    rw [← form r hr, ← form p hp]
    exact hm hr
  have hleft := div_pos (hNA t ht).1 (hNU t ht)
  have hright := div_pos (sub_pos.mpr (hNA t ht).2) (hNU t ht)
  apply lt_of_le_of_ne (hB t ht)
  intro hef
  have hlog : exp (AE4SSTD.logLik w (e p) x) =
      SS3Normal.normalValue y (Na t) (Nc t) (Nu t) := (form p hp).symm.trans hef.symm
  have hScore := hNormal (e p) (he hp) hm'
    (fun t ht ↦ (hB t ht).trans_eq (form p hp)) t ht hlog
  exact normal_four_levels (show 2 < p.2.1 from hp.2.1)
    (div_pos (ha' p hp).1 (hu p hp)) (div_pos (sub_pos.mpr (ha' p hp).2) (hu p hp))
    hleft hright hx' hkLevel hScore

set_option maxHeartbeats 800000 in
/-- Fixed-count uniqueness joined to the sd+xi attainment criterion and reflected pair. -/
theorem heldSdSkew {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts))
    (σ a : ℝ) (hσ : 0 < σ) (ha : a ∈ Ioo (0 : ℝ) 1) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let hw := AE11Occupied.counts_pos counts
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let N := expanded_card_pos hw hn
      let L := SS3HeldSdSkew.objective y σ a
      (∃ p ∈ SS3HeldSdSkew.domain, IsMaxOn L SS3HeldSdSkew.domain p) ↔
        BddAbove (L '' SS3HeldSdSkew.domain) ∧ ∃ p ∈ SS3HeldSdSkew.domain, fderiv ℝ L p = 0 ∧
        ∀ B, SS3HeldSdSkew.boundaryValue y σ a B → B ≤ L p) ∧
    (4 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      let L := SS3HeldSdSkew.objective (expanded w x) σ a
      ((∃! p, p ∈ SS3HeldSdSkew.domain ∧ IsMaxOn L SS3HeldSdSkew.domain p) ↔
        (∃ p ∈ SS3HeldSdSkew.domain, IsMaxOn L SS3HeldSdSkew.domain p)) ∧
      ∀ p ∈ SS3HeldSdSkew.domain, IsMaxOn L SS3HeldSdSkew.domain p →
        (∀ c, SS3Normal.normalValue (expanded w x) a c (SS3Normal.normalInverseWidth σ a) < L p) ∧
        (∀ z, TDist.exponent (expanded w x) z 2 = 0 →
          SS3Collapse.freeMeanHeight (expanded w x) z 2 a < L p)) ∧
    (∃ m q : ℝ, m ≠ 0 ∧ 2 < q ∧
      IsMaxOn (SS3HeldSdSkew.objective ![-100,100] 1 (1/2))
        SS3HeldSdSkew.domain (m,q) ∧
      IsMaxOn (SS3HeldSdSkew.objective ![-100,100] 1 (1/2))
        SS3HeldSdSkew.domain (-m,q)) ∧
    (∀ᶠ h in 𝓝 (100 : ℝ), ∀ b : ℝ,
      let L := SS3HeldSdSkew.objective ![b-σ*h,b+σ*h] σ (1/2)
      ∃ m q : ℝ, m ≠ 0 ∧ 2 < q ∧
        IsMaxOn L SS3HeldSdSkew.domain (b+σ*m,q) ∧
        IsMaxOn L SS3HeldSdSkew.domain (b-σ*m,q)) := by
  intro n w hw
  refine ⟨fun x ↦ SS3HeldSdSkew.criterion (expanded w x) (expanded_card_pos hw hn) hσ ha,
    ?_, unitSkew_sd_witness, ?_⟩
  swap
  · filter_upwards [pair_open_width_ties] with h hh b
    obtain ⟨m,q,hm,hq,hPlus,hMinus⟩ := hh (b/σ)
    have go (c : ℝ) (hmax : IsMaxOn
        (fun p : ℝ × ℝ ↦ exp (TDist.stdLogLik ![b/σ-h,b/σ+h] p.1 p.2 1))
          SS3HeldSdSkew.domain (c/σ,q)) :
        IsMaxOn (SS3HeldSdSkew.objective ![b-σ*h,b+σ*h] σ (1/2))
          SS3HeldSdSkew.domain (c,q) := by
      rintro ⟨d,v⟩ hv
      have hv' : 2 < v := hv.2
      change SS3HeldSdSkew.objective _ _ _ (d,v) ≤ SS3HeldSdSkew.objective _ _ _ (c,q)
      rw [unitSkew_std _ hσ hv', unitSkew_std _ hσ hq, exp_le_exp,
        pair_std_rescale _ _ _ hσ hv', pair_std_rescale _ _ _ hσ hq, sub_le_sub_iff_right]
      exact exp_le_exp.mp (@hmax (d/σ,v) (show (d/σ,v) ∈ SS3HeldSdSkew.domain from ⟨mem_univ _,hv'⟩))
    have hplus : (b+σ*m)/σ = b/σ+m := by field_simp <;> ring
    have hminus : (b-σ*m)/σ = b/σ-m := by field_simp <;> ring
    exact ⟨m,q,hm,hq,go _ (by rwa [hplus]),go _ (by rwa [hminus])⟩
  intro hkLevel
  let c := (fun p : ℝ × ℝ ↦ p.1)
  let u := (fun p : ℝ × ℝ ↦ momentWidth p.2 σ a)
  let a' := (fun p : ℝ × ℝ ↦ a)
  have hu : ∀ p ∈ SS3HeldSdSkew.domain, 0 < u p := (fun p hp ↦ momentWidth_pos hp.2 hσ ha)
  have ha' : ∀ p ∈ SS3HeldSdSkew.domain, a' p ∈ Ioo (0 : ℝ) 1 := (fun _ _ ↦ ha)
  let e (p : ℝ × ℝ) := widths (p.2) (c p) (u p) (a' p)
  let D := AE4SSTD.domain univ {σ^2} {(1-a)/a}
  let decode (r : ℝ × ℝ × ℝ × ℝ) : ℝ × ℝ := (r.2.1,r.1)
  have he : MapsTo e SS3HeldSdSkew.domain D := by
    intro p hp
    have hU := hu p hp
    have hA := ha' p hp
    refine ⟨hp.2,div_pos hA.1 hU,div_pos (sub_pos.mpr hA.2) hU,
      mem_univ _,?_,?_⟩
    · exact variance_momentWidth hp.2 hσ hA _
    · exact ratio_widths hU ha.1 _ _
  have hs : SurjOn e SS3HeldSdSkew.domain D := by
    rintro r ⟨hq',hl,hb,hm,hv,hk⟩
    have hl' : 0 < r.2.2.1 := hl
    have hb' : 0 < r.2.2.2 := hb
    have hU := inverseWidth_pos hl' hb'
    have hA := leftFraction_mem hl' hb'
    have hQ : 2 < r.1 := hq'
    have hwidth := momentWidth_repr (c := r.2.1) hQ hσ hl' hb' hv
    have hfrac := fraction_repr (c := r.2.1) hl' hb' ha.1 hk
    refine ⟨decode r,⟨mem_univ _,hQ⟩,?_⟩
    dsimp only [e, decode, c, u, a']
    rw [← hfrac]
    rw [hwidth]
    exact (widths_right r.1 r.2.1 _ _ hl' hb').trans (by cases r; rfl)
  have hinv (p : ℝ × ℝ) (hp : p ∈ SS3HeldSdSkew.domain) : decode (e p) = p := by
    have hU := hu p hp
    dsimp only [decode, e, widths, c, u, a']
    all_goals rfl
  have hi : InjOn e SS3HeldSdSkew.domain := fun p hp r hr h ↦
    (hinv p hp).symm.trans ((congrArg decode h).trans (hinv r hr))
  have h := movingShape_transfer w hw hkLevel
    univ {σ^2} {(1-a)/a} isClosed_univ isClosed_singleton isClosed_singleton
    (fun p : ℝ × ℝ ↦ p.2) c u a' hu ha' he hs hi
  let U := SS3Normal.normalInverseWidth σ a
  have hU : 0 < U := div_pos
    (sqrt_pos.mpr (SS3Normal.normalVariance_pos ⟨ha.1.le,ha.2.le⟩)) hσ
  have hN := ae_normal_profile_scores w hw D
    (domain_locallyClosed univ {σ^2} {(1-a)/a} isClosed_univ isClosed_singleton isClosed_singleton)
    (fun _ hp ↦ ⟨hp.1,hp.2.1,hp.2.2.1⟩)
    (univ : Set ℝ) isOpen_univ.isLocallyClosed id (fun _ ↦ a/U) (fun _ ↦ (1-a)/U)
    continuous_id.continuousOn continuous_const.continuousOn continuous_const.continuousOn
    (fun _ _ ↦ ⟨div_pos ha.1 hU,div_pos (sub_pos.mpr ha.2) hU⟩)
  have hAtoms := ae_all_iff.mpr (fun j : Fin n ↦ ae_atom_tie_scores w hw D
    (domain_locallyClosed univ {σ^2} {(1-a)/a} isClosed_univ isClosed_singleton isClosed_singleton)
    (fun _ hp ↦ ⟨hp.1,hp.2.1,hp.2.2.1⟩) 2 a ha j)
  filter_upwards [h,hN,hAtoms] with x hx hNormal hAt hinj
  refine ⟨AE6Counts.existsUnique_iff_exists (hx hinj),?_⟩
  let y := expanded w x
  let L := SS3HeldSdSkew.objective y σ a
  intro p hp hm
  obtain ⟨_,r,hr,_,hface⟩ := (SS3HeldSdSkew.criterion y (expanded_card_pos hw hn) hσ ha).mp
    ⟨p,hp,hm⟩
  have hB (c : ℝ) : SS3Normal.normalValue y a c U ≤ L p :=
    (hface _ (Or.inr (Or.inl ⟨c,rfl⟩))).trans (hm hr)
  have form (r : ℝ × ℝ) (hr : r ∈ SS3HeldSdSkew.domain) :
      L r = exp (AE4SSTD.logLik w (e r) x) :=
    congrArg exp (weighted_logLik w x _ _ _ _ (hu r hr) (ha' r hr))
  have hm' : IsMaxOn (fun t ↦ AE4SSTD.logLik w t x) D (e p) := by
    intro t ht
    obtain ⟨r,hr,rfl⟩ := hs ht
    apply exp_le_exp.mp
    rw [← form r hr, ← form p hp]
    exact hm hr
  have hb' (c : ℝ) : normalLogLik w c (a/U) ((1-a)/U) x ≤ AE4SSTD.logLik w (e p) x := by
    apply exp_le_exp.mp
    rw [← form p hp, ← normal_value_eq w x c U a hU]
    exact hB c
  constructor
  · intro c₀
    apply lt_of_le_of_ne (hB c₀)
    intro hef
    have hLog : AE4SSTD.logLik w (e p) x = normalLogLik w c₀ (a/U) ((1-a)/U) x := by
      apply exp_injective
      rw [← form p hp, ← normal_value_eq w x c₀ U a hU]
      exact hef.symm
    have hScore := hNormal (e p) (he hp) hm' (fun c _ ↦ hb' c) c₀ (mem_univ _) hLog
    exact normal_four_levels (show 2 < p.2 from hp.2)
      (div_pos ha.1 (hu p hp)) (div_pos (sub_pos.mpr ha.2) (hu p hp))
      (div_pos ha.1 hU) (div_pos (sub_pos.mpr ha.2) hU) hinj hkLevel hScore
  · intro z hcrit
    have hbound : SS3Collapse.freeMeanHeight y z 2 a ≤ L p :=
      (hface _ (Or.inr (Or.inr ⟨z,hcrit,rfl⟩))).trans (hm hr)
    have hz : ∃ j, x j = z := by
      by_contra! h
      have hy : ∀ i, y i ≠ z := fun i ↦ h ((Fintype.equivFin _).symm i).1
      have hpos : 0 < TDist.exponent y z 2 := by
        have hN : (0 : ℝ) < Fintype.card (Σ i, Fin (w i)) := by
          exact_mod_cast expanded_card_pos hw hn
        simpa [TDist.exponent,TDist.multiplicity,hy] using mul_pos (by norm_num : (0:ℝ)<2) hN
      exact hpos.ne' hcrit
    obtain ⟨j,rfl⟩ := hz
    have hchart : x ∈ atomChart j := fun _ hne he ↦ hne (hinj he)
    apply lt_of_le_of_ne hbound
    intro heq
    have hlog : AE4SSTD.logLik w (e p) x = atomLog w 2 a j x := by
      apply exp_injective
      rw [← form p hp, ← atom_value_eq w x 2 a j hchart, ← collapse_value_eq y (x j) 2 a ha]
      exact heq.symm
    have hScore := hAt j hchart (e p) (he hp) hm' hlog
    have hq : 2 < p.2 := hp.2
    exact collapse_four_levels hq (by norm_num : (0:ℝ)<2+1) (by linarith)
      (div_pos ha.1 (hu p hp)) (div_pos (sub_pos.mpr ha.2) (hu p hp)) rfl hkLevel hinj hScore

/-- Fixed-count uniqueness joined to the mean+sd attainment criterion. -/
theorem heldMeanSd {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts))
    (m σ : ℝ) (hσ : 0 < σ) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let hw := AE11Occupied.counts_pos counts
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let L := SS3HeldMoments.objectiveChart y m σ
      (∃ p ∈ SS3HeldMoments.domain, IsMaxOn L SS3HeldMoments.domain p) ↔
        BddAbove (L '' SS3HeldMoments.domain) ∧ ∃ p ∈ SS3HeldMoments.domain, fderiv ℝ L p = 0 ∧
        ∀ B, SS3HeldMoments.boundaryValue y m σ B → B ≤ L p) ∧
    (4 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      let L := SS3HeldMoments.objectiveChart (expanded w x) m σ
      0 < TDist.exponent (expanded w x) m 2 ∧
      ((∃! p, p ∈ SS3HeldMoments.domain ∧ IsMaxOn L SS3HeldMoments.domain p) ↔
        (∃ p ∈ SS3HeldMoments.domain, IsMaxOn L SS3HeldMoments.domain p)) ∧
      ∀ p ∈ SS3HeldMoments.domain, IsMaxOn L SS3HeldMoments.domain p →
        ∀ t : ℝ, t ∈ (Ioo 0 1 : Set (ℝ)) →
          SS3Normal.normalValue (expanded w x) (t) (SS3HeldMoments.normalJoin m σ t) (SS3Normal.normalInverseWidth σ t) < L p) := by
  intro n w hw
  refine ⟨fun x ↦ SS3HeldMoments.criterion (expanded w x) m σ hσ, ?_⟩
  intro hkLevel
  let c := (fun p : ℝ × ℝ ↦ SS3Collapse.heldMeanJoin m p.1 (momentWidth p.1 σ p.2) p.2)
  let u := (fun p : ℝ × ℝ ↦ momentWidth p.1 σ p.2)
  let a' := (fun p : ℝ × ℝ ↦ p.2)
  have hu : ∀ p ∈ SS3HeldMoments.domain, 0 < u p := (fun p hp ↦ momentWidth_pos hp.1 hσ hp.2)
  have ha' : ∀ p ∈ SS3HeldMoments.domain, a' p ∈ Ioo (0 : ℝ) 1 := (fun p hp ↦ hp.2)
  let e (p : ℝ × ℝ) := widths (p.1) (c p) (u p) (a' p)
  let D := AE4SSTD.domain {m} {σ^2} univ
  let decode (r : ℝ × ℝ × ℝ × ℝ) : ℝ × ℝ := (r.1,leftFraction r.2.2.1 r.2.2.2)
  have he : MapsTo e SS3HeldMoments.domain D := by
    intro p hp
    have hU := hu p hp
    have hA := ha' p hp
    refine ⟨hp.1,div_pos hA.1 hU,div_pos (sub_pos.mpr hA.2) hU,
      ?_,?_,mem_univ _⟩
    · exact mean_widths hU _ _ _
    · exact variance_momentWidth hp.1 hσ hA _
  have hs : SurjOn e SS3HeldMoments.domain D := by
    rintro r ⟨hq',hl,hb,hm,hv,hk⟩
    have hl' : 0 < r.2.2.1 := hl
    have hb' : 0 < r.2.2.2 := hb
    have hU := inverseWidth_pos hl' hb'
    have hA := leftFraction_mem hl' hb'
    have hQ : 2 < r.1 := hq'
    have hwidth := momentWidth_repr (c := r.2.1) hQ hσ hl' hb' hv
    have hjoin := mean_repr hl' hb' hm
    refine ⟨decode r,⟨hQ,hA⟩,?_⟩
    dsimp only [e, decode, c, u, a']
    rw [hwidth]
    rw [hjoin]
    exact (widths_right r.1 r.2.1 _ _ hl' hb').trans (by cases r; rfl)
  have hinv (p : ℝ × ℝ) (hp : p ∈ SS3HeldMoments.domain) : decode (e p) = p := by
    have hU := hu p hp
    dsimp only [decode, e, widths, c, u, a']
    rw [leftFraction_left hU]
    all_goals rfl
  have hi : InjOn e SS3HeldMoments.domain := fun p hp r hr h ↦
    (hinv p hp).symm.trans ((congrArg decode h).trans (hinv r hr))
  have h := movingShape_transfer w hw hkLevel
    {m} {σ^2} univ isClosed_singleton isClosed_singleton isClosed_univ
    (fun p : ℝ × ℝ ↦ p.1) c u a' hu ha' he hs hi
  let ND : Set (ℝ) := Ioo 0 1
  let Nc (t : ℝ) := SS3HeldMoments.normalJoin m σ t
  let Nu (t : ℝ) := SS3Normal.normalInverseWidth σ t
  let Na (t : ℝ) := t
  have hNA : ∀ t ∈ ND, Na t ∈ Ioo 0 1 := by
    exact fun _ ht ↦ ht
  have hNu : ContinuousOn Nu ND := by
    exact (normal_inverse_continuous σ).continuousOn
  have hNU : ∀ t ∈ ND, 0 < Nu t := by
    exact fun t ht ↦ div_pos
      (sqrt_pos.mpr (SS3Normal.normalVariance_pos ⟨(hNA t ht).1.le,(hNA t ht).2.le⟩)) hσ
  have hNc : ContinuousOn Nc ND := by
    unfold Nc SS3HeldMoments.normalJoin
    exact continuousOn_const.sub ((by fun_prop : ContinuousOn
      (fun t : ℝ ↦ SS3Normal.normalHalfMoment*(1-2*t)) ND).div hNu
      (fun t ht ↦ (hNU t ht).ne'))
  have hNa : ContinuousOn Na ND := by unfold Na; fun_prop
  have hND : IsOpen ND := isOpen_Ioo
  have hN := ae_normal_fraction_profiles w hw D
    (domain_locallyClosed {m} {σ^2} univ isClosed_singleton isClosed_singleton isClosed_univ)
    (fun _ hp ↦ ⟨hp.1,hp.2.1,hp.2.2.1⟩) ND hND.isLocallyClosed Nc Nu Na hNc hNu hNa hNU hNA
  filter_upwards [h,hN,ae_away_from_pinned_atom w hw hn m] with x hx hNormal hP hx'
  refine ⟨hP 2 (by norm_num),AE6Counts.existsUnique_iff_exists (hx hx'),?_⟩
  let y := expanded w x
  let L := SS3HeldMoments.objectiveChart y m σ
  intro p hp hm t ht
  obtain ⟨_,r,hr,_,hface⟩ := (SS3HeldMoments.criterion y m σ hσ).mp ⟨p,hp,hm⟩
  have hB (t : ℝ) (ht : t ∈ ND) : SS3Normal.normalValue y (Na t) (Nc t) (Nu t) ≤ L p :=
    (hface _ (Or.inr (Or.inl ⟨t,ht,rfl⟩))).trans (hm hr)
  have form (r : ℝ × ℝ) (hr : r ∈ SS3HeldMoments.domain) :
      L r = exp (AE4SSTD.logLik w (e r) x) := by
    exact congrArg exp (weighted_logLik w x _ _ _ _ (hu r hr) (ha' r hr))
  have hm' : IsMaxOn (fun t ↦ AE4SSTD.logLik w t x) D (e p) := by
    intro t ht
    obtain ⟨r,hr,rfl⟩ := hs ht
    apply exp_le_exp.mp
    rw [← form r hr, ← form p hp]
    exact hm hr
  have hleft := div_pos (hNA t ht).1 (hNU t ht)
  have hright := div_pos (sub_pos.mpr (hNA t ht).2) (hNU t ht)
  apply lt_of_le_of_ne (hB t ht)
  intro hef
  have hlog : exp (AE4SSTD.logLik w (e p) x) =
      SS3Normal.normalValue y (Na t) (Nc t) (Nu t) := (form p hp).symm.trans hef.symm
  have hScore := hNormal (e p) (he hp) hm'
    (fun t ht ↦ (hB t ht).trans_eq (form p hp)) t ht hlog
  exact normal_four_levels (show 2 < p.1 from hp.1)
    (div_pos (ha' p hp).1 (hu p hp)) (div_pos (sub_pos.mpr (ha' p hp).2) (hu p hp))
    hleft hright hx' hkLevel hScore



/-- Fixed-count uniqueness joined to the mean+sd+xi attainment criterion. -/
theorem heldMeanSdSkew {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts))
    (m σ a : ℝ) (hσ : 0 < σ) (ha : a ∈ Ioo (0 : ℝ) 1) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let hw := AE11Occupied.counts_pos counts
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let L := (fun q ↦ SS3HeldMomentsShape.objective y m q σ a)
      (∃ p ∈ SS3HeldMomentsSkew.shapeDomain, IsMaxOn L SS3HeldMomentsSkew.shapeDomain p) ↔
        BddAbove (L '' SS3HeldMomentsSkew.shapeDomain) ∧ ∃ p ∈ SS3HeldMomentsSkew.shapeDomain, deriv L p = 0 ∧
        max (SS3HeldMomentsSkew.lowerFace y m a) (SS3HeldMomentsSkew.normalFace y m σ a) ≤ L p) ∧
    (∀ᵐ x : Fin n → ℝ ∂volume,
      (4 ≤ n ∧ Function.Injective x ∨
        a = 1/2 ∧ ∃ i j, x i ≠ m ∧ x j ≠ m ∧ (x i-m)^2 ≠ (x j-m)^2) →
      let L := (fun q ↦ SS3HeldMomentsShape.objective (expanded w x) m q σ a)
      0 < TDist.exponent (expanded w x) m 2 ∧
      ((∃! p, p ∈ SS3HeldMomentsSkew.shapeDomain ∧ IsMaxOn L SS3HeldMomentsSkew.shapeDomain p) ↔
        (∃ p ∈ SS3HeldMomentsSkew.shapeDomain, IsMaxOn L SS3HeldMomentsSkew.shapeDomain p)) ∧
      ∀ p ∈ SS3HeldMomentsSkew.shapeDomain, IsMaxOn L SS3HeldMomentsSkew.shapeDomain p →
        SS3HeldMomentsSkew.normalFace (expanded w x) m σ a < L p) := by
  intro n w hw
  refine ⟨fun x ↦ SS3HeldMomentsSkew.criterion (expanded w x) m σ a hσ ha, ?_⟩
  let c := (fun p : ℝ ↦ SS3Collapse.heldMeanJoin m p (momentWidth p σ a) a)
  let u := (fun p : ℝ ↦ momentWidth p σ a)
  let a' := (fun p : ℝ ↦ a)
  have hu : ∀ p ∈ SS3HeldMomentsSkew.shapeDomain, 0 < u p := (fun p hp ↦ momentWidth_pos hp hσ ha)
  have ha' : ∀ p ∈ SS3HeldMomentsSkew.shapeDomain, a' p ∈ Ioo (0 : ℝ) 1 := (fun _ _ ↦ ha)
  let e (p : ℝ) := widths (p) (c p) (u p) (a' p)
  let D := AE4SSTD.domain {m} {σ^2} {(1-a)/a}
  let decode (r : ℝ × ℝ × ℝ × ℝ) : ℝ := r.1
  have he : MapsTo e SS3HeldMomentsSkew.shapeDomain D := by
    intro p hp
    have hU := hu p hp
    have hA := ha' p hp
    refine ⟨hp,div_pos hA.1 hU,div_pos (sub_pos.mpr hA.2) hU,
      ?_,?_,?_⟩
    · exact mean_widths hU _ _ _
    · exact variance_momentWidth hp hσ hA _
    · exact ratio_widths hU ha.1 _ _
  have hs : SurjOn e SS3HeldMomentsSkew.shapeDomain D := by
    rintro r ⟨hq',hl,hb,hm,hv,hk⟩
    have hl' : 0 < r.2.2.1 := hl
    have hb' : 0 < r.2.2.2 := hb
    have hU := inverseWidth_pos hl' hb'
    have hA := leftFraction_mem hl' hb'
    have hQ : 2 < r.1 := hq'
    have hwidth := momentWidth_repr (c := r.2.1) hQ hσ hl' hb' hv
    have hjoin := mean_repr hl' hb' hm
    have hfrac := fraction_repr (c := r.2.1) hl' hb' ha.1 hk
    refine ⟨decode r,hQ,?_⟩
    dsimp only [e, decode, c, u, a']
    rw [← hfrac]
    rw [hwidth]
    rw [hjoin]
    exact (widths_right r.1 r.2.1 _ _ hl' hb').trans (by cases r; rfl)
  have hinv (p : ℝ) (hp : p ∈ SS3HeldMomentsSkew.shapeDomain) : decode (e p) = p := by
    have hU := hu p hp
    rfl
  have hi : InjOn e SS3HeldMomentsSkew.shapeDomain := fun p hp r hr h ↦
    (hinv p hp).symm.trans ((congrArg decode h).trans (hinv r hr))
  have h := movingShape_transfer_with w {m} {σ^2} {(1-a)/a}
    (mean_skew_separation w hw m a {σ^2} isClosed_singleton)
    (fun p : ℝ ↦ p) c u a' hu ha' he hs hi
  let U := SS3Normal.normalInverseWidth σ a
  let C := m - SS3Normal.normalHalfMoment*(1-2*a)/U
  have hU : 0 < U := div_pos
    (sqrt_pos.mpr (SS3Normal.normalVariance_pos ⟨ha.1.le,ha.2.le⟩)) hσ
  have hN := ae_normal_tie_scores w hw D
    (domain_locallyClosed {m} {σ^2} {(1-a)/a} isClosed_singleton isClosed_singleton isClosed_singleton)
    (fun _ hp ↦ ⟨hp.1,hp.2.1,hp.2.2.1⟩) C (a/U) ((1-a)/U)
  filter_upwards [h, hN, ae_away_from_pinned_atom w hw hn m] with x hx hNormal hP hx'
  refine ⟨hP 2 (by norm_num), AE6Counts.existsUnique_iff_exists (hx hx'), ?_⟩
  let y := expanded w x
  let L := fun p ↦ SS3HeldMomentsShape.objective y m p σ a
  intro p hp hm
  obtain ⟨_,r,hr,_,hface⟩ :=
    (SS3HeldMomentsSkew.criterion y m σ a hσ ha).mp ⟨p,hp,hm⟩
  have hB : SS3HeldMomentsSkew.normalFace y m σ a ≤ L p :=
    ((le_max_right _ _).trans hface).trans (hm hr)
  apply lt_of_le_of_ne hB
  intro hef
  have form (r : ℝ) (hr : r ∈ SS3HeldMomentsSkew.shapeDomain) :
      L r = exp (AE4SSTD.logLik w (e r) x) :=
    congrArg exp (weighted_logLik w x _ _ _ _ (hu r hr) (ha' r hr))
  have hm' : IsMaxOn (fun t ↦ AE4SSTD.logLik w t x) D (e p) := by
    intro t ht
    obtain ⟨r,hr,rfl⟩ := hs ht
    apply exp_le_exp.mp
    rw [← form r hr, ← form p hp]
    exact hm hr
  have hLog : AE4SSTD.logLik w (e p) x = normalLogLik w C (a/U) ((1-a)/U) x := by
    apply exp_injective
    rw [← form p hp, ← normal_value_eq w x C U a hU]
    exact hef.symm
  have hScore := hNormal (e p) (he hp) hm' hLog
  have hleft := div_pos ha.1 hU
  have hright := div_pos (sub_pos.mpr ha.2) hU
  rcases hx' with ⟨hn4,hinj⟩ | ⟨hk,i,j,hi,hj,hij⟩
  · exact normal_four_levels (show 2 < p from hp)
      (div_pos ha.1 (hu p hp)) (div_pos (sub_pos.mpr ha.2) (hu p hp)) hleft hright
      hinj hn4 hScore
  · have hc : c p = m := by
      dsimp [c,SS3Collapse.heldMeanJoin,SS3Collapse.meanOffset]
      rw [hk]
      norm_num
    have hC : C = m := by
      dsimp [C]
      rw [hk]
      norm_num
    have hs' : 1-a = a := by linarith
    change ∀ i, score p (c p,a/u p,(1-a)/u p) (x i) = normalScore C (a/U) ((1-a)/U) (x i)
      at hScore
    rw [hc,hC,hs'] at hScore
    exact normal_unit_skew (div_pos ha.1 (hu p hp)) hleft hi hj hij (hScore i) (hScore j)

/-- With mean, shape and skew held, the finite root comparison gives the
whole maximizing set. On each fixed-count stratum with three occupied
levels the set has at most one element almost everywhere. The outward
criterion includes the symmetric case. -/
theorem heldMeanShapeSkew {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts))
    (m q a : ℝ) (hq : 2 < q) (ha : a ∈ Ioo (0 : ℝ) 1) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let hw := AE11Occupied.counts_pos counts
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let e := TwoPieceStudent.halfMoment q * (1-2*a)
      let f := TwoPieceStudent.logAlongAtom y m q a e
      let E := TDist.exponent y m q
      let C := TwoPieceStudent.collapseLogHeight y m q a e
      let R := {u : ℝ | 0 < u ∧ TwoPieceStudent.scaleScore y m q a e u = 0}
      R.Finite ∧
        {u ∈ Ioi 0 | IsMaxOn f (Ioi 0) u} =
          {u ∈ R | (0 < E ∨ E = 0 ∧ C ≤ f u) ∧ ∀ v ∈ R, f v ≤ f u} ∧
        ((∀ i, 0 ≤ (x i-m)*e) →
          ((∃! u, 0 < u ∧ IsMaxOn f (Ioi 0) u) ↔ 0 < E) ∧
            (E ≤ 0 → ∀ u > 0, ¬ IsMaxOn f (Ioi 0) u))) ∧
    (3 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      let y := expanded w x
      let e := TwoPieceStudent.halfMoment q * (1-2*a)
      let f := TwoPieceStudent.logAlongAtom y m q a e
      let E := TDist.exponent y m q
      let C := TwoPieceStudent.collapseLogHeight y m q a e
      let R := {u : ℝ | 0 < u ∧ TwoPieceStudent.scaleScore y m q a e u = 0}
      0 < E ∧ ((∃! u, 0 < u ∧ IsMaxOn f (Ioi 0) u) ↔
        ∃ u ∈ R, 0 < E ∨ E = 0 ∧ C ≤ f u)) := by
  intro n w hw
  have hy := expanded_card_pos hw hn
  constructor
  · intro x
    have h := TwoPiece2Student.heldMeanShapeSkew hy (expanded w x) m q a hq ha
    dsimp only at h ⊢
    refine ⟨h.2.2.2.2.2.2.1,h.2.2.2.2.2.2.2,?_⟩
    intro hout
    have hOut := TwoPiece2Student.heldMeanShapeSkew_outward hy (expanded w x) m q a hq ha
      (fun i ↦ hout ((Fintype.equivFin (Σ j, Fin (w j))).symm i).1)
    refine ⟨hOut.1,?_⟩
    intro he u hu hm
    have hu' : u < u+1 := by linarith
    exact ((hOut.2.1 he) hu (hu.trans hu') hu').not_ge (hm (hu.trans hu'))
  · intro hn3
    filter_upwards [AE1SSTD.held_nu_with_holds_ae_unique w hw hq hn3 {m} univ {(1-a)/a}
      isClosed_singleton isClosed_univ isClosed_singleton,
      ae_away_from_pinned_atom w hw hn m] with x hx hP hinj
    refine ⟨hP q (by linarith), ?_⟩
    have h := TwoPiece2Student.heldMeanShapeSkew hy (expanded w x) m q a hq ha
    dsimp only at h ⊢
    rw [← h.2.2.2.2.2.1]
    refine AE6Counts.existsUnique_iff_exists ?_
    obtain ⟨he,hs,hi⟩ := scaleChart_bij (m := m) (q := q) ha
    let k := (∑ i, (w i : ℝ)) * TwoPieceStudent.logPeak q
    refine winner_transport (g := fun p ↦ k + AE1SSTD.fixedShapeLogLik w q p x)
      he hs hi ?_ ?_
    · intro u hu
      have hu' : 0 < u := hu
      change TwoPieceStudent.logAlongAtom (expanded w x) m q a _ u =
        AE4SSTD.logLik w (widths q (SS3Collapse.heldMeanJoin m q u a) u a) x
      rw [← weighted_logLik w x _ _ _ _ hu' ha]
      unfold TwoPieceStudent.logAlongAtom SS3HeldShapeSkew.logLik SS3HeldShapeSkew.loss
      congr 1
      congr 1
      apply Finset.sum_congr rfl
      intro i _
      rw [show ((expanded w x i - SS3Collapse.heldMeanJoin m q u a) * u) =
        (expanded w x i-m)*u + TwoPieceStudent.halfMoment q*(1-2*a) by
        unfold SS3Collapse.heldMeanJoin SS3Collapse.meanOffset
        field_simp
        ring]
    · intro p hp r hr hmp hmr
      exact hx hinj p hp r hr
        (fun _ hz ↦ (add_le_add_iff_left k).mp (hmp hz))
        (fun _ hz ↦ (add_le_add_iff_left k).mp (hmr hz))

end

end UnivariateML.AE12SSTD

end
