module

public import UnivariateML.Generic.AE7Envelope
public import UnivariateML.Family.Student2LocationScore
public import UnivariateML.Family.Student2LocationScaleHeldDf
public import UnivariateML.Family.Student2Free
public import UnivariateML.Family.Student2WidthWitness
public import UnivariateML.Family.Student2Half
public import UnivariateML.Family.Student2FixedMeanSd
public import Mathlib.MeasureTheory.Group.Prod

import Mathlib.Tactic
import Mathlib.Analysis.Real.Pi.Bounds
import Mathlib.Analysis.Complex.CauchyIntegral
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic

set_option linter.style.header false

/-! Weighted spatial scores for Student fits. -/

@[expose] public section

open Set MeasureTheory Real Filter Topology
open UnivariateML.Student2LocationScore

namespace UnivariateML.AE7Student

noncomputable section

variable {n : ℕ}

/-- Physical sample obtained by repeating each coordinate according to its count. -/
def expanded (w : Fin n → ℕ) (x : Fin n → ℝ) :
    Fin (Fintype.card (Σ i, Fin (w i))) → ℝ :=
  fun j ↦ x ((Fintype.equivFin (Σ i, Fin (w i))).symm j).1

private theorem sum_expanded (w : Fin n → ℕ) (x : Fin n → ℝ) (f : ℝ → ℝ) :
    ∑ j, f (expanded w x j) = ∑ i, (w i : ℝ) * f (x i) := by
  classical
  calc
    _ = ∑ j : Σ i, Fin (w i), f (x j.1) :=
      (Fintype.sum_equiv (Fintype.equivFin _) _ _ (fun j ↦ by
        simp [expanded])).symm
    _ = _ := by rw [Fintype.sum_sigma]; simp

private theorem chart_regular {P : Type*} [TopologicalSpace P] {D : Set P}
    {m v s : P → ℝ} (hm : Continuous m) (hv : Continuous v) (hs : Continuous s)
    (hvpos : ∀ p ∈ D, 0 < v p) (hspos : ∀ p ∈ D, 0 < s p) :
    let U := D ×ˢ (univ : Set ℝ)
    ContinuousOn (fun z : P × ℝ ↦ log (TDist.density (m z.1) (v z.1) (s z.1) z.2)) U ∧
    ContinuousOn (fun z : P × ℝ ↦ spatialScore (v z.1 + 1) (m z.1)
      (v z.1 * s z.1 ^ 2) z.2) U := by
  let U := D ×ˢ (univ : Set ℝ)
  let f : P × ℝ → ℝ := fun z ↦ log (TDist.density (m z.1) (v z.1) (s z.1) z.2)
  let d : P × ℝ → ℝ := fun z ↦ spatialScore (v z.1 + 1) (m z.1) (v z.1 * s z.1 ^ 2) z.2
  have hwidth (z : P × ℝ) (hz : z ∈ U) : 0 < v z.1 * s z.1 ^ 2 :=
    mul_pos (hvpos _ hz.1) (sq_pos_of_pos (hspos _ hz.1))
  have hm' : Continuous (fun z : P × ℝ ↦ m z.1) := hm.comp continuous_fst
  have hv' : Continuous (fun z : P × ℝ ↦ v z.1) := hv.comp continuous_fst
  have hs' : Continuous (fun z : P × ℝ ↦ s z.1) := hs.comp continuous_fst
  have hu : Continuous (fun z : P × ℝ ↦ (z.2 - m z.1)^2) :=
    (continuous_snd.sub hm').pow 2
  have hq : Continuous (fun z : P × ℝ ↦ v z.1 * s z.1 ^ 2) := hv'.mul (hs'.pow 2)
  have hdd : ContinuousOn d U := by
    unfold d spatialScore
    exact (((hv'.add continuous_const).neg.mul (continuous_snd.sub hm')).continuousOn.div
      (hq.add hu).continuousOn (fun z hz ↦ (add_pos_of_pos_of_nonneg (hwidth z hz)
        (sq_nonneg _)).ne'))
  have hf : ContinuousOn f U := by
    simp only [f, TDist.density, Real.log_exp, TDist.logNormalizer]
    have hv1 : Continuous (fun z : P × ℝ ↦ (v z.1 + 1) / 2) :=
      (hv'.add continuous_const).div_const 2
    have hv2 := hv'.div_const (2 : ℝ)
    have g {r : P × ℝ → ℝ} (hr : Continuous r) (hp : ∀ z ∈ U, 0 < r z) :
        ContinuousOn (fun z ↦ log (Gamma (r z))) U :=
      fun z hz ↦ (((differentiableAt_Gamma (fun k : ℕ ↦
        ne_of_gt ((neg_nonpos.mpr (Nat.cast_nonneg k)).trans_lt (hp z hz)))).continuousAt.log
        (Gamma_pos_of_pos (hp z hz)).ne').comp_continuousWithinAt
          (hr.continuousAt.continuousWithinAt))
    have hpi : ContinuousOn (fun z : P × ℝ ↦ log (v z.1 * π) / 2) U :=
      (((hv'.mul (continuous_const (y := π))).continuousOn.log (fun z (hz : z ∈ U) ↦
        (mul_pos (hvpos _ hz.1) pi_pos).ne')).div_const 2)
    have hlogs : ContinuousOn (fun z : P × ℝ ↦ log (s z.1)) U :=
      hs'.continuousOn.log (fun z hz ↦ (hspos _ hz.1).ne')
    have harg : ContinuousOn (fun z : P × ℝ ↦ 1 + (z.2-m z.1)^2 / (v z.1*s z.1^2)) U :=
      continuousOn_const.add (hu.continuousOn.div hq.continuousOn
        (fun z hz ↦ (hwidth z hz).ne'))
    have hlogarg := harg.log (fun z hz ↦
      (add_pos_of_pos_of_nonneg zero_lt_one (div_nonneg (sq_nonneg _)
        (hwidth z hz).le)).ne')
    exact ((((g hv1 (fun z hz ↦ by have := hvpos z.1 hz.1; positivity)).sub
      (g hv2 (fun z hz ↦ by have := hvpos z.1 hz.1; positivity))).sub hpi).sub
      hlogs).sub (hv1.continuousOn.mul hlogarg)
  exact ⟨hf, hdd⟩

private theorem physical_winner {P : Type*} {D : Set P} {m v s : P → ℝ}
    (c : P → ℝ) (w : Fin n → ℕ) (hn : 0 < n) (x : Fin n → ℝ) (p : P) :
    UniqueAE.Winner (AE3WeightedChart.domain (D ×ˢ (univ : Set ℝ)))
      (AE3WeightedChart.likelihood
        (fun z ↦ log (TDist.density (m z.1) (v z.1) (s z.1) z.2)) c w) x p ↔
      p ∈ D ∧ IsMaxOn
        (fun u ↦ TDist.logLik (expanded w x) (m u) (v u) (s u) + (∑ i, (w i : ℝ)) * c u) D p := by
  let U := D ×ˢ (univ : Set ℝ)
  let f : P × ℝ → ℝ := fun z ↦ log (TDist.density (m z.1) (v z.1) (s z.1) z.2)
  change UniqueAE.Winner (AE3WeightedChart.domain U)
    (AE3WeightedChart.likelihood f c w) x p ↔ _
  have hmem (x : Fin n → ℝ) (p : P) : (p,x) ∈ AE3WeightedChart.domain U ↔ p ∈ D :=
    ⟨fun h ↦ (h ⟨0, hn⟩).1, fun h _ ↦ ⟨h, trivial⟩⟩
  have hval (p : P) (x : Fin n → ℝ) :
      AE3WeightedChart.likelihood f c w p x =
        TDist.logLik (expanded w x) (m p) (v p) (s p) + (∑ i, (w i : ℝ)) * c p := by
    let g : ℝ → ℝ := fun t ↦ TDist.logNormalizer (v p) - log (s p) -
      (v p + 1) / 2 * log (1 + (t - m p)^2 / (v p * s p^2))
    change (∑ i, (w i : ℝ) * (c p + log (exp (g (x i))))) =
      (∑ j, g (expanded w x j)) + (∑ i, (w i : ℝ)) * c p
    simp only [Real.log_exp, mul_add, Finset.sum_add_distrib, ← Finset.sum_mul, sum_expanded]
    exact add_comm _ _
  simp only [UniqueAE.Winner, hmem, hval, isMaxOn_iff]

private theorem envelope_additive {P : Type*} [TopologicalSpace P] [LocallyCompactSpace P]
    [SecondCountableTopology P] {D : Set P} (hD : IsOpen D)
    {m v s : P → ℝ} (hm : Continuous m) (hv : Continuous v) (hs : Continuous s)
    (hvpos : ∀ p ∈ D, 0 < v p) (hspos : ∀ p ∈ D, 0 < s p)
    {c : P → ℝ} (hc : ContinuousOn c D)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    (good : (Fin n → ℝ) → Prop)
    (sep : ∀ x, good x → ∀ p ∈ D, ∀ q ∈ D,
      (∀ i, spatialScore (v p + 1) (m p) (v p * s p ^ 2) (x i) =
        spatialScore (v q + 1) (m q) (v q * s q ^ 2) (x i)) → p = q) :
    ∀ᵐ x : Fin n → ℝ ∂volume, good x → ∀ p ∈ D, ∀ q ∈ D,
      IsMaxOn (fun u ↦ TDist.logLik (expanded w x) (m u) (v u) (s u) + (∑ i, (w i : ℝ)) * c u) D p →
      IsMaxOn (fun u ↦ TDist.logLik (expanded w x) (m u) (v u) (s u) + (∑ i, (w i : ℝ)) * c u) D q →
        p = q := by
  let U := D ×ˢ (univ : Set ℝ)
  let f : P × ℝ → ℝ := fun z ↦ log (TDist.density (m z.1) (v z.1) (s z.1) z.2)
  let d : P × ℝ → ℝ := fun z ↦ spatialScore (v z.1 + 1) (m z.1) (v z.1 * s z.1 ^ 2) z.2
  have ⟨hf, hdd⟩ := chart_regular hm hv hs hvpos hspos
  have hdiff (p : P) (t : ℝ) (ht : (p,t) ∈ U) : HasDerivAt (fun y ↦ f (p,y)) (d (p,t)) t := by
    have hp : p ∈ D := ht.1
    exact student_spatial_score_derivative (v := v p) (m := m p) (s := s p)
      (hvpos p hp) (hspos p hp) t
  have hwin (x : Fin n → ℝ) (p : P) :
      UniqueAE.Winner (AE3WeightedChart.domain U)
        (AE3WeightedChart.likelihood f c w) x p ↔
        p ∈ D ∧ IsMaxOn
          (fun u ↦ TDist.logLik (expanded w x) (m u) (v u) (s u) + (∑ i, (w i : ℝ)) * c u) D p :=
    physical_winner c w hn x p
  have hsep (x : Fin n → ℝ) (hx : good x) (p q : P)
      (hp : UniqueAE.Winner (AE3WeightedChart.domain U)
        (AE3WeightedChart.likelihood f c w) x p)
      (hq : UniqueAE.Winner (AE3WeightedChart.domain U)
        (AE3WeightedChart.likelihood f c w) x q)
      (he : ∀ i, d (p, x i) = d (q, x i)) : id p = id q :=
    sep x hx p ((hwin x p).mp hp).1 q ((hwin x q).mp hq).1 he
  have ho : IsOpen U := hD.prod isOpen_univ
  have hc' : ContinuousOn (fun z : P × ℝ ↦ c z.1) U :=
    hc.comp continuous_fst.continuousOn (fun _ hz ↦ hz.1)
  have H := AE3WeightedChart.ae_winning_class (U := U) (f := f) (d := d)
    (c := c) ho hf hdd hc' hdiff w hw id good
      (Filter.Eventually.of_forall hsep)
  apply H.mono
  intro x hx hg p hp q hq hpm hqm
  exact hx hg p q ((hwin x p).mpr ⟨hp, hpm⟩) ((hwin x q).mpr ⟨hq, hqm⟩)

private theorem envelope {P : Type*} [TopologicalSpace P] [LocallyCompactSpace P]
    [SecondCountableTopology P] {D : Set P} (hD : IsOpen D)
    {m v s : P → ℝ} (hm : Continuous m) (hv : Continuous v) (hs : Continuous s)
    (hvpos : ∀ p ∈ D, 0 < v p) (hspos : ∀ p ∈ D, 0 < s p)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    (good : (Fin n → ℝ) → Prop)
    (sep : ∀ x, good x → ∀ p ∈ D, ∀ q ∈ D,
      (∀ i, spatialScore (v p + 1) (m p) (v p * s p ^ 2) (x i) =
        spatialScore (v q + 1) (m q) (v q * s q ^ 2) (x i)) → p = q) :
    ∀ᵐ x : Fin n → ℝ ∂volume, good x → ∀ p ∈ D, ∀ q ∈ D,
      IsMaxOn (fun u ↦ TDist.logLik (expanded w x) (m u) (v u) (s u)) D p →
      IsMaxOn (fun u ↦ TDist.logLik (expanded w x) (m u) (v u) (s u)) D q → p = q := by
  simpa only [mul_zero, add_zero] using
    envelope_additive hD hm hv hs hvpos hspos (c := fun _ ↦ 0)
      continuousOn_const w hw hn good sep

private theorem expanded_pos (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    0 < Fintype.card (Σ i, Fin (w i)) :=
  Fintype.card_pos_iff.mpr ⟨⟨⟨0, hn⟩, ⟨0, hw _⟩⟩⟩

private theorem separates {x : Fin n → ℝ} {a b m k Q R : ℝ}
    (ha : 0 < a) (hb : 0 < b) (hQ : 0 < Q) (hR : 0 < R)
    (hx : (if a = b then 2 else 3) < (Finset.univ.image x).card)
    (he : ∀ i, spatialScore a m Q (x i) = spatialScore b k R (x i)) :
    a = b ∧ m = k ∧ Q = R := by
  classical
  apply student_spatial_score_separation ha hb hQ hR _ hx
  intro t ht
  obtain ⟨i, _, rfl⟩ := Finset.mem_image.mp ht
  exact he i

private theorem scale_injective {v s t : ℝ} (hv : 0 < v) (hs : 0 < s) (ht : 0 < t)
    (h : v * s ^ 2 = v * t ^ 2) : s = t := by
  have hsq := mul_left_cancel₀ hv.ne' h
  have hmul : (s-t)*(s+t) = 0 := by nlinarith only [hsq]
  exact sub_eq_zero.mp ((mul_eq_zero.mp hmul).resolve_right (add_pos hs ht).ne')

/-- Expand the free levels and append a fixed count at the held center. -/
def withCenter (w : Fin n → ℕ) (x : Fin n → ℝ) (b : ℝ) (k : ℕ) :
    Fin (Fintype.card (Σ i, Fin (w i)) + k) → ℝ :=
  Fin.addCases (expanded w x) (fun _ ↦ b)

private theorem sum_withCenter (w : Fin n → ℕ) (x : Fin n → ℝ) (b : ℝ) (k : ℕ) (f : ℝ → ℝ) :
    (∑ j, f (withCenter w x b k j)) = (∑ i, (w i : ℝ) * f (x i)) + k * f b := by
  rw [Fin.sum_univ_add]
  simp only [withCenter, Fin.addCases_left, Fin.addCases_right, sum_expanded,
    Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]

private def pinOffset {P : Type*} (f : P × ℝ → ℝ) (w : Fin n → ℕ) (b : ℝ) (k : ℕ)
    (p : P) : ℝ :=
  k * f (p,b) / (∑ i, (w i : ℝ))

private theorem pinOffset_continuous {P : Type*} [TopologicalSpace P] {D : Set P}
    {f : P × ℝ → ℝ} (hf : ContinuousOn f (D ×ˢ univ)) (w : Fin n → ℕ) (b : ℝ) (k : ℕ) :
    ContinuousOn (fun z : P × ℝ ↦ pinOffset f w b k z.1) (D ×ˢ univ) := by
  let lift : P × ℝ → P × ℝ := fun z ↦ (z.1,b)
  have hl : Continuous lift := continuous_fst.prodMk continuous_const
  have hm : MapsTo lift (D ×ˢ (univ : Set ℝ)) (D ×ˢ univ) := fun _ h ↦ ⟨h.1,trivial⟩
  exact (continuousOn_const.mul (hf.comp (f := lift) hl.continuousOn hm)).div_const _

private theorem pinned_likelihood {P : Type*} (f : P × ℝ → ℝ) (w : Fin n → ℕ)
    (hW : 0 < ∑ i, (w i : ℝ)) (b : ℝ) (k : ℕ) (p : P) (x : Fin n → ℝ) :
    AE3WeightedChart.likelihood f (pinOffset f w b k) w p x =
      ∑ j, f (p, withCenter w x b k j) := by
  rw [sum_withCenter w x b k (fun t ↦ f (p,t))]
  simp only [AE3WeightedChart.likelihood, mul_add, Finset.sum_add_distrib, ← Finset.sum_mul]
  have h : (∑ i, (w i : ℝ)) * pinOffset f w b k p = k * f (p,b) := by
    unfold pinOffset
    field_simp
  rw [h, add_comm]

private theorem pinned_winner {P : Type*} (f : P × ℝ → ℝ) (w : Fin n → ℕ)
    (hW : 0 < ∑ i, (w i : ℝ)) (hn : 0 < n) (b : ℝ) (k : ℕ) {D : Set P}
    (x : Fin n → ℝ) (p : P) :
    UniqueAE.Winner (AE3WeightedChart.domain (D ×ˢ univ))
      (AE3WeightedChart.likelihood f (pinOffset f w b k) w) x p ↔
      p ∈ D ∧ IsMaxOn (fun q ↦ ∑ j, f (q, withCenter w x b k j)) D p := by
  have hmem (q : P) : (q,x) ∈ AE3WeightedChart.domain (D ×ˢ univ) ↔ q ∈ D :=
    ⟨fun h ↦ (h ⟨0,hn⟩).1, fun h _ ↦ ⟨h,trivial⟩⟩
  simp only [UniqueAE.Winner, hmem, pinned_likelihood f w hW b k, isMaxOn_iff]

private theorem gaussian_cross {P Q : Type*} [TopologicalSpace P] [LocallyCompactSpace P]
    [SecondCountableTopology P] [TopologicalSpace Q] [LocallyCompactSpace Q]
    [SecondCountableTopology Q] {D : Set P} {F : Set Q} (hD : IsOpen D) (hF : IsOpen F)
    {m v s : P → ℝ} (hm : Continuous m) (hv : Continuous v) (hs : Continuous s)
    (hvpos : ∀ p ∈ D, 0 < v p) (hspos : ∀ p ∈ D, 0 < s p)
    {M S : Q → ℝ} (hM : Continuous M) (hS : Continuous S) (hSpos : ∀ q ∈ F, 0 < S q)
    (b : ℝ) (k : ℕ) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    (good : (Fin n → ℝ) → Prop)
    (sep : ∀ x, good x → ∀ p ∈ D, ∀ q ∈ F,
      ¬ ∀ i, spatialScore (v p + 1) (m p) (v p * s p^2) (x i) = -(x i-M q)/(S q)^2) :
    ∀ᵐ x : Fin n → ℝ ∂volume, good x →
      let y := withCenter w x b k
      let L := fun p ↦ TDist.likelihood y (m p) (v p) (s p)
      let G := fun q ↦ ∏ i, TDist.normalDensity (M q) (S q) (y i)
      ∀ p ∈ D, IsMaxOn L D p → (∀ q ∈ F, G q ≤ L p) → ∀ q ∈ F, G q < L p := by
  let U := D ×ˢ (univ : Set ℝ)
  let V := F ×ˢ (univ : Set ℝ)
  let f (z : P × ℝ) := log (TDist.density (m z.1) (v z.1) (s z.1) z.2)
  let d (z : P × ℝ) := spatialScore (v z.1 + 1) (m z.1) (v z.1 * s z.1^2) z.2
  let g (z : Q × ℝ) := log (TDist.normalDensity (M z.1) (S z.1) z.2)
  let gscore (z : Q × ℝ) := -(z.2-M z.1)/(S z.1)^2
  have ⟨hf, hd⟩ := chart_regular hm hv hs hvpos hspos
  have hTd (p : P) (t : ℝ) (h : (p,t) ∈ U) : HasDerivAt (fun z ↦ f (p,z)) (d (p,t)) t := by
    have hp : p ∈ D := h.1
    exact student_spatial_score_derivative (m := m p) (v := v p) (s := s p)
      (hvpos p hp) (hspos p hp) t
  have hscale (z : Q × ℝ) (hz : z ∈ V) : S z.1 ≠ 0 := (hSpos _ hz.1).ne'
  have hS' : Continuous (fun z : Q × ℝ ↦ S z.1) := hS.comp continuous_fst
  have hres : Continuous (fun z : Q × ℝ ↦ z.2 - M z.1) :=
    continuous_snd.sub (hM.comp continuous_fst)
  have hg : ContinuousOn g V := by
    simp only [g, TDist.normalDensity, Real.log_exp]
    exact (continuousOn_const.sub (hS'.continuousOn.log hscale)).sub
      (((hres.pow 2).continuousOn.div (hS'.pow 2).continuousOn
        (fun z (hz : z ∈ V) ↦ pow_ne_zero _ (hscale z hz))).div_const 2)
  have hgs : ContinuousOn gscore V :=
    hres.neg.continuousOn.div (hS'.pow 2).continuousOn
      (fun z (hz : z ∈ V) ↦ pow_ne_zero _ (hscale z hz))
  have hgD (q : Q) (t : ℝ) (_ : (q,t) ∈ V) :
      HasDerivAt (fun z ↦ g (q,z)) (gscore (q,t)) t := by
    have H := ((((hasDerivAt_id t).sub_const (M q)).pow 2).div_const ((S q)^2)).div_const 2
    convert H.const_sub (-(log (2*π) / 2) - log (S q)) using 1
    · ext z
      simp [g, TDist.normalDensity]
    · simp [gscore]
      ring
  have H := AE7Envelope.ae_cross_scores (U := U) (V := V) (f := f) (d := d) (g := g)
    (b := gscore) (hD.prod isOpen_univ) (hF.prod isOpen_univ) hf hg hd hgs
    (pinOffset_continuous hf w b k) (pinOffset_continuous hg w b k) hTd hgD w hw
  have hW : 0 < ∑ i, (w i : ℝ) := Finset.sum_pos (fun i _ ↦ by exact_mod_cast hw i)
    ⟨⟨0, hn⟩, Finset.mem_univ _⟩
  filter_upwards [H] with x hx hgood
  dsimp only
  let y := withCenter w x b k
  let L (p : P) := TDist.likelihood y (m p) (v p) (s p)
  let G (q : Q) := ∏ i, TDist.normalDensity (M q) (S q) (y i)
  intro p hp hpM bound q hq
  change G q < L p
  refine lt_of_le_of_ne (bound q hq) ?_
  intro heq
  have hLf (p : P) : L p = exp (∑ i, f (p,y i)) := by
    simp only [L, TDist.likelihood, TDist.logLik, f, TDist.density, Real.log_exp]
  have hGg (q : Q) : G q = exp (∑ i, g (q,y i)) := by
    simp only [G, Real.exp_sum, g, TDist.normalDensity, Real.log_exp]
  have hqM : IsMaxOn G F q := fun t ht ↦ (bound t ht).trans_eq heq.symm
  have wf := (pinned_winner f w hW hn b k (D := D) x p).mpr
    ⟨hp, fun u hu ↦ exp_le_exp.mp (by
      rw [← hLf, ← hLf]
      exact @hpM u hu)⟩
  have wg := (pinned_winner g w hW hn b k (D := F) x q).mpr
    ⟨hq, fun u hu ↦ exp_le_exp.mp (by
      rw [← hGg, ← hGg]
      exact @hqM u hu)⟩
  have htie :
      AE3WeightedChart.likelihood f (pinOffset f w b k) w p x =
        AE3WeightedChart.likelihood g (pinOffset g w b k) w q x := by
    rw [pinned_likelihood f w hW, pinned_likelihood g w hW]
    apply Real.exp_injective
    change exp (∑ i, f (p,y i)) = exp (∑ i, g (q,y i))
    rw [← hLf, ← hGg]
    exact heq.symm
  exact sep x hgood p hp q hq (hx p q wf wg htie)

private theorem withCenter_zero (w : Fin n → ℕ) (x : Fin n → ℝ) (b : ℝ) :
    withCenter w x b 0 = expanded w x := by
  funext i
  have he : Fin.castAdd 0 i = i := Fin.ext rfl
  rw [← he]
  exact Fin.addCases_left i

private theorem moving_gaussian {P Q : Type*} [TopologicalSpace P] [LocallyCompactSpace P]
    [SecondCountableTopology P] [TopologicalSpace Q] [LocallyCompactSpace Q]
    [SecondCountableTopology Q] {D : Set P} {F : Set Q} (hD : IsOpen D) (hF : IsOpen F)
    {m v s : P → ℝ} (hm : Continuous m) (hv : Continuous v) (hs : Continuous s)
    (hvpos : ∀ p ∈ D, 0 < v p) (hspos : ∀ p ∈ D, 0 < s p)
    {M S : Q → ℝ} (hM : Continuous M) (hS : Continuous S) (hSpos : ∀ q ∈ F, 0 < S q)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    ∀ᵐ x : Fin n → ℝ ∂volume, 4 ≤ (Finset.univ.image x).card →
      let y := expanded w x
      let L := fun p ↦ TDist.likelihood y (m p) (v p) (s p)
      let G := fun q ↦ ∏ i, TDist.normalDensity (M q) (S q) (y i)
      ∀ p ∈ D, IsMaxOn L D p → (∀ q ∈ F, G q ≤ L p) → ∀ q ∈ F, G q < L p := by
  have H := gaussian_cross hD hF hm hv hs hvpos hspos hM hS hSpos 0 0 w hw hn
    (fun x ↦ 4 ≤ (Finset.univ.image x).card) (by
      intro x hx p hp q hq agree
      have hpv := hvpos p hp
      have hps := hspos p hp
      have hqs := hSpos q hq
      apply student_normal_score_separation
        (by positivity : 0 < v p * s p^2) (by positivity : 0 < (S q)^2)
        (Finset.univ.image x) (show 3 < _ from hx) (a := v p + 1) (m := m p) (k := M q)
      intro t ht
      obtain ⟨i, _, rfl⟩ := Finset.mem_image.mp ht
      exact agree i)
  simpa only [withCenter_zero, Nat.add_zero] using H

private theorem centered_gaussian {P Q : Type*} [TopologicalSpace P] [LocallyCompactSpace P]
    [SecondCountableTopology P] [TopologicalSpace Q] [LocallyCompactSpace Q]
    [SecondCountableTopology Q] {D : Set P} {F : Set Q} (hD : IsOpen D) (hF : IsOpen F)
    {v s : P → ℝ} (hv : Continuous v) (hs : Continuous s)
    (hvpos : ∀ p ∈ D, 0 < v p) (hspos : ∀ p ∈ D, 0 < s p)
    {S : Q → ℝ} (hS : Continuous S) (hSpos : ∀ q ∈ F, 0 < S q)
    (b : ℝ) (k : ℕ) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    ∀ᵐ x : Fin n → ℝ ∂volume,
      (∃ i j, x i ≠ b ∧ x j ≠ b ∧ (x i-b)^2 ≠ (x j-b)^2) →
      let y := withCenter w x b k
      let L := fun p ↦ TDist.likelihood y b (v p) (s p)
      let G := fun q ↦ ∏ i, TDist.normalDensity b (S q) (y i)
      ∀ p ∈ D, IsMaxOn L D p → (∀ q ∈ F, G q ≤ L p) → ∀ q ∈ F, G q < L p :=
  gaussian_cross hD hF (m := fun _ ↦ b) continuous_const hv hs hvpos hspos
    (M := fun _ ↦ b) continuous_const hS hSpos b k w hw hn
    (fun x ↦ ∃ i j, x i ≠ b ∧ x j ≠ b ∧ (x i-b)^2 ≠ (x j-b)^2) (by
      rintro x ⟨i,j,hi,hj,hgap⟩ p hp q hq agree
      have hpv := hvpos p hp
      have hps := hspos p hp
      have hqs := hSpos q hq
      exact student_normal_common_center_separation (by positivity : 0 < v p*s p^2)
        (by positivity : 0 < (S q)^2) hi hj hgap (agree i) (agree j))

private theorem normal_le_of_bound {N : ℕ} (y : Fin N → ℝ) (b : ℝ) {s B : ℝ}
    (hs : 0 < s) (h : ∀ᶠ v : ℝ in atTop, TDist.likelihood y b v s ≤ B) :
    (∏ i, TDist.normalDensity b s (y i)) ≤ B := by
  apply le_of_tendsto (Student2Normal.moving_normal_face y (m := fun _ ↦ b) (v := id)
    hs tendsto_const_nhds tendsto_const_nhds tendsto_id)
  exact h

open ContinuousLinearMap in
private theorem collapse_cross {P : Type*} [TopologicalSpace P] [LocallyCompactSpace P]
    [SecondCountableTopology P] {D : Set P} (hD : IsOpen D)
    {m v s : P → ℝ} (hm : Continuous m) (hv : Continuous v) (hs : Continuous s)
    (hvpos : ∀ p ∈ D, 0 < v p) (hspos : ∀ p ∈ D, 0 < s p)
    (b : ℝ) (k : ℕ) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    (J : Finset (Fin n)) (α C b₀ : ℝ) (c : (Fin n → ℝ) →L[ℝ] ℝ)
    (hpin : ∀ i ∈ J, c (Pi.single i 1) = 0) (good : (Fin n → ℝ) → Prop)
    (sep : ∀ x, good x → (∀ i ∈ J, x i ≠ b₀ + c x) → ∀ p ∈ D,
      ¬ ∀ i ∈ J, spatialScore (v p + 1) (m p) (v p * s p^2) (x i) = -α/(x i-(b₀+c x))) :
    ∀ᵐ x : Fin n → ℝ ∂volume, good x → (∀ i ∈ J, x i ≠ b₀ + c x) →
      let y := withCenter w x b k
      let L := fun p ↦ TDist.likelihood y (m p) (v p) (s p)
      let G := exp (C + ∑ i ∈ J, -(α/2) * ((w i : ℝ) * log ((x i-(b₀+c x))^2)))
      ∀ p ∈ D, IsMaxOn L D p → G ≤ L p → G < L p := by
  let E := Fin n → ℝ
  let U := D ×ˢ (univ : Set ℝ)
  let f (z : P × ℝ) := log (TDist.density (m z.1) (v z.1) (s z.1) z.2)
  let d (z : P × ℝ) := spatialScore (v z.1+1) (m z.1) (v z.1*s z.1^2) z.2
  let R (i : Fin n) : E →L[ℝ] ℝ := proj i - c
  let r (i : Fin n) (x : E) := x i-(b₀+c x)
  let W : Set E := {x | ∀ i ∈ J, x i ≠ b₀ + c x}
  let G (x : E) := C + ∑ i ∈ J, -(α/2) * ((w i : ℝ) * log ((r i x)^2))
  let B (x : E) : E →L[ℝ] ℝ :=
    ∑ i ∈ J, ((w i : ℝ)*(-α / r i x)) • R i
  have hr (i : Fin n) : Continuous (r i) :=
    (proj i : E →L[ℝ] ℝ).continuous.sub (continuous_const.add c.continuous)
  have hnz (x : E) (hx : x ∈ W) (i : Fin n) (hi : i ∈ J) : r i x ≠ 0 :=
    sub_ne_zero.mpr (hx i hi)
  have hW : IsOpen W := by
    have he : W = ⋂ i : J, (r i) ⁻¹' ({0} : Set ℝ)ᶜ := by
      ext x
      simp [W, r, sub_eq_zero]
    rw [he]
    exact isOpen_iInter_of_finite (fun i ↦ isClosed_singleton.isOpen_compl.preimage (hr i))
  have hG : ContinuousOn G W := by
    refine continuousOn_const.add (continuousOn_finsetSum _ (fun i hi ↦ ?_))
    exact continuousOn_const.mul (continuousOn_const.mul
      (((hr i).pow 2).continuousOn.log (fun x hx ↦ pow_ne_zero _ (hnz x hx i hi))))
  have hB : ContinuousOn B W := by
    apply continuousOn_finsetSum
    intro i hi
    exact (continuousOn_const.mul (continuousOn_const.div (hr i).continuousOn
      (fun x hx ↦ hnz x hx i hi))).smul continuousOn_const
  have hGB (x : E) (hx : x ∈ W) : HasFDerivAt G (B x) x := by
    refine (HasFDerivAt.fun_sum (u := J) (fun i hi ↦ ?_)).const_add C
    have hR : HasFDerivAt (r i) (R i) x :=
      (proj i : E →L[ℝ] ℝ).hasFDerivAt.sub (c.hasFDerivAt.const_add b₀)
    have h := (((hR.pow 2).log (pow_ne_zero _ (hnz x hx i hi))).const_mul
      (w i : ℝ)).const_mul (-(α/2))
    convert h using 1
    ext z
    simp only [smul_apply, smul_eq_mul]
    field_simp [hnz x hx i hi]
    ring
  have hBi (x : E) (i : Fin n) (hi : i ∈ J) :
      B x (Pi.single i 1) = (w i : ℝ)*(-α / r i x) := by
    classical
    simp only [B, sum_apply, smul_apply, R, sub_apply, hpin i hi,
      sub_zero, smul_eq_mul]
    rw [Finset.sum_eq_single i]
    · change ((w i : ℝ)*(-α/r i x)) * ((Pi.single i (1 : ℝ) : Fin n → ℝ) i) = _
      simp
    · intro j _ hji
      change ((w j : ℝ)*(-α/r j x)) * ((Pi.single i (1 : ℝ) : Fin n → ℝ) j) = 0
      simp [Pi.single_eq_of_ne hji]
    · exact fun h ↦ (h hi).elim
  have ⟨hf, hd⟩ := chart_regular hm hv hs hvpos hspos
  have hTd (p : P) (t : ℝ) (h : (p,t) ∈ U) : HasDerivAt (fun z ↦ f (p,z)) (d (p,t)) t := by
    have hp : p ∈ D := h.1
    exact student_spatial_score_derivative (m := m p) (v := v p) (s := s p)
      (hvpos p hp) (hspos p hp) t
  have H := AE7Envelope.ae_cross_height (hD.prod isOpen_univ) hf hd
    (pinOffset_continuous hf w b k) hTd w hW hG hB hGB
  have hWT : 0 < ∑ i, (w i : ℝ) := Finset.sum_pos (fun i _ ↦ by exact_mod_cast hw i)
    ⟨⟨0, hn⟩, Finset.mem_univ _⟩
  filter_upwards [H] with x hx hgood hxW
  dsimp only
  let y := withCenter w x b k
  let L (p : P) := TDist.likelihood y (m p) (v p) (s p)
  intro p hp hpM hbound
  change exp (G x) < L p
  refine lt_of_le_of_ne hbound ?_
  intro he
  have hLf (p : P) : L p = exp (∑ i, f (p,y i)) := by
    simp only [L, TDist.likelihood, TDist.logLik, f, TDist.density, Real.log_exp]
  have wf := (pinned_winner f w hWT hn b k (D := D) x p).mpr
    ⟨hp, fun u hu ↦ exp_le_exp.mp (by
      rw [← hLf, ← hLf]
      exact @hpM u hu)⟩
  have htie : AE3WeightedChart.likelihood f (pinOffset f w b k) w p x = G x := by
    rw [pinned_likelihood f w hWT]
    apply Real.exp_injective
    change exp (∑ i, f (p,y i)) = exp (G x)
    rw [← hLf]
    exact he.symm
  apply sep x hgood hxW p hp
  intro i hi
  have H' := hx hxW p wf htie i
  rw [hBi x i hi] at H'
  exact mul_left_cancel₀ (by exact_mod_cast (hw i).ne') H'

private theorem sum_noncontact {N : ℕ} (y : Fin N → ℝ) (b : ℝ) :
    (∑ i ∈ Finset.univ.filter (fun i ↦ y i ≠ b), log ((y i-b)^2)) =
      ∑ i, log ((y i-b)^2) := by
  classical
  rw [Finset.sum_filter]
  apply Finset.sum_congr rfl
  intro i _
  by_cases hi : y i = b <;> simp [hi]

private theorem critical_collapse_log {N : ℕ} (y : Fin N → ℝ) {b ν : ℝ}
    (h : TDist.exponent y b ν = 0) :
    TDist.collapseLogValue y b ν =
      N*(TDist.logNormalizer ν+log ν/2) - (ν+1)/2 * ∑ i, log ((y i-b)^2) := by
  rw [TDist.collapseLogValue, sum_noncontact]
  unfold TDist.exponent at h
  linear_combination (log ν/2)*h

private theorem fixed_sd_collapse_log {N : ℕ} (y : Fin N → ℝ) (b : ℝ) :
    StudentFaces.fixedSdCollapseLog y b =
      N*(TDist.logNormalizer 2+log 2/2) - (2+1)/2 * ∑ i, log ((y i-b)^2) := by
  rw [StudentFaces.fixedSdCollapseLog, sum_noncontact]
  norm_num

private theorem collapse_common_amplitude {a m Q b y z : ℝ} (ha : 0 < a) (hQ : 0 < Q)
    (hy : y ≠ b) (hz : z ≠ b) (hyz : y ≠ z)
    (hy' : spatialScore a m Q y = -a / (y - b)) :
    spatialScore a m Q z ≠ -a/(z-b) := by
  have hyz' (t : ℝ) (ht : t ≠ b) (he : spatialScore a m Q t = -a/(t-b)) :
      (t-m)*(m-b) = Q := by
    have hden : 0 < Q+(t-m)^2 := by positivity
    have hh := (div_eq_div_iff hden.ne' (sub_ne_zero.mpr ht)).mp he
    have hz : (-a) * ((t-m)*(m-b)-Q) = 0 := by
      unfold spatialScore at he
      change -(a)*(t-m)*(t-b) = -a*(Q+(t-m)^2) at hh
      linear_combination hh
    exact sub_eq_zero.mp ((mul_eq_zero.mp hz).resolve_left (neg_ne_zero.mpr ha.ne'))
  intro hz'
  have h1 := hyz' y hy hy'
  have h2 := hyz' z hz hz'
  have he : (y-z)*(m-b) = 0 := by linear_combination h1-h2
  have hmb : m-b = 0 := (mul_eq_zero.mp he).resolve_left (sub_ne_zero.mpr hyz)
  rw [hmb, mul_zero] at h1
  exact hQ.ne' h1.symm

private theorem centered_collapse {P : Type*} [TopologicalSpace P] [LocallyCompactSpace P]
    [SecondCountableTopology P] {D : Set P} (hD : IsOpen D)
    {v s : P → ℝ} (hv : Continuous v) (hs : Continuous s)
    (hvpos : ∀ p ∈ D, 0 < v p) (hspos : ∀ p ∈ D, 0 < s p)
    (b : ℝ) (k : ℕ) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    {ν : ℝ} (hν : 0 < ν) :
    ∀ᵐ x : Fin n → ℝ ∂volume,
      (∃ i j, x i ≠ b ∧ x j ≠ b ∧ (x i-b)^2 ≠ (x j-b)^2) →
      let y := withCenter w x b k
      let L := fun p ↦ TDist.likelihood y b (v p) (s p)
      let G := exp (TDist.collapseLogValue y b ν)
      ∀ p ∈ D, IsMaxOn L D p → TDist.exponent y b ν = 0 → G ≤ L p → G < L p := by
  let N := Fintype.card (Σ i, Fin (w i)) + k
  let C := (N : ℝ)*(TDist.logNormalizer ν+log ν/2)
  let good (x : Fin n → ℝ) := ∃ i j, x i ≠ b ∧ x j ≠ b ∧ (x i-b)^2 ≠ (x j-b)^2
  have H := collapse_cross hD (m := fun _ ↦ b) continuous_const hv hs hvpos hspos
    b k w hw hn Finset.univ (ν+1) C b 0 (fun _ _ ↦ rfl) good (by
      rintro x ⟨i,j,hi,hj,hgap⟩ _ p hp agree
      have hpv := hvpos p hp
      have hps := hspos p hp
      apply student_collapse_common_center_separation (by positivity : 0 < v p*s p^2)
        (by linarith : 0 < ν+1) hi hj hgap
      · simpa only [zero_apply, add_zero] using agree i (Finset.mem_univ i)
      · simpa only [zero_apply, add_zero] using agree j (Finset.mem_univ j))
  have hb : ∀ᵐ t : ℝ ∂volume, t ≠ b := by
    rw [ae_iff]
    change volume ({t : ℝ | ¬ t ≠ b}) = 0
    simp only [not_not]
    rw [show {t : ℝ | t = b} = {b} from Set.ext (fun _ ↦ Iff.rfl)]
    exact measure_singleton b
  have hdata : ∀ᵐ x : Fin n → ℝ ∂volume, ∀ i, x i ≠ b := ae_all_iff.mpr fun i ↦
    (Measure.quasiMeasurePreserving_eval (fun _ : Fin n ↦ (volume : Measure ℝ)) i).ae hb
  filter_upwards [H,hdata] with x hx hdata hxgood
  dsimp only
  intro p hp hpM he hbound
  have hform : TDist.collapseLogValue (withCenter w x b k) b ν =
      C + ∑ i, -( (ν+1)/2) * ((w i : ℝ) * log ((x i-b)^2)) := by
    rw [critical_collapse_log _ he,
      sum_withCenter w x b k (fun t ↦ log ((t-b)^2))]
    simp only [sub_self, zero_pow (by decide : 2 ≠ 0), log_zero, mul_zero, add_zero,
      ← Finset.mul_sum, C, N]
    ring
  rw [hform] at hbound ⊢
  simpa only [zero_apply, add_zero] using
    hx hxgood (fun i _ ↦ by simpa only [zero_apply, add_zero] using hdata i)
      p hp hpM (by simpa only [zero_apply, add_zero] using hbound)

open ContinuousLinearMap in
private theorem coordinate_injective_ae :
    ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x := by
  classical
  have H (i j : Fin n) (hij : i ≠ j) : ∀ᵐ x : Fin n → ℝ ∂volume, x i ≠ x j := by
    let f : (Fin n → ℝ) →L[ℝ] ℝ := (proj i : (Fin n → ℝ) →L[ℝ] ℝ) - proj j
    have hk : LinearMap.ker f.toLinearMap ≠ ⊤ := by
      intro he
      let u : Fin n → ℝ := Pi.single i 1
      have hu : u ∈ LinearMap.ker f.toLinearMap := by simp [he]
      have hz := LinearMap.mem_ker.mp hu
      change u i - u j = 0 at hz
      simp [u, Pi.single_eq_of_ne hij.symm] at hz
    rw [ae_iff]
    have he : {x : Fin n → ℝ | ¬ x i ≠ x j} = (LinearMap.ker f.toLinearMap : Set _) := by
      ext x
      simp [f, sub_eq_zero]
    rw [he]
    exact Measure.addHaar_submodule volume _ hk
  have he : ∀ᵐ x : Fin n → ℝ ∂volume, ∀ i j, i ≠ j → x i ≠ x j :=
    ae_all_iff.mpr fun i ↦ ae_all_iff.mpr fun j ↦ by
      by_cases h : i = j
      · filter_upwards [] with _ h' using (h' h).elim
      · exact (H i j h).mono fun _ hx _ ↦ hx
  exact he.mono fun _ hx _ _ h ↦ not_not.mp (fun h' ↦ hx _ _ h' h)

open ContinuousLinearMap in
private theorem moving_collapse {P : Type*} [TopologicalSpace P] [LocallyCompactSpace P]
    [SecondCountableTopology P] {D : Set P} (hD : IsOpen D)
    {m v s : P → ℝ} (hm : Continuous m) (hv : Continuous v) (hs : Continuous s)
    (hvpos : ∀ p ∈ D, 0 < v p) (hspos : ∀ p ∈ D, 0 < s p)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    {ν : ℝ} (hν : 0 < ν) (l : ℕ)
    (hl : 4 ≤ l ∨ (3 ≤ l ∧ ∀ p ∈ D, v p = ν)) :
    ∀ᵐ x : Fin n → ℝ ∂volume, l ≤ (Finset.univ.image x).card →
      let y := expanded w x
      let L := fun p ↦ TDist.likelihood y (m p) (v p) (s p)
      ∀ p ∈ D, IsMaxOn L D p → ∀ b, TDist.exponent y b ν = 0 →
        exp (TDist.collapseLogValue y b ν) ≤ L p →
        exp (TDist.collapseLogValue y b ν) < L p := by
  let N := Fintype.card (Σ i, Fin (w i))
  let C := (N : ℝ)*(TDist.logNormalizer ν+log ν/2)
  let good (x : Fin n → ℝ) := Function.Injective x ∧ l ≤ (Finset.univ.image x).card
  have H (j : Fin n) := collapse_cross hD hm hv hs hvpos hspos 0 0 w hw hn
    (Finset.univ.erase j) (ν+1) C 0 (proj j)
    (fun i hi ↦ by
      have hne := (Finset.mem_erase.mp hi).1
      change (Pi.single i (1 : ℝ) : Fin n → ℝ) j = 0
      simp [Pi.single_eq_of_ne hne.symm]) good (by
      intro x ⟨hx, hxlevels⟩ _ p hp agree
      let A := (Finset.univ.erase j).image x
      have hA : A.card = n-1 := by
        simp [A, Finset.card_image_of_injective _ hx]
      have hnl : l ≤ n := hxlevels.trans (by
        simpa using (Finset.card_image_le (s := (Finset.univ : Finset (Fin n))) (f := x)))
      have he (t : ℝ) (ht : t ∈ A) :
          t ≠ x j ∧ spatialScore (v p+1) (m p) (v p*s p^2) t = -(ν+1)/(t-x j) := by
        obtain ⟨i,hi,rfl⟩ := Finset.mem_image.mp ht
        have hproj : (proj j : (Fin n → ℝ) →L[ℝ] ℝ) x = x j := rfl
        exact ⟨fun h ↦ (Finset.mem_erase.mp hi).1 (hx h), by
          simpa only [zero_add, hproj] using agree i hi⟩
      have hpv := hvpos p hp
      have hps := hspos p hp
      rcases hl with h4 | ⟨h3, hvEq⟩
      · exact student_collapse_score_separation (by positivity : 0 < v p*s p^2)
          (by linarith : 0 < ν+1) A (by omega) (fun _ ht ↦ (he _ ht).1)
          (fun _ ht ↦ (he _ ht).2)
      · obtain ⟨u, hu, z, hz, hne⟩ := Finset.one_lt_card.mp (show 1 < A.card by omega)
        have hEq := hvEq p hp
        exact collapse_common_amplitude (by positivity : 0 < v p+1)
          (by positivity : 0 < v p*s p^2) (he _ hu).1 (he _ hz).1 hne
          (by simpa only [hEq] using (he _ hu).2) (by simpa only [hEq] using (he _ hz).2))
  filter_upwards [ae_all_iff.mpr H, coordinate_injective_ae (n := n)] with x hx hix hlevels
  dsimp only
  let y := expanded w x
  intro p hp hpM b he hbound
  have hsome : ∃ j, x j = b := by
    by_contra! hnone'
    have hnone (i) : y i ≠ b := hnone' _
    have hmass : TDist.multiplicity y b = 0 := by simp [TDist.multiplicity, hnone]
    have hN : (0 : ℝ) < N := by exact_mod_cast expanded_pos w hw hn
    rw [TDist.exponent, hmass, Nat.cast_zero, sub_zero, sub_zero] at he
    exact (mul_pos hν hN).ne' he
  obtain ⟨j, rfl⟩ := hsome
  have hform : TDist.collapseLogValue y (x j) ν =
      C + ∑ i ∈ Finset.univ.erase j, -( (ν+1)/2) *
        ((w i : ℝ) * log ((x i-x j)^2)) := by
    rw [critical_collapse_log _ he]
    change (N : ℝ)*(TDist.logNormalizer ν+log ν/2) - (ν+1)/2 *
      (∑ i, log ((expanded w x i-x j)^2)) = _
    rw [sum_expanded w x (fun t ↦ log ((t-x j)^2)),
      ← Finset.add_sum_erase _ _ (Finset.mem_univ j)]
    simp only [sub_self, zero_pow (by decide : 2 ≠ 0), log_zero, mul_zero, zero_add,
      ← Finset.mul_sum, C]
    ring
  rw [hform] at hbound ⊢
  have hproj : (proj j : (Fin n → ℝ) →L[ℝ] ℝ) x = x j := rfl
  have hh := hx j ⟨hix,hlevels⟩
    (fun i hi ↦ by
      exact fun h ↦ (Finset.mem_erase.mp hi).1 (hix (by simpa only [zero_add, hproj] using h)))
  simp only [zero_add, hproj, withCenter_zero, Nat.add_zero] at hh
  exact hh p hp hpM hbound

private theorem collapse_le_of_bound {N : ℕ} (y : Fin N → ℝ) (b : ℝ) {ν B : ℝ}
    (hν : 0 < ν) (he : TDist.exponent y b ν = 0)
    (h : ∀ s > 0, TDist.likelihood y b ν s ≤ B) :
    exp (TDist.collapseLogValue y b ν) ≤ B := by
  have H := StudentFaces.lst_fixed_df_local_collapse y b hν (l := 𝓝[>] (0 : ℝ))
    (m := fun _ ↦ b) (a := id) tendsto_const_nhds tendsto_id
  have ha : ∀ᶠ a : ℝ in 𝓝[>] 0, 0 < a := self_mem_nhdsWithin
  exact le_of_tendsto ((H.2 he).1) (ha.mono h)

private theorem location_ae {v s : ℝ} (hv : 0 < v) (hs : 0 < s)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    ∀ᵐ x : Fin n → ℝ ∂volume, 3 ≤ (Finset.univ.image x).card →
      ∃! m, IsMaxOn (fun u ↦ TDist.logLik (expanded w x) u v s) univ m := by
  classical
  have H := envelope (D := (univ : Set ℝ)) isOpen_univ
    (m := id) (v := fun _ ↦ v) (s := fun _ ↦ s)
    continuous_id continuous_const continuous_const (fun _ _ ↦ hv) (fun _ _ ↦ hs) w hw hn
    (fun x ↦ 3 ≤ (Finset.univ.image x).card)
    (fun _ hx _ _ _ _ he ↦
      (separates (by positivity) (by positivity) (by positivity) (by positivity)
        (by simpa using (show 2 < _ from hx)) he).2.1)
  filter_upwards [H] with x hx hlevels
  obtain ⟨m, hm⟩ := StudentLocation.lst_location_attainment (expanded w x)
    (expanded_pos w hw hn) hv hs
  exact ⟨m, hm, fun u hu ↦ hx hlevels u trivial m trivial hu hm⟩

private theorem location_transfer {N : ℕ} (x : Fin N → ℝ) {v s v' s' : ℝ}
    (hv : 0 < v) (hv' : 0 < v') (hQ : v * s ^ 2 = v' * s' ^ 2) (m : ℝ) :
    IsMaxOn (fun u ↦ TDist.logLik x u v s) univ m ↔
      IsMaxOn (fun u ↦ TDist.logLik x u v' s') univ m := by
  let A (u : ℝ) := ∑ i, log (1 + (x i - u)^2 / (v*s^2))
  have form (u : ℝ) : TDist.logLik x u v s =
      N * (TDist.logNormalizer v - log s) - (v+1)/2 * A u := by
    simp [TDist.logLik, A, Finset.sum_sub_distrib, Finset.mul_sum, mul_sub]
  have form' (u : ℝ) : TDist.logLik x u v' s' =
      N * (TDist.logNormalizer v' - log s') - (v'+1)/2 * A u := by
    simp [TDist.logLik, A, Finset.sum_sub_distrib, Finset.mul_sum, mul_sub, ← hQ]
  simp only [isMaxOn_iff, mem_univ, forall_const, form, form', sub_le_sub_iff_left,
    mul_le_mul_iff_right₀ (show 0 < (v+1)/2 by positivity),
    mul_le_mul_iff_right₀ (show 0 < (v'+1)/2 by positivity)]

private theorem std_two_level_transfer {N : ℕ} (x : Fin N → ℝ) (hn : 0 < N)
    {b c v s : ℝ} (hbc : b < c) (hv : 0 < v) (hs : 0 < s)
    (hx : ∀ i, x i = b ∨ x i = c) :
    let Q := v*s^2
    let h := (c-b)/2
    let k := TDist.multiplicity x b
    let l := TDist.multiplicity x c
    let best := fun m ↦ IsMaxOn (fun u ↦ TDist.logLik x u v s) univ m
    ((k = l ∧ Q < h^2) →
      ∀ m, best m ↔ m = b+h+sqrt (h^2-Q) ∨ m = b+h-sqrt (h^2-Q)) ∧
    (¬ (k = l ∧ Q < h^2) → ∃! m, best m) ∧
    (k = 0 → ∀ m, best m ↔ m = c) ∧ (l = 0 → ∀ m, best m ↔ m = b) := by
  let t := sqrt (v*s^2)
  have ht : 0 < t := sqrt_pos.mpr (by positivity)
  have ht2 : t^2 = v*s^2 := sq_sqrt (by positivity)
  have hscale : 3 * TDist.ordinaryScale 3 t ^ 2 = t^2 := by
    unfold TDist.ordinaryScale
    rw [mul_pow, sq_sqrt (by norm_num : 0 ≤ ((3 : ℝ) - 2) / 3)]
    ring
  have hh := std_two_level_all_counts x hn hbc (by norm_num : (2 : ℝ) < 3) ht hx
  dsimp only at hh ⊢
  simp only [show (3 : ℝ) - 2 = 1 by norm_num, one_mul, ht2] at hh
  have hm (m : ℝ) : IsMaxOn (fun u ↦ TDist.stdLogLik x u 3 t) univ m ↔
      IsMaxOn (fun u ↦ TDist.logLik x u v s) univ m := by
    simp_rw [TDist.stdLogLik_eq x _ (by norm_num : (2 : ℝ) < 3) ht]
    exact location_transfer x (by norm_num) hv (hscale.trans ht2) m
  simpa only [hm] using hh

/-- Weighted three-level uniqueness for ordinary Student location, joined
to the cleared-score prescription and the exact low-level optimizer sets. -/
theorem lst_df_sigma {v s : ℝ} (hv : 0 < v) (hs : 0 < s)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ᵐ x : Fin n → ℝ ∂volume, 3 ≤ (Finset.univ.image x).card →
      ∃! m, IsMaxOn (fun u ↦ TDist.logLik (expanded w x) u v s) univ m) ∧
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let Q := v*s^2
      let P := locationNumerator y Q
      let R := {m : ℝ | P.IsRoot m}
      let K := fun m ↦ ∏ i, ((m-y i)^2+Q)
      P ≠ 0 ∧ R.Finite ∧ R.Nonempty ∧
        ∀ m, IsMaxOn (fun u ↦ TDist.logLik y u v s) univ m ↔
          m ∈ R ∧ ∀ u ∈ R, K m ≤ K u) ∧
    (∀ x : Fin n → ℝ, ∀ b c : ℝ, b < c → (∀ i, x i = b ∨ x i = c) →
      let y := expanded w x
      let Q := v*s^2
      let h := (c-b)/2
      let k := TDist.multiplicity y b
      let l := TDist.multiplicity y c
      let best := fun m ↦ IsMaxOn (fun u ↦ TDist.logLik y u v s) univ m
      ((k = l ∧ Q < h^2) →
        ∀ m, best m ↔ m = b+h+sqrt (h^2-Q) ∨ m = b+h-sqrt (h^2-Q)) ∧
      (¬ (k = l ∧ Q < h^2) → ∃! m, best m) ∧
      (k = 0 → ∀ m, best m ↔ m = c) ∧ (l = 0 → ∀ m, best m ↔ m = b)) ∧
    (∀ m, IsMaxOn (fun u ↦ TDist.logLik ![-5, 5] u 1 3) univ m ↔
      m = 4 ∨ m = -4) :=
  ⟨location_ae hv hs w hw hn,
    fun x ↦ lst_held_shape_scale_finite_roots (expanded w x) (expanded_pos w hw hn) hv hs,
    fun x _ _ hbc hx ↦ std_two_level_transfer (expanded w x) (expanded_pos w hw hn)
      hbc hv hs (fun _ ↦ hx _), StudentLocation.lst_two_point_maximizers⟩

/-- Weighted three-level uniqueness for standard Student location, joined
to the cleared-score prescription and the exact low-level optimizer sets. -/
theorem std_nu_sd {v σ : ℝ} (hv : 2 < v) (hσ : 0 < σ)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ᵐ x : Fin n → ℝ ∂volume, 3 ≤ (Finset.univ.image x).card →
      ∃! m, IsMaxOn (fun u ↦ TDist.stdLogLik (expanded w x) u v σ) univ m) ∧
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let Q := (v-2)*σ^2
      let P := locationNumerator y Q
      let R := {m : ℝ | P.IsRoot m}
      let K := fun m ↦ ∏ i, ((m-y i)^2+Q)
      P ≠ 0 ∧ R.Finite ∧ R.Nonempty ∧
        ∀ m, IsMaxOn (fun u ↦ TDist.stdLogLik y u v σ) univ m ↔
          m ∈ R ∧ ∀ u ∈ R, K m ≤ K u) ∧
    (∀ x : Fin n → ℝ, ∀ b c : ℝ, b < c → (∀ i, x i = b ∨ x i = c) →
      let y := expanded w x
      let Q := (v-2)*σ^2
      let h := (c-b)/2
      let k := TDist.multiplicity y b
      let l := TDist.multiplicity y c
      let best := fun m ↦ IsMaxOn (fun u ↦ TDist.stdLogLik y u v σ) univ m
      ((k = l ∧ Q < h^2) →
        ∀ m, best m ↔ m = b+h+sqrt (h^2-Q) ∨ m = b+h-sqrt (h^2-Q)) ∧
      (¬ (k = l ∧ Q < h^2) → ∃! m, best m) ∧
      (k = 0 → ∀ m, best m ↔ m = c) ∧ (l = 0 → ∀ m, best m ↔ m = b)) ∧
    (∀ m, IsMaxOn (fun u ↦ TDist.stdLogLik ![-2, 2] u 3 1) univ m ↔
      m = sqrt 3 ∨ m = -sqrt 3) := by
  let s := TDist.ordinaryScale v σ
  have hv' : 0 < v := by linarith
  have ht : 0 < (v-2)/v := div_pos (sub_pos.mpr hv) hv'
  have hs : 0 < s := mul_pos hσ (sqrt_pos.mpr ht)
  have he : v*s^2 = (v-2)*σ^2 := by
    dsimp [s, TDist.ordinaryScale]
    rw [mul_pow, sq_sqrt ht.le]
    field_simp
  refine ⟨?_, ?_, ?_, StudentLocation.std_two_point_maximizers⟩
  · simp_rw [TDist.stdLogLik_eq _ _ hv hσ]
    exact location_ae hv' hs w hw hn
  · intro x
    simp only [TDist.stdLogLik_eq _ _ hv hσ]
    simpa only [he] using
      lst_held_shape_scale_finite_roots (expanded w x) (expanded_pos w hw hn) hv' hs
  · intro x b c hbc hx
    exact std_two_level_all_counts (expanded w x) (expanded_pos w hw hn)
      hbc hv hσ (fun _ ↦ hx _)

private theorem fixed_df_envelope {v : ℝ} (hv : 0 < v)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    let D := (univ : Set ℝ) ×ˢ Ioi (0 : ℝ)
    ∀ᵐ x : Fin n → ℝ ∂volume, 3 ≤ (Finset.univ.image x).card →
      ∀ p ∈ D, ∀ q ∈ D,
      IsMaxOn (fun u : ℝ × ℝ ↦ TDist.likelihood (expanded w x) u.1 v u.2) D p →
      IsMaxOn (fun u : ℝ × ℝ ↦ TDist.likelihood (expanded w x) u.1 v u.2) D q → p = q := by
  let D := (univ : Set ℝ) ×ˢ Ioi (0 : ℝ)
  have hD : IsOpen D := isOpen_univ.prod isOpen_Ioi
  have H := envelope hD (m := Prod.fst) (v := fun _ ↦ v) (s := Prod.snd)
    continuous_fst continuous_const continuous_snd (fun _ _ ↦ hv) (fun _ h ↦ h.2) w hw hn
    (fun x ↦ 3 ≤ (Finset.univ.image x).card) (by
      intro x hx p hp q hq he
      have hp' : 0 < p.2 := hp.2
      have hq' : 0 < q.2 := hq.2
      have ⟨_, hm, hQ⟩ := separates (by positivity : 0 < v + 1)
        (by positivity : 0 < v + 1) (by positivity : 0 < v * p.2^2)
        (by positivity : 0 < v * q.2^2)
        (by simpa using (show 2 < _ from hx)) he
      exact Prod.ext hm (scale_injective hv hp' hq' hQ))
  dsimp only
  filter_upwards [H] with x hx hlevels p hp q hq hpM hqM
  exact hx hlevels p hp q hq (fun _ h ↦ exp_le_exp.mp (hpM h)) (fun _ h ↦ exp_le_exp.mp (hqM h))

/-- Weighted uniqueness and the exact fixed-df attainment alternatives,
including the balanced Cauchy arc and the reflected subunit witness.
At three levels the common score coefficient removes the quadratic
term in the collapse comparison. -/
theorem lst_df {v : ℝ} (hv : 0 < v)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ᵐ x : Fin n → ℝ ∂volume, 3 ≤ (Finset.univ.image x).card →
      let D := (univ : Set ℝ) ×ˢ Ioi (0 : ℝ)
      let L := fun p : ℝ × ℝ ↦ TDist.likelihood (expanded w x) p.1 v p.2
      (∃ p ∈ D, IsMaxOn L D p) →
      (∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
      ∀ p ∈ D, IsMaxOn L D p → ∀ b, TDist.exponent (expanded w x) b v = 0 →
        exp (TDist.collapseLogValue (expanded w x) b v) < L p) ∧
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let N := Fintype.card (Σ i, Fin (w i))
      let D := (univ : Set ℝ) ×ˢ Ioi (0 : ℝ)
      let L := fun p : ℝ × ℝ ↦ TDist.likelihood y p.1 v p.2
      (∃ p ∈ D, IsMaxOn L D p) ↔
        (∀ b, 0 < TDist.exponent y b v) ∨
        (v = 1 ∧ ∃ a b, a ≠ b ∧ 2 * TDist.multiplicity y a = N ∧
          ∀ i, y i = a ∨ y i = b) ∨
        (v < 1 ∧ (∀ b, 0 ≤ TDist.exponent y b v) ∧
          ∃ p ∈ D, fderiv ℝ (fun q : ℝ × ℝ ↦ TDist.logLik y q.1 v q.2) p = 0 ∧
            ∀ b, TDist.exponent y b v = 0 → exp (TDist.collapseLogValue y b v) ≤ L p)) ∧
    (∀ x : Fin n → ℝ, 1 ≤ v →
      let y := expanded w x
      let D := (univ : Set ℝ) ×ˢ Ioi (0 : ℝ)
      let L := fun p : ℝ × ℝ ↦ TDist.likelihood y p.1 v p.2
      (∀ b, 0 < TDist.exponent y b v) → ∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
    (∀ x : Fin n → ℝ, ∀ a b : ℝ, a < b →
      2 * TDist.multiplicity (expanded w x) a = Fintype.card (Σ i, Fin (w i)) →
      (∀ i, x i = a ∨ x i = b) → ∀ p,
      (p ∈ Cauchy.domain ∧ IsMaxOn
        (fun u : ℝ × ℝ ↦ TDist.logLik (expanded w x) u.1 1 u.2) Cauchy.domain p) ↔
        a < p.1 ∧ p.1 < b ∧ 0 < p.2 ∧ p.2^2 = (p.1 - a) * (b - p.1)) ∧
    (let x := Student2LocationScaleHeldDf.reflectedSubunitSample
     let L := fun p : ℝ × ℝ ↦ TDist.likelihood x p.1 (1/2) p.2
     let D := (univ : Set ℝ) ×ˢ Ioi (0 : ℝ)
     ∃ m s : ℝ, m ≠ 0 ∧ 0 < s ∧ IsMaxOn L D (m,s) ∧ IsMaxOn L D (-m,s)) := by
  refine ⟨?_, fun x ↦ Student2LocationScaleHeldDf.lst_held_df_decision
    (expanded w x) (expanded_pos w hw hn) hv, ?_, ?_,
    Student2LocationScaleHeldDf.reflected_subunit_global_maxima⟩
  · let D := (univ : Set ℝ) ×ˢ Ioi (0 : ℝ)
    have hD : IsOpen D := isOpen_univ.prod isOpen_Ioi
    have HC := moving_collapse hD (m := Prod.fst) (v := fun _ ↦ v) (s := Prod.snd)
      continuous_fst continuous_const continuous_snd (fun _ _ ↦ hv) (fun _ h ↦ h.2)
      w hw hn hv 3 (Or.inr ⟨le_rfl, fun _ _ ↦ rfl⟩)
    filter_upwards [fixed_df_envelope hv w hw hn, HC] with x hx hc hlevels
    dsimp only at hx hc ⊢
    rintro ⟨p, hp, hm⟩
    refine ⟨⟨p, ⟨hp, hm⟩, fun q ⟨hq, hqm⟩ ↦ hx hlevels q hq p hp hqm hm⟩, ?_⟩
    intro p hp hm b he
    exact hc hlevels p hp hm b he (collapse_le_of_bound (expanded w x) b hv he
      (fun a ha ↦ @hm (b,a) ⟨trivial,ha⟩))
  · intro x hν
    dsimp only
    intro hmass
    let y := expanded w x
    let N := Fintype.card (Σ i, Fin (w i))
    let D := (univ : Set ℝ) ×ˢ Ioi (0 : ℝ)
    let L (p : ℝ × ℝ) := TDist.likelihood y p.1 v p.2
    have hN := expanded_pos w hw hn
    have transfer (p : ℝ × ℝ) : IsMaxOn L D p ↔
        IsMaxOn (fun q : ℝ × ℝ ↦ TDist.logLik y q.1 v q.2) D p :=
      ⟨fun h q hq ↦ exp_le_exp.mp (@h q hq), fun h q hq ↦ exp_le_exp.mpr (@h q hq)⟩
    rcases hν.eq_or_lt with he | he
    · subst v
      have hs (a : ℝ) : 2 * TDist.multiplicity y a < N := by
        have hh := hmass a
        unfold TDist.exponent at hh
        have hc : (2 : ℝ) * TDist.multiplicity y a < N := by linarith
        exact_mod_cast hc
      change ∃! p, p ∈ D ∧ IsMaxOn L D p
      simp only [transfer]
      exact (StudentCauchy.lst_df_one_unique_iff y hN).mpr hs
    · obtain ⟨p, hp, hm⟩ :=
        (Student2LocationScaleHeldDf.lst_held_df_decision y hN hv).mpr (Or.inl hmass)
      refine ⟨p, ⟨hp, hm⟩, fun q ⟨hq, hqm⟩ ↦ ?_⟩
      exact StudentGeodesic.lst_held_df_unique y hN he hq.2 hp.2
        ((transfer q).mp hqm) ((transfer p).mp hm)
  · intro x a b hab ha hx p
    exact StudentCauchy.lst_df_one_balanced_argmax (expanded w x) (expanded_pos w hw hn)
      hab ha (fun _ ↦ hx _) p

private theorem moving_envelope {P : Type*} [TopologicalSpace P] [LocallyCompactSpace P]
    [SecondCountableTopology P] {D : Set P} (hD : IsOpen D)
    {m v s : P → ℝ} (hm : Continuous m) (hv : Continuous v) (hs : Continuous s)
    (hvpos : ∀ p ∈ D, 0 < v p) (hspos : ∀ p ∈ D, 0 < s p)
    (inj : ∀ p ∈ D, ∀ q ∈ D, m p = m q → v p = v q → s p = s q → p = q)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    ∀ᵐ x : Fin n → ℝ ∂volume, 4 ≤ (Finset.univ.image x).card →
      ∀ p ∈ D, ∀ q ∈ D,
      IsMaxOn (fun u ↦ TDist.likelihood (expanded w x) (m u) (v u) (s u)) D p →
      IsMaxOn (fun u ↦ TDist.likelihood (expanded w x) (m u) (v u) (s u)) D q → p = q := by
  have H := envelope hD hm hv hs hvpos hspos w hw hn
    (fun x ↦ 4 ≤ (Finset.univ.image x).card) (by
      intro x hx p hp q hq he
      have hpv := hvpos p hp
      have hqv := hvpos q hq
      have hps := hspos p hp
      have hqs := hspos q hq
      have hc : (if v p + 1 = v q + 1 then 2 else 3) < (Finset.univ.image x).card := by
        split <;> omega
      obtain ⟨ha, hm', hQ⟩ := separates (by positivity : 0 < v p + 1)
        (by positivity : 0 < v q + 1) (by positivity : 0 < v p * s p^2)
        (by positivity : 0 < v q * s q^2) hc he
      have hv' := add_right_cancel ha
      rw [← hv'] at hQ
      exact inj p hp q hq hm' hv' (scale_injective hpv hps hqs hQ))
  filter_upwards [H] with x hx hlevels p hp q hq hpM hqM
  exact hx hlevels p hp q hq (fun _ h ↦ exp_le_exp.mp (hpM h)) (fun _ h ↦ exp_le_exp.mp (hqM h))

private theorem centered_lik_continuous {N : ℕ} (y : Fin N → ℝ) (b : ℝ)
    {D : Set ℝ} (hpos : ∀ v ∈ D, 0 < v) {s : ℝ → ℝ}
    (hs : Continuous s) (hspos : ∀ v ∈ D, 0 < s v) :
    ContinuousOn (fun v ↦ TDist.likelihood y b v (s v)) D := by
  let f (z : ℝ × ℝ) := log (TDist.density b z.1 (s z.1) z.2)
  have hf : ContinuousOn f (D ×ˢ univ) :=
    (chart_regular (D := D) (m := fun _ ↦ b) (v := id) (s := s)
      continuous_const continuous_id hs hpos hspos).1
  have hL : ContinuousOn (fun v ↦ ∑ i, f (v, y i)) D := by
    apply continuousOn_finsetSum
    intro i _
    let lift : ℝ → ℝ × ℝ := fun v ↦ (v, y i)
    have hl : Continuous lift := continuous_id.prodMk continuous_const
    have hm : MapsTo lift D (D ×ˢ univ) := fun _ hv ↦ ⟨hv, trivial⟩
    exact hf.comp (f := lift) hl.continuousOn hm
  simpa [Function.comp_def, f, TDist.density, TDist.logLik, TDist.likelihood] using
    Real.continuous_exp.comp_continuousOn hL


private theorem two_le_of_bound {N : ℕ} (y : Fin N → ℝ) (b : ℝ) {s B : ℝ}
    (hs : 0 < s) (h : ∀ v > 2, TDist.likelihood y b v s ≤ B) :
    TDist.likelihood y b 2 s ≤ B := by
  have hc := centered_lik_continuous y b (D := Ioi 0) (fun _ h ↦ h)
    (s := fun _ ↦ s) continuous_const (fun _ _ ↦ hs)
  have ht : Tendsto (fun v ↦ TDist.likelihood y b v s) (𝓝[>] 2)
      (𝓝 (TDist.likelihood y b 2 s)) :=
    (hc.continuousAt (isOpen_Ioi.mem_nhds zero_lt_two)).tendsto.mono_left nhdsWithin_le_nhds
  have hm : ∀ᶠ v : ℝ in 𝓝[>] 2, 2 < v := self_mem_nhdsWithin
  exact le_of_tendsto ht (hm.mono h)

/-- Weighted finite uniqueness and the exact all-free standard Student
attainment test in the ordinary-scale parameterization.
Deviations: the replicated crossing witness is open. -/
theorem std_all_free (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ᵐ x : Fin n → ℝ ∂volume, 4 ≤ (Finset.univ.image x).card →
      let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.2.1 ∧ 2 < p.2.2}
      let L := fun p : ℝ × ℝ × ℝ ↦ TDist.likelihood (expanded w x) p.1 p.2.2 p.2.1
      (∃ p ∈ D, IsMaxOn L D p) →
      (∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
      ∀ p ∈ D, IsMaxOn L D p →
        (∀ b s, 0 < s → (∏ i, TDist.normalDensity b s (expanded w x i)) < L p ∧
          TDist.likelihood (expanded w x) b 2 s < L p) ∧
        ∀ b, TDist.exponent (expanded w x) b 2 = 0 →
          exp (TDist.collapseLogValue (expanded w x) b 2) < L p) ∧
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let N := Fintype.card (Σ i, Fin (w i))
      let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.2.1 ∧ 2 < p.2.2}
      let L := fun p : ℝ × ℝ × ℝ ↦ TDist.likelihood y p.1 p.2.2 p.2.1
      (∃ p ∈ D, IsMaxOn L D p) ↔
        (∀ b, 3 * TDist.multiplicity y b ≤ 2 * N) ∧
        ∃ p ∈ D,
          fderiv ℝ (fun z : ℝ × ℝ × ℝ ↦ TDist.logLik y z.1 z.2.2 z.2.1) p = 0 ∧
          (∀ b s, 0 < s → (∏ i, TDist.normalDensity b s (y i)) ≤ L p) ∧
          (∀ b s, 0 < s → TDist.likelihood y b 2 s ≤ L p) ∧
          (∀ b, TDist.exponent y b 2 = 0 → exp (TDist.collapseLogValue y b 2) ≤ L p)) ∧
    (∀ x : Fin n → ℝ, ∀ b : ℝ, (∀ i, x i = b) →
      let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.2.1 ∧ 2 < p.2.2}
      let L := fun p : ℝ × ℝ × ℝ ↦ TDist.likelihood (expanded w x) p.1 p.2.2 p.2.1
      ¬ BddAbove (L '' D)) ∧
    (∀ x : Fin n → ℝ, ∀ v > 2, ∀ p q : ℝ × ℝ, 0 < p.2 → 0 < q.2 →
      let D := (univ : Set ℝ) ×ˢ Ioi (0 : ℝ)
      let L := fun u : ℝ × ℝ ↦ TDist.stdLogLik (expanded w x) u.1 v u.2
      IsMaxOn L D p → IsMaxOn L D q → p = q) := by
  refine ⟨?_, fun x ↦ Student2Free.std_all_free_criterion (expanded w x) (expanded_pos w hw hn),
    ?_, fun x v hv _ _ hp hq ↦ StudentGeodesic.std_held_df_unique
      (expanded w x) (expanded_pos w hw hn) hv hp hq⟩
  swap
  · intro x b hx
    have hv := expanded_pos w hw hn
    apply (Student2Free.std_all_free_failure (expanded w x) hv).1.mpr
    refine ⟨b, ?_⟩
    rw [TDist.exponent_all_tied (expanded w x) b 2 (fun _ ↦ hx _)]
    exact neg_lt_zero.mpr (by exact_mod_cast hv)
  let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.2.1 ∧ 2 < p.2.2}
  let V := Ici (2 : ℝ)
  let : LocallyCompactSpace V := isClosed_Ici.locallyCompactSpace
  let E : Set (ℝ × ℝ × V) := {p | 0 < p.2.1}
  let lift (p : ℝ × ℝ × ℝ) (hp : p ∈ D) : ℝ × ℝ × V :=
    (p.1, p.2.1, ⟨p.2.2, hp.2.le⟩)
  have hE : IsOpen E := isOpen_lt continuous_const (continuous_fst.comp continuous_snd)
  have hν (p : ℝ × ℝ × V) : 0 < (p.2.2 : ℝ) := zero_lt_two.trans_le p.2.2.property
  have hCv := continuous_subtype_val.comp (continuous_snd.comp continuous_snd :
    Continuous (fun p : ℝ × ℝ × V ↦ p.2.2))
  have hCs : Continuous (fun p : ℝ × ℝ × V ↦ p.2.1) := continuous_fst.comp continuous_snd
  have H := moving_envelope hE (m := Prod.fst) (v := fun p ↦ (p.2.2 : ℝ)) (s := fun p ↦ p.2.1)
    continuous_fst hCv hCs (fun p _ ↦ hν p) (fun _ hp ↦ hp)
    (fun _ _ _ _ hm hv hs ↦ Prod.ext hm (Prod.ext hs (Subtype.ext hv))) w hw hn
  let F := (univ : Set ℝ) ×ˢ Ioi (0 : ℝ)
  have HF : IsOpen F := isOpen_univ.prod isOpen_Ioi
  have HN := moving_gaussian hE HF (m := Prod.fst) (v := fun p ↦ (p.2.2 : ℝ))
    (s := fun p ↦ p.2.1) continuous_fst hCv hCs (fun p _ ↦ hν p) (fun _ hp ↦ hp)
    (M := Prod.fst) (S := Prod.snd) continuous_fst continuous_snd (fun _ h ↦ h.2) w hw hn
  have HC := moving_collapse hE (m := Prod.fst) (v := fun p ↦ (p.2.2 : ℝ))
    (s := fun p ↦ p.2.1) continuous_fst hCv hCs (fun p _ ↦ hν p) (fun _ hp ↦ hp)
    w hw hn zero_lt_two 4 (Or.inl le_rfl)
  filter_upwards [H,HN,HC] with x hx hnx hcx hlevels
  dsimp only
  let y := expanded w x
  let L := fun p : ℝ × ℝ × ℝ ↦ TDist.likelihood y p.1 p.2.2 p.2.1
  let L' := fun p : ℝ × ℝ × V ↦ TDist.likelihood y p.1 p.2.2 p.2.1
  have two (p : ℝ × ℝ × ℝ) (hm : IsMaxOn L D p) (b s : ℝ) (hs : 0 < s) :
      TDist.likelihood y b 2 s ≤ L p :=
    two_le_of_bound y b hs (fun v hv ↦ @hm (b,s,v) ⟨hs,hv⟩)
  have transfer (p : ℝ × ℝ × ℝ) (hp : p ∈ D) (hm : IsMaxOn L D p) :
      IsMaxOn L' E (lift p hp) := by
    intro u hu
    change TDist.likelihood y u.1 u.2.2 u.2.1 ≤ L p
    rcases u.2.2.property.eq_or_lt with hv | hv
    · rw [← hv]
      exact two p hm u.1 u.2.1 hu
    · exact @hm (u.1,u.2.1,(u.2.2 : ℝ)) ⟨hu,hv⟩
  rintro ⟨p, hp, hm⟩
  refine ⟨⟨p, ⟨hp, hm⟩, fun q ⟨hq,hqm⟩ ↦ ?_⟩, ?_⟩
  · have he := hx hlevels (lift q hq) hq.1 (lift p hp) hp.1
      (transfer q hq hqm) (transfer p hp hm)
    exact congrArg (fun z : ℝ × ℝ × V ↦ (z.1, z.2.1, (z.2.2 : ℝ))) he
  · intro p hp hm
    constructor
    · intro b s hs
      have normal (q : ℝ × ℝ) (hq : q ∈ F) :
          (∏ i, TDist.normalDensity q.1 q.2 (y i)) ≤ L p := by
        apply normal_le_of_bound y q.1 hq.2
        filter_upwards [eventually_gt_atTop (2 : ℝ)] with v hv
        exact @hm (q.1,q.2,v) ⟨hq.2,hv⟩
      have hn' := hnx hlevels (lift p hp) hp.1 (transfer p hp hm) normal (b,s) ⟨trivial,hs⟩
      refine ⟨hn', lt_of_le_of_ne (two p hm b s hs) ?_⟩
      intro h
      let q : ℝ × ℝ × V := (b,s,⟨2,le_rfl⟩)
      have hqm : IsMaxOn L' E q := fun u hu ↦ (transfer p hp hm hu).trans_eq h.symm
      have he := hx hlevels q hs (lift p hp) hp.1 hqm (transfer p hp hm)
      exact (ne_of_lt hp.2) (congrArg (fun z : ℝ × ℝ × V ↦ (z.2.2 : ℝ)) he)
    · intro b he
      exact hcx hlevels (lift p hp) hp.1 (transfer p hp hm) b he
        (collapse_le_of_bound y b zero_lt_two he (fun s hs ↦ two p hm b s hs))

private theorem ordinaryScale_pos {v σ : ℝ} (hv : 2 < v) (hσ : 0 < σ) :
    0 < TDist.ordinaryScale v σ :=
  mul_pos hσ (sqrt_pos.mpr (div_pos (sub_pos.mpr hv) (zero_lt_two.trans hv)))


private def extendedScale (σ v : ℝ) : ℝ := TDist.ordinaryScale (max 2 v) σ

private theorem extendedScale_continuous (σ : ℝ) :
    Continuous (extendedScale σ) := by
  have hc : Continuous (fun v : ℝ ↦ max 2 v) := continuous_const.max continuous_id
  exact continuous_const.mul (Real.continuous_sqrt.comp ((hc.sub continuous_const).div hc
    (fun v ↦ (zero_lt_two.trans_le (le_max_left 2 v)).ne')))

private theorem extendedScale_eq {σ v : ℝ} (hv : 2 < v) :
    extendedScale σ v = TDist.ordinaryScale v σ := by
  simp [extendedScale, max_eq_right hv.le]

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

private theorem std_open_width_ties :
    ∃ R > (100 : ℝ), ∀ b h : ℝ, 100 < h → h < R →
      let D := (univ : Set ℝ) ×ˢ Ioi (2 : ℝ)
      let L := fun p : ℝ × ℝ ↦ exp (TDist.stdLogLik ![b-h,b+h] p.1 p.2 1)
      ∃ m q : ℝ, m ≠ 0 ∧ 2 < q ∧ IsMaxOn L D (b+m,q) ∧ IsMaxOn L D (b-m,q) := by
  let B := (81:ℝ)/100^6
  let W (h : ℝ) := (2/π)^2/(1+4*h^2)^2
  have hB : B < W 100 := by
    change B < (2/π)^2/(1+4*(100:ℝ)^2)^2
    rw [show 1+4*(100:ℝ)^2 = 40001 by norm_num]
    have h : (1:ℝ)/2 < 2/π := (lt_div_iff₀ pi_pos).2 (by linarith [pi_lt_four])
    have hp := pow_lt_pow_left₀ h (by norm_num) (by decide : 2 ≠ 0)
    exact (by norm_num : (81:ℝ)/100^6 < (1/2)^2/40001^2).trans
      (div_lt_div_of_pos_right hp (by norm_num : 0 < (40001 : ℝ)^2))
  have hW : Continuous W := by
    unfold W
    exact continuous_const.div (by fun_prop) (fun _ ↦ by positivity)
  have hWt : Tendsto W (𝓝[>] 100) (𝓝 (W 100)) :=
    hW.continuousAt.tendsto.mono_left nhdsWithin_le_nhds
  have hev : ∀ᶠ h in 𝓝[>] (100 : ℝ), B < W h := hWt.eventually (Ioi_mem_nhds hB)
  obtain ⟨R,hR,hw⟩ := (nhdsGT_basis (100 : ℝ)).eventually_iff.mp hev
  refine ⟨R,hR, fun b h hh hr ↦ ?_⟩
  let y : Fin 2 → ℝ := ![-h,h]
  let D := (univ : Set ℝ) ×ˢ Ioi (2 : ℝ)
  let L := fun p : ℝ × ℝ ↦ exp (TDist.stdLogLik y p.1 p.2 1)
  have hh' : 0 < h := by linarith
  have hwit : B < L (h,3) := by
    rw [show L (h,3) = W h from pair_std_shape_three h]
    exact hw ⟨hh,hr⟩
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
    have he : exp (-10000 : ℝ) ≤ B := by
      rw [exp_neg,inv_le_iff_one_le_mul₀ (exp_pos _)]
      have H := sum_le_exp_of_nonneg (by norm_num : (0:ℝ)≤10000) 4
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
    have hc : 9/h^3 ≤ (9 : ℝ)/100^3 :=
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

/-- Weighted finite uniqueness, the exact held-sd attainment test and the
reflected maximizers at the prescribed pair and on an open
two-observation region. -/
theorem std_sd {σ : ℝ} (hσ : 0 < σ)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ᵐ x : Fin n → ℝ ∂volume, 4 ≤ (Finset.univ.image x).card →
      let D := (univ : Set ℝ) ×ˢ Ioi (2 : ℝ)
      let L := fun p : ℝ × ℝ ↦ exp (TDist.stdLogLik (expanded w x) p.1 p.2 σ)
      (∃ p ∈ D, IsMaxOn L D p) →
      (∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
      ∀ p ∈ D, IsMaxOn L D p → ∀ b,
        (∏ i, TDist.normalDensity b σ (expanded w x i)) < L p ∧
        (TDist.exponent (expanded w x) b 2 = 0 →
          exp (StudentFaces.fixedSdCollapseLog (expanded w x) b) < L p)) ∧
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let D := (univ : Set ℝ) ×ˢ Ioi (2 : ℝ)
      let L := fun p : ℝ × ℝ ↦ exp (TDist.stdLogLik y p.1 p.2 σ)
      let E := fun b ↦ TDist.exponent y b 2
      let F : Set ℝ := {z | (∃ b, z = ∏ i, TDist.normalDensity b σ (y i)) ∨
        (∃ b, E b = 0 ∧ z = exp (StudentFaces.fixedSdCollapseLog y b))}
      (∃ p ∈ D, IsMaxOn L D p) ↔ (∀ b, 0 ≤ E b) ∧ ∃ p ∈ D,
        fderiv ℝ (fun q : ℝ × ℝ ↦ TDist.stdLogLik y q.1 q.2 σ) p = 0 ∧ sSup F ≤ L p) ∧
    (let L := fun p : ℝ × ℝ ↦ exp (TDist.stdLogLik ![-100,100] p.1 p.2 1)
     let D := (univ : Set ℝ) ×ˢ Ioi (2 : ℝ)
     ∃ m q : ℝ, m ≠ 0 ∧ 2 < q ∧ IsMaxOn L D (m,q) ∧ IsMaxOn L D (-m,q)) ∧
    (∃ R > (100 : ℝ), ∀ b h : ℝ, 100 < h → h < R →
      let D := (univ : Set ℝ) ×ˢ Ioi (2 : ℝ)
      let L := fun p : ℝ × ℝ ↦ exp (TDist.stdLogLik ![b-h,b+h] p.1 p.2 1)
      ∃ m q : ℝ, m ≠ 0 ∧ 2 < q ∧ IsMaxOn L D (b+m,q) ∧ IsMaxOn L D (b-m,q)) := by
  refine ⟨?_, fun x ↦ (Student2Free.std_held_sd_decision (expanded w x)
    (expanded_pos w hw hn) hσ).2.1,
    Student2WidthWitness.std_fixed_sd_reflected_maxima, std_open_width_ties⟩
  let D := (univ : Set ℝ) ×ˢ Ioi (2 : ℝ)
  have hD : IsOpen D := isOpen_univ.prod isOpen_Ioi
  have H := moving_envelope hD (m := Prod.fst) (v := Prod.snd)
    (s := fun p ↦ extendedScale σ p.2) continuous_fst continuous_snd
    ((extendedScale_continuous σ).comp continuous_snd) (fun _ h ↦ zero_lt_two.trans h.2)
    (fun _ h ↦ by rw [extendedScale_eq h.2]; exact ordinaryScale_pos h.2 hσ)
    (fun _ _ _ _ hm hv _ ↦ Prod.ext hm hv) w hw hn
  have HN := moving_gaussian hD (F := (univ : Set ℝ)) isOpen_univ
    (m := Prod.fst) (v := Prod.snd) (s := fun p ↦ extendedScale σ p.2)
    continuous_fst continuous_snd ((extendedScale_continuous σ).comp continuous_snd)
    (fun _ h ↦ zero_lt_two.trans h.2)
    (fun _ h ↦ by rw [extendedScale_eq h.2]; exact ordinaryScale_pos h.2 hσ)
    (M := id) (S := fun _ ↦ σ) continuous_id continuous_const (fun _ _ ↦ hσ) w hw hn
  have HC := moving_collapse hD (m := Prod.fst) (v := Prod.snd) (s := fun p ↦ extendedScale σ p.2)
    continuous_fst continuous_snd ((extendedScale_continuous σ).comp continuous_snd)
    (fun _ h ↦ zero_lt_two.trans h.2)
    (fun _ h ↦ by rw [extendedScale_eq h.2]; exact ordinaryScale_pos h.2 hσ)
    w hw hn zero_lt_two 4 (Or.inl le_rfl)
  filter_upwards [H,HN,HC] with x hx hnx hcx hlevels
  dsimp only
  have eq (p : ℝ × ℝ) (hp : p ∈ D) :
      exp (TDist.stdLogLik (expanded w x) p.1 p.2 σ) =
        TDist.likelihood (expanded w x) p.1 p.2 (extendedScale σ p.2) := by
    rw [extendedScale_eq hp.2, TDist.stdLogLik_eq _ _ hp.2 hσ]
    rfl
  have transfer (p : ℝ × ℝ) (hp : p ∈ D)
      (hm : IsMaxOn (fun u : ℝ × ℝ ↦ exp (TDist.stdLogLik (expanded w x) u.1 u.2 σ)) D p) :
      IsMaxOn (fun u : ℝ × ℝ ↦ TDist.likelihood (expanded w x) u.1 u.2 (extendedScale σ u.2)) D p :=
    fun u hu ↦ by
      change TDist.likelihood (expanded w x) u.1 u.2 (extendedScale σ u.2) ≤
        TDist.likelihood (expanded w x) p.1 p.2 (extendedScale σ p.2)
      rw [← eq u hu, ← eq p hp]
      exact hm hu
  rintro ⟨p, hp, hm⟩
  refine ⟨⟨p, ⟨hp, hm⟩, fun q ⟨hq, hqm⟩ ↦ hx hlevels q hq p hp (transfer q hq hqm)
    (transfer p hp hm)⟩, ?_⟩
  intro p hp hm b
  have hbound (q : ℝ) (_ : q ∈ (univ : Set ℝ)) :
      (∏ i, TDist.normalDensity q σ (expanded w x i)) ≤
        TDist.likelihood (expanded w x) p.1 p.2 (extendedScale σ p.2) := by
    rw [← eq p hp]
    apply le_of_tendsto (StudentFaces.std_fixed_sd_normal (expanded w x) q hσ)
    filter_upwards [eventually_gt_atTop (2 : ℝ)] with v hv
    exact @hm (q,v) ⟨trivial,hv⟩
  constructor
  · rw [eq p hp]
    exact hnx hlevels p hp (transfer p hp hm) hbound b trivial
  · intro he
    let y := expanded w x
    have ht : StudentFaces.fixedSdCollapseLog y b = TDist.collapseLogValue y b 2 := by
      rw [fixed_sd_collapse_log, critical_collapse_log _ he]
    have hn' : exp (StudentFaces.fixedSdCollapseLog y b) ≤
        exp (TDist.stdLogLik y p.1 p.2 σ) := by
      apply le_of_tendsto ((StudentFaces.std_fixed_sd_collapse y b hσ).2.1 he)
      have hmem : ∀ᶠ v : ℝ in 𝓝[>] 2, v ∈ Ioi (2 : ℝ) := self_mem_nhdsWithin
      exact hmem.mono (fun v hv ↦ @hm (b,v) ⟨trivial,hv⟩)
    rw [eq p hp, ht] at hn' ⊢
    exact hcx hlevels p hp (transfer p hp hm) b he hn'

private theorem pair_lst_shift (b h m q : ℝ) :
    TDist.likelihood ![b-h,b+h] (b+m) q 1 = TDist.likelihood ![-h,h] m q 1 := by
  unfold TDist.likelihood TDist.logLik
  simp only [Fin.sum_univ_two, Matrix.cons_val_zero, Matrix.cons_val_one]
  rw [show b-h-(b+m) = -h-m by ring, show b+h-(b+m) = h-m by ring]

private theorem pair_lst_reflect (h m q : ℝ) :
    TDist.likelihood ![-h,h] (-m) q 1 = TDist.likelihood ![-h,h] m q 1 := by
  unfold TDist.likelihood TDist.logLik
  simp only [Fin.sum_univ_two, Matrix.cons_val_zero, Matrix.cons_val_one]
  rw [show -h - -m = -(h-m) by ring, show h - -m = -(-h-m) by ring, neg_sq, neg_sq]
  congr 1
  exact add_comm _ _

private theorem pair_lst_one_at_endpoint :
    TDist.likelihood ![-100,100] 100 1 1 = (π^2*40001)⁻¹ := by
  have hC : TDist.logNormalizer 1 = -log π := by
    unfold TDist.logNormalizer
    norm_num [Gamma_one, Gamma_one_half_eq, log_sqrt pi_pos.le]
    ring
  have hc : TDist.logLik ![-100,100] 100 1 1 = -(2*log π+log 40001) := by
    norm_num [TDist.logLik, Fin.sum_univ_two, hC]
    ring
  rw [TDist.likelihood, hc, exp_neg, exp_add,
    show 2 * log π = (2 : ℕ) * log π from rfl, exp_nat_mul, exp_log pi_pos,
    exp_log (by norm_num : (0 : ℝ) < 40001)]

private theorem lst_open_width_ties :
    ∃ R > (100 : ℝ), ∀ b h : ℝ, 100 < h → h < R →
      let D := (univ : Set ℝ) ×ˢ Ici (1 : ℝ)
      let L := fun p : ℝ × ℝ ↦ TDist.likelihood ![b-h,b+h] p.1 p.2 1
      ∃ m q : ℝ, m ≠ 0 ∧ 1 ≤ q ∧ IsMaxOn L D (b+m,q) ∧ IsMaxOn L D (b-m,q) := by
  let D := (univ : Set ℝ) ×ˢ Ici (1 : ℝ)
  let y₀ : Fin 2 → ℝ := ![-100,100]
  let L (h : ℝ) (p : ℝ × ℝ) := TDist.likelihood ![-h,h] p.1 p.2 1
  let p₀ : ℝ × ℝ := (sqrt 9999,1)
  let W (h : ℝ) := L h p₀
  let G := exp (-10000 : ℝ)
  have hM : IsMaxOn (L 100) D p₀ := by
    have hh := (Student2WidthWitness.lst_fixed_scale_reflected_pair p₀).mpr
      ⟨rfl,Or.inl rfl⟩
    exact fun p hp ↦ exp_le_exp.mpr (@hh.2 p hp)
  have hG : G < W 100 := by
    have hE : (16 : ℝ)*40001 < exp (10000 : ℝ) := by
      have H := sum_le_exp_of_nonneg (by norm_num : (0:ℝ)≤10000) 3
      norm_num [Finset.sum_range_succ,Nat.factorial_succ] at H
      linarith
    have hW : (π^2*40001)⁻¹ ≤ W 100 := by
      rw [← pair_lst_one_at_endpoint]
      exact @hM (100,1) ⟨trivial,le_rfl⟩
    dsimp only [G]
    rw [exp_neg]
    refine ((inv_lt_inv₀ (exp_pos _) (by positivity)).mpr hE).trans_le ?_
    refine ((inv_le_inv₀ (by positivity) (by positivity)).mpr ?_).trans hW
    have hp : π^2 ≤ (16 : ℝ) := by
      rw [← show (4 : ℝ)^2 = 16 by norm_num]
      exact pow_le_pow_left₀ pi_pos.le pi_lt_four.le 2
    exact mul_le_mul_of_nonneg_right hp (by norm_num)
  have hc (v : ℝ) (hv : 1 ≤ v) : L 100 (0,v) < W 100 := by
    refine lt_of_le_of_ne (@hM (0,v) ⟨trivial,hv⟩) ?_
    intro he
    have hm : IsMaxOn (L 100) D (0,v) := fun p hp ↦ (@hM p hp).trans_eq he.symm
    have hlog : IsMaxOn (fun p : ℝ × ℝ ↦ TDist.logLik y₀ p.1 p.2 1) D (0,v) :=
      fun p hp ↦ exp_le_exp.mp (@hm p hp)
    have H := (Student2WidthWitness.lst_fixed_scale_reflected_pair (0,v)).mp
      ⟨⟨trivial,hv⟩,hlog⟩
    have hpos : 0 < sqrt (9999 : ℝ) := sqrt_pos.mpr (by norm_num)
    rcases H.2 with h | h <;> linarith
  have hgap : ∃ B : ℝ, G ≤ B ∧ B < W 100 ∧ ∀ v ≥ 1, L 100 (0,v) ≤ B := by
    let C := (G+W 100)/2
    have hC : G < C := by dsimp [C]; linarith only [hG]
    have hC' : C < W 100 := by dsimp [C]; linarith only [hG]
    have ht := Student2Normal.moving_normal_face y₀ (m := fun _ : ℝ ↦ 0) (v := id)
      zero_lt_one tendsto_const_nhds tendsto_const_nhds tendsto_id
    have hG₀ : (∏ i, TDist.normalDensity 0 1 (y₀ i)) ≤ G := by
      simpa only [G, y₀, show -(100 : ℝ)^2 = -10000 by norm_num] using
        pair_normal_bound 100 0
    obtain ⟨A,hA⟩ := eventually_atTop.mp (ht.eventually_lt_const (hG₀.trans_lt hC))
    have hCts : ContinuousOn (fun v ↦ L 100 (0,v)) (Ici 1) :=
      centered_lik_continuous y₀ 0 (fun v (h : v ∈ Ici (1:ℝ)) ↦ zero_lt_one.trans_le h)
        (s := fun _ ↦ 1) continuous_const (fun _ _ ↦ zero_lt_one)
    let J := Icc (1 : ℝ) (max A 1)
    have hJ : J ⊆ Ici 1 := fun _ h ↦ h.1
    have hne : J.Nonempty := ⟨1,le_rfl,le_max_right _ _⟩
    obtain ⟨q,hq,hm⟩ := isCompact_Icc.exists_isMaxOn hne (hCts.mono hJ)
    refine ⟨max C (L 100 (0,q)), hC.le.trans (le_max_left _ _),
      max_lt hC' (hc q hq.1), fun v hv ↦ ?_⟩
    by_cases hv' : v ≤ max A 1
    · exact (hm ⟨hv,hv'⟩).trans (le_max_right _ _)
    · exact (hA v ((le_max_left _ _).trans (lt_of_not_ge hv').le)).le.trans (le_max_left _ _)
  obtain ⟨B,hGB,hB,hcenter⟩ := hgap
  have hW : Continuous W := by
    unfold W L TDist.likelihood TDist.logLik
    have term {g : ℝ → ℝ} (hg : Continuous g) :
        Continuous (fun h ↦ TDist.logNormalizer 1 - log 1 -
          (1+1)/2 * log (1+(g h-sqrt 9999)^2/(1*1^2))) := by
      refine continuous_const.sub (continuous_const.mul (Continuous.log ?_ ?_))
      · fun_prop
      · intro
        positivity
    simp only [p₀, Fin.sum_univ_two, Matrix.cons_val_zero, Matrix.cons_val_one]
    exact continuous_exp.comp ((term continuous_neg).add (term continuous_id))
  have hWt : Tendsto W (𝓝[>] 100) (𝓝 (W 100)) :=
    hW.continuousAt.tendsto.mono_left nhdsWithin_le_nhds
  have hev : ∀ᶠ h in 𝓝[>] (100 : ℝ), B < W h := hWt.eventually (Ioi_mem_nhds hB)
  obtain ⟨R,hR,hW'⟩ := (nhdsGT_basis (100 : ℝ)).eventually_iff.mp hev
  refine ⟨R,hR,fun b h hh hr ↦ ?_⟩
  have hwit : B < W h := hW' ⟨hh,hr⟩
  have hG' (m : ℝ) : (∏ i, TDist.normalDensity m 1 ((![-h,h] : Fin 2 → ℝ) i)) ≤ B :=
    (pair_normal_bound h m).trans ((exp_le_exp.mpr (by nlinarith)).trans hGB)
  have hc' (v : ℝ) (hv : 1 ≤ v) : L h (0,v) ≤ B := by
    refine le_trans ?_ (hcenter v hv)
    have hv' : 0 < v := zero_lt_one.trans_le hv
    have hh' : (100:ℝ)^2 ≤ h^2 := by nlinarith
    have hlog : log (1+100^2/(v*1^2)) ≤ log (1+h^2/(v*1^2)) :=
      log_le_log (by positivity)
        (by gcongr)
    have hl := mul_le_mul_of_nonneg_left hlog (show 0 ≤ (v+1)/2 by positivity)
    apply exp_le_exp.mpr
    simp only [TDist.logLik, Fin.sum_univ_two, Matrix.cons_val_zero,
      Matrix.cons_val_one, sub_zero, neg_sq]
    linarith
  obtain ⟨⟨m,q⟩,hp,hm⟩ : ∃ p ∈ D, IsMaxOn (L h) D p := by
    by_contra hn
    have H := ((Student2Free.lst_held_scale_decision ![-h,h] (by decide) zero_lt_one).2.2.mp hn).2
    have hh := H p₀ ⟨trivial,le_rfl⟩
    exact hwit.not_ge (hh.le.trans (hG' _))
  have hm0 : m ≠ 0 := by
    intro he
    subst m
    exact hwit.not_ge ((@hm p₀ ⟨trivial,le_rfl⟩).trans (hc' q hp.2))
  refine ⟨m,q,hm0,hp.2,?_,?_⟩
  · intro p hp'
    change TDist.likelihood ![b-h,b+h] p.1 p.2 1 ≤
      TDist.likelihood ![b-h,b+h] (b+m) q 1
    rw [← show b+(p.1-b) = p.1 by ring, pair_lst_shift b h (p.1-b), pair_lst_shift b h m]
    exact @hm (p.1-b,p.2) hp'
  · intro p hp'
    change TDist.likelihood ![b-h,b+h] p.1 p.2 1 ≤
      TDist.likelihood ![b-h,b+h] (b-m) q 1
    rw [← show b+(p.1-b) = p.1 by ring, pair_lst_shift b h (p.1-b),
      show b-m = b+(-m) by ring, pair_lst_shift b h (-m), pair_lst_reflect]
    exact @hm (p.1-b,p.2) hp'

/-- Weighted finite uniqueness including the fitted Cauchy floor, the
exact held-scale attainment test, and the full reflected optimizer set
at the prescribed pair and reflected maxima on an open two-observation
region. -/
theorem lst_sigma {s : ℝ} (hs : 0 < s)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ᵐ x : Fin n → ℝ ∂volume, 4 ≤ (Finset.univ.image x).card →
      let D := (univ : Set ℝ) ×ˢ Ici (1 : ℝ)
      let L := fun p : ℝ × ℝ ↦ TDist.likelihood (expanded w x) p.1 p.2 s
      (∃ p ∈ D, IsMaxOn L D p) →
      (∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
      ∀ p ∈ D, IsMaxOn L D p → ∀ b,
        (∏ i, TDist.normalDensity b s (expanded w x i)) < L p) ∧
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let N := Fintype.card (Σ i, Fin (w i))
      let D := (univ : Set ℝ) ×ˢ Ici (1 : ℝ)
      let L := fun p : ℝ × ℝ ↦ TDist.likelihood y p.1 p.2 s
      let G := ∏ i, TDist.normalDensity ((∑ j, y j) / N) s (y i)
      (∃ p ∈ D, IsMaxOn L D p) ↔ ∃ p ∈ D,
        ((1 < p.2 ∧ fderiv ℝ (fun q : ℝ × ℝ ↦ TDist.logLik y q.1 q.2 s) p = 0) ∨
          (p.2 = 1 ∧ ∀ b, TDist.likelihood y b 1 s ≤ L p)) ∧ G ≤ L p) ∧
    (∀ p : ℝ × ℝ,
      let D := (univ : Set ℝ) ×ˢ Ici (1 : ℝ)
      let L := fun z : ℝ × ℝ ↦ TDist.logLik ![-100,100] z.1 z.2 1
      (p ∈ D ∧ IsMaxOn L D p) ↔
        p.2 = 1 ∧ (p.1 = sqrt 9999 ∨ p.1 = -sqrt 9999)) ∧
    (∃ R > (100 : ℝ), ∀ b h : ℝ, 100 < h → h < R →
      let D := (univ : Set ℝ) ×ˢ Ici (1 : ℝ)
      let L := fun p : ℝ × ℝ ↦ TDist.likelihood ![b-h,b+h] p.1 p.2 1
      ∃ m q : ℝ, m ≠ 0 ∧ 1 ≤ q ∧ IsMaxOn L D (b+m,q) ∧ IsMaxOn L D (b-m,q)) := by
  refine ⟨?_, fun x ↦ (Student2Free.lst_held_scale_decision (expanded w x)
    (expanded_pos w hw hn) hs).2.1,
    Student2WidthWitness.lst_fixed_scale_reflected_pair, lst_open_width_ties⟩
  let V := Ici (1 : ℝ)
  let : LocallyCompactSpace V := isClosed_Ici.locallyCompactSpace
  let E := (univ : Set (ℝ × V))
  let D := (univ : Set ℝ) ×ˢ V
  let lift (p : ℝ × ℝ) (hp : p ∈ D) : ℝ × V := (p.1, ⟨p.2, hp.2⟩)
  have H := moving_envelope (D := E) isOpen_univ (m := Prod.fst)
    (v := fun p : ℝ × V ↦ (p.2 : ℝ)) (s := fun _ ↦ s)
    continuous_fst (continuous_subtype_val.comp continuous_snd) continuous_const
    (fun p _ ↦ zero_lt_one.trans_le p.2.property) (fun _ _ ↦ hs)
    (fun _ _ _ _ hm hv _ ↦ Prod.ext hm (Subtype.ext hv)) w hw hn
  have HN := moving_gaussian (D := E) isOpen_univ (F := (univ : Set ℝ)) isOpen_univ
    (m := Prod.fst) (v := fun p : ℝ × V ↦ (p.2 : ℝ)) (s := fun _ ↦ s)
    continuous_fst (continuous_subtype_val.comp continuous_snd) continuous_const
    (fun p _ ↦ zero_lt_one.trans_le p.2.property) (fun _ _ ↦ hs)
    (M := id) (S := fun _ ↦ s) continuous_id continuous_const (fun _ _ ↦ hs) w hw hn
  filter_upwards [H,HN] with x hx hnx hlevels
  dsimp only
  have transfer (p : ℝ × ℝ) (hp : p ∈ D)
      (hm : IsMaxOn (fun u : ℝ × ℝ ↦ TDist.likelihood (expanded w x) u.1 u.2 s) D p) :
      IsMaxOn (fun u : ℝ × V ↦ TDist.likelihood (expanded w x) u.1 u.2 s) E (lift p hp) :=
    fun u _ ↦ @hm (u.1, (u.2 : ℝ)) ⟨trivial, u.2.property⟩
  rintro ⟨p, hp, hm⟩
  refine ⟨⟨p, ⟨hp, hm⟩, fun q ⟨hq, hqm⟩ ↦ ?_⟩, ?_⟩
  · have h := hx hlevels (lift q hq) trivial (lift p hp) trivial
      (transfer q hq hqm) (transfer p hp hm)
    exact congrArg (fun z : ℝ × V ↦ (z.1, (z.2 : ℝ))) h
  · intro p hp hm b
    have hbound (q : ℝ) (_ : q ∈ (univ : Set ℝ)) :
        (∏ i, TDist.normalDensity q s (expanded w x i)) ≤
          TDist.likelihood (expanded w x) p.1 p.2 s := by
      apply normal_le_of_bound (expanded w x) q hs
      filter_upwards [eventually_ge_atTop (1 : ℝ)] with v hv
      exact @hm (q,v) ⟨trivial,hv⟩
    exact hnx hlevels (lift p hp) trivial (transfer p hp hm) hbound b trivial

/-- Weighted finite uniqueness, the exact fitted-domain attainment test
and nonattainment on all samples with at most two levels.
Deviations: the replicated crossing witness is in `CX2StudentPath.lst_all_free`. -/
theorem lst_all_free (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ᵐ x : Fin n → ℝ ∂volume, 4 ≤ (Finset.univ.image x).card →
      let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.2.1 ∧ 1 ≤ p.2.2}
      let L := fun p : ℝ × ℝ × ℝ ↦ TDist.likelihood (expanded w x) p.1 p.2.2 p.2.1
      (∃ p ∈ D, IsMaxOn L D p) →
      (∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
      ∀ p ∈ D, IsMaxOn L D p →
        (∀ b s, 0 < s → (∏ i, TDist.normalDensity b s (expanded w x i)) < L p) ∧
        ∀ b, TDist.exponent (expanded w x) b 1 = 0 →
          exp (TDist.collapseLogValue (expanded w x) b 1) < L p) ∧
    (∀ x : Fin n → ℝ,
      let y := expanded w x
      let N := Fintype.card (Σ i, Fin (w i))
      let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.2.1 ∧ 1 ≤ p.2.2}
      let L := fun p : ℝ × ℝ × ℝ ↦ TDist.likelihood y p.1 p.2.2 p.2.1
      let F : Set ℝ := {z | (∃ b s, 0 < s ∧ z = ∏ i, TDist.normalDensity b s (y i)) ∨
        (∃ b, TDist.exponent y b 1 = 0 ∧ z = exp (TDist.collapseLogValue y b 1))}
      (∃ p ∈ D, IsMaxOn L D p) ↔ (∀ b, 2 * TDist.multiplicity y b ≤ N) ∧ ∃ p ∈ D,
        ((1 < p.2.2 ∧
            fderiv ℝ (fun z : ℝ × ℝ × ℝ ↦ TDist.logLik y z.1 z.2.2 z.2.1) p = 0) ∨
          (p.2.2 = 1 ∧ ∀ b s, 0 < s → TDist.likelihood y b 1 s ≤ L p)) ∧ sSup F ≤ L p) ∧
    (∀ x : Fin n → ℝ, ∀ a b : ℝ, (∀ i, x i = a ∨ x i = b) →
      let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.2.1 ∧ 1 ≤ p.2.2}
      let L := fun p : ℝ × ℝ × ℝ ↦ TDist.likelihood (expanded w x) p.1 p.2.2 p.2.1
      ¬ ∃ p ∈ D, IsMaxOn L D p) := by
  refine ⟨?_, fun x ↦ (Student2Free.lst_all_free_decision (expanded w x)
    (expanded_pos w hw hn)).2.1, fun x _ _ hx ↦ Student2WidthWitness.lst_at_most_two_levels_no_fit
      (expanded w x) (expanded_pos w hw hn) (fun _ ↦ hx _)⟩
  let V := Ici (1 : ℝ)
  let : LocallyCompactSpace V := isClosed_Ici.locallyCompactSpace
  let E : Set (ℝ × ℝ × V) := {p | 0 < p.2.1}
  let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.2.1 ∧ 1 ≤ p.2.2}
  let lift (p : ℝ × ℝ × ℝ) (hp : p ∈ D) : ℝ × ℝ × V :=
    (p.1, p.2.1, ⟨p.2.2, hp.2⟩)
  have hE : IsOpen E := isOpen_lt continuous_const (continuous_fst.comp continuous_snd)
  have H := moving_envelope hE (m := Prod.fst)
    (v := fun p : ℝ × ℝ × V ↦ (p.2.2 : ℝ)) (s := fun p ↦ p.2.1)
    continuous_fst (continuous_subtype_val.comp (continuous_snd.comp continuous_snd))
    (continuous_fst.comp continuous_snd)
    (fun p _ ↦ zero_lt_one.trans_le p.2.2.property) (fun _ hp ↦ hp)
    (fun _ _ _ _ hm hv hs ↦ Prod.ext hm (Prod.ext hs (Subtype.ext hv))) w hw hn
  let F := (univ : Set ℝ) ×ˢ Ioi (0 : ℝ)
  have HF : IsOpen F := isOpen_univ.prod isOpen_Ioi
  have HN := moving_gaussian hE HF (m := Prod.fst)
    (v := fun p : ℝ × ℝ × V ↦ (p.2.2 : ℝ)) (s := fun p ↦ p.2.1)
    continuous_fst (continuous_subtype_val.comp (continuous_snd.comp continuous_snd))
    (continuous_fst.comp continuous_snd)
    (fun p _ ↦ zero_lt_one.trans_le p.2.2.property) (fun _ hp ↦ hp)
    (M := Prod.fst) (S := Prod.snd) continuous_fst continuous_snd (fun _ h ↦ h.2) w hw hn
  have HC := moving_collapse hE (m := Prod.fst) (v := fun p : ℝ × ℝ × V ↦ (p.2.2 : ℝ))
    (s := fun p ↦ p.2.1) continuous_fst
    (continuous_subtype_val.comp (continuous_snd.comp continuous_snd))
    (continuous_fst.comp continuous_snd)
    (fun p _ ↦ zero_lt_one.trans_le p.2.2.property) (fun _ hp ↦ hp)
    w hw hn zero_lt_one 4 (Or.inl le_rfl)
  filter_upwards [H,HN,HC] with x hx hnx hcx hlevels
  dsimp only
  have transfer (p : ℝ × ℝ × ℝ) (hp : p ∈ D)
      (hm : IsMaxOn (fun u : ℝ × ℝ × ℝ ↦ TDist.likelihood (expanded w x) u.1 u.2.2 u.2.1) D p) :
      IsMaxOn (fun u : ℝ × ℝ × V ↦ TDist.likelihood (expanded w x) u.1 u.2.2 u.2.1) E (lift p hp) :=
    fun u hu ↦ @hm (u.1, u.2.1, (u.2.2 : ℝ)) ⟨hu, u.2.2.property⟩
  rintro ⟨p, hp, hm⟩
  refine ⟨⟨p, ⟨hp, hm⟩, fun q ⟨hq, hqm⟩ ↦ ?_⟩, ?_⟩
  · have h := hx hlevels (lift q hq) hq.1 (lift p hp) hp.1 (transfer q hq hqm) (transfer p hp hm)
    exact congrArg (fun z : ℝ × ℝ × V ↦ (z.1, z.2.1, (z.2.2 : ℝ))) h
  · intro p hp hm
    constructor
    · intro b s hs
      have hbound (q : ℝ × ℝ) (hq : q ∈ F) :
          (∏ i, TDist.normalDensity q.1 q.2 (expanded w x i)) ≤
            TDist.likelihood (expanded w x) p.1 p.2.2 p.2.1 := by
        apply normal_le_of_bound (expanded w x) q.1 hq.2
        filter_upwards [eventually_ge_atTop (1 : ℝ)] with v hv
        exact @hm (q.1,q.2,v) ⟨hq.2,hv⟩
      exact hnx hlevels (lift p hp) hp.1 (transfer p hp hm) hbound (b,s) ⟨trivial,hs⟩
    · intro b he
      exact hcx hlevels (lift p hp) hp.1 (transfer p hp hm) b he
        (collapse_le_of_bound (expanded w x) b zero_lt_one he
          (fun s hs ↦ @hm (b,s,1) ⟨hs,le_rfl⟩))

private theorem centered_envelope {P : Type*} [TopologicalSpace P] [LocallyCompactSpace P]
    [SecondCountableTopology P] {D : Set P} (hD : IsOpen D) (b : ℝ) (k : ℕ)
    {v s : P → ℝ} (hv : Continuous v) (hs : Continuous s)
    (hvpos : ∀ p ∈ D, 0 < v p) (hspos : ∀ p ∈ D, 0 < s p)
    (inj : ∀ p ∈ D, ∀ q ∈ D, v p = v q → s p = s q → p = q)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    ∀ᵐ x : Fin n → ℝ ∂volume,
      (∃ i j, x i ≠ b ∧ x j ≠ b ∧ (x i-b)^2 ≠ (x j-b)^2) →
      ∀ p ∈ D, ∀ q ∈ D,
      IsMaxOn (fun u ↦ TDist.likelihood (withCenter w x b k) b (v u) (s u)) D p →
      IsMaxOn (fun u ↦ TDist.likelihood (withCenter w x b k) b (v u) (s u)) D q → p = q := by
  let W := ∑ i, (w i : ℝ)
  let g : P → ℝ := fun p ↦ log (TDist.density b (v p) (s p) b)
  let c : P → ℝ := fun p ↦ k * g p / W
  have hW : 0 < W := Finset.sum_pos (fun i _ ↦ by exact_mod_cast hw i)
    ⟨⟨0, hn⟩, Finset.mem_univ _⟩
  have hg : ContinuousOn g D := by
    let lift : P → P × ℝ := fun p ↦ (p,b)
    have hl : Continuous lift := continuous_id.prodMk continuous_const
    have hmaps : MapsTo lift D (D ×ˢ (univ : Set ℝ)) := fun _ hp ↦ ⟨hp, trivial⟩
    have hr : ContinuousOn (fun z : P × ℝ ↦ log (TDist.density b (v z.1) (s z.1) z.2))
        (D ×ˢ (univ : Set ℝ)) :=
      (chart_regular (D := D) (m := fun _ ↦ b) continuous_const hv hs hvpos hspos).1
    change ContinuousOn ((fun z : P × ℝ ↦ log (TDist.density b (v z.1) (s z.1) z.2)) ∘ lift) D
    exact hr.comp (f := lift) hl.continuousOn hmaps
  have hc : ContinuousOn c D := (continuousOn_const.mul hg).div_const W
  have H := envelope_additive hD (m := fun _ ↦ b) continuous_const hv hs hvpos hspos hc w hw hn
    (fun x ↦ ∃ i j, x i ≠ b ∧ x j ≠ b ∧ (x i-b)^2 ≠ (x j-b)^2) (by
      rintro x ⟨i,j,hi,hj,hgap⟩ p hp q hq he
      have hpv := hvpos p hp
      have hqv := hvpos q hq
      have hps := hspos p hp
      have hqs := hspos q hq
      have ⟨ha, hQ⟩ := student_common_center_score_separation
        (by positivity : 0 < v p + 1) (by positivity : 0 < v p * s p^2)
        (by positivity : 0 < v q * s q^2) hi hj hgap (he i) (he j)
      have hv' := add_right_cancel ha
      rw [← hv'] at hQ
      exact inj p hp q hq hv' (scale_injective hpv hps hqs hQ))
  have hval (x : Fin n → ℝ) (p : P) :
      TDist.logLik (withCenter w x b k) b (v p) (s p) =
        TDist.logLik (expanded w x) b (v p) (s p) + W * c p := by
    have hconst : W * c p = k * g p := by dsimp [c]; field_simp
    unfold TDist.logLik
    rw [Fin.sum_univ_add, hconst]
    simp [withCenter, g, TDist.density, mul_sub]
  filter_upwards [H] with x hx hlevels p hp q hq hpM hqM
  apply hx hlevels p hp q hq
  · intro u hu
    change TDist.logLik (expanded w x) b (v u) (s u) + W * c u ≤
      TDist.logLik (expanded w x) b (v p) (s p) + W * c p
    rw [← hval, ← hval]
    exact exp_le_exp.mp (@hpM u hu)
  · intro u hu
    change TDist.logLik (expanded w x) b (v u) (s u) + W * c u ≤
      TDist.logLik (expanded w x) b (v q) (s q) + W * c q
    rw [← hval, ← hval]
    exact exp_le_exp.mp (@hqM u hu)

/-- Weighted finite uniqueness at a held mean and the exact attainment
test, allowing any fixed count at the mean.
Deviations: the replicated crossing is open. -/
theorem std_mean (b : ℝ) (k : ℕ) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ᵐ x : Fin n → ℝ ∂volume,
      (∃ i j, x i ≠ b ∧ x j ≠ b ∧ (x i-b)^2 ≠ (x j-b)^2) →
      let D := Ioi (0 : ℝ) ×ˢ Ioi (2 : ℝ)
      let L := fun p : ℝ × ℝ ↦ TDist.likelihood (withCenter w x b k) b p.2 p.1
      (∃ p ∈ D, IsMaxOn L D p) →
      (∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
      ∀ p ∈ D, IsMaxOn L D p →
        (∀ a > 0, (∏ i, TDist.normalDensity b a (withCenter w x b k i)) < L p ∧
          TDist.likelihood (withCenter w x b k) b 2 a < L p) ∧
        (TDist.exponent (withCenter w x b k) b 2 = 0 →
          exp (TDist.collapseLogValue (withCenter w x b k) b 2) < L p)) ∧
    (∀ x : Fin n → ℝ,
      let y := withCenter w x b k
      let D := Ioi (0 : ℝ) ×ˢ Ioi (2 : ℝ)
      let L := fun p : ℝ × ℝ ↦ TDist.likelihood y b p.2 p.1
      let E := TDist.exponent y b 2
      let F : Set ℝ := {z | (∃ a > 0, z = ∏ i, TDist.normalDensity b a (y i)) ∨
        (∃ a > 0, z = TDist.likelihood y b 2 a) ∨
        (E = 0 ∧ z = exp (TDist.collapseLogValue y b 2))}
      (∃ p ∈ D, IsMaxOn L D p) ↔ 0 ≤ E ∧ ∃ p ∈ D,
        fderiv ℝ (fun q : ℝ × ℝ ↦ TDist.logLik y b q.2 q.1) p = 0 ∧ sSup F ≤ L p) := by
  refine ⟨?_, fun x ↦ (Student2Free.std_held_mean_decision (withCenter w x b k)
    (by have := expanded_pos w hw hn; omega) b).2.1⟩
  let D := Ioi (0 : ℝ) ×ˢ Ioi (2 : ℝ)
  let V := Ici (2 : ℝ)
  let : LocallyCompactSpace V := isClosed_Ici.locallyCompactSpace
  let E := Ioi (0 : ℝ) ×ˢ (univ : Set V)
  let lift (p : ℝ × ℝ) (hp : p ∈ D) : ℝ × V := (p.1, ⟨p.2,hp.2.le⟩)
  have hE : IsOpen E := isOpen_Ioi.prod isOpen_univ
  have hCv : Continuous (fun p : ℝ × V ↦ (p.2 : ℝ)) :=
    continuous_subtype_val.comp continuous_snd
  have H := centered_envelope hE b k (v := fun p ↦ (p.2 : ℝ)) (s := Prod.fst)
    hCv continuous_fst (fun p _ ↦ zero_lt_two.trans_le p.2.property) (fun _ h ↦ h.1)
    (fun _ _ _ _ hv hs ↦ Prod.ext hs (Subtype.ext hv)) w hw hn
  have HN := centered_gaussian hE (F := Ioi 0) isOpen_Ioi (v := fun p ↦ (p.2 : ℝ))
    (s := Prod.fst) hCv continuous_fst (fun p _ ↦ zero_lt_two.trans_le p.2.property)
    (fun _ h ↦ h.1) (S := id) continuous_id (fun _ h ↦ h) b k w hw hn
  have HC := centered_collapse hE (v := fun p ↦ (p.2 : ℝ)) (s := Prod.fst)
    hCv continuous_fst (fun p _ ↦ zero_lt_two.trans_le p.2.property)
    (fun _ h ↦ h.1) b k w hw hn zero_lt_two
  filter_upwards [H,HN,HC] with x hx hnx hcx hlevels
  dsimp only
  let y := withCenter w x b k
  let L := fun p : ℝ × ℝ ↦ TDist.likelihood y b p.2 p.1
  let L' := fun p : ℝ × V ↦ TDist.likelihood y b p.2 p.1
  have two (p : ℝ × ℝ) (hm : IsMaxOn L D p) (a : ℝ) (ha : 0 < a) :
      TDist.likelihood y b 2 a ≤ L p :=
    two_le_of_bound y b ha (fun v hv ↦ @hm (a,v) ⟨ha,hv⟩)
  have transfer (p : ℝ × ℝ) (hp : p ∈ D) (hm : IsMaxOn L D p) :
      IsMaxOn L' E (lift p hp) := by
    intro u hu
    change TDist.likelihood y b u.2 u.1 ≤ L p
    rcases u.2.property.eq_or_lt with hv | hv
    · rw [← hv]
      exact two p hm u.1 hu.1
    · exact @hm (u.1,(u.2 : ℝ)) ⟨hu.1,hv⟩
  rintro ⟨p, hp, hm⟩
  refine ⟨⟨p, ⟨hp, hm⟩, fun q ⟨hq,hqm⟩ ↦ ?_⟩, ?_⟩
  · have he := hx hlevels (lift q hq) ⟨hq.1,trivial⟩ (lift p hp) ⟨hp.1,trivial⟩
      (transfer q hq hqm) (transfer p hp hm)
    exact congrArg (fun z : ℝ × V ↦ (z.1, (z.2 : ℝ))) he
  · intro p hp hm
    constructor
    · intro a ha
      have normal (r : ℝ) (hr : 0 < r) :
          (∏ i, TDist.normalDensity b r (y i)) ≤ L p := by
        apply normal_le_of_bound y b hr
        filter_upwards [eventually_gt_atTop (2 : ℝ)] with v hv
        exact @hm (r,v) ⟨hr,hv⟩
      have hn' := hnx hlevels (lift p hp) ⟨hp.1,trivial⟩ (transfer p hp hm) normal a ha
      refine ⟨hn', lt_of_le_of_ne (two p hm a ha) ?_⟩
      intro h
      let q : ℝ × V := (a,⟨2,le_rfl⟩)
      have hqm : IsMaxOn L' E q := fun u hu ↦ (transfer p hp hm hu).trans_eq h.symm
      have he := hx hlevels q ⟨ha,trivial⟩ (lift p hp) ⟨hp.1,trivial⟩ hqm (transfer p hp hm)
      exact (ne_of_lt hp.2) (congrArg (fun z : ℝ × V ↦ (z.2 : ℝ)) he)
    · intro he
      exact hcx hlevels (lift p hp) ⟨hp.1,trivial⟩ (transfer p hp hm) he
        (collapse_le_of_bound y b zero_lt_two he (fun a ha ↦ two p hm a ha))

private theorem one_radius_no_fit {N : ℕ} (y : Fin N → ℝ) (hN : 0 < N)
    (b r : ℝ) (hr : 0 < r) (hy : ∀ i, (y i - b) ^ 2 = r ^ 2) :
    let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
    let L := fun p : ℝ × ℝ ↦ TDist.likelihood y b p.1 p.2
    ¬ ∃ p ∈ D, IsMaxOn L D p := by
  dsimp only
  rintro ⟨p, hp, hm⟩
  obtain ⟨v,hv,ht⟩ := Student2WidthWitness.lst_held_location_one_magnitude_escape
    y hN hr (show 0 < p.1 from hp.1) (show 0 < p.2 from hp.2) hy
  exact ht.not_ge (@hm (v,r) ⟨hp.1.trans hv,hr⟩)

private theorem centered_escape {N : ℕ} (y : Fin N → ℝ) (hN : 0 < N) (b : ℝ)
    (hbad : ¬ ∃ i j, y i ≠ b ∧ y j ≠ b ∧ (y i-b)^2 ≠ (y j-b)^2) :
    let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
    let L := fun p : ℝ × ℝ ↦ TDist.likelihood y b p.1 p.2
    ¬ ∃ p ∈ D, IsMaxOn L D p := by
  let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
  let L := fun p : ℝ × ℝ ↦ TDist.likelihood y b p.1 p.2
  change ¬ ∃ p ∈ D, IsMaxOn L D p
  by_cases h : ∃ i, y i = b
  · intro hM
    obtain ⟨p, hp, hm⟩ := hM
    apply ((Student2MovingCollapse.lst_held_location_failure.{0,0,0,0,0} y hN b).1.mpr h)
    exact ⟨L p, fun z ⟨q,hq,he⟩ ↦ he ▸ hm hq⟩
  · let i : Fin N := ⟨0,hN⟩
    have hne (j : Fin N) : y j ≠ b := fun hj ↦ h ⟨j,hj⟩
    let r := |y i-b|
    have hr : 0 < r := abs_pos.mpr (sub_ne_zero.mpr (hne i))
    apply one_radius_no_fit y hN b r hr
    intro j
    rw [show r^2 = (y i-b)^2 by exact sq_abs _]
    by_contra hj
    exact hbad ⟨j,i,hne j,hne i,hj⟩

/-- Weighted finite uniqueness at two nonzero radii and pointwise escape
on all remaining samples. Contacts cause unbounded likelihood. Without
contacts, the matched normal is the exact supremum when no fit attains.
Deviations: the replicated crossing is in `CX2StudentPath.lst_mu`. -/
theorem lst_mu (b : ℝ) (k : ℕ) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ᵐ x : Fin n → ℝ ∂volume,
      (∃ i j, x i ≠ b ∧ x j ≠ b ∧ (x i-b)^2 ≠ (x j-b)^2) →
      let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
      let L := fun p : ℝ × ℝ ↦ TDist.likelihood (withCenter w x b k) b p.1 p.2
      (∃ p ∈ D, IsMaxOn L D p) →
      (∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
      ∀ p ∈ D, IsMaxOn L D p → ∀ a > 0,
        (∏ i, TDist.normalDensity b a (withCenter w x b k i)) < L p) ∧
    (∀ x : Fin n → ℝ,
      let y := withCenter w x b k
      let N := Fintype.card (Σ i, Fin (w i)) + k
      let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
      let L := fun p : ℝ × ℝ ↦ TDist.likelihood y b p.1 p.2
      ((¬ BddAbove (L '' D)) ↔ ∃ i, y i = b) ∧
      ((∀ i, y i ≠ b) → (¬ ∃ p ∈ D, IsMaxOn L D p) →
        IsLUB (L '' D) (SkewLSHalfT.normalFace y b / (2 : ℝ)^N)) ∧
      ((¬ ∃ i j, y i ≠ b ∧ y j ≠ b ∧ (y i-b)^2 ≠ (y j-b)^2) →
        ¬ ∃ p ∈ D, IsMaxOn L D p) ∧
      ((∃ p ∈ D, IsMaxOn L D p) ↔ (∀ i, y i ≠ b) ∧ ∃ v > 0, ∃ a > 0,
        TDist.scaleScore y b v a = 0 ∧
        HasDerivAt (fun u ↦ TDist.likelihood y b u a) 0 v ∧
        SkewLSHalfT.normalFace y b / (2 : ℝ)^N ≤ L (v,a))) := by
  refine ⟨?_, ?_⟩
  · let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
    have hD : IsOpen D := isOpen_Ioi.prod isOpen_Ioi
    have H := centered_envelope hD b k (v := Prod.fst) (s := Prod.snd)
      continuous_fst continuous_snd (fun _ h ↦ h.1) (fun _ h ↦ h.2)
      (fun _ _ _ _ hv hs ↦ Prod.ext hv hs) w hw hn
    have HN := centered_gaussian hD (F := Ioi 0) isOpen_Ioi
      (v := Prod.fst) (s := Prod.snd) continuous_fst continuous_snd
      (fun _ h ↦ h.1) (fun _ h ↦ h.2) (S := id) continuous_id (fun _ h ↦ h) b k w hw hn
    filter_upwards [H,HN] with x hx hnx hlevels
    dsimp only
    rintro ⟨p, hp, hm⟩
    refine ⟨⟨p, ⟨hp, hm⟩, fun q ⟨hq, hqm⟩ ↦ hx hlevels q hq p hp hqm hm⟩, ?_⟩
    intro p hp hm a ha
    have normal (t : ℝ) (ht : 0 < t) :
        (∏ i, TDist.normalDensity b t (withCenter w x b k i)) ≤
          TDist.likelihood (withCenter w x b k) b p.1 p.2 := by
      apply normal_le_of_bound (withCenter w x b k) b ht
      filter_upwards [eventually_gt_atTop (0 : ℝ)] with v hv
      exact @hm (v,t) ⟨hv,ht⟩
    exact hnx hlevels p hp hm normal a ha
  · intro x
    have hN : 0 < Fintype.card (Σ i, Fin (w i)) + k := by
      have := expanded_pos w hw hn
      omega
    exact ⟨(Student2MovingCollapse.lst_held_location_failure.{0,0,0,0,0}
      (withCenter w x b k) hN b).1,
      (Student2MovingCollapse.lst_held_location_failure.{0,0,0,0,0}
        (withCenter w x b k) hN b).2.1,
      centered_escape (withCenter w x b k) hN b,
      StudentFaces.lst_held_location_criterion (withCenter w x b k) hN b⟩

/-- Weighted finite uniqueness with both moments held, joined to the
exact comparison with both ends, including the critical atom.
Deviations: the scalar replicated crossing is open. -/
theorem std_mean_sd (b : ℝ) (k : ℕ) {σ : ℝ} (hσ : 0 < σ)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ᵐ x : Fin n → ℝ ∂volume,
      (∃ i j, x i ≠ b ∧ x j ≠ b ∧ (x i-b)^2 ≠ (x j-b)^2) →
      let L := fun v ↦ exp (TDist.stdLogLik (withCenter w x b k) b v σ)
      (∃ v ∈ Ioi 2, IsMaxOn L (Ioi 2) v) →
      (∃! v, v ∈ Ioi 2 ∧ IsMaxOn L (Ioi 2) v) ∧
      ∀ v ∈ Ioi 2, IsMaxOn L (Ioi 2) v →
        (∏ i, TDist.normalDensity b σ (withCenter w x b k i)) < L v ∧
        (TDist.exponent (withCenter w x b k) b 2 = 0 →
          exp (StudentFaces.fixedSdCollapseLog (withCenter w x b k) b) < L v)) ∧
    (∀ x : Fin n → ℝ,
      let y := withCenter w x b k
      let N := Fintype.card (Σ i, Fin (w i)) + k
      let M := 3 * TDist.multiplicity y b
      let L := fun v ↦ exp (TDist.stdLogLik y b v σ)
      let C := if TDist.exponent y b 2 = 0 then exp (StudentFaces.fixedSdCollapseLog y b) else 0
      let G := ∏ i, TDist.normalDensity b σ (y i)
      (2*N < M → Tendsto L (𝓝[>] 2) atTop) ∧
      ((∃ v ∈ Ioi 2, IsMaxOn L (Ioi 2) v) ↔
        0 ≤ TDist.exponent y b 2 ∧ ∃ v > 2, HasDerivAt L 0 v ∧ max C G ≤ L v)) := by
  constructor
  · let D : Set ℝ := Ioi 2
    have hD : IsOpen D := isOpen_Ioi
    have H := centered_envelope hD b k (v := id) (s := extendedScale σ)
      continuous_id (extendedScale_continuous σ) (fun _ h ↦ zero_lt_two.trans h)
      (fun _ h ↦ by rw [extendedScale_eq h]; exact ordinaryScale_pos h hσ)
      (fun _ _ _ _ hv _ ↦ hv) w hw hn
    have HN := centered_gaussian hD (F := (univ : Set ℝ)) isOpen_univ
      (v := id) (s := extendedScale σ) continuous_id (extendedScale_continuous σ)
      (fun _ h ↦ zero_lt_two.trans h)
      (fun _ h ↦ by rw [extendedScale_eq h]; exact ordinaryScale_pos h hσ)
      (S := fun _ ↦ σ) continuous_const (fun _ _ ↦ hσ) b k w hw hn
    have HC := centered_collapse hD (v := id) (s := extendedScale σ)
      continuous_id (extendedScale_continuous σ) (fun _ h ↦ zero_lt_two.trans h)
      (fun _ h ↦ by rw [extendedScale_eq h]; exact ordinaryScale_pos h hσ)
      b k w hw hn zero_lt_two
    filter_upwards [H,HN,HC] with x hx hnx hcx hlevels
    dsimp only
    have eq (v : ℝ) (hv : v ∈ D) :
        exp (TDist.stdLogLik (withCenter w x b k) b v σ) =
          TDist.likelihood (withCenter w x b k) b v (extendedScale σ v) := by
      rw [extendedScale_eq hv, TDist.stdLogLik_eq _ _ hv hσ]
      rfl
    have transfer (v : ℝ) (hv : v ∈ D)
        (hm : IsMaxOn (fun u ↦ exp (TDist.stdLogLik (withCenter w x b k) b u σ)) D v) :
        IsMaxOn (fun u ↦ TDist.likelihood (withCenter w x b k) b u (extendedScale σ u)) D v :=
      fun u hu ↦ (eq u hu).symm.trans_le ((hm hu).trans_eq (eq v hv))
    rintro ⟨p, hp, hm⟩
    refine ⟨⟨p, ⟨hp, hm⟩, fun q ⟨hq, hqm⟩ ↦
      hx hlevels q hq p hp (transfer q hq hqm) (transfer p hp hm)⟩, ?_⟩
    intro v hv hm
    let y := withCenter w x b k
    have hbound (q : ℝ) (_ : q ∈ (univ : Set ℝ)) :
        (∏ i, TDist.normalDensity b σ (y i)) ≤
          TDist.likelihood y b v (extendedScale σ v) := by
      rw [← eq v hv]
      apply le_of_tendsto (StudentFaces.std_fixed_sd_normal y b hσ)
      exact (eventually_gt_atTop (2 : ℝ)).mono (fun u hu ↦ @hm u hu)
    constructor
    · rw [eq v hv]
      exact hnx hlevels v hv (transfer v hv hm) hbound 0 trivial
    · intro he
      have ht : StudentFaces.fixedSdCollapseLog y b = TDist.collapseLogValue y b 2 := by
        rw [fixed_sd_collapse_log, critical_collapse_log _ he]
      have hC : exp (StudentFaces.fixedSdCollapseLog y b) ≤
          exp (TDist.stdLogLik y b v σ) := by
        apply le_of_tendsto ((StudentFaces.std_fixed_sd_collapse y b hσ).2.1 he)
        have hmem : ∀ᶠ u : ℝ in 𝓝[>] 2, u ∈ Ioi (2 : ℝ) := self_mem_nhdsWithin
        exact hmem.mono (fun u hu ↦ @hm u hu)
      rw [eq v hv, ht] at hC ⊢
      exact hcx hlevels v hv (transfer v hv hm) he hC
  · intro x
    exact ⟨(Student2FixedMeanSd.std_fixed_mean_sd_ends (withCenter w x b k) b hσ).2.2.1,
      StudentFaces.std_fixed_sd_criterion (withCenter w x b k) b hσ⟩

private theorem half_max_iff {P : Type*} {N : ℕ} (y : Fin N → ℝ)
    (m v s : P → ℝ) (D : Set P) (p : P) :
    IsMaxOn (fun u ↦ SkewLSHalfT.likelihood y (m u) (v u) (s u)) D p ↔
      IsMaxOn (fun u ↦ TDist.likelihood y (m u) (v u) (s u)) D p := by
  simp only [isMaxOn_iff, SkewLSHalfT.likelihood,
    mul_le_mul_iff_right₀ (show 0 < (2 : ℝ)^N by positivity)]

private theorem not_flat_of_zero_end {f : ℝ → ℝ}
    (hzero : Tendsto f (𝓝[>] 0) (𝓝 0)) (hpos : 0 < f 1)
    (h : ∀ u > 0, ∀ v > 0, f u = f v) : False := by
  have hd : ∀ᶠ u : ℝ in 𝓝[>] 0, 0 < u := self_mem_nhdsWithin
  have ht : Tendsto f (𝓝[>] 0) (𝓝 (f 1)) :=
    tendsto_const_nhds.congr' (hd.mono (fun u hu ↦ h 1 zero_lt_one u hu))
  exact hpos.ne' (tendsto_nhds_unique ht hzero)

private theorem kernel_compact_finite {N : ℕ} (y : Fin N → ℝ) (hN : 0 < N) (b : ℝ)
    (hoff : ∀ i, y i ≠ b) {a c : ℝ} (ha : 0 < a) :
    Set.Finite {u ∈ Icc a c | deriv (Student2Half.kernelProfile y b) u = 0} := by
  have hy : ∃ i, y i ≠ b := ⟨⟨0,hN⟩,hoff _⟩
  rcases Student2Half.kernelProfile_compact_stationary y b hy (c := c) ha with hh | hflat
  · exact hh
  exfalso
  let v := Student2Half.kernelShape y b
  let s (u : ℝ) := sqrt (u/v u)
  have hN' : (0 : ℝ) < N := by exact_mod_cast hN
  have hR : Tendsto (Student2Half.residualWeight y b) (𝓝[>] 0) (𝓝 (N : ℝ)) := by
    unfold Student2Half.residualWeight
    have H (i : Fin N) :
        Tendsto (fun u ↦ (y i-b)^2/(u+(y i-b)^2)) (𝓝[>] 0) (𝓝 1) := by
      have hne : (y i-b)^2 ≠ 0 := pow_ne_zero _ (sub_ne_zero.mpr (hoff i))
      have hD : ContinuousAt (fun u : ℝ ↦ (y i-b)^2/(u+(y i-b)^2)) 0 :=
        continuousAt_const.div (continuousAt_id.add continuousAt_const) (by simpa using hne)
      have h := hD.tendsto.mono_left (show 𝓝[>] (0 : ℝ) ≤ 𝓝 0 from nhdsWithin_le_nhds)
      simpa only [zero_add, div_self hne] using h
    simpa using tendsto_finsetSum (Finset.univ : Finset (Fin N)) (fun i _ ↦ H i)
  have hv₀ : Tendsto v (𝓝[>] 0) (𝓝 0) := by
    change Tendsto (fun u ↦ (N : ℝ)/Student2Half.residualWeight y b u-1) (𝓝[>] 0) (𝓝 0)
    have H := ((tendsto_const_nhds (x := (N : ℝ))).div hR hN'.ne').sub_const (1 : ℝ)
    simpa only [div_self hN'.ne', sub_self] using
      (show Tendsto (fun u ↦ (N : ℝ)/Student2Half.residualWeight y b u-1) (𝓝[>] 0)
        (𝓝 ((N : ℝ)/N-1)) from H)
  have hu : ∀ᶠ u : ℝ in 𝓝[>] 0, 0 < u := self_mem_nhdsWithin
  have hv : Tendsto v (𝓝[>] 0) (𝓝[>] 0) :=
    tendsto_nhdsWithin_iff.mpr ⟨hv₀, hu.mono (fun u hu ↦
      (Student2Half.kernelProfile_eq_scaleProfile y b hy hu).1)⟩
  have hs : ∀ᶠ u in 𝓝[>] (0 : ℝ), 0 < s u := hu.mono (fun u hu ↦
    (Student2Half.kernelProfile_eq_scaleProfile y b hy hu).2.1)
  have ht := Student2MovingCollapse.held_location_zero_shape_vanishes y hN b hs hv (Or.inl hoff)
  have hz : Tendsto (Student2Half.kernelProfile y b) (𝓝[>] 0) (𝓝 0) := by
    change Tendsto (fun u ↦ (2 : ℝ)^N * TDist.likelihood y b (v u) (s u)) (𝓝[>] 0) (𝓝 0)
    simpa only [mul_zero] using ht.const_mul ((2 : ℝ)^N)
  exact not_flat_of_zero_end hz
    (by unfold Student2Half.kernelProfile SkewLSHalfT.likelihood TDist.likelihood; positivity)
    hflat

/-- Weighted uniqueness at a held endpoint, with exact contact and
single-magnitude escape and the unique conditional scale.
Deviations: width-stationarity is finite on positive compact intervals.
Global finiteness is in `CX2HalfT.held_mu`. -/
theorem ht_mu (b : ℝ) (k : ℕ) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, b ≤ x i) →
      (∃ i j, b < x i ∧ b < x j ∧ x i ≠ x j) →
      let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
      let L := fun p : ℝ × ℝ ↦ SkewLSHalfT.likelihood (withCenter w x b k) b p.1 p.2
      (∃ p ∈ D, IsMaxOn L D p) →
      (∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
      ∀ p ∈ D, IsMaxOn L D p → ∀ a > 0,
        (2 : ℝ)^(Fintype.card (Σ i, Fin (w i)) + k) *
          (∏ i, TDist.normalDensity b a (withCenter w x b k i)) < L p) ∧
    (∀ x : Fin n → ℝ, (∀ i, b ≤ x i) →
      let y := withCenter w x b k
      let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
      let L := fun p : ℝ × ℝ ↦ SkewLSHalfT.likelihood y b p.1 p.2
      ((¬ BddAbove (L '' D)) ↔ ∃ i, y i = b) ∧
      ((∀ i, y i ≠ b) → (¬ ∃ p ∈ D, IsMaxOn L D p) →
        IsLUB (L '' D) (SkewLSHalfT.normalFace y b)) ∧
      ((¬ ∃ i j, y i ≠ b ∧ y j ≠ b ∧ (y i-b)^2 ≠ (y j-b)^2) →
        ¬ ∃ p ∈ D, IsMaxOn L D p) ∧
      ((∀ i, y i ≠ b) → ∀ v > 0,
        ∃! s, s ∈ Ioi 0 ∧ IsMaxOn (SkewLSHalfT.logLik y b v) (Ioi 0) s) ∧
      ((∃ p ∈ D, IsMaxOn L D p) ↔ (∀ i, y i ≠ b) ∧ ∃ v > 0, ∃ a > 0,
        TDist.scaleScore y b v a = 0 ∧
        HasDerivAt (fun u ↦ SkewLSHalfT.likelihood y b u a) 0 v ∧
        SkewLSHalfT.normalFace y b ≤ L (v,a)) ∧
      ((∀ i, y i ≠ b) → ∀ a c : ℝ, 0 < a →
        Set.Finite {u ∈ Icc a c | deriv (Student2Half.kernelProfile y b) u = 0})) := by
  constructor
  · filter_upwards [(lst_mu b k w hw hn).1] with x hx _ hlevels
    dsimp only at hx ⊢
    obtain ⟨i,j,hi,hj,hij⟩ := hlevels
    have hgap : (x i-b)^2 ≠ (x j-b)^2 := by
      intro he
      exact hij (by nlinarith [sq_eq_sq_iff_eq_or_eq_neg.mp he |>.resolve_right (by linarith)])
    simp only [half_max_iff]
    intro h
    have ht := hx ⟨i,j,hi.ne',hj.ne',hgap⟩ h
    refine ⟨ht.1, ?_⟩
    intro p hp hm a ha
    exact mul_lt_mul_of_pos_left (ht.2 p hp hm a ha) (by positivity)
  · intro x hx
    dsimp only
    let y := withCenter w x b k
    have hy (i) : b ≤ y i := by
      refine Fin.addCases (motive := fun j ↦ b ≤ y j) ?_ ?_ i
      · intro j
        simpa [y, withCenter, expanded] using hx _
      · intro j
        simp [y, withCenter]
    have hN : 0 < Fintype.card (Σ i, Fin (w i)) + k := by
      have := expanded_pos w hw hn
      omega
    have h := Student2MovingCollapse.half_held_endpoint_failure.{0,0,0,0,0} y hN b hy
    refine ⟨h.1, h.2.1, ?_, ?_, StudentFaces.half_held_endpoint_criterion y hN b, ?_⟩
    · intro hbad
      simp only [half_max_iff]
      exact centered_escape y hN b hbad
    · intro hne v hv
      apply (SkewLSHalfT.held_endpoint hN y b hv).mpr
      have hxne : ∀ i, y i ≠ b := hne
      have hk : TDist.multiplicity y b = 0 := by simp [TDist.multiplicity, hxne]
      have hN' : (0 : ℝ) < Fintype.card (Σ i, Fin (w i)) + (k : ℝ) := by exact_mod_cast hN
      simp only [TDist.exponent, hk, Nat.cast_zero, sub_zero, Nat.cast_add]
      exact mul_pos hv hN'
    · intro hoff a c ha
      exact kernel_compact_finite y hN b hoff ha

private theorem half_scale_ends {N : ℕ} (y : Fin N → ℝ) (hN : 0 < N) (b : ℝ)
    {s : ℝ} (hs : 0 < s) :
    let L := fun v ↦ SkewLSHalfT.likelihood y b v s
    Tendsto L (𝓝[>] 0) (𝓝 0) ∧
      Tendsto L atTop (𝓝 ((2 : ℝ)^N * ∏ i, TDist.normalDensity b s (y i))) := by
  have hzero := Student2MovingCollapse.held_location_zero_shape_vanishes y hN b
    (a := fun _ : ℝ ↦ s) (v := id) (Eventually.of_forall (fun _ ↦ hs)) tendsto_id
    (Or.inr ⟨s,hs,Eventually.of_forall (fun _ ↦ le_rfl)⟩)
  have hnormal := Student2Normal.moving_normal_face y (m := fun _ ↦ b) (v := id) hs
    tendsto_const_nhds tendsto_const_nhds tendsto_id
  exact ⟨by simpa only [SkewLSHalfT.likelihood, mul_zero, id_eq] using hzero.const_mul ((2 : ℝ)^N),
    hnormal.const_mul ((2 : ℝ)^N)⟩

private theorem real_gamma_analytic {q : ℝ} (hq : 0 < q) : AnalyticAt ℝ Gamma q := by
  have h : AnalyticAt ℂ Complex.Gamma (q : ℂ) := by
    apply Complex.analyticAt_iff_eventually_differentiableAt.mpr
    filter_upwards [Complex.continuous_re.continuousAt
      (Ioi_mem_nhds (show 0 < (q:ℂ).re by exact hq))] with z hz
    apply Complex.differentiableAt_Gamma
    intro k hh
    have h' := congrArg Complex.re hh
    simp only [Complex.neg_re, Complex.natCast_re] at h'
    have hpos : 0 < z.re := hz
    rw [h'] at hpos
    exact (neg_nonpos.mpr (Nat.cast_nonneg k : (0 : ℝ) ≤ k)).not_gt hpos
  exact h.re_ofReal

private theorem half_scale_compact_finite {N : ℕ} (y : Fin N → ℝ) (hN : 0 < N) (b : ℝ)
    {s : ℝ} (hs : 0 < s) {a c : ℝ} (ha : 0 < a) :
    Set.Finite {v ∈ Icc a c | deriv (fun t ↦ SkewLSHalfT.likelihood y b t s) v = 0} := by
  let L := fun v ↦ SkewLSHalfT.likelihood y b v s
  have hA : AnalyticOnNhd ℝ L (Ioi 0) := by
    intro v hv
    have hv' : 0 < v := hv
    have h1 : AnalyticAt ℝ (fun t : ℝ ↦ (t+1)/2) v :=
      (analyticAt_id.add analyticAt_const).div_const
    have h2 : AnalyticAt ℝ (fun t : ℝ ↦ t/2) v := analyticAt_id.div_const
    have hν : 0 < (v+1)/2 := by positivity
    have hG1 : AnalyticAt ℝ (fun t : ℝ ↦ log (Gamma ((t+1)/2))) v :=
      ((real_gamma_analytic hν).comp (f := fun t : ℝ ↦ (t+1)/2) h1).log (Gamma_pos_of_pos hν)
    have hG2 : AnalyticAt ℝ (fun t : ℝ ↦ log (Gamma (t/2))) v :=
      ((real_gamma_analytic (half_pos hv')).comp (f := fun t : ℝ ↦ t/2) h2).log
        (Gamma_pos_of_pos (half_pos hv'))
    have hD : AnalyticAt ℝ (fun t : ℝ ↦ log (t*π)) v :=
      (analyticAt_id.mul analyticAt_const).log (mul_pos hv' pi_pos)
    have hNorm : AnalyticAt ℝ TDist.logNormalizer v := (hG1.sub hG2).sub hD.div_const
    unfold L SkewLSHalfT.likelihood TDist.likelihood TDist.logLik
    refine analyticAt_const.mul (Finset.analyticAt_fun_sum Finset.univ (fun i _ ↦ ?_)).rexp'
    have hi : AnalyticAt ℝ (fun t : ℝ ↦ (y i-b)^2/(t*s^2)) v :=
      analyticAt_const.div (analyticAt_id.mul analyticAt_const) (by positivity)
    have hp : 0 < 1+(y i-b)^2/(v*s^2) :=
      add_pos_of_pos_of_nonneg zero_lt_one (div_nonneg (sq_nonneg _) (by positivity))
    exact (hNorm.sub analyticAt_const).sub (h1.mul ((analyticAt_const.add hi).log hp))
  have hD : AnalyticOnNhd ℝ (deriv L) (Ioi 0) := fun t ht ↦ (hA t ht).deriv
  rcases hD.eqOn_zero_or_eventually_ne_zero_of_preconnected isPreconnected_Ioi with hflat | h
  · exfalso
    apply not_flat_of_zero_end (half_scale_ends y hN b hs).1
      (by unfold SkewLSHalfT.likelihood TDist.likelihood; positivity)
    have hd (u : ℝ) (hu : 0 < u) : HasDerivAt L 0 u :=
      (hA u hu).differentiableAt.hasDerivAt.congr_deriv (hflat hu)
    have hsame (u v : ℝ) (hu : 0 < u) (huv : u < v) : L u = L v := by
      obtain ⟨x,_,he⟩ := exists_hasDerivAt_eq_slope L (fun _ ↦ 0) huv
        (fun x hx ↦ (hd x (hu.trans_le hx.1)).continuousAt.continuousWithinAt)
        (fun x hx ↦ hd x (hu.trans hx.1))
      exact (sub_eq_zero.mp ((div_eq_zero_iff.mp he.symm).resolve_right
        (sub_ne_zero.mpr huv.ne'))).symm
    intro u hu v hv
    rcases lt_trichotomy u v with h | rfl | h
    · exact hsame u v hu h
    · rfl
    · exact (hsame v u hv h).symm
  · have hsub : Icc a c ⊆ Ioi (0:ℝ) := fun _ hu ↦ ha.trans_le hu.1
    have hh := isCompact_Icc.finite_sdiff_of_mem_codiscreteWithin
      (h.filter_mono (Filter.codiscreteWithin_mono hsub))
    convert hh using 1
    ext u
    simp [L]

private theorem half_open_floor_moment {N : ℕ} (y : Fin N → ℝ) (hN : 0 < N)
    {b d s : ℝ} (hs : 0 < s) (hy : ∀ i, y i = b ∨ y i = b + d) :
    let Q := d^2/s^2
    let W := ((Finset.univ.filter (fun i ↦ y i ≠ b)).card : ℝ)/N
    (∃! v, v ∈ Ioi 0 ∧ IsMaxOn (fun u ↦ SkewLSHalfT.likelihood y b u s) (Ioi 0) v) ↔
      1 < W*(Q^2-2*Q) := by
  dsimp only
  let L := fun v ↦ SkewLSHalfT.likelihood y b v s
  have h1 : 0 < L 1 := by dsimp [L, SkewLSHalfT.likelihood, TDist.likelihood]; positivity
  obtain ⟨a, ha, ha'⟩ := (nhdsGT_basis (0 : ℝ)).eventually_iff.mp
    ((half_scale_ends y hN b hs).1.eventually_lt_const h1)
  let f := min a 1
  have hf : 0 < f := lt_min ha zero_lt_one
  have hsmall (v : ℝ) (hv : 0 < v) (hvf : v < f) : L v < L 1 :=
    ha' ⟨hv, hvf.trans_le (min_le_left _ _)⟩
  have agree (v : ℝ) :
      (v ∈ Ioi 0 ∧ IsMaxOn L (Ioi 0) v) ↔ (v ∈ Ici f ∧ IsMaxOn L (Ici f) v) := by
    constructor
    · rintro ⟨hv, hm⟩
      refine ⟨le_of_not_gt (fun h ↦ (hsmall v hv h).not_ge (@hm 1 zero_lt_one)), ?_⟩
      exact fun u hu ↦ @hm u (hf.trans_le hu)
    · rintro ⟨hv, hm⟩
      refine ⟨hf.trans_le hv, fun u hu ↦ ?_⟩
      by_cases h : f ≤ u
      · exact hm h
      · exact (hsmall u hu (lt_of_not_ge h)).le.trans (@hm 1 (min_le_right _ _))
  exact (existsUnique_congr agree).trans
    (Student2Half.held_endpoint_scale_moment_decision y hN hs hf hy)

/-- Weighted finite uniqueness with held endpoint and scale, including a
fixed count at the endpoint, together with the exact one-magnitude
comparison and the unrestricted positive-shape attainment criterion.
Deviations: stationarity is finite on positive compact intervals.
Global finiteness is in `AE16Half.ht_mu_sigma`. -/
theorem ht_mu_sigma (b : ℝ) (k : ℕ) {s : ℝ} (hs : 0 < s)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, b ≤ x i) →
      (∃ i j, b < x i ∧ b < x j ∧ x i ≠ x j) →
      let L := fun v ↦ SkewLSHalfT.likelihood (withCenter w x b k) b v s
      (∃ v ∈ Ioi 0, IsMaxOn L (Ioi 0) v) →
      (∃! v, v ∈ Ioi 0 ∧ IsMaxOn L (Ioi 0) v) ∧
      ∀ v ∈ Ioi 0, IsMaxOn L (Ioi 0) v →
        (2 : ℝ)^(Fintype.card (Σ i, Fin (w i)) + k) *
          (∏ i, TDist.normalDensity b s (withCenter w x b k i)) < L v) ∧
    (∀ x : Fin n → ℝ,
      let y := withCenter w x b k
      let L := fun v ↦ SkewLSHalfT.likelihood y b v s
      let G := ∏ i, 2 * SkewLSGaussian.φ ((y i-b)/s)/s
      ((∃ v ∈ Ioi 0, IsMaxOn L (Ioi 0) v) ↔
        ∃ v > 0, HasDerivAt L 0 v ∧ G ≤ L v) ∧
      (∀ a c : ℝ, 0 < a → Set.Finite {v ∈ Icc a c | deriv L v = 0})) ∧
    (∀ x : Fin n → ℝ, ∀ d : ℝ, (∀ i, x i = b ∨ x i = b+d) →
      let y := withCenter w x b k
      let N := Fintype.card (Σ i, Fin (w i)) + k
      let Q := d^2/s^2
      let W := ((Finset.univ.filter (fun i ↦ y i ≠ b)).card : ℝ)/N
      let L := fun v ↦ SkewLSHalfT.likelihood y b v s
      Set.Subsingleton {v ∈ Ioi 0 | IsMaxOn L (Ioi 0) v} ∧
      ((∃ v ∈ Ioi 0, IsMaxOn L (Ioi 0) v) ↔ 1 < W*(Q^2-2*Q))) := by
  have hN : 0 < Fintype.card (Σ i, Fin (w i)) + k := by
    have := expanded_pos w hw hn
    omega
  refine ⟨?_, ?_, ?_⟩
  · have H := centered_envelope (D := Ioi 0) isOpen_Ioi b k (v := id)
      (s := fun _ ↦ s) continuous_id continuous_const (fun _ h ↦ h)
      (fun _ _ ↦ hs) (fun _ _ _ _ h _ ↦ h) w hw hn
    have HN := centered_gaussian (D := Ioi 0) isOpen_Ioi (F := (univ : Set ℝ)) isOpen_univ
      (v := id) (s := fun _ ↦ s) continuous_id continuous_const (fun _ h ↦ h)
      (fun _ _ ↦ hs) (S := fun _ ↦ s) continuous_const (fun _ _ ↦ hs) b k w hw hn
    filter_upwards [H,HN] with x hx hnx _ hlevels
    dsimp only
    obtain ⟨i,j,hi,hj,hij⟩ := hlevels
    have hgap : (x i-b)^2 ≠ (x j-b)^2 := by
      intro he
      exact hij (by nlinarith [sq_eq_sq_iff_eq_or_eq_neg.mp he |>.resolve_right (by linarith)])
    simp only [half_max_iff]
    rintro ⟨p, hp, hm⟩
    have hgood : ∃ i j, x i ≠ b ∧ x j ≠ b ∧ (x i-b)^2 ≠ (x j-b)^2 :=
      ⟨i,j,hi.ne',hj.ne',hgap⟩
    refine ⟨⟨p, ⟨hp, hm⟩, fun q ⟨hq, hqm⟩ ↦ hx hgood q hq p hp hqm hm⟩, ?_⟩
    intro v hv hm
    have hbound (q : ℝ) (_ : q ∈ (univ : Set ℝ)) :
        (∏ i, TDist.normalDensity b s (withCenter w x b k i)) ≤
          TDist.likelihood (withCenter w x b k) b v s := by
      apply normal_le_of_bound (withCenter w x b k) b hs
      filter_upwards [eventually_gt_atTop (0 : ℝ)] with u hu
      exact @hm u hu
    exact mul_lt_mul_of_pos_left (hnx hgood v hv hm hbound 0 trivial) (by positivity)
  · intro x
    exact ⟨StudentFaces.half_fixed_endpoint_scale_criterion (withCenter w x b k) hN b hs,
      fun _ _ ha ↦ half_scale_compact_finite (withCenter w x b k) hN b hs ha⟩
  · intro x d hx
    dsimp only
    let y := withCenter w x b k
    let L := fun v ↦ SkewLSHalfT.likelihood y b v s
    have hy (i) : y i = b ∨ y i = b+d := by
      refine Fin.addCases (motive := fun j ↦ y j = b ∨ y j = b+d) ?_ ?_ i
      · intro j
        simpa [y, withCenter, expanded] using hx _
      · intro j
        simp [y, withCenter]
    have hf : Ioi (0 : ℝ) ∩ Ici 0 = Ioi 0 :=
      inter_eq_left.mpr (fun v hv ↦ show (0 : ℝ) ≤ v from (show 0 < v from hv).le)
    have hu : Set.Subsingleton {v ∈ Ioi 0 | IsMaxOn L (Ioi 0) v} := by
      simpa only [hf] using Student2Half.held_endpoint_scale_one_magnitude y hN (f := 0) hs hy
    refine ⟨hu, ?_⟩
    have hex : (∃ v ∈ Ioi 0, IsMaxOn L (Ioi 0) v) ↔
        ∃! v, v ∈ Ioi 0 ∧ IsMaxOn L (Ioi 0) v :=
      ⟨fun ⟨v, hv, hm⟩ ↦ ⟨v, ⟨hv, hm⟩, fun _ h ↦ hu h ⟨hv,hm⟩⟩, ExistsUnique.exists⟩
    exact hex.trans (half_open_floor_moment y hN hs hy)

private theorem ae_residuals (j : Fin (n + 1)) {P : (Fin n → ℝ) → Prop}
    (h : ∀ᵐ r : Fin n → ℝ ∂volume, P r) :
    ∀ᵐ x : Fin (n+1) → ℝ ∂volume, P (fun i ↦ x (j.succAbove i) - x j) := by
  let ρ (p : ℝ × (Fin n → ℝ)) : Fin n → ℝ := p.2 - fun _ ↦ p.1
  obtain ⟨B, hsub, hB, hnull⟩ := exists_measurable_superset_of_null (ae_iff.mp h)
  have hρ : Measurable ρ :=
    measurable_snd.sub (Measurable.of_eval (fun _ ↦ measurable_fst))
  have hpre : MeasurableSet {p | ρ p ∉ B} := hB.compl.preimage hρ
  have hp : ∀ᵐ p : ℝ × (Fin n → ℝ) ∂(volume.prod volume), ρ p ∉ B := by
    apply (Measure.ae_prod_iff_ae_ae hpre).mpr
    apply Eventually.of_forall
    intro b
    have hadd := measurePreserving_add_right (volume : Measure (Fin n → ℝ))
      (-(fun _ : Fin n ↦ b))
    have hB' : ∀ᵐ r : Fin n → ℝ ∂volume, r ∉ B := ae_iff.mpr (by simpa using hnull)
    simpa only [ρ, sub_eq_add_neg] using hadd.quasiMeasurePreserving.ae hB'
  have ht := (volume_preserving_piFinSuccAbove (fun _ : Fin (n+1) ↦ ℝ) j)
  filter_upwards [ht.quasiMeasurePreserving.ae hp] with x hx
  have hxe : ρ (MeasurableEquiv.piFinSuccAbove (fun _ : Fin (n+1) ↦ ℝ) j x) =
      fun i ↦ x (j.succAbove i) - x j := by
    rfl
  by_contra hP
  have hm : ρ (MeasurableEquiv.piFinSuccAbove (fun _ : Fin (n+1) ↦ ℝ) j x) ∈ {r | ¬ P r} := by
    change ¬ P (ρ (MeasurableEquiv.piFinSuccAbove (fun _ : Fin (n+1) ↦ ℝ) j x))
    rwa [hxe]
  exact hx (hsub hm)

private theorem half_threshold_profile {N : ℕ} (y : Fin N → ℝ) (hN : 0 < N)
    {b s : ℝ} (hs : 0 < s) (hy : ∀ i, b ≤ y i) (hi : ∃ i, y i = b)
    (p : ℝ × ℝ) :
    let D := {p : ℝ × ℝ | (∀ j, p.1 ≤ y j) ∧ 1 ≤ p.2}
    let L := fun p : ℝ × ℝ ↦ SkewLSHalfT.likelihood y p.1 p.2 s
    (p ∈ D ∧ IsMaxOn L D p) ↔
      p.1 = b ∧ p.2 ∈ Ici 1 ∧
        IsMaxOn (fun v ↦ SkewLSHalfT.likelihood y b v s) (Ici 1) p.2 := by
  dsimp only
  let D := {p : ℝ × ℝ | (∀ j, p.1 ≤ y j) ∧ 1 ≤ p.2}
  let L := fun p : ℝ × ℝ ↦ SkewLSHalfT.likelihood y p.1 p.2 s
  obtain ⟨i, hb⟩ := hi
  have end_opt (v : ℝ) (hv : 1 ≤ v) (m : ℝ) :
      ((∀ j, m ≤ y j) ∧ IsMaxOn (fun u ↦ SkewLSHalfT.likelihood y u v s)
        {u | ∀ j, u ≤ y j} m) ↔ m = b := by
    obtain ⟨j, hj, H⟩ := StudentHalf.held_shape_scale_endpoint y hN (zero_lt_one.trans_le hv) hs
    have he : y j = b := (hj i).trans_eq hb |>.antisymm (hy j)
    simpa only [he] using H m
  constructor
  · rintro ⟨hp, hm⟩
    have hp' : p ∈ D := hp
    have he := (end_opt p.2 hp'.2 p.1).mp ⟨hp'.1, fun m hm' ↦ @hm (m,p.2) ⟨hm',hp'.2⟩⟩
    refine ⟨he, hp'.2, fun v hv ↦ ?_⟩
    have h : L (b,v) ≤ L p := @hm (b,v) ⟨hy,hv⟩
    change SkewLSHalfT.likelihood y b v s ≤ SkewLSHalfT.likelihood y b p.2 s
    simpa only [L, he] using h
  · rintro ⟨hp,hv,hm⟩
    refine ⟨⟨by simpa only [hp] using hy, hv⟩, ?_⟩
    intro q hq
    have hq' : q ∈ D := hq
    have best := ((end_opt q.2 hq'.2 b).mpr rfl).2
    have h : L q ≤ SkewLSHalfT.likelihood y b p.2 s :=
      (@best q.1 hq'.1).trans (@hm q.2 hq'.2)
    change L q ≤ L p
    simpa only [L, hp] using h

private theorem half_centered_floor_ae (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (k : ℕ) (hk : 0 < k) {s : ℝ} (hs : 0 < s) :
    ∀ᵐ e : Fin n → ℝ ∂volume, (∀ i, 0 ≤ e i) →
      Set.Subsingleton {v ∈ Ici (1 : ℝ) | IsMaxOn
        (fun u ↦ SkewLSHalfT.likelihood (withCenter w e 0 k) 0 u s) (Ici 1) v} := by
  let good (e : Fin n → ℝ) := ∃ i j, e i ≠ 0 ∧ e j ≠ 0 ∧ (e i-0)^2 ≠ (e j-0)^2
  have H : ∀ᵐ e : Fin n → ℝ ∂volume, good e →
      Set.Subsingleton {v ∈ Ici (1 : ℝ) | IsMaxOn
        (fun u ↦ SkewLSHalfT.likelihood (withCenter w e 0 k) 0 u s) (Ici 1) v} := by
    by_cases hn : 0 < n
    · let V := Ici (1 : ℝ)
      let : LocallyCompactSpace V := isClosed_Ici.locallyCompactSpace
      have H' := centered_envelope (D := (univ : Set V)) isOpen_univ 0 k
        (v := fun p : V ↦ (p : ℝ)) (s := fun _ ↦ s)
        continuous_subtype_val continuous_const (fun p _ ↦ zero_lt_one.trans_le p.property)
        (fun _ _ ↦ hs) (fun _ _ _ _ hv _ ↦ Subtype.ext hv) w hw hn
      filter_upwards [H'] with e he hg p hp q hq
      have transfer (p : ℝ) (hp : p ∈ Ici (1 : ℝ))
          (hm : IsMaxOn (fun u ↦ SkewLSHalfT.likelihood (withCenter w e 0 k) 0 u s) (Ici 1) p) :
          IsMaxOn (fun u : V ↦ TDist.likelihood (withCenter w e 0 k) 0 u s) univ
            (⟨p,hp⟩ : V) := by
        intro u _
        have hm' := (half_max_iff (withCenter w e 0 k) (fun _ ↦ 0) id (fun _ ↦ s)
          (Ici 1) p).mp hm
        exact @hm' (u : ℝ) u.property
      exact congrArg Subtype.val (he hg ⟨p,hp.1⟩ trivial ⟨q,hq.1⟩ trivial
        (transfer p hp.1 hp.2) (transfer q hq.1 hq.2))
    · filter_upwards [] with e he
      obtain ⟨i, _⟩ := he
      exact (hn (Nat.zero_lt_of_lt i.isLt)).elim
  filter_upwards [H] with e he hpos
  by_cases hg : good e
  · exact he hg
  have hsample : ∃ d : ℝ, ∀ i, e i = 0 ∨ e i = d := by
    by_cases h : ∃ i, 0 < e i
    · obtain ⟨i, hi⟩ := h
      refine ⟨e i, fun j ↦ or_iff_not_imp_left.mpr fun hj ↦ ?_⟩
      have hsquares : (e j-0)^2 = (e i-0)^2 :=
        not_not.mp (fun hne ↦ hg ⟨j,i,hj,hi.ne',hne⟩)
      have H := sq_eq_sq_iff_eq_or_eq_neg.mp hsquares
      rcases H with hh | hh
      · exact sub_left_inj.mp hh
      · linarith [hpos j]
    · exact ⟨0, fun i ↦ Or.inl ((not_lt.mp (fun hi ↦ h ⟨i,hi⟩)).antisymm (hpos i))⟩
  obtain ⟨d, hd⟩ := hsample
  let y := withCenter w e 0 k
  have hy (i) : y i = 0 ∨ y i = 0+d := by
    refine Fin.addCases (motive := fun j ↦ y j = 0 ∨ y j = 0+d) ?_ ?_ i
    · intro j
      simpa [y, withCenter, expanded] using hd _
    · intro j
      simp [y, withCenter]
  have hN : 0 < Fintype.card (Σ i, Fin (w i)) + k := by omega
  have hh := Student2Half.held_endpoint_scale_one_magnitude y hN (f := 1) hs hy
  have heq : Ioi (0 : ℝ) ∩ Ici 1 = Ici 1 :=
    inter_eq_right.mpr (fun _ hv ↦ zero_lt_one.trans_le hv)
  simpa only [heq] using hh

private theorem half_translate {N : ℕ} (y : Fin N → ℝ) (b v s : ℝ) :
    SkewLSHalfT.likelihood y b v s =
      SkewLSHalfT.likelihood (fun i ↦ y i - b) 0 v s := by
  simp only [SkewLSHalfT.likelihood, TDist.likelihood, TDist.logLik, sub_zero]

private theorem half_floor_normal_ae {s : ℝ} (hs : 0 < s)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (k : ℕ) :
    ∀ᵐ e : Fin n → ℝ ∂volume, (∃ i, e i ≠ 0 ∧ e i^2 ≠ s^2) →
      let y := withCenter w e 0 k
      let L := fun v ↦ SkewLSHalfT.likelihood y 0 v s
      ∀ v ∈ Ici 1, IsMaxOn L (Ici 1) v →
        (2 : ℝ)^(Fintype.card (Σ i, Fin (w i)) + k) *
          (∏ i, TDist.normalDensity 0 s (y i)) < L v := by
  by_cases hn : 0 < n
  · let V := Ici (1 : ℝ)
    let : LocallyCompactSpace V := isClosed_Ici.locallyCompactSpace
    let F := (univ : Set ℝ)
    have H := gaussian_cross (D := (univ : Set V)) isOpen_univ (F := F) isOpen_univ
      (m := fun _ ↦ 0) (v := fun v : V ↦ (v : ℝ)) (s := fun _ ↦ s)
      continuous_const continuous_subtype_val continuous_const
      (fun v _ ↦ zero_lt_one.trans_le v.property) (fun _ _ ↦ hs)
      (M := fun _ ↦ 0) (S := fun _ ↦ s) continuous_const continuous_const (fun _ _ ↦ hs)
      0 k w hw hn (fun e ↦ ∃ i, e i ≠ 0 ∧ e i^2 ≠ s^2) (by
        rintro e ⟨i,hi,hi'⟩ p _ q _ he
        have hp : 0 < (p : ℝ) := zero_lt_one.trans_le p.property
        have hq : 0 < (p : ℝ)*s^2+(e i-0)^2 := by positivity
        have hh := (div_eq_div_iff hq.ne' (pow_ne_zero 2 hs.ne')).mp (he i)
        change -((p : ℝ)+1)*(e i-0)*s^2 =
          -(e i-0)*((p : ℝ)*s^2+(e i-0)^2) at hh
        have ht : e i * (e i^2-s^2) = 0 := by linear_combination hh
        exact hi' (sub_eq_zero.mp ((mul_eq_zero.mp ht).resolve_left hi)))
    filter_upwards [H] with e he hgood
    dsimp only
    intro v hv hm
    let y := withCenter w e 0 k
    have ho := (half_max_iff y (fun _ ↦ 0) id (fun _ ↦ s) (Ici 1) v).mp hm
    have hM : IsMaxOn (fun u : V ↦ TDist.likelihood y 0 u s) univ (⟨v,hv⟩ : V) :=
      fun u _ ↦ @ho (u : ℝ) u.property
    have hbound (q : ℝ) (_ : q ∈ F) :
        (∏ i, TDist.normalDensity 0 s (y i)) ≤ TDist.likelihood y 0 v s := by
      apply normal_le_of_bound y 0 hs
      exact (eventually_ge_atTop (1 : ℝ)).mono (fun u hu ↦ @ho u hu)
    exact mul_lt_mul_of_pos_left (he hgood ⟨v,hv⟩ trivial hM hbound 0 trivial) (by positivity)
  · filter_upwards [] with e he
    obtain ⟨i,_⟩ := he
    exact (hn (Nat.zero_lt_of_lt i.isLt)).elim

/-- With scale held, every attaining fixed-count stratum has a unique
fit almost everywhere in its physical level coordinates. On one- and
two-level samples the moment criterion is exact, with threshold at the
sample minimum. -/
theorem ht_sigma {s : ℝ} (hs : 0 < s) (j : Fin (n + 1))
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (k : ℕ) (hk : 0 < k) :
    (∀ᵐ x : Fin (n+1) → ℝ ∂volume, (∀ i, x j ≤ x i) →
      let y := withCenter w (fun i ↦ x (j.succAbove i)) (x j) k
      let D := {p : ℝ × ℝ | (∀ i, p.1 ≤ y i) ∧ 1 ≤ p.2}
      let L := fun p : ℝ × ℝ ↦ SkewLSHalfT.likelihood y p.1 p.2 s
      (∃ p ∈ D, IsMaxOn L D p) →
      (∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
      ∀ p ∈ D, IsMaxOn L D p → p.1 = x j ∧
        (2 : ℝ)^(Fintype.card (Σ i, Fin (w i)) + k) *
          (∏ i, TDist.normalDensity (x j) s (y i)) < L p) ∧
    (∀ {N : ℕ} (y : Fin N → ℝ), 0 < N → ∀ i, (∀ j, y i ≤ y j) →
      ∀ d : ℝ, (∀ j, y j = y i ∨ y j = y i+d) →
      let Q := d^2/s^2
      let W := ((Finset.univ.filter (fun j ↦ y j ≠ y i)).card : ℝ)/N
      let D := {p : ℝ × ℝ | (∀ j, p.1 ≤ y j) ∧ 1 ≤ p.2}
      let L := fun p : ℝ × ℝ ↦ SkewLSHalfT.likelihood y p.1 p.2 s
      Set.Subsingleton {p ∈ D | IsMaxOn L D p} ∧
      ((∃ p ∈ D, IsMaxOn L D p) ↔ 1 < W*(Q^2-2*Q))) ∧
    (∀ {N : ℕ} (y : Fin N → ℝ) (i : Fin N), (∀ j, y i ≤ y j) →
      let D := {p : ℝ × ℝ | (∀ j, p.1 ≤ y j) ∧ 1 ≤ p.2}
      let L := fun p : ℝ × ℝ ↦ SkewLSHalfT.likelihood y p.1 p.2 s
      let P := fun v ↦ SkewLSHalfT.likelihood y (y i) v s
      let G := ∏ j, 2 * SkewLSGaussian.φ ((y j-y i)/s)/s
      (∃ p ∈ D, IsMaxOn L D p) ↔ ∃ v ≥ 1, (v = 1 ∨ HasDerivAt P 0 v) ∧ G ≤ P v) := by
  refine ⟨?_, ?_, fun y _ hi ↦ StudentFaces.half_held_scale_criterion y hi hs⟩
  swap
  · intro N y hN i hi d htwo
    let D := {p : ℝ × ℝ | (∀ j, p.1 ≤ y j) ∧ 1 ≤ p.2}
    let L := fun p : ℝ × ℝ ↦ SkewLSHalfT.likelihood y p.1 p.2 s
    have hu : Set.Subsingleton {p ∈ D | IsMaxOn L D p} :=
      Student2Half.held_scale_one_magnitude y hN hi hs htwo
    refine ⟨hu, ?_⟩
    have hex : (∃ p ∈ D, IsMaxOn L D p) ↔ ∃! p, p ∈ D ∧ IsMaxOn L D p :=
      ⟨fun ⟨p, hp, hm⟩ ↦ ⟨p, ⟨hp, hm⟩, fun _ h ↦ hu h ⟨hp,hm⟩⟩, ExistsUnique.exists⟩
    exact hex.trans (Student2Half.held_scale_moment_decision y hN hi hs htwo)
  filter_upwards [ae_residuals j (half_centered_floor_ae w hw k hk hs),
    ae_residuals j (half_floor_normal_ae hs w hw k)] with x hx hn' hmin
  dsimp only
  let b := x j
  let e : Fin n → ℝ := fun i ↦ x (j.succAbove i) - b
  let y := withCenter w (fun i ↦ x (j.succAbove i)) b k
  have hN : 0 < Fintype.card (Σ i, Fin (w i)) + k := by omega
  have he : ∀ i, 0 ≤ e i := fun i ↦ sub_nonneg.mpr (hmin _)
  have htrace (i) : y i - b = withCenter w e 0 k i := by
    refine Fin.addCases (motive := fun i ↦ y i - b = withCenter w e 0 k i) ?_ ?_ i
    · intro t
      simp [y, e, withCenter, expanded]
    · intro t
      simp [y, withCenter]
  have hy (i) : b ≤ y i := by
    refine Fin.addCases (motive := fun i ↦ b ≤ y i) ?_ ?_ i
    · intro t
      simpa [y, withCenter, expanded, b] using hmin (j.succAbove ((Fintype.equivFin _).symm t).1)
    · intro t
      simp [y, withCenter]
  have hy0 : ∃ i, y i = b :=
    ⟨Fin.natAdd _ (⟨0,hk⟩ : Fin k), by
      dsimp only [y, withCenter]
      rw [Fin.addCases_right]⟩
  have ht (v : ℝ) : SkewLSHalfT.likelihood y b v s =
      SkewLSHalfT.likelihood (withCenter w e 0 k) 0 v s := by
    rw [half_translate, funext htrace]
  have H (p : ℝ × ℝ) :=
    half_threshold_profile y hN hs hy hy0 p
  let D := {p : ℝ × ℝ | (∀ j, p.1 ≤ y j) ∧ 1 ≤ p.2}
  let L := fun p : ℝ × ℝ ↦ SkewLSHalfT.likelihood y p.1 p.2 s
  have transfer (p : ℝ × ℝ) (hp : p ∈ D) (hpM : IsMaxOn L D p) :
      p.2 ∈ {v ∈ Ici (1 : ℝ) | IsMaxOn
        (fun u ↦ SkewLSHalfT.likelihood (withCenter w e 0 k) 0 u s) (Ici 1) v} := by
    have hp' := (H p).mp ⟨hp, hpM⟩
    refine ⟨hp'.2.1, fun u hu ↦ ?_⟩
    exact (ht u).symm.trans_le ((@hp'.2.2 u hu).trans_eq (ht p.2))
  rintro ⟨p, hp, hpM⟩
  have uniq : ∃! p, p ∈ D ∧ IsMaxOn L D p := by
    refine ⟨p, ⟨hp,hpM⟩, fun q ⟨hq,hqM⟩ ↦ ?_⟩
    have hp' := (H p).mp ⟨hp, hpM⟩
    have hq' := (H q).mp ⟨hq, hqM⟩
    exact Prod.ext (hq'.1.trans hp'.1.symm) ((hx he) (transfer q hq hqM) (transfer p hp hpM))
  refine ⟨uniq, ?_⟩
  intro p hp hpM
  have hp' := (H p).mp ⟨hp,hpM⟩
  refine ⟨hp'.1, ?_⟩
  obtain ⟨i, hiy⟩ := hy0
  have hg : ∃ i, e i ≠ 0 ∧ e i^2 ≠ s^2 := by
    by_contra! hbad
    have hh (t : Fin n) : e t = 0 ∨ e t = s := by
      by_cases h : e t = 0
      · exact Or.inl h
      · rcases sq_eq_sq_iff_eq_or_eq_neg.mp (hbad t h) with he' | he'
        · exact Or.inr he'
        · linarith [he t]
    have htwo (t) : y t = b ∨ y t = b+s := by
      refine Fin.addCases (motive := fun t ↦ y t = b ∨ y t = b+s) ?_ ?_ t
      · intro j'
        have H := hh ((Fintype.equivFin (Σ i, Fin (w i))).symm j').1
        rcases H with h0 | h1
        · exact Or.inl (by simpa [e, y, withCenter, expanded, sub_eq_zero] using h0)
        · exact Or.inr (by simpa [e, y, withCenter, expanded, sub_eq_iff_eq_add, add_comm] using h1)
      · intro j'
        simp [y, withCenter]
    have hm := (Student2Half.held_scale_moment_decision y hN
      (i := i) (fun t ↦ hiy ▸ hy t) hs (d := s) (by simpa only [hiy] using htwo)).mp uniq
    rw [show s^2/s^2 = 1 from div_self (pow_ne_zero _ hs.ne')] at hm
    norm_num at hm
    have hnon : 0 ≤ ((Finset.univ.filter (fun j ↦ y j ≠ y i)).card : ℝ) /
        ((∑ j, (w j : ℝ)) + (k : ℝ)) := by positivity
    linarith only [hm, hnon]
  have HN := hn' hg p.2 hp'.2.1 (transfer p hp hpM).2
  have hG : (∏ i, TDist.normalDensity b s (y i)) =
      ∏ i, TDist.normalDensity 0 s (withCenter w e 0 k i) := by
    apply Finset.prod_congr rfl
    intro i _
    simp only [TDist.normalDensity, ← htrace i, sub_zero]
  change (2 : ℝ)^(Fintype.card (Σ i, Fin (w i)) + k) *
    (∏ i, TDist.normalDensity b s (y i)) < L p
  rw [hG, show L p = SkewLSHalfT.likelihood y b p.2 s by simp [L,hp'.1], ht]
  exact HN

end
end UnivariateML.AE7Student
end
