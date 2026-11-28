module

public import UnivariateML.Generic.AE3WeightedChart

import Mathlib.Tactic

set_option linter.style.header false

/-! A common compact comparison for winners from different feasible charts. -/

@[expose] public section

open Set MeasureTheory

namespace UnivariateML.AE7Envelope

variable {E P Q : Type*}
  [NormedAddCommGroup E] [NormedSpace ℝ E] [FiniteDimensional ℝ E]
  [MeasurableSpace E] [BorelSpace E]
  [TopologicalSpace P] [LocallyCompactSpace P] [SecondCountableTopology P]
  [TopologicalSpace Q] [LocallyCompactSpace Q] [SecondCountableTopology Q]

/-- Equal-height winners from two charts have equal sample derivatives
almost everywhere, provided their shared height dominates both charts.
The second chart can be a single competitor height with sample-dependent
feasibility. -/
theorem ae_cross_derivative {S : Set (P × E)} {T : Set (Q × E)}
    {L : P → E → ℝ} {G : Q → E → ℝ}
    {D : P → E → E →L[ℝ] ℝ} {B : Q → E → E →L[ℝ] ℝ}
    (hS : IsOpen S) (hT : IsOpen T)
    (hL : ContinuousOn (fun z : P × E ↦ L z.1 z.2) S)
    (hG : ContinuousOn (fun z : Q × E ↦ G z.1 z.2) T)
    (hD : ContinuousOn (fun z : P × E ↦ D z.1 z.2) S)
    (hB : ContinuousOn (fun z : Q × E ↦ B z.1 z.2) T)
    (hd : ∀ p x, (p,x) ∈ S → HasFDerivAt (L p) (D p x) x)
    (hb : ∀ q x, (q,x) ∈ T → HasFDerivAt (G q) (B q x) x)
    (μ : Measure E) [Measure.IsAddHaarMeasure μ] :
    ∀ᵐ x ∂μ, ∀ p q,
      UniqueAE.Winner S L x p → UniqueAE.Winner T G x q →
      L p x = G q x → D p x = B q x := by
  let A := P × Q × ℝ
  let left : A × E → P × E := fun z ↦ (z.1.1, z.2)
  let right : A × E → Q × E := fun z ↦ (z.1.2.1, z.2)
  let tag : A × E → ℝ := fun z ↦ z.1.2.2
  let U := tag ⁻¹' Iio 0 ∩ left ⁻¹' S
  let V := tag ⁻¹' Ioi 0 ∩ right ⁻¹' T
  let F (r : A) (x : E) := if r.2.2 < 0 then L r.1 x else G r.2.1 x
  let C (r : A) (x : E) := if r.2.2 < 0 then D r.1 x else B r.2.1 x
  have hl : Continuous left := (continuous_fst.comp continuous_fst).prodMk continuous_snd
  have hr : Continuous right :=
    (continuous_fst.comp (continuous_snd.comp continuous_fst)).prodMk continuous_snd
  have ht : Continuous tag := continuous_snd.comp (continuous_snd.comp continuous_fst)
  have hU : IsOpen U := (isOpen_Iio.preimage ht).inter (hS.preimage hl)
  have hV : IsOpen V := (isOpen_Ioi.preimage ht).inter (hT.preimage hr)
  have fl (z : A × E) (hz : z ∈ U) : F z.1 z.2 = L (left z).1 (left z).2 := by
    simp only [F, ite_eq_left (show z.1.2.2 < 0 from hz.1), left]
  have fr (z : A × E) (hz : z ∈ V) : F z.1 z.2 = G (right z).1 (right z).2 := by
    simp only [F, ite_eq_right (not_lt_of_gt (show 0 < z.1.2.2 from hz.1)), right]
  have cl (z : A × E) (hz : z ∈ U) : C z.1 z.2 = D (left z).1 (left z).2 := by
    simp only [C, ite_eq_left (show z.1.2.2 < 0 from hz.1), left]
  have cr (z : A × E) (hz : z ∈ V) : C z.1 z.2 = B (right z).1 (right z).2 := by
    simp only [C, ite_eq_right (not_lt_of_gt (show 0 < z.1.2.2 from hz.1)), right]
  have ml : MapsTo left U S := fun _ hz ↦ hz.2
  have mr : MapsTo right V T := fun _ hz ↦ hz.2
  have hF : ContinuousOn (fun z : A × E ↦ F z.1 z.2) (U ∪ V) :=
    (continuousOn_union_iff_of_isOpen hU hV).mpr
      ⟨(hL.comp (f := left) hl.continuousOn ml).congr fl,
       (hG.comp (f := right) hr.continuousOn mr).congr fr⟩
  have hC : ContinuousOn (fun z : A × E ↦ C z.1 z.2) (U ∪ V) :=
    (continuousOn_union_iff_of_isOpen hU hV).mpr
      ⟨(hD.comp (f := left) hl.continuousOn ml).congr cl,
       (hB.comp (f := right) hr.continuousOn mr).congr cr⟩
  have hFC (r : A) (x : E) (hx : (r,x) ∈ U ∪ V) : HasFDerivAt (F r) (C r x) x := by
    rcases hx with h | h
    · simp only [F, C, ite_eq_left (show r.2.2 < 0 from h.1)]
      exact hd r.1 x h.2
    · simp only [F, C, ite_eq_right (not_lt_of_gt (show 0 < r.2.2 from h.1))]
      exact hb r.2.1 x h.2
  filter_upwards [UniqueAE.ae_winners_derivative (μ := μ) (hU.union hV) hF hC hFC]
    with x hx p q hp hq heq
  let a : A := (p,q,-1)
  let b : A := (p,q,1)
  have ha : (a,x) ∈ U := ⟨neg_lt_zero.mpr zero_lt_one, hp.1⟩
  have hb' : (b,x) ∈ V := ⟨zero_lt_one, hq.1⟩
  have bound (r : A) (h : (r,x) ∈ U ∪ V) : F r x ≤ L p x := by
    rcases h with h | h
    · rw [fl (r,x) h]
      exact hp.2 r.1 h.2
    · rw [fr (r,x) h, heq]
      exact hq.2 r.2.1 h.2
  have wa : UniqueAE.Winner (U ∪ V) F x a :=
    ⟨Or.inl ha, fun r hr ↦ by rw [fl (a,x) ha]; exact bound r hr⟩
  have wb : UniqueAE.Winner (U ∪ V) F x b :=
    ⟨Or.inr hb', fun r hr ↦ by rw [fr (b,x) hb', ← heq]; exact bound r hr⟩
  have he := hx a b wa wb
  rwa [cl (a,x) ha, cr (b,x) hb'] at he

section Scalar

open ContinuousLinearMap

variable {n : ℕ} {A : Type*}

private def derivative (d : A × ℝ → ℝ) (w : Fin n → ℕ) (p : A) (x : Fin n → ℝ) :
    (Fin n → ℝ) →L[ℝ] ℝ :=
  ∑ i, ((w i : ℝ) * d (p, x i)) • proj i

private theorem derivative_coordinate (d : A × ℝ → ℝ) (w : Fin n → ℕ)
    (p : A) (x : Fin n → ℝ) (i : Fin n) :
    derivative d w p x (Pi.single i 1) = (w i : ℝ) * d (p, x i) := by
  simp only [derivative, sum_apply, smul_apply, proj_apply, smul_eq_mul]
  rw [Finset.sum_eq_single i]
  · simp
  · intro j _ hji
    simp [Pi.single_eq_of_ne hji]
  · simp

private theorem regularity [TopologicalSpace A] {U : Set (A × ℝ)} {f d : A × ℝ → ℝ} {c : A → ℝ}
    (hU : IsOpen U) (hf : ContinuousOn f U) (hd : ContinuousOn d U)
    (hc : ContinuousOn (fun z : A × ℝ ↦ c z.1) U)
    (hfd : ∀ p t, (p,t) ∈ U → HasDerivAt (fun s ↦ f (p,s)) (d (p,t)) t)
    (w : Fin n → ℕ) :
    let V := AE3WeightedChart.domain (n := n) U
    let L := AE3WeightedChart.likelihood f c w
    IsOpen V ∧ ContinuousOn (fun z : A × (Fin n → ℝ) ↦ L z.1 z.2) V ∧
      ContinuousOn (fun z : A × (Fin n → ℝ) ↦ derivative d w z.1 z.2) V ∧
      ∀ p x, (p,x) ∈ V → HasFDerivAt (L p) (derivative d w p x) x := by
  let V := AE3WeightedChart.domain (n := n) U
  let ev (i : Fin n) (z : A × (Fin n → ℝ)) : A × ℝ := (z.1, z.2 i)
  have hev (i : Fin n) : Continuous (ev i) := by fun_prop
  have hm (i : Fin n) : MapsTo (ev i) V U := fun _ hz ↦ hz i
  have he : V = ⋂ i, ev i ⁻¹' U := by ext z; simp [V, AE3WeightedChart.domain, ev]
  refine ⟨?_, ?_, ?_, ?_⟩
  · change IsOpen V
    rw [he]
    exact isOpen_iInter_of_finite (fun i ↦ hU.preimage (hev i))
  · apply continuousOn_finsetSum
    intro i _
    exact continuousOn_const.mul ((hc.comp (hev i).continuousOn (hm i)).add
      (hf.comp (hev i).continuousOn (hm i)))
  · unfold derivative
    apply continuousOn_finsetSum
    intro i _
    exact (continuousOn_const.mul (hd.comp (hev i).continuousOn (hm i))).smul continuousOn_const
  · intro p x hx
    unfold AE3WeightedChart.likelihood derivative
    apply HasFDerivAt.fun_sum
    intro i _
    have h := ((hfd p (x i) (hx i)).const_add (c p)).const_mul (w i : ℝ)
    have hcomp := h.comp_hasFDerivAt x (proj i : (Fin n → ℝ) →L[ℝ] ℝ).hasFDerivAt
    exact hcomp

/-- On a weighted scalar chart, equal-height winners from separate
candidate families must have equal spatial scores at each occupied
level almost everywhere. Parameter-only terms can include fixed
contacts. -/
theorem ae_cross_scores {U : Set (P × ℝ)} {V : Set (Q × ℝ)}
    {f d : P × ℝ → ℝ} {g b : Q × ℝ → ℝ} {c : P → ℝ} {a : Q → ℝ}
    (hU : IsOpen U) (hV : IsOpen V)
    (hf : ContinuousOn f U) (hg : ContinuousOn g V)
    (hd : ContinuousOn d U) (hb : ContinuousOn b V)
    (hc : ContinuousOn (fun z : P × ℝ ↦ c z.1) U)
    (ha : ContinuousOn (fun z : Q × ℝ ↦ a z.1) V)
    (hfd : ∀ p t, (p,t) ∈ U → HasDerivAt (fun s ↦ f (p,s)) (d (p,t)) t)
    (hgb : ∀ q t, (q,t) ∈ V → HasDerivAt (fun s ↦ g (q,s)) (b (q,t)) t)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ p q,
      UniqueAE.Winner (AE3WeightedChart.domain U) (AE3WeightedChart.likelihood f c w) x p →
      UniqueAE.Winner (AE3WeightedChart.domain V) (AE3WeightedChart.likelihood g a w) x q →
      AE3WeightedChart.likelihood f c w p x = AE3WeightedChart.likelihood g a w q x →
      ∀ i, d (p,x i) = b (q,x i) := by
  have ⟨hU', hf', hd', hfd'⟩ := regularity hU hf hd hc hfd w
  have ⟨hV', hg', hb', hgb'⟩ := regularity hV hg hb ha hgb w
  have H := ae_cross_derivative hU' hV' hf' hg' hd' hb' hfd' hgb'
    (volume : Measure (Fin n → ℝ))
  filter_upwards [H] with x hx p q hp hq hEq i
  have he := congrArg (fun L : (Fin n → ℝ) →L[ℝ] ℝ ↦ L (Pi.single i 1)) (hx p q hp hq hEq)
  rw [derivative_coordinate, derivative_coordinate] at he
  exact mul_left_cancel₀ (by exact_mod_cast (hw i).ne') he

/-- Compare a weighted finite envelope to a smooth sample-dependent
height, such as a moving-contact collapse. The derivative of the
height includes the motion of the contact. -/
theorem ae_cross_height {U : Set (P × ℝ)} {f d : P × ℝ → ℝ} {c : P → ℝ}
    (hU : IsOpen U) (hf : ContinuousOn f U) (hd : ContinuousOn d U)
    (hc : ContinuousOn (fun z : P × ℝ ↦ c z.1) U)
    (hfd : ∀ p t, (p,t) ∈ U → HasDerivAt (fun s ↦ f (p,s)) (d (p,t)) t)
    (w : Fin n → ℕ) {W : Set (Fin n → ℝ)} {G : (Fin n → ℝ) → ℝ}
    {B : (Fin n → ℝ) → (Fin n → ℝ) →L[ℝ] ℝ}
    (hW : IsOpen W) (hG : ContinuousOn G W) (hB : ContinuousOn B W)
    (hGB : ∀ x ∈ W, HasFDerivAt G (B x) x) :
    ∀ᵐ x : Fin n → ℝ ∂volume, x ∈ W → ∀ p,
      UniqueAE.Winner (AE3WeightedChart.domain U) (AE3WeightedChart.likelihood f c w) x p →
      AE3WeightedChart.likelihood f c w p x = G x →
      ∀ i, (w i : ℝ) * d (p,x i) = B x (Pi.single i 1) := by
  let V := (univ : Set ℝ) ×ˢ W
  let L := AE3WeightedChart.likelihood f c w
  let G' : ℝ → (Fin n → ℝ) → ℝ := fun _ ↦ G
  let B' : ℝ → (Fin n → ℝ) → (Fin n → ℝ) →L[ℝ] ℝ := fun _ ↦ B
  have ⟨hu, hl, hdc, hdl⟩ := regularity hU hf hd hc hfd w
  have hv : IsOpen V := isOpen_univ.prod hW
  have hm : MapsTo (Prod.snd : ℝ × (Fin n → ℝ) → _) V W := fun _ h ↦ h.2
  have hgc : ContinuousOn (fun z ↦ G' z.1 z.2) V :=
    hG.comp (f := Prod.snd) continuous_snd.continuousOn hm
  have hbc : ContinuousOn (fun z ↦ B' z.1 z.2) V :=
    hB.comp (f := Prod.snd) continuous_snd.continuousOn hm
  have hg' (q : ℝ) (x : Fin n → ℝ) (h : (q,x) ∈ V) : HasFDerivAt (G' q) (B' q x) x :=
    hGB x h.2
  have H := ae_cross_derivative hu hv hl hgc hdc hbc hdl hg'
    (volume : Measure (Fin n → ℝ))
  filter_upwards [H] with x hx hw p hp hEq i
  have hq : UniqueAE.Winner V G' x 0 := ⟨⟨trivial, hw⟩, fun _ _ ↦ le_rfl⟩
  have hder := congrArg (fun L' : (Fin n → ℝ) →L[ℝ] ℝ ↦ L' (Pi.single i 1))
    (hx p 0 hp hq hEq)
  rw [derivative_coordinate] at hder
  exact hder

end Scalar

end UnivariateML.AE7Envelope
end
