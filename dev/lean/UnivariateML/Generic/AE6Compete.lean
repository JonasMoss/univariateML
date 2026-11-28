module

public import UnivariateML.Generic.AE5Weighted
public import Mathlib.Topology.Constructions.SumProd

set_option linter.style.header false

/-! Comparison of winner derivatives across two open candidate charts. -/

@[expose] public section

namespace UnivariateML.AE6Compete

open Set Filter MeasureTheory
open scoped Topology

variable {P Q E : Type*}
  [TopologicalSpace P] [LocallyCompactSpace P] [SecondCountableTopology P]
  [TopologicalSpace Q] [LocallyCompactSpace Q] [SecondCountableTopology Q]
  [NormedAddCommGroup E] [NormedSpace ℝ E] [FiniteDimensional ℝ E]
  [MeasurableSpace E] [BorelSpace E]

/-- The derivatives agree almost everywhere at a tie between winners of
two open charts. This applies to a single competitor height by using a
one-point parameter space for the second chart. -/
theorem ae_cross_derivative {μ : Measure E} [μ.IsAddHaarMeasure]
    {S : Set (P × E)} {T : Set (Q × E)}
    {L : P → E → ℝ} {K : Q → E → ℝ}
    {D : P → E → E →L[ℝ] ℝ} {G : Q → E → E →L[ℝ] ℝ}
    (hS : IsOpen S) (hT : IsOpen T)
    (hL : ContinuousOn (fun z : P × E ↦ L z.1 z.2) S)
    (hK : ContinuousOn (fun z : Q × E ↦ K z.1 z.2) T)
    (hD : ContinuousOn (fun z : P × E ↦ D z.1 z.2) S)
    (hG : ContinuousOn (fun z : Q × E ↦ G z.1 z.2) T)
    (hd : ∀ p x, (p, x) ∈ S → HasFDerivAt (L p) (D p x) x)
    (hg : ∀ q x, (q, x) ∈ T → HasFDerivAt (K q) (G q x) x) :
    ∀ᵐ x ∂μ, ∀ p q, UniqueAE.Winner S L x p → UniqueAE.Winner T K x q →
      L p x = K q x → D p x = G q x := by
  let U : Set ((P ⊕ Q) × E) :=
    {z | Sum.elim (fun p ↦ (p, z.2) ∈ S) (fun q ↦ (q, z.2) ∈ T) z.1}
  let f : (P ⊕ Q) → E → ℝ := Sum.elim L K
  let df : (P ⊕ Q) → E → E →L[ℝ] ℝ := Sum.elim D G
  let e : (P ⊕ Q) × E ≃ₜ (P × E) ⊕ (Q × E) := Homeomorph.sumProdDistrib
  have hinl (p : P) (x : E) : e (Sum.inl p, x) = Sum.inl (p, x) := rfl
  have hinr (q : Q) (x : E) : e (Sum.inr q, x) = Sum.inr (q, x) := rfl
  have he : U = e ⁻¹' (Sum.inl '' S ∪ Sum.inr '' T) := by
    ext ⟨p, x⟩
    cases p <;> simp [U, hinl, hinr]
  have hU : IsOpen U := by
    rw [he]
    exact ((isOpenMap_inl _ hS).union (isOpenMap_inr _ hT)).preimage e.continuous
  have combine {Z : Type _} [TopologicalSpace Z] {l : P → E → Z} {k : Q → E → Z}
      (hl : ContinuousOn (fun z : P × E ↦ l z.1 z.2) S)
      (hk : ContinuousOn (fun z : Q × E ↦ k z.1 z.2) T) :
      ContinuousOn (fun z : (P ⊕ Q) × E ↦ Sum.elim l k z.1 z.2) U := by
    have hsplit : ContinuousOn
        (Sum.elim (fun z : P × E ↦ l z.1 z.2) (fun z : Q × E ↦ k z.1 z.2))
        (Sum.inl '' S ∪ Sum.inr '' T) := by
      refine ContinuousOn.union_of_isOpen ?_ ?_ (isOpenMap_inl _ hS) (isOpenMap_inr _ hT)
      · exact Topology.IsEmbedding.inl.isInducing.continuousOn_image_iff.mpr hl
      · exact Topology.IsEmbedding.inr.isInducing.continuousOn_image_iff.mpr hk
    refine (hsplit.comp e.continuous.continuousOn (fun z hz ↦ ?_)).congr ?_
    · rwa [he] at hz
    · rintro ⟨p, x⟩ _
      cases p <;> rfl
  have hder : ∀ p x, (p, x) ∈ U → HasFDerivAt (f p) (df p x) x := by
    intro p x h
    cases p with
    | inl p => exact hd p x h
    | inr q => exact hg q x h
  let : LocallyCompactSpace (P ⊕ Q) := ⟨by
    intro z A hA
    cases z with
    | inl p =>
      rw [nhds_inl] at hA
      obtain ⟨B, hB, hBA, hBc⟩ := local_compact_nhds hA
      refine ⟨Sum.inl '' B, ?_, image_subset_iff.mpr hBA, hBc.image continuous_inl⟩
      rw [nhds_inl, Filter.mem_map]
      exact mem_of_superset hB (subset_preimage_image _ _)
    | inr q =>
      rw [nhds_inr] at hA
      obtain ⟨B, hB, hBA, hBc⟩ := local_compact_nhds hA
      refine ⟨Sum.inr '' B, ?_, image_subset_iff.mpr hBA, hBc.image continuous_inr⟩
      rw [nhds_inr, Filter.mem_map]
      exact mem_of_superset hB (subset_preimage_image _ _)⟩
  have hboth := combine (l := fun p x ↦ (L p x, D p x))
    (k := fun q x ↦ (K q x, G q x)) (hL.prodMk hD) (hK.prodMk hG)
  have hf : ContinuousOn (fun z : (P ⊕ Q) × E ↦ f z.1 z.2) U :=
    hboth.fst.congr (by rintro ⟨p, x⟩ _; cases p <;> rfl)
  have hdf : ContinuousOn (fun z : (P ⊕ Q) × E ↦ df z.1 z.2) U :=
    hboth.snd.congr (by rintro ⟨p, x⟩ _; cases p <;> rfl)
  filter_upwards [UniqueAE.ae_winners_derivative (μ := μ) hU hf hdf hder]
    with x hx p q hp hq ht
  have hp' : UniqueAE.Winner U f x (.inl p) := by
    refine ⟨hp.1, ?_⟩
    intro r hr
    cases r with
    | inl r => exact hp.2 r hr
    | inr r => exact (hq.2 r hr).trans_eq ht.symm
  have hq' : UniqueAE.Winner U f x (.inr q) := by
    refine ⟨hq.1, ?_⟩
    intro r hr
    cases r with
    | inl r => exact (hp.2 r hr).trans_eq ht
    | inr r => exact hq.2 r hr
  exact hx _ _ hp' hq'

section Weighted

open ContinuousLinearMap AE3WeightedChart AE5Weighted

variable {n : ℕ} {A C : Type*} [NormedAddCommGroup A] [NormedSpace ℝ A]
  [LocallyCompactSpace A] [SecondCountableTopology A]
  [NormedAddCommGroup C] [NormedSpace ℝ C] [LocallyCompactSpace C] [SecondCountableTopology C]

private noncomputable def gradient {P : Type*} [NormedAddCommGroup P] [NormedSpace ℝ P]
    (f : P × ℝ → ℝ) (w : Fin n → ℕ) (p : P) (x : Fin n → ℝ) : (Fin n → ℝ) →L[ℝ] ℝ :=
  ∑ i, ((w i : ℝ) * score f p (x i)) • proj i

private theorem weighted_regular {P : Type*} [NormedAddCommGroup P] [NormedSpace ℝ P]
    {U : Set (P × ℝ)} (hU : IsOpen U) {f : P × ℝ → ℝ}
    (hf : AnalyticOnNhd ℝ f U) (w : Fin n → ℕ) :
    IsOpen (domain (n := n) U) ∧
      ContinuousOn (fun z : P × (Fin n → ℝ) ↦ likelihood f (fun _ ↦ 0) w z.1 z.2) (domain U) ∧
      ContinuousOn (fun z : P × (Fin n → ℝ) ↦ gradient f w z.1 z.2) (domain U) ∧
      ∀ p x, (p, x) ∈ domain U →
        HasFDerivAt (likelihood f (fun _ ↦ 0) w p) (gradient f w p x) x := by
  let ev (i : Fin n) (z : P × (Fin n → ℝ)) : P × ℝ := (z.1, z.2 i)
  have he (i : Fin n) : Continuous (ev i) := by fun_prop
  have hm (i : Fin n) : MapsTo (ev i) (domain U) U := fun _ hz ↦ hz i
  have hs : AnalyticOnNhd ℝ (fun z ↦ score f z.1 z.2) U := by
    intro z hz
    exact ((ContinuousLinearMap.apply ℝ ℝ ((0, 1) : P × ℝ)).analyticAt _).comp
      (hf.fderiv_of_isOpen hU z hz)
  refine ⟨?_, ?_, ?_, ?_⟩
  · have hh : domain (n := n) U = ⋂ i, ev i ⁻¹' U := by ext z; simp [domain, ev]
    rw [hh]
    exact isOpen_iInter_of_finite fun i ↦ hU.preimage (he i)
  · simp only [likelihood, zero_add]
    exact continuousOn_finsetSum _ fun i _ ↦
      continuousOn_const.mul (hf.continuousOn.comp (he i).continuousOn (hm i))
  · unfold gradient
    exact continuousOn_finsetSum _ fun i _ ↦
      (continuousOn_const.mul (hs.continuousOn.comp (he i).continuousOn (hm i))).smul
        continuousOn_const
  · intro p x hx
    unfold likelihood gradient
    apply HasFDerivAt.fun_sum
    intro i _
    have h : HasDerivAt (fun t ↦ f (p,t)) (score f p (x i)) (x i) :=
      (hf _ (hx i)).differentiableAt.hasFDerivAt.comp_hasDerivAt (x i)
        ((hasDerivAt_const (x i) p).prodMk (hasDerivAt_id (x i)))
    have hh := ((h.const_add 0).const_mul (w i : ℝ)).comp_hasFDerivAt x
      (proj i : (Fin n → ℝ) →L[ℝ] ℝ).hasFDerivAt
    exact hh

private theorem gradient_coordinate {P : Type*} [NormedAddCommGroup P] [NormedSpace ℝ P]
    (f : P × ℝ → ℝ) (w : Fin n → ℕ) (p : P) (x : Fin n → ℝ) (i : Fin n) :
    gradient f w p x (Pi.single i 1) = (w i : ℝ) * score f p (x i) := by
  simp only [gradient, sum_apply, smul_apply, proj_apply, smul_eq_mul]
  rw [Finset.sum_eq_single i]
  · simp
  · intro j _ hji
    simp [Pi.single_eq_of_ne hji]
  · simp

/-- Positive multiplicities cancel when one compares observation scores
at tied winners of two analytic scalar likelihood charts. -/
theorem ae_weighted_cross_scores
    {U : Set (A × ℝ)} (hU : IsOpen U) {f : A × ℝ → ℝ} (hf : AnalyticOnNhd ℝ f U)
    {V : Set (C × ℝ)} (hV : IsOpen V) {g : C × ℝ → ℝ} (hg : AnalyticOnNhd ℝ g V)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ p q,
      UniqueAE.Winner (domain U) (likelihood f (fun _ ↦ 0) w) x p →
      UniqueAE.Winner (domain V) (likelihood g (fun _ ↦ 0) w) x q →
      likelihood f (fun _ ↦ 0) w p x = likelihood g (fun _ ↦ 0) w q x →
      ∀ i, score f p (x i) = score g q (x i) := by
  obtain ⟨hS, hL, hD, hd⟩ := weighted_regular hU hf w
  obtain ⟨hT, hK, hG, hg'⟩ := weighted_regular hV hg w
  filter_upwards [ae_cross_derivative (μ := volume) hS hT hL hK hD hG hd hg']
    with x hx p q hp hq ht i
  have h := congrArg (fun d : (Fin n → ℝ) →L[ℝ] ℝ ↦ d (Pi.single i 1)) (hx p q hp hq ht)
  rw [gradient_coordinate, gradient_coordinate] at h
  exact mul_left_cancel₀ (by exact_mod_cast (hw i).ne') h

end Weighted

end UnivariateML.AE6Compete

end
