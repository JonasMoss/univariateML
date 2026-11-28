module

public import UnivariateML.Generic.AE4Analytic
public import UnivariateML.Generic.AE5Weighted
public import UnivariateML.Generic.AE7Envelope

set_option linter.style.header false

/-! Analytic incidence for the comparison of two weighted envelopes with
different parameter dimensions. -/

@[expose] public section

open Set Filter MeasureTheory ContinuousLinearMap
open scoped Topology

namespace UnivariateML.AE11Cross

/-- Two analytic log likelihoods on open charts have almost everywhere
different attained heights if the score germs cannot agree, and the
number of free observations exceeds the sum of the chart dimensions.
Each chart has its own parameter-only offset. -/
theorem ae_height_ne {d e n : ℕ} (hn : d + e < n)
    {U : Set ((Fin d → ℝ) × ℝ)} {V : Set ((Fin e → ℝ) × ℝ)}
    (hU : IsOpen U) (hV : IsOpen V)
    {f : (Fin d → ℝ) × ℝ → ℝ} {g : (Fin e → ℝ) × ℝ → ℝ}
    {c : (Fin d → ℝ) → ℝ} {a : (Fin e → ℝ) → ℝ}
    (hf : AnalyticOnNhd ℝ f U) (hg : AnalyticOnNhd ℝ g V)
    (hc : ContinuousOn (fun z : (Fin d → ℝ) × ℝ ↦ c z.1) U)
    (ha : ContinuousOn (fun z : (Fin e → ℝ) × ℝ ↦ a z.1) V)
    (hsep : ∀ p q t, (p,t) ∈ U → (q,t) ∈ V →
      ¬ ∀ᶠ y in 𝓝 t, AE5Weighted.score f p y = AE5Weighted.score g q y)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ p q,
      UniqueAE.Winner (AE3WeightedChart.domain U) (AE3WeightedChart.likelihood f c w) x p →
      UniqueAE.Winner (AE3WeightedChart.domain V) (AE3WeightedChart.likelihood g a w) x q →
      AE3WeightedChart.likelihood f c w p x ≠ AE3WeightedChart.likelihood g a w q x := by
  let L : (Fin (d+e) → ℝ) →L[ℝ] (Fin d → ℝ) := pi fun i ↦ proj (Fin.castAdd e i)
  let R : (Fin (d+e) → ℝ) →L[ℝ] (Fin e → ℝ) := pi fun i ↦ proj (Fin.natAdd d i)
  let fd (z : (Fin d → ℝ) × ℝ) := AE5Weighted.score f z.1 z.2
  let gd (z : (Fin e → ℝ) × ℝ) := AE5Weighted.score g z.1 z.2
  let F (z : (Fin (d+e) → ℝ) × ℝ) := fd (L z.1,z.2) - gd (R z.1,z.2)
  let S : Set ((Fin (d+e) → ℝ) × (Fin n → ℝ)) :=
    {z | ∀ i, (L z.1,z.2 i) ∈ U ∧ (R z.1,z.2 i) ∈ V}
  have hfd : AnalyticOnNhd ℝ fd U := fun z hz ↦
    ((ContinuousLinearMap.apply ℝ ℝ ((0,1) : (Fin d → ℝ) × ℝ)).analyticAt _).comp
      (hf.fderiv_of_isOpen hU z hz)
  have hgd : AnalyticOnNhd ℝ gd V := fun z hz ↦
    ((ContinuousLinearMap.apply ℝ ℝ ((0,1) : (Fin e → ℝ) × ℝ)).analyticAt _).comp
      (hg.fderiv_of_isOpen hV z hz)
  have hderf (p t) (h : (p,t) ∈ U) : HasDerivAt (fun y ↦ f (p,y)) (fd (p,t)) t :=
    (hf (p,t) h).differentiableAt.hasFDerivAt.comp_hasDerivAt t
      ((hasDerivAt_const t p).prodMk (hasDerivAt_id t))
  have hderg (p t) (h : (p,t) ∈ V) : HasDerivAt (fun y ↦ g (p,y)) (gd (p,t)) t :=
    (hg (p,t) h).differentiableAt.hasFDerivAt.comp_hasDerivAt t
      ((hasDerivAt_const t p).prodMk (hasDerivAt_id t))
  have hInc := AE4Analytic.ae_no_analytic_incidence hn S F (by
      intro z hz i
      let l := L.prodMap (ContinuousLinearMap.id ℝ ℝ)
      let r := R.prodMap (ContinuousLinearMap.id ℝ ℝ)
      exact ((hfd _ (hz i).1).comp (x := (z.1,z.2 i)) (l.analyticAt _)).sub
        ((hgd _ (hz i).2).comp (x := (z.1,z.2 i)) (r.analyticAt _)))
    (by
      intro z hz i he
      exact hsep _ _ _ (hz i).1 (hz i).2 (he.mono fun y hy ↦ sub_eq_zero.mp hy))
  have hEq := AE7Envelope.ae_cross_scores hU hV hf.continuousOn hg.continuousOn
    hfd.continuousOn hgd.continuousOn hc ha hderf hderg w hw
  filter_upwards [hInc,hEq] with x hi he p q hp hq h
  have hL : L (Fin.append p q) = p := funext (Fin.append_left p q)
  have hR : R (Fin.append p q) = q := funext (Fin.append_right p q)
  have hS : (Fin.append p q,x) ∈ S := by
    intro i
    change (L (Fin.append p q),x i) ∈ U ∧ (R (Fin.append p q),x i) ∈ V
    rw [hL,hR]
    exact ⟨hp.1 i,hq.1 i⟩
  obtain ⟨i,hne⟩ := hi _ hS
  apply hne
  change fd (L (Fin.append p q),x i) - gd (R (Fin.append p q),x i) = 0
  rw [hL,hR,sub_eq_zero]
  exact he p q hp hq h i

end UnivariateML.AE11Cross

end
