module

public import Asymptotics.Intrinsic.Clearance
public import Asymptotics.Intrinsic.Expansion
import all Asymptotics.Intrinsic.Drift

set_option linter.style.header false

/-!
# An intrinsic likelihood expansion on shrinking Hellinger balls

## Deviations

The uniform expansion with the centered root process requires no additional
empirical process assumption. Replacing it by the score uses an explicit
uniform linearization hypothesis. No estimator, selection or cone is assumed.
-/

@[expose] public section

open MeasureTheory RealInnerProductSpace Filter Topology
namespace Asymptotics.Intrinsic

variable {X Ω E : Type*} [MeasurableSpace X] [MeasurableSpace Ω]
    {P : Measure Ω} {ν μ : Measure X}
    [NormedAddCommGroup E] [InnerProductSpace ℝ E] [MeasurableSpace E]
    {p : X → ℝ} {Q : Set (X → ℝ)} {s : X → E} {a : (X → ℝ) → E}

/-- A finite tangent frame uses actual score versions on the observation
space. The coefficient length agrees with the orthogonal projection norm. -/
structure FlatModel (μ ν : Measure X) (p : X → ℝ) (Q : Set (X → ℝ))
    (s : X → E) (a : (X → ℝ) → E) (T : Submodule ℝ (Lp ℝ 2 μ))
    [T.HasOrthogonalProjection] : Prop where
  law : ν = μ.withDensity fun x ↦ ENNReal.ofReal (p x)
  truth : Measurable p ∧ Integrable p μ ∧ (∀ x, 0 ≤ p x) ∧ (∫ x, p x ∂μ) = 1
  trials : ∀ q ∈ Q, Measurable q ∧ Integrable q μ ∧ (∀ x, 0 ≤ q x) ∧ (∫ x, q x ∂μ) = 1
  score : Measurable s
  moment : MemLp s 2 ν
  isotropic : (∫ x, gram s x ∂ν) = ContinuousLinearMap.id ℝ E
  representative : ∀ q ∈ Q, ⇑(T.starProjection (chord μ p q)) =ᵐ[μ] tangentValue p s a q
  isometry : ∀ q ∈ Q, ‖T.starProjection (chord μ p q)‖ = ‖a q‖
  flat : UniformFlat μ p Q (tangentValue p s a)

/-- Failure includes any observed zero. Thus Real.log is used only after
positivity on the entire observed window has been established. -/
def ExpansionOn (S : IIDSample P ν) (μ : Measure X) (p : X → ℝ)
    (Q : Set (X → ℝ)) (r : ℕ → ℝ) (L : ℕ → Ω → (X → ℝ) → ℝ) : Prop :=
  ∀ ε η : ℝ, 0 < ε → 0 < η → ∀ᶠ n : ℕ in atTop,
    P.real {ω | ∃ q ∈ Q, hellingerSq μ p q ≤ r n ^ 2 ∧
      ¬ ((∀ i ∈ Finset.range n, 0 < p (S.obs i ω) ∧ 0 < q (S.obs i ω)) ∧
        |(∑ i ∈ Finset.range n, (Real.log (q (S.obs i ω)) - Real.log (p (S.obs i ω)))) -
          L n ω q + 2 * (n * hellingerSq μ p q)| ≤ ε)} < η

variable {T : Submodule ℝ (Lp ℝ 2 μ)} [T.HasOrthogonalProjection]
    [IsProbabilityMeasure P] [FiniteDimensional ℝ E] [BorelSpace E]

/-- Uniform expansion with any simultaneous approximation to the centered
sum of doubled root increments. -/
theorem FlatModel.expansion (H : FlatModel μ ν p Q s a T) (S : IIDSample P ν)
    {r : ℕ → ℝ} {K : ℝ} (hk : 0 < K) (hr : Tendsto r atTop (𝓝 0))
    (hw : ∀ᶠ n : ℕ in atTop, 0 < r n ∧ n * r n ^ 2 ≤ K)
    {L : ℕ → Ω → (X → ℝ) → ℝ}
    (hlin : ∀ ε η : ℝ, 0 < ε → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ∃ q ∈ Q, hellingerSq μ p q ≤ r n ^ 2 ∧
        ε ≤ |fluctuation (Finset.range n) (fun i ↦ S.obs i ω) μ p q - L n ω q|} < η) :
    ExpansionOn S μ p Q r L := by
  intro ε η he hη
  obtain ⟨hp, hi, hn, hp1⟩ := H.truth
  have hq : ∀ q ∈ Q, Integrable q μ ∧ ∀ x, 0 ≤ q x :=
    fun q hq ↦ ⟨(H.trials q hq).2.1, (H.trials q hq).2.2.1⟩
  have ha : ∀ q ∈ Q, ‖a q‖ ^ 2 ≤ 4 * hellingerSq μ p q := by
    intro q hmem
    rw [tangent_split T hi hn (hq q hmem).1 (hq q hmem).2, H.isometry q hmem]
    exact le_add_of_nonneg_right (sq_nonneg _)
  let t := min 1 (ε / (4 * K + ε))
  have ht : 0 < t := by unfold t; positivity
  have ht1 : t ≤ 1 := min_le_left _ _
  have hte : t * (4 * K + ε) ≤ ε :=
    (le_div_iff₀ (by positivity : 0 < 4 * K + ε)).mp (min_le_right _ _)
  have hη' : 0 < η / 3 := by positivity
  filter_upwards [hw, H.flat.quadratic_variation S T hp hn hi H.law hq H.score H.moment
    H.isotropic H.representative H.isometry hk hr hw he hη',
    H.flat.max_increment S hp hn H.law (fun q hmem ↦ (hq q hmem).2)
      H.score H.moment ha hk hr hw ht hη',
    hlin (ε / 4) _ (by positivity) hη'] with n hw' hvar hmax hL
  have hpobs : ∀ᵐ ω ∂P, ∀ i, 0 < p (S.obs i ω) := by
    have hh : ∀ᵐ x ∂ν, 0 < p x := by
      rw [H.law]
      exact (ae_withDensity_iff hp.ennreal_ofReal).mpr
        (ae_of_all _ fun _ h ↦ ENNReal.ofReal_ne_zero_iff.mp h)
    apply ae_all_iff.mpr
    intro i
    rw [← (S.law i).map_eq] at hh
    exact ae_of_ae_map (S.law i).aemeasurable hh
  generalize hV : {ω | ∃ q ∈ Q, hellingerSq μ p q ≤ r n ^ 2 ∧
    ε ≤ |(∑ i ∈ Finset.range n, increment p q (S.obs i ω) ^ 2) -
      4 * n * hellingerSq μ p q|} = V at hvar
  generalize hM : {ω | ∃ q ∈ Q, hellingerSq μ p q ≤ r n ^ 2 ∧
    ∃ i ∈ Finset.range n, t ≤ |increment p q (S.obs i ω)|} = M at hmax
  generalize hD : {ω | ∃ q ∈ Q, hellingerSq μ p q ≤ r n ^ 2 ∧
    ε / 4 ≤ |fluctuation (Finset.range n) (fun i ↦ S.obs i ω) μ p q - L n ω q|} = D at hL
  refine lt_of_le_of_lt (b := P.real (V ∪ M ∪ D)) ?_ ?_
  · apply ENNReal.toReal_mono (measure_ne_top _ _)
    apply measure_mono_ae
    filter_upwards [hpobs] with ω hω
    rintro ⟨q, hm, hd, hbad⟩
    rw [← hV, ← hM, ← hD]
    by_contra hnot
    apply hbad
    obtain ⟨hqm, hqi, hqn, hq1⟩ := H.trials q hm
    have hmx (i : ℕ) (his : i ∈ Finset.range n) : |increment p q (S.obs i ω)| ≤ t :=
      le_of_not_ge fun hge ↦ hnot (Or.inl (Or.inr ⟨q, hm, hd, i, his, hge⟩))
    refine ⟨fun i his ↦ ⟨hω i, (observed_log (p := p) (q := q) (hω i) (hqn _)
      ((hmx i his).trans ht1)).1⟩, ?_⟩
    have hv : |(∑ i ∈ Finset.range n, increment p q (S.obs i ω) ^ 2) -
        4 * (n * hellingerSq μ p q)| ≤ ε := by
      rw [← mul_assoc]
      exact le_of_not_ge fun hge ↦ hnot (Or.inl (Or.inl ⟨q, hm, hd, hge⟩))
    have hl : |fluctuation (Finset.range n) (fun i ↦ S.obs i ω) μ p q - L n ω q| ≤ ε / 4 :=
      le_of_not_ge fun hge ↦ hnot (Or.inr ⟨q, hm, hd, hge⟩)
    rw [fluctuation, mean_increment hp hqm hn hqn hi hqi hp1 hq1, Finset.card_range,
      mul_neg, sub_neg_eq_add] at hl
    have hb := expansion_bound (Finset.range n) (fun i ↦ S.obs i ω)
      (p := p) (q := q) (fun i _ ↦ hω i) (fun _ _ ↦ hqn _) hmx ht1 hl hv
    refine hb.trans ?_
    have hu : (∑ i ∈ Finset.range n, increment p q (S.obs i ω) ^ 2) ≤ 4 * K + ε := by
      linarith only [(abs_le.mp hv).2, hw'.2, mul_le_mul_of_nonneg_left hd (Nat.cast_nonneg n)]
    linarith only [(mul_le_mul_of_nonneg_left hu ht.le).trans hte]
  · linarith only [measureReal_union_le (μ := P) V M, measureReal_union_le (μ := P)
      (V ∪ M) D, hvar, hmax, hL]

/-- The intrinsic second order expansion requires no entropy hypothesis
when the linear term is kept as the centered root process. -/
theorem FlatModel.root_expansion (H : FlatModel μ ν p Q s a T) (S : IIDSample P ν)
    {r : ℕ → ℝ} {K : ℝ} (hk : 0 < K) (hr : Tendsto r atTop (𝓝 0))
    (hw : ∀ᶠ n : ℕ in atTop, 0 < r n ∧ n * r n ^ 2 ≤ K) :
    ExpansionOn S μ p Q r (fun n ω q ↦
      fluctuation (Finset.range n) (fun i ↦ S.obs i ω) μ p q) := by
  apply H.expansion S hk hr hw
  intro ε η he hη
  filter_upwards with n
  simpa [not_le.mpr he] using hη

end Asymptotics.Intrinsic
end
