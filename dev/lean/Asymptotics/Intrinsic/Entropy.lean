module

public import Asymptotics.Intrinsic.Symmetrization
import all Asymptotics.Intrinsic.Envelope
import all Asymptotics.Intrinsic.Drift

set_option linter.style.header false

/-!
# From polynomial covers to the empirical condition

## Deviations

Polynomial covers of the observed residuals are an explicit hypothesis.
Their reference scale can be much larger than the residual envelope.
We assume an integrable version of the paired supremum on each small ball.
-/

@[expose] public section
open MeasureTheory ProbabilityTheory Finset RealInnerProductSpace Filter Topology
namespace Asymptotics.Intrinsic

variable {X Ω ι : Type*} [MeasurableSpace X] [MeasurableSpace Ω]
    {ν μ : Measure X} {P : Measure Ω} [IsProbabilityMeasure P] {n : ℕ}

noncomputable def radius (B : X → ℝ) (x : Fin n → X) : ℝ :=
  Real.sqrt (∑ i, B (x i) ^ 2)

noncomputable def vectors (g : ι → X → ℝ) (x : Fin n → X) (t : ι) :
    EuclideanSpace ℝ (Fin n) := WithLp.toLp 2 fun i ↦ g t (x i)

section
variable [IsProbabilityMeasure ν]

theorem radius_mean {B : X → ℝ} (hi : Integrable (fun x ↦ B x ^ 2) ν)
    {b : ℝ} (hb : 0 ≤ b) (he : (∫ x, B x ^ 2 ∂ν) ≤ b ^ 2) (n : ℕ) :
    Integrable (radius B) (iidLaw ν n) ∧
      (∫ x, radius B x ∂(iidLaw ν n)) ≤ Real.sqrt n * b := by
  let f (i : Fin n) (x : Fin n → X) := B (x i) ^ 2
  have hl (i : Fin n) := (measurePreserving_eval (fun _ : Fin n ↦ ν) i).hasLaw
  have hf (i) : Integrable (f i) (iidLaw ν n) := (hl i).integrable_comp hi
  have hh (i) : (∫ x, f i x ∂(iidLaw ν n)) = ∫ x, B x ^ 2 ∂ν :=
    (hl i).integral_comp hi.aestronglyMeasurable
  have hs : Integrable (fun x ↦ ∑ i, f i x) (iidLaw ν n) :=
    integrable_finsetSum _ (fun i _ ↦ hf i)
  have heq : (radius B : (Fin n → X) → ℝ) ^ 2 = fun x ↦ ∑ i, f i x := by
    funext x
    exact Real.sq_sqrt (sum_nonneg fun i _ ↦ sq_nonneg (B (x i)))
  have h2 : MemLp (radius B) 2 (iidLaw ν n) := by
    apply (memLp_two_iff_integrable_sq
      (Real.continuous_sqrt.comp_aestronglyMeasurable hs.aestronglyMeasurable)).mpr
    change Integrable ((radius B : (Fin n → X) → ℝ) ^ 2) (iidLaw ν n)
    rwa [heq]
  refine ⟨h2.integrable one_le_two, ?_⟩
  have hv := variance_nonneg (radius B) (iidLaw ν n)
  rw [variance_eq_sub h2, heq, integral_finsetSum _ (fun i _ ↦ hf i)] at hv
  simp only [hh, sum_const, card_univ, Fintype.card_fin, nsmul_eq_mul] at hv
  apply le_of_sq_le_sq _ (by positivity)
  rw [mul_pow, Real.sq_sqrt (Nat.cast_nonneg n)]
  exact (sub_nonneg.mp hv).trans (mul_le_mul_of_nonneg_left he (by positivity))

theorem radius_dom {B : X → ℝ} {g : ι → X → ℝ}
    (hb : ∀ᵐ x ∂ν, ∀ t, |g t x| ≤ B x) (n : ℕ) :
    ∀ᵐ x ∂(iidLaw ν n), ∀ t, ‖vectors g x t‖ ≤ radius B x := by
  have hall := ae_all_iff.mpr fun i : Fin n ↦
    (measurePreserving_eval (fun _ : Fin n ↦ ν) i).quasiMeasurePreserving.ae hb
  filter_upwards [hall] with x h
  intro t
  apply le_of_sq_le_sq _ (Real.sqrt_nonneg _)
  rw [Real.sq_sqrt (sum_nonneg fun i _ ↦ sq_nonneg _), EuclideanSpace.norm_sq_eq]
  exact sum_le_sum fun i _ ↦ pow_le_pow_left₀ (norm_nonneg _) (h i t) 2

omit [IsProbabilityMeasure P] in
theorem cover_maximal (S : IIDSample P ν) {g : ι → X → ℝ} (hg : ∀ t, Integrable (g t) ν)
    {B G : X → ℝ} {c C r : ℝ} (hc : 0 ≤ c) (hC : 0 ≤ C) (hr : 0 < r)
    (hn : 0 < n) (m : ℕ)
    (hi : Integrable (fun x ↦ B x ^ 2) ν)
    (he : (∫ x, B x ^ 2 ∂ν) ≤ (r / 4 ^ m) ^ 2)
    (hd : ∀ᵐ x ∂ν, ∀ t, |g t x| ≤ B x)
    (hj : Integrable (fun x ↦ G x ^ 2) ν)
    (hk : (∫ x, G x ^ 2 ∂ν) ≤ (C * r) ^ 2)
    (hs : PairedSup ν g n)
    (hcov : ∀ᵐ x ∂(iidLaw ν n), PolynomialCover (vectors g x)
      (radius G x + Real.sqrt n * r) c) :
    ∃ A : Ω → ℝ, Integrable A P ∧ (∀ᵐ ω ∂P, 0 ≤ A ω) ∧
      (∫ ω, A ω ∂P) ≤ (2 * (C + 2) * (12 * (c * (m + 1 : ℝ)) + 9) / 4 ^ m) *
        (Real.sqrt n * r) ∧
      ∀ᵐ ω ∂P, ∀ t, |(∑ i ∈ range n, g t (S.obs i ω)) - n * (∫ y, g t y ∂ν)| ≤ A ω := by
  obtain ⟨hF, hF'⟩ := radius_mean hi (by positivity) he n
  obtain ⟨hG, hG'⟩ := radius_mean hj (by positivity) hk n
  let K := 12 * (c * (m + 1 : ℝ)) + 9
  let J := fun x : Fin n → X ↦ radius G x + Real.sqrt n * r
  have hJ : Integrable J (iidLaw ν n) := hG.add (integrable_const _)
  have hM := (hF.add (hJ.div_const ((4 : ℝ) ^ m))).mul_const K
  have hb : ∀ᵐ x ∂(iidLaw ν n), SignedBound g x ((radius B x + J x / 4 ^ m) * K) := by
    filter_upwards [hcov, radius_dom hd n] with x hx hx'
    exact hx.localize hc (add_pos_of_nonneg_of_pos (Real.sqrt_nonneg _) (by positivity))
      (Real.sqrt_nonneg _) hx' m
  obtain ⟨A, ha, hp, hmean, hall⟩ := iid_symmetrize S hg hs hM hb
  refine ⟨A, ha, hp, hmean.trans ?_, hall⟩
  have hJ' : (∫ x, J x ∂(iidLaw ν n)) ≤ Real.sqrt n * (C * r) + Real.sqrt n * r := by
    unfold J
    rw [integral_add hG (integrable_const _), integral_const, probReal_univ, one_smul]
    exact add_le_add_left hG' _
  simp only [Pi.add_apply]
  rw [integral_mul_const, integral_add hF (hJ.div_const _), integral_div]
  refine le_trans (mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_right
    (add_le_add hF' (div_le_div_of_nonneg_right hJ' (by positivity : (0 : ℝ) ≤ 4 ^ m)))
      (by unfold K; positivity : 0 ≤ K)) (by norm_num : (0 : ℝ) ≤ 2)) ?_
  unfold K
  exact le_of_eq (by ring)
end

theorem cover_depth {C c ε : ℝ} (hC : 0 ≤ C) (hc : 0 ≤ c) (hε : 0 < ε) :
    ∃ m : ℕ, 2 * (C + 2) * (12 * (c * (m + 1 : ℝ)) + 9) / 4 ^ m ≤ ε := by
  obtain ⟨m, hm⟩ := pow_unbounded_of_one_lt (2 * (C + 2) * (12 * c + 9) / ε)
    (by norm_num : (1 : ℝ) < 2)
  have hk : (m : ℝ) + 1 ≤ 2 ^ m := by
    clear hm
    induction m with
    | zero => norm_num
    | succ m ih => rw [Nat.cast_succ, pow_succ]; linarith [Nat.cast_nonneg (α := ℝ) m]
  refine ⟨m, ?_⟩
  rw [div_le_iff₀ (by positivity), show (4 : ℝ) ^ m = 2 ^ m * 2 ^ m by
    rw [← mul_pow]; norm_num]
  have hl : 12 * (c * (m + 1 : ℝ)) + 9 ≤ (12 * c + 9) * 2 ^ m := by
    nlinarith [mul_le_mul_of_nonneg_left hk hc, Nat.cast_nonneg (α := ℝ) m]
  refine (mul_le_mul_of_nonneg_left hl (by positivity : 0 ≤ 2 * (C + 2))).trans ?_
  rw [← mul_assoc, ← mul_assoc]
  exact mul_le_mul_of_nonneg_right (by rw [mul_comm ε]; exact (div_lt_iff₀ hε).mp hm |>.le)
    (by positivity)

variable {p : X → ℝ} {Q : Set (X → ℝ)}
    {T : Submodule ℝ (Lp ℝ 2 μ)} [T.HasOrthogonalProjection] {d : ℕ}

local notation "V" => EuclideanSpace ℝ (Fin d)
variable {s : X → EuclideanSpace ℝ (Fin d)} {a : (X → ℝ) → EuclideanSpace ℝ (Fin d)}

noncomputable def localClass (μ : Measure X) (p : X → ℝ) (Q : Set (X → ℝ))
    (s : X → V) (a : (X → ℝ) → V) (r : ℝ)
    (q : {q ∈ Q | hellingerSq μ p q ≤ r ^ 2}) : X → ℝ :=
  scoreResidual p q.val s (a q.val)

/-- The cost of the reference scale is O(r) in population L².
The mesh includes a deterministic floor so that it stays positive on zero samples. -/
def LocalEntropy (μ ν : Measure X) (p : X → ℝ) (Q : Set (X → ℝ))
    (s : X → V) (a : (X → ℝ) → V) : Prop :=
  ∃ c C ρ : ℝ, 0 ≤ c ∧ 0 ≤ C ∧ 0 < ρ ∧ ∀ r : ℝ, 0 < r → r ≤ ρ →
    ∃ G : X → ℝ, Integrable (fun x ↦ G x ^ 2) ν ∧ (∫ x, G x ^ 2 ∂ν) ≤ (C * r) ^ 2 ∧
      ∀ n : ℕ, 0 < n → PairedSup ν (localClass μ p Q s a r) n ∧
        ∀ᵐ x ∂(iidLaw ν n), PolynomialCover (vectors (localClass μ p Q s a r) x)
          (radius G x + Real.sqrt n * r) c

theorem FlatModel.empirical_of_entropy (H : FlatModel μ ν p Q s a T)
    (S : IIDSample P ν) (J : V →ₗᵢ[ℝ] Lp ℝ 2 μ)
    (hj : ∀ u, J u ∈ T) (hc : ∀ u : V, (∫ x, ⟪s x, u⟫ ∂ν) = 0)
    (ha : ∀ q ∈ Q, J (a q) = T.starProjection (chord μ p q))
    (h : LocalEntropy μ ν p Q s a) :
    EmpiricalSmall S μ p Q (fun n ω ↦ J (normalizedScore S s n ω)) := by
  have : IsProbabilityMeasure ν := (S.law 0).isProbabilityMeasure_iff.mp inferInstance
  apply H.empirical_of_residual S J hj hc ha
  intro ε hε
  obtain ⟨c, C, ρ, hcp, hC, hρ, hcov⟩ := h
  obtain ⟨m, hm⟩ := cover_depth hC hcp hε
  obtain ⟨δ, hδ, hflat⟩ := H.flat ((1 / 4 ^ m) ^ 2) (by positivity)
  refine ⟨min ρ δ, lt_min hρ hδ, fun r hr hr' n hn ↦ ?_⟩
  obtain ⟨G, hi, he, hg⟩ := hcov r hr (le_min_iff.mp hr').1
  obtain ⟨B, hb, hsmall, hall⟩ := hflat r hr (le_min_iff.mp hr').2
  obtain ⟨hs, hnet⟩ := hg n hn
  obtain ⟨hp, hpi, hpn, _⟩ := H.truth
  let F := fun x ↦ B x / Real.sqrt (p x)
  have hf : Integrable (fun x ↦ F x ^ 2) ν ∧ (∫ x, F x ^ 2 ∂ν) ≤ (r / 4 ^ m) ^ 2 := by
    rw [H.law]
    obtain ⟨hi', he'⟩ := observed_envelope hp hpn hb
    exact ⟨hi', (he'.trans hsmall).trans (le_of_eq (by ring))⟩
  let g := localClass μ p Q s a r
  have hd : ∀ᵐ x ∂ν, ∀ t, |g t x| ≤ F x := by
    rw [H.law]
    apply (ae_withDensity_iff hp.ennreal_ofReal).mpr
    filter_upwards [hall] with x hx
    intro hx' t
    have hpos := ENNReal.ofReal_ne_zero_iff.mp hx'
    unfold g localClass scoreResidual F
    rw [observed_residual p t.val s a hpos ((H.trials t.val t.property.1).2.2.1 x),
      abs_div, abs_of_nonneg (Real.sqrt_nonneg _)]
    exact div_le_div_of_nonneg_right (hx _ t.property.1 t.property.2) (Real.sqrt_nonneg _)
  have hint : ∀ t, Integrable (g t) ν := by
    rintro ⟨q, hq, _⟩
    obtain ⟨hqm, hqi, hqn, _⟩ := H.trials q hq
    have hr' : Integrable (LocalRootExtended.densityRatio p q) ν := by
      rw [H.law]
      exact LocalRootExtended.densityRatio_integrable hp hqm hpn hqn hpi hqi
    have hu : Integrable (fun x ↦ ⟪s x, a q⟫) ν := by
      have hu' : Continuous (fun x : V ↦ ⟪x, a q⟫) := continuous_id.inner continuous_const
      apply ((H.moment.integrable one_le_two).norm.mul_const ‖a q‖).mono'
        (hu'.measurable.comp H.score).aestronglyMeasurable
      exact ae_of_all _ fun _ ↦ abs_real_inner_le_norm _ _
    exact ((hr'.sub (integrable_const 1)).const_mul 2).sub hu
  obtain ⟨A, hi', hn', he', hdom⟩ := cover_maximal S hint hcp hC hr hn m
    hf.1 hf.2 hd hi he hs hnet
  refine ⟨A, hi', hn', he'.trans (mul_le_mul_of_nonneg_right hm (by positivity)), ?_⟩
  filter_upwards [hdom] with ω hω
  exact fun q hq hdist ↦ hω ⟨q, hq, hdist⟩

/-- Intrinsic Gaussian limit under polynomial local covers. -/
theorem FlatModel.gaussian_of_entropy [MeasurableSpace (Lp ℝ 2 μ)] [BorelSpace (Lp ℝ 2 μ)]
    [SecondCountableTopology (Lp ℝ 2 μ)] (H : FlatModel μ ν p Q s a T)
    (S : IIDSample P ν) (hp : p ∈ Q) (J : V →ₗᵢ[ℝ] Lp ℝ 2 μ)
    (hc : ∀ u : V, (∫ x, ⟪s x, u⟫ ∂ν) = 0)
    (hreach : ∀ u : V, ∀ δ : ℝ, 0 < δ → ∀ᶠ n : ℕ in atTop,
      ∃ q ∈ Q, ‖scaled μ p n q - J u‖ < δ)
    (hj : ∀ u, J u ∈ T) (ha : ∀ q ∈ Q, J (a q) = T.starProjection (chord μ p q))
    (h : LocalEntropy μ ν p Q s a)
    {fit : ℕ → Ω → X → ℝ}
    (hcons : ∀ ρ η : ℝ, 0 < ρ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ρ ^ 2 < hellingerSq μ p (fit n ω)} < η)
    (hf : ∀ δ η : ℝ, 0 < δ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ¬ Compares S p Q n ω (fit n ω) δ} < η)
    (hm : ∀ n, AEMeasurable (fun ω ↦ scaled μ p n (fit n ω)) P) :
    TendstoInDistribution (fun n ω ↦ scaled μ p n (fit n ω)) atTop J (fun _ ↦ P)
      (multivariateGaussian (0 : V) 1) := by
  exact H.gaussian_of_empirical S hp J hc hreach
    (H.empirical_of_entropy S J hj hc ha h) hcons hf hm

/-- Separate covers for increments and projected scores suffice. -/
theorem PolynomialCover.sub {v w : ι → EuclideanSpace ℝ (Fin n)} {J c d : ℝ}
    (hv : PolynomialCover v J c) (hw : PolynomialCover w J d)
    (hj : 0 ≤ J) (hc : 0 ≤ c) (hd : 0 ≤ d) :
    PolynomialCover (fun t ↦ v t - w t) J (2 * (c + d)) := by
  classical
  intro k
  obtain ⟨D, hs, hx⟩ := hv (k+1)
  obtain ⟨E, ht, hy⟩ := hw (k+1)
  refine ⟨(D ×ˢ E).image (fun u ↦ u.1 - u.2), ?_, fun t ↦ ?_⟩
  · refine (Nat.cast_le.mpr card_image_le).trans ?_
    rw [card_product, Nat.cast_mul]
    refine (mul_le_mul hs ht (by positivity) (by positivity)).trans ?_
    rw [← Real.exp_add, Nat.cast_succ, Real.exp_le_exp]
    nlinarith [mul_nonneg hc (Nat.cast_nonneg (α := ℝ) k),
      mul_nonneg hd (Nat.cast_nonneg (α := ℝ) k)]
  obtain ⟨u, hu, h1⟩ := hx t
  obtain ⟨z, hz, h2⟩ := hy t
  refine ⟨u - z, mem_image.mpr ⟨(u,z), mem_product.mpr ⟨hu, hz⟩, rfl⟩, ?_⟩
  rw [show v t - w t - (u - z) = v t - u - (w t - z) by abel]
  refine (norm_sub_le _ _).trans ((add_le_add h1 h2).trans ?_)
  rw [pow_succ]
  field_simp
  linarith

end Asymptotics.Intrinsic
end
