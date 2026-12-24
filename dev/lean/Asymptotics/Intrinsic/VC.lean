module

public import Asymptotics.Intrinsic.Packing
public import Mathlib.Combinatorics.SetFamily.Shatter
public import Mathlib.Data.Nat.Choose.Bounds
import all Asymptotics.Intrinsic.Drift
import all Asymptotics.Local.RootDensityRatio
import all Asymptotics.Intrinsic.Envelope

set_option linter.style.header false

/-!
# VC subgraphs and the intrinsic Gaussian limit

## Deviations

Shattering concerns actual pointwise versions. We require measurability
and integrability of a paired supremum separately.
-/

@[expose] public section
open Finset Real MeasureTheory ProbabilityTheory RealInnerProductSpace Filter Topology
namespace Asymptotics.Intrinsic
variable {X ι : Type*} {n d : ℕ}

/-- No finite list of more than D points and thresholds realizes every labelling. -/
def VCSubgraph (g : ι → X → ℝ) (D : ℕ) : Prop :=
  ∀ {α : Type} [Fintype α] (x : α → X) (u : α → ℝ),
    (∀ S : Finset α, ∃ t, ∀ i, i ∈ S ↔ u i < g t (x i)) → Fintype.card α ≤ D

open scoped Classical in
theorem VCSubgraph.growth {g : ι → X → ℝ} {D : ℕ}
    (h : VCSubgraph g D) (x : Fin n → X) :
    Growth (vectors g x) (2 * (D : ℝ) + 1) := by
  intro A s y hy hs
  let f (t : ι) := univ.filter fun z : ↥s ↦ z.val.2 < g t (x z.val.1)
  let F := A.image f
  have hvc : F.vcDim ≤ D := by
    apply Finset.sup_le
    intro B hB
    have hb := mem_shatterer.mp hB
    rw [← Fintype.card_coe]
    apply h (fun i : ↥B ↦ x i.val.val.1) (fun i ↦ i.val.val.2)
    intro S
    obtain ⟨U, hu, he⟩ := hb (show S.image Subtype.val ⊆ B by
      intro z hz
      obtain ⟨i, _, rfl⟩ := mem_image.mp hz
      exact i.property)
    obtain ⟨t, _, rfl⟩ := mem_image.mp hu
    refine ⟨t, fun i ↦ ?_⟩
    have hh := Finset.ext_iff.mp he i.val
    simpa [f, i.property] using hh.symm
  have hsize : (F.card : ℝ) ≤ exp ((2 * (D : ℝ) + 1) * y) := by
    have ht := (card_le_card_shatterer F).trans card_shatterer_le_sum_vcDim
    refine (Nat.cast_le.mpr ht).trans ?_
    rw [Nat.cast_sum]
    refine le_trans (sum_le_card_nsmul _ _ (exp ((D : ℝ) * y)) ?_) ?_
    · intro k hk
      have hk' := (mem_Iic.mp hk).trans hvc
      refine (Nat.cast_le.mpr (Nat.choose_le_pow _ _)).trans ?_
      rw [Nat.cast_pow, Fintype.card_coe]
      refine (pow_le_pow_left₀ (by positivity) hs k).trans ?_
      rw [← exp_nat_mul, exp_le_exp]
      exact mul_le_mul_of_nonneg_right (by exact_mod_cast hk') (by linarith)
    rw [nsmul_eq_mul, Nat.card_Iic, Nat.cast_add, Nat.cast_one]
    have hh : (F.vcDim : ℝ) + 1 ≤ exp ((D + 1 : ℝ) * y) := by
      refine le_trans ?_ (add_one_le_exp _)
      have hh' : (F.vcDim : ℝ) ≤ D := by exact_mod_cast hvc
      nlinarith [Nat.cast_nonneg (α := ℝ) D]
    refine (mul_le_mul_of_nonneg_right hh (exp_pos _).le).trans ?_
    rw [← exp_add]
    exact le_of_eq (by ring_nf)
  let lift (B : Finset ↥s) := B.image Subtype.val
  refine le_trans (Nat.cast_le.mpr (le_trans (card_le_card ?_) (card_image_le
    (s := F) (f := lift)))) hsize
  intro B hB
  obtain ⟨t, ht, rfl⟩ := mem_image.mp hB
  refine mem_image.mpr ⟨f t, mem_image_of_mem f ht, ?_⟩
  ext z
  rw [pattern, mem_filter]
  simp [lift, f, passes, vectors, and_comm]

local notation "V" => EuclideanSpace ℝ (Fin d)

theorem score_vc (s : X → V) (a : ι → V) :
    VCSubgraph (fun t x ↦ ⟪s x, a t⟫) d := by
  intro α _ x u h
  have hl : LinearIndependent ℝ (fun i ↦ s (x i)) := by
    apply Fintype.linearIndependent_iff.mpr
    intro c hc i
    obtain ⟨t, ht⟩ := h (univ.filter fun j ↦ 0 < c j)
    obtain ⟨w, hw⟩ := h (univ.filter fun j ↦ c j < 0)
    simp only [mem_filter, mem_univ, true_and] at ht hw
    let f (j : α) := c j * (⟪s (x j), a t⟫ - ⟪s (x j), a w⟫)
    have hp (j) (hj : c j ≠ 0) : 0 < f j := by
      rcases lt_or_gt_of_ne hj with hj|hj
      · exact mul_pos_of_neg_of_neg hj (sub_neg.mpr
          ((le_of_not_gt (mt (ht j).mpr (not_lt.mpr hj.le))).trans_lt ((hw j).mp hj)))
      exact mul_pos hj (sub_pos.mpr
        ((le_of_not_gt (mt (hw j).mpr (not_lt.mpr hj.le))).trans_lt ((ht j).mp hj)))
    by_contra hne
    have hh := sum_pos' (s := univ) (f := f) (fun j _ ↦ by
      by_cases hj : c j = 0
      · simp [f, hj]
      exact (hp j hj).le) ⟨i, mem_univ _, hp i hne⟩
    have hz := congrArg (fun v : V ↦ ⟪v, a t - a w⟫) hc
    simp only [sum_inner, real_inner_smul_left, inner_sub_right, inner_zero_left] at hz
    apply (ne_of_gt hh)
    simpa only [f, mul_sub, sum_sub_distrib, sub_zero] using hz
  simpa using hl.fintype_card_le_finrank

theorem increment_vc (p : X → ℝ) (q : ι → X → ℝ) {D : ℕ}
    (h : VCSubgraph (fun t x ↦ sqrt (q t x)) D) :
    VCSubgraph (fun t ↦ increment p (q t)) D := by
  intro α _ x u hl
  have hp (i : α) : 0 < p (x i) := by
    by_contra hnot
    obtain ⟨t, ht⟩ := hl univ
    obtain ⟨w, hw⟩ := hl ∅
    have h1 := (ht i).mp (mem_univ _)
    have h2 := mt (hw i).mpr (notMem_empty i)
    simp only [increment, LocalRootExtended.densityRatio, ite_eq_right hnot] at h1 h2
    exact h2 h1
  apply h x (fun i ↦ (u i / 2 + 1) * sqrt (p (x i)))
  intro S
  obtain ⟨t, ht⟩ := hl S
  refine ⟨t, fun i ↦ ?_⟩
  simp only [ht i, increment, LocalRootExtended.densityRatio, ite_eq_left (hp i),
    Real.sqrt_div' _ (hp i).le, ← lt_div_iff₀ (Real.sqrt_pos.mpr (hp i))]
  constructor <;> intro h' <;> linarith


noncomputable def vcCost (d : ℕ) : ℝ :=
  let c : ℝ := 2 * (d : ℝ) + 1
  2 * c * (16 * c + 16)

variable [MeasurableSpace X] {ν μ : Measure X}

theorem residual_covers (p : X → ℝ) (q : ι → X → ℝ) (s : X → V) (a : ι → V)
    {D : ℕ} (h : VCSubgraph (fun t x ↦ sqrt (q t x)) D)
    {G : X → ℝ} (hdom : ∀ᵐ x ∂ν, 0 ≤ G x ∧ ∀ t,
      |increment p (q t) x| ≤ G x ∧ |⟪s x, a t⟫| ≤ G x)
    [IsProbabilityMeasure ν] {r : ℝ} (hr : 0 < r) (n : ℕ) :
    ∀ᵐ x ∂(iidLaw ν n), PolynomialCover
      (vectors (fun t ↦ scoreResidual p (q t) s (a t)) x)
      (radius G x + sqrt n * r) (2 * (vcCost D + vcCost d)) := by
  have hall := ae_all_iff.mpr fun i : Fin n ↦
    (measurePreserving_eval (fun _ : Fin n ↦ ν) i).quasiMeasurePreserving.ae hdom
  filter_upwards [hall] with x hx
  have hh : radius G x ≤ radius G x + sqrt n * r := le_add_of_nonneg_right (by positivity)
  have hG (i) : 0 ≤ G (x i) := (hx i).1
  have h1 := (VCSubgraph.growth (increment_vc p q h) x).cover
    (by linarith [Nat.cast_nonneg (α := ℝ) D])
    hG (fun t i ↦ ((hx i).2 t).1) hh
  have h2 := (VCSubgraph.growth (g := fun t x ↦ ⟪s x, a t⟫) (score_vc s a) x).cover
    (by linarith [Nat.cast_nonneg (α := ℝ) d])
    hG (fun t i ↦ ((hx i).2 t).2) hh
  have heq : vectors (fun t ↦ scoreResidual p (q t) s (a t)) x =
      (fun t ↦ vectors (fun u ↦ increment p (q u)) x t -
        vectors (fun u y ↦ ⟪s y, a u⟫) x t) := by
    ext t i
    rfl
  rw [heq]
  have hcov := h1.sub h2 ((Real.sqrt_nonneg _).trans hh) (by positivity) (by positivity)
  exact hcov

variable {p : X → ℝ} {Q : Set (X → ℝ)}
    {T : Submodule ℝ (Lp ℝ 2 μ)} [T.HasOrthogonalProjection]
    {s : X → EuclideanSpace ℝ (Fin d)} {a : (X → ℝ) → EuclideanSpace ℝ (Fin d)}

theorem FlatModel.cover_envelope (H : FlatModel μ ν p Q s a T) :
    ∃ C ρ : ℝ, 0 ≤ C ∧ 0 < ρ ∧ ∀ r : ℝ, 0 < r → r ≤ ρ →
      ∃ G : X → ℝ, Integrable (fun x ↦ G x ^ 2) ν ∧ (∫ x, G x ^ 2 ∂ν) ≤ (C * r) ^ 2 ∧
        ∀ᵐ x ∂ν, 0 ≤ G x ∧ ∀ q ∈ Q, hellingerSq μ p q ≤ r ^ 2 →
          |increment p q x| ≤ G x ∧ |⟪s x, a q⟫| ≤ G x := by
  obtain ⟨ρ, hρ, hf⟩ := H.flat 1 one_pos
  let M := ∫ x, ‖s x‖ ^ 2 ∂ν
  have hm : 0 ≤ M := integral_nonneg fun _ ↦ sq_nonneg _
  refine ⟨sqrt (2 + 8 * M), ρ, sqrt_nonneg _, hρ, fun r hr hrρ ↦ ?_⟩
  obtain ⟨B, hi, he, hall⟩ := hf r hr hrρ
  obtain ⟨hp, hpi, hpn, _⟩ := H.truth
  let F := fun x ↦ B x / sqrt (p x)
  have hF : Integrable (fun x ↦ F x ^ 2) ν ∧ (∫ x, F x ^ 2 ∂ν) ≤ r ^ 2 := by
    rw [H.law]
    obtain ⟨hi', he'⟩ := observed_envelope hp hpn hi
    exact ⟨hi', he'.trans (by simpa using he)⟩
  let G := fun x ↦ sqrt (2 * F x ^ 2 + (8 * r ^ 2) * ‖s x‖ ^ 2)
  have eq (x) : G x ^ 2 = 2 * F x ^ 2 + (8 * r ^ 2) * ‖s x‖ ^ 2 :=
    sq_sqrt (by positivity)
  have hi' := (memLp_two_iff_integrable_sq_norm H.moment.aestronglyMeasurable).mp H.moment
  refine ⟨G, ?_, ?_, ?_⟩
  · simp_rw [eq]
    exact (hF.1.const_mul 2).add (hi'.const_mul _)
  · simp_rw [eq]
    rw [integral_add (hF.1.const_mul 2) (hi'.const_mul _), integral_const_mul,
      integral_const_mul, mul_pow, sq_sqrt (by positivity)]
    unfold M
    linarith [hF.2]
  rw [H.law]
  apply (ae_withDensity_iff hp.ennreal_ofReal).mpr
  filter_upwards [hall] with x hx
  intro hx'
  have hg : 0 ≤ G x := sqrt_nonneg _
  refine ⟨hg, fun q hq hdist ↦ ?_⟩
  obtain ⟨_, hqi, hqn, _⟩ := H.trials q hq
  have hnorm : ‖a q‖ ≤ 2 * r := by
    have ht := tangent_split T hpi hpn hqi hqn
    rw [H.isometry q hq] at ht
    apply le_of_sq_le_sq _ (by positivity)
    nlinarith [sq_nonneg ‖chord μ p q - T.starProjection (chord μ p q)‖]
  have hu := (abs_real_inner_le_norm (s x) (a q)).trans
    (mul_le_mul_of_nonneg_left hnorm (norm_nonneg _))
  have hf' : |increment p q x - ⟪s x, a q⟫| ≤ F x := by
    rw [observed_residual p q s a (ENNReal.ofReal_ne_zero_iff.mp hx') (hqn x),
      abs_div, abs_of_nonneg (sqrt_nonneg _)]
    exact div_le_div_of_nonneg_right (hx q hq hdist) (sqrt_nonneg _)
  have hu' := pow_le_pow_left₀ (abs_nonneg _) hu 2
  have hv' := pow_le_pow_left₀ (abs_nonneg _) hf' 2
  rw [sq_abs] at hu' hv'
  constructor <;> apply le_of_sq_le_sq _ hg <;> rw [sq_abs, eq]
  · nlinarith only [hu', hv', sq_nonneg (increment p q x - 2 * ⟪s x, a q⟫)]
  · nlinarith only [hu', sq_nonneg (F x), sq_nonneg ⟪s x, a q⟫]

/-- VC on one fixed ball of actual density versions. -/
def LocalVC (μ : Measure X) (p : X → ℝ) (Q : Set (X → ℝ)) : Prop :=
  ∃ ρ : ℝ, 0 < ρ ∧ ∃ D : ℕ,
    VCSubgraph (fun q : {q ∈ Q | hellingerSq μ p q ≤ ρ ^ 2} ↦ fun x ↦ sqrt (q.val x)) D

/-- Separate measurability condition for the paired process. -/
def LocalPairedSup (μ ν : Measure X) (p : X → ℝ) (Q : Set (X → ℝ))
    (s : X → V) (a : (X → ℝ) → V) : Prop :=
  ∃ ρ : ℝ, 0 < ρ ∧ ∀ r : ℝ, 0 < r → r ≤ ρ → ∀ n : ℕ, 0 < n →
    PairedSup ν (localClass μ p Q s a r) n

theorem FlatModel.entropy_of_vc [IsProbabilityMeasure ν] (H : FlatModel μ ν p Q s a T)
    (h : LocalVC μ p Q) (hm : LocalPairedSup μ ν p Q s a) :
    LocalEntropy μ ν p Q s a := by
  obtain ⟨ρ, hρ, D, hv⟩ := h
  obtain ⟨δ, hδ, hs⟩ := hm
  obtain ⟨C, b, hC, hb, he⟩ := H.cover_envelope
  refine ⟨2 * (vcCost D + vcCost d), C, min ρ (min δ b),
    by unfold vcCost; dsimp; positivity, hC, lt_min hρ (lt_min hδ hb), ?_⟩
  intro r hr hr'
  obtain ⟨hrρ, hrest⟩ := le_min_iff.mp hr'
  obtain ⟨hrδ, hrb⟩ := le_min_iff.mp hrest
  obtain ⟨G, hi, hk, hall⟩ := he r hr hrb
  refine ⟨G, hi, hk, fun n hn ↦ ⟨hs r hr hrδ n hn, ?_⟩⟩
  let I := {q ∈ Q | hellingerSq μ p q ≤ r ^ 2}
  have hvc : VCSubgraph (fun t : ↥I ↦ fun x ↦ sqrt (t.val x)) D := by
    intro α _ x u hh
    apply hv x u
    intro S
    obtain ⟨t, ht⟩ := hh S
    exact ⟨⟨t.val, t.property.1, t.property.2.trans (pow_le_pow_left₀ hr.le hrρ 2)⟩, ht⟩
  exact residual_covers p (fun t : ↥I ↦ t.val) s (fun t ↦ a t.val) hvc
    (G := G) (hall.mono fun _ hx ↦ ⟨hx.1, fun t ↦ hx.2 _ t.property.1 t.property.2⟩) hr n

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem FlatModel.empirical_of_vc (H : FlatModel μ ν p Q s a T)
    (S : IIDSample P ν) (J : V →ₗᵢ[ℝ] Lp ℝ 2 μ)
    (hj : ∀ u, J u ∈ T) (hc : ∀ u : V, (∫ x, ⟪s x, u⟫ ∂ν) = 0)
    (ha : ∀ q ∈ Q, J (a q) = T.starProjection (chord μ p q))
    (h : LocalVC μ p Q) (hpair : LocalPairedSup μ ν p Q s a) :
    EmpiricalSmall S μ p Q (fun n ω ↦ J (normalizedScore S s n ω)) := by
  have : IsProbabilityMeasure ν := (S.law 0).isProbabilityMeasure_iff.mp inferInstance
  exact H.empirical_of_entropy S J hj hc ha (H.entropy_of_vc h hpair)

/-- Intrinsic Gaussian limit with VC subgraphs on a fixed Hellinger neighborhood. -/
theorem FlatModel.gaussian_of_vc [MeasurableSpace (Lp ℝ 2 μ)] [BorelSpace (Lp ℝ 2 μ)]
    [SecondCountableTopology (Lp ℝ 2 μ)] (H : FlatModel μ ν p Q s a T)
    (S : IIDSample P ν) (hp : p ∈ Q) (J : V →ₗᵢ[ℝ] Lp ℝ 2 μ)
    (hc : ∀ u : V, (∫ x, ⟪s x, u⟫ ∂ν) = 0)
    (hreach : ∀ u : V, ∀ δ : ℝ, 0 < δ → ∀ᶠ n : ℕ in atTop,
      ∃ q ∈ Q, ‖scaled μ p n q - J u‖ < δ)
    (hj : ∀ u, J u ∈ T) (ha : ∀ q ∈ Q, J (a q) = T.starProjection (chord μ p q))
    (h : LocalVC μ p Q) (hpair : LocalPairedSup μ ν p Q s a)
    {fit : ℕ → Ω → X → ℝ}
    (hcons : ∀ ρ η : ℝ, 0 < ρ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ρ ^ 2 < hellingerSq μ p (fit n ω)} < η)
    (hf : ∀ δ η : ℝ, 0 < δ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ¬ Compares S p Q n ω (fit n ω) δ} < η)
    (hm : ∀ n, AEMeasurable (fun ω ↦ scaled μ p n (fit n ω)) P) :
    TendstoInDistribution (fun n ω ↦ scaled μ p n (fit n ω)) atTop J (fun _ ↦ P)
      (multivariateGaussian (0 : V) 1) := by
  exact H.gaussian_of_empirical S hp J hc hreach
    (H.empirical_of_vc S J hj hc ha h hpair) hcons hf hm

end Asymptotics.Intrinsic
end
