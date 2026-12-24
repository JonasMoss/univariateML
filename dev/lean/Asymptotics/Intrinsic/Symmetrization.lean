module

public import Asymptotics.Intrinsic.Signs
public import Asymptotics.Intrinsic.Empirical

set_option linter.style.header false

/-!
# Symmetrization by swapping independent pairs

## Deviations

We require the paired absolute supremum to have an integrable version.
The maximizing index need not be measurable. The nets may depend on the data.
-/

@[expose] public section
open MeasureTheory ProbabilityTheory Finset
open scoped BigOperators
namespace Asymptotics.Intrinsic
variable {X Ω ι : Type*} [MeasurableSpace X] [MeasurableSpace Ω]
    {ν : Measure X} {P : Measure Ω} [IsProbabilityMeasure P]
    {n : ℕ}

local notation "Y" => Fin n → X
noncomputable abbrev iidLaw (ν : Measure X) (n : ℕ) := Measure.pi (fun _ : Fin n ↦ ν)

def flipPairs (σ : Fin n → Bool) (z : (Y) × (Y)) : (Y) × (Y) :=
  (fun i ↦ if σ i then z.1 i else z.2 i, fun i ↦ if σ i then z.2 i else z.1 i)

variable [IsProbabilityMeasure ν]

theorem flip_law (σ : Fin n → Bool) :
    MeasurePreserving (flipPairs (X := X) σ)
      ((iidLaw ν n).prod (iidLaw ν n)) ((iidLaw ν n).prod (iidLaw ν n)) := by
  let f (i : Fin n) : X × X → X × X := if σ i then id else Prod.swap
  have hf (i : Fin n) : MeasurePreserving (f i) (ν.prod ν) (ν.prod ν) := by
    unfold f
    split
    · exact MeasurePreserving.id _
    · exact Measure.measurePreserving_swap
  have he := measurePreserving_arrowProdEquivProdArrow X X (Fin n) (fun _ ↦ ν) (fun _ ↦ ν)
  have hh := he.comp ((measurePreserving_pi _ _ hf).comp (he.symm _))
  convert hh using 1
  ext z i
  · change _ = (f i (z.1 i, z.2 i)).1
    cases h : σ i <;> simp [flipPairs, f, h]
  · change _ = (f i (z.1 i, z.2 i)).2
    cases h : σ i <;> simp [flipPairs, f, h]

def PairedSup (ν : Measure X) (g : ι → X → ℝ) (n : ℕ) : Prop :=
  ∃ M : (Fin n → X) × (Fin n → X) → ℝ, Integrable M ((iidLaw ν n).prod (iidLaw ν n)) ∧
    ∀ᵐ z ∂((iidLaw ν n).prod (iidLaw ν n)), IsLUB (insert 0 (Set.range fun t ↦
      |∑ i, (g t (z.1 i) - g t (z.2 i))|)) (M z)

def SignedBound (g : ι → X → ℝ) (x : Y) (b : ℝ) : Prop :=
  ∃ B : (Fin n → Bool) → ℝ, (∀ σ, 0 ≤ B σ) ∧ (𝔼 σ, B σ) ≤ b ∧
    ∀ σ t, |signed σ (fun i ↦ g t (x i))| ≤ B σ

omit [MeasurableSpace X] in
theorem flip_bound {g : ι → X → ℝ} {z : (Y) × (Y)} {b d : ℝ}
    (hb : SignedBound g z.1 b) (hd : SignedBound g z.2 d)
    (M : (Y) × (Y) → ℝ)
    (hm : ∀ σ, IsLUB (insert 0 (Set.range fun t ↦
      |∑ i, (g t ((flipPairs σ z).1 i) - g t ((flipPairs σ z).2 i))|)) (M (flipPairs σ z))) :
    (𝔼 σ, M (flipPairs σ z)) ≤ b + d := by
  obtain ⟨B, hp, he, hB⟩ := hb
  obtain ⟨D, hq, hf, hD⟩ := hd
  refine le_trans ?_ (add_le_add he hf)
  rw [← expect_add_distrib]
  apply expect_le_expect
  intro σ _
  apply (hm σ).2
  rintro u (rfl | ⟨t, rfl⟩)
  · exact add_nonneg (hp σ) (hq σ)
  refine le_trans ?_ ((abs_sub _ _).trans (add_le_add (hB σ t) (hD σ t)))
  apply le_of_eq
  apply congrArg abs
  rw [signed, signed, ← sum_sub_distrib]
  apply sum_congr rfl
  intro i _
  cases h : σ i <;> simp [flipPairs, h]; ring

theorem paired_mean {g : ι → X → ℝ} {b : (Y) → ℝ} (hi : Integrable b (iidLaw ν n))
    (hb : ∀ᵐ x ∂(iidLaw ν n), SignedBound g x (b x))
    {M : (Y) × (Y) → ℝ} (hm : Integrable M ((iidLaw ν n).prod (iidLaw ν n)))
    (hl : ∀ᵐ z ∂((iidLaw ν n).prod (iidLaw ν n)), IsLUB (insert 0 (Set.range fun t ↦
      |∑ i, (g t (z.1 i) - g t (z.2 i))|)) (M z)) :
    (∫ z, M z ∂((iidLaw ν n).prod (iidLaw ν n))) ≤ 2 * ∫ x, b x ∂(iidLaw ν n) := by
  let μ := iidLaw ν n
  let f (σ : Fin n → Bool) := M ∘ flipPairs σ
  have hi' (σ) : Integrable (f σ) (μ.prod μ) :=
    (flip_law σ).integrable_comp_of_integrable hm
  have he (σ) : (∫ z, f σ z ∂(μ.prod μ)) = ∫ z, M z ∂(μ.prod μ) :=
    (flip_law σ).hasLaw.integral_comp hm.aestronglyMeasurable
  have heq : (∫ z, (𝔼 σ, f σ z) ∂(μ.prod μ)) = ∫ z, M z ∂(μ.prod μ) := by
    simp_rw [Fintype.expect_eq_sum_div_card]
    rw [integral_div, integral_finsetSum _ (fun i _ ↦ hi' i)]
    simp_rw [he]
    exact Fintype.expect_eq_sum_div_card (ι := Fin n → Bool)
      (fun _ ↦ ∫ z, M z ∂(μ.prod μ)) |>.symm.trans (Fintype.expect_const _)
  have hf : Integrable (fun z ↦ 𝔼 σ, f σ z) (μ.prod μ) := by
    simp_rw [Fintype.expect_eq_sum_div_card]
    exact (integrable_finsetSum _ (fun i _ ↦ hi' i)).div_const _
  have h1 : MeasurePreserving Prod.fst (μ.prod μ) μ := measurePreserving_fst
  have h2 : MeasurePreserving Prod.snd (μ.prod μ) μ := measurePreserving_snd
  rw [← heq, two_mul]
  refine le_trans ?_ (add_le_add (h1.hasLaw.integral_comp hi.aestronglyMeasurable).le
    (h2.hasLaw.integral_comp hi.aestronglyMeasurable).le)
  rw [← integral_add (h1.integrable_comp_of_integrable hi) (h2.integrable_comp_of_integrable hi)]
  apply integral_mono_ae hf ((hi.comp_fst μ).add (hi.comp_snd μ))
  filter_upwards [h1.quasiMeasurePreserving.ae hb, h2.quasiMeasurePreserving.ae hb,
    ae_all_iff.mpr (fun σ : Fin n → Bool ↦
      (flip_law σ).quasiMeasurePreserving.ae hl)] with z hx hy hz
  exact flip_bound hx hy M hz

/-- Integrate over the independent copy after taking the paired supremum. -/
theorem symmetrize {g : ι → X → ℝ} (hg : ∀ t, Integrable (g t) ν)
    (hs : PairedSup ν g n) {b : (Y) → ℝ} (hi : Integrable b (iidLaw ν n))
    (hb : ∀ᵐ x ∂(iidLaw ν n), SignedBound g x (b x)) :
    ∃ B : (Y) → ℝ, Integrable B (iidLaw ν n) ∧
      (∫ x, B x ∂(iidLaw ν n)) ≤ 2 * (∫ x, b x ∂(iidLaw ν n)) ∧
      ∀ᵐ x ∂(iidLaw ν n), 0 ≤ B x ∧ ∀ t,
        |(∑ i, g t (x i)) - n * (∫ y, g t y ∂ν)| ≤ B x := by
  obtain ⟨M, hm, hl⟩ := hs
  refine ⟨_, hm.integral_prod_left, ?_, ?_⟩
  · rw [← integral_prod M hm]
    exact paired_mean hi hb hm hl
  filter_upwards [Measure.ae_ae_of_ae_prod hl, hm.prod_right_ae] with x hx hint
  constructor
  · exact integral_nonneg_of_ae (hx.mono fun y h ↦ h.1 (Set.mem_insert _ _))
  intro t
  have he (i : Fin n) := (measurePreserving_eval (fun _ : Fin n ↦ ν) i).hasLaw
  have hg' (i : Fin n) : Integrable (fun y : Y ↦ g t (y i)) (iidLaw ν n) :=
    (he i).integrable_comp (hg t)
  let F (y : Y) := ∑ i, (g t (x i) - g t (y i))
  have hu (i : Fin n) : Integrable (fun y : Y ↦ g t (x i) - g t (y i)) (iidLaw ν n) :=
    (integrable_const _).sub (hg' i)
  have hF : Integrable F (iidLaw ν n) := integrable_finsetSum _ fun i _ ↦ hu i
  have heq : (∫ y, F y ∂(iidLaw ν n)) = (∑ i, g t (x i)) - n * (∫ y, g t y ∂ν) := by
    unfold F
    rw [integral_finsetSum _ fun i _ ↦ hu i, ← show
      (∑ _ : Fin n, (∫ y, g t y ∂ν)) = n * (∫ y, g t y ∂ν) by simp, ← sum_sub_distrib]
    apply sum_congr rfl
    intro i _
    rw [integral_sub (integrable_const _) (hg' i), integral_const, probReal_univ, one_smul]
    exact congrArg (_ - ·) ((he i).integral_comp (hg t).aestronglyMeasurable)
  rw [← heq]
  refine (abs_integral_le_integral_abs).trans (integral_mono_ae hF.abs hint ?_)
  filter_upwards [hx] with y hy
  exact hy.1 (Set.mem_insert_of_mem _ ⟨t, rfl⟩)

omit [IsProbabilityMeasure P] [IsProbabilityMeasure ν] in
theorem sample_law (S : IIDSample P ν) (n : ℕ) :
    HasLaw (fun ω (i : Fin n) ↦ S.obs i ω) (iidLaw ν n) P := by
  have h := S.independent.precomp (Fin.val_injective (n := n))
  have hm (i : Fin n) := (S.law i).aemeasurable
  refine ⟨aemeasurable_pi_iff.mpr hm, ?_⟩
  exact (h.map_fun_eq_pi_map hm).trans (congrArg Measure.pi
    (funext fun i ↦ (S.law i).map_eq))

omit [IsProbabilityMeasure P] in
theorem iid_symmetrize (S : IIDSample P ν) {g : ι → X → ℝ} (hg : ∀ t, Integrable (g t) ν)
    (hs : PairedSup ν g n) {b : (Y) → ℝ} (hi : Integrable b (iidLaw ν n))
    (hb : ∀ᵐ x ∂(iidLaw ν n), SignedBound g x (b x)) :
    ∃ B : Ω → ℝ, Integrable B P ∧ (∀ᵐ ω ∂P, 0 ≤ B ω) ∧
      (∫ ω, B ω ∂P) ≤ 2 * (∫ x, b x ∂(iidLaw ν n)) ∧
      ∀ᵐ ω ∂P, ∀ t, |(∑ i ∈ range n, g t (S.obs i ω)) - n * (∫ y, g t y ∂ν)| ≤ B ω := by
  obtain ⟨B, hB, he, hall⟩ := symmetrize hg hs hi hb
  have hl := sample_law S n
  have ht := hall
  rw [← hl.map_eq] at ht
  have hw := ae_of_ae_map hl.aemeasurable ht
  refine ⟨_, hl.integrable_comp hB, hw.mono fun _ h ↦ h.1,
    (hl.integral_comp hB.aestronglyMeasurable).le.trans he, ?_⟩
  filter_upwards [hw] with ω h
  intro t
  rw [← Fin.sum_univ_eq_sum_range (fun i ↦ g t (S.obs i ω))]
  exact h.2 t

end Asymptotics.Intrinsic
end
