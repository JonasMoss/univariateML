module

public import Asymptotics.Confine.Basic

set_option linter.style.header false
set_option linter.unusedSectionVars false

/-!
# Almost-sure uniform exclusion

Keep the strong law through the finite subcover and the comparison with
extended log likelihoods.

## Deviations
The guarantee is eventual on one full-measure set for each region.
-/

@[expose] public section

open Filter Topology MeasureTheory ProbabilityTheory Set
open scoped ENNReal

namespace Asymptotics

variable {Ω X Θ : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}

def StrongExcludes (P : Measure Ω) (C : ℕ → Ω → Θ → ℝ)
    (S : Set Θ) (δ : ℝ) : Prop :=
  ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∀ θ ∈ S, δ < C n w θ

namespace StrongExcludes

theorem mono {C : ℕ → Ω → Θ → ℝ} {S T : Set Θ} {a b : ℝ}
    (h : StrongExcludes P C S a) (hst : T ⊆ S) (hab : b ≤ a) : StrongExcludes P C T b := by
  filter_upwards [h] with w hw
  filter_upwards [hw] with n hn θ hθ
  exact hab.trans_lt (hn θ (hst hθ))

theorem union {C : ℕ → Ω → Θ → ℝ} {S T : Set Θ} {a b : ℝ}
    (h : StrongExcludes P C S a) (k : StrongExcludes P C T b) :
    StrongExcludes P C (S ∪ T) (min a b) := by
  filter_upwards [h,k] with w hw kw
  filter_upwards [hw,kw] with n hn kn θ hθ
  rcases hθ with hθ|hθ
  · exact (min_le_left _ _).trans_lt (hn θ hθ)
  exact (min_le_right _ _).trans_lt (kn θ hθ)

theorem observations (sample : IIDSample P ν) {f : X → Prop} (h : ∀ᵐ x ∂ν, f x) :
    ∀ᵐ w ∂P, ∀ i, f (sample.obs i w) := by
  apply ae_all_iff.mpr
  intro i
  rw [← (sample.law i).map_eq] at h
  exact ae_of_ae_map (sample.law i).aemeasurable h

theorem excludes_finite {ι : Type*} (F : Finset ι) {C : ℕ → Ω → Θ → ℝ}
    (S : ι → Set Θ) (h : ∀ i ∈ F, ∃ δ > 0, StrongExcludes P C (S i) δ) :
    ∃ δ > 0, StrongExcludes P C (⋃ i ∈ F, S i) δ := by
  classical
  induction F using Finset.induction_on with
  | empty =>
    exact ⟨1,one_pos,ae_of_all _ fun _ ↦ Eventually.of_forall fun _ ↦ by simp⟩
  | @insert i F hi ih =>
    obtain ⟨a,ha,hA⟩ := h i (Finset.mem_insert_self _ _)
    obtain ⟨b,hb,hB⟩ := ih (fun j hj ↦ h j (Finset.mem_insert_of_mem hj))
    refine ⟨min a b, lt_min ha hb, ?_⟩
    simpa only [Finset.set_biUnion_insert] using hA.union hB

theorem excludes_of_envelope (sample : IIDSample P ν) {L : X → Θ → ℝ}
    {truth : Θ} {S : Set Θ} {g : X → ℝ}
    (ht : Measurable (fun x ↦ L x truth)) (hti : Integrable (fun x ↦ L x truth) ν)
    (hg : Measurable g) (hgi : Integrable g ν)
    (hb : ∀ᵐ x ∂ν, ∀ θ ∈ S, L x θ ≤ g x)
    (hgap : (∫ x, g x ∂ν) < ∫ x, L x truth ∂ν) :
    ∃ δ > 0, StrongExcludes P (meanGap sample L truth) S δ := by
  obtain ⟨δ,hδ,hδgap⟩ := exists_between (sub_pos.mpr hgap)
  refine ⟨δ,hδ,?_⟩
  filter_upwards [sample.empiricalMean_tendsto_ae hg hgi,
    sample.empiricalMean_tendsto_ae ht hti,observations sample hb] with w hw ht' he
  filter_upwards [(hw.add_const δ).eventually_lt ht' (by linarith)] with n hn θ hθ
  have hm : empiricalMean sample (fun x ↦ L x θ) n w ≤ empiricalMean sample g n w :=
    mul_le_mul_of_nonneg_left (Finset.sum_le_sum fun i _ ↦ he i θ hθ) (by positivity)
  change empiricalMean sample g n w + δ < _ at hn
  unfold meanGap
  linarith

theorem extended_of_dom (sample : IIDSample P ν)
    {t : X → ℝ} {R : X → Θ → ℝ} {L : X → Θ → EReal} {S : Set Θ}
    {d : ℝ}
    (h : StrongExcludes P (fun n ω θ ↦ empiricalMean sample t n ω -
      empiricalMean sample (fun x ↦ R x θ) n ω) S d)
    (hb : ∀ᵐ x ∂ν, ∀ θ ∈ S, L x θ ≤ (R x θ : EReal)) :
    StrongExcludes P (extendedMeanGap sample t L) S (min d (1/2)) := by
  filter_upwards [h,observations sample hb] with ω hw he
  filter_upwards [hw] with n hn θ hθ
  have hm := hn θ hθ
  let s := ∑ i ∈ Finset.range n, L (sample.obs i ω) θ
  have hsum : s ≤ ((∑ i ∈ Finset.range n, R (sample.obs i ω) θ) : ℝ) := by
    change s ≤ Real.toERealAddHom _
    rw [map_sum]
    exact Finset.sum_le_sum fun i _ ↦ he i θ hθ
  have hs : s ≠ ⊤ := ne_top_of_le_ne_top (EReal.coe_ne_top _) hsum
  unfold extendedMeanGap
  change min d (1/2) < if s = ⊥ then 1 else if s = ⊤ then 0 else _
  by_cases hbot : s = ⊥
  · rw [ite_eq_left hbot]
    exact (min_le_right _ _).trans_lt (by norm_num)
  · rw [ite_eq_right hbot,ite_eq_right hs]
    have hle := EReal.toReal_le_toReal hsum hbot (EReal.coe_ne_top _)
    simp only [EReal.toReal_coe] at hle
    have hmean : (n:ℝ)⁻¹ * s.toReal ≤ empiricalMean sample (fun x ↦ R x θ) n ω :=
      mul_le_mul_of_nonneg_left hle (by positivity)
    exact (min_le_left _ _).trans_lt (hm.trans_le (sub_le_sub_left hmean _))

theorem compact_excludes {Θ : Type*} [TopologicalSpace Θ]
    (sample : IIDSample P ν) {L : X → Θ → ℝ} {truth : Θ} {K A : Set Θ}
    (hA : IsCompact A) (hAK : A ⊆ K)
    (ht : Measurable (fun x ↦ L x truth)) (hti : Integrable (fun x ↦ L x truth) ν)
    (hsep : ∀ z ∈ A, ∃ (U : Set Θ) (g : X → ℝ), IsOpen U ∧ z ∈ U ∧
      Measurable g ∧ Integrable g ν ∧
      (∀ᵐ x ∂ν, ∀ θ ∈ K ∩ U, L x θ ≤ g x) ∧
      (∫ x, g x ∂ν) < ∫ x, L x truth ∂ν) :
    ∃ δ > 0, StrongExcludes P (meanGap sample L truth) A δ := by
  classical
  have h (z : A) := hsep z z.prop
  choose U g ho hz hm hi hb hg using h
  obtain ⟨F,hF⟩ := hA.elim_finite_subcover U ho
    (fun z hz' ↦ mem_iUnion.mpr ⟨⟨z,hz'⟩,hz _⟩)
  obtain ⟨δ,hδ,hE⟩ := excludes_finite (P := P) F (fun i ↦ K ∩ U i)
    (fun i _ ↦ excludes_of_envelope sample ht hti (hm i) (hi i) (hb i) (hg i))
  refine ⟨δ,hδ,hE.mono ?_ le_rfl⟩
  intro z hz'
  obtain ⟨i,hi⟩ := mem_iUnion.mp (hF hz')
  obtain ⟨hit,hiU⟩ := mem_iUnion.mp hi
  exact mem_iUnion.mpr ⟨i,mem_iUnion.mpr ⟨hit, hAK hz',hiU⟩⟩

theorem compact_excludes_of_usc {Θ : Type*} [TopologicalSpace Θ]
    [FirstCountableTopology Θ]
    (sample : IIDSample P ν) {L : X → Θ → ℝ} {truth : Θ} {K A : Set Θ}
    (hA : IsCompact A) (hAK : A ⊆ K) (htA : truth ∉ A)
    (ht : Measurable (fun x ↦ L x truth)) (hti : Integrable (fun x ↦ L x truth) ν)
    (hm : ∀ θ ∈ K, Measurable (fun x ↦ L x θ))
    (hi : ∀ θ ∈ K, Integrable (fun x ↦ L x θ) ν)
    (hc : ∀ x, UpperSemicontinuousOn (L x) K)
    (hSup : ∀ U : Set Θ, IsOpen U →
      Measurable (fun x ↦ ⨆ θ : (K ∩ U : Set Θ), (L x θ : EReal)))
    (hu : ∀ z ∈ K, ∃ (W : Set Θ) (upper : X → ℝ), IsOpen W ∧ z ∈ W ∧
      Integrable upper ν ∧ (∀ᵐ x ∂ν, ∀ θ ∈ K ∩ W, L x θ ≤ upper x))
    (hg : ∀ θ ∈ K, θ ≠ truth → (∫ x, L x θ ∂ν) < ∫ x, L x truth ∂ν) :
    ∃ δ > 0, StrongExcludes P (meanGap sample L truth) A δ := by
  apply compact_excludes sample hA hAK ht hti
  intro z hz
  have hzK := hAK hz
  obtain ⟨W,upper,hW,hzW,hui,hub⟩ := hu z hzK
  obtain ⟨U,g,hU,hzU,hmg,hig,hb,hgap⟩ :=
    exists_integrable_measurable_sup_envelope (z := z) (domain := K ∩ W)
      (embed := id) (L := L) (floor := fun x ↦ L x z) (upper := upper)
      (fun U hU ↦ by
        change Measurable (fun x ↦ ⨆ θ : (K ∩ W ∩ U : Set Θ), (L x θ : EReal))
        rw [inter_assoc]
        exact hSup (W ∩ U) (hW.inter hU))
      (hm z hzK) (hi z hzK) hui hub
      (ae_of_all _ fun x ε hε ↦ by
        have hnear := (hc x z hzK) (L x z + ε) (by linarith)
        obtain ⟨V,hV,hsub⟩ := mem_nhdsWithin_iff_exists_mem_nhds_inter.mp hnear
        exact ⟨V,hV,fun θ hθ ↦ (show L x θ < L x z + ε from
          hsub ⟨hθ.2,hθ.1.1⟩).le⟩)
      (hg z hzK (fun e ↦ htA (e ▸ hz)))
  refine ⟨U ∩ W,g,hU.inter hW,⟨hzU,hzW⟩,hmg,hig,?_,hgap⟩
  filter_upwards [hb] with x hx θ hθ
  exact hx θ ⟨⟨hθ.1,hθ.2.2⟩,hθ.2.1⟩

end StrongExcludes
end Asymptotics
