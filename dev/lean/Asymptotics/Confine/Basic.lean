module

public import Asymptotics.Wald.BlocksEnvelope

set_option linter.style.header false
set_option linter.unusedSectionVars false

public section

open Filter Topology MeasureTheory ProbabilityTheory Set
open scoped ENNReal

namespace Asymptotics

variable {Ω X Θ : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}

/-- Uniform exclusion on events of asymptotically full probability.
The margin is in units of the mean, not total, log likelihood. -/
@[expose] def Excludes (P : Measure Ω) (C : ℕ → Ω → Θ → ℝ)
    (S : Set Θ) (δ : ℝ) : Prop :=
  ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
    ∀ n ω, ω ∈ G n → ∀ θ ∈ S, δ < C n ω θ

/-- Outer probability is sufficient; no measurability of the supremum
over the escaping parameter set is needed. -/
theorem nullEvent_failure {G : ℕ → Set Ω}
    (hm : ∀ n, NullMeasurableSet (G n) P)
    (hev : ∀ᵐ w ∂P, ∀ᶠ n in atTop, w ∈ G n) :
    Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
  have hb := tendsto_measure_compl_of_ae_eventually (P := P)
    (G := fun n ↦ (toMeasurable P (G n)ᶜ)ᶜ)
    (fun n ↦ (measurableSet_toMeasurable _ _).compl) (by
      have hEq : ∀ᵐ w ∂P, ∀ n, (w ∈ toMeasurable P (G n)ᶜ) ↔ w ∈ (G n)ᶜ :=
        ae_all_iff.mpr fun n ↦ (hm n).compl.toMeasurable_ae_eq
      filter_upwards [hev,hEq] with w hw heq
      filter_upwards [hw] with n hn
      exact fun hbad ↦ (heq n).mp hbad hn)
  simpa only [compl_compl,measure_toMeasurable] using hb

theorem Excludes.mono {C : ℕ → Ω → Θ → ℝ} {S T : Set Θ} {a b : ℝ}
    (h : Excludes P C S a) (hst : T ⊆ S) (hab : b ≤ a) : Excludes P C T b := by
  obtain ⟨G,hG,h⟩ := h
  exact ⟨G,hG, fun n ω hw θ ht ↦ hab.trans_lt (h n ω hw θ (hst ht))⟩

theorem Excludes.union {C : ℕ → Ω → Θ → ℝ} {S T : Set Θ} {a b : ℝ}
    (h : Excludes P C S a) (h' : Excludes P C T b) :
    Excludes P C (S ∪ T) (min a b) := by
  obtain ⟨G,hG,h⟩ := h
  obtain ⟨H,hH,h'⟩ := h'
  refine ⟨fun n ↦ G n ∩ H n, ?_, ?_⟩
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa using hG.add hH) (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ by rw [compl_inter]; exact measure_union_le _ _
  · intro n ω hw θ ht
    rcases ht with ht | ht
    · exact (min_le_left _ _).trans_lt (h n ω hw.1 θ ht)
    · exact (min_le_right _ _).trans_lt (h' n ω hw.2 θ ht)

/-- A finite family of escape regions with positive uniform margins. -/
theorem excludes_finite {ι : Type*} (F : Finset ι) {C : ℕ → Ω → Θ → ℝ}
    (S : ι → Set Θ) (h : ∀ i ∈ F, ∃ δ > 0, Excludes P C (S i) δ) :
    ∃ δ > 0, Excludes P C (⋃ i ∈ F, S i) δ := by
  classical
  induction F using Finset.induction_on with
  | empty =>
    refine ⟨1, one_pos, fun _ ↦ Set.univ, ?_, ?_⟩
    · simp
    · simp
  | @insert i F hi ih =>
    obtain ⟨a,ha,hA⟩ := h i (Finset.mem_insert_self _ _)
    obtain ⟨b,hb,hB⟩ := ih (fun j hj ↦ h j (Finset.mem_insert_of_mem hj))
    refine ⟨min a b, lt_min ha hb, ?_⟩
    simpa only [Finset.set_biUnion_insert] using hA.union hB

@[expose] noncomputable def meanGap (sample : IIDSample P ν)
    (L : X → Θ → ℝ) (truth : Θ) (n : ℕ) (ω : Ω) (θ : Θ) : ℝ :=
  empiricalMean sample (fun x ↦ L x truth) n ω -
  empiricalMean sample (fun x ↦ L x θ) n ω

/-- One integrable envelope is sufficient, even if its bound holds only
almost everywhere (uniformly over the region). -/
theorem excludes_of_envelope (sample : IIDSample P ν) {L : X → Θ → ℝ}
    {truth : Θ} {S : Set Θ} {g : X → ℝ}
    (ht : Measurable (fun x ↦ L x truth)) (hti : Integrable (fun x ↦ L x truth) ν)
    (hg : Measurable g) (hgi : Integrable g ν)
    (hb : ∀ᵐ x ∂ν, ∀ θ ∈ S, L x θ ≤ g x)
    (hgap : (∫ x, g x ∂ν) < ∫ x, L x truth ∂ν) :
    ∃ δ > 0, Excludes P (meanGap sample L truth) S δ := by
  obtain ⟨δ,hδ,hδgap⟩ := exists_between (sub_pos.mpr hgap)
  let H (n : ℕ) : Set Ω := {ω | empiricalMean sample g n ω + δ <
    empiricalMean sample (fun x ↦ L x truth) n ω}
  have mm {f : X → ℝ} (hf : Measurable f) (n : ℕ) :
      AEMeasurable (empiricalMean sample f n) P := by
    unfold empiricalMean
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hf.comp_aemeasurable
      (sample.law i).aemeasurable).const_smul (n : ℝ)⁻¹
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure (fun n ↦ nullMeasurableSet_lt ((mm hg n).add_const _) (mm ht n))
    filter_upwards [sample.empiricalMean_tendsto_ae hg hgi,
      sample.empiricalMean_tendsto_ae ht hti] with ω hω hω'
    exact (hω.add_const δ).eventually_lt hω' (by linarith)
  let E : Set Ω := {ω | ∀ i, ∀ θ ∈ S, L (sample.obs i ω) θ ≤ g (sample.obs i ω)}
  have he : P Eᶜ = 0 := by
    apply mem_ae_iff.mp
    apply ae_all_iff.mpr
    intro i
    have h := hb
    rw [← (sample.law i).map_eq] at h
    exact ae_of_ae_map (sample.law i).aemeasurable h
  refine ⟨δ,hδ,fun n ↦ H n ∩ E, ?_, ?_⟩
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hH
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ by
      rw [compl_inter]
      exact (measure_union_le _ _).trans_eq (by rw [he,add_zero])
  · intro n ω hw θ hθ
    have hm : empiricalMean sample (fun x ↦ L x θ) n ω ≤ empiricalMean sample g n ω :=
      mul_le_mul_of_nonneg_left (Finset.sum_le_sum fun i _ ↦ hw.2 i θ hθ) (by positivity)
    have hh := hw.1
    change empiricalMean sample g n ω + δ < _ at hh
    unfold meanGap
    linarith

/-- LLN-friendly alternative to a pointwise envelope: the envelope
may bound a contrast directly, including a contrast obtained by truncating
extended-real log densities. The comparison can hold on data-dependent
events, not just for every possible sample. -/
theorem excludes_of_mean_bound (sample : IIDSample P ν) {C : ℕ → Ω → Θ → ℝ}
    {S : Set Θ} {t g : X → ℝ}
    (ht : Measurable t) (hti : Integrable t ν)
    (hg : Measurable g) (hgi : Integrable g ν)
    (hgap : (∫ x, g x ∂ν) < ∫ x, t x ∂ν)
    (H : ℕ → Set Ω) (hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0))
    (hb : ∀ n ω, ω ∈ H n → ∀ θ ∈ S,
      empiricalMean sample t n ω - empiricalMean sample g n ω ≤ C n ω θ) :
    ∃ δ > 0, Excludes P C S δ := by
  -- The actual envelope comparison is between two observable means.
  obtain ⟨d,hd,hdE⟩ := excludes_of_envelope (Θ := Bool) sample
    (L := fun x b ↦ if b then t x else g x) (truth := true) (S := {false})
    (g := g) (by simpa using ht) (by simpa using hti) hg hgi (by simp)
    (by simpa using hgap)
  obtain ⟨G,hG,hG'⟩ := hdE
  refine ⟨d,hd,fun n ↦ G n ∩ H n,?_,?_⟩
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa using hG.add hH) (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ by rw [compl_inter]; exact measure_union_le _ _
  · intro n ω hw θ hθ
    have h := hG' n ω hw.1 false (by simp)
    have h' : d < empiricalMean sample t n ω - empiricalMean sample g n ω := by
      simpa [meanGap] using h
    exact h'.trans_le (hb n ω hw.2 θ hθ)

/-- A real-valued contrast for extended log likelihoods. A support
violation is assigned a gap of one (only positive separation matters);
an infinite positive likelihood is not excluded by this contrast. -/
@[expose] noncomputable def extendedMeanGap (sample : IIDSample P ν)
    (t : X → ℝ) (L : X → Θ → EReal) (n : ℕ) (ω : Ω) (θ : Θ) : ℝ :=
  let sum := ∑ i ∈ Finset.range n, L (sample.obs i ω) θ
  if sum = ⊥ then 1 else if sum = ⊤ then 0 else
    empiricalMean sample t n ω - (n:ℝ)⁻¹ * sum.toReal

/-- Transfer exclusion for real upper truncations to actual extended log
densities. This also transfers block-based exclusion, without requiring
the original extended density to be integrable. -/
theorem Excludes.extended_of_dom (sample : IIDSample P ν)
    {t : X → ℝ} {R : X → Θ → ℝ} {L : X → Θ → EReal} {S : Set Θ}
    {d : ℝ}
    (h : Excludes P (fun n ω θ ↦ empiricalMean sample t n ω -
      empiricalMean sample (fun x ↦ R x θ) n ω) S d)
    (hb : ∀ᵐ x ∂ν, ∀ θ ∈ S, L x θ ≤ (R x θ : EReal)) :
    Excludes P (extendedMeanGap sample t L) S (min d (1/2)) := by
  obtain ⟨G,hG,hG'⟩ := h
  let E : Set Ω := {ω | ∀ i, ∀ θ ∈ S, L (sample.obs i ω) θ ≤ (R (sample.obs i ω) θ : EReal)}
  have hE : P Eᶜ = 0 := by
    apply mem_ae_iff.mp
    apply ae_all_iff.mpr
    intro i
    have h := hb
    rw [← (sample.law i).map_eq] at h
    exact ae_of_ae_map (sample.law i).aemeasurable h
  refine ⟨fun n ↦ G n ∩ E,?_,?_⟩
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ by
      rw [compl_inter]
      exact (measure_union_le _ _).trans_eq (by rw [hE,add_zero])
  · intro n ω hw θ hθ
    have hm := hG' n ω hw.1 θ hθ
    let s := ∑ i ∈ Finset.range n, L (sample.obs i ω) θ
    have hsum : s ≤ ((∑ i ∈ Finset.range n, R (sample.obs i ω) θ) : ℝ) := by
      change s ≤ Real.toERealAddHom _
      rw [map_sum]
      exact Finset.sum_le_sum fun i _ ↦ hw.2 i θ hθ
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

/-- Extended-real envelopes can be supplied through any measurable
integrable real upper truncation. The expected gap is checked on the
truncation. -/
theorem excludes_of_extended_envelope (sample : IIDSample P ν)
    {t : X → ℝ} {L : X → Θ → EReal} {S : Set Θ} {g : X → ℝ}
    (ht : Measurable t) (hti : Integrable t ν)
    (hg : Measurable g) (hgi : Integrable g ν)
    (hb : ∀ᵐ x ∂ν, ∀ θ ∈ S, L x θ ≤ (g x : EReal))
    (hgap : (∫ x, g x ∂ν) < ∫ x, t x ∂ν) :
    ∃ δ > 0, Excludes P (extendedMeanGap sample t L) S δ := by
  obtain ⟨d,hd,hE⟩ := excludes_of_mean_bound (Θ := Θ) sample
    (C := fun n ω _ ↦ empiricalMean sample t n ω - empiricalMean sample g n ω)
    (S := S) ht hti hg hgi hgap (fun _ ↦ Set.univ) (by simp) (by simp)
  exact ⟨min d (1/2),lt_min hd (by norm_num),hE.extended_of_dom sample (R := fun x _ ↦ g x) hb⟩

/-- Actual extended likelihood competitiveness implies competitiveness
for the real contrast used by the assembly theorem. The slack is
nonnegative and in units of the empirical mean. -/
theorem extendedMeanGap_le_of_competitive (sample : IIDSample P ν)
    {t : X → ℝ} {L : X → Θ → EReal} {n : ℕ} (hn : 0 < n)
    {ω : Ω} {θ : Θ} {slack : ℝ} (hs : 0 ≤ slack)
    (hfit : ((∑ i ∈ Finset.range n, t (sample.obs i ω)) : ℝ) ≤
      (∑ i ∈ Finset.range n, L (sample.obs i ω) θ) + ((n : ℝ) * slack : ℝ)) :
    extendedMeanGap sample t L n ω θ ≤ slack := by
  let s := ∑ i ∈ Finset.range n, L (sample.obs i ω) θ
  change (_ : EReal) ≤ s + (((n : ℝ) * slack : ℝ) : EReal) at hfit
  have hbot : s ≠ ⊥ := by
    intro h
    rw [h] at hfit
    simp at hfit
  unfold extendedMeanGap
  change (if s = ⊥ then 1 else if s = ⊤ then 0 else _) ≤ slack
  rw [ite_eq_right hbot]
  by_cases htop : s = ⊤
  · rwa [ite_eq_left htop]
  · rw [ite_eq_right htop]
    have he := EReal.coe_toReal htop hbot
    rw [← he,← EReal.coe_add] at hfit
    have hreal := EReal.coe_le_coe_iff.mp hfit
    have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
    unfold empiricalMean
    rw [smul_eq_mul,← mul_sub,← div_eq_inv_mul,div_le_iff₀ hn']
    linarith [mul_comm slack (n:ℝ)]

/-- Confinement excludes *every* competitive parameter on the same good
event; no estimator selection or measurability assumption is needed. -/
theorem Excludes.confines {C : ℕ → Ω → Θ → ℝ} {domain K : Set Θ} {δ : ℝ}
    (h : Excludes P C (domain \ K) δ) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → ∀ θ ∈ domain, C n ω θ ≤ δ → θ ∈ K := by
  obtain ⟨G,hG,h⟩ := h
  refine ⟨G,hG,?_⟩
  intro n ω hw θ hd hc
  by_contra hk
  exact (not_lt_of_ge hc) (h n ω hw θ ⟨hd,hk⟩)

/-- A finite cover can mix different real truncations of an extended
likelihood. The same capped contrast and a common positive margin
apply to every escaping parameter. -/
theorem confines_of_extended_envelopes {ι : Type*} (sample : IIDSample P ν)
    {t : X → ℝ} {L : X → Θ → EReal} {domain K : Set Θ}
    (F : Finset ι) (S : ι → Set Θ) (hcover : domain \ K ⊆ ⋃ i ∈ F, S i)
    (ht : Measurable t) (hti : Integrable t ν)
    (h : ∀ i ∈ F, ∃ g : X → ℝ, Measurable g ∧ Integrable g ν ∧
      (∀ᵐ x ∂ν, ∀ θ ∈ S i, L x θ ≤ (g x : EReal)) ∧
      (∫ x, g x ∂ν) < ∫ x, t x ∂ν) :
    ∃ δ > 0, Excludes P (extendedMeanGap sample t L) (domain \ K) δ := by
  obtain ⟨δ,hδ,hE⟩ := excludes_finite (P := P) F S (fun i hi ↦ by
    obtain ⟨g,hm,hgi,hb,hgap⟩ := h i hi
    exact excludes_of_extended_envelope sample ht hti hm hgi hb hgap)
  exact ⟨δ,hδ,hE.mono hcover le_rfl⟩

/-- Compact separation from local integrable envelopes; only the points
of the compact set under consideration need separating neighborhoods. -/
theorem compact_excludes {Θ : Type*} [TopologicalSpace Θ]
    (sample : IIDSample P ν) {L : X → Θ → ℝ} {truth : Θ} {K A : Set Θ}
    (hA : IsCompact A) (hAK : A ⊆ K)
    (ht : Measurable (fun x ↦ L x truth)) (hti : Integrable (fun x ↦ L x truth) ν)
    (hsep : ∀ z ∈ A, ∃ (U : Set Θ) (g : X → ℝ), IsOpen U ∧ z ∈ U ∧
      Measurable g ∧ Integrable g ν ∧
      (∀ᵐ x ∂ν, ∀ θ ∈ K ∩ U, L x θ ≤ g x) ∧
      (∫ x, g x ∂ν) < ∫ x, L x truth ∂ν) :
    ∃ δ > 0, Excludes P (meanGap sample L truth) A δ := by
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

/-- The dominated-convergence envelope construction needs measurable
neighborhood suprema, not continuity itself. This is useful for
upper-semicontinuous sections when such measurability is established. -/
theorem exists_integrable_measurable_sup_envelope
    {X Θ K : Type*} [MeasurableSpace X] [TopologicalSpace Θ]
    [TopologicalSpace K] [FirstCountableTopology K]
    {ν : Measure X} {z : K} {domain : Set Θ} {embed : Θ → K} {L : X → Θ → ℝ}
    {floor upper : X → ℝ} {target : ℝ}
    (hm : ∀ U : Set K, IsOpen U →
      Measurable (fun x ↦ ⨆ θ : (domain ∩ embed ⁻¹' U : Set Θ), (L x θ : EReal)))
    (hf : Measurable floor) (hfi : Integrable floor ν) (hui : Integrable upper ν)
    (hbound : ∀ᵐ x ∂ν, ∀ θ ∈ domain, L x θ ≤ upper x)
    (hlimit : ∀ᵐ x ∂ν, ∀ ε > (0 : ℝ), ∃ W ∈ 𝓝 z,
      ∀ θ ∈ domain ∩ embed ⁻¹' W, L x θ ≤ floor x + ε)
    (hgap : (∫ x, floor x ∂ν) < target) :
    ∃ (U : Set K) (g : X → ℝ), IsOpen U ∧ z ∈ U ∧ Measurable g ∧ Integrable g ν ∧
      (∀ᵐ x ∂ν, ∀ θ ∈ domain ∩ embed ⁻¹' U, L x θ ≤ g x) ∧
      (∫ x, g x ∂ν) < target := by
  obtain ⟨V, hanti, hbase⟩ := (𝓝 z).exists_antitone_seq
  let S (n : ℕ) := domain ∩ embed ⁻¹' interior (V n)
  let e (n : ℕ) (x : X) : EReal := max (floor x : EReal) (⨆ θ : S n, (L x θ : EReal))
  let g (n : ℕ) (x : X) := (e n x).toReal
  have hme (n : ℕ) : Measurable (e n) :=
    (continuous_coe_real_ereal.measurable.comp hf).max
      (hm (interior (V n)) isOpen_interior)
  have hmg (n : ℕ) : Measurable (g n) := measurable_ereal_toReal.comp (hme n)
  have hb (n : ℕ) (x : X) (hx : ∀ θ ∈ domain, L x θ ≤ upper x) :
      floor x ≤ g n x ∧ g n x ≤ max (floor x) (upper x) ∧
        ∀ θ ∈ S n, L x θ ≤ g n x := by
    have hl : (floor x : EReal) ≤ e n x := le_max_left _ _
    have hu : e n x ≤ ((max (floor x) (upper x) : ℝ) : EReal) := by
      apply max_le
      · exact EReal.coe_le_coe_iff.mpr (le_max_left _ _)
      · exact iSup_le fun θ ↦ EReal.coe_le_coe_iff.mpr ((hx θ θ.prop.1).trans (le_max_right _ _))
    have eq : (g n x : EReal) = e n x :=
      EReal.coe_toReal (ne_top_of_le_ne_top (EReal.coe_ne_top _) hu)
        (ne_bot_of_le_ne_bot (EReal.coe_ne_bot _) hl)
    refine ⟨EReal.coe_le_coe_iff.mp (eq ▸ hl), EReal.coe_le_coe_iff.mp (eq ▸ hu), ?_⟩
    intro θ hθ
    apply EReal.coe_le_coe_iff.mp
    rw [eq]
    exact (le_iSup (fun u : S n ↦ (L x u : EReal)) ⟨θ, hθ⟩).trans (le_max_right _ _)
  have hdom (n : ℕ) : ∀ᵐ x ∂ν, ‖g n x‖ ≤ |floor x| + |upper x| := by
    filter_upwards [hbound] with x hx
    obtain ⟨hl, hu, _⟩ := hb n x hx
    rw [Real.norm_eq_abs, abs_le]
    constructor
    · linarith [neg_abs_le (floor x), abs_nonneg (upper x)]
    · exact hu.trans (max_le (by linarith [le_abs_self (floor x), abs_nonneg (upper x)])
        (by linarith [le_abs_self (upper x), abs_nonneg (floor x)]))
  have hlim : ∀ᵐ x ∂ν, Tendsto (fun n ↦ g n x) atTop (𝓝 (floor x)) := by
    filter_upwards [hbound, hlimit] with x hxb hxl
    apply Metric.tendsto_atTop.mpr
    intro ε hε
    obtain ⟨W, hW, hw⟩ := hxl (ε / 2) (by positivity)
    obtain ⟨N, hN⟩ := hbase.mp hW
    refine ⟨N, fun n hn ↦ ?_⟩
    have ht : e n x ≤ ((floor x + ε / 2 : ℝ) : EReal) := by
      apply max_le
      · exact EReal.coe_le_coe_iff.mpr (by linarith)
      · exact iSup_le fun θ ↦ EReal.coe_le_coe_iff.mpr
          (hw θ ⟨θ.prop.1, hN (hanti hn (interior_subset θ.prop.2))⟩)
    have hl := (hb n x hxb).1
    have hu : g n x ≤ floor x + ε / 2 := by
      have hbot := ne_bot_of_le_ne_bot (EReal.coe_ne_bot (floor x)) (le_max_left _ _ : _ ≤ e n x)
      simpa only [g, EReal.toReal_coe] using EReal.toReal_le_toReal ht hbot (EReal.coe_ne_top _)
    rw [Real.dist_eq, abs_of_nonneg (sub_nonneg.mpr hl)]
    linarith
  have hdi := hfi.abs.add hui.abs
  have ht := tendsto_integral_filter_of_dominated_convergence _
    (Eventually.of_forall fun n ↦ (hmg n).aestronglyMeasurable)
    (Eventually.of_forall hdom) hdi hlim
  obtain ⟨n, hn⟩ := (ht.eventually_lt_const hgap).exists
  have hnV : V n ∈ 𝓝 z := hbase.mpr ⟨n, Subset.rfl⟩
  refine ⟨interior (V n), g n, isOpen_interior, mem_interior_iff_mem_nhds.mpr hnV,
    hmg n, hdi.mono' (hmg n).aestronglyMeasurable (hdom n), ?_, hn⟩
  filter_upwards [hbound] with x hx θ hθ
  exact (hb n x hx).2.2 θ hθ

/-- Compact Wald from continuous parameter sections, integrable pointwise
log densities, local integrable upper bounds and strict expected gaps.
Only a neighborhood in the compact set needs an upper bound. -/
theorem compact_excludes_of_continuous {Θ : Type*} [TopologicalSpace Θ]
    [SecondCountableTopology Θ] [FirstCountableTopology Θ]
    (sample : IIDSample P ν) {L : X → Θ → ℝ} {truth : Θ} {K A : Set Θ}
    (hA : IsCompact A) (hAK : A ⊆ K) (htA : truth ∉ A)
    (ht : Measurable (fun x ↦ L x truth)) (hti : Integrable (fun x ↦ L x truth) ν)
    (hm : ∀ θ ∈ K, Measurable (fun x ↦ L x θ))
    (hi : ∀ θ ∈ K, Integrable (fun x ↦ L x θ) ν)
    (hc : ∀ x, ContinuousOn (L x) K)
    (hu : ∀ z ∈ K, ∃ (W : Set Θ) (upper : X → ℝ), IsOpen W ∧ z ∈ W ∧
      Integrable upper ν ∧ (∀ᵐ x ∂ν, ∀ θ ∈ K ∩ W, L x θ ≤ upper x))
    (hg : ∀ θ ∈ K, θ ≠ truth → (∫ x, L x θ ∂ν) < ∫ x, L x truth ∂ν) :
    ∃ δ > 0, Excludes P (meanGap sample L truth) A δ := by
  apply compact_excludes sample hA hAK ht hti
  intro z hz
  have hzK := hAK hz
  obtain ⟨W,upper,hW,hzW,hui,hub⟩ := hu z hzK
  obtain ⟨U,g,hU,hzU,hmg,hig,hb,hgap⟩ :=
    exists_integrable_neighborhood_envelope (z := z) (domain := K ∩ W)
      (embed := id) (L := L) (floor := fun x ↦ L x z) (upper := upper)
      (fun θ hθ ↦ hm θ hθ.1) (fun x ↦ (hc x).mono inter_subset_left)
      (hm z hzK) (hi z hzK) hui hub
      (ae_of_all _ fun x ε hε ↦ by
        have hnear := (hc x z hzK) (Iio_mem_nhds (show L x z < L x z + ε by linarith))
        obtain ⟨V,hV,hsub⟩ := mem_nhdsWithin_iff_exists_mem_nhds_inter.mp hnear
        exact ⟨V,hV,fun θ hθ ↦ (show L x θ < L x z + ε from
          hsub ⟨hθ.2,hθ.1.1⟩).le⟩)
      (hg z hzK (fun e ↦ htA (e ▸ hz)))
  refine ⟨U ∩ W,g,hU.inter hW,⟨hzU,hzW⟩,hmg,hig,?_,hgap⟩
  filter_upwards [hb] with x hx θ hθ
  exact hx θ ⟨⟨hθ.1,hθ.2.2⟩,hθ.2.1⟩

/-- Upper-semicontinuous variant. Separate measurability alone does not
make an uncountable supremum of upper-semicontinuous sections measurable;
the needed measurability is explicit here. -/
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
    ∃ δ > 0, Excludes P (meanGap sample L truth) A δ := by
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

/-- Confinement from a finite cover of the complement with integrable
upper envelopes. No topological assumption is needed for this step. -/
theorem confines_of_envelopes {ι : Type*} (sample : IIDSample P ν)
    {L : X → Θ → ℝ} {truth : Θ} {domain K : Set Θ}
    (F : Finset ι) (S : ι → Set Θ) (hcover : domain \ K ⊆ ⋃ i ∈ F, S i)
    (ht : Measurable (fun x ↦ L x truth)) (hti : Integrable (fun x ↦ L x truth) ν)
    (h : ∀ i ∈ F, ∃ g : X → ℝ, Measurable g ∧ Integrable g ν ∧
      (∀ᵐ x ∂ν, ∀ θ ∈ S i, L x θ ≤ g x) ∧
      (∫ x, g x ∂ν) < ∫ x, L x truth ∂ν) :
    ∃ δ > 0, Excludes P (meanGap sample L truth) (domain \ K) δ := by
  obtain ⟨δ,hδ,hE⟩ := excludes_finite (P := P) F S (fun i hi ↦ by
    obtain ⟨g,hm,hgi,hb,hgap⟩ := h i hi
    exact excludes_of_envelope sample ht hti hm hgi hb hgap)
  exact ⟨δ,hδ,hE.mono hcover le_rfl⟩

/-- Assembly works also in a chart: the compact set lives in the chart
and the conclusion can use any specified reported-coordinate distance. -/
theorem consistent_of_excludes {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    [MeasurableSpace E] [BorelSpace E]
    {C : ℕ → Ω → Θ → ℝ} {domain K : Set Θ} {truth : E}
    (m : EstimatorSequence Ω E) (chart : E → Θ) (report : Θ → E)
    {slack : ℕ → Ω → ℝ} {δ : ℝ}
    (hconf : Excludes P C (domain \ K) δ)
    (hcompact : ∀ ε > (0 : ℝ), Excludes P C
      (K ∩ {θ | ε ≤ dist (report θ) truth}) δ)
    (hs : Tendsto (fun n ↦ P {ω | δ < slack n ω}) atTop (𝓝 0))
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (chart (m.estimate n ω) ∈ domain ∧
      report (chart (m.estimate n ω)) = m.estimate n ω ∧
      C n ω (chart (m.estimate n ω)) ≤ slack n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate truth := by
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε hε
  obtain ⟨G,hG,hE⟩ := hconf.union (hcompact ε hε)
  rw [min_self] at hE
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using (hG.add hs).add hfit)
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  refine Eventually.of_forall fun n ↦ (measure_mono (t := ((G n)ᶜ ∪
    {ω | δ < slack n ω}) ∪ {ω | ¬ (chart (m.estimate n ω) ∈ domain ∧
      report (chart (m.estimate n ω)) = m.estimate n ω ∧
      C n ω (chart (m.estimate n ω)) ≤ slack n ω)}) ?_).trans
      ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _))
  intro ω hw
  by_contra hn
  simp only [mem_union, mem_compl_iff, mem_ofPred_eq, not_or, not_not, not_lt] at hn
  obtain ⟨⟨hg,hsl⟩,hd,he,hc⟩ := hn
  apply (not_lt_of_ge (hc.trans hsl))
  apply hE n ω hg
  by_cases hk : chart (m.estimate n ω) ∈ K
  · exact Or.inr ⟨hk, by simpa [he] using hw⟩
  · exact Or.inl ⟨hd,hk⟩

/-- Positive margins may vary with the neighborhood of the truth. -/
theorem consistent_of_positive_excludes_chart {E : Type*} [NormedAddCommGroup E]
    [NormedSpace ℝ E] [MeasurableSpace E] [BorelSpace E]
    {C : ℕ → Ω → Θ → ℝ} {domain K : Set Θ} {truth : E}
    (m : EstimatorSequence Ω E) (chart : E → Θ) (report : Θ → E) {slack : ℕ → Ω → ℝ}
    (hconf : ∃ δ > 0, Excludes P C (domain \ K) δ)
    (hcompact : ∀ ε > (0 : ℝ), ∃ δ > 0, Excludes P C
      (K ∩ {θ | ε ≤ dist (report θ) truth}) δ)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (chart (m.estimate n ω) ∈ domain ∧
      report (chart (m.estimate n ω)) = m.estimate n ω ∧
      C n ω (chart (m.estimate n ω)) ≤ slack n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate truth := by
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε hε
  obtain ⟨a,ha,hA⟩ := hconf
  obtain ⟨b,hb,hB⟩ := hcompact ε hε
  obtain ⟨G,hG,hE⟩ := hA.union hB
  let δ := min a b
  have hδ : 0 < δ := lt_min ha hb
  have hs' := tendstoInMeasure_iff_dist.mp hs δ hδ
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using (hG.add hs').add hfit)
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  refine Eventually.of_forall fun n ↦ (measure_mono (t := ((G n)ᶜ ∪
    {ω | δ ≤ dist (slack n ω) 0}) ∪ {ω | ¬ (chart (m.estimate n ω) ∈ domain ∧
      report (chart (m.estimate n ω)) = m.estimate n ω ∧
      C n ω (chart (m.estimate n ω)) ≤ slack n ω)}) ?_).trans
      ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _))
  intro ω hw
  by_contra hn
  simp only [mem_union, mem_compl_iff, mem_ofPred_eq, not_or, not_not, not_le] at hn
  obtain ⟨⟨hg,hsl⟩,hd,he,hc⟩ := hn
  have hsl' : slack n ω < δ := (le_abs_self _).trans_lt (by simpa [Real.dist_eq] using hsl)
  apply (not_lt_of_ge (hc.trans hsl'.le))
  apply hE n ω hg
  by_cases hk : chart (m.estimate n ω) ∈ K
  · exact Or.inr ⟨hk,by simpa [he] using hw⟩
  · exact Or.inl ⟨hd,hk⟩

theorem consistent_of_positive_excludes {Θ : Type*} [NormedAddCommGroup Θ]
    [NormedSpace ℝ Θ] [MeasurableSpace Θ] [BorelSpace Θ]
    {C : ℕ → Ω → Θ → ℝ} {domain K : Set Θ} {truth : Θ}
    (m : EstimatorSequence Ω Θ) {slack : ℕ → Ω → ℝ}
    (hconf : ∃ δ > 0, Excludes P C (domain \ K) δ)
    (hcompact : ∀ ε > (0 : ℝ), ∃ δ > 0, Excludes P C
      (K ∩ {θ | ε ≤ dist θ truth}) δ)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ domain ∧
      C n ω (m.estimate n ω) ≤ slack n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate truth := by
  apply consistent_of_positive_excludes_chart m id id hconf hcompact hs
  simpa using hfit

/-- Consistency of near-maximizers after probabilistic confinement,
using compact local Wald envelopes. -/
theorem consistent_confined {Θ : Type*} [NormedAddCommGroup Θ] [NormedSpace ℝ Θ]
    [MeasurableSpace Θ] [BorelSpace Θ]
    (sample : IIDSample P ν) {L : X → Θ → ℝ} {truth : Θ} {domain K : Set Θ}
    (hK : IsCompact K)
    (ht : Measurable (fun x ↦ L x truth)) (hti : Integrable (fun x ↦ L x truth) ν)
    (hconf : ∃ δ > 0, Excludes P (meanGap sample L truth) (domain \ K) δ)
    (hsep : ∀ z ∈ K, z ≠ truth → ∃ (U : Set Θ) (g : X → ℝ), IsOpen U ∧ z ∈ U ∧
      Measurable g ∧ Integrable g ν ∧
      (∀ᵐ x ∂ν, ∀ θ ∈ K ∩ U, L x θ ≤ g x) ∧
      (∫ x, g x ∂ν) < ∫ x, L x truth ∂ν)
    (m : EstimatorSequence Ω Θ) {slack : ℕ → Ω → ℝ}
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ domain ∧
      empiricalMean sample (fun x ↦ L x truth) n ω ≤
      empiricalMean sample (fun x ↦ L x (m.estimate n ω)) n ω + slack n ω)})
      atTop (𝓝 0)) : Consistent P m.estimate truth := by
  refine consistent_of_positive_excludes m hconf ?_ hs ?_
  · intro ε hε
    apply compact_excludes sample
      (hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const)))
      inter_subset_left ht hti
    intro z hz
    exact hsep z hz.1 (by
      intro e
      have hh := hz.2
      change ε ≤ dist z truth at hh
      rw [e,dist_self] at hh
      linarith)
  · simpa only [meanGap, sub_le_iff_le_add, add_comm (slack _ _)] using hfit

end Asymptotics

end
