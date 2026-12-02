module

public import Asymptotics.Confine.Basic
public import Asymptotics.Wald.Blocks
public import Mathlib.MeasureTheory.Integral.Pi

set_option linter.style.header false

public section

open Filter Topology MeasureTheory ProbabilityTheory Set
open scoped ENNReal

namespace Asymptotics

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}

private theorem confine_sum_blocks {k r m : ℕ} (f : ℕ → ℝ) :
    ∑ i ∈ Finset.range (r + m * k), f i =
      (∑ i ∈ Finset.range r, f i) +
        ∑ b ∈ Finset.range m, ∑ j : Fin k, f (r + b * k + j) := by
  induction m with
  | zero => simp
  | succ m ih =>
    rw [Nat.succ_mul, ← Nat.add_assoc, Finset.sum_range_add, ih,
      Finset.sum_range_succ, add_assoc, Fin.sum_univ_eq_sum_range (fun j ↦ f (r + m * k + j)) k]

omit [IsProbabilityMeasure P] in
/-- Average all cyclic translates of one block on a fixed prefix. Every observation
occurs exactly k times and every block has distinct indices. -/
private theorem confine_prefix_bound (sample : IIDSample P ν) {k r : ℕ}
    (hk : 0 < k) (hr : k ≤ r) {Θ : Type*} (S : Set Θ)
    (ℓ : X → Θ → ℝ) (g : (Fin k → X) → ℝ)
    (hg : Measurable g)
    (h : ∀ᵐ x ∂(Measure.pi fun _ : Fin k ↦ ν), ∀ θ ∈ S, finLogLikelihood ℓ x θ ≤ g x) :
    ∃ C : Ω → ℝ, AEMeasurable C P ∧ ∀ᵐ ω ∂P, ∀ θ ∈ S,
      ∑ i ∈ Finset.range r, ℓ (sample.obs i ω) θ ≤ C ω := by
  let _ : NeZero r := ⟨by omega⟩
  let inc : Fin k → Fin r := Fin.castLE hr
  let index (a : Fin r) (j : Fin k) : ℕ := ((a + inc j : Fin r) : ℕ)
  have inj (a : Fin r) : Function.Injective (index a) := by
    intro i j hij
    have e : a + inc i = a + inc j := Fin.ext hij
    have e' := add_left_cancel e
    exact Fin.ext (congrArg (Fin.val (n := r)) e')
  have ha : ∀ᵐ ω ∂P, ∀ a : Fin r, ∀ θ ∈ S,
      finLogLikelihood ℓ (fun j ↦ sample.obs (index a j) ω) θ ≤
        g (fun j ↦ sample.obs (index a j) ω) :=
    ae_all_iff.mpr fun a ↦ by
      have hl := sample.tupleLaw (inj a)
      apply ae_of_ae_map (p := fun x ↦ ∀ θ ∈ S, finLogLikelihood ℓ x θ ≤ g x) hl.aemeasurable
      rwa [hl.map_eq]
  refine ⟨fun ω ↦ (∑ a : Fin r, g (fun j ↦ sample.obs (index a j) ω)) / k, ?_, ?_⟩
  · exact (Finset.aemeasurable_fun_sum _ fun a _ ↦ hg.comp_aemeasurable
      (sample.tupleLaw (inj a)).aemeasurable).div_const _
  filter_upwards [ha] with ω hw
  intro θ hθ
  have hs := Finset.sum_le_sum (s := Finset.univ) (fun a _ ↦ hw a θ hθ)
  simp only [finLogLikelihood] at hs
  rw [Finset.sum_comm] at hs
  have hp (j : Fin k) : (∑ a : Fin r, ℓ (sample.obs (index a j) ω) θ) =
      ∑ a : Fin r, ℓ (sample.obs a ω) θ := by
    exact Equiv.sum_comp (Equiv.addRight (inc j))
      (fun a : Fin r ↦ ℓ (sample.obs a ω) θ)
  simp only [hp, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul] at hs
  rw [← Fin.sum_univ_eq_sum_range]
  exact (le_div_iff₀ (by exact_mod_cast hk)).2 (by rwa [mul_comm])

omit [IsProbabilityMeasure P] in
private theorem block_margin_witness (sample : IIDSample P ν) {k : ℕ} (hk : 0 < k)
    {Θ : Type*} {truth : Θ} {S : Set Θ} {ℓ : X → Θ → ℝ} {g : (Fin k → X) → ℝ}
    (hm : Measurable (fun x ↦ finLogLikelihood ℓ x truth : (Fin k → X) → ℝ))
    (hi : Integrable (fun x ↦ finLogLikelihood ℓ x truth)
      (Measure.pi fun _ : Fin k ↦ ν))
    (hmg : Measurable g) (hig : Integrable g (Measure.pi fun _ : Fin k ↦ ν))
    (hbound : ∀ᵐ x ∂(Measure.pi fun _ : Fin k ↦ ν), ∀ θ ∈ S, finLogLikelihood ℓ x θ ≤ g x)
    (hgap : (∫ x, g x ∂(Measure.pi fun _ : Fin k ↦ ν)) <
      ∫ x, finLogLikelihood ℓ x truth ∂(Measure.pi fun _ : Fin k ↦ ν)) :
    ∃ δ > (0 : ℝ), ∃ b : ℕ → Ω → ℝ, (∀ n, AEMeasurable (b n) P) ∧
      (∀ᵐ ω ∂P, ∀ n ≥ k, ∀ θ ∈ S, sampleLogLikelihood sample ℓ n ω θ ≤ b n ω) ∧
      ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop,
        b n ω + (n : ℝ) * δ < sampleLogLikelihood sample ℓ n ω truth := by
  obtain ⟨u, hu, v, huv, hv⟩ : ∃ u, (∫ x, g x ∂(Measure.pi fun _ : Fin k ↦ ν)) < u ∧
      ∃ v, u < v ∧ v < ∫ x, finLogLikelihood ℓ x truth ∂(Measure.pi fun _ : Fin k ↦ ν) := by
    obtain ⟨v, hv₁, hv₂⟩ := exists_between hgap
    obtain ⟨u, hu, huv⟩ := exists_between hv₁
    exact ⟨u, hu, v, huv, hv₂⟩
  let δ := (v-u)/(2*(k:ℝ))
  have hδ : 0 < δ := by dsimp [δ]; positivity
  have hδk : (k:ℝ)*δ = (v-u)/2 := by
    have hkR : (k:ℝ) ≠ 0 := by exact_mod_cast hk.ne'
    dsimp [δ]
    field_simp
  have pref (r : Fin k) := confine_prefix_bound sample hk (r := k + (r:ℕ))
    (by omega) S ℓ g hmg hbound
  choose C hCm hC using pref
  let b (n : ℕ) (ω : Ω) := C ⟨n % k, Nat.mod_lt n hk⟩ ω +
    ∑ i ∈ Finset.range (n/k-1), g (blockObs sample k (k+n%k) i ω)
  have hrem (n : ℕ) (hn : k ≤ n) : k + n % k + (n / k - 1) * k = n := by
    have hdiv : 1 ≤ n / k := (Nat.le_div_iff_mul_le hk).2 (by simpa using hn)
    have h := Nat.mod_add_div n k
    have he : (n / k - 1) * k + k = (n / k) * k := by
      rw [← Nat.succ_mul, Nat.succ_eq_add_one, Nat.sub_add_cancel (by omega)]
    rw [mul_comm k] at h
    omega
  have law (r : ℕ) (i : ℕ) : HasLaw (blockObs sample k r i)
      (Measure.pi fun _ : Fin k ↦ ν) P :=
    sample.tupleLaw (by intro j l h; dsimp at h; exact Fin.ext (by omega))
  have allBlocks (r : ℕ) : ∀ᵐ ω ∂P, ∀ m, ∀ θ ∈ S,
      finLogLikelihood ℓ (blockObs sample k r m ω) θ ≤ g (blockObs sample k r m ω) :=
    ae_all_iff.mpr fun m ↦ by
      apply ae_of_ae_map (p := fun x ↦ ∀ θ ∈ S, finLogLikelihood ℓ x θ ≤ g x)
        (law r m).aemeasurable
      rwa [(law r m).map_eq]
  refine ⟨δ,hδ,b,?_,?_,?_⟩
  · intro n
    exact (hCm ⟨n%k,Nat.mod_lt n hk⟩).add
      (Finset.aemeasurable_fun_sum _ fun i _ ↦ hmg.comp_aemeasurable (law _ i).aemeasurable)
  · filter_upwards [ae_all_iff.mpr hC, ae_all_iff.mpr allBlocks] with ω hw hw'
    intro n hn θ hθ
    have hsum := confine_sum_blocks (k := k) (r := k+n%k) (m := n/k-1)
      (fun i ↦ ℓ (sample.obs i ω) θ)
    rw [hrem n hn] at hsum
    rw [sampleLogLikelihood,hsum]
    exact add_le_add (hw ⟨n%k,Nat.mod_lt n hk⟩ θ hθ)
      (Finset.sum_le_sum fun i _ ↦ hw' (k+n%k) i θ hθ)
  have residue (r : Fin k) :
      ∀ᵐ ω ∂P, ∀ᶠ m : ℕ in atTop,
        C r ω + (∑ i ∈ Finset.range m, g (blockObs sample k (k+r) i ω)) +
          ((k + (r:ℕ) + m*k : ℕ) : ℝ)*δ <
          sampleLogLikelihood sample ℓ (k + r + m * k) ω truth := by
    let p := k + (r : ℕ)
    filter_upwards [sample.blockMean_tendsto_ae p hmg hig,
      sample.blockMean_tendsto_ae p hm hi] with ω hg ht
    let T := ∑ i ∈ Finset.range p, ℓ (sample.obs i ω) truth
    have hcross : ∀ᶠ m : ℕ in atTop,
        C r ω + (p:ℝ)*δ + (m : ℝ) * (u + (k:ℝ)*δ) < T + (m : ℝ) * v := by
      have ev := (tendsto_natCast_atTop_atTop (R := ℝ)).eventually
        (eventually_gt_atTop ((C r ω + (p:ℝ)*δ - T) / (v - (u + (k:ℝ)*δ))))
      filter_upwards [ev] with m hm'
      have hh := (div_lt_iff₀ (show 0 < v - (u + (k:ℝ)*δ) by rw [hδk]; linarith)).mp hm'
      linarith
    filter_upwards [hg.eventually_lt_const hu, ht.eventually_const_lt hv,
      eventually_gt_atTop (0 : ℕ), hcross] with m hgm htm hm' hcm
    have hmR : 0 < (m : ℝ) := by exact_mod_cast hm'
    have hg' := (div_lt_iff₀ hmR).mp (by rwa [div_eq_inv_mul] :
      (∑ i ∈ Finset.range m, g (blockObs sample k p i ω)) / m < u)
    have ht' := (lt_div_iff₀ hmR).mp (by rwa [div_eq_inv_mul] :
      v < (∑ i ∈ Finset.range m, finLogLikelihood ℓ (blockObs sample k p i ω) truth) / m)
    rw [sampleLogLikelihood, confine_sum_blocks]
    change C r ω + (∑ i ∈ Finset.range m, g (blockObs sample k p i ω)) +
       ((p + m*k : ℕ):ℝ)*δ < T + _
    rw [Nat.cast_add, Nat.cast_mul]
    calc
      _ ≤ C r ω + (m:ℝ)*u + ((p:ℝ)+(m:ℝ)*(k:ℝ))*δ := by
        linarith only [hg', mul_comm u (m:ℝ)]
      _ = C r ω + (p:ℝ)*δ + (m:ℝ)*(u+(k:ℝ)*δ) := by ring
      _ < T + (m:ℝ)*v := hcm
      _ < _ := ?_
    change v * (m : ℝ) <
      ∑ b ∈ Finset.range m, ∑ j : Fin k, ℓ (sample.obs (p + b * k + j) ω) truth at ht'
    linarith only [ht', mul_comm v (m : ℝ)]
  filter_upwards [ae_all_iff.mpr residue] with ω hω
  have ev := eventually_all.mpr hω
  rcases eventually_atTop.mp ev with ⟨M, hM⟩
  refine eventually_atTop.mpr ⟨(M + 1) * k, ?_⟩
  intro n hn
  have hdiv : M + 1 ≤ n / k := (Nat.le_div_iff_mul_le hk).2 hn
  have hn' := hrem n (show k ≤ n by
    exact le_trans (by simpa using Nat.mul_le_mul_right k (show 1 ≤ M+1 by omega)) hn)
  have hh := hM (n / k - 1) (by omega) ⟨n % k, Nat.mod_lt n hk⟩
  change C ⟨n % k, Nat.mod_lt n hk⟩ ω +
    (∑ i ∈ Finset.range (n/k-1), g (blockObs sample k (k+n%k) i ω)) +
    ((k+n%k+(n/k-1)*k : ℕ):ℝ)*δ <
    sampleLogLikelihood sample ℓ (k+n%k+(n/k-1)*k) ω truth at hh
  rw [hn'] at hh
  exact hh

/-- Integrable block envelopes yield a positive per-observation separation.
A measurable upper witness uses the same disjoint blocks and cyclic
prefix as the original block Wald theorem; no parameter continuity or
measurability of an uncountable sample supremum is needed. -/
theorem excludes_of_block_envelope_block_truth {Θ : Type*}
    (sample : IIDSample P ν) {k : ℕ} (hk : 0 < k)
    {L : X → Θ → ℝ} {truth : Θ} {S : Set Θ} {g : (Fin k → X) → ℝ}
    (ht : Measurable (fun x ↦ L x truth))
    (hti : Integrable (fun x ↦ finLogLikelihood L x truth)
      (Measure.pi fun _ : Fin k ↦ ν))
    (hg : Measurable g) (hgi : Integrable g (Measure.pi fun _ : Fin k ↦ ν))
    (hb : ∀ᵐ x ∂(Measure.pi fun _ : Fin k ↦ ν),
      ∀ θ ∈ S, finLogLikelihood L x θ ≤ g x)
    (hgap : (∫ x, g x ∂(Measure.pi fun _ : Fin k ↦ ν)) <
      ∫ x, finLogLikelihood L x truth ∂(Measure.pi fun _ : Fin k ↦ ν)) :
    ∃ δ > 0, Excludes P (meanGap sample L truth) S δ := by
  have measTruth (n : ℕ) : Measurable (fun x : Fin n → X ↦ finLogLikelihood L x truth) :=
    Finset.measurable_fun_sum _ fun i _ ↦ ht.comp (measurable_pi_apply i)
  obtain ⟨δ,hδ,b,hbm,hB,hE⟩ := block_margin_witness sample hk (measTruth k) hti hg hgi hb hgap
  let G (n : ℕ) : Set Ω := {ω | 0 < n ∧ k ≤ n ∧
    b n ω + (n:ℝ)*δ < sampleLogLikelihood sample L n ω truth}
  have hG (n : ℕ) : NullMeasurableSet (G n) P := by
    by_cases hn : k ≤ n
    · have hp : 0 < n := hk.trans_le hn
      have htruth : AEMeasurable (fun ω ↦ sampleLogLikelihood sample L n ω truth) P :=
        Finset.aemeasurable_fun_sum _ fun i _ ↦ ht.comp_aemeasurable (sample.law i).aemeasurable
      simpa only [G,hp,hn,true_and] using nullMeasurableSet_lt ((hbm n).add_const _) htruth
    · simp [G,hn]
  have hGprob := nullEvent_failure hG (by
    filter_upwards [hE] with ω hw
    filter_upwards [hw,eventually_ge_atTop k] with n hgap hn
    exact ⟨hk.trans_le hn,hn,hgap⟩)
  let E : Set Ω := {ω | ∀ n ≥ k, ∀ θ ∈ S, sampleLogLikelihood sample L n ω θ ≤ b n ω}
  have he : P Eᶜ = 0 := mem_ae_iff.mp hB
  refine ⟨δ,hδ,fun n ↦ G n ∩ E,?_,?_⟩
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hGprob
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ by
      rw [compl_inter]
      exact (measure_union_le _ _).trans_eq (by rw [he,add_zero])
  · intro n ω hw θ hθ
    have hg' := hw.1.2.2
    have hb' := hw.2 n hw.1.2.1 θ hθ
    have hn : 0 < (n:ℝ) := by exact_mod_cast hw.1.1
    unfold meanGap empiricalMean
    simp only [smul_eq_mul]
    rw [← mul_sub,← div_eq_inv_mul,lt_div_iff₀ hn]
    change δ * (n:ℝ) < sampleLogLikelihood sample L n ω truth -
      sampleLogLikelihood sample L n ω θ
    linarith [mul_comm δ (n:ℝ)]

/-- The block expectation of the true likelihood is k times the
one-observation expectation; no extra moment hypothesis is necessary. -/
theorem excludes_of_block_envelope {Θ : Type*}
    (sample : IIDSample P ν) {k : ℕ} (hk : 0 < k)
    {L : X → Θ → ℝ} {truth : Θ} {S : Set Θ} {g : (Fin k → X) → ℝ}
    (ht : Measurable (fun x ↦ L x truth))
    (hti : Integrable (fun x ↦ L x truth) ν)
    (hg : Measurable g) (hgi : Integrable g (Measure.pi fun _ : Fin k ↦ ν))
    (hb : ∀ᵐ x ∂(Measure.pi fun _ : Fin k ↦ ν),
      ∀ θ ∈ S, finLogLikelihood L x θ ≤ g x)
    (hgap : (∫ x, g x ∂(Measure.pi fun _ : Fin k ↦ ν)) <
      (k:ℝ) * ∫ x, L x truth ∂ν) :
    ∃ δ > 0, Excludes P (meanGap sample L truth) S δ := by
  let : IsProbabilityMeasure ν := (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  have hi (i : Fin k) : Integrable (fun x : Fin k → X ↦ L (x i) truth)
      (Measure.pi fun _ : Fin k ↦ ν) :=
    (measurePreserving_eval (fun _ : Fin k ↦ ν) i).integrable_comp_of_integrable hti
  have hbtruth : Integrable (fun x ↦ finLogLikelihood L x truth)
      (Measure.pi fun _ : Fin k ↦ ν) :=
    integrable_finsetSum Finset.univ fun i _ ↦ hi i
  apply excludes_of_block_envelope_block_truth sample hk ht hbtruth hg hgi hb
  have he : (∫ x : Fin k → X, finLogLikelihood L x truth ∂(Measure.pi fun _ : Fin k ↦ ν)) =
      (k:ℝ) * ∫ x, L x truth ∂ν := by
    unfold finLogLikelihood
    rw [integral_finsetSum _ (fun i _ ↦ hi i)]
    have heval (i : Fin k) : (∫ x : Fin k → X, L (x i) truth ∂(Measure.pi fun _ : Fin k ↦ ν)) =
        ∫ x, L x truth ∂ν :=
      integral_comp_eval (μ := fun _ : Fin k ↦ ν) (i := i) hti.aestronglyMeasurable
    simp only [heval,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
  rwa [he]

/-- Escape regions may use different finite block sizes. The common
positive margin is still per observation. -/
theorem confines_of_block_envelopes {Θ ι : Type*} (sample : IIDSample P ν)
    {L : X → Θ → ℝ} {truth : Θ} {domain K : Set Θ}
    (F : Finset ι) (S : ι → Set Θ) (hcover : domain \ K ⊆ ⋃ i ∈ F, S i)
    (ht : Measurable (fun x ↦ L x truth)) (hti : Integrable (fun x ↦ L x truth) ν)
    (h : ∀ i ∈ F, ∃ k : ℕ, 0 < k ∧ ∃ g : (Fin k → X) → ℝ,
      Measurable g ∧ Integrable g (Measure.pi fun _ : Fin k ↦ ν) ∧
      (∀ᵐ x ∂(Measure.pi fun _ : Fin k ↦ ν),
        ∀ θ ∈ S i, finLogLikelihood L x θ ≤ g x) ∧
      (∫ x, g x ∂(Measure.pi fun _ : Fin k ↦ ν)) <
        (k:ℝ) * ∫ x, L x truth ∂ν) :
    ∃ δ > 0, Excludes P (meanGap sample L truth) (domain \ K) δ := by
  obtain ⟨δ,hδ,hE⟩ := excludes_finite (P := P) F S (fun i hi ↦ by
    obtain ⟨k,hk,g,hm,hgi,hb,hgap⟩ := h i hi
    exact excludes_of_block_envelope sample hk ht hti hm hgi hb hgap)
  exact ⟨δ,hδ,hE.mono hcover le_rfl⟩

/-- Block envelopes on a real upper truncation also confine extended-real
log likelihoods, including support violations. -/
theorem excludes_of_truncated_block_envelope {Θ : Type*}
    (sample : IIDSample P ν) {k : ℕ} (hk : 0 < k)
    {R : X → Θ → ℝ} {L : X → Θ → EReal} {truth : Θ} {S : Set Θ}
    {g : (Fin k → X) → ℝ}
    (ht : Measurable (fun x ↦ R x truth))
    (hti : Integrable (fun x ↦ R x truth) ν)
    (hdom : ∀ᵐ x ∂ν, ∀ θ ∈ S, L x θ ≤ (R x θ : EReal))
    (hg : Measurable g) (hgi : Integrable g (Measure.pi fun _ : Fin k ↦ ν))
    (hb : ∀ᵐ x ∂(Measure.pi fun _ : Fin k ↦ ν),
      ∀ θ ∈ S, finLogLikelihood R x θ ≤ g x)
    (hgap : (∫ x, g x ∂(Measure.pi fun _ : Fin k ↦ ν)) <
      (k:ℝ) * ∫ x, R x truth ∂ν) :
    ∃ δ > 0, Excludes P (extendedMeanGap sample (fun x ↦ R x truth) L) S δ := by
  obtain ⟨d,hd,hE⟩ := excludes_of_block_envelope sample hk ht hti hg hgi hb hgap
  exact ⟨min d (1/2),lt_min hd (by norm_num),
    Excludes.extended_of_dom sample hE hdom⟩

end Asymptotics

end
