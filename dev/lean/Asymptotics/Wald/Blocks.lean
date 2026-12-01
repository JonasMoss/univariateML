module

public import Asymptotics.Wald.Consistency

set_option linter.style.header false

/-! # Disjoint-block Wald consistency -/

public section

open Filter Topology MeasureTheory ProbabilityTheory Set
open scoped ENNReal BigOperators

namespace Asymptotics

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}

/-- Consecutive disjoint blocks after a fixed prefix. -/
@[expose] def blockObs (sample : IIDSample P ν) (k r m : ℕ) (ω : Ω) (j : Fin k) : X :=
  sample.obs (r + m * k + j) ω

omit [IsProbabilityMeasure P] in
theorem IIDSample.tupleLaw (sample : IIDSample P ν) {k : ℕ}
    {index : Fin k → ℕ} (hi : Function.Injective index) :
    HasLaw (fun ω j ↦ sample.obs (index j) ω) (Measure.pi fun _ : Fin k ↦ ν) P :=
  (sample.independent.precomp hi).hasLaw_pi (fun j ↦ sample.law (index j))

omit [IsProbabilityMeasure P] in
/-- A strong law for nonoverlapping blocks after any fixed prefix. -/
theorem IIDSample.blockMean_tendsto_ae (sample : IIDSample P ν) {k : ℕ}
    (r : ℕ) {g : (Fin k → X) → ℝ} (hg : Measurable g)
    (hi : Integrable g (Measure.pi fun _ : Fin k ↦ ν)) :
    ∀ᵐ ω ∂P, Tendsto
      (fun m : ℕ ↦ (m : ℝ)⁻¹ * ∑ i ∈ Finset.range m, g (blockObs sample k r i ω))
      atTop (𝓝 (∫ x, g x ∂(Measure.pi fun _ : Fin k ↦ ν))) := by
  have law (m : ℕ) : HasLaw (blockObs sample k r m)
      (Measure.pi fun _ : Fin k ↦ ν) P :=
    sample.tupleLaw (by
      intro i j h
      dsimp at h
      exact Fin.ext (by omega))
  have hind (i j : ℕ) (hij : i ≠ j) :
      IndepFun (blockObs sample k r i) (blockObs sample k r j) P := by
    let inds (m : ℕ) : Finset ℕ := Finset.univ.image (fun l : Fin k ↦ r + m * k + l)
    have mem (m : ℕ) (l : Fin k) : r + m * k + l ∈ inds m :=
      Finset.mem_image.mpr ⟨l, Finset.mem_univ _, rfl⟩
    have disj : Disjoint (inds i) (inds j) := by
      rw [Finset.disjoint_left]
      intro a ha hb
      obtain ⟨u, _, hu⟩ := Finset.mem_image.mp ha
      obtain ⟨v, _, hv⟩ := Finset.mem_image.mp hb
      have hlt (a b : ℕ) (hab : a < b) : a * k + k ≤ b * k := by
        simpa [Nat.add_mul] using Nat.mul_le_mul_right k (show a + 1 ≤ b by omega)
      have hu' := u.isLt
      have hv' := v.isLt
      rcases lt_or_gt_of_ne hij with h | h
      · have := hlt i j h
        omega
      · have := hlt j i h
        omega
    exact (sample.independent.indepFun_finset₀ _ _ disj
      (fun n ↦ (sample.law n).aemeasurable)).comp
      (Measurable.of_eval fun l ↦ measurable_pi_apply (⟨_, mem i l⟩ : inds i))
      (Measurable.of_eval fun l ↦ measurable_pi_apply (⟨_, mem j l⟩ : inds j))
  have h := strong_law_ae (fun i ω ↦ g (blockObs sample k r i ω))
    ((law 0).integrable_comp hi)
    (fun i j hij ↦ (hind i j hij).comp hg hg)
    (fun i ↦ (show IdentDistrib (blockObs sample k r i) (blockObs sample k r 0) P P from
      ⟨(law i).aemeasurable, (law 0).aemeasurable,
        (law i).map_eq.trans (law 0).map_eq.symm⟩).comp hg)
  have integral_eq : (∫ x, g (blockObs sample k r 0 x) ∂P) = _ :=
    (law 0).integral_comp hi.aestronglyMeasurable
  rw [integral_eq] at h
  simpa [smul_eq_mul] using h

private theorem sum_blocks {k r m : ℕ} (f : ℕ → ℝ) :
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
private theorem prefix_bound (sample : IIDSample P ν) {k r : ℕ}
    (hk : 0 < k) (hr : k ≤ r) {Θ : Type*} (S : Set Θ)
    (ℓ : X → Θ → ℝ) (g : (Fin k → X) → ℝ)
    (h : ∀ᵐ x ∂(Measure.pi fun _ : Fin k ↦ ν), ∀ θ ∈ S, finLogLikelihood ℓ x θ ≤ g x) :
    ∀ᵐ ω ∂P, ∃ C : ℝ, ∀ θ ∈ S,
      ∑ i ∈ Finset.range r, ℓ (sample.obs i ω) θ ≤ C := by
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
  filter_upwards [ha] with ω hw
  refine ⟨(∑ a : Fin r, g (fun j ↦ sample.obs (index a j) ω)) / k, ?_⟩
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

/-- Integrable block envelopes that beat the expected true block likelihood.
An envelope may fail on a single null set of tuples, uniformly in the
parameters it bounds. -/
structure BlockWaldCondition {Θ K : Type*} [TopologicalSpace K]
    (ν : Measure X) (k : ℕ) (embed : Θ → K) (domain : Set Θ) (truth : Θ)
    (ℓ : X → Θ → ℝ) : Prop where
  measurable : ∀ θ ∈ domain, Measurable (fun x ↦ ℓ x θ)
  integrable_truth : Integrable (fun x ↦ finLogLikelihood ℓ x truth)
    (Measure.pi fun _ : Fin k ↦ ν)
  separates : ∀ z ≠ embed truth, ∃ (U : Set K) (g : (Fin k → X) → ℝ),
    IsOpen U ∧ z ∈ U ∧ Measurable g ∧ Integrable g (Measure.pi fun _ : Fin k ↦ ν) ∧
    (∀ᵐ x ∂(Measure.pi fun _ : Fin k ↦ ν),
      ∀ θ ∈ domain ∩ embed ⁻¹' U, finLogLikelihood ℓ x θ ≤ g x) ∧
    (∫ x, g x ∂(Measure.pi fun _ : Fin k ↦ ν)) <
      ∫ x, finLogLikelihood ℓ x truth ∂(Measure.pi fun _ : Fin k ↦ ν)

omit [IsProbabilityMeasure P] in
private theorem eventual_block_gap (sample : IIDSample P ν) {k : ℕ} (hk : 0 < k)
    {Θ : Type*} {truth : Θ} {S : Set Θ} {ℓ : X → Θ → ℝ} {g : (Fin k → X) → ℝ}
    (hm : Measurable (fun x ↦ finLogLikelihood ℓ x truth : (Fin k → X) → ℝ))
    (hi : Integrable (fun x ↦ finLogLikelihood ℓ x truth)
      (Measure.pi fun _ : Fin k ↦ ν))
    (hmg : Measurable g) (hig : Integrable g (Measure.pi fun _ : Fin k ↦ ν))
    (hbound : ∀ᵐ x ∂(Measure.pi fun _ : Fin k ↦ ν), ∀ θ ∈ S, finLogLikelihood ℓ x θ ≤ g x)
    (hgap : (∫ x, g x ∂(Measure.pi fun _ : Fin k ↦ ν)) <
      ∫ x, finLogLikelihood ℓ x truth ∂(Measure.pi fun _ : Fin k ↦ ν)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∃ b : ℝ,
      b < sampleLogLikelihood sample ℓ n ω truth ∧
      ∀ θ ∈ S, sampleLogLikelihood sample ℓ n ω θ ≤ b := by
  obtain ⟨u, hu, v, huv, hv⟩ : ∃ u, (∫ x, g x ∂(Measure.pi fun _ : Fin k ↦ ν)) < u ∧
      ∃ v, u < v ∧ v < ∫ x, finLogLikelihood ℓ x truth ∂(Measure.pi fun _ : Fin k ↦ ν) := by
    obtain ⟨v, hv₁, hv₂⟩ := exists_between hgap
    obtain ⟨u, hu, huv⟩ := exists_between hv₁
    exact ⟨u, hu, v, huv, hv₂⟩
  have residue (r : Fin k) :
      ∀ᵐ ω ∂P, ∀ᶠ m : ℕ in atTop, ∃ b : ℝ,
        b < sampleLogLikelihood sample ℓ (k + r + m * k) ω truth ∧
        ∀ θ ∈ S, sampleLogLikelihood sample ℓ (k + r + m * k) ω θ ≤ b := by
    let p := k + (r : ℕ)
    have hall : ∀ᵐ ω ∂P, ∀ m, ∀ θ ∈ S,
        finLogLikelihood ℓ (blockObs sample k p m ω) θ ≤ g (blockObs sample k p m ω) :=
      ae_all_iff.mpr fun m ↦ by
        have hl : HasLaw (blockObs sample k p m) (Measure.pi fun _ : Fin k ↦ ν) P :=
          sample.tupleLaw (by intro i j h; dsimp at h; exact Fin.ext (by omega))
        apply ae_of_ae_map (p := fun x ↦ ∀ θ ∈ S, finLogLikelihood ℓ x θ ≤ g x) hl.aemeasurable
        rwa [hl.map_eq]
    filter_upwards [prefix_bound sample hk (r := p) (by dsimp [p]; omega) S ℓ g hbound,
      hall, sample.blockMean_tendsto_ae p hmg hig, sample.blockMean_tendsto_ae p hm hi]
      with ω hp hb hg ht
    obtain ⟨C, hC⟩ := hp
    let T := ∑ i ∈ Finset.range p, ℓ (sample.obs i ω) truth
    have hcross : ∀ᶠ m : ℕ in atTop, C + (m : ℝ) * u < T + (m : ℝ) * v := by
      have ev := (tendsto_natCast_atTop_atTop (R := ℝ)).eventually
        (eventually_gt_atTop ((C - T) / (v - u)))
      filter_upwards [ev] with m hm'
      have hh := (div_lt_iff₀ (sub_pos.mpr huv)).mp hm'
      linarith
    filter_upwards [hg.eventually_lt_const hu, ht.eventually_const_lt hv,
      eventually_gt_atTop (0 : ℕ), hcross] with m hgm htm hm' hcm
    have hmR : 0 < (m : ℝ) := by exact_mod_cast hm'
    have hg' := (div_lt_iff₀ hmR).mp (by rwa [div_eq_inv_mul] :
      (∑ i ∈ Finset.range m, g (blockObs sample k p i ω)) / m < u)
    have ht' := (lt_div_iff₀ hmR).mp (by rwa [div_eq_inv_mul] :
      v < (∑ i ∈ Finset.range m, finLogLikelihood ℓ (blockObs sample k p i ω) truth) / m)
    refine ⟨C + (m : ℝ) * u, ?_, ?_⟩
    · rw [sampleLogLikelihood, sum_blocks]
      change C + (m : ℝ) * u < T + _
      change v * (m : ℝ) <
        ∑ b ∈ Finset.range m, ∑ j : Fin k, ℓ (sample.obs (p + b * k + j) ω) truth at ht'
      linarith only [hcm, ht', mul_comm v (m : ℝ)]
    · intro θ hθ
      rw [sampleLogLikelihood, sum_blocks]
      exact add_le_add (hC θ hθ) ((Finset.sum_le_sum fun i _ ↦ hb i θ hθ).trans
        (by simpa [mul_comm] using hg'.le))
  filter_upwards [ae_all_iff.mpr residue] with ω hω
  have ev := eventually_all.mpr hω
  rcases eventually_atTop.mp ev with ⟨M, hM⟩
  refine eventually_atTop.mpr ⟨(M + 1) * k, ?_⟩
  intro n hn
  have hdiv : M + 1 ≤ n / k := (Nat.le_div_iff_mul_le hk).2 hn
  have hn' : k + n % k + (n / k - 1) * k = n := by
    have h := Nat.mod_add_div n k
    have he : (n / k - 1) * k + k = (n / k) * k := by
      rw [← Nat.succ_mul, Nat.succ_eq_add_one, Nat.sub_add_cancel (by omega)]
    rw [mul_comm k] at h
    omega
  simpa only [hn'] using hM (n / k - 1) (by omega) ⟨n % k, Nat.mod_lt n hk⟩

/-- Wald consistency for every measurable sequence maximizing the full
likelihood with probability tending to one. For each sample-size residue,
a fixed prefix of length between k and 2k−1 absorbs the remainder. -/
theorem BlockWaldCondition.consistent {Θ K : Type*}
    [NormedAddCommGroup Θ] [NormedSpace ℝ Θ] [MeasurableSpace Θ] [BorelSpace Θ]
    [SecondCountableTopology Θ] [TopologicalSpace K] [CompactSpace K]
    {k : ℕ} (hk : 0 < k) {embed : Θ → K} {domain : Set Θ} {truth : Θ}
    {ℓ : X → Θ → ℝ} (H : BlockWaldCondition ν k embed domain truth ℓ)
    (hopen : ∀ ε > (0 : ℝ), ∃ V : Set K, IsOpen V ∧ embed truth ∈ V ∧
      domain ∩ embed ⁻¹' V ⊆ Metric.ball truth ε)
    (htruth : truth ∈ domain) (hc : ∀ x, ContinuousOn (ℓ x) domain)
    (sample : IIDSample P ν) (m : EstimatorSequence Ω Θ)
    (hmax : MaximizesInProbability sample ℓ domain m) : Consistent P m.estimate truth := by
  rw [Consistent, tendstoInMeasure_iff_dist]
  intro ε hε
  obtain ⟨V, hV, htv, hpre⟩ := hopen ε hε
  have hsep (z : (Vᶜ : Set K)) := H.separates z (fun e ↦ z.prop (e ▸ htv))
  choose U g ho hz hg hi hb hgap using hsep
  obtain ⟨J, hJ⟩ := hV.isClosed_compl.isCompact.elim_finite_subcover U ho
    (fun z hz' ↦ mem_iUnion.mpr ⟨⟨z, hz'⟩, hz _⟩)
  let S (j : J) := domain ∩ embed ⁻¹' U j
  let envelope (j : J) (n : ℕ) (x : Fin n → X) :=
    ⨆ θ : S j, (finLogLikelihood ℓ x θ : EReal)
  have he (j : J) (n : ℕ) : Measurable (envelope j n) :=
    measurable_logEnvelope (S j) _ (fun θ hθ ↦
      Finset.measurable_fun_sum _ fun i _ ↦ (H.measurable θ hθ.1).comp (measurable_pi_apply i))
      (fun x ↦ continuousOn_finsetSum _ fun i _ ↦ (hc (x i)).mono inter_subset_left)
  let data (n : ℕ) (ω : Ω) (i : Fin n) := sample.obs i ω
  let G (n : ℕ) := {ω | ∀ j : J, envelope j n (data n ω) <
    (finLogLikelihood ℓ (data n ω) truth : EReal)}
  have hG (n : ℕ) : NullMeasurableSet (G n) P := by
    have hdata : AEMeasurable (data n) P :=
      AEMeasurable.of_eval fun i ↦ (sample.law i).aemeasurable
    have ht : Measurable (fun x : Fin n → X ↦ finLogLikelihood ℓ x truth) :=
      Finset.measurable_fun_sum _ fun i _ ↦ (H.measurable truth htruth).comp (measurable_pi_apply i)
    rw [show G n = ⋂ j : J, {ω | envelope j n (data n ω) <
      (finLogLikelihood ℓ (data n ω) truth : EReal)} by ext; simp [G]]
    exact NullMeasurableSet.iInter fun j ↦ nullMeasurableSet_lt
      ((he j n).comp_aemeasurable hdata)
      ((continuous_coe_real_ereal.measurable.comp ht).comp_aemeasurable hdata)
  have hev : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n := by
    have ht : Measurable (fun x : Fin k → X ↦ finLogLikelihood ℓ x truth) :=
      Finset.measurable_fun_sum _ fun i _ ↦ (H.measurable truth htruth).comp (measurable_pi_apply i)
    have ha := ae_all_iff.mpr fun j : J ↦ eventual_block_gap sample hk ht H.integrable_truth
      (hg j) (hi j) (hb j) (hgap j)
    filter_upwards [ha] with ω hω
    filter_upwards [eventually_all.mpr hω] with n hn
    intro j
    obtain ⟨b, hbt, hbj⟩ := hn j
    apply lt_of_le_of_lt (b := (b : EReal))
    · exact iSup_le fun θ ↦ EReal.coe_le_coe_iff.mpr (by
        simpa only [sampleLogLikelihood_eq_fin] using hbj θ θ.prop)
    · exact EReal.coe_lt_coe_iff.mpr (by simpa only [sampleLogLikelihood_eq_fin] using hbt)
  have hvanish := tendsto_measure_compl_of_ae_eventually
    (P := P) (G := fun n ↦ (toMeasurable P (G n)ᶜ)ᶜ)
    (fun n ↦ (measurableSet_toMeasurable _ _).compl) (by
      filter_upwards [hev, ae_all_iff.mpr fun n ↦ (hG n).compl.toMeasurable_ae_eq] with ω hω hEq
      filter_upwards [hω] with n hn
      exact fun hbad ↦ (hEq n).mp hbad hn)
  simp only [compl_compl, measure_toMeasurable] at hvanish
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using hvanish.add hmax) (Eventually.of_forall fun _ ↦ bot_le) ?_
  refine Eventually.of_forall fun n ↦ (measure_mono (t := (G n)ᶜ ∪
    {ω | ¬ (m.estimate n ω ∈ domain ∧
      IsMaxOn (sampleLogLikelihood sample ℓ n ω) domain (m.estimate n ω))}) ?_).trans
      (measure_union_le _ _)
  intro ω hw
  by_contra hn
  simp only [mem_union, mem_compl_iff, mem_ofPred_eq, not_or, not_not] at hn
  obtain ⟨hgood, hd, hfit⟩ := hn
  have hout : embed (m.estimate n ω) ∈ Vᶜ :=
    fun hz' ↦ (not_lt_of_ge (show ε ≤ dist (m.estimate n ω) truth from hw))
      (Metric.mem_ball.mp (hpre ⟨hd, hz'⟩))
  obtain ⟨i, him⟩ := mem_iUnion.mp (hJ hout)
  obtain ⟨hij, hiu⟩ := mem_iUnion.mp him
  let j : J := ⟨i, hij⟩
  let θ : S j := ⟨m.estimate n ω, hd, hiu⟩
  have hh := (le_iSup (fun θ : S j ↦ (finLogLikelihood ℓ (data n ω) θ : EReal)) θ).trans_lt
    (hgood j)
  have hh' := EReal.coe_lt_coe_iff.mp hh
  rw [← sampleLogLikelihood_eq_fin, ← sampleLogLikelihood_eq_fin] at hh'
  exact (not_lt_of_ge (hfit htruth)) hh'

end Asymptotics

end
