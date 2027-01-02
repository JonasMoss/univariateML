module

public import Asymptotics.Uniform.CouplingLimit
public import Asymptotics.Uniform.Cutoff
public import Asymptotics.Uniform.HypoSup
public import Asymptotics.Uniform.LikelihoodRatio
public import Asymptotics.Uniform.Visible
import Mathlib.Tactic

set_option linter.style.header false

/-! # One limit per family, for every function of the parameters

Theorem 27 of `dev/research/uniform-wilks/interest.md`. Let `L k ω θ` be the log likelihood ratio
of the member `θ` against the truth, in a local chart. If it converges to a limit `ℓ` in the sense
of (H1) to (H3), collected in `FamilyLimit`, then for **every** function `φ` of the parameters the
likelihood ratio statistic converges in law, along each subsequence on which the level sets
`{t | φ (p k t) = φ (θ₀ k)}` converge to a set `F` that is visible to `ℓ`. The limit
is `2 (sup ℓ - sup_F ℓ)`.

* `tendsto_lrStat_of_hypo`: the deterministic core, along any filter.
* `tendstoInMeasure_lrStat`: convergence in probability for functions on one probability space.
* `FamilyLimit.subseq`: the conditions pass to subsequences.
* `FamilyLimit.tendstoInDistribution_lrStat`: the theorem for any sequence of nulls.
* `FamilyLimit.tendstoInDistribution_fiber`: **Theorem 27**, for any function.

The formula for the uniform cutoff is in `AnyFunctionCutoff`. Visibility is in `Visible`.

## Deviations

* **(H1) is a coupling.** The written (H1) is convergence in law of random upper
  semicontinuous functions in the hypo-topology. Here there are measure preserving maps
  `X k : Ω' → Ω k` such that `L k (X k ω')` hypo-converges to `ℓ ω'` for almost every `ω'`. The
  written proof obtains such maps from (H1) by the representation theorem of van der Vaart and
  Wellner (1996, Theorem 1.10.4), which is not formalized. So the theorem here is the written one
  minus this step. `FamilyLimit.of_tendsto_law` in `AnyFunctionStatistic` constructs the
  coupling if the likelihood is a function of finitely many statistics that converge in law.
* (H2) is as written, convergence in law at fixed points, and is not part of the coupling. That
  the values then converge in probability on the coupling is proved.
* (H3) is slightly weaker than written. Only members with **no** parameter in `K` must have a
  negative log likelihood ratio, so a truth with several parameters needs just one of them in `K`.
* Upper semicontinuity of `L k` is not assumed. The space need only be first countable.
* The statistic for `φ` has to be almost everywhere measurable under the truth, and
  so do the likelihood ratios at fixed chart points. Outer probabilities
  are used in (H3) only. Nothing is assumed about `φ` itself. The limit statistic is
  proved to be measurable.
* The written (H2) speaks of sequences `t n ∈ T n` for all `n`, while the proof uses it along a
  subsequence. `FamilyLimit.subseq` closes this small gap: if no full sequence of chart points
  tends to `s`, then `ℓ s = -∞` almost surely by (H1).
* `lrStat` is `∞` if the null supremum is infinite.
-/

public section

open Filter Set Topology MeasureTheory
open scoped ENNReal

namespace Asymptotics.Uniform

section Deterministic

variable {H Θ : Type*}

open Classical in
/-- The log likelihood in a chart `p` on `T`, and `-∞` outside `T`. -/
@[expose] noncomputable def chartFn (L : Θ → EReal) (p : H → Θ) (T : Set H) (t : H) : EReal :=
  if t ∈ T then L (p t) else ⊥

/-- The chart points whose member belongs to the null `N`. -/
@[expose] def chartNull (N : Set Θ) (p : H → Θ) (T : Set H) : Set H := {t ∈ T | p t ∈ N}

theorem chartFn_of_mem {L : Θ → EReal} {p : H → Θ} {T : Set H} {t : H} (ht : t ∈ T) :
    chartFn L p T t = L (p t) := by simp [chartFn, ht]

/-- If all members without a parameter in `K` have negative log likelihood ratio, suprema
over a null that contains the truth are suprema over `K`. -/
theorem biSup_eq_chart {L : Θ → EReal} {p : H → Θ} {T K : Set H} {N : Set Θ} {θ₀ : Θ}
    (hN : θ₀ ∈ N) (h0 : L θ₀ = 0) (hout : ∀ θ ∉ p '' (T ∩ K), L θ < 0) :
    (⨆ θ ∈ N, L θ) = ⨆ t ∈ chartNull N p T ∩ K, chartFn L p T t := by
  have key (t : H) (ht : t ∈ T ∩ K) (hpt : p t ∈ N) :
      L (p t) ≤ ⨆ t ∈ chartNull N p T ∩ K, chartFn L p T t := by
    rw [← chartFn_of_mem (L := L) (p := p) ht.1]
    exact le_biSup (chartFn L p T) (show t ∈ chartNull N p T ∩ K from ⟨⟨ht.1, hpt⟩, ht.2⟩)
  have hz : 0 ≤ ⨆ t ∈ chartNull N p T ∩ K, chartFn L p T t := by
    by_cases hi : θ₀ ∈ p '' (T ∩ K)
    · obtain ⟨t, ht, rfl⟩ := hi
      exact h0 ▸ key t ht hN
    · exact absurd h0 (hout _ hi).ne
  refine le_antisymm (iSup₂_le fun θ hθ ↦ ?_) (iSup₂_le fun t ht ↦ ?_)
  · by_cases hi : θ ∈ p '' (T ∩ K)
    · obtain ⟨t, ht, rfl⟩ := hi
      exact key t ht hθ
    · exact (hout θ hi).le.trans hz
  · rw [chartFn_of_mem ht.1.1]
    exact le_biSup L ht.1.2

/-- The chart never overestimates a supremum. -/
theorem biSup_chart_le (L : Θ → EReal) (p : H → Θ) (T : Set H) (N : Set Θ) :
    (⨆ t ∈ chartNull N p T, chartFn L p T t) ≤ ⨆ θ ∈ N, L θ :=
  iSup₂_le fun t ht ↦ by
    rw [chartFn_of_mem ht.1]
    exact le_biSup L ht.2

/-- The statistic is continuous in the two suprema where they are finite. -/
theorem tendsto_lrStat_of_tendsto {ι : Type*} {l : Filter ι} {M : ι → Type*}
    {L : ∀ i, M i → EReal} {A N : ∀ i, Set (M i)} {g : H → EReal} {B G : Set H}
    (hA : Tendsto (fun i ↦ ⨆ θ ∈ A i, L i θ) l (𝓝 (⨆ t ∈ B, g t)))
    (hN : Tendsto (fun i ↦ ⨆ θ ∈ N i, L i θ) l (𝓝 (⨆ t ∈ G, g t)))
    (hG : (⨆ t ∈ G, g t) ≠ ⊤) (hG' : (⨆ t ∈ G, g t) ≠ ⊥) :
    Tendsto (fun i ↦ lrStat (L i) (A i) (N i)) l (𝓝 (lrStat g B G)) := by
  have he : ∀ᶠ i in l, 2 * ((⨆ θ ∈ A i, L i θ) - ⨆ θ ∈ N i, L i θ).toENNReal =
      lrStat (L i) (A i) (N i) := by
    filter_upwards [hN.eventually_ne hG, hN.eventually_ne hG'] with i h1 h2
    rw [lrStat, ite_eq_right (by tauto)]
  refine Tendsto.congr' he ?_
  rw [lrStat, ite_eq_right (by tauto)]
  refine ENNReal.Tendsto.const_mul ?_ (.inr ENNReal.ofNat_ne_top)
  refine (EReal.continuous_toENNReal.tendsto _).comp ?_
  simp only [sub_eq_add_neg]
  exact (EReal.continuousAt_add (p := (⨆ t ∈ B, g t, -⨆ t ∈ G, g t))
    (.inr (by simpa using hG)) (.inr (by simpa using hG'))).tendsto.comp
    (hA.prodMk_nhds ((continuous_neg.tendsto _).comp hN))

/-- **The deterministic core of Theorem 27.** -/
theorem tendsto_lrStat_of_hypo [TopologicalSpace H] {ι : Type*} {l : Filter ι} {M : ι → Type*}
    {L : ∀ i, M i → EReal} {θ₀ : ∀ i, M i} {N : ∀ i, Set (M i)} {p : ∀ i, H → M i}
    {T : ι → Set H} {g : H → EReal} {G K : Set H}
    (hf : HypoTendsto (fun i ↦ chartFn (L i) (p i) (T i)) g l)
    (hF : SetTendsto (fun i ↦ chartNull (N i) (p i) (T i)) G l) (hK : IsCompact K)
    (hN : ∀ i, θ₀ i ∈ N i) (h0 : ∀ i, L i (θ₀ i) = 0)
    (hout : ∀ᶠ i in l, ∀ θ ∉ p i '' (T i ∩ K), L i θ < 0) (hg : ∀ t, g t < ⊤)
    (hvis : ∀ c < ⨆ t ∈ G, g t,
      ∀ᶠ i in l, c < ⨆ t ∈ chartNull (N i) (p i) (T i), chartFn (L i) (p i) (T i) t) :
    Tendsto (fun i ↦ lrStat (L i) univ (N i)) l (𝓝 (lrStat g univ G)) := by
  rcases l.eq_or_neBot with rfl | _
  · exact tendsto_bot
  have hnull : Tendsto (fun i ↦ ⨆ θ ∈ N i, L i θ) l (𝓝 (⨆ t ∈ G, g t)) := by
    refine tendsto_order.mpr ⟨fun c hc ↦ ?_, fun c hc ↦ ?_⟩
    · filter_upwards [hvis c hc] with i hi
      exact hi.trans_le (biSup_chart_le _ _ _ _)
    · obtain ⟨d, hd, hdc⟩ := exists_between hc
      filter_upwards [hf.eventually_biSup_le hF hK hd, hout] with i hi ho
      rw [biSup_eq_chart (hN i) (h0 i) ho]
      exact hi.trans_lt hdc
  have hmodel : ∀ᶠ i in l, (⨆ θ ∈ (univ : Set (M i)), L i θ) ≤
      ⨆ t ∈ univ ∩ K, chartFn (L i) (p i) (T i) t := by
    filter_upwards [hout] with i ho
    rw [biSup_eq_chart (mem_univ _) (h0 i) ho]
    exact biSup_mono fun t ht ↦ ⟨mem_univ t, ht.2⟩
  have hfull : Tendsto (fun i ↦ ⨆ θ ∈ (univ : Set (M i)), L i θ) l
      (𝓝 (⨆ t ∈ (univ : Set H), g t)) := by
    refine tendsto_order.mpr ⟨fun c hc ↦ ?_, fun c hc ↦ ?_⟩
    · simp only [mem_univ, iSup_pos] at hc
      filter_upwards [hf.eventually_lt_iSup hc] with i hi
      refine hi.trans_le (iSup_le fun t ↦ ?_)
      by_cases ht : t ∈ T i
      · rw [chartFn_of_mem ht]
        exact le_biSup (L i) (mem_univ _)
      · simp [chartFn, ht]
    · obtain ⟨d, hd, hdc⟩ := exists_between hc
      filter_upwards [hf.eventually_biSup_le setTendsto_univ hK hd, hmodel] with i hi hm
      exact (hm.trans hi).trans_lt hdc
  have hlow : 0 ≤ ⨆ t ∈ G, g t :=
    ge_of_tendsto' hnull fun i ↦ h0 i ▸ le_biSup (L i) (hN i)
  have htop : (⨆ t ∈ G, g t) < ⊤ := by
    obtain ⟨c, hc⟩ := hf.exists_real_bound hg hK
    refine lt_of_le_of_lt ((biSup_mono (subset_univ G)).trans
      (le_of_tendsto hfull ?_)) (EReal.coe_lt_top c)
    filter_upwards [hc, hmodel] with i hi hm
    exact hm.trans (iSup₂_le fun t ht ↦ hi t ht.2)
  exact tendsto_lrStat_of_tendsto hfull hnull htop.ne
    (bot_lt_iff_ne_bot.mp (EReal.bot_lt_zero.trans_le hlow))

end Deterministic

section Coupled

variable {H : Type*} [TopologicalSpace H] [FirstCountableTopology H] {Ω : Type*}
  [MeasurableSpace Ω] {μ : Measure Ω} [IsProbabilityMeasure μ] {M : ℕ → Type*}
  {L : ∀ k, Ω → M k → EReal} {θ₀ : ∀ k, M k} {N : ∀ k, Set (M k)} {p : ∀ k, H → M k}
  {T : ℕ → Set H} {ℓ : Ω → H → EReal} {o : ℕ → H} {o' : H} {G : Set H}

/-- **Theorem 27 on one probability space**, for an arbitrary null `N k` that contains the truth.
The functions hypo-converge almost surely, and the values at fixed points converge in law.
The conclusion is convergence in probability. -/
theorem tendstoInMeasure_lrStat
    (hT : ∀ k, o k ∈ T k) (ho : ∀ k, p k (o k) = θ₀ k) (hlim : Tendsto o atTop (𝓝 o'))
    (h0 : ∀ k, ∀ᵐ ω ∂μ, L k ω (θ₀ k) = 0) (htop : ∀ᵐ ω ∂μ, ∀ t, ℓ ω t < ⊤)
    (hypo : ∀ᵐ ω ∂μ, HypoTendsto (fun k ↦ chartFn (L k ω) (p k) (T k)) (ℓ ω) atTop)
    (points : ∀ (t : ℕ → H) (s : H), (∀ k, t k ∈ T k) → Tendsto t atTop (𝓝 s) →
      TendstoInDistribution (fun k ω ↦ L k ω (p k (t k))) atTop (fun ω ↦ ℓ ω s) (fun _ ↦ μ) μ)
    (tight : ∀ δ : ℝ≥0∞, 0 < δ → ∃ K, IsCompact K ∧
      limsup (fun k ↦ μ {ω | ∃ θ ∉ p k '' (T k ∩ K), 0 ≤ L k ω θ}) atTop ≤ δ)
    (hN : ∀ k, θ₀ k ∈ N k) (hF : SetTendsto (fun k ↦ chartNull (N k) (p k) (T k)) G atTop)
    (hvis : Visible μ ℓ G) (hD : ∀ k, AEMeasurable (fun ω ↦ lrStat (L k ω) univ (N k)) μ) :
    AEMeasurable (fun ω ↦ lrStat (ℓ ω) univ G) μ ∧
      TendstoInMeasure μ (fun k ω ↦ squash (lrStat (L k ω) univ (N k))) atTop
        fun ω ↦ squash (lrStat (ℓ ω) univ G) := by
  classical
  have hoF (k : ℕ) : o k ∈ chartNull (N k) (p k) (T k) := ⟨hT k, by rw [ho]; exact hN k⟩
  have hoG : o' ∈ G := hF.mem_of_tendsto hlim (.of_forall hoF)
  -- a countable set with the truth and with the same supremum
  obtain ⟨F', hsub, hcount, hsup⟩ := hvis
  obtain ⟨t, ht⟩ := (hcount.insert o').exists_eq_range (insert_nonempty _ _)
  have htG (j : ℕ) : t j ∈ G := by
    have : t j ∈ insert o' F' := ht ▸ mem_range_self j
    exact insert_subset hoG hsub this
  have hsup' : ∀ᵐ ω ∂μ, (⨆ s ∈ range t, ℓ ω s) = ⨆ s ∈ G, ℓ ω s := by
    filter_upwards [hsup] with ω hω
    refine (biSup_mono (range_subset_iff.mpr htG)).antisymm ?_
    rw [← hω, ← ht]
    exact biSup_mono (subset_insert _ _)
  -- fixed points of the nulls that approach them
  have hex (j : ℕ) : ∃ u : ℕ → H, Tendsto u atTop (𝓝 (t j)) ∧
      ∀ k, u k ∈ chartNull (N k) (p k) (T k) := by
    obtain ⟨u, hu, hev⟩ := (setTendsto_iff_seq.mp hF).2 (t j) (htG j)
    refine ⟨fun k ↦ if u k ∈ chartNull (N k) (p k) (T k) then u k else o k, hu.congr' ?_,
      fun k ↦ ?_⟩
    · filter_upwards [hev] with k hk
      simp [hk]
    · by_cases hk : u k ∈ chartNull (N k) (p k) (T k)
      · simp [hk]
      · simpa [hk] using hoF k
  choose u hu huF using hex
  have hmeas (j : ℕ) : TendstoInMeasure μ (fun k ω ↦ esquash (L k ω (p k (u j k)))) atTop
      fun ω ↦ esquash (ℓ ω (t j)) := by
    refine tendstoInMeasure_of_eventually_lt ?_ (points (u j) (t j) (fun k ↦ (huF j k).1) (hu j))
    filter_upwards [hypo] with ω hω c hc
    filter_upwards [hω.eventually_lt (hu j) hc] with k hk
    rwa [chartFn_of_mem (huF j k).1] at hk
  -- the conclusion along a subsequence of every sequence that tends to infinity
  have key (ns : ℕ → ℕ) (hns : Tendsto ns atTop atTop) : ∃ ms : ℕ → ℕ, StrictMono ms ∧
      AEMeasurable (fun ω ↦ lrStat (ℓ ω) univ G) μ ∧
      TendstoInMeasure μ (fun k ω ↦ squash (lrStat (L (ns (ms k)) ω) univ (N (ns (ms k))))) atTop
        fun ω ↦ squash (lrStat (ℓ ω) univ G) := by
    obtain ⟨ms, hms, hae⟩ := exists_subseq_forall_tendsto_ae fun j ↦ (hmeas j).comp hns
    have hκ : Tendsto (fun k ↦ ns (ms k)) atTop atTop := hns.comp hms.tendsto_atTop
    refine ⟨ms, hms, aemeasurable_and_tendsto_of_exceptional (fun k ↦ hD _) fun δ hδ ↦ ?_⟩
    have hm : min δ 1 ≠ 0 := (lt_min hδ one_pos).ne'
    obtain ⟨K, hK, hKδ⟩ := tight (min δ 1 / 2) (ENNReal.half_pos hm)
    refine ⟨fun k ↦ {ω | ∃ θ ∉ p (ns (ms k)) '' (T (ns (ms k)) ∩ K), 0 ≤ L (ns (ms k)) ω θ},
      ?_, ?_⟩
    · have hlt : min δ 1 / 2 < min δ 1 := ENNReal.half_lt_self hm
        (ne_top_of_le_ne_top ENNReal.one_ne_top (min_le_right _ _))
      refine (hκ.eventually (eventually_lt_of_limsup_lt (hKδ.trans_lt hlt)
        (by isBoundedDefault))).mono fun k hk ↦ hk.le.trans (min_le_left _ _)
    obtain ⟨r, hr, hinv⟩ := exists_continuous_esquash_inv
    filter_upwards [hae, hypo, hsup', htop, ae_all_iff.mpr h0] with ω hω hhypo hs ht0 h00
    set l : Filter ℕ := atTop ⊓ 𝓟 {n | ω ∉
      {ω | ∃ θ ∉ p (ns (ms n)) '' (T (ns (ms n)) ∩ K), 0 ≤ L (ns (ms n)) ω θ}}
    have hl : l ≤ atTop := inf_le_left
    refine tendsto_lrStat_of_hypo (θ₀ := fun k ↦ θ₀ (ns (ms k)))
      (hhypo.comp (hκ.mono_left hl)) (hF.comp (hκ.mono_left hl)) hK (fun _ ↦ hN _)
      (fun _ ↦ h00 _) ?_ ht0 fun c hc ↦ ?_
    · refine eventually_inf_principal.mpr (.of_forall fun k hk θ hθ ↦ ?_)
      by_contra hn
      exact hk ⟨θ, hθ, not_lt.mp hn⟩
    · refine eventually_lt_biSup_of_visible hs (fun s hs' ↦ ?_) hc
      obtain ⟨j, rfl⟩ := hs'
      refine ⟨fun k ↦ u j (ns (ms k)), .of_forall fun k ↦ huF j _, fun d hd ↦ ?_⟩
      have hj := (hr.tendsto _).comp ((hω j).mono_left hl)
      rw [hinv] at hj
      filter_upwards [hj.eventually_const_lt hd] with k hk
      rw [chartFn_of_mem (huF j _).1]
      simpa only [Function.comp_apply, hinv] using hk
  refine ⟨(key id tendsto_id).choose_spec.2.1, fun ε hε ↦ ?_⟩
  refine tendsto_of_subseq_tendsto fun ns hns ↦ ?_
  obtain ⟨ms, -, -, hconv⟩ := key ns hns
  exact ⟨ms, hconv ε hε⟩

end Coupled

section Law

/-- Convergence in law depends on the laws only. -/
theorem tendstoInDistribution_of_map_eq {E Ω₁ : Type*} [TopologicalSpace E] [MeasurableSpace E]
    [OpensMeasurableSpace E] [MeasurableSpace Ω₁] {μ : Measure Ω₁} [IsProbabilityMeasure μ]
    {Ω Ω₂ : ℕ → Type*} [∀ k, MeasurableSpace (Ω k)] [∀ k, MeasurableSpace (Ω₂ k)]
    {P : ∀ k, Measure (Ω k)} [∀ k, IsProbabilityMeasure (P k)]
    {P₂ : ∀ k, Measure (Ω₂ k)} [∀ k, IsProbabilityMeasure (P₂ k)]
    {Y : ∀ k, Ω k → E} {Y₂ : ∀ k, Ω₂ k → E} {Z : Ω₁ → E}
    (h : TendstoInDistribution Y atTop Z P μ) (hm : ∀ k, AEMeasurable (Y₂ k) (P₂ k))
    (he : ∀ k, (P₂ k).map (Y₂ k) = (P k).map (Y k)) :
    TendstoInDistribution Y₂ atTop Z P₂ μ :=
  ⟨hm, h.aemeasurable_limit, h.tendsto.congr fun k ↦ Subtype.ext (he k).symm⟩

/-- Convergence in law passes to subsequences. -/
theorem tendstoInDistribution_subseq {E Ω₁ : Type*} [TopologicalSpace E] [MeasurableSpace E]
    [OpensMeasurableSpace E] [MeasurableSpace Ω₁] {μ : Measure Ω₁} [IsProbabilityMeasure μ]
    {Ω : ℕ → Type*} [∀ k, MeasurableSpace (Ω k)]
    {P : ∀ k, Measure (Ω k)} [∀ k, IsProbabilityMeasure (P k)]
    {Y : ∀ k, Ω k → E} {Z : Ω₁ → E} (h : TendstoInDistribution Y atTop Z P μ) {χ : ℕ → ℕ}
    (hχ : StrictMono χ) :
    TendstoInDistribution (fun k ↦ Y (χ k)) atTop Z (fun k ↦ P (χ k)) μ :=
  ⟨fun k ↦ h.forall_aemeasurable (χ k), h.aemeasurable_limit, h.tendsto.comp hχ.tendsto_atTop⟩

variable {H : Type*} [TopologicalSpace H] {Ω : ℕ → Type*} [∀ k, MeasurableSpace (Ω k)]
  {P : ∀ k, Measure (Ω k)} [∀ k, IsProbabilityMeasure (P k)] {M : ℕ → Type*}
  {L : ∀ k, Ω k → M k → EReal} {θ₀ : ∀ k, M k} {T : ℕ → Set H} {p : ∀ k, H → M k}
  {o : ℕ → H} {o' : H} {Ω' : Type*} [MeasurableSpace Ω'] {μ : Measure Ω'}
  [IsProbabilityMeasure μ] {ℓ : Ω' → H → EReal}

/-- **Conditions (H1) to (H3) of Theorem 27.** `L k ω θ` is the log likelihood ratio of the
member `θ` against the truth `θ₀ k`, in a chart `p k` on `T k`, and `ℓ` is its limit on a
probability space `(Ω', μ)`. No function of interest occurs.

* `hypo` is (H1) in the form of a coupling: maps `X k : Ω' → Ω k` that preserve the measures,
  such that the functions hypo-converge almost surely.
* `points` is (H2), convergence in law at fixed points.
* `tight` is (H3). The members without a parameter in `K`, in the chart or not, have
  negative log likelihood ratio with probability close to one. -/
structure FamilyLimit (P : ∀ k, Measure (Ω k)) [∀ k, IsProbabilityMeasure (P k)]
    (L : ∀ k, Ω k → M k → EReal) (θ₀ : ∀ k, M k) (T : ℕ → Set H) (p : ∀ k, H → M k)
    (o : ℕ → H) (o' : H) (μ : Measure Ω') [IsProbabilityMeasure μ] (ℓ : Ω' → H → EReal) :
    Prop where
  truth_mem : ∀ k, o k ∈ T k
  chart_truth : ∀ k, p k (o k) = θ₀ k
  truth_tendsto : Tendsto o atTop (𝓝 o')
  self : ∀ k, ∀ᵐ ω ∂P k, L k ω (θ₀ k) = 0
  measurable : ∀ k, ∀ t ∈ T k, AEMeasurable (fun ω ↦ L k ω (p k t)) (P k)
  lt_top : ∀ᵐ ω ∂μ, ∀ t, ℓ ω t < ⊤
  hypo : ∃ X : ∀ k, Ω' → Ω k, (∀ k, MeasurePreserving (X k) μ (P k)) ∧
    ∀ᵐ ω ∂μ, HypoTendsto (fun k ↦ chartFn (L k (X k ω)) (p k) (T k)) (ℓ ω) atTop
  points : ∀ (t : ℕ → H) (s : H), (∀ k, t k ∈ T k) → Tendsto t atTop (𝓝 s) →
    TendstoInDistribution (fun k ω ↦ L k ω (p k (t k))) atTop (fun ω ↦ ℓ ω s) P μ
  tight : ∀ δ : ℝ≥0∞, 0 < δ → ∃ K, IsCompact K ∧
    limsup (fun k ↦ P k {ω | ∃ θ ∉ p k '' (T k ∩ K), 0 ≤ L k ω θ}) atTop ≤ δ

variable [FirstCountableTopology H]

/-- The conditions pass to subsequences. For (H2) this needs an argument: a point can be a
limit of points of `T k` along the subsequence only, and then `ℓ` is `-∞` there. -/
theorem FamilyLimit.subseq (h : FamilyLimit P L θ₀ T p o o' μ ℓ) {χ : ℕ → ℕ}
    (hχ : StrictMono χ) :
    FamilyLimit (fun k ↦ P (χ k)) (fun k ↦ L (χ k)) (fun k ↦ θ₀ (χ k)) (fun k ↦ T (χ k))
      (fun k ↦ p (χ k)) (fun k ↦ o (χ k)) o' μ ℓ where
  truth_mem k := h.truth_mem _
  chart_truth k := h.chart_truth _
  truth_tendsto := h.truth_tendsto.comp hχ.tendsto_atTop
  self k := h.self _
  measurable k := h.measurable _
  lt_top := h.lt_top
  hypo := by
    obtain ⟨X, hX, hypo⟩ := h.hypo
    exact ⟨fun k ↦ X (χ k), fun k ↦ hX _, hypo.mono fun ω hω ↦ hω.comp hχ.tendsto_atTop⟩
  tight δ hδ := by
    obtain ⟨K, hK, hl⟩ := h.tight δ hδ
    exact ⟨K, hK, (limsup_le_limsup_of_le (f := map χ atTop) hχ.tendsto_atTop).trans hl⟩
  points t s ht hs := by
    classical
    by_cases hv : ∃ v : ℕ → H, Tendsto v atTop (𝓝 s) ∧ ∀ n, v n ∈ T n
    · obtain ⟨v, hv, hvT⟩ := hv
      obtain ⟨u, hu, huχ, hu'⟩ := exists_extend_seq hχ hv hs
      have huT (n : ℕ) : u n ∈ T n := by
        by_cases he : ∃ k, χ k = n
        · obtain ⟨k, rfl⟩ := he
          exact huχ k ▸ ht k
        · exact hu' n (not_exists.mp he) ▸ hvT n
      simpa only [huχ] using tendstoInDistribution_subseq (h.points u s huT hu) hχ
    · have hfar : ∃ V ∈ 𝓝 s, ∃ᶠ n in atTop, ∀ x ∈ V, x ∉ T n := by
        by_contra hn
        refine hv ?_
        push Not at hn
        obtain ⟨u, hu, huT⟩ := exists_seq_of_eventually_nhds (t := s)
          (Q := fun _ n x ↦ x ∈ T n) (fun _ ↦ antitone_const) fun _ V hV ↦ hn V hV
        refine ⟨fun n ↦ if u n ∈ T n then u n else o n, hu.congr' ?_, fun n ↦ ?_⟩
        · filter_upwards [huT 0] with n hn
          simp [hn]
        · by_cases hn : u n ∈ T n
          · simp [hn]
          · simpa [hn] using h.truth_mem n
      obtain ⟨V, hV, hfar⟩ := hfar
      obtain ⟨X, hX, hypo⟩ := h.hypo
      have hbot : ∀ᵐ ω ∂μ, ℓ ω s = ⊥ := by
        filter_upwards [hypo] with ω hω
        by_contra hne
        obtain ⟨n, hn, x, hx, hlt⟩ :=
          (hfar.and_eventually (hω.lower s ⊥ (bot_lt_iff_ne_bot.mpr hne) V hV)).exists
        simp [chartFn, hn x hx] at hlt
      have hm k := (h.measurable (χ k) (t k) (ht k))
      have hc := tendstoInDistribution_of_ae_tendsto (μ' := μ) (l := atTop)
        (X := fun k ω ↦ L (χ k) (X (χ k) ω) (p (χ k) (t k))) (Z := fun ω ↦ ℓ ω s)
        (fun k ↦ (hm k).comp_quasiMeasurePreserving (hX _).quasiMeasurePreserving)
        ((aemeasurable_const (b := (⊥ : EReal))).congr (hbot.mono fun _ h ↦ h.symm)) (by
          filter_upwards [hypo, hbot] with ω hω hb
          rw [hb]
          refine tendsto_order.mpr ⟨fun a ha ↦ absurd ha not_lt_bot, fun a ha ↦ ?_⟩
          filter_upwards [(hω.comp hχ.tendsto_atTop).eventually_lt hs (hb ▸ ha)] with k hk
          rwa [chartFn_of_mem (ht k)] at hk)
      refine tendstoInDistribution_of_map_eq hc hm fun k ↦ ?_
      rw [← (hX (χ k)).map_eq]
      exact AEMeasurable.map_map_of_aemeasurable ((hX (χ k)).map_eq ▸ hm k)
        (hX (χ k)).aemeasurable

/-- **Theorem 27 for an arbitrary null** `N k` that contains the truth, in place of the level set
of a function. -/
theorem FamilyLimit.tendstoInDistribution_lrStat (h : FamilyLimit P L θ₀ T p o o' μ ℓ)
    {N : ∀ k, Set (M k)} (hN : ∀ k, θ₀ k ∈ N k) {F : Set H}
    (hF : SetTendsto (fun k ↦ chartNull (N k) (p k) (T k)) F atTop) (hvis : Visible μ ℓ F)
    (hD : ∀ k, AEMeasurable (fun ω ↦ lrStat (L k ω) univ (N k)) (P k)) :
    o' ∈ F ∧ TendstoInDistribution (fun k ω ↦ lrStat (L k ω) univ (N k)) atTop
      (fun ω ↦ lrStat (ℓ ω) univ F) P μ := by
  refine ⟨hF.mem_of_tendsto h.truth_tendsto (.of_forall fun k ↦
    ⟨h.truth_mem k, by rw [h.chart_truth]; exact hN k⟩), ?_⟩
  obtain ⟨X, hX, hypo⟩ := h.hypo
  have hmap {E : Type} [MeasurableSpace E] {k : ℕ} {Y : Ω k → E} (hY : AEMeasurable Y (P k)) :
      μ.map (fun ω ↦ Y (X k ω)) = (P k).map Y := by
    rw [← (hX k).map_eq]
    exact (AEMeasurable.map_map_of_aemeasurable ((hX k).map_eq ▸ hY) (hX k).aemeasurable).symm
  have hDX k := (hD k).comp_quasiMeasurePreserving (hX k).quasiMeasurePreserving
  have hpoints (t : ℕ → H) (s : H) (ht : ∀ k, t k ∈ T k) (hs : Tendsto t atTop (𝓝 s)) :
      TendstoInDistribution (fun k ω ↦ L k (X k ω) (p k (t k))) atTop (fun ω ↦ ℓ ω s)
        (fun _ ↦ μ) μ := by
    have hm k := h.measurable k (t k) (ht k)
    exact tendstoInDistribution_of_map_eq (h.points t s ht hs)
      (fun k ↦ (hm k).comp_quasiMeasurePreserving (hX k).quasiMeasurePreserving)
      fun k ↦ hmap (hm k)
  have htight (δ : ℝ≥0∞) (hδ : 0 < δ) : ∃ K, IsCompact K ∧
      limsup (fun k ↦ μ {ω | ∃ θ ∉ p k '' (T k ∩ K), 0 ≤ L k (X k ω) θ}) atTop ≤ δ := by
    obtain ⟨K, hK, hl⟩ := h.tight δ hδ
    refine ⟨K, hK, (limsup_le_limsup (.of_forall fun k ↦ ?_)).trans hl⟩
    let E := {ω | ∃ θ ∉ p k '' (T k ∩ K), 0 ≤ L k ω θ}
    calc μ (X k ⁻¹' E) ≤ μ (X k ⁻¹' toMeasurable (P k) E) :=
          measure_mono (preimage_mono (subset_toMeasurable _ _))
      _ = P k E := by
          rw [(hX k).measure_preimage (measurableSet_toMeasurable _ _).nullMeasurableSet,
            measure_toMeasurable]
  have hconv := (tendstoInMeasure_lrStat h.truth_mem h.chart_truth h.truth_tendsto
    (fun k ↦ (hX k).quasiMeasurePreserving.ae (h.self k)) h.lt_top hypo hpoints htight hN hF
    hvis hDX).2
  have hl := (hconv.tendstoInDistribution fun k ↦
    continuous_squash.measurable.comp_aemeasurable (hDX k)).continuous_comp continuous_unsquash
  simp only [Function.comp_def, unsquash_squash] at hl
  exact tendstoInDistribution_of_map_eq hl hD fun k ↦ (hmap (hD k)).symm

/-- **Theorem 27.** Let (H1) to (H3) hold, let `φ k` be any functions on the models, and let the
level sets of `φ k` through the truth converge to `F` along a subsequence `χ`. Then the limit
truth is in `F`. If `F` is visible, the likelihood ratio statistic for `φ k` converges in law along
the subsequence to the statistic of the limit for the null `F`, and this is at most the statistic
for the single point `o'`. The statistic for `φ k` has to be measurable, `φ k` itself not. -/
theorem FamilyLimit.tendstoInDistribution_fiber (h : FamilyLimit P L θ₀ T p o o' μ ℓ)
    {Φ : ℕ → Type*} (φ : ∀ k, M k → Φ k) {χ : ℕ → ℕ} (hχ : StrictMono χ) {F : Set H}
    (hF : SetTendsto (fun k ↦ {t ∈ T (χ k) | φ (χ k) (p (χ k) t) = φ (χ k) (θ₀ (χ k))}) F atTop)
    (hvis : Visible μ ℓ F)
    (hD : ∀ k, AEMeasurable (fun ω ↦ lrStat (L k ω) univ {θ | φ k θ = φ k (θ₀ k)}) (P k)) :
    o' ∈ F ∧
    TendstoInDistribution
      (fun k ω ↦ lrStat (L (χ k) ω) univ {θ | φ (χ k) θ = φ (χ k) (θ₀ (χ k))}) atTop
      (fun ω ↦ lrStat (ℓ ω) univ F) (fun k ↦ P (χ k)) μ ∧
    ∀ ω, lrStat (ℓ ω) univ F ≤ lrStat (ℓ ω) univ {o'} := by
  obtain ⟨h1, h2⟩ := (h.subseq hχ).tendstoInDistribution_lrStat
    (N := fun k ↦ {θ | φ (χ k) θ = φ (χ k) (θ₀ (χ k))}) (fun _ ↦ rfl) hF hvis fun k ↦ hD (χ k)
  exact ⟨h1, h2, fun ω ↦ lrStat_anti_null (singleton_subset_iff.mpr h1) (subset_univ _)⟩

end Law

end Asymptotics.Uniform

end
