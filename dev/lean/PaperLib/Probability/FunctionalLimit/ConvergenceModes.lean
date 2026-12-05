module

public import Mathlib.MeasureTheory.Function.ConvergenceInDistribution
public import Mathlib.Topology.ContinuousMap.CompactlySupported

import Mathlib.MeasureTheory.Integral.RieszMarkovKakutani.Real
import Mathlib.MeasureTheory.Measure.LevyProkhorovMetric
import Mathlib.MeasureTheory.Measure.Prokhorov
import Mathlib.Topology.UrysohnsLemma

/-!
# Modes of Convergence, Tightness, Vague Convergence, and Portmanteau Equivalences

This module develops the web of relationships among almost-sure convergence, convergence in
probability (`MeasureTheory.TendstoInMeasure`), convergence in distribution
(`MeasureTheory.TendstoInDistribution`), vague convergence (`MeasureTheory.TendstoVaguely`), and
tightness (`MeasureTheory.IsTightMeasureSet`) for almost-everywhere measurable random variables
taking values in a metric space and in a $\sigma$-compact locally compact metric space:

1. **Vague convergence (`MeasureTheory.TendstoVaguely`)**: convergence of integrals against all
   compactly supported continuous test functions $f \in C_c(E, \mathbb{R})$ for measures finite on
   compact sets (`IsFiniteMeasureOnCompacts`), with filter functoriality, compatibility with weak
   convergence of probability measures, and concrete positive and negative `[Nontrivial]` witnesses
   on `ℝ`.
2. **Portmanteau characterizations for `TendstoInDistribution`**: open-set `liminf` and closed-set
   `limsup` equivalences along any countably generated filter on a Borel metric space for
   `AEMeasurable` random variables, and the equivalence between convergence in probability and
   convergence in distribution when the limit is almost surely constant.
3. **Vague–weak equivalence and tightness on $\sigma$-compact locally compact metric spaces**:
   - Weak convergence of probability measures (and `TendstoInDistribution`) along an **arbitrary**
     filter coincides with vague convergence of the laws (via direct Urysohn cutoff approximation).
   - Any sequence converging in distribution has tight laws.
   - Prokhorov sequential compactness extracts a subsequence converging in distribution from any
     tight sequence of `AEMeasurable` random variables.
   - Tightness together with vague convergence to a Borel measure `ν` proves that `ν` is a
     probability measure and equals the weak limit (via Riesz–Markov uniqueness); conversely,
     whenever the target space is non-compact, a deterministic escaping sequence is not tight,
     converges vaguely to the zero measure, and admits no subsequence converging in distribution.
4. **Unified summary**: `MeasureTheory.modes_of_convergence_and_tightness` packages all nine
   classical implications and equivalences on Mathlib's canonical carriers.

## Main declarations

* `MeasureTheory.TendstoVaguely`, `MeasureTheory.tendstoVaguely_def`,
  `MeasureTheory.tendstoVaguely_iff`, `MeasureTheory.tendstoVaguely_const`,
  `MeasureTheory.TendstoVaguely.comp_tendsto`, `MeasureTheory.TendstoVaguely.mono_left`,
  `MeasureTheory.TendstoVaguely.of_tendsto_probabilityMeasure`: vague convergence of locally
  compactly finite measures against compactly supported continuous functions.
* `MeasureTheory.exists_nontrivial_tendstoVaguely_witness`,
  `MeasureTheory.exists_nontrivial_not_tendstoVaguely_witness`: concrete positive and negative
  `[Nontrivial]` witnesses for `TendstoVaguely`.
* `MeasureTheory.tendstoInDistribution_iff_forall_isOpen_le_liminf`,
  `MeasureTheory.tendstoInDistribution_iff_forall_isClosed_limsup_le`: Portmanteau open-set and
  closed-set equivalences for `TendstoInDistribution`.
* `MeasureTheory.tendstoInMeasure_iff_tendstoInDistribution_of_ae_const`: equivalence of
  convergence in probability and convergence in distribution for an almost-surely constant limit.
* `MeasureTheory.tendsto_probabilityMeasure_iff_tendstoVaguely`,
  `MeasureTheory.tendstoInDistribution_iff_tendstoVaguely_map`: arbitrary-filter equivalence of
  weak and vague convergence for probability measures on $\sigma$-compact locally compact metric
  spaces.
* `MeasureTheory.TendstoInDistribution.isTightMeasureSet_range_map`,
  `MeasureTheory.exists_subseq_tendstoInDistribution_of_isTightMeasureSet`: tightness of
  convergent sequences and Prokhorov sequential compactness for `AEMeasurable` random variables.
* `MeasureTheory.tendstoInDistribution_of_isTightMeasureSet_of_tendstoVaguely`,
  `MeasureTheory.exists_tendstoVaguely_zero_not_tendstoInDistribution_of_not_compactSpace`:
  tightness plus vague convergence identifies the vague limit as a probability measure and weak
  limit, and failure of tightness and subsequence mass conservation on every non-compact
  $\sigma$-compact locally compact metric space.
* `MeasureTheory.modes_of_convergence_and_tightness`: unified nine-part summary of the modes of
  convergence and tightness equivalences.
-/

public section

open Filter MeasureTheory Set TopologicalSpace
open scoped CompactlySupported ENNReal NNReal Topology

namespace MeasureTheory

/-! ### Vague convergence of measures -/

section Vague

variable {ι κ E : Type*} [MeasurableSpace E] [TopologicalSpace E]

/-- A family of measures `μs` converges vaguely along a filter `l` to a measure `μ` if `μ` is finite
on compact sets, `μs i` is eventually finite on compact sets along `l`, and the integrals against
every compactly supported continuous real-valued function converge along `l`. -/
def TendstoVaguely (μs : ι → Measure E) (l : Filter ι) (μ : Measure E) : Prop :=
  IsFiniteMeasureOnCompacts μ ∧ (∀ᶠ i in l, IsFiniteMeasureOnCompacts (μs i)) ∧
    ∀ f : C_c(E, ℝ), Tendsto (fun i ↦ ∫ x, f x ∂μs i) l (𝓝 (∫ x, f x ∂μ))

/-- Definitional unfolding of `TendstoVaguely`. -/
theorem tendstoVaguely_def {μs : ι → Measure E} {l : Filter ι} {μ : Measure E} :
    TendstoVaguely μs l μ =
      (IsFiniteMeasureOnCompacts μ ∧ (∀ᶠ i in l, IsFiniteMeasureOnCompacts (μs i)) ∧
        ∀ f : C_c(E, ℝ), Tendsto (fun i ↦ ∫ x, f x ∂μs i) l (𝓝 (∫ x, f x ∂μ))) := by
  rfl

/-- `simp` / `grind` characterization of `TendstoVaguely`. -/
@[simp, grind =]
theorem tendstoVaguely_iff {μs : ι → Measure E} {l : Filter ι} {μ : Measure E} :
    TendstoVaguely μs l μ ↔
      IsFiniteMeasureOnCompacts μ ∧ (∀ᶠ i in l, IsFiniteMeasureOnCompacts (μs i)) ∧
        ∀ f : C_c(E, ℝ), Tendsto (fun i ↦ ∫ x, f x ∂μs i) l (𝓝 (∫ x, f x ∂μ)) := by
  rfl

/-- Any constant family of a measure finite on compact sets converges vaguely to itself along any
filter. -/
theorem tendstoVaguely_const (μ : Measure E) [IsFiniteMeasureOnCompacts μ] (l : Filter ι) :
    TendstoVaguely (fun _ ↦ μ) l μ :=
  ⟨inferInstance, Eventually.of_forall fun _ ↦ inferInstance, fun _ ↦ tendsto_const_nhds⟩

/-- Vague convergence is preserved under precomposition with a map tending to the base filter. -/
theorem TendstoVaguely.comp_tendsto {μs : ι → Measure E} {l : Filter ι} {l' : Filter κ}
    {μ : Measure E} {u : κ → ι} (h : TendstoVaguely μs l μ) (hu : Tendsto u l' l) :
    TendstoVaguely (fun k ↦ μs (u k)) l' μ :=
  ⟨h.1, hu.eventually h.2.1, fun f ↦ (h.2.2 f).comp hu⟩

/-- Vague convergence is antitone in the filter argument. -/
theorem TendstoVaguely.mono_left {μs : ι → Measure E} {l₁ l₂ : Filter ι} {μ : Measure E}
    (h : TendstoVaguely μs l₂ μ) (hl : l₁ ≤ l₂) : TendstoVaguely μs l₁ μ :=
  h.comp_tendsto (tendsto_id'.2 hl)

/-- Weak convergence of probability measures implies vague convergence of the underlying measures.
-/
theorem TendstoVaguely.of_tendsto_probabilityMeasure [OpensMeasurableSpace E]
    {μs : ι → ProbabilityMeasure E} {l : Filter ι} {μ : ProbabilityMeasure E}
    (h : Tendsto μs l (𝓝 μ)) :
    TendstoVaguely (fun i ↦ (μs i : Measure E)) l (μ : Measure E) :=
  ⟨inferInstance, Eventually.of_forall fun _ ↦ inferInstance,
    fun f ↦ (ProbabilityMeasure.tendsto_iff_forall_integral_tendsto.mp h)
      f.toBoundedContinuousFunction⟩

/-- Concrete `[Nontrivial]` positive witness for `TendstoVaguely`: a constant Dirac sequence on `ℝ`
converges vaguely to itself. -/
theorem exists_nontrivial_tendstoVaguely_witness :
    ∃ (E : Type) (_ : MeasurableSpace E) (_ : TopologicalSpace E) (_ : Nontrivial E)
      (μs : ℕ → Measure E) (μ : Measure E), TendstoVaguely μs atTop μ :=
  ⟨ℝ, inferInstance, inferInstance, inferInstance,
    fun _ ↦ Measure.dirac 0, Measure.dirac 0, tendstoVaguely_const _ _⟩

/-- Concrete `[Nontrivial]` negative witness for `TendstoVaguely`: the sequence alternating between
`δ₀` and `δ₁` on `ℝ` does not converge vaguely to `δ₀`. -/
theorem exists_nontrivial_not_tendstoVaguely_witness :
    ∃ (E : Type) (_ : MeasurableSpace E) (_ : TopologicalSpace E) (_ : Nontrivial E)
      (μs : ℕ → Measure E) (μ : Measure E), ¬ TendstoVaguely μs atTop μ := by
  let μs : ℕ → Measure ℝ := fun n ↦ if Even n then Measure.dirac 0 else Measure.dirac 1
  refine ⟨ℝ, inferInstance, inferInstance, inferInstance, μs, Measure.dirac 0, fun h ↦ ?_⟩
  obtain ⟨g, hg0, hg_comp, hgU, -⟩ := exists_continuousMap_one_of_isCompact_subset_isOpen
    (isCompact_singleton (x := (0 : ℝ))) (isOpen_Ioo (a := (-1 : ℝ) / 2) (b := 1 / 2))
    (fun x hx ↦ by rw [mem_singleton_iff.mp hx]; norm_num)
  let f : C_c(ℝ, ℝ) := ⟨g, hg_comp⟩
  have hf0 : f 0 = 1 := hg0 rfl
  have hf1 : f 1 = 0 := image_eq_zero_of_notMem_tsupport fun hmem ↦ by
    have hlt := (hgU hmem).2
    norm_num at hlt
  have hlim := h.2.2 f
  have hodd_tend : Tendsto (fun k : ℕ ↦ 2 * k + 1) atTop atTop :=
    StrictMono.tendsto_atTop fun a b hab ↦ by omega
  have h_odd :
      Tendsto (fun k : ℕ ↦ ∫ x, f x ∂μs (2 * k + 1)) atTop (𝓝 (∫ x, f x ∂Measure.dirac 0)) :=
    hlim.comp hodd_tend
  have h_const0 : Tendsto (fun k : ℕ ↦ ∫ x, f x ∂μs (2 * k + 1)) atTop (𝓝 (0 : ℝ)) := by
    refine tendsto_const_nhds.congr fun k ↦ ?_
    have hne : ¬ Even (2 * k + 1) := Nat.not_even_iff_odd.mpr ⟨k, rfl⟩
    simp [μs, hne, integral_dirac, hf1]
  have hEq := tendsto_nhds_unique h_const0 h_odd
  simp [integral_dirac, hf0] at hEq

end Vague

/-! ### Portmanteau equivalences and constant-limit convergence in probability -/

section Portmanteau

variable {ι Ω R : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  [MetricSpace R] [MeasurableSpace R] [BorelSpace R]

/-- **Portmanteau open-set characterization** of `TendstoInDistribution`: along any countably
generated filter, a family of a.e. measurable random variables converges in distribution iff the
limit law of every open set is bounded above by the `liminf` of the preimage probabilities. -/
theorem tendstoInDistribution_iff_forall_isOpen_le_liminf {l : Filter ι} [l.IsCountablyGenerated]
    {Xn : ι → Ω → R} {X : Ω → R} (hXn : ∀ i, AEMeasurable (Xn i) P) (hX : AEMeasurable X P) :
    TendstoInDistribution Xn l X (fun _ ↦ P) P ↔
      ∀ U : Set R, IsOpen U →
        P {ω | X ω ∈ U} ≤ l.liminf (fun i ↦ P {ω | Xn i ω ∈ U}) := by
  have hmap_X (U : Set R) (hU : MeasurableSet U) : P.map X U = P {ω | X ω ∈ U} :=
    Measure.map_apply_of_aemeasurable hX hU
  have hmap_Xn (i : ι) (U : Set R) (hU : MeasurableSet U) : P.map (Xn i) U = P {ω | Xn i ω ∈ U} :=
    Measure.map_apply_of_aemeasurable (hXn i) hU
  constructor
  · intro h U hU
    have h1 := ProbabilityMeasure.le_liminf_measure_open_of_tendsto h.tendsto hU
    simpa only [ProbabilityMeasure.coe_mk, hmap_X U hU.measurableSet,
      fun i ↦ hmap_Xn i U hU.measurableSet] using h1
  · intro h
    refine ⟨hXn, hX, ?_⟩
    refine tendsto_of_forall_isOpen_le_liminf' fun U hU ↦ ?_
    simpa only [ProbabilityMeasure.coe_mk, hmap_X U hU.measurableSet,
      fun i ↦ hmap_Xn i U hU.measurableSet] using h U hU

/-- **Portmanteau closed-set characterization** of `TendstoInDistribution`: along any countably
generated filter, a family of a.e. measurable random variables converges in distribution iff the
`limsup` of the preimage probabilities of every closed set is bounded above by its limit law. -/
theorem tendstoInDistribution_iff_forall_isClosed_limsup_le {l : Filter ι} [l.IsCountablyGenerated]
    {Xn : ι → Ω → R} {X : Ω → R} (hXn : ∀ i, AEMeasurable (Xn i) P) (hX : AEMeasurable X P) :
    TendstoInDistribution Xn l X (fun _ ↦ P) P ↔
      ∀ K : Set R, IsClosed K →
        l.limsup (fun i ↦ P {ω | Xn i ω ∈ K}) ≤ P {ω | X ω ∈ K} := by
  have hmap_X (K : Set R) (hK : MeasurableSet K) : P.map X K = P {ω | X ω ∈ K} :=
    Measure.map_apply_of_aemeasurable hX hK
  have hmap_Xn (i : ι) (K : Set R) (hK : MeasurableSet K) : P.map (Xn i) K = P {ω | Xn i ω ∈ K} :=
    Measure.map_apply_of_aemeasurable (hXn i) hK
  constructor
  · intro h K hK
    have h1 := ProbabilityMeasure.limsup_measure_closed_le_of_tendsto h.tendsto hK
    simpa only [ProbabilityMeasure.coe_mk, hmap_X K hK.measurableSet,
      fun i ↦ hmap_Xn i K hK.measurableSet] using h1
  · intro h
    refine ⟨hXn, hX, ?_⟩
    refine tendsto_of_forall_isClosed_limsup_le' fun K hK ↦ ?_
    simpa only [ProbabilityMeasure.coe_mk, hmap_X K hK.measurableSet,
      fun i ↦ hmap_Xn i K hK.measurableSet] using h K hK

/-- When the limit random variable `X` is almost surely constant, convergence in probability is
equivalent to convergence in distribution along any countably generated filter. -/
theorem tendstoInMeasure_iff_tendstoInDistribution_of_ae_const {l : Filter ι}
    [l.IsCountablyGenerated] {Xn : ι → Ω → R} {X : Ω → R}
    (hXn : ∀ i, AEMeasurable (Xn i) P)
    (hconst : ∃ c : R, X =ᵐ[P] Function.const Ω c) :
    TendstoInMeasure P Xn l X ↔ TendstoInDistribution Xn l X (fun _ ↦ P) P := by
  obtain ⟨c, hc⟩ := hconst
  have hX : AEMeasurable X P := aemeasurable_const.congr hc.symm
  rcases l.eq_or_neBot with rfl | _
  · exact ⟨fun _ ↦ ⟨hXn, hX, tendsto_bot⟩, fun _ _ _ ↦ tendsto_bot⟩
  refine ⟨fun h ↦ h.tendstoInDistribution hXn, fun h ↦ ?_⟩
  have h_const : TendstoInMeasure P Xn l (Function.const Ω c) := by
    intro ε hε
    let r : ℝ := if ε = ⊤ then 1 else ε.toReal
    have hr_pos : 0 < r := by
      dsimp only [r]
      split_ifs with htop
      · exact one_pos
      · exact ENNReal.toReal_pos hε.ne' htop
    have hr_le : ENNReal.ofReal r ≤ ε := by
      dsimp only [r]
      split_ifs with htop
      · simp [htop]
      · rw [ENNReal.ofReal_toReal htop]
    let K : Set R := (Metric.ball c r)ᶜ
    have hK_closed : IsClosed K := Metric.isOpen_ball.isClosed_compl
    have h_limsup := (tendstoInDistribution_iff_forall_isClosed_limsup_le hXn hX).mp h K hK_closed
    have hPK : P {ω | X ω ∈ K} = 0 := by
      refine measure_mono_null (t := {ω | ¬ X ω = Function.const Ω c ω})
        (fun ω hω hEq ↦ ?_) (ae_iff.mp hc)
      simp only [mem_ofPred_eq, K, mem_compl_iff, Metric.mem_ball, not_lt] at hω
      simp only [Function.const_apply] at hEq
      linarith [dist_self c, hEq ▸ hω]
    rw [hPK] at h_limsup
    have hK_tendsto : Tendsto (fun i ↦ P {ω | Xn i ω ∈ K}) l (𝓝 0) :=
      tendsto_order.2 ⟨fun _ ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le, fun b hb ↦ by
        obtain ⟨a, ha, hab⟩ := sInf_lt_iff.mp (h_limsup.trans_lt hb)
        exact ha.mono fun i hi ↦ hi.trans_lt hab⟩
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hK_tendsto
      (fun _ ↦ bot_le) (fun i ↦ measure_mono fun ω hω ↦ ?_)
    simp only [mem_ofPred_eq, Function.const_apply, K, mem_compl_iff, Metric.mem_ball,
      not_lt] at hω ⊢
    rw [edist_dist] at hω
    exact (ENNReal.ofReal_le_ofReal_iff dist_nonneg).mp (hr_le.trans hω)
  exact h_const.congr' (Eventually.of_forall fun _ ↦ EventuallyEq.rfl) hc.symm

end Portmanteau

/-! ### Prokhorov sequential compactness on $\sigma$-compact metric spaces -/

section SigmaCompact

variable {Ω R : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  [MetricSpace R] [MeasurableSpace R] [BorelSpace R] [SigmaCompactSpace R]

/-- **Prokhorov sequential compactness for random variables**: any tight sequence of a.e.
measurable random variables taking values in a $\sigma$-compact metric Borel space admits a
subsequence converging in distribution to a probability law on `R`. -/
theorem exists_subseq_tendstoInDistribution_of_isTightMeasureSet {Xn : ℕ → Ω → R}
    (hXn : ∀ n, AEMeasurable (Xn n) P) (htight : IsTightMeasureSet (range fun n ↦ P.map (Xn n))) :
    ∃ (φ : ℕ → ℕ) (μ : ProbabilityMeasure R), StrictMono φ ∧
      TendstoInDistribution (fun k ↦ Xn (φ k)) atTop (id : R → R) (fun _ ↦ P) (μ : Measure R) := by
  let μn : ℕ → ProbabilityMeasure R := fun n ↦
    ⟨P.map (Xn n), ⟨by rw [Measure.map_apply_of_aemeasurable (hXn n) MeasurableSet.univ]; simp⟩⟩
  have h_set_eq : {((μ : ProbabilityMeasure R) : Measure R) | μ ∈ range μn} =
      range (fun n ↦ P.map (Xn n)) := by
    ext ν
    simp only [mem_ofPred_eq, mem_range, exists_exists_eq_and]
    rfl
  have hcomp : IsCompact (closure (range μn)) :=
    isCompact_closure_of_isTightMeasureSet (by rwa [h_set_eq])
  obtain ⟨μlim, _, φ, hφ_mono, hφ_tendsto⟩ :=
    hcomp.isSeqCompact (fun n ↦ subset_closure (mem_range_self n))
  refine ⟨φ, μlim, hφ_mono, fun k ↦ hXn (φ k), aemeasurable_id, ?_⟩
  have hid : (⟨(μlim : Measure R).map id, inferInstance⟩ : ProbabilityMeasure R) = μlim :=
    Subtype.ext Measure.map_id
  rw [hid]
  exact hφ_tendsto

end SigmaCompact

/-! ### Vague–weak equivalence, tightness, and escaping mass -/

section LocallyCompactSigmaCompact

variable {ι Ω R : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  [MetricSpace R] [MeasurableSpace R] [BorelSpace R] [LocallyCompactSpace R] [SigmaCompactSpace R]

/-- On a $\sigma$-compact locally compact metric Borel space, weak convergence of probability
measures along an **arbitrary** filter `l` is equivalent to vague convergence. -/
theorem tendsto_probabilityMeasure_iff_tendstoVaguely {l : Filter ι}
    {μs : ι → ProbabilityMeasure R} {μ : ProbabilityMeasure R} :
    Tendsto μs l (𝓝 μ) ↔ TendstoVaguely (fun i ↦ (μs i : Measure R)) l (μ : Measure R) := by
  refine ⟨TendstoVaguely.of_tendsto_probabilityMeasure, fun hvague ↦ ?_⟩
  refine ProbabilityMeasure.tendsto_iff_forall_integral_tendsto.mpr fun g ↦ ?_
  rw [Metric.tendsto_nhds]
  intro ε hε
  let M : ℝ := ‖g‖ + 1
  have hM_pos : 0 < M := by positivity
  have hg_le (x : R) : |g x| ≤ M := by
    have := g.norm_coe_le_norm x
    rw [Real.norm_eq_abs] at this
    dsimp only [M]; linarith
  let δ : ℝ := ε / (6 * M)
  have hδ_pos : 0 < δ := by positivity
  let K := CompactExhaustion.choice R
  have hK_tend : Tendsto (fun n ↦ (μ : Measure R) (K n)) atTop (𝓝 (1 : ℝ≥0∞)) := by
    have h1 : Tendsto (fun n ↦ (μ : Measure R) (K n)) atTop (𝓝 ((μ : Measure R) (⋃ n, K n))) :=
      tendsto_measure_iUnion_atTop K.subset
    simpa only [K.iUnion_eq, measure_univ] using h1
  have hK_real : Tendsto (fun n ↦ (μ : Measure R).real (K n)) atTop (𝓝 (1 : ℝ)) := by
    have h1 : Tendsto (fun n ↦ ((μ : Measure R) (K n)).toReal) atTop (𝓝 (1 : ℝ≥0∞).toReal) :=
      (ENNReal.tendsto_toReal ENNReal.one_ne_top).comp hK_tend
    simpa [Measure.real] using h1
  have hK_compl : Tendsto (fun n ↦ (μ : Measure R).real (K n)ᶜ) atTop (𝓝 (0 : ℝ)) := by
    have hsub : ∀ n, (μ : Measure R).real (K n)ᶜ = 1 - (μ : Measure R).real (K n) := fun n ↦ by
      rw [measureReal_compl (K.isCompact n).isClosed.measurableSet]
      simp [Measure.real]
    simp_rw [hsub]
    simpa using (tendsto_const_nhds (x := (1 : ℝ))).sub hK_real
  obtain ⟨n, hn⟩ := (hK_compl.eventually (gt_mem_nhds hδ_pos)).exists
  obtain ⟨χ₀, hχ_one, hχ_comp, -, hχ_Icc⟩ :=
    exists_continuousMap_one_of_isCompact_subset_isOpen
      (K.isCompact n) isOpen_interior (K.subset_interior_succ n)
  let χ : C_c(R, ℝ) := ⟨χ₀, hχ_comp⟩
  let f : C_c(R, ℝ) := ⟨⟨fun x ↦ χ x * g x, χ.continuous.mul g.continuous⟩,
    χ.hasCompactSupport.mul_right⟩
  have herr (ν : ProbabilityMeasure R) :
      |∫ x, g x ∂(ν : Measure R) - ∫ x, f x ∂(ν : Measure R)| ≤
        M * (1 - ∫ x, χ x ∂(ν : Measure R)) := by
    have hg_int : Integrable g (ν : Measure R) := g.integrable _
    have hf_int : Integrable f (ν : Measure R) := f.toBoundedContinuousFunction.integrable _
    have hχ_int : Integrable χ (ν : Measure R) := χ.toBoundedContinuousFunction.integrable _
    rw [← integral_sub hg_int hf_int]
    calc |∫ x, (g x - f x) ∂(ν : Measure R)|
        ≤ ∫ x, |g x - f x| ∂(ν : Measure R) := abs_integral_le_integral_abs
      _ ≤ ∫ x, M * (1 - χ x) ∂(ν : Measure R) := by
          refine integral_mono (hg_int.sub hf_int).norm
            (((integrable_const 1).sub hχ_int).const_mul M) fun x ↦ ?_
          have h1m : 0 ≤ 1 - χ x := sub_nonneg.mpr (hχ_Icc x).2
          have hsub : g x - f x = (1 - χ x) * g x := by
            change g x - χ x * g x = (1 - χ x) * g x
            ring
          rw [hsub, abs_mul, abs_of_nonneg h1m]
          nlinarith [hg_le x]
      _ = M * (1 - ∫ x, χ x ∂(ν : Measure R)) := by
          rw [integral_const_mul, integral_sub (integrable_const 1) hχ_int, integral_const]
          simp
  have hμ_tail : 1 - ∫ x, χ x ∂(μ : Measure R) < δ := by
    have hχ_int : Integrable χ (μ : Measure R) := χ.toBoundedContinuousFunction.integrable _
    have h1 : 1 - ∫ x, χ x ∂(μ : Measure R) = ∫ x, (1 - χ x) ∂(μ : Measure R) := by
      rw [integral_sub (integrable_const 1) hχ_int, integral_const]; simp
    have h2 : ∫ x, (1 - χ x) ∂(μ : Measure R) ≤
        ∫ x, (K n)ᶜ.indicator (fun _ ↦ (1 : ℝ)) x ∂(μ : Measure R) := by
      refine integral_mono ((integrable_const 1).sub hχ_int)
        ((integrable_const 1).indicator (K.isCompact n).isClosed.measurableSet.compl) fun x ↦ ?_
      by_cases hx : x ∈ K n
      · have hχx : χ x = 1 := hχ_one hx
        simp [hx, hχx]
      · simp only [mem_compl_iff, hx, not_false_eq_true, indicator_of_mem]
        have hχ0 : 0 ≤ χ x := (hχ_Icc x).1
        linarith
    have h3 : ∫ x, (K n)ᶜ.indicator (fun _ ↦ (1 : ℝ)) x ∂(μ : Measure R) =
        (μ : Measure R).real (K n)ᶜ := by
      rw [integral_indicator (K.isCompact n).isClosed.measurableSet.compl, setIntegral_const,
        smul_eq_mul, mul_one]
    linarith
  have hχ_ev := Metric.tendsto_nhds.mp (hvague.2.2 χ) δ hδ_pos
  have hf_ev := Metric.tendsto_nhds.mp (hvague.2.2 f) (ε / 3) (by positivity)
  filter_upwards [hχ_ev, hf_ev] with i hiχ hif
  rw [Real.dist_eq] at hiχ hif ⊢
  have h1 := herr (μs i)
  have h2 := herr μ
  have h3 : 1 - ∫ x, χ x ∂(μs i : Measure R) < 2 * δ := by linarith [(abs_lt.mp hiχ).1]
  have h4 : |∫ x, g x ∂(μs i : Measure R) - ∫ x, f x ∂(μs i : Measure R)| ≤ M * (2 * δ) :=
    h1.trans (by nlinarith)
  have h5 : |∫ x, g x ∂(μ : Measure R) - ∫ x, f x ∂(μ : Measure R)| ≤ M * δ :=
    h2.trans (by nlinarith)
  let a : ℝ := ∫ x, g x ∂(μs i : Measure R) - ∫ x, f x ∂(μs i : Measure R)
  let b : ℝ := ∫ x, f x ∂(μs i : Measure R) - ∫ x, f x ∂(μ : Measure R)
  let c : ℝ := ∫ x, f x ∂(μ : Measure R) - ∫ x, g x ∂(μ : Measure R)
  have htri : |∫ x, g x ∂(μs i : Measure R) - ∫ x, g x ∂(μ : Measure R)| ≤ |a| + |b| + |c| := by
    have hsplit : ∫ x, g x ∂(μs i : Measure R) - ∫ x, g x ∂(μ : Measure R) = a + (b + c) := by
      dsimp only [a, b, c]; ring
    rw [hsplit]
    calc |a + (b + c)| ≤ |a| + |b + c| := abs_add_le a (b + c)
      _ ≤ |a| + (|b| + |c|) := by gcongr; exact abs_add_le b c
      _ = |a| + |b| + |c| := by ring
  have hMδ : M * δ = ε / 6 := by dsimp only [δ]; field_simp
  have hc : |c| = |∫ x, g x ∂(μ : Measure R) - ∫ x, f x ∂(μ : Measure R)| :=
    abs_sub_comm _ _
  linarith

/-- On a $\sigma$-compact locally compact metric Borel space, convergence in distribution along an
**arbitrary** filter is equivalent to vague convergence of the pushforward laws. -/
theorem tendstoInDistribution_iff_tendstoVaguely_map {l : Filter ι}
    {Xn : ι → Ω → R} {X : Ω → R} (hXn : ∀ i, AEMeasurable (Xn i) P) (hX : AEMeasurable X P) :
    TendstoInDistribution Xn l X (fun _ ↦ P) P ↔
      TendstoVaguely (fun i ↦ P.map (Xn i)) l (P.map X) := by
  let μs : ι → ProbabilityMeasure R := fun i ↦
    ⟨P.map (Xn i), ⟨by rw [Measure.map_apply_of_aemeasurable (hXn i) MeasurableSet.univ]; simp⟩⟩
  let μ : ProbabilityMeasure R :=
    ⟨P.map X, ⟨by rw [Measure.map_apply_of_aemeasurable hX MeasurableSet.univ]; simp⟩⟩
  have h_iff := tendsto_probabilityMeasure_iff_tendstoVaguely (l := l) (μs := μs) (μ := μ)
  constructor
  · intro h
    exact h_iff.mp h.tendsto
  · intro hv
    exact ⟨hXn, hX, h_iff.mpr hv⟩

/-- A sequence of random variables converging in distribution in a $\sigma$-compact locally compact
metric Borel space has tight distributions. -/
theorem TendstoInDistribution.isTightMeasureSet_range_map {Xn : ℕ → Ω → R} {X : Ω → R}
    (h : TendstoInDistribution Xn atTop X (fun _ ↦ P) P) :
    IsTightMeasureSet (range fun n ↦ P.map (Xn n)) := by
  have hXn_ae := h.forall_aemeasurable
  have hX_ae := h.aemeasurable_limit
  let μn : ℕ → ProbabilityMeasure R := fun n ↦ ⟨P.map (Xn n), inferInstance⟩
  let μ : ProbabilityMeasure R := ⟨P.map X, inferInstance⟩
  have hcomp : IsCompact (closure (range μn)) :=
    h.tendsto.isCompact_insert_range.closure_of_subset (subset_insert μ (range μn))
  let K := CompactExhaustion.choice R
  let U : ℕ → Set R := fun i ↦ interior (K (i + 1))
  have hU_open : ∀ i, IsOpen (U i) := fun _ ↦ isOpen_interior
  have hU_cov : ⋃ i, U i = univ :=
    eq_univ_of_univ_subset (K.iUnion_eq ▸ iUnion_mono fun i ↦ K.subset_interior_succ i)
  rw [isTightMeasureSet_iff_exists_isCompact_measure_compl_le]
  intro ε hε
  rcases lt_or_ge 1 ε with hε1 | hε1
  · refine ⟨∅, isCompact_empty, ?_⟩
    rintro _ ⟨n, rfl⟩
    have : IsProbabilityMeasure (P.map (Xn n)) := (μn n).prop
    simpa using hε1.le
  · obtain ⟨k, hk⟩ :=
      exists_measure_iUnion_gt_of_isCompact_closure U hU_open hU_cov hcomp ε hε hε1
    refine ⟨K (k + 1), K.isCompact (k + 1), ?_⟩
    rintro _ ⟨n, rfl⟩
    have h_gt : 1 - ε < (μn n : Measure R) (⋃ i ≤ k, U i) := by
      simpa using hk (μn n) ⟨n, rfl⟩
    have h_sub : (⋃ i ≤ k, U i) ⊆ K (k + 1) :=
      iUnion₂_subset fun i hi ↦ interior_subset.trans (K.subset (Nat.add_le_add_right hi 1))
    have h_le : 1 - ε ≤ (μn n : Measure R) (K (k + 1)) := h_gt.le.trans (measure_mono h_sub)
    have : IsProbabilityMeasure (P.map (Xn n)) := (μn n).prop
    change (μn n : Measure R) (K (k + 1))ᶜ ≤ ε
    rw [measure_compl (K.isCompact (k + 1)).isClosed.measurableSet (measure_ne_top _ _),
      measure_univ, tsub_le_iff_right]
    rwa [tsub_le_iff_right, add_comm] at h_le

/-- **Tightness plus vague convergence identifies the weak limit**: if a tight sequence of a.e.
measurable random variables in a $\sigma$-compact locally compact metric Borel space converges
vaguely to a Borel measure `ν` (necessarily finite on compact sets), then `ν` is a probability
measure and the sequence converges in distribution to `ν`. -/
theorem tendstoInDistribution_of_isTightMeasureSet_of_tendstoVaguely {Xn : ℕ → Ω → R}
    {ν : Measure R} (hXn : ∀ n, AEMeasurable (Xn n) P)
    (htight : IsTightMeasureSet (range fun n ↦ P.map (Xn n)))
    (hvague : TendstoVaguely (fun n ↦ P.map (Xn n)) atTop ν) :
    IsProbabilityMeasure ν ∧
      ∃ μ : ProbabilityMeasure R, (μ : Measure R) = ν ∧
        TendstoInDistribution Xn atTop (id : R → R) (fun _ ↦ P) (μ : Measure R) := by
  obtain ⟨φ, μ, hφ_mono, hsub⟩ :=
    exists_subseq_tendstoInDistribution_of_isTightMeasureSet hXn htight
  have h_eq_int (f : C_c(R, ℝ)) : ∫ x, f x ∂(μ : Measure R) = ∫ x, f x ∂ν := by
    have hν_sub : Tendsto (fun k ↦ ∫ x, f x ∂P.map (Xn (φ k))) atTop (𝓝 (∫ x, f x ∂ν)) :=
      (hvague.2.2 f).comp hφ_mono.tendsto_atTop
    have hμ_sub : Tendsto (fun k ↦ ∫ x, f x ∂P.map (Xn (φ k))) atTop
        (𝓝 (∫ x, f x ∂(μ : Measure R))) := by
      have hweak := (ProbabilityMeasure.tendsto_iff_forall_integral_tendsto.mp hsub.tendsto)
        f.toBoundedContinuousFunction
      have hcoe : ∀ x : R, f.toBoundedContinuousFunction x = f x := fun _ ↦ rfl
      simpa only [ProbabilityMeasure.coe_mk, Measure.map_id, hcoe] using hweak
    exact tendsto_nhds_unique hμ_sub hν_sub
  have : IsFiniteMeasureOnCompacts ν := hvague.1
  have hμν : (μ : Measure R) = ν :=
    Measure.ext_of_integral_eq_on_compactlySupported h_eq_int
  have hν_prob : IsProbabilityMeasure ν := hμν ▸ μ.prop
  refine ⟨hν_prob, μ, hμν, hXn, aemeasurable_id, ?_⟩
  have hid : (⟨(μ : Measure R).map id, inferInstance⟩ : ProbabilityMeasure R) = μ :=
    Subtype.ext Measure.map_id
  rw [hid]
  let μn : ℕ → ProbabilityMeasure R := fun n ↦
    ⟨P.map (Xn n), ⟨by rw [Measure.map_apply_of_aemeasurable (hXn n) MeasurableSet.univ]; simp⟩⟩
  change Tendsto μn atTop (𝓝 μ)
  rw [tendsto_probabilityMeasure_iff_tendstoVaguely]
  simpa only [μn, ProbabilityMeasure.coe_mk, hμν] using hvague

/-- Whenever a $\sigma$-compact locally compact metric Borel space `R` is non-compact, tightness
cannot be dropped from `tendstoInDistribution_of_isTightMeasureSet_of_tendstoVaguely`: there exists
a deterministic sequence of measurable random variables whose laws are not tight, converge vaguely
to the zero measure, and admit no subsequence converging in distribution to any random variable on
any probability space. -/
theorem exists_tendstoVaguely_zero_not_tendstoInDistribution_of_not_compactSpace
    (h_noncompact : ¬ CompactSpace R) :
    ∃ Xn : ℕ → Ω → R, (∀ n, Measurable (Xn n)) ∧
      ¬ IsTightMeasureSet (range fun n ↦ P.map (Xn n)) ∧
      TendstoVaguely (fun n ↦ P.map (Xn n)) atTop 0 ∧
      ∀ (φ : ℕ → ℕ), StrictMono φ →
        ∀ {Ω' : Type*} [MeasurableSpace Ω'] (P' : Measure Ω') [IsProbabilityMeasure P']
          (Y : Ω' → R), ¬ TendstoInDistribution (fun k ↦ Xn (φ k)) atTop Y (fun _ ↦ P) P' := by
  let K := CompactExhaustion.choice R
  have h_nonempty : ∀ n, (K n)ᶜ.Nonempty := fun n ↦ by
    rw [nonempty_compl]
    intro h_univ
    apply h_noncompact
    rw [← isCompact_univ_iff, ← h_univ]
    exact K.isCompact n
  let x : ℕ → R := fun n ↦ (h_nonempty n).some
  have hx : ∀ n, x n ∉ K n := fun n ↦ (h_nonempty n).some_mem
  let Xn : ℕ → Ω → R := fun n _ ↦ x n
  have hXn : ∀ n, Measurable (Xn n) := fun _ ↦ measurable_const
  have h_dist (n : ℕ) : P.map (Xn n) = Measure.dirac (x n) := by
    simp [Xn, Measure.map_const]
  have h_not_tight : ¬ IsTightMeasureSet (range fun n ↦ P.map (Xn n)) := by
    rw [isTightMeasureSet_iff_exists_isCompact_measure_compl_le]
    push Not
    refine ⟨1 / 2, by norm_num, fun C hC ↦ ?_⟩
    obtain ⟨N, hN⟩ := K.exists_superset_of_isCompact hC
    refine ⟨P.map (Xn N), ⟨N, rfl⟩, ?_⟩
    rw [h_dist N, Measure.dirac_apply' _ hC.isClosed.measurableSet.compl]
    have hxC : x N ∈ Cᶜ := fun hmem ↦ hx N (hN hmem)
    simp only [hxC, indicator_of_mem, Pi.one_apply]
    norm_num
  have h_vague0 : TendstoVaguely (fun n ↦ P.map (Xn n)) atTop 0 := by
    refine ⟨inferInstance,
      Eventually.of_forall fun n ↦ by dsimp only; rw [h_dist n]; infer_instance, fun f ↦ ?_⟩
    simp only [integral_zero_measure]
    obtain ⟨N, hN⟩ := K.exists_superset_of_isCompact f.hasCompactSupport
    refine tendsto_atTop_of_eventually_const (i₀ := N) fun n hn ↦ ?_
    rw [h_dist n, integral_dirac]
    exact image_eq_zero_of_notMem_tsupport fun hmem ↦ hx n (K.subset hn (hN hmem))
  refine ⟨Xn, hXn, h_not_tight, h_vague0, ?_⟩
  intro φ hφ Ω' mΩ' P' hP' Y h_conv
  have hY_ae := h_conv.aemeasurable_limit
  have : IsProbabilityMeasure (P'.map Y) := inferInstance
  let μ : Measure R := P'.map Y
  have h_vague_sub := h_vague0.comp_tendsto hφ.tendsto_atTop
  have h_zero (f : C_c(R, ℝ)) : ∫ y, f y ∂μ = 0 := by
    have hweak := (ProbabilityMeasure.tendsto_iff_forall_integral_tendsto.mp h_conv.tendsto)
      f.toBoundedContinuousFunction
    exact tendsto_nhds_unique hweak (by simpa using h_vague_sub.2.2 f)
  have h_univ_zero : μ univ ≤ 0 := by
    rw [isOpen_univ.measurableSet.measure_eq_iSup_isCompact_of_ne_top (measure_ne_top μ univ)]
    refine iSup₂_le fun C hCU ↦ iSup_le fun hC ↦ ?_
    obtain ⟨g, hgC, hg_comp, -, hg_Icc⟩ :=
      exists_continuousMap_one_of_isCompact_subset_isOpen hC isOpen_univ hCU
    let f : C_c(R, ℝ) := ⟨g, hg_comp⟩
    have hf_nonneg : 0 ≤ (f : R → ℝ) := fun y ↦ (hg_Icc y).1
    have hf_int : Integrable f μ := f.toBoundedContinuousFunction.integrable μ
    have h1 : μ C ≤ ENNReal.ofReal (∫ y, f y ∂μ) := by
      rw [ofReal_integral_eq_lintegral_ofReal hf_int (Eventually.of_forall hf_nonneg),
        ← lintegral_indicator_one hC.isClosed.measurableSet]
      refine lintegral_mono fun y ↦ ?_
      by_cases hy : y ∈ C
      · have hfy : f y = 1 := hgC hy
        simp [hy, hfy]
      · simp [hy]
    simpa [h_zero f] using h1
  simp [measure_univ] at h_univ_zero

/-- **Unified modes-of-convergence and tightness summary** for almost-everywhere measurable random
variables taking values in a $\sigma$-compact locally compact metric Borel space `R`:
1. Almost-sure convergence implies convergence in probability (`TendstoInMeasure`).
2. Convergence in distribution (`TendstoInDistribution`) implies tightness of the laws.
3. Convergence in probability implies convergence in distribution.
4. Convergence in distribution is equivalent to vague convergence (`TendstoVaguely`) of the laws.
5. Tightness together with vague convergence to a Borel measure `ν` proves `ν` is a probability
   measure and the weak limit, whereas dropping tightness fails whenever `R` is non-compact.
6. For an almost-surely constant limit, convergence in probability is equivalent to convergence in
   distribution.
7. Prokhorov sequential compactness: tightness yields a subsequence converging in distribution.
8. Riesz subsequence theorem: convergence in probability yields an a.s. convergent subsequence.
9. Portmanteau theorem: open-set `liminf` and closed-set `limsup` characterizations of convergence
   in distribution. -/
theorem modes_of_convergence_and_tightness
    (Xn : ℕ → Ω → R) (X : Ω → R) (hXn : ∀ n, AEMeasurable (Xn n) P) (hX : AEMeasurable X P) :
    ((∀ᵐ ω ∂P, Tendsto (fun n ↦ Xn n ω) atTop (𝓝 (X ω))) → TendstoInMeasure P Xn atTop X) ∧
    (TendstoInDistribution Xn atTop X (fun _ ↦ P) P →
      IsTightMeasureSet (range fun n ↦ P.map (Xn n))) ∧
    (TendstoInMeasure P Xn atTop X → TendstoInDistribution Xn atTop X (fun _ ↦ P) P) ∧
    (TendstoInDistribution Xn atTop X (fun _ ↦ P) P ↔
      TendstoVaguely (fun n ↦ P.map (Xn n)) atTop (P.map X)) ∧
    ((∀ ν : Measure R, IsTightMeasureSet (range fun n ↦ P.map (Xn n)) →
        TendstoVaguely (fun n ↦ P.map (Xn n)) atTop ν →
        IsProbabilityMeasure ν ∧
          ∃ μ : ProbabilityMeasure R, (μ : Measure R) = ν ∧
            TendstoInDistribution Xn atTop (id : R → R) (fun _ ↦ P) (μ : Measure R)) ∧
      (¬ CompactSpace R →
        ∃ Xn' : ℕ → Ω → R, (∀ n, Measurable (Xn' n)) ∧
          ¬ IsTightMeasureSet (range fun n ↦ P.map (Xn' n)) ∧
          TendstoVaguely (fun n ↦ P.map (Xn' n)) atTop 0 ∧
          ∀ (φ : ℕ → ℕ), StrictMono φ →
            ∀ {Ω' : Type*} [MeasurableSpace Ω'] (P' : Measure Ω') [IsProbabilityMeasure P']
              (Y : Ω' → R), ¬ TendstoInDistribution (fun k ↦ Xn' (φ k)) atTop Y (fun _ ↦ P) P')) ∧
    ((∃ c : R, X =ᵐ[P] Function.const Ω c) →
      (TendstoInMeasure P Xn atTop X ↔ TendstoInDistribution Xn atTop X (fun _ ↦ P) P)) ∧
    (IsTightMeasureSet (range fun n ↦ P.map (Xn n)) →
      ∃ (φ : ℕ → ℕ) (μ : ProbabilityMeasure R), StrictMono φ ∧
        TendstoInDistribution (fun k ↦ Xn (φ k)) atTop (id : R → R) (fun _ ↦ P) (μ : Measure R)) ∧
    (TendstoInMeasure P Xn atTop X →
      ∃ φ : ℕ → ℕ, StrictMono φ ∧ ∀ᵐ ω ∂P, Tendsto (fun k ↦ Xn (φ k) ω) atTop (𝓝 (X ω))) ∧
    ((TendstoInDistribution Xn atTop X (fun _ ↦ P) P ↔
        ∀ U : Set R, IsOpen U →
          P {ω | X ω ∈ U} ≤ atTop.liminf (fun n ↦ P {ω | Xn n ω ∈ U})) ∧
      (TendstoInDistribution Xn atTop X (fun _ ↦ P) P ↔
        ∀ K : Set R, IsClosed K →
          atTop.limsup (fun n ↦ P {ω | Xn n ω ∈ K}) ≤ P {ω | X ω ∈ K})) :=
  ⟨fun h ↦ tendstoInMeasure_of_tendsto_ae (fun n ↦ (hXn n).aestronglyMeasurable) h,
   TendstoInDistribution.isTightMeasureSet_range_map,
   fun h ↦ h.tendstoInDistribution hXn,
   tendstoInDistribution_iff_tendstoVaguely_map hXn hX,
   ⟨fun _ htight hvague ↦
      tendstoInDistribution_of_isTightMeasureSet_of_tendstoVaguely hXn htight hvague,
    exists_tendstoVaguely_zero_not_tendstoInDistribution_of_not_compactSpace⟩,
   tendstoInMeasure_iff_tendstoInDistribution_of_ae_const hXn,
   exists_subseq_tendstoInDistribution_of_isTightMeasureSet hXn,
   TendstoInMeasure.exists_seq_tendsto_ae,
   ⟨tendstoInDistribution_iff_forall_isOpen_le_liminf hXn hX,
    tendstoInDistribution_iff_forall_isClosed_limsup_le hXn hX⟩⟩

end LocallyCompactSigmaCompact

end MeasureTheory
