module

public import Mathlib.MeasureTheory.Function.ConvergenceInDistribution
import Mathlib.MeasureTheory.Measure.LevyProkhorovMetric
import Mathlib.MeasureTheory.Measure.Prokhorov
import Mathlib.Topology.Sequences

set_option linter.style.header false

/-! # Uniformly valid cutoffs and limit laws

A sequence of models is a family of probability laws `P n θ` on sample spaces
`Ω n`, indexed by parameters `θ : Θ n`. The sample space, the parameter type and
the laws may all change with `n`, and the parameters carry no topology.
The statistic `D n θ` takes values in `[0, ∞]` and may depend on the truth `θ`,
as a likelihood ratio statistic for the value of a parameter does.

`size P D n c` is the worst probability of `c < D n θ` at sample size `n`, and
`Valid P D α c` says that its limit superior is at most `α`. The cutoff `cStar P D α`
is the supremum of the upper `α` quantiles of all weak limits of the laws of `D`
along subsequences of `n` and arbitrary truths.

* `valid_of_cStar_lt`: every `c > cStar` is valid.
* `not_valid_of_lt_cStar`: no `c < cStar` is valid.
* `exists_worst_limitLaw`: if `cStar > 0`, some limit law has mass at least `α` on `[cStar, ∞]`.
* `valid_cStar`: `cStar` itself is valid if no limit law has an atom there.
* `valid_iff_forall_subseq`: validity is a statement about sequences of truths.

This is Lemma 1 of `dev/research/uniform-wilks/limits.md`.

## Conventions

* A supremum over an empty parameter type is `0`, so an empty model never rejects and has size
  `0`. If the models are empty from some `n` on, there is no limit law, `cStar = 0` and
  every cutoff is valid. Limit laws use subsequences of `n`, so models that are empty for
  some `n` only, small `n` included, do no harm.
* Only the limit superior matters, so finitely many `n` can be changed freely.
* The level `α` is any element of `[0, ∞]`. For `1 ≤ α` every quantile is `0`.
* The cutoff `c = ∞` never rejects and is always valid, so `cStar = ∞` means that no finite
  cutoff is valid.
* Sizes use the measure of the event `{c < D}`, an outer measure if the event is not measurable.

## Deviations

The written lemma assumes a measurable statistic. Almost everywhere measurability under each
law is enough here, and it is part of the definition of a limit law. The reduction to sequences
needs no measurability. No statement is weaker than the written one.
-/

public section

open Filter Set MeasureTheory Topology
open scoped ENNReal

namespace Asymptotics.Uniform

variable {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)] {Θ : ℕ → Type*}

/-- The worst rejection probability of the cutoff `c` at sample size `n`. -/
@[expose] noncomputable def size (P : ∀ n, Θ n → Measure (Ω n)) (D : ∀ n, Θ n → Ω n → ℝ≥0∞)
    (n : ℕ) (c : ℝ≥0∞) : ℝ≥0∞ :=
  ⨆ θ : Θ n, P n θ {ω | c < D n θ ω}

/-- A cutoff is uniformly valid at level `α` if its worst size is at most `α` in the limit. -/
@[expose] def Valid (P : ∀ n, Θ n → Measure (Ω n)) (D : ∀ n, Θ n → Ω n → ℝ≥0∞)
    (α c : ℝ≥0∞) : Prop :=
  limsup (fun n ↦ size P D n c) atTop ≤ α

/-- All weak limits of the laws of the statistic, over subsequences and sequences of truths. -/
@[expose] def limitLaws (P : ∀ n, Θ n → Measure (Ω n)) [∀ n θ, IsProbabilityMeasure (P n θ)]
    (D : ∀ n, Θ n → Ω n → ℝ≥0∞) : Set (ProbabilityMeasure ℝ≥0∞) :=
  {L | ∃ (φ : ℕ → ℕ) (θ : ∀ k, Θ (φ k)), StrictMono φ ∧
    TendstoInDistribution (fun k ↦ D (φ k) (θ k)) atTop id (fun k ↦ P (φ k) (θ k))
      (L : Measure ℝ≥0∞)}

/-- The smallest `c` with `L (c, ∞] ≤ α`. -/
@[expose] noncomputable def upperQuantile (α : ℝ≥0∞) (L : Measure ℝ≥0∞) : ℝ≥0∞ :=
  sInf {c | L (Ioi c) ≤ α}

/-- The supremum of the upper quantiles of all limit laws. -/
@[expose] noncomputable def cStar (P : ∀ n, Θ n → Measure (Ω n))
    [∀ n θ, IsProbabilityMeasure (P n θ)] (D : ∀ n, Θ n → Ω n → ℝ≥0∞) (α : ℝ≥0∞) : ℝ≥0∞ :=
  ⨆ L ∈ limitLaws P D, upperQuantile α (L : Measure ℝ≥0∞)

section Size

variable {P : ∀ n, Θ n → Measure (Ω n)} {D : ∀ n, Θ n → Ω n → ℝ≥0∞} {α c : ℝ≥0∞}

theorem size_anti (n : ℕ) : Antitone (size P D n) := fun _ _ h ↦
  iSup_mono fun _ ↦ measure_mono fun _ hω ↦ h.trans_lt hω

theorem Valid.mono {c' : ℝ≥0∞} (h : Valid P D α c) (hc : c ≤ c') : Valid P D α c' :=
  (limsup_le_limsup (Eventually.of_forall fun n ↦ size_anti n hc)).trans h

/-- A bound at every sample size gives validity. -/
theorem valid_of_forall_le (h : ∀ n θ, P n θ {ω | c < D n θ ω} ≤ α) : Valid P D α c :=
  (limsup_le_limsup (Eventually.of_forall fun n ↦ iSup_le (h n))).trans (limsup_const α).le

theorem valid_top : Valid P D α ∞ :=
  valid_of_forall_le fun _ _ ↦ by simp

/-- An invalid cutoff is rejected with probability above some `β > α` along a sequence of truths. -/
theorem exists_bad_sequence (h : ¬ Valid P D α c) :
    ∃ β > α, ∃ (φ : ℕ → ℕ) (θ : ∀ k, Θ (φ k)), StrictMono φ ∧
      ∀ k, β < P (φ k) (θ k) {ω | c < D (φ k) (θ k) ω} := by
  obtain ⟨β, hαβ, hβ⟩ := exists_between (not_le.mp h)
  obtain ⟨φ, hφ, hb⟩ := extraction_of_frequently_atTop
    (frequently_lt_of_lt_limsup (by isBoundedDefault) hβ)
  choose θ hθ using fun k ↦ lt_iSup_iff.mp (hb k)
  exact ⟨β, hαβ, φ, θ, hφ, hθ⟩

/-- Uniform validity is validity along every sequence of truths. Subsequences of `n` are used,
so that the statement is correct when some models are empty. -/
theorem valid_iff_forall_subseq :
    Valid P D α c ↔ ∀ (φ : ℕ → ℕ) (θ : ∀ k, Θ (φ k)), StrictMono φ →
      limsup (fun k ↦ P (φ k) (θ k) {ω | c < D (φ k) (θ k) ω}) atTop ≤ α := by
  constructor
  · intro h φ θ hφ
    refine le_trans ?_ h
    calc _ ≤ limsup (fun k ↦ size P D (φ k) c) atTop :=
          limsup_le_limsup (Eventually.of_forall fun k ↦
            le_iSup (fun t ↦ P (φ k) t {ω | c < D (φ k) t ω}) (θ k))
      _ = limsup (fun n ↦ size P D n c) (map φ atTop) := rfl
      _ ≤ _ := limsup_le_limsup_of_le hφ.tendsto_atTop
  · intro h
    by_contra hv
    obtain ⟨β, hβ, φ, θ, hφ, hb⟩ := exists_bad_sequence hv
    exact ((le_limsup_of_frequently_le (Eventually.of_forall fun k ↦ (hb k).le).frequently
      (by isBoundedDefault)).trans (h φ θ hφ)).not_gt hβ

/-- For nonempty models the truths may be indexed by all `n`. -/
theorem valid_iff_forall_seq [∀ n, Nonempty (Θ n)] :
    Valid P D α c ↔ ∀ θ : ∀ n, Θ n,
      limsup (fun n ↦ P n (θ n) {ω | c < D n (θ n) ω}) atTop ≤ α := by
  constructor
  · exact fun h θ ↦ valid_iff_forall_subseq.mp h id θ strictMono_id
  · intro h
    by_contra hv
    obtain ⟨β, hαβ, hβ⟩ := exists_between (not_le.mp hv)
    have hf := frequently_lt_of_lt_limsup (by isBoundedDefault) hβ
    classical
    let θ n : Θ n := if hn : ∃ t, β < P n t {ω | c < D n t ω} then hn.choose
      else Classical.arbitrary _
    refine ((le_limsup_of_frequently_le (hf.mono fun n hn ↦ ?_) (by isBoundedDefault)).trans
      (h θ)).not_gt hαβ
    have hn' := lt_iSup_iff.mp hn
    simp only [θ, dite_eq_left hn']
    exact hn'.choose_spec.le

end Size

section Quantile

variable {α : ℝ≥0∞} {L : Measure ℝ≥0∞}

theorem lt_measure_of_lt_upperQuantile {c : ℝ≥0∞} (h : c < upperQuantile α L) :
    α < L (Ioi c) :=
  not_le.mp fun hc ↦ h.not_ge (sInf_le hc)

theorem measure_le_of_upperQuantile_lt {c : ℝ≥0∞} (h : upperQuantile α L < c) :
    L (Ici c) ≤ α := by
  obtain ⟨d, hd, hdc⟩ := sInf_lt_iff.mp h
  exact (measure_mono fun _ hx ↦ hdc.trans_le hx).trans hd

/-- The infimum defining the quantile is attained. -/
theorem measure_Ioi_upperQuantile_le : L (Ioi (upperQuantile α L)) ≤ α := by
  rcases eq_or_ne (upperQuantile α L) ∞ with h | h
  · simp [h]
  obtain ⟨u, hu, hl, ht⟩ := exists_seq_strictAnti_tendsto' (lt_top_iff_ne_top.mpr h)
  have he : Ioi (upperQuantile α L) = ⋃ n, Ici (u n) := by
    ext x
    simp only [mem_Ioi, mem_iUnion, mem_Ici]
    exact ⟨fun hx ↦ ((ht.eventually_lt_const hx).exists).imp fun _ ↦ le_of_lt,
      fun ⟨n, hn⟩ ↦ (hl n).1.trans_le hn⟩
  rw [he, Monotone.measure_iUnion fun _ _ hmn ↦ Ici_subset_Ici.mpr (hu.antitone hmn)]
  exact iSup_le fun n ↦ measure_le_of_upperQuantile_lt (hl n).1

end Quantile

section Laws

variable {P : ∀ n, Θ n → Measure (Ω n)} [∀ n θ, IsProbabilityMeasure (P n θ)]
  {D : ∀ n, Θ n → Ω n → ℝ≥0∞} {α c : ℝ≥0∞} {L : ProbabilityMeasure ℝ≥0∞}

private noncomputable def law (P : ∀ n, Θ n → Measure (Ω n))
    [∀ n θ, IsProbabilityMeasure (P n θ)] (D : ∀ n, Θ n → Ω n → ℝ≥0∞) (n : ℕ) (θ : Θ n) :
    ProbabilityMeasure ℝ≥0∞ :=
  ⟨(P n θ).map (D n θ), inferInstance⟩

private theorem law_apply (hD : ∀ n θ, AEMeasurable (D n θ) (P n θ)) (n : ℕ) (θ : Θ n)
    {s : Set ℝ≥0∞} (hs : MeasurableSet s) :
    (law P D n θ : Measure ℝ≥0∞) s = P n θ (D n θ ⁻¹' s) :=
  Measure.map_apply_of_aemeasurable (hD n θ) hs

private theorem mem_limitLaws_iff (hD : ∀ n θ, AEMeasurable (D n θ) (P n θ)) :
    L ∈ limitLaws P D ↔ ∃ (φ : ℕ → ℕ) (θ : ∀ k, Θ (φ k)), StrictMono φ ∧
      Tendsto (fun k ↦ law P D (φ k) (θ k)) atTop (𝓝 L) := by
  have he : (⟨(L : Measure ℝ≥0∞).map id, inferInstance⟩ : ProbabilityMeasure ℝ≥0∞) = L :=
    Subtype.ext Measure.map_id
  refine exists_congr fun φ ↦ exists_congr fun θ ↦ and_congr_right fun _ ↦ ⟨fun h ↦ ?_, fun h ↦ ?_⟩
  · have := h.tendsto
    rw [he] at this
    exact this
  · refine ⟨fun k ↦ hD _ _, aemeasurable_id, ?_⟩
    rw [he]
    exact h

private theorem mem_limitLaws_iff_frequently (hD : ∀ n θ, AEMeasurable (D n θ) (P n θ)) :
    L ∈ limitLaws P D ↔ ∀ U ∈ 𝓝 L, ∃ᶠ n in atTop, ∃ θ, law P D n θ ∈ U := by
  rw [mem_limitLaws_iff hD]
  constructor
  · rintro ⟨φ, θ, hφ, ht⟩ U hU
    exact hφ.tendsto_atTop.frequently ((ht.eventually hU).mono fun k hk ↦ ⟨θ k, hk⟩).frequently
  · intro h
    obtain ⟨U, hU⟩ := (𝓝 L).exists_antitone_basis
    obtain ⟨φ, hφ, hk⟩ := extraction_forall_of_frequently fun k ↦ h (U k) (hU.1.mem_of_mem trivial)
    choose θ hθ using hk
    exact ⟨φ, θ, hφ, hU.tendsto hθ⟩

/-- The set of limit laws is closed, by a diagonal argument. -/
theorem isClosed_limitLaws (hD : ∀ n θ, AEMeasurable (D n θ) (P n θ)) :
    IsClosed (limitLaws P D) := by
  rw [← closure_subset_iff_isClosed]
  intro L hL
  rw [mem_limitLaws_iff_frequently hD]
  intro U hU
  obtain ⟨V, hVU, hVo, hLV⟩ := mem_nhds_iff.mp hU
  obtain ⟨L', hV, hL'⟩ := mem_closure_iff.mp hL V hVo hLV
  exact ((mem_limitLaws_iff_frequently hD).mp hL' V (hVo.mem_nhds hV)).mono
    fun n ⟨θ, hθ⟩ ↦ ⟨θ, hVU hθ⟩

/-- Every sequence of truths has a limit law along a further subsequence. -/
private theorem exists_limitLaw (hD : ∀ n θ, AEMeasurable (D n θ) (P n θ)) {φ : ℕ → ℕ}
    (hφ : StrictMono φ) (θ : ∀ k, Θ (φ k)) :
    ∃ L ∈ limitLaws P D, ∃ ψ : ℕ → ℕ, StrictMono ψ ∧
      Tendsto (fun k ↦ law P D (φ (ψ k)) (θ (ψ k))) atTop (𝓝 L) := by
  obtain ⟨L, ψ, hψ, ht⟩ := CompactSpace.tendsto_subseq fun k ↦ law P D (φ k) (θ k)
  exact ⟨L, (mem_limitLaws_iff hD).mpr ⟨φ ∘ ψ, fun k ↦ θ (ψ k), hφ.comp hψ, ht⟩, ψ, hψ, ht⟩

/-- An invalid cutoff `c` gives a limit law with more than `α` on `[c, ∞]`. -/
private theorem exists_limitLaw_of_not_valid (hD : ∀ n θ, AEMeasurable (D n θ) (P n θ))
    (h : ¬ Valid P D α c) : ∃ L ∈ limitLaws P D, α < (L : Measure ℝ≥0∞) (Ici c) := by
  obtain ⟨β, hβ, φ, θ, hφ, hb⟩ := exists_bad_sequence h
  obtain ⟨L, hL, ψ, -, ht⟩ := exists_limitLaw hD hφ θ
  refine ⟨L, hL, hβ.trans_le (le_trans ?_
    (ProbabilityMeasure.limsup_measure_closed_le_of_tendsto ht (isClosed_Ici (a := c))))⟩
  refine le_limsup_of_frequently_le (Eventually.of_forall fun k ↦ ?_).frequently
    (by isBoundedDefault)
  rw [law_apply hD _ _ measurableSet_Ici]
  exact (hb (ψ k)).le.trans (measure_mono fun _ hω ↦ mem_preimage.mpr
    (mem_Ici.mpr (le_of_lt hω)))

/-- **Lemma 1, upper half.** Every cutoff above `cStar` is uniformly valid. -/
theorem valid_of_cStar_lt (hD : ∀ n θ, AEMeasurable (D n θ) (P n θ)) (hc : cStar P D α < c) :
    Valid P D α c := by
  by_contra h
  obtain ⟨L, hL, hlt⟩ := exists_limitLaw_of_not_valid hD h
  exact (measure_le_of_upperQuantile_lt ((le_iSup₂ (f := fun L (_ : L ∈ limitLaws P D) ↦
    upperQuantile α (L : Measure ℝ≥0∞)) L hL).trans_lt hc)).not_gt hlt

/-- **Lemma 1, lower half.** No cutoff below `cStar` is uniformly valid. -/
theorem not_valid_of_lt_cStar (hc : c < cStar P D α) : ¬ Valid P D α c := by
  obtain ⟨L, hc⟩ := lt_iSup_iff.mp hc
  obtain ⟨hL, hq⟩ := lt_iSup_iff.mp hc
  obtain ⟨φ, θ, hφ, ht⟩ := hL
  intro hv
  have ho := ProbabilityMeasure.le_liminf_measure_open_of_tendsto ht.tendsto (isOpen_Ioi (a := c))
  simp only [ProbabilityMeasure.coe_mk, Measure.map_id] at ho
  refine ((lt_measure_of_lt_upperQuantile hq).trans_le
    (ho.trans ((liminf_le_limsup).trans ?_))).not_ge (valid_iff_forall_subseq.mp hv φ θ hφ)
  refine (limsup_congr (Eventually.of_forall fun k ↦ ?_)).le
  exact Measure.map_apply_of_aemeasurable (ht.forall_aemeasurable k) measurableSet_Ioi

/-- `cStar` is the infimum of the uniformly valid cutoffs. -/
theorem cStar_eq_sInf_valid (hD : ∀ n θ, AEMeasurable (D n θ) (P n θ)) :
    cStar P D α = sInf {c | Valid P D α c} := by
  refine le_antisymm (le_sInf fun c hc ↦ not_lt.mp fun h ↦ not_valid_of_lt_cStar h hc) ?_
  exact le_of_forall_gt_imp_ge_of_dense fun c hc ↦ sInf_le (valid_of_cStar_lt hD hc)

/-- **Lemma 1, worst sequence.** If `cStar` is positive, a limit law has mass at least `α`
on `[cStar, ∞]`. -/
theorem exists_worst_limitLaw (hD : ∀ n θ, AEMeasurable (D n θ) (P n θ))
    (h0 : 0 < cStar P D α) :
    ∃ L ∈ limitLaws P D, α ≤ (L : Measure ℝ≥0∞) (Ici (cStar P D α)) := by
  obtain ⟨u, hu, hl, ht⟩ := exists_seq_strictMono_tendsto' h0
  have hex (k : ℕ) : ∃ L ∈ limitLaws P D, u k < upperQuantile α (L : Measure ℝ≥0∞) := by
    obtain ⟨L, h⟩ := lt_iSup_iff.mp (show u k < cStar P D α from (hl k).2)
    exact ⟨L, by simpa using lt_iSup_iff.mp h⟩
  choose L hL hq using hex
  obtain ⟨M, hM, ψ, hψ, hlim⟩ := (isClosed_limitLaws hD).isCompact.tendsto_subseq hL
  refine ⟨M, hM, ?_⟩
  have hk (k : ℕ) : α ≤ (M : Measure ℝ≥0∞) (Ici (u k)) := by
    refine le_trans ?_ (ProbabilityMeasure.limsup_measure_closed_le_of_tendsto hlim
      (isClosed_Ici (a := u k)))
    refine le_limsup_of_frequently_le (Eventually.frequently ?_) (by isBoundedDefault)
    filter_upwards [eventually_ge_atTop k] with j hj
    exact (lt_measure_of_lt_upperQuantile (hq (ψ j))).le.trans (measure_mono fun x hx ↦
      (hu.monotone (hj.trans (hψ.id_le j))).trans (le_of_lt hx))
  have he : Ici (cStar P D α) = ⋂ k, Ici (u k) := by
    ext x
    simp only [mem_Ici, mem_iInter]
    exact ⟨fun hx k ↦ (hl k).2.le.trans hx, fun hx ↦ le_of_tendsto' ht hx⟩
  rw [he, Antitone.measure_iInter (fun _ _ hij ↦ Ici_subset_Ici.mpr (hu.monotone hij))
    (fun _ ↦ measurableSet_Ici.nullMeasurableSet) ⟨0, measure_ne_top _ _⟩]
  exact le_iInf hk

/-- **Lemma 1, last part.** `cStar` itself is valid if no limit law has an atom there. -/
theorem valid_cStar (hD : ∀ n θ, AEMeasurable (D n θ) (P n θ))
    (h : ∀ L ∈ limitLaws P D, (L : Measure ℝ≥0∞) {cStar P D α} = 0) :
    Valid P D α (cStar P D α) := by
  by_contra hv
  obtain ⟨L, hL, hlt⟩ := exists_limitLaw_of_not_valid hD hv
  have hq : upperQuantile α (L : Measure ℝ≥0∞) ≤ cStar P D α :=
    le_iSup₂ (f := fun L (_ : L ∈ limitLaws P D) ↦ upperQuantile α (L : Measure ℝ≥0∞)) L hL
  refine hlt.not_ge ?_
  calc (L : Measure ℝ≥0∞) (Ici (cStar P D α))
      ≤ (L : Measure ℝ≥0∞) (insert (cStar P D α) (Ioi (upperQuantile α (L : Measure ℝ≥0∞)))) :=
        measure_mono fun x hx ↦ (eq_or_lt_of_le (mem_Ici.mp hx)).imp Eq.symm hq.trans_lt
    _ ≤ (L : Measure ℝ≥0∞) {cStar P D α} + α :=
        (measure_union_le {cStar P D α} _).trans (add_le_add le_rfl measure_Ioi_upperQuantile_le)
    _ = α := by rw [h L hL, zero_add]

end Laws

end Asymptotics.Uniform

end
