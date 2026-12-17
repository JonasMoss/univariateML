module

public import Mathlib.MeasureTheory.Function.ConvergenceInMeasure
public import Mathlib.MeasureTheory.Function.ConvergenceInDistribution
public import Mathlib.MeasureTheory.Measure.FiniteMeasureProd
public import Mathlib.MeasureTheory.Measure.RegularityCompacts
public import Mathlib.MeasureTheory.Integral.Indicator

set_option linter.style.header false

/-!
# Measurable observables of a coupling with common law

A coupling of observations converging almost surely preserves convergence
in probability under every measurable observable if their laws are all the
same. Restrict the graph of the observable to a compact subset, then
project pairs of points with separated outputs. This gives a closed set
avoiding the diagonal.

## Deviations

The observation and output spaces are Polish. The coupling may be
dependent. The common-law assumption is essential here.
-/

public section

open MeasureTheory Filter Topology Set
open scoped ENNReal

namespace Asymptotics.IIDMixing

theorem measurable_coupling {Ω X E : Type*} [MeasurableSpace Ω]
    [TopologicalSpace X] [PolishSpace X] [MeasurableSpace X] [BorelSpace X]
    [MetricSpace E] [PolishSpace E] [MeasurableSpace E] [BorelSpace E]
    {P : Measure Ω} [IsFiniteMeasure P] {Q : Measure X} [IsFiniteMeasure Q]
    {U : ℕ → Ω → X} {V : Ω → X} (hU : ∀ n, MeasurePreserving (U n) P Q)
    (hV : MeasurePreserving V P Q)
    (h : ∀ᵐ ω ∂P, Tendsto (fun n ↦ U n ω) atTop (𝓝 (V ω)))
    {Y : X → E} (hY : Measurable Y) :
    TendstoInMeasure P (fun n ω ↦ Y (U n ω)) atTop (fun ω ↦ Y (V ω)) := by
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  apply ENNReal.tendsto_nhds_zero.mpr
  intro δ hδ
  let G := fun x : X ↦ (x, Y x)
  let A : Set (X × E) := {z | Y z.1 = z.2}
  have hm : Measurable G := measurable_id.prodMk hY
  have hA : MeasurableSet A := measurableSet_eq_fun (hY.comp measurable_fst) measurable_snd
  have hd := ENNReal.half_pos hδ.ne'
  obtain ⟨K, hKA, hK, hsmall⟩ := hA.exists_isCompact_sdiff_lt
    (measure_ne_top (Q.map G) A) (ENNReal.half_pos hd.ne').ne'
  have hbad {f : Ω → X} (hf : MeasurePreserving f P Q) :
      P {ω | G (f ω) ∉ K} ≤ δ / 2 / 2 := by
    rw [Measure.map_apply hm (hA.diff hK.measurableSet), ← hf.map_eq,
      Measure.map_apply hf.measurable ((hA.diff hK.measurableSet).preimage hm)] at hsmall
    exact (measure_mono (fun ω hω ↦ show G (f ω) ∈ A \ K from ⟨rfl, hω⟩)).trans hsmall.le
  let B : Set (X × X) := (fun p : (X × E) × (X × E) ↦ (p.1.1, p.2.1)) ''
    ((K ×ˢ K) ∩ {p | ε ≤ dist p.1.2 p.2.2})
  have hB : IsClosed B := by
    apply IsCompact.isClosed
    apply IsCompact.image _ (by fun_prop)
    exact (hK.prod hK).inter_right (isClosed_le continuous_const (by fun_prop))
  have hdiag (x : X) : (x, x) ∉ B := by
    rintro ⟨⟨⟨u, y⟩, ⟨v, z⟩⟩, ⟨⟨hu, hv⟩, hsep⟩, he⟩
    have hy : Y u = y := hKA hu
    have hz : Y v = z := hKA hv
    change (u, v) = (x, x) at he
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj he
    change ε ≤ dist y z at hsep
    rw [← hy, ← hz, dist_self] at hsep
    exact hε.not_ge hsep
  let D := fun n ↦ {ω | (U n ω, V ω) ∈ B}
  have hD : Tendsto (fun n ↦ P (D n)) atTop (𝓝 0) := by
    rw [← measure_empty (μ := P)]
    apply tendsto_measure_of_ae_tendsto_indicator_of_isFiniteMeasure atTop MeasurableSet.empty
      (fun n ↦ hB.measurableSet.preimage ((hU n).measurable.prodMk hV.measurable))
    filter_upwards [h] with ω hω
    have hpair := hω.prodMk_nhds (tendsto_const_nhds (x := V ω))
    filter_upwards [hpair.eventually (hB.isOpen_compl.mem_nhds (hdiag _))] with n hn
    exact iff_of_false hn (notMem_empty _)
  filter_upwards [hD.eventually (gt_mem_nhds hd)] with n hn
  refine le_trans (measure_mono (t := D n ∪ ({ω | G (U n ω) ∉ K} ∪ {ω | G (V ω) ∉ K})) ?_) ?_
  · intro ω hω
    by_cases h₁ : G (U n ω) ∈ K
    · by_cases h₂ : G (V ω) ∈ K
      · exact Or.inl ⟨(G (U n ω), G (V ω)), ⟨⟨h₁, h₂⟩, hω⟩, rfl⟩
      · exact Or.inr (Or.inr h₂)
    · exact Or.inr (Or.inl h₁)
  · refine (measure_union_le _ _).trans ?_
    have hsum := (measure_union_le _ _).trans (add_le_add (hbad (hU n)) (hbad hV))
    rw [ENNReal.add_halves] at hsum
    exact (add_le_add hn.le hsum).trans_eq (ENNReal.add_halves _)

/-- A statistic with a weak limit is asymptotically independent of any
fixed measurable observable if its input admits the following coupling.
The input converges to a first copy, while the statistic changes by
a negligible amount compared to evaluation on an independent second copy. -/
theorem joint_of_splice_inMeasure {X E F : Type*}
    [TopologicalSpace X] [PolishSpace X] [MeasurableSpace X] [BorelSpace X]
    [NormedAddCommGroup E] [PolishSpace E] [MeasurableSpace E] [BorelSpace E]
    [NormedAddCommGroup F] [SecondCountableTopology F] [MeasurableSpace F] [BorelSpace F]
    {P : Measure X} [IsProbabilityMeasure P] {Q : Measure F} [IsProbabilityMeasure Q]
    {U : ℕ → X → X} {V W : X → X} (hU : ∀ n, MeasurePreserving (U n) P P)
    (hV : MeasurePreserving V P P) (hW : Measurable W)
    (hind : P.map (fun w ↦ (V w, W w)) = P.prod P)
    (hu : ∀ᵐ w ∂P, Tendsto (fun n ↦ U n w) atTop (𝓝 (V w)))
    {Z : ℕ → X → F} (hZ : ∀ n, Measurable (Z n))
    (hclt : TendstoInDistribution Z atTop id (fun _ ↦ P) Q)
    (hright : TendstoInMeasure P (fun n w ↦ Z n (U n w) - Z n (W w)) atTop (fun _ ↦ 0))
    {Y : X → E} (hY : Measurable Y) :
    TendstoInDistribution (fun n w ↦ (Y w, Z n w)) atTop
      (fun z : X × F ↦ (Y z.1, z.2)) (fun _ ↦ P) (P.prod Q) := by
  let A (n : ℕ) (w : X) := (Y (V w), Z n (W w))
  let B (n : ℕ) (w : X) := (Y (U n w), Z n (U n w))
  let T (z : X × F) := (Y z.1, z.2)
  have hT : Measurable T := (hY.comp measurable_fst).prodMk measurable_snd
  have hA (n : ℕ) : Measurable (A n) :=
    (hY.comp hV.measurable).prodMk ((hZ n).comp hW)
  have hB (n : ℕ) : Measurable (B n) :=
    (hY.prodMk (hZ n)).comp (hU n).measurable
  have hprod : TendstoInDistribution A atTop T (fun _ ↦ P) (P.prod Q) := by
    refine ⟨fun n ↦ (hA n).aemeasurable, hT.aemeasurable, ?_⟩
    let R : ProbabilityMeasure E :=
      ⟨P.map Y, (Measure.isProbabilityMeasure_map_iff hY.aemeasurable).mpr inferInstance⟩
    have H := ProbabilityMeasure.continuous_prod.continuousAt.tendsto.comp
      ((tendsto_const_nhds (x := R) (f := atTop)).prodMk_nhds hclt.tendsto)
    have he : (⟨(P.prod Q).map T, inferInstance⟩ : ProbabilityMeasure (E × F)) =
        ProbabilityMeasure.prod R (⟨Q.map id, inferInstance⟩ : ProbabilityMeasure F) := by
      apply Subtype.ext
      exact (Measure.map_prod_map P Q hY measurable_id).symm
    rw [he]
    apply H.congr
    intro n
    apply Subtype.ext
    change (P.map Y).prod (P.map (Z n)) =
      P.map ((Prod.map Y (Z n)) ∘ (fun w ↦ (V w, W w)))
    rw [← Measure.map_map (hY.prodMap (hZ n)) (hV.measurable.prodMk hW), hind,
      Measure.map_prod_map P P hY (hZ n)]
  have hleft := measurable_coupling hU hV hu hY
  have hsub : TendstoInMeasure P (B - A) atTop 0 := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    have h₁ := tendstoInMeasure_iff_norm.mp hleft ε hε
    have h₂ := tendstoInMeasure_iff_norm.mp hright ε hε
    simp only [sub_zero] at h₂
    have hsum := h₁.add h₂
    rw [zero_add] at hsum
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hsum
      (fun _ ↦ zero_le) (fun n ↦ ?_)
    refine le_trans (measure_mono ?_) (measure_union_le _ _)
    intro w hw
    change ε ≤ ‖B n w - A n w - 0‖ at hw
    rw [sub_zero, Prod.norm_def, le_max_iff] at hw
    exact hw
  have hlim := tendstoInDistribution_of_tendstoInMeasure_sub B T hprod hsub
    (fun n ↦ (hB n).aemeasurable)
  refine ⟨fun n ↦ (hY.prodMk (hZ n)).aemeasurable, hT.aemeasurable, hlim.tendsto.congr ?_⟩
  intro n
  apply Subtype.ext
  change P.map ((fun w ↦ (Y w, Z n w)) ∘ U n) = P.map (fun w ↦ (Y w, Z n w))
  rw [← Measure.map_map (hY.prodMk (hZ n)) (hU n).measurable, (hU n).map_eq]

/-- A pathwise splice estimate also gives the required convergence in probability. -/
theorem joint_of_splice {X E F : Type*}
    [TopologicalSpace X] [PolishSpace X] [MeasurableSpace X] [BorelSpace X]
    [NormedAddCommGroup E] [PolishSpace E] [MeasurableSpace E] [BorelSpace E]
    [NormedAddCommGroup F] [SecondCountableTopology F] [MeasurableSpace F] [BorelSpace F]
    {P : Measure X} [IsProbabilityMeasure P] {Q : Measure F} [IsProbabilityMeasure Q]
    {U : ℕ → X → X} {V W : X → X} (hU : ∀ n, MeasurePreserving (U n) P P)
    (hV : MeasurePreserving V P P) (hW : Measurable W)
    (hind : P.map (fun w ↦ (V w, W w)) = P.prod P)
    (hu : ∀ᵐ w ∂P, Tendsto (fun n ↦ U n w) atTop (𝓝 (V w)))
    {Z : ℕ → X → F} (hZ : ∀ n, Measurable (Z n))
    (hclt : TendstoInDistribution Z atTop id (fun _ ↦ P) Q)
    (hdiff : ∀ᵐ w ∂P, Tendsto (fun n ↦ Z n (U n w) - Z n (W w)) atTop (𝓝 0))
    {Y : X → E} (hY : Measurable Y) :
    TendstoInDistribution (fun n w ↦ (Y w, Z n w)) atTop
      (fun z : X × F ↦ (Y z.1, z.2)) (fun _ ↦ P) (P.prod Q) := by
  refine joint_of_splice_inMeasure hU hV hW hind hu hZ hclt ?_ hY
  exact tendstoInMeasure_of_tendsto_ae (fun n ↦
    (((hZ n).comp (hU n).measurable).sub ((hZ n).comp hW)).aestronglyMeasurable) hdiff

end Asymptotics.IIDMixing

end
