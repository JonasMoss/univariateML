module
public import Asymptotics.Edge.General
public import Asymptotics.Endpoint.GPDJointLimit
public import Asymptotics.Endpoint.PowerBetaGaussian
public import PaperLib.Probability.FunctionalLimit.PoissonLimit
import Mathlib.Topology.Algebra.Group.Pointwise
import Mathlib.MeasureTheory.Measure.Prokhorov

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal Pointwise
namespace Asymptotics.Twopiece2PoissonWindows

/-- Finite disjoint edge-box counts converge to the actual increments
of the canonical unit-rate Poisson process from PaperLib. -/
theorem grid_counts {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {ν : Measure ℝ} [IsProbabilityMeasure ν]
    {c : ℝ} (h : Edge.EdgeLaw ν c 1) (sample : IIDSample P ν)
    {r : ℕ} (t : Fin (r+1) → ℝ≥0) (ht : Monotone t) (k : Fin r → ℕ) :
    Tendsto (fun n ↦ P.real {w | ∀ j : Fin r, ((Finset.range n).filter
      (fun i ↦ sample.obs i w∈Ioc ((t j.castSucc:ℝ)/(c*n)) ((t j.succ:ℝ)/(c*n)))).card=k j})
      atTop (𝓝 (stdExpSpace.real {w | ∀ j : Fin r,
        stdPoissonProcess (t j.succ) w-stdPoissonProcess (t j.castSucc) w=k j})) := by
  classical
  let a (j : Fin r) : ℝ := t j.castSucc
  let b (j : Fin r) : ℝ := t j.succ
  have hab (j : Fin r) : a j≤b j := by
    exact_mod_cast ht (show j.castSucc≤j.succ by simp [Fin.le_iff_val_le_val])
  have hd (n : ℕ) : Pairwise (fun j k : Fin r ↦ Disjoint
      (Ioc (a j/Edge.scale c 1 n) (b j/Edge.scale c 1 n))
      (Ioc (a k/Edge.scale c 1 n) (b k/Edge.scale c 1 n))) := by
    intro i j hij
    have hpos : 0≤Edge.scale c 1 n := by
      unfold Edge.scale
      positivity [h.coefficient_pos]
    have hdis {i j : Fin r} (hij : i<j) : Disjoint
        (Ioc (a i/Edge.scale c 1 n) (b i/Edge.scale c 1 n))
        (Ioc (a j/Edge.scale c 1 n) (b j/Edge.scale c 1 n)) := by
      have hle : b i≤a j := by
        apply NNReal.coe_le_coe.mpr (ht _)
        simp only [Fin.le_iff_val_le_val,Fin.val_succ,Fin.val_castSucc]
        exact Nat.succ_le_of_lt hij
      rw [Set.disjoint_left]
      intro x hx hy
      exact not_lt_of_ge (hx.2.trans (div_le_div_of_nonneg_right hle hpos)) hy.1
    rcases lt_or_gt_of_ne hij with hij|hij
    · exact hdis hij
    · exact (hdis hij).symm
  have hlim := Edge.box_counts h sample a b (fun _ ↦ NNReal.coe_nonneg _) hab hd k
  have he (n : ℕ) : Edge.scale c 1 n=c*n := by simp [Edge.scale]
  simp_rw [he,Real.rpow_one] at hlim
  let X (j : Fin r) (w : ℕ→ℝ) :=
    stdPoissonProcess (t j.succ) w-stdPoissonProcess (t j.castSucc) w
  have hI := indepFun_stdPoissonProcess_increments ht
  have hprod := (iIndepFun_iff_measure_inter_preimage_eq_mul.mp hI) Finset.univ
    (sets:=fun j ↦ ({k j}:Set ℕ)) (fun _ _ ↦ measurableSet_singleton _)
  have hevent : {w | ∀ j, X j w=k j}=⋂ j ∈ (Finset.univ:Finset (Fin r)), X j ⁻¹' {k j} := by
    ext w
    simp
  have hX (j : Fin r) : HasLaw (X j) (poissonMeasure (t j.succ-t j.castSucc)) stdExpSpace :=
    hasLaw_sub_stdPoissonProcess (ht (show j.castSucc≤j.succ by simp [Fin.le_iff_val_le_val]))
  have hM (j : Fin r) : stdExpSpace (X j ⁻¹' {k j}) =
      (poissonMeasure (t j.succ-t j.castSucc)) {k j} := by
    rw [← Measure.map_apply_of_aemeasurable (hX j).aemeasurable (measurableSet_singleton _),
      (hX j).map_eq]
  have hEq : stdExpSpace {w | ∀ j, X j w=k j} =
      ∏ j : Fin r,(poissonMeasure (t j.succ-t j.castSucc)) {k j} := by
    rw [hevent]
    change stdExpSpace (⋂ j ∈ (Finset.univ:Finset (Fin r)), X j ⁻¹' {k j})=_
    rw [show stdExpSpace (⋂ j ∈ (Finset.univ:Finset (Fin r)), X j ⁻¹' {k j})=
      ∏ j : Fin r,stdExpSpace (X j ⁻¹' {k j}) from hprod]
    simp_rw [hM]
  have hdiff (j : Fin r) : (b j-a j).toNNReal=t j.succ-t j.castSucc := by
    apply NNReal.coe_injective
    rw [Real.coe_toNNReal _ (sub_nonneg.mpr (hab j)), NNReal.coe_sub (ht (show j.castSucc≤j.succ by simp [Fin.le_iff_val_le_val]))]
  simp_rw [hdiff] at hlim
  rw [show stdExpSpace.real {w | ∀ j : Fin r,
    stdPoissonProcess (t j.succ) w-stdPoissonProcess (t j.castSucc) w=k j}=
      ∏ j : Fin r,(poissonMeasure (t j.succ-t j.castSucc)).real {k j} by
    change (stdExpSpace {w | ∀ j, X j w=k j}).toReal=_
    rw [hEq,ENNReal.toReal_prod]; rfl]
  exact hlim


section CompactSums

variable {E : Type*} [AddCommMonoid E] [TopologicalSpace E] [ContinuousAdd E]

/-- Compact sets of sums of at most m marks, by adjoining zero and
forming finite Minkowski sums. -/
def sumWindow (K : Set E) : ℕ → Set E
  | 0 => {0}
  | m+1 => sumWindow K m + (K ∪ {0})

theorem sumWindow_compact {K : Set E} (hK : IsCompact K) (m : ℕ) :
    IsCompact (sumWindow K m) := by
  induction m with
  | zero => exact isCompact_singleton
  | succ m ih =>
    exact ih.add (hK.union isCompact_singleton)

theorem sumWindow_mono (K : Set E) (m : ℕ) :
    sumWindow K m⊆sumWindow K (m+1) := by
  intro x hx
  exact ⟨x,hx,0,Or.inr rfl,add_zero x⟩

theorem sumWindow_mem {ι : Type*} (K : Set E) (f : ι → E)
    (s : Finset ι) (hf : ∀ i∈s, f i∈K) :
    ∑ i∈s,f i ∈ sumWindow K s.card := by
  classical
  induction s using Finset.induction_on with
  | empty => simp [sumWindow]
  | @insert i s hi ih =>
    rw [Finset.sum_insert hi,Finset.card_insert_of_notMem hi]
    exact ⟨∑ j∈s,f j,ih (fun j hj ↦ hf j (Finset.mem_insert_of_mem hj)),
      f i,Or.inl (hf i (Finset.mem_insert_self _ _)),add_comm _ _⟩

theorem sumWindow_le {K : Set E} {m M : ℕ} (h : m≤M) :
    sumWindow K m⊆sumWindow K M := by
  induction h with
  | refl => exact Subset.rfl
  | step _ ih => exact ih.trans (sumWindow_mono _ _)

end CompactSums

variable {T : Type*} [MetricSpace T] [CompactSpace T]
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Tight edge counts and compactness of the individual mark paths
give tightness of the entire continuous criterion contribution, without
a Gaussian increment assumption. -/
theorem compact_mark_tight
    (G : ℕ → Ω → C(T,ℝ)) (hm : ∀ n,AEMeasurable (G n) P)
    (K : Set C(T,ℝ)) (hK : IsCompact K)
    (count : ℕ → Ω → ℕ)
    (ht : ∀ ε> (0:ℝ≥0∞), ∃ M : ℕ, ∀ n, P {w | M<count n w}≤ε)
    (hpath : ∀ n, ∀ᵐ w ∂P, G n w∈sumWindow K (count n w)) :
    IsTightMeasureSet (range (fun n ↦ P.map (G n))) := by
  rw [isTightMeasureSet_iff_exists_isCompact_measure_compl_le]
  intro ε hε
  obtain ⟨M,hM⟩ := ht ε hε
  refine ⟨sumWindow K M,sumWindow_compact hK M,?_⟩
  rintro μ ⟨n,rfl⟩
  rw [Measure.map_apply_of_aemeasurable (hm n) (sumWindow_compact hK M).isClosed.measurableSet.compl]
  refine (measure_mono_ae ?_).trans (hM n)
  filter_upwards [hpath n] with w hw
  intro hbad
  by_contra hn
  exact hbad (sumWindow_le (not_lt.mp hn) hw)


/-- The number of observations in a fixed rescaled edge window is
uniformly bounded in probability (including the finite initial sizes). -/
theorem edge_count_tight {ν : Measure ℝ} [IsProbabilityMeasure ν] {c : ℝ}
    (h : Edge.EdgeLaw ν c 1) (sample : IIDSample P ν) {D : ℝ} (hD : 0≤D) :
    ∀ ε> (0:ℝ≥0∞), ∃ M : ℕ, ∀ n : ℕ,
      P {w | M<((Finset.range n).filter (fun i ↦ sample.obs i w∈Iic (D/Edge.scale c 1 n))).card}≤ε := by
  classical
  let A (n : ℕ) := Iic (D/Edge.scale c 1 n)
  let N (n : ℕ) (w : Ω) := ((Finset.range n).filter (fun i ↦ sample.obs i w∈A n)).card
  have hlim := Edge.scaled_tail_nonneg h D hD
  obtain ⟨B,hB⟩ := (Metric.isBounded_range_of_tendsto _ hlim).exists_norm_le
  let C := max 1 B
  have hC : 0<C := zero_lt_one.trans_le (le_max_left _ _)
  have hE (n : ℕ) : (n:ℝ)*ν.real (A n)≤C := by
    have hh := hB _ (mem_range_self n)
    exact (le_abs_self _).trans (hh.trans (le_max_right _ _))
  have hi (n i : ℕ) : AEMeasurable ((sample.obs i ⁻¹' A n).indicator (fun _ ↦ (1:ℝ≥0∞))) P :=
    aemeasurable_const.indicator₀ ((sample.law i).aemeasurable.nullMeasurable measurableSet_Iic)
  have he (n : ℕ) (w : Ω) : (N n w:ℝ≥0∞)=∑ i∈Finset.range n,
      (sample.obs i ⁻¹' A n).indicator (fun _ ↦ (1:ℝ≥0∞)) w := by
    dsimp [N]
    rw [Finset.card_eq_sum_ite (Finset.filter_subset _ _)]
    push_cast
    apply Finset.sum_congr rfl
    intro i hi
    simp [Finset.mem_filter,hi,indicator]
  have hm (n : ℕ) : AEMeasurable (fun w ↦ (N n w:ℝ≥0∞)) P := by
    simp_rw [he]
    exact Finset.aemeasurable_fun_sum _ fun i _ ↦ hi n i
  have hl (n : ℕ) : (∫⁻ w,(N n w:ℝ≥0∞) ∂P) ≤ ENNReal.ofReal C := by
    simp_rw [he]
    rw [lintegral_finsetSum' _ (fun i _ ↦ hi n i)]
    have hEq (i : ℕ) : (∫⁻ w,(sample.obs i ⁻¹' A n).indicator (fun _ ↦ (1:ℝ≥0∞)) w ∂P)=ν (A n) := by
      rw [show (fun w ↦ (sample.obs i ⁻¹' A n).indicator (fun _ ↦ (1:ℝ≥0∞)) w)=
        (sample.obs i ⁻¹' A n).indicator 1 from rfl,
        lintegral_indicator_one₀ ((sample.law i).aemeasurable.nullMeasurable measurableSet_Iic),
        ← Measure.map_apply_of_aemeasurable (sample.law i).aemeasurable measurableSet_Iic,
        (sample.law i).map_eq]
    simp_rw [hEq,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
    rw [← ENNReal.ofReal_toReal (measure_ne_top ν (A n)),← ENNReal.ofReal_natCast,
      ← ENNReal.ofReal_mul (Nat.cast_nonneg n)]
    exact ENNReal.ofReal_le_ofReal (hE n)
  intro ε hε
  by_cases het : ε=∞
  · exact ⟨0,fun n ↦ by simp [het]⟩
  obtain ⟨M,hM⟩ := exists_nat_gt (C/ε.toReal+1)
  have hMpos : 0<(M:ℝ) := by
    have hn : 0≤C/ε.toReal := div_nonneg hC.le ENNReal.toReal_nonneg
    linarith
  have hMne : (M:ℝ≥0∞)≠0 := by exact_mod_cast (Nat.cast_ne_zero.mp hMpos.ne')
  refine ⟨M,fun n ↦ ?_⟩
  have hmark := meas_ge_le_lintegral_div (hm n) hMne (by simp : (M:ℝ≥0∞)≠∞)
  have hsub : {w | M<N n w}⊆{w | (M:ℝ≥0∞)≤(N n w:ℝ≥0∞)} := by
    intro w hw
    change M<N n w at hw
    change (M:ℝ≥0∞)≤(N n w:ℝ≥0∞)
    exact_mod_cast (le_of_lt hw)
  refine (measure_mono hsub).trans (hmark.trans ((ENNReal.div_le_div (hl n) le_rfl).trans ?_))
  apply (ENNReal.div_le_iff hMne (by simp)).mpr
  rw [← ENNReal.ofReal_toReal het,← ENNReal.ofReal_natCast,← ENNReal.ofReal_mul ENNReal.toReal_nonneg]
  apply ENNReal.ofReal_le_ofReal
  have hepos := ENNReal.toReal_pos hε.ne' het
  have hm' := (div_lt_iff₀ hepos).mp (show C/ε.toReal<(M:ℝ) by linarith)
  nlinarith


/-- Tightness of the full crossing path on every fixed positive-width
compact parameter window, for a continuous compactly supported mark.
The mark itself is a continuous map on the parameter window. -/
theorem edge_mark_path_tight {ν : Measure ℝ} [IsProbabilityMeasure ν] {c : ℝ}
    (h : Edge.EdgeLaw ν c 1) (sample : IIDSample P ν) {D : ℝ} (hD : 0≤D)
    (mark : ℝ → C(T,ℝ)) (hm : Measurable mark) (hc : ContinuousOn mark (Icc 0 D))
    (hz : ∀ u>D, mark u=0) :
    IsTightMeasureSet (range (fun n : ℕ ↦ P.map (fun w ↦
      ∑ i∈Finset.range n,mark (Edge.scale c 1 n*sample.obs i w)))) := by
  classical
  let K := mark '' Icc 0 D
  let count (n : ℕ) (w : Ω) :=
    ((Finset.range n).filter (fun i ↦ sample.obs i w∈Iic (D/Edge.scale c 1 n))).card
  let G (n : ℕ) (w : Ω) := ∑ i∈Finset.range n,mark (Edge.scale c 1 n*sample.obs i w)
  have hK : IsCompact K := isCompact_Icc.image_of_continuousOn hc
  have hG (n : ℕ) : AEMeasurable (G n) P := by
    unfold G
    exact Finset.aemeasurable_fun_sum _ (fun i _ ↦ hm.comp_aemeasurable
      ((sample.law i).aemeasurable.const_mul _))
  apply compact_mark_tight G hG K hK count (edge_count_tight h sample hD)
  intro n
  by_cases hn : n=0
  · subst n
    exact ae_of_all _ fun w ↦ by simp [G,count,sumWindow]
  have hscale : 0<Edge.scale c 1 n := Edge.scale_pos h (Nat.pos_of_ne_zero hn)
  have hobs (i : ℕ) : ∀ᵐ w ∂P, 0<sample.obs i w := ((sample.law i).ae_iff (by fun_prop : Measurable (fun x : ℝ ↦ 0<x))).mpr h.distance_pos
  filter_upwards [ae_all_iff.mpr hobs] with w hw
  let S := (Finset.range n).filter (fun i ↦ sample.obs i w∈Iic (D/Edge.scale c 1 n))
  have he : G n w = ∑ i∈S,mark (Edge.scale c 1 n*sample.obs i w) := by
    unfold G
    rw [Finset.sum_subset (Finset.filter_subset _ _)]
    intro i hi hni
    apply hz
    have hh : D/Edge.scale c 1 n<sample.obs i w := by
      by_contra! hle
      exact hni (Finset.mem_filter.mpr ⟨hi,hle⟩)
    nlinarith [(div_lt_iff₀ hscale).mp hh]
  rw [he]
  apply sumWindow_mem
  intro i hi
  have hle := (Finset.mem_filter.mp hi).2
  exact ⟨_,⟨mul_nonneg hscale.le (hw i).le,by
    have hh := (le_div_iff₀ hscale).mp (show sample.obs i w≤D/Edge.scale c 1 n from hle)
    nlinarith⟩,rfl⟩


/-- A positive continuous one-sided density yields the unit-index
Smith edge used by the compact marked-process results. -/
theorem half_density_edge {p : ℝ→ℝ} (hp : Continuous p) (hn : ∀ x, 0≤p x)
    (hc : 0<p 0) (ν : Measure ℝ)
    (hν : ν=(volume.restrict (Ioi (0:ℝ))).withDensity (fun x ↦ ENNReal.ofReal (p x))) :
    Edge.EdgeLaw ν (p 0) 1 := by
  refine ⟨by norm_num,hc,?_,?_⟩
  · rw [hν,ae_withDensity_iff hp.measurable.ennreal_ofReal]
    filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
    exact fun _ ↦ hx
  · have hd : HasDerivAt (fun d : ℝ ↦ ∫ x in (0:ℝ)..d,p x) (p 0) 0 :=
      intervalIntegral.integral_hasDerivAt_right (hp.intervalIntegrable 0 0)
        hp.aestronglyMeasurable.stronglyMeasurableAtFilter hp.continuousAt
    apply hd.tendsto_slope_zero_right.congr'
    filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with d hd'
    have hpos : 0<d := hd'
    have hi : IntegrableOn p (Ioc (0:ℝ) d) :=
      hp.integrableOn_Icc.mono_set Ioc_subset_Icc_self
    have he : ν.real (Iic d)=∫ x in (0:ℝ)..d,p x := by
      rw [hν,measureReal_def,withDensity_apply _ measurableSet_Iic,
        Measure.restrict_restrict measurableSet_Iic]
      rw [show Iic d ∩ Ioi (0:ℝ)=Ioc 0 d by ext x; simp [and_comm]]
      rw [← ofReal_integral_eq_lintegral_ofReal hi (ae_of_all _ hn),
        ENNReal.toReal_ofReal (integral_nonneg_of_ae (ae_of_all _ hn)),
        intervalIntegral.integral_of_le hpos.le]
    simp [he,Real.rpow_one,smul_eq_mul,div_eq_mul_inv,mul_comm]

#print axioms ProbabilityTheory.hasLaw_sub_stdPoissonProcess
#print axioms ProbabilityTheory.indepFun_stdPoissonProcess_increments
#print axioms grid_counts

end Asymptotics.Twopiece2PoissonWindows
