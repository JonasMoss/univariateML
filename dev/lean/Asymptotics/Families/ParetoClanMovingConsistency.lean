module

public import Asymptotics.Families.ParetoClanMovingLaw
public import Asymptotics.Families.LocalRootDensityRatio
import all Asymptotics.Families.LocalRootDensityRatio

set_option linter.style.header false
set_option linter.unusedSectionVars false

@[expose] public section
open Set Filter Topology MeasureTheory
open scoped ENNReal

namespace Asymptotics.ParetoClanMoving

variable {Ω E : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  [NormedAddCommGroup E] [NormedSpace ℝ E] [MeasurableSpace E] [BorelSpace E]
  [SecondCountableTopology E]

noncomputable def sliceLaw (chart : E → Param) (p : E) : Measure ℝ :=
  law (chart p).1 ((chart p).2 3) ((chart p).2 0) ((chart p).2 1) ((chart p).2 2)

noncomputable def sliceLog (chart : E → Param) (x : ℝ) (q : E) : EReal :=
  LocalRootExtended.densityLog (D x (chart q))

/-- Compact extended-real consistency for every held-coordinate slice of
the regular Feller--Pareto clan. Holding lower beta shape at one gives
Pareto IV; holding both beta shapes at one gives Pareto III. No
global maximizer or global confinement hypothesis is used. -/
theorem compact_consistent_slice (chart : E → Param) (hc : Continuous chart)
    (hinj : Function.Injective chart) {K : Set E} (hK : IsCompact K)
    (hKD : ∀ q∈K, chart q∈domain) {p : E} (hp : p∈K)
    (s : IIDSample P (sliceLaw chart p)) (m : EstimatorSequence Ω E)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w,0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s (sliceLog chart) K m slack) :
    Consistent P m.estimate p := by
  have hpd := hKD p hp
  have hm' (q : E) (hq : q∈K) : Measurable (fun x ↦ D x (chart q)) :=
    (continuous_density (hKD q hq)).measurable
  let : IsProbabilityMeasure (sliceLaw chart p) :=
    law_probability _ hpd.1.1 hpd.1.2.1 hpd.1.2.2.1
  have hGKD : chart '' K⊆domain := by
    rintro _ ⟨q,hq,rfl⟩
    exact hKD q hq
  obtain ⟨G,hGm,hGn,hGi,hG⟩ := density_envelope (hK.image hc)
    (Nonempty.image chart ⟨p,hp⟩) hGKD
  have hpos : ∀ᵐ x ∂(sliceLaw chart p), 0 < D x (chart p) := by
    change ∀ᵐ x ∂(volume.withDensity (fun x ↦ ENNReal.ofReal (D x (chart p)))), _
    apply (ae_withDensity_iff (hm' p hp).ennreal_ofReal).mpr
    exact ae_of_all _ fun _ h ↦ ENNReal.ofReal_ne_zero_iff.mp h
  have ht : ∀ᵐ x ∂(sliceLaw chart p), sliceLog chart x p = (Real.log (D x (chart p)):EReal) := by
    filter_upwards [hpos] with x hx
    simp [sliceLog,LocalRootExtended.densityLog,hx]
  apply LocalRootExtended.consistent_of_exclusion s hp ht ?_ m slack hs0 hs hm
  intro ε hε
  have hA : IsCompact (K∩{q | ε≤dist q p}) :=
    hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have hnot : p∉K∩{q | ε≤dist q p} := by simp [hε]
  let : IsProbabilityMeasure (volume.withDensity (fun x ↦ ENNReal.ofReal (D x (chart p)))) :=
    inferInstanceAs (IsProbabilityMeasure (sliceLaw chart p))
  exact LocalRootExtended.compact_excludes_of_density
    (f:=fun x q ↦ D x (chart q)) s hA inter_subset_left hp hnot hm'
    (fun q hq x ↦ density_nonneg _ _ _ _ _ _)
    (fun q hq ↦ density_integrable _ (hKD q hq).1.1 (hKD q hq).1.2.1 (hKD q hq).1.2.2.1)
    (fun x ↦ (continuousOn_parameter x).comp hc.continuousOn hKD)
    (truth_log_integrable hpd) hGm hGn hGi
    (fun x q hq ↦ hG x (chart q) ⟨q,hq,rfl⟩)
    (fun q hq hne hEq ↦ hne (hinj (identifiable hpd (hKD q hq) hEq).symm))

/-- A consistent compact near maximizer is in the neighbourhood interior
with probability tending to one. This does not yet assert root-n
localization, or stationarity for approximate fits. -/
theorem compact_interior_slice (chart : E → Param) (hc : Continuous chart)
    (hinj : Function.Injective chart) {K : Set E} (hK : IsCompact K)
    (hKD : ∀ q∈K, chart q∈domain) {p : E} (hp : p∈interior K)
    (s : IIDSample P (sliceLaw chart p)) (m : EstimatorSequence Ω E)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w,0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s (sliceLog chart) K m slack) :
    Consistent P m.estimate p ∧
      Tendsto (fun n ↦ P {w | m.estimate n w∉interior K}) atTop (𝓝 0) := by
  have hcons := compact_consistent_slice chart hc hinj hK hKD (interior_subset hp)
    s m slack hs0 hs hm
  refine ⟨hcons,?_⟩
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp (isOpen_interior.mem_nhds hp)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    ((tendstoInMeasure_iff_dist.mp hcons) r hr) (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ measure_mono fun w hw ↦ by
    change r ≤ dist (m.estimate n w) p
    apply le_of_not_gt
    intro h
    exact hw (hsub h)


/-- Any exact extended-log maximum over a compact neighbourhood with a
positive-likelihood comparator is strictly feasible. Its real-log
restriction is a local maximum in the open feasible region. -/
theorem real_localMax_of_compact {K : Set E} {q p : E} (hq : q∈interior K)
    (hp : p∈K) (chart : E → Param) (hc : Continuous chart)
    (hKD : ∀ z∈K, chart z∈domain) {n : ℕ} (x : ℕ → ℝ)
    (hpos : ∀ i∈Finset.range n, 0<D (x i) (chart p))
    (hm : IsMaxOn (fun z ↦ ∑ i∈Finset.range n,sliceLog chart (x i) z) K q) :
    (∀ i∈Finset.range n, 0<D (x i) (chart q)) ∧
      IsLocalMax (fun z ↦ ∑ i∈Finset.range n, Real.log (D (x i) (chart z))) q := by
  have hsum : (∑ i∈Finset.range n,sliceLog chart (x i) p) =
      ((∑ i∈Finset.range n, Real.log (D (x i) (chart p))):ℝ) := by
    rw [Frechet.coe_sum_ereal]
    apply Finset.sum_congr rfl
    intro i hi
    simp [sliceLog,LocalRootExtended.densityLog,hpos i hi]
  have hqpos (i : ℕ) (hi : i∈Finset.range n) : 0<D (x i) (chart q) := by
    by_contra h
    have hz : sliceLog chart (x i) q=⊥ := by
      simp [sliceLog,LocalRootExtended.densityLog,h]
    have hbot : (∑ j∈Finset.range n,sliceLog chart (x j) q)=⊥ := by
      rw [← Finset.sum_erase_add _ _ hi,hz,EReal.add_bot]
    have hb : (∑ i∈Finset.range n,sliceLog chart (x i) p) ≤
        (∑ i∈Finset.range n,sliceLog chart (x i) q) := hm hp
    rw [hsum,hbot] at hb
    exact EReal.coe_ne_bot _ (le_bot_iff.mp hb)
  refine ⟨hqpos,?_⟩
  have hKn : K∈𝓝 q := mem_interior_iff_mem_nhds.mp hq
  have hG (i : ℕ) (hi : i∈Finset.range n) : ∀ᶠ z in 𝓝 q, 0<D (x i) (chart z) := by
    have hcont : ContinuousOn (fun z ↦ D (x i) (chart z)) K :=
      (continuousOn_parameter (x i)).comp hc.continuousOn hKD
    exact ((hcont q (interior_subset hq)).continuousAt hKn).eventually (Ioi_mem_nhds (hqpos i hi))
  have hall : ∀ᶠ z in 𝓝 q, ∀ i∈Finset.range n, 0<D (x i) (chart z) :=
    (Finset.eventually_all _).mpr hG
  filter_upwards [hKn,hall] with z hz hzpos
  have hs (v : E) (hv : ∀ i∈Finset.range n,0<D (x i) (chart v)) :
      (∑ i∈Finset.range n,sliceLog chart (x i) v) =
        ((∑ i∈Finset.range n,Real.log (D (x i) (chart v))):ℝ) := by
    rw [Frechet.coe_sum_ereal]
    apply Finset.sum_congr rfl
    intro i hi
    simp [sliceLog,LocalRootExtended.densityLog,hv i hi]
  have hb : (∑ i∈Finset.range n,sliceLog chart (x i) z) ≤
      (∑ i∈Finset.range n,sliceLog chart (x i) q) := hm hz
  rw [hs z hzpos,hs q hqpos] at hb
  exact EReal.coe_le_coe_iff.mp hb

/-- Exact compact fits in the regular Pareto clan are strictly feasible
local maxima with probability tending to one. This applies to arbitrary
continuous injective held-coordinate charts, and does not assert a
Gaussian limit. -/
theorem exact_localMax_event (chart : E → Param) (hc : Continuous chart)
    (hinj : Function.Injective chart) {K : Set E} (hK : IsCompact K)
    (hKD : ∀ q∈K, chart q∈domain) {p : E} (hp : p∈interior K)
    (s : IIDSample P (sliceLaw chart p)) (m : EstimatorSequence Ω E)
    (hm : Frechet.ExtendedMaximizes s (sliceLog chart) K m) :
    Tendsto (fun n ↦ P {w | ¬ ((∀ i∈Finset.range n, 0<D (s.obs i w) (chart (m.estimate n w))) ∧
      IsLocalMax (fun z ↦ ∑ i∈Finset.range n,Real.log (D (s.obs i w) (chart z))) (m.estimate n w))})
      atTop (𝓝 0) := by
  have hs : TendstoInMeasure P (fun (_ : ℕ) (_ : Ω) ↦ (0:ℝ)) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_dist]
    intro ε hε
    have hn : ¬ ε ≤ 0 := not_le.mpr hε
    simpa [hn] using (tendsto_const_nhds : Tendsto (fun _ : ℕ ↦ (0:ℝ≥0∞)) atTop (𝓝 0))
  have hI := (compact_interior_slice chart hc hinj hK hKD hp s m (fun _ _ ↦ 0)
    (fun _ _ ↦ le_rfl) hs hm.near_zero).2
  let T : Set Ω := {w | ∀ i : ℕ, 0<D (s.obs i w) (chart p)}
  have ht : ∀ᵐ x ∂(sliceLaw chart p), 0<D x (chart p) := by
    change ∀ᵐ x ∂(volume.withDensity (fun x ↦ ENNReal.ofReal (D x (chart p)))), _
    apply (ae_withDensity_iff (continuous_density (hKD p (interior_subset hp))).measurable.ennreal_ofReal).mpr
    exact ae_of_all _ fun _ h ↦ ENNReal.ofReal_ne_zero_iff.mp h
  have hT : P Tᶜ=0 := by
    apply mem_ae_iff.mp
    apply ae_all_iff.mpr
    intro i
    have h := ht
    rw [← (s.law i).map_eq] at h
    exact ae_of_ae_map (s.law i).aemeasurable h
  let F (n : ℕ) : Set Ω := {w | m.estimate n w∈K ∧
    IsMaxOn (fun q ↦ ∑ i∈Finset.range n,sliceLog chart (s.obs i w) q) K (m.estimate n w)}
  have hF : Tendsto (fun n ↦ P (F n)ᶜ) atTop (𝓝 0) := hm
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa using hI.add hF) (Eventually.of_forall fun _ ↦ bot_le) ?_
  refine Eventually.of_forall fun n ↦ ?_
  calc
    _ ≤ P (({w | m.estimate n w∉interior K} ∪ (F n)ᶜ) ∪ Tᶜ) := by
      apply measure_mono
      intro w hw
      by_contra h
      have hi : m.estimate n w∈interior K := by
        by_contra h'; exact h (Or.inl (Or.inl h'))
      have hf : w∈F n := by
        by_contra h'; exact h (Or.inl (Or.inr h'))
      have ht' : w∈T := by
        by_contra h'; exact h (Or.inr h')
      exact hw (real_localMax_of_compact hi (interior_subset hp) chart hc hKD
        (fun i ↦ s.obs i w) (fun i _ ↦ ht' i) hf.2)
    _ ≤ P {w | m.estimate n w∉interior K}+P (F n)ᶜ+P Tᶜ :=
      (measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)
    _ = _ := by rw [hT,add_zero]

end Asymptotics.ParetoClanMoving
end
