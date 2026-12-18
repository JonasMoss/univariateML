module
public import Asymptotics.Families.Rate2UniformCounts
public import Asymptotics.Families.Twopiece2PoissonWindows
import all Asymptotics.Endpoint.PowerBeta
import all Asymptotics.Edge.PoissonWindow
import Mathlib.Topology.MetricSpace.Thickening

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.Rate2JointGrid
open Threshold Endpoint Rate2UniformCounts

abbrev RacePair := (ℕ→ℝ) × (ℕ→ℝ)
noncomputable def racePairLaw : Measure RacePair := stdExpSpace.prod stdExpSpace
instance : IsProbabilityMeasure racePairLaw := by unfold racePairLaw; infer_instance

noncomputable def raceCounts {r : ℕ} (t : Fin (r+1)→ℝ≥0) (z : RacePair) (j : Bool×Fin r) :=
  let w := if j.1 then z.2 else z.1
  stdPoissonProcess (t j.2.succ) w-stdPoissonProcess (t j.2.castSucc) w

theorem raceCounts_measurable {r : ℕ} (t : Fin (r+1)→ℝ≥0) :
    Measurable (raceCounts t) := by
  apply Measurable.of_eval
  rintro ⟨b,i⟩
  cases b
  · exact ((measurable_stdPoissonProcess _).sub (measurable_stdPoissonProcess _)).comp measurable_fst
  · exact ((measurable_stdPoissonProcess _).sub (measurable_stdPoissonProcess _)).comp measurable_snd

theorem one_race_mass {r : ℕ} (t : Fin (r+1)→ℝ≥0) (ht : Monotone t)
    (k : Fin r→ℕ) :
    stdExpSpace.real {w | ∀ j, stdPoissonProcess (t j.succ) w-stdPoissonProcess (t j.castSucc) w=k j} =
      ∏ j : Fin r,(poissonMeasure (t j.succ-t j.castSucc)).real {k j} := by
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
  change (stdExpSpace {w | ∀ j, X j w=k j}).toReal=_
  rw [hevent]
  change (stdExpSpace (⋂ j ∈ (Finset.univ:Finset (Fin r)), X j ⁻¹' {k j})).toReal=_
  rw [show stdExpSpace (⋂ j ∈ (Finset.univ:Finset (Fin r)), X j ⁻¹' {k j})=
      ∏ j : Fin r,stdExpSpace (X j ⁻¹' {k j}) from hprod]
  simp_rw [hM, ENNReal.toReal_prod, measureReal_def]

theorem raceCounts_mass {r : ℕ} (t : Fin (r+1)→ℝ≥0) (ht : Monotone t)
    (k : Bool×Fin r→ℕ) :
    racePairLaw.real {z | raceCounts t z=k}=
      ∏ j : Bool×Fin r,(poissonMeasure (t j.2.succ-t j.2.castSucc)).real {k j} := by
  let A (b : Bool) : Set (ℕ→ℝ) :=
    {w | ∀ j, stdPoissonProcess (t j.succ) w-stdPoissonProcess (t j.castSucc) w=k (b,j)}
  have he : {z | raceCounts t z=k}= A false ×ˢ A true := by
    ext z
    simp only [mem_setOf_eq,mem_prod,funext_iff,A]
    constructor
    · intro h
      exact ⟨fun j ↦ h (false,j),fun j ↦ h (true,j)⟩
    · rintro ⟨hL,hR⟩ ⟨b,j⟩
      cases b
      · exact hL j
      · exact hR j
  rw [he,racePairLaw,measureReal_prod_prod,one_race_mass t ht,one_race_mass t ht,Fintype.prod_prod_type]
  simp [Fintype.prod_bool, mul_comm]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

open Classical in
noncomputable def sampleCounts {r : ℕ} (s : IIDSample P (uniformLaw 0 1))
    (t : Fin (r+1)→ℝ≥0) (n : ℕ) (ω : Ω) (j : Bool×Fin r) : ℕ :=
  ((Finset.range n).filter (fun i ↦ s.obs i ω∈Rate2UniformCounts.box
    (fun i ↦ (t i.castSucc:ℝ)) (fun i ↦ (t i.succ:ℝ)) n j)).card

theorem sampleCounts_measurable {r : ℕ} (s : IIDSample P (uniformLaw 0 1))
    (t : Fin (r+1)→ℝ≥0) (n : ℕ) : AEMeasurable (sampleCounts s t n) P := by
  classical
  apply AEMeasurable.of_eval
  rintro ⟨b,j⟩
  unfold sampleCounts
  simp_rw [Finset.card_filter]
  apply Finset.aemeasurable_fun_sum
  intro i _
  have hB : MeasurableSet (Rate2UniformCounts.box (fun i ↦ (t i.castSucc:ℝ)) (fun i ↦ (t i.succ:ℝ)) n (b,j)) := by
    cases b
    · exact measurableSet_Ioc.inter measurableSet_Iio
    · exact (measurableSet_Ioc.inter measurableSet_Iio).preimage (by fun_prop)
  exact (measurable_const.piecewise hB measurable_const).comp_aemeasurable (s.law i).aemeasurable

theorem sampleCounts_mass {r : ℕ} (s : IIDSample P (uniformLaw 0 1))
    (t : Fin (r+1)→ℝ≥0) (ht : Monotone t) (k : Bool×Fin r→ℕ) :
    Tendsto (fun n ↦ P.real {ω | sampleCounts s t n ω=k}) atTop
      (𝓝 (racePairLaw.real {z | raceCounts t z=k})) := by
  let a (j : Fin r) : ℝ := t j.castSucc
  let b (j : Fin r) : ℝ := t j.succ
  have hab (j : Fin r) : a j≤b j := by
    exact_mod_cast ht (show j.castSucc≤j.succ by simp [Fin.le_iff_val_le_val])
  have hd : Pairwise (fun j k : Fin r ↦ Disjoint (Ioc (a j) (b j)) (Ioc (a k) (b k))) := by
    intro j k hjk
    have h {i j : Fin r} (hij : i<j) : Disjoint (Ioc (a i) (b i)) (Ioc (a j) (b j)) := by
      have hle : b i≤a j := by
        apply NNReal.coe_le_coe.mpr (ht _)
        simp only [Fin.le_iff_val_le_val,Fin.val_succ,Fin.val_castSucc]
        exact Nat.succ_le_of_lt hij
      exact disjoint_left.mpr fun _ x y ↦ not_lt_of_ge (x.2.trans hle) y.1
    rcases lt_or_gt_of_ne hjk with hlt|hlt
    · exact h hlt
    · exact (h hlt).symm
  have H := marked_box_counts s a b (fun _ ↦ NNReal.coe_nonneg _) hab hd k
  have he (j : Fin r) : (b j-a j).toNNReal=t j.succ-t j.castSucc := by
    apply NNReal.coe_injective
    rw [Real.coe_toNNReal _ (sub_nonneg.mpr (hab j)),NNReal.coe_sub (ht (show j.castSucc≤j.succ by simp [Fin.le_iff_val_le_val]))]
  simp_rw [he] at H
  rw [raceCounts_mass t ht]
  simpa only [funext_iff,sampleCounts,a,b] using H

/-- Every fixed event of the two-sided finite grid converges to its
probability under two independent unit-rate Poisson counting paths. -/
theorem sampleCounts_event {r : ℕ} (s : IIDSample P (uniformLaw 0 1))
    (t : Fin (r+1)→ℝ≥0) (ht : Monotone t) (E : Set (Bool×Fin r→ℕ)) :
    Tendsto (fun n ↦ P.real {ω | sampleCounts s t n ω∈E}) atTop
      (𝓝 (racePairLaw.real {z | raceCounts t z∈E})) :=
  discrete_mass_to_events (sampleCounts s t) (raceCounts t)
    (sampleCounts_measurable s t) (raceCounts_measurable t).aemeasurable (sampleCounts_mass s t ht) E

/-- Payload convergence via arbitrarily fine common count-grid
approximations. The grid event theorem is sufficient even when the
payload includes a discontinuous statistic such as a first contact. -/
theorem grid_payload_limit {E : Type*} [MetricSpace E] [SecondCountableTopology E]
    [MeasurableSpace E] [BorelSpace E]
    (s : IIDSample P (uniformLaw 0 1))
    (X : ℕ→Ω→E) (Y : RacePair→E) (hX : ∀ n,AEMeasurable (X n) P)
    (hY : AEMeasurable Y racePairLaw)
    (happrox : ∀ ε>0,∀ η>0,∃ r : ℕ,∃ t : Fin (r+1)→ℝ≥0, Monotone t ∧
      ∃ f : (Bool×Fin r→ℕ)→E,
        (∀ᶠ n in atTop,P.real {ω | ε<dist (X n ω) (f (sampleCounts s t n ω))}≤η) ∧
        racePairLaw.real {z | ε<dist (Y z) (f (raceCounts t z))}≤η) :
    TendstoInDistribution X atTop Y (fun _ ↦ P) racePairLaw := by
  refine ⟨hX,hY,?_⟩
  apply tendsto_of_forall_isClosed_limsup_real_le'
  intro C hC
  let ν := racePairLaw.map Y
  have hν : IsProbabilityMeasure ν := (Measure.isProbabilityMeasure_map_iff hY).2 inferInstance
  have hνC : ν.real C = racePairLaw.real {z | Y z∈C} := by
    rw [measureReal_def,Measure.map_apply_of_aemeasurable hY hC.measurableSet]
    rfl
  change limsup (fun n ↦ (P.map (X n)).real C) atTop≤ν.real C
  apply le_of_forall_pos_le_add
  intro η hη
  have hclose := tendsto_measure_cthickening_of_isClosed (μ:=ν) (s:=C)
    ⟨1,one_pos,measure_ne_top _ _⟩ hC
  have hcloseR := (ENNReal.continuousAt_toReal (measure_ne_top ν C)).tendsto.comp hclose
  have hcloseR' : Tendsto (fun δ : ℝ ↦ ν.real (Metric.cthickening δ C)) (𝓝[>] 0) (𝓝 (ν.real C)) := hcloseR.mono_left nhdsWithin_le_nhds
  obtain ⟨δ,hδ,hδpos⟩ := ((hcloseR'.eventually (Iio_mem_nhds (show ν.real C<ν.real C+η/4 by linarith))).and
    self_mem_nhdsWithin).exists
  have hδ' : 0<δ := hδpos
  obtain ⟨r,t,ht,f,hPx,hQy⟩ := happrox (δ/2) (half_pos hδ') (η/4) (by positivity)
  let B : Set (Bool×Fin r→ℕ) := {k | ∃ c∈C,dist (f k) c≤δ/2}
  have hcount := sampleCounts_event s t ht B
  have hP (n : ℕ) : (P.map (X n)).real C≤P.real {ω | sampleCounts s t n ω∈B}+
      P.real {ω | δ/2<dist (X n ω) (f (sampleCounts s t n ω))} := by
    rw [measureReal_def,Measure.map_apply_of_aemeasurable (hX n) hC.measurableSet,←measureReal_def]
    apply (measureReal_mono (s₂:={ω | sampleCounts s t n ω∈B} ∪
      {ω | δ/2<dist (X n ω) (f (sampleCounts s t n ω))}) ?_).trans (measureReal_union_le _ _)
    intro ω hω
    by_cases he : δ/2<dist (X n ω) (f (sampleCounts s t n ω))
    · exact Or.inr he
    · exact Or.inl ⟨X n ω,hω,by rw [dist_comm]; exact le_of_not_gt he⟩
  have hQ : racePairLaw.real {z | raceCounts t z∈B}≤
      ν.real (Metric.cthickening δ C)+η/4 := by
    have hh : racePairLaw.real {z | raceCounts t z∈B}≤
        racePairLaw.real {z | Y z∈Metric.cthickening δ C}+
        racePairLaw.real {z | δ/2<dist (Y z) (f (raceCounts t z))} := by
      apply (measureReal_mono (s₂:={z | Y z∈Metric.cthickening δ C} ∪
        {z | δ/2<dist (Y z) (f (raceCounts t z))}) ?_).trans (measureReal_union_le _ _)
      rintro z ⟨c,hc,hd⟩
      by_cases he : δ/2<dist (Y z) (f (raceCounts t z))
      · exact Or.inr he
      · left
        apply Metric.mem_cthickening_of_dist_le (Y z) c δ C hc
        exact (dist_triangle _ (f (raceCounts t z)) _).trans (by linarith [le_of_not_gt he])
    have hmap : ν.real (Metric.cthickening δ C)=racePairLaw.real {z | Y z∈Metric.cthickening δ C} := by
      rw [measureReal_def,Measure.map_apply_of_aemeasurable hY Metric.isClosed_cthickening.measurableSet]
      rfl
    rw [hmap]
    exact hh.trans (add_le_add_right hQy _)
  have hcut : racePairLaw.real {z | raceCounts t z∈B}<ν.real C+η/2 := by
    change ν.real (Metric.cthickening δ C)<ν.real C+η/4 at hδ
    linarith
  have hlim : ∀ᶠ n in atTop,(P.map (X n)).real C≤ν.real C+η := by
    filter_upwards [hPx,hcount.eventually (Iio_mem_nhds hcut)] with n hn hcountn
    linarith [hP n]
  exact limsup_le_of_le (isCoboundedUnder_le_of_le atTop (x:=0) fun _ ↦ measureReal_nonneg) hlim

/-- Right-endpoint quadrature in a scaled equidistant grid. The
error bound is deterministic and uniform across the kernel index. -/
theorem grid_quadrature {J : Type*} [Fintype J] (y : J→ℝ)
    (m : ℕ) {h L : ℝ} (hh : 0<h) (hL : 0≤L)
    (f : ℝ→ℝ) (hf : ∀ u v, |f u-f v|≤L*|u-v|) :
    |(∑ i : J,(Ioc (0:ℝ) (m*h)).indicator f (y i))-
      (∑ j∈Finset.range m, f (((j:ℝ)+1)*h)*
        ((Finset.univ.filter (fun i : J ↦ y i∈Ioc ((j:ℝ)*h) (((j:ℝ)+1)*h))).card:ℝ))|≤
      L*h*((Finset.univ.filter (fun i : J ↦ y i∈Ioc (0:ℝ) (m*h))).card:ℝ) := by
  classical
  have hpartition (g : ℝ→ℝ) (u : ℝ) :
      (∑ j∈Finset.range m,(Ioc ((j:ℝ)*h) (((j:ℝ)+1)*h)).indicator g u)=
        (Ioc (0:ℝ) (m*h)).indicator g u := by
    have H := indicator_integer_boxes m (fun z ↦ g (z*h)) (u/h)
    have he (j : ℕ) : (Ioc ((j:ℝ)*h) (((j:ℝ)+1)*h)).indicator g u=
        (Ioc (j:ℝ) ((j:ℝ)+1)).indicator (fun z ↦ g (z*h)) (u/h) := by
      have he' : u/h∈Ioc (j:ℝ) ((j:ℝ)+1) ↔ u∈Ioc ((j:ℝ)*h) (((j:ℝ)+1)*h) := by
        simp only [mem_Ioc,lt_div_iff₀ hh,div_le_iff₀ hh]
      by_cases hu : u∈Ioc ((j:ℝ)*h) (((j:ℝ)+1)*h)
      · rw [indicator_of_mem hu,indicator_of_mem (he'.2 hu),div_mul_cancel₀ _ hh.ne']
      · rw [indicator_of_notMem hu,indicator_of_notMem (fun h ↦ hu (he'.1 h))]
    simp_rw [←he] at H
    rw [H]
    have he' : u/h∈Ioc (0:ℝ) (m:ℝ) ↔ u∈Ioc (0:ℝ) (m*h) := by
      simp only [mem_Ioc,lt_div_iff₀ hh,div_le_iff₀ hh,zero_mul]
    by_cases hu : u∈Ioc (0:ℝ) (m*h)
    · rw [indicator_of_mem hu,indicator_of_mem (he'.2 hu),div_mul_cancel₀ _ hh.ne']
    · rw [indicator_of_notMem hu,indicator_of_notMem (fun h ↦ hu (he'.1 h))]
  have hgrid (j : ℕ) :
      f (((j:ℝ)+1)*h)*((Finset.univ.filter (fun i : J ↦ y i∈Ioc ((j:ℝ)*h) (((j:ℝ)+1)*h))).card:ℝ)=
      ∑ i : J,(Ioc ((j:ℝ)*h) (((j:ℝ)+1)*h)).indicator (fun _ ↦ f (((j:ℝ)+1)*h)) (y i) := by
    simp only [Finset.card_filter,Nat.cast_sum,Nat.cast_ite,Nat.cast_one,Nat.cast_zero,Finset.mul_sum]
    apply Finset.sum_congr rfl
    intro i _
    by_cases hi : y i∈Ioc ((j:ℝ)*h) (((j:ℝ)+1)*h) <;> simp [hi]
  simp_rw [←hpartition f,hgrid]
  rw [Finset.sum_comm,←Finset.sum_sub_distrib]
  apply (Finset.abs_sum_le_sum_abs _ _).trans
  calc
    _ ≤ ∑ j∈Finset.range m, ∑ i : J,(Ioc ((j:ℝ)*h) (((j:ℝ)+1)*h)).indicator
        (fun _ ↦ L*h) (y i) := by
      apply Finset.sum_le_sum
      intro j _
      rw [←Finset.sum_sub_distrib]
      apply (Finset.abs_sum_le_sum_abs _ _).trans
      apply Finset.sum_le_sum
      intro i _
      by_cases hi : y i∈Ioc ((j:ℝ)*h) (((j:ℝ)+1)*h)
      · simp only [indicator_of_mem hi]
        apply (hf _ _).trans
        apply mul_le_mul_of_nonneg_left _ hL
        rw [abs_of_nonpos (sub_nonpos.mpr hi.2)]
        linarith [hi.1]
      · simp [indicator_of_notMem hi]
    _ = _ := by
      rw [Finset.sum_comm]
      simp_rw [hpartition]
      simp only [Finset.card_filter,Nat.cast_sum,Nat.cast_ite,Nat.cast_one,Nat.cast_zero,Finset.mul_sum]
      apply Finset.sum_congr rfl
      intro i _
      by_cases hi : y i∈Ioc (0:ℝ) (m*h) <;> simp [hi]

/-- The first occupied physical cell identifies the hard extremum
to within one mesh width. No positive-temperature extrapolation is
needed for the hard trace. -/
theorem grid_first_contact {J : Type*} [Fintype J] (y : J→ℝ) {j₀ : J}
    (hy : ∀ i,y j₀≤y i) {k : ℕ} {h : ℝ} (hh : 0<h)
    (hmin : 0<y j₀)
    (hoccupied : ∃ i,y i∈Ioc ((k:ℝ)*h) (((k:ℝ)+1)*h))
    (hempty : ∀ j<k,∀ i,y i∉Ioc ((j:ℝ)*h) (((j:ℝ)+1)*h)) :
    0≤((k:ℝ)+1)*h-y j₀ ∧ ((k:ℝ)+1)*h-y j₀≤h := by
  obtain ⟨i,hi⟩ := hoccupied
  have hu : y j₀≤((k:ℝ)+1)*h := (hy i).trans hi.2
  have hl : (k:ℝ)*h≤y j₀ := by
    by_contra! hb
    have hz : y j₀/h∈Ioc (0:ℝ) (k:ℝ) :=
      ⟨div_pos hmin hh,(div_lt_iff₀ hh).2 hb |>.le⟩
    have H := indicator_integer_boxes k (fun _ : ℝ ↦ (1:ℝ)) (y j₀/h)
    rw [indicator_of_mem hz] at H
    have H' : ∀ j∈Finset.range k,(Ioc (j:ℝ) ((j:ℝ)+1)).indicator
        (fun _ : ℝ ↦ (1:ℝ)) (y j₀/h)=0 := by
      intro j hj
      apply indicator_of_notMem
      intro hj'
      exact hempty j (Finset.mem_range.mp hj) j₀
        ⟨(lt_div_iff₀ hh).1 hj'.1,(div_le_iff₀ hh).1 hj'.2⟩
    rw [Finset.sum_eq_zero H'] at H
    norm_num at H
  constructor <;> linarith

/-- Exact count/arrival correspondence on a finite Poisson window.
This is the canonical race used in the held-mean path proof, with
both cell endpoints treated in the same convention as the sample. -/
theorem race_cell_arrivals (z : ℕ→ℝ)
    (hz : Tendsto (fun n ↦ TauCeti.Probability.arrival stdPoissonInterarrival n z) atTop atTop)
    {a b M : ℝ≥0} (hab : a≤b) (hbM : b≤M) :
    ((Finset.range (stdPoissonProcess M z)).filter (fun i ↦
      TauCeti.Probability.arrival stdPoissonInterarrival (i+1) z ∈ Ioc a b)).card =
      stdPoissonProcess b z-stdPoissonProcess a z := by
  let N (u : ℝ≥0) := stdPoissonProcess u z
  have hN : Monotone N := monotone_stdPoissonProcess z
  have hA (i : ℕ) (u : ℝ≥0) :
      TauCeti.Probability.arrival stdPoissonInterarrival (i+1) z≤u ↔ i<N u := by
    rw [←TauCeti.Probability.le_renewalCountNat_iff hz]
    rw [←stdPoissonProcess_def]
    change i+1≤N u ↔ i<N u
    omega
  have he : ((Finset.range (N M)).filter (fun i ↦
      TauCeti.Probability.arrival stdPoissonInterarrival (i+1) z ∈ Ioc a b)) =
      Finset.Ico (N a) (N b) := by
    ext i
    simp only [Finset.mem_filter,Finset.mem_range,Finset.mem_Ico,mem_Ioc,←not_le, hA,not_lt]
    have h := hN hbM
    omega
  change ((Finset.range (N M)).filter _).card=N b-N a
  rw [he,Nat.card_Ico]

/-- The scalar quadrature bound upgrades to sup norm on every compact
path index set. This uniform estimate is what is required by argmax
rather than merely by finite-dimensional convergence. -/
theorem path_quadrature {T : Type*} [TopologicalSpace T] [CompactSpace T]
    {J : Type*} [Fintype J] (y : J→ℝ) (m : ℕ) {h L : ℝ}
    (hh : 0<h) (hL : 0≤L) (f : ℝ→C(T,ℝ))
    (hf : ∀ u v a,|f u a-f v a|≤L*|u-v|) :
    ‖(∑ i : J,(Ioc (0:ℝ) (m*h)).indicator f (y i))-
      (∑ j∈Finset.range m,
        ((Finset.univ.filter (fun i : J ↦ y i∈Ioc ((j:ℝ)*h) (((j:ℝ)+1)*h))).card:ℝ) •
          f (((j:ℝ)+1)*h))‖≤
      L*h*((Finset.univ.filter (fun i : J ↦ y i∈Ioc (0:ℝ) (m*h))).card:ℝ) := by
  classical
  rw [ContinuousMap.norm_le _ (by positivity)]
  intro a
  rw [ContinuousMap.sub_apply,ContinuousMap.sum_apply,ContinuousMap.sum_apply]
  simp only [ContinuousMap.smul_apply,smul_eq_mul,Real.norm_eq_abs]
  have he (i : J) :
      ((Ioc (0:ℝ) (m*h)).indicator f (y i)) a=
        (Ioc (0:ℝ) (m*h)).indicator (fun x ↦ f x a) (y i) := by
    by_cases hi : y i∈Ioc (0:ℝ) (m*h)
    · rw [indicator_of_mem hi,indicator_of_mem hi]
    · rw [indicator_of_notMem hi,indicator_of_notMem hi,ContinuousMap.zero_apply]
  simp_rw [he,mul_comm]
  simpa only [mul_comm] using grid_quadrature y m hh hL (fun u ↦ f u a) (fun u v ↦ hf u v a)

theorem grid_total {J : Type*} [Fintype J] (y : J→ℝ) (m : ℕ) {h : ℝ} (hh : 0<h) :
    ((Finset.univ.filter (fun i : J ↦ y i∈Ioc (0:ℝ) (m*h))).card:ℝ)=
      ∑ j∈Finset.range m,((Finset.univ.filter (fun i : J ↦ y i∈Ioc ((j:ℝ)*h) (((j:ℝ)+1)*h))).card:ℝ) := by
  classical
  have H := grid_quadrature y m hh (show (0:ℝ)≤0 by norm_num) (fun _ ↦ (1:ℝ))
    (fun _ _ ↦ by simp)
  have he : (∑ i : J,(Ioc (0:ℝ) (m*h)).indicator (fun _ ↦ (1:ℝ)) (y i))=
      ((Finset.univ.filter (fun i : J ↦ y i∈Ioc (0:ℝ) (m*h))).card:ℝ) := by
    rw [Finset.card_filter,Nat.cast_sum]
    apply Finset.sum_congr rfl
    intro i _
    by_cases hi : y i∈Ioc (0:ℝ) (m*h) <;> simp [hi]
  rw [he] at H
  exact sub_eq_zero.mp (by simpa using H)

section Path
variable {T : Type*} [MetricSpace T] [CompactSpace T] [SecondCountableTopology T]

noncomputable def edgeDepth (n : ℕ) (b : Bool) (x : ℝ) :=
  (n:ℝ)*(if b then 1-x else x)

noncomputable def windowSample (M : ℝ≥0) (f : ℝ→C(T,ℝ)) (s : IIDSample P (uniformLaw 0 1))
    (n : ℕ) (ω : Ω) (b : Bool) :=
  ∑ i : Fin n,(Ioc (0:ℝ) (M:ℝ)).indicator f (edgeDepth n b (s.obs i.val ω))

noncomputable def windowRace (M : ℝ≥0) (f : ℝ→C(T,ℝ)) (z : ℕ→ℝ) :=
  ∑ i : Fin (stdPoissonProcess M z),
    f (TauCeti.Probability.arrival stdPoissonInterarrival (i.val+1) z : ℝ)

theorem windowSample_measurable (M : ℝ≥0) (f : ℝ→C(T,ℝ)) (hf : Measurable f)
    (s : IIDSample P (uniformLaw 0 1)) (n : ℕ) (b : Bool) :
    AEMeasurable (fun ω ↦ windowSample M f s n ω b) P := by
  unfold windowSample
  apply Finset.aemeasurable_fun_sum
  intro i _
  exact (hf.indicator measurableSet_Ioc).comp_aemeasurable
    ((show Measurable (edgeDepth n b) by cases b <;> unfold edgeDepth <;> fun_prop).comp_aemeasurable
      (s.law i.val).aemeasurable)

theorem windowRace_measurable (M : ℝ≥0) (f : ℝ→C(T,ℝ)) (hf : Measurable f) :
    Measurable (windowRace M f) := by
  let F (z : (ℕ→ℝ)×ℕ) := ∑ i : Fin z.2,
    f (TauCeti.Probability.arrival stdPoissonInterarrival (i.val+1) z.1 : ℝ)
  have hm : Measurable F := by
    apply measurable_from_prod_countable_left
    intro n
    dsimp [F]
    apply ContinuousMap.measurable_iff_eval.2
    intro a
    simp_rw [ContinuousMap.sum_apply]
    refine Finset.measurable_fun_sum (Finset.univ : Finset (Fin n)) ?_
    intro i _
    exact ((continuous_eval_const a).measurable.comp hf).comp (measurable_subtype_coe.comp
      (TauCeti.Probability.measurable_arrival measurable_stdPoissonInterarrival _))
  exact hm.comp (measurable_id.prodMk (measurable_stdPoissonProcess M))

/-- The midpoint-truncated sample cell and the physical edge cell
coincide on a fixed finite window for all sufficiently large n. -/
theorem box_eq_depth {n : ℕ} {M a b : ℝ} (hn : 0<n) (hN : 2*M<n)
    (hb : b≤M) (side : Bool) (x : ℝ) :
    (if side then x∈(fun z : ℝ ↦ 1-z) ⁻¹' (Ioc (a/n) (b/n)∩Iio (1/2))
      else x∈Ioc (a/n) (b/n)∩Iio (1/2)) ↔ edgeDepth n side x∈Ioc a b := by
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hl : b/(n:ℝ)<1/2 := (div_lt_iff₀ hn').2 (by linarith)
  cases side
  · simp only [Bool.false_eq_true,ite_false,mem_inter_iff,mem_Ioc,mem_Iio,edgeDepth]
    rw [div_lt_iff₀ hn',le_div_iff₀ hn']
    constructor
    · rintro ⟨⟨ha,hb⟩,_⟩
      exact ⟨by simpa [mul_comm] using ha,by simpa [mul_comm] using hb⟩
    · rintro ⟨ha,hb⟩
      exact ⟨⟨by simpa [mul_comm] using ha,by simpa [mul_comm] using hb⟩,
        ((le_div_iff₀ hn').2 (by simpa [mul_comm] using hb)).trans_lt hl⟩
  · simp only [ite_true,mem_preimage,mem_inter_iff,mem_Ioc,mem_Iio,edgeDepth]
    rw [div_lt_iff₀ hn',le_div_iff₀ hn']
    constructor
    · rintro ⟨⟨ha,hb⟩,_⟩
      exact ⟨by simpa [mul_comm] using ha,by simpa [mul_comm] using hb⟩
    · rintro ⟨ha,hb⟩
      exact ⟨⟨by simpa [mul_comm] using ha,by simpa [mul_comm] using hb⟩,
        ((le_div_iff₀ hn').2 (by simpa [mul_comm] using hb)).trans_lt hl⟩

/-- Identifying finite-cell counts with actual physical marks, in
the finite-vector convention of the likelihood. -/
theorem sample_cell_card {r : ℕ} (s : IIDSample P (uniformLaw 0 1))
    (t : Fin (r+1)→ℝ≥0) (ht : Monotone t) {M : ℝ≥0} (htM : t (Fin.last r)=M)
    {n : ℕ} (hn : 0<n) (hN : 2*(M:ℝ)<n) (ω : Ω) (b : Bool) (j : Fin r) :
    (Finset.univ.filter (fun i : Fin n ↦ edgeDepth n b (s.obs i.val ω)∈
      Ioc (t j.castSucc:ℝ) (t j.succ:ℝ))).card=sampleCounts s t n ω (b,j) := by
  classical
  have hb : (t j.succ:ℝ)≤M := by exact_mod_cast (ht (Fin.le_last _)).trans_eq htM
  unfold sampleCounts
  simp only [Finset.card_filter]
  rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ if edgeDepth n b (s.obs i ω)∈Ioc (t j.castSucc:ℝ) (t j.succ:ℝ) then (1:ℕ) else 0)]
  apply Finset.sum_congr rfl
  intro i hi
  have he := box_eq_depth (a:=(t j.castSucc:ℝ)) hn hN hb b (s.obs i ω)
  cases b <;> simp only [box,Bool.false_eq_true,ite_false,ite_true] at he ⊢ <;> simp only [he]

theorem race_cell_card (z : ℕ→ℝ)
    (hz : Tendsto (fun n ↦ TauCeti.Probability.arrival stdPoissonInterarrival n z) atTop atTop)
    {a b M : ℝ≥0} (hab : a≤b) (hbM : b≤M) :
    (Finset.univ.filter (fun i : Fin (stdPoissonProcess M z) ↦
      (TauCeti.Probability.arrival stdPoissonInterarrival (i.val+1) z : ℝ)∈Ioc (a:ℝ) (b:ℝ))).card =
      stdPoissonProcess b z-stdPoissonProcess a z := by
  classical
  rw [←race_cell_arrivals z hz hab hbM]
  simp only [Finset.card_filter]
  rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ if (TauCeti.Probability.arrival stdPoissonInterarrival (i+1) z:ℝ)∈Ioc (a:ℝ) (b:ℝ) then (1:ℕ) else 0)]
  apply Finset.sum_congr rfl
  intro i hi
  simp only [mem_Ioc,NNReal.coe_lt_coe,NNReal.coe_le_coe]

/-- On a nonexplosive race all the first N(M) marks lie within (0,M]. -/
theorem race_window_mem (z : ℕ→ℝ)
    (hz : Tendsto (fun n ↦ TauCeti.Probability.arrival stdPoissonInterarrival n z) atTop atTop)
    (M : ℝ≥0) (i : Fin (stdPoissonProcess M z)) :
    (TauCeti.Probability.arrival stdPoissonInterarrival (i.val+1) z : ℝ)∈Ioc (0:ℝ) (M:ℝ) := by
  constructor
  · rw [TauCeti.Probability.arrival_def,NNReal.coe_pos]
    exact lt_of_lt_of_le (stdPoissonInterarrival_pos 0 z)
      (Finset.single_le_sum (f:=fun j ↦ stdPoissonInterarrival j z) (fun _ _ ↦ by positivity) (show 0∈Finset.range (i.val+1) by simp))
  · exact_mod_cast (TauCeti.Probability.le_renewalCountNat_iff hz).1
      (by rw [←stdPoissonProcess_def]; omega : i.val+1≤TauCeti.Probability.renewalCountNat stdPoissonInterarrival M z)

noncomputable def uniformGrid (m : ℕ) (h : ℝ≥0) (i : Fin (m+1)) : ℝ≥0 := i.val*h

theorem uniformGrid_mono (m : ℕ) (h : ℝ≥0) : Monotone (uniformGrid m h) := by
  intro i j hij
  exact mul_le_mul_of_nonneg_right (Nat.cast_le.mpr hij)  (by positivity)

noncomputable def gridPath {m : ℕ} (h : ℝ≥0) (f : ℝ→C(T,ℝ))
    (k : Bool×Fin m→ℕ) (b : Bool) :=
  ∑ j : Fin m,(k (b,j):ℝ) • f ((j.val+1:ℕ)*(h:ℝ))

theorem sample_window_approx {m : ℕ} {h : ℝ≥0} (hh : 0<h)
    (f : ℝ→C(T,ℝ)) {L : ℝ} (hL : 0≤L)
    (hf : ∀ u v a,|f u a-f v a|≤L*|u-v|)
    (s : IIDSample P (uniformLaw 0 1)) {n : ℕ} (hn : 0<n) (hnM : 2*((m:ℝ)*(h:ℝ))<n)
    (ω : Ω) (b : Bool) :
    ‖windowSample ((m:ℝ≥0)*h) f s n ω b-gridPath h f (sampleCounts s (uniformGrid m h) n ω) b‖≤
      L*(h:ℝ)*∑ j : Fin m,(sampleCounts s (uniformGrid m h) n ω (b,j):ℝ) := by
  classical
  let y (i : Fin n) := edgeDepth n b (s.obs i.val ω)
  let c (j : ℕ) := (Finset.univ.filter (fun i : Fin n ↦ y i∈Ioc ((j:ℝ)*(h:ℝ)) (((j:ℝ)+1)*(h:ℝ)))).card
  have hcard (j : Fin m) : c j.val=sampleCounts s (uniformGrid m h) n ω (b,j) := by
    have H := sample_cell_card s (uniformGrid m h) (uniformGrid_mono m h)
      (M:=(m:ℝ≥0)*h) rfl hn (by simpa using hnM) ω b j
    simpa [c,y,uniformGrid,Nat.cast_add] using H
  have H := path_quadrature y m (show 0<(h:ℝ) from hh) hL f hf
  rw [grid_total y m (show 0<(h:ℝ) from hh)] at H
  change ‖(∑ i : Fin n, (Ioc (0:ℝ) ((m:ℝ)*(h:ℝ))).indicator f (y i))-
      gridPath h f (sampleCounts s (uniformGrid m h) n ω) b‖≤_
  unfold gridPath
  simp_rw [←hcard,Nat.cast_add,Nat.cast_one]
  rw [Fin.sum_univ_eq_sum_range (fun j : ℕ ↦ (c j:ℝ) • f (((j:ℝ)+1)*(h:ℝ))),
      Fin.sum_univ_eq_sum_range (fun j : ℕ ↦ (c j:ℝ))]
  exact H

theorem race_window_approx {m : ℕ} {h : ℝ≥0} (hh : 0<h)
    (f : ℝ→C(T,ℝ)) {L : ℝ} (hL : 0≤L)
    (hf : ∀ u v a,|f u a-f v a|≤L*|u-v|)
    (z : ℕ→ℝ)
    (hz : Tendsto (fun n ↦ TauCeti.Probability.arrival stdPoissonInterarrival n z) atTop atTop) :
    let M := (m:ℝ≥0)*h
    let k (j : Fin m) := stdPoissonProcess (uniformGrid m h j.succ) z-
      stdPoissonProcess (uniformGrid m h j.castSucc) z
    ‖windowRace M f z-(∑ j : Fin m,(k j:ℝ) • f ((j.val+1:ℕ)*(h:ℝ)))‖≤
      L*(h:ℝ)*(stdPoissonProcess M z:ℝ) := by
  classical
  let M := (m:ℝ≥0)*h
  let y (i : Fin (stdPoissonProcess M z)) :=
    (TauCeti.Probability.arrival stdPoissonInterarrival (i.val+1) z:ℝ)
  let c (j : ℕ) := (Finset.univ.filter (fun i : Fin (stdPoissonProcess M z) ↦
    y i∈Ioc ((j:ℝ)*(h:ℝ)) (((j:ℝ)+1)*(h:ℝ)))).card
  have hcard (j : Fin m) : c j.val=stdPoissonProcess (uniformGrid m h j.succ) z-
      stdPoissonProcess (uniformGrid m h j.castSucc) z := by
    have H := race_cell_card z hz (a:=uniformGrid m h j.castSucc) (b:=uniformGrid m h j.succ)
      (M:=M) (uniformGrid_mono m h (by simp [Fin.le_iff_val_le_val]))
      (uniformGrid_mono m h (Fin.le_last _))
    simpa [c,y,uniformGrid,Nat.cast_add] using H
  have hmem (i : Fin (stdPoissonProcess M z)) : y i∈Ioc (0:ℝ) ((m:ℝ)*(h:ℝ)) := by
    simpa [M,y] using race_window_mem z hz M i
  have H := path_quadrature y m (show 0<(h:ℝ) from hh) hL f hf
  simp only [indicator_of_mem (hmem _)] at H
  have hfull : Finset.univ.filter (fun i : Fin (stdPoissonProcess M z) ↦
      y i∈Ioc (0:ℝ) ((m:ℝ)*(h:ℝ)))=Finset.univ := Finset.filter_eq_self.mpr (fun i _ ↦ hmem i)
  rw [hfull,Finset.card_univ,Fintype.card_fin] at H
  change ‖(∑ i : Fin (stdPoissonProcess M z),f (y i))-
      (∑ j : Fin m, (↑(stdPoissonProcess (uniformGrid m h j.succ) z-
        stdPoissonProcess (uniformGrid m h j.castSucc) z):ℝ) • f ((j.val+1:ℕ)*(h:ℝ)))‖≤_
  simp_rw [←hcard,Nat.cast_add,Nat.cast_one]
  rw [Fin.sum_univ_eq_sum_range (fun j : ℕ ↦ (c j:ℝ) • f (((j:ℝ)+1)*(h:ℝ)))]
  exact H

theorem race_grid_total {m : ℕ} {h : ℝ≥0} (hh : 0<h)
    (z : ℕ→ℝ)
    (hz : Tendsto (fun n ↦ TauCeti.Probability.arrival stdPoissonInterarrival n z) atTop atTop) :
    (∑ j : Fin m,(↑(stdPoissonProcess (uniformGrid m h j.succ) z-
      stdPoissonProcess (uniformGrid m h j.castSucc) z):ℝ))=
      (stdPoissonProcess ((m:ℝ≥0)*h) z:ℝ) := by
  classical
  let M := (m:ℝ≥0)*h
  let y (i : Fin (stdPoissonProcess M z)) :=
    (TauCeti.Probability.arrival stdPoissonInterarrival (i.val+1) z:ℝ)
  let c (j : ℕ) := (Finset.univ.filter (fun i : Fin (stdPoissonProcess M z) ↦
    y i∈Ioc ((j:ℝ)*(h:ℝ)) (((j:ℝ)+1)*(h:ℝ)))).card
  have hcard (j : Fin m) : c j.val=stdPoissonProcess (uniformGrid m h j.succ) z-
      stdPoissonProcess (uniformGrid m h j.castSucc) z := by
    have H := race_cell_card z hz (a:=uniformGrid m h j.castSucc) (b:=uniformGrid m h j.succ)
      (M:=M) (uniformGrid_mono m h (by simp [Fin.le_iff_val_le_val]))
      (uniformGrid_mono m h (Fin.le_last _))
    simpa [c,y,uniformGrid,Nat.cast_add] using H
  have H := grid_total y m (show 0<(h:ℝ) from hh)
  have hfull : Finset.univ.filter (fun i : Fin (stdPoissonProcess M z) ↦
      y i∈Ioc (0:ℝ) ((m:ℝ)*(h:ℝ)))=Finset.univ := Finset.filter_eq_self.mpr (fun i _ ↦ by
        simpa [M,y] using race_window_mem z hz M i)
  rw [hfull,Finset.card_univ,Fintype.card_fin] at H
  simp_rw [←hcard]
  rw [Fin.sum_univ_eq_sum_range (fun j : ℕ ↦ (c j:ℝ))]
  exact H.symm

/-- Joint weak convergence of both truncated marked likelihood paths,
on every compact parameter window with a common Lipschitz mark
kernel. The limits are the actual independent canonical Poisson
arrivals, not just finite-dimensional candidate distributions. -/
theorem window_pair_limit (M : ℝ≥0) (hM : 0<M)
    (f : ℝ→C(T,ℝ)) (hfM : Measurable f) {L : ℝ} (hL : 0≤L)
    (hf : ∀ u v a,|f u a-f v a|≤L*|u-v|)
    (s : IIDSample P (uniformLaw 0 1)) :
    TendstoInDistribution (fun n ω ↦ (windowSample M f s n ω false,windowSample M f s n ω true))
      atTop (fun z : RacePair ↦ (windowRace M f z.1,windowRace M f z.2))
      (fun _ ↦ P) racePairLaw := by
  apply grid_payload_limit s _ _
    (fun n ↦ (windowSample_measurable M f hfM s n false).prodMk
      (windowSample_measurable M f hfM s n true))
    (((windowRace_measurable M f hfM).comp measurable_fst).prodMk
      ((windowRace_measurable M f hfM).comp measurable_snd)).aemeasurable
  intro ε hε η hη
  have hnon : ∀ᵐ z ∂racePairLaw,
      Tendsto (fun n ↦ TauCeti.Probability.arrival stdPoissonInterarrival n z.1) atTop atTop ∧
      Tendsto (fun n ↦ TauCeti.Probability.arrival stdPoissonInterarrival n z.2) atTop atTop := by
    have h := TauCeti.Probability.ae_tendsto_arrival_atTop_of_expMeasure (r:=1)
      iIndepFun_stdPoissonInterarrival hasLaw_stdPoissonInterarrival
    have hm1 : MeasurePreserving (Prod.fst : RacePair→(ℕ→ℝ)) racePairLaw stdExpSpace :=
      ⟨measurable_fst,by simp [racePairLaw]⟩
    have hm2 : MeasurePreserving (Prod.snd : RacePair→(ℕ→ℝ)) racePairLaw stdExpSpace :=
      ⟨measurable_snd,by simp [racePairLaw]⟩
    exact (hm1.quasiMeasurePreserving.ae h).and (hm2.quasiMeasurePreserving.ae h)
  let C (K : ℕ) : Set RacePair := {z | K<stdPoissonProcess M z.1 ∨ K<stdPoissonProcess M z.2}
  have hCm (K : ℕ) : MeasurableSet (C K) :=
    (measurableSet_lt measurable_const ((measurable_stdPoissonProcess M).comp measurable_fst)).union
      (measurableSet_lt measurable_const ((measurable_stdPoissonProcess M).comp measurable_snd))
  have hanti : Antitone C := by
    intro k l h z hz
    exact hz.imp (h.trans_lt) (h.trans_lt)
  have he : (⋂ K,C K)=∅ := by
    ext z
    simp only [mem_iInter,mem_empty_iff_false,iff_false]
    intro hz
    exact (hz (max (stdPoissonProcess M z.1) (stdPoissonProcess M z.2))).elim
      (not_lt_of_ge (le_max_left _ _)) (not_lt_of_ge (le_max_right _ _))
  have htail := tendsto_measure_iInter_atTop (μ:=racePairLaw)
    (fun K ↦ (hCm K).nullMeasurableSet) hanti ⟨0,measure_ne_top _ _⟩
  rw [he,measure_empty] at htail
  have htail' := (ENNReal.continuousAt_toReal (by norm_num : (0:ℝ≥0∞)≠⊤)).tendsto.comp htail
  obtain ⟨K,hK⟩ := (htail'.eventually (Iio_mem_nhds (show (0:ℝ≥0∞).toReal<η/2 by simp; positivity))).exists
  have hK' : racePairLaw.real (C K)<η/2 := hK
  obtain ⟨m,hm⟩ := exists_nat_gt (max 1 (L*(M:ℝ)*K/ε))
  have hm0 : 0<m := by
    have H : (1:ℝ)<m := (le_max_left _ _).trans_lt hm
    exact Nat.cast_pos.mp (zero_lt_one.trans H)
  let h : ℝ≥0 := M/m
  have hh : 0<h := div_pos hM (Nat.cast_pos.mpr hm0)
  have hmM : (m:ℝ≥0)*h=M := by dsimp [h]; field_simp [(Nat.cast_pos.mpr hm0 : (0:ℝ≥0)<m).ne']
  have hsmall : L*(h:ℝ)*K≤ε := by
    have hm' : 0<(m:ℝ) := Nat.cast_pos.mpr hm0
    have H := (div_lt_iff₀ hε).1 ((le_max_right _ _).trans_lt hm)
    dsimp [h]
    push_cast
    rw [show L*((M:ℝ)/(m:ℝ))*K=(L*(M:ℝ)*K)/(m:ℝ) by ring]
    exact (div_le_iff₀ hm').2 (by nlinarith only [H])
  let t := uniformGrid m h
  let F (k : Bool×Fin m→ℕ) := (gridPath h f k false,gridPath h f k true)
  let B : Set (Bool×Fin m→ℕ) := {k | (K:ℝ)<∑ j : Fin m,(k (false,j):ℝ) ∨
    (K:ℝ)<∑ j : Fin m,(k (true,j):ℝ)}
  have hB : racePairLaw.real {z | raceCounts t z∈B}=racePairLaw.real (C K) := by
    apply measureReal_congr
    filter_upwards [hnon] with z hz
    change ((K:ℝ)<∑ j : Fin m,(raceCounts t z (false,j):ℝ) ∨
      (K:ℝ)<∑ j : Fin m,(raceCounts t z (true,j):ℝ)) ↔ _
    change ((K:ℝ)<∑ j : Fin m, (↑(stdPoissonProcess (uniformGrid m h j.succ) z.1-
      stdPoissonProcess (uniformGrid m h j.castSucc) z.1):ℝ) ∨
      (K:ℝ)<∑ j : Fin m,(↑(stdPoissonProcess (uniformGrid m h j.succ) z.2-
      stdPoissonProcess (uniformGrid m h j.castSucc) z.2):ℝ)) ↔ _
    rw [race_grid_total hh z.1 hz.1,race_grid_total hh z.2 hz.2,hmM]
    simp [C]
  refine ⟨m,t,uniformGrid_mono m h,F,?_,?_⟩
  · have hcount := sampleCounts_event s t (uniformGrid_mono m h) B
    rw [hB] at hcount
    filter_upwards [hcount.eventually (Iio_mem_nhds (show racePairLaw.real (C K)<η by linarith)),
      eventually_gt_atTop (0:ℕ),tendsto_natCast_atTop_atTop.eventually (eventually_gt_atTop (2*(M:ℝ)))] with n hnC hn hN
    refine (measureReal_mono (s₂:={ω | sampleCounts s t n ω∈B}) ?_).trans hnC.le
    intro ω hω
    by_contra! hbad
    have hbad' : (∑ j : Fin m,(sampleCounts s t n ω (false,j):ℝ))≤K ∧
        (∑ j : Fin m,(sampleCounts s t n ω (true,j):ℝ))≤K := by simpa [B] using hbad
    have hNM : 2*((m:ℝ)*(h:ℝ))<n := by
      have he := congrArg (fun x : ℝ≥0 ↦ (x:ℝ)) hmM
      push_cast at he
      rwa [he]
    have hL' := sample_window_approx hh f hL hf s hn hNM ω false
    have hR' := sample_window_approx hh f hL hf s hn hNM ω true
    rw [hmM] at hL' hR'
    change ε<dist (windowSample M f s n ω false,windowSample M f s n ω true)
      (gridPath h f (sampleCounts s t n ω) false,gridPath h f (sampleCounts s t n ω) true) at hω
    rw [Prod.dist_eq] at hω
    have h1 : dist (windowSample M f s n ω false) (gridPath h f (sampleCounts s t n ω) false)≤ε := by
      rw [dist_eq_norm]
      exact hL'.trans ((mul_le_mul_of_nonneg_left hbad'.1 (by positivity)).trans hsmall)
    have h2 : dist (windowSample M f s n ω true) (gridPath h f (sampleCounts s t n ω) true)≤ε := by
      rw [dist_eq_norm]
      exact hR'.trans ((mul_le_mul_of_nonneg_left hbad'.2 (by positivity)).trans hsmall)
    exact (not_le_of_gt hω) (max_le h1 h2)
  · refine (ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono_ae (t:=C K) ?_)).trans (hK'.le.trans (by linarith [hη]))
    filter_upwards [hnon] with z hz
    intro hbad
    by_contra! hgood
    have hgood' : stdPoissonProcess M z.1≤K ∧ stdPoissonProcess M z.2≤K := by simpa [C] using hgood
    have hL' := race_window_approx (m:=m) hh f hL hf z.1 hz.1
    have hR' := race_window_approx (m:=m) hh f hL hf z.2 hz.2
    dsimp only at hL' hR'
    rw [hmM] at hL' hR'
    change ε<dist (windowRace M f z.1,windowRace M f z.2) (F (raceCounts t z)) at hbad
    rw [Prod.dist_eq] at hbad
    have h1 : dist (windowRace M f z.1) (gridPath h f (raceCounts t z) false)≤ε := by
      rw [dist_eq_norm]
      exact hL'.trans ((mul_le_mul_of_nonneg_left (by exact_mod_cast hgood'.1) (by positivity)).trans hsmall)
    have h2 : dist (windowRace M f z.2) (gridPath h f (raceCounts t z) true)≤ε := by
      rw [dist_eq_norm]
      exact hR'.trans ((mul_le_mul_of_nonneg_left (by exact_mod_cast hgood'.2) (by positivity)).trans hsmall)
    exact (not_le_of_gt hbad) (max_le h1 h2)

#print axioms window_pair_limit
#print axioms sample_window_approx
#print axioms race_window_approx
end Path
#print axioms windowRace_measurable
#print axioms box_eq_depth
#print axioms path_quadrature
#print axioms race_cell_arrivals
#print axioms grid_first_contact
#print axioms grid_quadrature
#print axioms grid_payload_limit
#print axioms sampleCounts_event
end Asymptotics.Rate2JointGrid
