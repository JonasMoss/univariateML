module

public import Asymptotics.Families.HyperBinomialMarginRecovery
public import Asymptotics.Families.RateupHyperMLE
public import Asymptotics.Families.HyperBinaryFaceLimit
import all Asymptotics.Families.RateupHyperMLE
import all Asymptotics.Families.HyperFaceRecoveryChart
public import UnivariateML.Family.Discrete4Hyper
import all UnivariateML.Family.Discrete4Hyper
import Mathlib.Topology.Sequences
import Mathlib.MeasureTheory.Measure.LevyProkhorovMetric

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped unitInterval NNReal

namespace Asymptotics.Disc2HyperClosure
open HypergeometricCells

def urns : Set (ProbabilityMeasure ℕ) := {q | ∃ N K D, q=law N K D}
def wrong (d : ℕ) : Set (ProbabilityMeasure ℕ) :=
  {q | ∃ N K D, min K.val D.val≠d ∧ q=law N K D}
def held (d : ℕ) : Set (ProbabilityMeasure ℕ) :=
  {q | ∃ N K D, D.val=d ∧ q=law N K D}

theorem cell_continuous (k : ℕ) : Continuous (fun q : ProbabilityMeasure ℕ ↦ (q:Measure ℕ).real {k}) := by
  apply continuous_iff_continuousAt.mpr
  intro q
  exact NNReal.continuous_coe.continuousAt.tendsto.comp
    (ProbabilityMeasure.tendsto_measure_of_isClopen_of_tendsto (μ:=q) tendsto_id
      (⟨isClosed_singleton,isOpen_discrete _⟩ : IsClopen ({k}:Set ℕ)))

theorem wrong_closure_excluded {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (d : ℕ) (hd : 0<d) (p : I) (hp : (p:ℝ)∈Ioo 0 1)
    (s : IIDSample P (binomial d p)) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∀ q∈closure (wrong d),
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w) q <
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)
        (⟨binomial d p,inferInstance⟩ : ProbabilityMeasure ℕ) := by
  let truth : ProbabilityMeasure ℕ := ⟨binomial d p,inferInstance⟩
  let F := Finset.Iic d
  have hpos : ∀ j ∈ F, 0 < (truth : Measure ℕ).real {j} := by
    intro j hj
    change 0 < (binomial d p).real {j}
    rw [binomial_real_singleton]
    exact mul_pos (mul_pos (by exact_mod_cast Nat.choose_pos (Finset.mem_Iic.mp hj))
      (pow_pos hp.1 _)) (pow_pos (sub_pos.mpr hp.2) _)
  have hF : (truth : Measure ℕ).real F = 1 := by
    simpa [F,truth] using Lattice.binomial_support_real d p
  obtain ⟨ε,hε,hgap⟩ := HyperBinomialMarginRecovery.wrong_margin_gap d hd p hp
  let C : Set (ProbabilityMeasure ℕ) :=
    {q | ∃ j∈F, ε≤|(q:Measure ℕ).real {j}-(truth:Measure ℕ).real {j}|}
  have hclosed : IsClosed C := by
    have he : C=⋃ k∈F, {q : ProbabilityMeasure ℕ | ε≤|(q:Measure ℕ).real {k}-(truth:Measure ℕ).real {k}|} := by
      ext q
      simp [C]
    rw [he]
    exact F.finite_toSet.isClosed_biUnion (fun k _ ↦ isClosed_le continuous_const ((cell_continuous k).sub continuous_const).abs)
  have hC : wrong d⊆C := by
    rintro q ⟨N,K,D,hwrong,rfl⟩
    obtain ⟨j,hj,hδ⟩ := hgap N K D hwrong
    exact ⟨j,Finset.mem_Iic.mpr hj,hδ⟩
  exact Lattice.uniform_finite_support_recovery truth s F hpos hF (closure (wrong d)) ε hε (closure_minimal hC hclosed)

/-- The actual weak closure allows finite aliases, but every competitive
law eventually belongs to the closure of the correct fixed-margin model. -/
theorem allfree_closure_reduction {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (d : ℕ) (hd : 0<d) (p : I) (hp : (p:ℝ)∈Ioo 0 1)
    (s : IIDSample P (binomial d p)) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∀ q∈closure urns,
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)
        (⟨binomial d p,inferInstance⟩ : ProbabilityMeasure ℕ) ≤
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w) q →
      q∈closure (held d) := by
  have hsub : urns⊆wrong d∪held d := by
    rintro q ⟨N,K,D,rfl⟩
    by_cases h : min K.val D.val=d
    · right
      rcases le_total K.val D.val with hh|hh
      · exact ⟨N,D,K,by simpa [min_eq_left hh] using h,law_swap N K D⟩
      · exact ⟨N,K,D,by simpa [min_eq_right hh] using h,rfl⟩
    · exact Or.inl ⟨N,K,D,h,rfl⟩
  have hc := closure_mono hsub
  rw [closure_union] at hc
  filter_upwards [wrong_closure_excluded d hd p hp s] with w hw
  filter_upwards [hw] with n hn
  intro q hq hcomp
  rcases hc hq with h|h
  · exact False.elim ((not_lt_of_ge hcomp) (hn q h))
  · exact h

/-- Any weak limit of fixed-margin urns is finite or binomial, with
the correct binomial size. -/
theorem fixed_closure_subset_model {d : ℕ} (hd : 0<d) :
    closure (held d) ⊆ RateupHyperMLE.model d := by
  classical
  intro q hq
  change ∃ z, RateupHyperMLE.Represents d z q
  obtain ⟨u,hu,ht⟩ := mem_closure_iff_seq_limit.mp hq
  choose N K D hD he using hu
  by_cases hN : Tendsto N atTop atTop
  · let f (j : ℕ) := ((K j).val:ℝ)/(N j:ℝ)
    have hf (j : ℕ) : f j∈Icc 0 1 := by
      have hj : 0<N j := by have := (D j).isLt; have := hD j; omega
      exact ⟨by positivity, (div_le_one (by exact_mod_cast hj)).mpr
        (by exact_mod_cast Nat.le_of_lt_succ (K j).isLt)⟩
    obtain ⟨p,hp,g,hg,hlim⟩ := isCompact_Icc.tendsto_subseq hf
    let P : I := ⟨p,hp⟩
    have hEq : q = ⟨binomial d P,inferInstance⟩ := by
      apply ProbabilityMeasure.toMeasure_injective
      apply Measure.ext_of_singleton
      intro k
      have h1 := ((cell_continuous k).continuousAt.tendsto.comp ht).comp hg.tendsto_atTop
      have h2 := UnivariateML.Discrete4Hyper.mass_binomial_limit hp (hN.comp hg.tendsto_atTop)
        (A:=fun j ↦ (K (g j)).val) (Eventually.of_forall (fun j ↦ Nat.le_of_lt_succ (K (g j)).isLt)) hlim d k
      have h3 : (q:Measure ℕ).real {k} = (binomial d P).real {k} := by
        rw [binomial_real_singleton]
        apply tendsto_nhds_unique _ h2
        refine h1.congr ?_
        intro j
        simp only [Function.comp_apply,he,law_mass,hD]
      change (q:Measure ℕ) {k} = (binomial d P) {k}
      calc
        _ = ENNReal.ofReal ((q:Measure ℕ).real {k}) := (ENNReal.ofReal_toReal (measure_ne_top _ _)).symm
        _ = ENNReal.ofReal ((binomial d P).real {k}) := congrArg ENNReal.ofReal h3
        _ = _ := ENNReal.ofReal_toReal (measure_ne_top _ _)
    exact ⟨((p:ℝ),0),Or.inl ⟨P,rfl,hEq⟩⟩
  · rw [tendsto_atTop] at hN
    push Not at hN
    obtain ⟨B,hB⟩ := hN
    let G := (Finset.univ : Finset (Σ M : Fin B, Fin (M.val+1) × Fin (M.val+1))).filter
      (fun z ↦ z.2.2.val=d)
    let S := G.image (fun z ↦ law z.1.val z.2.1 z.2.2)
    have hfreq : ∃ᶠ j in atTop,u j∈S := by
      refine hB.mono fun j hj ↦ ?_
      exact Finset.mem_image.mpr ⟨⟨⟨N j,hj⟩,K j,D j⟩,by simp [G,hD],(he j).symm⟩
    have hmem : q∈(S:Set (ProbabilityMeasure ℕ)) :=
      S.finite_toSet.isClosed.mem_of_frequently_of_tendsto hfreq ht
    obtain ⟨z,hz,hq'⟩ := Finset.mem_image.mp (show q∈S from hmem)
    have hz' : z.2.2.val=d := (Finset.mem_filter.mp hz).2
    have hN' : 0<z.1.val := by have := z.2.2.isLt; omega
    exact ⟨((z.2.1.val:ℝ)/z.1.val,(z.1.val:ℝ)⁻¹),
      Or.inr ⟨z.1.val,z.2.1,z.2.2,hN',hz',rfl,hq'.symm⟩⟩

/-- Finite support reduces weak convergence to convergence of its cells. -/
theorem finite_support_integral (d : ℕ) (q : ProbabilityMeasure ℕ)
    (hq : ∀ k>d, (q:Measure ℕ) {k}=0) (f : BoundedContinuousFunction ℕ ℝ) :
    (∫ x, f x ∂(q:Measure ℕ)) =
      ∑ j : Fin (d+1), (q:Measure ℕ).real {j.val}*f j.val := by
  let S : Set ℕ := ⋃ j : Fin (d+1), {j.val}
  have hS : S=Iic d := by ext k; simp [S]
  have hz : (q:Measure ℕ) Sᶜ=0 := by
    rw [hS,compl_Iic,show Ioi d=⋃ k ∈ Ioi d, ({k}:Set ℕ) by ext k; simp]
    exact (measure_biUnion_null_iff (Set.to_countable (Ioi d))).mpr (fun k hk ↦ hq k hk)
  have hi := BoundedContinuousFunction.integrable (q:Measure ℕ) f
  rw [← integral_add_compl (show MeasurableSet S from (Set.to_countable S).measurableSet) hi,
    Measure.restrict_eq_zero.mpr hz,integral_zero_measure,add_zero]
  unfold S
  rw [integral_iUnion_fintype (s:=fun j : Fin (d+1) ↦ ({j.val}:Set ℕ)) (fun j ↦ measurableSet_singleton j.val)
    (by intro i j hij; simpa using fun h ↦ hij (Fin.ext h))
    (fun _ ↦ hi.integrableOn)]
  apply Finset.sum_congr rfl
  intro j _
  rw [integral_singleton,smul_eq_mul]

theorem urn_support {N : ℕ} (K D : Fin (N+1)) (k : ℕ) (hk : D.val<k) :
    (law N K D:Measure ℕ) {k}=0 := by
  have he : (law N K D:Measure ℕ).real {k}=0 := by
    rw [law_mass]
    apply le_antisymm _ (mass_nonneg _ _ _ _)
    by_contra! h
    have H := (mass_pos_iff _ _ _ _).mp h
    unfold UnivariateML.Hypergeometric.Compatible at H
    omega
  calc
    _ = ENNReal.ofReal ((law N K D:Measure ℕ).real {k}) := (ENNReal.ofReal_toReal (measure_ne_top _ _)).symm
    _ = 0 := by rw [he]; simp

theorem binomial_support {d : ℕ} (p : I) (k : ℕ) (hk : d<k) :
    (binomial d p) {k}=0 := by
  have he : (binomial d p).real {k}=0 := by rw [binomial_real_singleton]; simp [Nat.choose_eq_zero_of_lt hk]
  calc
    _ = ENNReal.ofReal ((binomial d p).real {k}) := (ENNReal.ofReal_toReal (measure_ne_top _ _)).symm
    _ = 0 := by rw [he]; simp

/-- Every binomial law is actually in the weak closure of fixed-margin
finite urns, by rounding the marked count. -/
theorem binomial_mem_closure (d : ℕ) (p : I) :
    (⟨binomial d p,inferInstance⟩ : ProbabilityMeasure ℕ)∈closure (held d) := by
  obtain ⟨A,N,hN,hcompat,hprop,_⟩ :=
    UnivariateML.Discrete4Hyper.held_draw_reaches_binomial_face (fun _ : Fin 1 ↦ 0)
      d (by simp) p.property
  have hA (j : ℕ) : A j≤N j := by
    have h := hcompat j 0
    unfold UnivariateML.Hypergeometric.Compatible at h
    omega
  have hD (j : ℕ) : d≤N j := by
    have h := hcompat j 0
    unfold UnivariateML.Hypergeometric.Compatible at h
    omega
  let K (j : ℕ) : Fin (N j+1) := ⟨A j,by have := hA j; omega⟩
  let D (j : ℕ) : Fin (N j+1) := ⟨d,by have := hD j; omega⟩
  let Q (j : ℕ) := law (N j) (K j) (D j)
  apply isClosed_closure.mem_of_tendsto
    (f:=Q) (b:=atTop) (x:=⟨binomial d p,inferInstance⟩)
  · apply ProbabilityMeasure.tendsto_iff_forall_integral_tendsto.mpr
    intro f
    have h1 (j : ℕ) := finite_support_integral d (Q j) (fun k hk ↦ urn_support (K j) (D j) k hk) f
    have h2 := finite_support_integral d (⟨binomial d p,inferInstance⟩ : ProbabilityMeasure ℕ)
      (fun k hk ↦ binomial_support p k hk) f
    simp_rw [h1,h2]
    apply tendsto_finsetSum
    intro k _
    have h := UnivariateML.Discrete4Hyper.mass_binomial_limit p.property hN
      (Eventually.of_forall hA) hprop d k.val
    apply Tendsto.mul_const (f k.val)
    change Tendsto (fun j ↦ (law (N j) (K j) (D j):Measure ℕ).real {k.val})
      atTop (𝓝 ((binomial d p).real {k.val}))
    simp only [law_mass,binomial_real_singleton]
    exact h
  · exact Eventually.of_forall fun j ↦ subset_closure ⟨N j,K j,D j,rfl,rfl⟩

theorem closure_held_eq_model {d : ℕ} (hd : 0<d) :
    closure (held d) = RateupHyperMLE.model d := by
  apply subset_antisymm (fixed_closure_subset_model hd)
  rintro q ⟨z,hz⟩
  rcases hz with ⟨p,rfl,rfl⟩|⟨N,K,D,hN,hD,rfl,rfl⟩
  · exact binomial_mem_closure d p
  · exact subset_closure ⟨N,K,D,hD,rfl⟩

theorem model_subset_allfree {d : ℕ} (hd : 0<d) :
    RateupHyperMLE.model d ⊆ closure urns := by
  rw [← closure_held_eq_model hd]
  apply closure_mono
  rintro q ⟨N,K,D,hD,rfl⟩
  exact ⟨N,K,D,rfl⟩

/-- Uniform good sample event for the full closure, including every
competitive law (not just one selected maximizer). -/
def goodSample (d : ℕ) (p : I) {n : ℕ} (x : Fin n→ℕ) : Prop :=
    ∀ q∈closure urns,
      Lattice.massLikelihood x (⟨binomial d p,inferInstance⟩ : ProbabilityMeasure ℕ) ≤
        Lattice.massLikelihood x q →
      q∈RateupHyperMLE.model d ∧ 0<(q:Measure ℕ).real {0} ∧ 0<(q:Measure ℕ).real {d}

theorem good_event {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (d : ℕ) (hd : 0<d) (p : I) (hp : (p:ℝ)∈Ioo 0 1)
    (s : IIDSample P (binomial d p)) :
    Tendsto (fun n ↦ P {w | ¬goodSample d p (fun i : Fin n ↦ s.obs i w)}) atTop (𝓝 0) := by
  have hs : ∀ᵐ w ∂P, ∀ i : ℕ, s.obs i w≤d :=
    ae_all_iff.mpr fun i ↦ ae_le_of_hasLaw_binomial (s.law i)
  have hpos (k : ℕ) (hk : k≤d) : 0<(binomial d p).real {k} := by
    rw [binomial_real_singleton]
    exact mul_pos (mul_pos (by exact_mod_cast Nat.choose_pos hk)
      (pow_pos hp.1 _)) (pow_pos (sub_pos.mpr hp.2) _)
  have hocc := Lattice.eventually_full_occupancy s (Finset.Iic d)
    (fun k hk ↦ hpos k (Finset.mem_Iic.mp hk))
  let G (n : ℕ) : Set Ω := {w | goodSample d p (fun i : Fin n ↦ s.obs i w)}
  have hG : ∀ n,NullMeasurableSet (G n) P := by
    intro n
    let D : Ω→(Fin n→ℕ) := fun w i ↦ s.obs i w
    have hm : AEMeasurable D P := aemeasurable_pi_iff.mpr fun i ↦ (s.law i).aemeasurable
    exact hm.nullMeasurableSet_preimage (Set.to_countable {x : Fin n→ℕ | goodSample d p x}).measurableSet
  apply nullEvent_failure hG
  filter_upwards [hs,hocc,allfree_closure_reduction d hd p hp s] with w hs ho hr
  filter_upwards [ho,hr] with n ho hr
  intro q hq hc
  have hposprod : 0<Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)
      (⟨binomial d p,inferInstance⟩ : ProbabilityMeasure ℕ) :=
    Finset.prod_pos fun i _ ↦ hpos _ (hs i)
  have hcell (k : ℕ) (hk : k≤d) : 0<(q:Measure ℕ).real {k} := by
    by_contra! hz
    obtain ⟨i,hi,he⟩ := ho k (Finset.mem_Iic.mpr hk)
    have hzero : Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w) q=0 := by
      unfold Lattice.massLikelihood
      apply Finset.prod_eq_zero (Finset.mem_univ (⟨i,Finset.mem_range.mp hi⟩ : Fin n))
      change (q:Measure ℕ).real {s.obs i w}=0
      rw [he]
      exact le_antisymm hz measureReal_nonneg
    linarith
  exact ⟨closure_held_eq_model hd ▸ hr q hq hc,hcell 0 (by omega),hcell d le_rfl⟩

open RateupHyperMLE
open HyperFaceRecoveryChart

noncomputable local instance : MeasurableSpace (ProbabilityMeasure ℕ) := borel _
local instance : BorelSpace (ProbabilityMeasure ℕ) := ⟨rfl⟩

def valid (d : ℕ) (q : ProbabilityMeasure ℕ) : Prop :=
    q∈model d ∧ 0<(q:Measure ℕ).real {0} ∧ 0<(q:Measure ℕ).real {d}

theorem valid_measurableSet {d : ℕ} (hd : 0<d) :
    MeasurableSet {q : ProbabilityMeasure ℕ | valid d q} := by
  change MeasurableSet (model d ∩ ({q | 0<(q:Measure ℕ).real {0}} ∩
    {q | 0<(q:Measure ℕ).real {d}}))
  rw [← closure_held_eq_model hd]
  exact isClosed_closure.measurableSet.inter ((isOpen_lt continuous_const (cell_continuous 0)).measurableSet.inter
    (isOpen_lt continuous_const (cell_continuous d)).measurableSet)

noncomputable def quotientChart (d : ℕ) (q : ProbabilityMeasure ℕ) : ℝ×ℝ :=
    let y := cellOdds d ((q:Measure ℕ).real {0},(q:Measure ℕ).real {1},(q:Measure ℕ).real {2})
    (markedFraction d y.1 y.2, invPopulation d y.1 y.2)

theorem quotientChart_measurable (d : ℕ) : Measurable (quotientChart d) := by
  unfold quotientChart cellOdds markedFraction invPopulation den
  dsimp
  have h0 := (cell_continuous 0).measurable
  have h1 := (cell_continuous 1).measurable
  have h2 := (cell_continuous 2).measurable
  fun_prop

noncomputable def trimmedChart (d : ℕ) (p : I) (q : ProbabilityMeasure ℕ) : ℝ×ℝ := by
  classical
  exact if valid d q then quotientChart d q else (p,0)

noncomputable def trimmedLaw (d : ℕ) (p : I) (q : ProbabilityMeasure ℕ) : ProbabilityMeasure ℕ := by
  classical
  exact if valid d q then q else ⟨binomial d p,inferInstance⟩

theorem trimmedChart_measurable {d : ℕ} (hd : 0<d) (p : I) :
    Measurable (trimmedChart d p) := by
  classical
  exact Measurable.ite (valid_measurableSet hd) (quotientChart_measurable d) measurable_const

theorem trimmed_represents {d : ℕ} (hd : 2≤d) (p : I) (q : ProbabilityMeasure ℕ) :
    Represents d (trimmedChart d p q) (trimmedLaw d p q) := by
  classical
  by_cases h : valid d q
  · obtain ⟨z,hz⟩ := h.1
    have he := recover_labels hd hz h.2.1 h.2.2
    change quotientChart d q=z at he
    simpa [trimmedChart,trimmedLaw,h,he] using hz
  · have hh : trimmedChart d p q=((p:ℝ),0) := by simp [trimmedChart,h]
    have hq : trimmedLaw d p q=⟨binomial d p,inferInstance⟩ := by simp [trimmedLaw,h]; rfl
    rw [hh,hq]
    exact Or.inl ⟨p,rfl,rfl⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def quotientEstimate {d : ℕ} (hd : 0<d) (p : I)
    (fit : ℕ→Ω→ProbabilityMeasure ℕ) (hf : ∀ n,Measurable (fit n)) :
    EstimatorSequence Ω (ℝ×ℝ) :=
  ⟨fun n ↦ trimmedChart d p ∘ fit n,fun n ↦ (trimmedChart_measurable hd p).comp (hf n)⟩

theorem trimmed_maximizes {d : ℕ} (hd : 2≤d) (p : I) (hp : (p:ℝ)∈Ioo 0 1)
    (s : IIDSample P (binomial d p)) (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (hmem : ∀ n w,fit n w∈closure urns)
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      (closure urns) (fit n w)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      (model d) (trimmedLaw d p (fit n w))}) atTop (𝓝 0) := by
  have hd' : 0<d := by omega
  have htruth := model_subset_allfree hd' (truth_mem d p)
  have hg := good_event d hd' p hp s
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using hg.add hfit) (Eventually.of_forall fun _ ↦ bot_le) ?_
  apply Eventually.of_forall
  intro n
  refine (measure_union_le _ _).trans' (measure_mono ?_)
  intro w hw
  by_contra h
  have h1 : goodSample d p (fun i : Fin n ↦ s.obs i w) := by
    by_contra hn; exact h (Or.inl hn)
  have h2 : IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      (closure urns) (fit n w) := by
    by_contra hn; exact h (Or.inr hn)
  have hvalid : valid d (fit n w) := h1 _ (hmem n w) (h2 htruth)
  apply hw
  have he : trimmedLaw d p (fit n w)=fit n w := by
    classical
    simp [trimmedLaw,hvalid]
  rw [he]
  intro q hq
  exact h2 (model_subset_allfree hd' hq)

/-- The trim is a genuine high-probability modification, so it
does not impose an extra localization assumption on the fitted law. -/
theorem valid_in_probability {d : ℕ} (hd : 2≤d) (p : I) (hp : (p:ℝ)∈Ioo 0 1)
    (s : IIDSample P (binomial d p)) (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (hmem : ∀ n w,fit n w∈closure urns)
    (hm : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      (closure urns) (fit n w)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {w | ¬valid d (fit n w)}) atTop (𝓝 0) := by
  have hd' : 0<d := by omega
  have htruth := model_subset_allfree hd' (truth_mem d p)
  have hg := good_event d hd' p hp s
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using hg.add hm) (Eventually.of_forall fun _ ↦ bot_le) ?_
  apply Eventually.of_forall
  intro n
  refine (measure_union_le _ _).trans' (measure_mono ?_)
  intro w hw
  by_contra h
  have hg' : goodSample d p (fun i : Fin n ↦ s.obs i w) := by
    by_contra hn; exact h (Or.inl hn)
  have hm' : IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      (closure urns) (fit n w) := by
    by_contra hn; exact h (Or.inr hn)
  exact hw (hg' _ (hmem n w) (hm' htruth))

theorem actual_quotient_labels {d N : ℕ} (hd : 2≤d) (hN : 0<N)
    (K D : Fin (N+1)) (hmin : min K.val D.val=d)
    (h0 : 0<(law N K D:Measure ℕ).real {0}) (hD : 0<(law N K D:Measure ℕ).real {d}) :
    quotientChart d (law N K D)=(((max K.val D.val:ℕ):ℝ)/N,(N:ℝ)⁻¹) := by
  have hrep : Represents d (((max K.val D.val:ℕ):ℝ)/N,(N:ℝ)⁻¹) (law N K D) := by
    rcases le_total K.val D.val with h|h
    · refine Or.inr ⟨N,D,K,hN,by simpa [min_eq_left h] using hmin,?_,law_swap N K D⟩
      rw [max_eq_right h]
    · refine Or.inr ⟨N,K,D,hN,by simpa [min_eq_right h] using hmin,?_,rfl⟩
      rw [max_eq_left h]
  exact recover_labels hd hrep h0 hD

/-- The full weak-closure MLE, in the identified orientation, has the
irrational-binomial information projection limit. -/
theorem allfree_irrational_limit {d : ℕ} (hd : 2≤d) (p : I)
    (hp : (p:ℝ)∈Ioo 0 1) (hirr : Irrational (p:ℝ))
    (s : IIDSample P (binomial d p)) (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (hf : ∀ n,Measurable (fit n))
    (hmem : ∀ n w,fit n w∈closure urns)
    (hm : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      (closure urns) (fit n w)}) atTop (𝓝 0)) :
    TendstoInDistribution (fun (n : ℕ) w ↦ scaled p (sqrt (n:ℝ)) (trimmedChart d p (fit n w)))
      atTop (fun z : ℝ×ℝ ↦ (z.1,max 0 z.2)) (fun _ ↦ P)
      ((gaussianReal 0 (1/RateupHyperLAN.infoP d p).toNNReal).prod
        (gaussianReal 0 (1/RateupHyperLAN.infoT d).toNNReal)) := by
  exact irrational_mle_limit hd hp.1 hp.2 hirr s
    (fun n w ↦ trimmedLaw d p (fit n w))
    (quotientEstimate (by omega : 0<d) p fit hf)
    (fun n w ↦ trimmed_represents hd p (fit n w)) (trimmed_maximizes hd p hp s fit hmem hm)

theorem allfree_rational_limit {d : ℕ} (hd : 2≤d) (p : I)
    (hp : (p:ℝ)∈Ioo 0 1) (r q : ℕ) (hr : 0<r) (hrq : r<q)
    (hc : Nat.Coprime r q) (hpq : (p:ℝ)=(r:ℝ)/q)
    (s : IIDSample P (binomial d p)) (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (hf : ∀ n,Measurable (fit n))
    (hmem : ∀ n w,fit n w∈closure urns)
    (hm : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      (closure urns) (fit n w)}) atTop (𝓝 0)) :
    ∃ b : (ℝ×ℝ)→(ℝ×ℝ),Measurable b ∧
      (∀ z,b z∈HyperRationalMesh.raySet q ∧
        ∀ h∈HyperRationalMesh.raySet q,
          RateupHyperProjection.loss (RateupHyperLAN.infoP d p) (RateupHyperLAN.infoT d) z (b z)≤
          RateupHyperProjection.loss (RateupHyperLAN.infoP d p) (RateupHyperLAN.infoT d) z h) ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ scaled p (sqrt (n:ℝ)) (trimmedChart d p (fit n w)))
        atTop b (fun _ ↦ P)
        ((gaussianReal 0 (1/RateupHyperLAN.infoP d p).toNNReal).prod
          (gaussianReal 0 (1/RateupHyperLAN.infoT d).toNNReal)) := by
  exact rational_mle_limit hd hp.1 hp.2 r q hr hrq hc hpq s
    (fun n w ↦ trimmedLaw d p (fit n w))
    (quotientEstimate (by omega : 0<d) p fit hf)
    (fun n w ↦ trimmed_represents hd p (fit n w)) (trimmed_maximizes hd p hp s fit hmem hm)

/-- The fixed marked-count model has the same closure as the fixed
draw-count model, including the binomial face. Its fraction coordinate is
the draw fraction, not the marked fraction. -/
def heldMarked (d : ℕ) : Set (ProbabilityMeasure ℕ) :=
    {q | ∃ N K D, K.val=d ∧ q=law N K D}

theorem held_marked_closure_eq {d : ℕ} (hd : 0<d) :
    closure (heldMarked d) = model d := by
  rw [← closure_held_eq_model hd]
  congr 1
  ext q
  constructor <;> rintro ⟨N,K,D,h,rfl⟩
  · exact ⟨N,D,K,h,law_swap N K D⟩
  · exact ⟨N,D,K,h,law_swap N K D⟩

theorem held_marked_represented {d N : ℕ} (hN : 0<N) (K D : Fin (N+1))
    (hd : K.val=d) :
    Represents d ((D.val:ℝ)/N,(N:ℝ)⁻¹) (law N K D) := by
  exact Or.inr ⟨N,D,K,hN,hd,rfl,law_swap N K D⟩

/-- Binary truth has only a probability coordinate. This covers the
full model and either single-margin hold equal to one. -/
theorem binary_limit (p : I) (s : IIDSample P (binomial 1 p))
    (C : Set (ProbabilityMeasure ℕ))
    (hC : C=closure urns ∨ C=closure (held 1) ∨ C=closure (heldMarked 1))
    (fit : ℕ→Ω→ProbabilityMeasure ℕ) (hf : ∀ n,Measurable (fit n))
    (hm : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      C (fit n w)}) atTop (𝓝 0)) :
    Consistent P (fun n w ↦ (fit n w:Measure ℕ).real {1}) (p:ℝ) ∧
    TendstoInDistribution (rootNError (fun n w ↦ (fit n w:Measure ℕ).real {1}) (p:ℝ))
      atTop id (fun _ ↦ P) (gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal) := by
  let sample : IIDSample P (Lattice.pairLaw (0:ℕ) 1 p : Measure ℕ) :=
    ⟨s.obs,s.independent,fun i ↦ by rw [pair_binary_law_eq]; exact s.law i⟩
  let a : EstimatorSequence Ω ℝ :=
    ⟨fun n w ↦ (fit n w:Measure ℕ).real {1},fun n ↦ (cell_continuous 1).measurable.comp (hf n)⟩
  apply HyperBinaryFaceLimit.binary_mle_limit p sample C _ fit a (fun _ _ ↦ rfl) hm
  rcases hC with rfl|rfl|rfl
  · left
    intro N hN K
    exact subset_closure ⟨N,K,⟨1,by omega⟩,rfl⟩
  · left
    intro N hN K
    exact subset_closure ⟨N,K,⟨1,by omega⟩,rfl,rfl⟩
  · right
    intro N hN K
    exact subset_closure ⟨N,⟨1,by omega⟩,K,rfl,rfl⟩

#print axioms valid_in_probability
#print axioms actual_quotient_labels
#print axioms binary_limit
#print axioms held_marked_closure_eq
#print axioms allfree_irrational_limit
#print axioms allfree_rational_limit
#print axioms binomial_mem_closure
#print axioms closure_held_eq_model
#print axioms fixed_closure_subset_model
#print axioms wrong_closure_excluded
#print axioms allfree_closure_reduction

end Asymptotics.Disc2HyperClosure
end
