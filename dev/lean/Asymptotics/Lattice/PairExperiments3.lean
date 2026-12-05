module

public import Asymptotics.Lattice.JointPair3
import all Asymptotics.Lattice.Leakage
public import Asymptotics.Families.CMBCells3
public import Asymptotics.Families.CMPCells2
public import Asymptotics.Families.BetaBinomialCells3
public import Asymptotics.Families.DiscreteGammaCells3
public import Asymptotics.Families.DiscreteNormalCells3
public import Asymptotics.Families.DiscreteWeibullCells3
public import Asymptotics.Families.PIGCells3

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped NNReal unitInterval

namespace Asymptotics.Lattice

/-- Interior pair membership implies membership of the two endpoint
atoms by closedness. This includes constant samples in the closure fit. -/
theorem pair_closure_all {A : Type*} [MetricSpace A] [MeasurableSpace A] [BorelSpace A]
    [Countable A] (C : Set (ProbabilityMeasure A)) (a b : A) (hab : a≠b)
    (hc : ∀ p : I, (p:ℝ)∈Ioo 0 1 → pairLaw a b p∈closure C)
    (p : I) : pairLaw a b p∈closure C := by
  let v (n : ℕ) : ℝ := ((n:ℝ)*(p:ℝ)+1)/((n:ℝ)+2)
  have hv (n : ℕ) : v n∈Ioo 0 1 := by
    constructor
    · dsimp [v]
      exact div_pos (by have h := mul_nonneg (Nat.cast_nonneg n) p.2.1; linarith) (by positivity)
    · dsimp [v]
      apply (div_lt_one (by positivity)).2
      have h := mul_le_mul_of_nonneg_left p.2.2 (Nat.cast_nonneg n : (0:ℝ)≤n)
      linarith
  let u (n : ℕ) : I := ⟨v n,(hv n).1.le,(hv n).2.le⟩
  have ht : Tendsto v atTop (𝓝 (p:ℝ)) := by
    have h := tendsto_add_mul_div_add_mul_atTop_nhds (1:ℝ) 2 (p:ℝ) one_ne_zero
    rw [div_one] at h
    apply h.congr
    intro n
    dsimp [v,Function.comp_def]
    congr 1 <;> ring
  rw [← closure_closure (s:=C)]
  apply pair_mem_closure_of_mass_limits (l:=atTop) (closure C) a b hab p (fun n ↦ pairLaw a b (u n))
  · exact Eventually.of_forall fun n ↦ hc (u n) (hv n)
  · simp_rw [pairLaw_mass_a a b hab]
    exact ht.const_sub 1
  · simp_rw [pairLaw_mass_b a b hab]
    exact ht

/-- Saturated closure MLE for every sample supported on the two cells. -/
theorem free_pair_closure_fit {A : Type*} [MetricSpace A] [MeasurableSpace A] [BorelSpace A]
    [Countable A] (C : Set (ProbabilityMeasure A)) (a b : A) (hab : a≠b)
    (hc : ∀ p : I, (p:ℝ)∈Ioo 0 1 → pairLaw a b p∈closure C)
    {n : ℕ} (hn : 0<n) (x : Fin n→A) (hx : ∀ i, x i=a∨x i=b) :
    ∃ p : I, (n:ℝ)*(p:ℝ)=(∑ i : Fin n,escapeMark {a} (x i):ℕ) ∧
      pairLaw a b p∈closure C ∧
      ∀ q∈closure C, IsMaxOn (massLikelihood x) (closure C) q ↔ q=pairLaw a b p := by
  obtain ⟨p,hcount,h⟩ := pair_saturated_mle hn a b hab x hx
  have hc' : (n:ℝ)*(p:ℝ)=(∑ i : Fin n,escapeMark {a} (x i):ℕ) := by
    rw [hcount]
    congr 1
    apply Finset.sum_congr rfl
    intro i _
    rcases hx i with hi|hi <;> simp [hi,escapeMark,hab,hab.symm]
  have hp := pair_closure_all C a b hab hc p
  refine ⟨p,hc',hp,?_⟩
  intro q hq
  constructor
  · intro hm
    exact (h q).2.mp (le_antisymm (h q).1 (hm hp))
  · rintro rfl z hz
    exact (h z).1

/-- A law-level conclusion includes every pair distribution in the
closure, the saturated argmax, and actual joint local alternatives. -/
structure FreePairResult {A : Type*} [MetricSpace A] [MeasurableSpace A] [BorelSpace A]
    [Countable A] (C : Set (ProbabilityMeasure A)) (a b : A) : Prop where
  distinct : a≠b
  allPairs : ∀ p : I, pairLaw a b p∈closure C
  experiment : ∀ p : I, (p:ℝ)∈Ioo 0 1 → ∀ h : ℝ≥0, 0<h →
    ∃ μ : ℕ→ProbabilityMeasure A, (∀ n, μ n∈C) ∧
      (∀ {Ω : ℕ→Type} [∀ n, MeasurableSpace (Ω n)]
        {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
        (s : ∀ n, IIDSample (P n) (μ n:Measure A)),
        TendstoInDistribution (fun n ↦ jointPairCount a b p n (s n).obs)
          atTop id P ((gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal).prod (poissonMeasure h)))

theorem FreePairResult.fit {A : Type*} [MetricSpace A] [MeasurableSpace A] [BorelSpace A]
    [Countable A] {C : Set (ProbabilityMeasure A)} {a b : A} (H : FreePairResult C a b)
    {n : ℕ} (hn : 0<n) (x : Fin n→A) (hx : ∀ i, x i=a∨x i=b) :
    ∃ p : I, (n:ℝ)*(p:ℝ)=(∑ i : Fin n,escapeMark {a} (x i):ℕ) ∧
      pairLaw a b p∈closure C ∧
      ∀ q∈closure C, IsMaxOn (massLikelihood x) (closure C) q ↔ q=pairLaw a b p :=
  free_pair_closure_fit C a b H.distinct (fun p _ ↦ H.allPairs p) hn x hx

theorem FreePairResult.mono {A : Type*} [MetricSpace A] [MeasurableSpace A] [BorelSpace A]
    [Countable A] {C D : Set (ProbabilityMeasure A)} {a b : A} (H : FreePairResult C a b)
    (hCD : C⊆D) : FreePairResult D a b := by
  refine ⟨H.distinct,fun p ↦ closure_mono hCD (H.allPairs p),?_⟩
  intro p hp h hh
  obtain ⟨μ,hμ,he⟩ := H.experiment p hp h hh
  exact ⟨μ,fun n ↦ hCD (hμ n),he⟩

theorem free_pair_of_exact_chart {A : Type*} [MetricSpace A] [MeasurableSpace A] [BorelSpace A] [DiscreteTopology A]
    [Countable A] (C : Set (ProbabilityMeasure A)) (a b : A) (hab : a≠b)
    (hc : ∀ p : I, (p:ℝ)∈Ioo 0 1 → ∃ ε>0, ∀ l∈Ioo 0 ε, ∃ q∈C,
      (q:Measure A).real {a}=(1-l)*(1-(p:ℝ)) ∧
      (q:Measure A).real {b}=(1-l)*(p:ℝ)) : FreePairResult C a b := by
  refine ⟨hab,pair_closure_all C a b hab (fun p hp ↦ fixed_pair_mem_closure_of_chart C a b hab p (hc p hp)),?_⟩
  intro p hp h hh
  exact joint_pair_chart_experiment C a b hab p h hh (hc p hp)

theorem free_pair_of_approx_chart {A : Type*} [MetricSpace A] [MeasurableSpace A] [BorelSpace A]
    [Countable A] (C : Set (ProbabilityMeasure A)) (a b : A) (hab : a≠b)
    (hm : ∀ p : I, (p:ℝ)∈Ioo 0 1 → pairLaw a b p∈closure C)
    (hc : ∀ p : I, (p:ℝ)∈Ioo 0 1 → ∃ ε>0, ∀ l∈Ioo 0 ε, ∃ q∈C,
      (q:Measure A).real {a}+(q:Measure A).real {b}=1-l ∧
      |(q:Measure A).real {b}-(1-l)*(p:ℝ)|≤l) : FreePairResult C a b := by
  refine ⟨hab,pair_closure_all C a b hab hm,?_⟩
  intro p hp h hh
  exact approx_pair_chart_experiment C a b hab p h hh (hc p hp)

/-- The beta-binomial fixed-size endpoint face. -/
theorem betaBinomial_endpoint_experiment {m : ℕ} (hm : 2≤m) :
    FreePairResult {q : ProbabilityMeasure ℕ | ∃ a b, ∃ ha : 0<a, ∃ hb : 0<b,
      q=BetaBinomialAtoms.law m a b ha hb} 0 m := by
  apply free_pair_of_approx_chart _ _ _ (by omega)
    (betaBinomial_endpoint_pair_closure m (by omega))
  intro p hp
  obtain ⟨ε,hε,hchart⟩ := BetaBinomialAtoms.endpoint_leakage_chart hm p hp
  refine ⟨ε,hε,?_⟩
  intro l hl
  obtain ⟨s,hs,ha,hb,h1,h2⟩ := hchart l hl
  exact ⟨_,⟨_,_,ha,hb,rfl⟩,h1,h2⟩

/-- Size-free beta-binomial contains the entire fixed-size endpoint
experiment. Saturation makes the closure argmax global over all sizes. -/
theorem betaBinomial_endpoint_experiment_allFree {m : ℕ} (hm : 2≤m) :
    FreePairResult {q : ProbabilityMeasure ℕ | ∃ N a b, ∃ ha : 0<a, ∃ hb : 0<b,
      q=BetaBinomialAtoms.law N a b ha hb} 0 m :=
  (betaBinomial_endpoint_experiment hm).mono (fun q ⟨a,b,ha,hb,h⟩ ↦ ⟨m,a,b,ha,hb,h⟩)

/-- The fixed-size CMB adjacent and endpoint pair experiments. -/
theorem cmb_adjacent_experiment {N c : ℕ} (hN : 2≤N) (hc : c<N) :
    FreePairResult {q : ProbabilityMeasure ℕ | ∃ η ν, q=⟨CMBAtoms.lawNat N η ν,inferInstance⟩} c (c+1) := by
  apply free_pair_of_exact_chart _ _ _ (by omega)
  intro p hp
  obtain ⟨ε,hε,hchart⟩ := CMBAtoms.adjacent_chart hN hc p hp
  refine ⟨ε,hε,?_⟩
  intro l hl
  obtain ⟨η,ν,ha,hb⟩ := hchart l hl
  exact ⟨_,⟨η,ν,rfl⟩,ha,hb⟩

theorem cmb_endpoint_experiment {N : ℕ} (hN : 2≤N) :
    FreePairResult {q : ProbabilityMeasure ℕ | ∃ η ν, q=⟨CMBAtoms.lawNat N η ν,inferInstance⟩} 0 N := by
  apply free_pair_of_exact_chart _ _ _ (by omega)
  intro p hp
  obtain ⟨ε,hε,hchart⟩ := CMBAtoms.endpoint_chart hN p hp
  refine ⟨ε,hε,?_⟩
  intro l hl
  obtain ⟨η,ν,ha,hb⟩ := hchart l hl
  exact ⟨_,⟨η,ν,rfl⟩,ha,hb⟩

theorem cmb_adjacent_experiment_allFree {N c : ℕ} (hN : 2≤N) (hc : c<N) :
    FreePairResult {q : ProbabilityMeasure ℕ | ∃ M η ν, q=⟨CMBAtoms.lawNat M η ν,inferInstance⟩} c (c+1) :=
  (cmb_adjacent_experiment hN hc).mono (fun q ⟨η,ν,h⟩ ↦ ⟨N,η,ν,h⟩)

theorem cmb_endpoint_experiment_allFree {N : ℕ} (hN : 2≤N) :
    FreePairResult {q : ProbabilityMeasure ℕ | ∃ M η ν, q=⟨CMBAtoms.lawNat M η ν,inferInstance⟩} 0 N :=
  (cmb_endpoint_experiment hN).mono (fun q ⟨η,ν,h⟩ ↦ ⟨N,η,ν,h⟩)

theorem cmp_adjacent_experiment (c : ℕ) :
    FreePairResult {q : ProbabilityMeasure ℕ | ∃ η ν, ∃ hd : (η,ν)∈UnivariateML.CMP.domain,
      q=CMPAtoms.law η ν hd} c (c+1) := by
  apply free_pair_of_exact_chart _ _ _ (by omega)
  intro p hp
  obtain ⟨ε,hε,hchart⟩ := CMPAtoms.adjacent_pair_chart c p hp
  refine ⟨ε,hε,?_⟩
  intro l hl
  obtain ⟨η,ν,hd,ha,hb,_⟩ := hchart l hl
  exact ⟨_,⟨η,ν,hd,rfl⟩,ha,hb⟩

theorem discreteGamma_adjacent_experiment (j : ℕ) :
    FreePairResult {q : ProbabilityMeasure ℕ | ∃ a r, ∃ ha : 0<a, ∃ hr : 0<r,
      q=⟨DiscreteGamma.law a r,DiscreteGamma.law_probability ha hr⟩} j (j+1) := by
  apply free_pair_of_approx_chart _ _ _ (by omega) (discreteGamma_adjacent_pair_closure j)
  intro p hp
  obtain ⟨ε,hε,hchart⟩ := DiscreteGamma.adjacent_leakage_chart j p hp
  refine ⟨ε,hε,?_⟩
  intro l hl
  obtain ⟨a,r,ha,hr,h1,h2⟩ := hchart l hl
  exact ⟨_,⟨a,r,ha,hr,rfl⟩,h1,h2⟩

theorem discreteNormal_adjacent_experiment (j : ℤ) :
    FreePairResult {q : ProbabilityMeasure ℤ | ∃ θ, ∃ hd : θ∈UnivariateML.Discrete3DNorm.workingDomain,
      q=⟨DiscreteNormal.law θ,DiscreteNormal.law_probability hd⟩} j (j+1) := by
  apply free_pair_of_approx_chart _ _ _ (by omega) (discreteNormal_adjacent_pair_closure j)
  intro p hp
  obtain ⟨ε,hε,hchart⟩ := DiscreteNormal.adjacent_leakage_chart j p hp
  refine ⟨ε,hε,?_⟩
  intro l hl
  obtain ⟨θ,hd,h1,h2⟩ := hchart l hl
  exact ⟨_,⟨θ,hd,rfl⟩,h1,h2⟩

theorem discreteWeibull_adjacent_experiment (j : ℕ) :
    FreePairResult {q : ProbabilityMeasure ℕ | ∃ θ, ∃ hd : θ∈UnivariateML.DiscreteWeibull.domain,
      q=DiscreteWeibullAtoms.law θ hd} j (j+1) := by
  apply free_pair_of_approx_chart _ _ _ (by omega) (discreteWeibull_adjacent_pair_closure j)
  intro p hp
  obtain ⟨ε,hε,hchart⟩ := DiscreteWeibullAtoms.adjacent_leakage_chart j p hp
  refine ⟨ε,hε,?_⟩
  intro l hl
  obtain ⟨θ,hd,h1,h2⟩ := hchart l hl
  exact ⟨_,⟨θ,hd,rfl⟩,h1,h2⟩

/-- Under the selected pair law the estimated mixture proportion
has the usual Bernoulli root-n limit; the truth's escape count is zero. -/
theorem pair_mixture_clt {A Ω : Type*} [MeasurableSpace A] [MeasurableSingletonClass A]
    [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] [Countable A]
    (a b : A) (hab : a≠b) (p : I) (s : IIDSample P (pairLaw a b p:Measure A)) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ (Real.sqrt (n:ℝ))⁻¹*
      ((∑ i∈Finset.range n,(escapeMark {a} (s.obs i ω):ℝ))-(n:ℝ)*(p:ℝ)))
      atTop id (fun _ ↦ P) (gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal) := by
  let μ := pairLaw a b p
  let z : I := ⟨0,by norm_num,by norm_num⟩
  have H := jointPairCount_limit (μ:=fun _ ↦ (μ:Measure A)) (P:=fun _ ↦ P) (fun _ ↦ s)
    a b hab p (fun _ ↦ z)
    (fun n ↦ by rw [show (μ:Measure A).real {a}=1-(p:ℝ) from pairLaw_mass_a a b hab p]; simp [z])
    (fun n ↦ by rw [show (μ:Measure A).real {b}=(p:ℝ) from pairLaw_mass_b a b hab p]; simp [z])
    0 (by simp [z])
  have hC := H.continuous_comp (continuous_fst : Continuous (Prod.fst : ℝ×ℕ→ℝ))
  have hstay : ∀ᵐ ω ∂P, ∀ i, s.obs i ω=a∨s.obs i ω=b := by
    have hpair : (μ:Measure A).real ({a,b}:Set A)=1 := by
      rw [show ({a,b}:Set A)={a}∪{b} by ext k; simp [or_comm],measureReal_union (by simpa using hab) (measurableSet_singleton _)]
      change (pairLaw a b p:Measure A).real {a}+(pairLaw a b p:Measure A).real {b}=1
      rw [pairLaw_mass_a a b hab,pairLaw_mass_b a b hab]
      ring
    apply ae_all_iff.mpr
    intro i
    apply ((s.law i).ae_iff (p:=fun x ↦ x=a∨x=b) Measurable.of_discrete).2
    have h : (μ:Measure A).real ({a,b}:Set A)ᶜ=0 := by rw [probReal_compl_eq_one_sub (by simp),hpair,sub_self]
    have he := (measureReal_eq_zero_iff (measure_ne_top _ _)).mp h
    exact ae_iff.mpr he
  have hEq (n : ℕ) : (fun ω ↦ (jointPairCount a b p n s.obs ω).1)=ᵐ[P]
      (fun ω ↦ (Real.sqrt (n:ℝ))⁻¹*
        ((∑ i∈Finset.range n,(escapeMark {a} (s.obs i ω):ℝ))-(n:ℝ)*(p:ℝ))) := by
    filter_upwards [hstay] with ω hw
    rw [jointPairCount_coordinates a b hab]
    simp only [Prod.fst]
    congr 2
    apply Finset.sum_congr rfl
    intro i _
    rcases hw i with hi|hi <;> simp [hi,escapeMark,hab,hab.symm]
  have hC' := hC.congr hEq (Eventually.of_forall fun _ ↦ rfl)
  refine ⟨hC'.forall_aemeasurable,aemeasurable_id,?_⟩
  have h := hC'.tendsto
  have he : (⟨((gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal).prod (poissonMeasure 0)).map (Prod.fst ∘ id),
      inferInstance⟩ : ProbabilityMeasure ℝ)=
      ⟨(gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal).map id,inferInstance⟩ := by
    apply Subtype.ext
    simp [Function.comp_def,Measure.map_fst_prod]
  rwa [he] at h

end Asymptotics.Lattice
end
