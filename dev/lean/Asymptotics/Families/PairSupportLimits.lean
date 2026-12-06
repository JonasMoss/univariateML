module

public import Asymptotics.Families.PairClosureInstances
public import Asymptotics.Lattice.FixedPair2
public import Asymptotics.Families.CMPCells2
public import Asymptotics.Basic.Limit

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped unitInterval ENNReal NNReal Classical

namespace Asymptotics.Lattice

variable {A : Type*} [MeasurableSpace A] [MeasurableSingletonClass A] [Countable A]
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

omit [IsProbabilityMeasure P] in
/-- On the true pair, the fitted leakage is exactly zero, and the
conditional mixture is the empirical proportion. The only model-specific
premise is inclusion of the interior pair face in the closed model. -/
theorem pair_face_exact [TopologicalSpace A] [BorelSpace A]
    (C : Set (ProbabilityMeasure A)) (a b : A) (hab : a ≠ b)
    (hC : ∀ t : I, (t:ℝ)∈Ioo 0 1 → pairLaw a b t∈closure C)
    (p : I) (hp : (p:ℝ)∈Ioo 0 1)
    (s : IIDSample P (pairLaw a b p : Measure A)) :
    ∀ᵐ ω ∂P, ∀ᶠ (n : ℕ) in atTop, ∃ t : I, (t:ℝ)∈Ioo 0 1 ∧
      (n:ℝ)*(t:ℝ) = (∑ i : Fin n, if s.obs i ω=b then (1:ℕ) else 0 : ℕ) ∧
      pairLaw a b t∈closure C ∧
      ∀ q∈closure C, IsMaxOn (massLikelihood (fun i : Fin n ↦ s.obs i ω)) (closure C) q
        ↔ q=pairLaw a b t := by
  classical
  let μ : Measure A := pairLaw a b p
  have hmass : μ.real ({a}∪{b}) = 1 := by
    rw [measureReal_union (by simpa using hab) (measurableSet_singleton b)]
    dsimp [μ]
    rw [pairLaw_mass_a a b hab,pairLaw_mass_b a b hab]
    ring
  have hs : ∀ᵐ ω ∂P, ∀ i, s.obs i ω=a ∨ s.obs i ω=b := by
    rw [ae_all_iff]
    intro i
    apply ((s.law i).ae_iff (p:=fun x ↦ x=a ∨ x=b) (by fun_prop)).mpr
    have h : μ.real (({a}∪{b})ᶜ) = 0 := by
      rw [probReal_compl_eq_one_sub (by simp),hmass,sub_self]
    have hz : μ (({a}∪{b})ᶜ) = 0 := by
      change (μ (({a}∪{b})ᶜ)).toReal = 0 at h
      rw [ENNReal.toReal_eq_zero_iff] at h
      exact h.resolve_right (measure_ne_top _ _)
    rw [ae_iff]
    convert hz using 1
    congr 1
  have hocc := eventually_full_occupancy s ({a,b}:Finset A) (by
    intro j hj
    rcases (show j=a ∨ j=b from by simpa using hj) with he|he
    · rw [he,pairLaw_mass_a a b hab]; exact sub_pos.mpr hp.2
    · rw [he,pairLaw_mass_b a b hab]; exact hp.1)
  filter_upwards [hs,hocc] with ω hw ho
  filter_upwards [ho,eventually_gt_atTop (0:ℕ)] with n hnocc hn
  let x : Fin n → A := fun i ↦ s.obs i ω
  obtain ⟨t,ht,hmax⟩ := pair_saturated_mle hn a b hab x (fun i ↦ hw i)
  obtain ⟨i,hi,hia⟩ := hnocc a (by simp)
  obtain ⟨j,hj,hjb⟩ := hnocc b (by simp)
  let z : Fin n → ℕ := fun k ↦ if x k=b then 1 else 0
  have hpos : 0 < ∑ k, z k := by
    have hsingle := Finset.single_le_sum (f:=z) (fun _ _ ↦ Nat.zero_le _) (Finset.mem_univ ⟨j,Finset.mem_range.mp hj⟩)
    have he : z ⟨j,Finset.mem_range.mp hj⟩=1 := by simp [z,x,hjb]
    omega
  have hlt : ∑ k, z k < n := by
    have hsum : ∑ k, z k < ∑ _ : Fin n, (1:ℕ) := by
      apply Finset.sum_lt_sum
      · intro k _; simp [z]; split <;> omega
      · exact ⟨⟨i,Finset.mem_range.mp hi⟩,Finset.mem_univ _,by simp [z,x,hia,hab]⟩
    simpa using hsum
  have hnr : 0 < (n:ℝ) := by exact_mod_cast hn
  have hk : (n:ℝ)*(t:ℝ) = (∑ k, z k : ℕ) := ht
  have hkr : 0 < (∑ k, z k : ℕ) := hpos
  have hki : (∑ k, z k : ℕ) < n := hlt
  have htpos : 0 < (t:ℝ) := by
    by_contra! h
    have hh := mul_nonpos_of_nonneg_of_nonpos hnr.le h
    rw [hk] at hh
    exact (not_le_of_gt (show 0 < ((∑ k, z k : ℕ):ℝ) by exact_mod_cast hkr)) hh
  have htlt : (t:ℝ)<1 := by
    by_contra! h
    have hh := mul_le_mul_of_nonneg_left h hnr.le
    rw [mul_one,hk] at hh
    exact (not_le_of_gt (show ((∑ k, z k : ℕ):ℝ)<(n:ℝ) by exact_mod_cast hki)) hh
  have hmem := hC t ⟨htpos,htlt⟩
  refine ⟨t,⟨htpos,htlt⟩,ht,hmem,?_⟩
  intro q hq
  constructor
  · intro h
    exact (hmax q).2.mp (le_antisymm (hmax q).1 (h hmem))
  · rintro rfl r _
    exact (hmax r).1

omit [Countable A] in
/-- The empirical mixture has ordinary Bernoulli information even though
the transverse coordinate has changing support. -/
theorem pair_count_clt (a b : A) (hab : a ≠ b) (p : I)
    (s : IIDSample P (pairLaw a b p : Measure A)) :
    TendstoInDistribution
      (fun (n : ℕ) ω ↦ (Real.sqrt (n:ℝ))⁻¹ *
        ((∑ i∈Finset.range n, ({b}:Set A).indicator (fun _ ↦ (1:ℝ)) (s.obs i ω)) - (n:ℝ)*(p:ℝ)))
      atTop id (fun _ ↦ P) (gaussianReal 0 ((p:ℝ)*(1-(p:ℝ))).toNNReal) := by
  let ν : Measure A := pairLaw a b p
  let g := ({b}:Set A).indicator (fun _ ↦ (1:ℝ))
  let X i := g ∘ s.obs i
  have hg : Measurable g := measurable_const.indicator (measurableSet_singleton _)
  have hG : MemLp g 2 ν := (memLp_const _).indicator (measurableSet_singleton _).nullMeasurableSet
  have hmean : (∫ x,g x ∂ν)=(p:ℝ) := by
    unfold g
    rw [integral_indicator (measurableSet_singleton _),integral_const]
    rw [smul_eq_mul,mul_one,measureReal_def,Measure.restrict_apply_univ]
    change ν.real {b} = (p:ℝ)
    exact pairLaw_mass_b a b hab p
  have hsq : (fun x ↦ g x^2)=g := by
    funext x; by_cases hx : x∈({b}:Set A)
    · unfold g; rw [indicator_of_mem hx]; norm_num
    · unfold g; rw [indicator_of_notMem hx]; norm_num
  have hmX : (∫ ω,X 0 ω ∂P)=(p:ℝ) :=
    ((s.law 0).integral_comp hg.aestronglyMeasurable).trans hmean
  have hvX : Var[X 0;P] = (p:ℝ)*(1-(p:ℝ)) := by
    rw [variance_eq_sub ((s.law 0).memLp_comp hG),hmX]
    have he : (∫ ω,(X 0 ω)^2 ∂P)=(p:ℝ) := by
      calc
        _ = (∫ x,g x^2 ∂ν) := (s.law 0).integral_comp (hg.pow_const 2).aestronglyMeasurable
        _ = _ := by rw [hsq,hmean]
    change (∫ ω,(X 0 ω)^2 ∂P) - (p:ℝ)^2 = _
    rw [he]; ring
  have hY : HasLaw id (gaussianReal 0 Var[X 0;P].toNNReal)
      (gaussianReal 0 ((p:ℝ)*(1-(p:ℝ))).toNNReal) := hvX ▸ HasLaw.id
  have h := tendstoInDistribution_inv_sqrt_mul_sum_sub hY ((s.law 0).memLp_comp hG)
    (s.independent.comp (fun _ ↦ g) (fun _ ↦ hg)) (fun i ↦ (s.identDistrib i 0).comp hg)
  rw [hmX] at h
  exact h


/-- Combined exact closure maximization and the identified mixture limit. -/
def PairMLELimit [TopologicalSpace A] [BorelSpace A]
    (C : Set (ProbabilityMeasure A)) (a b : A) (p : I)
    (s : IIDSample P (pairLaw a b p : Measure A)) : Prop :=
  (∀ᵐ ω ∂P, ∀ᶠ (n : ℕ) in atTop, ∃ t : I, (t:ℝ)∈Ioo 0 1 ∧
      (n:ℝ)*(t:ℝ) = (∑ i : Fin n, if s.obs i ω=b then (1:ℕ) else 0 : ℕ) ∧
      pairLaw a b t∈closure C ∧
      ∀ q∈closure C, IsMaxOn (massLikelihood (fun i : Fin n ↦ s.obs i ω)) (closure C) q
        ↔ q=pairLaw a b t) ∧
  TendstoInDistribution
      (fun (n : ℕ) ω ↦ (Real.sqrt (n:ℝ))⁻¹ *
        ((∑ i∈Finset.range n, ({b}:Set A).indicator (fun _ ↦ (1:ℝ)) (s.obs i ω)) - (n:ℝ)*(p:ℝ)))
      atTop id (fun _ ↦ P) (gaussianReal 0 ((p:ℝ)*(1-(p:ℝ))).toNNReal)

theorem pair_mle_limit [TopologicalSpace A] [BorelSpace A]
    (C : Set (ProbabilityMeasure A)) (a b : A) (hab : a ≠ b)
    (hC : ∀ t : I, (t:ℝ)∈Ioo 0 1 → pairLaw a b t∈closure C)
    (p : I) (hp : (p:ℝ)∈Ioo 0 1)
    (s : IIDSample P (pairLaw a b p : Measure A)) :
    PairMLELimit C a b p s :=
  ⟨pair_face_exact C a b hab hC p hp s, pair_count_clt a b hab p s⟩

theorem betaBinomial_heldSize_pair_limit (m : ℕ) (hm : 0 < m) (p : I)
    (hp : (p:ℝ)∈Ioo 0 1) (s : IIDSample P (pairLaw 0 m p : Measure ℕ)) :
    PairMLELimit {q : ProbabilityMeasure ℕ |
      ∃ a b, ∃ ha : 0 < a, ∃ hb : 0 < b, q = BetaBinomialAtoms.law m a b ha hb}
      0 m p s :=
  pair_mle_limit _ 0 m hm.ne (betaBinomial_endpoint_pair_closure m hm) p hp s

theorem betaBinomial_allFree_pair_limit (m : ℕ) (hm : 0 < m) (p : I)
    (hp : (p:ℝ)∈Ioo 0 1) (s : IIDSample P (pairLaw 0 m p : Measure ℕ)) :
    PairMLELimit {q : ProbabilityMeasure ℕ |
      ∃ N a b, ∃ ha : 0 < a, ∃ hb : 0 < b, q = BetaBinomialAtoms.law N a b ha hb}
      0 m p s := by
  apply pair_mle_limit _ 0 m hm.ne _ p hp s
  intro t ht
  refine closure_mono ?_ (betaBinomial_endpoint_pair_closure m hm t ht)
  rintro q ⟨a,b,ha,hb,hq⟩
  exact ⟨m,a,b,ha,hb,hq⟩

theorem discreteGamma_pair_limit (j : ℕ) (p : I) (hp : (p:ℝ)∈Ioo 0 1)
    (s : IIDSample P (pairLaw j (j+1) p : Measure ℕ)) :
    PairMLELimit {q : ProbabilityMeasure ℕ |
      ∃ a r, ∃ ha : 0 < a, ∃ hr : 0 < r,
        q = ⟨DiscreteGamma.law a r,DiscreteGamma.law_probability ha hr⟩}
      j (j+1) p s :=
  pair_mle_limit _ j (j+1) (by omega) (discreteGamma_adjacent_pair_closure j) p hp s

theorem discreteWeibull_pair_limit (j : ℕ) (p : I) (hp : (p:ℝ)∈Ioo 0 1)
    (s : IIDSample P (pairLaw j (j+1) p : Measure ℕ)) :
    PairMLELimit {q : ProbabilityMeasure ℕ |
      ∃ θ, ∃ hθ : θ ∈ UnivariateML.DiscreteWeibull.domain,
        q = DiscreteWeibullAtoms.law θ hθ}
      j (j+1) p s :=
  pair_mle_limit _ j (j+1) (by omega) (discreteWeibull_adjacent_pair_closure j) p hp s

theorem discreteNormal_pair_limit (j : ℤ) (p : I) (hp : (p:ℝ)∈Ioo 0 1)
    (s : IIDSample P (pairLaw j (j+1) p : Measure ℤ)) :
    PairMLELimit {q : ProbabilityMeasure ℤ |
      ∃ θ, ∃ hθ : θ ∈ UnivariateML.Discrete3DNorm.workingDomain,
        q = ⟨DiscreteNormal.law θ,DiscreteNormal.law_probability hθ⟩}
      j (j+1) p s :=
  pair_mle_limit _ j (j+1) (by omega) (discreteNormal_adjacent_pair_closure j) p hp s

theorem cmb_heldSize_adjacent_limit (N : ℕ) (l u : Fin (N+1)) (hlu : u.val=l.val+1)
    (p : I) (hp : (p:ℝ)∈Ioo 0 1) (s : IIDSample P (pairLaw l.val u.val p : Measure ℕ)) :
    PairMLELimit {q : ProbabilityMeasure ℕ |
      ∃ η ν, q = ⟨CMBAtoms.lawNat N η ν,inferInstance⟩} l.val u.val p s :=
  pair_mle_limit _ l.val u.val (by omega) (cmb_adjacent_pair_closure N l u hlu) p hp s

theorem cmb_heldSize_endpoint_limit (N : ℕ) (hN : 0<N)
    (p : I) (hp : (p:ℝ)∈Ioo 0 1) (s : IIDSample P (pairLaw 0 N p : Measure ℕ)) :
    PairMLELimit {q : ProbabilityMeasure ℕ |
      ∃ η ν, q = ⟨CMBAtoms.lawNat N η ν,inferInstance⟩} 0 N p s :=
  pair_mle_limit _ 0 N hN.ne (cmb_endpoint_pair_closure hN) p hp s

theorem cmb_allFree_adjacent_limit (N : ℕ) (l u : Fin (N+1)) (hlu : u.val=l.val+1)
    (p : I) (hp : (p:ℝ)∈Ioo 0 1) (s : IIDSample P (pairLaw l.val u.val p : Measure ℕ)) :
    PairMLELimit {q : ProbabilityMeasure ℕ |
      ∃ M η ν, q = ⟨CMBAtoms.lawNat M η ν,inferInstance⟩} l.val u.val p s := by
  apply pair_mle_limit _ l.val u.val (by omega) _ p hp s
  intro t ht
  refine closure_mono ?_ (cmb_adjacent_pair_closure N l u hlu t ht)
  rintro q ⟨η,ν,hq⟩
  exact ⟨N,η,ν,hq⟩

theorem cmb_allFree_endpoint_limit (N : ℕ) (hN : 0<N)
    (p : I) (hp : (p:ℝ)∈Ioo 0 1) (s : IIDSample P (pairLaw 0 N p : Measure ℕ)) :
    PairMLELimit {q : ProbabilityMeasure ℕ |
      ∃ M η ν, q = ⟨CMBAtoms.lawNat M η ν,inferInstance⟩} 0 N p s := by
  apply pair_mle_limit _ 0 N hN.ne _ p hp s
  intro t ht
  refine closure_mono ?_ (cmb_endpoint_pair_closure hN t ht)
  rintro q ⟨η,ν,hq⟩
  exact ⟨N,η,ν,hq⟩

noncomputable def cmpLaws : Set (ProbabilityMeasure ℕ) :=
  {q | ∃ η ν, ∃ h : (η,ν) ∈ UnivariateML.CMP.domain, q = CMPAtoms.law η ν h}

theorem cmp_pair_chart (c : ℕ) (p : I) (hp : (p:ℝ)∈Ioo 0 1) :
    ∃ ε>0, ∀ l∈Ioo 0 ε, ∃ q∈cmpLaws,
      (q : Measure ℕ).real {c}=(1-l)*(1-(p:ℝ)) ∧
      (q : Measure ℕ).real {c+1}=(1-l)*(p:ℝ) := by
  obtain ⟨ε,hε,h⟩ := CMPAtoms.adjacent_pair_chart c p hp
  refine ⟨ε,hε,?_⟩
  intro l hl
  obtain ⟨η,ν,hd,ha,hb,_⟩ := h l hl
  exact ⟨CMPAtoms.law η ν hd,⟨η,ν,hd,rfl⟩,ha,hb⟩

theorem cmp_pair_limit (c : ℕ) (p : I) (hp : (p:ℝ)∈Ioo 0 1)
    (s : IIDSample P (pairLaw c (c+1) p : Measure ℕ)) :
    PairMLELimit cmpLaws c (c+1) p s := by
  apply pair_mle_limit _ c (c+1) (by omega) _ p hp s
  intro t ht
  exact fixed_pair_mem_closure_of_chart cmpLaws c (c+1) (by omega) t (cmp_pair_chart c t ht)

theorem cmp_pair_poisson (c : ℕ) (p : I) (hp : (p:ℝ)∈Ioo 0 1) (h : ℝ≥0) (hh : 0<h) :
    ∃ μ : ℕ→ProbabilityMeasure ℕ, (∀ n, μ n∈cmpLaws) ∧
      (∀ {Ω : ℕ→Type*} [∀ n, MeasurableSpace (Ω n)]
        {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
        (s : ∀ n, IIDSample (P n) (μ n:Measure ℕ)),
        TendstoInDistribution (fun n ω ↦ ∑ i∈Finset.range n,
          escapeMark ({c,c+1}:Set ℕ) ((s n).obs i ω))
          atTop id P (poissonMeasure h)) :=
  fixed_pair_chart_experiment cmpLaws c (c+1) (by omega) p h hh (cmp_pair_chart c p hp)

end Asymptotics.Lattice
end
