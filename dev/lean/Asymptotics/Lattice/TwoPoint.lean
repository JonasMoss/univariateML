module

public import Asymptotics.Lattice.Leakage
import all Asymptotics.Lattice.Leakage
public import Asymptotics.Lattice.Cells
import all Asymptotics.Lattice.Atom
import all Asymptotics.Lattice.RareCount

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped unitInterval ENNReal NNReal Classical

namespace Asymptotics.Lattice

variable {A : Type*} [MeasurableSpace A] [MeasurableSingletonClass A] [Countable A]

/-- A Bernoulli law on two distinguishable observations. -/
noncomputable def pairLaw (a b : A) (p : I) : ProbabilityMeasure A :=
  ProbabilityMeasure.map (⟨binomial 1 p,inferInstance⟩ : ProbabilityMeasure ℕ)
    (fun k : ℕ ↦ if k = 0 then a else b)

omit [Countable A] in
theorem pairLaw_mass_a (a b : A) (hab : a ≠ b) (p : I) :
    (pairLaw a b p : Measure A).real {a} = 1-(p:ℝ) := by
  change ((binomial 1 p).map (fun k : ℕ ↦ if k=0 then a else b)).real {a} = _
  rw [map_measureReal_apply (by fun_prop) (measurableSet_singleton a)]
  rw [show (fun k : ℕ ↦ if k = 0 then a else b) ⁻¹' {a} = {0} by
    ext k
    by_cases hk : k=0 <;> simp [hk, hab.symm]]
  simp

omit [Countable A] in
theorem pairLaw_mass_b (a b : A) (hab : a ≠ b) (p : I) :
    (pairLaw a b p : Measure A).real {b} = (p:ℝ) := by
  change ((binomial 1 p).map (fun k : ℕ ↦ if k=0 then a else b)).real {b} = _
  rw [map_measureReal_apply (by fun_prop) (measurableSet_singleton b)]
  rw [show (fun k : ℕ ↦ if k = 0 then a else b) ⁻¹' {b} = ({0} : Set ℕ)ᶜ by
    ext k
    by_cases hk : k=0 <;> simp [hk, hab]]
  rw [probReal_compl_eq_one_sub (measurableSet_singleton 0), binomial_real_zero, pow_one]
  ring

omit [Countable A] in
/-- The true two-point experiment has an ordinary binomial count at every
sample size; neither count is rare at an interior mixture proportion. -/
theorem pairCount_law {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (a b : A) (hab : a ≠ b) (p : I)
    (s : IIDSample P (pairLaw a b p : Measure A)) (n : ℕ) :
    HasLaw (fun ω ↦ ∑ i ∈ Finset.range n, escapeMark {a} (s.obs i ω))
      (binomial n p) P := by
  have hp : leakage (pairLaw a b p : Measure A) {a} = p := by
    apply Subtype.ext
    change (pairLaw a b p : Measure A).real ({a}ᶜ) = (p:ℝ)
    rw [probReal_compl_eq_one_sub (measurableSet_singleton a),pairLaw_mass_a a b hab]
    ring
  simpa only [hp] using escapeCount_law s (measurableSet_singleton a) n

/-- Finite-sample saturation on two observed cells. The chart contains
all pair mixtures, so this is valid against arbitrary off-support competitors. -/
theorem pair_saturated_mle {n : ℕ} (hn : 0 < n) (a b : A) (hab : a ≠ b)
    (x : Fin n → A) (hx : ∀ i, x i = a ∨ x i = b) :
    ∃ p : I, (n:ℝ)*(p:ℝ) = (∑ i : Fin n, if x i = b then (1:ℕ) else 0 : ℕ) ∧
      ∀ q : ProbabilityMeasure A,
        massLikelihood x q ≤ massLikelihood x (pairLaw a b p) ∧
        (massLikelihood x q = massLikelihood x (pairLaw a b p) ↔ q = pairLaw a b p) := by
  classical
  let z : Fin n → ℕ := fun i ↦ if x i = b then 1 else 0
  have hz (i : Fin n) : z i ≤ 1 := by unfold z; split <;> omega
  let k : ℕ := ∑ i, z i
  have hk : k ≤ n := by
    unfold k
    simpa using Finset.sum_le_sum (fun i (_ : i ∈ Finset.univ) ↦ hz i)
  have hnR : 0 < (n:ℝ) := by exact_mod_cast hn
  let p : I := ⟨(k:ℝ)/n,by positivity,(div_le_one hnR).2 (by exact_mod_cast hk)⟩
  refine ⟨p,?_,?_⟩
  · change (n:ℝ)*((k:ℝ)/n) = k
    field_simp
  have hscaled : ((n*1:ℕ):ℝ)*(p:ℝ) = ∑ i : Fin n, z i := by
    simp only [mul_one]
    change (n:ℝ)*((k:ℝ)/n) = k
    field_simp
  have hmle := (sample_scaled_mle z (m := 1) (by simpa using hn) hz _ p.2).2 hscaled
  have he (r : I) : massLikelihood x (pairLaw a b r) =
      UnivariateML.Discrete.Binomial.sampleLikelihood z 1 r := by
    unfold massLikelihood UnivariateML.Discrete.Binomial.sampleLikelihood
    apply Finset.prod_congr rfl
    intro i _
    rcases hx i with hi | hi
    · rw [hi,pairLaw_mass_a a b hab]
      simp [z,hi,hab]
    · rw [hi,pairLaw_mass_b a b hab]
      simp [z,hi]
  have hbest : 0 < massLikelihood x (pairLaw a b p) := by
    rw [he]
    let r : I := ⟨1/2,by norm_num,by norm_num⟩
    have hr : 0 < UnivariateML.Discrete.Binomial.sampleLikelihood z 1 r := by
      unfold UnivariateML.Discrete.Binomial.sampleLikelihood
      apply Finset.prod_pos
      intro i _
      exact mul_pos (mul_pos (by exact_mod_cast Nat.choose_pos (hz i))
        (pow_pos (by norm_num [r]) _)) (pow_pos (by norm_num [r]) _)
    exact hr.trans_le (hmle r.2)
  intro q
  let u := (q : Measure A).real {a}
  let v := (q : Measure A).real {b}
  let t := u+v
  have hu : 0 ≤ u := measureReal_nonneg
  have hv : 0 ≤ v := measureReal_nonneg
  have ht : t ≤ 1 := by
    unfold t u v
    rw [← measureReal_union (by simpa using hab : Disjoint ({a}:Set A) {b})
      (measurableSet_singleton b)]
    exact measureReal_le_one
  by_cases h0 : t=0
  · have h0u : u=0 := by dsimp [t] at h0; linarith
    have h0v : v=0 := by dsimp [t] at h0; linarith
    have hlik : massLikelihood x q = 0 := by
      unfold massLikelihood
      apply Finset.prod_eq_zero (Finset.mem_univ (⟨0,hn⟩ : Fin n))
      rcases hx ⟨0,hn⟩ with h | h
      · rw [h]; exact h0u
      · rw [h]; exact h0v
    refine ⟨?_,?_⟩
    · rw [hlik]; exact hbest.le
    · constructor
      · intro hh
        rw [hlik] at hh
        exact (hbest.ne' hh.symm).elim
      · intro hh; rw [hh]
  have htpos : 0 < t := lt_of_le_of_ne (add_nonneg hu hv) (Ne.symm h0)
  let r : I := ⟨v/t,div_nonneg hv htpos.le,(div_le_one htpos).2 (by dsimp [t]; linarith)⟩
  have hr : t*(r:ℝ)=v := by change t*(v/t)=v; field_simp
  have hs : t*(1-(r:ℝ))=u := by dsimp [t] at hr ⊢; linarith
  have hfactor : massLikelihood x q = t^n * massLikelihood x (pairLaw a b r) := by
    unfold massLikelihood
    rw [show t^n = ∏ _ : Fin n, t by simp, ← Finset.prod_mul_distrib]
    apply Finset.prod_congr rfl
    intro i _
    rcases hx i with h | h
    · rw [h,pairLaw_mass_a a b hab]
      exact hs.symm
    · rw [h,pairLaw_mass_b a b hab]
      exact hr.symm
  have hqpos : 0 ≤ massLikelihood x (pairLaw a b r) :=
    Finset.prod_nonneg (fun i _ ↦ measureReal_nonneg)
  have hle : massLikelihood x (pairLaw a b r) ≤ massLikelihood x (pairLaw a b p) := by
    rw [he,he]
    exact hmle r.2
  refine ⟨?_,?_⟩
  · rw [hfactor]
    exact (mul_le_of_le_one_left hqpos (pow_le_one₀ htpos.le ht)).trans hle
  · constructor
    · intro hh
      have ht1 : t=1 := by
        by_contra hne
        have hpow : t^n < 1 := pow_lt_one₀ htpos.le (lt_of_le_of_ne ht hne) hn.ne'
        have hlt : massLikelihood x q < massLikelihood x (pairLaw a b p) := by
          rw [hfactor]
          exact (mul_le_mul_of_nonneg_left hle (pow_nonneg htpos.le _)).trans_lt
            (mul_lt_of_lt_one_left hbest hpow)
        exact hlt.ne hh
      have hEq : massLikelihood x (pairLaw a b r) = massLikelihood x (pairLaw a b p) := by
        rw [hfactor,ht1,one_pow,one_mul] at hh
        exact hh
      have hrmax : IsMaxOn (UnivariateML.Discrete.Binomial.sampleLikelihood z 1)
          (Icc 0 1) (r:ℝ) := by
        intro y hy
        have h := hmle hy
        rw [he,he] at hEq
        exact h.trans_eq hEq.symm
      have hscaled' := (sample_scaled_mle z (m := 1) (by simpa using hn) hz _ r.2).1 hrmax
      have hrp : r=p := by
        apply Subtype.ext
        have hn1 : ((n*1:ℕ):ℝ) ≠ 0 := by exact_mod_cast (show n*1 ≠ 0 by simpa using hn.ne')
        exact mul_left_cancel₀ hn1 (hscaled'.trans hscaled.symm)
      have hmass : ((pairLaw a b p : ProbabilityMeasure A) : Measure A).real
          (↑({a,b}:Finset A) : Set A) = 1 := by
        rw [show (↑({a,b}:Finset A) : Set A) = {a} ∪ {b} by ext j; simp [or_comm]]
        rw [measureReal_union (by simpa using hab : Disjoint ({a}:Set A) {b})
          (measurableSet_singleton b),pairLaw_mass_a a b hab,pairLaw_mass_b a b hab]
        ring
      symm
      apply finite_support_identifies_law (pairLaw a b p) q {a,b} hmass
      intro c hc
      rcases Finset.mem_insert.mp hc with hc | hc
      · subst c
        rw [pairLaw_mass_a a b hab]
        rw [ht1,one_mul,hrp] at hs
        exact hs
      · have h : c=b := Finset.mem_singleton.mp hc
        subst c
        rw [pairLaw_mass_b a b hab]
        rw [ht1,one_mul,hrp] at hr
        exact hr
    · rintro rfl
      rfl

/-- Decompose an event into its two observed cells and off-face mass. -/
theorem pair_event_split (μ : Measure A) [IsProbabilityMeasure μ]
    (a b : A) (hab : a ≠ b) (T : Set A) (hT : MeasurableSet T) :
    μ.real T = (if a ∈ T then μ.real {a} else 0) +
      (if b ∈ T then μ.real {b} else 0) + μ.real (T ∩ ({a} ∪ {b})ᶜ) := by
  let S : Set A := {a} ∪ {b}
  have hS : MeasurableSet S := (measurableSet_singleton a).union (measurableSet_singleton b)
  have he : T = (T ∩ S) ∪ (T ∩ Sᶜ) := by ext x; simp
  have hd : Disjoint (T ∩ S) (T ∩ Sᶜ) := by
    rw [Set.disjoint_left]
    intro x hx hy
    exact hy.2 hx.2
  have hsplit : μ.real T = μ.real (T ∩ S) + μ.real (T ∩ Sᶜ) := by
    exact (congrArg μ.real he).trans (measureReal_union hd (hT.inter hS.compl))
  rw [hsplit]
  congr 1
  by_cases ha : a∈T <;> by_cases hb : b∈T
  · rw [show T ∩ S = {a} ∪ {b} by
      ext j; simp only [S,mem_inter_iff,mem_union,mem_singleton_iff]; constructor
      · exact And.right
      · rintro (rfl | rfl) <;> simp [ha,hb]]
    rw [measureReal_union (by simpa using hab : Disjoint ({a}:Set A) {b})
      (measurableSet_singleton b)]
    simp [ha,hb]
  · rw [show T ∩ S = {a} by
      ext j
      simp only [S,mem_inter_iff,mem_union,mem_singleton_iff]
      constructor
      · rintro ⟨hj,(rfl | rfl)⟩
        · rfl
        · exact (hb hj).elim
      · rintro rfl; simp [ha]]
    simp [ha,hb]
  · rw [show T ∩ S = {b} by
      ext j
      simp only [S,mem_inter_iff,mem_union,mem_singleton_iff]
      constructor
      · rintro ⟨hj,(rfl | rfl)⟩
        · exact (ha hj).elim
        · rfl
      · rintro rfl; simp [hb]]
    simp [ha,hb]
  · rw [show T ∩ S = ∅ by
      ext j
      simp only [S,mem_inter_iff,mem_union,mem_singleton_iff,mem_empty_iff_false,
        iff_false]
      rintro ⟨hj,(rfl | rfl)⟩ <;> contradiction]
    simp [ha,hb]

/-- Pair-law convergence follows from the two singleton limits alone:
their limits exhaust unit mass, so no further tightness condition is needed. -/
theorem pair_mem_closure_of_mass_limits [MetricSpace A] [BorelSpace A]
    {ι : Type*} {l : Filter ι} [l.NeBot] [l.IsCountablyGenerated]
    (C : Set (ProbabilityMeasure A)) (a b : A) (hab : a ≠ b) (p : I)
    (μ : ι → ProbabilityMeasure A) (hC : ∀ᶠ t in l, μ t ∈ C)
    (ha : Tendsto (fun t ↦ (μ t : Measure A).real {a}) l (𝓝 (1-(p:ℝ))))
    (hb : Tendsto (fun t ↦ (μ t : Measure A).real {b}) l (𝓝 (p:ℝ))) :
    pairLaw a b p ∈ closure C := by
  let S : Set A := {a} ∪ {b}
  have hS : MeasurableSet S := (measurableSet_singleton a).union (measurableSet_singleton b)
  have hd : Disjoint ({a}:Set A) {b} := by simpa using hab
  have hμ : Tendsto (fun t ↦ (μ t : Measure A).real Sᶜ) l (𝓝 0) := by
    have h := tendsto_const_nhds (x := (1:ℝ)) |>.sub (ha.add hb)
    convert h using 1
    · funext t
      rw [probReal_compl_eq_one_sub hS]
      unfold S
      rw [measureReal_union hd (measurableSet_singleton b)]
    · simp
  have hpair : (pairLaw a b p : Measure A).real Sᶜ = 0 := by
    rw [probReal_compl_eq_one_sub hS]
    unfold S
    rw [measureReal_union hd (measurableSet_singleton b),
      pairLaw_mass_a a b hab,pairLaw_mass_b a b hab]
    ring
  have hlim : Tendsto μ l (𝓝 (pairLaw a b p)) := by
    apply tendsto_of_forall_isClosed_limsup_real_le'
    intro T hT
    have hoff : Tendsto (fun t ↦ (μ t : Measure A).real (T ∩ Sᶜ)) l (𝓝 0) :=
      squeeze_zero' (Eventually.of_forall fun _ ↦ measureReal_nonneg)
        (Eventually.of_forall fun _ ↦ measureReal_mono inter_subset_right) hμ
    have hoff' : (pairLaw a b p : Measure A).real (T ∩ Sᶜ) = 0 :=
      le_antisymm ((measureReal_mono inter_subset_right).trans_eq hpair) measureReal_nonneg
    have ha' : Tendsto (fun t ↦ if a∈T then (μ t : Measure A).real {a} else 0) l
        (𝓝 (if a∈T then 1-(p:ℝ) else 0)) := by
      by_cases h : a∈T
      · simpa only [if_pos h] using ha
      · simp only [if_neg h]; exact tendsto_const_nhds
    have hb' : Tendsto (fun t ↦ if b∈T then (μ t : Measure A).real {b} else 0) l
        (𝓝 (if b∈T then (p:ℝ) else 0)) := by
      by_cases h : b∈T
      · simpa only [if_pos h] using hb
      · simp only [if_neg h]; exact tendsto_const_nhds
    have h := (ha'.add hb').add hoff
    have he : Tendsto (fun t ↦ (μ t : Measure A).real T) l
        (𝓝 ((pairLaw a b p : Measure A).real T)) := by
      convert h using 1
      · funext t
        exact pair_event_split (μ t : Measure A) a b hab T hT.measurableSet
      · rw [pair_event_split _ a b hab T hT.measurableSet,
          pairLaw_mass_a a b hab,pairLaw_mass_b a b hab]
        exact congrArg (fun x ↦ 𝓝 ((if a∈T then 1-(p:ℝ) else 0)+
          (if b∈T then (p:ℝ) else 0)+x)) hoff'
    exact he.limsup_eq.le
  exact mem_closure_of_tendsto hlim hC

end Asymptotics.Lattice
end
