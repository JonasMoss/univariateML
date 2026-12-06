module
public import Asymptotics.Families.HalfSelectionFarMark
import Mathlib.Topology.Instances.Real.Lemmas

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.HalfSelectionInfiniteGraph
open HalfSelectionGraph HalfSelectionFarMark

noncomputable def prefValue (c : ℝ) (u : ℕ→ℝ) (k : ℕ) (p : ℝ×ℝ) :=
  criterion c (fun i : Fin k ↦ u i) p

noncomputable def objective (c : ℝ) (u : ℕ→ℝ) (p : ℝ×ℝ) :=
  ⨅ k : ℕ, prefValue c u k p

theorem objective_nonneg (c : ℝ) (u : ℕ→ℝ) (p : ℝ×ℝ) :
    0≤objective c u p := le_ciInf fun _ ↦ criterion_nonneg _ _ _

theorem objective_le_prefix (c : ℝ) (u : ℕ→ℝ) (p : ℝ×ℝ) (k : ℕ) :
    objective c u p≤prefValue c u k p :=
  ciInf_le ⟨0,by rintro _ ⟨j,rfl⟩; exact criterion_nonneg _ _ _⟩ k

/-- A positive hard feasible face supplies a uniform lower bound for the
infinite criterion; no positivity assumption on an infinite soft product
is needed. -/
theorem hard_value {c d : ℝ} {u : ℕ→ℝ} (h : ∀ j,d≤u j) :
    objective c u (d,0)=exp (c*d) := by
  unfold objective prefValue criterion
  simp [factor,h]

theorem hard_crossed {c d : ℝ} {u : ℕ→ℝ} (j : ℕ) (h : u j<d) :
    objective c u (d,0)=0 := by
  apply le_antisymm _ (objective_nonneg _ _ _)
  apply (objective_le_prefix c u (d,0) (j+1)).trans
  unfold prefValue criterion
  rw [Finset.prod_eq_zero (Finset.mem_univ (⟨j,Nat.lt_succ_self j⟩ : Fin (j+1)))
    (show factor d 0 (u j)=0 by simp [factor,not_le.mpr h]),mul_zero]

/-- Infinite-objective upper graph bound: finite prefixes are exact upper
bounds, and their infimum is the full objective. -/
theorem graph_upper_infinite {ι : Type*} {l : Filter ι}
    {c : ι→ℝ} {u : ι→ℕ→ℝ} {p : ι→ℝ×ℝ}
    {C : ℝ} {U : ℕ→ℝ} {P : ℝ×ℝ}
    (hc : Tendsto c l (𝓝 C)) (hu : ∀ i,Tendsto (fun n ↦ u n i) l (𝓝 (U i)))
    (hp : Tendsto p l (𝓝 P)) (hn : ∀ᶠ n in l,0≤(p n).2) :
    ∀ ε>0,∀ᶠ n in l,objective (c n) (u n) (p n)<objective C U P+ε := by
  intro ε hε
  have hex : ∃ k,prefValue C U k P<objective C U P+ε/2 := by
    by_contra! h
    have hh : objective C U P+ε/2≤objective C U P := le_ciInf h
    linarith
  obtain ⟨k,hk⟩ := hex
  filter_upwards [graph_upper hc (fun i : Fin k ↦ hu i) hp hn (ε/2) (half_pos hε)] with n h
  change criterion C (fun i : Fin k ↦ U i) P < _ at hk
  exact (objective_le_prefix _ _ _ k).trans_lt (by unfold prefValue; linarith)

/-- Infinite mark score uniqueness, including the hard endpoint. The
probabilistic premise is only the far-mark derivative identity, not
uniqueness or a prescribed optimizer. -/
theorem unique_of_far_scores {c R : ℝ} (hc : 0<c) (hR : 0≤R)
    {u : ℕ→ℝ} (hu : Tendsto u atTop atTop) (hu0 : ∀ i,0≤u i)
    {p q : ℝ×ℝ} (hp : p∈box R) (hq : q∈box R)
    (hpmax : IsMaxOn (objective c u) (box R) p)
    (hqmax : IsMaxOn (objective c u) (box R) q)
    (hscore : ∀ᶠ j in atTop,markScore p.1 p.2 (u j)=markScore q.1 q.2 (u j)) :
    p=q := by
  have h0 : ((0,0):ℝ×ℝ)∈box R := ⟨⟨le_rfl,hR⟩,⟨le_rfl,hR⟩⟩
  have hbase : objective c u (0,0)=1 := by
    have h := hard_value (c:=c) (d:=0) hu0
    simpa using h
  have hpp : 0<objective c u p := by
    have h := hpmax h0
    change objective c u (0,0)≤_ at h
    rw [hbase] at h
    linarith
  have hqq : 0<objective c u q := by
    have h := hqmax h0
    change objective c u (0,0)≤_ at h
    rw [hbase] at h
    linarith
  have hval : objective c u p=objective c u q := le_antisymm (hqmax hp) (hpmax hq)
  by_cases hp0 : p.2=0
  · have hq0 : q.2=0 := by
      by_contra hq0
      obtain ⟨j,hj⟩ := hscore.exists
      have h := score_pos (d:=q.1) (x:=u j) (lt_of_le_of_ne hq.2.1 (Ne.symm hq0))
      simp [markScore,hp0,hq0] at hj
      unfold markScore at h
      rw [if_neg hq0] at h
      linarith
    have hpu : ∀ j,p.1≤u j := by
      intro j
      by_contra! hj
      have h := hard_crossed (c:=c) j hj
      have he : p=(p.1,0) := Prod.ext rfl hp0
      rw [he,h] at hpp
      exact (lt_irrefl 0) hpp
    have hqu : ∀ j,q.1≤u j := by
      intro j
      by_contra! hj
      have h := hard_crossed (c:=c) j hj
      have he : q=(q.1,0) := Prod.ext rfl hq0
      rw [he,h] at hqq
      exact (lt_irrefl 0) hqq
    have h1 : exp (c*p.1)=exp (c*q.1) := by
      have he : p=(p.1,0) := Prod.ext rfl hp0
      have hf : q=(q.1,0) := Prod.ext rfl hq0
      rwa [he,hf,hard_value hpu,hard_value hqu] at hval
    exact Prod.ext (mul_left_cancel₀ hc.ne' (exp_injective h1)) (hp0.trans hq0.symm)
  · have hpa : 0<p.2 := lt_of_le_of_ne hp.2.1 (Ne.symm hp0)
    have hqa : 0<q.2 := by
      by_contra! hh
      have hz := le_antisymm hh hq.2.1
      obtain ⟨j,hj⟩ := hscore.exists
      have hs := score_pos (d:=p.1) (x:=u j) hpa
      rw [hj,markScore,if_pos hz] at hs
      exact (lt_irrefl 0) hs
    obtain ⟨h1,h2⟩ := score_identifies hpa hqa u hu hscore
    exact Prod.ext h1 h2


open HalfSelectionGraph

theorem prefValue_measurable (c : ℝ) (k : ℕ) :
    Measurable (fun z : (ℕ→ℝ)×(ℝ×ℝ) ↦ prefValue c z.1 k z.2) := by
  unfold prefValue criterion
  apply Measurable.mul (by fun_prop)
  apply Finset.measurable_prod
  intro i _
  unfold factor
  exact Measurable.ite ((measurableSet_singleton (0:ℝ)).preimage (by fun_prop))
    (Measurable.ite (measurableSet_le (by fun_prop) (by fun_prop)) measurable_const measurable_const)
    (UnivariateML.SkewLSGaussian.cdf_continuous.measurable.comp (by fun_prop))

theorem objective_measurable (c : ℝ) :
    Measurable (fun z : (ℕ→ℝ)×(ℝ×ℝ) ↦ objective c z.1 z.2) := by
  unfold objective
  exact Measurable.iInf fun k ↦ prefValue_measurable c k

/-- Lower recovery for the infinite objective from uniform prefix-tail
control, where the errors may depend on the prefix but not on the trial
within the box. -/
theorem graph_recovery_infinite {ι : Type*} {l : Filter ι}
    {c : ι→ℝ} {u : ι→ℕ→ℝ} {C R : ℝ} {U : ℕ→ℝ} {P : ℝ×ℝ}
    (hc : Tendsto c l (𝓝 C)) (hu : ∀ i,Tendsto (fun n ↦ u n i) l (𝓝 (U i)))
    (hU : ∀ i,0<U i) (hP : P∈box R)
    (htail : ∀ ε>0,∃ k : ℕ,∀ᶠ n in l,∀ q∈box R,
      prefValue (c n) (u n) k q≤objective (c n) (u n) q+ε) :
    ∀ ε>0,∃ q∈box R,∀ᶠ n in l,objective C U P-ε<objective (c n) (u n) q := by
  intro ε hε
  obtain ⟨k,hk⟩ := htail (ε/2) (half_pos hε)
  obtain ⟨q,hq,hrec⟩ := graph_recovery hc (fun i : Fin k ↦ hu i) (fun i ↦ hU i) hP (ε/2) (half_pos hε)
  refine ⟨q,hq,?_⟩
  filter_upwards [hk,hrec] with n hn hr
  have H := hn q hq
  have H' := objective_le_prefix C U P k
  unfold prefValue at H H'
  linarith

/-- Deterministic infinite marked graph argmax: actual optimizing points
cannot accumulate at a non-maximizer of the full infinite criterion.
Only a tail approximation hypothesis remains; uniqueness is separate. -/
theorem graph_argmax_infinite {ι : Type*} {l : Filter ι} [NeBot l]
    {c : ι→ℝ} {u : ι→ℕ→ℝ} {p : ι→ℝ×ℝ} {err : ι→ℝ}
    {C R : ℝ} {U : ℕ→ℝ} {P : ℝ×ℝ}
    (hc : Tendsto c l (𝓝 C)) (hu : ∀ i,Tendsto (fun n ↦ u n i) l (𝓝 (U i)))
    (hp : Tendsto p l (𝓝 P)) (he : Tendsto err l (𝓝 0))
    (hU : ∀ i,0<U i) (hP : P∈box R)
    (htail : ∀ ε>0,∃ k : ℕ,∀ᶠ n in l,∀ q∈box R,
      prefValue (c n) (u n) k q≤objective (c n) (u n) q+ε)
    (hfit : ∀ᶠ n in l,p n∈box R ∧ ∀ q∈box R,
      objective (c n) (u n) q≤objective (c n) (u n) (p n)+err n) :
    IsMaxOn (objective C U) (box R) P := by
  intro q hq
  by_contra! hbad
  change ¬objective C U q≤objective C U P at hbad
  let ε := (objective C U q-objective C U P)/4
  have hε : 0<ε := by dsimp [ε]; linarith [lt_of_not_ge hbad]
  obtain ⟨z,hz,hrec⟩ := graph_recovery_infinite hc hu hU hq htail ε hε
  have hup := graph_upper_infinite hc hu hp (hfit.mono fun n h ↦ h.1.2.1) ε hε
  have herr := he.eventually (Iio_mem_nhds hε)
  obtain ⟨n,hn,hn',hn'',hn'''⟩ := (hfit.and (hrec.and (hup.and herr))).exists
  have H := hn.2 z hz
  dsimp [ε] at hn' hn'' hn'''
  linarith

#print axioms graph_argmax_infinite
#print axioms objective_measurable

#print axioms graph_upper_infinite
#print axioms unique_of_far_scores
end Asymptotics.HalfSelectionInfiniteGraph
end
