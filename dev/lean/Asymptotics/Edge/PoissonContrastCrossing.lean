module
public import Asymptotics.Edge.PoissonContrast
public import Asymptotics.Edge.FractionalPair
public import Asymptotics.Edge.General
import all Asymptotics.Edge.General
set_option linter.style.header false
/-! # Comparing two fractional endpoint scores

A countable separating family transfers joint threshold limits to
comparisons. The location section uses the same rule with infeasible
scores interpreted as positive infinity.

## Deviations

The sample scores are centered inverse-distance scores. Comparing
an actual location likelihood derivative with these scores is a
separate step.
-/

public section
open Set Filter Topology MeasureTheory Asymptotics.Endpoint
namespace Asymptotics.Edge.PoissonPair

variable {Ω Λ : Type*} [MeasurableSpace Ω] [MeasurableSpace Λ]
  {P : Measure Ω} {Q : Measure Λ} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]

private theorem joint_inter {X : Type*} (U V : ℚ → Set X) (hu : Antitone U) (hv : Antitone V)
    (i : ℚ) (s : Finset ℚ) (f g : ℚ → ℚ) :
    (⋃ j ∈ s, U (f j) \ V (g j)) ∩ (U (f i) \ V (g i)) =
    ⋃ j ∈ s, U (max (f j) (f i)) \ V (min (g j) (g i)) := by
  simp only [iUnion_inter]
  apply iUnion_congr; intro j; apply iUnion_congr; intro _
  have hu' : U (max (f j) (f i)) = U (f j) ∩ U (f i) := by
    rcases le_total (f j) (f i) with h|h
    · rw [max_eq_right h,inter_eq_right.mpr (hu h)]
    · rw [max_eq_left h,inter_eq_left.mpr (hu h)]
  have hv' : V (min (g j) (g i)) = V (g j) ∪ V (g i) := by
    rcases le_total (g j) (g i) with h|h
    · rw [min_eq_left h,union_eq_left.mpr (hv h)]
    · rw [min_eq_right h,union_eq_right.mpr (hv h)]
  rw [hu',hv']
  ext z; simp; tauto

private theorem union_recur (s : Finset ℚ) (i : ℚ) (f g : ℚ → ℚ)
    {X : Type*} [MeasurableSpace X] {μ : Measure X} [IsProbabilityMeasure μ]
    (U V : ℚ → Set X) (hu : Antitone U) (hv : Antitone V)
    (h : NullMeasurableSet (U (f i) \ V (g i)) μ) :
    μ.real (⋃ j ∈ insert i s, U (f j) \ V (g j)) =
      μ.real (⋃ j ∈ s, U (f j) \ V (g j)) + μ.real (U (f i) \ V (g i)) -
        μ.real (⋃ j ∈ s, U (max (f j) (f i)) \ V (min (g j) (g i))) := by
  rw [Finset.set_biUnion_insert, union_comm, ←joint_inter U V hu hv i s f g, eq_sub_iff_add_eq]
  exact measureReal_union_add_inter₀ h (measure_ne_top _ _) (measure_ne_top _ _)

private theorem finite_union {A B : ℕ → ℚ → Set Ω} {C D : ℚ → Set Λ}
    (ha : ∀ n, Antitone (A n)) (hb : ∀ n, Antitone (B n))
    (hc : Antitone C) (hd : Antitone D)
    (hm : ∀ n q r, NullMeasurableSet (A n q \ B n r) P)
    (hl : ∀ q r, NullMeasurableSet (C q \ D r) Q)
    (ht : ∀ q r, Tendsto (fun n ↦ P.real (A n q \ B n r)) atTop (𝓝 (Q.real (C q \ D r))))
    (s : Finset ℚ) (f g : ℚ → ℚ) :
    Tendsto (fun n ↦ P.real (⋃ i ∈ s, A n (f i) \ B n (g i))) atTop
      (𝓝 (Q.real (⋃ i ∈ s, C (f i) \ D (g i)))) := by
  induction s using Finset.induction_on generalizing f g with
  | empty => simp
  | @insert i s _ ih =>
    simp_rw [fun n ↦ union_recur s i f g _ _ (ha n) (hb n) (hm n _ _),
      union_recur s i f g _ _ hc hd (hl _ _)]
    exact ((ih f g).add (ht _ _)).sub (ih _ _)

@[expose] def exceeds {X : Type*} (U V : ℚ → Set X) : Set X := ⋃ q, U q \ V q

private theorem below {A B : ℕ → ℚ → Set Ω} {C D : ℚ → Set Λ}
    (ha : ∀ n, Antitone (A n)) (hb : ∀ n, Antitone (B n))
    (hc : Antitone C) (hd : Antitone D)
    (hm : ∀ n q r, NullMeasurableSet (A n q \ B n r) P)
    (hl : ∀ q r, NullMeasurableSet (C q \ D r) Q)
    (ht : ∀ q r, Tendsto (fun n ↦ P.real (A n q \ B n r)) atTop (𝓝 (Q.real (C q \ D r))))
    (z : ℝ) (hz : z < Q.real (exceeds C D)) :
    ∀ᶠ n in atTop, z < P.real (exceeds (A n) (B n)) := by
  let S (s : Finset ℚ) := ⋃ q ∈ s, C q \ D q
  have he : exceeds C D = ⋃ s, S s := by
    ext x
    simp only [exceeds,S,mem_iUnion]
    exact ⟨fun ⟨q,h⟩ ↦ ⟨{q},q,by simp,h⟩, fun ⟨_,q,_,h⟩ ↦ ⟨q,h⟩⟩
  have hs : Monotone S := fun _ _ h ↦ iUnion₂_mono' fun q hq ↦ ⟨q,h hq,Subset.rfl⟩
  rw [he] at hz
  have hlim := (ENNReal.tendsto_toReal (measure_ne_top Q _)).comp
    (tendsto_measure_iUnion_atTop hs)
  obtain ⟨s,h⟩ := (hlim.eventually (lt_mem_nhds hz)).exists
  filter_upwards [(finite_union ha hb hc hd hm hl ht s id id).eventually (lt_mem_nhds h)] with n hn
  exact hn.trans_le (measureReal_mono
    (iUnion₂_subset fun q _ ↦ subset_iUnion (fun q ↦ A n q \ B n q) q))

private theorem diff_real (s : Set Ω) {t : Set Ω} (ht : NullMeasurableSet t P) :
    P.real (s \ t) = P.real s - P.real (s ∩ t) := by
  have h := measureReal_union_add_inter₀ (s := s \ t) ht
  have h' : (s \ t) ∪ t = s ∪ t := by ext; simp
  have h'' : (s \ t) ∩ t = ∅ := by ext; simp
  rw [h', h'', measureReal_empty] at h
  linarith [measureReal_union_add_inter₀ (s := s) ht]

omit [MeasurableSpace Ω] in
private theorem disjoint_exceeds {A B : ℚ → Set Ω} (ha : Antitone A) (hb : Antitone B) :
    Disjoint (exceeds A B) (exceeds B A) := by
  apply Set.disjoint_left.mpr
  intro ω h k
  obtain ⟨q,hq,hq'⟩ := mem_iUnion.mp h
  obtain ⟨r,hr,hr'⟩ := mem_iUnion.mp k
  rcases le_total q r with h|h
  · exact hq' (hb h hr)
  · exact hr' (ha h hq)

theorem comparison_limit {A B : ℕ → ℚ → Set Ω} {C D : ℚ → Set Λ}
    (ha : ∀ n, Antitone (A n)) (hb : ∀ n, Antitone (B n))
    (hc : Antitone C) (hd : Antitone D)
    (hma : ∀ n q, NullMeasurableSet (A n q) P) (hmb : ∀ n q, NullMeasurableSet (B n q) P)
    (hmc : ∀ q, MeasurableSet (C q)) (hmd : ∀ q, MeasurableSet (D q))
    (h₁ : ∀ q, Tendsto (fun n ↦ P.real (A n q)) atTop (𝓝 (Q.real (C q))))
    (h₂ : ∀ q, Tendsto (fun n ↦ P.real (B n q)) atTop (𝓝 (Q.real (D q))))
    (h₃ : ∀ q r, Tendsto (fun n ↦ P.real (A n q ∩ B n r)) atTop (𝓝 (Q.real (C q ∩ D r))))
    (hne : ∀ᵐ z ∂Q, z ∈ exceeds C D ∨ z ∈ exceeds D C) :
    Tendsto (fun n ↦ P.real (exceeds (A n) (B n))) atTop (𝓝 (Q.real (exceeds C D))) := by
  have hrd (q r : ℚ) : Tendsto (fun n ↦ P.real (A n q \ B n r)) atTop
      (𝓝 (Q.real (C q \ D r))) := by
    simp_rw [fun n ↦ diff_real (A n q) (hmb n r),diff_real (C q) (hmd r).nullMeasurableSet]
    exact (h₁ q).sub (h₃ q r)
  have hdr (q r : ℚ) : Tendsto (fun n ↦ P.real (B n q \ A n r)) atTop
      (𝓝 (Q.real (D q \ C r))) := by
    simp_rw [fun n ↦ diff_real (B n q) (hma n r),diff_real (D q) (hmc r).nullMeasurableSet,
      fun n ↦ inter_comm (B n q) (A n r),inter_comm (D q) (C r)]
    exact (h₂ q).sub (h₃ r q)
  apply tendsto_order.mpr
  refine ⟨below ha hb hc hd (fun n q r ↦ (hma n q).diff (hmb n r))
    (fun q r ↦ ((hmc q).diff (hmd r)).nullMeasurableSet) hrd,?_⟩
  intro z hz
  have he : Q.real (exceeds C D ∪ exceeds D C) = 1 := by
    have hs : (exceeds C D ∪ exceeds D C) =ᵐ[Q] univ := by
      filter_upwards [hne] with ω h
      exact ⟨fun _ ↦ trivial, fun _ ↦ h⟩
    rw [measureReal_congr hs]; simp
  have hh := measureReal_union_add_inter₀ (μ:=Q) (s := exceeds C D)
    (show NullMeasurableSet (exceeds D C) Q from
      NullMeasurableSet.iUnion fun q ↦ ((hmd q).diff (hmc q)).nullMeasurableSet)
  rw [he, (disjoint_exceeds hc hd).inter_eq,measureReal_empty] at hh
  filter_upwards [below hb ha hd hc (fun n q r ↦ (hmb n q).diff (hma n r))
    (fun q r ↦ ((hmd q).diff (hmc r)).nullMeasurableSet) hdr (1-z) (by linarith)] with n hn
  have hu := measureReal_union_add_inter₀ (μ:=P) (s := exceeds (A n) (B n))
    (show NullMeasurableSet (exceeds (B n) (A n)) P from
      NullMeasurableSet.iUnion fun q ↦ (hmb n q).diff (hma n q))
  rw [(disjoint_exceeds (ha n) (hb n)).inter_eq,measureReal_empty] at hu
  have hl : P.real (exceeds (A n) (B n) ∪ exceeds (B n) (A n)) ≤ 1 := measureReal_le_one
  linarith

omit [MeasurableSpace Ω] in
private theorem compare_iff {s t : ℝ} {a b : Prop} {x : Ω} {A B : ℚ → Set Ω}
    (ha : ∀ q : ℚ, x ∈ A q ↔ ¬ a ∨ (q:ℝ) < s)
    (hb : ∀ q : ℚ, x ∈ B q ↔ ¬ b ∨ (q:ℝ) < t) :
    x ∈ exceeds A B ↔ b ∧ (¬ a ∨ t < s) := by
  rw [exceeds,mem_iUnion]
  simp only [Set.mem_sdiff,ha,hb,not_or,not_not,not_lt]
  constructor
  · rintro ⟨q,h,b',ht⟩
    exact ⟨b',h.imp_right (fun hs ↦ ht.trans_lt hs)⟩
  · rintro ⟨b',h|h⟩
    · obtain ⟨q,hq⟩ := exists_rat_gt t
      exact ⟨q,Or.inl h,b',hq.le⟩
    · obtain ⟨q,hq,hq'⟩ := exists_rat_btwn h
      exact ⟨q,Or.inr hq',b',hq.le⟩

variable {α β : ℝ}

private def L (α t : ℝ) (q : ℚ) : Set (PoissonSpace × PoissonSpace) :=
  Prod.fst ⁻¹' poissonThresholdCrossing α (-t) q

private def R (β t δ : ℝ) (q : ℚ) : Set (PoissonSpace × PoissonSpace) :=
  Prod.snd ⁻¹' poissonThresholdCrossing β t (q + δ)

private theorem cmp_tail {x y : PoissonSpace} (hx : PoissonContrast α x)
    (hy : PoissonContrast β y) (t : ℝ) :
    (x,y) ∈ exceeds (R β t 0) (L α t) ↔ t < root α β (-1) (x,y) := by
  rw [root_tail hx hy (by norm_num)]
  rw [show R β t 0 = (fun q : ℚ ↦ Prod.snd ⁻¹' poissonThresholdCrossing β t q
      : ℚ → Set (PoissonSpace × PoissonSpace)) by ext; simp [R]]
  rw [compare_iff (a:=poissonFeasible β y t) (b:=poissonFeasible α x (-t))
    (s:=poissonScoreLimit β y t) (t:=poissonScoreLimit α x (-t))
    (fun _ ↦ Iff.rfl) (fun _ ↦ Iff.rfl)]
  have hor : poissonFeasible β y t ∨ poissonFeasible α x (-t) := by
    rcases le_total 0 t with h|h
    · exact Or.inl (hy.up hy.zero h)
    · exact Or.inr (hx.up hx.zero (by linarith))
  simp only [pos,domain,score,mem_ofPred_eq,neg_one_mul,show ¬ (0:ℝ) < -1 by norm_num,
    show ∀ s t : ℝ, 0 < -s+t ↔ s < t from fun s t ↦ by constructor <;> intro <;> linarith]
  tauto

private theorem cmp_ne (hβ : 1 < β) (hβ' : β < 2) (t δ : ℝ) :
    ∀ᵐ z ∂(poissonLaw α).prod (poissonLaw β), poissonFeasible β z.2 t →
      poissonScoreLimit β z.2 t - δ ≠ poissonScoreLimit α z.1 (-t) := by
  have := poissonLaw_probability β
  apply (Measure.ae_prod_iff_ae_ae ?_).mpr
  · refine ae_of_all _ fun x ↦ ?_
    have hn : ∀ᵐ y ∂poissonLaw β, ¬ (poissonFeasible β y t ∧
        poissonScoreLimit β y t = poissonScoreLimit α x (-t) + δ) :=
      ae_iff.mpr (by simpa using
        poisson_score_level_no_atom hβ hβ' t (poissonScoreLimit α x (-t)+δ))
    filter_upwards [hn] with y hy hfy he
    exact hy ⟨hfy,sub_eq_iff_eq_add.mp he⟩
  · simp only [imp_iff_not_or]
    exact ((measurableSet_poissonFeasible β t).preimage measurable_snd).compl.union
      (measurableSet_eq_fun (((measurable_poissonScoreLimit β t).comp measurable_snd).sub_const δ)
      ((measurable_poissonScoreLimit α (-t)).comp measurable_fst)).compl

private theorem cmp_R (x y : PoissonSpace) (α β t δ : ℝ) :
    (x,y) ∈ exceeds (R β t δ) (L α t) ↔ poissonFeasible α x (-t) ∧
      (¬poissonFeasible β y t ∨ poissonScoreLimit α x (-t) < poissonScoreLimit β y t - δ) :=
  compare_iff (fun _ ↦ or_congr Iff.rfl (lt_sub_iff_add_lt).symm) (fun _ ↦ Iff.rfl)

private theorem cmp_ae (hα : 1 < α) (hα' : α < 2) (hβ : 1 < β) (hβ' : β < 2) (t δ : ℝ) :
    ∀ᵐ z ∂(poissonLaw α).prod (poissonLaw β),
      z ∈ exceeds (R β t δ) (L α t) ∨ z ∈ exceeds (L α t) (R β t δ) := by
  have := poissonLaw_probability α
  have := poissonLaw_probability β
  filter_upwards [Measure.quasiMeasurePreserving_fst.ae (poissonContrast_ae hα hα'),
    Measure.quasiMeasurePreserving_snd.ae (poissonContrast_ae hβ hβ'),
    cmp_ne (α:=α) hβ hβ' t δ] with z hx hy hne
  rcases z with ⟨x,y⟩
  rw [cmp_R,compare_iff (a:=poissonFeasible α x (-t)) (b:=poissonFeasible β y t)
    (s:=poissonScoreLimit α x (-t)) (t:=poissonScoreLimit β y t - δ) (fun _ ↦ Iff.rfl)
    (fun _ ↦ or_congr Iff.rfl (lt_sub_iff_add_lt).symm)]
  have hor : poissonFeasible β y t ∨ poissonFeasible α x (-t) := by
    rcases le_total 0 t with h|h
    · exact Or.inl (hy.up hy.zero h)
    · exact Or.inr (hx.up hx.zero (by linarith))
  by_cases hf : poissonFeasible β y t
  · rcases (hne hf).lt_or_gt with h|h
    · exact Or.inr ⟨hf,Or.inr h⟩
    · by_cases he : poissonFeasible α x (-t)
      · exact Or.inl ⟨he,Or.inr h⟩
      · exact Or.inr ⟨hf,Or.inl he⟩
  · exact Or.inl ⟨hor.resolve_left hf,Or.inl hf⟩

def level (α β t δ : ℝ) := exceeds (R β t δ) (L α t)

private theorem level_measurable (α β t δ : ℝ) : MeasurableSet (level α β t δ) :=
  MeasurableSet.iUnion fun q ↦
    ((measurableSet_poissonThresholdCrossing β t (q+δ)).preimage measurable_snd).diff
    ((measurableSet_poissonThresholdCrossing α (-t) q).preimage measurable_fst)

theorem level_continuous (α : ℝ) (hβ : 1 < β) (hβ' : β < 2)
    (t : ℝ) {δ : ℕ → ℝ} (hδ : Tendsto δ atTop (𝓝 0)) :
    Tendsto (fun n ↦ ((poissonLaw α).prod (poissonLaw β)).real (level α β t (δ n))) atTop
      (𝓝 (((poissonLaw α).prod (poissonLaw β)).real (level α β t 0))) := by
  have := poissonLaw_probability α
  have := poissonLaw_probability β
  have h := tendsto_measure_of_ae_tendsto_indicator_of_isFiniteMeasure atTop
    (μ := (poissonLaw α).prod (poissonLaw β))
    (level_measurable α β t 0) (fun n ↦ level_measurable α β t (δ n)) (by
      filter_upwards [cmp_ne (α:=α) hβ hβ' t 0] with z hz
      rcases z with ⟨x,y⟩
      simp only [level,cmp_R]
      by_cases hf : poissonFeasible β y t
      · have ht := hδ.const_sub (poissonScoreLimit β y t)
        rcases (hz hf).lt_or_gt with h|h
        · filter_upwards [ht.eventually (Iio_mem_nhds h)] with n hn
          simp only [not_lt_of_ge h.le,not_lt_of_ge hn.le]
        · filter_upwards [ht.eventually (Ioi_mem_nhds h)] with n hn
          simp only [h,hn]
      · exact Eventually.of_forall fun _ ↦ by simp [hf])
  exact (ENNReal.tendsto_toReal (measure_ne_top _ _)).comp h

theorem level_zero (hα : 1 < α) (hα' : α < 2) (hβ : 1 < β) (hβ' : β < 2) (t : ℝ) :
    level α β t 0 =ᵐ[(poissonLaw α).prod (poissonLaw β)] {z | t < root α β (-1) z} := by
  have := poissonLaw_probability α
  have := poissonLaw_probability β
  filter_upwards [Measure.quasiMeasurePreserving_fst.ae (poissonContrast_ae hα hα'),
    Measure.quasiMeasurePreserving_snd.ae (poissonContrast_ae hβ hβ')] with z hx hy
  exact cmp_tail hx hy t

variable {μ ρ : Measure ℝ} [IsProbabilityMeasure μ] [IsProbabilityMeasure ρ]
  {c k : ℝ}

omit [IsProbabilityMeasure μ] [IsProbabilityMeasure P] in
private theorem nm (s : IIDSample P μ) (c α v a : ℝ) (n : ℕ) :
    NullMeasurableSet (Pair.crossing c α s v a n) P := by
  let r := scale c α n
  have hm : AEMeasurable (fun ω i ↦ s.obs i ω) P :=
    AEMeasurable.of_eval fun i ↦ (s.law i).aemeasurable
  have hf : MeasurableSet {f : ℕ → ℝ | feasible r n f v} := by
    simp only [feasible,ofPred_forall]
    exact MeasurableSet.iInter fun i ↦ MeasurableSet.iInter fun _ ↦
      measurableSet_lt measurable_const (by fun_prop)
  have hs : Measurable (fun f : ℕ → ℝ ↦ Edge.score μ α r n f v) := by
    unfold Edge.score
    fun_prop
  exact hm.nullMeasurable (hf.compl.union (measurableSet_lt measurable_const hs))

variable {X : Type*} [MeasurableSpace X] {ν : Measure X} [IsProbabilityMeasure ν]

/-- Location comparison at opposite normalized displacements, with the
right score minus the left score and both support conditions respected. -/
theorem fractional_location_level (s : IIDSample P ν)
    (S : IIDSample P μ) (T : IIDSample P ρ) {d e : X → ℝ}
    (hd : Measurable d) (he : Measurable e)
    (hS : ∀ i ω, S.obs i ω = d (s.obs i ω)) (hT : ∀ i ω, T.obs i ω = e (s.obs i ω))
    {w : ℝ} (hw : 0 < w) (hsep : ∀ x, w ≤ d x + e x)
    (hl : EdgeLaw μ c α) {p : ℝ → ℝ} (hp : EdgeDensity μ c α p) (hα : 1 < α) (hα' : α < 2)
    (hr : EdgeLaw ρ k β) {q : ℝ → ℝ} (hq : EdgeDensity ρ k β q) (hβ : 1 < β) (hβ' : β < 2)
    (t δ : ℝ) :
    Tendsto (fun n ↦ P.real {ω |
      feasible (scale c α n) n (fun i ↦ S.obs i ω) (-t) ∧
      (¬ feasible (scale k β n) n (fun i ↦ T.obs i ω) t ∨
        Edge.score μ α (scale c α n) n (fun i ↦ S.obs i ω) (-t) <
        Edge.score ρ β (scale k β n) n (fun i ↦ T.obs i ω) t - δ)})
      atTop (𝓝 (((poissonLaw α).prod (poissonLaw β)).real (level α β t δ))) := by
  let A (n : ℕ) (r : ℚ) := Pair.crossing k β T t (r+δ) n
  let B (n : ℕ) (r : ℚ) := Pair.crossing c α S (-t) r n
  let W := (poissonLaw α).prod (poissonLaw β)
  have := poissonLaw_probability α
  have := poissonLaw_probability β
  have ea (r : ℚ) : Tendsto (fun n ↦ P.real (A n r)) atTop (𝓝 (W.real (R β t δ r))) := by
    rw [show R β t δ r = univ ×ˢ poissonThresholdCrossing β t (r+δ) by ext; simp [R],
      show W = (poissonLaw α).prod (poissonLaw β) from rfl,measureReal_prod_prod]
    simpa [A,B,Pair.crossing] using fractional_crossing hr hq hβ hβ' T t (r+δ)
  have eb (r : ℚ) : Tendsto (fun n ↦ P.real (B n r)) atTop (𝓝 (W.real (L α t r))) := by
    rw [show L α t r = poissonThresholdCrossing α (-t) r ×ˢ univ by ext; simp [L],
      show W = (poissonLaw α).prod (poissonLaw β) from rfl,measureReal_prod_prod]
    simpa [A,B,Pair.crossing] using fractional_crossing hl hp hα hα' S (-t) r
  have eab (r u : ℚ) : Tendsto (fun n ↦ P.real (A n r ∩ B n u)) atTop
      (𝓝 (W.real (R β t δ r ∩ L α t u))) := by
    rw [inter_comm,show L α t u ∩ R β t δ r = poissonThresholdCrossing α (-t) u ×ˢ
      poissonThresholdCrossing β t (r+δ) from rfl,
      show W = (poissonLaw α).prod (poissonLaw β) from rfl,measureReal_prod_prod]
    simp_rw [fun n ↦ inter_comm (A n r) (B n u)]
    exact Pair.fractional_crossing_pair s S T hd he hS hT hw hsep hl hp hα hα' hr hq hβ hβ'
      (-t) t u (r+δ)
  have h := comparison_limit (A:=A) (B:=B) (C:=R β t δ) (D:=L α t)
    (fun _ _ _ h _ h' ↦ h'.imp_right (fun h' ↦ lt_of_le_of_lt
      (add_le_add_left (Rat.cast_le.mpr h) δ) h'))
    (fun _ _ _ h _ h' ↦ h'.imp_right (fun h' ↦ lt_of_le_of_lt (Rat.cast_le.mpr h) h'))
    (fun _ _ h _ h' ↦ h'.imp_right (fun h' ↦ lt_of_le_of_lt
      (add_le_add_left (Rat.cast_le.mpr h) δ) h'))
    (fun _ _ h _ h' ↦ h'.imp_right (fun h' ↦ lt_of_le_of_lt (Rat.cast_le.mpr h) h'))
    (fun n r ↦ nm T k β t (r+δ) n) (fun n r ↦ nm S c α (-t) r n)
    (fun r ↦ (measurableSet_poissonThresholdCrossing β t (r+δ)).preimage measurable_snd)
    (fun r ↦ (measurableSet_poissonThresholdCrossing α (-t) r).preimage measurable_fst)
    ea eb eab (cmp_ae hα hα' hβ hβ' t δ)
  apply h.congr
  intro n
  congr 1
  ext ω
  exact compare_iff (s:=Edge.score ρ β (scale k β n) n (fun i ↦ T.obs i ω) t - δ)
    (t:=Edge.score μ α (scale c α n) n (fun i ↦ S.obs i ω) (-t))
    (fun _ ↦ or_congr Iff.rfl (lt_sub_iff_add_lt).symm) (fun _ ↦ Iff.rfl)

/-- A score remainder need only vanish in probability on the feasible
event at each fixed displacement. The comparison includes the infinite
score at an inward support violation. -/
theorem fractional_location_crossing (s : IIDSample P ν)
    (S : IIDSample P μ) (T : IIDSample P ρ) {d e : X → ℝ}
    (hd : Measurable d) (he : Measurable e)
    (hS : ∀ i ω, S.obs i ω = d (s.obs i ω)) (hT : ∀ i ω, T.obs i ω = e (s.obs i ω))
    {w : ℝ} (hw : 0 < w) (hsep : ∀ x, w ≤ d x + e x)
    (hl : EdgeLaw μ c α) {p : ℝ → ℝ} (hp : EdgeDensity μ c α p) (hα : 1 < α) (hα' : α < 2)
    (hr : EdgeLaw ρ k β) {q : ℝ → ℝ} (hq : EdgeDensity ρ k β q) (hβ : 1 < β) (hβ' : β < 2)
    (t : ℝ) (U : ℕ → Ω → ℝ)
    (herr : ∀ ε > 0, Tendsto (fun n ↦ P.real {ω |
      feasible (scale c α n) n (fun i ↦ S.obs i ω) (-t) ∧
      feasible (scale k β n) n (fun i ↦ T.obs i ω) t ∧
      ε ≤ |U n ω - (Edge.score ρ β (scale k β n) n (fun i ↦ T.obs i ω) t -
        Edge.score μ α (scale c α n) n (fun i ↦ S.obs i ω) (-t))|}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P.real {ω |
      feasible (scale c α n) n (fun i ↦ S.obs i ω) (-t) ∧
      (¬ feasible (scale k β n) n (fun i ↦ T.obs i ω) t ∨ 0 < U n ω)})
      atTop (𝓝 (((poissonLaw α).prod (poissonLaw β)).real {z | t < root α β (-1) z})) := by
  let F (n : ℕ) (ω : Ω) := feasible (scale c α n) n (fun i ↦ S.obs i ω) (-t)
  let G (n : ℕ) (ω : Ω) := feasible (scale k β n) n (fun i ↦ T.obs i ω) t
  let X (n : ℕ) (ω : Ω) := Edge.score μ α (scale c α n) n (fun i ↦ S.obs i ω) (-t)
  let Y (n : ℕ) (ω : Ω) := Edge.score ρ β (scale k β n) n (fun i ↦ T.obs i ω) t
  let E (n : ℕ) (δ : ℝ) := {ω | F n ω ∧ (¬ G n ω ∨ X n ω < Y n ω - δ)}
  let B (n : ℕ) (δ : ℝ) := {ω | F n ω ∧ G n ω ∧ δ ≤ |U n ω - (Y n ω - X n ω)|}
  let A (n : ℕ) := {ω | F n ω ∧ (¬ G n ω ∨ 0 < U n ω)}
  have hlev := fractional_location_level s S T hd he hS hT hw hsep hl hp hα hα' hr hq hβ hβ' t
  obtain ⟨δ,_,hδ,ht⟩ := exists_seq_strictAnti_tendsto (0:ℝ)
  rw [← measureReal_congr (level_zero hα hα' hβ hβ' t)]
  apply tendsto_order.mpr
  constructor
  · intro z hz
    obtain ⟨i,hi⟩ := ((level_continuous α hβ hβ' t ht).eventually (lt_mem_nhds hz)).exists
    have ha := (hlev (δ i)).sub (herr (δ i) (hδ i))
    rw [sub_zero] at ha
    filter_upwards [ha.eventually (lt_mem_nhds hi)] with n hn
    have hs : E n (δ i) ⊆ A n ∪ B n (δ i) := by
      rintro ω ⟨hf,hg|hs⟩
      · exact Or.inl ⟨hf,Or.inl hg⟩
      by_cases hg : G n ω
      · by_cases hu : 0 < U n ω
        · exact Or.inl ⟨hf,Or.inr hu⟩
        · exact Or.inr ⟨hf,hg,(by linarith : δ i ≤ -(U n ω - (Y n ω - X n ω))).trans
            (neg_le_abs _)⟩
      · exact Or.inl ⟨hf,Or.inl hg⟩
    exact hn.trans_le (sub_le_iff_le_add.mpr ((measureReal_mono hs).trans
      (measureReal_union_le _ _)))
  · intro z hz
    have ht' : Tendsto (fun i ↦ -δ i) atTop (𝓝 0) := by simpa using ht.neg
    obtain ⟨i,hi⟩ := ((level_continuous α hβ hβ' t ht').eventually (gt_mem_nhds hz)).exists
    have ha := (hlev (-δ i)).add (herr (δ i) (hδ i))
    rw [add_zero] at ha
    filter_upwards [ha.eventually (gt_mem_nhds hi)] with n hn
    have hs : A n ⊆ E n (-δ i) ∪ B n (δ i) := by
      rintro ω ⟨hf,hg|hu⟩
      · exact Or.inl ⟨hf,Or.inl hg⟩
      by_cases hg : G n ω
      · by_cases hh : X n ω < Y n ω - -δ i
        · exact Or.inl ⟨hf,Or.inr hh⟩
        · exact Or.inr ⟨hf,hg,(by linarith : δ i ≤ U n ω - (Y n ω - X n ω)).trans
            (le_abs_self _)⟩
      · exact Or.inl ⟨hf,Or.inl hg⟩
    exact ((measureReal_mono (μ:=P) hs).trans (measureReal_union_le _ _)).trans_lt hn

end Asymptotics.Edge.PoissonPair
end
