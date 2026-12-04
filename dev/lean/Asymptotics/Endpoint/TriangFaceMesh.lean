module

public import Asymptotics.Endpoint.TriangFaceGrid
import all Asymptotics.Endpoint.PowerBeta
import Mathlib.Order.Interval.Set.Union

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal BigOperators

namespace Asymptotics.Endpoint.Triang

@[expose] noncomputable def faceMeshLeft {M K : ℕ} (j : Fin M × Option (Fin K)) : ℝ :=
  (j.1.val:ℝ) + j.2.elim 0 (fun k ↦ (k.val:ℝ)/K)

@[expose] noncomputable def faceMeshRight {M K : ℕ} (j : Fin M × Option (Fin K)) : ℝ :=
  (j.1.val:ℝ) + j.2.elim 0 (fun k ↦ ((k.val:ℝ)+1)/K)

theorem faceMesh_bounds {M K : ℕ} (j : Fin M × Option (Fin K)) :
    (j.1.val:ℝ)≤faceMeshLeft j ∧ faceMeshLeft j≤faceMeshRight j ∧
    faceMeshRight j≤(j.1.val:ℝ)+1 := by
  rcases j with ⟨j,_|k⟩
  · simp [faceMeshLeft,faceMeshRight]
  · have hK : 0<(K:ℝ) := Nat.cast_pos.mpr (Nat.zero_lt_of_lt k.isLt)
    have hk : (k.val:ℝ)+1≤K := by exact_mod_cast k.isLt
    simp only [faceMeshLeft,faceMeshRight,Option.elim_some]
    refine ⟨le_add_of_nonneg_right (by positivity), add_le_add_right (div_le_div_of_nonneg_right (by linarith) hK.le) _,
      add_le_add_right ((div_le_one₀ hK).mpr hk) _⟩

theorem faceMesh_width {M K : ℕ} (j : Fin M × Option (Fin K)) :
    faceMeshRight j-faceMeshLeft j≤1/(K:ℝ) := by
  rcases j with ⟨j,_|k⟩
  · simp [faceMeshRight,faceMeshLeft]
  · have hK : 0<(K:ℝ) := Nat.cast_pos.mpr (Nat.zero_lt_of_lt k.isLt)
    simp only [faceMeshLeft,faceMeshRight,Option.elim_some]
    rw [show (j.val:ℝ)+((k.val:ℝ)+1)/K-((j.val:ℝ)+(k.val:ℝ)/K)=1/(K:ℝ) by
      field_simp <;> ring]

theorem faceMesh_disjoint (M K : ℕ) :
    Pairwise (fun j k : Fin M × Option (Fin K) ↦
      Disjoint (Ioc (faceMeshLeft j) (faceMeshRight j))
        (Ioc (faceMeshLeft k) (faceMeshRight k))) := by
  intro j k hne
  have hj := faceMesh_bounds j
  have hk := faceMesh_bounds k
  apply Set.disjoint_left.mpr
  intro x hx hy
  by_cases h : j.1=k.1
  · obtain ⟨j,j'⟩ := j
    obtain ⟨k,k'⟩ := k
    dsimp at h
    subst k
    rcases j' with _|j' <;> rcases k' with _|k'
    · exact hne rfl
    · simpa [faceMeshLeft,faceMeshRight] using hx
    · simpa [faceMeshLeft,faceMeshRight] using hy
    · have hne' : j'≠k' := fun h ↦ hne (by rw [h])
      have hK : 0<(K:ℝ) := Nat.cast_pos.mpr (Nat.zero_lt_of_lt j'.isLt)
      rcases lt_or_gt_of_ne (fun h ↦ hne' (Fin.ext h)) with h|h
      · have hcast : (j'.val:ℝ)+1≤k'.val := by exact_mod_cast h
        have hh : faceMeshRight (j,some j')≤faceMeshLeft (j,some k') := by
          simp only [faceMeshLeft,faceMeshRight,Option.elim_some]
          exact add_le_add_right (div_le_div_of_nonneg_right hcast hK.le) _
        exact (not_lt_of_ge (hx.2.trans hh)) hy.1
      · have hcast : (k'.val:ℝ)+1≤j'.val := by exact_mod_cast h
        have hh : faceMeshRight (j,some k')≤faceMeshLeft (j,some j') := by
          simp only [faceMeshLeft,faceMeshRight,Option.elim_some]
          exact add_le_add_right (div_le_div_of_nonneg_right hcast hK.le) _
        exact (not_lt_of_ge (hy.2.trans hh)) hx.1
  · rcases lt_or_gt_of_ne (fun he ↦ h (Fin.ext he)) with h|h
    · have hcast : (j.1.val:ℝ)+1≤k.1.val := by exact_mod_cast h
      exact (not_lt_of_ge (hx.2.trans (hj.2.2.trans (hcast.trans hk.1)))) hy.1
    · have hcast : (k.1.val:ℝ)+1≤j.1.val := by exact_mod_cast h
      exact (not_lt_of_ge (hy.2.trans (hk.2.2.trans (hcast.trans hj.1)))) hx.1

theorem faceMesh_cover {M K : ℕ} (hK : 0<K) {x : ℝ}
    (hx : x∈Ioc 0 (M:ℝ)) :
    ∃ j : Fin M × Option (Fin K),x∈Ioc (faceMeshLeft j) (faceMeshRight j) := by
  have h := Ioc_subset_biUnion_Ioc M (fun j : ℕ ↦ (j:ℝ)) (by simpa using hx)
  simp only [mem_iUnion,Finset.mem_range] at h
  obtain ⟨j,hj,hxj⟩ := h
  let a (i : ℕ) : ℝ := (j:ℝ)+(i:ℝ)/K
  have hK' : (K:ℝ)≠0 := Nat.cast_ne_zero.mpr hK.ne'
  have ha0 : a 0=j := by simp [a]
  have haK : a K=(j:ℝ)+1 := by simp [a,hK']
  have hh := Ioc_subset_biUnion_Ioc K a (show x∈Ioc (a 0) (a K) by
    rw [ha0,haK]; simpa using hxj)
  simp only [mem_iUnion,Finset.mem_range] at hh
  obtain ⟨k,hk,hxk⟩ := hh
  exact ⟨(⟨j,hj⟩,some ⟨k,hk⟩),by simpa [a,faceMeshLeft,faceMeshRight] using hxk⟩

@[expose] noncomputable def faceMeshPartition (M K : ℕ) (j : Option (Fin K)) : Set ℝ :=
  match j with
  | none => (Ioc 0 (M:ℝ))ᶜ
  | some k => ⋃ i : Fin M,Ioc (faceMeshLeft (i,some k)) (faceMeshRight (i,some k))

theorem faceMeshPartition_measurable (M K : ℕ) (j : Option (Fin K)) :
    MeasurableSet (faceMeshPartition M K j) := by
  cases j <;> simp [faceMeshPartition,measurableSet_Ioc,MeasurableSet.iUnion]

theorem faceMesh_subset {M K : ℕ} (j : Fin M × Option (Fin K)) :
    Ioc (faceMeshLeft j) (faceMeshRight j)⊆Ioc 0 (M:ℝ) := by
  have h := faceMesh_bounds j
  exact Ioc_subset_Ioc ((Nat.cast_nonneg _).trans h.1)
    (h.2.2.trans (by exact_mod_cast j.1.isLt))

theorem faceMeshPartition_disjoint (M K : ℕ) :
    Pairwise (fun j k ↦ Disjoint (faceMeshPartition M K j) (faceMeshPartition M K k)) := by
  intro j k hne
  apply Set.disjoint_left.mpr
  intro x hx hy
  cases j with
  | none =>
    cases k with
    | none => exact hne rfl
    | some k =>
      simp only [faceMeshPartition,mem_compl_iff] at hx
      obtain ⟨i,hi⟩ := mem_iUnion.mp hy
      exact hx (faceMesh_subset (i,some k) hi)
  | some j =>
    cases k with
    | none =>
      simp only [faceMeshPartition,mem_compl_iff] at hy
      obtain ⟨i,hi⟩ := mem_iUnion.mp hx
      exact hy (faceMesh_subset (i,some j) hi)
    | some k =>
      obtain ⟨i,hi⟩ := mem_iUnion.mp hx
      obtain ⟨l,hl⟩ := mem_iUnion.mp hy
      exact Set.disjoint_left.mp (faceMesh_disjoint M K (show (i,some j)≠(l,some k)
        from fun h ↦ hne (congrArg Prod.snd h))) hi hl

theorem faceMeshPartition_cover (M : ℕ) {K : ℕ} (hK : 0<K) (x : ℝ) :
    ∃ j,x∈faceMeshPartition M K j := by
  by_cases hx : x∈Ioc 0 (M:ℝ)
  · obtain ⟨⟨i,j⟩,hij⟩ := faceMesh_cover hK hx
    cases j with
    | none => simp [faceMeshLeft,faceMeshRight] at hij
    | some k => exact ⟨some k,mem_iUnion.mpr ⟨i,hij⟩⟩
  · exact ⟨none,hx⟩

theorem faceMeshPartition_inter {M K : ℕ} (j : Fin M × Option (Fin K)) :
    faceMeshPartition M K j.2 ∩ Ioc (j.1.val:ℝ) ((j.1.val:ℝ)+1)=
      Ioc (faceMeshLeft j) (faceMeshRight j) := by
  have hb := faceMesh_bounds j
  have hj : Ioc (j.1.val:ℝ) ((j.1.val:ℝ)+1)⊆Ioc 0 (M:ℝ) :=
    Ioc_subset_Ioc (Nat.cast_nonneg _) (by exact_mod_cast j.1.isLt)
  rcases j with ⟨j,_|k⟩
  · ext x
    simp only [faceMeshPartition,mem_inter_iff,mem_compl_iff,faceMeshLeft,faceMeshRight,
      Option.elim_none,add_zero,Ioc_self,mem_empty_iff_false,iff_false]
    exact fun h ↦ h.1 (hj h.2)
  · ext x
    constructor
    · rintro ⟨hx,hy⟩
      obtain ⟨i,hi⟩ := mem_iUnion.mp hx
      have hbi := faceMesh_bounds (i,some k)
      have hbox : x∈Ioc (i.val:ℝ) ((i.val:ℝ)+1) :=
        Ioc_subset_Ioc hbi.1 hbi.2.2 hi
      have he : i=j := by
        by_contra hne
        rcases lt_or_gt_of_ne (fun he ↦ hne (Fin.ext he)) with h|h
        · have hcast : (i.val:ℝ)+1 ≤ (j.val:ℝ) := by exact_mod_cast h
          exact (not_lt_of_ge (hbox.2.trans hcast)) hy.1
        · have hcast : (j.val:ℝ)+1 ≤ (i.val:ℝ) := by exact_mod_cast h
          exact (not_lt_of_ge (hy.2.trans hcast)) hbox.1
      rwa [he] at hi
    · intro hx
      exact ⟨mem_iUnion.mpr ⟨j,hx⟩,Ioc_subset_Ioc hb.1 hb.2.2 hx⟩

theorem faceMesh_poisson_mass {M K : ℕ} (hK : 0<K)
    (k : Fin M × Option (Fin K) → ℕ) :
    (poissonLaw 1).real {ω | poissonCellCounts 1 (faceMeshPartition M K) ω=k} =
      ∏ j,(poissonMeasure (faceMeshRight j-faceMeshLeft j).toNNReal).real {k j} :=
  face_poisson_grid_mass (faceMeshPartition M K) (faceMeshPartition_measurable M K)
    (faceMeshPartition_disjoint M K) (faceMeshPartition_cover M hK)
    faceMeshLeft faceMeshRight (fun j ↦ (faceMesh_bounds j).1)
    (fun j ↦ (faceMesh_bounds j).2.1) (fun j ↦ (faceMesh_bounds j).2.2)
    faceMeshPartition_inter k

/-- Rescaling all coordinates and the width by the same positive factor
leaves the profile heights unchanged. -/
theorem faceProfile_scale {ι : Type*} (S : Finset ι) (y : ι → ℝ)
    {t : ℝ} (ht : 0<t) (d z u : ℝ) :
    faceProfile S (fun j ↦ t*y j) (t*d) (t*z) (t*u)=faceProfile S y d z u := by
  unfold faceProfile
  rw [show (t*z-t*u)/(t*d)=(z-u)/d by
    rw [← mul_sub,mul_div_mul_left _ _ ht.ne']]
  congr 1
  apply Finset.sum_congr rfl
  intro j _
  rw [← mul_add,← mul_add,mul_div_mul_left _ _ ht.ne']

theorem faceRoot_scale {ι : Type*} (S : Finset ι) (y : ι → ℝ)
    {t d z : ℝ} (ht : 0<t) (hd : 0<d) (hy : ∀ j∈S,y j<z) :
    faceRoot S (fun j ↦ t*y j) (t*d) (t*z)=t*faceRoot S y d z := by
  by_cases hs : S.Nonempty
  · have hy' : ∀ j∈S,t*y j<t*z := fun j hj ↦ mul_lt_mul_of_pos_left (hy j hj) ht
    have hr := faceRoot_spec S hs y hd hy
    have hr' := faceRoot_spec S hs (fun j ↦ t*y j) (mul_pos ht hd) hy'
    apply profile_root_unique S hs (fun j ↦ t*y j) hy' hr'.1
    · intro j hj
      have h := mul_lt_mul_of_pos_left (hr.1 j hj) ht
      linarith
    · exact hr'.2
    · change faceProfileScore S (fun j ↦ t*y j) (t*z) (t*faceRoot S y d z)=1/(t*d)
      unfold faceProfileScore
      have hsum : (∑ j∈S,((t*faceRoot S y d z+t*y j)⁻¹-
          (t*faceRoot S y d z+t*z)⁻¹)) =
          t⁻¹ * faceProfileScore S y z (faceRoot S y d z) := by
        unfold faceProfileScore
        rw [Finset.mul_sum]
        apply Finset.sum_congr rfl
        intro j hj
        rw [← mul_add,← mul_add,mul_inv_rev,mul_inv_rev]
        ring
      rw [hsum,hr.2]
      field_simp
  · simp [faceRoot,hs]

theorem face_scale_one (c : ℝ) (n : ℕ) : Edge.scale c 1 n = c*(n:ℝ) := by
  simp [Edge.scale,Real.rpow_one]

open Classical in
@[expose] noncomputable def faceMeshSampleCounts {M K : ℕ} {Ω : Type*}
    [MeasurableSpace Ω] {P : Measure Ω} {a b : ℝ}
    (s : IIDSample P (law (a,b,b))) (n : ℕ) (ω : Ω)
    (j : Fin M × Option (Fin K)) : ℕ :=
  ((Finset.range n).filter (fun i ↦ b-s.obs i ω∈
    Ioc (faceMeshLeft j/Edge.scale (2/(b-a)) 1 n)
      (faceMeshRight j/Edge.scale (2/(b-a)) 1 n))).card

theorem faceMeshSampleCounts_aemeasurable {M K : ℕ} {Ω : Type*}
    [MeasurableSpace Ω] {P : Measure Ω} {a b : ℝ}
    (s : IIDSample P (law (a,b,b))) (n : ℕ) :
    AEMeasurable (faceMeshSampleCounts (M:=M) (K:=K) s n) P := by
  classical
  apply AEMeasurable.of_eval
  intro j
  simp only [faceMeshSampleCounts,Finset.card_filter]
  apply Finset.aemeasurable_fun_sum
  intro i _
  exact (measurable_const.piecewise measurableSet_Ioc measurable_const).comp_aemeasurable
    (aemeasurable_const.sub (s.law i).aemeasurable)

theorem faceMeshSample_disjoint {M K : ℕ} {a b : ℝ} (hab : a<b) (n : ℕ) :
    Pairwise (fun j k : Fin M × Option (Fin K) ↦
      Disjoint (Ioc (faceMeshLeft j/Edge.scale (2/(b-a)) 1 n)
        (faceMeshRight j/Edge.scale (2/(b-a)) 1 n))
        (Ioc (faceMeshLeft k/Edge.scale (2/(b-a)) 1 n)
        (faceMeshRight k/Edge.scale (2/(b-a)) 1 n))) := by
  intro j k hne
  by_cases hn : n=0
  · subst n
    simp [face_scale_one]
  · have hs : 0<Edge.scale (2/(b-a)) 1 n := by
      rw [face_scale_one]
      positivity
    apply Set.disjoint_left.mpr
    intro x hx hy
    have h (j : Fin M × Option (Fin K))
        (hx : x∈Ioc (faceMeshLeft j/Edge.scale (2/(b-a)) 1 n)
          (faceMeshRight j/Edge.scale (2/(b-a)) 1 n)) :
        x*Edge.scale (2/(b-a)) 1 n∈Ioc (faceMeshLeft j) (faceMeshRight j) :=
      ⟨(div_lt_iff₀ hs).mp hx.1,(le_div_iff₀ hs).mp hx.2⟩
    exact Set.disjoint_left.mp (faceMesh_disjoint M K hne) (h j hx) (h k hy)

/-- A fixed grid count event, of arbitrary countable complexity, has the
joint product probability limit with the critical fitted endpoint. -/
theorem faceMesh_rectangle {M K : ℕ} (hK : 0<K) {Ω : Type*}
    [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {a b : ℝ} (hab : a<b) (s : IIDSample P (law (a,b,b)))
    (m : EstimatorSequence Ω Param) (hm : FaceGlobalFits s m)
    (E : Set (Fin M × Option (Fin K) → ℕ)) (B : Set ℝ) (hB : MeasurableSet B)
    (hnull : gaussianReal 0 ((b-a)^2).toNNReal (frontier B)=0) :
    Tendsto (fun n ↦ P.real ({ω | faceMeshSampleCounts s n ω∈E} ∩
      {ω | rate n*((m.estimate n ω).1-a)∈B})) atTop
      (𝓝 ((poissonLaw 1).real {ω | poissonCellCounts 1 (faceMeshPartition M K) ω∈E} *
        (gaussianReal 0 ((b-a)^2).toNNReal).real B)) := by
  classical
  let J := Fin M × Option (Fin K)
  let e := Fintype.equivFin J
  let l (j : Fin (Fintype.card J)) := faceMeshLeft (e.symm j)
  let r (j : Fin (Fintype.card J)) := faceMeshRight (e.symm j)
  have hl (j : Fin (Fintype.card J)) : 0≤l j :=
    (Nat.cast_nonneg _).trans (faceMesh_bounds (e.symm j)).1
  have hlr (j : Fin (Fintype.card J)) : l j≤r j := (faceMesh_bounds (e.symm j)).2.1
  have hd (n : ℕ) : Pairwise (fun j k ↦ Disjoint
      (Ioc (l j/Edge.scale (2/(b-a)) 1 n) (r j/Edge.scale (2/(b-a)) 1 n))
      (Ioc (l k/Edge.scale (2/(b-a)) 1 n) (r k/Edge.scale (2/(b-a)) 1 n))) :=
    fun j k h ↦ faceMeshSample_disjoint hab n (fun he ↦ h (e.symm.injective he))
  have h := face_box_counts_estimate_distribution hab s m hm l r hl hlr hd
  let F := Measure.pi (fun j : Fin (Fintype.card J) ↦ poissonMeasure (r j-l j).toNNReal)
  let Q := gaussianReal 0 ((b-a)^2).toNNReal
  let μ := poissonLaw 1
  letI := poissonLaw_probability 1
  let C (ω : PoissonSpace) := poissonCellCounts 1 (faceMeshPartition M K) ω ∘ e.symm
  have hC : Measurable C := by
    apply measurable_pi_iff.mpr
    intro j
    exact (measurable_pi_apply _).comp (measurable_poissonCellCounts 1 _
      (faceMeshPartition_measurable M K))
  have hF : F = μ.map C := by
    apply MeasureTheory.ext_iff_measureReal_singleton.mpr
    intro k
    have he : ({k} : Set (Fin (Fintype.card J) → ℕ))=univ.pi (fun j ↦ {k j}) := by
      ext x
      simp [funext_iff]
    have hf : F.real {k}=∏ j,(poissonMeasure (r j-l j).toNNReal).real {k j} := by
      rw [measureReal_def,he]
      unfold F
      rw [Measure.pi_pi,ENNReal.toReal_prod]
      rfl
    rw [hf,measureReal_def,Measure.map_apply hC (measurableSet_singleton _),← measureReal_def]
    have hpre : C ⁻¹' {k}={ω | poissonCellCounts 1 (faceMeshPartition M K) ω=k ∘ e} := by
      ext ω
      simp only [mem_preimage,mem_singleton_iff,mem_ofPred_eq,funext_iff,C,Function.comp_apply]
      exact ⟨fun h j ↦ by simpa using h (e j),fun h j ↦ by simpa using h (e.symm j)⟩
    rw [hpre,faceMesh_poisson_mass hK]
    exact Fintype.prod_equiv e.symm _ _ fun j ↦ by simp [l,r]
  let E' : Set (Fin (Fintype.card J) → ℕ) := {k | k ∘ e∈E}
  have hE' : MeasurableSet E' := (isOpen_discrete E').measurableSet
  have hbd : (F.prod Q).map id (frontier (E' ×ˢ B))=0 := by
    rw [Measure.map_id,frontier_prod_eq]
    simp only [isClopen_iff_frontier_eq_empty.mp ⟨isClosed_discrete E',isOpen_discrete E'⟩,
      empty_prod,union_empty]
    rw [Measure.prod_prod, hnull,mul_zero]
  have ht := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' h.tendsto hbd
  change Tendsto (fun n ↦ (P.map (fun ω ↦
    ((fun j ↦ ((Finset.range n).filter (fun i ↦ b-s.obs i ω∈
      Ioc (l j/Edge.scale (2/(b-a)) 1 n) (r j/Edge.scale (2/(b-a)) 1 n))).card),
      rate n*((m.estimate n ω).1-a)))) (E' ×ˢ B)) atTop
    (𝓝 ((F.prod Q).map id (E' ×ˢ B))) at ht
  rw [Measure.map_id] at ht
  have ht' := (ENNReal.tendsto_toReal (measure_ne_top (F.prod Q) (E' ×ˢ B))).comp ht
  have htarget : (F.prod Q).real (E' ×ˢ B) =
      μ.real {ω | poissonCellCounts 1 (faceMeshPartition M K) ω∈E} * Q.real B := by
    have he : C ⁻¹' E' = {ω | poissonCellCounts 1 (faceMeshPartition M K) ω∈E} := by
      ext ω
      simp [C,E',Function.comp_def]
    rw [measureReal_prod_prod,hF,measureReal_def,Measure.map_apply hC hE',he]
    rfl
  rw [show ((F.prod Q) (E' ×ˢ B)).toReal =
    μ.real {ω | poissonCellCounts 1 (faceMeshPartition M K) ω∈E}*Q.real B from htarget] at ht'
  refine ht'.congr fun n ↦ ?_
  rw [Function.comp_apply,Measure.map_apply_of_aemeasurable (h.forall_aemeasurable n)
    (hE'.prod hB)]
  congr 1
  congr 1
  ext ω
  simp only [mem_preimage,mem_prod,mem_inter_iff,mem_ofPred_eq,E',Function.comp_apply,l,r,Equiv.symm_apply_apply]
  have he : ((fun j ↦ ((Finset.range n).filter (fun i ↦ b-s.obs i ω∈
    Ioc (faceMeshLeft (e.symm j)/Edge.scale (2/(b-a)) 1 n)
      (faceMeshRight (e.symm j)/Edge.scale (2/(b-a)) 1 n))).card) ∘ e) =
    faceMeshSampleCounts s n ω := by
    funext j
    simp only [Function.comp_apply,Equiv.symm_apply_apply,faceMeshSampleCounts]
  rw [he]

@[expose] noncomputable def faceMeshLabel {M K : ℕ} (hK : 0<K)
    (x : Ioc (0:ℝ) (M:ℝ)) : Fin M × Option (Fin K) :=
  Classical.choose (faceMesh_cover hK x.property)

theorem faceMeshLabel_mem {M K : ℕ} (hK : 0<K) (x : Ioc (0:ℝ) (M:ℝ)) :
    x.val∈Ioc (faceMeshLeft (faceMeshLabel hK x)) (faceMeshRight (faceMeshLabel hK x)) :=
  Classical.choose_spec (faceMesh_cover hK x.property)

theorem faceMeshLabel_eq_iff {M K : ℕ} (hK : 0<K) (x : Ioc (0:ℝ) (M:ℝ))
    (j : Fin M × Option (Fin K)) :
    faceMeshLabel hK x=j ↔ x.val∈Ioc (faceMeshLeft j) (faceMeshRight j) := by
  constructor
  · intro h
    rw [← h]
    exact faceMeshLabel_mem hK x
  · intro h
    by_contra he
    exact Set.disjoint_left.mp (faceMesh_disjoint M K he) (faceMeshLabel_mem hK x) h

theorem facePrefix_location_mem (ω : PoissonSpace) (M : ℕ)
    (hloc : ∀ p : FaceIndex,(p.1:ℝ)<faceLocation ω p ∧ faceLocation ω p<(p.1:ℝ)+1)
    (p : {p // p∈facePrefix ω M}) :
    faceLocation ω p.val∈Ioc (0:ℝ) (M:ℝ) := by
  have hp := (facePrefix_mem ω M p.val).mp p.property
  exact ⟨(Nat.cast_nonneg _).trans_lt (hloc p.val).1,
    (hloc p.val).2.le.trans (by exact_mod_cast hp.1)⟩

theorem faceMeshPoisson_fiber {M K : ℕ} (hK : 0<K)
    (ω : PoissonSpace)
    (hloc : ∀ p : FaceIndex,(p.1:ℝ)<faceLocation ω p ∧ faceLocation ω p<(p.1:ℝ)+1)
    (j : Fin M × Option (Fin K)) :
    Fintype.card {p : {p // p∈facePrefix ω M} //
      faceMeshLabel hK ⟨faceLocation ω p.val,facePrefix_location_mem ω M hloc p⟩=j} =
      poissonCellCounts 1 (faceMeshPartition M K) ω j := by
  classical
  let T := {p : {p // p∈facePrefix ω M} //
      faceMeshLabel hK ⟨faceLocation ω p.val,facePrefix_location_mem ω M hloc p⟩=j}
  let V := {i : Fin (ω j.1.val).1 // location 1 ω j.1.val i∈faceMeshPartition M K j.2}
  have hj (p : T) : p.val.val.1=j.1.val := by
    have hh := (faceMeshLabel_eq_iff hK _ j).mp p.property
    have hb := faceMesh_bounds j
    have hp := hloc p.val.val
    by_contra h
    rcases lt_or_gt_of_ne h with h|h
    · have hc : (p.val.val.1:ℝ)+1≤j.1.val := by exact_mod_cast h
      linarith [hh.1,hb.1,hp.2]
    · have hc : (j.1.val:ℝ)+1≤p.val.val.1 := by exact_mod_cast h
      linarith [hh.2,hb.2.2,hp.1]
  let f (p : T) : V := by
    have hp := (facePrefix_mem ω M p.val.val).mp p.val.property
    have hused := hp.2
    unfold faceUsed at hused
    refine ⟨⟨p.val.val.2,by rwa [hj p] at hused⟩,?_⟩
    have hh := (faceMeshLabel_eq_iff hK _ j).mp p.property
    have hh' : faceLocation ω p.val.val∈faceMeshPartition M K j.2 :=
      (show faceLocation ω p.val.val∈faceMeshPartition M K j.2 ∩
        Ioc (j.1.val:ℝ) ((j.1.val:ℝ)+1) by rwa [faceMeshPartition_inter]).1
    simpa only [faceLocation,← hj p] using hh'
  let g (i : V) : T := by
    let p : FaceIndex := (j.1.val,i.val.val)
    have hp : p∈facePrefix ω M := (facePrefix_mem ω M p).mpr
      ⟨j.1.isLt,i.val.isLt⟩
    refine ⟨⟨p,hp⟩,(faceMeshLabel_eq_iff hK _ j).mpr ?_⟩
    rw [← faceMeshPartition_inter]
    exact ⟨i.property,⟨(hloc p).1,(hloc p).2.le⟩⟩
  have hfg : Function.LeftInverse g f := by
    intro p
    apply Subtype.ext
    apply Subtype.ext
    exact Prod.ext (hj p).symm rfl
  have hgf : Function.RightInverse g f := by
    intro i
    apply Subtype.ext
    apply Fin.ext
    rfl
  exact Fintype.card_congr ⟨f,g,hfg,hgf⟩

theorem faceMeshSample_fiber {M K : ℕ} (hK : 0<K) {Ω : Type*}
    [MeasurableSpace Ω] {P : Measure Ω} {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (n : ℕ) (hn : 0<n) (ω : Ω)
    (j : Fin M × Option (Fin K)) :
    let z i := Edge.scale (2/(b-a)) 1 n*(b-s.obs i ω)
    Fintype.card {i : {i : Fin n // z i∈Ioc (0:ℝ) (M:ℝ)} //
      faceMeshLabel hK ⟨z i.val,i.property⟩=j} = faceMeshSampleCounts s n ω j := by
  classical
  let z i := Edge.scale (2/(b-a)) 1 n*(b-s.obs i ω)
  let T := {i : {i : Fin n // z i∈Ioc (0:ℝ) (M:ℝ)} //
    faceMeshLabel hK ⟨z i.val,i.property⟩=j}
  let B := Ioc (faceMeshLeft j/Edge.scale (2/(b-a)) 1 n)
    (faceMeshRight j/Edge.scale (2/(b-a)) 1 n)
  let V := {i : ℕ // i∈(Finset.range n).filter (fun i ↦ b-s.obs i ω∈B)}
  have hscale : 0<Edge.scale (2/(b-a)) 1 n := by
    rw [face_scale_one]
    positivity
  have he (i : ℕ) : z i∈Ioc (faceMeshLeft j) (faceMeshRight j) ↔ b-s.obs i ω∈B := by
    change (faceMeshLeft j < _ ∧ _ ≤ faceMeshRight j) ↔
      (faceMeshLeft j/Edge.scale (2/(b-a)) 1 n < _ ∧ _ ≤ faceMeshRight j/Edge.scale (2/(b-a)) 1 n)
    rw [div_lt_iff₀ hscale,le_div_iff₀ hscale]
    simp only [z,mul_comm]
  let f (i : T) : V := ⟨i.val.val.val,Finset.mem_filter.mpr
    ⟨Finset.mem_range.mpr i.val.val.isLt,(he _).mp ((faceMeshLabel_eq_iff hK _ j).mp i.property)⟩⟩
  let g (i : V) : T := by
    have hi := Finset.mem_filter.mp i.property
    have hh := (he i.val).mpr hi.2
    exact ⟨⟨⟨i.val,Finset.mem_range.mp hi.1⟩,faceMesh_subset j hh⟩,
      (faceMeshLabel_eq_iff hK _ j).mpr hh⟩
  have hfg : Function.LeftInverse g f := by
    intro i
    apply Subtype.ext
    apply Subtype.ext
    apply Fin.ext
    rfl
  have hgf : Function.RightInverse g f := by
    intro i
    apply Subtype.ext
    rfl
  change Fintype.card T = _
  rw [Fintype.card_congr (⟨f,g,hfg,hgf⟩ : T ≃ V),Fintype.card_coe]
  rfl

theorem faceMeshPoisson_simple_eventually (ω : PoissonSpace) (M : ℕ)
    (hloc : ∀ p : FaceIndex,(p.1:ℝ)<faceLocation ω p ∧ faceLocation ω p<(p.1:ℝ)+1)
    (hdist : Function.Injective (faceLocation ω)) :
    ∀ᶠ K : ℕ in atTop, Function.Injective (fun p : {p // p∈facePrefix ω M} ↦
      faceMeshLabel (Nat.succ_pos K) ⟨faceLocation ω p.val,facePrefix_location_mem ω M hloc p⟩) := by
  classical
  let ι := {p // p∈facePrefix ω M}
  let Y (p : ι) := faceLocation ω p.val
  have hsep : ∀ᶠ K : ℕ in atTop, ∀ p q : ι,p≠q → 1/((K+1:ℕ):ℝ) < |Y p-Y q| := by
    apply eventually_all.mpr
    intro p
    apply eventually_all.mpr
    intro q
    by_cases h : p=q
    · exact Eventually.of_forall fun _ h' ↦ (h' h).elim
    · have hh : 0 < |Y p-Y q| := abs_pos.mpr (sub_ne_zero.mpr fun he ↦
        h (Subtype.ext (hdist he)))
      have hlim : Tendsto (fun K : ℕ ↦ 1/((K+1:ℕ):ℝ)) atTop (𝓝 0) := by
        have h : Tendsto (fun K : ℕ ↦ ((K+1:ℕ):ℝ)) atTop atTop :=
          (tendsto_natCast_atTop_atTop (R:=ℝ)).comp (tendsto_add_atTop_nat 1)
        exact h.inv_tendsto_atTop.congr fun K ↦ by rw [one_div]; rfl
      exact (hlim.eventually (Iio_mem_nhds hh)).mono fun _ hn _ ↦ hn
  filter_upwards [hsep] with K h p q he
  by_contra hne
  have hp := faceMeshLabel_mem (Nat.succ_pos K) ⟨Y p,facePrefix_location_mem ω M hloc p⟩
  have hq := faceMeshLabel_mem (Nat.succ_pos K) ⟨Y q,facePrefix_location_mem ω M hloc q⟩
  change faceMeshLabel (Nat.succ_pos K) ⟨Y p,facePrefix_location_mem ω M hloc p⟩ =
    faceMeshLabel (Nat.succ_pos K) ⟨Y q,facePrefix_location_mem ω M hloc q⟩ at he
  rw [← he] at hq
  have hw := faceMesh_width (faceMeshLabel (Nat.succ_pos K) ⟨Y p,facePrefix_location_mem ω M hloc p⟩)
  have hh : |Y p-Y q|≤1/((K+1:ℕ):ℝ) := abs_le.mpr
    ⟨by linarith [hp.1,hp.2,hq.1,hq.2,hw],by linarith [hp.1,hp.2,hq.1,hq.2,hw]⟩
  exact (not_lt_of_ge hh) (h p q hne)

/-- The matching covers every sample observation in the window, and
every matched coordinate differs from its reference by at most the mesh. -/
theorem faceMesh_matching {M K : ℕ} (hK : 0<K) {Ω : Type*}
    [MeasurableSpace Ω] {P : Measure Ω} {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (n : ℕ) (hn : 0<n) (ω : Ω)
    (η : PoissonSpace)
    (hloc : ∀ p : FaceIndex,(p.1:ℝ)<faceLocation η p ∧ faceLocation η p<(p.1:ℝ)+1)
    (hsimple : Function.Injective (fun p : {p // p∈facePrefix η M} ↦
      faceMeshLabel hK ⟨faceLocation η p.val,facePrefix_location_mem η M hloc p⟩))
    (hcount : faceMeshSampleCounts (M:=M) s n ω=poissonCellCounts 1 (faceMeshPartition M K) η) :
    let z i := Edge.scale (2/(b-a)) 1 n*(b-s.obs i ω)
    ∃ e : {p // p∈facePrefix η M} ↪ Fin n,
      (∀ p,z (e p)∈Ioc 0 (M:ℝ) ∧ |z (e p)-faceLocation η p.val|≤1/(K:ℝ)) ∧
      (∀ i : Fin n,z i∈Ioc 0 (M:ℝ) → ∃ p,e p=i) := by
  classical
  let z i := Edge.scale (2/(b-a)) 1 n*(b-s.obs i ω)
  let ι := {i : Fin n // z i∈Ioc (0:ℝ) (M:ℝ)}
  let κ := {p // p∈facePrefix η M}
  let X (i : ι) := z i.val
  let Y (p : κ) := faceLocation η p.val
  let x (i : ι) := faceMeshLabel hK ⟨X i,i.property⟩
  let y (p : κ) := faceMeshLabel hK ⟨Y p,facePrefix_location_mem η M hloc p⟩
  have hc (j : Fin M × Option (Fin K)) :
      Fintype.card {i : ι // x i=j}=Fintype.card {p : κ // y p=j} := by
    rw [faceMeshSample_fiber hK hab s n hn ω j,faceMeshPoisson_fiber hK η hloc j,hcount]
  obtain ⟨e,he⟩ := face_grid_matching_distance x y X Y faceMeshLeft faceMeshRight hsimple hc
    (fun i ↦ faceMeshLabel_mem hK ⟨X i,i.property⟩)
    (fun p ↦ faceMeshLabel_mem hK ⟨Y p,facePrefix_location_mem η M hloc p⟩) faceMesh_width
  refine ⟨e.toEmbedding.trans (Function.Embedding.subtype _),fun p ↦ ⟨(e p).property,he p⟩,?_⟩
  intro i hi
  exact ⟨e.symm ⟨i,hi⟩,congrArg Subtype.val (e.apply_symm_apply ⟨i,hi⟩)⟩

end Asymptotics.Endpoint.Triang

end
