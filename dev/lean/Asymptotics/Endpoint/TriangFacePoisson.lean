module

public import Asymptotics.Endpoint.TriangFaceArgmax
public import Asymptotics.Endpoint.PowerBeta
import all Asymptotics.Endpoint.PowerBeta
import all Asymptotics.Edge.PoissonWindow
import all Asymptotics.Edge.Poisson
import Mathlib.Analysis.SpecialFunctions.Log.Deriv

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal BigOperators

namespace Asymptotics.Endpoint.Triang

theorem face_boxMass_one (j : ℕ) : boxMass 1 j = 1 := by
  unfold boxMass
  simp [Real.rpow_one]

/-- The canonical unit-intensity box counts satisfy the strong law,
using the actual marked Poisson law. -/
theorem face_poisson_count_slln :
    ∀ᵐ ω ∂poissonLaw 1, Tendsto (fun n : ℕ ↦
      (∑ j ∈ Finset.range n, ((ω j).1:ℝ))/(n:ℝ)) atTop (𝓝 1) := by
  let s : IIDSample (poissonLaw 1) (poissonMeasure 1) :=
    { obs := fun j ω ↦ (ω j).1
      independent := (independent_boxes 1).1.comp (fun _ p ↦ p.1) (fun _ ↦ measurable_fst)
      law := fun j ↦ by simpa only [face_boxMass_one] using poisson_count_law 1 j }
  have h := s.empiricalMean_tendsto_ae (f := fun k : ℕ ↦ (k:ℝ)) (by fun_prop)
    ((poisson_count_moments 1).1.integrable one_le_two)
  rw [(poisson_count_moments 1).2.1,NNReal.coe_one] at h
  filter_upwards [h] with ω hω
  refine hω.congr fun n ↦ ?_
  simp [empiricalMean,s,div_eq_mul_inv,mul_comm]

/-- Fixed-box locations are atomless, including unused marks. -/
theorem face_poisson_location_distinct :
    ∀ᵐ ω ∂poissonLaw 1, ∀ p q : ℕ × ℕ, p≠q →
      location 1 ω p.1 p.2 ≠ location 1 ω q.1 q.2 := by
  letI := poissonLaw_probability 1
  letI := isProbabilityMeasure_expMeasure (show (0:ℝ)<1 by norm_num)
  letI : NullSingletonClass (expMeasure 1) := Threshold.exp_nullSingleton
  have hsame (j i k : ℕ) (hik : i≠k) :
      ∀ᵐ ω ∂poissonLaw 1, location 1 ω j i ≠ location 1 ω j k := by
    let μ := poissonLaw 1
    let E : Set PoissonSpace := {ω | (ω j).2 i=(ω j).2 k}
    have hE : MeasurableSet E :=
      measurableSet_eq_fun ((measurable_pi_apply i).comp (measurable_snd.comp (measurable_pi_apply j)))
        ((measurable_pi_apply k).comp (measurable_snd.comp (measurable_pi_apply j)))
    have hz : μ E=0 := by
      unfold μ poissonLaw
      haveI (j : ℕ) : IsProbabilityMeasure (boxLaw 1 j) := by unfold boxLaw; infer_instance
      apply infinitePi_null_of_sections (boxLaw 1) j E hE
      intro ω
      let A : Set (ℕ × (ℕ → ℝ)) := {b | Function.update ω j b∈E}
      have hA : MeasurableSet A := measurable_update ω hE
      unfold boxLaw
      apply Measure.measure_prod_null_of_ae_null hA
      apply ae_of_all
      intro n
      let B : Set (ℕ → ℝ) := {p | Function.update ω j (n,p)∈E}
      have hB : MeasurableSet B := hA.preimage (by fun_prop)
      apply infinitePi_null_of_sections (fun _ : ℕ ↦ expMeasure 1) i B hB
      intro p
      have he : {t | Function.update p i t∈B} = {p k} := by
        ext t
        simp [B,E,Function.update_of_ne hik.symm]
      rw [he,measure_singleton]
    have ha : ∀ᵐ ω ∂μ, ω∉E := by
      rw [ae_iff]
      simpa using hz
    filter_upwards [ha] with ω hω
    intro he
    have he' : boxLocation 1 j ((ω j).2 i)=boxLocation 1 j ((ω j).2 k) := by
      exact he
    exact hω ((boxLocation_injective (by norm_num : (0:ℝ)<1) j) he')
  have hm : ∀ᵐ ω ∂poissonLaw 1, ∀ j i k : ℕ, i≠k →
      location 1 ω j i≠location 1 ω j k := by
    apply ae_all_iff.mpr
    intro j
    apply ae_all_iff.mpr
    intro i
    apply ae_all_iff.mpr
    intro k
    by_cases h : i=k
    · exact ae_of_all _ fun _ h' ↦ (h' h).elim
    · exact (hsame j i k h).mono fun _ h' _ ↦ h'
  filter_upwards [hm,poisson_location_support (by norm_num : (0:ℝ)<1)] with ω hw hs
  rintro ⟨j,i⟩ ⟨k,l⟩ h
  by_cases hj : j=k
  · subst k
    exact hw j i l (fun he ↦ h (by simp [he]))
  · rcases lt_or_gt_of_ne hj with hlt | hgt
    · have h' : (j:ℝ)+1≤(k:ℝ) := by exact_mod_cast hlt
      exact ne_of_lt ((hs j i).2.trans (h'.trans_lt (hs k l).1))
    · have h' : (k:ℝ)+1≤(j:ℝ) := by exact_mod_cast hgt
      exact ne_of_gt ((hs k l).2.trans (h'.trans_lt (hs j i).1))

/-- The actual profile root, totalized outside the open feasible
configuration domain (which is never used on a simple Poisson path). -/
@[expose] noncomputable def faceRoot {ι : Type*} (S : Finset ι) (y : ι → ℝ)
    (d z : ℝ) : ℝ :=
  if h : S.Nonempty ∧ 0<d ∧ ∀ j∈S,y j<z then
    Classical.choose (ExistsUnique.exists (faceProfile_root S h.1 y h.2.1 h.2.2))
  else -z

theorem faceRoot_spec {ι : Type*} (S : Finset ι) (hS : S.Nonempty)
    (y : ι → ℝ) {d z : ℝ} (hd : 0<d) (hy : ∀ j∈S,y j<z) :
    (∀ j∈S,-y j<faceRoot S y d z) ∧
      faceProfileScore S y z (faceRoot S y d z)=1/d := by
  unfold faceRoot
  rw [dif_pos ⟨hS,hd,hy⟩]
  exact Classical.choose_spec (ExistsUnique.exists (faceProfile_root S hS y hd hy))

/-- A crossing representation of the root, usable even when the
test location itself is outside the feasible set. -/
theorem faceRoot_gt_iff {ι : Type*} (S : Finset ι) (hS : S.Nonempty)
    (y : ι → ℝ) {d z t : ℝ} (hd : 0<d) (hy : ∀ j∈S,y j<z) :
    t<faceRoot S y d z ↔
      (∃ j∈S,t≤ -y j) ∨ 1/d<faceProfileScore S y z t := by
  have hs := faceRoot_spec S hS y hd hy
  constructor
  · intro ht
    by_cases h : ∃ j∈S,t≤ -y j
    · exact Or.inl h
    · push Not at h
      have hh := profile_score_strict S hS y hy h ht
      change faceProfileScore S y z (faceRoot S y d z)<faceProfileScore S y z t at hh
      rw [hs.2] at hh
      exact Or.inr hh
  · rintro (⟨j,hj,ht⟩ | ht)
    · exact ht.trans_lt (hs.1 j hj)
    · by_contra! h
      rcases h.eq_or_lt with h' | h'
      · rw [← h',hs.2] at ht
        exact lt_irrefl _ ht
      · have hh := profile_score_strict S hS y hy hs.1 h'
        change faceProfileScore S y z t<faceProfileScore S y z (faceRoot S y d z) at hh
        rw [hs.2] at hh
        exact (not_lt_of_ge hh.le) ht

theorem faceRoot_measurable {Ω ι : Type*} [MeasurableSpace Ω]
    (S : Finset ι) (y : Ω → ι → ℝ) (z : Ω → ℝ) (d : ℝ)
    (hy : ∀ j,Measurable (fun ω ↦ y ω j)) (hz : Measurable z) :
    Measurable (fun ω ↦ faceRoot S (y ω) d (z ω)) := by
  classical
  apply measurable_of_Ioi
  intro t
  let G : Set Ω := {ω | S.Nonempty ∧ 0<d ∧ ∀ j∈S,y ω j<z ω}
  have hG : MeasurableSet G := by
    rw [show G = {ω | S.Nonempty ∧ 0<d} ∩ ⋂ j∈S,{ω | y ω j<z ω} by ext ω; simp [G,and_assoc]]
    apply MeasurableSet.inter (MeasurableSet.const _)
    exact MeasurableSet.biInter S.finite_toSet.countable (fun j _ ↦ measurableSet_lt (hy j) hz)
  have hscore : Measurable (fun ω ↦ faceProfileScore S (y ω) (z ω) t) := by
    unfold faceProfileScore
    apply Finset.measurable_fun_sum
    intro j _
    fun_prop
  have he : (fun ω ↦ faceRoot S (y ω) d (z ω)) ⁻¹' Ioi t =
      (G ∩ ((⋃ j∈S,{ω | t≤ -y ω j})∪{ω | 1/d<faceProfileScore S (y ω) (z ω) t})) ∪
        (Gᶜ∩{ω | t< -z ω}) := by
    ext ω
    by_cases h : ω∈G
    · have hg : S.Nonempty ∧ 0<d ∧ ∀ j∈S,y ω j<z ω := h
      simp only [mem_preimage,mem_Ioi,mem_union,mem_inter_iff,mem_iUnion,mem_setOf_eq,
        h,true_and,mem_compl_iff,not_true_eq_false,false_and,or_false]
      simpa only [exists_prop] using faceRoot_gt_iff S hg.1 (y ω) (t := t) hg.2.1 hg.2.2
    · have hg : ¬(S.Nonempty ∧ 0<d ∧ ∀ j∈S,y ω j<z ω) := h
      simp [faceRoot,h,hg]
  rw [he]
  exact (hG.inter ((MeasurableSet.biUnion S.finite_toSet.countable (fun j _ ↦
    measurableSet_le measurable_const (hy j).neg)).union
    (measurableSet_lt measurable_const hscore))).union
    (hG.compl.inter (measurableSet_lt measurable_const hz.neg))

abbrev FaceIndex := ℕ × ℕ

@[expose] noncomputable def faceLocation (ω : PoissonSpace) (p : FaceIndex) :=
  location 1 ω p.1 p.2

theorem faceLocation_measurable (p : FaceIndex) : Measurable (fun ω ↦ faceLocation ω p) := by
  exact (measurable_boxLocation 1 p.1).comp
    ((measurable_pi_apply p.2).comp (measurable_snd.comp (measurable_pi_apply p.1)))

@[expose] def faceUsed (ω : PoissonSpace) (p : FaceIndex) : Prop := p.2<(ω p.1).1

/-- Finite set of arrivals strictly preceding the proposed location,
using only the boxes up to its own box. -/
@[expose] noncomputable def faceBefore (ω : PoissonSpace) (p : FaceIndex) : Finset FaceIndex := by
  classical
  exact ((Finset.range (p.1+1)).biUnion (fun j ↦ (Finset.range (ω j).1).image (fun i ↦ (j,i)))).filter
    (fun q ↦ faceLocation ω q<faceLocation ω p)

theorem faceBefore_mem (ω : PoissonSpace) (p q : FaceIndex) :
    q∈faceBefore ω p ↔ q.1≤p.1 ∧ faceUsed ω q ∧ faceLocation ω q<faceLocation ω p := by
  classical
  unfold faceBefore faceUsed
  simp only [Finset.mem_filter,Finset.mem_biUnion,Finset.mem_range,Finset.mem_image,Prod.mk.injEq]
  constructor
  · rintro ⟨⟨j,hj,i,hi,rfl⟩,h⟩
    exact ⟨by omega,hi,h⟩
  · rintro ⟨h1,h2,h3⟩
    exact ⟨⟨q.1,by omega,q.2,h2,rfl⟩,h3⟩

theorem faceBefore_set_measurable (p q : FaceIndex) :
    MeasurableSet {ω | q∈faceBefore ω p} := by
  have h : {ω | q∈faceBefore ω p} =
      {ω | q.1≤p.1} ∩ {ω | faceUsed ω q} ∩ {ω | faceLocation ω q<faceLocation ω p} := by
    ext ω
    simp only [mem_setOf_eq,mem_inter_iff,faceBefore_mem,and_assoc]
  rw [h]
  exact ((MeasurableSet.const _).inter (measurableSet_lt measurable_const
    (measurable_fst.comp (measurable_pi_apply q.1)))).inter
    (measurableSet_lt (faceLocation_measurable q) (faceLocation_measurable p))

theorem faceBefore_eq_measurable (p : FaceIndex) (S : Finset FaceIndex) :
    MeasurableSet {ω | faceBefore ω p=S} := by
  classical
  have h : {ω | faceBefore ω p=S} =
      ⋂ q : FaceIndex, if q∈S then {ω | q∈faceBefore ω p} else {ω | q∈faceBefore ω p}ᶜ := by
    ext ω
    simp only [mem_setOf_eq,mem_iInter]
    constructor
    · intro he q
      split_ifs with h
      · simpa only [mem_setOf_eq,he] using h
      · simpa only [mem_compl_iff,mem_setOf_eq,he] using h
    · intro he
      ext q
      specialize he q
      split_ifs at he with h <;> simp_all
  rw [h]
  exact MeasurableSet.iInter fun q ↦ by
    split_ifs
    · exact faceBefore_set_measurable p q
    · exact (faceBefore_set_measurable p q).compl

/-- Unit-intensity canonical profile; physical coordinates are obtained
by multiplying both shifts by the true width divided by two. -/
@[expose] noncomputable def facePoissonRoot (ω : PoissonSpace) (p : FaceIndex) :=
  faceRoot (faceBefore ω p) (faceLocation ω) 2 (faceLocation ω p)

@[expose] noncomputable def facePoissonValue (ω : PoissonSpace) (p : FaceIndex) :=
  faceProfile (faceBefore ω p) (faceLocation ω) 2 (faceLocation ω p) (facePoissonRoot ω p)

theorem facePoissonRoot_measurable (p : FaceIndex) :
    Measurable (fun ω ↦ facePoissonRoot ω p) := by
  classical
  apply measurable_of_Ioi
  intro t
  have h : (fun ω ↦ facePoissonRoot ω p) ⁻¹' Ioi t =
      ⋃ S : Finset FaceIndex, {ω | faceBefore ω p=S} ∩
        (fun ω ↦ faceRoot S (faceLocation ω) 2 (faceLocation ω p)) ⁻¹' Ioi t := by
    ext ω
    simp only [mem_preimage,mem_Ioi,mem_iUnion,mem_inter_iff,mem_setOf_eq]
    constructor
    · intro h
      exact ⟨faceBefore ω p,rfl,h⟩
    · rintro ⟨S,hS,h⟩
      unfold facePoissonRoot
      rwa [hS]
  rw [h]
  exact MeasurableSet.iUnion fun S ↦ (faceBefore_eq_measurable p S).inter
    ((faceRoot_measurable S faceLocation (fun ω ↦ faceLocation ω p) 2
      faceLocation_measurable (faceLocation_measurable p)) measurableSet_Ioi)

theorem facePoissonValue_measurable (p : FaceIndex) :
    Measurable (fun ω ↦ facePoissonValue ω p) := by
  classical
  apply measurable_of_Ioi
  intro t
  have h : (fun ω ↦ facePoissonValue ω p) ⁻¹' Ioi t =
      ⋃ S : Finset FaceIndex, {ω | faceBefore ω p=S} ∩
        (fun ω ↦ faceProfile S (faceLocation ω) 2 (faceLocation ω p) (facePoissonRoot ω p)) ⁻¹' Ioi t := by
    ext ω
    simp only [mem_preimage,mem_Ioi,mem_iUnion,mem_inter_iff,mem_setOf_eq]
    constructor
    · intro h
      exact ⟨faceBefore ω p,rfl,h⟩
    · rintro ⟨S,hS,h⟩
      unfold facePoissonValue
      rwa [hS]
  rw [h]
  apply MeasurableSet.iUnion
  intro S
  apply (faceBefore_eq_measurable p S).inter
  refine (show Measurable (fun ω ↦ faceProfile S (faceLocation ω) 2 (faceLocation ω p) (facePoissonRoot ω p)) from ?_) measurableSet_Ioi
  unfold faceProfile
  apply Measurable.add
  · exact ((faceLocation_measurable p).sub (facePoissonRoot_measurable p)).div_const _
  · apply Finset.measurable_fun_sum
    intro j _
    exact Measurable.log (((facePoissonRoot_measurable p).add (faceLocation_measurable j)).div
      ((facePoissonRoot_measurable p).add (faceLocation_measurable p)))

theorem faceRoot_congr {ι : Type*} (S : Finset ι) {y y' : ι → ℝ} (d z : ℝ)
    (he : ∀ j∈S,y j=y' j) :
    faceRoot S y d z=faceRoot S y' d z := by
  classical
  by_cases h : S.Nonempty ∧ 0<d ∧ ∀ j∈S,y j<z
  · have h' : ∀ j∈S,y' j<z := fun j hj ↦ (he j hj) ▸ h.2.2 j hj
    have hs := faceRoot_spec S h.1 y h.2.1 h.2.2
    have hs' := faceRoot_spec S h.1 y' h.2.1 h'
    have hf : ∀ j∈S,-y j<faceRoot S y' d z := fun j hj ↦ (he j hj).symm ▸ hs'.1 j hj
    have hsc : faceProfileScore S y z (faceRoot S y' d z)=1/d := by
      rw [← hs'.2]
      unfold faceProfileScore
      apply Finset.sum_congr rfl
      intro j hj
      rw [he j hj]
    exact profile_root_unique S h.1 y h.2.2 hs.1 hf hs.2 hsc
  · have h' : ¬(S.Nonempty ∧ 0<d ∧ ∀ j∈S,y' j<z) := by
      intro hh
      exact h ⟨hh.1,hh.2.1,fun j hj ↦ (he j hj).symm ▸ hh.2.2 j hj⟩
    simp [faceRoot,h,h']

theorem faceProfile_congr {ι : Type*} (S : Finset ι) {y y' : ι → ℝ} (d z u : ℝ)
    (he : ∀ j∈S,y j=y' j) :
    faceProfile S y d z u=faceProfile S y' d z u := by
  unfold faceProfile
  congr 1
  apply Finset.sum_congr rfl
  intro j hj
  rw [he j hj]

/-- Updating one mark leaves all other locations unchanged. Counts are
held fixed in the inner product-measure section. -/
theorem faceLocation_replace_other (ω : PoissonSpace) (p q : FaceIndex)
    (n : ℕ) (marks : ℕ → ℝ) (t : ℝ) (hp : p≠q) :
    faceLocation (Function.update ω p.1 (n,Function.update marks p.2 t)) q =
      faceLocation (Function.update ω p.1 (n,marks)) q := by
  unfold faceLocation location
  by_cases h : q.1=p.1
  · have h' : q.2≠p.2 := fun he ↦ hp (by cases p; cases q; simp_all)
    simp [h,Function.update_of_ne h']
  · simp [Function.update_of_ne h]

/-- Nullity of a pair of profile values when the earlier candidate and
both predecessor sets are fixed. This is a section argument on the
canonical product Poisson law; no joint density of sorted points is
required. -/
theorem facePoisson_pair_tie_null (p q : FaceIndex) (hpq : p≠q)
    (S T : Finset FaceIndex) (hS : S.Nonempty) (hpS : p∉S) (hpT : p∉T) :
    poissonLaw 1 {ω | faceBefore ω p=S ∧ faceBefore ω q=T ∧
      facePoissonValue ω p=facePoissonValue ω q}=0 := by
  classical
  let E : Set PoissonSpace := {ω | faceBefore ω p=S ∧ faceBefore ω q=T ∧
    facePoissonValue ω p=facePoissonValue ω q}
  have hE : MeasurableSet E :=
    (faceBefore_eq_measurable p S).inter ((faceBefore_eq_measurable q T).inter
      (measurableSet_eq_fun (facePoissonValue_measurable p) (facePoissonValue_measurable q)))
  letI := isProbabilityMeasure_expMeasure (show (0:ℝ)<1 by norm_num)
  haveI (j : ℕ) : IsProbabilityMeasure (boxLaw 1 j) := by unfold boxLaw; infer_instance
  change poissonLaw 1 E=0
  unfold poissonLaw
  apply infinitePi_null_of_sections (boxLaw 1) p.1 E hE
  intro ω
  let A : Set (ℕ × (ℕ → ℝ)) := {b | Function.update ω p.1 b∈E}
  have hA : MeasurableSet A := measurable_update ω hE
  unfold boxLaw
  apply Measure.measure_prod_null_of_ae_null hA
  apply ae_of_all
  intro n
  let B : Set (ℕ → ℝ) := {marks | Function.update ω p.1 (n,marks)∈E}
  have hB : MeasurableSet B := hA.preimage (by fun_prop)
  apply infinitePi_null_of_sections (fun _ : ℕ ↦ expMeasure 1) p.2 B hB
  intro marks
  let base := Function.update ω p.1 (n,marks)
  let y := faceLocation base
  let H := faceProfile T y 2 (y q) (faceRoot T y 2 (y q))
  let Z : Set ℝ := {z | (∀ j∈S,y j<z) ∧ ∃ u, (∀ j∈S,-y j<u) ∧
    faceProfileScore S y z u=1/2 ∧ faceProfile S y 2 z u=H}
  letI := boxLocationLaw_atomless (by norm_num : (0:ℝ)<1) p.1
  have hZ : boxLocationLaw 1 p.1 Z=0 :=
    faceProfile_tie_null S hS y 2 H (boxLocationLaw 1 p.1)
  have hnull : expMeasure 1 ((boxLocation 1 p.1) ⁻¹' Z)=0 :=
    Measure.preimage_null_of_map_null (measurable_boxLocation 1 p.1).aemeasurable hZ
  apply measure_mono_null _ hnull
  intro t ht
  let w := Function.update ω p.1 (n,Function.update marks p.2 t)
  have ht' : w∈E := ht
  obtain ⟨hp, hq, he⟩ := ht'
  have hloc (j : FaceIndex) (hj : j≠p) : faceLocation w j=y j :=
    faceLocation_replace_other ω p j n marks t (Ne.symm hj)
  have hlocp : faceLocation w p=boxLocation 1 p.1 t := by
    rcases p with ⟨j,i⟩
    simp [w,faceLocation,location,boxLocation]
  have hy (j : FaceIndex) (hj : j∈S) : y j<faceLocation w p := by
    have hj' : j∈faceBefore w p := hp.symm ▸ hj
    rw [← hloc j (fun h ↦ hpS (h ▸ hj))]
    exact (faceBefore_mem w p j).mp hj' |>.2.2
  have hs := faceRoot_spec S hS y (by norm_num : (0:ℝ)<2) hy
  have hrootp : facePoissonRoot w p=faceRoot S y 2 (faceLocation w p) := by
    unfold facePoissonRoot
    rw [hp]
    exact faceRoot_congr S 2 _ (fun j hj ↦ hloc j (fun h ↦ hpS (h ▸ hj)))
  have hvp : facePoissonValue w p=faceProfile S y 2 (faceLocation w p)
      (faceRoot S y 2 (faceLocation w p)) := by
    unfold facePoissonValue
    rw [hp,hrootp]
    exact faceProfile_congr S 2 _ _ (fun j hj ↦ hloc j (fun h ↦ hpS (h ▸ hj)))
  have hrootq : facePoissonRoot w q=faceRoot T y 2 (y q) := by
    unfold facePoissonRoot
    rw [hq,hloc q (Ne.symm hpq)]
    exact faceRoot_congr T 2 _ (fun j hj ↦ hloc j (fun h ↦ hpT (h ▸ hj)))
  have hvq : facePoissonValue w q=H := by
    unfold facePoissonValue
    rw [hq,hrootq,hloc q (Ne.symm hpq)]
    exact faceProfile_congr T 2 _ _ (fun j hj ↦ hloc j (fun h ↦ hpT (h ▸ hj)))
  rw [hvp,hvq] at he
  change boxLocation 1 p.1 t∈Z
  rw [← hlocp]
  exact ⟨hy,faceRoot S y 2 (faceLocation w p),hs.1,hs.2,he⟩

/-- All used candidates have distinct profile heights almost surely. -/
theorem facePoisson_values_distinct :
    ∀ᵐ ω ∂poissonLaw 1, ∀ p q : FaceIndex, p≠q → faceUsed ω p → faceUsed ω q →
      facePoissonValue ω p≠facePoissonValue ω q := by
  classical
  have hall : ∀ᵐ ω ∂poissonLaw 1, ∀ p q : FaceIndex, ∀ S T : Finset FaceIndex,
      p≠q → S.Nonempty → p∉S → p∉T →
      ¬(faceBefore ω p=S ∧ faceBefore ω q=T ∧ facePoissonValue ω p=facePoissonValue ω q) := by
    apply ae_all_iff.mpr
    intro p
    apply ae_all_iff.mpr
    intro q
    apply ae_all_iff.mpr
    intro S
    apply ae_all_iff.mpr
    intro T
    by_cases h : p≠q ∧ S.Nonempty ∧ p∉S ∧ p∉T
    · have h' := facePoisson_pair_tie_null p q h.1 S T h.2.1 h.2.2.1 h.2.2.2
      have ha : ∀ᵐ ω ∂poissonLaw 1,
          ¬(faceBefore ω p=S ∧ faceBefore ω q=T ∧ facePoissonValue ω p=facePoissonValue ω q) := by
        rw [ae_iff]
        simpa using h'
      exact ha.mono fun _ h' _ _ _ _ ↦ h'
    · exact ae_of_all _ fun _ h1 h2 h3 h4 ↦ (h ⟨h1,h2,h3,h4⟩).elim
  filter_upwards [hall,face_poisson_location_distinct,poisson_location_support (by norm_num : (0:ℝ)<1)] with ω hw hdistinct hs
  have hordered (p q : FaceIndex) (hpq : p≠q) (huq : faceUsed ω q)
      (hlt : faceLocation ω q<faceLocation ω p) : facePoissonValue ω p≠facePoissonValue ω q := by
    have hbox : q.1≤p.1 := by
      by_contra! hh
      have h' : (p.1:ℝ)+1≤(q.1:ℝ) := by exact_mod_cast hh
      have hp' := (hs p.1 p.2).2
      have hq' := (hs q.1 q.2).1
      change location 1 ω q.1 q.2<location 1 ω p.1 p.2 at hlt
      linarith
    have hqS := (faceBefore_mem ω p q).mpr ⟨hbox,huq,hlt⟩
    have hS : (faceBefore ω p).Nonempty := ⟨q,hqS⟩
    have hpS : p∉faceBefore ω p := fun h ↦ (lt_irrefl _) ((faceBefore_mem ω p p).mp h).2.2
    have hpT : p∉faceBefore ω q := fun h ↦ (not_lt_of_ge hlt.le) ((faceBefore_mem ω q p).mp h).2.2
    intro he
    exact hw p q _ _ hpq hS hpS hpT ⟨rfl,rfl,he⟩
  intro p q hpq hp hq
  rcases lt_or_gt_of_ne (hdistinct p q hpq) with h | h
  · exact Ne.symm (hordered q p (Ne.symm hpq) hp h)
  · exact hordered p q hpq hq h

/-- A quadratic one-sided logarithm bound, valid up to the infeasible
wall. It is enough for a uniform coercivity estimate without
approximating the maximizing upper shift. -/
theorem face_log_one_sub_bound {t : ℝ} (ht : 0≤t) (ht' : t<1) :
    Real.log (1-t)≤ -t-t^2/2 := by
  let f := fun x : ℝ ↦ Real.log (1-x)+x+x^2/2
  have hD (x : ℝ) (hx : x<1) : HasDerivAt f (-(1-x)⁻¹+1+x) x := by
    have h := (((hasDerivAt_const x (1:ℝ)).sub (hasDerivAt_id x)).log
      (sub_ne_zero.mpr hx.ne')).add (hasDerivAt_id x) |>.add ((hasDerivAt_pow 2 x).div_const 2)
    convert h using 1
    · rfl
    · simp [div_eq_mul_inv]
      ring
  have hmono : AntitoneOn f (Icc 0 t) := by
    apply antitoneOn_of_deriv_nonpos (convex_Icc _ _)
    · intro x hx
      exact (hD x (hx.2.trans_lt ht')).continuousAt.continuousWithinAt
    · intro x hx
      have h := (interior_subset hx : x∈Icc 0 t)
      exact (hD x (h.2.trans_lt ht')).differentiableAt.differentiableWithinAt
    · intro x hx
      have h := (interior_subset hx : x∈Icc 0 t)
      have hx' : x<1 := h.2.trans_lt ht'
      rw [(hD x hx').deriv]
      have he : -(1-x)⁻¹+1+x = -x^2/(1-x) := by field_simp; ring
      rw [he]
      exact div_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr (sq_nonneg x)) (sub_nonneg.mpr hx'.le)
  have h := hmono (show (0:ℝ)∈Icc 0 t from ⟨le_rfl,ht⟩) ⟨ht,le_rfl⟩ ht
  dsimp [f] at h
  simp at h
  linarith

theorem face_coercive_scalar {r : ℝ} (hr : -(1/100:ℝ)≤r) :
    (1-r)/2-(47/100:ℝ)/(1+r)-(6/100:ℝ)/(1+r)^2≤ -(1/200:ℝ) := by
  have hpos : 0<1+r := by linarith
  by_cases h1 : r≤1
  · have h : ((1-r)/2-(47/100:ℝ)/(1+r)-(6/100:ℝ)/(1+r)^2)*(1+r)^2≤
        -(1/200:ℝ)*(1+r)^2 := by
      field_simp [hpos.ne']
      nlinarith [mul_nonneg (sq_nonneg r) (show 0≤r+1/100 by linarith),
        sq_nonneg (r-1/20)]
    exact le_of_mul_le_mul_right h (sq_pos_of_pos hpos)
  · by_cases h2 : r≤2
    · have hp : (47/300:ℝ)≤(47/100:ℝ)/(1+r) := by
        apply (le_div_iff₀ hpos).mpr
        linarith
      have hq : 0≤(6/100:ℝ)/(1+r)^2 := by positivity
      linarith
    · have hp : 0≤(47/100:ℝ)/(1+r) := by positivity
      have hq : 0≤(6/100:ℝ)/(1+r)^2 := by positivity
      linarith

/-- Uniform linear negative envelope for a candidate with sufficiently
many earlier arrivals. The two moment lower bounds can be supplied
from the unit-rate count strong law. -/
theorem faceProfile_coercive {ι : Type*} (S : Finset ι) (y : ι → ℝ)
    {z u : ℝ} (hz : 0<z) (hu : -(z/100)≤u)
    (hy : ∀ j∈S,y j<z) (hf : ∀ j∈S,0<u+y j)
    (hA : (47/100:ℝ)*z^2≤(∑ j ∈ S, (z-y j)))
    (hB : (12/100:ℝ)*z^3≤(∑ j ∈ S, (z-y j)^2)) :
    faceProfile S y 2 z u≤ -z/200 := by
  have hden : 0<u+z := by linarith
  have ht (j : ι) (hj : j∈S) :
      Real.log ((u+y j)/(u+z))≤ -(z-y j)/(u+z)-((z-y j)/(u+z))^2/2 := by
    have h0 : 0≤(z-y j)/(u+z) := div_nonneg (sub_nonneg.mpr (hy j hj).le) hden.le
    have h1 : (z-y j)/(u+z)<1 := (div_lt_one₀ hden).mpr (by linarith [hf j hj])
    have hh := face_log_one_sub_bound h0 h1
    rw [show 1-(z-y j)/(u+z)=(u+y j)/(u+z) by field_simp; ring] at hh
    simpa only [neg_div] using hh
  have hs := Finset.sum_le_sum ht
  simp_rw [div_pow,Finset.sum_sub_distrib,← Finset.sum_div,Finset.sum_neg_distrib] at hs
  have h1 := div_le_div_of_nonneg_right hA hden.le
  have h2 := div_le_div_of_nonneg_right hB (sq_nonneg (u+z))
  have hp : faceProfile S y 2 z u≤(z-u)/2-
      ((47/100:ℝ)*z^2)/(u+z)-((6/100:ℝ)*z^3)/(u+z)^2 := by
    unfold faceProfile
    rw [neg_div] at hs
    generalize hL : (∑ j∈S,Real.log ((u+y j)/(u+z))) = L at hs ⊢
    generalize hA' : (∑ j∈S,(z-y j)) = A at hs h1
    generalize hB' : (∑ j∈S,(z-y j)^2) = B at hs h2
    ring_nf at hs h1 h2 ⊢
    linarith only [hs,h1,h2]
  have hr : -(1/100:ℝ)≤u/z := (le_div_iff₀ hz).mpr (by linarith)
  have hc := mul_le_mul_of_nonneg_left (face_coercive_scalar hr) hz.le
  apply hp.trans
  have he : 1+u/z=(u+z)/z := by field_simp; ring
  rw [he] at hc
  rw [show z*((1-u/z)/2-(47/100:ℝ)/((u+z)/z)-(6/100:ℝ)/((u+z)/z)^2)=
      (z-u)/2-((47/100:ℝ)*z^2)/(u+z)-((6/100:ℝ)*z^3)/(u+z)^2 by field_simp] at hc
  convert hc using 1 <;> ring

@[expose] noncomputable def facePrefix (ω : PoissonSpace) (M : ℕ) : Finset FaceIndex := by
  classical
  exact (Finset.range M).biUnion (fun j ↦ (Finset.range (ω j).1).image (fun i ↦ (j,i)))

theorem facePrefix_mem (ω : PoissonSpace) (M : ℕ) (q : FaceIndex) :
    q∈facePrefix ω M ↔ q.1<M ∧ faceUsed ω q := by
  classical
  unfold facePrefix faceUsed
  simp only [Finset.mem_biUnion,Finset.mem_range,Finset.mem_image]
  constructor
  · rintro ⟨j,hj,i,hi,rfl⟩
    exact ⟨hj,hi⟩
  · rintro ⟨hj,hi⟩
    exact ⟨q.1,hj,q.2,hi,rfl⟩

theorem facePrefix_sum (ω : PoissonSpace) (M : ℕ) (f : FaceIndex → ℝ) :
    (∑ q∈facePrefix ω M,f q)=∑ j∈Finset.range M,∑ i∈Finset.range (ω j).1,f (j,i) := by
  classical
  unfold facePrefix
  rw [Finset.sum_biUnion]
  · apply Finset.sum_congr rfl
    intro j _
    rw [Finset.sum_image]
    exact fun i _ k _ h ↦ congrArg Prod.snd h
  · intro j _ k _ hne
    apply Finset.disjoint_left.mpr
    intro p hp hq
    obtain ⟨i,_,rfl⟩ := Finset.mem_image.mp hp
    obtain ⟨l,_,he⟩ := Finset.mem_image.mp hq
    exact hne (congrArg Prod.fst he).symm

theorem facePrefix_subset_before (ω : PoissonSpace) (p : FaceIndex) (M : ℕ)
    (hs : ∀ j i : ℕ,(j:ℝ)<location 1 ω j i ∧ location 1 ω j i<(j:ℝ)+1)
    (hM : (M:ℝ)≤faceLocation ω p) :
    facePrefix ω M⊆faceBefore ω p := by
  intro q hq
  have hq' := (facePrefix_mem ω M q).mp hq
  have hqM : (q.1:ℝ)+1≤(M:ℝ) := by exact_mod_cast hq'.1
  have hp := (hs p.1 p.2).2
  have hqp : q.1≤p.1 := by
    by_contra! h
    have hh : (p.1:ℝ)+1≤(q.1:ℝ) := by exact_mod_cast h
    change (M:ℝ)≤location 1 ω p.1 p.2 at hM
    linarith
  exact (faceBefore_mem ω p q).mpr ⟨hqp,hq'.2,
    (hs q.1 q.2).2.trans_le (hqM.trans hM)⟩

/-- Summation by parts for the integrated count function, in real
arithmetic (so no truncated natural subtraction enters). -/
theorem face_weighted_count_sum (N : ℕ → ℝ) (M : ℕ) :
    (∑ j∈Finset.range M,((M:ℝ)-(j:ℝ)-1)*N j)=
      ∑ k∈Finset.range M,∑ j∈Finset.range k,N j := by
  induction M with
  | zero => simp
  | succ M ih =>
    rw [Finset.sum_range_succ,Finset.sum_range_succ]
    simp only [Nat.cast_succ]
    have he : ∑ j∈Finset.range M,((M:ℝ)+1-(j:ℝ)-1)*N j =
        ∑ j∈Finset.range M,(((M:ℝ)-(j:ℝ)-1)*N j+N j) := by
      apply Finset.sum_congr rfl
      intro j _
      ring
    rw [he,Finset.sum_add_distrib,ih]
    ring

theorem face_sum_nat_real (M : ℕ) :
    (∑ j∈Finset.range M,(j:ℝ))=(M:ℝ)*((M:ℝ)-1)/2 := by
  induction M with
  | zero => simp
  | succ M ih =>
    rw [Finset.sum_range_succ,ih,Nat.cast_succ]
    ring

/-- Deterministic first-moment bound obtained from all sufficiently
large integer-box count lower bounds. -/
theorem facePoisson_first_moment_lower (ω : PoissonSpace) (p : FaceIndex)
    (hs : ∀ j i : ℕ,(j:ℝ)<location 1 ω j i ∧ location 1 ω j i<(j:ℝ)+1)
    (N : ℕ) (hcount : ∀ k≥N, (99/100:ℝ)*(k:ℝ)≤∑ j∈Finset.range k,((ω j).1:ℝ))
    (hz : 1000*((N:ℝ)+1)≤faceLocation ω p) :
    (47/100:ℝ)*(faceLocation ω p)^2≤(∑ j∈faceBefore ω p, (faceLocation ω p-faceLocation ω j)) := by
  classical
  let z := faceLocation ω p
  change 1000*((N:ℝ)+1)≤z at hz
  let M := ⌊z⌋₊
  have hz₀ : 0≤z := by linarith
  have hM := Nat.floor_le hz₀
  have hM' := Nat.lt_floor_add_one z
  change (M:ℝ)≤z at hM
  change z<(M:ℝ)+1 at hM'
  have hsub := facePrefix_subset_before ω p M hs hM
  have hs₁ : (∑ j∈facePrefix ω M, (z-faceLocation ω j))≤
      ∑ j∈faceBefore ω p, (z-faceLocation ω j) :=
    Finset.sum_le_sum_of_subset_of_nonneg hsub (fun j hj _ ↦
      sub_nonneg.mpr (show faceLocation ω j≤z from ((faceBefore_mem ω p j).mp hj).2.2.le))
  have hs₂ : (∑ j∈Finset.range M,((M:ℝ)-(j:ℝ)-1)*((ω j).1:ℝ))≤
      ∑ j∈facePrefix ω M, (z-faceLocation ω j) := by
    rw [facePrefix_sum ω M (fun q ↦ z-faceLocation ω q)]
    apply Finset.sum_le_sum
    intro j hj
    calc
      _ = ∑ i∈Finset.range (ω j).1,((M:ℝ)-(j:ℝ)-1) := by
        rw [Finset.sum_const,Finset.card_range,nsmul_eq_mul]
        ring
      _ ≤ _ := Finset.sum_le_sum fun i _ ↦ by
        have h := (hs j i).2
        change (M:ℝ)-(j:ℝ)-1≤z-location 1 ω j i
        linarith
  have hs₃ : (99/100:ℝ)*((M:ℝ)*((M:ℝ)-1)/2-(M:ℝ)*(N:ℝ))≤
      ∑ k∈Finset.range M,∑ j∈Finset.range k,((ω j).1:ℝ) := by
    have h (k : ℕ) : (99/100:ℝ)*((k:ℝ)-(N:ℝ))≤∑ j∈Finset.range k,((ω j).1:ℝ) := by
      by_cases hk : N≤k
      · have hh := hcount k hk
        linarith [Nat.cast_nonneg (α:=ℝ) N]
      · exact (mul_nonpos_of_nonneg_of_nonpos (by norm_num) (sub_nonpos.mpr (by exact_mod_cast (le_of_not_ge hk)))).trans
          (Finset.sum_nonneg fun j _ ↦ Nat.cast_nonneg _)
    have hh := Finset.sum_le_sum (s:=Finset.range M) (fun k _ ↦ h k)
    rw [← Finset.mul_sum,Finset.sum_sub_distrib,face_sum_nat_real,Finset.sum_const,
      Finset.card_range,nsmul_eq_mul] at hh
    exact hh
  rw [face_weighted_count_sum] at hs₂
  have hb : (47/100:ℝ)*z^2≤(99/100:ℝ)*((M:ℝ)*((M:ℝ)-1)/2-(M:ℝ)*(N:ℝ)) := by
    have hzpos : 0≤z := hz₀
    have hMpos : 0≤(M:ℝ) := Nat.cast_nonneg _
    have hMlo : (99/100:ℝ)*z≤(M:ℝ) := by linarith
    have hN : (N:ℝ)+1≤z/1000 := by linarith
    have hh := mul_le_mul hMlo hMlo (by positivity) hMpos
    have hh' := mul_le_mul hM hN (by positivity) hzpos
    nlinarith only [hh,hh',mul_nonneg hMpos (by norm_num : 0≤(1/2:ℝ))]
  exact hb.trans (hs₃.trans (hs₂.trans hs₁))

theorem facePoisson_second_moment_lower (ω : PoissonSpace) (p : FaceIndex)
    (hs : ∀ j i : ℕ,(j:ℝ)<location 1 ω j i ∧ location 1 ω j i<(j:ℝ)+1)
    (N : ℕ) (hcount : ∀ k≥N, (99/100:ℝ)*(k:ℝ)≤∑ j∈Finset.range k,((ω j).1:ℝ))
    (hz : 1000*((N:ℝ)+1)≤faceLocation ω p) :
    (12/100:ℝ)*(faceLocation ω p)^3≤∑ j∈faceBefore ω p,(faceLocation ω p-faceLocation ω j)^2 := by
  classical
  let z := faceLocation ω p
  change 1000*((N:ℝ)+1)≤z at hz
  let M := ⌊z/2⌋₊
  have hz₀ : 0≤z := by linarith
  have hM := Nat.floor_le (show 0≤z/2 by positivity)
  have hM' := Nat.lt_floor_add_one (z/2)
  change (M:ℝ)≤z/2 at hM
  change z/2<(M:ℝ)+1 at hM'
  have hsub := facePrefix_subset_before ω p M hs (by linarith)
  have hs₁ : (∑ j∈facePrefix ω M,(z-faceLocation ω j)^2)≤
      ∑ j∈faceBefore ω p,(z-faceLocation ω j)^2 :=
    Finset.sum_le_sum_of_subset_of_nonneg hsub (fun j _ _ ↦ sq_nonneg _)
  have hs₂ : (∑ j∈Finset.range M,((ω j).1:ℝ))* (z/2)^2 ≤
      ∑ j∈facePrefix ω M,(z-faceLocation ω j)^2 := by
    rw [facePrefix_sum ω M (fun q ↦ (z-faceLocation ω q)^2),Finset.sum_mul]
    apply Finset.sum_le_sum
    intro j hj
    calc
      _ = ∑ i∈Finset.range (ω j).1,(z/2)^2 := by
        rw [Finset.sum_const,Finset.card_range,nsmul_eq_mul]
      _ ≤ _ := Finset.sum_le_sum fun i _ ↦ by
        have h := (hs j i).2
        have hjM : (j:ℝ)+1≤(M:ℝ) := by exact_mod_cast (Finset.mem_range.mp hj)
        have hgap : z/2≤z-faceLocation ω (j,i) := by
          change location 1 ω j i< (j:ℝ)+1 at h
          change z/2≤z-location 1 ω j i
          linarith
        exact pow_le_pow_left₀ (by positivity) hgap 2
  have hMN : N≤M := by exact_mod_cast (show (N:ℝ)≤(M:ℝ) by linarith)
  have hcount' := hcount M hMN
  have hMlo : (49/100:ℝ)*z≤(M:ℝ) := by linarith
  have hh : (48/100:ℝ)*z≤∑ j∈Finset.range M,((ω j).1:ℝ) := by linarith
  have hhh := mul_le_mul_of_nonneg_right hh (sq_nonneg (z/2))
  have he : (48/100:ℝ)*z*(z/2)^2=(12/100:ℝ)*z^3 := by ring
  rw [he] at hhh
  exact hhh.trans (hs₂.trans hs₁)

/-- Every path with the count strong law has at least one used mark. -/
theorem facePoisson_used_nonempty :
    ∀ᵐ ω ∂poissonLaw 1, ∃ p : FaceIndex,faceUsed ω p := by
  filter_upwards [face_poisson_count_slln] with ω hω
  have h := hω.eventually (Ioi_mem_nhds (by norm_num : (1/2:ℝ)<1))
  obtain ⟨n,hn,hn'⟩ := ((eventually_gt_atTop (0:ℕ)).and h).exists
  have hpos : 0<∑ j∈Finset.range n,((ω j).1:ℝ) := by
    have hp : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    have hh := (lt_div_iff₀ hp).mp hn'
    linarith
  by_contra! h
  have hzero (j : ℕ) : (ω j).1=0 := by
    have hh := h (j,0)
    change ¬0<(ω j).1 at hh
    omega
  simp [hzero] at hpos

/-- The profile heights have a uniform negative linear upper bound in
the location, on almost every path beyond a random finite cutoff. -/
theorem facePoisson_coercivity :
    ∀ᵐ ω ∂poissonLaw 1, ∃ C : ℝ, ∀ p : FaceIndex,
      C≤faceLocation ω p → facePoissonValue ω p≤ -faceLocation ω p/200 := by
  filter_upwards [face_poisson_count_slln,facePoisson_used_nonempty,
    poisson_location_support (by norm_num : (0:ℝ)<1)] with ω hcount hnon hs
  obtain ⟨q,hq⟩ := hnon
  have he := hcount.eventually (Ioi_mem_nhds (by norm_num : (99/100:ℝ)<1))
  obtain ⟨N,hN⟩ := eventually_atTop.mp (he.and (eventually_gt_atTop (0:ℕ)))
  have hcount' (k : ℕ) (hk : N≤k) :
      (99/100:ℝ)*(k:ℝ)≤∑ j∈Finset.range k,((ω j).1:ℝ) :=
    (lt_div_iff₀ (Nat.cast_pos.mpr (hN k hk).2)).mp (hN k hk).1 |>.le
  let C := max (1000*((N:ℝ)+1)) (100*faceLocation ω q+1)
  refine ⟨C,?_⟩
  intro p hp
  let z := faceLocation ω p
  have hz : 0<z := by
    have h := (hs p.1 p.2).1
    change (p.1:ℝ)<z at h
    exact (Nat.cast_nonneg _).trans_lt h
  have hC : 1000*((N:ℝ)+1)≤z := (le_max_left _ _).trans hp
  have hyq : 0<faceLocation ω q := (Nat.cast_nonneg q.1).trans_lt (hs q.1 q.2).1
  have hqz : faceLocation ω q<z := by
    have h := (le_max_right (1000*((N:ℝ)+1)) (100*faceLocation ω q+1)).trans hp
    linarith
  have hqbox : q.1≤p.1 := by
    by_contra! h
    have h' : (p.1:ℝ)+1≤(q.1:ℝ) := by exact_mod_cast h
    have hh := (hs p.1 p.2).2
    have hh' := (hs q.1 q.2).1
    change location 1 ω q.1 q.2<location 1 ω p.1 p.2 at hqz
    linarith
  have hqS := (faceBefore_mem ω p q).mpr ⟨hqbox,hq,hqz⟩
  have hS : (faceBefore ω p).Nonempty := ⟨q,hqS⟩
  have hy (j : FaceIndex) (hj : j∈faceBefore ω p) : faceLocation ω j<z :=
    (faceBefore_mem ω p j).mp hj |>.2.2
  have hroot := faceRoot_spec (faceBefore ω p) hS (faceLocation ω) (by norm_num : (0:ℝ)<2) hy
  have hu : -(z/100)≤facePoissonRoot ω p := by
    have h := (le_max_right (1000*((N:ℝ)+1)) (100*faceLocation ω q+1)).trans hp
    have h' := hroot.1 q hqS
    change -faceLocation ω q<facePoissonRoot ω p at h'
    linarith
  have hf (j : FaceIndex) (hj : j∈faceBefore ω p) : 0<facePoissonRoot ω p+faceLocation ω j := by
    have h := hroot.1 j hj
    change -faceLocation ω j<facePoissonRoot ω p at h
    linarith
  unfold facePoissonValue
  exact faceProfile_coercive (faceBefore ω p) (faceLocation ω) hz hu hy hf
    (facePoisson_first_moment_lower ω p hs N hcount' hC)
    (facePoisson_second_moment_lower ω p hs N hcount' hC)

/-- The actual Poisson profile-height coercivity: all used candidates
outside some finite prefix are below any prescribed height. -/
theorem facePoisson_heights_atBot :
    ∀ᵐ ω ∂poissonLaw 1, ∀ R : ℝ, ∃ M : ℕ, ∀ p : FaceIndex,
      M≤p.1 → facePoissonValue ω p<R := by
  filter_upwards [facePoisson_coercivity,
    poisson_location_support (by norm_num : (0:ℝ)<1)] with ω hω hs
  obtain ⟨C,hC⟩ := hω
  intro R
  obtain ⟨M,hM⟩ := exists_nat_gt (max C (-200*R))
  refine ⟨M,?_⟩
  intro p hp
  have hp' : (M:ℝ)≤(p.1:ℝ) := by exact_mod_cast hp
  have hz : (p.1:ℝ)<faceLocation ω p := (hs p.1 p.2).1
  have h := hC p (by linarith [le_max_left C (-200*R)])
  linarith [le_max_right C (-200*R)]

@[expose] def facePoissonWins (ω : PoissonSpace) (p : FaceIndex) : Prop :=
  faceUsed ω p ∧ ∀ q : FaceIndex, faceUsed ω q → q≠p →
    facePoissonValue ω q<facePoissonValue ω p

theorem facePoisson_winner_exists :
    ∀ᵐ ω ∂poissonLaw 1, ∃! p : FaceIndex,facePoissonWins ω p := by
  classical
  filter_upwards [facePoisson_used_nonempty,facePoisson_heights_atBot,facePoisson_values_distinct] with ω hpos ht hd
  obtain ⟨q,hq⟩ := hpos
  obtain ⟨M,hM⟩ := ht (facePoissonValue ω q)
  let N := max M (q.1+1)
  have hqN : q.1<N := lt_of_lt_of_le (Nat.lt_succ_self _) (le_max_right _ _)
  have hqmem : q∈facePrefix ω N := (facePrefix_mem ω N q).mpr ⟨hqN,hq⟩
  obtain ⟨p,hp,hpm⟩ := Finset.exists_max_image (facePrefix ω N) (facePoissonValue ω) ⟨q,hqmem⟩
  have hpused := (facePrefix_mem ω N p).mp hp |>.2
  have hmax (r : FaceIndex) (hr : faceUsed ω r) : facePoissonValue ω r≤facePoissonValue ω p := by
    by_cases hrN : r.1<N
    · exact hpm r ((facePrefix_mem ω N r).mpr ⟨hrN,hr⟩)
    · have hrM : M≤r.1 := (le_max_left _ _).trans (le_of_not_gt hrN)
      exact (hM r hrM).le.trans (hpm q hqmem)
  have hw : facePoissonWins ω p := ⟨hpused,fun r hr hne ↦
    lt_of_le_of_ne (hmax r hr) (hd r p hne hr hpused)⟩
  refine ⟨p,hw,?_⟩
  intro r hr
  by_contra h
  exact (not_lt_of_ge (hmax r hr.1)) (hr.2 p hpused (Ne.symm h))

theorem facePoissonWins_measurable (p : FaceIndex) :
    MeasurableSet {ω | facePoissonWins ω p} := by
  classical
  have he : {ω | facePoissonWins ω p} =
      {ω | faceUsed ω p} ∩ ⋂ q : FaceIndex,
        {ω | ¬faceUsed ω q}∪{ω | q=p}∪{ω | facePoissonValue ω q<facePoissonValue ω p} := by
    ext ω
    simp only [facePoissonWins,mem_ofPred_eq,mem_inter_iff,mem_iInter,mem_union]
    constructor
    · rintro ⟨hp,h⟩
      refine ⟨hp,fun q ↦ ?_⟩
      by_cases hq : faceUsed ω q
      · by_cases he : q=p
        · exact Or.inl (Or.inr he)
        · exact Or.inr (h q hq he)
      · exact Or.inl (Or.inl hq)
    · rintro ⟨hp,h⟩
      refine ⟨hp,fun q hq he ↦ ?_⟩
      rcases h q with (hh | hh) | hh
      · exact (hh hq).elim
      · exact (he hh).elim
      · exact hh
  rw [he]
  apply MeasurableSet.inter
  · exact measurableSet_lt measurable_const (measurable_fst.comp (measurable_pi_apply p.1))
  · apply MeasurableSet.iInter
    intro q
    exact ((measurableSet_lt measurable_const
      (measurable_fst.comp (measurable_pi_apply q.1))).compl.union
      (MeasurableSet.const _)).union
      (measurableSet_lt (facePoissonValue_measurable q) (facePoissonValue_measurable p))

@[expose] noncomputable def facePoissonWinner (ω : PoissonSpace) : FaceIndex := by
  classical
  exact if h : ∃! p,facePoissonWins ω p then Classical.choose h.exists else (0,0)

theorem facePoissonWinner_spec :
    ∀ᵐ ω ∂poissonLaw 1, facePoissonWins ω (facePoissonWinner ω) := by
  filter_upwards [facePoisson_winner_exists] with ω hw
  unfold facePoissonWinner
  rw [dif_pos hw]
  exact Classical.choose_spec hw.exists

theorem facePoissonWinner_measurable : Measurable facePoissonWinner := by
  classical
  have hgood : MeasurableSet {ω | ∃! p,facePoissonWins ω p} := by
    have he : {ω | ∃! p,facePoissonWins ω p} =
        ⋃ p : FaceIndex,{ω | facePoissonWins ω p} ∩
          ⋂ q : FaceIndex, {ω | ¬facePoissonWins ω q} ∪ {ω | q=p} := by
      ext ω
      simp only [mem_ofPred_eq,mem_iUnion,mem_inter_iff,mem_iInter,mem_union]
      constructor
      · rintro ⟨p,hp,hu⟩
        refine ⟨p,hp,fun q ↦ ?_⟩
        by_cases hq : facePoissonWins ω q
        · exact Or.inr (hu q hq)
        · exact Or.inl hq
      · rintro ⟨p,hp,hu⟩
        exact ⟨p,hp,fun q hq ↦ (hu q).resolve_left (not_not.mpr hq)⟩
    rw [he]
    exact MeasurableSet.iUnion fun p ↦ (facePoissonWins_measurable p).inter
      (MeasurableSet.iInter fun q ↦ (facePoissonWins_measurable q).compl.union (MeasurableSet.const _))
  apply measurable_to_countable'
  intro p
  have he : facePoissonWinner ⁻¹' {p} =
      ({ω | ∃! q,facePoissonWins ω q}∩{ω | facePoissonWins ω p}) ∪
        ({ω | ∃! q,facePoissonWins ω q}ᶜ∩{ω | (0,0)=p}) := by
    ext ω
    by_cases h : ∃! q,facePoissonWins ω q
    · obtain ⟨q,hq,huniq⟩ := h
      have hwin : facePoissonWins ω (facePoissonWinner ω) := by
        unfold facePoissonWinner
        rw [dif_pos ⟨q,hq,huniq⟩]
        exact Classical.choose_spec (show ∃ q,facePoissonWins ω q from ⟨q,hq⟩)
      simp only [mem_preimage,mem_singleton_iff,mem_union,mem_inter_iff,mem_ofPred_eq,
        mem_compl_iff,ExistsUnique.intro q hq huniq,true_and,not_true_eq_false,false_and,or_false]
      constructor
      · intro he
        rwa [he] at hwin
      · intro hp
        exact (huniq _ hwin).trans (huniq _ hp).symm
    · simp [facePoissonWinner,h]
  rw [he]
  exact (hgood.inter (facePoissonWins_measurable p)).union (hgood.compl.inter (MeasurableSet.const _))

@[expose] noncomputable def facePoissonArgmax (ω : PoissonSpace) : ℝ × ℝ :=
  (facePoissonRoot ω (facePoissonWinner ω),-faceLocation ω (facePoissonWinner ω))

theorem facePoissonArgmax_measurable : Measurable facePoissonArgmax := by
  classical
  have hroot : Measurable (fun ω ↦ facePoissonRoot ω (facePoissonWinner ω)) := by
    apply measurable_of_Ioi
    intro t
    rw [show (fun ω ↦ facePoissonRoot ω (facePoissonWinner ω)) ⁻¹' Ioi t =
      ⋃ p : FaceIndex, facePoissonWinner ⁻¹' {p}∩(fun ω ↦ facePoissonRoot ω p) ⁻¹' Ioi t by
      ext ω; simp]
    exact MeasurableSet.iUnion fun p ↦
      (facePoissonWinner_measurable (measurableSet_singleton p)).inter
        (facePoissonRoot_measurable p measurableSet_Ioi)
  have hloc : Measurable (fun ω ↦ faceLocation ω (facePoissonWinner ω)) := by
    apply measurable_of_Ioi
    intro t
    rw [show (fun ω ↦ faceLocation ω (facePoissonWinner ω)) ⁻¹' Ioi t =
      ⋃ p : FaceIndex, facePoissonWinner ⁻¹' {p}∩(fun ω ↦ faceLocation ω p) ⁻¹' Ioi t by
      ext ω; simp]
    exact MeasurableSet.iUnion fun p ↦
      (facePoissonWinner_measurable (measurableSet_singleton p)).inter
        (faceLocation_measurable p measurableSet_Ioi)
  exact hroot.prodMk hloc.neg

@[expose] noncomputable def facePoissonArgmaxLaw (d : ℝ) : Measure (ℝ × ℝ) :=
  (poissonLaw 1).map (fun ω ↦ ((d/2)*(facePoissonArgmax ω).1,(d/2)*(facePoissonArgmax ω).2))

theorem facePoissonArgmaxLaw_probability (d : ℝ) : IsProbabilityMeasure (facePoissonArgmaxLaw d) := by
  letI := poissonLaw_probability 1
  unfold facePoissonArgmaxLaw
  apply (Measure.isProbabilityMeasure_map_iff ?_).mpr inferInstance
  exact ((facePoissonArgmax_measurable.fst.const_mul _).prodMk
    (facePoissonArgmax_measurable.snd.const_mul _)).aemeasurable

/-- Finite window strict winner, with an explicit empty-window fallback. -/
@[expose] def faceWindowWins (ω : PoissonSpace) (M : ℕ) (p : FaceIndex) : Prop :=
  p∈facePrefix ω M ∧ ∀ q∈facePrefix ω M, q≠p → facePoissonValue ω q<facePoissonValue ω p

theorem faceWindowWins_measurable (M : ℕ) (p : FaceIndex) :
    MeasurableSet {ω | faceWindowWins ω M p} := by
  classical
  have hmem (q : FaceIndex) : MeasurableSet {ω | q∈facePrefix ω M} := by
    rw [show {ω | q∈facePrefix ω M}={ω | q.1<M}∩{ω | faceUsed ω q} by ext ω; simp [facePrefix_mem]]
    exact (MeasurableSet.const _).inter
      (measurableSet_lt measurable_const (measurable_fst.comp (measurable_pi_apply q.1)))
  have he : {ω | faceWindowWins ω M p} =
      {ω | p∈facePrefix ω M} ∩ ⋂ q : FaceIndex,
        {ω | q∈facePrefix ω M}ᶜ∪{ω | q=p}∪{ω | facePoissonValue ω q<facePoissonValue ω p} := by
    ext ω
    simp only [faceWindowWins,mem_ofPred_eq,mem_inter_iff,mem_iInter,mem_union,mem_compl_iff]
    constructor
    · rintro ⟨hp,h⟩
      refine ⟨hp, fun q ↦ ?_⟩
      by_cases hq : q∈facePrefix ω M
      · by_cases he : q=p
        · exact Or.inl (Or.inr he)
        · exact Or.inr (h q hq he)
      · exact Or.inl (Or.inl hq)
    · rintro ⟨hp,h⟩
      refine ⟨hp,fun q hq he ↦ ?_⟩
      rcases h q with (hh | hh) | hh
      · exact (hh hq).elim
      · exact (he hh).elim
      · exact hh
  rw [he]
  exact (hmem p).inter (MeasurableSet.iInter fun q ↦
    ((hmem q).compl.union (MeasurableSet.const _)).union
      (measurableSet_lt (facePoissonValue_measurable q) (facePoissonValue_measurable p)))

@[expose] noncomputable def faceWindowWinner (ω : PoissonSpace) (M : ℕ) : FaceIndex := by
  classical
  exact if h : ∃! p,faceWindowWins ω M p then Classical.choose h.exists else (0,0)

theorem faceWindowWinner_eq_of_wins {ω : PoissonSpace} {M : ℕ} {p : FaceIndex}
    (hw : faceWindowWins ω M p) : faceWindowWinner ω M=p := by
  classical
  have hu (q : FaceIndex) (hq : faceWindowWins ω M q) : q=p := by
    by_contra h
    exact (not_lt_of_ge (hq.2 p hw.1 (Ne.symm h)).le) (hw.2 q hq.1 h)
  have hh : ∃! q,faceWindowWins ω M q := ⟨p,hw,hu⟩
  unfold faceWindowWinner
  rw [dif_pos hh]
  exact hu _ (Classical.choose_spec hh.exists)

theorem faceWindowWinner_measurable (M : ℕ) : Measurable (fun ω ↦ faceWindowWinner ω M) := by
  classical
  have hgood : MeasurableSet {ω | ∃ p,faceWindowWins ω M p} := by
    rw [show {ω | ∃ p,faceWindowWins ω M p}=⋃ p : FaceIndex,{ω | faceWindowWins ω M p} by ext ω; simp]
    exact MeasurableSet.iUnion fun p ↦ faceWindowWins_measurable M p
  apply measurable_to_countable'
  intro p
  have he : (fun ω ↦ faceWindowWinner ω M) ⁻¹' {p} =
      {ω | faceWindowWins ω M p} ∪
        ({ω | ∃ q,faceWindowWins ω M q}ᶜ∩{ω | (0,0)=p}) := by
    ext ω
    by_cases h : ∃ q,faceWindowWins ω M q
    · obtain ⟨q,hq⟩ := h
      have h' : ∃ k,faceWindowWins ω M k := ⟨q,hq⟩
      have hwin := faceWindowWinner_eq_of_wins hq
      simp only [mem_preimage,mem_singleton_iff,mem_union,mem_inter_iff,mem_ofPred_eq,
        mem_compl_iff,h',not_true_eq_false,false_and,or_false,hwin]
      constructor
      · intro he
        rwa [← he]
      · intro hp
        exact hwin.symm.trans (faceWindowWinner_eq_of_wins hp)
    · have hh : ¬∃! q,faceWindowWins ω M q := fun h' ↦ h h'.exists
      simp only [faceWindowWinner,dif_neg hh,mem_preimage,mem_singleton_iff,mem_union,mem_inter_iff,mem_ofPred_eq,mem_compl_iff,h,not_false_eq_true,true_and,show ¬faceWindowWins ω M p from fun hp ↦ h ⟨p,hp⟩,false_or]
  rw [he]
  exact (faceWindowWins_measurable M p).union (hgood.compl.inter (MeasurableSet.const _))

/-- On almost every Poisson path the finite-prefix winner eventually
is exactly the unrestricted winner. This removes window truncation
for the atom event as well as for the reported coordinates. -/
theorem faceWindowWinner_eventually_eq :
    ∀ᵐ ω ∂poissonLaw 1, ∀ᶠ M in atTop,faceWindowWinner ω M=facePoissonWinner ω := by
  filter_upwards [facePoissonWinner_spec] with ω hw
  filter_upwards [eventually_gt_atTop (facePoissonWinner ω).1] with M hM
  apply faceWindowWinner_eq_of_wins
  exact ⟨(facePrefix_mem ω M _).mpr ⟨hM,hw.1⟩,
    fun q hq hne ↦ hw.2 q ((facePrefix_mem ω M q).mp hq).2 hne⟩

theorem faceWindowWinner_error :
    Tendsto (fun M ↦ poissonLaw 1 {ω | faceWindowWinner ω M≠facePoissonWinner ω})
      atTop (𝓝 0) := by
  letI := poissonLaw_probability 1
  have h := tendsto_measure_compl_of_ae_eventually
    (G := fun M ↦ {ω | faceWindowWinner ω M=facePoissonWinner ω})
    (fun M ↦ measurableSet_eq_fun (faceWindowWinner_measurable M) facePoissonWinner_measurable)
    faceWindowWinner_eventually_eq
  exact h

@[expose] noncomputable def facePoissonAtom (ω : PoissonSpace) : Prop :=
  faceBefore ω (facePoissonWinner ω)=∅

theorem facePoissonAtom_measurable : MeasurableSet {ω | facePoissonAtom ω} := by
  classical
  have he : {ω | facePoissonAtom ω} =
    ⋃ p : FaceIndex, facePoissonWinner ⁻¹' {p}∩{ω | faceBefore ω p=∅} := by
    ext ω
    simp [facePoissonAtom,Finset.not_nonempty_iff_eq_empty]
  rw [he]
  exact MeasurableSet.iUnion fun p ↦
    (facePoissonWinner_measurable (measurableSet_singleton p)).inter
      (faceBefore_eq_measurable p ∅)

@[expose] noncomputable def facePoissonAtomProbability : ℝ :=
  (poissonLaw 1).real {ω | facePoissonAtom ω}

end Asymptotics.Endpoint.Triang

end
