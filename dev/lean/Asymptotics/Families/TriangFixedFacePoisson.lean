module

public import Asymptotics.Families.TriangHeldFaceLeftRates
import all Asymptotics.Families.TriangHeldFaceLeftRates
import all Asymptotics.Endpoint.TriangFacePoisson
import all Asymptotics.Endpoint.TriangFaceArgmax
import all Asymptotics.Endpoint.PowerBeta
import all Asymptotics.Edge.Poisson
public import UnivariateML.Family.J6Triangular
import all UnivariateML.Family.J6Triangular

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal BigOperators
namespace Asymptotics.Endpoint.Triang

/-- The Poisson profile with the upper endpoint held at the truth. -/
noncomputable def fixedFacePoissonValue (ω : PoissonSpace) (p : FaceIndex) :=
  faceProfile (faceBefore ω p) (faceLocation ω) 2 (faceLocation ω p) 0

theorem fixedFaceProfile_tie_null {ι : Type*} (S : Finset ι) (hS : S.Nonempty)
    (y : ι → ℝ) (d H : ℝ) (ν : Measure ℝ) [NullSingletonClass ν] :
    ν {z | (∀ j∈S,y j<z ∧ 0<y j) ∧ faceProfile S y d z 0=H}=0 := by
  classical
  let T := {z | (∀ j∈S,y j<z ∧ 0<y j) ∧ faceProfile S y d z 0=H}
  have hbad {z₁ z₂ z₃ : ℝ} (h₁ : z₁∈T) (h₂ : z₂∈T) (h₃ : z₃∈T)
      (h12 : z₁<z₂) (h23 : z₂<z₃) : False := by
    obtain ⟨hy,hH₁⟩ := h₁
    obtain ⟨_,hH₂⟩ := h₂
    obtain ⟨_,hH₃⟩ := h₃
    let p := (z₃-z₂)/(z₃-z₁)
    let q := (z₂-z₁)/(z₃-z₁)
    have hd : 0<z₃-z₁ := sub_pos.mpr (h12.trans h23)
    have hp : 0<p := div_pos (sub_pos.mpr h23) hd
    have hq : 0<q := div_pos (sub_pos.mpr h12) hd
    have hpq : p+q=1 := by dsimp [p,q]; field_simp; ring
    have he : p*z₁+q*z₃=z₂ := by dsimp [p,q]; field_simp; ring
    have h := faceProfile_z_strict S hS y (d:=d) (u:=0)
      (fun j hj ↦ (hy j hj).1) (fun j hj ↦ neg_lt_zero.mpr (hy j hj).2)
      (h12.trans h23) hp hq hpq
    rw [he,hH₁,hH₂,hH₃,← add_mul,hpq,one_mul] at h
    exact lt_irrefl _ h
  change ν T=0
  have hpair (z z' : ℝ) : ν ({z,z'} : Set ℝ)=0 := by
    rw [show ({z,z'}:Set ℝ)={z}∪{z'} by ext x; simp [or_comm]]
    exact measure_union_null (measure_singleton z) (measure_singleton z')
  by_cases hT : T.Nonempty
  · obtain ⟨z₁,hz₁⟩ := hT
    by_cases h : ∃ z₂∈T,z₁<z₂
    · obtain ⟨z₂,hz₂,h12⟩ := h
      have hsub : T⊆{z₁,z₂} := by
        intro z hz
        rcases lt_trichotomy z z₁ with a | a | a
        · exact (hbad hz hz₁ hz₂ a h12).elim
        · simp [a]
        · rcases lt_trichotomy z z₂ with b | b | b
          · exact (hbad hz₁ hz hz₂ a b).elim
          · simp [b]
          · exact (hbad hz₁ hz₂ hz h12 b).elim
      exact measure_mono_null hsub (hpair z₁ z₂)
    · push Not at h
      by_cases h' : ∃ z₂∈T,z₂<z₁
      · obtain ⟨z₂,hz₂,h21⟩ := h'
        have hsub : T⊆{z₂,z₁} := by
          intro z hz
          rcases lt_trichotomy z z₂ with a | a | a
          · exact (hbad hz hz₂ hz₁ a h21).elim
          · simp [a]
          · rcases lt_trichotomy z z₁ with b | b | b
            · exact (hbad hz₂ hz hz₁ a b).elim
            · simp [b]
            · exact (not_lt_of_ge (h z hz) b).elim
        exact measure_mono_null hsub (hpair z₂ z₁)
      · push Not at h'
        have hsub : T⊆{z₁} := by
          intro z hz
          exact le_antisymm (h z hz) (h' z hz)
        exact measure_mono_null hsub (measure_singleton _)
  · rw [Set.not_nonempty_iff_eq_empty.mp hT]
    simp

theorem fixedFacePoissonValue_measurable (p : FaceIndex) :
    Measurable (fun ω ↦ fixedFacePoissonValue ω p) := by
  classical
  apply measurable_of_Ioi
  intro t
  have h : (fun ω ↦ fixedFacePoissonValue ω p) ⁻¹' Ioi t =
      ⋃ S : Finset FaceIndex, {ω | faceBefore ω p=S} ∩
        (fun ω ↦ faceProfile S (faceLocation ω) 2 (faceLocation ω p) 0) ⁻¹' Ioi t := by
    ext ω
    simp only [mem_preimage,mem_Ioi,mem_iUnion,mem_inter_iff,mem_setOf_eq]
    constructor
    · intro h
      exact ⟨faceBefore ω p,rfl,h⟩
    · rintro ⟨S,hS,h⟩
      unfold fixedFacePoissonValue
      rwa [hS]
  rw [h]
  apply MeasurableSet.iUnion
  intro S
  apply (faceBefore_eq_measurable p S).inter
  refine (show Measurable (fun ω ↦ faceProfile S (faceLocation ω) 2 (faceLocation ω p) 0) from ?_) measurableSet_Ioi
  unfold faceProfile
  apply Measurable.add
  · exact ((faceLocation_measurable p).sub_const 0).div_const _
  · apply Finset.measurable_fun_sum
    intro j _
    exact Measurable.log (((faceLocation_measurable j).const_add 0).div
      ((faceLocation_measurable p).const_add 0))

theorem fixedFacePoisson_pair_tie_null (p q : FaceIndex) (hpq : p≠q)
    (S T : Finset FaceIndex) (hS : S.Nonempty) (hpS : p∉S) (hpT : p∉T) :
    poissonLaw 1 {ω | faceBefore ω p=S ∧ faceBefore ω q=T ∧
      (∀ j∈S,0<faceLocation ω j) ∧ fixedFacePoissonValue ω p=fixedFacePoissonValue ω q}=0 := by
  classical
  let E : Set PoissonSpace := {ω | faceBefore ω p=S ∧ faceBefore ω q=T ∧
    (∀ j∈S,0<faceLocation ω j) ∧ fixedFacePoissonValue ω p=fixedFacePoissonValue ω q}
  have hp : MeasurableSet {ω : PoissonSpace | ∀ j∈S,0<faceLocation ω j} := by
    rw [show {ω : PoissonSpace | ∀ j∈S,0<faceLocation ω j} =
        ⋂ j∈(↑S:Set FaceIndex),{ω | 0<faceLocation ω j} by ext ω; simp]
    exact MeasurableSet.biInter S.countable_toSet
      (fun j _ ↦ measurableSet_lt measurable_const (faceLocation_measurable j))
  have hE : MeasurableSet E :=
    (faceBefore_eq_measurable p S).inter ((faceBefore_eq_measurable q T).inter
      (hp.inter (measurableSet_eq_fun (fixedFacePoissonValue_measurable p) (fixedFacePoissonValue_measurable q))))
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
  let H := faceProfile T y 2 (y q) 0
  let Z : Set ℝ := {z | (∀ j∈S,y j<z ∧ 0<y j) ∧ faceProfile S y 2 z 0=H}
  letI := boxLocationLaw_atomless (by norm_num : (0:ℝ)<1) p.1
  have hZ : boxLocationLaw 1 p.1 Z=0 :=
    fixedFaceProfile_tie_null S hS y 2 H (boxLocationLaw 1 p.1)
  have hnull : expMeasure 1 ((boxLocation 1 p.1) ⁻¹' Z)=0 :=
    Measure.preimage_null_of_map_null (measurable_boxLocation 1 p.1).aemeasurable hZ
  apply measure_mono_null _ hnull
  intro t ht
  let w := Function.update ω p.1 (n,Function.update marks p.2 t)
  have ht' : w∈E := ht
  obtain ⟨hp, hq, hpos, he⟩ := ht'
  have hloc (j : FaceIndex) (hj : j≠p) : faceLocation w j=y j :=
    faceLocation_replace_other ω p j n marks t (Ne.symm hj)
  have hlocp : faceLocation w p=boxLocation 1 p.1 t := by
    rcases p with ⟨j,i⟩
    simp [w,faceLocation,location,boxLocation]
  have hy (j : FaceIndex) (hj : j∈S) : y j<faceLocation w p := by
    have hj' : j∈faceBefore w p := hp.symm ▸ hj
    rw [← hloc j (fun h ↦ hpS (h ▸ hj))]
    exact (faceBefore_mem w p j).mp hj' |>.2.2
  have hvp : fixedFacePoissonValue w p=faceProfile S y 2 (faceLocation w p) 0 := by
    unfold fixedFacePoissonValue
    rw [hp]
    exact faceProfile_congr S 2 _ _ (fun j hj ↦ hloc j (fun h ↦ hpS (h ▸ hj)))
  have hvq : fixedFacePoissonValue w q=H := by
    unfold fixedFacePoissonValue
    rw [hq,hloc q (Ne.symm hpq)]
    exact faceProfile_congr T 2 _ _ (fun j hj ↦ hloc j (fun h ↦ hpT (h ▸ hj)))
  rw [hvp,hvq] at he
  change boxLocation 1 p.1 t∈Z
  rw [← hlocp]
  exact ⟨fun j hj ↦ ⟨hy j hj,by rw [← hloc j (fun h ↦ hpS (h ▸ hj))]; exact hpos j hj⟩,he⟩


theorem fixedFacePoisson_values_distinct :
    ∀ᵐ ω ∂poissonLaw 1, ∀ p q : FaceIndex, p≠q → faceUsed ω p → faceUsed ω q →
      fixedFacePoissonValue ω p≠fixedFacePoissonValue ω q := by
  classical
  have hall : ∀ᵐ ω ∂poissonLaw 1, ∀ p q : FaceIndex, ∀ S T : Finset FaceIndex,
      p≠q → S.Nonempty → p∉S → p∉T →
      ¬(faceBefore ω p=S ∧ faceBefore ω q=T ∧ (∀ j∈S,0<faceLocation ω j) ∧ fixedFacePoissonValue ω p=fixedFacePoissonValue ω q) := by
    apply ae_all_iff.mpr
    intro p
    apply ae_all_iff.mpr
    intro q
    apply ae_all_iff.mpr
    intro S
    apply ae_all_iff.mpr
    intro T
    by_cases h : p≠q ∧ S.Nonempty ∧ p∉S ∧ p∉T
    · have h' := fixedFacePoisson_pair_tie_null p q h.1 S T h.2.1 h.2.2.1 h.2.2.2
      have ha : ∀ᵐ ω ∂poissonLaw 1,
          ¬(faceBefore ω p=S ∧ faceBefore ω q=T ∧ (∀ j∈S,0<faceLocation ω j) ∧ fixedFacePoissonValue ω p=fixedFacePoissonValue ω q) := by
        rw [ae_iff]
        simpa using h'
      exact ha.mono fun _ h' _ _ _ _ ↦ h'
    · exact ae_of_all _ fun _ h1 h2 h3 h4 ↦ (h ⟨h1,h2,h3,h4⟩).elim
  filter_upwards [hall,face_poisson_location_distinct,poisson_location_support (by norm_num : (0:ℝ)<1)] with ω hw hdistinct hs
  have hordered (p q : FaceIndex) (hpq : p≠q) (huq : faceUsed ω q)
      (hlt : faceLocation ω q<faceLocation ω p) : fixedFacePoissonValue ω p≠fixedFacePoissonValue ω q := by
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
    exact hw p q _ _ hpq hS hpS hpT ⟨rfl,rfl,fun j hj ↦ (Nat.cast_nonneg j.1).trans_lt (hs j.1 j.2).1,he⟩
  intro p q hpq hp hq
  rcases lt_or_gt_of_ne (hdistinct p q hpq) with h | h
  · exact Ne.symm (hordered q p (Ne.symm hpq) hp h)
  · exact hordered p q hpq hq h


/-- The fixed endpoint profile is bounded by the already confined
optimized profile, so it also tends to minus infinity along distant arrivals. -/
theorem fixedFacePoisson_heights_atBot :
    ∀ᵐ ω ∂poissonLaw 1,∀ R : ℝ,∃ M : ℕ,∀ p : FaceIndex,
      M≤p.1 → fixedFacePoissonValue ω p<R := by
  filter_upwards [facePoisson_heights_atBot,poisson_location_support (by norm_num : (0:ℝ)<1)] with ω h hs
  intro R
  obtain ⟨M,hM⟩ := h R
  refine ⟨M,fun p hp ↦ ?_⟩
  apply lt_of_le_of_lt _ (hM p hp)
  let S := faceBefore ω p
  let y := faceLocation ω
  have hy (j : FaceIndex) (hj : j∈S) : y j<y p := (faceBefore_mem ω p j).mp hj |>.2.2
  have hpos (j : FaceIndex) : 0<y j := (Nat.cast_nonneg j.1).trans_lt (hs j.1 j.2).1
  by_cases hS : S.Nonempty
  · have hr := faceRoot_spec S hS y (by norm_num : (0:ℝ)<2) hy
    change faceProfile S y 2 (y p) 0 ≤ faceProfile S y 2 (y p) (faceRoot S y 2 (y p))
    by_cases he : 0=faceRoot S y 2 (y p)
    · rw [← he]
    · exact (faceProfile_strict_max S hS y hy hr.1
        (fun j hj ↦ neg_lt_zero.mpr (hpos j)) hr.2 he).le
  · have hS' : S=∅ := Finset.not_nonempty_iff_eq_empty.mp hS
    change faceProfile S y 2 (y p) 0 ≤ faceProfile S y 2 (y p) (faceRoot S y 2 (y p))
    rw [hS']
    simp [faceProfile,faceRoot]
    linarith [hpos p]

@[expose] def fixedFacePoissonWins (ω : PoissonSpace) (p : FaceIndex) : Prop :=
  faceUsed ω p ∧ ∀ q : FaceIndex, faceUsed ω q → q≠p →
    fixedFacePoissonValue ω q<fixedFacePoissonValue ω p

theorem fixedFacePoisson_winner_exists :
    ∀ᵐ ω ∂poissonLaw 1, ∃! p : FaceIndex,fixedFacePoissonWins ω p := by
  classical
  filter_upwards [facePoisson_used_nonempty,fixedFacePoisson_heights_atBot,fixedFacePoisson_values_distinct] with ω hpos ht hd
  obtain ⟨q,hq⟩ := hpos
  obtain ⟨M,hM⟩ := ht (fixedFacePoissonValue ω q)
  let N := max M (q.1+1)
  have hqN : q.1<N := lt_of_lt_of_le (Nat.lt_succ_self _) (le_max_right _ _)
  have hqmem : q∈facePrefix ω N := (facePrefix_mem ω N q).mpr ⟨hqN,hq⟩
  obtain ⟨p,hp,hpm⟩ := Finset.exists_max_image (facePrefix ω N) (fixedFacePoissonValue ω) ⟨q,hqmem⟩
  have hpused := (facePrefix_mem ω N p).mp hp |>.2
  have hmax (r : FaceIndex) (hr : faceUsed ω r) : fixedFacePoissonValue ω r≤fixedFacePoissonValue ω p := by
    by_cases hrN : r.1<N
    · exact hpm r ((facePrefix_mem ω N r).mpr ⟨hrN,hr⟩)
    · have hrM : M≤r.1 := (le_max_left _ _).trans (le_of_not_gt hrN)
      exact (hM r hrM).le.trans (hpm q hqmem)
  have hw : fixedFacePoissonWins ω p := ⟨hpused,fun r hr hne ↦
    lt_of_le_of_ne (hmax r hr) (hd r p hne hr hpused)⟩
  refine ⟨p,hw,?_⟩
  intro r hr
  by_contra h
  exact (not_lt_of_ge (hmax r hr.1)) (hr.2 p hpused (Ne.symm h))

theorem fixedFacePoissonWins_measurable (p : FaceIndex) :
    MeasurableSet {ω | fixedFacePoissonWins ω p} := by
  classical
  have he : {ω | fixedFacePoissonWins ω p} =
      {ω | faceUsed ω p} ∩ ⋂ q : FaceIndex,
        {ω | ¬faceUsed ω q}∪{ω | q=p}∪{ω | fixedFacePoissonValue ω q<fixedFacePoissonValue ω p} := by
    ext ω
    simp only [fixedFacePoissonWins,mem_ofPred_eq,mem_inter_iff,mem_iInter,mem_union]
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
      (measurableSet_lt (fixedFacePoissonValue_measurable q) (fixedFacePoissonValue_measurable p))

@[expose] noncomputable def fixedFacePoissonWinner (ω : PoissonSpace) : FaceIndex := by
  classical
  exact if h : ∃! p,fixedFacePoissonWins ω p then Classical.choose h.exists else (0,0)

theorem fixedFacePoissonWinner_spec :
    ∀ᵐ ω ∂poissonLaw 1, fixedFacePoissonWins ω (fixedFacePoissonWinner ω) := by
  filter_upwards [fixedFacePoisson_winner_exists] with ω hw
  unfold fixedFacePoissonWinner
  rw [dif_pos hw]
  exact Classical.choose_spec hw.exists

theorem fixedFacePoissonWinner_measurable : Measurable fixedFacePoissonWinner := by
  classical
  have hgood : MeasurableSet {ω | ∃! p,fixedFacePoissonWins ω p} := by
    have he : {ω | ∃! p,fixedFacePoissonWins ω p} =
        ⋃ p : FaceIndex,{ω | fixedFacePoissonWins ω p} ∩
          ⋂ q : FaceIndex, {ω | ¬fixedFacePoissonWins ω q} ∪ {ω | q=p} := by
      ext ω
      simp only [mem_ofPred_eq,mem_iUnion,mem_inter_iff,mem_iInter,mem_union]
      constructor
      · rintro ⟨p,hp,hu⟩
        refine ⟨p,hp,fun q ↦ ?_⟩
        by_cases hq : fixedFacePoissonWins ω q
        · exact Or.inr (hu q hq)
        · exact Or.inl hq
      · rintro ⟨p,hp,hu⟩
        exact ⟨p,hp,fun q hq ↦ (hu q).resolve_left (not_not.mpr hq)⟩
    rw [he]
    exact MeasurableSet.iUnion fun p ↦ (fixedFacePoissonWins_measurable p).inter
      (MeasurableSet.iInter fun q ↦ (fixedFacePoissonWins_measurable q).compl.union (MeasurableSet.const _))
  apply measurable_to_countable'
  intro p
  have he : fixedFacePoissonWinner ⁻¹' {p} =
      ({ω | ∃! q,fixedFacePoissonWins ω q}∩{ω | fixedFacePoissonWins ω p}) ∪
        ({ω | ∃! q,fixedFacePoissonWins ω q}ᶜ∩{ω | (0,0)=p}) := by
    ext ω
    by_cases h : ∃! q,fixedFacePoissonWins ω q
    · obtain ⟨q,hq,huniq⟩ := h
      have hwin : fixedFacePoissonWins ω (fixedFacePoissonWinner ω) := by
        unfold fixedFacePoissonWinner
        rw [dif_pos ⟨q,hq,huniq⟩]
        exact Classical.choose_spec (show ∃ q,fixedFacePoissonWins ω q from ⟨q,hq⟩)
      simp only [mem_preimage,mem_singleton_iff,mem_union,mem_inter_iff,mem_ofPred_eq,
        mem_compl_iff,ExistsUnique.intro q hq huniq,true_and,not_true_eq_false,false_and,or_false]
      constructor
      · intro he
        rwa [he] at hwin
      · intro hp
        exact (huniq _ hwin).trans (huniq _ hp).symm
    · simp [fixedFacePoissonWinner,h]
  rw [he]
  exact (hgood.inter (fixedFacePoissonWins_measurable p)).union (hgood.compl.inter (MeasurableSet.const _))



noncomputable def fixedFacePoissonOutput (d : ℝ) (η : PoissonSpace) : ℝ :=
  -(d/2)*faceLocation η (fixedFacePoissonWinner η)

theorem fixedFacePoissonOutput_measurable (d : ℝ) : Measurable (fixedFacePoissonOutput d) := by
  have hloc : Measurable (fun ω ↦ faceLocation ω (fixedFacePoissonWinner ω)) := by
    apply measurable_of_Ioi
    intro t
    rw [show (fun ω ↦ faceLocation ω (fixedFacePoissonWinner ω)) ⁻¹' Ioi t =
        ⋃ p : FaceIndex,fixedFacePoissonWinner ⁻¹' {p} ∩ (fun ω ↦ faceLocation ω p) ⁻¹' Ioi t by
      ext ω; simp]
    exact MeasurableSet.iUnion fun p ↦ (fixedFacePoissonWinner_measurable (measurableSet_singleton p)).inter
      (faceLocation_measurable p measurableSet_Ioi)
  exact hloc.const_mul _

noncomputable def fixedFaceFitOutput (b : ℝ) (n : ℕ) (p : Param) : ℝ :=
  (n:ℝ)*(p.2.2-b)

theorem fixedFaceFitOutput_measurable (b : ℝ) (n : ℕ) :
    Measurable (fixedFaceFitOutput b n) := by unfold fixedFaceFitOutput; fun_prop

/-- Equality with the existence-library held-endpoint likelihood. -/
theorem fixedFace_likelihood_eq {n : ℕ} (x : Fin n→ℝ) {a b c : ℝ}
    (hx : ∀ i,a≤x i ∧ x i≤b) :
    likelihood x (a,b,c)=UnivariateML.Triangular.likelihood a b x c := by
  unfold likelihood UnivariateML.Triangular.likelihood
  have he (i : Fin n) : density (a,b,c) (x i)=
      (2/(b-a))*UnivariateML.Triangular.factor a b c (x i) := by
    unfold density UnivariateML.Triangular.factor
    have hnot : ¬(x i<a ∨ b<x i) := not_or.mpr ⟨(hx i).1.not_gt,(hx i).2.not_gt⟩
    simp only [Prod.fst,Prod.snd,hnot,ite_false]
    rcases lt_trichotomy (x i) c with h|h|h
    · simp [h,h.ne,h.not_ge]
    · simp [h]
    · simp [h,h.ne',h.not_ge]
  simp only [he,Finset.prod_mul_distrib,Finset.prod_const,Finset.card_univ,Fintype.card_fin]

/-- The exact existence-library knot characterization applies to every
positive both-held fit. In particular, neither endpoint can be its mode
on an interior sample. -/
theorem fixedFace_mode_observed {n : ℕ} (hn : 0<n) {a b c : ℝ} (hab : a<b)
    (x : Fin n→ℝ) (hx : ∀ i,a<x i ∧ x i<b)
    (hc : c∈Icc a b)
    (hm : ∀ t∈Icc a b,likelihood x (a,b,t)≤likelihood x (a,b,c)) :
    ∃ i,x i=c := by
  have hx' (i : Fin n) : x i∈Icc a b := ⟨(hx i).1.le,(hx i).2.le⟩
  have h := (UnivariateML.Triangular.j6_heldEndpoints_maximizers hab hn hx').2
    (by rintro ⟨⟨i,hi⟩,_⟩; exact (hx i).1.ne' hi) c hc
  have hmax : IsMaxOn (UnivariateML.Triangular.likelihood a b x) (Icc a b) c := by
    intro t ht
    change UnivariateML.Triangular.likelihood a b x t≤UnivariateML.Triangular.likelihood a b x c
    rw [← fixedFace_likelihood_eq x hx',← fixedFace_likelihood_eq x hx']
    exact hm t ht
  exact (h.mp hmax).2.1

/-- Local criterion for two held endpoints, compared at observed modes. -/
theorem fixedFace_sample_compare {n : ℕ} (hn : 0<n) {ι : Type*} [Fintype ι]
    (x : Fin n→ℝ) (e : ι ↪ Fin n) (Y : ι→ℝ) (k j : ι)
    {a b : ℝ} (hab : a<b) (hx : ∀ i,a<x i ∧ x i<b)
    (hord : ∀ i j,Y i<Y j ↔ x (e j)<x (e i))
    (hcover : ∀ j i,x (e j)<x i → ∃ k,e k=i)
    (hm : ∀ t∈Icc a b,likelihood x (a,b,t)≤likelihood x (a,b,x (e k))) :
    let S i := Finset.univ.filter (fun l ↦ Y l<Y i)
    let y i := (n:ℝ)*(b-x (e i))
    faceLocal (S j) y (b-a) 0 (y j) n≤faceLocal (S k) y (b-a) 0 (y k) n := by
  classical
  let S i := Finset.univ.filter (fun l ↦ Y l<Y i)
  let y i := (n:ℝ)*(b-x (e i))
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hc (i : ι) : b-y i/(n:ℝ)=x (e i) := by dsimp [y]; field_simp; ring
  have hloc (i : ι) : faceLocal (S i) y (b-a) 0 (y i) n =
      Real.log (likelihood x (a,b,x (e i))/likelihood x (a,b,b)) := by
    have h := faceLocal_eq_log_ratio hn x (u:=0) (v:=y i)
      (show a<b-y i/(n:ℝ) by rw [hc]; exact (hx (e i)).1)
      (show b-y i/(n:ℝ)≤b+0/(n:ℝ) by rw [hc,zero_div,add_zero]; exact (hx (e i)).2.le)
      hab (fun i ↦ ⟨(hx i).1,by simpa using (hx i).2.le,(hx i).2.le⟩)
      (fun i _ ↦ by simpa using (hx i).2)
    rw [hc,zero_div,add_zero,← faceSample_predecessors x e Y i hord (hcover i),faceLocal_map] at h
    exact h
  change faceLocal (S j) y (b-a) 0 (y j) n≤faceLocal (S k) y (b-a) 0 (y k) n
  rw [hloc j,hloc k]
  have hpos : 0<likelihood x (a,b,b) := Finset.prod_pos fun i _ ↦
    domain_density_positive (q:=(a,b,b)) ⟨hab,hab.le,le_rfl⟩ (hx i).1 (hx i).2
  have hjpos : 0<likelihood x (a,b,x (e j)) := Finset.prod_pos fun i _ ↦
    interior_density_positive (hx (e j)).1 (hx (e j)).2 (hx i).1 (hx i).2
  apply Real.log_le_log (div_pos hjpos hpos)
  exact div_le_div_of_nonneg_right (hm _ ⟨(hx (e j)).1.le,(hx (e j)).2.le⟩) hpos.le

/-- Finite matched windows of actual fit likelihoods have the same
discrete winner as the limiting fixed-endpoint profiles. -/
theorem fixedFace_sample_matched_limit {ι : Type*} [Fintype ι] [DecidableEq ι]
    (Y : ι→ℝ) (hY : Function.Injective Y) (hYpos : ∀ j,0<Y j)
    {N : ℕ→ℕ} (hN : Tendsto N atTop atTop)
    (x : ∀ n,Fin (N n)→ℝ) (e : ∀ n,ι ↪ Fin (N n))
    {a b : ℝ} (hab : a<b)
    (hy : ∀ j,Tendsto (fun n ↦ (N n:ℝ)*(b-x n (e n j))) atTop (𝓝 (Y j)))
    (k : ℕ→ι) (j₀ : ι)
    (huniq : let S j := Finset.univ.filter (fun i ↦ Y i<Y j)
      ∀ j,j≠j₀ → faceProfile (S j) Y (b-a) (Y j) 0 <
        faceProfile (S j₀) Y (b-a) (Y j₀) 0)
    (hcover : ∀ᶠ n in atTop,∀ j i,x n (e n j)<x n i → ∃ k,e n k=i)
    (hfit : ∀ᶠ n in atTop,(∀ i,a<x n i ∧ x n i<b) ∧
      ∀ t∈Icc a b,likelihood (x n) (a,b,t)≤likelihood (x n) (a,b,x n (e n (k n)))) :
    ∀ᶠ n in atTop,k n=j₀ := by
  let S j := Finset.univ.filter (fun i ↦ Y i<Y j)
  let y n j := (N n:ℝ)*(b-x n (e n j))
  have hpos := hN.eventually (eventually_gt_atTop (0:ℕ))
  have hord : ∀ᶠ n in atTop,∀ i j,Y i<Y j ↔ x n (e n j)<x n (e n i) := by
    apply eventually_all.mpr
    intro i
    apply eventually_all.mpr
    intro j
    rcases eq_or_ne i j with rfl|h
    · exact Eventually.of_forall fun _ ↦ by simp
    · rcases lt_or_gt_of_ne (fun he ↦ h (hY he)) with hij|hji
      · filter_upwards [hpos,(hy i).eventually_lt (hy j) hij] with n hn h
        have hn' : 0<(N n:ℝ) := Nat.cast_pos.mpr hn
        have hh := lt_of_mul_lt_mul_left h hn'.le
        exact iff_of_true hij (by linarith)
      · filter_upwards [hpos,(hy j).eventually_lt (hy i) hji] with n hn h
        have hn' : 0<(N n:ℝ) := Nat.cast_pos.mpr hn
        have hh := lt_of_mul_lt_mul_left h hn'.le
        exact iff_of_false (not_lt_of_ge hji.le) (by linarith)
  have hlim (j : ι) : Tendsto (fun n ↦ faceLocal (S j) (y n) (b-a) 0 (y n j) (N n))
      atTop (𝓝 (faceProfile (S j) Y (b-a) (Y j) 0)) := by
    apply faceLocal_tendsto_size (S j) hN (sub_pos.mpr hab) tendsto_const_nhds
      tendsto_const_nhds (hy j) (fun i _ ↦ hy i)
    intro i hi
    simp only [zero_add]
    exact ⟨hYpos i,hYpos j⟩
  have hgap : ∀ᶠ n in atTop,∀ j,j≠j₀ → faceLocal (S j) (y n) (b-a) 0 (y n j) (N n)<
      faceLocal (S j₀) (y n) (b-a) 0 (y n j₀) (N n) := by
    apply eventually_all.mpr
    intro j
    by_cases h : j=j₀
    · exact Eventually.of_forall fun _ hh ↦ (hh h).elim
    · exact ((hlim j).eventually_lt (hlim j₀) (huniq j h)).mono fun _ h _ ↦ h
  filter_upwards [hpos,hord,hcover,hfit,hgap] with n hn ho hc hf hg
  by_contra h
  exact (not_lt_of_ge (fixedFace_sample_compare hn (x n) (e n) Y (k n) j₀ hab hf.1 ho hc hf.2))
    (hg (k n) h)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The only required sample restrictions are both exact endpoint holds,
interior observations, and a fitted mode in the observed extreme window. -/
def fixedFaceFitGood {a b : ℝ} (s : IIDSample P (law (a,b,b)))
    (m : EstimatorSequence Ω Param) (M : ℕ) (_R : ℝ) (K n : ℕ) (ω : Ω) : Prop :=
  let q := m.estimate n ω
  K+1≤n ∧ (∀ i : Fin n,a<s.obs i ω ∧ s.obs i ω<b) ∧
  q.1=a ∧ q.2.1=b ∧
  (∀ t∈Icc a b,likelihood (fun i : Fin n ↦ s.obs i ω) (a,b,t)≤
    likelihood (fun i : Fin n ↦ s.obs i ω) q) ∧
  ∃ i : Fin n,s.obs i ω=q.2.2 ∧ Edge.scale (2/(b-a)) 1 n*(b-s.obs i ω)∈Ioc 0 (M:ℝ)

theorem fixedFaceFitGood_probability {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (hm : HeldEndpointsFaceFits s m) {ε : ℝ≥0∞} (hε : 0<ε) :
    ∃ R : ℝ, 0≤R ∧ ∀ M : ℕ, (2/(b-a))*R≤M → ∀ K : ℕ,
      ∀ᶠ n in atTop,P {ω | ¬fixedFaceFitGood s m M R K n ω}<ε := by
  obtain ⟨R,hR,hRt⟩ := heldEndpoints_face_mode_tight hab s m hm ε hε
  refine ⟨R,hR,?_⟩
  intro M hM K
  have hsupp : ∀ᵐ ω ∂P,∀ i,s.obs i ω∈Ioo a b :=
    ae_all_iff.mpr fun i ↦ ((s.law i).ae_iff (p:=fun x ↦ a<x ∧ x<b) (by fun_prop)).mpr
      (collision_right_support hab)
  filter_upwards [hRt,hm,eventually_ge_atTop (K+1)] with n hRt hfit hn
  have hn0 : 0<n := by omega
  apply (measure_mono_ae (t:={ω | R<‖(n:ℝ)*((m.estimate n ω).2.2-b)‖}) ?_).trans_lt hRt
  filter_upwards [hfit,hsupp] with ω hf hx
  intro hbad
  by_contra hnot
  have hbound : |(n:ℝ)*((m.estimate n ω).2.2-b)|≤R := by
    simpa only [Real.norm_eq_abs] using (le_of_not_gt hnot : ‖(n:ℝ)*((m.estimate n ω).2.2-b)‖≤R)
  let q := m.estimate n ω
  have he : q=(a,b,q.2.2) := Prod.ext hf.2.1 (Prod.ext hf.2.2.1 rfl)
  have hc : q.2.2∈Icc a b := by
    have h := hf.1
    change q∈domain at h
    rw [he] at h
    exact h.2
  have hmax : ∀ t∈Icc a b,likelihood (fun i : Fin n ↦ s.obs i ω) (a,b,t)≤
      likelihood (fun i : Fin n ↦ s.obs i ω) (a,b,q.2.2) := by
    intro t ht
    rw [← he]
    exact hf.2.2.2 t ht
  obtain ⟨i,hi⟩ := fixedFace_mode_observed hn0 hab (fun i : Fin n ↦ s.obs i ω)
    (fun i ↦ hx i) hc hmax
  apply hbad
  refine ⟨hn,fun i ↦ hx i,hf.2.1,hf.2.2.1,hf.2.2.2,i,hi,?_⟩
  have hs : 0<Edge.scale (2/(b-a)) 1 n := by rw [face_scale_one]; positivity
  refine ⟨mul_pos hs (sub_pos.mpr (hx i).2),?_⟩
  rw [face_scale_one,show s.obs i ω=q.2.2 from hi]
  calc
    _ = (2/(b-a))*(-((n:ℝ)*(q.2.2-b))) := by ring
    _ ≤ (2/(b-a))*R := mul_le_mul_of_nonneg_left (by linarith [(abs_le.mp hbound).1]) (by positivity)
    _ ≤ M := hM


theorem fixedFace_matched_output_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (M : ℕ) (R : ℝ) (η : PoissonSpace)
    (hloc : ∀ p : FaceIndex,(p.1:ℝ)<faceLocation η p ∧ faceLocation η p<(p.1:ℝ)+1)
    (hdist : Function.Injective (faceLocation η))
    (hw : fixedFacePoissonWins η (fixedFacePoissonWinner η))
    (hwin : (fixedFacePoissonWinner η).1<M)
    {K N : ℕ → ℕ} (hK : Tendsto K atTop atTop)
    (ω : ℕ → Ω)
    (hgood : ∀ n,fixedFaceFitGood s m M R (K n) (N n) (ω n))
    (hcount : ∀ n,faceMeshSampleCounts (M:=M) (K:=K n+1) s (N n) (ω n)=
      poissonCellCounts 1 (faceMeshPartition M (K n+1)) η) :
    Tendsto (fun n ↦ fixedFaceFitOutput b (N n) (m.estimate (N n) (ω n))) atTop
      (𝓝 (fixedFacePoissonOutput (b-a) η)) := by
  classical
  let ι := {p // p∈facePrefix η M}
  let t := (b-a)/2
  have ht : 0<t := by dsimp [t]; linarith
  let Y (p : ι) := t*faceLocation η p.val
  let j₀ : ι := ⟨fixedFacePoissonWinner η,(facePrefix_mem η M _).mpr ⟨hwin,hw.1⟩⟩
  let q n := m.estimate (N n) (ω n)
  have hN : Tendsto N atTop atTop := tendsto_atTop.mpr fun z ↦
    (hK.eventually (eventually_ge_atTop z)).mono fun n hn ↦ hn.trans
      (Nat.le_of_succ_le (hgood n).1)
  have hsimp := hK.eventually (faceMeshPoisson_simple_eventually η M hloc hdist)
  -- The eventually simple meshes admit exact matched embeddings.
  obtain ⟨n₀,hn₀⟩ := eventually_atTop.mp hsimp
  let σ (n : ℕ) := n+n₀
  have hσ : Tendsto σ atTop atTop := tendsto_add_atTop_nat n₀
  have hsimple (n : ℕ) : Function.Injective (fun p : ι ↦
      faceMeshLabel (Nat.succ_pos (K (σ n))) ⟨faceLocation η p.val,
        facePrefix_location_mem η M hloc p⟩) := hn₀ _ (by dsimp [σ]; omega)
  have hNpos (n : ℕ) : 0<N (σ n) := by have := (hgood (σ n)).1; omega
  choose e he hcover using fun n ↦ faceMesh_matching (Nat.succ_pos (K (σ n)))
    hab s (N (σ n)) (hNpos n) (ω (σ n)) η hloc (hsimple n) (hcount (σ n))
  let x n (i : Fin (N (σ n))) := s.obs i (ω (σ n))
  have hz (n : ℕ) (p : ι) :
      |(N (σ n):ℝ)*(b-x n (e n p))-Y p|≤t/((K (σ n)+1:ℕ):ℝ) := by
    have hh := (he n p).2
    rw [face_scale_one] at hh
    have hmul := mul_le_mul_of_nonneg_left hh ht.le
    have hscale : t*(2/(b-a))=1 := by dsimp [t]; field_simp [sub_ne_zero.mpr hab.ne']
    have heq : (N (σ n):ℝ)*(b-x n (e n p))-Y p =
        t*((2/(b-a))*(N (σ n):ℝ)*(b-s.obs (e n p) (ω (σ n)))-faceLocation η p.val) := by
      change _ - t*faceLocation η p.val = _
      rw [show t*((2/(b-a))*(N (σ n):ℝ)*(b-s.obs (e n p) (ω (σ n)))-faceLocation η p.val) =
        (t*(2/(b-a)))*(N (σ n):ℝ)*(b-s.obs (e n p) (ω (σ n)))-t*faceLocation η p.val by ring,hscale,one_mul]
    rw [heq,abs_mul,abs_of_pos ht]
    rw [← mul_div_assoc, mul_one] at hmul
    exact hmul
  have hmesh : Tendsto (fun n ↦ t/((K (σ n)+1:ℕ):ℝ)) atTop (𝓝 0) := by
    have h : Tendsto (fun n ↦ ((K (σ n)+1:ℕ):ℝ)) atTop atTop :=
      (tendsto_natCast_atTop_atTop (R:=ℝ)).comp ((tendsto_add_atTop_nat 1).comp (hK.comp hσ))
    have hh := h.inv_tendsto_atTop.const_mul t
    rw [mul_zero] at hh
    exact hh.congr fun n ↦ by rw [div_eq_mul_inv]; rfl
  have hy (p : ι) : Tendsto (fun n ↦ (N (σ n):ℝ)*(b-x n (e n p))) atTop (𝓝 (Y p)) := by
    apply tendsto_iff_norm_sub_tendsto_zero.mpr
    simp only [Real.norm_eq_abs]
    exact tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hmesh
      (fun _ ↦ abs_nonneg _) (fun n ↦ hz n p)
  have hmode (n : ℕ) : ∃ j : ι,x n (e n j)=(q (σ n)).2.2 := by
    obtain ⟨i,hi,hw⟩ := (hgood (σ n)).2.2.2.2.2
    obtain ⟨j,hj⟩ := hcover n i hw
    exact ⟨j,by rw [hj]; exact hi⟩
  choose k hk using hmode
  let S (j : ι) := Finset.univ.filter (fun i ↦ Y i<Y j)
  have hvalue (j : ι) : faceProfile (S j) Y (b-a) (Y j) 0 =
      fixedFacePoissonValue η j.val := by
    let T := Finset.univ.filter (fun i : ι ↦ faceLocation η i.val<faceLocation η j.val)
    have heq : S j=T := by
      ext i
      simp only [S,T,Finset.mem_filter,Finset.mem_univ,true_and,Y]
      exact mul_lt_mul_iff_of_pos_left ht
    rw [heq,show b-a=t*2 by dsimp [t]; ring]
    change faceProfile T (fun i : ι ↦ t*faceLocation η i.val) (t*2)
      (t*faceLocation η j.val) 0=_
    have h := faceProfile_scale T (fun i : ι ↦ faceLocation η i.val) ht 2 (faceLocation η j.val) 0
    rw [mul_zero] at h
    rw [h]
    unfold fixedFacePoissonValue
    rw [← facePrefix_predecessors η M hloc j,faceProfile_map]
    rfl
  have huniq (j : ι) (hj : j≠j₀) :
      faceProfile (S j) Y (b-a) (Y j) 0<faceProfile (S j₀) Y (b-a) (Y j₀) 0 := by
    rw [hvalue,hvalue]
    exact hw.2 j.val ((facePrefix_mem η M _).mp j.property).2
      (fun h ↦ hj (Subtype.ext h))
  have hcov : ∀ᶠ n in atTop,∀ j i,x n (e n j)<x n i → ∃ p,e n p=i := by
    apply Eventually.of_forall
    intro n j i hi
    apply hcover n i
    have hs : 0<Edge.scale (2/(b-a)) 1 (N (σ n)) := by
      rw [face_scale_one]
      have hn : 0<(N (σ n):ℝ) := Nat.cast_pos.mpr (hNpos n)
      positivity
    have hx := ((hgood (σ n)).2.1 i).2
    exact ⟨mul_pos hs (sub_pos.mpr hx),
      (mul_le_mul_of_nonneg_left (by dsimp [x] at hi; linarith) hs.le).trans (he n j).1.2⟩
  have hfit : ∀ᶠ n in atTop,(∀ i,a<x n i ∧ x n i<b) ∧
      ∀ v∈Icc a b,likelihood (x n) (a,b,v)≤likelihood (x n) (a,b,x n (e n (k n))) := by
    apply Eventually.of_forall
    intro n
    have hg := hgood (σ n)
    refine ⟨hg.2.1,?_⟩
    intro v hv
    have heq : q (σ n)=(a,b,x n (e n (k n))) :=
      Prod.ext hg.2.2.1 (Prod.ext hg.2.2.2.1 (hk n).symm)
    rw [← heq]
    exact hg.2.2.2.2.1 v hv
  have hYpos (j : ι) : 0<Y j := mul_pos ht ((Nat.cast_nonneg j.val.1).trans_lt (hloc j.val).1)
  have hlim := fixedFace_sample_matched_limit Y (fun i j h ↦ Subtype.ext (hdist
    ((mul_left_cancel₀ ht.ne') h))) hYpos (hN.comp hσ) x e hab hy k j₀ huniq hcov hfit
  have hv : Tendsto (fun n ↦ (N (σ n):ℝ)*((q (σ n)).2.2-b)) atTop
      (𝓝 (-Y j₀)) := by
    refine (hy j₀).neg.congr' ?_
    filter_upwards [hlim] with n hn
    rw [← hk n,hn]
    ring
  apply (tendsto_add_atTop_iff_nat n₀).mp
  change Tendsto (fun n ↦ fixedFaceFitOutput b (N (σ n)) (q (σ n))) atTop
    (𝓝 (fixedFacePoissonOutput (b-a) η))
  convert hv using 1
  · rfl
  · unfold fixedFacePoissonOutput
    dsimp [Y,j₀,t]
    ring


@[expose] def fixedFaceMeshAccept {a b : ℝ} (s : IIDSample P (law (a,b,b)))
    (m : EstimatorSequence Ω Param) (M : ℕ) (R : ℝ) (K : ℕ)
    (D : Set ℝ) : Set (Fin M × Option (Fin (K+1)) → ℕ) :=
  {z | ∃ n ω,fixedFaceFitGood s m M R K n ω ∧ faceMeshSampleCounts s n ω=z ∧
    fixedFaceFitOutput b n (m.estimate n ω)∈D}

theorem fixedFaceMeshAccept_robust {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (M : ℕ) (R : ℝ) (η : PoissonSpace)
    (hloc : ∀ p : FaceIndex,(p.1:ℝ)<faceLocation η p ∧ faceLocation η p<(p.1:ℝ)+1)
    (hdist : Function.Injective (faceLocation η))
    (hw : fixedFacePoissonWins η (fixedFacePoissonWinner η))
    (hwin : (fixedFacePoissonWinner η).1<M)
    (D : Set ℝ)
    (hD : fixedFacePoissonOutput (b-a) η∉closure D) :
    ∀ᶠ K in atTop,poissonCellCounts 1 (faceMeshPartition M (K+1)) η∉
      fixedFaceMeshAccept s m M R K D := by
  classical
  by_contra h
  have hf : ∃ᶠ K in atTop,poissonCellCounts 1 (faceMeshPartition M (K+1)) η∈
      fixedFaceMeshAccept s m M R K D := (not_eventually.mp h).mono fun _ h ↦ not_not.mp h
  obtain ⟨K,hK,hbad⟩ := extraction_of_frequently_atTop hf
  choose N ω hg hc hD' using fun n ↦ hbad n
  have hlim := fixedFace_matched_output_limit hab s m M R η hloc hdist hw hwin
    hK.tendsto_atTop ω hg hc
  have hnot := hlim.eventually (isClosed_closure.isOpen_compl.mem_nhds hD)
  obtain ⟨n,hn⟩ := hnot.exists
  exact hn (subset_closure (hD' n))


theorem fixedFace_output_upper [IsProbabilityMeasure P] {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : HeldEndpointsFaceFits s m)
    (D : Set ℝ)
    (hDn : (poissonLaw 1) ((fixedFacePoissonOutput (b-a)) ⁻¹' frontier D)=0)
    {ε : ℝ} (hε : 0<ε) :
    ∀ᶠ n in atTop,
      P.real {ω | fixedFaceFitOutput b n (m.estimate n ω)∈D} ≤
      (poissonLaw 1).real ((fixedFacePoissonOutput (b-a)) ⁻¹' D)+4*ε := by
  classical
  let μ := poissonLaw 1
  letI := poissonLaw_probability 1
  let T := fixedFacePoissonOutput (b-a)
  have hT := fixedFacePoissonOutput_measurable (b-a)
  have hclosure : μ.real (T ⁻¹' closure D)=μ.real (T ⁻¹' D) := by
    apply measureReal_congr
    have h : ∀ᵐ η ∂μ,T η∉frontier D := ae_iff.mpr (by rw [show {a | ¬T a ∉ frontier D} = T ⁻¹' frontier D by ext x; simp]; exact hDn)
    filter_upwards [h] with η he
    change T η∈closure D ↔ T η∈D
    constructor
    · intro hc
      have hi : T η∈interior D := by
        by_contra hn
        exact he (show T η∈frontier D from ⟨hc,hn⟩)
      exact interior_subset hi
    · intro h; exact subset_closure h
  obtain ⟨R,hR,hgood⟩ := fixedFaceFitGood_probability hab s m hm (ENNReal.ofReal_pos.mpr hε)
  let W (M : ℕ) : Set PoissonSpace := {η | (fixedFacePoissonWinner η).1<M}
  have hW (M : ℕ) : MeasurableSet (W M) :=
    fixedFacePoissonWinner_measurable.fst (measurableSet_Iio)
  have hWlim : Tendsto (fun M ↦ μ (W M)ᶜ) atTop (𝓝 0) :=
    tendsto_measure_compl_of_ae_eventually hW
      (ae_of_all _ fun η ↦ eventually_gt_atTop (fixedFacePoissonWinner η).1)
  have hMlarge : ∀ᶠ M : ℕ in atTop,(2/(b-a))*R≤(M:ℝ) :=
    (tendsto_natCast_atTop_atTop (R:=ℝ)).eventually (eventually_ge_atTop _)
  obtain ⟨M,hM,hWsmall⟩ := (hMlarge.and (hWlim.eventually
    (Iio_mem_nhds (ENNReal.ofReal_pos.mpr hε)))).exists
  let E K := fixedFaceMeshAccept s m M R K D
  let V (K : ℕ) : Set PoissonSpace :=
    {η | poissonCellCounts 1 (faceMeshPartition M (K+1)) η∈E K}
  let G K := (T ⁻¹' closure D) ∪ (W M)ᶜ ∪ (V K)ᶜ
  have hV (K : ℕ) : MeasurableSet (V K) :=
    (measurable_poissonCellCounts 1 _ (faceMeshPartition_measurable M (K+1)))
      (isOpen_discrete _).measurableSet
  have hG (K : ℕ) : MeasurableSet (G K) :=
    ((hT isClosed_closure.measurableSet).union (hW M).compl).union (hV K).compl
  have hGae : ∀ᵐ η ∂μ,∀ᶠ K in atTop,η∈G K := by
    filter_upwards [poisson_location_support (by norm_num : (0:ℝ)<1),
      face_poisson_location_distinct,fixedFacePoissonWinner_spec] with η hloc hdist hw
    by_cases hD : T η∈closure D
    · exact Eventually.of_forall fun _ ↦ Or.inl (Or.inl hD)
    by_cases hwin : η∈W M
    · have hh := fixedFaceMeshAccept_robust hab s m M R η (fun p ↦ hloc p.1 p.2)
        (fun p q he ↦ by by_contra hn; exact hdist p q hn he) hw hwin D hD
      exact hh.mono fun _ h ↦ Or.inr h
    · exact Eventually.of_forall fun _ ↦ Or.inl (Or.inr hwin)
  have hGlim := tendsto_measure_compl_of_ae_eventually hG hGae
  obtain ⟨K,hGsmall⟩ := (hGlim.eventually
    (Iio_mem_nhds (ENNReal.ofReal_pos.mpr hε))).exists
  have hVr : μ.real (V K)≤μ.real (T ⁻¹' D)+2*ε := by
    have hsub : V K⊆(T ⁻¹' closure D) ∪ (W M)ᶜ ∪ (G K)ᶜ := by
      intro η hη
      by_contra h
      have hg : η∈G K := by
        by_contra hn
        exact h (Or.inr hn)
      rcases hg with (hg|hg)|hg
      · exact h (Or.inl (Or.inl hg))
      · exact h (Or.inl (Or.inr hg))
      · exact hg hη
    have hWreal : μ.real (W M)ᶜ<ε := by
      have := (ENNReal.toReal_lt_toReal (measure_ne_top _ _) ENNReal.ofReal_ne_top).mpr hWsmall
      rwa [ENNReal.toReal_ofReal hε.le] at this
    have hGreal : μ.real (G K)ᶜ<ε := by
      have := (ENNReal.toReal_lt_toReal (measure_ne_top _ _) ENNReal.ofReal_ne_top).mpr hGsmall
      rwa [ENNReal.toReal_ofReal hε.le] at this
    calc
      _ ≤ μ.real ((T ⁻¹' closure D) ∪ (W M)ᶜ ∪ (G K)ᶜ) := measureReal_mono hsub
      _ ≤ μ.real ((T ⁻¹' closure D) ∪ (W M)ᶜ)+μ.real (G K)ᶜ := measureReal_union_le _ _
      _ ≤ μ.real (T ⁻¹' D)+2*ε := by
        have hh := measureReal_union_le (μ:=μ) (T ⁻¹' closure D) (W M)ᶜ
        rw [hclosure] at hh
        linarith
  have hlim := faceLeftHeld_mesh_events (Nat.succ_pos K) hab s (E K)
  have htail := hgood M hM K
  have hrect := hlim.eventually (Iio_mem_nhds
    (show μ.real (V K)<μ.real (V K)+ε by linarith))
  filter_upwards [htail,hrect] with n hbad hrect
  have hsub : {ω | fixedFaceFitOutput b n (m.estimate n ω)∈D} ⊆
      {ω | faceMeshSampleCounts s n ω∈E K} ∪
        {ω | ¬fixedFaceFitGood s m M R K n ω} := by
    intro ω hω
    by_cases h : fixedFaceFitGood s m M R K n ω
    · exact Or.inl ⟨n,ω,h,rfl,hω⟩
    · exact Or.inr h
  have hbadreal : P.real {ω | ¬fixedFaceFitGood s m M R K n ω}<ε := by
    have := (ENNReal.toReal_lt_toReal (measure_ne_top _ _) ENNReal.ofReal_ne_top).mpr hbad
    rwa [ENNReal.toReal_ofReal hε.le] at this
  change P.real _ ≤ μ.real (T ⁻¹' D)+4*ε
  exact (measureReal_mono hsub).trans ((measureReal_union_le _ _).trans
    (by linarith [hrect,hbadreal,hVr]))


/-- All continuity event probabilities converge by complementary upper
bounds, with no localization assumption beyond the proved n-tight fit. -/
theorem fixedFace_output_event {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : HeldEndpointsFaceFits s m)
    (D : Set ℝ) (hD : MeasurableSet D)
    (hDn : (poissonLaw 1) ((fixedFacePoissonOutput (b-a)) ⁻¹' frontier D)=0) :
    Tendsto (fun n ↦ P.real {ω | fixedFaceFitOutput b n (m.estimate n ω)∈D}) atTop
      (𝓝 ((poissonLaw 1).real ((fixedFacePoissonOutput (b-a)) ⁻¹' D))) := by
  let μ := poissonLaw 1
  letI := poissonLaw_probability 1
  let T := fixedFacePoissonOutput (b-a)
  let f n ω := fixedFaceFitOutput b n (m.estimate n ω)
  have hcomp : μ.real (T ⁻¹' Dᶜ)=1-μ.real (T ⁻¹' D) := by
    rw [preimage_compl,measureReal_compl (fixedFacePoissonOutput_measurable _ hD),probReal_univ]
  have hsplit (n : ℕ) : P.real (f n ⁻¹' Dᶜ)=1-P.real (f n ⁻¹' D) := by
    rw [preimage_compl,probReal_compl_eq_one_sub]
    exact (fixedFaceFitOutput_measurable b n |>.comp (m.measurable_estimate n)) hD
  change Tendsto (fun n ↦ P.real (f n ⁻¹' D)) atTop (𝓝 (μ.real (T ⁻¹' D)))
  apply tendsto_order.2
  constructor
  · intro t ht
    let ε := (μ.real (T ⁻¹' D)-t)/5
    have hε : 0<ε := by dsimp [ε]; linarith
    have H := fixedFace_output_upper hab s m hm Dᶜ (by rwa [frontier_compl]) hε
    filter_upwards [H] with n hn
    change P.real (f n ⁻¹' Dᶜ)≤μ.real (T ⁻¹' Dᶜ)+4*ε at hn
    rw [hsplit,hcomp] at hn
    dsimp [ε] at hn
    linarith
  · intro t ht
    let ε := (t-μ.real (T ⁻¹' D))/5
    have hε : 0<ε := by dsimp [ε]; linarith
    filter_upwards [fixedFace_output_upper hab s m hm D hDn hε] with n hn
    change P.real (f n ⁻¹' D)≤μ.real (T ⁻¹' D)+4*ε at hn
    dsimp [ε] at hn
    linarith

/-- Actual global fit of the mode with both endpoints held at a rising triangle face. -/
theorem fixedFace_right_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : HeldEndpointsFaceFits s m) :
    letI := poissonLaw_probability 1
    TendstoInDistribution (fun n ω ↦ fixedFaceFitOutput b n (m.estimate n ω))
      atTop (fixedFacePoissonOutput (b-a)) (fun _ ↦ P) (poissonLaw 1) := by
  letI := poissonLaw_probability 1
  let T := fixedFacePoissonOutput (b-a)
  let F := (poissonLaw 1).map T
  letI : IsProbabilityMeasure F := (Measure.isProbabilityMeasure_map_iff
    (fixedFacePoissonOutput_measurable (b-a)).aemeasurable).mpr inferInstance
  let Y n ω := fixedFaceFitOutput b n (m.estimate n ω)
  have hY (n : ℕ) : AEMeasurable (Y n) P :=
    (fixedFaceFitOutput_measurable b n).comp_aemeasurable (m.measurable_estimate n).aemeasurable
  refine ⟨hY,(fixedFacePoissonOutput_measurable (b-a)).aemeasurable,?_⟩
  let μ (n : ℕ) : ProbabilityMeasure ℝ := ⟨P.map (Y n),inferInstance⟩
  let q : ProbabilityMeasure ℝ := ⟨F,inferInstance⟩
  change Tendsto μ atTop (𝓝 q)
  let V := {s : Set ℝ | MeasurableSet s ∧ F (frontier s)=0}
  have hV : IsPiSystem V := by
    intro a ha b hb _
    exact ⟨ha.1.inter hb.1,measure_mono_null (frontier_inter_subset a b)
      (measure_union_null (measure_mono_null inter_subset_left ha.2)
        (measure_mono_null inter_subset_right hb.2))⟩
  apply hV.tendsto_probabilityMeasure_of_tendsto_of_mem
  · intro D hD; exact hD.1
  · intro U hU x hx
    obtain ⟨r,hr,hrsub⟩ := Metric.mem_nhds_iff.mp (hU.mem_nhds hx)
    obtain ⟨r',hr',hrnull⟩ := exists_null_frontier_thickening F {x} hr
    rw [Metric.thickening_singleton] at hrnull
    exact ⟨Metric.ball x r',⟨Metric.isOpen_ball.measurableSet,hrnull⟩,
      Metric.ball_mem_nhds _ hr'.1,(Metric.ball_subset_ball hr'.2.le).trans hrsub⟩
  · intro D hD
    have hn : (poissonLaw 1) (T ⁻¹' frontier D)=0 := by
      rw [← Measure.map_apply (fixedFacePoissonOutput_measurable _) isClosed_frontier.measurableSet]
      exact hD.2
    have h := fixedFace_output_event hab s m hm D hD.1 hn
    have h' : Tendsto (fun n ↦ (μ n : Measure _).real D) atTop (𝓝 ((q:Measure _).real D)) := by
      change Tendsto _ _ (𝓝 (F.real D))
      rw [map_measureReal_apply (fixedFacePoissonOutput_measurable _) hD.1]
      apply h.congr
      intro n
      change _ = (P.map (Y n)).real D
      rw [measureReal_def,measureReal_def,Measure.map_apply_of_aemeasurable (hY n) hD.1]
      rfl
    simpa only [ProbabilityMeasure.toNNReal_measureReal_eq_coeFn] using tendsto_real_toNNReal h'




/-- Both endpoints held with the left collision as truth. -/
def HeldEndpointsLeftCollisionFits {a b : ℝ} (s : IIDSample P (law (a,b,a)))
    (m : EstimatorSequence Ω Param) : Prop :=
  ∀ᶠ n in atTop,∀ᵐ ω ∂P,
    m.estimate n ω∈domain ∧ (m.estimate n ω).1=a ∧ (m.estimate n ω).2.1=b ∧
    ∀ t∈Icc a b,likelihood (fun i : Fin n ↦ s.obs i ω) (a,b,t)≤
      likelihood (fun i : Fin n ↦ s.obs i ω) (m.estimate n ω)

theorem fixedFace_reflection_fits {a b : ℝ} (s : IIDSample P (law (a,b,a)))
    (m : EstimatorSequence Ω Param) (hm : HeldEndpointsLeftCollisionFits s m) :
    HeldEndpointsFaceFits (negSample s) (negEstimator m) := by
  filter_upwards [hm] with n hn
  filter_upwards [hn] with ω h
  let p := m.estimate n ω
  have hd : p.1<p.2.1 ∧ p.1≤p.2.2 ∧ p.2.2≤p.2.1 := h.1
  refine ⟨⟨by change -p.2.1< -p.1; linarith [hd.1],
    by change -p.2.1≤ -p.2.2; linarith [hd.2.2],
    by change -p.2.2≤ -p.1; linarith [hd.2.1]⟩,
    by change -p.2.1= -b; rw [h.2.2.1],
    by change -p.1= -a; rw [h.2.1],?_⟩
  intro t ht
  have htc : -t∈Icc a b := ⟨by linarith [ht.2],by linarith [ht.1]⟩
  let x : Fin n→ℝ := fun i ↦ s.obs i ω
  have he : likelihood (fun i ↦ -x i) (-b,-a,t)=likelihood x (a,b,-t) := by
    unfold likelihood
    apply Finset.prod_congr rfl
    intro i _
    simpa using density_neg a b (-t) (x i)
  have he' : likelihood (fun i ↦ -x i) (-p.2.1,-p.1,-p.2.2)=likelihood x p := by
    unfold likelihood
    exact Finset.prod_congr rfl fun i _ ↦ density_neg p.1 p.2.1 p.2.2 (x i)
  change likelihood (fun i ↦ -x i) (-b,-a,t)≤likelihood (fun i ↦ -x i) (-p.2.1,-p.1,-p.2.2)
  rw [he,he']
  exact h.2.2.2 (-t) htc

/-- Reflected both-held mode fit, with a Poisson law of the opposite sign. -/
theorem fixedFace_left_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,a))) (m : EstimatorSequence Ω Param)
    (hm : HeldEndpointsLeftCollisionFits s m) :
    let := poissonLaw_probability 1
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n:ℝ)*((m.estimate n ω).2.2-a))
      atTop (fun η ↦ -fixedFacePoissonOutput (b-a) η) (fun _ ↦ P) (poissonLaw 1) := by
  let := poissonLaw_probability 1
  have H := (fixedFace_right_limit (a:= -b) (b:= -a) (by linarith)
    (negSample s) (negEstimator m) (fixedFace_reflection_fits s m hm)).continuous_comp continuous_neg
  refine H.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun η ↦ ?_)
  · unfold fixedFaceFitOutput negEstimator
    simp only [Function.comp_apply]
    ring
  · change -fixedFacePoissonOutput (-a- -b) η=_
    rw [show -a- -b=b-a by ring]

/-- On an interior sample, a mode at either held endpoint cannot maximize
the likelihood. The right collision has no finite-sample collision atom
(and hence none in the limiting fit indicator). -/
theorem fixedFace_right_no_atom {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (hm : HeldEndpointsFaceFits s m) :
    ∀ᶠ n in atTop,P {ω | (m.estimate n ω).2.2=b}=0 := by
  have hsupp : ∀ᵐ ω ∂P,∀ i,s.obs i ω∈Ioo a b :=
    ae_all_iff.mpr fun i ↦ ((s.law i).ae_iff (p:=fun x ↦ a<x ∧ x<b) (by fun_prop)).mpr
      (collision_right_support hab)
  filter_upwards [hm,eventually_gt_atTop (0:ℕ)] with n hf hn
  rw [show {ω | (m.estimate n ω).2.2=b}={ω | ¬ (m.estimate n ω).2.2≠b} by ext ω; simp,← ae_iff]
  filter_upwards [hf,hsupp] with ω h hx
  let q := m.estimate n ω
  have he : q=(a,b,q.2.2) := Prod.ext h.2.1 (Prod.ext h.2.2.1 rfl)
  have hc : q.2.2∈Icc a b := by
    have hh := h.1
    change q∈domain at hh
    rw [he] at hh
    exact hh.2
  have hmax : ∀ t∈Icc a b,likelihood (fun i : Fin n ↦ s.obs i ω) (a,b,t)≤
      likelihood (fun i : Fin n ↦ s.obs i ω) (a,b,q.2.2) := by
    intro t ht
    rw [← he]
    exact h.2.2.2 t ht
  obtain ⟨i,hi⟩ := fixedFace_mode_observed hn hab (fun i : Fin n ↦ s.obs i ω)
    (fun i ↦ hx i) hc hmax
  change q.2.2≠b
  rw [← hi]
  exact (hx i).2.ne

theorem fixedFace_left_no_atom {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,a))) (m : EstimatorSequence Ω Param)
    (hm : HeldEndpointsLeftCollisionFits s m) :
    ∀ᶠ n in atTop,P {ω | (m.estimate n ω).2.2=a}=0 := by
  have h := fixedFace_right_no_atom (a:= -b) (b:= -a) (by linarith)
    (negSample s) (negEstimator m) (fixedFace_reflection_fits s m hm)
  refine h.mono fun n hn ↦ ?_
  have he : {ω | (m.estimate n ω).2.2=a}={ω | ((negEstimator m).estimate n ω).2.2= -a} := by
    ext ω; simp [negEstimator]
  rw [he]; exact hn

end Asymptotics.Endpoint.Triang
end
