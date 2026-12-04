module

public import Asymptotics.Endpoint.TriangFaceMesh
public import Asymptotics.Endpoint.TriangFaceTransfer
import all Asymptotics.Endpoint.PowerBeta

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal BigOperators

namespace Asymptotics.Endpoint.Triang

theorem faceRoot_map {ι κ : Type*} (S : Finset ι) (e : ι ↪ κ)
    (y : κ → ℝ) {d z : ℝ} (hd : 0<d) (hy : ∀ j∈S,y (e j)<z) :
    faceRoot (S.map e) y d z=faceRoot S (y ∘ e) d z := by
  classical
  by_cases hs : S.Nonempty
  · have hsm : (S.map e).Nonempty := hs.map
    have hym : ∀ j∈S.map e,y j<z := by
      intro j hj
      obtain ⟨k,hk,rfl⟩ := Finset.mem_map.mp hj
      exact hy k hk
    have hr := faceRoot_spec S hs (y ∘ e) hd hy
    have hrm := faceRoot_spec (S.map e) hsm y hd hym
    apply profile_root_unique (S.map e) hsm y hym hrm.1
    · intro j hj
      obtain ⟨k,hk,rfl⟩ := Finset.mem_map.mp hj
      exact hr.1 k hk
    · exact hrm.2
    · simpa only [Finset.sum_map,Function.comp_apply,faceProfileScore] using hr.2
  · have he := Finset.not_nonempty_iff_eq_empty.mp hs
    simp [he,faceRoot]

theorem faceProfile_map {ι κ : Type*} (S : Finset ι) (e : ι ↪ κ)
    (y : κ → ℝ) (d z u : ℝ) :
    faceProfile (S.map e) y d z u=faceProfile S (y ∘ e) d z u := by
  simp only [faceProfile,Finset.sum_map,Function.comp_apply]

theorem facePrefix_predecessors (ω : PoissonSpace) (M : ℕ)
    (hloc : ∀ p : FaceIndex,(p.1:ℝ)<faceLocation ω p ∧ faceLocation ω p<(p.1:ℝ)+1)
    (p : {p // p∈facePrefix ω M}) :
    (Finset.univ.filter (fun q : {p // p∈facePrefix ω M} ↦
      faceLocation ω q.val<faceLocation ω p.val)).map (Function.Embedding.subtype _) =
      faceBefore ω p.val := by
  classical
  ext q
  simp only [Finset.mem_map,Finset.mem_filter,Finset.mem_univ,true_and,
    Function.Embedding.subtype_apply,faceBefore_mem]
  constructor
  · rintro ⟨r,hr,rfl⟩
    have hp := (facePrefix_mem ω M r.val).mp r.property
    refine ⟨?_,hp.2,hr⟩
    by_contra! h
    have hc : (p.val.1:ℝ)+1≤r.val.1 := by exact_mod_cast h
    linarith [(hloc p.val).2,(hloc r.val).1]
  · rintro ⟨hq,hused,hlt⟩
    have hp := (facePrefix_mem ω M p.val).mp p.property
    exact ⟨⟨q,(facePrefix_mem ω M q).mpr ⟨hq.trans_lt hp.1,hused⟩⟩,hlt,rfl⟩

/-- A single augmented output carries the two endpoint coordinates
and the exact face indicator. -/
@[expose] noncomputable def faceFitOutput (b : ℝ) (n : ℕ) (p : Param) : (ℝ × ℝ) × ℝ :=
  (((n:ℝ)*(p.2.1-b),(n:ℝ)*(p.2.2-b)),if p.2.2=p.2.1 then 1 else 0)

open Classical in
@[expose] noncomputable def facePoissonOutput (d : ℝ) (η : PoissonSpace) : (ℝ × ℝ) × ℝ :=
  (((d/2)*(facePoissonArgmax η).1,(d/2)*(facePoissonArgmax η).2),
    if facePoissonAtom η then 1 else 0)

theorem faceFitOutput_measurable (b : ℝ) (n : ℕ) : Measurable (faceFitOutput b n) := by
  unfold faceFitOutput
  refine (by fun_prop : Measurable (fun p : Param ↦ ((n:ℝ)*(p.2.1-b),(n:ℝ)*(p.2.2-b)))).prodMk ?_
  exact measurable_const.piecewise (measurableSet_eq_fun measurable_snd.snd measurable_snd.fst) measurable_const

theorem facePoissonOutput_measurable (d : ℝ) : Measurable (facePoissonOutput d) := by
  unfold facePoissonOutput
  exact ((facePoissonArgmax_measurable.fst.const_mul _).prodMk
    (facePoissonArgmax_measurable.snd.const_mul _)).prodMk
      (measurable_const.piecewise facePoissonAtom_measurable measurable_const)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

@[expose] def faceFitGood {a b : ℝ} (s : IIDSample P (law (a,b,b)))
    (m : EstimatorSequence Ω Param) (M : ℕ) (R : ℝ) (K n : ℕ) (ω : Ω) : Prop :=
  let q := m.estimate n ω
  K+1≤n ∧ |q.1-a|≤1/((K+1:ℕ):ℝ) ∧
  |(n:ℝ)*(q.2.1-b)|≤R ∧
  q.1<q.2.2 ∧ q.2.2≤q.2.1 ∧
  (∀ i : Fin n,q.1<s.obs i ω ∧ s.obs i ω<b ∧ s.obs i ω≤q.2.1) ∧
  (∀ i : Fin n,q.2.2<s.obs i ω → s.obs i ω<q.2.1) ∧
  0<likelihood (fun i : Fin n ↦ s.obs i ω) q ∧
  IsMaxOn (likelihood (fun i : Fin n ↦ s.obs i ω)) domain q ∧
  ∃ i : Fin n,s.obs i ω=q.2.2 ∧
    Edge.scale (2/(b-a)) 1 n*(b-s.obs i ω)∈Ioc 0 (M:ℝ)

/-- The full finite matched sample sequence transfers both coordinates
and the exact collision indicator to the reference Poisson winner. -/
theorem faceMatched_output_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (M : ℕ) (R : ℝ) (η : PoissonSpace)
    (hloc : ∀ p : FaceIndex,(p.1:ℝ)<faceLocation η p ∧ faceLocation η p<(p.1:ℝ)+1)
    (hdist : Function.Injective (faceLocation η))
    (hw : facePoissonWins η (facePoissonWinner η))
    (hwin : (facePoissonWinner η).1<M)
    {K N : ℕ → ℕ} (hK : Tendsto K atTop atTop)
    (ω : ℕ → Ω)
    (hgood : ∀ n,faceFitGood s m M R (K n) (N n) (ω n))
    (hcount : ∀ n,faceMeshSampleCounts (M:=M) (K:=K n+1) s (N n) (ω n)=
      poissonCellCounts 1 (faceMeshPartition M (K n+1)) η) :
    Tendsto (fun n ↦ faceFitOutput b (N n) (m.estimate (N n) (ω n))) atTop
      (𝓝 (facePoissonOutput (b-a) η)) := by
  classical
  let ι := {p // p∈facePrefix η M}
  let t := (b-a)/2
  have ht : 0<t := by dsimp [t]; linarith
  let Y (p : ι) := t*faceLocation η p.val
  let j₀ : ι := ⟨facePoissonWinner η,(facePrefix_mem η M _).mpr ⟨hwin,hw.1⟩⟩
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
  have ha : Tendsto (fun n ↦ (q (σ n)).1) atTop (𝓝 a) := by
    apply tendsto_iff_norm_sub_tendsto_zero.mpr
    simp only [Real.norm_eq_abs]
    have hh : Tendsto (fun n ↦ 1/((K (σ n)+1:ℕ):ℝ)) atTop (𝓝 0) := by
      have h : Tendsto (fun n ↦ ((K (σ n)+1:ℕ):ℝ)) atTop atTop :=
        (tendsto_natCast_atTop_atTop (R:=ℝ)).comp ((tendsto_add_atTop_nat 1).comp (hK.comp hσ))
      exact h.inv_tendsto_atTop.congr fun n ↦ by rw [one_div]; rfl
    exact tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hh
      (fun _ ↦ abs_nonneg _) (fun n ↦ (hgood (σ n)).2.1)
  have hmode (n : ℕ) : ∃ j : ι,x n (e n j)=(q (σ n)).2.2 := by
    obtain ⟨i,hi,hw⟩ := (hgood (σ n)).2.2.2.2.2.2.2.2.2
    obtain ⟨j,hj⟩ := hcover n i hw
    exact ⟨j,by rw [hj]; exact hi⟩
  choose k hk using hmode
  let S (j : ι) := Finset.univ.filter (fun i ↦ Y i<Y j)
  have hroot (j : ι) : faceRoot (S j) Y (b-a) (Y j)=t*facePoissonRoot η j.val := by
    let T := Finset.univ.filter (fun i : ι ↦ faceLocation η i.val<faceLocation η j.val)
    have heq : S j=T := by
      ext i
      simp only [S,T,Finset.mem_filter,Finset.mem_univ,true_and,Y]
      exact (mul_lt_mul_iff_of_pos_left ht)
    rw [heq,show b-a=t*2 by dsimp [t]; ring]
    have hT (i : ι) (hi : i∈T) : faceLocation η i.val<faceLocation η j.val :=
      (Finset.mem_filter.mp hi).2
    rw [show Y=(fun i : ι ↦ t*faceLocation η i.val) from rfl,faceRoot_scale T _ ht (by norm_num) hT]
    congr 1
    unfold facePoissonRoot
    rw [← facePrefix_predecessors η M hloc j,faceRoot_map T (Function.Embedding.subtype _) _
      (by norm_num) hT]
    rfl
  have hvalue (j : ι) : faceProfile (S j) Y (b-a) (Y j) (faceRoot (S j) Y (b-a) (Y j)) =
      facePoissonValue η j.val := by
    let T := Finset.univ.filter (fun i : ι ↦ faceLocation η i.val<faceLocation η j.val)
    have heq : S j=T := by
      ext i
      simp only [S,T,Finset.mem_filter,Finset.mem_univ,true_and,Y]
      exact mul_lt_mul_iff_of_pos_left ht
    rw [hroot,heq,show b-a=t*2 by dsimp [t]; ring]
    change faceProfile T (fun i : ι ↦ t*faceLocation η i.val) (t*2)
      (t*faceLocation η j.val) (t*facePoissonRoot η j.val)=_
    rw [faceProfile_scale _ _ ht]
    unfold facePoissonValue
    rw [← facePrefix_predecessors η M hloc j,faceProfile_map]
    rfl
  have huniq (j : ι) (hj : j≠j₀) :
      faceProfile (S j) Y (b-a) (Y j) (faceRoot (S j) Y (b-a) (Y j)) <
      faceProfile (S j₀) Y (b-a) (Y j₀) (faceRoot (S j₀) Y (b-a) (Y j₀)) := by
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
    have hx := ((hgood (σ n)).2.2.2.2.2.1 i).2.1
    exact ⟨mul_pos hs (sub_pos.mpr hx),
      (mul_le_mul_of_nonneg_left (by dsimp [x] at hi; linarith) hs.le).trans (he n j).1.2⟩
  have hfit : ∀ᶠ n in atTop,
      (∀ i,(q (σ n)).1<x n i ∧ x n i≤b ∧ x n i≤(q (σ n)).2.1) ∧
      (∀ i,x n (e n (k n))<x n i → x n i<(q (σ n)).2.1) ∧
      IsMaxOn (likelihood (x n)) domain ((q (σ n)).1,(q (σ n)).2.1,x n (e n (k n))) := by
    apply Eventually.of_forall
    intro n
    have hg := hgood (σ n)
    rw [hk n]
    exact ⟨fun i ↦ ⟨(hg.2.2.2.2.2.1 i).1,(hg.2.2.2.2.2.1 i).2.1.le,
      (hg.2.2.2.2.2.1 i).2.2⟩,hg.2.2.2.2.2.2.1,hg.2.2.2.2.2.2.2.2.1⟩
  have hlim := faceSample_matched_limit Y (fun i j h ↦ Subtype.ext (hdist
    ((mul_left_cancel₀ ht.ne') h))) (hN.comp hσ) x e hab ha hy k j₀ huniq
    (Eventually.of_forall fun n ↦ abs_le.mp (hgood (σ n)).2.2.1) hcov hfit
  have hu := hlim.2
  rw [hroot] at hu
  have hv : Tendsto (fun n ↦ (N (σ n):ℝ)*((q (σ n)).2.2-b)) atTop
      (𝓝 (-Y j₀)) := by
    refine (hy j₀).neg.congr' ?_
    filter_upwards [hlim.1] with n hn
    rw [← hk n,hn]
    ring
  have hord : ∀ᶠ n in atTop,∀ i j : ι,Y i<Y j ↔ x n (e n j)<x n (e n i) := by
    apply eventually_all.mpr
    intro i
    apply eventually_all.mpr
    intro j
    rcases eq_or_ne i j with rfl|h
    · exact Eventually.of_forall fun _ ↦ by simp
    · rcases lt_or_gt_of_ne (fun he ↦ h (Subtype.ext (hdist
        ((mul_left_cancel₀ ht.ne') he)))) with hij|hji
      · filter_upwards [(hy i).eventually_lt (hy j) hij] with n hh
        have hs : 0<(N (σ n):ℝ) := Nat.cast_pos.mpr (hNpos n)
        have hh' := lt_of_mul_lt_mul_left hh hs.le
        exact iff_of_true hij (by linarith)
      · filter_upwards [(hy j).eventually_lt (hy i) hji] with n hh
        have hs : 0<(N (σ n):ℝ) := Nat.cast_pos.mpr (hNpos n)
        have hh' := lt_of_mul_lt_mul_left hh hs.le
        exact iff_of_false (not_lt_of_ge hji.le) (by linarith)
  have hatom : ∀ᶠ n in atTop, ((q (σ n)).2.2=(q (σ n)).2.1) ↔ facePoissonAtom η := by
    filter_upwards [hlim.1,hcov,hord] with n hn hc ho
    have hg := hgood (σ n)
    have hmax := face_atom_iff_max_mode (hNpos n) hg.2.2.2.1 hg.2.2.2.2.1
      (x n) hg.2.2.2.2.2.2.2.1 hg.2.2.2.2.2.2.2.2.1
    rw [hmax]
    have hmode := hk n
    rw [hn] at hmode
    -- Every observation above this mode lies in the matched window.
    have hT : facePoissonAtom η ↔ ∀ j : ι,¬Y j<Y j₀ := by
      unfold facePoissonAtom
      change faceBefore η j₀.val=∅ ↔ _
      rw [← facePrefix_predecessors η M hloc j₀]
      simp only [Finset.map_eq_empty,Finset.filter_eq_empty_iff,Finset.mem_univ,true_implies,Y,
        mul_lt_mul_iff_of_pos_left ht]
      exact ⟨fun h j ↦ h (x:=j),fun h j ↦ h j⟩
    rw [hT]
    constructor
    · intro h j hj
      exact (not_lt_of_ge (h.2 (e n j))) (hmode ▸ (ho j j₀).mp hj)
    · intro h
      refine ⟨⟨e n j₀,hmode⟩,fun i ↦ ?_⟩
      by_contra! hi
      obtain ⟨j,hj⟩ := hc j₀ i (by rwa [hmode])
      exact h j ((ho j j₀).mpr (by rwa [hj,hmode]))
  have hI : Tendsto (fun n ↦ if (q (σ n)).2.2=(q (σ n)).2.1 then (1:ℝ) else 0)
      atTop (𝓝 (if facePoissonAtom η then 1 else 0)) :=
    tendsto_const_nhds.congr' (hatom.mono fun n h ↦ by simp only [h])
  apply (tendsto_add_atTop_iff_nat n₀).mp
  change Tendsto (fun n ↦ faceFitOutput b (N (σ n)) (q (σ n))) atTop
    (𝓝 (facePoissonOutput (b-a) η))
  have h := (hu.prodMk_nhds hv).prodMk_nhds hI
  convert h using 1
  · rfl
  · unfold facePoissonOutput facePoissonArgmax
    dsimp [Y,j₀,t]
    congr 1
    congr 1
    ring

/-- The sample good events have arbitrarily high eventual probability,
uniformly in the choice of fixed mesh, after choosing a compact bound. -/
theorem faceFitGood_probability [IsProbabilityMeasure P] {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (hm : FaceGlobalFits s m) {ε : ℝ≥0∞} (hε : 0<ε) :
    ∃ R : ℝ, 0≤R ∧ ∀ M : ℕ, (2/(b-a))*R≤M → ∀ K : ℕ,
      ∀ᶠ n in atTop,P {ω | ¬faceFitGood s m M R K n ω}<ε := by
  obtain ⟨R,hR,hRtail⟩ := face_right_tight hab s m hm (ε/2)
    (ENNReal.div_pos_iff.mpr ⟨hε.ne',by simp⟩)
  refine ⟨R,hR,?_⟩
  intro M hM K
  let δ := min ((b-a)/4) (1/((K+1:ℕ):ℝ))
  have hδ : 0<δ := lt_min (by positivity) (by positivity)
  have hc := face_global_consistency hab s m hm
  rw [Consistent,tendstoInMeasure_iff_dist] at hc
  have htail := (hc δ hδ).eventually (Iio_mem_nhds
    (ENNReal.div_pos_iff.mpr ⟨hε.ne',by simp⟩ : 0<ε/2))
  have hsupp : ∀ᵐ ω ∂P,∀ i,s.obs i ω∈Ioo a b :=
    ae_all_iff.mpr fun i ↦ ((s.law i).ae_iff (p:=fun x ↦ a<x ∧ x<b) (by fun_prop)).mpr
      (collision_right_support hab)
  filter_upwards [hRtail,htail,hm,eventually_ge_atTop (K+1)] with n hRt hct hfit hn
  have hnpos : 0<n := by omega
  let G := {ω | δ≤dist (m.estimate n ω) (a,b,b)}
  let H := {ω | R < ‖((n:ℝ)*((m.estimate n ω).2.1-b),
      (n:ℝ)*((m.estimate n ω).2.2-b))‖}
  have hsub : {ω | ¬faceFitGood s m M R K n ω} ≤ᵐ[P] G∪H := by
    filter_upwards [hfit,hsupp] with ω hf hx
    intro hbad
    by_contra hnot
    have hdist : dist (m.estimate n ω) (a,b,b)<δ :=
      lt_of_not_ge fun h ↦ hnot (Or.inl h)
    have hright : ‖((n:ℝ)*((m.estimate n ω).2.1-b),
        (n:ℝ)*((m.estimate n ω).2.2-b))‖≤R :=
      le_of_not_gt fun h ↦ hnot (Or.inr h)
    apply hbad
    unfold faceFitGood
    generalize he : m.estimate n ω = p at hf hdist hright ⊢
    rcases p with ⟨A,U,C⟩
    have hdom := hf.1
    change A<U ∧ A≤C ∧ C≤U at hdom
    rw [dist_eq_norm,Prod.norm_def,Real.norm_eq_abs,Prod.norm_def,Real.norm_eq_abs,
      Real.norm_eq_abs] at hdist
    have hA : |A-a|<δ := (le_max_left _ _).trans_lt hdist
    have hC : |C-b|<δ := (le_max_right _ _).trans_lt ((le_max_right _ _).trans_lt hdist)
    have haC : A<C := by
      have hδ' : δ≤(b-a)/4 := min_le_left _ _
      linarith [(abs_lt.mp hA).2,(abs_lt.mp hC).1]
    have hAb : |A-a|≤1/((K+1:ℕ):ℝ) := hA.le.trans (min_le_right _ _)
    rw [Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs] at hright
    have hU : |(n:ℝ)*(U-b)|≤R := (le_max_left _ _).trans hright
    have hCv : |(n:ℝ)*(C-b)|≤R := (le_max_right _ _).trans hright
    let x : Fin n → ℝ := fun i ↦ s.obs i ω
    have htpos (i : Fin n) : 0<density (a,b,b) (x i) :=
      domain_density_positive (q:=(a,b,b)) ⟨hab,hab.le,le_rfl⟩ (hx i).1 (hx i).2
    have hpos : 0<likelihood x (A,U,C) :=
      (Finset.prod_pos fun i _ ↦ htpos i).trans_le
        (hf.2 (show (a,b,b)∈domain from ⟨hab,hab.le,le_rfl⟩))
    have hfeas := feasible_left_strict haC hdom.2.2 hpos
    have hstrict (i : Fin n) (hi : C<x i) : x i<U := by
      by_contra! h
      have heq : x i=U := le_antisymm (hfeas i).2 h
      have hz : density (A,U,C) (x i)=0 := by
        rw [falling_correction haC (hi.trans_le (hfeas i).2) hi (hfeas i).2,heq,sub_self,
          zero_div,mul_zero,zero_mul]
      exact hpos.ne' (Finset.prod_eq_zero (Finset.mem_univ i) hz)
    have hmode : ∃ i : Fin n,x i=C := by
      rcases hdom.2.2.eq_or_lt with h|h
      · have hh := hf.2
        rw [h] at hh
        exact (face_at_sample_max hnpos (haC.trans_le h.le) x
          (fun i ↦ hfeas i) hh).imp fun i hi ↦ hi.trans h.symm
      · exact interior_mode_observed hnpos haC h x
          (fun i ↦ ⟨(hfeas i).1,if hi:C<x i then hstrict i hi else (le_of_not_gt hi).trans_lt h⟩) hf.2
    refine ⟨hn,hAb,hU,haC,hdom.2.2,fun i ↦ ⟨(hfeas i).1,(hx i).2,(hfeas i).2⟩,
      hstrict,hpos,hf.2,?_⟩
    obtain ⟨i,hi⟩ := hmode
    refine ⟨i,hi,?_⟩
    have hscale : 0<Edge.scale (2/(b-a)) 1 n := by
      rw [face_scale_one]
      positivity
    refine ⟨mul_pos hscale (sub_pos.mpr (hx i).2),?_⟩
    rw [face_scale_one,show s.obs i ω=C from hi]
    calc
      _ = (2/(b-a))*(-((n:ℝ)*(C-b))) := by ring
      _ ≤ (2/(b-a))*R := mul_le_mul_of_nonneg_left (by linarith [(abs_le.mp hCv).1]) (by positivity)
      _ ≤ M := hM
  exact (measure_mono_ae hsub).trans_lt
    ((measure_union_le G H).trans_lt (by
      have hh : P G+P H<ε/2+ε/2 := ENNReal.add_lt_add hct hRt
      rwa [ENNReal.add_halves] at hh))

/-- Accept a count vector if some good sample (of sufficiently large
size) with those counts has its augmented fit in the specified event.
No maximizer selector is used for this acceptance rule. -/
@[expose] def faceMeshAccept {a b : ℝ} (s : IIDSample P (law (a,b,b)))
    (m : EstimatorSequence Ω Param) (M : ℕ) (R : ℝ) (K : ℕ)
    (D : Set ((ℝ × ℝ) × ℝ)) : Set (Fin M × Option (Fin (K+1)) → ℕ) :=
  {z | ∃ n ω,faceFitGood s m M R K n ω ∧ faceMeshSampleCounts s n ω=z ∧
    faceFitOutput b n (m.estimate n ω)∈D}

theorem faceMeshAccept_robust {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (M : ℕ) (R : ℝ) (η : PoissonSpace)
    (hloc : ∀ p : FaceIndex,(p.1:ℝ)<faceLocation η p ∧ faceLocation η p<(p.1:ℝ)+1)
    (hdist : Function.Injective (faceLocation η))
    (hw : facePoissonWins η (facePoissonWinner η))
    (hwin : (facePoissonWinner η).1<M)
    (D : Set ((ℝ × ℝ) × ℝ))
    (hD : facePoissonOutput (b-a) η∉closure D) :
    ∀ᶠ K in atTop,poissonCellCounts 1 (faceMeshPartition M (K+1)) η∉
      faceMeshAccept s m M R K D := by
  classical
  by_contra h
  have hf : ∃ᶠ K in atTop,poissonCellCounts 1 (faceMeshPartition M (K+1)) η∈
      faceMeshAccept s m M R K D := (not_eventually.mp h).mono fun _ h ↦ not_not.mp h
  obtain ⟨K,hK,hbad⟩ := extraction_of_frequently_atTop hf
  choose N ω hg hc hD' using fun n ↦ hbad n
  have hlim := faceMatched_output_limit hab s m M R η hloc hdist hw hwin
    hK.tendsto_atTop ω hg hc
  have hnot := hlim.eventually (isClosed_closure.isOpen_compl.mem_nhds hD)
  obtain ⟨n,hn⟩ := hnot.exists
  exact hn (subset_closure (hD' n))

/-- Upper rectangle probability bound, with the mesh chosen after the
compact cutoff. The complement event gives the matching lower bound. -/
theorem faceOutput_rectangle_upper [IsProbabilityMeasure P] {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : FaceGlobalFits s m)
    (B : Set ℝ) (hB : MeasurableSet B)
    (hBn : gaussianReal 0 ((b-a)^2).toNNReal (frontier B)=0)
    (D : Set ((ℝ × ℝ) × ℝ))
    (hDn : (poissonLaw 1) ((facePoissonOutput (b-a)) ⁻¹' frontier D)=0)
    {ε : ℝ} (hε : 0<ε) :
    ∀ᶠ n in atTop,
      P.real ({ω | faceFitOutput b n (m.estimate n ω)∈D} ∩
        {ω | rate n*((m.estimate n ω).1-a)∈B}) ≤
      (poissonLaw 1).real ((facePoissonOutput (b-a)) ⁻¹' D) *
        (gaussianReal 0 ((b-a)^2).toNNReal).real B+4*ε := by
  classical
  let μ := poissonLaw 1
  letI := poissonLaw_probability 1
  let T := facePoissonOutput (b-a)
  let Q := gaussianReal 0 ((b-a)^2).toNNReal
  have hT := facePoissonOutput_measurable (b-a)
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
  obtain ⟨R,hR,hgood⟩ := faceFitGood_probability hab s m hm (ENNReal.ofReal_pos.mpr hε)
  let W (M : ℕ) : Set PoissonSpace := {η | (facePoissonWinner η).1<M}
  have hW (M : ℕ) : MeasurableSet (W M) :=
    facePoissonWinner_measurable.fst (measurableSet_Iio)
  have hWlim : Tendsto (fun M ↦ μ (W M)ᶜ) atTop (𝓝 0) :=
    tendsto_measure_compl_of_ae_eventually hW
      (ae_of_all _ fun η ↦ eventually_gt_atTop (facePoissonWinner η).1)
  have hMlarge : ∀ᶠ M : ℕ in atTop,(2/(b-a))*R≤(M:ℝ) :=
    (tendsto_natCast_atTop_atTop (R:=ℝ)).eventually (eventually_ge_atTop _)
  obtain ⟨M,hM,hWsmall⟩ := (hMlarge.and (hWlim.eventually
    (Iio_mem_nhds (ENNReal.ofReal_pos.mpr hε)))).exists
  let E K := faceMeshAccept s m M R K D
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
      face_poisson_location_distinct,facePoissonWinner_spec] with η hloc hdist hw
    by_cases hD : T η∈closure D
    · exact Eventually.of_forall fun _ ↦ Or.inl (Or.inl hD)
    by_cases hwin : η∈W M
    · have hh := faceMeshAccept_robust hab s m M R η (fun p ↦ hloc p.1 p.2)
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
  have hlim := faceMesh_rectangle (Nat.succ_pos K) hab s m hm (E K) B hB hBn
  have htail := hgood M hM K
  have hrect := hlim.eventually (Iio_mem_nhds
    (show μ.real (V K)*Q.real B<μ.real (V K)*Q.real B+ε by linarith))
  filter_upwards [htail,hrect] with n hbad hrect
  have hsub : {ω | faceFitOutput b n (m.estimate n ω)∈D} ∩
      {ω | rate n*((m.estimate n ω).1-a)∈B} ⊆
      ({ω | faceMeshSampleCounts s n ω∈E K} ∩
        {ω | rate n*((m.estimate n ω).1-a)∈B}) ∪
        {ω | ¬faceFitGood s m M R K n ω} := by
    intro ω hω
    by_cases h : faceFitGood s m M R K n ω
    · exact Or.inl ⟨⟨n,ω,h,rfl,hω.1⟩,hω.2⟩
    · exact Or.inr h
  have hbadreal : P.real {ω | ¬faceFitGood s m M R K n ω}<ε := by
    have := (ENNReal.toReal_lt_toReal (measure_ne_top _ _) ENNReal.ofReal_ne_top).mpr hbad
    rwa [ENNReal.toReal_ofReal hε.le] at this
  have hQr : Q.real B≤1 := measureReal_le_one
  have hQnon : 0≤Q.real B := measureReal_nonneg
  have hprod : μ.real (V K)*Q.real B≤μ.real (T ⁻¹' D)*Q.real B+2*ε := by
    have hh := mul_le_mul_of_nonneg_right hVr hQnon
    have he := mul_le_mul_of_nonneg_left hQr (by positivity : 0≤2*ε)
    linarith
  change P.real _ ≤ μ.real (T ⁻¹' D)*Q.real B+4*ε
  exact (measureReal_mono hsub).trans ((measureReal_union_le _ _).trans
    (by linarith [hrect,hbadreal,hprod]))

theorem faceOutput_rectangle [IsProbabilityMeasure P] {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : FaceGlobalFits s m)
    (B : Set ℝ) (hB : MeasurableSet B)
    (hBn : gaussianReal 0 ((b-a)^2).toNNReal (frontier B)=0)
    (D : Set ((ℝ × ℝ) × ℝ)) (hD : MeasurableSet D)
    (hDn : (poissonLaw 1) ((facePoissonOutput (b-a)) ⁻¹' frontier D)=0) :
    Tendsto (fun n ↦ P.real ({ω | faceFitOutput b n (m.estimate n ω)∈D} ∩
        {ω | rate n*((m.estimate n ω).1-a)∈B})) atTop
      (𝓝 ((poissonLaw 1).real ((facePoissonOutput (b-a)) ⁻¹' D) *
        (gaussianReal 0 ((b-a)^2).toNNReal).real B)) := by
  let μ := poissonLaw 1
  letI := poissonLaw_probability 1
  let Q := gaussianReal 0 ((b-a)^2).toNNReal
  let T := facePoissonOutput (b-a)
  let f n ω := faceFitOutput b n (m.estimate n ω)
  let X n ω := rate n*((m.estimate n ω).1-a)
  have hcomp : μ.real (T ⁻¹' Dᶜ)=1-μ.real (T ⁻¹' D) := by
    rw [preimage_compl,measureReal_compl
      (facePoissonOutput_measurable _ hD),probReal_univ]
  have hBlim : Tendsto (fun n ↦ P.real (X n ⁻¹' B)) atTop (𝓝 (Q.real B)) := by
    have h := faceMesh_rectangle (M:=0) (K:=1) (by omega) hab s m hm univ B hB hBn
    simp only [mem_univ,Set.setOf_true,univ_inter,probReal_univ,one_mul] at h
    exact h.congr fun n ↦ rfl
  have hsplit (n : ℕ) :
      P.real (f n ⁻¹' D ∩ X n ⁻¹' B)+P.real (f n ⁻¹' Dᶜ ∩ X n ⁻¹' B)=
      P.real (X n ⁻¹' B) := by
    have hf : AEMeasurable (f n) P := (faceFitOutput_measurable b n).comp_aemeasurable
      (m.measurable_estimate n).aemeasurable
    have hX : AEMeasurable (X n) P := by
      have := m.measurable_estimate n
      unfold X
      fun_prop
    have hdis : Disjoint (f n ⁻¹' D ∩ X n ⁻¹' B) (f n ⁻¹' Dᶜ ∩ X n ⁻¹' B) :=
      Set.disjoint_left.mpr fun ω h₁ h₂ ↦ h₂.1 h₁.1
    rw [← measureReal_union₀' ((hf.nullMeasurable hD).inter (hX.nullMeasurable hB)) hdis.aedisjoint]
    congr 1
    ext ω
    by_cases h : f n ω∈D <;> simp [h]
  change Tendsto (fun n ↦ P.real (f n ⁻¹' D ∩ X n ⁻¹' B)) atTop
    (𝓝 (μ.real (T ⁻¹' D)*Q.real B))
  apply tendsto_order.2
  constructor
  · intro t ht
    let ε := (μ.real (T ⁻¹' D)*Q.real B-t)/6
    have hε : 0<ε := by dsimp [ε]; linarith
    have hupper := faceOutput_rectangle_upper hab s m hm B hB hBn Dᶜ
      (by rwa [frontier_compl]) hε
    filter_upwards [hupper,hBlim.eventually (Ioi_mem_nhds (show Q.real B-ε<Q.real B by linarith))]
      with n hu hl
    change P.real (f n ⁻¹' Dᶜ ∩ X n ⁻¹' B)≤μ.real (T ⁻¹' Dᶜ)*Q.real B+4*ε at hu
    rw [hcomp,sub_mul,one_mul] at hu
    have hh := hsplit n
    rw [preimage_compl] at hh
    dsimp [ε] at hu hl
    linarith
  · intro t ht
    let ε := (t-μ.real (T ⁻¹' D)*Q.real B)/5
    have hε : 0<ε := by dsimp [ε]; linarith
    filter_upwards [faceOutput_rectangle_upper hab s m hm B hB hBn D hDn hε] with n h
    change P.real (f n ⁻¹' D ∩ X n ⁻¹' B)≤μ.real (T ⁻¹' D)*Q.real B+4*ε at h
    dsimp [ε] at h
    linarith

/-- Full mixed-rate limit, augmented with the exact endpoint-mode
collision indicator. The Gaussian and Poisson outputs are independent. -/
theorem face_global_augmented_limit [IsProbabilityMeasure P] {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : FaceGlobalFits s m) :
    letI := poissonLaw_probability 1
    let F := (poissonLaw 1).map (facePoissonOutput (b-a))
    letI := (Measure.isProbabilityMeasure_map_iff (facePoissonOutput_measurable (b-a)).aemeasurable).mpr
      (poissonLaw_probability 1)
    TendstoInDistribution (fun n ω ↦ (rate n*((m.estimate n ω).1-a),
      faceFitOutput b n (m.estimate n ω))) atTop id (fun _ ↦ P)
      ((gaussianReal 0 ((b-a)^2).toNNReal).prod F) := by
  letI := poissonLaw_probability 1
  let T := facePoissonOutput (b-a)
  let F := (poissonLaw 1).map T
  letI : IsProbabilityMeasure F := (Measure.isProbabilityMeasure_map_iff
    (facePoissonOutput_measurable (b-a)).aemeasurable).mpr inferInstance
  let Q := gaussianReal 0 ((b-a)^2).toNNReal
  let X n ω := rate n*((m.estimate n ω).1-a)
  let Y n ω := faceFitOutput b n (m.estimate n ω)
  have hX (n : ℕ) : AEMeasurable (X n) P := by
    have := m.measurable_estimate n
    unfold X
    fun_prop
  have hY (n : ℕ) : AEMeasurable (Y n) P :=
    (faceFitOutput_measurable b n).comp_aemeasurable (m.measurable_estimate n).aemeasurable
  have hXY n := (hX n).prodMk (hY n)
  refine ⟨hXY,measurable_id.aemeasurable,?_⟩
  let μ (n : ℕ) : ProbabilityMeasure (ℝ × ((ℝ × ℝ) × ℝ)) :=
    ⟨P.map (fun ω ↦ (X n ω,Y n ω)),inferInstance⟩
  let q : ProbabilityMeasure (ℝ × ((ℝ × ℝ) × ℝ)) := ⟨Q.prod F,inferInstance⟩
  have hq : (⟨(Q.prod F).map id,inferInstance⟩ :
      ProbabilityMeasure (ℝ × ((ℝ × ℝ) × ℝ)))=q := Subtype.ext Measure.map_id
  rw [hq]
  change Tendsto μ atTop (𝓝 q)
  let S := {s : Set ℝ | MeasurableSet s ∧ Q (frontier s)=0}
  let V := {s : Set ((ℝ × ℝ) × ℝ) | MeasurableSet s ∧ F (frontier s)=0}
  have hS : IsPiSystem S := by
    intro a ha b hb _
    exact ⟨ha.1.inter hb.1,measure_mono_null (frontier_inter_subset a b)
      (measure_union_null (measure_mono_null inter_subset_left ha.2)
        (measure_mono_null inter_subset_right hb.2))⟩
  have hV : IsPiSystem V := by
    intro a ha b hb _
    exact ⟨ha.1.inter hb.1,measure_mono_null (frontier_inter_subset a b)
      (measure_union_null (measure_mono_null inter_subset_left ha.2)
        (measure_mono_null inter_subset_right hb.2))⟩
  apply (hS.prod hV).tendsto_probabilityMeasure_of_tendsto_of_mem
  · rintro _ ⟨_,⟨ha,_⟩,_,⟨hb,_⟩,rfl⟩
    exact ha.prod hb
  · intro U hU x hx
    obtain ⟨v,hv,w,hw,hsub⟩ := mem_nhds_prod_iff.mp (hU.mem_nhds hx)
    obtain ⟨r,hr,hrsub⟩ := Metric.mem_nhds_iff.mp hv
    obtain ⟨t,ht,htsub⟩ := Metric.mem_nhds_iff.mp hw
    obtain ⟨r',hr',hrnull⟩ := exists_null_frontier_thickening Q {x.1} hr
    obtain ⟨t',ht',htnull⟩ := exists_null_frontier_thickening F {x.2} ht
    rw [Metric.thickening_singleton] at hrnull htnull
    refine ⟨Metric.ball x.1 r' ×ˢ Metric.ball x.2 t',
      ⟨_,⟨Metric.isOpen_ball.measurableSet,hrnull⟩,_,⟨Metric.isOpen_ball.measurableSet,htnull⟩,rfl⟩,
      mem_nhds_prod_iff.mpr ⟨_,Metric.ball_mem_nhds _ hr'.1,_,Metric.ball_mem_nhds _ ht'.1,subset_rfl⟩,?_⟩
    exact (prod_mono ((Metric.ball_subset_ball hr'.2.le).trans hrsub)
      ((Metric.ball_subset_ball ht'.2.le).trans htsub)).trans hsub
  · rintro _ ⟨B,⟨hB,hBn⟩,D,⟨hD,hDn⟩,rfl⟩
    have hDn' : (poissonLaw 1) (T ⁻¹' frontier D)=0 := by
      rw [← Measure.map_apply (facePoissonOutput_measurable _) isClosed_frontier.measurableSet]
      exact hDn
    have ht := faceOutput_rectangle hab s m hm B hB hBn D hD hDn'
    have hrect : Tendsto (fun n ↦ (μ n : Measure _).real (B ×ˢ D)) atTop
        (𝓝 ((q : Measure _).real (B ×ˢ D))) := by
      change Tendsto _ _ (𝓝 ((Q.prod F).real (B ×ˢ D)))
      rw [measureReal_prod_prod,show F.real D=(poissonLaw 1).real (T ⁻¹' D) from
        map_measureReal_apply (facePoissonOutput_measurable _) hD,mul_comm]
      refine ht.congr fun n ↦ ?_
      change _ = (P.map (fun ω ↦ (X n ω,Y n ω))).real (B ×ˢ D)
      rw [measureReal_def,measureReal_def,Measure.map_apply_of_aemeasurable (hXY n) (hB.prod hD)]
      congr 1
      congr 1
      ext ω
      exact and_comm
    simpa only [ProbabilityMeasure.toNNReal_measureReal_eq_coeFn] using tendsto_real_toNNReal hrect

/-- The requested all-free global mixed-rate asymptotic distribution at
the right-triangle face, in physical (not unit-intensity) coordinates. -/
theorem face_global_joint_limit [IsProbabilityMeasure P] {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : FaceGlobalFits s m) :
    letI := facePoissonArgmaxLaw_probability (b-a)
    TendstoInDistribution (fun n ω ↦ (rate n*((m.estimate n ω).1-a),
      (n:ℝ)*((m.estimate n ω).2.1-b),(n:ℝ)*((m.estimate n ω).2.2-b)))
      atTop id (fun _ ↦ P)
      ((gaussianReal 0 ((b-a)^2).toNNReal).prod (facePoissonArgmaxLaw (b-a))) := by
  letI := poissonLaw_probability 1
  letI := facePoissonArgmaxLaw_probability (b-a)
  let T := facePoissonOutput (b-a)
  let F := (poissonLaw 1).map T
  letI : IsProbabilityMeasure F := (Measure.isProbabilityMeasure_map_iff
    (facePoissonOutput_measurable (b-a)).aemeasurable).mpr inferInstance
  let Q := gaussianReal 0 ((b-a)^2).toNNReal
  let f : ℝ × ((ℝ × ℝ) × ℝ) → ℝ × (ℝ × ℝ) := fun x ↦ (x.1,x.2.1)
  have h := (face_global_augmented_limit hab s m hm).continuous_comp
    (g:=f) (by unfold f; fun_prop)
  have hf : F.map Prod.fst=facePoissonArgmaxLaw (b-a) := by
    unfold F
    rw [Measure.map_map measurable_fst (facePoissonOutput_measurable _)]
    rfl
  have hmap : (Q.prod F).map f=Q.prod (facePoissonArgmaxLaw (b-a)) := by
    rw [show f=Prod.map id Prod.fst from rfl,← Measure.map_prod_map _ _ measurable_id measurable_fst,Measure.map_id,hf]
  refine ⟨h.forall_aemeasurable,measurable_id.aemeasurable,?_⟩
  have he : (⟨(Q.prod F).map (f ∘ id),inferInstance⟩ : ProbabilityMeasure (ℝ × (ℝ × ℝ))) =
    ⟨(Q.prod (facePoissonArgmaxLaw (b-a))).map id,inferInstance⟩ := Subtype.ext (by
      change (Q.prod F).map f=(Q.prod (facePoissonArgmaxLaw (b-a))).map id
      rw [hmap,Measure.map_id])
  exact he ▸ h.tendsto

/-- Unlike coordinate convergence alone, the strict-gap transfer
proves convergence of the exact face atom. -/
theorem face_global_atom_limit [IsProbabilityMeasure P] {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : FaceGlobalFits s m) :
    Tendsto (fun n ↦ P.real {ω | (m.estimate n ω).2.2=(m.estimate n ω).2.1})
      atTop (𝓝 facePoissonAtomProbability) := by
  classical
  let D : Set ((ℝ × ℝ) × ℝ) := univ ×ˢ Ioi (1/2:ℝ)
  have hD : MeasurableSet D := MeasurableSet.univ.prod measurableSet_Ioi
  have hn : (poissonLaw 1) (facePoissonOutput (b-a) ⁻¹' frontier D)=0 := by
    have he : facePoissonOutput (b-a) ⁻¹' frontier D=∅ := by
      ext η
      dsimp only [D]
      rw [frontier_prod_eq]
      by_cases h : facePoissonAtom η <;>
        simp [facePoissonOutput,h,frontier_Ioi] <;> norm_num
    rw [he,measure_empty]
  have h := faceOutput_rectangle hab s m hm univ MeasurableSet.univ (by simp) D hD hn
  simp only [Set.mem_univ,Set.setOf_true,inter_univ,probReal_univ,mul_one] at h
  have he : facePoissonOutput (b-a) ⁻¹' D={η | facePoissonAtom η} := by
    ext η
    by_cases h : facePoissonAtom η <;> simp [D,facePoissonOutput,h] <;> norm_num
  rw [he] at h
  refine h.congr fun n ↦ ?_
  congr 1
  ext ω
  by_cases h : (m.estimate n ω).2.2=(m.estimate n ω).2.1 <;>
    simp [D,faceFitOutput,h] <;> norm_num

/-- Reflection of the joint right-endpoint/mode law. -/
@[expose] noncomputable def facePoissonReflectLaw (d : ℝ) : Measure (ℝ × ℝ) :=
  (facePoissonArgmaxLaw d).map (fun p ↦ (-p.1,-p.2))

theorem facePoissonReflectLaw_probability (d : ℝ) :
    IsProbabilityMeasure (facePoissonReflectLaw d) := by
  letI := facePoissonArgmaxLaw_probability d
  unfold facePoissonReflectLaw
  exact (Measure.isProbabilityMeasure_map_iff (by fun_prop)).mpr inferInstance

/-- Exact reflection transfers the full mixed-rate product limit to
the left-triangle face. Coordinates are critical upper, jump lower, mode. -/
theorem left_face_global_joint_limit [IsProbabilityMeasure P] {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,a))) (m : EstimatorSequence Ω Param) (hm : FaceGlobalFits s m) :
    letI := facePoissonReflectLaw_probability (b-a)
    TendstoInDistribution (fun n ω ↦ (rate n*((m.estimate n ω).2.1-b),
      (n:ℝ)*((m.estimate n ω).1-a),(n:ℝ)*((m.estimate n ω).2.2-a)))
      atTop id (fun _ ↦ P)
      ((gaussianReal 0 ((b-a)^2).toNNReal).prod (facePoissonReflectLaw (b-a))) := by
  letI := facePoissonReflectLaw_probability (b-a)
  letI := facePoissonArgmaxLaw_probability (-a- -b)
  let Q := gaussianReal 0 ((-a- -b)^2).toNNReal
  let F := facePoissonArgmaxLaw (-a- -b)
  let g : ℝ → ℝ := fun x ↦ -x
  let f : ℝ × ℝ → ℝ × ℝ := fun x ↦ (-x.1,-x.2)
  let φ := Prod.map g f
  have hg : Continuous g := by unfold g; fun_prop
  have hf : Continuous f := by unfold f; fun_prop
  have h := (face_global_joint_limit (a:= -b) (b:= -a) (by linarith)
    (negSample s) (negEstimator m) (neg_globalFits s m hm)).continuous_comp
      (g:=φ) (hg.prodMap hf)
  have hQ : Q.map g=gaussianReal 0 ((b-a)^2).toNNReal := by
    have h' : g=fun x : ℝ ↦ (-1)*x := by funext x; simp [g]
    rw [h',show Q=gaussianReal 0 ((-a- -b)^2).toNNReal from rfl,gaussianReal_map_const_mul]
    norm_num
    congr 1
    ring_nf
  have hF : F.map f=facePoissonReflectLaw (b-a) := by
    unfold F facePoissonReflectLaw
    rw [show -a- -b=b-a by ring]
  have hmap : (Q.prod F).map φ =
      (gaussianReal 0 ((b-a)^2).toNNReal).prod (facePoissonReflectLaw (b-a)) := by
    rw [show φ=Prod.map g f from rfl,← Measure.map_prod_map _ _ hg.measurable hf.measurable,hQ,hF]
  have he : (⟨(Q.prod F).map (φ ∘ id),inferInstance⟩ : ProbabilityMeasure (ℝ × (ℝ × ℝ))) =
      ⟨((gaussianReal 0 ((b-a)^2).toNNReal).prod (facePoissonReflectLaw (b-a))).map id,inferInstance⟩ :=
    Subtype.ext (by
      change (Q.prod F).map φ=((gaussianReal 0 ((b-a)^2).toNNReal).prod (facePoissonReflectLaw (b-a))).map id
      rw [hmap,Measure.map_id])
  have h' : TendstoInDistribution (fun n ω ↦ φ
      (rate n*(((negEstimator m).estimate n ω).1- -b),
      (n:ℝ)*(((negEstimator m).estimate n ω).2.1- -a),
      (n:ℝ)*(((negEstimator m).estimate n ω).2.2- -a))) atTop id (fun _ ↦ P)
      ((gaussianReal 0 ((b-a)^2).toNNReal).prod (facePoissonReflectLaw (b-a))) :=
    ⟨h.forall_aemeasurable,measurable_id.aemeasurable,he ▸ h.tendsto⟩
  refine h'.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  rw [neg_face_coordinates]
  simp [φ,g,f]

theorem left_face_global_atom_limit [IsProbabilityMeasure P] {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,a))) (m : EstimatorSequence Ω Param) (hm : FaceGlobalFits s m) :
    Tendsto (fun n ↦ P.real {ω | (m.estimate n ω).2.2=(m.estimate n ω).1})
      atTop (𝓝 facePoissonAtomProbability) := by
  have h := face_global_atom_limit (a:= -b) (b:= -a) (by linarith)
    (negSample s) (negEstimator m) (neg_globalFits s m hm)
  refine h.congr fun n ↦ ?_
  congr 1
  ext ω
  exact neg_face_atom n ω

end Asymptotics.Endpoint.Triang

end
