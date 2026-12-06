module
public import Asymptotics.Families.TriangHeldCollisionRates
public import Asymptotics.Families.TriangFixedFacePoisson
import all Asymptotics.Families.TriangHeldCollisionRates
import all Asymptotics.Families.TriangFixedFacePoisson
import all Asymptotics.Endpoint.TriangFaceGlobal
import all Asymptotics.Endpoint.TriangFaceMesh
import all Asymptotics.Endpoint.TriangFaceGrid
import all Asymptotics.Endpoint.TriangFaceMixed
import all Asymptotics.Threshold.JumpJoint
import all Asymptotics.Endpoint.TriangCharacteristic
import all Asymptotics.Endpoint.PowerBeta
import all Asymptotics.Families.TriangHeldFaceLeftRates
set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal BigOperators RealInnerProductSpace
namespace Asymptotics.Endpoint.Triang
theorem collision_sample_matched_limit {ι : Type*} [Fintype ι] [DecidableEq ι]
    (Y : ι→ℝ) (hY : Function.Injective Y) (hYpos : ∀ j,0<Y j)
    {N : ℕ→ℕ} (hN : Tendsto N atTop atTop)
    (x : ∀ n,Fin (N n)→ℝ) (e : ∀ n,ι ↪ Fin (N n))
    {a b : ℝ} (hab : a<b)
    (A : ℕ→ℝ) (hA : Tendsto A atTop (𝓝 a))
    (hy : ∀ j,Tendsto (fun n ↦ (N n:ℝ)*(b-x n (e n j))) atTop (𝓝 (Y j)))
    (k : ℕ→ι) (j₀ : ι)
    (huniq : let S j := Finset.univ.filter (fun i ↦ Y i<Y j)
      ∀ j,j≠j₀ → faceProfile (S j) Y (b-a) (Y j) 0 <
        faceProfile (S j₀) Y (b-a) (Y j₀) 0)
    (hcover : ∀ᶠ n in atTop,∀ j i,x n (e n j)<x n i → ∃ k,e n k=i)
    (hfit : ∀ᶠ n in atTop,A n<b ∧ (∀ i,A n<x n i ∧ x n i<b) ∧
      ∀ t∈Icc (A n) b,likelihood (x n) (A n,b,t)≤likelihood (x n) (A n,b,x n (e n (k n)))) :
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
  have hlim (j : ι) : Tendsto (fun n ↦ faceLocal (S j) (y n) (b-A n) 0 (y n j) (N n))
      atTop (𝓝 (faceProfile (S j) Y (b-a) (Y j) 0)) := by
    apply faceLocal_tendsto_size (S j) hN (sub_pos.mpr hab) (tendsto_const_nhds.sub hA)
      tendsto_const_nhds (hy j) (fun i _ ↦ hy i)
    intro i hi
    simp only [zero_add]
    exact ⟨hYpos i,hYpos j⟩
  have hgap : ∀ᶠ n in atTop,∀ j,j≠j₀ → faceLocal (S j) (y n) (b-A n) 0 (y n j) (N n)<
      faceLocal (S j₀) (y n) (b-A n) 0 (y n j₀) (N n) := by
    apply eventually_all.mpr
    intro j
    by_cases h : j=j₀
    · exact Eventually.of_forall fun _ hh ↦ (hh h).elim
    · exact ((hlim j).eventually_lt (hlim j₀) (huniq j h)).mono fun _ h _ ↦ h
  filter_upwards [hpos,hord,hcover,hfit,hgap] with n hn ho hc hf hg
  by_contra h
  exact (not_lt_of_ge (fixedFace_sample_compare hn (x n) (e n) Y (k n) j₀ hf.1 hf.2.1 ho hc hf.2.2))
    (hg (k n) h)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The only required sample restrictions are both exact endpoint holds,
interior observations, and a fitted mode in the observed extreme window. -/
def collisionFitGood {a b : ℝ} (s : IIDSample P (law (a,b,b)))
    (m : EstimatorSequence Ω Param) (M : ℕ) (_R : ℝ) (K n : ℕ) (ω : Ω) : Prop :=
  let q := m.estimate n ω
  K+1≤n ∧ (∀ i : Fin n,q.1<s.obs i ω ∧ s.obs i ω<b) ∧
  (|q.1-a|≤1/((K+1:ℕ):ℝ) ∧ q.1<b) ∧ q.2.1=b ∧
  (∀ t∈Icc q.1 b,likelihood (fun i : Fin n ↦ s.obs i ω) (q.1,b,t)≤
    likelihood (fun i : Fin n ↦ s.obs i ω) q) ∧
  ∃ i : Fin n,s.obs i ω=q.2.2 ∧ Edge.scale (2/(b-a)) 1 n*(b-s.obs i ω)∈Ioc 0 (M:ℝ)

theorem collisionFitGood_probability {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (hm : HeldCollisionFits s m) {ε : ℝ≥0∞} (hε : 0<ε) :
    ∃ R : ℝ, 0≤R ∧ ∀ M : ℕ, (2/(b-a))*R≤M → ∀ K : ℕ,
      ∀ᶠ n in atTop,P {ω | ¬collisionFitGood s m M R K n ω}<ε := by
  have hε2 : 0<ε/2 := ENNReal.div_pos_iff.mpr ⟨hε.ne',by simp⟩
  obtain ⟨R,hR,hRt⟩ := heldCollision_mode_tight hab s m hm (ε/2) hε2
  refine ⟨R,hR,?_⟩
  intro M hM K
  let δ := min ((b-a)/4) (1/((K+1:ℕ):ℝ))
  have hδ : 0<δ := lt_min (by linarith) (by positivity)
  have hc := (tendstoInMeasure_iff_dist.mp (heldCollision_consistency hab s m hm)) δ hδ
  have hsupp : ∀ᵐ ω ∂P,∀ i,s.obs i ω∈Ioo a b :=
    ae_all_iff.mpr fun i ↦ ((s.law i).ae_iff (p:=fun x ↦ a<x ∧ x<b) (by fun_prop)).mpr
      (collision_right_support hab)
  filter_upwards [hRt,hm,eventually_ge_atTop (K+1),hc.eventually (Iio_mem_nhds hε2)] with n hRt hfit hn hc'
  have hn0 : 0<n := by omega
  let B := {ω | R<‖(n:ℝ)*((m.estimate n ω).2.2-b)‖}
  let C := {ω | δ≤dist (m.estimate n ω) (a,b,b)}
  have hsub : {ω | ¬collisionFitGood s m M R K n ω} ≤ᵐ[P] B ∪ C := by
    filter_upwards [hfit,hsupp] with ω hf hx
    intro hbad
    by_contra hnot
    have hbound : |(n:ℝ)*((m.estimate n ω).2.2-b)|≤R :=
      le_of_not_gt (fun h ↦ hnot (Or.inl h))
    let q := m.estimate n ω
    have hd : dist q (a,b,b)<δ := lt_of_not_ge (fun h ↦ hnot (Or.inr h))
    rw [Prod.dist_eq,Prod.dist_eq,max_lt_iff,max_lt_iff,Real.dist_eq,Real.dist_eq,Real.dist_eq] at hd
    have hg : q.1<q.2.2 := by
      have h1 := (abs_lt.mp hd.1).2
      have h2 := (abs_lt.mp hd.2.2).1
      have h3 := min_le_left ((b-a)/4) (1/((K+1:ℕ):ℝ))
      change δ≤(b-a)/4 at h3
      linarith
    have hh : q∈domain ∧ q.2.1=b := hf.1
    have hcb : q.2.2≤b := by rw [←hh.2]; exact hh.1.2.2
    have hab' : q.1<b := hg.trans_le hcb
    have he : q=(q.1,b,q.2.2) := Prod.ext rfl (Prod.ext hh.2 rfl)
    have htrue : 0<likelihood (fun i : Fin n ↦ s.obs i ω) (a,b,b) := by
      unfold likelihood
      exact Finset.prod_pos fun i _ ↦ domain_density_positive (q:=(a,b,b))
        ⟨hab,hab.le,le_rfl⟩ (hx i).1 (hx i).2
    have hpos : 0<likelihood (fun i : Fin n ↦ s.obs i ω) q :=
      htrue.trans_le
          (hf.2 (show (a,b,b)∈FaceRightHeldDomain b from ⟨⟨hab,hab.le,le_rfl⟩,rfl⟩))
    have hx' : ∀ i : Fin n,q.1<s.obs i ω ∧ s.obs i ω<b :=
      fun i ↦ ⟨(feasible_left_strict hg hh.1.2.2 hpos i).1,(hx i).2⟩
    have hmax : ∀ t∈Icc q.1 b,likelihood (fun i : Fin n ↦ s.obs i ω) (q.1,b,t)≤
        likelihood (fun i : Fin n ↦ s.obs i ω) (q.1,b,q.2.2) := by
      intro t ht
      rw [←he]
      exact hf.2 (show (q.1,b,t)∈FaceRightHeldDomain b from ⟨⟨hab',ht.1,ht.2⟩,rfl⟩)
    obtain ⟨i,hi⟩ := fixedFace_mode_observed hn0 hab' (fun i : Fin n ↦ s.obs i ω)
      hx' ⟨hg.le,hcb⟩ hmax
    apply hbad
    refine ⟨hn,hx',⟨hd.1.le.trans (min_le_right _ _),hab'⟩,hh.2,?_,i,hi,?_⟩
    · intro t ht
      exact hf.2 (show (q.1,b,t)∈FaceRightHeldDomain b from ⟨⟨hab',ht.1,ht.2⟩,rfl⟩)
    have hs : 0<Edge.scale (2/(b-a)) 1 n := by rw [face_scale_one]; positivity
    refine ⟨mul_pos hs (sub_pos.mpr (hx i).2),?_⟩
    rw [face_scale_one,show s.obs i ω=q.2.2 from hi]
    calc
      _ = (2/(b-a))*(-((n:ℝ)*(q.2.2-b))) := by ring
      _ ≤ (2/(b-a))*R := mul_le_mul_of_nonneg_left (by linarith [(abs_le.mp hbound).1]) (by positivity)
      _ ≤ M := hM


  exact (measure_mono_ae hsub).trans_lt ((measure_union_le _ _).trans_lt
    (by simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hRt hc'))

theorem collision_matched_output_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (M : ℕ) (R : ℝ) (η : PoissonSpace)
    (hloc : ∀ p : FaceIndex,(p.1:ℝ)<faceLocation η p ∧ faceLocation η p<(p.1:ℝ)+1)
    (hdist : Function.Injective (faceLocation η))
    (hw : fixedFacePoissonWins η (fixedFacePoissonWinner η))
    (hwin : (fixedFacePoissonWinner η).1<M)
    {K N : ℕ → ℕ} (hK : Tendsto K atTop atTop)
    (ω : ℕ → Ω)
    (hgood : ∀ n,collisionFitGood s m M R (K n) (N n) (ω n))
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
  let A n := (q (σ n)).1
  have hA : Tendsto A atTop (𝓝 a) := by
    apply tendsto_iff_norm_sub_tendsto_zero.mpr
    simp only [Real.norm_eq_abs]
    have ht : Tendsto (fun n ↦ (1:ℝ)/((K (σ n)+1:ℕ):ℝ)) atTop (𝓝 0) := by
      have h : Tendsto (fun n ↦ ((K (σ n)+1:ℕ):ℝ)) atTop atTop :=
        (tendsto_natCast_atTop_atTop (R:=ℝ)).comp ((tendsto_add_atTop_nat 1).comp (hK.comp hσ))
      exact h.inv_tendsto_atTop.congr (fun n ↦ by rw [one_div]; rfl)
    exact tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds ht
      (fun _ ↦ abs_nonneg _) (fun n ↦ (hgood (σ n)).2.2.1.1)
  have hfit : ∀ᶠ n in atTop,A n<b ∧ (∀ i,A n<x n i ∧ x n i<b) ∧
      ∀ v∈Icc (A n) b,likelihood (x n) (A n,b,v)≤likelihood (x n) (A n,b,x n (e n (k n))) := by
    apply Eventually.of_forall
    intro n
    have hg := hgood (σ n)
    refine ⟨hg.2.2.1.2,hg.2.1,?_⟩
    intro v hv
    have heq : q (σ n)=(A n,b,x n (e n (k n))) :=
      Prod.ext rfl (Prod.ext hg.2.2.2.1 (hk n).symm)
    rw [← heq]
    exact hg.2.2.2.2.1 v hv
  have hYpos (j : ι) : 0<Y j := mul_pos ht ((Nat.cast_nonneg j.val.1).trans_lt (hloc j.val).1)
  have hlim := collision_sample_matched_limit Y (fun i j h ↦ Subtype.ext (hdist
    ((mul_left_cancel₀ ht.ne') h))) hYpos (hN.comp hσ) x e hab A hA hy k j₀ huniq hcov hfit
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


@[expose] def collisionMeshAccept {a b : ℝ} (s : IIDSample P (law (a,b,b)))
    (m : EstimatorSequence Ω Param) (M : ℕ) (R : ℝ) (K : ℕ)
    (D : Set ℝ) : Set (Fin M × Option (Fin (K+1)) → ℕ) :=
  {z | ∃ n ω,collisionFitGood s m M R K n ω ∧ faceMeshSampleCounts s n ω=z ∧
    fixedFaceFitOutput b n (m.estimate n ω)∈D}

theorem collisionMeshAccept_robust {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (M : ℕ) (R : ℝ) (η : PoissonSpace)
    (hloc : ∀ p : FaceIndex,(p.1:ℝ)<faceLocation η p ∧ faceLocation η p<(p.1:ℝ)+1)
    (hdist : Function.Injective (faceLocation η))
    (hw : fixedFacePoissonWins η (fixedFacePoissonWinner η))
    (hwin : (fixedFacePoissonWinner η).1<M)
    (D : Set ℝ)
    (hD : fixedFacePoissonOutput (b-a) η∉closure D) :
    ∀ᶠ K in atTop,poissonCellCounts 1 (faceMeshPartition M (K+1)) η∉
      collisionMeshAccept s m M R K D := by
  classical
  by_contra h
  have hf : ∃ᶠ K in atTop,poissonCellCounts 1 (faceMeshPartition M (K+1)) η∈
      collisionMeshAccept s m M R K D := (not_eventually.mp h).mono fun _ h ↦ not_not.mp h
  obtain ⟨K,hK,hbad⟩ := extraction_of_frequently_atTop hf
  choose N ω hg hc hD' using fun n ↦ hbad n
  have hlim := collision_matched_output_limit hab s m M R η hloc hdist hw hwin
    hK.tendsto_atTop ω hg hc
  have hnot := hlim.eventually (isClosed_closure.isOpen_compl.mem_nhds hD)
  obtain ⟨n,hn⟩ := hnot.exists
  exact hn (subset_closure (hD' n))


theorem collision_box_counts_estimate_mixed {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : HeldCollisionFits s m)
    {J : ℕ} (l r : Fin J → ℝ) (hl : ∀ j,0≤l j) (hlr : ∀ j,l j≤r j)
    (hd : ∀ n : ℕ, Pairwise (fun j k ↦ Disjoint
      (Ioc (l j/Edge.scale (2/(b-a)) 1 n) (r j/Edge.scale (2/(b-a)) 1 n))
      (Ioc (l k/Edge.scale (2/(b-a)) 1 n) (r k/Edge.scale (2/(b-a)) 1 n))))
    (k : Fin J → ℕ) (u : ℝ) :
    let E n := {ω | ∀ j, ((Finset.range n).filter
      (fun i ↦ b-s.obs i ω∈Ioc (l j/Edge.scale (2/(b-a)) 1 n)
        (r j/Edge.scale (2/(b-a)) 1 n))).card=k j}
    Tendsto (fun n ↦ ∫ ω in E n,
      phase (u*(rate n*((m.estimate n ω).1-a))) ∂P)
      atTop (𝓝 ((∏ j, ((poissonMeasure (r j-l j).toNNReal).real {k j}:ℂ))*
        charFun (gaussianReal 0 ((b-a)^2).toNNReal) u)) := by
  let E n := {ω | ∀ j, ((Finset.range n).filter
      (fun i ↦ b-s.obs i ω∈Ioc (l j/Edge.scale (2/(b-a)) 1 n)
        (r j/Edge.scale (2/(b-a)) 1 n))).card=k j}
  let X n ω := rate n*((m.estimate n ω).1-a)
  let Y n ω := -(b-a)^2*Edge.score (law (0,b-a,b-a)) 2 (rate n) n (fun i ↦ s.obs i ω-a) 0
  have hX (n : ℕ) : AEMeasurable (X n) P := by
    have h := m.measurable_estimate n
    unfold X
    fun_prop
  have hs := collision_right_critical_score hab s 0
  have hY (n : ℕ) : AEMeasurable (Y n) P := by
    unfold Y
    exact (hs.forall_aemeasurable n).const_mul _
  have hE (n : ℕ) : NullMeasurableSet (E n) P := by
    classical
    unfold E
    rw [show {ω | ∀ j : Fin J,((Finset.range n).filter (fun i ↦ b-s.obs i ω∈Ioc
      (l j/Edge.scale (2/(b-a)) 1 n) (r j/Edge.scale (2/(b-a)) 1 n))).card=k j} =
      ⋂ j : Fin J,{ω | ((Finset.range n).filter (fun i ↦ b-s.obs i ω∈Ioc
      (l j/Edge.scale (2/(b-a)) 1 n) (r j/Edge.scale (2/(b-a)) 1 n))).card=k j} by ext ω; simp]
    apply NullMeasurableSet.iInter
    intro j
    have hcount : AEMeasurable (fun ω ↦ ((Finset.range n).filter
      (fun i ↦ b-s.obs i ω∈Ioc (l j/Edge.scale (2/(b-a)) 1 n)
        (r j/Edge.scale (2/(b-a)) 1 n))).card) P := by
      simp_rw [Finset.card_filter]
      apply Finset.aemeasurable_fun_sum
      intro i _
      exact (measurable_const.piecewise measurableSet_Ioc measurable_const).comp_aemeasurable
        (aemeasurable_const.sub (s.law i).aemeasurable)
    exact hcount.nullMeasurableSet_preimage (measurableSet_singleton _)
  have hlin : TendstoInMeasure P (fun n ω ↦ X n ω-Y n ω) atTop (fun _ ↦ 0) := by
    convert heldCollision_left_linearization hab s m hm using 1
    funext n ω
    dsimp [X,Y]
    ring
  have herr := phase_setIntegral_negligible hX hY hlin E hE u
  have hlim := face_box_counts_mixed hab s l r hl hlr hd k (u*(-(b-a)^2))
  have hchar : charFun (gaussianReal 0 (1/(b-a)^2).toNNReal) (u*(-(b-a)^2)) =
      charFun (gaussianReal 0 ((b-a)^2).toNNReal) u := by
    rw [charFun_gaussianReal,charFun_gaussianReal]
    congr 1
    simp only [Real.coe_toNNReal _ (by positivity : 0≤1/(b-a)^2),
      Real.coe_toNNReal _ (sq_nonneg (b-a))]
    push_cast
    field_simp
    <;> ring
  rw [hchar] at hlim
  have hlim' : Tendsto (fun n ↦ ∫ ω in E n,phase (u*Y n ω) ∂P)
      atTop (𝓝 ((∏ j, ((poissonMeasure (r j-l j).toNNReal).real {k j}:ℂ))*
        charFun (gaussianReal 0 ((b-a)^2).toNNReal) u)) := by
    convert hlim using 1
    funext n
    apply setIntegral_congr_fun₀ (hE n)
    intro ω _
    congr 1
    dsimp [Y]
    ring
  have hdif : Tendsto (fun n ↦ (∫ ω in E n,phase (u*X n ω) ∂P)-
      (∫ ω in E n,phase (u*Y n ω) ∂P)) atTop (𝓝 0) := by
    apply tendsto_iff_norm_sub_tendsto_zero.2
    simpa only [sub_zero] using herr
  simpa only [zero_add,sub_add_cancel] using hdif.add hlim'

theorem collision_box_counts_estimate_rectangle {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : HeldCollisionFits s m)
    {J : ℕ} (l r : Fin J → ℝ) (hl : ∀ j,0≤l j) (hlr : ∀ j,l j≤r j)
    (hd : ∀ n : ℕ, Pairwise (fun j k ↦ Disjoint
      (Ioc (l j/Edge.scale (2/(b-a)) 1 n) (r j/Edge.scale (2/(b-a)) 1 n))
      (Ioc (l k/Edge.scale (2/(b-a)) 1 n) (r k/Edge.scale (2/(b-a)) 1 n))))
    (k : Fin J → ℕ) (B : Set ℝ) (hB : MeasurableSet B)
    (hnull : gaussianReal 0 ((b-a)^2).toNNReal (frontier B)=0) :
    let E n := {ω | ∀ j, ((Finset.range n).filter
      (fun i ↦ b-s.obs i ω∈Ioc (l j/Edge.scale (2/(b-a)) 1 n)
        (r j/Edge.scale (2/(b-a)) 1 n))).card=k j}
    Tendsto (fun n ↦ P.real (E n ∩ {ω | rate n*((m.estimate n ω).1-a)∈B}))
      atTop (𝓝 ((∏ j, (poissonMeasure (r j-l j).toNNReal).real {k j})*
        (gaussianReal 0 ((b-a)^2).toNNReal).real B)) := by
  classical
  let E n := {ω | ∀ j, ((Finset.range n).filter
      (fun i ↦ b-s.obs i ω∈Ioc (l j/Edge.scale (2/(b-a)) 1 n)
        (r j/Edge.scale (2/(b-a)) 1 n))).card=k j}
  let Y n ω := rate n*((m.estimate n ω).1-a)
  let X n := (E n).indicator (fun _ ↦ (1:ℝ))
  let p := ∏ j, (poissonMeasure (r j-l j).toNNReal).real {k j}
  let Q := gaussianReal 0 ((b-a)^2).toNNReal
  have hY (n : ℕ) : AEMeasurable (Y n) P := by
    have h := m.measurable_estimate n
    unfold Y
    fun_prop
  have hE (n : ℕ) : NullMeasurableSet (E n) P := by
    unfold E
    rw [show {ω | ∀ j : Fin J,((Finset.range n).filter (fun i ↦ b-s.obs i ω∈Ioc
      (l j/Edge.scale (2/(b-a)) 1 n) (r j/Edge.scale (2/(b-a)) 1 n))).card=k j} =
      ⋂ j : Fin J,{ω | ((Finset.range n).filter (fun i ↦ b-s.obs i ω∈Ioc
      (l j/Edge.scale (2/(b-a)) 1 n) (r j/Edge.scale (2/(b-a)) 1 n))).card=k j} by ext ω; simp]
    apply NullMeasurableSet.iInter
    intro j
    have hcount : AEMeasurable (fun ω ↦ ((Finset.range n).filter
      (fun i ↦ b-s.obs i ω∈Ioc (l j/Edge.scale (2/(b-a)) 1 n)
        (r j/Edge.scale (2/(b-a)) 1 n))).card) P := by
      simp_rw [Finset.card_filter]
      apply Finset.aemeasurable_fun_sum
      intro i _
      exact (measurable_const.piecewise measurableSet_Ioc measurable_const).comp_aemeasurable
        (aemeasurable_const.sub (s.law i).aemeasurable)
    exact hcount.nullMeasurableSet_preimage (measurableSet_singleton _)
  have hX (n : ℕ) : AEMeasurable (X n) P :=
    aemeasurable_const.indicator₀ (hE n)
  have htail (n : ℕ) : X n ⁻¹' Ioi (1/2:ℝ)=E n := by
    ext ω
    by_cases h : ω∈E n <;> simp [X,h] <;> norm_num
  have hmix (u : ℝ) := collision_box_counts_estimate_mixed hab s m hm l r hl hlr hd k u
  have hmix' (u : ℝ) : Tendsto
      (fun n ↦ ∫ ω in (X n ⁻¹' Ioi (1/2:ℝ)),
        Complex.exp ((↑⟪Y n ω,u⟫ : ℂ)*Complex.I) ∂P)
      atTop (𝓝 ((p : ℂ)*charFun Q u)) := by
    simpa only [htail,Real.inner_apply,phase,Y,p,Q,Complex.ofReal_prod,mul_comm] using hmix u
  change Tendsto (fun n ↦ P.real (E n ∩ Y n ⁻¹' B)) atTop (𝓝 (p*Q.real B))
  by_cases hp : 0<p
  · simpa only [htail] using Threshold.mixed_char_rectangle hX hY (1/2) p hp hmix' B hB hnull
  · have hz : p=0 := le_antisymm (le_of_not_gt hp) (Finset.prod_nonneg fun _ _ ↦ measureReal_nonneg)
    have ht := Complex.continuous_re.continuousAt.tendsto.comp (hmix' 0)
    rw [hz,Complex.ofReal_zero,zero_mul] at ht
    have hc : Tendsto (fun n ↦ P.real (E n)) atTop (𝓝 0) := by
      refine ht.congr ?_
      intro n
      simp only [Function.comp_apply,htail,inner_zero_right,Complex.ofReal_zero,zero_mul,
        Complex.exp_zero,setIntegral_const,Complex.real_smul,mul_one,
        Complex.ofReal_re,Complex.zero_re]
    rw [hz,zero_mul]
    exact tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hc
      (fun _ ↦ measureReal_nonneg) (fun _ ↦ measureReal_mono inter_subset_left)

/-- Exact count vectors, jointly with the critical-rate fitted endpoint,
converge to the product of the independent Poisson counts and Gaussian. -/
theorem collision_box_counts_estimate_distribution {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : HeldCollisionFits s m)
    {J : ℕ} (l r : Fin J → ℝ) (hl : ∀ j,0≤l j) (hlr : ∀ j,l j≤r j)
    (hd : ∀ n : ℕ, Pairwise (fun j k ↦ Disjoint
      (Ioc (l j/Edge.scale (2/(b-a)) 1 n) (r j/Edge.scale (2/(b-a)) 1 n))
      (Ioc (l k/Edge.scale (2/(b-a)) 1 n) (r k/Edge.scale (2/(b-a)) 1 n)))) :
    TendstoInDistribution (fun n ω ↦
      ((fun j : Fin J ↦ ((Finset.range n).filter
        (fun i ↦ b-s.obs i ω∈Ioc (l j/Edge.scale (2/(b-a)) 1 n)
          (r j/Edge.scale (2/(b-a)) 1 n))).card),
        rate n*((m.estimate n ω).1-a))) atTop id (fun _ ↦ P)
        ((Measure.pi (fun j : Fin J ↦ poissonMeasure (r j-l j).toNNReal)).prod
          (gaussianReal 0 ((b-a)^2).toNNReal)) := by
  classical
  let X n ω j := ((Finset.range n).filter
    (fun i ↦ b-s.obs i ω∈Ioc (l j/Edge.scale (2/(b-a)) 1 n)
      (r j/Edge.scale (2/(b-a)) 1 n))).card
  let Y n ω := rate n*((m.estimate n ω).1-a)
  let F := Measure.pi (fun j : Fin J ↦ poissonMeasure (r j-l j).toNNReal)
  let Q := gaussianReal 0 ((b-a)^2).toNNReal
  have hX n : AEMeasurable (X n) P := by
    apply aemeasurable_pi_lambda
    intro j
    simp only [X,Finset.card_filter]
    apply Finset.aemeasurable_fun_sum
    intro i _
    exact (measurable_const.piecewise measurableSet_Ioc measurable_const).comp_aemeasurable
      (aemeasurable_const.sub (s.law i).aemeasurable)
  have hY n : AEMeasurable (Y n) P := by
    have := m.measurable_estimate n
    unfold Y
    fun_prop
  have hXY n := (hX n).prodMk (hY n)
  refine ⟨hXY, measurable_id.aemeasurable, ?_⟩
  let μ (n : ℕ) : ProbabilityMeasure ((Fin J → ℕ) × ℝ) :=
    ⟨P.map (fun ω ↦ (X n ω,Y n ω)),inferInstance⟩
  let q : ProbabilityMeasure ((Fin J → ℕ) × ℝ) := ⟨F.prod Q,inferInstance⟩
  have hq : (⟨(F.prod Q).map id,inferInstance⟩ : ProbabilityMeasure ((Fin J → ℕ) × ℝ))=q :=
    Subtype.ext Measure.map_id
  rw [hq]
  change Tendsto μ atTop (𝓝 q)
  let S : Set (Set (Fin J → ℕ)) := Set.range (fun k ↦ {k})
  let T := {s : Set ℝ | MeasurableSet s ∧ Q (frontier s)=0}
  have hS : IsPiSystem S := by
    intro A hA B hB h
    obtain ⟨k,rfl⟩ := hA
    obtain ⟨j,rfl⟩ := hB
    obtain ⟨x,hx⟩ := h
    have he : k=j := (mem_singleton_iff.mp hx.1).symm.trans (mem_singleton_iff.mp hx.2)
    subst j
    exact ⟨k,(inter_self _).symm⟩
  have hT : IsPiSystem T := by
    intro A hA B hB _
    exact ⟨hA.1.inter hB.1,measure_mono_null (frontier_inter_subset A B)
      (measure_union_null (measure_mono_null inter_subset_left hA.2)
        (measure_mono_null inter_subset_right hB.2))⟩
  apply (hS.prod hT).tendsto_probabilityMeasure_of_tendsto_of_mem
  · rintro _ ⟨_,⟨k,rfl⟩,_,⟨hB,_⟩,rfl⟩
    exact (measurableSet_singleton k).prod hB
  · intro U hU x hx
    obtain ⟨v,hv,w,hw,hsub⟩ := mem_nhds_prod_iff.mp (hU.mem_nhds hx)
    obtain ⟨r,hr,hrsub⟩ := Metric.mem_nhds_iff.mp hw
    obtain ⟨r',hr',hnull⟩ := exists_null_frontier_thickening Q {x.2} hr
    rw [Metric.thickening_singleton] at hnull
    refine ⟨{x.1} ×ˢ Metric.ball x.2 r',
      ⟨_,⟨x.1,rfl⟩,_,⟨Metric.isOpen_ball.measurableSet,hnull⟩,rfl⟩,
      mem_nhds_prod_iff.mpr ⟨_,(isOpen_discrete _).mem_nhds (by simp),
        _,Metric.ball_mem_nhds _ hr'.1,subset_rfl⟩,?_⟩
    exact (prod_mono (singleton_subset_iff.mpr (mem_of_mem_nhds hv))
      ((Metric.ball_subset_ball hr'.2.le).trans hrsub)).trans hsub
  · rintro _ ⟨_,⟨k,rfl⟩,B,⟨hB,hnull⟩,rfl⟩
    have hF : F.real {k} = ∏ j, (poissonMeasure (r j-l j).toNNReal).real {k j} := by
      have he : ({k} : Set (Fin J → ℕ)) = univ.pi (fun j ↦ {k j}) := by
        ext x
        simp [funext_iff]
      rw [measureReal_def,he]
      unfold F
      rw [Measure.pi_pi,ENNReal.toReal_prod]
      rfl
    have ht := collision_box_counts_estimate_rectangle hab s m hm l r hl hlr hd k B hB hnull
    have H : Tendsto (fun n ↦ (μ n : Measure ((Fin J → ℕ) × ℝ)).real ({k} ×ˢ B))
        atTop (𝓝 ((q : Measure ((Fin J → ℕ) × ℝ)).real ({k} ×ˢ B))) := by
      change Tendsto _ _ (𝓝 ((F.prod Q).real ({k} ×ˢ B)))
      rw [measureReal_prod_prod,hF]
      refine ht.congr fun n ↦ ?_
      change _ = (P.map (fun ω ↦ (X n ω,Y n ω))).real ({k} ×ˢ B)
      rw [measureReal_def,measureReal_def,Measure.map_apply_of_aemeasurable (hXY n)
        ((measurableSet_singleton k).prod hB)]
      congr 1
      congr 1
      ext ω
      simp [X,Y,funext_iff]
    simpa only [ProbabilityMeasure.toNNReal_measureReal_eq_coeFn] using tendsto_real_toNNReal H

theorem collisionMesh_rectangle {M K : ℕ} (hK : 0<K) {Ω : Type*}
    [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {a b : ℝ} (hab : a<b) (s : IIDSample P (law (a,b,b)))
    (m : EstimatorSequence Ω Param) (hm : HeldCollisionFits s m)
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
  have h := collision_box_counts_estimate_distribution hab s m hm l r hl hlr hd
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

theorem collisionOutput_rectangle_upper [IsProbabilityMeasure P] {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : HeldCollisionFits s m)
    (B : Set ℝ) (hB : MeasurableSet B)
    (hBn : gaussianReal 0 ((b-a)^2).toNNReal (frontier B)=0)
    (D : Set ℝ)
    (hDn : (poissonLaw 1) ((fixedFacePoissonOutput (b-a)) ⁻¹' frontier D)=0)
    {ε : ℝ} (hε : 0<ε) :
    ∀ᶠ n in atTop,
      P.real ({ω | fixedFaceFitOutput b n (m.estimate n ω)∈D} ∩
        {ω | rate n*((m.estimate n ω).1-a)∈B}) ≤
      (poissonLaw 1).real ((fixedFacePoissonOutput (b-a)) ⁻¹' D) *
        (gaussianReal 0 ((b-a)^2).toNNReal).real B+4*ε := by
  classical
  let μ := poissonLaw 1
  letI := poissonLaw_probability 1
  let T := fixedFacePoissonOutput (b-a)
  let Q := gaussianReal 0 ((b-a)^2).toNNReal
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
  obtain ⟨R,hR,hgood⟩ := collisionFitGood_probability hab s m hm (ENNReal.ofReal_pos.mpr hε)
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
  let E K := collisionMeshAccept s m M R K D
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
    · have hh := collisionMeshAccept_robust hab s m M R η (fun p ↦ hloc p.1 p.2)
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
  have hlim := collisionMesh_rectangle (Nat.succ_pos K) hab s m hm (E K) B hB hBn
  have htail := hgood M hM K
  have hrect := hlim.eventually (Iio_mem_nhds
    (show μ.real (V K)*Q.real B<μ.real (V K)*Q.real B+ε by linarith))
  filter_upwards [htail,hrect] with n hbad hrect
  have hsub : {ω | fixedFaceFitOutput b n (m.estimate n ω)∈D} ∩
      {ω | rate n*((m.estimate n ω).1-a)∈B} ⊆
      ({ω | faceMeshSampleCounts s n ω∈E K} ∩
        {ω | rate n*((m.estimate n ω).1-a)∈B}) ∪
        {ω | ¬collisionFitGood s m M R K n ω} := by
    intro ω hω
    by_cases h : collisionFitGood s m M R K n ω
    · exact Or.inl ⟨⟨n,ω,h,rfl,hω.1⟩,hω.2⟩
    · exact Or.inr h
  have hbadreal : P.real {ω | ¬collisionFitGood s m M R K n ω}<ε := by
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

theorem collisionOutput_rectangle [IsProbabilityMeasure P] {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : HeldCollisionFits s m)
    (B : Set ℝ) (hB : MeasurableSet B)
    (hBn : gaussianReal 0 ((b-a)^2).toNNReal (frontier B)=0)
    (D : Set ℝ) (hD : MeasurableSet D)
    (hDn : (poissonLaw 1) ((fixedFacePoissonOutput (b-a)) ⁻¹' frontier D)=0) :
    Tendsto (fun n ↦ P.real ({ω | fixedFaceFitOutput b n (m.estimate n ω)∈D} ∩
        {ω | rate n*((m.estimate n ω).1-a)∈B})) atTop
      (𝓝 ((poissonLaw 1).real ((fixedFacePoissonOutput (b-a)) ⁻¹' D) *
        (gaussianReal 0 ((b-a)^2).toNNReal).real B)) := by
  let μ := poissonLaw 1
  letI := poissonLaw_probability 1
  let Q := gaussianReal 0 ((b-a)^2).toNNReal
  let T := fixedFacePoissonOutput (b-a)
  let f n ω := fixedFaceFitOutput b n (m.estimate n ω)
  let X n ω := rate n*((m.estimate n ω).1-a)
  have hcomp : μ.real (T ⁻¹' Dᶜ)=1-μ.real (T ⁻¹' D) := by
    rw [preimage_compl,measureReal_compl
      (fixedFacePoissonOutput_measurable _ hD),probReal_univ]
  have hBlim : Tendsto (fun n ↦ P.real (X n ⁻¹' B)) atTop (𝓝 (Q.real B)) := by
    have h := collisionMesh_rectangle (M:=0) (K:=1) (by omega) hab s m hm univ B hB hBn
    simp only [mem_univ,Set.setOf_true,univ_inter,probReal_univ,one_mul] at h
    exact h.congr fun n ↦ rfl
  have hsplit (n : ℕ) :
      P.real (f n ⁻¹' D ∩ X n ⁻¹' B)+P.real (f n ⁻¹' Dᶜ ∩ X n ⁻¹' B)=
      P.real (X n ⁻¹' B) := by
    have hf : AEMeasurable (f n) P := (fixedFaceFitOutput_measurable b n).comp_aemeasurable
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
    have hupper := collisionOutput_rectangle_upper hab s m hm B hB hBn Dᶜ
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
    filter_upwards [collisionOutput_rectangle_upper hab s m hm B hB hBn D hDn hε] with n h
    change P.real (f n ⁻¹' D ∩ X n ⁻¹' B)≤μ.real (T ⁻¹' D)*Q.real B+4*ε at h
    dsimp [ε] at h
    linarith

/-- Full mixed-rate limit, augmented with the exact endpoint-mode
collision indicator. The Gaussian and Poisson outputs are independent. -/
theorem heldCollision_joint_limit [IsProbabilityMeasure P] {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : HeldCollisionFits s m) :
    letI := poissonLaw_probability 1
    let F := (poissonLaw 1).map (fixedFacePoissonOutput (b-a))
    letI := (Measure.isProbabilityMeasure_map_iff (fixedFacePoissonOutput_measurable (b-a)).aemeasurable).mpr
      (poissonLaw_probability 1)
    TendstoInDistribution (fun n ω ↦ (rate n*((m.estimate n ω).1-a),
      fixedFaceFitOutput b n (m.estimate n ω))) atTop id (fun _ ↦ P)
      ((gaussianReal 0 ((b-a)^2).toNNReal).prod F) := by
  letI := poissonLaw_probability 1
  let T := fixedFacePoissonOutput (b-a)
  let F := (poissonLaw 1).map T
  letI : IsProbabilityMeasure F := (Measure.isProbabilityMeasure_map_iff
    (fixedFacePoissonOutput_measurable (b-a)).aemeasurable).mpr inferInstance
  let Q := gaussianReal 0 ((b-a)^2).toNNReal
  let X n ω := rate n*((m.estimate n ω).1-a)
  let Y n ω := fixedFaceFitOutput b n (m.estimate n ω)
  have hX (n : ℕ) : AEMeasurable (X n) P := by
    have := m.measurable_estimate n
    unfold X
    fun_prop
  have hY (n : ℕ) : AEMeasurable (Y n) P :=
    (fixedFaceFitOutput_measurable b n).comp_aemeasurable (m.measurable_estimate n).aemeasurable
  have hXY n := (hX n).prodMk (hY n)
  refine ⟨hXY,measurable_id.aemeasurable,?_⟩
  let μ (n : ℕ) : ProbabilityMeasure (ℝ × ℝ) :=
    ⟨P.map (fun ω ↦ (X n ω,Y n ω)),inferInstance⟩
  let q : ProbabilityMeasure (ℝ × ℝ) := ⟨Q.prod F,inferInstance⟩
  have hq : (⟨(Q.prod F).map id,inferInstance⟩ :
      ProbabilityMeasure (ℝ × ℝ))=q := Subtype.ext Measure.map_id
  rw [hq]
  change Tendsto μ atTop (𝓝 q)
  let S := {s : Set ℝ | MeasurableSet s ∧ Q (frontier s)=0}
  let V := {s : Set ℝ | MeasurableSet s ∧ F (frontier s)=0}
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
      rw [← Measure.map_apply (fixedFacePoissonOutput_measurable _) isClosed_frontier.measurableSet]
      exact hDn
    have ht := collisionOutput_rectangle hab s m hm B hB hBn D hD hDn'
    have hrect : Tendsto (fun n ↦ (μ n : Measure _).real (B ×ˢ D)) atTop
        (𝓝 ((q : Measure _).real (B ×ˢ D))) := by
      change Tendsto _ _ (𝓝 ((Q.prod F).real (B ×ˢ D)))
      rw [measureReal_prod_prod,show F.real D=(poissonLaw 1).real (T ⁻¹' D) from
        map_measureReal_apply (fixedFacePoissonOutput_measurable _) hD,mul_comm]
      refine ht.congr fun n ↦ ?_
      change _ = (P.map (fun ω ↦ (X n ω,Y n ω))).real (B ×ˢ D)
      rw [measureReal_def,measureReal_def,Measure.map_apply_of_aemeasurable (hXY n) (hB.prod hD)]
      congr 1
      congr 1
      ext ω
      exact and_comm
    simpa only [ProbabilityMeasure.toNNReal_measureReal_eq_coeFn] using tendsto_real_toNNReal hrect

def HeldLeftCollisionFits {a b : ℝ} (s : IIDSample P (law (a,b,a))) (m : EstimatorSequence Ω Param) :=
  ∀ᶠ n in atTop, ∀ᵐ ω ∂P, m.estimate n ω∈FaceLeftHeldDomain a ∧
    IsMaxOn (likelihood (fun i : Fin n ↦ s.obs i ω)) (FaceLeftHeldDomain a) (m.estimate n ω)

theorem heldCollision_negFits {a b : ℝ} (s : IIDSample P (law (a,b,a)))
    (m : EstimatorSequence Ω Param) (hm : HeldLeftCollisionFits s m) :
    HeldCollisionFits (negSample s) (negEstimator m) := by
  filter_upwards [hm] with n hn
  filter_upwards [hn] with ω h
  let p := m.estimate n ω
  have hp : p∈FaceLeftHeldDomain a := h.1
  have hd : p.1<p.2.1 ∧ p.1≤p.2.2 ∧ p.2.2≤p.2.1 := hp.1
  refine ⟨⟨⟨by change -p.2.1< -p.1; linarith [hd.1],
    by change -p.2.1≤ -p.2.2; linarith [hd.2.2],
    by change -p.2.2≤ -p.1; linarith [hd.2.1]⟩,
    by change -p.1= -a; rw [hp.2]⟩,?_⟩
  intro q hq
  rcases q with ⟨A,B,C⟩
  have hD : A<B ∧ A≤C ∧ C≤B := hq.1
  have hheld : B= -a := hq.2
  have hc : (-B,-A,-C)∈FaceLeftHeldDomain a :=
    ⟨⟨by linarith [hD.1],by linarith [hD.2.2],by linarith [hD.2.1]⟩,by change -B=a; linarith⟩
  let x : Fin n→ℝ := fun i ↦ s.obs i ω
  have he : likelihood (fun i ↦ -x i) (A,B,C)=likelihood x (-B,-A,-C) := by
    unfold likelihood
    apply Finset.prod_congr rfl
    intro i _
    simpa using density_neg (-B) (-A) (-C) (x i)
  have he' : likelihood (fun i ↦ -x i) (-p.2.1,-p.1,-p.2.2)=likelihood x p := by
    unfold likelihood
    exact Finset.prod_congr rfl fun i _ ↦ density_neg p.1 p.2.1 p.2.2 (x i)
  change likelihood (fun i ↦ -x i) (A,B,C) ≤ likelihood (fun i ↦ -x i) (-p.2.1,-p.1,-p.2.2)
  rw [he,he']
  exact h.2 hc


theorem heldLeftCollision_joint_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,a))) (m : EstimatorSequence Ω Param) (hm : HeldLeftCollisionFits s m) :
    let := poissonLaw_probability 1
    let F := (poissonLaw 1).map (fun η ↦ -fixedFacePoissonOutput (b-a) η)
    let := (Measure.isProbabilityMeasure_map_iff
      ((fixedFacePoissonOutput_measurable (b-a)).neg.aemeasurable)).mpr (poissonLaw_probability 1)
    TendstoInDistribution (fun n ω ↦ (rate n*((m.estimate n ω).2.1-b),
      (n:ℝ)*((m.estimate n ω).2.2-a))) atTop id (fun _ ↦ P)
        ((gaussianReal 0 ((b-a)^2).toNNReal).prod F) := by
  let := poissonLaw_probability 1
  let T := fixedFacePoissonOutput (-a- -b)
  let F := (poissonLaw 1).map T
  letI : IsProbabilityMeasure F := (Measure.isProbabilityMeasure_map_iff
    (fixedFacePoissonOutput_measurable _).aemeasurable).mpr inferInstance
  let Q := gaussianReal 0 ((-a- -b)^2).toNNReal
  let G := (poissonLaw 1).map (fun η ↦ -fixedFacePoissonOutput (b-a) η)
  letI : IsProbabilityMeasure G := (Measure.isProbabilityMeasure_map_iff
    ((fixedFacePoissonOutput_measurable _).neg.aemeasurable)).mpr inferInstance
  let g : ℝ→ℝ := fun x ↦ -x
  let φ := Prod.map g g
  have hg : Continuous g := continuous_neg
  have h := (heldCollision_joint_limit (a:= -b) (b:= -a) (by linarith)
    (negSample s) (negEstimator m) (heldCollision_negFits s m hm)).continuous_comp
      (g:=φ) (hg.prodMap hg)
  have hQ : Q.map g=gaussianReal 0 ((b-a)^2).toNNReal := by
    have h' : g=fun x : ℝ ↦ (-1)*x := by funext x; simp [g]
    rw [h',show Q=gaussianReal 0 ((-a- -b)^2).toNNReal from rfl,gaussianReal_map_const_mul]
    norm_num
    congr 1
    ring_nf
  have hF : F.map g=G := by
    unfold F G T
    rw [Measure.map_map hg.measurable (fixedFacePoissonOutput_measurable _),show -a- -b=b-a by ring]
    rfl
  have hmap : (Q.prod F).map φ=(gaussianReal 0 ((b-a)^2).toNNReal).prod G := by
    rw [show φ=Prod.map g g from rfl,← Measure.map_prod_map _ _ hg.measurable hg.measurable,hQ,hF]
  have he : (⟨(Q.prod F).map (φ ∘ id),inferInstance⟩ : ProbabilityMeasure (ℝ × ℝ)) =
      ⟨((gaussianReal 0 ((b-a)^2).toNNReal).prod G).map id,inferInstance⟩ :=
    Subtype.ext (by
      change (Q.prod F).map φ=((gaussianReal 0 ((b-a)^2).toNNReal).prod G).map id
      rw [hmap,Measure.map_id])
  have h' : TendstoInDistribution (fun n ω ↦ φ
      (rate n*(((negEstimator m).estimate n ω).1- -b),
      fixedFaceFitOutput (-a) n ((negEstimator m).estimate n ω))) atTop id (fun _ ↦ P)
      ((gaussianReal 0 ((b-a)^2).toNNReal).prod G) :=
    ⟨h.forall_aemeasurable,measurable_id.aemeasurable,he ▸ h.tendsto⟩
  refine h'.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp only [φ,g,Prod.map_apply,negEstimator,fixedFaceFitOutput]
  apply Prod.ext <;> simp <;> ring

end Asymptotics.Endpoint.Triang
end
