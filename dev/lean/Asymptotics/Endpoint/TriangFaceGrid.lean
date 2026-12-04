module

public import Asymptotics.Endpoint.TriangFacePoisson
import all Asymptotics.Endpoint.PowerBeta
public import Asymptotics.Endpoint.TriangFaceMixed
import all Asymptotics.Threshold.JumpJoint
import all Asymptotics.Endpoint.TriangCharacteristic

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal BigOperators RealInnerProductSpace

namespace Asymptotics.Endpoint.Triang

/-- Continuity of the profile root under perturbations of a fixed nonempty
predecessor configuration. No differentiability of the root is needed. -/
theorem faceRoot_tendsto {ι : Type*} (S : Finset ι) (hS : S.Nonempty)
    {y : ℕ → ι → ℝ} {Y : ι → ℝ} {d z : ℕ → ℝ} {D Z : ℝ}
    (hD : 0<D) (hY : ∀ j∈S,Y j<Z)
    (hd : Tendsto d atTop (𝓝 D)) (hz : Tendsto z atTop (𝓝 Z))
    (hy : ∀ j∈S,Tendsto (fun n ↦ y n j) atTop (𝓝 (Y j))) :
    Tendsto (fun n ↦ faceRoot S (y n) (d n) (z n)) atTop
      (𝓝 (faceRoot S Y D Z)) := by
  classical
  let R := faceRoot S Y D Z
  have hR := faceRoot_spec S hS Y hD hY
  have hvalid : ∀ᶠ n in atTop, 0<d n ∧ ∀ j∈S,y n j<z n := by
    refine (hd.eventually (Ioi_mem_nhds hD)).and ?_
    exact (eventually_all_finset S).mpr fun j hj ↦
      (hy j hj).eventually_lt hz (hY j hj)
  have hscore (t : ℝ) (ht : ∀ j∈S,-Y j<t) :
      Tendsto (fun n ↦ faceProfileScore S (y n) (z n) t) atTop
        (𝓝 (faceProfileScore S Y Z t)) := by
    obtain ⟨j,hj⟩ := hS
    have htZ : t+Z≠0 := by linarith [ht j hj,hY j hj]
    unfold faceProfileScore
    apply tendsto_finsetSum
    intro k hk
    have htY : t+Y k≠0 := by linarith [ht k hk]
    exact ((tendsto_const_nhds.add (hy k hk)).inv₀ htY).sub
      ((tendsto_const_nhds.add hz).inv₀ htZ)

  have hinv : Tendsto (fun n ↦ 1/d n) atTop (𝓝 (1/D)) :=
    tendsto_const_nhds.div hd hD.ne'
  apply tendsto_order.2
  constructor
  · intro t ht
    have hlt : t<R := ht
    by_cases htf : ∀ j∈S,-Y j<t
    · have hs := profile_score_strict S hS Y hY htf hlt
      change faceProfileScore S Y Z R<faceProfileScore S Y Z t at hs
      rw [show faceProfileScore S Y Z R=1/D from hR.2] at hs
      filter_upwards [hvalid,hinv.eventually_lt (hscore t htf) hs] with n hn hs'
      exact (faceRoot_gt_iff S hS (y n) hn.1 hn.2).2 (Or.inr hs')
    · push Not at htf
      obtain ⟨j,hj,hjt⟩ := htf
      -- A strictly feasible test below the limiting root avoids the wall.
      have hpos : ∀ j∈S,0<R+Y j := fun j hj ↦ by linarith [hR.1 j hj]
      let e := min ((R-t)/2) ((S.inf' hS (fun j ↦ R+Y j))/2)
      have he : 0<e := by
        apply lt_min (by linarith) 
        obtain ⟨k,hk,heq⟩ := Finset.exists_mem_eq_inf' hS (fun j ↦ R+Y j)
        rw [heq]
        exact div_pos (hpos k hk) (by norm_num)
      have het : e≤(R-t)/2 := min_le_left _ _
      have heY (k : ι) (hk : k∈S) : -Y k<R-e := by
        have hs := Finset.inf'_le (s:=S) (fun j ↦ R+Y j) hk
        have he' := min_le_right ((R-t)/2) ((S.inf' hS (fun j ↦ R+Y j))/2)
        linarith [hpos k hk]
      have hs := profile_score_strict S hS Y hY heY (show R-e<R by linarith)
      change faceProfileScore S Y Z R<faceProfileScore S Y Z (R-e) at hs
      rw [show faceProfileScore S Y Z R=1/D from hR.2] at hs
      filter_upwards [hvalid,hinv.eventually_lt (hscore (R-e) heY) hs] with n hn hs'
      exact (show t<R-e by linarith).trans
        ((faceRoot_gt_iff S hS (y n) hn.1 hn.2).2 (Or.inr hs'))
  · intro t ht
    have htf : ∀ j∈S,-Y j<t := fun j hj ↦ (hR.1 j hj).trans ht
    have hs := profile_score_strict S hS Y hY hR.1 ht
    change faceProfileScore S Y Z t<faceProfileScore S Y Z R at hs
    rw [show faceProfileScore S Y Z R=1/D from hR.2] at hs
    have htn : ∀ᶠ n in atTop, ∀ j∈S,-y n j<t :=
      (eventually_all_finset S).mpr fun j hj ↦
        (hy j hj).neg.eventually (Iio_mem_nhds (htf j hj))
    filter_upwards [hvalid,htn,(hscore t htf).eventually_lt hinv hs] with n hn htn' hs'
    have hr := faceRoot_spec S hS (y n) hn.1 hn.2
    by_contra! h
    rcases h.eq_or_lt with he|he
    · rw [he,hr.2] at hs'
      exact lt_irrefl _ hs'
    · have hh := profile_score_strict S hS (y n) hn.2 htn' he
      change faceProfileScore S (y n) (z n) (faceRoot S (y n) (d n) (z n)) < faceProfileScore S (y n) (z n) t at hh
      rw [hr.2] at hh
      exact (not_lt_of_ge hh.le) hs'

/-- Optimized candidate heights converge under matched arrival perturbations,
including the first candidate with no predecessors. -/
theorem faceProfile_optimized_tendsto {ι : Type*} (S : Finset ι)
    {y : ℕ → ι → ℝ} {Y : ι → ℝ} {d z : ℕ → ℝ} {D Z : ℝ}
    (hD : 0<D) (hY : ∀ j∈S,Y j<Z)
    (hd : Tendsto d atTop (𝓝 D)) (hz : Tendsto z atTop (𝓝 Z))
    (hy : ∀ j∈S,Tendsto (fun n ↦ y n j) atTop (𝓝 (Y j))) :
    Tendsto (fun n ↦ faceProfile S (y n) (d n) (z n)
      (faceRoot S (y n) (d n) (z n))) atTop
      (𝓝 (faceProfile S Y D Z (faceRoot S Y D Z))) := by
  by_cases hS : S.Nonempty
  · have hr := faceRoot_tendsto S hS hD hY hd hz hy
    have hf := (faceRoot_spec S hS Y hD hY).1
    have hZ : 0<faceRoot S Y D Z+Z := by
      obtain ⟨j,hj⟩ := hS
      linarith [hf j hj,hY j hj]
    unfold faceProfile
    apply ((hz.sub hr).div hd hD.ne').add
    apply tendsto_finsetSum
    intro j hj
    have hp : 0<faceRoot S Y D Z+Y j := by linarith [hf j hj]
    exact (Real.continuousAt_log (div_pos hp hZ).ne').tendsto.comp
      ((hr.add (hy j hj)).div (hr.add hz) hZ.ne')
  · have he := Finset.not_nonempty_iff_eq_empty.mp hS
    subst S
    simp only [faceRoot,Finset.not_nonempty_empty,false_and,dif_neg,faceProfile,
      Finset.sum_empty,add_zero]
    exact (hz.sub hz.neg).div hd hD.ne'

/-- On a fixed finite matched configuration, strict gaps between
optimized Poisson candidates persist, including the first-candidate atom. -/
theorem faceProfile_matched_winner {ι : Type*} [Fintype ι]
    (S : ι → Finset ι) {y : ℕ → ι → ℝ} {Y : ι → ℝ}
    {d : ℕ → ℝ} {D : ℝ} (hD : 0<D)
    (hd : Tendsto d atTop (𝓝 D))
    (hy : ∀ j,Tendsto (fun n ↦ y n j) atTop (𝓝 (Y j)))
    (hY : ∀ i j,j∈S i → Y j<Y i)
    (k : ℕ → ι) (k₀ : ι)
    (huniq : ∀ j,j≠k₀ →
      faceProfile (S j) Y D (Y j) (faceRoot (S j) Y D (Y j)) <
      faceProfile (S k₀) Y D (Y k₀) (faceRoot (S k₀) Y D (Y k₀)))
    (hmax : ∀ᶠ n in atTop, ∀ j,
      faceProfile (S j) (y n) (d n) (y n j) (faceRoot (S j) (y n) (d n) (y n j)) ≤
      faceProfile (S (k n)) (y n) (d n) (y n (k n))
        (faceRoot (S (k n)) (y n) (d n) (y n (k n)))) :
    ∀ᶠ n in atTop,k n=k₀ := by
  exact finite_profile_winner_stable _ _ k k₀
    (fun j ↦ faceProfile_optimized_tendsto (S j) hD (hY j) hd (hy j)
      (fun i _ ↦ hy i)) huniq hmax

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Rectangular probability convergence for an exact finite-grid count event,
jointly with the actual fitted lower endpoint. -/
theorem face_box_counts_estimate_rectangle {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : FaceGlobalFits s m)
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
  have hmix (u : ℝ) := face_box_counts_estimate_mixed hab s m hm l r hl hlr hd k u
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
theorem face_box_counts_estimate_distribution {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : FaceGlobalFits s m)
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
    have ht := face_box_counts_estimate_rectangle hab s m hm l r hl hlr hd k B hB hnull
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

/-- Count matching on a finite partition of the window gives a unique
point matching whenever the limiting configuration is simple on the
partition. The point labels may come from unrelated finite types. -/
theorem face_grid_matching {ι κ J : Type*} [Fintype ι] [Fintype κ] [DecidableEq J]
    (x : ι → J) (y : κ → J) (hy : Function.Injective y)
    (hc : ∀ j, Fintype.card {i : ι // x i=j}=Fintype.card {k : κ // y k=j}) :
    ∃ e : κ ≃ ι, ∀ k,x (e k)=y k := by
  classical
  have hex (k : κ) : ∃! i : ι,x i=y k := by
    have h : Fintype.card {k' : κ // y k'=y k}=1 := by
      letI : Unique {k' : κ // y k'=y k} :=
        ⟨⟨k,rfl⟩,fun q ↦ Subtype.ext (hy q.property)⟩
      exact Fintype.card_unique
    have h' : Fintype.card {i : ι // x i=y k}=1 := (hc _).trans h
    obtain ⟨q,hq⟩ := Fintype.card_eq_one_iff.mp h'
    exact ⟨q.val,q.property,fun i hi ↦ congrArg Subtype.val (hq ⟨i,hi⟩)⟩
  let f (k : κ) := Classical.choose (hex k)
  have hf (k : κ) : x (f k)=y k := (Classical.choose_spec (hex k)).1
  have hfi : Function.Injective f := by
    intro k k' he
    apply hy
    rw [← hf,← hf,he]
  have hfs : Function.Surjective f := by
    intro i
    have hpos : 0<Fintype.card {i' : ι // x i'=x i} :=
      Fintype.card_pos_iff.mpr ⟨⟨i,rfl⟩⟩
    rw [hc] at hpos
    obtain ⟨k⟩ := Fintype.card_pos_iff.mp hpos
    have he : x i=y k.val := k.property.symm
    exact ⟨k.val,((Classical.choose_spec (hex k.val)).2 i he).symm⟩
  exact ⟨Equiv.ofBijective f ⟨hfi,hfs⟩,hf⟩

/-- Within a mesh of width ε the matching displaces each point by at
most ε, without any random-length sorting operation. -/
theorem face_grid_matching_distance {ι κ J : Type*} [Fintype ι] [Fintype κ] [DecidableEq J]
    (x : ι → J) (y : κ → J) (X : ι → ℝ) (Y : κ → ℝ)
    (l r : J → ℝ) {ε : ℝ}
    (hy : Function.Injective y)
    (hc : ∀ j,Fintype.card {i : ι // x i=j}=Fintype.card {k : κ // y k=j})
    (hX : ∀ i,X i∈Ioc (l (x i)) (r (x i)))
    (hY : ∀ k,Y k∈Ioc (l (y k)) (r (y k)))
    (hw : ∀ j,r j-l j≤ε) :
    ∃ e : κ ≃ ι, ∀ k, |X (e k)-Y k|≤ε := by
  obtain ⟨e,he⟩ := face_grid_matching x y hy hc
  refine ⟨e,fun k ↦ ?_⟩
  have hx := hX (e k)
  rw [he] at hx
  rw [abs_le]
  exact ⟨by linarith [hx.1,hx.2,(hY k).1,(hY k).2,hw (y k)],
    by linarith [hx.1,hx.2,(hY k).1,(hY k).2,hw (y k)]⟩

/-- A fixed simple configuration has at most one point per cell
eventually along any vanishing-mesh partition. -/
theorem face_grid_eventually_simple {κ J : Type*} [Fintype κ]
    (Y : κ → ℝ) (hY : Function.Injective Y) (y : ℕ → κ → J)
    (l r : ℕ → J → ℝ) {ε : ℕ → ℝ}
    (he : Tendsto ε atTop (𝓝 0))
    (hc : ∀ n k,Y k∈Ioc (l n (y n k)) (r n (y n k)))
    (hw : ∀ n j,r n j-l n j≤ε n) :
    ∀ᶠ n in atTop, Function.Injective (y n) := by
  have hsep : ∀ᶠ n in atTop, ∀ k k' : κ,k≠k' → ε n < |Y k-Y k'| := by
    apply eventually_all.mpr
    intro k
    apply eventually_all.mpr
    intro k'
    by_cases h : k=k'
    · exact Eventually.of_forall fun _ h' ↦ (h' h).elim
    · have hp : 0 < |Y k-Y k'| := abs_pos.mpr (sub_ne_zero.mpr (fun he ↦ h (hY he)))
      exact (he.eventually (Iio_mem_nhds hp)).mono fun _ hn _ ↦ hn
  filter_upwards [hsep] with n hn k k' h
  by_contra hne
  have h1 := hc n k
  have h2 := hc n k'
  rw [← h] at h2
  have hh : |Y k-Y k'|≤ε n := abs_le.mpr ⟨by linarith [h1.1,h1.2,h2.1,h2.2,hw n (y n k)],
    by linarith [h1.1,h1.2,h2.1,h2.2,hw n (y n k)]⟩
  exact (not_lt_of_ge hh) (hn k k' hne)

/-- Unit-intensity mark law is uniform within each integer box. -/
theorem face_boxLocation_interval (j : ℕ) {l r : ℝ}
    (hl : (j:ℝ)≤l) (hlr : l≤r) (hr : r≤(j:ℝ)+1) :
    (boxLocationLaw 1 j).real (Ioc l r)=r-l := by
  letI := boxLocationLaw_probability 1 j
  have hCDF (x : ℝ) (hx : (j:ℝ)≤x) (hx' : x≤(j:ℝ)+1) :
      (boxLocationLaw 1 j).real (Iic x)=x-j := by
    rw [boxLocationLaw_cdf (by norm_num : (0:ℝ)<1),face_boxMass_one]
    simp only [NNReal.coe_one,div_one,Real.rpow_one,min_eq_left hx']
    split_ifs with h
    · linarith
    · rfl
  have hh := measureReal_union (μ := boxLocationLaw 1 j) (s₁ := Iic l) (s₂ := Ioc l r)
    (Set.disjoint_left.mpr fun _ hx hy ↦ not_lt_of_ge hx hy.1) measurableSet_Ioc
  rw [Iic_union_Ioc_eq_Iic hlr,hCDF l hl (hlr.trans hr),hCDF r (hl.trans hlr) hr] at hh
  linarith

/-- The canonical prefix count law has exactly the same product
Poisson masses as the sample grid limit, for any measurable refinement
whose cells within each integer box are half-open intervals. -/
theorem face_poisson_grid_mass {M : ℕ} {J : Type*} [Fintype J]
    (C : J → Set ℝ) (hC : ∀ j,MeasurableSet (C j))
    (hd : Pairwise (fun j k ↦ Disjoint (C j) (C k))) (hc : ∀ x,∃ j,x∈C j)
    (l r : Fin M × J → ℝ)
    (hl : ∀ j,(j.1.val:ℝ)≤l j) (hlr : ∀ j,l j≤r j) (hr : ∀ j,r j≤(j.1.val:ℝ)+1)
    (he : ∀ j,C j.2 ∩ Ioc (j.1.val:ℝ) ((j.1.val:ℝ)+1)=Ioc (l j) (r j))
    (k : Fin M × J → ℕ) :
    (poissonLaw 1).real {ω | poissonCellCounts 1 C ω=k} =
      ∏ j,(poissonMeasure (r j-l j).toNNReal).real {k j} := by
  rw [poissonCellCounts_mass 1 C hC hd hc k]
  apply Finset.prod_congr rfl
  intro j _
  let Q := boxLocationLaw 1 j.1.val
  have hsup := boxLocationLaw_support (by norm_num : (0:ℝ)<1) j.1.val
  have hme : C j.2 =ᵐ[Q] Ioc (l j) (r j) := by
    filter_upwards [hsup] with x hx
    have hh : x∈Ioc (j.1.val:ℝ) ((j.1.val:ℝ)+1) := ⟨hx.1,hx.2.le⟩
    have h := Set.ext_iff.mp (he j) x
    simpa only [mem_inter_iff,hh,and_true] using h
  have hh : Q.real (C j.2)=r j-l j := by
    rw [measureReal_def,measure_congr hme,← measureReal_def]
    exact face_boxLocation_interval _ (hl j) (hlr j) (hr j)
  rw [face_boxMass_one,one_mul,hh]

end Asymptotics.Endpoint.Triang

end
