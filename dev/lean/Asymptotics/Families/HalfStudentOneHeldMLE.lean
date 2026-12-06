module
public import Asymptotics.Families.HalfStudentOneHeldWindow

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal
namespace Asymptotics.HalfStudentOneHeldMLE
open HalfStudentNormalConfine HalfStudentNormalBulk HalfStudentNormalHeldRate HalfStudentNormalApprox HalfStudentNormalComparison HalfStudentNormalVector
open HalfStudentOneHeldChart HalfStudentOneHeldRegret HalfStudentOneHeldWindow
open HalfStudentNormalMLE (W fitVector fitVector_measurable payload chosen profile_eq scaleProfile scaleProfile_pos modeEst mark_eq score_coordinates)
open HalfFaceNormalProfile (root root_continuous)
open HalfNormalProfileLimit (K mark markLaw markLaw_probability profileMap profileMap_cont selector selector_max selector_measurable GoodRadius goodRadius goodRadius_spec criterion_unique coord coord_exact coord_measurable)
open HalfFacePathLaw (markPath)
open TwoPieceStudentRegular (V)
section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def proxyMap (h : Bool) (b R : ℝ) (z : K×(C(K,ℝ)×E)) : W :=
  ((R*(z.1:ℝ),root (b*z.2.1 z.1)),
    (slope h*lineOpt (slope h) (z.2.2 0) (z.2.2 1),lineOpt (slope h) (z.2.2 0) (z.2.2 1)))

theorem proxyMap_cont (h : Bool) (b R : ℝ) : Continuous (proxyMap h b R) := by
  have h (i : Fin 2) : Continuous (fun z : K×(C(K,ℝ)×E) ↦ z.2.2 i) :=
    (PiLp.continuous_apply 2 _ i).comp continuous_snd.snd
  have he : Continuous (fun z : K×(C(K,ℝ)×E) ↦ z.2.1 z.1) :=
    continuous_eval.comp (continuous_snd.fst.prodMk continuous_fst)
  unfold proxyMap lineOpt
  exact ((continuous_subtype_val.comp continuous_fst).const_mul R |>.prodMk
    (root_continuous.comp (he.const_mul b)) |>.prodMk (by fun_prop))

noncomputable def proxy (h : Bool) {b R : ℝ} (hR : 0<R) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V) (n : ℕ) (ω : Ω) :=
  proxyMap h b R (coord hR s (modeEst m) n ω,payload R s n ω)

noncomputable def windowVector (h : Bool) {b R : ℝ} (hR : 0<R) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V) (n : ℕ) (ω : Ω) :=
  if |(n:ℝ)*(m.estimate n ω) 0|≤R then fitVector b m n ω else proxy h hR s m n ω

theorem proxy_measurable (h : Bool) {b R : ℝ} (hb : 0<b) (hR : 0<R) (s : IIDSample P (Q b))
    (m : EstimatorSequence Ω V) (n : ℕ) : AEMeasurable (proxy h hR s m n) P := by
  let _ := markLaw_probability (b:=sqrt 2*b) hR
  exact (proxyMap_cont h b R).measurable.comp_aemeasurable
    ((coord_measurable hR s (modeEst m) n).prodMk ((mark_vector_limit hb hR s).forall_aemeasurable n))

theorem windowVector_measurable (h : Bool) {b R : ℝ} (hb : 0<b) (hR : 0<R) (s : IIDSample P (Q b))
    (m : EstimatorSequence Ω V) (n : ℕ) : AEMeasurable (windowVector h hR s m n) P := by
  let A := {ω | |(n:ℝ)*(m.estimate n ω) 0|≤R}
  have hm : Measurable (fun ω ↦ (n:ℝ)*(m.estimate n ω) 0) :=
    ((PiLp.continuous_apply 2 _ 0).measurable.comp (m.measurable_estimate n)).const_mul _
  have hA : NullMeasurableSet A P := nullMeasurableSet_le (continuous_abs.measurable.comp_aemeasurable hm.aemeasurable) aemeasurable_const
  have heq : windowVector h hR s m n=A.piecewise (fitVector b m n) (proxy h hR s m n) := by
    funext ω
    by_cases he : ω∈A
    · exact (if_pos he).trans (piecewise_eq_of_mem A _ _ he).symm
    · exact (if_neg he).trans (piecewise_eq_of_notMem A _ _ he).symm
  rw [heq]
  exact ((fitVector_measurable b m n).aestronglyMeasurable.restrict.piecewise hA
    (proxy_measurable h hb hR s m n).aestronglyMeasurable.restrict).aemeasurable

noncomputable def windowBad (h : Bool) {b R : ℝ} (hR : 0<R) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (ε : ℝ) (n : ℕ) : Set Ω :=
  {ω | (∃ k : K,profileMap (sqrt 2*b) R (markPath s (mark R) n ω)
        (coord hR s (modeEst m) n ω)+ε<profileMap (sqrt 2*b) R (markPath s (mark R) n ω) k) ∨
      ε≤‖windowVector h hR s m n ω-proxy h hR s m n ω‖}

set_option maxHeartbeats 600000 in
theorem good_not_bad (h : Bool) {b R B ε δ : ℝ} (hb : 0<b) (hR : 0<R) (hB : 0<B) (hε : 0<ε)
    (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V) {n : ℕ} (hn : 0<n)
    (ω : Ω) (hlocal : localGood h s n ω (m.estimate n ω))
    (hfit : ‖fitVector b m n ω‖≤B)
    (hδ : 0<δ) (hd1 : δ≤scaleProfile b*ε/8)
    (hd2 : δ≤ε^2/(128*(1+b*B))) (hd3 : δ≤ε^2/(128*(1+|slope h|)^2))
    (hd4 : δ≤ε/4)
    (hreg : regret h s R n ω (m.estimate n ω)≤4*δ)
    (htan : |sqrt n*uCoord b (m.estimate n ω)-slope h*(sqrt n*(m.estimate n ω) 3)|≤δ) :
    ω∉windowBad h hR s m ε n := by
  let q := m.estimate n ω
  let a := coord hR s (modeEst m) n ω
  let g := profileMap (sqrt 2*b) R (markPath s (mark R) n ω)
  by_cases hmode : |(n:ℝ)*q 0|≤R
  · have hh := hreg
    have hk : R*(a:ℝ)=(n:ℝ)*q 0 := coord_exact hR s (modeEst m) n ω hmode
    have hP : profile s n ω (R*(chosen R s n ω:ℝ))-profile s n ω ((n:ℝ)*q 0)=
        scaleProfile b*(g (chosen R s n ω)-g a) := by
      rw [← hk,profile_eq hb,profile_eq hb]
      change scaleProfile b*g (chosen R s n ω)-scaleProfile b*g a=_
      ring
    have hP0 : 0≤profile s n ω (R*(chosen R s n ω:ℝ))-profile s n ω ((n:ℝ)*q 0) := by
      rw [hP]
      exact mul_nonneg (scaleProfile_pos hb).le (sub_nonneg.mpr (selector_max g (mem_univ a)))
    have hW0 : 0≤((n:ℝ)*q 1-optWidth s n ω ((n:ℝ)*q 0))^2/(b*((n:ℝ)*q 1)) :=
      div_nonneg (sq_nonneg _) (mul_nonneg hb.le (mul_nonneg (Nat.cast_nonneg n) hlocal.1.1.1))
    have hU0 : 0≤(3/4)*(sqrt n*q 3-lineOpt (slope h) (X s n ω) (Y s n ω))^2 := by positivity
    unfold regret at hh
    have hδ : δ≤scaleProfile b*ε/8 := hd1
    have hδ' : δ≤ε^2/(128*(1+b*B)) := hd2
    have hδ'' : 4*δ*(1+b*B)≤ε^2/32 := by
      have h := mul_le_mul_of_nonneg_right hδ' (show 0≤1+b*B by positivity)
      have h' : ε^2/(128*(1+b*B))*(1+b*B)=ε^2/128 := by field_simp
      rw [h'] at h
      linarith
    intro hw
    rcases hw with ⟨k,hk'⟩|hw
    · have h := selector_max g (mem_univ k)
      change g k≤g (chosen R s n ω) at h
      change g a+ε<g k at hk'
      have h' := mul_lt_mul_of_pos_left (show ε<g (chosen R s n ω)-g a by linarith) (scaleProfile_pos hb)
      rw [hP] at hh
      linarith only [h',hh,hW0,hU0,hδ,show 0<scaleProfile b*ε by positivity [scaleProfile_pos hb]]
    · have hW : |(n:ℝ)*q 1-optWidth s n ω ((n:ℝ)*q 0)|<ε := by
        by_cases hz : q 1=0
        · rw [HalfStudentBothHeldRegret.held_no_cross_of_zero hb s hn ω (competitive hb s n ω hlocal.2.1 hlocal.1) hz,hz,mul_zero,sub_self,abs_zero]
          exact hε
        have hA : 0<(n:ℝ)*q 1 := mul_pos (Nat.cast_pos.mpr hn) (lt_of_le_of_ne hlocal.1.1.1 (Ne.symm hz))
        have hgap : ((n:ℝ)*q 1-optWidth s n ω ((n:ℝ)*q 0))^2/(b*((n:ℝ)*q 1))≤4*δ := by linarith only [hh,hP0,hU0]
        have hgap' := (div_le_iff₀ (mul_pos hb hA)).mp hgap
        have hB' : (n:ℝ)*q 1≤B := by
          change ‖(((n:ℝ)*q 0,(n:ℝ)*q 1),(sqrt n*uCoord b q,sqrt n*q 3))‖≤B at hfit
          simp only [Prod.norm_def,max_le_iff,Real.norm_eq_abs] at hfit
          exact (le_abs_self _).trans hfit.1.2
        have hδ0 : 0≤4*δ := hW0.trans hgap
        have hbound := mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_left hB' hb.le) hδ0
        have hbound' : 4*δ*(b*B)≤4*δ*(1+b*B) := mul_le_mul_of_nonneg_left (by linarith) hδ0
        by_contra! hbad
        have hs := pow_le_pow_left₀ hε.le hbad 2
        rw [sq_abs] at hs
        nlinarith only [hgap',hbound,hbound',hδ'',hs,sq_pos_of_pos hε]
      let T := lineOpt (slope h) (X s n ω) (Y s n ω)
      have hgap : (3/4)*(sqrt n*q 3-T)^2≤4*δ := by
        change (3/4)*(sqrt n*q 3-lineOpt (slope h) (X s n ω) (Y s n ω))^2≤_
        linarith only [hh,hP0,hW0]
      let E := ε/(2*(1+|slope h|))
      have hE : 0<E := by unfold E; positivity
      have hE' : E≤ε/2 := by
        unfold E
        apply (div_le_iff₀ (show 0<2*(1+|slope h|) by positivity)).mpr
        nlinarith [mul_nonneg hε.le (abs_nonneg (slope h))]
      have hT : |sqrt n*q 3-T|<E := by
        by_contra! hbad
        have hsq := pow_le_pow_left₀ hE.le hbad 2
        rw [sq_abs] at hsq
        have hd : δ≤E^2/32 := by
          unfold E
          convert hd3 using 1
          field_simp [show 1+|slope h|≠0 by positivity]
          ring
        nlinarith only [hgap,hsq,hd,sq_pos_of_pos hE]
      have hU : |sqrt n*uCoord b q-slope h*T|<ε := by
        have htri := abs_sub_le (sqrt n*uCoord b q) (slope h*(sqrt n*q 3)) (slope h*T)
        rw [show slope h*(sqrt n*q 3)-slope h*T=slope h*(sqrt n*q 3-T) by ring,abs_mul] at htri
        have h1 := mul_le_mul_of_nonneg_left hT.le (abs_nonneg (slope h))
        have h2 : |slope h| *E≤ε/2 := by
          unfold E
          rw [← mul_div_assoc]
          apply (div_le_iff₀ (show 0<2*(1+|slope h|) by positivity)).mpr
          nlinarith
        linarith only [htri,htan,h1,h2,hd4,hε]
      have hvec : ‖windowVector h hR s m n ω-proxy h hR s m n ω‖<ε := by
        rw [windowVector,if_pos hmode]
        unfold fitVector proxy proxyMap payload
        change ‖((((n:ℝ)*q 0,(n:ℝ)*q 1),(sqrt n*uCoord b q,sqrt n*q 3))-
          ((R*(a:ℝ),root (b*markPath s (mark R) n ω a)),
            (slope h*lineOpt (slope h) (normalizedScore s (score b) n ω 0) (normalizedScore s (score b) n ω 1),
             lineOpt (slope h) (normalizedScore s (score b) n ω 0) (normalizedScore s (score b) n ω 1))))‖<ε
        rw [hk,mark_eq,hk, (score_coordinates s n ω).1,(score_coordinates s n ω).2]
        simp only [Prod.sub_def,Prod.norm_def,Real.norm_eq_abs,max_lt_iff,sub_self,abs_zero]
        exact ⟨⟨hε,hW⟩,hU,hT.trans_le (hE'.trans (by linarith))⟩
      exact not_lt_of_ge hw hvec
  · have ha : a=chosen R s n ω := by
      unfold a coord chosen HalfNormalProfileLimit.approxPath
      rw [dif_neg (show ¬|(n:ℝ)*(modeEst m).estimate n ω|≤R from hmode)]
      rfl
    intro hw
    rcases hw with ⟨k,hk⟩|hw
    · change g a+ε<g k at hk
      rw [ha] at hk
      have hh := selector_max g (mem_univ k)
      change g k≤g (chosen R s n ω) at hh
      linarith
    · rw [windowVector,if_neg hmode,sub_self,norm_zero] at hw
      exact (not_le_of_gt hε) hw

theorem windowBad_tendsto (h : Bool) {b R ε : ℝ} (hb : 0<b) (hR : 0<R) (hε : 0<ε)
    (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬HalfStudentOneHeldRegret.globalFit h s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (windowBad h hR s m ε n)) atTop (𝓝 0) := by
  let _ := markLaw_probability (b:=sqrt 2*b) hR
  have hpay := boundedInProbability_of_limit (mark_vector_limit hb hR s)
  have hfit := competitive_joint_rate hb s m (fit_failure h hb s m hf)
  have ht := HalfNormalMLE.tight_prod (fitVector b m) (payload R s) hfit hpay
  apply tendsto_order.2
  refine ⟨fun y hy ↦ Eventually.of_forall fun n ↦ hy.trans_le bot_le,?_⟩
  intro η hη
  let e := min η 1/2
  have he : 0<e := ENNReal.div_pos (lt_min hη one_pos).ne' (by norm_num)
  obtain ⟨B₀,hB₀,hBtail⟩ := ht e he
  let B := B₀+1
  have hB : 0<B := by dsimp [B]; linarith
  let δ := min 1 (min (ε/4) (min (scaleProfile b*ε/8) (min (ε^2/(128*(1+b*B))) (ε^2/(128*(1+|slope h|)^2)))))
  have hδ : 0<δ := by unfold δ; positivity [scaleProfile_pos hb]
  obtain ⟨L,hL,hreg⟩ := good_regret h hb hR hB hδ (min_le_left _ _) s
  have hE : Tendsto (fun n ↦ P (HalfStudentBothHeldWindow.edgeBad s L δ n)) atTop (𝓝 0) := HalfStudentSignedWindow.edge_window hb hL hδ s
  have hQ : Tendsto (fun n ↦ P (HalfStudentNormalMLE.bulkBad s L (δ/2) n)) atTop (𝓝 0) := bulk_window hb s hL (half_pos hδ)
  have hloc := localGood_failure h hb s m hf
  have hsum : Tendsto (fun n ↦ P {ω | ¬localGood h s n ω (m.estimate n ω)}+
      P (HalfStudentBothHeldWindow.edgeBad s L δ n)+P (HalfStudentNormalMLE.bulkBad s L (δ/2) n)) atTop (𝓝 0) := by
    simpa only [add_zero] using (hloc.add hE).add hQ
  have hs : Tendsto (fun n : ℕ ↦ sqrt n) atTop atTop := Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [eventually_gt_atTop (0:ℕ),hreg,
    hBtail,hsum.eventually (Iio_mem_nhds he)] with n hn hgood htail hsmall
  let F := {ω | ¬localGood h s n ω (m.estimate n ω)}
  let T := {ω | B₀<‖(fitVector b m n ω,payload R s n ω)‖}
  have hsub : windowBad h hR s m ε n⊆((F∪HalfStudentBothHeldWindow.edgeBad s L δ n)∪HalfStudentNormalMLE.bulkBad s L (δ/2) n)∪T := by
    intro ω hw
    by_contra! hbad
    simp only [mem_union,not_or,F,T,mem_setOf_eq,not_not] at hbad
    obtain ⟨⟨⟨hf',he'⟩,hq'⟩,ht'⟩ := hbad
    have hh := not_lt.mp ht'
    rw [Prod.norm_def,max_le_iff] at hh
    have hB' : B₀≤B := by dsimp [B]; linarith
    have hq := hh.1.trans hB'
    have hp := hh.2.trans hB'
    have hscore : ‖normalizedScore s (score b) n ω‖≤B := (le_max_right _ _).trans hp
    have hX : |X s n ω|≤B := by
      rw [← (score_coordinates s n ω).1,← Real.norm_eq_abs]
      exact (PiLp.norm_apply_le _ _).trans hscore
    have hY : |Y s n ω|≤B := by
      rw [← (score_coordinates s n ω).2,← Real.norm_eq_abs]
      exact (PiLp.norm_apply_le _ _).trans hscore
    obtain ⟨hr,htan⟩ := hgood ω (m.estimate n ω) hf' hq hX hY he' hq'
    have hd1 : δ≤scaleProfile b*ε/8 := (min_le_right _ _).trans ((min_le_right _ _).trans (min_le_left _ _))
    have hd2 : δ≤ε^2/(128*(1+b*B)) := (min_le_right _ _).trans ((min_le_right _ _).trans ((min_le_right _ _).trans (min_le_left _ _)))
    have hd3 : δ≤ε^2/(128*(1+|slope h|)^2) := (min_le_right _ _).trans ((min_le_right _ _).trans ((min_le_right _ _).trans (min_le_right _ _)))
    have hd4 : δ≤ε/4 := (min_le_right _ _).trans (min_le_left _ _)
    exact (good_not_bad h hb hR hB hε s m hn ω hf' hq hδ hd1 hd2 hd3 hd4 hr htan) hw
  have hu : P (windowBad h hR s m ε n)≤P F+P (HalfStudentBothHeldWindow.edgeBad s L δ n)+P (HalfStudentNormalMLE.bulkBad s L (δ/2) n)+P T := by
    exact (measure_mono hsub).trans ((measure_union_le _ _).trans
      (add_le_add_left ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)) _))
  exact hu.trans_lt ((ENNReal.add_lt_add hsmall htail).trans_le (by change min η 1/2+min η 1/2≤η; rw [ENNReal.add_halves]; exact min_le_left _ _))

noncomputable def limitMap (h : Bool) (b R : ℝ) (z : C(K,ℝ)×E) : W :=
  proxyMap h b R (selector (profileMap (sqrt 2*b) R z.1),z)
theorem limitMap_measurable (h : Bool) (b R : ℝ) : Measurable (limitMap h b R) :=
  (proxyMap_cont h b R).measurable.comp
    ((selector_measurable.comp ((profileMap_cont (sqrt 2*b) R).measurable.comp measurable_fst)).prodMk measurable_id)

theorem window_limit (h : Bool) {b R : ℝ} (hb : 0<b) (hR : GoodRadius (sqrt 2*b) R)
    (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬HalfStudentOneHeldRegret.globalFit h s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    let _ := markLaw_probability (b:=sqrt 2*b) hR.1
    TendstoInDistribution (windowVector h hR.1 s m) atTop (limitMap h b R) (fun _ ↦ P)
      ((markLaw (sqrt 2*b) R).prod normal) := by
  let _ := markLaw_probability (b:=sqrt 2*b) hR.1
  let N := (markLaw (sqrt 2*b) R).prod normal
  let G (z : C(K,ℝ)×E) := profileMap (sqrt 2*b) R z.1
  have hG : Continuous G := (profileMap_cont _ _).comp continuous_fst
  have hz : TendstoInDistribution (payload R s) atTop id (fun _ ↦ P) N := mark_vector_limit hb hR.1 s
  have huniq : ∀ᵐ z ∂N,∀ k : K,IsMaxOn (G z) univ k→k=selector (G z) := by
    let pred (p : C(K,ℝ)) : Prop := ∀ k l : K,IsMaxOn (profileMap (sqrt 2*b) R p) univ k →
      IsMaxOn (profileMap (sqrt 2*b) R p) univ l → k=l
    have hp : ∀ᵐ p ∂markLaw (sqrt 2*b) R,pred p := criterion_unique hR
    have hm : Measure.map Prod.fst N=markLaw (sqrt 2*b) R := by simp [N,Measure.map_fst_prod]
    have hp' : ∀ᵐ p ∂Measure.map Prod.fst N,pred p := hm.symm ▸ hp
    have H := ae_of_ae_map (μ:=N) (f:=Prod.fst) measurable_fst.aemeasurable (p:=pred) hp'
    filter_upwards [H] with z hz k hk
    exact hz k _ hk (selector_max _)
  have ha : ∀ ε>0,Tendsto (fun n ↦ P {ω | ∃ k : K,
      G (payload R s n ω) (coord hR.1 s (modeEst m) n ω)+ε<G (payload R s n ω) k}) atTop (𝓝 0) := by
    intro ε he
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (windowBad_tendsto h hb hR.1 he s m hf)
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono (fun ω h ↦ Or.inl h)
  have H := HalfWindowPayload.approx_payload_limit (payload R s) G hG hz (coord hR.1 s (modeEst m))
    (fun z ↦ selector (G z)) (coord_measurable hR.1 s (modeEst m)) (selector_measurable.comp hG.measurable) ha huniq
  have hproxy : TendstoInDistribution (proxy h hR.1 s m) atTop (limitMap h b R) (fun _ ↦ P) N :=
    H.continuous_comp (proxyMap_cont h b R)
  have herr : TendstoInMeasure P (fun n ω ↦ windowVector h hR.1 s m n ω-proxy h hR.1 s m n ω) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε he
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (windowBad_tendsto h hb hR.1 he s m hf)
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hevent
    apply Or.inr
    change ε≤‖(windowVector h hR.1 s m n ω-proxy h hR.1 s m n ω)-0‖ at hevent
    simpa only [sub_zero] using hevent
  exact tendstoInDistribution_of_tendstoInMeasure_sub _ _ hproxy herr (windowVector_measurable h hb hR.1 s m)

noncomputable def windowLaw (h : Bool) (b R : ℝ) (hR : GoodRadius (sqrt 2*b) R) : ProbabilityMeasure W :=
  let _ := markLaw_probability (b:=sqrt 2*b) hR.1
  ⟨((markLaw (sqrt 2*b) R).prod normal).map (limitMap h b R),
    (Measure.isProbabilityMeasure_map_iff (limitMap_measurable h b R).aemeasurable).mpr inferInstance⟩

/-- Actual one-moment-held normal-corner limit, with the independent Poisson edge
and the projected Gaussian ray optimizer. -/
theorem global_physical_limit (h : Bool) {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬HalfStudentOneHeldRegret.globalFit h s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    let hB : 0<sqrt 2*b := by positivity
    ∃ L : ProbabilityMeasure W,
      TendstoInDistribution (fitVector b m) atTop id (fun _ ↦ P) (L : Measure W) ∧
      Tendsto (fun A : ℝ ↦ windowLaw h b (goodRadius (sqrt 2*b) hB A)
        (goodRadius_spec hB A).2) atTop (𝓝 L) := by
  let hB : 0<sqrt 2*b := by positivity
  let Z (A : ℝ) := windowVector h (goodRadius_spec hB A).2.1 s m
  let N (A : ℝ) := windowLaw h b (goodRadius (sqrt 2*b) hB A) (goodRadius_spec hB A).2
  have hZ (A : ℝ) (_ : 0<A) : TendstoInDistribution (Z A) atTop id (fun _ ↦ P) (N A : Measure W) := by
    let _ := markLaw_probability (b:=sqrt 2*b) (goodRadius_spec hB A).2.1
    have h := window_limit h hb (goodRadius_spec hB A).2 s m hf
    refine ⟨h.forall_aemeasurable,aemeasurable_id,?_⟩
    have he : (⟨(N A : Measure W).map id,inferInstance⟩ : ProbabilityMeasure W)=N A := Subtype.ext Measure.map_id
    rw [he]
    exact h.tendsto
  apply HalfWindowPayload.vector_limit_of_windows (fitVector b m) (fun n ↦ (fitVector_measurable b m n).aemeasurable)
    (competitive_joint_rate hb s m (fit_failure h hb s m hf)) Z N hZ
  intro ε he
  have ht := competitive_joint_rate hb s m (fit_failure h hb s m hf)
  obtain ⟨B,hB',hBt⟩ := ht (ENNReal.ofReal ε) (ENNReal.ofReal_pos.mpr he)
  filter_upwards [eventually_ge_atTop B] with A hA
  filter_upwards [hBt] with n hn
  apply (measure_mono (t:={ω | B<‖fitVector b m n ω‖}) ?_).trans hn.le
  intro ω hω
  by_contra! hbad
  change ¬B<‖fitVector b m n ω‖ at hbad
  have hbad' := not_lt.mp hbad
  simp only [fitVector,Prod.norm_def,max_le_iff,Real.norm_eq_abs] at hbad'
  have hmode : |(n:ℝ)*(m.estimate n ω) 0|≤goodRadius (sqrt 2*b) hB A :=
    hbad'.1.1.trans (hA.trans (goodRadius_spec hB A).1.le)
  apply hω
  change fitVector b m n ω = windowVector h (goodRadius_spec hB A).2.1 s m n ω
  rw [windowVector,if_pos hmode]


open HalfStudentNormalReported (inwardParam outwardParam inwardEstimator inward_mem outward_mem inward_outward density_inward)
open HalfHeldCrossingRate (toInward toPhysical translatedLaw)
open HalfStudentNormalHeldGeometry (mean H₀ C)

noncomputable def physicalHeld (h right : Bool) (e b : ℝ) (q : V) : Prop :=
  if h then mean q=toPhysical right e (b*H₀) else HalfStudentNormalHeldGeometry.variance q=b^2*C 0

theorem held_inward_iff (h right : Bool) (e b : ℝ) (q : V) :
    held h b (inwardParam right e q) ↔ physicalHeld h right e b q := by
  cases h
  · exact Iff.of_eq (congrArg (fun x ↦ x=b^2*C 0) (HalfStudentBothHeldReport.variance_inward right e q))
  · change mean (inwardParam right e q)=b*H₀ ↔ mean q=toPhysical right e (b*H₀)
    rw [HalfStudentBothHeldReport.mean_inward]
    cases right <;> simp [toInward,toPhysical] <;> constructor <;> intro h <;> linarith

noncomputable def translatedFit {b : ℝ} (h right : Bool) (e : ℝ)
    (s : IIDSample P (translatedLaw right e 2 (sqrt 2*b))) (n : ℕ) (ω : Ω) (q : V) :=
  q∈D ∧ physicalHeld h right e b q ∧ ∀ p∈D,physicalHeld h right e b p→
    (∏ i∈Finset.range n,density (s.obs i ω) p)≤∏ i∈Finset.range n,density (s.obs i ω) q

theorem translated_fit_inward {b : ℝ} (h right : Bool) (e : ℝ)
    (s : IIDSample P (translatedLaw right e 2 (sqrt 2*b))) (n : ℕ) (ω : Ω) {q : V}
    (hf : translatedFit h right e s n ω q) :
    HalfStudentOneHeldRegret.globalFit h (HalfNormalMLE.inwardSample right e (sqrt 2*b) s) n ω (inwardParam right e q) := by
  refine ⟨inward_mem right e hf.1,(held_inward_iff h right e b q).mpr hf.2.1,fun p hp hh ↦ ?_⟩
  have hheld : physicalHeld h right e b (outwardParam right e p) := by
    apply (held_inward_iff h right e b _).mp
    rwa [inward_outward]
  have ho := hf.2.2 (outwardParam right e p) (outward_mem right e hp) hheld
  have he (i : ℕ) : (HalfNormalMLE.inwardSample right e (sqrt 2*b) s).obs i ω=toInward right e (s.obs i ω) := rfl
  have hp' (i : ℕ) : density (toInward right e (s.obs i ω)) p=density (s.obs i ω) (outwardParam right e p) :=
    (by rw [inward_outward] : density (toInward right e (s.obs i ω)) p=density (toInward right e (s.obs i ω)) (inwardParam right e (outwardParam right e p))).trans (density_inward right e _ _)
  simp_rw [he,hp',density_inward]
  exact ho

/-- Joint law for either one-moment-held normal SSTD row in physical
coordinates. The Boolean chooses ordinary mean (true) or SD (false). -/
theorem translated_global_physical_limit (h right : Bool) (e : ℝ) {b : ℝ} (hb : 0<b)
    (s : IIDSample P (translatedLaw right e 2 (sqrt 2*b))) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬translatedFit h right e s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    let hB : 0<sqrt 2*b := by positivity
    ∃ L : ProbabilityMeasure W,
      TendstoInDistribution (fitVector b (inwardEstimator right e m)) atTop id (fun _ ↦ P) (L : Measure W) ∧
      Tendsto (fun A : ℝ ↦ windowLaw h b (goodRadius (sqrt 2*b) hB A)
        (goodRadius_spec hB A).2) atTop (𝓝 L) := by
  apply global_physical_limit h hb (HalfNormalMLE.inwardSample right e (sqrt 2*b) s)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hf (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ measure_mono (fun ω hbad hgood ↦ hbad (translated_fit_inward h right e s n ω hgood))

end Sample
#print axioms translated_global_physical_limit
#print axioms global_physical_limit
#print axioms window_limit
end Asymptotics.HalfStudentOneHeldMLE
end
