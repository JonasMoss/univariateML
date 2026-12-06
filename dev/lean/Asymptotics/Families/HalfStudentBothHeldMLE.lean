module
public import Asymptotics.Families.HalfStudentBothHeldWindow

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal
namespace Asymptotics.HalfStudentBothHeldMLE
open HalfStudentNormalConfine HalfStudentNormalBulk HalfStudentNormalHeldRate HalfStudentNormalApprox HalfStudentNormalComparison
open HalfStudentBothHeldRegret HalfStudentBothHeldWindow
open HalfStudentNormalMLE (chosen profile_eq scaleProfile scaleProfile_pos modeEst mark_eq)
open HalfNormalProfileLimit (K mark markLaw markLaw_probability profileMap profileMap_cont selector selector_max selector_measurable
  GoodRadius goodRadius goodRadius_spec criterion_unique coord coord_exact coord_measurable)
open HalfFacePathLaw (markPath)
open HalfFaceNormalProfile (root root_continuous)
open TwoPieceStudentRegular (V)

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def edgeVector (m : EstimatorSequence Ω V) (n : ℕ) (ω : Ω) : ℝ×ℝ :=
  ((n:ℝ)*m.estimate n ω 0,(n:ℝ)*m.estimate n ω 1)

theorem edgeVector_measurable (m : EstimatorSequence Ω V) (n : ℕ) : Measurable (edgeVector m n) := by
  unfold edgeVector
  exact (((PiLp.continuous_apply 2 _ 0).measurable.comp (m.measurable_estimate n)).const_mul _).prodMk
    (((PiLp.continuous_apply 2 _ 1).measurable.comp (m.measurable_estimate n)).const_mul _)

theorem edgeVector_tight {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬heldGlobalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    BoundedInProbability P (edgeVector m) := by
  intro η hη
  obtain ⟨B,hB,hBt⟩ := nRate_tight hb s m hf η hη
  refine ⟨B,hB,?_⟩
  filter_upwards [hBt] with n hn
  apply (measure_mono ?_).trans_lt hn
  intro ω hw
  change B<‖edgeVector m n ω‖ at hw
  change B<‖nRate m n ω‖
  rw [nRate,Prod.norm_def]
  exact hw.trans_le (le_max_left _ _)

noncomputable def proxyMap (b R : ℝ) (z : K×C(K,ℝ)) : ℝ×ℝ :=
  (R*(z.1:ℝ),root (b*z.2 z.1))

theorem proxyMap_cont (b R : ℝ) : Continuous (proxyMap b R) := by
  unfold proxyMap
  exact ((continuous_subtype_val.comp continuous_fst).const_mul R).prodMk
    (root_continuous.comp ((continuous_eval.comp (continuous_snd.prodMk continuous_fst)).const_mul b))

noncomputable def proxy {b R : ℝ} (hR : 0<R) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V) (n : ℕ) (ω : Ω) :=
  proxyMap b R (coord hR s (modeEst m) n ω,markPath s (mark R) n ω)

noncomputable def windowVector {b R : ℝ} (hR : 0<R) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V) (n : ℕ) (ω : Ω) :=
  if |(n:ℝ)*m.estimate n ω 0|≤R then edgeVector m n ω else proxy hR s m n ω

theorem mark_limit {b R : ℝ} (hb : 0<b) (hR : 0<R) (s : IIDSample P (Q b)) :
    let _ := markLaw_probability (b:=sqrt 2*b) hR
    TendstoInDistribution (fun n ω ↦ markPath s (mark R) n ω) atTop id (fun _ ↦ P) (markLaw (sqrt 2*b) R) := by
  let _ := markLaw_probability (b:=sqrt 2*b) hR
  have h := (HalfStudentNormalVector.mark_vector_limit hb hR s).continuous_comp continuous_fst
  refine ⟨h.forall_aemeasurable,aemeasurable_id,?_⟩
  have he : (⟨(markLaw (sqrt 2*b) R).map id,inferInstance⟩ : ProbabilityMeasure C(K,ℝ))=
      ⟨((markLaw (sqrt 2*b) R).prod HalfStudentNormalVector.normal).map (Prod.fst ∘ id),inferInstance⟩ := by
    apply Subtype.ext
    change (markLaw (sqrt 2*b) R).map id=((markLaw (sqrt 2*b) R).prod HalfStudentNormalVector.normal).map (Prod.fst ∘ id)
    rw [Measure.map_id,Function.comp_id,Measure.map_fst_prod,measure_univ,one_smul]
  rw [he]
  exact h.tendsto

theorem proxy_measurable {b R : ℝ} (hb : 0<b) (hR : 0<R) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V) (n : ℕ) :
    AEMeasurable (proxy hR s m n) P := by
  let _ := markLaw_probability (b:=sqrt 2*b) hR
  exact (proxyMap_cont _ _).measurable.comp_aemeasurable
    ((coord_measurable hR s (modeEst m) n).prodMk ((mark_limit hb hR s).forall_aemeasurable n))

theorem windowVector_measurable {b R : ℝ} (hb : 0<b) (hR : 0<R) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V) (n : ℕ) :
    AEMeasurable (windowVector hR s m n) P := by
  let A := {ω | |(n:ℝ)*m.estimate n ω 0|≤R}
  have hm : Measurable (fun ω ↦ (n:ℝ)*m.estimate n ω 0) :=
    ((PiLp.continuous_apply 2 _ 0).measurable.comp (m.measurable_estimate n)).const_mul _
  have hA : NullMeasurableSet A P := nullMeasurableSet_le (continuous_abs.measurable.comp_aemeasurable hm.aemeasurable) aemeasurable_const
  have he : windowVector hR s m n=A.piecewise (edgeVector m n) (proxy hR s m n) := by
    funext ω
    by_cases h : ω∈A
    · exact (if_pos h).trans (piecewise_eq_of_mem A _ _ h).symm
    · exact (if_neg h).trans (piecewise_eq_of_notMem A _ _ h).symm
  rw [he]
  exact ((edgeVector_measurable m n).aestronglyMeasurable.restrict.piecewise hA
    (proxy_measurable hb hR s m n).aestronglyMeasurable.restrict).aemeasurable

noncomputable def windowBad {b R : ℝ} (hR : 0<R) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V) (ε : ℝ) (n : ℕ) :=
  {ω | (∃ k : K,profileMap (sqrt 2*b) R (markPath s (mark R) n ω) (coord hR s (modeEst m) n ω)+ε<
      profileMap (sqrt 2*b) R (markPath s (mark R) n ω) k) ∨
    ε≤‖windowVector hR s m n ω-proxy hR s m n ω‖}

theorem regret_controls {b R B ε δ : ℝ} (hb : 0<b) (hR : 0<R) (hB : 0<B) (hε : 0<ε) (hδ : 0<δ)
    (hd1 : δ≤scaleProfile b*ε/8) (hd2 : δ≤ε^2/(8*b*B))
    (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V) {n : ℕ} (hn : 0<n) (ω : Ω)
    (hfit : localGood s n ω (m.estimate n ω)) (hBq : ‖nRate m n ω‖≤B)
    (hregret : regret s R n ω (m.estimate n ω)≤4*δ) :
    ω∉windowBad hR s m ε n := by
  let q := m.estimate n ω
  let a := coord hR s (modeEst m) n ω
  let g := profileMap (sqrt 2*b) R (markPath s (mark R) n ω)
  by_cases hmode : |(n:ℝ)*q 0|≤R
  · have hk : R*(a:ℝ)=(n:ℝ)*q 0 := coord_exact hR s (modeEst m) n ω hmode
    have hP : profile s n ω (R*(chosen R s n ω:ℝ))-profile s n ω ((n:ℝ)*q 0)=
        scaleProfile b*(g (chosen R s n ω)-g a) := by
      rw [← hk,profile_eq hb,profile_eq hb]
      change scaleProfile b*g (chosen R s n ω)-scaleProfile b*g a=_
      ring
    have hP0 : 0≤profile s n ω (R*(chosen R s n ω:ℝ))-profile s n ω ((n:ℝ)*q 0) := by
      rw [hP]
      exact mul_nonneg (scaleProfile_pos hb).le (sub_nonneg.mpr (selector_max g (mem_univ a)))
    have hW0 : 0≤((n:ℝ)*q 1-optWidth s n ω ((n:ℝ)*q 0))^2/(b*((n:ℝ)*q 1)) :=
      div_nonneg (sq_nonneg _) (mul_nonneg hb.le (mul_nonneg (Nat.cast_nonneg n) hfit.1.1.1))
    unfold regret at hregret
    intro hw
    rcases hw with ⟨k,hk'⟩|hw
    · have h := selector_max g (mem_univ k)
      change g k≤g (chosen R s n ω) at h
      change g a+ε<g k at hk'
      have h' := mul_lt_mul_of_pos_left (show ε<g (chosen R s n ω)-g a by linarith) (scaleProfile_pos hb)
      rw [hP] at hregret
      linarith only [h',hregret,hW0,hd1,show 0<scaleProfile b*ε by positivity [scaleProfile_pos hb]]
    · have hW : |(n:ℝ)*q 1-optWidth s n ω ((n:ℝ)*q 0)|<ε := by
        by_cases hz : q 1=0
        · rw [held_no_cross_of_zero hb s hn ω (competitive hb s n ω hfit.2.1 hfit.1).1 hz,hz,mul_zero,sub_self,abs_zero]
          exact hε
        have hA : 0<(n:ℝ)*q 1 := mul_pos (Nat.cast_pos.mpr hn) (lt_of_le_of_ne hfit.1.1.1 (Ne.symm hz))
        have hgap : ((n:ℝ)*q 1-optWidth s n ω ((n:ℝ)*q 0))^2/(b*((n:ℝ)*q 1))≤4*δ := by linarith only [hregret,hP0]
        have hgap' := (div_le_iff₀ (mul_pos hb hA)).mp hgap
        have hB' : (n:ℝ)*q 1≤B := by
          unfold nRate at hBq
          simp only [Prod.norm_def,max_le_iff,Real.norm_eq_abs] at hBq
          exact (le_abs_self _).trans hBq.1.2
        have hbound := mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_left hB' hb.le) (show 0≤4*δ by positivity)
        have he := (le_div_iff₀ (show 0<8*b*B by positivity)).mp hd2
        by_contra! hbad
        have hs := pow_le_pow_left₀ hε.le hbad 2
        rw [sq_abs] at hs
        nlinarith only [hgap',hbound,he,hs,sq_pos_of_pos hε]
      have hvec : ‖windowVector hR s m n ω-proxy hR s m n ω‖<ε := by
        rw [windowVector,if_pos hmode]
        unfold edgeVector proxy proxyMap
        change ‖(((n:ℝ)*q 0,(n:ℝ)*q 1)-(R*(a:ℝ),root (b*markPath s (mark R) n ω a)))‖<ε
        rw [hk,mark_eq,hk]
        simp only [Prod.sub_def,Prod.norm_def,Real.norm_eq_abs,max_lt_iff,sub_self,abs_zero]
        exact ⟨hε,hW⟩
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

theorem windowBad_tendsto {b R ε : ℝ} (hb : 0<b) (hR : 0<R) (hε : 0<ε)
    (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬heldGlobalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (windowBad hR s m ε n)) atTop (𝓝 0) := by
  have ht := nRate_tight hb s m hf
  apply tendsto_order.2
  refine ⟨fun y hy ↦ Eventually.of_forall fun n ↦ hy.trans_le bot_le,?_⟩
  intro η hη
  let e := min η 1/2
  have he : 0<e := ENNReal.div_pos (lt_min hη one_pos).ne' (by norm_num)
  obtain ⟨B₀,hB₀,hBtail⟩ := ht e he
  let B := B₀+1
  have hB : 0<B := by dsimp [B]; linarith
  let δ := min 1 (min (scaleProfile b*ε/8) (ε^2/(8*b*B)))
  have hδ : 0<δ := by unfold δ; positivity [scaleProfile_pos hb]
  have hd1 : δ≤scaleProfile b*ε/8 := (min_le_right _ _).trans (min_le_left _ _)
  have hd2 : δ≤ε^2/(8*b*B) := (min_le_right _ _).trans (min_le_right _ _)
  obtain ⟨L,hL,hreg⟩ := good_regret hb hR hB hδ (min_le_left _ _) s
  have hE : Tendsto (fun n ↦ P (edgeBad s L δ n)) atTop (𝓝 0) := HalfStudentSignedWindow.edge_window hb hL hδ s
  have hQ : Tendsto (fun n ↦ P (bulkBad s L δ n)) atTop (𝓝 0) := HalfStudentHeldBulkSmall.bulk_vanish_window hb hL hδ s
  have hloc := localGood_failure hb s m hf
  have hsum : Tendsto (fun n ↦ P {ω | ¬localGood s n ω (m.estimate n ω)}+
      P (edgeBad s L δ n)+P (bulkBad s L δ n)) atTop (𝓝 0) := by
    simpa only [add_zero] using (hloc.add hE).add hQ
  filter_upwards [eventually_gt_atTop (0:ℕ),hreg,hBtail,hsum.eventually (Iio_mem_nhds he)] with n hn hgood htail hsmall
  let F := {ω | ¬localGood s n ω (m.estimate n ω)}
  let T := {ω | B₀<‖nRate m n ω‖}
  have hsub : windowBad hR s m ε n⊆((F∪edgeBad s L δ n)∪bulkBad s L δ n)∪T := by
    intro ω hw
    by_contra! hbad
    simp only [mem_union,not_or,F,T,mem_setOf_eq,not_not] at hbad
    obtain ⟨⟨⟨hf',he'⟩,hq'⟩,ht'⟩ := hbad
    have hBq := (not_lt.mp ht').trans (show B₀≤B by dsimp [B]; linarith)
    have hrr := hgood ω (m.estimate n ω) hf' hBq he' hq'
    exact (regret_controls hb hR hB hε hδ hd1 hd2 s m hn ω hf' hBq hrr) hw
  have hu : P (windowBad hR s m ε n)≤P F+P (edgeBad s L δ n)+P (bulkBad s L δ n)+P T :=
    (measure_mono hsub).trans ((measure_union_le _ _).trans
      (add_le_add_left ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)) _))
  exact hu.trans_lt ((ENNReal.add_lt_add hsmall htail).trans_le (by change min η 1/2+min η 1/2≤η; rw [ENNReal.add_halves]; exact min_le_left _ _))

noncomputable def limitMap (b R : ℝ) (p : C(K,ℝ)) := proxyMap b R (selector (profileMap (sqrt 2*b) R p),p)
theorem limitMap_measurable (b R : ℝ) : Measurable (limitMap b R) :=
  (proxyMap_cont b R).measurable.comp
    ((selector_measurable.comp (profileMap_cont _ _).measurable).prodMk measurable_id)

theorem window_limit {b R : ℝ} (hb : 0<b) (hR : GoodRadius (sqrt 2*b) R)
    (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬heldGlobalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    let _ := markLaw_probability (b:=sqrt 2*b) hR.1
    TendstoInDistribution (windowVector hR.1 s m) atTop (limitMap b R) (fun _ ↦ P) (markLaw (sqrt 2*b) R) := by
  let _ := markLaw_probability (b:=sqrt 2*b) hR.1
  let N := markLaw (sqrt 2*b) R
  let G := profileMap (sqrt 2*b) R
  have hG : Continuous G := profileMap_cont _ _
  have hz := mark_limit hb hR.1 s
  have huniq : ∀ᵐ z ∂N,∀ k : K,IsMaxOn (G z) univ k→k=selector (G z) := by
    filter_upwards [criterion_unique hR] with z hz k hk
    exact hz k _ hk (selector_max _)
  have ha : ∀ ε>0,Tendsto (fun n ↦ P {ω | ∃ k : K,
      G (markPath s (mark R) n ω) (coord hR.1 s (modeEst m) n ω)+ε<G (markPath s (mark R) n ω) k}) atTop (𝓝 0) := by
    intro ε he
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (windowBad_tendsto hb hR.1 he s m hf)
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono (fun ω h ↦ Or.inl h)
  have H := HalfWindowPayload.approx_payload_limit (fun n ω ↦ markPath s (mark R) n ω) G hG hz
    (coord hR.1 s (modeEst m)) (fun z ↦ selector (G z))
    (coord_measurable hR.1 s (modeEst m)) (selector_measurable.comp hG.measurable) ha huniq
  have hproxy : TendstoInDistribution (proxy hR.1 s m) atTop (limitMap b R) (fun _ ↦ P) N :=
    H.continuous_comp (proxyMap_cont b R)
  have herr : TendstoInMeasure P (fun n ω ↦ windowVector hR.1 s m n ω-proxy hR.1 s m n ω) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε he
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (windowBad_tendsto hb hR.1 he s m hf)
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω h
    apply Or.inr
    change ε≤‖(windowVector hR.1 s m n ω-proxy hR.1 s m n ω)-0‖ at h
    simpa only [sub_zero] using h
  exact tendstoInDistribution_of_tendstoInMeasure_sub _ _ hproxy herr (windowVector_measurable hb hR.1 s m)

noncomputable def windowLaw (b R : ℝ) (hR : GoodRadius (sqrt 2*b) R) : ProbabilityMeasure (ℝ×ℝ) :=
  let _ := markLaw_probability (b:=sqrt 2*b) hR.1
  ⟨(markLaw (sqrt 2*b) R).map (limitMap b R),
    (Measure.isProbabilityMeasure_map_iff (limitMap_measurable b R).aemeasurable).mpr inferInstance⟩

/-- Actual doubly-held MLE edge limit. The cap never binds on the
positive profile, and the shape/width n-rate removes the bulk term. -/
theorem global_edge_limit {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬heldGlobalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    let hB : 0<sqrt 2*b := by positivity
    ∃ L : ProbabilityMeasure (ℝ×ℝ),
      TendstoInDistribution (edgeVector m) atTop id (fun _ ↦ P) (L : Measure (ℝ×ℝ)) ∧
      Tendsto (fun A : ℝ ↦ windowLaw b (goodRadius (sqrt 2*b) hB A)
        (goodRadius_spec hB A).2) atTop (𝓝 L) := by
  let hB : 0<sqrt 2*b := by positivity
  let Z (A : ℝ) := windowVector (goodRadius_spec hB A).2.1 s m
  let N (A : ℝ) := windowLaw b (goodRadius (sqrt 2*b) hB A) (goodRadius_spec hB A).2
  have hZ (A : ℝ) (_ : 0<A) : TendstoInDistribution (Z A) atTop id (fun _ ↦ P) (N A : Measure (ℝ×ℝ)) := by
    let _ := markLaw_probability (b:=sqrt 2*b) (goodRadius_spec hB A).2.1
    have h := window_limit hb (goodRadius_spec hB A).2 s m hf
    refine ⟨h.forall_aemeasurable,aemeasurable_id,?_⟩
    have he : (⟨(N A : Measure (ℝ×ℝ)).map id,inferInstance⟩ : ProbabilityMeasure (ℝ×ℝ))=N A := Subtype.ext Measure.map_id
    rw [he]
    exact h.tendsto
  apply HalfWindowPayload.vector_limit_of_windows (edgeVector m) (fun n ↦ (edgeVector_measurable m n).aemeasurable)
    (edgeVector_tight hb s m hf) Z N hZ
  intro ε he
  obtain ⟨B,hB',hBt⟩ := edgeVector_tight hb s m hf (ENNReal.ofReal ε) (ENNReal.ofReal_pos.mpr he)
  filter_upwards [eventually_ge_atTop B] with A hA
  filter_upwards [hBt] with n hn
  apply (measure_mono (t:={ω | B<‖edgeVector m n ω‖}) ?_).trans hn.le
  intro ω hω
  by_contra! hbad
  change ¬B<‖edgeVector m n ω‖ at hbad
  have hbad' := not_lt.mp hbad
  simp only [edgeVector,Prod.norm_def,max_le_iff,Real.norm_eq_abs] at hbad'
  have hmode : |(n:ℝ)*(m.estimate n ω) 0|≤goodRadius (sqrt 2*b) hB A :=
    hbad'.1.trans (hA.trans (goodRadius_spec hB A).1.le)
  apply hω
  change edgeVector m n ω=windowVector (goodRadius_spec hB A).2.1 s m n ω
  rw [windowVector,if_pos hmode]

end Sample
#print axioms global_edge_limit
#print axioms window_limit
#print axioms windowBad_tendsto
end Asymptotics.HalfStudentBothHeldMLE
end
