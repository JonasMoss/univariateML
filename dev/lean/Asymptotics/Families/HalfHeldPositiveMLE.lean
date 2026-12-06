module
public import Asymptotics.Families.HalfHeldPositiveApprox

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal
namespace Asymptotics.HalfHeldPositiveMLE
open HalfHeldGlobalConfine HalfHeldCrossingRate SgedHalfFaceExperiment HalfHeldPositiveApprox
open HalfHeldPositiveUnique (K mark mark_measurable)
open HalfPoissonFiniteLaw HalfFacePathLaw
open HalfNormalProfileLimit (selector selector_measurable selector_max)
noncomputable def drift (v b : ℝ) := jPrime v b*peak v b-1
theorem j_pos {v b : ℝ} (hv : 0<v) (hb : 0<b) : 0<jPrime v b := mul_pos hb (HalfFaceHeldGeometry.slope_pos hv)

noncomputable def criterionMap (v b R : ℝ) (f : C(K,ℝ)) : C(K,ℝ) :=
  ⟨fun k ↦ drift v b*(R*(k:ℝ))-f k,(continuous_subtype_val.const_mul R |>.const_mul _).sub f.continuous⟩

theorem criterionMap_cont (v b R : ℝ) : Continuous (criterionMap v b R) := by
  let L : C(K,ℝ) := ⟨fun k ↦ drift v b*(R*(k:ℝ)),continuous_subtype_val.const_mul R |>.const_mul _⟩
  change Continuous (fun f : C(K,ℝ) ↦ L-f)
  exact continuous_const.sub continuous_id

theorem criterion_eq {v b R : ℝ} (hv : 0<v) (hb : 0<b) {k : ℕ} (u : Fin k→ℝ) :
    criterionMap v b R (sumMarks (mark hv hb (j_pos hv hb) R) u)=
      HalfHeldPositiveUnique.criterion hv hb (j_pos hv hb) (drift v b) (R,u) := by
  ext t
  simp [criterionMap,HalfHeldPositiveUnique.criterion,sumMarks,ContinuousMap.sum_apply]
  ring

def GoodRadius {v b : ℝ} (hv : 0<v) (hb : 0<b) (R : ℝ) : Prop :=
  0<R ∧ ∀ k : ℕ,∀ᵐ u : Fin k→ℝ ∂volume,
    ∀ s t : K,IsMaxOn (HalfHeldPositiveUnique.criterion hv hb (j_pos hv hb) (drift v b) (R,u)) univ s→
      IsMaxOn (HalfHeldPositiveUnique.criterion hv hb (j_pos hv hb) (drift v b) (R,u)) univ t→s=t

theorem exists_good_radius {v b : ℝ} (hv : 0<v) (hb : 0<b) (hc : 0<drift v b) (A : ℝ) :
    ∃ R>A,GoodRadius hv hb R := by
  let I := Ioo (max A 0) (max A 0+1)
  have hm : MeasurableSet I := measurableSet_Ioo
  have hpos : 0<volume I := by dsimp [I]; rw [Real.volume_Ioo]; simp
  let μ : Measure ℝ := volume.restrict I
  have hμ : μ≠0 := by intro h; have hh := congrArg (fun μ : Measure ℝ ↦ μ univ) h; dsimp [μ] at hh; rw [Measure.restrict_apply_univ] at hh; simpa using hpos.ne' hh
  let _ : NeBot (ae μ) := ae_neBot.mpr hμ
  have h := (HalfHeldPositiveUnique.ae_radius_unique hv hb (j_pos hv hb) hc).filter_mono
    (show ae μ≤ae (volume:Measure ℝ) from ae_mono Measure.restrict_le_self)
  obtain ⟨R,hR,hU⟩ := ((ae_restrict_mem (μ:=volume) hm).and h).exists
  have hR0 : 0<R := (le_max_right A 0).trans_lt hR.1
  refine ⟨R,(le_max_left A 0).trans_lt hR.1,hR0,?_⟩
  intro k
  filter_upwards [hU k] with u hu s t hs ht
  exact hu hR0 s t hs ht

noncomputable def goodRadius {v b : ℝ} (hv : 0<v) (hb : 0<b) (hc : 0<drift v b) (A : ℝ) :=
  Classical.choose (exists_good_radius hv hb hc A)
theorem goodRadius_spec {v b : ℝ} (hv : 0<v) (hb : 0<b) (hc : 0<drift v b) (A : ℝ) :
    A<goodRadius hv hb hc A ∧ GoodRadius hv hb (goodRadius hv hb hc A) :=
  Classical.choose_spec (exists_good_radius hv hb hc A)

noncomputable def markLaw {v b : ℝ} (hv : 0<v) (hb : 0<b) (R : ℝ) : Measure C(K,ℝ) :=
  compound (peak v b) (jPrime v b*R) (mark hv hb (j_pos hv hb) R)
theorem markLaw_probability {v b R : ℝ} (hv : 0<v) (hb : 0<b) (hR : 0<R) :
    IsProbabilityMeasure (markLaw hv hb R) :=
  compound_probability (mul_pos (j_pos hv hb) hR)
    ((mark_measurable hv hb (j_pos hv hb)).comp (measurable_const.prodMk measurable_id))

theorem criterion_unique {v b R : ℝ} (hv : 0<v) (hb : 0<b) (hR : GoodRadius hv hb R) :
    ∀ᵐ f ∂markLaw hv hb R,∀ s t : K,
      IsMaxOn (criterionMap v b R f) univ s→IsMaxOn (criterionMap v b R f) univ t→s=t := by
  let B := {f : C(K,ℝ) | ¬∃ s t : K,s≠t ∧ IsMaxOn (criterionMap v b R f) univ s ∧ IsMaxOn (criterionMap v b R f) univ t}
  have hB : MeasurableSet B :=
    (RateupArgmaxUnique.measurable_nonunique_max.preimage (criterionMap_cont v b R).measurable).compl
  have h := compound_ae (f:=mark hv hb (j_pos hv hb) R) (c:=peak v b) (mul_pos (j_pos hv hb) hR.1)
    ((mark_measurable hv hb (j_pos hv hb)).comp (measurable_const.prodMk measurable_id)) hB (by
      intro k
      filter_upwards [hR.2 k] with u hu
      intro hbad
      obtain ⟨s,t,hne,hs,ht⟩ := hbad
      rw [criterion_eq hv hb] at hs ht
      exact hne (hu s t hs ht))
  filter_upwards [h] with f hf s t hs ht
  by_contra hne
  exact hf ⟨s,t,hne,hs,ht⟩

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def closedFit {v b : ℝ} (s : IIDSample P (halfLaw v b)) (n : ℕ) (ω : Ω) (w : ℝ) : Prop :=
  w∈Icc (0:ℝ) 1 ∧ IsMaxOn (fun z ↦ ∏ i∈Finset.range n,ratio v b (s.obs i ω) z) (Icc 0 1) w

theorem closedFit_competitive {v b : ℝ} (s : IIDSample P (halfLaw v b)) {n : ℕ} {ω : Ω} {w : ℝ}
    (h : closedFit s n ω w) : w∈Icc (0:ℝ) 1 ∧ 1≤∏ i∈Finset.range n,ratio v b (s.obs i ω) w := by
  refine ⟨h.1,?_⟩
  have hh := h.2 (show (0:ℝ)∈Icc 0 1 by norm_num)
  simpa [ratio] using hh

theorem fit_rate {v b : ℝ} (hv : 0<v) (hb : 0<b) (s : IIDSample P (halfLaw v b)) (m : EstimatorSequence Ω ℝ)
    (hf : Tendsto (fun n ↦ P {ω | ¬closedFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    BoundedInProbability P (fun (n:ℕ) ω ↦ (n:ℝ)*m.estimate n ω) := by
  apply likelihood_rate hv hb s m
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hf (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ measure_mono (fun ω h hfit ↦ h (closedFit_competitive s hfit))

noncomputable def coord {v b R : ℝ} (hv : 0<v) (hb : 0<b) (hR : 0<R) (s : IIDSample P (halfLaw v b))
    (m : EstimatorSequence Ω ℝ) (n : ℕ) (ω : Ω) : K :=
  if h : |(n:ℝ)*m.estimate n ω|≤R then
    ⟨(n:ℝ)*m.estimate n ω/R,by rw [mem_closedBall,Real.dist_eq,sub_zero,abs_div,abs_of_pos hR]; exact (div_le_one hR).mpr h⟩
  else selector (approxCriterion (R:=R) hv hb s n ω)

theorem approxCriterion_measurable {v b R : ℝ} (hv : 0<v) (hb : 0<b) (s : IIDSample P (halfLaw v b)) (n : ℕ) :
    AEMeasurable (approxCriterion (R:=R) hv hb s n) P :=
  (criterionMap_cont v b R).measurable.comp_aemeasurable
    (Finset.aemeasurable_fun_sum _ fun i _ ↦
      ((mark_measurable hv hb (j_pos hv hb)).comp (measurable_const.prodMk measurable_id)).comp_aemeasurable
        ((s.law i).aemeasurable.const_mul (n:ℝ)))

theorem coord_measurable {v b R : ℝ} (hv : 0<v) (hb : 0<b) (hR : 0<R) (s : IIDSample P (halfLaw v b))
    (m : EstimatorSequence Ω ℝ) (n : ℕ) : AEMeasurable (coord hv hb hR s m n) P := by
  let X (ω : Ω) := (n:ℝ)*m.estimate n ω
  have hm : Measurable X := (m.measurable_estimate n).const_mul (n:ℝ)
  let A := {ω | |X ω|≤R}
  have hA : NullMeasurableSet A P := nullMeasurableSet_le (continuous_abs.measurable.comp_aemeasurable hm.aemeasurable) aemeasurable_const
  have he : (fun ω ↦ (coord hv hb hR s m n ω:ℝ))=A.piecewise (fun ω ↦ X ω/R)
      (fun ω ↦ (selector (approxCriterion (R:=R) hv hb s n ω):ℝ)) := by
    ext ω
    by_cases h : |X ω|≤R
    · rw [coord,dite_eq_left (show |(n:ℝ)*m.estimate n ω|≤R from h)]
      rw [Set.piecewise_eq_of_mem A _ _ (show ω∈A from h)]
    · rw [coord,dite_eq_right (show ¬|(n:ℝ)*m.estimate n ω|≤R from h)]
      rw [Set.piecewise_eq_of_notMem A _ _ (show ω∉A from h)]
  have h : AEMeasurable (fun ω ↦ (coord hv hb hR s m n ω:ℝ)) P := by
    rw [he]
    exact ((hm.div_const R).aestronglyMeasurable.restrict.piecewise hA
      (measurable_subtype_coe.comp_aemeasurable (selector_measurable.comp_aemeasurable
        (approxCriterion_measurable (R:=R) hv hb s n))).aestronglyMeasurable.restrict).aemeasurable
  exact h.subtype_mk

theorem coord_exact {v b R : ℝ} (hv : 0<v) (hb : 0<b) (hR : 0<R) (s : IIDSample P (halfLaw v b))
    (m : EstimatorSequence Ω ℝ) (n : ℕ) (ω : Ω) (h : |(n:ℝ)*m.estimate n ω|≤R) :
    R*(coord hv hb hR s m n ω:ℝ)=(n:ℝ)*m.estimate n ω := by
  unfold coord
  rw [dif_pos h]
  change R*((n:ℝ)*m.estimate n ω/R)=(n:ℝ)*m.estimate n ω
  field_simp [hR.ne']

theorem ratio_pos {v b x w : ℝ} (hv : 0<v) (hb : 0<b) (hw : w∈Ico (0:ℝ) 1) :
    0<ratio v b x w := by
  by_cases h : w=0
  · simp [ratio,h]
  · rw [ratio,if_neg h,if_neg hw.2.ne]
    exact div_pos (SgedKernel.density_pos _ _) (HalfHeldGlobalConfine.half_pos hv hb x)

theorem approx_argmax {v b R ε : ℝ} (hv : 0<v) (hb : 0<b) (hc : 0<drift v b) (hR : 0<R) (he : 0<ε)
    (s : IIDSample P (halfLaw v b)) (m : EstimatorSequence Ω ℝ)
    (hf : Tendsto (fun n ↦ P {ω | ¬closedFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | ∃ k : K,approxCriterion (R:=R) hv hb s n ω (coord hv hb hR s m n ω)+ε<
      approxCriterion (R:=R) hv hb s n ω k}) atTop (𝓝 0) := by
  have herr := actual_uniform_error hv hb hR (ε:=ε/2) (_root_.half_pos he) s
  have hobs : ∀ᵐ ω ∂P,∀ i,0<s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    have h := half_support (v:=v) (b:=b)
    rw [← (s.law i).map_eq] at h
    exact ae_of_ae_map (s.law i).aemeasurable h
  have hE : P {ω | ¬∀ i,0<s.obs i ω}=0 := ae_iff.mp hobs
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero,bot_eq_zero] using hf.add herr) (Eventually.of_forall fun _ ↦ bot_le)
  have hN : Tendsto (fun n : ℕ ↦ (n:ℝ)) atTop atTop := tendsto_natCast_atTop_atTop
  filter_upwards [eventually_gt_atTop (0:ℕ),hN.eventually (eventually_gt_atTop R)] with n hn hnR
  let F := {ω | ¬closedFit s n ω (m.estimate n ω)}
  let A := {ω | ∃ k : K,0≤(k:ℝ) ∧ ε/2 < |actualCriterion R s n ω k-approxCriterion (R:=R) hv hb s n ω k|}
  let E := {ω | ¬∀ i,0<s.obs i ω}
  have hsub : {ω | ∃ k : K,approxCriterion (R:=R) hv hb s n ω (coord hv hb hR s m n ω)+ε<
      approxCriterion (R:=R) hv hb s n ω k}⊆(F∪A)∪E := by
    intro ω hω
    by_contra hbad
    simp only [mem_union,not_or,F,A,E,mem_setOf_eq,not_not] at hbad
    obtain ⟨⟨hf',hA⟩,hx⟩ := hbad
    obtain ⟨k,hk⟩ := hω
    let a := coord hv hb hR s m n ω
    let f := approxCriterion (R:=R) hv hb s n ω
    let w := m.estimate n ω
    change f a+ε<f k at hk
    by_cases hw : |(n:ℝ)*w|≤R
    · have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr hn
      have ha : R*(a:ℝ)=(n:ℝ)*w := coord_exact hv hb hR s m n ω hw
      have ha0 : 0≤(a:ℝ) := by nlinarith [mul_nonneg hn0.le hf'.1.1]
      have hw0 : w∈Ico (0:ℝ) 1 := ⟨hf'.1.1,by
        rw [abs_of_nonneg (mul_nonneg hn0.le hf'.1.1)] at hw
        nlinarith⟩
      have heq : R*(a:ℝ)/(n:ℝ)=w := by rw [ha]; field_simp
      have hmax (t : K) (ht : 0≤(t:ℝ)) : actualCriterion R s n ω t≤actualCriterion R s n ω a := by
        have ht1 : (t:ℝ)≤1 := by
          have h := t.prop; rw [mem_closedBall,Real.dist_eq,sub_zero,abs_of_nonneg ht] at h; exact h
        let p := R*(t:ℝ)/(n:ℝ)
        have hp : p∈Ico (0:ℝ) 1 := ⟨div_nonneg (mul_nonneg hR.le ht) hn0.le,
          (div_lt_one hn0).mpr ((mul_le_of_le_one_right hR.le ht1).trans_lt hnR)⟩
        have h := hf'.2 (show p∈Icc 0 1 from ⟨hp.1,hp.2.le⟩)
        have hpos := Finset.prod_pos (s:=Finset.range n) (fun i _ ↦ ratio_pos hv hb (x:=s.obs i ω) hp)
        have hh := log_le_log hpos h
        rw [log_prod (fun i _ ↦ (ratio_pos hv hb (x:=s.obs i ω) hp).ne'),
          log_prod (fun i _ ↦ (ratio_pos hv hb (x:=s.obs i ω) hw0).ne')] at hh
        unfold actualCriterion
        rw [heq]
        exact hh
      have herror (t : K) (ht : 0≤(t:ℝ)) : |actualCriterion R s n ω t-f t|≤ε/2 := by
        by_contra! hh
        exact hA ⟨t,ht,hh⟩
      by_cases htt : 0≤(k:ℝ)
      · linarith [(abs_le.mp (herror a ha0)).1,(abs_le.mp (herror k htt)).2,
          (abs_le.mp (herror a ha0)).2,(abs_le.mp (herror k htt)).1,hmax k htt]
      · let t : K := ⟨0,by simp⟩
        have ht : 0≤(t:ℝ) := le_rfl
        have h0 : f t=0 := by
          unfold f approxCriterion
          change (jPrime v b*peak v b-1)*(R*0)-markPath s (mark hv hb (j_pos hv hb) R) n ω t=0
          unfold markPath
          rw [ContinuousMap.sum_apply,Finset.sum_eq_zero]
          · ring
          · intro i hi
            exact mark_nonpositive hv hb (j_pos hv hb) (mul_pos hn0 (hx i)) t (by change R*0≤0; ring_nf; exact le_rfl)
        have hneg : f k≤0 := by
          unfold f approxCriterion
          change drift v b*(R*(k:ℝ))-markPath s (mark hv hb (j_pos hv hb) R) n ω k≤0
          unfold markPath
          rw [ContinuousMap.sum_apply,Finset.sum_eq_zero]
          · linarith [mul_nonpos_of_nonneg_of_nonpos hc.le (mul_nonpos_of_nonneg_of_nonpos hR.le (not_le.mp htt).le)]
          · intro i hi
            exact mark_nonpositive hv hb (j_pos hv hb) (mul_pos hn0 (hx i)) k
              (mul_nonpos_of_nonneg_of_nonpos hR.le (not_le.mp htt).le)
        linarith [(abs_le.mp (herror a ha0)).1,(abs_le.mp (herror t ht)).2,
          (abs_le.mp (herror a ha0)).2,(abs_le.mp (herror t ht)).1,hmax t ht,h0,hneg]
    · have ha : a=selector f := by unfold a coord; rw [dif_neg hw]
      rw [ha] at hk
      have h := selector_max f (mem_univ k)
      change f k≤f (selector f) at h
      linarith
  calc
    _ ≤ P ((F∪A)∪E) := measure_mono hsub
    _ ≤ P F+P A+P E := (measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)
    _ = _ := by rw [show P E=0 from hE,add_zero]

noncomputable def windowValue {v b R : ℝ} (hv : 0<v) (hb : 0<b) (hR : 0<R)
    (s : IIDSample P (halfLaw v b)) (m : EstimatorSequence Ω ℝ) (n : ℕ) (ω : Ω) :=
  R*(coord hv hb hR s m n ω:ℝ)

noncomputable def limitValue (v b R : ℝ) (f : C(K,ℝ)) :=
  R*(selector (criterionMap v b R f):ℝ)

theorem window_limit {v b R : ℝ} (hv : 0<v) (hb : 0<b) (hc : 0<drift v b) (hR : GoodRadius hv hb R)
    (s : IIDSample P (halfLaw v b)) (m : EstimatorSequence Ω ℝ)
    (hf : Tendsto (fun n ↦ P {ω | ¬closedFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    let _ : IsProbabilityMeasure (markLaw hv hb R) := markLaw_probability hv hb hR.1
    TendstoInDistribution (windowValue hv hb hR.1 s m) atTop (limitValue v b R) (fun _ ↦ P) (markLaw hv hb R) := by
  let _ := markLaw_probability hv hb hR.1
  have hP : TendstoInDistribution (markPath s (mark hv hb (j_pos hv hb) R)) atTop id (fun _ ↦ P) (markLaw hv hb R) :=
    HalfHeldPositivePath.path_limit hv hb (j_pos hv hb) hR.1 s
  have hF := hP.continuous_comp (criterionMap_cont v b R)
  have hu : ∀ᵐ f ∂markLaw hv hb R,∀ k : K,IsMaxOn (criterionMap v b R f) univ k→k=selector (criterionMap v b R f) := by
    filter_upwards [criterion_unique hv hb hR] with f h k hk
    exact h _ _ hk (selector_max _)
  have h := RateupApproxArgmax.compact_approx_argmax_limit
    (approxCriterion (R:=R) hv hb s) (criterionMap v b R)
    (coord hv hb hR.1 s m) (fun f ↦ selector (criterionMap v b R f))
    (coord_measurable hv hb hR.1 s m)
    ((selector_measurable.comp (criterionMap_cont v b R).measurable).aemeasurable)
    hF (fun ε he ↦ approx_argmax hv hb hc hR.1 he s m hf) hu
  exact h.continuous_comp (g:=fun k : K ↦ R*(k:ℝ)) (continuous_subtype_val.const_mul R)

noncomputable def windowLaw {v b R : ℝ} (hv : 0<v) (hb : 0<b) (hR : GoodRadius hv hb R) : ProbabilityMeasure ℝ :=
  let _ := markLaw_probability hv hb hR.1
  ⟨(markLaw hv hb R).map (limitValue v b R),
    (Measure.isProbabilityMeasure_map_iff
      (((measurable_subtype_coe.comp (selector_measurable.comp (criterionMap_cont v b R).measurable)).const_mul R).aemeasurable)).mpr inferInstance⟩

/-- Actual globally held SGED likelihood maximizers at every positive
survivor-drift shape. All limiting window criteria have the real crossing
mark, including vanishing widths; no local model maximizer is assumed. -/
theorem positive_drift_mle_limit {v b : ℝ} (hv : 0<v) (hb : 0<b) (hc : 0<drift v b)
    (s : IIDSample P (halfLaw v b)) (m : EstimatorSequence Ω ℝ)
    (hf : Tendsto (fun n ↦ P {ω | ¬closedFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    ∃ L : ProbabilityMeasure ℝ,
      TendstoInDistribution (fun (n:ℕ) ω ↦ (n:ℝ)*m.estimate n ω) atTop id (fun _ ↦ P) (L : Measure ℝ) ∧
      Tendsto (fun A : ℝ ↦ windowLaw hv hb (goodRadius_spec hv hb hc A).2) atTop (𝓝 L) := by
  let X (n : ℕ) (ω : Ω) := (n:ℝ)*m.estimate n ω
  let Z (A : ℝ) := windowValue hv hb (goodRadius_spec hv hb hc A).2.1 s m
  let N (A : ℝ) := windowLaw hv hb (goodRadius_spec hv hb hc A).2
  have ht := fit_rate hv hb s m hf
  have hZ (A : ℝ) (_ : 0<A) : TendstoInDistribution (Z A) atTop id (fun _ ↦ P) (N A : Measure ℝ) := by
    let _ := markLaw_probability hv hb (goodRadius_spec hv hb hc A).2.1
    have h := window_limit hv hb hc (goodRadius_spec hv hb hc A).2 s m hf
    refine ⟨h.forall_aemeasurable,aemeasurable_id,?_⟩
    have he : (⟨(N A : Measure ℝ).map id,inferInstance⟩ : ProbabilityMeasure ℝ)=N A := Subtype.ext Measure.map_id
    rw [he]
    exact h.tendsto
  apply HalfWindowPayload.vector_limit_of_windows X (fun n ↦ (m.measurable_estimate n).aemeasurable.const_mul _) ht Z N hZ
  intro ε he
  obtain ⟨B,hB,hBt⟩ := ht (ENNReal.ofReal ε) (ENNReal.ofReal_pos.mpr he)
  filter_upwards [eventually_ge_atTop B] with A hA
  filter_upwards [hBt] with n hn
  apply (measure_mono (t:={ω | B<‖X n ω‖}) ?_).trans hn.le
  intro ω hω
  by_contra hbad
  have hmode : |(n:ℝ)*m.estimate n ω|≤goodRadius hv hb hc A :=
    (by rw [← Real.norm_eq_abs]; exact not_lt.mp hbad : |(n:ℝ)*m.estimate n ω|≤B).trans
      (hA.trans (goodRadius_spec hv hb hc A).1.le)
  apply hω
  change (n:ℝ)*m.estimate n ω=windowValue hv hb (goodRadius_spec hv hb hc A).2.1 s m n ω
  exact (coord_exact hv hb (goodRadius_spec hv hb hc A).2.1 s m n ω hmode).symm

end Sample
#print axioms positive_drift_mle_limit
end Asymptotics.HalfHeldPositiveMLE
end
