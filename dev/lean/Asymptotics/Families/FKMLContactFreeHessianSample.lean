module

public import Asymptotics.Families.FKMLContactFreeHessianLog
public import Asymptotics.Families.FKMLRegularTail
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniform sample Hessian near an FKML contact, issue #142

On a fixed core the trial Jacobian is uniformly close to its value
at truth. A common square logarithmic envelope controls the tails.
-/

public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {a b t p ε : ℝ}

theorem contact_inverse_cont (ht : 0 < t) (hp : p ∈ Ioo (0:ℝ) 1) :
    Tendsto (fun x : Pair × ℝ ↦ cdfGap x.1.1 x.1.2 x.2)
      (𝓝 (((1:ℝ),t),gap 1 t p)) (𝓝 p) := by
  let z := (((1:ℝ),t),gap 1 t p)
  have hh : ∀ᶠ x : Pair × ℝ in 𝓝 z, 0 < x.1.1 ∧ 0 < x.1.2 :=
    ((continuous_fst.fst.continuousAt (x:=z)).eventually (lt_mem_nhds one_pos)).and
      ((continuous_fst.snd.continuousAt (x:=z)).eventually (lt_mem_nhds ht))
  have hg (v : ℝ) (hv : v ∈ Ioo (0:ℝ) 1) :
      ContinuousAt (fun x : Pair × ℝ ↦ gap x.1.1 x.1.2 v) z := by
    have h : ContinuousAt (fun x : Pair × ℝ ↦ v^x.1.1 +
        x.1.1*((1-(1-v)^x.1.2)/x.1.2)) z := by
      have hv0 := hv.1
      have hv1 := sub_pos.mpr hv.2
      unfold z
      fun_prop (disch := simp only; positivity)
    refine h.congr ?_
    filter_upwards [hh] with x hx
    simp [gap,FKMLWindows.opposite,hx.2.ne']
  have hs : ContinuousAt Prod.snd z := continuousAt_snd
  rw [tendsto_order]
  constructor
  · intro u hu
    obtain ⟨v,hv,hv'⟩ := exists_between (max_lt hu hp.1)
    have hv1 : v ∈ Ioo (0:ℝ) 1 := ⟨(max_lt_iff.mp hv).2,hv'.trans hp.2⟩
    have h := gap_strictMonoOn one_pos t hv1 hp hv'
    filter_upwards [hh,(hg v hv1).eventually_lt hs h] with x hx hx'
    exact (max_lt_iff.mp hv).1.trans ((gap_lt_iff hx.1 x.1.2 hv1 _).mp hx')
  · intro u hu
    obtain ⟨v,hv,hv'⟩ := exists_between (lt_min hu hp.2)
    have hv1 : v ∈ Ioo (0:ℝ) 1 := ⟨hp.1.trans hv,(lt_min_iff.mp hv').2⟩
    have h := gap_strictMonoOn one_pos t hp hv1 hv
    filter_upwards [hh,hs.eventually_lt (hg v hv1) h] with x hx hx'
    exact (not_lt.mp (mt (gap_lt_iff hx.1 x.1.2 hv1 _).mpr hx'.not_gt)).trans_lt
      (lt_min_iff.mp hv').1

private abbrev Input := (Pair × Pair) × ℝ

private def fittedProb (t : ℝ) (z : Input) :=
  trialProb (1+(1+z.1.2.2)/t-z.1.2.1) (gap 1 t z.2-z.1.2.1) z.1.1.1 z.1.1.2

private def arg (t : ℝ) (z : Input) :=
  (1+z.1.1.1/z.1.1.2)*(gap 1 t z.2-z.1.2.1)/(1+(1+z.1.2.2)/t-z.1.2.1)

private theorem arg_cont (ht : 0 < t) (hp : p ∈ Ioo (0:ℝ) 1) :
    Tendsto (arg t) (𝓝 ((((1:ℝ),t),0),p)) (𝓝 (gap 1 t p)) := by
  let z : Input := (((1,t),0),p)
  have h : ContinuousAt (arg t) z := by
    have hg : ContinuousAt (fun x : Input ↦ gap 1 t x.2) z :=
      (gap_continuousAt 1 t hp).comp_of_eq (continuousAt_snd (p:=z)) rfl
    unfold arg
    apply ContinuousAt.div
    · apply ContinuousAt.mul _ (hg.sub continuous_fst.snd.fst.continuousAt)
      fun_prop (disch := simp [z,ht.ne'])
    · fun_prop
    · simp [z]; positivity
  have he : arg t z = gap 1 t p := by
    simp only [arg,z,Prod.fst_zero,Prod.snd_zero,sub_zero,add_zero]
    field_simp
  exact he ▸ (show Tendsto (arg t) (𝓝 z) (𝓝 (arg t z)) from h.tendsto)

private theorem fitted_cont (ht : 0 < t) (hp : p ∈ Ioo (0:ℝ) 1) :
    Tendsto (fittedProb t) (𝓝 ((((1:ℝ),t),0),p)) (𝓝 p) := by
  let z : Input := (((1,t),0),p)
  have ht' : Tendsto (fun x : Input ↦ x.1.1) (𝓝 z) (𝓝 (1,t)) :=
    (continuous_fst.fst.continuousAt (x:=z)).tendsto
  have hi := (contact_inverse_cont ht hp).comp (ht'.prodMk_nhds (arg_cont ht hp))
  exact hi

private theorem core_uniform (ht : 0 < t) {d : ℝ} (hd : 0 < d) (he : 0 < ε) (F : ℝ → ℝ → ℝ → Pair)
    (hcF : ∀ p ∈ Ioo (0:ℝ) 1,
      ContinuousAt (fun y : Pair × ℝ ↦ F y.1.1 y.1.2 y.2) ((1,t),p))
    (proj : Pair → ℝ) (hproj : Continuous proj) :
    ∃ δ > (0:ℝ), ∀ p ∈ FKMLRegular.core d, ∀ a b e h : ℝ, |a-1| ≤ δ → |b-t| ≤ δ →
      |e| ≤ δ → |h| ≤ δ →
      |proj (F a b (trialProb (1+(1+h)/t-e) (gap 1 t p-e) a b)) - proj (F 1 t p)| < ε := by
  let U := {z : Input | |proj (F z.1.1.1 z.1.1.2 (fittedProb t z)) - proj (F 1 t z.2)| < ε}
  have hsub : ({((1,t),0)} : Set (Pair × Pair)) ×ˢ FKMLRegular.core d ⊆ interior U := by
    rintro ⟨y,p⟩ ⟨hy,hp⟩
    change y = ((1,t),0) at hy
    subst y
    have hi : p ∈ Ioo (0:ℝ) 1 := ⟨hd.trans_le hp.1,hp.2.trans_lt (sub_lt_self _ hd)⟩
    let z : Input := (((1,t),0),p)
    have hc := (hcF p hi).tendsto
    have ha : Tendsto (fun x : Input ↦ x.1.1) (𝓝 z) (𝓝 (1,t)) :=
      (continuous_fst.fst.continuousAt (x:=z)).tendsto
    have hb : Tendsto (fun x : Input ↦ x.2) (𝓝 z) (𝓝 p) := continuousAt_snd.tendsto
    have hm := hproj.continuousAt.tendsto.comp (hc.comp (ha.prodMk_nhds (fitted_cont ht hi)))
    have hr := hproj.continuousAt.tendsto.comp (hc.comp (tendsto_const_nhds.prodMk_nhds hb))
    rw [mem_interior_iff_mem_nhds]
    exact (hm.sub hr).abs.eventually (gt_mem_nhds (by simpa using he))
  obtain ⟨u,w,hu,_,h0,hw,huw⟩ := generalized_tube_lemma isCompact_singleton isCompact_Icc
    isOpen_interior hsub
  obtain ⟨δ,hδ,hδ'⟩ := Metric.nhds_basis_closedBall.mem_iff.mp (hu.mem_nhds (h0 rfl))
  refine ⟨δ,hδ,?_⟩
  intro p hp a b e h ha hb he' hh
  have hm : (((a,b),(e,h)),p) ∈ u ×ˢ w := by
    refine ⟨hδ' ?_, hw hp⟩
    simpa [Metric.mem_closedBall,Prod.dist_eq,max_le_iff,Real.dist_eq] using
      And.intro (And.intro ha hb) (And.intro he' hh)
  exact interior_subset (huw hm)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw)

private theorem mean_bound {f : ℝ → ℝ} (hi : Integrable f unitLaw) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, |empiricalMean s f i.1 i.2 - ∫ p, f p ∂unitLaw| < ε := by
  let g := hi.aemeasurable.mk f
  have he : f =ᵐ[unitLaw] g := hi.aemeasurable.ae_eq_mk
  have ho : ∀ᶠ i in highProbability P, ∀ j, f (s.obs j i.2) = g (s.obs j i.2) := by
    apply highProbability_of_ae
    filter_upwards with n
    refine ae_all_iff.mpr fun j ↦ ae_of_ae_map (s.law j).aemeasurable
      (p:=fun u ↦ f u = g u) ?_
    rwa [(s.law j).map_eq]
  rw [integral_congr_ae he]
  filter_upwards [ho,s.empiricalMean_highProbability hi.aemeasurable.measurable_mk
    (hi.congr he) hε] with i hi' h
  simp only [empiricalMean,hi']
  exact h

omit [IsProbabilityMeasure P] in
private theorem sample_compare {n : ℕ} {w : Ω} {f B : ℝ → ℝ} {F : ℕ → ℝ}
    (hn : 0 < (n:ℝ)) (hB : empiricalMean s B n w < ε/2)
    (hf : |empiricalMean s f n w - ∫ p, f p ∂unitLaw| < ε/4)
    (hl : ∀ j < n, |F j - f (s.obs j w)| ≤ ε/4 + B (s.obs j w)) :
    |(n:ℝ)⁻¹ * (∑ j ∈ Finset.range n, F j) - ∫ p, f p ∂unitLaw| ≤ ε := by
  have hsum := (Finset.abs_sum_le_sum_abs _ (Finset.range n)).trans
    (Finset.sum_le_sum (fun i hi ↦ hl i (Finset.mem_range.mp hi)))
  rw [Finset.sum_sub_distrib,Finset.sum_add_distrib,Finset.sum_const,Finset.card_range,
    nsmul_eq_mul] at hsum
  have hs := mul_le_mul_of_nonneg_left hsum (inv_pos.mpr hn).le
  rw [← abs_of_pos (inv_pos.mpr hn),← abs_mul,abs_of_pos (inv_pos.mpr hn),
    mul_add,inv_mul_cancel_left₀ hn.ne',mul_sub] at hs
  rw [empiricalMean,smul_eq_mul] at hf hB
  rw [abs_le] at hs ⊢
  rw [abs_lt] at hf
  constructor <;> linarith

theorem uniform_trial_mean (ht : t ∈ Ico (1/2:ℝ) 1) (he : 0 < ε)
    (F : ℝ → ℝ → ℝ → Pair)
    (hcF : ∀ p ∈ Ioo (0:ℝ) 1,
      ContinuousAt (fun y : Pair × ℝ ↦ F y.1.1 y.1.2 y.2) ((1,t),p))
    (hF : ∀ {a b p}, a ∈ Ioc (1/3:ℝ) 1 → b ∈ ShapeRange → p ∈ Ioo (0:ℝ) 1 →
      ‖F a b p‖ ≤ 50000 * L p ^ 2)
    (hiF : Integrable (F 1 t) unitLaw)
    (proj : Pair → ℝ) (hproj : Continuous proj)
    (hprojle : ∀ y, ‖proj y‖ ≤ ‖y‖) :
    ∃ δ > (0:ℝ), ∀ᶠ i in highProbability P, ∀ a b e h : ℝ, |a-1| ≤ δ → |b-t| ≤ δ →
      |e| ≤ δ → |h| ≤ δ → a ≤ 1 → |e| ≤ (i.1:ℝ)^(-(1:ℝ)/3) → |h| ≤ (i.1:ℝ)^(-(1:ℝ)/3) →
      let l := 1+(1+h)/t-e
      let d := fun j ↦ gap 1 t (s.obs j i.2)-e
      let u := fun j ↦ trialProb l (d j) a b
      (∀ j < i.1, (i.1:ℝ)^(-2:ℝ) ≤ d j ∧ (i.1:ℝ)^(-2:ℝ) ≤ l-d j) →
      |(i.1:ℝ)⁻¹ * (∑ j ∈ Finset.range i.1, proj (F a b (u j))) -
        ∫ p, proj (F 1 t p) ∂unitLaw| ≤ ε := by
  have ht0 : 0 < t := by linarith [ht.1]
  have he' : 0 < ε/4 := by positivity
  let B := fun p ↦ 1500000000 * L p ^ 2
  have hi : Integrable B unitLaw := L_integrable.const_mul _
  obtain ⟨r,hr,_,htail⟩ := FKMLRegular.outside_small hi he'
  obtain ⟨δ,hδ,hcore⟩ := core_uniform ht0 hr he' F hcF proj hproj
  have hf : Integrable (fun p ↦ proj (F 1 t p)) unitLaw := by
    have h := hiF
    exact h.mono (hproj.comp_aestronglyMeasurable h.aestronglyMeasurable)
      (ae_of_all _ fun _ ↦ hprojle _)
  have hb : Integrable (FKMLRegular.outside r B) unitLaw := hi.indicator measurableSet_Icc.compl
  have hp : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (.of_forall fun _ ↦ FKMLRegular.sample_interior s)
  have h₀ := sub_pos.mpr ht.2
  refine ⟨min δ (min (1/12) ((1-t)/2)),by positivity,?_⟩
  filter_upwards [hp,mean_bound s hf he',mean_bound s hb he',highProbability_atTop P
    (eventually_gt_atTop 0)] with i hp' hf' hb' hn a b e h ha hb he₀ hh ha' he' hh' l d u hgap
  have hn' : 0 < (i.1:ℝ) := by positivity
  have hd (x : ℝ) (hx : |x| ≤ min δ (min (1/12) ((1-t)/2))) :
      |x| ≤ δ ∧ |x| ≤ 1/12 ∧ |x| ≤ (1-t)/2 := by simpa [le_min_iff] using hx
  have ha₁ : a ∈ Ioc (1/3:ℝ) 1 := ⟨by linarith [(abs_le.mp (hd _ ha).2.1).1],ha'⟩
  have hb₁ : b ∈ ShapeRange := ⟨by linarith [ht.1,(abs_le.mp (hd _ hb).2.1).1],
    by linarith [(abs_le.mp (hd _ hb).2.2).2]⟩
  have hl : 1+(1+h)/t-e ≤ 6 := by
    have hd' : (1+h)/t ≤ 4 := (div_le_iff₀ ht0).mpr
      (by linarith [(abs_le.mp (hd _ hh).2.1).2,ht.1])
    linarith [(abs_le.mp (hd _ he₀).2.1).1]
  refine sample_compare s (F:=fun j ↦ proj (F a b (u j))) hn' (by linarith [(abs_lt.mp hb').2] :
    empiricalMean s (FKMLRegular.outside r B) i.1 i.2 < ε/2) hf' ?_
  intro j hj
  by_cases hmem : s.obs j i.2 ∈ FKMLRegular.core r
  · rw [FKMLRegular.outside,indicator_of_notMem (notMem_compl_iff.mpr hmem),add_zero]
    exact (hcore _ hmem a b e h (hd _ ha).1 (hd _ hb).1 (hd _ he₀).1 (hd _ hh).1).le
  rw [FKMLRegular.outside,indicator_of_mem (mem_compl hmem)]
  obtain ⟨hu,hL⟩ := trial_L_bound ht ha₁ hb₁ (hp' j) hn' he' hh' rfl hl
    (hgap j hj).1 (hgap j hj).2
  have hA := (hprojle _).trans (hF ha₁ hb₁ hu)
  have hB := (hprojle _).trans (hF ⟨by norm_num,le_rfl⟩
    (show t ∈ ShapeRange from ⟨by linarith [ht.1],ht.2⟩) (hp' j))
  rw [norm_eq_abs] at hA hB
  apply (abs_sub _ _).trans
  apply (add_le_add hA hB).trans
  unfold B
  have hs := pow_le_pow_left₀ (L_pos _).le hL 2
  linarith [sq_nonneg (L (s.obs j i.2))]

private theorem hessian_project (ht : t ∈ Ico (1/2:ℝ) 1) (he : 0 < ε)
    {v : Pair} (hv : ‖v‖ ≤ 1) (proj : Pair → ℝ) (hproj : Continuous proj)
    (hprojle : ∀ y, ‖proj y‖ ≤ ‖y‖) :
    ∃ δ > (0:ℝ), ∀ᶠ i in highProbability P, ∀ a b e h : ℝ, |a-1| ≤ δ → |b-t| ≤ δ →
      |e| ≤ δ → |h| ≤ δ → a ≤ 1 → |e| ≤ (i.1:ℝ)^(-(1:ℝ)/3) → |h| ≤ (i.1:ℝ)^(-(1:ℝ)/3) →
      let l := 1+(1+h)/t-e
      let d := fun j ↦ gap 1 t (s.obs j i.2)-e
      let u := fun j ↦ trialProb l (d j) a b
      (∀ j < i.1, (i.1:ℝ)^(-2:ℝ) ≤ d j ∧ (i.1:ℝ)^(-2:ℝ) ≤ l-d j) →
      |(i.1:ℝ)⁻¹ * (∑ j ∈ Finset.range i.1, proj (H a b (u j) v)) -
        ∫ p, proj (H 1 t p v) ∂unitLaw| ≤ ε :=
  uniform_trial_mean s ht he (fun a b p ↦ H a b p v)
    (fun _ hp ↦ cont_H one_pos (by linarith [ht.1]) hp v)
    (fun ha hb hp ↦ H_le ha hb hp hv) (integrable_H ht hv) proj hproj hprojle

theorem hessian_sample_fst (ht : t ∈ Ico (1/2:ℝ) 1) (he : 0 < ε)
    {v : Pair} (hv : ‖v‖ ≤ 1) :
    ∃ δ > (0:ℝ), ∀ᶠ i in highProbability P, ∀ a b e h : ℝ, |a-1| ≤ δ → |b-t| ≤ δ →
      |e| ≤ δ → |h| ≤ δ → a ≤ 1 → |e| ≤ (i.1:ℝ)^(-(1:ℝ)/3) → |h| ≤ (i.1:ℝ)^(-(1:ℝ)/3) →
      let l := 1+(1+h)/t-e
      let d := fun j ↦ gap 1 t (s.obs j i.2)-e
      let u := fun j ↦ trialProb l (d j) a b
      (∀ j < i.1, (i.1:ℝ)^(-2:ℝ) ≤ d j ∧ (i.1:ℝ)^(-2:ℝ) ≤ l-d j) →
      |(i.1:ℝ)⁻¹ * (∑ j ∈ Finset.range i.1, (H a b (u j) v).1) -
        ∫ p, (H 1 t p v).1 ∂unitLaw| ≤ ε :=
  hessian_project s ht he hv Prod.fst continuous_fst norm_fst_le

theorem hessian_sample_snd (ht : t ∈ Ico (1/2:ℝ) 1) (he : 0 < ε)
    {v : Pair} (hv : ‖v‖ ≤ 1) :
    ∃ δ > (0:ℝ), ∀ᶠ i in highProbability P, ∀ a b e h : ℝ, |a-1| ≤ δ → |b-t| ≤ δ →
      |e| ≤ δ → |h| ≤ δ → a ≤ 1 → |e| ≤ (i.1:ℝ)^(-(1:ℝ)/3) → |h| ≤ (i.1:ℝ)^(-(1:ℝ)/3) →
      let l := 1+(1+h)/t-e
      let d := fun j ↦ gap 1 t (s.obs j i.2)-e
      let u := fun j ↦ trialProb l (d j) a b
      (∀ j < i.1, (i.1:ℝ)^(-2:ℝ) ≤ d j ∧ (i.1:ℝ)^(-2:ℝ) ≤ l-d j) →
      |(i.1:ℝ)⁻¹ * (∑ j ∈ Finset.range i.1, (H a b (u j) v).2) -
        ∫ p, (H 1 t p v).2 ∂unitLaw| ≤ ε :=
  hessian_project s ht he hv Prod.snd continuous_snd norm_snd_le

theorem hessian_sample_snd_any (ht : t ∈ Ico (1/2:ℝ) 1) (he : 0 < ε)
    (v : Pair) :
    ∃ δ > (0:ℝ), ∀ᶠ i in highProbability P, ∀ a b e h : ℝ, |a-1| ≤ δ → |b-t| ≤ δ →
      |e| ≤ δ → |h| ≤ δ → a ≤ 1 → |e| ≤ (i.1:ℝ)^(-(1:ℝ)/3) → |h| ≤ (i.1:ℝ)^(-(1:ℝ)/3) →
      let l := 1+(1+h)/t-e
      let d := fun j ↦ gap 1 t (s.obs j i.2)-e
      let u := fun j ↦ trialProb l (d j) a b
      (∀ j < i.1, (i.1:ℝ)^(-2:ℝ) ≤ d j ∧ (i.1:ℝ)^(-2:ℝ) ≤ l-d j) →
      |(i.1:ℝ)⁻¹ * (∑ j ∈ Finset.range i.1, (H a b (u j) v).2) -
        ∫ p, (H 1 t p v).2 ∂unitLaw| ≤ ε := by
  let c := 1+‖v‖
  have hc : 0 < c := by unfold c; positivity
  have hv : ‖c⁻¹ • v‖ ≤ 1 := by
    rw [norm_smul,norm_eq_abs,abs_of_pos (inv_pos.mpr hc),inv_mul_le_iff₀ hc]
    unfold c
    linarith
  obtain ⟨δ,hδ,hδ'⟩ := hessian_sample_snd s ht (div_pos he hc) hv
  refine ⟨δ,hδ,?_⟩
  filter_upwards [hδ'] with i hi a b e h ha hb he' hh ha' he₀ hh₀ l d u hg
  have hbound := hi a b e h ha hb he' hh ha' he₀ hh₀ hg
  simp only [H_smul,Prod.smul_snd,smul_eq_mul,← Finset.mul_sum,integral_const_mul] at hbound
  rw [mul_left_comm,← mul_sub,abs_mul,abs_of_pos (inv_pos.mpr hc),inv_mul_le_iff₀ hc,
    mul_div_cancel₀ _ hc.ne'] at hbound
  exact hbound

theorem hessian_sample (ht : t ∈ Ico (1/2:ℝ) 1) (he : 0 < ε) :
    ∃ δ > (0:ℝ), ∀ᶠ i in highProbability P, ∀ a b e h : ℝ, |a-1| ≤ δ → |b-t| ≤ δ →
      |e| ≤ δ → |h| ≤ δ → a ≤ 1 → |e| ≤ (i.1:ℝ)^(-(1:ℝ)/3) → |h| ≤ (i.1:ℝ)^(-(1:ℝ)/3) →
      let l := 1+(1+h)/t-e
      let d := fun j ↦ gap 1 t (s.obs j i.2)-e
      let v := fun j ↦ trialProb l (d j) a b
      (∀ j < i.1, (i.1:ℝ)^(-2:ℝ) ≤ d j ∧ (i.1:ℝ)^(-2:ℝ) ≤ l-d j) →
      |(i.1:ℝ)⁻¹ * (∑ j ∈ Finset.range i.1, (H a b (v j) (1,0)).1) +
        ∫ p, J t p ^ 2 ∂unitLaw| ≤ ε := by
  simpa only [contact_H_fst ht,sub_neg_eq_add] using
    hessian_sample_fst s ht he (v:=(1,0)) (by simp [Prod.norm_def])

end Asymptotics.FKMLContact
