module

public import Asymptotics.Families.Disc2BurrFitLimit
import Mathlib.Tactic

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Disc2BurrGlobalLimit
open Disc2BurrGlobalRate Disc2BurrBulk Disc2BurrWindowFit Disc2BurrWindowLimit
open Disc2BurrArgmaxUnique Disc2BurrUnique Disc2BurrCompact Disc2BurrMarkedFit Disc2BurrFitLimit
open Disc2BurrCompactJoint (jointLaw)
open Disc2BurrPoissonPath (good good_ae good_measurable)
open Twopiece4GedPathLaw (headTail)
open Twopiece4UniformSoftmin (offset)
open LeftGammaJointRace (unitBulk unitBulk_eq)

noncomputable def radius (k : ℕ) : ℝ := k+1

theorem radius_pos (k : ℕ) : 0<radius k := by unfold radius; positivity

noncomputable def rel (k : ℕ) (x : ℕ→ℝ) : ℝ×ℝ :=
  unchart (selector (radius k) (Disc2BurrCriterion.poissonPath (radius k) (radius_pos k) x)).val

theorem rel_meas (k : ℕ) : Measurable (rel k) := by
  have h : Measurable unchart := by unfold unchart Disc2BurrCompact.decode; fun_prop
  exact h.comp (measurable_subtype_coe.comp ((selector_meas (radius k)).comp
    (Disc2BurrCriterion.poissonPath_meas (radius k) (radius_pos k))))

theorem rel_mem (k : ℕ) (x : ℕ→ℝ) : rel k x∈Disc2BurrUnique.domain (radius k) :=
  unchart_mem (selector _ _).property

theorem rel_max (k : ℕ) {x : ℕ→ℝ} (hx : x∈good) :
    IsMaxOn (criterion (offset (headTail x).1) (x 1)) (Disc2BurrUnique.domain (radius k)) (rel k x) :=
  max_unchart (radius_pos k) hx (selector_max _ _)

theorem domain_mono {R S : ℝ} (h : R≤S) :
    Disc2BurrUnique.domain R⊆Disc2BurrUnique.domain S := by
  intro p hp
  rcases hp with hp|hp
  · exact Or.inl hp
  · exact Or.inr ⟨hp.1,hp.2.1,hp.2.2.trans h⟩

def goodWindows : Set (ℕ→ℝ) :=
  good ∩ ⋂ k : ℕ,{x | ∀ p q : K (radius k),
    IsMaxOn (Disc2BurrCriterion.poissonPath (radius k) (radius_pos k) x) univ p →
    IsMaxOn (Disc2BurrCriterion.poissonPath (radius k) (radius_pos k) x) univ q → p=q}

theorem goodWindows_meas : MeasurableSet goodWindows := by
  unfold goodWindows
  apply good_measurable.inter
  apply MeasurableSet.iInter
  intro k
  have he : {x | ∀ p q : K (radius k),
    IsMaxOn (Disc2BurrCriterion.poissonPath (radius k) (radius_pos k) x) univ p →
    IsMaxOn (Disc2BurrCriterion.poissonPath (radius k) (radius_pos k) x) univ q → p=q} =
    (Disc2BurrCriterion.poissonPath (radius k) (radius_pos k)) ⁻¹'
      {f : C(K (radius k),ℝ) | ∃ p q : K (radius k),p≠q ∧ IsMaxOn f univ p ∧ IsMaxOn f univ q}ᶜ := by
    ext x
    simp only [mem_setOf_eq,mem_preimage,mem_compl_iff]
    push_neg
    constructor
    · intro H p q hn hp hq; exact hn (H p q hp hq)
    · intro H p q hp hq; by_contra hn; exact H p q hn hp hq
  rw [he]
  exact RateupArgmaxUnique.measurable_nonunique_max.compl.preimage
    (Disc2BurrCriterion.poissonPath_meas (radius k) (radius_pos k))

theorem goodWindows_ae : ∀ᵐ x ∂stdExpSpace,x∈goodWindows := by
  have h : ∀ᵐ x ∂stdExpSpace,∀ k : ℕ,∀ p q : K (radius k),
    IsMaxOn (Disc2BurrCriterion.poissonPath (radius k) (radius_pos k) x) univ p →
    IsMaxOn (Disc2BurrCriterion.poissonPath (radius k) (radius_pos k) x) univ q → p=q :=
    ae_all_iff.mpr fun k ↦ poisson_unique _ (radius_pos k)
  filter_upwards [good_ae,h] with x hx h
  exact ⟨hx,mem_iInter.mpr h⟩

theorem rel_unique {k : ℕ} {x : ℕ→ℝ} (hx : x∈goodWindows)
    {p : ℝ×ℝ} (hp : p∈Disc2BurrUnique.domain (radius k))
    (hm : IsMaxOn (criterion (offset (headTail x).1) (x 1)) (Disc2BurrUnique.domain (radius k)) p) :
    p=rel k x := by
  let q : K (radius k) := ⟨rechart p,rechart_mem hp⟩
  let q₀ := selector (radius k) (Disc2BurrCriterion.poissonPath (radius k) (radius_pos k) x)
  have hq : IsMaxOn (Disc2BurrCriterion.poissonPath (radius k) (radius_pos k) x) univ q := by
    have h := hm (rel_mem k x)
    change criterion _ _ (rel k x)≤criterion _ _ p at h
    have he := (rechart_eval (radius_pos k) hx.1 (rel_mem k x))
    have he' : (⟨rechart (rel k x),rechart_mem (rel_mem k x)⟩:K (radius k))=q₀ :=
      Subtype.ext (rechart_unchart q₀.property (max_not_infty (radius_pos k) hx.1 (selector_max _ _)))
    rw [he'] at he
    have HH : Disc2BurrCriterion.poissonPath (radius k) (radius_pos k) x q₀≤
        Disc2BurrCriterion.poissonPath (radius k) (radius_pos k) x q := by
      rw [he,rechart_eval (radius_pos k) hx.1 hp]
      exact exp_le_exp.mpr h
    intro u _
    exact (selector_max _ _ (mem_univ u)).trans HH
  have heq := (mem_iInter.mp hx.2 k) q q₀ hq (selector_max _ _)
  have H := congrArg (fun v : K (radius k) ↦ unchart v.val) heq
  change unchart (rechart p)=rel k x at H
  rwa [unchart_rechart hp] at H

theorem compatible {k l : ℕ} (hkl : k≤l) {x : ℕ→ℝ} (hx : x∈goodWindows)
    (hw : (rel l x).2≤radius k) : rel l x=rel k x := by
  have hm : rel l x∈Disc2BurrUnique.domain (radius k) := by
    rcases rel_mem l x with h|h
    · exact Or.inl h
    · exact Or.inr ⟨h.1,h.2.1,hw⟩
  have hd : Disc2BurrUnique.domain (radius k)⊆Disc2BurrUnique.domain (radius l) :=
    domain_mono (by unfold radius; exact_mod_cast Nat.add_le_add_right hkl 1)
  exact rel_unique hx hm (fun p hp ↦ rel_max l hx.1 (hd hp))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}

/-- Tightness of the observable finite optimizer forces a.s. stabilization
of the compatible Poisson windows. Thus no separate assumed global
PPP maximizer or width localization enters the argument. -/
theorem stabilize_ae (ha : 0<a) (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Burr.Chart)
    (hf : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    ∀ᵐ x ∂stdExpSpace,∃ k : ℕ,∀ j≥k,rel j x=rel k x := by
  let E : Set (ℕ→ℝ) := {x | ∃ k : ℕ,∀ j≥k,rel j x=rel k x}
  change E∈ae stdExpSpace
  rw [mem_ae_iff]
  apply le_antisymm _ bot_le
  apply le_of_forall_gt
  intro η hη
  obtain ⟨ξ,hξ,hξη⟩ := exists_between hη
  obtain ⟨r,hr,hbound⟩ := limit_windows_tight ha s m hf ξ hξ
  obtain ⟨k,hk⟩ := exists_nat_gt r
  have hkr : r≤radius k := by unfold radius; linarith
  let B (j : ℕ) := goodWindows∩{x | r<(rel (k+j) x).2}
  have hB (j : ℕ) : MeasurableSet (B j) :=
    goodWindows_meas.inter (measurableSet_lt measurable_const ((rel_meas (k+j)).snd))
  have hmono : Monotone B := by
    intro i j hij x hx
    refine ⟨hx.1,?_⟩
    by_contra H
    change ¬r<(rel (k+j) x).2 at H
    push_neg at H
    have hrad : r≤radius (k+i) := hkr.trans (by unfold radius; exact_mod_cast Nat.add_le_add_right (Nat.le_add_right k i) 1)
    have he := compatible (Nat.add_le_add_left hij k) hx.1 (H.trans hrad)
    have hxi : r<(rel (k+i) x).2 := hx.2
    rw [he] at H
    exact not_lt_of_ge H hxi
  have hBbound (j : ℕ) : stdExpSpace (B j)≤ξ := by
    have hrad : r≤radius (k+j) := hkr.trans (by unfold radius; exact_mod_cast Nat.add_le_add_right (Nat.le_add_right k j) 1)
    exact (measure_mono inter_subset_right).trans (hbound _ hrad (radius_pos (k+j)))
  have hcover : Eᶜ⊆goodWindowsᶜ∪⋃ j,B j := by
    intro x hx
    by_contra H
    simp only [mem_union,mem_compl_iff,mem_iUnion,not_or,not_not,not_exists] at H
    apply hx
    refine ⟨k,fun l hl ↦ ?_⟩
    have h := H.2 (l-k)
    have he : k+(l-k)=l := Nat.add_sub_of_le hl
    have hh : (rel l x).2≤r := by
      by_contra! H'
      apply h
      exact ⟨H.1,by rw [he]; exact H'⟩
    exact compatible hl H.1 (hh.trans hkr)
  calc
    _≤stdExpSpace (goodWindowsᶜ∪⋃ j,B j) := measure_mono hcover
    _≤stdExpSpace goodWindowsᶜ+stdExpSpace (⋃ j,B j) := measure_union_le _ _
    _≤ξ := by
      have hz : goodWindows∈ae stdExpSpace := goodWindows_ae
      rw [mem_ae_iff] at hz
      rw [hz,zero_add,hmono.directed_le.measure_iUnion]
      exact iSup_le hBbound
    _<η := hξη

noncomputable def fullDomain : Set (ℝ×ℝ) := {(0,0)}∪(Ici 0×ˢ Ici (1/2))

noncomputable def globalRel (x : ℕ→ℝ) : ℝ×ℝ := by
  classical
  exact if h : ∃ p∈fullDomain,IsMaxOn (criterion (offset (headTail x).1) (x 1)) fullDomain p then h.choose
    else (0,0)

/-- Existence, uniqueness and eventual attainment of the actual
infinite-window PPP criterion. -/
theorem global_unique_ae (ha : 0<a) (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Burr.Chart)
    (hf : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    ∀ᵐ x ∂stdExpSpace,globalRel x∈fullDomain ∧
      IsMaxOn (criterion (offset (headTail x).1) (x 1)) fullDomain (globalRel x) ∧
      (∀ p∈fullDomain,IsMaxOn (criterion (offset (headTail x).1) (x 1)) fullDomain p→p=globalRel x) ∧
      ∀ᶠ k : ℕ in atTop,rel k x=globalRel x := by
  filter_upwards [goodWindows_ae,stabilize_ae ha s m hf] with x hx hs
  obtain ⟨k,hk⟩ := hs
  have hd (l : ℕ) : Disc2BurrUnique.domain (radius l)⊆fullDomain := by
    intro p hp
    rcases hp with hp|hp
    · exact Or.inl hp
    · exact Or.inr ⟨hp.1,hp.2.1⟩
  have hmem := hd k (rel_mem k x)
  have hcover (p : ℝ×ℝ) (hp : p∈fullDomain) : ∃ l≥k,p∈Disc2BurrUnique.domain (radius l) := by
    obtain ⟨l,hl⟩ := exists_nat_gt p.2
    refine ⟨max k l,le_max_left _ _,?_⟩
    rcases hp with hp|hp
    · exact Or.inl hp
    · right
      refine ⟨hp.1,hp.2,?_⟩
      unfold radius
      have H : (l:ℝ)≤(max k l:ℕ) := by exact_mod_cast le_max_right k l
      linarith
  have hm : IsMaxOn (criterion (offset (headTail x).1) (x 1)) fullDomain (rel k x) := by
    intro p hp
    obtain ⟨l,hl,hlp⟩ := hcover p hp
    have H := rel_max l hx.1 hlp
    rw [hk l hl] at H
    exact H
  have hu (p : ℝ×ℝ) (hp : p∈fullDomain)
      (hpm : IsMaxOn (criterion (offset (headTail x).1) (x 1)) fullDomain p) : p=rel k x := by
    obtain ⟨l,hl,hlp⟩ := hcover p hp
    rw [← hk l hl]
    exact rel_unique hx hlp (fun u hu ↦ hpm (hd l hu))
  have h : ∃ p∈fullDomain,IsMaxOn (criterion (offset (headTail x).1) (x 1)) fullDomain p :=
    ⟨rel k x,hmem,hm⟩
  have he : globalRel x=rel k x := by
    unfold globalRel
    rw [dif_pos h]
    exact hu _ h.choose_spec.1 h.choose_spec.2
  rw [he]
  exact ⟨hmem,hm,hu,eventually_atTop.mpr ⟨k,hk⟩⟩

noncomputable def globalStat (z : (ℕ→ℝ)×ℝ) : (ℝ×ℝ)×ℝ :=
  (((globalRel z.1).2,(globalRel z.1).1+z.1 0),z.2)

theorem globalRel_meas (ha : 0<a) (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Burr.Chart)
    (hf : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    AEMeasurable globalRel stdExpSpace := by
  apply aemeasurable_of_tendsto_metrizable_ae atTop (fun k ↦ (rel_meas k).aemeasurable)
  filter_upwards [global_unique_ae ha s m hf] with x hx
  exact tendsto_const_nhds.congr' (hx.2.2.2.mono fun _ h ↦ h.symm)

theorem globalStat_meas (ha : 0<a) (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Burr.Chart)
    (hf : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    AEMeasurable globalStat jointLaw := by
  have h : AEMeasurable (fun z : (ℕ→ℝ)×ℝ ↦ globalRel z.1) jointLaw := by
    apply (globalRel_meas ha s m hf).comp_quasiMeasurePreserving
    exact MeasureTheory.Measure.quasiMeasurePreserving_fst
  exact (h.snd.prodMk (h.fst.add (((measurable_pi_apply 0).comp measurable_fst).aemeasurable))).prodMk measurable_snd.aemeasurable

noncomputable def targetK (k : ℕ) (z : (ℕ→ℝ)×ℝ) : (ℝ×ℝ)×ℝ :=
  report (radius k) (targetRaw (radius k) (radius_pos k) z)

theorem targetK_meas (k : ℕ) : Measurable (targetK k) := by
  have H : targetK k=fun z ↦ (((rel k z.1).2,(rel k z.1).1+z.1 0),z.2) := rfl
  rw [H]
  exact (((rel_meas k).comp measurable_fst).snd.prodMk
    (((rel_meas k).comp measurable_fst).fst.add ((measurable_pi_apply 0).comp measurable_fst))).prodMk measurable_snd

theorem window_target_limit (ha : 0<a) (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Burr.Chart)
    (hf : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInDistribution targetK atTop globalStat (fun _ ↦ jointLaw) jointLaw := by
  apply tendstoInDistribution_of_ae_tendsto (fun k ↦ (targetK_meas k).aemeasurable) (globalStat_meas ha s m hf)
  have H : ∀ᵐ z ∂jointLaw,∀ᶠ k in atTop,rel k z.1=globalRel z.1 := by
    apply ae_of_ae_map (f:=Prod.fst) (μ:=jointLaw) (p:=fun x ↦ ∀ᶠ k in atTop,rel k x=globalRel x) measurable_fst.aemeasurable
    simpa [Disc2BurrCompactJoint.jointLaw] using (global_unique_ae ha s m hf).mono fun _ hx ↦ hx.2.2.2
  filter_upwards [H] with z hz
  apply tendsto_const_nhds.congr'
  filter_upwards [hz] with k hk
  change (((globalRel z.1).2,(globalRel z.1).1+z.1 0),z.2)=(((rel k z.1).2,(rel k z.1).1+z.1 0),z.2)
  rw [hk]

/-- Full closed Burr optimizer limit in unit-intensity edge coordinates
and the centered exponential mean score. The target is the unique
actual global Poisson optimizer, not a family of isolated window laws. -/
theorem fit_stat_limit (ha : 0<a) (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Burr.Chart)
    (hf : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInDistribution (fitStat s m) atTop globalStat (fun _ ↦ P) jointLaw := by
  let E := (ℝ×ℝ)×ℝ
  let Y (R : ℝ) (n : ℕ) (w : Ω) := report (radius ⌈R⌉₊) (windowRaw (radius ⌈R⌉₊) s m n w)
  let Q (R : ℝ) : ProbabilityMeasure E := ⟨jointLaw.map (targetK ⌈R⌉₊),inferInstance⟩
  let L : ProbabilityMeasure E := ⟨jointLaw.map globalStat,
    (Measure.isProbabilityMeasure_map_iff (globalStat_meas ha s m hf)).mpr inferInstance⟩
  have hY (R : ℝ) (_hR : 0<R) : TendstoInDistribution (Y R) atTop id (fun _ ↦ P) (Q R : Measure E) := by
    have H := window_joint ha s m hf (radius_pos ⌈R⌉₊)
    refine ⟨H.forall_aemeasurable,aemeasurable_id,?_⟩
    have he : (⟨(Q R:Measure E).map id,inferInstance⟩:ProbabilityMeasure E)=Q R := by apply Subtype.ext; simp
    rw [he]
    exact H.tendsto
  have hQL : Tendsto Q atTop (𝓝 L) := (window_target_limit ha s m hf).tendsto.comp tendsto_nat_ceil_atTop
  have happ (ε : ℝ) (hε : 0<ε) : ∀ᶠ R : ℝ in atTop,∀ᶠ n : ℕ in atTop,
      P {w | fitStat s m n w≠Y R n w}≤ENNReal.ofReal ε := by
    obtain ⟨r,hr,hb⟩ := window_membership ha s m hf (ENNReal.ofReal ε) (by positivity)
    filter_upwards [eventually_ge_atTop r] with R hR
    have hrad : r≤radius ⌈R⌉₊ := by
      unfold radius
      linarith [Nat.le_ceil R]
    filter_upwards [hb _ hrad] with n hn
    refine (measure_mono (t:={w | candidate s m n w∉Disc2BurrUnique.domain (radius ⌈R⌉₊) ∨
      radius ⌈R⌉₊<‖(n:ℝ)*a*(m.estimate n w).2.2‖}) ?_).trans hn.le
    intro w hw
    left
    intro h
    exact hw (window_eq s m n w h).symm
  have H := RateupMarkedArgmax.window_transfer (fitStat s m) (fitStat_meas s m) Y Q L hY hQL happ
  refine ⟨H.forall_aemeasurable,globalStat_meas ha s m hf,?_⟩
  have he : (⟨(L:Measure E).map id,inferInstance⟩:ProbabilityMeasure E)=L := by apply Subtype.ext; simp
  have HT := H.tendsto
  rw [he] at HT
  exact HT

/-- Final joint MLE law: physical width and endpoint at rate n*a, and
tail shape at rate sqrt n. The standard normal mark is independent
of the entire unit-intensity Poisson race. -/
theorem mle_limit (ha : 0<a) (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Burr.Chart)
    (hf : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInDistribution (fun (n : ℕ) w ↦
      (((n:ℝ)*a*(m.estimate n w).2.2,(n:ℝ)*a*(m.estimate n w).2.1),
       rootNError (fun n w ↦ (m.estimate n w).1) a n w))
      atTop (fun z : (ℕ→ℝ)×ℝ ↦ (((globalRel z.1).2,(globalRel z.1).1+z.1 0),-a*z.2))
      (fun _ ↦ P) jointLaw := by
  let S := fitStat s m
  let V (n : ℕ) (w : Ω) := ((S n w).1,a*rootNError (fun n w ↦ (m.estimate n w).1⁻¹) a⁻¹ n w)
  have hS := fit_stat_limit ha s m hf
  have hV (n : ℕ) : AEMeasurable (V n) P :=
    (hS.forall_aemeasurable n).fst.prodMk
      ((((m.measurable_estimate n).fst.inv.sub_const (a⁻¹)).const_mul (sqrt (n:ℝ))).const_mul a).aemeasurable
  have hdiff : TendstoInMeasure P (fun n w ↦ V n w-S n w) atTop (fun _ ↦ 0) := by
    have H := bulk_inverse_negligible ha s m hf
    rw [tendstoInMeasure_iff_norm] at H ⊢
    intro ε hε
    have h := H (ε/a) (by positivity)
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw
    have he : (V n w-S n w)=(0,a*(sqrt (n:ℝ)*((m.estimate n w).1⁻¹-empiricalMean s id n w))) := by
      unfold V S fitStat
      rw [unitBulk_eq ha]
      simp [rootNError,smul_eq_mul]
      ring
    change ε≤‖V n w-S n w-0‖ at hw
    rw [sub_zero,he,Prod.norm_def,norm_zero,max_eq_right (norm_nonneg _),Real.norm_eq_abs,
      abs_mul,abs_of_pos ha] at hw
    change ε/a≤‖sqrt (n:ℝ)*((m.estimate n w).1⁻¹-empiricalMean s id n w)-0‖
    rw [sub_zero,Real.norm_eq_abs,div_le_iff₀ ha]
    linarith
  have hv := limit_of_sub_tendstoInMeasure hS hV hdiff
  let F (q : ((ℝ×ℝ)×ℝ)×ℝ) := (q.1.1,-q.2*q.1.2)
  have hFc : Continuous F := by unfold F; fun_prop
  have hA := rate_consistent ha s m hf
  have hJ := hv.continuous_comp_prodMk_of_tendstoInMeasure_const hFc hA
    (fun n ↦ (m.measurable_estimate n).fst.aemeasurable)
  let W (n : ℕ) (w : Ω) :=
    ((S n w).1,rootNError (fun n w ↦ (m.estimate n w).1) a n w)
  have hW (n : ℕ) : AEMeasurable (W n) P :=
    (hS.forall_aemeasurable n).fst.prodMk (((m.measurable_estimate n).fst.sub_const a).const_mul _).aemeasurable
  have hclose : TendstoInMeasure P (fun n w ↦ W n w-F (V n w,(m.estimate n w).1)) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hf (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw
    by_contra H
    have H' : fitEvent s m n w := not_not.mp H
    have hApos : 0<(m.estimate n w).1 := H'.1.1
    have he : W n w=F (V n w,(m.estimate n w).1) := by
      unfold W F V
      apply Prod.ext
      · rfl
      · simp [rootNError,smul_eq_mul]
        field_simp [ha.ne',hApos.ne']
        <;> ring
    change ε≤‖W n w-F (V n w,(m.estimate n w).1)-0‖ at hw
    rw [he,sub_self,sub_self,norm_zero] at hw
    linarith
  apply (limit_of_sub_tendstoInMeasure hJ hW hclose).congr
  · intro n
    exact ae_of_all _ fun w ↦ rfl
  · exact ae_of_all _ fun z ↦ rfl

/-- The compact-window construction excludes positive widths below 1/2
without changing the actual argmax. Negative relative endpoints also
lose against the sharp Pareto. -/
theorem outside_full_loses {g : ℕ→ℝ} {x : ℝ} {p : ℝ×ℝ} (hv : 0<p.2)
    (hp : p∉fullDomain) : criterion g x p<0 := by
  rw [criterion,if_neg hv.ne']
  have hsp : 0<UnivariateML.BurrHeld.softplus (p.1/p.2) := by
    unfold UnivariateML.BurrHeld.softplus
    exact log_pos (by linarith [exp_pos (p.1/p.2)])
  have hl := loss_nonneg g (p.1-x) p.2
  by_cases ht : p.1≤0
  · linarith
  have hv' : p.2<1/2 := by
    by_contra! H
    exact hp (Or.inr ⟨(le_of_not_ge ht),H⟩)
  have hP : p.1<p.1/p.2 := by
    apply (lt_div_iff₀ hv).mpr
    have H := mul_lt_mul_of_pos_left hv' (lt_of_not_ge ht)
    linarith
  linarith [BurrParetoEdge.softplus_ge (p.1/p.2)]

theorem actual_ppp_argmax (ha : 0<a) (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Burr.Chart)
    (hf : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    ∀ᵐ x ∂stdExpSpace,
      let D : Set (ℝ×ℝ) := {(0,0)}∪(univ×ˢ Ioi 0)
      globalRel x∈D ∧
      IsMaxOn (criterion (offset (headTail x).1) (x 1)) D (globalRel x) ∧
      ∀ p∈D,IsMaxOn (criterion (offset (headTail x).1) (x 1)) D p→p=globalRel x := by
  filter_upwards [global_unique_ae ha s m hf] with x hx
  let D : Set (ℝ×ℝ) := {(0,0)}∪(univ×ˢ Ioi 0)
  have hsub : fullDomain⊆D := by
    intro p hp
    rcases hp with h|h
    · exact Or.inl h
    · exact Or.inr ⟨mem_univ _,(by norm_num : (0:ℝ)<1/2).trans_le h.2⟩
  have hzero : criterion (offset (headTail x).1) (x 1) (globalRel x)≥0 := by
    have H := hx.2.1 (show (0,0)∈fullDomain from Or.inl (mem_singleton _))
    simpa [criterion_sharp] using H
  have hmax : IsMaxOn (criterion (offset (headTail x).1) (x 1)) D (globalRel x) := by
    intro p hp
    by_cases H : p∈fullDomain
    · exact hx.2.1 H
    have hv : 0<p.2 := by
      rcases hp with h|h
      · exact False.elim (H (Or.inl h))
      · exact h.2
    exact (outside_full_loses hv H).le.trans hzero
  refine ⟨hsub hx.1,hmax,?_⟩
  intro p hp hm
  have hp' : p∈fullDomain := by
    by_contra H
    have hv : 0<p.2 := by
      rcases hp with h|h
      · exact False.elim (H (Or.inl h))
      · exact h.2
    exact (not_lt_of_ge (hzero.trans (hm (hsub hx.1)))) (outside_full_loses hv H)
  exact hx.2.2.1 p hp' (fun q hq ↦ hm (hsub hq))

#print axioms actual_ppp_argmax
#print axioms mle_limit
#print axioms fit_stat_limit
#print axioms global_unique_ae
end Asymptotics.Disc2BurrGlobalLimit
end
