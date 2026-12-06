module

public import Asymptotics.Families.Disc2BurrWindowFit
public import Asymptotics.Families.SupportCompactSelector
import Mathlib.Tactic

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Disc2BurrWindowLimit
open Disc2BurrGlobalRate Disc2BurrBulk Disc2BurrWindowFit Disc2BurrCompact
open Disc2BurrMixedRate (count_eq)
open Twopiece4GedProfilePath (first first_witness)
open Disc2BurrCriterion Disc2BurrArgmaxUnique
open Disc2BurrJointRace (firstMark firstMark_meas)
open LeftGammaJointRace (unitBulk unitBulk_eq)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}

noncomputable def samplePath (R : ℝ) (s : IIDSample P (expMeasure a)) (n : ℕ) (ω : Ω) :=
  finitePath R n (LeftGammaRace.marks s n ω)

theorem samplePath_meas (R : ℝ) (s : IIDSample P (expMeasure a)) (n : ℕ) :
    AEMeasurable (samplePath R s n) P :=
  (finitePath_meas R n).comp_aemeasurable (LeftGammaRace.marks_measurable s n)

noncomputable def candidate (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Burr.Chart)
    (n : ℕ) (ω : Ω) := physical a (fun i : Fin n ↦ s.obs i ω) (m.estimate n ω)

theorem candidate_meas (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Burr.Chart)
    (n : ℕ) : AEMeasurable (candidate s m n) P := by
  unfold candidate physical
  have h := m.measurable_estimate n
  exact ((h.snd.fst.const_mul ((n:ℝ)*a)).aemeasurable.sub
    ((firstMark_meas n).comp_aemeasurable (LeftGammaRace.marks_measurable s n))).prodMk
    (h.snd.snd.const_mul ((n:ℝ)*a)).aemeasurable

theorem selector_exists (R : ℝ) :
    ∃ f : C(K R,ℝ)→K R,Measurable f ∧ ∀ g : C(K R,ℝ),IsMaxOn g univ (f g) := by
  obtain ⟨f,hf,hm⟩ := SupportCompactSelector.exists_measurable_argmax (K:=(univ:Set (K R))) isCompact_univ
    ⟨sharp R,mem_univ _⟩ (L:=fun (f : C(K R,ℝ)) (q : K R) ↦ f q) continuous_eval
  exact ⟨f,hf,fun g ↦ (hm g).2⟩

noncomputable def selector (R : ℝ) := (selector_exists R).choose

theorem selector_meas (R : ℝ) : Measurable (selector R) := (selector_exists R).choose_spec.1

theorem selector_max (R : ℝ) (f : C(K R,ℝ)) :
    IsMaxOn f univ (selector R f) := (selector_exists R).choose_spec.2 f

noncomputable def window (R : ℝ) (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Burr.Chart)
    (n : ℕ) (ω : Ω) : K R := by
  classical
  exact if hp : candidate s m n ω∈Disc2BurrUnique.domain R then ⟨rechart (candidate s m n ω),rechart_mem hp⟩
    else selector R (samplePath R s n ω)

theorem domain_closed (R : ℝ) : IsClosed (Disc2BurrUnique.domain R) :=
  isClosed_singleton.union (isClosed_Ici.prod isClosed_Icc)

theorem rechart_meas : Measurable rechart := by
  unfold rechart encode
  fun_prop

theorem window_meas (R : ℝ) (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Burr.Chart)
    (n : ℕ) : AEMeasurable (window R s m n) P := by
  classical
  let S := (candidate s m n) ⁻¹' Disc2BurrUnique.domain R
  have hS : NullMeasurableSet S P := (candidate_meas s m n).nullMeasurableSet_preimage (domain_closed R).measurableSet
  have he : (fun w ↦ (window R s m n w).val) =
      S.piecewise (rechart ∘ candidate s m n) (fun w ↦ (selector R (samplePath R s n w)).val) := by
    funext w
    by_cases h : w∈S
    · have h' : candidate s m n w∈Disc2BurrUnique.domain R := h
      simp [window,h',Set.piecewise,h]
    · have h' : candidate s m n w∉Disc2BurrUnique.domain R := h
      simp [window,h',Set.piecewise,h]
  have hM : AEMeasurable (fun w ↦ (window R s m n w).val) P := by
    rw [he]
    exact ((rechart_meas.comp_aemeasurable (candidate_meas s m n)).aestronglyMeasurable.restrict.piecewise hS
    (measurable_subtype_coe.comp_aemeasurable ((selector_meas R).comp_aemeasurable (samplePath_meas R s n))).aestronglyMeasurable.restrict).aemeasurable
  exact hM.subtype_mk

theorem rate_consistent (ha : 0<a) (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Burr.Chart)
    (hf : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n w ↦ (m.estimate n w).1) atTop (fun _ ↦ a) := by
  let e : EstimatorSequence Ω ℝ := ⟨fun n w ↦ (m.estimate n w).1,fun n ↦ (m.measurable_estimate n).fst⟩
  exact consistent_of_rootN_limit (m:=e) (bulk_rate_limit ha s m hf)

/-- Uniform approximate maximization on each compactified window.
The finite global fit is used when it lies in the window; otherwise
the exact window maximizer is used. All approximation errors vanish
without assuming any rate for the fitted edge coordinates. -/
theorem window_approx (ha : 0<a) (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Burr.Chart)
    (hf : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0))
    {R : ℝ} (hR : 0<R) {ε : ℝ} (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ q : K R,samplePath R s n w (window R s m n w)+ε<samplePath R s n w q})
      atTop (𝓝 0) := by
  have hA := rate_consistent ha s m hf
  obtain ⟨J,hJ,hobs⟩ := GenGammaFreePowerConfine.mean_event ha s (e:=1) one_pos
  let H (n : ℕ) := J n∩{w | fitEvent s m n w}
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) :=
    GenGammaFreePowerConfine.failure_inter hJ hf
  refine tendsto_order.2 ⟨fun _ h ↦ Eventually.of_forall fun _ ↦ h.trans_le bot_le,?_⟩
  intro η hη
  have hη3 : 0<η/3 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  have hDlim : Tendsto (fun D : ℝ ↦ ENNReal.ofReal (16/D)) atTop (𝓝 0) := by
    have H' := ENNReal.continuous_ofReal.continuousAt.tendsto.comp
      (tendsto_inv_atTop_zero.const_mul (16:ℝ))
    simpa [Function.comp_def,div_eq_mul_inv] using H'
  obtain ⟨D,hD,hDp⟩ := ((eventually_gt_atTop (max 1 (12*R))).and
    (hDlim.eventually (Iio_mem_nhds hη3))).exists
  have hD0 : 0<D := one_pos.trans ((le_max_left _ _).trans_lt hD)
  let T := max D (3*D-log (ε/4)+1)
  have hT : 0<T := hD0.trans_le (le_max_left _ _)
  have htail : exp (3*D-T)<ε/4 := by
    rw [← exp_log (show 0<ε/4 by positivity),exp_lt_exp]
    have H := le_max_right D (3*D-log (ε/4)+1)
    change _≤T at H
    linarith
  let r := min (a/2) (a*(ε/(16*exp (2*T)*T)))
  have hr : 0<r := lt_min (by positivity) (by positivity)
  have hAr := tendstoInMeasure_iff_norm.mp hA r hr
  have hN : Tendsto (fun n : ℕ ↦ 2*R/(n:ℝ)) atTop (𝓝 0) := by
    simpa [div_eq_mul_inv] using (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ))).const_mul (2*R)
  filter_upwards [eventually_gt_atTop (0:ℕ),hH.eventually (Iio_mem_nhds hη3),
    hAr.eventually (Iio_mem_nhds hη3),hN.eventually (Iio_mem_nhds (show 0<ε/(16*exp (2*T)) by positivity)),
    (tendsto_natCast_atTop_atTop (R:=ℝ)).eventually (eventually_ge_atTop (max D (3*R)))] with n hn hHn hAn hsmall hnD
  have hnR : (0:ℝ)<n := by exact_mod_cast hn
  let v := D/(2*(n:ℝ)*a)
  have hv : 0<v := by unfold v; positivity
  have hvδ : a*v≤1/2 := by
    unfold v; rw [← mul_div_assoc]; apply (div_le_iff₀ (by positivity)).mpr
    nlinarith only [mul_le_mul_of_nonneg_right ((le_max_left D (3*R)).trans hnD) ha.le]
  let Bad := {w | Twopiece3UniformCounts.count s n (Iic (2*v)) w<D/4}
  have hBad : P Bad≤ENNReal.ofReal (16/D) := by
    have H' := Disc2BurrCollar.count_failure ha hv (c:=(1/2:ℝ)) (δ:=(1/2:ℝ)) (by norm_num) hvδ s hn
    have he : (1/2:ℝ)*(n:ℝ)*a*v=D/4 := by unfold v; field_simp <;> ring
    have he' : (2/(2/(1+2*(1/2:ℝ))-1/2)^2)/((n:ℝ)*a*v)=16/D := by unfold v; field_simp <;> ring
    rw [he,he'] at H'
    exact H'
  let Aerr := {w | r≤‖(m.estimate n w).1-a‖}
  have hsub : {w | ∃ q : K R,samplePath R s n w (window R s m n w)+ε<samplePath R s n w q}⊆
      ((H n)ᶜ∪Aerr)∪Bad := by
    intro w hw
    by_contra H'
    simp only [mem_union,mem_compl_iff,not_or,not_not] at H'
    obtain ⟨⟨hgood,hAerr⟩,hbad⟩ := H'
    obtain ⟨q,hq⟩ := hw
    let p := m.estimate n w
    let d : Fin n→ℝ := fun i ↦ s.obs i w
    let x : Fin n→ℝ := fun i ↦ (n:ℝ)*a*d i
    let c := p.1/a
    have hp := hgood.2.1
    have hfit := hgood.2.2
    have hd : ∀ i,0≤d i := fun i ↦ (hobs n w hgood.1).1 i |>.le
    by_cases hp' : candidate s m n w∈Disc2BurrUnique.domain R
    · have hc : 0≤c := (div_pos hp.1 ha).le
      have hAc : |p.1-a|<r := by
        change ¬r≤‖p.1-a‖ at hAerr
        simpa [Real.norm_eq_abs] using lt_of_not_ge hAerr
      have hc2 : c≤2 := by
        unfold c; apply (div_le_iff₀ ha).mpr
        linarith [(abs_lt.mp (hAc.trans_le (min_le_left _ _))).2]
      have hcr : |c-1|<ε/(16*exp (2*T)*T) := by
        unfold c
        rw [show p.1/a-1=(p.1-a)/a by field_simp,abs_div,abs_of_pos ha]
        apply (div_lt_iff₀ ha).mpr
        exact hAc.trans_le (by dsimp [r]; simpa [mul_comm] using min_le_right (a/2) (a*(ε/(16*exp (2*T)*T))))
      have herr : exp (2*T)*(|c-1| * T+2*R/n)<ε/4 := by
        have H1 := mul_lt_mul_of_pos_right hcr hT
        rw [show ε/(16*exp (2*T)*T)*T=ε/(16*exp (2*T)) by field_simp] at H1
        have H2 := mul_lt_mul_of_pos_left (add_lt_add H1 hsmall) (exp_pos (2*T))
        rw [show exp (2*T)*(ε/(16*exp (2*T))+ε/(16*exp (2*T)))=ε/8 by field_simp <;> ring] at H2
        linarith
      let S := Finset.univ.filter (fun i : Fin n ↦ d i≤2*v)
      have hcnt : D/4≤(S.card:ℝ) := by
        have h' : D/4≤Twopiece3UniformCounts.count s n (Iic (2*v)) w := le_of_not_gt hbad
        rw [count_eq] at h'
        exact h'
      have hS : 3*R≤(S.card:ℝ) := by linarith [(le_max_right 1 (12*R)).trans_lt hD]
      have hDx : ∀ i∈S,x i-first hn x≤D := by
        intro i hi
        have hi' : d i≤2*v := (Finset.mem_filter.mp hi).2
        have H := mul_le_mul_of_nonneg_left hi' (mul_nonneg hnR.le ha.le)
        have he : (n:ℝ)*a*(2*v)=D := by unfold v; field_simp <;> ring
        rw [he] at H
        have hfirst : 0≤first hn x := by
          obtain ⟨j,hj⟩ := first_witness hn x
          rw [hj]; exact mul_nonneg (mul_nonneg hnR.le ha.le) (hd j)
        exact sub_le_self _ hfirst |>.trans H
      let q₀ : K R := ⟨rechart (candidate s m n w),rechart_mem hp'⟩
      have hq₀ : window R s m n w=q₀ := by simp [window,hp',q₀]
      have hN' : 0<n ∧ 3*R≤(n:ℝ) := ⟨hn,(le_max_right _ _).trans hnD⟩
      rw [hq₀] at hq
      simp only [samplePath,finitePath_eval hN'] at hq
      have hmax := fitted_max hn ha d hp hfit hp' q
      have E := criterion_error hn x (T:=T) hc hc2 (le_max_left _ _) S hS hDx q
      have E₀ := criterion_error hn x (T:=T) hc hc2 (le_max_left _ _) S hS hDx q₀
      have H := max_lt_iff.mpr ⟨herr,htail⟩
      have e1 := (abs_le.mp E).1
      have e2 := (abs_le.mp E₀).2
      change extended (finiteValue hn x) q₀.val+ε<extended (finiteValue hn x) q.val at hq
      change extended (fittedValue hn x c) q.val≤extended (fittedValue hn x c) q₀.val at hmax
      linarith
    · have hq₀ : window R s m n w=selector R (samplePath R s n w) := by simp [window,hp']
      rw [hq₀] at hq
      exact (not_lt_of_ge ((selector_max R _ (mem_univ q)).trans (le_add_of_nonneg_right hε.le))) hq
  calc
    _≤P (((H n)ᶜ∪Aerr)∪Bad) := measure_mono hsub
    _≤P (H n)ᶜ+P Aerr+P Bad := (measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)
    _<η/3+η/3+η/3 := ENNReal.add_lt_add (ENNReal.add_lt_add hHn hAn) (hBad.trans_lt hDp)
    _=η := by
      have H : (3:ℝ≥0∞)*(η/3)=η := ENNReal.mul_div_cancel (by norm_num) (by norm_num)
      calc
        η/3+η/3+η/3=(1+1+1:ℝ≥0∞)*(η/3) := by simp [add_mul]
        _=η := by rw [show (1+1+1:ℝ≥0∞)=3 by norm_num]; exact H

#print axioms window_approx
end Asymptotics.Disc2BurrWindowLimit
end
