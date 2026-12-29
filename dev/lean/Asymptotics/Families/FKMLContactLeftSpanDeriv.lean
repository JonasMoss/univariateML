module

public import Asymptotics.Families.FKMLContactGapSpanFit
public import Asymptotics.Families.FKMLJointJacobian
import all Asymptotics.Families.FKMLJointDerivative
import Mathlib.Tactic

set_option linter.style.header false

/-! # FKML contact shape derivatives at fixed endpoints, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.Threshold Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLContact

variable {a t e H x : ℝ}

/-- Inside the support the density formula extends across the contact shape. -/
private theorem span_log (ha : 0 < a) (ht : 0 < t) (hd : x-e ∈ Ioo 0 (1+(1+H)/t-e)) :
    log (density x (spanChart t e H a)) = endpointLog a t (1+(1+H)/t-e) (x-e) 0 := by
  let q := spanChart t e H a
  let L := 1+(1+H)/t-e
  have hL : 0 < L := hd.1.trans hd.2
  let v := FKMLJoint.trialProb L (x-e) a t
  obtain ⟨hv,hv'⟩ := FKMLJoint.trial_eq ha ht hL hd
  have hn : 1+H+t*(1-e) = t*L := by unfold L; field_simp; ring
  have hσ : spanScale t e H a = L/(1/a+1/t) := by
    rw [spanScale,hn,mul_div_mul_left _ _ ht.ne']
  have hp : physical q v = x := by
    have hd' : x-e = L*gap a t v/(1+a/t) := by
      unfold v
      rw [hv']
      field_simp
    rw [show x = e + (x-e) by ring,hd']
    simp only [q,spanChart,hσ,physical,tail,gap,FKMLWindows.opposite,ha.ne',ht.ne',↓reduceIte]
    field_simp
    ring
  have hs : 0 < q.1.2 := by change 0 < spanScale t e H a; rw [hσ]; positivity
  have hm : StrictMonoOn (physical q) (Ioo 0 1) := by
    apply strictMonoOn_of_deriv_pos (convex_Ioo _ _)
    · exact fun u hu ↦ (physical_deriv q hu).continuousAt.continuousWithinAt
    intro u hu
    have h := interior_subset hu
    rw [(physical_deriv q h).deriv]
    have := h.1
    have := sub_pos.mpr h.2
    positivity
  have h : ∃ u ∈ Ioo (0 : ℝ) 1, physical q u = x := ⟨v,hv,hp⟩
  have hw : density x q = FKMLGlobal.weight q v := by
    rw [density,dite_eq_left h,hm.injOn h.choose_spec.1 hv (h.choose_spec.2.trans hp.symm)]
  rw [hw]
  have hv₀ := hv.1
  have hv₁ := sub_pos.mpr hv.2
  simp only [q,spanChart,FKMLGlobal.weight,hσ,endpointLog,add_zero,FKMLFractionalDensity.logDensity]
  rw [log_inv,log_mul (by positivity) (by positivity)]
  unfold v FKMLJoint.trialProb L
  ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} (s : IIDSample P unitLaw)
  {n : ℕ} {w : Ω}

def spanGradient (t : ℝ) (n : ℕ) (w : Ω) (H a : ℝ) :=
  let e := fixedEdge s t n w
  ∑ j ∈ Finset.range n, (FKMLJoint.score a t (FKMLJoint.trialProb
    (1+(1+H)/t-e) (gap 1 t (s.obs j w)-e) a t)).1

private theorem span_data (ht : 0 < t) (hn : 0 < n)
    (hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1) (hH : openAt s t n w H)
    {j : ℕ} (hj : j ∈ Finset.range n) :
    let e := fixedEdge s t n w
    (leftGaps s 1 t).obs j w = gap 1 t (s.obs j w) ∧
      gap 1 t (s.obs j w)-e ∈ Ioo 0 (1+(1+H)/t-e) := by
  intro e
  have hh : (leftGaps s 1 t).obs j w = gap 1 t (s.obs j w) := by
    change gap 1 t (inside (s.obs j w)) = _
    rw [inside,ite_eq_left (hp j)]
  refine ⟨hh,?_,sub_lt_sub_right ?_ _⟩
  · have hl : sampleMin (leftGaps s 1 t) n w ≤ (leftGaps s 1 t).obs j w := by
      rw [sampleMin,dite_eq_left (Finset.nonempty_range_iff.mpr hn.ne')]
      exact Finset.inf'_le _ hj
    have hm : 0 < margin n := by unfold margin; positivity
    unfold e fixedEdge
    linarith
  · rw [← hh,← sub_lt_iff_lt_add',lt_div_iff₀ ht,mul_comm]
    exact (span_open_iff s ht hp).mp hH j (Finset.mem_range.mp hj)

theorem span_total_deriv (ht : t ∈ Ioo (0:ℝ) 1) (hn : 0 < n)
    (hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1) (hH : openAt s t n w H) (ha : 0 < a) :
    HasDerivAt (fun b ↦ spanTotal s t n w b H) (spanGradient s t n w H a) a := by
  unfold spanTotal realTotal spanGradient
  apply HasDerivAt.fun_sum
  intro j hj
  obtain ⟨hh,hd⟩ := span_data s ht.1 hn hp hH hj
  rw [hh]
  have hL := hd.1.trans hd.2
  obtain ⟨hv,he⟩ := FKMLJoint.trial_eq ha ht.1 hL hd
  have h := FKMLJoint.log_deriv ha ht.1 hL hd hv he (1,0)
  simp only [FKMLJoint.project,one_mul,zero_mul,mul_one,mul_zero,add_zero] at h
  rw [← sub_self a] at h
  apply (h.comp_sub_const a a).congr_of_eventuallyEq
  filter_upwards [lt_mem_nhds ha] with b hb
  simpa using span_log hb ht.1 hd

theorem span_gradient_cont (ht : t ∈ Ioo (0:ℝ) 1) (hn : 0 < n)
    (hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1) (hH : openAt s t n w H) (ha : 0 < a) :
    ContinuousAt (spanGradient s t n w H) a := by
  unfold spanGradient
  unfold ContinuousAt
  apply tendsto_finsetSum
  intro j hj
  have hd := (span_data s ht.1 hn hp hH hj).2
  have hL := hd.1.trans hd.2
  obtain ⟨hv,he⟩ := FKMLJoint.trial_eq ha ht.1 hL hd
  have h := FKMLJoint.trialProb_deriv ha ht.1 hL hd hv he (1,0)
  simp only [mul_one,mul_zero,add_zero] at h
  rw [← sub_self a] at h
  have hc : ContinuousAt (fun b ↦ FKMLJoint.trialProb
      (1+(1+H)/t-fixedEdge s t n w) (gap 1 t (s.obs j w)-fixedEdge s t n w) b t) a := by
    simpa using (h.comp_sub_const a a).continuousAt
  have ht₀ := ht.1
  have hv₀ := hv.1
  have hv₁ := sub_pos.mpr hv.2
  have hcomp : ContDiffAt ℝ 1 (fun y : ℝ × ℝ ↦ FKMLJoint.component y.1 t y.2)
      (a,FKMLJoint.trialProb (1+(1+H)/t-fixedEdge s t n w)
        (gap 1 t (s.obs j w)-fixedEdge s t n w) a t) := by
    unfold FKMLJoint.component FKMLJoint.numerator FKMLFractionalDensity.score
    fun_prop (disch := positivity)
  exact hcomp.continuousAt.tendsto.comp (continuousAt_id.prodMk_nhds hc)

theorem span_gradient_deriv (ht : t ∈ Ico (1/2:ℝ) 1) (hn : 0 < n)
    (hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1) (hH : openAt s t n w H) (ha : a ∈ Ioo (1/2:ℝ) 1) :
    let e := fixedEdge s t n w
    HasDerivAt (spanGradient s t n w H) (∑ j ∈ Finset.range n, (FKMLJoint.H a t
      (FKMLJoint.trialProb (1+(1+H)/t-e) (gap 1 t (s.obs j w)-e) a t) (1,0)).1) a := by
  intro e
  unfold spanGradient
  apply HasDerivAt.fun_sum
  intro j hj
  have hd := (span_data s (by linarith [ht.1]) hn hp hH hj).2
  have h := FKMLJoint.trial_deriv (a:=a) (b:=t) ⟨by linarith [ha.1],ha.2⟩
    ⟨by linarith [ht.1],ht.2⟩ (hd.1.trans hd.2) hd (1,0)
  simp only [mul_one,mul_zero,add_zero] at h
  rw [← sub_self a] at h
  simpa [Function.comp_def,e] using (ContinuousLinearMap.fst ℝ ℝ ℝ).hasFDerivAt.comp_hasDerivAt a (h.comp_sub_const a a)

end Asymptotics.FKMLContact
