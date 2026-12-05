module

public import Asymptotics.Families.NSBetaConditionalFit
public import Asymptotics.Families.GenBetaEdge

import all UnivariateML.Family.Endpoint

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.GenBetaConditionalTransfer

open GenBetaPowerLocal GenBetaMoving

noncomputable def transform (c x : ℝ) := 1-exp (-(c*x))

theorem transform_strictMono {c : ℝ} (hc : 0<c) : StrictMono (transform c) := by
  intro x y hxy
  unfold transform
  have h : -(c*y)< -(c*x) := by nlinarith [mul_lt_mul_of_pos_left hxy hc]
  linarith [exp_lt_exp.mpr h]

theorem logDensity_transfer {c a b t x : ℝ} (hc : 0<c) (ha : 0<a) (hb : 0<b)
    (hx : t<x) :
    log (density t (WithLp.toLp 2 ![c,b,a]) x) =
      NSBeta.logDensity (transform c t) 1 (transform c x) (WithLp.toLp 2 ![a,b])+
        log c-c*x := by
  let p : V := WithLp.toLp 2 ![c,b,a]
  have hp : p∈positiveDomain := ⟨hc,hb,ha⟩
  have H := GenBetaEdge.logDensity_power_width hp hx
  change log (density t p x)=_
  rw [H]
  have hgap : 0<exp (-(c*t))-exp (-(c*x)) := sub_pos.mpr (exp_lt_exp.mpr (by nlinarith [mul_lt_mul_of_pos_left hx hc]))
  have hW : 0<exp (-(c*t)) := exp_pos _
  have he : transform c x-transform c t=exp (-(c*t))-exp (-(c*x)) := by unfold transform; ring
  have hw : 1-transform c t=exp (-(c*t)) := by unfold transform; ring
  have hR : 1-(transform c x-transform c t)/(1-transform c t)=exp (-(c*x))/exp (-(c*t)) := by
    rw [he,hw]; field_simp [hW.ne']; ring
  rw [he,hw] at hR
  have hB := NSBetaOneEdge.logBeta_swap ha hb
  simp only [NSBeta.logDensity,Beta.logDensity,Beta.pairLogDensity,Matrix.cons_val_zero,Matrix.cons_val_one,he,hw,hR,
    log_div hgap.ne' hW.ne',log_div (exp_ne_zero _) hW.ne',log_exp]
  change log c-UnivariateML.Beta.logBeta (b,a)-c*b*x+
    (a-1)*log (exp (-(c*t))-exp (-(c*x)))-(a+b-1)*(-(c*t)) = _
  rw [← hB]
  ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem sample_min_transform {p : V} (hp : p∈positiveDomain)
    (s : IIDSample P (physicalLaw 0 p)) {n : ℕ} (hn : 0<n) (w : Ω) :
    Threshold.sampleMin (GenBetaEdge.poweredSample hp s) n w =
      transform (p 0) (Threshold.sampleMin s n w) := by
  have hM := UnivariateML.Endpoint.min_spec hn (fun i : Fin n ↦ s.obs i w)
  have hN := UnivariateML.Endpoint.min_spec hn (fun i : Fin n ↦ (GenBetaEdge.poweredSample hp s).obs i w)
  rw [← Threshold.sampleMin_eq_fin s hn] at hM
  rw [← Threshold.sampleMin_eq_fin (GenBetaEdge.poweredSample hp s) hn] at hN
  obtain ⟨i,hi⟩ := hM.2
  obtain ⟨j,hj⟩ := hN.2
  apply le_antisymm
  · have hh := hN.1 i
    rw [GenBetaEdge.poweredSample_obs,hi] at hh
    exact hh
  · rw [← hj,GenBetaEdge.poweredSample_obs]
    exact (transform_strictMono hp.1).monotone (hM.1 j)

/-- GenBeta with fixed power and fixed upper shape: the conditional
remaining-sample lower-shape fit is exactly the opposite-shape beta fit
after the powered endpoint transformation. -/
theorem conditional_fit {p : V} (hp : p∈positiveDomain) (ha2 : p 2<2)
    (s : IIDSample P (physicalLaw 0 p)) :
    ∃ m : ℕ→Ω→ℝ, (∀ n,AEMeasurable (m n) P) ∧
      Tendsto (fun n ↦ P {w | ¬(m n w∈Ioi 0 ∧
        ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
          (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w) ∧
          IsMaxOn (fun q : ℝ ↦ ∑ i ∈ Finset.univ.erase j,
            log (density (Threshold.sampleMin s n w) (WithLp.toLp 2 ![p 0,q,p 2]) (s.obs i w)))
            (Ioi 0) (m n w))}) atTop (𝓝 0) ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ sqrt (n:ℝ)*(m n w-p 1)) atTop id (fun _ ↦ P)
        (gaussianReal 0 (NSBetaConditionalScore.info (p 2) (p 1))⁻¹.toNNReal) := by
  let bs := GenBetaEdge.poweredSample hp s
  obtain ⟨m,hm,hmax,hlim⟩ := NSBetaConditionalFit.physical_conditional_fit hp.2.2 hp.2.1 ha2 bs
  refine ⟨m,hm,?_,hlim⟩
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measure_mono
  intro w hbad hgood
  apply hbad
  obtain ⟨hpos,j,hj,hstrict,hmax⟩ := hgood
  have hM := sample_min_transform hp s hn w
  have hj' : s.obs j w=Threshold.sampleMin s n w := by
    apply (transform_strictMono hp.1).injective
    rw [← hM,← hj]
    exact (GenBetaEdge.poweredSample_obs hp s j w).symm
  have hs (i : Fin n) (hi : i≠j) : Threshold.sampleMin s n w<s.obs i w := by
    have hh := (hstrict i hi).1
    change Threshold.sampleMin (GenBetaEdge.poweredSample hp s) n w<(GenBetaEdge.poweredSample hp s).obs i w at hh
    rw [hM,GenBetaEdge.poweredSample_obs] at hh
    exact (transform_strictMono hp.1).lt_iff_lt.mp hh
  refine ⟨hpos,j,hj',hs,?_⟩
  intro q hq
  have he (z : ℝ) (hz : 0<z) :
      (∑ i ∈ Finset.univ.erase j,log (density (Threshold.sampleMin s n w) (WithLp.toLp 2 ![p 0,z,p 2]) (s.obs i w))) =
      (∑ i ∈ Finset.univ.erase j,NSBeta.logDensity (Threshold.sampleMin bs n w) 1 (bs.obs i w) (WithLp.toLp 2 ![p 2,z]))+
        (∑ i ∈ Finset.univ.erase j,(log (p 0)-p 0*s.obs i w)) := by
    rw [← Finset.sum_add_distrib]
    apply Finset.sum_congr rfl
    intro i hi
    have hi' := (Finset.mem_erase.mp hi).1
    rw [logDensity_transfer hp.1 hp.2.2 hz (hs i hi')]
    rw [show Threshold.sampleMin bs n w=transform (p 0) (Threshold.sampleMin s n w) from hM]
    rw [show bs.obs i w=transform (p 0) (s.obs i w) from GenBetaEdge.poweredSample_obs hp s i w]
    ring
  change (∑ i ∈ Finset.univ.erase j,log (density (Threshold.sampleMin s n w) (WithLp.toLp 2 ![p 0,q,p 2]) (s.obs i w)))≤
    ∑ i ∈ Finset.univ.erase j,log (density (Threshold.sampleMin s n w) (WithLp.toLp 2 ![p 0,m n w,p 2]) (s.obs i w))
  rw [he q hq,he _ hpos]
  exact add_le_add (hmax hq) le_rfl

end Asymptotics.GenBetaConditionalTransfer
