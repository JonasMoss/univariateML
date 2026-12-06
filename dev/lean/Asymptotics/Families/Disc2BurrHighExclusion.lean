module

public import Asymptotics.Families.Disc2BurrGlobalSeparation
import Mathlib.Tactic

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Disc2BurrHighExclusion
open Burr Disc2BurrGlobalSeparation

noncomputable def logRatio (v : ℝ) : ℝ :=
  if v = 0 then 1 else log (1+v)/v

theorem continuousAt_logRatio_zero : ContinuousAt logRatio 0 := by
  rw [continuousAt_iff_punctured_nhds]
  rw [show logRatio 0 = 1 by simp [logRatio]]
  have hd : HasDerivAt (fun v : ℝ ↦ log (1+v)) 1 0 := by
    simpa using (((hasDerivAt_id (0:ℝ)).const_add 1).log (by norm_num))
  have h := hd.tendsto_slope_zero
  refine h.congr' ?_
  filter_upwards [self_mem_nhdsWithin (s := ({0}:Set ℝ)ᶜ)] with v hv
  have hv' : v ≠ 0 := hv
  simp [logRatio,hv',smul_eq_mul,div_eq_mul_inv,mul_comm]

noncomputable def extendedLog (y : ℝ) (q : Chart) : ℝ :=
  let w := q.2.1*(y-q.2.2)
  log q.2.1+w-(1+q.1)*exp w*logRatio (q.1*exp w)

theorem extendedLog_eq {q : Chart} (hq : q ∈ domain) (y : ℝ) :
    extendedLog y (compactify q) = logDensity y q := by
  have hk : 0 < q.1 := hq.1
  have hc : 0 < q.2.1 := hq.2.1
  have hw := shiftedLocation_eq hq y
  unfold extendedLog compactify
  dsimp only
  rw [← hw]
  have he : q.1⁻¹*exp (z y q+log q.1) = exp (z y q) := by
    rw [exp_add,exp_log hk]
    field_simp
  rw [he]
  unfold logRatio
  rw [ite_eq_right (exp_ne_zero _),exp_add,exp_log hk]
  unfold logDensity UnivariateML.BurrHeld.softplus
  field_simp
  ring

theorem extendedLog_face (c m y : ℝ) :
    extendedLog y (0,c,m) = weibullLog c m y := by
  simp [extendedLog,logRatio,weibullLog]

theorem extendedLog_continuousAt {c : ℝ} (hc : 0 < c) (m y : ℝ) :
    ContinuousAt (extendedLog y) (0,c,m) := by
  let w : Chart → ℝ := fun q ↦ q.2.1*(y-q.2.2)
  have hw : Continuous w := by unfold w;fun_prop
  have harg : Continuous (fun q : Chart ↦ q.1*exp (w q)) := by fun_prop
  have hr : ContinuousAt (fun q : Chart ↦ logRatio (q.1*exp (w q))) (0,c,m) := by
    have he : (fun q : Chart ↦ q.1*exp (w q)) (0,c,m) = 0 := by simp
    have hh : ContinuousAt logRatio ((fun q : Chart ↦ q.1*exp (w q)) (0,c,m)) := by rw [he]; exact continuousAt_logRatio_zero
    exact ContinuousAt.comp (f := fun q : Chart ↦ q.1*exp (w q)) (x := (0,c,m)) hh harg.continuousAt
  have hc' : ContinuousAt (fun q : Chart ↦ log q.2.1) (0,c,m) :=
    ((continuous_fst.comp continuous_snd).continuousAt.log hc.ne')
  exact (hc'.add hw.continuousAt).sub
    (((continuous_const.add continuous_fst).continuousAt.mul
      (continuous_exp.comp hw).continuousAt).mul hr)


noncomputable def uncompact (q : Chart) : Chart :=
  (q.1⁻¹,q.2.1,q.2.2+log (q.1⁻¹)/q.2.1)

theorem uncompact_domain {q : Chart} (ht : 0<q.1) (hc : 0<q.2.1) :
    uncompact q∈domain := ⟨inv_pos.mpr ht,hc,mem_univ _⟩

theorem compactify_uncompact {q : Chart} (ht : 0<q.1) (hc : 0<q.2.1) :
    compactify (uncompact q)=q := by
  rcases q with ⟨t,c,m⟩
  simp [compactify,uncompact,shiftedLocation]

theorem extended_eq {q : Chart} (ht : 0<q.1) (hc : 0<q.2.1) (y : ℝ) :
    extendedLog y q=logDensity y (uncompact q) := by
  rw [← extendedLog_eq (uncompact_domain ht hc),compactify_uncompact ht hc]

theorem extended_continuousOn {K : Set Chart}
    (hK : ∀ q∈K,0≤q.1 ∧ 0<q.2.1) (y : ℝ) :
    ContinuousOn (extendedLog y) K := by
  intro q hq
  obtain ⟨ht,hc⟩ := hK q hq
  rcases eq_or_lt_of_le ht with hz|hz
  · rcases q with ⟨t,c,m⟩
    change 0=t at hz
    subst t
    exact (extendedLog_continuousAt hc m y).continuousWithinAt
  · apply ContinuousAt.continuousWithinAt
    have hw : Continuous (fun p : Chart ↦ p.2.1*(y-p.2.2)) := by fun_prop
    have ht' : Continuous (fun p : Chart ↦ p.1*exp (p.2.1*(y-p.2.2))) := by fun_prop
    have H : ContinuousAt logRatio (q.1*exp (q.2.1*(y-q.2.2))) := by
      have hpos : 0<q.1*exp (q.2.1*(y-q.2.2)) := by positivity
      have hh : ∀ᶠ t : ℝ in 𝓝 (q.1*exp (q.2.1*(y-q.2.2))), t≠0 :=
        Filter.mem_of_superset (Ioi_mem_nhds hpos) (fun t ht ↦ ne_of_gt ht)
      apply ContinuousAt.congr (f:=fun t : ℝ ↦ log (1+t)/t) ?_ (hh.mono fun t ht ↦ by simp [logRatio,ht])
      exact (((continuous_const.add continuous_id).continuousAt.log (show (1:ℝ)+q.1*exp (q.2.1*(y-q.2.2))≠0 by linarith)).div continuousAt_id hpos.ne')
    unfold extendedLog
    exact (((continuous_fst.comp continuous_snd).continuousAt.log hc.ne').add hw.continuousAt).sub
      (((continuous_const.add continuous_fst).continuousAt.mul (continuous_exp.comp hw).continuousAt).mul
        (ContinuousAt.comp (f:=fun p : Chart ↦ p.1*exp (p.2.1*(y-p.2.2))) (x:=q) H ht'.continuousAt))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The bounded stable large-shape chart, including its Weibull escape,
is uniformly separated from Pareto truth. -/
theorem high_compact_exclusion {a lo hi B : ℝ} (ha : 0<a) (hlo : 0<lo)
    (s : IIDSample P (expMeasure a)) :
    ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω,0<n → ω∈G n → ∀ q∈domain,
        2≤q.1 → q.2.1∈Icc lo hi → |shiftedLocation q-2|≤B →
        (∑ i : Fin n,logDensity (s.obs i ω) q)<∑ i : Fin n,(log a-a*s.obs i ω) := by
  let K : Set Chart := Icc (0:ℝ) (1/2) ×ˢ (Icc lo hi ×ˢ Icc (2-B) (2+B))
  have hK : IsCompact K := isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)
  have h0 : (0:Chart)∉K := fun h ↦ (not_le_of_gt hlo) h.2.1.1
  have hc (q : Chart) (hq : q∈K) : 0<q.2.1 := hlo.trans_le hq.2.1.1
  have hm (q : Chart) (hq : q∈K) : Measurable (fun d ↦ extendedLog d q) := by
    rcases eq_or_lt_of_le hq.1.1 with h|h
    · rcases q with ⟨t,c,m⟩
      change 0=t at h
      subst t
      simpa only [extendedLog_face] using (continuous_weibullLog c m).measurable
    · simpa only [extended_eq h (hc q hq)] using measurable_logDensity (uncompact q)
  have hI (q : Chart) (hq : q∈K) : (∫⁻ d, ENNReal.ofReal (exp (extendedLog d q)))=1 := by
    rcases eq_or_lt_of_le hq.1.1 with h|h
    · rcases q with ⟨t,c,m⟩
      change 0=t at h
      subst t
      simpa only [extendedLog_face] using weibull_integral_one (hc _ hq) m
    · simp_rw [extended_eq h (hc q hq)]
      exact burr_integral_one (uncompact_domain h (hc q hq))
  have hU (q : Chart) (hq : q∈K) (d : ℝ) : extendedLog d q≤log hi-1 := by
    have hlog := log_le_log (hc q hq) hq.2.1.2
    rcases eq_or_lt_of_le hq.1.1 with h|h
    · rcases q with ⟨t,c,m⟩
      change 0=t at h
      subst t
      rw [extendedLog_face]
      unfold weibullLog
      dsimp at hlog
      linarith [add_one_le_exp (c*(d-m))]
    · rw [extended_eq h (hc q hq)]
      exact (logDensity_upper d (uncompact_domain h (hc q hq))).trans (by simpa [uncompact] using sub_le_sub_right hlog 1)
  obtain ⟨G,hG,hb⟩ := compact_log_exclusion ha s hK h0 extendedLog hm
    (extended_continuousOn (fun q hq ↦ ⟨hq.1.1,hc q hq⟩)) hI (log hi-1) hU
  refine ⟨G,hG,?_⟩
  intro n ω hn hw q hq hk hqc hqm
  have hp : compactify q∈K := by
    refine ⟨⟨(inv_pos.mpr hq.1).le,?_⟩,hqc,?_⟩
    · change q.1⁻¹≤1/2
      rw [← one_div,div_le_iff₀ hq.1]
      linarith
    · change shiftedLocation q∈Icc (2-B) (2+B)
      exact ⟨by linarith [(abs_le.mp hqm).1],by linarith [(abs_le.mp hqm).2]⟩
  simpa only [extendedLog_eq hq] using hb n ω hn hw (compactify q) hp

#print axioms high_compact_exclusion
end Asymptotics.Disc2BurrHighExclusion
end
