module

public import Asymptotics.Families.NIGContinuationIGIdentify
public import Asymptotics.Families.NIGContinuationIGConfinement
public import UnivariateML.Family.NIG3Failure
import all UnivariateML.Family.NIGExponent
import Mathlib.Tactic
import Mathlib.Topology.Sequences

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
open UnivariateML.NIG2Escape UnivariateML.NIG3Failure UnivariateML.NIGFaces UnivariateML.NIGCollapse UnivariateML.NIGBessel UnivariateML.NIGExponent
open Asymptotics.NIGDistinctEscape Asymptotics.NIGContinuationIGIdentify
namespace Asymptotics.NIGSecondIGTrace

noncomputable def chart (p : Param) : ℝ × ℝ × ℝ × ℝ :=
  (p.1*p.2.2.1^2,p.1-|p.2.1|,p.2.2.2,p.1⁻¹)

theorem rational_recovery {u : ℕ → Param} {h t : ℝ}
    (hh : 0<h) (ht : 0≤t) (hu : ∀ n,u n∈feasible)
    (hr : ∀ r : ℚ,Tendsto (fun n ↦ observationDensity (u n) r) atTop (𝓝 (igDensity h t r))) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧
      Tendsto (chart ∘ u ∘ φ) atTop (𝓝 (h,t,0,0)) ∧
      ∀ᶠ n in atTop, 0≤(u (φ n)).2.1 := by
  have hc := igDensity_continuous hh ht
  have he : escaping u := by
    rintro ⟨p,hp,φ,hφ,hlim⟩
    have H (r : ℚ) : observationDensity p r=igDensity h t r :=
      tendsto_nhds_unique
        ((density_continuousOn_param r p hp).tendsto.comp
          (tendsto_nhdsWithin_iff.mpr ⟨hlim,Eventually.of_forall (fun n ↦ hu (φ n))⟩))
        ((hr r).comp hφ.tendsto_atTop)
    have eq := continuous_trace_unique (observationDensity_continuous hp) hc H
    have pos := observationDensity_pos hp 0
    rw [eq] at pos
    simpa [igDensity] using pos
  let x : Fin 4 → ℝ := fun i ↦ (i.val:ℝ)+1
  have hx : Function.Injective x := by
    intro i j hij
    apply Fin.ext
    dsimp [x] at hij
    exact_mod_cast (add_right_cancel hij)
  have hij : x 0<x 1 := by norm_num [x]
  have hprod : 0<∏ i,igDensity h t (x i) :=
    Finset.prod_pos fun i _ ↦ (side_pos_iff hh).mpr (by dsimp [x]; positivity)
  have hl : Tendsto (fun n ↦ joint x (u n)) atTop (𝓝 (∏ i,igDensity h t (x i))) := by
    have H (i : Fin 4) : Tendsto (fun n ↦ observationDensity (u n) (x i)) atTop (𝓝 (igDensity h t (x i))) := by
      simpa [x] using hr ((i.val:ℚ)+1)
    simpa only [joint_eq_prod] using (tendsto_finsetProd _ fun i _ ↦ H i)
  obtain ⟨φ,hφ,H⟩ := detailed_competitive_escape_subsequence x hij (half_pos hprod)
    (Eventually.of_forall hu) (hl.eventually (Ioi_mem_nhds (half_lt_self hprod)) |>.mono fun _ hn ↦ hn.le) he
  rcases H with ⟨L,hL,hlim,trace⟩ | ⟨L,hL,hlim,trace⟩
  · cases trace with
    | normal κ c hk hQ hK hcenter hd hL =>
      have eq := continuous_trace_unique hc (show Continuous (fun y : ℝ ↦ √(κ/(2*π))*exp (-(κ*(y-c)^2/2))) from by fun_prop)
        (fun r ↦ tendsto_nhds_unique ((hr r).comp hφ.tendsto_atTop) (hd r))
      have H := congrFun eq 0
      simp [igDensity] at H
      exact ((sqrt_pos.mpr (by positivity : 0<κ/(2*π))).ne' H).elim
    | boundedShape a b d z ha hb hd hα hβ hδ hμ hpoint hL =>
      have eq := continuous_trace_unique hc ((closedCone_density_continuous ha hd).comp (continuous_id.sub continuous_const))
        (fun r ↦ tendsto_nhds_unique ((hr r).comp hφ.tendsto_atTop) (hpoint r))
      have H := congrFun eq 0
      simp [igDensity] at H
      have hp : 0<density a b d (0-z) := by
        unfold density prefactor
        have hq : 0<q d (0-z) := by unfold q; positivity
        have H := (scaled_small_bounds (show 0≤a*q d (0-z) by positivity)).1
        positivity
      exact (hp.ne' (by simpa using H.symm)).elim
    | inverseGaussian s H T z hs hH hT hα hδ hμ hshape hrate hsg hd hL =>
      have eq := continuous_trace_unique hc ((igDensity_continuous hH hT).comp (continuous_const.mul (continuous_id.sub continuous_const)))
        (fun r ↦ tendsto_nhds_unique ((hr r).comp hφ.tendsto_atTop) (hd r))
      have eq' := identify (t:=t) (t':=T) (m:=0) (m':=z) hh hH (Or.inl rfl : (1:ℝ)=1 ∨ (1:ℝ)= -1) hs (fun y ↦ by simpa using congrFun eq y)
      obtain ⟨rfl,rfl,hz,hs'⟩ := eq'
      subst z
      subst s
      refine ⟨φ,hφ,?_,?_⟩
      · exact hshape.prodMk_nhds (hrate.prodMk_nhds (hμ.prodMk_nhds (tendsto_inv_atTop_zero.comp hα)))
      · simpa using hsg
    | halfMass z a b v hm ha hb hα hβ hδ hμ hv hL hU =>
      have := multiplicity_le_one hx z
      omega
    | thirdMass z s T hs hside hm hα hδ hμ hh ht hrate hreg hL =>
      have := multiplicity_le_one hx z
      omega
  · have safe := strict_mass_safe (by decide : 4≤4) hx
    cases trace with
    | boundedShape z a b hz => exact ((safe.1 z).not_gt hz).elim
    | largeShape z hz =>
      rcases hz with hz | ⟨he,hz⟩
      · exact ((safe.1 z).not_gt hz).elim
      · exact ((safe.2 z he).not_gt hz).elim

/-- A trace agreeing at every rational evaluation would have to
return to the correct chart along a subsequence, even at zero rate. -/
theorem bad_trace_separated_nonneg {h t δ : ℝ} (hh : 0 < h) (ht : 0 ≤ t) (hd : 0 < δ)
    {z : TraceSpace} (hz : z ∈ closure (traceEmbed '' {p ∈ feasible |
      δ ≤ dist (chart p) (h,t,0,0) ∨ p.2.1 < 0})) :
    ∃ r : ℚ, z.2 r ≠ (igDensity h t r : EReal) := by
  by_contra! he
  obtain ⟨v, hv, hl⟩ := mem_closure_iff_seq_limit.mp hz
  choose u hu hu' using hv
  have htrace : Tendsto (traceEmbed ∘ u) atTop (𝓝 z) := by
    simpa only [Function.comp_def, hu'] using hl
  have hr (r : ℚ) : Tendsto (fun n ↦ observationDensity (u n) r) atTop
      (𝓝 (igDensity h t r)) := by
    apply EReal.tendsto_coe.mp
    rw [← he r]
    exact ((continuous_apply r).comp continuous_snd).continuousAt.tendsto.comp htrace
  obtain ⟨φ, _, hlim, hs⟩ := rational_recovery hh ht (fun n ↦ (hu n).1) hr
  obtain ⟨n, hn, hsg⟩ := ((hlim.eventually (Metric.ball_mem_nhds _ hd)).and hs).exists
  exact (hu (φ n)).2.elim (Metric.mem_ball.mp hn).not_ge hsg.not_gt

theorem bad_trace_separated {h t ε : ℝ} (hh : 0 < h) (ht : 0 < t) (hε : 0 < ε)
    {z : TraceSpace}
    (hz : z ∈ closure (traceEmbed '' {p ∈ feasible |
      ε ≤ dist (chart p) (h,t,0,0) ∨ p.2.1 < 0})) :
    ∃ r : ℚ, z.2 r ≠ (igDensity h t r : EReal) :=
  bad_trace_separated_nonneg hh ht.le hε hz

theorem global_chart_exclusion {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {h t ε : ℝ}
    (hh : 0<h) (ht : 0<t) (hε : 0<ε)
    (s : IIDSample P (NIGContinuationIGLaw.law h t)) :
    ∃ δ>0, Excludes P (meanGap s (NIGBoundaryConfinement.boundaryLog (igDensity h t)) none)
      {q : Option Param | ∃ p∈feasible,q=some p ∧
        (ε ≤ dist (chart p) (h,t,0,0) ∨ p.2.1<0)} δ := by
  let A := closure (traceEmbed '' {p ∈ feasible |
      ε ≤ dist (chart p) (h,t,0,0) ∨ p.2.1<0})
  have hA : IsCompact A := isClosed_closure.isCompact
  obtain ⟨δ,hδ,H⟩ := NIGContinuationIGConfinement.ig_exclusion hh ht s hA
    (fun z hz ↦ bad_trace_separated hh ht hε hz)
  refine ⟨δ,hδ,?_⟩
  exact H.mono (fun q ⟨p,hp,hq,hbad⟩ ↦ ⟨p,hp,hq,subset_closure ⟨p,⟨hp,hbad⟩,rfl⟩⟩) le_rfl

/-- Every finite feasible estimator with vanishing average likelihood slack
relative to the true IG face is consistent in the oriented chart. -/
theorem competitive_chart_consistent {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {h t : ℝ}
    (hh : 0<h) (ht : 0<t)
    (s : IIDSample P (NIGContinuationIGLaw.law h t))
    (m : EstimatorSequence Ω Param) {slack : ℕ → Ω → ℝ}
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω∈feasible ∧
      meanGap s (NIGBoundaryConfinement.boundaryLog (igDensity h t)) none
        n ω (some (m.estimate n ω))≤slack n ω)}) atTop (𝓝 0)) :
    Consistent P (fun n ω ↦ chart (m.estimate n ω)) (h,t,0,0) := by
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε hε
  obtain ⟨δ,hδ,G,hG,hE⟩ := global_chart_exclusion hh ht hε s
  have hs' := tendstoInMeasure_iff_dist.mp hs δ hδ
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using (hG.add hs').add hm)
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  refine Eventually.of_forall fun n ↦ (measure_mono (t := ((G n)ᶜ ∪
    {ω | δ ≤ dist (slack n ω) 0}) ∪ {ω | ¬ (m.estimate n ω∈feasible ∧
      meanGap s (NIGBoundaryConfinement.boundaryLog (igDensity h t)) none
        n ω (some (m.estimate n ω))≤slack n ω)}) ?_).trans
        ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _))
  intro ω hw
  by_contra hn
  simp only [mem_union,mem_compl_iff,mem_ofPred_eq,not_or,not_not,not_le] at hn
  obtain ⟨⟨hg,hsl⟩,hd,hcomp⟩ := hn
  have hsl' : slack n ω<δ :=
    (le_abs_self _).trans_lt (by simpa [Real.dist_eq] using hsl)
  exact (not_lt_of_ge (hcomp.trans hsl'.le))
    (hE n ω hg _ ⟨m.estimate n ω,hd,rfl,Or.inl hw⟩)

/-- The true face log likelihood is approachable by feasible finite
parameters on every sample lying in the true support. -/
theorem finite_max_dominates_face {n : ℕ} {h t : ℝ} (hh : 0<h) (ht : 0<t)
    (x : Fin n → ℝ) (hx : ∀ i,0<x i) {p : Param}
    (hm : IsMaxOn (fun q ↦ ∑ i, nigLog (x i) q) feasible p) :
    (∑ i,log (igDensity h t (x i)))≤∑ i,nigLog (x i) p := by
  let q (a : ℝ) : Param := (a,a-t,sqrt (h/a),0)
  have hlim : Tendsto (fun a : ℝ ↦ ∑ i,nigLog (x i) (q a)) atTop
      (𝓝 (∑ i,log (igDensity h t (x i)))) := by
    apply tendsto_finsetSum
    intro i _
    have H := (ig_face_path hh ht (x i)).2
    have H' := (Real.continuousAt_log ((side_pos_iff hh).mpr (hx i)).ne').tendsto.comp H
    simpa [nigLog,observationDensity,q,Function.comp_def] using H'
  apply le_of_tendsto hlim
  filter_upwards [(ig_face_path hh ht 0).1] with a ha
  exact hm (show q a∈feasible from ha)

theorem finite_mle_consistent {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {h t : ℝ}
    (hh : 0<h) (ht : 0<t)
    (s : IIDSample P (NIGContinuationIGLaw.law h t))
    (m : EstimatorSequence Ω Param)
    (hm : MaximizesInProbability s nigLog feasible m) :
    Consistent P (fun n ω ↦ chart (m.estimate n ω)) (h,t,0,0) := by
  have hpos : ∀ᵐ ω ∂P, ∀ i,0<s.obs i ω := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (show Measurable (fun x : ℝ ↦ 0<x) by fun_prop)).mpr
      (NIGContinuationIGLaw.positive_side hh ht)
  have hnull : P {ω | ¬ ∀ i,0<s.obs i ω}=0 := ae_iff.mp hpos
  apply competitive_chart_consistent hh ht s m (slack:=fun _ _ ↦ 0)
  · rw [tendstoInMeasure_iff_dist]
    intro ε hε
    have he : ¬ ε≤0 := not_le_of_gt hε
    simp [he]
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ ?_
  have H := measure_union_le (μ:=P)
    {ω | ¬(m.estimate n ω∈feasible ∧
          IsMaxOn (sampleLogLikelihood s nigLog n ω) feasible (m.estimate n ω))}
    {ω | ¬ ∀ i,0<s.obs i ω}
  rw [hnull,add_zero] at H
  apply le_trans (measure_mono ?_) H
  intro ω hw
  by_contra hb
  have hgood : m.estimate n ω∈feasible ∧
    IsMaxOn (sampleLogLikelihood s nigLog n ω) feasible (m.estimate n ω) := by
    by_contra hn
    exact hb (Or.inl hn)
  have hp : ∀ i,0<s.obs i ω := by
    by_contra hn
    exact hb (Or.inr hn)
  apply hw
  refine ⟨hgood.1,?_⟩
  have hmax : IsMaxOn (fun q ↦ ∑ i : Fin n,nigLog (s.obs i ω) q) feasible (m.estimate n ω) := by
    intro q hq
    have H := hgood.2 hq
    change sampleLogLikelihood s nigLog n ω q ≤ sampleLogLikelihood s nigLog n ω (m.estimate n ω) at H
    change (∑ i : Fin n,nigLog (s.obs i ω) q) ≤ ∑ i : Fin n,nigLog (s.obs i ω) (m.estimate n ω)
    rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ nigLog (s.obs i ω) q),
      Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ nigLog (s.obs i ω) (m.estimate n ω))]
    exact H
  have H := finite_max_dominates_face hh ht (fun i : Fin n ↦ s.obs i ω) (fun i ↦ hp i) hmax
  unfold meanGap empiricalMean
  simp only [NIGBoundaryConfinement.boundaryLog,smul_eq_mul,←Fin.sum_univ_eq_sum_range]
  exact sub_nonpos.mpr (mul_le_mul_of_nonneg_left H (inv_nonneg.mpr (Nat.cast_nonneg _)))

#print axioms finite_mle_consistent
#print axioms finite_max_dominates_face
#print axioms competitive_chart_consistent
#print axioms global_chart_exclusion
#print axioms rational_recovery
end Asymptotics.NIGSecondIGTrace
