module
public import Asymptotics.Families.SgedFixedShapeTail
public import Asymptotics.Families.SgedFixedShapeConsistency
public import Asymptotics.Held.C1
import all Asymptotics.Chaining.Shell
set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real Asymptotics.Chaining
open scoped ENNReal NNReal Matrix
namespace Asymptotics.SgedSubunit
open SgedKernel (Parameter width law logDensity)
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3)

noncomputable def fixedRateChart (p : Parameter) (u : V) : Parameter :=
  (p.1,u 0,p.2.2.1*(u 1)^(-1/p.1),p.2.2.2*(u 2)^(-1/p.1))
noncomputable def fixedRateReport (p q : Parameter) : V :=
  WithLp.toLp 2 ![q.2.1,(p.2.2.1/q.2.2.1)^p.1,(p.2.2.2/q.2.2.2)^p.1]

theorem fixedTruth_mem (p : Parameter) : fixedTruth p∈fixedRateDomain :=
  ⟨by change (0:ℝ)<1;norm_num,by change (0:ℝ)<1;norm_num⟩

theorem fixedRateChart_mem {p : Parameter} (hp : p∈domain) {u : V} (hu : u∈fixedRateDomain) :
    fixedRateChart p u∈fixedDomain p.1 :=
  ⟨⟨hp.1,mul_pos hp.2.1 (rpow_pos_of_pos hu.1 _),mul_pos hp.2.2 (rpow_pos_of_pos hu.2 _)⟩,rfl⟩

theorem fixedRateChart_truth (p : Parameter) : fixedRateChart p (fixedTruth p)=p := by
  simp [fixedRateChart,fixedTruth]

theorem relative_width_inverse {v w a : ℝ} (hv : 0<v) (hw : 0<w) (ha : 0<a) :
    (w/(w*a^(-1/v)))^v=a := by
  rw [show w/(w*a^(-1/v))=(a^(-1/v))⁻¹ by field_simp [hw.ne',(rpow_pos_of_pos ha _).ne'],
    ← rpow_neg ha.le,← rpow_mul ha.le,show -(-1/v)*v=1 by field_simp [hv.ne'],rpow_one]

theorem fixedRateReport_chart {p : Parameter} (hp : p∈domain) {u : V} (hu : u∈fixedRateDomain) :
    fixedRateReport p (fixedRateChart p u)=u := by
  ext i
  fin_cases i
  · rfl
  · exact relative_width_inverse hp.1 hp.2.1 hu.1
  · exact relative_width_inverse hp.1 hp.2.2 hu.2

theorem fixedRateChart_report {p q : Parameter} (hp : p∈domain) (hq : q∈fixedDomain p.1) :
    fixedRateChart p (fixedRateReport p q)=q := by
  have he (w b : ℝ) (hw : 0<w) (hb : 0<b) : w*((w/b)^p.1)^(-1/p.1)=b := by
    rw [← rpow_mul (div_nonneg hw.le hb.le),show p.1*(-1/p.1)= -1 by field_simp [hp.1.ne'],rpow_neg_one]
    field_simp [hw.ne',hb.ne']
  exact Prod.ext hq.2.symm (Prod.ext rfl (Prod.ext (he _ _ hp.2.1 hq.1.2.1) (he _ _ hp.2.2 hq.1.2.2)))

theorem fixedRateReport_mem {p q : Parameter} (hp : p∈domain) (hq : q∈fixedDomain p.1) :
    fixedRateReport p q∈fixedRateDomain :=
  ⟨rpow_pos_of_pos (div_pos hp.2.1 hq.1.2.1) _,rpow_pos_of_pos (div_pos hp.2.2 hq.1.2.2) _⟩

theorem fixedRateChart_measurable (p : Parameter) : Measurable (fixedRateChart p) := by
  unfold fixedRateChart
  fun_prop

theorem fixedRateReport_continuousAt {p : Parameter} (hp : p∈domain) :
    ContinuousAt (fixedRateReport p) p := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).continuousAt.comp
  apply continuousAt_pi.mpr
  intro i
  fin_cases i
  · exact (continuous_fst.comp continuous_snd).continuousAt
  · have hc : ContinuousAt (fun q : Parameter ↦ q.2.2.1) p :=
      (continuous_fst.comp (continuous_snd.comp continuous_snd)).continuousAt
    exact (continuousAt_const.div hc hp.2.1.ne').rpow_const (Or.inr hp.1.le)
  · have hc : ContinuousAt (fun q : Parameter ↦ q.2.2.2) p :=
      (continuous_snd.comp (continuous_snd.comp continuous_snd)).continuousAt
    exact (continuousAt_const.div hc hp.2.2.ne').rpow_const (Or.inr hp.1.le)

theorem relative_power {v w a x : ℝ} (hv : 0<v) (hw : 0<w) (ha : 0<a) (hx : 0≤x) :
    (x/(w*a^(-1/v)))^v=a*(x/w)^v := by
  rw [show x/(w*a^(-1/v))=(x/w)*(a^(-1/v))⁻¹ by ring,
    mul_rpow (div_nonneg hx hw.le) (inv_nonneg.mpr (rpow_nonneg ha.le _)),
    ← rpow_neg ha.le,← rpow_mul ha.le,show -(-1/v)*v=1 by field_simp [hv.ne'],rpow_one]
  ring

theorem fixedCriterion_eq {p : Parameter} (hp : p∈domain) {u : V} (hu : u∈fixedRateDomain) (x : ℝ) :
    fixedCriterion p x u=logDensity x (fixedRateChart p u) := by
  unfold fixedCriterion fixedNormalizer halfCriterion
  rw [halfLoss_max (shift_mem hp (u 0)),halfLoss_max (shift_mem hp (u 0))]
  unfold logDensity SgedKernel.loss SgedKernel.width fixedRateChart
  simp only [ite_true,Bool.false_eq_true,ite_false,shift]
  rw [relative_power hp.1 hp.2.1 hu.1 (le_max_right _ _),relative_power hp.1 hp.2.2 hu.2 (le_max_right _ _)]
  unfold fixedWidth
  ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem fixed_rate_consistent {p : Parameter} (hp : p∈domain) (sample : IIDSample P (law p))
    {D : Set V} (hD : D⊆fixedRateDomain) (htruth : fixedTruth p∈D)
    (m : EstimatorSequence Ω V) (hm : MaximizesInProbability sample (fixedCriterion p) D m) :
    Consistent P m.estimate (fixedTruth p) := by
  let mq : EstimatorSequence Ω Parameter := ⟨fun n ↦ fixedRateChart p ∘ m.estimate n,
    fun n ↦ (fixedRateChart_measurable p).comp (m.measurable_estimate n)⟩
  let A := fixedRateChart p '' D
  have hA : A⊆fixedDomain p.1 := by
    rintro q ⟨u,hu,rfl⟩
    exact fixedRateChart_mem hp (hD hu)
  have hpA : p∈A := ⟨_,htruth,fixedRateChart_truth p⟩
  have hmax : MaximizesInProbability sample logDensity A mq := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hbad hgood
    apply hbad
    refine ⟨⟨_,hgood.1,rfl⟩,?_⟩
    rintro q ⟨u,hu,rfl⟩
    have h := hgood.2 hu
    change sampleLogLikelihood sample (fixedCriterion p) n w u≤
      sampleLogLikelihood sample (fixedCriterion p) n w (m.estimate n w) at h
    have he (v : V) (hv : v∈D) :
        sampleLogLikelihood sample (fixedCriterion p) n w v =
        sampleLogLikelihood sample logDensity n w (fixedRateChart p v) :=
      Finset.sum_congr rfl fun i _ ↦ fixedCriterion_eq hp (hD hv) _
    rw [he _ hu,he _ hgood.1] at h
    exact h
  have hc := fixed_consistent hp sample hA hpA mq hmax
  have hr := consistent_map hc (fixedRateReport_continuousAt hp)
  have ht := fixedRateReport_chart hp (fixedTruth_mem p)
  rw [fixedRateChart_truth] at ht
  have hbad : Tendsto (fun n ↦ P {w | m.estimate n w∉D}) atTop (𝓝 0) :=
    tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
      (Eventually.of_forall fun n ↦ measure_mono (by intro w hw hfit;exact hw hfit.1))
  rw [tendstoInMeasure_iff_dist] at hr
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε hε
  have h := (hr ε hε).add hbad
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (by simpa using h)
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply (measure_mono (s := {w | ε≤dist (m.estimate n w) (fixedTruth p)})
    (t := {w | ε≤dist (fixedRateReport p (mq.estimate n w)) (fixedRateReport p p)}∪
      {w | m.estimate n w∉D}) ?_).trans (measure_union_le _ _)
  intro w hw
  by_cases hfit : m.estimate n w∈D
  · left
    change ε≤dist (fixedRateReport p (fixedRateChart p (m.estimate n w))) (fixedRateReport p p)
    rwa [fixedRateReport_chart hp (hD hfit),ht]
  · exact Or.inr hfit

def fixedPoint (p : Parameter) : InteriorPoint V :=
  ⟨fixedRateDomain,(isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1)).inter
    (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 2)),fixedTruth p,fixedTruth_mem p⟩

theorem fixed_shell_witness_with_tail {p : Parameter} (hp : p∈domain) (hv : 1/2<p.1) (hv1 : p.1≤1)
    (sample : IIDSample P (law p)) :
    ∃ H : PeelingLocalLikelihood (law p) (fixedPoint p) (fixedCriterion p) (fixedScore p)
      (Held.matrixEquiv (fixedInformation_posDef hp hv)), PeelingBound sample H ∧
      ∃ L : ℝ → ℝ≥0, (∃ M : ℝ≥0, ∀ r, 0 < r → r ≤ H.radius → L r ≤ M) ∧
        ShellTailBound 2 sample (fixedCriterion p) (fixedScore p) (fixedPoint p).truth H.radius L := by
  let := probability hp
  let J := Held.matrixEquiv (fixedInformation_posDef hp hv)
  have hJ : (J : V →L[ℝ] V)=op (fixedInformation p) := Held.matrixEquiv_operator _
  obtain ⟨ρ,hρ,hρ1,L,hL,hLv,C,hC,hTail⟩ := fixed_shell_tail hp hv hv1 sample
  have hball : Metric.closedBall (fixedTruth p) ρ⊆fixedRateDomain := by
    intro u hu
    have hn := Metric.mem_closedBall.mp hu
    rw [dist_eq_norm] at hn
    have h1 := (PiLp.norm_apply_le (u-fixedTruth p) 1).trans (hn.trans hρ1)
    have h2 := (PiLp.norm_apply_le (u-fixedTruth p) 2).trans (hn.trans hρ1)
    rw [Real.norm_eq_abs,PiLp.sub_apply,show fixedTruth p 1=(1:ℝ) from rfl] at h1
    rw [Real.norm_eq_abs,PiLp.sub_apply,show fixedTruth p 2=(1:ℝ) from rfl] at h2
    exact ⟨by linarith [(abs_le.mp h1).1],by linarith [(abs_le.mp h2).1]⟩
  have hLp : MemLp (fixedScore p) 2 (law p) := memLp_piLp_iff.mpr (fixedScore_coord_memLp hp hv)
  have hsym (x y : V) : ⟪J x,y⟫=⟪J y,x⟫ := by
    change ⟪(J : V →L[ℝ] V) x,y⟫=⟪(J : V →L[ℝ] V) y,x⟫
    rw [hJ]
    exact (information_inner_comm (fixedInformation_posDef hp hv).isHermitian x y).trans (real_inner_comm _ _)
  have hpos (x : V) (hx : x≠0) : 0<⟪J x,x⟫ := by
    have hne : x.ofLp≠0 := fun h ↦ hx (by simpa using congrArg (WithLp.toLp 2) h)
    have hh := (fixedInformation_posDef hp hv).dotProduct_mulVec_pos hne
    change 0<⟪(J : V →L[ℝ] V) x,x⟫
    rw [hJ,real_inner_comm,Matrix.inner_toEuclideanCLM]
    exact hh
  let H : PeelingLocalLikelihood (law p) (fixedPoint p) (fixedCriterion p) (fixedScore p) J :=
    ⟨ρ,hρ,hball,fixedScore_measurable p,hLp,fixedScore_projection_mean hp hv,
      by intro ε hε
         obtain ⟨δ,hδ,hh⟩ := fixed_mean_expansion hp hv hv1 ε hε
         refine ⟨δ,hδ,fun h hr hd ↦ ?_⟩
         change |(∫ x,shellResidual (fixedCriterion p) (fixedScore p) (fixedTruth p) h x ∂law p)+
            ⟪(J : V →L[ℝ] V) h,h⟫/2|≤_
         rw [hJ]
         exact hh h (hr.trans hρ1) hd,hsym,hpos⟩
  exact ⟨H,H.peelingBound_of_tail (k := 2) (L := L) ⟨C,hC,hTail⟩ two_ne_zero hLv,
    L,hL,C,hC,hTail⟩

theorem fixed_shell_witness {p : Parameter} (hp : p∈domain) (hv : 1/2<p.1) (hv1 : p.1≤1)
    (sample : IIDSample P (law p)) :
    ∃ H : PeelingLocalLikelihood (law p) (fixedPoint p) (fixedCriterion p) (fixedScore p)
      (Held.matrixEquiv (fixedInformation_posDef hp hv)), PeelingBound sample H := by
  obtain ⟨H, ht, _⟩ := fixed_shell_witness_with_tail hp hv hv1 sample
  exact ⟨H, ht⟩

theorem fixed_rate_mle_limit {p : Parameter} (hp : p∈domain) (hv : 1/2<p.1) (hv1 : p.1≤1)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample (fixedCriterion p) fixedRateDomain m) :
    Consistent P m.estimate (fixedTruth p) ∧ Efficient P m.estimate (fixedTruth p) (fixedInformation p) := by
  let := probability hp
  obtain ⟨H,hTail⟩ := fixed_shell_witness hp hv hv1 sample
  exact (H.efficient_mle_limit sample hTail m _ (fixedScore_moments hp hv) (Held.matrixEquiv_operator _)
    (fixed_rate_consistent hp sample (subset_refl _) (fixedTruth_mem p) m hm) hm).2
end Asymptotics.SgedSubunit
end
