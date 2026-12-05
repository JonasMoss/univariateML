module
public import Asymptotics.Families.SgedFixedPullback
public import Asymptotics.Families.DoubleParetoConsistency
public import Asymptotics.Families.DoubleParetoFreeScale
import Mathlib.Analysis.Calculus.ContDiff.WithLp
set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real
open scoped ENNReal Matrix ContDiff
open MeasureTheory Filter
namespace Asymptotics.DoubleParetoJoint
open SgedSubunit
local notation "V" => EuclideanSpace ℝ (Fin 3)
variable {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

def domain : Set V := {p | 0<p 0 ∧ 0<p 1 ∧ 0<p 2}
theorem domain_open : IsOpen domain := by
  unfold domain
  exact (isOpen_lt continuous_const (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) _)).inter
    ((isOpen_lt continuous_const (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) _)).inter
      (isOpen_lt continuous_const (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) _)))
noncomputable def rates (p : V) : DoubleParetoHeld.Parameter := WithLp.toLp 2 ![p 0,p 1]
noncomputable def kernel (p : V) : SgedKernel.Parameter := (1,0,(p 0)⁻¹,(p 1)⁻¹)
noncomputable def law (p : V) := DoubleParetoHeld.physicalLaw (p 2) (rates p)
noncomputable def criterion (x : ℝ) (p : V) := DoubleParetoHeld.physicalLogDensity (p 2) x (rates p)
theorem kernel_mem {p : V} (hp : p∈domain) : kernel p∈SgedSubunit.domain :=
  ⟨by norm_num [kernel], inv_pos.mpr hp.1,inv_pos.mpr hp.2.1⟩

noncomputable def slice (p : V) (hp : p∈domain) (e : Fin k ↪ Fin 3) (t : F) : InteriorPoint F :=
  Held.point (Held.includeCoordinates e) ⟨domain,domain_open,p,hp⟩ t

noncomputable def toRate (p q : V) : V :=
  WithLp.toLp 2 ![log (q 2/p 2),q 0/p 0,q 1/p 1]
noncomputable def fromRate (p u : V) : V :=
  WithLp.toLp 2 ![p 0*u 1,p 1*u 2,p 2*exp (u 0)]
theorem toRate_truth {p : V} (hp : p∈domain) : toRate p p=fixedTruth (kernel p) := by
  ext i; fin_cases i <;> simp [toRate,fixedTruth,kernel, hp.1.ne',hp.2.1.ne',hp.2.2.ne']
theorem toRate_mem {p q : V} (hp : p∈domain) (hq : q∈domain) : toRate p q∈fixedRateDomain :=
  ⟨div_pos hq.1 hp.1,div_pos hq.2.1 hp.2.1⟩
theorem fromRate_toRate {p q : V} (hp : p∈domain) (hq : q∈domain) : fromRate p (toRate p q)=q := by
  ext i; fin_cases i
  · change p 0*(q 0/p 0)=q 0; field_simp [hp.1.ne']
  · change p 1*(q 1/p 1)=q 1; field_simp [hp.2.1.ne']
  · change p 2*exp (log (q 2/p 2))=q 2
    rw [exp_log (div_pos hq.2.2 hp.2.2)]; field_simp [hp.2.2.ne']
theorem toRate_contDiffAt {p : V} (hp : p∈domain) : ContDiffAt ℝ 2 (toRate p) p := by
  have hc (i : Fin 3) : ContDiff ℝ 2 (fun q : V ↦ q i) := contDiff_piLp_apply 2
  unfold toRate
  apply (PiLp.continuousLinearEquiv 2 ℝ (fun _ : Fin 3 ↦ ℝ)).symm.contDiff.contDiffAt.comp
  apply contDiffAt_pi.mpr
  intro i; fin_cases i
  · change ContDiffAt ℝ 2 (fun q : V ↦ log (q 2/p 2)) p
    exact (show ContDiffAt ℝ 2 (fun q : V ↦ q 2/p 2) p from (hc 2).contDiffAt.div_const _).log (div_ne_zero hp.2.2.ne' hp.2.2.ne')
  · change ContDiffAt ℝ 2 (fun q : V ↦ q 0/p 0) p; exact (hc 0).contDiffAt.div_const _
  · change ContDiffAt ℝ 2 (fun q : V ↦ q 1/p 1) p; exact (hc 1).contDiffAt.div_const _
theorem fromRate_contDiff (p : V) : ContDiff ℝ 2 (fromRate p) := by
  have hc (i : Fin 3) : ContDiff ℝ 2 (fun q : V ↦ q i) := contDiff_piLp_apply 2
  unfold fromRate
  apply (PiLp.continuousLinearEquiv 2 ℝ (fun _ : Fin 3 ↦ ℝ)).symm.contDiff.comp
  apply contDiff_pi.mpr
  intro i; fin_cases i
  · change ContDiff ℝ 2 (fun u : V ↦ p 0*u 1); exact contDiff_const.mul (hc 1)
  · change ContDiff ℝ 2 (fun u : V ↦ p 1*u 2); exact contDiff_const.mul (hc 2)
  · change ContDiff ℝ 2 (fun u : V ↦ p 2*exp (u 0)); exact contDiff_const.mul (hc 0).exp

theorem criterion_eq {p q : V} (hp : p∈domain) (hq : q∈domain) {x : ℝ} (hx : 0<x) :
    fixedCriterion (kernel p) (log (x/p 2)) (toRate p q)=criterion x q+log x := by
  rw [fixedCriterion_eq (kernel_mem hp) (toRate_mem hp hq)]
  have h : fixedRateChart (kernel p) (toRate p q)=DoubleParetoMoving.chart (q 0,q 1,log (q 2/p 2)) := by
    unfold fixedRateChart kernel toRate DoubleParetoMoving.chart
    change (1,log (q 2/p 2),(p 0)⁻¹*(q 0/p 0)^(-1/1:ℝ),(p 1)⁻¹*(q 1/p 1)^(-1/1:ℝ))=_
    norm_num [rpow_neg_one]
    constructor <;> field_simp [hp.1.ne',hp.2.1.ne',hq.1.ne',hq.2.1.ne']
  rw [h,← DoubleParetoMoving.logDensity_eq (show (q 0,q 1,log (q 2/p 2))∈DoubleParetoMoving.domain from ⟨hq.1,hq.2.1⟩)]
  unfold DoubleParetoMoving.logDensity criterion DoubleParetoHeld.physicalLogDensity
  rw [sub_add_cancel]
  change DoubleParetoHeld.logDensity (log (x/p 2)-log (q 2/p 2)) (rates q)=_
  rw [log_div hx.ne' hp.2.2.ne',log_div hq.2.2.ne' hp.2.2.ne',log_div hx.ne' hq.2.2.ne']
  congr 1; ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem held_mle_limit {p : V} (hp : p∈domain) (e : Fin k ↪ Fin 3) (t : F)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability sample (fun x z ↦ criterion x (Held.chart (Held.includeCoordinates e) p t z))
      (slice p hp e t).domain m) :
    Consistent P m.estimate t ∧ Efficient P m.estimate t
      (Held.information (fderiv ℝ (toRate p ∘ Held.chart (Held.includeCoordinates e) p t) t)
        (explicitInformation (kernel p))) := by
  let θ := slice p hp e t
  let B := Held.includeCoordinates e
  let f := toRate p ∘ Held.chart B p t
  let g := fun u ↦ t+B.adjoint (fromRate p u-p)
  have ht0 : Held.chart B p t t=p := by simp [Held.chart]
  have ht : f t=fixedTruth (kernel p) := by rw [show f t=toRate p (Held.chart B p t t) from rfl,ht0,toRate_truth hp]
  have hdom (z : F) (hz : z∈θ.domain) : f z∈fixedRateDomain := toRate_mem hp hz
  have hg (z : F) (hz : z∈θ.domain) : g (f z)=z := by
    dsimp [g,f,Function.comp_def]
    rw [fromRate_toRate hp (show Held.chart B p t z∈domain from hz)]
    rw [show Held.chart B p t z-p=B (z-t) by simp [Held.chart]]
    ext i
    rw [PiLp.add_apply,Held.includeCoordinates_adjoint_apply,Held.includeCoordinates_free,PiLp.sub_apply]
    ring
  have hf : Measurable f := by unfold f toRate Held.chart; fun_prop
  have hgc : ContDiffAt ℝ 2 g (fixedTruth (kernel p)) := by
    unfold g
    exact contDiffAt_const.add (B.adjoint.contDiff.contDiffAt.comp _ ((fromRate_contDiff p).contDiffAt.sub contDiffAt_const))
  have hfc : ContDiffAt ℝ 2 f t := by
    have h : ContDiffAt ℝ 2 (toRate p) (Held.chart B p t t) := by rw [ht0]; exact toRate_contDiffAt hp
    exact h.comp t (by unfold Held.chart;fun_prop)
  have hd := (hfc.differentiableAt (by norm_num : (2:ℕ∞ω)≠0)).hasFDerivAt
  have hA : Function.Injective (fderiv ℝ f t) := by
    have hgd : DifferentiableAt ℝ g (f t) := by rw [ht]; exact hgc.differentiableAt (by norm_num)
    have he : g ∘ f=ᶠ[𝓝 t] id := by
      filter_upwards [θ.isOpen_domain.mem_nhds θ.truth_mem] with z hz
      exact hg z hz
    have h := ((hgd.hasFDerivAt.comp t hd).congr_of_eventuallyEq he.symm).unique (hasFDerivAt_id t)
    intro x y hxy
    have hh := congrArg (fun L : F →L[ℝ] F ↦ L x-L y) h
    simp [hxy] at hh
    exact sub_eq_zero.mp hh.symm
  let s0 := DoubleParetoHeld.encodeSample hp.2.2 sample
  have he : DoubleParetoHeld.model.law (rates p)=SgedKernel.law (kernel p) := by
    change _ = SgedKernel.law (DoubleParetoMoving.chart (p 0,p 1,0))
    rw [← DoubleParetoMoving.law_eq (show (p 0,p 1,0)∈DoubleParetoMoving.domain from ⟨hp.1,hp.2.1⟩)]
    rw [DoubleParetoHeld.law_density]
    simp [DoubleParetoMoving.law,DoubleParetoMoving.logDensity,DoubleParetoMoving.rates,rates,sub_zero]
  let s : IIDSample P (SgedKernel.law (kernel p)) := ⟨s0.obs,s0.independent,fun i ↦ he ▸ s0.law i⟩
  have hsupp : Filter.Eventually (fun w ↦ ∀ i, 0<sample.obs i w) (MeasureTheory.ae P) := by
    apply ae_all_iff.mpr
    intro i
    apply ((sample.law i).ae_iff (p := fun x ↦ 0<x) (by fun_prop)).mpr
    unfold law DoubleParetoHeld.physicalLaw
    rw [ae_map_iff (by fun_prop : Measurable (fun y : ℝ ↦ p 2*exp y)).aemeasurable measurableSet_Ioi]
    exact ae_of_all _ fun y ↦ mul_pos hp.2.2 (exp_pos y)
  have hfit : MaximizesInProbability s (fun x z ↦ fixedCriterion (kernel p) x (f z)) θ.domain m := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono_ae
    filter_upwards [hsupp] with w hw
    intro hbad hgood
    apply hbad
    refine ⟨hgood.1,?_⟩
    intro z hz
    have hEq (u : F) (hu : u∈θ.domain) :
        sampleLogLikelihood s (fun x z ↦ fixedCriterion (kernel p) x (f z)) n w u =
        sampleLogLikelihood sample (fun x z ↦ criterion x (Held.chart B p t z)) n w u+
          ∑ i ∈ Finset.range n, log (sample.obs i w) := by
      unfold sampleLogLikelihood
      rw [← Finset.sum_add_distrib]
      exact Finset.sum_congr rfl fun i _ ↦ criterion_eq hp hu (hw i)
    change sampleLogLikelihood s _ n w z≤sampleLogLikelihood s _ n w (m.estimate n w)
    rw [hEq z hz,hEq _ hgood.1]
    exact add_le_add_left (hgood.2 hz) _
  have hv : 1/2<(kernel p).1 := by norm_num [kernel]
  have hv1 : (kernel p).1≤1 := le_rfl
  have h := fixed_pullback_mle_limit (kernel_mem hp) hv hv1 s θ f g _ hf hdom ht hg hgc.continuousAt hd hA m hfit
  rw [fixedInformation_explicit (kernel_mem hp) hv] at h
  exact h
end Asymptotics.DoubleParetoJoint
end
