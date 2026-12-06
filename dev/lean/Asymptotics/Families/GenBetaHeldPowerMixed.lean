module

public import Asymptotics.Families.GenBetaConditionalTransfer
public import Asymptotics.Families.NSBetaCriticalFit
public import Asymptotics.Families.NSBetaFractionalFit

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.GenBetaHeldPowerMixed

open GenBetaPowerLocal GenBetaMoving GenBetaConditionalTransfer
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "B" => EuclideanSpace ℝ (Fin 2)
local notation "F" => EuclideanSpace ℝ (Fin k)

noncomputable def betaTruth (p : V) : B := WithLp.toLp 2 ![p 2,p 1]

/-- The powered data chart makes the outward endpoint coordinate a
change of beta width. The original scale ratio is (1+u)^(1/power). -/
noncomputable def threshold (c u : ℝ) := -log (1+u)/c

theorem threshold_transform {c u : ℝ} (hc : 0<c) (hu : 0<1+u) :
    transform c (threshold c u)=-u := by
  unfold transform threshold
  rw [show -(c*(-log (1+u)/c))=log (1+u) by field_simp [hc.ne'],exp_log hu]
  ring

noncomputable def candidate (p : V) (e : Fin k ↪ Fin 2) (n : ℕ) (v : F) : V :=
  let q := NSBetaCriticalJoint.nuisance (betaTruth p) e n v
  WithLp.toLp 2 ![p 0,q 1,q 0]

noncomputable def logLik (p : V) (e : Fin k ↪ Fin 2) (r : ℕ→ℝ)
    (s : IIDSample P (physicalLaw 0 p)) (n : ℕ) (w : Ω) (z : ℝ×F) :=
  ∑ i : Fin n,log (density (threshold (p 0) (z.1/r n)) (candidate p e n z.2) (s.obs i w))

noncomputable def betaContrast (p : V) (e : Fin k ↪ Fin 2) (r : ℕ→ℝ)
    (s : IIDSample P (physicalLaw 0 p)) (hp : p∈positiveDomain) (n : ℕ) (w : Ω) (z : ℝ×F) :=
  let q := NSBetaCriticalJoint.nuisance (betaTruth p) e n z.2
  let d : Fin n→ℝ := fun i ↦ (GenBetaEdge.poweredSample hp s).obs i w
  NSBetaMixedContrast.contrast d (q 0) (q 1) (z.1/r n) 0

def feasible (p : V) (e : Fin k ↪ Fin 2) (r : ℕ→ℝ)
    (s : IIDSample P (physicalLaw 0 p)) (hp : p∈positiveDomain) (n : ℕ) (w : Ω) (z : ℝ×F) : Prop :=
  0<NSBetaCriticalJoint.nuisance (betaTruth p) e n z.2 0 ∧
  0<NSBetaCriticalJoint.nuisance (betaTruth p) e n z.2 1 ∧
  0<1+z.1/r n ∧ ∀ i : Fin n,0<(GenBetaEdge.poweredSample hp s).obs i w+z.1/r n ∧
    (GenBetaEdge.poweredSample hp s).obs i w<1

theorem physical_eq {p : V} (hp : p∈positiveDomain) (e : Fin k ↪ Fin 2) (r : ℕ→ℝ)
    (s : IIDSample P (physicalLaw 0 p)) (n : ℕ) (w : Ω) (z : ℝ×F)
    (h : feasible p e r s hp n w z) :
    logLik p e r s n w z=betaContrast p e r s hp n w z+
      ∑ i : Fin n,(log (p 0)-p 0*s.obs i w) := by
  let q := NSBetaCriticalJoint.nuisance (betaTruth p) e n z.2
  let u := z.1/r n
  let d : Fin n→ℝ := fun i ↦ (GenBetaEdge.poweredSample hp s).obs i w
  have ht (i : Fin n) : threshold (p 0) u<s.obs i w := by
    apply (transform_strictMono hp.1).lt_iff_lt.mp
    rw [threshold_transform hp.1 h.2.2.1]
    have H := (h.2.2.2 i).1
    change 0<d i+u at H
    have hEq : d i=transform (p 0) (s.obs i w) := GenBetaEdge.poweredSample_obs hp s i w
    rw [← hEq]
    linarith
  have he (i : Fin n) : log (density (threshold (p 0) u) (candidate p e n z.2) (s.obs i w)) =
      NSBeta.logDensity (-u) 1 (d i) (WithLp.toLp 2 ![q 0,q 1])+log (p 0)-p 0*s.obs i w := by
    unfold candidate
    dsimp only
    rw [logDensity_transfer hp.1 h.1 h.2.1 (ht i),threshold_transform hp.1 h.2.2.1]
    rw [show d i=transform (p 0) (s.obs i w) from GenBetaEdge.poweredSample_obs hp s i w]
  unfold logLik betaContrast
  change (∑ i : Fin n,log (density (threshold (p 0) u) (candidate p e n z.2) (s.obs i w))) =
    NSBetaMixedContrast.contrast d (q 0) (q 1) u 0+_
  rw [← NSBetaMixedContrast.physical_eq d (q 0) (q 1) u 0 (by simpa using h.2.2.1)
    (fun i ↦ ⟨(h.2.2.2 i).1,by simpa using sub_pos.mpr (h.2.2.2 i).2⟩)]
  simp_rw [he,add_sub_assoc,Finset.sum_add_distrib]
  simp

theorem feasible_open {p : V} (hp : p∈positiveDomain) (e : Fin k ↪ Fin 2) (r : ℕ→ℝ)
    (s : IIDSample P (physicalLaw 0 p)) (n : ℕ) (w : Ω) :
    IsOpen {z | feasible p e r s hp n w z} := by
  have hq : Continuous (fun z : ℝ×F ↦ NSBetaCriticalJoint.nuisance (betaTruth p) e n z.2) := by
    unfold NSBetaCriticalJoint.nuisance; fun_prop
  have h1 : IsOpen {z : ℝ×F | 0<NSBetaCriticalJoint.nuisance (betaTruth p) e n z.2 0} :=
    isOpen_lt continuous_const ((PiLp.continuous_apply 2 _ 0).comp hq)
  have h2 : IsOpen {z : ℝ×F | 0<NSBetaCriticalJoint.nuisance (betaTruth p) e n z.2 1} :=
    isOpen_lt continuous_const ((PiLp.continuous_apply 2 _ 1).comp hq)
  have h3 : IsOpen {z : ℝ×F | 0<1+z.1/r n} := isOpen_lt continuous_const (by fun_prop)
  have h4 (i : Fin n) : IsOpen {z : ℝ×F | 0<(GenBetaEdge.poweredSample hp s).obs i w+z.1/r n ∧
      (GenBetaEdge.poweredSample hp s).obs i w<1} :=
    (isOpen_lt continuous_const (show Continuous (fun z : ℝ×F ↦ (GenBetaEdge.poweredSample hp s).obs i w+z.1/r n) from by fun_prop)).inter (isOpen_const (p:=(GenBetaEdge.poweredSample hp s).obs i w<1))
  have he : {z | feasible p e r s hp n w z}=
      {z : ℝ×F | 0<NSBetaCriticalJoint.nuisance (betaTruth p) e n z.2 0} ∩
      {z : ℝ×F | 0<NSBetaCriticalJoint.nuisance (betaTruth p) e n z.2 1} ∩
      {z : ℝ×F | 0<1+z.1/r n} ∩
      (⋂ i : Fin n,{z : ℝ×F | 0<(GenBetaEdge.poweredSample hp s).obs i w+z.1/r n ∧
      (GenBetaEdge.poweredSample hp s).obs i w<1}) := by
    ext z
    simp [feasible,and_assoc]
  rw [he]
  exact (((h1.inter h2).inter h3).inter (isOpen_iInter_of_finite h4))

theorem local_max_transfer {p : V} (hp : p∈positiveDomain) (e : Fin k ↪ Fin 2) (r : ℕ→ℝ)
    (s : IIDSample P (physicalLaw 0 p)) (n : ℕ) (w : Ω) (z : ℝ×F)
    (hf : feasible p e r s hp n w z) (hmax : IsLocalMax (betaContrast p e r s hp n w) z) :
    IsLocalMax (logLik p e r s n w) z := by
  have hG := (feasible_open hp e r s n w).mem_nhds (show z∈{z | feasible p e r s hp n w z} from hf)
  filter_upwards [hG,hmax] with y hy h
  rw [physical_eq hp e r s n w y hy,physical_eq hp e r s n w z hf]
  exact add_le_add h le_rfl


theorem transfer_prob {p : V} (hp : p∈positiveDomain) (e : Fin k ↪ Fin 2) (r : ℕ→ℝ)
    (s : IIDSample P (physicalLaw 0 p)) (m : ℕ→Ω→ℝ×F)
    (hF : Tendsto (fun n ↦ P {w | ¬feasible p e r s hp n w (m n w)}) atTop (𝓝 0))
    (hM : Tendsto (fun n ↦ P {w | ¬IsLocalMax (betaContrast p e r s hp n w) (m n w)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {w | ¬IsLocalMax (logLik p e r s n w) (m n w)}) atTop (𝓝 0) := by
  have H := hF.add hM
  simp only [add_zero] at H
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds H (fun _ ↦ bot_le)
  intro n
  apply le_trans (measure_mono (t:={w | ¬feasible p e r s hp n w (m n w)} ∪
    {w | ¬IsLocalMax (betaContrast p e r s hp n w) (m n w)}) ?_) (measure_union_le _ _)
  intro w hw
  by_contra hh
  exact hw (local_max_transfer hp e r s n w (m n w)
    (not_not.mp fun h ↦ hh (Or.inl h)) (not_not.mp fun h ↦ hh (Or.inr h)))

/-- Critical GenBeta local maximum with held power and arbitrary held
beta-shape slice. The chart's first coordinate is the powered scale
displacement, not the raw scale displacement. -/
theorem critical_fit {p : V} (hp : p∈positiveDomain) (ha : p 2=2)
    (s : IIDSample P (physicalLaw 0 p)) (e : Fin k ↪ Fin 2) :
    ∃ m : ℕ→Ω→ℝ×F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        ((gaussianReal 0 (NSBetaCriticalJoint.coefficient (betaTruth p))⁻¹.toNNReal).prod
          (multivariateGaussian 0 (NSBetaMixedScores.freeInfo (betaTruth p) e)⁻¹)) ∧
      Tendsto (fun n ↦ P {w | ¬IsLocalMax (logLik p e NSBetaCriticalJoint.rate s n w) (m n w)}) atTop (𝓝 0) ∧
      Tendsto (fun n ↦ P {w | ¬feasible p e NSBetaCriticalJoint.rate s hp n w (m n w)}) atTop (𝓝 0) := by
  let bs := GenBetaEdge.poweredSample hp s
  obtain ⟨m,hm,hlim,hmax,hF⟩ := NSBetaCriticalFit.exists_joint_fit (p:=betaTruth p) ha hp.2.1 e bs
  refine ⟨m,hm,hlim,?_,hF⟩
  apply transfer_prob hp e NSBetaCriticalJoint.rate s m hF
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hmax (fun _ ↦ bot_le)
  intro n
  apply measure_mono
  intro w hw hm'
  apply hw
  change IsLocalMax (NSBetaCriticalJoint.jointContrast (betaTruth p) e bs n w) (m n w) at hm'
  filter_upwards [hm'] with z hz
  unfold NSBetaCriticalJoint.jointContrast at hz
  unfold betaContrast
  dsimp only
  exact (sub_le_sub_iff_right _).mp hz

/-- Fractional GenBeta local maximum with held power and arbitrary held
beta-shape slice. The Poisson crossing limit is in the powered-scale
chart, with a root-n independent nuisance block. -/
theorem fractional_fit {p : V} (hp : p∈positiveDomain) (ha : 1<p 2) (ha2 : p 2<2)
    (s : IIDSample P (physicalLaw 0 p)) (e : Fin k ↪ Fin 2) :
    let := Endpoint.poissonLaw_probability (p 2)
    let L := (Endpoint.poissonLaw (p 2)).map (Endpoint.poissonRoot (p 2))
    let r := NSBetaFractionalClearance.rate (p 2) (p 1)
    ∃ m : ℕ→Ω→ℝ×F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        (L.prod (multivariateGaussian 0 (NSBetaMixedScores.freeInfo (betaTruth p) e)⁻¹)) ∧
      Tendsto (fun n ↦ P {w | ¬IsLocalMax (logLik p e r s n w) (m n w)}) atTop (𝓝 0) ∧
      Tendsto (fun n ↦ P {w | ¬feasible p e r s hp n w (m n w)}) atTop (𝓝 0) := by
  let bs := GenBetaEdge.poweredSample hp s
  let r := NSBetaFractionalClearance.rate (p 2) (p 1)
  obtain ⟨m,hm,hlim,hmax,hF⟩ := NSBetaFractionalFit.exists_joint_fit (p:=betaTruth p) ha ha2 hp.2.1 bs e
  refine ⟨m,hm,hlim,?_,hF⟩
  apply transfer_prob hp e r s m hF
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hmax (fun _ ↦ bot_le)
  intro n
  apply measure_mono
  intro w hw hm'
  apply hw
  change IsLocalMax (NSBetaFractionalJoint.jointContrast (betaTruth p) e bs n w) (m n w) at hm'
  filter_upwards [hm'] with z hz
  unfold NSBetaFractionalJoint.jointContrast at hz
  unfold betaContrast
  dsimp only
  exact (sub_le_sub_iff_right _).mp hz


/-- Reporting the original scale ratio rather than its held-power
chart preserves the joint limit; the endpoint limit is multiplied by
the reciprocal power. This is a joint delta argument, not a conclusion
from separate marginal limits. -/
theorem reported_scale_delta {c : ℝ} (hc : 0<c)
    (r : ℕ→ℝ) (hr : Tendsto r atTop atTop) {m : ℕ→Ω→ℝ×F}
    {Q : Measure ℝ} [IsProbabilityMeasure Q] {R : Measure F} [IsProbabilityMeasure R]
    (hlim : TendstoInDistribution m atTop id (fun _ ↦ P) (Q.prod R)) :
    TendstoInDistribution (fun n w ↦ (r n*((1+(m n w).1/r n)^c⁻¹-1),(m n w).2))
      atTop (Prod.map (fun x ↦ c⁻¹*x) id) (fun _ ↦ P) (Q.prod R) := by
  let φ (u : ℝ) := (1+u)^c⁻¹
  let T : ℝ×F→ℝ×F := Prod.map (fun x ↦ c⁻¹*x) id
  have hφ : HasDerivAt φ c⁻¹ 0 := by
    have hg := Real.hasDerivAt_rpow_const (p:=c⁻¹) (x:=1+(0:ℝ)) (Or.inl (by norm_num))
    simpa [φ, Function.comp_def] using hg.comp 0 (show HasDerivAt (fun u : ℝ ↦ 1+u) 1 0 by simpa using (hasDerivAt_id (0:ℝ)).const_add 1)
  have hT : Continuous T := (continuous_const.mul continuous_id : Continuous (fun x : ℝ ↦ c⁻¹*x)).prodMap continuous_id
  have H := hlim.continuous_comp hT
  have hmeas : ∀ n,AEMeasurable (fun w ↦ (r n*(φ ((m n w).1/r n)-1),(m n w).2)) P := by
    intro n
    have hφm : Measurable φ := by unfold φ; fun_prop
    exact ((hφm.comp_aemeasurable ((hlim.forall_aemeasurable n).fst.div_const _)).sub_const 1 |>.const_mul _).prodMk
      (hlim.forall_aemeasurable n).snd
  apply limit_of_sub_tendstoInMeasure H hmeas
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  rw [tendsto_order]
  refine ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨M,hM,hTail⟩ := boundedInProbability_of_limit hlim η hη
  have hε' : 0<ε/(M+1) := by positivity
  obtain ⟨δ,hδ,hD⟩ := Metric.mem_nhds_iff.mp ((Asymptotics.isLittleO_iff.mp hφ.hasFDerivAt.isLittleO) hε')
  filter_upwards [hTail,hr.eventually (eventually_gt_atTop (M/δ+1))] with n hn hrn
  have hr0 : 0<r n := by linarith [div_nonneg hM hδ.le]
  apply (measure_mono ?_).trans_lt hn
  intro w hw
  change M<‖m n w‖
  by_contra! h
  have hB : |(m n w).1|≤M := (le_max_left _ _).trans (by simpa [Prod.norm_def,Real.norm_eq_abs] using h)
  have hu : |(m n w).1/r n|<δ := by
    rw [abs_div,abs_of_pos hr0]
    apply (div_lt_iff₀ hr0).mpr
    have H := (div_lt_iff₀ hδ).mp (show M/δ<r n by linarith)
    linarith
  have hE := hD (show (m n w).1/r n∈Metric.ball 0 δ from by simpa only [Metric.mem_ball,Real.dist_eq,sub_zero] using hu)
  change ‖φ ((m n w).1/r n)-φ 0-(ContinuousLinearMap.toSpanSingleton ℝ c⁻¹) ((m n w).1/r n-0)‖≤
    (ε/(M+1))*‖(m n w).1/r n-0‖ at hE
  rw [ContinuousLinearMap.toSpanSingleton_apply,sub_zero,smul_eq_mul,show φ 0=1 by simp [φ]] at hE
  change ε≤‖(r n*(φ ((m n w).1/r n)-1),(m n w).2)-T (m n w)-0‖ at hw
  rw [sub_zero,Prod.norm_def,Prod.fst_sub,Prod.snd_sub] at hw
  change ε≤max ‖r n*(φ ((m n w).1/r n)-1)-c⁻¹*(m n w).1‖ ‖(m n w).2-(m n w).2‖ at hw
  simp only [sub_self,norm_zero,max_eq_left (norm_nonneg _)] at hw
  have he : r n*(φ ((m n w).1/r n)-1)-c⁻¹*(m n w).1 =
      r n*(φ ((m n w).1/r n)-1-((m n w).1/r n)*c⁻¹) := by field_simp [hr0.ne']
  rw [he,norm_mul,Real.norm_of_nonneg hr0.le] at hw
  have hbound := mul_le_mul_of_nonneg_left hE hr0.le
  simp only [Real.norm_eq_abs,abs_div,abs_of_pos hr0] at hbound
  have heq : r n*(ε/(M+1)*(|(m n w).1|/r n))=(ε/(M+1)) * |(m n w).1| := by field_simp [hr0.ne']
  rw [heq] at hbound
  have hK := mul_le_mul_of_nonneg_left hB hε'.le
  have hlt : ε/(M+1)*M<ε := by
    calc
      _ < ε/(M+1)*(M+1) := mul_lt_mul_of_pos_left (by linarith) hε'
      _ = ε := div_mul_cancel₀ _ (by positivity)
  rw [Real.norm_eq_abs] at hw
  exact hlt.not_ge ((hw.trans hbound).trans hK)

end Asymptotics.GenBetaHeldPowerMixed
