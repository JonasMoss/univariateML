module

public import Asymptotics.Families.GenBetaMovingLimit
public import Asymptotics.Families.NSBetaHeld
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.MeasureTheory.Function.JacobianOneDim

set_option linter.style.header false
set_option linter.unusedSectionVars false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real Matrix RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.NSBetaOneEdge

open GenBetaMoving
local notation "V" => GenBetaPowerLocal.V
local notation "W" => EuclideanSpace ℝ (Fin 4)

/-- Fix the lower endpoint and estimate the upper one, or reflect with
the upper endpoint fixed. The two beta shape coordinates are swapped
in the reflected chart, but the power is always held at one. -/
noncomputable def datum (h t y : ℝ) (reflect : Bool) : ℝ :=
  if reflect then h-exp (-(t+exp y)) else h+exp (-(t+exp y))

noncomputable def physicalEndpoint (h t : ℝ) (reflect : Bool) : ℝ :=
  if reflect then h-exp (-t) else h+exp (-t)

noncomputable def dossierLog (h t y : ℝ) (reflect : Bool) (z : W) : EReal :=
  if exp (-(t+exp y))<exp (-(z 0)) then
    if reflect then
      (UnivariateML.NonstandardBeta.logLik (fun _ : Fin 1 ↦ datum h t y reflect)
        (physicalEndpoint h (z 0) reflect) h (z 3,z 2):EReal)
    else
      (UnivariateML.NonstandardBeta.logLik (fun _ : Fin 1 ↦ datum h t y reflect)
        h (physicalEndpoint h (z 0) reflect) (z 2,z 3):EReal)
  else ⊥

theorem logBeta_swap {a b : ℝ} (ha : 0<a) (hb : 0<b) :
    UnivariateML.Beta.logBeta (a,b)=UnivariateML.Beta.logBeta (b,a) := by
  rw [BetaPrime.logBeta_eq ha hb,BetaPrime.logBeta_eq hb ha]
  rw [add_comm a b]
  ring

theorem dossier_eq_genbeta (h t y : ℝ) (reflect : Bool) (z : W)
    (hp : z 1=1) (ha : 0<z 2) (hb : 0<z 3) :
    dossierLog h t y reflect z=GenBetaMoving.dossierLog t y z := by
  unfold dossierLog GenBetaMoving.dossierLog
  by_cases hx : exp (-(t+exp y))<exp (-(z 0))
  · rw [ite_eq_left hx,ite_eq_left hx]
    let d := exp (-(t+exp y))
    let b := exp (-(z 0))
    have hd : 0<d := exp_pos _
    have hb' : 0<b := exp_pos _
    have hdb : d<b := hx
    have hlog : log (d/b)=log d-log b := log_div hd.ne' hb'.ne'
    have hgap : (b-d)/b=1-d/b := by field_simp [hb'.ne'] <;> ring
    have hwidth : (h+b)-h=b := by ring
    have hwidth' : h-(h-b)=b := by ring
    have hdist : (h+d)-h=d := by ring
    have hdist' : h-(h-d)=d := by ring
    have hgap1 : (h+b)-(h+d)=b-d := by ring
    have hgap2 : (h-d)-(h-b)=b-d := by ring
    cases reflect
    · simp only [datum,physicalEndpoint,Bool.false_eq_true,ite_false,
        UnivariateML.NonstandardBeta.logLik,Fin.sum_univ_one,
        UnivariateML.Endpoint2GeneralizedBeta.logLik,UnivariateML.Endpoint2GeneralizedBeta.unitData,
        hp,Real.rpow_one,Real.log_one,sub_zero]
      apply EReal.coe_eq_coe_iff.mpr
      change ((z 2-1)*log (((h+d)-h)/((h+b)-h))+
        (z 3-1)*log (((h+b)-(h+d))/((h+b)-h))-
        UnivariateML.Beta.logBeta (z 2,z 3)-log ((h+b)-h):ℝ) =
        0-log d-UnivariateML.Beta.logBeta (z 2,z 3)+z 2*log (d/b)+(z 3-1)*log (1-d/b)
      rw [hwidth,hdist,hgap1,hgap,hlog]
      ring
    · simp only [datum,physicalEndpoint,ite_true,
        UnivariateML.NonstandardBeta.logLik,Fin.sum_univ_one,
        UnivariateML.Endpoint2GeneralizedBeta.logLik,UnivariateML.Endpoint2GeneralizedBeta.unitData,
        hp,Real.rpow_one,Real.log_one,sub_zero]
      apply EReal.coe_eq_coe_iff.mpr
      change ((z 3-1)*log (((h-d)-(h-b))/(h-(h-b)))+
        (z 2-1)*log ((h-(h-d))/(h-(h-b)))-
        UnivariateML.Beta.logBeta (z 3,z 2)-log (h-(h-b)):ℝ) =
        0-log d-UnivariateML.Beta.logBeta (z 2,z 3)+z 2*log (d/b)+(z 3-1)*log (1-d/b)
      rw [hwidth',hdist',hgap2,hgap,hlog,logBeta_swap hb ha]
      ring
  · rw [ite_eq_right hx,ite_eq_right hx]

/-- The powered log-gap chart pushes forward to the ordinary beta law. -/
theorem beta_pushforward {p : V} (hp : p∈GenBetaPowerLocal.positiveDomain) :
    (GenBetaPowerLocal.law p).map (fun z ↦ exp (-(p 0*exp z)))=betaMeasure (p 1) (p 2) := by
  let u (z : ℝ) := exp (-(p 0*exp z))
  let d (z : ℝ) := -(p 0)*exp z*u z
  have hu (z : ℝ) : 0<u z := exp_pos _
  have hv (z : ℝ) : u z<1 := exp_lt_one_iff.mpr (neg_neg_of_pos (mul_pos hp.1 (exp_pos _)))
  have hder (z : ℝ) : HasDerivWithinAt u (d z) univ z := by
    have hh := (((hasDerivAt_exp z).const_mul (p 0)).neg.exp)
    apply hh.hasDerivWithinAt.congr_deriv
    dsimp [d,u]; ring
  have hi : InjOn u univ := by
    intro x _ y _ h
    exact exp_injective (mul_left_cancel₀ hp.1.ne' (neg_inj.mp (exp_injective h)))
  have hr : u '' univ=Ioo 0 1 := by
    ext w
    constructor
    · rintro ⟨z,_,rfl⟩
      exact ⟨hu z,hv z⟩
    · intro hw
      have hq : 0< -log w/p 0 := div_pos (neg_pos.mpr (log_neg hw.1 hw.2)) hp.1
      refine ⟨log (-log w/p 0),mem_univ _,?_⟩
      dsimp [u]
      rw [exp_log hq,mul_div_cancel₀ _ hp.1.ne',neg_neg,exp_log hw.1]
  have hd (z : ℝ) : exp (GenBetaPowerLocal.logDensity z p)=|d z| * betaPDFReal (p 1) (p 2) (u z) := by
    have hdn : d z<0 := by
      change -(p 0)*exp z*u z<0
      exact mul_neg_of_neg_of_pos (mul_neg_of_neg_of_pos (neg_neg_of_pos hp.1) (exp_pos _)) (hu z)
    have hB := beta_pos hp.2.1 hp.2.2
    have hb : Kumar.base (p 0) z=1-u z := rfl
    rw [abs_of_neg hdn,betaPDFReal,ite_eq_left ⟨hu z,hv z⟩]
    unfold GenBetaPowerLocal.logDensity UnivariateML.Beta.logBeta
    rw [GB2LogLaw.beta_normalizer,Real.rpow_def_of_pos (hu z),
      Real.rpow_def_of_pos (sub_pos.mpr (hv z)),hb]
    have hlu : log (u z)=-(p 0*exp z) := log_exp _
    rw [show log (p 0)-log (ProbabilityTheory.beta (p 1) (p 2))-p 0*p 1*exp z+
        (p 2-1)*log (1-u z)+z =
      (log (p 0)+z+log (u z)-log (ProbabilityTheory.beta (p 1) (p 2)))+
      (log (u z)*(p 1-1)+log (1-u z)*(p 2-1)) by rw [hlu]; ring]
    rw [exp_add,exp_sub,exp_add,exp_add,exp_log hp.1,exp_log (hu z),exp_log hB,exp_add]
    dsimp [d]
    ring
  have hm : Measurable u := by unfold u; fun_prop
  ext A hA
  rw [Measure.map_apply hm hA]
  change (volume.withDensity (fun z ↦ ENNReal.ofReal (exp (GenBetaPowerLocal.logDensity z p))))
    (u ⁻¹' A) = _
  rw [withDensity_apply _ (hm hA),betaMeasure,withDensity_apply _ hA]
  have he : u '' (u ⁻¹' A)=A∩Ioo 0 1 := by
    rw [image_preimage_eq_inter_range,← image_univ,hr]
  have hh := lintegral_image_eq_lintegral_abs_deriv_mul (hm hA)
    (fun z _ ↦ (hder z).mono (subset_univ _)) (hi.mono (subset_univ _)) (betaPDF (p 1) (p 2))
  rw [he] at hh
  simp_rw [hd,ENNReal.ofReal_mul (abs_nonneg _)]
  change (∫⁻ z in u ⁻¹' A, ENNReal.ofReal |d z| * betaPDF (p 1) (p 2) (u z))=_
  rw [← hh,← lintegral_indicator (hA.inter measurableSet_Ioo),← lintegral_indicator hA]
  apply lintegral_congr
  intro x
  by_cases hx : x∈Ioo (0:ℝ) 1
  · by_cases ha : x∈A <;> simp [Set.indicator_of_mem,Set.indicator_of_notMem,Set.mem_inter_iff,hx,ha]
  · have hzero : betaPDF (p 1) (p 2) x=0 := by
      by_cases hz : x≤0
      · exact betaPDF_eq_zero_of_nonpos hz
      · exact betaPDF_eq_zero_of_one_le (le_of_not_gt (fun hlt ↦ hx ⟨lt_of_not_ge hz,hlt⟩))
    by_cases ha : x∈A <;> simp [Set.indicator_of_mem,Set.indicator_of_notMem,Set.mem_inter_iff,hx,ha,hzero]

theorem datum_law {p : V} (hp : p∈GenBetaPowerLocal.positiveDomain) (hpow : p 0=1)
    (h t : ℝ) (reflect : Bool) :
    (GenBetaPowerLocal.law p).map (fun y ↦ datum h t y reflect) =
      (betaMeasure (p 1) (p 2)).map
        (fun u ↦ if reflect then h-exp (-t)*u else h+exp (-t)*u) := by
  have he := beta_pushforward hp
  simp only [hpow,one_mul] at he
  rw [← he,Measure.map_map (by cases reflect <;> simp <;> fun_prop) (by fun_prop)]
  congr 1
  funext y
  unfold datum
  rw [neg_add,exp_add]
  rfl

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

noncomputable def reportedMap (h : ℝ) (reflect : Bool) (e : Fin k ↪ Fin 4) (u : F) : F :=
  WithLp.toLp 2 (fun i ↦ if e i=0 then physicalEndpoint h (u i) reflect else u i)

noncomputable def reportedJacobian (reflect : Bool) (e : Fin k ↪ Fin 4) (u : F) :
    Matrix (Fin k) (Fin k) ℝ :=
  Matrix.diagonal (fun i ↦ if e i=0 then (if reflect then exp (-(u i)) else -exp (-(u i))) else 1)

theorem reportedMap_continuous (h : ℝ) (reflect : Bool) (e : Fin k ↪ Fin 4) :
    Continuous (reportedMap h reflect e) := by
  apply (PiLp.continuous_toLp 2 _).comp
  apply continuous_pi
  intro i
  by_cases hi : e i=0
  · simp only [hi,ite_eq_left,physicalEndpoint]
    cases reflect <;> simp <;> fun_prop
  · simp [hi]
    exact PiLp.continuous_apply 2 _ i

theorem reportedJacobian_isUnit (reflect : Bool) (e : Fin k ↪ Fin 4) (u : F) :
    IsUnit (reportedJacobian reflect e u) := by
  rw [reportedJacobian,Matrix.isUnit_diagonal,Pi.isUnit_iff]
  intro i
  split_ifs
  · exact isUnit_iff_ne_zero.mpr (exp_ne_zero _)
  · exact isUnit_iff_ne_zero.mpr (neg_ne_zero.mpr (exp_ne_zero _))
  · exact isUnit_one

theorem reportedMap_deriv (h : ℝ) (reflect : Bool) (e : Fin k ↪ Fin 4) (u : F) :
    HasFDerivAt (reportedMap h reflect e)
      (Matrix.toEuclideanCLM (𝕜:=ℝ) (reportedJacobian reflect e u)) u := by
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  have hP := (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin k ↦ ℝ) i).hasFDerivAt (x:=u)
  have hApp (v : F) : (Matrix.toEuclideanCLM (𝕜:=ℝ) (reportedJacobian reflect e u) v) i =
      (if e i=0 then (if reflect then exp (-(u i)) else -exp (-(u i))) else 1)*v i := by
    rw [show (Matrix.toEuclideanCLM (𝕜:=ℝ) (reportedJacobian reflect e u) v) i =
      (reportedJacobian reflect e u *ᵥ v.ofLp) i from congrFun (Matrix.ofLp_toEuclideanCLM _ _) i,
      reportedJacobian,Matrix.mulVec_diagonal]
  apply HasFDerivAt.hasFDerivWithinAt
  change HasFDerivAt (fun v : F ↦ if e i=0 then physicalEndpoint h (v i) reflect else v i) _ u
  by_cases hi : e i=0
  · simp only [hi,ite_eq_left,physicalEndpoint]
    cases reflect
    · simp only [Bool.false_eq_true,ite_false]
      refine (hP.neg.exp.const_add h).congr_fderiv ?_
      ext v
      change _=(Matrix.toEuclideanCLM (𝕜:=ℝ) (reportedJacobian false e u) v) i
      rw [hApp]
      simp [hi]
    · simp only [ite_true]
      refine (hP.neg.exp.const_sub h).congr_fderiv ?_
      ext v
      change _=(Matrix.toEuclideanCLM (𝕜:=ℝ) (reportedJacobian true e u) v) i
      rw [hApp]
      simp [hi]
  · simp only [hi,ite_eq_right]
    refine hP.congr_fderiv ?_
    ext v
    change _=(Matrix.toEuclideanCLM (𝕜:=ℝ) (reportedJacobian reflect e u) v) i
    rw [hApp]
    simp [hi]

/-- Covers all eight regular rows in which exactly one endpoint is
free. Coordinates are physical endpoint, lower and upper shape; under
reflection the last two are reversed. -/
theorem compact_slice_limit {p : V} (hp : p∈GenBetaPowerLocal.positiveDomain)
    (hreg : 2<p 2) (hpow : p 0=1)
    (h t : ℝ) (reflect : Bool) (e : Fin k ↪ Fin 4) (hheld : (1:Fin 4)∉range e)
    (s : IIDSample P (GenBetaPowerLocal.law p)) {K : Set F} (hK : IsCompact K)
    (hKD : K⊆Metric.closedBall (Held.freeTruth e (report t p)) (regularRadius hp hreg t))
    (ht : Held.freeTruth e (report t p)∈interior K)
    (m : EstimatorSequence Ω F) (slack : ℕ→Ω→ℝ)
    (hs0 : ∀ n w,0≤slack n w) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s (fun y q ↦ dossierLog h t y reflect (freeChart t p e q)) K m slack) :
    Consistent P m.estimate (Held.freeTruth e (report t p)) ∧
    Efficient P (fun n ↦ reportedMap h reflect e ∘ m.estimate n)
      (reportedMap h reflect e (Held.freeTruth e (report t p)))
      (Reparam.targetInformation (reportedJacobian reflect e (Held.freeTruth e (report t p)))
        ((jointInformation p).submatrix e e)) := by
  have he (q : F) (hq : q∈K) (y : ℝ) :
      dossierLog h t y reflect (freeChart t p e q)=GenBetaMoving.dossierLog t y (freeChart t p e q) := by
    have hd : freeChart t p e q∈jointDomain := by
      apply (regularRadius_spec hp hreg t).2.1
      rw [Metric.mem_closedBall,← freeChart_truth t p e,(freeChart_isometry t p e).dist_eq]
      exact Metric.mem_closedBall.mp (hKD hq)
    have hp1 : freeChart t p e q 1=1 := by
      unfold freeChart
      rw [Held.chart_held e (report t p) q hheld]
      exact hpow
    exact dossier_eq_genbeta h t y reflect _ hp1 hd.1.2.1 hd.1.2.2
  have hgen : Frechet.ExtendedNearMaximizes s
      (fun y q ↦ GenBetaMoving.dossierLog t y (freeChart t p e q)) K m slack := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono fun w hw hg ↦ by
      apply hw
      refine ⟨hg.1,fun q hq ↦ ?_⟩
      simpa only [he q hq,he (m.estimate n w) hg.1] using hg.2 q hq
  have hl := GenBetaMoving.compact_slice_limit hp hreg t e s hK hKD ht m slack hs0 hs
    ((dossier_near_iff t p e s K m slack).mp hgen)
  exact ⟨hl.1,Reparam.efficient_map (reportedMap_deriv h reflect e _)
    (reportedMap_continuous h reflect e).measurable (reportedJacobian_isUnit reflect e _) hl.2.1⟩

end Asymptotics.NSBetaOneEdge
end
