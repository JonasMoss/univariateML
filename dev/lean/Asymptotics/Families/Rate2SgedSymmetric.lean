module
public import Asymptotics.Families.Twopiece4GedHeldMLE
public import Asymptotics.Families.Twopiece3SgedUniformChart
import all Asymptotics.Families.Twopiece3SgedUniformChart
import all UnivariateML.Family.TwoPiece2SGED
import all UnivariateML.Family.TwoPieceGED
import all UnivariateML.Family.Ged
import all Asymptotics.Families.SgedReportedChart

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.Rate2SgedSymmetric
open Threshold UnivariateML.TwoPiece2SGED UnivariateML.TwoPieceGED
open Twopiece4GedHeldMLE Twopiece4GedPathLaw Twopiece4GedGlobalPoisson

/-- At held xi=1 the SGED natural total width is twice the GED
kernel half width. The equality uses the actual existence likelihood. -/
theorem symmetric_logLik {n : ℕ} (x : Fin n→ℝ) (μ : ℝ) {v W : ℝ}
    (hv : 0<v) (hW : 0<W) :
    freeShapeLogLik x (1/2) v μ W=kernelLogLik v x μ (W/2) := by
  have hw : (1/2:ℝ)∈Ioo 0 1 := by norm_num
  rw [Twopiece3SgedUniformChart.as_ged_eq (x:=x) (c:=μ) hv hw hW]
  unfold kernelLogLik
  have hG : 0<Gamma (1+1/v) := Gamma_pos_of_pos (by positivity)
  have he (i : Fin n) :
      |Twopiece3SgedUniformChart.distance (1/2) (x i-μ)-0|/W=|x i-μ|/(W/2) := by
    unfold Twopiece3SgedUniformChart.distance
    have h : max (-(x i-μ)) 0+max (x i-μ) 0=|x i-μ| := by
      rcases le_total 0 (x i-μ) with hz|hz
      · rw [max_eq_right (neg_nonpos.mpr hz),max_eq_left hz,abs_of_nonneg hz,zero_add]
      · rw [max_eq_left (neg_nonneg.mpr hz),max_eq_right hz,abs_of_nonpos hz,add_zero]
    have hpos : 0≤max (-(x i-μ)) 0/(1/2)+max (x i-μ) 0/(1-1/2) := by positivity
    rw [sub_zero,abs_of_nonneg hpos]
    rw [show max (-(x i-μ)) 0/(1/2)+max (x i-μ) 0/(1-1/2)=
      2*(max (-(x i-μ)) 0+max (x i-μ) 0) by ring,h]
    ring
  simp_rw [he]
  rw [log_mul (by positivity : 2*W≠0) hG.ne',
    log_mul (by norm_num : (2:ℝ)≠0) hW.ne']
  rw [show 2*(W/2)=W by ring,log_mul hW.ne' hG.ne']
  ring

noncomputable def symmetricValue {n : ℕ} (x : Fin n→ℝ) (μ W t : ℝ) :=
  if t=0 then -(n:ℝ)*log W else freeShapeLogLik x (1/2) t⁻¹ μ W

def symmetricClosedFit {n : ℕ} (x : Fin n→ℝ) (μ W t : ℝ) : Prop :=
  0<W ∧ t∈Icc (0:ℝ) 1 ∧
  (t=0 → ∀ i,|x i-μ|≤W/2) ∧
  (∀ a>0,∀ v≥1,freeShapeLogLik x (1/2) v μ a≤symmetricValue x μ W t) ∧
  (∀ a>0,(∀ i,|x i-μ|≤a/2)→ -(n:ℝ)*log a≤symmetricValue x μ W t)

theorem symmetric_value_eq {n : ℕ} (x : Fin n→ℝ) (μ : ℝ) {W t : ℝ}
    (hW : 0<W) (ht : 0≤t) :
    symmetricValue x μ W t=value x μ (W/2) t := by
  by_cases hz : t=0
  · simp [symmetricValue,value,hz,show 2*(W/2)=W by ring]
  · simp only [symmetricValue,value,if_neg hz]
    exact symmetric_logLik x μ (inv_pos.mpr (lt_of_le_of_ne ht (Ne.symm hz))) hW

theorem symmetric_fit_transfer {n : ℕ} (x : Fin n→ℝ) {μ W t : ℝ}
    (hf : symmetricClosedFit x μ W t) : closedFit x μ (W/2) t := by
  refine ⟨by linarith [hf.1],hf.2.1,hf.2.2.1,?_,?_⟩
  · intro a ha v hv
    have h := hf.2.2.2.1 (2*a) (by positivity) v hv
    rw [symmetric_logLik x μ (zero_lt_one.trans_le hv) (by positivity),
      symmetric_value_eq x μ hf.1 hf.2.1.1] at h
    simpa only [mul_div_cancel_left₀ a (by norm_num : (2:ℝ)≠0)] using h
  · intro a ha hx
    have h := hf.2.2.2.2 (2*a) (by positivity)
      (fun i ↦ by simpa using hx i)
    rwa [symmetric_value_eq x μ hf.1 hf.2.1.1] at h

/-- The SD reported by the symmetric SGED chart is exactly the
GED reported SD, also at the hard face. -/
theorem symmetric_sd_eq {W t : ℝ} (hW : 0<W) (ht : 0≤t) :
    W*sqrt (Twopiece3SgedUniformChart.varianceExt t (1/2))=reportedSD (W/2) t := by
  rcases ht.eq_or_lt with hz|hp
  · rw [←hz,Twopiece3SgedUniformChart.varianceExt_zero,reportedSD_zero]
    have h : sqrt (1/12:ℝ)=1/(2*sqrt 3) := by
      rw [sqrt_div (by norm_num),sqrt_one,show (12:ℝ)=4*3 by norm_num,
        sqrt_mul (by norm_num : 0≤(4:ℝ)),show sqrt (4:ℝ)=2 by norm_num]
    rw [h]
    ring
  · rw [reportedSD_finite (by positivity) hp]
    have hv := Twopiece3SgedUniformChart.varianceExt_eq (v:=t⁻¹) (w:=1/2) (inv_pos.mpr hp)
    rw [one_div,inv_inv] at hv
    rw [hv]
    have he : SgedRegular.varianceFactor t⁻¹ (1/2)=SgedRegular.secondMoment t⁻¹/4 := by
      unfold SgedRegular.varianceFactor
      ring
    rw [he,sqrt_div (SgedRegular.moment_pos (inv_pos.mpr hp)).2.1.le,
      show sqrt (4:ℝ)=2 by norm_num]
    unfold SgedRegular.secondMoment UnivariateML.Ged.sdFactor
    ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {μ ρ : ℝ}

noncomputable def halfWidth (m : EstimatorSequence Ω (ℝ×ℝ)) : EstimatorSequence Ω (ℝ×ℝ) :=
  ⟨fun n ω ↦ ((m.estimate n ω).1/2,(m.estimate n ω).2),
    fun n ↦ ((m.measurable_estimate n).fst.div_const 2).prodMk (m.measurable_estimate n).snd⟩

/-- Full estimator law for the symmetric held-skew subcase of the
mean+xi-held SGED row. The fit event is in SGED total-width
coordinates, allowing the uniform closure. -/
theorem symmetric_mle_physical_limit (hρ : 0<ρ)
    (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ)))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hf : Tendsto (fun n ↦ P {ω | ¬symmetricClosedFit
      (fun i : Fin n ↦ s.obs i ω) μ (m.estimate n ω).1 (m.estimate n ω).2}) atTop (𝓝 0)) :
    TendstoInDistribution (physicalTuple ρ (halfWidth m)) atTop
      (fun z ↦ (globalShape z,(ρ/sqrt 3)*(-globalShape z-globalProfile z (globalShape z))))
      (fun _ ↦ P) law := by
  apply mle_physical_limit hρ s
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hf
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro ω hω
  exact fun h ↦ hω (symmetric_fit_transfer _ h)

#print axioms symmetric_sd_eq
#print axioms symmetric_logLik
#print axioms symmetric_mle_physical_limit
end Asymptotics.Rate2SgedSymmetric
