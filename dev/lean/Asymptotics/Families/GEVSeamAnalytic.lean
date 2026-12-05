module

public import Asymptotics.Families.GEVRegular
import Mathlib.Analysis.Calculus.DSlope
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic

set_option linter.style.header false
public section
open Set Filter Topology

namespace Asymptotics.GEVRegular

/-- The analytic divided difference of log at 1 (including its value at
the seam). Unlike the raw quotient, this does not have a removable
discontinuity at zero. -/
@[expose] noncomputable def logSlope (z : ℝ) : ℝ :=
  dslope (fun t : ℝ ↦ Real.log (1+t)) 0 z

theorem logSlope_zero : logSlope 0=1 := by
  have h := (hasDerivAt_id (0:ℝ)).const_add 1
  have hd := h.log (by norm_num : 1+id (0:ℝ)≠0)
  unfold logSlope
  rw [dslope_same]
  have H : HasDerivAt (fun t : ℝ ↦ Real.log (1+t)) 1 0 := by simpa using hd
  exact H.deriv

theorem logSlope_nonzero {z : ℝ} (hz : z≠0) :
    logSlope z=Real.log (1+z)/z := by
  rw [logSlope,dslope_of_ne _ hz,slope_def_field]
  simp

theorem logSlope_analytic {z : ℝ} (hz : -1<z) : AnalyticAt ℝ logSlope z := by
  have h : AnalyticAt ℝ (fun t : ℝ ↦ Real.log (1+t)) z :=
    (analyticAt_const.add analyticAt_id).log (by change 0<1+z; linarith)
  exact h.dslope 0

@[expose] noncomputable def standardized (d : ℝ) (p : Param) : ℝ :=
  (-d-p.1)/p.2.1

/-- GEV log-density, analytically continued in shape through zero on the
strict support. This is not a real-valued extension across the moving
endpoint (which requires a separate majorization argument). -/
@[expose] noncomputable def seamLog (d : ℝ) (p : Param) : ℝ :=
  let z := standardized d p
  let u := z*logSlope (p.2.2*z)
  (-Real.log p.2.1 - Real.log (1+p.2.2*z) - u - Real.exp (-u))

theorem seamLog_analytic {d : ℝ} {p : Param}
    (hs : 0<p.2.1) (harg : 0<supportArg d p) :
    AnalyticAt ℝ (seamLog d) p := by
  have hμ : AnalyticAt ℝ (fun q : Param ↦ q.1) p := analyticAt_fst
  have hσ : AnalyticAt ℝ (fun q : Param ↦ q.2.1) p := analyticAt_fst.comp analyticAt_snd
  have hξ : AnalyticAt ℝ (fun q : Param ↦ q.2.2) p := analyticAt_snd.comp analyticAt_snd
  have hz : AnalyticAt ℝ (standardized d) p :=
    (analyticAt_const.sub hμ).div hσ hs.ne'
  have hw : AnalyticAt ℝ (fun q : Param ↦ q.2.2*standardized d q) p := hξ.mul hz
  have ha : 0<1+p.2.2*standardized d p := harg
  have hl : AnalyticAt ℝ (fun q ↦ Real.log (1+q.2.2*standardized d q)) p :=
    (analyticAt_log ha).comp (f:=fun q : Param ↦ 1+q.2.2*standardized d q) (show AnalyticAt ℝ (fun q : Param ↦ 1+q.2.2*standardized d q) p from
      analyticAt_const.add hw)
  have hS : AnalyticAt ℝ logSlope (p.2.2*standardized d p) := logSlope_analytic (by linarith)
  have hu : AnalyticAt ℝ (fun q : Param ↦ standardized d q*logSlope (q.2.2*standardized d q)) p :=
    hz.mul (hS.comp (f:=fun q : Param ↦ q.2.2*standardized d q) hw)
  have hls := (analyticAt_log hs).comp (f:=fun q : Param ↦ q.2.1) hσ
  have hex := analyticAt_rexp.comp (f:=fun q : Param ↦ -(standardized d q*logSlope (q.2.2*standardized d q))) hu.neg
  exact ((hls.neg.sub hl).sub hu).sub hex

theorem seamLog_eq {d : ℝ} {p : Param}
    (hp : p∈Endpoint.GEV.fitDomain) (harg : 0<supportArg d p) :
    Endpoint.GEV.logDensity d p=(seamLog d p:EReal) := by
  by_cases hξ : p.2.2=0
  · have hσ := hp.1
    unfold Endpoint.GEV.logDensity Endpoint.GEV.density seamLog standardized
    dsimp only
    rw [ite_eq_left hξ,ite_eq_left (by positivity : 0<Real.exp
      (-((-d-p.1)/p.2.1)-Real.exp (-((-d-p.1)/p.2.1)))/p.2.1)]
    congr 1
    rw [Real.log_div (Real.exp_pos _).ne' hσ.ne',Real.log_exp,hξ,zero_mul,logSlope_zero]
    simp
    ring
  · rw [finiteLog_eq hp hξ harg]
    congr 1
    unfold seamLog finiteLog supportArg standardized
    dsimp only
    by_cases hz : (-d-p.1)/p.2.1=0
    · simp [hz,logSlope_zero]
    · rw [logSlope_nonzero (mul_ne_zero hξ hz)]
      have he : ((-d-p.1)/p.2.1)*
          (Real.log (1+p.2.2*((-d-p.1)/p.2.1))/(p.2.2*((-d-p.1)/p.2.1))) =
          Real.log (1+p.2.2*((-d-p.1)/p.2.1))/p.2.2 := by
        have H : ∀ z : ℝ, z≠0 → z*(Real.log (1+p.2.2*z)/(p.2.2*z)) =
            Real.log (1+p.2.2*z)/p.2.2 := fun z hz ↦ by field_simp
        exact H _ hz
      rw [he,show -(Real.log (1+p.2.2*((-d-p.1)/p.2.1))/p.2.2) =
          Real.log (1+p.2.2*((-d-p.1)/p.2.1))*(-1/p.2.2) by ring]
      ring

theorem seamLog_contDiffAt {d : ℝ} {p : Param} (hp : p∈Endpoint.GEV.fitDomain)
    (harg : 0<supportArg d p) :
    ContDiffAt ℝ 2 (seamLog d) p :=
  (seamLog_analytic hp.1 harg).contDiffAt

end Asymptotics.GEVRegular
end
