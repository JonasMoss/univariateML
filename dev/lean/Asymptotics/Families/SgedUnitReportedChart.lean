module
public import Asymptotics.Families.SgedUnitLocal
public import Asymptotics.Families.SgedRegularLimit
import Mathlib.Analysis.Calculus.ContDiff.WithLp
set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real
open scoped ENNReal Matrix ContDiff
namespace Asymptotics.SgedSubunit
open SgedKernel (Parameter)
local notation "V" => SgedRegular.V
variable {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

noncomputable def unitReport (p q : Parameter) : V :=
  WithLp.toLp 2 ![q.2.1,(p.2.2.1/q.2.2.1)^q.1,(p.2.2.2/q.2.2.2)^q.1,q.1]
theorem unitReport_mem {p q : Parameter} (hp : p∈domain) (hq : q∈domain) : unitReport p q∈unitOpen :=
  ⟨rpow_pos_of_pos (div_pos hp.2.1 hq.2.1) _,rpow_pos_of_pos (div_pos hp.2.2 hq.2.2) _,hq.1⟩
theorem unitChart_report {p q : Parameter} (hp : p∈domain) (hq : q∈domain) :
    unitChart p (unitReport p q)=q := by
  have he (w b : ℝ) (hw : 0<w) (hb : 0<b) : w*((w/b)^q.1)^(-1/q.1)=b := by
    rw [← rpow_mul (div_nonneg hw.le hb.le),show q.1*(-1/q.1)= -1 by field_simp [hq.1.ne'],rpow_neg_one]
    field_simp [hw.ne',hb.ne']
  exact Prod.ext rfl (Prod.ext rfl (Prod.ext (he _ _ hp.2.1 hq.2.1) (he _ _ hp.2.2 hq.2.2)))
theorem unitReport_truth {p : Parameter} (hp : p∈domain) (hv : p.1=1) : unitReport p p=unitTruth p := by
  ext i; fin_cases i <;> simp [unitReport,unitTruth,hv,hp.2.1.ne',hp.2.2.ne']
theorem unitReport_contDiffAt {p q : Parameter} (hp : p∈domain) (hq : q∈domain) :
    ContDiffAt ℝ 2 (unitReport p) q := by
  apply contDiffAt_piLp' 2
  intro i; fin_cases i
  · exact contDiffAt_snd.fst
  · exact (contDiffAt_const.div (contDiffAt_snd.snd.fst (x := q)) hq.2.1.ne').rpow contDiffAt_fst
      (div_pos hp.2.1 hq.2.1).ne'
  · exact (contDiffAt_const.div (contDiffAt_snd.snd.snd (x := q)) hq.2.2.ne').rpow contDiffAt_fst
      (div_pos hp.2.2 hq.2.2).ne'
  · exact contDiffAt_fst

noncomputable def unitReportedSlice (p : V) (e : Fin k ↪ Fin 4) : Set F :=
  Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) ⁻¹' SgedRegular.fullDomain

noncomputable def unitReportedToRate (p : V) (e : Fin k ↪ Fin 4) (z : F) : V :=
  unitReport (SgedRegular.chart p) (SgedRegular.chart (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))

noncomputable def unitRateToReported (p : V) (e : Fin k ↪ Fin 4) (u : V) : F :=
  (Held.includeCoordinates e).adjoint (SgedRegular.report (unitChart (SgedRegular.chart p) u))

theorem unitReportedToRate_truth {p : V} (hp : p∈SgedRegular.fullDomain) (hv : p 2=1) (e : Fin k ↪ Fin 4) :
    unitReportedToRate p e (Held.freeTruth e p)=unitTruth (SgedRegular.chart p) := by
  unfold unitReportedToRate
  rw [show Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) (Held.freeTruth e p)=p by simp [Held.chart]]
  exact unitReport_truth (chart_mem ⟨hp.1,zero_lt_one.trans_le hp.2.1,hp.2.2⟩) hv

theorem unitRateToReported_inverse {p : V} (hp : p∈reportedDomain) (e : Fin k ↪ Fin 4)
    (z : F) (hz : Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z∈reportedDomain) :
    unitRateToReported p e (unitReportedToRate p e z)=z := by
  unfold unitRateToReported unitReportedToRate
  rw [unitChart_report (chart_mem hp) (chart_mem hz),report_chart hz]
  ext i
  rw [Held.includeCoordinates_adjoint_apply]
  unfold Held.chart
  rw [PiLp.add_apply,Held.includeCoordinates_free,PiLp.sub_apply]
  have he : Held.freeTruth e p i=p (e i) := rfl
  rw [he]
  ring

theorem unitReportedToRate_contDiffAt {p : V} (hp : p∈reportedDomain) (e : Fin k ↪ Fin 4)
    {z : F} (hz : Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z∈reportedDomain) :
    ContDiffAt ℝ 2 (unitReportedToRate p e) z := by
  have h : ContDiffAt ℝ 2 (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)) z := by unfold Held.chart;fun_prop
  have h' := (chart_contDiffAt hz).comp z h
  exact (unitReport_contDiffAt (chart_mem hp) (chart_mem hz)).comp z h'

theorem unitRateToReported_contDiffAt {p : V} (hp : p∈SgedRegular.fullDomain) (hv : p 2=1)
    (e : Fin k ↪ Fin 4) :
    ContDiffAt ℝ 2 (unitRateToReported p e) (unitTruth (SgedRegular.chart p)) := by
  have hp' : p∈reportedDomain := ⟨hp.1,zero_lt_one.trans_le hp.2.1,hp.2.2⟩
  have h := unitChart_contDiffAt (chart_mem hp') (unitTruth_mem (SgedRegular.chart p))
  have h' : ContDiffAt ℝ 2 SgedRegular.report (unitChart (SgedRegular.chart p) (unitTruth (SgedRegular.chart p))) := by
    rw [unitChart_truth (show (SgedRegular.chart p).1=1 from hv)]
    exact report_contDiffAt (chart_mem hp')
  exact (Held.includeCoordinates e).adjoint.contDiff.contDiffAt.comp _ (h'.comp _ h)

theorem unitReported_derivative_injective {p : V} (hp : p∈SgedRegular.fullDomain) (hv : p 2=1) (e : Fin k ↪ Fin 4) :
    Function.Injective (fderiv ℝ (unitReportedToRate p e) (Held.freeTruth e p)) := by
  let t := Held.freeTruth e p
  have hp' : p∈reportedDomain := ⟨hp.1,zero_lt_one.trans_le hp.2.1,hp.2.2⟩
  have ht : Held.chart (Held.includeCoordinates e) p t t=p := by simp [Held.chart]
  have hf := (unitReportedToRate_contDiffAt hp' e (by rwa [ht])).differentiableAt (by norm_num : (2:ℕ∞ω)≠0)
  have hg : DifferentiableAt ℝ (unitRateToReported p e) (unitReportedToRate p e t) := by
    rw [unitReportedToRate_truth hp hv e]
    exact (unitRateToReported_contDiffAt hp hv e).differentiableAt (by norm_num)
  have hd := hg.hasFDerivAt.comp t hf.hasFDerivAt
  have he : unitRateToReported p e ∘ unitReportedToRate p e=ᶠ[𝓝 t] id := by
    have hm : ContinuousAt (Held.chart (Held.includeCoordinates e) p t) t := by unfold Held.chart;fun_prop
    filter_upwards [hm.eventually (reportedDomain_open.mem_nhds (by rwa [ht] : Held.chart (Held.includeCoordinates e) p t t ∈ reportedDomain))] with z hz
    exact unitRateToReported_inverse hp' e z hz
  have h := (hd.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_id t)
  intro x y hxy
  have hh := congrArg (fun L : F →L[ℝ] F ↦ L x-L y) h
  change (fderiv ℝ (unitRateToReported p e) (unitReportedToRate p e t)) ((fderiv ℝ (unitReportedToRate p e) t) x) -
      (fderiv ℝ (unitRateToReported p e) (unitReportedToRate p e t)) ((fderiv ℝ (unitReportedToRate p e) t) y) = x-y at hh
  rw [show (fderiv ℝ (unitReportedToRate p e) t) x = (fderiv ℝ (unitReportedToRate p e) t) y from hxy,sub_self] at hh
  exact sub_eq_zero.mp hh.symm

theorem unitReportedCriterion_eq {p : V} (hp : p∈reportedDomain) (e : Fin k ↪ Fin 4)
    {z : F} (hz : Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z∈reportedDomain) (x : ℝ) :
    unitCriterion (SgedRegular.chart p) x (unitReportedToRate p e z)=
      SgedRegular.logDensity x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z) := by
  unfold unitReportedToRate SgedRegular.logDensity
  rw [unitCriterion_eq (chart_mem hp) (unitReport_mem (chart_mem hp) (chart_mem hz)),
    unitChart_report (chart_mem hp) (chart_mem hz)]

theorem unitReportedToRate_mem {p : V} (hp : p∈SgedRegular.fullDomain) (e : Fin k ↪ Fin 4)
    {z : F} (hz : z∈unitReportedSlice p e) : unitReportedToRate p e z∈unitDomain := by
  have hp' : p∈reportedDomain := ⟨hp.1,zero_lt_one.trans_le hp.2.1,hp.2.2⟩
  have hz' : Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z∈SgedRegular.fullDomain := hz
  have h := unitReport_mem (chart_mem hp') (chart_mem ⟨hz'.1,zero_lt_one.trans_le hz'.2.1,hz'.2.2⟩)
  exact ⟨h.1,h.2.1,hz'.2.1⟩

theorem unitReportedSlice_convex (p : V) (e : Fin k ↪ Fin 4) : Convex ℝ (unitReportedSlice p e) := by
  have h : Convex ℝ SgedRegular.fullDomain := by
    have he : SgedRegular.fullDomain =
      (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ) 1) ⁻¹' Ioi 0 ∩
      ((PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ) 2) ⁻¹' Ici 1 ∩
      (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ) 3) ⁻¹' Ioi 0) := rfl
    rw [he]
    exact ((convex_Ioi (0:ℝ)).linear_preimage (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ) 1).toLinearMap).inter
      (((convex_Ici (1:ℝ)).linear_preimage (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ) 2).toLinearMap).inter
      ((convex_Ioi (0:ℝ)).linear_preimage (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ) 3).toLinearMap))
  intro x hx y hy a b ha hb hab
  change Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) (a • x+b • y) ∈ SgedRegular.fullDomain
  have hh := h hx hy ha hb hab
  convert hh using 1
  unfold Held.chart
  simp only [map_add,map_sub,map_smul]
  simp only [smul_add,smul_sub]
  have hP : a • p+b • p=p := by rw [← add_smul,hab,one_smul]
  have hT : a • Held.includeCoordinates e (Held.freeTruth e p)+b • Held.includeCoordinates e (Held.freeTruth e p)=
      Held.includeCoordinates e (Held.freeTruth e p) := by rw [← add_smul,hab,one_smul]
  rw [show a • p + (a • Held.includeCoordinates e x - a • Held.includeCoordinates e (Held.freeTruth e p)) +
      (b • p + (b • Held.includeCoordinates e y - b • Held.includeCoordinates e (Held.freeTruth e p))) =
      (a • p+b • p)+(a • Held.includeCoordinates e x+b • Held.includeCoordinates e y)-
      (a • Held.includeCoordinates e (Held.freeTruth e p)+b • Held.includeCoordinates e (Held.freeTruth e p)) by abel,hP,hT]
  abel

theorem unitReportedSlice_half {p : V} (hv : p 2=1) (e : Fin k ↪ Fin 4) (i : Fin k) (hi : e i=2)
    (z : F) (hz : z∈unitReportedSlice p e) : Held.freeTruth e p i≤z i := by
  have hh : 1≤Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z 2 := hz.2.1
  rw [← hi,Held.chart,PiLp.add_apply,Held.includeCoordinates_free,PiLp.sub_apply] at hh
  have he : Held.freeTruth e p i=p (e i) := rfl
  rw [he,hi,hv] at hh ⊢
  linarith
end Asymptotics.SgedSubunit
end
