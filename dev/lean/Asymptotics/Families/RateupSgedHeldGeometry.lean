module

public import Asymptotics.Families.RateupSgedShell
public import Asymptotics.Families.RateupSgedSymmetricScale
import all Asymptotics.Families.SgedReportedChart

set_option linter.style.header false
public section
open Real Set Filter Topology
namespace Asymptotics.RateupSgedHeldGeometry
open SgedRegular (halfMoment secondMoment report sdFactor varianceFactor)
open SgedKernel (Parameter width)

/-- Reported variance in the two individual side widths. -/
noncomputable def variance (v l r : ℝ) :=
  secondMoment v*l*r+(secondMoment v-halfMoment v^2)*(r-l)^2

theorem report_variance {q : Parameter} (hq : q∈SgedSubunit.domain) :
    (report q 1)^2=variance q.1 q.2.2.1 q.2.2.2 := by
  have hW := SgedSubunit.width_pos hq
  have hF := SgedRegular.varianceFactor_pos hq.1 (SgedSubunit.report_fraction_mem hq)
  change (width q*sqrt (varianceFactor q.1 (q.2.2.1/width q)))^2=_
  rw [mul_pow,sq_sqrt hF.le]
  unfold variance varianceFactor width
  field_simp [show q.2.2.1+q.2.2.2≠0 from (add_pos hq.2.1 hq.2.2).ne']
  ring

/-- For fixed mean and shape the right width is exactly determined
by the left width and join. -/
noncomputable def meanChart (v μ j l : ℝ) : Parameter :=
  (v,j,l,l+(μ-j)/halfMoment v)

theorem meanChart_report {v μ j l : ℝ} (hv : 0<v) :
    report (meanChart v μ j l) 0=μ := by
  change j+halfMoment v*(l+(μ-j)/halfMoment v-l)=μ
  field_simp [(SgedRegular.moment_pos hv).1.ne']
  <;> ring

theorem meanChart_truth {q : Parameter} (hq : q∈SgedSubunit.domain) :
    meanChart q.1 (report q 0) q.2.1 q.2.2.1=q := by
  refine Prod.ext ?_ (Prod.ext ?_ (Prod.ext ?_ ?_))
  · rfl
  · rfl
  · rfl
  change q.2.2.1+(q.2.1+halfMoment q.1*(q.2.2.2-q.2.2.1)-q.2.1)/halfMoment q.1=q.2.2.2
  field_simp [(SgedRegular.moment_pos hq.1).1.ne']
  <;> ring

/-- At fixed reported standard deviation, use the width difference as
the free width coordinate. The square root recovers the total width. -/
noncomputable def widthProduct (v σ d : ℝ) :=
  (σ^2-(secondMoment v-halfMoment v^2)*d^2)/secondMoment v
noncomputable def totalWidth (v σ d : ℝ) :=
  sqrt (d^2+4*widthProduct v σ d)
noncomputable def sdChart (v σ j d : ℝ) : Parameter :=
  (v,j,(totalWidth v σ d-d)/2,(totalWidth v σ d+d)/2)

theorem sdChart_difference (v σ j d : ℝ) :
    (sdChart v σ j d).2.2.2-(sdChart v σ j d).2.2.1=d := by
  unfold sdChart
  ring

theorem sdChart_product {v σ j d : ℝ} (h : 0<widthProduct v σ d) :
    (sdChart v σ j d).2.2.1*(sdChart v σ j d).2.2.2=widthProduct v σ d := by
  have hsq : totalWidth v σ d ^ 2=d^2+4*widthProduct v σ d :=
    sq_sqrt (by positivity)
  unfold sdChart
  dsimp only
  nlinarith

theorem sdChart_mem {v σ j d : ℝ} (hv : 0<v) (h : 0<widthProduct v σ d) :
    sdChart v σ j d∈SgedSubunit.domain := by
  have hsq : totalWidth v σ d ^ 2=d^2+4*widthProduct v σ d :=
    sq_sqrt (by positivity)
  have ht : 0≤totalWidth v σ d := sqrt_nonneg _
  have hlt : |d|<totalWidth v σ d := by
    by_contra! hn
    have hs := pow_le_pow_left₀ ht hn 2
    rw [sq_abs,hsq] at hs
    linarith
  exact ⟨hv,by change 0<(totalWidth v σ d-d)/2; linarith [(abs_lt.mp hlt).2],
    by change 0<(totalWidth v σ d+d)/2; linarith [(abs_lt.mp hlt).1]⟩

theorem sdChart_report {v σ j d : ℝ} (hv : 0<v) (hσ : 0<σ) (h : 0<widthProduct v σ d) :
    report (sdChart v σ j d) 1=σ := by
  have hq := sdChart_mem (j:=j) hv h
  have H := report_variance hq
  unfold variance at H
  rw [sdChart_difference, mul_assoc,sdChart_product h] at H
  change (report (sdChart v σ j d) 1)^2=
    secondMoment v*widthProduct v σ d+(secondMoment v-halfMoment v^2)*d^2 at H
  unfold widthProduct at H
  have he : secondMoment v*((σ^2-(secondMoment v-halfMoment v^2)*d^2)/secondMoment v)=
    σ^2-(secondMoment v-halfMoment v^2)*d^2 := by field_simp [(SgedRegular.moment_pos hv).2.1.ne']
  rw [he] at H
  have hp := (SgedSubunit.report_mem hq).1
  nlinarith

theorem widthProduct_truth {q : Parameter} (hq : q∈SgedSubunit.domain) :
    widthProduct q.1 (report q 1) (q.2.2.2-q.2.2.1)=q.2.2.1*q.2.2.2 := by
  unfold widthProduct
  rw [report_variance hq]
  unfold variance
  field_simp [(SgedRegular.moment_pos hq.1).2.1.ne']
  <;> ring

theorem sdChart_truth {q : Parameter} (hq : q∈SgedSubunit.domain) :
    sdChart q.1 (report q 1) q.2.1 (q.2.2.2-q.2.2.1)=q := by
  have hW : totalWidth q.1 (report q 1) (q.2.2.2-q.2.2.1)=q.2.2.1+q.2.2.2 := by
    unfold totalWidth
    rw [widthProduct_truth hq,show (q.2.2.2-q.2.2.1)^2+4*(q.2.2.1*q.2.2.2)=(q.2.2.1+q.2.2.2)^2 by ring,
      sqrt_sq (add_pos hq.2.1 hq.2.2).le]
  unfold sdChart
  rw [hW]
  exact Prod.ext rfl (Prod.ext rfl (Prod.ext (by ring) (by ring)))

/-- Fixed reported mean and sd: the moving join determines *both*
widths, not a freely profiled scalar scale. -/
noncomputable def meanSdChart (v μ σ j : ℝ) : Parameter :=
  sdChart v σ j ((μ-j)/halfMoment v)

theorem meanSdChart_report {v μ σ j : ℝ} (hv : 0<v) (hσ : 0<σ)
    (h : 0<widthProduct v σ ((μ-j)/halfMoment v)) :
    report (meanSdChart v μ σ j) 0=μ ∧ report (meanSdChart v μ σ j) 1=σ := by
  constructor
  · change j+halfMoment v*((meanSdChart v μ σ j).2.2.2-(meanSdChart v μ σ j).2.2.1)=μ
    unfold meanSdChart
    rw [sdChart_difference]
    field_simp [(SgedRegular.moment_pos hv).1.ne']
    <;> ring
  · exact sdChart_report hv hσ h

theorem meanSdChart_truth {q : Parameter} (hq : q∈SgedSubunit.domain) :
    meanSdChart q.1 (report q 0) (report q 1) q.2.1=q := by
  unfold meanSdChart
  have he : (report q 0-q.2.1)/halfMoment q.1=q.2.2.2-q.2.2.1 := by
    change (q.2.1+halfMoment q.1*(q.2.2.2-q.2.2.1)-q.2.1)/halfMoment q.1=_
    field_simp [(SgedRegular.moment_pos hq.1).1.ne']
    <;> ring
  rw [he]
  exact sdChart_truth hq

end Asymptotics.RateupSgedHeldGeometry
end
