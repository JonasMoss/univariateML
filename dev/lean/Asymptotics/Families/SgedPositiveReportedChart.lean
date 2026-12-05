module
public import Asymptotics.Families.SgedFixedShapeJoint
public import Asymptotics.Families.SgedReportedChart
import all Asymptotics.Families.SgedReportedChart
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal Matrix ContDiff
namespace Asymptotics.SgedSubunit
open SgedRegular (V chart report halfMoment secondMoment fraction varianceFactor sdFactor moment_pos fraction_mem varianceFactor_pos sdFactor_pos chart_width moment_contDiff factor_contDiff)
def reportedDomain : Set V := {p | 0<p 1 ∧ 0<p 2 ∧ 0<p 3}
theorem reportedDomain_open : IsOpen reportedDomain :=
  (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1)).inter
    ((isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 2)).inter
      (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 3)))

theorem chart_mem {p : V} (hp : p ∈ reportedDomain) : chart p ∈ domain := by
  have hv : 0 < p 2 := hp.2.1
  have hw := fraction_mem hp.2.2
  have hB : 0 < p 1/sdFactor (p 2) (fraction (p 3)) :=
    div_pos hp.1 (sdFactor_pos hv hw)
  exact ⟨hp.2.1,mul_pos hB hw.1,mul_pos hB (sub_pos.mpr hw.2)⟩

theorem report_fraction_mem {q : SgedKernel.Parameter} (hq : q ∈ domain) :
    q.2.2.1/SgedKernel.width q ∈ Ioo 0 1 := by
  exact ⟨div_pos hq.2.1 (width_pos hq),
    (div_lt_one (width_pos hq)).mpr (by unfold SgedKernel.width; linarith [hq.2.2])⟩

theorem report_mem {q : SgedKernel.Parameter} (hq : q ∈ domain) :
    report q ∈ reportedDomain := by
  have hv : 0 < q.1 := hq.1
  exact ⟨mul_pos (width_pos hq) (sdFactor_pos hv (report_fraction_mem hq)),
    hq.1,sqrt_pos_of_pos (div_pos hq.2.2 hq.2.1)⟩

theorem report_chart {p : V} (hp : p ∈ reportedDomain) : report (chart p) = p := by
  have hv : 0 < p 2 := hp.2.1
  have hw := fraction_mem hp.2.2
  have hF := sdFactor_pos hv hw
  let B := p 1/sdFactor (p 2) (fraction (p 3))
  have hB : 0 < B := div_pos hp.1 hF
  have hL : (chart p).2.2.1 = B*fraction (p 3) := rfl
  have hR : (chart p).2.2.2 = B*(1-fraction (p 3)) := rfl
  have hW : SgedKernel.width (chart p) = B := chart_width
  have hw' : (chart p).2.2.1/SgedKernel.width (chart p) = fraction (p 3) := by
    rw [hL,hW]
    field_simp [hB.ne']
  ext i
  fin_cases i
  · change (chart p).2.1+halfMoment (chart p).1*((chart p).2.2.2-(chart p).2.2.1) = p 0
    unfold chart
    ring
  · change SgedKernel.width (chart p)*sdFactor (chart p).1
      ((chart p).2.2.1/SgedKernel.width (chart p)) = p 1
    rw [hw',hW]
    change B*sdFactor (p 2) (fraction (p 3)) = p 1
    dsimp [B]
    field_simp [hF.ne']
  · rfl
  · change sqrt ((chart p).2.2.2/(chart p).2.2.1) = p 3
    rw [hR,hL,mul_div_mul_left _ _ hB.ne']
    have he : (1-fraction (p 3))/fraction (p 3) = (p 3)^2 := by
      unfold fraction
      field_simp
      ring
    rw [he,sqrt_sq hp.2.2.le]

theorem chart_report {q : SgedKernel.Parameter} (hq : q ∈ domain) : chart (report q) = q := by
  have hv : 0 < q.1 := hq.1
  have hW := width_pos hq
  have hw := report_fraction_mem hq
  have hF := sdFactor_pos hv hw
  have hf : fraction ((report q) 3) = q.2.2.1/SgedKernel.width q := by
    change 1/(1+(sqrt (q.2.2.2/q.2.2.1))^2) = _
    rw [sq_sqrt (div_nonneg hq.2.2.le hq.2.1.le)]
    unfold SgedKernel.width
    field_simp [hq.2.1.ne',show q.2.2.1+q.2.2.2 ≠ 0 from (add_pos hq.2.1 hq.2.2).ne']
  have hb : (report q) 1/sdFactor ((report q) 2) (fraction ((report q) 3)) = SgedKernel.width q := by
    rw [hf]
    change (SgedKernel.width q*sdFactor q.1 (q.2.2.1/SgedKernel.width q))/
      sdFactor q.1 (q.2.2.1/SgedKernel.width q) = _
    exact mul_div_cancel_right₀ _ hF.ne'
  have hl : (chart (report q)).2.2.1 = q.2.2.1 := by
    change ((report q) 1/sdFactor ((report q) 2) (fraction ((report q) 3)))*fraction ((report q) 3) = _
    rw [hb,hf]
    field_simp [hW.ne']
  have hr : (chart (report q)).2.2.2 = q.2.2.2 := by
    change ((report q) 1/sdFactor ((report q) 2) (fraction ((report q) 3)))*(1-fraction ((report q) 3)) = _
    rw [hb,hf]
    field_simp [hW.ne']
    unfold SgedKernel.width
    ring
  refine Prod.ext rfl (Prod.ext ?_ (Prod.ext hl hr))
  change (report q) 0-halfMoment ((report q) 2)*
    ((chart (report q)).2.2.2-(chart (report q)).2.2.1) = _
  rw [hl,hr]
  change q.2.1+halfMoment q.1*(q.2.2.2-q.2.2.1)-halfMoment q.1*(q.2.2.2-q.2.2.1) = _
  ring

theorem chart_contDiffAt {p : V} (hp : p ∈ reportedDomain) : ContDiffAt ℝ 2 chart p := by
  have hv : 0 < p 2 := hp.2.1
  have hw := fraction_mem hp.2.2
  have hF := sdFactor_pos hv hw
  have hc (i : Fin 4) : ContDiffAt ℝ 2 (fun q : V ↦ q i) p := contDiffAt_piLp_apply 2
  have hw' : ContDiffAt ℝ 2 (fun q : V ↦ fraction (q 3)) p := by
    unfold fraction
    exact contDiffAt_const.div (contDiffAt_const.add ((hc 3).pow 2)) (by positivity)
  have hd : ContDiffAt ℝ 2 (fun q : V ↦ sdFactor (q 2) (fraction (q 3))) p :=
    (factor_contDiff hv hw).comp p (g := fun q : ℝ × ℝ ↦ sdFactor q.1 q.2) (f := fun q : V ↦ (q 2,fraction (q 3))) ((hc 2).prodMk hw')
  have hm : ContDiffAt ℝ 2 (fun q : V ↦ halfMoment (q 2)) p := (moment_contDiff hv).1.comp p (hc 2)
  have hb : ContDiffAt ℝ 2 (fun q : V ↦ q 1/sdFactor (q 2) (fraction (q 3))) p :=
    (hc 1).div hd hF.ne'
  have hl := hb.mul hw'
  have hr := hb.mul ((contDiffAt_const (c := (1:ℝ))).sub hw')
  exact (hc 2).prodMk (((hc 0).sub (hm.mul (hr.sub hl))).prodMk (hl.prodMk hr))

theorem report_contDiffAt {q : SgedKernel.Parameter} (hq : q ∈ domain) :
    ContDiffAt ℝ 2 report q := by
  have hv : 0 < q.1 := hq.1
  have hB := width_pos hq
  have hw := report_fraction_mem hq
  have h0 : ContDiffAt ℝ 2 (fun p : SgedKernel.Parameter ↦ p.1) q := contDiffAt_fst
  have h1 : ContDiffAt ℝ 2 (fun p : SgedKernel.Parameter ↦ p.2.1) q := contDiffAt_snd.fst
  have h2 : ContDiffAt ℝ 2 (fun p : SgedKernel.Parameter ↦ p.2.2.1) q := contDiffAt_snd.snd.fst
  have h3 : ContDiffAt ℝ 2 (fun p : SgedKernel.Parameter ↦ p.2.2.2) q := contDiffAt_snd.snd.snd
  have hb : ContDiffAt ℝ 2 SgedKernel.width q := h2.add h3
  have hw' := h2.div hb hB.ne'
  have hF : ContDiffAt ℝ 2 (fun p : SgedKernel.Parameter ↦ sdFactor p.1 (p.2.2.1/SgedKernel.width p)) q :=
    (factor_contDiff hv hw).comp q (g := fun u : ℝ × ℝ ↦ sdFactor u.1 u.2) (f := fun u : SgedKernel.Parameter ↦ (u.1,u.2.2.1/SgedKernel.width u)) (h0.prodMk hw')
  have hm : ContDiffAt ℝ 2 (fun p : SgedKernel.Parameter ↦ halfMoment p.1) q :=
    (moment_contDiff hv).1.comp q h0
  apply contDiffAt_piLp' 2
  intro i
  fin_cases i
  · exact h1.add (hm.mul (h3.sub h2))
  · exact hb.mul hF
  · exact h0
  · exact (h3.div h2 hq.2.1.ne').sqrt (div_pos hq.2.2 hq.2.1).ne'

theorem fixedRateReport_contDiffAt {p q : SgedKernel.Parameter} (hp : p∈domain) (hq : q∈domain) :
    ContDiffAt ℝ 2 (fixedRateReport p) q := by
  apply contDiffAt_piLp' 2
  intro i
  fin_cases i
  · exact contDiffAt_snd.fst
  · have h : ContDiffAt ℝ 2 (fun q : SgedKernel.Parameter ↦ p.2.2.1/q.2.2.1) q := (contDiffAt_const (c := p.2.2.1)).div (contDiffAt_snd.snd.fst (x := q)) hq.2.1.ne'
    exact h.rpow_const_of_ne (div_pos hp.2.1 hq.2.1).ne'
  · have h : ContDiffAt ℝ 2 (fun q : SgedKernel.Parameter ↦ p.2.2.2/q.2.2.2) q := (contDiffAt_const (c := p.2.2.2)).div (contDiffAt_snd.snd.snd (x := q)) hq.2.2.ne'
    exact h.rpow_const_of_ne (div_pos hp.2.2 hq.2.2).ne'

theorem fixedRateChart_contDiffAt {p : SgedKernel.Parameter} {u : EuclideanSpace ℝ (Fin 3)}
    (hu : u∈fixedRateDomain) : ContDiffAt ℝ 2 (fixedRateChart p) u := by
  have hc (i : Fin 3) : ContDiffAt ℝ 2 (fun z : EuclideanSpace ℝ (Fin 3) ↦ z i) u := contDiffAt_piLp_apply 2
  have hL : ContDiffAt ℝ 2 (fun z : EuclideanSpace ℝ (Fin 3) ↦ p.2.2.1*(z 1)^(-1/p.1)) u :=
    contDiffAt_const.mul ((hc 1).rpow_const_of_ne hu.1.ne')
  have hR : ContDiffAt ℝ 2 (fun z : EuclideanSpace ℝ (Fin 3) ↦ p.2.2.2*(z 2)^(-1/p.1)) u :=
    contDiffAt_const.mul ((hc 2).rpow_const_of_ne hu.2.ne')
  exact contDiffAt_const.prodMk ((hc 0).prodMk (hL.prodMk hR))

theorem fixedRateReport_measurable (p : SgedKernel.Parameter) : Measurable (fixedRateReport p) := by
  unfold fixedRateReport
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).measurable.comp
  apply measurable_pi_iff.mpr
  intro i
  fin_cases i <;> fun_prop

end Asymptotics.SgedSubunit
end
