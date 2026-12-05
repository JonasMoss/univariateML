module

public import Asymptotics.Families.SgedKernelConsistency
public import Asymptotics.Families.GedRegularLimit
public import UnivariateML.Family.J2SGEDFixedMoments
import all UnivariateML.Family.J2SGEDFixedMoments
import all Asymptotics.Families.Gamma
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.Calculus.ContDiff.WithLp
import Mathlib.Analysis.SpecialFunctions.Sqrt

set_option linter.style.header false

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace ContDiff

namespace Asymptotics.SgedRegular

abbrev V := EuclideanSpace ℝ (Fin 4)
def fullDomain : Set V := {p | 0 < p 1 ∧ 1 ≤ p 2 ∧ 0 < p 3}
def domain : Set V := {p | 0 < p 1 ∧ 1 < p 2 ∧ 0 < p 3}
theorem domain_open : IsOpen domain :=
  (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1)).inter
    ((isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 2)).inter
      (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 3)))
theorem toFull {p : V} (hp : p ∈ domain) : p ∈ fullDomain := ⟨hp.1,hp.2.1.le,hp.2.2⟩

noncomputable def halfMoment (v : ℝ) := UnivariateML.TwoPieceSGED.halfMoment v
noncomputable def secondMoment (v : ℝ) := Gamma (3/v)/Gamma (1/v)

theorem moment_pos {v : ℝ} (hv : 0 < v) : 0 < halfMoment v ∧ 0 < secondMoment v ∧
    halfMoment v ^ 2 < secondMoment v := by
  have h := UnivariateML.J2SGEDFixedMoments.half_variance_pos (one_div_pos.mpr hv)
  simp only [mul_one_div] at h
  exact ⟨div_pos (Gamma_pos_of_pos (by positivity)) (Gamma_pos_of_pos (by positivity)),
    div_pos (Gamma_pos_of_pos (by positivity)) (Gamma_pos_of_pos (by positivity)),h⟩

/-- Fraction of total kernel width on the left side. -/
noncomputable def fraction (ξ : ℝ) := 1/(1+ξ^2)
theorem fraction_mem {ξ : ℝ} (hξ : 0 < ξ) : fraction ξ ∈ Ioo 0 1 := by
  unfold fraction
  exact ⟨by positivity,(div_lt_one (by positivity)).mpr (by nlinarith [sq_pos_of_pos hξ])⟩

/-- Variance of the unit-total-width two-piece kernel. The expression
is the nonnegative decomposition of the usual second central moment. -/
noncomputable def varianceFactor (v w : ℝ) :=
  secondMoment v*w*(1-w)+(secondMoment v-halfMoment v^2)*(1-2*w)^2
noncomputable def sdFactor (v w : ℝ) := sqrt (varianceFactor v w)

theorem varianceFactor_pos {v w : ℝ} (hv : 0 < v) (hw : w ∈ Ioo 0 1) :
    0 < varianceFactor v w := by
  obtain ⟨hm,hV,hgap⟩ := moment_pos hv
  unfold varianceFactor
  exact add_pos_of_pos_of_nonneg (mul_pos (mul_pos hV hw.1) (sub_pos.mpr hw.2))
    (mul_nonneg (sub_nonneg.mpr hgap.le) (sq_nonneg _))

theorem sdFactor_pos {v w : ℝ} (hv : 0 < v) (hw : w ∈ Ioo 0 1) : 0 < sdFactor v w :=
  sqrt_pos_of_pos (varianceFactor_pos hv hw)

noncomputable def chart (p : V) : SgedKernel.Parameter :=
  let w := fraction (p 3)
  let B := p 1/sdFactor (p 2) w
  let l := B*w
  let r := B*(1-w)
  (p 2,p 0-halfMoment (p 2)*(r-l),l,r)

noncomputable def report (q : SgedKernel.Parameter) : V :=
  let B := SgedKernel.width q
  let w := q.2.2.1/B
  WithLp.toLp 2 ![q.2.1+halfMoment q.1*(q.2.2.2-q.2.2.1),
    B*sdFactor q.1 w,q.1,sqrt (q.2.2.2/q.2.2.1)]

theorem chart_mem {p : V} (hp : p ∈ fullDomain) : chart p ∈ SgedKernel.domain := by
  have hv : 0 < p 2 := by linarith [hp.2.1]
  have hw := fraction_mem hp.2.2
  have hB : 0 < p 1/sdFactor (p 2) (fraction (p 3)) :=
    div_pos hp.1 (sdFactor_pos hv hw)
  exact ⟨hp.2.1,mul_pos hB hw.1,mul_pos hB (sub_pos.mpr hw.2)⟩

theorem report_fraction_mem {q : SgedKernel.Parameter} (hq : q ∈ SgedKernel.domain) :
    q.2.2.1/SgedKernel.width q ∈ Ioo 0 1 := by
  exact ⟨div_pos hq.2.1 (SgedKernel.width_pos hq),
    (div_lt_one (SgedKernel.width_pos hq)).mpr (by unfold SgedKernel.width; linarith [hq.2.2])⟩

theorem report_mem {q : SgedKernel.Parameter} (hq : q ∈ SgedKernel.domain) :
    report q ∈ fullDomain := by
  have hv : 0 < q.1 := by linarith [hq.1]
  exact ⟨mul_pos (SgedKernel.width_pos hq) (sdFactor_pos hv (report_fraction_mem hq)),
    hq.1,sqrt_pos_of_pos (div_pos hq.2.2 hq.2.1)⟩

theorem chart_width {p : V} : SgedKernel.width (chart p) = p 1/sdFactor (p 2) (fraction (p 3)) := by
  unfold SgedKernel.width chart
  ring

theorem report_chart {p : V} (hp : p ∈ fullDomain) : report (chart p) = p := by
  have hv : 0 < p 2 := by linarith [hp.2.1]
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

theorem chart_report {q : SgedKernel.Parameter} (hq : q ∈ SgedKernel.domain) : chart (report q) = q := by
  have hv : 0 < q.1 := by linarith [hq.1]
  have hW := SgedKernel.width_pos hq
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

noncomputable def logDensity (x : ℝ) (p : V) := SgedKernel.logDensity x (chart p)
noncomputable def law (p : V) := SgedKernel.law (chart p)

private theorem gamma_measurable : Measurable Real.Gamma := by
  let poles : Set ℝ := range (fun n : ℕ ↦ -(n : ℝ))
  have hc : ContinuousOn Real.Gamma polesᶜ := by
    intro x hx
    exact (Real.differentiableAt_Gamma fun n hn ↦ hx ⟨n,hn.symm⟩).continuousAt.continuousWithinAt
  exact hc.measurable_of_countable_compl (by
    rw [compl_compl]; exact Set.countable_range (fun n : ℕ ↦ -(n : ℝ)))

@[fun_prop] theorem halfMoment_measurable : Measurable halfMoment := by
  unfold halfMoment UnivariateML.TwoPieceSGED.halfMoment
  exact (gamma_measurable.comp (by fun_prop)).div (gamma_measurable.comp (by fun_prop))

@[fun_prop] theorem secondMoment_measurable : Measurable secondMoment := by
  unfold secondMoment
  exact (gamma_measurable.comp (by fun_prop)).div (gamma_measurable.comp (by fun_prop))

theorem chart_measurable : Measurable chart := by
  unfold chart sdFactor varianceFactor fraction
  fun_prop (disch := first | exact halfMoment_measurable | exact secondMoment_measurable)

theorem report_measurable : Measurable report := by
  apply (WithLp.measurable_toLp 2 (Fin 4 → ℝ)).comp
  simp only [sdFactor,varianceFactor,SgedKernel.width]
  apply Measurable.of_eval
  intro i
  fin_cases i <;> simp only [Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.cons_val_two,Matrix.cons_val_three,
    Matrix.head_cons,Matrix.tail_cons] <;>
    fun_prop (disch := first | exact halfMoment_measurable | exact secondMoment_measurable)

theorem gamma_contDiffAt {v : ℝ} (hv : 0 < v) : ContDiffAt ℝ 2 Real.Gamma v := by
  apply ((Asymptotics.Gamma.analyticAt_logGamma hv).rexp).contDiffAt.congr_of_eventuallyEq
  filter_upwards [Ioi_mem_nhds hv] with x hx
  exact (exp_log (Gamma_pos_of_pos hx)).symm

theorem moment_contDiff {v : ℝ} (hv : 0 < v) :
    ContDiffAt ℝ 2 halfMoment v ∧ ContDiffAt ℝ 2 secondMoment v := by
  have h (k : ℝ) (hk : 0 < k) : ContDiffAt ℝ 2 (fun u : ℝ ↦ Gamma (k/u)) v :=
    (gamma_contDiffAt (div_pos hk hv)).comp v (contDiffAt_const.div contDiffAt_id hv.ne')
  have hg := (Gamma_pos_of_pos (one_div_pos.mpr hv)).ne'
  exact ⟨(h 2 (by norm_num)).div (h 1 one_pos) hg,(h 3 (by norm_num)).div (h 1 one_pos) hg⟩

theorem factor_contDiff {v w : ℝ} (hv : 0 < v) (hw : w ∈ Ioo 0 1) :
    ContDiffAt ℝ 2 (fun q : ℝ × ℝ ↦ sdFactor q.1 q.2) (v,w) := by
  obtain ⟨hm,hV⟩ := moment_contDiff hv
  have h1 : ContDiffAt ℝ 2 (fun q : ℝ × ℝ ↦ halfMoment q.1) (v,w) :=
    hm.comp (v,w) contDiffAt_fst
  have h2 : ContDiffAt ℝ 2 (fun q : ℝ × ℝ ↦ secondMoment q.1) (v,w) :=
    hV.comp (v,w) contDiffAt_fst
  have h3 : ContDiffAt ℝ 2 (fun q : ℝ × ℝ ↦ q.2) (v,w) := contDiffAt_snd
  have h4 : ContDiffAt ℝ 2 (fun q : ℝ × ℝ ↦ varianceFactor q.1 q.2) (v,w) := by
    unfold varianceFactor
    fun_prop
  exact h4.sqrt (varianceFactor_pos hv hw).ne'

theorem chart_contDiffAt {p : V} (hp : p ∈ fullDomain) : ContDiffAt ℝ 2 chart p := by
  have hv : 0 < p 2 := by linarith [hp.2.1]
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

theorem report_contDiffAt {q : SgedKernel.Parameter} (hq : q ∈ SgedKernel.domain) :
    ContDiffAt ℝ 2 report q := by
  have hv : 0 < q.1 := by linarith [hq.1]
  have hB := SgedKernel.width_pos hq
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

theorem chart_fderiv_injective {p : V} (hp : p ∈ domain) :
    Function.Injective (fderiv ℝ chart p) := by
  have hc := (chart_contDiffAt (toFull hp)).differentiableAt (by norm_num : (2:ℕ∞ω) ≠ 0)
  have hr := (report_contDiffAt (chart_mem (toFull hp))).differentiableAt (by norm_num : (2:ℕ∞ω) ≠ 0)
  have hd := hr.hasFDerivAt.comp p hc.hasFDerivAt
  have he : report ∘ chart =ᶠ[𝓝 p] id := by
    filter_upwards [domain_open.mem_nhds hp] with q hq
    exact report_chart (toFull hq)
  have h := (hd.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_id p)
  intro x y hxy
  have hh := congrArg (fun L : V →L[ℝ] V ↦ L x-L y) h
  simp [hxy] at hh
  exact sub_eq_zero.mp hh.symm

end Asymptotics.SgedRegular
end
