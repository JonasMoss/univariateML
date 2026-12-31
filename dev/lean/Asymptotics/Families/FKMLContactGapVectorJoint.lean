module

public import Asymptotics.Families.FKMLContactGapVectorFit
public import Asymptotics.Families.FKMLContactRegularVectorInfo
public import Asymptotics.Families.FKMLContactReflect
public import Asymptotics.Families.FKMLContactGapSpanTransfer
import all Asymptotics.Families.FKMLContactGapSpanTransfer
import Mathlib.Tactic

set_option linter.style.header false

/-! # Regular FKML contact limits with the contact shape free, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold
namespace Asymptotics.FKMLContact.Vector

variable {Ω : Type*}

def stat (t : ℝ) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  let q := Q n w
  ((n:ℝ)*edge q,√(n:ℝ)*(q.1.1-1),√(n:ℝ)*(q.1.2-1),
    √(n:ℝ)*(q.2.1-1),√(n:ℝ)*(q.2.2-t))

def rightStat (t : ℝ) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  let q := Q n w
  ((n:ℝ)*(2-(q.1.1+q.1.2/q.2.2)),√(n:ℝ)*(q.1.1-1),√(n:ℝ)*(q.1.2-1),
    √(n:ℝ)*(q.2.2-1),√(n:ℝ)*(q.2.1-t))

def report (z : ℝ × V) := (z.1,z.2 0-z.2 1,z.2 0,z.2 1,z.2 2)

variable [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

theorem local_limit (ht : t ∈ Ico (-1:ℝ) (1/2)) (hm : ∀ n, AEMeasurable (Q n) P)
    (he : TendstoInMeasure P (fun n w ↦ localFit s t f Q n w -
      optimum t f (normalizedScore s (scores t) n w)) atTop (fun _ ↦ 0)) :
    TendstoInDistribution (fun n w ↦ (spacing s t n w,localFit s t f Q n w)) atTop
      (fun z ↦ (z.1,optimum t f z.2)) (fun _ ↦ P)
      (contactLaw.prod (multivariateGaussian 0 (info t))) := by
  have hg := joint_limit ht s
  have hp := continuous_optimum t f
  have hl := hg.continuous_comp_prodMk_of_tendstoInMeasure_const
    (show Continuous (fun z : (ℝ × V) × V ↦ (z.1.1,optimum t f z.1.2+z.2)) by fun_prop)
    he (fun n ↦ (localFit_measurable s t f hm n).sub
      (hp.measurable.comp_aemeasurable (((moments ht).clt s).forall_aemeasurable n)))
  exact hl.congr (fun _ ↦ ae_of_all _ fun _ ↦ by simp) (ae_of_all _ fun _ ↦ by simp)

theorem fluct_limit (ht : t ∈ Ico (-1:ℝ) (1/2)) (hm : ∀ n, AEMeasurable (Q n) P)
    (he : TendstoInMeasure P (fun n w ↦ fitFluct s t Q n w -
      optimum t f (normalizedScore s (scores t) n w)) atTop (fun _ ↦ 0)) :
    TendstoInDistribution (fun n w ↦ (spacing s t n w,fitFluct s t Q n w)) atTop
      (fun z ↦ (z.1,optimum t f z.2)) (fun _ ↦ P)
      (contactLaw.prod (multivariateGaussian 0 (info t))) := by
  have hg := joint_limit ht s
  have hp := continuous_optimum t f
  have hl := hg.continuous_comp_prodMk_of_tendstoInMeasure_const
    (show Continuous (fun z : (ℝ × V) × V ↦ (z.1.1,optimum t f z.1.2+z.2)) by fun_prop)
    he (fun n ↦ (fitFluct_measurable s t hm n).sub
      (hp.measurable.comp_aemeasurable (((moments ht).clt s).forall_aemeasurable n)))
  exact hl.congr (fun _ ↦ ae_of_all _ fun _ ↦ by simp) (ae_of_all _ fun _ ↦ by simp)

theorem left_of_error (ht : t ∈ Ico (-1:ℝ) (1/2)) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hfast : f.fast = true) (hfree : f.loc = true ∨ f.scale = true)
    (he' : TendstoInMeasure P (fun n w ↦ fitFluct s t Q n w -
      optimum t f (normalizedScore s (scores t) n w)) atTop (fun _ ↦ 0)) :
    TendstoInDistribution (stat t Q) atTop
      (fun z ↦ report (z.1,optimum t f z.2)) (fun _ ↦ P)
      (contactLaw.prod (multivariateGaussian 0 (info t))) := by
  have hj := fluct_limit s ht hm he'
  have hc := hj.continuous_comp (show Continuous report by unfold report; fun_prop)
  refine limit_of_sub_tendstoInMeasure hc (fun n ↦ ?_) ?_
  · have hq := hm n
    unfold stat edge
    fun_prop
  let l := highProbability P
  let q := fun i : ℕ × Ω ↦ Q i.1 i.2
  let N := fun i : ℕ × Ω ↦ √(i.1:ℝ)
  let m := fun i : ℕ × Ω ↦ sampleMin (leftGaps s 1 t) i.1 i.2
  let e := fun i : ℕ × Ω ↦ fixedEdge s t i.1 i.2
  let b := fun i : ℕ × Ω ↦ spanShape s t Q i.1 i.2
  let x := fun i ↦ N i*(b i-1)
  have ht' : t ∈ Ico (-1:ℝ) 1 := ⟨ht.1,by linarith [ht.2]⟩
  have hn : Tendsto (fun i : ℕ × Ω ↦ i.1) l atTop :=
    tendsto_iff_forall_eventually_mem.mpr fun _ h' ↦ highProbability_atTop P h'
  have hi : Tendsto (fun i ↦ (N i)⁻¹) l (𝓝 0) :=
    (tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop.comp hn)).inv_tendsto_atTop
  have hN : ∀ᶠ i in l, 0 < N i :=
    (hn.eventually (eventually_gt_atTop 0)).mono fun _ h' ↦ sqrt_pos.mpr (Nat.cast_pos.mpr h')
  have hq : Tendsto q l (𝓝 (trueParam 1 t)) := highProbability_tendsto
    (tendstoInMeasure_of_tendsto_ae (fun n ↦ (hm n).aestronglyMeasurable)
      (fit_tendsto s ⟨ht'.1,ht'.2.le⟩ h))
  have hμ : Tendsto (fun i ↦ (q i).1.1) l (𝓝 1) := hq.fst_nhds.fst_nhds
  have ha : Tendsto (fun i ↦ (q i).2.1) l (𝓝 1) := hq.snd_nhds.fst_nhds
  have hm' : Tendsto (fun i ↦ N i*m i) l (𝓝 0) := by
    apply (small_mul (boundedInProbability_of_limit (hj.continuous_comp continuous_fst)) hi).congr'
    filter_upwards [hN] with i h'
    change (N i)⁻¹*((i.1:ℝ)*m i) = _
    rw [← mul_assoc,show (N i)⁻¹*(i.1:ℝ) = N i by
      rw [← show N i*N i = (i.1:ℝ) from mul_self_sqrt (by positivity),inv_mul_cancel_left₀ h'.ne']]
  have he : Tendsto (fun i ↦ N i*e i) l (𝓝 0) := by
    simpa only [Function.comp_def,sub_zero,e,fixedEdge,m,N,mul_sub] using
      hm'.sub (sqrt_margin.comp hn)
  have hclear : Tendsto (fun i ↦ (i.1:ℝ)*edge (q i)-spacing s t i.1 i.2) l (𝓝 0) := by
    rw [Metric.tendsto_nhds]
    intro ε hε
    filter_upwards [free_clearance s ht' hm h hfast hfree hε] with i hi'
    rw [Real.dist_eq,sub_zero,abs_sub_comm,spacing,← mul_sub,abs_of_nonneg hi'.1]
    exact hi'.2
  have hedge : Tendsto (fun i ↦ N i*edge (q i)) l (𝓝 0) := by
    have hd := (hi.mul hclear).add hm'
    rw [mul_zero,zero_add] at hd
    apply hd.congr'
    filter_upwards [hN] with i h'
    change (N i)⁻¹*((i.1:ℝ)*edge (q i)-(i.1:ℝ)*m i)+N i*m i = _
    rw [mul_sub,← mul_assoc,← mul_assoc,show (N i)⁻¹*(i.1:ℝ) = N i by
      rw [← show N i*N i = (i.1:ℝ) from mul_self_sqrt (by positivity),inv_mul_cancel_left₀ h'.ne']]
    ring
  have hx : BoundedInProbability P (fun n w ↦ √(n:ℝ)*(spanShape s t Q n w-1)) :=
    boundedInProbability_of_limit (hj.continuous_comp
      (show Continuous (fun z : ℝ × V ↦ z.2 1) by fun_prop))
  have hb : Tendsto b l (𝓝 1) := by
    have hd := (small_mul hx hi).add_const 1
    rw [zero_add] at hd
    apply hd.congr'
    filter_upwards [hN] with i hi'
    change (N i)⁻¹*(N i*(b i-1))+1 = _
    rw [inv_mul_cancel_left₀ hi'.ne',sub_add_cancel]
  have hbe : ∀ᶠ i in l, b i*((q i).1.1-e i) = (q i).1.2 := by
    filter_upwards [slice_max s ht' hm h hfast hfree] with i hs
    have hy : (q i).1.1-(q i).1.2/b i = e i := hs.2.2.2.1
    have hpos : 0 < b i := lt_of_lt_of_le (by norm_num : (0:ℝ)<1/2) hs.2.2.1
    rw [← hy,sub_sub_cancel,mul_div_cancel₀ _ hpos.ne']
  have hloc : Tendsto (fun i ↦ N i*((q i).1.1-1)-(N i*((q i).1.2-1)-x i)) l (𝓝 0) := by
    have hμ' := hμ.sub_const 1
    rw [sub_self] at hμ'
    have hd := (hb.mul he).sub (small_mul hx hμ')
    rw [mul_zero,sub_zero] at hd
    apply hd.congr'
    filter_upwards [hbe] with i hi'
    change b i*(N i*e i)-((q i).1.1-1)*x i = _
    unfold x
    rw [← hi']
    ring
  have hshape : Tendsto (fun i ↦ N i*((q i).2.1-1)-x i) l (𝓝 0) := by
    have hd := ((ha.mul hedge).sub (hb.mul he)).div hμ one_ne_zero
    simp only [mul_zero,sub_zero,zero_div] at hd
    apply hd.congr'
    filter_upwards [hbe,hμ.eventually_const_lt zero_lt_one,
      ha.eventually_const_lt zero_lt_one] with i hi' hμ' ha'
    simp only [Pi.div_apply,edge,x]
    rw [← hi']
    field_simp
    ring
  have hz : Tendsto (fun _ : ℕ × Ω ↦ (0:ℝ)) l (𝓝 0) := tendsto_const_nhds
  have h0 := hclear.prodMk_nhds (hloc.prodMk_nhds (hz.prodMk_nhds (hshape.prodMk_nhds hz)))
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  have hz' := highProbability_iff.mp (Metric.tendsto_nhds.mp h0 ε hε)
  simp only [not_lt] at hz'
  simpa [Function.comp_apply,report,stat,fitFluct,fitCoord,spanShape,slice,trial,
    q,N,x,b,Prod.dist_eq,Real.dist_eq] using! hz'

theorem right_of_error (ht : t ∈ Ico (-1:ℝ) (1/2)) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : RightFit s t f Q) (hfast : f.fast = true) (hfree : f.loc = true ∨ f.scale = true)
    (he : TendstoInMeasure P (fun n w ↦ fitFluct (orientedRight s) t (FKMLTransition.reflected Q) n w -
      optimum t f (normalizedScore (orientedRight s) (scores t) n w)) atTop (fun _ ↦ 0)) :
    TendstoInDistribution (rightStat t Q) atTop
      (fun z ↦ let v := optimum t f z.2; (z.1,-(v 0-v 1),v 0,v 1,v 2)) (fun _ ↦ P)
      (contactLaw.prod (multivariateGaussian 0 (info t))) := by
  have hl := left_of_error (orientedRight s) ht (FKMLTransition.reflected_measurable hm)
    ((right_iff s).mp h) hfast hfree he
  refine (hl.continuous_comp (show Continuous (fun z : ℝ × ℝ × ℝ × ℝ × ℝ ↦
    (z.1,-z.2.1,z.2.2)) by fun_prop)).congr
    (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp [Function.comp_apply,stat,rightStat,edge,FKMLTransition.reflected,FKMLTransition.reflectChart]
  ring_nf
  simp

end Asymptotics.FKMLContact.Vector
