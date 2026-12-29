module

public import Asymptotics.Families.FKMLContactGapSpanFit
public import Asymptotics.Families.FKMLContactFreeTight
public import Asymptotics.Families.FKMLContactGapRows
import Mathlib.Tactic

set_option linter.style.header false

/-! # Recovering the physical FKML estimates from the joint span law, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold
namespace Asymptotics.FKMLContact

variable {Ω Ω' : Type*}

def spanStat (t : ℝ) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  let q := Q n w
  ((n:ℝ)*edge q,profileRate t n*shift t q,√(n:ℝ)*(q.1.1-1),√(n:ℝ)*(q.1.2-1),√(n:ℝ)*(q.2.1-1))

def spanReport (t : ℝ) (z : ℝ × ℝ × ℝ) :=
  (z.1,z.2.1,-z.2.2/(1+t),t*z.2.2/(1+t),z.2.2)

variable [MeasurableSpace Ω] [MeasurableSpace Ω'] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure Ω'} [IsProbabilityMeasure ν] (s : IIDSample P unitLaw)
  {t : ℝ} {Q : ℕ → Ω → Chart} {Z : Ω' → ℝ × ℝ × ℝ}

omit [IsProbabilityMeasure P] in
private theorem small_mul {X : ℕ → Ω → ℝ} {f : ℕ × Ω → ℝ} (hx : BoundedInProbability P X)
    (hf : Tendsto f (highProbability P) (𝓝 0)) :
    Tendsto (fun i ↦ f i * X i.1 i.2) (highProbability P) (𝓝 0) := by
  rw [Metric.tendsto_nhds]
  intro ε he
  apply highProbability_of_bounded hx
  intro R hR
  have h := hf.abs.mul_const R
  rw [abs_zero,zero_mul] at h
  filter_upwards [h.eventually_lt_const he] with i hi hb
  rw [Real.dist_eq,sub_zero,abs_mul]
  exact lt_of_le_of_lt (mul_le_mul_of_nonneg_left hb (abs_nonneg _)) hi

private theorem sqrt_margin :
    Tendsto (fun n : ℕ ↦ √(n:ℝ)*margin n) atTop (𝓝 0) := by
  apply ((tendsto_rpow_neg_atTop (show 0 < (5/8:ℝ) by norm_num)).comp
    tendsto_natCast_atTop_atTop).congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  rw [Function.comp_apply,margin,sqrt_eq_rpow,← rpow_add (Nat.cast_pos.mpr hn)]
  norm_num

theorem span_transfer (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t spanMask Q)
    (hj : TendstoInDistribution (fun n w ↦ (spacing s t n w,profileRate t n*shift t (Q n w),
      √(n:ℝ)*(spanShape s t Q n w-1))) atTop Z (fun _ ↦ P) ν) :
    TendstoInDistribution (spanStat t Q) atTop (spanReport t ∘ Z) (fun _ ↦ P) ν := by
  have hc := hj.continuous_comp (show Continuous (spanReport t) by unfold spanReport; fun_prop)
  refine limit_of_sub_tendstoInMeasure hc (fun n ↦ ?_) ?_
  · have hq := hm n
    unfold spanStat edge shift
    fun_prop
  let l := highProbability P
  let q := fun i : ℕ × Ω ↦ Q i.1 i.2
  let N := fun i : ℕ × Ω ↦ √(i.1:ℝ)
  let m := fun i : ℕ × Ω ↦ sampleMin (leftGaps s 1 t) i.1 i.2
  let e := fun i : ℕ × Ω ↦ fixedEdge s t i.1 i.2
  let b := fun i : ℕ × Ω ↦ spanShape s t Q i.1 i.2
  let x := fun i ↦ N i*(b i-1)
  have ht' : t ∈ Ico (-1:ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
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
    filter_upwards [free_clearance s ht' hm h rfl (.inl rfl) hε] with i hi'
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
  have hH : Tendsto (fun i ↦ N i*shift t (q i)) l (𝓝 0) := by
    apply (small_mul (boundedInProbability_of_limit (hj.continuous_comp continuous_snd.fst))
      ((sqrt_div_profileRate ht).comp hn)).congr'
    filter_upwards [hn.eventually (profileRate_pos t)] with i hr
    change N i/profileRate t i.1 * (profileRate t i.1*shift t (q i)) = _
    rw [← mul_assoc,div_mul_cancel₀ _ hr.ne']
  have hx := boundedInProbability_of_limit (hj.continuous_comp continuous_snd.snd)
  have hb : Tendsto b l (𝓝 1) := by
    have hd := (small_mul hx hi).add_const 1
    rw [zero_add] at hd
    apply hd.congr'
    filter_upwards [hN] with i hi'
    change (N i)⁻¹*(N i*(b i-1))+1 = _
    rw [inv_mul_cancel_left₀ hi'.ne',sub_add_cancel]
  have hbe : ∀ᶠ i in l, b i*((q i).1.1-e i) = (q i).1.2 := by
    filter_upwards [slice_max s ht' hm h rfl (.inl rfl)] with i hs
    have hy : (q i).1.1-(q i).1.2/b i = e i := hs.2.2.2.1
    have hpos : 0 < b i := lt_of_lt_of_le (by norm_num : (0:ℝ)<1/2) hs.2.2.1
    rw [← hy,sub_sub_cancel,mul_div_cancel₀ _ hpos.ne']
  have hloc : Tendsto (fun i ↦ N i*((q i).1.1-1) - -x i/(1+t)) l (𝓝 0) := by
    have hu := hμ.sub_const 1
    rw [sub_self] at hu
    have hd := ((hH.add (hb.mul he)).sub (small_mul hx hu)).div_const (1+t)
    simp only [mul_zero,add_zero,sub_zero,zero_div] at hd
    apply hd.congr'
    filter_upwards [hbe] with i hi'
    change (N i*shift t (q i)+b i*(N i*e i)-((q i).1.1-1)*x i)/(1+t) = _
    unfold shift x
    rw [← hi']
    have ht₀ : 0 < 1+t := by linarith [ht.1]
    field_simp
    ring
  have hscale : Tendsto (fun i ↦ N i*((q i).1.2-1) - t*x i/(1+t)) l (𝓝 0) := by
    have hd := hH.sub (hloc.const_mul t)
    rw [mul_zero,sub_zero] at hd
    apply hd.congr
    intro i
    unfold shift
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
  have h0 := hclear.prodMk_nhds ((tendsto_const_nhds (x:=(0:ℝ))).prodMk_nhds
    (hloc.prodMk_nhds (hscale.prodMk_nhds hshape)))
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  simpa only [Function.comp_apply,spanReport,spanStat,Prod.mk_sub_mk,sub_self,
    q,N,x,b,not_lt] using! highProbability_iff.mp (Metric.tendsto_nhds.mp h0 ε hε)

end Asymptotics.FKMLContact
