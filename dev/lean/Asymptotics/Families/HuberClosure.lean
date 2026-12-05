module

public import Asymptotics.Families.HuberRegularBase
public import Asymptotics.Families.BetaPrimeCommon
import all UnivariateML.Family.LocScaleHuber
import all UnivariateML.Family.Huber

set_option linter.style.header false

/-! # Effective-scale compactification of the Huber family -/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.HuberRegular

open UnivariateML.Huber (rho rho_eq_piecewise clip)
open UnivariateML.LocScaleHuber (normalizer normalizer_pos normalizer_hasDerivAt
  normalizer_atTop normalizer_mul_at_zero rho_laplace_bounds rho_nonneg)

noncomputable def shape (c : ℝ) : ℝ := c/(1+c)
noncomputable def cut (t : ℝ) : ℝ := t/(1-t)
noncomputable def width (c : ℝ) : ℝ := min 1 c

theorem shape_mem {c : ℝ} (hc : 0<c) : shape c∈Ioo (0:ℝ) 1 := by
  constructor
  · exact div_pos hc (by linarith)
  · exact (div_lt_one (by linarith : 0<1+c)).mpr (by linarith)

theorem cut_pos {t : ℝ} (ht : t∈Ioo (0:ℝ) 1) : 0<cut t :=
  div_pos ht.1 (sub_pos.mpr ht.2)

theorem width_pos {c : ℝ} (hc : 0<c) : 0<width c := lt_min one_pos hc

theorem cut_shape {c : ℝ} (hc : 0<c) : cut (shape c)=c := by
  unfold cut shape
  field_simp
  ring

theorem shape_cut {t : ℝ} (ht : t∈Ioo (0:ℝ) 1) : shape (cut t)=t := by
  unfold shape cut
  field_simp [show 1-t≠0 by linarith [ht.2]]
  ring

theorem cut_zero_limit : Tendsto cut (𝓝[>] (0:ℝ)) (𝓝 0) := by
  have hc : ContinuousAt cut 0 := by unfold cut; fun_prop (disch := norm_num)
  simpa [cut] using hc.tendsto.mono_left nhdsWithin_le_nhds

theorem cut_one_limit : Tendsto cut (𝓝[<] (1:ℝ)) atTop := by
  have h : Tendsto (fun t : ℝ ↦ 1-t) (𝓝[<] 1) (𝓝[>] 0) := by
    apply tendsto_nhdsWithin_of_tendsto_nhds_of_eventually_within
    · have hc : Continuous (fun t : ℝ ↦ 1-t) := by fun_prop
      simpa using (hc.continuousAt (x := (1:ℝ))).tendsto.mono_left (show 𝓝[<] (1:ℝ)≤𝓝 1 from nhdsWithin_le_nhds)
    · filter_upwards [self_mem_nhdsWithin] with t ht
      exact sub_pos.mpr ht
  have ht : Tendsto (fun t : ℝ ↦ t) (𝓝[<] 1) (𝓝 1) := nhdsWithin_le_nhds
  have h' := ht.pos_mul_atTop one_pos (tendsto_inv_nhdsGT_zero.comp h)
  exact h'.congr (fun _ ↦ (div_eq_mul_inv _ _).symm)

noncomputable def normExt (t : ℝ) : ℝ :=
  if t=0 then 2 else if t=1 then sqrt (2*π) else width (cut t)*normalizer (cut t)

noncomputable def lossExt (t z : ℝ) : ℝ :=
  if t=0 then |z| else if t=1 then z^2/2 else rho (cut t) (z/width (cut t))

theorem normExt_pos {t : ℝ} (ht : t∈Icc (0:ℝ) 1) : 0<normExt t := by
  by_cases h0 : t=0
  · simp [normExt,h0]
  · by_cases h1 : t=1
    · simp [normExt,h1]
      positivity
    · rw [normExt,if_neg h0,if_neg h1]
      have ht' : 0<cut t := cut_pos ⟨lt_of_le_of_ne ht.1 (Ne.symm h0),lt_of_le_of_ne ht.2 h1⟩
      exact mul_pos (width_pos ht') (normalizer_pos ht')

theorem normExt_continuousOn : ContinuousOn normExt (Icc (0:ℝ) 1) := by
  intro t ht
  have he : Icc (0:ℝ) 1=insert 0 (insert 1 (Ioo 0 1)) := by
    ext x
    simp [le_iff_lt_or_eq]
  rw [he,continuousWithinAt_insert,continuousWithinAt_insert]
  by_cases h0 : t=0
  · subst t
    have htend : Tendsto cut (𝓝[Ioo (0:ℝ) 1] 0) (𝓝[>] 0) := by
      apply tendsto_nhdsWithin_of_tendsto_nhds_of_eventually_within
      · exact cut_zero_limit.mono_left (nhdsWithin_mono _ Ioo_subset_Ioi_self)
      · filter_upwards [self_mem_nhdsWithin] with t ht
        exact cut_pos ht
    have hlim := normalizer_mul_at_zero.comp htend
    change Tendsto normExt _ (𝓝 (normExt 0))
    rw [show normExt 0=2 by simp [normExt]]
    refine hlim.congr' ?_
    filter_upwards [self_mem_nhdsWithin,htend.eventually
      (show Iio (1:ℝ)∈𝓝[>] 0 from mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds zero_lt_one))] with t ht hc
    rw [normExt,if_neg ht.1.ne',if_neg ht.2.ne,width,min_eq_right hc.le]
    rfl
  · by_cases h1 : t=1
    · subst t
      have htend : Tendsto cut (𝓝[Ioo (0:ℝ) 1] 1) atTop := cut_one_limit.mono_left (nhdsWithin_mono (1:ℝ) Ioo_subset_Iio_self)
      have hlim := normalizer_atTop.comp htend
      change Tendsto normExt _ (𝓝 (normExt 1))
      rw [show normExt 1=sqrt (2*π) by simp [normExt]]
      refine hlim.congr' ?_
      filter_upwards [self_mem_nhdsWithin (s:=Ioo (0:ℝ) 1) (a:=1),htend.eventually_ge_atTop 1] with t ht hc
      rw [normExt,if_neg ht.1.ne',if_neg ht.2.ne,width,min_eq_left hc,one_mul]
      rfl
    · have ht' : t∈Ioo (0:ℝ) 1 := ⟨lt_of_le_of_ne ht.1 (Ne.symm h0),lt_of_le_of_ne ht.2 h1⟩
      have hc : ContinuousAt cut t := by
        unfold cut
        fun_prop (disch := linarith [ht'.2])
      have hn := (normalizer_hasDerivAt (cut_pos ht')).continuousAt.comp' hc
      have hw : ContinuousAt (fun t ↦ width (cut t)) t := continuousAt_const.min hc
      have h := hw.mul hn
      apply h.continuousWithinAt.congr_of_mem _ ht'
      intro s hs
      rw [normExt,if_neg hs.1.ne',if_neg hs.2.ne]
      rfl

theorem lossExt_continuousOn : ContinuousOn (fun q : ℝ×ℝ ↦ lossExt q.1 q.2)
    (Icc (0:ℝ) 1 ×ˢ (univ:Set ℝ)) := by
  let U : Set (ℝ×ℝ) := Ioo (0:ℝ) 1 ×ˢ univ
  let A : Set (ℝ×ℝ) := ({0}:Set ℝ) ×ˢ univ
  let B : Set (ℝ×ℝ) := ({1}:Set ℝ) ×ˢ univ
  have hset : Icc (0:ℝ) 1 ×ˢ (univ:Set ℝ)=A∪B∪U := by
    ext q
    simp [A,B,U,le_iff_lt_or_eq,eq_comm]
    constructor
    · rintro ⟨h0,h1⟩; rcases h0 with h0|h0 <;> rcases h1 with h1|h1 <;> aesop
    · rintro ((h0|h1)|⟨h0,h1⟩) <;> simp_all
  intro q hq
  rw [hset,continuousWithinAt_union,continuousWithinAt_union]
  refine ⟨⟨?_,?_⟩,?_⟩
  · by_cases h : q.1=0
    · apply (continuous_abs.comp continuous_snd).continuousAt.continuousWithinAt.congr
      · intro w hw
        rw [lossExt,if_pos (show w.1=0 from hw.1)]
        rfl
      · rw [lossExt,if_pos h]
        rfl
    · have hclosed : IsClosed A := isClosed_singleton.prod isClosed_univ
      have hn : q∉closure A := by rw [hclosed.closure_eq]; exact fun hh ↦ h hh.1
      rw [ContinuousWithinAt,notMem_closure_iff_nhdsWithin_eq_bot.mp hn]
      exact tendsto_bot
  · by_cases h : q.1=1
    · have hc : Continuous (fun w : ℝ×ℝ ↦ w.2^2/2) := (continuous_snd.pow 2).div_const _
      apply hc.continuousAt.continuousWithinAt.congr
      · intro w hw
        have hh : w.1=1 := hw.1
        simp [lossExt,hh]
      · simp [lossExt,h]
    · have hclosed : IsClosed B := isClosed_singleton.prod isClosed_univ
      have hn : q∉closure B := by rw [hclosed.closure_eq]; exact fun hh ↦ h hh.1
      rw [ContinuousWithinAt,notMem_closure_iff_nhdsWithin_eq_bot.mp hn]
      exact tendsto_bot
  · have ht : Tendsto (Prod.fst : ℝ×ℝ→ℝ) (𝓝[U] q) (𝓝[Ioo (0:ℝ) 1] q.1) := by
      apply tendsto_nhdsWithin_of_tendsto_nhds_of_eventually_within
      · exact continuous_fst.continuousAt.tendsto.mono_left nhdsWithin_le_nhds
      · filter_upwards [self_mem_nhdsWithin] with w hw
        exact hw.1
    have hz : Tendsto (Prod.snd : ℝ×ℝ→ℝ) (𝓝[U] q) (𝓝 q.2) :=
      continuous_snd.continuousAt.tendsto.mono_left nhdsWithin_le_nhds
    by_cases h0 : q.1=0
    · rw [h0] at ht
      have hc := cut_zero_limit.comp (ht.mono_right (nhdsWithin_mono _ Ioo_subset_Ioi_self))
      have hl := hz.abs.sub ((hc.pow 2).div_const 2)
      simp only [zero_pow (by decide : (2:ℕ)≠0),zero_div,sub_zero] at hl
      change Tendsto (fun w : ℝ×ℝ ↦ lossExt w.1 w.2) _ (𝓝 (lossExt q.1 q.2))
      rw [lossExt,if_pos h0]
      apply tendsto_of_tendsto_of_tendsto_of_le_of_le' hl hz.abs
      · filter_upwards [self_mem_nhdsWithin (s:=U) (a:=q),hc.eventually (Iio_mem_nhds zero_lt_one)] with w hw hc'
        have hv := cut_pos hw.1
        have he : cut w.1*|w.2/cut w.1|=|w.2| := by rw [abs_div,abs_of_pos hv]; field_simp
        change |w.2|-(cut w.1)^2/2≤lossExt w.1 w.2
        rw [lossExt,if_neg hw.1.1.ne',if_neg hw.1.2.ne,width,min_eq_right (show cut w.1≤1 from hc'.le)]
        simpa only [he] using (rho_laplace_bounds (z:=w.2/cut w.1) hv.le).1
      · filter_upwards [self_mem_nhdsWithin (s:=U) (a:=q),hc.eventually (Iio_mem_nhds zero_lt_one)] with w hw hc'
        have hv := cut_pos hw.1
        have he : cut w.1*|w.2/cut w.1|=|w.2| := by rw [abs_div,abs_of_pos hv]; field_simp
        change lossExt w.1 w.2≤|w.2|
        rw [lossExt,if_neg hw.1.1.ne',if_neg hw.1.2.ne,width,min_eq_right (show cut w.1≤1 from hc'.le)]
        simpa only [he] using (rho_laplace_bounds (z:=w.2/cut w.1) hv.le).2
    · by_cases h1 : q.1=1
      · rw [h1] at ht
        have hc := cut_one_limit.comp (ht.mono_right (nhdsWithin_mono _ Ioo_subset_Iio_self))
        have hlim := (hz.pow 2).div_const 2
        change Tendsto (fun w : ℝ×ℝ ↦ lossExt w.1 w.2) _ (𝓝 (lossExt q.1 q.2))
        rw [h1]
        simp only [lossExt,one_ne_zero,if_false,if_true]
        refine hlim.congr' ?_
        filter_upwards [self_mem_nhdsWithin (s:=U) (a:=q),hc.eventually_ge_atTop 1,
          hc.eventually_ge_atTop (|q.2|+1),hz.abs.eventually (Iio_mem_nhds (lt_add_one |q.2|))]
          with w hw hc1 hca hza
        change w.2^2/2=lossExt w.1 w.2
        rw [lossExt,if_neg hw.1.1.ne',if_neg hw.1.2.ne,width,min_eq_left (show 1≤cut w.1 from hc1),div_one,
          rho_eq_piecewise (zero_le_one.trans (show 1≤cut w.1 from hc1)),if_pos ((show |w.2| < |q.2|+1 from hza).le.trans (show |q.2|+1≤cut w.1 from hca))]
      · have ht' : q.1∈Ioo (0:ℝ) 1 := ⟨lt_of_le_of_ne hq.1.1 (Ne.symm h0),lt_of_le_of_ne hq.1.2 h1⟩
        have hc : ContinuousAt (fun w : ℝ×ℝ ↦ cut w.1) q := by
          unfold cut
          exact continuous_fst.continuousAt.div (continuousAt_const.sub continuous_fst.continuousAt)
            (sub_ne_zero.mpr (Ne.symm h1))
        have hw : ContinuousAt (fun w : ℝ×ℝ ↦ width (cut w.1)) q := continuousAt_const.min hc
        have hr := continuous_snd.continuousAt.div hw (width_pos (cut_pos ht')).ne'
        have hρ : Continuous (fun z : ℝ×ℝ ↦ rho z.1 z.2) := by unfold rho clip; fun_prop
        have h := hρ.continuousAt.comp' (f:=fun w : ℝ×ℝ ↦ (cut w.1,w.2/width (cut w.1))) (hc.prodMk hr)
        apply h.continuousWithinAt.congr_of_mem _ (show q∈U from ⟨ht',mem_univ _⟩)
        intro w hw
        rw [lossExt,if_neg hw.1.1.ne',if_neg hw.1.2.ne]

theorem lossExt_lower {t : ℝ} (ht : t∈Icc (0:ℝ) 1) (z : ℝ) :
    |z|-1/2≤lossExt t z := by
  by_cases h0 : t=0
  · simp [lossExt,h0]
  · by_cases h1 : t=1
    · simp [lossExt,h1]
      nlinarith [sq_abs z,sq_nonneg (|z|-1)]
    · have hc : 0<cut t := cut_pos ⟨lt_of_le_of_ne ht.1 (Ne.symm h0),lt_of_le_of_ne ht.2 h1⟩
      rw [lossExt,if_neg h0,if_neg h1,width]
      by_cases h : cut t≤1
      · rw [min_eq_right h]
        have he : cut t*|z/cut t|=|z| := by rw [abs_div,abs_of_pos hc]; field_simp
        have hh := (rho_laplace_bounds (z:=z/cut t) hc.le).1
        rw [he] at hh
        nlinarith [sq_nonneg (cut t),mul_nonneg hc.le (sub_nonneg.mpr h)]
      · rw [min_eq_left (le_of_not_ge h),div_one]
        have hh := le_of_not_ge h
        by_cases hz : 0≤z
        · rw [abs_of_nonneg hz]
          have hmem : (1:ℝ)∈Icc (-cut t) (cut t) := ⟨by linarith,hh⟩
          simpa using UnivariateML.Huber.support hc.le hmem z
        · rw [abs_of_neg (lt_of_not_ge hz)]
          have hmem : (-1:ℝ)∈Icc (-cut t) (cut t) := ⟨by linarith,by linarith⟩
          have hh := UnivariateML.Huber.support hc.le hmem z
          linarith

theorem normExt_lower : ∃ N>0, ∀ t∈Icc (0:ℝ) 1,N≤normExt t := by
  obtain ⟨t,ht,hmin⟩ := isCompact_Icc.exists_isMinOn
    (show (Icc (0:ℝ) 1).Nonempty from ⟨0,by norm_num⟩) normExt_continuousOn
  exact ⟨_,normExt_pos ht,fun u hu ↦ hmin hu⟩

def chartDomain : Set V := StudentSmallDf.closedDomain 1

noncomputable def chart (p : V) : V :=
  WithLp.toLp 2 ![p 0,log (p 1/width (p 2)),shape (p 2)]

noncomputable def report (q : V) : V :=
  WithLp.toLp 2 ![q 0,exp (q 1)*width (cut (q 2)),cut (q 2)]

noncomputable def chartLog (x : ℝ) (q : V) : ℝ :=
  -q 1-log (normExt (q 2))-lossExt (q 2) ((x-q 0)*exp (-q 1))

noncomputable def chartDensity (x : ℝ) (q : V) : ℝ := exp (chartLog x q)

theorem chart_mem {p : V} (hp : p∈domain) : chart p∈chartDomain :=
  ⟨(shape_mem hp.2).1.le,(shape_mem hp.2).2.le⟩

theorem chartLog_eq (x : ℝ) {p : V} (hp : p∈domain) :
    chartLog x (chart p)=logDensity x p := by
  have hc := hp.2
  have hs := hp.1
  have hw := width_pos hc
  have hsh := shape_mem hc
  unfold chartLog logDensity
  change -log (p 1/width (p 2))-log (normExt (shape (p 2)))-
    lossExt (shape (p 2)) ((x-p 0)*exp (-log (p 1/width (p 2)))) = _
  rw [normExt,lossExt,if_neg hsh.1.ne',if_neg hsh.2.ne,if_neg hsh.1.ne',if_neg hsh.2.ne,cut_shape hc,
    exp_neg,exp_log (div_pos hs hw)]
  have he : (x-p 0)*(p 1/width (p 2))⁻¹/width (p 2)=z x p := by unfold z; field_simp [hw.ne',hs.ne'] <;> ring
  rw [he,log_mul hw.ne' (normalizer_pos hc).ne',log_div hs.ne' hw.ne',log_mul hs.ne' (normalizer_pos hc).ne']
  ring

theorem report_mem {q : V} (hq : q 2∈Ioo (0:ℝ) 1) : report q∈domain :=
  ⟨mul_pos (exp_pos _) (width_pos (cut_pos hq)),cut_pos hq⟩

theorem report_chart {p : V} (hp : p∈domain) : report (chart p)=p := by
  ext i
  fin_cases i
  · rfl
  · change exp (log (p 1/width (p 2)))*width (cut (shape (p 2)))=p 1
    rw [cut_shape hp.2,exp_log (div_pos hp.1 (width_pos hp.2)),div_mul_cancel₀ _ (width_pos hp.2).ne']
  · exact cut_shape hp.2

theorem chart_report {q : V} (hq : q 2∈Ioo (0:ℝ) 1) : chart (report q)=q := by
  ext i
  fin_cases i
  · rfl
  · change log (exp (q 1)*width (cut (q 2))/width (cut (q 2)))=q 1
    rw [mul_div_cancel_right₀ _ (width_pos (cut_pos hq)).ne',log_exp]
  · exact shape_cut hq

theorem chartLog_continuousOn (x : ℝ) : ContinuousOn (chartLog x) chartDomain := by
  have hc (i : Fin 3) := PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) i
  have ht : MapsTo (fun q : V ↦ q 2) chartDomain (Icc (0:ℝ) 1) := fun q hq ↦ hq
  have hl := (normExt_continuousOn.log (fun t ht ↦ (normExt_pos ht).ne')).comp (hc 2).continuousOn ht
  have hz : Continuous (fun q : V ↦ (x-q 0)*exp (-q 1)) :=
    (continuous_const.sub (hc 0)).mul (hc 1).neg.rexp
  have hr := lossExt_continuousOn.comp ((hc 2).continuousOn.prodMk hz.continuousOn)
    (fun q hq ↦ ⟨ht hq,mem_univ _⟩)
  exact (((hc 1).neg.continuousOn).sub hl).sub hr

theorem chartLog_continuous {q : V} (hq : q∈chartDomain) : Continuous (fun x ↦ chartLog x q) := by
  have hz : Continuous (fun x : ℝ ↦ (x-q 0)*exp (-q 1)) := (continuous_id.sub continuous_const).mul continuous_const
  have h := lossExt_continuousOn.comp_continuous (continuous_const.prodMk hz)
    (fun x ↦ ⟨hq,mem_univ _⟩)
  exact continuous_const.sub h

theorem chart_log_upper : ∃ B, ∀ x q, q∈chartDomain →
    chartLog x q≤B-q 1-StudentSmallDf.tailPenalty x q := by
  obtain ⟨N,hN,hNmin⟩ := normExt_lower
  refine ⟨-log N+2*log 2,fun x q hq ↦ ?_⟩
  let y := (x-q 0)*exp (-q 1)
  have hL := lossExt_lower hq y
  have hlog := log_le_log hN (hNmin (q 2) hq)
  have hpen : StudentSmallDf.tailPenalty x q≤|y|-1+2*log 2 := by
    unfold StudentSmallDf.tailPenalty
    change log (1+y^2/2)≤_
    have h := log_le_log (show 0<1+y^2/2 by positivity)
      (show 1+y^2/2≤(1+|y|)^2 by nlinarith [sq_abs y,abs_nonneg y])
    rw [log_pow] at h
    norm_num at h
    have hh := log_le_sub_one_of_pos (show 0<(1+|y|)/2 by positivity)
    rw [log_div (by positivity) (by norm_num : (2:ℝ)≠0)] at hh
    linarith
  change -q 1-log (normExt (q 2))-lossExt (q 2) y≤_
  linarith [hL,hlog,hpen]

theorem physical_nuisance_upper : ∃ B, ∀ x p, p∈domain →
    logDensity x p≤B-(chart p) 1-StudentSmallDf.tailPenalty x (chart p) := by
  obtain ⟨B,hB⟩ := chart_log_upper
  exact ⟨B,fun x p hp ↦ (chartLog_eq x hp).symm.le.trans (hB x (chart p) (chart_mem hp))⟩

theorem chartDensity_integral {q : V} (hq : q∈chartDomain) : (∫ x,chartDensity x q)=1 := by
  by_cases h0 : q 2=0
  · have hEq (x : ℝ) : chartDensity x q=(2*exp (q 1))⁻¹*exp (-|(x-q 0)*exp (-q 1)|) := by
      unfold chartDensity chartLog
      rw [h0,normExt,if_pos rfl,lossExt,if_pos rfl,exp_sub,exp_sub,exp_neg,exp_log two_pos]
      simp only [exp_neg]
      ring
    simp_rw [hEq]
    rw [integral_const_mul,integral_sub_right_eq_self (fun x ↦ exp (-|x*exp (-q 1)|)),
      ]
    change (2*exp (q 1))⁻¹*(∫ x,(fun z : ℝ ↦ exp (-|z|)) (x*exp (-q 1)))=1
    rw [Measure.integral_comp_mul_right (fun z : ℝ ↦ exp (-|z|)) (exp (-q 1)),abs_of_pos (inv_pos.mpr (exp_pos _)),smul_eq_mul]
    have hi : Integrable (fun x : ℝ ↦ exp (-|x|)) := by
      simpa using Asymptotics.Burr.integrable_abs_pow_exp 0 one_pos
    have hm := integral_add_compl (s:=Iic (0:ℝ)) measurableSet_Iic hi
    rw [compl_Iic] at hm
    have hf := integral_comp_neg_Iic (0:ℝ) (fun x : ℝ ↦ exp (-|x|))
    simp only [abs_neg,neg_zero] at hf
    rw [hf] at hm
    have hright : (∫ x in Ioi (0:ℝ),exp (-|x|))=1 := by
      rw [setIntegral_congr_fun measurableSet_Ioi (fun x hx ↦ by rw [abs_of_pos hx]),integral_exp_neg_Ioi_zero]
    rw [hright] at hm
    have him : (∫ x : ℝ,exp (-|x|))=2 := by linarith only [hm]
    rw [him,exp_neg,inv_inv]
    field_simp [(exp_pos (q 1)).ne']
  · by_cases h1 : q 2=1
    · have hEq (x : ℝ) : chartDensity x q=(sqrt (2*π)*exp (q 1))⁻¹*
          exp (-((x-q 0)*exp (-q 1))^2/2) := by
        unfold chartDensity chartLog
        rw [h1]
        simp only [normExt,lossExt,one_ne_zero,if_false,if_true]
        rw [exp_sub,exp_sub,exp_neg,exp_log (sqrt_pos.mpr (by positivity))]
        have he (z : ℝ) : exp (-z^2/2)=(exp (z^2/2))⁻¹ := by rw [show -z^2/2=-(z^2/2) by ring,exp_neg]
        rw [he]
        ring
      simp_rw [hEq]
      rw [integral_const_mul,integral_sub_right_eq_self (fun x ↦ exp (-(x*exp (-q 1))^2/2)),
        ]
      change (sqrt (2*π)*exp (q 1))⁻¹*(∫ x,(fun z : ℝ ↦ exp (-z^2/2)) (x*exp (-q 1)))=1
      rw [Measure.integral_comp_mul_right (fun z : ℝ ↦ exp (-z^2/2)) (exp (-q 1)),abs_of_pos (inv_pos.mpr (exp_pos _)),smul_eq_mul]
      have hh : (∫ x : ℝ,exp (-x^2/2))=sqrt (2*π) := by
        convert integral_gaussian (b:=1/2) using 1
        · apply integral_congr_ae; filter_upwards [] with x; congr 1; ring
        · congr 1; ring
      rw [hh,exp_neg,inv_inv]
      field_simp [(sqrt_pos.mpr (by positivity : 0<2*π)).ne',(exp_pos (q 1)).ne']
    · have ht : q 2∈Ioo (0:ℝ) 1 := ⟨lt_of_le_of_ne hq.1 (Ne.symm h0),lt_of_le_of_ne hq.2 h1⟩
      have hp := report_mem ht
      have he (x : ℝ) : chartDensity x q=density x (report q) := by
        unfold chartDensity density
        rw [← chartLog_eq x hp,chart_report ht]
      simp_rw [he]
      exact density_integral hp

theorem rho_zero {c : ℝ} (hc : 0≤c) : rho c 0=0 := by
  rw [rho_eq_piecewise hc]
  simp [hc]

theorem rho_positive {c z : ℝ} (hc : 0<c) (hz : z≠0) : 0<rho c z := by
  rw [rho_eq_piecewise hc.le]
  split_ifs with h
  · positivity
  · have hh : c < |z| := lt_of_not_ge h
    exact mul_pos hc (by linarith)

theorem lossExt_zero {t : ℝ} (ht : t∈Icc (0:ℝ) 1) : lossExt t 0=0 := by
  by_cases h0 : t=0
  · simp [lossExt,h0]
  · by_cases h1 : t=1
    · simp [lossExt,h1]
    · have hc := cut_pos ⟨lt_of_le_of_ne ht.1 (Ne.symm h0),lt_of_le_of_ne ht.2 h1⟩
      simp [lossExt,h0,h1,rho_zero hc.le]

theorem lossExt_positive {t z : ℝ} (ht : t∈Icc (0:ℝ) 1) (hz : z≠0) : 0<lossExt t z := by
  by_cases h0 : t=0
  · simpa [lossExt,h0] using abs_pos.mpr hz
  · by_cases h1 : t=1
    · rw [lossExt,if_neg h0,if_pos h1]; positivity
    · have hc := cut_pos ⟨lt_of_le_of_ne ht.1 (Ne.symm h0),lt_of_le_of_ne ht.2 h1⟩
      rw [lossExt,if_neg h0,if_neg h1]
      exact rho_positive hc (div_ne_zero hz (width_pos hc).ne')

theorem physical_peak {p : V} (hp : p∈domain) {x : ℝ} (hx : x≠p 0) :
    logDensity x p<logDensity (p 0) p := by
  unfold logDensity z
  rw [sub_self,zero_div,rho_zero hp.2.le]
  linarith [rho_positive hp.2 (div_ne_zero (sub_ne_zero.mpr hx) hp.1.ne')]

theorem chart_peak {p : V} (hp : p∈chartDomain) {x : ℝ} (hx : x≠p 0) :
    chartLog x p<chartLog (p 0) p := by
  unfold chartLog
  rw [sub_self,zero_mul,lossExt_zero hp]
  linarith [lossExt_positive hp (mul_ne_zero (sub_ne_zero.mpr hx) (exp_pos (-p 1)).ne')]

theorem physical_contrast {p : V} (hp : p∈domain) (x : ℝ) :
    logDensity (p 0) p-logDensity (p 0+x) p=rho (p 2) (x/p 1) := by
  unfold logDensity z
  rw [sub_self,zero_div,rho_zero hp.2.le,add_sub_cancel_left]
  ring

theorem chart_contrast {p : V} (hp : p∈chartDomain) (x : ℝ) :
    chartLog (p 0) p-chartLog (p 0+x) p=lossExt (p 2) (x*exp (-p 1)) := by
  unfold chartLog
  rw [sub_self,zero_mul,lossExt_zero hp,add_sub_cancel_left]
  ring

theorem physical_identifiable {p q : V} (hp : p∈domain) (hq : q∈domain)
    (he : ∀ x,logDensity x p=logDensity x q) : p=q := by
  have hm : p 0=q 0 := by
    by_contra h
    have h1 := physical_peak hp (Ne.symm h)
    have h2 := physical_peak hq h
    rw [he (q 0),he (p 0)] at h1
    exact (not_lt_of_ge h2.le) h1
  have hC (x : ℝ) : rho (p 2) (x/p 1)=rho (q 2) (x/q 1) := by
    rw [← physical_contrast hp,← physical_contrast hq,hm,he,he]
  let d := min (p 1*p 2) (q 1*q 2)/2
  have hd : 0<d := half_pos (lt_min (mul_pos hp.1 hp.2) (mul_pos hq.1 hq.2))
  have hpd : d/p 1≤p 2 := (div_le_iff₀ hp.1).mpr (by dsimp [d]; linarith [min_le_left (p 1*p 2) (q 1*q 2),mul_pos hp.1 hp.2])
  have hqd : d/q 1≤q 2 := (div_le_iff₀ hq.1).mpr (by dsimp [d]; linarith [min_le_right (p 1*p 2) (q 1*q 2),mul_pos hq.1 hq.2])
  have hh := hC d
  rw [rho_eq_piecewise hp.2.le,rho_eq_piecewise hq.2.le,abs_of_pos (div_pos hd hp.1),
    abs_of_pos (div_pos hd hq.1),if_pos hpd,if_pos hqd] at hh
  have hs : p 1=q 1 := by
    have h := (sq_eq_sq₀ (div_pos hd hp.1).le (div_pos hd hq.1).le).mp (by linarith only [hh])
    apply inv_injective
    rw [div_eq_mul_inv,div_eq_mul_inv] at h
    exact mul_left_cancel₀ hd.ne' h
  let R := max (p 1*p 2) (q 1*q 2)+1
  have hR : 0<R := by dsimp [R]; linarith [le_max_left (p 1*p 2) (q 1*q 2),mul_pos hp.1 hp.2]
  have htail (x : ℝ) (hx : R≤x) :
      p 2*(x/p 1-p 2/2)=q 2*(x/q 1-q 2/2) := by
    have hx' : 0<x := hR.trans_le hx
    have hpc : p 2<x/p 1 := (lt_div_iff₀ hp.1).mpr (by dsimp [R] at hx; nlinarith only [hx,le_max_left (p 1*p 2) (q 1*q 2)])
    have hqc : q 2<x/q 1 := (lt_div_iff₀ hq.1).mpr (by dsimp [R] at hx; nlinarith only [hx,le_max_right (p 1*p 2) (q 1*q 2)])
    have hh := hC x
    rw [rho_eq_piecewise hp.2.le,rho_eq_piecewise hq.2.le,abs_of_pos (div_pos hx' hp.1),
      abs_of_pos (div_pos hx' hq.1),if_neg (not_le.mpr hpc),if_neg (not_le.mpr hqc)] at hh
    exact hh
  have h0 := htail R le_rfl
  have h1 := htail (R+1) (by linarith)
  rw [hs] at h0 h1
  have hshape : p 2=q 2 := by
    have h : p 2/q 1=q 2/q 1 := by linear_combination h1-h0
    exact (div_left_inj' hq.1.ne').mp h
  ext i
  fin_cases i <;> assumption

theorem chart_identifiable {p q : V} (hp : p∈domain) (hq : q∈chartDomain)
    (he : ∀ x,chartLog x q=logDensity x p) : q=chart p := by
  have hm : q 0=p 0 := by
    by_contra h
    have h1 := chart_peak hq (Ne.symm h)
    have h2 := physical_peak hp h
    rw [he (p 0),he (q 0)] at h1
    exact (not_lt_of_ge h2.le) h1
  have hC (x : ℝ) : lossExt (q 2) (x*exp (-q 1))=rho (p 2) (x/p 1) := by
    rw [← chart_contrast hq,← physical_contrast hp,hm,he,he]
  by_cases h0 : q 2=0
  · let d := p 1*p 2/3
    have hd : 0<d := by dsimp [d]; positivity [hp.1,hp.2]
    have hsmall (x : ℝ) (hx : 0<x) (hxd : x≤2*d) :
        x*exp (-q 1)=(x/p 1)^2/2 := by
      have h := hC x
      have hcore : x/p 1≤p 2 := (div_le_iff₀ hp.1).mpr (by dsimp [d] at hxd; nlinarith [mul_pos hp.1 hp.2])
      rw [h0,lossExt,if_pos rfl,abs_of_pos (mul_pos hx (exp_pos _)),
        rho_eq_piecewise hp.2.le,abs_of_pos (div_pos hx hp.1),if_pos hcore] at h
      exact h
    have h1 := hsmall d hd (by linarith)
    have h2 := hsmall (2*d) (by positivity) le_rfl
    have hsq : 0<(d/p 1)^2 := sq_pos_of_pos (div_pos hd hp.1)
    have hh : (2*d/p 1)^2=4*(d/p 1)^2 := by ring
    rw [hh] at h2
    exfalso
    nlinarith only [h1,h2,hsq]
  · by_cases h1 : q 2=1
    · let R := p 1*p 2+1
      have hR : 0<R := by dsimp [R]; positivity [hp.1,hp.2]
      have htail (x : ℝ) (hx : R≤x) :
          (x*exp (-q 1))^2/2=p 2*(x/p 1-p 2/2) := by
        have h := hC x
        have hx' := hR.trans_le hx
        have ht : p 2<x/p 1 := (lt_div_iff₀ hp.1).mpr (by dsimp [R] at hx; linarith)
        rw [h1,lossExt,if_neg one_ne_zero,if_pos rfl,rho_eq_piecewise hp.2.le,
          abs_of_pos (div_pos hx' hp.1),if_neg (not_le.mpr ht)] at h
        exact h
      have h0 := htail R le_rfl
      have h1' := htail (R+1) (by linarith)
      have h2 := htail (R+2) (by linarith)
      have hE : 0<exp (-q 1)^2 := by positivity
      have hz : exp (-q 1)^2=0 := by linear_combination h2-2*h1'+h0
      exfalso
      linarith
    · have ht : q 2∈Ioo (0:ℝ) 1 := ⟨lt_of_le_of_ne hq.1 (Ne.symm h0),lt_of_le_of_ne hq.2 h1⟩
      have h := report_mem ht
      have he' (x : ℝ) : logDensity x (report q)=logDensity x p := by
        rw [← chartLog_eq x h,chart_report ht,he]
      have hEq := physical_identifiable h hp he'
      rw [← chart_report ht,hEq]

theorem chart_exp_envelope {K : Set V} (hK : IsCompact K) (hKD : K⊆chartDomain) :
    ∃ C a : ℝ,0<C ∧ 0<a ∧ ∀ x q,q∈K → chartDensity x q≤C*exp (-a*|x|) := by
  obtain ⟨N,hN,hNmin⟩ := normExt_lower
  obtain ⟨R₀,hR₀⟩ := hK.isBounded.exists_norm_le
  let R := |R₀|
  let a := exp (-R)
  let C := exp (R-log N+1/2+exp R*R)
  refine ⟨C,a,exp_pos _,exp_pos _,fun x q hq ↦ ?_⟩
  have hn := (hR₀ q hq).trans (le_abs_self R₀)
  have h0 := (PiLp.norm_apply_le q 0).trans hn
  have h1 := (PiLp.norm_apply_le q 1).trans hn
  rw [Real.norm_eq_abs] at h0 h1
  have hlo := exp_le_exp.mpr (show -R≤ -q 1 by linarith [(abs_le.mp h1).2])
  have hhi := exp_le_exp.mpr (show -q 1≤ R by linarith [(abs_le.mp h1).1])
  have hlog := log_le_log hN (hNmin _ (hKD hq))
  have hL := lossExt_lower (hKD hq) ((x-q 0)*exp (-q 1))
  rw [abs_mul,abs_of_pos (exp_pos _)] at hL
  have hdiff : exp (-R)*|x| - exp R*R ≤ |x-q 0| * exp (-q 1) := by
    have h := abs_sub_abs_le_abs_sub x (q 0)
    have h' := mul_le_mul_of_nonneg_right h (exp_pos (-q 1)).le
    have hh := mul_le_mul_of_nonneg_left hlo (abs_nonneg x)
    have hh' := mul_le_mul h0 hhi (exp_pos _).le (abs_nonneg R₀)
    nlinarith only [h',hh,hh']
  unfold chartDensity chartLog C a
  rw [← exp_add,exp_le_exp]
  linarith only [hL,hlog,hdiff,(abs_le.mp h1).1]

open BetaPrimeCommon (rootRatio)

theorem ratio_sq (x : ℝ) {p q : V} (hp : p∈domain) (hq : q∈chartDomain) :
    (rootRatio chartLog (chart p) q x)^2=chartDensity x q/density x p := by
  unfold rootRatio
  rw [← exp_nat_mul]
  norm_num only [Nat.cast_ofNat]
  rw [show (2:ℝ)*((chartLog x q-chartLog x (chart p))/2)=
    chartLog x q-chartLog x (chart p) by ring,exp_sub,chartLog_eq x hp]
  rfl

theorem ratio_sq_integrable {p q : V} (hp : p∈domain) (hq : q∈chartDomain) :
    Integrable (fun x ↦ (rootRatio chartLog (chart p) q x)^2) (law p) := by
  rw [integrable_law_iff]
  apply (Integrable.of_integral_ne_zero ((chartDensity_integral hq).trans_ne one_ne_zero)).congr
  filter_upwards [] with x
  rw [ratio_sq x hp hq]
  field_simp [(density_pos x p).ne']

theorem ratio_sq_mean {p q : V} (hp : p∈domain) (hq : q∈chartDomain) :
    (∫ x,(rootRatio chartLog (chart p) q x)^2 ∂law p)=1 := by
  rw [law,integral_withDensity_eq_integral_toReal_smul (density_continuous p).measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp_rw [ENNReal.toReal_ofReal (density_pos _ p).le,smul_eq_mul,ratio_sq _ hp hq]
  have he (x : ℝ) : density x p*(chartDensity x q/density x p)=chartDensity x q := by
    field_simp [(density_pos x p).ne']
  simp_rw [he]
  exact chartDensity_integral hq

theorem ratio_measurable {p q : V} (hp : p∈domain) (hq : q∈chartDomain) :
    Measurable (rootRatio chartLog (chart p) q) :=
  (((chartLog_continuous hq).sub (chartLog_continuous (chart_mem hp))).div_const 2).rexp.measurable

theorem ratio_integrable {p q : V} (hp : p∈domain) (hq : q∈chartDomain) :
    Integrable (rootRatio chartLog (chart p) q) (law p) := by
  letI := probability hp
  apply ((integrable_const 1).add (ratio_sq_integrable hp hq)).mono' (ratio_measurable hp hq).aestronglyMeasurable
  filter_upwards [] with x
  change ‖rootRatio chartLog (chart p) q x‖≤1+(rootRatio chartLog (chart p) q x)^2
  rw [Real.norm_of_nonneg (show 0≤rootRatio chartLog (chart p) q x from (exp_pos _).le)]
  nlinarith [sq_nonneg (rootRatio chartLog (chart p) q x-1)]

theorem ratio_strict {p q : V} (hp : p∈domain) (hq : q∈chartDomain) (hne : q≠chart p) :
    (∫ x,rootRatio chartLog (chart p) q x ∂law p)<1 := by
  letI := probability hp
  apply BetaPrimeCommon.rootRatio_integral_lt_one (ratio_integrable hp hq)
    (ratio_sq_integrable hp hq) (ratio_sq_mean hp hq)
  intro he
  have hac : (volume : Measure ℝ) ≪ law p := fun A hA ↦ (law_null_iff p A).mp hA
  have hc := (chartLog_continuous hq).ae_eq_iff_eq (μ:=volume) (chartLog_continuous (chart_mem hp))
  have hEq := hc.mp (hac.ae_eq he)
  apply hne
  apply chart_identifiable hp hq
  intro x
  rw [← chartLog_eq x hp]
  exact congrFun hEq x

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

set_option maxHeartbeats 800000 in
theorem compact_chart_excludes {p : V} (hp : p∈domain) (sample : IIDSample P (law p))
    {K A : Set V} (hK : IsCompact K) (hA : IsCompact A) (hAK : A⊆K)
    (hKD : K⊆chartDomain) (hpA : chart p∉A) :
    ∃ δ>0, Excludes P (meanGap sample chartLog (chart p)) A δ := by
  letI := probability hp
  obtain ⟨C,a,hC,ha,hD⟩ := chart_exp_envelope hK hKD
  let g (x : ℝ) := C*exp (-a*|x|)
  have hgi : Integrable g := by simpa [g] using (Asymptotics.Burr.integrable_abs_pow_exp 0 ha).const_mul C
  have hratio : Integrable (fun x ↦ g x/density x p) (law p) := by
    rw [integrable_law_iff]
    apply hgi.congr
    filter_upwards [] with x
    field_simp [(density_pos x p).ne']
  let R (x : ℝ) (q : V) := rootRatio chartLog (chart p) q x
  have htruth (x : ℝ) : R x (chart p)=1 := by simp [R,rootRatio]
  obtain ⟨δ,hδ,hE⟩ := compact_excludes_of_continuous sample hA hAK hpA
    (ratio_measurable hp (chart_mem hp)) (ratio_integrable hp (chart_mem hp))
    (fun q hq ↦ ratio_measurable hp (hKD hq)) (fun q hq ↦ ratio_integrable hp (hKD hq))
    (fun x ↦ (((chartLog_continuousOn x).sub continuousOn_const).div_const 2).rexp.mono hKD)
    (by
      intro q hq
      refine ⟨univ,fun x ↦ 1+g x/density x p,isOpen_univ,mem_univ q,
        (integrable_const 1).add hratio,?_⟩
      filter_upwards [] with x
      intro u hu
      have hh := div_le_div_of_nonneg_right (hD x u hu.1) (density_pos x p).le
      rw [← ratio_sq x hp (hKD hu.1)] at hh
      nlinarith [sq_nonneg (rootRatio chartLog (chart p) u x-1)])
    (fun q hq hn ↦ by
      have h := ratio_strict hp (hKD hq) hn
      change (∫ x,R x q ∂law p)<∫ x,R x (chart p) ∂law p
      simp only [htruth,integral_const,probReal_univ,one_smul]
      exact h)
  refine ⟨2*δ,by positivity,?_⟩
  obtain ⟨G,hG,hE⟩ := hE
  refine ⟨G,hG,fun n w hw q hq ↦ ?_⟩
  have h := hE n w hw q hq
  have hs : ∑ i ∈ Finset.range n, (chartLog (sample.obs i w) q-chartLog (sample.obs i w) (chart p))
      ≤ ∑ i ∈ Finset.range n, 2*(R (sample.obs i w) q-R (sample.obs i w) (chart p)) :=
    Finset.sum_le_sum fun i _ ↦ by
      have hh := add_one_le_exp ((chartLog (sample.obs i w) q-chartLog (sample.obs i w) (chart p))/2)
      unfold R rootRatio
      rw [sub_self,zero_div,exp_zero]
      linarith
  rw [← Finset.mul_sum,Finset.sum_sub_distrib,Finset.sum_sub_distrib] at hs
  have hb := mul_le_mul_of_nonneg_left hs (by positivity : 0≤(n:ℝ)⁻¹)
  unfold meanGap empiricalMean at h ⊢
  simp only [smul_eq_mul] at h ⊢
  nlinarith only [hb,h]

theorem nuisance_excludes {p : V} (hp : p∈domain) (sample : IIDSample P (law p)) :
    ∃ M H : ℝ,0≤M ∧ 0≤H ∧ Excludes P (meanGap sample logDensity p)
      (domain \ {q | |(chart q) 0|≤M ∧ |(chart q) 1|≤H}) 1 := by
  letI := probability hp
  obtain ⟨B,hB⟩ := physical_nuisance_upper
  obtain ⟨C,a,hC,ha,hD⟩ := density_exp_upper hp
  have hpeak (x : ℝ) : density x p≤C :=
    (hD x).trans (mul_le_of_le_one_right hC.le (exp_le_one_iff.mpr (by nlinarith [mul_nonneg ha.le (abs_nonneg x)])))
  obtain ⟨M,hM,hbulk⟩ := StudentNuisance.bulkWeight_mean (ν:=law p) (u:=7/8) (by norm_num)
  obtain ⟨d,hd,haway⟩ := StudentNuisance.awayWeight_mean hC
    (interval_bound hp hpeak) (u:=7/8) (by norm_num)
  exact StudentNuisance.nuisance_exclusion sample logDensity p domain chart
    (logDensity_continuous p).measurable (truth_log_integrable hp)
    (a₀:=1) one_pos (fun x q hq ↦ by simpa using hB x q hq)
    (b:=3/4) (e:=1/8) (by norm_num) (by norm_num) (by norm_num)
    hM hd (by norm_num at hbulk ⊢; exact hbulk)
    (fun m ↦ by norm_num at haway ⊢; exact haway m)

theorem report_continuousAt {q : V} (hq : q 2∈Ioo (0:ℝ) 1) : ContinuousAt report q := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).continuousAt.comp'
  apply continuousAt_pi.mpr
  have hc (i : Fin 3) : ContinuousAt (fun w : V ↦ w i) q := (PiLp.continuous_apply 2 _ i).continuousAt
  have hcut : ContinuousAt (fun w : V ↦ cut (w 2)) q := by
    unfold cut
    exact (hc 2).div (continuousAt_const.sub (hc 2)) (sub_ne_zero.mpr (Ne.symm hq.2.ne))
  intro i
  fin_cases i
  · exact hc 0
  · exact (hc 1).rexp.mul (continuousAt_const.min hcut)
  · exact hcut

theorem excludes_outside_ball {p : V} (hp : p∈domain) (sample : IIDSample P (law p))
    {r : ℝ} (hr : 0<r) :
    ∃ δ>0, Excludes P (meanGap sample logDensity p) (domain \ Metric.ball p r) δ := by
  obtain ⟨M,H,hM,hH,hE⟩ := nuisance_excludes hp sample
  let R := sqrt (M^2+H^2+1)
  let K : Set V := chartDomain ∩ Metric.closedBall 0 R
  have hK : IsCompact K := (isCompact_closedBall _ _).inter_left (StudentSmallDf.closedDomain_closed 1)
  have hKD : K⊆chartDomain := inter_subset_left
  have hc := (report_continuousAt (show (chart p) 2∈Ioo (0:ℝ) 1 from shape_mem hp.2)).tendsto
  have hpre := hc (Metric.ball_mem_nhds (report (chart p)) hr)
  obtain ⟨s,hs,hsball⟩ := Metric.mem_nhds_iff.mp hpre
  let A := K ∩ {q | s≤dist q (chart p)}
  have hA : IsCompact A := hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have hpA : chart p∉A := by
    intro h
    have hh : s≤dist (chart p) (chart p) := h.2
    simpa [not_le.mpr hs] using hh
  obtain ⟨δ,hδ,hsep⟩ := compact_chart_excludes hp sample hK hA inter_subset_left hKD hpA
  obtain ⟨G,hG,hsep⟩ := hsep
  have hcompact : Excludes P (meanGap sample logDensity p) {q ∈ domain | chart q∈A} δ := by
    refine ⟨G,hG,fun n w hw q hq ↦ ?_⟩
    have hh := hsep n w hw (chart q) hq.2
    unfold meanGap at hh ⊢
    simp_rw [chartLog_eq _ hp,chartLog_eq _ hq.1] at hh
    exact hh
  refine ⟨min 1 δ,lt_min one_pos hδ,(hE.union hcompact).mono ?_ le_rfl⟩
  intro q hq
  by_cases h : |(chart q) 0|≤M ∧ |(chart q) 1|≤H
  · apply Or.inr
    refine ⟨hq.1,?_⟩
    have ht := chart_mem hq.1
    have hnorm : ‖chart q‖≤R := by
      apply (Real.le_sqrt (norm_nonneg _) (by positivity)).mpr
      rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_three]
      have h0 := pow_le_pow_left₀ (abs_nonneg _) h.1 2
      have h1 := pow_le_pow_left₀ (abs_nonneg _) h.2 2
      have h2 := pow_le_pow_left₀ ht.1 ht.2 2
      simp only [sq_abs] at h0 h1
      nlinarith
    refine ⟨⟨ht,by simpa [Metric.mem_closedBall,dist_zero_right] using hnorm⟩,?_⟩
    by_contra! hlt
    have hh := hsball (show chart q∈Metric.ball (chart p) s from
      lt_of_not_ge (show ¬ s≤dist (chart q) (chart p) from hlt))
    have hphys : report (chart q)∈Metric.ball (report (chart p)) r := hh
    rw [report_chart hq.1,report_chart hp] at hphys
    exact hq.2 hphys
  · exact Or.inl ⟨hq.1,h⟩

end Asymptotics.HuberRegular
