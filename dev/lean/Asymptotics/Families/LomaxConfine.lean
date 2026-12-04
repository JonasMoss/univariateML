module

public import Asymptotics.Families.Lomax
public import Asymptotics.Families.BurrCommon
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.NormNum
import Mathlib.Tactic.FunProp
import Mathlib.Tactic.GCongr
import Mathlib.Tactic.LinearCombination
import Mathlib.MeasureTheory.Integral.DominatedConvergence

set_option linter.style.header false

public section

open Set Real MeasureTheory ProbabilityTheory Filter Topology
open scoped ENNReal

namespace Asymptotics.Lomax

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {p : ℝ × ℝ}

theorem excludes_small_product (hp : p ∈ domain) (s : IIDSample P (law p)) :
    ∃ m > 0, ∃ δ > 0, Excludes P (meanGap s logDensity p)
      {q ∈ domain | q.1*q.2 ≤ m} δ := by
  let := law_isProbabilityMeasure hp
  let a := ∫ x, logDensity x p ∂law p
  let m := exp (a-1)
  refine ⟨m, exp_pos _, ?_⟩
  apply excludes_of_envelope s (g := fun _ ↦ a-1)
    (measurable_logDensity p) (integrable_logDensity_truth hp)
    measurable_const (integrable_const _)
  · filter_upwards [law_support p] with x hx q hq
    have hb := BurrCommon.lomax_logDensity_le_product hq.1.1 hq.1.2 hx
    have hm := log_le_log (mul_pos hq.1.1 hq.1.2) hq.2
    rw [show log m = a-1 from log_exp _] at hm
    exact hb.trans hm
  · simp [a, Measure.real]

/-- Every positive open observation interval has positive mass. -/
theorem law_interval_pos (p : ℝ × ℝ) {a b : ℝ} (ha : 0 < a) (hab : a < b) :
    0 < law p (Ioo a b) := by
  refine bot_lt_iff_ne_bot.mpr ?_
  intro hz
  have hm : Measurable
      (fun x ↦ if 0 < x then ENNReal.ofReal (exp (logDensity x p)) else 0) :=
    Measurable.ite measurableSet_Ioi (measurable_logDensity p).exp.ennreal_ofReal measurable_const
  have h := (withDensity_apply_eq_zero hm).mp hz
  have he : {x | (if 0 < x then ENNReal.ofReal (exp (logDensity x p)) else 0) ≠ 0} ∩
      Ioo a b = Ioo a b := by
    ext x
    constructor
    · exact fun hx ↦ hx.2
    · intro hx
      refine ⟨?_,hx⟩
      have hxpos := ha.trans hx.1
      simp [hxpos, exp_pos]
  have hzero : volume (Ioo a b) = 0 := by rwa [he] at h
  exact (isOpen_Ioo.measure_pos (μ := (volume : Measure ℝ))
    (nonempty_Ioo.mpr hab)).ne' hzero

private noncomputable def base (x : ℝ) : ℝ := -1 - log x

private noncomputable def window (x : ℝ) : ℝ :=
  (Ioo (1 : ℝ) 2).indicator (fun _ ↦ 1) x

private theorem window_measurable : Measurable window :=
  measurable_const.indicator measurableSet_Ioo

private theorem window_integrable (hp : p ∈ domain) : Integrable window (law p) := by
  let := law_isProbabilityMeasure hp
  exact (integrable_const (1 : ℝ)).indicator measurableSet_Ioo

private theorem window_mean_pos (hp : p ∈ domain) :
    0 < ∫ x, window x ∂law p := by
  let := law_isProbabilityMeasure hp
  unfold window
  change 0 < ∫ x, (Ioo (1 : ℝ) 2).indicator (1 : ℝ → ℝ) x ∂law p
  rw [integral_indicator_one measurableSet_Ioo, Measure.real]
  exact ENNReal.toReal_pos (law_interval_pos p (by norm_num) (by norm_num)).ne'
    (measure_ne_top _ _)

private theorem base_integrable (hp : p ∈ domain) : Integrable base (law p) := by
  let := law_isProbabilityMeasure hp
  exact (integrable_const _).sub (integrable_log_observation hp)

private theorem base_measurable : Measurable base := measurable_const.sub measurable_log

/-- The shared upper envelope, improved by an arbitrarily large amount
on a fixed positive-mass observation window, gives uniform exclusion. -/
private theorem excludes_of_window (hp : p ∈ domain) (s : IIDSample P (law p))
    {S : Set (ℝ × ℝ)}
    (hb : ∀ q ∈ S, q ∈ domain)
    {C : ℝ}
    (hgap : (∫ x, base x ∂law p) - C * (∫ x, window x ∂law p) <
      ∫ x, logDensity x p ∂law p)
    (hwin : ∀ q ∈ S, ∀ x ∈ Ioo (1 : ℝ) 2, logDensity x q ≤ base x - C) :
    ∃ δ > 0, Excludes P (meanGap s logDensity p) S δ := by
  let := law_isProbabilityMeasure hp
  apply excludes_of_envelope s (g := fun x ↦ base x - C*window x)
    (measurable_logDensity p) (integrable_logDensity_truth hp)
    (base_measurable.sub (window_measurable.const_mul _))
    ((base_integrable hp).sub ((window_integrable hp).const_mul _))
  · filter_upwards [law_support p] with x hx q hq
    by_cases hw : x ∈ Ioo (1 : ℝ) 2
    · simpa [window,indicator_of_mem hw] using hwin q hq x hw
    · simpa [window,indicator_of_notMem hw,base] using
        (show logDensity x q ≤ -1 - log x from
          BurrCommon.lomax_logDensity_le (hb q hq).1 (hb q hq).2 hx)
  · rw [integral_sub (base_integrable hp) ((window_integrable hp).const_mul _),
      integral_const_mul]
    exact hgap

private theorem exists_window_gap (hp : p ∈ domain) :
    ∃ C > 0, (∫ x, base x ∂law p) - C * (∫ x, window x ∂law p) <
      ∫ x, logDensity x p ∂law p := by
  have h := window_mean_pos hp
  obtain ⟨C,hC⟩ := exists_gt (max 0 (((∫ x, base x ∂law p) -
    ∫ x, logDensity x p ∂law p) / (∫ x, window x ∂law p)))
  refine ⟨C, (le_max_left _ _).trans_lt hC, ?_⟩
  have hc := (div_lt_iff₀ h).mp ((le_max_right _ _).trans_lt hC)
  linarith

theorem excludes_large_rate (hp : p ∈ domain) (s : IIDSample P (law p)) :
    ∃ R > 0, ∃ δ > 0, Excludes P (meanGap s logDensity p)
      {q ∈ domain | R ≤ q.2} δ := by
  obtain ⟨C,hC,hgap⟩ := exists_window_gap hp
  let R := exp (exp C)
  refine ⟨R,exp_pos _, ?_⟩
  apply excludes_of_window hp s (S := {q ∈ domain | R ≤ q.2}) (fun q hq ↦ hq.1) hgap
  intro q hq x hx
  have hx' : 0 < x := by linarith [hx.1]
  have hb := BurrCommon.lomax_logDensity_le_large hq.1.1 hq.1.2 hx'
  have hq2 : 0 < q.2 := hq.1.2
  have hle : R ≤ 1+q.2*x := by
    have h := mul_le_mul_of_nonneg_left hx.1.le hq2.le
    linarith [hq.2,h]
  have h₁ := log_le_log (exp_pos (exp C)) hle
  change log R ≤ _ at h₁
  rw [show log R = exp C from log_exp _] at h₁
  have h₂ := log_le_log (exp_pos C) h₁
  rw [log_exp] at h₂
  unfold base
  change logDensity x q ≤ -1 - log x - log (log (1+q.2*x)) at hb
  linarith

theorem excludes_large_product_bounded_rate (hp : p ∈ domain) (s : IIDSample P (law p))
    {R : ℝ} (hR : 0 < R) :
    ∃ M > 0, ∃ δ > 0, Excludes P (meanGap s logDensity p)
      {q ∈ domain | q.2 ≤ R ∧ M ≤ q.1*q.2} δ := by
  obtain ⟨C,hC,hgap⟩ := exists_window_gap hp
  let c := (1+2*R)⁻¹ / 2
  have hc : 0 < c := by unfold c; positivity
  let M := max 1 ((log 2 + C - log c) / c)
  refine ⟨M, (show (0:ℝ)<1 by norm_num).trans_le (le_max_left _ _), ?_⟩
  apply excludes_of_window hp s (S := {q ∈ domain | q.2 ≤ R ∧ M ≤ q.1*q.2})
    (fun q hq ↦ hq.1) hgap
  intro q hq x hx
  have hx' : 0 < x := by linarith [hx.1]
  have hprod : 0 < q.1*q.2 := mul_pos hq.1.1 hq.1.2
  have hb := BurrCommon.lomax_logDensity_le_bounded_rate hq.1.1 hq.1.2 hx' hq.2.1
  have hratio : 2*c ≤ x / (1+R*x) := by
    unfold c
    have hd : 0 < 1+R*x := by positivity
    rw [show 2*((1+2*R)⁻¹/2) = (1+2*R)⁻¹ by ring, ← one_div]
    apply (div_le_div_iff₀ (by positivity) hd).mpr
    nlinarith [hx.1, mul_nonneg hR.le (sub_nonneg.mpr hx.1.le)]
  have hlog := log_le_sub_one_of_pos (mul_pos hc hprod)
  rw [log_mul hc.ne' hprod.ne'] at hlog
  have hM : log 2 + C - log c ≤ c*(q.1*q.2) := by
    have h := (le_max_right (1:ℝ) ((log 2 + C - log c)/c)).trans hq.2.2
    have hh := (div_le_iff₀ hc).mp h
    linarith
  have hlx := log_le_log hx' hx.2.le
  have hm := mul_le_mul_of_nonneg_left hratio hprod.le
  change logDensity x q ≤ log (q.1*q.2) - (q.1*q.2)*(x/(1+R*x)) at hb
  unfold base
  nlinarith only [hb,hm,hlog,hM,hlx]

/-- A finite integrable lower proxy for the first moment suffices to
separate the exponential face, even at truths with infinite mean. -/
private theorem exists_mean_proxy (hp : p ∈ domain) :
    ∃ t : ℝ, 0 < t ∧ t < p.1 ∧ t ≤ 1 ∧
      exp (-1 - (∫ x, logDensity x p ∂law p)) < t / (p.2*(p.1-t)) := by
  have hk : 0 < p.1 := hp.1
  have hr : 0 < p.2 := hp.2
  let B := exp p.1⁻¹ / p.1
  have hB : 0 < B := div_pos (exp_pos _) hk
  let a := p.1*B/(1+B)
  have ha : 0 < a := by unfold a; positivity
  have hak : a < p.1 := by
    apply (div_lt_iff₀ (by positivity : 0 < 1+B)).mpr
    nlinarith
  have ha1 : a < 1 := by
    apply (div_lt_iff₀ (by positivity : 0 < 1+B)).mpr
    by_cases h : p.1 ≤ 1
    · nlinarith [mul_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr h) hB.le]
    · have h' : 1 < p.1 := lt_of_not_ge h
      have hz : 0 < (p.1-1)/p.1 := div_pos (sub_pos.mpr h') hk
      have hne : (p.1-1)/p.1 ≠ 1 := by
        intro he
        have hh := (div_eq_iff hk.ne').mp he
        linarith
      have hh := log_lt_sub_one_of_pos hz hne
      have he : log ((p.1-1)/p.1) < -p.1⁻¹ := by
        calc
          _ < (p.1-1)/p.1-1 := hh
          _ = _ := by field_simp; ring
      have he' := exp_lt_exp.mpr he
      rw [exp_log hz,exp_neg] at he'
      rw [← one_div] at he'
      have he'' := (lt_div_iff₀ (exp_pos p.1⁻¹)).mp he'
      have hBineq : (p.1-1)*B < 1 := by
        dsimp [B]
        convert he'' using 1
        ring
      nlinarith only [hBineq]
  obtain ⟨t,hat,ht⟩ := exists_between (lt_min hak ha1)
  have htk := ht.trans_le (min_le_left _ _)
  have ht1 := ht.trans_le (min_le_right _ _)
  refine ⟨t,ha.trans hat,htk,ht1.le,?_⟩
  rw [mean_logDensity_truth hp]
  have he : -1-(log p.1+log p.2-(p.1+1)/p.1) = p.1⁻¹-log p.1-log p.2 := by
    field_simp
    ring
  rw [he,exp_sub,exp_sub,exp_log hk,exp_log hr]
  have h := (div_lt_iff₀ (by positivity : 0 < 1+B)).mp hat
  change B / p.2 < t / (p.2*(p.1-t))
  apply (div_lt_div_iff₀ hr (mul_pos hr (sub_pos.mpr htk))).mpr
  nlinarith only [h, mul_lt_mul_of_pos_left (show B*(p.1-t)<t by nlinarith only [h]) hr]

private theorem exists_ratio_mean (hp : p ∈ domain) :
    ∃ e > 0, Integrable (fun x : ℝ ↦ x/(1+e*x)) (law p) ∧
      exp (-1-(∫ x, logDensity x p ∂law p)) <
        ∫ x, x/(1+e*x) ∂law p := by
  let := law_isProbabilityMeasure hp
  have hr : 0 < p.2 := hp.2
  obtain ⟨t,ht,htk,ht1,hgap⟩ := exists_mean_proxy hp
  let f := fun x ↦ (exp (t*chart p x)-1)/p.2
  have hfi : Integrable f (law p) :=
    ((exponential_tilt hp htk).1.sub (integrable_const _)).div_const _
  have hfm : Measurable f :=
    (((measurable_chart p).const_mul t).exp.sub_const _).div_const _
  have hfmean : (∫ x, f x ∂law p) = t/(p.2*(p.1-t)) := by
    unfold f
    rw [integral_div,integral_sub (exponential_tilt hp htk).1 (integrable_const _),
      (exponential_tilt hp htk).2,integral_const]
    simp only [Measure.real,measure_univ,ENNReal.toReal_one,one_smul]
    field_simp
    ring
  have hbound (x : ℝ) (hx : 0 < x) : 0 ≤ f x ∧ f x ≤ x := by
    have hchart : 0 < chart p x := log_pos (by linarith [mul_pos hr hx])
    have he : exp (chart p x) = 1+p.2*x := by
      unfold chart
      rw [exp_log (by positivity)]
    constructor
    · exact div_nonneg (sub_nonneg.mpr (one_le_exp_iff.mpr (mul_nonneg ht.le hchart.le))) hr.le
    · apply (div_le_iff₀ hr).mpr
      have hh := exp_le_exp.mpr (show t*chart p x ≤ chart p x from
        mul_le_of_le_one_left hchart.le ht1)
      rw [he] at hh
      linarith
  let e (n : ℕ) := ((n:ℝ)+1)⁻¹
  have he (n : ℕ) : 0 < e n := by unfold e; positivity
  let q (n : ℕ) (x : ℝ) := x/(1+e n*x)
  have hqm (n : ℕ) : Measurable (q n) := by unfold q; fun_prop
  have hqi (n : ℕ) : Integrable (q n) (law p) := by
    refine (integrable_const (e n)⁻¹).mono' (hqm n).aestronglyMeasurable ?_
    filter_upwards [law_support p] with x hx
    have hh := ratio_bound hx (he n) le_rfl
    change ‖q n x‖ ≤ (e n)⁻¹
    rw [Real.norm_eq_abs,abs_of_nonneg hh.1]
    exact hh.2
  let g (n : ℕ) (x : ℝ) := min (q n x) (f x)
  have hgm (n : ℕ) : Measurable (g n) := (hqm n).min hfm
  have hgb (n : ℕ) : ∀ᵐ x ∂law p, ‖g n x‖ ≤ f x := by
    filter_upwards [law_support p] with x hx
    have hqpos := (ratio_bound hx (he n) le_rfl).1
    change ‖min (q n x) (f x)‖ ≤ f x
    rw [Real.norm_eq_abs,abs_of_nonneg (le_min hqpos (hbound x hx).1)]
    exact min_le_right _ _
  have hqi' (n : ℕ) : Integrable (g n) (law p) :=
    hfi.mono' (hgm n).aestronglyMeasurable (hgb n)
  have hlim : Tendsto e atTop (𝓝 0) := by
    exact tendsto_inv_atTop_zero.comp (tendsto_atTop_add_const_right _ 1 tendsto_natCast_atTop_atTop)
  have hconv : ∀ᵐ x ∂law p, Tendsto (fun n ↦ g n x) atTop (𝓝 (f x)) := by
    filter_upwards [law_support p] with x hx
    have hh := (tendsto_const_nhds (x := x)).div (tendsto_const_nhds.add (hlim.mul_const x))
      (show (1:ℝ)+0*x ≠ 0 by norm_num)
    change Tendsto (fun n ↦ x / (1+e n*x)) atTop (𝓝 (x/(1+0*x))) at hh
    have hh' : Tendsto (fun n ↦ q n x) atTop (𝓝 x) := by simpa [q] using hh
    simpa [g,min_eq_right (hbound x hx).2] using hh'.min (tendsto_const_nhds (x := f x))
  have hh := tendsto_integral_of_dominated_convergence f (fun n ↦ (hgm n).aestronglyMeasurable) hfi hgb hconv
  have hev := hh.eventually_const_lt (show exp (-1-(∫ x, logDensity x p ∂law p)) <
    ∫ x, f x ∂law p by rw [hfmean];exact hgap)
  obtain ⟨n,hn⟩ := hev.exists
  refine ⟨e n,he n,hqi n,hn.trans_le ?_⟩
  exact integral_mono (hqi' n) (hqi n) (fun x ↦ min_le_left _ _)

theorem excludes_small_rate (hp : p ∈ domain) (s : IIDSample P (law p)) :
    ∃ e > 0, ∃ δ > 0, Excludes P (meanGap s logDensity p)
      {q ∈ domain | q.2 ≤ e} δ := by
  let := law_isProbabilityMeasure hp
  obtain ⟨e,he,hqi,hgap⟩ := exists_ratio_mean hp
  let q := fun x : ℝ ↦ x/(1+e*x)
  let u := ∫ x, logDensity x p ∂law p
  obtain ⟨A,hA, hA'⟩ := exists_between hgap
  have hApos := (exp_pos (-1-u)).trans hA
  have hupper : -1-log A < u := by
    have h := log_lt_log (exp_pos (-1-u)) hA
    rw [log_exp] at h
    linarith
  have hqm : Measurable q := by unfold q;fun_prop
  let H (n : ℕ) : Set Ω :=
    {w | 0 < n ∧ A < empiricalMean s q n w}
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · intro n
      by_cases hn : 0 < n
      · have hm : AEMeasurable (empiricalMean s q n) P := by
          unfold empiricalMean
          exact (Finset.aemeasurable_fun_sum _ fun i _ ↦
            hqm.comp_aemeasurable (s.law i).aemeasurable).const_smul ((n:ℝ)⁻¹)
        simpa [H,hn] using nullMeasurableSet_lt aemeasurable_const hm
      · simp [H,hn]
    · filter_upwards [s.empiricalMean_tendsto_ae hqm hqi] with w hw
      filter_upwards [hw.eventually_const_lt hA',eventually_gt_atTop (0:ℕ)] with n hn hn'
      exact ⟨hn',hn⟩
  let E : Set Ω := {w | ∀ i, 0 < s.obs i w}
  have hE : P Eᶜ = 0 := by
    apply mem_ae_iff.mp
    apply ae_all_iff.mpr
    intro i
    have h := law_support p
    rw [← (s.law i).map_eq] at h
    exact ae_of_ae_map (s.law i).aemeasurable h
  let G (n : ℕ) := H n ∩ E
  have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hH
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ by
      rw [compl_inter]
      exact (measure_union_le _ _).trans_eq (by rw [hE,add_zero])
  refine ⟨e,he,?_⟩
  apply excludes_of_mean_bound s (t := fun x ↦ logDensity x p)
    (g := fun _ ↦ -1-log A) (measurable_logDensity p) (integrable_logDensity_truth hp)
    measurable_const (integrable_const _) (by simpa [Measure.real,u] using hupper) G hG
  intro n w hw z hz
  have hn : 0 < (n:ℝ) := by exact_mod_cast hw.1.1
  have hprod : 0 < z.1*z.2 := mul_pos hz.1.1 hz.1.2
  have hpoint (i : ℕ) : logDensity (s.obs i w) z ≤
      log (z.1*z.2) - (z.1*z.2)*q (s.obs i w) :=
    BurrCommon.lomax_logDensity_le_bounded_rate hz.1.1 hz.1.2 (hw.2 i) hz.2
  have hsum : empiricalMean s (fun x ↦ logDensity x z) n w ≤
      log (z.1*z.2) - (z.1*z.2)*empiricalMean s q n w := by
    have hh := Finset.sum_le_sum (s := Finset.range n) (fun i _ ↦ hpoint i)
    have heq : (∑ i ∈ Finset.range n, (log (z.1*z.2) - (z.1*z.2)*q (s.obs i w))) =
        (n:ℝ)*log (z.1*z.2) - (z.1*z.2)*(∑ i ∈ Finset.range n,q (s.obs i w)) := by
      simp [Finset.sum_sub_distrib,Finset.mul_sum]
    rw [heq] at hh
    unfold empiricalMean
    simp only [smul_eq_mul]
    have h := mul_le_mul_of_nonneg_left hh (inv_nonneg.mpr hn.le)
    calc
      _ ≤ _ := h
      _ = _ := by field_simp
  have hlog := log_le_sub_one_of_pos (mul_pos hprod hApos)
  rw [log_mul hprod.ne' hApos.ne'] at hlog
  have hav : A ≤ empiricalMean s q n w := hw.1.2.le
  have hmul := mul_le_mul_of_nonneg_left hav hprod.le
  have hu' : empiricalMean s (fun x ↦ logDensity x z) n w ≤ -1-log A := by
    linarith
  have hconst : empiricalMean s (fun _ ↦ -1-log A) n w = -1-log A := by
    unfold empiricalMean
    simp only [smul_eq_mul,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
    field_simp
  rw [hconst,meanGap]
  linarith

/-- Uniform exclusion of the entire noncompact part of the all-free
domain, in the reported shape-rate coordinates. -/
theorem confines (hp : p ∈ domain) (s : IIDSample P (law p)) :
    ∃ K : Set (ℝ × ℝ), IsCompact K ∧ K ⊆ domain ∧
      ∃ δ > 0, Excludes P (meanGap s logDensity p) (domain \ K) δ := by
  obtain ⟨m,hm,d₁,hd₁,h₁⟩ := excludes_small_product hp s
  obtain ⟨R,hR,d₂,hd₂,h₂⟩ := excludes_large_rate hp s
  obtain ⟨M,hM,d₃,hd₃,h₃⟩ := excludes_large_product_bounded_rate hp s hR
  obtain ⟨e,he,d₄,hd₄,h₄⟩ := excludes_small_rate hp s
  let K := Icc (m/R) (M/e) ×ˢ Icc e R
  refine ⟨K,isCompact_Icc.prod isCompact_Icc,?_,?_⟩
  · intro q hq
    exact ⟨(div_pos hm hR).trans_le hq.1.1,he.trans_le hq.2.1⟩
  · refine ⟨min (min (min d₁ d₂) d₃) d₄,lt_min (lt_min (lt_min hd₁ hd₂) hd₃) hd₄,
      (((h₁.union h₂).union h₃).union h₄).mono ?_ le_rfl⟩
    intro q hq
    by_cases hlow : q.1*q.2 ≤ m
    · exact Or.inl (Or.inl (Or.inl ⟨hq.1,hlow⟩))
    by_cases hhigh : R ≤ q.2
    · exact Or.inl (Or.inl (Or.inr ⟨hq.1,hhigh⟩))
    by_cases hprod : M ≤ q.1*q.2
    · exact Or.inl (Or.inr ⟨hq.1,(le_of_not_ge hhigh),hprod⟩)
    by_cases hrate : q.2 ≤ e
    · exact Or.inr ⟨hq.1,hrate⟩
    exfalso
    apply hq.2
    have hq1 : 0 < q.1 := hq.1.1
    refine ⟨⟨?_,?_⟩,⟨le_of_not_ge hrate,le_of_not_ge hhigh⟩⟩
    · apply (div_le_iff₀ hR).mpr
      have hh := mul_le_mul_of_nonneg_left (le_of_not_ge hhigh) hq1.le
      linarith only [hh,lt_of_not_ge hlow]
    · apply (le_div_iff₀ he).mpr
      have hh := mul_le_mul_of_nonneg_left (le_of_not_ge hrate) hq1.le
      linarith only [hh,lt_of_not_ge hprod]

theorem integrable_logDensity {w : ℝ × ℝ} (hp : p ∈ domain) (hw : w ∈ domain) :
    Integrable (fun x ↦ logDensity x w) (law p) := by
  let := law_isProbabilityMeasure hp
  have hk : 0 < w.1 := hw.1
  have hr : 0 < w.2 := hw.2
  have hp' : 0 < p.2 := hp.2
  let c := max 1 (w.2/p.2)
  have hc : 0 < c := (show (0:ℝ)<1 by norm_num).trans_le (le_max_left _ _)
  have hi := (chart_moments hp).1.integrable (by norm_num)
  refine ((integrable_const (|log w.1 + log w.2| + (w.1+1)*log c)).add
    (hi.const_mul (w.1+1))).mono' (measurable_logDensity w).aestronglyMeasurable ?_
  filter_upwards [law_support p] with x hx
  have hcp : 1 ≤ c := le_max_left _ _
  have hcr : w.2 ≤ c*p.2 := (div_le_iff₀ hp').mp (le_max_right _ _)
  have hle : 1+w.2*x ≤ c*(1+p.2*x) := by
    nlinarith [mul_le_mul_of_nonneg_right hcr hx.le]
  have hu : 0 < 1+w.2*x := by positivity
  have hv : 0 < 1+p.2*x := by positivity
  have hlog := log_le_log hu hle
  rw [log_mul hc.ne' hv.ne'] at hlog
  have hlogpos : 0 ≤ log (1+w.2*x) := log_nonneg (by linarith [mul_pos hr hx])
  have hmul := mul_le_mul_of_nonneg_left hlog (show 0 ≤ w.1+1 by linarith)
  change |log w.1 + log w.2 - (w.1+1)*log (1+w.2*x)| ≤
    |log w.1 + log w.2| + (w.1+1)*log c + (w.1+1)*log (1+p.2*x)
  calc
    _ ≤ |log w.1 + log w.2| + |(w.1+1)*log (1+w.2*x)| := abs_sub _ _
    _ ≤ _ := by rw [abs_of_nonneg (mul_nonneg (by linarith) hlogpos)]; linarith

theorem logDensity_identifiable {w : ℝ × ℝ} (hp : p ∈ domain) (hw : w ∈ domain)
    (h : ∀ x > 0, logDensity x w = logDensity x p) : w = p := by
  have hk : 0 < p.1 := hp.1
  have hr : 0 < p.2 := hp.2
  have hk' : 0 < w.1 := hw.1
  have hr' : 0 < w.2 := hw.2
  have hd (a : ℝ × ℝ) (ha : a ∈ domain) {x : ℝ} (hx : 0 < x) :
      HasDerivAt (fun y ↦ logDensity y a) (-(a.1+1)*a.2/(1+a.2*x)) x := by
    have har : 0 < a.2 := ha.2
    have hu : 0 < 1+a.2*x := by positivity
    have hf := (((hasDerivAt_id x).const_mul a.2).const_add 1).log hu.ne'
    convert (hf.const_mul (a.1+1)).const_sub (log a.1+log a.2) using 1
    · rfl
    · simp only [id_eq]; ring
  have hdEq (x : ℝ) (hx : 0 < x) :
      (w.1+1)*w.2*(1+p.2*x) = (p.1+1)*p.2*(1+w.2*x) := by
    have he : (fun y ↦ logDensity y w) =ᶠ[𝓝 x] (fun y ↦ logDensity y p) :=
      (show ∀ᶠ y : ℝ in 𝓝 x, y ∈ Ioi 0 from Ioi_mem_nhds hx).mono fun y hy ↦ h y hy
    have hh := he.deriv_eq
    rw [(hd w hw hx).deriv,(hd p hp hx).deriv] at hh
    have hu : 0 < 1+w.2*x := by positivity
    have hv : 0 < 1+p.2*x := by positivity
    field_simp [hu.ne',hv.ne'] at hh
    linarith
  have h1 := hdEq 1 (by norm_num)
  have h2 := hdEq 2 (by norm_num)
  have he : (w.1-p.1)*(w.2*p.2)=0 := by linear_combination h2-h1
  have he' : w.1=p.1 := sub_eq_zero.mp ((mul_eq_zero.mp he).resolve_right (mul_pos hr' hr).ne')
  have hh : (w.2-p.2)*(p.1+1)=0 := by
    rw [he'] at h1
    linear_combination h1
  exact Prod.ext he' (sub_eq_zero.mp ((mul_eq_zero.mp hh).resolve_right (by linarith)))

theorem likelihood_ratio_mean {w : ℝ × ℝ} (hp : p ∈ domain) (hw : w ∈ domain) :
    Integrable (fun x ↦ exp (logDensity x w - logDensity x p)) (law p) ∧
      (∫ x, exp (logDensity x w - logDensity x p) ∂law p) = 1 := by
  let := law_isProbabilityMeasure hp
  let := law_isProbabilityMeasure hw
  let f := fun x ↦ exp (logDensity x w - logDensity x p)
  have hm : Measurable f := ((measurable_logDensity w).sub (measurable_logDensity p)).exp
  have hdf (q : ℝ × ℝ) : Measurable (fun x ↦
      if 0 < x then ENNReal.ofReal (exp (logDensity x q)) else 0) :=
    Measurable.ite measurableSet_Ioi (measurable_logDensity q).exp.ennreal_ofReal measurable_const
  have hlin : (∫⁻ x, ENNReal.ofReal (f x) ∂law p) = 1 := by
    rw [law, lintegral_withDensity_eq_lintegral_mul _ (hdf p) hm.ennreal_ofReal]
    have he : (fun x : ℝ ↦
      (if 0 < x then ENNReal.ofReal (exp (logDensity x p)) else 0)* ENNReal.ofReal (f x)) =
      fun x ↦ if 0 < x then ENNReal.ofReal (exp (logDensity x w)) else 0 := by
      funext x
      by_cases hx : 0 < x
      · simp only [hx,ite_true]
        rw [← ENNReal.ofReal_mul (exp_pos _).le,← exp_add]
        congr 2
        ring
      · simp [hx]
    simp only [Pi.mul_apply]
    rw [he]
    rw [← show law w univ = 1 from measure_univ, law, withDensity_apply _ MeasurableSet.univ, Measure.restrict_univ]
  have hi := (lintegral_ofReal_ne_top_iff_integrable hm.aestronglyMeasurable
    (ae_of_all _ fun x ↦ (exp_pos _).le)).mp (hlin ▸ ENNReal.one_ne_top)
  refine ⟨hi,?_⟩
  rw [integral_eq_lintegral_of_nonneg_ae (ae_of_all _ fun x ↦ (exp_pos _).le)
    hm.aestronglyMeasurable,hlin,ENNReal.toReal_one]

theorem expected_logDensity_gap {w : ℝ × ℝ} (hp : p ∈ domain) (hw : w ∈ domain)
    (hne : w ≠ p) :
    (∫ x, logDensity x w ∂law p) < ∫ x, logDensity x p ∂law p := by
  let := law_isProbabilityMeasure hp
  let f := fun x ↦ exp (logDensity x w - logDensity x p) - 1 -
    (logDensity x w - logDensity x p)
  have hl := likelihood_ratio_mean hp hw
  have hi : Integrable f (law p) := (hl.1.sub (integrable_const 1)).sub
    ((integrable_logDensity hp hw).sub (integrable_logDensity_truth hp))
  have hn (x : ℝ) : 0 ≤ f x := by
    unfold f
    linarith [add_one_le_exp (logDensity x w-logDensity x p)]
  obtain ⟨x,hx,hneq⟩ : ∃ x > 0, logDensity x w ≠ logDensity x p := by
    by_contra! h
    exact hne (logDensity_identifiable hp hw h)
  have hpos : 0 < f x := by
    unfold f
    have h := add_one_lt_exp (sub_ne_zero.mpr hneq)
    linarith
  have hc : ContinuousOn f (Ioi 0) := by
    intro y hy
    have hu : 0 < 1+p.2*y := by have hr : 0 < p.2 := hp.2; have hy' : 0 < y := hy; positivity
    have hv : 0 < 1+w.2*y := by have hr : 0 < w.2 := hw.2; have hy' : 0 < y := hy; positivity
    apply ContinuousAt.continuousWithinAt
    unfold f logDensity UnivariateML.Lomax.logDensity
    fun_prop (disch := positivity)
  let U := Ioi (0:ℝ) ∩ f ⁻¹' Ioi 0
  have hU : IsOpen U := hc.isOpen_inter_preimage isOpen_Ioi isOpen_Ioi
  obtain ⟨r,hr,hsub⟩ := Metric.isOpen_iff.mp hU x ⟨hx,hpos⟩
  let d := min (r/2) (x/2)
  have hd : 0 < d := lt_min (half_pos hr) (half_pos hx)
  have ha : 0 < x-d := by have h := min_le_right (r/2) (x/2);linarith
  have hab : x-d < x+d := by linarith
  have hsub' : Ioo (x-d) (x+d) ⊆ Function.support f := by
    intro y hy
    have hb : y ∈ Metric.ball x r := by
      rw [Metric.mem_ball,Real.dist_eq,abs_lt]
      have h := min_le_left (r/2) (x/2)
      constructor <;> linarith [hy.1,hy.2]
    exact (show 0 < f y from (hsub hb).2).ne'
  have hm : 0 < law p (Function.support f) :=
    (law_interval_pos p ha hab).trans_le (measure_mono hsub')
  have hfpos := (integral_pos_iff_support_of_nonneg hn hi).mpr hm
  change 0 < ∫ x, f x ∂law p at hfpos
  unfold f at hfpos
  rw [integral_sub (f := fun x ↦ exp (logDensity x w - logDensity x p) - 1) (g := fun x ↦ logDensity x w - logDensity x p) (hl.1.sub (integrable_const _))
    ((integrable_logDensity hp hw).sub (integrable_logDensity_truth hp)),
    integral_sub hl.1 (integrable_const _), hl.2, integral_const,
    integral_sub (integrable_logDensity hp hw) (integrable_logDensity_truth hp)] at hfpos
  simp only [Measure.real,measure_univ,ENNReal.toReal_one,one_smul] at hfpos
  linarith

/-- A harmless smooth-in-parameters version on the null complement of
the positive support, required by the all-observations local route. -/
@[expose] noncomputable def positiveObs (x : ℝ) : ℝ := if 0 < x then x else 1

theorem positiveObs_pos (x : ℝ) : 0 < positiveObs x := by
  unfold positiveObs
  split_ifs <;> positivity

theorem measurable_positiveObs : Measurable positiveObs :=
  Measurable.ite measurableSet_Ioi measurable_id measurable_const

@[expose] noncomputable def safeLogDensity (x : ℝ) (q : ℝ × ℝ) : ℝ :=
  logDensity (positiveObs x) q

theorem safe_eq_ae (p q : ℝ × ℝ) :
    (fun x ↦ safeLogDensity x q) =ᵐ[law p] fun x ↦ logDensity x q := by
  filter_upwards [law_support p] with x hx
  simp [safeLogDensity,positiveObs,hx]

omit [IsProbabilityMeasure P] in
theorem sample_positive_ae (s : IIDSample P (law p)) : ∀ᵐ w ∂P, ∀ i, 0 < s.obs i w := by
  apply ae_all_iff.mpr
  intro i
  have h := law_support p
  rw [← (s.law i).map_eq] at h
  exact ae_of_ae_map (s.law i).aemeasurable h

omit [IsProbabilityMeasure P] in
theorem excludes_safe_iff (s : IIDSample P (law p)) {S : Set (ℝ × ℝ)} {δ : ℝ} :
    Excludes P (meanGap s safeLogDensity p) S δ ↔ Excludes P (meanGap s logDensity p) S δ := by
  let E : Set Ω := {w | ∀ i, 0 < s.obs i w}
  have hE : P Eᶜ = 0 := mem_ae_iff.mp (sample_positive_ae s)
  have he (n : ℕ) (w : Ω) (hw : w ∈ E) (q : ℝ × ℝ) :
      meanGap s safeLogDensity p n w q = meanGap s logDensity p n w q := by
    unfold meanGap empiricalMean
    have hw' : ∀ i, 0 < s.obs i w := hw
    simp [safeLogDensity,positiveObs,hw']
  constructor <;> intro h
  all_goals
    obtain ⟨G,hG,hb⟩ := h
    refine ⟨fun n ↦ G n ∩ E,?_,?_⟩
    · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
        (Eventually.of_forall fun _ ↦ bot_le)
      exact Eventually.of_forall fun n ↦ by
        rw [compl_inter]
        exact (measure_union_le _ _).trans_eq (by rw [hE,add_zero])
    · intro n w hw q hq
      first
      | rw [← he n w hw.2 q]; exact hb n w hw.1 q hq
      | rw [he n w hw.2 q]; exact hb n w hw.1 q hq

/-- Compact Wald separation for every compact set disjoint from truth. -/
theorem compact_separation (hp : p ∈ domain) (s : IIDSample P (law p))
    {K A : Set (ℝ × ℝ)} (hK : K ⊆ domain) (hA : IsCompact A)
    (hAK : A ⊆ K) (hpA : p ∉ A) :
    ∃ δ > 0, Excludes P (meanGap s logDensity p) A δ := by
  have hm (q : ℝ × ℝ) : Measurable (fun x ↦ safeLogDensity x q) :=
    (measurable_logDensity q).comp measurable_positiveObs
  have hi (q : ℝ × ℝ) (hq : q ∈ domain) :
      Integrable (fun x ↦ safeLogDensity x q) (law p) :=
    (integrable_logDensity hp hq).congr (safe_eq_ae p q).symm
  have hu (z : ℝ × ℝ) (hz : z ∈ K) :
      ∃ (W : Set (ℝ × ℝ)) (upper : ℝ → ℝ), IsOpen W ∧ z ∈ W ∧
        Integrable upper (law p) ∧
        (∀ᵐ x ∂law p, ∀ q ∈ K ∩ W, safeLogDensity x q ≤ upper x) := by
    refine ⟨univ,base,isOpen_univ,mem_univ z,base_integrable hp,?_⟩
    filter_upwards [law_support p] with x hx q hq
    have hb := BurrCommon.lomax_logDensity_le (hK hq.1).1 (hK hq.1).2 hx
    simpa [safeLogDensity,positiveObs,hx,base] using
      (show logDensity x q ≤ -1-log x from hb)
  have hg (q : ℝ × ℝ) (hq : q ∈ K) (hne : q ≠ p) :
      (∫ x, safeLogDensity x q ∂law p) < ∫ x, safeLogDensity x p ∂law p := by
    rw [integral_congr_ae (safe_eq_ae p q),integral_congr_ae (safe_eq_ae p p)]
    exact expected_logDensity_gap hp (hK hq) hne
  obtain ⟨δ,hδ,hE⟩ := compact_excludes_of_continuous s (L := safeLogDensity) hA hAK hpA
    (hm p) (hi p hp) (fun q _ ↦ hm q) (fun q hq ↦ hi q (hK hq))
    (fun x q hq ↦ (contDiffAt_logDensity (positiveObs_pos x) (hK hq)).continuousAt.continuousWithinAt)
    hu hg
  exact ⟨δ,hδ,(excludes_safe_iff s).mp hE⟩

/-- Consistency with vanishing mean-likelihood slack in the all-free domain.
The report map permits subsequent use in Euclidean coordinates or held slices. -/
theorem consistent_chart {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    [MeasurableSpace E] [BorelSpace E]
    (hp : p ∈ domain) (s : IIDSample P (law p)) (m : EstimatorSequence Ω E)
    (toPair : E → ℝ × ℝ) (report : ℝ × ℝ → E) (hr : Continuous report)
    {slack : ℕ → Ω → ℝ}
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {w | ¬ (toPair (m.estimate n w) ∈ domain ∧
      report (toPair (m.estimate n w)) = m.estimate n w ∧
      meanGap s logDensity p n w (toPair (m.estimate n w)) ≤ slack n w)}) atTop (𝓝 0)) :
    Consistent P m.estimate (report p) := by
  obtain ⟨K,hK,hKd,hconf⟩ := confines hp s
  apply consistent_of_positive_excludes_chart m toPair report hconf ?_ hs hfit
  intro ε hε
  let A := K ∩ {q | ε ≤ dist (report q) (report p)}
  have hA : IsCompact A := hK.inter_right
    (isClosed_le continuous_const (hr.dist continuous_const))
  have hpA : p ∉ A := by
    intro h
    have hh := h.2
    change ε ≤ dist (report p) (report p) at hh
    rw [dist_self] at hh
    linarith
  exact compact_separation hp s hKd hA inter_subset_left hpA

end Asymptotics.Lomax

end
