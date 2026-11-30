module

public import UnivariateML.Family.AE7Student
public import UnivariateML.Family.Student2Half
public import UnivariateML.Family.Student2WidthWitness
import UnivariateML.Generic.CX2SigmoidLaplace
import Mathlib.Analysis.Calculus.InverseFunctionTheorem.Analytic
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic
import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact stationary-height comparison for the held-endpoint half-t

The squared kernel width parametrizes the scale-score locus. At a
stationary shape the digamma score replaces the entire data log sum in
the height comparison.
-/

@[expose] public section

open Set Filter MeasureTheory Real
open scoped Topology

namespace UnivariateML.CX2HalfT

noncomputable section

def gammaHeight (v : ℝ) : ℝ := log (Gamma ((v+1)/2)) - log (Gamma (v/2))

def gammaScore (v : ℝ) : ℝ :=
  ∫ t in Ioi (0:ℝ), exp (-v*t)/(1+exp (-t))

def shapeHeight (v u : ℝ) : ℝ :=
  gammaHeight v - (v+1)*gammaScore v - (log u)/2

private def dataLogs {n : ℕ} (x : Fin n → ℝ) (b u : ℝ) : ℝ :=
  ∑ i, log (1+(x i-b)^2/u)

private def widthLogHeight {n : ℕ} (x : Fin n → ℝ) (b v u : ℝ) : ℝ :=
  n * (log 2 + gammaHeight v - log (π*u)/2) - (v+1)/2 * dataLogs x b u

private theorem width_log {n : ℕ} (x : Fin n → ℝ) (b : ℝ)
    {v u : ℝ} (hv : 0 < v) (hu : 0 < u) :
    log (SkewLSHalfT.likelihood x b v (sqrt (u/v))) = widthLogHeight x b v u := by
  let s := sqrt (u/v)
  have hs : 0 < s := sqrt_pos.mpr (div_pos hu hv)
  have hws : v*s^2 = u := by unfold s; rw [sq_sqrt (by positivity)]; field_simp
  have hF : TDist.logNormalizer v - log s = gammaHeight v - log (π*u)/2 := by
    unfold TDist.logNormalizer s gammaHeight
    rw [log_sqrt (by positivity),log_div hu.ne' hv.ne',log_mul hv.ne' pi_pos.ne',
      log_mul pi_pos.ne' hu.ne']
    ring
  unfold SkewLSHalfT.likelihood TDist.likelihood TDist.logLik widthLogHeight
  change log ((2:ℝ)^n * exp (∑ i, (TDist.logNormalizer v - log s -
    (v+1)/2*log (1+(x i-b)^2/(v*s^2))))) = _
  rw [log_mul (by positivity) (exp_pos _).ne',log_exp,log_pow]
  simp_rw [hws,hF]
  rw [Finset.sum_sub_distrib, ← Finset.mul_sum, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin, nsmul_eq_mul]
  unfold dataLogs
  ring

private theorem width_profile_log {n : ℕ} (x : Fin n → ℝ) (b : ℝ) (hx : ∃ i, x i ≠ b)
    {u : ℝ} (hu : 0 < u) :
    let v := Student2Half.kernelShape x b u
    log (Student2Half.kernelProfile x b u) =
      n * (log 2 + gammaHeight v - log (π*u)/2) - (v+1)/2 * dataLogs x b u :=
  width_log x b (Student2Half.kernelProfile_eq_scaleProfile x b hx hu).1 hu

private theorem weight_pos {n : ℕ} (x : Fin n → ℝ) (b : ℝ) {u : ℝ} (hu : 0 < u)
    (hx : ∃ i, x i ≠ b) : 0 < Student2Half.residualWeight x b u := by
  obtain ⟨i,hi⟩ := hx
  unfold Student2Half.residualWeight
  apply Finset.sum_pos' (fun j _ ↦ by positivity)
  exact ⟨i,Finset.mem_univ _,div_pos (sq_pos_of_ne_zero (sub_ne_zero.mpr hi)) (by positivity)⟩

private theorem weight_derivative {n : ℕ} (x : Fin n → ℝ) (b : ℝ) {u : ℝ} (hu : 0 < u) :
    HasDerivAt (Student2Half.residualWeight x b)
      (-(∑ i, (x i-b)^2/(u+(x i-b)^2)^2)) u := by
  unfold Student2Half.residualWeight
  rw [← Finset.sum_neg_distrib]
  refine HasDerivAt.fun_sum fun i _ ↦ ?_
  let q := (x i-b)^2
  have h := (hasDerivAt_const u q).div ((hasDerivAt_id u).add_const q)
    (show u+q ≠ 0 by unfold q; positivity)
  change HasDerivAt (fun t ↦ q/(t+q)) (-(q/(u+q)^2)) u
  convert h using 1
  · rfl
  · simp [id_eq,neg_div]

private def shapeDerivative {n : ℕ} (x : Fin n → ℝ) (b u : ℝ) : ℝ :=
  n*(∑ i, (x i-b)^2/(u+(x i-b)^2)^2)/(Student2Half.residualWeight x b u)^2

private theorem shape_derivative {n : ℕ} (x : Fin n → ℝ) (b : ℝ) {u : ℝ} (hu : 0 < u)
    (hx : ∃ i, x i ≠ b) :
    HasDerivAt (Student2Half.kernelShape x b) (shapeDerivative x b u) u ∧
    0 < shapeDerivative x b u := by
  have hW := weight_pos x b hu hx
  have hv := ((hasDerivAt_const u (n:ℝ)).div (weight_derivative x b hu) hW.ne').sub_const 1
  refine ⟨?_,?_⟩
  · unfold shapeDerivative Student2Half.kernelShape
    convert hv using 1
    ring
  · obtain ⟨i,hi⟩ := hx
    have hn : (0:ℝ) < n := Nat.cast_pos.mpr i.isLt.pos
    have hSum : 0 < ∑ i, (x i-b)^2/(u+(x i-b)^2)^2 := by
      apply Finset.sum_pos' (fun j _ ↦ by positivity)
      exact ⟨i,Finset.mem_univ _,div_pos (sq_pos_of_ne_zero (sub_ne_zero.mpr hi)) (by positivity)⟩
    unfold shapeDerivative
    positivity

private theorem dataLogs_deriv {n : ℕ} (x : Fin n → ℝ) (b : ℝ) {u : ℝ} (hu : 0 < u) :
    HasDerivAt (dataLogs x b) (-(Student2Half.residualWeight x b u/u)) u := by
  unfold dataLogs Student2Half.residualWeight
  rw [Finset.sum_div, ← Finset.sum_neg_distrib]
  refine HasDerivAt.fun_sum fun i _ ↦ ?_
  let q := (x i-b)^2
  have hq : 0 ≤ q := sq_nonneg _
  have hd := (((hasDerivAt_const u q).div (hasDerivAt_id u) hu.ne').const_add 1).log
    (by positivity : 1+q/u ≠ 0)
  change HasDerivAt (fun t ↦ log (1+q/t)) (-(q/(u+q)/u)) u
  convert hd using 1
  · rfl
  · simp only [Pi.div_apply,id_eq]
    field_simp [show u+q ≠ 0 by positivity]
    <;> ring

private theorem width_height_deriv {n : ℕ} (x : Fin n → ℝ) (b : ℝ)
    {V U : ℝ → ℝ} {t v' u' : ℝ} (hV : HasDerivAt V v' t) (hU : HasDerivAt U u' t)
    (hv : 0 < V t) (hu : 0 < U t)
    (hscore : (V t+1)*Student2Half.residualWeight x b (U t) = n) :
    HasDerivAt (fun y ↦ widthLogHeight x b (V y) (U y))
      (v'*(n*gammaScore (V t)-dataLogs x b (U t)/2)) t := by
  let v := V t
  let u := U t
  let W := Student2Half.residualWeight x b u
  have hB := (Student2Half.log_gamma_half_step_derivative hv).comp t hV
  have hScale := ((hU.const_mul π).log (mul_pos pi_pos hu).ne').div_const 2
  have hKernel := ((hV.add_const 1).div_const 2).mul ((dataLogs_deriv x b hu).comp t hU)
  have h := (((hB.const_add (log 2)).sub hScale).const_mul (n:ℝ)).sub hKernel
  convert h using 1
  · rfl
  · change _ = n*(gammaScore v*v'-((π*u')/(π*u))/2) -
      (v'/2*dataLogs x b u+(v+1)/2*(-(W/u)*u'))
    have hπ : (π*u')/(π*u) = u'/u := by field_simp
    have hscore' : (v+1)*W = n := hscore
    have hh : (v+1)/2*(-(W/u)*u') = -(n:ℝ)*u'/(2*u) := by
      rw [show (v+1)/2*(-(W/u)*u') = -((v+1)*W)*u'/(2*u) by ring, hscore']
    rw [hπ,hh]
    ring

private theorem log_profile_deriv {n : ℕ} (x : Fin n → ℝ) (b : ℝ) (hx : ∃ i, x i ≠ b)
    {u : ℝ} (hu : 0 < u) :
    let v := Student2Half.kernelShape x b u
    HasDerivAt (fun t ↦ log (Student2Half.kernelProfile x b t))
      (shapeDerivative x b u * (n*gammaScore v - dataLogs x b u/2)) u := by
  intro v
  let W := Student2Half.residualWeight x b u
  have hV := (shape_derivative x b hu hx).1
  have hv : 0 < v := (Student2Half.kernelProfile_eq_scaleProfile x b hx hu).1
  have hW := weight_pos x b hu hx
  have hprod : (v+1)*W = n := by
    change (n/W-1+1)*W = n
    rw [sub_add_cancel, div_mul_cancel₀ _ hW.ne']
  have h := width_height_deriv x b hV (hasDerivAt_id u) hv hu hprod
  apply h.congr_of_eventuallyEq
  filter_upwards [Ioi_mem_nhds hu] with t ht
  exact width_profile_log x b hx ht

private theorem profile_pos {n : ℕ} (x : Fin n → ℝ) (b u : ℝ) :
    0 < Student2Half.kernelProfile x b u := by
  unfold Student2Half.kernelProfile SkewLSHalfT.likelihood TDist.likelihood
  positivity

private theorem stationary_iff {n : ℕ} (x : Fin n → ℝ) (b : ℝ) (hx : ∃ i, x i ≠ b)
    {u : ℝ} (hu : 0 < u) :
    deriv (Student2Half.kernelProfile x b) u = 0 ↔
      dataLogs x b u = 2*n*gammaScore (Student2Half.kernelShape x b u) := by
  have hd := ((Student2Half.kernelProfile_analytic x b hx) u hu).differentiableAt.hasDerivAt
  have h := ((hd.log (profile_pos x b u).ne').unique (log_profile_deriv x b hx hu))
  have hpos := (shape_derivative x b hu hx).2
  have h0 : deriv (Student2Half.kernelProfile x b) u / Student2Half.kernelProfile x b u = 0 ↔
      deriv (Student2Half.kernelProfile x b) u = 0 := by
    simp [div_eq_zero_iff,(profile_pos x b u).ne']
  rw [← h0,h,mul_eq_zero]
  constructor
  · rintro (H | H)
    · exact (hpos.ne' H).elim
    · linarith only [H]
  · intro h
    right
    linarith only [h]

/-- At two stationary profiled widths, the exact likelihood ordering is
the ordering of the scalar gamma-score height after the log-width
correction. Applying the test in both directions detects equality. -/
theorem stationary_height_le_iff {n : ℕ} (x : Fin n → ℝ) (b : ℝ) (hx : ∃ i, x i ≠ b)
    {u w : ℝ} (hu : 0 < u) (hw : 0 < w)
    (hsu : deriv (Student2Half.kernelProfile x b) u = 0)
    (hsw : deriv (Student2Half.kernelProfile x b) w = 0) :
    Student2Half.kernelProfile x b u ≤ Student2Half.kernelProfile x b w ↔
      shapeHeight (Student2Half.kernelShape x b u) u ≤
        shapeHeight (Student2Half.kernelShape x b w) w := by
  have hn : (0:ℝ) < n := by
    obtain ⟨i,_⟩ := hx
    exact Nat.cast_pos.mpr i.isLt.pos
  have h (t : ℝ) (ht : 0 < t) (hst : deriv (Student2Half.kernelProfile x b) t = 0) :
      log (Student2Half.kernelProfile x b t) =
        n*(log 2 - log π/2 + shapeHeight (Student2Half.kernelShape x b t) t) := by
    rw [width_profile_log x b hx ht, (stationary_iff x b hx ht).mp hst,log_mul pi_pos.ne' ht.ne']
    unfold shapeHeight
    ring
  rw [← log_le_log_iff (profile_pos x b u) (profile_pos x b w), h u hu hsu, h w hw hsw,
    mul_le_mul_iff_right₀ hn, add_le_add_iff_left]

private def reciprocalScale {n : ℕ} (q : Fin n → ℝ) (t : ℝ) : ℝ :=
  ∑ i, (1+q i*t)⁻¹

private def reciprocalShape {n : ℕ} (q : Fin n → ℝ) (t : ℝ) : ℝ :=
  n / reciprocalScale q t - 1

private theorem reciprocal_chart {n : ℕ} (hn : 0 < n) (q : Fin n → ℝ)
    (hq : ∀ i, 0 < q i) (j : Fin n) (hj : ∀ i, q i ≤ q j) :
    let l := -(1/q j)
    let H := reciprocalShape q
    (∀ t > l, ∀ i, 0 < 1+q i*t) ∧
    AnalyticOnNhd ℝ H (Ioi l) ∧ StrictMonoOn H (Ioi l) ∧
    H 0 = 0 ∧ (∀ t > l, -1 < H t) ∧
    ∃ X : ℝ → ℝ, AnalyticOnNhd ℝ X (Ioi (-1:ℝ)) ∧
      (∀ h > -1, l < X h ∧ H (X h) = h) ∧ Tendsto X (𝓝[>] (-1 : ℝ)) (𝓝 l) := by
  intro l H
  let M := reciprocalScale q
  have hn' : (0:ℝ) < n := Nat.cast_pos.mpr hn
  have hqj := hq j
  have hl : l < 0 := neg_neg_of_pos (div_pos one_pos hqj)
  have hp (t : ℝ) (ht : l < t) (i : Fin n) : 0 < 1+q i*t := by
    have h₁ : -(1/q i) ≤ l := neg_le_neg (one_div_le_one_div_of_le (hq i) (hj i))
    have h₂ := mul_lt_mul_of_pos_left (h₁.trans_lt ht) (hq i)
    have he : q i * (-(1/q i)) = -1 := by field_simp [(hq i).ne']
    linarith only [h₂,he]
  have hM (t : ℝ) (ht : l < t) : 0 < M t := by
    apply Finset.sum_pos' (fun i _ ↦ (inv_pos.mpr (hp t ht i)).le)
    exact ⟨j, Finset.mem_univ _, inv_pos.mpr (hp t ht j)⟩
  have hm (t : ℝ) (ht : l < t) : AnalyticAt ℝ M t := by
    apply Finset.analyticAt_fun_sum Finset.univ
    intro i _
    exact (show AnalyticAt ℝ (fun z ↦ 1+q i*z) t by fun_prop).inv (hp t ht i).ne'
  have ha : AnalyticOnNhd ℝ H (Ioi l) := by
    intro t ht
    exact ((analyticAt_const.div (hm t ht) (hM t ht).ne').sub analyticAt_const)
  have hdd (t : ℝ) (ht : l < t) : ∃ c > 0, HasDerivAt H c t := by
    have hmd : HasDerivAt M (-(∑ i, q i/(1+q i*t)^2)) t := by
      rw [← Finset.sum_neg_distrib]
      apply HasDerivAt.fun_sum
      intro i _
      convert (((hasDerivAt_id t).const_mul (q i)).const_add 1).inv (hp t ht i).ne' using 1
      · rfl
      · simp [id_eq,neg_div]
    have hsum : 0 < ∑ i, q i/(1+q i*t)^2 := by
      apply Finset.sum_pos' (fun i _ ↦ by positivity [hq i])
      exact ⟨j, Finset.mem_univ _, div_pos (hq j) (sq_pos_of_pos (hp t ht j))⟩
    refine ⟨n*(∑ i, q i/(1+q i*t)^2)/(M t)^2,
      div_pos (mul_pos hn' hsum) (sq_pos_of_pos (hM t ht)), ?_⟩
    convert (((hasDerivAt_const t (n:ℝ)).div hmd (hM t ht).ne').sub_const 1) using 1
    · rfl
    · ring
  have hd : ∀ t > l, 0 < deriv H t := by
    intro t ht
    obtain ⟨c,hc,h⟩ := hdd t ht
    rwa [h.deriv]
  have hmono : StrictMonoOn H (Ioi l) := by
    apply strictMonoOn_of_deriv_pos (convex_Ioi l) ha.continuousOn
    intro t ht
    rw [interior_Ioi] at ht
    exact hd t ht
  have hH (t : ℝ) (ht : l < t) : -1 < H t := by
    change -1 < (n:ℝ)/M t - 1
    linarith only [div_pos hn' (hM t ht)]
  have hz : H 0 = 0 := by
    have h : M 0 = n := by simp [M,reciprocalScale]
    change (n:ℝ)/M 0 - 1 = 0
    rw [h,div_self hn'.ne',sub_self]
  have hnz : ∀ᶠ t in 𝓝[>] l, l < t := self_mem_nhdsWithin
  have hcare : Tendsto (fun t ↦ 1+q j*t) (𝓝[>] l) (𝓝[>] 0) := by
    have hh : 1+q j*l = 0 := by unfold l; field_simp [(hq j).ne'] <;> ring
    apply tendsto_nhdsWithin_iff.mpr
    refine ⟨?_, hnz.mono fun t ht ↦ hp t ht j⟩
    have hc : ContinuousAt (fun t : ℝ ↦ 1+q j*t) l := by fun_prop
    rw [← hh]
    exact hc.continuousWithinAt.tendsto
  have hMv : Tendsto M (𝓝[>] l) atTop := by
    apply tendsto_atTop_mono' _ _ hcare.inv_tendsto_nhdsGT_zero
    filter_upwards [hnz] with t ht
    exact Finset.single_le_sum (f := fun i ↦ (1+q i*t)⁻¹)
      (fun i _ ↦ (inv_pos.mpr (hp t ht i)).le) (Finset.mem_univ j)
  have hHl : Tendsto H (𝓝[>] l) (𝓝 (-1)) := by
    have hInv : Tendsto (fun t ↦ (M t)⁻¹) (𝓝[>] l) (𝓝 0) := by
      change Tendsto (M⁻¹) (𝓝[>] l) (𝓝 0)
      exact hMv.inv_tendsto_atTop
    change Tendsto (fun t ↦ n / M t-1) (𝓝[>] l) (𝓝 (-1))
    simpa only [div_eq_mul_inv,mul_zero,zero_sub] using
      (hInv.const_mul (n:ℝ)).sub_const 1
  have hMzero : Tendsto M atTop (𝓝[>] 0) := by
    apply tendsto_nhdsWithin_iff.mpr
    refine ⟨?_, (eventually_gt_atTop l).mono (fun t ht ↦ hM t ht)⟩
    have hh (i : Fin n) : Tendsto (fun t ↦ (1+q i*t)⁻¹) atTop (𝓝 0) :=
      (tendsto_atTop_add_const_left atTop 1 (tendsto_id.const_mul_atTop (hq i))).inv_tendsto_atTop
    change Tendsto (fun t ↦ ∑ i, (1+q i*t)⁻¹) atTop (𝓝 0)
    simpa using tendsto_finsetSum Finset.univ (fun i _ ↦ hh i)
  have hHt : Tendsto H atTop atTop := by
    have hInv : Tendsto (fun t ↦ (M t)⁻¹) atTop atTop := by
      change Tendsto (M⁻¹) atTop atTop
      exact hMzero.inv_tendsto_nhdsGT_zero
    change Tendsto (fun t ↦ n / M t-1) atTop atTop
    simpa only [div_eq_mul_inv,sub_eq_add_neg] using
      tendsto_atTop_add_const_right atTop (-1:ℝ) (hInv.const_mul_atTop hn')
  have hex (h : ℝ) (hh : -1 < h) : ∃ t > l, H t = h := by
    obtain ⟨a,hab,hal⟩ := ((hHl.eventually (eventually_lt_nhds hh)).and hnz).exists
    obtain ⟨b,hb,hba⟩ := ((hHt.eventually (eventually_gt_atTop h)).and (eventually_gt_atTop a)).exists
    obtain ⟨t,ht,heq⟩ := intermediate_value_Icc hba.le
      (ha.continuousOn.mono fun z hz ↦ hal.trans_le hz.1) ⟨hab.le,hb.le⟩
    exact ⟨t,hal.trans_le ht.1,heq⟩
  classical
  let X (h : ℝ) : ℝ := if hh : -1 < h then (hex h hh).choose else 0
  have hX (h : ℝ) (hh : -1 < h) : l < X h ∧ H (X h) = h := by
    simpa only [X,dif_pos hh] using (hex h hh).choose_spec
  have hXa : AnalyticOnNhd ℝ X (Ioi (-1:ℝ)) := by
    intro h hh
    obtain ⟨ht,he⟩ := hX h hh
    have han := ha (X h) ht
    have hnon := (hd (X h) ht).ne'
    let Y := han.hasStrictDerivAt.localInverse _ _ _ hnon
    have hYa : AnalyticAt ℝ Y h := by simpa only [he] using han.analyticAt_localInverse hnon
    have heY₀ : Y (H (X h)) = X h := HasStrictFDerivAt.localInverse_apply_image ..
    have heY : Y h = X h := (congrArg Y he).symm.trans heY₀
    have hYr : ∀ᶠ u in 𝓝 h, H (Y u) = u := by
      simpa only [he] using han.hasStrictDerivAt.eventually_right_inverse hnon
    apply hYa.congr
    filter_upwards [Ioi_mem_nhds hh,hYr,
      hYa.continuousAt.tendsto.eventually (eventually_gt_nhds (heY.symm ▸ ht))] with u hu heY' hYu
    let hu' := hX u hu
    exact hmono.injOn hYu hu'.1 (heY'.trans hu'.2.symm)
  have hXl : Tendsto X (𝓝[>] (-1:ℝ)) (𝓝 l) := by
    apply tendsto_order.mpr
    constructor
    · intro a ha
      filter_upwards [self_mem_nhdsWithin (a := (-1:ℝ)) (s := Ioi (-1))] with t ht
      exact ha.trans (hX t ht).1
    · intro a ha
      have hH' := hH a ha
      filter_upwards [self_mem_nhdsWithin (a := (-1:ℝ)) (s := Ioi (-1)),
        eventually_nhdsWithin_of_eventually_nhds (eventually_lt_nhds hH')] with t ht ht'
      have hh := hX t ht
      apply (hmono.lt_iff_lt hh.1 ha).mp
      simpa only [hh.2] using ht'
  exact ⟨hp,ha,hmono,hz,hH,X,hXa,hX,hXl⟩

private theorem large_stationary_collar {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (b : ℝ)
    (hx : ∀ i, x i ≠ b) :
    ∀ᶠ u in atTop, deriv (Student2Half.kernelProfile x b) u ≠ 0 := by
  let q (i : Fin n) := (x i-b)^2
  have hq (i : Fin n) : 0 < q i := sq_pos_of_ne_zero (sub_ne_zero.mpr (hx i))
  obtain ⟨j,_,hj⟩ := Finset.exists_max_image Finset.univ q
    ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  let l := -(1/q j)
  let H := reciprocalShape q
  let M := reciprocalScale q
  have hn' : (0:ℝ) < n := Nat.cast_pos.mpr hn
  have ho : ∃ i, x i ≠ b := ⟨j,hx j⟩
  have hqj := hq j
  have hl : l < 0 := neg_neg_of_pos (div_pos one_pos hqj)
  obtain ⟨hPos,hHa,hHm,hHz,hGe,X,hXa,hX,hXl⟩ :=
    reciprocal_chart hn q hq j (fun i ↦ hj i (Finset.mem_univ _))
  let A (h : ℝ) := (∑ i, log (1+q i*X h))/n
  have hAna : AnalyticOnNhd ℝ A (Ioi (-1:ℝ)) := by
    intro h hh
    apply AnalyticAt.div_const
    apply Finset.analyticAt_fun_sum Finset.univ
    intro i _
    refine AnalyticAt.log (analyticAt_const.add (analyticAt_const.mul (hXa h hh))) ?_
    exact hPos _ (hX h hh).1 i
  have hX0 : X 0 = 0 :=
    hHm.injOn (hX 0 (by norm_num)).1 hl ((hX 0 (by norm_num)).2.trans hHz.symm)
  have hAl : Tendsto A (𝓝[>] (-1:ℝ)) atBot := by
    have hJ : Tendsto (fun h ↦ 1+q j*X h) (𝓝[>] (-1:ℝ)) (𝓝[>] 0) := by
      have he : 1+q j*l = 0 := by unfold l; field_simp [(hq j).ne'] <;> ring
      apply tendsto_nhdsWithin_iff.mpr
      refine ⟨?_,?_⟩
      · rw [← he]
        exact (hXl.const_mul (q j)).const_add 1
      · filter_upwards [self_mem_nhdsWithin (a := (-1:ℝ)) (s := Ioi (-1))] with h hh
        exact hPos _ (hX h hh).1 j
    have hjLog : Tendsto (fun h ↦ log (1+q j*X h)/n) (𝓝[>] (-1:ℝ)) atBot :=
      (tendsto_log_nhdsGT_zero.comp hJ).atBot_div_const hn'
    apply tendsto_atBot_mono' _ _ hjLog
    filter_upwards [self_mem_nhdsWithin (a := (-1:ℝ)) (s := Ioi (-1)),
      eventually_nhdsWithin_of_eventually_nhds
        (eventually_lt_nhds (show (-1:ℝ) < 0 by norm_num))] with h hh hneg
    apply div_le_div_of_nonneg_right _ hn'.le
    have hXneg : X h < 0 := by
      apply (hHm.lt_iff_lt (hX h hh).1 hl).mp
      rwa [(hX h hh).2,hHz]
    rw [← Finset.sum_singleton (f := fun i ↦ log (1+q i*X h))]
    apply Finset.sum_le_sum_of_subset_of_nonpos (Finset.singleton_subset_iff.mpr (Finset.mem_univ j))
    intro i _ _
    exact log_nonpos (hPos _ (hX h hh).1 i).le
      (by linarith only [mul_nonpos_of_nonneg_of_nonpos (hq i).le hXneg.le])
  have hAn : ¬ ∀ h ∈ Ioo (-1:ℝ) 1, A h - A (-h) = 2*h := by
    intro ha
    have hct : Tendsto (fun h ↦ A (-h)-2*(-h)) (𝓝[>] (-1:ℝ)) (𝓝 (A 1 - 2*1)) := by
      have hk : ContinuousAt (fun h ↦ A (-h)) (-1:ℝ) := by
        apply ContinuousAt.comp (f := fun z : ℝ ↦ -z) (g := A)
        · simpa using (hAna 1 (by norm_num)).continuousAt
        · fun_prop
      have hc : ContinuousAt (fun h ↦ A (-h)-2*(-h)) (-1:ℝ) :=
        hk.sub (by fun_prop)
      have ht := hc.continuousWithinAt (s := Ioi (-1:ℝ)) |>.tendsto
      simpa only [neg_neg] using ht
    have he : A =ᶠ[𝓝[>] (-1:ℝ)] fun h ↦ A (-h)-2*(-h) := by
      filter_upwards [self_mem_nhdsWithin (a := (-1:ℝ)) (s := Ioi (-1)),
        eventually_nhdsWithin_of_eventually_nhds
          (eventually_lt_nhds (show (-1:ℝ) < 1 by norm_num))] with h hh hh'
      change -1 < h at hh
      have he' := ha h ⟨hh,hh'⟩
      linarith only [he']
    exact (not_tendsto_atBot_of_tendsto_nhds (hct.congr' he.symm)) hAl
  push_neg at hAn
  have he := CX2SigmoidLaplace.score_eventually_ne (hAna.mono (fun h hh ↦ hh.1)) hAn
  have hChart (u : ℝ) (hu : 0 < u) :
      H u⁻¹ = (Student2Half.kernelShape x b u)⁻¹ := by
    let W := Student2Half.residualWeight x b u
    have hw := weight_pos x b hu ho
    have hv := (Student2Half.kernelProfile_eq_scaleProfile x b ho hu).1
    have he (i : Fin n) : (1+q i*u⁻¹)⁻¹ = 1-q i/(u+q i) := by
      have hp : 0 < u+q i := by positivity [hq i]
      rw [← div_eq_mul_inv, show 1+q i/u = (u+q i)/u by field_simp, inv_div]
      field_simp
      ring
    have hM : M u⁻¹ = n-W := by
      unfold M reciprocalScale W Student2Half.residualWeight
      simp only [he, Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, mul_one]
      rfl
    have hM0 : 0 < M u⁻¹ := by
      apply Finset.sum_pos' (fun i _ ↦ by positivity [hq i])
      exact ⟨j,Finset.mem_univ _,by positivity⟩
    change (n:ℝ)/M u⁻¹-1 = (n/W-1)⁻¹
    have hv' : 0 < (n:ℝ)/W-1 := hv
    have hDiff : 0 < (n:ℝ)-W := hM ▸ hM0
    have hw' : 0 < W := hw
    rw [hM, inv_eq_one_div]
    field_simp [hw'.ne',hDiff.ne',hv'.ne']
    <;> ring
  have hHH : Tendsto (fun u ↦ H u⁻¹) atTop (𝓝[>] 0) := by
    apply tendsto_nhdsWithin_iff.mpr
    refine ⟨?_,?_⟩
    · change Tendsto (reciprocalShape q ∘ Inv.inv) atTop (𝓝 0)
      simpa only [hHz] using (hHa 0 hl).continuousAt.tendsto.comp tendsto_inv_atTop_zero
    · filter_upwards [eventually_gt_atTop (0:ℝ)] with u hu
      rw [hChart u hu]
      exact inv_pos.mpr (Student2Half.kernelProfile_eq_scaleProfile x b ho hu).1
  filter_upwards [hHH.eventually he,eventually_gt_atTop (0:ℝ)] with u hne hu
  intro hz
  have hV := (Student2Half.kernelProfile_eq_scaleProfile x b ho hu).1
  have hHpos : 0 < H u⁻¹ := by rw [hChart u hu]; exact inv_pos.mpr hV
  have hXU : X (H u⁻¹) = u⁻¹ :=
    hHm.injOn (hX _ (by linarith)).1 (hl.trans (inv_pos.mpr hu))
      (hX _ (by linarith)).2
  have hA : A (H u⁻¹) = dataLogs x b u/n := by
    simp [A, hXU, dataLogs, q, div_eq_mul_inv]
  have hs : CX2SigmoidLaplace.score (H u⁻¹) = 2*gammaScore (Student2Half.kernelShape x b u) := by
    rw [CX2SigmoidLaplace.score_positive_reciprocal hHpos, hChart u hu, inv_inv]
    simp only [gammaScore,neg_mul]
  apply hne
  rw [hA, hs, (stationary_iff x b ho hu).mp hz]
  field_simp

private theorem gamma_score_lower {v : ℝ} (hv : 0 < v) : 1/(2*v) ≤ gammaScore v := by
  have hi := integrableOn_exp_mul_Ioi (a := -v) (neg_neg_of_pos hv) (0:ℝ)
  have hI (c : ℝ) : IntegrableOn (fun t : ℝ ↦ c*exp (-v*t)) (Ioi 0) := by
    exact hi.const_mul c
  have hc : Continuous (fun t ↦ exp (-v*t)/(1+exp (-t))) := by
    apply Continuous.div (by fun_prop) (by fun_prop)
    intro t
    positivity
  have hb : IntegrableOn (fun t ↦ exp (-v*t)/(1+exp (-t))) (Ioi 0) := by
    apply (hI 1).mono' hc.aestronglyMeasurable
    filter_upwards [ae_restrict_mem (μ := volume)
      (measurableSet_Ioi : MeasurableSet (Ioi (0:ℝ)))] with t ht
    rw [Real.norm_of_nonneg (by positivity),one_mul]
    apply div_le_self (exp_pos _).le
    linarith only [exp_pos (-t)]
  calc
    _ = ∫ t in Ioi (0:ℝ), (1/2)*exp (-v*t) := by
      rw [integral_const_mul]
      rw [integral_exp_mul_Ioi (neg_neg_of_pos hv)]
      simp
      ring
    _ ≤ gammaScore v := by
      apply setIntegral_mono_on (hI (1/2)) hb measurableSet_Ioi
      intro t ht
      apply (le_div_iff₀ (show 0 < 1+exp (-t) by positivity)).mpr
      have he := exp_le_one_iff.mpr (neg_nonpos.mpr ht.le)
      have hh := mul_le_mul_of_nonneg_left he (show 0 ≤ (1/2)*exp (-v*t) by positivity)
      linarith only [hh]

private theorem log_sqrt_upper {z : ℝ} (hz : 0 ≤ z) :
    log (1+z) ≤ 2*sqrt z := by
  have hh : (1+sqrt z)^2 = 1+z+2*sqrt z := by
    nlinarith only [sq_sqrt hz]
  have h := log_le_log (show 0 < 1+z by positivity)
    (show 1+z ≤ (1+sqrt z)^2 by rw [hh]; linarith [sqrt_nonneg z])
  rw [log_pow] at h
  have he := log_le_sub_one_of_pos (show 0 < 1+sqrt z by positivity)
  norm_num at h
  linarith

private theorem small_stationary_collar {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (b : ℝ)
    (hx : ∀ i, x i ≠ b) :
    ∃ δ > 0, ∀ u ∈ Ioo (0:ℝ) δ, deriv (Student2Half.kernelProfile x b) u ≠ 0 := by
  let q (i : Fin n) := (x i-b)^2
  have hq (i : Fin n) : 0 < q i := sq_pos_of_ne_zero (sub_ne_zero.mpr (hx i))
  obtain ⟨j,_,hj⟩ := Finset.exists_min_image Finset.univ q
    ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  let r := q j
  have hr : 0 < r := hq j
  let C := ∑ i, sqrt (q i)
  have hC : 0 < C := Finset.sum_pos' (fun i _ ↦ sqrt_nonneg (q i))
    ⟨j,Finset.mem_univ _,sqrt_pos.mpr hr⟩
  have hn' : (0:ℝ) < n := Nat.cast_pos.mpr hn
  let e := n*r/(4*C)
  have he : 0 < e := by unfold e; positivity
  refine ⟨e^2,sq_pos_of_pos he,?_⟩
  intro u hu hstat
  let v := Student2Half.kernelShape x b u
  let W := Student2Half.residualWeight x b u
  have hu0 : 0 < u := hu.1
  have hX : ∃ i, x i ≠ b := ⟨j,hx j⟩
  have hv : 0 < v := (Student2Half.kernelProfile_eq_scaleProfile x b hX hu0).1
  have hW : 0 < W := weight_pos x b hu0 hX
  have hle : n*(r/(u+r)) ≤ W := by
    have hh (i : Fin n) : r/(u+r) ≤ q i/(u+q i) := by
      rw [div_le_div_iff₀ (by positivity) (by positivity [hq i])]
      have hi := mul_le_mul_of_nonneg_left (hj i (Finset.mem_univ _)) hu0.le
      linarith only [hi]
    simpa [W,Student2Half.residualWeight, q] using
      (Finset.sum_le_sum (s := Finset.univ) fun i _ ↦ hh i)
  have hvle : v ≤ u/r := by
    have hd : (n:ℝ)/W ≤ (u+r)/r := by
      calc
        _ ≤ n/(n*(r/(u+r))) := div_le_div_of_nonneg_left hn'.le (by positivity) hle
        _ = _ := by field_simp
    have hh : v = (n:ℝ)/W-1 := rfl
    rw [hh]
    linarith only [hd, add_div u r r, div_self hr.ne']
  have hg : (n:ℝ)*r/u ≤ 2*n*gammaScore v := by
    have h₁ := one_div_le_one_div_of_le hv hvle
    have h₂ : 1/(u/r) = r/u := by field_simp
    rw [h₂] at h₁
    have h₃ := mul_le_mul_of_nonneg_left h₁ hn'.le
    have h₄ := mul_le_mul_of_nonneg_left (gamma_score_lower hv) (show 0 ≤ 2*(n:ℝ) by positivity)
    have h₅ : 2*n*(1/(2*v)) = n*(1/v) := by field_simp
    rw [h₅] at h₄
    rw [mul_div_assoc]
    exact h₃.trans h₄
  have hSqrt : sqrt u < e := (sqrt_lt' he).mpr hu.2
  have hd (i : Fin n) : u*log (1+q i/u) ≤ 2*sqrt u*sqrt (q i) := by
    have h := mul_le_mul_of_nonneg_left (log_sqrt_upper (div_nonneg (hq i).le hu0.le)) hu0.le
    rw [sqrt_div (hq i).le] at h
    convert h using 1
    have hv : sqrt u ≠ 0 := (sqrt_pos.mpr hu0).ne'
    field_simp
    rw [sq_sqrt hu0.le]
    <;> ring
  have hl : u*dataLogs x b u ≤ 2*sqrt u*C := by
    unfold dataLogs C
    rw [Finset.mul_sum,Finset.mul_sum]
    exact Finset.sum_le_sum fun i _ ↦ hd i
  have hcontr : u*(2*n*gammaScore v) < (n:ℝ)*r := by
    have h := (stationary_iff x b hX hu0).mp hstat
    rw [← h]
    apply hl.trans_lt
    have ht := mul_lt_mul_of_pos_right hSqrt hC
    have hh : e*C = n*r/4 := by unfold e; field_simp
    rw [hh] at ht
    linarith only [ht,mul_pos hn' hr]
  have hh := mul_le_mul_of_nonneg_left hg hu0.le
  have heq : u*((n:ℝ)*r/u) = n*r := by field_simp
  rw [heq] at hh
  exact hcontr.not_ge hh

/-- The positive squared-width stationary set of the held-endpoint
profile is finite. Both escape ends are excluded, including arbitrary
moment cancellations at the normal end. -/
theorem stationary_widths_finite {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (b : ℝ)
    (hx : ∀ i, x i ≠ b) :
    Set.Finite {u ∈ Ioi (0:ℝ) | deriv (Student2Half.kernelProfile x b) u = 0} := by
  obtain ⟨a,ha,hlo⟩ := small_stationary_collar hn x b hx
  obtain ⟨c,hhi⟩ := eventually_atTop.mp (large_stationary_collar hn x b hx)
  have hX : ∃ i, x i ≠ b := ⟨⟨0,hn⟩,hx _⟩
  rcases Student2Half.kernelProfile_compact_stationary x b hX (c := c) ha with hF | hFlat
  · refine hF.subset ?_
    rintro u ⟨hu,hD⟩
    refine ⟨⟨?_,?_⟩,hD⟩
    · by_contra! h
      exact hlo u ⟨hu,h⟩ hD
    · by_contra! h
      exact hhi u h.le hD
  · let u := max 1 c
    have hu : 0 < u := zero_lt_one.trans_le (le_max_left _ _)
    have hEq : Student2Half.kernelProfile x b =ᶠ[𝓝 u]
        (fun _ ↦ Student2Half.kernelProfile x b u) := by
      filter_upwards [Ioi_mem_nhds hu] with v hv
      exact hFlat v hv u hu
    exact ((hhi u (le_max_right _ _)) (hEq.deriv_eq.trans (deriv_const _ _))).elim

private theorem ordinary_shape_deriv {n : ℕ} (x : Fin n → ℝ) (b : ℝ)
    {v s : ℝ} (hv : 0 < v) (hs : 0 < s) (hS : TDist.scaleScore x b v s = 0) :
    HasDerivAt (fun t ↦ SkewLSHalfT.likelihood x b t s)
      (SkewLSHalfT.likelihood x b v s *
        (n*gammaScore v-dataLogs x b (v*s^2)/2)) v := by
  let U (t : ℝ) := t*s^2
  have hU : HasDerivAt U (s^2) v := by
    change HasDerivAt (fun t : ℝ ↦ id t*s^2) (s^2) v
    simpa only [one_mul] using (hasDerivAt_id v).mul_const (s^2)
  have hscore : (v+1)*Student2Half.residualWeight x b (U v) = n := by
    unfold TDist.scaleScore at hS
    unfold Student2Half.residualWeight
    rw [Finset.mul_sum]
    simp_rw [← mul_div_assoc]
    exact sub_eq_zero.mp hS
  have he (t : ℝ) (ht : 0 < t) : sqrt (U t/t) = s := by
    unfold U
    rw [mul_comm, mul_div_cancel_right₀ _ ht.ne',sqrt_sq_eq_abs,abs_of_pos hs]
  have hd := width_height_deriv x b (hasDerivAt_id v) hU hv (by unfold U; positivity) hscore
  have hh : HasDerivAt (fun t ↦ log (SkewLSHalfT.likelihood x b t s))
      (n*gammaScore v-dataLogs x b (v*s^2)/2) v := by
    rw [one_mul] at hd
    apply hd.congr_of_eventuallyEq
    filter_upwards [Ioi_mem_nhds hv] with t ht
    have h := width_log x b ht (show 0 < U t from mul_pos ht (sq_pos_of_pos hs))
    rwa [he t ht] at h
  have Hp (t : ℝ) : 0 < SkewLSHalfT.likelihood x b t s := by
    unfold SkewLSHalfT.likelihood TDist.likelihood
    positivity
  have hx := hh.exp
  rw [exp_log (Hp v)] at hx
  exact hx.congr_of_eventuallyEq
    (Eventually.of_forall (fun t ↦ (exp_log (Hp t)).symm))

private theorem stationary_shape_image {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (b : ℝ)
    (hx : ∀ i, x i ≠ b) :
    {v ∈ Ioi (0:ℝ) | ∃ s > 0, TDist.scaleScore x b v s = 0 ∧
        HasDerivAt (fun t ↦ SkewLSHalfT.likelihood x b t s) 0 v} =
      Student2Half.kernelShape x b '' {u ∈ Ioi (0:ℝ) |
        deriv (Student2Half.kernelProfile x b) u = 0} := by
  have hX : ∃ i, x i ≠ b := ⟨⟨0,hn⟩,hx _⟩
  ext v
  constructor
  · rintro ⟨hv,s,hs,hS,hstat⟩
    let u := v*s^2
    have hu : 0 < u := by unfold u; change 0 < v at hv; positivity
    have hW := weight_pos x b hu hX
    have hS' : (v+1)*Student2Half.residualWeight x b u = n := by
      unfold Student2Half.residualWeight TDist.scaleScore at *
      rw [Finset.mul_sum]
      simp_rw [← mul_div_assoc]
      exact sub_eq_zero.mp hS
    have he : Student2Half.kernelShape x b u = v := by
      unfold Student2Half.kernelShape
      rw [← hS',mul_div_cancel_right₀ _ hW.ne',add_sub_cancel_right]
    refine ⟨u,⟨hu,?_⟩,he⟩
    apply (stationary_iff x b hX hu).mpr
    have hD := (ordinary_shape_deriv x b hv hs hS).unique hstat
    have hL : SkewLSHalfT.likelihood x b v s ≠ 0 := by
      unfold SkewLSHalfT.likelihood TDist.likelihood
      positivity
    have hh := (mul_eq_zero.mp hD).resolve_left hL
    rw [he]
    linarith only [hh]
  · rintro ⟨u,⟨hu,hd⟩,rfl⟩
    let v := Student2Half.kernelShape x b u
    let s := sqrt (u/v)
    obtain ⟨hv,hs,hS,_,_⟩ := Student2Half.kernelProfile_eq_scaleProfile x b hX hu
    have hv' : 0 < v := hv
    have hu' : 0 < u := hu
    have hZ : v*s^2 = u := by
      unfold s
      rw [sq_sqrt (div_nonneg hu'.le hv'.le)]
      field_simp
    refine ⟨hv,s,hs,hS,?_⟩
    have h := ordinary_shape_deriv x b hv hs hS
    rw [hZ,(stationary_iff x b hX hu).mp hd,
      show n*gammaScore v-(2*n*gammaScore v)/2=0 by ring,mul_zero] at h
    exact h

/-- The ordered stationary comparison and global finiteness hold together
with the weighted a.e. uniqueness and exact escape branches of the
held-endpoint half-Student likelihood. -/
theorem held_mu {n : ℕ} (b : ℝ) (k : ℕ) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, b ≤ x i) →
      (∃ i j, b < x i ∧ b < x j ∧ x i ≠ x j) →
      let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
      let L := fun p : ℝ × ℝ ↦ SkewLSHalfT.likelihood (AE7Student.withCenter w x b k) b p.1 p.2
      (∃ p ∈ D, IsMaxOn L D p) →
      (∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
      ∀ p ∈ D, IsMaxOn L D p → ∀ a > 0,
        (2 : ℝ)^(Fintype.card (Σ i, Fin (w i)) + k) *
          (∏ i, TDist.normalDensity b a (AE7Student.withCenter w x b k i)) < L p) ∧
    (∀ x : Fin n → ℝ, (∀ i, b ≤ x i) →
      let y := AE7Student.withCenter w x b k
      let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
      let L := fun p : ℝ × ℝ ↦ SkewLSHalfT.likelihood y b p.1 p.2
      ((¬ BddAbove (L '' D)) ↔ ∃ i, y i = b) ∧
      ((∀ i, y i ≠ b) → (¬ ∃ p ∈ D, IsMaxOn L D p) →
        IsLUB (L '' D) (SkewLSHalfT.normalFace y b)) ∧
      ((¬ ∃ i j, y i ≠ b ∧ y j ≠ b ∧ (y i-b)^2 ≠ (y j-b)^2) →
        ¬ ∃ p ∈ D, IsMaxOn L D p) ∧
      ((∀ i, y i ≠ b) → ∀ v > 0,
        ∃! s, s ∈ Ioi 0 ∧ IsMaxOn (SkewLSHalfT.logLik y b v) (Ioi 0) s) ∧
      ((∃ p ∈ D, IsMaxOn L D p) ↔ (∀ i, y i ≠ b) ∧ ∃ v > 0, ∃ a > 0,
        TDist.scaleScore y b v a = 0 ∧
        HasDerivAt (fun u ↦ SkewLSHalfT.likelihood y b u a) 0 v ∧
        SkewLSHalfT.normalFace y b ≤ L (v,a)) ∧
      ((∀ i, y i ≠ b) →
        let P := Student2Half.kernelProfile y b
        let V := Student2Half.kernelShape y b
        let R := {u ∈ Ioi (0:ℝ) | deriv P u = 0}
        Set.Finite R ∧
        {v ∈ Ioi (0:ℝ) | ∃ s > 0, TDist.scaleScore y b v s = 0 ∧
          HasDerivAt (fun t ↦ SkewLSHalfT.likelihood y b t s) 0 v} = V '' R ∧
        Set.Finite (V '' R) ∧
        ∀ u ∈ R, ∀ v ∈ R, P u ≤ P v ↔ shapeHeight (V u) u ≤ shapeHeight (V v) v)) := by
  obtain ⟨hA,hB⟩ := AE7Student.ht_mu b k w hw hn
  refine ⟨hA,?_⟩
  intro x hx
  obtain ⟨hContact,hNormal,hOne,hScale,hOpt,_⟩ := hB x hx
  refine ⟨hContact,hNormal,hOne,hScale,hOpt,?_⟩
  intro hoff P V R
  have hN : 0 < Fintype.card (Σ i, Fin (w i)) + k := by
    let i : Fin n := ⟨0,hn⟩
    have hcard : 0 < Fintype.card (Σ j, Fin (w j)) :=
      Fintype.card_pos_iff.mpr ⟨⟨i,⟨0,hw i⟩⟩⟩
    omega
  let y := AE7Student.withCenter w x b k
  have hF : Set.Finite R := stationary_widths_finite hN y b hoff
  refine ⟨hF,stationary_shape_image hN y b hoff,hF.image V,?_⟩
  rintro u ⟨hu,hsu⟩ v ⟨hv,hsv⟩
  exact stationary_height_le_iff y b ⟨⟨0,hN⟩,hoff _⟩ hu hv hsu hsv

private theorem student_stationary_height {n : ℕ} (x : Fin n → ℝ) (m : ℝ)
    {v u : ℝ} (hv : 0 < v) (hu : 0 < u)
    (hs : HasDerivAt (fun z ↦ TDist.logLik x m z (sqrt (u/z))) 0 v) :
    TDist.logLik x m v (sqrt (u/v)) = n*(shapeHeight v u-log π/2) := by
  let a := sqrt (u/v)
  have ha : 0 < a := sqrt_pos.mpr (div_pos hu hv)
  have hs' : v*a^2 = u := by unfold a; rw [sq_sqrt (by positivity)]; field_simp
  have hN : TDist.logNormalizer v-log a = gammaHeight v-log (π*u)/2 := by
    unfold TDist.logNormalizer a gammaHeight
    rw [log_sqrt (by positivity),log_div hu.ne' hv.ne',log_mul hv.ne' pi_pos.ne',
      log_mul pi_pos.ne' hu.ne']
    ring
  have hD := (Student2WidthWitness.student_squared_width_shape_score x m hu hv).unique hs
  change n*gammaScore v-dataLogs x m u/2 = 0 at hD
  have hd : dataLogs x m u = 2*n*gammaScore v := by linarith only [hD]
  change TDist.logLik x m v a = _
  unfold TDist.logLik
  simp_rw [hs',hN]
  rw [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,
    ← Finset.mul_sum]
  change n*(gammaHeight v-log (π*u)/2)-(v+1)/2*dataLogs x m u = _
  rw [hd,log_mul pi_pos.ne' hu.ne']
  unfold shapeHeight
  ring

/-- For two ordinary Student stationary candidates the exact height
comparison depends on the df and squared kernel widths. The candidates
can have different locations. -/
theorem lst_stationary_height_le_iff {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (m₁ m₂ : ℝ) {v₁ v₂ u₁ u₂ : ℝ}
    (hv₁ : 0 < v₁) (hv₂ : 0 < v₂) (hu₁ : 0 < u₁) (hu₂ : 0 < u₂)
    (hs₁ : HasDerivAt (fun z ↦ TDist.logLik x m₁ z (sqrt (u₁/z))) 0 v₁)
    (hs₂ : HasDerivAt (fun z ↦ TDist.logLik x m₂ z (sqrt (u₂/z))) 0 v₂) :
    TDist.likelihood x m₁ v₁ (sqrt (u₁/v₁)) ≤ TDist.likelihood x m₂ v₂ (sqrt (u₂/v₂)) ↔
      shapeHeight v₁ u₁ ≤ shapeHeight v₂ u₂ := by
  unfold TDist.likelihood
  rw [exp_le_exp,student_stationary_height x m₁ hv₁ hu₁ hs₁,
    student_stationary_height x m₂ hv₂ hu₂ hs₂,mul_le_mul_iff_right₀ (Nat.cast_pos.mpr hn),
    sub_le_sub_iff_right]

end

end UnivariateML.CX2HalfT

end
