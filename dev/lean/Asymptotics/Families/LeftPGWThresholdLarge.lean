module
public import Asymptotics.Families.LeftPGWThresholdCollar
import all UnivariateML.Family.PGWEnvelope
import all Asymptotics.Families.BurrSeamConfine

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftPGWThresholdLarge
open PowerLayerExperiment LeftPGWThresholdTruth LeftPGWThresholdCollar WeibullClan
open BurrSeamConfine (window mean_le mean_affine)
open UnivariateML.PGWEnvelope (loss softplus logistic point_bounds softplus_ratio softplus_pos softplus_lower logistic_pos logistic_le_one logistic_le_exp loss_bound)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}

theorem point_eq (y : ℝ) {q : PGW.Param} (hq : q∈chartDomain) :
    PGW.logChartDensity y q=log (q.1*q.2.2*logistic (q.1*(y-q.2.1)))+
      loss (q.2.2*softplus (q.1*(y-q.2.1))) := by
  have H := pgw_log_sum hq (fun _ : Fin 1 ↦ y)
  simpa [UnivariateML.PGWEnvelope.logProduct] using H

theorem softplus_mono : Monotone softplus := by
  intro x y h
  unfold softplus
  exact log_le_log (by positivity) (by linarith [exp_le_exp.mpr h])

theorem cutoff_linear (T C η : ℝ) (hη : 0<η) :
    ∃ B>0,∀ b>B,T>log b-η*b+C := by
  let r := η/2
  have hr : 0<r := half_pos hη
  let B := max 1 ((C-T-log r)/r)
  refine ⟨B,zero_lt_one.trans_le (le_max_left _ _),?_⟩
  intro b hB
  have hb' : 0<b := lt_of_lt_of_le zero_lt_one ((le_max_left _ _).trans hB.le)
  have H := log_le_sub_one_of_pos (mul_pos hr hb')
  rw [log_mul hr.ne' hb'.ne'] at H
  have H' := (div_lt_iff₀ hr).mp ((le_max_right _ _).trans_lt hB)
  dsimp [r] at H H'
  nlinarith

theorem location_upper (ha : 0<a) (s : IIDSample P (conditionalLaw a))
    {η₁ η₂ T : ℝ} (hη₁ : 0<η₁) (hη₂ : 0<η₂) :
    ∃ B>0,∀ n w, w∈event s 1 2 η₁ n → w∈event s 4 5 η₂ n → ∀ q∈chartDomain,B<q.1 →
      T≤empiricalMean s (fun y ↦ PGW.logChartDensity y q) n w → q.2.1<3 := by
  let _ := conditionalLaw_probability ha
  let η := min η₁ η₂
  have hη : 0<η := lt_min hη₁ hη₂
  obtain ⟨B,hB,hcut⟩ := cutoff_linear T (η*log 2/2) (η/2) (half_pos hη)
  refine ⟨max B 1,by positivity,?_⟩
  intro n w h₁ h₂ q hq hb hT
  by_contra! hv
  let z (y : ℝ) := q.1*(y-q.2.1)
  let u (y : ℝ) := q.2.2*softplus (z y)
  have hu (y : ℝ) : 0<u y := mul_pos hq.2 (softplus_pos _)
  have hz : z 4-z 2=2*q.1 := by unfold z; ring
  have hs : z 2≤-(2*q.1)/2 := by
    unfold z
    nlinarith only [mul_le_mul_of_nonneg_left hv hq.1.le]
  have hR := softplus_ratio (show 0<2*q.1 by exact mul_pos (by norm_num) hq.1) hz hs
  have hr : log (u 2)-log (u 4)≤log 2-q.1 := by
    unfold u
    rw [log_mul hq.2.ne' (softplus_pos _).ne',log_mul hq.2.ne' (softplus_pos _).ne']
    linarith
  let C := (q.1-log 2)/2
  have hC : 0<C := by
    have hlog := log_le_sub_one_of_pos (show 0<(2:ℝ) by norm_num)
    dsimp [C]
    linarith [(le_max_right B 1).trans_lt hb]
  have hmono : Monotone u := fun x y h ↦ mul_le_mul_of_nonneg_left
    (softplus_mono (show z x≤z y from mul_le_mul_of_nonneg_left (sub_le_sub_right h _) hq.1.le)) hq.2.le
  have hP (y : ℝ) := point_bounds (z:=z y) hq.1 hq.2
  have hE (y : ℝ) : PGW.logChartDensity y q=
      log (q.1*q.2.2*logistic (z y))+loss (u y) := point_eq y hq
  have hbound : T≤log q.1-η*C := by
    by_cases h : log (u 2)≤ -C
    · have H (y : ℝ) : PGW.logChartDensity y q≤log q.1-C*window 1 2 y := by
        rw [hE]
        by_cases hy : y∈Ioo (1:ℝ) 2
        · rw [window,indicator_of_mem hy,mul_one]
          have H := log_le_log (hu y) (hmono hy.2.le)
          linarith [(hP y).2.1]
        · rw [window,indicator_of_notMem hy,mul_zero,sub_zero]
          exact (hP y).1
      have hM := mean_le s (n:=n) (w:=w) H
      rw [mean_affine s h₁.1] at hM
      have hwin := mul_le_mul_of_nonneg_left ((min_le_left η₁ η₂).trans h₁.2) hC.le
      linarith
    · have hl : C≤log (u 4) := by dsimp [C] at *; linarith
      have H (y : ℝ) : PGW.logChartDensity y q≤log q.1-C*window 4 5 y := by
        rw [hE]
        by_cases hy : y∈Ioo (4:ℝ) 5
        · rw [window,indicator_of_mem hy,mul_one]
          have H := log_le_log (hu 4) (hmono hy.1.le)
          linarith [(hP y).2.2.1]
        · rw [window,indicator_of_notMem hy,mul_zero,sub_zero]
          exact (hP y).1
      have hM := mean_le s (n:=n) (w:=w) H
      rw [mean_affine s h₂.1] at hM
      have hwin := mul_le_mul_of_nonneg_left ((min_le_right η₁ η₂).trans h₂.2) hC.le
      linarith
  have hh := hcut q.1 ((le_max_left _ _).trans_lt hb)
  dsimp [C] at hbound
  linarith

theorem rate_location_bounds (ha : 0<a) (s : IIDSample P (conditionalLaw a))
    {η T : ℝ} (hη : 0<η) :
    ∃ lo hi D : ℝ,0<lo ∧ 0<hi ∧ 0<D ∧
      ∀ n w, w∈event s 4 5 η n → ∀ q∈chartDomain,q.2.1<3 →
      T≤empiricalMean s (fun y ↦ PGW.logChartDensity y q) n w →
      q.1*q.2.2∈Icc lo hi ∧ -D≤q.2.1 := by
  let _ := conditionalLaw_probability ha
  let lo := exp T
  let hi := max 1 (2*(|T|+1)/η)
  let D := max 1 ((log hi+1-T)/(η*lo))
  have hlo : 0<lo := exp_pos _
  have hhi : 0<hi := zero_lt_one.trans_le (le_max_left _ _)
  have hD : 0<D := zero_lt_one.trans_le (le_max_left _ _)
  refine ⟨lo,hi,D,hlo,hhi,hD,?_⟩
  intro n w h₂ q hq hv hT
  let k := q.1*q.2.2
  let z (y : ℝ) := q.1*(y-q.2.1)
  let u (y : ℝ) := q.2.2*softplus (z y)
  have hk : 0<k := mul_pos hq.1 hq.2
  have hu (y : ℝ) : 0<u y := mul_pos hq.2 (softplus_pos _)
  have hp (y : ℝ) : PGW.logChartDensity y q≤log k := by rw [point_eq y hq]; exact (point_bounds hq.1 hq.2).2.2.2
  have hl : lo≤k := by
    have h := mean_le s (n:=n) (w:=w) hp
    have he : empiricalMean s (fun _ : ℝ ↦ log k) n w=log k := by
      unfold empiricalMean
      simp [smul_eq_mul,Nat.cast_ne_zero.mpr h₂.1.ne']
    unfold lo
    rw [← exp_log hk]
    exact exp_le_exp.mpr (hT.trans (he ▸ h))
  have hpoint (y : ℝ) : PGW.logChartDensity y q≤log k-u y^2/2 := by
    rw [point_eq y hq]
    have H := log_le_log (mul_pos hk (logistic_pos (z y)))
      (mul_le_of_le_one_right hk.le (logistic_le_one (z y)))
    change log (k*logistic (z y))+loss (u y)≤_
    linarith [loss_bound (hu y).le]
  have hL (y : ℝ) (hy : y∈Ioo (4:ℝ) 5) : k≤u y := by
    have H := mul_le_mul_of_nonneg_left (show q.1≤z y from
      by unfold z; nlinarith only [mul_le_mul_of_nonneg_left (show 1≤y-q.2.1 by linarith [hy.1]) hq.1.le]) hq.2.le
    exact (show k≤q.2.2*z y by unfold k; linarith).trans (mul_le_mul_of_nonneg_left (softplus_lower _) hq.2.le)
  have hP (y : ℝ) : PGW.logChartDensity y q≤log k-(k^2/2)*window 4 5 y := by
    by_cases hy : y∈Ioo (4:ℝ) 5
    · rw [window,indicator_of_mem hy,mul_one]
      have H : k^2≤u y^2 := by gcongr; exact hL y hy
      linarith [hpoint y]
    · simpa [window,indicator_of_notMem hy] using hp y
  have H := mean_le s (n:=n) (w:=w) hP
  rw [mean_affine s h₂.1] at H
  have HH := mul_le_mul_of_nonneg_left h₂.2 (show 0≤k^2/2 by positivity)
  have hquad : T≤log k-η*k^2/2 := by linarith
  have hK : k≤hi := by
    by_contra! hbad
    have h' := (div_lt_iff₀ hη).mp ((le_max_right _ _).trans_lt hbad)
    have h1 := (le_max_left _ _).trans_lt hbad
    have hh := mul_lt_mul_of_pos_right h' hk
    have H := mul_lt_mul_of_pos_left h1 (show 0 < |T|+1 by positivity)
    have H' := mul_le_mul_of_nonneg_left h1.le (abs_nonneg T)
    nlinarith only [hquad,log_le_sub_one_of_pos hk,hh,H,H',neg_abs_le T]
  have hV : -D≤q.2.1 := by
    by_contra! hh
    have hv0 : q.2.1<0 := by linarith
    have hP' (y : ℝ) : PGW.logChartDensity y q≤log k-(k*(-q.2.1)-1)*window 4 5 y := by
      by_cases hy : y∈Ioo (4:ℝ) 5
      · rw [window,indicator_of_mem hy,mul_one]
        have hU : k*(-q.2.1)≤u y := by
          have H := mul_le_mul_of_nonneg_left (show q.1*(-q.2.1)≤z y by unfold z; nlinarith only [mul_nonneg hq.1.le (show 0≤y by linarith [hy.1])]) hq.2.le
          exact (show k*(-q.2.1)≤q.2.2*z y by unfold k; linarith).trans (mul_le_mul_of_nonneg_left (softplus_lower _) hq.2.le)
        nlinarith only [hpoint y,hU,sq_nonneg (u y-1)]
      · simpa [window,indicator_of_notMem hy] using hp y
    have H := mean_le s (n:=n) (w:=w) hP'
    rw [mean_affine s h₂.1] at H
    have hηle : η≤1 := by
      have H := mean_le s (n:=n) (w:=w) (fun y ↦ show window 4 5 y≤1 by
        by_cases hy : y∈Ioo (4:ℝ) 5 <;> simp [window,hy])
      have he : empiricalMean s (fun _ : ℝ ↦ (1:ℝ)) n w=1 := by unfold empiricalMean; simp [smul_eq_mul,Nat.cast_ne_zero.mpr h₂.1.ne']
      exact h₂.2.trans (he ▸ H)
    have hU := mul_le_mul_of_nonneg_left hl (neg_nonneg.mpr hv0.le)
    have hWW := mul_le_mul_of_nonneg_right h₂.2 (show 0≤k*(-q.2.1) by exact mul_nonneg hk.le (neg_nonneg.mpr hv0.le))
    have hW := mean_le s (n:=n) (w:=w) (fun y ↦ show window 4 5 y≤1 by
      by_cases hy : y∈Ioo (4:ℝ) 5 <;> simp [window,hy])
    have he : empiricalMean s (fun _ : ℝ ↦ (1:ℝ)) n w=1 := by unfold empiricalMean; simp [smul_eq_mul,Nat.cast_ne_zero.mpr h₂.1.ne']
    rw [he] at hW
    have hD' : (log hi+1-T)/(η*lo)< -q.2.1 := by
      have h := le_max_right (1:ℝ) ((log hi+1-T)/(η*lo))
      linarith
    have hD'' := (div_lt_iff₀ (mul_pos hη hlo)).mp hD'
    have HH := mul_le_mul_of_nonneg_left hU hη.le
    nlinarith only [H,hT,hD'',hWW,hW,HH,log_le_log hk hK]
  exact ⟨⟨hl,hK⟩,hV⟩

#print axioms location_upper
#print axioms rate_location_bounds
end Asymptotics.LeftPGWThresholdLarge
