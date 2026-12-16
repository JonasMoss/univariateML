module

public import Asymptotics.Endpoint.PowerBeta
public import Asymptotics.Threshold.Exponential
import Asymptotics.Reparam.Delta
public import UnivariateML.Family.GPD
import all UnivariateML.Family.Base7bGPD
import all UnivariateML.Family.J3GPD
import Asymptotics.Wald.Consistency
import Mathlib.Algebra.Order.Chebyshev
import Mathlib.Analysis.Calculus.LocalExtr.Basic

set_option linter.style.header false

/-! # GPD with held threshold: joint endpoint and shape calculus

## Deviations

The global consistency proof includes the uniform boundary via the
lemmas with suffix `_one_le`. It assumes a measurable exact fit at each
positive sample size. Fractional oracle limits still require strict
inequalities. The uniform limiting law has a separate profile argument.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal BigOperators

namespace Asymptotics.Endpoint.GPDJoint

/-- Full fitted GPD density for positive excesses, including the uniform
contact at shape -1 and the exponential seam at shape zero. -/
@[expose] noncomputable def density (x σ ξ : ℝ) : ℝ :=
  if 0 < σ ∧ 0 ≤ x ∧ -1 ≤ ξ then
    if ξ = 0 then (Real.exp (-x/σ))/σ
    else if 0 < 1 + ξ*x/σ then (1+ξ*x/σ)^(-1-1/ξ)/σ
    else if ξ = -1 ∧ x = σ then 1/σ else 0
  else 0

/-- The smooth branch is the exponential of the existing GPD log density,
including the zero-shape extension. -/
theorem density_interior {x σ ξ : ℝ} (hs : 0 < σ) (hx : 0 ≤ x)
    (hξ : -1 ≤ ξ) (hf : 0 < 1 + ξ*x/σ) :
    density x σ ξ = Real.exp (-((1+ξ)*UnivariateML.GPD.logRatio (x/σ) ξ)) / σ := by
  rw [density, ite_eq_left ⟨hs,hx,hξ⟩]
  by_cases hz : ξ = 0
  · simp [hz, UnivariateML.GPD.logRatio, neg_div]
  · rw [ite_eq_right hz, ite_eq_left hf, Real.rpow_def_of_pos hf]
    congr 2
    unfold UnivariateML.GPD.logRatio
    rw [ite_eq_right hz]
    rw [mul_div_assoc]
    field_simp [hz]
    ring

theorem density_nonneg (x σ ξ : ℝ) : 0 ≤ density x σ ξ := by
  unfold density
  split_ifs with h <;> try positivity
  all_goals have := h.1; positivity

theorem density_le_inv_scale {x σ ξ : ℝ} (hs : 0 < σ) :
    density x σ ξ ≤ σ⁻¹ := by
  by_cases h : 0 ≤ x ∧ -1 ≤ ξ
  · by_cases hf : 0 < 1+ξ*x/σ
    · rw [density_interior hs h.1 h.2 hf]
      have hh : 0 ≤ (1+ξ)*UnivariateML.GPD.logRatio (x/σ) ξ :=
        UnivariateML.Base7bGPD.loss_nonneg (div_nonneg h.1 hs.le)
          (by simpa [mul_div_assoc] using hf) h.2
      rw [← one_div σ]
      apply (div_le_div_iff_of_pos_right hs).mpr
      exact Real.exp_le_one_iff.mpr (neg_nonpos.mpr hh)
    · have hz : ξ ≠ 0 := by intro hz; simp [hz] at hf
      rw [density, ite_eq_left ⟨hs,h.1,h.2⟩, ite_eq_right hz, ite_eq_right hf]
      split_ifs <;> simp [one_div, inv_nonneg.mpr hs.le]
  · rw [density, ite_eq_right (fun h' ↦ h h'.2)]
    positivity

/-- Uniform envelope on positive excesses, valid even at uniform contact. -/
theorem density_le_inv_excess {x σ ξ : ℝ} (hx : 0 < x) (hs : 0 < σ) :
    density x σ ξ ≤ x⁻¹ := by
  by_cases hxs : x ≤ σ
  · exact (density_le_inv_scale hs).trans ((inv_le_inv₀ hs hx).2 hxs)
  have hxs' : σ < x := lt_of_not_ge hxs
  by_cases hξ : -1 ≤ ξ
  · by_cases hf : 0 < 1+ξ*x/σ
    · have hξ' : -1 < ξ := by
        rcases hξ.eq_or_lt with he | he
        · rw [← he] at hf
          have := (lt_div_iff₀ hs).mpr (show (1:ℝ)*σ < x by linarith)
          rw [neg_one_mul, neg_div] at hf
          linarith
        · exact he
      rw [density_interior hs hx.le hξ hf]
      have hz : 1 ≤ x/σ := (le_div_iff₀ hs).mpr (by linarith)
      have hh := UnivariateML.Base7bGPD.log_le_loss hz
        (by simpa [mul_div_assoc] using hf) hξ'
      have hE := Real.exp_le_exp.mpr (neg_le_neg hh)
      rw [Real.exp_neg (Real.log (x/σ)), Real.exp_log (div_pos hx hs)] at hE
      calc
        _ ≤ (x/σ)⁻¹/σ := (div_le_div_iff_of_pos_right hs).2 hE
        _ = x⁻¹ := by field_simp
    · have hz : ξ ≠ 0 := by intro hz; simp [hz] at hf
      rw [density, ite_eq_left ⟨hs,hx.le,hξ⟩, ite_eq_right hz, ite_eq_right hf,
        ite_eq_right (fun h ↦ (ne_of_lt hxs') h.2.symm)]
      positivity
  · rw [density, ite_eq_right (fun h ↦ hξ h.2.2)]
    positivity

/-- The large-shape bound needs no lower bound on scale. -/
theorem density_le_large_shape {x σ ξ : ℝ} (hx : 0 < x) (hs : 0 < σ) (hξ : 0 < ξ) :
    density x σ ξ ≤ (ξ*x)⁻¹ := by
  have hbase : 1 ≤ 1+ξ*x/σ := by linarith [div_pos (mul_pos hξ hx) hs]
  have hf : 0 < 1+ξ*x/σ := zero_lt_one.trans_le hbase
  rw [density, ite_eq_left ⟨hs,hx.le,by linarith⟩, ite_eq_right hξ.ne', ite_eq_left hf]
  have hpow : (1+ξ*x/σ)^(-1-1/ξ) ≤ (1+ξ*x/σ)⁻¹ := by
    rw [← Real.rpow_neg_one]
    exact Real.rpow_le_rpow_of_exponent_le hbase (by linarith [one_div_pos.mpr hξ])
  calc
    _ ≤ (1+ξ*x/σ)⁻¹/σ := (div_le_div_iff_of_pos_right hs).2 hpow
    _ ≤ (ξ*x/σ)⁻¹/σ := by
      apply (div_le_div_iff_of_pos_right hs).mpr
      exact (inv_le_inv₀ hf (div_pos (mul_pos hξ hx) hs)).2 (by linarith)
    _ = _ := by field_simp

/-- Monotonicity in the shape of the log-survival loss, across the
exponential seam. This uses the integral representation of logRatio. -/
theorem logRatio_antitone_shape {z ξ K : ℝ} (hz : 0 ≤ z) (hξK : ξ ≤ K)
    (hf : 0 < 1+ξ*z) :
    UnivariateML.GPD.logRatio z K ≤ UnivariateML.GPD.logRatio z ξ := by
  have hK : 0 < 1+K*z := hf.trans_le (by linarith [mul_le_mul_of_nonneg_right hξK hz])
  rw [UnivariateML.Base7bGPD.logRatio_eq_integral hz hK,
    UnivariateML.Base7bGPD.logRatio_eq_integral hz hf]
  have hc (a : ℝ) (ha : 0 < 1+a*z) :
      ContinuousOn (fun t : ℝ ↦ (1+a*t)⁻¹) (Icc 0 z) :=
    (continuousOn_const.add (continuousOn_const.mul continuousOn_id)).inv₀
      (fun t ht ↦ (UnivariateML.Base7bGPD.support_between ht ha).ne')
  apply intervalIntegral.integral_mono_on hz
    (by apply ContinuousOn.intervalIntegrable; rw [uIcc_of_le hz]; exact hc K hK)
    (by apply ContinuousOn.intervalIntegrable; rw [uIcc_of_le hz]; exact hc ξ hf)
  intro t ht
  exact (inv_le_inv₀ (UnivariateML.Base7bGPD.support_between ht hK)
    (UnivariateML.Base7bGPD.support_between ht hf)).2
      (by linarith [mul_le_mul_of_nonneg_right hξK ht.1])

/-- Positive-base survival, including shape zero. -/
@[expose] noncomputable def smoothSurvival (x σ ξ : ℝ) :=
  Real.exp (-UnivariateML.GPD.logRatio (x/σ) ξ)

theorem survival_le_bounded_shape {x σ ξ K : ℝ} (hx : 0 ≤ x)
    (hs : 0 < σ) (hK : 0 < K) (hξK : ξ ≤ K) (hf : 0 < 1+ξ*x/σ) :
    smoothSurvival x σ ξ ≤ (1+K*x/σ)^(-1/K) := by
  have hbase : 0 < 1+K*x/σ := by positivity
  unfold smoothSurvival
  rw [Real.rpow_def_of_pos hbase]
  apply Real.exp_le_exp.mpr
  have hh := logRatio_antitone_shape (div_nonneg hx hs.le) hξK
    (by simpa [mul_div_assoc] using hf)
  have he : UnivariateML.GPD.logRatio (x/σ) K =
      Real.log (1+K*x/σ)/K := by
    simp [UnivariateML.GPD.logRatio, hK.ne', mul_div_assoc]
  rw [he] at hh
  have he' : Real.log (1+K*x/σ)*(-1/K) = -(Real.log (1+K*x/σ)/K) := by ring
  rw [he']
  exact neg_le_neg hh


/-- Interior density is survival times the reciprocal residual scale. -/
theorem density_survival {x σ ξ : ℝ} (hs : 0 < σ) (hx : 0 ≤ x)
    (hξ : -1 ≤ ξ) (hf : 0 < 1+ξ*x/σ) :
    density x σ ξ = smoothSurvival x σ ξ / (σ+ξ*x) := by
  rw [density_interior hs hx hξ hf, smoothSurvival]
  have he : Real.exp (- (ξ*UnivariateML.GPD.logRatio (x/σ) ξ)) =
      (1+ξ*x/σ)⁻¹ := by
    by_cases hz : ξ=0
    · simp [hz]
    · unfold UnivariateML.GPD.logRatio
      rw [ite_eq_right hz, ← mul_div_assoc, mul_div_cancel_left₀ _ hz, ← mul_div_assoc,
        Real.exp_neg, Real.exp_log hf]
  have hexp : -((1+ξ)*UnivariateML.GPD.logRatio (x/σ) ξ) =
      -UnivariateML.GPD.logRatio (x/σ) ξ - ξ*UnivariateML.GPD.logRatio (x/σ) ξ := by ring
  rw [hexp, sub_eq_add_neg, Real.exp_add, he]
  field_simp [hs.ne', hf.ne']

theorem smoothSurvival_deriv {x σ ξ : ℝ} (hs : 0 < σ) (hx : 0 ≤ x)
    (hξ : -1 ≤ ξ) (hf : 0 < 1+ξ*x/σ) :
    HasDerivAt (fun t ↦ smoothSurvival t σ ξ) (-density x σ ξ) x := by
  have hres : 0 < σ+ξ*x := by
    have hh := (lt_div_iff₀ hs).mp (show -1 < ξ*x/σ by linarith)
    linarith
  have hd : HasDerivAt (fun t ↦ UnivariateML.GPD.logRatio (t/σ) ξ) (σ+ξ*x)⁻¹ x := by
    by_cases he : ξ=0
    · simpa [he, UnivariateML.GPD.logRatio, one_div] using (hasDerivAt_id x).div_const σ
    · have h := ((((hasDerivAt_id x).const_mul ξ).div_const σ).const_add 1).log hf.ne'
      unfold UnivariateML.GPD.logRatio
      simp only [ite_eq_right he]
      convert h.div_const ξ using 1
      · funext t
        simp [mul_div_assoc]
      · simp only [id_eq]
        field_simp [hs.ne', he, hf.ne', hres.ne']
  rw [density_survival hs hx hξ hf]
  convert hd.neg.exp using 1
  · rfl
  · change -(smoothSurvival x σ ξ / (σ+ξ*x)) = smoothSurvival x σ ξ * -(σ+ξ*x)⁻¹
    rw [div_eq_mul_inv, mul_neg]

theorem density_antitone_interior {x y σ ξ : ℝ} (hs : 0 < σ) (hx : 0 ≤ x)
    (hxy : x ≤ y) (hξ : -1 ≤ ξ)
    (hfx : 0 < 1+ξ*x/σ) (hfy : 0 < 1+ξ*y/σ) :
    density y σ ξ ≤ density x σ ξ := by
  rw [density, ite_eq_left ⟨hs,hx.trans hxy,hξ⟩]
  conv_rhs => rw [density, ite_eq_left ⟨hs,hx,hξ⟩]
  by_cases he : ξ=0
  · rw [ite_eq_left he, ite_eq_left he]
    apply (div_le_div_iff_of_pos_right hs).mpr
    apply Real.exp_le_exp.mpr
    exact (div_le_div_iff_of_pos_right hs).mpr (neg_le_neg hxy)
  rw [ite_eq_right he, ite_eq_right he, ite_eq_left hfy, ite_eq_left hfx]
  apply (div_le_div_iff_of_pos_right hs).mpr
  rcases lt_or_gt_of_ne he with hneg | hpos
  · apply Real.rpow_le_rpow hfy.le
    · linarith [div_le_div_of_nonneg_right (mul_le_mul_of_nonpos_left hxy hneg.le) hs.le]
    · have hh : 1/ξ ≤ -1 := (div_le_iff_of_neg hneg).mpr (by linarith)
      linarith
  · apply Real.rpow_le_rpow_of_nonpos hfx
    · linarith [div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left hxy hpos.le) hs.le]
    · linarith [one_div_pos.mpr hpos]

/-- Integrating the decreasing density over the left half of the excess
bounds it by the bounded-shape survival. Uniform contact is exact. -/
theorem density_le_bounded_shape {x σ ξ K : ℝ} (hx : 0 < x)
    (hs : 0 < σ) (hK : 0 < K) (hξK : ξ ≤ K) :
    density x σ ξ ≤ (2/x)*(1+K*(x/2)/σ)^(-1/K) := by
  have hbase : 0 < 1+K*(x/2)/σ := by positivity
  have hnon : 0 ≤ (2/x)*(1+K*(x/2)/σ)^(-1/K) := by positivity
  by_cases hξ : -1 ≤ ξ
  · by_cases hf : 0 < 1+ξ*x/σ
    · have hsupport (t : ℝ) (ht : t ∈ Icc (x/2) x) : 0 < 1+ξ*t/σ := by
        rw [mul_div_assoc]
        exact UnivariateML.Base7bGPD.support_between (z:=x/σ) (a:=ξ) (t:=t/σ)
          ⟨div_nonneg (by linarith [ht.1]) hs.le, div_le_div_of_nonneg_right ht.2 hs.le⟩
          (by simpa [mul_div_assoc] using hf)
      have hhalf : x/2 ≤ x := by linarith
      have hd (t : ℝ) (ht : t ∈ Icc (x/2) x) :
          HasDerivAt (fun t ↦ smoothSurvival t σ ξ) (-density t σ ξ) t :=
        smoothSurvival_deriv hs (by linarith [ht.1]) hξ (hsupport t ht)
      have hc : ContinuousOn (fun t ↦ density t σ ξ) (Icc (x/2) x) := by
        have he : EqOn (fun t ↦ density t σ ξ) (fun t ↦ smoothSurvival t σ ξ/(σ+ξ*t))
            (Icc (x/2) x) :=
          fun t ht ↦ density_survival hs (by linarith [ht.1]) hξ (hsupport t ht)
        apply ContinuousOn.congr _ he
        have hsc : ContinuousOn (fun t ↦ smoothSurvival t σ ξ) (Icc (x/2) x) :=
          fun t ht ↦ (hd t ht).continuousAt.continuousWithinAt
        refine hsc.div (continuousOn_const.add (continuousOn_const.mul continuousOn_id)) ?_
        intro t ht
        have hh := (lt_div_iff₀ hs).mp (show -1 < ξ*t/σ by linarith [hsupport t ht])
        linarith
      have hi : IntervalIntegrable (fun t ↦ density t σ ξ) volume (x/2) x := by
        apply ContinuousOn.intervalIntegrable
        rw [uIcc_of_le hhalf]
        exact hc
      have he := intervalIntegral.integral_eq_sub_of_hasDerivAt
        (fun t ht ↦ hd t (by simpa [uIcc_of_le hhalf] using ht)) hi.neg
      rw [intervalIntegral.integral_neg] at he
      have hm := intervalIntegral.integral_mono_on hhalf
        (intervalIntegrable_const : IntervalIntegrable (fun _ : ℝ ↦ density x σ ξ) volume (x/2) x)
        hi (fun t ht ↦ density_antitone_interior hs (by linarith [ht.1]) ht.2 hξ
          (hsupport t ht) hf)
      rw [intervalIntegral.integral_const, smul_eq_mul] at hm
      have hle : (x/2)*density x σ ξ ≤ smoothSurvival (x/2) σ ξ := by
        have hpos : 0 < smoothSurvival x σ ξ := Real.exp_pos _
        linarith
      have hsurv := survival_le_bounded_shape (by positivity : 0 ≤ x/2) hs hK hξK
        (hsupport (x/2) ⟨le_rfl,hhalf⟩)
      have hh : density x σ ξ ≤ (1+K*(x/2)/σ)^(-1/K)/(x/2) :=
        (le_div_iff₀ (show 0 < x/2 by positivity)).mpr (by linarith)
      convert hh using 1
      field_simp
    · have hz : ξ ≠ 0 := by intro hz; simp [hz] at hf
      rw [density, ite_eq_left ⟨hs,hx.le,hξ⟩, ite_eq_right hz, ite_eq_right hf]
      split_ifs with hc
      · obtain ⟨rfl,hc⟩ := hc
        subst σ
        have hh := survival_le_bounded_shape (x:=x/2) (σ:=x) (ξ:=(-1:ℝ)) (K:=K)
          (by positivity) hx hK (by linarith) (by field_simp; linarith)
        have he : smoothSurvival (x/2) x (-1) = 1/2 := by
          unfold smoothSurvival UnivariateML.GPD.logRatio
          rw [ite_eq_right (by norm_num : (-1:ℝ) ≠ 0)]
          have h : x/2/x = 1/2 := by field_simp
          rw [h]
          norm_num
          rw [div_neg, div_one, neg_neg, Real.exp_log (by norm_num : 0 < (1:ℝ)/2)]
        rw [he] at hh
        have hmul := mul_le_mul_of_nonneg_left hh (show 0 ≤ 2/x by positivity)
        convert hmul using 1 <;> field_simp
      · exact hnon
  · rw [density, ite_eq_right (fun h ↦ hξ h.2.2)]
    exact hnon

/-- All escaping regions have arbitrarily small density relative to
the universal 1/x envelope on a fixed interior band. -/
theorem escape_envelope {ε : ℝ} (hε : 0 < ε) (L : ℝ) :
    ∃ lo hi K : ℝ, 0 < lo ∧ 0 < hi ∧ 0 < K ∧
      ∀ x σ ξ, ε ≤ x → x ≤ 1 → 0 < σ →
        (σ < lo ∨ hi < σ ∨ K < ξ) →
        density x σ ξ ≤ Real.exp (-L)/x := by
  let K := Real.exp L
  let B := (2*Real.exp L)^K
  let lo := K*ε/(2*B)
  have hK : 0 < K := Real.exp_pos _
  have hB : 0 < B := Real.rpow_pos_of_pos (by positivity) _
  have hlo : 0 < lo := by dsimp [lo]; positivity
  refine ⟨lo,K,K,hlo,hK,hK,?_⟩
  intro x σ ξ hx hx1 hs he
  have hx0 := hε.trans_le hx
  by_cases hk : K < ξ
  · have hh := density_le_large_shape hx0 hs (hK.trans hk)
    have hle : (ξ*x)⁻¹ ≤ (K*x)⁻¹ :=
      (inv_le_inv₀ (mul_pos (hK.trans hk) hx0) (mul_pos hK hx0)).2
        (mul_le_mul_of_nonneg_right hk.le hx0.le)
    calc
      _ ≤ (K*x)⁻¹ := hh.trans hle
      _ = _ := by simp [K, Real.exp_neg, mul_inv_rev, div_eq_mul_inv, mul_comm]
  by_cases hhi : K < σ
  · calc
      _ ≤ σ⁻¹ := density_le_inv_scale hs
      _ ≤ K⁻¹ := (inv_le_inv₀ hs hK).2 hhi.le
      _ ≤ Real.exp (-L)/x := by
        have he : K⁻¹ = Real.exp (-L) := by simp [K, Real.exp_neg]
        rw [he]
        apply (le_div_iff₀ hx0).mpr
        have hh := mul_le_mul_of_nonneg_left hx1 (Real.exp_pos (-L)).le
        simpa using hh
  have hsmall : σ < lo := by tauto
  have hbound := density_le_bounded_shape hx0 hs hK (le_of_not_gt hk)
  have hbase : B ≤ 1+K*(x/2)/σ := by
    have hh : B*σ ≤ K*ε/2 := by
      have h := (lt_div_iff₀ (show 0 < 2*B from by positivity)).mp hsmall
      nlinarith
    have hc : B ≤ K*(x/2)/σ := (le_div_iff₀ hs).mpr (by nlinarith [mul_le_mul_of_nonneg_left hx hK.le])
    linarith
  have hp := Real.rpow_le_rpow_of_nonpos hB hbase (show -1/K ≤ (0:ℝ) from div_nonpos_of_nonpos_of_nonneg (by norm_num) hK.le)
  have hpow : B^(-1/K) = Real.exp (-L)/2 := by
    dsimp [B]
    rw [← Real.rpow_mul (by positivity : 0 ≤ 2*Real.exp L)]
    have hh : K*(-1/K) = -1 := by field_simp
    rw [hh, Real.rpow_neg_one, Real.exp_neg]
    field_simp
  rw [hpow] at hp
  calc
    _ ≤ (2/x)*(Real.exp (-L)/2) := hbound.trans
      (mul_le_mul_of_nonneg_left hp (by positivity))
    _ = _ := by ring

/-- On nonnegative excess, the uniform face has its closed-support density. -/
theorem density_uniform {x σ : ℝ} (hs : 0 < σ) (hx : 0 ≤ x) :
    density x σ (-1) = if x ≤ σ then 1/σ else 0 := by
  rw [density, ite_eq_left ⟨hs,hx,le_rfl⟩, ite_eq_right (by norm_num : (-1:ℝ) ≠ 0)]
  by_cases h : x < σ
  · have hbase : 0 < 1+(-1:ℝ)*x/σ := by
      have hh := (div_lt_iff₀ hs).mpr (show x < 1*σ by simpa using h)
      rw [neg_one_mul,neg_div]
      linarith
    rw [ite_eq_left hbase,ite_eq_left h.le]
    norm_num
  · have hbase : ¬ 0 < 1+(-1:ℝ)*x/σ := by
      have hh := (le_div_iff₀ hs).mpr (show 1*σ ≤ x by simpa using le_of_not_gt h)
      rw [neg_one_mul,neg_div]
      linarith
    rw [ite_eq_right hbase]
    by_cases he : x=σ
    · simp [he]
    · have hh : σ < x := lt_of_le_of_ne (le_of_not_gt h) (Ne.symm he)
      simp [he,not_le.mpr hh]

/-- Monotonicity for the entire fitted domain on the nonnegative half-line. -/
theorem density_antitone_nonneg {x y σ ξ : ℝ} (hs : 0 < σ) (hξ : -1 ≤ ξ)
    (hx : 0 ≤ x) (hxy : x ≤ y) : density y σ ξ ≤ density x σ ξ := by
  by_cases he : ξ=-1
  · subst ξ
    rw [density_uniform hs hx,density_uniform hs (hx.trans hxy)]
    by_cases hy : y ≤ σ
    · rw [ite_eq_left hy,ite_eq_left (hxy.trans hy)]
    · rw [ite_eq_right hy]
      split_ifs <;> positivity
  · by_cases hf : 0 < 1+ξ*y/σ
    · have hfx : 0 < 1+ξ*x/σ := by
        rw [mul_div_assoc]
        exact UnivariateML.Base7bGPD.support_between
          (z:=y/σ) (a:=ξ) ⟨div_nonneg hx hs.le,div_le_div_of_nonneg_right hxy hs.le⟩
          (by simpa [mul_div_assoc] using hf)
      exact density_antitone_interior hs hx hxy hξ hfx hf
    · have hz : ξ ≠ 0 := by intro h; simp [h] at hf
      rw [density,ite_eq_left ⟨hs,hx.trans hxy,hξ⟩,ite_eq_right hz,ite_eq_right hf,
        ite_eq_right (fun h ↦ he h.1)]
      exact density_nonneg _ _ _

theorem density_measurable {σ ξ : ℝ} (hs : 0 < σ) (hξ : -1 ≤ ξ) :
    Measurable (fun x ↦ density x σ ξ) := by
  let f : ℝ → ℝ := fun x ↦ density (max x 0) σ ξ
  have hanti : Antitone f := fun x y h ↦
    density_antitone_nonneg hs hξ (le_max_right _ _) (max_le_max_right 0 h)
  have he : (fun x ↦ density x σ ξ) = (Ici (0:ℝ)).indicator f := by
    funext x
    by_cases hx : 0 ≤ x
    · rw [indicator_of_mem hx]
      simp [f,max_eq_left hx]
    · rw [indicator_of_notMem hx, density,ite_eq_right (fun h ↦ hx h.2.1)]
  rw [he]
  exact hanti.measurable.indicator measurableSet_Ici

theorem density_integrable_unit {σ ξ : ℝ} (hs : 0 < σ) (hξ : -1 ≤ ξ) :
    IntegrableOn (fun x ↦ density x σ ξ) (Ioc (0:ℝ) 1) := by
  apply (integrable_const (σ⁻¹)).mono (density_measurable hs hξ).aestronglyMeasurable
  exact ae_of_all _ fun x ↦ by
    rw [Real.norm_of_nonneg (density_nonneg _ _ _),Real.norm_of_nonneg (inv_nonneg.mpr hs.le)]
    exact density_le_inv_scale hs

/-- Smooth survival is the usual power when the base is positive. -/
theorem smoothSurvival_eq_rpow {x σ ξ : ℝ} (hξ : ξ ≠ 0)
    (hf : 0 < 1+ξ*x/σ) :
    smoothSurvival x σ ξ = (1+ξ*x/σ)^(-1/ξ) := by
  unfold smoothSurvival UnivariateML.GPD.logRatio
  rw [ite_eq_right hξ,Real.rpow_def_of_pos hf,← mul_div_assoc]
  congr 1
  ring

/-- Fitted GPD mass on the unit truth support is at most one. This
handles also endpoints before 1 and the closed uniform face. -/
theorem density_mass_unit_le_one {σ ξ : ℝ} (hs : 0 < σ) (hξ : -1 ≤ ξ) :
    (∫ x in Ioc (0:ℝ) 1, density x σ ξ) ≤ 1 := by
  let b := if ξ < 0 then min 1 (-σ/ξ) else 1
  have hb : 0 < b := by
    dsimp [b]
    split_ifs with h
    · exact lt_min one_pos (div_pos_of_neg_of_neg (neg_neg_of_pos hs) h)
    · norm_num
  have hb1 : b ≤ 1 := by dsimp [b]; split_ifs <;> simp
  have hbase (t : ℝ) (ht : t ∈ Icc (0:ℝ) b) : 0 ≤ 1+ξ*t/σ := by
    by_cases h : ξ < 0
    · have htb : t ≤ -σ/ξ := ht.2.trans (by simp [b,h])
      have hh := mul_le_mul_of_nonpos_right htb h.le
      have he : (-σ/ξ)*ξ = -σ := by field_simp [show ξ ≠ 0 by linarith]
      rw [he] at hh
      have hq : -1 ≤ ξ*t/σ := (le_div_iff₀ hs).mpr (by linarith)
      linarith
    · have hh := mul_nonneg (le_of_not_gt h) ht.1
      linarith [div_nonneg hh hs.le]
  have hbase' (t : ℝ) (ht : t ∈ Ioo (0:ℝ) b) : 0 < 1+ξ*t/σ := by
    by_cases h : ξ < 0
    · have htb : t < -σ/ξ := ht.2.trans_le (by simp [b,h])
      have hh := mul_lt_mul_of_neg_right htb h
      have he : (-σ/ξ)*ξ = -σ := by field_simp [show ξ ≠ 0 by linarith]
      rw [he] at hh
      have hq : -1 < ξ*t/σ := (lt_div_iff₀ hs).mpr (by linarith)
      linarith
    · have hh := mul_nonneg (le_of_not_gt h) ht.1.le
      linarith [div_nonneg hh hs.le]
  let F (t : ℝ) := if ξ=0 then Real.exp (-t/σ) else (1+ξ*t/σ)^(-1/ξ)
  have hF : ContinuousOn F (Icc 0 b) := by
    by_cases h : ξ=0
    · simp only [F,ite_eq_left h]
      fun_prop
    · simp only [F,ite_eq_right h]
      apply ContinuousOn.rpow_const (by fun_prop)
      intro t ht
      by_cases hneg : ξ<0
      · right; exact (div_pos_of_neg_of_neg (by norm_num) hneg).le
      · left
        have hh := mul_nonneg (le_of_not_gt hneg) ht.1
        linarith [div_nonneg hh hs.le]
  have hFd (t : ℝ) (ht : t ∈ Ioo (0:ℝ) b) :
      HasDerivAt F (-density t σ ξ) t := by
    have hd := smoothSurvival_deriv hs ht.1.le hξ (hbase' t ht)
    apply hd.congr_of_eventuallyEq
    by_cases h : ξ=0
    · exact Eventually.of_forall fun z ↦ by simp [F,smoothSurvival,UnivariateML.GPD.logRatio,h,neg_div]
    · have hev : ∀ᶠ z : ℝ in 𝓝 t, 0 < 1+ξ*z/σ :=
        (show ContinuousAt (fun z : ℝ ↦ 1+ξ*z/σ) t by fun_prop).eventually
          (Ioi_mem_nhds (hbase' t ht))
      filter_upwards [hev] with z hz
      simp only [F,ite_eq_right h]
      exact (smoothSurvival_eq_rpow h hz).symm
  have hF0 : F 0 = 1 := by by_cases h : ξ=0 <;> simp [F,h]
  have hFb : 0 ≤ F b := by
    by_cases h : ξ=0
    · simp [F,h,Real.exp_nonneg]
    · simp only [F,ite_eq_right h]
      exact Real.rpow_nonneg (hbase b ⟨hb.le,le_rfl⟩) _
  have hi : IntervalIntegrable (fun t ↦ density t σ ξ) volume 0 b := by
    rw [intervalIntegrable_iff_integrableOn_Ioc_of_le hb.le]
    exact (density_integrable_unit hs hξ).mono_set (Ioc_subset_Ioc_right hb1)
  have hh := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_le hb.le hF hFd hi.neg
  rw [intervalIntegral.integral_neg,hF0] at hh
  have hl : (∫ x in (0:ℝ)..b, density x σ ξ) ≤ 1 := by linarith
  have hz : (∫ x in b..1, density x σ ξ) = 0 := by
    rw [intervalIntegral.integral_of_le hb1]
    apply integral_eq_zero_of_ae
    filter_upwards [ae_restrict_mem measurableSet_Ioc] with t ht
    have hneg : ξ < 0 := by
      by_contra! h
      have he : b = 1 := by simp [b,not_lt.mpr h]
      linarith [ht.1,ht.2]
    have htb : -σ/ξ < t := by
      have h : min 1 (-σ/ξ) < t := by simpa [b,hneg] using ht.1
      rcases min_lt_iff.mp h with h | h
      · linarith [ht.2]
      · exact h
    have hbase0 : ¬0 < 1+ξ*t/σ := by
      have hh := mul_lt_mul_of_neg_right htb hneg
      have he : (-σ/ξ)*ξ = -σ := by field_simp [show ξ ≠ 0 by linarith]
      rw [he] at hh
      have hq : ξ*t/σ < -1 := (div_lt_iff₀ hs).mpr (by linarith)
      linarith
    have hcontact : ¬ (ξ = -1 ∧ t = σ) := by
      intro h
      rw [h.1,h.2] at htb
      norm_num at htb
    rw [density,ite_eq_left ⟨hs,(hb.trans ht.1).le,hξ⟩,ite_eq_right hneg.ne,ite_eq_right hbase0,
      ite_eq_right hcontact]
    rfl
  have hi' : IntervalIntegrable (fun t ↦ density t σ ξ) volume b 1 := by
    rw [intervalIntegrable_iff_integrableOn_Ioc_of_le hb1]
    exact (density_integrable_unit hs hξ).mono_set (Ioc_subset_Ioc_left hb.le)
  rw [← intervalIntegral.integral_of_le (by norm_num : (0:ℝ) ≤ 1),
    ← intervalIntegral.integral_add_adjacent_intervals hi hi', hz,add_zero]
  exact hl

@[expose] noncomputable def fitLikelihood {n : ℕ} (x : Fin n → ℝ) (p : ℝ × ℝ) :=
  ∏ i, density (x i) p.1 p.2

@[expose] def fitDomain : Set (ℝ × ℝ) := {p | 0 < p.1 ∧ -1 ≤ p.2}

/-- Parameter upper semicontinuity at the fitted boundary, including
the closed uniform contact and the zero-shape seam. -/
theorem density_eventually_upper {x σ ξ ε : ℝ} (hx : 0 < x) (hs : 0 < σ)
    (hξ : -1 ≤ ξ) (hε : 0 < ε) :
    ∀ᶠ p : ℝ × ℝ in 𝓝 (σ,ξ), p ∈ fitDomain →
      density x p.1 p.2 ≤ density x σ ξ + ε := by
  let t : ℝ × ℝ := (σ,ξ)
  let base (p : ℝ × ℝ) := 1+p.2*x/p.1
  have hcσ : ContinuousAt Prod.fst t := continuous_fst.continuousAt
  have hcξ : ContinuousAt Prod.snd t := continuous_snd.continuousAt
  have hbase : ContinuousAt base t :=
    continuousAt_const.add ((hcξ.mul_const x).div hcσ hs.ne')
  have hσ : ∀ᶠ p : ℝ × ℝ in 𝓝 t, 0 < p.1 := hcσ.eventually (Ioi_mem_nhds hs)
  by_cases hf : 0 < base t
  · have hbasepos : ∀ᶠ p : ℝ × ℝ in 𝓝 t, 0 < base p :=
      hbase.eventually (Ioi_mem_nhds hf)
    let f (p : ℝ × ℝ) :=
      Real.exp (-((1+p.2)*(x/p.1*UnivariateML.GPD.logRatio 1 (p.2*(x/p.1)))))/p.1
    have hr (z a : ℝ) (hz : 0 < z) :
        UnivariateML.GPD.logRatio z a = z*UnivariateML.GPD.logRatio 1 (a*z) := by
      by_cases he : a=0
      · simp [he,UnivariateML.GPD.logRatio]
      · simp only [UnivariateML.GPD.logRatio,he,ite_false,mul_one,mul_ne_zero he hz.ne']
        field_simp
    have hfcont : ContinuousAt f t := by
      have h1 : ContinuousAt (fun p : ℝ × ℝ ↦ x/p.1) t := continuousAt_const.div hcσ hs.ne'
      have h2 : ContinuousAt (fun p : ℝ × ℝ ↦ UnivariateML.GPD.logRatio 1 (p.2*(x/p.1))) t :=
        (UnivariateML.J3GPD.ratio_one_continuous (by
          simpa [base,t,mul_div_assoc] using hf)).comp (hcξ.mul h1)
      have hh : ContinuousAt (fun p : ℝ × ℝ ↦ -((1+p.2)*(x/p.1*UnivariateML.GPD.logRatio 1 (p.2*(x/p.1))))) t :=
        ((continuousAt_const.add hcξ).mul (h1.mul h2)).neg
      exact (Real.continuous_exp.continuousAt.comp hh).div hcσ hs.ne'
    have he (p : ℝ × ℝ) (hp : p ∈ fitDomain) (hfp : 0 < base p) :
        density x p.1 p.2 = f p := by
      rw [density_interior hp.1 hx.le hp.2 hfp,hr _ _ (div_pos hx hp.1)]
    have ht : t ∈ fitDomain := ⟨hs,hξ⟩
    have hfnear : ∀ᶠ p : ℝ × ℝ in 𝓝 t, f p < density x σ ξ+ε :=
      hfcont.eventually (Iio_mem_nhds (by rw [← he t ht hf]; linarith))
    filter_upwards [hbasepos,hfnear] with p hp hnear
    intro hdom
    rw [he p hdom hp]
    exact hnear.le
  by_cases hlt : base t < 0
  · have hneg : ∀ᶠ p : ℝ × ℝ in 𝓝 t, base p < 0 := hbase.eventually (Iio_mem_nhds hlt)
    filter_upwards [hneg] with p hp
    intro hdom
    have hz : p.2 ≠ 0 := by intro h; simp [base,h] at hp; norm_num at hp
    have hcontact : ¬ (p.2 = -1 ∧ x = p.1) := by
      intro h
      have hs' : 0 < p.1 := hdom.1
      simp [base,h.1,h.2,hs'.ne'] at hp
    rw [density,ite_eq_left ⟨hdom.1,hx.le,hdom.2⟩,ite_eq_right hz,
      ite_eq_right (not_lt_of_ge hp.le),ite_eq_right hcontact]
    linarith [density_nonneg x σ ξ]
  have hb0 : base t = 0 := le_antisymm (le_of_not_gt hf) (le_of_not_gt hlt)
  by_cases huni : ξ=-1
  · have hxs : x=σ := by
      have hh : 1+(-1:ℝ)*x/σ=0 := by simpa [base,t,huni] using hb0
      field_simp [hs.ne'] at hh
      linarith
    have he : density x σ ξ = σ⁻¹ := by rw [huni,density_uniform hs hx.le,hxs]; simp [one_div]
    have hc := hcσ.inv₀ hs.ne'
    filter_upwards [hc.eventually (Iio_mem_nhds (show σ⁻¹ < σ⁻¹+ε by linarith))] with p hp
    intro hdom
    rw [he]
    exact (density_le_inv_scale hdom.1).trans hp.le
  have hξ' : -1 < ξ := lt_of_le_of_ne hξ (Ne.symm huni)
  have hξneg : ξ < 0 := by
    by_contra! h
    have hh : 0 ≤ ξ*x/σ := div_nonneg (mul_nonneg h hx.le) hs.le
    change 1+ξ*x/σ = 0 at hb0
    linarith
  let c := (-1-1/ξ)/2
  have hc : 0 < c := by
    have hh : 1/ξ < -1 := (div_lt_iff_of_neg hξneg).mpr (by linarith)
    dsimp [c]; linarith
  let F (p : ℝ × ℝ) := (max (base p) 0)^c/p.1
  have hF : ContinuousAt F t :=
    ((hbase.max continuousAt_const).rpow_const (Or.inr hc.le)).div hcσ hs.ne'
  have hF0 : F t = 0 := by simp [F,hb0,Real.zero_rpow hc.ne']
  have hcnear : ∀ᶠ p : ℝ × ℝ in 𝓝 t, c < -1-1/p.2 := by
    have hh : ContinuousAt (fun p : ℝ × ℝ ↦ -1-1/p.2) t :=
      continuousAt_const.sub (continuousAt_const.div hcξ hξneg.ne)
    exact hh.eventually (Ioi_mem_nhds (by dsimp [c] at *; linarith))
  have hξnear : ∀ᶠ p : ℝ × ℝ in 𝓝 t, -1 < p.2 := hcξ.eventually (Ioi_mem_nhds hξ')
  have hξnegnear : ∀ᶠ p : ℝ × ℝ in 𝓝 t, p.2 < 0 := hcξ.eventually (Iio_mem_nhds hξneg)
  have hbasenear : ∀ᶠ p : ℝ × ℝ in 𝓝 t, base p < 1 :=
    hbase.eventually (Iio_mem_nhds (by rw [hb0]; norm_num))
  have hFnear : ∀ᶠ p : ℝ × ℝ in 𝓝 t, F p < ε :=
    hF.eventually (Iio_mem_nhds (by rw [hF0]; exact hε))
  filter_upwards [hcnear,hξnear,hξnegnear,hbasenear,hFnear] with p hp hξp hξn hbp hFp
  intro hdom
  have hbnd : density x p.1 p.2 ≤ F p := by
    by_cases h : 0 < base p
    · rw [density,ite_eq_left ⟨hdom.1,hx.le,hdom.2⟩,ite_eq_right hξn.ne,
        ite_eq_left h]
      dsimp [F,base]
      rw [max_eq_left h.le]
      exact (div_le_div_iff_of_pos_right hdom.1).mpr
        (Real.rpow_le_rpow_of_exponent_ge h hbp.le hp.le)
    · rw [density,ite_eq_left ⟨hdom.1,hx.le,hdom.2⟩,ite_eq_right hξn.ne,
        ite_eq_right h,ite_eq_right (fun h' ↦ (ne_of_gt hξp) h'.1)]
      exact div_nonneg (Real.rpow_nonneg (le_max_right _ _) _) hdom.1.le
  linarith [density_nonneg x σ ξ,hbnd.trans_lt hFp]

@[expose] noncomputable def chart (p : ℝ × ℝ) : ℝ × ℝ :=
  (-p.1/p.2, -1/p.2)

@[expose] noncomputable def unchart (a α : ℝ) : ℝ × ℝ :=
  (a/α, -1/α)

theorem chart_inverse {a α : ℝ} (hα : 0 < α) :
    chart (unchart a α) = (a, α) := by
  unfold chart unchart
  congr 1 <;> field_simp [hα.ne']

/-- Exact interior negative-shape chart. -/
theorem density_chart_one_le {x a α : ℝ} (ha : 0 < a) (hα : 1 ≤ α)
    (hx : 0 ≤ x) (hf : x < a) :
    density x (a/α) (-1/α) = α/a * ((a-x)/a)^(α-1) := by
  have hp : 0 < α := by linarith
  have hs : 0 < a/α := div_pos ha hp
  have hd : -1 ≤ -1/α := by
    apply (le_div_iff₀ hp).mpr
    linarith
  have he : 1 + (-1/α)*x/(a/α) = (a-x)/a := by
    field_simp [ha.ne', hp.ne']
    ring
  have hpow : -1 - 1/(-1/α) = α-1 := by
    field_simp [hp.ne']
    ring
  rw [density, ite_eq_left ⟨hs,hx,hd⟩, ite_eq_right (by positivity : -1/α ≠ 0),
    ite_eq_left (he ▸ div_pos (sub_pos.mpr hf) ha), he, hpow]
  field_simp [ha.ne',hp.ne']

theorem density_chart {x a α : ℝ} (ha : 0 < a) (hα : 1 < α)
    (hx : 0 ≤ x) (hf : x < a) :
    density x (a/α) (-1/α) = α/a * ((a-x)/a)^(α-1) :=
  density_chart_one_le ha hα.le hx hf

/-- Full log likelihood in the smooth feasible chart (including n log α). -/
@[expose] noncomputable def jointLog {n : ℕ} (x : Fin n → ℝ) (a α : ℝ) :=
  (n:ℝ)*Real.log α + logLik α x a

theorem shape_deriv {n : ℕ} (x : Fin n → ℝ) (a : ℝ) {α : ℝ} (hα : 0 < α) :
    HasDerivAt (jointLog x a)
      ((n:ℝ)/α + ∑ i, Real.log (a-x i) - n*Real.log a) α := by
  unfold jointLog logLik
  convert ((Real.hasDerivAt_log hα.ne').const_mul (n:ℝ)).add
    ((((hasDerivAt_id α).sub_const 1).mul_const (∑ i, Real.log (a-x i))).sub
      (((hasDerivAt_id α).mul_const (n:ℝ)).mul_const (Real.log a))) using 1
  · funext t
    simp only [Pi.add_apply, Pi.sub_apply, id_eq]
  · rw [div_eq_mul_inv]
    ring

theorem endpoint_deriv {n : ℕ} (x : Fin n → ℝ) {a α : ℝ}
    (ha : 0 < a) (hf : ∀ i, x i < a) :
    HasDerivAt (fun b ↦ jointLog x b α) (endpointScore α x a / a) a :=
  (logLik_deriv α x ha hf).const_add _

theorem fitLikelihood_chart_one_le {n : ℕ} (x : Fin n → ℝ)
    {a α : ℝ} (ha : 0 < a) (hα : 1 ≤ α) (hx : ∀ i, 0 ≤ x i)
    (hf : ∀ i, x i < a) :
    fitLikelihood x (unchart a α) = Real.exp (jointLog x a α) := by
  unfold fitLikelihood unchart jointLog logLik
  have hp : 0 < α := by linarith
  have he (i : Fin n) : density (x i) (a/α) (-1/α) =
      Real.exp (Real.log α - α*Real.log a + (α-1)*Real.log (a-x i)) := by
    rw [density_chart_one_le ha hα (hx i) (hf i)]
    have hpos : 0 < α/a * ((a-x i)/a)^(α-1) :=
      mul_pos (div_pos hp ha) (Real.rpow_pos_of_pos (div_pos (sub_pos.mpr (hf i)) ha) _)
    rw [← Real.exp_log hpos, Real.log_mul (div_pos hp ha).ne'
      (Real.rpow_pos_of_pos (div_pos (sub_pos.mpr (hf i)) ha) _).ne',
      Real.log_rpow (div_pos (sub_pos.mpr (hf i)) ha), Real.log_div hp.ne' ha.ne',
      Real.log_div (sub_pos.mpr (hf i)).ne' ha.ne']
    congr 1
    ring
  simp only [he, ← Real.exp_sum]
  congr 1
  simp [Finset.sum_add_distrib, Finset.sum_sub_distrib, ← Finset.mul_sum]
  ring

theorem fitLikelihood_chart {n : ℕ} (x : Fin n → ℝ)
    {a α : ℝ} (ha : 0 < a) (hα : 1 < α) (hx : ∀ i, 0 ≤ x i)
    (hf : ∀ i, x i < a) :
    fitLikelihood x (unchart a α) = Real.exp (jointLog x a α) :=
  fitLikelihood_chart_one_le x ha hα.le hx hf

theorem unchart_mem_one_le {a α : ℝ} (ha : 0 < a) (hα : 1 ≤ α) :
    unchart a α ∈ fitDomain := by
  have hp : 0 < α := by linarith
  refine ⟨div_pos ha hp, ?_⟩
  change -1 ≤ -1/α
  exact (le_div_iff₀ hp).mpr (by linarith)

theorem unchart_mem {a α : ℝ} (ha : 0 < a) (hα : 1 < α) :
    unchart a α ∈ fitDomain :=
  unchart_mem_one_le ha hα.le

theorem density_zero_of_contact {x a α : ℝ} (ha : 0 < a) (hα : 1 < α)
    (hx : 0 ≤ x) (hbad : a ≤ x) :
    density x (a/α) (-1/α) = 0 := by
  have hp : 0 < α := by linarith
  have hne : -1/α ≠ -1 := by
    intro h
    have hh := (div_eq_iff hp.ne').mp h
    linarith
  have he : 1 + (-1/α)*x/(a/α) = (a-x)/a := by
    field_simp [ha.ne', hp.ne']
    ring
  unfold density
  rw [ite_eq_left ⟨div_pos ha hp,hx,(unchart_mem ha hα).2⟩,
    ite_eq_right (by positivity : -1/α ≠ 0), he,
    ite_eq_right (not_lt_of_ge (div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr hbad) ha.le))]
  simp [hne]

/-- A full-domain global maximum in the negative interior chart is
feasible and satisfies both smooth coordinate score equations. -/
theorem global_max_scores {n : ℕ} (x : Fin n → ℝ) {a α α₀ : ℝ}
    (ha : 0 < a) (hα : 1 < α) (hα₀ : 1 < α₀)
    (hx : ∀ i, 0 < x i ∧ x i < 1)
    (hm : IsMaxOn (fitLikelihood x) fitDomain (unchart a α)) :
    (∀ i, x i < a) ∧ endpointScore α x a = 0 ∧
      (n:ℝ)/α + ∑ i, Real.log (a-x i) - n*Real.log a = 0 := by
  have hpositive : 0 < fitLikelihood x (unchart a α) := by
    apply lt_of_lt_of_le _ (hm (unchart_mem (by norm_num : 0 < (1:ℝ)) hα₀))
    rw [fitLikelihood_chart x (by norm_num : 0 < (1:ℝ)) hα₀
      (fun i ↦ (hx i).1.le) (fun i ↦ (hx i).2)]
    exact Real.exp_pos _
  have hf : ∀ i, x i < a := by
    intro i
    by_contra! hi
    have hz := density_zero_of_contact ha hα (hx i).1.le hi
    have hh : fitLikelihood x (unchart a α) = 0 := by
      unfold fitLikelihood unchart
      exact Finset.prod_eq_zero (Finset.mem_univ i) hz
    linarith
  have hbase := fitLikelihood_chart x ha hα (fun i ↦ (hx i).1.le) hf
  have hlocA : IsLocalMax (fun b ↦ jointLog x b α) a := by
    have hfeas : ∀ᶠ b : ℝ in 𝓝 a, ∀ i : Fin n, x i < b := by
      rw [Filter.eventually_all]
      intro i
      exact Ioi_mem_nhds (hf i)
    filter_upwards [Ioi_mem_nhds ha,hfeas] with b hb hf'
    have hh := hm (unchart_mem hb hα)
    change fitLikelihood x (unchart b α) ≤ fitLikelihood x (unchart a α) at hh
    rw [fitLikelihood_chart x hb hα (fun i ↦ (hx i).1.le) hf',hbase] at hh
    exact Real.exp_le_exp.mp hh
  have hlocS : IsLocalMax (jointLog x a) α := by
    filter_upwards [Ioi_mem_nhds hα] with β hβ
    have hh := hm (unchart_mem ha hβ)
    change fitLikelihood x (unchart a β) ≤ fitLikelihood x (unchart a α) at hh
    rw [fitLikelihood_chart x ha hβ (fun i ↦ (hx i).1.le) hf,hbase] at hh
    exact Real.exp_le_exp.mp hh
  exact ⟨hf, (div_eq_zero_iff.mp (hlocA.hasDerivAt_eq_zero (endpoint_deriv x ha hf))).resolve_right ha.ne',
    hlocS.hasDerivAt_eq_zero (shape_deriv x a (by linarith))⟩

/-- At any feasible stationary point the two score equations give an exact
reciprocal-distance bound and an exact shape profile identity. -/
theorem stationary_identities {n : ℕ} (x : Fin n → ℝ) {a α : ℝ}
    (ha : 0 < a) (hα : 1 < α) (hf : ∀ i, x i < a)
    (he : endpointScore α x a = 0)
    (hs : (n:ℝ)/α + ∑ i, Real.log (a-x i) - n*Real.log a = 0) :
    (∑ i, (a-x i)⁻¹) = α*n/((α-1)*a) ∧
      (∑ i, Real.log ((a-x i)/a)) = -(n:ℝ)/α := by
  have hh : ∑ i, x i / (a-x i) = a * (∑ i, (a-x i)⁻¹) - n := by
    have hi (i : Fin n) : x i/(a-x i) = a*(a-x i)⁻¹-1 := by
      field_simp [(sub_pos.mpr (hf i)).ne']
      ring
    simp_rw [hi, Finset.sum_sub_distrib, ← Finset.mul_sum, Finset.sum_const,
      Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, mul_one]
  unfold endpointScore at he
  rw [hh] at he
  constructor
  · apply (eq_div_iff (mul_ne_zero (sub_pos.mpr hα).ne' ha.ne')).mpr
    nlinarith
  · simp_rw [Real.log_div (sub_pos.mpr (hf _)).ne' ha.ne', Finset.sum_sub_distrib,
      Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
    simpa only [neg_div] using (show (∑ i, Real.log (a-x i)) - n*Real.log a = -((n:ℝ)/α) by linarith)

/-- A deterministic log-distance increment bound; both endpoint gaps are
positive, and no inverse-square moment is required. -/
theorem log_gap_bound {a b x : ℝ} (ha : x < a) (hb : x < b) :
    |Real.log (a-x) - Real.log (b-x)| ≤
      |a-b| * ((a-x)⁻¹ + (b-x)⁻¹) := by
  have hp := sub_pos.mpr ha
  have hq := sub_pos.mpr hb
  have h₁ := Real.log_le_sub_one_of_pos (div_pos hp hq)
  have h₂ := Real.log_le_sub_one_of_pos (div_pos hq hp)
  rw [Real.log_div hp.ne' hq.ne'] at h₁
  rw [Real.log_div hq.ne' hp.ne'] at h₂
  have he₁ : (a-x)/(b-x)-1 = (a-b)*(b-x)⁻¹ := by
    field_simp [hq.ne']
    ring
  have he₂ : (b-x)/(a-x)-1 = (b-a)*(a-x)⁻¹ := by
    field_simp [hp.ne']
    ring
  rw [he₁] at h₁
  rw [he₂] at h₂
  have hpos : 0 ≤ (a-x)⁻¹ := inv_nonneg.mpr hp.le
  have hpos' : 0 ≤ (b-x)⁻¹ := inv_nonneg.mpr hq.le
  apply abs_le.mpr
  constructor
  · have h := mul_le_mul_of_nonneg_right (neg_abs_le (a-b)) hpos
    nlinarith [mul_nonneg (abs_nonneg (a-b)) hpos']
  · have h := mul_le_mul_of_nonneg_right (le_abs_self (a-b)) hpos'
    nlinarith [mul_nonneg (abs_nonneg (a-b)) hpos]

/-- Exact difference of the endpoint equations at two arbitrary feasible
roots. The sum on the left grows faster than n on shrinking boxes at
fractional-edge truth. This identity avoids differentiating through contact. -/
theorem root_difference {n : ℕ} (x : Fin n → ℝ) {a b α β : ℝ}
    (hα : 1 < α) (hβ : 1 < β)
    (ha : ∀ i, x i < a) (hb : ∀ i, x i < b)
    (hA : endpointScore α x a = 0) (hB : endpointScore β x b = 0) :
    (a-b) * (∑ i, x i / ((a-x i)*(b-x i))) =
      (n:ℝ)*(α-β)/((α-1)*(β-1)) := by
  have he (i : Fin n) :
      x i / (b-x i) - x i / (a-x i) =
        (a-b)*(x i/((a-x i)*(b-x i))) := by
    field_simp [(sub_pos.mpr (ha i)).ne', (sub_pos.mpr (hb i)).ne']
    ring
  have hsum := Finset.sum_congr (s₁ := (Finset.univ : Finset (Fin n)))
    rfl (fun i _ ↦ he i)
  rw [Finset.sum_sub_distrib, ← Finset.mul_sum] at hsum
  rw [← hsum]
  unfold endpointScore at hA hB
  have h₁ : ∑ i, x i / (a-x i) = (n:ℝ)/(α-1) := by
    apply (eq_div_iff (sub_pos.mpr hα).ne').mpr
    linarith [hA]
  have h₂ : ∑ i, x i / (b-x i) = (n:ℝ)/(β-1) := by
    apply (eq_div_iff (sub_pos.mpr hβ).ne').mpr
    linarith [hB]
  rw [h₁,h₂]
  field_simp [(sub_pos.mpr hα).ne', (sub_pos.mpr hβ).ne']
  ring

/-- The extreme observation upgrades the root comparison from the
ordinary rate to the fractional rate. No curvature through support
contact is required. -/
theorem extreme_root_bound {n : ℕ} (x : Fin n → ℝ) {a b α β : ℝ}
    (hα : 1 < α) (hβ : 1 < β) (hx : ∀ i, 0 < x i)
    (ha : ∀ i, x i < a) (hb : ∀ i, x i < b)
    (hA : endpointScore α x a = 0) (hB : endpointScore β x b = 0)
    (j : Fin n)
    (hsmall : (n:ℝ)*|α-β|/((α-1)*(β-1))*(b-x j)/x j ≤ 1/2) :
    |a-b| ≤ 2*((n:ℝ)*|α-β|/((α-1)*(β-1)))*(b-x j)^2/x j := by
  let C := (n:ℝ)*|α-β|/((α-1)*(β-1))
  have hC : 0 ≤ C := by dsimp [C]; positivity
  have hda := sub_pos.mpr (ha j)
  have hdb := sub_pos.mpr (hb j)
  have hd := root_difference x hα hβ ha hb hA hB
  have hnneg : 0 ≤ ∑ i, x i/((a-x i)*(b-x i)) :=
    Finset.sum_nonneg fun i _ ↦ div_nonneg (hx i).le
      (mul_nonneg (sub_pos.mpr (ha i)).le (sub_pos.mpr (hb i)).le)
  have he := congrArg abs hd
  simp only [abs_mul, abs_of_nonneg hnneg, abs_div, abs_of_nonneg (Nat.cast_nonneg n : (0:ℝ) ≤ n),
    abs_of_pos (sub_pos.mpr hα), abs_of_pos (sub_pos.mpr hβ)] at he
  change |a-b| * (∑ i, x i/((a-x i)*(b-x i))) = C at he
  have hj : x j/((a-x j)*(b-x j)) ≤ ∑ i, x i/((a-x i)*(b-x i)) :=
    Finset.single_le_sum (fun i _ ↦ div_nonneg (hx i).le
      (mul_nonneg (sub_pos.mpr (ha i)).le (sub_pos.mpr (hb i)).le)) (Finset.mem_univ j)
  have h₁ := mul_le_mul_of_nonneg_left hj (abs_nonneg (a-b))
  rw [he, ← mul_div_assoc] at h₁
  have h₂ := (div_le_iff₀ (mul_pos hda hdb)).mp h₁
  have ha' : a-x j ≤ b-x j+|a-b| := by linarith [le_abs_self (a-b)]
  have h₃ : |a-b| * x j ≤ C*((b-x j+|a-b|)*(b-x j)) :=
    h₂.trans (mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_right ha' hdb.le) hC)
  have hsmall' : C*(b-x j) ≤ x j/2 := by
    change C*(b-x j)/x j ≤ 1/2 at hsmall
    have hh := (div_le_iff₀ (hx j)).mp hsmall
    linarith
  have h₄ := mul_le_mul_of_nonneg_right hsmall' (abs_nonneg (a-b))
  apply (le_div_iff₀ (hx j)).mpr
  nlinarith

/-- Shape equation perturbation bound using the exact reciprocal sums at
the two endpoints. This includes both the gap logs and the normalization. -/
theorem shape_log_sum_bound {n : ℕ} (x : Fin n → ℝ) {a b : ℝ}
    (ha : 0 < a) (hb : 0 < b) (hfa : ∀ i, x i < a) (hfb : ∀ i, x i < b) :
    |(∑ i, Real.log ((a-x i)/a)) - (∑ i, Real.log ((b-x i)/b))| ≤
      |a-b| * ((∑ i, (a-x i)⁻¹) + (∑ i, (b-x i)⁻¹) + n*(a⁻¹+b⁻¹)) := by
  rw [← Finset.sum_sub_distrib]
  calc
    _ ≤ ∑ i, |Real.log ((a-x i)/a) - Real.log ((b-x i)/b)| := Finset.abs_sum_le_sum_abs _ _
    _ ≤ ∑ i, |a-b| * ((a-x i)⁻¹+(b-x i)⁻¹+(a⁻¹+b⁻¹)) := by
      apply Finset.sum_le_sum
      intro i _
      rw [Real.log_div (sub_pos.mpr (hfa i)).ne' ha.ne',
        Real.log_div (sub_pos.mpr (hfb i)).ne' hb.ne']
      have he : Real.log (a-x i)-Real.log a-(Real.log (b-x i)-Real.log b) =
          (Real.log (a-x i)-Real.log (b-x i))-(Real.log a-Real.log b) := by ring
      rw [he]
      have h := log_gap_bound (x:=0) ha hb
      simp only [sub_zero] at h
      calc
        _ ≤ |Real.log (a-x i)-Real.log (b-x i)| + |Real.log a-Real.log b| := abs_sub _ _
        _ ≤ _ := by
          rw [mul_add]
          exact add_le_add (log_gap_bound (hfa i) (hfb i)) h
    _ = _ := by
      rw [← Finset.mul_sum, Finset.sum_add_distrib, Finset.sum_add_distrib]
      simp [mul_add]

/-- Reciprocal-shape plug-in error at a genuine stationary point,
in terms of the endpoint error and the ordinary inverse-distance mean.
The latter is finite at fractional-edge truth (α₀ > 1). -/
theorem inverse_shape_plugin_bound {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {a α : ℝ} (ha : 0 < a) (hα : 1 < α)
    (hf : ∀ i, x i < a) (ht : ∀ i, x i < 1)
    (he : endpointScore α x a = 0)
    (hs : (n:ℝ)/α + ∑ i, Real.log (a-x i) - n*Real.log a = 0) :
    |α⁻¹ + (n:ℝ)⁻¹*(∑ i, Real.log (1-x i))| ≤
      |a-1| * (α/((α-1)*a) + (n:ℝ)⁻¹*(∑ i, (1-x i)⁻¹) + (a⁻¹+1)) := by
  obtain ⟨hr, hl⟩ := stationary_identities x ha hα hf he hs
  have hb := shape_log_sum_bound x ha (by norm_num : 0 < (1:ℝ)) hf ht
  simp only [div_one, inv_one, hl, hr] at hb
  have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  have hb' := mul_le_mul_of_nonneg_left hb (inv_nonneg.mpr hn'.le)
  have hleft : (n:ℝ)⁻¹ * |-(n:ℝ)/α - (∑ i, Real.log (1-x i))| =
      |α⁻¹ + (n:ℝ)⁻¹*(∑ i, Real.log (1-x i))| := by
    calc
      _ = |(n:ℝ)⁻¹ * (-(n:ℝ)/α - (∑ i, Real.log (1-x i)))| := by
        rw [abs_mul, abs_of_pos (inv_pos.mpr hn')]
      _ = |-(α⁻¹ + (n:ℝ)⁻¹*(∑ i, Real.log (1-x i)))| := by
        congr 1
        field_simp [hn'.ne', (show α ≠ 0 by linarith)]
        ring
      _ = _ := abs_neg _
  rw [hleft] at hb'
  convert hb' using 1
  field_simp [hn'.ne', ha.ne', (sub_pos.mpr hα).ne']


/-- Second shape derivative of the joint log likelihood. -/
theorem shape_curvature {n : ℕ} (x : Fin n → ℝ) (a : ℝ) {α : ℝ} (hα : 0 < α) :
    HasDerivAt (fun β ↦ (n:ℝ)/β + ∑ i, Real.log (a-x i) - n*Real.log a)
      (-(n:ℝ)/α^2) α := by
  have h := (((hasDerivAt_id α).inv hα.ne').const_mul (n:ℝ)).add_const
    (∑ i, Real.log (a-x i))
  convert h.sub_const ((n:ℝ)*Real.log a) using 1
  · funext t
    simp [div_eq_mul_inv]
  · simp [div_eq_mul_inv]

/-- Mixed derivative of the shape score with respect to the endpoint. -/
theorem cross_curvature {n : ℕ} (x : Fin n → ℝ) {a α : ℝ}
    (ha : 0 < a) (hf : ∀ i, x i < a) :
    HasDerivAt (fun b ↦ (n:ℝ)/α + ∑ i, Real.log (b-x i) - n*Real.log b)
      ((∑ i, (a-x i)⁻¹) - n/a) a := by
  have hs := HasDerivAt.fun_sum (u := Finset.univ) (fun i (_ : i ∈ (Finset.univ : Finset (Fin n))) ↦
    ((hasDerivAt_id a).sub_const (x i)).log (sub_pos.mpr (hf i)).ne')
  convert (hs.const_add ((n:ℝ)/α)).sub ((Real.hasDerivAt_log ha.ne').const_mul (n:ℝ)) using 1
  · funext t
    simp [Pi.sub_apply, div_eq_mul_inv]
  · simp [div_eq_mul_inv]

/-- Endpoint curvature in the exact (a, α) chart. -/
theorem endpoint_curvature {n : ℕ} (x : Fin n → ℝ) {a α : ℝ}
    (ha : 0 < a) (hf : ∀ i, x i < a) :
    HasDerivAt (fun b ↦ (α-1)*(∑ i, (b-x i)⁻¹) - α*n/b)
      (-(α-1)*(∑ i, ((a-x i)^2)⁻¹) + α*n/a^2) a := by
  have hs := HasDerivAt.fun_sum (u := Finset.univ)
    (fun i (_ : i ∈ (Finset.univ : Finset (Fin n))) ↦
      ((hasDerivAt_id a).sub_const (x i)).inv (sub_pos.mpr (hf i)).ne')
  have hh := (hs.const_mul (α-1)).sub (((hasDerivAt_id a).inv ha.ne').const_mul (α*n))
  convert hh using 1
  · funext t
    simp [div_eq_mul_inv]
  · simp [div_eq_mul_inv, Finset.sum_neg_distrib]
    ring

/-- The Schur-complement algebra used for the two-dimensional negative
Hessian. A strict determinant margin is sufficient in every direction. -/
theorem schur_positive {A B C : ℝ} (hA : 0 < A) (hdet : B^2 < A*C)
    {u v : ℝ} (hne : u ≠ 0 ∨ v ≠ 0) :
    0 < A*u^2 + 2*B*u*v + C*v^2 := by
  have he : A*(A*u^2+2*B*u*v+C*v^2) =
      (A*u+B*v)^2+(A*C-B^2)*v^2 := by ring
  apply (mul_pos_iff_of_pos_left hA).mp
  rw [he]
  by_cases hv : v = 0
  · have hu := hne.resolve_right (fun h ↦ h hv)
    simp [hv, sq_pos_of_ne_zero (mul_ne_zero hA.ne' hu)]
  · exact add_pos_of_nonneg_of_pos (sq_nonneg _) (mul_pos (sub_pos.mpr hdet)
      (sq_pos_of_ne_zero hv))

/-- Absorption bound: any two errors satisfying these two linear
inequalities can be controlled by the oracle errors. This is the
deterministic mixed-rate bootstrap, rather than an assumption of tightness. -/
theorem absorb_errors {e s A B c d : ℝ} (he : 0 ≤ e) (_hs : 0 ≤ s)
    (hc : 0 ≤ c) (hd : 0 ≤ d) (hsmall : c*d ≤ 1/2)
    (h₁ : e ≤ A+c*s) (h₂ : s ≤ B+d*e) :
    e ≤ 2*(A+c*B) ∧ s ≤ B+2*d*(A+c*B) := by
  have hh := mul_le_mul_of_nonneg_left h₂ hc
  have hh' := mul_le_mul_of_nonneg_right hsmall he
  have hE : e ≤ 2*(A+c*B) := by nlinarith
  exact ⟨hE, by nlinarith [mul_le_mul_of_nonneg_left hE hd]⟩

/-- The logarithm of the normalized distance has exactly the exponential
law, so the known-endpoint shape information is the exponential rate
information. -/
theorem logDistance_law (α : ℝ) :
    (powerBetaLaw α).map (fun x ↦ -Real.log (1-x)) = expMeasure α := by
  rw [powerBetaLaw, distanceLaw, Measure.map_map (by fun_prop) (by fun_prop),
    Measure.map_map (by fun_prop) (by fun_prop)]
  have h : (fun x : ℝ ↦ -Real.log (1-x)) ∘ (fun d ↦ 1-d) ∘
      (fun t ↦ Real.exp (-t)) = id := by
    funext t
    simp [Function.comp_def, Real.log_exp]
  -- map_map associates to the left; simplify the actual composite directly.
  have h' : ((fun x : ℝ ↦ -Real.log (1-x)) ∘ (fun d ↦ 1-d)) ∘
      (fun t ↦ Real.exp (-t)) = id := by
    funext t
    simp [Function.comp_def, Real.log_exp]
  rw [h', Measure.map_id]

noncomputable def logSample {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {α : ℝ} (s : IIDSample P (powerBetaLaw α)) : IIDSample P (expMeasure α) where
  obs i := (fun x ↦ -Real.log (1-x)) ∘ s.obs i
  independent := s.independent.comp (fun _ x ↦ -Real.log (1-x)) (fun _ ↦ by fun_prop)
  law i := (show HasLaw (fun x ↦ -Real.log (1-x)) (expMeasure α) (powerBetaLaw α)
    from ⟨by fun_prop, logDistance_law α⟩).comp (s.law i)

theorem logDistance_moments {α : ℝ} (hα : 0 < α) :
    MemLp (fun x ↦ -Real.log (1-x)) 2 (powerBetaLaw α) ∧
    (∫ x, -Real.log (1-x) ∂powerBetaLaw α) = α⁻¹ ∧
    Var[fun x ↦ -Real.log (1-x); powerBetaLaw α] = (α^2)⁻¹ := by
  have h : HasLaw (fun x ↦ -Real.log (1-x)) (expMeasure α) (powerBetaLaw α) :=
    ⟨by fun_prop, logDistance_law α⟩
  obtain ⟨hl, hm, hv⟩ := Threshold.exponential_moments hα
  refine ⟨h.memLp hl, ?_, ?_⟩
  · rw [h.integral_eq]
    exact hm
  · rw [← variance_id_map h.aemeasurable, h.map_eq]
    exact hv

/-- Unscaled distance has the power density on (0,1]. -/
theorem distanceLaw_density {α : ℝ} (hα : 1 < α) :
    distanceLaw α = (volume.restrict (Ioc (0:ℝ) 1)).withDensity
      (fun d ↦ ENNReal.ofReal (α*d^(α-1))) := by
  have h := scaledDistanceLaw_density hα (by norm_num : 0 < (1:ℝ))
  have he : scaledDistanceLaw α 1 = distanceLaw α := by
    unfold scaledDistanceLaw
    simp only [one_mul, Measure.map_id']
  rw [he] at h
  simpa using h

theorem unit_iic {t : ℝ} (ht : 0 < t) (ht' : t ≤ 1) :
    (distanceLaw 1).real (Iic t) = t := by
  let := distanceLaw_probability one_pos
  have hatom : (distanceLaw 1) {t} = 0 := by
    let := Threshold.exp_nullSingleton (a := 1)
    rw [distanceLaw, Measure.map_apply (by fun_prop) (measurableSet_singleton _)]
    exact measure_mono_null (t := {-Real.log t}) (fun x hx ↦ by
      change Real.exp (-x) = t at hx
      simp [← hx]) (measure_singleton _)
  have he : (distanceLaw 1).real (Iic t) = (distanceLaw 1).real (Iio t) := by
    rw [measureReal_def, measureReal_def]
    congr 1
    apply measure_congr
    have h : ∀ᵐ d ∂distanceLaw 1, d ≠ t := by simpa [ae_iff] using hatom
    filter_upwards [h] with d hd
    exact le_iff_lt_or_eq.trans (by simp [hd])
  rw [he, distanceLaw_tail one_pos ht ht', Real.rpow_one]

theorem uniform_distance : distanceLaw 1 = volume.restrict (Ioc (0 : ℝ) 1) := by
  let := distanceLaw_probability one_pos
  have hd : ∀ᵐ d ∂distanceLaw 1, 0 < d := by
    rw [distanceLaw, ae_map_iff (by fun_prop) measurableSet_Ioi]
    exact ae_of_all _ fun _ ↦ Real.exp_pos _
  apply Measure.ext_of_Iic
  intro t
  have hint : Iic t ∩ Ioc (0 : ℝ) 1 = Ioc 0 (min t 1) := by
    ext d
    simp only [mem_inter_iff, mem_Iic, mem_Ioc, le_min_iff]
    tauto
  rw [Measure.restrict_apply measurableSet_Iic, hint, Real.volume_Ioc, sub_zero]
  by_cases ht : 0 < t
  · have he : (distanceLaw 1).real (Iic t) = min t 1 := by
      rcases le_total t 1 with h | h
      · rw [min_eq_left h, unit_iic ht h]
      rw [min_eq_right h]
      refine le_antisymm ?_ ((unit_iic one_pos le_rfl).ge.trans
        (measureReal_mono (Iic_subset_Iic.mpr h)))
      simp
    rw [← he, ofReal_measureReal]
  · rw [ENNReal.ofReal_of_nonpos ((min_le_left _ _).trans (not_lt.mp ht))]
    apply measure_mono_null _ (ae_iff.mp hd)
    exact fun d h h' ↦ ht (h'.trans_le h)

theorem distanceLaw_density_one_le {α : ℝ} (hα : 1 ≤ α) :
    distanceLaw α = (volume.restrict (Ioc (0:ℝ) 1)).withDensity
      (fun d ↦ ENNReal.ofReal (α*d^(α-1))) := by
  rcases hα.eq_or_lt with rfl | h
  · simp [uniform_distance]
  exact distanceLaw_density h

/-- Integrability of the universal log-density envelope at the threshold. -/
theorem log_excess_integrable_one_le {α : ℝ} (hα : 1 ≤ α) :
    Integrable Real.log (powerBetaLaw α) := by
  unfold powerBetaLaw
  rw [integrable_map_measure Real.measurable_log.aestronglyMeasurable (by fun_prop),
    distanceLaw_density_one_le hα, integrable_withDensity_iff (by fun_prop)
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have h : IntervalIntegrable (fun d : ℝ ↦ Real.log (1-d)) volume 0 1 := by
    have hh := (intervalIntegral.intervalIntegrable_log' (a:=0) (b:=1)).comp_sub_left 1
    simpa using hh.symm
  apply (h.1.const_mul α).mono (by fun_prop)
  filter_upwards [ae_restrict_mem measurableSet_Ioc] with d hd
  have hα' : 0 < α := by linarith
  have hp : 0 ≤ α*d^(α-1) := mul_nonneg hα'.le (Real.rpow_nonneg hd.1.le _)
  simp only [ENNReal.toReal_ofReal hp, Function.comp_apply, norm_mul,
    Real.norm_of_nonneg hα'.le, Real.norm_of_nonneg (Real.rpow_nonneg hd.1.le (α-1))]
  have hle : d^(α-1) ≤ 1 := Real.rpow_le_one hd.1.le hd.2 (by linarith)
  nlinarith [mul_nonneg (norm_nonneg (Real.log (1-d))) (mul_nonneg hα'.le (sub_nonneg.mpr hle))]

theorem log_excess_integrable {α : ℝ} (hα : 1 < α) :
    Integrable Real.log (powerBetaLaw α) :=
  log_excess_integrable_one_le hα.le

/-- The inverse-distance first moment is finite in the fractional
regime, in contrast to the inverse-square moment. -/
theorem truth_inverse_integrable {α : ℝ} (hα : 1 < α) :
    Integrable (fun x ↦ (1-x)⁻¹) (powerBetaLaw α) := by
  unfold powerBetaLaw
  rw [integrable_map_measure (by fun_prop) (by fun_prop), distanceLaw_density hα,
    integrable_withDensity_iff (by fun_prop) (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have hi : IntegrableOn (fun d : ℝ ↦ α*d^(α-2)) (Ioc 0 1) :=
    ((intervalIntegral.intervalIntegrable_rpow' (a:=0) (b:=1)
      (show -1 < α-2 by linarith)).const_mul α).1
  refine hi.congr ?_
  filter_upwards [ae_restrict_mem measurableSet_Ioc] with d hd
  have hp : 0 < d := hd.1
  have hα' : 0 < α := by linarith
  simp only [Function.comp_apply, sub_sub_cancel, ENNReal.toReal_ofReal
    (mul_nonneg hα'.le (Real.rpow_nonneg hp.le _))]
  rw [← Real.rpow_neg_one, mul_left_comm, ← Real.rpow_add hp]
  congr 2
  ring

theorem truth_inverse_mean {α : ℝ} (hα : 1 < α) :
    (∫ x, (1-x)⁻¹ ∂powerBetaLaw α) = α/(α-1) := by
  unfold powerBetaLaw
  rw [integral_map (by fun_prop) (by fun_prop), distanceLaw_density hα,
    integral_withDensity_eq_integral_toReal_smul (by fun_prop)
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have he : (∫ d in Ioc (0:ℝ) 1, (ENNReal.ofReal (α*d^(α-1))).toReal •
      (1-(1-d))⁻¹) = ∫ d in Ioc (0:ℝ) 1, α*d^(α-2) := by
    apply integral_congr_ae
    filter_upwards [ae_restrict_mem measurableSet_Ioc] with d hd
    have hα' : 0 < α := by linarith
    rw [ENNReal.toReal_ofReal (mul_nonneg hα'.le (Real.rpow_nonneg hd.1.le _)),
      smul_eq_mul, sub_sub_cancel, ← Real.rpow_neg_one, mul_assoc, ← Real.rpow_add hd.1]
    congr 2
    ring
  rw [he, ← intervalIntegral.integral_of_le (by norm_num : (0:ℝ) ≤ 1),
    intervalIntegral.integral_const_mul, integral_rpow (Or.inl (by linarith)),
    show α-2+1 = α-1 by ring, Real.one_rpow, Real.zero_rpow (by linarith : α-1 ≠ 0)]
  ring

/-- The inverse distance empirical mean obeys the strong law. -/
theorem truth_inverse_lln {α : ℝ} (hα : 1 < α)
    {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P (powerBetaLaw α)) :
    ∀ᵐ ω ∂P, Tendsto (fun n ↦ empiricalMean s (fun x ↦ (1-x)⁻¹) n ω)
      atTop (𝓝 (α/(α-1))) := by
  rw [← truth_inverse_mean hα]
  exact s.empiricalMean_tendsto_ae (by fun_prop) (truth_inverse_integrable hα)

/-- Reflected truth distance law, without imposing a scaled sample size. -/
theorem reflected_distance_law (α : ℝ) :
    (powerBetaLaw α).map (fun x ↦ 1-x) = distanceLaw α := by
  unfold powerBetaLaw
  rw [Measure.map_map (by fun_prop) (by fun_prop)]
  have he : (fun x : ℝ ↦ 1-x) ∘ (fun d : ℝ ↦ 1-d) = id := by
    funext d
    simp
  rw [he, Measure.map_id]

/-- Distance sample in normalized coordinates. -/
noncomputable def distanceSample {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {α : ℝ} (s : IIDSample P (powerBetaLaw α)) : IIDSample P (distanceLaw α) where
  obs i := (fun x ↦ 1-x) ∘ s.obs i
  independent := s.independent.comp (fun _ x ↦ 1-x) (fun _ ↦ by fun_prop)
  law i := (show HasLaw (fun x ↦ 1-x) (distanceLaw α) (powerBetaLaw α)
    from ⟨by fun_prop, reflected_distance_law α⟩).comp (s.law i)

theorem distance_cdf {α t : ℝ} (hα : 1 < α) (ht : 0 < t) (ht1 : t ≤ 1) :
    cdf (distanceLaw α) t = t^α := by
  let := distanceLaw_probability (show 0 < α by linarith)
  have hatom : (distanceLaw α) {t} = 0 := by
    rw [distanceLaw_density hα, withDensity_apply _ (measurableSet_singleton t)]
    simp
  rw [cdf_eq_real, ← distanceLaw_tail (show 0 < α by linarith) ht ht1,
    measureReal_def, measureReal_def]
  congr 1
  apply measure_congr
  have h : ∀ᵐ d ∂distanceLaw α, d ≠ t := by
    rw [ae_iff]
    simpa using hatom
  filter_upwards [h] with d hd
  simp only [mem_Iic, mem_Iio]
  exact le_iff_lt_or_eq.trans (by simp [hd])

theorem distance_min_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {α : ℝ} (hα : 1 < α)
    (s : IIDSample P (powerBetaLaw α)) :
    let := Threshold.weibullExtremeLaw_probability (α:=α) (c:=1) (by norm_num)
    TendstoInDistribution (fun n ω ↦ endpointScale α n *
        Threshold.sampleMin (distanceSample s) n ω) atTop id (fun _ ↦ P)
      (Threshold.weibullExtremeLaw 1 α) := by
  let := distanceLaw_probability (show 0 < α by linarith)
  have h : Tendsto (fun t : ℝ ↦ cdf (distanceLaw α) (0+t)/t^α)
      (𝓝[>] 0) (𝓝 1) := by
    apply tendsto_const_nhds.congr'
    have hp : ∀ᶠ t : ℝ in 𝓝[>] 0, 0 < t := self_mem_nhdsWithin
    have hq : ∀ᶠ t : ℝ in 𝓝[>] 0, t < 1 :=
      nhdsWithin_le_nhds (Iio_mem_nhds (by norm_num))
    filter_upwards [hp,hq] with t ht ht1
    rw [zero_add,distance_cdf hα ht ht1.le,div_self (Real.rpow_pos_of_pos ht _).ne']
  simpa only [endpointScale,sub_zero] using
    Threshold.lower_endpoint_power_limit (distanceSample s) (by norm_num : 0 < (1:ℝ))
      (show 0 < α by linarith) (θ:=0) h

/-- Exact band masses for the truncated curvature argument. -/
theorem edge_band_mass {α δ : ℝ} (hα : 0 < α) (hδ : 0 < δ) (hδ2 : 2*δ ≤ 1) :
    (powerBetaLaw α).real {x | δ ≤ 1-x ∧ 1-x < 2*δ} = (2*δ)^α-δ^α := by
  have h : (powerBetaLaw α).real ((fun x : ℝ ↦ 1-x) ⁻¹' Ico δ (2*δ)) =
      (distanceLaw α).real (Ico δ (2*δ)) := by
    rw [measureReal_def, ← Measure.map_apply (by fun_prop) measurableSet_Ico,
      reflected_distance_law, measureReal_def]
  change (powerBetaLaw α).real ((fun x : ℝ ↦ 1-x) ⁻¹' Ico δ (2*δ)) = _
  rw [h]
  have he : Ico δ (2*δ) = Iio (2*δ) \ Iio δ := by
    ext d
    simp only [mem_Ico, Set.mem_sdiff, mem_Iio, not_lt]
    tauto
  let := distanceLaw_probability hα
  rw [he, measureReal_sdiff (Iio_subset_Iio (by linarith)) measurableSet_Iio,
    distanceLaw_tail hα (by positivity) hδ2, distanceLaw_tail hα hδ (by linarith)]

/-- A small fixed band already makes the normalized cross-gap curvature
arbitrarily large. The statement is uniform in both feasible endpoints. -/
theorem uniform_cross_gap_lln {α : ℝ} (hα : 1 < α) (hα2 : α < 2)
    {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P (powerBetaLaw α)) (B : ℝ) :
    ∃ δ : ℝ, 0 < δ ∧ δ < 1/4 ∧
      ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ a b : ℝ,
        |a-1| ≤ δ → |b-1| ≤ δ →
        (∀ i : Fin n, s.obs i ω < a) → (∀ i : Fin n, s.obs i ω < b) →
        B*(n:ℝ) ≤ ∑ i : Fin n, s.obs i ω / ((a-s.obs i ω)*(b-s.obs i ω)) := by
  let := powerBetaLaw_probability (show 0 < α by linarith)
  have hc : 0 < (2:ℝ)^α-1 := sub_pos.mpr (Real.one_lt_rpow (by norm_num) (by linarith))
  have hlim := tendsto_rpow_neg_nhdsGT_zero (show α-2 < 0 by linarith)
  have hsmall : ∀ᶠ δ : ℝ in 𝓝[>] 0, δ < 1/4 :=
    nhdsWithin_le_nhds (Iio_mem_nhds (by norm_num))
  have hpos : ∀ᶠ δ : ℝ in 𝓝[>] 0, 0 < δ := self_mem_nhdsWithin
  obtain ⟨δ,hδpos,hδsmall,hδlarge⟩ :=
    (hpos.and
      (hsmall.and (hlim.eventually (eventually_gt_atTop (18*B/((2:ℝ)^α-1)))))).exists
  have hδ : 0 < δ := hδpos
  have hlarge : B < ((2*δ)^α-δ^α)/(18*δ^2) := by
    have he : ((2*δ)^α-δ^α)/(18*δ^2) = ((2:ℝ)^α-1)/18*δ^(α-2) := by
      rw [Real.mul_rpow (by norm_num : 0 ≤ (2:ℝ)) hδ.le,
        show α-2 = α + (-2) by ring, Real.rpow_add hδ, Real.rpow_neg hδ.le,
        Real.rpow_two]
      field_simp
    rw [he]
    have hh := (div_lt_iff₀ hc).mp hδlarge
    linarith
  refine ⟨δ,hδ,hδsmall,?_⟩
  let S : Set ℝ := {x | δ ≤ 1-x ∧ 1-x < 2*δ}
  let f : ℝ → ℝ := S.indicator (fun _ ↦ (18*δ^2)⁻¹)
  have hmS : MeasurableSet S := by
    have hm : Measurable (fun x : ℝ ↦ 1-x) := by fun_prop
    exact (measurableSet_le measurable_const hm).inter
      (measurableSet_lt hm measurable_const)
  have hmf : Measurable f := measurable_const.indicator hmS
  have hif : Integrable f (powerBetaLaw α) := (integrable_const _).indicator hmS
  have hmean : (∫ x, f x ∂powerBetaLaw α) = ((2*δ)^α-δ^α)/(18*δ^2) := by
    rw [integral_indicator hmS, integral_const, smul_eq_mul,
      measureReal_def, Measure.restrict_apply MeasurableSet.univ, univ_inter, ← measureReal_def]
    have he := edge_band_mass (show 0 < α by linarith) hδ (by linarith)
    change (powerBetaLaw α).real S = _ at he
    rw [he, div_eq_mul_inv]
  have hsupport : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω ∧ s.obs i ω < 1 := by
    apply ae_all_iff.mpr
    intro i
    apply ((s.law i).ae_iff (p:=fun x : ℝ ↦ 0 < x ∧ x < 1) (by fun_prop)).mpr
    exact powerBetaLaw_support (by linarith)
  filter_upwards [hsupport,s.empiricalMean_tendsto_ae hmf hif] with ω hw ht
  rw [hmean] at ht
  filter_upwards [ht.eventually (Ioi_mem_nhds hlarge), eventually_gt_atTop (0:ℕ)] with n hn hn0
  intro a b ha hb hfa hfb
  have hpt (i : Fin n) : f (s.obs i ω) ≤
      s.obs i ω / ((a-s.obs i ω)*(b-s.obs i ω)) := by
    have hda : 0 < a-s.obs i ω := sub_pos.mpr (hfa i)
    have hdb : 0 < b-s.obs i ω := sub_pos.mpr (hfb i)
    by_cases hi : s.obs i ω ∈ S
    · dsimp [f]; rw [indicator_of_mem hi]
      have h' : δ ≤ 1-s.obs i ω ∧ 1-s.obs i ω < 2*δ := hi
      have xa : a-s.obs i ω ≤ 3*δ := by linarith [(abs_le.mp ha).2,h'.2]
      have xb : b-s.obs i ω ≤ 3*δ := by linarith [(abs_le.mp hb).2,h'.2]
      have hx : 1/2 ≤ s.obs i ω := by linarith [h'.2]
      rw [inv_eq_one_div]
      apply (div_le_div_iff₀ (by positivity : 0 < 18*δ^2) (mul_pos hda hdb)).mpr
      have hh := mul_le_mul xa xb hdb.le (by positivity : 0 ≤ 3*δ)
      have hh' := mul_le_mul_of_nonneg_right hx (show 0 ≤ 18*δ^2 from by positivity)
      nlinarith
    · dsimp [f]; rw [indicator_of_notMem hi]
      exact div_nonneg (hw i).1.le (mul_nonneg hda.le hdb.le)
  have hsum := Finset.sum_le_sum (fun i (_ : i ∈ Finset.univ) ↦ hpt i)
  have hn' : B < empiricalMean s f n ω := hn
  unfold empiricalMean at hn'
  rw [smul_eq_mul, ← Fin.sum_univ_eq_sum_range] at hn'
  have hnn : 0 < (n:ℝ) := Nat.cast_pos.mpr hn0
  have hh : B*(n:ℝ) ≤ ∑ i : Fin n, f (s.obs i ω) := by
    rw [inv_eq_one_div, one_div_mul_eq_div] at hn'
    exact (lt_div_iff₀ hnn).mp hn' |>.le
  exact hh.trans hsum

/-- The normalized truth density on the original excess scale. -/
@[expose] noncomputable def truthDensity (α x : ℝ) := density x (1/α) (-1/α)

theorem truthDensity_reflected_one_le {α d : ℝ} (hα : 1 ≤ α) (hd : d ∈ Ioc (0:ℝ) 1) :
    truthDensity α (1-d) = α*d^(α-1) := by
  unfold truthDensity
  rw [density_chart_one_le (by norm_num : 0 < (1:ℝ)) hα (by linarith [hd.2]) (by linarith [hd.1])]
  simp

theorem truthDensity_reflected {α d : ℝ} (hα : 1 < α) (hd : d ∈ Ioc (0:ℝ) 1) :
    truthDensity α (1-d) = α*d^(α-1) :=
  truthDensity_reflected_one_le hα.le hd

theorem truthDensity_pos_one_le {α x : ℝ} (hα : 1 ≤ α) (hx : 0 ≤ x ∧ x < 1) :
    0 < truthDensity α x := by
  have he := truthDensity_reflected_one_le hα (d:=1-x) ⟨by linarith [hx.2],by linarith [hx.1]⟩
  rw [sub_sub_cancel] at he
  rw [he]
  exact mul_pos (by linarith) (Real.rpow_pos_of_pos (sub_pos.mpr hx.2) _)

theorem truthDensity_pos {α x : ℝ} (hα : 1 < α) (hx : 0 ≤ x ∧ x < 1) :
    0 < truthDensity α x :=
  truthDensity_pos_one_le hα.le hx

theorem truthDensity_measurable_one_le {α : ℝ} (hα : 1 ≤ α) : Measurable (truthDensity α) :=
  density_measurable (div_pos one_pos (by linarith)) (unchart_mem_one_le (a:=1) (by norm_num) hα).2

theorem truthDensity_measurable {α : ℝ} (hα : 1 < α) : Measurable (truthDensity α) :=
  truthDensity_measurable_one_le hα.le

/-- Cancellation of the true density in an importance weight:
integrability is precisely ordinary integrability on the unit interval. -/
theorem truth_weight_integrable_one_le {α : ℝ} (hα : 1 ≤ α) {f : ℝ → ℝ}
    (hf : Measurable f) (hi : IntegrableOn f (Ioc (0:ℝ) 1)) :
    Integrable (fun x ↦ f x/truthDensity α x) (powerBetaLaw α) := by
  have hm : Measurable (fun x ↦ f x/truthDensity α x) :=
    hf.div (truthDensity_measurable_one_le hα)
  unfold powerBetaLaw
  rw [integrable_map_measure hm.aestronglyMeasurable (by fun_prop), distanceLaw_density_one_le hα,
    integrable_withDensity_iff (by fun_prop) (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have hInt : IntervalIntegrable f volume 0 1 :=
    (intervalIntegrable_iff_integrableOn_Ioc_of_le (by norm_num)).2 hi
  have hr : IntervalIntegrable (fun d:ℝ ↦ f (1-d)) volume 0 1 := by
    simpa using (hInt.comp_sub_left 1).symm
  refine hr.1.congr ?_
  filter_upwards [ae_restrict_mem measurableSet_Ioc] with d hd
  have hp : 0 < α*d^(α-1) := mul_pos (by linarith) (Real.rpow_pos_of_pos hd.1 _)
  simp only [Function.comp_apply,truthDensity_reflected_one_le hα hd,ENNReal.toReal_ofReal hp.le]
  field_simp [hp.ne', (Real.rpow_pos_of_pos hd.1 (α-1)).ne']

theorem truth_weight_integrable {α : ℝ} (hα : 1 < α) {f : ℝ → ℝ}
    (hf : Measurable f) (hi : IntegrableOn f (Ioc (0:ℝ) 1)) :
    Integrable (fun x ↦ f x/truthDensity α x) (powerBetaLaw α) :=
  truth_weight_integrable_one_le hα.le hf hi

theorem truth_weight_integral_one_le {α : ℝ} (hα : 1 ≤ α) {f : ℝ → ℝ}
    (hf : Measurable f) :
    (∫ x, f x/truthDensity α x ∂powerBetaLaw α) = ∫ x in Ioc (0:ℝ) 1, f x := by
  have hm : Measurable (fun x ↦ f x/truthDensity α x) :=
    hf.div (truthDensity_measurable_one_le hα)
  unfold powerBetaLaw
  rw [integral_map (by fun_prop) hm.aestronglyMeasurable, distanceLaw_density_one_le hα,
    integral_withDensity_eq_integral_toReal_smul (by fun_prop)
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have he : (∫ d in Ioc (0:ℝ) 1, (ENNReal.ofReal (α*d^(α-1))).toReal •
      (f (1-d)/truthDensity α (1-d))) = ∫ d in Ioc (0:ℝ) 1, f (1-d) := by
    apply integral_congr_ae
    filter_upwards [ae_restrict_mem measurableSet_Ioc] with d hd
    have hp : 0 < α*d^(α-1) := mul_pos (by linarith) (Real.rpow_pos_of_pos hd.1 _)
    rw [truthDensity_reflected_one_le hα hd,ENNReal.toReal_ofReal hp.le,smul_eq_mul]
    field_simp [hp.ne', (Real.rpow_pos_of_pos hd.1 (α-1)).ne']
  rw [he, ← intervalIntegral.integral_of_le (by norm_num : (0:ℝ) ≤ 1),
    intervalIntegral.integral_comp_sub_left]
  norm_num
  exact intervalIntegral.integral_of_le (by norm_num)

theorem truth_weight_integral {α : ℝ} (hα : 1 < α) {f : ℝ → ℝ}
    (hf : Measurable f) :
    (∫ x, f x/truthDensity α x ∂powerBetaLaw α) = ∫ x in Ioc (0:ℝ) 1, f x :=
  truth_weight_integral_one_le hα.le hf

/-- The true law is equivalent to Lebesgue measure after reflecting the distance. -/
theorem truth_ae_eq_reflected_one_le {α : ℝ} (hα : 1 ≤ α) {f g : ℝ → ℝ}
    (hf : Measurable f) (hg : Measurable g)
    (h : f =ᵐ[powerBetaLaw α] g) :
    (fun d ↦ f (1-d)) =ᵐ[volume.restrict (Ioc (0:ℝ) 1)] (fun d ↦ g (1-d)) := by
  unfold powerBetaLaw at h
  rw [Filter.EventuallyEq,ae_map_iff (by fun_prop)
    (measurableSet_eq_fun hf hg),distanceLaw_density_one_le hα,
    ae_withDensity_iff (by fun_prop)] at h
  filter_upwards [h,ae_restrict_mem measurableSet_Ioc] with d hd hmem
  exact hd (by
    apply ENNReal.ofReal_ne_zero_iff.mpr
    exact mul_pos (by linarith) (Real.rpow_pos_of_pos hmem.1 _))

theorem truth_ae_eq_reflected {α : ℝ} (hα : 1 < α) {f g : ℝ → ℝ}
    (hf : Measurable f) (hg : Measurable g)
    (h : f =ᵐ[powerBetaLaw α] g) :
    (fun d ↦ f (1-d)) =ᵐ[volume.restrict (Ioc (0:ℝ) 1)] (fun d ↦ g (1-d)) :=
  truth_ae_eq_reflected_one_le hα.le hf hg h

/-- A smooth extension in the excess coordinate around zero. -/
@[expose] noncomputable def smoothDensity (σ ξ x : ℝ) :=
  smoothSurvival x σ ξ/(σ+ξ*x)

theorem smoothDensity_zero (σ ξ : ℝ) : smoothDensity σ ξ 0 = 1/σ := by
  by_cases h : ξ=0 <;> simp [smoothDensity,smoothSurvival,UnivariateML.GPD.logRatio,h]

theorem smoothDensity_deriv_zero {σ ξ : ℝ} (hs : 0 < σ) (hξ : -1 ≤ ξ) :
    HasDerivAt (smoothDensity σ ξ) (-(1+ξ)/σ^2) 0 := by
  have hd := smoothSurvival_deriv (x:=0) hs (by norm_num) hξ (by simp)
  have hp : density 0 σ ξ = 1/σ := by
    rw [density_interior hs (by norm_num) hξ (by simp)]
    by_cases h : ξ=0 <;> simp [UnivariateML.GPD.logRatio,h]
  rw [hp] at hd
  have hd' := hd.div (((hasDerivAt_id (0:ℝ)).const_mul ξ).const_add σ) (by simpa using hs.ne')
  convert hd' using 1
  · funext x
    simp [smoothDensity,add_comm]
  · simp [smoothSurvival,UnivariateML.GPD.logRatio,hp,hs.ne']
    ring

theorem smoothDensity_continuous {σ ξ x : ℝ} (hs : 0 < σ) (hξ : -1 ≤ ξ)
    (hx : 0 ≤ x) (hf : 0 < 1+ξ*x/σ) :
    ContinuousAt (smoothDensity σ ξ) x := by
  have hden : σ+ξ*x ≠ 0 := by
    have hh := (lt_div_iff₀ hs).mp (show -1 < ξ*x/σ by linarith)
    linarith
  exact (smoothSurvival_deriv hs hx hξ hf).continuousAt.div (by fun_prop) hden

/-- The density and its threshold derivative identify both fitted
coefficients, including the uniform and exponential faces. -/
theorem truth_density_identifiable_one_le {α σ ξ : ℝ} (hα : 1 ≤ α) (hs : 0 < σ)
    (hξ : -1 ≤ ξ)
    (he : (fun x ↦ density x σ ξ) =ᵐ[powerBetaLaw α] truthDensity α) :
    (σ,ξ) = unchart 1 α := by
  have hα' : 0 < α := by linarith
  have htσ : 0 < 1/α := one_div_pos.mpr hα'
  have htξ : -1 ≤ -1/α := (unchart_mem_one_le (a:=1) (by norm_num) hα).2
  have ha := truth_ae_eq_reflected_one_le hα (density_measurable hs hξ)
    (truthDensity_measurable_one_le hα) he
  let δ := min (1/2:ℝ) (min (σ/(2*(|ξ|+1))) (1/2))
  have hδ : 0 < δ := by dsimp [δ]; positivity
  have hδ1 : δ ≤ 1/2 := min_le_left _ _
  have hδσ : δ ≤ σ/(2*(|ξ|+1)) :=
    (min_le_right _ _).trans (min_le_left _ _)
  have hf (x : ℝ) (hx : x ∈ Ico (0:ℝ) δ) : 0 < 1+ξ*x/σ := by
    have h1 := mul_le_mul_of_nonneg_right (neg_abs_le ξ) hx.1
    have h2 := (le_div_iff₀ (show 0 < 2*(|ξ|+1) from by positivity)).mp
      (hx.2.le.trans hδσ)
    have h3 : ξ*x/σ ≥ -1/2 := by
      apply (le_div_iff₀ hs).mpr
      have hx0 : 0 ≤ x := hx.1
      nlinarith [hx0,h1,h2]
    linarith
  have hft (x : ℝ) (hx : x ∈ Ico (0:ℝ) δ) :
      0 < 1+(-1/α)*x/(1/α) := by
    have h : (-1/α)*x/(1/α) = -x := by field_simp
    rw [h]
    linarith [hx.2,hδ1]
  have hsub : Ioc (1-δ) (1:ℝ) ⊆ Ioc 0 1 := Ioc_subset_Ioc_left (by linarith)
  have harr : (fun d ↦ density (1-d) σ ξ) =ᵐ[volume.restrict (Ioc (1-δ) 1)]
      (fun d ↦ truthDensity α (1-d)) := ha.filter_mono (ae_mono (Measure.restrict_mono hsub le_rfl))
  have hmem (d : ℝ) (hd : d ∈ Ioc (1-δ) (1:ℝ)) : 1-d ∈ Ico 0 δ :=
    ⟨by linarith [hd.2],by linarith [hd.1]⟩
  have hfun : EqOn (fun d ↦ density (1-d) σ ξ)
      (fun d ↦ smoothDensity σ ξ (1-d)) (Ioc (1-δ) 1) :=
    fun d hd ↦ density_survival hs (hmem d hd).1 hξ (hf _ (hmem d hd))
  have htfun : EqOn (fun d ↦ truthDensity α (1-d))
      (fun d ↦ smoothDensity (1/α) (-1/α) (1-d)) (Ioc (1-δ) 1) :=
    fun d hd ↦ density_survival htσ (hmem d hd).1 htξ (hft _ (hmem d hd))
  have hcont : ContinuousOn (fun d ↦ smoothDensity σ ξ (1-d)) (Ioc (1-δ) 1) :=
    fun d hd ↦ ((smoothDensity_continuous hs hξ (hmem d hd).1 (hf _ (hmem d hd))).comp
      (show ContinuousAt (fun d : ℝ ↦ 1-d) d by fun_prop)).continuousWithinAt
  have hcont' : ContinuousOn (fun d ↦ smoothDensity (1/α) (-1/α) (1-d)) (Ioc (1-δ) 1) :=
    fun d hd ↦ ((smoothDensity_continuous htσ htξ (hmem d hd).1 (hft _ (hmem d hd))).comp
      (show ContinuousAt (fun d : ℝ ↦ 1-d) d by fun_prop)).continuousWithinAt
  have hae : (fun d ↦ smoothDensity σ ξ (1-d)) =ᵐ[volume.restrict (Ioc (1-δ) 1)]
      (fun d ↦ smoothDensity (1/α) (-1/α) (1-d)) := by
    filter_upwards [harr,ae_restrict_mem measurableSet_Ioc] with d hd hm
    exact (hfun hm).symm.trans (hd.trans (htfun hm))
  have hEq := Measure.eqOn_Ioc_of_ae_eq volume hae hcont hcont'
  have hEq' : EqOn (smoothDensity σ ξ) (smoothDensity (1/α) (-1/α)) (Ico 0 δ) := by
    intro x hx
    have hd : 1-x ∈ Ioc (1-δ) (1:ℝ) := ⟨by linarith [hx.2],by linarith [hx.1]⟩
    simpa only [sub_sub_cancel] using hEq hd
  have hx0 : (0:ℝ) ∈ Ico 0 δ := ⟨le_rfl,hδ⟩
  have hσeq := hEq' hx0
  rw [smoothDensity_zero,smoothDensity_zero] at hσeq
  have hσeq' : σ = 1/α := by
    have h := (div_eq_div_iff hs.ne' htσ.ne').mp hσeq
    linarith
  have hd1 := (smoothDensity_deriv_zero hs hξ).hasDerivWithinAt (s:=Ico 0 δ)
  have hd2 := (smoothDensity_deriv_zero htσ htξ).hasDerivWithinAt (s:=Ico 0 δ)
  have hd1' := hd1.congr_of_mem (fun x hx ↦ (hEq' hx).symm) hx0
  have hder := (hd1'.derivWithin (uniqueDiffOn_Ico _ _ _ hx0)).symm.trans
    (hd2.derivWithin (uniqueDiffOn_Ico _ _ _ hx0))
  rw [hσeq'] at hder
  have hξeq : ξ = -1/α := by
    have hh := (div_eq_div_iff (pow_ne_zero 2 htσ.ne') (pow_ne_zero 2 htσ.ne')).mp hder
    linarith [mul_right_cancel₀ (pow_ne_zero 2 htσ.ne') hh]
  exact Prod.ext hσeq' hξeq

theorem truth_density_identifiable {α σ ξ : ℝ} (hα : 1 < α) (hs : 0 < σ)
    (hξ : -1 ≤ ξ)
    (he : (fun x ↦ density x σ ξ) =ᵐ[powerBetaLaw α] truthDensity α) :
    (σ,ξ) = unchart 1 α :=
  truth_density_identifiable_one_le hα.le hs hξ he

/-- Strict square-root likelihood ratio contrast (a Wald separation
criterion that remains finite even at support violations). -/
theorem sqrt_ratio_strict_one_le {α σ ξ : ℝ} (hα : 1 ≤ α) (hs : 0 < σ)
    (hξ : -1 ≤ ξ) (hne : (σ,ξ) ≠ unchart 1 α) :
    (∫ x, Real.sqrt (density x σ ξ/truthDensity α x) ∂powerBetaLaw α) < 1 := by
  let ν := powerBetaLaw α
  let := powerBetaLaw_probability (show 0 < α by linarith)
  let r : ℝ → ℝ := fun x ↦ density x σ ξ/truthDensity α x
  let q : ℝ → ℝ := fun x ↦ Real.sqrt (r x)
  have hr0 (x : ℝ) : 0 ≤ r x := div_nonneg (density_nonneg _ _ _) (density_nonneg _ _ _)
  have hrm : Measurable r := (density_measurable hs hξ).div (truthDensity_measurable_one_le hα)
  have hri : Integrable r ν :=
    truth_weight_integrable_one_le hα (density_measurable hs hξ) (density_integrable_unit hs hξ)
  have hr : (∫ x, r x ∂ν) ≤ 1 := by
    rw [show (∫ x, r x ∂ν) = ∫ x in Ioc (0:ℝ) 1, density x σ ξ from
      truth_weight_integral_one_le hα (density_measurable hs hξ)]
    exact density_mass_unit_le_one hs hξ
  have hq0 (x : ℝ) : 0 ≤ q x := Real.sqrt_nonneg _
  have hsq (x : ℝ) : q x^2 = r x := Real.sq_sqrt (hr0 x)
  have hqle (x : ℝ) : 2*q x ≤ r x+1 := by nlinarith [hsq x,sq_nonneg (q x-1)]
  have hqm : Measurable q := Real.continuous_sqrt.measurable.comp hrm
  have hqi : Integrable q ν := by
    apply (hri.add (integrable_const 1)).mono_nonneg hqm.aestronglyMeasurable (ae_of_all _ hq0)
    exact ae_of_all _ fun x ↦ by
      change q x ≤ r x+1
      linarith [hqle x,hq0 x]
  by_contra! hbad
  let d : ℝ → ℝ := fun x ↦ r x+1-2*q x
  have hd0 (x : ℝ) : 0 ≤ d x := by dsimp [d]; linarith [hqle x]
  have hdi : Integrable d ν := (hri.add (integrable_const 1)).sub (hqi.const_mul 2)
  have hdz : (∫ x, d x ∂ν) = 0 := by
    apply le_antisymm _ (integral_nonneg hd0)
    change (∫ x, (r+(fun _ : ℝ ↦ (1:ℝ))) x - 2*q x ∂ν) ≤ 0
    rw [integral_sub (hri.add (integrable_const 1)) (hqi.const_mul 2)]
    change (∫ x, r x+(1:ℝ) ∂ν) - (∫ x, 2*q x ∂ν) ≤ 0
    rw [integral_add hri (integrable_const 1),integral_const,integral_const_mul]
    simp only [probReal_univ, smul_eq_mul,one_mul]
    change 1 ≤ ∫ x, q x ∂ν at hbad
    linarith
  have hδ := (integral_eq_zero_iff_of_nonneg_ae (ae_of_all _ hd0) hdi).mp hdz
  have he : (fun x ↦ density x σ ξ) =ᵐ[ν] truthDensity α := by
    filter_upwards [hδ,powerBetaLaw_support (show 0 < α by linarith)] with x hx hx'
    have hdx : d x=0 := hx
    have hq : q x=1 := by
      have hs : (q x-1)^2=0 := by dsimp [d] at hdx; nlinarith [hsq x]
      nlinarith
    have hrr : r x=1 := by rw [← hsq x,hq]; norm_num
    exact (div_eq_iff (truthDensity_pos_one_le hα ⟨hx'.1.le,hx'.2⟩).ne').mp hrr |>.trans (one_mul _)
  exact hne (truth_density_identifiable_one_le hα hs hξ he)

theorem sqrt_ratio_mean_lt_one {α σ ξ : ℝ} (hα : 1 < α) (hs : 0 < σ)
    (hξ : -1 ≤ ξ) (hne : (σ,ξ) ≠ unchart 1 α) :
    (∫ x, Real.sqrt (density x σ ξ/truthDensity α x) ∂powerBetaLaw α) < 1 :=
  sqrt_ratio_strict_one_le hα.le hs hξ hne

/-- A local measurable envelope on a compact fitted box. Monotonicity
in the observation makes its parameter supremum measurable, even
though at uniform contact the density is only upper semicontinuous. -/
theorem compact_sqrt_separation_one_le {α lo : ℝ} (hα : 1 ≤ α) (hlo : 0 < lo)
    (K : Set (ℝ × ℝ)) (hK : ∀ p ∈ K, lo ≤ p.1 ∧ p ∈ fitDomain)
    {θ : ℝ × ℝ} (hθ : θ ∈ K) (hne : θ ≠ unchart 1 α) :
    ∃ U : Set (ℝ × ℝ), ∃ g : ℝ → ℝ, IsOpen U ∧ θ ∈ U ∧ Measurable g ∧
      Integrable g (powerBetaLaw α) ∧
      (∀ p ∈ K ∩ U, ∀ x, 0 < x → x < 1 →
        Real.sqrt (density x p.1 p.2/truthDensity α x) ≤ g x) ∧
      (∫ x, g x ∂powerBetaLaw α) < 1 := by
  let U (n : ℕ) := Metric.ball θ (1/((n:ℝ)+1))
  let e (n : ℕ) (x : ℝ) := sSup ((fun p : ℝ × ℝ ↦ density (max x 0) p.1 p.2) '' (K ∩ U n))
  have hθU (n : ℕ) : θ ∈ K ∩ U n := ⟨hθ,Metric.mem_ball_self (by positivity)⟩
  have hnonempty (n : ℕ) (x : ℝ) :
      ((fun p : ℝ × ℝ ↦ density (max x 0) p.1 p.2) '' (K ∩ U n)).Nonempty :=
    ⟨_,mem_image_of_mem _ (hθU n)⟩
  have hbd (n : ℕ) (x : ℝ) :
      BddAbove ((fun p : ℝ × ℝ ↦ density (max x 0) p.1 p.2) '' (K ∩ U n)) := by
    refine ⟨lo⁻¹,?_⟩
    rintro z ⟨p,hp,rfl⟩
    have h := hK p hp.1
    exact (density_le_inv_scale h.2.1).trans ((inv_le_inv₀ h.2.1 hlo).mpr h.1)
  have hle (n : ℕ) (x : ℝ) (p : ℝ × ℝ) (hp : p ∈ K ∩ U n) :
      density (max x 0) p.1 p.2 ≤ e n x :=
    le_csSup (hbd n x) (mem_image_of_mem _ hp)
  have he0 (n : ℕ) (x : ℝ) : 0 ≤ e n x :=
    (density_nonneg _ _ _).trans (hle n x θ (hθU n))
  have heb (n : ℕ) (x : ℝ) : e n x ≤ lo⁻¹ := by
    apply csSup_le (hnonempty n x)
    rintro z ⟨p,hp,rfl⟩
    have h := hK p hp.1
    exact (density_le_inv_scale h.2.1).trans ((inv_le_inv₀ h.2.1 hlo).mpr h.1)
  have hea (n : ℕ) : Antitone (e n) := by
    intro x y hxy
    apply csSup_le (hnonempty n y)
    rintro z ⟨p,hp,rfl⟩
    have h := (hK p hp.1).2
    exact (density_antitone_nonneg h.1 h.2 (le_max_right _ _) (max_le_max_right 0 hxy)).trans
      (hle n x p hp)
  have hlim (x : ℝ) (hx : 0 < x) : Tendsto (fun n ↦ e n x) atTop (𝓝 (density x θ.1 θ.2)) := by
    rw [Metric.tendsto_nhds]
    intro ε hε
    have hev := density_eventually_upper hx (hK θ hθ).2.1 (hK θ hθ).2.2 (show 0 < ε/2 from by linarith)
    obtain ⟨ρ,hρ,hρsub⟩ := Metric.mem_nhds_iff.mp hev
    have hrad : Tendsto (fun n : ℕ ↦ 1/((n:ℝ)+1)) atTop (𝓝 0) := by
      have hnat : Tendsto (fun n : ℕ ↦ ((n+1:ℕ):ℝ)) atTop atTop :=
        tendsto_natCast_atTop_atTop.comp (tendsto_add_atTop_nat 1)
      have hh := hnat.inv_tendsto_atTop
      change Tendsto (fun n : ℕ ↦ (((n+1:ℕ):ℝ))⁻¹) atTop (𝓝 0) at hh
      simpa [one_div,Nat.cast_add,Nat.cast_one] using hh
    filter_upwards [hrad.eventually (Iio_mem_nhds hρ)] with n hn
    have hupper : e n x ≤ density x θ.1 θ.2+ε/2 := by
      apply csSup_le (hnonempty n x)
      rintro z ⟨p,hp,rfl⟩
      have hpball : p ∈ Metric.ball θ ρ :=
        Metric.ball_subset_ball hn.le hp.2
      have hh := hρsub hpball (hK p hp.1).2
      simpa only [max_eq_left hx.le] using hh
    have hlower : density x θ.1 θ.2 ≤ e n x := by
      simpa only [max_eq_left hx.le] using hle n x θ (hθU n)
    rw [Real.dist_eq,abs_of_nonneg (sub_nonneg.mpr hlower)]
    linarith
  let q (n : ℕ) (x : ℝ) := Real.sqrt (e n x/truthDensity α x)
  have hqm (n : ℕ) : Measurable (q n) :=
    Real.continuous_sqrt.measurable.comp ((hea n).measurable.div (truthDensity_measurable_one_le hα))
  let ν := powerBetaLaw α
  let := powerBetaLaw_probability (show 0 < α by linarith)
  have hbound : Integrable (fun x ↦ 1+lo⁻¹/truthDensity α x) ν :=
    (integrable_const 1).add (truth_weight_integrable_one_le hα measurable_const (integrable_const _))
  have hqbound (n : ℕ) : ∀ᵐ x ∂ν, ‖q n x‖ ≤ 1+lo⁻¹/truthDensity α x := by
    filter_upwards [powerBetaLaw_support (show 0 < α by linarith)] with x hx
    have hp := truthDensity_pos_one_le hα ⟨hx.1.le,hx.2⟩
    have h1 : e n x/truthDensity α x ≤ lo⁻¹/truthDensity α x :=
      div_le_div_of_nonneg_right (heb n x) hp.le
    have h2 : 0 ≤ e n x/truthDensity α x := div_nonneg (he0 n x) hp.le
    rw [Real.norm_of_nonneg (Real.sqrt_nonneg _)]
    have hs := Real.sq_sqrt h2
    nlinarith [sq_nonneg (Real.sqrt (e n x/truthDensity α x)-1),Real.sqrt_nonneg (e n x/truthDensity α x)]
  have hqlim : ∀ᵐ x ∂ν, Tendsto (fun n ↦ q n x) atTop
      (𝓝 (Real.sqrt (density x θ.1 θ.2/truthDensity α x))) := by
    filter_upwards [powerBetaLaw_support (show 0 < α by linarith)] with x hx
    exact Real.continuous_sqrt.continuousAt.tendsto.comp ((hlim x hx.1).div_const _)
  have hlimit := tendsto_integral_of_dominated_convergence
    (fun x ↦ 1+lo⁻¹/truthDensity α x) (fun n ↦ (hqm n).aestronglyMeasurable)
    hbound hqbound hqlim
  have hstrict := sqrt_ratio_strict_one_le hα (hK θ hθ).2.1 (hK θ hθ).2.2 hne
  obtain ⟨n,hn⟩ := (hlimit.eventually (Iio_mem_nhds hstrict)).exists
  refine ⟨U n,q n,Metric.isOpen_ball,(hθU n).2,hqm n,
    hbound.mono' (hqm n).aestronglyMeasurable (hqbound n),?_,hn⟩
  intro p hp x hx hx1
  apply Real.sqrt_le_sqrt
  apply div_le_div_of_nonneg_right _ (truthDensity_pos_one_le hα ⟨hx.le,hx1⟩).le
  simpa only [max_eq_left hx.le] using hle n x p hp

theorem compact_sqrt_separation {α lo : ℝ} (hα : 1 < α) (hlo : 0 < lo)
    (K : Set (ℝ × ℝ)) (hK : ∀ p ∈ K, lo ≤ p.1 ∧ p ∈ fitDomain)
    {θ : ℝ × ℝ} (hθ : θ ∈ K) (hne : θ ≠ unchart 1 α) :
    ∃ U : Set (ℝ × ℝ), ∃ g : ℝ → ℝ, IsOpen U ∧ θ ∈ U ∧ Measurable g ∧
      Integrable g (powerBetaLaw α) ∧
      (∀ p ∈ K ∩ U, ∀ x, 0 < x → x < 1 →
        Real.sqrt (density x p.1 p.2/truthDensity α x) ≤ g x) ∧
      (∫ x, g x ∂powerBetaLaw α) < 1 :=
  compact_sqrt_separation_one_le hα.le hlo K hK hθ hne

/-- Global likelihood domination implies that the mean square-root ratio
is at least one; support violations cannot beat the positive truth. -/
theorem global_sqrt_ratio_sum_one_le {n : ℕ} (x : Fin n → ℝ) {α : ℝ} (hα : 1 ≤ α)
    (hx : ∀ i, 0 < x i ∧ x i < 1) {p : ℝ × ℝ}
    (hmax : IsMaxOn (fitLikelihood x) fitDomain p) :
    (n:ℝ) ≤ ∑ i, Real.sqrt (density (x i) p.1 p.2/truthDensity α (x i)) := by
  have htruth : ∀ i, 0 < truthDensity α (x i) :=
    fun i ↦ truthDensity_pos_one_le hα ⟨(hx i).1.le,(hx i).2⟩
  have hc : (∏ i, truthDensity α (x i)) ≤ ∏ i, density (x i) p.1 p.2 :=
    hmax (unchart_mem_one_le (by norm_num : 0 < (1:ℝ)) hα)
  have hp : ∀ i, 0 < density (x i) p.1 p.2 := by
    intro i
    have hpos := lt_of_lt_of_le (Finset.prod_pos (fun i _ ↦ htruth i)) hc
    by_contra! hnot
    have hz := le_antisymm hnot (density_nonneg _ _ _)
    rw [Finset.prod_eq_zero (Finset.mem_univ i) hz] at hpos
    exact (lt_irrefl _ hpos)
  have hlog := Real.log_le_log (Finset.prod_pos fun i _ ↦ htruth i) hc
  rw [Real.log_prod (fun i _ ↦ (htruth i).ne'),Real.log_prod (fun i _ ↦ (hp i).ne')] at hlog
  let q (i : Fin n) := Real.sqrt (density (x i) p.1 p.2/truthDensity α (x i))
  have hq (i : Fin n) : 0 < q i := Real.sqrt_pos.mpr (div_pos (hp i) (htruth i))
  have hl (i : Fin n) : Real.log (q i) =
      (Real.log (density (x i) p.1 p.2) - Real.log (truthDensity α (x i)))/2 := by
    unfold q
    rw [Real.log_sqrt (div_nonneg (hp i).le (htruth i).le),
      Real.log_div (hp i).ne' (htruth i).ne']
  have hsum : 0 ≤ ∑ i, Real.log (q i) := by
    simp_rw [hl, div_eq_mul_inv, ← Finset.sum_mul, Finset.sum_sub_distrib]
    positivity
  have hh := Finset.sum_le_sum (fun i (_ : i ∈ Finset.univ) ↦ Real.log_le_sub_one_of_pos (hq i))
  rw [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,mul_one] at hh
  change (n:ℝ) ≤ ∑ i, q i
  linarith

theorem global_sqrt_ratio_sum {n : ℕ} (x : Fin n → ℝ) {α : ℝ} (hα : 1 < α)
    (hx : ∀ i, 0 < x i ∧ x i < 1) {p : ℝ × ℝ}
    (hmax : IsMaxOn (fitLikelihood x) fitDomain p) :
    (n:ℝ) ≤ ∑ i, Real.sqrt (density (x i) p.1 p.2/truthDensity α (x i)) :=
  global_sqrt_ratio_sum_one_le x hα.le hx hmax

/-- The cross Hessian is small relative to the singular endpoint Hessian:
split off the small fraction of observations near the truth edge. -/
theorem cross_hessian_split {n : ℕ} (x : Fin n → ℝ) {a δ : ℝ}
    (hδ : 0 < δ) (ha : |a-1| ≤ δ/2) (ha0 : 1/2 ≤ a)
    (hf : ∀ i, x i < a) :
    let m := ((Finset.univ : Finset (Fin n)).filter (fun i ↦ 1-x i < δ)).card
    ((n:ℝ)/a - ∑ i, (a-x i)⁻¹)^2 ≤
      4*(m:ℝ)*(∑ i, ((a-x i)⁻¹)^2)+(8+16/δ^2)*(n:ℝ)^2 := by
  classical
  dsimp only
  let S := (Finset.univ : Finset (Fin n)).filter (fun i ↦ 1-x i < δ)
  let T := (Finset.univ : Finset (Fin n)).filter (fun i ↦ ¬1-x i < δ)
  let y (i : Fin n) := (a-x i)⁻¹
  let Q := ∑ i, (y i)^2
  let V := ∑ i, y i
  let A := ∑ i ∈ S, y i
  let B := ∑ i ∈ T, y i
  have hy (i : Fin n) : 0 ≤ y i := inv_nonneg.mpr (sub_nonneg.mpr (hf i).le)
  have hA : A^2 ≤ (S.card:ℝ)*Q := by
    dsimp [A]
    have hh := sq_sum_le_card_mul_sum_sq (s:=S) (f:=y)
    exact hh.trans (mul_le_mul_of_nonneg_left
      (Finset.sum_le_sum_of_subset_of_nonneg (Finset.subset_univ _) (fun i _ _ ↦ sq_nonneg _))
      (Nat.cast_nonneg _))
  have hB0 : 0 ≤ B := Finset.sum_nonneg (fun i _ ↦ hy i)
  have hB : B ≤ 2*(n:ℝ)/δ := by
    dsimp [B]
    calc
      _ ≤ ∑ i ∈ T, 2/δ := by
        apply Finset.sum_le_sum
        intro i hi
        have hi' : δ ≤ 1-x i := le_of_not_gt (Finset.mem_filter.mp hi).2
        have hh : δ/2 ≤ a-x i := by linarith [(abs_le.mp ha).1]
        have hb := (inv_le_inv₀ (sub_pos.mpr (hf i)) (by positivity : 0 < δ/2)).mpr hh
        simpa [y,div_eq_mul_inv,mul_comm] using hb
      _ = (T.card:ℝ)*(2/δ) := by simp
      _ ≤ _ := by
        have hcard : (T.card:ℝ) ≤ n := by
          exact_mod_cast (show T.card ≤ n by simpa using Finset.card_le_univ T)
        have hh := mul_le_mul_of_nonneg_right hcard (by positivity : 0 ≤ 2/δ)
        convert hh using 1 <;> ring
  have hV : V = A+B := by
    dsimp [V,A,B,S,T]
    exact (Finset.sum_filter_add_sum_filter_not _ (fun i ↦ 1-x i<δ) y).symm
  have hBsq : B^2 ≤ (2*(n:ℝ)/δ)^2 := pow_le_pow_left₀ hB0 hB 2
  have hVsq : V^2 ≤ 2*(S.card:ℝ)*Q+8*(n:ℝ)^2/δ^2 := by
    rw [hV]
    have h : (A+B)^2 ≤ 2*A^2+2*B^2 := by nlinarith [sq_nonneg (A-B)]
    calc
      _ ≤ _ := h
      _ ≤ 2*((S.card:ℝ)*Q)+2*(2*(n:ℝ)/δ)^2 := by linarith
      _ = _ := by ring
  have ha' : 0 < a := by linarith
  have hna : (n:ℝ)/a ≤ 2*n := (div_le_iff₀ ha').mpr (by
    nlinarith [mul_le_mul_of_nonneg_left ha0 (Nat.cast_nonneg n : (0:ℝ) ≤ n)])
  have hnasq := pow_le_pow_left₀ (div_nonneg (Nat.cast_nonneg n) ha'.le) hna 2
  change ((n:ℝ)/a-V)^2 ≤ 4*(S.card:ℝ)*Q+(8+16/δ^2)*(n:ℝ)^2
  have h : ((n:ℝ)/a-V)^2 ≤ 2*((n:ℝ)/a)^2+2*V^2 := by
    nlinarith [sq_nonneg ((n:ℝ)/a+V)]
  calc
    _ ≤ _ := h
    _ ≤ 2*(2*(n:ℝ))^2+2*(2*(S.card:ℝ)*Q+8*(n:ℝ)^2/δ^2) := by linarith
    _ = _ := by ring

set_option maxHeartbeats 800000 in
/-- Uniform Hessian bounds on a deterministic small box: the endpoint
curvature per observation can be arbitrarily large while the scaled
Schur ratio can be arbitrarily small. -/
theorem uniform_hessian_schur {α : ℝ} (hα : 1 < α) (hα2 : α < 2)
    {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P (powerBetaLaw α)) {H η : ℝ} (hH : 0 < H) (hη : 0 < η) :
    ∃ δ > 0, ∃ ρ > 0, ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ a β : ℝ,
      |a-1| ≤ δ → |β-α| ≤ ρ → (∀ i : Fin n, s.obs i ω < a) →
      let A := (β-1)*(∑ i : Fin n, ((a-s.obs i ω)⁻¹)^2)-β*(n:ℝ)/a^2
      let B := (n:ℝ)/a-(∑ i : Fin n, (a-s.obs i ω)⁻¹)
      H*(n:ℝ) ≤ A ∧ B^2 ≤ η*(n:ℝ)*A := by
  let := powerBetaLaw_probability (show 0 < α by linarith)
  let k := (α-1)/2
  let M := α+1
  have hk : 0 < k := by dsimp [k]; linarith
  have hM : 0 < M := by dsimp [M]; linarith
  have hpow : Tendsto (fun d : ℝ ↦ d^α) (𝓝[>] 0) (𝓝 0) := by
    have h : Tendsto (fun d : ℝ ↦ d^α) (𝓝[>] 0) (𝓝 (0^α)) :=
      (Real.continuousAt_rpow_const 0 α (Or.inr (by linarith))).tendsto.mono_left
        nhdsWithin_le_nhds
    simpa [Real.zero_rpow (show α ≠ 0 by linarith)] using h
  have hdpos : ∀ᶠ d : ℝ in 𝓝[>] 0, 0 < d := self_mem_nhdsWithin
  have hdsmall : ∀ᶠ d : ℝ in 𝓝[>] 0, d < 1 := nhdsWithin_le_nhds (Iio_mem_nhds (by norm_num))
  obtain ⟨d,hd,hds,hdpow⟩ := (hdpos.and (hdsmall.and
    (hpow.eventually (Iio_mem_nhds (show 0 < η*k/32 from by positivity))))).exists
  have hdpow' : d^α < η*k/16 := by
    change d^α < η*k/32 at hdpow
    have hh : 0 < η*k := mul_pos hη hk
    linarith
  let L := max (2*(4*M+H)/k) (2*(4*M+2*(8+16/d^2)/η)/k)
  have hL : 0 < L := (by positivity : 0 < 2*(4*M+H)/k).trans_le (le_max_left _ _)
  obtain ⟨δ₀,hδ₀,hδsmall,hcross⟩ := uniform_cross_gap_lln hα hα2 s L
  let δ := min δ₀ (d/2)
  let ρ := min k 1
  have hδ : 0 < δ := lt_min hδ₀ (by positivity)
  have hρ : 0 < ρ := lt_min hk one_pos
  refine ⟨δ,hδ,ρ,hρ,?_⟩
  let S : Set ℝ := {x | 1-x < d}
  let f : ℝ → ℝ := S.indicator (fun _ ↦ 1)
  have hmS : MeasurableSet S := measurableSet_lt (by fun_prop : Measurable (fun x:ℝ ↦ 1-x)) measurable_const
  have hf : Measurable f := measurable_const.indicator hmS
  have hi : Integrable f (powerBetaLaw α) := (integrable_const _).indicator hmS
  have hmean : (∫ x, f x ∂powerBetaLaw α) = d^α := by
    rw [integral_indicator hmS,integral_const,smul_eq_mul,mul_one,measureReal_def,
      Measure.restrict_apply MeasurableSet.univ,univ_inter]
    change ((powerBetaLaw α) ((fun x : ℝ ↦ 1-x) ⁻¹' Iio d)).toReal = _
    rw [← Measure.map_apply (by fun_prop) measurableSet_Iio,reflected_distance_law,
      ← measureReal_def,distanceLaw_tail (by linarith) hd hds.le]
  have hsupp : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω ∧ s.obs i ω < 1 := by
    apply ae_all_iff.mpr
    intro i
    apply ((s.law i).ae_iff (p:=fun x : ℝ ↦ 0 < x ∧ x < 1) (by fun_prop)).mpr
    exact powerBetaLaw_support (by linarith)
  filter_upwards [hcross,hsupp,s.empiricalMean_tendsto_ae hf hi] with ω hw hx hlln
  rw [hmean] at hlln
  filter_upwards [hw,hlln.eventually (Iio_mem_nhds hdpow'),
    eventually_gt_atTop (0:ℕ)] with n hn hcnt hn0
  intro a β ha hβ hfa
  dsimp only
  let x (i : Fin n) := s.obs i ω
  let Q := ∑ i, ((a-x i)⁻¹)^2
  let A := (β-1)*Q-β*(n:ℝ)/a^2
  let B := (n:ℝ)/a-(∑ i, (a-x i)⁻¹)
  let m := ((Finset.univ : Finset (Fin n)).filter (fun i ↦ 1-x i<d)).card
  have hnR : 0 < (n:ℝ) := Nat.cast_pos.mpr hn0
  have ha0 : 1/2 ≤ a := by linarith [(abs_le.mp ha).1,min_le_right δ₀ (d/2)]
  have ha' : 0 < a := by linarith
  have hβlo : k ≤ β-1 := by
    have hh : |β-α| ≤ k := hβ.trans (min_le_left _ _)
    dsimp [k] at hh ⊢
    linarith [(abs_le.mp hh).1]
  have hβhi : β ≤ M := by dsimp [M]; linarith [(abs_le.mp hβ).2,min_le_right k (1:ℝ)]
  have hβpos : 0 < β := by linarith
  have hQ0 : 0 ≤ Q := Finset.sum_nonneg fun _ _ ↦ sq_nonneg _
  have hQ : L*(n:ℝ) ≤ Q := by
    have hh := hn a a (ha.trans (min_le_left _ _)) (ha.trans (min_le_left _ _)) hfa hfa
    apply hh.trans
    apply Finset.sum_le_sum
    intro i _
    rw [pow_two,← mul_inv_rev,← one_div]
    exact div_le_div_of_nonneg_right (hx i).2.le
      (mul_nonneg (sub_nonneg.mpr (hfa i).le) (sub_nonneg.mpr (hfa i).le))
  have hna : β*(n:ℝ)/a^2 ≤ 4*M*n := by
    apply (div_le_iff₀ (sq_pos_of_ne_zero ha'.ne')).mpr
    have h1 := mul_le_mul_of_nonneg_right hβhi hnR.le
    have h2 : (1/2:ℝ)^2 ≤ a^2 := pow_le_pow_left₀ (by norm_num) ha0 2
    nlinarith [mul_le_mul_of_nonneg_left h2 (show 0 ≤ 4*M*n from by positivity)]
  have hAlo : k*Q-4*M*n ≤ A := by
    dsimp [A]
    linarith [mul_le_mul_of_nonneg_right hβlo hQ0]
  have hQ' : 2*(4*M+H)/k*(n:ℝ) ≤ Q :=
    (mul_le_mul_of_nonneg_right (le_max_left _ _) hnR.le).trans hQ
  have hQ'' : 2*(4*M+2*(8+16/d^2)/η)/k*(n:ℝ) ≤ Q :=
    (mul_le_mul_of_nonneg_right (le_max_right _ _) hnR.le).trans hQ
  have hQH : 2*(4*M+H)*(n:ℝ) ≤ k*Q := by
    calc _ = k*(2*(4*M+H)/k*(n:ℝ)) := by field_simp [hk.ne']
         _ ≤ _ := mul_le_mul_of_nonneg_left hQ' hk.le
  have hQF : 2*(4*M+2*(8+16/d^2)/η)*(n:ℝ) ≤ k*Q := by
    calc _ = k*(2*(4*M+2*(8+16/d^2)/η)/k*(n:ℝ)) := by
           field_simp [hk.ne',hη.ne',hd.ne']
         _ ≤ _ := mul_le_mul_of_nonneg_left hQ'' hk.le
  have hAhalf : k/2*Q ≤ A := by nlinarith
  have hAH : H*(n:ℝ) ≤ A := by
    have hh : 0 ≤ 4*M*(n:ℝ)+H*n := by positivity
    nlinarith
  have hAfar : 2*(8+16/d^2)/η*(n:ℝ) ≤ A := by
    have hh : 0 ≤ 4*M*(n:ℝ)+2*(8+16/d^2)/η*n := by positivity
    linarith
  have hmc : (m:ℝ) ≤ (η*k/16)*(n:ℝ) := by
    have he : empiricalMean s f n ω = (n:ℝ)⁻¹*(m:ℝ) := by
      unfold empiricalMean
      rw [smul_eq_mul,← Fin.sum_univ_eq_sum_range]
      congr 1
      dsimp [m]
      have hh : (∑ i : Fin n, f (s.obs i ω)) = ∑ i ∈ Finset.univ.filter (fun i : Fin n ↦ 1-x i<d), (1:ℝ) := by
        rw [Finset.sum_filter]
        apply Finset.sum_congr rfl
        intro i _
        by_cases h : 1-x i<d <;> simp [f,S,x,h]
      rw [hh]
      simp
    change empiricalMean s f n ω < η*k/16 at hcnt
    rw [he,← div_eq_inv_mul] at hcnt
    exact (div_lt_iff₀ hnR).mp hcnt |>.le
  refine ⟨hAH,?_⟩
  have hsplit := cross_hessian_split x hd (ha.trans (min_le_right _ _)) ha0 hfa
  change B^2 ≤ 4*(m:ℝ)*Q+(8+16/d^2)*(n:ℝ)^2 at hsplit
  have hnear : 4*(m:ℝ)*Q ≤ η/2*(n:ℝ)*A := by
    have h1 := mul_le_mul_of_nonneg_right hmc (show 0 ≤ 4*Q from by positivity)
    have h2 := mul_le_mul_of_nonneg_left hAhalf (show 0 ≤ η/2*(n:ℝ) from by positivity)
    nlinarith
  have hfar : (8+16/d^2)*(n:ℝ)^2 ≤ η/2*(n:ℝ)*A := by
    calc _ = (η/2*(n:ℝ))*(2*(8+16/d^2)/η*(n:ℝ))  := by field_simp [hη.ne',hd.ne']
         _ ≤ _ := mul_le_mul_of_nonneg_left hAfar (by positivity)
  exact hsplit.trans (by linarith)

/-- The negative joint Hessian is uniformly positive definite on a
fixed small feasible box with probability tending to one (indeed
almost surely eventually). -/
theorem uniform_hessian_positive {α : ℝ} (hα : 1 < α) (hα2 : α < 2)
    {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P (powerBetaLaw α)) :
    ∃ δ > 0, ∃ ρ > 0, ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ a β : ℝ,
      |a-1| ≤ δ → |β-α| ≤ ρ → (∀ i : Fin n, s.obs i ω < a) →
      ∀ u v : ℝ, u ≠ 0 ∨ v ≠ 0 →
      let A := (β-1)*(∑ i : Fin n, ((a-s.obs i ω)⁻¹)^2)-β*(n:ℝ)/a^2
      let B := (n:ℝ)/a-(∑ i : Fin n, (a-s.obs i ω)⁻¹)
      0 < A*u^2+2*B*u*v+((n:ℝ)/β^2)*v^2 := by
  let M := α+1
  have hM : 0 < M := by dsimp [M]; linarith
  let η := 1/(2*M^2)
  have hη : 0 < η := by dsimp [η]; positivity
  obtain ⟨δ,hδ,ρ,hρ,h⟩ := uniform_hessian_schur hα hα2 s (H:=1) (η:=η) one_pos hη
  let ρ' := min ρ (min 1 ((α-1)/2))
  have hρ' : 0 < ρ' := lt_min hρ (lt_min one_pos (by linarith))
  refine ⟨δ,hδ,ρ',hρ',?_⟩
  filter_upwards [h] with ω hw
  filter_upwards [hw,eventually_gt_atTop (0:ℕ)] with n hn hn0
  intro a β ha hβ hf u v huv
  obtain ⟨hA,hB⟩ := hn a β ha (hβ.trans (min_le_left _ _)) hf
  let A := (β-1)*(∑ i : Fin n, ((a-s.obs i ω)⁻¹)^2)-β*(n:ℝ)/a^2
  let B := (n:ℝ)/a-(∑ i : Fin n, (a-s.obs i ω)⁻¹)
  have hA' : 0 < A := (by positivity : 0 < 1*(n:ℝ)).trans_le hA
  have hβlo : 1 < β := by
    have hh : |β-α| ≤ (α-1)/2 := hβ.trans ((min_le_right _ _).trans (min_le_right _ _))
    linarith [(abs_le.mp hh).1]
  have hβhi : β ≤ M := by
    have hh : |β-α| ≤ 1 := hβ.trans ((min_le_right _ _).trans (min_le_left _ _))
    dsimp [M]; linarith [(abs_le.mp hh).2]
  have hβsq : β^2 ≤ M^2 := pow_le_pow_left₀ (by linarith) hβhi 2
  have hηsmall : η < (β^2)⁻¹ := by
    have hb := (inv_le_inv₀ (sq_pos_of_ne_zero hM.ne') (sq_pos_of_ne_zero (by linarith : β≠0))).mpr hβsq
    apply lt_of_lt_of_le _ hb
    dsimp [η]
    rw [← one_div]
    exact div_lt_div_of_pos_left one_pos (sq_pos_of_ne_zero hM.ne') (by nlinarith [sq_pos_of_ne_zero hM.ne'])
  have hdet : B^2 < A*((n:ℝ)/β^2) := by
    apply lt_of_le_of_lt hB
    have hh := mul_lt_mul_of_pos_right (mul_lt_mul_of_pos_right hηsmall (Nat.cast_pos.mpr hn0)) hA'
    convert hh using 1 <;> ring
  exact schur_positive hA' hdet huv

/-- The fixed interior band has strictly positive truth probability. -/
theorem truth_band_mass {α : ℝ} (hα : 0 < α) :
    (powerBetaLaw α).real (Ioi (1/2:ℝ)) = (1/2:ℝ)^α := by
  rw [powerBetaLaw, measureReal_def, Measure.map_apply (by fun_prop) measurableSet_Ioi]
  have he : (fun d : ℝ ↦ 1-d) ⁻¹' Ioi (1/2:ℝ) = Iio (1/2:ℝ) := by
    ext d
    simp only [mem_preimage, mem_Ioi, mem_Iio]
    constructor <;> intro h <;> linarith
  rw [he, ← measureReal_def, distanceLaw_tail hα (by norm_num) (by norm_num)]

/-- Shape score at fixed endpoint, with inverse Fisher information α². -/
theorem shape_score_information {α : ℝ} (hα : 0 < α) :
    (∫ x, α⁻¹ + Real.log (1-x) ∂powerBetaLaw α) = 0 ∧
    Var[fun x ↦ α⁻¹ + Real.log (1-x); powerBetaLaw α] = (α^2)⁻¹ := by
  let := powerBetaLaw_probability hα
  obtain ⟨hl, hm, hv⟩ := logDistance_moments hα
  have hE : (fun x : ℝ ↦ α⁻¹ + Real.log (1-x)) =
      fun x ↦ α⁻¹ - (-Real.log (1-x)) := by
    funext x
    ring
  rw [hE]
  constructor
  · rw [integral_sub (integrable_const _) (hl.integrable (by norm_num)), integral_const, hm]
    simp
  · rw [variance_const_sub hl.aestronglyMeasurable, hv]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {α : ℝ}

/-- A measurable endpoint oracle using measurable versions of observations. -/
noncomputable def endpointOracle (s : IIDSample P (powerBetaLaw α)) :
    EstimatorSequence Ω ℝ where
  estimate n ω := fit α (fun i : Fin n ↦ (s.law i).aemeasurable.mk (s.obs i) ω)
  measurable_estimate n := (measurable_fit α).comp
    (Measurable.of_eval fun i : Fin n ↦ (s.law i).aemeasurable.measurable_mk)

theorem endpointOracle_limit (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n ω ↦ endpointScale α n * ((endpointOracle s).estimate n ω-1))
      atTop (poissonRoot α) (fun _ ↦ P) (poissonLaw α) := by
  apply powerBeta_mle_limit hα hα2 s
  intro n hn
  have hEq : ∀ᵐ ω ∂P, ∀ i : Fin n,
      s.obs i ω = (s.law i).aemeasurable.mk (s.obs i) ω :=
    ae_all_iff.mpr fun i ↦ (s.law i).aemeasurable.ae_eq_mk
  have hPos : ∀ᵐ ω ∂P, ∀ i : Fin n, 0 < s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    apply (s.law i).ae_iff (by fun_prop) |>.mpr
    filter_upwards [powerBetaLaw_support (show 0 < α by linarith)] with x hx
    exact hx.1
  filter_upwards [hEq, hPos] with ω he hp
  have he' : (endpointOracle s).estimate n ω = fit α (fun i : Fin n ↦ s.obs i ω) := by
    change fit α (fun i : Fin n ↦ (s.law i).aemeasurable.mk (s.obs i) ω) = _
    congr 1
    funext i
    exact (he i).symm
  rw [he', likelihood_max_iff hn hα _ hp]
  exact fit_root hn hα _ hp

/-- Gaussian oracle for the shape with the true endpoint held. -/
noncomputable def shapeOracle (s : IIDSample P (powerBetaLaw α)) : ℕ → Ω → ℝ :=
  fun n ω ↦ (empiricalMean (logSample s) id n ω)⁻¹

theorem shapeOracle_limit (hα : 0 < α) (s : IIDSample P (powerBetaLaw α)) :
    TendstoInDistribution (rootNError (shapeOracle s) α) atTop id (fun _ ↦ P)
      (gaussianReal 0 (α^2).toNNReal) := by
  let A := empiricalMean (logSample s) id
  let R := gaussianReal 0 ((α^2)⁻¹ : ℝ).toNNReal
  have hA := Threshold.exponential_mean_limit hα (logSample s)
  have hm (n : ℕ) : AEMeasurable (A n) P :=
    (Finset.aemeasurable_fun_sum _ fun i _ ↦ ((logSample s).law i).aemeasurable).const_mul _
  let m : EstimatorSequence Ω ℝ := ⟨fun n ↦ (hm n).mk _,fun n ↦ (hm n).measurable_mk⟩
  have hM : TendstoInDistribution (rootNError m.estimate α⁻¹) atTop id (fun _ ↦ P) R := by
    refine hA.congr (fun n ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
    filter_upwards [(hm n).ae_eq_mk] with ω hw
    change Real.sqrt (n:ℝ) • (A n ω - α⁻¹) = Real.sqrt (n:ℝ) • ((hm n).mk (A n) ω - α⁻¹)
    rw [← hw]
  have hd := (hasDerivAt_id α⁻¹).inv (inv_ne_zero hα.ne')
  have hder : HasDerivAt (fun t : ℝ ↦ t⁻¹) (-(α^2)) α⁻¹ := by
    convert hd using 1 <;> simp [Pi.inv_def, div_eq_mul_inv, inv_pow]
  let D : ℝ →L[ℝ] ℝ := ContinuousLinearMap.smulRight (1 : ℝ →L[ℝ] ℝ) (-(α^2))
  have hD (x : ℝ) : D x = -(α^2)*x := by
    simp [D, ContinuousLinearMap.smulRight_apply, mul_comm]
  have hmap : R.map D = gaussianReal 0 (α^2).toNNReal := by
    change R.map (fun x ↦ D x) = _
    simp_rw [hD]
    dsimp [R]
    rw [gaussianReal_map_const_mul, mul_zero]
    congr 1
    apply NNReal.eq
    simp [Real.toNNReal_of_nonneg (show 0 ≤ (α^2)⁻¹ by positivity), sq_nonneg]
    field_simp
  have hd' : HasFDerivAt (fun t : ℝ ↦ t⁻¹) D α⁻¹ := hder.hasFDerivAt
  have hlim := Reparam.delta_method hd' measurable_inv hM
  rw [inv_inv] at hlim
  have hlim' : TendstoInDistribution (rootNError (fun n ↦ (fun t : ℝ ↦ t⁻¹) ∘ m.estimate n) α)
      atTop id (fun _ ↦ P) (gaussianReal 0 (α^2).toNNReal) := by
    refine ⟨hlim.forall_aemeasurable, measurable_id.aemeasurable, ?_⟩
    simpa only [inv_inv, Function.comp_id, hmap, Measure.map_id] using hlim.tendsto
  refine hlim'.congr (fun n ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  filter_upwards [(hm n).ae_eq_mk] with ω hw
  change Real.sqrt (n:ℝ) • (((hm n).mk (A n) ω)⁻¹ - α) = Real.sqrt (n:ℝ) • ((A n ω)⁻¹ - α)
  rw [← hw]

/-- Full-domain exact global maximization, with no assumed negative
shape for the estimator. The truth is expressed in normalized units. -/
@[expose] def GlobalFits (s : IIDSample P (powerBetaLaw α))
    (m : EstimatorSequence Ω (ℝ × ℝ)) : Prop :=
  ∀ n > 0, ∀ᵐ ω ∂P, m.estimate n ω ∈ fitDomain ∧
    IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i ω)) fitDomain (m.estimate n ω)

noncomputable def endpointEstimate (m : EstimatorSequence Ω (ℝ × ℝ)) (n : ℕ) (ω : Ω) :=
  (chart (m.estimate n ω)).1

noncomputable def shapeEstimate (m : EstimatorSequence Ω (ℝ × ℝ)) (n : ℕ) (ω : Ω) :=
  (chart (m.estimate n ω)).2

theorem endpointEstimate_measurable (m : EstimatorSequence Ω (ℝ × ℝ)) (n : ℕ) :
    Measurable (endpointEstimate m n) := by
  unfold endpointEstimate chart
  exact ((m.measurable_estimate n).fst.neg.div (m.measurable_estimate n).snd)

theorem shapeEstimate_measurable (m : EstimatorSequence Ω (ℝ × ℝ)) (n : ℕ) :
    Measurable (shapeEstimate m n) := by
  unfold shapeEstimate chart
  exact measurable_const.div (m.measurable_estimate n).snd

/-- Log of the truth density on the almost-sure positive support. -/
@[expose] noncomputable def truthLog (α x : ℝ) :=
  Real.log α+(α-1)*Real.log (1-x)

theorem truthLog_integrable_one_le (hα : 1 ≤ α) :
    Integrable (truthLog α) (powerBetaLaw α) := by
  let := powerBetaLaw_probability (show 0 < α by linarith)
  have hi := (logDistance_moments (show 0 < α by linarith)).1.integrable (by norm_num)
  convert (integrable_const (Real.log α)).add (hi.neg.const_mul (α-1)) using 1
  funext x
  simp [truthLog, Pi.add_apply, Pi.neg_apply]

theorem truthLog_integrable (hα : 1 < α) :
    Integrable (truthLog α) (powerBetaLaw α) :=
  truthLog_integrable_one_le hα.le

theorem truthLog_eq_one_le {α x : ℝ} (hα : 1 ≤ α) (hx : 0 < x ∧ x < 1) :
    Real.log (density x (unchart 1 α).1 (unchart 1 α).2) = truthLog α x := by
  have hp : 0 < α := by linarith
  unfold unchart
  rw [density_chart_one_le (by norm_num : 0 < (1:ℝ)) hα hx.1.le hx.2]
  simp only [div_one, truthLog]
  rw [Real.log_mul hp.ne' (Real.rpow_pos_of_pos (sub_pos.mpr hx.2) _).ne',
    Real.log_rpow (sub_pos.mpr hx.2)]

theorem truthLog_eq {α x : ℝ} (hα : 1 < α) (hx : 0 < x ∧ x < 1) :
    Real.log (density x (unchart 1 α).1 (unchart 1 α).2) = truthLog α x :=
  truthLog_eq_one_le hα.le hx

/-- Full-domain global maximizers are eventually in a fixed deterministic
compact box almost surely. No compactification or KL separation is
used for this escape exclusion step. -/
theorem global_compact_containment_one_le (hα : 1 ≤ α)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m) :
    ∃ lo hi K : ℝ, 0 < lo ∧ 0 < hi ∧ 0 < K ∧
      ∀ᵐ ω ∂P, ∀ᶠ n in atTop, m.estimate n ω ∈ Icc lo hi ×ˢ Icc (-1) K := by
  let ν := powerBetaLaw α
  let := powerBetaLaw_probability (show 0 < α by linarith)
  let band : ℝ → ℝ := (Ioi (1/2:ℝ)).indicator (fun _ ↦ 1)
  have hb : Measurable band := measurable_const.indicator measurableSet_Ioi
  have hbi : Integrable band ν := (integrable_const _).indicator measurableSet_Ioi
  have hmass : (∫ x, band x ∂ν) = (1/2:ℝ)^α := by
    rw [integral_indicator measurableSet_Ioi, integral_const]
    simp only [smul_eq_mul, mul_one]
    rw [measureReal_def, Measure.restrict_apply MeasurableSet.univ, univ_inter, ← measureReal_def]
    exact truth_band_mass (by linarith)
  have hmasspos : 0 < ∫ x, band x ∂ν := by rw [hmass]; positivity
  let L := ((∫ x, -Real.log x ∂ν) - (∫ x, truthLog α x ∂ν)+1)/(∫ x, band x ∂ν)
  let g : ℝ → ℝ := fun x ↦ -Real.log x - L*band x
  have hg : Measurable g := Real.measurable_log.neg.sub (hb.const_mul _)
  have hgi : Integrable g ν := (log_excess_integrable_one_le hα).neg.sub (hbi.const_mul _)
  have hgap : (∫ x, g x ∂ν) < ∫ x, truthLog α x ∂ν := by
    dsimp [g]
    have hlog : Integrable (fun x : ℝ ↦ -Real.log x) ν := (log_excess_integrable_one_le hα).neg
    rw [integral_sub hlog (hbi.const_mul L), integral_const_mul]
    have he : L*(∫ x, band x ∂ν) =
        (∫ x, -Real.log x ∂ν) - (∫ x, truthLog α x ∂ν)+1 := by
      dsimp [L]
      field_simp [hmasspos.ne']
    linarith
  obtain ⟨lo,hi,K,hlo,hhi,hK,hescape⟩ := escape_envelope (by norm_num : 0 < (1/2:ℝ)) L
  refine ⟨lo,hi,K,hlo,hhi,hK,?_⟩
  have hsupport : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω ∧ s.obs i ω < 1 := by
    apply ae_all_iff.mpr
    intro i
    apply ((s.law i).ae_iff (p := fun x : ℝ ↦ 0 < x ∧ x < 1) (by fun_prop)).mpr
    exact powerBetaLaw_support (by linarith)
  have hmax : ∀ᵐ ω ∂P, ∀ n > 0, m.estimate n ω ∈ fitDomain ∧
      IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i ω)) fitDomain (m.estimate n ω) := by
    apply ae_all_iff.mpr
    intro n
    by_cases hn : 0 < n
    · exact (hm n hn).mono fun ω hw _ ↦ hw
    · exact ae_of_all _ fun ω h ↦ (hn h).elim
  filter_upwards [hsupport,hmax,s.empiricalMean_tendsto_ae hg hgi,
    s.empiricalMean_tendsto_ae (show Measurable (truthLog α) by unfold truthLog; fun_prop)
      (truthLog_integrable_one_le hα)] with ω hw hmax hgω htω
  filter_upwards [eventually_gt_atTop (0:ℕ),hgω.eventually_lt htω hgap] with n hn hlt
  let p := m.estimate n ω
  have hp := (hmax n hn).1
  have hmax' := (hmax n hn).2
  by_contra hbad
  have hesc : p.1 < lo ∨ hi < p.1 ∨ K < p.2 := by
    by_cases h1 : lo ≤ p.1
    · by_cases h2 : p.1 ≤ hi
      · right; right
        by_contra! h3
        exact hbad ⟨⟨h1,h2⟩,⟨hp.2,h3⟩⟩
      · exact Or.inr (Or.inl (lt_of_not_ge h2))
    · exact Or.inl (lt_of_not_ge h1)
  have hprod : fitLikelihood (fun i : Fin n ↦ s.obs i ω) (unchart 1 α) ≤
      fitLikelihood (fun i : Fin n ↦ s.obs i ω) p :=
    hmax' (unchart_mem_one_le (by norm_num : 0 < (1:ℝ)) hα)
  have hpositive : 0 < fitLikelihood (fun i : Fin n ↦ s.obs i ω) p := by
    apply lt_of_lt_of_le _ hprod
    rw [fitLikelihood_chart_one_le _ (by norm_num : 0 < (1:ℝ)) hα
      (fun i ↦ (hw i).1.le) (fun i ↦ (hw i).2)]
    exact Real.exp_pos _
  have hpos (i : Fin n) : 0 < density (s.obs i ω) p.1 p.2 := by
    have hh := density_nonneg (s.obs i ω) p.1 p.2
    by_contra! h
    have hz : density (s.obs i ω) p.1 p.2 = 0 := le_antisymm h hh
    have hz' : fitLikelihood (fun i : Fin n ↦ s.obs i ω) p = 0 :=
      Finset.prod_eq_zero (Finset.mem_univ i) hz
    linarith
  have htpos (i : Fin n) : 0 < density (s.obs i ω) (unchart 1 α).1 (unchart 1 α).2 := by
    unfold unchart
    rw [density_chart_one_le (by norm_num : 0 < (1:ℝ)) hα (hw i).1.le (hw i).2]
    exact mul_pos (div_pos (by linarith) (by norm_num))
      (Real.rpow_pos_of_pos (div_pos (sub_pos.mpr (hw i).2) (by norm_num)) _)
  have hcompare := Real.log_le_log (Finset.prod_pos fun i _ ↦ htpos i) hprod
  unfold fitLikelihood at hcompare
  rw [Real.log_prod (fun i _ ↦ (htpos i).ne'), Real.log_prod (fun i _ ↦ (hpos i).ne')] at hcompare
  simp_rw [truthLog_eq_one_le hα (hw _)] at hcompare
  have hpoint (i : Fin n) : Real.log (density (s.obs i ω) p.1 p.2) ≤ g (s.obs i ω) := by
    by_cases hb' : 1/2 < s.obs i ω
    · have hbound := hescape (s.obs i ω) p.1 p.2 hb'.le (hw i).2.le hp.1 hesc
      have hh := Real.log_le_log (hpos i) hbound
      rw [Real.log_div (Real.exp_pos _).ne' (hw i).1.ne',Real.log_exp] at hh
      dsimp [g,band]
      rw [indicator_of_mem (show s.obs i ω ∈ Ioi (1/2:ℝ) from hb')]
      linarith
    · have hh := Real.log_le_log (hpos i) (density_le_inv_excess (hw i).1 hp.1)
      rw [Real.log_inv] at hh
      dsimp [g,band]
      rw [indicator_of_notMem (show s.obs i ω ∉ Ioi (1/2:ℝ) from hb')]
      simpa using hh
  have hsum := hcompare.trans (Finset.sum_le_sum (fun i _ ↦ hpoint i))
  have hmean : empiricalMean s (truthLog α) n ω ≤ empiricalMean s g n ω := by
    unfold empiricalMean
    simp only [smul_eq_mul]
    rw [← Fin.sum_univ_eq_sum_range, ← Fin.sum_univ_eq_sum_range]
    exact mul_le_mul_of_nonneg_left hsum (by positivity)
  exact (not_lt_of_ge hmean) hlt

theorem global_compact_containment (hα : 1 < α)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m) :
    ∃ lo hi K : ℝ, 0 < lo ∧ 0 < hi ∧ 0 < K ∧
      ∀ᵐ ω ∂P, ∀ᶠ n in atTop, m.estimate n ω ∈ Icc lo hi ×ˢ Icc (-1) K :=
  global_compact_containment_one_le hα.le s m hm

/-- Consistency is preserved by a chart continuous at the truth. -/
theorem consistent_map_real {T : Type*} [NormedAddCommGroup T] [NormedSpace ℝ T]
    {X : ℕ → Ω → T} {t : T} {f : T → ℝ}
    (h : Consistent P X t) (hf : ContinuousAt f t) :
    Consistent P (fun n ω ↦ f (X n ω)) (f t) := by
  rw [Consistent, tendstoInMeasure_iff_dist] at h ⊢
  intro ε hε
  obtain ⟨δ,hδ,hδf⟩ := Metric.continuousAt_iff.mp hf ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (h δ hδ)
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro ω hw
  change δ ≤ dist (X n ω) t
  by_contra! hh
  exact (not_lt_of_ge hw) (hδf hh)

theorem chart_consistent_one_le (hα : 1 ≤ α) (m : EstimatorSequence Ω (ℝ × ℝ))
    (h : Consistent P m.estimate (unchart 1 α)) :
    Consistent P (endpointEstimate m) 1 ∧ Consistent P (shapeEstimate m) α := by
  have h0 : (unchart 1 α).2 ≠ 0 := by
    unfold unchart
    exact div_ne_zero (by norm_num) (by linarith)
  have hc1 : ContinuousAt (fun p : ℝ × ℝ ↦ -p.1/p.2) (unchart 1 α) :=
    continuous_fst.continuousAt.neg.div continuous_snd.continuousAt h0
  have hc2 : ContinuousAt (fun p : ℝ × ℝ ↦ -1/p.2) (unchart 1 α) :=
    continuousAt_const.div continuous_snd.continuousAt h0
  have he := chart_inverse (a:=1) (show 0 < α by linarith)
  have ha := congrArg Prod.fst he
  have hs := congrArg Prod.snd he
  change -(unchart 1 α).1/(unchart 1 α).2 = 1 at ha
  change -1/(unchart 1 α).2 = α at hs
  have h1 := consistent_map_real h hc1
  have h2 := consistent_map_real h hc2
  change Consistent P (endpointEstimate m) (-(unchart 1 α).1/(unchart 1 α).2) at h1
  change Consistent P (shapeEstimate m) (-1/(unchart 1 α).2) at h2
  rw [ha] at h1
  rw [hs] at h2
  exact ⟨h1,h2⟩

theorem chart_consistent (hα : 1 < α) (m : EstimatorSequence Ω (ℝ × ℝ))
    (h : Consistent P m.estimate (unchart 1 α)) :
    Consistent P (endpointEstimate m) 1 ∧ Consistent P (shapeEstimate m) α :=
  chart_consistent_one_le hα.le m h

theorem unchart_chart {p : ℝ × ℝ} (h : p.2 ≠ 0) :
    unchart (chart p).1 (chart p).2 = p := by
  rcases p with ⟨σ,ξ⟩
  unfold unchart chart
  simp only at h ⊢
  congr 1 <;> field_simp [h]

/-- Direct deterministic bound for the fitted shape against the
known-endpoint oracle, using only the first inverse-distance mean. -/
theorem shape_plugin_bound {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {a β : ℝ} (ha : 0 < a) (hβ : 1 < β) (hx : ∀ i, 0 < x i ∧ x i < 1)
    (hf : ∀ i, x i < a) (he : endpointScore β x a = 0)
    (hs : (n:ℝ)/β + ∑ i, Real.log (a-x i) - n*Real.log a = 0) :
    let v := (-(n:ℝ)⁻¹ * (∑ i, Real.log (1-x i)))⁻¹
    |β-v| ≤ β * |v| * |a-1| *
      (β/((β-1)*a)+(n:ℝ)⁻¹*(∑ i, (1-x i)⁻¹)+(a⁻¹+1)) := by
  dsimp only
  let w := -(n:ℝ)⁻¹*(∑ i, Real.log (1-x i))
  have hw : 0 < w := by
    have hh : ∑ i, Real.log (1-x i) < 0 := by
      apply Finset.sum_neg
      · intro i _
        exact Real.log_neg (sub_pos.mpr (hx i).2) (by linarith [(hx i).1])
      · exact ⟨⟨0,hn⟩,Finset.mem_univ _⟩
    dsimp [w]
    exact mul_pos_of_neg_of_neg (neg_neg_of_pos (inv_pos.mpr (Nat.cast_pos.mpr hn))) hh
  have hbound := inverse_shape_plugin_bound hn x ha hβ hf (fun i ↦ (hx i).2) he hs
  have he' : β⁻¹ + (n:ℝ)⁻¹*(∑ i, Real.log (1-x i)) = β⁻¹-w := by dsimp [w]; ring
  rw [he'] at hbound
  change |β-w⁻¹| ≤ β * |w⁻¹| * |a-1| * _ 
  have hdiff : β-w⁻¹ = -(β*w⁻¹*(β⁻¹-w)) := by
    field_simp [hw.ne', (show β ≠ 0 by linarith)]
    ring
  rw [hdiff,abs_neg,abs_mul,abs_mul,abs_of_pos (show 0 < β by linarith)]
  exact (mul_le_mul_of_nonneg_left hbound (mul_nonneg (by linarith) (abs_nonneg _))).trans_eq (by ring)

/-- The regular rate divided by the endpoint rate vanishes. -/
theorem sqrt_div_endpointScale_limit {α : ℝ} (hα : 1 < α) (hα2 : α < 2) :
    Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)/endpointScale α n) atTop (𝓝 0) := by
  have hα' : 0 < α := by linarith
  have hp : 0 < α⁻¹-(1/2:ℝ) := by
    rw [← one_div, sub_pos]
    exact (div_lt_div_iff_of_pos_left one_pos (by norm_num) hα').mpr hα2
  have ht := (tendsto_rpow_neg_atTop hp).comp tendsto_natCast_atTop_atTop
  refine ht.congr' ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  change (n:ℝ)^(-(α⁻¹-1/2)) = Real.sqrt (n:ℝ)/endpointScale α n
  rw [Real.sqrt_eq_rpow, endpointScale, ← Real.rpow_sub (Nat.cast_pos.mpr hn)]
  congr 1
  ring

/-- A vanishing scale times a tight variable remains negligible even
when its pathwise bound holds only on events of asymptotic probability one. -/
theorem negligible_of_good_scaled_bound {X Y : ℕ → Ω → ℝ} {G : ℕ → Set Ω}
    {c : ℕ → ℝ} (hX : BoundedInProbability P X)
    (hc : Tendsto c atTop (𝓝 0)) (hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0))
    (hbound : ∀ᶠ n in atTop, ∀ᵐ ω ∂P, ω ∈ G n →
        ‖Y n ω‖ ≤ |c n| * ‖X n ω‖) :
    TendstoInMeasure P Y atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  simp only [sub_zero]
  refine tendsto_order.2 ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le,?_⟩
  intro η hη
  have hhalf : 0 < η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
  obtain ⟨R,hR,hRtail⟩ := hX (η/2) hhalf
  have hc' : Tendsto (fun n ↦ |c n| * (R+1)) atTop (𝓝 0) := by
    simpa using hc.abs.mul_const (R+1)
  filter_upwards [hRtail,hbound,hG.eventually (Iio_mem_nhds hhalf),
    hc'.eventually (Iio_mem_nhds hε)] with n hn hnb hg hscale
  have hsub : {ω | ε ≤ ‖Y n ω‖} ≤ᵐ[P] ((G n)ᶜ ∪ {ω | R < ‖X n ω‖}) := by
    filter_upwards [hnb] with ω hw
    intro hY
    by_cases hg' : ω ∈ G n
    · right
      by_contra! hR'
      have hr : ‖X n ω‖ ≤ R := le_of_not_gt hR'
      have h := (hw hg').trans (mul_le_mul_of_nonneg_left hr (abs_nonneg _))
      nlinarith
    · exact Or.inl hg'
  exact ((measure_mono_ae hsub).trans (measure_union_le _ _)).trans_lt
    (by simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hg hn)

/-- Strong-law consequences for the ordinary nuisance oracle and inverse-distance mean. -/
theorem shapeOracle_consistent (hα : 1 < α) (s : IIDSample P (powerBetaLaw α)) :
    Consistent P (shapeOracle s) α := by
  let := isProbabilityMeasure_expMeasure (show 0 < α by linarith)
  obtain ⟨hl,hm,_⟩ := Threshold.exponential_moments (show 0 < α by linarith)
  have ht := (logSample s).empiricalMean_tendsto_ae measurable_id (hl.integrable (by norm_num))
  simp only [id_eq] at ht
  rw [hm] at ht
  apply tendstoInMeasure_of_tendsto_ae
  · intro n
    unfold shapeOracle empiricalMean
    exact ((Finset.aemeasurable_fun_sum _ fun i _ ↦
      ((logSample s).law i).aemeasurable).const_mul _).inv.aestronglyMeasurable
  · filter_upwards [ht] with ω hw
    have h := hw.inv₀ (inv_ne_zero (show α ≠ 0 by linarith))
    simpa [shapeOracle, inv_inv] using h

theorem inverseMean_consistent (hα : 1 < α) (s : IIDSample P (powerBetaLaw α)) :
    Consistent P (empiricalMean s (fun x ↦ (1-x)⁻¹)) (α/(α-1)) := by
  apply tendstoInMeasure_of_tendsto_ae
  · intro n
    unfold empiricalMean
    exact ((Finset.aemeasurable_fun_sum _ fun i _ ↦
      (show Measurable (fun x : ℝ ↦ (1-x)⁻¹) by fun_prop).comp_aemeasurable
        (s.law i).aemeasurable).const_mul _).aestronglyMeasurable
  · exact truth_inverse_lln hα s

/-- With probability tending to one, a consistent global fit obeys
the two interior score equations and the shape plug-in bound with a
fixed deterministic constant. -/
theorem local_shape_oracle_bound (hα : 1 < α)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m) (hcons : Consistent P m.estimate (unchart 1 α)) :
    ∃ C > 0, ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ᶠ n in atTop, ∀ᵐ ω ∂P, ω ∈ G n →
        let a := endpointEstimate m n ω
        let β := shapeEstimate m n ω
        0 < a ∧ 1 < β ∧ (α-1)/2 ≤ β-1 ∧
        (∀ i : Fin n, 0 < s.obs i ω ∧ s.obs i ω < 1) ∧
        (∀ i : Fin n, s.obs i ω < a) ∧
        endpointScore β (fun i : Fin n ↦ s.obs i ω) a = 0 ∧
        |β-shapeOracle s n ω| ≤ C * |a-1| := by
  obtain ⟨ha,hβ⟩ := chart_consistent hα m hcons
  have ho := shapeOracle_consistent hα s
  have hI := inverseMean_consistent hα s
  let δ := min (1/2:ℝ) ((α-1)/2)
  have hδ : 0 < δ := lt_min (by norm_num) (by linarith)
  let I := empiricalMean s (fun x ↦ (1-x)⁻¹)
  let C := (α+1)^2*(4*(α+1)/(α-1) + α/(α-1)+1+3)
  have hC : 0 ≤ C := by dsimp [C]; positivity
  let G (n : ℕ) : Set Ω := {ω | |endpointEstimate m n ω-1| < δ ∧
    |shapeEstimate m n ω-α| < δ ∧ |shapeOracle s n ω-α| < 1 ∧
    |I n ω-α/(α-1)| < 1}
  have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    rw [Consistent, tendstoInMeasure_iff_norm] at ha hβ ho hI
    have ht := (((ha δ hδ).add (hβ δ hδ)).add (ho 1 one_pos)).add (hI 1 one_pos)
    simp only [Real.norm_eq_abs,add_zero] at ht
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    have he : (G n)ᶜ =
        (({ω | δ ≤ |endpointEstimate m n ω-1|} ∪ {ω | δ ≤ |shapeEstimate m n ω-α|}) ∪
          {ω | 1 ≤ |shapeOracle s n ω-α|}) ∪ {ω | 1 ≤ |I n ω-α/(α-1)|} := by
      ext ω
      simp only [G,mem_compl_iff,mem_ofPred_eq,mem_union]
      by_cases h1 : |endpointEstimate m n ω-1| < δ <;>
        by_cases h2 : |shapeEstimate m n ω-α| < δ <;>
        by_cases h3 : |shapeOracle s n ω-α| < 1 <;>
        by_cases h4 : |I n ω-α/(α-1)| < 1 <;>
        simp only [← not_lt, h1,h2,h3,h4] <;> tauto
    rw [he]
    apply (measure_union_le _ _).trans
    apply add_le_add _ le_rfl
    apply (measure_union_le _ _).trans
    exact add_le_add (measure_union_le _ _) le_rfl
  refine ⟨C, ?_, G, hG, ?_⟩
  · dsimp [C]; positivity
  · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    have hsupp : ∀ᵐ ω ∂P, ∀ i : Fin n, 0 < s.obs i ω ∧ s.obs i ω < 1 := by
      apply ae_all_iff.mpr
      intro i
      apply ((s.law i).ae_iff (p:=fun x : ℝ ↦ 0 < x ∧ x < 1) (by fun_prop)).mpr
      exact powerBetaLaw_support (by linarith)
    filter_upwards [hm n hn,hsupp] with ω hw hx
    intro hgood
    let a := endpointEstimate m n ω
    let β := shapeEstimate m n ω
    let v := shapeOracle s n ω
    have hgood' : |a-1| < δ ∧ |β-α| < δ ∧ |v-α| < 1 ∧
        |I n ω-α/(α-1)| < 1 := hgood
    obtain ⟨hA,hB,hV,hM⟩ := hgood'
    have hAlo : 1/2 ≤ a := by linarith [(abs_lt.mp hA).1,min_le_left (1/2:ℝ) ((α-1)/2)]
    have hApos : 0 < a := by linarith
    have hBlo : (α-1)/2 ≤ β-1 := by linarith [(abs_lt.mp hB).1,min_le_right (1/2:ℝ) ((α-1)/2)]
    have hBpos : 1 < β := by linarith
    have hBhi : β ≤ α+1 := by linarith [(abs_lt.mp hB).2,min_le_left (1/2:ℝ) ((α-1)/2)]
    have hVhi : |v| ≤ α+1 := by
      apply abs_le.mpr
      constructor <;> linarith [(abs_lt.mp hV).1,(abs_lt.mp hV).2]
    have hξ : (m.estimate n ω).2 ≠ 0 := by
      intro hh
      have he : β=0 := by simp [β,shapeEstimate,chart,hh]
      linarith
    have heq : unchart a β = m.estimate n ω := unchart_chart hξ
    have hfit := hw.2
    rw [← heq] at hfit
    obtain ⟨hf,he,hs⟩ := global_max_scores _ hApos hBpos hα hx hfit
    have hbnd := shape_plugin_bound hn _ hApos hBpos hx hf he hs
    have hv : v = (-(n:ℝ)⁻¹*(∑ i : Fin n, Real.log (1-s.obs i ω)))⁻¹ := by
      unfold v shapeOracle empiricalMean logSample
      simp only [smul_eq_mul, id_eq, Function.comp_apply, Finset.sum_neg_distrib,
        ← Fin.sum_univ_eq_sum_range]
      congr 1
      ring
    have hsum : I n ω = (n:ℝ)⁻¹*(∑ i : Fin n, (1-s.obs i ω)⁻¹) := by
      unfold I empiricalMean
      rw [smul_eq_mul, ← Fin.sum_univ_eq_sum_range]
    simp only [← hv, ← hsum] at hbnd
    have hden : (α-1)/4 ≤ (β-1)*a := by
      nlinarith [mul_le_mul hBlo hAlo (by norm_num : 0 ≤ (1/2:ℝ)) (by linarith)]
    have hterm : β/((β-1)*a) ≤ 4*(α+1)/(α-1) := by
      apply (div_le_div_iff₀ (mul_pos (sub_pos.mpr hBpos) hApos) (sub_pos.mpr hα)).mpr
      nlinarith [mul_le_mul_of_nonneg_left hden (show 0 ≤ 4*(α+1) from by positivity),
        mul_le_mul_of_nonneg_right hBhi (sub_nonneg.mpr hα.le)]
    have hia : a⁻¹ ≤ 2 := by
      have hh := (inv_le_inv₀ hApos (by norm_num : 0 < (1/2:ℝ))).mpr hAlo
      norm_num at hh
      exact hh
    have hMhi : I n ω ≤ α/(α-1)+1 := by linarith [(abs_lt.mp hM).2]
    have hpart : β/((β-1)*a)+I n ω+(a⁻¹+1) ≤
        4*(α+1)/(α-1)+α/(α-1)+1+3 := by linarith
    have hpart0 : 0 ≤ β/((β-1)*a)+I n ω+(a⁻¹+1) := by
      rw [hsum]
      have hsum0 : 0 ≤ ∑ i : Fin n, (1-s.obs i ω)⁻¹ :=
        Finset.sum_nonneg fun i _ ↦ inv_nonneg.mpr (sub_nonneg.mpr (hx i).2.le)
      positivity
    have hβv : β * |v| ≤ (α+1)^2 := by
      rw [pow_two]
      exact mul_le_mul hBhi hVhi (abs_nonneg _) (by linarith)
    have hbound' : |β-v| ≤ C * |a-1| := by
      calc
        _ ≤ β * |v| * |a-1| * (β/((β-1)*a)+I n ω+(a⁻¹+1)) := hbnd
        _ ≤ (α+1)^2 * |a-1| * (4*(α+1)/(α-1)+α/(α-1)+1+3) := by
          have h1 := mul_le_mul_of_nonneg_right hβv (abs_nonneg (a-1))
          exact mul_le_mul h1 hpart hpart0 (by positivity)
        _ = _ := by dsimp [C]; ring
    exact ⟨hApos,hBpos,hBlo,hx,hf,he,hbound'⟩

/-- Shape equivalence follows from consistency plus tightness of the
fractional endpoint error. It is independent of the endpoint oracle
equivalence argument itself. -/
theorem shape_oracle_error_of_endpoint_tight (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m) (hcons : Consistent P m.estimate (unchart 1 α))
    (hX : BoundedInProbability P (fun n ω ↦ endpointScale α n*(endpointEstimate m n ω-1))) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ) *
      (shapeEstimate m n ω - shapeOracle s n ω)) atTop (fun _ ↦ 0) := by
  obtain ⟨C,hC,G,hG,hbound⟩ := local_shape_oracle_bound hα s m hm hcons
  have hc : Tendsto (fun (n : ℕ) ↦ Real.sqrt (n:ℝ)/endpointScale α n*C) atTop (𝓝 0) := by
    simpa using (sqrt_div_endpointScale_limit hα hα2).mul_const C
  apply negligible_of_good_scaled_bound hX hc hG
  filter_upwards [eventually_gt_atTop (0:ℕ),hbound] with n hn hnb
  filter_upwards [hnb] with ω hw
  intro hgood
  have h := (hw hgood).2.2.2.2.2.2
  have hr : 0 < endpointScale α n := Real.rpow_pos_of_pos (Nat.cast_pos.mpr hn) _
  simp only [Real.norm_eq_abs, abs_mul, abs_of_nonneg (Real.sqrt_nonneg _), abs_of_pos hr,
    abs_of_nonneg (div_nonneg (Real.sqrt_nonneg _) hr.le), abs_of_pos hC]
  calc
    _ ≤ Real.sqrt (n:ℝ)*(C * |endpointEstimate m n ω-1|) :=
      mul_le_mul_of_nonneg_left h (Real.sqrt_nonneg _)
    _ = _ := by field_simp

theorem endpointOracle_root (hα : 1 < α) (s : IIDSample P (powerBetaLaw α))
    {n : ℕ} (hn : 0 < n) :
    ∀ᵐ ω ∂P, (∀ i : Fin n, s.obs i ω < (endpointOracle s).estimate n ω) ∧
      endpointScore α (fun i : Fin n ↦ s.obs i ω) ((endpointOracle s).estimate n ω) = 0 := by
  have hEq : ∀ᵐ ω ∂P, ∀ i : Fin n,
      s.obs i ω = (s.law i).aemeasurable.mk (s.obs i) ω :=
    ae_all_iff.mpr fun i ↦ (s.law i).aemeasurable.ae_eq_mk
  have hPos : ∀ᵐ ω ∂P, ∀ i : Fin n, 0 < s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    apply ((s.law i).ae_iff (p:=fun x : ℝ ↦ 0 < x) (by fun_prop)).mpr
    filter_upwards [powerBetaLaw_support (show 0 < α by linarith)] with x hx
    exact hx.1
  filter_upwards [hEq,hPos] with ω he hp
  have he' : (endpointOracle s).estimate n ω = fit α (fun i : Fin n ↦ s.obs i ω) := by
    change fit α (fun i : Fin n ↦ (s.law i).aemeasurable.mk (s.obs i) ω) = _
    congr 1
    funext i
    exact (he i).symm
  rw [he']
  exact fit_root hn hα _ hp

/-- An almost-sure eventual event with null-measurable membership
has failure probability tending to zero. -/
theorem failure_tendsto_of_ae_eventually {G : ℕ → Set Ω}
    (hG : ∀ n, NullMeasurableSet (G n) P)
    (h : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n) :
    Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
  have hb := tendsto_measure_compl_of_ae_eventually (P := P)
    (G := fun n ↦ (toMeasurable P (G n)ᶜ)ᶜ)
    (fun n ↦ (measurableSet_toMeasurable P (G n)ᶜ).compl) (by
      have hEq : ∀ᵐ ω ∂P, ∀ n, (ω ∈ toMeasurable P (G n)ᶜ) ↔ ω ∈ (G n)ᶜ :=
        ae_all_iff.mpr fun n ↦ (hG n).compl.toMeasurable_ae_eq
      filter_upwards [h,hEq] with ω hh heq
      filter_upwards [hh] with n hn
      exact fun hbad ↦ (heq n).mp hbad hn)
  simpa only [compl_compl,measure_toMeasurable] using hb

/-- Uniform cross-gap lower bound with a measurable good-event witness. -/
theorem uniform_cross_gap_good (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (B : ℝ) :
    ∃ δ > 0, ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n, ∀ᵐ ω ∂P, ω ∈ G n → ∀ a b : ℝ,
        |a-1| ≤ δ → |b-1| ≤ δ →
        (∀ i : Fin n, s.obs i ω < a) → (∀ i : Fin n, s.obs i ω < b) →
        B*(n:ℝ) ≤ ∑ i : Fin n, s.obs i ω / ((a-s.obs i ω)*(b-s.obs i ω)) := by
  obtain ⟨δ,hδ,hδsmall,hlln⟩ := uniform_cross_gap_lln hα hα2 s B
  let q (n : ℕ) (ω : Ω) := ∑ i : Fin n, s.obs i ω / (((1+δ)-s.obs i ω)*((1+δ)-s.obs i ω))
  let G (n : ℕ) : Set Ω := {ω | B*(n:ℝ) ≤ q n ω}
  have hsupp : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω ∧ s.obs i ω < 1 := by
    apply ae_all_iff.mpr
    intro i
    apply ((s.law i).ae_iff (p:=fun x : ℝ ↦ 0 < x ∧ x < 1) (by fun_prop)).mpr
    exact powerBetaLaw_support (by linarith)
  have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    apply failure_tendsto_of_ae_eventually
    · intro n
      have hq : AEMeasurable (q n) P := Finset.aemeasurable_fun_sum _ fun i _ ↦
        (s.law i).aemeasurable.div
          ((aemeasurable_const.sub (s.law i).aemeasurable).mul
            (aemeasurable_const.sub (s.law i).aemeasurable))
      exact nullMeasurableSet_le aemeasurable_const hq
    · filter_upwards [hlln,hsupp] with ω hw hx
      filter_upwards [hw] with n hn
      have h := hn (1+δ) (1+δ) (by rw [add_sub_cancel_left,abs_of_pos hδ])
        (by rw [add_sub_cancel_left,abs_of_pos hδ])
        (fun i ↦ by linarith [(hx i).2]) (fun i ↦ by linarith [(hx i).2])
      exact h
  refine ⟨δ,hδ,G,hG,?_⟩
  intro n
  filter_upwards [hsupp] with ω hx
  intro hG' a b ha hb hfa hfb
  have hq : B*(n:ℝ) ≤ q n ω := hG'
  apply hq.trans
  apply Finset.sum_le_sum
  intro i _
  have hA : a-s.obs i ω ≤ 1+δ-s.obs i ω := by linarith [(abs_le.mp ha).2]
  have hB : b-s.obs i ω ≤ 1+δ-s.obs i ω := by linarith [(abs_le.mp hb).2]
  exact div_le_div_of_nonneg_left (hx i).1.le
    (mul_pos (sub_pos.mpr (hfa i)) (sub_pos.mpr (hfb i)))
    (mul_le_mul hA hB (sub_pos.mpr (hfb i)).le (by linarith [(hx i).2]))

/-- The two score equations and one extreme observation yield an
explicit fractional endpoint error after ordinary-rate absorption. -/
theorem deterministic_mixed_endpoint_bound {n : ℕ} (hn : 0 < n)
    (x : Fin n → ℝ) {a b β α v C R r : ℝ}
    (hα : 1 < α) (hβ : 1 < β) (hβlo : (α-1)/2 ≤ β-1)
    (hC : 0 < C) (hR : 0 < R) (hr : 0 < r)
    (hsr : Real.sqrt (n:ℝ) ≤ r)
    (hx : ∀ i, 0 < x i) (ha : ∀ i, x i < a) (hb : ∀ i, x i < b)
    (hA : endpointScore β x a = 0) (hB : endpointScore α x b = 0)
    (hshape : |β-v| ≤ C * |a-1|)
    (hcross : 4*C/(α-1)^2*(n:ℝ) ≤ ∑ i, x i/((a-x i)*(b-x i)))
    (hv : Real.sqrt (n:ℝ)* |v-α| ≤ R) (hb0 : r* |b-1| ≤ R)
    (j : Fin n) (hj : 1/2 ≤ x j) (hgap : r*(b-x j) ≤ 2*R)
    (hsmall : 4*(4*(C+1)*R/(α-1)^2)*R*(Real.sqrt (n:ℝ)/r) ≤ 1/2) :
    r* |a-b| ≤ 16*(4*(C+1)*R/(α-1)^2)*R^2*(Real.sqrt (n:ℝ)/r) := by
  let N := Real.sqrt (n:ℝ)
  let D := (β-1)*(α-1)
  let K := 4*(C+1)*R/(α-1)^2
  have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  have hN : 0 < N := Real.sqrt_pos.mpr hn'
  have hD : 0 < D := mul_pos (sub_pos.mpr hβ) (sub_pos.mpr hα)
  have hK : 0 < K := by dsimp [K]; positivity
  have hDlo : (α-1)^2/2 ≤ D := by
    dsimp [D]
    nlinarith [mul_le_mul_of_nonneg_right hβlo (sub_nonneg.mpr hα.le)]
  have hd := congrArg abs (root_difference x hβ hα ha hb hA hB)
  have hQ0 : 0 ≤ ∑ i, x i/((a-x i)*(b-x i)) :=
    Finset.sum_nonneg fun i _ ↦ div_nonneg (hx i).le
      (mul_nonneg (sub_pos.mpr (ha i)).le (sub_pos.mpr (hb i)).le)
  simp only [abs_mul,abs_of_nonneg hQ0,abs_div,abs_of_nonneg hn'.le,
    abs_of_pos (sub_pos.mpr hβ),abs_of_pos (sub_pos.mpr hα)] at hd
  change |a-b| *(∑ i, x i/((a-x i)*(b-x i))) = (n:ℝ)* |β-α|/D at hd
  have hE : 2*C* |a-b| ≤ |β-α| := by
    have he := mul_le_mul_of_nonneg_left hcross (abs_nonneg (a-b))
    rw [hd] at he
    have h1 : |a-b| *(4*C/(α-1)^2) ≤ |β-α|/D := by
      apply (mul_le_mul_iff_of_pos_right hn').mp
      convert he using 1 <;> ring
    have h2 := (le_div_iff₀ hD).mp h1
    have h3 : 2*C ≤ (4*C/(α-1)^2)*D := by
      have hh := mul_le_mul_of_nonneg_left hDlo (show 0 ≤ 4*C/(α-1)^2 from by positivity)
      have he' : 4*C/(α-1)^2*((α-1)^2/2) = 2*C := by field_simp; norm_num
      rw [he'] at hh
      exact hh
    nlinarith [mul_le_mul_of_nonneg_right h3 (abs_nonneg (a-b))]
  have hbor : |b-1| ≤ R/N := by
    have h := (le_div_iff₀ hr).mpr (by simpa [mul_comm] using hb0)
    exact h.trans (div_le_div_of_nonneg_left hR.le hN hsr)
  have hv' : |v-α| ≤ R/N := (le_div_iff₀ hN).mpr (by simpa [N,mul_comm] using hv)
  have hs : |β-α| ≤ 2*(C+1)*(R/N) := by
    have htri : |β-α| ≤ |β-v|+|v-α| := by
      rw [show β-α=(β-v)+(v-α) by ring]
      exact abs_add_le _ _
    have htri' : |a-1| ≤ |a-b|+|b-1| := by
      rw [show a-1=(a-b)+(b-1) by ring]
      exact abs_add_le _ _
    nlinarith [mul_le_mul_of_nonneg_left htri' hC.le,
      mul_le_mul_of_nonneg_left hbor hC.le]
  have hcoef : (n:ℝ)* |β-α|/D ≤ K*N := by
    have hsq : N^2 = (n:ℝ) := Real.sq_sqrt hn'.le
    have h1 : (n:ℝ)* |β-α| ≤ 2*(C+1)*R*N := by
      have h := (le_div_iff₀ hN).mp (by convert hs using 1 <;> ring :
        |β-α| ≤ (2*(C+1)*R)/N)
      have hh := mul_le_mul_of_nonneg_right h hN.le
      calc (n:ℝ)*|β-α| = |β-α| * N*N := by rw [← hsq]; ring
           _ ≤ _ := hh
    apply (div_le_iff₀ hD).mpr
    have hk : 2*(C+1)*R*N = K*N*((α-1)^2/2) := by
      dsimp [K]
      field_simp
      ring
    rw [hk] at h1
    exact h1.trans (mul_le_mul_of_nonneg_left hDlo (mul_nonneg hK.le hN.le))
  have hgap' : b-x j ≤ 2*R/r :=
    (le_div_iff₀ hr).mpr (by simpa [mul_comm] using hgap)
  have hgap0 : 0 ≤ b-x j := sub_nonneg.mpr (hb j).le
  have hsmall' : (n:ℝ)* |β-α|/D*(b-x j)/x j ≤ 1/2 := by
    apply (div_le_iff₀ (hx j)).mpr
    have h1 := mul_le_mul hcoef hgap' hgap0 (mul_nonneg hK.le hN.le)
    have h2 : K*N*(2*R/r) ≤ 1/4 := by
      change 4*K*R*(N/r) ≤ 1/2 at hsmall
      calc K*N*(2*R/r) = (4*K*R*(N/r))/2 := by ring
           _ ≤ _ := by linarith
    linarith
  have hroot := extreme_root_bound x hβ hα hx ha hb hA hB j hsmall'
  -- sharpen the numerator bound before dividing
  have hcoef0 : 0 ≤ (n:ℝ)* |β-α|/D := by positivity
  have hh : |a-b| ≤ 2*(K*N)*(2*R/r)^2/(1/2) := by
    apply hroot.trans
    apply (div_le_div_of_nonneg_right _ (hx j).le).trans
      (div_le_div_of_nonneg_left (by positivity) (by norm_num) hj)
    apply mul_le_mul
    · gcongr
    · exact pow_le_pow_left₀ hgap0 hgap' 2
    · positivity
    · positivity
  have hfin := mul_le_mul_of_nonneg_left hh hr.le
  convert hfin using 1
  dsimp [K,N]
  field_simp
  ring

/-- Conditional only on full-domain consistency, the two oracle rates
transfer to the endpoint itself. The ordinary-rate bootstrap is
upgraded by the single closest observation, rather than requiring a
uniform likelihood expansion at contact. -/
theorem endpoint_oracle_error_of_consistency (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m) (hcons : Consistent P m.estimate (unchart 1 α)) :
    TendstoInMeasure P (fun n ω ↦ endpointScale α n *
      (endpointEstimate m n ω - (endpointOracle s).estimate n ω)) atTop (fun _ ↦ 0) := by
  obtain ⟨C,hC,G₀,hG₀,hlocal⟩ := local_shape_oracle_bound hα s m hm hcons
  obtain ⟨δ,hδ,G₁,hG₁,hcross⟩ :=
    uniform_cross_gap_good hα hα2 s (4*C/(α-1)^2)
  have ha := (chart_consistent hα m hcons).1
  rw [Consistent,tendstoInMeasure_iff_norm] at ha
  let G (n : ℕ) : Set Ω := (G₀ n ∩ G₁ n) ∩ {ω | |endpointEstimate m n ω-1| < δ}
  have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    have ht := (hG₀.add hG₁).add (ha δ hδ)
    simp only [Real.norm_eq_abs,add_zero] at ht
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    have he : (G n)ᶜ = ((G₀ n)ᶜ ∪ (G₁ n)ᶜ) ∪
        {ω | δ ≤ |endpointEstimate m n ω-1|} := by
      unfold G
      rw [compl_inter,compl_inter]
      congr 1
      ext ω
      simp [not_lt]
    rw [he]
    exact (measure_union_le _ _).trans (add_le_add (measure_union_le _ _) le_rfl)
  let r := endpointScale α
  let b := (endpointOracle s).estimate
  let a := endpointEstimate m
  let β := shapeEstimate m
  let v := shapeOracle s
  let d := Threshold.sampleMin (distanceSample s)
  let X n ω := r n*(b n ω-1)
  let V (n : ℕ) (ω : Ω) := Real.sqrt (n:ℝ)*(v n ω-α)
  let T n ω := r n*d n ω
  let := poissonLaw_probability α
  let := Threshold.weibullExtremeLaw_probability (α:=α) (c:=1) (by norm_num)
  have hX : BoundedInProbability P X := boundedInProbability_of_limit (endpointOracle_limit hα hα2 s)
  have hV : BoundedInProbability P V := by
    have he : V = rootNError (shapeOracle s) α := by
      funext n ω
      simp [V,v,rootNError,smul_eq_mul]
    rw [he]
    exact boundedInProbability_of_limit (shapeOracle_limit (by linarith) s)
  have hT : BoundedInProbability P T := boundedInProbability_of_limit (distance_min_limit hα s)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  simp only [sub_zero]
  refine tendsto_order.2 ⟨fun z hz ↦ Eventually.of_forall fun _ ↦ hz.trans_le bot_le,?_⟩
  intro η hη
  have hhalf : 0 < η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  have hquarter : 0 < η/2/2 := ENNReal.div_pos_iff.mpr ⟨hhalf.ne',by simp⟩
  obtain ⟨RX,hRX,hXt⟩ := hX (η/2/2) hquarter
  obtain ⟨RV,hRV,hVt⟩ := hV (η/2/2) hquarter
  obtain ⟨RT,hRT,hTt⟩ := hT (η/2/2) hquarter
  let R := RX+RV+RT+1
  have hR : 0 < R := by dsimp [R]; linarith
  let K := 4*(C+1)*R/(α-1)^2
  have hK : 0 < K := by dsimp [K]; positivity
  have hrInf : Tendsto r atTop atTop := endpointScale_tendsto_atTop (by linarith)
  have hs : Tendsto (fun (n:ℕ) ↦ Real.sqrt (n:ℝ)/r n) atTop (𝓝 0) :=
    sqrt_div_endpointScale_limit hα hα2
  have hsm : Tendsto (fun (n:ℕ) ↦ 4*K*R*(Real.sqrt (n:ℝ)/r n)) atTop (𝓝 0) := by
    simpa using hs.const_mul (4*K*R)
  have hnegl : Tendsto (fun (n:ℕ) ↦ 16*K*R^2*(Real.sqrt (n:ℝ)/r n)) atTop (𝓝 0) := by
    simpa using hs.const_mul (16*K*R^2)
  filter_upwards [hXt,hVt,hTt,hG.eventually (Iio_mem_nhds hquarter),hlocal,
    eventually_gt_atTop (0:ℕ),hrInf.eventually (eventually_gt_atTop (max (R/δ) (2*R))),
    hs.eventually (Iio_mem_nhds (by norm_num : (0:ℝ)<1)),
    hsm.eventually (Iio_mem_nhds (by norm_num : (0:ℝ)<1/2)),
    hnegl.eventually (Iio_mem_nhds hε)] with n hXt' hVt' hTt' hGt hl hn hrlarge hsr hsm' hnegl'
  let A := (G n)ᶜ
  let B := {ω | RX < ‖X n ω‖}
  let D := {ω | RV < ‖V n ω‖}
  let E := {ω | RT < ‖T n ω‖}
  have hsub : {ω | ε ≤ ‖r n*(a n ω-b n ω)‖} ≤ᵐ[P] ((A ∪ B) ∪ (D ∪ E)) := by
    filter_upwards [hl,hcross n,endpointOracle_root hα s hn] with ω hloc hcr horr
    intro herr
    by_contra! hbad
    have hgood : ω ∈ G n := by
      by_contra hh
      exact hbad (Or.inl (Or.inl hh))
    have hXt0 : ‖X n ω‖ ≤ RX := by
      by_contra! hh
      exact hbad (Or.inl (Or.inr hh))
    have hVt0 : ‖V n ω‖ ≤ RV := by
      by_contra! hh
      exact hbad (Or.inr (Or.inl hh))
    have hTt0 : ‖T n ω‖ ≤ RT := by
      by_contra! hh
      exact hbad (Or.inr (Or.inr hh))
    have hr : 0 < r n := Real.rpow_pos_of_pos (Nat.cast_pos.mpr hn) _
    have hN : 0 < Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
    have hsr' : Real.sqrt (n:ℝ) ≤ r n := by
      have hh := (div_lt_iff₀ hr).mp hsr
      linarith
    obtain ⟨hapos,hβpos,hβlo,hx,hfa,hA,hshape⟩ := hloc hgood.1.1
    obtain ⟨hfb,hB⟩ := horr
    have hbor : r n* |b n ω-1| ≤ R := by
      have hh := hXt0.trans (show RX ≤ R by dsimp [R]; linarith)
      simpa only [X,Real.norm_eq_abs,abs_mul,abs_of_pos hr] using hh
    have hv : Real.sqrt (n:ℝ)* |v n ω-α| ≤ R := by
      have hh := hVt0.trans (show RV ≤ R by dsimp [R]; linarith)
      simpa only [V,Real.norm_eq_abs,abs_mul,abs_of_nonneg hN.le] using hh
    have hd : r n * |d n ω| ≤ R := by
      have hh := hTt0.trans (show RT ≤ R by dsimp [R]; linarith)
      simpa only [T,Real.norm_eq_abs,abs_mul,abs_of_pos hr] using hh
    have hblocal : |b n ω-1| ≤ δ := by
      have hh := (div_lt_iff₀ hδ).mp ((le_max_left _ _).trans_lt hrlarge)
      have hbnd : |b n ω-1| ≤ R/r n := (le_div_iff₀ hr).mpr (by simpa [mul_comm] using hbor)
      exact hbnd.trans ((div_le_iff₀ hr).mpr (by linarith))
    have hcross' := hcr hgood.1.2 (a n ω) (b n ω)
      (show |a n ω-1| ≤ δ from (show |a n ω-1| < δ from hgood.2).le)
      hblocal hfa hfb
    have hmin : d n ω = UnivariateML.Endpoint.sampleMin hn (fun i : Fin n ↦ 1-s.obs i ω) := by
      unfold d
      rw [Threshold.sampleMin_eq_fin _ hn]
      rfl
    rw [hmin] at hd
    letI : Nonempty (Fin n) := ⟨⟨0,hn⟩⟩
    have hmem := Finset.min'_mem (Finset.univ.image (fun i : Fin n ↦ 1-s.obs i ω))
      (Finset.univ_nonempty.image _)
    obtain ⟨j,_,hj⟩ := Finset.mem_image.mp hmem
    have hj' : 1-s.obs j ω = UnivariateML.Endpoint.sampleMin hn (fun i : Fin n ↦ 1-s.obs i ω) := hj
    rw [← hj',abs_of_nonneg (sub_nonneg.mpr (hx j).2.le)] at hd
    have hlarge : 2*R < r n := (le_max_right _ _).trans_lt hrlarge
    have hjlo : 1/2 ≤ s.obs j ω := by
      have hh := (le_div_iff₀ hr).mpr (by simpa [mul_comm] using hd :
        (1-s.obs j ω)*r n ≤ R)
      have hh' : R/r n < 1/2 := (div_lt_iff₀ hr).mpr (by linarith)
      linarith
    have hgap : r n*(b n ω-s.obs j ω) ≤ 2*R := by
      have h1 := mul_le_mul_of_nonneg_left (le_abs_self (b n ω-1)) hr.le
      nlinarith
    have hbound := deterministic_mixed_endpoint_bound hn (fun i : Fin n ↦ s.obs i ω)
      hα hβpos hβlo hC hR hr hsr' (fun i ↦ (hx i).1) hfa hfb hA hB hshape hcross'
      hv hbor j hjlo hgap hsm'.le
    have herr' : ε ≤ r n* |a n ω-b n ω| := by
      simpa only [Real.norm_eq_abs,abs_mul,abs_of_pos hr] using herr
    exact (not_lt_of_ge (herr'.trans hbound)) hnegl'
  have hbadBound := (measure_mono_ae hsub).trans (measure_union_le _ _)
  have hAB : P (A ∪ B) < η/2 :=
    (measure_union_le _ _).trans_lt (by simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hGt hXt')
  have hDE : P (D ∪ E) < η/2 :=
    (measure_union_le _ _).trans_lt (by simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hVt' hTt')
  exact hbadBound.trans_lt (by simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hAB hDE)

/-- Both fitted marginals follow from global consistency; no extra
local rate hypothesis remains. -/
theorem oracle_errors_of_consistency (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m) (hc : Consistent P m.estimate (unchart 1 α)) :
    (TendstoInMeasure P (fun n ω ↦ endpointScale α n *
      (endpointEstimate m n ω - (endpointOracle s).estimate n ω)) atTop (fun _ ↦ 0)) ∧
    (TendstoInMeasure P (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ) *
      (shapeEstimate m n ω - shapeOracle s n ω)) atTop (fun _ ↦ 0)) := by
  have he := endpoint_oracle_error_of_consistency hα hα2 s m hm hc
  refine ⟨he,?_⟩
  let := poissonLaw_probability α
  have hT : TendstoInDistribution (fun n ω ↦ endpointScale α n*(endpointEstimate m n ω-1))
      atTop (poissonRoot α) (fun _ ↦ P) (poissonLaw α) := by
    apply limit_of_sub_tendstoInMeasure (endpointOracle_limit hα hα2 s)
      (fun n ↦ ((endpointEstimate_measurable m n).sub_const 1).aemeasurable.const_mul _)
    convert he using 1
    funext n ω
    ring
  exact shape_oracle_error_of_endpoint_tight hα hα2 s m hm hc
    (boundedInProbability_of_limit hT)

/-- Global consistency over the full GPD fit domain, by compact escape
exclusion and a finite Wald cover of strict square-root contrasts. -/
theorem global_consistency_one_le (hα : 1 ≤ α)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m) :
    Consistent P m.estimate (unchart 1 α) := by
  obtain ⟨lo,hi,K,hlo,hhi,hK,hcont⟩ := global_compact_containment_one_le hα s m hm
  let S : Set (ℝ × ℝ) := Icc lo hi ×ˢ Icc (-1) K
  have hSc : IsCompact S := isCompact_Icc.prod isCompact_Icc
  have hS (p : ℝ × ℝ) (hp : p ∈ S) : lo ≤ p.1 ∧ p ∈ fitDomain :=
    ⟨hp.1.1,⟨hlo.trans_le hp.1.1,hp.2.1⟩⟩
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε hε
  let A := S ∩ (Metric.ball (unchart 1 α) ε)ᶜ
  have hAc : IsCompact A := hSc.inter_right Metric.isOpen_ball.isClosed_compl
  have hsep (z : A) := compact_sqrt_separation_one_le hα hlo S hS z.prop.1
    (show z.val ≠ unchart 1 α from fun h ↦ z.prop.2 (h ▸ Metric.mem_ball_self hε))
  choose U g ho hz hmm hgi hbound hgap using hsep
  obtain ⟨F,hF⟩ := hAc.elim_finite_subcover U ho
    (fun z hz' ↦ mem_iUnion.mpr ⟨⟨z,hz'⟩,hz _⟩)
  have hall : ∀ᵐ ω ∂P, ∀ i : F, Tendsto (fun n ↦ empiricalMean s (g i) n ω)
      atTop (𝓝 (∫ x, g i x ∂powerBetaLaw α)) :=
    ae_all_iff.mpr fun i ↦ s.empiricalMean_tendsto_ae (hmm i) (hgi i)
  have hsupp : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω ∧ s.obs i ω < 1 := by
    apply ae_all_iff.mpr
    intro i
    apply ((s.law i).ae_iff (p:=fun x : ℝ ↦ 0 < x ∧ x < 1) (by fun_prop)).mpr
    exact powerBetaLaw_support (by linarith)
  have hmax : ∀ᵐ ω ∂P, ∀ n > 0, m.estimate n ω ∈ fitDomain ∧
      IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i ω)) fitDomain (m.estimate n ω) := by
    apply ae_all_iff.mpr
    intro n
    by_cases hn : 0 < n
    · exact (hm n hn).mono fun ω hw _ ↦ hw
    · exact ae_of_all _ fun ω h ↦ (hn h).elim
  let G (n : ℕ) : Set Ω := {ω | m.estimate n ω ∈ Metric.ball (unchart 1 α) ε}
  have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    apply failure_tendsto_of_ae_eventually
    · intro n
      exact ((m.measurable_estimate n) Metric.isOpen_ball.measurableSet).nullMeasurableSet
    · filter_upwards [hcont,hall,hsupp,hmax] with ω hSω hω hx hmax'
      have hgood : ∀ᶠ n in atTop, ∀ i : F, empiricalMean s (g i) n ω < 1 :=
        eventually_all.mpr fun i ↦ (hω i).eventually (Iio_mem_nhds (hgap i))
      filter_upwards [hSω,hgood,eventually_gt_atTop (0:ℕ)] with n hnS hng hn
      by_contra hnot
      have hA : m.estimate n ω ∈ A := ⟨hnS,hnot⟩
      obtain ⟨i,hi⟩ := mem_iUnion.mp (hF hA)
      obtain ⟨hit,hiU⟩ := mem_iUnion.mp hi
      let p := m.estimate n ω
      have hsum := global_sqrt_ratio_sum_one_le (fun i : Fin n ↦ s.obs i ω) hα (fun i ↦ hx i)
        (hmax' n hn).2
      have hsum' : (n:ℝ) ≤ ∑ j : Fin n, g i (s.obs j ω) := by
        apply hsum.trans
        apply Finset.sum_le_sum
        intro j _
        exact hbound i p ⟨hnS,hiU⟩ _ (hx j).1 (hx j).2
      have hmean : 1 ≤ empiricalMean s (g i) n ω := by
        unfold empiricalMean
        rw [smul_eq_mul, ← Fin.sum_univ_eq_sum_range]
        have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
        have hh := mul_le_mul_of_nonneg_left hsum' (inv_nonneg.mpr hn'.le)
        rwa [inv_mul_cancel₀ hn'.ne'] at hh
      exact (not_lt_of_ge hmean) (hng ⟨i,hit⟩)
  simpa only [G,Metric.mem_ball,Set.compl_ofPred,not_lt] using hG

theorem global_consistency_pending (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m) :
    Consistent P m.estimate (unchart 1 α) :=
  global_consistency_one_le hα.le s m hm

/-- Fractional endpoint oracle equivalence for every global fit. -/
theorem endpoint_oracle_error_pending (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m) :
    TendstoInMeasure P (fun n ω ↦ endpointScale α n *
      (endpointEstimate m n ω - (endpointOracle s).estimate n ω)) atTop (fun _ ↦ 0) := by
  exact (oracle_errors_of_consistency hα hα2 s m hm
    (global_consistency_pending hα hα2 s m hm)).1

/-- Ordinary shape oracle equivalence for every global fit. -/
theorem shape_oracle_error_pending (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ) *
      (shapeEstimate m n ω - shapeOracle s n ω)) atTop (fun _ ↦ 0) := by
  exact (oracle_errors_of_consistency hα hα2 s m hm
    (global_consistency_pending hα hα2 s m hm)).2

/-- Proved marginal transfer, conditional only on the two explicitly
stated plug-in errors. No independence or joint argmax is presumed. -/
theorem marginal_limits_of_oracle_errors (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (he : TendstoInMeasure P (fun n ω ↦ endpointScale α n *
      (endpointEstimate m n ω - (endpointOracle s).estimate n ω)) atTop (fun _ ↦ 0))
    (hs : TendstoInMeasure P (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ) *
      (shapeEstimate m n ω - shapeOracle s n ω)) atTop (fun _ ↦ 0)) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n ω ↦ endpointScale α n * (endpointEstimate m n ω-1))
      atTop (poissonRoot α) (fun _ ↦ P) (poissonLaw α) ∧
    TendstoInDistribution (rootNError (shapeEstimate m) α) atTop id (fun _ ↦ P)
      (gaussianReal 0 (α^2).toNNReal) := by
  let := poissonLaw_probability α
  constructor
  · apply limit_of_sub_tendstoInMeasure (endpointOracle_limit hα hα2 s)
      (fun n ↦ ((endpointEstimate_measurable m n).sub_const 1).aemeasurable.const_mul _)
    convert he using 1
    funext n ω
    ring
  · apply limit_of_sub_tendstoInMeasure (shapeOracle_limit (by linarith) s)
      (fun n ↦ ((shapeEstimate_measurable m n).sub_const α).aemeasurable.const_mul _)
    convert hs using 1
    funext n ω
    simp only [rootNError, smul_eq_mul]
    ring

/-- The two marginal limit laws for arbitrary full-domain global maximizers. -/
theorem global_marginal_limits (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n ω ↦ endpointScale α n * (endpointEstimate m n ω-1))
      atTop (poissonRoot α) (fun _ ↦ P) (poissonLaw α) ∧
    TendstoInDistribution (rootNError (shapeEstimate m) α) atTop id (fun _ ↦ P)
      (gaussianReal 0 (α^2).toNNReal) := by
  exact marginal_limits_of_oracle_errors hα hα2 s m
    (endpoint_oracle_error_pending hα hα2 s m hm)
    (shape_oracle_error_pending hα hα2 s m hm)

end Asymptotics.Endpoint.GPDJoint

end
