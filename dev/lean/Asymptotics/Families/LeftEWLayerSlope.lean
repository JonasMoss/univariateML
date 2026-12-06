module
public import Asymptotics.Families.LeftEWLayerLaw
public import Asymptotics.Families.LeftEWExpQuotient
import Mathlib.Analysis.Calculus.Monotone
import Mathlib.Analysis.Calculus.LocalExtr.Basic

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.LeftEWLayerSlope
open LeftEWLayerProcess ExpWeibullInverseFace LeftEWExpQuotient

open LeftLayerKernel LayerKernel
variable [LayerKernel]

theorem shifted_deriv {ell z g : ℝ} (he : 0<ell) :
    HasDerivAt (fun t ↦ -loss (exp (z-t/ell)))
      (exp (z-g/ell)*slope (exp (z-g/ell))/ell) g := by
  have h := (loss_deriv (exp_pos (z-g/ell))).comp g
    ((((hasDerivAt_id g).div_const ell).const_sub z).exp)
  convert h.neg using 1
  · rfl
  · simp [id]; ring

noncomputable def markSlope (p : ℝ×ℝ) (g : ℝ) :=
  exp (p.2-g/p.1)*slope (exp (p.2-g/p.1))/p.1

theorem markSlope_pos (p : ℝ×ℝ) (hp : 0<p.1) (g : ℝ) : 0<markSlope p g :=
  div_pos (mul_pos (exp_pos _) (slope_pos (exp_pos _))) hp

theorem marker_small {g : ℕ→ℝ} (hg : Tendsto g atTop atTop)
    {p : ℝ×ℝ} (hp : 0<p.1) :
    Tendsto (fun i ↦ exp (p.2-g i/p.1)) atTop (𝓝 0) := by
  apply tendsto_exp_atBot.comp
  apply tendsto_atBot.2
  intro b
  filter_upwards [hg.eventually_ge_atTop ((p.2-b)*p.1)] with i hi
  change p.2-g i/p.1≤b
  have H := (le_div_iff₀ hp).2 hi
  linarith

theorem logMarkSlope (p : ℝ×ℝ) (hp : 0<p.1) (g : ℝ) :
    log (markSlope p g)=p.2-g/p.1+log (slope (exp (p.2-g/p.1)))-log p.1 := by
  unfold markSlope
  rw [log_div (mul_ne_zero (exp_ne_zero _) (slope_pos (exp_pos _)).ne') hp.ne',
    log_mul (exp_ne_zero _) (slope_pos (exp_pos _)).ne',log_exp]

theorem slope_identifies {g : ℕ→ℝ} (hg : Tendsto g atTop atTop)
    {p q : ℝ×ℝ} (hp : 0<p.1) (hq : 0<q.1)
    (he : ∀ i,markSlope p (g i)=markSlope q (g i)) : p=q := by
  let D (v : ℝ×ℝ) (i : ℕ) := v.2+log (slope (exp (v.2-g i/v.1)))-log v.1
  have hD (v : ℝ×ℝ) (hv : 0<v.1) :
      Tendsto (D v) atTop (𝓝 (v.2+log (slope 0)-log v.1)) := by
    have H := slope_continuous.continuousAt.tendsto.comp (marker_small hg hv)
    exact ((H.log slope_zero_pos.ne').const_add v.2).sub_const (log v.1)
  have hE (i : ℕ) : g i*(p.1⁻¹-q.1⁻¹)=D p i-D q i := by
    have h := congrArg log (he i)
    rw [logMarkSlope p hp,logMarkSlope q hq] at h
    unfold D
    simp only [div_eq_mul_inv] at h ⊢
    linarith
  have ht : Tendsto (fun i ↦ (D p i-D q i)*(g i)⁻¹) atTop (𝓝 0) := by
    simpa using ((hD p hp).sub (hD q hq)).mul (tendsto_inv_atTop_zero.comp hg)
  have hconst : Tendsto (fun _ : ℕ ↦ p.1⁻¹-q.1⁻¹) atTop (𝓝 0) := by
    apply ht.congr'
    filter_upwards [hg.eventually_gt_atTop (0:ℝ)] with i hi
    rw [← hE]
    field_simp [hi.ne']
  have h1 : p.1=q.1 := by
    have H := tendsto_nhds_unique tendsto_const_nhds hconst
    exact inv_injective (sub_eq_zero.mp H)
  have heD : D p=D q := by
    funext i
    have H := hE i
    rw [h1,sub_self,mul_zero] at H
    exact sub_eq_zero.mp H.symm
  have H := tendsto_nhds_unique (hD p hp) (heD ▸ hD q hq)
  apply Prod.ext h1
  rw [h1] at H
  linarith

#print axioms slope_identifies
#print axioms shifted_deriv
end Asymptotics.LeftEWLayerSlope
