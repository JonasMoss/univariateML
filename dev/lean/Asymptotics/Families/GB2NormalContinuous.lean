module

public import Asymptotics.Families.GB2NormalExpansion
import all Asymptotics.Special.Binet
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic

set_option linter.style.header false

/-! # Continuity of the closed likelihood in the normal chart

At positive height the beta normalizer cancels from the loss. At zero
height the difference bound gives continuity through the gamma faces,
including when skew and height vanish at unrelated rates.

## Deviations

Continuity is relative to the half-space of nonnegative heights.
-/

@[expose] public section
open Real Filter Topology
namespace Asymptotics.GB2Normal
noncomputable section
variable {ι : Type*} {l : Filter ι} {x h z : ι → ℝ} {X H Z : ℝ}

private theorem face_loss (a y : ℝ) :
    loss a 0 y = y^2*Binet.B (-2*a*y) := by
  by_cases ha : a = 0
  · simp [ha,loss,standardLog,Binet.B_zero]
    ring
  have he : (-2*a*y)^2*Binet.B (-2*a*y) = exp (-2*a*y)-1-(-2*a*y) := by
    linear_combination (-2*a*y)*Binet.B_identity (-2*a*y) + Binet.A_identity (-2*a*y)
  simp only [loss,standardLog,lt_self_iff_false,ite_false,ha,mul_zero,exp_zero,
    gammaShape,mul_one,sub_zero]
  field_simp
  rw [show -2*a*y = -(2*a*y) by ring] at he
  linear_combination -he

private theorem face_limit (hx : Tendsto x l (𝓝 X)) (hz : Tendsto z l (𝓝 Z)) :
    Tendsto (fun i ↦ loss (x i) 0 (z i)) l (𝓝 (loss X 0 Z)) := by
  simp only [face_loss]
  have hc : Continuous Binet.B :=
    continuous_iff_continuousAt.mpr fun t ↦
      (((analyticAt_rexp (x := t)).dslope 0).dslope 0).continuousAt
  exact (hz.pow 2).mul ((hc.tendsto _).comp ((hx.const_mul (-2)).mul hz))

private theorem loss_at_zero (hx : Tendsto x l (𝓝 X)) (hh : Tendsto h l (𝓝 0))
    (hz : Tendsto z l (𝓝 Z)) (hf : ∀ᶠ i in l, 0 ≤ h i) :
    Tendsto (fun i ↦ loss (x i) (h i) (z i)) l (𝓝 (loss X 0 Z)) := by
  have hc : Continuous (fun p : ℝ × ℝ × ℝ ↦
      35*p.2.1*(|p.1|+p.2.1)^2*(env (radius p.1 p.2.1) p.2.2)^10) := by
    unfold env radius; fun_prop
  have ht := hx.prodMk_nhds (hh.prodMk_nhds hz)
  have hb := (hc.tendsto _).comp ht
  simp only [mul_zero,zero_mul,Function.comp_def] at hb
  have he : Tendsto (fun i ↦ loss (x i) (h i) (z i) - loss (x i) 0 (z i) -
      extraLoss (x i) (h i) (z i)) l (𝓝 0) := by
    apply squeeze_zero_norm' _ hb
    filter_upwards [hf] with i hi
    exact extra_loss_error (Window.canonical (x i) (z i) hi)
  have hc' : Continuous (fun p : ℝ × ℝ × ℝ ↦ extraLoss p.1 p.2.1 p.2.2) := by
    unfold extraLoss; fun_prop
  have ha := (hc'.tendsto _).comp ht
  have h0 : extraLoss X 0 Z = 0 := by simp [extraLoss]
  simpa only [Function.comp_def,h0,zero_add,sub_add_cancel] using
    (he.add ha).add (face_limit hx hz)

private theorem finite_loss {d : ℝ} (a y : ℝ) (hd : 0 < d) :
    loss a d y =
      let r := 2*radius a d
      let v := shift a d
      let p := shape a d
      let q := shape (-a) d
      p*(r*(0-v)) - (p+q)*log (1+exp (r*(0-v))) -
        (p*(r*(y-v)) - (p+q)*log (1+exp (r*(y-v)))) := by
  simp only [loss,standardLog,hd,ite_true,GB2LogLaw.logDensity_eq]
  ring

private theorem loss_at_pos (hx : Tendsto x l (𝓝 X)) (hh : Tendsto h l (𝓝 H))
    (hz : Tendsto z l (𝓝 Z)) (hp : 0 < H) :
    Tendsto (fun i ↦ loss (x i) (h i) (z i)) l (𝓝 (loss X H Z)) := by
  have hr : Tendsto (fun i ↦ 2*radius (x i) (h i)) l (𝓝 (2*radius X H)) :=
    (((hx.pow 2).add hh).sqrt).const_mul 2
  have hs {a : ι → ℝ} {A : ℝ} (ha : Tendsto a l (𝓝 A)) :
      Tendsto (fun i ↦ shape (a i) (h i)) l (𝓝 (shape A H)) := by
    have ht := ((ha.pow 2).add hh).sqrt
    exact ((ht.const_mul 2).mul (ht.sub ha)).inv₀ (invShape_pos A hp).ne'
  have h1 := hs hx
  have h2 := hs hx.neg
  have hv := ((h1.div h2 (shape_pos (-X) hp).ne').log
    (div_pos (shape_pos X hp) (shape_pos (-X) hp)).ne').neg.div hr (power_pos X hp).ne'
  have ht {w : ι → ℝ} {W : ℝ} (hw : Tendsto w l (𝓝 W)) :=
    (h1.mul (hr.mul (hw.sub hv))).sub ((h1.add h2).mul
      ((((Real.continuous_exp.tendsto _).comp (hr.mul (hw.sub hv))).const_add 1).log
        (by positivity)))
  rw [finite_loss X Z hp]
  apply ((ht (tendsto_const_nhds (x := (0:ℝ)))).sub (ht hz)).congr'
  filter_upwards [hh.eventually (lt_mem_nhds hp)] with i hi
  exact (finite_loss (x i) (z i) hi).symm

theorem standardLog_limit (hx : Tendsto x l (𝓝 X)) (hh : Tendsto h l (𝓝 H))
    (hz : Tendsto z l (𝓝 Z)) (hH : 0 ≤ H) (hf : ∀ᶠ i in l, 0 ≤ h i) :
    Tendsto (fun i ↦ standardLog (x i) (h i) (z i)) l (𝓝 (standardLog X H Z)) := by
  have ht : Tendsto (fun i ↦ loss (x i) (h i) (z i)) l (𝓝 (loss X H Z)) := by
    rcases hH.eq_or_lt with rfl|hp
    · exact loss_at_zero hx hh hz hf
    exact loss_at_pos hx hh hz hp
  have hs : Continuous Binet.seam :=
    continuous_iff_continuousAt.mpr fun t ↦ (Binet.seam_hasDeriv t).continuousAt
  have hc : Continuous (fun p : ℝ × ℝ ↦ cost p.1 p.2) := by
    unfold cost invShape radius; fun_prop
  have ha := (hc.tendsto _).comp (hx.prodMk_nhds hh)
  have hm : Tendsto (fun i ↦ standardLog (x i) (h i) 0) l (𝓝 (standardLog X H 0)) := by
    rw [standard_peak X hH]
    apply (ha.const_sub _).congr'
    filter_upwards [hf] with i hi
    exact (standard_peak (x i) hi).symm
  simpa only [loss,sub_sub_cancel] using hm.sub ht

end
end Asymptotics.GB2Normal
end
