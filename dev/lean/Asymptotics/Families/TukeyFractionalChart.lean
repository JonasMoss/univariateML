module

public import Asymptotics.Families.TukeyFractionalPeak
import all Asymptotics.Endpoint.PowerBeta
import all Asymptotics.Edge.General
import all Asymptotics.Edge.TwoEndpoint
import all Asymptotics.Families.TukeyShapeLAN
import all Asymptotics.Families.TukeyJointReport
import all Asymptotics.Families.TukeyJointChart
import all Asymptotics.Families.TukeyJointUnique
import all Asymptotics.Families.TukeyLambdaBase
import all Asymptotics.Families.TukeyWideWald
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Fractional Tukey trials on the fitting plane

In the inverse affine chart the three holds remain linear at every n.
The physical endpoint tests use the exact Jacobian, including when
scale is held and shape is forced to move.

## Deviations

The chart requires at least one of scale and shape free.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.Endpoint Asymptotics.Edge Asymptotics.Edge.TwoEndpoint
namespace Asymptotics.TukeyLambdaRegular.Joint.Fractional
open Asymptotics.TukeyLambdaRegular.Fractional
attribute [local instance] poissonLaw_probability
variable {k n : ℕ} {e : Fin k ↪ Fin 3} {l : ℝ} {p : V}

variable {z q : E} {N : ℕ → ℕ} {Z : ℕ → E}

def rate (l : ℝ) := Edge.scale 1 (1/l)

theorem rate_pos (_h0 : 0 < l) (hn : 0 < n) : 0 < rate l n := by
  unfold rate Edge.scale
  positivity

theorem rate_top (h0 : 0 < l) : Tendsto (rate l) atTop atTop := by
  unfold rate Edge.scale
  simp only [one_mul,one_div,inv_inv]
  exact (tendsto_rpow_atTop h0).comp tendsto_natCast_atTop_atTop

theorem sqrt_ratio (hl : 1 / 2 < l) :
    Tendsto (fun n : ℕ ↦ √(n : ℝ) / rate l n) atTop (𝓝 0) := by
  apply (speed hl 1).congr'
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  change √(n : ℝ) * |1 / rate l n| = _
  rw [abs_of_pos (div_pos zero_lt_one (rate_pos (by linarith : 0 < l) hn)),mul_one_div]

def slope (l : ℝ) (n : ℕ) (z : E) := 1 - (z.1 + z.2.1) / 2 / rate l n

def chart (e : Fin k ↪ Fin 3) (l : ℝ) (n : ℕ) (z : E) : E :=
  (if 1 ∈ range e then l + z.2.2 / √(n : ℝ) else l * slope l n z,
    slope l n z,z.1 / rate l n)

def coords (e : Fin k ↪ Fin 3) (l : ℝ) (n : ℕ) (q : E) : E :=
  (rate l n*q.2.2,rate l n*(2-2*q.2.1-q.2.2),
    if 1 ∈ range e then √(n : ℝ)*(q.1-l) else 0)

theorem coords_mem (hq : q ∈ holds e l) : coords e l n q ∈ plane e := by
  refine ⟨fun h ↦ ?_,fun h ↦ by simp [coords,h],fun h ↦ by simp [coords,hq.2.2 h]⟩
  exact congrArg (rate l n * ·) (show q.2.2 = 2-2*q.2.1-q.2.2 by linarith [hq.1 h])

theorem chart_coords (hn : 0 < n) (h0 : 0 < l) (hq : q ∈ holds e l) :
    chart e l n (coords e l n q) = q := by
  have hr := rate_pos h0 hn
  have ha : slope l n (coords e l n q) = q.2.1 := by
    simp only [slope,coords]
    field_simp
    ring
  refine Prod.ext ?_ (Prod.ext ha ?_)
  · by_cases h : 1 ∈ range e
    · simp only [chart,coords,ite_eq_left h]
      field_simp
      ring
    · simpa only [chart,ite_eq_right h,ha] using (hq.2.1 h).symm
  · simp [chart,coords,hr.ne']

theorem chart_holds (he : 1 ∈ range e ∨ 2 ∈ range e) (hz : z ∈ plane e) :
    chart e l n z ∈ holds e l := by
  refine ⟨fun h ↦ ?_,fun h ↦ ?_,fun h ↦ ?_⟩
  · simp only [chart,slope,hz.1 h]
    ring
  · simp [chart,h]
  · simp [chart,he.resolve_right h,hz.2.2 h]

theorem mix (e : Fin k ↪ Fin 3) (l : ℝ) (n : ℕ) (x y : E) {a b : ℝ} (hab : a + b = 1) :
    chart e l n (a • x + b • y) = a • chart e l n x + b • chart e l n y := by
  have ha : a = 1-b := by linarith
  subst a
  by_cases h : 1 ∈ range e <;> ext <;> simp [chart,slope,h] <;> ring

theorem slope_limit (h0 : 0 < l) (hN : Tendsto N atTop atTop) (hZ : Tendsto Z atTop (𝓝 z)) :
    Tendsto (fun j ↦ slope l (N j) (Z j)) atTop (𝓝 1) := by
  have h := ((hZ.fst_nhds.add hZ.snd_nhds.fst_nhds).div_const 2).mul
    ((rate_top h0).comp hN).inv_tendsto_atTop
  simpa [slope,div_eq_mul_inv,Function.comp_def] using h.const_sub 1

theorem chart_limit (e : Fin k ↪ Fin 3) (h0 : 0 < l)
    (hN : Tendsto N atTop atTop) (hZ : Tendsto Z atTop (𝓝 z)) :
    Tendsto (fun j ↦ chart e l (N j) (Z j)) atTop (𝓝 (truth l)) := by
  have ha := slope_limit h0 hN hZ
  refine Tendsto.prodMk_nhds ?_ (Tendsto.prodMk_nhds ha ?_)
  · by_cases h : 1 ∈ range e
    · have hs := (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).comp hN
      simpa [chart,h,div_eq_mul_inv,Function.comp_def,truth] using
        (hZ.snd_nhds.snd_nhds.mul hs.inv_tendsto_atTop).const_add l
    · simpa [chart,h,truth] using ha.const_mul l
  · simpa [chart,div_eq_mul_inv,Function.comp_def,truth] using
      hZ.fst_nhds.mul ((rate_top h0).comp hN).inv_tendsto_atTop

def left (l : ℝ) (n : ℕ) (z : E) := z.1 / (rate l n * slope l n z)
def right (l : ℝ) (n : ℕ) (z : E) := z.2.1 / (rate l n * slope l n z)

theorem chart_param (e : Fin k ↪ Fin 3) (hr : 0 < rate l n) (ha : 0 < slope l n z) :
    param (chart e l n z) = MovingShape.param (left l n z) (right l n z) (chart e l n z).1 := by
  have he : slope l n z * rate l n = rate l n - (z.1+z.2.1)/2 := by
    unfold slope
    field_simp
  ext i
  fin_cases i
  · change (1-z.1/rate l n)/slope l n z =
      1 + (z.2.1/(rate l n*slope l n z) - z.1/(rate l n*slope l n z))/2
    field_simp
    linarith
  · change (chart e l n z).1 / slope l n z = (chart e l n z).1 *
      (1+(z.1/(rate l n*slope l n z) + z.2.1/(rate l n*slope l n z))/2)
    rw [div_eq_mul_inv]
    congr 1
    field_simp
    linarith
  · rfl

theorem chart_valid (e : Fin k ↪ Fin 3) (ha : 0 < slope l n z) {x : ℝ}
    (ht : (chart e l n z).1 ∈ Ioo (0 : ℝ) 1) (hx : x ∈ Ioo (-left l n z) (2 + right l n z)) :
    chart e l n z ∈ valid x := by
  refine ⟨ht,ha,?_⟩
  have hL := mul_lt_mul_of_pos_left hx.1 ha
  have hR := mul_lt_mul_of_pos_left hx.2 ha
  unfold left at hL
  unfold right at hR
  rw [mul_neg,div_mul_eq_div_div,mul_div_cancel₀ _ ha.ne'] at hL
  rw [mul_add,div_mul_eq_div_div,mul_div_cancel₀ _ ha.ne'] at hR
  have he : 2*slope l n z + z.2.1/rate l n = 2-z.1/rate l n := by unfold slope; ring
  change slope l n z*x + z.1/rate l n ∈ Ioo (0 : ℝ) 2
  exact ⟨by linarith,by linarith⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def test (s : IIDSample P (law (subuniformParam l))) (e : Fin k ↪ Fin 3)
    (n : ℕ) (ω : Ω) (x : plane e) :=
  trial l (chart e l n x.val).1 (left l n x.val) (right l n x.val)
    (fun i : Fin n ↦ s.obs i ω)

def target (h0 : 0 < l) (e : Fin k ↪ Fin 3) (w : Space) (x : plane e) :=
  poissonLikelihoodLimit (1/l) w.1 x.val.1 * poissonLikelihoodLimit (1/l) w.2.1 x.val.2.1 *
    exp (x.val.2.2*w.2.2 - MovingShape.info l h0*x.val.2.2^2/2)

theorem target_eq (h0 : 0 < l) {w : Space} {x : plane e} (hx : x ∈ support e l w) :
    target h0 e w x = exp (value h0 w x.val) := by
  unfold target value quadratic poissonLikelihoodLimit
  rw [ite_eq_left hx.1,ite_eq_left hx.2,← exp_add,← exp_add,mul_comm x.val.2.2]

theorem test_law [IsProbabilityMeasure P] (hl : 1 / 2 < l) (h1 : l < 1)
    (s : IIDSample P (law (subuniformParam l))) {m : ℕ} (t : Fin m → plane e) :
    let h0 : 0 < l := by linarith
    TendstoInDistribution (fun n ω i ↦ test s e n ω (t i)) atTop
      (fun w i ↦ target h0 e w (t i)) (fun _ ↦ P) (experiment h0) := by
  intro h0
  let u i := (t i).val.1
  let v i := (t i).val.2.1
  by_cases h : 1 ∈ range e
  · simp only [test,chart,ite_eq_left h]
    exact physical_likelihood hl h1 s u v (fun i ↦ (t i).val.2.2)
  have hz (i : Fin m) : (t i).val.2.2 = 0 := (t i).property.2.1 h
  simp only [test,chart,ite_eq_right h,target,hz,zero_mul,zero_pow (by decide : 2 ≠ 0),
    mul_zero,zero_div,sub_zero,exp_zero,mul_one]
  exact held_scale_likelihood hl h1 s u v

end Asymptotics.TukeyLambdaRegular.Joint.Fractional
