module

public import Asymptotics.Families.NIGSideScale
public import Asymptotics.Families.NIGSideRegular
public import Asymptotics.Families.NIGSideConfine
public import Asymptotics.Local.RelativeContrast
public import Asymptotics.Face.Exponential
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The skew-Cauchy contrast on convergent paths

## Deviations

All limits here are along refinements of the high-probability filter.
This allows paths selected from the observations. No uniformity over
the true parameter is asserted.
-/

set_option linter.unusedSectionVars false

@[expose] public section
open Set Real MeasureTheory Filter Topology
open UnivariateML.NIG2Escape
open Asymptotics.Face (highProbability highProbability_atTop criterion)

namespace Asymptotics.NIGSide

noncomputable section

def J (p : V) := Matrix.toEuclideanCLM (𝕜:=ℝ) (information p)

variable {p : V} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {F : Filter (ℕ × Ω)} {s : IIDSample P (law p)} {q : ℕ × Ω → Param}

def curvature (hp : p ∈ domain) : Face.Information (J p) :=
  Face.matrixInformation (scoreMoments hp).posDef

def Z (s : IIDSample P (law p)) (i : ℕ × Ω) :=
  normalizedScore s (fun x ↦ score x p) i.1 i.2

theorem sample_size (hf : F ≤ highProbability P) :
    Tendsto Prod.fst F atTop :=
  tendsto_def.mpr fun _ h ↦ hf (highProbability_atTop P h)

theorem consistent (hp : p ∈ domain) {U : Submodule ℝ V} {side : Bool}
    (hw : ∀ᶠ i in highProbability P, Wins s U side i.1 i.2 (q i)) :
    Tendsto q (highProbability P) (𝓝 (point p 0)) := by
  apply Metric.tendsto_nhds.mpr
  intro δ hd
  filter_upwards [hw,localize hp s hd] with i hi h
  apply h (q i) hi.1.1 hi.1.2.1
  exact (hi.2 (point_mem hp U side)).trans (le_add_of_nonneg_right zero_le_one)

theorem base_limit (hq : Tendsto q F (𝓝 (point p 0))) :
    Tendsto (fun i ↦ base (q i)) F (𝓝 p) := by
  simpa only [base_point] using! (base_continuous.tendsto _).comp hq

theorem coeff_limit (hq : Tendsto q F (𝓝 (point p 0))) :
    Tendsto (fun i ↦ coeff (q i)) F (𝓝 (slope p)) := by
  simpa only [coeff_point_zero] using! (continuous_coeff.tendsto _).comp hq

theorem cost_limit (hf : F ≤ highProbability P) (hq : Tendsto q F (𝓝 (point p 0)))
    {S : ℝ} (hs : Tendsto (sumStat s) F (𝓝 S)) :
    Tendsto (fun i ↦ cost i.1 (sumStat s i) (q i)) F (𝓝 S) := by
  have hn := (tendsto_natCast_atTop_atTop (R:=ℝ)).comp (sample_size hf)
  have h := (show Continuous (fun v : V ↦ v 2) by fun_prop).continuousAt.tendsto.comp
    (base_limit hq)
  simpa only [zero_mul,sub_zero] using! hs.sub (hn.inv_tendsto_atTop.mul h)

theorem relative (hp : p ∈ domain) (s : IIDSample P (law p))
    (hf : F ≤ highProbability P) (hq : Tendsto q F (𝓝 (point p 0))) {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in F, |sideGain s i (aux (q i)) + criterion (J p) (Z s i) (moved p i.1 (q i))| ≤
      ε * ‖moved p i.1 (q i)‖ ^ 2 := by
  obtain ⟨r, hr, h⟩ := (localLikelihood hp).relative_contrast s (mean_hessian hp) he
  have ha := (continuous_aux.tendsto _).comp hq
  rw [aux_point_zero] at ha
  filter_upwards [h.filter_mono hf,Metric.tendsto_nhds.mp ha r hr] with i hi hn
  rw [dist_eq_norm] at hn
  exact hi _ hn.le

theorem correction (hf : F ≤ highProbability P) (hg : ∀ᶠ i in F, 0 ≤ gap (q i))
    {r : ℝ} (hr : Tendsto (fun i ↦ root i.1 (q i)) F (𝓝 r)) :
    Tendsto (fun i ↦ moved p i.1 (q i) - regular p i.1 (q i)) F (𝓝 0) := by
  have hn := (tendsto_natCast_atTop_atTop (R:=ℝ)).comp (sample_size hf)
  have h := ((((Real.tendsto_sqrt_atTop.comp hn).inv_tendsto_atTop.mul
    hn.inv_tendsto_atTop).mul (hr.pow 2)).smul_const (EuclideanSpace.single 0 (1:ℝ) : V))
  rw [zero_mul,zero_mul,zero_smul] at h
  apply h.congr'
  filter_upwards [hg,(sample_size hf).eventually (eventually_gt_atTop 0)] with i hi hn'
  rw [moved_eq p hn' _ hi,add_sub_cancel_left]
  rfl

theorem gain_limit (hp : p ∈ domain) (hf : F ≤ highProbability P)
    (hq : Tendsto q F (𝓝 (point p 0))) (hg : ∀ᶠ i in F, 0 ≤ gap (q i))
    {S r : ℝ} {z v : V} (hs : Tendsto (sumStat s) F (𝓝 S))
    (hz : Tendsto (Z s) F (𝓝 z)) (hv : Tendsto (fun i ↦ regular p i.1 (q i)) F (𝓝 v))
    (hr : Tendsto (fun i ↦ root i.1 (q i)) F (𝓝 r)) :
    Tendsto (fun i ↦ gain s i (q i)) F
      (𝓝 (-criterion (J p) z v + slope p * r - S * r^2)) := by
  have hm : Tendsto (fun i ↦ moved p i.1 (q i)) F (𝓝 v) := by
    simpa only [sub_add_cancel,zero_add] using (correction (p:=p) hf hg hr).add hv
  have hc := ((Face.continuous_criterion (J p)).tendsto _).comp (hz.prodMk_nhds hm)
  have he : Tendsto (fun i ↦ sideGain s i (aux (q i)) +
      criterion (J p) (Z s i) (moved p i.1 (q i))) F (𝓝 0) := by
    apply Metric.tendsto_nhds.mpr
    intro ε hε
    let M := ‖v‖^2 + 1
    have hM : 0 < M := by unfold M; positivity
    filter_upwards [relative hp s hf hq (div_pos hε hM),
      (hm.norm.pow 2).eventually (gt_mem_nhds (show ‖v‖^2 < M by unfold M; linarith))]
      with i hi h
    rw [Real.dist_eq,sub_zero]
    exact hi.trans_lt ((mul_lt_mul_of_pos_left h (div_pos hε hM)).trans_eq
      (div_mul_cancel₀ ε hM.ne'))
  have hb : Tendsto (fun i ↦ sideGain s i (aux (q i))) F (𝓝 (-criterion (J p) z v)) := by
    simpa only [Function.comp_apply,zero_sub,add_sub_cancel_right] using he.sub hc
  apply ((hb.add ((coeff_limit hq).mul hr)).sub ((cost_limit hf hq hs).mul (hr.pow 2))).congr'
  filter_upwards [hg,(sample_size hf).eventually (eventually_gt_atTop 0),
    (base_limit hq).eventually (domain_open.mem_nhds hp)] with i hi hn hb'
  exact (gain_eq hp s i hn _ hb' hi).symm

end
end Asymptotics.NIGSide
