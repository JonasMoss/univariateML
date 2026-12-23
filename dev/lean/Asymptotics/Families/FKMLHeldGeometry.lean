module

public import Asymptotics.Families.FKMLProfileProjection
public import Asymptotics.Families.FKMLJointReportGain
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Tangent restrictions for held physical FKML coordinates

In the normalization with location one and scale t, fixed location gives
the radial shape direction. Fixed scale gives the direction (t²,−r²).
A second-order reciprocal identity controls the curvature in the latter case.

## Deviations
The scaled endpoint report must be tight. The fixed-scale result also
uses a preliminary localization bound on the shapes.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory Filter Topology Real Asymptotics.Face
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLJoint
open Asymptotics.FKMLProfile
namespace Asymptotics.FKMLHeld

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)
variable {t r K : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {Q : ℕ → Ω → Chart}

private theorem fast {a : ℝ} (ha : 1 / 2 < a) (hb : BoundedInProbability P (report t r Q))
    (f : ℕ × Ω → ℝ)
    (hf : ∀ i, |(i.1 : ℝ) ^ a * f i| ≤ ‖report t r Q i.1 i.2‖) :
    Tendsto (fun i ↦ √(i.1:ℝ) * f i) (highProbability P) (𝓝 0) := by
  rw [Metric.tendsto_nhds]
  intro ε hε
  apply highProbability_of_bounded hb
  intro R hR
  have h := ((tendsto_rpow_neg_atTop (sub_pos.mpr ha)).comp
    tendsto_natCast_atTop_atTop).mul_const R
  rw [zero_mul] at h
  filter_upwards [highProbability_atTop P (h.eventually (gt_mem_nhds hε)),
    highProbability_atTop P (eventually_gt_atTop 0)] with i hi hn
  intro hi'
  have hn' : 0 < (i.1:ℝ) := by exact_mod_cast hn
  rw [Real.dist_eq,sub_zero]
  apply lt_of_le_of_lt _ hi
  change _ ≤ (i.1:ℝ)^(-(a-1/2)) * R
  refine le_trans ?_ (mul_le_mul_of_nonneg_left ((hf i).trans hi') (by positivity))
  rw [abs_mul,abs_mul,abs_of_pos (sqrt_pos.mpr hn'),abs_of_pos (rpow_pos_of_pos hn' a),
    neg_sub,rpow_sub hn',← sqrt_eq_rpow,← mul_assoc,div_mul_cancel₀ _ (by positivity)]

private theorem endpoints (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hb : BoundedInProbability P (report t r Q)) :
    Tendsto (fun i ↦ √(i.1:ℝ) * (toChart t r (Q i.1 i.2)).1.1) (highProbability P) (𝓝 0) ∧
    Tendsto (fun i ↦ √(i.1:ℝ) * (toChart t r (Q i.1 i.2)).1.2) (highProbability P) (𝓝 0) := by
  constructor
  · apply fast ht.1 hb
    intro i
    rw [Prod.norm_def]
    exact le_max_left _ _
  · apply fast hr.1 hb
    intro i
    rw [Prod.norm_def]
    exact le_max_right _ _

private theorem remainder {f : ℕ × Ω → ℝ}
    (hw : ∀ᶠ i in highProbability P, |f i| ≤ K * logWindow i.1) :
    Tendsto (fun i ↦ √(i.1:ℝ) * (f i)^2) (highProbability P) (𝓝 0) := by
  have hh := (((isLittleO_log_rpow_atTop (show (0:ℝ)<1/2 by norm_num)).tendsto_div_nhds_zero.comp
    tendsto_natCast_atTop_atTop).const_mul (K^2))
  rw [mul_zero] at hh
  have hn : Tendsto (fun i : ℕ × Ω ↦ i.1) (highProbability P) atTop :=
    fun _ ha ↦ highProbability_atTop P ha
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hh.comp hn)
    (Eventually.of_forall fun i ↦ by positivity)
  filter_upwards [hw,highProbability_atTop P (eventually_gt_atTop 0)] with i hi hi'
  have h1 : 1 ≤ (i.1:ℝ) := by exact_mod_cast hi'
  have h0 := zero_lt_one.trans_le h1
  change _ ≤ K^2 * (log (i.1:ℝ) / (i.1:ℝ)^(1/2:ℝ))
  rw [← sqrt_eq_rpow,← sq_abs (f i)]
  refine le_trans (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (abs_nonneg _) hi 2)
    (sqrt_nonneg _)) ?_
  rw [mul_pow,logWindow,Real.sq_sqrt (div_nonneg (log_nonneg h1) h0.le)]
  apply le_of_eq
  field_simp
  rw [Real.sq_sqrt h0.le]
  ring

def Geometry (P : Measure Ω) (t r : ℝ) (Q : ℕ → Ω → Chart) (d : Pair) :=
  TendstoInMeasure P (fun n w ↦ fluctuation t r Q n w -
    projectScore t r d (op (info t r) (fluctuation t r Q n w))) atTop (fun _ ↦ 0)

private theorem geometry_of_error (ht : t ∈ Frac) (hr : r ∈ Frac) (d : Pair)
    (a : ℕ × Ω → ℝ)
    (he : Tendsto (fun i ↦ √(i.1 : ℝ) • ((Q i.1 i.2).2 - (t, r) - a i • d))
      (highProbability P) (𝓝 (0 : Pair))) : Geometry P t r Q d := by
  let B : V →L[ℝ] V := ContinuousLinearMap.id ℝ V - (projectScore t r d).comp (op (info t r))
  have hv : Continuous vec := by
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
    apply continuous_pi
    intro i
    fin_cases i <;> simp [continuous_fst,continuous_snd]
  have hz : vec 0 = 0 := by ext j; fin_cases j <;> rfl
  have hh := (B.continuous.comp hv).continuousAt.tendsto.comp he
  simp only [Function.comp_apply,hz,map_zero] at hh
  have hh' : Tendsto (fun i ↦ B (fluctuation t r Q i.1 i.2)) (highProbability P) (𝓝 0) := by
    refine hh.congr' (Eventually.of_forall fun i ↦ ?_)
    let p : Chart := ((0,0),(t,r) + a i • d)
    have hp : p.2 ∈ shapeLine t r d := ⟨a i,by simp [p]⟩
    have hb : B (shapeShift t r i.1 p) = 0 := sub_eq_zero.mpr (project_fix ht hr hp i.1).symm
    have hx : vec (√(i.1:ℝ) • ((Q i.1 i.2).2 - (t,r) - a i • d)) =
        fluctuation t r Q i.1 i.2 - shapeShift t r i.1 p := by
      simp only [fluctuation,shapeShift,toChart,p,add_sub_cancel_left,← smul_sub]
      ext j
      fin_cases j <;> simp [vec,mul_sub]
    simp only [Function.comp_apply]
    rw [hx,map_sub,hb,sub_zero]
  rw [Geometry,tendstoInMeasure_iff_dist]
  intro ε hε
  simpa [not_lt,B] using highProbability_iff.mp (Metric.tendsto_nhds.mp hh' ε hε)

variable (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hlim : Tendsto (fun i ↦ toChart t r (Q i.1 i.2)) (highProbability P) (𝓝 (truth t r)))
    (hb : BoundedInProbability P (report t r Q))

include ht hr hlim hb

private theorem location_error
    (hh : ∀ᶠ i in highProbability P, (Q i.1 i.2).1.1 = 1) :
    Tendsto (fun i ↦ √(i.1:ℝ) • ((Q i.1 i.2).2 - (t,r) -
      (((Q i.1 i.2).1.2-t)/t) • (t,r))) (highProbability P) (𝓝 (0 : Pair)) := by
  obtain ⟨hl,hu⟩ := endpoints ht hr hb
  have h := (hl.neg.mul hlim.snd_nhds.fst_nhds).prodMk_nhds (hu.neg.mul hlim.snd_nhds.snd_nhds)
  simp only [neg_zero,zero_mul] at h
  refine h.congr' ?_
  filter_upwards [hh,hlim.eventually (localSet_mem ht hr)] with i hi hi'
  have ha : 0 < (Q i.1 i.2).2.1 := hi'.1.1
  have hb' : 0 < (Q i.1 i.2).2.2 := hi'.2.1.1
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  let q := Q i.1 i.2
  apply Prod.ext
  · change _ = √(i.1:ℝ) * (q.2.1-t - ((q.1.2-t)/t)*t)
    simp only [q,toChart,hi]
    field_simp
    ring
  · change _ = √(i.1:ℝ) * (q.2.2-r - ((q.1.2-t)/t)*r)
    simp only [q,toChart,hi]
    field_simp
    ring

theorem location_geometry
    (hh : ∀ᶠ i in highProbability P, (Q i.1 i.2).1.1 = 1) :
    Geometry P t r Q (t,r) :=
  geometry_of_error ht hr (t,r) (fun i ↦ ((Q i.1 i.2).1.2-t)/t)
    (location_error ht hr hlim hb hh)

theorem both_geometry
    (hh : ∀ᶠ i in highProbability P, (Q i.1 i.2).1.1 = 1 ∧ (Q i.1 i.2).1.2 = t) :
    Geometry P t r Q 0 := by
  apply geometry_of_error ht hr 0 (fun _ ↦ 0)
  refine (location_error ht hr hlim hb (hh.mono fun _ h ↦ h.1)).congr' ?_
  filter_upwards [hh] with i hi
  simp [hi.2]

theorem scale_geometry
    (hw : ∀ᶠ i in highProbability P, ‖(Q i.1 i.2).2 - (t, r)‖ ≤ K * logWindow i.1)
    (hh : ∀ᶠ i in highProbability P, (Q i.1 i.2).1.2 = t) :
    Geometry P t r Q (t^2,-r^2) := by
  apply geometry_of_error ht hr (t^2,-r^2) (fun i ↦ (1-(Q i.1 i.2).1.1)/t)
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  obtain ⟨hl,hu⟩ := endpoints ht hr hb
  have hw1 := remainder (K := K) (f := fun i ↦ (Q i.1 i.2).2.1 - t)
    (hw.mono fun i hi ↦ (le_max_left _ _).trans (show max ‖(Q i.1 i.2).2.1-t‖
      ‖(Q i.1 i.2).2.2-r‖ ≤ _ from hi))
  have hw2 := remainder (K := K) (f := fun i ↦ (Q i.1 i.2).2.2 - r)
    (hw.mono fun i hi ↦ (le_max_right _ _).trans (show max ‖(Q i.1 i.2).2.1-t‖
      ‖(Q i.1 i.2).2.2-r‖ ≤ _ from hi))
  have h := ((hw1.div hlim.snd_nhds.fst_nhds ht0.ne').sub (hl.mul_const t)).prodMk_nhds
    ((hw2.div hlim.snd_nhds.snd_nhds hr0.ne').sub (hu.mul_const r))
  simp only [zero_div,zero_mul,sub_zero] at h
  refine h.congr' ?_
  filter_upwards [hh,hlim.eventually (localSet_mem ht hr)] with i hi hi'
  have ha : 0 < (Q i.1 i.2).2.1 := hi'.1.1
  have hb' : 0 < (Q i.1 i.2).2.2 := hi'.2.1.1
  let q := Q i.1 i.2
  apply Prod.ext
  · change _ = √(i.1:ℝ) * (q.2.1-t - ((1-q.1.1)/t)*t^2)
    simp only [q,toChart,hi,Pi.div_apply]
    field_simp
    ring
  · change _ = √(i.1:ℝ) * (q.2.2-r - ((1-q.1.1)/t)*(-r^2))
    simp only [q,toChart,hi,Pi.div_apply]
    field_simp
    ring

end Asymptotics.FKMLHeld
