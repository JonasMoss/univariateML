module

public import Asymptotics.Families.FKMLLinkedCompare
import all Asymptotics.Families.FKMLFractionalOptimal
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The linearly tilted pair of fractional endpoint criteria

Subtract the exact directional score at the reported shift. The resulting
concave criterion on the linked domain is maximized at that shift. The
tilt and the maximizing point and value are measurable for measurable fits.

## Deviations
Both shapes equal the same fractional value. This finite sample identity
uses strict support and the displacement relation on a high probability event.
The size of the tilt is treated separately.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory ProbabilityTheory Filter Topology Asymptotics.Face
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLJoint
open Asymptotics.Edge Asymptotics.Endpoint
namespace Asymptotics.FKMLLinked

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {t c : ℝ} {Q : ℕ → Ω → Chart}

def linkedDomain (D E : Set ℝ) (c : ℝ) := {z | c * z ∈ D ∧ z ∈ E}

def tilted (f g : ℝ → ℝ) (c d z : ℝ) := f (c * z) + g z - d * z

def tilt (s : IIDSample P unitLaw) (t c : ℝ) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  (c * pole t t (fun j ↦ (orientedLeft s).obs j w) n (toChart t t (Q n w)).1.1 +
    pole t t (fun j ↦ (orientedRight s).obs j w) n (toChart t t (Q n w)).1.2) / (n : ℝ)^t

theorem tilt_measurable (s : IIDSample P unitLaw) (t c : ℝ)
    (hm : ∀ n, AEMeasurable (Q n) P) (n : ℕ) : AEMeasurable (tilt s t c Q n) P := by
  have hu := ((measurable_toChart t t).comp_aemeasurable (hm n)).fst
  have h₁ (i) := (measurable_gap t t).comp_aemeasurable ((orientedLeft s).law i).aemeasurable
  have h₂ (i) := (measurable_gap t t).comp_aemeasurable ((orientedRight s).law i).aemeasurable
  unfold tilt pole poleTerm
  simp only [Function.comp_def] at h₁ h₂
  fun_prop

theorem tilt_peak_measurable (s : IIDSample P unitLaw) (t c : ℝ)
    (hm : ∀ n, AEMeasurable (Q n) P) (n : ℕ) :
    AEMeasurable (fun w ↦ ((report t t Q n w).2,
      tilted (objective t t (leftGaps s t t) n w) (objective t t (rightGaps s t t) n w)
        c (tilt s t c Q n w) (report t t Q n w).2)) P := by
  have h₁ (i) := ((leftGaps s t t).law i).aemeasurable
  have h₂ (i) := ((rightGaps s t t).law i).aemeasurable
  have hr : AEMeasurable (fun w ↦ (report t t Q n w).2) P :=
    ((measurable_toChart t t).comp_aemeasurable (hm n)).fst.snd.const_mul _
  have hd := tilt_measurable s t c hm n
  apply hr.prodMk
  unfold tilted objective Window.sampleLog Window.logMark Window.sampleDistance
  fun_prop

theorem tilted_concave {D E : Set ℝ} {f g : ℝ → ℝ} (hf : ConcaveOn ℝ D f)
    (hg : ConcaveOn ℝ E g) (c d : ℝ) :
    ConcaveOn ℝ (linkedDomain D E c) (tilted f g c d) := by
  have he (x y a b : ℝ) : c * (a • x + b • y) = a • (c*x) + b • (c*y) := by
    simp only [smul_eq_mul]
    ring
  constructor
  · intro x hx y hy a b ha hb hab
    exact ⟨by rw [he]; exact hf.1 hx.1 hy.1 ha hb hab, hg.1 hx.2 hy.2 ha hb hab⟩
  · intro x hx y hy a b ha hb hab
    have h₁ := hf.2 hx.1 hy.1 ha hb hab
    have h₂ := hg.2 hx.2 hy.2 ha hb hab
    unfold tilted
    rw [he]
    simp only [smul_eq_mul] at h₁ h₂ ⊢
    linarith only [h₁,h₂]

private theorem tangent (ht : t ∈ Frac) (s : IIDSample P unitLaw)
    (y : IIDSample P (gapLaw t t)) (hy : ∀ j w, y.obs j w = gap t t (s.obs j w))
    {n : ℕ} {w : Ω} {z : ℝ} (hn : 0 < n)
    (hi : Interior t t (fun j ↦ s.obs j w) n z) :
    let u := (n : ℝ)^t * z
    ConcaveOn ℝ (region t t y n w) (objective t t y n w) ∧
    u ∈ region t t y n w ∧
    ∀ v ∈ region t t y n w, objective t t y n w v - objective t t y n w u ≤
      (v-u) * (pole t t (fun j ↦ s.obs j w) n z / (n : ℝ)^t) := by
  let u := (n : ℝ)^t * z
  have hr : 0 < (n : ℝ)^t := Real.rpow_pos_of_pos (Nat.cast_pos.mpr hn) _
  have hw (i : ℕ) (hi' : i < n) : 0 < y.obs i w := by rw [hy]; exact (hi i hi').1
  have hu : u ∈ region t t y n w := by
    intro i hi'
    simp only [u, rate, hy, ← mul_add]
    exact mul_pos hr (hi i hi').2
  refine ⟨canonical_concave (exponent ht).1 y hn hw, hu, ?_⟩
  intro v hv
  change objective t t y n w v - objective t t y n w u ≤
    (v-u) * (pole t t (fun j ↦ s.obs j w) n z / (n : ℝ)^t)
  by_cases he : v = u
  · simp [he]
  have hr' : 0 < scale 1 (1/t) n := by rw [rate]; exact hr
  have hs := Finset.sum_lt_sum_of_nonempty
    (show (Finset.range n).Nonempty from ⟨0, Finset.mem_range.mpr hn⟩)
    (fun i hi' ↦ mark_tangent (mul_pos hr' (hw i (Finset.mem_range.mp hi')))
      (hv i (Finset.mem_range.mp hi')) (hu i (Finset.mem_range.mp hi')) he)
  rw [Finset.sum_sub_distrib, ← Finset.mul_sum] at hs
  have hb := mul_lt_mul_of_pos_left hs (sub_pos.mpr (exponent ht).1)
  have hscore := score_identity y hn w u (p := fun j ↦ s.obs j w) (fun j ↦ hy j w)
  rw [show u / (n:ℝ)^t = z from mul_div_cancel_left₀ _ hr.ne'] at hscore
  unfold pole
  rw [← hscore]
  unfold objective Window.sampleLog Window.sampleDistance Edge.score
  linear_combination hb.le

theorem tilt_success (s : IIDSample P unitLaw) (ht : t ∈ Frac) {c : ℝ} {Q : ℕ → Ω → Chart}
    (h : ∀ᶠ i in highProbability P,
      Interior t t (fun j ↦ (orientedLeft s).obs j i.2) i.1 (toChart t t (Q i.1 i.2)).1.1 ∧
      Interior t t (fun j ↦ (orientedRight s).obs j i.2) i.1 (toChart t t (Q i.1 i.2)).1.2 ∧
      (toChart t t (Q i.1 i.2)).1.1 = c * (toChart t t (Q i.1 i.2)).1.2) :
    Tendsto (fun n ↦ P {w | ¬ (
      let D := linkedDomain (region t t (leftGaps s t t) n w) (region t t (rightGaps s t t) n w) c
      let f := tilted (objective t t (leftGaps s t t) n w) (objective t t (rightGaps s t t) n w)
        c (tilt s t c Q n w)
      let z := (report t t Q n w).2
      ConcaveOn ℝ D f ∧ z ∈ D ∧ IsMaxOn f D z)}) atTop (𝓝 0) := by
  suffices hh : ∀ᶠ i in highProbability P,
      let D := linkedDomain (region t t (leftGaps s t t) i.1 i.2)
        (region t t (rightGaps s t t) i.1 i.2) c
      let f := tilted (objective t t (leftGaps s t t) i.1 i.2)
        (objective t t (rightGaps s t t) i.1 i.2) c (tilt s t c Q i.1 i.2)
      let z := (report t t Q i.1 i.2).2
      ConcaveOn ℝ D f ∧ z ∈ D ∧ IsMaxOn f D z from highProbability_iff.mp hh
  filter_upwards [h, highProbability_atTop P (eventually_gt_atTop 0)] with i hi hn
  have hl := tangent ht (orientedLeft s) (leftGaps s t t) (fun _ _ ↦ rfl) hn hi.1
  have hr := tangent ht (orientedRight s) (rightGaps s t t) (fun _ _ ↦ rfl) hn hi.2.1
  have he : (i.1 : ℝ)^t * (toChart t t (Q i.1 i.2)).1.1 =
      c * ((i.1 : ℝ)^t * (toChart t t (Q i.1 i.2)).1.2) := by rw [hi.2.2, mul_left_comm]
  dsimp only at hl hr ⊢
  rw [he] at hl
  refine ⟨tilted_concave hl.1 hr.1 _ _, ⟨hl.2.1, hr.2.1⟩, ?_⟩
  intro v hv
  have h₁ := hl.2.2 _ hv.1
  have h₂ := hr.2.2 _ hv.2
  change tilted _ _ _ _ v ≤ tilted _ _ _ _ _
  unfold tilted tilt report scaledReport
  linear_combination h₁ + h₂

end Asymptotics.FKMLLinked
