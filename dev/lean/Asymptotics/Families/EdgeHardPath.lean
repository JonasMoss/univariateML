module

public import Asymptotics.Families.EdgeHinge
public import Asymptotics.Families.EdgeAugment
public import Asymptotics.Families.EdgeLikelihood

set_option linter.style.header false

/-! # The held-shape likelihood at the capped hard contact

Reading the added hinge coordinate gives the least of the observed
depths and the cap, independently of the other marks. Freezing the join
there and taking zero width gives a random continuous path in the broad
scale coordinate.

## Deviations

The cap is retained, even if there is no observation in the window.
The least-depth interpretation assumes positive observations and a
positive cap. Measurability does not require these assumptions.
-/

@[expose] public section

open Set MeasureTheory

namespace Asymptotics.ThinEdge
open HalfFacePathLaw

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}

noncomputable def capDepth (s : IIDSample P ν) (c R : ℝ) (n : ℕ) (ω : Ω) : ℝ :=
  firstRead (c * R) (hingePart (markPath s (augment c R (fun _ ↦ (0 : C(unitInterval, ℝ)))) n ω))

theorem capDepth_eq (s : IIDSample P ν) (c R : ℝ) {T : Type*} [MetricSpace T]
    (g : ℝ → C(T, ℝ)) (n : ℕ) (ω : Ω) :
    firstRead (c * R) (hingePart (markPath s (augment c R g) n ω)) = capDepth s c R n ω := by
  unfold capDepth
  apply congrArg (firstRead (c * R))
  ext t
  rw [hingePart_markPath, hingePart_markPath]

theorem capDepth_least (s : IIDSample P ν) {c R : ℝ} (hc : 0 < c) (hR : 0 < R)
    (n : ℕ) {ω : Ω} (hx : ∀ i, 0 < s.obs i ω) :
    IsLeast (insert (c * R) (range (depths s c n ω))) (capDepth s c R n ω) := by
  apply firstRead_spec (mul_pos hc hR)
  · exact fun i ↦ mul_nonneg (mul_nonneg hc.le (Nat.cast_nonneg n)) (hx i).le
  · exact hingePart_markPath s c R _ n ω

theorem capDepth_meas (s : IIDSample P ν) (c R : ℝ) (n : ℕ) :
    AEMeasurable (capDepth s c R n) P := by
  have hg := augment_cont c R (continuous_const (y := (0 : C(unitInterval, ℝ))) (X := ℝ))
  have hm := ((firstRead_cont (c * R)).comp (hingePart_cont unitInterval)).measurable
  exact hm.comp_aemeasurable (Finset.aemeasurable_fun_sum (Finset.univ : Finset (Fin n))
    fun i _ ↦ hg.measurable.comp_aemeasurable ((s.law i).aemeasurable.const_mul (n : ℝ)))

variable {L : ℝ → ℝ → ℝ} {φ : ℝ → ℝ} {c v : ℝ}

local notation "E" => EuclideanSpace ℝ (Fin 1)

noncomputable def hardPath (s : IIDSample P ν) (h : Family L c v) (hφ : Continuous φ)
    (R : ℝ) (κ : C(unitInterval, E)) (n : ℕ) (ω : Ω) : C(unitInterval, ℝ) where
  toFun t := heldGain (L v) φ c (fun i : Fin n ↦ s.obs i ω) (capDepth s c R n ω) 0 (κ t 0)
  continuous_toFun := by
    have ht : Continuous (fun t ↦ κ t 0) :=
      (PiLp.continuous_apply 2 (fun _ : Fin 1 ↦ ℝ) 0).comp κ.continuous
    simp only [heldGain, sampleGain, zero_div, add_zero, Real.log_one, mul_zero, div_zero,
      max_self, h.zero _ h.shape, Finset.sum_const_zero, sub_zero]
    unfold broadGain
    fun_prop (disch := intros; positivity)

theorem hardPath_meas (s : IIDSample P ν) (h : Family L c v) (hφ : Continuous φ)
    (R : ℝ) (κ : C(unitInterval, E)) (n : ℕ) :
    AEMeasurable (hardPath s h hφ R κ n) P := by
  apply ContinuousMap.aemeasurable_iff_eval.mpr
  intro t
  change AEMeasurable (fun ω ↦
    heldGain (L v) φ c (fun i : Fin n ↦ s.obs i ω) (capDepth s c R n ω) 0 (κ t 0)) P
  simp only [heldGain, sampleGain, zero_div, add_zero, Real.log_one, mul_zero, div_zero,
    max_self, h.zero _ h.shape, Finset.sum_const_zero, sub_zero]
  apply Finset.aemeasurable_fun_sum
  intro i _
  have hm : Measurable (fun z : ℝ × ℝ ↦
      broadGain φ z.1 (z.2 / (n * c)) (κ t 0 / Real.sqrt n)) := by
    have hp := hφ.measurable
    unfold broadGain
    fun_prop
  exact hm.comp_aemeasurable ((s.law i).aemeasurable.prodMk (capDepth_meas s c R n))

end Asymptotics.ThinEdge
