module

public import Asymptotics.Families.GB2CubicMoving
import Mathlib.Topology.Order.Compact

set_option linter.style.header false

/-! # Profiling the actual GB2 likelihood across the sharp join

For a fixed compact set of joins and positive rates, maximize the
log likelihood at each width. Subtract the best sharp likelihood over
the very same set. The result is a continuous path, including at zero,
and is measurable as a function of the observations.

## Deviations

The compact set is deterministic. It need not be rectangular, have
interior, contain the truth, or have a unique sharp maximizing point.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory Set
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift GB2DoubleParetoEnvelope
noncomputable section

abbrev Regular := ℝ × ℝ × ℝ

structure Search where
  region : Set Regular
  compact : IsCompact region
  ne : region.Nonempty
  pos : ∀ p ∈ region, 0 < p.2.1 ∧ 0 < p.2.2

instance (K : Search) : CompactSpace K.region := isCompact_iff_compactSpace.mp K.compact
instance (K : Search) : Nonempty K.region := K.ne.to_subtype

def Search.within (K : Search) (A B b : ℝ) :=
  ∀ p ∈ K.region, Nearby A B b p.1 p.2.1 p.2.2

def jointLog (n : ℕ) (x : ℕ → ℝ) (u : ℝ) (p : Regular) :=
  ∑ i ∈ Finset.range n, (limitLog p.2.1 p.2.2 p.1 (x i) +
    ratio p.2.1 p.2.2 u (x i - p.1))

theorem jointLog_sharp (n : ℕ) (x : ℕ → ℝ) (p : Regular) :
    jointLog n x 0 p = ∑ i ∈ Finset.range n, limitLog p.2.1 p.2.2 p.1 (x i) := by
  simp [jointLog]

theorem jointLog_smooth (n : ℕ) (x : ℕ → ℝ) {u : ℝ} (hu : 0 < u)
    {p : Regular} (hp : 0 < p.2.1 ∧ 0 < p.2.2) :
    jointLog n x u p =
      ∑ i ∈ Finset.range n, GB2LogLaw.logDensity p.1 u⁻¹ (p.2.1*u) (p.2.2*u) (x i) := by
  apply Finset.sum_congr rfl
  intro i _
  rw [ratio_eq hp.1 hp.2 hu, GB2LogLaw.logDensity_eq, GB2LogLaw.logDensity_eq]
  unfold limitLog
  simp only [zero_sub, neg_sub, sub_zero]
  ring

theorem continuous_layer : Continuous (fun p : ℝ × ℝ ↦ layer p.1 p.2) := by
  apply continuous_iff_continuousAt.mpr
  intro p
  by_cases hp : p.1 = 0
  · rw [ContinuousAt, hp, layer_zero]
    have h := (continuous_fst.abs.tendsto p)
    rw [hp, abs_zero] at h
    refine squeeze_zero_norm (fun t ↦ ?_) h
    unfold layer
    rw [norm_mul, Real.norm_eq_abs, norm_of_nonneg (LeftGB2DoubleParetoMoment.kernel_pos _).le]
    exact mul_le_of_le_one_right (abs_nonneg _) ((LeftGB2DoubleParetoMoment.kernel_bound _).trans
      (exp_le_one_iff.mpr (neg_nonpos.mpr (abs_nonneg _))))
  unfold layer LeftGB2DoubleParetoMoment.kernel
  fun_prop (disch := first | exact hp | positivity)

private theorem joint_cont {Y : Type*} [TopologicalSpace Y] {x : Y → ℕ → ℝ} {u : Y → ℝ}
    {p : Y → Regular} (n : ℕ) (hx : Continuous x) (hu : Continuous u) (hp : Continuous p)
    (hw : ∀ y, 0 ≤ u y) (hpos : ∀ y, 0 < (p y).2.1 ∧ 0 < (p y).2.2) :
    Continuous (fun y ↦ jointLog n (x y) (u y) (p y)) := by
  have hg (f : Y → ℝ) (hf : Continuous f) (hf' : ∀ y, 0 < f y) :
      Continuous (fun y ↦ log (Gamma (f y))) := by
    apply continuous_iff_continuousAt.mpr
    intro y
    exact ((hasDerivAt_Gamma_of_pos (hf' y)).continuousAt.comp hf.continuousAt).log
      (Gamma_pos_of_pos (hf' y)).ne'
  have hl (y) := (hpos y).1
  have hr (y) := (hpos y).2
  have ho : Continuous (fun y ↦ offset (p y).2.1 (p y).2.2 (u y)) := by
    unfold offset correction
    apply Continuous.sub
    · apply Continuous.sub <;> apply hg <;>
        first | fun_prop | intro y; positivity [hl y, hr y, hw y]
    · apply hg <;> first | fun_prop | intro y; positivity [hl y, hr y, hw y]
  unfold jointLog
  apply continuous_finsetSum
  intro i _
  have hi := (continuous_apply i).comp hx
  have hsharp : Continuous (fun y ↦ limitLog (p y).2.1 (p y).2.2 (p y).1 (x y i)) := by
    unfold limitLog
    fun_prop (disch := intro y; positivity [hl y, hr y])
  simp only [ratio, bump_eq]
  exact hsharp.add (ho.sub ((hp.snd.fst.add hp.snd.snd).mul
    (continuous_layer.comp (hu.prodMk (hi.sub hp.fst)))))

def maximum (K : Search) (n : ℕ) (x : ℕ → ℝ) (u : ℝ) :=
  sSup ((fun p : K.region ↦ jointLog n x u p.val) '' univ)

theorem attained (K : Search) (n : ℕ) (x : ℕ → ℝ) {u : ℝ} (hu : 0 ≤ u) :
    ∃ p ∈ K.region, maximum K n x u = jointLog n x u p ∧
      ∀ q ∈ K.region, jointLog n x u q ≤ jointLog n x u p := by
  have hc : Continuous (fun p : K.region ↦ jointLog n x u p.val) :=
    joint_cont n continuous_const continuous_const continuous_subtype_val (fun _ ↦ hu)
      (fun p ↦ K.pos _ p.property)
  obtain ⟨p, _, hp, h⟩ := isCompact_univ.exists_sSup_image_eq_and_ge
    univ_nonempty hc.continuousOn
  exact ⟨p.val, p.property, hp, fun q hq ↦ h ⟨q,hq⟩ (mem_univ _)⟩

theorem maximum_cont {Y : Type*} [TopologicalSpace Y] {x : Y → ℕ → ℝ} {u : Y → ℝ}
    (K : Search) (n : ℕ) (hx : Continuous x) (hu : Continuous u) (hw : ∀ y, 0 ≤ u y) :
    Continuous (fun y ↦ maximum K n (x y) (u y)) := by
  apply isCompact_univ.continuous_sSup (f := fun y (p : K.region) ↦ jointLog n (x y) (u y) p.val)
  exact joint_cont n (hx.comp continuous_fst) (hu.comp continuous_fst)
    (continuous_subtype_val.comp continuous_snd) (fun y ↦ hw y.1)
    (fun y ↦ K.pos _ y.2.property)

variable {T A B : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def profiled (hT : 0 < T) (K : Search) (n : ℕ) (x : ℕ → ℝ) : Paths :=
  ⟨fun p ↦ maximum K n x (step n * width T p) - maximum K n x 0,
    (maximum_cont K n continuous_const ((width_continuous T).const_mul _)
      (scaled_width hT n)).sub continuous_const⟩

theorem profiled_continuous (hT : 0 < T) (K : Search) (n : ℕ) :
    Continuous (profiled hT K n) := by
  apply ContinuousMap.continuous_of_continuous_uncurry
  exact (maximum_cont K n continuous_fst (((width_continuous T).comp continuous_snd).const_mul _)
    (fun z ↦ scaled_width hT n z.2)).sub
    (maximum_cont K n continuous_fst continuous_const (fun _ ↦ le_rfl))

def data (s : IIDSample P (law A B)) (ω : Ω) (i : ℕ) := s.obs i ω

theorem profiled_meas (s : IIDSample P (law A B)) (hT : 0 < T) (K : Search) (n : ℕ) :
    AEMeasurable (fun ω ↦ profiled hT K n (data s ω)) P :=
  (profiled_continuous hT K n).measurable.comp_aemeasurable
    (aemeasurable_pi_iff.mpr fun i ↦ (s.law i).aemeasurable)

end
end Asymptotics.GB2Cubic
end
