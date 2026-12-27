module

public import Asymptotics.Families.FKMLSlowCriterion
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The scalar slow-shape optimizer in the mixed FKML regime

## Deviations
Issue #114. Location, scale and the fast shape are held at truth.
The law below takes the quadratic comparison on the fixed endpoint
as a hypothesis. The lower shape constraint is retained.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLGlobal Asymptotics.FKMLFractional Asymptotics.Endpoint
namespace Asymptotics.FKMLMixed

attribute [local instance] poissonLaw_probability

variable {t r : ℝ}

def slowProjection (t r z : ℝ) : ℝ :=
  if r = -1 then max 0 (z / info t r 2 2) else z / info t r 2 2

private theorem criterion_axis (t r : ℝ) (z : V) (x : ℝ) :
    Face.criterion (Matrix.toEuclideanCLM (𝕜 := ℝ) (info t r)) z
      (x • EuclideanSpace.single 2 1) = info t r 2 2 * x ^ 2 / 2 - z 2 * x := by
  rw [Face.criterion, map_smul, real_inner_smul_left, real_inner_smul_right, slow_entry,
    real_inner_smul_right, EuclideanSpace.inner_single_right]
  simp
  ring

private theorem scalar_solution {J z x : ℝ} (hJ : 0 < J) (hx : r = -1 → 0 ≤ x)
    (h : ∀ y : ℝ, (r = -1 → 0 ≤ y) → J * x ^ 2 / 2 - z * x ≤ J * y ^ 2 / 2 - z * y) :
    x = if r = -1 then max 0 (z / J) else z / J := by
  have hsol (hy : r = -1 → 0 ≤ z / J) : x = z / J := by
    have hi := h (z / J) hy
    by_contra hn
    have hpos := mul_pos hJ (sq_pos_of_ne_zero (sub_ne_zero.mpr hn))
    have he := mul_div_cancel₀ z hJ.ne'
    linarith only [hi, hpos, congrArg (fun u ↦ u * x) he, congrArg (fun u ↦ u * (z / J)) he]
  split
  next hr =>
    rcases le_total 0 z with hz|hz
    · have hy := div_nonneg hz hJ.le
      rw [max_eq_right hy]
      exact hsol fun _ ↦ hy
    rw [max_eq_left (div_nonpos_of_nonpos_of_nonneg hz hJ.le)]
    by_contra hn
    linarith only [h 0 (fun _ ↦ le_rfl), mul_pos hJ (sq_pos_of_ne_zero hn),
      mul_nonpos_of_nonpos_of_nonneg hz (hx hr)]
  next hr => exact hsol fun he ↦ (hr he).elim

theorem slow_optimizer (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2))
    (f : Free) (hσ : f.scale = false) (ha : f.fast = false) (hb : f.slow = true) (z : V) :
    optimizer ht hr f z 2 = slowProjection t r (z 2) := by
  obtain ⟨hv, hm⟩ := optimizer_spec ht hr f z
  let v := optimizer ht hr f z
  have h₀ : v 0 = 0 := hv.2.1 hσ
  have h₁ : v 1 = 0 := hv.2.2.1 ha
  have he : v = v 2 • EuclideanSpace.single 2 1 := by
    ext i
    fin_cases i <;> simp [h₀, h₁]
  apply scalar_solution (moments ht hr).posDef.diag_pos hv.2.2.2.2
  intro y hy
  have hy' : (y • EuclideanSpace.single 2 1 : V) ∈ cone t r f := by
    simpa [cone, hb] using hy
  have hcmp := hm hy'
  change Face.criterion _ z v ≤ Face.criterion _ z (y • EuclideanSpace.single 2 1) at hcmp
  rwa [he, criterion_axis, criterion_axis] at hcmp

variable {q : Chart} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {a b : Option ℝ} {Q : ℕ → Ω → Chart} [IsProbabilityMeasure P]

private theorem slow_reduce (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2))
    (f : Free) (hσ : f.scale = false) (ha : f.fast = false) (hb : f.slow = true)
    {X : ℕ → Ω → ℝ}
    (h : TendstoInDistribution X atTop (fun z : PoissonSpace × V ↦ optimizer ht hr f z.2 2)
      (fun _ ↦ P) ((poissonLaw (1 / t)).prod (multivariateGaussian 0 (info t r)))) :
    TendstoInDistribution X atTop (slowProjection t r) (fun _ ↦ P)
      (gaussianReal 0 (info t r 2 2).toNNReal) := by
  have hg : MeasurePreserving (fun z : V ↦ z 2) (multivariateGaussian 0 (info t r))
      (gaussianReal 0 (info t r 2 2).toNNReal) :=
    measurePreserving_eval_multivariateGaussian (μ := (0 : V))
      (moments ht hr).posDef.posSemidef
  have hp := hg.comp (measurePreserving_snd (μ := poissonLaw (1 / t)))
  have hm : Measurable (slowProjection t r) := by
    unfold slowProjection
    by_cases h : r = -1 <;> simp only [h, ↓reduceIte] <;> fun_prop
  have he : (fun z : PoissonSpace × V ↦ optimizer ht hr f z.2 2) =
      slowProjection t r ∘ ((fun z : V ↦ z 2) ∘ Prod.snd) :=
    funext fun z ↦ slow_optimizer ht hr f hσ ha hb z.2
  refine ⟨h.forall_aemeasurable, hm.aemeasurable, ?_⟩
  have hlim := h.tendsto
  rw! [he, ← Measure.map_map hm hp.measurable, hp.map_eq] at hlim
  exact hlim

/-- Limit along the slow axis from a quadratic likelihood comparison. -/
theorem slow_shape_of_bound (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hk : q ∈ holds (some q.1.1) (some q.1.2) a b)
    (hd : side d a b = some (orient d q).2.1) (hr' : side d b a = none)
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : HeldFit s hq q.1.1 (some q.1.2) a b Q)
    (hc : SliceControl s d hq q.1.1 (some q.1.2) a b Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ √(n : ℝ) *
      ((orient d (Q n w)).2.2 - (orient d q).2.2)) atTop
      (slowProjection (orient d q).2.1 (orient d q).2.2) (fun _ ↦ P)
      (gaussianReal 0 (info (orient d q).2.1 (orient d q).2.2 2 2).toNNReal) := by
  let f := fixed d (some q.1.2) a b
  have ha : f.fast = false := by simp [f, fixed, free, hd]
  have hb : f.slow = true := by simp [f, fixed, free, hr']
  have H := held_joint_control s d hq ht hr hk hm hf
    (by simp [Free.active, fixed, free, hd]) (fun _ ↦ hc)
  apply slow_reduce ht hr f rfl ha hb
  exact H.continuous_comp ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2).comp continuous_snd)

end Asymptotics.FKMLMixed
