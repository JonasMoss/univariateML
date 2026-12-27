module

public import Asymptotics.Families.FKMLMixedPeak
public import Asymptotics.Face.Exponential
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Optimizers of the mixed FKML power and Gaussian criteria

## Deviations
Issue #114. Coordinates are oriented from the fractional end. This is
the separated local experiment for arbitrary holds. Applying it to the
global FKML MLE requires a likelihood comparison at fitted parameters.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.Endpoint
namespace Asymptotics.FKMLMixed

attribute [local instance] poissonLaw_probability

/-- True means free. For a right fractional endpoint, fast is the right shape. -/
structure Free where
  loc : Bool
  scale : Bool
  fast : Bool
  slow : Bool

def Free.active (b : Free) := b.loc || b.scale || b.fast

/-- Differential of outward endpoint displacement in units of true scale
divided by t. Location is in true scale units, reflected for a right end. -/
def outward (t x y z : ℝ) := y - t * x - z / t

theorem active_iff (b : Free) {t : ℝ} (ht : 0 < t) :
    b.active = true ↔ ∀ d : ℝ, ∃ x y z : ℝ, (b.loc = false → x = 0) ∧
      (b.scale = false → y = 0) ∧ (b.fast = false → z = 0) ∧ outward t x y z = d := by
  constructor
  · intro h d
    by_cases hx : b.loc = true
    · refine ⟨-d / t, 0, 0, by simp [hx], by simp, by simp, ?_⟩
      unfold outward
      field_simp
      ring
    by_cases hy : b.scale = true
    · exact ⟨0, d, 0, by simp, by simp [hy], by simp, by simp [outward]⟩
    have hz : b.fast = true := by simpa [Free.active, hx, hy] using h
    refine ⟨0, 0, -d * t, by simp, by simp, by simp [hz], ?_⟩
    rw [outward, mul_zero, sub_self, mul_div_cancel_right₀ _ ht.ne', sub_neg_eq_add, zero_add]
  intro h
  obtain ⟨x, y, z, hx, hy, hz, he⟩ := h 1
  by_contra hn
  simp [Free.active] at hn
  simp [outward, hx hn.1.1, hy hn.1.2, hz hn.2] at he

/-- The fast displacement vanishes on the root-n scale. When location
is held this couples log scale to the fractional shape. -/
def cone (t r : ℝ) (b : Free) : Set V :=
  {v | (b.loc = false → t * v 0 = v 1) ∧ (b.scale = false → v 0 = 0) ∧
    (b.fast = false → v 1 = 0) ∧ (b.slow = false → v 2 = 0) ∧ (r = -1 → 0 ≤ v 2)}

theorem cone_iff {t r : ℝ} (ht : 0 < t) (b : Free) (v : V) :
    v ∈ cone t r b ↔ ∃ x : ℝ, outward t x (v 0) (v 1) = 0 ∧
      (b.loc = false → x = 0) ∧ (b.scale = false → v 0 = 0) ∧
      (b.fast = false → v 1 = 0) ∧ (b.slow = false → v 2 = 0) ∧ (r = -1 → 0 ≤ v 2) := by
  constructor
  · intro h
    refine ⟨(v 0 - v 1 / t) / t, ?_, ?_, h.2⟩
    · rw [outward, mul_div_cancel₀ _ ht.ne']
      ring
    intro hx
    rw [← h.1 hx, mul_div_cancel_left₀ _ ht.ne', sub_self, zero_div]
  rintro ⟨x, he, hx, hv⟩
  refine ⟨fun hl ↦ ?_, hv⟩
  rw [outward, hx hl, mul_zero, sub_zero, sub_eq_zero, eq_div_iff ht.ne'] at he
  exact (mul_comm _ _).trans he

theorem cone_closed (t r : ℝ) (b : Free) : IsClosed (cone t r b) := by
  have h (i : Fin 3) : Continuous (fun v : V ↦ v i) := PiLp.continuous_apply _ _ _
  simp only [cone, ofPred_and, ofPred_forall]
  exact (isClosed_iInter fun _ ↦ isClosed_eq (continuous_const.mul (h 0)) (h 1)).inter
    ((isClosed_iInter fun _ ↦ isClosed_eq (h 0) continuous_const).inter
      ((isClosed_iInter fun _ ↦ isClosed_eq (h 1) continuous_const).inter
        ((isClosed_iInter fun _ ↦ isClosed_eq (h 2) continuous_const).inter
          (isClosed_iInter fun _ ↦ isClosed_le continuous_const (h 2)))))

theorem cone_zero (t r : ℝ) (b : Free) : (0 : V) ∈ cone t r b := by simp [cone]

theorem cone_convex (t r : ℝ) (b : Free) : Convex ℝ (cone t r b) := by
  intro x hx y hy c d hc hd _
  refine ⟨?_, ?_, ?_, ?_, ?_⟩
  · intro h
    simp [← hx.1 h, ← hy.1 h]
    ring
  · intro h
    simp [hx.2.1 h, hy.2.1 h]
  · intro h
    simp [hx.2.2.1 h, hy.2.2.1 h]
  · intro h
    simp [hx.2.2.2.1 h, hy.2.2.2.1 h]
  intro h
  simpa using add_nonneg (mul_nonneg hc (hx.2.2.2.2 h)) (mul_nonneg hd (hy.2.2.2.2 h))

variable {t r : ℝ} (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2))

def optimizer (b : Free) :=
  Face.argmax (cone_closed t r b) (cone_zero t r b)
    (Face.matrixInformation (moments ht hr).posDef)

theorem optimizer_spec (b : Free) (z : V) :
    optimizer ht hr b z ∈ cone t r b ∧
    IsMinOn (Face.criterion (Matrix.toEuclideanCLM (𝕜 := ℝ) (info t r)) z)
      (cone t r b) (optimizer ht hr b z) :=
  Face.argmax_spec (cone_closed t r b) (cone_zero t r b)
    (Face.matrixInformation (moments ht hr).posDef) z

def report (b : Free) (x : (ℝ × ℝ) × V) :=
  let v := optimizer ht hr b x.2
  let p := if b.active then x.1 else (0, 0)
  ((p.1, v), p.2 - Face.criterion (Matrix.toEuclideanCLM (𝕜 := ℝ) (info t r)) x.2 v)

theorem report_continuous (b : Free) : Continuous (report ht hr b) := by
  have hv : Continuous (optimizer ht hr b) :=
    (Face.argmax_lipschitz (cone_closed t r b) (cone_convex t r b) (cone_zero t r b)
      (Face.matrixInformation (moments ht hr).posDef)).continuous
  have hp : Continuous (fun x : (ℝ × ℝ) × V ↦ if b.active then x.1 else (0, 0)) := by
    split <;> fun_prop
  exact (hp.fst.prodMk (hv.comp continuous_snd)).prodMk
    (hp.snd.sub ((Face.continuous_criterion _).comp
      (continuous_snd.prodMk (hv.comp continuous_snd))))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def ReportLaw (b : Free) (g : IIDSample P (gapLaw t r)) (Y : ℕ → Ω → ℝ) (Z : ℕ → Ω → V) :=
  TendstoInDistribution
    (fun n w ↦ report ht hr b ((Y n w, FKMLJoint.objective t r g n w (Y n w)), Z n w))
    atTop (fun z : PoissonSpace × V ↦ report ht hr b (FKMLJoint.peak (1 / t) z.1, z.2))
    (fun _ ↦ P) ((poissonLaw (1 / t)).prod (multivariateGaussian 0 (info t r)))

theorem PeakLaw.report_law {g : IIDSample P (gapLaw t r)} {Y : ℕ → Ω → ℝ} {Z : ℕ → Ω → V}
    (h : PeakLaw g Y Z) (b : Free) : ReportLaw ht hr b g Y Z :=
  TendstoInDistribution.continuous_comp (report_continuous ht hr b) h

theorem left_report (b : Free) (s : IIDSample P unitLaw) :
    ReportLaw ht hr b (leftGaps s t r) (oracle ht hr (leftGaps s t r))
      (normalizedScore s (score t r)) :=
  (left_peak ht hr s).report_law ht hr b

theorem right_report (b : Free) (s : IIDSample P unitLaw) :
    ReportLaw ht hr b (rightGaps s r t) (oracle ht hr (rightGaps s r t))
      (normalizedScore s (fun u ↦ score t r (1 - u))) :=
  (right_peak ht hr s).report_law ht hr b

end Asymptotics.FKMLMixed
