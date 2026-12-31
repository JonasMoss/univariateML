module

public import Asymptotics.Families.FKMLMixedHeld
import all Asymptotics.Families.FKMLRegularCone
import Mathlib.Tactic

set_option linter.style.header false

/-!
# One moving fractional endpoint with several central coordinates

## Deviations
Issue #114. In oriented coordinates the fractional shape is on the left.
When location is held, the first central coordinate is redundant. It is
the linearized log-scale shift on a fixed endpoint slice. The fitted
scale itself also contains the exact endpoint displacement.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q z : Chart} {m x : ℝ}

/-- With location held (k true), scale compensates for both the shape
and endpoint shifts. Otherwise location supplies the compensation. -/
def multiStep (k : Bool) (t m l x y : ℝ) : ScoreSpace :=
  WithLp.toLp 2 ![if k then 0 else exp l / (t + x) - (1 + m) / t,
    if k then log (1 + m) + log ((t + x) / t) else l, x, y]

def multiCoord (k : Bool) (q z : Chart) : V :=
  WithLp.toLp 2 ![if k then (z.2.1 - q.2.1) / q.2.1 else log (z.1.2 / q.1.2),
    z.2.1 - q.2.1, z.2.2 - q.2.2]

def multiChart (k : Bool) (q : Chart) (m : ℝ) (v : V) :=
  move q (multiStep k q.2.1 m (v 0) (v 1) (v 2))

theorem multiStep_move (k : Bool) (ht : 0 < q.2.1) (hm : 0 < 1 + m)
    (ha : 0 < q.2.1 + x) (l y : ℝ) :
    move q (multiStep k q.2.1 m l x y) =
      ((if k then q.1.1 else q.1.1 + q.1.2 * (exp l / (q.2.1 + x) - (1 + m) / q.2.1),
        if k then q.1.2 * ((1 + m) * ((q.2.1 + x) / q.2.1)) else q.1.2 * exp l),
        q.2.1 + x, q.2.2 + y) := by
  cases k <;> simp [move, multiStep, exp_add, exp_log hm, exp_log (div_pos ha ht)]

theorem multiStep_lower (k : Bool) (ht : 0 < q.2.1) (hm : 0 < 1 + m)
    (ha : 0 < q.2.1 + x) (l y : ℝ) :
    lower (move q (multiStep k q.2.1 m l x y)) = lower q - unit q * m := by
  rw [multiStep_move k ht hm ha, lower, lower, unit]
  cases k <;> simp only [Bool.false_eq_true, ↓reduceIte] <;> field_simp <;> ring

theorem multiChart_shift (k : Bool) (hs : 0 < q.1.2) (ht : 0 < q.2.1)
    (hm : 0 < 1 + m) {v : V} (ha : 0 < q.2.1 + v 1) :
    shift q (multiChart k q m v) = m := by
  have h : 0 < unit q := div_pos hs ht
  rw [shift, multiChart, multiStep_lower k ht hm ha, sub_sub_cancel, mul_div_cancel_left₀ _ h.ne']

theorem multiChart_coord (k : Bool) (hs : 0 < q.1.2) (ht : 0 < q.2.1)
    (hm : 0 < 1 + m) {v : V} (ha : 0 < q.2.1 + v 1)
    (hk : k = true → q.2.1 * v 0 = v 1) :
    multiCoord k q (multiChart k q m v) = v := by
  rw [multiChart, multiStep_move k ht hm ha]
  ext i
  cases k <;> fin_cases i <;> simp [multiCoord, hs.ne']
  rw [← hk rfl, mul_div_cancel_left₀ _ ht.ne']

theorem multiChart_inverse (k : Bool) (hs : 0 < q.1.2) (ht : 0 < q.2.1)
    (hz : 0 < z.1.2) (ha : 0 < z.2.1) (hm : 0 < 1 + shift q z)
    (hk : k = true → z.1.1 = q.1.1) :
    multiChart k q (shift q z) (multiCoord k q z) = z := by
  have hx : 0 < q.2.1 + multiCoord k q z 1 := by simpa [multiCoord] using ha
  rw [multiChart, multiStep_move k ht hm hx]
  cases k
  · refine Prod.ext (Prod.ext ?_ ?_) (Prod.ext ?_ ?_) <;>
      simp [multiCoord, exp_log (div_pos hz hs), shift, lower, unit]
    all_goals field_simp
    ring
  have he := hk rfl
  refine Prod.ext (Prod.ext ?_ ?_) (Prod.ext ?_ ?_) <;>
    simp [multiCoord, shift, lower, unit, he]
  field_simp
  ring

theorem multiChart_support (k : Bool) (hs : 0 < q.1.2) (ht : 0 < q.2.1)
    (hm : 0 < 1 + m) {v : V} (ha : 0 < q.2.1 + v 1) (p : ℝ) :
    lower (multiChart k q m v) < physical q p ↔ 0 < gap q.2.1 q.2.2 p + m := by
  have h : 0 < unit q := div_pos hs ht
  rw [gap_physical ht, multiChart, multiStep_lower k ht hm ha]
  constructor
  · intro he
    apply pos_of_mul_pos_right _ h.le
    linarith
  intro he
  linarith [mul_pos h he]

theorem multiCoord_vector (q z : Chart) (n : ℕ) :
    √(n : ℝ) • multiCoord false q z = vector q z n := rfl

theorem multiCoord_slice (q z : Chart) {f : Free} (hs : f.scale = true)
    (ha : f.fast = true) (n : ℕ) :
    √(n : ℝ) • multiCoord true q z = slice f q z n := by
  ext i
  fin_cases i <;> simp [multiCoord, slice, hs, ha, mul_div_assoc]

variable {f : Free} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {Q : ℕ → Ω → Chart} {n : ℕ} {w : Ω}

def multiHolds (f : Free) (q : Chart) :=
  holds (if f.loc then none else some q.1.1) (if f.scale then none else some q.1.2)
    (if f.fast then none else some q.2.1) (if f.slow then none else some q.2.2)

theorem multiHolds_iff :
    z ∈ multiHolds f q ↔ (f.loc = false → z.1.1 = q.1.1) ∧
      (f.scale = false → z.1.2 = q.1.2) ∧ (f.fast = false → z.2.1 = q.2.1) ∧
      (f.slow = false → z.2.2 = q.2.2) := by
  have h (b : Bool) (x y : ℝ) :
      x ∈ allowed (if b then none else some y) ↔ (b = false → x = y) := by
    cases b <;> simp [allowed]
  simp only [multiHolds, holds, mem_prod, h, and_assoc]

def multiError (d k : Bool) (q : Chart) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  √(n : ℝ) • multiCoord k (orient d q) (orient d (Q n w))

theorem multiError_measurable (d k : Bool) (q : Chart)
    (hm : ∀ n, AEMeasurable (Q n) P) (n : ℕ) : AEMeasurable (multiError d k q Q n) P := by
  unfold multiError multiCoord
  refine (aemeasurable_const (b := √(n : ℝ))).smul ?_
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).measurable.comp_aemeasurable
  apply AEMeasurable.of_eval
  intro i
  cases d <;> cases k <;> fin_cases i <;> simp only [orient, Bool.false_eq_true, ↓reduceIte,
    Matrix.cons_val_zero, Matrix.cons_val_one, Matrix.cons_val, Fin.reduceFinMk] <;> fun_prop

theorem multiCoord_mem (hq : q ∈ domain) (ht : 0 < q.2.1)
    (hz : z ∈ domain ∩ multiHolds f q)
    (hf : f.loc = false → f.scale = true ∧ f.fast = true) (n : ℕ) :
    √(n : ℝ) • multiCoord (!f.loc) q z ∈ cone q.2.1 q.2.2 f := by
  obtain ⟨_,hs,ha,hb⟩ := multiHolds_iff.mp hz.2
  refine ⟨fun h ↦ ?_, fun h ↦ ?_, fun h ↦ ?_, fun h ↦ ?_, fun h ↦ ?_⟩
  · simp [multiCoord, h]
    field_simp
  · have hl : f.loc = true := by
      cases e : f.loc with
      | false => exact h.symm.trans (hf e).1
      | true => rfl
    simp [multiCoord, hl, hs h, hq.1.ne']
  · simp [multiCoord, ha h]
  · simp [multiCoord, hb h]
  simpa [multiCoord, h] using mul_nonneg (sqrt_nonneg (n : ℝ))
    (sub_nonneg.mpr hz.1.2.2.1)

omit [MeasurableSpace Ω] in
theorem multiError_mem (d : Bool) (hq : q ∈ domain) (ht : 0 < (orient d q).2.1)
    (hz : orient d (Q n w) ∈ domain ∩ multiHolds f (orient d q))
    (hf : f.loc = false → f.scale = true ∧ f.fast = true) :
    multiError d (!f.loc) q Q n w ∈ cone (orient d q).2.1 (orient d q).2.2 f :=
  multiCoord_mem (orient_domain d hq) ht hz hf n

/-- All bounded central trials on a prescribed endpoint slice eventually
respect the coefficient restrictions. The threshold is uniform in the
endpoint displacement and the trial coordinates. -/
theorem multiChart_trial_closed (hq : q ∈ domain) (ht : q.2.1 ∈ Ico (1/2 : ℝ) 1)
    (hr : q.2.2 ∈ Ico (-1 : ℝ) (1/2))
    (hf : f.loc = false → f.scale = true ∧ f.fast = true) (R : ℝ) :
    ∀ᶠ n : ℕ in atTop, ∀ m : ℝ, 0 < 1 + m → ∀ v ∈ cone q.2.1 q.2.2 f, ‖v‖ ≤ R →
      multiChart (!f.loc) q m ((√(n : ℝ))⁻¹ • v) ∈ domain ∩ multiHolds f q := by
  have hR : Tendsto (fun n : ℕ ↦ R / √(n : ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  have ht₀ : 0 < q.2.1 := by linarith [ht.1]
  filter_upwards [FKMLRegular.shape_recovery hr R,
    hR.eventually_lt_const (show 0 < 1 - q.2.1 by linarith [ht.2]),
    hR.eventually_lt_const ht₀] with n hb hu hl m hm v hv hvR
  have h (i : Fin 3) : |v i| ≤ R := (PiLp.norm_apply_le v i).trans hvR
  have ha : |(√(n : ℝ))⁻¹ * v 1| ≤ R / √(n : ℝ) := by
    rw [abs_mul, abs_of_nonneg (by positivity : 0 ≤ (√(n : ℝ))⁻¹), ← div_eq_inv_mul]
    exact div_le_div_of_nonneg_right (h 1) (by positivity)
  rw [abs_le] at ha
  have ht' : 0 < q.2.1 + ((√(n : ℝ))⁻¹ • v) 1 := by
    simp only [PiLp.smul_apply,
      smul_eq_mul]
    linarith
  rw [multiChart, multiStep_move _ ht₀ hm ht', mem_inter_iff, multiHolds_iff]
  refine ⟨⟨?_, ?_, hb _ (h 2) hv.2.2.2.2⟩, ?_, ?_, ?_, ?_⟩
  · split
    · exact mul_pos hq.1 (mul_pos hm (div_pos ht' ht₀))
    exact mul_pos hq.1 (exp_pos _)
  · simp only [mem_Icc, PiLp.smul_apply, smul_eq_mul]
    constructor <;> linarith
  · intro e
    simp [e]
  · intro e
    have hl' : f.loc = true := by
      cases g : f.loc with
      | false => exact e.symm.trans (hf g).1
      | true => rfl
    simp [hl', hv.2.1 e]
  · intro e
    simp [hv.2.2.1 e]
  intro e
  simp [hv.2.2.2.1 e]

theorem multiChart_trial (hq : q ∈ domain) (ht : q.2.1 ∈ Ioo (1/2 : ℝ) 1)
    (hr : q.2.2 ∈ Ico (-1 : ℝ) (1/2))
    (hf : f.loc = false → f.scale = true ∧ f.fast = true) (R : ℝ) :
    ∀ᶠ n : ℕ in atTop, ∀ m : ℝ, 0 < 1 + m → ∀ v ∈ cone q.2.1 q.2.2 f, ‖v‖ ≤ R →
      multiChart (!f.loc) q m ((√(n : ℝ))⁻¹ • v) ∈ domain ∩ multiHolds f q :=
  multiChart_trial_closed hq ⟨ht.1.le, ht.2⟩ hr hf R

end Asymptotics.FKMLMixed
