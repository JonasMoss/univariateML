module

public import Asymptotics.Families.FKMLMixedGlobal
import all Asymptotics.Families.FKMLRegularCone
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Recovery of bounded mixed FKML comparisons

## Deviations
Issue #114. Location is free. Competitors keep the fitted fractional
endpoint fixed. Recovery here concerns parameter constraints only.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology
open Asymptotics.FKMLGlobal Asymptotics.FKMLFractional
namespace Asymptotics.FKMLMixed

variable {q z : Chart} {σ a b : Option ℝ}

def side (d : Bool) (a b : Option ℝ) := if d then b else a

def free (d : Bool) (σ a b : Option ℝ) : Free :=
  ⟨true, σ.isNone, (side d a b).isNone, (side d b a).isNone⟩

theorem orient_holds (d : Bool) :
    orient d q ∈ holds none σ (side d a b) (side d b a) ↔ q ∈ holds none σ a b := by
  cases d <;> simp [holds, allowed, orient, side, and_comm]

def vector (q z : Chart) (n : ℕ) : V :=
  √(n : ℝ) • WithLp.toLp 2 ![log (z.1.2 / q.1.2), z.2.1 - q.2.1, z.2.2 - q.2.2]

private theorem same {x y : ℝ} (hx : x ∈ allowed a) (hy : y ∈ allowed a)
    (h : a.isNone = false) : y = x := by
  cases a <;> simp_all [allowed]

theorem vector_mem (d : Bool) (hq : q ∈ domain) (hk : q ∈ holds none σ a b)
    (hz : z ∈ domain ∩ holds none σ a b) (n : ℕ) :
    vector (orient d q) (orient d z) n ∈
      cone (orient d q).2.1 (orient d q).2.2 (free d σ a b) := by
  have hx := (orient_holds d).mpr hk
  have hy := (orient_holds d).mpr hz.2
  refine ⟨by simp [free], ?_, ?_, ?_, ?_⟩
  · intro h
    simp [vector, same hx.1.2 hy.1.2 h, (orient_domain d hq).1.ne']
  · intro h
    simp [vector, same hx.2.1 hy.2.1 h]
  · intro h
    simp [vector, same hx.2.2 hy.2.2 h]
  intro h
  simpa [vector, h] using mul_nonneg (sqrt_nonneg (n : ℝ))
    (sub_nonneg.mpr (orient_domain d hz.1).2.2.1)

/-- Choose the location last, so the endpoint stays at the fitted value. -/
def trial (q z : Chart) (n : ℕ) (v : V) : Chart :=
  let h := (√(n : ℝ))⁻¹
  let s := q.1.2 * exp (h * v 0)
  let t := q.2.1 + h * v 1
  ((lower z + s / t, s), t, q.2.2 + h * v 2)

theorem lower_trial (q z : Chart) (n : ℕ) (v : V) : lower (trial q z n v) = lower z := by
  simp [lower, trial]

theorem vector_trial (hs : 0 < q.1.2) (z : Chart) {n : ℕ} (hn : 0 < n) (v : V) :
    vector q (trial q z n v) n = v := by
  have hp : 0 < √(n : ℝ) := by positivity
  ext i
  fin_cases i <;> simp [vector, trial, hs.ne', hp.ne']

private theorem stay {x y : ℝ} (hx : x ∈ allowed a) (he : a.isNone = false → y = x) :
    y ∈ allowed a := by
  cases a with
  | none => exact mem_univ _
  | some _ => rwa [he rfl]

theorem recover (d : Bool) (hq : q ∈ domain) (hk : q ∈ holds none σ a b)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (R : ℝ) :
    ∀ᶠ n : ℕ in atTop, ∀ z : Chart,
    ∀ v ∈ cone (orient d q).2.1 (orient d q).2.2 (free d σ a b), ‖v‖ ≤ R →
      ∃ y ∈ domain ∩ holds none σ a b, lower (orient d y) = lower (orient d z) ∧
        vector (orient d q) (orient d y) n = v := by
  let x := orient d q
  have hR : Tendsto (fun n : ℕ ↦ R / √(n : ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  have hx := (orient_holds d).mpr hk
  have hs := (orient_domain d hq).1
  filter_upwards [FKMLRegular.shape_recovery hr R,
    hR.eventually_lt_const (show 0 < 1 - x.2.1 by unfold x; linarith [ht.2]),
    hR.eventually_lt_const (show 0 < x.2.1 by unfold x; linarith [ht.1]),
    eventually_gt_atTop (0 : ℕ)] with n hb hu hl hn z v hv hvR
  let y := trial x (orient d z) n v
  have hy : orient d (orient d y) = y := by cases d <;> simp [orient]
  have h (i : Fin 3) : |v i| ≤ R := (PiLp.norm_apply_le v i).trans hvR
  have ha : |(√(n : ℝ))⁻¹ * v 1| ≤ R / √(n : ℝ) := by
    rw [abs_mul, abs_of_nonneg (by positivity : 0 ≤ (√(n : ℝ))⁻¹), ← div_eq_inv_mul]
    exact div_le_div_of_nonneg_right (h 1) (by positivity)
  rw [abs_le] at ha
  refine ⟨orient d y, ⟨orient_domain d ?_, (orient_holds d).mp ?_⟩, ?_, ?_⟩
  · refine ⟨mul_pos hs (exp_pos _), ?_, hb _ (h 2) hv.2.2.2.2⟩
    change x.2.1 + (√(n : ℝ))⁻¹ * v 1 ∈ Icc (-1 : ℝ) 1
    constructor <;> linarith
  · rw [hy]
    refine ⟨⟨mem_univ _, stay hx.1.2 ?_⟩, stay hx.2.1 ?_, stay hx.2.2 ?_⟩
    · intro hσ
      simp [y, trial, x, hv.2.1 hσ]
    · intro ht'
      simp [y, trial, x, hv.2.2.1 ht']
    intro hr'
    simp [y, trial, x, hv.2.2.2.1 hr']
  · rw [hy]
    exact lower_trial _ _ _ _
  rw [hy]
  exact vector_trial hs _ hn v

end Asymptotics.FKMLMixed
