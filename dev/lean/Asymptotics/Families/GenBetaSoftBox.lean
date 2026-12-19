module

public import Asymptotics.Families.GenBetaSoftProfile
public import Asymptotics.Families.SupportCompactSelector
import Asymptotics.Families.GenBetaConditionalFreeFit
import all UnivariateML.Family.Beta

set_option linter.style.header false

/-! # A measurable compact generalized beta fit on the soft branch

Use the ratio of the upper shape to the explicit trial shape as the
third coordinate. A continuous extension by clamping below the feasible
region allows selection of an exact optimizer on each compact box.

## Deviations

The sample size, reference rate and shift are positive. The optimizing
property is for nonnegative residual observations and only compares
finite parameters in the stated box.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaSoft
noncomputable section

open GenBetaSuperunitShape (physicalLog)
open GenBetaPowerLocal (V logDensity)
variable {n : ℕ} {r c : ℝ}
local notation "P" => ℝ × ℝ × ℝ

def box (n : ℕ) (r : ℝ) : Set P :=
  Icc 1 (1 + n * r) ×ˢ Icc (1 / (2 * (n : ℝ))) 1 ×ˢ Icc (1 / 2 : ℝ) 2

def boxLog (c : ℝ) (x : Fin n → ℝ) (v : P) :=
  sample (fun i ↦ c + x i) v.1 v.2.1
    (v.2.2 * trial (fun i ↦ c + x i) v.1 v.2.1)

attribute [local fun_prop] Real.measurable_Gamma

private theorem point_meas {T : Type*} [MeasurableSpace T] {a p q y : T → ℝ}
    (ha : Measurable a) (hp : Measurable p) (hq : Measurable q) (hy : Measurable y) :
    Measurable (fun t ↦ point (a t) (p t) (q t) (y t)) := by
  change Measurable (fun t ↦ log (a t) - UnivariateML.Beta.logBeta (p t, q t) -
    a t * p t * exp (log (y t)) + (q t - 1) * log (Kumar.base (a t) (log (y t))) +
    log (y t) - log (y t))
  simp only [UnivariateML.Beta.logBeta, UnivariateML.Beta.normalizer, Kumar.base]
  fun_prop

theorem boxLog_measurable (c : ℝ) :
    Measurable (fun z : (Fin n → ℝ) × P ↦ boxLog c z.1 z.2) := by
  unfold boxLog sample
  apply Finset.measurable_fun_sum
  intro i _
  apply point_meas <;> try fun_prop
  unfold trial mass
  fun_prop

private theorem point_cont {T : Type*} [TopologicalSpace T] {a p q y : T → ℝ}
    (ha : Continuous a) (hp : Continuous p) (hq : Continuous q) (hy : Continuous y)
    (ha' : ∀ t, 0 < a t) (hp' : ∀ t, 0 < p t) (hq' : ∀ t, 0 < q t) (hy' : ∀ t, 0 < y t) :
    Continuous (fun t ↦ point (a t) (p t) (q t) (y t)) := by
  let w := fun t ↦ (WithLp.toLp 2 ![a t, p t, q t] : V)
  have hw : Continuous w := by unfold w; fun_prop
  have hlog := hy.log (fun t ↦ (hy' t).ne')
  exact (GenBetaConditionalFreeFit.logDensity_continuous_comp hlog hw
    (fun t ↦ ⟨ha' t, hp' t, hq' t⟩)).sub hlog

private def safe (c : ℝ) (x : Fin n → ℝ) (v : P) :=
  boxLog c (fun i ↦ max 0 (x i))
    (max 1 v.1, max (1 / (2 * (n : ℝ))) v.2.1, max (1 / 2) v.2.2)

private theorem safe_eq {x : Fin n → ℝ} (hx : ∀ i, 0 ≤ x i) {v : P}
    (hv : v ∈ box n r) : safe c x v = boxLog c x v := by
  simp only [safe, max_eq_right hv.1.1, max_eq_right hv.2.1.1, max_eq_right hv.2.2.1,
    max_eq_right (hx _)]

private theorem safe_cont (hn : 0 < n) (hc : 0 < c) :
    Continuous (fun z : (Fin n → ℝ) × P ↦ safe c z.1 z.2) := by
  let y (z : (Fin n → ℝ) × P) (i : Fin n) := c + max 0 (z.1 i)
  let a (z : (Fin n → ℝ) × P) := max 1 z.2.1
  let p (z : (Fin n → ℝ) × P) := max (1 / (2 * (n : ℝ))) z.2.2.1
  let b (z : (Fin n → ℝ) × P) := max (1 / 2) z.2.2.2
  have hy (i : Fin n) : Continuous (fun z ↦ y z i) := by unfold y; fun_prop
  have ha : Continuous a := by unfold a; fun_prop
  have hp : Continuous p := by unfold p; fun_prop
  have hb : Continuous b := by unfold b; fun_prop
  have hm : Continuous (fun z ↦ mass (y z) (a z)) := by
    unfold mass
    exact continuous_finsetSum _ fun i _ ↦ (ha.mul (hy i)).neg.rexp
  have ht : Continuous (fun z ↦ trial (y z) (a z) (p z)) :=
    (continuous_const.mul hp).div hm (fun _ ↦ (mass_pos hn _ _).ne')
  have hp' (z : (Fin n → ℝ) × P) : 0 < p z := lt_max_of_lt_left (by positivity)
  change Continuous (fun z : (Fin n → ℝ) × P ↦ sample (y z) (a z) (p z)
    (b z * trial (y z) (a z) (p z)))
  refine continuous_finsetSum _ fun i _ ↦ point_cont ha hp (hb.mul ht) (hy i)
    (fun _ ↦ lt_max_of_lt_left one_pos) hp' ?_ ?_
  · exact fun z ↦ mul_pos (lt_max_of_lt_left (by norm_num)) (trial_pos hn _ _ (hp' z))
  exact fun _ ↦ add_pos_of_pos_of_nonneg hc (le_max_left _ _)

theorem exists_box_fit (hn : 0 < n) (hr : 0 < r) (hc : 0 < c) :
    ∃ f : (Fin n → ℝ) → P, Measurable f ∧ ∀ x, (∀ i, 0 ≤ x i) →
      f x ∈ box n r ∧ IsMaxOn (boxLog c x) (box n r) (f x) := by
  have hk : IsCompact (box n r) := isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)
  have hne : (box n r).Nonempty := by
    have h1 : 1 ≤ (n : ℝ) := by exact_mod_cast hn
    refine ⟨(1, 1, 1), ⟨le_rfl, le_add_of_nonneg_right (by positivity)⟩,
      ⟨(div_le_iff₀ (by positivity)).mpr ?_, le_rfl⟩, ?_⟩
    · change (1 : ℝ) ≤ 1 * (2 * n)
      linarith
    · change (1 : ℝ) ∈ Icc (1 / 2) 2
      norm_num
  obtain ⟨f, hf, hm⟩ := SupportCompactSelector.exists_measurable_argmax hk hne
    (L := safe c) (safe_cont hn hc)
  refine ⟨f, hf, fun x hx ↦ ⟨(hm x).1, ?_⟩⟩
  intro v hv
  change boxLog c x v ≤ boxLog c x (f x)
  rw [← safe_eq hx hv, ← safe_eq hx (hm x).1]
  exact (hm x).2 hv

end
end Asymptotics.GenBetaSoft
end
