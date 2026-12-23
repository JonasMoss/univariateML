module

public import Asymptotics.Families.FKMLLinkedBalance
public import Asymptotics.Families.FKMLLinkedTilt
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The directional score residual at equal fractional shapes

A positive power in the error bound for each signed path absorbs the
subpolynomial loss in the separate pole bounds. The exact physical
stationarity equation then cancels both first-order terms.

## Deviations
Both shapes are fixed at the same strictly fractional truth. Exactly one
physical coordinate is free.
-/

@[expose] public section
noncomputable section
open MeasureTheory ProbabilityTheory Filter Topology Set Asymptotics.Face
open Asymptotics.Edge Asymptotics.Endpoint Asymptotics.FKMLFractional
open Asymptotics.FKMLJoint Asymptotics.FKMLGlobal Asymptotics.FKMLHeld
namespace Asymptotics.FKMLLinked

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {t : ℝ}

def condition (s : IIDSample P unitLaw) (t c : ℝ) (Q : ℕ → Ω → Chart) :=
  ∀ᶠ i in highProbability P,
    Interior t t (fun j ↦ (orientedLeft s).obs j i.2) i.1 (toChart t t (Q i.1 i.2)).1.1 ∧
    Interior t t (fun j ↦ (orientedRight s).obs j i.2) i.1 (toChart t t (Q i.1 i.2)).1.2 ∧
    (toChart t t (Q i.1 i.2)).1.1 = c * (toChart t t (Q i.1 i.2)).1.2

variable [IsProbabilityMeasure P]

private theorem residual (ht : t ∈ Frac) {s : IIDSample P unitLaw} {H X : ℕ → Ω → ℝ}
    (hf : SignedPaths t t s H X) (hm : Mild s t H) :
    Tendsto (fun i ↦ (total s t H i.1 i.2 - X i.1 i.2) / (i.1 : ℝ)^t)
      (highProbability P) (𝓝 0) := by
  obtain ⟨δ,hδ,hprec⟩ := precise ht ht hf
  rw [Metric.tendsto_nhds]
  intro ε hε
  have he := half_pos hε
  filter_upwards [hprec _ he,(hm δ hδ).eventually (Metric.ball_mem_nhds _ he),
    highProbability_atTop P (eventually_gt_atTop 0)] with i hi hb hn
  have hn' := Nat.cast_pos (α := ℝ) |>.mpr hn
  have hn0 := Real.rpow_pos_of_pos hn' t
  rw [Real.dist_eq,sub_zero,abs_div,abs_of_pos hn0,div_lt_iff₀ hn0,abs_sub_comm]
  refine hi.2.trans_lt ?_
  rw [Real.dist_eq,sub_zero,abs_div,abs_of_pos (Real.rpow_pos_of_pos hn' _),
    div_lt_iff₀ (by positivity),Real.rpow_add hn'] at hb
  have h : ((i.1:ℝ)^δ)⁻¹ * |total s t H i.1 i.2| < ε / 2 * (i.1:ℝ)^t := by
    rw [inv_mul_lt_iff₀ (by positivity)]
    exact hb.trans_eq (by ring)
  change ((i.1:ℝ)^δ)⁻¹ * |total s t H i.1 i.2| + _ < _
  linarith

theorem balance (s : IIDSample P unitLaw) (ht : t ∈ Frac) {loc : Bool}
    {Q : ℕ → Ω → Chart} (h : Held s t t (restricted loc t t) Q) :
    condition s t (ratio loc t t) Q ∧
    Mild (orientedLeft s) t (fun n w ↦ (toChart t t (Q n w)).1.1) ∧
    Mild (orientedRight s) t (fun n w ↦ (toChart t t (Q n w)).1.2) ∧
    TendstoInMeasure P (tilt s t (ratio loc t t) Q) atTop (fun _ ↦ 0) := by
  have ht0 : 0 < t := by linarith [ht.1]
  let c := ratio loc t t
  have hc : c = 1 ∨ c = -1 := by
    unfold c ratio
    split
    · exact Or.inr (by rw [neg_div,div_self ht0.ne'])
    · exact Or.inl rfl
  have hs : c*c = 1 := by rcases hc with h | h <;> rw [h] <;> norm_num
  let H := fun n w ↦ (toChart t t (Q n w)).1.1
  let K := fun n w ↦ (toChart t t (Q n w)).1.2
  obtain ⟨X,Y,hf,hg,he⟩ := linked s ht ht h
  have he' : ∀ᶠ i in highProbability P, c * X i.1 i.2 + Y i.1 i.2 = 0 ∧
      H i.1 i.2 = c * K i.1 i.2 := by
    filter_upwards [he] with i hi
    change X i.1 i.2 + c * Y i.1 i.2 = 0 ∧ K i.1 i.2 = c * H i.1 i.2 at hi
    have hx := congrArg (fun x ↦ c * x) hi.1
    simp only [mul_add,← mul_assoc,hs,one_mul,mul_zero] at hx
    exact ⟨hx,by rw [hi.2,← mul_assoc,hs,one_mul]⟩
  obtain ⟨hl,hr⟩ := mild_pair ht hf hg hc he'
  refine ⟨?_,hl,hr,?_⟩
  · filter_upwards [FKMLLinked.compare ht ht hf one_pos, FKMLLinked.compare ht ht hg one_pos,
      he'] with i hi hj hk using ⟨hi.1,hj.1,hk.2⟩
  have hh := ((residual ht hf hl).const_mul c).add (residual ht hg hr)
  rw [mul_zero,zero_add] at hh
  have htend : Tendsto (fun i ↦ tilt s t c Q i.1 i.2) (highProbability P) (𝓝 0) := by
    refine hh.congr' ?_
    filter_upwards [he'] with i hi
    rw [← mul_div_assoc,← add_div]
    unfold tilt total
    congr 1
    linear_combination -hi.1
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  simpa only [Metric.mem_ball,dist_zero_right,sub_zero,not_lt] using
    highProbability_iff.mp (htend.eventually (Metric.ball_mem_nhds _ hε))

end Asymptotics.FKMLLinked
