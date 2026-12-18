module

public import Asymptotics.Edge.WindowMarks
import all Asymptotics.Edge.General
import all Asymptotics.Endpoint.PowerBeta
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Compensation outside a fractional likelihood window

The omitted log increment lies between the shift times the two omitted
scores at the shift and at zero. The same inequality survives exact
centering. This recovers the log error from existing score tail bounds.

## Deviations

The log uses total real logarithms inside the window. Infeasible shifts
must be masked before interpreting it as a likelihood.
-/

@[expose] public section
noncomputable section
open MeasureTheory ProbabilityTheory Filter Set Topology
open Asymptotics.Endpoint
namespace Asymptotics.Edge.Window

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} [IsProbabilityMeasure ν] {c α : ℝ} {p : ℝ → ℝ}
  {ι : Type*} [Fintype ι]


def logMark (v y : ℝ) := Real.log (1 + v/y)

def sampleLog (c α : ℝ) (s : IIDSample P ν) (v : ℝ) (n : ℕ) (w : Ω) :=
  (α-1)*(∑ i ∈ Finset.range n, logMark v (sampleDistance c α s n i w)) -
    v*((α-1)*(n : ℝ)/scale c α n*(∫ x, x⁻¹ ∂ν))

def cutLog (c α : ℝ) (s : IIDSample P ν) (v : ℝ) (M n : ℕ) (w : Ω) :=
  (α-1)*sampleWindowSum (c := c) (α := α) s n M (logMark v) w - α*v*(M : ℝ)^(α-1)

private theorem sandwich {v y : ℝ} (hy : 0 < y) (hv : 0 < y + v) :
    v*(y+v)⁻¹ ≤ logMark v y ∧ logMark v y ≤ v*(y+0)⁻¹ := by
  have hp : 0 < 1 + v/y := by rw [add_div' _ _ _ hy.ne',one_mul]; exact div_pos hv hy
  have hh := Real.log_le_sub_one_of_pos (inv_pos.mpr hp)
  rw [Real.log_inv] at hh
  have he : (1+v/y)⁻¹ - 1 = -(v*(y+v)⁻¹) := by field_simp; ring
  rw [he] at hh
  unfold logMark
  rw [add_zero,← div_eq_mul_inv v y]
  exact ⟨neg_le_neg_iff.mp hh,by linarith [Real.log_le_sub_one_of_pos hp]⟩

omit [IsProbabilityMeasure P] [IsProbabilityMeasure ν] in
theorem log_sandwich (hα : 1 < α) (s : IIDSample P ν) (n M : ℕ) {v : ℝ}
    (hv : |v| ≤ (M : ℝ)) (w : Ω) (hw : ∀ i, 0 < sampleDistance c α s n i w) :
    let D u := score ν α (scale c α n) n (fun i ↦ s.obs i w) u -
      sampleCutScore (c := c) (α := α) s n M u w
    let L := sampleLog c α s v n w - cutLog c α s v M n w
    v*D v ≤ L ∧ L ≤ v*D 0 := by
  let y := fun i ↦ sampleDistance c α s n i w
  let B (f : ℝ → ℝ) i := f (y i) - (Ioc (0 : ℝ) M).indicator f (y i)
  let I (u x : ℝ) := (x+u)⁻¹
  have hb i : v * B (I v) i ≤ B (logMark v) i ∧ B (logMark v) i ≤ v * B (I 0) i := by
    by_cases hi : y i ∈ Ioc (0 : ℝ) M
    · simp [B,hi]
    · have hgt : (M : ℝ) < y i := lt_of_not_ge fun h ↦ hi ⟨hw i,h⟩
      have hy : 0 < y i + v := by linarith [(abs_le.mp hv).1]
      simpa only [B,I,indicator_of_notMem hi,sub_zero] using sandwich (hw i) hy
  have hs (f : ℝ → ℝ) : ∑ i ∈ Finset.range n, B f i =
      (∑ i ∈ Finset.range n, f (y i)) - sampleWindowSum (c := c) (α := α) s n M f w :=
    by unfold B sampleWindowSum; rw [Finset.sum_sub_distrib]
  have lo := Finset.sum_le_sum (s := Finset.range n) fun i _ ↦ (hb i).1
  have hi := Finset.sum_le_sum (s := Finset.range n) fun i _ ↦ (hb i).2
  rw [← Finset.mul_sum,hs,hs] at lo hi
  dsimp only [sampleLog,cutLog,sampleCutScore,score]
  dsimp only [I,y,sampleDistance] at lo hi ⊢
  constructor
  · linarith only [mul_le_mul_of_nonneg_left lo (sub_nonneg.mpr hα.le)]
  · linarith only [mul_le_mul_of_nonneg_left hi (sub_nonneg.mpr hα.le)]

theorem approx_log (h : EdgeLaw ν c α) (hp : EdgeDensity ν c α p) (hα : 1 < α)
    (h2 : α < 2) (s : IIDSample P ν) (v : ℝ) :
    WindowApprox P (sampleLog c α s v) (fun k ↦ cutLog c α s v (2^k)) := by
  obtain ⟨C,hC,hbound⟩ := inverse_tail_bound h hp hα h2
  have hb (M : ℝ) (hM : 1 ≤ M) : ∀ᶠ n : ℕ in atTop,
      tailSecond ν (scale c α n) n M ≤ C*M^(α-2) := by
    filter_upwards [hbound M hM,eventually_gt_atTop (0 : ℕ)] with n hn hn'
    rwa [tailSecond_eq (scale_pos h hn')]
  intro δ hd ε he
  let a := δ/(|v|+1)
  have ha : 0 < a := by unfold a; positivity
  have hv : |v| * a < δ := by unfold a; field_simp; linarith
  have ht : Tendsto (fun k : ℕ ↦ ((2^k : ℕ) : ℝ)) atTop atTop :=
    tendsto_natCast_atTop_atTop.comp (tendsto_pow_atTop_atTop_of_one_lt (by norm_num))
  filter_upwards [ht.eventually (eventually_ge_atTop (2*|v|)),
    ((errorBound_dyadic h2 C v a).add (errorBound_dyadic h2 C 0 a)).eventually
      (gt_mem_nhds (show 0 + 0 < ε by simpa))] with k hk he'
  let M : ℕ := 2^k
  have hm : 0 < M := by unfold M; positivity
  filter_upwards [cutError_bound h hp hα s hC hb M hm hk ha,
    cutError_bound h hp hα s hC hb M hm (v := 0) (by simp) ha,
    eventually_gt_atTop 0] with n h1 h0 hn
  refine le_trans ?_ ((add_le_add h1 h0).trans he'.le)
  refine le_trans (measureReal_mono_ae' ?_) (measureReal_union_le _ _)
  filter_upwards [sampleDistance_ae_pos h s hn] with w hw
  intro hh
  by_contra hn'
  have hsmall (u : ℝ) (hu : w ∉ cutError (c := c) (α := α) s n M u a) :
      |v*(score ν α (scale c α n) n (fun i ↦ s.obs i w) u -
        sampleCutScore (c := c) (α := α) s n M u w)| < δ := by
    rw [abs_mul]
    exact (mul_le_mul_of_nonneg_left (le_of_not_ge hu) (abs_nonneg v)).trans_lt hv
  have hM : |v| ≤ (M : ℝ) := by
    change 2*|v| ≤ (M : ℝ) at hk
    linarith [abs_nonneg v]
  have hs := log_sandwich hα s n M hM w hw
  have hlo := (abs_lt.mp (hsmall v (fun h' ↦ hn' (Or.inl h')))).1
  have hhi := (abs_lt.mp (hsmall 0 (fun h' ↦ hn' (Or.inr h')))).2
  apply (show δ ≤ dist (cutLog c α s v M n w) (sampleLog c α s v n w) from hh).not_gt
  rw [dist_comm,Real.dist_eq,abs_lt]
  exact ⟨hlo.trans_le hs.1,hs.2.trans_lt hhi⟩

end Asymptotics.Edge.Window
