module

public import Asymptotics.Edge.FractionalLogTail
import all Asymptotics.Edge.General
import all Asymptotics.Endpoint.PowerBeta
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Fractional likelihood ratios with exact support tests

Carry a count of violations together with the log mark. A continuous
map on the count gives exactly the feasibility indicator. Masking the
log before exponentiation makes the tail comparison independent of
the size of the log inside the window.

## Deviations

These are finite-dimensional laws for the canonical compensated edge
terms. A family must still control its own likelihood remainder.
-/

@[expose] public section
noncomputable section
open MeasureTheory ProbabilityTheory Filter Set Topology
open Asymptotics.Endpoint
namespace Asymptotics.Edge.Window

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} [IsProbabilityMeasure ν] {c α : ℝ} {p : ℝ → ℝ}
  {ι : Type*} [Fintype ι]


attribute [local instance] poissonLaw_probability

def violation (v y : ℝ) : ℝ := if 0 < y+v then 0 else 1

theorem violation_measurable (v : ℝ) : Measurable (violation v) :=
  Measurable.ite (measurableSet_lt measurable_const (measurable_id.add_const v))
    measurable_const measurable_const

def features (v : ι → ℝ) (y : ℝ) (i : ι × Bool) : ℝ :=
  if i.2 then violation (v i.1) y else logMark (v i.1) y

omit [Fintype ι] in
theorem features_measurable (v : ι → ℝ) : Measurable (features v) := by
  apply Measurable.of_eval
  rintro ⟨i,b⟩
  cases b
  · change Measurable (logMark (v i))
    unfold logMark
    fun_prop
  · exact violation_measurable _

def gate (count value : ℝ) : ℝ × ℝ :=
  (max 0 (1-count),max 0 (1-count)*value)

def decode (α : ℝ) (M : ℕ) (v : ι → ℝ) (x : ι × Bool → ℝ) (i : ι) :=
  gate (x (i,true)) ((α-1)*x (i,false)-α*v i*(M : ℝ)^(α-1))

omit [Fintype ι] in
theorem decode_cont (α : ℝ) (M : ℕ) (v : ι → ℝ) : Continuous (decode α M v) := by
  unfold decode gate
  fun_prop

def ratio (x : ℝ × ℝ) := x.1 * Real.exp x.2

def countBad (c α : ℝ) (s : IIDSample P ν) (v : ℝ) (n : ℕ) (w : Ω) :=
  ∑ i ∈ Finset.range n, violation v (sampleDistance c α s n i w)

def sampleRecord (c α : ℝ) (s : IIDSample P ν) (v : ι → ℝ) (n : ℕ) (w : Ω) (i : ι) :=
  gate (countBad c α s (v i) n w) (sampleLog c α s (v i) n w)

def limitRecord (α : ℝ) (v : ι → ℝ) (w : PoissonSpace) (i : ι) : ℝ × ℝ := by
  classical
  exact if poissonFeasible α w (v i) then (1,poissonLogLimit α w (v i)) else 0

omit [Fintype ι] [IsProbabilityMeasure P] [IsProbabilityMeasure ν] in
open Classical in
theorem sample_eq (c α : ℝ) (s : IIDSample P ν) (v : ι → ℝ) (n : ℕ) (w : Ω) (i : ι) :
    sampleRecord c α s v n w i =
      if feasible (scale c α n) n (fun j ↦ s.obs j w) (v i) then
        (1,sampleLog c α s (v i) n w) else 0 := by
  classical
  by_cases h : feasible (scale c α n) n (fun j ↦ s.obs j w) (v i)
  · have hc : countBad c α s (v i) n w = 0 := by
      exact Finset.sum_eq_zero fun j hj ↦ ite_eq_left (h j (Finset.mem_range.mp hj))
    simp [sampleRecord,hc,h,gate]
  · have hc : 1 ≤ countBad c α s (v i) n w := by
      unfold feasible at h
      push Not at h
      obtain ⟨j,hj,hj'⟩ := h
      refine le_trans ?_ (Finset.single_le_sum
        (f := fun l ↦ violation (v i) (sampleDistance c α s n l w))
        (fun _ _ ↦ by unfold violation; split <;> simp) (Finset.mem_range.mpr hj))
      simp [violation,sampleDistance,hj'.not_gt]
    simp [sampleRecord,h,gate,sub_nonpos.mpr hc]

omit [Fintype ι] in
theorem ratio_limit (α : ℝ) (v : ι → ℝ) (w : PoissonSpace) (i : ι) :
    ratio (limitRecord α v w i) = poissonLikelihoodLimit α w (v i) := by
  by_cases h : poissonFeasible α w (v i) <;> simp [ratio,limitRecord,poissonLikelihoodLimit,h]

omit [Fintype ι] in
theorem sample_measurable [Finite ι] (c α : ℝ) (s : IIDSample P ν) (v : ι → ℝ) (n : ℕ) :
    AEMeasurable (sampleRecord c α s v n) P := by
  let := Fintype.ofFinite ι
  apply AEMeasurable.of_eval
  intro i
  have hx (j : ℕ) := (sampleDistance_law (c := c) (α := α) s n j).aemeasurable
  have hc : AEMeasurable (countBad c α s (v i) n) P :=
    Finset.aemeasurable_fun_sum (Finset.range n) fun j _ ↦
      (violation_measurable (v i)).comp_aemeasurable (hx j)
  have hl : AEMeasurable (fun w ↦ ∑ j ∈ Finset.range n,
      logMark (v i) (sampleDistance c α s n j w)) P :=
    Finset.aemeasurable_fun_sum (Finset.range n) fun j _ ↦
      (show Measurable (logMark (v i)) by unfold logMark; fun_prop).comp_aemeasurable (hx j)
  unfold sampleRecord sampleLog gate
  fun_prop

def cutRecord (c α : ℝ) (s : IIDSample P ν) (v : ι → ℝ) (k n : ℕ) (w : Ω) :=
  decode α (2^k) v (observed c α s (2^k) (features v) n w)

def cutLimit (α : ℝ) (v : ι → ℝ) (k : ℕ) (w : PoissonSpace) :=
  decode α (2^k) v (marked α (2^k) (features v) w)

theorem approx_record (h : EdgeLaw ν c α) (hp : EdgeDensity ν c α p)
    (hα : 1 < α) (h2 : α < 2) (s : IIDSample P ν) (v : ι → ℝ) :
    WindowApprox P (sampleRecord c α s v) (cutRecord c α s v) := by
  apply WindowApprox.list
  intro i δ hd ε he
  have ht : Tendsto (fun k : ℕ ↦ ((2^k : ℕ) : ℝ)) atTop atTop :=
    tendsto_natCast_atTop_atTop.comp (tendsto_pow_atTop_atTop_of_one_lt (by norm_num))
  filter_upwards [ht.eventually (eventually_ge_atTop |v i|),
    approx_log h hp hα h2 s (v i) δ hd ε he] with k hk hk'
  filter_upwards [hk',eventually_gt_atTop 0] with n hn hn'
  refine (measureReal_mono_ae' ?_).trans hn
  filter_upwards [sampleDistance_ae_pos h s hn'] with w hw
  have hc : observed c α s (2^k) (features v) n w (i,true) = countBad c α s (v i) n w := by
    unfold observed sampleWindowSum countBad
    apply Finset.sum_congr rfl
    intro j _
    let y := sampleDistance c α s n j w
    by_cases hj : y ≤ ((2^k : ℕ) : ℝ)
    · exact indicator_of_mem (show y ∈ Ioc _ _ from ⟨hw j,hj⟩) _
    · have hgt : 0 < y+v i := by linarith [(abs_le.mp hk).1]
      rw [indicator_of_notMem (show y ∉ Ioc (0 : ℝ) ((2^k : ℕ) : ℝ) from fun a ↦ hj a.2)]
      exact (ite_eq_left hgt).symm
  have hnn : 0 ≤ countBad c α s (v i) n w :=
    Finset.sum_nonneg fun _ _ ↦ by unfold violation; split <;> simp
  have hle : max 0 (1-countBad c α s (v i) n w) ≤ 1 :=
    max_le zero_le_one (by linarith)
  intro hb
  change δ ≤ dist (gate (observed c α s (2^k) (features v) n w (i,true))
    (cutLog c α s (v i) (2^k) n w)) (gate (countBad c α s (v i) n w)
      (sampleLog c α s (v i) n w)) at hb
  rw [hc,gate,gate,Prod.dist_eq,dist_self,max_eq_right dist_nonneg,Real.dist_eq,
    ← mul_sub,abs_mul,abs_of_nonneg (le_max_left _ _)] at hb
  exact hb.trans (mul_le_of_le_one_left (abs_nonneg _) hle)

omit [Fintype ι] in
theorem cut_measurable [Finite ι] (α : ℝ) (v : ι → ℝ) (k : ℕ) : Measurable (cutLimit α v k) :=
  (decode_cont α (2^k) v).measurable.comp (marked_measurable _ _ (features_measurable v))

omit [Fintype ι] in
theorem cut_tendsto (hα : 1 < α) (h2 : α < 2) (v : ι → ℝ) :
    ∀ᵐ w ∂poissonLaw α, Tendsto (fun k ↦ cutLimit α v k w) atTop (𝓝 (limitRecord α v w)) := by
  classical
  filter_upwards [poissonLog_argmax_ae hα h2] with w hw
  apply tendsto_pi_nhds.mpr
  intro i
  let C k := marked α (2^k) (features v) w (i,true)
  change Tendsto (fun k : ℕ ↦ gate (C k) (poissonLog α w (2^k) (v i))) atTop _
  by_cases h : poissonFeasible α w (v i)
  · have hc (k : ℕ) : C k = 0 := by
      unfold C marked poissonWindowSum
      exact Finset.sum_eq_zero fun j _ ↦ Finset.sum_eq_zero fun l hl ↦
        ite_eq_left (h j l (Finset.mem_range.mp hl))
    simpa [limitRecord,h,hc,gate] using
      (tendsto_const_nhds (x := (1 : ℝ))).prodMk_nhds (hw.1 (v i) h)
  · have h' := h
    unfold poissonFeasible at h'
    push Not at h'
    obtain ⟨j,l,hl,hbad⟩ := h'
    have ht : Tendsto (fun k : ℕ ↦ (2 : ℕ)^k) atTop atTop :=
      tendsto_pow_atTop_atTop_of_one_lt (by norm_num)
    apply tendsto_const_nhds.congr'
    filter_upwards [ht.eventually (eventually_gt_atTop j)] with k hk
    have hc : 1 ≤ C k := by
      let f j l := violation (v i) (location α w j l)
      have hnn j l : 0 ≤ f j l := by unfold f violation; split <;> simp
      have h1 := Finset.single_le_sum (f := f j) (fun l _ ↦ hnn j l) (Finset.mem_range.mpr hl)
      have h2 := Finset.single_le_sum
        (f := fun j ↦ ∑ l ∈ Finset.range (w j).1, f j l)
        (fun j _ ↦ Finset.sum_nonneg fun l _ ↦ hnn j l) (Finset.mem_range.mpr hk)
      exact (show 1 ≤ f j l by simp [f,violation,hbad.not_gt]).trans (h1.trans h2)
    simp [limitRecord,h,gate,sub_nonpos.mpr hc]
    rfl

omit [Fintype ι] in
theorem fractional_record [Finite ι] (h : EdgeLaw ν c α) (hp : EdgeDensity ν c α p)
    (hα : 1 < α) (h2 : α < 2) (s : IIDSample P ν) (v : ι → ℝ) :
    TendstoInDistribution (sampleRecord c α s v) atTop (limitRecord α v)
      (fun _ ↦ P) (poissonLaw α) := by
  let := Fintype.ofFinite ι
  apply (approx_record h hp hα h2 s v).transfer (T := cutLimit α v) (sample_measurable c α s v)
  · intro k
    exact (marks_law h hp hα s (2^k) (features_measurable v)).continuous_comp
      (decode_cont α (2^k) v)
  · exact (tendstoInMeasure_of_tendsto_ae
      (fun k ↦ (cut_measurable α v k).aestronglyMeasurable)
      (cut_tendsto hα h2 v)).tendstoInDistribution (fun k ↦ (cut_measurable α v k).aemeasurable)

omit [Fintype ι] in
theorem fractional_likelihood [Finite ι] (h : EdgeLaw ν c α) (hp : EdgeDensity ν c α p)
    (hα : 1 < α) (h2 : α < 2) (s : IIDSample P ν) (v : ι → ℝ) :
    TendstoInDistribution (fun n w i ↦ ratio (sampleRecord c α s v n w i)) atTop
      (fun w i ↦ poissonLikelihoodLimit α w (v i)) (fun _ ↦ P) (poissonLaw α) := by
  let := Fintype.ofFinite ι
  have hc : Continuous (fun x : ι → ℝ × ℝ ↦ fun i ↦ ratio (x i)) := by
    unfold ratio
    fun_prop
  simpa only [Function.comp_def,ratio_limit] using
    (fractional_record h hp hα h2 s v).continuous_comp hc

end Asymptotics.Edge.Window
