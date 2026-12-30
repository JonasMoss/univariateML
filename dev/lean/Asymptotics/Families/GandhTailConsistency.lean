module

public import Asymptotics.Families.GandhTailWald
import Mathlib.Analysis.SpecialFunctions.Integrability.Basic

/-!
# Consistency of Tukey g-and-h fits with free tail and held skew

At a fixed positive scale, the log density has a constant upper bound.
At a held median the envelope can grow logarithmically near that point.
The logarithmic singularity is integrable under the true density. The
result holds at every true exponent including zero.

## Deviations

The fitted median or scale must be held at truth. Both can be held.
The estimator is a measurable sequence maximizing the likelihood with
probability tending to one. No rate or limiting distribution is asserted.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport
open scoped Matrix ENNReal

namespace Asymptotics.GandhTail

noncomputable section


variable {p q : Param} {g z : ℝ}

private def dip (m : ℝ) :=
  (Icc (-1 + m) (1 + m)).indicator (fun y ↦ |log (y - m)|)

private theorem integrable_dip (hp : p ∈ D) (g m : ℝ) : Integrable (dip m) (μ g p) := by
  apply integrable_of_weighted hp
  · exact ((measurable_log.comp (measurable_id.sub_const m)).norm).indicator measurableSet_Icc
  · intro x
    by_cases h : x ∈ Icc (-1 + m) (1 + m)
    · rw [dip, indicator_of_mem h]
      exact abs_nonneg _
    · rw [dip, indicator_of_notMem h]
  have hi : IntervalIntegrable log volume (-1) 1 := intervalIntegral.intervalIntegrable_log'
  have hc : Continuous (density g p) := continuous_const.mul (cont_x hp g)
  have h := (intervalIntegrable_iff_integrableOn_Icc_of_le
    (show (-1:ℝ)+m ≤ 1+m by linarith)).mp
      ((hi.comp_sub_right m).abs.mul_continuousOn hc.continuousOn)
  refine (h.integrable_indicator measurableSet_Icc).congr (ae_of_all _ fun x ↦ ?_)
  by_cases hx : x ∈ Icc (-1+m) (1+m) <;> simp [dip,hx,mul_comm]

private theorem dip_upper (x m : ℝ) : -log |x - m| ≤ dip m x := by
  by_cases h : x ∈ Icc (-1+m) (1+m)
  · rw [dip, indicator_of_mem h, log_abs]
    exact neg_le_abs _
  · rw [dip, indicator_of_notMem h]
    have hh : 1 ≤ |x-m| := le_of_not_ge (fun ha ↦ h
      ⟨by linarith [(abs_le.mp ha).1],by linarith [(abs_le.mp ha).2]⟩)
    exact neg_nonpos.mpr (log_nonneg hh)

def fixedMedian (u : ℝ) : Hold := {a | a.1 = u}

def fixedScale (s : ℝ) : Hold := {a | a.2 = s}

theorem median_upper (hp : p ∈ D) (g : ℝ) : Upper g p (fixedMedian p.1.1) := by
  let _ := prob hp g
  refine ⟨fun x ↦ dip p.1.1 x + (2*|g|+2)^2/2,
    (integrable_dip hp g _).add (integrable_const _), ?_⟩
  have hn : ∀ᵐ x ∂μ g p, x ≠ p.1.1 := by simpa [ae_iff] using atomless hp g p.1.1
  filter_upwards [hn] with x hx
  intro q hq
  have he : q.1.1 = p.1.1 := hq.2
  have hd : 0 < |x - p.1.1| := abs_pos.mpr (sub_ne_zero.mpr hx)
  by_cases hs : x ∈ range (Q g q)
  · obtain ⟨z,rfl⟩ := hs
    rw [pdf_eq hq.1,exp_le_exp]
    have hb := UnivariateML.GandhTail.score_separated hq.1.1 hq.1.2
      (μ := q.1.1) (z := z) (g := g) (x := Q g q z) rfl hd (by rw [he])
    linarith [dip_upper (Q g q z) p.1.1, abs_nonneg z]
  · rw [pdf,ite_eq_right hs]
    exact (exp_pos _).le

theorem scale_upper (hp : p ∈ D) (g : ℝ) : Upper g p (fixedScale p.1.2) := by
  let _ := prob hp g
  refine ⟨fun _ ↦ -log p.1.2 + (|g|+1)^2/2, integrable_const _, ae_of_all _ fun x q hq ↦ ?_⟩
  have he : q.1.2 = p.1.2 := hq.2
  by_cases hs : x ∈ range (Q g q)
  · obtain ⟨z,rfl⟩ := hs
    rw [pdf_eq hq.1,exp_le_exp]
    exact (UnivariateML.GandhTail.score_scale hq.1.1 hq.1.2 hp.1 he.ge g _).trans
      (sub_le_self _ (abs_nonneg _))
  · rw [pdf,ite_eq_right hs]
    exact (exp_pos _).le

variable {n : ℕ}

/-- Product of densities with the common Gaussian factor omitted. -/
def lik (g : ℝ) (x : Fin n → ℝ) (p : Param) := ∏ i, pdf g (x i) p

theorem all_pos (x : Fin n → ℝ) (hl : 0 < lik g x p) (i : Fin n) :
    0 < pdf g (x i) p := by
  apply lt_of_le_of_ne (nn _ _ _)
  intro he
  exact hl.ne' (Finset.prod_eq_zero (Finset.mem_univ i) he.symm)

private theorem compare (x : Fin n → ℝ)
    (hp : ∀ i, 0 < pdf g (x i) p) (hl : lik g x p ≤ lik g x q) :
    0 ≤ ∑ i, contrast g p (x i) q := by
  have h1 : 0 < lik g x p := Finset.prod_pos (fun i _ ↦ hp i)
  have h2 := h1.trans_le hl
  have hi := log_le_log h1 hl
  have ha := all_pos x h2
  rw [lik,lik,Real.log_prod (fun i _ ↦ (hp i).ne'),
    Real.log_prod (fun i _ ↦ (ha i).ne')] at hi
  have hb : 0 ≤ ∑ i, (log (pdf g (x i) q) - log (pdf g (x i) p)) := by
    rw [Finset.sum_sub_distrib]
    exact sub_nonneg.mpr hi
  refine hb.trans (Finset.sum_le_sum fun i _ ↦ ?_)
  unfold contrast ratio
  rw [ite_eq_left (hp i),← log_div (ha i).ne' (hp i).ne']
  exact log_le_log (div_pos (ha i) (hp i))
    (le_max_right _ _)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def Fits {ν : Measure ℝ} (s : IIDSample P ν) (g : ℝ) (S : Set Param)
    (m : EstimatorSequence Ω Param) : Prop :=
  Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ S ∧
    IsMaxOn (lik g (fun i : Fin n ↦ s.obs i ω)) S (m.estimate n ω))}) atTop (𝓝 0)

variable (sample : IIDSample P (μ g p)) {S : Set Param} (m : EstimatorSequence Ω Param)

theorem consistent_on {H : Hold} (hp : p ∈ S) (hS : S ⊆ adm H)
    (hH : IsClosed H) (hu : Upper g p H)
    (hm : Fits sample g S m) : Consistent P m.estimate p := by
  apply consistent_of_competitive (hS hp) hH hu sample m
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hm
    (fun _ ↦ bot_le) (fun n ↦ measure_mono_ae ?_)
  have ht (i : ℕ) : ∀ᵐ ω ∂P, 0 < pdf g (sample.obs i ω) p := by
    have hr : ∀ᵐ x ∂P.map (sample.obs i), 0 < pdf g x p := by
      rw [(sample.law i).map_eq]
      exact pos_ae (hS hp).1 g
    exact ae_of_ae_map (sample.law i).aemeasurable hr
  filter_upwards [ae_all_iff.mpr ht] with ω hω
  intro hb hf
  apply hb
  refine ⟨hS hf.1,?_⟩
  rw [← Fin.sum_univ_eq_sum_range]
  exact compare _ (fun i ↦ hω i) (hf.2 hp)

/-- Median held at truth. Scale and tail may both vary. -/
theorem median_held (hp : p ∈ S) (hS : S ⊆ adm (fixedMedian p.1.1))
    (hm : Fits sample g S m) : Consistent P m.estimate p :=
  consistent_on sample m hp hS (isClosed_eq continuous_fst continuous_const)
    (median_upper (hS hp).1 g) hm

/-- Scale held at truth. Median and tail may both vary. -/
theorem scale_held (hp : p ∈ S) (hS : S ⊆ adm (fixedScale p.1.2))
    (hm : Fits sample g S m) : Consistent P m.estimate p :=
  consistent_on sample m hp hS (isClosed_eq continuous_snd continuous_const)
    (scale_upper (hS hp).1 g) hm

end
end Asymptotics.GandhTail
end
