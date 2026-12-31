module

public import Asymptotics.Families.GandhTailSelection

/-!
# Existence of consistent estimators with skew held and free tail

A countable family of probability-one events rules out every exact
observation at the true median. On that joint event the finite-sample
theorems give attainment for each positive sample size. The measurable
choice thus maximizes almost surely, so Wald separation gives consistency.

## Deviations

The model holds median, scale or both at truth. The result gives
measurable choices without prescribing an algorithm or a tie-break.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport
open scoped Matrix ENNReal

namespace Asymptotics.GandhTail

noncomputable section


variable {p q : Param} {g z : ℝ}

variable {H : Hold} {n : ℕ}

theorem attained {x : Fin n → ℝ}
    (h : ∃ v, IsGreatest
      (values Gandh.shape x fun m s a _ ↦ (m, s) ∈ H ∧ a = g) v) :
    ∃ q ∈ adm H, IsMaxOn (lik g x) (adm H) q := by
  obtain ⟨_, ⟨m, s, a, k, w, ⟨hh, ha⟩, hs, hk, hw, _, rfl⟩, hmax⟩ := h
  subst a
  let q : Param := ((m, s), k)
  have hq : q ∈ D := ⟨hs, hk⟩
  have he : lik g x q = exp (∑ i, score (Gandh.shape g) s k (w i)) := by
    rw [lik,Real.exp_sum]
    apply Finset.prod_congr rfl
    intro i _
    rw [← hw i]
    exact pdf_eq hq g (w i)
  refine ⟨q, ⟨hq, hh⟩, fun r hr ↦ ?_⟩
  change lik g x r ≤ lik g x q
  rw [he]
  by_cases hl : 0 < lik g x r
  · choose y hy using fun i ↦ (pos_iff g (x i) r).mp (all_pos x hl i)
    have he' : lik g x r = exp (∑ i, score (Gandh.shape g) r.1.2 r.2 (y i)) := by
      rw [lik,Real.exp_sum]
      refine Finset.prod_congr rfl fun i _ ↦ ?_
      rw [← hy i,pdf_eq hr.1]
    rw [he',exp_le_exp]
    exact hmax ⟨r.1.1, r.1.2, g, r.2, y, ⟨hr.2, rfl⟩, hr.1.1, hr.1.2,
      hy,fun _ ↦ (Gandh.regular g).positive hr.1.1 hr.1.2 _,rfl⟩
  · exact (le_of_not_gt hl).trans (exp_pos _).le

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (sample : IIDSample P (μ g p))

/-- A sequence of measurable MLEs, exact almost surely for each
nonempty sample and consistent in probability. -/
def Fit (sample : IIDSample P (μ g p)) (H : Hold) :=
  ∃ m : EstimatorSequence Ω Param,
    (∀ n, 0 < n → ∀ᵐ ω ∂P, m.estimate n ω ∈ adm H ∧
      IsMaxOn (lik g (fun i : Fin n ↦ sample.obs i ω)) (adm H) (m.estimate n ω)) ∧
    Fits sample g (adm H) m ∧ Consistent P m.estimate p

theorem exists_fit (hH : IsClosed H) (hp : p ∈ adm H) (hu : Upper g p H)
    (h : ∀ n, 0 < n → ∀ x : Fin n → ℝ, (∀ i, x i ≠ p.1.1) →
      ∃ q ∈ adm H, IsMaxOn (lik g x) (adm H) q) : Fit sample H := by
  choose a ha hmax using data_selector hH hp g
  let obs (i : ℕ) := (sample.law i).aemeasurable.mk (sample.obs i)
  have hm (i : ℕ) : Measurable (obs i) := (sample.law i).aemeasurable.measurable_mk
  let m : EstimatorSequence Ω Param :=
    ⟨fun n ω ↦ a n (fun i ↦ obs i ω),
      fun n ↦ (ha n).comp (Measurable.of_eval fun i : Fin n ↦ hm i)⟩
  have he : ∀ᵐ ω ∂P, ∀ i, sample.obs i ω = obs i ω :=
    ae_all_iff.mpr fun i ↦ (sample.law i).aemeasurable.ae_eq_mk
  have hx : ∀ᵐ ω ∂P, ∀ i, sample.obs i ω ≠ p.1.1 := by
    have ht : ∀ᵐ x ∂μ g p, x ≠ p.1.1 := by simpa [ae_iff] using atomless hp.1 g p.1.1
    apply ae_all_iff.mpr
    intro i
    rw [← (sample.law i).map_eq] at ht
    exact ae_of_ae_map (sample.law i).aemeasurable ht
  have he' (n : ℕ) (hn : 0 < n) : ∀ᵐ ω ∂P, m.estimate n ω ∈ adm H ∧
      IsMaxOn (lik g (fun i : Fin n ↦ sample.obs i ω)) (adm H) (m.estimate n ω) := by
    filter_upwards [he, hx] with ω hω hω'
    let x : Fin n → ℝ := fun i ↦ obs i ω
    rw [show (fun i : Fin n ↦ sample.obs i ω) = x from funext fun i ↦ hω i]
    exact ⟨(hmax n x).1, (hmax n x).2 (h n hn x (fun i hi ↦ hω' i ((hω i).trans hi)))⟩
  have hm' : Fits sample g (adm H) m := by
    apply tendsto_const_nhds.congr'
    filter_upwards [eventually_gt_atTop 0] with n hn
    exact (ae_iff.mp (he' n hn)).symm
  exact ⟨m, he', hm', consistent_on sample m hp (subset_refl _) hH hu hm'⟩

theorem median_fit (hp : p ∈ D) : Fit sample (fixedMedian p.1.1) := by
  refine exists_fit sample (isClosed_eq continuous_fst continuous_const)
    ⟨hp, rfl⟩ (median_upper hp g) ?_
  intro n hn x hx
  exact attained ((UnivariateML.GandhTail.scale_tail_iff hn x p.1.1 g).mpr hx)

theorem scale_fit (hp : p ∈ D) : Fit sample (fixedScale p.1.2) := by
  refine exists_fit sample (isClosed_eq continuous_snd continuous_const)
    ⟨hp, rfl⟩ (scale_upper hp g) ?_
  intro n hn x _
  exact attained (UnivariateML.GandhTail.location_tail hn x g hp.1)

theorem tail_fit (hp : p ∈ D) : Fit sample {p.1} := by
  have hu : Upper g p {p.1} := by
    obtain ⟨u, hi, hb⟩ := scale_upper hp g
    refine ⟨u, hi, ?_⟩
    filter_upwards [hb] with x hx
    exact fun q hq ↦ hx q ⟨hq.1, congrArg Prod.snd (show q.1 = p.1 from hq.2)⟩
  refine exists_fit sample isClosed_singleton ⟨hp, rfl⟩ hu ?_
  intro n hn x _
  apply attained
  have hh (m s : ℝ) : (m, s) ∈ ({p.1} : Hold) ↔ m = p.1.1 ∧ s = p.1.2 :=
    Prod.ext_iff
  simpa only [hh, and_assoc] using UnivariateML.GandhTail.tail_only x p.1.1 g hp.1

end
end Asymptotics.GandhTail
end
