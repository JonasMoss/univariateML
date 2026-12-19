module

public import Asymptotics.Basic.ConditionalDecision
public import Asymptotics.Basic.ClosedGraphTransfer

set_option linter.style.header false

/-! # Mapping a weak limit only on a selected branch

An exact binary decision is a continuous coordinate of a joint limit.
To transform the conditional law it suffices to check sequential
convergence along selected samples approaching a selected limit.
The transformation may depend on sample size and be singular on
every other branch.

## Deviations

The conditioning event has positive limiting probability. The result
uses normalized integrals, allowing arbitrary values at early sample
sizes where selection might have probability zero.
-/

public section
open Set Filter Topology MeasureTheory
namespace Asymptotics.BinaryDecision

private theorem selected_test {V : Type*} [MetricSpace V] [Zero V]
    (f : BoundedContinuousFunction V ℝ) {S : Type*} [MeasurableSpace S] {ν : Measure S} {D : Set S}
    (hD : NullMeasurableSet D ν) (v : S → V) (d : S → ℝ) :
    (∫ w in D, (f.compContinuous (⟨Prod.fst,continuous_fst⟩ : C(V × ℝ,V)))
      (D.indicator v w,d w) ∂ν) = ∫ w in D, f (v w) ∂ν := by
    apply integral_congr_ae
    filter_upwards [ae_restrict_mem₀ hD] with w hw
    rw [indicator_of_mem hw]
    rfl

theorem conditional_map
    {Ω Ξ E V : Type*} [MeasurableSpace Ω] [MeasurableSpace Ξ]
    {P : Measure Ω} {μ : Measure Ξ} [IsProbabilityMeasure P] [IsProbabilityMeasure μ]
    [MetricSpace E] [MeasurableSpace E] [BorelSpace E]
    [MetricSpace V] [MeasurableSpace V] [BorelSpace V] [SecondCountableTopology V] [Zero V]
    {Y : ℕ → Ω → E} {Z : Ξ → E}
    (h : TendstoInDistribution Y atTop Z (fun _ ↦ P) μ)
    (A : ℕ → Set Ω) (B : Set Ξ) (g : E → ℝ) (hg : Continuous g)
    (ha : ∀ n ω, g (Y n ω) = (A n).indicator (fun _ ↦ 1) ω)
    (hb : ∀ w, g (Z w) = B.indicator (fun _ ↦ 1) w)
    (hp : 0 < μ B) (a : ℕ → Ω → V) (b : Ξ → V)
    (hma : ∀ n, AEMeasurable (a n) P) (hmb : AEMeasurable b μ)
    (hseq : ∀ᵐ z ∂μ, z ∈ B → ∀ (u : ℕ → ℕ) (ω : ℕ → Ω), Tendsto u atTop atTop →
      (∀ᶠ j in atTop, ω j ∈ A (u j)) → Tendsto (fun j ↦ Y (u j) (ω j)) atTop (𝓝 (Z z)) →
      Tendsto (fun j ↦ a (u j) (ω j)) atTop (𝓝 (b z)))
    (f : BoundedContinuousFunction V ℝ) :
    Tendsto (fun n ↦ (∫ ω in A n, f (a n ω) ∂P) / P.real (A n)) atTop
      (𝓝 ((∫ w in B, f (b w) ∂μ) / μ.real B)) := by
  have hA (n) : NullMeasurableSet (A n) P := by
    have he : A n = {ω | g (Y n ω) = 1} := by ext ω; simp [ha]
    rw [he]
    exact nullMeasurableSet_eq_fun (hg.measurable.comp_aemeasurable
      (h.forall_aemeasurable n)) aemeasurable_const
  have hB : NullMeasurableSet B μ := by
    have he : B = {z | g (Z z) = 1} := by ext z; simp [hb]
    rw [he]
    exact nullMeasurableSet_eq_fun (hg.measurable.comp_aemeasurable
      h.aemeasurable_limit) aemeasurable_const
  let X n ω := ((A n).indicator (a n) ω,g (Y n ω))
  let W z := (B.indicator b z,g (Z z))
  have ht : TendstoInDistribution X atTop W (fun _ ↦ P) μ := by
    apply limit_of_successful_sequences (D := fun _ _ ↦ True) h
    · intro n
      exact ((hma n).indicator₀ (hA n)).prodMk
        (hg.measurable.comp_aemeasurable (h.forall_aemeasurable n))
    · exact (hmb.indicator₀ hB).prodMk (hg.measurable.comp_aemeasurable h.aemeasurable_limit)
    · simp
    filter_upwards [hseq] with z hz u ω hu _ hy
    have hd := (hg.tendsto _).comp hy
    refine Tendsto.prodMk_nhds ?_ hd
    by_cases hZ : z ∈ B
    · have he : ∀ᶠ j in atTop, ω j ∈ A (u j) := by
        have hl : 0 < g (Z z) := by simp [hb,hZ]
        filter_upwards [hd.eventually (lt_mem_nhds hl)] with j hj
        by_contra hn
        simp [ha,hn] at hj
      simp only [indicator_of_mem hZ]
      exact (hz hZ u ω hu he hy).congr' (he.mono fun j hj ↦ (indicator_of_mem hj _).symm)
    · have hl : g (Z z) < 1 := by simp [hb,hZ]
      simp only [indicator_of_notMem hZ]
      apply tendsto_const_nhds.congr'
      filter_upwards [hd.eventually (gt_mem_nhds hl)] with j hj
      have hn : ω j ∉ A (u j) := by intro hm; simp [ha,hm] at hj
      exact (indicator_of_notMem hn _).symm
  let k := f.compContinuous (⟨Prod.fst,continuous_fst⟩ : C(V × ℝ,V))
  have hl := conditional₀ ht A B Prod.snd continuous_snd ha hb hA hB hp k
  unfold X W k at hl
  simp_rw [selected_test f hB,selected_test f (hA _)] at hl
  exact hl

end Asymptotics.BinaryDecision
