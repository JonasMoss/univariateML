module

public import Asymptotics.Families.NIGIGApprox
public import Asymptotics.Basic.ApproxSelector
public import Asymptotics.Families.NIGBlockBound
public import Asymptotics.Threshold.Contact
import Mathlib.Tactic

set_option linter.style.header false

/-! # Measurable global near-maximizers for ordinary NIG

Four or more distinct observations force bounded likelihood over the
entire ordinary family. Countable dense selection gives a measurable
fit with additive error at most 1/n on the total log likelihood, even
when the supremum lies on a face. The proof works for arbitrary holds.

## Deviations

The existence guarantee holds almost surely for atomless iid samples
at each n ≥ 4. It does not establish exact finite attainment.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGIGApprox
open NIGDistinctEscape NIGContinuationIGLaw

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {D : Set Param} {n : ℕ} {h t : ℝ}

theorem log_bounded (hn : 4 ≤ n) {x : Fin n → ℝ} (hx : Function.Injective x) :
    BddAbove (finLogLikelihood nigLog x '' feasible) := by
  obtain ⟨B, hB⟩ := distinct_block_bounded hn hx
  refine ⟨log B, ?_⟩
  rintro _ ⟨p, hp, rfl⟩
  have he : joint x p = ∏ i, observationDensity p (x i) := rfl
  have hb : joint x p ≤ B := hB ⟨p, hp, rfl⟩
  rw [he] at hb
  have hpos (i : Fin n) := observationDensity_pos hp (x i)
  unfold finLogLikelihood nigLog
  rw [← log_prod (fun i _ ↦ (hpos i).ne')]
  exact log_le_log (Finset.prod_pos fun i _ ↦ hpos i) hb

/-- Selection on raw observations is independent of the data-generating law. -/
theorem rule (hd : D.Nonempty) (hs : D ⊆ feasible) (n : ℕ) :
    ∃ f : (Fin n → ℝ) → Param, Measurable f ∧ ∀ x, f x ∈ D ∧
      (4 ≤ n → Function.Injective x → ∀ p ∈ D,
        finLogLikelihood nigLog x p ≤ finLogLikelihood nigLog x (f x) + (n : ℝ)⁻¹) := by
  let ε := if n = 0 then (1 : ℝ) else (n : ℝ)⁻¹
  have he : 0 < ε := by
    unfold ε
    split
    · exact zero_lt_one
    next hn => exact inv_pos.mpr (Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn))
  have hm (p : Param) (hp : p ∈ D) :
      Measurable fun x : Fin n → ℝ ↦ finLogLikelihood nigLog x p := by
    unfold finLogLikelihood nigLog
    exact Finset.measurable_fun_sum _ fun i _ ↦
      ((observationDensity_continuous (hs hp)).measurable.comp (measurable_pi_apply i)).log
  have hc (x : Fin n → ℝ) : ContinuousOn (finLogLikelihood nigLog x) D := by
    unfold finLogLikelihood nigLog
    exact continuousOn_finsetSum _ fun i _ ↦ (log_continuousOn_param (x i)).mono hs
  obtain ⟨f, hf, hspec⟩ := ApproxSelector.exists_rule hd (finLogLikelihood nigLog) hm hc he
  refine ⟨f, hf, fun x ↦ ⟨(hspec x).1, fun hn hx ↦ ?_⟩⟩
  have hε : ε = (n : ℝ)⁻¹ := ite_eq_right (by omega)
  rw [← hε]
  exact (hspec x).2 ((log_bounded hn hx).mono (image_mono hs))

theorem exists_ae {ν : Measure ℝ} [NullSingletonClass ν]
    (hd : D.Nonempty) (hs : D ⊆ feasible) (s : IIDSample P ν) :
    ∃ m : EstimatorSequence Ω Param, ∀ᵐ ω ∂P, ∀ n, 4 ≤ n →
      m.estimate n ω ∈ D ∧ ∀ p ∈ D, sampleLogLikelihood s nigLog n ω p ≤
        sampleLogLikelihood s nigLog n ω (m.estimate n ω) + (n : ℝ)⁻¹ := by
  choose f hf hm using rule hd hs
  let obs (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  have ho (i : ℕ) : Measurable (obs i) := (s.law i).aemeasurable.measurable_mk
  refine ⟨⟨fun n ω ↦ f n (fun i ↦ obs i ω),
    fun n ↦ (hf n).comp (Measurable.of_eval fun i : Fin n ↦ ho i)⟩, ?_⟩
  have he : ∀ᵐ ω ∂P, ∀ i, s.obs i ω = obs i ω :=
    ae_all_iff.mpr fun i ↦ (s.law i).aemeasurable.ae_eq_mk
  filter_upwards [he, Threshold.ae_injective_obs s] with ω hω hi n hn
  have hx : Function.Injective (fun i : Fin n ↦ obs i.val ω) := by
    intro i j hij
    exact Fin.ext (hi ((hω _).trans (hij.trans (hω _).symm)))
  simp only [sampleLogLikelihood_eq_fin, hω]
  exact ⟨(hm n _).1, (hm n _).2 hn hx⟩

theorem exists_near (s : IIDSample P (law h t)) :
    ∃ m : EstimatorSequence Ω Param, Near s m := by
  let _ : NullSingletonClass (law h t) :=
    ⟨fun x ↦ withDensity_absolutelyContinuous _ _ (measure_singleton x)⟩
  have hd : feasible.Nonempty := ⟨(1,0,1,0), by norm_num [feasible]⟩
  obtain ⟨m, hm⟩ := exists_ae hd (Subset.refl _) s
  refine ⟨m, tendsto_const_nhds.congr' ?_⟩
  filter_upwards [eventually_ge_atTop 4] with n hn
  exact (ae_iff.mp (hm.mono fun _ hω ↦ hω n hn)).symm

end Asymptotics.NIGIGApprox
