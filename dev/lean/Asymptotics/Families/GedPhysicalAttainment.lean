module

public import Asymptotics.Families.GedPhysicalCompact
public import Asymptotics.Families.GedPhysicalRule
public import Asymptotics.Threshold.Uniform
import Asymptotics.Threshold.Contact
import all Asymptotics.Threshold.Uniform

set_option linter.style.header false

/-! # Attainment and measurable global selection for fixed-skew GED

The closed fit exists on every nonconstant sample. In particular a
measurable global maximizer exists almost surely for every sample size
at least two under any diffuse sampling distribution.

## Deviations

The skew fraction is fixed in (0,1). A held mean is normalized to one
half. A winning uniform fit belongs to the closure. No uniqueness
claim is made for the finite-power maximizers.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GedPhysical
open Threshold (uniformLaw)

variable {n : ℕ} {r : ℝ} {x : Fin n → ℝ}

theorem attained (hx : ∃ i j, x i ≠ x j) (held : Bool) (hr : r ∈ Ioo (0 : ℝ) 1) :
    ∃ p, win r held x p := by
  let q : Param := ((1/2,1),1)
  have hq : feasible held x q :=
    ⟨⟨one_pos,zero_le_one,le_rfl,fun _ ↦ rfl⟩,fun e ↦ (one_ne_zero e).elim⟩
  obtain ⟨K,hK,hs,hcomp⟩ := compact hx held hr (score r x q)
  have hk := hcomp q hq le_rfl
  obtain ⟨f,_,hf⟩ := exists_measurable_extended_argmax (F := value (n := n) r held) hK
    ⟨q,hk⟩ ((usc held hr n).mono (fun _ hz ↦ ⟨hz.1,hs hz.2⟩))
  have hm := isMaxOn_iff.mp (hf x).2
  have hq' := hm q hk
  rw [value_eq r hq] at hq'
  have ha : feasible held x (f x) := by
    by_contra h
    simp [value,h] at hq'
  rw [value_eq r ha] at hq'
  refine ⟨f x,ha,fun p hp ↦ ?_⟩
  rcases le_total (score r x p) (score r x q) with hl | hl
  · exact hl.trans (EReal.coe_le_coe_iff.mp hq')
  have he := hm p (hcomp p hp hl)
  rw [value_eq r hp,value_eq r ha] at he
  exact EReal.coe_le_coe_iff.mp he

theorem selector (held : Bool) (hr : r ∈ Ioo (0 : ℝ) 1) (n : ℕ) :
    ∃ f : (Fin n → ℝ) → Param, Measurable f ∧
    ∀ x, (∃ i j, x i ≠ x j) → win r held x (f x) := by
  obtain ⟨f,hf,hm⟩ := rule held hr n
  exact ⟨f,hf,fun x hx ↦ hm x (attained hx held hr)⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem exists_global_ae_of_diffuse {μ : Measure ℝ} [NullSingletonClass μ]
    (s : IIDSample P μ) (held : Bool) (hr : r ∈ Ioo (0 : ℝ) 1) :
    ∃ e : EstimatorSequence Ω Param, ∀ n, 2 ≤ n → ∀ᵐ ω ∂P,
      win r held (fun i : Fin n ↦ s.obs i.val ω) (e.estimate n ω) := by
  choose f hf hm using selector held hr
  let obs (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  have ho (i : ℕ) : Measurable (obs i) := (s.law i).aemeasurable.measurable_mk
  refine ⟨⟨fun n ω ↦ f n (fun i ↦ obs i ω),
    fun n ↦ (hf n).comp (Measurable.of_eval fun i : Fin n ↦ ho i)⟩, fun n hn ↦ ?_⟩
  have he : ∀ᵐ ω ∂P, ∀ i, s.obs i ω = obs i ω :=
    ae_all_iff.mpr fun i ↦ (s.law i).aemeasurable.ae_eq_mk
  filter_upwards [he,Threshold.ae_injective_obs s] with ω hω hi
  simp_rw [hω]
  apply hm
  refine ⟨⟨0,by omega⟩,⟨1,by omega⟩,?_⟩
  change obs 0 ω ≠ obs 1 ω
  rw [← hω,← hω]
  exact fun h ↦ Nat.zero_ne_one (hi h)

theorem exists_global (s : IIDSample P (uniformLaw 0 1)) (held : Bool)
    (hr : r ∈ Ioo (0 : ℝ) 1) :
    ∃ e : EstimatorSequence Ω Param,
      Tendsto (fun n ↦ P {ω | ¬ win r held (fun i : Fin n ↦ s.obs i.val ω) (e.estimate n ω)})
        atTop (𝓝 0) := by
  let _ : NullSingletonClass (uniformLaw 0 1) := by
    constructor
    intro x
    rw [uniformLaw, smul_apply, Measure.restrict_apply (measurableSet_singleton x),
      measure_mono_null inter_subset_left (measure_singleton x), smul_zero]
  obtain ⟨e,he⟩ := exists_global_ae_of_diffuse s held hr
  refine ⟨e,tendsto_const_nhds.congr' ?_⟩
  filter_upwards [eventually_ge_atTop 2] with n hn
  exact (ae_iff.mp (he n hn)).symm

end Asymptotics.GedPhysical
