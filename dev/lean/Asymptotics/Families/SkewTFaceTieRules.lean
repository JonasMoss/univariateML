module

public import Asymptotics.Families.SkewTFaceJoint
public import Asymptotics.Face.ExactSelection

set_option linter.style.header false

/-! # Two tie rules at any finite skew-normal slant

Compare two measurable tie rules. One prefers finite degrees of freedom,
the other prefers a skew-normal fit. Their simultaneous score rules force
all maximizers to agree on the branch with high probability.

## Deviations

This excludes cross-branch ties asymptotically. It does not assert
uniqueness within either branch. The score sign
rule and the nondegenerate Gaussian limit are explicit hypotheses.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.SkewTFace
noncomputable section

open Singular.SkewNormal (directDomain)
open SkewNormalInterior (law)
open Twopiece3NormalDirect (V N)
open SkewTHalfAttainment (finiteChart)
open Face Face.ExactSelection ProbabilityTheory
variable {p : N} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {s : IIDSample P (law p)} {m r : EstimatorSequence Ω V}

theorem prefer_face_any (hp : p ∈ directDomain)
    (hm : Choice univ s m) (hr : Choice nullSet s r) :
    ∃ a : EstimatorSequence Ω V, ∀ᶠ i in highProbability P,
      Wins univ s i.1 i.2 (a.estimate i.1 i.2) ∧
      ((∃ q ∈ nullSet, Wins univ s i.1 i.2 q) ↔ a.estimate i.1 i.2 3 = 0) := by
  classical
  have h (n : ℕ) : AEMeasurable (twiceGain s m r n) P := by
    have hl (u : EstimatorSequence Ω V) : AEMeasurable (fun ω ↦ sampleLogLikelihood s
        Twopiece3NormalDirect.ell n ω ((reported u).estimate n ω)) P :=
      Finset.aemeasurable_fun_sum _ fun i _ ↦
        Twopiece3NormalDirect.ell_joint_measurable.comp_aemeasurable
          ((s.law i).aemeasurable.prodMk ((reported u).measurable_estimate n).aemeasurable)
    have hf : AEMeasurable (fun ω ↦ sampleLogLikelihood s Twopiece3NormalDirect.ell n ω
        (Twopiece3NormalDirect.truth p)) P :=
      Finset.aemeasurable_fun_sum _ fun i _ ↦
        (Twopiece3NormalDirect.ell_measurable _).comp_aemeasurable (s.law i).aemeasurable
    exact ((hf.sub (hl r)).sub (hf.sub (hl m))).const_mul 2
  let T n := (h n).mk (twiceGain s m r n)
  let A n := {ω | T n ω = 0}
  have hA (n) : MeasurableSet (A n) := (h n).measurable_mk (measurableSet_singleton 0)
  let a : EstimatorSequence Ω V :=
    ⟨fun n ↦ (A n).piecewise (r.estimate n) (m.estimate n),
      fun n ↦ Measurable.piecewise (hA n) (r.measurable_estimate n) (m.measurable_estimate n)⟩
  have he : ∀ᶠ i in highProbability P, twiceGain s m r i.1 i.2 = T i.1 i.2 := by
    refine highProbability_iff.mpr (tendsto_const_nhds.congr' (.of_forall fun n ↦ ?_))
    exact (ae_iff.mp (h n).ae_eq_mk).symm
  refine ⟨a, ?_⟩
  filter_upwards [hm, hr, winners hp s one_pos, he, twiceGain_eq hp hm hr]
    with ⟨n, ω⟩ hm' hr' hw he' hg
  have h₁ := (direct_log s n ω (hw _ (mem_univ _) _ hm').1).1
  have h₂ := (direct_log s n ω (hw nullSet rfl _ hr').1).1
  have ht : ω ∈ A n ↔ likelihood s n ω (m.estimate n ω) = likelihood s n ω (r.estimate n ω) := by
    change T n ω = 0 ↔ _
    rw [← he', hg, mul_eq_zero, or_iff_right (by norm_num : (2 : ℝ) ≠ 0),
      sub_eq_zero, log_injOn_pos.eq_iff h₁ h₂]
  change Wins univ s n ω ((A n).piecewise (r.estimate n) (m.estimate n) ω) ∧
    ((∃ q ∈ nullSet, Wins univ s n ω q) ↔ (A n).piecewise (r.estimate n) (m.estimate n) ω 3 = 0)
  by_cases hx : ω ∈ A n
  · rw [piecewise_eq_of_mem _ _ _ hx]
    have hf : Wins univ s n ω (r.estimate n ω) :=
      ⟨⟨hr'.1.1, mem_univ _⟩, fun _ hq ↦ (hm'.2 hq).trans_eq (ht.mp hx)⟩
    exact ⟨hf, fun _ ↦ hr'.1.2, fun _ ↦ ⟨_, hr'.1.2, hf⟩⟩
  rw [piecewise_eq_of_notMem _ _ _ hx]
  refine ⟨hm', ?_, fun hq ↦ ⟨_, hq, hm'⟩⟩
  rintro ⟨q, hq, hwin⟩
  exact (hx (ht.mpr (le_antisymm ((hwin.2 hm'.1).trans (hr'.2 ⟨hwin.1.1, hq⟩))
    (hm'.2 ⟨hr'.1.1, mem_univ _⟩)))).elim

theorem all_branches_of_sign (hp : p ∈ directDomain) {Z : ℕ → Ω → ℝ}
    (hsign : ∀ m : EstimatorSequence Ω V, Choice univ s m →
      ∀ᶠ i in highProbability P, m.estimate i.1 i.2 3 = 0 ↔ Z i.1 i.2 ≤ 0) :
    ∀ᶠ i in highProbability P, ∀ q, Wins univ s i.1 i.2 q →
      (q ∈ nullSet ↔ Z i.1 i.2 ≤ 0) ∧
      (q ∈ finiteChart ↔ 0 < Z i.1 i.2) := by
  obtain ⟨m, hm⟩ := exists_full hp s
  have H : ∀ᶠ i in highProbability P,
      Wins univ s i.1 i.2 (m.estimate i.1 i.2) ∧
      ((∃ q ∈ finiteChart, Wins univ s i.1 i.2 q) ↔ m.estimate i.1 i.2 ∈ finiteChart) := by
    refine highProbability_iff.mpr (tendsto_const_nhds.congr' ?_)
    filter_upwards [eventually_ge_atTop 3] with n hn
    exact (ae_iff.mp (hm n hn)).symm
  have hc : Choice univ s m := H.mono fun _ h ↦ h.1
  obtain ⟨r, hr⟩ := (exists_both hp s).2
  obtain ⟨a, ha'⟩ := prefer_face_any hp hc hr
  have hc' : Choice univ s a := ha'.mono fun _ h ↦ h.1
  filter_upwards [H, ha', winners hp s one_pos, hsign _ hc, hsign _ hc']
     with i h h' hw h₁ h₂ q hq
  have hi := (hw _ (mem_univ _) _ hq).1
  have hem : q ∈ finiteChart ↔ q ∉ nullSet := by
    change _ ↔ q 3 ≠ 0
    exact ⟨fun hx ↦ hx.2.ne', fun hx ↦ ⟨hi, lt_of_le_of_ne hi.2.2.1 (Ne.symm hx)⟩⟩
  have hf : q ∈ nullSet ↔ Z i.1 i.2 ≤ 0 := by
    refine ⟨fun hq' ↦ h₂.mp (h'.2.mp ⟨q, hq', hq⟩), fun hs ↦ ?_⟩
    by_contra hx
    exact (h.2.mp ⟨q, hem.mpr hx, hq⟩).2.ne' (h₁.mpr hs)
  exact ⟨hf, hem.trans (not_congr hf |>.trans not_le)⟩

theorem branch_probabilities_of_sign (hp : p ∈ directDomain) {Z : ℕ → Ω → ℝ}
    {σ : NNReal} (hσ : σ ≠ 0)
    (hs : TendstoInDistribution Z atTop id (fun _ ↦ P) (gaussianReal 0 σ))
    (h : ∀ᶠ i in highProbability P, ∀ q, Wins univ s i.1 i.2 q →
      (q ∈ nullSet ↔ Z i.1 i.2 ≤ 0) ∧ (q ∈ finiteChart ↔ 0 < Z i.1 i.2)) :
    Tendsto (fun n ↦ P {ω | ∃ q ∈ nullSet, Wins univ s n ω q}) atTop (𝓝 (1 / 2)) ∧
    Tendsto (fun n ↦ P {ω | ∃ q ∈ finiteChart, Wins univ s n ω q}) atTop (𝓝 (1 / 2)) := by
  obtain ⟨m, hm⟩ := (exists_both hp s).1
  constructor
  · refine gaussian_probability hσ hs (B := fun n ↦ {ω | ∃ q ∈ nullSet, Wins univ s n ω q})
      ((highProbability_iff (P := P) (Q := fun i ↦
        (∃ q ∈ nullSet, Wins univ s i.1 i.2 q) ↔ Z i.1 i.2 ≤ 0)).mp ?_)
    filter_upwards [hm, h] with i hw hi
    exact ⟨fun ⟨q, hq, hf⟩ ↦ (hi q hf).1.mp hq,
      fun he ↦ ⟨_, (hi _ hw).1.mpr he, hw⟩⟩
  have hn : TendstoInDistribution (fun n ω ↦ -Z n ω) atTop id
      (fun _ ↦ P) (gaussianReal 0 σ) := by
    have ht := hs.continuous_comp (continuous_neg : Continuous (fun x : ℝ ↦ -x))
    refine ⟨ht.forall_aemeasurable, aemeasurable_id, ?_⟩
    simpa only [Function.comp_id, gaussianReal_map_neg, neg_zero, Measure.map_id] using! ht.tendsto
  let _ := nullSingletonClass_gaussianReal (μ := 0) hσ
  refine gaussian_probability hσ hn (B := fun n ↦ {ω | ∃ q ∈ finiteChart, Wins univ s n ω q})
    (sign_bridge hn (measure_singleton _) ?_)
  intro ε hε
  refine ⟨fun n ↦ {ω | Wins univ s n ω (m.estimate n ω) ∧ ∀ q, Wins univ s n ω q →
    (q ∈ nullSet ↔ Z n ω ≤ 0) ∧ (q ∈ finiteChart ↔ 0 < Z n ω)},
    highProbability_iff.mp (hm.and h), ?_⟩
  intro n ω hw he
  have hh := (abs_pos.mp (hε.trans he))
  rw [neg_ne_zero] at hh
  refine ⟨fun ⟨q, hq, hf⟩ ↦ neg_nonpos.mpr ((hw.2 q hf).2.mp hq).le, fun hx ↦ ?_⟩
  exact ⟨_, (hw.2 _ hw.1).2.mpr (lt_of_le_of_ne (neg_nonpos.mp hx) hh.symm), hw.1⟩

end
end Asymptotics.SkewTFace
end
