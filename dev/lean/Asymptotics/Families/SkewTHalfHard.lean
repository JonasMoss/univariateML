module

public import Asymptotics.Families.SkewTHalfAttainment
import all Asymptotics.Families.SkewTHalfAttainment
import Asymptotics.Threshold.Contact

set_option linter.style.header false

/-! # The best hard half-Student fit

The positive hard face is closed within the skew-t chart. The same
superlevel bound as for the unrestricted optimum yields attainment.
The true parameter lies on this face, so the unrestricted consistency
argument also controls every hard maximizer.

## Deviations

These results concern the positive hard slant in inward coordinates
and include inverse degrees of freedom zero and one.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.SkewTHalfHard

open HalfSkewStudentConfine SkewTHalfAttainment
open HalfStudentFiniteTruth (Q H_pos)
open TwoPieceStudentRegular (V)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {b t : ℝ}

def hardFit (s : IIDSample P (Q b t)) (n : ℕ) (ω : Ω) (q : V) : Prop :=
  q ∈ D ∧ q 2 = 1 ∧ ∀ v ∈ D, v 2 = 1 →
    (∏ i ∈ Finset.range n, density (s.obs i ω) v) ≤
      ∏ i ∈ Finset.range n, density (s.obs i ω) q

private def hard : Set V := D ∩ {q | q 2 = 1}

private theorem hard_closed : IsClosed {q : V | q 2 = 1} :=
  isClosed_eq (PiLp.continuous_apply 2 _ 2) continuous_const

private theorem hard_rule (n : ℕ) :
    ∃ f : (Fin n → ℝ) → V, Measurable f ∧ ∀ x, f x ∈ hard ∧
      ((∃ q ∈ hard, IsMaxOn (fun p ↦ ∏ i, density (x i) p) hard q) →
        IsMaxOn (fun p ↦ ∏ i, density (x i) p) hard (f x)) := by
  have hc (i : Fin 4) : Continuous (fun y : V ↦ y i) := PiLp.continuous_apply 2 _ i
  have hD : IsLocallyClosed D :=
    (isOpen_lt (continuous_const (y := (0 : ℝ))) (hc 1)).isLocallyClosed.inter
      ((isClosed_Icc.preimage (hc 2)).inter (isClosed_Icc.preimage (hc 3))).isLocallyClosed
  have hh : IsLocallyClosed hard := hD.inter hard_closed.isLocallyClosed
  let := hh.locallyCompactSpace
  have hσ : IsSigmaCompact hard := isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance
  exact exists_measurable_product_argmax_when_attained hσ
    ⟨_, truth_mem one_pos (t := 1) (by norm_num), rfl⟩
    (fun _ hp ↦ density_nonneg hp.1) (density_usc.mono (fun _ hy ↦ ⟨hy.1, hy.2.1⟩)) n

private theorem hard_attained (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    {n : ℕ} (hn : 3 ≤ n) {x : Fin n → ℝ}
    (hx : Function.Injective x) (hpos : ∀ i, 0 < x i) :
    ∃ q ∈ hard, IsMaxOn (fun p ↦ ∏ i, density (x i) p) hard q := by
  let L (q : V) := ∏ i, density (x i) q
  have hp : 0 < L (truth b t) := by
    apply Finset.prod_pos
    intro i _
    rw [truth_density hb (hpos i)]
    exact H_pos hb _ _
  obtain ⟨M, J, hB⟩ := superlevel_box hn hx hp
  let K := {q : V | |q 0| ≤ M ∧ exp (-J) ≤ q 1 ∧ q 1 ≤ exp J ∧
    q 2 ∈ Icc (-1 : ℝ) 1 ∧ q 3 ∈ Icc (0 : ℝ) 1} ∩ {q | q 2 = 1}
  have hk : IsCompact K := (compact_box M J).inter_right hard_closed
  have hd : K ⊆ hard := fun _ h ↦ ⟨⟨(exp_pos _).trans_le h.1.2.1, h.1.2.2.2⟩, h.2⟩
  have hbox (q) (hq : q ∈ hard) (hc : L (truth b t) ≤ L q) : q ∈ K :=
    ⟨box_mem hq.1 (hB q hq.1 hc).1 (hB q hq.1 hc).2, hq.2⟩
  have h₀ := hbox (truth b t) ⟨truth_mem hb ht, rfl⟩ le_rfl
  obtain ⟨_, _, hm⟩ := exists_measurable_product_argmax hk ⟨_, h₀⟩
    (fun _ hp ↦ density_nonneg (hd hp).1)
    (density_usc.mono (fun _ hy ↦ ⟨hy.1, (hd hy.2).1⟩)) n
  obtain ⟨hq, hmax⟩ := hm x
  refine ⟨_, hd hq, isMaxOn_iff.mpr fun p hp ↦ ?_⟩
  rcases le_total (L (truth b t)) (L p) with h | h
  · exact hmax (hbox p hp h)
  · exact h.trans (hmax h₀)

variable [IsProbabilityMeasure P]

theorem exists_hard (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) (s : IIDSample P (Q b t)) :
    ∃ m : EstimatorSequence Ω V, ∀ n, 3 ≤ n → ∀ᵐ ω ∂P, hardFit s n ω (m.estimate n ω) := by
  choose f hf hmax using hard_rule
  let obs (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  have hm (i : ℕ) : Measurable (obs i) := (s.law i).aemeasurable.measurable_mk
  refine ⟨⟨fun n ω ↦ f n (fun i ↦ obs i ω),
    fun n ↦ (hf n).comp (Measurable.of_eval fun i : Fin n ↦ hm i)⟩, fun n hn ↦ ?_⟩
  have he : ∀ᵐ ω ∂P, ∀ i, s.obs i ω = obs i ω :=
    ae_all_iff.mpr fun i ↦ (s.law i).aemeasurable.ae_eq_mk
  let _ : NullSingletonClass (Q b t) := by unfold HalfStudentFiniteTruth.Q; infer_instance
  filter_upwards [he, Threshold.ae_injective_obs s, positive_sample s] with ω hω hinj hpos
  let x : Fin n → ℝ := fun i ↦ obs i ω
  have hx : Function.Injective x := by
    intro i j hij
    apply Fin.ext
    apply hinj
    simpa only [hω] using (show obs i ω = obs j ω from hij)
  have hpx (i : Fin n) : 0 < x i := by simpa only [hω] using hpos i
  obtain ⟨hd, hm⟩ := hmax n x
  have h := hm (hard_attained hb ht hn hx hpx)
  refine ⟨hd.1, hd.2, fun p hp hp' ↦ ?_⟩
  have heq (v : V) : (∏ i ∈ Finset.range n, density (s.obs i ω) v) =
      ∏ i : Fin n, density (x i) v := by
    simp_rw [hω]
    exact (Fin.prod_univ_eq_prod_range (fun i ↦ density (obs i ω) v) n).symm
  rw [heq, heq]
  exact h ⟨hp, hp'⟩

theorem hard_consistent (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (s : IIDSample P (Q b t)) (m : EstimatorSequence Ω V)
    (hf : ∀ n, 3 ≤ n → ∀ᵐ ω ∂P, hardFit s n ω (m.estimate n ω)) :
    Consistent P m.estimate (truth b t) := by
  apply likelihood_consistent hb ht s m
  apply tendsto_const_nhds.congr'
  filter_upwards [eventually_ge_atTop 3] with n hn
  apply Eq.symm
  apply ae_iff.mp
  filter_upwards [hf n hn, positive_sample s] with ω hω hx
  refine ⟨hω.1, ?_⟩
  have h := hω.2.2 (truth b t) (truth_mem hb ht) rfl
  simp_rw [truth_density hb (hx _)] at h
  rw [Finset.prod_div_distrib]
  exact (one_le_div (Finset.prod_pos fun _ _ ↦ H_pos hb t _)).mpr h

#print axioms exists_hard
#print axioms hard_consistent

end Asymptotics.SkewTHalfHard
end
