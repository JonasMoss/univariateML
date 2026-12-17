module
public import Asymptotics.Families.DPKnotUniqueRate
public import Asymptotics.ExpFamily.DataTransform
import PaperLib.Probability.CentralLimitTheorem.PolyaSlutsky
import Asymptotics.Basic.Empirical

set_option linter.style.header false

/-! # Shared strict double Pareto decisions on the original sample

The same rank wins both comparisons with probability tending to one.
This statement quantifies over the entire finite score arrays, so applies
to every tie rule. It also excludes the second rank and the opposite face.

## Deviations

The iid sample consists of signed log excesses in units of the true
surviving rate. Ranks start at zero. The conclusion allows a win by
the first observation, which represents a supremum at an infinite rate.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.DPKnot
open Twopiece4GedPathLaw

/-- A strict common winner away from the second and last order statistics. -/
def agreed (n : ℕ) : Set (ℕ → ℝ) :=
  {w | ∃ k : ℕ, k < n ∧ k ≠ 1 ∧ ∀ j : ℕ, j ≤ n → j ≠ k →
    freeScore (spacings w) n j < freeScore (spacings w) n k ∧
    heldScore (spacings w) n j < heldScore (spacings w) n k}

theorem agreed_measurable (n : ℕ) : MeasurableSet (agreed n) := by
  unfold agreed
  rw [Set.ofPred_exists]
  apply MeasurableSet.iUnion
  intro k
  simp only [Set.ofPred_and, Set.ofPred_forall]
  refine (MeasurableSet.const _).inter
    ((MeasurableSet.iInter fun _ ↦ MeasurableSet.const False).inter
    (MeasurableSet.iInter fun j ↦ MeasurableSet.iInter fun _ ↦ MeasurableSet.iInter fun _ ↦ ?_))
  exact (measurableSet_lt ((measurable_freeScore n j).comp measurable_spacings)
    ((measurable_freeScore n k).comp measurable_spacings)).inter
    (measurableSet_lt ((measurable_heldScore n j).comp measurable_spacings)
      ((measurable_heldScore n k).comp measurable_spacings))

theorem agreed_ae : ∀ᵐ w ∂stdExpSpace, ∀ᶠ n in atTop, w ∈ agreed n := by
  have h := raw_positive.and (ae_mass.and (ae_winner_strict.and ae_winner_ne_one))
  rw [← spacings_law] at h
  filter_upwards [ae_of_ae_map measurable_spacings.aemeasurable h] with w hw
  have hsel := joint_selection (fun i ↦ (hw.1 i).le) hw.2.1 hw.2.2.1
  filter_upwards [hsel, eventually_gt_atTop (winner (spacings w))] with n hn hk
  exact ⟨_, hk, hw.2.2.2, hn.2⟩

private theorem agreed_mono {n : ℕ} {w u : ℕ → ℝ} (h : ∀ i < n + 1, w i = u i)
    (hw : w ∈ agreed n) : u ∈ agreed n := by
  have hs (i) (hi : i < n) : spacings w i = spacings u i :=
    h (i + 1) (Nat.succ_lt_succ hi)
  have hm (i) (hi : i ≤ n) := (prefix_eq hs hi).1
  have hl (i) (hi : i ≤ n) := left_congr hs hi
  obtain ⟨k, hk, hk', hwin⟩ := hw
  refine ⟨k, hk, hk', ?_⟩
  intro j hj hjk
  have he := hwin j hj hjk
  unfold freeScore heldScore heldWidth at he ⊢
  simp only [hm j hj, hm k hk.le, hm n le_rfl, hl j hj, hl k hk.le] at he
  exact he

theorem iid_agree {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P (expMeasure 1)) :
    Tendsto (fun n ↦ P {ω | samplePath s n ω ∉ agreed n}) atTop (𝓝 0) := by
  classical
  refine (tendsto_measure_compl_of_ae_eventually agreed_measurable agreed_ae).congr ?_
  intro n
  let f := (agreed n)ᶜ.indicator (fun _ ↦ (1 : ℝ))
  have hi := iid_transfer s n (F := f)
    (measurable_const.indicator (agreed_measurable n).compl) (by
      intro w u h
      have hh : w ∈ agreed n ↔ u ∈ agreed n :=
        ⟨agreed_mono h, agreed_mono fun i hi ↦ (h i hi).symm⟩
      simp [f, indicator, hh])
  have he := hi.measure_mem_eq (measurableSet_singleton (1 : ℝ))
  change stdExpSpace {x | x ∉ agreed n} = _
  simpa [f, indicator, preimage] using he.symm

/-- The surviving rate is computed at the chosen free knot. -/
noncomputable def chosen (n : ℕ) (w : ℕ → ℝ) (i j : ℕ) : JointReport :=
  let e := spacings w
  let L := left e (n + 1) i
  let R := mass e n - mass e i
  (trialReports w n i j, sqrt (n + 1 : ℝ) * (fitRatio n (R + sqrt (L * R)) - 1))

def maximizes (n : ℕ) (w : ℕ → ℝ) (i j : ℕ) : Prop :=
  Wins (Iic n) (freeScore (spacings w) n) i ∧ Wins (Iic n) (heldScore (spacings w) n) j

theorem agreed_choice {n i j : ℕ} {w : ℕ → ℝ} (h : w ∈ agreed n) (hw : maximizes n w i j) :
    i = finitePick freeScore n (spacings w) ∧ j = finitePick heldScore n (spacings w) := by
  obtain ⟨k,hk,_,hwin⟩ := h
  have hu (a b : ℕ) (hab : maximizes n w a b) : a = k ∧ b = k := by
    constructor
    · by_contra he
      exact (hwin a hab.1.1 he).1.not_ge (hab.1.2 k hk.le)
    · by_contra he
      exact (hwin b hab.2.1 he).2.not_ge (hab.2.2 k hk.le)
  obtain ⟨hf,hg⟩ := hu _ _ ⟨finite_pick_wins freeScore n _, finite_pick_wins heldScore n _⟩
  exact ⟨(hu _ _ hw).1.trans hf.symm, (hu _ _ hw).2.trans hg.symm⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Order-sensitive or randomized choices among the maximizing knots are
allowed. Only the resulting joint report needs to be measurable. -/
theorem any_iid_law (s : IIDSample P (expMeasure 1))
    {Y : ℕ → Ω → JointReport} (hm : ∀ n, AEMeasurable (Y n) P)
    (hw : ∀ n, ∀ᵐ ω ∂P, ∃ i j, maximizes n (samplePath s n ω) i j ∧
      Y n ω = chosen n (samplePath s n ω) i j) :
    TendstoInDistribution Y atTop
      (fun p : (ℕ → ℝ) × ℝ ↦ ((limitReport p.1, limitReport p.1), p.2))
      (fun _ ↦ P) (stdExpSpace.prod (gaussianReal 0 1)) := by
  refine tendstoInDistribution_of_tendsto_measure_dist_ge' (iid_rate_law s) hm ?_
  intro ε hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
    (iid_agree s) (fun _ ↦ zero_le) ?_
  intro n
  apply measure_mono_ae
  filter_upwards [hw n] with ω hω
  obtain ⟨i,j,hij,hy⟩ := hω
  intro he hgood
  obtain ⟨rfl,rfl⟩ := agreed_choice hgood hij
  rw [hy] at he
  exact hε.not_ge (he.trans_eq (dist_self _))

/-- Pareto for s = 1 and power for s = -1, with scale b and rate r. -/
noncomputable def oneSided (s b r : ℝ) : Measure ℝ :=
  (expMeasure 1).map (fun z ↦ b * exp (s * z / r))

variable {s b r : ℝ}

theorem log_law (hs : s = 1 ∨ s = -1) (hb : 0 < b) (hr : 0 < r) :
    (oneSided s b r).map (fun x ↦ s * r * log (x / b)) = expMeasure 1 := by
  unfold oneSided
  rw [Measure.map_map (by fun_prop) (by fun_prop)]
  have he : (fun x ↦ s * r * log (x / b)) ∘ (fun z ↦ b * exp (s * z / r)) = id := by
    ext z
    rw [Function.comp_apply, mul_div_cancel_left₀ _ hb.ne', log_exp, id_eq]
    rcases hs with rfl | rfl <;> field_simp
  rw [he, Measure.map_id]

noncomputable def signedSample (hs : s = 1 ∨ s = -1) (hb : 0 < b) (hr : 0 < r)
    (data : IIDSample P (oneSided s b r)) : IIDSample P (expMeasure 1) where
  obs i ω := s * r * log (data.obs i ω / b)
  independent := data.independent.comp (fun _ x ↦ s * r * log (x / b)) (fun _ ↦ by fun_prop)
  law i := by
    have h : HasLaw (fun x ↦ s * r * log (x / b)) (expMeasure 1) (oneSided s b r) :=
      ⟨(show Measurable (fun x ↦ s * r * log (x / b)) by fun_prop).aemeasurable,
        log_law hs hb hr⟩
    exact h.comp (data.law i)

/-- Both orientations, with the surviving rate fitted and held on the
same sample. The threshold coordinate is N s r log(b̂/b), N = n + 1.
The limiting variable on the last axis is independent of both reports. -/
theorem face_law (hs : s = 1 ∨ s = -1) (hb : 0 < b) (hr : 0 < r)
    (data : IIDSample P (oneSided s b r)) :
    let t := signedSample hs hb hr data
    TendstoInDistribution
      (fun n ω ↦ (orderedReports t n ω, sqrt (n + 1 : ℝ) * (fittedRate n (samplePath t n ω) - 1)))
      atTop (fun p : (ℕ → ℝ) × ℝ ↦ ((limitReport p.1, limitReport p.1), p.2))
      (fun _ ↦ P) (stdExpSpace.prod (gaussianReal 0 1)) :=
  iid_rate_law _

end Asymptotics.DPKnot
