module

public import Asymptotics.Basic.PositiveThresholds
public import Asymptotics.Families.PowbendJointScale
public import Asymptotics.Families.PowbendSingular
import Mathlib.Analysis.Convex.Deriv
import Mathlib.Analysis.Normed.Group.Tannery
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Converting rank comparisons into power-bend cutoff laws

At a positive trial cutoff the score is finite even at exponents
with infinite untilted mean. Strict concavity converts its sign to
the event that the estimated cutoff is no greater than that trial.
Tightness and continuity of the comparison limits away from zero
then determine the entire limit distribution.

## Deviations

This transfer theorem assumes the limiting comparison probabilities.
A comparison at zero is used only above exponent two.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Stable

noncomputable section

open Boundary Heavy

variable {n : ℕ} {s w u t : ℝ}
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem secant_aux (s : ℝ) {u v : ℝ} (hu : w / 2 ≤ u) (hv : u < v) (k : ℕ) :
    ‖_root_.slope (fun t ↦ weight (s,t) k) u v‖ ≤ weight (s-1,w/2) k := by
  obtain ⟨c,hc,he⟩ := exists_hasDerivAt_eq_slope (fun t ↦ weight (s,t) k)
    (fun t ↦ -weight (s-1,t) k) hv
    (fun t _ ↦ (derivative_atom s t k).continuousAt.continuousWithinAt)
    (fun t _ ↦ derivative_atom s t k)
  rw [slope_def_field,← he,norm_neg,Real.norm_of_nonneg (weight_pos _ _).le]
  rw [weight,weight,exp_le_exp,potential,potential]
  dsimp
  linarith [mul_le_mul_of_nonneg_right (hu.trans hc.1.le) (rank_pos k).le]

theorem positive_Z (s : ℝ) (hw : 0 < w) :
    HasDerivAt (fun u ↦ Z (s,u)) (-Z (s-1,w)) w := by
  have hw' := half_lt_self hw
  apply HasDerivWithinAt.hasDerivAt _ (Ici_mem_nhds hw')
  let F (u : ℝ) (k : ℕ) := _root_.slope (fun t ↦ weight (s,t) k) w u
  let L := 𝓝[Ici (w/2) \ {w}] w
  have h (k : ℕ) : Tendsto (fun u ↦ F u k) L (𝓝 (-weight (s-1,w) k)) :=
    hasDerivWithinAt_iff_tendsto_slope.mp (derivative_atom s w k).hasDerivWithinAt
  have hbd : ∀ᶠ u in L, ∀ k, ‖F u k‖ ≤ weight (s-1,w/2) k := by
    filter_upwards [self_mem_nhdsWithin] with u hu
    intro k
    rcases lt_or_gt_of_ne (show u ≠ w from hu.2) with h|h
    · unfold F
      rw [slope_comm]
      exact secant_aux s hu.1 h k
    · exact secant_aux s hw'.le h k
  have ht := tendsto_tsum_of_dominated_convergence
    (summable_weight (p := (s-1,w/2)) (Or.inl (half_pos hw))) h hbd
  rw [tsum_neg] at ht
  apply hasDerivWithinAt_iff_tendsto_slope.mpr
  refine ht.congr' ?_
  filter_upwards [self_mem_nhdsWithin] with u hu
  simp only [F,slope_def_field,tsum_div_const]
  rw [(summable_weight (p := (s,u)) (Or.inl ((half_pos hw).trans_le hu.1))).tsum_sub
    (summable_weight (p := (s,w)) (Or.inl hw))]
  rfl

theorem positive_score (s : ℝ) (hw : 0 < w) (x : Fin n → ℕ) :
    HasDerivWithinAt (objective s x) (n * mean s w - total x) (Ici 0) w := by
  let c := ∑ i, -s * log (rank (x i))
  have he : objective s x = fun t ↦ c - t * total x - n * log (Z (s,t)) := by
    ext t
    simp [objective,logLik,logMass,potential,Finset.sum_sub_distrib,total,c,Finset.mul_sum]
  have hd := (HasDerivAt.hasDerivWithinAt (s := Ici (0:ℝ)) (positive_Z s hw)).log
    (Z_pos (p := (s,w)) (Or.inl hw)).ne'
  rw [he]
  have h := ((hasDerivAt_const w c).sub
    ((hasDerivAt_id' w).mul_const (total x))).hasDerivWithinAt.sub
      (hd.const_mul (n : ℝ))
  convert h using 1
  unfold mean
  ring

theorem threshold (hs : 1 < s) (hn : 0 < n) (x : Fin n → ℕ) (hu : 0 < u)
    (hw : 0 ≤ w) (hm : IsMaxOn (objective s x) (Ici 0) w) :
    w ≤ u ↔ (n:ℝ)*mean s u ≤ total x := by
  have hd := positive_score s hu x
  have hc := strict_objective hs x hn
  constructor
  · intro h
    rcases h.eq_or_lt with rfl|h
    · exact sub_nonpos.mp ((hm.isLocalMax (Ici_mem_nhds hu)).hasDerivAt_eq_zero
        (hd.hasDerivAt (Ici_mem_nhds hu))).le
    apply sub_nonpos.mp
    refine (hc.concaveOn.le_slope_of_hasDerivWithinAt hw hu.le h hd).trans ?_
    rw [slope_def_field]
    exact div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr (hm hu.le)) (sub_nonneg.mpr h.le)
  intro he
  by_contra! h
  have hl := hc.slope_lt_of_hasDerivWithinAt hu.le hw h hd
  have hz : 0 ≤ _root_.slope (objective s x) u w := by
    rw [slope_def_field]
    exact div_nonneg (sub_nonneg.mpr (hm hu.le)) (sub_nonneg.mpr h.le)
  linarith

def Comparison (sample : IIDSample P (law (s, 0))) (S : ℕ → Ω → ℝ) (Q : Measure ℝ)
    (D : ℝ → ℝ) (u : ℝ) :=
  Tendsto (fun n : ℕ ↦ P {ω | (n : ℝ) * mean (S n ω) (u / scale s n) ≤
    total (data sample n ω)}) atTop (𝓝 (Q (Ici (-D u))))

structure SliceFit (sample : IIDSample P (law (s, 0))) (S W : ℕ → Ω → ℝ) : Prop where
  measurable : ∀ n, AEMeasurable (W n) P
  tight : BoundedInProbability P (fun n ω ↦ scale s n * W n ω)
  power : TendstoInMeasure P S atTop (fun _ ↦ s)
  fit : Tendsto (fun n ↦ P {ω | ¬(0 ≤ W n ω ∧ (1 < S n ω →
    IsMaxOn (objective (S n ω) (data sample n ω)) (Ici 0) (W n ω)))}) atTop (𝓝 0)

variable {sample : IIDSample P (law (s, 0))} {S W : ℕ → Ω → ℝ} {Q : Measure ℝ}
  {D : ℝ → ℝ}

omit [IsProbabilityMeasure P] in
theorem SliceFit.transfer (h : SliceFit sample S W) (a : ℝ) (ha : 1 ≤ a) (hs : a < s)
    {E F : ℕ → Set Ω} {c : ℝ≥0∞}
    (ht : Tendsto (fun n ↦ P (E n)) atTop (𝓝 c))
    (he : ∀ n > 0, ∀ ω, a < S n ω → 0 ≤ W n ω →
      IsMaxOn (objective (S n ω) (data sample n ω)) (Ici 0) (W n ω) →
        (ω ∈ E n ↔ ω ∈ F n)) :
    Tendsto (fun n ↦ P (F n)) atTop (𝓝 c) := by
  let bad (n : ℕ) := {ω | s-a ≤ dist (S n ω) s} ∪
    {ω | ¬(0 ≤ W n ω ∧ (1 < S n ω →
      IsMaxOn (objective (S n ω) (data sample n ω)) (Ici 0) (W n ω)))}
  have hb : Tendsto (fun n ↦ P (bad n)) atTop (𝓝 0) := by
    have h' := (tendstoInMeasure_iff_dist.mp h.power (s-a) (sub_pos.mpr hs)).add h.fit
    rw [zero_add] at h'
    exact tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h'
      (fun _ ↦ bot_le) fun _ ↦ measure_union_le _ _
  have ho (n : ℕ) (hn : 0 < n) (ω : Ω) (hω : ω ∉ bad n) : ω ∈ E n ↔ ω ∈ F n := by
    obtain ⟨hd,hh⟩ := not_or.mp hω
    have hu : dist (S n ω) s < s-a := not_le.mp hd
    rw [Real.dist_eq] at hu
    have hp : a < S n ω := by linarith [(abs_lt.mp hu).1]
    obtain ⟨hw,hm⟩ := not_not.mp hh
    exact he n hn ω hp hw (hm (ha.trans_lt hp))
  have hl := ENNReal.Tendsto.sub ht hb (Or.inr ENNReal.zero_ne_top)
  have hu := ht.add hb
  rw [tsub_zero] at hl
  rw [add_zero] at hu
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' hl hu ?_ ?_
  · filter_upwards [eventually_gt_atTop 0] with n hn
    rw [tsub_le_iff_right]
    refine (measure_mono ?_).trans (measure_union_le _ _)
    intro ω hw
    by_cases hω : ω ∈ bad n
    · exact Or.inr hω
    exact Or.inl ((ho n hn ω hω).mp hw)
  filter_upwards [eventually_gt_atTop 0] with n hn
  refine (measure_mono ?_).trans (measure_union_le _ _)
  intro ω hw
  by_cases hω : ω ∈ bad n
  · exact Or.inr hω
  exact Or.inl ((ho n hn ω hω).mpr hw)

omit [IsProbabilityMeasure P] in
theorem SliceFit.zero (h : SliceFit sample S W) (hs : 2 < s)
    (hc : Comparison sample S Q D 0) :
    Tendsto (fun n ↦ P {ω | W n ω = 0}) atTop (𝓝 (Q (Ici (-D 0)))) := by
  refine h.transfer 2 (by norm_num) hs hc ?_
  intro n hn ω ht hw hm
  simp only [mem_ofPred_eq,zero_div]
  rcases hw.eq_or_lt with h₀|h₀
  · rw [← h₀] at hm ⊢
    exact iff_of_true (contact ht _ hm) rfl
  exact iff_of_false (not_le.mpr (positive_fit ht _ hn h₀ hm).2) h₀.ne'

theorem SliceFit.weak (h : SliceFit sample S W) (hs : 1 < s)
    [IsProbabilityMeasure Q] (ha : ∀ x, Q {x} = 0)
    (hd : ContinuousOn D (Ioi 0)) (hc : ∀ u > 0, Comparison sample S Q D u) :
    ∃ L : ProbabilityMeasure ℝ,
      PositiveThresholds.Values (fun u ↦ Q (Ici (-D u))) L ∧
      TendstoInDistribution (fun n ω ↦ scale s n * W n ω) atTop id
        (fun _ ↦ P) (L : Measure ℝ) := by
  refine PositiveThresholds.limit (fun n ↦ (h.measurable n).const_mul _)
    h.tight ?_ ((PositiveThresholds.ici ha).comp_continuousOn hd.neg) ?_
  · refine h.transfer 1 le_rfl hs (E := fun _ ↦ ∅) (by simp) ?_
    intro n hn ω _ hw _
    have ht : 0 ≤ scale s n := by unfold scale; positivity
    exact iff_of_false (notMem_empty _) (not_lt.mpr (mul_nonneg ht hw))
  intro u hu
  refine h.transfer 1 le_rfl hs (hc u hu) ?_
  intro n hn ω ht hw hm
  have hp : 0 < scale s n := by unfold scale; positivity
  simp only [mem_ofPred_eq]
  rw [← threshold ht hn _ (div_pos hu hp) hw hm,le_div_iff₀ hp,mul_comm]

end
end Asymptotics.Powbend.Stable
end
