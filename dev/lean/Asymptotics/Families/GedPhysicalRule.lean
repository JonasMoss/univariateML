module

public import Asymptotics.Families.GedPhysicalScore
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false

/-! # Measurability and selection for the closed GED criterion

An observation outside a limiting uniform interval forces one power
penalty to diverge. At a covered configuration the limiting uniform
height alone gives the required upper bound. A compact exhaustion
then makes the entire winning relation measurable.

## Deviations

The selection here is conditional on attainment. The skew ratio is fixed.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GedPhysical
open Twopiece3SgedUniformChart

variable {n : ℕ} {r : ℝ} {held : Bool} {x : Fin n → ℝ} {p : Param}

noncomputable def value (r : ℝ) (held : Bool) (x : Fin n → ℝ) (p : Param) : EReal := by
  classical
  exact if feasible held x p then (score r x p : EReal) else ⊥

theorem value_eq (r : ℝ) (hp : feasible held x p) : value r held x p = score r x p := by
  simp [value,hp]

theorem value_le (r : ℝ) (held : Bool) (x : Fin n → ℝ) (p : Param) :
    value r held x p ≤ score r x p := by
  unfold value
  split <;> simp

theorem win_iff : win r held x p ↔ feasible held x p ∧
    IsMaxOn (value r held x) (domain held) p := by
  constructor
  · rintro ⟨hp,hw⟩
    refine ⟨hp,isMaxOn_iff.mpr fun q _ ↦ ?_⟩
    rw [value_eq r hp]
    by_cases h : feasible held x q
    · rw [value_eq r h]
      exact EReal.coe_le_coe_iff.mpr (hw q h)
    simp [value,h]
  · rintro ⟨hp,hw⟩
    refine ⟨hp,fun q hq ↦ ?_⟩
    have he := (isMaxOn_iff.mp hw) q hq.1
    rw [value_eq r hp,value_eq r hq] at he
    exact EReal.coe_le_coe_iff.mp he

private theorem cap_cont (hp : p ∈ domain held) :
    ContinuousAt (fun z : (Fin n → ℝ) × Param ↦ cap n z.2) (x,p) := by
  have ht : ContinuousAt (fun z : (Fin n → ℝ) × Param ↦ factor z.2.2) (x,p) :=
    (factor_cont hp.2.1).comp (x := (x,p)) (f := fun z : (Fin n → ℝ) × Param ↦ z.2.2) (by fun_prop)
  unfold cap
  apply continuousAt_const.mul
  exact ContinuousAt.log (by fun_prop) (mul_pos hp.1 (factor_pos hp.2.1)).ne'

private theorem edge_cont (r : ℝ) (hp : p ∈ domain held) (i : Fin n) :
    ContinuousAt (fun z : (Fin n → ℝ) × Param ↦ edge r (z.1 i) z.2) (x,p) := by
  have ht : ContinuousAt (fun z : (Fin n → ℝ) × Param ↦ halfExt z.2.2) (x,p) :=
    (half_cont hp.2.1).comp (x := (x,p)) (f := fun z : (Fin n → ℝ) × Param ↦ z.2.2) (by fun_prop)
  have hb : ContinuousAt (fun z : (Fin n → ℝ) × Param ↦ breadth z.2) (x,p) :=
    ContinuousAt.mul (by fun_prop)
      ((continuousAt_const.mul ht).inv₀ (mul_pos two_pos (half_pos hp.2.1)).ne')
  unfold edge distance join
  exact ContinuousAt.div (by fun_prop) hb (breadth_pos hp).ne'

private theorem soft (hr : r ∈ Ioo (0 : ℝ) 1) (hp : p ∈ domain held) (ht : 0 < p.2) :
    ContinuousWithinAt (Function.uncurry (value r held (n := n))) (univ ×ˢ domain held) (x,p) := by
  have hc : ContinuousAt (fun z : (Fin n → ℝ) × Param ↦ cap n z.2 -
      ∑ i, edge r (z.1 i) z.2 ^ (1/z.2.2)) (x,p) := by
    refine (cap_cont hp).sub (tendsto_finsetSum _ fun i _ ↦ ?_)
    exact (edge_cont r hp i).rpow (ContinuousAt.div continuousAt_const (by fun_prop) ht.ne')
      (Or.inr (by exact one_div_pos.mpr ht))
  have hg : ContinuousAt (fun z : (Fin n → ℝ) × Param ↦ z.2.2) (x,p) := by fun_prop
  refine ContinuousWithinAt.congr_of_eventuallyEq_of_mem
    (continuous_coe_real_ereal.continuousAt.comp hc).continuousWithinAt ?_ ⟨trivial,hp⟩
  filter_upwards [hg.continuousWithinAt.eventually (lt_mem_nhds ht),self_mem_nhdsWithin]
      with z hz hm
  exact (value_eq r (show feasible held z.1 z.2 from ⟨hm.2,fun h ↦ (hz.ne' h).elim⟩)).trans
    (congrArg _ (score_eq hr hm.2 hz))

theorem usc (held : Bool) (hr : r ∈ Ioo (0 : ℝ) 1) (n : ℕ) :
    UpperSemicontinuousOn (Function.uncurry (value r held (n := n))) (univ ×ˢ domain held) := by
  rintro ⟨x,p⟩ ⟨_,hp⟩ b hb
  change value r held x p < b at hb
  change p ∈ domain held at hp
  rcases hp.2.1.eq_or_lt with ht|ht
  case inr => exact (soft hr hp ht).eventually (gt_mem_nhds hb)
  have ht := ht.symm
  obtain ⟨B,hB,hb'⟩ := EReal.exists_between_coe_real hb
  have hc := (cap_cont (x := x) hp).continuousWithinAt (s := univ ×ˢ domain held)
  by_cases hf : feasible held x p
  · rw [value_eq r hf, score_hard r ht,EReal.coe_lt_coe_iff] at hB
    filter_upwards [hc.eventually (gt_mem_nhds hB),self_mem_nhdsWithin] with z hz hm
    exact lt_trans (lt_of_le_of_lt (value_le r held z.1 z.2)
      (EReal.coe_lt_coe_iff.mpr ((score_le hr hm.2).trans_lt hz))) hb'
  obtain ⟨i,hi⟩ : ∃ i, 1 < edge r (x i) p := by
    by_contra! h
    exact hf ⟨hp,fun _ i ↦ (hard_iff hr ht hp _).mp (h i)⟩
  obtain ⟨a,ha,hi'⟩ := exists_between hi
  obtain ⟨M,hM,hm⟩ := ((eventually_gt_atTop (0:ℝ)).and
    ((tendsto_rpow_atTop_of_base_gt_one _ ha).eventually
      (eventually_gt_atTop (cap n p + 1 - B)))).exists
  have hg : ContinuousAt (fun z : (Fin n → ℝ) × Param ↦ z.2.2) (x,p) := by fun_prop
  filter_upwards [self_mem_nhdsWithin,
    hc.eventually (gt_mem_nhds (lt_add_one (cap n p))),
    (edge_cont r hp i).continuousWithinAt.eventually (lt_mem_nhds hi'),
    hg.continuousWithinAt.eventually (gt_mem_nhds
      (show p.2 < 1/M by rw [ht]; exact one_div_pos.mpr hM))] with z hz hc' he ht'
  change value r held z.1 z.2 < b
  by_cases h : feasible held z.1 z.2
  · have ht0 : 0 < z.2.2 := lt_of_le_of_ne hz.2.2.1 fun e ↦
      (ha.trans he).not_ge ((hard_iff hr e.symm hz.2 _).mpr (h.2 e.symm i))
    have hpow : a ^ M ≤ edge r (z.1 i) z.2 ^ (1 / z.2.2) :=
      (rpow_le_rpow_of_exponent_le ha.le ((lt_div_iff₀ ht0).mpr (by
        rw [mul_comm]; exact (lt_div_iff₀ hM).mp ht')).le).trans
        (rpow_le_rpow (zero_le_one.trans ha.le) he.le (one_div_pos.mpr ht0).le)
    rw [value_eq r h]
    refine lt_trans (EReal.coe_lt_coe_iff.mpr ((score_penalty hr hz.2 ht0 i).trans_lt ?_)) hb'
    change cap n z.2 < cap n p + 1 at hc'
    change cap n p + 1 - B < a ^ M at hm
    linarith
  simp only [value,ite_eq_right h]
  exact lt_trans (EReal.bot_lt_coe _) hb'

private theorem value_measurable (r : ℝ) (held : Bool) (n : ℕ) :
    Measurable (Function.uncurry (value (n := n) r held)) := by
  classical
  exact Measurable.ite (feasible_measurable held n)
    (continuous_coe_real_ereal.measurable.comp (score_measurable r n)) measurable_const

theorem domain_sigma (held : Bool) : IsSigmaCompact (domain held) := by
  let := (domain_lc held).locallyCompactSpace
  exact isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance

theorem win_measurable (held : Bool) (hr : r ∈ Ioo (0 : ℝ) 1) (n : ℕ) :
    MeasurableSet {z : (Fin n → ℝ) × Param | win r held z.1 z.2} := by
  obtain ⟨c,hc⟩ := domain_ne held
  obtain ⟨B,hB,hU⟩ := domain_sigma held
  let K (j : ℕ) := insert c (B j)
  have hs (j) : K j ⊆ domain held := insert_subset hc ((subset_iUnion B j).trans_eq hU)
  have h (j) := exists_measurable_extended_argmax (F := value (n := n) r held)
    ((hB j).insert c) ⟨c,mem_insert _ _⟩
    ((usc held hr n).mono (fun _ hz ↦ ⟨hz.1,hs j hz.2⟩))
  choose f hf hmax using h
  have he (x : Fin n → ℝ) (p : Param) : win r held x p ↔ feasible held x p ∧
      ∀ j, value r held x (f j x) ≤ value r held x p := by
    rw [win_iff]
    refine and_congr_right fun _ ↦ ⟨fun h j ↦ h (hs j (hmax j x).1),?_⟩
    intro ha
    refine isMaxOn_iff.mpr fun q hq ↦ ?_
    rw [← hU,mem_iUnion] at hq
    obtain ⟨j,hj⟩ := hq
    exact ((isMaxOn_iff.mp (hmax j x).2) q (mem_insert_of_mem _ hj)).trans (ha j)
  simp only [he,ofPred_and,ofPred_forall]
  apply (feasible_measurable held n).inter
  apply MeasurableSet.iInter
  intro j
  have hv := value_measurable r held n
  exact measurableSet_le (hv.comp (measurable_fst.prodMk ((hf j).comp measurable_fst))) hv

theorem rule (held : Bool) (hr : r ∈ Ioo (0 : ℝ) 1) (n : ℕ) :
    ∃ f : (Fin n → ℝ) → Param, Measurable f ∧
    ∀ x, (∃ p, win r held x p) → win r held x (f x) := by
  obtain ⟨f,hf,hm⟩ := exists_measurable_argmax_when_attained
    (F := value (n := n) r held) (domain_sigma held) (domain_ne held)
    (fun _ hs _ _ ↦ (usc held hr n).mono (fun _ hz ↦ ⟨hz.1,hs hz.2⟩))
  refine ⟨f,hf,?_⟩
  rintro x ⟨p,hp⟩
  obtain ⟨he,hmax⟩ := win_iff.mp hp
  have h := (hm x).2 ⟨p,he.1,hmax⟩
  apply win_iff.mpr
  refine ⟨?_,h⟩
  by_contra hn
  have hh := (isMaxOn_iff.mp h) p he.1
  rw [value_eq r he] at hh
  simp [value,hn] at hh

end Asymptotics.GedPhysical
