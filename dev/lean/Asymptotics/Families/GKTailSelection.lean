module

public import Asymptotics.Families.GKTailConsistency
public import Asymptotics.Basic.ExtendedArgmax

set_option linter.style.header false

/-!
# Measurable g-and-k fits with a varying exponent

The median and scale satisfy a closed restriction. On each finite sample
space a measurable choice attains the global maximum whenever it exists.
We pass from finite samples to an estimator sequence using measurable
representatives of the observations.

## Deviations

The skew is fixed. The rule returns an arbitrary feasible parameter on
samples for which the maximum is not attained.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport
open scoped Matrix ENNReal

namespace Asymptotics.GKTail

noncomputable section


variable {p q : Param} {g z : ℝ}

variable {H : Hold} {n : ℕ}

private theorem joint_inv (g : ℝ) :
    ContinuousOn (Function.uncurry (inv g)) (univ ×ˢ D) := by
  rintro ⟨x, p⟩ ⟨_, hp⟩
  apply tendsto_order.2
  constructor
  · intro y hy
    have h : Q g p y < x := ((mono hp g) hy).trans_eq (eval_inv hp g x)
    have ho : IsOpen {r : ℝ × Param | Q g r.2 y < r.1} :=
      isOpen_lt ((continuous_Q g y).comp continuous_snd) continuous_fst
    filter_upwards [self_mem_nhdsWithin, mem_nhdsWithin_of_mem_nhds
      (ho.mem_nhds h)] with r hr hu
    exact (mono hr.2 g).lt_iff_lt.mp (lt_of_lt_of_eq hu (eval_inv hr.2 g r.1).symm)
  · intro y hy
    have h : x < Q g p y := (eval_inv hp g x).symm.trans_lt ((mono hp g) hy)
    have ho : IsOpen {r : ℝ × Param | r.1 < Q g r.2 y} :=
      isOpen_lt continuous_fst ((continuous_Q g y).comp continuous_snd)
    filter_upwards [self_mem_nhdsWithin, mem_nhdsWithin_of_mem_nhds
      (ho.mem_nhds h)] with r hr hu
    exact (mono hr.2 g).lt_iff_lt.mp ((eval_inv hr.2 g r.1).trans_lt hu)

theorem joint_L (g : ℝ) :
    ContinuousOn (Function.uncurry (L g)) (univ ×ˢ D) := by
  have he : EqOn (Function.uncurry (L g))
      (fun r : ℝ × Param ↦ score (GK.shape g) r.2.1.2 r.2.2
        (Function.uncurry (inv g) r)) (univ ×ˢ D) := fun _ hr ↦ L_inv hr.2 g _
  refine ContinuousOn.congr ?_ he
  unfold score
  have hi := joint_inv g
  apply ContinuousOn.sub (by fun_prop)
  apply ContinuousOn.log
  · have hd := (GK.regular g).contD
    have hl := (GK.regular g).contL
    have hb := (GK.regular g).contB
    have ht := (GK.regular g).contP
    unfold jac
    fun_prop
  · exact fun r hr ↦ ((GK.regular g).positive hr.2.1 hr.2.2 _).ne'

theorem sigma_adm (hH : IsClosed H) : IsSigmaCompact (adm H) := by
  have hl : IsLocallyClosed (adm H) := by
    refine ⟨{q : Param | 0 < q.1.2}, {q : Param | 0 ≤ q.2 ∧ q.1 ∈ H},
      isOpen_lt continuous_const (by fun_prop),
      (isClosed_le continuous_const continuous_snd).inter (hH.preimage continuous_fst), ?_⟩
    ext
    simp [adm, D, and_assoc]
  let _ := hl.locallyCompactSpace
  simpa only [image_univ, Subtype.range_coe] using
    (isSigmaCompact_univ.image (continuous_subtype_val (p := fun q ↦ q ∈ adm H)))

def total (g : ℝ) (x : Fin n → ℝ) (p : Param) := ∑ i, L g (x i) p

theorem data_selector (hH : IsClosed H) (hp : p ∈ adm H) (g : ℝ) (n : ℕ) :
    ∃ a : (Fin n → ℝ) → Param, Measurable a ∧ ∀ x, a x ∈ adm H ∧
      ((∃ q ∈ adm H, IsMaxOn (total g x) (adm H) q) →
        IsMaxOn (total g x) (adm H) (a x)) := by
  let F (x : Fin n → ℝ) (p : Param) : EReal := total g x p
  have hi (i : Fin n) : ContinuousOn (fun r : (Fin n → ℝ) × Param ↦ L g (r.1 i) r.2)
      (univ ×ˢ adm H) := by
    let f (r : (Fin n → ℝ) × Param) := (r.1 i, r.2)
    have fcont : Continuous f := by unfold f; fun_prop
    have hf : MapsTo f (univ ×ˢ adm H) (univ ×ˢ D) := fun _ h ↦ ⟨trivial, h.2.1⟩
    have h := (joint_L g).comp fcont.continuousOn hf
    simpa only [Function.comp_def, f, Function.uncurry] using h
  have ht : ContinuousOn (fun r : (Fin n → ℝ) × Param ↦ ∑ i, L g (r.1 i) r.2)
      (univ ×ˢ adm H) := by
    apply continuousOn_finsetSum
    exact fun i _ ↦ hi i
  have hc : ContinuousOn (Function.uncurry F) (univ ×ˢ adm H) :=
    continuous_coe_real_ereal.comp_continuousOn ht
  obtain ⟨a, ha, hm⟩ := exists_measurable_argmax_when_attained (sigma_adm hH)
    ⟨p, hp⟩ (F := F) (fun _ hu _ _ ↦ (hc.mono (prod_mono (subset_refl _) hu)).upperSemicontinuousOn)
  refine ⟨a, ha, fun x ↦ ⟨(hm x).1, ?_⟩⟩
  rintro ⟨q, hq, hmax⟩
  have hw := (hm x).2 ⟨q, hq, fun _ he ↦ EReal.coe_le_coe_iff.mpr (hmax he)⟩
  exact fun _ he ↦ EReal.coe_le_coe_iff.mp (hw he)

end
end Asymptotics.GKTail
end
