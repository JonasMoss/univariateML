module

public import Asymptotics.Families.GKSkewWald
public import Asymptotics.Basic.StrongFit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global consistency and attainment with free g-and-k skew

Write the coordinates as (((median, scale), tail), skew). Closed holds
intersect the positive-scale, nonnegative-tail domain. At least one of
median, scale or tail is held at its true value. This covers all
the viable variable-skew fits.

## Deviations

Attainment is eventually almost sure. GKSkewFit treats deterministic
samples. No efficiency assertion is made here.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open scoped Matrix ENNReal

namespace Asymptotics.GKSkew

noncomputable section

open GKTail

variable {p q : Param} {g z x a : ℝ} {n : ℕ}

theorem joint_inv : ContinuousOn (fun r : ℝ × Fit ↦ inv r.2.2 r.1 r.2.1)
    (univ ×ˢ domain) := by
  have hc (y : ℝ) : Continuous (fun r : Fit ↦ Q r.2 r.1 y) := by
    unfold Q forward
    dsimp only [GK.shape]
    fun_prop (disch := intros; positivity)
  rintro ⟨x,p,g⟩ ⟨_,hp⟩
  apply tendsto_order.2
  constructor
  · intro y hy
    have h : Q g p y < x := ((mono hp g) hy).trans_eq (eval_inv hp g x)
    have ho : IsOpen {r : ℝ × Fit | Q r.2.2 r.2.1 y < r.1} :=
      isOpen_lt ((hc y).comp continuous_snd) continuous_fst
    filter_upwards [self_mem_nhdsWithin, mem_nhdsWithin_of_mem_nhds
      (ho.mem_nhds h)] with r hr hu
    exact (mono (p := r.2.1) hr.2 r.2.2).lt_iff_lt.mp
      (lt_of_lt_of_eq hu (eval_inv (p := r.2.1) hr.2 r.2.2 r.1).symm)
  · intro y hy
    have h : x < Q g p y := (eval_inv hp g x).symm.trans_lt ((mono hp g) hy)
    have ho : IsOpen {r : ℝ × Fit | r.1 < Q r.2.2 r.2.1 y} :=
      isOpen_lt continuous_fst ((hc y).comp continuous_snd)
    filter_upwards [self_mem_nhdsWithin, mem_nhdsWithin_of_mem_nhds
      (ho.mem_nhds h)] with r hr hu
    exact (mono (p := r.2.1) hr.2 r.2.2).lt_iff_lt.mp
      ((eval_inv (p := r.2.1) hr.2 r.2.2 r.1).trans_lt hu)

theorem joint : ContinuousOn (Function.uncurry logLike) (univ ×ˢ domain) := by
  have he : EqOn (Function.uncurry logLike)
      (fun r : ℝ × Fit ↦ score (GK.shape r.2.2) r.2.1.1.2 r.2.1.2
        (inv r.2.2 r.1 r.2.1)) (univ ×ˢ domain) :=
    fun r hr ↦ L_inv (p := r.2.1) hr.2 r.2.2 _
  refine ContinuousOn.congr ?_ he
  unfold score
  have hi := joint_inv
  apply ContinuousOn.sub (by fun_prop)
  apply ContinuousOn.log
  · unfold jac
    dsimp only [GK.shape]
    fun_prop (disch := intros; positivity)
  · exact fun r hr ↦ ((GK.regular r.2.2).positive hr.2.1 hr.2.2 _).ne'

def positive : Set Fit := {r | 0 < r.1.1.2}
def restriction (S : Set Fit) := {r : Fit | 0 ≤ r.1.2} ∩ S

variable {S : Set Fit}

theorem eq_domain (S : Set Fit) : positive ∩ restriction S = domain ∩ S := by
  ext
  simp [positive,restriction,domain,D,and_assoc]

theorem model (hS : IsClosed S) : StrongFit.Model positive (restriction S) logLike := by
  refine ⟨isOpen_lt continuous_const (by fun_prop),
    (isClosed_le continuous_const (by fun_prop)).inter hS,?_⟩
  rw [eq_domain]
  exact joint.mono (prod_mono (subset_refl _) inter_subset_left)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem exclude_all (hp : p ∈ D) (s : IIDSample P (μ g p))
    (ha : admissible p (domain ∩ S)) :
    StrongFit.Exclusion s logLike (positive ∩ restriction S) (p,g) := by
  rw [eq_domain]
  exact fun _ h ↦ exclusion hp s inter_subset_left ha h

theorem consistent (hp : p ∈ D) (s : IIDSample P (μ g p))
    (hS : IsClosed S) (ht : (p, g) ∈ S) (ha : admissible p (domain ∩ S))
    (m : EstimatorSequence Ω Fit) (hm : MaximizesInProbability s logLike (domain ∩ S) m) :
    Consistent P m.estimate (p,g) := by
  rw [← eq_domain] at hm
  exact StrongFit.consistent (model hS) (by rw [eq_domain]; exact ⟨hp,ht⟩) s
    (exclude_all hp s ha) m hm

theorem selection (hp : p ∈ D) (s : IIDSample P (μ g p))
    (hS : IsClosed S) (ht : (p, g) ∈ S) (ha : admissible p (domain ∩ S)) :
    ∃ m : EstimatorSequence Ω Fit,
      (∀ᵐ ω ∂P, ∀ᶠ n in atTop, m.estimate n ω ∈ domain ∩ S ∧
        IsMaxOn (sampleLogLikelihood s logLike n ω) (domain ∩ S) (m.estimate n ω)) ∧
      (∀ᵐ ω ∂P, Tendsto (fun n ↦ m.estimate n ω) atTop (𝓝 (p,g))) ∧
      MaximizesInProbability s logLike (domain ∩ S) m ∧ Consistent P m.estimate (p,g) := by
  rw [← eq_domain]
  exact StrongFit.selection (model hS) (by rw [eq_domain]; exact ⟨hp,ht⟩) s
    (exclude_all hp s ha)

end
end Asymptotics.GKSkew
end
