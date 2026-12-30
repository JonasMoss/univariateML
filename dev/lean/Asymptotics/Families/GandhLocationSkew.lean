module

public import Asymptotics.Families.GandhLocationSkewPath
public import Asymptotics.Families.GandhLocationSkewControl
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Maximum likelihood for the Tukey median and skew

The product likelihood admits a finite maximum exactly under the two
oriented count tests. For independent observations from an admissible
truth, strong exclusion gives eventual attainment, consistency for
global fits and strongly consistent measurable selections.

## Deviations

The scale and strictly positive tail are held. For zero tail the
likelihood is unbounded as shown in UnivariateML.Gandh.
-/

@[expose] public section

open Set Real Filter Topology UnivariateML GQuantile
open Asymptotics.GandhScaleSkew Asymptotics.GandhSkew
open MeasureTheory ProbabilityTheory

namespace Asymptotics.GandhLocationSkew

noncomputable section

variable {n : ℕ} {x : Fin n → ℝ} {σ h v m t y z d : ℝ}

variable {p q : P4} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def restrict (p : P4) : Set P4 := {q | q.1.1.2 = p.1.1.2 ∧ q.1.2 = p.1.2}

def embed (p : P4) (m v : ℝ) : P4 := (((m,p.1.1.2),p.1.2),v)

theorem recover (hq : q ∈ restrict p) : embed p q.1.1.1 q.2 = q := by
  rw [embed,← hq.1,← hq.2]

theorem embedded (p : P4) (m v : ℝ) : embed p m v ∈ restrict p := ⟨rfl,rfl⟩

theorem product (hp : p ∈ domain) (hh : 0 < p.1.2) (m v : ℝ) (x : Fin n → ℝ) :
    likelihood n x (embed p m v) = exp (fit p.1.2 p.1.1.2 x m v) :=
  log_product hh hp.1 m v x

theorem finite (hn : 0 < n) (hp : p ∈ domain) (hh : 0 < p.1.2) :
    (∃ q ∈ restrict p, IsMaxOn (likelihood n x) (restrict p) q) ↔ passes p.1.2 x := by
  rw [← exists_iff hn hh hp.1]
  constructor
  · rintro ⟨q,hq,he⟩
    refine ⟨q.1.1.1,q.2,?_⟩
    intro m v
    rw [← exp_le_exp,← product hp hh,← product hp hh,recover hq]
    exact he (embedded _ _ _)
  rintro ⟨m,v,he⟩
  refine ⟨_,embedded p m v,?_⟩
  intro q hq
  change likelihood n x q ≤ likelihood n x (embed p m v)
  rw [← recover hq,product hp hh,product hp hh,exp_le_exp]
  exact he _ _

theorem model (hp : p ∈ domain) : StrongCriterion.Model univ (restrict p) likelihood := by
  refine ⟨isOpen_univ,?_,?_⟩
  · exact (isClosed_eq (by fun_prop) continuous_const).inter
      (isClosed_eq (by fun_prop) continuous_const)
  intro n
  apply continuousOn_finsetProd
  intro i _
  apply GandhSkew.joint.comp (f := fun z : (Fin n → ℝ) × P4 ↦ (z.1 i,z.2)) (by fun_prop)
  intro z hz
  have he : z.2 ∈ restrict p := hz.2.2
  exact ⟨trivial,by rw [← recover he]; exact ⟨hp.1,hp.2⟩⟩

theorem exclusion (hp : p ∈ domain) (hh : 0 < p.1.2) (s : IIDSample P (ν p)) :
    StrongCriterion.Exclusion s likelihood (univ ∩ restrict p) p := by
  obtain ⟨B,hB⟩ := baseline hp s
  obtain ⟨V,_,hV⟩ := large_skew hp s hh hp.1 B
  obtain ⟨M,hM⟩ := large_median hp s hh hp.1 B V
  intro ε hε
  let A : Set P4 := ((Icc (-M) M ×ˢ {p.1.1.2}) ×ˢ {p.1.2}) ×ˢ Icc (-V) V
  let K := A ∩ {q | ε ≤ dist q p}
  have hc : IsCompact K := by
    have ha : IsCompact A :=
      ((isCompact_Icc.prod isCompact_singleton).prod isCompact_singleton).prod isCompact_Icc
    exact ha.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have hs : K ⊆ domain := by
    intro q hq
    have he : q ∈ restrict p := ⟨hq.1.1.1.2,hq.1.1.2⟩
    rw [← recover he]
    exact ⟨hp.1,hp.2⟩
  have hn : p ∉ K := fun h ↦ hε.not_ge ((show ε ≤ dist p p from h.2).trans_eq (dist_self _))
  filter_upwards [hB,hV,hM,compact hp s hc hs hn] with ω hb hv hm hk
  filter_upwards [hb,hv,hm,hk] with n ht hg ha hi q hq he
  have hb : fit p.1.2 p.1.1.2 (StrongCriterion.data s n ω) q.1.1.1 q.2 ≤ n*B →
      likelihood n (StrongCriterion.data s n ω) q <
        likelihood n (StrongCriterion.data s n ω) p := by
    intro hu
    apply lt_of_le_of_lt _ ht
    rw [← recover hq.2,product hp hh,exp_le_exp]
    exact hu
  rcases le_total V |q.2| with h|h
  · exact hb (hg _ _ h)
  rcases le_total M |q.1.1.1| with hu|hu
  · exact hb (ha _ _ hu h)
  exact hi q ⟨⟨⟨⟨abs_le.mp hu,hq.2.1⟩,hq.2.2⟩,abs_le.mp h⟩,he⟩

theorem consistent (hp : p ∈ domain) (s : IIDSample P (ν p))
    (hh : 0 < p.1.2) (m : EstimatorSequence Ω P4)
    (hm : StrongCriterion.Maximizes s likelihood (restrict p) m) :
    Consistent P m.estimate p := by
  rw [← univ_inter (restrict p)] at hm
  exact StrongCriterion.consistent (model hp) ⟨trivial,rfl,rfl⟩ s
    (exclusion hp hh s) m hm

theorem selection (hp : p ∈ domain) (s : IIDSample P (ν p)) (hh : 0 < p.1.2) :
    ∃ m : EstimatorSequence Ω P4,
      (∀ᵐ ω ∂P, ∀ᶠ n in atTop, m.estimate n ω ∈ restrict p ∧
        IsMaxOn (likelihood n (StrongCriterion.data s n ω)) (restrict p) (m.estimate n ω)) ∧
      (∀ᵐ ω ∂P, Tendsto (fun n ↦ m.estimate n ω) atTop (𝓝 p)) ∧
      StrongCriterion.Maximizes s likelihood (restrict p) m ∧ Consistent P m.estimate p := by
  simpa only [univ_inter] using StrongCriterion.selection (model hp)
    (p := p) ⟨trivial,rfl,rfl⟩ s (exclusion hp hh s)

end
end Asymptotics.GandhLocationSkew
end
