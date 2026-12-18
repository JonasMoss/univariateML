module

public import Asymptotics.Families.GB2EdgeMomentChart
public import Asymptotics.Families.GB2EdgeSection

set_option linter.style.header false

/-! # Null probability of three moment constraints

Separate the first three centered arrivals. With the fourth fixed, the
entire tail contribution is determined by the remaining spacings. The
three free marks would have to belong to the projection of a smooth
two-parameter graph.

## Deviations

The null event is stated for any fixed measurable parameter rule. This
avoids a measurability assumption about an existential projection. The
rule is allowed to use every observation on the path.
-/

@[expose] public section
open Set Real Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Edge
noncomputable section

variable {x : Path} {z : ℝ} {y : MarkVec} {p : Parameters}

private theorem split_moment (f : ℝ → ℝ)
    (hs : Summable (fun i ↦ f (v (tailMarks x) (p.1 - z * p.2) p.2 i))) :
    (∑' i, f (v (marks (splice x z y)) p.1 p.2 i)) =
      f (exp p.1) + (f (weights p y).1 + f (weights p y).2.1 + f (weights p y).2.2) +
        ∑' i, f (v (tailMarks x) (p.1 - z * p.2) p.2 i) := by
  let E := marks (splice x z y)
  have he (i : ℕ) : v E p.1 p.2 (i+4) = v (tailMarks x) (p.1-z * p.2) p.2 i := by
    unfold v E
    rw [splice_tail]
    congr 1
    ring
  have hsum : Summable (fun i ↦ f (v E p.1 p.2 i)) := by
    rw [← summable_nat_add_iff 4]
    simpa only [he] using hs
  rw [← hsum.sum_add_tsum_nat_add 4]
  simp only [he,Finset.sum_range_succ,Finset.sum_range_zero,zero_add]
  obtain ⟨h₁,h₂,h₃⟩ := splice_three x z y
  simp only [v,E,h₁,h₂,h₃,sub_self,zero_mul,sub_zero,weights]
  ring

theorem section_chart (h : Arrival (marks x)) {c : ℝ}
    (hm : Matches (marks (splice x z y)) c p) :
    (p,y) ∈ chartSet moments (targets (tailMarks x) c z) := by
  obtain ⟨ht,h₁,h₂,hv,hv₂,hl⟩ := hm
  obtain ⟨e₁,e₂,e₃⟩ := splice_three x z y
  have h12 : y.1 < y.2.1 := by linarith only [h₁,e₁,e₂]
  have h23 : y.2.1 < y.2.2 := by linarith only [h₂,e₂,e₃]
  refine ⟨ht,h12,h23,?_⟩
  have htail := tail_arrival h
  have s₁ := split_moment (x := x) (z := z) (y := y) (p := p) (fun r ↦ r)
    (v_summable htail _ ht)
  have s₂ := split_moment (x := x) (z := z) (y := y) (p := p) (fun r ↦ r ^ 2)
    (v_sq_summable htail _ ht)
  have s₃ := split_moment (x := x) (z := z) (y := y) (p := p) (fun r ↦ r * log r)
    (v_log_summable htail _ ht)
  rw [s₁] at hv
  rw [s₂] at hv₂
  rw [s₃, log_exp] at hl
  simp only [targets,moments,Prod.mk.injEq]
  exact ⟨by linarith only [hv],by linarith only [hv₂],by linarith only [hl]⟩

/-- A pair of parameters chosen measurably from the whole spacing path
cannot satisfy the three score constraints with positive probability. -/
theorem ae_no_matches (c : ℝ) {a : Path → Parameters} (ha : Measurable a) :
    ∀ᵐ x ∂stdExpSpace, ¬ Matches (marks x) c (a x) := by
  apply ae_of_sections (measurable_matches c ha).compl
  filter_upwards [arrival_ae] with x hx z
  rw [ae_iff]
  apply measure_mono_null _ (targets_null (tail_arrival hx) c z)
  intro y hy
  exact ⟨(a (splice x z y), y), section_chart hx (not_not.mp hy),rfl⟩

end
end Asymptotics.GB2Edge
end
