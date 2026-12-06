module

public import Asymptotics.Families.DiscreteNormalAtoms
public import Asymptotics.Lattice.TwoPoint
import all Asymptotics.Lattice.Cells
import all Asymptotics.Families.DiscreteNormal

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped unitInterval
open UnivariateML.Discrete4DNorm UnivariateML.SkewLSGaussian
open UnivariateML.JoinsDNorm UnivariateML.Discrete3DNorm

namespace Asymptotics.DiscreteNormal

/-- With the latent mean held exactly at the shared cell boundary, the
two cell probabilities agree for every positive inverse scale. -/
theorem heldBoundary_pair_mass (j : ℤ) {B : ℝ} (hB : 0<B) :
    let m := (j:ℝ)+1
    (law (m*B,B)).real {j} = Φ B - 1/2 ∧
      (law (m*B,B)).real {j+1} = Φ B - 1/2 := by
  intro m
  rw [law_cell_cdf hB,law_cell_cdf hB]
  unfold cell
  have h₁ : ((j:ℝ)+1-m)*B=0 := by dsimp [m]; ring
  have h₂ : ((j:ℝ)-m)*B = -B := by dsimp [m]; ring
  have h₃ : (((j+1:ℤ):ℝ)+1-m)*B=B := by push_cast; dsimp [m]; ring
  have h₄ : (((j+1:ℤ):ℝ)-m)*B=0 := by push_cast; dsimp [m]; ring
  rw [h₁,h₂,h₃,h₄,cdf_zero,cdf_reflect]
  constructor <;> ring

/-- A held integer mean has the genuine one-dimensional half/half leakage
chart. Neither the location nor the pair weight is changed. -/
theorem heldBoundary_pair_chart (j : ℤ) :
    let m := (j:ℝ)+1
    ∃ ε>0, ∀ l ∈ Ioo 0 ε, ∃ B>0,
      (law (m*B,B)).real {j} = (1-l)/2 ∧
      (law (m*B,B)).real {j+1} = (1-l)/2 := by
  intro m
  let f : ℝ → ℝ := fun B ↦ 2*Φ B-1
  have h1 : f 1<1 := by dsimp [f]; linarith [cdf_lt_one 1]
  refine ⟨1-f 1,sub_pos.mpr h1,?_⟩
  intro l hl
  have ht : Tendsto f atTop (𝓝 1) := by convert (cdf_atTop.const_mul (2:ℝ)).sub_const 1 using 1 <;> norm_num [f]
  obtain ⟨T,hT,hfT⟩ := ((eventually_gt_atTop (1:ℝ)).and
    (ht.eventually (Ioi_mem_nhds (show 1-l<1 by linarith [hl.1])))).exists
  have hc : Continuous f := (cdf_continuous.const_mul 2).sub continuous_const
  obtain ⟨B,hB,he⟩ := intermediate_value_Icc hT.le hc.continuousOn
    (show 1-l ∈ Icc (f 1) (f T) from ⟨by linarith [hl.2],hfT.le⟩)
  have hpos : 0<B := zero_lt_one.trans_le hB.1
  obtain ⟨ha,hb⟩ := heldBoundary_pair_mass j hpos
  refine ⟨B,hpos,?_ ,?_⟩
  · rw [ha]
    dsimp [f] at he
    linarith
  · rw [hb]
    dsimp [f] at he
    linarith

/-- The actual held-mean weak closure contains the half/half adjacent
pair, not all two-point mixture weights. -/
theorem heldBoundary_pair_closure (j : ℤ) :
    let m := (j:ℝ)+1
    Lattice.pairLaw j (j+1) (⟨1/2,by norm_num,by norm_num⟩:I) ∈
      closure {q : ProbabilityMeasure ℤ | ∃ B, ∃ hB : 0<B,
        q = ⟨law (m*B,B),law_probability ⟨mem_univ _,hB⟩⟩} := by
  intro m
  let p : I := ⟨1/2,by norm_num,by norm_num⟩
  let C : Set (ProbabilityMeasure ℤ) := {q | ∃ B, ∃ hB : 0<B,
    q = ⟨law (m*B,B),law_probability ⟨mem_univ _,hB⟩⟩}
  let q (B : ℝ) : ProbabilityMeasure ℤ := if hB : 0<B then
    ⟨law (m*B,B),law_probability ⟨mem_univ _,hB⟩⟩ else Lattice.pairLaw j (j+1) p
  change Lattice.pairLaw j (j+1) p ∈ closure C
  apply Lattice.pair_mem_closure_of_mass_limits (l := atTop) C j (j+1) (by omega) p q
  · filter_upwards [eventually_gt_atTop (0:ℝ)] with B hB
    exact ⟨B,hB,by simp [q,hB]; rfl⟩
  · have ht : Tendsto (fun B : ℝ ↦ Φ B-1/2) atTop (𝓝 (1-(p:ℝ))) := by
      convert cdf_atTop.sub_const (1/2:ℝ) using 1 <;> norm_num [p]
    apply ht.congr'
    filter_upwards [eventually_gt_atTop (0:ℝ)] with B hB
    rw [show q B = ⟨law (m*B,B),law_probability ⟨mem_univ _,hB⟩⟩ by simp [q,hB]; rfl]
    exact (heldBoundary_pair_mass j hB).1.symm
  · have ht : Tendsto (fun B : ℝ ↦ Φ B-1/2) atTop (𝓝 (p:ℝ)) := by
      convert cdf_atTop.sub_const (1/2:ℝ) using 1 <;> norm_num [p]
    apply ht.congr'
    filter_upwards [eventually_gt_atTop (0:ℝ)] with B hB
    rw [show q B = ⟨law (m*B,B),law_probability ⟨mem_univ _,hB⟩⟩ by simp [q,hB]; rfl]
    exact (heldBoundary_pair_mass j hB).2.symm

/-- In the held-boundary closure, both cell masses are equal. Thus any
other law is strictly worse on every nonempty adjacent-pair sample. -/
theorem heldBoundary_pair_argmax (j : ℤ) {n : ℕ} (hn : 0<n)
    (x : Fin n → ℤ) (hx : ∀ i, x i=j ∨ x i=j+1) :
    let m := (j:ℝ)+1
    let p : I := ⟨1/2,by norm_num,by norm_num⟩
    let C := closure {q : ProbabilityMeasure ℤ | ∃ B, ∃ hB : 0<B,
      q = ⟨law (m*B,B),law_probability ⟨mem_univ _,hB⟩⟩}
    ∀ q∈C, IsMaxOn (Lattice.massLikelihood x) C q ↔ q = Lattice.pairLaw j (j+1) p := by
  intro m p C
  let μ := Lattice.pairLaw j (j+1) p
  have hμ : μ∈C := heldBoundary_pair_closure j
  have hne : j≠j+1 := by omega
  have hcont (a : ℤ) : Continuous (fun q : ProbabilityMeasure ℤ ↦ (q : Measure ℤ).real {a}) := by
    apply continuous_iff_continuousAt.mpr
    intro q
    exact NNReal.continuous_coe.continuousAt.tendsto.comp
      (ProbabilityMeasure.tendsto_measure_of_isClopen_of_tendsto (μ := q) tendsto_id
        (⟨isClosed_singleton,isOpen_discrete _⟩ : IsClopen ({a}:Set ℤ)))
  have heq (q : ProbabilityMeasure ℤ) (hq : q∈C) :
      (q : Measure ℤ).real {j} = (q : Measure ℤ).real {j+1} := by
    have hc : IsClosed {q : ProbabilityMeasure ℤ | (q : Measure ℤ).real {j} = (q : Measure ℤ).real {j+1}} :=
      isClosed_eq (hcont j) (hcont (j+1))
    apply closure_minimal ?_ hc hq
    rintro q ⟨B,hB,rfl⟩
    exact (heldBoundary_pair_mass j hB).1.trans (heldBoundary_pair_mass j hB).2.symm
  have hle (q : ProbabilityMeasure ℤ) (hq : q∈C) : (q : Measure ℤ).real {j} ≤ 1/2 := by
    have hs := measureReal_le_one (μ := (q : Measure ℤ)) (s := ({j}:Set ℤ)∪{j+1})
    rw [measureReal_union (by simpa using hne : Disjoint ({j}:Set ℤ) {j+1}) (measurableSet_singleton _),← heq q hq] at hs
    linarith
  have hlt (q : ProbabilityMeasure ℤ) (hq : q∈C) (hneq : q≠μ) :
      (q : Measure ℤ).real {j}<1/2 := by
    refine lt_of_le_of_ne (hle q hq) ?_
    intro h
    apply hneq
    let F : Finset ℤ := {j,j+1}
    have hF : (μ : Measure ℤ).real F=1 := by
      rw [← sum_measureReal_singleton]
      change ∑ k∈F, (Lattice.pairLaw j (j+1) p : Measure ℤ).real {k}=1
      rw [show F={j,j+1} from rfl,Finset.sum_insert (by simp [hne]),Finset.sum_singleton,
        Lattice.pairLaw_mass_a j (j+1) hne,Lattice.pairLaw_mass_b j (j+1) hne]
      ring
    apply (Lattice.finite_support_identifies_law μ q F hF ?_).symm
    intro k hk
    have hk' : k=j ∨ k=j+1 := by simpa [F] using hk
    rcases hk' with hk'|hk'
    · rw [hk',h,Lattice.pairLaw_mass_a j (j+1) hne]
      norm_num [p]
    · rw [hk',← heq q hq,h,Lattice.pairLaw_mass_b j (j+1) hne]
  have hstrict (q : ProbabilityMeasure ℤ) (hq : q∈C) (hneq : q≠μ) :
      Lattice.massLikelihood x q < Lattice.massLikelihood x μ := by
    unfold Lattice.massLikelihood
    have hμpos (i : Fin n) : 0 < (μ : Measure ℤ).real {x i} := by
      rcases hx i with hi|hi
      · rw [hi,Lattice.pairLaw_mass_a j (j+1) hne]; norm_num [p]
      · rw [hi,Lattice.pairLaw_mass_b j (j+1) hne]; norm_num [p]
    by_cases hqpos : ∀ i : Fin n, 0<(q:Measure ℤ).real {x i}
    · apply Finset.prod_lt_prod_of_nonempty₀ (fun i _ ↦ hqpos i)
      · intro i _
        rcases hx i with hi|hi
        · rw [hi,Lattice.pairLaw_mass_a j (j+1) hne]
          change (q : Measure ℤ).real {j}<1-1/2
          linarith [hlt q hq hneq]
        · rw [hi,Lattice.pairLaw_mass_b j (j+1) hne,← heq q hq]
          exact hlt q hq hneq
      · exact ⟨⟨0,hn⟩,Finset.mem_univ _⟩
    · push Not at hqpos
      obtain ⟨i,hi⟩ := hqpos
      rw [Finset.prod_eq_zero (Finset.mem_univ i) (le_antisymm hi measureReal_nonneg)]
      exact Finset.prod_pos fun i _ ↦ hμpos i
  intro q hq
  constructor
  · intro h
    by_contra hneq
    exact (hstrict q hq hneq).not_ge (h hμ)
  · rintro rfl q hq
    by_cases h : q=μ
    · change Lattice.massLikelihood x q≤Lattice.massLikelihood x μ
      rw [h]
    · exact (hstrict q hq h).le

end Asymptotics.DiscreteNormal
end
