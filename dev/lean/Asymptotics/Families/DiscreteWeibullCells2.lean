module

public import Asymptotics.Families.DiscreteWeibullAtoms
public import Asymptotics.Lattice.TwoPoint
import all Asymptotics.Lattice.Leakage
import all Asymptotics.Lattice.Cells
import all UnivariateML.Family.DiscreteWeibull

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open UnivariateML.DiscreteWeibull
open scoped unitInterval

namespace Asymptotics.DiscreteWeibullAtoms

/-- Holding the survival probability fixes the zero mass exactly. Every
small positive leakage is obtained by varying the shape alone; the
leakage comes entirely from the one cell of the limiting pair. -/
theorem heldProbability_pair_chart (a : ℝ) :
    ∃ ε > 0, ∀ l ∈ Ioo 0 ε, ∃ β, ∃ hp : (a,β) ∈ domain,
      (law (a,β) hp : Measure ℕ).real {0} = 1-Real.exp (-Real.exp a) ∧
      (law (a,β) hp : Measure ℕ).real {1} = Real.exp (-Real.exp a)-l ∧
      (Lattice.leakage (law (a,β) hp : Measure ℕ) ({0,1}:Set ℕ) : ℝ) = l := by
  let q := Real.exp (-Real.exp a)
  have hq : 0 < q := Real.exp_pos _
  have hq1 : q < 1 := Real.exp_lt_one_iff.mpr (neg_lt_zero.mpr (Real.exp_pos _))
  refine ⟨q,hq,?_⟩
  intro l hl
  have hl1 : l < 1 := hl.2.trans hq1
  have hll : 0 < -Real.log l := neg_pos.mpr (Real.log_neg hl.1 hl1)
  have ha : a < Real.log (-Real.log l) := by
    apply (Real.exp_lt_exp).mp
    rw [Real.exp_log hll]
    have h := Real.log_lt_log hl.1 hl.2
    change Real.log l < Real.log (Real.exp (-Real.exp a)) at h
    rw [Real.log_exp] at h
    linarith
  let β := (Real.log (-Real.log l)-a)/Real.log 2
  have h2 : 0 < Real.log 2 := Real.log_pos (by norm_num)
  have hβ : 0 < β := div_pos (sub_pos.mpr ha) h2
  have hp : (a,β) ∈ domain := ⟨mem_univ _,hβ⟩
  have he : a+β*Real.log 2 = Real.log (-Real.log l) := by
    dsimp [β]
    field_simp
    ring
  have h0 : (law (a,β) hp : Measure ℕ).real {0} = 1-q := by
    rw [law_mass]
    norm_num [mass,survival,endpoint,q]
  have h1 : (law (a,β) hp : Measure ℕ).real {1} = q-l := by
    rw [law_mass]
    have hh : Real.exp (-Real.exp (a+β*Real.log 2)) = l := by
      rw [he,Real.exp_log hll,neg_neg,Real.exp_log hl.1]
    norm_num [mass,survival,endpoint,q,hh]
  refine ⟨β,hp,h0,h1,?_⟩
  let μ : Measure ℕ := law (a,β) hp
  change μ.real ({0,1}:Set ℕ)ᶜ = l
  rw [probReal_compl_eq_one_sub (by simp),show ({0,1}:Set ℕ) = {0} ∪ {1} by ext x; simp [or_comm],
    measureReal_union (by simp) (measurableSet_singleton _)]
  change 1-((law (a,β) hp : Measure ℕ).real {0}+(law (a,β) hp : Measure ℕ).real {1}) = l
  rw [h0,h1]
  ring

/-- The fixed-weight Bernoulli belongs to the closure of the held-q
family. The held coefficient is not varied in the approximation. -/
theorem heldProbability_pair_closure (a : ℝ) :
    Lattice.pairLaw (0:ℕ) 1 ⟨Real.exp (-Real.exp a),
      ⟨(Real.exp_pos _).le,(Real.exp_lt_one_iff.mpr (neg_lt_zero.mpr (Real.exp_pos _))).le⟩⟩ ∈
      closure {ν : ProbabilityMeasure ℕ | ∃ β, ∃ hp : (a,β) ∈ domain, ν = law (a,β) hp} := by
  let q : I := ⟨Real.exp (-Real.exp a),⟨(Real.exp_pos _).le,
    (Real.exp_lt_one_iff.mpr (neg_lt_zero.mpr (Real.exp_pos _))).le⟩⟩
  let μ (β : ℝ) : ProbabilityMeasure ℕ := if h : 0 < β then law (a,β) ⟨mem_univ _,h⟩
    else Lattice.pairLaw 0 1 q
  let C := {ν : ProbabilityMeasure ℕ | ∃ β, ∃ hp : (a,β) ∈ domain, ν = law (a,β) hp}
  change Lattice.pairLaw 0 1 q ∈ closure C
  apply Lattice.pair_mem_closure_of_mass_limits (l := atTop) C 0 1 (by norm_num) q μ
  · filter_upwards [eventually_gt_atTop (0:ℝ)] with β hβ
    exact ⟨β,⟨mem_univ _,hβ⟩,dif_pos hβ⟩
  · have h : Tendsto (fun β ↦ mass 0 (a,β)) atTop (𝓝 (1-(q:ℝ))) := by
      simpa [q] using UnivariateML.HeldSweepDWeibull.held_probability_shape_top a 0
    apply h.congr'
    filter_upwards [eventually_gt_atTop (0:ℝ)] with β hb
    have hd : (a,β) ∈ domain := ⟨mem_univ _,hb⟩
    rw [show μ β = law (a,β) hd by simp [μ,hb]]
    exact (law_mass _ hd _).symm
  · have h : Tendsto (fun β ↦ mass 1 (a,β)) atTop (𝓝 (q:ℝ)) := by
      simpa [q] using UnivariateML.HeldSweepDWeibull.held_probability_shape_top a 1
    apply h.congr'
    filter_upwards [eventually_gt_atTop (0:ℝ)] with β hb
    have hd : (a,β) ∈ domain := ⟨mem_univ _,hb⟩
    rw [show μ β = law (a,β) hd by simp [μ,hb]]
    exact (law_mass _ hd _).symm

/-- Closure fitting of the held survival probability on a binary sample.
The fixed zero mass precludes optimizing the pair's mixture weight. -/
theorem heldProbability_pair_argmax (a : ℝ) {n : ℕ} (x : Fin n → ℕ)
    (hx : ∀ i, x i = 0 ∨ x i = 1) (h1 : ∃ i, x i = 1) :
    let q : I := ⟨Real.exp (-Real.exp a),
      ⟨(Real.exp_pos _).le,(Real.exp_lt_one_iff.mpr (neg_lt_zero.mpr (Real.exp_pos _))).le⟩⟩
    let C := closure {ν : ProbabilityMeasure ℕ | ∃ β, ∃ hp : (a,β) ∈ domain, ν = law (a,β) hp}
    ∀ ν ∈ C, IsMaxOn (Lattice.massLikelihood x) C ν ↔ ν = Lattice.pairLaw 0 1 q := by
  intro q C
  let μ := Lattice.pairLaw 0 1 q
  have hμ : μ ∈ C := heldProbability_pair_closure a
  have hzero (ν : ProbabilityMeasure ℕ) (hν : ν ∈ C) :
      (ν : Measure ℕ).real {0} = 1-(q:ℝ) := by
    have hcont : Continuous (fun ν : ProbabilityMeasure ℕ ↦ (ν : Measure ℕ).real {0}) := by
      apply continuous_iff_continuousAt.mpr
      intro ν
      exact NNReal.continuous_coe.continuousAt.tendsto.comp
        (ProbabilityMeasure.tendsto_measure_of_isClopen_of_tendsto (μ := ν) tendsto_id
          (⟨isClosed_singleton,isOpen_discrete _⟩ : IsClopen ({0}:Set ℕ)))
    have hclosed : IsClosed {ν : ProbabilityMeasure ℕ | (ν : Measure ℕ).real {0} = 1-(q:ℝ)} :=
      isClosed_eq hcont continuous_const
    apply closure_minimal ?_ hclosed hν
    rintro ν ⟨β,hp,rfl⟩
    change (law (a,β) hp : Measure ℕ).real {0} = 1-(q:ℝ)
    rw [law_mass]
    norm_num [mass,survival,endpoint,q]
  have hmass (ν : ProbabilityMeasure ℕ) (hν : ν ∈ C) :
      (ν : Measure ℕ).real {1} ≤ (q:ℝ) := by
    have hs := measureReal_le_one (μ := (ν : Measure ℕ)) (s := ({0}:Set ℕ) ∪ {1})
    rw [measureReal_union (by simp) (measurableSet_singleton _),hzero ν hν] at hs
    linarith
  have hbound (ν : ProbabilityMeasure ℕ) (hν : ν ∈ C) :
      Lattice.massLikelihood x ν ≤ Lattice.massLikelihood x μ := by
    unfold Lattice.massLikelihood
    apply Finset.prod_le_prod₀ (fun i _ ↦ measureReal_nonneg)
    intro i _
    rcases hx i with hi | hi
    · rw [hi,hzero ν hν,Lattice.pairLaw_mass_a 0 1 (by norm_num)]
    · rw [hi,Lattice.pairLaw_mass_b 0 1 (by norm_num)]
      exact hmass ν hν
  have hstrict (ν : ProbabilityMeasure ℕ) (hν : ν ∈ C) (hne : ν ≠ μ) :
      Lattice.massLikelihood x ν < Lattice.massLikelihood x μ := by
    have hlt : (ν : Measure ℕ).real {1} < (q:ℝ) := by
      refine lt_of_le_of_ne (hmass ν hν) ?_
      intro he
      apply hne
      let F : Finset ℕ := {0,1}
      have hF : (μ : Measure ℕ).real F = 1 := by
        rw [← sum_measureReal_singleton]
        change ∑ k ∈ F, (Lattice.pairLaw 0 1 q : Measure ℕ).real {k} = 1
        rw [show F = {0,1} from rfl,Finset.sum_insert (by simp),Finset.sum_singleton,
          Lattice.pairLaw_mass_a 0 1 (by norm_num),Lattice.pairLaw_mass_b 0 1 (by norm_num)]
        ring
      apply (Lattice.finite_support_identifies_law μ ν F hF ?_).symm
      intro k hk
      have hk' : k=0 ∨ k=1 := by simpa [F] using hk
      rcases hk' with rfl | rfl
      · rw [hzero ν hν,Lattice.pairLaw_mass_a 0 1 (by norm_num)]
      · rw [he,Lattice.pairLaw_mass_b 0 1 (by norm_num)]
    unfold Lattice.massLikelihood
    obtain ⟨i,hi⟩ := h1
    by_cases hpos : ∀ j : Fin n, 0 < (ν : Measure ℕ).real {x j}
    · exact Finset.prod_lt_prod₀ (fun j _ ↦ hpos j) (fun j _ ↦ by
        rcases hx j with hj | hj
        · rw [hj,hzero ν hν,Lattice.pairLaw_mass_a 0 1 (by norm_num)]
        · rw [hj,Lattice.pairLaw_mass_b 0 1 (by norm_num)]
          exact hmass ν hν) ⟨i,Finset.mem_univ _,by rw [hi,Lattice.pairLaw_mass_b 0 1 (by norm_num)]; exact hlt⟩
    · push Not at hpos
      obtain ⟨j,hj⟩ := hpos
      rw [Finset.prod_eq_zero (Finset.mem_univ j) (le_antisymm hj measureReal_nonneg)]
      apply Finset.prod_pos
      intro i _
      rcases hx i with hi | hi
      · rw [hi,Lattice.pairLaw_mass_a 0 1 (by norm_num)]
        exact sub_pos.mpr (Real.exp_lt_one_iff.mpr (neg_lt_zero.mpr (Real.exp_pos _)))
      · rw [hi,Lattice.pairLaw_mass_b 0 1 (by norm_num)]
        exact Real.exp_pos _
  intro ν hν
  constructor
  · intro hm
    by_contra hne
    exact (hstrict ν hν hne).not_ge (hm hμ)
  · intro he
    subst ν
    exact fun ν hν ↦ hbound ν hν

end Asymptotics.DiscreteWeibullAtoms
end
