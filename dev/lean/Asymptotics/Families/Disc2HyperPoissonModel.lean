module

public import Asymptotics.Families.Disc2HyperPoissonZero
public import Asymptotics.Families.Disc2BNBinomPoissonFit
public import Asymptotics.Families.Disc2NegHyperShift
public import Asymptotics.Families.BinomialPoissonRecovery
import all Asymptotics.Families.HypergeometricCells
import all Asymptotics.Families.PoissonCornerCellConsistency
import Mathlib.Tactic

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal unitInterval
namespace Asymptotics.Disc2HyperPoissonModel
open UnivariateML.Hypergeometric (mass Compatible)
open HypergeometricCells (law law_mass mass_pos_iff)

abbrev Label := ℝ×ℝ×ℝ
noncomputable def truth (μ : ℝ≥0) : ProbabilityMeasure ℕ := ⟨poissonMeasure μ,inferInstance⟩

/-- Chart carries the first ratio and both reciprocal margins. Degenerate
labels are allowed in the model and removed by finite-cell consistency. -/
def Represents (z : Label) (Q : ProbabilityMeasure ℕ) : Prop :=
  (∃ μ : ℝ≥0,z=((μ:ℝ),0,0) ∧ Q=truth μ) ∨
  (∃ d : ℕ,∃ p : I,z=((d:ℝ)*(p:ℝ)/(1-(p:ℝ)),(d:ℝ)⁻¹,0) ∧ Q.val=binomial d p) ∨
  (∃ N : ℕ,∃ K d : Fin (N+1),z=((K:ℝ)*d/((N:ℝ)-K-d+1),(K:ℝ)⁻¹,(d:ℝ)⁻¹) ∧ Q=law N K d)

def model : Set (ProbabilityMeasure ℕ) := {Q | ∃ z,Represents z Q}

def good (Q : ProbabilityMeasure ℕ) : Prop := ∀ j≤2,0<(Q:Measure ℕ).real {j}

theorem truth_good {μ : ℝ≥0} (hμ : 0<μ) : good (truth μ) := by
  intro j _
  change 0<(poissonMeasure μ).real {j}
  rw [poissonMeasure_real_singleton]
  positivity

theorem binomial_cells {d : ℕ} (p : I) (h : ∀ j≤2,0<(binomial d p).real {j}) :
    2≤d ∧ (p:ℝ)∈Ioo 0 1 := by
  have hd : 2≤d := by
    by_contra! H
    have := h 2 le_rfl
    rw [binomial_real_singleton,Nat.choose_eq_zero_of_lt H] at this
    simp at this
  have hp : 0<(p:ℝ) := by
    by_contra! H
    have he : (p:ℝ)=0 := le_antisymm H p.2.1
    have := h 1 (by omega)
    simp [binomial_real_singleton,he] at this
  have hp' : (p:ℝ)<1 := by
    by_contra! H
    have he : (p:ℝ)=1 := le_antisymm p.2.2 H
    have := h 0 (by omega)
    simp [binomial_real_singleton,he,show d≠0 by omega] at this
  exact ⟨hd,hp,hp'⟩

theorem binomial_ratios {d : ℕ} (hd : 2≤d) (p : I) (hp : (p:ℝ)∈Ioo 0 1) :
    (binomial d p).real {1}/(binomial d p).real {0}=(d:ℝ)*(p:ℝ)/(1-(p:ℝ)) ∧
    2*(binomial d p).real {2}/(binomial d p).real {1}=
      HyperLargePopulationChart.poissonStep ((d:ℝ)*(p:ℝ)/(1-(p:ℝ))) (d:ℝ)⁻¹ 0 1 := by
  have hd0 : (0:ℝ)<d := by exact_mod_cast (show 0<d by omega)
  have hq : 0<1-(p:ℝ) := sub_pos.mpr hp.2
  have hpow : (1-(p:ℝ))^d=(1-(p:ℝ))^(d-1)*(1-(p:ℝ)) := by
    conv_lhs => rw [show d=d-1+1 by omega,pow_succ]
  have hpow' : (1-(p:ℝ))^(d-1)=(1-(p:ℝ))^(d-2)*(1-(p:ℝ)) := by
    conv_lhs => rw [show d-1=d-2+1 by omega,pow_succ]
  constructor
  · simp only [binomial_real_singleton,Nat.choose_one_right,Nat.choose_zero_right,Nat.cast_one,
      Nat.sub_zero,pow_one,pow_zero,mul_one,one_mul]
    rw [hpow]
    field_simp
  · have hR := BinomialCells.binomial_mass_relation d (show 0<d by omega) p
    have h0 : 0<(binomial d p).real {0} := by simp [binomial_real_singleton]; positivity [hp.1,hq,hd0]
    have h1 : 0<(binomial d p).real {1} := by simp [binomial_real_singleton]; positivity [hp.1,hq,hd0]
    have e : (binomial d p).real {1}/(binomial d p).real {0}=(d:ℝ)*(p:ℝ)/(1-(p:ℝ)) := by
      simp only [binomial_real_singleton,Nat.choose_one_right,Nat.choose_zero_right,Nat.cast_one,
        Nat.sub_zero,pow_one,pow_zero,mul_one,one_mul]
      rw [hpow]
      field_simp
    unfold HyperLargePopulationChart.poissonStep
    norm_num
    rw [← e]
    field_simp [hd0.ne',h0.ne',h1.ne']
    linear_combination hR

theorem good_chart {z : Label} {Q : ProbabilityMeasure ℕ} (h : Represents z Q) (hg : good Q) :
    0<z.1 ∧ z.2.1∈Icc 0 1 ∧ z.2.2∈Icc 0 1 ∧
      (Q:Measure ℕ).real {1}/(Q:Measure ℕ).real {0}=z.1 ∧
      2*(Q:Measure ℕ).real {2}/(Q:Measure ℕ).real {1}=
        HyperLargePopulationChart.poissonStep z.1 z.2.1 z.2.2 1 := by
  rcases h with ⟨μ,rfl,rfl⟩|⟨d,p,rfl,hQ⟩|⟨N,K,d,rfl,rfl⟩
  · have hμ : 0<(μ:ℝ) := by
      have H := hg 1 (by omega)
      change 0<(poissonMeasure μ).real {1} at H
      rw [poissonMeasure_real_singleton] at H
      by_contra! h
      have he : (μ:ℝ)=0 := le_antisymm h μ.2
      simp [he] at H
    refine ⟨hμ,by simp,by simp,?_,?_⟩
    · change (poissonMeasure μ).real {1}/(poissonMeasure μ).real {0}=_
      simp [poissonMeasure_real_singleton]
    · change 2*(poissonMeasure μ).real {2}/(poissonMeasure μ).real {1}=_
      simp [poissonMeasure_real_singleton,HyperLargePopulationChart.poissonStep]
      field_simp [hμ.ne',exp_ne_zero]
  · change (Q:Measure ℕ)=binomial d p at hQ
    simp_rw [good,hQ] at hg
    obtain ⟨hd,hp⟩ := binomial_cells p hg
    have hd0 : (1:ℝ)≤d := by exact_mod_cast (show 1≤d by omega)
    refine ⟨by have hp0 := hp.1; have hq := sub_pos.mpr hp.2; positivity,⟨by positivity,inv_le_one_of_one_le₀ hd0⟩,by simp,?_⟩
    rw [hQ]
    exact binomial_ratios hd p hp
  · simp_rw [good,law_mass] at hg
    have h0 := (mass_pos_iff _ _ _ _).mp (hg 0 (by omega))
    have h2 := (mass_pos_iff _ _ _ _).mp (hg 2 le_rfl)
    unfold Compatible at h0 h2
    have hgap : K.val+d.val≤N := by omega
    have hKr : (1:ℝ)≤K := by exact_mod_cast (show 1≤K.val by omega)
    have hdr : (1:ℝ)≤d := by exact_mod_cast (show 1≤d.val by omega)
    have hgap' : (K:ℝ)+d≤N := by exact_mod_cast hgap
    have hA : 0<(N:ℝ)-K-d+1 := by linarith
    refine ⟨by positivity,⟨by positivity,inv_le_one_of_one_le₀ hKr⟩,
      ⟨by positivity,inv_le_one_of_one_le₀ hdr⟩,?_,?_⟩
    · simp_rw [law_mass]
      have H := HyperLargePopulationChart.poissonStep_actual hgap (show 0<d.val by omega) (show 0<K.val by omega)
      simpa [HyperLargePopulationChart.poissonStep] using H
    · simp_rw [law_mass]
      have H := HyperLargePopulationChart.poissonStep_actual hgap (show 1<d.val by omega) (show 1<K.val by omega)
      convert H using 1 <;> norm_num <;> ring


variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem competitive_of_mle (μ : ℝ≥0) (s : IIDSample P (poissonMeasure μ))
    (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      model (fit n w)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {w | (∏ i∈Finset.range n,(fit n w:Measure ℕ).real {s.obs i w}) <
      ∏ i∈Finset.range n,(poissonMeasure μ).real {s.obs i w}}) atTop (𝓝 0) := by
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hfit
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
  intro w hw h
  have hm : truth μ∈model := ⟨((μ:ℝ),0,0),Or.inl ⟨μ,rfl,rfl⟩⟩
  have H : (∏ i : Fin n,(truth μ:Measure ℕ).real {s.obs i w})≤
      ∏ i : Fin n,(fit n w:Measure ℕ).real {s.obs i w} := h hm
  rw [Fin.prod_univ_eq_prod_range (fun i : ℕ ↦ (fit n w:Measure ℕ).real {s.obs i w}),
    Fin.prod_univ_eq_prod_range (fun i : ℕ ↦ (truth μ:Measure ℕ).real {s.obs i w})] at H
  exact (not_lt_of_ge H) hw

theorem good_event {μ : ℝ≥0} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ))
    (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (hfit : Tendsto (fun n ↦ P {w | (∏ i∈Finset.range n,(fit n w:Measure ℕ).real {s.obs i w}) <
        ∏ i∈Finset.range n,(poissonMeasure μ).real {s.obs i w}}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {w | ¬good (fit n w)}) atTop (𝓝 0) := by
  let f (n : ℕ) (w : Ω) (k : ℕ) := (fit n w:Measure ℕ).real {k}
  have hnorm (n : ℕ) (w : Ω) : (∀ k,0≤f n w k) ∧ HasSum (f n w) 1 :=
    ⟨fun _ ↦ measureReal_nonneg,Disc2NegHyperShift.cells_sum _⟩
  have hcell k := PoissonCornerCellConsistency.cell_consistent μ hμ s f hnorm hfit k
  have hp (k : ℕ) : 0<(poissonMeasure μ).real {k} := by rw [poissonMeasure_real_singleton]; positivity
  have H (k : ℕ) := (tendstoInMeasure_iff_norm.mp (hcell k)) _ (hp k)
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using ((H 0).add (H 1)).add (H 2))
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ ?_)
  refine (measure_mono (t:=({w | (poissonMeasure μ).real {0}≤‖f n w 0-(poissonMeasure μ).real {0}‖} ∪
    {w | (poissonMeasure μ).real {1}≤‖f n w 1-(poissonMeasure μ).real {1}‖}) ∪
    {w | (poissonMeasure μ).real {2}≤‖f n w 2-(poissonMeasure μ).real {2}‖}) ?_).trans
    ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _))
  intro w hw
  by_contra hh
  simp only [mem_union,mem_setOf_eq,not_or,not_le,Real.norm_eq_abs] at hh
  apply hw
  intro j hj
  have hcases : j=0 ∨ j=1 ∨ j=2 := by omega
  rcases hcases with rfl|rfl|rfl
  · exact by linarith [(abs_lt.mp hh.1.1).1]
  · exact by linarith [(abs_lt.mp hh.1.2).1]
  · exact by linarith [(abs_lt.mp hh.2).1]

theorem consistent {μ : ℝ≥0} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ))
    (fit : ℕ→Ω→ProbabilityMeasure ℕ) (z : ℕ→Ω→Label)
    (hz : ∀ n w,Represents (z n w) (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      model (fit n w)}) atTop (𝓝 0)) :
    Consistent P (fun n w ↦ ((z n w).1,(z n w).2.1+(z n w).2.2)) ((μ:ℝ),0) := by
  classical
  have hcomp := competitive_of_mle μ s fit hfit
  have hg := good_event hμ s fit hcomp
  let Q n w := if good (fit n w) then fit n w else truth μ
  let q n w : Label := if good (fit n w) then z n w else ((μ:ℝ),0,0)
  have hQ n w : Represents (q n w) (Q n w) ∧ good (Q n w) := by
    by_cases H : good (fit n w)
    · simpa [q,Q,H] using And.intro (hz n w) H
    · simp [q,Q,H,truth_good hμ,Represents]
  let f (n : ℕ) (w : Ω) (k : ℕ) := (Q n w:Measure ℕ).real {k}
  have hnorm (n : ℕ) (w : Ω) : (∀ k,0≤f n w k) ∧ HasSum (f n w) 1 :=
    ⟨fun _ ↦ measureReal_nonneg,Disc2NegHyperShift.cells_sum _⟩
  have hcomp' : Tendsto (fun n ↦ P {w | (∏ i∈Finset.range n,f n w (s.obs i w)) <
      ∏ i∈Finset.range n,(poissonMeasure μ).real {s.obs i w}}) atTop (𝓝 0) := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hcomp
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro w hw
    by_cases H : good (fit n w)
    · simpa [f,Q,H] using hw
    · exfalso
      change (∏ i∈Finset.range n,f n w (s.obs i w)) < _ at hw
      have he (k : ℕ) : f n w k=(poissonMeasure μ).real {k} := by unfold f Q; rw [if_neg H]; rfl
      simp_rw [he] at hw
      exact (lt_irrefl _ hw)
  have hchart n w := good_chart (hQ n w).1 (hQ n w).2
  obtain ⟨hM,hc⟩ := PoissonCornerCellConsistency.hyper_chart_consistent μ hμ s f hnorm hcomp'
    (fun n w ↦ (q n w).1) (fun n w ↦ (q n w).2.1) (fun n w ↦ (q n w).2.2) hchart
  have H := PoissonCornerCellConsistency.pair_consistent hM hc
  rw [Consistent,tendstoInMeasure_iff_norm] at H ⊢
  intro ε hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using (H ε hε).add hg) (Eventually.of_forall fun _ ↦ bot_le)
    (Eventually.of_forall fun n ↦ ?_)
  refine (measure_mono (t:={w | ε≤‖((q n w).1,(q n w).2.1+(q n w).2.2)-((μ:ℝ),0)‖} ∪
    {w | ¬good (fit n w)}) ?_).trans (measure_union_le _ _)
  intro w hw
  by_cases hh : good (fit n w)
  · exact Or.inl (by simpa [q,hh] using hw)
  · exact Or.inr hh

#print axioms consistent
#print axioms good_chart
end Asymptotics.Disc2HyperPoissonModel
end
