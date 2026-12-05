module

public import Asymptotics.Families.HyperLargePopulationChart
public import Asymptotics.Families.GrowingSizeCone
public import Asymptotics.Families.NbinomRegular
import all Asymptotics.Families.NbinomRegular
import all Asymptotics.Families.GrowingSizeCone

set_option linter.style.header false
public section
open Real MeasureTheory Set Filter Topology ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.Disc2NegHyperShift
open NegHypergeometricCells
open UnivariateML.NegHypergeometric (mass)

/-- A lower incorrect stopping boundary leaks to the preceding cell.
The coefficient is uniform across all finite populations. -/
theorem lower_shift_leakage {r m n R : ℕ} (hr : 0<r) (hm : r≤m) (hR : r<R) :
    (law r m n hr hm : Measure ℕ).real {R} ≤
      (R:ℝ)*(law r m n hr hm : Measure ℕ).real {R-1} := by
  by_cases hpos : 0<(law r m n hr hm : Measure ℕ).real {R}
  · have hsup := (law_positive_iff r m n hr hm R).mp hpos
    let y := R-1-r
    have hy : y<n := by dsimp [y]; omega
    have he : R-r=y+1 := by dsimp [y]; omega
    have he' : r+y+1=R := by dsimp [y]; omega
    rw [law_mass,law_mass,ite_eq_left (by omega : r≤R),ite_eq_left (by omega : r≤R-1),he]
    change mass r m n (y+1)≤(R:ℝ)*mass r m n y
    have hmass := mass_pos hr hm hy.le
    apply (div_le_iff₀ hmass).mp
    rw [adjacent_mass_ratio hr hm hy]
    have hn : (y:ℝ)<n := by exact_mod_cast hy
    have hm' : (r:ℝ)≤m := by exact_mod_cast hm
    have hden : 0<(m:ℝ)+n-r-y := by linarith
    have h1 : ((n:ℝ)-y)/((m:ℝ)+n-r-y)≤1 := (div_le_one hden).mpr (by linarith)
    have h2 : ((r:ℝ)+y)/((y:ℝ)+1)≤R := by
      apply (div_le_iff₀ (by positivity : 0<(y:ℝ)+1)).mpr
      have hh : (r:ℝ)+y+1=R := by exact_mod_cast he'
      have hmul : 0≤(R:ℝ)*y := by positivity
      nlinarith
    calc
      _ = (((n:ℝ)-y)/((m:ℝ)+n-r-y))*(((r:ℝ)+y)/((y:ℝ)+1)) := by ring
      _ ≤ 1*(R:ℝ) := mul_le_mul h1 h2 (by positivity) zero_le_one
      _ = _ := one_mul _
  · exact (not_lt.mp hpos).trans (by positivity)

/-- Any shifted law supported from R with positive first cell is
uniformly separated in the two cells R-1,R from every finite urn whose
stopping count is wrong. -/
theorem wrong_shift_gap {R : ℕ} (hR : 0<R) (Q : ProbabilityMeasure ℕ)
    (hz : (Q : Measure ℕ).real {R-1}=0) (hp : 0<(Q : Measure ℕ).real {R}) :
    ∃ ε>0, ∀ r m n (hr : 0<r) (hm : r≤m), r≠R →
      ε≤|(law r m n hr hm : Measure ℕ).real {R}-(Q : Measure ℕ).real {R}| ∨
      ε≤|(law r m n hr hm : Measure ℕ).real {R-1}-(Q : Measure ℕ).real {R-1}| := by
  let p := (Q : Measure ℕ).real {R}
  let ε := p/(2*((R:ℝ)+1))
  refine ⟨ε,by positivity,?_⟩
  intro r m n hr hm hne
  by_contra! h
  have hclose : |(law r m n hr hm : Measure ℕ).real {R}-p|<ε := h.1
  have hlow : (law r m n hr hm : Measure ℕ).real {R-1}<ε := by
    simpa [hz,abs_of_nonneg measureReal_nonneg] using h.2
  have he : ε*(2*((R:ℝ)+1))=p := by unfold ε; field_simp
  have hε : 0<ε := by positivity
  rcases lt_or_gt_of_ne hne with hlt|hgt
  · have hl := lower_shift_leakage (n:=n) hr hm hlt
    have hu := mul_le_mul_of_nonneg_left hlow.le (Nat.cast_nonneg (α:=ℝ) R)
    have hh := (abs_lt.mp hclose).1
    nlinarith
  · have hzero : (law r m n hr hm : Measure ℕ).real {R}=0 := by rw [law_mass,ite_eq_right (by omega)]
    rw [hzero,zero_sub,abs_neg,abs_of_pos hp] at h
    nlinarith [h.1]

/-- Complete a leaked total-count law on the offset support by moving
its below-threshold probability to a fixed remote cell. This is a
normalized dominating competitor, not a conditional reweighting. -/
def completeMap (R j t : ℕ) : ℕ := if t<R then j else t-R

noncomputable def completed (R j : ℕ) (Q : ProbabilityMeasure ℕ) : ProbabilityMeasure ℕ :=
  ProbabilityMeasure.map Q (completeMap R j)

theorem complete_dominates (R j y : ℕ) (Q : ProbabilityMeasure ℕ) :
    (Q:Measure ℕ).real {R+y}≤(completed R j Q:Measure ℕ).real {y} := by
  change (Q:Measure ℕ).real {R+y}≤((Q:Measure ℕ).map (completeMap R j)).real {y}
  rw [map_measureReal_apply Measurable.of_discrete (measurableSet_singleton y)]
  apply measureReal_mono _ (measure_ne_top _ _)
  intro t ht
  rw [mem_singleton_iff.mp ht]
  simp [completeMap,show ¬R+y<R by omega]

theorem complete_zero (R j : ℕ) (hj : 0<j) (Q : ProbabilityMeasure ℕ) :
    (completed R j Q:Measure ℕ).real {0}=(Q:Measure ℕ).real {R} := by
  change ((Q:Measure ℕ).map (completeMap R j)).real {0}=_
  rw [map_measureReal_apply Measurable.of_discrete (measurableSet_singleton 0)]
  congr 1
  ext t
  by_cases h : t<R
  · simp [completeMap,h,show j≠0 by omega,show t≠R by omega]
  · simp [completeMap,h]; omega

theorem complete_leak (R j : ℕ) (hR : 0<R) (Q : ProbabilityMeasure ℕ) :
    (Q:Measure ℕ).real {R-1}≤(completed R j Q:Measure ℕ).real {j} := by
  change (Q:Measure ℕ).real {R-1}≤((Q:Measure ℕ).map (completeMap R j)).real {j}
  rw [map_measureReal_apply Measurable.of_discrete (measurableSet_singleton j)]
  apply measureReal_mono _ (measure_ne_top _ _)
  intro t ht
  rw [mem_singleton_iff.mp ht]
  simp [completeMap,show R-1<R by omega]

theorem cells_sum (Q : Measure ℕ) [IsProbabilityMeasure Q] :
    HasSum (fun k : ℕ ↦ Q.real {k}) 1 := by
  have h := DiscreteCommon.hasSum_integral_mass (fun k ↦ Q.real {k})
    (fun _ ↦ rfl) (integrable_const (μ:=Q) (1:ℝ))
  simpa using h

/-- Exact asymptotic stopping-count recovery at every full positive
offset law having an integrable log mass. In particular this supplies
the global discrete reduction at a positive shifted NB truth. -/
theorem wrong_stopping_excluded {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure ℕ} [IsProbabilityMeasure ν]
    (R : ℕ) (hR : 0<R) (hp : ∀ y,0<ν.real {y})
    (hi : Integrable (fun y ↦ log (ν.real {y})) ν)
    (s : IIDSample P ν) :
    ∃ E : ℕ→Set Ω, Tendsto (fun n ↦ P (E n)ᶜ) atTop (𝓝 0) ∧
      ∀ l ω, ω∈E l → ∀ r m n (hr : 0<r) (hm : r≤m), r≠R →
      (∏ i∈Finset.range l,(law r m n hr hm:Measure ℕ).real {R+s.obs i ω}) <
        ∏ i∈Finset.range l,ν.real {s.obs i ω} := by
  let w (k : ℕ) := ν.real {k}
  have hw : w∈DiscreteGrowingSizeFace.positiveMassDomain := ⟨hp,cells_sum ν⟩
  let ε := w 0/(4*(R:ℝ))
  have hε : 0<ε := by
    have hr : 0<(R:ℝ) := by exact_mod_cast hR
    exact div_pos (hp 0) (by positivity)
  have hεeq : ε*(4*(R:ℝ))=w 0 := by unfold ε; field_simp
  have ht : Tendsto w atTop (𝓝 0) := hw.2.summable.tendsto_atTop_zero
  obtain ⟨j,hj,hj'⟩ := ((eventually_gt_atTop (0:ℕ)).and (ht.eventually (Iio_mem_nhds hε))).exists
  obtain ⟨E0,hE0,h0⟩ := DiscreteGrowingSizeFace.separated_product_excluded hw (fun _ ↦ rfl) hi s 0
    (show 0<w 0/2 from half_pos (hp 0))
  obtain ⟨E1,hE1,h1⟩ := DiscreteGrowingSizeFace.separated_product_excluded hw (fun _ ↦ rfl) hi s j hε
  refine ⟨fun l ↦ E0 l∩E1 l,?_,?_⟩
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le'
      (show Tendsto (fun _ : ℕ ↦ (0:ℝ≥0∞)) atTop (𝓝 0) from tendsto_const_nhds)
      (by simpa only [add_zero] using hE0.add hE1) (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun l ↦ by rw [compl_inter]; exact measure_union_le _ _
  intro l ω hgood r m n hr hm hne
  let q := law r m n hr hm
  let Q := completed R j q
  let v (k : ℕ) := (Q:Measure ℕ).real {k}
  have hv : ∀ k,0≤v k := fun _ ↦ measureReal_nonneg
  have hs : HasSum v 1 := cells_sum (Q:Measure ℕ)
  have hc : v 0=(q:Measure ℕ).real {R} := complete_zero R j hj q
  have hdom : (∏ i∈Finset.range l,(q:Measure ℕ).real {R+s.obs i ω})≤
      ∏ i∈Finset.range l,v (s.obs i ω) :=
    Finset.prod_le_prod₀ (fun _ _ ↦ measureReal_nonneg) (fun _ _ ↦ complete_dominates R j _ q)
  apply hdom.trans_lt
  by_cases hbad : w 0/2≤|v 0-w 0|
  · exact h0 l ω hgood.1 v hv hs hbad
  · have hpv : w 0/2<v 0 := by linarith [(abs_lt.mp (lt_of_not_ge hbad)).1]
    rcases lt_or_gt_of_ne hne with hlt|hgt
    · have hl : v 0≤(R:ℝ)*v j := by
        rw [hc]
        exact (lower_shift_leakage hr hm hlt).trans
          (mul_le_mul_of_nonneg_left (complete_leak R j hR q) (by positivity))
      have hh : ε≤|v j-w j| := by
        have H : 0<(R:ℝ) := by exact_mod_cast hR
        have hh' : 2*ε<v j := by
          by_contra! h
          have hh := mul_le_mul_of_nonneg_left h H.le
          nlinarith [hl,hpv,hεeq,hh]
        have hlt' : ε<v j-w j := by linarith
        exact hlt'.le.trans (le_abs_self _)
      exact h1 l ω hgood.2 v hv hs hh
    · have hz : v 0=0 := by rw [hc]; exact (by rw [show q=law r m n hr hm from rfl,law_mass,ite_eq_right (by omega)])
      linarith [hp 0]

/-- Instantiation at the actual shifted negative-binomial face. -/
theorem nb_wrong_stopping_excluded {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P]
    (R : ℕ) (hR : 0<R) (p : ℝ) (hp : p∈Ioo 0 1)
    (s : IIDSample P (NbinomRegular.law !₂[(R:ℝ),p])) :
    ∃ E : ℕ→Set Ω, Tendsto (fun n ↦ P (E n)ᶜ) atTop (𝓝 0) ∧
      ∀ l ω, ω∈E l → ∀ r m n (hr : 0<r) (hm : r≤m), r≠R →
      (∏ i∈Finset.range l,(law r m n hr hm:Measure ℕ).real {R+s.obs i ω}) <
        ∏ i∈Finset.range l,(NbinomRegular.law !₂[(R:ℝ),p]).real {s.obs i ω} := by
  let z : NbinomRegular.Parameter := !₂[(R:ℝ),p]
  have hz : z∈NbinomRegular.domain := ⟨by change (0:ℝ)<(R:ℝ); exact_mod_cast hR,hp⟩
  apply wrong_stopping_excluded R hR _ _ s
  · intro k
    rw [NbinomRegular.singleton hz]
    exact NbinomRegular.mass_pos z k
  · change Integrable (fun y ↦ log ((NbinomRegular.law z).real {y})) (NbinomRegular.law z)
    simp_rw [NbinomRegular.singleton hz,NbinomRegular.mass,Real.log_exp]
    exact NbinomRegular.integrable_logDensity hz

#print axioms nb_wrong_stopping_excluded
#print axioms wrong_stopping_excluded
#print axioms wrong_shift_gap

end Asymptotics.Disc2NegHyperShift
end
