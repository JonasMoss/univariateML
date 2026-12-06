module

public import Asymptotics.Lattice.Leakage
public import Asymptotics.Families.DiscreteGammaRegular
import all Asymptotics.Families.DiscreteGamma
import all UnivariateML.Family.Discrete3DGamma
public import UnivariateML.Family.AllFreeDGamma
import all UnivariateML.Family.AllFreeDGamma

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.DiscreteGamma

open UnivariateML.Discrete3DGamma

theorem law_cell_real {a r : ℝ} (ha : 0 < a) (hr : 0 < r) (k : ℕ) :
    (law a r).real {k} = cellProb a r k := by
  rw [measureReal_def, law, withDensity_apply _ (measurableSet_singleton k),
    lintegral_singleton, Measure.count_singleton, mul_one,
    ENNReal.toReal_ofReal (cell_pos ha hr k).le]

/-- The singleton mass of the held-shape zero atom converges to one. -/
theorem zeroAtom_rate_path {a : ℝ} (ha : 0 < a) :
    Tendsto (fun r ↦ (law a r).real {0}) atTop (𝓝 1) := by
  have h := (all_zero_held_shape ha (n := 1) (by decide)).1
  simp only [pow_one] at h
  apply h.congr'
  filter_upwards [eventually_gt_atTop (0 : ℝ)] with r hr
  rw [law_cell_real ha hr]
  simp [cellProb, cdf_eq_interval ha (z := 0) le_rfl]

/-- The singleton mass of the held-rate zero atom converges to one. -/
theorem zeroAtom_shape_path {r : ℝ} (hr : 0 < r) :
    Tendsto (fun a ↦ (law a r).real {0}) (𝓝[>] 0) (𝓝 1) := by
  have h := (all_zero_held_rate hr (n := 1) (by decide)).1
  simp only [pow_one] at h
  apply h.congr'
  filter_upwards [self_mem_nhdsWithin] with a ha
  rw [law_cell_real ha hr]
  simp [cellProb, cdf_eq_interval ha (z := 0) le_rfl]

/-- Every strictly intermediate leakage probability is attained by a
positive rate with shape held. This makes the h/n coordinate an actual
submodel, rather than a hypothetical path. -/
theorem zeroAtom_rate_leakage_chart {a p : ℝ} (ha : 0 < a) (hp : p ∈ Ioo 0 1) :
    ∃ r > 0, (law a r).real {0} = 1-p := by
  obtain ⟨r, hr, he⟩ := gammaCDF_surj ha
    (show 1-p ∈ Ioo (0 : ℝ) 1 from ⟨by linarith [hp.2], by linarith [hp.1]⟩)
  refine ⟨r, hr, ?_⟩
  rw [law_cell_real ha hr]
  simpa [cellProb, cdf_eq_interval ha (z := 0) le_rfl] using he

/-- Fixed rate admits a local leakage chart as the shape decreases to zero. -/
theorem zeroAtom_shape_leakage_chart {r : ℝ} (hr : 0 < r) :
    ∃ ε > 0, ∀ q ∈ Ioo 0 ε, ∃ a > 0, (law a r).real {0} = 1-q := by
  let f : ℝ → ℝ := fun a ↦ cdf (gammaMeasure a 1) r
  have h1 : f 1 < 1 := zeroMass_lt_one zero_lt_one hr
  refine ⟨1-f 1,sub_pos.mpr h1,?_⟩
  intro q hq
  have hlim : Tendsto f (𝓝[>] 0) (𝓝 1) := cdf_shape_zero hr
  have he : ∀ᶠ a : ℝ in 𝓝[>] 0, a ∈ Ioo 0 1 :=
    (show ∀ᶠ a : ℝ in 𝓝[>] 0, a ∈ Ioi (0:ℝ) from self_mem_nhdsWithin).and
      (mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds zero_lt_one))
  obtain ⟨t,ht,hft⟩ := (he.and (hlim.eventually
    (Ioi_mem_nhds (show 1-q < 1 by linarith [hq.1])))).exists
  have hc : ContinuousOn f (Icc t 1) := by
    intro a ha
    have hpos : 0 < a := ht.1.trans_le ha.1
    exact (ContinuousAt.comp (g := fun p : ℝ × ℝ ↦ cdf (gammaMeasure p.1 1) p.2)
      (f := fun a : ℝ ↦ (a,r)) (UnivariateML.AllFreeDGamma.cdf_joint_continuous hpos)
      (by fun_prop)).continuousWithinAt
  obtain ⟨a,ha,hfa⟩ := intermediate_value_Icc' ht.2.le hc
    (show 1-q ∈ Icc (f 1) (f t) from ⟨by linarith [hq.2],hft.le⟩)
  have hpos : 0 < a := ht.1.trans_le ha.1
  refine ⟨a,hpos,?_⟩
  rw [law_cell_real hpos hr]
  simpa [f,cellProb,cdf_eq_interval hpos (z := 0) le_rfl] using hfa

/-- In the all-free model the latent-mean collapse realizes every sufficiently
small leakage for a count cell, holding the latent mean strictly inside it. -/
theorem cellAtom_leakage_chart (j : ℕ) {m : ℝ} (hm : (j:ℝ) < m) (hm' : m < j+1) :
    ∃ ε > 0, ∀ q ∈ Ioo 0 ε, ∃ a > 0, (law a (a/m)).real {j} = 1-q := by
  let f : ℝ → ℝ := fun a ↦ cellProb a (a/m) j
  have hm0 : 0 < m := (Nat.cast_nonneg j).trans_lt hm
  have h1 : f 1 < 1 := by
    unfold f
    linarith [UnivariateML.AllFreeDGamma.adjacent_mass_lt_one zero_lt_one
      (div_pos zero_lt_one hm0) j, cell_pos zero_lt_one (div_pos zero_lt_one hm0) (j+1)]
  refine ⟨1-f 1,sub_pos.mpr h1,?_⟩
  intro q hq
  have hlim : Tendsto f atTop (𝓝 1) := UnivariateML.AllFreeDGamma.cell_concentration j hm hm'
  obtain ⟨t,ht,hft⟩ := ((eventually_gt_atTop (1:ℝ)).and
    (hlim.eventually (Ioi_mem_nhds (show 1-q < 1 by linarith [hq.1])))).exists
  have hc : ContinuousOn f (Icc 1 t) := by
    intro a ha
    have hpos : 0 < a := zero_lt_one.trans_le ha.1
    have hh (y : ℝ) : ContinuousAt (fun a : ℝ ↦ cdf (gammaMeasure a 1) (y*(a/m))) a :=
      ContinuousAt.comp (g := fun p : ℝ × ℝ ↦ cdf (gammaMeasure p.1 1) p.2)
        (f := fun a : ℝ ↦ (a,y*(a/m))) (UnivariateML.AllFreeDGamma.cdf_joint_continuous hpos)
        (by fun_prop)
    exact ((hh ((j:ℝ)+1)).sub (hh j)).continuousWithinAt
  obtain ⟨a,ha,hfa⟩ := intermediate_value_Icc ht.le hc
    (show 1-q ∈ Icc (f 1) (f t) from ⟨by linarith [hq.2],hft.le⟩)
  have hpos : 0 < a := zero_lt_one.trans_le ha.1
  exact ⟨a,hpos,(law_cell_real hpos (div_pos hpos hm0) j).trans hfa⟩

end Asymptotics.DiscreteGamma
end
