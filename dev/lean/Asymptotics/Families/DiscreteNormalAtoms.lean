module

public import Asymptotics.Lattice.Leakage
public import Asymptotics.Families.DiscreteNormalRegular
public import UnivariateML.Family.Discrete4DNorm
import all Asymptotics.Families.DiscreteNormal
import all UnivariateML.Family.Discrete3DNorm
import all UnivariateML.Family.JoinsDNorm

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.DiscreteNormal

open UnivariateML.Discrete3DNorm UnivariateML.Discrete4DNorm
open UnivariateML.JoinsDNorm UnivariateML.SkewLSGaussian

theorem law_cell_real {p : ℝ × ℝ} (hp : p ∈ workingDomain) (k : ℤ) :
    (law p).real {k} = intervalProb (k*p.2-p.1) ((k+1)*p.2-p.1) := by
  rw [measureReal_def, law, withDensity_apply _ (measurableSet_singleton k),
    lintegral_singleton, Measure.count_singleton, mul_one]
  exact ENNReal.toReal_ofReal (intervalProb_pos (by have hb : 0 < p.2 := hp.2; nlinarith)).le

theorem law_cell_cdf {m B : ℝ} (hB : 0 < B) (k : ℤ) :
    (law (m*B,B)).real {k} = cell k m B := by
  rw [law_cell_real (show (m*B,B) ∈ workingDomain from ⟨mem_univ _,hB⟩)]
  unfold intervalProb cell
  rw [intervalMass_eq_integral, total_eq]
  have h := working_cdf_integral (k:ℝ) (m*B,B)
  dsimp at h
  rw [show (k:ℝ)*B-m*B = ((k:ℝ)-m)*B by ring,
    show ((k:ℝ)+1)*B-m*B = ((k:ℝ)+1-m)*B by ring] at h ⊢
  exact h.symm

/-- Shrinking the scale at any held mean strictly inside a cell makes that
cell's singleton probability tend to one. -/
theorem atom_path (j : ℤ) {m : ℝ} (h₁ : (j:ℝ) < m) (h₂ : m < (j:ℝ)+1) :
    Tendsto (fun B ↦ (law (m*B,B)).real {j}) atTop (𝓝 1) := by
  have h := point_path j j h₁ h₂
  simp at h
  apply h.congr'
  filter_upwards [eventually_gt_atTop (0:ℝ)] with B hB
  exact (law_cell_cdf hB j).symm

/-- Actual local leakage chart at fixed, non-boundary mean. It also works
with the mean free by using this slice as a submodel. -/
theorem atom_leakage_chart (j : ℤ) {m : ℝ} (h₁ : (j:ℝ) < m) (h₂ : m < (j:ℝ)+1) :
    ∃ ε > 0, ∀ q ∈ Ioo 0 ε, ∃ B > 0, (law (m*B,B)).real {j} = 1-q := by
  let f : ℝ → ℝ := cell j m
  have h1 : f 1 < 1 := by
    unfold f cell
    linarith [cdf_lt_one (((j:ℝ)+1-m)*1),cdf_pos (((j:ℝ)-m)*1)]
  refine ⟨1-f 1,sub_pos.mpr h1,?_⟩
  intro q hq
  have hf : Tendsto f atTop (𝓝 1) := by simpa [f] using point_path j j h₁ h₂
  obtain ⟨t,ht,hft⟩ := ((eventually_gt_atTop (1:ℝ)).and
    (hf.eventually (Ioi_mem_nhds (show 1-q < 1 by linarith [hq.1])))).exists
  have hcon : Continuous f := by
    unfold f cell
    exact (cdf_continuous.comp (by fun_prop)).sub (cdf_continuous.comp (by fun_prop))
  obtain ⟨B,hB,hfB⟩ := intermediate_value_Icc ht.le hcon.continuousOn
    (show 1-q ∈ Icc (f 1) (f t) from ⟨by linarith [hq.2],hft.le⟩)
  have hpos : 0 < B := zero_lt_one.trans_le hB.1
  exact ⟨B,hpos,(law_cell_cdf hpos j).trans hfB⟩

end Asymptotics.DiscreteNormal
end
