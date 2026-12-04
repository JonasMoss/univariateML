module

public import Asymptotics.Lattice.Leakage
public import Asymptotics.Families.NbinomHeldProb
import all Asymptotics.Families.NbinomHeldProb
import Mathlib.Analysis.SpecialFunctions.Log.Sum

set_option linter.style.header false

public section

open MeasureTheory ProbabilityTheory Set Filter Topology
open scoped ENNReal

namespace Asymptotics.NbinomHeldProb

/-- The exact zero-cell mass in the size/probability chart. -/
theorem zero_cell_mass {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r) :
    (law p r hr).real {0} = Real.exp (r * Real.log p) := by
  rw [measureReal_def, law_singleton hp hr, ENNReal.toReal_ofReal (Real.exp_pos _).le]
  simp [logMass]

/-- Every strictly intermediate leakage is realized in a fixed-size slice.
Size one is the geometric family. -/
theorem heldSize_leakage_chart {r q : ℝ} (hr : 0 < r) (hq : q ∈ Ioo 0 1) :
    ∃ p, ∃ _hp : p ∈ Ioo 0 1, (law p r hr).real {0} = 1-q := by
  let p := Real.exp (Real.log (1-q) / r)
  have hp : p ∈ Ioo 0 1 :=
    ⟨Real.exp_pos _, Real.exp_lt_one_iff.mpr
      (div_neg_of_neg_of_pos (Real.log_neg (sub_pos.mpr hq.2) (by linarith [hq.1])) hr)⟩
  refine ⟨p,hp,?_⟩
  rw [zero_cell_mass hp hr]
  unfold p
  rw [Real.log_exp, mul_comm r, div_mul_cancel₀ _ hr.ne', Real.exp_log (sub_pos.mpr hq.2)]

/-- Every strictly intermediate leakage is also realized in a fixed-probability
slice by decreasing the size to zero. -/
theorem heldProb_leakage_chart {p q : ℝ} (hp : p ∈ Ioo 0 1) (hq : q ∈ Ioo 0 1) :
    ∃ r, ∃ hr : 0 < r, (law p r hr).real {0} = 1-q := by
  let r := Real.log (1-q) / Real.log p
  have hl : Real.log p < 0 := Real.log_neg hp.1 hp.2
  have hr : 0 < r := div_pos_of_neg_of_neg
    (Real.log_neg (sub_pos.mpr hq.2) (by linarith [hq.1])) hl
  refine ⟨r,hr,?_⟩
  rw [zero_cell_mass hp hr]
  unfold r
  rw [div_mul_cancel₀ _ hl.ne, Real.exp_log (sub_pos.mpr hq.2)]

/-- Zero is the law limit at size zero, for any interior held probability. -/
theorem size_zero_atom_path {p : ℝ} (hp : p ∈ Ioo 0 1) :
    Tendsto (fun r : ℝ ↦ if hr : 0 < r then (law p r hr).real {0} else 1)
      (𝓝[>] 0) (𝓝 1) := by
  have hc : Continuous (fun r : ℝ ↦ Real.exp (r * Real.log p)) := by fun_prop
  have h : Tendsto (fun r : ℝ ↦ Real.exp (r * Real.log p)) (𝓝[>] 0) (𝓝 1) := by
    simpa using (hc.continuousAt (x := 0)).tendsto.mono_left (nhdsWithin_le_nhds (s := Ioi 0))
  apply h.congr'
  filter_upwards [self_mem_nhdsWithin] with r hr
  change 0 < r at hr
  rw [dite_eq_left hr, zero_cell_mass hp hr]

/-- Zero is likewise the law limit at probability one for any positive size. -/
theorem prob_one_atom_path {r : ℝ} (hr : 0 < r) :
    Tendsto (fun p : ℝ ↦ if _hp : p ∈ Ioo 0 1 then (law p r hr).real {0} else 1)
      (𝓝[<] 1) (𝓝 1) := by
  have hc : ContinuousAt (fun p : ℝ ↦ Real.exp (r * Real.log p)) 1 := by
    exact Real.continuous_exp.continuousAt.comp (continuousAt_const.mul (Real.continuousAt_log (x := 1) (by norm_num)))
  have h : Tendsto (fun p : ℝ ↦ Real.exp (r * Real.log p)) (𝓝[<] 1) (𝓝 1) := by
    simpa using hc.tendsto.mono_left (nhdsWithin_le_nhds (s := Iio 1))
  apply h.congr'
  filter_upwards [self_mem_nhdsWithin, mem_nhdsWithin_of_mem_nhds (Ioi_mem_nhds zero_lt_one)]
    with p h1 h0
  have hp : p ∈ Ioo 0 1 := ⟨h0,h1⟩
  rw [dite_eq_left hp, zero_cell_mass hp hr]

/-- The size-one slice is exactly the geometric law in its usual
failure-count convention. -/
theorem size_one_geometric_mass {p : ℝ} (hp : p ∈ Ioo 0 1) (k : ℕ) :
    (law p 1 zero_lt_one).real {k} = p*(1-p)^k := by
  rw [measureReal_def,law_singleton hp zero_lt_one,
    ENNReal.toReal_ofReal (Real.exp_pos _).le]
  have he : (∑ j ∈ Finset.range k, Real.log (1+(j:ℝ))) = Real.log k.factorial := by
    simpa [add_comm] using (Real.sum_log_add_one_eq_log_factorial (N := k))
  unfold logMass
  rw [he]
  have hf : Real.log (k.factorial:ℝ)+1*Real.log p+(k:ℝ)*Real.log (1-p)-Real.log k.factorial =
      Real.log p+(k:ℝ)*Real.log (1-p) := by ring
  rw [hf,Real.exp_add,Real.exp_log hp.1,Real.exp_nat_mul,Real.exp_log (sub_pos.mpr hp.2)]

end Asymptotics.NbinomHeldProb
end
