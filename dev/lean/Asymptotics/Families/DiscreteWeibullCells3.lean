module

public import Asymptotics.Families.DiscreteWeibullCells2
public import Asymptotics.Families.PairClosureInstances
import all UnivariateML.Family.DiscreteWeibull

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped unitInterval
open UnivariateML.DiscreteWeibull

namespace Asymptotics.DiscreteWeibullAtoms

/-- The survival at the shared endpoint is fixed at p. On this ray the
leakage is the sum of the two outer tails; it is a continuous coordinate
and the upper-cell mass differs from its fixed-weight ideal by at most
the leakage itself. This includes the zero/one face. -/
theorem adjacent_leakage_chart (j : ℕ) (p : I) (hp : (p:ℝ)∈Ioo 0 1) :
    ∃ ε>0, ∀ l∈Ioo 0 ε, ∃ θ, ∃ hd : θ∈domain,
      (law θ hd : Measure ℕ).real {j}+(law θ hd : Measure ℕ).real {j+1}=1-l ∧
      |(law θ hd : Measure ℕ).real {j+1}-(1-l)*(p:ℝ)|≤l := by
  let θ (β : ℝ) : ℝ × ℝ := (Real.log (-Real.log (p:ℝ))-β*Real.log ((j+1:ℕ):ℝ),β)
  let f (β : ℝ) := mass j (θ β)+mass (j+1) (θ β)
  have he (β : ℝ) : survival (j+1) (θ β)=(p:ℝ) := by
    unfold survival endpoint θ
    simp only [Nat.succ_ne_zero,ite_false]
    rw [sub_add_cancel,Real.exp_log (neg_pos.mpr (Real.log_neg hp.1 hp.2)),neg_neg,Real.exp_log hp.1]
  have hsum (β : ℝ) : f β=survival j (θ β)-survival (j+2) (θ β) := by
    unfold f mass
    ring
  have hc (k : ℕ) : Continuous (fun β ↦ survival k (θ β)) := by
    by_cases hk : k=0
    · simp [survival,hk,continuous_const]
    · simp only [survival,hk,ite_false,endpoint,θ]
      fun_prop
  have hf : Continuous f := by
    have h := (hc j).sub (hc (j+2))
    exact h.congr (fun β ↦ (hsum β).symm)
  have hlt (β : ℝ) : f β<1 := by
    rw [hsum]
    linarith [survival_pos (j+2) (θ β),survival_le_one j (θ β)]
  have ht : Tendsto f atTop (𝓝 1) := by
    have h := adjacent_path_mass (m:=j) hp.1 hp.2
    have hh := h.1.add h.2
    rw [sub_add_cancel] at hh
    exact hh
  refine ⟨1-f 1,sub_pos.mpr (hlt 1),?_⟩
  intro l hl
  obtain ⟨B,hB,hfB⟩ := ((eventually_gt_atTop (1:ℝ)).and
    (ht.eventually (Ioi_mem_nhds (show 1-l<1 by linarith [hl.1])))).exists
  obtain ⟨β,hβ,hval⟩ := intermediate_value_Icc hB.le hf.continuousOn
    (show 1-l∈Icc (f 1) (f B) from ⟨by linarith [hl.2],hfB.le⟩)
  have hd : θ β∈domain := ⟨mem_univ _,zero_lt_one.trans_le hβ.1⟩
  refine ⟨θ β,hd,?_ ,?_⟩
  · rw [law_mass,law_mass]
    exact hval
  · rw [law_mass,mass,he,abs_le]
    rw [hsum] at hval
    have h1 := survival_pos (j+2) (θ β)
    have h2 := survival_le_one j (θ β)
    have h3 : 0≤l*(p:ℝ) := mul_nonneg hl.1.le hp.1.le
    have h4 : l*(p:ℝ)≤l := mul_le_of_le_one_right hl.1.le hp.2.le
    constructor <;> linarith

end Asymptotics.DiscreteWeibullAtoms
end
