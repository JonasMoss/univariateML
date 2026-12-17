module

public import Asymptotics.Families.ParetoIVAttainment
public import Asymptotics.Families.Disc2BurrHighExclusion

set_option linter.style.header false

/-! # Exclusion of log-Weibull competitors at shifted Pareto truth

A log-Weibull fit is a limit of finite Burr fits whose tail rates
diverge. Confinement of finite competitors forces every such limit
below or at the true log likelihood. Moving the sharp endpoint up to
the positive sample minimum then gives a strict improvement.

## Deviations

The conclusion is simultaneous over all log-Weibull competitors with
probability tending to one. The model threshold is fixed.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.ParetoIVWeibull
open Disc2BurrHighExclusion Disc2BurrGlobalRate ParetoIVAttainment

variable {n : ℕ} {a c : ℝ}

/-- The approaching finite models have shape parameter tending to infinity. -/
theorem approach (x : Fin n → ℝ) (hc : 0 < c) (m : ℝ) :
    Tendsto (fun r : ℝ ↦ ∑ i, Burr.logDensity (x i) (uncompact (r⁻¹,c,m))) atTop
      (𝓝 (∑ i, extendedLog (x i) (0,c,m))) := by
  have h : Tendsto (fun r : ℝ ↦ (r⁻¹,c,m)) atTop (𝓝 (0,c,m)) :=
    tendsto_inv_atTop_zero.prodMk_nhds tendsto_const_nhds
  apply tendsto_finsetSum
  intro i _
  apply ((extendedLog_continuousAt hc m (x i)).tendsto.comp h).congr'
  filter_upwards [eventually_gt_atTop (0 : ℝ)] with r hr
  exact extended_eq (q := (r⁻¹,c,m)) (inv_pos.mpr hr) hc _

/-- A bound on finite fits of arbitrarily large tail rate also covers
every log-Weibull escape. -/
theorem le_of_finite (x : Fin n → ℝ) {B L : ℝ}
    (h : ∀ q ∈ Burr.domain, B ≤ q.1 * q.2.1 → (∑ i, Burr.logDensity (x i) q) ≤ L)
    (hc : 0 < c) (m : ℝ) :
    (∑ i, extendedLog (x i) (0,c,m)) ≤ L := by
  apply le_of_tendsto (approach x hc m)
  filter_upwards [eventually_gt_atTop (0 : ℝ), eventually_ge_atTop (B/c)] with r hr hB
  apply h _ (uncompact_domain (q := (r⁻¹,c,m)) (inv_pos.mpr hr) hc)
  simpa [uncompact] using (div_le_iff₀ hc).mp hB

theorem sharp_improves (ha : 0 < a) (hn : 0 < n) (x : Fin n → ℝ) (hx : ∀ i, 0 < x i)
    {p : Burr.Chart} (hp : win x p) :
    (∑ i, (log a - a*x i)) < value x p := by
  have hne : (Finset.univ : Finset (Fin n)).Nonempty := ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  obtain ⟨i,_,hi⟩ := Finset.exists_min_image Finset.univ x hne
  have had : admissible x (a,x i,0) :=
    ⟨ha,le_rfl,fun _ j ↦ hi j (Finset.mem_univ _)⟩
  apply lt_of_lt_of_le _ (hp.2 had)
  simp only [value,ite_true,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,
    Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum]
  exact lt_add_of_pos_right _ (by positivity [hx i])

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem excluded (ha : 0 < a) (s : IIDSample P (expMeasure a)) :
    Tendsto (fun n ↦ P {ω | ¬ (∀ p, win (fun i : Fin n ↦ s.obs i.val ω) p →
      ∀ c : ℝ, 0 < c → ∀ m : ℝ,
        (∑ i : Fin n, extendedLog (s.obs i.val ω) (0,c,m)) <
          value (fun i : Fin n ↦ s.obs i.val ω) p)}) atTop (𝓝 0) := by
  obtain ⟨G,hG,hnear⟩ := Disc2BurrGlobalCollar.finite_competitors_near ha s one_pos
  obtain ⟨H,hH,hpos⟩ := GenGammaFreePowerConfine.mean_event ha s one_pos
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (GenGammaFreePowerConfine.failure_inter hG hH) (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop 0] with n hn
  apply measure_mono
  intro ω hbad hgood
  apply hbad
  intro p hp c hc m
  let x : Fin n → ℝ := fun i ↦ s.obs i.val ω
  apply lt_of_le_of_lt _ (sharp_improves ha hn x (fun i ↦ (hpos n ω hgood.2).1 i) hp)
  apply le_of_finite x (B := a + 1) _ hc m
  intro q hq hB
  by_contra! h
  have hnear' := hnear n ω hn hgood.1 q hq h.le
  linarith only [hB,(abs_lt.mp hnear'.1).2]

#print axioms le_of_finite
#print axioms excluded

end Asymptotics.ParetoIVWeibull
end
