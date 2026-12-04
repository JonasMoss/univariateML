module

public import Asymptotics.Lattice.CountLaw
public import Asymptotics.Lattice.Leakage
public import UnivariateML.Family.D8BNBinomMixture
public import UnivariateML.Family.Discrete3BNBinom
import all UnivariateML.Family.Base8bBNBinom
import all UnivariateML.Family.Discrete3BNBinom

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.BetaNegBinomAtoms

open UnivariateML.Base8bBNBinom UnivariateML.Discrete3BNBinom

noncomputable def law (r a b : ℝ) (hr : 0 < r) (ha : 0 < a) (hb : 0 < b) :
    ProbabilityMeasure ℕ :=
  Lattice.countLaw (fun k ↦ gammaMass k r a b) (fun k ↦ (gammaMass_pos k hr ha hb).le)
    (UnivariateML.D8BNBinomMixture.count_mass_normalized hr ha hb)

theorem law_mass (r a b : ℝ) (hr : 0 < r) (ha : 0 < a) (hb : 0 < b) (k : ℕ) :
    (law r a b hr ha hb : Measure ℕ).real {k} = gammaMass k r a b :=
  Lattice.countLaw_mass _ _ _ _

/-- The exact zero-cell mass is the exponential of the existing log-mass. -/
theorem gammaMass_zero_eq {r a b : ℝ} (hr : 0 < r) (ha : 0 < a) (hb : 0 < b) :
    gammaMass 0 r a b = Real.exp (Real.log (Real.Gamma (a+r)) +
      Real.log (Real.Gamma (a+b)) - Real.log (Real.Gamma a) -
      Real.log (Real.Gamma (a+r+b))) := by
  rw [← Real.exp_log (gammaMass_pos 0 hr ha hb), log_gammaMass 0 hr ha hb]
  simp

theorem zero_mass_continuousAt {r a b : ℝ} (hr : 0 < r) (ha : 0 < a) (hb : 0 < b) :
    ContinuousAt (fun p : ℝ × ℝ × ℝ ↦ gammaMass 0 p.1 p.2.1 p.2.2) (r,a,b) := by
  have hG {f : ℝ × ℝ × ℝ → ℝ} (hf : ContinuousAt f (r,a,b)) (hp : 0 < f (r,a,b)) :
      ContinuousAt (fun p ↦ Real.Gamma (f p)) (r,a,b) :=
    ((Real.differentiableAt_Gamma (fun m ↦ by linarith [Nat.cast_nonneg (α := ℝ) m])).continuousAt).comp hf
  simp only [gammaMass, Finset.range_zero, Finset.prod_empty, mul_one]
  apply ContinuousAt.div
  · exact (hG (f := fun p ↦ p.2.1+p.2.2) (by fun_prop) (by positivity)).mul
      (hG (f := fun p ↦ p.2.1+p.1) (by fun_prop) (by positivity))
  · exact (hG (f := fun p ↦ p.2.1) (by fun_prop) ha).mul
      (hG (f := fun p ↦ p.2.1+p.1+p.2.2) (by fun_prop) (by positivity))
  · exact (mul_pos (Real.Gamma_pos_of_pos ha)
      (Real.Gamma_pos_of_pos (by positivity : 0 < a+r+b))).ne'

theorem size_zero_path {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    Tendsto (fun r ↦ gammaMass 0 r a b) (𝓝[>] 0) (𝓝 1) := by
  simpa using zero_path hb ha 0

theorem beta_zero_path {r a : ℝ} (hr : 0 < r) (ha : 0 < a) :
    Tendsto (fun b ↦ gammaMass 0 r a b) (𝓝[>] 0) (𝓝 1) := by
  simpa only [gammaMass_swap 0 _ a r] using size_zero_path ha hr

theorem alpha_infty_path {r b : ℝ} (hr : 0 < r) (hb : 0 < b) :
    Tendsto (fun a ↦ gammaMass 0 r a b) atTop (𝓝 1) := by
  have h0 := zeroLogMass_alpha_atTop hr hb
  change Tendsto (fun a ↦ Real.log (Real.Gamma (a+r)) + Real.log (Real.Gamma (a+b)) -
    Real.log (Real.Gamma a) - Real.log (Real.Gamma (a+r+b))) atTop (𝓝 0) at h0
  have h := Real.continuous_exp.continuousAt.tendsto.comp h0
  simp only [Real.exp_zero] at h
  apply h.congr'
  filter_upwards [eventually_gt_atTop (0:ℝ)] with a ha
  exact (gammaMass_zero_eq hr ha hb).symm

private theorem chart_at_zero (f : ℝ → ℝ) (hf : ContinuousOn f (Ioi 0))
    (h1 : f 1 < 1) (hl : Tendsto f (𝓝[>] 0) (𝓝 1)) :
    ∃ ε > 0, ∀ q ∈ Ioo 0 ε, ∃ x > 0, f x = 1-q := by
  refine ⟨1-f 1,sub_pos.mpr h1,?_⟩
  intro q hq
  have hpos : ∀ᶠ x : ℝ in 𝓝[>] 0, x ∈ Ioo 0 1 :=
    (show ∀ᶠ x : ℝ in 𝓝[>] 0, x ∈ Ioi (0:ℝ) from self_mem_nhdsWithin).and
      (mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds zero_lt_one))
  obtain ⟨t,ht,hft⟩ := (hpos.and (hl.eventually
    (Ioi_mem_nhds (show 1-q < 1 by linarith [hq.1])))).exists
  obtain ⟨x,hx,hfx⟩ := intermediate_value_Icc' ht.2.le
    (hf.mono (fun x hx ↦ ht.1.trans_le hx.1))
    (show 1-q ∈ Icc (f 1) (f t) from ⟨by linarith [hq.2],hft.le⟩)
  exact ⟨x,ht.1.trans_le hx.1,hfx⟩

private theorem chart_at_infty (f : ℝ → ℝ) (hf : ContinuousOn f (Ioi 0))
    (h1 : f 1 < 1) (hl : Tendsto f atTop (𝓝 1)) :
    ∃ ε > 0, ∀ q ∈ Ioo 0 ε, ∃ x > 0, f x = 1-q := by
  refine ⟨1-f 1,sub_pos.mpr h1,?_⟩
  intro q hq
  obtain ⟨t,ht,hft⟩ := ((eventually_gt_atTop (1:ℝ)).and
    (hl.eventually (Ioi_mem_nhds (show 1-q < 1 by linarith [hq.1])))).exists
  obtain ⟨x,hx,hfx⟩ := intermediate_value_Icc ht.le
    (hf.mono (fun x hx ↦ zero_lt_one.trans_le hx.1))
    (show 1-q ∈ Icc (f 1) (f t) from ⟨by linarith [hq.2],hft.le⟩)
  exact ⟨x,zero_lt_one.trans_le hx.1,hfx⟩

/-- All three compatible zero-atom coefficient paths realize actual leakage
coordinates. The masks with two free coefficients may restrict to any
one of these paths holding the other free coordinate at a positive value. -/
theorem size_leakage_chart {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    ∃ ε > 0, ∀ q ∈ Ioo 0 ε, ∃ r, ∃ hr : 0 < r,
      (law r a b hr ha hb : Measure ℕ).real {0} = 1-q := by
  obtain ⟨ε,hε,hchart⟩ := chart_at_zero (fun r ↦ gammaMass 0 r a b)
    (fun r hr ↦ (ContinuousAt.comp (g := fun p : ℝ × ℝ × ℝ ↦ gammaMass 0 p.1 p.2.1 p.2.2)
      (f := fun r : ℝ ↦ (r,a,b)) (zero_mass_continuousAt hr ha hb)
      (by fun_prop)).continuousWithinAt)
    (gammaMass_zero_lt_one ha zero_lt_one hb) (size_zero_path ha hb)
  refine ⟨ε,hε,?_⟩
  intro q hq
  obtain ⟨r,hr,h⟩ := hchart q hq
  exact ⟨r,hr,(law_mass _ _ _ _ _ _ _).trans h⟩

theorem beta_leakage_chart {r a : ℝ} (hr : 0 < r) (ha : 0 < a) :
    ∃ ε > 0, ∀ q ∈ Ioo 0 ε, ∃ b, ∃ hb : 0 < b,
      (law r a b hr ha hb : Measure ℕ).real {0} = 1-q := by
  obtain ⟨ε,hε,hchart⟩ := size_leakage_chart ha hr
  refine ⟨ε,hε,?_⟩
  intro q hq
  obtain ⟨b,hb,h⟩ := hchart q hq
  rw [law_mass, gammaMass_swap] at h
  exact ⟨b,hb,(law_mass _ _ _ _ _ _ _).trans h⟩

theorem alpha_leakage_chart {r b : ℝ} (hr : 0 < r) (hb : 0 < b) :
    ∃ ε > 0, ∀ q ∈ Ioo 0 ε, ∃ a, ∃ ha : 0 < a,
      (law r a b hr ha hb : Measure ℕ).real {0} = 1-q := by
  obtain ⟨ε,hε,hchart⟩ := chart_at_infty (fun a ↦ gammaMass 0 r a b)
    (fun a ha ↦ (ContinuousAt.comp (g := fun p : ℝ × ℝ × ℝ ↦ gammaMass 0 p.1 p.2.1 p.2.2)
      (f := fun a : ℝ ↦ (r,a,b)) (zero_mass_continuousAt hr ha hb)
      (by fun_prop)).continuousWithinAt)
    (gammaMass_zero_lt_one zero_lt_one hr hb) (alpha_infty_path hr hb)
  refine ⟨ε,hε,?_⟩
  intro q hq
  obtain ⟨a,ha,h⟩ := hchart q hq
  exact ⟨a,ha,(law_mass _ _ _ _ _ _ _).trans h⟩

end Asymptotics.BetaNegBinomAtoms
end
