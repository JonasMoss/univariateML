module

public import Asymptotics.Families.CauchyLocScale
public import Asymptotics.ExpFamily.Basic
public import UnivariateML.Family.PearsonIV

set_option linter.style.header false

/-!
# Pearson IV with m = 1 and ν = 0 held

## Deviations

Both location and scale are free. This is the symmetric Cauchy slice of
the family, with the two shapes fixed throughout the optimization.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open UnivariateML.PearsonIV

namespace Asymptotics.PearsonIV.CauchySlice

noncomputable section

theorem eq_logLik {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {σ : ℝ} (hs : 0 < σ) :
    logLik x μ σ 1 0 = UnivariateML.Cauchy.logLik x μ σ := by
  unfold logLik UnivariateML.Cauchy.logLik
  refine Finset.sum_congr rfl (fun i _ ↦ ?_)
  rw [cauchy_logDensity μ hs, UnivariateML.Cauchy.logDensity, sub_sq_comm]

def Fits {n : ℕ} (x : Fin n → ℝ) (p : ℝ × ℝ) : Prop :=
  0 < p.2 ∧ IsMaxOn (fun w ↦ logLik x w.1 w.2 1 0) UnivariateML.Cauchy.domain p

theorem fits_eq {n : ℕ} (x : Fin n → ℝ) :
    Fits x = fun p ↦ p ∈ UnivariateML.Cauchy.domain ∧
      IsMaxOn (fun w ↦ UnivariateML.Cauchy.logLik x w.1 w.2) UnivariateML.Cauchy.domain p := by
  funext p
  apply propext
  constructor
  · rintro ⟨hs, h⟩
    refine ⟨⟨trivial, hs⟩, fun q hq ↦ ?_⟩
    simpa only [Set.mem_ofPred_eq, eq_logLik x p.1 hs, eq_logLik x q.1 hq.2] using h hq
  · rintro ⟨hp, h⟩
    refine ⟨hp.2, fun q hq ↦ ?_⟩
    simpa only [Set.mem_ofPred_eq, eq_logLik x p.1 hp.2, eq_logLik x q.1 hq.2] using h hq

theorem exists_iff {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) :
    (∃ p, Fits x p) ↔ (∀ a, 2 * UnivariateML.Cauchy.multiplicity x a < n) ∨
      ∃ a b, a ≠ b ∧ 2 * UnivariateML.Cauchy.multiplicity x a = n ∧ ∀ i, x i = a ∨ x i = b := by
  rw [fits_eq]
  exact UnivariateML.Cauchy.joint_exists_iff hn x

theorem existsUnique_iff {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) :
    (∃! p, Fits x p) ↔ ∀ a, 2 * UnivariateML.Cauchy.multiplicity x a < n := by
  rw [fits_eq]
  exact UnivariateML.Cauchy.jointMLE_iff hn x

local notation "V" => CauchyLocScale.Parameter

def densityLog (x : ℝ) (p : V) := logDensity (p 0) (p 1) 1 0 x

theorem densityLog_eq (x : ℝ) {p : V} (hp : p ∈ CauchyLocScale.domain) :
    densityLog x p = CauchyLocScale.logDensity x p :=
  cauchy_logDensity _ hp x

theorem law_eq {p : V} (hp : p ∈ CauchyLocScale.domain) :
    CauchyLocScale.law p =
      volume.withDensity (fun x ↦ ENNReal.ofReal (Real.exp (densityLog x p))) := by
  have hs : 0 < p 1 := hp
  rw [CauchyLocScale.law, cauchyMeasure_of_scale_ne_zero _
    (Real.toNNReal_pos.mpr hs).ne']
  congr 1
  funext x
  rw [densityLog_eq x hp, CauchyLocScale.logDensity_eq_log_pdf hp, Real.exp_log]
  · rfl
  · rw [cauchyPDFReal_def, Real.coe_toNNReal _ hs.le]
    positivity

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : V} (sample : IIDSample P (CauchyLocScale.law p))

omit [IsProbabilityMeasure P] in
theorem maximizes_iff (m : EstimatorSequence Ω V) :
    MaximizesInProbability sample densityLog CauchyLocScale.domain m ↔
      MaximizesInProbability sample CauchyLocScale.logDensity CauchyLocScale.domain m :=
  ExpFamily.maximizesInProbability_iff_add sample (c := fun _ ↦ 0)
    (fun x _ h ↦ by rw [densityLog_eq x h, add_zero]) m

theorem mle_limit (hp : p ∈ CauchyLocScale.domain) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample densityLog CauchyLocScale.domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (CauchyLocScale.information p) :=
  CauchyLocScale.mle_limit hp sample m ((maximizes_iff sample m).mp hmax)

theorem exists_mle_limit (hp : p ∈ CauchyLocScale.domain) :
    ∃ m : EstimatorSequence Ω V,
      MaximizesInProbability sample densityLog CauchyLocScale.domain m ∧
      Consistent P m.estimate p ∧ Efficient P m.estimate p (CauchyLocScale.information p) := by
  obtain ⟨m, hm⟩ := CauchyLocScale.exists_measurable_mle hp sample
  have hmax : MaximizesInProbability sample CauchyLocScale.logDensity CauchyLocScale.domain m := by
    apply tendsto_const_nhds.congr'
    filter_upwards [eventually_ge_atTop 3] with n hn
    exact (ae_iff.mp (hm n hn)).symm
  exact ⟨m, (maximizes_iff sample m).mpr hmax, CauchyLocScale.mle_limit hp sample m hmax⟩

end

end Asymptotics.PearsonIV.CauchySlice
