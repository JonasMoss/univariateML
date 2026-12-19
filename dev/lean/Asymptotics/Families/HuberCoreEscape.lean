module

public import Asymptotics.Families.HuberCoreEnvelope
public import Asymptotics.Families.HuberWindowFit
import all Asymptotics.Families.HuberEndpointConsistency

set_option linter.style.header false

/-! # Global localization at Laplace truth for the Huber closure

Consistency first confines all competitors to a fixed neighborhood of
the Laplace endpoint. On that neighborhood the joint upper envelope
bounds the squared location and effective scale errors and the sixth
power of the cutoff. The whole set of trials within bounded total
log likelihood loss of truth is covered, even if it has ties.

## Deviations

Observations are standardized at Laplace truth. The chart includes
both limiting faces and the bounds are in outer probability.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.HuberCore
noncomputable section

open scoped ENNReal
open LeftHuberLaplaceMoments HuberLaplaceWindow LeftHuberLaplaceExperiment HuberFaceScore
attribute [local instance] LeftHuberLaplaceMoments.probability
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

open HuberRegular HuberEndpointConsistency Face
open GB2Cubic (step_cube step_pos)
local notation "V" => EuclideanSpace ℝ (Fin 3)

def score (s : IIDSample P law) (n : ℕ) (ω : Ω) :=
  sampleLogLikelihood s chartLog n ω

def Competes (s : IIDSample P law) (W : ℝ) (n : ℕ) (ω : Ω) (q : V) :=
  q ∈ chartDomain ∧ score s n ω 0 ≤ score s n ω q + W

theorem confine (s : IIDSample P law) (W : ℝ) {r : ℝ} (hr : 0 < r) :
    ∀ᶠ i in highProbability P, ∀ q, Competes s W i.1 i.2 q → dist q 0 < r := by
  obtain ⟨δ,hd,G,hg,h⟩ := endpoint_excludes truth_mem (Or.inl rfl) s hr
  have he : ∀ᶠ i in highProbability P, i.2 ∈ G i.1 := highProbability_iff.mpr hg
  have ht : Tendsto (fun n : ℕ ↦ (n:ℝ)⁻¹ * W) atTop (𝓝 0) := by
    simpa using (tendsto_natCast_atTop_atTop (R := ℝ)).inv_tendsto_atTop.mul_const W
  filter_upwards [he,highProbability_atTop P (ht.eventually (gt_mem_nhds hd))]
    with i hi hn q hq
  by_contra hh
  have hu := h _ _ hi q ⟨hq.1,hh⟩
  have hv := mul_le_mul_of_nonneg_left hq.2 (by positivity : 0 ≤ (i.1:ℝ)⁻¹)
  change δ < (i.1:ℝ)⁻¹ * score s i.1 i.2 0 - (i.1:ℝ)⁻¹ * score s i.1 i.2 q at hu
  linarith only [hu,hv,hn]

private theorem rate {n : ℕ} (hn : 0 < n) {m b h M : ℝ} (hm : 1 ≤ M) (hh : 0 ≤ h)
    (he : n * energy m b h ≤ M) :
    |m| ≤ M / sqrt n ∧ |b-1| ≤ M / sqrt n ∧ h ≤ GB2Cubic.step n * M := by
  have hp : 0 < (n:ℝ) := by exact_mod_cast hn
  have hm' := one_pos.trans_le hm
  have hsq (x : ℝ) (hx : x^2 ≤ energy m b h) : |x| ≤ M / sqrt n := by
    rw [le_div_iff₀ (sqrt_pos.mpr hp)]
    apply le_of_sq_le_sq _ hm'.le
    rw [mul_pow,sq_abs,sq_sqrt hp.le,mul_comm]
    exact ((mul_le_mul_of_nonneg_left hx hp.le).trans he).trans (by nlinarith)
  refine ⟨hsq _ (by unfold energy; linarith [sq_nonneg (b-1),pow_nonneg hh 3]),
    hsq _ (by unfold energy; linarith [sq_nonneg m,pow_nonneg hh 3]),?_⟩
  have ht := (mul_le_mul_of_nonneg_left
    (show h^3 ≤ energy m b h by
      unfold energy
      linarith [sq_nonneg m,sq_nonneg (b-1)]) hp.le).trans he
  have hy : n * (GB2Cubic.step n * M)^3 = M^3 := by rw [mul_pow,← mul_assoc,step_cube hn,one_mul]
  have hm3 : M ≤ M^3 := by nlinarith [mul_le_mul_of_nonneg_left hm (sq_nonneg M)]
  exact le_of_not_gt fun hx ↦ (not_lt_of_ge (ht.trans (hm3.trans hy.ge)))
    (mul_lt_mul_of_pos_left (pow_lt_pow_left₀ hx (mul_pos (step_pos hn) hm').le (by decide)) hp)

def Within (n : ℕ) (M : ℝ) (q : V) :=
  q 2 < 1 ∧ cut (q 2) ≤ 1 ∧ |q 0| ≤ M / sqrt n ∧ |exp (q 1) - 1| ≤ M / sqrt n ∧
    cut (q 2)^2 ≤ GB2Cubic.step n * M

theorem global_rates (s : IIDSample P law) (W : ℝ) {η : ℝ≥0∞} (hη : 0 < η) :
    ∃ M : ℝ, 0 < M ∧ ∀ᶠ n : ℕ in atTop,
      P {ω | ¬ ∀ q, Competes s W n ω q → Within n M q} < η := by
  obtain ⟨δ,k,hd,hk,hu⟩ := upper s
  obtain ⟨r,hr,hr'⟩ := near_chart hd
  have hη' := ENNReal.half_pos hη.ne'
  obtain ⟨B,_,hb⟩ := hu _ hη'
  have hc := (highProbability_iff.mp (confine s W hr)).eventually (gt_mem_nhds hη')
  let M := max 1 ((B+W)/k)
  have hm : 1 ≤ M := le_max_left _ _
  refine ⟨M,one_pos.trans_le hm,?_⟩
  filter_upwards [hc,hb,eventually_gt_atTop 0] with n hn hn' hp
  have hh := ENNReal.add_lt_add hn hn'
  rw [ENNReal.add_halves] at hh
  refine lt_of_le_of_lt ((measure_mono ?_).trans (measure_union_le _ _)) hh
  intro ω hw
  by_contra hbad
  obtain ⟨ha,hb'⟩ := not_or.mp hbad
  apply hw
  intro q hq
  obtain ⟨hx,hy,hz,ht,hcut,hc'⟩ := hr' q hq.1 (not_not.mp ha q hq)
  refine ⟨hcut,hc',rate hp hm hz ?_⟩
  refine le_trans ((le_div_iff₀ hk).mpr ?_) (le_max_right _ _)
  have hu' : full s n ω (q 0) (exp (q 1)) (cut (q 2)^2) ≤
      B - k * (n * energy (q 0) (exp (q 1)) (cut (q 2)^2)) :=
    le_of_not_gt fun h ↦ hb' ⟨_,_,_,hx,hy,⟨hz,ht⟩,h⟩
  rw [← chart_gain s n ω hq.1 hcut hc'] at hu'
  have hv := hq.2
  unfold score at hv
  linarith only [hu',hv]

end
end Asymptotics.HuberCore
end
