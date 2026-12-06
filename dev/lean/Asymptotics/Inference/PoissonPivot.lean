module

public import Asymptotics.Inference.Pivot
public import Asymptotics.Endpoint.PowerBeta
import Mathlib.Analysis.PSeries

set_option linter.style.header false

public section
open Filter Set Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal

namespace Asymptotics.Endpoint

/-- Distribution of the canonical measurable Poisson-score root. -/
@[expose] noncomputable def poissonRootLaw (α : ℝ) : ProbabilityMeasure ℝ :=
  ⟨(poissonLaw α).map (poissonRoot α), by
    let := poissonLaw_probability α
    exact (Measure.isProbabilityMeasure_map_iff (measurable_poissonRoot α).aemeasurable).mpr inferInstance⟩

/-- The root itself has no atoms: a root at x requires feasibility and
a zero score at x, an event already proved null by conditioning on a mark. -/
theorem poissonRootLaw_atomless {α : ℝ} (hα : 1 < α) (hα2 : α < 2) (x : ℝ) :
    (poissonRootLaw α : Measure ℝ) {x} = 0 := by
  change (poissonLaw α).map (poissonRoot α) {x} = 0
  rw [Measure.map_apply (measurable_poissonRoot α) (measurableSet_singleton _)]
  apply measure_mono_null_ae _ (poisson_score_no_atom hα hα2 x)
  filter_upwards [poisson_path_limit hα hα2] with ω hw
  intro hx
  have he : poissonRoot α ω = x := hx
  rw [← he]
  exact ⟨hw.1,hw.2.1⟩

theorem poissonRootLaw_continuous_cdf {α : ℝ} (hα : 1 < α) (hα2 : α < 2) :
    Continuous (cdf (poissonRootLaw α : Measure ℝ)) :=
  Inference.continuous_cdf_of_atomless _ (poissonRootLaw_atomless hα hα2)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Known-shape fractional power-beta interval. Since the shape is held,
neither continuity in shape nor strict crossing of its quantiles is needed. -/
theorem powerBeta_fractional_pivot_coverage {α : ℝ} (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (B : EstimatorSequence Ω ℝ)
    (hB : ∀ n > 0, ∀ᵐ ω ∂P,
      IsMaxOn (likelihood α (fun i : Fin n ↦ s.obs i ω)) univ (B.estimate n ω))
    {β : ℝ} (hβ : 0 < β) (hβ2 : β < 1/2) :
    Tendsto (fun n ↦ P.real {ω |
      B.estimate n ω - Inference.quantile (poissonRootLaw α) (1-β) / endpointScale α n ≤ 1 ∧
      1 ≤ B.estimate n ω - Inference.quantile (poissonRootLaw α) β / endpointScale α n})
      atTop (𝓝 (1-2*β)) := by
  let Q := poissonRootLaw α
  let a := Inference.quantile Q β
  let b := Inference.quantile Q (1-β)
  let := poissonLaw_probability α
  have h := powerBeta_mle_limit hα hα2 s B hB
  have h' : TendstoInDistribution (fun n ω ↦ endpointScale α n * (B.estimate n ω - 1))
      atTop id (fun _ ↦ P) (Q : Measure ℝ) := by
    refine ⟨h.forall_aemeasurable,aemeasurable_id,?_⟩
    have hh := h.tendsto
    have he : (⟨(Q : Measure ℝ).map id,inferInstance⟩ : ProbabilityMeasure ℝ) = Q :=
      Subtype.ext Measure.map_id
    rw [he]
    exact hh
  have ha := poissonRootLaw_atomless hα hα2
  have hc := poissonRootLaw_continuous_cdf hα hα2
  have hm := Inference.quantile_masses Q hβ (by linarith) hc ha
  have hm' := Inference.quantile_masses Q (p := 1-β) (by linarith) (by linarith) hc ha
  have hab : a ≤ b := by
    apply (Inference.quantile_le_iff Q hβ (by linarith) b).mpr
    rw [Inference.cdf_quantile Q (by linarith) (by linarith) hc]
    linarith
  have hIo : (Q : Measure ℝ).real (Iio a) = β := by
    have he := measureReal_union (μ := (Q : Measure ℝ)) (s₁ := Iio a) (s₂ := Ici a)
      (by rw [← compl_Iio]; exact disjoint_compl_right) measurableSet_Ici
    rw [Iio_union_Ici,probReal_univ,hm.2] at he
    linarith
  have hI : (Q : Measure ℝ).real (Icc a b) = 1-2*β := by
    have he := measureReal_union (μ := (Q : Measure ℝ)) (s₁ := Iio a) (s₂ := Icc a b)
      (Set.disjoint_left.mpr fun x hx hy ↦ (not_lt_of_ge hy.1) hx) measurableSet_Icc
    rw [Iio_union_Icc_eq_Iic hab,hm'.1,hIo] at he
    linarith
  have ht := Inference.moving_interval h'
    (l := fun _ _ ↦ a) (u := fun _ _ ↦ b) (by rw [tendstoInMeasure_iff_dist]; intro ε hε; simp [hε.not_ge])
    (by rw [tendstoInMeasure_iff_dist]; intro ε hε; simp [hε.not_ge])
    (fun _ ↦ aemeasurable_const) (fun _ ↦ aemeasurable_const) (ha a) (ha b)
  rw [hI] at ht
  refine ht.congr' ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hpos : 0 < endpointScale α n := Real.rpow_pos_of_pos (Nat.cast_pos.mpr hn) _
  congr 1
  ext ω
  change (a ≤ endpointScale α n*(B.estimate n ω-1) ∧
    endpointScale α n*(B.estimate n ω-1) ≤ b) ↔
    (B.estimate n ω-b/endpointScale α n ≤ 1 ∧ 1 ≤ B.estimate n ω-a/endpointScale α n)
  rw [mul_comm (endpointScale α n), ← div_le_iff₀ hpos, ← le_div_iff₀ hpos]
  constructor <;> intro h <;> constructor <;> linarith [h.1,h.2]


/-- Uniform inverse-square count envelope on any shape range bounded
away from 2. This supplies the tail majorant for a continuity argument. -/
theorem boxMass_inverse_square_uniform {α b : ℝ} (hα : 1 < α) (hab : α ≤ b)
    (hb : b < 2) {j : ℕ} (hj : 0 < j) :
    (boxMass α j : ℝ)/(j:ℝ)^2 ≤ 4*(j:ℝ)^(b-3) := by
  let x : ℝ := j
  have hx : 0 < x := Nat.cast_pos.mpr hj
  have hx1 : 1 ≤ x := by
    change (1:ℝ) ≤ (j:ℝ)
    exact_mod_cast (Nat.one_le_iff_ne_zero.mpr hj.ne')
  have hp : 0 ≤ α-1 := by linarith
  calc
    _ ≤ α*(x+1)^(α-1)/x^2 :=
      div_le_div_of_nonneg_right (boxMass_upper hα j) (sq_nonneg x)
    _ ≤ 2*(2*x)^(α-1)/x^2 := by
      gcongr <;> linarith
    _ = (2 * 2^(α-1))*x^(α-3) := by
      rw [Real.mul_rpow (by norm_num) hx.le, ← Real.rpow_natCast x 2, ← mul_assoc,
        mul_div_assoc, ← Real.rpow_sub hx]
      congr 1
      congr 1
      push_cast
      ring
    _ ≤ 4*x^(b-3) := by
      have h2 : (2:ℝ)^(α-1) ≤ 2 := by
        calc
          _ ≤ (2:ℝ)^(1:ℝ) := Real.rpow_le_rpow_of_exponent_le (by norm_num) (by linarith)
          _ = _ := Real.rpow_one _
      have h3 : x^(α-3) ≤ x^(b-3) :=
        Real.rpow_le_rpow_of_exponent_le (x := x) hx1 (by linarith)
      gcongr
      linarith

theorem centeredCountTail_uniform_small {b : ℝ} (hb : b < 2) {ε : ℝ} (hε : 0 < ε) :
    ∃ M : ℕ, 0 < M ∧ ∀ {α : ℝ}, 1 < α → α ≤ b → ∀ R ≥ M,
      variance (centeredCountTail α M R) (poissonLaw α) < ε := by
  let f (j : ℕ) := 4*(j:ℝ)^(b-3)
  have hs : Summable f := (Real.summable_nat_rpow.mpr (by linarith : b-3 < -1)).mul_left 4
  have ht := hs.hasSum.tendsto_sum_nat
  obtain ⟨N,hN⟩ := eventually_atTop.mp ((Metric.tendsto_nhds.mp ht) (ε/2) (by positivity))
  let M := max N 1
  have hMN : N ≤ M := le_max_left _ _
  have hM : 0 < M := lt_of_lt_of_le zero_lt_one (le_max_right _ _)
  refine ⟨M,hM,?_⟩
  intro α hα hab R hR
  rw [(centeredCountTail_moments α M R).2.2]
  calc
    _ ≤ ∑ j ∈ Finset.Ico M R, f j :=
      Finset.sum_le_sum fun j hj ↦ boxMass_inverse_square_uniform hα hab hb
        (hM.trans_le (Finset.mem_Ico.mp hj).1)
    _ = (∑ j ∈ Finset.range R, f j) - ∑ j ∈ Finset.range M, f j :=
      Finset.sum_Ico_eq_sub _ hR
    _ < ε := by
      have h1 := hN R (hMN.trans hR)
      have h2 := hN M hMN
      rw [Real.dist_eq, abs_lt] at h1 h2
      linarith [h1.2,h2.1]

end Asymptotics.Endpoint
end
