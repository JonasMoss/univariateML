module

public import Asymptotics.Families.GedRegularEnvelope
import Mathlib.Analysis.Calculus.ParametricIntegral

set_option linter.style.header false

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace

namespace Asymptotics.GedRegular

theorem continuous_tuple : Continuous tuple :=
  (PiLp.continuous_apply 2 _ 0).prodMk
    ((PiLp.continuous_apply 2 _ 1).prodMk (PiLp.continuous_apply 2 _ 2))

theorem density_pos (x : ℝ) (q : V) : 0 < density x q := exp_pos _

theorem density_measurable (q : V) : Measurable (fun x ↦ density x q) :=
  Ged.measurable_density (Ged.chart (tuple q))

theorem density_integral {q : V} (hq : q ∈ fullDomain) : (∫ x, density x q) = 1 :=
  Ged.integral_density (Ged.chart_mem hq)

theorem probability {q : V} (hq : q ∈ fullDomain) : IsProbabilityMeasure (law q) :=
  Ged.law_isProbabilityMeasure (Ged.chart_mem hq)

theorem density_integrable {q : V} (hq : q ∈ fullDomain) : Integrable (fun x ↦ density x q) :=
  Integrable.of_integral_ne_zero ((density_integral hq).trans_ne one_ne_zero)

theorem law_eq (q : V) : law q = volume.withDensity (fun x ↦ ENNReal.ofReal (density x q)) := rfl

theorem law_null_iff (q : V) (S : Set ℝ) : law q S = 0 ↔ volume S = 0 :=
  Ged.law_null_iff (Ged.chart (tuple q)) S

/-- Uniform exponential domination of the physical-coordinate densities
over a compact set of positive widths and fitted shapes at least one. -/
theorem compact_density_envelope {S : Set V} (hS : IsCompact S) (hdom : S ⊆ fullDomain) :
    ∃ C c : ℝ, 0 < C ∧ 0 < c ∧ ∀ x q, q ∈ S → density x q ≤ C*exp (-c*|x|) := by
  by_cases hn : S.Nonempty
  · let w (q : V) := (Ged.chart (tuple q)).2.1
    have hwc : Continuous w := continuous_fst.comp (continuous_snd.comp
      (Ged.continuous_chart.comp continuous_tuple))
    obtain ⟨q₀,hq₀,hmin⟩ := hS.exists_isMinOn hn hwc.continuousOn
    let a := w q₀
    have ha : 0 < a := (Ged.chart_mem (hdom hq₀)).1
    obtain ⟨B,hB,hbound⟩ := compact_abs_bound hS hwc.continuousOn
    obtain ⟨M,hM,hmb⟩ := compact_abs_bound hS (PiLp.continuous_apply 2 _ 0).continuousOn
    obtain ⟨g,hg,hGb⟩ := Ged.exists_normalizer_lower
    let D := -log (2*g*a)+1+M/B
    refine ⟨exp D,B⁻¹,exp_pos _,inv_pos.mpr (by linarith),?_⟩
    intro x q hq
    let t := Ged.chart (tuple q)
    have ht := Ged.chart_mem (hdom hq)
    have hwa : a ≤ t.2.1 := hmin hq
    have hwB : t.2.1 ≤ B := (le_abs_self _).trans (hbound q hq)
    have hloc : |t.1| ≤ M := hmb q hq
    have hG := hGb t.2.2 ht.2
    have hnormal : 2*g*a ≤ 2*t.2.1*Gamma (1+1/t.2.2) := by
      calc
        _ ≤ 2*g*t.2.1 := mul_le_mul_of_nonneg_left hwa (by positivity)
        _ = 2*t.2.1*g := by ring
        _ ≤ _ := mul_le_mul_of_nonneg_left hG (by linarith [ht.1])
    have hlog := log_le_log (show 0 < 2*g*a by positivity) hnormal
    have hres : |x|-M ≤ |x-t.1| := by
      have hh := abs_sub_le x t.1 0
      simp only [sub_zero] at hh
      linarith
    have hdiv : (|x|-M)/B ≤ |x-t.1|/t.2.1 :=
      (div_le_div_of_nonneg_right hres (by linarith)).trans
      (div_le_div_of_nonneg_left (abs_nonneg _) ht.1 hwB)
    have hloss := Ged.linear_loss (div_nonneg (abs_nonneg (x-t.1)) ht.1.le) ht.2
    have hll : logDensity x q ≤ D-B⁻¹*|x| := by
      change Ged.logDensity x t ≤ _
      unfold Ged.logDensity D
      rw [sub_div] at hdiv
      rw [div_eq_mul_inv |x| B] at hdiv
      linarith only [hlog,hdiv,hloss]
    rw [density,← exp_add]
    exact exp_le_exp.mpr (by linarith only [hll])
  · exact ⟨1,1,one_pos,one_pos,fun x q hq ↦ (hn ⟨q,hq⟩).elim⟩

theorem weighted_exp_integrable (c : ℝ) (hc : 0 < c) (N : ℕ) :
    Integrable (fun x : ℝ ↦ (1+|x|)^N*exp (-c*|x|)) := by
  have h := (Burr.integrable_abs_pow_exp 0 hc).add (Burr.integrable_abs_pow_exp N hc)
  have hi : Integrable (fun x : ℝ ↦ (2:ℝ)^N*((1+|x|^N)*exp (-c*|x|))) := by
    convert h.const_mul ((2:ℝ)^N) using 1
    funext x
    simp [pow_zero]
    ring
  apply hi.mono' (by fun_prop)
  filter_upwards [] with x
  rw [Real.norm_of_nonneg (by first | positivity | exact mul_nonneg (density_pos x p).le (by positivity))]
  have hx : (1+|x|)^N ≤ 2^N*(1+|x|^N) := by
    by_cases h : |x| ≤ 1
    · exact (pow_le_pow_left₀ (by positivity) (by linarith : 1+|x| ≤ 2) N).trans
        (by nlinarith [show 0 ≤ (2:ℝ)^N*|x|^N by positivity])
    · have h' : 1+|x| ≤ 2*|x| := by linarith
      refine (pow_le_pow_left₀ (by positivity) h' N).trans ?_
      rw [mul_pow]
      nlinarith [show 0 ≤ (2:ℝ)^N by positivity]
  calc
    _ ≤ (2^N*(1+|x|^N))*exp (-c*|x|) := mul_le_mul_of_nonneg_right hx (exp_pos _).le
    _ = _ := by ring

theorem power_integrable {p : V} (hp : p ∈ fullDomain) (N : ℕ) :
    Integrable (fun x : ℝ ↦ (1+|x|)^N) (law p) := by
  obtain ⟨C,c,hC,hc,h⟩ := compact_density_envelope (S := {p}) isCompact_singleton
    (singleton_subset_iff.mpr hp)
  rw [law_eq,integrable_withDensity_iff_integrable_smul' (density_measurable p).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (density_pos _ p).le,smul_eq_mul]
  apply ((weighted_exp_integrable c hc N).const_mul C).mono'
    ((density_measurable p).mul (by fun_prop : Measurable (fun x : ℝ ↦ (1+|x|)^N))).aestronglyMeasurable
  filter_upwards [] with x
  rw [Real.norm_of_nonneg (by first | positivity | exact mul_nonneg (density_pos x p).le (by positivity))]
  calc
    _ ≤ (C*exp (-c*|x|))*(1+|x|)^N :=
      mul_le_mul_of_nonneg_right (h x p (by simp)) (by positivity)
    _ = _ := by ring

def parameter (p : V) (hp : p ∈ domain) : InteriorPoint V :=
  ⟨domain,domain_open,p,hp⟩

theorem local_envelopes {p : V} (hp : p ∈ domain) (hv : 2 < p 2) :
    ∃ r > (0:ℝ), Metric.closedBall p r ⊆ {q : V | 0 < q 1 ∧ 2 < q 2} ∧
      ∃ C c B : ℝ, ∃ N : ℕ, 0 < C ∧ 0 < c ∧ 0 < B ∧
        (∀ x q, q ∈ Metric.closedBall p r → density x q ≤ C*exp (-c*|x|)) ∧
        (∀ x q, q ∈ Metric.closedBall p r →
          ‖hessian x q‖ ≤ B*(1+|x|)^N ∧ ‖gradient x q‖^2 ≤ B*(1+|x|)^N) := by
  obtain ⟨r,hr,hball⟩ := Metric.mem_nhds_iff.mp
    (smoothDomain_open.mem_nhds (show p ∈ {q : V | 0 < q 1 ∧ 2 < q 2} from ⟨hp.1,hv⟩))
  have hsub : Metric.closedBall p (r/2) ⊆ {q : V | 0 < q 1 ∧ 2 < q 2} :=
    (Metric.closedBall_subset_ball (by linarith)).trans hball
  have hK : IsCompact (Metric.closedBall p (r/2)) := isCompact_closedBall _ _
  obtain ⟨C,c,hC,hc,hD⟩ := compact_density_envelope hK
    (fun q hq ↦ show 0 < q 1 ∧ 1 ≤ q 2 from ⟨(hsub hq).1,by linarith [(hsub hq).2]⟩)
  obtain ⟨B,hB,N,hE⟩ := compact_derivative_envelopes hK hsub
  exact ⟨r/2,half_pos hr,hsub,C,c,B,N,hC,hc,hB,hD,hE⟩

theorem localLikelihood {p : V} (hp : p ∈ domain) (hv : 2 < p 2) :
    Nonempty (LocalLikelihood (ν := law p) (parameter p hp) logDensity gradient hessian) := by
  obtain ⟨r,hr,hball,C,c,B,N,hC,hc,hB,hD,hE⟩ := local_envelopes hp hv
  have hsub : Metric.closedBall p r ⊆ domain :=
    fun q hq ↦ ⟨(hball hq).1,by linarith [(hball hq).2]⟩
  refine ⟨⟨r,hr,hsub,fun x q hq ↦ log_deriv x (hsub hq),
    fun x q hq ↦ gradient_deriv x (hsub hq) (hball hq).2,
    fun x q hq ↦ (hessian_continuousAt x (hsub hq) (hball hq).2).continuousWithinAt,
    fun q hq ↦ hessian_measurable (hsub hq) (hball hq).2,
    fun x ↦ B*(1+|x|)^N,?_,fun x q hq ↦ (hE x q hq).1⟩⟩
  exact (power_integrable (toFull hp) N).const_mul B

end Asymptotics.GedRegular
end
