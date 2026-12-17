module

public import Asymptotics.Families.HalfTMinFinite
public import Asymptotics.Families.HalfTMinScale
public import Asymptotics.Families.HalfTMinFiniteGlobalMin
import Asymptotics.Wald.BlocksEnvelope
public import Asymptotics.Families.StudentSmallDfConfine
import all Asymptotics.Threshold.JumpReduction

set_option linter.style.header false

/-!
# Global confinement at finite half-Student truths

All feasible competitors beating the truth concentrate, including at
the Cauchy bound. At equal endpoints folding preserves the full Student
Hellinger affinity. Moving a candidate endpoint to the left reduces
the density throughout the true support. Moving it strictly to the
right violates feasibility with probability tending to one.

## Deviations

The bound is simultaneous over the unrestricted closure, so also holds
under a scale constraint containing the truth. The benchmark log
likelihood is integrable. Competing normal log densities need no moment
assumption under the heavy-tailed truth.
-/

public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.HalfTMin
open Threshold StudentCommon
open Face.StudentT (domain logDensity logDensity_continuousOn domain_closed global_logDensity_upper)

variable {μ σ ν : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

local notation "D" => jumpLaw μ (htDensity μ σ ν)
local notation "p₀" => finitePoint μ σ ν

private theorem finite_domain (hν : 1 ≤ ν) : p₀ ∈ domain :=
  ⟨inv_nonneg.mpr (by linarith), inv_le_one_of_one_le₀ hν⟩

private theorem finite_log_integrable (hσ : 0 < σ) (hν : 1 ≤ ν) :
    Integrable (fun x ↦ logDensity x p₀) D := by
  have hν' : 0 < ν := by linarith
  exact finite_integrable hσ hν' (StudentSmallDf.logarithm_integrable_truth
    (show 0 < p₀ 2 from inv_pos.mpr hν'))

private theorem reflected_log {p : V} (hm : p 0 = μ) (x : ℝ) :
    logDensity (2 * μ - x) p = logDensity x p := by
  simp only [logDensity, hm, show 2 * μ - x - μ = -(x - μ) by ring, neg_mul, neg_sq]

private theorem location_strict {q : V} (hq : q ∈ domain) (hl : q 0 < μ)
    {x : ℝ} (hx : μ < x) :
    logDensity x q < logDensity x (WithLp.toLp 2 ![μ, q 1, q 2]) := by
  have h₂ : ((x - μ) * exp (-q 1)) ^ 2 < ((x - q 0) * exp (-q 1)) ^ 2 :=
    pow_lt_pow_left₀ (mul_lt_mul_of_pos_right (sub_lt_sub_left hl _) (exp_pos _))
      (mul_nonneg (sub_nonneg.mpr hx.le) (exp_pos _).le) (by decide)
  simp only [logDensity, Matrix.cons_val_zero, Matrix.cons_val_one,
    Matrix.cons_val_two, Matrix.head_cons, Matrix.tail_cons]
  split
  · linarith
  · rename_i h0
    have hpos := lt_of_le_of_ne hq.1 (Ne.symm h0)
    gcongr

/-- The Hellinger comparison also holds for thresholds strictly below
the true threshold. No second moment is used in this step. -/
theorem finite_affinity_lt (hσ : 0 < σ) (hν : 1 ≤ ν) {q : V} (hq : q ∈ domain)
    (hl : q 0 ≤ μ) (hne : q ≠ p₀) :
    (∫ x, rootRatio p₀ x q ∂D) < 1 := by
  have hν' : 0 < ν := by linarith
  let := finite_probability hσ hν' μ
  let u : V := WithLp.toLp 2 ![μ, q 1, q 2]
  have hu : u ∈ domain := hq
  have hp : p₀ ∈ domain := finite_domain hν
  have hi := finite_integrable hσ hν' (rootRatio_integrable hp hq)
  have he (x : ℝ) : rootRatio p₀ (2 * μ - x) u = rootRatio p₀ x u := by
    rw [rootRatio, rootRatio, reflected_log (μ := μ) (p := u) rfl,
      reflected_log (μ := μ) (p := p₀) rfl]
  have hs : ∀ᵐ x ∂D, μ < x :=
    (withDensity_absolutelyContinuous _ _).ae_le (ae_restrict_mem measurableSet_Ioi)
  have hu' (h : u ≠ p₀) : (∫ x, rootRatio p₀ x u ∂D) < 1 := by
    rw [finite_even_integral hσ hν' (rootRatio_integrable hp hu) he]
    exact rootRatio_population_strict hp hu h
  rcases hl.eq_or_lt with h | h
  · have heq : q = u := by
      ext i
      fin_cases i
      · exact h
      · rfl
      · rfl
    rw [heq] at hne ⊢
    exact hu' hne
  have hlt : ∀ᵐ x ∂D, rootRatio p₀ x q < rootRatio p₀ x u := by
    filter_upwards [hs] with x hx
    exact exp_lt_exp.mpr (div_lt_div_of_pos_right (sub_lt_sub_right
      (location_strict hq h hx) _) (by norm_num))
  by_cases h : u = p₀
  · have hpos : ∀ᵐ x ∂D, 0 < 1 - rootRatio p₀ x q := by
      simpa only [h, rootRatio_truth, sub_pos] using hlt
    have hd := (integrable_const (1 : ℝ)).sub hi
    have hg : 0 < ∫ x, 1 - rootRatio p₀ x q ∂D := by
      have hn : 0 ≤ᵐ[D] (fun x ↦ 1 - rootRatio p₀ x q) := hpos.mono fun _ hx ↦ hx.le
      apply lt_of_le_of_ne (integral_nonneg_of_ae hn)
      intro heq
      have hz := (integral_eq_zero_iff_of_nonneg_ae hn hd).mp heq.symm
      obtain ⟨x, hx, hzero⟩ := (hpos.and hz).exists
      exact hx.ne' hzero
    rw [integral_sub (integrable_const 1) hi, integral_const, probReal_univ, one_smul] at hg
    exact sub_pos.mp hg
  exact (integral_mono_ae hi (finite_integrable hσ hν' (rootRatio_integrable hp hu))
    (hlt.mono fun _ hx ↦ hx.le)).trans_lt (hu' h)


private theorem finite_local_excludes (hσ : 0 < σ) (hν : 1 ≤ ν)
    (s : IIDSample P D) {K : Set V} (hKD : K ⊆ domain)
    {R : ℝ} (hKR : ∀ p ∈ K, ‖p‖ ≤ R)
    {q : V} (hq : q ∈ K) (hl : q 0 ≤ μ) (hne : q ≠ p₀) :
    ∃ U : Set V, IsOpen U ∧ q ∈ U ∧
      ∃ δ > 0, Excludes P (meanGap s logDensity p₀) (K ∩ U) δ := by
  have hν' : 0 < ν := by linarith
  let := finite_probability hσ hν' μ
  have hi := finite_log_integrable (μ := μ) hσ hν
  have hi' := finite_integrable hσ hν'
    (rootRatio_integrable (finite_domain (μ := μ) (σ := σ) hν) (hKD hq))
  let g (x : ℝ) := logDensity x p₀ + 2 * (rootRatio p₀ x q - 1)
  have hm : Measurable g := (measurable_logDensity p₀).add
    (measurable_const.mul ((rootRatio_measurable p₀ q).sub measurable_const))
  have hgi : Integrable g D := hi.add ((hi'.sub (integrable_const 1)).const_mul 2)
  have hgap : (∫ x, g x ∂D) < ∫ x, logDensity x p₀ ∂D := by
    unfold g
    have hai : Integrable (fun x ↦ 2 * (rootRatio p₀ x q - 1)) D :=
      (hi'.sub (integrable_const 1)).const_mul 2
    rw [integral_add hi hai,
      integral_const_mul, integral_sub hi' (integrable_const 1),
      integral_const, probReal_univ, one_smul]
    linarith [finite_affinity_lt hσ hν (hKD hq) hl hne]
  obtain ⟨B,hB⟩ := global_logDensity_upper
  have hub (x : ℝ) (p : V) (hp : p ∈ K) : logDensity x p ≤ B + R := by
    have hb : |p 1| ≤ R := (PiLp.norm_apply_le p 1).trans (hKR p hp)
    have hn := log_nonneg (show 1 ≤ 1 + ((x-p 0)*exp (-p 1))^2/2 by
      linarith [sq_nonneg ((x-p 0)*exp (-p 1))])
    linarith [(abs_le.mp hb).1, hB x p (hKD hp)]
  have hlim (x : ℝ) (ε : ℝ) (hε : 0 < ε) : ∃ W ∈ 𝓝 q,
      ∀ p ∈ K ∩ id ⁻¹' W, logDensity x p ≤ g x + ε := by
    have hb := rootRatio_log_bound p₀ q x
    rw [rootRatio_truth] at hb
    have h : ∀ᶠ z in 𝓝[K] q, logDensity x z < g x + ε :=
      ((logDensity_continuousOn x).mono hKD q hq).eventually
        (Iio_mem_nhds (by unfold g; linarith))
    refine ⟨{z | z ∈ K → logDensity x z < g x + ε}, eventually_nhdsWithin_iff.mp h, ?_⟩
    exact fun z hz ↦ (hz.2 hz.1).le
  obtain ⟨U, f, ho, hu, hfm, hfi, hb, hfg⟩ :=
    exists_integrable_neighborhood_envelope (domain := K) (embed := id) (L := logDensity)
      (fun p _ ↦ measurable_logDensity p) (fun x ↦ (logDensity_continuousOn x).mono hKD)
      hm hgi (integrable_const (B + R)) (ae_of_all _ hub) (ae_of_all _ hlim) hgap
  exact ⟨U, ho, hu, excludes_of_envelope s (measurable_logDensity p₀) hi hfm hfi hb hfg⟩

/-- Uniform over all competing feasible candidates, including the normal
face, for any finite truth down to and including one degree of freedom. -/
theorem finite_confine (hσ : 0 < σ) (hν : 1 ≤ ν)
    (s : IIDSample P D) {ε : ℝ} (hε : 0 < ε) :
    Tendsto (fun n ↦ P {ω | ¬ ∀ p ∈ feasible n (fun i ↦ s.obs i ω),
      objective n (fun i ↦ s.obs i ω) p₀ ≤
      objective n (fun i ↦ s.obs i ω) p → dist p p₀ < ε}) atTop (𝓝 0) := by
  classical
  have hν' : 0 < ν := by linarith
  let := finite_probability hσ hν' μ
  let : NullSingletonClass D := by unfold jumpLaw; infer_instance
  obtain ⟨R, _, G, hG, hg⟩ := scale_confine_atomless s
    (measurable_logDensity p₀) (finite_log_integrable hσ hν)
  let K := (domain ∩ Metric.closedBall (0 : V) R) ∩ (Metric.ball p₀ ε)ᶜ
  have hK : IsCompact K := ((isCompact_closedBall (0 : V) R).inter_left
    domain_closed).inter_right Metric.isOpen_ball.isClosed_compl
  have hKD : K ⊆ domain := fun _ hp ↦ hp.1.1
  have hKR (p : V) (hp : p ∈ K) : ‖p‖ ≤ R := by
    simpa only [Metric.mem_closedBall, dist_zero_right] using hp.1.2
  let C (n : ℕ) (ω : Ω) (p : V) : ℝ :=
    if 0 < n ∧ p ∈ feasible n (fun i ↦ s.obs i ω) then meanGap s logDensity p₀ n ω p else 1
  have localExcl (q : K) : ∃ U : Set V, IsOpen U ∧ q.val ∈ U ∧
      ∃ δ > 0, Excludes P C (K ∩ U) δ := by
    rcases le_or_gt (q.val 0) μ with hl | hl
    · have hne : q.val ≠ p₀ := fun he ↦ q.prop.2 (he.symm ▸ Metric.mem_ball_self hε)
      obtain ⟨U, ho, hu, δ, hδ, H, hH, hh⟩ :=
        finite_local_excludes hσ hν s hKD hKR q.prop hl hne
      refine ⟨U, ho, hu, min δ (1 / 2), lt_min hδ (by norm_num), H, hH, ?_⟩
      intro n ω hw p hp
      unfold C
      split
      · exact (min_le_left _ _).trans_lt (hh n ω hw p hp)
      · exact (min_le_right _ _).trans_lt (by norm_num)
    obtain ⟨a, ha, haq⟩ := exists_between hl
    have ho : IsOpen {p : V | a < p 0} :=
      isOpen_lt continuous_const (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0)
    refine ⟨_, ho, haq, 1 / 2, by norm_num,
      fun n ↦ {ω | a - μ < |sampleMin s n ω - μ|}ᶜ, ?_, ?_⟩
    · simpa only [compl_compl] using finite_min_near hσ hν s (sub_pos.mpr ha)
    intro n ω hw p hp
    unfold C
    split
    · rename_i h
      have hm := (lt_sampleMin_iff s h.1 ω a).mpr
        (fun i hi ↦ lt_of_lt_of_le hp.2 (h.2.2 i hi))
      exact (hw ((sub_lt_sub_right hm μ).trans_le (le_abs_self _))).elim
    · norm_num
  choose U ho hu he using localExcl
  obtain ⟨F,hF⟩ := hK.elim_finite_subcover U ho
    (fun p hp ↦ mem_iUnion.mpr ⟨⟨p,hp⟩, hu _⟩)
  obtain ⟨δ,hδ,H,hH,hh⟩ := excludes_finite (P := P) F (fun i ↦ K ∩ U i) (fun i _ ↦ he i)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa using hG.add hH) (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  refine (measure_mono ?_).trans (measure_union_le _ _)
  intro ω hw
  by_contra h
  obtain ⟨hwG,hwH⟩ : ω ∈ G n ∩ H n := by simpa using h
  apply hw
  intro p hp hw'
  by_contra hout
  have hpr : p ∈ Metric.closedBall (0 : V) R := by
    simpa only [Metric.mem_closedBall, dist_zero_right] using hg n ω hwG p hp hw'
  have hpk : p ∈ K := ⟨⟨hp.1, hpr⟩, hout⟩
  obtain ⟨i,hi⟩ := mem_iUnion.mp (hF hpk)
  obtain ⟨hiF,hip⟩ := mem_iUnion.mp hi
  have hgap := hh n ω hwH p (mem_iUnion.mpr ⟨i, mem_iUnion.mpr ⟨hiF,hpk,hip⟩⟩)
  simp only [C, ite_eq_left (And.intro hn hp), meanGap, empiricalMean, smul_eq_mul] at hgap
  unfold objective at hw'
  exact (sub_nonpos.mpr (mul_le_mul_of_nonneg_left hw'
    (inv_nonneg.mpr (Nat.cast_nonneg n : (0 : ℝ) ≤ n)))).not_gt (hδ.trans hgap)

#print axioms finite_affinity_lt
#print axioms finite_confine

end Asymptotics.HalfTMin
end
