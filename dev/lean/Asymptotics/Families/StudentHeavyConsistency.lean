module

public import Asymptotics.Families.StudentCommon
import all Asymptotics.Families.StudentCommon

set_option linter.style.header false

/-! # Full ordinary-scale Student consistency, df>1

Use square-root likelihood ratios for compact separation. This avoids
requiring integrability of a normal competitor's log density under an
infinite-variance t truth.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal

namespace Asymptotics.StudentCommon

open Real
open Asymptotics.Face.StudentT (logDensity domain)

def heavyDomain : Set V := {p | 0 < p 2 ∧ p 2 < 1}

theorem heavyDomain_open : IsOpen heavyDomain :=
  (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 2)).inter
    (isOpen_lt (PiLp.continuous_apply 2 _ 2) continuous_const)

theorem heavyDomain_subset : heavyDomain ⊆ domain := fun _ hp ↦ ⟨hp.1.le,hp.2.le⟩

noncomputable def rootRatio (p : V) (x : ℝ) (q : V) :=
  exp ((logDensity x q-logDensity x p)/2)

theorem rootRatio_pos (p q : V) (x : ℝ) : 0 < rootRatio p x q := exp_pos _

theorem rootRatio_truth (p : V) (x : ℝ) : rootRatio p x p = 1 := by simp [rootRatio]

theorem rootRatio_sq (p q : V) (x : ℝ) :
    (rootRatio p x q)^2 = density q x/density p x := by
  unfold rootRatio density
  rw [pow_two,← exp_add,← exp_sub]
  congr 1
  ring

theorem rootRatio_eq_sqrt (p q : V) (x : ℝ) :
    rootRatio p x q = sqrt (density q x/density p x) := by
  rw [← rootRatio_sq,sqrt_sq (rootRatio_pos p q x).le]

theorem rootRatio_measurable (p q : V) : Measurable (fun x ↦ rootRatio p x q) :=
  continuous_exp.measurable.comp (((measurable_logDensity q).sub (measurable_logDensity p)).div_const 2)

theorem rootRatio_continuousOn (p : V) (x : ℝ) : ContinuousOn (rootRatio p x) domain := by
  exact (((Face.StudentT.logDensity_continuousOn x).sub continuousOn_const).div_const 2).rexp

theorem rootRatio_square_integrable {p q : V} (hq : q ∈ domain) :
    Integrable (fun x ↦ (rootRatio p x q)^2) (law p) := by
  rw [integrable_law_iff]
  apply (density_integrable hq).congr
  filter_upwards [] with x
  rw [rootRatio_sq]
  field_simp [show density p x ≠ 0 from (exp_pos _).ne']

theorem rootRatio_square_mean {p q : V} (hq : q ∈ domain) :
    (∫ x,(rootRatio p x q)^2 ∂law p) = 1 := by
  rw [integral_law]
  simp_rw [rootRatio_sq]
  have he : (fun x ↦ density p x*(density q x/density p x)) = density q := by
    funext x
    field_simp [show density p x ≠ 0 from (exp_pos _).ne']
  rw [he]
  exact Face.StudentT.density_integral hq

theorem rootRatio_integrable {p q : V} (hp : p ∈ domain) (hq : q ∈ domain) :
    Integrable (fun x ↦ rootRatio p x q) (law p) := by
  letI := law_isProbabilityMeasure hp
  apply ((integrable_const 1).add (rootRatio_square_integrable (p := p) hq)).mono'
    (rootRatio_measurable p q).aestronglyMeasurable
  filter_upwards [] with x
  change ‖rootRatio p x q‖ ≤ 1+(rootRatio p x q)^2
  rw [Real.norm_of_nonneg (rootRatio_pos p q x).le]
  nlinarith [sq_nonneg (rootRatio p x q-1)]

/-- A strict Hellinger comparison over the compactified shape chart. -/
theorem rootRatio_population_strict {p q : V} (hp : p ∈ domain) (hq : q ∈ domain)
    (hne : q ≠ p) : (∫ x,rootRatio p x q ∂law p) < 1 := by
  letI := law_isProbabilityMeasure hp
  let g (x : ℝ) := (rootRatio p x q-1)^2
  have hi : Integrable g (law p) := by
    have h := ((rootRatio_square_integrable (p := p) hq).sub
      ((rootRatio_integrable hp hq).const_mul 2)).add (integrable_const 1)
    apply h.congr
    filter_upwards [] with x
    change rootRatio p x q^2 - 2*rootRatio p x q+1 = (rootRatio p x q-1)^2
    ring
  have he : (∫ x,g x ∂law p) = 2*(1-∫ x,rootRatio p x q ∂law p) := by
    have h : g = fun x ↦ (rootRatio p x q)^2-2*rootRatio p x q+1 := by
      funext x; dsimp [g]; ring
    rw [h,integral_add] <;> try exact integrable_const _
    · rw [integral_sub (rootRatio_square_integrable hq) ((rootRatio_integrable hp hq).const_mul 2),
        integral_const_mul,rootRatio_square_mean hq]
      simp
      ring
    · exact (rootRatio_square_integrable hq).sub ((rootRatio_integrable hp hq).const_mul 2)
  have hpos : 0 < ∫ x,g x ∂law p := by
    by_contra! hz
    have hz' : (∫ x,g x ∂law p) = 0 :=
      le_antisymm hz (integral_nonneg fun x ↦ sq_nonneg _)
    have hae := (integral_eq_zero_iff_of_nonneg (fun x ↦ sq_nonneg _) hi).mp hz'
    have h1 : (fun x ↦ rootRatio p x q) =ᵐ[law p] fun _ ↦ 1 := by
      filter_upwards [hae] with x hx
      change (rootRatio p x q-1)^2 = 0 at hx
      exact sub_eq_zero.mp (mul_self_eq_zero.mp (by simpa only [pow_two] using hx))
    have hac : (volume : Measure ℝ) ≪ law p := fun A hA ↦ (law_null_iff p A).mp hA
    have hc : Continuous (fun x ↦ rootRatio p x q) :=
      (((continuous_logDensity q hq).sub (continuous_logDensity p hp)).div_const 2).rexp
    have hEq := (hc.ae_eq_iff_eq (μ := volume) continuous_const).mp (hac.ae_eq h1)
    apply hne
    apply identifiable hq hp
    intro x
    have hh := congrFun hEq x
    change exp ((logDensity x q-logDensity x p)/2) = 1 at hh
    have hh' := exp_injective (hh.trans exp_zero.symm)
    linarith
  rw [he] at hpos
  linarith

theorem inverse_sqrt_density_integrable {p : V} (hp : p ∈ heavyDomain) :
    Integrable (fun x ↦ (sqrt (density p x))⁻¹) (law p) := by
  rw [integrable_law_iff]
  apply (sqrt_density_integrable hp.1 hp.2).congr
  filter_upwards [] with x
  have hd : 0 < density p x := exp_pos _
  have hs := sqrt_pos_of_pos hd
  have he := sq_sqrt hd.le
  change sqrt (density p x) = density p x*(sqrt (density p x))⁻¹
  field_simp [hs.ne']
  nlinarith

theorem rootRatio_upper {p q : V} (x : ℝ) {B : ℝ} (hB : 0 ≤ B)
    (h : density q x ≤ B) :
    rootRatio p x q ≤ sqrt B*(sqrt (density p x))⁻¹ := by
  rw [rootRatio_eq_sqrt]
  have hd : 0 < density p x := exp_pos _
  change sqrt (density q x/density p x) ≤ _
  rw [sqrt_div (show 0 ≤ density q x from (exp_pos _).le),div_eq_mul_inv]
  exact mul_le_mul_of_nonneg_right (sqrt_le_sqrt h) (inv_nonneg.mpr (sqrt_nonneg _))

theorem rootRatio_log_bound (p q : V) (x : ℝ) :
    logDensity x q-logDensity x p ≤ 2*(rootRatio p x q-rootRatio p x p) := by
  have hh := log_le_sub_one_of_pos (rootRatio_pos p q x)
  rw [rootRatio_truth,rootRatio,log_exp] at *
  linarith

theorem rootRatio_exclusion_transfer {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : V}
    (sample : IIDSample P (law p)) {S : Set V} {δ : ℝ}
    (h : Excludes P (meanGap sample (rootRatio p) p) S δ) :
    Excludes P (meanGap sample logDensity p) S (2*δ) := by
  obtain ⟨G,hG,hE⟩ := h
  refine ⟨G,hG,fun n w hw q hq ↦ ?_⟩
  have h := hE n w hw q hq
  have hs : ∑ i ∈ Finset.range n, (logDensity (sample.obs i w) q-logDensity (sample.obs i w) p)
      ≤ ∑ i ∈ Finset.range n, 2*(rootRatio p (sample.obs i w) q-rootRatio p (sample.obs i w) p) :=
    Finset.sum_le_sum fun i _ ↦ rootRatio_log_bound p q _
  rw [← Finset.mul_sum,Finset.sum_sub_distrib,Finset.sum_sub_distrib] at hs
  have hb := mul_le_mul_of_nonneg_left hs (by positivity : 0 ≤ (n:ℝ)⁻¹)
  unfold meanGap empiricalMean at h ⊢
  simp only [smul_eq_mul]
  simp only [smul_eq_mul] at h
  nlinarith only [hb,h]

/-- Uniform compact separation at any ordinary-scale t truth of df>1.
The proof is valid even when the normal log-density is not integrable. -/
theorem compact_excludes_heavy {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p ∈ heavyDomain)
    (sample : IIDSample P (law p)) {K A : Set V}
    (hK : IsCompact K) (hA : IsCompact A) (hAK : A ⊆ K)
    (hKD : K ⊆ domain) (hpA : p ∉ A) :
    ∃ δ > (0:ℝ), Excludes P (meanGap sample logDensity p) A δ := by
  letI := law_isProbabilityMeasure (heavyDomain_subset hp)
  obtain ⟨R,hR⟩ := hK.isBounded.exists_norm_le
  obtain ⟨B,hB⟩ := Face.StudentT.global_logDensity_upper
  let C := exp (B+R)
  have hC : 0 < C := exp_pos _
  have hupper (x : ℝ) (q : V) (hq : q ∈ K) : density q x ≤ C := by
    apply exp_le_exp.mpr
    have hh := hB x q (hKD hq)
    have hn : 0 ≤ log (1+((x-q 0)*exp (-q 1))^2/2) :=
      log_nonneg (le_add_of_nonneg_right (div_nonneg (sq_nonneg _) (by norm_num)))
    have hnorm := (PiLp.norm_apply_le q 1).trans (hR q hq)
    rw [Real.norm_eq_abs] at hnorm
    change logDensity x q ≤ B+R
    linarith only [hh,hn,(abs_le.mp hnorm).1]
  obtain ⟨δ,hδ,hE⟩ := compact_excludes_of_continuous sample hA hAK hpA
    (rootRatio_measurable p p) (rootRatio_integrable (heavyDomain_subset hp) (heavyDomain_subset hp))
    (fun q _ ↦ rootRatio_measurable p q)
    (fun q hq ↦ rootRatio_integrable (heavyDomain_subset hp) (hKD hq))
    (fun x ↦ (rootRatio_continuousOn p x).mono hKD) (by
      intro q hq
      refine ⟨univ,fun x ↦ sqrt C*(sqrt (density p x))⁻¹,isOpen_univ,mem_univ q,
        (inverse_sqrt_density_integrable hp).const_mul _,?_⟩
      filter_upwards [] with x
      intro u hu
      exact rootRatio_upper x hC.le (hupper x u hu.1))
    (fun q hq hne ↦ by
      have h := rootRatio_population_strict (heavyDomain_subset hp) (hKD hq) hne
      simpa only [rootRatio_truth,integral_const,probReal_univ,one_smul] using h)
  exact ⟨2*δ,by positivity,rootRatio_exclusion_transfer sample hE⟩

theorem consistent_heavy_near {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p ∈ heavyDomain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    {slack : ℕ → Ω → ℝ} (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {w | ¬ (m.estimate n w ∈ domain ∧
      meanGap sample logDensity p n w (m.estimate n w) ≤ slack n w)}) atTop (𝓝 0)) :
    Consistent P m.estimate p := by
  letI := law_isProbabilityMeasure (heavyDomain_subset hp)
  obtain ⟨R,hR,hE⟩ := compact_exclusion_first hp.1 hp.2 sample
  let K := domain ∩ Metric.closedBall (0:V) R
  have hK : IsCompact K := (isCompact_closedBall _ _).inter_left Face.StudentT.domain_closed
  apply consistent_of_positive_excludes m (K := K) _ _ hs hfit
  · refine ⟨1,one_pos,hE.mono ?_ le_rfl⟩
    intro q hq
    exact ⟨hq.1,fun h ↦ hq.2 ⟨hq.1,h⟩⟩
  · intro ε hε
    let A := K ∩ {q : V | ε ≤ dist q p}
    have hA : IsCompact A := hK.inter_right
      (isClosed_le continuous_const (continuous_id.dist continuous_const))
    have hpA : p ∉ A := by
      intro h
      have hh : ε ≤ dist p p := h.2
      simp at hh
      linarith
    exact compact_excludes_heavy hp sample hK hA inter_subset_left inter_subset_left hpA

end Asymptotics.StudentCommon
