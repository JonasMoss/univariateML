module

public import Asymptotics.Families.Disc2NegHyperMoments
public import Asymptotics.Families.Disc2NegHyperChart
import all Asymptotics.Families.Disc2NegHyperMoments
import all Asymptotics.Families.Disc2NegHyperExpansion
import all Asymptotics.Families.RateupHyperFaceScore
import Mathlib.Tactic

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.Disc2NegHyperRate
open Disc2NegHyperMoments
open RateupHyperFaceScore (cellQuad)

noncomputable def info (r p : ℝ) (h : ℝ×ℝ) :=
  orthInfoP r p*(h.1+(1-p)*h.2)^2+orthInfoT r p*h.2^2

theorem info_coercive {r p : ℝ} (hr : 0<r) (hp : p∈Ioo 0 1) :
    ∃ e : ℝ,0<e ∧ ∀ h : ℝ×ℝ,2*e*‖h‖^2 ≤ info r p h := by
  have hP : 0<orthInfoP r p := div_pos hr (mul_pos (sq_pos_of_pos hp.1) (sub_pos.mpr hp.2))
  have hT : 0<orthInfoT r p := div_pos (by positivity) (mul_pos (by norm_num) (sq_pos_of_pos hp.1))
  let d := min (orthInfoP r p) (orthInfoT r p)
  have hd : 0<d := lt_min hP hT
  refine ⟨d/6,by positivity,?_⟩
  intro h
  have hq0 : 0<1-p := sub_pos.mpr hp.2
  have hq1 : 1-p≤1 := by linarith [hp.1]
  have hh : ‖h‖^2≤h.1^2+h.2^2 := by
    rw [Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs]
    rcases le_total |h.1| |h.2| with H|H
    · rw [max_eq_right H,sq_abs]
      nlinarith [sq_nonneg h.1]
    · rw [max_eq_left H,sq_abs]
      nlinarith [sq_nonneg h.2]
  have hQ : (1-p)^2*h.2^2≤h.2^2 := by
    have H := pow_le_pow_left₀ hq0.le hq1 2
    exact (mul_le_mul_of_nonneg_right H (sq_nonneg _)).trans_eq (by ring)
  have hS : h.1^2≤2*(h.1+(1-p)*h.2)^2+2*h.2^2 := by
    nlinarith [sq_nonneg (h.1+2*(1-p)*h.2)]
  have hR : ‖h‖^2≤3*((h.1+(1-p)*h.2)^2+h.2^2) := by
    nlinarith [sq_nonneg (h.1+(1-p)*h.2)]
  unfold info
  have hp' := mul_le_mul_of_nonneg_right (min_le_left (orthInfoP r p) (orthInfoT r p)) (sq_nonneg (h.1+(1-p)*h.2))
  have ht' := mul_le_mul_of_nonneg_right (min_le_right (orthInfoP r p) (orthInfoT r p)) (sq_nonneg h.2)
  have hM := mul_le_mul_of_nonneg_left hR hd.le
  change 2*(d/6)*‖h‖^2≤_
  nlinarith

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def meanQuad {r : ℕ} {p : ℝ}
    (s : IIDSample P (NbinomRegular.law (par r p))) (n : ℕ) (ω : Ω) (h : ℝ×ℝ) :=
  empiricalMean s (fun y ↦ cellQuad (r+y) p r h) n ω

theorem meanQuad_tendsto {r : ℕ} (hr : 0<r) {p : ℝ} (hp : p∈Ioo 0 1)
    (s : IIDSample P (NbinomRegular.law (par r p))) (h : ℝ×ℝ) :
    ∀ᵐ ω ∂P,Tendsto (fun n ↦ meanQuad s n ω h) atTop (𝓝 (info r p h)) := by
  have H := s.empiricalMean_tendsto_ae Measurable.of_discrete (hessian_integrable r hr hp h.1 h.2)
  rw [hessian_identity r hr hp] at H
  exact H

theorem meanQuad_aemeasurable {r : ℕ} {p : ℝ}
    (s : IIDSample P (NbinomRegular.law (par r p))) (n : ℕ) (h : ℝ×ℝ) :
    AEMeasurable (fun ω ↦ meanQuad s n ω h) P := by
  unfold meanQuad empiricalMean
  change AEMeasurable (fun ω ↦ (n:ℝ)⁻¹ * ∑ i ∈ Finset.range n, cellQuad (r+s.obs i ω) p r h) P
  exact (Finset.aemeasurable_fun_sum _ (fun i _ ↦ (Measurable.of_discrete : Measurable (fun y : ℕ ↦ cellQuad (r+y) p r h)).comp_aemeasurable
    (s.law i).aemeasurable)).const_mul _

theorem meanQuad_basis {r : ℕ} {p : ℝ}
    (s : IIDSample P (NbinomRegular.law (par r p))) (n : ℕ) (ω : Ω) (h : ℝ×ℝ) :
    meanQuad s n ω h =
      meanQuad s n ω (1,0)*h.1^2+meanQuad s n ω (0,1)*h.2^2+
      (meanQuad s n ω (1,1)-meanQuad s n ω (1,0)-meanQuad s n ω (0,1))*h.1*h.2 := by
  unfold meanQuad empiricalMean cellQuad
  simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib,← Finset.sum_mul,← Finset.mul_sum,smul_eq_mul]
  ring

theorem info_basis (r p : ℝ) (h : ℝ×ℝ) :
    info r p h=info r p (1,0)*h.1^2+info r p (0,1)*h.2^2+
      (info r p (1,1)-info r p (1,0)-info r p (0,1))*h.1*h.2 := by
  unfold info
  ring

/-- The empirical negative Hessian has a fixed coercivity constant,
uniformly over directions, with failure probability tending to zero. -/
theorem curvature_event {r : ℕ} (hr : 0<r) {p : ℝ} (hp : p∈Ioo 0 1)
    (s : IIDSample P (NbinomRegular.law (par r p))) :
    ∃ ell : ℝ,0<ell ∧ ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, 0<n → ω∈G n → ∀ h : ℝ×ℝ,
        (n:ℝ)*ell*‖h‖^2≤∑ i : Fin n,cellQuad (r+s.obs i ω) p r h := by
  obtain ⟨ell,hell,hI⟩ := info_coercive (show (0:ℝ)<r by exact_mod_cast hr) hp
  let e (n : ℕ) (ω : Ω) (h : ℝ×ℝ) := meanQuad s n ω h-info r p h
  let F (n : ℕ) (ω : Ω) := 2*|e n ω (1,0)|+2*|e n ω (0,1)|+|e n ω (1,1)|
  have hFm (n : ℕ) : AEMeasurable (F n) P := by
    have he (h : ℝ×ℝ) := (meanQuad_aemeasurable s n h).sub_const (info r p h)
    exact ((continuous_abs.measurable.comp_aemeasurable (he (1,0))).const_mul 2).add
      ((continuous_abs.measurable.comp_aemeasurable (he (0,1))).const_mul 2) |>.add
      (continuous_abs.measurable.comp_aemeasurable (he (1,1)))
  have hFt : ∀ᵐ ω ∂P,Tendsto (fun n ↦ F n ω) atTop (𝓝 0) := by
    filter_upwards [meanQuad_tendsto hr hp s (1,0),meanQuad_tendsto hr hp s (0,1),
      meanQuad_tendsto hr hp s (1,1)] with ω h1 h2 h3
    have h1' := (h1.sub (tendsto_const_nhds (x:=info r p (1,0)))).abs.const_mul 2
    have h2' := (h2.sub (tendsto_const_nhds (x:=info r p (0,1)))).abs.const_mul 2
    have h3' := (h3.sub (tendsto_const_nhds (x:=info r p (1,1)))).abs
    simpa [F,e] using (h1'.add h2').add h3'
  have hFprob : TendstoInMeasure P F atTop (fun _ ↦ 0) :=
    tendstoInMeasure_of_tendsto_ae (fun n ↦ (hFm n).aestronglyMeasurable) hFt
  let G (n : ℕ) := {ω | F n ω<ell}
  have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    rw [tendstoInMeasure_iff_norm] at hFprob
    have H := hFprob ell hell
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro ω hω
    change ¬F n ω<ell at hω
    change ell≤‖F n ω-0‖
    rw [sub_zero]
    exact (le_of_not_gt hω).trans (by rw [Real.norm_eq_abs]; exact le_abs_self _)
  refine ⟨ell,hell,G,hG,?_⟩
  intro n ω hn hω h
  have hF : F n ω<ell := hω
  have hu : |h.1|≤‖h‖ := by rw [Prod.norm_def,Real.norm_eq_abs]; exact le_max_left _ _
  have hv : |h.2|≤‖h‖ := by rw [Prod.norm_def,Real.norm_eq_abs]; exact le_max_right _ _
  have hU : h.1^2≤‖h‖^2 := by rw [← sq_abs h.1]; exact pow_le_pow_left₀ (abs_nonneg _) hu 2
  have hV : h.2^2≤‖h‖^2 := by rw [← sq_abs h.2]; exact pow_le_pow_left₀ (abs_nonneg _) hv 2
  have hUV : |h.1*h.2|≤‖h‖^2 := by rw [abs_mul,pow_two]; exact mul_le_mul hu hv (abs_nonneg _) (norm_nonneg _)
  have he : meanQuad s n ω h-info r p h =
    e n ω (1,0)*h.1^2+e n ω (0,1)*h.2^2+
      (e n ω (1,1)-e n ω (1,0)-e n ω (0,1))*(h.1*h.2) := by
    rw [meanQuad_basis s n ω h,info_basis r p h]
    unfold e
    ring
  have hdiff : |meanQuad s n ω h-info r p h|≤F n ω*‖h‖^2 := by
    rw [he]
    refine (abs_add_le _ _).trans ?_
    have h1 : |e n ω (1,0)*h.1^2|≤|e n ω (1,0)| *‖h‖^2 := by
      rw [abs_mul,abs_of_nonneg (sq_nonneg h.1)]; gcongr
    have h2 : |e n ω (0,1)*h.2^2|≤|e n ω (0,1)| *‖h‖^2 := by
      rw [abs_mul,abs_of_nonneg (sq_nonneg h.2)]; gcongr
    have h3 : |(e n ω (1,1)-e n ω (1,0)-e n ω (0,1))*(h.1*h.2)|≤
        (|e n ω (1,1)|+|e n ω (1,0)|+|e n ω (0,1)|)*‖h‖^2 := by
      rw [abs_mul]
      have H := (abs_sub (e n ω (1,1)-e n ω (1,0)) (e n ω (0,1))).trans (add_le_add (abs_sub (e n ω (1,1)) (e n ω (1,0))) (le_refl |e n ω (0,1)|))
      exact mul_le_mul H hUV (abs_nonneg _) (by positivity)
    have H := (abs_add_le (e n ω (1,0)*h.1^2) (e n ω (0,1)*h.2^2))
    unfold F
    nlinarith [h1,h2,h3,H]
  have hQ : ell*‖h‖^2≤meanQuad s n ω h := by
    have H := hI h
    have H' := (abs_le.mp hdiff).1
    nlinarith [mul_le_mul_of_nonneg_right hF.le (sq_nonneg ‖h‖)]
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  unfold meanQuad empiricalMean at hQ
  rw [smul_eq_mul,← div_eq_inv_mul] at hQ
  have H := (le_div_iff₀ hnR).mp hQ
  rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ cellQuad (r+s.obs i ω) p r h) n]
  linarith

#print axioms curvature_event
end Asymptotics.Disc2NegHyperRate
end
