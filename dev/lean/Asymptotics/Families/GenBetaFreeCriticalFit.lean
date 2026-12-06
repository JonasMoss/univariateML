module

public import Asymptotics.Families.GenBetaFreeCriticalJoint

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.GenBetaFreeCriticalFit

open GenBetaPowerLocal GenBetaMoving GenBetaFreeNuisance GenBetaFreeMixedJoint
open GenBetaFreeCriticalJoint GenBetaFreeMixedClip GenBetaConditionalTransfer
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "r" => Endpoint.criticalRate

theorem clip_eq_probability {p : V} (hp : p∈GenBetaPowerLocal.domain) (ha : p 2=2)
    (e : Fin k ↪ Fin 3) (s : IIDSample P (physicalLaw 0 p)) (M : ℝ) (hM : 0<M) :
    Tendsto (fun n ↦ P {w | ∃ z : ℝ×F,‖z‖≤M ∧
      (clipped p e r n (data p s n w) z≠jointContrast p e r s n w z ∨
        ¬feasible p e r s n w z)}) atTop (𝓝 0) := by
  have H := clearance_probability hp.1 ha s M hM
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [Endpoint.criticalRate_atTop.eventually (eventually_gt_atTop
    (max (2*M) (max 2 (2*p 0)))),
    GenBetaConditionalFreeFit.clip_eq_uniform hp.1 e M] with n hn hclip
  have hr0 : 0<r n := by linarith [(le_max_left (2*M) (max 2 (2*p 0))).trans_lt hn]
  apply measure_mono
  rintro w ⟨z,hz,hbad⟩
  by_contra h
  have hz1 : |z.1|≤M := (le_max_left _ _).trans (by simpa [Prod.norm_def,Real.norm_eq_abs] using hz)
  have hz2 : ‖z.2‖≤M := (le_max_right _ _).trans (by simpa [Prod.norm_def] using hz)
  have hg (i : Fin n) : 1≤r n*transform (p 0) (s.obs i w)+z.1 := by
    have hh := lt_of_not_ge (fun h' ↦ h ⟨i,h'⟩ :
      ¬transform (p 0) (s.obs i w)≤(M+1)/r n)
    have H := (div_lt_iff₀ hr0).mp hh
    linarith [neg_abs_le z.1]
  have hu : |z.1/r n|≤1/2 := by
    rw [abs_div,abs_of_pos hr0]
    apply (div_le_iff₀ hr0).mpr
    linarith [(le_max_left (2*M) (max 2 (2*p 0))).trans_lt hn]
  have h2 : 2≤r n := (le_max_left (2:ℝ) _).trans ((le_max_right (2*M) _).trans hn.le)
  have hp2 : 2*p 0/1≤r n := by
    rw [div_one]
    exact (le_max_right (2:ℝ) _).trans ((le_max_right (2*M) _).trans hn.le)
  have H := clip_eq_on_clearance hp.1 e r s one_pos hr0 h2 hp2 hu hg (hclip z.2 hz2)
  exact hbad.elim (fun h ↦ h H.1) (fun h ↦ h H.2)

/-- Critical mixed-rate local maximum of the actual GenBeta likelihood
with arbitrary held/free nuisance coordinates, including free power. -/
theorem exists_joint_fit {p : V} (hp : p∈GenBetaPowerLocal.domain) (ha : p 2=2)
    (e : Fin k ↪ Fin 3) (s : IIDSample P (physicalLaw 0 p)) :
    ∃ m : ℕ→Ω→ℝ×F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        ((gaussianReal 0 (coefficient p)⁻¹.toNNReal).prod
          (multivariateGaussian 0 (freeInformation p e)⁻¹)) ∧
      Tendsto (fun n ↦ P {w | ¬IsLocalMax (jointContrast p e r s n w) (m n w)}) atTop (𝓝 0) ∧
      Tendsto (fun n ↦ P {w | ¬feasible p e r s n w (m n w)}) atTop (𝓝 0) := by
  have horacle := oracle_limit hp ha e s
  choose select hsel hmax using fun n ↦ SupportWindowSelector.exists_window_selector
    (clipped_continuous hp.1 e r n)
  let m n w := select n (data p s n w,oracle p hp.1 e s n w,1)
  have hm n : AEMeasurable (m n) P := (hsel n).comp_aemeasurable
    ((data_measurable hp.1 s n).prodMk ((horacle.forall_aemeasurable n).prodMk aemeasurable_const))
  obtain ⟨κ,hκ,hgap⟩ := quadratic_gap hp e s
  let L := jointContrast p e r s
  let C n w := clipped p e r n (data p s n w)
  have heq (M : ℝ) (hM : 0<M) : Tendsto (fun n ↦ P {w | ∃ z,‖z‖≤M ∧ C n w z≠L n w z}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds (clip_eq_probability hp ha e s M hM) (fun _ ↦ bot_le)
    exact fun n ↦ measure_mono (fun w ⟨z,hz,h⟩ ↦ ⟨z,hz,Or.inl h⟩)
  have hexp (M : ℝ) (hM : 0<M) (δ : ℝ) (hδ : 0<δ) :
      Tendsto (fun n ↦ P {w | ∃ z,‖z‖≤M ∧ δ≤|C n w z-quadratic p hp.1 e s n w z|}) atTop (𝓝 0) := by
    have H := (uniform_quadratic hp ha e s M δ hM hδ).add (heq M hM)
    simp only [add_zero] at H
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds H (fun _ ↦ bot_le)
    intro n
    apply le_trans (measure_mono (t:={w | ∃ z,‖z‖≤M ∧ δ≤|L n w z-quadratic p hp.1 e s n w z|} ∪
      {w | ∃ z,‖z‖≤M ∧ C n w z≠L n w z}) ?_) (measure_union_le _ _)
    rintro w ⟨z,hz,herr⟩
    by_cases h : C n w z=L n w z
    · left; exact ⟨z,hz,h ▸ herr⟩
    · right; exact ⟨z,hz,h⟩
  have H := SupportQuadraticSelection.selected_max_limit (P:=P) (L:=L) (C:=C) (Q:=quadratic p hp.1 e s)
    (o:=oracle p hp.1 e s) (m:=m) (boundedInProbability_of_limit horacle) hκ hgap hexp heq
    (fun n ↦ ae_of_all _ fun w ↦ hmax n (data p s n w) (oracle p hp.1 e s n w) 1 zero_lt_one)
  have hlim := limit_of_sub_tendstoInMeasure horacle hm H.1
  refine ⟨m,hm,hlim,H.2,?_⟩
  rw [tendsto_order]
  refine ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hT⟩ := boundedInProbability_of_limit hlim (η/2) hη2
  let M := R+1
  have hM : 0<M := by dsimp [M]; linarith
  have he := clip_eq_probability hp ha e s M hM
  filter_upwards [hT,he.eventually (Iio_mem_nhds hη2)] with n hT he
  have hs : {w | ¬feasible p e r s n w (m n w)} ⊆
    {w | R<‖m n w‖} ∪ {w | ∃ z : ℝ×F,‖z‖≤M ∧
      (C n w z≠L n w z ∨ ¬feasible p e r s n w z)} := by
    intro w hw
    by_cases h : R<‖m n w‖
    · exact Or.inl h
    · exact Or.inr ⟨m n w,(le_of_not_gt h).trans (by dsimp [M]; linarith),Or.inr hw⟩
  have hhalf : η/2+η/2=η := by rw [← two_mul,mul_comm,ENNReal.div_mul_cancel (by norm_num) (by simp)]
  exact (measure_mono hs).trans_lt ((measure_union_le _ _).trans_lt (hhalf ▸ ENNReal.add_lt_add hT he))

end Asymptotics.GenBetaFreeCriticalFit
