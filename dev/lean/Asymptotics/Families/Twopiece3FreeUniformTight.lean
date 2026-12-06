module
public import Asymptotics.Families.Twopiece3FreeUniformRate
public import Asymptotics.Families.Twopiece3FreeUniformCoordinates

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece3FreeUniformTight
open Threshold UnivariateML.TwoPieceGED

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {μ ρ : ℝ}

noncomputable def coordinates (n : ℕ) (μ ρ m b v : ℝ) :=
  ((n:ℝ)*(m-μ),(n:ℝ)*log (b/ρ),(n:ℝ)/v)

/-- Uniform joint n-rate localization in centre, natural log-width and
reciprocal shape for every competitive width-maximizing finite fit.
Both the mean-held and the all-free feasible sets are covered. -/
theorem competitive_coordinates_tight (hρ : 0<ρ)
    (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) :
    ∀ η : ℝ≥0∞, 0<η → ∃ K>0, ∀ᶠ n : ℕ in atTop,
      P {w | ∃ m b v : ℝ, 0<b ∧ 1≤v ∧
        0≤kernelLogLik v (fun i : Fin n ↦ s.obs i w) m b+(n:ℝ)*log (2*ρ) ∧
        (∀ a>0,kernelLogLik v (fun i : Fin n ↦ s.obs i w) m a≤
          kernelLogLik v (fun i : Fin n ↦ s.obs i w) m b) ∧
        K<‖coordinates n μ ρ m b v‖}<η := by
  intro η hη
  let e := min η 1/2
  have he : 0<e := ENNReal.div_pos (lt_min hη one_pos).ne' (by norm_num)
  obtain ⟨B0,hB0,hshape⟩ := Twopiece3FreeUniformRate.reciprocal_shape_tight hρ s e he
  let B := max 1 B0
  have hB : 1≤B := le_max_left _ _
  have hBp : 0<B := zero_lt_one.trans_le hB
  have hab : μ-ρ<μ+ρ := by linarith
  let _ := isProbabilityMeasure_expMeasure (one_div_pos.mpr (sub_pos.mpr hab))
  have hlim := uniform_joint_limit hab s
  obtain ⟨R,hR,hend⟩ := boundedInProbability_of_limit hlim e he
  let K := max (R+2*ρ*(B+B*log B)) (max B (2*R/ρ+B*log B))
  have hK : 0<K := hBp.trans_le ((le_max_left B _).trans (le_max_right _ _))
  refine ⟨K,hK,?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ),hshape,hend,
    tendsto_natCast_atTop_atTop.eventually (eventually_gt_atTop (max (2*R/ρ) (B+B*log B)))] with n hn hS hE hnlarge
  let L := {w | ∃ m b v : ℝ, 0<b ∧ 1≤v ∧ v≤(n:ℝ)/B0 ∧
    0≤kernelLogLik v (fun i : Fin n ↦ s.obs i w) m b+(n:ℝ)*log (2*ρ)}
  let H := {w | R<‖((n:ℝ)*(sampleMin s n w-(μ-ρ)),(n:ℝ)*(μ+ρ-sampleMax s n w))‖}
  have hsub : {w | ∃ m b v : ℝ, 0<b ∧ 1≤v ∧
        0≤kernelLogLik v (fun i : Fin n ↦ s.obs i w) m b+(n:ℝ)*log (2*ρ) ∧
        (∀ a>0,kernelLogLik v (fun i : Fin n ↦ s.obs i w) m a≤
          kernelLogLik v (fun i : Fin n ↦ s.obs i w) m b) ∧
        K<‖coordinates n μ ρ m b v‖}⊆L∪H := by
    rintro w ⟨m,b,v,hb,hv,hcomp,hmax,hbad⟩
    by_contra! hnot
    have hnl : w∉L := fun h ↦ hnot (Or.inl h)
    have hnh : w∉H := fun h ↦ hnot (Or.inr h)
    have hnv : (n:ℝ)/B0<v := by
      by_contra! h
      exact hnl ⟨m,b,v,hb,hv,h,hcomp⟩
    have hvp := zero_lt_one.trans_le hv
    have hτ : (n:ℝ)/v≤B := by
      have h := (div_lt_iff₀ hB0).mp hnv
      exact ((div_lt_iff₀ hvp).2 (by simpa only [mul_comm] using h)).le.trans (le_max_right _ _)
    have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    have hbound : ‖((n:ℝ)*(sampleMin s n w-(μ-ρ)),(n:ℝ)*(μ+ρ-sampleMax s n w))‖≤R := le_of_not_gt hnh
    have hl : (n:ℝ)*(sampleMin s n w-(μ-ρ))≤R :=
      (le_abs_self _).trans ((norm_fst_le _).trans hbound)
    have hh : (n:ℝ)*(μ+ρ-sampleMax s n w)≤R :=
      (le_abs_self _).trans ((norm_snd_le _).trans hbound)
    obtain ⟨_,⟨i,hi⟩,⟨j,hj⟩⟩ := Twopiece2MovingUniformGeometry.extreme_witness s hn w
    have hL : ∃ i : Fin n,s.obs i w≤μ-ρ+R/n := by
      refine ⟨i,?_⟩
      rw [hi]
      have h := (le_div_iff₀' hn').2 hl
      linarith
    have hH : ∃ i : Fin n,μ+ρ-R/n≤s.obs i w := by
      refine ⟨j,?_⟩
      rw [hj]
      have h := (le_div_iff₀' hn').2 hh
      linarith
    obtain ⟨hm,hw⟩ := Twopiece3FreeUniformCoordinates.coordinate_bounds hn
      (fun i : Fin n ↦ s.obs i w) hρ hB hR
      ((le_max_left _ _).trans_lt hnlarge) ((le_max_right _ _).trans hnlarge.le)
      hb hvp hτ hL hH hcomp hmax
    have hnrm : ‖coordinates n μ ρ m b v‖≤K := by
      unfold coordinates
      simp only [Prod.norm_def,Prod.fst,Prod.snd,Real.norm_eq_abs,abs_mul,
        abs_of_nonneg hn'.le,abs_of_nonneg (div_nonneg hn'.le hvp.le)]
      apply max_le
      · exact hm.trans (le_max_left _ _)
      · apply max_le
        · exact hw.trans (le_max_right _ _)
        · exact hτ.trans ((le_max_left B _).trans (le_max_right _ _))
    exact (not_lt_of_ge hnrm) hbad
  refine (measure_mono hsub).trans_lt ((measure_union_le _ _).trans_lt ?_)
  have h := ENNReal.add_lt_add hS hE
  refine h.trans_le ?_
  rw [← two_mul,ENNReal.mul_div_cancel (by norm_num) (by norm_num)]
  exact min_le_left _ _

/-- Rate theorem for measurable finite competitive fits. The fitting event
requires only width maximization and competition with the true uniform,
not joint shape and location maximization. -/
theorem finite_fit_rate (hρ : 0<ρ)
    (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ)))
    (m : EstimatorSequence Ω (ℝ×ℝ×ℝ))
    (hfit : Tendsto (fun n ↦ P {w | ¬ (0<(m.estimate n w).2.1 ∧ 1≤(m.estimate n w).2.2 ∧
      0≤kernelLogLik (m.estimate n w).2.2 (fun i : Fin n ↦ s.obs i w) (m.estimate n w).1 (m.estimate n w).2.1+
        (n:ℝ)*log (2*ρ) ∧
      ∀ a>0,kernelLogLik (m.estimate n w).2.2 (fun i : Fin n ↦ s.obs i w) (m.estimate n w).1 a≤
        kernelLogLik (m.estimate n w).2.2 (fun i : Fin n ↦ s.obs i w) (m.estimate n w).1 (m.estimate n w).2.1)}) atTop (𝓝 0)) :
    BoundedInProbability P (fun n w ↦ coordinates n μ ρ (m.estimate n w).1 (m.estimate n w).2.1
      (m.estimate n w).2.2) := by
  intro η hη
  let e := min η 1/2
  have he : 0<e := ENNReal.div_pos (lt_min hη one_pos).ne' (by norm_num)
  obtain ⟨K,hK,hT⟩ := competitive_coordinates_tight hρ s e he
  refine ⟨K,hK.le,?_⟩
  filter_upwards [hT,hfit.eventually (Iio_mem_nhds he)] with n hnT hnF
  let F := {w | ¬ (0<(m.estimate n w).2.1 ∧ 1≤(m.estimate n w).2.2 ∧
      0≤kernelLogLik (m.estimate n w).2.2 (fun i : Fin n ↦ s.obs i w) (m.estimate n w).1 (m.estimate n w).2.1+
        (n:ℝ)*log (2*ρ) ∧
      ∀ a>0,kernelLogLik (m.estimate n w).2.2 (fun i : Fin n ↦ s.obs i w) (m.estimate n w).1 a≤
        kernelLogLik (m.estimate n w).2.2 (fun i : Fin n ↦ s.obs i w) (m.estimate n w).1 (m.estimate n w).2.1)}
  let T := {w | ∃ c b v : ℝ, 0<b ∧ 1≤v ∧
        0≤kernelLogLik v (fun i : Fin n ↦ s.obs i w) c b+(n:ℝ)*log (2*ρ) ∧
        (∀ a>0,kernelLogLik v (fun i : Fin n ↦ s.obs i w) c a≤
          kernelLogLik v (fun i : Fin n ↦ s.obs i w) c b) ∧ K<‖coordinates n μ ρ c b v‖}
  have hsub : {w | K<‖coordinates n μ ρ (m.estimate n w).1 (m.estimate n w).2.1
      (m.estimate n w).2.2‖}⊆F∪T := by
    intro w hw
    by_cases hf : w∈F
    · exact Or.inl hf
    · obtain ⟨hb,hv,hc,hm⟩ := not_not.mp hf
      exact Or.inr ⟨_,_,_,hb,hv,hc,hm,hw⟩
  refine (measure_mono hsub).trans_lt ((measure_union_le _ _).trans_lt ?_)
  have h := ENNReal.add_lt_add hnF hnT
  refine h.trans_le ?_
  rw [← two_mul,ENNReal.mul_div_cancel (by norm_num) (by norm_num)]
  exact min_le_left _ _

#print axioms competitive_coordinates_tight
#print axioms finite_fit_rate
end Asymptotics.Twopiece3FreeUniformTight
