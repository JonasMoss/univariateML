module

public import Asymptotics.Families.FKMLContactBothSum
import all Asymptotics.Families.FKMLContactLeftNoiseLimit
import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniform derivative estimate for the opposite shift, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t k : ℝ}

theorem derivative_window (ht : t ∈ Ico (1/2:ℝ) 1) (hk : k ∈ Ioc (0:ℝ) 1) :
    ∃ D > (0:ℝ), ∃ δ > (0:ℝ), ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      ∀ e ∈ Icc 0 (fixedEdge s t n w),
      ∀ a ∈ Icc (1/2:ℝ) 1, ∀ r H, openAt s t n w H → bothDistance a r e H ≤ δ →
      0 < r ∧ farShape t e H a r ∈ Ioo (0:ℝ) 1 ∧ ∃ σ ∈ Icc (1/2:ℝ) 2,
        σ = t*r/farShape t e H a r ∧ ∃ U : ℝ,
        HasDerivAt (fun y ↦ realTotal s t n w (bothChart t e y a r)) (U/σ) H ∧
        |U - rawPole s t n w H| ≤ k*(profileRate t n +
          |rawPole s t n w H - rawPole s t n w 0|) + D*n*(|e|+|r-1|+(1-a)) := by
  have hk' : k/2 ∈ Ioc (0:ℝ) 1 := ⟨half_pos hk.1,by linarith [hk.2]⟩
  obtain ⟨D,hD,a,ha,hsum⟩ := both_sum s ht hk'
  obtain ⟨b,hb,hdrift⟩ := profile_drift s ht (div_pos hk'.1 hD)
  have hnoise := (both_noise_small s ht).abs
  rw [abs_zero] at hnoise
  obtain ⟨x,hx,hgeo⟩ := both_geometry ht
  refine ⟨D,hD,min (min a b) x,by positivity,?_⟩
  filter_upwards [hsum,hdrift,highProbability_atTop P (profileRate_pos t),
    hnoise.eventually (ge_mem_nhds hk.1)] with i hs hd hr hn
  intro n w e he u hu r H hf hh
  simp only [le_min_iff] at hh
  have hH : |H| ≤ bothDistance u r e H := by
    unfold bothDistance
    linarith [abs_nonneg e,abs_nonneg (r-1),abs_nonneg (u-1)]
  obtain ⟨σ,hσ,hσ',U,hU,hbound⟩ := hs e he u hu r H hf hh.1.1
  obtain ⟨hfar,_,_,_,_,hpos⟩ := hgeo u r e H hh.2
  refine ⟨lt_of_lt_of_le (by norm_num : (0:ℝ)<1/2) hpos.1,⟨by linarith [hfar.1],hfar.2⟩,σ,hσ,hσ',U,hU,?_⟩
  obtain ⟨h₁,h₂⟩ := hd H (hH.trans hh.1.2) hf
  rw [h₂] at hbound
  rw [abs_div,abs_of_pos hr,div_le_iff₀ hr] at hn
  change |∑ j ∈ Finset.range n, bothNoise t (1-s.obs j w)| ≤ k*profileRate t n at hn
  have h₃ := mul_le_mul_of_nonneg_left h₁ hD.le
  rw [← mul_assoc D (k/2/D),mul_div_cancel₀ _ hD.ne'] at h₃
  rw [abs_le,bothDistance] at hbound
  rw [abs_of_nonpos (sub_nonpos.mpr hu.2)] at hbound
  rw [abs_le] at hn ⊢
  constructor <;> linarith only [h₃,hbound,hn]

theorem both_uniform (ht : t ∈ Ico (1/2:ℝ) 1) (hk : k ∈ Ioc (0:ℝ) 1) :
    ∃ D > (0:ℝ), ∃ δ > (0:ℝ), ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      let e := fixedEdge s t n w
      ∀ a ∈ Icc (1/2:ℝ) 1, ∀ r H, openAt s t n w H → bothDistance a r e H ≤ δ →
      0 < r ∧ farShape t e H a r ∈ Ioo (0:ℝ) 1 ∧ ∃ σ ∈ Icc (1/2:ℝ) 2, ∃ U : ℝ,
        HasDerivAt (fun y ↦ realTotal s t n w (bothChart t e y a r)) (U/σ) H ∧
        |U - rawPole s t n w H| ≤ k*(profileRate t n +
          |rawPole s t n w H - rawPole s t n w 0|) + D*n*(|e|+|r-1|+(1-a)) := by
  obtain ⟨D,hD,δ,hδ,hw⟩ := derivative_window s ht hk
  refine ⟨D,hD,δ,hδ,?_⟩
  filter_upwards [hw,fixed_nonneg s (show t ∈ Ico (-1:ℝ) 1 from
    ⟨by linarith [ht.1],ht.2⟩)] with i hi he
  intro n w e a ha r H hf hh
  obtain ⟨hp,hb,σ,hσ,_,h⟩ := hi e ⟨he,le_rfl⟩ a ha r H hf hh
  exact ⟨hp,hb,σ,hσ,h⟩

end Asymptotics.FKMLContact
