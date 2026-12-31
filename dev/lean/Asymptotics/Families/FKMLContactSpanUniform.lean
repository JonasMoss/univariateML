module

public import Asymptotics.Families.FKMLContactSpanSum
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

theorem span_uniform (ht : t ∈ Ico (1/2:ℝ) 1) (hk : k ∈ Ioc (0:ℝ) 1) :
    ∃ D > (0:ℝ), ∃ δ > (0:ℝ), ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      let e := fixedEdge s t n w
      ∀ a ∈ Icc (1/2:ℝ) 1, ∀ H, openAt s t n w H → spanDistance a e H ≤ δ →
      0 < spanScale t e H a ∧ ∃ σ ∈ Icc (1/2:ℝ) 2, ∃ U : ℝ,
        HasDerivAt (fun y ↦ realTotal s t n w (spanChart t e y a)) (U/σ) H ∧
        |U - rawPole s t n w H| ≤ k*(profileRate t n +
          |rawPole s t n w H - rawPole s t n w 0|) + D*n*(|e|+2*(1-a)) := by
  have hk' : k/2 ∈ Ioc (0:ℝ) 1 := ⟨half_pos hk.1,by linarith [hk.2]⟩
  obtain ⟨D,hD,a,ha,hsum⟩ := span_sum s ht hk'
  obtain ⟨b,hb,hdrift⟩ := profile_drift s ht (div_pos hk'.1 hD)
  have hnoise := (scale_small s ht).abs
  rw [abs_zero] at hnoise
  refine ⟨D,hD,min (min a b) (1/256),by positivity,?_⟩
  filter_upwards [hsum,hdrift,highProbability_atTop P (profileRate_pos t),
    hnoise.eventually (ge_mem_nhds hk.1)] with i hs hd hr hn
  intro n w e u hu H hf hh
  simp only [le_min_iff] at hh
  have hH : |H| ≤ spanDistance u e H := by
    unfold spanDistance
    linarith [hu.2,abs_nonneg e]
  obtain ⟨σ,hσ,U,hU,hbound⟩ := hs u hu H hf hh.1.1
  have hpos := (span_geometry ht hu le_rfl hh.2).1.1
  refine ⟨lt_of_lt_of_le (by norm_num : (0:ℝ)<1/2) hpos,σ,hσ,U,hU,?_⟩
  obtain ⟨h₁,h₂⟩ := hd H (hH.trans hh.1.2) hf
  rw [h₂] at hbound
  rw [abs_div,abs_of_pos hr,div_le_iff₀ hr] at hn
  change |∑ j ∈ Finset.range n, spanNoise t (s.obs j w)| ≤ k*profileRate t n at hn
  have h₃ := mul_le_mul_of_nonneg_left h₁ hD.le
  rw [← mul_assoc D (k/2/D),mul_div_cancel₀ _ hD.ne'] at h₃
  rw [abs_le,spanDistance] at hbound
  rw [abs_le] at hn ⊢
  constructor <;> linarith only [h₃,hbound,hn]

end Asymptotics.FKMLContact
