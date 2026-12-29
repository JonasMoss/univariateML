module

public import Asymptotics.Families.FKMLContactProfileSum
import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniform relative score control for both contact profiles -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold
namespace Asymptotics.FKMLContact

variable {t R k D : ℝ}

private theorem margin_error (ht : t ∈ Ico (1/2:ℝ) 1) (hk : 0 < k) (hR : 0 < R) (hD : 0 < D) :
    ∀ᶠ n : ℕ in atTop, ∀ e : ℝ, |e| ≤ R/n →
      D*((n:ℝ)*|e|+(n:ℝ)^((4:ℝ)/3)*|e|) ≤ k*profileRate t n := by
  have hh := (sqrt_div_profileRate ht).const_mul (2*D*R)
  rw [mul_zero] at hh
  filter_upwards [hh.eventually (ge_mem_nhds hk),profileRate_pos t,eventually_ge_atTop 1]
    with n hx hr hn e he
  have hn' : 1 ≤ (n:ℝ) := by exact_mod_cast hn
  have hn0 : 0 < (n:ℝ) := by linarith
  rw [← mul_div_assoc,div_le_iff₀ hr] at hx
  have hs : 1 ≤ √(n:ℝ) := Real.one_le_sqrt.mpr hn'
  have hu : (n:ℝ)^((4:ℝ)/3) ≤ √(n:ℝ)*n := by
    rw [Real.sqrt_eq_rpow,← Real.rpow_add_one hn0.ne']
    exact Real.rpow_le_rpow_of_exponent_le hn' (by norm_num)
  have he' : (n:ℝ)*|e| ≤ R := by rw [mul_comm]; exact (le_div_iff₀ hn0).mp he
  have hv := mul_le_mul_of_nonneg_right hu (abs_nonneg e)
  have hw := mul_le_mul_of_nonneg_left he' (sqrt_nonneg (n:ℝ))
  apply le_trans _ hx
  rw [show 2*D*R*√(n:ℝ) = D*(R*√(n:ℝ)+R*√(n:ℝ)) by ring]
  exact mul_le_mul_of_nonneg_left (add_le_add (he'.trans (le_mul_of_one_le_right hR.le hs))
    (by linarith)) hD.le

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw)

theorem profile_uniform (L : Bool) (ht : t ∈ Ico (1/2:ℝ) 1) (hk : k ∈ Ioc (0:ℝ) 1) (hR : 0 < R) :
    ∃ δ > (0:ℝ), ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      |fixedEdge s t n w| ≤ R/n → ∀ H : ℝ, feasible s L t n w H → |H| ≤ δ →
      ∃ σ ∈ Icc (1/2:ℝ) 2, ∃ U : ℝ, HasDerivAt (profileTotal s L t n w) (U/σ) H ∧
        |U - rawPole s t n w H| ≤
          k*(profileRate t n + |rawPole s t n w H - rawPole s t n w 0|) := by
  have hk' : k/2 ∈ Ioc (0:ℝ) 1 := ⟨half_pos hk.1,by linarith [hk.2]⟩
  obtain ⟨D,hD,hsum⟩ := profile_sum s L ht hk' hR
  obtain ⟨δ,hδ,hdrift⟩ := profile_drift s ht (div_pos hk'.1 hD)
  let a := min (1/512) (k/400)
  have hk0 := hk.1
  have ha : 0 < a := by unfold a; positivity
  have hr : Tendsto (fun n : ℕ ↦ R/(n:ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop tendsto_natCast_atTop_atTop
  have hnoise := (profile_noise_small s L ht).abs
  rw [abs_zero] at hnoise
  have hp : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ sample_interior s)
  refine ⟨min δ a,lt_min hδ ha,?_⟩
  filter_upwards [hp,hsum,hdrift,highProbability_atTop P (margin_error ht hk'.1 hR hD),
    highProbability_atTop P (hr.eventually (ge_mem_nhds ha)),highProbability_atTop P
    (profileRate_pos t),hnoise.eventually (ge_mem_nhds hk'.1)] with i hu hs hd hm he' hr' hn
  intro n w he H hf hh
  have he'' := he.trans he'
  obtain ⟨hH,hH'⟩ := le_min_iff.mp hh
  have ha' : a ≤ 1/512 ∧ a ≤ k/400 := ⟨min_le_left _ _,min_le_right _ _⟩
  obtain ⟨σ,hσ,U,hU,hbound⟩ := hs he H hf (by linarith) (by linarith)
  refine ⟨σ,hσ,U,hU,?_⟩
  obtain ⟨h₁,h₂⟩ := hd H hH ((feasible_iff s (by linarith [ht.1] : 0 < t) hu).mp hf).2.2
  rw [h₂] at hbound
  rw [abs_div,abs_of_pos hr',div_le_iff₀ hr'] at hn
  change |∑ j ∈ Finset.range n, smoothPart L t (s.obs j w)| ≤ k/2*profileRate t n at hn
  have h₃ := mul_le_mul_of_nonneg_left h₁ hD.le
  rw [← mul_assoc D (k/2/D),mul_div_cancel₀ _ hD.ne'] at h₃
  have h₄ := hm _ he
  rw [abs_le] at hbound hn ⊢
  constructor <;> linarith only [h₃,h₄,hbound,hn]

end Asymptotics.FKMLContact
