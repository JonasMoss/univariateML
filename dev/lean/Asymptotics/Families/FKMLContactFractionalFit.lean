module

public import Asymptotics.Families.FKMLContactGapScaleBound
public import Asymptotics.Families.FKMLContactLocScaleFractionalControls
public import Asymptotics.Families.FKMLContactFractionalIncrement
public import Asymptotics.Families.FKMLContactLocScaleFractionalSample
public import Asymptotics.Families.FKMLContactRegularAbsorb
public import Asymptotics.Families.FKMLMixedLocation
import all Asymptotics.Edge.General
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-! # The fractional location and scale law at one FKML contact

Issue #142. The centered score remainder vanishes, and the change of
the pole score dominates the variation of the fitted scale.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLMixed Asymptotics.FKMLRegular
open Asymptotics.Endpoint Asymptotics.Threshold Asymptotics.Face Asymptotics.Edge
namespace Asymptotics.FKMLContact

attribute [local instance] poissonLaw_probability

private theorem close_residual {X Y U ε k R B W H m N D C : ℝ}
    (hε : 0 < ε) (hk : 0 < k) (hk' : k ≤ 1/6) (hR : k*R ≤ ε/24)
    (hC : 0 < C) (hB : 0 < B) (hW : W ≤ B) (hm : 0 ≤ m) (hN : 0 ≤ N) (hD : 0 ≤ D)
    (hy : |Y| ≤ R) (hu : |U| ≤ ε/8) (hmin : m*N/D ≤ ε/8/(C*B))
    (ha : N*|H|/D ≤ k/(C*B)*|X-Y|)
    (he : |X+U| ≤ 2*k*|X-Y| + C*(|H|+m)*N/D*W) : |X| < ε := by
  have he' : C*(|H|+m)*N/D*W ≤ k*|X-Y| + ε/8 := by
    calc
      _ ≤ C*(|H|+m)*N/D*B := mul_le_mul_of_nonneg_left hW (by positivity)
      _ = (N*|H|/D + m*N/D)*(C*B) := by ring
      _ ≤ _ := by
        rw [div_mul_eq_mul_div] at ha
        linarith only [(le_div_iff₀ (mul_pos hC hB)).mp ha,
          (le_div_iff₀ (mul_pos hC hB)).mp hmin]
  have h1 := abs_sub (X+U) U
  rw [add_sub_cancel_right] at h1
  have h2 := mul_le_mul_of_nonneg_left ((abs_sub X Y).trans (add_le_add le_rfl hy)) hk.le
  linarith only [h1,h2,he,he',hu,hR,mul_le_mul_of_nonneg_right hk' (abs_nonneg X),hε]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ioo (1/2:ℝ) 1)
    {Q : ℕ → Ω → Chart}

include ht in
theorem loc_scale_accurate (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t locScale Q)
    (ε : ℝ) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P,
      Accurate (rightGaps s 1 t) i.1 i.2 (locScaleShift s t Q i.1 i.2) ε := by
  let g := rightGaps s 1 t
  have hr : (1:ℝ) ∈ Icc (-1:ℝ) 1 := by constructor <;> norm_num
  apply highProbability_of_bounded (truth_tight ht hr g)
  intro R hR
  let k := min (1/6) (ε/24/R)
  have hk : 0 < k := by unfold k; positivity
  have hk' : k ≤ 1/6 := min_le_left _ _
  have hkR := (le_div_iff₀ hR).mp (show k ≤ ε/24/R from min_le_right _ _)
  obtain ⟨C,hC,hb⟩ := fractional_increment ⟨ht.1.le,ht.2⟩ hk
  obtain ⟨B,hB,hW⟩ := fractional_weight s ht
  let D := 3*C+2
  have hD : 0 < D := by unfold D; positivity
  have hs := loc_scale_fractional_sample s ht hm h (show k ∈ Ioc (0:ℝ) (1/2) from
    ⟨hk,by linarith⟩)
  let H := fun n w ↦ t*sampleMin (leftGaps s 1 t) n w+(1+t)*((Q n w).1.2-1)
  have hf : ∀ᶠ i in highProbability P, (i.1:ℝ)^t*H i.1 i.2 ∈ FKMLJoint.region t 1 g i.1 i.2 :=
    hs.mono fun _ hi ↦ hi.2.2.2.2.1
  have ha := fractional_absorb_closed s ⟨ht.1.le,ht.2⟩ (H:=H) (fractional_shift_small s ht hm h) hf
    (show 0 < k/(D*B) by positivity)
  have hu := (scale_noise_small (fromSide s true) ht).abs
  rw [abs_zero] at hu
  filter_upwards [hs,ha,hW,hu.eventually (ge_mem_nhds (by positivity : 0 < ε/8)),
    (fractional_min_small s ⟨ht.1.le,ht.2⟩).eventually (ge_mem_nhds (by positivity : 0 < ε/8/(D*B)))]
    with i hi hi' hw hu' hmin h0
  obtain ⟨hn,hm0,hσ,hsmall,hfeasible,hg,hp,v,hv,hz⟩ := hi
  have he := scale_bound (fromSide s true) g ht hn (show k ∈ Ioc (0:ℝ) (1/2) from
    ⟨hk,by linarith⟩) hC.le hm0 hσ hsmall rfl hg hp hv hz hb
  rw [norm_eq_abs] at h0
  exact ⟨hfeasible,close_residual hε hk hk' hkR hD hB hw hm0 (by positivity)
    (by positivity) h0 hu' hmin hi' he⟩

include ht in
theorem fractional_loc_scale_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t locScale Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*((Q n w).1.1-(Q n w).1.2),
      (n:ℝ)^t*((Q n w).1.1-1),(n:ℝ)^t*((Q n w).1.2-1))) atTop
      (fun z : PoissonSpace × ℝ ↦ (z.2,poissonRoot (1/t) z.1/(1+t),poissonRoot (1/t) z.1/(1+t)))
      (fun _ ↦ P) ((poissonLaw (1/t)).prod contactLaw) :=
  fractional_loc_scale_of_accurate s ht hm h (loc_scale_accurate s ht hm h)

include ht in
theorem fractional_loc_scale_right_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : RightFit s t locScale Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(2-((Q n w).1.1+(Q n w).1.2)),
      (n:ℝ)^t*((Q n w).1.1-1),(n:ℝ)^t*((Q n w).1.2-1))) atTop
      (fun z : PoissonSpace × ℝ ↦ (z.2,-(poissonRoot (1/t) z.1/(1+t)),poissonRoot (1/t) z.1/(1+t)))
      (fun _ ↦ P) ((poissonLaw (1/t)).prod contactLaw) :=
  fractional_loc_scale_right_of_accurate s ht hm h (loc_scale_accurate (orientedRight s) ht
    (FKMLTransition.reflected_measurable hm) ((right_iff s).mp h))

end Asymptotics.FKMLContact
