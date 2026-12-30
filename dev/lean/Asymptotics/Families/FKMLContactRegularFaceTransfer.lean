module

public import Asymptotics.Families.FKMLContactRegularFaceSlope
import all Asymptotics.Families.FKMLContactGapSpanTransfer
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Passing from the contact slice to the actual fitted coordinates

Both coordinates used to test exact binding are taken at the actual
fit. The discrepancy from the fitted comparison slice is negligible
on the root-n scale, including when the contact shape is held.

## Deviations
At least one physical coefficient is free. The pinned location-scale
case has a separate scalar decision rule.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

open Asymptotics.FKMLContact.Vector RealInnerProductSpace
namespace RegularFace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

variable {b : Bool}

private theorem shape_error {q : Chart} {m d : ℝ} (hs : 1/2 ≤ q.1.2)
    (ha : q.2.1 ∈ Ioc (0:ℝ) 1) (hd : m - edge q ∈ Icc 0 d) :
    |q.2.1 - (trial q m d).2.1| ≤ 2*d := by
  have hs' : 0 < q.1.2 := by linarith
  have ha₀ := ha.1
  have h₀ := le_div_self hs'.le ha₀ ha.2
  simp only [edge,mem_Icc] at hd
  have h₁ : 1/2 ≤ q.1.1-m+d := by linarith
  have h₂ := div_mul_cancel₀ q.1.2 ha₀.ne'
  have hd₀ := hd.1.trans hd.2
  change |q.2.1 - q.1.2 / (q.1.1-m+d)| ≤ _
  have h₃ := mul_le_mul_of_nonneg_right
    (show q.1.2/q.2.1 ≤ q.1.1-m+d by linarith) ha₀.le
  have h₄ := mul_le_mul_of_nonneg_right
    (show q.1.1-m+d ≤ q.1.2/q.2.1+d by linarith) ha₀.le
  rw [abs_of_nonneg (sub_nonneg.mpr ((div_le_iff₀ (by linarith)).mpr (by linarith))),
    sub_le_comm,le_div_iff₀ (by linarith)]
  nlinarith [mul_le_mul_of_nonneg_right ha.2 hd₀]

theorem actual_error (ht : t ∈ Ico (-1:ℝ) (1/2)) (hu : f.loc = true ∨ f.scale = true)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q) :
    Tendsto (fun i ↦ scaled t i.1 (Q i.1 i.2) - predicted s t f i.1 i.2)
      (highProbability P) (𝓝 0) := by
  have ht' : t ∈ Ico (-1:ℝ) 1 := ⟨ht.1,by linarith [ht.2]⟩
  have hv := highProbability_tendsto (local_error s ht hm h)
  suffices he : Tendsto (fun i ↦ scaled t i.1 (Q i.1 i.2) - localFit s t f Q i.1 i.2)
      (highProbability P) (𝓝 0) by
    simpa only [sub_add_sub_cancel,add_zero,predicted] using he.add hv
  have hq := Clearance.fit_limit s ht' hm h
  have ha : active f = true := by simpa [active] using hu
  have hw : ∀ᶠ i in highProbability P, Q i.1 i.2 ∈ holds t f := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [h] with w hh
    exact (hh n hn).1
  rw [tendsto_zero_iff_norm_tendsto_zero]
  have hl := sqrt_margin.const_mul 2
  rw [mul_zero] at hl
  apply squeeze_zero' (Eventually.of_forall fun _ ↦ norm_nonneg _)
    _ (hl.comp (show Tendsto Prod.fst (highProbability P) atTop from fun _ ↦ highProbability_atTop P))
  filter_upwards [hw,moving_rate s ht' hm h hu,
    hq.fst_nhds.snd_nhds.eventually_const_lt (by norm_num : (1/2:ℝ)<1),
    hq.snd_nhds.fst_nhds.eventually_const_lt (by norm_num : (0:ℝ)<1)] with i hi hd hs hl
  let q := Q i.1 i.2
  let y := slice s t i.1 i.2 q
  have he : |q.2.1-y.2.1| ≤ 2*margin i.1 := shape_error hs.le ⟨hl,hi.1.2.1.2⟩ hd
  simp only [scaled,localFit,witness,ha,ite_true,← smul_sub,norm_smul,
    Real.norm_of_nonneg (sqrt_nonneg _),Function.comp_apply]
  have hn : ‖fitCoord t q - fitCoord t y‖ = |q.2.1-y.2.1| := by
    simp [EuclideanSpace.norm_eq,fitCoord,Fin.sum_univ_succ,show y.1 = q.1 from rfl,
      show y.2.2 = q.2.2 from rfl,Real.sqrt_sq_eq_abs]
  rw [hn]
  linarith only [mul_le_mul_of_nonneg_left he (sqrt_nonneg (i.1:ℝ))]

theorem direction (ht : t ∈ Ico (-1:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (b : Bool) :
    Tendsto (fun i ↦ dir f b (Q i.1 i.2)) (highProbability P) (𝓝 (inward f b)) := by
  suffices hc : ContinuousAt (dir f b) (trueParam 1 t) by
    have he : dir f b (trueParam 1 t) = inward f b := by simp [dir,trueParam,inward]
    rw [← he]
    exact hc.tendsto.comp (Clearance.fit_limit s ht hm h)
  cases b
  · change ContinuousAt (WithLp.toLp 2 ∘
      fun q : Chart ↦ ![if f.loc then 0 else -(q.1.2/q.2.1), (-1:ℝ), 0]) _
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).continuousAt.comp
    apply continuousAt_pi.mpr
    intro i
    cases f.loc <;> fin_cases i <;> simp <;> fun_prop (disch := simp [trueParam])
  exact continuousAt_const

end RegularFace
end Asymptotics.FKMLContact
