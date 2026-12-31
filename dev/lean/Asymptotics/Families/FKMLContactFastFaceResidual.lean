module

public import Asymptotics.Families.FKMLContactFastFaceBound
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Strict signs at an FKML contact with a fast opposite endpoint

The uniform shape gradient approximation identifies the limiting
directional score on each convergent score sequence. A strictly
outward score rules out slackness. For the other sign the fitted
shape limit already implies slackness.

## Deviations
This comparison excludes a strip near zero score. The strip and
the spacing condition are removed in the probability argument.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

open Asymptotics.FKMLJoint (Pair ShapeRange trialProb component numerator)
namespace FastFace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

variable {F : Filter (ℕ × Ω)} {Z : Pair}

private theorem gradient_limit (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hf : f.fast = true) (hu : Adjustable f)
    (hl : F ≤ highProbability P)
    (hZ : Tendsto (fun i ↦ normalizedScore s (FKMLJoint.score 1 t) i.1 i.2) F (𝓝 Z)) :
    Tendsto (fun i ↦ gradient s t i (Q i.1 i.2)) F
      (𝓝 (Z - Both.fisher t (gainShapes t f Z))) := by
  have hc := Clearance.fit_limit s (range ht) hm h
  have hx := actual_limit s ht hm h hf hu hl hZ
  have hs : Continuous (Both.fisher t) := by unfold Both.fisher; fun_prop
  refine add_error ?_ (hZ.sub ((hs.tendsto _).comp hx))
  rw [Metric.tendsto_nhds]
  intro ε he
  let M := ‖gainShapes t f Z‖ + 1
  have hM : 0 < M := by unfold M; positivity
  obtain ⟨hy,hsmall⟩ := endpoint_data s ht hm h hf hu
  obtain ⟨d,hd,hw⟩ := Both.gradient_at s ht (fun n w ↦ bothShift t (Q n w)) hy hsmall
    (div_pos he (show 0 < 2+M by positivity))
  have hi : ∀ᶠ i in highProbability P, (Q i.1 i.2).2.1 ≤ 1 := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn using h.mono fun w hw ↦ (hw n hn).1.1.2.1.2
  filter_upwards [hw.filter_mono hl,hi.filter_mono hl,
    (hc.eventually (Metric.ball_mem_nhds _ hd.1)).filter_mono hl,
    hx.norm.eventually (ge_mem_nhds (show ‖gainShapes t f Z‖ < M by unfold M;linarith))]
    with i hw hi hnear hx
  simp only [dist_eq_norm,Prod.norm_def,Prod.fst_sub,Prod.snd_sub,trueParam,
    Real.norm_eq_abs,max_lt_iff] at hnear
  rw [dist_zero_right]
  refine (hw _ _ hnear.2.1.le hnear.2.2.le hi).trans_lt ?_
  rw [div_mul_eq_mul_div,div_lt_iff₀ (by positivity)]
  exact mul_lt_mul_of_pos_left (show 1+‖actual t Q i‖ < 2+M by linarith) he

private theorem residual_limit (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hf : f.fast = true) (hu : Adjustable f)
    (hl : F ≤ highProbability P)
    (hZ : Tendsto (fun i ↦ normalizedScore s (FKMLJoint.score 1 t) i.1 i.2) F (𝓝 Z)) :
    Tendsto (fun i ↦ directional (coeff f (Q i.1 i.2).2.1 (Q i.1 i.2).2.2)
      (gradient s t i (Q i.1 i.2))) F
      (𝓝 (directional (coeff f 1 t) (Z - Both.fisher t (gainShapes t f Z)))) := by
  have hc := (Clearance.fit_limit s (range ht) hm h).mono_left hl
  have ha : Tendsto (fun i ↦ (Q i.1 i.2).2.1) F (𝓝 1) := hc.snd_nhds.fst_nhds
  have hb : Tendsto (fun i ↦ (Q i.1 i.2).2.2) F (𝓝 t) := hc.snd_nhds.snd_nhds
  have hd : Tendsto (fun i ↦ coeff f (Q i.1 i.2).2.1 (Q i.1 i.2).2.2) F (𝓝 (coeff f 1 t)) := by
    unfold coeff heldSlope
    split_ifs
    · exact tendsto_const_nhds
    · exact ((hb.pow 2).neg.div (ha.pow 2) (by norm_num))
    exact hb.div ha one_ne_zero
  have hg := gradient_limit s ht hm h hf hu hl hZ
  exact hg.fst_nhds.add (hd.mul hg.snd_nhds)

theorem stable (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hf : f.fast = true) (hu : Adjustable f)
    {η : ℝ} (he : 0 < η) :
    ∀ᶠ i in highProbability P, (∃ j, Clearance.Separated s i.1 i.2 t j) →
      η < |normalizedScore s (testScore f t) i.1 i.2| →
      ((Q i.1 i.2).2.1 = 1 ↔ normalizedScore s (testScore f t) i.1 i.2 ≤ 0) := by
  apply localize (boundedInProbability_of_limit (both_clt s ht))
  intro L hl z hz
  let Z := (z 0,z 1)
  have hZ : Tendsto (fun i ↦ normalizedScore s (FKMLJoint.score 1 t) i.1 i.2) L (𝓝 Z) := by
    have hc : Continuous (fun x : FKMLJoint.V ↦ (x 0,x 1)) := by fun_prop
    exact ((hc.tendsto z).comp hz).congr (fun i ↦ (both_raw_eq s t i.1 i.2).symm)
  have hs : Tendsto (fun i ↦ normalizedScore s (testScore f t) i.1 i.2) L (𝓝 (inward f t Z)) := by
    have hc : Continuous (inward f t) := by unfold inward directional;fun_prop
    exact ((hc.tendsto Z).comp hZ).congr (fun i ↦ (score_eq s f t i.1 i.2).symm)
  obtain ⟨hpos,hneg⟩ := inward_signs ht hf hu Z
  rcases lt_trichotomy (inward f t Z) 0 with hn|hz|hp
  · have hcost := cost_limit.comp (size_top hl)
    have hr := residual_limit s ht hm h hf hu hl hZ
    filter_upwards [(slack_bound s ht hm h hf hu).filter_mono hl,hs.eventually_lt_const hn,
      hcost.eventually_lt hr (hneg hn)] with i hi hsg hd hj _
    exact iff_of_true (by_contra fun hne ↦ (not_lt_of_ge (hi hj hne)) hd) hsg.le
  · rw [hz] at hs
    filter_upwards [Metric.tendsto_nhds.mp hs _ he] with i hi _ hh
    rw [Real.dist_eq,sub_zero] at hi
    exact (hi.not_ge hh.le).elim
  filter_upwards [hs.eventually_const_lt hp,
    (actual_limit s ht hm h hf hu hl hZ).fst_nhds.eventually_lt_const (hpos hp)]
    with i hi hx _ _
  refine iff_of_false (fun heq ↦ ?_) hi.not_ge
  simp [actual,heq] at hx

end FastFace
end Asymptotics.FKMLContact
