module

public import Asymptotics.Families.FKMLContactClearanceMinimum
public import Asymptotics.Families.FKMLContactClearanceLaw
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Leading clearance at a single FKML contact

In true scale units the clearance D satisfies nD / (1-a) → 1 on
slack fits in high probability. The implication formulation makes no
assumption about the probability of slackness. It transfers to every
physical maximizing choice and either contact orientation.

## Deviations
The contact shape and at least one physical coefficient are free.
On the pinned face the quotient is undefined as a relative error.
The separate pinning theorem identifies the zero clearance there.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

open Asymptotics.FKMLUnits

namespace Clearance

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

private theorem ready_leading (ht : t ∈ Ico (-1:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hu : f.loc = true ∨ f.scale = true) (R : ℝ)
    {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P,
      (‖(i.1:ℝ)*sampleMin (leftGaps s 1 t) i.1 i.2‖ ≤ R ∧
        ∃ j v, Ready s t f Q i j v) →
      |(i.1:ℝ)*(sampleMin (leftGaps s 1 t) i.1 i.2 - edge (Q i.1 i.2)) /
        (1-(Q i.1 i.2).2.1) - 1| < ε := by
  let S := {i : ℕ × Ω | ‖(i.1:ℝ)*sampleMin (leftGaps s 1 t) i.1 i.2‖ ≤ R ∧
    ∃ j v, Ready s t f Q i j v}
  let F := highProbability P ⊓ 𝓟 S
  have hl : F ≤ highProbability P := inf_le_left
  have hi : ∀ᶠ i in F, i ∈ S := (show ∀ᶠ i in 𝓟 S, i ∈ S from
    eventually_principal.mpr (fun _ h ↦ h)).filter_mono inf_le_right
  choose! j v hv using (show ∀ i ∈ S, ∃ j v, Ready s t f Q i j v from fun _ hi ↦ hi.2)
  have hn : Tendsto (fun i ↦ (i.1:ℝ)) F atTop := tendsto_natCast_atTop_atTop.comp (size_top hl)
  have hy : Tendsto (fun i ↦ sampleMin (leftGaps s 1 t) i.1 i.2) F (𝓝 0) := by
    apply squeeze_zero_norm' _ ((tendsto_const_nhds (x:=R)).div_atTop hn)
    filter_upwards [hi,hn.eventually (eventually_gt_atTop 0)] with i hS hn'
    have h₁ := hS.1
    rw [norm_mul,Real.norm_of_nonneg hn'.le,mul_comm] at h₁
    exact (le_div_iff₀ hn').mpr h₁
  have hh := Metric.tendsto_nhds.mp
    (conditional_leading s ht hm h hu hl (hi.mono hv) hy) ε he
  simp only [Real.dist_eq] at hh
  exact eventually_inf_principal.mp hh

end Clearance

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

def LeadingClearance (t : ℝ) (Q : ℕ → Ω → Chart) :=
  ∀ ε > (0:ℝ), ∀ᶠ i in highProbability P, (Q i.1 i.2).2.1 ≠ 1 →
    |(i.1:ℝ)*(sampleMin (leftGaps s 1 t) i.1 i.2 - edge (Q i.1 i.2)) /
      (1-(Q i.1 i.2).2.1) - 1| < ε

theorem leading_clearance (ht : t ∈ Ico (-1:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hf : f.fast = true) (hu : f.loc = true ∨ f.scale = true) :
    LeadingClearance s t Q := by
  intro ε he
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2 : ℝ))
  have ht' : t ∈ Icc (-1:ℝ) 1 := ⟨ht.1,ht.2.le⟩
  apply highProbability_of_bounded (boundedInProbability_of_limit (gap_limit s ht'))
  intro R hR
  refine highProbability_of_ae_imp (Clearance.ready_leading s ht hm h hu R he) ?_ ?_
  · intro n
    have hm' := aemeasurable_sampleMin (leftGaps s 1 t) n
    have hq := (hm n).fst.fst.sub ((hm n).fst.snd.div (hm n).snd.fst)
    have hx := ((hm'.sub hq).const_mul (n:ℝ)).div
      ((aemeasurable_const (b:=(1:ℝ))).sub (hm n).snd.fst)
    simp only [imp_iff_not_or,ofPred_or,ne_eq,not_not]
    exact (nullMeasurableSet_le (hm'.const_mul (n:ℝ)).norm
      (aemeasurable_const (b:=R))).compl.union
      ((nullMeasurableSet_eq_fun (hm n).snd.fst (aemeasurable_const (b:=(1:ℝ)))).union
        (nullMeasurableSet_lt (hx.sub aemeasurable_const).norm aemeasurable_const))
  filter_upwards [h,Clearance.separated s ht hR,sample_interior s,fit_tendsto s ht' h]
    with w hw hsep hp htend
  have hb : Tendsto (fun n ↦ (Q n w).2.2) atTop (𝓝 t) := htend.snd_nhds.snd_nhds
  filter_upwards [eventually_ge_atTop 3,hsep,hb.eventually_lt_const ht.2,
    htend.eventually (Metric.ball_mem_nhds _ (by norm_num : (0:ℝ) < 1/2))]
    with n hn hj hb' hnear hi hx ha
  obtain ⟨hq,hmax⟩ := hw n hn
  have ha' := lt_of_le_of_ne hq.1.2.1.2 ha
  obtain ⟨j,hj⟩ := hj ((le_abs_self _).trans hx)
  obtain ⟨v,hv,_⟩ := free_stationary s ht (by omega) hp hq hmax hf
    ⟨by linarith [(near_scale hnear).2.2],ha'⟩ hb'
  exact hi ⟨hx,j,v,hq,hmax,ha',hj,hv⟩

omit [IsProbabilityMeasure P] in
theorem LeadingClearance.scaled (h : LeadingClearance s t Q) (hp : ClearanceLaw s t Q)
    {b : ℕ → ℝ} (hb : BoundedInProbability P (fun n w ↦ b n * (1-(Q n w).2.1))) :
    Tendsto (fun i ↦ b i.1 * ((i.1:ℝ)*(sampleMin (leftGaps s 1 t) i.1 i.2 -
      edge (Q i.1 i.2)) - (1-(Q i.1 i.2).2.1))) (highProbability P) (𝓝 0) := by
  rw [Metric.tendsto_nhds]
  intro ε he
  apply highProbability_of_bounded hb
  intro M hM
  filter_upwards [h (ε/M) (by positivity),hp.1] with i hi hpin hbound
  rw [Real.dist_eq,sub_zero]
  by_cases ha : (Q i.1 i.2).2.1 = 1
  · rw [hpin.2.mpr ha,ha]
    simpa using he
  have hz := hi ha
  have hd : 1 - (Q i.1 i.2).2.1 ≠ 0 := sub_ne_zero.mpr (Ne.symm ha)
  let D := sampleMin (leftGaps s 1 t) i.1 i.2 - edge (Q i.1 i.2)
  rw [show b i.1 * ((i.1:ℝ)*D - (1-(Q i.1 i.2).2.1)) =
    ((i.1:ℝ)*D / (1-(Q i.1 i.2).2.1) - 1) * (b i.1 * (1-(Q i.1 i.2).2.1)) by
      field_simp,abs_mul]
  exact lt_of_le_of_lt (mul_le_mul_of_nonneg_left hbound (abs_nonneg _))
    ((lt_div_iff₀ hM).mp hz)

private theorem complete_leading (ht : t ∈ Ico (-1 : ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : Completion P (GlobalFit s t f) Q) (hf : f.fast = true)
    (hu : f.loc = true ∨ f.scale = true) : LeadingClearance s t Q := by
  obtain ⟨M,hM,hw,he⟩ := h
  have hEq : ∀ᶠ i in highProbability P, M i.1 i.2 = Q i.1 i.2 :=
    highProbability_of_ae_imp (Eventually.of_forall (fun _ ↦ True.intro))
      (fun n ↦ nullMeasurableSet_eq_fun (hM n) (hm n))
      (he.mono fun _ hw ↦ hw.mono fun _ hh _ ↦ hh)
  intro ε he'
  filter_upwards [hEq,leading_clearance s ht hM hw hf hu ε he'] with i heq hi
  rw [← heq]
  exact hi

variable {m σ : ℝ}

theorem left_leading_clearance {hp : ((m, σ), 1, t) ∈ domain} (ht : t ∈ Ico (-1 : ℝ) 1)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : FKMLMixed.MultiFit s hp false f Q)
    (hf : f.fast = true) (hu : f.loc = true ∨ f.scale = true) :
    LeadingClearance s t (standardized 1 ((m, σ), 1, t) Q) :=
  complete_leading s ht (measurable_standardized _ _ hm) (contact_left s hm h) hf hu

theorem right_leading_clearance {hp : ((m, σ), t, 1) ∈ domain} (ht : t ∈ Ico (-1 : ℝ) 1)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : FKMLMixed.MultiFit s hp true f Q)
    (hf : f.fast = true) (hu : f.loc = true ∨ f.scale = true) :
    LeadingClearance (orientedRight s) t
      (FKMLTransition.reflected (standardized 1 ((m, σ), t, 1) Q)) := by
  refine complete_leading (orientedRight s) ht
    (FKMLTransition.reflected_measurable (measurable_standardized _ _ hm)) ?_ hf hu
  obtain ⟨M,hM,hw,he⟩ := contact_right s hm h
  refine ⟨FKMLTransition.reflected M,FKMLTransition.reflected_measurable hM,
    (right_iff s).mp hw,?_⟩
  filter_upwards [he] with w hw
  filter_upwards [hw] with n hn
  exact congrArg FKMLTransition.reflectChart hn

end Asymptotics.FKMLContact
