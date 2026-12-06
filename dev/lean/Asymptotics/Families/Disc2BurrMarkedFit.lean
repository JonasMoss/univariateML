module

public import Asymptotics.Families.Disc2BurrWindowLimit
import Mathlib.Tactic

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Disc2BurrMarkedFit
open Disc2BurrWindowLimit Disc2BurrCompact Disc2BurrArgmaxUnique
open Disc2BurrCompactJoint (jointLaw target)
open Disc2BurrJointRace (firstMark firstMark_meas)
open LeftGammaJointRace (unitBulk unitBulk_eq)
local notation "J" => Icc (-1:ℝ) 1
local notation "enc" => Twopiece4GedHeldArgmax.encode
local notation "dec" => Twopiece4GedHeldArgmax.decode

noncomputable def augment {R : ℝ} (z : (C(K R,ℝ)×ℝ)×ℝ) : C((K R×J)×J,ℝ) :=
  ⟨fun q ↦ z.1.1 q.1.1-((q.1.2:ℝ)-(enc z.1.2:ℝ))^2-((q.2:ℝ)-(enc z.2:ℝ))^2,by
    exact ((z.1.1.continuous.comp continuous_fst.fst).sub
      (((continuous_subtype_val.comp continuous_fst.snd).sub continuous_const).pow 2)).sub
      (((continuous_subtype_val.comp continuous_snd).sub continuous_const).pow 2)⟩

theorem augment_continuous {R : ℝ} : Continuous (augment (R:=R)) := by
  apply ContinuousMap.continuous_of_continuous_uncurry
  change Continuous (fun z : ((C(K R,ℝ)×ℝ)×ℝ)×((K R×J)×J) ↦
    z.1.1.1 z.2.1.1-((z.2.1.2:ℝ)-(enc z.1.1.2:ℝ))^2-((z.2.2:ℝ)-(enc z.1.2:ℝ))^2)
  have he := Twopiece4GedHeldArgmax.encode_continuous
  exact ((continuous_eval.comp (continuous_fst.fst.fst.prodMk continuous_snd.fst.fst)).sub
    (((continuous_subtype_val.comp continuous_snd.fst.snd).sub (continuous_subtype_val.comp
      (he.comp continuous_fst.fst.snd))).pow 2)).sub
    (((continuous_subtype_val.comp continuous_snd.snd).sub (continuous_subtype_val.comp
      (he.comp continuous_fst.snd))).pow 2)

theorem augment_le {R : ℝ} (f : C(K R,ℝ)) (x y : ℝ) (q : (K R×J)×J) :
    augment ((f,x),y) q≤f q.1.1 := by
  change f q.1.1-((q.1.2:ℝ)-(enc x:ℝ))^2-((q.2:ℝ)-(enc y:ℝ))^2≤f q.1.1
  linarith [sq_nonneg ((q.1.2:ℝ)-(enc x:ℝ)),sq_nonneg ((q.2:ℝ)-(enc y:ℝ))]

theorem augment_eval {R : ℝ} (f : C(K R,ℝ)) (x y : ℝ) (q : K R) :
    augment ((f,x),y) ((q,enc x),enc y)=f q := by
  change f q-((enc x:ℝ)-(enc x:ℝ))^2-((enc y:ℝ)-(enc y:ℝ))^2=f q
  ring

theorem augment_unique {R : ℝ} (f : C(K R,ℝ)) (x y : ℝ) (q : K R)
    (hmax : IsMaxOn f univ q) (hu : ∀ p : K R,IsMaxOn f univ p→p=q)
    (p : (K R×J)×J) (hp : IsMaxOn (augment ((f,x),y)) univ p) :
    p=((q,enc x),enc y) := by
  have H := hp (mem_univ ((q,enc x),enc y))
  change augment ((f,x),y) ((q,enc x),enc y)≤augment ((f,x),y) p at H
  rw [augment_eval] at H
  have H' := (augment_le f x y p).trans (hmax (mem_univ p.1.1))
  have he : f p.1.1=f q := le_antisymm (hmax (mem_univ _)) (H.trans (augment_le f x y p))
  have hpq : p.1.1=q := hu _ (fun t _ ↦ by change f t≤f p.1.1; rw [he]; exact hmax (mem_univ _))
  change f q≤f p.1.1-((p.1.2:ℝ)-(enc x:ℝ))^2-((p.2:ℝ)-(enc y:ℝ))^2 at H
  apply Prod.ext
  · apply Prod.ext hpq
    apply Subtype.ext
    nlinarith [sq_nonneg ((p.2:ℝ)-(enc y:ℝ))]
  · apply Subtype.ext
    nlinarith [sq_nonneg ((p.1.2:ℝ)-(enc x:ℝ))]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}

noncomputable def windowRaw (R : ℝ) (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Burr.Chart)
    (n : ℕ) (w : Ω) : (K R×ℝ)×ℝ :=
  ((window R s m n w,firstMark n (LeftGammaRace.marks s n w)),unitBulk s n w)

noncomputable def targetRaw (R : ℝ) (hR : 0<R) (z : (ℕ→ℝ)×ℝ) : (K R×ℝ)×ℝ :=
  ((selector R (Disc2BurrCriterion.poissonPath R hR z.1),z.1 0),z.2)

theorem window_raw_limit (ha : 0<a) (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Burr.Chart)
    (hf : Tendsto (fun n ↦ P {w | ¬Disc2BurrGlobalRate.fitEvent s m n w}) atTop (𝓝 0))
    {R : ℝ} (hR : 0<R) :
    TendstoInDistribution (windowRaw R s m) atTop (targetRaw R hR) (fun _ ↦ P) jointLaw := by
  let F := samplePath R s
  let G := Disc2BurrCriterion.poissonPath R hR
  let A (n : ℕ) (w : Ω) : (K R×J)×J :=
    ((window R s m n w,enc (firstMark n (LeftGammaRace.marks s n w))),enc (unitBulk s n w))
  let B (z : (ℕ→ℝ)×ℝ) : (K R×J)×J :=
    ((selector R (G z.1),enc (z.1 0)),enc z.2)
  have hF := Disc2BurrCompactJoint.sample_joint ha s hR
  have he := Twopiece4GedHeldArgmax.encode_continuous.measurable
  have hA (n : ℕ) : AEMeasurable (A n) P :=
    ((window_meas R s m n).prodMk (he.comp_aemeasurable
      ((firstMark_meas n).comp_aemeasurable (LeftGammaRace.marks_measurable s n)))).prodMk
      (he.comp_aemeasurable (measurable_snd.comp_aemeasurable (hF.forall_aemeasurable n)))
  have hB : AEMeasurable B jointLaw :=
    ((((selector_meas R).comp (Disc2BurrCriterion.poissonPath_meas R hR)).comp measurable_fst).prodMk
      (he.comp ((measurable_pi_apply 0).comp measurable_fst)) |>.prodMk (he.comp measurable_snd)).aemeasurable
  have hmax (ε : ℝ) (hε : 0<ε) :
      Tendsto (fun n ↦ P {w | ∃ q : (K R×J)×J,
        augment ((F n w,firstMark n (LeftGammaRace.marks s n w)),unitBulk s n w) (A n w)+ε<
        augment ((F n w,firstMark n (LeftGammaRace.marks s n w)),unitBulk s n w) q}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (window_approx ha s m hf hR hε)
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    rintro w ⟨q,hq⟩
    refine ⟨q.1.1,?_⟩
    change augment ((F n w,_),_) ((window R s m n w,enc _),enc _)+ε<augment ((F n w,_),_) q at hq
    rw [augment_eval] at hq
    exact hq.trans_le (augment_le _ _ _ q)
  have hp : ∀ᵐ z ∂jointLaw,∀ p q : K R,IsMaxOn (G z.1) univ p→IsMaxOn (G z.1) univ q→p=q := by
    apply ae_of_ae_map (f:=Prod.fst) (μ:=jointLaw) (p:=fun x ↦ ∀ p q : K R,
      IsMaxOn (G x) univ p→IsMaxOn (G x) univ q→p=q) measurable_fst.aemeasurable
    simpa [Disc2BurrCompactJoint.jointLaw,G] using poisson_unique R hR
  have hu : ∀ᵐ z ∂jointLaw,∀ p : (K R×J)×J,
      IsMaxOn (augment (target R hR z)) univ p→p=B z := by
    filter_upwards [hp] with z hz p hpm
    exact augment_unique (G z.1) (z.1 0) z.2 (selector R (G z.1)) (selector_max R _)
      (fun q hq ↦ hz q _ hq (selector_max R _)) p hpm
  have h := RateupApproxArgmax.compact_approx_argmax_limit _ _ A B hA hB
    (hF.continuous_comp augment_continuous) hmax hu
  let D (q : (K R×J)×J) : (K R×ℝ)×ℝ := ((q.1.1,dec q.1.2),dec q.2)
  have hD : Measurable D := (measurable_fst.fst.prodMk
    (Twopiece4GedHeldArgmax.decode_measurable.comp (measurable_subtype_coe.comp measurable_fst.snd))).prodMk
    (Twopiece4GedHeldArgmax.decode_measurable.comp (measurable_subtype_coe.comp measurable_snd))
  have hcont : ∀ᵐ z ∂jointLaw,ContinuousAt D (B z) := by
    apply ae_of_all
    intro z
    have h1 : Continuous (fun q : (K R×J)×J ↦ q.1.1) := continuous_fst.fst
    have h2 : Continuous (fun q : (K R×J)×J ↦ (q.1.2:ℝ)) := continuous_subtype_val.comp continuous_fst.snd
    have h3 : Continuous (fun q : (K R×J)×J ↦ (q.2:ℝ)) := continuous_subtype_val.comp continuous_snd
    have hd : ContinuousAt (fun q : (K R×J)×J ↦ dec q.1.2) (B z) :=
      (Twopiece4GedHeldArgmax.decode_continuousAt (Twopiece4GedHeldArgmax.encode_abs (z.1 0))).comp'
        (f:=fun q : (K R×J)×J ↦ (q.1.2:ℝ)) (x:=B z) h2.continuousAt
    have hd2 : ContinuousAt (fun q : (K R×J)×J ↦ dec q.2) (B z) :=
      (Twopiece4GedHeldArgmax.decode_continuousAt (Twopiece4GedHeldArgmax.encode_abs z.2)).comp'
        (f:=fun q : (K R×J)×J ↦ (q.2:ℝ)) (x:=B z) h3.continuousAt
    exact (h1.continuousAt.prodMk hd).prodMk hd2
  apply (h.comp_of_ae_continuousAt_eval hD hcont).congr
  · intro n
    exact ae_of_all _ fun w ↦ by simp [D,A,windowRaw,Twopiece4GedHeldArgmax.decode_encode]
  · exact ae_of_all _ fun z ↦ by simp [D,B,G,targetRaw,Twopiece4GedHeldArgmax.decode_encode]

noncomputable def report (R : ℝ) (q : (K R×ℝ)×ℝ) : (ℝ×ℝ)×ℝ :=
  ((q.1.1.val.2,Disc2BurrCompact.decode q.1.1.val.1+q.1.2),q.2)

theorem report_meas (R : ℝ) : Measurable (report R) := by
  unfold report Disc2BurrCompact.decode
  fun_prop

theorem window_joint (ha : 0<a) (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Burr.Chart)
    (hf : Tendsto (fun n ↦ P {w | ¬Disc2BurrGlobalRate.fitEvent s m n w}) atTop (𝓝 0))
    {R : ℝ} (hR : 0<R) :
    TendstoInDistribution (fun n w ↦ report R (windowRaw R s m n w))
      atTop (fun z ↦ report R (targetRaw R hR z)) (fun _ ↦ P) jointLaw := by
  apply (window_raw_limit ha s m hf hR).comp_of_ae_continuousAt_eval (report_meas R)
  have H : ∀ᵐ z ∂jointLaw,z.1∈Disc2BurrPoissonPath.good := by
    apply ae_of_ae_map (f:=Prod.fst) (μ:=jointLaw) (p:=fun x ↦ x∈Disc2BurrPoissonPath.good) measurable_fst.aemeasurable
    simpa [Disc2BurrCompactJoint.jointLaw] using Disc2BurrPoissonPath.good_ae
  filter_upwards [H] with z hz
  have h1 := max_not_infty hR hz (selector_max R (Disc2BurrCriterion.poissonPath R hR z.1))
  unfold report Disc2BurrCompact.decode
  exact (continuous_subtype_val.snd.comp continuous_fst.fst).continuousAt.prodMk
    (((continuous_subtype_val.fst.comp continuous_fst.fst).continuousAt.div
      ((continuous_const.sub (continuous_subtype_val.fst.comp continuous_fst.fst)).continuousAt)
      (sub_ne_zero.mpr (Ne.symm h1))).add continuous_fst.snd.continuousAt) |>.prodMk continuous_snd.continuousAt

#print axioms window_joint
end Asymptotics.Disc2BurrMarkedFit
end
