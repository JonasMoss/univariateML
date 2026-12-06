module
public import Asymptotics.Families.LeftEWLayerMax

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftEWLayerWindowFit
open LeftLayerKernel LayerKernel
open LeftEWLayerFitted LeftEWLayerMax LeftEWLayerWindow LeftEWLayerLaw LeftEWLayerCondition
open LeftEWPowerSelect LeftEWLayerJoint
open Twopiece4GedHeldArgmax (encode encode_continuous decode decode_measurable decode_continuousAt encode_abs decode_encode)
open scoped LeftEWLayerWindow

variable {d R S : ℝ}
local notation "T" => Window d R S
local notation "U" => ClosedWindow d R S
local notation "J" => Icc (-1:ℝ) 1
local notation "V" => U×(J×J)

noncomputable def augment (z : (C(T,ℝ)×ℝ)×ℝ) : C(V,ℝ) :=
  ⟨fun q ↦ closePath z.1.1 q.1-((q.2.1:ℝ)-(encode z.1.2:ℝ))^2-
    ((q.2.2:ℝ)-(encode z.2:ℝ))^2,
    (((closePath z.1.1).continuous.comp continuous_fst).sub
      (((continuous_subtype_val.comp continuous_snd.fst).sub continuous_const).pow 2)).sub
      (((continuous_subtype_val.comp continuous_snd.snd).sub continuous_const).pow 2)⟩

theorem augment_continuous [LayerKernel] : Continuous (augment (d:=d) (R:=R) (S:=S)) := by
  apply ContinuousMap.continuous_of_continuous_uncurry
  have h : Continuous (fun q : ((C(T,ℝ)×ℝ)×ℝ)×V ↦ closePath q.1.1.1 q.2.1) :=
    continuous_eval.comp ((closePath_continuous.comp continuous_fst.fst.fst).prodMk continuous_snd.fst)
  exact (h.sub (((continuous_subtype_val.comp continuous_snd.snd.fst).sub
    (continuous_subtype_val.comp (encode_continuous.comp continuous_fst.fst.snd))).pow 2)).sub
    (((continuous_subtype_val.comp continuous_snd.snd.snd).sub
      (continuous_subtype_val.comp (encode_continuous.comp continuous_fst.snd))).pow 2)

theorem augment_max (z : (C(T,ℝ)×ℝ)×ℝ) (p : U)
    (hp : IsMaxOn (closePath z.1.1) univ p) :
    IsMaxOn (augment z) univ (p,encode z.1.2,encode z.2) := by
  intro q _
  have h := hp (mem_univ q.1)
  change closePath z.1.1 q.1≤closePath z.1.1 p at h
  change closePath z.1.1 q.1-((q.2.1:ℝ)-(encode z.1.2:ℝ))^2-((q.2.2:ℝ)-(encode z.2:ℝ))^2≤
    closePath z.1.1 p-((encode z.1.2:ℝ)-(encode z.1.2:ℝ))^2-((encode z.2:ℝ)-(encode z.2:ℝ))^2
  nlinarith [sq_nonneg ((q.2.1:ℝ)-(encode z.1.2:ℝ)),sq_nonneg ((q.2.2:ℝ)-(encode z.2:ℝ))]

theorem augment_unique (z : (C(T,ℝ)×ℝ)×ℝ) (p : U)
    (hp : IsMaxOn (closePath z.1.1) univ p)
    (hu : ∀ t : U,IsMaxOn (closePath z.1.1) univ t → t=p)
    (q : V) (hq : IsMaxOn (augment z) univ q) :
    q=(p,encode z.1.2,encode z.2) := by
  have H := hq (mem_univ (p,encode z.1.2,encode z.2))
  have h := hp (mem_univ q.1)
  change closePath z.1.1 q.1≤closePath z.1.1 p at h
  change closePath z.1.1 p-((encode z.1.2:ℝ)-(encode z.1.2:ℝ))^2-((encode z.2:ℝ)-(encode z.2:ℝ))^2≤
    closePath z.1.1 q.1-((q.2.1:ℝ)-(encode z.1.2:ℝ))^2-((q.2.2:ℝ)-(encode z.2:ℝ))^2 at H
  have he : closePath z.1.1 q.1=closePath z.1.1 p := by
    nlinarith [sq_nonneg ((q.2.1:ℝ)-(encode z.1.2:ℝ)),sq_nonneg ((q.2.2:ℝ)-(encode z.2:ℝ))]
  refine Prod.ext (hu q.1 (fun t ht ↦ by change closePath z.1.1 t≤closePath z.1.1 q.1; rw [he]; exact hp ht))
    (Prod.ext (Subtype.ext ?_) (Subtype.ext ?_))
  · change (q.2.1:ℝ)=encode z.1.2
    nlinarith [sq_nonneg ((q.2.2:ℝ)-(encode z.2:ℝ))]
  · change (q.2.2:ℝ)=encode z.2
    nlinarith [sq_nonneg ((q.2.1:ℝ)-(encode z.1.2:ℝ))]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}
local notation "W" => (ℕ→ℝ)×ℝ

section EWOnly
open scoped LeftLayerKernel.EW

theorem windowPick_max (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω ExpWeibull.Param) (hd : 0<d) (hR : d≤R) (hS : 0≤S)
    {n : ℕ} (hn : 0<n) (w : Ω) (hf : fitEvent s m n w) :
    IsMaxOn (closePath (fittedPath hd s m n w)) univ (windowPick hd hR hS s m n w) := by
  by_cases h : fitCoords s m n w∈range (coords (d:=d) (R:=R) (S:=S))
  · obtain ⟨p,hp⟩ := h
    unfold windowPick
    rw [← hp,pick_coords]
    exact fit_max ha hn s m w hd hf hp
  · unfold windowPick
    rw [pick_outside hd hR hS _ _ h]
    exact selector_max _

end EWOnly

section Generic
variable [LayerKernel]

noncomputable def windowStat (hd : 0<d) (hR : 0<R) (hS : 0≤S) (x : ℕ→ℝ) :=
  coords (selector d R S (closePath (limitPath d R S hd hR hS x)))

theorem windowStat_meas (hd : 0<d) (hR : 0<R) (hS : 0≤S) :
    Measurable (windowStat hd hR hS) :=
  coords_continuous.measurable.comp (selector_measurable.comp
    (closePath_continuous.measurable.comp (limitPath_measurable d R S hd hR hS)))

/-- Shared marked compact argmax transfer on positive-width windows
together with the separate sharp branch. No family-specific
maximization argument is used here. -/
theorem window_joint_of (hd : 0<d) (hR : 0<R) (hS : 0≤S)
    (F : ℕ→Ω→((C(T,ℝ)×ℝ)×ℝ)) (U_n : ℕ→Ω→U)
    (hU : ∀ n,AEMeasurable (U_n n) P)
    (hF : TendstoInDistribution F atTop (fun z : W ↦ (limitJointPath hd hR hS z.1,z.2))
      (fun _ ↦ P) LeftLayerJoint.jointLaw)
    (hm : Tendsto (fun n ↦ P {w | ¬IsMaxOn (closePath (F n w).1.1) univ (U_n n w)}) atTop (𝓝 0)) :
    TendstoInDistribution (fun n w ↦ ((coords (U_n n w),(F n w).1.2),(F n w).2))
      atTop (fun z : W ↦ ((windowStat hd hR hS z.1,z.1 0),z.2))
      (fun _ ↦ P) LeftLayerJoint.jointLaw := by
  let G (z : W) := (limitJointPath hd hR hS z.1,z.2)
  let A (n : ℕ) (w : Ω) : V := (U_n n w,encode (F n w).1.2,encode (F n w).2)
  let b (z : W) := selector d R S (closePath (G z).1.1)
  let B (z : W) : V := (b z,encode (G z).1.2,encode (G z).2)
  have hA (n : ℕ) : AEMeasurable (A n) P :=
    (hU n).prodMk
      ((encode_continuous.measurable.comp_aemeasurable ((hF.forall_aemeasurable n).fst.snd)).prodMk
        (encode_continuous.measurable.comp_aemeasurable ((hF.forall_aemeasurable n).snd)))
  have hB : AEMeasurable B LeftLayerJoint.jointLaw :=
    (selector_measurable.comp_aemeasurable (closePath_continuous.measurable.comp_aemeasurable
      hF.aemeasurable_limit.fst.fst)).prodMk
      ((encode_continuous.measurable.comp_aemeasurable hF.aemeasurable_limit.fst.snd).prodMk
        (encode_continuous.measurable.comp_aemeasurable hF.aemeasurable_limit.snd))
  have hmax : Tendsto (fun n ↦ P {w | ¬IsMaxOn (augment (F n w)) univ (A n w)}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono (fun w hw hf ↦ hw (augment_max _ _ hf))
  have huniq : ∀ᵐ z ∂LeftLayerJoint.jointLaw,∀ p q : U,IsMaxOn (closePath (G z).1.1) univ p →
      IsMaxOn (closePath (G z).1.1) univ q → p=q := by
    apply ae_of_ae_map (f:=Prod.fst) (μ:=LeftLayerJoint.jointLaw)
      (p:=fun x ↦ ∀ p q : U,IsMaxOn (closePath (limitPath d R S hd hR hS x)) univ p →
        IsMaxOn (closePath (limitPath d R S hd hR hS x)) univ q → p=q) measurable_fst.aemeasurable
    simpa [LeftLayerJoint.jointLaw] using closePath_unique hd hR hS
  have hu : ∀ᵐ z ∂LeftLayerJoint.jointLaw,∀ q : V,IsMaxOn (augment (G z)) univ q → q=B z := by
    filter_upwards [huniq] with z hz q hq
    exact augment_unique (G z) (b z) (selector_max _) (fun t ht ↦ hz t (b z) ht (selector_max _)) q hq
  have H := RateupArgmax.compact_argmax_limit _ _ A B hA hB
    (hF.continuous_comp augment_continuous) hmax hu
  let D (q : V) := ((coords q.1,decode q.2.1),decode q.2.2)
  have hD : Measurable D := (coords_continuous.measurable.comp measurable_fst).prodMk
      (decode_measurable.comp (measurable_subtype_coe.comp measurable_snd.fst)) |>.prodMk
      (decode_measurable.comp (measurable_subtype_coe.comp measurable_snd.snd))
  have hc : ∀ᵐ z ∂LeftLayerJoint.jointLaw,ContinuousAt D (B z) := by
    apply ae_of_all
    intro z
    have h1 : Continuous (fun q : V ↦ (q.2.1:ℝ)) := continuous_subtype_val.comp continuous_snd.fst
    have h2 : Continuous (fun q : V ↦ (q.2.2:ℝ)) := continuous_subtype_val.comp continuous_snd.snd
    exact ((coords_continuous.comp continuous_fst).continuousAt.prodMk
      ((decode_continuousAt (encode_abs (G z).1.2)).comp' (x:=B z) h1.continuousAt)).prodMk
      ((decode_continuousAt (encode_abs (G z).2)).comp' (x:=B z) h2.continuousAt)
  apply (H.comp_of_ae_continuousAt_eval hD hc).congr
  · exact fun n ↦ ae_of_all _ fun w ↦ by simp [D,A,decode_encode]
  · exact ae_of_all _ fun z ↦ by simp [D,B,b,G,limitJointPath,windowStat,decode_encode]


end Generic

open scoped LeftLayerKernel.EW

theorem window_joint (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω ExpWeibull.Param)
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0))
    (hd : 0<d) (hR : d≤R) (hS : 0≤S) :
    TendstoInDistribution (fun n w ↦ ((coords (windowPick hd hR hS s m n w),
      markFirst (LeftGammaRace.marks s n w)),LeftGammaJointRace.unitBulk s n w))
      atTop (fun z : W ↦ ((windowStat hd (hd.trans_le hR) hS z.1,z.1 0),z.2))
      (fun _ ↦ P) LeftLayerJoint.jointLaw := by
  apply window_joint_of hd (hd.trans_le hR) hS _ _ (windowPick_meas hd hR hS s m)
    (fitted_joint ha s m hm hd (hd.trans_le hR) hS)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  exact measure_mono (fun w hw hf ↦ hw (windowPick_max ha s m hd hR hS hn w hf))

#print axioms window_joint
end Asymptotics.LeftEWLayerWindowFit
