module

public import Asymptotics.Families.HuberGaussianWindow
public import Asymptotics.Basic.Limit
import PaperLib.Probability.FunctionalLimit.ContinuousMapping

set_option linter.style.header false

/-! # Joint gain, maximizing cutoff and nuisance score after refitting

A uniformly negligible change in the gain path preserves the product
limit. A measurable change of width coordinate need only be continuous
at positive widths. This permits reporting the normal shift on a
window containing the infinite cutoff.

## Deviations

The conclusion is local. It keeps the score as a mark and imposes no
uniqueness condition on the finite sample likelihood.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.CubicGaussian
noncomputable section

open GB2Cubic (Window Paths width best best_measurable best_max outcome outcome_continuous)
variable {T j : ℝ} {C : Window → Window → ℝ}
  {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)

def Report (P : Measure Ω) [IsProbabilityMeasure P] (T j : ℝ)
    (C : Window → Window → ℝ) (r : ℝ → ℝ)
    (L : ℕ → Ω → Paths) (Y : ℕ → Ω → V) (N : Measure V) [IsProbabilityMeasure N] :=
  ∃ Q : ProbabilityMeasure Paths, Marginals C Q ∧
    (∀ᵐ f ∂(Q : Measure Paths), 0 < (solution T j f).1 ∧ 0 < (solution T j f).2) ∧
    TendstoInDistribution (fun n ω ↦ (L n ω, Y n ω)) atTop
      (Prod.map (fun f : Paths ↦ f + penalty T j) id)
      (fun _ ↦ P) ((Q : Measure Paths).prod N) ∧
    Tendsto (fun n ↦ P {ω | ∀ t, L n ω t ≤ 0}) atTop (𝓝 0) ∧
    (∀ n, AEMeasurable (fun ω ↦ best (L n ω)) P) ∧
    ∀ a : ℕ → Ω → Window, (∀ n, AEMeasurable (a n) P) →
      Tendsto (fun n ↦ P {ω | ¬ IsMaxOn (L n ω) univ (a n ω)}) atTop (𝓝 0) →
      TendstoInDistribution
        (fun n ω ↦ ((r (width T (a n ω)),L n ω (a n ω)),Y n ω)) atTop
        (fun z : Paths × V ↦ (Prod.map r id (solution T j z.1),z.2))
        (fun _ ↦ P) ((Q : Measure Paths).prod N)

variable {L G : ℕ → Ω → Paths} {Y : ℕ → Ω → EuclideanSpace ℝ (Fin d)}
  {N : Measure (EuclideanSpace ℝ (Fin d))} [IsProbabilityMeasure N] {Q : ProbabilityMeasure Paths}

private theorem gain_positive (H : Conditions T j C) (hm : Marginals C Q)
    (hT : 0 < T) (hj : 0 < j)
    (h : TendstoInDistribution (fun n ω ↦ (L n ω, Y n ω)) atTop
      (Prod.map (fun f : Paths ↦ f + penalty T j) id)
      (fun _ ↦ P) ((Q : Measure Paths).prod N)) :
    Tendsto (fun n ↦ P {ω | ∀ t, L n ω t ≤ 0}) atTop (𝓝 0) := by
  let F := {p : Paths × V | ∀ t, p.1 t ≤ 0}
  have hf : IsClosed F := by
    simp only [F,ofPred_forall]
    exact isClosed_iInter fun s ↦ isClosed_le
      ((continuous_eval_const s).comp continuous_fst) continuous_const
  have h0 : ((Q : Measure Paths).prod N).map
      (Prod.map (fun f : Paths ↦ f + penalty T j) id) F = 0 := by
    rw [Measure.map_apply_of_aemeasurable h.aemeasurable_limit hf.measurableSet]
    apply measure_eq_zero_iff_ae_notMem.mpr
    filter_upwards [Measure.quasiMeasurePreserving_fst.ae (positive H hm hT hj)] with z hz
    exact fun h ↦ hz.2.not_ge (h _)
  have hl := ProbabilityMeasure.limsup_measure_closed_le_of_tendsto h.tendsto hf
  refine tendsto_order.2 ⟨fun _ h ↦ .of_forall fun _ ↦ h.trans_le bot_le,?_⟩
  intro ε hε
  have he := eventually_lt_of_limsup_lt (hl.trans_lt (h0.trans_lt hε))
    (show atTop.IsBoundedUnder (· ≤ ·) (fun n ↦ (P.map (fun w ↦ (L n w,Y n w))) F)
      from ⟨⊤,.of_forall fun _ ↦ le_top⟩)
  filter_upwards [he] with n hn
  change P.map (fun w ↦ (L n w,Y n w)) F < ε at hn
  rw [Measure.map_apply_of_aemeasurable (h.forall_aemeasurable n) hf.measurableSet] at hn
  exact hn

theorem report_transfer (H : Conditions T j C) (hm : Marginals C Q)
    (hT : 0 < T) (hj : 0 < j) {r : ℝ → ℝ} (hr : Measurable r)
    (hc : ∀ x, 0 < x → ContinuousAt r x)
    (hG : TendstoInDistribution (fun n ω ↦ (G n ω, Y n ω)) atTop
      (Prod.map (fun f : Paths ↦ f + penalty T j) id)
      (fun _ ↦ P) ((Q : Measure Paths).prod N))
    (hL : ∀ n, AEMeasurable (L n) P)
    (he : TendstoInMeasure P (fun n ω ↦ L n ω - G n ω) atTop (fun _ ↦ 0)) :
    Report P T j C r L Y N := by
  have h : TendstoInDistribution (fun n ω ↦ (L n ω, Y n ω)) atTop
      (Prod.map (fun f : Paths ↦ f + penalty T j) id)
      (fun _ ↦ P) ((Q : Measure Paths).prod N) := by
    refine limit_of_sub_tendstoInMeasure hG (fun n ↦
      (hL n).prodMk (measurable_snd.comp_aemeasurable (hG.forall_aemeasurable n))) ?_
    apply tendstoInMeasure_iff_dist.mpr
    intro ε hε
    simpa only [dist_zero_right,Prod.norm_def,Prod.fst_sub,Prod.snd_sub,
      sub_self,norm_zero,max_eq_left (norm_nonneg _)] using
      tendstoInMeasure_iff_dist.mp he ε hε
  have hp := positive H hm hT hj
  refine ⟨Q,hm,hp,h,gain_positive H hm hT hj h,fun n ↦
    best_measurable.comp_aemeasurable (hL n),?_⟩
  intro a ha hmax
  have hw : TendstoInDistribution (fun n ω ↦ (outcome T (L n ω) (a n ω),Y n ω))
      atTop (fun z : Paths × V ↦ (solution T j z.1,z.2))
      (fun _ ↦ P) ((Q : Measure Paths).prod N) := by
    let R (z : (Paths × V) × Window) := (outcome T z.1.1 z.2,z.1.2)
    have hR : Continuous R := ((outcome_continuous T).comp
      (continuous_fst.fst.prodMk continuous_snd)).prodMk continuous_fst.snd
    have hdiag := h.continuous_comp (g := fun z : Paths × V ↦ (z,z.1)) (by fun_prop)
    apply compact_winner_report hR hdiag
    · exact fun n ↦ hR.measurable.comp_aemeasurable ((h.forall_aemeasurable n).prodMk (ha n))
    · exact hR.measurable.comp_aemeasurable (h.aemeasurable_limit.prodMk
        (best_measurable.comp_aemeasurable (measurable_fst.comp_aemeasurable h.aemeasurable_limit)))
    · refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hmax
        (fun _ ↦ bot_le) (fun n ↦ measure_mono ?_)
      exact fun ω h' hw ↦ h' ⟨a n ω,hw,rfl⟩
    · filter_upwards [Measure.quasiMeasurePreserving_fst.ae
        (unique H hm hT hj (penalty T j))] with z hz t ht
      rw [hz _ _ ht (best_max _)]
      rfl
  apply hw.comp_of_ae_continuousAt_eval
    (g := Prod.map (Prod.map r (id : ℝ → ℝ)) (id : V → V))
    ((hr.prodMap measurable_id).prodMap measurable_id)
  filter_upwards [Measure.quasiMeasurePreserving_fst.ae hp] with z hz
  exact ((hc _ hz.1).prodMap continuousAt_id).prodMap continuousAt_id

end
end Asymptotics.CubicGaussian
end
