module

public import Asymptotics.Families.FKMLTransitionLoss
import all Asymptotics.Families.FKMLMixedHeldPole
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniform separation for the critical–fractional criterion

Issue #142. The family of competitors need not be bounded. A tight
random bound on the nearest fractional gap controls the loss modulus.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
open Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLTransition

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ioo c 1) (C : Submodule ℝ V)

def optimum (n : ℕ) (w : Ω) := (project ht C (both s ht n w)).1

private theorem critical_separation {δ : ℝ} (hd : 0 < δ) :
    ∀ᶠ i in highProbability P, ∀ x, allowed (leftGaps s c t) i.1 i.2 x →
      gain (leftGaps s c t) i.1 i.2 (criticalFit s ht i.1 i.2) -
        gain (leftGaps s c t) i.1 i.2 x < δ^2/16 → |x-criticalFit s ht i.1 i.2| < δ := by
  let y := leftGaps s c t
  filter_upwards [global_loss y (domain_mem ht) (half_pos hd) one_pos,
    oracle_max y (domain_mem ht),oracle_close y (domain_mem ht) (half_pos hd)]
    with i hl hm hc x hx h
  let a := reference y i.1 i.2
  let b := criticalFit s ht i.1 i.2
  have hu : gain y i.1 i.2 a ≤ gain y i.1 i.2 b := hm.2 hl.1
  have he : |x-a| < δ/2 := by
    by_contra! hfar
    have h1 := hl.2.2 x hx hfar
    change gain y i.1 i.2 b - gain y i.1 i.2 x < δ^2/16 at h
    change δ/2/4 * |x-a| ≤ gain y i.1 i.2 a - gain y i.1 i.2 x at h1
    nlinarith only [hu,h,h1,mul_le_mul_of_nonneg_left hfar hd.le]
  have hb : |b-a| < δ/2 := hc.1
  change |x-b| < δ
  rw [abs_lt] at he hb ⊢
  constructor <;> linarith

theorem separation {A : ℕ → Ω → Set Coordinates}
    (ha : ∀ ε > (0:ℝ), ∀ᶠ i in highProbability P, ∀ p ∈ A i.1 i.2,
      p ∈ feasible s C t i.1 i.2 ∧
      value s t i.1 i.2 (optimum s ht C i.1 i.2) - value s t i.1 i.2 p < ε)
    {δ : ℝ} (hd : 0 < δ) :
    ∀ᶠ i in highProbability P, ∀ p ∈ A i.1 i.2, ‖p - optimum s ht C i.1 i.2‖ < δ := by
  let g := rightGaps s c t
  have ht' : t ∈ Ioo (0:ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
  have hp : ∀ᶠ i in highProbability P, ∀ j, 0 < g.obs j i.2 := by
    apply highProbability_of_ae
    filter_upwards with n
    apply ae_all_iff.mpr
    intro j
    exact ((g.law j).ae_iff (by fun_prop : Measurable (fun x : ℝ ↦ 0 < x))).mpr
      (gap_pos_ae ht'.1 FKMLDouble.half_domain)
  apply highProbability_of_bounded (FKMLMixed.min_tight ht FKMLDouble.half_domain g)
  intro M hM
  apply highProbability_of_bounded
    (boundedInProbability_of_limit ((project_limit s ht C).continuous_comp continuous_fst.fst.snd))
  intro R hR
  let k := (curvature ht).curvature/2
  have hk : 0 < k := half_pos (curvature ht).positive
  let b := (1/t-1)*((δ/(M+R+δ))^2/4)
  have hb : 0 < b := mul_pos (sub_pos.mpr (exponent ht).1) (by positivity)
  filter_upwards [ha _ (by positivity : 0 < min (δ^2/16) (min b (k*δ^2))),
    highProbability_atTop P (eventually_gt_atTop 0),hp,critical_separation s ht hd,
    project_max s ht C] with i h hn hy hc hm hr hmin p hp'
  let a := optimum s ht C i.1 i.2
  let L := value s t i.1 i.2
  obtain ⟨hfeas,hgap⟩ := h p hp'
  have htest (q : Coordinates) (hq : q ∈ feasible s C t i.1 i.2) :
      L q - L p < min (δ^2/16) (min b (k*δ^2)) :=
    (sub_le_sub_right (show L q ≤ L a from hm.2.1 hq) _ |>.trans_lt hgap)
  have h1 := htest ((a.1.1,p.1.2),p.2) ⟨⟨hm.1.1.1,hfeas.1.2⟩,hfeas.2⟩
  have h2 := htest ((p.1.1,a.1.2),p.2) ⟨⟨hfeas.1.1,hm.1.1.2⟩,hfeas.2⟩
  have h3 := htest (p.1,a.2) ⟨hfeas.1,hm.1.2⟩
  simp only [L,value,lt_min_iff] at h1 h2 h3
  rw [Prod.norm_def,Prod.fst_sub,Prod.snd_sub,max_lt_iff,Prod.norm_def,Prod.fst_sub,
    Prod.snd_sub,max_lt_iff,norm_eq_abs,norm_eq_abs]
  refine ⟨⟨hc _ hfeas.1.1 ?_,?_⟩,?_⟩
  · change FKMLCritical.gain _ _ _ a.1.1 - FKMLCritical.gain _ _ _ _ < _
    linarith only [h1.1]
  · by_contra! hfar
    have hmin' : (i.1:ℝ)^t * Threshold.sampleMin g i.1 i.2 + a.1.2 ≤ M+R :=
      add_le_add ((le_abs_self _).trans hmin) ((le_abs_self _).trans hr)
    have hu : b ≤ objective t c (rightGaps s c t) i.1 i.2 a.1.2 -
        objective t c (rightGaps s c t) i.1 i.2 p.1.2 :=
      fractional_loss ht g hn (fun j _ ↦ hy j) hm.1.1.2
        (poleFit_spec ht' FKMLDouble.half_domain g hn i.2).2 hmin' hd hfeas.1.2 hfar
    linarith only [hu,h2.2.1]
  by_contra! hfar
  have hu : k*‖p.2-a.2‖^2 ≤ criterion (information t) (scores s t i.1 i.2).2 p.2 -
      criterion (information t) (scores s t i.1 i.2).2 a.2 :=
    FKMLDouble.fit_growth (curvature ht) C _ _ hfeas.2
  have hv : k*δ^2 ≤ k*‖p.2-a.2‖^2 :=
    mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hd.le hfar 2) hk.le
  linarith only [hu,hv,h3.2.2]

end Asymptotics.FKMLTransition
