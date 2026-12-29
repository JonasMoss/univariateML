module

public import Asymptotics.Families.FKMLTransitionFastControl
public import Asymptotics.Families.FKMLTransitionTransfer
import all Asymptotics.Families.FKMLTransitionTransfer
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Critical localization with a moving fractional endpoint, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLMixed Asymptotics.Face
open Asymptotics.FKMLCritical Asymptotics.Endpoint
namespace Asymptotics.FKMLTransition

local notation "c" => (1/2:ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {t : ℝ} {H K : ℕ → Ω → ℝ}

private theorem split_error {x y a b : ℝ} (h : |x+y| ≤ a+b) (ha : 0 ≤ a) (hb : 0 ≤ b) :
    ∃ U D : ℝ, x+U+D = 0 ∧ |U| ≤ |y|+b ∧ |D| ≤ a := by
  rw [abs_le] at h
  rcases le_total (x+y) (-a) with h1|h1
  · exact ⟨-x-a,a,by ring,abs_le.mpr ⟨by linarith [neg_le_abs y],
      by linarith [le_abs_self y]⟩,(abs_of_nonneg ha).le⟩
  rcases le_total (x+y) a with h2|h2
  · exact ⟨y,-(x+y),by ring,by linarith,by rw [abs_neg,abs_le]; exact ⟨h1,h2⟩⟩
  exact ⟨-x+a,-a,by ring,abs_le.mpr ⟨by linarith [neg_le_abs y],
    by linarith [le_abs_self y]⟩,by rw [abs_neg,abs_of_nonneg ha]⟩

private theorem critical_noise (s : IIDSample P unitLaw) (ht : t ∈ Ioo c 1) :
    BoundedInProbability P (scaledSum s (smoothTerm c t) c) := by
  have hc : c ∈ Range := by constructor <;> norm_num
  have hm := smooth ht hc ht.1.le
  have hs : MemLp (smoothTerm c t) 2 unitLaw := by
    let m := ∫ x, x⁻¹ ∂gapLaw c t
    apply (memLp_const (120 + |m|)).mono' hm.1.aestronglyMeasurable
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
    simpa only [smoothTerm,basePole,poleTerm,add_zero,norm_eq_abs,
      show 1-2*c = 0 by norm_num,rpow_zero,mul_one] using
        remainder_bound_wide hc ⟨ht.1.le,ht.2⟩ m hp
  rw [show scaledSum s (smoothTerm c t) c = normalizedScore s (smoothTerm c t) by
    funext n w
    simp only [scaledSum,normalizedScore,smul_eq_mul,sqrt_eq_rpow,div_eq_inv_mul]]
  exact boundedInProbability_of_limit (FKMLRegular.centered_clt s hm.1 hs hm.2.2.1)

private theorem critical_event (s : IIDSample P unitLaw) (g : IIDSample P (gapLaw c t))
    (ht : t ∈ Ioo c 1) (hc : Control s g H K)
    (hm : ∀ n, AEMeasurable (H n) P) (hm' : ∀ n, AEMeasurable (K n) P)
    {B δ : ℝ} (hB : 0 ≤ B) (hδ : 0 < δ) :
    ∀ᶠ i in highProbability P, |K i.1 i.2| ≤ |H i.1 i.2| + B/√(i.1:ℝ) →
      |factor i.1 * scaled c H i.1 i.2 - reference g i.1 i.2| < δ := by
  have hr := dom (show t ∈ Range from ⟨ht.1.le,ht.2⟩)
  apply highProbability_of_bounded (boundedInProbability_of_limit (reference_limit g hr))
  intro R hR
  apply highProbability_of_bounded (critical_noise s ht)
  intro L hL
  let k := min (1/2) (δ/32/R)
  have hk : 0 < k := by unfold k; positivity
  have hk' : k ≤ 1/2 := min_le_left _ _
  have hkR : k*R ≤ δ/32 := (le_div_iff₀ hR).mp (min_le_right _ _)
  obtain ⟨M,hM,h⟩ := hc k ⟨hk,hk'⟩
  have hgood := (global_loss g hr hδ one_pos).and (FKMLCritical.window g hr one_pos one_pos)
  refine highProbability_of_ae_imp hgood ?_ ?_
  · intro n
    have hu : AEMeasurable (scaledSum s (smoothTerm c t) c n) P := by
      have hf := (smooth ht (show c ∈ Range by constructor <;> norm_num) ht.1.le).1
      exact (Finset.aemeasurable_fun_sum (Finset.range n) fun j _ ↦
        hf.comp_aemeasurable (s.law j).aemeasurable).div_const _
    have hg := (reference_limit g hr).forall_aemeasurable n
    have hx : AEMeasurable (scaled c H n) P := aemeasurable_const.mul (hm n)
    simp only [imp_iff_not_or,ofPred_or]
    exact (nullMeasurableSet_le hu.norm aemeasurable_const).compl.union
      ((nullMeasurableSet_le hg.norm aemeasurable_const).compl.union
      ((nullMeasurableSet_le (hm' n).norm ((hm n).norm.add aemeasurable_const)).compl.union
        (nullMeasurableSet_lt ((aemeasurable_const.mul hx).sub hg).norm aemeasurable_const)))
  filter_upwards [h] with w hw
  filter_upwards [hw,eventually_gt_atTop 1,factor_limit.eventually (eventually_ge_atTop 1),
    factor_limit.eventually (eventually_ge_atTop ((L+M*B)/(δ/32)))]
    with n hn hn' hf hL' hU hbound hg hK
  have hs := hn.2 B hB hK
  rw [← sqrt_eq_rpow,div_self (by positivity),mul_one] at hs
  obtain ⟨U,D,he,hu,hd⟩ := split_error hs (by positivity) (by positivity)
  have hsmall : |U| ≤ δ/32*factor n := by
    rw [mul_comm]
    exact hu.trans ((add_le_add hbound le_rfl).trans ((div_le_iff₀ (by positivity)).mp hL'))
  refine stationary_close g hn' hR hδ hk hk' hkR hf hg hsmall hn.1 he ?_
    (hU.2 0 (by norm_num)).1 hU.1.1 hU.1.2.2
  intro a ha _
  rcases ha with rfl|rfl <;> simp only [one_mul,neg_mul] <;> linarith [abs_le.mp hd]

theorem critical_error (s : IIDSample P unitLaw) (g : IIDSample P (gapLaw c t))
    (ht : t ∈ Ioo c 1) (hc : Control s g H K)
    (hm : ∀ n, AEMeasurable (H n) P) (hm' : ∀ n, AEMeasurable (K n) P)
    {Z : ℕ → Ω → ℝ} (hz : BoundedInProbability P Z)
    (he : ∀ n w, |H n w| ≤ |K n w| → Z n w = scaled t K n w) :
    TendstoInMeasure P (fun n w ↦ factor n * scaled c H n w - reference g n w)
      atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro δ hδ
  suffices ∀ᶠ i in highProbability P,
      |factor i.1 * scaled c H i.1 i.2 - reference g i.1 i.2| < δ by
    simpa only [norm_eq_abs,sub_zero,not_lt] using highProbability_iff.mp this
  apply highProbability_of_bounded hz
  intro B hB
  filter_upwards [critical_event s g ht hc hm hm' hB.le hδ,
    highProbability_atTop P (eventually_gt_atTop 0),
    highProbability_atTop P ((root_ratio ht).eventually (ge_mem_nhds one_pos))]
    with i hi hn hratio hb
  apply hi
  rcases le_total |K i.1 i.2| |H i.1 i.2| with h|h
  · exact h.trans (le_add_of_nonneg_right (by positivity))
  have hp := rpow_pos_of_pos (Nat.cast_pos.mpr hn : (0:ℝ)< i.1) t
  rw [he _ _ h,scaled,norm_eq_abs,abs_mul,abs_of_pos hp] at hb
  have hpow := (div_le_one hp).mp hratio
  apply le_add_of_nonneg_of_le (abs_nonneg _)
  rw [le_div_iff₀ (by positivity),mul_comm]
  exact (mul_le_mul_of_nonneg_right hpow (abs_nonneg _)).trans hb

end Asymptotics.FKMLTransition
