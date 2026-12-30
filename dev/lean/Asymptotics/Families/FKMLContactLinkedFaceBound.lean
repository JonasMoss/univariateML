module

public import Asymptotics.Families.FKMLContactLinkedFaceStationary
public import Asymptotics.Families.FKMLContactProfileLimit
import all Asymptotics.Families.FKMLContactProfileUniform
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The linked FKML contact forces a one-sided pole inequality

On a slack fit the signed empirical pole at zero cannot be strictly
negative on the fast scale. This follows from stationarity and the
one-sided comparison without conditioning on the chance of slackness.

## Deviations
A single free physical coefficient and a free contact shape. The
opposite shape is held at or above the critical threshold.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

namespace LinkedFace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

variable {L : Bool} {R D ε : ℝ}

attribute [local instance] poissonLaw_probability

theorem shift_tight (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t (pairMask L) Q) :
    BoundedInProbability P (fun n w ↦ profileRate t n*shift t (Q n w)) := by
  rcases ht.1.eq_or_lt with he|he
  · subst t
    exact boundedInProbability_of_limit ((critical_profile_limit s hm h).continuous_comp continuous_snd)
  exact boundedInProbability_of_limit
    ((fractional_profile_limit s ⟨he,ht.2⟩ hm h).continuous_comp continuous_snd)

private theorem small (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t (pairMask L) Q) (hD : 0 < D) (he : 0 < ε) :
    ∀ᶠ i in highProbability P, D*((i.1:ℝ)*|shift t (Q i.1 i.2)|) ≤ ε*profileRate t i.1 := by
  apply highProbability_of_bounded (shift_tight s ht hm h)
  intro B hB
  have hh := ((sqrt_div_profileRate ht).pow 2).const_mul (D*B)
  norm_num only [zero_pow,OfNat.ofNat_ne_zero,not_false_eq_true,mul_zero] at hh
  filter_upwards [highProbability_atTop P (profileRate_pos t),
    highProbability_atTop P (hh.eventually (ge_mem_nhds he))] with i hr hh hb
  rw [div_pow,sq_sqrt (by positivity)] at hh
  rw [norm_eq_abs,abs_mul,abs_of_pos hr] at hb
  refine (mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_left
    ((le_div_iff₀' hr).mpr hb) (by positivity : (0:ℝ) ≤ i.1)) hD.le).trans ?_
  rw [← mul_div_assoc,div_le_iff₀ (by positivity)] at hh
  field_simp
  linarith

theorem edge_window (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t (pairMask L) Q) {A : ℕ × Ω → Prop}
    (hA : ∀ R > (0:ℝ), ∀ᶠ i in highProbability P,
      margin i.1 ≤ edge (Q i.1 i.2) → |edge (Q i.1 i.2)| ≤ R/i.1 → A i) :
    ∀ᶠ i in highProbability P, A i := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  apply highProbability_of_bounded (boundedInProbability_of_limit
    (gap_limit s ⟨by linarith [ht.1],ht.2.le⟩))
  intro R hR
  have hu : (pairMask L).loc = true ∨ (pairMask L).scale = true := by cases L <;> simp [pairMask]
  filter_upwards [hA R hR,margin_floor s ht,free_rate s ⟨by linarith [ht.1],ht.2⟩ hm h rfl hu,
    highProbability_atTop P (eventually_gt_atTop (0:ℕ))] with i hA hf hd hn hb
  have hh : sampleMin (leftGaps s 1 t) i.1 i.2 - edge (Q i.1 i.2) ≤ margin i.1 := hd.2
  have hl : margin i.1 ≤ edge (Q i.1 i.2) := by linarith
  apply hA hl
  rw [abs_of_nonneg ((margin_mem hn).1.le.trans hl)]
  apply (sub_nonneg.mp hd.1).trans
  exact (le_div_iff₀' (Nat.cast_pos.mpr hn)).mpr ((le_abs_self _).trans hb)

theorem slack (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t (pairMask L) Q) (he : 0 < ε) :
    ∀ᶠ i in highProbability P, (Q i.1 i.2).2.1 ≠ 1 →
      -ε ≤ sign L * (rawPole s t i.1 i.2 0/profileRate t i.1) := by
  have ht' : t ∈ Ico (-1:ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
  have ht₀ : 0 < t := by linarith [ht.1]
  have hi : ∀ᶠ i in highProbability P, (∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1) ∧
      Q i.1 i.2 ∈ holds t (pairMask L) ∧
      IsMaxOn (logTotal s t i.1 i.2) (holds t (pairMask L)) (Q i.1 i.2) := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [h,sample_interior s] with w hw hp
    exact ⟨hp,hw n hn⟩
  have hc := Clearance.fit_limit s ht' hm h
  have hnear : ∀ᶠ i in highProbability P,
      |shift t (Q i.1 i.2)|+|edge (Q i.1 i.2)| ≤ 1/256 := by
    have h₀ : ContinuousAt (fun q : Chart ↦ |shift t q|+|edge q|) (trueParam 1 t) := by
      unfold shift edge
      fun_prop (disch := norm_num [trueParam])
    exact (h₀.tendsto.comp hc).eventually (ge_mem_nhds (by norm_num [trueParam,shift,edge]))
  have hδ : 0 < ε/3 := by positivity
  have hnoise := (profile_noise_small s L ht).abs
  rw [abs_zero] at hnoise
  apply edge_window s ht hm h
  intro R hR
  obtain ⟨D,hD,herr⟩ := sum_error s L ht hR
  filter_upwards [hi,hnear,herr,small s ht hm h hD hδ,hnoise.eventually (ge_mem_nhds hδ),
    highProbability_atTop P (margin_error ht hδ hR hD),highProbability_atTop P (profileRate_pos t),
    hc.eventually (Metric.ball_mem_nhds _ (by norm_num : (0:ℝ) < 1/2)),
    highProbability_atTop P (eventually_gt_atTop (0:ℕ))]
    with i hi hclose herr hsmall hn hmargin hr hx hsize he' hR' hne
  obtain ⟨hp,hq,hmax⟩ := hi
  have ha : (Q i.1 i.2).2.1 ∈ Ioo (0:ℝ) 1 :=
    ⟨by linarith [(near_scale hx).2.2],lt_of_le_of_ne hq.1.2.1.2 hne⟩
  obtain ⟨v,hv,hz⟩ := stationary s ht hsize hp hq hmax ha
  obtain ⟨hc',heq⟩ := path_recovers ht₀ hq ha.1 rfl
  have hh := herr _ _ v hc' hclose hR' he'
  rw [heq] at hh
  have hb := hh ha.2 hv
  simp only [hz,truth L ht,basePole,Finset.sum_add_distrib] at hb
  rw [abs_div,abs_of_pos hr,div_le_iff₀ hr] at hn
  change |∑ j ∈ Finset.range i.1, smoothPart L t (s.obs j i.2)| ≤ ε/3*profileRate t i.1 at hn
  have hh' := hmargin _ hR'
  rw [← mul_div_assoc,le_div_iff₀ hr,rawPole]
  cases L <;> simp only [sign,Bool.false_eq_true,↓reduceIte] at hb ⊢ <;>
    linarith only [hsmall,hh',hb,abs_le.mp hn]

end LinkedFace
end Asymptotics.FKMLContact
