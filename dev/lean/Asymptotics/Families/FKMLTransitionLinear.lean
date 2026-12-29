module

public import Asymptotics.Families.FKMLTransitionQuadratic
import all Asymptotics.Families.FKMLMixedHeldPole
import all Asymptotics.Families.FKMLTransitionSeparation
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Linear loss outside bounded endpoint windows, issue #142 -/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
open Asymptotics.Face Asymptotics.FKMLGlobal Asymptotics.Endpoint
namespace Asymptotics.FKMLTransition

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ioo c 1) {R : ℝ}

def DataBound (R : ℝ) (n : ℕ) (w : Ω) :=
  ‖both s ht n w‖ ≤ R ∧ |reference (leftGaps s c t) n w| ≤ R ∧
  |FKMLMixed.residualAt (rightGaps s c t) n w 0| ≤ R ∧
  (n:ℝ)^t * Threshold.sampleMin (rightGaps s c t) n w ≤ R

theorem bounded_data {Q : ℕ × Ω → Prop}
    (h : ∀ R > (0:ℝ), ∀ᶠ i in highProbability P, DataBound s ht R i.1 i.2 → Q i) :
    ∀ᶠ i in highProbability P, Q i := by
  apply highProbability_of_bounded (boundedInProbability_of_limit (both_limit s ht))
  intro A hA
  apply highProbability_of_bounded (boundedInProbability_of_limit
    (reference_limit (leftGaps s c t) (domain_mem ht)))
  intro B hB
  apply highProbability_of_bounded
    (FKMLMixed.truth_tight ht FKMLDouble.half_domain (rightGaps s c t))
  intro D hD
  apply highProbability_of_bounded
    (FKMLMixed.min_tight ht FKMLDouble.half_domain (rightGaps s c t))
  intro E hE
  filter_upwards [h (A+B+D+E) (by positivity)] with i hi he hd hb ha
  exact hi ⟨ha.trans (by linarith),hb.trans (by linarith),hd.trans (by linarith),
    (le_abs_self _).trans (he.trans (by linarith))⟩

private theorem linear {D : Set ℝ} {L : ℝ → ℝ} {b g : ℝ}
    (hb : 0 < b) (hb' : b ≤ 1) (hR : 0 < R)
    (hc : ConcaveOn ℝ D L) (hg : g ∈ D) (hm : IsMaxOn L D g)
    (hg' : |g| ≤ R) (hl : |L g| ≤ R)
    (hs : ∀ x ∈ D, 1 ≤ |x-g| → b ≤ L g - L x) (x : ℝ) (hx : x ∈ D) :
    L x + b * |x| ≤ 2*R+1 := by
  have hu : |x| ≤ |x-g|+R := by
    simpa using (abs_add_le (x-g) g).trans (add_le_add le_rfl hg')
  have h1 := (le_abs_self _).trans hl
  have h2 := mul_le_mul_of_nonneg_right hb' hR.le
  rcases le_total |x-g| 1 with hd|hd
  · linarith only [show L x ≤ L g from hm hx,h1,mul_le_mul_of_nonneg_right hb' (abs_nonneg x),hu,hd]
  let a := 1/|x-g|
  have hp := one_pos.trans_le hd
  have ha : 0 < a := by unfold a; positivity
  have hy : 0 ≤ 1-a := sub_nonneg.mpr ((div_le_one hp).mpr hd)
  have he : a + (1-a) = 1 := by ring
  have hz := hc.1 hx hg ha.le hy he
  have hi := hc.2 hx hg ha.le hy he
  simp only [smul_eq_mul] at hz hi
  have hw : a * |x-g| = 1 := div_mul_cancel₀ _ hp.ne'
  have hh := hs _ hz (by
    rw [show a*x+(1-a)*g-g = a*(x-g) by ring,abs_mul,abs_of_pos ha,hw])
  have H : b * |x-g| ≤ L g-L x := by
    apply le_of_mul_le_mul_left _ ha
    rw [← mul_assoc,mul_comm a b,mul_assoc,hw]
    linarith only [hi,hh]
  linarith only [H,h1,h2,mul_le_mul_of_nonneg_left hu hb.le]

theorem linear_loss (hR : 0 < R) :
    ∃ b > (0:ℝ), ∀ᶠ i in highProbability P, DataBound s ht R i.1 i.2 →
      ∀ x y, allowed (leftGaps s c t) i.1 i.2 x → y ∈ region t c (rightGaps s c t) i.1 i.2 →
      fixedValue s t i.1 i.2 x y + b*(|x|+|y|) ≤ 4*R+2 := by
  let g := leftGaps s c t
  let u := rightGaps s c t
  let b := min (1^2/16) ((1/t-1)*((1/(R+R+1))^2/4))
  have ha := sub_pos.mpr (exponent ht).1
  have hb : 0 < b := by unfold b; positivity
  have hb' : b ≤ 1 := (min_le_left _ _).trans (by norm_num)
  have ht' : t ∈ Ioo (0:ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
  refine ⟨b,hb,?_⟩
  filter_upwards [critical_separation s ht one_pos,oracle_max g (domain_mem ht),
    highProbability_atTop P (eventually_gt_atTop 1)] with i hs hm hn h x y hx hy
  have hl (j) (_ : j < i.1) : 0 < criticalRate i.1 * g.obs j i.2 :=
    mul_pos (FKMLDouble.rate_pos hn) (gap_inside half_mem.1 ht'.1 (inside_mem _)).1
  have hr (j) (_ : j < i.1) : 0 < u.obs j i.2 :=
    (gap_inside ht'.1 half_mem.1 (rev (inside_mem _))).1
  have hL := (norm_fst_le (both s ht i.1 i.2).2).trans ((norm_snd_le _).trans h.1)
  have hF := (norm_fst_le _).trans h.1
  have H := linear hb hb' hR (L := FKMLCritical.gain g i.1 i.2)
    (contrast_concave _ hl) hm.1 hm.2 ((norm_fst_le _).trans hL) ((norm_snd_le _).trans hL)
    (fun z hz hd ↦ (min_le_left _ _).trans (le_of_not_gt fun he ↦
      (not_lt.mpr hd) (hs z hz he))) x hx
  have hn0 : 0 < i.1 := by omega
  obtain ⟨hfe,hz⟩ := poleFit_spec ht' FKMLDouble.half_domain u hn0 i.2
  have hy' : |oracle s ht i.1 i.2| ≤ R := (norm_fst_le _).trans hF
  have hmin := add_le_add h.2.2.2 ((le_abs_self _).trans hy')
  have I := linear hb hb' hR (L := objective t c u i.1 i.2)
    (canonical_concave (exponent ht).1 u hn0 hr) hfe
    (score_optimal (exponent ht).1 u hn0 hr hfe hz) hy' ((norm_snd_le _).trans hF)
    (fun z hzz hd ↦ (min_le_right _ _).trans
      (fractional_loss ht u hn0 hr hfe hz hmin one_pos hzz hd)) y hy
  unfold fixedValue
  dsimp only [g,u] at *
  linarith only [H,I]

end Asymptotics.FKMLTransition
