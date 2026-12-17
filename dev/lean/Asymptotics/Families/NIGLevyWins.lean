module

public import Asymptotics.Families.NIGLevyProjection
public import Asymptotics.Families.NIGLevyReject
public import Asymptotics.Families.NIGLevyStrict
public import Asymptotics.Families.NIGLevySelector
public import Asymptotics.Families.NIGLevyWitness
public import Asymptotics.Families.NIGLevyAttain
public import Asymptotics.Families.NIGIGAway
import Mathlib.Tactic

set_option linter.style.header false

/-! # Exact branch decision at Lévy truth

A positive signal separates the projected fit from every inverse
Gaussian witness. For a negative signal the normal derivative and
the chord comparison strictly exclude ordinary winners, even at
arbitrarily small positive noise.

## Deviations

Uniform localization of near-optimal ordinary trials is a hypothesis.
Both fitting masks use oriented distances from the true threshold.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGLevySelect
open NIGContinuationIGLaw NIGLevyExpansion NIGLevyProfile NIGSecondIGTrace Face

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {h : ℝ} {held : Bool} {d : ℕ}
  (g : Geometry held h d) (s : IIDSample P (law h 0))

private theorem positive {n : ℕ} (hn : 0 < n) {ω : Ω} {a : ℝ}
    (hz : a ≤ g.signal s n ω) (ha : 0 < a)
    (he : ∀ p, Close held s n ω p → 0 ≤ p.2.1 ∧
      ‖√(n : ℝ) • shift h (chart p) - g.projected s n ω‖ < a / 2) :
    ¬IGWin held 0 (data s n ω) := by
  rintro ⟨σ,H,T,u,hs,hw⟩
  have hd := (face_close s hn hs hw he).2
  have hl := (PiLp.norm_apply_le _ 2).trans hd
  change |√(n:ℝ)*0 - g.projected s n ω 2| ≤ a/2 at hl
  rw [(g.projected_spec s n ω).2,max_eq_right (ha.le.trans hz),mul_zero,zero_sub,
    abs_neg,abs_of_pos (ha.trans_le hz)] at hl
  linarith

theorem top_close {n : ℕ} {ω : Ω} {p : Param}
    (hp : RawFinite held 0 (data s n ω) p) : Close held s n ω p := by
  refine ⟨hp.1,fun q hq ↦ ?_⟩
  rw [sampleLogLikelihood_eq_fin,sampleLogLikelihood_eq_fin]
  exact (hp.2 q hq).trans (le_add_of_nonneg_right (by positivity))

private theorem reset_scale (v : V) (c : ℝ) : setNoise (c • v) 0 = c • setNoise v 0 := by
  ext i
  fin_cases i <;> simp [setNoise]

variable [IsProbabilityMeasure P]

private theorem measurable_window (n : ℕ) (a R : ℝ) :
    NullMeasurableSet {ω | a ≤ |g.signal s n ω| → ‖g.projected s n ω‖ ≤ R →
      (Finite held 0 (data s n ω) ↔ 0 < g.signal s n ω) ∧
      (IGWin held 0 (data s n ω) ↔ g.signal s n ω < 0) ∧ g.signal s n ω ≠ 0} P := by
  have hz := (g.mom.clt s).forall_aemeasurable n
  have hx : AEMeasurable (g.signal s n) P :=
    (NIGNoiseDecision.continuous_inward _ _).measurable.comp_aemeasurable hz
  have ha : NullMeasurableSet {ω | a ≤ |g.signal s n ω|} P :=
    by simpa only [Real.norm_eq_abs] using (nullMeasurableSet_le aemeasurable_const hx.norm :
      NullMeasurableSet {ω | a ≤ ‖g.signal s n ω‖} P)
  have hr : NullMeasurableSet {ω | ‖g.projected s n ω‖ ≤ R} P :=
    (g.projected_meas s n).norm.nullMeasurable measurableSet_Iic
  have hd : AEMeasurable (data s n) P :=
    AEMeasurable.of_eval (fun i ↦ (s.law i).aemeasurable)
  have hf : NullMeasurableSet {ω | Finite held 0 (data s n ω)} P :=
    hd.nullMeasurable (measurable_finite held 0 n)
  have hi : NullMeasurableSet {ω | IGWin held 0 (data s n ω)} P :=
    hd.nullMeasurable (measurable_ig held 0 n)
  have h1 : NullMeasurableSet {ω | 0 < g.signal s n ω} P := hx.nullMeasurable measurableSet_Ioi
  have h2 : NullMeasurableSet {ω | g.signal s n ω < 0} P := hx.nullMeasurable measurableSet_Iio
  have h3 : NullMeasurableSet {ω | g.signal s n ω ≠ 0} P :=
    hx.nullMeasurable (measurableSet_singleton (0:ℝ)).compl
  simp only [iff_iff_implies_and_implies,imp_iff_not_or,ofPred_or,ofPred_and]
  exact ha.compl.union (hr.compl.union (((hf.compl.union h1).inter (h1.compl.union hf)).inter
    (((hi.compl.union h2).inter (h2.compl.union hi)).inter h3)))

theorem decision (hh : 0 < h) (g : Geometry held h d) (s : IIDSample P (law h 0))
    (hu : ∀ ε : ℝ, 0 < ε → ∀ᶠ i in highProbability P, ∀ p, Close held s i.1 i.2 p →
      0 ≤ p.2.1 ∧ ‖√(i.1:ℝ) • shift h (chart p) - g.projected s i.1 i.2‖ < ε) :
    ∀ᶠ i in highProbability P,
      (Finite held 0 (data s i.1 i.2) ↔ 0 < g.signal s i.1 i.2) ∧
      (IGWin held 0 (data s i.1 i.2) ↔ g.signal s i.1 i.2 < 0) ∧ g.signal s i.1 i.2 ≠ 0 := by
  have hx := (g.mom.clt s).continuous_comp (NIGNoiseDecision.continuous_inward g.J g.i)
  apply highProbability_of_bounded (g.tight s)
  intro R hR
  apply highProbability_of_away hx (NIGNoiseDecision.signs s g.mom g.i).1
  intro a ha
  have hj : 0 < g.J⁻¹ g.i g.i := (Matrix.posDef_inv_iff.mpr g.mom.posDef).diag_pos
  have hR' : 0 < R+1 := by positivity
  obtain ⟨δ,hδ,hr⟩ := reject hh s hR' (div_pos ha hj)
  let ε := min 1 (min δ (a/2))
  have hε : 0 < ε := by unfold ε; positivity
  refine highProbability_of_ae_imp (hu ε hε) (fun n ↦ measurable_window g s n a R) ?_
  filter_upwards [hr,either_win hh s held hR',support_window hh s] with ω hr he hs
  filter_upwards [hr,he,hs _ hR',eventually_gt_atTop 0] with n hr he hs hn hu hsig hb
  change a ≤ |g.signal s n ω| at hsig
  change ‖g.projected s n ω‖ ≤ R at hb
  have hu' (p) (hc : Close held s n ω p) : 0 ≤ p.2.1 ∧
      ‖√(n:ℝ) • shift h (chart p)‖ ≤ R+1 := by
    obtain ⟨hp,hp'⟩ := hu p hc
    exact ⟨hp, (norm_le_norm_sub_add _ (g.projected s n ω)).trans (by
      rw [add_comm R]; exact add_le_add (hp'.le.trans (min_le_left _ _)) hb)⟩
  have hw := he hu'
  rcases le_abs.mp hsig with hz | hz
  · have hf := positive g s hn hz ha fun p hc ↦
      ⟨(hu p hc).1,(hu p hc).2.trans_le ((min_le_right _ _).trans (min_le_right _ _))⟩
    have hp := ha.trans_le hz
    exact ⟨iff_of_true (hw.resolve_right hf) hp,iff_of_false hf hp.not_gt,hp.ne'⟩
  have hneg : g.signal s n ω < 0 := neg_pos.mp (ha.trans_le hz)
  have hf : ¬Finite held 0 (data s n ω) := by
    rintro ⟨p,hp⟩
    have hc := top_close s hp
    obtain ⟨hβ,hv⟩ := hu' p hc
    have hN : 0 < √(n:ℝ) := by positivity
    have h0 : g.projected s n ω 2 = 0 := (g.projected_spec s n ω).2.trans (max_eq_left hneg.le)
    have hv2 : 0 < (√(n:ℝ) • shift h (chart p)) 2 :=
      mul_pos hN (inv_pos.mpr ((abs_nonneg _).trans_lt hp.1.1.2))
    have hcmp := hr _ _ h0 (by
      rw [g.normal]
      exact div_le_div_of_nonneg_right (hz.trans (le_max_right _ _)) hj.le) hv
      ((hu p hc).2.trans_le ((min_le_right _ _).trans (min_le_left _ _))) hv2
    rw [reset_scale,inv_smul_smul₀ hN.ne',inv_smul_smul₀ hN.ne'] at hcmp
    apply strict s hn hp hβ _ hcmp
    intro i
    apply lt_of_le_of_lt _ (hs i i.isLt)
    have hm := (PiLp.norm_apply_le _ 1).trans hv
    change |√(n:ℝ)*p.2.2.2| ≤ R+1 at hm
    rw [← div_eq_mul_inv,le_div_iff₀ hN,mul_comm]
    exact (abs_le.mp hm).2
  exact ⟨iff_of_false hf hneg.not_gt,iff_of_true (hw.resolve_left hf) hneg,hneg.ne⟩

end Asymptotics.NIGLevySelect
