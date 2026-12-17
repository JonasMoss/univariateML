module

public import Asymptotics.Families.SkewTHalfMidpoint
public import Asymptotics.Families.SkewTHalfProxy
public import Asymptotics.Families.SkewTHalfObjective
public import Asymptotics.Families.SkewTHalfRegretLaw
public import Asymptotics.Face.BoundProbability

set_option linter.style.header false

/-! # Transfer from hard likelihood regret to the global skew-t estimates

At the standardized minimum the hard likelihood has a local gradient
expansion. On events where the minimum and projected score are bounded
in their natural units, midpoint comparison controls the global fit in
the same units. Tightness then removes the bound.

## Deviations

The estimator must maximize the closed likelihood with probability
tending to one. Both nuisance parameters and both edge parameters are
free. Exact selection at an inverse-df boundary needs an additional test.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.SkewTHalfApprox
open HalfStudentFiniteTruth (Q)
open HalfSkewStudentConfine (D truth)
open TwoPieceStudentRegular (V)
open Threshold (sampleMin)
open Face (highProbability highProbability_iff highProbability_atTop)
open SkewTHalfMidpoint SkewTHalfObjective SkewTHalfGradient SkewTHalfProxy
open SkewTHalfChart SkewTHalfCone SkewTHalfAttainment SkewTHalfHard SkewTHalfWin
open SkewTHalfRegret (regret)
open SkewTHalfCenter (centered)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {b t : ℝ}

noncomputable def scaled (b t : ℝ) (n : ℕ) (q : V) : ℝ × ℝ :=
  (sqrt n * log (q 1 / b), sqrt n * (q 3 - t))

theorem small {E : Type*} [NormedAddCommGroup E] {X : ℕ → Ω → E}
    (h : TendstoInMeasure P X atTop (fun _ ↦ 0)) {δ : ℝ} (hd : 0 < δ) :
    ∀ᶠ w in highProbability P, ‖X w.1 w.2‖ < δ := by
  rw [highProbability_iff]
  simpa only [not_lt, sub_zero] using (tendstoInMeasure_iff_norm.mp h δ hd)

theorem truncate {E : Type*} [NormedAddCommGroup E] {X : ℕ → Ω → E}
    (h : BoundedInProbability P X) {A : ℕ × Ω → Prop}
    (ha : ∀ B > (0 : ℝ), ∀ᶠ w in highProbability P, ‖X w.1 w.2‖ ≤ B → A w) :
    ∀ᶠ w in highProbability P, A w := by
  rw [highProbability_iff]
  refine tendsto_order.mpr ⟨fun _ h ↦ .of_forall fun _ ↦ h.trans_le bot_le, ?_⟩
  intro η hη
  have hd := ENNReal.half_pos hη.ne'
  obtain ⟨B,hB,hb⟩ := h _ hd
  have hh := highProbability_iff.mp (ha (B + 1) (by positivity))
  filter_upwards [hb,hh.eventually (gt_mem_nhds hd)] with n hn hg
  have hu := ENNReal.add_lt_add hn hg
  rw [ENNReal.add_halves] at hu
  refine (measure_mono ?_).trans_lt ((measure_union_le _ _).trans_lt hu)
  intro ω hw
  exact (lt_or_ge B ‖X n ω‖).imp_right fun hle himp ↦
    hw (himp (hle.trans (le_add_of_nonneg_right zero_le_one)))

variable [IsProbabilityMeasure P]

theorem accurate_event (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (s : IIDSample P (Q b t)) {δ : ℝ} (hd : 0 < δ) :
    ∃ r > (0 : ℝ), ∀ᶠ w in highProbability P, accurate t δ r w.1
      (fun i ↦ (unit hb ht s).obs i w.2) (sampleMin (unit hb ht s) w.1 w.2) (raw s w.1 w.2) := by
  let v := unit hb ht s
  obtain ⟨r,hr,G,hG,hg⟩ := gradient_event ht v hd
  have he : ∀ᶠ w in highProbability P, w.2 ∈ G w.1 := hG
  refine ⟨r,hr,?_⟩
  filter_upwards [he,small (SkewTHalfProxy.close hb ht s) hd,
    highProbability_atTop P (eventually_gt_atTop 0)] with w hw hc hn
  intro p hp hpr hm i
  have h := hg w.1 w.2 hw hn p hp hpr hm i
  let z := centered t w.1 (fun i ↦ v.obs i w.2) (sampleMin v w.1 w.2)
  have he' : |z i - raw s w.1 w.2 i| ≤ δ :=
    (PiLp.norm_apply_le (z - raw s w.1 w.2) i).trans hc.le
  change |HalfTMin.gradSum w.1 (fun i ↦ v.obs i w.2) p i.succ / sqrt w.1 -
    raw s w.1 w.2 i + _| ≤ _
  simp only [scale]
  rw [abs_le]
  constructor <;> linarith only [(abs_le.mp h).1, (abs_le.mp h).2,
    (abs_le.mp he').1, (abs_le.mp he').2]

theorem near (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (s : IIDSample P (Q b t)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬ globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0))
    {r : ℝ} (hr : 0 < r) :
    ∀ᶠ w in highProbability P, m.estimate w.1 w.2 ∈ D ∧
      ‖chart b (sampleMin (unit hb ht s) w.1 w.2) (m.estimate w.1 w.2) - θ t‖ ≤ r := by
  obtain ⟨d,hd,hd'⟩ := chart_near hb t hr
  have h := global_consistent hb ht s m hf
  rw [Consistent, tendstoInMeasure_iff_dist] at h
  have hm : ∀ᶠ w in highProbability P, dist (m.estimate w.1 w.2) (truth b t) < d := by
    rw [highProbability_iff]
    simpa only [not_lt] using h d hd
  have hf' : ∀ᶠ w in highProbability P, globalFit s w.1 w.2 (m.estimate w.1 w.2) := hf
  apply truncate (tight hb ht s m hf)
  intro B hB
  have hn := (tendsto_natCast_atTop_atTop.atTop_mul_const hd).eventually (eventually_ge_atTop B)
  filter_upwards [hm,hf',highProbability_atTop P hn,
    highProbability_atTop P (eventually_gt_atTop 0)] with w hw hwin hbd hn'
  intro htail
  refine ⟨hwin.1,hd' _ _ ?_ hw⟩
  rw [Prod.norm_def,max_le_iff,norm_eq_abs,abs_mul,abs_of_nonneg (Nat.cast_nonneg _)] at htail
  exact le_of_mul_le_mul_left (htail.1.trans hbd) (Nat.cast_pos.mpr hn')

theorem approx (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (s : IIDSample P (Q b t)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬ globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n ω ↦ scaled b t n (m.estimate n ω) - proj t (raw s n ω))
      atTop (fun _ ↦ 0) := by
  obtain ⟨u,hu⟩ := exists_hard hb ht s
  have hv := SkewTHalfRegretLaw.vanishes hb ht s m hf u hu
  have hu' : ∀ᶠ w in highProbability P, hardFit s w.1 w.2 (u.estimate w.1 w.2) := by
    rw [highProbability_iff]
    exact tendsto_const_nhds.congr' ((eventually_ge_atTop 3).mono
      fun n hn ↦ (ae_iff.mp (hu n hn)).symm)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  simp only [sub_zero]
  suffices h : ∀ᶠ w in highProbability P,
      ‖scaled b t w.1 (m.estimate w.1 w.2) - proj t (raw s w.1 w.2)‖ < ε by
    simpa only [not_lt] using highProbability_iff.mp h
  apply truncate (tight hb ht s m hf)
  intro B hB
  obtain ⟨δ,hd,hctrl⟩ := control ht hB (half_pos hε)
  obtain ⟨r,hr,hacc⟩ := accurate_event hb ht s hd
  have hn := ((tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).atTop_mul_const hr).eventually
    (eventually_ge_atTop (3 * B))
  filter_upwards [hu',small hv hd,near hb ht s m hf hr,hacc,highProbability_atTop P hn,
    highProbability_atTop P (trial_domain ht hB),
    highProbability_atTop P (eventually_gt_atTop 0)] with w hw hg hp ha hn' htrial hn0
  intro htail
  rw [Prod.norm_def,max_le_iff,norm_eq_abs,abs_mul,abs_of_nonneg (Nat.cast_nonneg _)] at htail
  have h1 : 1 ≤ (w.1 : ℝ) := by exact_mod_cast hn0
  have hl : sqrt w.1 ≤ (w.1 : ℝ) := sqrt_le_iff.mpr ⟨by positivity, by nlinarith⟩
  have hm := (mul_le_mul_of_nonneg_right hl (abs_nonneg _)).trans htail.1
  let p := chart b (sampleMin (unit hb ht s) w.1 w.2) (m.estimate w.1 w.2)
  refine lt_of_le_of_lt (hctrl (p := p) hn0 hn' hm htail.2 hp.1.2.2 hp.2
    (htrial _ _ htail.2) ha ?_) (half_lt_self hε)
  intro a had he
  exact (upper hb ht s hn0 w.2 hp.1 hw a had he).trans ((le_abs_self _).trans hg.le)

end Asymptotics.SkewTHalfApprox
end
