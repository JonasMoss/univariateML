module

public import Asymptotics.Families.NIGLevyBase
public import Asymptotics.Families.NIGLevyEvents
public import Asymptotics.Families.NIGLevyWindow
import all Asymptotics.Families.NIGIGAttain
import Mathlib.Tactic

set_option linter.style.header false

/-! # Attainment after profiling at Lévy truth

On a bounded root-n window every observation eventually lies above
every candidate threshold. The exact positive rate varies continuously
with the three base coordinates. The compact profiled maximum then
represents either an ordinary fit or a supported positive-rate IG.

## Deviations

The near-optimal ordinary trials must lie in the stated window.
The data are oriented distances. Ties are allowed.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGLevySelect
open NIGContinuationIGLaw NIGLevyExpansion NIGLevyFit
open NIGLevyProfile NIGSecondIGTrace NIGIGCompetitor
open NIGDistinctEscape (nigLog)

variable {n : ℕ} {h R : ℝ}

private theorem average_pos (hn : 0 < n) {y : Fin n → ℝ} (hy : ∀ i, 0 < y i) :
    0 < average y :=
  div_pos (Finset.sum_pos (fun i _ ↦ hy i)
    (Finset.univ_nonempty_iff.mpr (Fin.pos_iff_nonempty.mp hn))) (by positivity)

noncomputable def bestRate (h : ℝ) (y : Fin n → ℝ) (v : V) : ℝ :=
  rate (h + v 0) (v 2) (average fun i ↦ y i - v 1)

noncomputable def bestLog (h : ℝ) (y : Fin n → ℝ) (v : V) : ℝ :=
  logLik (fun i ↦ y i - v 1) (h + v 0) (v 2) (bestRate h y v)

private theorem best_continuous (hn : 0 < n) (y : Fin n → ℝ) {K : Set V}
    (hk : ∀ v ∈ K, 0 < h + v 0 ∧ 0 ≤ v 2 ∧ ∀ i, v 1 < y i) :
    ContinuousOn (bestLog h y) K := by
  rw [continuousOn_iff_continuous_domRestrict]
  have hw (v : K) : 0 < average (fun i ↦ y i - v.val 1) :=
    average_pos hn (fun i ↦ sub_pos.mpr ((hk v v.property).2.2 i))
  have hR : Continuous (fun v : K ↦ bestRate h y v) := by
    have hd (v : K) := D_pos (hk v v.property).1 (hk v v.property).2.1 (hw v)
    unfold bestRate rate gain
    apply Continuous.div
    · refine Continuous.div (by fun_prop) ?_ (fun v ↦ (add_pos (hd v) (hw v)).ne')
      unfold D NIGLevyProfile.average
      fun_prop
    · unfold D NIGLevyProfile.average
      fun_prop
    · exact fun v ↦ (hd v).ne'
  unfold Set.domRestrict bestLog logLik
  apply continuous_finsetSum
  intro i _
  have hg : ContinuousOn (fun v : K ↦
      NIGIGExpansion.logModel (h + v.val 0) (bestRate h y v) (v.val 1) (v.val 2) (y i)) univ := by
    apply NIGIGApprox.logModel_continuousOn (by fun_prop) hR (by fun_prop) (by fun_prop)
    intro v _
    obtain ⟨hh,hr,hy⟩ := hk v v.property
    have hi := interior hh hr (hw v)
    exact ⟨hh,hi.1,hr,hi.2,hy i⟩
  exact continuousOn_univ.mp hg

theorem trial_le_best (hn : 0 < n) (y : Fin n → ℝ) {p : Param}
    (hp : p ∈ feasible) (hβ : 0 ≤ p.2.1) (hy : ∀ i, p.2.2.2 < y i) :
    finLogLikelihood nigLog y p ≤ bestLog h y (shift h (chart p)) := by
  let H := (chart p).1
  let r := (chart p).2.2.2
  let t := (chart p).2.1
  let x := fun i ↦ y i - p.2.2.2
  have hx (i) : 0 < x i := sub_pos.mpr (hy i)
  have ha : 0 < p.1 := (abs_nonneg _).trans_lt hp.2
  have hh : 0 < H := mul_pos ha (sq_pos_of_pos hp.1)
  have hr : 0 < r := inv_pos.mpr ha
  have ht : t ∈ domain r := by
    refine ⟨(sub_pos.mpr hp.2).le, ?_⟩
    change p.1⁻¹ * (p.1 - |p.2.1|) ≤ 1
    rw [← div_eq_inv_mul, div_le_iff₀ ha, one_mul]
    exact sub_le_self _ (abs_nonneg _)
  have hw := average_pos hn hx
  have hm := (profile hn x hh hr.le (fun _ ↦ hx) hw).2.2.2
  have he : logLik x H r t = finLogLikelihood nigLog y p :=
    Finset.sum_congr rfl fun i _ ↦ logModel_chart hp hβ (y i)
  change _ ≤ logLik x (h + (H - h)) r (rate (h + (H - h)) r (average x))
  rw [add_sub_cancel, ← he]
  exact (hm _ (rate_mem hh hr.le hw)).mpr rfl ht

private theorem finite_at {held : Bool} (hn : 0 < n) (y : Fin n → ℝ) {v : V}
    (hh : 0 < h + v 0) (hr : 0 < v 2) (hm : held = true → v 1 = 0) (hy : ∀ i, v 1 < y i) :
    ∃ p ∈ trials held 0, bestLog h y v = finLogLikelihood nigLog y p := by
  let t := bestRate h y v
  have hi : 0 < t ∧ v 2 * t < 1 :=
    interior hh hr.le (average_pos hn (fun i ↦ sub_pos.mpr (hy i)))
  let p : Param := (1 / v 2, 1 / v 2 - t, sqrt ((h + v 0) * v 2), v 1)
  have hp : p ∈ feasible := by
    refine ⟨sqrt_pos.mpr (mul_pos hh hr), ?_⟩
    change |1 / v 2 - t| < 1 / v 2
    rw [abs_of_pos (sub_pos.mpr ((lt_div_iff₀ hr).mpr (by rw [mul_comm]; exact hi.2)))]
    exact sub_lt_self _ hi.1
  refine ⟨p,⟨hp,hm⟩,?_⟩
  simp only [bestLog,logLik,logOne,ite_eq_right hr.ne']
  rfl

theorem best_le {held : Bool} {b : ℝ} (hn : 0 < n) (y : Fin n → ℝ) {v : V}
    (hH : 0 < h + v 0) (hr : 0 ≤ v 2) (hm : held = true → v 1 = 0)
    (hy : ∀ i, v 1 < y i)
    (hb : ∀ p ∈ trials held 0, finLogLikelihood nigLog y p ≤ b) :
    bestLog h y v ≤ b := by
  let t := bestRate h y v
  have hi : 0 < t ∧ v 2 * t < 1 :=
    interior hH hr (average_pos hn (fun i ↦ sub_pos.mpr (hy i)))
  rcases hr.eq_or_lt with hr | hr
  · let q (a : ℝ) : Param := (a, a-t, sqrt ((h + v 0)/a), v 1)
    have hl : Tendsto (fun a ↦ finLogLikelihood nigLog y (q a)) atTop (𝓝 (bestLog h y v)) := by
      change Tendsto (fun a ↦ ∑ i, nigLog (y i) (q a)) _
        (𝓝 (logLik (fun i ↦ y i - v 1) (h + v 0) (v 2) t))
      unfold logLik
      apply tendsto_finsetSum
      intro i _
      rw [logOne,ite_eq_left hr.symm]
      have hp := (NIGContinuationIGIdentify.side_pos_iff (t := t) hH).mpr (sub_pos.mpr (hy i))
      exact (Real.continuousAt_log hp.ne').tendsto.comp
        (UnivariateML.NIGFaces.ig_face_path hH hi.1 (y i - v 1)).2
    apply le_of_tendsto hl
    filter_upwards [(UnivariateML.NIGFaces.ig_face_path hH hi.1 0).1] with a ha
    exact hb (q a) ⟨ha,hm⟩
  obtain ⟨p,hp,he⟩ := finite_at hn y hH hr hm hy
  rw [he]
  exact hb p hp

private theorem winner {held : Bool} (hn : 0 < n) (y : Fin n → ℝ) {v : V}
    (hh : 0 < h + v 0) (hr : 0 ≤ v 2) (hy : ∀ i, v 1 < y i)
    (hm : held = true → v 1 = 0)
    (hb : ∀ p ∈ trials held 0, finLogLikelihood nigLog y p ≤ bestLog h y v) :
    Finite held 0 y ∨ IGWin held 0 y := by
  let t := bestRate h y v
  have hi : 0 < t ∧ v 2 * t < 1 :=
    interior hh hr (average_pos hn (fun i ↦ sub_pos.mpr (hy i)))
  rcases hr.eq_or_lt with hr | hr
  · right
    refine ⟨1,h + v 0,t,v 1,.inl rfl,hh,hi.1,hm,fun i ↦ by simpa using hy i,?_⟩
    intro p hp
    have hb' := hb p hp
    change _ ≤ logLik _ _ _ t at hb'
    simpa only [logLik, logOne, ite_eq_left hr.symm, one_mul] using hb'
  left
  obtain ⟨p,hp,he⟩ := finite_at hn y hh hr hm hy
  refine ⟨p,hp,?_⟩
  rw [← he]
  exact hb

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem either_win (hh : 0 < h) (s : IIDSample P (law h 0)) (held : Bool) (hR : 0 < R) :
    ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, (∀ p, Close held s n ω p →
      0 ≤ p.2.1 ∧ ‖√(n : ℝ) • shift h (chart p)‖ ≤ R) →
      Finite held 0 (data s n ω) ∨ IGWin held 0 (data s n ω) := by
  let _ : NullSingletonClass (law h 0) :=
    ⟨fun x ↦ withDensity_absolutelyContinuous _ _ (measure_singleton x)⟩
  have hr : Tendsto (fun n : ℕ ↦ R * (√(n : ℝ))⁻¹) atTop (𝓝 0) := by
    simpa using ((Real.tendsto_sqrt_atTop.comp
      (tendsto_natCast_atTop_atTop (R := ℝ))).inv_tendsto_atTop.const_mul R)
  filter_upwards [support_window hh s, Threshold.ae_injective_obs s] with ω hs hi
  filter_upwards [hs R hR, hr.eventually (gt_mem_nhds hh), eventually_ge_atTop 4]
    with n hy hr hn hc
  have hn0 : 0 < n := by omega
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn0
  let b := R * (√(n : ℝ))⁻¹
  let K := Metric.closedBall (0 : V) b ∩ {v : V | 0 ≤ v 2} ∩
    {v : V | held = true → v 1 = 0}
  have hk : IsCompact K := by
    apply IsCompact.inter_right
    · exact (isCompact_closedBall _ _).inter_right
        (isClosed_le continuous_const (by fun_prop : Continuous fun v : V ↦ v 2))
    · cases held <;> simp only [Bool.false_eq_true, false_implies, forall_true_left, ofPred_true]
      · exact isClosed_univ
      · exact isClosed_eq (by fun_prop) continuous_const
  have hk0 : K.Nonempty :=
    ⟨0,⟨Metric.mem_closedBall_self (by unfold b; positivity), by simp⟩, fun _ ↦ rfl⟩
  have hd (v : V) (hv : v ∈ K) :
      0 < h + v 0 ∧ 0 ≤ v 2 ∧ ∀ i, v 1 < data s n ω i := by
    have hnorm : ‖v‖ ≤ b := by simpa using hv.1.1
    have hu (i : Fin 3) : |v i| ≤ b := (PiLp.norm_apply_le v i).trans hnorm
    have hh' : b < h := hr
    exact ⟨by linarith only [(abs_le.mp (hu 0)).1,hh'], hv.1.2,
      fun i ↦ (abs_le.mp (hu 1)).2.trans_lt (hy i i.isLt)⟩
  obtain ⟨v,hv,hmax⟩ := hk.exists_isMaxOn hk0 (best_continuous hn0 (data s n ω) hd)
  obtain ⟨hH,hv2,hy⟩ := hd v hv
  apply winner hn0 _ hH hv2 hy hv.2
  have hb : BddAbove (finLogLikelihood nigLog (data s n ω) '' trials held 0) :=
    (NIGIGApprox.log_bounded (x := data s n ω) hn (fun _ _ he ↦ Fin.ext (hi he))).mono
      (image_mono fun _ hp ↦ hp.1)
  apply NIGIGApprox.near_upper hb (show 0 < (n : ℝ)⁻¹ / 2 by positivity)
  intro p hp he
  have hclose : Close held s n ω p := by
    refine ⟨hp, fun q hq ↦ ?_⟩
    rw [sampleLogLikelihood_eq_fin, sampleLogLikelihood_eq_fin]
    exact he q hq
  obtain ⟨hβ,hw⟩ := hc p hclose
  have hu : shift h (chart p) ∈ K := by
    refine ⟨⟨?_,inv_nonneg.mpr ((abs_nonneg _).trans hp.1.2.le)⟩,hp.2⟩
    rw [Metric.mem_closedBall, dist_zero_right]
    rw [norm_smul, norm_of_nonneg (sqrt_nonneg _), mul_comm] at hw
    rw [show b = R / √(n : ℝ) from (div_eq_mul_inv _ _).symm]
    exact (le_div_iff₀ (by positivity)).mpr hw
  exact (trial_le_best hn0 _ hp.1 hβ (hd _ hu).2.2).trans (hmax hu)

end Asymptotics.NIGLevySelect
