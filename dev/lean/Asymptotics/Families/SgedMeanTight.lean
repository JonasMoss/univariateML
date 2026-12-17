module

public import Asymptotics.Families.SgedMean
public import Asymptotics.Families.SgedTight
import all Asymptotics.Families.SgedTight

set_option linter.style.header false

/-! # Compact containment for SGED maximizers with mean held

A symmetric uniform interval can be contracted by the lesser of the two
observed endpoint depths. It retains the prescribed mean and improves
on the true uniform. Thus the bounds for all improving SGED trials apply
simultaneously to every constrained maximizer.

## Deviations

This is a unit uniform coupling result. The probability bounds use outer
measure and allow the trial to fail to maximize with vanishing probability.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
open scoped ENNReal
namespace Asymptotics.SgedMean
open BhattRace BhattExperiment Threshold
open SgedFree (Trial score width uniform_score outside outside_tight uniform_bound finite_bound)

variable {n : ℕ} {w : Path} {x : Trial} {A B : ℝ}

theorem base_ne (hw : Good w) : base false w true ≠ base false w false := by
  intro he
  have hf : BhattSigns.first w.1 true = BhattSigns.first w.1 false :=
    (BhattDepth.arrival_strictMono hw.2).injective he
  exact Bool.false_ne_true ((BhattSigns.first_sign hw.1 false).symm.trans
    ((congrArg w.1 hf.symm).trans (BhattSigns.first_sign hw.1 true)))

theorem score_pos (hn : 0 < n) (ha : w ∈ GedLocal.anchored false n A) (hx : fits w n x) :
    0 < score w n x := by
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  let d := min (start false w n true) (start false w n false)
  have hd : 0 < d := lt_min (ha.1 true).1 (ha.1 false).1
  have hl : d ≤ start false w n true := min_le_left _ _
  have hr : d ≤ start false w n false := min_le_right _ _
  have hlt : d + d < n := (add_le_add hl hr).trans_lt ha.2.1
  have hR := sub_pos.mpr ((div_lt_one hn').mpr hlt)
  let y : Trial := ((-d,-d),0,0)
  have hy : width n y = 1 - (d + d) / n := by
    simp only [width, Rate2EndpointCriterion.totalWidth, y]
    ring
  have hf : y ∈ domain w n := by
    refine ⟨⟨⟨le_rfl, zero_le_one⟩, ⟨le_rfl, Nat.cast_nonneg _⟩, hy.symm ▸ hR, ?_, ?_⟩, ?_⟩
    · intro _
      simpa only [sub_eq_add_neg] using! sub_nonneg.mpr hl
    · intro _
      simpa only [sub_eq_add_neg] using! sub_nonneg.mpr hr
    · have he := (SgedFreeMoments.out_held (z := -d) (y := -d) (w := 0)
        hn (le_refl (0 : ℝ))).mpr rfl
      simpa only [SgedFreeMoments.out_zero (mul_zero _)] using! he
  refine lt_of_lt_of_le ?_ (hx.2 hf)
  rw [uniform_score w n (x := y) rfl, hy]
  exact mul_pos_of_neg_of_neg (neg_neg_of_pos hn')
    (log_neg hR (sub_lt_self 1 (div_pos (add_pos hd hd) hn')))

theorem closed_bound (hw : Good w) (hf : ∀ b, BhattSigns.first w.1 b < n)
    (ha : w ∈ GedLocal.anchored false n A) (hb : obs (1 / 2) (1 / 2) n w ∉ outside B n)
    (hx : fits w n x) : ‖x‖ ≤ max (max A B) 1 := by
  have hn := (Nat.zero_le _).trans_lt (hf true)
  have hv := score_pos hn ha hx
  have hd := hx.1.1
  have h : ‖(x.1, x.2.2)‖ ≤ max A B := by
    rcases hd.2.1.1.eq_or_lt with ht | ht
    · exact (uniform_bound hn ha hd ht.symm hv).trans (le_max_left _ _)
    · exact (finite_bound hw hf hb hd ht hv).trans (le_max_right _ _)
  rw [Prod.norm_def, max_le_iff] at h
  rw [Prod.norm_def, Prod.norm_def x.2, Real.norm_eq_abs, abs_of_nonneg hd.1.1]
  exact max_le (le_max_of_le_left h.1)
    (max_le (le_max_of_le_right hd.1.2) (le_max_of_le_left h.2))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {Λ : Type*} [MeasurableSpace Λ] {μ : Measure Λ} [IsProbabilityMeasure μ]
  {W : Ω → Path}

theorem localization (s : IIDSample μ (uniformLaw 0 1)) (hW : MeasurePreserving W P law)
    (η : ℝ≥0∞) (hη : 0 < η) :
    ∃ K : Set Trial, IsCompact K ∧ ∀ᶠ n in atTop,
      P {ω | ∃ x, fits (W ω) n x ∧ x ∉ K} < η := by
  have hδ := ENNReal.half_pos hη.ne'
  have he := ENNReal.half_pos hδ.ne'
  obtain ⟨A,_,ha⟩ := GedLocal.anchored_tight hW false _ he
  obtain ⟨B,_,hb⟩ := outside_tight s hW _ he
  let K : Set Trial := Metric.closedBall 0 (max (max A B) 1)
  refine ⟨K,isCompact_closedBall _ _,?_⟩
  filter_upwards [ha,hb,(SgedFree.both hW).eventually (gt_mem_nhds hδ)] with n hA hB hf
  have hlt := ENNReal.add_lt_add (ENNReal.add_lt_add hA hB) hf
  rw [ENNReal.add_halves, ENNReal.add_halves] at hlt
  refine lt_of_le_of_lt (measure_mono_ae ?_)
    ((measure_union_le _ _).trans_lt ((add_le_add_left (measure_union_le _ _) _).trans_lt hlt))
  filter_upwards [hW.quasiMeasurePreserving.ae good_ae] with ω hw
  rintro ⟨x,hx,hout⟩
  by_contra h
  have ha' := not_not.mp fun he ↦ h (Or.inl (Or.inl he))
  have hb' := fun he ↦ h (Or.inl (Or.inr he))
  have hf' := not_not.mp fun he ↦ h (Or.inr he)
  apply hout
  rw [show K = Metric.closedBall 0 (max (max A B) 1) from rfl, Metric.mem_closedBall,
    dist_zero_right]
  exact closed_bound hw hf' ha' hb' hx

theorem tight (s : IIDSample μ (uniformLaw 0 1)) (hW : MeasurePreserving W P law)
    (z : ℕ → Ω → Trial)
    (hz : Tendsto (fun n ↦ P {ω | ¬ fits (W ω) n (z n ω)}) atTop (𝓝 0)) :
    ∀ η : ℝ≥0∞, 0 < η → ∃ K : Set Trial, IsCompact K ∧
      ∀ᶠ n in atTop, P {ω | ¬ (z n ω ∈ K ∧ fits (W ω) n (z n ω))} < η := by
  intro η hη
  have hδ := ENNReal.half_pos hη.ne'
  obtain ⟨K,hk,h⟩ := localization s hW _ hδ
  refine ⟨K,hk,?_⟩
  filter_upwards [h,hz.eventually (gt_mem_nhds hδ)] with n hn hn'
  have hlt := ENNReal.add_lt_add hn hn'
  rw [ENNReal.add_halves] at hlt
  refine lt_of_le_of_lt (measure_mono ?_) ((measure_union_le _ _).trans_lt hlt)
  intro ω hω
  by_contra hc
  have hg := not_not.mp fun hg ↦ hc (Or.inr hg)
  exact hω ⟨not_not.mp fun hnot ↦ hc (Or.inl ⟨z n ω,hg,hnot⟩),hg⟩

end Asymptotics.SgedMean
