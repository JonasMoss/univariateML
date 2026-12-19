module

public import Asymptotics.Families.GB2CubicQuadratic

set_option linter.style.header false

/-! # Regular coordinates at every competitive fitted width

Localize the inverse information trial and all competitors together.
The quadratic comparison then works simultaneously at the winning
width and at zero. No measurable choice of the sharp maximizer is
needed.

## Deviations

The trial has to match or beat truth and maximize over the regular
coordinates at its own width. Uniqueness is unnecessary.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift SgedSubunit Face
noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {A B : ℝ}

def contrastAt (s : IIDSample P (law A B)) (n : ℕ) (ω : Ω) (q : Triple) (u : ℝ) :=
  jointLog n (data s ω) u (regular A B q) - jointLog n (data s ω) 0 (0,A,B)

def accurate (s : IIDSample P (law A B)) (n : ℕ) (ω : Ω) (ε : ℝ) (q : Triple) (u : ℝ) :=
  |contrastAt s n ω q u - (quad s n ω q + gain s n ω 0 A B u)| < ε

theorem competitive_expansion (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B))
    {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, trial i.1 (linearFit s i.1 i.2) ∈ fixedRateDomain ∧
      ∀ z ∈ competitors s 0 i.1 i.2, accurate s i.1 i.2 ε z.1 z.2 ∧
        accurate s i.1 i.2 ε (trial i.1 (linearFit s i.1 i.2)) z.2 := by
  have ht : BoundedInProbability P (linearFit s) :=
    boundedInProbability_of_limit (((sharp_score hA hB).clt s).continuous_comp
      (update A B).continuous)
  apply highProbability_of_bounded ht
  intro R hR
  rw [highProbability_iff]
  refine tendsto_order.mpr ⟨fun _ h ↦ .of_forall fun _ ↦ h.trans_le bot_le,?_⟩
  intro η hη
  have hη' := ENNReal.half_pos hη.ne'
  obtain ⟨M,hM,hm⟩ := global_rates hA hB s (W := 0) le_rfl hη'
  let L := max R M
  have hl : 0 < L := hR.trans_le (le_max_left _ _)
  have he := joint_expansion hA hB hM s hl.le hε
  filter_upwards [hm,he.eventually (gt_mem_nhds hη'),trial_local (M := R)] with n hn he' ht'
  refine lt_of_le_of_lt ((measure_mono ?_).trans (measure_union_le _ _))
    ((ENNReal.add_lt_add hn he').trans_le (ENNReal.add_halves η).le)
  intro ω hw
  by_contra hbad
  rw [mem_union,not_or] at hbad
  apply hw
  intro hfit
  obtain ⟨hq,hr⟩ := ht' _ hfit
  refine ⟨hq,?_⟩
  intro z hz
  obtain ⟨hx,hu⟩ := of_not_not hbad.1 z hz
  have h (q : Triple) (hq : q ∈ fixedRateDomain) (hb : ‖q - center‖ ≤ L / sqrt (n : ℝ)) :
      accurate s n ω ε q z.2 :=
    lt_of_not_ge fun ha ↦ hbad.2 ⟨q,hq,hb,z.2,⟨hz.2.1,hu⟩,ha⟩
  exact ⟨h _ hz.1 (hx.trans (div_le_div_of_nonneg_right (le_max_right _ _) (sqrt_nonneg _))),
    h _ hq (hr.trans (div_le_div_of_nonneg_right (le_max_left _ _) (sqrt_nonneg _)))⟩

theorem profile_transfer (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B))
    {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, ∀ z ∈ competitors s 0 i.1 i.2,
      (∀ q ∈ fixedRateDomain, jointLog i.1 (data s i.2) z.2 (regular A B q) ≤
        jointLog i.1 (data s i.2) z.2 (regular A B z.1)) →
      ‖shift i.1 z.1 - linearFit s i.1 i.2‖ < ε ∧
      |contrastAt s i.1 i.2 z.1 z.2 - (sharpGain A B (normalizedScore s (score A B) i.1 i.2) +
        gain s i.1 i.2 0 A B z.2)| < ε := by
  obtain ⟨k,hk,hgap⟩ := quadratic_gap hA hB s
  let δ := min ε (k * ε ^ 2 / 2)
  have hd : 0 < δ := by unfold δ; positivity
  filter_upwards [competitive_expansion hA hB s hd,highProbability_atTop P
    (eventually_gt_atTop 0)] with i hi hn z hz hmax
  obtain ⟨ha,hb⟩ := hi.2 z hz
  have hu := (abs_lt.mp ha).2
  have hl := (abs_lt.mp hb).1
  rw [quad_trial hA hB s hn] at hl
  have hm : contrastAt s i.1 i.2 (trial i.1 (linearFit s i.1 i.2)) z.2 ≤
      contrastAt s i.1 i.2 z.1 z.2 := sub_le_sub (hmax _ hi.1) le_rfl
  have hg := hgap i.1 i.2 z.1
  have he : δ ≤ ε := min_le_left _ _
  constructor
  · by_contra! h
    have h' := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hε.le h 2) hk.le
    have hd' : δ ≤ k * ε ^ 2 / 2 := min_le_right _ _
    linarith only [hg,hu,hl,hm,h',hd']
  · have h0 := (mul_nonneg hk.le (sq_nonneg _)).trans hg
    rw [abs_lt]
    constructor <;> linarith only [hu,hl,hm,h0,he]

end
end Asymptotics.GB2Cubic
end
