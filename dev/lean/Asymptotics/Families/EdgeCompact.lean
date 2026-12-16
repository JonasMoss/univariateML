module

public import Asymptotics.Families.EdgeCompactPhysical

set_option linter.style.header false

/-! # Global confinement of held-shape two-piece fits at a half law

The common radial envelope reduces escape in location or total width
to the general Student-type nuisance exclusion. A single event handles
every admissible trial with average log likelihood within one unit
of the truth or better.

## Deviations

This bounds the physical join and log total width. It permits either
individual width to approach zero. The conclusion is in probability
at each held positive shape, with no assertion of consistency inside
the bounded set.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory
namespace Asymptotics.ThinEdge

variable {L φ : ℝ → ℝ} {v c : ℝ}
  {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def HeldCompact {ν : Measure ℝ} (s : IIDSample P ν) (L φ : ℝ → ℝ) (c : ℝ) : Prop :=
  ∃ M H : ℝ, 0 ≤ M ∧ 0 ≤ H ∧ Tendsto (fun n : ℕ ↦ P {ω | ¬ ∀ D A r : ℝ,
    Admissible (fun i : Fin n ↦ c * n * s.obs i ω) D A →
    -(n : ℝ) ≤ heldGain L φ c (fun i : Fin n ↦ s.obs i ω) D A r →
    |D / (n * c)| ≤ M ∧ |log (A / n + exp (r / sqrt n))| ≤ H}) atTop (𝓝 0)

variable [IsProbabilityMeasure P]

theorem RadialLoss.radial_excludes (h : RadialLoss L φ c) (s : IIDSample P (halfLaw L c)) :
    ∃ M H : ℝ, 0 ≤ M ∧ 0 ≤ H ∧
      Excludes P (fun n ω q ↦ empiricalMean s (-φ) n ω -
        empiricalMean s (fun x ↦ radialLog φ x q.1 q.2) n ω)
        ({q : ℝ × ℝ | 0 < q.2} \ {q | |q.1| ≤ M ∧ |log q.2| ≤ H}) 1 := by
  let _ := h.probability
  obtain ⟨a,B,ha,hB⟩ := h.tail
  have ha' : 0 < a := by linarith
  obtain ⟨b,hb,hb'⟩ := exists_between ((div_lt_one ha').mpr ha)
  have hb0 := lt_trans (by positivity : (0 : ℝ) < (1 / 2) / a) hb
  have hba : 1 / 2 < a * b := by rw [mul_comm]; exact (div_lt_iff₀ ha').mp hb
  obtain ⟨e,he,he'⟩ := exists_between (sub_pos.mpr hb')
  have hbe : b + e < 1 := by linarith
  obtain ⟨m,hm,hbulk⟩ := StudentNuisance.bulkWeight_mean (ν := halfLaw L c) hbe
  obtain ⟨d,hd,haway⟩ := StudentNuisance.awayWeight_mean h.peak h.interval_bound hbe
  let S := {q : ℝ × ℝ | 0 < q.2}
  let trial := fun (x : ℝ) (q : Option (ℝ × ℝ)) ↦
    q.elim (-φ x) fun z ↦ radialLog φ x z.1 z.2
  let proj : Option (ℝ × ℝ) → StudentCommon.V := fun q ↦
    q.elim 0 fun z ↦ WithLp.toLp 2 ![z.1,log z.2,0]
  have hr : ∀ x q, q ∈ some '' S →
      trial x q ≤ B - (proj q) 1 - a * StudentSmallDf.tailPenalty x (proj q) := by
    rintro x _ ⟨q,hq,rfl⟩
    change -log q.2 - φ (|x - q.1| / q.2) ≤
      B - log q.2 - a * log (1 + ((x - q.1) * exp (-log q.2)) ^ 2 / 2)
    have hq' : 0 < q.2 := hq
    rw [exp_neg,exp_log hq',← div_eq_mul_inv]
    have hh := hB (|x - q.1| / q.2) (by positivity)
    rw [div_pow,sq_abs,← div_pow] at hh
    linarith
  obtain ⟨M,H,hM,hH,G,hG,hg⟩ := StudentNuisance.nuisance_exclusion s trial none
    (some '' S) proj h.cont.neg.measurable h.integrable.neg ha' hr hb0 he hba hm hd hbulk haway
  exact ⟨M,H,hM,hH,G,hG,fun n ω hw q hq ↦
    hg n ω hw (some q) ⟨mem_image_of_mem _ hq.1,hq.2⟩⟩

omit [IsProbabilityMeasure P] in
private theorem RadialLoss.competitive (h : RadialLoss L φ c) (s : IIDSample P (halfLaw L c))
    {n : ℕ} (hn : 0 < n) (ω : Ω) {D A r : ℝ}
    (had : Admissible (fun i : Fin n ↦ c * n * s.obs i ω) D A)
    (hfit : -(n : ℝ) ≤ heldGain L φ c (fun i : Fin n ↦ s.obs i ω) D A r) :
    empiricalMean s (-φ) n ω - empiricalMean s
      (fun x ↦ radialLog φ x (D / (n * c)) (A / n + exp (r / sqrt n))) n ω ≤ 1 := by
  have hc := h.peak
  have hn' : 0 < (n : ℝ) := by positivity
  let d := D / (n * c)
  let a := A / n
  let b := exp (r / sqrt n)
  have hi (i : Fin n) : physicalLog φ (s.obs i ω) d a b + φ (s.obs i ω) ≤
      radialLog φ (s.obs i ω) d (a + b) + φ (s.obs i ω) := by
    apply add_le_add_left
    apply h.physical_le_radial (div_nonneg had.1 hn'.le) (exp_pos _)
    intro hz
    have ha := (div_eq_zero_iff.mp hz).resolve_right hn'.ne'
    exact (div_le_iff₀ (by positivity : 0 < (n : ℝ) * c)).mpr ((had.2 ha i).trans_eq (by ring))
  rw [h.heldGain_eq hn _ _ had.1] at hfit
  have hsum := hfit.trans (Finset.sum_le_sum (fun i _ ↦ hi i))
  rw [Finset.sum_add_distrib,
    Fin.sum_univ_eq_sum_range (fun i ↦ radialLog φ (s.obs i ω) d (a + b)),
    Fin.sum_univ_eq_sum_range (fun i ↦ φ (s.obs i ω))] at hsum
  simp only [empiricalMean,smul_eq_mul,Pi.neg_apply,Finset.sum_neg_distrib,← mul_sub]
  rw [inv_mul_le_iff₀ hn',mul_one]
  change -(∑ i ∈ Finset.range n, φ (s.obs i ω)) -
    ∑ i ∈ Finset.range n, radialLog φ (s.obs i ω) d (a + b) ≤ _
  linarith only [hsum]

theorem RadialLoss.compact (h : RadialLoss L φ c) (s : IIDSample P (halfLaw L c)) :
    HeldCompact s L φ c := by
  obtain ⟨M,H,hM,hH,G,hG,hg⟩ := h.radial_excludes s
  refine ⟨M,H,hM,hH,tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
    (Eventually.of_forall fun _ ↦ bot_le) ?_⟩
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  apply measure_mono
  intro ω hω hw
  apply hω
  intro D A r had hfit
  by_contra he
  have hW : 0 < A / n + exp (r / sqrt n) :=
    add_pos_of_nonneg_of_pos (div_nonneg had.1 (Nat.cast_nonneg n)) (exp_pos _)
  exact (hg n ω hw (D / (n * c),A / n + exp (r / sqrt n)) ⟨hW,he⟩).not_ge
    (h.competitive s hn ω had hfit)

theorem power_compact (hv : 0 < v)
    (s : IIDSample P (halfLaw (power (powerScale v) v) (powerScale v))) :
    HeldCompact s (power (powerScale v) v) (powPhi v) (powerScale v) :=
  (power_radial hv).compact s

theorem student_compact (hv : 0 < v)
    (s : IIDSample P (halfLaw (student (studentScale v) v) (studentScale v))) :
    HeldCompact s (student (studentScale v) v) (stuPhi v) (studentScale v) :=
  (student_radial hv).compact s

end Asymptotics.ThinEdge
