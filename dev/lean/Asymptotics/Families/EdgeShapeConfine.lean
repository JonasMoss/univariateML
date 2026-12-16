module

public import Asymptotics.Families.EdgeShapePeak

set_option linter.style.header false

/-! # Confinement with free shape at a half law

The fitted density admits a common radial upper bound in the join
and total width. The bound includes limiting shapes and vanishing
one-sided widths. The Student nuisance exclusion then controls all
trials within one log likelihood unit per observation of the truth.

## Deviations

The observation law is fixed. The conclusion controls the total
width, leaving either of its summands free to approach zero.
-/

public section

open Real Set Filter Topology MeasureTheory
namespace Asymptotics.ThinEdge

variable {K : ℝ → ℝ → ℝ} {m : ℝ} {L φ : ℝ → ℝ} {c : ℝ}
  {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

private theorem residual_ge {x d a b : ℝ} (ha : 0 ≤ a) (hb : 0 ≤ b)
    (hs : ¬ ((a = 0 ∧ x < d) ∨ (b = 0 ∧ d < x))) :
    |x - d| / (a + b) ≤ max (x - d) 0 / b + max (d - x) 0 / a := by
  rcases lt_trichotomy x d with h|h|h
  · have ha' := lt_of_le_of_ne ha (fun e ↦ hs (Or.inl ⟨e.symm,h⟩))
    rw [abs_of_nonpos (sub_nonpos.mpr h.le),neg_sub,max_eq_right (sub_nonpos.mpr h.le),
      max_eq_left (sub_nonneg.mpr h.le),zero_div,zero_add]
    exact div_le_div_of_nonneg_left (sub_nonneg.mpr h.le) ha' (le_add_of_nonneg_right hb)
  · simp [h]
  have hb' := lt_of_le_of_ne hb (fun e ↦ hs (Or.inr ⟨e.symm,h⟩))
  rw [abs_of_nonneg (sub_nonneg.mpr h.le),max_eq_left (sub_nonneg.mpr h.le),
    max_eq_right (sub_nonpos.mpr h.le),zero_div,add_zero]
  exact div_le_div_of_nonneg_left (sub_nonneg.mpr h.le) hb' (le_add_of_nonneg_left ha)

theorem ShapeKernel.radial_bound (k : ShapeKernel K m) :
    ∃ C > 0, ∀ z, ValidShape m z → ∀ x, shapeDensity K x z ≤
      C / (z.2.1 + z.2.2.1) / (1 + ((x - z.1) / (z.2.1 + z.2.2.1)) ^ 2 / 2) := by
  obtain ⟨A,hA,hT⟩ := k.tail
  obtain ⟨u,hu,hmax⟩ := isCompact_Icc.exists_isMaxOn
    (nonempty_Icc.mpr (inv_nonneg.mpr k.min_pos.le)) k.peak_cont
  have hp := k.peak_pos hu
  refine ⟨shapePeak K u * A,mul_pos hp hA,?_⟩
  rintro ⟨d,a,b,t⟩ ⟨ha,hb,hW,ht⟩ x
  change 0 < a + b at hW
  simp only [shapeDensity]
  split
  · positivity
  next hs =>
    have hy := div_nonneg (abs_nonneg (x - d)) hW.le
    have hle := residual_ge ha hb hs
    have h := (k.decreasing t ht hy (hy.trans hle) hle).trans (hT t ht _ hy)
    rw [div_pow,sq_abs,← div_pow] at h
    refine (mul_le_mul (div_le_div_of_nonneg_right (show shapePeak K t ≤ _ from hmax ht)
      hW.le) h (k.nonneg t ht _ (hy.trans hle)) (div_nonneg hp.le hW.le)).trans_eq ?_
    ring


private theorem mean_gap_le (s : IIDSample P (halfLaw L c))
    {n : ℕ} (hn : 0 < n) (ω : Ω) {f g : ℝ → ℝ}
    (hb : ∀ i : Fin n, g (s.obs i ω) ≤ f (s.obs i ω) + φ (s.obs i ω))
    (hg : -(n : ℝ) ≤ ∑ i : Fin n, g (s.obs i ω)) :
    empiricalMean s (-φ) n ω - empiricalMean s f n ω ≤ 1 := by
  have hs := hg.trans (Finset.sum_le_sum (fun i _ ↦ hb i))
  rw [Finset.sum_add_distrib,Fin.sum_univ_eq_sum_range (fun i ↦ f (s.obs i ω)),
    Fin.sum_univ_eq_sum_range (fun i ↦ φ (s.obs i ω))] at hs
  simp only [empiricalMean,smul_eq_mul,Pi.neg_apply,Finset.sum_neg_distrib,← mul_sub]
  rw [inv_mul_le_iff₀ (Nat.cast_pos.mpr hn),mul_one]
  linarith only [hs]

theorem ShapeKernel.confine [IsProbabilityMeasure P] (k : ShapeKernel K m)
    (h : RadialLoss L φ c) (s : IIDSample P (halfLaw L c)) :
    ∃ M H : ℝ, 0 ≤ M ∧ 0 ≤ H ∧ Tendsto (fun n : ℕ ↦ P {ω | ¬ ∀ z, ValidShape m z →
      (∀ i : Fin n, 0 < shapeDensity K (s.obs i ω) z) →
      -(n : ℝ) ≤ ∑ i : Fin n, log (shapeDensity K (s.obs i ω) z / halfDensity L c (s.obs i ω)) →
      |z.1| ≤ M ∧ |log (z.2.1 + z.2.2.1)| ≤ H}) atTop (𝓝 0) := by
  let _ := h.probability
  obtain ⟨C,hC,hU⟩ := k.radial_bound
  have hc := h.peak
  let B := log C - log c
  let f (q : ℝ × ℝ) (x : ℝ) := B - log q.2 - log (1 + ((x - q.1) / q.2) ^ 2 / 2)
  let S := {q : ℝ × ℝ | 0 < q.2}
  let trial (x : ℝ) (q : Option (ℝ × ℝ)) := q.elim (-φ x) fun z ↦ f z x
  let proj : Option (ℝ × ℝ) → StudentCommon.V := fun q ↦
    q.elim 0 fun z ↦ WithLp.toLp 2 ![z.1,log z.2,0]
  have hr : ∀ x q, q ∈ some '' S →
      trial x q ≤ B - (proj q) 1 - 1 * StudentSmallDf.tailPenalty x (proj q) := by
    rintro x _ ⟨q,hq,rfl⟩
    change f q x ≤ B - log q.2 - 1 * log (1 + ((x - q.1) * exp (-log q.2)) ^ 2 / 2)
    rw [one_mul,exp_neg,exp_log (show 0 < q.2 from hq),← div_eq_mul_inv]
  have hbe : (3 : ℝ) / 4 + 1 / 8 < 1 := by norm_num
  obtain ⟨R,hR,hbulk⟩ := StudentNuisance.bulkWeight_mean (ν := halfLaw L c) hbe
  obtain ⟨d,hd,haway⟩ := StudentNuisance.awayWeight_mean hc h.interval_bound hbe
  obtain ⟨M,H,hM,hH,G,hG,hg⟩ := StudentNuisance.nuisance_exclusion s trial none
    (some '' S) proj h.cont.neg.measurable h.integrable.neg one_pos hr
    (b := 3/4) (e := 1/8) (by norm_num) (by norm_num) (by norm_num) hR hd hbulk haway
  refine ⟨M,H,hM,hH,tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
    (Eventually.of_forall fun _ ↦ bot_le) ?_⟩
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  apply measure_mono
  intro ω hω hw
  apply hω
  intro z hz hp hfit
  by_contra he
  let q := (z.1,z.2.1 + z.2.2.1)
  have hq : 0 < q.2 := hz.2.2.1
  apply (hg n ω hw (some q) ⟨mem_image_of_mem _ hq,he⟩).not_ge
  refine mean_gap_le s hn ω (φ := φ) (f := f q)
    (g := fun x ↦ log (shapeDensity K x z / halfDensity L c x)) ?_ hfit
  intro i
  let x := s.obs i ω
  have hlog := log_le_log (hp i) (hU z hz x)
  change log (shapeDensity K x z) ≤ log (C / q.2 / (1 + ((x - q.1) / q.2) ^ 2 / 2)) at hlog
  rw [log_div (by positivity) (by positivity),log_div hC.ne' hq.ne'] at hlog
  change log (shapeDensity K x z / halfDensity L c x) ≤ f q x + φ x
  rw [h.density,log_div (hp i).ne' (by positivity),log_mul hc.ne' (exp_pos _).ne',log_exp]
  unfold f B
  linarith only [hlog]

end Asymptotics.ThinEdge
