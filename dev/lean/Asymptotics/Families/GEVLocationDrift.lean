module

public import Asymptotics.Families.GEVUnitDrift
import all Asymptotics.Endpoint.GEVEdge

set_option linter.style.header false

/-!
# Endpoint drift at fixed GEV location

Moving the endpoint changes the distance scale by the same amount.
The drift at exponent one gives a one-sided comparison for all larger
exponents by pointwise monotonicity.

## Deviations

The uniform comparison near the true endpoint covers feasible samples
including a zero shifted distance.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.Endpoint.GEV.UnitLocation

open Face

noncomputable def ratio (a d u : ℝ) := (d + u) / (a + u)

noncomputable def drift {n : ℕ} (D : Fin n → ℝ) (a u b : ℝ) :=
  a * b / (a + u) * (1 + (∑ i, (ratio a (D i) u ^ (b - 1) - ratio a (D i) u ^ b)) / n)

variable {n : ℕ} {a b d u x K : ℝ}

private theorem power_factor (hx : 0 ≤ x) (hb : 1 ≤ b) :
    x ^ b = x ^ (b - 1) * x := by
  simpa only [sub_add_cancel] using
    (rpow_add_one' hx (by linarith : b - 1 + 1 ≠ 0))

private theorem power_comparison (hx : 0 ≤ x) (hb : 1 ≤ b) :
    x ^ (b - 1) - x ^ b ≤ 1 - x := by
  rw [power_factor hx hb]
  rcases le_total x 1 with h | h
  · have ht := rpow_le_one hx h (sub_nonneg.mpr hb)
    nlinarith only [mul_nonneg (sub_nonneg.mpr ht) (sub_nonneg.mpr h)]
  have ht := one_le_rpow h (sub_nonneg.mpr hb)
  nlinarith only [mul_nonneg (sub_nonneg.mpr ht) (sub_nonneg.mpr h)]

theorem drift_le (D : Fin n → ℝ) (ha : 0 < a) (hu : 0 < a + u) (hb : 1 ≤ b)
    (hs : ∀ i, 0 ≤ D i + u) :
    drift D a u b ≤ b * drift D a u 1 := by
  have hb' : 0 < b := by linarith
  rw [drift, drift, ← mul_assoc, show b * (a * 1 / (a + u)) = a * b / (a + u) by ring]
  apply mul_le_mul_of_nonneg_left _ (by positivity)
  apply add_le_add_right
  apply div_le_div_of_nonneg_right _ (Nat.cast_nonneg _)
  apply Finset.sum_le_sum
  intro i _
  simp only [sub_self, rpow_zero, rpow_one]
  exact power_comparison (div_nonneg (hs i) hu.le) hb

private theorem mean_ratio (D : Fin n → ℝ) (hn : 0 < n) (hu : 0 < a + u) :
    (∑ i, ratio a (D i) u) / n = ((∑ i, D i) / n + u) / (a + u) := by
  simp only [ratio, ← Finset.sum_div, Finset.sum_add_distrib, Finset.sum_const,
    Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
  field_simp

private noncomputable def bound (a K : ℝ) (q : ℝ × ℝ × ℝ × ℝ) : ℝ :=
  let b := q.1
  let u := q.2.1
  let d := q.2.2.1
  let r := q.2.2.2
  a * b / (a + u) * (1 + r - (d + u) / (a + u) - (b - 1) * K)

private theorem drift_one (D : Fin n → ℝ) (hn : 0 < n) (hu : 0 < a + u) (b : ℝ) :
    b * drift D a u 1 = bound a 0 (b, u, (∑ i, D i) / n, 1) := by
  simp only [drift, bound, sub_self, rpow_zero, rpow_one, Finset.sum_sub_distrib,
    Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
  have hn' : (n : ℝ) ≠ 0 := by positivity
  rw [sub_div, mean_ratio D hn hu, mul_one (n : ℝ), div_self hn']
  ring

private theorem power_upper (ha : 0 < a) (hb : 1 ≤ b) (hb' : b ≤ 2)
    (hu : a / 2 ≤ a + u) (hu' : u ≤ 1) (hs : 0 ≤ d + u) :
    ratio a d u ^ b ≤ ratio a d u + (b - 1) * ((d + 1) / (a / 2)) ^ 2 := by
  let r := ratio a d u
  have hw := sub_nonneg.mpr hb
  have hr : 0 ≤ r := div_nonneg hs (by linarith)
  have h := rpow_one_add_le_one_add_mul_self (show -1 ≤ r - 1 by linarith) hw
    (by linarith)
  rw [show 1 + (r - 1) = r by ring] at h
  have hle : r ≤ (d + 1) / (a / 2) :=
    (div_le_div_of_nonneg_left hs (by positivity) hu).trans
      (div_le_div_of_nonneg_right (by linarith) (by positivity))
  rw [power_factor hr hb]
  exact (mul_le_mul_of_nonneg_right h hr).trans (by
    change _ ≤ r + _
    linarith only [mul_nonneg hw hr,
      mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hr hle 2) hw])

private theorem drift_lower (D : Fin n → ℝ) (hn : 0 < n) (ha : 0 < a)
    (hb : 1 ≤ b) (hb' : b ≤ 2) (hu : a / 2 ≤ a + u) (hu' : u ≤ 1)
    (hs : ∀ i, 0 ≤ D i + u) (hK : ∑ i, ((D i + 1) / (a / 2)) ^ 2 ≤ n * K) :
    bound a K (b, u, (∑ i, D i) / n, UnitScale.drift D ((a + u) / b) u b) ≤
      drift D a u b := by
  have hb0 : 0 < b := by linarith
  have ha0 : 0 < a + u := by linarith
  have hn' : 0 < (n : ℝ) := by positivity
  have hsum : (∑ i, ratio a (D i) u ^ b) / n ≤
      ((∑ i, D i) / n + u) / (a + u) + (b - 1) * K := by
    rw [← mean_ratio D hn ha0, div_le_iff₀ hn', add_mul, div_mul_cancel₀ _ hn'.ne']
    refine (Finset.sum_le_sum (fun i _ ↦ power_upper ha hb hb' hu hu' (hs i))).trans ?_
    rw [Finset.sum_add_distrib, ← Finset.mul_sum]
    linarith only [mul_le_mul_of_nonneg_left hK (sub_nonneg.mpr hb)]
  simp only [bound, UnitScale.drift, div_mul_cancel₀ _ hb0.ne', drift,
    Finset.sum_sub_distrib, sub_div]
  apply mul_le_mul_of_nonneg_left _ (by positivity)
  unfold ratio at *
  linarith only [hsum]


private theorem bound_near (ha : 0 < a) (K : ℝ) {ε : ℝ} (hε : 0 < ε) :
    ∃ r > (0 : ℝ), ∀ b u d y : ℝ, |b - 1| < r → |u| < r → |d - a| < r → |y - 1| < r →
      |bound a K (b,u,d,y) - 1| < ε := by
  have hc : ContinuousAt (bound a K) (1,0,a,1) := by
    unfold bound
    fun_prop (disch := simp [ha.ne'])
  have he : bound a K (1,0,a,1) = 1 := by simp [bound,ha.ne']
  obtain ⟨r,hr,h⟩ := Metric.continuousAt_iff.mp hc ε hε
  refine ⟨r,hr,?_⟩
  intro b u d y hb hu hd hy
  have hh : dist (b,u,d,y) ((1,0,a,1) : ℝ × ℝ × ℝ × ℝ) < r := by
    simp only [Prod.dist_eq, Real.dist_eq, sub_zero, max_lt_iff]
    exact ⟨hb,hu,hd,hy⟩
  simpa only [he, Real.dist_eq] using h hh

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem uniform_drift (ha : 0 < a) (s : IIDSample P (distanceLaw a 1))
    {ε : ℝ} (hε : 0 < ε) :
    ∃ η > (0 : ℝ), ∀ᶠ nw in Face.highProbability P,
      let D := fun i : Fin nw.1 ↦ s.obs i nw.2
      ∀ b u : ℝ, 1 ≤ b → b < 1 + η → |u| < η → (∀ i, 0 ≤ D i + u) →
        |drift D a u b - 1| ≤ ε ∧ drift D a u b ≤ b * drift D a u 1 := by
  let := distanceLaw_probability (α := 1) ha
  have hmoment : MemLp id 2 (distanceLaw a 1) ∧ (∫ d, id d ∂distanceLaw a 1) = a := by
    rw [unit_distance ha]
    obtain ⟨h1,h2,_⟩ := Threshold.exponential_moments (inv_pos.mpr ha)
    exact ⟨h1, h2.trans (inv_inv a)⟩
  have hs : Consistent P (empiricalMean s id) a := by
    conv_rhs => rw [← hmoment.2]
    exact tendstoInMeasure_of_tendsto_ae (fun n ↦ by
      unfold empiricalMean
      exact ((Finset.aemeasurable_fun_sum (Finset.range n) fun i _ ↦
        (s.law i).aemeasurable).const_smul (n : ℝ)⁻¹).aestronglyMeasurable)
      (s.empiricalMean_tendsto_ae measurable_id (hmoment.1.integrable one_le_two))
  have hi : Integrable (fun d ↦ ((d + 1) / (a / 2)) ^ 2) (distanceLaw a 1) := by
    simp only [div_eq_mul_inv]
    exact ((hmoment.1.add (memLp_const (1 : ℝ))).mul_const _).integrable_sq
  obtain ⟨K,_,hK⟩ := UnitScale.mean_bound s (by fun_prop) hi
  obtain ⟨r₁,hr₁,h₁⟩ := bound_near ha K hε
  obtain ⟨r₂,hr₂,h₂⟩ := bound_near ha 0 hε
  let r := min r₁ r₂
  have hr : 0 < r := lt_min hr₁ hr₂
  obtain ⟨_,_,hd⟩ := UnitScale.uniform_drift ha s
  obtain ⟨t,ht,ht'⟩ := hd _ (half_pos hr)
  let η := min (min t r) (min (a/4) (1/2))
  have hη : 0 < η := by unfold η; positivity
  have hηt : η ≤ t := (min_le_left _ _).trans (min_le_left _ _)
  have hηr : η ≤ r := (min_le_left _ _).trans (min_le_right _ _)
  have hηa : η ≤ a/4 := (min_le_right _ _).trans (min_le_left _ _)
  have hηb : η ≤ 1/2 := (min_le_right _ _).trans (min_le_right _ _)
  refine ⟨η,hη,?_⟩
  filter_upwards [highProbability_atTop P (eventually_gt_atTop (0 : ℕ)),
    (highProbability_tendsto hs).eventually (Metric.ball_mem_nhds _ hr), hK, ht']
      with nw hn hmean hK' hpower
  let D := fun i : Fin nw.1 ↦ s.obs i nw.2
  let d := (∑ i, D i) / nw.1
  have hd : |d-a| < r := by
    change empiricalMean s id nw.1 nw.2 ∈ Metric.ball a r at hmean
    rw [Metric.mem_ball, Real.dist_eq, empiricalMean, smul_eq_mul, ← Fin.sum_univ_eq_sum_range,
      ← div_eq_inv_mul] at hmean
    exact hmean
  dsimp only
  intro b u hb hb' hu hpos
  have hbr : |b-1| < r := by rw [abs_of_nonneg (sub_nonneg.mpr hb)]; linarith
  have hur := hu.trans_le hηr
  have hau : a/2 ≤ a + u := by linarith [(abs_lt.mp hu).1]
  have ha0 : 0 < a + u := by linarith
  have hb0 : 0 < b := by linarith
  have hσ : a/2 ≤ (a+u)/b := by
    rw [le_div_iff₀ hb0]
    nlinarith [(abs_lt.mp hu).1]
  have hσ' : (a+u)/b ≤ 2*a := by
    rw [div_le_iff₀ hb0]
    nlinarith [(abs_lt.mp hu).2]
  have hpow := (hpower.2.2 _ u b hσ hσ' (hu.trans_le hηt) hb
    (by linarith only [hb',hηt]) hpos).1
  have hhr : |UnitScale.drift D ((a+u)/b) u b - 1| < r := hpow.trans_lt (half_lt_self hr)
  have hcmp := drift_le D ha ha0 hb hpos
  refine ⟨abs_le.mpr ⟨?_,?_⟩,hcmp⟩
  · have hl := drift_lower D hn ha hb (by linarith) hau
      (by linarith [(abs_lt.mp hu).2]) hpos hK'
    have h' := (abs_lt.mp (h₁ b u d _ (hbr.trans_le (min_le_left _ _))
      (hur.trans_le (min_le_left _ _)) (hd.trans_le (min_le_left _ _))
      (hhr.trans_le (min_le_left _ _)))).1
    change -ε ≤ drift D a u b - 1
    exact h'.le.trans (sub_le_sub_right hl 1)
  rw [drift_one D hn ha0 b] at hcmp
  have h' := (abs_lt.mp (h₂ b u d 1 (hbr.trans_le (min_le_right _ _))
    (hur.trans_le (min_le_right _ _)) (hd.trans_le (min_le_right _ _))
    (by simpa using hr₂))).2
  exact (sub_le_sub_right hcmp 1).trans h'.le

end Asymptotics.Endpoint.GEV.UnitLocation

end
