module

public import Asymptotics.Families.EdgeBothLapSample
public import Asymptotics.Families.EdgeBothLapJoin
public import Asymptotics.Families.EdgeBothFlat

set_option linter.style.header false

/-! # Likelihood loss from departing the half-Laplace curve

At fixed join and thin width the regular parameters can be replaced by
the Laplace pair at small cost. The unclipped Laplace broad objective
then pays a linear loss for the join displacement. Keep the penalty
from crossing the minimum at the original trial shape.

## Deviations

The comparison is local. It assumes a uniform bound on the empirical
broad slope and a linear bound on the distance to the Laplace curve.
-/

public section

open Set Real Filter Topology
namespace Asymptotics.ThinEdge

variable {n : ℕ} {K d a ε δ : ℝ} {x : Fin n → ℝ} {z w : JointParam}

private theorem normalizer (ha : 0 ≤ a) (he : a / exp (w 0) ≤ ε) (z : JointParam) :
    log (1 + a / exp (w 0)) - log (1 + a / exp (z 0)) ≤ ε * dist z w := by
  have hp : 0 < 1 + a / exp (w 0) := by positivity
  have hq : 0 < 1 + a / exp (z 0) := by positivity
  have hε := (div_nonneg ha (exp_pos _).le).trans he
  have hzw : z 0 - w 0 ≤ dist z w := by
    rw [dist_eq_norm]
    exact (le_abs_self _).trans (PiLp.norm_apply_le (z - w) 0)
  have hu : a / exp (w 0) - a / exp (z 0) ≤ ε * dist z w := by
    calc
      _ = a / exp (w 0) * (1 - exp (w 0 - z 0)) := by rw [exp_sub]; field_simp
      _ ≤ a / exp (w 0) * dist z w :=
        mul_le_mul_of_nonneg_left (by linarith only [add_one_le_exp (w 0 - z 0), hzw])
          (by positivity)
      _ ≤ _ := mul_le_mul_of_nonneg_right he dist_nonneg
  rw [← log_div hp.ne' hq.ne']
  refine (log_le_sub_one_of_pos (div_pos hp hq)).trans ?_
  rw [sub_le_iff_le_add, div_le_iff₀ hq]
  linarith only [hu, mul_nonneg (mul_nonneg hε (dist_nonneg (x := z) (y := w)))
    (div_nonneg ha (exp_pos (z 0)).le)]

private theorem bulk_loss (hn : 0 < n)
    (hs : BothSlope (fun u ↦ log (powerScale u)) powPhi 1 (1 / (4 * K)) δ x)
    (hK : 0 < K) (hd : |d| ≤ δ) (ha : 0 ≤ a) (hw : 0 < lapWidth a)
    (he : a / lapWidth a ≤ 1 / (4 * K))
    (h₁ : dist z (jointPoint 1).truth ≤ δ)
    (h₂ : dist (lapParam a) (jointPoint 1).truth ≤ δ)
    (hj : d ≤ lapJoin a) (hz : dist z (lapParam a) ≤ K * (lapJoin a - d)) :
    lapBulk x d a z ≤ n * lapGain ((∑ i, x i) / n) a - n * (1 / 2) * (lapJoin a - d) := by
  have hn' : 0 < (n : ℝ) := by positivity
  have hb : lapWidth a ≤ 1 := by
    unfold lapWidth
    exact sqrt_le_iff.mpr ⟨zero_le_one, by nlinarith [sq_nonneg a]⟩
  have hnorm := normalizer (w := lapParam a) ha
    (show a / exp (lapParam a 0) ≤ 1 / (4 * K) by
      change a / exp (log (lapWidth a)) ≤ _
      rwa [exp_log hw]) z
  have hreg := (le_abs_self _).trans (hs d hd z (lapParam a) h₁ h₂)
  have hc : lapBulk x d a z - lapBulk x d a (lapParam a) ≤
      n * (1 / 2) * (lapJoin a - d) := by
    have hu : n * (1 / (4 * K)) * dist z (lapParam a) ≤ n * (lapJoin a - d) / 4 :=
      (mul_le_mul_of_nonneg_left hz (by positivity : 0 ≤ (n : ℝ) * (1 / (4 * K)))).trans_eq
        (by field_simp)
    unfold lapBulk jointGain
    unfold jointLog at hreg
    simp only [Finset.sum_sub_distrib] at hreg ⊢
    linarith only [hreg, mul_le_mul_of_nonneg_left hnorm hn'.le, hu]
  have ht : 0 ≤ ∑ i, (max (x i - d) 0 - (x i - d)) / lapWidth a :=
    Finset.sum_nonneg fun _ _ ↦ div_nonneg (sub_nonneg.mpr (le_max_left ..)) hw.le
  have hle : lapJoin a - d ≤ (lapJoin a - d) / lapWidth a :=
    (le_div_iff₀ hw).mpr (mul_le_of_le_one_right (sub_nonneg.mpr hj) hb)
  rw [lap_clipped hn x d ha hw] at hc
  linarith only [ht, hc, mul_le_mul_of_nonneg_left hle hn'.le]

private theorem lap_near (hK : 0 < K) (hd : 0 < δ) :
    ∃ η > (0 : ℝ), ∀ d a : ℝ, |d| ≤ η → 0 ≤ a → a ≤ η →
      |d| ≤ δ ∧ 0 < lapWidth a ∧ a / lapWidth a ≤ 1 / (4 * K) ∧
        K * (lapJoin a - d) + dist (lapParam a) (jointPoint 1).truth ≤ δ := by
  have hc := lap_path.comp (continuous_snd.tendsto ((0, 0) : ℝ × ℝ))
  have hw : Tendsto (fun p : ℝ × ℝ ↦ lapWidth p.2) (𝓝 (0, 0)) (𝓝 1) := by
    simpa [lapWidth] using
      (show Continuous (fun p : ℝ × ℝ ↦ lapWidth p.2) by unfold lapWidth; fun_prop).tendsto (0, 0)
  have he : Tendsto (fun p : ℝ × ℝ ↦ p.2 / lapWidth p.2) (𝓝 (0, 0)) (𝓝 0) := by
    simpa using! (continuous_snd.tendsto ((0, 0) : ℝ × ℝ)).div hw one_ne_zero
  have ht : Tendsto (fun p : ℝ × ℝ ↦ K * (lapJoin p.2 - p.1) +
      dist (lapParam p.2) (jointPoint 1).truth) (𝓝 (0, 0)) (𝓝 0) := by
    have hj : Tendsto (fun p : ℝ × ℝ ↦ lapJoin p.2) (𝓝 (0, 0)) (𝓝 0) :=
      continuous_fst.fst.continuousAt.tendsto.comp hc
    have hp : Tendsto (fun p : ℝ × ℝ ↦ lapParam p.2) (𝓝 (0, 0)) (𝓝 (jointPoint 1).truth) :=
      continuous_snd.continuousAt.tendsto.comp hc
    simpa using! (((hj.sub
      (continuous_fst.tendsto ((0, 0) : ℝ × ℝ))).const_mul K).add
        (hp.dist (tendsto_const_nhds (x := (jointPoint 1).truth))))
  obtain ⟨η, hη, h⟩ := Metric.eventually_nhds_iff.mp
    ((hw.eventually (lt_mem_nhds one_pos)).and
      ((he.eventually (gt_mem_nhds (by positivity : 0 < 1 / (4 * K)))).and
        (ht.eventually (gt_mem_nhds hd))))
  refine ⟨min δ (η / 2), lt_min hd (half_pos hη), ?_⟩
  intro d a hd' ha ha'
  have hnear : dist (d, a) ((0, 0) : ℝ × ℝ) < η := by
    simp only [Prod.dist_eq, dist_zero_right, Real.norm_eq_abs, abs_of_nonneg ha]
    exact (max_le hd' ha').trans_lt ((min_le_right ..).trans_lt (half_lt_self hη))
  obtain ⟨h₁, h₂, h₃⟩ := h hnear
  exact ⟨hd'.trans (min_le_left ..), h₁, h₂.le, h₃.le⟩

theorem lap_sample_bound (hK : 0 < K) :
    ∃ ε > (0 : ℝ), ∃ k > (0 : ℝ), ∀ δ > (0 : ℝ), ∃ η > (0 : ℝ), ∀ {n : ℕ} (_hn : 0 < n)
      {x : Fin n → ℝ} (_hx : ∀ i, 0 < x i)
      (_hs : BothSlope (fun u ↦ log (powerScale u)) powPhi 1 ε δ x)
      {D A : ℝ} {r : JointParam} (Y : ℝ) (_hy : IsLeast (range x) Y),
      let d := D / n
      let a := A / n
      let z := jointTrial 1 n r
      |d| ≤ η → 0 ≤ a → a ≤ η → 1 ≤ z 1 → d ≤ lapJoin a →
      dist z (lapParam a) ≤ K * (lapJoin a - d) →
      freeGain (power 1) (fun u ↦ log (powerScale u)) powPhi 1 1 x D A r ≤
        n * lapGain ((∑ i, x i) / n) a - n * k * (lapJoin a - d) -
          (max ((d - Y) / a) 0) ^ (z 1) := by
  refine ⟨1 / (4 * K), by positivity, 1 / 2, by norm_num, ?_⟩
  intro δ hδ
  obtain ⟨η, hη, h⟩ := lap_near hK hδ
  refine ⟨η, hη, ?_⟩
  intro n hn x _ hs D A r Y hy d a z hd ha ha' _ hj hz
  obtain ⟨hd', hw, he, hu⟩ := h d a hd ha ha'
  have h₁ : dist z (jointPoint 1).truth ≤ δ :=
    (dist_triangle _ (lapParam a) _).trans ((add_le_add_left hz _).trans hu)
  have h₂ : dist (lapParam a) (jointPoint 1).truth ≤ δ :=
    (le_add_of_nonneg_left (mul_nonneg hK.le (sub_nonneg.mpr hj))).trans hu
  rw [lap_sample_formula hn]
  apply sub_le_sub (bulk_loss hn hs hK hd' ha hw he h₁ h₂ hj hz)
  obtain ⟨i, rfl⟩ := hy.1
  exact Finset.single_le_sum (f := fun j ↦ (max ((d - x j) / a) 0) ^ (z 1))
    (fun _ _ ↦ Real.rpow_nonneg (le_max_right ..) _) (Finset.mem_univ i)

end Asymptotics.ThinEdge
