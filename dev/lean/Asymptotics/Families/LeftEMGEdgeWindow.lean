module

public import Asymptotics.Basic.SmoothingWinner
public import Asymptotics.Basic.SmoothingGapWindow
public import Asymptotics.Families.LeftEMGEdgeGap
public import Asymptotics.Families.LeftEMGEdgePenalty
public import Asymptotics.Families.LeftEMGEdgeRecovery
import Mathlib.Analysis.Complex.ExponentialBounds

set_option linter.style.header false

/-! # The rate-profiled EMG smoothing experiment

Displacement is measured relative to the sample minimum. The first mark
controls small widths. For large displacements, convexity lets us use
a whole block of the remaining marks through their average. The block
is always available on a fixed physical neighbourhood of the truth.

## Deviations

The chart retains displacements at most n/40, in first-spacing units.
The unrestricted MLE needs a separate consistency argument to enter
this chart. Uniqueness of the limiting winner is a hypothesis for
selection. The results are pathwise on a spacing coupling.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
open UnivariateML.SkewLSGaussian

namespace Asymptotics.LeftEMGEdgeWindow
open Twopiece4GedRaceConvergence Twopiece4GedPathLaw Twopiece4UniformSoftmin
open LeftEMGEdgeRace LeftEMGEdgeRecovery LeftEMGEdgePenalty

theorem gap_upper {x : ℕ → ℝ} (hx : ∀ j, 0 < x j)
    (h : Tendsto (fun i : ℕ ↦ Twopiece4UniformSoftmin.offset (headTail x).1 i / (i : ℝ))
      atTop (𝓝 1)) :
    ∃ A : ℝ, 0 ≤ A ∧ ∀ i : ℕ, gap x i ≤ A + 9 / 8 * i := by
  obtain ⟨J, hJ⟩ := eventually_atTop.mp
    (h.eventually (gt_mem_nhds (by norm_num : (1 : ℝ) < 9 / 8)))
  let C := ∑ i ∈ Finset.range (J + 1), gap x i
  have hC : 0 ≤ C := Finset.sum_nonneg fun i _ ↦ (gap_pos hx i).le
  refine ⟨x 1 + C, add_nonneg (hx _).le hC, ?_⟩
  intro i
  by_cases hij : i ≤ J
  · have hl : gap x i ≤ C := Finset.single_le_sum (fun j _ ↦ (gap_pos hx j).le)
      (Finset.mem_range.mpr (show i < J + 1 by omega))
    linarith [hx 1, Nat.cast_nonneg (α := ℝ) i]
  have hi' : (0 : ℝ) < i := Nat.cast_pos.mpr (by omega)
  have hu : Twopiece4UniformSoftmin.offset (headTail x).1 i / (i : ℝ) < 9 / 8 :=
    hJ i (by omega)
  rw [gap_eq x hx]
  linarith [(div_lt_iff₀ hi').mp hu]

/-- The first sixteenth of the race has a common affine upper envelope.
The slope 6/5 leaves room for profiling the rate in the Jensen bound. -/
theorem race_of_upper {x : ℕ → ℝ} (hx : ∀ j, 0 < x j)
    (hu : ∃ A : ℝ, 0 ≤ A ∧ ∀ i : ℕ, gap x i ≤ A + 9 / 8 * i) :
    ∃ A : ℝ, 0 ≤ A ∧ ∀ n : ℕ, ∀ i < n / 16, raceGap n x i ≤ A + 6 / 5 * i := by
  obtain ⟨A, hA, h⟩ := hu
  refine ⟨16 / 15 * A, by positivity, ?_⟩
  intro n i hi
  have hg := h i
  apply le_trans (b := 16 / 15 * gap x i) _ (by linarith only [hg])
  unfold gap raceGap
  rw [Finset.mul_sum]
  apply Finset.sum_le_sum
  intro j hj
  have hj' := Finset.mem_range.mp hj
  have hk : 16 * (j + 1) ≤ n := by omega
  have hN : (0 : ℝ) < ((n - (j + 1) : ℕ) : ℝ) := by exact_mod_cast (show 0 < n - (j + 1) by omega)
  have hle : (n : ℝ) ≤ 16 / 15 * ((n - (j + 1) : ℕ) : ℝ) := by
    have : (16 : ℝ) * ↑(j + 1 : ℕ) ≤ n := by exact_mod_cast hk
    rw [Nat.cast_sub (by omega : j + 1 ≤ n)]
    linarith
  rw [div_mul_eq_mul_div, div_le_iff₀ hN]
  linarith only [mul_le_mul_of_nonneg_left hle (hx (j + 1)).le]

theorem race_upper {x : ℕ → ℝ} (hx : ∀ j, 0 < x j)
    (h : Tendsto (fun i : ℕ ↦ Twopiece4UniformSoftmin.offset (headTail x).1 i / (i : ℝ))
      atTop (𝓝 1)) :
    ∃ A : ℝ, 0 ≤ A ∧ ∀ n : ℕ, ∀ i < n / 16, raceGap n x i ≤ A + 6 / 5 * i := by
  exact race_of_upper hx (gap_upper hx h)

theorem gap_upper_ae : ∀ᵐ x ∂stdExpSpace, ∃ A : ℝ, 0 ≤ A ∧
    ∀ i : ℕ, gap x i ≤ A + 9 / 8 * i := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  have h : ∀ᵐ z ∂law, Tendsto
      (fun i : ℕ ↦ Twopiece4UniformSoftmin.offset z.1 i / (i : ℝ)) atTop (𝓝 1) := by
    exact (measurePreserving_fst (μ := stdExpSpace)
      (ν := (expMeasure 1).prod (expMeasure 1))).quasiMeasurePreserving.ae offset_average_ae
  rw [← headTail_law] at h
  filter_upwards [raw_positive, ae_of_ae_map headTail_measurable.aemeasurable h] with x hx hx'
  exact gap_upper hx hx'

theorem race_upper_ae : ∀ᵐ x ∂stdExpSpace, ∃ A : ℝ, 0 ≤ A ∧
    ∀ n : ℕ, ∀ i < n / 16, raceGap n x i ≤ A + 6 / 5 * i := by
  filter_upwards [raw_positive, gap_upper_ae] with x hx hu
  exact race_of_upper hx hu

abbrev Point := ℝ × ℝ

def smooth : Set Point := {p | 0 < p.2}
def chart (n : ℕ) : Set Point := {p | 0 < p.2 ∧ p.1 ≤ (n : ℝ) / 40}

noncomputable def sample (x : ℕ → ℝ) (m : ℕ → ℝ) (n : ℕ) (p : Point) :=
  if 0 < p.2 then
    gain n (m n) p.1 p.2 - (loss (-p.1 / p.2) +
      ∑ i ∈ Finset.range (n - 1), loss ((raceGap n x i - p.1) / p.2))
  else 0

noncomputable def limit (x : ℕ → ℝ) (p : Point) :=
  if 0 < p.2 then criterion x p.2 p.1 else 0

theorem moving {x m : ℕ → ℝ} (hx : ∀ j, 0 < x j) (hg : (headTail x).1 ∈ goodTail)
    (hm : Tendsto m atTop (𝓝 1)) {u : ℕ → ℕ} (hu : Tendsto u atTop atTop)
    {z : ℕ → Point} {p : Point} (hp : 0 < p.2) (hz : Tendsto z atTop (𝓝 p)) :
    Tendsto (fun j ↦ sample x m (u j) (z j)) atTop (𝓝 (limit x p)) := by
  have hd := hz.fst_nhds
  have ht := hz.snd_nhds
  have hN := (tendsto_natCast_atTop_atTop (R := ℝ)).comp hu
  have hG := gain_limit hN (hm.comp hu) hd ht
  have hP := penalty_tendsto hx hg hu hd ht hp
  have hL := loss_continuous.continuousAt.tendsto.comp (hd.neg.div ht hp.ne')
  rw [limit, ite_eq_left hp, criterion, sub_sub]
  apply (hG.sub (hL.add hP)).congr'
  filter_upwards [ht.eventually (lt_mem_nhds hp)] with j hj
  rw [sample, ite_eq_left (show 0 < (z j).2 from hj)]
  rfl

private theorem cutoff : (11 / 10 : ℝ) * (6 / 5) < 2 * loss 0 := by
  rw [loss_zero]
  linarith only [log_two_gt_d9]

private theorem chart_bound {n : ℕ} (hn : 0 < n) {m : ℝ} (hm : 19 / 20 ≤ m)
    {p : Point} (hp : p ∈ chart n) :
    10 / 11 ≤ m - p.1 / n := by
  have hN : (0 : ℝ) < n := Nat.cast_pos.mpr hn
  have h : p.1 / n ≤ 1 / 40 := (div_le_iff₀ hN).mpr (by linarith only [hp.2])
  linarith

/-- All positive-width fits matching or beating the hard optimum lie
in one bounded rectangle separated from zero. This includes ties. -/
theorem confined {x m : ℕ → ℝ} (hm : Tendsto m atTop (𝓝 1))
    {A : ℝ} (hA : 0 ≤ A) (hy : ∀ n : ℕ, ∀ i < n / 16, raceGap n x i ≤ A + 6 / 5 * i) :
    ∃ ε M : ℝ, 0 < ε ∧ ∀ᶠ n in atTop, ∀ p ∈ chart n, 0 ≤ sample x m n p →
      p ∈ Icc (0 : ℝ) M ×ˢ Icc ε M := by
  obtain ⟨J, M, _, hwin⟩ := SmoothingGap.convex_window loss_pos loss_antitone
    cdf_strictLogConcave.concaveOn.neg hA (by norm_num) (by norm_num) cutoff
  obtain ⟨ε, hε, hgap⟩ := loss_gap (by norm_num : (0 : ℝ) < 11 / 10)
    (by norm_num : (0 : ℝ) < 11 / 10)
  refine ⟨ε, M, hε, ?_⟩
  filter_upwards [hm.eventually (le_mem_nhds (by norm_num : (19 : ℝ) / 20 < 1)),
    eventually_ge_atTop (16 * J + 48)] with n hm' hn
  intro p hp hc
  have ht := hp.1
  rw [sample, ite_eq_left ht, sub_nonneg] at hc
  have hl := chart_bound (by omega) hm' hp
  have hu : 0 < m n - p.1 / n := by linarith
  have hg := gain_le (t := p.2) (by exact_mod_cast (show 0 < n by omega))
    (by linarith only [hm'] : 0 < m n) hu
  have hs : 0 ≤ ∑ i ∈ Finset.range (n - 1), loss ((raceGap n x i - p.1) / p.2) :=
    Finset.sum_nonneg fun i _ ↦ loss_nonneg _
  have hp0 : 0 ≤ p.1 := by
    by_contra! h
    have hneg := mul_neg_of_pos_of_neg (inv_pos.mpr hu) h
    linarith only [hneg, hc, hg, hs, loss_nonneg (-p.1 / p.2)]
  have hb : gain n (m n) p.1 p.2 ≤ 11 / 10 * p.1 := by
    apply hg.trans
    apply mul_le_mul_of_nonneg_right _ hp0
    rw [inv_le_iff_one_le_mul₀ hu]
    linarith only [hl]
  have hN : 2 * p.1 ≤ 6 / 5 * ((n / 16 : ℕ) : ℝ) := by
    have hnn : (2 : ℝ) * n ≤ 48 * ((n / 16 : ℕ) : ℝ) := by
      exact_mod_cast (show 2 * n ≤ 48 * (n / 16) by omega)
    linarith only [hp.2, hnn]
  obtain ⟨_, hM, hT⟩ := hwin (by omega : J ≤ n / 16) ht hN (hy n) (by
    intro k hk
    have hk' := Finset.range_subset_range.mpr (show k ≤ n - 1 by omega)
    refine (Finset.sum_le_sum_of_subset_of_nonneg hk' (fun i _ _ ↦ loss_nonneg _)).trans ?_
    exact (le_add_of_nonneg_left (loss_nonneg _)).trans (hc.trans hb))
  refine ⟨⟨hp0, hM⟩, ?_, hT⟩
  by_contra! he
  have hlt := hgap (R := 0) ht he le_rfl le_rfl hb (by positivity)
    (le_add_of_nonneg_right hs)
  linarith only [hc, hlt]

/-- The universal hard versus smooth comparison applies on this chart. -/
theorem window {x m : ℕ → ℝ} (hx : ∀ j, 0 < x j) (hg : (headTail x).1 ∈ goodTail)
    (hm : Tendsto m atTop (𝓝 1)) {A : ℝ} (hA : 0 ≤ A)
    (hy : ∀ n : ℕ, ∀ i < n / 16, raceGap n x i ≤ A + 6 / 5 * i) :
    ∃ K, SmoothingWinner.Window (0 : Point) chart (sample x m) smooth (limit x) K ∧
      ∀ᶠ n in atTop, K ⊆ chart n ∧ ContinuousOn (sample x m n) K := by
  obtain ⟨ε, M, hε, hconf⟩ := confined hm hA hy
  let K := Icc (0 : ℝ) M ×ˢ Icc ε M
  have hpos : K ⊆ smooth := fun _ hp ↦ hε.trans_le hp.2.1
  have hchart (d : ℝ) : ∀ᶠ n : ℕ in atTop, d ≤ (n : ℝ) / 40 := by
    filter_upwards [tendsto_natCast_atTop_atTop.eventually (eventually_ge_atTop (40 * d))]
      with n hn
    linarith
  refine ⟨K, ⟨isCompact_Icc.prod isCompact_Icc, hpos, by simp [smooth],
    by simp [limit], ?_, ?_, ?_⟩, ?_⟩
  · exact hconf.mono fun n hn ↦ ⟨by simp [sample], hn⟩
  · intro p hp
    exact ⟨(hchart p.1).mono fun _ h ↦ ⟨hp, h⟩,
      moving hx hg hm tendsto_id hp tendsto_const_nhds⟩
  · intro u hu z p hp hz
    exact moving hx hg hm hu (hpos hp) hz
  · filter_upwards [hchart M, hm.eventually (le_mem_nhds (by norm_num : (19 : ℝ) / 20 < 1)),
      eventually_gt_atTop 0] with n hn hm' hn'
    have hk : K ⊆ chart n := fun _ hp ↦ ⟨hpos hp, hp.1.2.trans hn⟩
    refine ⟨hk, ?_⟩
    intro p hp
    have hpp : 0 < p.2 := hpos hp
    have hu : 0 < m n - p.1 / n := lt_of_lt_of_le (by norm_num) (chart_bound hn' hm' (hk hp))
    have hN : (0 : ℝ) < n := Nat.cast_pos.mpr hn'
    have hr : 0 < rate (m n - p.1 / n) (p.2 / n) := rate_pos hu _
    have hm0 : 0 < m n := by linarith
    apply ContinuousAt.continuousWithinAt
    have he : ∀ᶠ q : Point in 𝓝 p, 0 < q.2 :=
      (continuous_snd.tendsto p).eventually (lt_mem_nhds hpp)
    unfold sample
    apply ContinuousAt.congr_of_eventuallyEq _ (he.mono fun q hq ↦ ite_eq_left hq)
    unfold gain bulk rate
    have hden : 0 < m n - p.1 / n + sqrt ((m n - p.1 / n) ^ 2 + 4 * (p.2 / n) ^ 2) :=
      by positivity
    unfold rate at hr
    have hl := loss_continuous
    fun_prop (disch := first | positivity | assumption)

/-- On almost every spacing path the chart attains its maximum eventually,
and the infinite experiment attains its maximum too. -/
theorem attainment : ∀ᵐ x ∂stdExpSpace, ∀ m : ℕ → ℝ, Tendsto m atTop (𝓝 1) →
    (∀ᶠ n in atTop, ∃ p ∈ insert (0 : Point) (chart n),
      IsMaxOn (sample x m n) (insert 0 (chart n)) p) ∧
    ∃ p ∈ insert (0 : Point) smooth, IsMaxOn (limit x) (insert 0 smooth) p := by
  filter_upwards [raw_positive, tail_good, race_upper_ae] with x hx hg hupper
  intro m hm
  obtain ⟨A, hA, hy⟩ := hupper
  obtain ⟨K, W, hc⟩ := window hx hg hm hA hy
  exact ⟨W.attain hc, W.exists_limit (W.attain hc)⟩

/-- Smoothing affects the rate one order below its regular fluctuation.
In true-rate units, the correction relative to the hard MLE is the
limiting displacement divided by the sample size. -/
theorem rate_correction {m d t : ℕ → ℝ} {D T : ℝ}
    (hm : Tendsto m atTop (𝓝 1)) (hd : Tendsto d atTop (𝓝 D))
    (ht : Tendsto t atTop (𝓝 T)) :
    Tendsto (fun n : ℕ ↦ n * (rate (m n - d n / n) (t n / n) - (m n)⁻¹)) atTop (𝓝 D) := by
  have hN := tendsto_natCast_atTop_atTop (R := ℝ)
  have hr := rate_limit hN hm hd ht
  have hO : Tendsto (fun n : ℕ ↦ LeftEMGEdgeRecovery.offset n (m n) (d n) (t n))
      atTop (𝓝 D) := by
    simpa [LeftEMGEdgeRecovery.offset] using hd.sub ((hr.mul (ht.pow 2)).div_atTop hN)
  have h := (hr.mul hO).div hm one_ne_zero
  rw [one_mul, div_one] at h
  apply h.congr'
  filter_upwards [hm.eventually (lt_mem_nhds zero_lt_one),
    (gap_limit hN hm hd).eventually (lt_mem_nhds zero_lt_one),
    hN.eventually (eventually_gt_atTop 0)] with n hm' hu hn
  let a := rate (m n - d n / n) (t n / n)
  have he : a * (m n - d n / n + a * (t n / n) ^ 2) = 1 := rate_score hu _
  change a * (d n - a * t n ^ 2 / n) / m n = n * (a - (m n)⁻¹)
  field_simp at he ⊢
  linarith only [he]

/-- No Gaussian path limit is needed for selection, the gain or the
second-order rate correction. The mean may be any sequence tending to one
on the spacing path, including the empirical mean excess. -/
theorem edge_selection : ∀ᵐ x ∂stdExpSpace,
    {p | p ∈ insert (0 : Point) smooth ∧ IsMaxOn (limit x) (insert 0 smooth) p}.Subsingleton →
    ∀ a ∈ insert (0 : Point) smooth, IsMaxOn (limit x) (insert 0 smooth) a →
    ∀ m : ℕ → ℝ, Tendsto m atTop (𝓝 1) →
    ∀ w : ℕ → Point, (∀ᶠ n in atTop, w n ∈ insert 0 (chart n) ∧
      IsMaxOn (sample x m n) (insert 0 (chart n)) (w n)) →
    Tendsto (fun n : ℕ ↦
      ((w n, sample x m n (w n)), if w n = 0 then (1 : ℝ) else 0,
        n * (rate (m n - (w n).1 / n) ((w n).2 / n) - (m n)⁻¹)))
      atTop (𝓝 ((a, limit x a), if a = 0 then (1 : ℝ) else 0, a.1)) := by
  filter_upwards [raw_positive, tail_good, race_upper_ae] with x hx hg hupper
  intro hi a ha hma m hm w hw
  obtain ⟨A, hA, hy⟩ := hupper
  obtain ⟨K, W, _⟩ := window hx hg hm hA hy
  have ht := W.selection hi ha hma hw
  have hr := rate_correction hm ht.fst_nhds.fst_nhds.fst_nhds ht.fst_nhds.fst_nhds.snd_nhds
  exact ht.fst_nhds.prodMk_nhds (ht.snd_nhds.prodMk_nhds hr)

/-- Joint pathwise limit of location, width, rate, minimum, profile gain,
exact hard decision and twice the log likelihood ratio against the truth.
The mean fluctuation is supplied on the same coupling. -/
theorem joint : ∀ᵐ x ∂stdExpSpace,
    {p | p ∈ insert (0 : Point) smooth ∧ IsMaxOn (limit x) (insert 0 smooth) p}.Subsingleton →
    ∀ a ∈ insert (0 : Point) smooth, IsMaxOn (limit x) (insert 0 smooth) a →
    ∀ (m : ℕ → ℝ) (Z : ℝ), Tendsto m atTop (𝓝 1) →
    Tendsto (fun n : ℕ ↦ sqrt n * (1 - (m n + x 0 / n))) atTop (𝓝 Z) →
    ∀ w : ℕ → Point, (∀ᶠ n in atTop, w n ∈ insert 0 (chart n) ∧
      IsMaxOn (sample x m n) (insert 0 (chart n)) (w n)) →
    Tendsto (fun n : ℕ ↦
      ((x 0 + LeftEMGEdgeRecovery.offset n (m n) (w n).1 (w n).2, (w n).2,
        sqrt n * (rate (m n - (w n).1 / n) ((w n).2 / n) - 1), x 0),
        sample x m n (w n), if w n = 0 then (1 : ℝ) else 0,
        2 * (sample x m n (w n) + x 0 + n * (bulk (m n) 0 (m n)⁻¹ - bulk (m n) 0 1))))
      atTop (𝓝 ((x 0 + a.1, a.2, Z, x 0), limit x a, if a = 0 then (1 : ℝ) else 0,
        2 * limit x a + 2 * x 0 + Z ^ 2)) := by
  filter_upwards [raw_positive, tail_good, race_upper_ae] with x hx hg hupper
  intro hi a ha hma m Z hm hz w hw
  obtain ⟨A, hA, hy⟩ := hupper
  obtain ⟨K, W, _⟩ := window hx hg hm hA hy
  have ht := W.selection hi ha hma hw
  have hN := tendsto_natCast_atTop_atTop (R := ℝ)
  have hE := tendsto_const_nhds (f := (atTop : Filter ℕ)) (x := x 0)
  have hP := recovery_limit hN hm hE ht.fst_nhds.fst_nhds.fst_nhds ht.fst_nhds.fst_nhds.snd_nhds hz
  have hLR := likelihood_ratio_limit hN hm hE ht.fst_nhds.snd_nhds hz
  exact hP.prodMk_nhds (ht.fst_nhds.snd_nhds.prodMk_nhds (ht.snd_nhds.prodMk_nhds hLR))

end Asymptotics.LeftEMGEdgeWindow
