module

public import Asymptotics.Families.FKMLUniformRank
import all Asymptotics.Families.FKMLUniformSlice
import all Asymptotics.Families.FKMLUniformSandwich
import all Asymptotics.Families.FKMLUniformRates
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Positive score excludes both upper FKML faces

## Deviations
Held location at uniform truth. Pathwise along subsequences with
positive limiting spacings and positive limiting common score.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.Threshold
namespace Asymptotics.FKMLGlobal.Uniform
open TukeyLambdaRegular

variable {S K m v : ℝ} {N : ℕ → ℕ}

private theorem slow (hs : 0 < S) {a : ℝ} (ha : 0 < a) (c : ℝ) :
    Tendsto (fun n : ℝ ↦ (c + log (2 * S * n ^ 2)) / n ^ a) atTop (𝓝 0) := by
  have ht := (isLittleO_log_rpow_atTop ha).tendsto_div_nhds_zero
  have hc := (tendsto_const_nhds (x := c + log (2 * S))).div_atTop (tendsto_rpow_atTop ha)
  have h := hc.add (ht.const_mul 2)
  rw [mul_zero, add_zero] at h
  refine h.congr' ?_
  filter_upwards [eventually_gt_atTop 0] with n hn
  rw [log_mul (by positivity) (by positivity : n ^ 2 ≠ 0), log_pow]
  push_cast
  ring

private theorem factor_limit (hs : 0 < S) (hk : 0 < K) :
    Tendsto (fun n : ℝ ↦ √n * lossFactor S K n) atTop (𝓝 0) := by
  have h := (slow hs (show 0 < (1 : ℝ) / 4 by norm_num) 1).mul_const (2 * (4 * K) ^ exponent)
  rw [zero_mul] at h
  refine h.congr' ?_
  filter_upwards [eventually_gt_atTop 0] with n hn
  rw [lossFactor, ← mul_div_assoc, div_rpow (by positivity) hn.le]
  have he : n ^ exponent = √n * n ^ ((1 : ℝ) / 4) := by
    rw [sqrt_eq_rpow, ← rpow_add hn]
    norm_num [exponent]
  rw [he]
  field_simp

private theorem cap_limit (hs : 0 < S) (hn : Tendsto N atTop atTop) (v : ℝ) :
    Tendsto (fun j ↦ cap S (N j) (level v (N j))) atTop (𝓝 1) := by
  have ht := ((slow hs (show 0 < (1 : ℝ) / 2 by norm_num) 0).const_mul (2 * v)).rexp
  rw [mul_zero, exp_zero] at ht
  refine (ht.comp (tendsto_natCast_atTop_atTop.comp hn)).congr fun j ↦ ?_
  simp only [Function.comp_apply, cap, level, sub_sub_cancel, sqrt_eq_rpow, zero_add]
  ring_nf

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (y : IIDSample P (Strong.law (param m S))) {w : Ω}

private theorem moment_limit (hs : 0 < S) :
    ∀ᵐ w ∂P, ∃ M, Tendsto (fun n ↦ empiricalMean y (moment m S) n w) atTop (𝓝 M) := by
  filter_upwards [Alias.edge_mean (unitSample y hs)
    (show exponent ∈ Ioo (0 : ℝ) 1 by norm_num [exponent])] with w hw
  exact ⟨_, hw⟩

private def contribution (v : ℝ) (b : Bool) (n : ℕ) (w : Ω) :=
  let s := level v n
  (n : ℝ) * (shape b (moving y v n w) - s) *
    ((empiricalMean y (depth b m S) n w + log s) / (2 * cap S n s) - 1 / 2)

private def motionFloor (v K : ℝ) (n : ℕ) (w : Ω) :=
  contribution y v false n w + contribution y v true n w -
    v * (√(n : ℝ) * lossFactor S K n) * empiricalMean y (moment m S) n w

private theorem aggregate {n : ℕ} (hn : 0 < n) (v K : ℝ)
    (p u : Fin n → ℝ)
    (h : ∀ i : Fin n,
      let q := moving y v n w
      let s := level v n
      ((shape false q - s) * (depth false m S (y.obs i w) + log s) +
       (shape true q - s) * (depth true m S (y.obs i w) + log s)) /
        (2 * cap S n s) - (1 - s) * (lossFactor S K n * moment m S (y.obs i w)) ≤
        rankBound q s (p i) (u i)) :
    motionFloor y v K n w ≤ ∑ i : Fin n, (rankBound (moving y v n w) (level v n) (p i) (u i) -
      ((shape false (moving y v n w) - level v n) +
        (shape true (moving y v n w) - level v n)) / 2) := by
  let q := moving y v n w
  let s := level v n
  have H := Finset.sum_le_sum (s := Finset.univ) fun i _ ↦ sub_le_sub (h i)
    (le_refl (((shape false q - s) + (shape true q - s)) / 2))
  refine le_trans ?_ H
  simp only [Finset.sum_sub_distrib, ← Finset.sum_div, Finset.sum_add_distrib,
    ← Finset.mul_sum, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul,
    sum_mean y hn (depth false m S), sum_mean y hn (depth true m S), sum_mean y hn (moment m S)]
  have he : v * √(n : ℝ) = (n : ℝ) * (1 - level v n) := by
    unfold level
    rw [sub_sub_cancel, ← mul_div_assoc, mul_comm (n : ℝ), mul_div_assoc,
      (show (n : ℝ) / √(n : ℝ) = √(n : ℝ) from
        (div_eq_iff (by positivity)).mpr (mul_self_sqrt (by positivity)).symm)]
  simp only [motionFloor, contribution, q, s, ← mul_assoc v, he]
  exact le_of_eq (by ring)

private theorem trial_side (hs : 0 < S) (hv : 0 < v) (hn : Tendsto N atTop atTop)
    {e : ℝ × ℝ} (he : Tendsto (fun j ↦ spacing y (N j) w) atTop (𝓝 e))
    (b : Bool) (hpos : 0 < pick b e) (hk : pick b e / S < K) :
    ∀ᶠ j in atTop,
      let s := level v (N j)
      let a := shape b (moving y v (N j) w)
      s ≤ a ∧ a ≤ 1 ∧ 1 - s / a ≤ K / (N j : ℝ) ∧
      ∀ i : Fin (N j), 1 / (N j : ℝ) / (N j : ℝ) ≤ S * (s / a) + orient b m (y.obs i w) := by
  have ht := ((cleared_limit y hn he b).div_const S).eventually (gt_mem_nhds hk)
  have ha := (moving_shift y hs v hn he b).eventually (lt_mem_nhds (div_pos hpos hs))
  filter_upwards [(moving_trial y hs hv hn he).1, ht, ha, hn.eventually (eventually_gt_atTop 0)]
    with j hj h h' hn'
  intro s a
  have hN : 0 < (N j : ℝ) := by positivity
  have hR : S * (s / a) = cleared y b (N j) w := by
    rw [← mul_div_assoc]
    exact (hj.2.2 b).2
  refine ⟨(sub_pos.mp (pos_of_mul_pos_right h' hN.le)).le, (hj.2.2 b).1.2.le, ?_, ?_⟩
  · rw [← hR, div_lt_iff₀ hs] at h
    rw [le_div_iff₀ hN]
    apply le_of_mul_le_mul_left _ hs
    linarith
  intro i
  rw [hR, cleared]
  linarith [(radius_spec y b m hn' w).1 i]

private theorem floor_limit (hs : 0 < S) (hk : 0 < K) (v : ℝ)
    (hn : Tendsto N atTop atTop) {e : ℝ × ℝ}
    (he : Tendsto (fun j ↦ spacing y (N j) w) atTop (𝓝 e))
    (hd : ∀ b, Tendsto (fun n ↦ empiricalMean y (depth b m S) n w) atTop (𝓝 1))
    {M : ℝ} (hm : Tendsto (fun n ↦ empiricalMean y (moment m S) n w) atTop (𝓝 M)) :
    Tendsto (fun j ↦ motionFloor y v K (N j) w) atTop (𝓝 0) := by
  have hc (b) : Tendsto (fun j ↦ contribution y v b (N j) w) atTop (𝓝 0) := by
    have h1 := (hd b).comp hn
    have h2 := (level_limit hn v).log one_ne_zero
    have h3 := ((h1.add h2).div ((cap_limit hs hn v).const_mul 2) (by norm_num)).sub_const (1 / 2)
    have h := (moving_shift y hs v hn he b).mul h3
    norm_num at h
    exact h
  have hN : Tendsto (fun j ↦ (N j : ℝ)) atTop atTop := tendsto_natCast_atTop_atTop.comp hn
  have h := ((hc false).add (hc true)).sub
    ((((factor_limit hs hk).comp hN).const_mul v).mul (hm.comp hn))
  rw [add_zero, mul_zero, zero_mul, sub_zero] at h
  exact h

variable [IsProbabilityMeasure P]

theorem motion_nonnegative (hs : 0 < S) :
    ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, Tendsto N atTop atTop → ∀ e : ℝ × ℝ,
      Tendsto (fun j ↦ spacing y (N j) w) atTop (𝓝 e) → 0 < e.1 → 0 < e.2 →
      ∀ v : ℝ, 0 < v → ∀ r : ℝ, r < 0 →
      ∀ᶠ j in atTop, r ≤ motionError y v (N j) w := by
  filter_upwards [regular_sample y false hs, regular_sample y true hs, moment_limit y hs]
    with w hl hr hm N hn e he hel her v hv r hneg
  obtain ⟨M, hM⟩ := hm
  let K := max (e.1 / S) (e.2 / S) + 1
  have hL : e.1 / S < K := (le_max_left _ _).trans_lt (lt_add_one _)
  have hR : e.2 / S < K := (le_max_right _ _).trans_lt (lt_add_one _)
  have hk := (div_pos hel hs).trans hL
  have hD (b) : Tendsto (fun n ↦ empiricalMean y (depth b m S) n w) atTop (𝓝 1) := by
    cases b
    · exact hl.2.1
    · exact hr.2.1
  have hlim := floor_limit y hs hk v hn he hD hM
  have hN : Tendsto (fun j ↦ (N j : ℝ)) atTop atTop := tendsto_natCast_atTop_atTop.comp hn
  have ht := (hN.eventually (eventually_ge_atTop (1 / (2 * S))))
  have ht' := hN.eventually (eventually_ge_atTop 1)
  have hs' := (level_limit hn v).eventually (lt_mem_nhds (by norm_num : (1 : ℝ) / 2 < 1))
  filter_upwards [motion_lower y hs hv hn he hl.1, trial_side y hs hv hn he false hel hL,
    trial_side y hs hv hn he true her hR, hn.eventually (eventually_gt_atTop 0),
    hlim.eventually (lt_mem_nhds hneg), ht, ht', hs'] with j hj ha hb hn' ht0 ht1 ht2 hs0
  obtain ⟨p, u, hp, hu, hbound⟩ := hj
  have hc : 1 ≤ 2 * S * (N j : ℝ) ^ 2 := by
    have h := (div_le_iff₀ (by positivity : 0 < 2 * S)).mp ht1
    have h' : 1 ≤ (N j : ℝ) := ht2
    nlinarith [mul_le_mul_of_nonneg_right h (show 0 ≤ (N j : ℝ) by positivity)]
  refine ht0.le.trans ((aggregate y hn' v K p u ?_).trans hbound)
  intro i
  exact paired_bound hs hk (by positivity) hc hs0.le ha.1 hb.1 ha.2.1 hb.2.1
    (hp i).1 (hu i).1 ha.2.2.1 hb.2.2.1 (ha.2.2.2 i) (hb.2.2.2 i)
    (hl.1 i) (hp i).2 (hu i).2

/-- A positive limiting score excludes both upper faces for every
centered global maximizer, without any assumed likelihood error bound. -/
theorem positive_interior (hs : 0 < S) :
    ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, StrictMono N → ∀ (e : ℝ × ℝ) (z : ℝ),
      Tendsto (fun j ↦ spacing y (N j) w) atTop (𝓝 e) →
      Tendsto (fun j ↦ normalizedScore y (common m S) (N j) w) atTop (𝓝 z) →
      0 < e.1 → 0 < e.2 → 0 < z →
      ∀ᶠ j in atTop, ∀ p ∈ centered m (fun _ ↦ true),
        IsMaxOn (extendedTotal y logE (N j) w) (centered m (fun _ ↦ true)) p →
        ∀ b, shape b p < 1 := by
  obtain ⟨q, _, hf⟩ := exists_pair y hs
  filter_upwards [interior_of_motion y hs hf, motion_nonnegative y hs]
    with w hw hm N hn e z he hz hl hr hpos
  have hi := Alias.info_pos
  obtain ⟨r, h1, h2⟩ := exists_between
    (show -(z ^ 2 / (2 * Alias.information)) < 0 by exact neg_neg_of_pos (by positivity))
  exact hw N hn e z he hz hpos r h1
    (hm N hn.tendsto_atTop e he hl hr _ (div_pos hpos hi) r h2)

private def cut (z : (ℝ × ℝ) × ℝ) := max 0 (min (min z.1.1 z.1.2) z.2)

private theorem cut_mass (hs : 0 < S) : source S (cut ⁻¹' Ioi 0) = 1 / 2 := by
  have hr : 0 < 1 / (2 * S) := by positivity
  let := isProbabilityMeasure_expMeasure hr
  have he := Threshold.exp_tail hr 0
  simp only [le_refl, ite_true, mul_zero, neg_zero, exp_zero, measureReal_def,
    ENNReal.toReal_eq_one_iff] at he
  have hg : Alias.normal (Iic 0) = 1 / 2 :=
    Face.gaussian_half_nonpositive _ (Real.toNNReal_pos.mpr Alias.info_pos).ne'
  rw [show cut ⁻¹' Ioi 0 = (Ioi 0 ×ˢ Ioi 0) ×ˢ Ioi 0 by ext z; simp [cut],
    source, Measure.prod_prod, Measure.prod_prod, he, one_mul, one_mul,
    ← compl_Iic, prob_compl_eq_one_sub measurableSet_Iic, hg, ENNReal.sub_half ENNReal.one_ne_top]

/-- Every measurable eventual global MLE moves both shapes below one
with asymptotic lower probability at least one half. -/
theorem interior_liminf (hs : 0 < S) (q : ℕ → Ω → Chart) (hm : ∀ n, Measurable (q n))
    (hf : ∀ᵐ w ∂P, ∀ᶠ n in atTop, q n w ∈ centered m (fun _ ↦ true) ∧
      IsMaxOn (extendedTotal y logE n w) (centered m (fun _ ↦ true)) (q n w)) :
    1 / 2 ≤ liminf (fun n ↦ P {w | (q n w).2.1 < 1 ∧ (q n w).2.2 < 1}) atTop := by
  let := source_prob hs
  have hx := inputs_limit y hs
  let X := fun n ↦ (hx.forall_aemeasurable n).mk (inputs y n)
  have hX (n) : Measurable (X n) := (hx.forall_aemeasurable n).measurable_mk
  have hx' := hx.congr (fun n ↦ (hx.forall_aemeasurable n).ae_eq_mk) (ae_of_all _ fun _ ↦ rfl)
  have hc : Continuous cut := by unfold cut; fun_prop
  let A := fun n ↦ {w | (q n w).2.1 < 1 ∧ (q n w).2.2 < 1}
  let Y := fun n ↦ (A n).indicator (cut ∘ X n)
  have hy (n) : Measurable (Y n) := (hc.measurable.comp (hX n)).indicator
    ((measurableSet_lt (hm n).snd.fst measurable_const).inter
      (measurableSet_lt (hm n).snd.snd measurable_const))
  have h : TendstoInDistribution Y atTop (cut ∘ id) (fun _ ↦ P) (source S) := by
    refine limit_of_pathwise_subsequences hc hx' hX hy ?_
    filter_upwards [positive_interior y hs, hf,
      ae_all_iff.mpr (fun n ↦ (hx.forall_aemeasurable n).ae_eq_mk)] with w hw hfit hobs N hn z hz
    have hz' : Tendsto (fun j ↦ inputs y (N j) w) atTop (𝓝 z) :=
      hz.congr fun j ↦ (hobs _).symm
    have ht : Tendsto (fun j ↦ cut (X (N j) w)) atTop (𝓝 (cut z)) := (hc.tendsto _).comp hz
    rcases (le_max_left 0 (min (min z.1.1 z.1.2) z.2)).eq_or_lt with h0|h0
    · change 0 = cut z at h0
      refine tendsto_of_tendsto_of_tendsto_of_le_of_le
        (show Tendsto (fun _ : ℕ ↦ (0 : ℝ)) atTop (𝓝 (cut z)) by
          rw [← h0]; exact tendsto_const_nhds)
        ht ?_ ?_
      · intro j
        exact indicator_nonneg (fun _ _ ↦ le_max_left _ _) _
      · intro j
        exact indicator_le_self' (fun _ _ ↦ le_max_left _ _) _
    simp only [lt_max_iff, lt_self_iff_false, false_or, lt_min_iff] at h0
    have hp := hw N hn z.1 z.2 hz'.fst_nhds hz'.snd_nhds h0.1.1 h0.1.2 h0.2
    refine ht.congr' ?_
    filter_upwards [hp, hn.tendsto_atTop.eventually hfit] with j hj hk
    have hi := hj _ hk.1 hk.2
    exact (indicator_of_mem (show w ∈ A (N j) from ⟨hi false, hi true⟩) (cut ∘ X (N j))).symm
  have H := ProbabilityMeasure.le_liminf_measure_open_of_tendsto h.tendsto
    (isOpen_Ioi (a := (0 : ℝ)))
  change (source S).map cut (Ioi 0) ≤ liminf (fun n ↦ P.map (Y n) (Ioi 0)) atTop at H
  rw [Measure.map_apply hc.measurable measurableSet_Ioi, cut_mass hs] at H
  refine H.trans (liminf_le_liminf (Eventually.of_forall fun n ↦ ?_))
  rw [Measure.map_apply (hy n) measurableSet_Ioi]
  apply measure_mono
  intro w hw
  by_contra h
  change 0 < (A n).indicator (cut ∘ X n) w at hw
  have hn : w ∉ A n := h
  rw [indicator_of_notMem hn] at hw
  exact (lt_irrefl _) hw

end Asymptotics.FKMLGlobal.Uniform
