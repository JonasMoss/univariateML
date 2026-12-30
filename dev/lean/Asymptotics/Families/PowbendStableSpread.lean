module

public import Asymptotics.Families.PowbendStableDilation
public import Asymptotics.Basic.PositiveThresholds
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Spread of the cutoff law in the stable range

Above two, the exact two-copy scaling identity for the compensated
sum rules out a one-sided law. On either half-line its Laplace transform
would violate the second-moment inequality. At or below two the drift
escapes to negative infinity along dyadic thresholds, so the limiting
cutoff has no mass at zero. Continuity on the positive half-line then
gives a positive threshold with probability strictly between zero and one.

## Deviations

The argument concerns zero cutoff with exponent strictly between one
and three. The result is distributional and uses only the characteristic
function and the positive-threshold identities.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Stable

noncomputable section

open Boundary Heavy

variable {s u a c : ℝ} {Q L : Measure ℝ} [IsProbabilityMeasure Q] [IsProbabilityMeasure L]

private theorem two_copies (hs : 2 < s) (hs3 : s < 3) (hQ : charFun Q = characteristic s) :
    (Q.prod Q).map (fun p ↦ p.1 + p.2) = Q.map (scale s 2 * ·) := by
  have h : 1 < s := by linarith
  have he : (1 : ℝ) ^ (s-1) + 1 ^ (s-1) = scale s 2 ^ (s-1) := by
    rw [scale_pow h]
    norm_num
  simpa [delta,hs] using
    affine_stable h hs3 hQ one_pos one_pos (scale_pos s (by decide : 0 < 2)) he

private theorem scale_two_lt (hs : 2 < s) : scale s 2 < 2 := by
  by_contra! hn
  have h : scale s 2 ^ (1 : ℝ) < scale s 2 ^ (s - 1) :=
    rpow_lt_rpow_of_exponent_lt (by linarith) (by linarith)
  rw [rpow_one, scale_pow (by linarith : 1 < s), Nat.cast_ofNat] at h
  exact hn.not_gt h

private theorem integral_strict {R : Measure ℝ} [NeZero R] {g : ℝ → ℝ}
    (hi : Integrable g R) (hg : ∀ᵐ x ∂R, 0 < g x) : 0 < ∫ x, g x ∂R := by
  have hn : 0 ≤ᵐ[R] g := hg.mono fun _ h ↦ h.le
  refine lt_of_le_of_ne (integral_nonneg_of_ae hn) fun he ↦ ?_
  have hz := (integral_eq_zero_iff_of_nonneg_ae hn hi).mp he.symm
  obtain ⟨x, h₁, h₂⟩ := (hg.and hz).exists
  exact h₁.ne' h₂

private def lap (a c x : ℝ) := exp (-(c * (a * x)))

private theorem lap_int (ha : ∀ᵐ x ∂Q, 0 < a * x) (hc : 0 < c) : Integrable (lap a c) Q := by
  refine (integrable_const (1 : ℝ)).mono' (by unfold lap; fun_prop) ?_
  filter_upwards [ha] with x hx
  rw [lap, Real.norm_of_nonneg (exp_pos _).le]
  exact exp_le_one_iff.mpr (neg_nonpos.mpr (mul_pos hc hx).le)

private theorem lap_second (ha : ∀ᵐ x ∂Q, 0 < a * x) :
    (∫ x, lap a 1 x ∂Q) ^ 2 ≤ ∫ x, lap a 2 x ∂Q := by
  let m := ∫ x, lap a 1 x ∂Q
  have h : 0 ≤ ∫ x, lap a 2 x - 2 * m * lap a 1 x + m ^ 2 ∂Q := by
    apply integral_nonneg
    intro x
    have he : lap a 2 x = lap a 1 x ^ 2 := by
      rw [lap, lap, sq, ← exp_add]
      ring_nf
    change 0 ≤ lap a 2 x - 2 * m * lap a 1 x + m ^ 2
    rw [he]
    nlinarith [sq_nonneg (lap a 1 x - m)]
  have hi := lap_int ha one_pos
  have hj := lap_int ha zero_lt_two
  have hk : Integrable (fun x ↦ lap a 2 x - 2 * m * lap a 1 x) Q :=
    hj.sub (hi.const_mul _)
  rw [integral_add hk (integrable_const _), integral_sub hj (hi.const_mul _),
    integral_const_mul, integral_const, probReal_univ, one_smul] at h
  unfold m at h
  nlinarith

private theorem lap_scale (hs : 2 < s) (hs3 : s < 3) (hQ : charFun Q = characteristic s) (a : ℝ) :
    (∫ x, lap a 1 x ∂Q) ^ 2 = ∫ x, lap a (scale s 2) x ∂Q := by
  have he := congrArg (fun R : Measure ℝ ↦ ∫ x, lap a 1 x ∂R) (two_copies hs hs3 hQ)
  have hm : AEStronglyMeasurable (lap a 1) ((Q.prod Q).map (fun p ↦ p.1 + p.2)) := by
    unfold lap
    fun_prop
  have hn : AEStronglyMeasurable (lap a 1) (Q.map (scale s 2 * ·)) := by
    unfold lap
    fun_prop
  rw [integral_map (by fun_prop) hm, integral_map (by fun_prop) hn] at he
  have ha (p : ℝ × ℝ) : lap a 1 (p.1 + p.2) = lap a 1 p.1 * lap a 1 p.2 := by
    rw [lap, lap, lap, ← exp_add]
    ring_nf
  have hb (x : ℝ) : lap a 1 (scale s 2 * x) = lap a (scale s 2) x := by
    rw [lap, lap]
    ring_nf
  simp_rw [ha, hb] at he
  rwa [sq, ← integral_prod_mul]

private theorem no_halfline (hs : 2 < s) (hs3 : s < 3) (hQ : charFun Q = characteristic s) (a : ℝ) :
    ¬ ∀ᵐ x ∂Q, 0 < a * x := by
  intro ha
  have hi := lap_int ha (scale_pos s (show (0 : ℕ) < 2 by decide))
  have hj := lap_int ha zero_lt_two
  have hk : Integrable (fun x ↦ lap a (scale s 2) x - lap a 2 x) Q := hi.sub hj
  have hp : ∀ᵐ x ∂Q, 0 < lap a (scale s 2) x - lap a 2 x := by
    filter_upwards [ha] with x hx
    rw [sub_pos, lap, lap, exp_lt_exp, neg_lt_neg_iff]
    exact mul_lt_mul_of_pos_right (scale_two_lt hs) hx
  have hu := integral_strict hk hp
  rw [integral_sub hi hj, sub_pos, ← lap_scale hs hs3 hQ] at hu
  exact hu.not_ge (lap_second ha)

/-- In the finite-mean range the rank law has positive mass on both open half-lines. -/
theorem two_sides (hs : 2 < s) (hu : s < 3) (hQ : charFun Q = characteristic s) :
    0 < Q (Ici 0) ∧ Q (Ici 0) < 1 := by
  have := atomless (by linarith : 1 < s) hu hQ
  constructor
  · by_contra! h
    apply no_halfline hs hu hQ (-1)
    simpa [ae_iff, Ici] using (le_antisymm h bot_le : Q (Ici 0) = 0)
  by_contra! h
  have hz : Q (Iio 0) = 0 := by
    rw [← compl_Ici, prob_compl_eq_one_sub measurableSet_Ici, tsub_eq_zero_iff_le]
    exact h
  have hn : ∀ᵐ x ∂Q, x ≠ 0 := by simp [ae_iff]
  have hp : ∀ᵐ x ∂Q, 0 ≤ x := by simpa [ae_iff, Iio] using hz
  exact no_halfline hs hu hQ 1 ((hp.and hn).mono fun x hx ↦ by simpa using hx.1.lt_of_ne hx.2.symm)

private theorem diff_integrable (hs : 1 < s) (hu : s < 3) (hp : 0 < u) :
    IntegrableOn (density s (difference s u)) (Ioi 0) :=
  (diff_test hs hu (show Window s u u u from ⟨hp.le, le_rfl, le_rfl, Or.inr hp⟩)).integrable

private theorem half_negative (hs : 1 < s) (hu : s ≤ 2) : drift s (1/2) < 0 := by
  have hneg : ∀ᵐ x ∂volume.restrict (Ioi (0 : ℝ)), 0 < -density s (difference s (1/2)) x := by
    filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
    have hx' : 0 < x := hx
    rw [neg_pos, density, smul_eq_mul]
    apply mul_neg_of_pos_of_neg (rpow_pos_of_pos hx' _)
    rw [difference, sub_neg]
    simp only [centre, hu.not_gt, ↓reduceIte, tilt]
    exact mul_lt_mul_of_pos_left (exp_lt_exp.mpr (by linarith)) hx'
  have hi := diff_integrable hs (by linarith : s < 3) (show (0 : ℝ) < 1/2 by norm_num)
  have : NeZero (volume.restrict (Ioi (0 : ℝ))) :=
    ⟨fun he ↦ (by simp : volume (Ioi (0 : ℝ)) ≠ 0) (Measure.restrict_eq_zero.mp he)⟩
  have h := integral_strict hi.neg hneg
  simp only [Pi.neg_apply, integral_neg, neg_pos] at h
  exact div_neg_of_neg_of_pos h (Z_pos (valid hs le_rfl))

private theorem half_step (hs : 1 < s) (hu : s ≤ 2) (hp : 0 < u) :
    drift s (u/2) - drift s u = u ^ (s - 2) * drift s (1/2) := by
  have ht : s < 3 := by linarith
  have he : (∫ x in Ioi 0, density s (difference s (u/2)) x -
      density s (difference s u) x) =
      ∫ x in Ioi 0, (u ^ s / u) * density s (difference s (1/2)) (u * x) := by
    refine setIntegral_congr_fun measurableSet_Ioi ?_
    intro x hx
    have hx' : 0 < x := hx
    have hd : difference s (1/2) (u * x) =
        u * (difference s (u/2) x - difference s u x) := by
      simp only [difference, centre, hu.not_gt, ↓reduceIte, tilt,
        show 1 / 2 * (u * x) = u / 2 * x by ring]
      ring
    have hx'' : u ^ s * u ^ (-s) = 1 := by rw [← rpow_add hp, add_neg_cancel, rpow_zero]
    simp only [density, smul_eq_mul, mul_rpow hp.le hx'.le, hd]
    field_simp
    linear_combination
      -(difference s (u/2) x - difference s u x) * hx''
  rw [drift, drift, ← sub_div, ← integral_sub (diff_integrable hs ht (half_pos hp))
    (diff_integrable hs ht hp), he, integral_const_mul, integral_comp_mul_left_Ioi _ _ hp,
    mul_zero, smul_eq_mul, drift, rpow_sub hp, rpow_two]
  ring

private theorem arbitrarily_negative (hs : 1 < s) (hu : s ≤ 2) (R : ℝ) :
    ∃ u > 0, R ≤ -drift s u := by
  have hn := half_negative hs hu
  have hb (n : ℕ) : ∃ u > 0, u ≤ 1 ∧ drift s u ≤ n * drift s (1/2) := by
    induction n with
    | zero =>
      refine ⟨1, one_pos, le_rfl, ?_⟩
      simp [drift, density, difference, centre, hu.not_gt, tilt]
    | succ n ih =>
      obtain ⟨u, hp, h₁, h₂⟩ := ih
      refine ⟨u/2, half_pos hp, by linarith, ?_⟩
      have h₃ := one_le_rpow_of_pos_of_le_one_of_nonpos hp h₁ (sub_nonpos.mpr hu)
      rw [Nat.cast_succ]
      linarith [half_step hs hu hp, mul_le_mul_of_nonpos_right h₃ hn.le]
  obtain ⟨n, hm⟩ := exists_nat_gt (R / -drift s (1/2))
  obtain ⟨u, hp, _, h⟩ := hb n
  exact ⟨u, hp, by linarith [(div_lt_iff₀ (neg_pos.mpr hn)).mp hm]⟩

omit [IsProbabilityMeasure L] in
/-- The cutoff has no mass at zero in the infinite-mean range, including exponent two. -/
theorem zero_infinite (hs : 1 < s) (hu : s ≤ 2)
    (hL : PositiveThresholds.Values (fun u ↦ Q (Ici (-drift s u))) L) :
    L (Iic 0) = 0 := by
  have ht : Tendsto (fun t ↦ Q (Ici t)) atTop (𝓝 (Q ∅)) := by
    refine PositiveThresholds.mass Ici (fun _ ↦ measurableSet_Ici)
      MeasurableSet.empty (ae_of_all _ fun x ↦ ?_)
    filter_upwards [eventually_gt_atTop x] with t ht
    exact iff_of_false ht.not_ge (notMem_empty _)
  rw [measure_empty] at ht
  apply le_bot_iff.mp
  refine le_of_tendsto_of_tendsto tendsto_const_nhds ht (.of_forall fun t ↦ ?_)
  obtain ⟨u, hp, h⟩ := arbitrarily_negative hs hu t
  exact (measure_mono (Iic_subset_Iic.mpr hp.le)).trans
    ((hL.2 u hp).trans_le (measure_mono (Ici_subset_Ici.mpr h)))

private theorem drift_right (hs : 2 < s) (hu : s < 3) :
    Tendsto (drift s) (𝓝[>] 0) (𝓝 0) := by
  have h : ∀ᶠ u in 𝓝[>] (0 : ℝ), Window s 0 1 u := by
    filter_upwards [self_mem_nhdsWithin,
      mem_nhdsWithin_of_mem_nhds (Iic_mem_nhds one_pos)] with u hp h₁
    exact ⟨le_rfl, le_of_lt hp, h₁, Or.inl hs⟩
  have ht : 1 < s := by linarith
  have hz : Window s 0 1 0 := ⟨le_rfl, le_rfl, zero_le_one, Or.inl hs⟩
  conv_rhs => rw [← drift_zero hs]
  unfold drift
  apply Tendsto.div_const
  apply tendsto_integral_filter_of_dominated_convergence _
    (h.mono (fun u hh ↦ (diff_test ht hu hh).integrable.aestronglyMeasurable)) _
      (diff_test ht hu hz).env
  · refine ae_of_all _ fun x ↦ ?_
    exact (((difference_cont s).comp
      (continuous_id.prodMk (continuous_const (y := x)))).continuousAt.tendsto.const_smul
      (x ^ (-s))).mono_left nhdsWithin_le_nhds
  filter_upwards [h] with u hh
  filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
  exact (diff_test ht hu hh).bound hx le_rfl

/-- The limiting cutoff puts a proper fraction of its mass at zero above two. -/
theorem zero_finite (hs : 2 < s) (hu : s < 3) (hQ : charFun Q = characteristic s)
    (hL : PositiveThresholds.Values (fun u ↦ Q (Ici (-drift s u))) L) :
    L (Iic 0) = Q (Ici 0) ∧ 0 < L (Iic 0) ∧ L (Iic 0) < 1 := by
  have := atomless (by linarith : 1 < s) hu hQ
  have hp := PositiveThresholds.ici (Q := Q) fun x ↦ measure_singleton x
  have ht := (drift_right hs hu).neg
  rw [neg_zero] at ht
  have he : L (Iic 0) = Q (Ici 0) := by
    refine tendsto_nhds_unique_of_eventuallyEq (PositiveThresholds.right_zero L)
      (hp.continuousAt.tendsto.comp ht) ?_
    filter_upwards [self_mem_nhdsWithin] with u hu'
    exact hL.2 u hu'
  exact ⟨he, he.symm ▸ (two_sides hs hu hQ)⟩

/-- The stable cutoff limit has a nontrivial positive threshold for all exponents
strictly between one and three. -/
theorem spread (hs : 1 < s) (hu : s < 3) (hQ : charFun Q = characteristic s)
    (hL : PositiveThresholds.Values (fun u ↦ Q (Ici (-drift s u))) L) :
    ∃ u > 0, 0 < L (Iic u) ∧ L (Iic u) < 1 := by
  have h₀ : L (Iic 0) < 1 := by
    rcases le_or_gt s 2 with h|h
    · rw [zero_infinite hs h hL]
      exact zero_lt_one
    exact (zero_finite h hu hQ hL).2.2
  obtain ⟨y, hy, hy'⟩ := exists_between h₀
  have ht : Tendsto (fun t ↦ L (Iic t)) atTop (𝓝 (L univ)) := by
    refine PositiveThresholds.mass Iic (fun _ ↦ measurableSet_Iic)
      MeasurableSet.univ (ae_of_all _ fun x ↦ ?_)
    filter_upwards [eventually_ge_atTop x] with t ht
    exact iff_of_true ht (mem_univ _)
  rw [measure_univ] at ht
  obtain ⟨a, ha, h₁⟩ := ((eventually_mem_nhdsWithin (s := Ioi (0 : ℝ)) (a := 0)).and
    ((PositiveThresholds.right_zero L).eventually (gt_mem_nhds hy))).exists
  obtain ⟨b, hb, h₂⟩ := ((eventually_ge_atTop a).and
    (ht.eventually (lt_mem_nhds hy'))).exists
  have := atomless hs hu hQ
  have hp := PositiveThresholds.ici (Q := Q) fun x ↦ measure_singleton x
  have hc : ContinuousOn (fun u ↦ L (Iic u)) (Icc a b) := by
    apply (hp.comp_continuousOn ((drift_cont hs hu).neg.mono
      (show Icc a b ⊆ Ioi 0 from fun u hu ↦ lt_of_lt_of_le ha hu.1))).congr
    exact fun u hu ↦ hL.2 u (lt_of_lt_of_le ha hu.1)
  obtain ⟨u, hu', he⟩ := intermediate_value_Icc hb hc (show y ∈ Icc _ _ from ⟨h₁.le, h₂.le⟩)
  change L (Iic u) = y at he
  exact ⟨u, lt_of_lt_of_le ha hu'.1, (bot_le.trans_lt hy).trans_eq he.symm, he.trans_lt hy'⟩

end
end Asymptotics.Powbend.Stable
end
