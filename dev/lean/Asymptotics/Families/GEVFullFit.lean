module

public import Asymptotics.Families.GEVFullPair
public import Asymptotics.Families.GEVHeldAt
import all Asymptotics.Endpoint.GEVModel
import all Asymptotics.Endpoint.GEVEdge
import all Asymptotics.Threshold.Contact

set_option linter.style.header false

/-!
# Exact GEV fitting with all parameters free

For distinct observations and sample size at least three, only the
factor nearest the fitted location may diverge as scale collapses.
All other factors decay at least linearly in the scale. The resulting
uniform bound and the location and large-scale bounds reduce the
problem to a compact rectangle. For two observations the sharp pair
bound supplies a maximizer directly.

## Deviations

The deterministic result assumes distinct observations. This holds
almost surely under the distance laws with exponent at least one.
Shape is fitted over the closed interval from minus one to one.
No uniqueness assertion is needed.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.Endpoint.GEV.UnitFull

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {n : ℕ} {a α : ℝ}

private theorem small_scale (D : Fin n → ℝ) (hn : 2 < n) (hd : Function.Injective D)
    {B : ℝ} (hB : 0 < B) :
    ∃ l ∈ Ioo (0 : ℝ) 1, ∀ p ∈ fitDomain, p.2.1 ≤ l → fitLikelihood D p ≤ B := by
  let L (i j : Fin n) := 12 / (D i - D j)^2
  let K (j : Fin n) := 2 * (∏ i ∈ Finset.univ.erase j, L i j)
  have he (j) : ∀ᶠ x in 𝓝 (0 : ℝ), K j * x^(n-2) < B := by
    have hc : ContinuousAt (fun x : ℝ ↦ K j * x^(n-2)) 0 := by fun_prop
    exact hc.eventually (Iio_mem_nhds (show K j * (0 : ℝ)^(n-2) < B by
      rw [zero_pow (by omega : n-2 ≠ 0), mul_zero]; exact hB))
  obtain ⟨δ,hδ,h⟩ := Metric.mem_nhds_iff.mp (eventually_all.mpr he)
  let l := min δ 1 / 2
  have hl : 0 < l := by unfold l; positivity
  have hl' := half_lt_self (show 0 < min δ 1 by positivity)
  refine ⟨l, ⟨hl, hl'.trans_le (min_le_right _ _)⟩, ?_⟩
  intro p hp hs
  have hσ : 0 < p.2.1 := hp.1
  have hm : p.2.1 ∈ Metric.ball (0 : ℝ) δ := by
    rw [Metric.mem_ball, Real.dist_eq, sub_zero, abs_of_pos hσ]
    exact hs.trans_lt (hl'.trans_le (min_le_left _ _))
  obtain ⟨j,_,hj⟩ := Finset.exists_min_image Finset.univ (fun i ↦ |-D i - p.1|)
    ⟨⟨0, by omega⟩, Finset.mem_univ _⟩
  have hprod : (∏ i ∈ Finset.univ.erase j, density (D i) p) ≤
      ∏ i ∈ Finset.univ.erase j, L i j * p.2.1 := by
    refine Finset.prod_le_prod₀ (fun _ _ ↦ density_nonnegative_on_domain hp) ?_
    intro i hi
    have hgap := sq_pos_of_ne_zero (sub_ne_zero.mpr (hd.ne (Finset.mem_erase.mp hi).1))
    have hsep : |D i - D j| ≤ 2 * |-D i - p.1| := by
      rw [show D i - D j = (-D j - p.1) - (-D i - p.1) by ring]
      exact (abs_sub _ _).trans (by linarith only [hj i (Finset.mem_univ i)])
    have hsquare := pow_le_pow_left₀ (abs_nonneg _) hsep 2
    rw [sq_abs, mul_pow, sq_abs] at hsquare
    unfold L
    rw [div_mul_eq_mul_div, le_div_iff₀ hgap]
    linarith only [mul_le_mul_of_nonneg_right hsquare
      (density_nonnegative_on_domain (d := D i) hp), density_tail_bound (d := D i) hp]
  apply le_trans _ (h hm j).le
  unfold fitLikelihood
  rw [← Finset.mul_prod_erase _ _ (Finset.mem_univ j)]
  refine (mul_le_mul (density_bound hp) hprod
    (Finset.prod_nonneg (fun _ _ ↦ density_nonnegative_on_domain hp)) (by positivity)).trans ?_
  rw [Finset.prod_mul_distrib, Finset.prod_const,
    Finset.card_erase_of_mem (Finset.mem_univ _), Finset.card_univ, Fintype.card_fin,
    show n-1 = n-2+1 by omega, pow_succ]
  unfold K
  exact le_of_eq (by field_simp)

theorem attained_of_two_lt (D : Fin n → ℝ) (hn : 2 < n) (hd : Function.Injective D) :
    ∃ p ∈ fitDomain, IsMaxOn (fitLikelihood D) fitDomain p := by
  let q : Param := (0,1,0)
  have hq (i : Fin n) : 0 < density (D i) q := by
    simp only [q, density, ite_true]
    positivity
  obtain ⟨l,hl,hs⟩ := small_scale D hn hd (B := fitLikelihood D q)
    (Finset.prod_pos fun i _ ↦ hq i)
  have hlarge (i : Fin n) : ∀ᶠ R : ℝ in atTop, ∀ p ∈ fitDomain,
      R ≤ p.2.1 → density (D i) p ≤ density (D i) q := by
    filter_upwards [eventually_ge_atTop (2 / density (D i) q)] with R hR p hp h
    exact (density_bound hp).trans ((div_le_iff₀ hp.1).mpr
      (by linarith only [(div_le_iff₀ (hq i)).mp (hR.trans h)]))
  obtain ⟨R,hR,hr⟩ := ((eventually_ge_atTop (1 : ℝ)).and (eventually_all.mpr hlarge)).exists
  have hfar (i : Fin n) : ∀ᶠ A : ℝ in atTop, ∀ p ∈ fitDomain, p.2.1 ≤ R →
      A ≤ |p.1| → density (D i) p ≤ density (D i) q := by
    let B := 3 * R / density (D i) q
    have hB : 0 < B := div_pos (by linarith) (hq i)
    filter_upwards [eventually_ge_atTop (|D i| + sqrt B)] with A hA p hp h h'
    have hsq : sqrt B ≤ |-D i - p.1| := by
      have habs := abs_sub_abs_le_abs_sub p.1 (-D i)
      rw [abs_neg, abs_sub_comm] at habs
      linarith
    have ht := (sq_sqrt hB.le).symm.le.trans (pow_le_pow_left₀ (sqrt_nonneg _) hsq 2)
    rw [sq_abs] at ht
    apply le_of_mul_le_mul_left _ (hB.trans_le ht)
    exact (density_tail_bound hp).trans ((by linarith : 3*p.2.1 ≤ 3*R).trans
      ((div_le_iff₀ (hq i)).mp ht))
  obtain ⟨A,hA,ha⟩ := ((eventually_gt_atTop (0 : ℝ)).and (eventually_all.mpr hfar)).exists
  let K : Set Param := Icc (-A) A ×ˢ (Icc l R ×ˢ Icc (-1) 1)
  have hk : IsCompact K := isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)
  have hqK : q ∈ K :=
    ⟨⟨by simpa [q] using hA.le,hA.le⟩, ⟨hl.2.le,hR⟩, by norm_num, by norm_num⟩
  have hdom : K ⊆ fitDomain := fun _ hp ↦ ⟨hl.1.trans_le hp.2.1.1, hp.2.2⟩
  have hu : UpperSemicontinuousOn (fun p ↦ (fitLikelihood D p : EReal)) K :=
    (product_usc hdom).comp (continuous_const.prodMk continuous_id).continuousOn
      (fun _ hp ↦ ⟨mem_univ _, hp⟩)
  obtain ⟨p,hp,hm⟩ := hu.exists_isMaxOn ⟨q,hqK⟩ hk
  refine ⟨p,hdom hp,?_⟩
  intro y hy
  have hq' := EReal.coe_le_coe_iff.mp (hm hqK)
  rcases le_total y.2.1 l with h | h
  · exact (hs y hy h).trans hq'
  rcases le_total R y.2.1 with h' | h'
  · exact le_trans (Finset.prod_le_prod₀ (fun _ _ ↦ density_nonnegative_on_domain hy)
      (fun i _ ↦ hr i y hy h')) hq'
  rcases le_total A |y.1| with h'' | h''
  · exact le_trans (Finset.prod_le_prod₀ (fun _ _ ↦ density_nonnegative_on_domain hy)
      (fun i _ ↦ ha i y hy h' h'')) hq'
  exact EReal.coe_le_coe_iff.mp (hm ⟨abs_le.mp h'',⟨h,h'⟩,hy.2⟩)

theorem attained (D : Fin n → ℝ) (hn : 1 < n) (hd : Function.Injective D) :
    ∃ p ∈ fitDomain, IsMaxOn (fitLikelihood D) fitDomain p := by
  rcases (show 2 ≤ n from hn).eq_or_lt with he | h
  · subst n
    exact pair_attained D hd
  exact attained_of_two_lt D h hd

/-- For iid atomless distances, the global product admits measurable
maximizers from sample size two at every fixed translation. -/
theorem fits_at_atomless [IsProbabilityMeasure P] {ν : Measure ℝ} [NullSingletonClass ν]
    (e : ℝ) (s : IIDSample P ν) : ∃ M, FitsAt e fitDomain s M := by
  refine fits_of_attainment s Subset.rfl domain_locallyClosed
    ⟨(0,1,0), one_pos, by norm_num, by norm_num⟩ e ?_
  intro n hn
  filter_upwards [Threshold.ae_injective_obs s] with w hw
  apply attained _ hn
  intro i j hij
  exact Fin.ext (hw (sub_left_injective hij))

theorem fits_at [IsProbabilityMeasure P] (ha : 0 < a) (hα : 1 ≤ α) (e : ℝ)
    (s : IIDSample P (distanceLaw a α)) :
    ∃ M, GlobalFitsAt e s M := by
  have : NullSingletonClass (distanceLaw a α) := by
    rw [distance_density_one_le ha hα]
    infer_instance
  exact fits_at_atomless e s

end Asymptotics.Endpoint.GEV.UnitFull

end
