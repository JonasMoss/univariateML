module

public import Asymptotics.Families.GB2EdgeEmpirical
public import Asymptotics.Families.GB2EdgeClip
public import Asymptotics.Families.GB2EdgePopulation
public import Asymptotics.Families.GB2EdgeIdentify
public import Asymptotics.Families.GB2EdgePath

set_option linter.style.header false

/-! # Global consistency at the one-sided GB2 boundary

Any trial that matches the fitted hard exponential likelihood has
rate tending to one and vanishing physical width. The estimates can
move between the two open axes, the interior and the hard law.

## Deviations

The sample is the standardized centered spacing array. No measurable
choice, existence of a maximizer or correct selection of a face is
assumed here. The comparison is with the exact fitted hard likelihood.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Edge
open LogConcaveFit
noncomputable section

variable {E : ℕ → ℝ} {N : ℕ → ℕ} {ρ : ℕ → ℝ}

theorem trial_density {r u k : ℝ} (hr : 0 < r) (hu : 0 ≤ u) (hk : 0 ≤ k)
    (hw : 0 < u + k) (c : ℝ) : Density univ (fun x ↦ trialLog r u k (x-c)) := by
  have hm : (∫ x, exp (trialLog r u k (x-c))) = 1 := by
    rw [integral_sub_right_eq_self (fun z ↦ exp (trialLog r u k z)),
      trialLog_mass hr hu hk hw]
  refine ⟨MeasurableSet.univ, ?_, trialLog_concave hr hu hk hw c, ?_, by simpa using hm⟩
  · unfold trialLog penalty
    split_ifs <;> fun_prop
  · rw [integrableOn_univ]
    by_contra hn
    rw [integral_undef hn] at hm
    norm_num at hm

theorem mean_excess (h : Arrival E) :
    Tendsto (fun n ↦ (∑ i ∈ Finset.range n, excess E n i) / n) atTop (𝓝 1) := by
  have ht := (hardRate_limit h.growth).inv₀ one_ne_zero
  rw [inv_one] at ht
  apply ht.congr'
  filter_upwards [eventually_gt_atTop 1] with n hn
  unfold excess
  rw [hardRate_sum h.strict hn]
  have hn' : (n:ℝ) ≠ 0 := Nat.cast_ne_zero.mpr (by omega)
  field_simp

/-- Near-optimal, normalized log-concave densities must recover the
exponential log density inside its support and lose mass outside it. -/
theorem recover [∀ n, NeZero (N n)] (h : Arrival E) (hN : Tendsto N atTop atTop)
    {g : ℕ → ℝ → ℝ} (hg : ∀ᶠ n in atTop, Density univ (g n))
    (hw : ∀ᶠ n in atTop, logLik E (N n) 1 none ≤
      ∑ i ∈ Finset.range (N n), g n (excess E (N n) i)) :
    (∀ x : ℝ, 0 < x → Tendsto (fun n ↦ g n x) atTop (𝓝 (-x))) ∧
      Tendsto (fun n ↦ g n (-1)) atTop atBot := by
  apply edge_pointwise hg
  apply sample_clip (ks_excess h hN) hg
  intro ε hε
  filter_upwards [hw, ((mean_excess h).comp hN).eventually
    (gt_mem_nhds (show (1:ℝ) < 1+ε by linarith))] with n hn ht
  rw [Fin.sum_univ_eq_sum_range (fun i ↦ g n (excess E (N n) i))]
  apply le_trans _ (div_le_div_of_nonneg_right hn (Nat.cast_nonneg _))
  simp only [logLik, log_one, one_mul, zero_sub, Finset.sum_neg_distrib, neg_div]
  unfold excess at ht
  simp only [Function.comp_apply] at ht
  linarith

private theorem positive_width [∀ n, NeZero (N n)] (h : Arrival E)
    (hN : Tendsto N atTop atTop) (hr : ∀ n, 0 < ρ n) (q : ℕ → Trial)
    (hw : ∀ᶠ n in atTop, logLik E (N n) 1 none ≤ logLik E (N n) (ρ n) (some (q n))) :
    Tendsto (fun n ↦ (ρ n, (q n).w / (N n : ℝ))) atTop (𝓝 (1,0)) := by
  let U n := (q n).w * (q n).u / (N n * ρ n)
  let K n := (q n).w * (q n).k / (N n * ρ n)
  let c n := (q n).w * (q n).b / (N n * ρ n)
  have hn (n : ℕ) : 0 < (N n : ℝ) := Nat.cast_pos.mpr (NeZero.pos _)
  have hu (n : ℕ) : 0 ≤ U n := div_nonneg (mul_nonneg (q n).pos.le (q n).left)
    (mul_pos (hn n) (hr n)).le
  have hk (n : ℕ) : 0 ≤ K n := div_nonneg (mul_nonneg (q n).pos.le (q n).right)
    (mul_pos (hn n) (hr n)).le
  have he (n : ℕ) : U n + K n = (q n).w / (N n * ρ n) := by
    unfold U K
    rw [← add_div,← mul_add,(q n).unit,mul_one]
  have hv (n : ℕ) : 0 < U n + K n := by
    rw [he]; exact div_pos (q n).pos (mul_pos (hn n) (hr n))
  obtain ⟨hp,hm⟩ := recover h hN (Eventually.of_forall fun n ↦
    trial_density (hr n) (hu n) (hk n) (hv n) (c n)) hw
  obtain ⟨tr,tw⟩ := identify_trial (.of_forall hr) (.of_forall hu) (.of_forall hk)
    (.of_forall hv) hp hm
  have tt := tw.mul tr
  rw [zero_mul] at tt
  refine tr.prodMk_nhds (tt.congr fun n ↦ ?_)
  rw [he]; field_simp [(hr n).ne']

private theorem hard_equal (h : Arrival E) {n : ℕ} (hn : 1 < n) {r : ℝ} (hr : 0 < r)
    (hw : logLik E n (hardRate E n) none ≤ logLik E n r none) : r = hardRate E n := by
  have hp := hardRate_pos h.strict n
  have he := fitted_gain E (by omega : 0 < n) hr hp (hardRate_sum h.strict hn) none
  rw [net, sample, zero_sub] at he
  have hl : loss n r (hardRate E n) ≤ 0 := by linarith
  have hz := (sq_nonneg _).antisymm' ((loss_lower n hr hp).trans hl)
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr (by omega)
  have ht := (mul_eq_zero.mp (sq_eq_zero_iff.mp hz)).resolve_left (sqrt_pos.mpr hn').ne'
  have hh := sq_sqrt (div_pos hr hp).le
  rw [sub_eq_zero.mp ht, one_pow] at hh
  exact (div_eq_one_iff_eq hp.ne').mp hh.symm

/-- Consistency requires just the single fitted hard comparator. -/
theorem global_consistency (h : Arrival E) (hr : ∀ n, 0 < ρ n) {p : ℕ → Option Trial}
    (hw : ∀ᶠ n in atTop, logLik E n (hardRate E n) none ≤ logLik E n (ρ n) (p n)) :
    Tendsto ρ atTop (𝓝 1) ∧ Tendsto (fun n ↦ width (p n) / (n : ℝ)) atTop (𝓝 0) := by
  suffices ht : Tendsto (fun n ↦ (ρ n, width (p n) / (n : ℝ))) atTop (𝓝 (1,0)) from
    ⟨ht.fst_nhds,ht.snd_nhds⟩
  apply tendsto_of_subseq_tendsto
  intro φ hφ
  by_cases hh : ∀ᶠ i in atTop, p (φ i) = none
  · refine ⟨id, (((hardRate_limit h.growth).comp hφ).prodMk_nhds
      (tendsto_const_nhds (x := (0:ℝ)))).congr' ?_⟩
    filter_upwards [hh, hφ.eventually hw, hφ.eventually (eventually_gt_atTop 1)] with i hi hc hn
    rw [hi] at hc
    simp [hi,width,hard_equal h hn (hr _) hc]
  obtain ⟨ψ,hψ,ha⟩ := extraction_of_frequently_atTop
    ((not_eventually.mp hh).and_eventually (hφ.eventually (eventually_gt_atTop 1)))
  choose q hq using fun n ↦ Option.ne_none_iff_exists'.mp (ha n).1
  have : ∀ n, NeZero ((φ ∘ ψ) n) := fun n ↦ ⟨(zero_lt_one.trans (ha n).2).ne'⟩
  have hs := hφ.comp hψ.tendsto_atTop
  have hc : ∀ᶠ n in atTop, logLik E (φ (ψ n)) 1 none ≤
      logLik E (φ (ψ n)) (ρ (φ (ψ n))) (some (q n)) := by
    filter_upwards [hs.eventually hw] with n hn
    rw [← hq n]
    exact (hard_best h (ha n).2 one_pos).trans hn
  refine ⟨ψ, (positive_width h hs (fun n ↦ hr (φ (ψ n))) q hc).congr ?_⟩
  intro n
  simp [hq,width]

end
end Asymptotics.GB2Edge
end
