module

public import UnivariateML.Family.LocScaleEMG

-- The repository license applies to this downstream module.
set_option linter.style.header false

/-! EMG attainment comparisons and the corresponding failure branches. -/

@[expose] public section

namespace UnivariateML.J4EMG

open Set Filter Real
open scoped Topology

open LocScaleEMG SkewLSEMG SkewLSGaussian

/-- Atlas emg / lambda / criterion. Reaching the full
moving exponential height suffices, including equality. -/
theorem held_lambda {n : ℕ} (x : Fin n → ℝ) {i : Fin n}
    (hi : ∀ j, x i ≤ x j) {rate : ℝ} (hr : 0 < rate) :
    ((∃ p ∈ (univ ×ˢ Ioi (0 : ℝ)),
      IsMaxOn (fun p : ℝ × ℝ ↦ ∏ j, density rate p.1 p.2 (x j)) (univ ×ˢ Ioi 0) p) ↔
      ∃ μ s : ℝ, 0 < s ∧ (∏ j, rate*exp (-rate*(x j-x i))) ≤
        ∏ j, density rate μ s (x j)) ∧
    Tendsto (fun t : ℝ ↦ ∏ j, density rate (x i-t⁻¹) ((t⁻¹)^2) (x j)) atTop
      (𝓝 (∏ j, rate*exp (-rate*(x j-x i)))) :=
  ⟨held_rate_criterion x hi hr, moving_exponential_face x hi rate⟩

/-- Atlas emg / lambda+mu / criterion. The matched face is
reachable and an equal finite likelihood suffices for attainment. -/
theorem held_lambda_mu {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {rate μ : ℝ} (hr : 0 < rate) :
    ((∃ σ ∈ Ioi (0 : ℝ), IsMaxOn (fun s ↦ ∏ i, density rate μ s (x i)) (Ioi 0) σ) ↔
      ∃ σ > 0, exponentialTrace x rate μ ≤ ∏ i, density rate μ σ (x i)) ∧
    (Tendsto (fun s ↦ ∏ j, density rate μ s (x j)) (𝓝[>] 0) (𝓝 (exponentialTrace x rate μ)) ∧
      Tendsto (fun s ↦ ∏ j, density rate μ s (x j)) atTop (𝓝 0)) :=
  ⟨held_rate_location_criterion hn x hr, held_rate_location_scale_ends hn x hr⟩

/-- Atlas emg / mu+sigma / criterion. The matched face is
reachable and an equal finite likelihood suffices for attainment. -/
theorem held_mu_sigma {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {μ σ : ℝ} (hσ : 0 < σ) :
    ((∃ rate ∈ Ioi (0 : ℝ), IsMaxOn (fun r ↦ ∏ i, density r μ σ (x i)) (Ioi 0) rate) ↔
      ∃ rate > 0, (∏ i, φ ((x i-μ)/σ)/σ) ≤ ∏ i, density rate μ σ (x i)) ∧
    (Tendsto (fun rate ↦ ∏ j, density rate μ σ (x j)) (𝓝[>] 0) (𝓝 0) ∧
      Tendsto (fun rate ↦ ∏ j, density rate μ σ (x j)) atTop (𝓝 (normalTrace x μ σ))) :=
  ⟨held_location_scale_criterion hn x hσ, held_location_scale_rate_ends hn x hσ⟩

/-- Atlas emg / mu / criterion. The RMS normal and compatible
exponential heights govern attainment outside zero-residual collapse. -/
theorem held_mu {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) :
    let S := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
    let L := fun p : ℝ × ℝ ↦ ∏ j, density p.1 μ p.2 (x j)
    let N := normalTrace x μ (Normal.sd x μ)
    let E := if ∀ j, μ ≤ x j then
      exponentialTrace x (Exponential.rate (fun j ↦ x j - μ)) μ else 0
    ((∃ p ∈ S, IsMaxOn L S p) ↔ (∃ i, x i ≠ μ) ∧ ∃ p ∈ S, max N E ≤ L p) ∧
    ((∀ i, x i = μ) → ¬ BddAbove (L '' S)) :=
  ⟨held_location_rms_criterion hn x μ, held_location_zero_residual_collapse hn x⟩

/-- Atlas emg / sigma / failure. Only the infinite-rate
normal height can prevent attainment, and it strictly wins on constants. -/
theorem held_sigma {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {σ : ℝ} (hσ : 0 < σ) :
    let S := (univ : Set ℝ) ×ˢ Ioi (0 : ℝ)
    let L := fun p : ℝ × ℝ ↦ ∏ j, density p.2 p.1 σ (x j)
    let B := normalTrace x (Normal.mean x) σ
    ((¬ ∃ p ∈ S, IsMaxOn L S p) ↔ (∀ p ∈ S, L p < B) ∧ IsLUB (L '' S) B) ∧
    Tendsto (fun r ↦ L (Normal.mean x, r)) atTop (𝓝 B) ∧
    (∀ m, (∀ i, x i = m) → (∀ p ∈ S, L p < B) ∧ IsLUB (L '' S) B) := by
  intro S L B
  have h := held_scale_nonattainment hn x hσ
  have ht := (held_location_scale_rate_ends hn x (μ := Normal.mean x) hσ).2
  refine ⟨h, ht, ?_⟩
  intro m hm
  have hx : x = fun _ ↦ m := funext hm
  have hmean : Normal.mean x = m := by
    rw [hx]
    have hn' : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
    simp [Normal.mean, nsmul_eq_mul, hn']
  have hs (p : ℝ × ℝ) (hp : p ∈ S) : L p < B := by
    change (∏ j, density p.2 p.1 σ (x j)) < normalTrace x (Normal.mean x) σ
    rw [hmean, hx]
    exact held_scale_constant_strict hn m hσ _ _ hp.2
  apply h.mp
  rintro ⟨p, hp, hmax⟩
  have hb : B ≤ L p := le_of_tendsto ht <|
    (eventually_gt_atTop (0 : ℝ)).mono fun r hr ↦
      hmax (show (Normal.mean x, r) ∈ S from ⟨mem_univ _, hr⟩)
  exact (hs p hp).not_ge hb

private theorem density_location_left {rate σ : ℝ} (hr : 0 < rate) (x : ℝ) :
    Tendsto (fun μ ↦ density rate μ σ x) atBot (𝓝 0) := by
  let pref (μ : ℝ) := rate * exp ((rate*σ)^2/2 - rate*(x-μ))
  have he : Tendsto (fun μ : ℝ ↦ (rate*σ)^2/2 - rate*(x-μ)) atBot atBot := by
    convert tendsto_atBot_add_const_right atBot
      ((rate*σ)^2/2 - rate*x) (tendsto_id.const_mul_atBot hr) using 1
    ext μ
    simp only [id_eq]
    ring
  have ht : Tendsto pref atBot (𝓝 0) := by
    simpa [pref, Function.comp_def] using (tendsto_exp_atBot.comp he).const_mul rate
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds ht
  · intro μ
    exact (mul_pos (mul_pos hr (exp_pos _)) (cdf_pos _)).le
  · intro μ
    unfold density pref
    exact mul_le_of_le_one_right (mul_nonneg hr.le (exp_pos _).le) (cdf_lt_one _).le

private theorem density_location_right {rate σ : ℝ} (hσ : 0 < σ) (x : ℝ) :
    Tendsto (fun μ ↦ density rate μ σ x) atTop (𝓝 0) := by
  let z (μ : ℝ) := (x-μ)/σ
  let y (μ : ℝ) := rate*σ - z μ
  have hy : Tendsto y atTop atTop := by
    convert tendsto_atTop_add_const_right atTop (rate*σ-x/σ)
      (tendsto_id.const_mul_atTop (inv_pos.mpr hσ)) using 1
    ext μ
    dsimp [y, z]
    ring
  have hφ : Tendsto (fun μ ↦ exp (-(z μ)^2/2)) atTop (𝓝 0) := by
    have hnegz : Tendsto (fun μ ↦ -z μ) atTop atTop := by
      convert tendsto_atTop_add_const_left atTop (-(rate*σ)) hy using 1
      ext μ
      dsimp [y]
      ring
    have hz2 := (hnegz.atTop_pow₀ (show (2 : ℕ) ≠ 0 by decide)).atTop_mul_const
      (show (0 : ℝ) < 1/2 by norm_num)
    simpa [Function.comp_def, div_eq_mul_inv] using tendsto_exp_neg_atTop_nhds_zero.comp hz2
  have hfrac : Tendsto (fun μ ↦ rate / y μ) atTop (𝓝 0) := by
    simpa [div_eq_mul_inv, Function.comp_def] using (tendsto_inv_atTop_zero.comp hy).const_mul rate
  have ht := ((mills.comp hy).mul hfrac).mul hφ
  simp only [mul_zero] at ht
  refine ht.congr' ?_
  filter_upwards [hy.eventually (eventually_gt_atTop (0 : ℝ))] with μ hμ
  change (y μ * exp ((y μ)^2/2) * Φ (-y μ)) * (rate / y μ) *
    exp (-(z μ)^2/2) = density rate μ σ x
  have hz : z μ * σ = x - μ := div_mul_cancel₀ _ hσ.ne'
  have harg : -y μ = (x-μ)/σ - rate*σ := by dsimp [y, z]; ring
  have hexp : (y μ)^2/2 + (-(z μ)^2/2) = (rate*σ)^2/2-rate*(x-μ) := by
    rw [← hz]
    dsimp [y]
    ring
  calc
    _ = rate * (exp ((y μ)^2/2) * exp (-(z μ)^2/2)) * Φ (-y μ) := by
      field_simp [ne_of_gt hμ]
    _ = _ := by rw [← exp_add, hexp, harg]; rfl

/-- Atlas emg / lambda+sigma / failure. Both
infinite-location ends have zero likelihood, and the finite location is unique. -/
theorem held_lambda_sigma {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {rate σ : ℝ} (hr : 0 < rate) (hσ : 0 < σ) :
    (∃! μ, IsMaxOn (locationLogLik x rate σ) univ μ) ∧
    Tendsto (fun μ ↦ ∏ i, density rate μ σ (x i)) atBot (𝓝 0) ∧
    Tendsto (fun μ ↦ ∏ i, density rate μ σ (x i)) atTop (𝓝 0) := by
  refine ⟨held_rate_scale hn x hr hσ, ?_, ?_⟩
  · simpa [zero_pow hn.ne'] using
      tendsto_finsetProd Finset.univ (fun i _ ↦ density_location_left (σ := σ) hr (x i))
  · simpa [zero_pow hn.ne'] using
      tendsto_finsetProd Finset.univ (fun i _ ↦ density_location_right (rate := rate) hσ (x i))

end UnivariateML.J4EMG
end
