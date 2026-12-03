module

public import Asymptotics.Inference.PoissonPivot

set_option linter.style.header false

public section
open Filter Set Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal

namespace Asymptotics.Endpoint

/-- Inverse shifted distance error relative to the integer-box proxy. -/
private theorem shifted_box_error {j y v : ℝ} (hj : 0 < j)
    (hjv : 2*|v| ≤ j) (hy : j ≤ y) (hy' : y ≤ j+1) :
    |(y+v)⁻¹ - j⁻¹| ≤ 2*(1+|v|)/j^2 := by
  have hp : 0 < y+v := by linarith [(abs_le.mp (le_rfl : |v| ≤ |v|)).1]
  have hden : j^2/2 ≤ (y+v)*j := by nlinarith [(abs_le.mp (le_rfl : |v| ≤ |v|)).1]
  have he : (y+v)⁻¹-j⁻¹ = (j-y-v)/((y+v)*j) := by
    field_simp
    ring
  rw [he, abs_div, abs_of_pos (mul_pos hp hj)]
  have hh : |j-y-v| ≤ 1+|v| := by
    calc
      _ ≤ |j-y|+|v| := abs_sub _ _
      _ ≤ _ := by rw [abs_of_nonpos (by linarith : j-y ≤ 0)]; linarith
  calc
    _ ≤ (1+|v|)/((y+v)*j) := div_le_div_of_nonneg_right hh (by positivity)
    _ ≤ (1+|v|)/(j^2/2) := div_le_div_of_nonneg_left (by positivity) (by positivity) hden
    _ = _ := by ring

/-- The truncated compensated score differs from its centered-count proxy
only by a summable inverse-square count envelope and a deterministic
compensator error. -/
theorem poissonScore_tail_envelope {α : ℝ} (hα : 1 < α) (hα2 : α < 2)
    {M R : ℕ} (hM : 0 < M) (hMR : M ≤ R) {v : ℝ} (hMv : 2*|v| ≤ (M:ℝ)) :
    ∀ᵐ ω ∂poissonLaw α,
      |poissonScore α ω R v - poissonScore α ω M v| ≤
        |centeredCountTail α M R ω| +
          2*(1+|v|)*(∑ j ∈ Finset.Ico M R, ((ω j).1 : ℝ)/(j:ℝ)^2) +
          ∑ j ∈ Finset.Ico M R, (boxMass α j : ℝ)/(j:ℝ)^2 := by
  filter_upwards [poisson_location_support (show 0 < α by linarith)] with ω hw
  let Z (j : ℕ) := (((ω j).1 : ℝ)-(boxMass α j : ℝ))/(j:ℝ)
  let E (j : ℕ) := (∑ i ∈ Finset.range (ω j).1, (location α ω j i+v)⁻¹) -
    ((ω j).1:ℝ)/(j:ℝ)
  let D (j : ℕ) := (boxMass α j : ℝ)/(j:ℝ)-compensatorStep α j
  have hE (j : ℕ) (hj : j ∈ Finset.Ico M R) :
      |E j| ≤ 2*(1+|v|)*(((ω j).1:ℝ)/(j:ℝ)^2) := by
    have hj0 : 0 < (j:ℝ) := Nat.cast_pos.mpr (hM.trans_le (Finset.mem_Ico.mp hj).1)
    have hjs : 2*|v| ≤ (j:ℝ) :=
      hMv.trans (Nat.cast_le.mpr (Finset.mem_Ico.mp hj).1)
    unfold E
    have he : ((ω j).1:ℝ)/(j:ℝ) = ∑ _i ∈ Finset.range (ω j).1, (j:ℝ)⁻¹ := by
      simp [div_eq_mul_inv]
    rw [he,← Finset.sum_sub_distrib]
    calc
      _ ≤ ∑ i ∈ Finset.range (ω j).1, |(location α ω j i+v)⁻¹-(j:ℝ)⁻¹| :=
        Finset.abs_sum_le_sum_abs _ _
      _ ≤ ∑ _i ∈ Finset.range (ω j).1, 2*(1+|v|)/(j:ℝ)^2 :=
        Finset.sum_le_sum fun i _ ↦ shifted_box_error hj0 hjs (hw j i).1.le (hw j i).2.le
      _ = _ := by simp; ring
  have hD (j : ℕ) (hj : j ∈ Finset.Ico M R) :
      |D j| ≤ (boxMass α j:ℝ)/(j:ℝ)^2 := by
    have h := compensatorStep_error hα (hM.trans_le (Finset.mem_Ico.mp hj).1)
    rw [show |D j| = D j from abs_of_nonneg h.1]
    exact h.2
  have he : poissonScore α ω R v - poissonScore α ω M v =
      (α-1)*(centeredCountTail α M R ω + ∑ j ∈ Finset.Ico M R, E j +
        ∑ j ∈ Finset.Ico M R, D j) := by
    unfold poissonScore centeredCountTail E D
    simp_rw [sub_div, Finset.sum_sub_distrib]
    rw [compensatorStep_sum M R hMR]
    simp_rw [Finset.sum_Ico_eq_sub _ hMR]
    field_simp
    ring
  rw [he, abs_mul, abs_of_pos (sub_pos.mpr hα)]
  have h₁ : |∑ j ∈ Finset.Ico M R, E j| ≤
      2*(1+|v|)*(∑ j ∈ Finset.Ico M R, ((ω j).1:ℝ)/(j:ℝ)^2) := by
    rw [Finset.mul_sum]
    exact (Finset.abs_sum_le_sum_abs _ _).trans (Finset.sum_le_sum hE)
  have h₂ : |∑ j ∈ Finset.Ico M R, D j| ≤
      ∑ j ∈ Finset.Ico M R, (boxMass α j:ℝ)/(j:ℝ)^2 :=
    (Finset.abs_sum_le_sum_abs _ _).trans (Finset.sum_le_sum hD)
  calc
    _ ≤ |centeredCountTail α M R ω + ∑ j ∈ Finset.Ico M R, E j +
        ∑ j ∈ Finset.Ico M R, D j| := by
      exact mul_le_of_le_one_left (abs_nonneg _) (by linarith)
    _ ≤ _ := by
      linarith [abs_add_le (centeredCountTail α M R ω + ∑ j ∈ Finset.Ico M R, E j)
        (∑ j ∈ Finset.Ico M R, D j),
        abs_add_le (centeredCountTail α M R ω) (∑ j ∈ Finset.Ico M R, E j)]


/-- Finite-cutoff score error bound, uniform over all larger cutoffs
once the inverse-square mass envelope is small. -/
theorem poissonScore_tail_probability {α : ℝ} (hα : 1 < α) (hα2 : α < 2)
    {M R : ℕ} (hM : 0 < M) (hMR : M ≤ R) {v ε : ℝ}
    (hMv : 2*|v| ≤ (M:ℝ)) (hε : 0 < ε)
    (hsmall : (∑ j ∈ Finset.Ico M R, (boxMass α j:ℝ)/(j:ℝ)^2) < ε/3) :
    (poissonLaw α).real {ω | ε ≤ |poissonScore α ω R v-poissonScore α ω M v|}
      ≤ (∑ j ∈ Finset.Ico M R, (boxMass α j:ℝ)/(j:ℝ)^2) *
        (9/ε^2 + 6*(1+|v|)/ε) := by
  let μ := poissonLaw α
  let := poissonLaw_probability α
  let V := ∑ j ∈ Finset.Ico M R, (boxMass α j:ℝ)/(j:ℝ)^2
  let W (ω : PoissonSpace) := ∑ j ∈ Finset.Ico M R, ((ω j).1:ℝ)/(j:ℝ)^2
  let Z := centeredCountTail α M R
  let c := ε/(6*(1+|v|))
  have hc : 0 < c := by dsimp [c]; positivity
  have hV : 0 ≤ V := Finset.sum_nonneg fun j hj ↦ by positivity
  have hW : Integrable W μ := by
    apply integrable_finsetSum
    intro j hj
    apply Integrable.div_const
    exact ((poisson_count_law α j).memLp_fun_comp
      (poisson_count_moments (boxMass α j)).1).integrable one_le_two
  have hWE : ∫ ω, W ω ∂μ = V := by
    unfold W V
    rw [integral_finsetSum]
    · apply Finset.sum_congr rfl
      intro j _
      rw [integral_div, ← (poisson_count_moments (boxMass α j)).2.1]
      congr 1
      exact (poisson_count_law α j).integral_comp (by fun_prop)
    · intro j _
      exact (((poisson_count_law α j).memLp_fun_comp
        (poisson_count_moments (boxMass α j)).1).integrable one_le_two).div_const _
  have hZ := centeredCountTail_moments α M R
  have hZprob := meas_ge_le_variance_div_sq hZ.1 (show 0 < ε/3 by positivity)
  rw [hZ.2.1,hZ.2.2] at hZprob
  simp only [sub_zero] at hZprob
  have hZreal : μ.real {ω | ε/3 ≤ |Z ω|} ≤ V/(ε/3)^2 := by
    apply le_trans (ENNReal.toReal_mono ENNReal.ofReal_ne_top hZprob)
    rw [ENNReal.toReal_ofReal (by positivity)]
  have hWprob := mul_meas_ge_le_integral_of_nonneg
    (ae_of_all μ (fun ω ↦ show 0 ≤ W ω from Finset.sum_nonneg fun _ _ ↦ by positivity)) hW c
  rw [hWE] at hWprob
  have hWreal : μ.real {ω | c ≤ W ω} ≤ V/c := by
    apply (le_div_iff₀ hc).mpr
    linarith [hWprob]
  have hsub : {ω | ε ≤ |poissonScore α ω R v-poissonScore α ω M v|} ≤ᵐ[μ]
      {ω | ε/3 ≤ |Z ω|} ∪ {ω | c ≤ W ω} := by
    filter_upwards [poissonScore_tail_envelope hα hα2 hM hMR hMv] with ω hw
    intro hs
    by_contra! hn
    have hn1 : |Z ω| < ε/3 := lt_of_not_ge (fun h ↦ hn (Or.inl h))
    have hn2 : W ω < c := lt_of_not_ge (fun h ↦ hn (Or.inr h))
    have hh : 2*(1+|v|)* W ω < ε/3 := by
      have h := mul_lt_mul_of_pos_left hn2 (show 0 < 2*(1+|v|) by positivity)
      have he : 2*(1+|v|)*c = ε/3 := by
        unfold c
        field_simp
        <;> ring
      rwa [he] at h
    change ε ≤ |poissonScore α ω R v-poissonScore α ω M v| at hs
    change |poissonScore α ω R v-poissonScore α ω M v| ≤ |Z ω|+2*(1+|v|)*W ω+V at hw
    change V < ε/3 at hsmall
    linarith
  calc
    _ ≤ μ.real ({ω | ε/3 ≤ |Z ω|} ∪ {ω | c ≤ W ω}) :=
      ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono_ae hsub)
    _ ≤ _ + _ := measureReal_union_le _ _
    _ ≤ _ := add_le_add hZreal hWreal
    _ = _ := by
      unfold c
      field_simp
      ring


/-- Uniform in shape approximation of the infinite score by sufficiently
large finite windows, on every shape range with upper endpoint below two. -/
theorem poissonScore_uniform_cutoff_on {b : ℝ} (hb : b < 2) (K : ℝ) (hK0 : 0 ≤ K)
    {ε η : ℝ} (hε : 0 < ε) (hη : 0 < η) (M₀ : ℕ) :
    ∃ M : ℕ, M₀ ≤ M ∧ K ≤ (M:ℝ) ∧
      ∀ {α : ℝ}, 1 < α → α ≤ b → ∀ v : ℝ, |v| ≤ K →
        (poissonLaw α).real {ω | ε ≤ |poissonScoreLimit α ω v-poissonScore α ω M v|} < η := by
  let C := 9/(ε/2)^2 + 6*(1+K)/(ε/2)
  have hC : 0 < C := by dsimp [C]; positivity
  let δ := min (ε/12) (η/(4*C))
  have hδ : 0 < δ := lt_min (by positivity) (by positivity)
  obtain ⟨N,hN,hsmall⟩ := centeredCountTail_uniform_small hb hδ
  obtain ⟨J,hJ⟩ := exists_nat_gt (2*K)
  let M := max (max M₀ N) J
  have hNM : N ≤ M := (le_max_right M₀ N).trans (le_max_left _ _)
  have hM : 0 < M := hN.trans_le hNM
  have hMK : 2*K ≤ (M:ℝ) := hJ.le.trans (Nat.cast_le.mpr (le_max_right _ _))
  refine ⟨M,(le_max_left M₀ N).trans (le_max_left _ _),by linarith,?_⟩
  intro α hα hab v hvK
  have hMv : 2*|v| ≤ (M:ℝ) := (by linarith : 2*|v| ≤ 2*K).trans hMK
  let μ := poissonLaw α
  let := poissonLaw_probability α
  have hα2 := hab.trans_lt hb
  have hV {R : ℕ} (hR : M ≤ R) :
      (∑ j ∈ Finset.Ico M R, (boxMass α j:ℝ)/(j:ℝ)^2) < δ := by
    have h := hsmall hα hab R (hNM.trans hR)
    rw [(centeredCountTail_moments α N R).2.2] at h
    apply lt_of_le_of_lt _ h
    apply Finset.sum_le_sum_of_subset_of_nonneg
    · intro j hj
      exact Finset.mem_Ico.mpr ⟨hNM.trans (Finset.mem_Ico.mp hj).1,(Finset.mem_Ico.mp hj).2⟩
    · intro j _ _
      positivity
  have hbound {R : ℕ} (hR : M ≤ R) :
      μ.real {ω | ε/2 ≤ |poissonScore α ω R v-poissonScore α ω M v|} ≤ η/4 := by
    have hv := hV hR
    have hsmall' : (∑ j ∈ Finset.Ico M R, (boxMass α j:ℝ)/(j:ℝ)^2) < (ε/2)/3 :=
      hv.trans_le ((min_le_left _ _).trans (by linarith))
    have h := poissonScore_tail_probability hα hα2 hM hR hMv (show 0 < ε/2 by positivity) hsmall'
    refine h.trans (le_trans (b := (∑ j ∈ Finset.Ico M R, (boxMass α j:ℝ)/(j:ℝ)^2) * C) ?_ ?_)
    · apply mul_le_mul_of_nonneg_left _ (Finset.sum_nonneg fun j hj ↦ by positivity)
      dsimp [C]
      gcongr
    change (∑ j ∈ Finset.Ico M R, (boxMass α j:ℝ)/(j:ℝ)^2) * C ≤ η/4
    have hh := mul_le_mul_of_nonneg_right (hv.le.trans (min_le_right _ _)) hC.le
    have he : η/(4*C)*C = η/4 := by field_simp
    exact hh.trans_eq he
  have ht : TendstoInMeasure μ (fun q ω ↦ poissonScore α ω (2^q) v) atTop
      (fun ω ↦ poissonScoreLimit α ω v) := by
    apply tendstoInMeasure_of_tendsto_ae
      (fun q ↦ (measurable_poissonScore α (2^q) v).aestronglyMeasurable)
    filter_upwards [poisson_path_limit hα hα2] with ω hw
    exact hw.2.2.2 v
  have ht' := (tendstoInMeasure_iff_norm.mp ht) (ε/2) (by positivity)
  have ht'' : Tendsto (fun q : ℕ ↦ μ.real
      {ω | ε/2 ≤ |poissonScore α ω (2^q) v-poissonScoreLimit α ω v|}) atTop (𝓝 0) := by
    simpa [Measure.real,Real.norm_eq_abs,Function.comp_def] using
      (ENNReal.continuousAt_toReal (by simp : (0:ℝ≥0∞) ≠ ⊤)).tendsto.comp ht'
  have hp : Tendsto (fun q : ℕ ↦ (2^q:ℕ)) atTop atTop :=
    tendsto_pow_atTop_atTop_of_one_lt (by norm_num)
  obtain ⟨q,hq,hq'⟩ := ((ht''.eventually (Iio_mem_nhds (show 0 < η/2 by positivity))).and
    (hp.eventually (eventually_ge_atTop M))).exists
  have hsub : {ω | ε ≤ |poissonScoreLimit α ω v-poissonScore α ω M v|} ⊆
      {ω | ε/2 ≤ |poissonScore α ω (2^q) v-poissonScoreLimit α ω v|} ∪
      {ω | ε/2 ≤ |poissonScore α ω (2^q) v-poissonScore α ω M v|} := by
    intro ω hw
    by_contra! h
    have h1 : |poissonScore α ω (2^q) v-poissonScoreLimit α ω v| < ε/2 :=
      lt_of_not_ge (fun hh ↦ h (Or.inl hh))
    have h2 : |poissonScore α ω (2^q) v-poissonScore α ω M v| < ε/2 :=
      lt_of_not_ge (fun hh ↦ h (Or.inr hh))
    have ha := abs_sub_le (poissonScoreLimit α ω v) (poissonScore α ω (2^q) v)
      (poissonScore α ω M v)
    rw [abs_sub_comm (poissonScore α ω (2^q) v) (poissonScoreLimit α ω v)] at h1
    change ε ≤ |poissonScoreLimit α ω v-poissonScore α ω M v| at hw
    linarith
  refine (measureReal_mono hsub).trans_lt ((measureReal_union_le _ _).trans_lt ?_)
  linarith [hbound hq',hq]


theorem poissonScore_uniform_cutoff {b : ℝ} (hb : b < 2) (v : ℝ)
    {ε η : ℝ} (hε : 0 < ε) (hη : 0 < η) (M₀ : ℕ) :
    ∃ M : ℕ, M₀ ≤ M ∧ |v| ≤ (M:ℝ) ∧
      ∀ {α : ℝ}, 1 < α → α ≤ b →
        (poissonLaw α).real {ω | ε ≤ |poissonScoreLimit α ω v-poissonScore α ω M v|} < η := by
  obtain ⟨M,hM,hv,h⟩ := poissonScore_uniform_cutoff_on hb |v| (abs_nonneg _) hε hη M₀
  exact ⟨M,hM,hv,fun hα hab ↦ h hα hab v le_rfl⟩

end Asymptotics.Endpoint
end
