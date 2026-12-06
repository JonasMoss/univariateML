module

public import Asymptotics.Families.CuspCriticalRateTools

set_option linter.style.header false
public section
open Real MeasureTheory Set Filter Topology ProbabilityTheory Metric
open scoped ENNReal NNReal

namespace Asymptotics.RateupAnisotropicPeeling

variable {Ω X T : Type*} [MeasurableSpace Ω] [MeasurableSpace X] [MeasurableSpace T]
    {P : Measure Ω} {ν : Measure X}

/-- Peeling in a nonnegative gauge on an arbitrary parameter set.
For a cusp with two width nuisances use a gauge consisting of the
fast translation gauge plus squared width errors. Unlike scalar
peeling the radius here is a likelihood-drift level, not a coordinate
distance and need not come from an invertible scalar map. The tail
and drift bounds must be proved for the actual family. -/
theorem gauge_rate_of_shell_tail {c B δ : ℝ} (hc : 0<c) (hB : 0≤B) (hδ : 0<δ)
    (sample : IIDSample P ν) (ℓ : X → T → ℝ) (m : EstimatorSequence Ω T)
    (θ : T) (g : T → ℝ) (D : Set T) (hθ : θ ∈ D)
    (hnear : Tendsto (fun n ↦ P {w | δ ≤ g (m.estimate n w)}) atTop (𝓝 0))
    (hfit : MaximizesInProbability sample ℓ D m)
    (hdrift : ∀ t ∈ D, g t ≤ δ →
      (∫ x, ℓ x t-ℓ x θ ∂ν) ≤ -c*g t)
    (htail : ∀ r>0, r≤δ → ∀ n : ℕ, ∀ a>0,
      P {w | ∃ t ∈ D, g t≤r ∧
        a ≤ ∑ i ∈ Finset.range n, (ℓ (sample.obs i w) t-ℓ (sample.obs i w) θ -
          ∫ x, ℓ x t-ℓ x θ ∂ν)} ≤ ENNReal.ofReal (B*(n:ℝ)*r/a^2)) :
    ∀ η : ℝ≥0∞, 0<η → ∃ M>0, ∀ᶠ n : ℕ in atTop,
      P {w | M < (n:ℝ)*g (m.estimate n w)} < η := by
  intro η hη
  obtain ⟨ζ,hζ,hζη⟩ : ∃ ζ : ℝ, 0<ζ ∧ ENNReal.ofReal ζ*4 < η := by
    have ht : Tendsto (fun t : ℝ ↦ ENNReal.ofReal t*4) (𝓝[>] 0) (𝓝 0) := by
      have h : Tendsto ENNReal.ofReal (𝓝[>] (0:ℝ)) (𝓝 (ENNReal.ofReal 0)) := (ENNReal.continuous_ofReal.continuousAt (x:=0)).tendsto.mono_left
        nhdsWithin_le_nhds
      simpa [Function.comp_def] using (ENNReal.continuous_mul_const (by norm_num : (4:ℝ≥0∞) ≠ ∞)).continuousAt.tendsto.comp h
    have he := ht.eventually (Iio_mem_nhds hη)
    have hpos : ∀ᶠ t : ℝ in 𝓝[>] 0, 0<t := self_mem_nhdsWithin
    obtain ⟨t,ht,hp⟩ := (he.and hpos).exists
    exact ⟨t,hp,ht⟩
  let M := max 1 (2*B/(c^2*ζ))
  have hM : 0<M := zero_lt_one.trans_le (le_max_left _ _)
  have hM' : 2*B/(c^2*M) ≤ ζ := by
    apply (div_le_iff₀ (by positivity)).mpr
    have h := (div_le_iff₀ (show 0<c^2*ζ by positivity)).mp (le_max_right (1:ℝ) (2*B/(c^2*ζ)))
    dsimp [M] at *
    nlinarith only [h]
  have hcons' := hnear.eventually (Iio_mem_nhds (show 0<ENNReal.ofReal ζ by positivity))
  have hfit' := hfit.eventually (Iio_mem_nhds (show 0<ENNReal.ofReal ζ by positivity))
  refine ⟨M,hM,?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ),hcons',hfit'] with n hn hcn hfn
  have hn0 : 0<(n:ℝ) := by exact_mod_cast hn
  let r (j : ℕ) := min δ (M*2^(j+1)/(n:ℝ))
  let a (j : ℕ) := c*M*2^j
  have hr (j : ℕ) : 0<r j := lt_min hδ (by positivity)
  have ha (j : ℕ) : 0<a j := by dsimp [a]; positivity
  let Bad (j : ℕ) : Set Ω := {w | ∃ t ∈ D, g t≤r j ∧ a j ≤
    ∑ i ∈ Finset.range n, (ℓ (sample.obs i w) t-ℓ (sample.obs i w) θ -
      ∫ x,ℓ x t-ℓ x θ ∂ν)}
  have hBad (j : ℕ) : P (Bad j) ≤ ENNReal.ofReal ζ * (2⁻¹:ℝ≥0∞)^j := by
    have hh := htail (r j) (hr j) (min_le_left _ _) n (a j) (ha j)
    change P (Bad j) ≤ _ at hh
    have hrad := min_le_right δ (M*2^(j+1)/(n:ℝ))
    have hh2 : ENNReal.ofReal (B*(n:ℝ)*r j/(a j)^2) ≤
        ENNReal.ofReal (B*(n:ℝ)*(M*2^(j+1)/(n:ℝ))/(a j)^2) := by
      apply ENNReal.ofReal_le_ofReal
      exact div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left hrad (by positivity)) (sq_nonneg _)
    have hh := hh.trans hh2
    have he : B*(n:ℝ)*(M*2^(j+1)/(n:ℝ))/(a j)^2 =
        (2*B/(c^2*M))*(2⁻¹:ℝ)^j := by
      dsimp [a]
      rw [pow_succ,inv_pow]
      field_simp [hn0.ne',hc.ne',hM.ne']
      <;> ring
    rw [he] at hh
    refine hh.trans ?_
    have hh' : 0≤2*B/(c^2*M) := by positivity
    apply (ENNReal.ofReal_le_ofReal (mul_le_mul_of_nonneg_right hM' (by positivity : 0≤(2⁻¹:ℝ)^j))).trans
    rw [ENNReal.ofReal_mul hζ.le,ENNReal.ofReal_pow (by norm_num : 0≤(2⁻¹:ℝ))]
    rw [show ENNReal.ofReal ((2:ℝ)⁻¹) = (2:ℝ≥0∞)⁻¹ by rw [ENNReal.ofReal_inv_of_pos (by norm_num),ENNReal.ofReal_ofNat]]
  have hunion : P (⋃ j, Bad j) ≤ ENNReal.ofReal ζ*2 := calc
    _ ≤ ∑' j, P (Bad j) := measure_iUnion_le _
    _ ≤ ∑' j, ENNReal.ofReal ζ*(2⁻¹:ℝ≥0∞)^j := tsum_le_tsum hBad
    _ = _ := by rw [ENNReal.tsum_mul_left,ENNReal.tsum_geometric_two]
  let BadC := {w | δ≤g (m.estimate n w)}
  let BadF := {w | ¬ (m.estimate n w ∈ D ∧
    IsMaxOn (sampleLogLikelihood sample ℓ n w) D (m.estimate n w))}
  have hsub : {w | M<(n:ℝ)*g (m.estimate n w)} ⊆
      BadC ∪ BadF ∪ ⋃ j,Bad j := by
    intro w hw
    by_contra hh
    have hC : g (m.estimate n w)<δ := by
      have h : w∉BadC := fun h ↦ hh (Or.inl (Or.inl h))
      exact not_le.mp h
    have hF : w∉BadF := fun h ↦ hh (Or.inl (Or.inr h))
    have hmax : m.estimate n w ∈ D ∧ IsMaxOn (sampleLogLikelihood sample ℓ n w) D (m.estimate n w) :=
      not_not.mp hF
    let t := m.estimate n w
    have hhw : M<(n:ℝ)*g t := hw
    obtain ⟨j,hj,hj'⟩ := exists_nat_pow_near (show 1≤(n:ℝ)*g t/M from
      (le_div_iff₀ hM).mpr (by linarith)) (by norm_num : (1:ℝ)<2)
    have hlo : M*2^j≤(n:ℝ)*g t := by
      have h := (le_div_iff₀ hM).mp hj
      linarith only [h]
    have hhi : (n:ℝ)*g t≤M*2^(j+1) := by
      have h := (div_lt_iff₀ hM).mp hj'
      linarith only [h]
    have htr : g t≤r j := le_min hC.le
      ((le_div_iff₀ hn0).mpr (by linarith only [hhi]))
    have hcmp := hmax.2 hθ
    change sampleLogLikelihood sample ℓ n w θ ≤ sampleLogLikelihood sample ℓ n w t at hcmp
    have hmean := hdrift t hmax.1 hC.le
    have hsum : a j ≤ ∑ i ∈ Finset.range n, (ℓ (sample.obs i w) t-ℓ (sample.obs i w) θ -
        ∫ x, ℓ x t-ℓ x θ ∂ν) := by
      simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
      unfold sampleLogLikelihood at hcmp
      have h1 := mul_le_mul_of_nonneg_left hmean hn0.le
      have h2 := mul_le_mul_of_nonneg_left hlo hc.le
      dsimp [a]
      nlinarith only [hcmp,h1,h2]
    exact hh (Or.inr (mem_iUnion.mpr ⟨j,t,hmax.1,htr,hsum⟩))
  calc
    _ ≤ P (BadC ∪ BadF ∪ ⋃ j,Bad j) := measure_mono hsub
    _ ≤ P (BadC ∪ BadF)+P (⋃ j,Bad j) := measure_union_le _ _
    _ ≤ (P BadC+P BadF)+ENNReal.ofReal ζ*2 := add_le_add (measure_union_le _ _) hunion
    _ ≤ (ENNReal.ofReal ζ+ENNReal.ofReal ζ)+ENNReal.ofReal ζ*2 :=
      add_le_add (add_le_add hcn.le hfn.le) le_rfl
    _ = ENNReal.ofReal ζ*4 := by ring
    _ < η := hζη


end Asymptotics.RateupAnisotropicPeeling
end
