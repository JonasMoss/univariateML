module

public import Asymptotics.Families.CuspChaining
public import Asymptotics.Basic.Limit
import Mathlib.Analysis.SpecialFunctions.Log.NegMulLog
import Mathlib.Topology.Order.IntermediateValue
import Mathlib.Analysis.Calculus.Deriv.MeanValue

set_option linter.style.header false
public section
open Real MeasureTheory Set Filter Topology ProbabilityTheory Metric
open scoped ENNReal NNReal

namespace Asymptotics.Chaining
variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    {P : Measure Ω} {ν : Measure X}

/-- Peeling for any continuous, increasing local contrast scale, including
the logarithmically corrected critical cusp scale. -/
theorem monotone_rate_of_shell_tail {c B δ θ : ℝ} (hc : 0<c) (φ : ℝ→ℝ)
    (hφ0 : φ 0=0) (hφc : ContinuousOn φ (Icc 0 δ)) (hφm : StrictMonoOn φ (Icc 0 δ))
    (hB : 0≤B) (hδ : 0<δ) (sample : IIDSample P ν) (ℓ : X → ℝ → ℝ)
    (m : EstimatorSequence Ω ℝ) (hcons : Consistent P m.estimate θ)
    (hfit : MaximizesInProbability sample ℓ univ m)
    (hdrift : ∀ t, |t-θ|≤δ →
      (∫ x, ℓ x t-ℓ x θ ∂ν) ≤ -c*φ |t-θ|)
    (htail : ∀ r>0, r≤δ → ∀ n : ℕ, ∀ a>0,
      P {w | ∃ t : ℝ, |t-θ|≤r ∧
        a ≤ ∑ i ∈ Finset.range n, (ℓ (sample.obs i w) t-ℓ (sample.obs i w) θ -
          ∫ x, ℓ x t-ℓ x θ ∂ν)} ≤ ENNReal.ofReal (B*(n:ℝ)*φ r/a^2)) :
    ∀ η : ℝ≥0∞, 0<η → ∃ M>0, ∀ᶠ n : ℕ in atTop,
      P {w | M < (n:ℝ)*φ |m.estimate n w-θ|} < η := by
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
  have hcons' := (tendstoInMeasure_iff_dist.mp hcons δ hδ).eventually
    (Iio_mem_nhds (show 0<ENNReal.ofReal ζ by positivity))
  have hfit' := hfit.eventually (Iio_mem_nhds (show 0<ENNReal.ofReal ζ by positivity))
  refine ⟨M,hM,?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ),hcons',hfit'] with n hn hcn hfn
  have hn0 : 0<(n:ℝ) := by exact_mod_cast hn
  have hφδ : 0<φ δ := by
    rw [← hφ0]
    exact hφm ⟨le_rfl,hδ.le⟩ ⟨hδ.le,le_rfl⟩ hδ
  have hex (j : ℕ) : ∃ r∈Icc 0 δ, φ r=min (φ δ) (M*2^(j+1)/(n:ℝ)) := by
    apply intermediate_value_Icc hδ.le hφc
    rw [hφ0]
    exact ⟨le_min hφδ.le (by positivity),min_le_left _ _⟩
  choose r hrI hrpow using hex
  let a (j : ℕ) := c*M*2^j
  have hr (j : ℕ) : 0<r j := by
    by_contra! h
    have h0 : r j=0 := le_antisymm h (hrI j).1
    have hh := hrpow j
    rw [h0,hφ0] at hh
    have hmin : 0<min (φ δ) (M*2^(j+1)/(n:ℝ)) := lt_min hφδ (by positivity)
    linarith
  have ha (j : ℕ) : 0<a j := by dsimp [a]; positivity
  let Bad (j : ℕ) : Set Ω := {w | ∃ t : ℝ, |t-θ|≤r j ∧ a j ≤
    ∑ i ∈ Finset.range n, (ℓ (sample.obs i w) t-ℓ (sample.obs i w) θ -
      ∫ x,ℓ x t-ℓ x θ ∂ν)}
  have hBad (j : ℕ) : P (Bad j) ≤ ENNReal.ofReal ζ * (2⁻¹:ℝ≥0∞)^j := by
    have hh := htail (r j) (hr j) (hrI j).2 n (a j) (ha j)
    change P (Bad j) ≤ _ at hh
    have hrad := (hrpow j).le.trans (min_le_right _ _)
    have hh2 : ENNReal.ofReal (B*(n:ℝ)*φ (r j)/(a j)^2) ≤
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
  let BadC := {w | δ≤dist (m.estimate n w) θ}
  let BadF := {w | ¬ (m.estimate n w ∈ (univ:Set ℝ) ∧
    IsMaxOn (sampleLogLikelihood sample ℓ n w) univ (m.estimate n w))}
  have hsub : {w | M<(n:ℝ)*φ |m.estimate n w-θ|} ⊆
      BadC ∪ BadF ∪ ⋃ j, Bad j := by
    intro w hw
    by_contra hh
    have hC : |m.estimate n w-θ|<δ := by
      have h : w∉BadC := fun h ↦ hh (Or.inl (Or.inl h))
      simpa [BadC,Real.dist_eq] using h
    have hF : w∉BadF := fun h ↦ hh (Or.inl (Or.inr h))
    have hmax : IsMaxOn (sampleLogLikelihood sample ℓ n w) univ (m.estimate n w) := by
      simpa [BadF] using hF
    let t := m.estimate n w
    have hhw : M<(n:ℝ)*φ |t-θ| := hw
    obtain ⟨j,hj,hj'⟩ := exists_nat_pow_near (show 1≤(n:ℝ)*φ |t-θ|/M from
      (le_div_iff₀ hM).mpr (by linarith)) (by norm_num : (1:ℝ)<2)
    have hlo : M*2^j≤(n:ℝ)*φ |t-θ| := by
      have h := (le_div_iff₀ hM).mp hj
      linarith only [h]
    have hhi : (n:ℝ)*φ |t-θ|≤M*2^(j+1) := by
      have h := (div_lt_iff₀ hM).mp hj'
      linarith only [h]
    have htr : |t-θ|≤r j := by
      by_contra! hh
      have htI : |t-θ|∈Icc 0 δ := ⟨abs_nonneg _,hC.le⟩
      have hφlt := hφm (hrI j) htI hh
      have hφle : φ |t-θ| ≤ φ (r j) := by
        rw [hrpow]
        exact le_min (hφm.monotoneOn htI ⟨hδ.le,le_rfl⟩ hC.le)
          ((le_div_iff₀ hn0).mpr (by linarith only [hhi]))
      exact not_lt_of_ge hφle hφlt
    have hcmp := hmax (mem_univ θ)
    change sampleLogLikelihood sample ℓ n w θ ≤ sampleLogLikelihood sample ℓ n w t at hcmp
    have hmean := hdrift t hC.le
    have hsum : a j ≤ ∑ i ∈ Finset.range n, (ℓ (sample.obs i w) t-ℓ (sample.obs i w) θ -
        ∫ x, ℓ x t-ℓ x θ ∂ν) := by
      simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
      unfold sampleLogLikelihood at hcmp
      have h1 := mul_le_mul_of_nonneg_left hmean hn0.le
      have h2 := mul_le_mul_of_nonneg_left hlo hc.le
      dsimp [a]
      nlinarith only [hcmp,h1,h2]
    exact hh (Or.inr (mem_iUnion.mpr ⟨j,t,htr,hsum⟩))
  calc
    _ ≤ P (BadC ∪ BadF ∪ ⋃ j,Bad j) := measure_mono hsub
    _ ≤ P (BadC ∪ BadF)+P (⋃ j,Bad j) := measure_union_le _ _
    _ ≤ (P BadC+P BadF)+ENNReal.ofReal ζ*2 := add_le_add (measure_union_le _ _) hunion
    _ ≤ (ENNReal.ofReal ζ+ENNReal.ofReal ζ)+ENNReal.ofReal ζ*2 :=
      add_le_add (add_le_add hcn.le hfn.le) le_rfl
    _ = ENNReal.ofReal ζ*4 := by ring
    _ < η := hζη


end Asymptotics.Chaining

namespace Asymptotics.Cusp

noncomputable def criticalGauge (r : ℝ) := r^2*(1-log r)

theorem criticalGauge_zero : criticalGauge 0=0 := by simp [criticalGauge]

theorem criticalGauge_continuous : Continuous criticalGauge := by
  have h : criticalGauge = fun x : ℝ ↦ x^2-x*(x*log x) := by
    ext x; unfold criticalGauge; ring
  rw [h]
  exact (continuous_id.pow 2).sub (continuous_id.mul continuous_mul_log)

theorem criticalGauge_strictMono : StrictMonoOn criticalGauge (Icc 0 1) := by
  apply strictMonoOn_of_deriv_pos (convex_Icc _ _) criticalGauge_continuous.continuousOn
  intro x hx
  rw [interior_Icc] at hx
  have hx0 : 0<x := hx.1
  have hd : HasDerivAt criticalGauge (x*(1-2*log x)) x := by
    unfold criticalGauge
    convert (hasDerivAt_pow 2 x).mul ((hasDerivAt_const x (1:ℝ)).sub (hasDerivAt_log hx0.ne')) using 1
    simp only [Pi.sub_apply]
    field_simp [hx0.ne']
    ring
  rw [hd.deriv]
  exact mul_pos hx0 (by linarith [log_nonpos hx0.le hx.2.le])

theorem criticalGauge_pos {r : ℝ} (hr : 0<r) (hr1 : r≤1) : 0<criticalGauge r := by
  unfold criticalGauge
  exact mul_pos (sq_pos_of_pos hr) (by linarith [log_nonpos hr.le hr1])

/-- The critical logarithm can be absorbed in a weaker index Hölder
exponent on a unit-radius parameter shell, with the critical radius
scale retained exactly. -/
theorem criticalGauge_shell_bound {r a : ℝ} (hr : 0<r) (hr1 : r≤1)
    (ha : 0<a) (ha2 : a≤2) :
    criticalGauge (r*a) ≤ 4*criticalGauge r*a^(3/2:ℝ) := by
  have hlog : 0≤ -log r := neg_nonneg.mpr (log_nonpos hr.le hr1)
  have hpow : a^2=a^(3/2:ℝ)*a^(1/2:ℝ) := by
    rw [← rpow_add ha,show (3/2:ℝ)+1/2=2 by norm_num] <;> norm_num 
  have hs : a^(1/2:ℝ)≤2 := by
    rw [← sqrt_eq_rpow]
    exact (sqrt_le_sqrt ha2).trans (by norm_num [sqrt_le_iff])
  have h1 : a^2≤2*a^(3/2:ℝ) := by
    rw [hpow]; nlinarith [mul_le_mul_of_nonneg_left hs (rpow_nonneg ha.le (3/2:ℝ))]
  have ht := log_le_sub_one_of_pos (rpow_pos_of_pos ha (-1/2:ℝ))
  rw [log_rpow ha] at ht
  have h2 : a^2*(-log a)≤2*a^(3/2:ℝ) := by
    have hh : -log a≤2*a^(-1/2:ℝ) := by linarith
    have hm := mul_le_mul_of_nonneg_left hh (sq_nonneg a)
    have he : a^2*a^(-1/2:ℝ)=a^(3/2:ℝ) := by
      rw [← rpow_natCast a 2,← rpow_add ha]
      norm_num
    calc
      _ ≤ a^2*(2*a^(-1/2:ℝ)) := hm
      _ = _ := by rw [← mul_left_comm,he]
  unfold criticalGauge
  rw [log_mul hr.ne' ha.ne']
  have h3 : 0≤1-log r := by linarith
  have h4 := mul_le_mul_of_nonneg_left h1 h3
  have h5 := mul_nonneg hlog (rpow_nonneg ha.le (3/2:ℝ))
  calc
    _ = r^2*(a^2*(1-log r)+a^2*(-log a)) := by ring
    _ ≤ r^2*(4*(1-log r)*a^(3/2:ℝ)) :=
      mul_le_mul_of_nonneg_left (by nlinarith only [h4,h2,h5]) (sq_nonneg r)
    _ = _ := by ring

/-- On a consistent neighborhood, the gauge bound yields the usual
sqrt(n log n) scale. -/
theorem criticalGauge_to_rootLogN {n M h : ℝ}
    (hn : 1<n) (hM : 0<M) (hnM : M^2≤n) (hh : 0≤h) (hh1 : h≤1)
    (hG : n*criticalGauge h≤M) :
    n*log n*h^2≤4*M := by
  by_cases hz : h=0
  · simp [hz,hM.le]
  have hh0 := lt_of_le_of_ne hh (Ne.symm hz)
  have hn0 : 0<n := by linarith
  have hlog := log_nonpos hh hh1
  have hnφ : h^2≤criticalGauge h := by
    unfold criticalGauge
    nlinarith [mul_nonneg (sq_nonneg h) (neg_nonneg.mpr hlog)]
  have hbound : h^2≤M/n := (le_div_iff₀ hn0).mpr (by
    have hw := mul_le_mul_of_nonneg_left hnφ hn0.le
    nlinarith only [hw,hG])
  have hlogh := log_le_log (sq_pos_of_pos hh0) hbound
  have hlogM := log_le_log (sq_pos_of_pos hM) hnM
  rw [log_pow,log_div hM.ne' hn0.ne'] at hlogh
  rw [log_pow] at hlogM
  norm_num at hlogh hlogM
  have hlog' : log n≤4*(1-log h) := by linarith
  have hm := mul_le_mul_of_nonneg_right hlog' (mul_nonneg hn0.le (sq_nonneg h))
  unfold criticalGauge at hG
  nlinarith only [hm,hG]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem criticalGauge_boundedInProbability {m : EstimatorSequence Ω ℝ} {θ : ℝ}
    (hc : Consistent P m.estimate θ)
    (hrate : ∀ η : ℝ≥0∞, 0<η → ∃ M>0, ∀ᶠ n : ℕ in atTop,
      P {ω | M<(n:ℝ)*criticalGauge |m.estimate n ω-θ|}<η) :
    BoundedInProbability P (fun n ω ↦ sqrt ((n:ℝ)*log n)*(m.estimate n ω-θ)) := by
  intro η hη
  obtain ⟨u,hu,hU⟩ : ∃ u : ℝ, 0<u ∧ ENNReal.ofReal u*4<η := by
    have ht : Tendsto (fun t : ℝ ↦ ENNReal.ofReal t*4) (𝓝[>] 0) (𝓝 0) := by
      have h : Tendsto ENNReal.ofReal (𝓝[>] (0:ℝ)) (𝓝 (ENNReal.ofReal 0)) :=
        ENNReal.continuous_ofReal.continuousAt.tendsto.mono_left nhdsWithin_le_nhds
      simpa [Function.comp_def] using (ENNReal.continuous_mul_const (by norm_num : (4:ℝ≥0∞)≠∞)).continuousAt.tendsto.comp h
    obtain ⟨t,ht',hp⟩ := ((ht.eventually (Iio_mem_nhds hη)).and
      (show ∀ᶠ t : ℝ in 𝓝[>] 0, 0<t from self_mem_nhdsWithin)).exists
    exact ⟨t,hp,ht'⟩
  let ζ := ENNReal.ofReal u
  have hζ : 0<ζ := by simp [ζ,hu]
  have hζη : ζ+ζ<η := by
    calc
      _ = ζ*2 := by ring
      _ ≤ ζ*4 := mul_le_mul' le_rfl (by norm_num)
      _ < _ := hU
  obtain ⟨M,hM,hMr⟩ := hrate ζ hζ
  have hcr := (tendstoInMeasure_iff_dist.mp hc 1 one_pos).eventually (Iio_mem_nhds hζ)
  refine ⟨sqrt (4*M),sqrt_nonneg _,?_⟩
  have hnM : ∀ᶠ n : ℕ in atTop, M^2≤(n:ℝ) :=
    tendsto_natCast_atTop_atTop.eventually (eventually_ge_atTop _)
  filter_upwards [hMr,hcr,hnM,eventually_ge_atTop (2:ℕ)] with n hnr hncr hnM hn2
  have hn : (1:ℝ)<n := by exact_mod_cast (show 1<n by omega)
  let Bad := {ω | M<(n:ℝ)*criticalGauge |m.estimate n ω-θ|}
  let BadC := {ω | 1≤dist (m.estimate n ω) θ}
  have hs : {ω | sqrt (4*M)<‖sqrt ((n:ℝ)*log n)*(m.estimate n ω-θ)‖} ⊆ Bad ∪ BadC := by
    intro ω hw
    by_contra hn'
    have hN : (n:ℝ)*criticalGauge |m.estimate n ω-θ|≤M :=
      not_lt.mp (fun h ↦ hn' (Or.inl h))
    have hc' : |m.estimate n ω-θ|≤1 := by
      have hh : ¬ 1≤dist (m.estimate n ω) θ := fun h ↦ hn' (Or.inr h)
      simpa [Real.dist_eq] using (lt_of_not_ge hh).le
    have hG := criticalGauge_to_rootLogN hn hM hnM (abs_nonneg _) hc' hN
    have hnlog : 0≤(n:ℝ)*log n := mul_nonneg (Nat.cast_nonneg _) (log_nonneg hn.le)
    change sqrt (4*M)<‖sqrt ((n:ℝ)*log n)*(m.estimate n ω-θ)‖ at hw
    rw [Real.norm_eq_abs,abs_mul,abs_of_nonneg (sqrt_nonneg _)] at hw
    have hsq := (sq_lt_sq₀ (sqrt_nonneg (4*M)) (by positivity)).mpr hw
    rw [sq_sqrt (by positivity : 0≤4*M),mul_pow,sq_sqrt hnlog] at hsq
    linarith
  exact (measure_mono hs).trans_lt ((measure_union_le _ _).trans_lt
    ((add_le_add hnr.le hncr.le).trans_lt hζη))

end Asymptotics.Cusp
end
