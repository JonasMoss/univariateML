module

public import Asymptotics.Chaining.Equicontinuity
import Mathlib.Topology.Order.IntermediateValue

set_option linter.style.header false
public section
open Set Metric MeasureTheory ProbabilityTheory Filter Topology Real
open scoped ENNReal NNReal

namespace Asymptotics.Chaining

/-- For an interval of real indices, a uniform Hölder second moment
bound with exponent strictly larger than one controls the supremum. -/
theorem scalar_unit_cover : ∃ c : ℝ≥0∞, c < ∞ ∧
    HasCoveringExponent (Set.univ : Set (Metric.closedBall (0:ℝ) 1)) c 1 := by
  let K := Metric.closedBall (0:ℝ) 1
  let r : ℝ≥0 := 1
  have he : closedEBall (0:ℝ) r = K := by rw [closedEBall_coe]; rfl
  have hdiam : ediam (closedEBall (0:ℝ) r) ≤ 2*(r:ℝ≥0∞) := ediam_closedEBall_le
  have hcov : HasCoveringExponent (closedEBall (0:ℝ) r) 4 1 := by
    constructor
    · exact hdiam.trans_lt (by finiteness)
    intro ε hε
    have hε' : (ε:ℝ≥0∞) ≤ 2*(r:ℝ≥0∞) := hε.trans hdiam
    have h := coveringNumber_closedEBall_le ε (0:ℝ) r
    rw [Module.finrank_self,pow_one] at h
    refine h.trans ?_
    rw [ENNReal.rpow_one, div_eq_mul_inv]
    change 2*(r:ℝ≥0∞)* (ε:ℝ≥0∞)⁻¹+1 ≤ 4*(ε:ℝ≥0∞)⁻¹
    have hu : (1:ℝ≥0∞) ≤ 2*(r:ℝ≥0∞)*(ε:ℝ≥0∞)⁻¹ := by
      rw [← div_eq_mul_inv, ENNReal.le_div_iff_mul_le (Or.inr (by simp [r])) (Or.inl (by simp)),one_mul]
      exact hε'
    calc
      _ ≤ 2*(r:ℝ≥0∞)*(ε:ℝ≥0∞)⁻¹ + 2*(r:ℝ≥0∞)*(ε:ℝ≥0∞)⁻¹ := by gcongr
      _ = 4*(ε:ℝ≥0∞)⁻¹ := by rw [← add_mul]; norm_num [r]
  refine ⟨4,by finiteness,?_⟩
  rw [he] at hcov
  have hIso : Isometry ((↑) : K → ℝ) := isometry_subtype_coe
  have hi : ((↑) : K → ℝ) '' Set.univ = K := by simp
  refine ⟨?_,?_⟩
  · rw [← hIso.ediam_image,hi]; exact hcov.ediam_lt_top
  · intro ε hε
    rw [← hIso.coveringNumber_image,hi]
    exact hcov.coveringNumber_le ε (by rwa [← hIso.ediam_image,hi] at hε)

section Scalar
variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]

/-- The shell-tail bound in dimension one for an arbitrary exponent q>1.
The coefficient M is the *squared* increment modulus. -/
theorem scalar_power_shell_tail {q : ℝ} (hq : 1 < q) (sample : IIDSample P ν) :
    ∃ C : ℝ≥0∞, C < ∞ ∧
    ∀ (f : Metric.closedBall (0:ℝ) 1 → X → ℝ) (L : ℝ≥0),
      (∀ t, Measurable (f t)) →
      (∀ t, MemLp (f t) 2 ν) →
      (∀ s t, (∫ x, (f s x-f t x)^2 ∂ν) ≤ (L:ℝ)*dist s t^q) →
      (∀ n w, Continuous (fun t ↦ empiricalProcess sample f n t w)) →
      (∀ x, f ⟨0,Metric.mem_closedBall_self zero_le_one⟩ x=0) →
      ∀ n : ℕ, ∀ a > (0:ℝ),
      P {w | ¬ ∀ u, |empiricalProcess sample f n u w| < a} ≤
        C*(L:ℝ≥0∞)/(ENNReal.ofReal a)^2 := by
  obtain ⟨c,hc,hcov⟩ := scalar_unit_cover
  let β : ℝ≥0 := ⟨(q-1)/4,by linarith⟩
  have hβ : 0<β := by exact_mod_cast (show 0<(q-1)/4 by linarith)
  have hβ' : (β:ℝ)<(q-1)/2 := by change (q-1)/4 < (q-1)/2; linarith
  refine ⟨constL c 1 2 q β,constL_lt_top hc.ne (by norm_num) (by norm_num) hq hβ',?_⟩
  intro f L hf h2 hLip hcont hfz n a ha
  let G := empiricalProcess sample f n
  let K := Metric.closedBall (0:ℝ) 1
  let z : K := ⟨0,Metric.mem_closedBall_self zero_le_one⟩
  have hz (w : Ω) : G z w = 0 := by simp [G,z,empiricalProcess,normalizedScore,hfz]
  have hdist (u : K) : edist u z ≤ (1:ℝ≥0) := by
    rw [edist_dist]
    apply ENNReal.ofReal_le_iff_le_toReal (by simp) |>.mpr
    change dist (u:ℝ) 0 ≤ 1
    exact u.property
  have hG : IsAEKolmogorovProcess (empiricalProcess sample f n) P 2 q L := by
    simpa only [Nat.cast_ofNat, kolmogorovConst_two, one_mul] using
      empiricalProcess_kolmogorov (p := 2) (by decide) sample f hf h2 L (by linarith : 0<q) hLip n
  have hb := continuous_process_modulus_bound hcov (by norm_num : (0:ℝ)<1) hq hβ hG (hcont n) 1
  let B (w : Ω) := ⨆ u : K, ENNReal.ofReal |G u w| ^ (2 : ℕ)
  obtain ⟨D,hD,hdense⟩ := TopologicalSpace.exists_countable_dense K
  let : Countable D := hD
  let B' (w : Ω) := ⨆ u : D, edist (G u w) (G z w) ^ (2 : ℝ)
  have hm : AEMeasurable B' P := AEMeasurable.iSup fun u ↦ hG.aemeasurable_edist.pow_const _
  have he (w : Ω) : B w = B' w := by
    have hpoint (u : K) : ENNReal.ofReal |G u w| ^ (2 : ℕ) =
        edist (G u w) (G z w) ^ (2 : ℝ) := by
      simp [hz, edist_dist, ENNReal.rpow_ofNat,Real.dist_eq]
    apply le_antisymm
    · let A : Set K := {u | edist (G u w) (G z w) ^ (2 : ℝ) ≤ B' w}
      have hclosed : IsClosed A := isClosed_le
        (ENNReal.continuous_rpow_const.comp (continuous_edist.comp ((hcont n w).prodMk continuous_const)))
        continuous_const
      have hsub : D ⊆ A := fun u hu ↦ le_iSup (fun v : D ↦ edist (G v w) (G z w) ^ (2 : ℝ)) ⟨u,hu⟩
      have hcl := hclosed.closure_subset_iff.mpr hsub
      rw [hdense.closure_eq] at hcl
      exact iSup_le fun u ↦ (hpoint u).le.trans (hcl (mem_univ u))
    · exact iSup_le fun u ↦ (hpoint u).ge.trans (le_iSup (fun v : K ↦ ENNReal.ofReal |G v w| ^ (2 : ℕ)) u)
  have hmB : AEMeasurable B P := hm.congr (ae_of_all _ fun w ↦ (he w).symm)
  have hi : (∫⁻ w, B w ∂P) ≤ (L:ℝ≥0∞)*constL c 1 2 q β := by
    calc
      _ ≤ (∫⁻ w, ⨆ (s : K) (t : {t : K // edist s t ≤ (1:ℝ≥0)}),
          edist (G s w) (G t w) ^ (2:ℝ) ∂P) := by
        apply lintegral_mono
        intro w
        refine iSup_le fun u ↦ ?_
        have he : ENNReal.ofReal |G u w| ^ (2:ℕ) = edist (G u w) (G z w) ^ (2:ℝ) := by
          simp [hz,edist_dist,ENNReal.rpow_ofNat,Real.dist_eq]
        rw [he]
        exact le_iSup_of_le u (le_iSup_of_le ⟨z,hdist u⟩ le_rfl)
      _ ≤ _ := by simpa using hb
  calc
    _ ≤ P {w | ENNReal.ofReal a ^ (2 : ℕ) ≤ B w} := by
      apply measure_mono
      intro w hw
      push Not at hw
      obtain ⟨u,hu⟩ := hw
      exact (pow_le_pow_left' (ENNReal.ofReal_le_ofReal hu) 2).trans
        (le_iSup (fun v : K ↦ ENNReal.ofReal |G v w| ^ (2:ℕ)) u)
    _ ≤ (∫⁻ w, B w ∂P) / ENNReal.ofReal a ^ (2 : ℕ) :=
      meas_ge_le_lintegral_div hmB (by simp [ha]) (by finiteness)
    _ ≤ _ := by rw [mul_comm (constL c 1 2 q β)]; exact ENNReal.div_le_div hi le_rfl

omit [IsProbabilityMeasure P] [IsProbabilityMeasure ν] in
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

/-- Countable shell peeling for the power-rate criterion
`φ r = r^q`: n |error|^q = O_P(1). -/
theorem power_rate_of_shell_tail {q c B δ θ : ℝ} (hq : 1<q) (hc : 0<c)
    (hB : 0≤B) (hδ : 0<δ) (sample : IIDSample P ν) (ℓ : X → ℝ → ℝ)
    (m : EstimatorSequence Ω ℝ) (hcons : Consistent P m.estimate θ)
    (hfit : MaximizesInProbability sample ℓ univ m)
    (hdrift : ∀ t, |t-θ|≤δ →
      (∫ x, ℓ x t-ℓ x θ ∂ν) ≤ -c*|t-θ|^q)
    (htail : ∀ r>0, ∀ n : ℕ, ∀ a>0,
      P {w | ∃ t : ℝ, |t-θ|≤r ∧
        a ≤ ∑ i ∈ Finset.range n, (ℓ (sample.obs i w) t-ℓ (sample.obs i w) θ -
          ∫ x, ℓ x t-ℓ x θ ∂ν)} ≤ ENNReal.ofReal (B*(n:ℝ)*r^q/a^2)) :
    ∀ η : ℝ≥0∞, 0<η → ∃ M>0, ∀ᶠ n : ℕ in atTop,
      P {w | M < (n:ℝ)*|m.estimate n w-θ|^q} < η :=
  monotone_rate_of_shell_tail hc (fun r ↦ r^q) (zero_rpow (by linarith))
    (continuous_id.rpow_const fun _ ↦ Or.inr (by linarith)).continuousOn
    (fun _ hx _ _ hxy ↦ rpow_lt_rpow hx.1 hxy (by linarith)) hB hδ sample ℓ m hcons hfit hdrift
    fun r hr _ ↦ htail r hr

omit [IsProbabilityMeasure P] in
/-- A mean contrast whose `L²` increments have a continuous modulus `ψ`
with `ψ 0 = 0` is continuous. -/
theorem mean_continuous_of_modulus {θ : ℝ} (ψ : ℝ → ℝ) (hψ : Continuous ψ) (hψ0 : ψ 0=0)
    (ℓ : X → ℝ → ℝ) (L : ℝ≥0)
    (hLp : ∀ t, MemLp (fun x ↦ ℓ x t-ℓ x θ) 2 ν)
    (hinc : ∀ s t, |s-t|≤1 → (∫ x, (ℓ x s-ℓ x t)^2 ∂ν) ≤ (L:ℝ)*ψ |s-t|) :
    Continuous (fun t ↦ ∫ x,ℓ x t-ℓ x θ ∂ν) := by
  let F := fun t ↦ ∫ x,ℓ x t-ℓ x θ ∂ν
  have hbound (s t : ℝ) (hst : |s-t|≤1) : |F s-F t| ≤ sqrt ((L:ℝ)*ψ |s-t|) := by
    let u := fun x ↦ ℓ x s-ℓ x t
    have he : u = (fun x ↦ ℓ x s-ℓ x θ) - (fun x ↦ ℓ x t-ℓ x θ) := by
      ext x; simp only [u,Pi.sub_apply]; ring
    have hu : MemLp u 2 ν := he.symm ▸ (hLp s).sub (hLp t)
    have hj : (∫ x,u x ∂ν)^2 ≤ ∫ x,u x^2 ∂ν :=
      (show ConvexOn ℝ Set.univ (fun x : ℝ ↦ x ^ 2) from
        (show Even (2 : ℕ) by decide).convexOn_pow).map_integral_le
        (continuous_pow 2).continuousOn isClosed_univ (by simp)
        (hu.integrable (by norm_num)) (hu.integrable_sq)
    have h := hj.trans (hinc s t hst)
    have hF : F s-F t=∫ x,u x ∂ν := by
      rw [he]
      unfold F
      exact (integral_sub ((hLp s).integrable (by norm_num)) ((hLp t).integrable (by norm_num))).symm
    rw [hF]
    have hs := sqrt_le_sqrt h
    rwa [sqrt_sq_eq_abs] at hs
  apply continuous_iff_continuousAt.mpr
  intro t
  apply Metric.continuousAt_iff.mpr
  intro ε hε
  have ht : Tendsto (fun s : ℝ ↦ sqrt ((L:ℝ)*ψ |s-t|)) (𝓝 t) (𝓝 0) := by
    have hc : Continuous (fun s : ℝ ↦ sqrt ((L:ℝ)*ψ |s-t|)) :=
      continuous_sqrt.comp ((hψ.comp (continuous_id.sub continuous_const).abs).const_mul _)
    simpa [hψ0] using (hc.continuousAt (x:=t)).tendsto
  obtain ⟨δ,hδ,hδb⟩ := Metric.mem_nhds_iff.mp (ht.eventually (Iio_mem_nhds hε))
  refine ⟨min δ 1,lt_min hδ zero_lt_one,fun s hs ↦ ?_⟩
  rw [Real.dist_eq]
  exact (hbound s t (by rw [← Real.dist_eq]; exact (hs.trans_le (min_le_right δ 1)).le)).trans_lt
    (hδb (hs.trans_le (min_le_left _ _)))

omit [IsProbabilityMeasure P] in
theorem power_mean_continuous {q θ : ℝ} (hq : 0<q) (ℓ : X → ℝ → ℝ) (L : ℝ≥0)
    (hLp : ∀ t, MemLp (fun x ↦ ℓ x t-ℓ x θ) 2 ν)
    (hinc : ∀ s t, (∫ x, (ℓ x s-ℓ x t)^2 ∂ν) ≤ (L:ℝ)*|s-t|^q) :
    Continuous (fun t ↦ ∫ x,ℓ x t-ℓ x θ ∂ν) :=
  mean_continuous_of_modulus (fun r ↦ r^q) (continuous_id.rpow_const fun _ ↦ Or.inr hq.le)
    (zero_rpow hq.ne') ℓ L hLp fun s t _ ↦ hinc s t

/-- Chaining shell bound for the normalized centered contrast on the
window `|t-θ| ≤ r`, from a Hölder modulus `M` of the rescaled increments. -/
theorem window_shell {q : ℝ} (hq : 1<q) (sample : IIDSample P ν) :
    ∃ C : ℝ≥0∞, C<∞ ∧ ∀ (ℓ : X → ℝ → ℝ) (θ r : ℝ) (M : ℝ≥0), 0<r →
      (∀ t, Measurable (fun x ↦ ℓ x t)) → (∀ t, MemLp (fun x ↦ ℓ x t-ℓ x θ) 2 ν) →
      (∀ x, Continuous (ℓ x)) → Continuous (fun t ↦ ∫ x,ℓ x t-ℓ x θ ∂ν) →
      (∀ s t : Metric.closedBall (0:ℝ) 1,
        (∫ x, (ℓ x (θ+r*(s:ℝ))-ℓ x (θ+r*(t:ℝ)))^2 ∂ν) ≤ (M:ℝ)*dist s t^q) →
      ∀ n : ℕ, ∀ a>0, P {w | ∃ t : ℝ, |t-θ|≤r ∧
        a ≤ |empiricalProcess sample (fun (_ : Unit) x ↦ ℓ x t-ℓ x θ) n () w|} ≤
        ENNReal.ofReal (C.toReal*M/a^2) := by
  obtain ⟨C,hC,hbound⟩ := scalar_power_shell_tail hq sample
  refine ⟨C,hC,fun ℓ θ r M hr hm hLp hobs hmean hinc n a ha ↦ ?_⟩
  let f : Metric.closedBall (0:ℝ) 1 → X → ℝ := fun t x ↦ ℓ x (θ+r*(t:ℝ))-ℓ x θ
  have hi (s t : Metric.closedBall (0:ℝ) 1) : (∫ x, (f s x-f t x)^2 ∂ν) ≤ (M:ℝ)*dist s t^q := by
    have he (x : X) : f s x-f t x=ℓ x (θ+r*(s:ℝ))-ℓ x (θ+r*(t:ℝ)) := by dsimp [f]; ring
    simp_rw [he]
    exact hinc s t
  have hcont (n : ℕ) (w : Ω) : Continuous (fun t ↦ empiricalProcess sample f n t w) := by
    unfold empiricalProcess normalizedScore
    simp only [smul_eq_mul]
    apply Continuous.mul continuous_const
    apply continuous_finsetSum
    intro i _
    let g : Metric.closedBall (0:ℝ) 1 → ℝ := fun t ↦ θ+r*(t:ℝ)
    have hg : Continuous g := continuous_const.add (continuous_subtype_val.const_mul r)
    exact (((hobs (sample.obs i w)).comp hg).sub continuous_const).sub (hmean.comp hg)
  have ht := hbound f M (fun _ ↦ (hm _).sub (hm _)) (fun _ ↦ hLp _) hi hcont
    (fun x ↦ by simp [f]) n a ha
  refine (measure_mono ?_).trans (ht.trans ?_)
  · intro w hw
    obtain ⟨t,htr,hwt⟩ := hw
    let u : Metric.closedBall (0:ℝ) 1 := ⟨(t-θ)/r,by
      rw [Metric.mem_closedBall,Real.dist_eq,sub_zero,abs_div,abs_of_pos hr]
      exact (div_le_one hr).mpr htr⟩
    have hu : θ+r*(u:ℝ)=t := by dsimp [u]; field_simp; ring
    intro hbad
    have hh := hbad u
    have he : empiricalProcess sample f n u w =
        empiricalProcess sample (fun (_ : Unit) x ↦ ℓ x t-ℓ x θ) n () w := by
      simp [empiricalProcess,f,hu]
    rw [he] at hh
    exact (not_lt_of_ge hwt) hh
  · rw [← ENNReal.ofReal_coe_nnreal,← ENNReal.ofReal_toReal hC.ne,
      ← ENNReal.ofReal_mul ENNReal.toReal_nonneg,
      ← ENNReal.ofReal_pow ha.le,← ENNReal.ofReal_div_of_pos (sq_pos_of_pos ha)]
    apply ENNReal.ofReal_le_ofReal
    rw [ENNReal.toReal_ofReal ENNReal.toReal_nonneg]

omit [IsProbabilityMeasure ν] in
/-- A normalized shell bound gives the shell bound for the raw sum. -/
theorem raw_shell {ℓ : X → ℝ → ℝ} {θ r B ρ : ℝ} (sample : IIDSample P ν) (n : ℕ)
    (h : ∀ a>0, P {w | ∃ t : ℝ, |t-θ|≤r ∧
      a ≤ |empiricalProcess sample (fun (_ : Unit) x ↦ ℓ x t-ℓ x θ) n () w|} ≤
        ENNReal.ofReal (B*ρ/a^2))
    {a : ℝ} (ha : 0<a) :
    P {w | ∃ t : ℝ, |t-θ|≤r ∧ a ≤ ∑ i ∈ Finset.range n, (ℓ (sample.obs i w) t-ℓ (sample.obs i w) θ -
      ∫ x, ℓ x t-ℓ x θ ∂ν)} ≤ ENNReal.ofReal (B*(n:ℝ)*ρ/a^2) := by
  by_cases hn : n=0
  · subst n
    simp [ha.not_ge]
  have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn)
  refine (measure_mono ?_).trans ((h (a/sqrt (n:ℝ)) (by positivity)).trans_eq ?_)
  · intro w hw
    obtain ⟨t,htr,hwt⟩ := hw
    refine ⟨t,htr,?_⟩
    have he : empiricalProcess sample (fun (_ : Unit) x ↦ ℓ x t-ℓ x θ) n () w =
        (sqrt (n:ℝ))⁻¹*∑ i ∈ Finset.range n, (ℓ (sample.obs i w) t-ℓ (sample.obs i w) θ -
          ∫ x, ℓ x t-ℓ x θ ∂ν) := by
      simp [empiricalProcess,normalizedScore,smul_eq_mul]
    rw [he,div_eq_inv_mul]
    exact (mul_le_mul_of_nonneg_left hwt (inv_nonneg.mpr (sqrt_nonneg _))).trans (le_abs_self _)
  · congr 1
    rw [div_pow,sq_sqrt hn0.le]
    field_simp

omit [IsProbabilityMeasure P] [IsProbabilityMeasure ν] in
theorem power_window_modulus {q θ r : ℝ} (hr : 0<r) {ℓ : X → ℝ → ℝ} {L : ℝ≥0}
    (hinc : ∀ s t, (∫ x, (ℓ x s-ℓ x t)^2 ∂ν) ≤ (L:ℝ)*|s-t|^q) (s t : Metric.closedBall (0:ℝ) 1) :
    (∫ x, (ℓ x (θ+r*(s:ℝ))-ℓ x (θ+r*(t:ℝ)))^2 ∂ν) ≤ (L:ℝ)*r^q*dist s t^q := by
  have h := hinc (θ+r*(s:ℝ)) (θ+r*(t:ℝ))
  rw [show θ+r*(s:ℝ)-(θ+r*(t:ℝ))=r*((s:ℝ)-(t:ℝ)) by ring,abs_mul,
    abs_of_pos hr,mul_rpow hr.le (abs_nonneg _)] at h
  change _ ≤ (L:ℝ)*r^q*dist (s:ℝ) (t:ℝ)^q
  rw [Real.dist_eq]
  simpa [mul_assoc] using h

/-- The normalized shell bound for a power increment modulus. -/
theorem power_window_shell {q θ : ℝ} (hq : 1<q)
    (sample : IIDSample P ν) (ℓ : X → ℝ → ℝ) (L : ℝ≥0)
    (hm : ∀ t, Measurable (fun x ↦ ℓ x t))
    (hLp : ∀ t, MemLp (fun x ↦ ℓ x t-ℓ x θ) 2 ν)
    (hinc : ∀ s t, (∫ x, (ℓ x s-ℓ x t)^2 ∂ν) ≤ (L:ℝ)*|s-t|^q)
    (hobs : ∀ x, Continuous (ℓ x)) :
    ∃ B ≥ (0:ℝ), ∀ r>0, ∀ n : ℕ, ∀ a>0,
      P {w | ∃ t : ℝ, |t-θ|≤r ∧
        a ≤ |empiricalProcess sample (fun (_ : Unit) x ↦ ℓ x t-ℓ x θ) n () w|} ≤
          ENNReal.ofReal (B*r^q/a^2) := by
  obtain ⟨C,-,h⟩ := window_shell hq sample
  refine ⟨C.toReal*L,by positivity,fun r hr n a ha ↦ ?_⟩
  have H := h ℓ θ r ⟨L*r^q,by positivity⟩ hr hm hLp hobs
    (power_mean_continuous (by linarith) ℓ L hLp hinc) (power_window_modulus hr hinc) n a ha
  refine H.trans_eq (congrArg ENNReal.ofReal ?_)
  change C.toReal*((L:ℝ)*r^q)/a^2=_
  ring

/-- Convert the scalar chaining bound into the raw likelihood shell
tail needed by the power-rate peeling theorem. -/
theorem power_shell_tail_of_increment {q θ : ℝ} (hq : 1<q)
    (sample : IIDSample P ν) (ℓ : X → ℝ → ℝ) (L : ℝ≥0)
    (hm : ∀ t, Measurable (fun x ↦ ℓ x t))
    (hLp : ∀ t, MemLp (fun x ↦ ℓ x t-ℓ x θ) 2 ν)
    (hinc : ∀ s t, (∫ x, (ℓ x s-ℓ x t)^2 ∂ν) ≤ (L:ℝ)*|s-t|^q)
    (hobs : ∀ x, Continuous (ℓ x)) :
    ∃ B ≥ (0:ℝ), ∀ r>0, ∀ n : ℕ, ∀ a>0,
      P {w | ∃ t : ℝ, |t-θ|≤r ∧
        a ≤ ∑ i ∈ Finset.range n, (ℓ (sample.obs i w) t-ℓ (sample.obs i w) θ -
          ∫ x, ℓ x t-ℓ x θ ∂ν)} ≤ ENNReal.ofReal (B*(n:ℝ)*r^q/a^2) := by
  obtain ⟨B,hB,h⟩ := power_window_shell hq sample ℓ L hm hLp hinc hobs
  exact ⟨B,hB,fun r hr n _ ha ↦ raw_shell sample n (h r hr n) ha⟩

end Scalar
end Asymptotics.Chaining
end
