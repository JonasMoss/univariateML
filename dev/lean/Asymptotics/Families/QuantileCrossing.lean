module

public import Asymptotics.Endpoint.TriangFit
import all Asymptotics.Endpoint.TriangFit

set_option linter.style.header false
public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.QuantileCrossing

open Endpoint.Triang (ecdf ecdfIncrement ecdf_tail local_ecdf_increment relative_ecdf_radius vanishing_union)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} [IsProbabilityMeasure ν]

/-- A quantile crossing, allowing a count discrepancy up to one observation. -/
@[expose] def Fits (s : IIDSample P ν) (m : EstimatorSequence Ω ℝ) (τ : ℝ) : Prop :=
  Tendsto (fun n ↦ P {ω | ¬ (|ecdf s n ω (m.estimate n ω)-τ| ≤ (n:ℝ)⁻¹)})
    atTop (𝓝 0)

theorem consistent (s : IIDSample P ν) (m : EstimatorSequence Ω ℝ) {c τ : ℝ}
    (hm : Fits s m τ)
    (hcross : ∀ ε > 0, ν.real (Iic (c-ε)) < τ ∧ τ < ν.real (Iic (c+ε))) :
    Consistent P m.estimate c := by
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε hε
  obtain ⟨hl,hr⟩ := hcross ε hε
  let δ := min (τ-ν.real (Iic (c-ε))) (ν.real (Iic (c+ε))-τ)/3
  have hδ : 0 < δ := by dsimp [δ]; positivity
  have hδl : 3*δ ≤ τ-ν.real (Iic (c-ε)) := by dsimp [δ]; linarith [min_le_left (τ-ν.real (Iic (c-ε))) (ν.real (Iic (c+ε))-τ)]
  have hδr : 3*δ ≤ ν.real (Iic (c+ε))-τ := by dsimp [δ]; linarith [min_le_right (τ-ν.real (Iic (c-ε))) (ν.real (Iic (c+ε))-τ)]
  have htail (x : ℝ) : Tendsto (fun n ↦ P {ω | δ ≤ |ecdf s n ω x-ν.real (Iic x)|}) atTop (𝓝 0) := by
    have hN : Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)*δ) atTop atTop :=
      (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).atTop_mul_const hδ
    have hlim : Tendsto (fun n : ℕ ↦ ENNReal.ofReal (1/(Real.sqrt (n:ℝ)*δ)^2)) atTop (𝓝 0) := by
      simpa using ENNReal.tendsto_ofReal (((tendsto_pow_atTop (by norm_num : (2:ℕ)≠0)).comp hN).inv_tendsto_atTop)
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (tendsto_const_nhds (x := (0:ℝ≥0∞))) hlim
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    have hNn : 0 < Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
    exact (measure_mono (fun ω hw ↦ mul_le_mul_of_nonneg_left hw hNn.le)).trans
      (ecdf_tail s hn x (mul_pos hNn hδ))
  have hBad := vanishing_union hm (vanishing_union (htail (c-ε)) (htail (c+ε)))
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (tendsto_const_nhds (x := (0:ℝ≥0∞))) hBad
    (Eventually.of_forall fun _ ↦ bot_le)
  have hinv : Tendsto (fun n : ℕ ↦ (n:ℝ)⁻¹) atTop (𝓝 0) :=
    tendsto_inv_atTop_zero.comp tendsto_natCast_atTop_atTop
  filter_upwards [hinv.eventually (Iio_mem_nhds hδ)] with n hn
  apply measure_mono
  intro ω hw
  by_contra hnot
  have hcnt : |ecdf s n ω (m.estimate n ω)-τ| ≤ (n:ℝ)⁻¹ :=
    not_not.mp (fun h ↦ hnot (Or.inl h))
  have hL : |ecdf s n ω (c-ε)-ν.real (Iic (c-ε))| < δ :=
    lt_of_not_ge (fun h ↦ hnot (Or.inr (Or.inl h)))
  have hR : |ecdf s n ω (c+ε)-ν.real (Iic (c+ε))| < δ :=
    lt_of_not_ge (fun h ↦ hnot (Or.inr (Or.inr h)))
  change ε ≤ |m.estimate n ω-c| at hw
  rcases le_abs.mp hw with hw | hw
  · have hmono := Endpoint.Triang.ecdf_mono s n ω (show c+ε ≤ m.estimate n ω by linarith)
    linarith [(abs_le.mp hcnt).2,(abs_lt.mp hR).1]
  · have hmono := Endpoint.Triang.ecdf_mono s n ω (show m.estimate n ω ≤ c-ε by linarith)
    linarith [(abs_le.mp hcnt).1,(abs_lt.mp hL).2]


/-- Localization using only a positive local population crossing slope,
a global CDF Lipschitz bound, and a count bracket. -/
theorem tight (s : IIDSample P ν) (m : EstimatorSequence Ω ℝ) {c τ f ρ L : ℝ}
    (hm : Fits s m τ) (hc : Consistent P m.estimate c) (hf : 0<f) (hρ : 0<ρ)
    (hL : 0≤L) (hF : ∀ x y : ℝ, x≤y → ν.real (Iic y)-ν.real (Iic x)≤L*(y-x))
    (hlower : ∀ t, |t-c|<ρ → f*|t-c| ≤ |ν.real (Iic t)-τ|) :
    BoundedInProbability P (rootNError m.estimate c) := by
  let e := f/2
  have he : 0 < e := by dsimp [e]; positivity
  have hnear := (tendstoInMeasure_iff_dist.mp hc) ρ hρ
  intro η hη
  have hη3 : 0 < η/3 := ENNReal.div_pos hη.ne' (by norm_num)
  obtain ⟨D,hD,hD'⟩ := relative_ecdf_radius s c L e hL he hF hη3
  let R := 2*((2*e+L)*D+1)/f
  refine ⟨R,by positivity,?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ),
    hnear.eventually (Iio_mem_nhds hη3), hm.eventually (Iio_mem_nhds hη3)] with n hn hnnear hncount
  let N := Real.sqrt (n:ℝ)
  have hN : 0 < N := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hN1 : 1 ≤ N := Real.le_sqrt_of_sq_le (by exact_mod_cast hn)
  have hN2 : N^2 = (n:ℝ) := Real.sq_sqrt (Nat.cast_nonneg _)
  let A := {ω | ρ ≤ dist (m.estimate n ω) c}
  let B := {ω | ¬ (|ecdf s n ω (m.estimate n ω)-τ| ≤ (n:ℝ)⁻¹)}
  let C := {ω | ¬ ∀ x : ℝ, |ecdf s n ω x-ν.real (Iic x)| ≤
      (2*e+L)*D/N+e*|x-c|}
  have hsub : {ω | R < ‖rootNError m.estimate c n ω‖} ⊆ A ∪ (B ∪ C) := by
    intro ω hfail
    by_contra hnot
    let t := m.estimate n ω
    have hnear' : |t-c| < ρ := by
      rw [← Real.dist_eq]
      exact lt_of_not_ge (fun h ↦ hnot (Or.inl h))
    have hcnt : |ecdf s n ω t-τ| ≤ (n:ℝ)⁻¹ :=
      not_not.mp (fun h ↦ hnot (Or.inr (Or.inl h)))
    have hecdf : ∀ x : ℝ, |ecdf s n ω x-ν.real (Iic x)| ≤
      (2*e+L)*D/N+e*|x-c| :=
      not_not.mp (fun h ↦ hnot (Or.inr (Or.inr h)))
    have h := hlower t hnear'
    have htri : |ν.real (Iic t)-τ| ≤ |ν.real (Iic t)-ecdf s n ω t|+|ecdf s n ω t-τ| := abs_sub_le _ _ _
    rw [abs_sub_comm (ν.real (Iic t)) (ecdf s n ω t)] at htri
    have hbound : f*|t-c| ≤ (2*e+L)*D/N+e*|t-c|+(n:ℝ)⁻¹ :=
      h.trans (htri.trans (add_le_add (hecdf t) hcnt))
    have hmul := mul_le_mul_of_nonneg_left hbound hN.le
    have hcancel : N*((2*e+L)*D/N)=(2*e+L)*D := by field_simp
    have hninv : N*(n:ℝ)⁻¹ ≤ 1 := by
      rw [← hN2, show N * (N^2)⁻¹ = N⁻¹ by field_simp]
      exact inv_le_one_of_one_le₀ hN1
    change R < |N*(t-c)| at hfail
    rw [abs_mul,abs_of_pos hN] at hfail
    have hh : f*(N*|t-c|) ≤ (2*e+L)*D+e*(N*|t-c|)+N*(n:ℝ)⁻¹ := by
      calc
        _ = N*(f*|t-c|) := by ring
        _ ≤ _ := hmul
        _ = _ := by rw [show N*((2*e+L)*D/N+e*|t-c|+(n:ℝ)⁻¹) =
            N*((2*e+L)*D/N)+e*(N*|t-c|)+N*(n:ℝ)⁻¹ by ring,hcancel]
    have hR := (div_lt_iff₀ hf).mp (show 2*((2*e+L)*D+1)/f < N*|t-c| from hfail)
    dsimp [e] at hh hR
    nlinarith only [hh,hR,hninv]
  have hA : P A < η/3 := hnnear
  have hB : P B < η/3 := hncount
  have hC : P C < η/3 := hD' n hn
  calc
    _ ≤ P (A ∪ (B ∪ C)) := measure_mono hsub
    _ ≤ P A + (P B + P C) := (measure_union_le _ _).trans (add_le_add_right (measure_union_le _ _) _)
    _ < η/3 + (η/3 + η/3) := ENNReal.add_lt_add hA (ENNReal.add_lt_add hB hC)
    _ = η := by
      rw [← add_assoc,← ENNReal.add_div,← ENNReal.add_div, ← two_mul, ← add_one_mul]
      norm_num
      rw [mul_comm (3 : ℝ≥0∞) η, ENNReal.mul_div_cancel_right (by norm_num : (3 : ℝ≥0∞) ≠ 0) (by norm_num : (3 : ℝ≥0∞) ≠ ∞)]


/-- A local differentiable CDF crossing and a one-observation count bracket
give the Bahadur representation. No differentiability of the observation
criterion at its moving kink is used. -/
theorem linearization (s : IIDSample P ν) (m : EstimatorSequence Ω ℝ) {c τ f L : ℝ}
    (hm : Fits s m τ) (hc : Consistent P m.estimate c)
    (ht : BoundedInProbability P (rootNError m.estimate c))
    (_hf : 0<f) (hL : 0≤L)
    (hF : ∀ x y : ℝ, x≤y → ν.real (Iic y)-ν.real (Iic x)≤L*(y-x))
    (hτ : ν.real (Iic c) = τ)
    (hder : ∀ ε>0, ∃ δ>0, ∀ t, |t-c|<δ →
      |ν.real (Iic t)-τ-f*(t-c)|≤ε*|t-c|) :
    TendstoInMeasure P (fun n ω ↦ f*rootNError m.estimate c n ω +
      Real.sqrt (n:ℝ)*(ecdf s n ω c-τ)) atTop (fun _ ↦ 0) := by
  apply tendstoInMeasure_iff_norm.mpr
  intro ε hε
  rw [ENNReal.tendsto_nhds_zero]
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨K0,hK0,hTail⟩ := ht (η/2) hη2
  let K := K0+1
  have hK : 0<K := by dsimp [K]; linarith
  obtain ⟨δ,hδ,hδder⟩ := hder (ε/(4*K)) (by positivity)
  let N (n : ℕ) := Real.sqrt (n:ℝ)
  let A n := {ω | δ≤dist (m.estimate n ω) c}
  let B n := {ω | ¬ (|ecdf s n ω (m.estimate n ω)-τ| ≤ (n:ℝ)⁻¹)}
  let C n := {ω | ¬ ∀ x : ℝ, |x-c|≤K/N n →
        N n*|ecdfIncrement s n ω c x|≤ε/4}
  have hinc : Tendsto (fun n ↦ P (C n)) atTop (𝓝 0) :=
    local_ecdf_increment s c L K hL hK hF (by positivity)
  have hnear := (tendstoInMeasure_iff_dist.mp hc) δ hδ
  have hBad : Tendsto (fun n ↦ P (A n ∪ (B n ∪ C n))) atTop (𝓝 0) :=
    vanishing_union hnear (vanishing_union hm hinc)
  have hNinf : Tendsto N atTop atTop := Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [eventually_gt_atTop (0:ℕ),hTail,hBad.eventually (Iio_mem_nhds hη2),
    hNinf.inv_tendsto_atTop.eventually (Iio_mem_nhds (show 0<ε/4 by positivity))] with n hn htail hbad hsm
  have hN : 0 < N n := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hN2 : (N n)^2 = (n:ℝ) := Real.sq_sqrt (Nat.cast_nonneg _)
  have hsub : {ω | ε ≤ ‖f*rootNError m.estimate c n ω+N n*(ecdf s n ω c-τ)-0‖} ⊆
      {ω | K0 < ‖rootNError m.estimate c n ω‖} ∪ (A n ∪ (B n ∪ C n)) := by
    intro ω hfail
    by_contra hnot
    let t := m.estimate n ω
    have hnear' : |t-c| < δ := by
      rw [← Real.dist_eq]
      exact lt_of_not_ge (fun h ↦ hnot (Or.inr (Or.inl h)))
    have hcnt : |ecdf s n ω t-τ| ≤ (n:ℝ)⁻¹ :=
      not_not.mp (fun h ↦ hnot (Or.inr (Or.inr (Or.inl h))))
    have hbox : N n*|t-c| ≤ K := by
      have h : ‖rootNError m.estimate c n ω‖ ≤ K0 := le_of_not_gt (fun h ↦ hnot (Or.inl h))
      change |N n*(t-c)| ≤ K0 at h
      rw [abs_mul,abs_of_pos hN] at h
      dsimp [K]; linarith
    have hbox' : |t-c| ≤ K/N n := by
      apply (le_div_iff₀ hN).mpr
      simpa only [mul_comm] using hbox
    have hinc' : N n*|ecdfIncrement s n ω c t| ≤ ε/4 :=
      (not_not.mp (fun h ↦ hnot (Or.inr (Or.inr (Or.inr h)))) :
        ∀ x : ℝ, |x-c|≤K/N n → N n*|ecdfIncrement s n ω c x|≤ε/4) t hbox'
    let e := ν.real (Iic t)-τ-f*(t-c)
    have he : |e|≤ε/(4*K)*|t-c| := hδder t hnear'
    have hE : N n*|e|≤ε/4 := by
      calc
        _ ≤ N n*(ε/(4*K)*|t-c|) := mul_le_mul_of_nonneg_left he hN.le
        _ = ε/(4*K)*(N n*|t-c|) := by ring
        _ ≤ ε/(4*K)*K := mul_le_mul_of_nonneg_left hbox (by positivity)
        _ = _ := by field_simp
    have hcount' := mul_le_mul_of_nonneg_left hcnt hN.le
    rw [show N n*(n:ℝ)⁻¹ = (N n)⁻¹ by rw [← hN2]; field_simp] at hcount'
    have hlin : |f*(N n*(t-c))+N n*(ecdf s n ω c-τ)| ≤
      N n*|ecdf s n ω t-τ|+N n*|ecdfIncrement s n ω c t|+N n*|e| := by
      rw [show f*(N n*(t-c))+N n*(ecdf s n ω c-τ) =
        N n*((ecdf s n ω t-τ)-ecdfIncrement s n ω c t-e) by
          unfold ecdfIncrement e; rw [hτ]; ring, abs_mul,abs_of_pos hN]
      have h := (abs_sub (ecdf s n ω t-τ-ecdfIncrement s n ω c t) e).trans
        (add_le_add_left (abs_sub (ecdf s n ω t-τ) (ecdfIncrement s n ω c t)) |e|)
      exact (mul_le_mul_of_nonneg_left h hN.le).trans_eq (by ring)
    have htotal := hlin.trans (add_le_add (add_le_add hcount' hinc') hE)
    change ε ≤ |f*(N n*(t-c))+N n*(ecdf s n ω c-τ)-0| at hfail
    rw [sub_zero] at hfail
    change (N n)⁻¹ < ε/4 at hsm
    exact (not_lt_of_ge hfail) (htotal.trans_lt (by linarith only [hsm,hε]))
  apply le_of_lt
  apply (measure_mono hsub).trans_lt
  apply (measure_union_le _ _).trans_lt
  simpa only [ENNReal.add_halves] using ENNReal.add_lt_add htail hbad


/-- The Gaussian limit of the empirical CDF at the truth, multiplied by
the inverse of the negative population crossing slope. -/
theorem oracle_limit (s : IIDSample P ν) {c τ f : ℝ} (hf : 0<f)
    (hτ : ν.real (Iic c) = τ) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ -f⁻¹*Real.sqrt (n:ℝ)*(ecdf s n ω c-τ))
      atTop id (fun _ ↦ P) (gaussianReal 0 (τ*(1-τ)/f^2).toNNReal) := by
  let g := (Iic c).indicator (fun _ : ℝ ↦ (1:ℝ))
  let X i := g ∘ s.obs i
  have hg : Measurable g := measurable_const.indicator measurableSet_Iic
  have hG : MemLp g 2 ν := (memLp_const _).indicator measurableSet_Iic.nullMeasurableSet
  have hmean : (∫ x,g x ∂ν)=τ := by
    unfold g
    rw [integral_indicator measurableSet_Iic,integral_const]
    simpa [measureReal_def] using hτ
  have hsq : (fun x ↦ g x^2)=g := by
    funext x; by_cases hx : x∈Iic c <;> simp [g,hx]
  have hmX : (∫ ω,X 0 ω ∂P)=τ :=
    ((s.law 0).integral_comp hg.aestronglyMeasurable).trans hmean
  have hvX : Var[X 0;P] = τ*(1-τ) := by
    rw [variance_eq_sub ((s.law 0).memLp_comp hG),hmX]
    have he : (∫ ω,(X 0 ω)^2 ∂P)=τ := by
      calc
        _ = (∫ x,g x^2 ∂ν) := (s.law 0).integral_comp (hg.pow_const 2).aestronglyMeasurable
        _ = _ := by rw [hsq,hmean]
    change (∫ ω, (X 0 ω)^2 ∂P) - τ^2 = _
    rw [he]; ring
  have hY : HasLaw id (gaussianReal 0 Var[X 0;P].toNNReal)
      (gaussianReal 0 (τ*(1-τ)).toNNReal) := hvX ▸ HasLaw.id
  have h := tendstoInDistribution_inv_sqrt_mul_sum_sub hY ((s.law 0).memLp_comp hG)
    (s.independent.comp (fun _ ↦ g) (fun _ ↦ hg)) (fun i ↦ (s.identDistrib i 0).comp hg)
  rw [hmX] at h
  let z := fun x : ℝ ↦ -f⁻¹*x
  have hz : Continuous z := by unfold z; fun_prop
  have hclt := h.continuous_comp hz
  have hmap : (gaussianReal 0 (τ*(1-τ)).toNNReal).map z =
      gaussianReal 0 (τ*(1-τ)/f^2).toNNReal := by
    unfold z
    rw [gaussianReal_map_const_mul,mul_zero]
    congr 1
    apply NNReal.eq
    have hv : 0 ≤ τ*(1-τ) := hvX ▸ variance_nonneg _ _
    simp only [NNReal.coe_mul,Real.coe_toNNReal _ hv,Real.coe_toNNReal _ (div_nonneg hv (sq_nonneg f))]
    change (-f⁻¹)^2*(τ*(1-τ)) = τ*(1-τ)/f^2
    field_simp
  have hZ : TendstoInDistribution
      (fun (n : ℕ) ω ↦ z ((Real.sqrt (n:ℝ))⁻¹*((∑ i ∈ Finset.range n,X i ω)-(n:ℝ)*τ)))
      atTop id (fun _ ↦ P) (gaussianReal 0 (τ*(1-τ)/f^2).toNNReal) := by
    refine ⟨hclt.forall_aemeasurable,aemeasurable_id,?_⟩
    simpa only [Measure.map_id,hmap,Function.comp_id,Function.comp_def,id_eq] using hclt.tendsto
  apply hZ.congr
  · intro n
    apply ae_of_all
    intro ω
    by_cases hn : n=0
    · subst n; simp [z]
    have hN : 0<Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr (Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn))
    have hN2 := Real.sq_sqrt (Nat.cast_nonneg (α:=ℝ) n)
    unfold z ecdf Endpoint.Triang.countSet
    change -f⁻¹*((Real.sqrt (n:ℝ))⁻¹*((∑ i ∈ Finset.range n,g (s.obs i ω))-(n:ℝ)*τ)) =
      -f⁻¹*Real.sqrt (n:ℝ)*((n:ℝ)⁻¹*(∑ i ∈ Finset.range n,g (s.obs i ω))-τ)
    rw [← hN2,Real.sqrt_sq hN.le]; field_simp
  · exact ae_of_all _ fun _ ↦ rfl

theorem mle_limit (s : IIDSample P ν) (m : EstimatorSequence Ω ℝ) {c τ f L : ℝ}
    (hm : Fits s m τ)
    (hcross : ∀ ε > 0, ν.real (Iic (c-ε)) < τ ∧ τ < ν.real (Iic (c+ε)))
    (hf : 0<f) (hL : 0≤L)
    (hF : ∀ x y : ℝ, x≤y → ν.real (Iic y)-ν.real (Iic x)≤L*(y-x))
    (hτ : ν.real (Iic c) = τ)
    (hder : ∀ ε>0, ∃ δ>0, ∀ t, |t-c|<δ →
      |ν.real (Iic t)-τ-f*(t-c)|≤ε*|t-c|) :
    Consistent P m.estimate c ∧ TendstoInDistribution (rootNError m.estimate c)
      atTop id (fun _ ↦ P) (gaussianReal 0 (τ*(1-τ)/f^2).toNNReal) := by
  have hc := consistent s m hm hcross
  obtain ⟨ρ,hρ,hρder⟩ := hder (f/2) (by positivity)
  have hlower (t : ℝ) (ht : |t-c|<ρ) : (f/2)*|t-c| ≤ |ν.real (Iic t)-τ| := by
    have h := abs_sub_le (f*(t-c)) (ν.real (Iic t)-τ) 0
    have h' := hρder t ht
    rw [sub_zero,sub_zero,abs_mul,abs_of_pos hf,abs_sub_comm (f*(t-c))] at h
    nlinarith only [h,h']
  have ht := tight s m hm hc (show 0<f/2 by positivity) hρ hL hF hlower
  have hlin := linearization s m hm hc ht hf hL hF hτ hder
  refine ⟨hc,?_⟩
  apply limit_of_sub_tendstoInMeasure (oracle_limit s hf hτ)
  · intro n
    exact (measurable_const.mul ((m.measurable_estimate n).sub_const c)).aemeasurable
  · rw [tendstoInMeasure_iff_norm] at hlin ⊢
    intro ε hε
    apply (hlin (f*ε) (mul_pos hf hε)).congr'
    apply Eventually.of_forall
    intro n
    apply congrArg P
    ext ω
    simp only [mem_ofPred_eq,sub_zero,Real.norm_eq_abs]
    have he : f*(rootNError m.estimate c n ω -
        -f⁻¹*Real.sqrt (n:ℝ)*(ecdf s n ω c-τ)) =
        f*rootNError m.estimate c n ω+Real.sqrt (n:ℝ)*(ecdf s n ω c-τ) := by field_simp; ring
    rw [← he,abs_mul,abs_of_pos hf,mul_le_mul_iff_right₀ hf]

end Asymptotics.QuantileCrossing
end
