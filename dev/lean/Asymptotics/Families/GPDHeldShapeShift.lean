module

public import Asymptotics.Endpoint.GPDHeld
import all Asymptotics.Endpoint.GPDJoint
public import Asymptotics.Endpoint.GPDHeldJump
public import Asymptotics.Endpoint.PowerBetaGaussian
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics
import Mathlib.Algebra.Order.Chebyshev

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.Endpoint.GPDJoint

/-- Moving the threshold from zero to m changes the physical endpoint of
the held-shape fit by at most (alpha-1)*m, uniformly in the sample. This
uses the full endpoint score equation rather than a local Hessian. -/
theorem root_shift_bound {n : ℕ} (hn : 0<n) {α m b e : ℝ} (hα : 1<α)
    (x : Fin n → ℝ) (hm : 0≤m) (hx : ∀ i, m≤x i)
    (hb : ∀ i, x i<b) (he : ∀ i, x i<e)
    (hB : endpointScore α x b=0)
    (hE : endpointScore α (fun i ↦ x i-m) (e-m)=0) :
    0≤b-e ∧ b-e≤(α-1)*m := by
  have hnr : 0<(n:ℝ) := by exact_mod_cast hn
  have hbpos : 0<b := hm.trans_lt ((hx ⟨0,hn⟩).trans_lt (hb ⟨0,hn⟩))
  have hemp : 0<e-m := sub_pos.mpr ((hx ⟨0,hn⟩).trans_lt (he ⟨0,hn⟩))
  let f (i : Fin n) := (b-x i)⁻¹
  let g (i : Fin n) := (e-x i)⁻¹
  have hf (i : Fin n) : 0<f i := inv_pos.mpr (sub_pos.mpr (hb i))
  have hg (i : Fin n) : 0<g i := inv_pos.mpr (sub_pos.mpr (he i))
  have hsumB : b*(∑ i,f i)=(n:ℝ)*α/(α-1) := by
    have hh (i : Fin n) : x i/(b-x i)=b*f i-1 := by
      dsimp [f]; field_simp [(sub_pos.mpr (hb i)).ne']; ring
    unfold endpointScore at hB
    simp_rw [hh,Finset.sum_sub_distrib,← Finset.mul_sum,Finset.sum_const,
      Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,mul_one] at hB
    apply (eq_div_iff (sub_pos.mpr hα).ne').mpr
    nlinarith only [hB]
  have hsumE : (e-m)*(∑ i,g i)=(n:ℝ)*α/(α-1) := by
    have hh (i : Fin n) : (x i-m)/((e-m)-(x i-m))=(e-m)*g i-1 := by
      rw [show e-m-(x i-m)=e-x i by ring]
      dsimp [g]; field_simp [(sub_pos.mpr (he i)).ne']; ring
    unfold endpointScore at hE
    simp only at hE
    simp_rw [hh,Finset.sum_sub_distrib,← Finset.mul_sum,Finset.sum_const,
      Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,mul_one] at hE
    apply (eq_div_iff (sub_pos.mpr hα).ne').mpr
    nlinarith only [hE]
  have hble : e≤b := by
    by_contra! h
    have hsumlt : (∑ i, (x i-m)/(e-x i)) < ∑ i,x i/(b-x i) := by
      have hpos : ∃ i : Fin n, 0<x i := by
        by_contra! hz
        have hz' : ∀ i, x i=0 := fun i ↦ le_antisymm (hz i) (hm.trans (hx i))
        simp [endpointScore,hz',hnr.ne'] at hB
      obtain ⟨i,hi⟩ := hpos
      apply Finset.sum_lt_sum
      · intro j _
        calc
          _ ≤ x j/(e-x j) := div_le_div_of_nonneg_right (by linarith) (sub_nonneg.mpr (he j).le)
          _ ≤ _ := div_le_div_of_nonneg_left (hm.trans (hx j)) (sub_pos.mpr (hb j)) (by linarith)
      · refine ⟨i,Finset.mem_univ _,?_⟩
        calc
          _ ≤ x i/(e-x i) := div_le_div_of_nonneg_right (by linarith) (sub_nonneg.mpr (he i).le)
          _ < _ := div_lt_div_of_pos_left hi (sub_pos.mpr (hb i)) (by linarith)
    have hE' : (α-1)*(∑ i,(x i-m)/(e-x i)) = n := by
      unfold endpointScore at hE
      convert sub_eq_zero.mp hE using 3
      congr 1
      ring
    unfold endpointScore at hB
    have hbad := mul_lt_mul_of_pos_left hsumlt (sub_pos.mpr hα)
    linarith
  refine ⟨sub_nonneg.mpr hble,?_⟩
  have hcheb : (∑ i,f i)*(∑ i,g i) ≤ (n:ℝ)*∑ i,f i*g i := by
    have hmono : MonovaryOn f g (↑(Finset.univ : Finset (Fin n)) : Set (Fin n)) := by
      intro i _ j _ hij
      have hxi : x i≤x j := by
        by_contra! h
        have hh : g j<g i := inv_strictAnti₀ (sub_pos.mpr (he i)) (by linarith)
        exact hh.not_ge hij.le
      exact inv_anti₀ (sub_pos.mpr (hb j)) (by linarith)
    simpa using hmono.sum_mul_sum_le_card_mul_sum
  have hdiff : (∑ i,g i)-(∑ i,f i) = (b-e)*(∑ i,f i*g i) := by
    rw [← Finset.sum_sub_distrib,Finset.mul_sum]
    apply Finset.sum_congr rfl
    intro i _
    dsimp [f,g]
    field_simp [(sub_pos.mpr (hb i)).ne',(sub_pos.mpr (he i)).ne']
    ring
  have hmul := mul_le_mul_of_nonneg_left hcheb (sub_nonneg.mpr hble)
  rw [show (b-e)*((n:ℝ)*∑ i,f i*g i)=(n:ℝ)*((b-e)*∑ i,f i*g i) by ring,
    ← hdiff] at hmul
  have hfac := mul_le_mul_of_nonneg_left hmul (mul_nonneg hbpos.le hemp.le)
  have heq1 : b*(e-m)*((b-e)*((∑ i,f i)*(∑ i,g i))) =
      (b-e)*(b*∑ i,f i)*((e-m)*∑ i,g i) := by ring
  have heq2 : b*(e-m)*((n:ℝ)*((∑ i,g i)-(∑ i,f i))) =
      (n:ℝ)*(b*((e-m)*∑ i,g i)-(e-m)*(b*∑ i,f i)) := by ring
  rw [heq1,heq2,hsumB,hsumE] at hfac
  let K := (n:ℝ)*α/(α-1)
  have hK : 0<K := by dsimp [K]; positivity
  change (b-e)*K*K ≤ (n:ℝ)*(b*K-(e-m)*K) at hfac
  have h' : (b-e)*K ≤ (n:ℝ)*(b-e+m) := by
    apply le_of_mul_le_mul_right _ hK
    calc
      _ ≤ (n:ℝ)*(b*K-(e-m)*K) := hfac
      _ = _ := by ring
  have h'' := mul_le_mul_of_nonneg_right h' (sub_nonneg.mpr hα.le)
  dsimp [K] at h''
  have hcancel : (b-e)*((n:ℝ)*α/(α-1))*(α-1)=(n:ℝ)*α*(b-e) := by
    field_simp [(sub_pos.mpr hα).ne']
  rw [hcancel] at h''
  have hfinal : (n:ℝ)*(b-e) ≤ (n:ℝ)*((α-1)*m) := by nlinarith only [h'']
  exact le_of_mul_le_mul_left hfinal hnr

/-- At fixed negative shape, any actual maximizer over threshold and
width has threshold at the data minimum and satisfies the shifted root
equation. Infeasible zero-product fits cannot be global maximizers. -/
theorem held_shape_stationary {n : ℕ} (hn : 0<n) {α m a M : ℝ} (hα : 1<α)
    (x : Fin n → ℝ) (hx : ∀ i, 0<x i) (ha : 0<a)
    (hM : ∀ i, M≤x i) (hobs : ∃ i, M=x i)
    (hfit : ∀ t b, 0<b →
      fitLikelihood (fun i ↦ x i-t) (unchart b α) ≤
        fitLikelihood (fun i ↦ x i-m) (unchart a α)) :
    m=M ∧ (∀ i,x i<m+a) ∧ endpointScore α (fun i ↦ x i-m) a=0 := by
  obtain ⟨j,_,hj⟩ := Finset.exists_max_image Finset.univ x
    ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  let b := x j+1
  have hb : 0<b := by dsimp [b]; linarith [hx j]
  have hbf (i : Fin n) : x i<b := by dsimp [b]; linarith [hj i (Finset.mem_univ _)]
  have hpos : 0<fitLikelihood (fun i ↦ x i-m) (unchart a α) := by
    apply lt_of_lt_of_le _ (hfit 0 b hb)
    simp only [sub_zero]
    rw [fitLikelihood_chart x hb hα (fun i ↦ (hx i).le) hbf]
    exact Real.exp_pos _
  have hposi (i : Fin n) : 0<density (x i-m) (a/α) (-1/α) := by
    refine lt_of_le_of_ne (density_nonneg _ _ _) ?_
    intro he
    have hz : fitLikelihood (fun i ↦ x i-m) (unchart a α)=0 :=
      Finset.prod_eq_zero (Finset.mem_univ i) he.symm
    linarith
  have hnon (i : Fin n) : 0≤x i-m := by
    by_contra! hh
    have hc := hposi i
    unfold density at hc
    rw [ite_eq_right (fun h ↦ hh.not_ge h.2.1)] at hc
    linarith
  have hf (i : Fin n) : x i-m<a := by
    by_contra! h
    have hh := density_zero_of_contact ha hα (hnon i) h
    linarith [hposi i]
  obtain ⟨k,hk⟩ := hobs
  have hmM : m≤M := by rw [hk]; exact sub_nonneg.mp (hnon k)
  have hm : m=M := by
    by_contra hne
    have hmM' := hmM.lt_of_ne hne
    have hMpos (i : Fin n) : 0≤x i-M := sub_nonneg.mpr (hM i)
    have hMf (i : Fin n) : x i-M<a := by linarith [hf i]
    have hbetter : fitLikelihood (fun i ↦ x i-m) (unchart a α) <
        fitLikelihood (fun i ↦ x i-M) (unchart a α) := by
      apply Finset.prod_lt_prod_of_nonempty₀ (fun i _ ↦ hposi i)
      · intro i _
        change density (x i-m) (a/α) (-1/α)<density (x i-M) (a/α) (-1/α)
        rw [density_chart ha hα (hnon i) (hf i),density_chart ha hα (hMpos i) (hMf i)]
        apply mul_lt_mul_of_pos_left _ (div_pos (by linarith) ha)
        exact Real.rpow_lt_rpow (div_nonneg (sub_nonneg.mpr (hf i).le) ha.le)
          ((div_lt_div_iff_of_pos_right ha).mpr (by linarith)) (sub_pos.mpr hα)
      · exact ⟨⟨0,hn⟩,Finset.mem_univ _⟩
    exact hbetter.not_ge (hfit M a ha)
  have hlocal : IsLocalMax (fun b ↦ jointLog (fun i ↦ x i-m) b α) a := by
    have hfeas : ∀ᶠ b : ℝ in 𝓝 a, ∀ i : Fin n, x i-m<b := by
      rw [Filter.eventually_all]
      intro i
      exact Ioi_mem_nhds (hf i)
    filter_upwards [Ioi_mem_nhds ha,hfeas] with b hb hbf
    have hh := hfit m b hb
    rw [fitLikelihood_chart _ hb hα hnon hbf,fitLikelihood_chart _ ha hα hnon hf] at hh
    exact Real.exp_le_exp.mp hh
  exact ⟨hm,fun i ↦ by linarith [hf i],
    (div_eq_zero_iff.mp (hlocal.hasDerivAt_eq_zero (endpoint_deriv _ ha hf))).resolve_right ha.ne'⟩

/-- A deterministic transfer from the fixed-threshold root to the
maximizer with threshold free. -/
theorem held_shape_endpoint_bound {n : ℕ} (hn : 0<n) {α m a M : ℝ} (hα : 1<α)
    (x : Fin n → ℝ) (hx : ∀ i, 0<x i) (ha : 0<a)
    (hM : ∀ i, M≤x i) (hobs : ∃ i, M=x i)
    (hfit : ∀ t b, 0<b →
      fitLikelihood (fun i ↦ x i-t) (unchart b α) ≤
        fitLikelihood (fun i ↦ x i-m) (unchart a α)) :
    m=M ∧ 0≤fit α x-(m+a) ∧ fit α x-(m+a)≤(α-1)*M := by
  obtain ⟨hm,hf,hr⟩ := held_shape_stationary hn hα x hx ha hM hobs hfit
  have hroot := fit_root hn hα x hx
  have hnM : 0≤M := by obtain ⟨i,hi⟩ := hobs; rw [hi]; exact (hx i).le
  have hr' : endpointScore α (fun i ↦ x i-m) ((m+a)-m)=0 := by
    rw [show m+a-m=a by ring]; exact hr
  have h := root_shift_bound hn hα x (hm ▸ hnM) (hm ▸ hM) hroot.1 hf hroot.2 hr'
  exact ⟨hm,h.1,hm ▸ h.2⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {α : ℝ}

/-- Measurable threshold and width estimators maximizing the globally
defined product at the held shape with probability tending to one. -/
def FreeThresholdHeldShapeFits (s : IIDSample P (powerBetaLaw α))
    (M A : EstimatorSequence Ω ℝ) : Prop :=
  Tendsto (fun n : ℕ ↦ P {ω | ¬ (0<A.estimate n ω ∧
    ∀ t b, 0<b →
      fitLikelihood (fun i : Fin n ↦ s.obs i ω-t) (unchart b α) ≤
        fitLikelihood (fun i : Fin n ↦ s.obs i ω-M.estimate n ω) (unchart (A.estimate n ω) α))})
    atTop (𝓝 0)

omit [IsProbabilityMeasure P] in
theorem held_shape_bound_ae (hα : 1<α) (s : IIDSample P (powerBetaLaw α))
    (M A : EstimatorSequence Ω ℝ) {n : ℕ} (hn : 0<n) :
    ∀ᵐ ω ∂P, (0<A.estimate n ω ∧
    ∀ t b, 0<b →
      fitLikelihood (fun i : Fin n ↦ s.obs i ω-t) (unchart b α) ≤
        fitLikelihood (fun i : Fin n ↦ s.obs i ω-M.estimate n ω) (unchart (A.estimate n ω) α)) →
      M.estimate n ω=Threshold.sampleMin s n ω ∧
      0≤(endpointOracle s).estimate n ω-(M.estimate n ω+A.estimate n ω) ∧
      (endpointOracle s).estimate n ω-(M.estimate n ω+A.estimate n ω)≤(α-1)*Threshold.sampleMin s n ω := by
  have hEq : ∀ᵐ ω ∂P, ∀ i : Fin n,
      s.obs i ω = (s.law i).aemeasurable.mk (s.obs i) ω :=
    ae_all_iff.mpr fun i ↦ (s.law i).aemeasurable.ae_eq_mk
  have hPos : ∀ᵐ ω ∂P, ∀ i : Fin n, 0 < s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    apply (s.law i).ae_iff (by fun_prop) |>.mpr
    filter_upwards [powerBetaLaw_support (show 0 < α by linarith)] with x hx
    exact hx.1
  filter_upwards [hEq,hPos] with ω he hp
  intro hfit
  have hroot : (endpointOracle s).estimate n ω = fit α (fun i : Fin n ↦ s.obs i ω) := by
    change fit α (fun i : Fin n ↦ (s.law i).aemeasurable.mk (s.obs i) ω) = _
    congr 1
    funext i
    exact (he i).symm
  have hne : (Finset.range n).Nonempty := Finset.nonempty_range_iff.mpr hn.ne'
  have hM (i : Fin n) : Threshold.sampleMin s n ω≤s.obs i ω := by
    unfold Threshold.sampleMin
    rw [dite_eq_left hne]
    exact Finset.inf'_le _ (Finset.mem_range.mpr i.isLt)
  have hobs : ∃ i : Fin n, Threshold.sampleMin s n ω=s.obs i ω := by
    obtain ⟨i,hi,hh⟩ := Finset.exists_mem_eq_inf' hne (fun i ↦ s.obs i ω)
    exact ⟨⟨i,Finset.mem_range.mp hi⟩,by simpa [Threshold.sampleMin,hne] using hh⟩
  rw [hroot]
  exact held_shape_endpoint_bound hn hα _ hp hfit.1 hM hobs hfit.2

/-- On every sublinear scale the width and upper endpoint both have the
same error as the fixed-threshold oracle. -/
theorem held_shape_width_error (hα : 1<α) (s : IIDSample P (powerBetaLaw α))
    (M A : EstimatorSequence Ω ℝ) (hfit : FreeThresholdHeldShapeFits s M A)
    (r : ℕ→ℝ) (hr : ∀ᶠ n in atTop, 0≤r n)
    (hr0 : Tendsto (fun n : ℕ ↦ r n/(n:ℝ)) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n ω ↦ r n*(A.estimate n ω-1)-
      r n*((endpointOracle s).estimate n ω-1)) atTop (fun _ ↦ 0) := by
  let := isProbabilityMeasure_expMeasure (show 0<α by linarith)
  have htight := boundedInProbability_of_limit (sample_min_limit hα s)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨R,hR,hRtail⟩ := htight (η/2) (ENNReal.half_pos hη.ne')
  have hsmall : Tendsto (fun n ↦ (r n/(n:ℝ))*α*R) atTop (𝓝 0) := by
    simpa using (hr0.mul_const α).mul_const R
  filter_upwards [eventually_gt_atTop (0:ℕ),hr,hRtail,
    hfit.eventually (Iio_mem_nhds (ENNReal.half_pos hη.ne')),
    hsmall.eventually (Iio_mem_nhds hε)] with n hn hrn htail hbad hsm
  refine (measure_mono_ae (t := {ω | ¬ (0<A.estimate n ω ∧
        ∀ t b, 0<b →
          fitLikelihood (fun i : Fin n ↦ s.obs i ω-t) (unchart b α) ≤
            fitLikelihood (fun i : Fin n ↦ s.obs i ω-M.estimate n ω) (unchart (A.estimate n ω) α))} ∪
        {ω | R<‖(n:ℝ)*Threshold.sampleMin s n ω‖}) ?_).trans_lt
    ((measure_union_le _ _).trans_lt ?_)
  · filter_upwards [held_shape_bound_ae hα s M A hn] with ω hw
    intro hfail
    by_contra hnot
    have hf : 0<A.estimate n ω ∧
        ∀ t b, 0<b →
          fitLikelihood (fun i : Fin n ↦ s.obs i ω-t) (unchart b α) ≤
            fitLikelihood (fun i : Fin n ↦ s.obs i ω-M.estimate n ω) (unchart (A.estimate n ω) α) :=
      not_not.mp (fun h ↦ hnot (Or.inl h))
    obtain ⟨hm,hlo,hhi⟩ := hw hf
    have hmin : 0≤Threshold.sampleMin s n ω := by
      have hh := hhi
      by_contra! hneg
      have hh' := mul_neg_of_pos_of_neg (sub_pos.mpr hα) hneg
      linarith
    have hnR : 0<(n:ℝ) := by exact_mod_cast hn
    have hminR : (n:ℝ)*Threshold.sampleMin s n ω≤R := by
      have hh : ‖(n:ℝ)*Threshold.sampleMin s n ω‖≤R :=
        le_of_not_gt (fun h ↦ hnot (Or.inr h))
      rw [Real.norm_eq_abs,abs_of_nonneg (mul_nonneg hnR.le hmin)] at hh
      exact hh
    have hdiff : |A.estimate n ω-(endpointOracle s).estimate n ω| ≤ α*Threshold.sampleMin s n ω := by
      apply abs_le.mpr
      constructor <;> linarith only [hlo,hhi,hm,hmin]
    have hb : r n*|A.estimate n ω-(endpointOracle s).estimate n ω| < ε := by
      calc
        _ ≤ r n*(α*Threshold.sampleMin s n ω) := mul_le_mul_of_nonneg_left hdiff hrn
        _ = r n/(n:ℝ)*α*((n:ℝ)*Threshold.sampleMin s n ω) := by field_simp
        _ ≤ r n/(n:ℝ)*α*R := mul_le_mul_of_nonneg_left hminR (by positivity)
        _ < ε := hsm
    change ε≤‖r n*(A.estimate n ω-1)-r n*((endpointOracle s).estimate n ω-1)-0‖ at hfail
    rw [sub_zero,← mul_sub,sub_sub_sub_cancel_right,Real.norm_eq_abs,abs_mul,abs_of_nonneg hrn] at hfail
    exact hb.not_ge hfail
  · simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hbad htail

/-- The lower endpoint is estimated on the sample-size scale. -/
theorem held_shape_threshold_limit (hα : 1<α)
    (s : IIDSample P (powerBetaLaw α)) (M A : EstimatorSequence Ω ℝ)
    (hfit : FreeThresholdHeldShapeFits s M A) :
    let := isProbabilityMeasure_expMeasure (show 0<α by linarith)
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n:ℝ)*M.estimate n ω)
      atTop id (fun _ ↦ P) (expMeasure α) := by
  let := isProbabilityMeasure_expMeasure (show 0<α by linarith)
  apply limit_of_sub_tendstoInMeasure (sample_min_limit hα s)
  · intro n
    exact ((M.measurable_estimate n).const_mul _).aemeasurable
  · rw [tendstoInMeasure_iff_norm]
    intro ε hε
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hfit
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    apply measure_mono_ae
    filter_upwards [held_shape_bound_ae hα s M A hn] with ω hw
    intro hfail
    by_contra! hf
    rw [(hw hf).1,sub_self,sub_zero,norm_zero] at hfail
    exact hε.not_ge hfail

theorem fractional_rate_sublinear (hα : 1<α) :
    Tendsto (fun n : ℕ ↦ endpointScale α n/(n:ℝ)) atTop (𝓝 0) := by
  have h : 0<1-α⁻¹ := sub_pos.mpr (inv_lt_one_of_one_lt₀ hα)
  apply ((tendsto_rpow_neg_atTop h).comp tendsto_natCast_atTop_atTop).congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  change (n:ℝ)^(-(1-α⁻¹)) = endpointScale α n/(n:ℝ)
  rw [show -(1-α⁻¹)=α⁻¹-1 by ring,Real.rpow_sub hnR,Real.rpow_one,endpointScale]

theorem critical_rate_sublinear :
    Tendsto (fun n : ℕ ↦ criticalRate n/(n:ℝ)) atTop (𝓝 0) := by
  have h : Tendsto (fun x : ℝ ↦ Real.log x/x) atTop (𝓝 0) := by
    simpa using (Real.tendsto_pow_log_div_mul_add_atTop 1 0 1 one_ne_zero)
  have ht := (h.comp tendsto_natCast_atTop_atTop).sqrt
  simp only [Real.sqrt_zero] at ht
  apply ht.congr'
  filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
  have hnR : 0<(n:ℝ) := by positivity
  have hn1 : (1:ℝ)<n := by exact_mod_cast hn
  change Real.sqrt (Real.log (n:ℝ)/(n:ℝ)) = criticalRate n/(n:ℝ)
  rw [Real.sqrt_div (Real.log_nonneg hn1.le),criticalRate,Real.sqrt_mul hnR.le]
  have hs := Real.sq_sqrt hnR.le
  field_simp [(Real.sqrt_pos.mpr hnR).ne']
  rw [hs]

/-- For a free lower threshold and held fractional negative shape,
the width has the same Poisson limit as the fixed-threshold oracle. -/
theorem held_shape_fractional_width_limit (hα : 1<α) (h2 : α<2)
    (s : IIDSample P (powerBetaLaw α)) (M A : EstimatorSequence Ω ℝ)
    (hfit : FreeThresholdHeldShapeFits s M A) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n ω ↦ endpointScale α n*(A.estimate n ω-1))
      atTop (poissonRoot α) (fun _ ↦ P) (poissonLaw α) := by
  let := poissonLaw_probability α
  apply limit_of_sub_tendstoInMeasure (endpointOracle_limit hα h2 s)
  · intro n
    exact ((A.measurable_estimate n).sub_const 1 |>.const_mul _).aemeasurable
  · exact held_shape_width_error hα s M A hfit _ (Eventually.of_forall fun n ↦ Real.rpow_nonneg (Nat.cast_nonneg n) _) (fractional_rate_sublinear hα)

/-- The analogous critical Gaussian width limit. -/
theorem held_shape_critical_width_limit
    (s : IIDSample P (powerBetaLaw 2)) (M A : EstimatorSequence Ω ℝ)
    (hfit : FreeThresholdHeldShapeFits s M A) :
    TendstoInDistribution (fun n ω ↦ criticalRate n*(A.estimate n ω-1))
      atTop id (fun _ ↦ P) (gaussianReal 0 1) := by
  apply limit_of_sub_tendstoInMeasure (critical_endpointOracle_limit s)
  · intro n
    exact ((A.measurable_estimate n).sub_const 1 |>.const_mul _).aemeasurable
  · exact held_shape_width_error (by norm_num) s M A hfit _
      (Eventually.of_forall fun n ↦ Real.sqrt_nonneg _) critical_rate_sublinear

end Asymptotics.Endpoint.GPDJoint
end
