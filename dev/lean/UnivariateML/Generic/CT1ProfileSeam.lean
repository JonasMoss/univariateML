module

public import UnivariateML.Family.GBTTrGamma
public import UnivariateML.Generic.GG4ScoreGap

/-! The normal-limit value of the fitted profile under joint perturbations
of the sample and power, given convergence of the scaled cumulant. -/

@[expose] public section

namespace UnivariateML.CT1ProfileSeam

open Real Set Filter
open scoped Topology

private noncomputable def peak (k : ℝ) : ℝ :=
  (k - 1/2)*log k-k-log (Gamma k)

private theorem peak_limit : Tendsto peak atTop (𝓝 (-log (2*π)/2)) := by
  let f := GenGammaTwoPoint.sampleLogLik (fun _ : Fin 1 ↦ (1 : ℝ))
  let z (k : ℝ) : ℝ × ℝ × ℝ := (0,1,(sqrt k)⁻¹)
  have hQ := tendsto_inv_atTop_zero.comp tendsto_sqrt_atTop
  have hZ : Tendsto z atTop (𝓝 ((0,1,0) : ℝ × ℝ × ℝ)) :=
    tendsto_const_nhds.prodMk_nhds (tendsto_const_nhds.prodMk_nhds hQ)
  have hDom : ((0,1,0) : ℝ × ℝ × ℝ) ∈ GenGammaTwoPoint.domain :=
    show (0 : ℝ) < 1 from one_pos
  have hzDom : ∀ᶠ k in atTop, z k ∈ GenGammaTwoPoint.domain :=
    .of_forall (fun _ ↦ show (0 : ℝ) < 1 from one_pos)
  have h := ((Shape3GenGamma.likelihood_continuous (fun _ : Fin 1 ↦ (1 : ℝ))) _ hDom).tendsto
  have hlim := h.comp (tendsto_nhdsWithin_iff.mpr ⟨hZ,hzDom⟩)
  change Tendsto (f ∘ z) atTop (𝓝 (f (0,1,0))) at hlim
  have heval : f (0,1,0) = -log (2*π)/2 := by
    simp [f,GenGammaTwoPoint.sampleLogLik,GenGammaTwoPoint.logDensity,neg_div]
  rw [heval] at hlim
  apply hlim.congr'
  filter_upwards [eventually_gt_atTop (0 : ℝ)] with k hk
  have hs := sqrt_pos.mpr hk
  have he : 1/((sqrt k)⁻¹)^2=k := by
    rw [inv_pow,div_inv_eq_mul,sq_sqrt hk.le,one_mul]
  simp only [Function.comp_def,f,z,GenGammaTwoPoint.sampleLogLik,Fin.sum_univ_one,
    Nat.cast_one,div_one,GenGammaTwoPoint.logDensity,ite_eq_right (inv_ne_zero hs.ne'),
    log_one,sub_zero,mul_zero,exp_zero,sub_self,log_inv,log_sqrt hk.le,he,
    abs_of_pos (inv_pos.mpr hs),peak]
  ring

private theorem gap_pos {k : ℝ} (hk : 0 < k) : 0 < Gamma.scoreGap k := by
  have hnonneg : 0 ≤ Gamma.scoreGap (k+1) := by
    apply le_of_tendsto Gamma.scoreGap_tendsto_atTop
    filter_upwards [eventually_ge_atTop (k+1)] with t ht
    have hk' : 0 < k+1 := by positivity
    exact Gamma.scoreGap_strictAnti.antitoneOn hk' (hk'.trans_le ht) ht
  exact hnonneg.trans_lt (Gamma.scoreGap_strictAnti hk
    (by positivity : 0 < k+1) (lt_add_one k))

/-- Joint zero-power limit with a positive variance and a nuisance shape
satisfying the score equation. This allows the gap and mean to vary
simultaneously with the power. -/
theorem profile_limit {α : Type*} {l : Filter α} {p k K m : α → ℝ}
    {V M : ℝ} (hV : 0 < V)
    (hp : Tendsto p l (𝓝 0)) (hp' : ∀ᶠ a in l, 0 < p a)
    (hk : ∀ᶠ a in l, 0 < k a) (hs : ∀ᶠ a in l, Gamma.scoreGap (k a) = K a)
    (hK : Tendsto (fun a ↦ K a/(p a)^2) l (𝓝 (V/2)))
    (hm : Tendsto m l (𝓝 M)) :
    Tendsto (fun a ↦ log (p a)-m a+k a*log (k a)-k a-log (Gamma (k a))-k a*K a)
      l (𝓝 (-log (2*π)/2-log V/2-1/2-M)) := by
  have hK0 : Tendsto K l (𝓝 0) := by
    have h := hK.mul (hp.pow 2)
    simp only [zero_pow (by decide : 2 ≠ 0),mul_zero] at h
    apply h.congr'
    filter_upwards [hp'] with a ha
    exact div_mul_cancel₀ _ (pow_ne_zero _ ha.ne')
  have hktop : Tendsto k l atTop := by
    apply tendsto_atTop.2
    intro b
    let B := max 1 b
    have hB : 0 < B := one_pos.trans_le (le_max_left _ _)
    filter_upwards [hk,hs,hK0.eventually (Iio_mem_nhds (gap_pos hB))] with a ha he hka
    apply (le_max_right _ _).trans
    by_contra! hlt
    exact (show K a < Gamma.scoreGap B from hka).not_ge
      (he ▸ Gamma.scoreGap_strictAnti.antitoneOn ha hB hlt.le)
  have h_ki := tendsto_inv_atTop_zero.comp hktop
  have hC : Tendsto (fun a ↦ k a*K a) l (𝓝 (1/2)) := by
    let b (a : α) := (k a)⁻¹
    have hlo : Tendsto (fun a ↦ 1/2+b a/12-(b a)^3/120) l (𝓝 (1/2)) := by
      simpa [b] using (tendsto_const_nhds.add (h_ki.div_const 12)).sub
        ((h_ki.pow 3).div_const 120)
    have hhi : Tendsto (fun a ↦ 1/2+b a/12) l (𝓝 (1/2)) := by
      simpa [b] using tendsto_const_nhds.add (h_ki.div_const 12)
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' hlo hhi
    · filter_upwards [hk,hs] with a ha hsa
      have h := mul_le_mul_of_nonneg_left (GG4ScoreGap.gap_bounds ha).1 ha.le
      rw [hsa] at h
      convert h using 1
      dsimp [b]
      field_simp [ha.ne']
      <;> ring
    · filter_upwards [hk,hs] with a ha hsa
      have h := mul_le_mul_of_nonneg_left (GG4ScoreGap.gap_bounds ha).2 ha.le
      rw [hsa] at h
      convert h using 1
      dsimp [b]
      field_simp [ha.ne']
      <;> ring
  have h := ((((peak_limit.comp hktop).sub ((hK.log (by positivity)).div_const 2)).add
    ((hC.log (by norm_num)).div_const 2)).sub hC).sub hm
  have he : log (V/2)/2-log (1/2)/2=log V/2 := by
    rw [log_div hV.ne' two_ne_zero,log_div one_ne_zero two_ne_zero,log_one]
    ring
  rw [show -log (2*π)/2-log (V/2)/2+log (1/2)/2-1/2-M =
    -log (2*π)/2-log V/2-1/2-M by linarith only [he]] at h
  apply h.congr'
  filter_upwards [hp',hk,hK.eventually (Ioi_mem_nhds (show 0 < V/2 by positivity))]
      with a ha hka hQa
  have hKa : 0 < K a := (div_pos_iff_of_pos_right (sq_pos_of_pos ha)).mp hQa
  change peak (k a)-log (K a/(p a)^2)/2+log (k a*K a)/2-k a*K a-m a = _
  rw [log_div hKa.ne' (pow_ne_zero _ ha.ne'),log_pow,log_mul hka.ne' hKa.ne']
  unfold peak
  push_cast
  ring

end UnivariateML.CT1ProfileSeam

end
