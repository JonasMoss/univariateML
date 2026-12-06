module

public import Asymptotics.Families.InvTrGamma
public import UnivariateML.Family.AllFreeGenGamma
import Mathlib.Analysis.Calculus.Deriv.Slope
import Mathlib.NumberTheory.Harmonic.GammaDeriv
public import Mathlib.NumberTheory.Harmonic.EulerMascheroni

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.GammaPowerLayer

/-- Log-gamma normalization in the physical endpoint chart. -/
noncomputable def normalizer (k : ℝ) := -log (Gamma (1+k))

theorem trgamma_split {k b s : ℝ} (hk : 0 < k) (hb : 0 < b) (hs : 0 < s)
    (y : ℝ) :
    TrGamma.logDensity y (WithLp.toLp 2 ![k,b,s]) =
      log (k*b) + k*b*(y-log s) + normalizer k - exp (b*(y-log s)) := by
  change log b-log (Gamma k)-UnivariateML.TransformedGamma.loss k (b*(y-log s)) = _
  unfold normalizer UnivariateML.TransformedGamma.loss
  rw [add_comm 1 k, Gamma_add_one hk.ne', log_mul hk.ne' (Gamma_pos_of_pos hk).ne',
    log_mul hk.ne' hb.ne']
  ring

/-- In the Prentice coordinates the nominal location is displaced from the
physical soft endpoint by (k/A) log k. This matters at n scale. -/
theorem gengamma_split {k A ε : ℝ} (hk : 0 < k) (hA : 0 < A) (hε : |ε| = 1)
    (μ y : ℝ) :
    UnivariateML.GenGammaTwoPoint.logDensity μ (sqrt k/A) (ε/sqrt k) y =
      log A + A*ε*(y-μ) + k*log k + normalizer k -
      k*exp (A*ε*(y-μ)/k) := by
  have hs := sqrt_pos.mpr hk
  have he : ε ≠ 0 := by intro h; simp [h] at hε
  have he2 : ε^2=1 := by rw [← sq_abs,hε,one_pow]
  have hk' : 1/(ε/sqrt k)^2=k := by
    rw [div_pow,he2,sq_sqrt hk.le,div_div_eq_mul_div]; simp
  have hw : ε/sqrt k/(sqrt k/A)*(y-μ)=A*ε*(y-μ)/k := by
    field_simp [hs.ne', hA.ne', hk.ne']
    rw [sq_sqrt hk.le]; ring
  have hr : |ε/sqrt k|/(sqrt k/A)=A/k := by
    rw [abs_div,hε,abs_of_pos hs]
    field_simp [hs.ne', hA.ne', hk.ne']
    rw [sq_sqrt hk.le]
  rw [UnivariateML.GenGammaTwoPoint.logDensity, if_neg (div_ne_zero he hs.ne'),hk',hw,hr]
  unfold normalizer
  rw [add_comm 1 k,Gamma_add_one hk.ne',log_mul hk.ne' (Gamma_pos_of_pos hk).ne',
    log_div hA.ne' hk.ne']
  field_simp
  ring

theorem shifted_penalty {k A : ℝ} (hk : 0 < k) (hA : 0 < A) (ε μ y : ℝ) :
    k*exp (A*ε*(y-μ)/k) =
      exp (log k + A*ε*(y-μ)/k) := by
  rw [exp_add,exp_log hk]

/-- For a held Prentice location the normalization itself is strictly
negative throughout a sufficiently small shape collar. -/
theorem held_normalizer_negative :
    ∀ᶠ k : ℝ in 𝓝[>] 0, k*log k + normalizer k < 0 := by
  have hd : HasDerivAt (fun k : ℝ ↦ log (Gamma (1+k)))
      (deriv Gamma 1) 0 := by
    have h₁ : HasDerivAt (fun k : ℝ ↦ 1+k) 1 0 := by simpa using (hasDerivAt_id (0:ℝ)).const_add 1
    have h₂ : HasDerivAt Gamma (deriv Gamma 1) ((fun k : ℝ ↦ 1+k) 0) := by
      simpa using (hasDerivAt_Gamma_of_pos (s:=1) one_pos).differentiableAt.hasDerivAt
    have h := (h₂.comp 0 h₁).log (by simp [Gamma_one])
    simpa [Function.comp_def,Gamma_one] using h
  have hs := hd.tendsto_slope
  have hq : Tendsto (fun k : ℝ ↦ log (Gamma (1+k))/k) (𝓝[>] 0)
      (𝓝 (deriv Gamma 1)) := by
    refine (hs.mono_left (nhdsWithin_mono _ (fun x hx ↦ ?_))).congr' ?_
    · exact ne_of_gt (show 0<x from hx)
    · filter_upwards [self_mem_nhdsWithin] with k (hk : 0<k)
      simp [slope, Gamma_one, div_eq_mul_inv, mul_comm]
  have hl : Tendsto log (𝓝[>] (0:ℝ)) atBot := tendsto_log_nhdsGT_zero
  filter_upwards [hq.eventually (Ioi_mem_nhds (show deriv Gamma 1-1 < deriv Gamma 1 by linarith)),
    hl.eventually (eventually_lt_atBot (deriv Gamma 1-1)),self_mem_nhdsWithin]
    with k hq hl (hk : 0<k)
  have h : log k < log (Gamma (1+k))/k := lt_trans hl hq
  have hh := (lt_div_iff₀ hk).1 h
  unfold normalizer
  linarith

theorem held_gengamma_bulk :
    ∀ᶠ k : ℝ in 𝓝[>] 0, ∀ A ε μ y : ℝ, 0<A → |ε|=1 →
      UnivariateML.GenGammaTwoPoint.logDensity μ (sqrt k/A) (ε/sqrt k) y <
        log A+A*ε*(y-μ) := by
  filter_upwards [held_normalizer_negative,self_mem_nhdsWithin] with k hk (hkpos : 0<k)
  intro A ε μ y hA hε
  rw [gengamma_split hkpos hA hε]
  linarith [mul_pos hkpos (exp_pos (A*ε*(y-μ)/k))]

theorem invtrgamma_split {k b s : ℝ} (hk : 0 < k) (hb : 0 < b) (hs : 0 < s)
    (y : ℝ) :
    InvTrGamma.logDensity y (WithLp.toLp 2 ![k,b,s]) =
      log (k*b) - k*b*(y-log s) + normalizer k - exp (-b*(y-log s)) := by
  rw [InvTrGamma.logDensity_eq_flip]
  change TrGamma.logDensity (-y) (WithLp.toLp 2 ![k,b,s⁻¹]) = _
  rw [trgamma_split hk hb (inv_pos.mpr hs),log_inv]
  congr 1 <;> ring

/-- The endpoint profile is explicit, even on the layer scale. -/
noncomputable def layerSum {n : ℕ} (y : Fin n → ℝ) (M b : ℝ) :=
    ∑ i, exp (b*(y i-M))

noncomputable def profileEndpoint {n : ℕ} (y : Fin n → ℝ) (M b k : ℝ) :=
    M + log (layerSum y M b / ((n:ℝ)*k))/b

noncomputable def kernel (k b v y : ℝ) :=
    log (k*b)+k*b*(y-v)+normalizer k-exp (b*(y-v))

theorem kernel_profile {n : ℕ} (hn : 0<n) (y : Fin n → ℝ) (M : ℝ)
    {b k : ℝ} (hb : 0<b) (hk : 0<k) (v : ℝ) :
    let v₀ := profileEndpoint y M b k
    (∑ i,kernel k b v (y i)) ≤ ∑ i,kernel k b v₀ (y i) := by
  intro v₀
  have hN : 0<(n:ℝ) := by exact_mod_cast hn
  have hR : 0<layerSum y M b := Finset.sum_pos (fun i _ ↦ exp_pos _)
    ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  have hsum (v : ℝ) : ∑ i,exp (b*(y i-v)) = exp (b*(M-v))*layerSum y M b := by
    unfold layerSum
    rw [Finset.mul_sum]
    apply Finset.sum_congr rfl
    intro i _
    rw [← exp_add]
    congr 1
    ring
  have hf : exp (b*(M-v₀))*layerSum y M b=(n:ℝ)*k := by
    unfold v₀ profileEndpoint
    rw [show b*(M-(M+log (layerSum y M b / ((n:ℝ)*k))/b)) =
      -log (layerSum y M b / ((n:ℝ)*k)) by field_simp; ring,
      exp_neg,exp_log (div_pos hR (mul_pos hN hk))]
    field_simp
  have hsum' : exp (b*(M-v))*layerSum y M b =
      exp (b*(v₀-v))*((n:ℝ)*k) := by
    rw [← hf,← mul_assoc,← exp_add]
    congr 2
    ring
  have hdiff : ∑ i,(y i-v) = (∑ i,y i)-(n:ℝ)*v := by
    simp [Finset.sum_sub_distrib,nsmul_eq_mul]
  have hdiff₀ : ∑ i,(y i-v₀) = (∑ i,y i)-(n:ℝ)*v₀ := by
    simp [Finset.sum_sub_distrib,nsmul_eq_mul]
  unfold kernel
  simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib,Finset.sum_const,
    Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum]
  rw [hsum,hsum, hf,hsum']
  have h := mul_le_mul_of_nonneg_right (Real.add_one_le_exp (b*(v₀-v)))
    (mul_pos hN hk).le
  linarith

/-- Exact location-profile value relative to the sharp endpoint M.
It is the layer sum, not the sample minimum alone, that enters. -/
theorem profile_value {n : ℕ} (hn : 0<n) (y : Fin n → ℝ) (M : ℝ)
    {b k : ℝ} (hb : 0<b) (hk : 0<k) :
    let v₀ := profileEndpoint y M b k
    (∑ i,kernel k b v₀ (y i)) -
      (∑ i, (log (k*b)+k*b*(y i-M))) =
    (n:ℝ)*normalizer k -
      (n:ℝ)*k*log (layerSum y M b / ((n:ℝ)*k))-(n:ℝ)*k := by
  intro v₀
  have hN : 0<(n:ℝ) := by exact_mod_cast hn
  have hR : 0<layerSum y M b := Finset.sum_pos (fun i _ ↦ exp_pos _)
    ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  have hsum : ∑ i,exp (b*(y i-v₀)) = (n:ℝ)*k := by
    have h : ∑ i,exp (b*(y i-v₀)) = exp (b*(M-v₀))*layerSum y M b := by
      unfold layerSum
      rw [Finset.mul_sum]
      apply Finset.sum_congr rfl
      intro i _
      rw [← exp_add]
      congr 1
      ring
    rw [h]
    unfold v₀ profileEndpoint
    rw [show b*(M-(M+log (layerSum y M b / ((n:ℝ)*k))/b)) =
      -log (layerSum y M b / ((n:ℝ)*k)) by field_simp; ring,
      exp_neg,exp_log (div_pos hR (mul_pos hN hk))]
    field_simp
  unfold kernel
  simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib,Finset.sum_const,
    Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum,hsum]
  dsimp [v₀,profileEndpoint]
  field_simp
  ring

/-- The physical log endpoint is the location plus epsilon times the
log-shape displacement. Both signs use the same soft upper kernel. -/
theorem gengamma_physical_shift {k A ε : ℝ} (hk : 0<k) (hA : 0<A) (hε : |ε|=1)
    (μ y : ℝ) :
    UnivariateML.GenGammaTwoPoint.logDensity μ (sqrt k/A) (ε/sqrt k) y =
      kernel k (A/k) (ε*μ-k/A*log k) (ε*y) := by
  rw [gengamma_split hk hA hε]
  unfold kernel
  have h₁ : k*(A/k)=A := by field_simp
  rw [h₁,shifted_penalty hk hA]
  have h₂ : A/k*(ε*y-(ε*μ-k/A*log k))=log k+A*ε*(y-μ)/k := by field_simp; ring
  rw [h₂]
  field_simp
  ring

theorem normalizer_deriv :
    HasDerivAt normalizer eulerMascheroniConstant 0 := by
  have h₁ : HasDerivAt (fun k : ℝ ↦ 1+k) 1 0 := by
    simpa using (hasDerivAt_id (0:ℝ)).const_add 1
  have h₂ : HasDerivAt Gamma (-eulerMascheroniConstant) ((fun k : ℝ ↦ 1+k) 0) := by
    simpa using hasDerivAt_Gamma_one
  have h := ((h₂.comp 0 h₁).log (by simp [Gamma_one])).neg
  have hEq : normalizer = -(fun y : ℝ ↦ log (Gamma (1+y))) := rfl
  rw [hEq]
  simpa [Function.comp_def,Gamma_one] using h

theorem normalizer_ratio :
    Tendsto (fun k : ℝ ↦ normalizer k/k) (𝓝[>] 0)
      (𝓝 eulerMascheroniConstant) := by
  refine (normalizer_deriv.tendsto_slope.mono_left (nhdsWithin_mono _ (fun x hx ↦ ?_))).congr' ?_
  · exact ne_of_gt (show 0<x from hx)
  · filter_upwards [self_mem_nhdsWithin] with k (hk : 0<k)
    simp [normalizer,slope,Gamma_one,div_eq_mul_inv,mul_comm]

theorem contact_ratio {d A : ℝ} (hd : 0<d) (hA : 0<A) :
    Tendsto (fun k : ℝ ↦ exp (-A*d/k)/k) (𝓝[>] 0) (𝓝 0) := by
  have h := (tendsto_pow_mul_exp_neg_atTop_nhds_zero 1).comp
    ((tendsto_inv_nhdsGT_zero.const_mul_atTop (mul_pos hA hd)))
  have h' := h.const_mul ((A*d)⁻¹)
  refine (show Tendsto _ _ (𝓝 (0:ℝ)) from by simpa using h').congr' ?_
  filter_upwards [self_mem_nhdsWithin] with k (hk : 0<k)
  change d⁻¹*A⁻¹*(A*d*k⁻¹*exp (-(A*d*k⁻¹)))=exp (-A*d/k)/k
  rw [show -A*d/k = -(A*d*k⁻¹) by ring]
  field_simp

/-- For a strictly interior observation, the physical held-endpoint
gamma layer has positive first-order gain. This is opposite to the
held Prentice-location collar. -/
theorem held_physical_gain {d A : ℝ} (hd : 0<d) (hA : 0<A) :
    ∀ᶠ k : ℝ in 𝓝[>] 0, 0<normalizer k-exp (-A*d/k) := by
  have h := normalizer_ratio.sub (contact_ratio hd hA)
  have hγ : 0<eulerMascheroniConstant := by
    linarith [one_half_lt_eulerMascheroniConstant]
  filter_upwards [h.eventually (Ioi_mem_nhds (by simpa using hγ : 0<eulerMascheroniConstant-0)),
    self_mem_nhdsWithin] with k hk (hkpos : 0<k)
  have h₀ : 0<normalizer k/k-exp (-A*d/k)/k := hk
  rw [← sub_div] at h₀
  exact (div_pos_iff_of_pos_right hkpos).mp h₀

end Asymptotics.GammaPowerLayer
