module

public import UnivariateML.Family.SG4Chart
public import UnivariateML.Family.SG3Uniform
public import UnivariateML.Generic.SG4Envelope

set_option linter.style.header false

/-! # SGED with mean and standard deviation held -/

@[expose] public section

open Real Filter Set
open scoped Topology

namespace UnivariateML.SG4HeldMoments

open SG4Chart

noncomputable section

def domain (μ σ : ℝ) : Set Chart := finite ∩ heldMean μ ∩ heldSd σ

def atMoments (μ σ t z : ℝ) : Chart :=
  (centerJoin μ σ t z, sdWidth σ t z, t, z)

private theorem feasible {μ σ t z : ℝ} (hσ : 0 < σ) (ht : t ∈ Ioc (0 : ℝ) 1)
    (hz : z ∈ Ioo (-1 : ℝ) 1) : atMoments μ σ t z ∈ domain μ σ := by
  refine ⟨⟨⟨mem_univ _,sdWidth_pos hσ ht.1.le z,ht,hz⟩,?_⟩,?_⟩
  · change centerJoin μ σ t z+moment 2 t*z*sdWidth σ t z = μ
    unfold centerJoin
    ring
  · exact (heldSd_width (p := atMoments μ σ t z) ht.1.le).mpr rfl

private theorem eps_limit :
    Tendsto (fun j : ℕ ↦ ((j : ℝ)+2)⁻¹) atTop (𝓝 0) :=
  tendsto_inv_atTop_zero.comp
    (tendsto_atTop_add_const_right atTop (2 : ℝ) tendsto_natCast_atTop_atTop)

private theorem eps_bounds (j : ℕ) : ((j : ℝ)+2)⁻¹ ∈ Ioo (0 : ℝ) 1 := by
  have h : (1 : ℝ) < (j : ℝ)+2 := by linarith [Nat.cast_nonneg (α := ℝ) j]
  exact ⟨inv_pos.mpr (zero_lt_one.trans h),inv_lt_one_of_one_lt₀ h⟩

private theorem right_endpoint_strict {μ σ : ℝ} (hσ : 0 < σ) :
    StrictMonoOn (fun t : ℝ ↦ centerJoin μ σ t 1) (Ioi 0) := by
  have h (t : ℝ) (ht : 0 < t) :
      centerJoin μ σ t 1 = μ-σ / sqrt ((4/3)*exp
        (log (Gamma (1+t))+log (Gamma (1+3*t))-2*log (Gamma (1+2*t)))-1) := by
    let K := moment 2 t
    let V := moment 3 t
    let W := dispersion t 1
    have h₁ : 0 < normalizer t := Gamma_pos_of_pos (by positivity)
    have h₂ : 0 < normalizer (2*t) := Gamma_pos_of_pos (by positivity)
    have h₃ : 0 < normalizer (3*t) := Gamma_pos_of_pos (by positivity)
    have hK : 0 < K := div_pos h₂ (mul_pos two_pos h₁)
    have hW : 0 < W := dispersion_pos ht.le 1
    have hWsq : W^2 = 4*(V-K^2) := by
      have hr : 0 ≤ V+(3*V-4*K^2)*(1:ℝ)^2 := by
        by_contra! hn
        have he : W = 0 := sqrt_eq_zero_of_nonpos hn.le
        exact hW.ne' he
      change (sqrt (V+(3*V-4*K^2)*(1:ℝ)^2))^2 = _
      rw [sq_sqrt hr]
      ring
    have hratio : V/K^2 = (4/3)*exp
        (log (Gamma (1+t))+log (Gamma (1+3*t))-2*log (Gamma (1+2*t))) := by
      change V/K^2 = (4/3)*exp
        (log (normalizer t)+log (normalizer (3*t))-2*log (normalizer (2*t)))
      rw [exp_sub,exp_add,exp_log h₁,exp_log h₃,
        show 2*log (normalizer (2*t))=log (normalizer (2*t)^2) by simp [log_pow],
        exp_log (sq_pos_of_pos h₂)]
      change (normalizer (3*t)/(3*normalizer t))/(normalizer (2*t)/(2*normalizer t))^2 = _
      field_simp [h₁.ne',h₂.ne']
      ring
    have hEq : V/K^2-1 = (W/(2*K))^2 := by
      rw [div_pow,hWsq]
      field_simp [hK.ne']
      norm_num
    rw [← hratio,hEq,sqrt_sq (div_pos hW (mul_pos two_pos hK)).le]
    change μ-K*1*(2*σ/W) = μ-σ/(W/(2*K))
    rw [div_div_eq_mul_div]
    ring
  intro a ha b hb hab
  change centerJoin μ σ a 1 < centerJoin μ σ b 1
  rw [h a ha,h b hb]
  exact SG3Uniform.centered_right_endpoint_strict hσ ha hb hab

private theorem strict_half_path {n : ℕ} (x : Fin n → ℝ) {μ σ t : ℝ}
    (hσ : 0 < σ) (ht : t ∈ Ioc (0 : ℝ) 1) (hx : ∀ i, centerJoin μ σ t 1 < x i) :
    SG4Envelope.Reaches (domain μ σ) (value x) (atMoments μ σ t 1)
      (rightHalf x (centerJoin μ σ t 1) (sdWidth σ t 1) t) := by
  let z (j : ℕ) := 1-((j : ℝ)+2)⁻¹
  let p (j : ℕ) := atMoments μ σ t (z j)
  have hz : Tendsto z atTop (𝓝 1) := by simpa only [sub_zero] using eps_limit.const_sub 1
  have hz' (j : ℕ) : z j ∈ Ioo (-1 : ℝ) 1 := by
    rcases eps_bounds j with ⟨hl,hh⟩
    exact ⟨by dsimp [z]; linarith [hh],by dsimp [z]; linarith [hl]⟩
  have hp (j : ℕ) : p j ∈ domain μ σ := feasible hσ ht (hz' j)
  have hpair : Tendsto (fun j ↦ (t,z j)) atTop (𝓝 (t,(1:ℝ))) :=
    tendsto_const_nhds.prodMk_nhds hz
  have hs := (continuous_sdWidth (σ := σ) ht.1.le).tendsto.comp hpair
  have hc := (continuous_centerJoin (μ := μ) (σ := σ) ht.1.le).tendsto.comp hpair
  have hc' : ∀ᶠ j in atTop, ∀ i, centerJoin μ σ t (z j) ≤ x i := by
    rw [Filter.eventually_all]
    intro i
    exact (hc.eventually (gt_mem_nhds (hx i))).mono fun _ h ↦ h.le
  have hpath := rightHalf_moving_trace x (sdWidth_pos hσ ht.1.le 1) ht.1 hc'
    (fun i ↦ (hx i).le) hc hs tendsto_const_nhds hz (.of_forall fun j ↦ (hp j).1.1)
  exact ⟨p,hp,hc.prodMk_nhds (hs.prodMk_nhds (tendsto_const_nhds.prodMk_nhds hz)),hpath⟩

/-- With both moments held, every supported right half at finite shape
is reachable with zero loss at observation ties. The recovery approaches
reciprocal shape from below, including at shape one. -/
theorem right_half_reaches {n : ℕ} (x : Fin n → ℝ) {μ σ t : ℝ}
    (hσ : 0 < σ) (ht : t ∈ Ioc (0 : ℝ) 1) (hx : ∀ i, centerJoin μ σ t 1 ≤ x i) :
    SG4Envelope.Reaches (domain μ σ) (value x) (atMoments μ σ t 1)
      (rightHalf x (centerJoin μ σ t 1) (sdWidth σ t 1) t) := by
  classical
  let τ (j : ℕ) := t*(1-((j : ℝ)+2)⁻¹)
  let c (u : ℝ) := centerJoin μ σ u 1
  let S (u : ℝ) := sdWidth σ u 1
  have hτ (j : ℕ) : τ j ∈ Ioo (0 : ℝ) t := by
    rcases eps_bounds j with ⟨hl,hh⟩
    exact ⟨mul_pos ht.1 (sub_pos.mpr hh),by dsimp [τ]; nlinarith [mul_pos ht.1 hl]⟩
  have hτ' (j : ℕ) : τ j ∈ Ioc (0 : ℝ) 1 := ⟨(hτ j).1,(hτ j).2.le.trans ht.2⟩
  have hlt (j : ℕ) (i : Fin n) : c (τ j) < x i :=
    (right_endpoint_strict hσ (hτ j).1 ht.1 (hτ j).2).trans_le (hx i)
  have htend : Tendsto τ atTop (𝓝 t) := by
    simpa only [sub_zero,mul_one] using (eps_limit.const_sub 1).const_mul t
  have hpair : Tendsto (fun j ↦ (τ j,(1:ℝ))) atTop (𝓝 (t,(1:ℝ))) :=
    htend.prodMk_nhds tendsto_const_nhds
  have hS := (continuous_sdWidth (σ := σ) ht.1.le).tendsto.comp hpair
  have hc := (continuous_centerJoin (μ := μ) (σ := σ) ht.1.le).tendsto.comp hpair
  have hp : Tendsto (fun j ↦ atMoments μ σ (τ j) 1) atTop (𝓝 (atMoments μ σ t 1)) :=
    hc.prodMk_nhds (hS.prodMk_nhds (htend.prodMk_nhds tendsto_const_nhds))
  have hSf : 0 < S t := sdWidth_pos hσ ht.1.le 1
  have hterm (i : Fin n) : Tendsto
      (fun j ↦ ((x i-c (τ j))/S (τ j))^(1/τ j)) atTop (𝓝 (((x i-c t)/S t)^(1/t))) :=
    ((tendsto_const_nhds.sub hc).div hS hSf.ne').rpow
      (tendsto_const_nhds.div htend ht.1.ne') (Or.inr (one_div_pos.mpr ht.1))
  have hg : Tendsto (fun j ↦ normalizer (τ j)) atTop (𝓝 (normalizer t)) :=
    (normalizer_continuous ht.1.le).tendsto.comp htend
  have hv := (((hS.mul hg).inv₀ (mul_pos hSf
    (Gamma_pos_of_pos (by positivity [ht.1]))).ne').pow n).mul
    ((tendsto_finsetSum Finset.univ (fun i _ ↦ hterm i)).neg.rexp)
  have hv' : Tendsto (fun j ↦ rightHalf x (c (τ j)) (S (τ j)) (τ j)) atTop
      (𝓝 (rightHalf x (c t) (S t) t)) := by
    rw [rightHalf,ite_eq_left hx]
    apply hv.congr
    intro j
    rw [rightHalf,ite_eq_left (fun i ↦ (hlt j i).le)]
    rfl
  exact SG4Envelope.reaches_limit hp hv' (fun j ↦ strict_half_path x hσ (hτ' j) (hlt j))

private theorem width_reflect (σ t z : ℝ) : sdWidth σ t (-z) = sdWidth σ t z := by
  unfold sdWidth dispersion
  rw [neg_sq]

private theorem chart_reflect (μ σ t z : ℝ) :
    atMoments (-μ) σ t (-z) = (-centerJoin μ σ t z,sdWidth σ t z,t,-z) := by
  unfold atMoments centerJoin
  rw [width_reflect]
  congr 1
  ring

private theorem left_half_reaches {n : ℕ} (x : Fin n → ℝ) {μ σ t : ℝ}
    (hσ : 0 < σ) (ht : t ∈ Ioc (0 : ℝ) 1) (hx : ∀ i, x i ≤ centerJoin μ σ t (-1)) :
    SG4Envelope.Reaches (domain μ σ) (value x) (atMoments μ σ t (-1))
      (leftHalf x (centerJoin μ σ t (-1)) (sdWidth σ t (-1)) t) := by
  let Q (p : Chart) : Chart := (-p.1,p.2.1,p.2.2.1,-p.2.2.2)
  have hQ : Continuous Q := by unfold Q; fun_prop
  have he : atMoments (-μ) σ t 1 = Q (atMoments μ σ t (-1)) := by
    simpa only [neg_neg,atMoments,Q] using chart_reflect μ σ t (-1)
  have hc : centerJoin (-μ) σ t 1 = -centerJoin μ σ t (-1) := congrArg Prod.fst he
  have hS : sdWidth σ t 1 = sdWidth σ t (-1) := congrArg (fun p : Chart ↦ p.2.1) he
  obtain ⟨p,hp,hl,hv⟩ := right_half_reaches (fun i ↦ -x i) hσ ht
    (fun i ↦ by rw [hc]; exact neg_le_neg (hx i))
  rw [hc,hS] at hv
  refine ⟨Q ∘ p,?_,?_,?_⟩
  · intro j
    have hf := (hp j).1.1
    have hm : (p j).1+moment 2 (p j).2.2.1*(p j).2.2.2*(p j).2.1 = -μ := (hp j).1.2
    refine ⟨⟨⟨mem_univ _,hf.2.1,hf.2.2.1,
      ⟨by dsimp [Q]; linarith [hf.2.2.2.2],by dsimp [Q]; linarith [hf.2.2.2.1]⟩⟩,?_⟩,?_⟩
    · change -(p j).1+moment 2 (p j).2.2.1*(-(p j).2.2.2)*(p j).2.1 = μ
      linear_combination -hm
    · apply (heldSd_width (p := Q (p j)) (σ := σ) hf.2.2.1.1.le).mpr
      change (p j).2.1 = sdWidth σ (p j).2.2.1 (-(p j).2.2.2)
      rw [width_reflect]
      exact (heldSd_width (p := p j) hf.2.2.1.1.le).mp (hp j).2
  · rw [he] at hl
    simpa only [Q,neg_neg] using (hQ.tendsto _).comp hl
  · change Tendsto (value x ∘ Q ∘ p) atTop (𝓝 _)
    apply hv.congr
    intro j
    have h := reflect_value x (Q (p j))
    simpa only [Q,neg_neg,Function.comp_def] using h

private theorem join_zero (μ σ z : ℝ) :
    centerJoin μ σ 0 z = μ-(2*sqrt 3*σ)*z/2 := by
  unfold centerJoin
  rw [sdWidth_zero,show moment 2 0 = (1/2 : ℝ) by norm_num [moment,normalizer,Gamma_one]]
  ring

private theorem power_two_moment :
    Tendsto (fun t : ℝ ↦ (2*moment 2 t)^(1/t)) (𝓝[>] 0)
      (𝓝 (exp (-eulerMascheroniConstant))) := by
  let k (t : ℝ) := 2*moment 2 t
  have hΓ (m : ℝ) : HasDerivAt (fun t : ℝ ↦ Gamma (1+m*t)) (-eulerMascheroniConstant*m) 0 := by
    have h : HasDerivAt (fun t : ℝ ↦ 1+m*t) m 0 := by
      simpa using ((hasDerivAt_id (0 : ℝ)).const_mul m).const_add 1
    have hg : HasDerivAt Gamma (-eulerMascheroniConstant) (1+m*(0:ℝ)) := by
      simpa using hasDerivAt_Gamma_one
    exact hg.comp 0 h
  have hk₀ : k 0 = 1 := by norm_num [k,moment,normalizer,Gamma_one]
  have hd : HasDerivAt k (-eulerMascheroniConstant) 0 := by
    have h := ((hΓ 2).div ((hΓ 1).const_mul 2) (by simp)).const_mul 2
    convert h using 1
    · funext t
      simp [k,moment,normalizer,Pi.div_apply]
    · simp
      ring
  have hlog : HasDerivAt (fun t ↦ log (k t)) (-eulerMascheroniConstant) 0 := by
    simpa only [hk₀,div_one,inv_one,one_mul,Function.comp_def] using
      (hasDerivAt_log (show k 0 ≠ 0 by rw [hk₀]; exact one_ne_zero)).comp 0 hd
  have hl := hlog.tendsto_slope.mono_left (nhdsGT_le_nhdsNE 0)
  simp only [slope_fun_def_field,hk₀,log_one,sub_zero] at hl
  apply (continuous_exp.continuousAt.tendsto.comp hl).congr'
  have hn : Ioi (0 : ℝ) ∈ 𝓝 (k 0) := by rw [hk₀]; exact Ioi_mem_nhds zero_lt_one
  filter_upwards [(hd.continuousAt.tendsto.eventually hn).filter_mono
    (nhdsWithin_le_nhds (s := Ioi (0 : ℝ)))] with t ht
  simp [k,rpow_def_of_pos ht,div_eq_mul_inv,mul_comm]

private def edgeRatio (t z : ℝ) :=
  (sqrt 3 * dispersion t z+2*moment 2 t*z)/(1+z)

private theorem edge_lower {t z : ℝ} (ht : 0 ≤ t) (hz : -1 < z) :
    2*moment 2 t ≤ edgeRatio t z :=
  SG3Uniform.centered_contact_ratio_lower ht hz

private theorem contact_ratio {μ σ t z : ℝ} (hσ : 0 < σ) (ht : 0 ≤ t)
    (hz : z ∈ Ioo (-1 : ℝ) 1) :
    ratio (μ+sqrt 3*σ) (centerJoin μ σ t z) (sdWidth σ t z) z = edgeRatio t z := by
  let S := sdWidth σ t z
  let W := dispersion t z
  let c := centerJoin μ σ t z
  have hS : 0 < S := sdWidth_pos hσ ht z
  have hW : 0 < W := dispersion_pos ht z
  have hw : 0 < 1+z := by linarith [hz.1]
  have h' : (μ+sqrt 3*σ-c)/(S*((1+z)/2)) = edgeRatio t z := by
    change _ = (sqrt 3*W+2*moment 2 t*z)/(1+z)
    have hc : c = μ-moment 2 t*z*S := rfl
    rw [hc,show S=2*σ/W from rfl]
    field_simp [hσ.ne',hw.ne',hW.ne']
    ring
  have hk : 0 < moment 2 t := div_pos
    (Gamma_pos_of_pos (by positivity)) (mul_pos two_pos (Gamma_pos_of_pos (by positivity)))
  have hed : 0 < edgeRatio t z := (mul_pos two_pos hk).trans_le (edge_lower ht hz.1)
  have hright : 0 < μ+sqrt 3*σ-c :=
    (div_pos_iff_of_pos_right (mul_pos hS (half_pos hw))).mp (h' ▸ hed)
  change ratio (μ+sqrt 3*σ) c S z = _
  unfold ratio
  rw [max_eq_right ((div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr (sub_pos.mp hright).le)
    (mul_nonneg hS.le (div_nonneg (sub_nonneg.mpr hz.2.le) two_pos.le))).trans
      (div_nonneg hright.le (mul_pos hS (half_pos hw)).le)),h']

private theorem contact_ratio_left {μ σ t z : ℝ} (hσ : 0 < σ) (ht : 0 ≤ t)
    (hz : z ∈ Ioo (-1 : ℝ) 1) :
    ratio (μ-sqrt 3*σ) (centerJoin μ σ t z) (sdWidth σ t z) z = edgeRatio t (-z) := by
  have hz' : -z ∈ Ioo (-1 : ℝ) 1 := ⟨by linarith [hz.2],by linarith [hz.1]⟩
  have hc := congrArg Prod.fst (chart_reflect μ σ t z)
  have he := contact_ratio (μ := -μ) hσ ht hz'
  change centerJoin (-μ) σ t (-z) = -centerJoin μ σ t z at hc
  rw [hc,width_reflect,show -μ+sqrt 3*σ=-(μ-sqrt 3*σ) by ring] at he
  rw [← he]
  unfold ratio
  rw [show -centerJoin μ σ t z - -(μ-sqrt 3*σ) = (μ-sqrt 3*σ)-centerJoin μ σ t z by ring,
    show -(μ-sqrt 3*σ) - -centerJoin μ σ t z = centerJoin μ σ t z-(μ-sqrt 3*σ) by ring,
    show 1 - -z = 1+z by ring,show 1 + -z = 1-z by ring,max_comm]

open Classical in
def contactCount {n : ℕ} (x : Fin n → ℝ) (μ σ : ℝ) : ℝ :=
  ((Finset.univ.filter fun i ↦ |x i-μ|=sqrt 3*σ).card : ℝ)

open Classical in
def uniformHeight {n : ℕ} (x : Fin n → ℝ) (μ σ : ℝ) : ℝ :=
  if ∀ i, |x i-μ| ≤ sqrt 3*σ then
    (2*sqrt 3*σ)⁻¹ ^ n * exp (-(contactCount x μ σ * exp (-eulerMascheroniConstant)))
  else 0

private theorem sign_contact {μ σ r : ℝ} (h : |r-μ| = sqrt 3*σ) :
    r = μ+sqrt 3*σ ∨ r = μ-sqrt 3*σ := by
  rcases le_total μ r with hm | hm
  · rw [abs_of_nonneg (sub_nonneg.mpr hm)] at h
    left
    linarith
  · rw [abs_of_nonpos (sub_nonpos.mpr hm)] at h
    right
    linarith

private theorem fixed_uniform {n : ℕ} (x : Fin n → ℝ) {μ σ z : ℝ}
    (hσ : 0 < σ) (hz : z ∈ Ioo (-1 : ℝ) 1) (hx : ∀ i, |x i-μ| ≤ sqrt 3*σ) :
    SG4Envelope.Reaches (domain μ σ) (value x) (atMoments μ σ 0 z)
      (uniformHeight x μ σ) := by
  classical
  let t (j : ℕ) := ((j : ℝ)+2)⁻¹
  let p (j : ℕ) := atMoments μ σ (t j) z
  have hp (j : ℕ) : p j ∈ domain μ σ :=
    feasible hσ ⟨(eps_bounds j).1,(eps_bounds j).2.le⟩ hz
  have hτ : Tendsto t atTop (𝓝 0) := eps_limit
  have hτ' : Tendsto t atTop (𝓝[>] 0) :=
    tendsto_nhdsWithin_iff.mpr ⟨hτ,.of_forall fun j ↦ (eps_bounds j).1⟩
  have hpow : Tendsto (fun j ↦ 1/t j) atTop atTop := by
    simpa only [one_div,Function.comp_def] using tendsto_inv_nhdsGT_zero.comp hτ'
  have hpair : Tendsto (fun j ↦ (t j,z)) atTop (𝓝 ((0:ℝ),z)) :=
    hτ.prodMk_nhds tendsto_const_nhds
  have hc := (continuous_centerJoin (μ := μ) (σ := σ) (le_refl (0 : ℝ))).tendsto.comp hpair
  have hS : Tendsto (fun j ↦ sdWidth σ (t j) z) atTop (𝓝 (sdWidth σ 0 z)) :=
    (continuous_sdWidth (σ := σ) (le_refl (0 : ℝ))).tendsto.comp hpair
  have hl : Tendsto p atTop (𝓝 (atMoments μ σ 0 z)) :=
    hc.prodMk_nhds (hS.prodMk_nhds (hτ.prodMk_nhds tendsto_const_nhds))
  let D (i : Fin n) : ℝ := if |x i-μ|=sqrt 3*σ then exp (-eulerMascheroniConstant) else 0
  have hD (i : Fin n) : Tendsto
      (fun j ↦ ratio (x i) (p j).1 (p j).2.1 z^(1/t j)) atTop (𝓝 (D i)) := by
    by_cases he : |x i-μ|=sqrt 3*σ
    · have hh {w : ℝ} (hw : w ∈ Ioo (-1 : ℝ) 1) :
          Tendsto (fun j ↦ (edgeRatio (t j) w)^(1/t j)) atTop
            (𝓝 (exp (-eulerMascheroniConstant))) :=
        (SG3Uniform.fixed_skew_contact hw).comp hτ'
      rw [show D i = exp (-eulerMascheroniConstant) by simp [D,he]]
      rcases sign_contact he with hi | hi
      · apply (hh hz).congr
        intro j
        change edgeRatio (t j) z ^ (1/t j) =
          ratio (x i) (centerJoin μ σ (t j) z) (sdWidth σ (t j) z) z ^ (1/t j)
        rw [hi,contact_ratio hσ (eps_bounds j).1.le hz]
      · have hz' : -z ∈ Ioo (-1 : ℝ) 1 := ⟨by linarith [hz.2],by linarith [hz.1]⟩
        apply (hh hz').congr
        intro j
        change edgeRatio (t j) (-z) ^ (1/t j) =
          ratio (x i) (centerJoin μ σ (t j) z) (sdWidth σ (t j) z) z ^ (1/t j)
        rw [hi,contact_ratio_left hσ (eps_bounds j).1.le hz]
    · rw [show D i = 0 by simp [D,he]]
      have hs := sdWidth_pos hσ (le_refl (0 : ℝ)) z
      have hL : 0 < sdWidth σ 0 z*((1-z)/2) := mul_pos hs (by linarith [hz.2])
      have hR : 0 < sdWidth σ 0 z*((1+z)/2) := mul_pos hs (by linarith [hz.1])
      have hcont : ContinuousAt (fun q : Chart ↦ ratio (x i) q.1 q.2.1 z)
          (atMoments μ σ 0 z) := by
        unfold ratio
        fun_prop (disch := first | exact hL.ne' | exact hR.ne')
      have hlt : ratio (x i) (centerJoin μ σ 0 z) (sdWidth σ 0 z) z < 1 := by
        have hi := abs_lt.mp (lt_of_le_of_ne (hx i) he)
        unfold ratio
        rw [max_lt_iff]
        refine ⟨(div_lt_iff₀ hL).mpr ?_,(div_lt_iff₀ hR).mpr ?_⟩ <;>
          rw [join_zero,sdWidth_zero] <;> nlinarith [hi.1,hi.2]
      exact SG3Localization.uniform_loss_inside hlt (hcont.tendsto.comp hl) hpow
        (.of_forall fun j ↦ ratio_nonneg (hp j).1.1.2.1 hz)
  have hsum := tendsto_finsetSum Finset.univ (fun i _ ↦ hD i)
  have heq : ∑ i, D i = contactCount x μ σ * exp (-eulerMascheroniConstant) := by
    unfold D contactCount
    rw [← Finset.sum_filter]
    simp [nsmul_eq_mul]
  rw [heq] at hsum
  have hΓ : Tendsto (fun j ↦ normalizer (t j)) atTop (𝓝 1) := normalizer_limit_zero.comp hτ
  have hpeak := ((hS.mul hΓ).inv₀ (mul_pos (sdWidth_pos hσ (le_refl (0 : ℝ)) z) one_pos).ne').pow n
  rw [mul_one,sdWidth_zero] at hpeak
  refine ⟨p,hp,hl,?_⟩
  rw [uniformHeight,ite_eq_left hx]
  exact hpeak.mul hsum.neg.rexp

/-- The centered fixed-width uniform height is reachable at every
limiting skew, with a separate log penalty for every contact. -/
theorem uniform_reaches {n : ℕ} (x : Fin n → ℝ) {μ σ z : ℝ} (hσ : 0 < σ)
    (hz : z ∈ Icc (-1 : ℝ) 1) (hx : ∀ i, |x i-μ| ≤ sqrt 3*σ) :
    SG4Envelope.Reaches (domain μ σ) (value x) (atMoments μ σ 0 z)
      (uniformHeight x μ σ) := by
  let z' (j : ℕ) := (1-((j : ℝ)+2)⁻¹)*z
  have hzi (j : ℕ) : z' j ∈ Ioo (-1 : ℝ) 1 := by
    obtain ⟨hl,hu⟩ := eps_bounds j
    have h := (sub_pos.mpr hu).le
    have h₁ := mul_le_mul_of_nonneg_left hz.1 h
    have h₂ := mul_le_mul_of_nonneg_left hz.2 h
    exact ⟨by dsimp [z']; linarith,by dsimp [z']; linarith⟩
  have hz' : Tendsto z' atTop (𝓝 z) := by
    simpa only [sub_zero,one_mul] using (eps_limit.const_sub 1).mul_const z
  have hp : Tendsto (fun j ↦ ((0:ℝ),z' j)) atTop (𝓝 (0,z)) := tendsto_const_nhds.prodMk_nhds hz'
  have hc := (continuous_centerJoin (μ := μ) (σ := σ) (le_refl (0 : ℝ))).tendsto.comp hp
  have hS := (continuous_sdWidth (σ := σ) (le_refl (0 : ℝ))).tendsto.comp hp
  exact SG4Envelope.reaches_limit
    (hc.prodMk_nhds (hS.prodMk_nhds (tendsto_const_nhds.prodMk_nhds hz')))
    tendsto_const_nhds (fun j ↦ fixed_uniform x hσ (hzi j) hx)

private theorem moments_eq {p : Chart} {μ σ : ℝ} (h₀ : 0 ≤ p.2.2.1)
    (hm : p ∈ heldMean μ) (hs : p ∈ heldSd σ) :
    p = atMoments μ σ p.2.2.1 p.2.2.2 := by
  rcases p with ⟨c,S,t,z⟩
  have hw : S = sdWidth σ t z := (heldSd_width h₀).mp hs
  have hh : c+moment 2 t*z*S = μ := hm
  have hc : c = centerJoin μ σ t z := by unfold centerJoin; rw [← hw]; linarith
  exact Prod.ext hc (Prod.ext hw rfl)

/-- Joint approach to the centered uniform cannot reduce the penalty
for any contact, even at a simultaneous skew endpoint. -/
theorem uniform_upper {n : ℕ} (x : Fin n → ℝ) {μ σ z : ℝ} (hσ : 0 < σ)
    (hz : z ∈ Icc (-1 : ℝ) 1) {p : ℕ → Chart}
    (hp : ∀ j, p j ∈ domain μ σ) (hl : Tendsto p atTop (𝓝 (atMoments μ σ 0 z))) :
    ∀ A > uniformHeight x μ σ, ∀ᶠ j in atTop, value x (p j) < A := by
  classical
  let S₀ := 2*sqrt 3*σ
  have hS₀ : 0 < S₀ := by dsimp [S₀]; positivity
  have hf (j : ℕ) : p j ∈ finite := (hp j).1.1
  have hlim : Tendsto p atTop (𝓝 (centerJoin μ σ 0 z,S₀,0,z)) := by
    simpa only [atMoments,sdWidth_zero,S₀] using hl
  intro A hA
  by_cases hx : ∀ i, |x i-μ| ≤ sqrt 3*σ
  · rw [uniformHeight,ite_eq_left hx] at hA
    let t (j : ℕ) := (p j).2.2.1
    let w (j : ℕ) := (p j).2.2.2
    let s : Finset (Fin n) := Finset.univ.filter fun i ↦ |x i-μ| = sqrt 3*σ
    have ht : Tendsto t atTop (𝓝 0) :=
      (continuous_fst.comp (continuous_snd.comp continuous_snd)).tendsto _ |>.comp hlim
    have ht' : Tendsto t atTop (𝓝[>] 0) :=
      tendsto_nhdsWithin_iff.mpr ⟨ht,.of_forall fun j ↦ (hf j).2.2.1.1⟩
    have hw : Tendsto (fun j ↦ (p j).2.1) atTop (𝓝 S₀) :=
      (continuous_fst.comp continuous_snd).tendsto _ |>.comp hlim
    have hΓ : Tendsto (fun j ↦ normalizer (t j)) atTop (𝓝 1) :=
      normalizer_limit_zero.comp ht
    have hpeak := ((hw.mul hΓ).inv₀ (mul_pos hS₀ one_pos).ne').pow n
    rw [mul_one] at hpeak
    have hpower := ((power_two_moment.comp ht').const_mul (contactCount x μ σ)).neg.rexp
    have hh := (hpeak.mul hpower).eventually (gt_mem_nhds hA)
    filter_upwards [hh] with j hj
    refine lt_of_le_of_lt ?_ hj
    let loss (i : Fin n) := ratio (x i) (p j).1 (p j).2.1 (w j)^(1/t j)
    have hL (i : Fin n) (hi : i ∈ s) : (2*moment 2 (t j))^(1/t j) ≤ loss i := by
      have hck := (Finset.mem_filter.mp hi).2
      have ht₀ : 0 < t j := (hf j).2.2.1.1
      have hw₀ : w j ∈ Ioo (-1 : ℝ) 1 := (hf j).2.2.2
      have hM := moments_eq ht₀.le (hp j).1.2 (hp j).2
      have hratio : 2*moment 2 (t j) ≤ ratio (x i) (p j).1 (p j).2.1 (w j) := by
        have hc : (p j).1 = centerJoin μ σ (t j) (w j) := congrArg Prod.fst hM
        have hS : (p j).2.1 = sdWidth σ (t j) (w j) := congrArg (fun q : Chart ↦ q.2.1) hM
        rw [hc,hS]
        rcases sign_contact hck with h | h
        · rw [h,contact_ratio hσ ht₀.le hw₀]
          exact edge_lower ht₀.le hw₀.1
        · rw [h,contact_ratio_left hσ ht₀.le hw₀]
          exact edge_lower ht₀.le (by linarith [hw₀.2])
      exact rpow_le_rpow (mul_nonneg two_pos.le (div_nonneg
        (Gamma_pos_of_pos (by positivity)).le
        (mul_pos two_pos (Gamma_pos_of_pos (by positivity))).le)) hratio (one_div_pos.mpr ht₀).le
    have he : contactCount x μ σ*(2*moment 2 (t j))^(1/t j) ≤ ∑ i, loss i := by
      calc
        _ = ∑ _i ∈ s, (2*moment 2 (t j))^(1/t j) := by simp [s,contactCount,nsmul_eq_mul]
        _ ≤ ∑ i ∈ s, loss i := Finset.sum_le_sum hL
        _ ≤ _ := Finset.sum_le_sum_of_subset_of_nonneg (Finset.subset_univ _)
          (fun _ _ _ ↦ rpow_nonneg (ratio_nonneg (hf j).2.1 (hf j).2.2.2) _)
    unfold value likelihood
    exact mul_le_mul_of_nonneg_left (exp_le_exp.mpr (neg_le_neg he))
      (pow_nonneg (inv_nonneg.mpr (mul_pos (hf j).2.1
        (Gamma_pos_of_pos (by positivity [(hf j).2.2.1.1]))).le) _)
  · rw [uniformHeight,ite_eq_right hx] at hA
    push Not at hx
    obtain ⟨i,hi⟩ := hx
    by_cases h : x i-μ < -(sqrt 3*σ)
    · apply (uniform_outside_left x hS₀ hz hf hlim i ?_).eventually (gt_mem_nhds hA)
      rw [join_zero]
      dsimp [S₀]
      linarith
    · have h' : sqrt 3*σ < x i-μ :=
        lt_of_not_ge fun h' ↦ hi.not_ge (abs_le.mpr ⟨le_of_not_gt h,h'⟩)
      apply (uniform_outside_right x hS₀ hz hf hlim i ?_).eventually (gt_mem_nhds hA)
      rw [join_zero]
      dsimp [S₀]
      linarith

/-- The shape and skew closure with both moment equations retained. -/
def limitDomain (μ σ : ℝ) : Set Chart := closedShapeSkew ∩ heldMean μ ∩ heldSd σ

open Classical in
/-- A boundary point has the uniform count penalty, or a finite-shape
half GED with zero loss from exact join contacts. -/
def face {n : ℕ} (x : Fin n → ℝ) (μ σ : ℝ) (p : Chart) : ℝ :=
  if p.2.2.1 = 0 then uniformHeight x μ σ
  else if p.2.2.2 = 1 then rightHalf x p.1 p.2.1 p.2.2.1
  else leftHalf x p.1 p.2.1 p.2.2.1

private theorem boundary_cases {μ σ : ℝ} {c S t z : ℝ}
    (hb : (c,S,t,z) ∈ limitDomain μ σ \ domain μ σ) :
    t = 0 ∨ (0 < t ∧ (z = 1 ∨ z = -1)) := by
  have hC : (c,S,t,z) ∈ closedShapeSkew := hb.1.1.1
  have ht : t ∈ Icc (0 : ℝ) 1 := hC.2.2.1
  rcases ht.1.eq_or_lt with h | h
  · exact Or.inl h.symm
  · refine Or.inr ⟨h,?_⟩
    rcases eq_endpoints_or_mem_Ioo_of_mem_Icc hC.2.2.2 with hz | hz | hz
    · exact Or.inr hz
    · exact Or.inl hz
    · exact (hb.2 ⟨⟨⟨mem_univ _,hC.2.1,⟨h,ht.2⟩,hz⟩,hb.1.1.2⟩,hb.1.2⟩).elim

private theorem face_upper {n : ℕ} (x : Fin n → ℝ) {μ σ : ℝ} (hσ : 0 < σ) (p : ℕ → Chart)
    (b : Chart) (hb : b ∈ limitDomain μ σ \ domain μ σ) (hp : ∀ j, p j ∈ domain μ σ)
    (hl : Tendsto p atTop (𝓝 b)) :
    ∀ A > face x μ σ b, ∀ᶠ j in atTop, value x (p j) < A := by
  classical
  rcases b with ⟨c,S,t,z⟩
  have hC : (c,S,t,z) ∈ closedShapeSkew := hb.1.1.1
  have hS : 0 < S := hC.2.1
  rcases boundary_cases hb with ht | ⟨ht,hz | hz⟩
  · subst t
    have he := moments_eq (le_refl (0 : ℝ)) hb.1.1.2 hb.1.2
    rw [he] at hl
    simpa only [face,ite_true] using uniform_upper x hσ hC.2.2.2 hp hl
  · subst z
    simpa only [face,ite_eq_right ht.ne',ite_true] using
      rightHalf_envelope_upper x hS ht (fun j ↦ (hp j).1.1) hl
  · subst z
    have hz₀ : (-1 : ℝ) ≠ 1 := by norm_num
    simpa only [face,ite_eq_right ht.ne',ite_eq_right hz₀] using
      leftHalf_envelope_upper x hS ht (fun j ↦ (hp j).1.1) hl

private theorem positive_face {n : ℕ} (x : Fin n → ℝ) {μ σ : ℝ} (hσ : 0 < σ)
    {b : Chart} (hb : b ∈ limitDomain μ σ \ domain μ σ) (hpos : 0 < face x μ σ b) :
    SG4Envelope.Reaches (domain μ σ) (value x) b (face x μ σ b) := by
  classical
  rcases b with ⟨c,S,t,z⟩
  have hC : (c,S,t,z) ∈ closedShapeSkew := hb.1.1.1
  have he : (c,S,t,z) = atMoments μ σ t z :=
    moments_eq hC.2.2.1.1 hb.1.1.2 hb.1.2
  have hc : c = centerJoin μ σ t z := congrArg Prod.fst he
  have hS : S = sdWidth σ t z := congrArg (fun q : Chart ↦ q.2.1) he
  rcases boundary_cases hb with ht | ⟨ht,hz | hz⟩
  · subst t
    have hx : ∀ i, |x i-μ| ≤ sqrt 3*σ := by
      by_contra h
      simp only [face,ite_true,uniformHeight,ite_eq_right h,lt_irrefl] at hpos
    simpa only [hc,hS,face,ite_true,atMoments] using uniform_reaches x hσ hC.2.2.2 hx
  · subst z
    have hx : ∀ i, c ≤ x i := by
      by_contra h
      simp only [face,ite_eq_right ht.ne',ite_true,rightHalf,ite_eq_right h,lt_irrefl] at hpos
    have ht' : t ∈ Ioc (0 : ℝ) 1 := ⟨ht,hC.2.2.1.2⟩
    simpa only [hc,hS,face,ite_eq_right ht.ne',ite_true,atMoments] using
      right_half_reaches x hσ ht' (fun i ↦ hc ▸ hx i)
  · subst z
    have hz₀ : (-1 : ℝ) ≠ 1 := by norm_num
    have hx : ∀ i, -c ≤ -x i := by
      by_contra h
      simp only [face,ite_eq_right ht.ne',ite_eq_right hz₀,leftHalf,rightHalf,
        ite_eq_right h,lt_irrefl] at hpos
    have ht' : t ∈ Ioc (0 : ℝ) 1 := ⟨ht,hC.2.2.1.2⟩
    simpa only [hc,hS,face,ite_eq_right ht.ne',ite_eq_right hz₀,atMoments] using
      left_half_reaches x hσ ht' (fun i ↦ hc ▸ neg_le_neg_iff.mp (hx i))

/-- With both moments held, attainment is exactly a finite witness
reaching the largest of the centered uniform and the two optimized
finite-shape half envelopes. On failure the supremum is the face
benchmark and every maximizing cluster is a winning boundary point. -/
theorem criterion_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {μ σ : ℝ} (hσ : 0 < σ) :
    let D := domain μ σ
    let C := limitDomain μ σ
    let f := value x
    let E := face x μ σ
    let F := sSup (SG4Envelope.faceHeights D C E)
    IsLUB (SG4Envelope.faceHeights D C E) F ∧
    ((∃ p ∈ D, IsMaxOn f D p) ↔ ∃ p ∈ D, F ≤ f p) ∧
    ((¬ ∃ p ∈ D, IsMaxOn f D p) →
      IsLUB (f '' D) F ∧ ∀ (p : ℕ → Chart) b, Tendsto p atTop (𝓝 b) →
        (∀ j, p j ∈ D) → Tendsto (f ∘ p) atTop (𝓝 F) → b ∈ C \ D ∧ E b = F) := by
  intro D C f E F
  have hpos : ∃ p ∈ D, 0 < f p := by
    let p := atMoments μ σ 1 0
    have hp : p ∈ D := feasible hσ (by norm_num) (by norm_num)
    have hS : 0 < p.2.1 := hp.1.1.2.1
    have hΓ : 0 < normalizer p.2.2.1 := Gamma_pos_of_pos (by positivity [hp.1.1.2.2.1.1])
    exact ⟨p,hp,mul_pos (pow_pos (inv_pos.mpr (mul_pos hS hΓ)) _) (exp_pos _)⟩
  apply SG4Envelope.compare_faces (D := D) (C := C) (f := f) (E := E)
    ((continuous_value x).mono fun _ h ↦ h.1.1) hpos ?_ (face_upper x hσ) ?_
  · intro a ha
    obtain ⟨K,hK,hKC,hKD⟩ := heldSd_superlevel hn x hσ ha
    refine ⟨K ∩ closure D,hK.inter_right isClosed_closure,?_,
      fun p hp ↦ ⟨hKD ⟨⟨hp.1.1.1,hp.1.2⟩,hp.2⟩,subset_closure hp.1⟩⟩
    intro b hb
    obtain ⟨p,hp,hl⟩ := mem_closure_iff_seq_limit.mp hb.2
    exact ⟨⟨hKC hb.1,heldMean_preserved (fun j ↦ (hp j).1.1) (fun j ↦ (hp j).1.2) hl⟩,
      heldSd_preserved (fun j ↦ (hp j).1.1) (fun j ↦ (hp j).2) hl⟩
  · intro b hb M hM
    by_cases h : 0 < E b
    · obtain ⟨p,hp,_,hv⟩ := positive_face x hσ hb h
      exact le_of_tendsto hv (.of_forall fun j ↦ hM (p j) (hp j))
    · obtain ⟨p,hp,hv⟩ := hpos
      exact (le_of_not_gt h).trans (hv.le.trans (hM p hp))

/-- Tied positive faces can be approached along the even and odd
subsequences of a single fit sequence respecting both moment holds. -/
theorem tied_face_sequences {n : ℕ} (x : Fin n → ℝ) {μ σ : ℝ} (hσ : 0 < σ) {a b : Chart}
    (ha : a ∈ limitDomain μ σ \ domain μ σ) (hb : b ∈ limitDomain μ σ \ domain μ σ)
    (he : face x μ σ a = face x μ σ b) (hpos : 0 < face x μ σ a) :
    ∃ p : ℕ → Chart, (∀ j, p j ∈ domain μ σ) ∧
      Tendsto (value x ∘ p) atTop (𝓝 (face x μ σ a)) ∧
      Tendsto (fun j : ℕ ↦ p (2*j)) atTop (𝓝 a) ∧
      Tendsto (fun j : ℕ ↦ p (2*j+1)) atTop (𝓝 b) :=
  SG4Envelope.tied_limits (positive_face x hσ ha hpos)
    (he.symm ▸ positive_face x hσ hb (he ▸ hpos))

end
end UnivariateML.SG4HeldMoments
end
