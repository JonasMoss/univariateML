module

public import Asymptotics.Families.DiscreteWeibullLocal
import Mathlib.MeasureTheory.Function.L2Space
import Mathlib.Analysis.Calculus.ParametricIntegral

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace
open UnivariateML.DiscreteWeibull

namespace Asymptotics.DiscreteWeibull

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

@[expose] noncomputable def lawRatio (r q : V) (k : ℕ) : ℝ := Real.exp (L k q-L k r)

theorem lawRatio_eq {r q : V} (hr : r ∈ vectorDomain) (hq : q ∈ vectorDomain) (k : ℕ) :
    lawRatio r q k=mass k (physical q)/mass k (physical r) := by
  rw [lawRatio,L,L,Real.exp_sub,Real.exp_log (mass_pos_at (mem_physical hq) k),
    Real.exp_log (mass_pos_at (mem_physical hr) k)]

theorem law_ratio {r q : V} (hr : r ∈ vectorDomain) (hq : q ∈ vectorDomain) :
    law (physical q) = (law (physical r)).withDensity (fun k ↦ ENNReal.ofReal (lawRatio r q k)) := by
  rw [law,law,withDensity_sum]
  congr 1
  funext k
  rw [withDensity_smul_measure,dirac_withDensity]
  rw [smul_smul,← ENNReal.ofReal_mul (mass_pos_at (mem_physical hr) k).le,lawRatio_eq hr hq]
  congr 2
  field_simp [(mass_pos_at (mem_physical hr) k).ne']

theorem integral_ratio {r q : V} (hr : r ∈ vectorDomain) (hq : q ∈ vectorDomain)
    {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E] [CompleteSpace E] (f : ℕ → E) :
    (∫ k, f k ∂law (physical q)) = ∫ k, lawRatio r q k • f k ∂law (physical r) := by
  rw [law_ratio hr hq,integral_withDensity_eq_integral_toReal_smul
    Measurable.of_discrete (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  congr 1
  funext k
  rw [ENNReal.toReal_ofReal (show 0 ≤ lawRatio r q k from (Real.exp_pos _).le)]

theorem a_eq {p : V} {k : ℕ} (hk : 0<k) :
    a k p=Real.exp (p 0)*(k:ℝ)^p 1 := by
  rw [a,ite_eq_right hk.ne',Real.exp_add,show Real.exp (p 1*Real.log (k:ℝ))=(k:ℝ)^p 1 by
    rw [mul_comm,← Real.rpow_def_of_pos (Nat.cast_pos.mpr hk)]]

theorem mass_eq {p : V} (hp : p ∈ vectorDomain) (k : ℕ) :
    mass k (physical p)=Real.exp (-a k p)*Q k p := by
  have h := congrArg Real.exp (log_eq hp k)
  rw [L,Real.exp_log (mass_pos_at (mem_physical hp) k),Real.exp_add,Real.exp_log (Q_pos hp k)] at h
  exact h

/-- On a fixed ball the count likelihood ratio is bounded by a law
with strictly slower hazard and the minimal power. -/
theorem reference_envelope {p : V} (hp : p ∈ vectorDomain) :
    ∃ ρ > 0, ∃ r ∈ vectorDomain, ∃ D > 0, ∃ C > 0, ∃ N : ℕ,
      Metric.closedBall p ρ ⊆ vectorDomain ∧
      ∀ q ∈ Metric.closedBall p ρ, ∀ k : ℕ,
        lawRatio r q k ≤ D ∧ ‖score k q‖ ≤ C*((k:ℝ)+2)^N ∧
          ‖H k q‖ ≤ C*((k:ℝ)+2)^N := by
  obtain ⟨ρ,hρ,m,hm,M,hM,hbox⟩ := exists_ball_box hp
  obtain ⟨C,hC,N,hgrowth⟩ := growth_box hm hM
  let r : V := !₂[-M-1,m]
  have hr : r ∈ vectorDomain := hm
  have hsub : Metric.closedBall p ρ ⊆ vectorDomain := fun q hq ↦ hm.trans_le (hbox q hq).2.1
  let g := Real.exp (-M-1)*min m 1
  have hg : 0<g := mul_pos (Real.exp_pos _) (lt_min hm one_pos)
  let c := Real.exp (-M)-Real.exp (-M-1)
  have hc : 0<c := sub_pos.mpr (Real.exp_lt_exp.mpr (by linarith))
  have hQ (k : ℕ) : (Q k r)⁻¹≤(1+g⁻¹)*((k:ℝ)+2) := by
    have h0 : |r 0|≤M+1 := by change |-M-1|≤M+1; rw [abs_of_nonpos (by linarith)]; ring_nf; rfl
    have h := gap_lower_box hm h0 (show m≤r 1 from le_rfl) k
    have H := (inv_le_inv₀ (d_pos hr k) (show 0<Real.exp (-(M+1))*min m 1/((k:ℝ)+1) by positivity)).mpr h
    rw [← show g=Real.exp (-(M+1))*min m 1 by dsimp [g]; congr 2; ring,inv_div] at H
    have hI := inv_Q_bound hr k
    rw [div_eq_mul_inv] at H
    nlinarith only [H,hI,inv_pos.mpr hg,Nat.cast_nonneg (α:=ℝ) k]
  have hlim : Tendsto (fun k : ℕ ↦ ((k:ℝ)+2)*Real.exp (-c*(k:ℝ)^m)) atTop (𝓝 0) := by
    have hpow : Tendsto (fun k : ℕ ↦ (k:ℝ)^m) atTop atTop :=
      (tendsto_rpow_atTop hm).comp tendsto_natCast_atTop_atTop
    have H := (tendsto_rpow_mul_exp_neg_mul_atTop_nhds_zero m⁻¹ c hc).comp hpow
    have hE := Real.tendsto_exp_atBot.comp (hpow.const_mul_atTop_of_neg (neg_neg_of_pos hc))
    have hh := H.add (hE.const_mul 2)
    simp only [mul_zero,add_zero] at hh
    apply hh.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with k hk
    simp only [Function.comp_apply]
    rw [← Real.rpow_mul (Nat.cast_nonneg _),mul_inv_cancel₀ hm.ne',Real.rpow_one]
    ring
  obtain ⟨D,hD⟩ := hlim.bddAbove_range
  let U := max (Q 0 r)⁻¹ ((1+g⁻¹)*max D 1)
  have hU : 0<U := (inv_pos.mpr (Q_pos hr 0)).trans_le (le_max_left _ _)
  refine ⟨ρ,hρ,r,hr,U,hU,C,hC,N,hsub,?_⟩
  intro q hq k
  have hqpos := hsub hq
  have h0 := (hbox q hq).1
  have h1 := (hbox q hq).2.1
  refine ⟨?_,hgrowth q h0 h1 (hbox q hq).2.2 k⟩
  rw [lawRatio_eq hr hqpos,mass_eq hr,mass_eq hqpos]
  have hQr : 0<Q k r := Q_pos hr k
  have hQq : 0<Q k q := Q_pos hqpos k
  have hQ1 : Q k q≤1 := by unfold Q; linarith [(r_bounds hqpos k).1]
  have hR : (Real.exp (-a k q)*Q k q)/(Real.exp (-a k r)*Q k r) ≤
      Real.exp (a k r-a k q)*(Q k r)⁻¹ := by
    apply (div_le_iff₀ (mul_pos (Real.exp_pos _) hQr)).mpr
    rw [Real.exp_sub,div_eq_mul_inv]
    have h := mul_le_of_le_one_right (Real.exp_pos (-a k q)).le hQ1
    have he : Real.exp (a k r)*(Real.exp (a k q))⁻¹*(Q k r)⁻¹*
        (Real.exp (-a k r)*Q k r)=Real.exp (-a k q) := by
      rw [Real.exp_neg,Real.exp_neg]
      field_simp [hQr.ne',Real.exp_ne_zero]
    rw [he]
    exact h
  apply hR.trans
  by_cases hk : k=0
  · subst k; simpa [a,U] using (le_max_left ((Q 0 r)⁻¹) ((1+g⁻¹)*max D 1))
  · have hk' : 0<k := Nat.pos_of_ne_zero hk
    have hk1 : 1≤(k:ℝ) := by exact_mod_cast hk'
    have ha : a k r=Real.exp (-M-1)*(k:ℝ)^m := by rw [a_eq hk']; rfl
    have hqA : Real.exp (-M)*(k:ℝ)^m≤a k q := by
      rw [a_eq hk']
      exact mul_le_mul (Real.exp_le_exp.mpr (by linarith [(abs_le.mp h0).1]))
        (Real.rpow_le_rpow_of_exponent_le hk1 h1) (Real.rpow_nonneg (by positivity) _) (Real.exp_pos _).le
    have hdiff : a k r-a k q≤ -c*(k:ℝ)^m := by dsimp [c]; linarith only [ha,hqA]
    have H := mul_le_mul (Real.exp_le_exp.mpr hdiff) (hQ k) (inv_nonneg.mpr hQr.le) (Real.exp_pos _).le
    have hDk := hD (mem_range_self k)
    have hD' : ((k:ℝ)+2)*Real.exp (-c*(k:ℝ)^m)≤max D 1 := hDk.trans (le_max_left _ _)
    refine H.trans ?_
    dsimp [U]
    apply le_max_of_le_right
    have hh := mul_le_mul_of_nonneg_left hD' (show 0≤1+g⁻¹ by positivity)
    exact (by simpa [mul_assoc,mul_comm,mul_left_comm] using hh)

theorem lawRatio_deriv (r : V) {q : V} (hq : q ∈ vectorDomain) (x : ℕ) :
    HasFDerivAt (fun v ↦ lawRatio r v x) (lawRatio r q x • innerSL ℝ (score x q)) q :=
  ((log_deriv hq x).sub_const (L x r)).exp

theorem ratio_integral {r q : V} (hr : r ∈ vectorDomain) (hq : q ∈ vectorDomain) :
    (∫ x,lawRatio r q x ∂law (physical r)) = 1 := by
  let := law_probability (mem_physical hq)
  have h := integral_ratio hr hq (fun _ ↦ (1:ℝ))
  simpa [smul_eq_mul] using h.symm

theorem score_integrable {p : V} (hp : p ∈ vectorDomain) :
    Integrable (fun x ↦ score x p) (law (physical p)) := by
  obtain ⟨ρ,hρ,r,hr,D,hD,C,hC,N,hS,hb⟩ := reference_envelope hp
  exact ((profile_integrable hp N).const_mul C).mono' Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun x ↦ (hb p (Metric.mem_closedBall_self hρ.le) x).2.1)

theorem hessian_integrable {p : V} (hp : p ∈ vectorDomain) :
    Integrable (fun x ↦ H x p) (law (physical p)) := by
  obtain ⟨ρ,hρ,r,hr,D,hD,C,hC,N,hS,hb⟩ := reference_envelope hp
  exact ((profile_integrable hp N).const_mul C).mono' Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun x ↦ (hb p (Metric.mem_closedBall_self hρ.le) x).2.2)

theorem score_integral_zero {p : V} (hp : p ∈ vectorDomain) :
    (∫ x,score x p ∂law (physical p)) = 0 := by
  obtain ⟨ρ,hρ,r,hr,D,hD,C,hC,N,hS,hb⟩ := reference_envelope hp
  let S := Metric.closedBall p ρ
  have hpS : p ∈ S := Metric.mem_closedBall_self hρ.le
  let := law_probability (mem_physical hr)
  have hF : ∀ᶠ q in 𝓝 p, AEStronglyMeasurable (lawRatio r q) (law (physical r)) := by
    filter_upwards [Metric.closedBall_mem_nhds p hρ] with q hq
    exact Measurable.of_discrete.aestronglyMeasurable
  have hi : Integrable (lawRatio r p) (law (physical r)) :=
    (integrable_const D).mono' Measurable.of_discrete.aestronglyMeasurable
      (ae_of_all _ fun x ↦ by rw [Real.norm_eq_abs,abs_of_pos (show 0<lawRatio r p x from Real.exp_pos _)]; exact (hb p hpS x).1)
  have hd := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (μ:=law (physical r)) (F:=fun q x ↦ lawRatio r q x)
    (F':=fun q x ↦ lawRatio r q x • innerSL ℝ (score x q)) (s:=S)
    (bound:=fun x ↦ (D*C)*((x:ℝ)+2)^N)
    (Metric.closedBall_mem_nhds p hρ) hF hi
    Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun x q hq ↦ by
      rw [norm_smul,Real.norm_eq_abs,abs_of_pos (show 0<lawRatio r q x from Real.exp_pos _),innerSL_apply_norm]
      calc
        _ ≤ D*(C*((x:ℝ)+2)^N) := mul_le_mul (hb q hq x).1 (hb q hq x).2.1
          (norm_nonneg _) hD.le
        _ = _ := by ring)
    ((profile_integrable hr N).const_mul (D*C))
    (ae_of_all _ fun x q hq ↦ lawRatio_deriv r (hS hq) x)
  have he : (fun q ↦ ∫ x,lawRatio r q x ∂law (physical r)) =ᶠ[𝓝 p] fun _ ↦ 1 := by
    filter_upwards [Metric.closedBall_mem_nhds p hρ] with q hq
    exact ratio_integral hr (hS hq)
  have hz := (hd.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_const (1:ℝ) p)
  let v := ∫ x,score x p ∂law (physical p)
  let ev : (V →L[ℝ] ℝ) →L[ℝ] ℝ := ContinuousLinearMap.apply ℝ ℝ v
  have hI : Integrable (fun x ↦ lawRatio r p x • innerSL ℝ (score x p)) (law (physical r)) := by
    refine ((profile_integrable hr N).const_mul (D*C)).mono'
      Measurable.of_discrete.aestronglyMeasurable ?_
    filter_upwards with x
    rw [norm_smul,Real.norm_eq_abs,abs_of_pos (show 0<lawRatio r p x from Real.exp_pos _),innerSL_apply_norm]
    exact (mul_le_mul (hb p hpS x).1 (hb p hpS x).2.1 (norm_nonneg _) hD.le).trans_eq (by ring)
  have h := congrArg ev hz
  rw [← ev.integral_comp_comm hI] at h
  change (∫ x, lawRatio r p x • ⟪score x p,v⟫_ℝ ∂law (physical r)) = 0 at h
  rw [← integral_ratio hr hp] at h
  simp_rw [show ∀ x : ℕ, ⟪score x p,v⟫_ℝ = ⟪v,score x p⟫_ℝ from fun x ↦ real_inner_comm _ _] at h
  change (∫ x, (innerSL ℝ v) (score x p) ∂law (physical p)) = 0 at h
  rw [(innerSL ℝ v).integral_comp_comm (score_integrable hp)] at h
  exact inner_self_eq_zero.mp h

@[expose] noncomputable def outerScore (x : ℕ) (q : V) : V →L[ℝ] V :=
  InnerProductSpace.rankOne ℝ (score x q) (score x q)

theorem norm_outerScore (x : ℕ) (q : V) : ‖outerScore x q‖ = ‖score x q‖^2 := by
  simp [outerScore,pow_two]

theorem outerScore_integrable {p : V} (hp : p ∈ vectorDomain) :
    Integrable (fun x ↦ outerScore x p) (law (physical p)) := by
  obtain ⟨ρ,hρ,r,hr,D,hD,C,hC,N,hS,hb⟩ := reference_envelope hp
  refine ((profile_integrable hp (N*2)).const_mul (C^2)).mono'
    Measurable.of_discrete.aestronglyMeasurable (ae_of_all _ fun x ↦ ?_)
  rw [norm_outerScore]
  have h := pow_le_pow_left₀ (norm_nonneg _) (hb p (Metric.mem_closedBall_self hρ.le) x).2.1 2
  simpa [mul_pow,← pow_mul] using h

@[expose] noncomputable def weightedDerivative (r q : V) (x : ℕ) : V →L[ℝ] V :=
  lawRatio r q x • (H x q+outerScore x q)

theorem weightedScore_deriv (r : V) {q : V} (hq : q ∈ vectorDomain) (x : ℕ) :
    HasFDerivAt (fun w ↦ lawRatio r w x • score x w) (weightedDerivative r q x) q := by
  have h := (lawRatio_deriv r hq x).smul (score_deriv hq x)
  refine h.congr_fderiv ?_
  ext v
  simp [weightedDerivative,outerScore,InnerProductSpace.rankOne_def,
    ContinuousLinearMap.smulRight_apply,smul_smul,smul_add]

set_option maxHeartbeats 600000 in
theorem integral_hessian_add_outer_zero {p : V} (hp : p ∈ vectorDomain) :
    (∫ x,H x p+outerScore x p ∂law (physical p)) = 0 := by
  obtain ⟨ρ,hρ,r,hr,D,hD,C,hC,N,hS,hb⟩ := reference_envelope hp
  let S := Metric.closedBall p ρ
  have hpS : p ∈ S := Metric.mem_closedBall_self hρ.le
  let E (x : ℕ) := C*((x:ℝ)+2)^N
  have hEi : Integrable E (law (physical r)) := (profile_integrable hr N).const_mul C
  have hE2i : Integrable (fun x ↦ E x^2) (law (physical r)) := by
    simpa [E,mul_pow,← pow_mul] using (profile_integrable hr (N*2)).const_mul (C^2)
  have hm : ∀ᶠ q in 𝓝 p, AEStronglyMeasurable
      (fun x ↦ lawRatio r q x • score x q) (law (physical r)) := by
    filter_upwards [Metric.closedBall_mem_nhds p hρ] with q hq
    exact Measurable.of_discrete.aestronglyMeasurable
  have hi : Integrable (fun x ↦ lawRatio r p x • score x p) (law (physical r)) := by
    refine (hEi.const_mul D).mono'
      Measurable.of_discrete.aestronglyMeasurable
      (ae_of_all _ fun x ↦ ?_)
    rw [norm_smul,Real.norm_eq_abs,abs_of_pos (show 0<lawRatio r p x from Real.exp_pos _)]
    exact mul_le_mul (hb p hpS x).1 (hb p hpS x).2.1 (norm_nonneg _) hD.le
  have hbound : ∀ x q, q ∈ S → ‖weightedDerivative r q x‖ ≤ D*(E x+E x^2) := by
    intro x q hq
    rw [weightedDerivative,norm_smul,Real.norm_eq_abs,
      abs_of_pos (show 0<lawRatio r q x from Real.exp_pos _)]
    apply mul_le_mul (hb q hq x).1 _ (norm_nonneg _) hD.le
    refine (norm_add_le _ _).trans ?_
    rw [norm_outerScore]
    exact add_le_add (hb q hq x).2.2
      (pow_le_pow_left₀ (norm_nonneg _) (hb q hq x).2.1 2)
  have hd := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (μ:=law (physical r)) (F:=fun q x ↦ lawRatio r q x • score x q)
    (F':=fun q x ↦ weightedDerivative r q x) (s:=S)
    (bound:=fun x ↦ D*(E x+E x^2))
    (Metric.closedBall_mem_nhds p hρ) hm hi
    Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ hbound) ((hEi.add hE2i).const_mul D)
    (ae_of_all _ fun x q hq ↦ weightedScore_deriv r (hS hq) x)
  have he : (fun q ↦ ∫ x,lawRatio r q x • score x q ∂law (physical r)) =ᶠ[𝓝 p] fun _ ↦ 0 := by
    filter_upwards [Metric.closedBall_mem_nhds p hρ] with q hq
    rw [← integral_ratio hr (hS hq),score_integral_zero (hS hq)]
  have hz := (hd.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_const (0:V) p)
  rw [integral_ratio hr hp]
  exact hz

theorem score_memLp {p : V} (hp : p ∈ vectorDomain) (i : Fin 2) :
    MemLp (fun x ↦ score x p i) 2 (law (physical p)) := by
  apply (memLp_two_iff_integrable_sq Measurable.of_discrete.aestronglyMeasurable).mpr
  obtain ⟨ρ,hρ,r,hr,D,hD,C,hC,N,hS,hb⟩ := reference_envelope hp
  refine ((profile_integrable hp (N*2)).const_mul (C^2)).mono' Measurable.of_discrete.aestronglyMeasurable ?_
  filter_upwards with x
  rw [Real.norm_of_nonneg (sq_nonneg _)]
  have h := (PiLp.norm_apply_le (score x p) i).trans (hb p (Metric.mem_closedBall_self hρ.le) x).2.1
  have H := pow_le_pow_left₀ (norm_nonneg _) h 2
  simpa [Real.norm_eq_abs,sq_abs,mul_pow,← pow_mul] using H

theorem score_coord_mean {p : V} (hp : p ∈ vectorDomain) (i : Fin 2) :
    (∫ x,score x p i ∂law (physical p)) = 0 := by
  have h := congrArg (fun v : V ↦ v i) (score_integral_zero hp)
  change (pr i) (∫ x,score x p ∂law (physical p)) = 0 at h
  rw [← (pr i).integral_comp_comm (score_integrable hp)] at h
  exact h

@[expose] noncomputable def information (p : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  fun i j ↦ cov[fun x ↦ score x p i,fun x ↦ score x p j;law (physical p)]

theorem score_projection_memLp {p : V} (hp : p ∈ vectorDomain) (v : V) :
    MemLp (fun x ↦ ⟪score x p,v⟫_ℝ) 2 (law (physical p)) := by
  simp only [PiLp.inner_apply,Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (score_memLp hp i).mul_const (v i)

theorem score_projection_mean {p : V} (hp : p ∈ vectorDomain) (v : V) :
    (∫ x,⟪score x p,v⟫_ℝ ∂law (physical p)) = 0 := by
  let := law_probability (mem_physical hp)
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [integral_finsetSum _ (fun i _ ↦ ((score_memLp hp i).integrable (by norm_num)).mul_const (v i))]
  simp [MeasureTheory.integral_mul_const,score_coord_mean hp]

theorem score_projection_variance {p : V} (hp : p ∈ vectorDomain) (v : V) :
    Var[fun x ↦ ⟪score x p,v⟫_ℝ;law (physical p)] = ⟪op (information p) v,v⟫_ℝ := by
  let := law_probability (mem_physical hp)
  have h := score_memLp hp
  rw [← covariance_self (score_projection_memLp hp v).aemeasurable,
    real_inner_comm v (op (information p) v),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,
    Finset.mul_sum,information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem information_eq_outer_integral {p : V} (hp : p ∈ vectorDomain) :
    (∫ y, outerScore y p ∂law (physical p)) = op (information p) := by
  let := law_probability (mem_physical hp)
  apply ContinuousLinearMap.ext
  intro v
  apply WithLp.ofLp_injective
  funext i
  let ev : (V →L[ℝ] V) →L[ℝ] ℝ :=
    (pr i).comp (ContinuousLinearMap.apply ℝ V v)
  change ev (∫ y, outerScore y p ∂law (physical p)) = (op (information p) v) i
  rw [← ev.integral_comp_comm (outerScore_integrable hp)]
  change (∫ y, outerScore y p v i ∂law (physical p)) = _
  have he (y : ℕ) : outerScore y p v i = ∑ j, (score y p i * score y p j)*v j := by
    simp only [outerScore,InnerProductSpace.rankOne_def,ContinuousLinearMap.smulRight_apply,
      innerSL_apply_apply,PiLp.smul_apply,PiLp.inner_apply,Real.inner_apply,smul_eq_mul,
      Finset.sum_mul]
    exact Finset.sum_congr rfl fun j _ ↦ by ring
  simp_rw [he]
  have hInt (j : Fin 2) : Integrable (fun y ↦ score y p i*score y p j) (law (physical p)) :=
    (score_memLp hp i).integrable_mul (score_memLp hp j)
  rw [integral_finsetSum _ (fun j _ ↦ (hInt j).mul_const (v j))]
  simp_rw [integral_mul_const]
  have hi (j : Fin 2) : (∫ y, score y p i*score y p j ∂law (physical p)) = information p i j := by
    rw [information,covariance_eq_sub (score_memLp hp i) (score_memLp hp j),
      score_coord_mean hp i,zero_mul,sub_zero]
    rfl
  simp_rw [hi]
  rw [show (op (information p) v) i = (information p *ᵥ v.ofLp) i from
    congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
  rfl

theorem mean_hessian {p : V} (hp : p ∈ vectorDomain) :
    (∫ x, H x p ∂law (physical p)) = -op (information p) := by
  have h := integral_hessian_add_outer_zero hp
  rw [integral_add (hessian_integrable hp) (outerScore_integrable hp),
    information_eq_outer_integral hp] at h
  exact eq_neg_of_add_eq_zero_left h


theorem score_zero_coords {p : V} (hp : p ∈ vectorDomain) :
    0<score 0 p 0 ∧ score 0 p 1=0 := by
  have h : a 1 p=Real.exp (p 0) := by simp [a]
  constructor
  · have hr := r_bounds hp 0
    have hQ := Q_pos hp 0
    simp [score,da,dd,v,a,h]
    exact mul_pos (div_pos hr.1 hQ) (Real.exp_pos _)
  · simp [score,da,dd,v,a]

theorem score_one_shape_pos {p : V} (hp : p ∈ vectorDomain) : 0<score 1 p 1 := by
  have hr := r_bounds hp 1
  have hQ := Q_pos hp 1
  simp [score,da,dd,v,a]
  exact mul_pos (div_pos hr.1 hQ) (mul_pos (Real.exp_pos _) (Real.log_pos (by norm_num)))

theorem score_projection_zero {p : V} (hp : p ∈ vectorDomain) {u : V}
    (h : ∀ k, ⟪score k p,u⟫_ℝ=0) : u=0 := by
  have h0 := h 0
  simp only [PiLp.inner_apply,Real.inner_apply,Fin.sum_univ_two] at h0
  have hz := score_zero_coords hp
  rw [hz.2,zero_mul,add_zero] at h0
  have hu0 : u 0=0 := (mul_eq_zero.mp h0).resolve_left hz.1.ne'
  have h1 := h 1
  simp only [PiLp.inner_apply,Real.inner_apply,Fin.sum_univ_two,hu0,mul_zero,zero_add] at h1
  have hu1 : u 1=0 := (mul_eq_zero.mp h1).resolve_left (score_one_shape_pos hp).ne'
  ext i
  fin_cases i <;> simp [hu0,hu1]

theorem information_posDef {p : V} (hp : p ∈ vectorDomain) : (information p).PosDef := by
  let := law_probability (mem_physical hp)
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply,information,covariance_comm]
  intro x hx
  let u : V := WithLp.toLp 2 x
  suffices hv : 0<Var[fun k ↦ ⟪score k p,u⟫_ℝ;law (physical p)] by
    rw [score_projection_variance hp,real_inner_comm,Matrix.inner_toEuclideanCLM] at hv
    simpa [u] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (score_projection_memLp hp u) hzero
  rw [score_projection_mean hp u] at hae
  have hall (k : ℕ) : ⟪score k p,u⟫_ℝ=0 := by
    by_contra hn
    have hsub : ({k}:Set ℕ)⊆{j | ⟪score j p,u⟫_ℝ≠0} := by
      intro j hj
      have h : j=k := mem_singleton_iff.mp hj
      subst j
      exact hn
    have h := measure_mono (μ:=law (physical p)) hsub
    have hz : law (physical p) {j | ⟪score j p,u⟫_ℝ≠0}=0 := mem_ae_iff.mp hae
    rw [hz,law_cell] at h
    exact (not_le_of_gt (ENNReal.ofReal_pos.mpr (mass_pos_at (mem_physical hp) k))) h
  exact hx (congrArg WithLp.ofLp (score_projection_zero hp hall))

theorem scoreMoments {p : V} (hp : p ∈ vectorDomain) :
    ScoreMoments (law (physical p)) (fun k ↦ score k p) (information p) :=
  ⟨information_posDef hp,Measurable.of_discrete,
    score_projection_memLp hp,score_projection_mean hp,score_projection_variance hp⟩

end Asymptotics.DiscreteWeibull

end
