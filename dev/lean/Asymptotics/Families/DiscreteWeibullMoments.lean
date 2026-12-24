module

public import Asymptotics.Families.DiscreteWeibullLocal
import Mathlib.MeasureTheory.Function.L2Space
public import Asymptotics.Basic.DominatedScore

set_option linter.style.header false

/-! # Score moments using a fixed reference law

## Deviations
The reference law dominates the densities on a neighborhood of the truth.
The original parameter domain and likelihood are unchanged.
-/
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

/-- Use a heavier-tailed reference law as the base measure. Its density
ratios are bounded and the common derivative profile is square-integrable. -/
theorem scoreIdentities {p : V} (hp : p ∈ vectorDomain) :
    ScoreIdentities (law (physical p)) (fun x ↦ score x p) (fun x ↦ H x p) := by
  obtain ⟨ρ,hρ,r,hr,D,hD,C,hC,N,hS,hb⟩ := reference_envelope hp
  let := law_probability (mem_physical hr)
  let E (x : ℕ) := C*((x:ℝ)+2)^N
  have he : Integrable E (law (physical r)) := (profile_integrable hr N).const_mul C
  have he2 : Integrable (fun x ↦ (E x)^2) (law (physical r)) := by
    simpa only [E,mul_pow,← pow_mul] using (profile_integrable hr (N*2)).const_mul (C^2)
  have hw : Integrable (fun x ↦ D*(1+(E x)^2+E x)) (law (physical r)) :=
    (((integrable_const (1:ℝ)).add he2).add he).const_mul D
  refine dominatedScore (fun x q ↦ lawRatio r q x) score H (Metric.closedBall_mem_nhds p hρ)
    (law_ratio hr hp) (fun _ _ ↦ Measurable.of_discrete) (fun _ _ ↦ Measurable.of_discrete)
    Measurable.of_discrete (fun _ hq ↦ ratio_integral hr (hS hq))
    (fun _ _ _ ↦ (Real.exp_pos _).le) (fun x _ hq ↦ lawRatio_deriv r (hS hq) x)
    (fun x _ hq ↦ score_deriv (hS hq) x) hw ?_
  intro x q hq
  obtain ⟨hd,hs,hh⟩ := hb q hq x
  exact mul_le_mul hd (add_le_add (add_le_add le_rfl
    (pow_le_pow_left₀ (norm_nonneg _) hs 2)) hh) (by positivity) hD.le

theorem score_integrable {p : V} (hp : p ∈ vectorDomain) :
    Integrable (fun x ↦ score x p) (law (physical p)) :=
  (scoreIdentities hp).integrable

theorem hessian_integrable {p : V} (hp : p ∈ vectorDomain) :
    Integrable (fun x ↦ H x p) (law (physical p)) :=
  (scoreIdentities hp).hessian

theorem score_integral_zero {p : V} (hp : p ∈ vectorDomain) :
    (∫ x,score x p ∂law (physical p)) = 0 :=
  (scoreIdentities hp).centered

@[expose] noncomputable def outerScore (x : ℕ) (q : V) : V →L[ℝ] V :=
  InnerProductSpace.rankOne ℝ (score x q) (score x q)

theorem norm_outerScore (x : ℕ) (q : V) : ‖outerScore x q‖ = ‖score x q‖^2 := by
  simp [outerScore,pow_two]

theorem outerScore_integrable {p : V} (hp : p ∈ vectorDomain) :
    Integrable (fun x ↦ outerScore x p) (law (physical p)) :=
  (scoreIdentities hp).outer

@[expose] noncomputable def weightedDerivative (r q : V) (x : ℕ) : V →L[ℝ] V :=
  lawRatio r q x • (H x q+outerScore x q)

theorem weightedScore_deriv (r : V) {q : V} (hq : q ∈ vectorDomain) (x : ℕ) :
    HasFDerivAt (fun w ↦ lawRatio r w x • score x w) (weightedDerivative r q x) q := by
  have h := (lawRatio_deriv r hq x).smul (score_deriv hq x)
  refine h.congr_fderiv ?_
  ext v
  simp [weightedDerivative,outerScore,InnerProductSpace.rankOne_def,
    ContinuousLinearMap.smulRight_apply,smul_smul,smul_add]

theorem integral_hessian_add_outer_zero {p : V} (hp : p ∈ vectorDomain) :
    (∫ x,H x p+outerScore x p ∂law (physical p)) = 0 := by
  rw [integral_add (hessian_integrable hp) (outerScore_integrable hp)]
  rw [(scoreIdentities hp).mean]
  exact neg_add_cancel _

theorem score_memLp {p : V} (hp : p ∈ vectorDomain) (i : Fin 2) :
    MemLp (fun x ↦ score x p i) 2 (law (physical p)) := by
  apply (memLp_two_iff_integrable_sq Measurable.of_discrete.aestronglyMeasurable).mpr
  exact (scoreIdentities hp).coord_sq i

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
  exact scoreCovariance_variance (score_projection_memLp hp) v

theorem information_eq_outer_integral {p : V} (hp : p ∈ vectorDomain) :
    (∫ y, outerScore y p ∂law (physical p)) = op (information p) := by
  let := law_probability (mem_physical hp)
  refine (scoreIdentities hp).matrix (I := information p) ?_
  intro i j
  rw [information,covariance_eq_sub (score_memLp hp i) (score_memLp hp j),
    score_coord_mean hp i,zero_mul,sub_zero]
  rfl

theorem mean_hessian {p : V} (hp : p ∈ vectorDomain) :
    (∫ x, H x p ∂law (physical p)) = -op (information p) := by
  rw [← information_eq_outer_integral hp]
  exact (scoreIdentities hp).mean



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
  refine (ScoreMoments.of_projections Measurable.of_discrete (score_projection_memLp hp)
    (score_projection_mean hp) fun u hae ↦ score_projection_zero hp fun k ↦ ?_).posDef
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

theorem scoreMoments {p : V} (hp : p ∈ vectorDomain) :
    ScoreMoments (law (physical p)) (fun k ↦ score k p) (information p) :=
  ⟨information_posDef hp,Measurable.of_discrete,
    score_projection_memLp hp,score_projection_mean hp,score_projection_variance hp⟩

end Asymptotics.DiscreteWeibull

end
