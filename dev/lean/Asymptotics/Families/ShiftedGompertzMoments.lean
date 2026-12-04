module

public import Asymptotics.Families.ShiftedGompertzLocal
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.MeasureTheory.Function.L2Space
import Mathlib.Tactic.FinCases

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.ShiftedGompertz

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

theorem L_continuous {q : V} (hq : q ∈ fitDomain) : Continuous (fun x ↦ L x q) := by
  have hc : ContinuousOn (fun x ↦ logDensity x (physical q)) (Ici 0) := by
    intro x hx
    have ha := (zero_lt_one.trans_le (factor_bounds hq hx).1).ne'
    unfold logDensity
    apply ContinuousAt.continuousWithinAt
    fun_prop (disch := assumption)
  exact hc.comp_continuous (continuous_id.max continuous_const) (fun x ↦ le_max_right x 0)

@[expose] noncomputable def ratio (r q : V) (x : ℝ) : ℝ := Real.exp (L x q-L x r)

theorem ratio_continuous {r q : V} (hr : r ∈ fitDomain) (hq : q ∈ fitDomain) :
    Continuous (ratio r q) :=
  Real.continuous_exp.comp ((L_continuous hq).sub (L_continuous hr))

theorem law_ratio {r q : V} (hr : r ∈ fitDomain) (hq : q ∈ fitDomain) :
    law (physical q) = (law (physical r)).withDensity (fun x ↦ ENNReal.ofReal (ratio r q x)) := by
  rw [law,law,← withDensity_mul (volume.restrict (Ioi (0:ℝ)))
    ((measurable_logDensity (physical r)).exp.ennreal_ofReal)
    ((ratio_continuous hr hq).measurable.ennreal_ofReal)]
  apply withDensity_congr_ae
  filter_upwards [ae_restrict_mem (μ:=volume) measurableSet_Ioi] with x hx
  change 0 < x at hx
  change ENNReal.ofReal (Real.exp (logDensity x (physical q))) = ENNReal.ofReal (Real.exp (logDensity x (physical r))) * ENNReal.ofReal (ratio r q x)
  rw [← ENNReal.ofReal_mul (Real.exp_pos _).le,ratio,L,L,clippedLog,clippedLog,max_eq_left hx.le,
    ← Real.exp_add]
  congr 2
  ring

theorem integral_ratio {r q : V} (hr : r ∈ fitDomain) (hq : q ∈ fitDomain)
    {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E] [CompleteSpace E] (f : ℝ → E) :
    (∫ x, f x ∂law (physical q)) = ∫ x, ratio r q x • f x ∂law (physical r) := by
  rw [law_ratio hr hq,integral_withDensity_eq_integral_toReal_smul
    ((ratio_continuous hr hq).measurable.ennreal_ofReal)
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  congr 1
  funext x
  rw [ENNReal.toReal_ofReal (show 0 ≤ ratio r q x from (Real.exp_pos _).le)]

theorem score_norm_bound {p : V} (hp : p ∈ interior) (x : ℝ) :
    ‖G x p‖ ≤ (p 0)⁻¹+(1+2*p 1)*max x 0+2 := by
  have h := score_coord_bounds hp (le_max_right x 0)
  let a := (p 0)⁻¹+(1+2*p 1)*max x 0
  have ha : 0 ≤ a := by
    have hb := hp.1
    have he := hp.2
    dsimp [a]
    positivity
  apply (sq_le_sq₀ (norm_nonneg _) (by change 0≤a+2; positivity)).mp
  rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_two]
  change (s0 (max x 0) p)^2+(s1 (max x 0) p)^2 ≤ (a+2)^2
  have h0 := (sq_le_sq₀ (abs_nonneg (s0 (max x 0) p)) ha).mpr h.1
  have h1 := (sq_le_sq₀ (abs_nonneg (s1 (max x 0) p)) (by norm_num : 0 ≤ (2:ℝ))).mpr h.2
  rw [sq_abs] at h0 h1
  nlinarith

theorem profile_integrable {p : V} (hp : p ∈ interior) (j : ℕ) :
    Integrable (fun x : ℝ ↦ (1+max x 0)^j) (law (physical p)) := by
  let R := p 0/2
  have hR : 0 < R := by have hb := hp.1; dsimp [R]; positivity
  have hR' : R < p 0 := by have hb := hp.1; dsimp [R]; linarith
  let C := Real.exp R*(Nat.factorial j:ℝ)/R^j
  have hc : 0 < (Nat.factorial j:ℝ) := by exact_mod_cast Nat.factorial_pos j
  refine ((exp_tilt_integrable (interior_subset hp) hR').const_mul C).mono' (by fun_prop) ?_
  filter_upwards [law_ae_pos (physical p)] with x hx
  rw [max_eq_left hx.le,Real.norm_of_nonneg (pow_nonneg (by positivity) _)]
  have h := Real.pow_div_factorial_le_exp (R*(1+x)) (mul_nonneg hR.le (by positivity)) j
  rw [mul_pow,div_le_iff₀ hc,show R*(1+x)=R+R*x by ring,Real.exp_add] at h
  dsimp [C]
  rw [div_mul_eq_mul_div]
  apply (le_div_iff₀ (pow_pos hR j)).mpr
  linarith only [h,show (1+x)^j*R^j=R^j*(1+x)^j by ring,
    show Real.exp R*(Nat.factorial j:ℝ)*Real.exp (R*x) =
      Real.exp R*Real.exp (R*x)*(Nat.factorial j:ℝ) by ring]

/-- A single heavier-tailed reference law and polynomial derivative profile
work uniformly on a fixed truth ball. -/
theorem reference_envelope {p : V} (hp : p ∈ interior) :
    ∃ ρ > 0, ∃ r ∈ interior, ∃ D > 0, ∃ C > 0,
      Metric.closedBall p ρ ⊆ interior ∧
      ∀ q ∈ Metric.closedBall p ρ, ∀ x : ℝ,
        ratio r q x ≤ D ∧ ‖G x q‖ ≤ C*(1+max x 0)^2 ∧
          ‖HH x q‖ ≤ C*(1+max x 0)^2 := by
  let ρ := min (p 0) (p 1)/2
  let r : V := !₂[p 0/2,p 1]
  have hb := hp.1
  have hη := hp.2
  have hr : r ∈ interior := ⟨by change 0<p 0/2; positivity, hp.2⟩
  have hρ : 0<ρ := by dsimp [ρ]; positivity
  have hρ0 : ρ ≤ p 0/2 := div_le_div_of_nonneg_right (min_le_left _ _) (by norm_num)
  have hρ1 : ρ ≤ p 1/2 := div_le_div_of_nonneg_right (min_le_right _ _) (by norm_num)
  let B := p 0+ρ
  let E := p 1+ρ
  let D := Real.exp (Real.log B+Real.log (1+E)-Real.log (p 0/2)+p 1)
  let C := ((p 0/2)⁻¹ + 1+2*E+2) +
    (((p 0/2)⁻¹^2+2*E+E^2)*‖B00‖+2*‖B01‖+‖B11‖)+1
  have hE : 0<E := by dsimp [E]; positivity
  have hB : 0<B := by dsimp [B]; positivity
  have hC : 0<C := by dsimp [C]; positivity
  have hcoord (q : V) (hq : q ∈ Metric.closedBall p ρ) (i : Fin 2) : |q i-p i| ≤ ρ := by
    have h := (PiLp.norm_apply_le (q-p) i).trans (Metric.mem_closedBall.mp hq)
    simpa [dist_eq_norm,Real.norm_eq_abs] using h
  have hsub : Metric.closedBall p ρ ⊆ interior := by
    intro q hq
    have h0 := (abs_le.mp (hcoord q hq 0)).1
    have h1 := (abs_le.mp (hcoord q hq 1)).1
    exact ⟨by linarith,by linarith⟩
  refine ⟨ρ,hρ,r,hr,D,Real.exp_pos _,C,hC,hsub,?_⟩
  intro q hq x
  let y := max x 0
  have hy : 0≤y := le_max_right _ _
  have hq0 : p 0/2 ≤ q 0 := by linarith [(abs_le.mp (hcoord q hq 0)).1]
  have hqB : q 0≤B := by dsimp [B]; linarith [(abs_le.mp (hcoord q hq 0)).2]
  have hq1 : q 1≤E := by dsimp [E]; linarith [(abs_le.mp (hcoord q hq 1)).2]
  have hqpos := hsub hq
  have hinv := (inv_le_inv₀ hqpos.1 (show 0<p 0/2 by positivity)).mpr hq0
  have hqη : 0 < q 1 := hqpos.2
  have hp2 : 0 < p 0/2 := by positivity
  have hprof : 1≤(1+y)^2 := by nlinarith
  have hprof1 : y≤(1+y)^2 := by nlinarith
  have hprof2 : y^2≤(1+y)^2 := by nlinarith
  refine ⟨?_,?_,?_⟩
  · change Real.exp (logDensity y (physical q)-logDensity y (physical r)) ≤ D
    apply Real.exp_le_exp.mpr
    have hU := logDensity_upper (interior_subset hqpos) hy
    have hL := logDensity_lower (interior_subset hr) hy
    have hlog := Real.log_le_log hqpos.1 hqB
    have hlog' := Real.log_le_log (show 0<1+q 1 by linarith) (show 1+q 1≤1+E by linarith)
    change logDensity y (physical q) ≤ Real.log (q 0)+Real.log (1+q 1)-q 0*y at hU
    change Real.log (p 0/2)-p 0/2*y-p 1≤logDensity y (physical r) at hL
    linarith [mul_le_mul_of_nonneg_right hq0 hy]
  · have h := score_norm_bound hqpos x
    change ‖G x q‖ ≤ C*(1+y)^2
    have h1 := mul_le_mul_of_nonneg_left hprof (show 0 ≤ (p 0/2)⁻¹ by positivity)
    have h2 := mul_le_mul_of_nonneg_left hprof1 (show 0≤1+2*E by positivity)
    have h3 := mul_le_mul_of_nonneg_right (show 1+2*q 1≤1+2*E by linarith) hy
    have h4 := mul_le_mul_of_nonneg_left hprof (by norm_num : 0≤(2:ℝ))
    dsimp [C]
    calc
      _ ≤ ((p 0/2)⁻¹+1+2*E+2)*(1+y)^2 := by change _ ≤ _ at h; linarith
      _ ≤ _ := mul_le_mul_of_nonneg_right (by linarith [show 0 ≤ (((p 0/2)⁻¹^2+2*E+E^2)*‖B00‖+2*‖B01‖+‖B11‖) by positivity]) (sq_nonneg _)
  · have h := hessian_norm_bound hqpos hy
    have hi := pow_le_pow_left₀ (inv_nonneg.mpr hqpos.1.le) hinv 2
    have hqE := pow_le_pow_left₀ hqη.le hq1 2
    have hcoef : 2*q 1+(q 1)^2 ≤ 2*E+E^2 := by linarith
    have h0 := mul_le_mul_of_nonneg_left hprof (sq_nonneg ((p 0/2)⁻¹))
    have h1 := mul_le_mul_of_nonneg_right hcoef (sq_nonneg y)
    have h2 := mul_le_mul_of_nonneg_left hprof2 (show 0≤2*E+E^2 by positivity)
    have hh := mul_le_mul_of_nonneg_right (show (q 0)⁻¹^2+(2*q 1+(q 1)^2)*y^2 ≤
        ((p 0/2)⁻¹^2+2*E+E^2)*(1+y)^2 by linarith) (norm_nonneg B00)
    have h3 := mul_le_mul_of_nonneg_left hprof1 (show 0≤2*‖B01‖ by positivity)
    have h4 := mul_le_mul_of_nonneg_left hprof (norm_nonneg B11)
    change ‖H y q‖ ≤ C*(1+y)^2
    calc
      _ ≤ (((p 0/2)⁻¹^2+2*E+E^2)*‖B00‖+2*‖B01‖+‖B11‖)*(1+y)^2 := by linarith
      _ ≤ _ := by
        dsimp [C]
        apply mul_le_mul_of_nonneg_right _ (sq_nonneg _)
        linarith [show 0 ≤ ((p 0/2)⁻¹+1+2*E+2) by positivity]

theorem ratio_deriv (r : V) {q : V} (hq : q ∈ interior) (x : ℝ) :
    HasFDerivAt (fun v ↦ ratio r v x) (ratio r q x • innerSL ℝ (G x q)) q :=
  ((log_deriv hq (le_max_right x 0)).sub_const (L x r)).exp

theorem ratio_integral {r q : V} (hr : r ∈ fitDomain) (hq : q ∈ fitDomain) :
    (∫ x,ratio r q x ∂law (physical r)) = 1 := by
  let := law_probability hq
  have h := integral_ratio hr hq (fun _ ↦ (1:ℝ))
  simpa [smul_eq_mul] using h.symm

theorem score_integrable {p : V} (hp : p ∈ interior) :
    Integrable (fun x ↦ G x p) (law (physical p)) := by
  obtain ⟨ρ,hρ,r,hr,D,hD,C,hC,hS,hb⟩ := reference_envelope hp
  exact ((profile_integrable hp 2).const_mul C).mono' (G_continuous hp).aestronglyMeasurable
    (ae_of_all _ fun x ↦ (hb p (Metric.mem_closedBall_self hρ.le) x).2.1)

theorem hessian_integrable {p : V} (hp : p ∈ interior) :
    Integrable (fun x ↦ HH x p) (law (physical p)) := by
  obtain ⟨ρ,hρ,r,hr,D,hD,C,hC,hS,hb⟩ := reference_envelope hp
  exact ((profile_integrable hp 2).const_mul C).mono' (HH_continuous hp).aestronglyMeasurable
    (ae_of_all _ fun x ↦ (hb p (Metric.mem_closedBall_self hρ.le) x).2.2)

theorem score_integral_zero {p : V} (hp : p ∈ interior) :
    (∫ x,G x p ∂law (physical p)) = 0 := by
  obtain ⟨ρ,hρ,r,hr,D,hD,C,hC,hS,hb⟩ := reference_envelope hp
  let S := Metric.closedBall p ρ
  have hpS : p ∈ S := Metric.mem_closedBall_self hρ.le
  let := law_probability (interior_subset hr)
  have hF : ∀ᶠ q in 𝓝 p, AEStronglyMeasurable (ratio r q) (law (physical r)) := by
    filter_upwards [Metric.closedBall_mem_nhds p hρ] with q hq
    exact (ratio_continuous (interior_subset hr) (interior_subset (hS hq))).aestronglyMeasurable
  have hi : Integrable (ratio r p) (law (physical r)) :=
    (integrable_const D).mono' (ratio_continuous (interior_subset hr) (interior_subset hp)).aestronglyMeasurable
      (ae_of_all _ fun x ↦ by rw [Real.norm_eq_abs,abs_of_pos (show 0<ratio r p x from Real.exp_pos _)]; exact (hb p hpS x).1)
  have hd := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (μ:=law (physical r)) (F:=fun q x ↦ ratio r q x)
    (F':=fun q x ↦ ratio r q x • innerSL ℝ (G x q)) (s:=S)
    (bound:=fun x ↦ (D*C)*(1+max x 0)^2)
    (Metric.closedBall_mem_nhds p hρ) hF hi
    (((ratio_continuous (interior_subset hr) (interior_subset hp)).smul
      ((innerSL ℝ).continuous.comp (G_continuous hp))).aestronglyMeasurable)
    (ae_of_all _ fun x q hq ↦ by
      rw [norm_smul,Real.norm_eq_abs,abs_of_pos (show 0<ratio r q x from Real.exp_pos _),innerSL_apply_norm]
      calc
        _ ≤ D*(C*(1+max x 0)^2) := mul_le_mul (hb q hq x).1 (hb q hq x).2.1
          (norm_nonneg _) hD.le
        _ = _ := by ring)
    ((profile_integrable hr 2).const_mul (D*C))
    (ae_of_all _ fun x q hq ↦ ratio_deriv r (hS hq) x)
  have he : (fun q ↦ ∫ x,ratio r q x ∂law (physical r)) =ᶠ[𝓝 p] fun _ ↦ 1 := by
    filter_upwards [Metric.closedBall_mem_nhds p hρ] with q hq
    exact ratio_integral (interior_subset hr) (interior_subset (hS hq))
  have hz := (hd.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_const (1:ℝ) p)
  let v := ∫ x,G x p ∂law (physical p)
  let ev : (V →L[ℝ] ℝ) →L[ℝ] ℝ := ContinuousLinearMap.apply ℝ ℝ v
  have hI : Integrable (fun x ↦ ratio r p x • innerSL ℝ (G x p)) (law (physical r)) := by
    refine ((profile_integrable hr 2).const_mul (D*C)).mono'
      (((ratio_continuous (interior_subset hr) (interior_subset hp)).smul
        ((innerSL ℝ).continuous.comp (G_continuous hp))).aestronglyMeasurable) ?_
    filter_upwards with x
    rw [norm_smul,Real.norm_eq_abs,abs_of_pos (show 0<ratio r p x from Real.exp_pos _),innerSL_apply_norm]
    exact (mul_le_mul (hb p hpS x).1 (hb p hpS x).2.1 (norm_nonneg _) hD.le).trans_eq (by ring)
  have h := congrArg ev hz
  rw [← ev.integral_comp_comm hI] at h
  change (∫ x, ratio r p x • ⟪G x p,v⟫_ℝ ∂law (physical r)) = 0 at h
  rw [← integral_ratio (interior_subset hr) (interior_subset hp)] at h
  simp_rw [show ∀ x : ℝ, ⟪G x p,v⟫_ℝ = ⟪v,G x p⟫_ℝ from fun x ↦ real_inner_comm _ _] at h
  change (∫ x, (innerSL ℝ v) (G x p) ∂law (physical p)) = 0 at h
  rw [(innerSL ℝ v).integral_comp_comm (score_integrable hp)] at h
  exact inner_self_eq_zero.mp h

@[expose] noncomputable def outerScore (x : ℝ) (q : V) : V →L[ℝ] V :=
  InnerProductSpace.rankOne ℝ (G x q) (G x q)

theorem norm_outerScore (x : ℝ) (q : V) : ‖outerScore x q‖ = ‖G x q‖^2 := by
  simp [outerScore,pow_two]

theorem continuous_outerScore {q : V} (hq : q ∈ interior) :
    Continuous (fun x ↦ outerScore x q) := by
  unfold outerScore
  exact ((InnerProductSpace.rankOne ℝ).continuous.comp (G_continuous hq)).clm_apply (G_continuous hq)

theorem outerScore_integrable {p : V} (hp : p ∈ interior) :
    Integrable (fun x ↦ outerScore x p) (law (physical p)) := by
  obtain ⟨ρ,hρ,r,hr,D,hD,C,hC,hS,hb⟩ := reference_envelope hp
  refine ((profile_integrable hp 4).const_mul (C^2)).mono'
    (continuous_outerScore hp).aestronglyMeasurable (ae_of_all _ fun x ↦ ?_)
  rw [norm_outerScore]
  have h := pow_le_pow_left₀ (norm_nonneg _) (hb p (Metric.mem_closedBall_self hρ.le) x).2.1 2
  simpa [mul_pow,← pow_mul] using h

@[expose] noncomputable def weightedDerivative (r q : V) (x : ℝ) : V →L[ℝ] V :=
  ratio r q x • (HH x q+outerScore x q)

theorem weightedScore_deriv (r : V) {q : V} (hq : q ∈ interior) (x : ℝ) :
    HasFDerivAt (fun w ↦ ratio r w x • G x w) (weightedDerivative r q x) q := by
  have h := (ratio_deriv r hq x).smul (score_deriv hq (le_max_right x 0))
  refine h.congr_fderiv ?_
  ext v
  simp [weightedDerivative,outerScore,InnerProductSpace.rankOne_def,
    ContinuousLinearMap.smulRight_apply,smul_smul,smul_add,G,HH]

set_option maxHeartbeats 600000 in
theorem integral_hessian_add_outer_zero {p : V} (hp : p ∈ interior) :
    (∫ x,HH x p+outerScore x p ∂law (physical p)) = 0 := by
  obtain ⟨ρ,hρ,r,hr,D,hD,C,hC,hS,hb⟩ := reference_envelope hp
  let S := Metric.closedBall p ρ
  have hpS : p ∈ S := Metric.mem_closedBall_self hρ.le
  let E (x : ℝ) := C*(1+max x 0)^2
  have hEi : Integrable E (law (physical r)) := (profile_integrable hr 2).const_mul C
  have hE2i : Integrable (fun x ↦ E x^2) (law (physical r)) := by
    simpa [E,mul_pow,← pow_mul] using (profile_integrable hr 4).const_mul (C^2)
  have hm : ∀ᶠ q in 𝓝 p, AEStronglyMeasurable
      (fun x ↦ ratio r q x • G x q) (law (physical r)) := by
    filter_upwards [Metric.closedBall_mem_nhds p hρ] with q hq
    exact ((ratio_continuous (interior_subset hr) (interior_subset (hS hq))).smul
      (G_continuous (hS hq))).aestronglyMeasurable
  have hi : Integrable (fun x ↦ ratio r p x • G x p) (law (physical r)) := by
    refine (hEi.const_mul D).mono'
      (((ratio_continuous (interior_subset hr) (interior_subset hp)).smul (G_continuous hp)).aestronglyMeasurable)
      (ae_of_all _ fun x ↦ ?_)
    rw [norm_smul,Real.norm_eq_abs,abs_of_pos (show 0<ratio r p x from Real.exp_pos _)]
    exact mul_le_mul (hb p hpS x).1 (hb p hpS x).2.1 (norm_nonneg _) hD.le
  have hbound : ∀ x q, q ∈ S → ‖weightedDerivative r q x‖ ≤ D*(E x+E x^2) := by
    intro x q hq
    rw [weightedDerivative,norm_smul,Real.norm_eq_abs,
      abs_of_pos (show 0<ratio r q x from Real.exp_pos _)]
    apply mul_le_mul (hb q hq x).1 _ (norm_nonneg _) hD.le
    refine (norm_add_le _ _).trans ?_
    rw [norm_outerScore]
    exact add_le_add (hb q hq x).2.2
      (pow_le_pow_left₀ (norm_nonneg _) (hb q hq x).2.1 2)
  have hd := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (μ:=law (physical r)) (F:=fun q x ↦ ratio r q x • G x q)
    (F':=fun q x ↦ weightedDerivative r q x) (s:=S)
    (bound:=fun x ↦ D*(E x+E x^2))
    (Metric.closedBall_mem_nhds p hρ) hm hi
    (((ratio_continuous (interior_subset hr) (interior_subset hp)).smul
      ((HH_continuous hp).add (continuous_outerScore hp))).aestronglyMeasurable)
    (ae_of_all _ hbound) ((hEi.add hE2i).const_mul D)
    (ae_of_all _ fun x q hq ↦ weightedScore_deriv r (hS hq) x)
  have he : (fun q ↦ ∫ x,ratio r q x • G x q ∂law (physical r)) =ᶠ[𝓝 p] fun _ ↦ 0 := by
    filter_upwards [Metric.closedBall_mem_nhds p hρ] with q hq
    rw [← integral_ratio (interior_subset hr) (interior_subset (hS hq)),score_integral_zero (hS hq)]
  have hz := (hd.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_const (0:V) p)
  rw [integral_ratio (interior_subset hr) (interior_subset hp)]
  exact hz

theorem score_memLp {p : V} (hp : p ∈ interior) (i : Fin 2) :
    MemLp (fun x ↦ G x p i) 2 (law (physical p)) := by
  apply (memLp_two_iff_integrable_sq (((PiLp.continuous_apply 2 _ i).comp (G_continuous hp)).aestronglyMeasurable)).mpr
  obtain ⟨ρ,hρ,r,hr,D,hD,C,hC,hS,hb⟩ := reference_envelope hp
  refine ((profile_integrable hp 4).const_mul (C^2)).mono' ((((PiLp.continuous_apply 2 _ i).comp (G_continuous hp)).pow 2).aestronglyMeasurable) ?_
  filter_upwards with x
  rw [Real.norm_of_nonneg (sq_nonneg _)]
  have h := (PiLp.norm_apply_le (G x p) i).trans (hb p (Metric.mem_closedBall_self hρ.le) x).2.1
  have H := pow_le_pow_left₀ (norm_nonneg _) h 2
  simpa [Real.norm_eq_abs,sq_abs,mul_pow,← pow_mul] using H

theorem score_coord_mean {p : V} (hp : p ∈ interior) (i : Fin 2) :
    (∫ x,G x p i ∂law (physical p)) = 0 := by
  have h := congrArg (fun v : V ↦ v i) (score_integral_zero hp)
  change (pr i) (∫ x,G x p ∂law (physical p)) = 0 at h
  rw [← (pr i).integral_comp_comm (score_integrable hp)] at h
  exact h

@[expose] noncomputable def information (p : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  fun i j ↦ cov[fun x ↦ G x p i,fun x ↦ G x p j;law (physical p)]

theorem score_projection_memLp {p : V} (hp : p ∈ interior) (v : V) :
    MemLp (fun x ↦ ⟪G x p,v⟫_ℝ) 2 (law (physical p)) := by
  simp only [PiLp.inner_apply,Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (score_memLp hp i).mul_const (v i)

theorem score_projection_mean {p : V} (hp : p ∈ interior) (v : V) :
    (∫ x,⟪G x p,v⟫_ℝ ∂law (physical p)) = 0 := by
  let := law_probability (interior_subset hp)
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [integral_finsetSum _ (fun i _ ↦ ((score_memLp hp i).integrable (by norm_num)).mul_const (v i))]
  simp [MeasureTheory.integral_mul_const,score_coord_mean hp]

theorem score_projection_variance {p : V} (hp : p ∈ interior) (v : V) :
    Var[fun x ↦ ⟪G x p,v⟫_ℝ;law (physical p)] = ⟪op (information p) v,v⟫_ℝ := by
  let := law_probability (interior_subset hp)
  have h := score_memLp hp
  rw [← covariance_self (score_projection_memLp hp v).aemeasurable,
    real_inner_comm v (op (information p) v),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,
    Finset.mul_sum,information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem t_tendsto_zero {p : V} (hp : p ∈ interior) :
    Tendsto (fun x ↦ t x p) atTop (𝓝 0) :=
  Real.tendsto_exp_atBot.comp (tendsto_id.const_mul_atTop_of_neg (neg_neg_of_pos hp.1))

theorem A_tendsto {p : V} (hp : p ∈ interior) :
    Tendsto (fun x ↦ A x p) atTop (𝓝 (1+p 1)) := by
  simpa [A] using (tendsto_const_nhds (x:=(1:ℝ))).add
    (((tendsto_const_nhds (x:=(1:ℝ))).sub (t_tendsto_zero hp)).const_mul (p 1))

theorem s1_tendsto {p : V} (hp : p ∈ interior) :
    Tendsto (fun x ↦ s1 x p) atTop (𝓝 ((1+p 1)⁻¹)) := by
  have hn : 1+p 1 ≠ 0 := by have h := hp.2; linarith
  have h := (t_tendsto_zero hp).neg.add
    (((tendsto_const_nhds (x:=(1:ℝ))).sub (t_tendsto_zero hp)).div (A_tendsto hp) hn)
  simpa [s1,one_div] using h

theorem s0_slope {p : V} (hp : p ∈ interior) :
    Tendsto (fun x ↦ s0 x p / x) atTop (𝓝 (-1)) := by
  have hn : 1+p 1 ≠ 0 := by have h := hp.2; linarith
  have h := (((tendsto_inv_atTop_zero.const_mul (p 0)⁻¹).sub_const 1).add
    ((t_tendsto_zero hp).const_mul (p 1))).add
    (((t_tendsto_zero hp).const_mul (p 1)).div (A_tendsto hp) hn)
  simp only [mul_zero,zero_sub,add_zero,zero_div] at h
  apply h.congr'
  filter_upwards [eventually_gt_atTop (0:ℝ)] with x hx
  unfold s0
  simp only [Pi.div_apply]
  field_simp [hx.ne']
  <;> ring

theorem score_projection_constant {p : V} (hp : p ∈ interior) {v : V} {c : ℝ}
    (h : ∀ x > 0, ⟪G x p,v⟫_ℝ=c) : v=0 := by
  have he (x : ℝ) (hx : 0≤x) :
      ⟪G x p,v⟫_ℝ=s0 x p*v 0+s1 x p*v 1 := by
    simp [G,score,max_eq_left hx,PiLp.inner_apply,Fin.sum_univ_two,mul_comm]
  have hlim := ((s0_slope hp).mul_const (v 0)).add
    (((s1_tendsto hp).mul tendsto_inv_atTop_zero).mul_const (v 1))
  simp only [neg_mul,one_mul,mul_zero,zero_mul,add_zero] at hlim
  have hz : Tendsto (fun x : ℝ ↦ c*x⁻¹) atTop (𝓝 0) := by
    simpa using tendsto_inv_atTop_zero.const_mul c
  have hE : (fun x : ℝ ↦ s0 x p/x*v 0+s1 x p*x⁻¹*v 1) =ᶠ[atTop] (fun x ↦ c*x⁻¹) := by
    filter_upwards [eventually_gt_atTop (0:ℝ)] with x hx
    have H := h x hx
    rw [he x hx.le] at H
    rw [← H,div_eq_mul_inv]
    ring
  have hv0 : v 0=0 := by
    have h := tendsto_nhds_unique (hlim.congr' hE) hz
    linarith
  have ht : Tendsto (fun x : ℝ ↦ s1 x p*v 1) atTop (𝓝 ((1+p 1)⁻¹*v 1)) :=
    (s1_tendsto hp).mul_const _
  have hEt : (fun x : ℝ ↦ s1 x p*v 1) =ᶠ[atTop] fun _ ↦ c := by
    filter_upwards [eventually_gt_atTop (0:ℝ)] with x hx
    have H := h x hx
    rw [he x hx.le,hv0,mul_zero,zero_add] at H
    exact H
  have ht' := tendsto_nhds_unique (ht.congr' hEt) tendsto_const_nhds
  have hzero : ⟪G 0 p,v⟫_ℝ=c := by
    have hcont : Continuous (fun x : ℝ ↦ ⟪G x p,v⟫_ℝ) := (G_continuous hp).inner continuous_const
    have ht : Tendsto (fun x : ℝ ↦ ⟪G x p,v⟫_ℝ) (𝓝[>] 0) (𝓝 ⟪G 0 p,v⟫_ℝ) :=
      hcont.continuousAt.continuousWithinAt
    have hE : (fun x : ℝ ↦ ⟪G x p,v⟫_ℝ) =ᶠ[𝓝[>] 0] fun _ ↦ c := by
      filter_upwards [self_mem_nhdsWithin] with x hx
      exact h x hx
    exact tendsto_nhds_unique (ht.congr' hE) tendsto_const_nhds
  rw [he 0 le_rfl,hv0,mul_zero,zero_add] at hzero
  simp [s1,t,A] at hzero
  have hv1 : v 1=0 := by
    have hpos : 0 < (1+p 1)⁻¹+1 := by have h := hp.2; positivity
    have hz : ((1+p 1)⁻¹+1)*v 1=0 := by linarith
    exact (mul_eq_zero.mp hz).resolve_left hpos.ne'
  ext i
  fin_cases i <;> simp [hv0,hv1]

theorem information_posDef {p : V} (hp : p ∈ interior) : (information p).PosDef := by
  let := law_probability (interior_subset hp)
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply,information,covariance_comm]
  intro x hx
  let v : V := WithLp.toLp 2 x
  suffices hv : 0 < Var[fun y ↦ ⟪G y p,v⟫_ℝ;law (physical p)] by
    rw [score_projection_variance hp,real_inner_comm,Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (score_projection_memLp hp v) hzero
  have hac : volume.restrict (Ioi (0:ℝ)) ≪ law (physical p) := by
    unfold law
    apply withDensity_absolutelyContinuous' (measurable_logDensity (physical p)).exp.ennreal_ofReal.aemeasurable
    exact ae_of_all _ fun x ↦ (ENNReal.ofReal_pos.mpr (Real.exp_pos _)).ne'
  have he := Measure.eqOn_open_of_ae_eq (hac.ae_eq hae) isOpen_Ioi
    ((G_continuous hp).inner continuous_const).continuousOn continuous_const.continuousOn
  exact hx (congrArg WithLp.ofLp (score_projection_constant hp (fun x hx ↦ he hx)))

theorem scoreMoments {p : V} (hp : p ∈ interior) :
    ScoreMoments (law (physical p)) (fun x ↦ G x p) (information p) :=
  ⟨information_posDef hp,(G_continuous hp).measurable,
    score_projection_memLp hp,score_projection_mean hp,score_projection_variance hp⟩

theorem information_eq_outer_integral {p : V} (hp : p ∈ interior) :
    (∫ y, outerScore y p ∂law (physical p)) = op (information p) := by
  let := law_probability (interior_subset hp)
  apply ContinuousLinearMap.ext
  intro v
  apply WithLp.ofLp_injective
  funext i
  let ev : (V →L[ℝ] V) →L[ℝ] ℝ :=
    (pr i).comp (ContinuousLinearMap.apply ℝ V v)
  change ev (∫ y, outerScore y p ∂law (physical p)) = (op (information p) v) i
  rw [← ev.integral_comp_comm (outerScore_integrable hp)]
  change (∫ y, outerScore y p v i ∂law (physical p)) = _
  have he (y : ℝ) : outerScore y p v i = ∑ j, (G y p i * G y p j)*v j := by
    simp only [outerScore,InnerProductSpace.rankOne_def,ContinuousLinearMap.smulRight_apply,
      innerSL_apply_apply,PiLp.smul_apply,PiLp.inner_apply,Real.inner_apply,smul_eq_mul,
      Finset.sum_mul]
    exact Finset.sum_congr rfl fun j _ ↦ by ring
  simp_rw [he]
  have hInt (j : Fin 2) : Integrable (fun y ↦ G y p i*G y p j) (law (physical p)) :=
    (score_memLp hp i).integrable_mul (score_memLp hp j)
  rw [integral_finsetSum _ (fun j _ ↦ (hInt j).mul_const (v j))]
  simp_rw [integral_mul_const]
  have hi (j : Fin 2) : (∫ y, G y p i*G y p j ∂law (physical p)) = information p i j := by
    rw [information,covariance_eq_sub (score_memLp hp i) (score_memLp hp j),
      score_coord_mean hp i,zero_mul,sub_zero]
    rfl
  simp_rw [hi]
  rw [show (op (information p) v) i = (information p *ᵥ v.ofLp) i from
    congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
  rfl

theorem mean_hessian {p : V} (hp : p ∈ interior) :
    (∫ x, HH x p ∂law (physical p)) = -op (information p) := by
  have h := integral_hessian_add_outer_zero hp
  rw [integral_add (hessian_integrable hp) (outerScore_integrable hp),
    information_eq_outer_integral hp] at h
  exact eq_neg_of_add_eq_zero_left h

end Asymptotics.ShiftedGompertz

end
