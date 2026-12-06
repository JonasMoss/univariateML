module

public import Asymptotics.Families.DiscreteWeibullConfine
public import Asymptotics.Local.Gaussian
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.Calculus.Deriv.Inv
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Tactic.FinCases

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace
open UnivariateML.DiscreteWeibull

namespace Asymptotics.DiscreteWeibull

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
local notation "R1" => InnerProductSpace.rankOne ℝ
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

@[expose] def physical (p : V) : Param := (p 0,p 1)
@[expose] def vectorDomain : Set V := {p | 0<p 1}

theorem mem_physical {p : V} (hp : p ∈ vectorDomain) : physical p∈domain := ⟨mem_univ _,hp⟩

@[expose] noncomputable def v (k : ℕ) : V := !₂[1,Real.log (k:ℝ)]
@[expose] noncomputable def a (k : ℕ) (p : V) : ℝ :=
  if k=0 then 0 else Real.exp (p 0+p 1*Real.log (k:ℝ))

@[expose] noncomputable def da (k : ℕ) (p : V) : V := a k p • v k
@[expose] noncomputable def ha (k : ℕ) (p : V) : V →L[ℝ] V := a k p • R1 (v k) (v k)

@[expose] noncomputable def d (k : ℕ) (p : V) : ℝ := a (k+1) p-a k p
@[expose] noncomputable def dd (k : ℕ) (p : V) : V := da (k+1) p-da k p
@[expose] noncomputable def hd (k : ℕ) (p : V) : V →L[ℝ] V := ha (k+1) p-ha k p

@[expose] noncomputable def r (k : ℕ) (p : V) : ℝ := Real.exp (-d k p)
@[expose] noncomputable def Q (k : ℕ) (p : V) : ℝ := 1-r k p

@[expose] noncomputable def L (k : ℕ) (p : V) : ℝ := Real.log (mass k (physical p))

@[expose] noncomputable def score (k : ℕ) (p : V) : V :=
  -da k p+(r k p/Q k p) • dd k p

@[expose] noncomputable def H (k : ℕ) (p : V) : V →L[ℝ] V :=
  -ha k p+(r k p/Q k p) • hd k p-(r k p/(Q k p)^2) • R1 (dd k p) (dd k p)

theorem a_nonneg (k : ℕ) (p : V) : 0≤a k p := by unfold a; split <;> positivity

theorem d_pos {p : V} (hp : p ∈ vectorDomain) (k : ℕ) : 0<d k p := by
  by_cases hk : k=0
  · subst k; simp [d,a,Real.exp_pos]
  · have h := gap_positive_lower (mem_physical hp) (Nat.pos_of_ne_zero hk)
    have h' : 0<Real.exp (p 0)*(p 1)/((k:ℝ)+1) := div_pos
      (mul_pos (Real.exp_pos _) hp) (by positivity)
    have he : d k p = Real.exp (endpoint (k+1) (physical p))-Real.exp (endpoint k (physical p)) := by
      simp [d,a,hk,endpoint,physical]
    rw [he]
    exact h'.trans_le h

theorem r_bounds {p : V} (hp : p ∈ vectorDomain) (k : ℕ) : 0<r k p ∧ r k p<1 :=
  ⟨Real.exp_pos _,Real.exp_lt_one_iff.mpr (neg_lt_zero.mpr (d_pos hp k))⟩

theorem Q_pos {p : V} (hp : p ∈ vectorDomain) (k : ℕ) : 0<Q k p :=
  sub_pos.mpr (r_bounds hp k).2

theorem log_eq {p : V} (hp : p ∈ vectorDomain) (k : ℕ) :
    L k p = -a k p+Real.log (Q k p) := by
  have hs (j : ℕ) : survival j (physical p)=Real.exp (-a j p) := by
    by_cases h : j=0 <;> simp [survival,a,h,endpoint,physical]
  have hm : mass k (physical p)=Real.exp (-a k p)*Q k p := by
    rw [mass,hs,hs,Q,r,d,mul_sub,mul_one,← Real.exp_add]
    congr 2
    ring
  rw [L,hm,Real.log_mul (Real.exp_pos _).ne' (Q_pos hp k).ne',Real.log_exp]

theorem a_deriv (k : ℕ) (p : V) :
    HasFDerivAt (a k) (innerSL ℝ (da k p)) p := by
  by_cases h : k=0
  · subst k
    have he : a 0 = fun _ : V ↦ (0:ℝ) := by funext q; simp [a]
    simp only [he,da,zero_smul,map_zero]
    exact hasFDerivAt_const 0 p
  · have hD := (((pr 0).hasFDerivAt (x:=p)).add
      (((pr 1).hasFDerivAt (x:=p)).mul_const (Real.log (k:ℝ)))).exp
    convert hD using 1
    · funext q; simp [a,h]
    · ext u
      simp [da,a,h,v,PiLp.inner_apply,Fin.sum_univ_two,smul_eq_mul]
      ring

theorem da_deriv (k : ℕ) (p : V) :
    HasFDerivAt (da k) (ha k p) p := by
  have h := (a_deriv k p).smul_const (v k)
  apply h.congr_fderiv
  ext u i
  simp [ha,da,InnerProductSpace.rankOne_def,ContinuousLinearMap.smulRight_apply,
    smul_eq_mul]
  ring

theorem d_deriv (k : ℕ) (p : V) :
    HasFDerivAt (d k) (innerSL ℝ (dd k p)) p := by
  have h := (a_deriv (k+1) p).sub (a_deriv k p)
  rw [dd,map_sub]
  exact h

theorem dd_deriv (k : ℕ) (p : V) : HasFDerivAt (dd k) (hd k p) p :=
  (da_deriv (k+1) p).sub (da_deriv k p)

theorem r_deriv (k : ℕ) (p : V) :
    HasFDerivAt (r k) (-(r k p) • innerSL ℝ (dd k p)) p := by
  have h := (d_deriv k p).neg.exp
  refine h.congr_fderiv ?_
  ext u
  simp [r,smul_eq_mul]

theorem Q_deriv (k : ℕ) (p : V) :
    HasFDerivAt (Q k) (r k p • innerSL ℝ (dd k p)) p := by
  have h := (r_deriv k p).const_sub 1
  refine h.congr_fderiv ?_
  ext u
  simp [smul_eq_mul]

theorem ratio_deriv {p : V} (hp : p ∈ vectorDomain) (k : ℕ) :
    HasFDerivAt (fun q ↦ r k q/Q k q)
      (-(r k p/(Q k p)^2) • innerSL ℝ (dd k p)) p := by
  have h := (r_deriv k p).mul
    ((hasDerivAt_inv (Q_pos hp k).ne').comp_hasFDerivAt p (Q_deriv k p))
  convert h using 1
  · funext q; simp [div_eq_mul_inv]
  · ext u
    simp [smul_eq_mul,ContinuousLinearMap.comp_apply]
    field_simp [(Q_pos hp k).ne']
    unfold Q
    ring

theorem log_deriv {p : V} (hp : p ∈ vectorDomain) (k : ℕ) :
    HasFDerivAt (L k) (innerSL ℝ (score k p)) p := by
  have h := (a_deriv k p).neg.add ((Q_deriv k p).log (Q_pos hp k).ne')
  have he : (L k) =ᶠ[𝓝 p] (fun q ↦ -a k q+Real.log (Q k q)) := by
    have ho : IsOpen vectorDomain := isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1)
    filter_upwards [ho.mem_nhds hp] with q hq
    exact log_eq hq k
  apply (h.congr_of_eventuallyEq he).congr_fderiv
  ext u
  simp [score,smul_eq_mul,div_eq_mul_inv]
  ring

theorem score_deriv {p : V} (hp : p ∈ vectorDomain) (k : ℕ) :
    HasFDerivAt (score k) (H k p) p := by
  have h := (da_deriv k p).neg.add ((ratio_deriv hp k).smul (dd_deriv k p))
  have hh : HasFDerivAt (score k) _ p := h
  apply hh.congr_fderiv
  ext u i
  simp [H,InnerProductSpace.rankOne_def,ContinuousLinearMap.smulRight_apply,smul_eq_mul]
  ring

theorem hazard_bound {p : V} {M : ℝ} (hM : 0<M) (hp : p ∈ vectorDomain)
    (h0 : |p 0|≤M) (h1 : p 1≤M) (k : ℕ) :
    a k p≤Real.exp M*((k:ℝ)+1)^M := by
  by_cases hk : k=0
  · simp [a,hk,(Real.exp_pos M).le]
  · have hkR : 1≤(k:ℝ) := by exact_mod_cast Nat.pos_of_ne_zero hk
    rw [a,ite_eq_right hk,Real.exp_add,show Real.exp (p 1*Real.log (k:ℝ))=(k:ℝ)^p 1 by
      rw [mul_comm,← Real.rpow_def_of_pos (zero_lt_one.trans_le hkR)]]
    have h := Real.rpow_le_rpow_of_exponent_le hkR h1
    have h' := Real.rpow_le_rpow (show 0≤(k:ℝ) by positivity) (show (k:ℝ)≤(k:ℝ)+1 by linarith) hM.le
    exact mul_le_mul (Real.exp_le_exp.mpr ((le_abs_self _).trans h0)) (h.trans h')
      (Real.rpow_nonneg (by positivity) _) (Real.exp_pos _).le

theorem norm_v_bound (k : ℕ) : ‖v k‖≤(k:ℝ)+1 := by
  have hlog : |Real.log (k:ℝ)|≤(k:ℝ) := by
    by_cases hk : k=0
    · simp [hk]
    · have hkR : 1≤(k:ℝ) := by exact_mod_cast Nat.pos_of_ne_zero hk
      rw [abs_of_nonneg (Real.log_nonneg hkR)]
      linarith [Real.log_le_sub_one_of_pos (zero_lt_one.trans_le hkR)]
  apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
  rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_two]
  change 1^2+(Real.log (k:ℝ))^2≤((k:ℝ)+1)^2
  have h := pow_le_pow_left₀ (abs_nonneg _) hlog 2
  rw [sq_abs] at h
  nlinarith [Nat.cast_nonneg (α:=ℝ) k]

theorem gap_lower_box {p : V} {m M : ℝ} (hm : 0<m) (h0 : |p 0|≤M) (h1 : m≤p 1)
    (k : ℕ) : Real.exp (-M)*min m 1/((k:ℝ)+1)≤d k p := by
  have hp : p ∈ vectorDomain := hm.trans_le h1
  have he : Real.exp (-M)≤Real.exp (p 0) := Real.exp_le_exp.mpr (by linarith [(abs_le.mp h0).1])
  by_cases hk : k=0
  · subst k
    simp [d,a]
    exact (mul_le_of_le_one_right (Real.exp_pos _).le (min_le_right _ _)).trans he
  · have hh := gap_positive_lower (mem_physical hp) (Nat.pos_of_ne_zero hk)
    have h : Real.exp (-M)*min m 1≤Real.exp (p 0)*p 1 :=
      mul_le_mul he ((min_le_left _ _).trans h1) (le_min hm.le zero_le_one) (Real.exp_pos _).le
    have H := (div_le_div_of_nonneg_right h (show 0≤(k:ℝ)+1 by positivity)).trans hh
    simpa [d,a,hk,endpoint,physical] using H

theorem inv_Q_bound {p : V} (hp : p ∈ vectorDomain) (k : ℕ) :
    (Q k p)⁻¹ ≤ 1+(d k p)⁻¹ := by
  have hd := d_pos hp k
  have h := Real.add_one_le_exp (d k p)
  have hi := (inv_le_inv₀ (Real.exp_pos _) (show 0<1+d k p by linarith)).mpr (by linarith : 1+d k p≤Real.exp (d k p))
  rw [← Real.exp_neg] at hi
  have hQ : d k p/(1+d k p)≤Q k p := by
    have he : d k p/(1+d k p)=1-(1+d k p)⁻¹ := by field_simp; ring
    rw [he,Q,r]
    linarith
  have H := (inv_le_inv₀ (Q_pos hp k) (div_pos hd (by linarith))).mpr hQ
  refine H.trans_eq ?_
  field_simp [hd.ne']
  <;> ring

theorem growth_box {m M : ℝ} (hm : 0<m) (hM : 0<M) :
    ∃ C>0,∃ N : ℕ, ∀ p : V, |p 0|≤M → m≤p 1 → p 1≤M → ∀ k : ℕ,
      ‖score k p‖≤C*((k:ℝ)+2)^N ∧ ‖H k p‖≤C*((k:ℝ)+2)^N := by
  obtain ⟨n,hn⟩ := exists_nat_gt M
  let A := Real.exp M
  let g := Real.exp (-M)*min m 1
  have hA : 0<A := Real.exp_pos _
  have hg : 0<g := mul_pos (Real.exp_pos _) (lt_min hm one_pos)
  let B := 1+g⁻¹
  have hB : 0<B := by dsimp [B]; positivity
  let C := A+2*A*B+(A+2*A*B+(2*A)^2*B^2)+1
  refine ⟨C,by dsimp [C]; positivity,2*n+4,?_⟩
  intro p hp0 hp1 hpM k
  have hp : p ∈ vectorDomain := hm.trans_le hp1
  let T := (k:ℝ)+2
  have hT : 1≤T := by dsimp [T]; linarith [Nat.cast_nonneg (α:=ℝ) k]
  have ht : 0≤T := zero_le_one.trans hT
  have hv0 : ‖v k‖≤T := (norm_v_bound k).trans (by dsimp [T]; linarith)
  have hv1 : ‖v (k+1)‖≤T := by have h := norm_v_bound (k+1); push_cast at h; dsimp [T]; linarith
  have ha0 : a k p≤A*T^n := by
    apply (hazard_bound hM hp hp0 hpM k).trans
    apply mul_le_mul_of_nonneg_left _ hA.le
    rw [← Real.rpow_natCast]
    exact (Real.rpow_le_rpow (by positivity) (by dsimp [T]; linarith) hM.le).trans
      (Real.rpow_le_rpow_of_exponent_le hT hn.le)
  have ha1 : a (k+1) p≤A*T^n := by
    apply (hazard_bound hM hp hp0 hpM (k+1)).trans
    apply mul_le_mul_of_nonneg_left _ hA.le
    rw [← Real.rpow_natCast]
    simp only [Nat.cast_add,Nat.cast_one,show (k:ℝ)+1+1=T by dsimp [T];ring]
    exact Real.rpow_le_rpow_of_exponent_le hT hn.le
  have hda (j : ℕ) (hj : a j p≤A*T^n) (hv : ‖v j‖≤T) : ‖da j p‖≤A*T^(n+1) := by
    rw [da,norm_smul,Real.norm_of_nonneg (a_nonneg _ _)]
    exact (mul_le_mul hj hv (norm_nonneg _) (by positivity)).trans_eq (by rw [pow_succ]; ring)
  have hha (j : ℕ) (hj : a j p≤A*T^n) (hv : ‖v j‖≤T) : ‖ha j p‖≤A*T^(n+2) := by
    rw [ha,norm_smul,Real.norm_of_nonneg (a_nonneg _ _),InnerProductSpace.norm_rankOne,← pow_two]
    exact (mul_le_mul hj (pow_le_pow_left₀ (norm_nonneg _) hv 2) (sq_nonneg _) (by positivity)).trans_eq
      (by rw [pow_add]; ring)
  have hdd : ‖dd k p‖≤2*A*T^(n+1) := by
    exact (norm_sub_le _ _).trans (by linarith [hda _ ha0 hv0,hda _ ha1 hv1])
  have hhd : ‖hd k p‖≤2*A*T^(n+2) := by
    exact (norm_sub_le _ _).trans (by linarith [hha _ ha0 hv0,hha _ ha1 hv1])
  have hl := gap_lower_box hm hp0 hp1 k
  have hI := (inv_le_inv₀ (d_pos hp k) (div_pos hg (by positivity))).mpr hl
  rw [inv_div] at hI
  have hQ := inv_Q_bound hp k
  have hQ' : (Q k p)⁻¹≤B*T := by
    dsimp [B,T]
    rw [div_eq_mul_inv] at hI
    nlinarith only [hI,hQ,inv_pos.mpr hg,Nat.cast_nonneg (α:=ℝ) k]
  have hr := r_bounds hp k
  have hratio : r k p/Q k p≤B*T := by
    rw [div_eq_mul_inv]
    exact (mul_le_of_le_one_left (inv_nonneg.mpr (Q_pos hp k).le) hr.2.le).trans hQ'
  have hratio2 : r k p/(Q k p)^2≤B^2*T^2 := by
    rw [div_eq_mul_inv,← inv_pow]
    exact (mul_le_of_le_one_left (sq_nonneg _) hr.2.le).trans (by
      simpa [mul_pow] using pow_le_pow_left₀ (inv_nonneg.mpr (Q_pos hp k).le) hQ' 2)
  have hN (j : ℕ) (hj : j≤2*n+4) : T^j≤T^(2*n+4) := pow_le_pow_right₀ hT hj
  have hs : ‖score k p‖≤(A+2*A*B)*T^(n+2) := by
    unfold score
    refine (norm_add_le _ _).trans ?_
    rw [norm_neg,norm_smul,Real.norm_of_nonneg (div_nonneg hr.1.le (Q_pos hp k).le)]
    have h1 := (hda _ ha0 hv0).trans (mul_le_mul_of_nonneg_left (pow_le_pow_right₀ hT (show n+1≤n+2 by omega)) hA.le)
    have h2 := mul_le_mul hratio hdd (norm_nonneg _) (by positivity : 0≤B*T)
    rw [show n+2=n+1+1 by omega,pow_succ] at h1 ⊢
    nlinarith only [h1,h2]
  have hh : ‖H k p‖≤(A+2*A*B+(2*A)^2*B^2)*T^(2*n+4) := by
    unfold H
    refine (norm_sub_le _ _).trans (add_le_add (norm_add_le _ _) le_rfl) |>.trans ?_
    rw [norm_neg,norm_smul,Real.norm_of_nonneg (div_nonneg hr.1.le (Q_pos hp k).le)]
    have ht1 := (hha _ ha0 hv0).trans (mul_le_mul_of_nonneg_left (hN _ (by omega)) hA.le)
    have ht2 := mul_le_mul hratio hhd (norm_nonneg _) (by positivity : 0≤B*T)
    have ht2' : (B*T)*(2*A*T^(n+2))≤(2*A*B)*T^(2*n+4) := by
      rw [show (B*T)*(2*A*T^(n+2))=(2*A*B)*T^(n+3) by rw [pow_succ]; ring]
      exact mul_le_mul_of_nonneg_left (hN _ (by omega)) (by positivity)
    have ht3 := mul_le_mul hratio2 (pow_le_pow_left₀ (norm_nonneg _) hdd 2)
      (sq_nonneg _) (by positivity : 0≤B^2*T^2)
    have he : ‖(r k p/(Q k p)^2) • R1 (dd k p) (dd k p)‖≤(2*A)^2*B^2*T^(2*n+4) := by
      rw [norm_smul,Real.norm_of_nonneg (div_nonneg hr.1.le (sq_nonneg _)),InnerProductSpace.norm_rankOne,← pow_two]
      refine ht3.trans_eq ?_
      rw [mul_pow,← pow_mul,show (n+1)*2=2*n+2 by omega,
        show 2*n+4=2*n+2+2 by omega,pow_add]
      ring
    linarith only [ht1,ht2,ht2',he]
  have hs' := hs.trans (mul_le_mul_of_nonneg_left (hN _ (by omega)) (by positivity : 0≤A+2*A*B))
  constructor
  · exact hs'.trans (mul_le_mul_of_nonneg_right (by dsimp [C]; linarith [show 0≤A+2*A*B+(2*A)^2*B^2 by positivity]) (pow_nonneg ht _))
  · exact hh.trans (mul_le_mul_of_nonneg_right (by dsimp [C]; linarith [show 0≤A+2*A*B by positivity]) (pow_nonneg ht _))

theorem exists_ball_box {p : V} (hp : p ∈ vectorDomain) :
    ∃ ρ>0, ∃ m>0, ∃ M>0, ∀ q ∈ Metric.closedBall p ρ,
      |q 0|≤M ∧ m≤q 1 ∧ q 1≤M := by
  let ρ := p 1/2
  have hr : 0<ρ := half_pos hp
  let M := |p 0|+p 1+ρ+1
  have hM : 0<M := by have h := hp; change 0<p 1 at h; dsimp [M]; positivity
  refine ⟨ρ,hr,ρ,hr,M,hM,?_⟩
  intro q hq
  have hcoord (i : Fin 2) : |q i-p i|≤ρ := by
    have h := (PiLp.norm_apply_le (q-p) i).trans (Metric.mem_closedBall.mp hq)
    simpa [dist_eq_norm,Real.norm_eq_abs] using h
  have hp' : 0<p 1 := hp
  have h0 : |q 0|≤|q 0-p 0|+|p 0| := by simpa using abs_add_le (q 0-p 0) (p 0)
  refine ⟨?_,?_,?_⟩
  · dsimp [M]; linarith [hcoord 0]
  · have h := (abs_le.mp (hcoord 1)).1
    dsimp [ρ] at h ⊢
    linarith
  · dsimp [M]; linarith [(abs_le.mp (hcoord 1)).2,abs_nonneg (p 0)]

theorem profile_integrable {p : V} (hp : p ∈ vectorDomain) (n : ℕ) :
    Integrable (fun k : ℕ ↦ ((k:ℝ)+2)^n) (law (physical p)) := by
  have h := ((power_integrable (mem_physical hp) (n:ℝ)).const_mul (2^n:ℝ))
  refine h.mono' Measurable.of_discrete.aestronglyMeasurable (ae_of_all _ fun k ↦ ?_)
  rw [Real.norm_of_nonneg (by positivity),Real.rpow_natCast]
  have h := pow_le_pow_left₀ (show 0≤(k:ℝ)+2 by positivity)
    (show (k:ℝ)+2≤2*((k:ℝ)+1) by linarith [Nat.cast_nonneg (α:=ℝ) k]) n
  rwa [mul_pow] at h

theorem H_continuousOn (k : ℕ) : ContinuousOn (H k) vectorDomain := by
  intro p hp
  have h_ac (j : ℕ) : ContinuousAt (a j) p := (a_deriv j p).continuousAt
  have hr : ContinuousAt (r k) p := (r_deriv k p).continuousAt
  have hQ : ContinuousAt (Q k) p := (Q_deriv k p).continuousAt
  have hdd : ContinuousAt (dd k) p := (dd_deriv k p).continuousAt
  have houter : ContinuousAt (fun q ↦ R1 (dd k q) (dd k q)) p :=
    ((R1).continuous.continuousAt.comp hdd).clm_apply hdd
  have hha (j : ℕ) : ContinuousAt (ha j) p := by unfold ha; fun_prop
  have hhd : ContinuousAt (hd k) p := by unfold hd; fun_prop
  have hQne := (Q_pos hp k).ne'
  apply ContinuousAt.continuousWithinAt
  unfold H
  fun_prop (disch := first | exact hQne | exact pow_ne_zero _ hQne)

@[expose] def point (p : V) (hp : p ∈ vectorDomain) : InteriorPoint V where
  truth := p
  domain := vectorDomain
  truth_mem := hp
  isOpen_domain := isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1)

theorem localLikelihood_nonempty {p : V} (hp : p ∈ vectorDomain) :
    Nonempty (LocalLikelihood (ν:=law (physical p)) (point p hp) L score H) := by
  obtain ⟨ρ,hρ,m,hm,M,hM,hbox⟩ := exists_ball_box hp
  obtain ⟨C,hC,N,hg⟩ := growth_box hm hM
  have hsub : Metric.closedBall p ρ⊆vectorDomain := fun q hq ↦ hm.trans_le (hbox q hq).2.1
  exact ⟨{
    radius := ρ
    radius_pos := hρ
    ball_subset := hsub
    deriv_log := fun k q hq ↦ log_deriv (hsub hq) k
    deriv_gradient := fun k q hq ↦ score_deriv (hsub hq) k
    continuous_hessian := fun k ↦ (H_continuousOn k).mono hsub
    measurable_hessian := fun _ _ ↦ Measurable.of_discrete
    envelope := fun k ↦ C*((k:ℝ)+2)^N
    integrable_envelope := (profile_integrable hp N).const_mul C
    bound := fun k q hq ↦ (hg q (hbox q hq).1 (hbox q hq).2.1 (hbox q hq).2.2 k).2 }⟩

noncomputable def localLikelihood {p : V} (hp : p ∈ vectorDomain) :
    LocalLikelihood (ν:=law (physical p)) (point p hp) L score H :=
  Classical.choice (localLikelihood_nonempty hp)

end Asymptotics.DiscreteWeibull

end
