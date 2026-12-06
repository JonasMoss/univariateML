module
public import Asymptotics.Families.HalfHeldCrossingRate
public import Asymptotics.Families.HalfFaceNormalProfile

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.HalfNormalProfileRate
open SgedHalfFaceExperiment HalfFaceNormalProfile
open UnivariateML.TwoPieceNormal (leftSquares rightSquares modeProfile)

noncomputable def L (d x : ℝ) := (max (d-x) 0)^2
noncomputable def R (d x : ℝ) := (max (x-d) 0)^2
noncomputable def ELeft (b d : ℝ) := ∫ x,L d x ∂halfLaw 2 b
noncomputable def ERight (b d : ℝ) := ∫ x,R d x ∂halfLaw 2 b
noncomputable def q (b : ℝ) := b^2/2
noncomputable def m (b : ℝ) := b/sqrt π

theorem x_integrable {b : ℝ} (hb : 0<b) : Integrable (fun x : ℝ ↦ x) (halfLaw 2 b) := by
  have h := (HalfFaceGedBulk.power_integrable (v:=2) (k:=1) (by norm_num) hb (by norm_num)).const_mul b
  simp only [Real.rpow_one] at h
  convert h using 1
  funext x
  field_simp [hb.ne']

theorem square_integrable {b : ℝ} (hb : 0<b) : Integrable (fun x : ℝ ↦ x^2) (halfLaw 2 b) := by
  have h := (HalfFaceGedBulk.power_integrable (v:=2) (k:=2) (by norm_num) hb (by norm_num)).const_mul (b^2)
  simp only [Real.rpow_two] at h
  convert h using 1
  funext x
  field_simp [hb.ne']

theorem moment_one {b : ℝ} (hb : 0<b) : (∫ x,x ∂halfLaw 2 b)=m b := by
  have h := HalfFaceGedBulk.power_moment (v:=2) (k:=1) (by norm_num) hb (by norm_num)
  norm_num [Gamma_one,Gamma_one_half_eq,Real.rpow_one] at h
  have he : (fun x : ℝ ↦ x)=fun x ↦ b*(x/b) := by funext x; field_simp [hb.ne']
  rw [he,integral_const_mul,h]
  unfold m
  ring

theorem moment_two {b : ℝ} (hb : 0<b) : (∫ x,x^2 ∂halfLaw 2 b)=q b := by
  have h := HalfFaceGedBulk.first_power (v:=2) (by norm_num) hb
  simp only [Real.rpow_two] at h
  have he : (fun x : ℝ ↦ x^2)=fun x ↦ b^2*(x/b)^2 := by funext x; field_simp [hb.ne']
  rw [he,integral_const_mul,h]
  unfold q
  ring

theorem peak_eq {b : ℝ} (hb : 0<b) : peak 2 b=2/(b*sqrt π) := by
  unfold peak
  rw [show (1:ℝ)+1/2=1/2+1 by ring,Gamma_add_one (by norm_num),Gamma_one_half_eq]
  field_simp [hb.ne',(sqrt_pos.mpr pi_pos).ne']
  <;> ring

theorem L_nonneg (d x : ℝ) : 0≤L d x := sq_nonneg _
theorem R_nonneg (d x : ℝ) : 0≤R d x := sq_nonneg _

theorem L_integrable {b : ℝ} (hb : 0<b) (d : ℝ) : Integrable (L d) (halfLaw 2 b) := by
  let _ := half_probability (v:=2) (by norm_num) hb
  apply (((square_integrable hb).const_mul 2).add (integrable_const (2*d^2))).mono'
    (by unfold L; fun_prop)
  refine ae_of_all _ fun x ↦ ?_
  rw [Real.norm_of_nonneg (L_nonneg d x)]
  have hs : max (d-x) 0≤|d-x| := max_le (le_abs_self _) (abs_nonneg _)
  have hp := pow_le_pow_left₀ (le_max_right (d-x) 0) hs 2
  rw [sq_abs] at hp
  change (max (d-x) 0)^2≤2*x^2+2*d^2
  nlinarith [sq_nonneg (d+x)]

theorem R_integrable {b : ℝ} (hb : 0<b) (d : ℝ) : Integrable (R d) (halfLaw 2 b) := by
  let _ := half_probability (v:=2) (by norm_num) hb
  apply (((square_integrable hb).const_mul 2).add (integrable_const (2*d^2))).mono'
    (by unfold R; fun_prop)
  refine ae_of_all _ fun x ↦ ?_
  rw [Real.norm_of_nonneg (R_nonneg d x)]
  have hs : max (x-d) 0≤|x-d| := max_le (le_abs_self _) (abs_nonneg _)
  have hp := pow_le_pow_left₀ (le_max_right (x-d) 0) hs 2
  rw [sq_abs] at hp
  change (max (x-d) 0)^2≤2*x^2+2*d^2
  nlinarith [sq_nonneg (d+x)]

theorem ELeft_pos {b d : ℝ} (hb : 0<b) (hd : 0<d) : 0<ELeft b d := by
  unfold ELeft
  rw [integral_half (by norm_num : (0:ℝ)<2) hb]
  have hi : IntegrableOn (fun x ↦ halfDensity 2 b x*L d x) (Ioi 0) := by
    have h := L_integrable hb d
    unfold halfLaw at h
    rw [integrable_withDensity_iff_integrable_smul'
      (halfDensity_measurable 2 b).ennreal_ofReal (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at h
    change Integrable _ (volume.restrict (Ioi (0:ℝ)))
    simpa [ENNReal.toReal_ofReal (halfDensity_nonneg (by norm_num : (0:ℝ)<2) hb _),smul_eq_mul] using h
  apply (integral_pos_iff_support_of_nonneg (fun x ↦ mul_nonneg (halfDensity_nonneg (by norm_num) hb x) (L_nonneg d x)) hi).mpr
  have hsub : Ioo 0 d⊆Function.support (fun x ↦ halfDensity 2 b x*L d x) := by
    intro x hx
    exact mul_ne_zero (HalfHeldGlobalConfine.half_pos (by norm_num) hb x).ne' (by unfold L; rw [max_eq_left (sub_nonneg.mpr hx.2.le)]; exact pow_ne_zero _ (sub_pos.mpr hx.2).ne')
  exact measure_pos_of_superset hsub (by rw [Measure.restrict_apply measurableSet_Ioo,show Ioo (0:ℝ) d∩Ioi 0=Ioo 0 d from inter_eq_left.mpr (fun x hx ↦ hx.1)]; simp [hd])

theorem ERight_pos {b d : ℝ} (hb : 0<b) (hd : 0≤d) : 0<ERight b d := by
  unfold ERight
  rw [integral_half (by norm_num : (0:ℝ)<2) hb]
  have hi : IntegrableOn (fun x ↦ halfDensity 2 b x*R d x) (Ioi 0) := by
    have h := R_integrable hb d
    unfold halfLaw at h
    rw [integrable_withDensity_iff_integrable_smul'
      (halfDensity_measurable 2 b).ennreal_ofReal (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at h
    change Integrable _ (volume.restrict (Ioi (0:ℝ)))
    simpa [ENNReal.toReal_ofReal (halfDensity_nonneg (by norm_num : (0:ℝ)<2) hb _),smul_eq_mul] using h
  apply (integral_pos_iff_support_of_nonneg (fun x ↦ mul_nonneg (halfDensity_nonneg (by norm_num) hb x) (R_nonneg d x)) hi).mpr
  have hsub : Ioo d (d+1)⊆Function.support (fun x ↦ halfDensity 2 b x*R d x) := by
    intro x hx
    exact mul_ne_zero (HalfHeldGlobalConfine.half_pos (by norm_num) hb x).ne' (by unfold R; rw [max_eq_left (sub_nonneg.mpr hx.1.le)]; exact pow_ne_zero _ (sub_pos.mpr hx.1).ne')
  exact measure_pos_of_superset hsub (by rw [Measure.restrict_apply measurableSet_Ioo,show Ioo d (d+1)∩Ioi 0=Ioo d (d+1) from inter_eq_left.mpr (fun x hx ↦ hd.trans_lt hx.1)]; simp)

theorem ELeft_mono {b d e : ℝ} (hb : 0<b) (h : d≤e) : ELeft b d≤ELeft b e := by
  apply integral_mono (L_integrable hb d) (L_integrable hb e)
  intro x
  apply pow_le_pow_left₀ (le_max_right _ _) _ 2
  exact max_le_max (sub_le_sub_right h _) le_rfl

theorem ERight_anti {b d e : ℝ} (hb : 0<b) (h : d≤e) : ERight b e≤ERight b d := by
  apply integral_mono (R_integrable hb e) (R_integrable hb d)
  intro x
  apply pow_le_pow_left₀ (le_max_right _ _) _ 2
  exact max_le_max (sub_le_sub_left h _) le_rfl


theorem L_bound (d x : ℝ) : L d x≤2*x^2+2*d^2 := by
  have hs : max (d-x) 0≤|d-x| := max_le (le_abs_self _) (abs_nonneg _)
  have hp := pow_le_pow_left₀ (le_max_right (d-x) 0) hs 2
  rw [sq_abs] at hp
  unfold L
  nlinarith [sq_nonneg (d+x)]

theorem R_bound (d x : ℝ) : R d x≤2*x^2+2*d^2 := by
  have hs : max (x-d) 0≤|x-d| := max_le (le_abs_self _) (abs_nonneg _)
  have hp := pow_le_pow_left₀ (le_max_right (x-d) 0) hs 2
  rw [sq_abs] at hp
  unfold R
  nlinarith [sq_nonneg (d+x)]

theorem EL_cont {b : ℝ} (hb : 0<b) : Continuous (ELeft b) := by
  let _ := half_probability (v:=2) (by norm_num) hb
  apply continuous_iff_continuousAt.mpr
  intro d
  unfold ContinuousAt ELeft
  let K := |d|+1
  apply tendsto_integral_filter_of_dominated_convergence (fun x ↦ 2*x^2+2*K^2)
  · exact Eventually.of_forall fun e ↦ (L_integrable hb e).aestronglyMeasurable
  · have hnear : ∀ᶠ e in 𝓝 d,|e|<K := continuous_abs.continuousAt.eventually_lt_const (by dsimp [K]; linarith)
    filter_upwards [hnear] with e he
    exact ae_of_all _ fun x ↦ by
      rw [Real.norm_of_nonneg (L_nonneg e x)]
      have hK : 0≤K := by dsimp [K]; positivity
      have hp := pow_le_pow_left₀ (abs_nonneg e) he.le 2
      rw [sq_abs] at hp
      linarith [L_bound e x]
  · exact ((square_integrable hb).const_mul 2).add (integrable_const _)
  · exact ae_of_all _ fun x ↦ (show Continuous (fun e ↦ L e x) by unfold L; fun_prop).continuousAt.tendsto

theorem ER_cont {b : ℝ} (hb : 0<b) : Continuous (ERight b) := by
  let _ := half_probability (v:=2) (by norm_num) hb
  apply continuous_iff_continuousAt.mpr
  intro d
  unfold ContinuousAt ERight
  let K := |d|+1
  apply tendsto_integral_filter_of_dominated_convergence (fun x ↦ 2*x^2+2*K^2)
  · exact Eventually.of_forall fun e ↦ (R_integrable hb e).aestronglyMeasurable
  · have hnear : ∀ᶠ e in 𝓝 d,|e|<K := continuous_abs.continuousAt.eventually_lt_const (by dsimp [K]; linarith)
    filter_upwards [hnear] with e he
    exact ae_of_all _ fun x ↦ by
      rw [Real.norm_of_nonneg (R_nonneg e x)]
      have hp := pow_le_pow_left₀ (abs_nonneg e) he.le 2
      rw [sq_abs] at hp
      linarith [R_bound e x]
  · exact ((square_integrable hb).const_mul 2).add (integrable_const _)
  · exact ae_of_all _ fun x ↦ (show Continuous (fun e ↦ R e x) by unfold R; fun_prop).continuousAt.tendsto

theorem arbitrary_density_gap {b d a r : ℝ} (hb : 0<b) (ha : 0<a) (hr : 0<r) :
    let Q : SgedKernel.Parameter := (2,d,a,r)
    (∫ x,SgedKernel.density Q x/halfDensity 2 b x ∂halfLaw 2 b)<1 := by
  let Q : SgedKernel.Parameter := (2,d,a,r)
  have hq : Q∈SgedSubunit.domain := ⟨by norm_num,ha,hr⟩
  change (∫ x,SgedKernel.density Q x/halfDensity 2 b x ∂halfLaw 2 b)<1
  rw [integral_half (by norm_num : (0:ℝ)<2) hb]
  have he (x : ℝ) : halfDensity 2 b x*(SgedKernel.density Q x/halfDensity 2 b x)=SgedKernel.density Q x := by
    field_simp [(HalfHeldGlobalConfine.half_pos (by norm_num : (0:ℝ)<2) hb x).ne']
  simp_rw [he]
  have hI := Integrable.of_integral_ne_zero ((SgedSubunit.integral_density hq).trans_ne one_ne_zero)
  have hneg : 0<(∫ x in Iic (0:ℝ),SgedKernel.density Q x) := by
    apply (integral_pos_iff_support_of_nonneg (fun x ↦ (SgedKernel.density_pos _ x).le) hI.integrableOn).mpr
    have hs : Function.support (SgedKernel.density Q)=univ := by ext x; simp [(SgedKernel.density_pos _ x).ne']
    rw [hs,Measure.restrict_apply_univ]
    exact measure_pos_of_superset (show Ioo (-1:ℝ) 0⊆Iic 0 from fun x hx ↦ hx.2.le) (by simp)
  have h := setIntegral_union (μ:=volume) (s:=Iic (0:ℝ)) (t:=Ioi (0:ℝ))
    (disjoint_left.mpr (fun x hx hy ↦ (not_lt_of_ge hx) hy)) measurableSet_Ioi hI.integrableOn hI.integrableOn
  rw [Iic_union_Ioi,Measure.restrict_univ,SgedSubunit.integral_density hq] at h
  linarith

/-- The population profiled criterion is strictly separated at every
positive moving join: the optimal two finite widths leak positive mass
outside the half-normal truth. -/
theorem profile_population_gap {b d : ℝ} (hb : 0<b) (hd : 0<d) :
    root (q b)<root (ELeft b d)+root (ERight b d) := by
  let _ := half_probability (v:=2) (by norm_num) hb
  let l := root (ELeft b d)
  let r := root (ERight b d)
  have hl : 0<l := rpow_pos_of_pos (ELeft_pos hb hd) _
  have hr : 0<r := rpow_pos_of_pos (ERight_pos hb hd.le) _
  let u := sqrt (2*(l+r))
  have hu : 0<u := sqrt_pos.mpr (by positivity)
  let a := u*l
  let c := u*r
  have ha : 0<a := mul_pos hu hl
  have hc : 0<c := mul_pos hu hr
  let Q : SgedKernel.Parameter := (2,d,a,c)
  have hQ : Q∈SgedSubunit.domain := ⟨by norm_num,ha,hc⟩
  let f (x : ℝ) := SgedKernel.density Q x/halfDensity 2 b x
  have hf0 (x : ℝ) : 0<f x := div_pos (SgedKernel.density_pos Q x) (HalfHeldGlobalConfine.half_pos (by norm_num) hb x)
  have hfI : Integrable f (halfLaw 2 b) := by
    apply Integrable.of_integral_ne_zero
    rw [integral_half (by norm_num : (0:ℝ)<2) hb]
    have he (x : ℝ) : halfDensity 2 b x*f x=SgedKernel.density Q x := by
      dsimp [f]; field_simp [(HalfHeldGlobalConfine.half_pos (by norm_num : (0:ℝ)<2) hb x).ne']
    simp_rw [he]
    have hI := Integrable.of_integral_ne_zero ((SgedSubunit.integral_density hQ).trans_ne one_ne_zero)
    apply ne_of_gt
    apply (integral_pos_iff_support_of_nonneg (fun x ↦ (SgedKernel.density_pos Q x).le) hI.integrableOn).mpr
    have hs : Function.support (SgedKernel.density Q)=univ := by ext x; simp [(SgedKernel.density_pos Q x).ne']
    rw [hs,Measure.restrict_apply_univ]
    simp
  have hlog (x : ℝ) : log (f x)=log b-log (a+c)+(x/b)^2-(L d x/a^2+R d x/c^2) := by
    unfold f
    rw [log_div (SgedKernel.density_pos Q x).ne' (HalfHeldGlobalConfine.half_pos (by norm_num) hb x).ne']
    change log (exp (SgedKernel.logDensity x Q))-log (halfDensity 2 b x)=_
    rw [log_exp]
    unfold Q SgedKernel.logDensity SgedKernel.width SgedKernel.loss halfDensity peak L R
    rw [log_mul (inv_ne_zero (mul_ne_zero hb.ne' (Gamma_pos_of_pos (by norm_num : (0:ℝ)<1+1/2)).ne')) (exp_pos _).ne',
      log_exp,log_inv,log_mul hb.ne' (Gamma_pos_of_pos (by norm_num : (0:ℝ)<1+1/2)).ne']
    simp only [Prod.fst,Prod.snd,Real.rpow_two,div_pow]
    ring
  have hpow : Integrable (fun x : ℝ ↦ (x/b)^2) (halfLaw 2 b) := by
    simpa only [Real.rpow_two] using HalfFaceGedBulk.power_integrable (v:=2) (k:=2) (by norm_num) hb (by norm_num)
  have hL := (L_integrable hb d).div_const (a^2)
  have hR := (R_integrable hb d).div_const (c^2)
  have hlogI : Integrable (fun x ↦ log (f x)) (halfLaw 2 b) := by
    simp_rw [hlog]
    exact ((integrable_const _).add hpow).sub (hL.add hR)
  have hlogneg : (∫ x,log (f x) ∂halfLaw 2 b)<0 := by
    have hle := integral_mono hlogI (hfI.sub (integrable_const 1)) (fun x ↦ log_le_sub_one_of_pos (hf0 x))
    change (∫ x,log (f x) ∂halfLaw 2 b)≤∫ x,f x-1 ∂halfLaw 2 b at hle
    rw [integral_sub hfI (integrable_const 1),integral_const] at hle
    simp at hle
    linarith [arbitrary_density_gap (b:=b) (d:=d) hb ha hc]
  have heq : (∫ x,log (f x) ∂halfLaw 2 b)=log b-log (a+c) := by
    simp_rw [hlog]
    have hA : Integrable (fun x : ℝ ↦ log b-log (a+c)+(x/b)^2) (halfLaw 2 b) := (integrable_const _).add hpow
    have hB : Integrable (fun x : ℝ ↦ L d x/a^2+R d x/c^2) (halfLaw 2 b) := hL.add hR
    rw [integral_sub hA hB,integral_add (integrable_const _) hpow,integral_add hL hR,integral_div,integral_div]
    have hpowmean := HalfFaceGedBulk.first_power (v:=2) (by norm_num) hb
    simp only [Real.rpow_two] at hpowmean
    rw [hpowmean,integral_const]
    simp
    have hL' : ELeft b d=l^3 := (root_cube (ELeft_pos hb hd).le).symm
    have hR' : ERight b d=r^3 := (root_cube (ERight_pos hb hd.le).le).symm
    change log b-log (a+c)+(2:ℝ)⁻¹-((ELeft b d)/a^2+(ERight b d)/c^2)=_
    rw [hL',hR']
    have hu2 : u^2=2*(l+r) := sq_sqrt (by positivity)
    dsimp [a,c]
    field_simp [hu.ne',hl.ne',hr.ne']
    nlinarith [hu2]
  rw [heq] at hlogneg
  have hT : b<a+c := (log_lt_log_iff hb (add_pos ha hc)).mp (by linarith)
  have hT2 := pow_lt_pow_left₀ hT hb.le (by norm_num : (2:ℕ)≠0)
  have hu2 : u^2=2*(l+r) := sq_sqrt (by positivity)
  have hT' : (a+c)^2=2*(l+r)^3 := by dsimp [a,c]; rw [← mul_add,mul_pow,hu2]; ring
  rw [hT'] at hT2
  have hq0 : 0≤q b := by unfold q; positivity
  have hq3 := root_cube hq0
  have hineq : (root (q b))^3<(l+r)^3 := by rw [hq3]; unfold q; linarith
  exact (pow_lt_pow_iff_left₀ (root_nonneg hq0) (add_nonneg hl.le hr.le) (by norm_num : 3≠0)).mp hineq

/-- The exact finite-sample profile confines every competitive mode to
the interval between zero and twice the empirical mean. -/
theorem mode_bound {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) (hx : ∀ i,0≤x i) {d : ℝ}
    (hfit : modeProfile x d≤modeProfile x 0) :
    0≤d ∧ d≤2*((∑ i,x i)/(n:ℝ)) := by
  have hL : 0≤leftSquares x d := (squares_nonneg x d).1
  have hR : 0≤rightSquares x d := (squares_nonneg x d).2
  have hl := root_nonneg hL
  have hr := root_nonneg hR
  have hsum : leftSquares x d+rightSquares x d≤modeProfile x d := by
    change leftSquares x d+rightSquares x d≤(root (leftSquares x d)+root (rightSquares x d))^3
    calc
      _ = root (leftSquares x d)^3+root (rightSquares x d)^3 := by rw [root_cube hL,root_cube hR]
      _ ≤ _ := by nlinarith [mul_nonneg (sq_nonneg (root (leftSquares x d))) hr,mul_nonneg (sq_nonneg (root (rightSquares x d))) hl]
  have hzero : modeProfile x 0=∑ i,x i^2 := by
    have hL0 : leftSquares x 0=0 := by
      unfold leftSquares; apply Finset.sum_eq_zero
      intro i hi
      rw [sub_nonpos.mpr (hx i) |> max_eq_right,zero_pow (by norm_num)]
    have hR0 : rightSquares x 0=∑ i,x i^2 := by
      unfold rightSquares
      apply Finset.sum_congr rfl
      intro i hi
      rw [sub_zero,max_eq_left (hx i)]
    change (root (leftSquares x 0)+root (rightSquares x 0))^3=_
    rw [hL0,hR0,show root 0=0 by norm_num [root,Real.zero_rpow (by norm_num : (1/3:ℝ)≠0)],zero_add,root_cube (Finset.sum_nonneg fun _ _ ↦ sq_nonneg _)]
  have hquad : ∑ i : Fin n,(x i-d)^2≤∑ i,x i^2 := by
    rw [← split_squares]
    exact hsum.trans (hfit.trans_eq hzero)
  have he : ∑ i : Fin n,(x i-d)^2 = (∑ i,x i^2)-2*d*(∑ i,x i)+(n:ℝ)*d^2 := by
    simp_rw [sub_sq,Finset.sum_add_distrib,Finset.sum_sub_distrib,Finset.mul_sum]
    simp [mul_comm,mul_left_comm,Finset.sum_const,nsmul_eq_mul]
  rw [he] at hquad
  have hm : 0≤∑ i,x i := Finset.sum_nonneg fun i _ ↦ hx i
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hd0 : 0≤d := by
    by_contra! hd
    nlinarith [mul_pos hn' (sq_pos_of_pos (neg_pos.mpr hd)),mul_nonpos_of_nonpos_of_nonneg hd.le hm]
  refine ⟨hd0,?_⟩
  rw [← mul_div_assoc]
  apply (le_div_iff₀ hn').mpr
  by_contra! h
  have hd : 0<d := lt_of_le_of_ne hd0 (by intro he; rw [← he,zero_mul] at h; linarith)
  nlinarith [mul_pos hd (sub_pos.mpr h)]

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def profileMean (s : IIDSample P (halfLaw 2 b)) (n : ℕ) (ω : Ω) (d : ℝ) :=
  root (empiricalMean s (L d) n ω)+root (empiricalMean s (R d) n ω)

noncomputable def quadraticMean (s : IIDSample P (halfLaw 2 b)) (n : ℕ) (ω : Ω) :=
  empiricalMean s (fun x : ℝ ↦ x^2) n ω

theorem profileMean_eq {b : ℝ} (s : IIDSample P (halfLaw 2 b)) {n : ℕ} (hn : 0<n) (ω : Ω) (d : ℝ) :
    profileMean s n ω d=(n:ℝ)^(-(1/3:ℝ))*
      (root (leftSquares (fun i : Fin n ↦ s.obs i ω) d)+root (rightSquares (fun i : Fin n ↦ s.obs i ω) d)) := by
  unfold profileMean empiricalMean root leftSquares rightSquares
  simp only [smul_eq_mul,L,R]
  rw [Fin.sum_univ_eq_sum_range (fun i ↦ (max (d-s.obs i ω) 0)^2) n,
    Fin.sum_univ_eq_sum_range (fun i ↦ (max (s.obs i ω-d) 0)^2) n,
    mul_rpow (by positivity : 0≤(n:ℝ)⁻¹) (Finset.sum_nonneg fun _ _ ↦ sq_nonneg _),
    mul_rpow (by positivity : 0≤(n:ℝ)⁻¹) (Finset.sum_nonneg fun _ _ ↦ sq_nonneg _),
    inv_rpow (Nat.cast_nonneg n),rpow_neg (Nat.cast_nonneg n),mul_add]

theorem profile_competitive {b : ℝ} (s : IIDSample P (halfLaw 2 b)) {n : ℕ} (hn : 0<n)
    (ω : Ω) (hx : ∀ i,0≤s.obs i ω) {d : ℝ}
    (hfit : modeProfile (fun i : Fin n ↦ s.obs i ω) d≤modeProfile (fun i : Fin n ↦ s.obs i ω) 0) :
    profileMean s n ω d≤root (quadraticMean s n ω) := by
  let x : Fin n→ℝ := fun i ↦ s.obs i ω
  have hL0 : leftSquares x 0=0 := by
    unfold leftSquares x
    apply Finset.sum_eq_zero
    intro i hi
    rw [max_eq_right (by linarith [hx i]),zero_pow (by norm_num)]
  have hR0 : rightSquares x 0=∑ i,x i^2 := by
    unfold rightSquares x
    apply Finset.sum_congr rfl
    intro i hi
    rw [sub_zero,max_eq_left (hx i)]
  have hroot : root (leftSquares x d)+root (rightSquares x d)≤root (leftSquares x 0)+root (rightSquares x 0) := by
    have h1 := add_nonneg (root_nonneg (squares_nonneg x d).1) (root_nonneg (squares_nonneg x d).2)
    have h2 := add_nonneg (root_nonneg (squares_nonneg x 0).1) (root_nonneg (squares_nonneg x 0).2)
    exact (pow_le_pow_iff_left₀ h1 h2 (by norm_num : 3≠0)).mp hfit
  have h0 : profileMean s n ω 0=root (quadraticMean s n ω) := by
    unfold profileMean quadraticMean empiricalMean
    have hl : (n:ℝ)⁻¹ • ∑ i ∈ Finset.range n,L 0 (s.obs i ω)=0 := by
      have hsum : ∑ i ∈ Finset.range n,L 0 (s.obs i ω)=0 := by
        apply Finset.sum_eq_zero
        intro i hi
        unfold L
        rw [max_eq_right (by linarith [hx i]),zero_pow (by norm_num)]
      simp [hsum]
    have hr : (n:ℝ)⁻¹ • ∑ i ∈ Finset.range n,R 0 (s.obs i ω)=
        (n:ℝ)⁻¹ • ∑ i ∈ Finset.range n,(s.obs i ω)^2 := by
      congr 1
      apply Finset.sum_congr rfl
      intro i hi
      unfold R
      rw [sub_zero,max_eq_left (hx i)]
    rw [hl,hr,show root 0=0 by norm_num [root,Real.zero_rpow (by norm_num : (1/3:ℝ)≠0)],zero_add]
  rw [← h0,profileMean_eq s hn,profileMean_eq s hn]
  exact mul_le_mul_of_nonneg_left hroot (rpow_nonneg (Nat.cast_nonneg n) _)

theorem empirical_measurable {b : ℝ} (s : IIDSample P (halfLaw 2 b)) {f : ℝ→ℝ} (hf : Measurable f) (n : ℕ) :
    AEMeasurable (empiricalMean s f n) P := by
  unfold empiricalMean
  exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hf.comp_aemeasurable (s.law i).aemeasurable).const_smul (n:ℝ)⁻¹

/-- Compact mode exclusion for the exact profiled objective, using
monotonicity of its two marginal squared losses and a finite cover. -/
theorem profile_excludes {b : ℝ} (hb : 0<b) (s : IIDSample P (halfLaw 2 b))
    {ε K : ℝ} (hε : 0<ε) :
    ∃ δ>0,Excludes P (fun n ω d ↦ profileMean s n ω d-root (quadraticMean s n ω)) (Icc ε K) δ := by
  let _ := half_probability (v:=2) (by norm_num) hb
  let C (n : ℕ) (ω : Ω) (d : ℝ) := profileMean s n ω d-root (quadraticMean s n ω)
  have hbnd (z : Icc ε K) : ∃ r>0,∃ δ>0,Excludes P C (Ioo ((z:ℝ)-r) ((z:ℝ)+r)) δ := by
    have hz := hε.trans_le z.prop.1
    have hgap := profile_population_gap hb hz
    have hc : Continuous (fun r : ℝ ↦ root (ELeft b ((z:ℝ)-r))+root (ERight b ((z:ℝ)+r))) :=
      (root_continuous.comp ((EL_cont hb).comp (continuous_const.sub continuous_id))).add
        (root_continuous.comp ((ER_cont hb).comp (continuous_const.add continuous_id)))
    obtain ⟨δ,hδ,hδ'⟩ := exists_between (sub_pos.mpr hgap)
    have ht : ∀ᶠ r in 𝓝[>] (0:ℝ),root (q b)+δ<
        root (ELeft b ((z:ℝ)-r))+root (ERight b ((z:ℝ)+r)) := by
      apply (hc.continuousAt.tendsto.mono_left nhdsWithin_le_nhds).eventually (Ioi_mem_nhds _)
      simp
      linarith
    obtain ⟨r,hrgap,hr⟩ := (ht.and self_mem_nhdsWithin).exists
    let l := (z:ℝ)-r
    let u := (z:ℝ)+r
    let H (n : ℕ) : Set Ω := {ω | root (quadraticMean s n ω)+δ<
      root (empiricalMean s (L l) n ω)+root (empiricalMean s (R u) n ω)}
    have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := by
      apply nullEvent_failure
      · intro n
        exact nullMeasurableSet_lt
          ((root_continuous.measurable.comp_aemeasurable (empirical_measurable s (by fun_prop) n)).add_const δ)
          ((root_continuous.measurable.comp_aemeasurable (empirical_measurable s (by unfold L; fun_prop) n)).add
           (root_continuous.measurable.comp_aemeasurable (empirical_measurable s (by unfold R; fun_prop) n)))
      · filter_upwards [s.empiricalMean_tendsto_ae (show Measurable (fun x : ℝ ↦ x^2) by fun_prop) (square_integrable hb),
          s.empiricalMean_tendsto_ae (show Measurable (L l) by unfold L; fun_prop) (L_integrable hb l),
          s.empiricalMean_tendsto_ae (show Measurable (R u) by unfold R; fun_prop) (R_integrable hb u)] with ω hq hl hu
        rw [moment_two hb] at hq
        exact ((root_continuous.continuousAt.tendsto.comp hq).add_const δ).eventually_lt
          ((root_continuous.continuousAt.tendsto.comp hl).add (root_continuous.continuousAt.tendsto.comp hu)) hrgap
    refine ⟨r,hr,δ,hδ,H,hH,?_⟩
    intro n ω hω d hd
    have hL : empiricalMean s (L l) n ω≤empiricalMean s (L d) n ω := by
      unfold empiricalMean
      apply mul_le_mul_of_nonneg_left (Finset.sum_le_sum fun i _ ↦ _) (by positivity)
      intro i hi
      unfold L
      exact pow_le_pow_left₀ (le_max_right _ _) (max_le_max (sub_le_sub_right hd.1.le _) le_rfl) 2
    have hR : empiricalMean s (R u) n ω≤empiricalMean s (R d) n ω := by
      unfold empiricalMean
      apply mul_le_mul_of_nonneg_left (Finset.sum_le_sum fun i _ ↦ _) (by positivity)
      intro i hi
      unfold R
      exact pow_le_pow_left₀ (le_max_right _ _) (max_le_max (sub_le_sub_left hd.2.le _) le_rfl) 2
    have hL0 : 0≤empiricalMean s (L l) n ω := mul_nonneg (by positivity) (Finset.sum_nonneg fun i _ ↦ L_nonneg l _)
    have hR0 : 0≤empiricalMean s (R u) n ω := mul_nonneg (by positivity) (Finset.sum_nonneg fun i _ ↦ R_nonneg u _)
    have hh := add_le_add (rpow_le_rpow hL0 hL (by norm_num : 0≤(1/3:ℝ)))
      (rpow_le_rpow hR0 hR (by norm_num : 0≤(1/3:ℝ)))
    change root (quadraticMean s n ω)+δ<root (empiricalMean s (L l) n ω)+root (empiricalMean s (R u) n ω) at hω
    unfold C profileMean
    unfold root at *
    linarith
  choose r hr δ hδ he using hbnd
  let U (z : Icc ε K) := Ioo ((z:ℝ)-r z) ((z:ℝ)+r z)
  obtain ⟨F,hF⟩ := isCompact_Icc.elim_finite_subcover U (fun z ↦ isOpen_Ioo)
    (fun z hz ↦ mem_iUnion.mpr ⟨⟨z,hz⟩,by dsimp [U]; constructor <;> linarith [hr ⟨z,hz⟩]⟩)
  obtain ⟨d,hd,hE⟩ := excludes_finite (P:=P) F U (fun z _ ↦ ⟨δ z,hδ z,he z⟩)
  exact ⟨d,hd,hE.mono hF le_rfl⟩

noncomputable def fitEvent {b : ℝ} (s : IIDSample P (halfLaw 2 b)) (n : ℕ) (ω : Ω) (d : ℝ) : Prop :=
  modeProfile (fun i : Fin n ↦ s.obs i ω) d≤modeProfile (fun i : Fin n ↦ s.obs i ω) 0

theorem positive_sample {b : ℝ} (s : IIDSample P (halfLaw 2 b)) :
    P {ω | ¬∀ i,0<s.obs i ω}=0 := by
  change P ({ω | ∀ i,0<s.obs i ω})ᶜ=0
  apply mem_ae_iff.mp
  apply ae_all_iff.mpr
  intro i
  have h := half_support (v:=2) (b:=b)
  rw [← (s.law i).map_eq] at h
  exact ae_of_ae_map (s.law i).aemeasurable h

theorem mean_upper_event {b : ℝ} (hb : 0<b) (s : IIDSample P (halfLaw 2 b))
    {e : ℝ} (he : 0<e) :
    Tendsto (fun n ↦ P {ω | ¬(empiricalMean s (fun x : ℝ ↦ x) n ω<m b+e)}) atTop (𝓝 0) := by
  let _ := half_probability (v:=2) (by norm_num) hb
  change Tendsto (fun n ↦ P ({ω | empiricalMean s (fun x : ℝ ↦ x) n ω<m b+e})ᶜ) atTop (𝓝 0)
  apply nullEvent_failure
  · intro n
    exact nullMeasurableSet_lt (empirical_measurable s measurable_id n) aemeasurable_const
  · filter_upwards [s.empiricalMean_tendsto_ae (show Measurable (fun x : ℝ ↦ x) from measurable_id)
      (x_integrable hb)] with ω hω
    rw [moment_one hb] at hω
    exact hω.eventually (Iio_mem_nhds (lt_add_of_pos_right _ he))

theorem square_lower_event {b : ℝ} (hb : 0<b) (s : IIDSample P (halfLaw 2 b))
    {e : ℝ} (he : 0<e) :
    Tendsto (fun n ↦ P {ω | ¬(q b-e<quadraticMean s n ω)}) atTop (𝓝 0) := by
  let _ := half_probability (v:=2) (by norm_num) hb
  change Tendsto (fun n ↦ P ({ω | q b-e<quadraticMean s n ω})ᶜ) atTop (𝓝 0)
  apply nullEvent_failure
  · intro n
    exact nullMeasurableSet_lt aemeasurable_const (empirical_measurable s (by fun_prop) n)
  · filter_upwards [s.empiricalMean_tendsto_ae (show Measurable (fun x : ℝ ↦ x^2) by fun_prop)
      (square_integrable hb)] with ω hω
    rw [moment_two hb] at hω
    exact hω.eventually (Ioi_mem_nhds (sub_lt_self _ he))

/-- Consistency of the actual globally competitive SNORM profiled mode;
the finite-sample bound controls unbounded mode escape. -/
theorem mode_consistent {b : ℝ} (hb : 0<b) (s : IIDSample P (halfLaw 2 b)) (est : EstimatorSequence Ω ℝ)
    (hfit : Tendsto (fun n ↦ P {ω | ¬fitEvent s n ω (est.estimate n ω)}) atTop (𝓝 0)) :
    Consistent P est.estimate 0 := by
  let _ := half_probability (v:=2) (by norm_num) hb
  let K := 2*(m b+1)
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε hε
  obtain ⟨δ,hδ,G,hG,hGe⟩ := profile_excludes hb s (K:=K) hε
  let H (n : ℕ) := {ω | empiricalMean s (fun x : ℝ ↦ x) n ω<m b+1}
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := mean_upper_event hb s one_pos
  let E := {ω | ∀ i,0<s.obs i ω}
  have hE : P Eᶜ=0 := positive_sample s
  let F (n : ℕ) := {ω | ¬fitEvent s n ω (est.estimate n ω)}
  have ht : Tendsto (fun n ↦ P (G n)ᶜ+P (H n)ᶜ+P (F n)) atTop (𝓝 0) := by
    simpa only [add_zero] using (hG.add hH).add hfit
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hsub : {ω | ε≤dist (est.estimate n ω) 0}⊆((G n)ᶜ∪(H n)ᶜ)∪F n∪Eᶜ := by
    intro ω hω
    by_contra hbad
    simp only [mem_union,mem_compl_iff,not_or,not_not] at hbad
    have hf : fitEvent s n ω (est.estimate n ω) := by simpa only [F,mem_setOf_eq,not_not] using hbad.1.2
    have hd := mode_bound hn (fun i : Fin n ↦ s.obs i ω) (fun i ↦ (hbad.2 i).le) hf
    have hm : (∑ i : Fin n,s.obs i ω)/(n:ℝ)=empiricalMean s (fun x : ℝ ↦ x) n ω := by
      rw [Fin.sum_univ_eq_sum_range (fun i ↦ s.obs i ω) n]
      simp [empiricalMean,smul_eq_mul,div_eq_mul_inv,mul_comm]
    have hdK : est.estimate n ω≤K := by
      rw [hm] at hd
      have hh : empiricalMean s (fun x : ℝ ↦ x) n ω<m b+1 := hbad.1.1.2
      dsimp [K]
      linarith [hd.2]
    have hdε : ε≤est.estimate n ω := by
      simpa [Real.dist_eq,abs_of_nonneg hd.1] using hω
    have hpos := hGe n ω hbad.1.1.1 _ ⟨hdε,hdK⟩
    have hneg := profile_competitive s hn ω (fun i ↦ (hbad.2 i).le) hf
    linarith
  apply (measure_mono hsub).trans
  calc
    _ ≤ P (G n)ᶜ+P (H n)ᶜ+P (F n)+P Eᶜ := by
      exact (measure_union_le _ _).trans (add_le_add_left
        ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)) _)
    _ = _ := by rw [hE,add_zero]

noncomputable def firstMean {b : ℝ} (s : IIDSample P (halfLaw 2 b)) (n : ℕ) (ω : Ω) :=
  empiricalMean s (fun x : ℝ ↦ x) n ω

theorem squared_split_mean {b : ℝ} (s : IIDSample P (halfLaw 2 b)) {n : ℕ} (hn : 0<n)
    (ω : Ω) (d : ℝ) :
    empiricalMean s (L d) n ω+empiricalMean s (R d) n ω=
      quadraticMean s n ω-2*d*firstMean s n ω+d^2 := by
  have he (x : ℝ) : L d x+R d x=x^2-2*d*x+d^2 := by
    unfold L R
    rcases le_total x d with h|h
    · rw [max_eq_left (sub_nonneg.mpr h),max_eq_right (sub_nonpos.mpr h)]; ring
    · rw [max_eq_right (sub_nonpos.mpr h),max_eq_left (sub_nonneg.mpr h)]; ring
  unfold quadraticMean firstMean empiricalMean
  simp only [smul_eq_mul]
  rw [← mul_add,← Finset.sum_add_distrib]
  simp_rw [he,Finset.sum_add_distrib,Finset.sum_sub_distrib,← Finset.mul_sum,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
  field_simp [Nat.cast_ne_zero.mpr hn.ne']
  <;> ring

theorem empirical_left_bound {b : ℝ} (s : IIDSample P (halfLaw 2 b)) {n : ℕ} (hn : 0<n)
    (ω : Ω) (hx : ∀ i,0≤s.obs i ω) {d : ℝ} (hd : 0≤d) :
    empiricalMean s (L d) n ω≤d^2 := by
  have hh : ∑ i ∈ Finset.range n,L d (s.obs i ω)≤∑ i ∈ Finset.range n,d^2 := by
    apply Finset.sum_le_sum
    intro i hi
    unfold L
    apply pow_le_pow_left₀ (le_max_right _ _) _ 2
    exact max_le (sub_le_self _ (hx i)) hd
  unfold empiricalMean
  rw [smul_eq_mul]
  have he := mul_le_mul_of_nonneg_left hh (by positivity : 0≤(n:ℝ)⁻¹)
  simp only [Finset.sum_const,Finset.card_range,nsmul_eq_mul] at he
  rw [← mul_assoc,inv_mul_cancel₀ (Nat.cast_ne_zero.mpr hn.ne'),one_mul] at he
  exact he

theorem edgeSum_eq {b : ℝ} (s : IIDSample P (halfLaw 2 b)) {n : ℕ} (hn : 0<n)
    (ω : Ω) {d : ℝ} (hd : 0<d) :
    empiricalMean s (L d) n ω=d^2/(n:ℝ)*HalfHeldCrossingRate.edgeSum s n 1 1 d ω := by
  have he (x : ℝ) : L d x=d^2*HalfHeldCrossingRate.edgeLoss 2 1 1 d x := by
    unfold L HalfHeldCrossingRate.edgeLoss
    rw [div_one,Real.rpow_two]
    have h : max (d-x) 0=d*max (1-x/d) 0 := by
      rw [mul_max_of_nonneg _ _ hd.le,mul_zero]
      congr 1
      field_simp [hd.ne']
    rw [h,mul_pow]
  unfold empiricalMean HalfHeldCrossingRate.edgeSum
  simp_rw [he,smul_eq_mul,← Finset.mul_sum]
  ring

theorem bulk_coefficient_gap {b : ℝ} (hb : 0<b) :
    (2*m b/(3*(root (q b))^2))^3<HalfHeldCrossingRate.edgeMean 2 b 1 1 := by
  have hq : 0<q b := by unfold q; positivity
  have hroot : 0<root (q b) := rpow_pos_of_pos hq _
  have hπ : 0<sqrt π := sqrt_pos.mpr pi_pos
  have he : (2*m b/(3*(root (q b))^2))^3=8*(m b)^3/(27*(q b)^2) := by
    rw [div_pow,mul_pow,mul_pow,← pow_mul,show (2*3:ℕ)=3*2 by norm_num,pow_mul,root_cube hq.le]
    norm_num
  rw [he]
  unfold HalfHeldCrossingRate.edgeMean m q
  rw [peak_eq hb]
  simp only [one_rpow,one_mul]
  have h1 : 8*(b/sqrt π)^3/(27*(b^2/2)^2)=32/(27*b*(sqrt π)^3) := by
    field_simp [hb.ne',hπ.ne'] <;> ring
  rw [h1]
  have h2 : 2/(b*sqrt π)*1/(2+1)=2/(3*b*sqrt π) := by ring
  rw [h2]
  apply (div_lt_div_iff₀ (by positivity : 0<27*b*(sqrt π)^3) (by positivity : 0<3*b*sqrt π)).mpr
  have he : (sqrt π)^3=sqrt π*π := by rw [pow_succ, sq_sqrt pi_pos.le,mul_comm]
  rw [he]
  nlinarith [mul_pos (mul_pos hb hπ) (show 0<54*π-96 by linarith [pi_gt_three])]


theorem choose_bulk_bound {b : ℝ} (hb : 0<b) :
    ∃ A>0,∃ e>0,e<q b/2 ∧ A^3<HalfHeldCrossingRate.edgeMean 2 b 1 1 ∧
      2*(m b+e)<A*((root (q b-e))^2+root (q b-e)*root (q b-2*e)+(root (q b-2*e))^2) := by
  let c := 2*m b/(3*(root (q b))^2)
  have hq : 0<q b := by unfold q; positivity
  have hm : 0<m b := by unfold m; positivity
  have hrootq : 0<root (q b) := rpow_pos_of_pos hq _
  have hc : 0<c := div_pos (mul_pos (by norm_num) hm) (mul_pos (by norm_num) (sq_pos_of_pos hrootq))
  have hgap := bulk_coefficient_gap hb
  have hE : 0<HalfHeldCrossingRate.edgeMean 2 b 1 1 := (pow_pos hc 3).trans hgap
  have hroot : c<root (HalfHeldCrossingRate.edgeMean 2 b 1 1) := by
    apply (pow_lt_pow_iff_left₀ hc.le (root_nonneg hE.le) (by norm_num : 3≠0)).mp
    rwa [root_cube hE.le]
  obtain ⟨A,hA,hA'⟩ := exists_between hroot
  have hA0 : 0<A := hc.trans hA
  have hA3 : A^3<HalfHeldCrossingRate.edgeMean 2 b 1 1 := by
    rw [← root_cube hE.le]
    exact pow_lt_pow_left₀ hA' hA0.le (by norm_num : (3:ℕ)≠0)
  let F (e : ℝ) := A*((root (q b-e))^2+root (q b-e)*root (q b-2*e)+(root (q b-2*e))^2)-2*(m b+e)
  have h1 : Continuous (fun e : ℝ ↦ root (q b-e)) := root_continuous.comp (continuous_const.sub continuous_id)
  have h2 : Continuous (fun e : ℝ ↦ root (q b-2*e)) := root_continuous.comp (by fun_prop)
  have hF : Continuous F := ((h1.pow 2 |>.add (h1.mul h2) |>.add (h2.pow 2)).const_mul A).sub (by fun_prop)
  have hF0 : 0<F 0 := by
    have hp : 0<3*(root (q b))^2 := mul_pos (by norm_num) (sq_pos_of_pos hrootq)
    have hh := (div_lt_iff₀ hp).mp hA
    simp [F]
    change 2*m b<A*(3*(root (q b))^2) at hh
    nlinarith
  have hnear : ∀ᶠ e in 𝓝[>] (0:ℝ),0<F e ∧ e<q b/2 := by
    filter_upwards [(hF.continuousAt.tendsto.mono_left nhdsWithin_le_nhds).eventually (Ioi_mem_nhds hF0),
      (show ∀ᶠ e in 𝓝[>] (0:ℝ),e<q b/2 from mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds (half_pos hq)))] with e he hq'
    exact ⟨he,hq'⟩
  obtain ⟨e,he,hpos⟩ := ((show ∀ᶠ e : ℝ in 𝓝[>] (0:ℝ),0<e from self_mem_nhdsWithin).and hnear).exists
  exact ⟨A,hA0,e,he,hpos.2,hA3,sub_pos.mp hpos.1⟩

/-- On the localized neighborhood the exact competitive profile forces
the crossing sum below a coefficient strictly smaller than its
population edge mean. -/
theorem local_edge_upper {b A e : ℝ} (hb : 0<b) (hA : 0<A) (he : 0<e) (heq : e<q b/2)
    (hcoef : 2*(m b+e)<A*((root (q b-e))^2+root (q b-e)*root (q b-2*e)+(root (q b-2*e))^2))
    (s : IIDSample P (halfLaw 2 b)) {n : ℕ} (hn : 0<n) (ω : Ω)
    (hx : ∀ i,0≤s.obs i ω) {d : ℝ} (hd : 0<d)
    (hd' : d<e/(2*(m b+e)))
    (hM : firstMean s n ω≤m b+e) (hQ : q b-e≤quadraticMean s n ω)
    (hfit : fitEvent s n ω d) :
    root (empiricalMean s (L d) n ω)≤A*d ∧
      root (quadraticMean s n ω)-root (empiricalMean s (R d) n ω)≤A*d ∧
      HalfHeldCrossingRate.edgeSum s n 1 1 d ω≤A^3*(n:ℝ)*d := by
  let Q := quadraticMean s n ω
  let Lm := empiricalMean s (L d) n ω
  let Rm := empiricalMean s (R d) n ω
  let M := firstMean s n ω
  have hM0 : 0≤M := mul_nonneg (by positivity) (Finset.sum_nonneg fun i _ ↦ hx i)
  have hq0 : 0<q b-2*e := by linarith
  have hQ0 : 0<Q := by dsimp [Q]; linarith
  have hM' : 0<m b+e := by unfold m; positivity
  have hdM : 2*d*M≤e := by
    have hh := (lt_div_iff₀ (show 0<2*(m b+e) by positivity)).mp hd'
    have he' := mul_le_mul_of_nonneg_left hM (by positivity : 0≤2*d)
    linarith
  have hR : q b-2*e≤Rm := by
    have hsplit := squared_split_mean s hn ω d
    have hl := empirical_left_bound s hn ω hx hd.le
    dsimp [Q,Lm,Rm,M] at *
    linarith
  have hR0 : 0<Rm := hq0.trans_le hR
  have hL0 : 0≤Lm := mul_nonneg (by positivity) (Finset.sum_nonneg fun i _ ↦ L_nonneg d _)
  have hprof := profile_competitive s hn ω hx hfit
  change root Lm+root Rm≤root Q at hprof
  have hQmax : root (q b-e)≤root Q := rpow_le_rpow (by linarith) hQ (by norm_num)
  have hRmax : root (q b-2*e)≤root Rm := rpow_le_rpow hq0.le hR (by norm_num)
  have hD : (root (q b-e))^2+root (q b-e)*root (q b-2*e)+(root (q b-2*e))^2≤
      (root Q)^2+root Q*root Rm+(root Rm)^2 := by
    gcongr <;> exact root_nonneg (by linarith)
  let D := (root Q)^2+root Q*root Rm+(root Rm)^2
  have hQr : 0<root Q := rpow_pos_of_pos hQ0 _
  have hRr : 0<root Rm := rpow_pos_of_pos hR0 _
  have hD0 : 0<D := by dsimp [D]; positivity
  have hcoef' : 2*M≤A*D := by
    have h := mul_le_mul_of_nonneg_left hD hA.le
    linarith [hM]
  have hsplit := squared_split_mean s hn ω d
  have hl := empirical_left_bound s hn ω hx hd.le
  have hQR : Q-Rm≤2*d*M := by dsimp [Q,Rm,M]; linarith
  have hident : Q-Rm=(root Q-root Rm)*D := by
    calc
      Q-Rm=(root Q)^3-(root Rm)^3 := by rw [root_cube hQ0.le,root_cube hR0.le]
      _ = _ := by dsimp [D]; ring
  have hrootR : root Q-root Rm≤A*d := by
    have hh := mul_le_mul_of_nonneg_right hcoef' hd.le
    apply (le_of_mul_le_mul_right _ hD0)
    calc
      (root Q-root Rm)*D=Q-Rm := hident.symm
      _ ≤ 2*d*M := hQR
      _ ≤ A*d*D := by nlinarith
  have hrootL : root Lm≤A*d := by linarith
  refine ⟨hrootL,hrootR,?_⟩
  have hL : Lm≤(A*d)^3 := by
    rw [← root_cube hL0]
    exact pow_le_pow_left₀ (root_nonneg hL0) hrootL 3
  have heq := edgeSum_eq s hn ω hd
  change Lm=d^2/(n:ℝ)*HalfHeldCrossingRate.edgeSum s n 1 1 d ω at heq
  rw [heq] at hL
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  apply (le_of_mul_le_mul_left _ (div_pos (sq_pos_of_pos hd) hn'))
  calc
    _ ≤ (A*d)^3 := hL
    _ = _ := by field_simp [hn'.ne'] <;> ring


/-- The actual globally profiled SNORM mode has the n-rate at every
right half-normal truth. No preliminary consistency assumption is
imposed. -/
theorem mode_rate {b : ℝ} (hb : 0<b) (s : IIDSample P (halfLaw 2 b)) (est : EstimatorSequence Ω ℝ)
    (hfit : Tendsto (fun n ↦ P {ω | ¬fitEvent s n ω (est.estimate n ω)}) atTop (𝓝 0)) :
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*est.estimate n ω) := by
  obtain ⟨A,hA,e,he,heq,hAgap,hcoef⟩ := choose_bulk_bound hb
  obtain ⟨T,hAT,hT⟩ := exists_between hAgap
  have hT0 : 0<T := (pow_pos hA 3).trans hAT
  obtain ⟨δ₃,hδ₃,C,hC,hpeel⟩ := HalfHeldCrossingRate.edge_uniform_lower
    (v:=2) (b:=b) (a:=1) (d:=1) (by norm_num) hb one_pos one_pos hT0 hT s
  let δ := min δ₃ (e/(2*(m b+e)))
  have hme : 0<m b+e := by unfold m; positivity
  have hδ : 0<δ := lt_min hδ₃ (div_pos he (by positivity))
  have hloc := mode_consistent hb s est hfit
  rw [Consistent,tendstoInMeasure_iff_dist] at hloc
  have hloc' := hloc δ hδ
  let H (n : ℕ) := {ω | firstMean s n ω<m b+e}
  let J (n : ℕ) := {ω | q b-e<quadraticMean s n ω}
  let F (n : ℕ) := {ω | ¬fitEvent s n ω (est.estimate n ω)}
  let G (n : ℕ) := {ω | dist (est.estimate n ω) 0<δ}
  let E := {ω | ∀ i,0<s.obs i ω}
  have hE : P Eᶜ=0 := positive_sample s
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := mean_upper_event hb s he
  have hJ : Tendsto (fun n ↦ P (J n)ᶜ) atTop (𝓝 0) := square_lower_event hb s he
  have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    change Tendsto (fun n ↦ P {ω | ¬dist (est.estimate n ω) 0<δ}) atTop (𝓝 0)
    simpa only [not_lt] using hloc'
  have ht : Tendsto (fun n ↦ P (G n)ᶜ+P (H n)ᶜ+P (J n)ᶜ+P (F n)) atTop (𝓝 0) := by
    simpa only [add_zero] using ((hG.add hH).add hJ).add hfit
  intro η hη
  let e' := min η 1/2
  have he' : 0<e' := ENNReal.div_pos (lt_min hη one_pos).ne' (by norm_num)
  have heη : e'+e'≤η := by
    change min η 1/2+min η 1/2≤η
    rw [ENNReal.add_halves]
    exact min_le_left _ _
  obtain ⟨B,hB,hB'⟩ : ∃ B>0,ENNReal.ofReal (C/B)<e' := by
    have hlim : Tendsto (fun B : ℝ ↦ ENNReal.ofReal (C/B)) atTop (𝓝 0) := by
      simpa [div_eq_mul_inv,Function.comp_def] using ENNReal.continuous_ofReal.continuousAt.tendsto.comp
        (tendsto_inv_atTop_zero.const_mul C)
    obtain ⟨B,hB,hB'⟩ := ((eventually_gt_atTop (0:ℝ)).and (hlim.eventually (Iio_mem_nhds he'))).exists
    exact ⟨B,hB,hB'⟩
  refine ⟨B,hB.le,?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ),ht.eventually (Iio_mem_nhds he')] with n hn hnG
  let Bad := {ω | ∃ w : ℝ, B/(n:ℝ)≤w ∧ w<δ₃ ∧ HalfHeldCrossingRate.edgeSum s n 1 1 w ω<T*(n:ℝ)*w}
  have hsub : {ω | B<‖(n:ℝ)*est.estimate n ω‖}⊆
      (((G n)ᶜ∪(H n)ᶜ)∪(J n)ᶜ)∪F n∪Eᶜ∪Bad := by
    intro ω hω
    by_contra hbad
    simp only [mem_union,mem_compl_iff,not_or,not_not] at hbad
    have hf : fitEvent s n ω (est.estimate n ω) := by simpa only [F,mem_setOf_eq,not_not] using hbad.1.1.2
    let d := est.estimate n ω
    have hd0 : 0≤d := (mode_bound hn (fun i : Fin n ↦ s.obs i ω) (fun i ↦ (hbad.1.2 i).le) hf).1
    have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    have hdB : B<(n:ℝ)*d := by
      change B<‖(n:ℝ)*d‖ at hω
      rw [Real.norm_of_nonneg (mul_nonneg hn'.le hd0)] at hω
      exact hω
    have hd : 0<d := (div_pos hB hn').trans ((div_lt_iff₀ hn').mpr (by linarith))
    have hdd : d<δ := by
      have hh : dist d 0<δ := hbad.1.1.1.1.1
      simpa [Real.dist_eq,abs_of_nonneg hd0] using hh
    have hM : firstMean s n ω<m b+e := hbad.1.1.1.1.2
    have hQ : q b-e<quadraticMean s n ω := hbad.1.1.1.2
    have hup := local_edge_upper hb hA he heq hcoef s hn ω (fun i ↦ (hbad.1.2 i).le) hd
      (hdd.trans_le (min_le_right _ _)) hM.le hQ.le hf
    have hstrict := mul_lt_mul_of_pos_right hAT (mul_pos hn' hd)
    have hstrict' : HalfHeldCrossingRate.edgeSum s n 1 1 d ω<T*(n:ℝ)*d := by linarith [hup.2.2]
    exact hbad.2 ⟨d,((div_lt_iff₀ hn').mpr (by linarith)).le,hdd.trans_le (min_le_left _ _),hstrict'⟩
  apply (measure_mono hsub).trans_lt
  calc
    _ ≤ P (G n)ᶜ+P (H n)ᶜ+P (J n)ᶜ+P (F n)+P Eᶜ+P Bad := by
      exact (measure_union_le _ _).trans (add_le_add_left
        ((measure_union_le _ _).trans (add_le_add_left
          ((measure_union_le _ _).trans (add_le_add_left
            ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)) _)) _)) _)
    _ = P (G n)ᶜ+P (H n)ᶜ+P (J n)ᶜ+P (F n)+P Bad := by rw [hE,add_zero]
    _ ≤ P (G n)ᶜ+P (H n)ᶜ+P (J n)ᶜ+P (F n)+ENNReal.ofReal (C/B) := add_le_add_right (hpeel hn hB) _
    _ < e'+e' := ENNReal.add_lt_add hnG hB'
    _ ≤ η := heη

noncomputable def profileFraction {b : ℝ} (s : IIDSample P (halfLaw 2 b)) (n : ℕ) (ω : Ω) (d : ℝ) :=
  root (empiricalMean s (L d) n ω)/profileMean s n ω d

noncomputable def profileTotal {b : ℝ} (s : IIDSample P (halfLaw 2 b)) (n : ℕ) (ω : Ω) (d : ℝ) :=
  sqrt ((profileMean s n ω d)^3)

/-- The normal-scale closed profiling graph, using the original
existence-library mode fraction, with normalized empirical losses. -/
theorem profile_graph_eq {b : ℝ} (s : IIDSample P (halfLaw 2 b)) {n : ℕ} (hn : 0<n)
    (ω : Ω) (d : ℝ) :
    profileFraction s n ω d=UnivariateML.TwoPieceNormal.modeFraction (fun i : Fin n ↦ s.obs i ω) d ∧
      profileTotal s n ω d=sqrt (modeProfile (fun i : Fin n ↦ s.obs i ω) d/(n:ℝ)) := by
  let x : Fin n→ℝ := fun i ↦ s.obs i ω
  let N := (n:ℝ)^(-(1/3:ℝ))
  have hN : 0<N := rpow_pos_of_pos (Nat.cast_pos.mpr hn) _
  have hL : root (empiricalMean s (L d) n ω)=N*root (leftSquares x d) := by
    unfold empiricalMean root leftSquares x N
    simp only [smul_eq_mul,L]
    rw [Fin.sum_univ_eq_sum_range (fun i ↦ (max (d-s.obs i ω) 0)^2) n,
      mul_rpow (by positivity : 0≤(n:ℝ)⁻¹) (Finset.sum_nonneg fun _ _ ↦ sq_nonneg _),
      inv_rpow (Nat.cast_nonneg n),rpow_neg (Nat.cast_nonneg n)]
  constructor
  · unfold profileFraction UnivariateML.TwoPieceNormal.modeFraction
    rw [hL,profileMean_eq s hn]
    exact mul_div_mul_left _ _ hN.ne'
  · unfold profileTotal
    rw [profileMean_eq s hn,mul_pow]
    have hN3 : N^3=(n:ℝ)⁻¹ := by
      unfold N
      rw [← rpow_natCast,← rpow_mul (Nat.cast_nonneg n)]
      norm_num [rpow_neg_one]
    rw [hN3]
    change sqrt ((n:ℝ)⁻¹*modeProfile x d)=_
    congr 1
    ring

theorem square_upper_event {b : ℝ} (hb : 0<b) (s : IIDSample P (halfLaw 2 b))
    {e : ℝ} (he : 0<e) :
    Tendsto (fun n ↦ P {ω | ¬(quadraticMean s n ω<q b+e)}) atTop (𝓝 0) := by
  let _ := half_probability (v:=2) (by norm_num) hb
  change Tendsto (fun n ↦ P ({ω | quadraticMean s n ω<q b+e})ᶜ) atTop (𝓝 0)
  apply nullEvent_failure
  · intro n
    exact nullMeasurableSet_lt (empirical_measurable s (by fun_prop) n) aemeasurable_const
  · filter_upwards [s.empiricalMean_tendsto_ae (show Measurable (fun x : ℝ ↦ x^2) by fun_prop)
      (square_integrable hb)] with ω hω
    rw [moment_two hb] at hω
    exact hω.eventually (Iio_mem_nhds (lt_add_of_pos_right _ he))

/-- Deterministic width control in the actual SNORM profile. -/
theorem local_width_bounds {b A e : ℝ} (hb : 0<b) (hA : 0<A) (he : 0<e) (heq : e<q b/2)
    (hcoef : 2*(m b+e)<A*((root (q b-e))^2+root (q b-e)*root (q b-2*e)+(root (q b-2*e))^2))
    (s : IIDSample P (halfLaw 2 b)) {n : ℕ} (hn : 0<n) (ω : Ω)
    (hx : ∀ i,0≤s.obs i ω) {d : ℝ} (hd : 0≤d)
    (hd' : d<e/(2*(m b+e)))
    (hM : firstMean s n ω≤m b+e) (hQ : q b-e≤quadraticMean s n ω)
    (hQ' : quadraticMean s n ω≤q b+e) (hfit : fitEvent s n ω d) :
    0≤profileFraction s n ω d ∧
    profileFraction s n ω d≤(A/root (q b-2*e))*d ∧
    |profileTotal s n ω d-sqrt (quadraticMean s n ω)|≤
      (3*A*(root (q b+e))^2/sqrt (q b-e))*d := by
  let Q := quadraticMean s n ω
  let u := root (empiricalMean s (L d) n ω)
  let v := root (empiricalMean s (R d) n ω)
  let W := u+v
  have hQ0 : 0<Q := by dsimp [Q]; linarith
  have hL0 : 0≤empiricalMean s (L d) n ω := mul_nonneg (by positivity) (Finset.sum_nonneg fun i _ ↦ L_nonneg d _)
  have hR0 : 0≤empiricalMean s (R d) n ω := mul_nonneg (by positivity) (Finset.sum_nonneg fun i _ ↦ R_nonneg d _)
  have hu : 0≤u := root_nonneg hL0
  have hv : 0≤v := root_nonneg hR0
  have hW : W≤root Q := profile_competitive s hn ω hx hfit
  have hR : q b-2*e≤empiricalMean s (R d) n ω := by
    have hsplit := squared_split_mean s hn ω d
    have hl := empirical_left_bound s hn ω hx hd
    have hh := (lt_div_iff₀ (show 0<2*(m b+e) by unfold m; positivity)).mp hd'
    have hM' := mul_le_mul_of_nonneg_left hM (by positivity : 0≤2*d)
    linarith
  have hV : root (q b-2*e)≤v := rpow_le_rpow (by linarith) hR (by norm_num)
  have hV0 : 0<root (q b-2*e) := rpow_pos_of_pos (by linarith) _
  have hv0 : 0<v := hV0.trans_le hV
  have hW0 : 0<W := add_pos_of_nonneg_of_pos hu hv0
  have hlocal : u≤A*d ∧ root Q-v≤A*d := by
    rcases hd.eq_or_lt with h|h
    · have hL : empiricalMean s (L 0) n ω=0 := by
        unfold empiricalMean L
        have hh : ∑ i ∈ Finset.range n,(max (0-s.obs i ω) 0)^2=0 := by
          exact Finset.sum_eq_zero fun i _ ↦ by rw [max_eq_right (by linarith [hx i]),zero_pow (by norm_num)]
        rw [hh,smul_zero]
      have hR' : empiricalMean s (R 0) n ω=Q := by
        dsimp [Q,quadraticMean,empiricalMean,R]
        congr 1
        exact Finset.sum_congr rfl fun i _ ↦ by rw [sub_zero,max_eq_left (hx i)]
      dsimp [u,v]
      rw [← h,hL,hR',show root 0=0 by norm_num [root,Real.zero_rpow (by norm_num : (1/3:ℝ)≠0)]]
      simp
    · have hh := local_edge_upper hb hA he heq hcoef s hn ω hx h hd' hM hQ hfit
      exact ⟨hh.1,hh.2.1⟩
  have hfrac : profileFraction s n ω d=u/W := rfl
  rw [hfrac]
  refine ⟨div_nonneg hu hW0.le,?_,?_⟩
  · calc
      _ ≤ (A*d)/W := div_le_div_of_nonneg_right hlocal.1 hW0.le
      _ ≤ (A*d)/root (q b-2*e) := div_le_div_of_nonneg_left (mul_nonneg hA.le hd) hV0 (by dsimp [W]; linarith)
      _ = _ := by ring
  · have hQcube : (root Q)^3=Q := root_cube hQ0.le
    have hWcube : W^3≤Q := by rw [← hQcube]; exact pow_le_pow_left₀ hW0.le hW 3
    have ht : sqrt (W^3)≤sqrt Q := sqrt_le_sqrt hWcube
    change |sqrt (W^3)-sqrt Q|≤_
    rw [abs_of_nonpos (sub_nonpos.mpr ht),neg_sub]
    have hdiff : root Q-W≤A*d := by dsimp [W]; linarith [hlocal.2]
    have hQmax : root Q≤root (q b+e) := rpow_le_rpow hQ0.le hQ' (by norm_num)
    have hD : (root Q)^2+root Q*W+W^2≤3*(root (q b+e))^2 := by
      have H : W≤root (q b+e) := hW.trans hQmax
      have h1 := pow_le_pow_left₀ (root_nonneg hQ0.le) hQmax 2
      have h2 := mul_le_mul hQmax H hW0.le (root_nonneg (by linarith : 0≤q b+e))
      have h3 := pow_le_pow_left₀ hW0.le H 2
      nlinarith
    have hD0 : 0≤(root Q)^2+root Q*W+W^2 := add_nonneg (add_nonneg (sq_nonneg _) (mul_nonneg (root_nonneg hQ0.le) hW0.le)) (sq_nonneg _)
    have hcube : Q-W^3≤3*A*(root (q b+e))^2*d := by
      calc
        _ = (root Q)^3-W^3 := by rw [hQcube]
        _ = (root Q-W)*((root Q)^2+root Q*W+W^2) := by ring
        _ ≤ A*d*(3*(root (q b+e))^2) := mul_le_mul hdiff hD hD0 (mul_nonneg hA.le hd)
        _ = _ := by ring
    have heq' : (sqrt Q-sqrt (W^3))*(sqrt Q+sqrt (W^3))=Q-W^3 := by
      nlinarith [sq_sqrt hQ0.le,sq_sqrt (pow_nonneg hW0.le 3)]
    have hden : 0<sqrt (q b-e) := sqrt_pos.mpr (by linarith)
    have hden' : sqrt (q b-e)≤sqrt Q+sqrt (W^3) :=
      (sqrt_le_sqrt hQ).trans (le_add_of_nonneg_right (sqrt_nonneg _))
    rw [div_mul_eq_mul_div]
    apply (le_div_iff₀ hden).mpr
    calc
      _ ≤ (sqrt Q-sqrt (W^3))*(sqrt Q+sqrt (W^3)) :=
        mul_le_mul_of_nonneg_left hden' (sub_nonneg.mpr ht)
      _ = Q-W^3 := heq'
      _ ≤ _ := hcube


theorem profile_width_event {b : ℝ} (hb : 0<b) (s : IIDSample P (halfLaw 2 b))
    (est : EstimatorSequence Ω ℝ)
    (hfit : Tendsto (fun n ↦ P {ω | ¬fitEvent s n ω (est.estimate n ω)}) atTop (𝓝 0)) :
    ∃ C>0,Tendsto (fun n ↦ P {ω | ¬(0≤est.estimate n ω ∧
      0≤profileFraction s n ω (est.estimate n ω) ∧
      profileFraction s n ω (est.estimate n ω)≤C*est.estimate n ω ∧
      |profileTotal s n ω (est.estimate n ω)-sqrt (quadraticMean s n ω)|≤C*est.estimate n ω)}) atTop (𝓝 0) := by
  obtain ⟨A,hA,e,he,heq,hAgap,hcoef⟩ := choose_bulk_bound hb
  let δ := e/(2*(m b+e))
  have hδ : 0<δ := div_pos he (by unfold m; positivity)
  let C := max (A/root (q b-2*e)) (3*A*(root (q b+e))^2/sqrt (q b-e))
  have hC : 0<C := (div_pos hA (rpow_pos_of_pos (by linarith) _)).trans_le (le_max_left _ _)
  refine ⟨C,hC,?_⟩
  have hloc := mode_consistent hb s est hfit
  rw [Consistent,tendstoInMeasure_iff_dist] at hloc
  let G (n : ℕ) := {ω | dist (est.estimate n ω) 0<δ}
  let H (n : ℕ) := {ω | firstMean s n ω<m b+e}
  let J (n : ℕ) := {ω | q b-e<quadraticMean s n ω}
  let K (n : ℕ) := {ω | quadraticMean s n ω<q b+e}
  let F (n : ℕ) := {ω | ¬fitEvent s n ω (est.estimate n ω)}
  let E := {ω | ∀ i,0<s.obs i ω}
  have hE : P Eᶜ=0 := positive_sample s
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := mean_upper_event hb s he
  have hJ : Tendsto (fun n ↦ P (J n)ᶜ) atTop (𝓝 0) := square_lower_event hb s he
  have hK : Tendsto (fun n ↦ P (K n)ᶜ) atTop (𝓝 0) := square_upper_event hb s he
  have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    change Tendsto (fun n ↦ P {ω | ¬dist (est.estimate n ω) 0<δ}) atTop (𝓝 0)
    simpa only [not_lt] using hloc δ hδ
  have ht : Tendsto (fun n ↦ P (G n)ᶜ+P (H n)ᶜ+P (J n)ᶜ+P (K n)ᶜ+P (F n)) atTop (𝓝 0) := by
    simpa only [add_zero] using (((hG.add hH).add hJ).add hK).add hfit
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hsub : {ω | ¬(0≤est.estimate n ω ∧ 0≤profileFraction s n ω (est.estimate n ω) ∧
      profileFraction s n ω (est.estimate n ω)≤C*est.estimate n ω ∧
      |profileTotal s n ω (est.estimate n ω)-sqrt (quadraticMean s n ω)|≤C*est.estimate n ω)}⊆
      ((((G n)ᶜ∪(H n)ᶜ)∪(J n)ᶜ)∪(K n)ᶜ)∪F n∪Eᶜ := by
    intro ω hω
    by_contra hbad
    simp only [mem_union,mem_compl_iff,not_or,not_not] at hbad
    have hf : fitEvent s n ω (est.estimate n ω) := by simpa only [F,mem_setOf_eq,not_not] using hbad.1.2
    let d := est.estimate n ω
    have hd : 0≤d := (mode_bound hn (fun i : Fin n ↦ s.obs i ω) (fun i ↦ (hbad.2 i).le) hf).1
    have hdd : d<δ := by
      have hh : dist d 0<δ := hbad.1.1.1.1.1
      simpa [Real.dist_eq,abs_of_nonneg hd] using hh
    have hM : firstMean s n ω<m b+e := hbad.1.1.1.1.2
    have hQ : q b-e<quadraticMean s n ω := hbad.1.1.1.2
    have hQ' : quadraticMean s n ω<q b+e := hbad.1.1.2
    have hh := local_width_bounds hb hA he heq hcoef s hn ω (fun i ↦ (hbad.2 i).le) hd
      hdd hM.le hQ.le hQ'.le hf
    exact hω ⟨hd,hh.1,hh.2.1.trans (mul_le_mul_of_nonneg_right (le_max_left _ _) hd),
      hh.2.2.trans (mul_le_mul_of_nonneg_right (le_max_right _ _) hd)⟩
  apply (measure_mono hsub).trans
  calc
    _ ≤ P (G n)ᶜ+P (H n)ᶜ+P (J n)ᶜ+P (K n)ᶜ+P (F n)+P Eᶜ := by
      exact (measure_union_le _ _).trans (add_le_add_left
        ((measure_union_le _ _).trans (add_le_add_left
          ((measure_union_le _ _).trans (add_le_add_left
            ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)) _)) _)) _)
    _ = _ := by rw [hE,add_zero]

theorem tight_of_domination (X Y : ℕ→Ω→ℝ) {C : ℝ} (hC : 0<C)
    (hX : BoundedInProbability P X)
    (hY : Tendsto (fun n ↦ P {ω | C*‖X n ω‖<‖Y n ω‖}) atTop (𝓝 0)) :
    BoundedInProbability P Y := by
  intro η hη
  let e := min η 1/2
  have he : 0<e := ENNReal.div_pos (lt_min hη one_pos).ne' (by norm_num)
  obtain ⟨B,hB,hBt⟩ := hX e he
  refine ⟨C*B,mul_nonneg hC.le hB,?_⟩
  filter_upwards [hBt,hY.eventually (Iio_mem_nhds he)] with n hn hnY
  have hsub : {ω | C*B<‖Y n ω‖}⊆{ω | B<‖X n ω‖}∪{ω | C*‖X n ω‖<‖Y n ω‖} := by
    intro ω hω
    by_contra h
    have h1 : ‖X n ω‖≤B := le_of_not_gt (fun hh ↦ h (Or.inl hh))
    have h2 : ‖Y n ω‖≤C*‖X n ω‖ := le_of_not_gt (fun hh ↦ h (Or.inr hh))
    exact (not_lt_of_ge (h2.trans (mul_le_mul_of_nonneg_left h1 hC.le))) hω
  apply (measure_mono hsub).trans_lt
  calc
    _ ≤ P {ω | B<‖X n ω‖}+P {ω | C*‖X n ω‖<‖Y n ω‖} := measure_union_le _ _
    _ < e+e := ENNReal.add_lt_add hn hnY
    _ ≤ η := by change min η 1/2+min η 1/2≤η; rw [ENNReal.add_halves]; exact min_le_left _ _

/-- Full profiled coordinates: n-rate of the inward join and leakage
fraction, and n-rate loss of the ordinary RMS approximation for the
total normal width. -/
theorem profiled_joint_rate {b : ℝ} (hb : 0<b) (s : IIDSample P (halfLaw 2 b)) (est : EstimatorSequence Ω ℝ)
    (hfit : Tendsto (fun n ↦ P {ω | ¬fitEvent s n ω (est.estimate n ω)}) atTop (𝓝 0)) :
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*est.estimate n ω) ∧
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*profileFraction s n ω (est.estimate n ω)) ∧
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*(profileTotal s n ω (est.estimate n ω)-sqrt (quadraticMean s n ω))) := by
  have ht := mode_rate hb s est hfit
  obtain ⟨C,hC,hwidth⟩ := profile_width_event hb s est hfit
  refine ⟨ht,tight_of_domination _ _ hC ht ?_,tight_of_domination _ _ hC ht ?_⟩
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hwidth (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hω hh
    have hn : 0≤(n:ℝ) := Nat.cast_nonneg n
    have h1 := mul_le_mul_of_nonneg_left hh.2.2.1 hn
    have hw : 0≤profileFraction s n ω (est.estimate n ω) := hh.2.1
    have hd : 0≤est.estimate n ω := hh.1
    change C*‖(n:ℝ)*est.estimate n ω‖<‖(n:ℝ)*profileFraction s n ω (est.estimate n ω)‖ at hω
    rw [Real.norm_of_nonneg (mul_nonneg hn hd),Real.norm_of_nonneg (mul_nonneg hn hw)] at hω
    nlinarith
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hwidth (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hω hh
    have hn : 0≤(n:ℝ) := Nat.cast_nonneg n
    have h1 := mul_le_mul_of_nonneg_left hh.2.2.2 hn
    have hd : 0≤est.estimate n ω := hh.1
    change C*‖(n:ℝ)*est.estimate n ω‖<‖(n:ℝ)*(profileTotal s n ω (est.estimate n ω)-sqrt (quadraticMean s n ω))‖ at hω
    rw [Real.norm_of_nonneg (mul_nonneg hn hd),norm_mul,Real.norm_of_nonneg hn,Real.norm_eq_abs] at hω
    nlinarith

#print axioms profiled_joint_rate
#print axioms profile_graph_eq

#print axioms mode_rate
#print axioms mode_consistent
#print axioms profile_population_gap
#print axioms local_edge_upper

end Sample

#print axioms mode_bound
end Asymptotics.HalfNormalProfileRate
end
