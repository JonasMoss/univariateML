module
public import Asymptotics.Families.Twopiece3NormalDirect

set_option linter.style.header false
set_option maxHeartbeats 100000
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal
namespace Asymptotics.Supp3STDirectLip
open Twopiece3NormalDirect Twopiece3NormalStandardLip

theorem coordinate_bound (q r : V) (i : Fin 4) :
    |q i-r i| ≤ ‖q-r‖ := by
  simpa [Real.norm_eq_abs] using PiLp.norm_apply_le (q-r) i

theorem log_bound {a b : ℝ} (ha : 1 ≤ a) (hb : 1 ≤ b) :
    |log a-log b| ≤ |a-b| := by
  have ha' : 0<a := by linarith
  have hb' : 0<b := by linarith
  rcases le_total a b with h|h
  · rw [abs_of_nonpos (sub_nonpos.mpr (log_le_log ha' h)),
        abs_of_nonpos (sub_nonpos.mpr h)]
    have hh := log_le_sub_one_of_pos (div_pos hb' ha')
    rw [log_div hb'.ne' ha'.ne'] at hh
    have hh' : b/a-1 ≤ b-a := by
      have hh'' : b/a ≤ b-a+1 := (div_le_iff₀ ha').2 (by nlinarith [mul_nonneg (sub_nonneg.mpr h) (sub_nonneg.mpr ha)])
      linarith
    linarith
  · rw [abs_of_nonneg (sub_nonneg.mpr (log_le_log hb' h)),
        abs_of_nonneg (sub_nonneg.mpr h)]
    have hh := log_le_sub_one_of_pos (div_pos ha' hb')
    rw [log_div ha'.ne' hb'.ne'] at hh
    have hh' : a/b-1 ≤ a-b := by
      have hh'' : a/b ≤ a-b+1 := (div_le_iff₀ hb').2 (by nlinarith [mul_nonneg (sub_nonneg.mpr h) (sub_nonneg.mpr hb)])
      linarith
    linarith

theorem scaled_log_bound {c a b : ℝ} (hc : 0<c) (ha : c≤a) (hb : c≤b) :
    |log a-log b| ≤ |a-b|/c := by
  have ha' := hc.trans_le ha
  have hb' := hc.trans_le hb
  have h := log_bound ((one_le_div hc).2 ha) ((one_le_div hc).2 hb)
  rw [log_div ha'.ne' hc.ne',log_div hb'.ne' hc.ne',
    show log a-log c-(log b-log c)=log a-log b by ring,
    ← sub_div,abs_div,abs_of_pos hc] at h
  exact h

private theorem merge_bound {c L W X d : ℝ} (hc : 0<c) (hL : 0≤L)
    (hW : 1≤W) (hX : 0≤X) (hd : 0≤d) :
    d/c+L*W*(d+d+(1/c+X/c^2)*d)≤
      (1/c+L*(2+1/c+1/c^2))*W*(1+X)*d := by
  have hW0 : 0≤W := zero_le_one.trans hW
  have h1 : 1≤1+X := by linarith
  have hcoef : 2+1/c+X/c^2≤(2+1/c+1/c^2)*(1+X) := by
    rw [show X/c^2=(1/c^2)*X by ring]
    nlinarith only [mul_nonneg (show 0≤2+1/c by positivity) hX,show 0≤1/c^2 by positivity]
  have hC : 0≤1/c := by positivity
  have h₁ : d/c≤1/c*(W*(1+X)*d) := by
    rw [div_eq_mul_inv,one_div,mul_comm d]
    exact mul_le_mul_of_nonneg_left (le_mul_of_one_le_left hd (one_le_mul_of_one_le_of_one_le hW h1)) (by positivity)
  have h₂ := mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_right hcoef hd) (mul_nonneg hL hW0)
  calc
    _ = d/c+L*W*((2+1/c+X/c^2)*d) := by ring
    _ ≤ _ := add_le_add h₁ h₂
    _ = _ := by ring

/-- Uniform direct-coordinate Lipschitz bound on a feasible parameter box.
The observation-dependent radius is shared by both standardized residuals. -/
theorem box_lipschitz {c A : ℝ} (hc : 0<c) (hA : 1≤A) :
    ∃ C≥0, ∀ x : ℝ, ∀ q r : V,
      q∈Twopiece3NormalDirect.domain → r∈Twopiece3NormalDirect.domain →
      c≤q 1 → c≤r 1 → |q 0|≤A → |r 0|≤A →
      |q 2|≤A → |r 2|≤A → q 3≤1/32 → r 3≤1/32 →
      |ell x q-ell x r|≤
        C*(1+(1+(|x|+A)/c)^2)^12*(1+|x|+A)*‖q-r‖ := by
  obtain ⟨L,hL,hLip⟩ := extension_lipschitz hA
  let C := 1/c+L*(2+1/c+1/c^2)
  refine ⟨C,by dsimp [C]; positivity,?_⟩
  intro x q r hq hr hq1 hr1 hq0 hr0 hq2 hr2 hq3 hr3
  have hqp := hc.trans_le hq1
  have hrp := hc.trans_le hr1
  let Z := 1+(|x|+A)/c
  have hZ : 1≤Z := by dsimp [Z]; linarith [show 0≤(|x|+A)/c by positivity]
  have hZq : |z x q|≤Z := by
    rw [z,abs_div,abs_of_pos hqp]
    have h := div_le_div_of_nonneg_left (abs_nonneg (x-q 0)) hc hq1
    have hh := div_le_div_of_nonneg_right ((abs_sub x (q 0)).trans (add_le_add (le_refl |x|) hq0)) hc.le
    exact (h.trans hh).trans (by dsimp [Z]; linarith)
  have hZr : |z x r|≤Z := by
    rw [z,abs_div,abs_of_pos hrp]
    have h := div_le_div_of_nonneg_left (abs_nonneg (x-r 0)) hc hr1
    have hh := div_le_div_of_nonneg_right ((abs_sub x (r 0)).trans (add_le_add (le_refl |x|) hr0)) hc.le
    exact (h.trans hh).trans (by dsimp [Z]; linarith)
  have hz : |z x q-z x r| ≤ (1/c+(|x|+A)/c^2)*‖q-r‖ := by
    rw [show z x q-z x r=(r 0-q 0)/q 1+(x-r 0)*(r 1-q 1)/(q 1*r 1) by
      unfold z; field_simp [hqp.ne',hrp.ne']; ring]
    refine (abs_add_le _ _).trans ?_
    rw [abs_div,abs_div,abs_mul,abs_of_pos hqp,abs_of_pos (mul_pos hqp hrp),abs_sub_comm (r 0),abs_sub_comm (r 1)]
    have h₁ := (div_le_div_of_nonneg_right (coordinate_bound q r 0) hqp.le).trans
      (div_le_div_of_nonneg_left (norm_nonneg _) hc hq1)
    have h₂ := (abs_sub x (r 0)).trans (add_le_add (le_refl |x|) hr0)
    have hp : c^2≤q 1*r 1 := by rw [pow_two]; exact mul_le_mul hq1 hr1 hc.le hqp.le
    have h₃ := (div_le_div_of_nonneg_right
      (mul_le_mul h₂ (coordinate_bound q r 1) (abs_nonneg _) (by positivity)) (mul_pos hqp hrp).le).trans
      (div_le_div_of_nonneg_left (by positivity) (sq_pos_of_pos hc) hp)
    calc
      _ ≤ ‖q-r‖/c+(|x|+A)*‖q-r‖/c^2 := add_le_add h₁ h₃
      _ = _ := by ring
  have hStd := hLip Z hZ (q 3) ⟨hq.2.1,hq3⟩ (r 3) ⟨hr.2.1,hr3⟩
    (q 2) (r 2) (z x q) (z x r) hq2 hr2 hZq hZr
  have hlog := (scaled_log_bound hc hq1 hr1).trans
    (div_le_div_of_nonneg_right (coordinate_bound q r 1) hc.le)
  classical
  simp only [ell,if_pos (valid_of_domain hq x),if_pos (valid_of_domain hr x)]
  rw [show -log (q 1)+Twopiece2NormalSeam.extension (arg x q)-
      (-log (r 1)+Twopiece2NormalSeam.extension (arg x r))=
      -(log (q 1)-log (r 1))+
      (Twopiece2NormalSeam.extension (arg x q)-Twopiece2NormalSeam.extension (arg x r)) by ring]
  refine (abs_add_le _ _).trans ?_
  rw [abs_neg]
  have hsum := add_le_add (add_le_add (coordinate_bound q r 3) (coordinate_bound q r 2)) hz
  have hbound := hStd.trans (mul_le_mul_of_nonneg_left hsum (by positivity))
  have hW : 1≤(1+Z^2)^12 := one_le_pow₀ (by linarith [sq_nonneg Z])
  have hX : 0≤|x|+A := by linarith [abs_nonneg x]
  refine (add_le_add hlog hbound).trans ?_
  have h := merge_bound hc hL hW hX (norm_nonneg (q-r))
  simpa only [C,Z,add_assoc] using h

noncomputable def shapeLine (p : N) (t : ℝ) : V := WithLp.toLp 2 ![p 0,p 1,p 2,t]

theorem direct_shape_derivative {p : N} (hp : p∈Singular.SkewNormal.directDomain) (x : ℝ) :
    HasDerivWithinAt (fun t ↦ ell x (shapeLine p t))
      (SkewStudentNormalCDF.shapeScore (p 2) ((x-p 0)/p 1)) (Icc (0:ℝ) 1) 0 := by
  have h := SkewStudentNormalCDF.chartLog_shape_derivative (p 0) (log (p 1)) (p 2) x
  have hp1 : 0<p 1 := hp
  rw [exp_neg,exp_log hp1,←div_eq_mul_inv] at h
  apply h.congr
  · intro t ht
    have hD : shapeLine p t∈Twopiece3NormalDirect.domain := ⟨hp1,ht⟩
    rw [ell_eq hD]
    rfl
  · have hD : shapeLine p 0∈Twopiece3NormalDirect.domain := ⟨hp1,by norm_num [shapeLine]⟩
    rw [ell_eq hD]
    rfl

/-- With a shrinking inverse-df box the uniform polynomial tail can
be made arbitrarily steep. This is the useful ratio-envelope bound
after multiplication by the truth density. -/
theorem kernel_tail_small_box (z : ℝ) {δ t : ℝ} (hδ : 0<δ)
    (ht : t∈Icc (0:ℝ) δ) :
    -(1+t)*z^2*Binet.logQuot (t*z^2)/2≤
      -log (1+δ*z^2)/(2*δ) := by
  by_cases hz : z=0
  · simp [hz]
  rcases ht.1.eq_or_lt with ht0|ht0
  · rw [←ht0]
    simp only [zero_add,one_mul,zero_mul,Binet.logQuot_zero,mul_one]
    have hh := log_le_sub_one_of_pos (show 0<1+δ*z^2 by positivity)
    have h : log (1+δ*z^2)/(2*δ)≤z^2/2 := by
      apply (div_le_iff₀ (show 0<2*δ by positivity)).2
      linarith only [hh]
    simpa only [add_zero,one_mul,neg_mul,neg_div] using neg_le_neg h
  rw [Binet.logQuot_formula (mul_ne_zero ht0.ne' (pow_ne_zero 2 hz))]
  have he : -(1+t)*z^2*(log (1+t*z^2)/(t*z^2))/2 =
      -((1+t)/(2*t))*log (1+t*z^2) := by field_simp
  rw [he,neg_mul,neg_div,neg_le_neg_iff]
  have hfrac : 0≤t/δ := div_nonneg ht0.le hδ.le
  have hfrac1 : t/δ≤1 := (div_le_one hδ).2 ht.2
  have hc := strictConcaveOn_log_Ioi.concaveOn.2
      (show (1:ℝ)∈Ioi 0 by norm_num)
      (show (1+δ*z^2:ℝ)∈Ioi 0 from show 0<1+δ*z^2 by positivity)
      (sub_nonneg.mpr hfrac1) hfrac (show (1-t/δ)+t/δ=1 by ring)
  simp only [smul_eq_mul,log_one,mul_zero,zero_add] at hc
  rw [show (1-t/δ)*1+t/δ*(1+δ*z^2)=1+t*z^2 by field_simp [hδ.ne']; ring] at hc
  have hk : 0≤log (1+t*z^2) := log_nonneg (by linarith [mul_nonneg ht0.le (sq_nonneg z)])
  calc
    _ ≤ log (1+t*z^2)/(2*t) := by
      apply (le_of_mul_le_mul_right _ (show 0<2*t*δ by positivity))
      field_simp [hδ.ne',ht0.ne']
      field_simp [hδ.ne'] at hc
      rw [mul_comm (z^2) t]
      linarith only [hc]
    _ ≤ _ := by
      rw [div_mul_eq_mul_div]
      exact div_le_div_of_nonneg_right (by nlinarith [mul_nonneg ht0.le hk]) (by positivity)

theorem ratio_normalized {p : N} (hp : p∈Singular.SkewNormal.directDomain)
    {q : V} (hq : q∈Twopiece3NormalDirect.domain) :
    (∫ x,exp (ell x q-ell x (truth p)) ∂SkewNormalInterior.law p)=1 := by
  have hchart : chart q∈SkewStudentCDF.chartDomain 1 := hq.2
  have h := Twopiece2NormalConfine.chart_ratio_sq_mean hp hchart
  rw [←chart_truth] at h
  rw [←h]
  apply integral_congr_ae
  filter_upwards [] with x
  rw [ell_eq hq,ell_eq (truth_mem hp)]
  unfold BetaPrimeCommon.rootRatio
  rw [←exp_nat_mul]
  congr 1
  norm_num
  ring

noncomputable def embed : N →L[ℝ] V :=
  (show N →ₗ[ℝ] V from
    { toFun := truth
      map_add' := by intro x y; ext i; fin_cases i <;> simp [truth]
      map_smul' := by intro a x; ext i; fin_cases i <;> simp [truth] }).toContinuousLinearMap

theorem embed_eq (p : N) : embed p=truth p := rfl

noncomputable def axis : V := WithLp.toLp 2 ![0,0,0,1]

theorem direct_derivative {p : N} (hp : p∈Singular.SkewNormal.directDomain) (x : ℝ) :
    HasFDerivAt (ell x) (innerSL ℝ (SkewStudentNormalInformation.score p x)) (truth p) := by
  have h := (ell_C1 hp x).differentiableAt (by norm_num) |>.hasFDerivAt
  let D := fderiv ℝ (ell x) (truth p)
  have hd : HasFDerivAt (ell x) D (truth p) := h
  have he := hd.comp p (embed.hasFDerivAt (x:=p))
  change HasFDerivAt (ell x ∘ embed) (D.comp embed) p at he
  have hSN := SkewNormalInterior.log_deriv x hp
  have hEq : (ell x ∘ embed)=ᶠ[𝓝 p] Singular.SkewNormal.directLogDensity x := by
    filter_upwards [Singular.SkewNormal.directDomain_open.mem_nhds hp] with q hq
    exact ell_at_truth hq x
  have hcomp : D.comp embed=innerSL ℝ (SkewNormalInterior.gradient x p) :=
    (he.congr_of_eventuallyEq hEq.symm).unique hSN
  have haxis : D axis=SkewStudentNormalCDF.shapeScore (p 2) ((x-p 0)/p 1) := by
    have ht : HasDerivAt (fun t : ℝ ↦ truth p+t • axis) axis 0 := by
      simpa only [id_eq,one_smul] using ((hasDerivAt_id (0:ℝ)).smul_const axis).const_add (truth p)
    have heq : (fun t : ℝ ↦ truth p+t • axis)=shapeLine p := by
      funext t
      ext i
      fin_cases i <;> simp [axis,truth,shapeLine]
    rw [heq] at ht
    have ht0 : shapeLine p 0=truth p := rfl
    have hd' : HasFDerivAt (ell x) D (shapeLine p 0) := ht0 ▸ hd
    have hfull := hd'.comp_hasDerivAt 0 ht
    have hu : UniqueDiffWithinAt ℝ (Icc (0:ℝ) 1) 0 := (uniqueDiffOn_Icc (by norm_num : (0:ℝ)<1)) 0 (by norm_num)
    exact (hfull.hasDerivWithinAt.derivWithin hu).symm.trans ((direct_shape_derivative hp x).derivWithin hu)
  apply hd.congr_fderiv
  ext v
  let w : N := WithLp.toLp 2 ![v 0,v 1,v 2]
  have hv : v=embed w+v 3 • axis := by
    rw [embed_eq]
    ext i
    fin_cases i <;> simp [w,axis,truth]
  have hc := congrArg (fun A : N →L[ℝ] ℝ ↦ A w) hcomp
  change D (embed w)=_ at hc
  have hD : D v=D (embed w)+v 3*D axis := by
    conv_lhs => rw [hv]
    simp [map_add,map_smul]
  rw [hD,hc,haxis]
  have h0 : SkewStudentNormalInformation.coord p x 0=SkewNormalInterior.scoreCoord x p 0 := rfl
  have h1 : SkewStudentNormalInformation.coord p x 1=SkewNormalInterior.scoreCoord x p 1 := rfl
  have h2 : SkewStudentNormalInformation.coord p x 2=SkewNormalInterior.scoreCoord x p 2 := rfl
  have h3 : SkewStudentNormalInformation.coord p x 3=SkewStudentNormalCDF.shapeScore (p 2) ((x-p 0)/p 1) := rfl
  simp [SkewStudentNormalInformation.score,SkewNormalInterior.gradient,
    PiLp.inner_apply,Fin.sum_univ_four,Fin.sum_univ_three,Real.inner_apply,axis,w,h0,h1,h2,h3]

theorem polynomial_memLp {p : N} (hp : p∈Singular.SkewNormal.directDomain) (C : ℝ) (k : ℕ) :
    MemLp (fun x : ℝ ↦ C*(1+x^2)^k) 6 (SkewNormalInterior.law p) := by
  apply (integrable_norm_rpow_iff (p:=(6:ℝ≥0∞)) (by fun_prop) (by norm_num) (by simp)).mp
  norm_num only [ENNReal.toReal_ofNat,Real.rpow_natCast,Real.rpow_ofNat]
  have hI := (SkewNormalInterior.power_integrable hp (k*6)).const_mul (|C|^6*2^(k*6))
  apply hI.mono' (by fun_prop)
  filter_upwards [] with x
  rw [Real.norm_of_nonneg (show 0≤‖C*(1+x^2)^k‖^6 by positivity),Real.norm_eq_abs,abs_mul,
    abs_of_nonneg (show 0≤(1+x^2)^k by positivity),mul_pow,←pow_mul]
  have hW : (1+x^2)^(k*6)≤2^(k*6)*(1+x^(2*(k*6))) := by
    by_cases hx : x^2≤1
    · have h := pow_le_pow_left₀ (by positivity : 0≤1+x^2) (show 1+x^2≤2 by linarith) (k*6)
      exact h.trans (le_mul_of_one_le_right (by positivity) (by apply le_add_of_nonneg_right; rw [pow_mul]; positivity))
    · have h := pow_le_pow_left₀ (by positivity : 0≤1+x^2) (show 1+x^2≤2*x^2 by linarith) (k*6)
      rw [mul_pow,←pow_mul] at h
      exact h.trans (mul_le_mul_of_nonneg_left (by linarith) (by positivity))
  exact (mul_le_mul_of_nonneg_left hW (by positivity : 0≤|C|^6)).trans_eq (by ring)

/-- The direct-coordinate logarithmic criterion has an explicit
polynomial L6 envelope under every skew-normal truth. -/
theorem polynomial_box_lipschitz {c A : ℝ} (hc : 0<c) (hA : 1≤A) :
    ∃ C≥0, ∀ x : ℝ, ∀ q r : V,
      q∈Twopiece3NormalDirect.domain → r∈Twopiece3NormalDirect.domain →
      c≤q 1 → c≤r 1 → |q 0|≤A → |r 0|≤A →
      |q 2|≤A → |r 2|≤A → q 3≤1/32 → r 3≤1/32 →
      |ell x q-ell x r|≤C*(1+x^2)^13*‖q-r‖ := by
  obtain ⟨L,hL,h⟩ := box_lipschitz hc hA
  let K := 1+(1+A)/c
  have hK : 0<K := by dsimp [K]; positivity
  refine ⟨L*(1+2*K^2)^12*(2+A),by positivity,?_⟩
  intro x q r hq hr hq1 hr1 hq0 hr0 hq2 hr2 hq3 hr3
  refine (h x q r hq hr hq1 hr1 hq0 hr0 hq2 hr2 hq3 hr3).trans ?_
  let Z := 1+(|x|+A)/c
  have hZ : 0≤Z := by dsimp [Z]; positivity
  have hZ' : Z≤K*(1+|x|) := by
    dsimp [Z,K]
    rw [show (|x|+A)/c=(1/c)*|x|+A/c by ring,show (1+A)/c=1/c+A/c by ring]
    have h1 := mul_nonneg (show 0≤A/c by positivity) (abs_nonneg x)
    nlinarith only [h1,abs_nonneg x,show 0≤1/c by positivity]
  have hZ2 : Z^2≤K^2*(2*(1+x^2)) := by
    have h := pow_le_pow_left₀ hZ hZ' 2
    rw [mul_pow] at h
    have hh : (1+|x|)^2≤2*(1+x^2) := by nlinarith only [sq_nonneg (|x|-1),sq_abs x]
    exact h.trans (mul_le_mul_of_nonneg_left hh (sq_nonneg K))
  have hB : 1+Z^2≤(1+2*K^2)*(1+x^2) := by nlinarith only [hZ2,sq_nonneg x]
  have hpow := pow_le_pow_left₀ (by positivity : 0≤1+Z^2) hB 12
  rw [mul_pow] at hpow
  have hx : |x|≤1+x^2 := by nlinarith only [sq_nonneg (|x|-1),sq_abs x,sq_nonneg x]
  have hX : 1+|x|+A≤(2+A)*(1+x^2) := by
    nlinarith only [hx,mul_nonneg (show 0≤1+A by positivity) (sq_nonneg x)]
  have hM := mul_le_mul hpow hX (by positivity : 0≤1+|x|+A) (by positivity)
  change L*(1+Z^2)^12*(1+|x|+A)*‖q-r‖ ≤ _
  calc
    _ ≤ L*(((1+2*K^2)^12*(1+x^2)^12)*((2+A)*(1+x^2)))*‖q-r‖ := by
      rw [mul_assoc L]
      exact mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hM hL) (norm_nonneg _)
    _ = _ := by
      rw [show (1+x^2)^13=(1+x^2)^12*(1+x^2) by rw [pow_succ]]
      ac_rfl

/-- Uniform density tail through the normal face when the reciprocal
df is sufficiently small. This bound accommodates the squared
polynomial log-Lipschitz envelope. -/
theorem density_tail_box {c A : ℝ} (hc : 0<c) (hA : 1≤A) :
    ∃ C>0,∀ x : ℝ,∀ q : V, q∈Twopiece3NormalDirect.domain →
      c≤q 1 → q 1≤A → |q 0|≤A → q 3≤1/64 →
      SkewStudentCDF.chartDensity x (chart q)≤C/(1+x^2)^32 := by
  have htC : ContinuousOn Binet.tRatioExt (Icc (0:ℝ) 1) := fun t ht ↦
    (Binet.tRatioExt_hasDeriv (by linarith [ht.1] : -1<t)).continuousAt.continuousWithinAt
  obtain ⟨M,hM⟩ := (isCompact_Icc.image_of_continuousOn htC).isBounded.exists_norm_le
  let D := 1+130*A^2
  let K := exp (-log c-log (2*π)/2+M)
  refine ⟨2*K*D^32,by dsimp [K,D]; positivity,?_⟩
  intro x q hq hq1 hqA hq0 hq3
  have hqpos := hc.trans_le hq1
  have hchart : chart q∈SkewStudentCDF.chartDomain 1 := hq.2
  let y := z x q
  have hy : (x-q 0)^2=(q 1)^2*y^2 := by dsimp [y,z]; field_simp [hqpos.ne']
  have hsq : (x-q 0)^2≤A^2*y^2 := by
    rw [hy]
    exact mul_le_mul_of_nonneg_right (pow_le_pow_left₀ hqpos.le hqA 2) (sq_nonneg y)
  have hm : (q 0)^2≤A^2 := by simpa [sq_abs] using pow_le_pow_left₀ (abs_nonneg _) hq0 2
  have hx : x^2≤2*(x-q 0)^2+2*(q 0)^2 := by nlinarith only [sq_nonneg (x-2*q 0)]
  have hD : 1+x^2≤D*(1+y^2/64) := by
    dsimp [D]
    nlinarith only [hx,hsq,hm,mul_nonneg (sq_nonneg A) (sq_nonneg y),sq_nonneg y,sq_nonneg A]
  have hD0 : 0<D := by dsimp [D]; positivity
  have ht : q 3∈Icc (0:ℝ) (1/64) := ⟨hq.2.1,hq3⟩
  have htR : Binet.tRatioExt (q 3)≤M :=
    (le_abs_self _).trans (hM _ ⟨q 3,hq.2,rfl⟩)
  have hlog := kernel_tail_small_box y (δ:=1/64) (by norm_num) ht
  have hlog' : Face.StudentT.logDensity x (chart q).1 ≤
      -log c-log (2*π)/2+M-32*log (1+y^2/64) := by
    rw [←Face.StudentT.logDensityExt_eq x hchart]
    unfold Face.StudentT.logDensityExt
    change -log (q 1)-log (2*π)/2+Binet.tRatioExt (q 3)-
      (1+q 3)*((x-q 0)*exp (-log (q 1)))^2*
        Binet.logQuot (q 3*((x-q 0)*exp (-log (q 1)))^2)/2≤_
    rw [exp_neg,exp_log hqpos,←div_eq_mul_inv]
    change -log (q 1)-log (2*π)/2+Binet.tRatioExt (q 3)-
      (1+q 3)*y^2*Binet.logQuot (q 3*y^2)/2≤_
    rw [show 1+(1/64:ℝ)*y^2=1+y^2/64 by ring] at hlog
    norm_num at hlog
    linarith only [hlog,htR,log_le_log hc hq1]
  have hp : 0<1+y^2/64 := by positivity
  have hE : exp (Face.StudentT.logDensity x (chart q).1)≤K/(1+y^2/64)^32 := by
    have h := exp_le_exp.mpr hlog'
    rw [exp_sub,mul_comm (32:ℝ),exp_mul,exp_log hp,Real.rpow_ofNat] at h
    exact h
  have hpow := pow_le_pow_left₀ (by positivity : 0≤1+x^2) hD 32
  rw [mul_pow] at hpow
  have hfrac : K/(1+y^2/64)^32≤K*D^32/(1+x^2)^32 := by
    apply (div_le_div_iff₀ (by positivity) (by positivity)).2
    calc
      K*(1+x^2)^32≤K*(D^32*(1+y^2/64)^32) := mul_le_mul_of_nonneg_left hpow (exp_pos _).le
      _ = _ := by ac_rfl
  calc
    _ ≤ 2*StudentCommon.density (chart q).1 x := SkewStudentCDF.chartDensity_upper x hchart
    _ ≤ 2*(K*D^32/(1+x^2)^32) := mul_le_mul_of_nonneg_left (hE.trans hfrac) (by norm_num)
    _ = _ := by ring

noncomputable def unchart (q : SkewStudentCDF.Chart) : V :=
  WithLp.toLp 2 ![q.1 0,exp (q.1 1),q.2,q.1 2]

theorem unchart_continuous : Continuous unchart := by
  unfold unchart
  fun_prop

theorem unchart_chart {q : V} (hq : q∈Twopiece3NormalDirect.domain) : unchart (chart q)=q := by
  ext i
  fin_cases i <;> simp [unchart,chart,SkewStudentNormalCDF.shapeChart,exp_log hq.1]

theorem unchart_truth {p : N} (hp : p∈Singular.SkewNormal.directDomain) :
    unchart (Twopiece2NormalConfine.truth p)=truth p := by
  rw [←chart_truth]
  exact unchart_chart (truth_mem hp)

theorem chart_measurable : Measurable chart := by
  unfold chart SkewStudentNormalCDF.shapeChart
  fun_prop

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem direct_consistent {p : N} (hp : p∈Singular.SkewNormal.directDomain)
    (sample : IIDSample P (SkewNormalInterior.law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample ell Twopiece3NormalDirect.domain m) :
    Consistent P m.estimate (truth p) := by
  let mc : EstimatorSequence Ω SkewStudentCDF.Chart :=
    ⟨fun n w ↦ chart (m.estimate n w),fun n ↦ chart_measurable.comp (m.measurable_estimate n)⟩
  have hfit : Tendsto (fun n ↦ P {w | ¬(mc.estimate n w∈SkewStudentCDF.chartDomain 1 ∧
      meanGap sample SkewStudentCDF.chartLog (Twopiece2NormalConfine.truth p) n w (mc.estimate n w)≤0)})
      atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ measure_mono fun w hw hgood ↦ hw ?_
    refine ⟨hgood.1.2,?_⟩
    have h := hgood.2 (truth_mem hp)
    change (∑ i∈Finset.range n,ell (sample.obs i w) (truth p))≤
      ∑ i∈Finset.range n,ell (sample.obs i w) (m.estimate n w) at h
    have hd : m.estimate n w∈Twopiece3NormalDirect.domain := hgood.1
    simp_rw [ell_eq hd,ell_eq (truth_mem hp),chart_truth] at h
    unfold meanGap empiricalMean
    change (n:ℝ)⁻¹*(∑ i∈Finset.range n,SkewStudentCDF.chartLog (sample.obs i w) (Twopiece2NormalConfine.truth p))-
      (n:ℝ)⁻¹*(∑ i∈Finset.range n,SkewStudentCDF.chartLog (sample.obs i w) (chart (m.estimate n w)))≤0
    exact sub_nonpos.mpr (mul_le_mul_of_nonneg_left h (by positivity))
  have hzero : TendstoInMeasure P (fun (_:ℕ) (_:Ω) ↦ (0:ℝ)) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_dist]
    intro ε hε
    simp [not_le.mpr hε]
  have hc := Twopiece2NormalConfine.competitive_consistent 1 le_rfl hp sample mc (fun _ _ ↦ 0) hzero hfit
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε hε
  have h : ∀ᶠ q in 𝓝 (Twopiece2NormalConfine.truth p),dist (unchart q) (truth p)<ε := by
    rw [←unchart_truth hp]
    exact unchart_continuous.continuousAt.tendsto
      (Metric.ball_mem_nhds _ hε)
  obtain ⟨δ,hδ,hsub⟩ := Metric.mem_nhds_iff.mp h
  have hc' := (tendstoInMeasure_iff_dist.mp hc) δ hδ
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (show Tendsto _ atTop (𝓝 (0:ℝ≥0∞)) from by simpa only [add_zero] using hc'.add hm)
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ (measure_mono (t:= {w | δ≤dist (mc.estimate n w) (Twopiece2NormalConfine.truth p)} ∪
    {w | ¬(m.estimate n w∈Twopiece3NormalDirect.domain ∧ IsMaxOn (sampleLogLikelihood sample ell n w) Twopiece3NormalDirect.domain (m.estimate n w))}) ?_).trans
      (measure_union_le _ _)
  intro w hw
  by_contra hh
  have hbad : dist (mc.estimate n w) (Twopiece2NormalConfine.truth p)<δ :=
    lt_of_not_ge (fun h ↦ hh (Or.inl h))
  have hg : m.estimate n w∈Twopiece3NormalDirect.domain ∧
      IsMaxOn (sampleLogLikelihood sample ell n w) Twopiece3NormalDirect.domain (m.estimate n w) := by
    by_contra hb
    exact hh (Or.inr hb)
  have hmem : mc.estimate n w∈Metric.ball (Twopiece2NormalConfine.truth p) δ := by
    exact Metric.mem_ball.mpr hbad
  have hclose := hsub hmem
  change dist (unchart (chart (m.estimate n w))) (truth p)<ε at hclose
  rw [unchart_chart hg.1] at hclose
  exact hclose.not_ge hw

theorem domain_convex : Convex ℝ Twopiece3NormalDirect.domain := by
  intro u hu v hv a b ha hb hab
  change 0<a*u 1+b*v 1 ∧ a*u 3+b*v 3∈Icc (0:ℝ) 1
  refine ⟨?_,?_⟩
  · by_cases h : 0<a
    · exact add_pos_of_pos_of_nonneg (mul_pos h hu.1) (mul_nonneg hb hv.1.le)
    · have hb' : 0<b := by linarith
      exact add_pos_of_nonneg_of_pos (mul_nonneg ha hu.1.le) (mul_pos hb' hv.1)
  · exact ⟨add_nonneg (mul_nonneg ha hu.2.1) (mul_nonneg hb hv.2.1),
      (add_le_add (mul_le_mul_of_nonneg_left hu.2.2 ha)
        (mul_le_mul_of_nonneg_left hv.2.2 hb)).trans_eq (by simpa using hab)⟩

noncomputable def localRadius (p : N) := min (p 1/2) (1/64)
noncomputable def localBound (p : N) := 1+|p 0|+|p 1|+|p 2|

theorem radius_pos {p : N} (hp : p∈Singular.SkewNormal.directDomain) :
    0<localRadius p := lt_min (half_pos hp) (by norm_num)

theorem local_box {p : N} (hp : p∈Singular.SkewNormal.directDomain) {q : V}
    (hq : q∈Metric.closedBall (truth p) (localRadius p)) :
    p 1/2≤q 1 ∧ q 1≤localBound p ∧ |q 0|≤localBound p ∧
      |q 2|≤localBound p ∧ q 3≤1/64 := by
  have hn : ‖q-truth p‖≤localRadius p := by simpa [Metric.mem_closedBall,dist_eq_norm] using hq
  have hi (i : Fin 4) := (coordinate_bound q (truth p) i).trans hn
  have hρ : localRadius p≤1/64 := min_le_right _ _
  have hσ : localRadius p≤p 1/2 := min_le_left _ _
  have h1 : |q 1-p 1|≤localRadius p := hi 1
  have h0 : |q 0-p 0|≤localRadius p := hi 0
  have h2 : |q 2-p 2|≤localRadius p := hi 2
  have h3 : |q 3|≤localRadius p := by simpa [truth] using hi 3
  refine ⟨by linarith [(abs_le.mp h1).1],?_,?_,?_,(le_abs_self _).trans (h3.trans hρ)⟩
  · unfold localBound
    linarith [(abs_le.mp h1).2,le_abs_self (p 1),abs_nonneg (p 0),abs_nonneg (p 2)]
  · unfold localBound
    have h := abs_sub_le (q 0) (p 0) 0
    rw [sub_zero,sub_zero] at h
    linarith [abs_nonneg (p 1),abs_nonneg (p 2)]
  · unfold localBound
    have h := abs_sub_le (q 2) (p 2) 0
    rw [sub_zero,sub_zero] at h
    linarith [abs_nonneg (p 0),abs_nonneg (p 1)]

theorem local_feasible {p : N} (hp : p∈Singular.SkewNormal.directDomain) {q : V}
    (hq : q∈Metric.closedBall (truth p) (localRadius p)) (ht : 0≤q 3) :
    q∈Twopiece3NormalDirect.domain := by
  have h := local_box hp hq
  exact ⟨(half_pos hp).trans_le h.1,ht,h.2.2.2.2.trans (by norm_num)⟩

theorem score_norm_bound {p : N} (hp : p∈Singular.SkewNormal.directDomain) (x : ℝ)
    {B : ℝ} (hB : 0≤B)
    (hLip : ∀ q r : V, q∈Metric.closedBall (truth p) (localRadius p) →
      r∈Metric.closedBall (truth p) (localRadius p) → q∈Twopiece3NormalDirect.domain →
      r∈Twopiece3NormalDirect.domain → |ell x q-ell x r|≤B*‖q-r‖) :
    ‖SkewStudentNormalInformation.score p x‖≤B := by
  let g := SkewStudentNormalInformation.score p x
  by_cases hg : g=0
  · change ‖g‖≤B; rw [hg,norm_zero]; exact hB
  let v := if 0≤g 3 then g else -g
  have hv : 0≤v 3 := by
    dsimp [v]
    split_ifs with h
    · exact h
    · simpa using neg_nonneg.mpr (le_of_not_ge h)
  have hvnorm : ‖v‖=‖g‖ := by unfold v; split_ifs <;> simp
  have hvinner : |⟪g,v⟫|=‖g‖^2 := by
    unfold v
    split_ifs <;> simp [real_inner_self_eq_norm_sq]
  have hder : HasDerivAt (fun t : ℝ ↦ ell x (truth p+t • v)) ⟪g,v⟫ 0 := by
    have ht : HasDerivAt (fun t : ℝ ↦ truth p+t • v) v 0 := by
      simpa only [id_eq,one_smul] using ((hasDerivAt_id (0:ℝ)).smul_const v).const_add (truth p)
    have hd : HasFDerivAt (ell x) (innerSL ℝ g) (truth p+(0:ℝ) • v) := by
      simpa only [zero_smul,add_zero] using direct_derivative hp x
    have h := hd.comp_hasDerivAt 0 ht
    exact h
  have hlim : Tendsto (fun t : ℝ ↦ |(ell x (truth p+t • v)-ell x (truth p))/t|)
      (𝓝[>] 0) (𝓝 |⟪g,v⟫|) := by
    have h := hder.tendsto_slope_zero_right.abs
    simpa [smul_eq_mul,div_eq_mul_inv,mul_comm] using h
  have hclose : ∀ᶠ t : ℝ in 𝓝[>] 0, truth p+t • v∈Metric.closedBall (truth p) (localRadius p) := by
    have hC : ContinuousAt (fun t : ℝ ↦ truth p+t • v) 0 := by fun_prop
    have h := hC.tendsto (show Metric.closedBall (truth p) (localRadius p)∈𝓝 (truth p+(0:ℝ) • v) by
      simpa only [zero_smul,add_zero] using Metric.closedBall_mem_nhds (truth p) (radius_pos hp))
    exact nhdsWithin_le_nhds h
  have he : ∀ᶠ t : ℝ in 𝓝[>] 0, |(ell x (truth p+t • v)-ell x (truth p))/t|≤B*‖v‖ := by
    filter_upwards [hclose,self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with t ht htp
    have htp' : 0<t := htp
    have hq : truth p+t • v∈Twopiece3NormalDirect.domain :=
      local_feasible hp ht (by simpa [truth] using mul_nonneg htp'.le hv)
    rw [abs_div,abs_of_pos htp']
    apply (div_le_iff₀ htp').2
    have h := hLip _ _ ht (Metric.mem_closedBall_self (radius_pos hp).le) hq (truth_mem hp)
    rw [add_sub_cancel_left,norm_smul,Real.norm_of_nonneg htp'.le] at h
    exact h.trans_eq (by ring)
  have h := le_of_tendsto hlim he
  rw [hvinner,hvnorm] at h
  exact le_of_mul_le_mul_right (by simpa [pow_two] using h) (norm_pos_iff.mpr hg)

theorem density_ratio {p : N} (hp : p∈Singular.SkewNormal.directDomain) {q : V}
    (hq : q∈Twopiece3NormalDirect.domain) (x : ℝ) :
    exp (ell x q-ell x (truth p))=
      SkewStudentCDF.chartDensity x (chart q)/Singular.SkewNormal.density x p := by
  rw [ell_eq hq,ell_eq (truth_mem hp),chart_truth,exp_sub,SkewStudentCDF.chartLog,
    SkewStudentCDF.chartLog,exp_log (SkewStudentCDF.chartDensity_pos x (show chart q∈SkewStudentCDF.chartDomain 1 from hq.2)),
    Twopiece2NormalConfine.truth_density hp,exp_log (Singular.SkewNormal.density_pos x hp)]

/-- Uniform relative likelihood expansion before either the full fit or
the skew-normal restriction is maximized. -/
theorem expansion_nonsymmetric {p : N} (hp : p ∈ Singular.SkewNormal.directDomain)
    (ha : p 2 ≠ 0) (sample : IIDSample P (SkewNormalInterior.law p)) :
    let I := SkewStudentNormalInformation.information p
    let u := normalizedScore sample (SkewStudentNormalInformation.score p)
    let J := Matrix.toEuclideanCLM (𝕜 := ℝ) I
    Face.RelativePeeling P (Face.localDomain Twopiece3NormalDirect.domain (truth p))
      (Face.contrast sample ell (truth p)) J u ∧
    TendstoInDistribution u atTop (fun z : V ↦ J z) (fun _ ↦ P)
      (multivariateGaussian 0 I⁻¹) := by
  let := SkewNormalInterior.probability hp
  let I := SkewStudentNormalInformation.information p
  let g := SkewStudentNormalInformation.score p
  have hA : 1≤localBound p := by unfold localBound; linarith [abs_nonneg (p 0),abs_nonneg (p 1),abs_nonneg (p 2)]
  obtain ⟨C,hC,hLip⟩ := polynomial_box_lipschitz (half_pos hp) hA
  obtain ⟨K,hK,hTail⟩ := density_tail_box (half_pos hp) hA
  let B (x : ℝ) := C*(1+x^2)^13
  let R (x : ℝ) := K*C^2/(Singular.SkewNormal.density x p*(1+x^2)^6)
  let E (x : ℝ) := (B x)^2+R x
  have hB (x : ℝ) : 0≤B x := by dsimp [B]; positivity
  have hBLp : MemLp B 6 (SkewNormalInterior.law p) := polynomial_memLp hp C 13
  have hB2 : Integrable (fun x ↦ (B x)^2) (SkewNormalInterior.law p) :=
    (hBLp.mono_exponent (by norm_num : (2:ℝ≥0∞)≤6)).integrable_sq
  have hRi : Integrable R (SkewNormalInterior.law p) := by
    rw [SkewNormalInterior.integrable_law_iff hp]
    have hi := (StudentCommon.kernel_integrable_shift (a:=6) (t:=1) (m:=0) (by norm_num) one_pos).const_mul (K*C^2)
    apply hi.congr
    filter_upwards [] with x
    have hden : 0<1+x^2 := by positivity
    simp only [one_mul,sub_zero,Real.rpow_neg hden.le,Real.rpow_ofNat]
    dsimp [R]
    field_simp [(Singular.SkewNormal.density_pos x hp).ne',hden.ne']
  have hEi : Integrable E (SkewNormalInterior.law p) := hB2.add hRi
  have hlip (x : ℝ) (q r : V) (hq : q∈Metric.closedBall (truth p) (localRadius p))
      (hr : r∈Metric.closedBall (truth p) (localRadius p))
      (hqd : q∈Twopiece3NormalDirect.domain) (hrd : r∈Twopiece3NormalDirect.domain) :
      |ell x q-ell x r|≤B x*‖q-r‖ := by
    obtain ⟨hq1,hqA,hq0,hq2,hq3⟩ := local_box hp hq
    obtain ⟨hr1,hrA,hr0,hr2,hr3⟩ := local_box hp hr
    exact hLip x q r hqd hrd hq1 hr1 hq0 hr0 hq2 hr2 (hq3.trans (by norm_num)) (hr3.trans (by norm_num))
  have hEnv (q : V) (hq : q∈Twopiece3NormalDirect.domain) (hn : ‖q-truth p‖≤localRadius p) (x : ℝ) :
      ((1+exp (ell x q-ell x (truth p)))/2)*(B x)^2+(B x)^2/2≤E x := by
    obtain ⟨hq1,hqA,hq0,hq2,hq3⟩ := local_box hp (show q∈Metric.closedBall (truth p) (localRadius p) by simpa [Metric.mem_closedBall,dist_eq_norm] using hn)
    have htail := hTail x q hq hq1 hqA hq0 hq3
    have hd : 0<Singular.SkewNormal.density x p := Singular.SkewNormal.density_pos x hp
    have hW : 0<1+x^2 := by positivity
    have hratio := density_ratio hp hq x
    have hBnd : exp (ell x q-ell x (truth p))*(B x)^2≤R x := by
      rw [hratio]
      refine (mul_le_mul_of_nonneg_right (div_le_div_of_nonneg_right htail hd.le) (sq_nonneg _)).trans_eq ?_
      dsimp [B,R]
      rw [mul_pow,←pow_mul]
      have hpow : (1+x^2)^32=(1+x^2)^26*(1+x^2)^6 := by rw [←pow_add]
      rw [hpow]
      field_simp [hd.ne',hW.ne']
      <;> ring
    have hnon : 0≤R x := by dsimp [R]; positivity
    dsimp [E]
    nlinarith only [hBnd,hnon]
  exact Chaining.nonsmooth_face_expansion (truth p) Twopiece3NormalDirect.domain 3
    (truth_mem hp) (fun q hq ↦ hq.2.1) ell g I (SkewStudentNormalInformation.scoreMoments hp ha)
    (radius_pos hp) (fun q hq ht ↦ local_feasible hp hq ht) ell_measurable
    (ae_of_all _ fun x ↦ ⟨ell_C1 hp x,direct_derivative hp x⟩) B E hB hBLp hEi
    (fun x ↦ score_norm_bound hp x (hB x) (hlip x)) hlip hEnv
    (fun q hq _ ↦ ratio_normalized hp hq) (by norm_num) (by norm_num) sample

/-- Global closure-fit limit at the nonsymmetric skew-normal member,
in direct location, ordinary scale, slant and reciprocal-df coordinates. -/
theorem mle_limit_nonsymmetric {p : N} (hp : p∈Singular.SkewNormal.directDomain) (ha : p 2≠0)
    (sample : IIDSample P (SkewNormalInterior.law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample ell Twopiece3NormalDirect.domain m) :
    Consistent P m.estimate (truth p) ∧
    let I := SkewStudentNormalInformation.information p
    let b := Face.argmax (C:=Face.tangent Twopiece3NormalDirect.domain (truth p))
      isClosed_closure (Face.zero_mem_tangent _ _ (truth_mem hp))
      (Chaining.faceInformation (SkewStudentNormalInformation.scoreMoments hp ha).posDef)
    TendstoInDistribution (rootNError m.estimate (truth p)) atTop
      (fun z : V ↦ b (Matrix.toEuclideanCLM (𝕜:=ℝ) I z)) (fun _ ↦ P)
      (multivariateGaussian 0 I⁻¹) := by
  let := SkewNormalInterior.probability hp
  have hcons := direct_consistent hp sample m hm
  refine ⟨hcons,?_⟩
  have hmeas (n : ℕ) : AEMeasurable (fun w ↦ sampleLogLikelihood sample ell n w (m.estimate n w)-
      sampleLogLikelihood sample ell n w (truth p)) P := by
    unfold sampleLogLikelihood
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ ell_joint_measurable.comp_aemeasurable
      ((sample.law i).aemeasurable.prodMk (m.measurable_estimate n).aemeasurable)).sub
      (Finset.aemeasurable_fun_sum _ fun i _ ↦ (ell_measurable _).comp_aemeasurable (sample.law i).aemeasurable)
  obtain ⟨hPeel,hU⟩ := expansion_nonsymmetric hp ha sample
  exact (Face.peeling_mle_limit domain_convex (truth_mem hp)
    (Chaining.faceInformation (SkewStudentNormalInformation.scoreMoments hp ha).posDef)
    hU hPeel m hm hcons hmeas).1

theorem tangent_halfspace {p : N} (hp : p∈Singular.SkewNormal.directDomain) :
    Face.tangent Twopiece3NormalDirect.domain (truth p)={v : V | 0≤v 3} := by
  apply Subset.antisymm
  · apply closure_minimal _ (isClosed_le continuous_const (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 3))
    intro v hv
    obtain ⟨n,hn⟩ := mem_iUnion.mp hv
    change Face.localMap (truth p) n v∈Twopiece3NormalDirect.domain at hn
    rw [Face.localMap_apply] at hn
    have h : 0≤(Face.scale n)⁻¹*v 3 := by simpa [truth] using hn.2.1
    exact nonneg_of_mul_nonneg_right h (inv_pos.mpr (Face.scale_pos n))
  · intro v hv
    have hv' : 0≤v 3 := hv
    have ht : Tendsto (fun n : ℕ ↦ (sqrt (n:ℝ))⁻¹*‖v‖) atTop (𝓝 0) := by
      simpa using (tendsto_inv_atTop_zero.comp (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)).mul_const ‖v‖
    obtain ⟨n,hn,hn'⟩ := ((eventually_gt_atTop (0:ℕ)).and
      (ht.eventually (Iio_mem_nhds (radius_pos hp)))).exists
    apply subset_closure
    apply mem_iUnion.mpr
    refine ⟨n,?_⟩
    change Face.localMap (truth p) n v∈Twopiece3NormalDirect.domain
    rw [Face.localMap_apply]
    apply local_feasible hp
    · rw [Metric.mem_closedBall,dist_eq_norm,add_sub_cancel_left,norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr (Face.scale_pos n).le),Face.scale_eq hn]
      exact hn'.le
    · simpa [truth] using mul_nonneg (inv_nonneg.mpr (Face.scale_pos n).le) hv'

#print axioms tangent_halfspace
#print axioms mle_limit_nonsymmetric
#print axioms score_norm_bound
#print axioms direct_consistent
#print axioms density_tail_box
#print axioms polynomial_memLp
#print axioms polynomial_box_lipschitz
#print axioms direct_derivative
#print axioms ratio_normalized
#print axioms kernel_tail_small_box
#print axioms direct_shape_derivative
#print axioms box_lipschitz
end Asymptotics.Supp3STDirectLip
