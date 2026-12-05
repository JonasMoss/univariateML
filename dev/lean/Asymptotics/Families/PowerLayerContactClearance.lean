module

public import Asymptotics.Families.ExpWeibullLayer
public import Asymptotics.Families.GB2LayerCommon
public import Asymptotics.Families.GenGammaFreePowerRate
public import Asymptotics.Families.PGWLayer
import Mathlib.Analysis.SpecialFunctions.Trigonometric.DerivHyp

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.PowerLayerContactClearance

/-- The exponentiated-Weibull transition has a uniform lower bound,
including in the small exponent collar. -/
theorem ew_error_lower {u : ℝ} (hu : 0<u) :
    -(u/2) < u+ExpWeibullLayer.error u - u := by
  have H := self_lt_sinh_iff.mpr (half_pos hu)
  rw [sinh_eq] at H
  have H' := mul_lt_mul_of_pos_right H (exp_pos (u/2))
  have he : exp (u/2)*exp (u/2)=exp u := by rw [← exp_add]; ring_nf
  have he' : exp (-(u/2))*exp (u/2)=1 := by rw [← exp_add,neg_add_cancel,exp_zero]
  have hE : u*exp (u/2)<exp u-1 := by nlinarith only [H',he,he']
  have hQ : 0<1-exp (-u) := sub_pos.mpr (exp_lt_one_iff.mpr (neg_neg_of_pos hu))
  have hh : u*exp (-(u/2))<1-exp (-u) := by
    have h := mul_lt_mul_of_pos_right hE (exp_pos (-u))
    rw [sub_mul,one_mul,← exp_add,add_neg_cancel,exp_zero,mul_assoc,← exp_add,
      show u/2+ -u= -(u/2) by ring] at h
    exact h
  have hl := log_lt_log (mul_pos hu (exp_pos _)) hh
  rw [log_mul hu.ne' (exp_ne_zero _),log_exp] at hl
  unfold ExpWeibullLayer.error
  linarith

theorem ew_loss_lower {c : ℝ} (hc : 0<c) (z : ℝ) :
    exp z/2 < exp z-(c-1)*ExpWeibullLayer.error (exp z) := by
  have h := ew_error_lower (exp_pos z)
  have h' := (ExpWeibullLayer.error_bounds (exp_pos z)).2
  nlinarith only [h,mul_neg_of_pos_of_neg hc h']

theorem exp_half_gt (z : ℝ) : z<exp z/2 := by
  by_cases hz : 0≤z
  · nlinarith [quadratic_le_exp_of_nonneg hz,sq_nonneg (z-1)]
  · linarith [exp_pos z]

theorem ew_loss_contact {c : ℝ} (hc : 0<c) (z : ℝ) :
    max z 0<exp z-(c-1)*ExpWeibullLayer.error (exp z) := by
  apply max_lt
  · exact (exp_half_gt z).trans (ew_loss_lower hc z)
  · exact (half_pos (exp_pos z)).trans (ew_loss_lower hc z)

theorem softplus_contact (z : ℝ) : max z 0<GB2LayerCommon.softplus z := by
  apply max_lt
  · unfold GB2LayerCommon.softplus
    conv_lhs => rw [← log_exp z]
    exact log_lt_log (exp_pos _) (by linarith)
  · exact log_pos (by linarith [exp_pos z])

/-- A generic finite-sample contact obstruction: any positive transition
loss strictly larger than its positive-part argument rules out widths
with n A w ≤ 1. The comparison uses the candidate's own bulk rate. -/
theorem contact_loss {n : ℕ} (hn : 0<n) (y : Fin n → ℝ) (M v A b : ℝ)
    (hA : 0<A) (hb : 0<b) (hB : (n:ℝ)*A≤b)
    (hM : ∃ j,y j=M) (L : ℝ→ℝ)
    (hL : ∀ z,max z 0<L z) :
    (∑ i, (log A+A*(y i-v)-L (b*(y i-v)))) <
      ∑ i,(log A+A*(y i-M)) := by
  obtain ⟨j,hj⟩ := hM
  have hsum : max (b*(M-v)) 0 < ∑ i,L (b*(y i-v)) := by
    rw [← hj]
    exact (hL _).trans_le (Finset.single_le_sum (f:=fun i ↦ L (b*(y i-v))) (fun i _ ↦
      (le_max_right _ _).trans (hL _).le) (Finset.mem_univ j))
  have hbound : (n:ℝ)*A*(M-v)≤max (b*(M-v)) 0 := by
    by_cases hv : 0≤M-v
    · exact (mul_le_mul_of_nonneg_right hB hv).trans (le_max_left _ _)
    · exact (mul_nonpos_of_nonneg_of_nonpos (by positivity) (le_of_not_ge hv)).trans
        (le_max_right _ _)
  simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib,Finset.sum_const,
    Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum]
  nlinarith only [hsum,hbound]

/-- Every sufficiently thin finite exponentiated-Weibull fit loses
strictly to the upper sample-contact power trace, even with free scale. -/
theorem ew_thin_loses {n : ℕ} (hn : 0<n) (x : Fin n → ℝ)
    (hx : ∀ i,0<x i) {M b s c : ℝ}
    (hM : ∃ j,log (x j)=M) (hb : 0<b) (hs : 0<s) (hc : 0<c)
    (hThin : (n:ℝ)*c≤1) :
    UnivariateML.ShapeFacesExpWeibull.logLik x b s c <
      ∑ i,(log (b*c)-log (x i)+(b*c)*(log (x i)-M)) := by
  let y (i : Fin n) := log (x i)
  have hB : (n:ℝ)*(b*c)≤b := by nlinarith only [mul_le_mul_of_nonneg_left hThin hb.le]
  have H := contact_loss hn y M (log s) (b*c) b (mul_pos hb hc) hb hB hM
    (fun z ↦ exp z-(c-1)*ExpWeibullLayer.error (exp z)) (ew_loss_contact hc)
  rw [← ExpWeibull.sum_logDensity_eq x (b,s,c)]
  have he (i : Fin n) : ExpWeibull.logDensity (x i) (b,s,c)=
      (log (b*c)+(b*c)*(y i-log s)-(exp (b*(y i-log s))-
        (c-1)*ExpWeibullLayer.error (exp (b*(y i-log s)))))-log (x i) := by
    rw [ExpWeibullLayer.split hb hs hc (hx i),log_div (hx i).ne' hs.ne']
    dsimp [y]
    rw [mul_comm (log (x i)-log s) b]
    ring
  simp_rw [he]
  rw [Finset.sum_sub_distrib]
  have he' : (∑ i,(log (b*c)-log (x i)+(b*c)*(log (x i)-M))) =
      (∑ i,(log (b*c)+(b*c)*(y i-M)))-∑ i,log (x i) := by
    simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib]
    ring
  rw [he']
  exact sub_lt_sub_right H _

/-- The same contact obstruction in the inverse-Burr slice. -/
theorem invburr_thin_loses {n : ℕ} (hn : 0<n) (x : Fin n → ℝ)
    (hx : ∀ i,0<x i) {M k b s : ℝ} (hM : ∃ j,log (x j)=M)
    (hk : 0<k) (hb : 0<b) (hs : 0<s) (hThin : (n:ℝ)*k≤1) :
    UnivariateML.ShapeFacesInverseBurr.logLik x k b s <
      ∑ i,(log (k*b)-log (x i)+(k*b)*(log (x i)-M)) := by
  let y (i : Fin n) := log (x i)
  have hB : (n:ℝ)*(k*b)≤b := by nlinarith only [mul_le_mul_of_nonneg_right hThin hb.le]
  have hL (z : ℝ) : max z 0<(1+k)*GB2LayerCommon.softplus z := by
    exact (softplus_contact z).trans_le (le_mul_of_one_le_left
      ((le_max_right _ _).trans (softplus_contact z).le) (by linarith))
  have H := contact_loss hn y M (log s) (k*b) b (mul_pos hk hb) hb hB hM
    (fun z ↦ (1+k)*GB2LayerCommon.softplus z) hL
  unfold UnivariateML.ShapeFacesInverseBurr.logLik
  have he (i : Fin n) : UnivariateML.ShapeFacesInverseBurr.logDensity k b s (x i)=
      (log (k*b)+(k*b)*(y i-log s)-(1+k)*GB2LayerCommon.softplus (b*(y i-log s)))-log (x i) := by
    rw [GB2LayerCommon.invburr_split hk hb hs (hx i),log_div (hx i).ne' hs.ne']
    dsimp [y]
    ring
  simp_rw [he]
  rw [Finset.sum_sub_distrib]
  have he' : (∑ i,(log (k*b)-log (x i)+(k*b)*(log (x i)-M))) =
      (∑ i,(log (k*b)+(k*b)*(y i-M)))-∑ i,log (x i) := by
    simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib]
    ring
  rw [he']
  exact sub_lt_sub_right H _

/-- For free physical gamma there is also a deterministic deleted
width collar: a finite global maximum must have nk at least 5/4. -/
theorem gamma_width_lower {n : ℕ} (hn : 0<n) (y : Fin n → ℝ) {p : GenGamma.Parameter}
    (hp : p∈GenGamma.domain) (hQ : 0<p 2)
    {D : Set GenGamma.Parameter} (hpos : ∀ p∈GenGamma.domain,0<p 2 → p∈D)
    (hfit : IsMaxOn (fun p ↦ ∑ i,GenGamma.logDensity (y i) p) D p)
    (M : ℝ) (hM : ∀ i,y i≤M) (hcontact : ∃ j,y j=M)
    (hNorm : GammaPowerLayer.normalizer (1/(p 2)^2)≤(3/4)*(1/(p 2)^2)) :
    (5/4:ℝ)≤(n:ℝ)*(1/(p 2)^2) := by
  let k := 1/(p 2)^2
  let A := 1/(p 1*p 2)
  let b := A/k
  let R := GammaPowerLayer.layerSum y M b
  have hk : 0<k := one_div_pos.mpr (sq_pos_of_pos hQ)
  have hσ : 0<p 1 := hp
  have hA : 0<A := one_div_pos.mpr (mul_pos hσ hQ)
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hnk : 0<(n:ℝ)*k := mul_pos hnR hk
  have hR : 1≤R := by
    obtain ⟨j,hj⟩ := hcontact
    have H := Finset.single_le_sum (f:=fun i ↦ exp (b*(y i-M)))
      (fun i _ ↦ (exp_pos _).le) (Finset.mem_univ j)
    simpa [hj,GammaPowerLayer.layerSum,R] using H
  have hRpos : 0<R := zero_lt_one.trans_le hR
  have H := GenGammaFreePowerRate.profile_nonneg hn y hp hQ hpos hfit M hM
  change 0≤(n:ℝ)*GammaPowerLayer.normalizer k-(n:ℝ)*k*log (R/((n:ℝ)*k))-(n:ℝ)*k at H
  have hratio : log ((n:ℝ)*k/R)≥1/4 := by
    rw [log_div hnk.ne' hRpos.ne']
    have hh := mul_le_mul_of_nonneg_left hNorm hnR.le
    change (n:ℝ)*GammaPowerLayer.normalizer k≤(n:ℝ)*((3/4)*k) at hh
    rw [log_div hRpos.ne' hnk.ne'] at H
    by_contra! h
    have h' := mul_lt_mul_of_pos_left h hnk
    nlinarith only [hh,H,h']
  have hratio' : (5/4)*R≤(n:ℝ)*k := by
    have hh := log_le_sub_one_of_pos (div_pos hnk hRpos)
    exact (le_div_iff₀ hRpos).mp (by linarith)
  linarith


noncomputable def hazardLoss (t : ℝ) := t+1-exp t

theorem hazardLoss_decreasing {x y : ℝ} (hx : 0≤x) (hxy : x≤y) :
    hazardLoss y≤hazardLoss x := by
  have h := mul_le_mul_of_nonneg_left (add_one_le_exp (y-x)) (exp_pos x).le
  rw [mul_add,mul_one,← exp_add,show x+(y-x)=y by ring] at h
  unfold hazardLoss
  nlinarith only [h,mul_le_mul_of_nonneg_right (one_le_exp_iff.mpr hx) (sub_nonneg.mpr hxy)]

theorem hazardLoss_gap {x y : ℝ} (hxy : x≤y) :
    hazardLoss x-hazardLoss y≤(y-x)*(exp y-1) := by
  have h := mul_le_mul_of_nonneg_left (add_one_le_exp (x-y)) (exp_pos y).le
  rw [mul_add,mul_one,← exp_add,show y+(x-y)=x by ring] at h
  unfold hazardLoss
  nlinarith only [h]

/-- Uniform upper comparison of the candidate's smoothed hazard with
the sharp conditional Weibull at the sample minimum. -/
theorem hazard_contact_gap {b k : ℝ} (hb : 0<b) (hk : 0<k)
    {y M : ℝ} (hy : M≤y) (v : ℝ) :
    hazardLoss (k/b*GB2LayerCommon.softplus (b*(y-v))) - hazardLoss (k*(y-M)) ≤
      k*max (v-M) 0*(exp (k*(y-M))-1) := by
  let x := k*max (y-v) 0
  let t := k*(y-M)
  let H := k/b*GB2LayerCommon.softplus (b*(y-v))
  have hx : 0≤x := mul_nonneg hk.le (le_max_right _ _)
  have ht : 0≤t := mul_nonneg hk.le (sub_nonneg.mpr hy)
  have hxH : x≤H := by
    have h := softplus_contact (b*(y-v))
    have hs : max (b*(y-v)) 0=b*max (y-v) 0 := by
      rcases le_total 0 (y-v) with h'|h'
      · rw [max_eq_left h',max_eq_left (mul_nonneg hb.le h')]
      · rw [max_eq_right h',max_eq_right (mul_nonpos_of_nonneg_of_nonpos hb.le h'),mul_zero]
    rw [hs] at h
    have H' := mul_le_mul_of_nonneg_left h.le (div_pos hk hb).le
    rw [show k/b*(b*max (y-v) 0)=x by dsimp [x]; field_simp] at H'
    exact H'
  have hLoss := hazardLoss_decreasing hx hxH
  have hDelta : 0≤k*max (v-M) 0 := by positivity
  have hE : 0≤exp t-1 := sub_nonneg.mpr (one_le_exp_iff.mpr ht)
  change hazardLoss H-hazardLoss t≤k*max (v-M) 0*(exp t-1)
  rcases le_total t x with hl|hl
  · exact (sub_nonpos.mpr (hLoss.trans (hazardLoss_decreasing ht hl))).trans (mul_nonneg hDelta hE)
  · have hgap := hazardLoss_gap hl
    have hdx : t-x≤k*max (v-M) 0 := by
      dsimp [t,x]
      have he : y-M-max (y-v) 0≤max (v-M) 0 := by
        linarith [le_max_left (y-v) 0,le_max_left (v-M) 0]
      nlinarith only [mul_le_mul_of_nonneg_left he hk.le]
    linarith [mul_le_mul_of_nonneg_right hdx hE]

/-- A conditional-Weibull contact obstruction, now using the actual
hazard score rather than an exponential-distance surrogate. -/
theorem pgw_thin_loses {n : ℕ} (hn : 0<n) (x : Fin n → ℝ)
    (hx : ∀ i,0<x i) {M b s k : ℝ} (hM : ∀ i,M≤log (x i))
    (hcontact : ∃ j,log (x j)=M) (hb : 0<b) (hs : 0<s) (hk : 0<k)
    (hThin : k*(∑ i,(exp (k*(log (x i)-M))-1))≤b) :
    (∑ i,PGW.logDensity (x i) (b,s,k/b)) <
      ∑ i,(log k-log (x i)+hazardLoss (k*(log (x i)-M))) := by
  let v := log s
  let y (i : Fin n) := log (x i)
  let H (i : Fin n) := k/b*GB2LayerCommon.softplus (b*(y i-v))
  let P (i : Fin n) := GB2LayerCommon.softplus (b*(v-y i))
  have he (i : Fin n) : PGW.logDensity (x i) (b,s,k/b) =
      log k-log (x i)-P i+hazardLoss (H i) := by
    rw [PGWLayer.threshold_split hb hs hk (hx i),log_div (hx i).ne' hs.ne']
    unfold P H y v GB2LayerCommon.softplus hazardLoss
    rw [show -(b*(log (x i)-log s))=b*(log s-log (x i)) by ring]
    ring
  have hgap (i : Fin n) : hazardLoss (H i)-hazardLoss (k*(y i-M))≤
      k*max (v-M) 0*(exp (k*(y i-M))-1) :=
    hazard_contact_gap hb hk (hM i) v
  have hsum := Finset.sum_le_sum (fun i (_ : i∈Finset.univ) ↦ hgap i)
  rw [Finset.sum_sub_distrib,← Finset.mul_sum] at hsum
  have hsum' : (∑ i,hazardLoss (H i))-(∑ i,hazardLoss (k*(y i-M)))≤b*max (v-M) 0 := by
    have hh := mul_le_mul_of_nonneg_right hThin (le_max_right (v-M) 0)
    change k*(∑ i,(exp (k*(y i-M))-1))*max (v-M) 0≤b*max (v-M) 0 at hh
    nlinarith only [hsum,hh]
  obtain ⟨j,hj⟩ := hcontact
  have hpenalty : b*max (v-M) 0<∑ i,P i := by
    have h := softplus_contact (b*(v-M))
    have hmax : b*max (v-M) 0=max (b*(v-M)) 0 := by
      rcases le_total 0 (v-M) with h'|h'
      · rw [max_eq_left h',max_eq_left (mul_nonneg hb.le h')]
      · rw [max_eq_right h',max_eq_right (mul_nonpos_of_nonneg_of_nonpos hb.le h'),mul_zero]
    rw [← hmax] at h
    have heq : P j=GB2LayerCommon.softplus (b*(v-M)) := by unfold P y; rw [hj]
    rw [← heq] at h
    exact h.trans_le (Finset.single_le_sum (f:=P) (fun i _ ↦
      (le_max_right _ _).trans (softplus_contact _).le) (Finset.mem_univ j))
  simp_rw [he]
  simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib]
  change _ < (∑ i,log k)-(∑ i,log (x i)) + ∑ i,hazardLoss (k*(y i-M))
  linarith only [hsum',hpenalty]


/-- Exponentiated-Weibull competitors above the sample-contact sharp
trace force a bound on the exponentially weighted edge count. This
applies to any exponent, not merely a local expansion. -/
theorem ew_count_bound {n : ℕ} (hn : 0<n) (x : Fin n → ℝ)
    (hx : ∀ i,0<x i) {M b s c : ℝ} (hb : 0<b) (hs : 0<s) (hc : 0<c)
    (hwin : (∑ i,(log (b*c)-log (x i)+(b*c)*(log (x i)-M)))≤
      UnivariateML.ShapeFacesExpWeibull.logLik x b s c) :
    (∑ i,exp (b*(log (x i)-M)))≤(3/4)*(n:ℝ)*c := by
  let R := ∑ i,exp (b*(log (x i)-M))
  let z := b*(M-log s)
  let T := (n:ℝ)*c
  have hR : 0<R := Finset.sum_pos (fun i _ ↦ exp_pos _) ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hT : 0<T := mul_pos hnR hc
  rw [← ExpWeibull.sum_logDensity_eq x (b,s,c)] at hwin
  have hpoint (i : Fin n) : ExpWeibull.logDensity (x i) (b,s,c) <
      log (b*c)-log (x i)+(b*c)*(log (x i)-log s)-exp (b*(log (x i)-log s))/2 := by
    rw [ExpWeibullLayer.split hb hs hc (hx i),log_div (hx i).ne' hs.ne',
      mul_comm (log (x i)-log s) b]
    linarith [ew_loss_lower hc (b*(log (x i)-log s))]
  have hsum := Finset.sum_lt_sum
    (fun i (_ : i∈Finset.univ) ↦ (hpoint i).le) ⟨⟨0,hn⟩,Finset.mem_univ _,hpoint ⟨0,hn⟩⟩
  have hfact (i : Fin n) : exp (b*(log (x i)-log s))/2 =
      (exp z/2)*exp (b*(log (x i)-M)) := by
    rw [div_mul_eq_mul_div,← exp_add]
    congr 2
    dsimp [z]
    ring
  simp_rw [hfact] at hsum
  simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib,Finset.sum_const,
    Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum] at hsum hwin
  have H : exp z*R/2<T*z := by
    dsimp [R,T,z]
    nlinarith only [hsum,hwin]
  have hz : 0<z := by by_contra! h; nlinarith only [H,mul_pos (exp_pos z) hR,mul_nonpos_of_nonneg_of_nonpos hT.le h]
  have hE : exp 1*z≤exp z := by
    have h := mul_le_mul_of_nonneg_left (add_one_le_exp (z-1)) (exp_pos 1).le
    rw [mul_add,mul_one,← exp_add,show 1+(z-1)=z by ring] at h
    linarith
  have hTR : exp 1*R/2<T := by
    apply lt_of_mul_lt_mul_right ?_ hz.le
    nlinarith only [H,mul_le_mul_of_nonneg_right hE hR.le]
  have hEuler : (8/3:ℝ)<exp 1 := (by norm_num : (8/3:ℝ)<2.7182818283).trans exp_one_gt_d9
  dsimp [T] at hTR
  nlinarith only [hTR,mul_lt_mul_of_pos_right hEuler hR]


/-- Uniform upper width tail over the exponentiated-Weibull collar.
This is a bound on all competitors in that collar, not a conditional
distribution obtained by restricting a random fitted parameter. -/
theorem ew_collar_width_tail {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {a L : ℝ} (ha : 0<a) (hL : 0<L)
    (s : IIDSample P (expMeasure a)) {n : ℕ} (hn : 0<n) :
    P {ω | ∃ b c σ M : ℝ, 0<b ∧ 0<c ∧ 0<σ ∧ M≤0 ∧
      L/(n:ℝ)≤b⁻¹ ∧ a*b⁻¹≤1/20 ∧ b*c≤11*a/10 ∧
      (∑ i : Fin n, (log (b*c)+s.obs i ω+(b*c)*(-s.obs i ω-M)))≤
      UnivariateML.ShapeFacesExpWeibull.logLik (fun i : Fin n ↦ exp (-s.obs i ω)) b σ c} ≤
      ENNReal.ofReal (8400/(a*L)) := by
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  apply (measure_mono ?_).trans (PowerLayerWidthBounds.uniform_lower_failure ha hL s hn)
  intro ω hω
  obtain ⟨b,c,σ,M,hb,hc,hσ,hM,hsize,hsmall,hRate,hwin⟩ := hω
  let x : Fin n → ℝ := fun i ↦ exp (-s.obs i ω)
  have hx (i : Fin n) : 0<x i := exp_pos _
  have H := ew_count_bound hn x hx (M:=M) hb hσ hc
    (by simpa only [x,log_exp,sub_neg_eq_add] using hwin)
  refine ⟨b⁻¹,hsize,hsmall,?_⟩
  have hsum : PowerLayerWidthBounds.layerSum s n b⁻¹ ω≤
      ∑ i,exp (b*(log (x i)-M)) := by
    unfold PowerLayerWidthBounds.layerSum
    rw [← Fin.sum_univ_eq_sum_range]
    apply Finset.sum_le_sum
    intro i _
    unfold PowerLayerWidthBounds.mark
    apply exp_le_exp.mpr
    simp only [x,log_exp,div_inv_eq_mul]
    nlinarith only [mul_nonneg hb.le (neg_nonneg.mpr hM)]
  have hc' : c≤11*a/10*b⁻¹ := by
    rw [← div_eq_mul_inv]
    apply (le_div_iff₀ hb).mpr
    linarith only [hRate]
  have hpos := mul_pos (mul_pos hnR ha) (inv_pos.mpr hb)
  nlinarith only [hsum,H,mul_le_mul_of_nonneg_left hc' (show 0≤(3/4)*(n:ℝ) by positivity),hpos]

end Asymptotics.PowerLayerContactClearance
