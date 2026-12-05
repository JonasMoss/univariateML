module
public import Asymptotics.Families.BhattHeldNormalWidth
import all Asymptotics.Families.BhattHeldNormalWidth
import all Asymptotics.Families.BhattNormalLogTaylor

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal NNReal
namespace Asymptotics.BhattHeldScaleNormalJoint
open Asymptotics.Bhatt (Param fitLog fitDomain law)
open Asymptotics.BhattHeldNormalWidth (S C E W proj trial Q envelope)
open Asymptotics.BhattNormalContrast (normal_ratio_integral normal_member widthSqScore)
open Asymptotics.BhattNormalLogTaylor (H quartic B B_pos B_ge_one log_taylor_bound)

local notation "ν" => law (0,0,1)

noncomputable def ℓ (x : ℝ) (p : ℝ×ℝ) := fitLog x (p.1,p.2,1)
def D : Set (ℝ×ℝ) := Ici 0 ×ˢ univ

theorem joint_contrast_eq {a : ℝ} (ha : 0≤a) (m x : ℝ) :
    ℓ x (a,m)-ℓ x (0,0)=m*x-m^2/2+H (x-m) a := by
  have hstd := Asymptotics.BhattHeldNormalWidth.standardize_log (m:=m) (s:=1) one_pos ha x
  simp only [div_one,log_one,sub_zero] at hstd
  have hwidth := Asymptotics.BhattHeldNormalWidth.contrast_eq ha (x-m)
  unfold ℓ Asymptotics.BhattHeldNormalWidth.ℓ at *
  rw [hstd]
  have he : fitLog (x-m) (0,0,1)-fitLog x (0,0,1)=m*x-m^2/2 := by
    unfold fitLog
    rw [normal_member,normal_member]
    simp only [sub_zero,div_one,UnivariateML.SkewLSGaussian.phi_formula]
    rw [log_mul (by positivity) (exp_pos _).ne',log_mul (by positivity) (exp_pos _).ne',
      log_exp,log_exp]
    ring
  linarith

theorem width_score_shift (x m : ℝ) :
    widthSqScore (x-m)=widthSqScore x-m*x/3+m^2/6 := by
  unfold widthSqScore
  ring

theorem shifted_B {x m : ℝ} (hm : |m|≤1) :
    B (x-m)≤2*B x := by
  unfold B
  have h := abs_sub x m
  linarith [abs_nonneg x]

theorem shifted_envelope {x m : ℝ} (hm : |m|≤1) :
    envelope (x-m)≤32*envelope x := by
  unfold envelope
  have hh := pow_le_pow_left₀ (B_pos _).le (shifted_B (x:=x) hm) 5
  rw [mul_pow] at hh
  norm_num at hh
  linarith

theorem shifted_quartic {x m : ℝ} (hm : |m|≤1) :
    |quartic (x-m)-quartic x|≤|m| *envelope x := by
  have hb : 0<B x := B_pos _
  have hb1 : 1≤B x := B_ge_one _
  have hx : |x|≤B x := by unfold B;linarith
  have hy : |x-m|≤B x := by unfold B;linarith [abs_sub x m]
  have h2 : |(x-m)^2-x^2|≤|m| *(2*B x) := by
    rw [show (x-m)^2-x^2=(-m)*((x-m)+x) by ring,abs_mul,abs_neg]
    apply mul_le_mul_of_nonneg_left _ (abs_nonneg _)
    exact (abs_add_le _ _).trans (by linarith)
  have h4 : |(x-m)^4-x^4|≤|m| *(4*(B x)^3) := by
    rw [show (x-m)^4-x^4=(((x-m)^2-x^2)*((x-m)^2+x^2)) by ring,abs_mul]
    have hsum : |(x-m)^2+x^2|≤2*(B x)^2 := by
      rw [abs_of_nonneg (by positivity)]
      have h := pow_le_pow_left₀ (abs_nonneg _) hx 2
      have h' := pow_le_pow_left₀ (abs_nonneg _) hy 2
      rw [sq_abs] at h h'
      linarith
    calc
      _ ≤ (|m| *(2*B x))*(2*(B x)^2) := mul_le_mul h2 hsum (abs_nonneg _) (by positivity)
      _ = _ := by ring
  rw [Asymptotics.BhattHeldNormalWidth.quartic_eq,Asymptotics.BhattHeldNormalWidth.quartic_eq]
  have he : ((-(x-m)^4-4*(x-m)^2+2)/180)-(-x^4-4*x^2+2)/180=
      (-((x-m)^4-x^4)-4*((x-m)^2-x^2))/180 := by ring
  rw [he,abs_div,abs_of_nonneg (by norm_num : (0:ℝ)≤180)]
  have hsum := abs_sub (-((x-m)^4-x^4)) (4*((x-m)^2-x^2))
  rw [abs_neg,abs_mul,abs_of_nonneg (by norm_num : (0:ℝ)≤4)] at hsum
  apply (div_le_iff₀ (by norm_num : (0:ℝ)<180)).mpr
  have h31 := pow_le_pow_right₀ hb1 (show 3≤5 by decide)
  have h11 := pow_le_pow_right₀ hb1 (show 1≤5 by decide)
  rw [pow_one] at h11
  have h31' := mul_le_mul_of_nonneg_left h31 (abs_nonneg m)
  have h11' := mul_le_mul_of_nonneg_left h11 (abs_nonneg m)
  unfold envelope
  nlinarith only [hsum,h2,h4,h31',h11',mul_nonneg (abs_nonneg m) (pow_nonneg hb.le 5)]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def LS (s : IIDSample P ν) := normalizedScore s id
noncomputable def U (n : ℕ) (m : ℝ) := sqrt (n:ℝ)*m
noncomputable def contrast (s : IIDSample P ν) (n : ℕ) (w : Ω) (p : ℝ×ℝ) :=
  sampleLogLikelihood s ℓ n w p-sampleLogLikelihood s ℓ n w (0,0)

theorem joint_consistent (s : IIDSample P ν) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability s ℓ D m) : Consistent P m.estimate (0,0) := by
  let f : ℝ×ℝ→Param := fun p ↦ (p.1,p.2,1)
  have hf : Isometry f := Isometry.of_dist_eq fun a b ↦ by simp [f,Prod.dist_eq]
  have htruth : f (0,0)∈fitDomain := ⟨le_rfl,one_pos⟩
  have hdomain : f ⁻¹' fitDomain=D := by ext p; simp [f,fitDomain,D]
  refine Held.consistent_of_excludes (L:=fitLog) s hf htruth (K:=fitDomain) ?_ ?_ m ?_
  · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
    intro n w hw q hq
    exact False.elim (hq.2 hq.1)
  · intro ε hε
    exact Asymptotics.Bhatt.full_domain_excludes htruth s hε
  · rw [hdomain]
    exact hm

/-- Deterministic joint likelihood expansion; the mixed terms are
kept explicitly to avoid assuming independent location and width
estimation. -/
theorem joint_criterion_bound (s : IIDSample P ν) {n : ℕ} (hn : 0<n) (w : Ω)
    {a m : ℝ} (ha : a∈Icc (0:ℝ) 1) (hm : |m|≤1) :
    |contrast s n w (a,m)-
      (U n m*LS s n w-(U n m)^2/2+
       W n a*S s n w+(W n a)^2*C s n w -
       a^2*U n m*LS s n w/3+a^2*(U n m)^2/6)| ≤
      (32*a+|m|)*(W n a)^2*E s n w := by
  have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hs := sqrt_pos.mpr hn0
  have hsq := sq_sqrt hn0.le
  have he : contrast s n w (a,m)=∑ i∈Finset.range n,
      (m*s.obs i w-m^2/2+H (s.obs i w-m) a) := by
    unfold contrast sampleLogLikelihood
    rw [←Finset.sum_sub_distrib]
    apply Finset.sum_congr rfl
    intro i hi
    exact joint_contrast_eq ha.1 m _
  rw [he]
  unfold U W LS S C E normalizedScore empiricalMean
  simp only [smul_eq_mul,mul_pow,id_eq]
  rw [hsq]
  have h1 : sqrt (n:ℝ)*m*((sqrt (n:ℝ))⁻¹*∑ i∈Finset.range n,s.obs i w)=m*∑ i∈Finset.range n,s.obs i w := by
    field_simp [hs.ne']
  have h2 : sqrt (n:ℝ)*a^2*((sqrt (n:ℝ))⁻¹*∑ i∈Finset.range n,widthSqScore (s.obs i w))=
      a^2*∑ i∈Finset.range n,widthSqScore (s.obs i w) := by field_simp [hs.ne']
  have h3 : a^2*(sqrt (n:ℝ)*m)*((sqrt (n:ℝ))⁻¹*∑ i∈Finset.range n,s.obs i w)/3=
      (a^2*m/3)*∑ i∈Finset.range n,s.obs i w := by field_simp [hs.ne']
  have h4 : (n:ℝ)*(a^2)^2*((n:ℝ)⁻¹*∑ i∈Finset.range n,quartic (s.obs i w))=
        a^4*∑ i∈Finset.range n,quartic (s.obs i w) := by field_simp [hn0.ne'] <;> ring
  have h5 : (32*a+|m|)*((n:ℝ)*(a^2)^2)*((n:ℝ)⁻¹*∑ i∈Finset.range n,envelope (s.obs i w))=
        ((32*a+|m|)*a^4)*∑ i∈Finset.range n,envelope (s.obs i w) := by field_simp [hn0.ne'] <;> ring
  rw [h1,h2,h3,h4,h5]
  have hsum : (m*∑ i∈Finset.range n,s.obs i w-(n:ℝ)*m^2/2+
        a^2*∑ i∈Finset.range n,widthSqScore (s.obs i w)+a^4*∑ i∈Finset.range n,quartic (s.obs i w)-
        (a^2*m/3)*∑ i∈Finset.range n,s.obs i w+a^2*((n:ℝ)*m^2)/6)=
      ∑ i∈Finset.range n,(m*s.obs i w-m^2/2+a^2*widthSqScore (s.obs i w-m)+a^4*quartic (s.obs i w)) := by
    simp_rw [width_score_shift,Finset.sum_add_distrib,Finset.sum_sub_distrib]
    simp_rw [Finset.mul_sum]
    simp [Finset.sum_add_distrib,Finset.sum_sub_distrib,Finset.sum_const,nsmul_eq_mul,Finset.card_range,Finset.sum_div,←Finset.mul_sum]
    ring_nf
    simp_rw [←Finset.sum_mul,←Finset.mul_sum]
    ring
  rw [hsum,←Finset.sum_sub_distrib,Finset.mul_sum]
  refine (Finset.abs_sum_le_sum_abs _ _).trans (Finset.sum_le_sum fun i _ ↦ ?_)
  let x := s.obs i w
  have h := log_taylor_bound (z:=x-m) ha
  have hQ := shifted_quartic (x:=x) hm
  have hE := shifted_envelope (x:=x) hm
  have heq : m*x-m^2/2+H (x-m) a-
      (m*x-m^2/2+a^2*widthSqScore (x-m)+a^4*quartic x)=
    (H (x-m) a-a^2*widthSqScore (x-m)-a^4*quartic (x-m))+
      a^4*(quartic (x-m)-quartic x) := by ring
  change |m*x-m^2/2+H (x-m) a-
      (m*x-m^2/2+a^2*widthSqScore (x-m)+a^4*quartic x)|≤_
  rw [heq]
  refine (abs_add_le _ _).trans ?_
  rw [abs_mul,abs_of_nonneg (by positivity : 0≤a^4)]
  have ha0 := ha.1
  have hE' := mul_le_mul_of_nonneg_right hE (show 0≤a^5 by positivity)
  have hQ' := mul_le_mul_of_nonneg_left hQ (show 0≤a^4 by positivity)
  change |H (x-m) a-a^2*widthSqScore (x-m)-a^4*quartic (x-m)|≤envelope (x-m)*a^5 at h
  change _≤(32*a+|m|)*a^4*envelope x
  nlinarith only [h,hE',hQ']

noncomputable def jointQ (l s u v : ℝ) := u*l-u^2/2+Q s v

theorem joint_gap (l s u v : ℝ) (hv : 0≤v) :
    ((u-l)^2+(v-proj s)^2)/36≤jointQ l s l (proj s)-jointQ l s u v := by
  have h := Asymptotics.BhattHeldNormalWidth.projection_gap s v hv
  unfold jointQ
  nlinarith [sq_nonneg (u-l)]

theorem E_nonneg (s : IIDSample P ν) (n : ℕ) (w : Ω) : 0≤E s n w := by
  unfold E empiricalMean
  apply smul_nonneg (inv_nonneg.mpr (Nat.cast_nonneg _))
  apply Finset.sum_nonneg
  intro i hi
  unfold envelope
  have := B_pos (s.obs i w)
  positivity

theorem joint_approx_bound (s : IIDSample P ν) {n : ℕ} (hn : 0<n) (w : Ω)
    {a m δ K M : ℝ} (hδ : 0≤δ) (hδ1 : δ≤1) (hK : 0≤K) (hM : 0≤M)
    (ha : a∈Icc (0:ℝ) δ) (hm : |m|≤δ)
    (hLS : |LS s n w|≤K) (hC : |C s n w+1/36|≤δ) (hE : E s n w≤M)
    (hnδ : K≤sqrt (n:ℝ)*δ) :
    |contrast s n w (a,m)-jointQ (LS s n w) (S s n w) (U n m) (W n a)|≤
      δ*(3+33*M)*((U n m)^2+(W n a)^2) := by
  let u := U n m
  let v := W n a
  let l := LS s n w
  let g := S s n w
  have hv : 0≤v := by dsimp [v,W]; positivity
  have hs := sqrt_pos.mpr (Nat.cast_pos.mpr hn : 0<(n:ℝ))
  have h := joint_criterion_bound s hn w ⟨ha.1,ha.2.trans hδ1⟩ (hm.trans hδ1)
  change |contrast s n w (a,m)-(u*l-u^2/2+v*g+v^2*C s n w-a^2*u*l/3+a^2*u^2/6)|≤
    (32*a+|m|)*v^2*E s n w at h
  have hcoef : (32*a+|m|)*E s n w≤33*δ*M := by
    have h1 : 32*a+|m|≤33*δ := by linarith [ha.2]
    have h2 : 0≤32*a+|m| := by have := ha.1; positivity
    have hh := mul_le_mul h1 hE (E_nonneg s n w) (by positivity : 0≤33*δ)
    exact hh
  have h0 := mul_le_mul_of_nonneg_right hcoef (sq_nonneg v)
  have hErr : |contrast s n w (a,m)-(u*l-u^2/2+v*g+v^2*C s n w-a^2*u*l/3+a^2*u^2/6)|≤
      33*δ*M*v^2 := h.trans (by nlinarith only [h0])
  have hC' : |v^2*(C s n w+1/36)|≤δ*v^2 := by
    rw [abs_mul,abs_of_nonneg (sq_nonneg _)]
    exact (mul_le_mul_of_nonneg_left hC (sq_nonneg _)).trans_eq (by ring)
  have hmix : |a^2*u*l/3|≤δ*(u^2+v^2) := by
    have haW : a^2=v/sqrt (n:ℝ) := by dsimp [v,W]; field_simp
    rw [haW,abs_div,abs_mul,abs_mul,abs_div,abs_of_nonneg hv,abs_of_pos hs,abs_of_nonneg (by norm_num : (0:ℝ)≤3)]
    have hkn : K/sqrt (n:ℝ)≤δ := (div_le_iff₀ hs).mpr (by nlinarith)
    have hL : |l|/sqrt (n:ℝ)≤δ := (div_le_div_of_nonneg_right hLS hs.le).trans hkn
    have hG := mul_le_mul_of_nonneg_left hL (mul_nonneg hv (abs_nonneg u))
    have huu : v*|u|≤(u^2+v^2)/2 := by nlinarith [sq_nonneg (|u|-v),sq_abs u]
    have hvu := mul_le_mul_of_nonneg_left huu hδ
    have he : (v/sqrt (n:ℝ)*|u| *|l|)/3=v*|u| *(|l|/sqrt (n:ℝ))/3 := by ring
    rw [he]
    linarith [sq_nonneg u,sq_nonneg v,mul_nonneg hδ (add_nonneg (sq_nonneg u) (sq_nonneg v))]
  have had : a^2≤δ := by nlinarith [ha.1,ha.2, mul_nonneg ha.1 (sub_nonneg.mpr (ha.2.trans hδ1))]
  have hlast : |a^2*u^2/6|≤δ*u^2 := by
    rw [abs_of_nonneg (by positivity)]
    have hh := mul_le_mul_of_nonneg_right had (sq_nonneg u)
    nlinarith [mul_nonneg hδ (sq_nonneg u)]
  have hb1 := abs_le.mp hErr
  have hb2 := abs_le.mp hC'
  have hb3 := abs_le.mp hmix
  have hb4 := abs_le.mp hlast
  change |contrast s n w (a,m)-jointQ l g u v|≤_
  unfold jointQ Q
  apply abs_le.mpr
  constructor <;> nlinarith only [hb1.1,hb1.2,hb2.1,hb2.2,hb3.1,hb3.2,hb4.1,hb4.2,
    mul_nonneg hδ (sq_nonneg u),mul_nonneg hδ (sq_nonneg v),
    mul_nonneg (mul_nonneg hδ hM) (sq_nonneg u)]

set_option maxHeartbeats 600000 in
theorem joint_fit_gap_bound (s : IIDSample P ν) {n : ℕ} (hn : 0<n) (w : Ω)
    {a m δ K M : ℝ} (hδ : 0≤δ) (hδ1 : δ≤1) (hK : 0≤K) (hM : 0≤M)
    (ha : a∈Icc (0:ℝ) δ) (hm : |m|≤δ)
    (hLS : |LS s n w|≤K) (hS : |S s n w|≤K)
    (hC : |C s n w+1/36|≤δ) (hE : E s n w≤M)
    (hnδ : K≤sqrt (n:ℝ)*δ) (hnδ2 : 18*K≤sqrt (n:ℝ)*δ^2)
    (hsmall : δ*(3+33*M)≤1/72)
    (hmax : IsMaxOn (sampleLogLikelihood s ℓ n w) D (a,m)) :
    (U n m-LS s n w)^2+(W n a-proj (S s n w))^2≤
      36*(δ*(3+33*M))*(2*(144*K)^2+K^2+(18*K)^2) := by
  let u := U n m
  let v := W n a
  let l := LS s n w
  let g := S s n w
  let p := proj g
  let d := δ*(3+33*M)
  let b := trial n g
  let t := l/sqrt (n:ℝ)
  have hsq : 0≤u^2+v^2 := by positivity
  have hv : 0≤v := by dsimp [v,W]; positivity
  have hp : 0≤p := le_max_left _ _
  have hpd : p≤18*K := Asymptotics.BhattHeldNormalWidth.proj_bound hS hK
  have hs := sqrt_pos.mpr (Nat.cast_pos.mpr hn : 0<(n:ℝ))
  have hb : b∈Icc (0:ℝ) δ := ⟨sqrt_nonneg _,
    Asymptotics.BhattHeldNormalWidth.trial_small hn hS hK hδ hnδ2⟩
  have ht : |t|≤δ := by
    dsimp [t]
    rw [abs_div,abs_of_pos hs]
    exact (div_le_iff₀ hs).mpr (hLS.trans (by nlinarith))
  have hbW : W n b=p := Asymptotics.BhattHeldNormalWidth.trial_W hn g
  have htU : U n t=l := by dsimp [U,t]; field_simp
  have haB := abs_le.mp (joint_approx_bound s hn w hδ hδ1 hK hM ha hm hLS hC hE hnδ)
  have hbB := abs_le.mp (joint_approx_bound s hn w hδ hδ1 hK hM hb ht hLS hC hE hnδ)
  rw [hbW,htU] at hbB
  change -(d*(u^2+v^2))≤contrast s n w (a,m)-jointQ l g u v ∧ contrast s n w (a,m)-jointQ l g u v≤d*(u^2+v^2) at haB
  have hzero : (0,0)∈D := ⟨le_rfl,mem_univ _⟩
  have hbt : (b,t)∈D := ⟨hb.1,mem_univ _⟩
  have hnon : 0≤contrast s n w (a,m) := sub_nonneg.mpr (hmax hzero)
  have hcomp : contrast s n w (b,t)≤contrast s n w (a,m) :=
    sub_le_sub_right (hmax hbt) _
  have hR : u^2+v^2≤72*K*(|u|+v) := by
    have hlin1 : u*l≤K*|u| := by
      calc
        _ ≤ |u*l| := le_abs_self _
        _ = |u| *|l| := abs_mul _ _
        _ ≤ K*|u| := by rw [mul_comm K]; exact mul_le_mul_of_nonneg_left hLS (abs_nonneg _)
    have hlin2 : v*g≤K*v := by
      exact (mul_le_mul_of_nonneg_left ((le_abs_self _).trans hS) hv).trans_eq (by ring)
    have hh := mul_le_mul_of_nonneg_right hsmall hsq
    unfold jointQ Q at haB
    nlinarith only [haB.2,hnon,hlin1,hlin2,hh,sq_nonneg u]
  let R := max |u| v
  have hR0 : 0≤R := (abs_nonneg _).trans (le_max_left _ _)
  have hRu : |u|≤R := le_max_left _ _
  have hRv : v≤R := le_max_right _ _
  have hRsq : R^2≤u^2+v^2 := by
    rcases le_total |u| v with h|h
    · dsimp [R]; rw [max_eq_right h]; nlinarith [sq_nonneg u]
    · dsimp [R]; rw [max_eq_left h,sq_abs]; nlinarith [sq_nonneg v]
  have hRB : R≤144*K := by
    by_cases hz : R=0
    · rw [hz]; positivity
    · have hh : 0<R := lt_of_le_of_ne hR0 (Ne.symm hz)
      have hsum := mul_le_mul_of_nonneg_left (add_le_add hRu hRv) (show 0≤72*K by positivity)
      have he := (hRsq.trans hR).trans hsum
      apply (le_of_mul_le_mul_right _ hh)
      nlinarith
  have huB := pow_le_pow_left₀ (abs_nonneg u) (hRu.trans hRB) 2
  rw [sq_abs] at huB
  have hvB := pow_le_pow_left₀ hv (hRv.trans hRB) 2
  have hpB := pow_le_pow_left₀ hp hpd 2
  have hlB := pow_le_pow_left₀ (abs_nonneg l) hLS 2
  rw [sq_abs] at hlB
  have hgap := joint_gap l g u v hv
  have hgap' : jointQ l g l p-jointQ l g u v≤d*(u^2+v^2+l^2+p^2) := by
    change -(d*(l^2+p^2))≤contrast s n w (b,t)-jointQ l g l p ∧ contrast s n w (b,t)-jointQ l g l p≤d*(l^2+p^2) at hbB
    nlinarith only [haB.2,hbB.1,hcomp]
  have hD : 0≤d := by dsimp [d]; positivity
  have hbnd := mul_le_mul_of_nonneg_left
    (show u^2+v^2+l^2+p^2≤2*(144*K)^2+K^2+(18*K)^2 by linarith) hD
  have ht := (hgap.trans hgap').trans hbnd
  nlinarith

local notation "V" => EuclideanSpace ℝ (Fin 3)
noncomputable def scoreMap (z : V) : ℝ×ℝ := (z 0,z 1/6)

theorem scoreMap_continuous : Continuous scoreMap := by
  exact (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0).prodMk
    ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).div_const _)

theorem joint_score_clt (s : IIDSample P ν) :
    TendstoInDistribution (fun n w ↦ (LS s n w,S s n w))
      atTop scoreMap (fun _ ↦ P) (multivariateGaussian (0:V) Face.StudentT.informationMatrix) := by
  let sample : IIDSample P (gaussianReal 0 1) :=
    ⟨s.obs,s.independent,fun i ↦ by rw [←Asymptotics.BhattNormalContrast.standard_normal_law]; exact s.law i⟩
  have h := (Face.StudentT.normalizedScore_clt sample).continuous_comp scoreMap_continuous
  apply h.congr _ (ae_of_all _ fun _ ↦ rfl)
  intro n
  exact ae_of_all _ fun w ↦ by
    apply Prod.ext
    · simp [scoreMap,LS,normalizedScore,PiLp.smul_apply,Face.StudentT.score,sample]
    · simp [scoreMap,S,normalizedScore,PiLp.smul_apply,Face.StudentT.score,widthSqScore,sample,smul_eq_mul]
      ring_nf
      simp_rw [Finset.sum_add_distrib,←Finset.sum_mul,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
      ring

noncomputable def jointOracle (z : ℝ×ℝ) : ℝ×ℝ := (z.1,proj z.2)

theorem jointOracle_continuous : Continuous jointOracle :=
  continuous_fst.prodMk ((show Continuous proj by unfold proj;fun_prop).comp continuous_snd)

set_option maxHeartbeats 600000 in
theorem joint_linearization (s : IIDSample P ν) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability s ℓ D m) :
    TendstoInMeasure P (fun n w ↦
      (U n (m.estimate n w).2,W n (m.estimate n w).1)-jointOracle (LS s n w,S s n w))
      atTop (fun _ ↦ 0) := by
  have hc := joint_consistent s m hm
  obtain ⟨hC,hE⟩ := Asymptotics.BhattHeldNormalWidth.empirical_limits s
  have hS := boundedInProbability_of_limit (joint_score_clt s)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  apply tendsto_order.2
  constructor
  · intro b hb; exact Eventually.of_forall fun n ↦ hb.trans_le bot_le
  · intro η hη
    have hη5 : 0<η/5 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
    obtain ⟨K0,hK0,hKt⟩ := hS (η/5) hη5
    let K := K0+1
    have hK : 0<K := by dsimp [K];linarith
    let μ := ∫ x,envelope x ∂ν
    let M := |μ|+1
    have hM : 0<M := by dsimp [M]; positivity
    let J := 2*(144*K)^2+K^2+(18*K)^2
    have hJ : 0<J := by dsimp [J]; positivity
    let δ := min (1/2) (min (1/(144*(3+33*M))) (ε^2/(72*(3+33*M)*J)))
    have hδ : 0<δ := by dsimp [δ]; positivity
    have hδ1 : δ≤1 := (min_le_left _ _).trans (by norm_num)
    have hsmall : δ*(3+33*M)≤1/72 := by
      have h := (min_le_right (1/2:ℝ) _).trans (min_le_left (1/(144*(3+33*M))) (ε^2/(72*(3+33*M)*J)))
      have hh := (le_div_iff₀ (show 0<144*(3+33*M) by positivity)).mp h
      change δ*(144*(3+33*M))≤1 at hh
      nlinarith
    have herr : 36*(δ*(3+33*M))*J<ε^2 := by
      have h := (min_le_right (1/2:ℝ) _).trans (min_le_right (1/(144*(3+33*M))) (ε^2/(72*(3+33*M)*J)))
      have hh := (le_div_iff₀ (show 0<72*(3+33*M)*J by positivity)).mp h
      change δ*(72*(3+33*M)*J)≤ε^2 at hh
      nlinarith [sq_pos_of_pos hε]
    have hlarge : ∀ᶠ n : ℕ in atTop,18*K≤sqrt (n:ℝ)*δ^2 := by
      exact ((Real.tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))).atTop_mul_const
        (sq_pos_of_pos hδ)).eventually (eventually_ge_atTop (18*K))
    filter_upwards [hKt,(tendstoInMeasure_iff_norm.mp hC δ hδ).eventually (Iio_mem_nhds hη5),
      (tendstoInMeasure_iff_norm.mp hE 1 one_pos).eventually (Iio_mem_nhds hη5),
      (tendstoInMeasure_iff_norm.mp hc δ hδ).eventually (Iio_mem_nhds hη5),
      hm.eventually (Iio_mem_nhds hη5),hlarge,eventually_gt_atTop (0:ℕ)] with n h1 h2 h3 h4 h5 hnδ hn
    have hnδ1 : K≤sqrt (n:ℝ)*δ := by
      have h := mul_le_mul_of_nonneg_left (show δ^2≤δ by nlinarith [mul_nonneg hδ.le (sub_nonneg.mpr hδ1)]) (sqrt_nonneg (n:ℝ))
      linarith
    let A := {w | K0<‖(LS s n w,S s n w)‖}
    let Bc := {w | δ≤‖C s n w-(-1/36:ℝ)‖}
    let Be := {w | 1≤‖E s n w-μ‖}
    let Ba := {w | δ≤‖m.estimate n w-((0,0):ℝ×ℝ)‖}
    let Bm := {w | ¬(m.estimate n w∈D ∧ IsMaxOn (sampleLogLikelihood s ℓ n w) D (m.estimate n w))}
    have hsub : {w | ε≤‖(U n (m.estimate n w).2,W n (m.estimate n w).1)-
          jointOracle (LS s n w,S s n w)-(0:ℝ×ℝ)‖}⊆
        A∪Bc∪Be∪Ba∪Bm := by
      intro w hw
      by_contra hbad
      simp only [mem_union,not_or] at hbad
      have hs : ‖(LS s n w,S s n w)‖≤K := (le_of_not_gt hbad.1.1.1.1).trans (by dsimp [K];linarith)
      have hs1 : |LS s n w|≤K := (le_max_left _ _).trans (by simpa [Prod.norm_def,Real.norm_eq_abs] using hs)
      have hs2 : |S s n w|≤K := (le_max_right _ _).trans (by simpa [Prod.norm_def,Real.norm_eq_abs] using hs)
      have hcv : |C s n w+1/36|≤δ := by
        have ht : ‖C s n w-(-1/36:ℝ)‖<δ := lt_of_not_ge hbad.1.1.1.2
        rw [Real.norm_eq_abs,show C s n w-(-1/36:ℝ)=C s n w+1/36 by ring] at ht
        exact ht.le
      have hev : E s n w≤M := by
        have ht : ‖E s n w-μ‖<1 := lt_of_not_ge hbad.1.1.2
        rw [Real.norm_eq_abs] at ht
        dsimp [M]
        linarith [(abs_lt.mp ht).2,le_abs_self μ]
      have hfit := not_not.mp hbad.2
      have hav : (m.estimate n w).1∈Icc (0:ℝ) δ := by
        have ht : ‖m.estimate n w-((0,0):ℝ×ℝ)‖<δ := lt_of_not_ge hbad.1.2
        rw [show ((0,0):ℝ×ℝ)=0 from rfl,sub_zero,Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs] at ht
        have hp : 0≤(m.estimate n w).1 := hfit.1.1
        exact ⟨hp,by rw [←abs_of_nonneg hp];exact (le_max_left _ _).trans ht.le⟩
      have hmv : |(m.estimate n w).2|≤δ := by
        have ht : ‖m.estimate n w-((0,0):ℝ×ℝ)‖<δ := lt_of_not_ge hbad.1.2
        rw [show ((0,0):ℝ×ℝ)=0 from rfl,sub_zero,Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs] at ht
        exact (le_max_right _ _).trans ht.le
      have ht := joint_fit_gap_bound s hn w hδ.le hδ1 hK.le hM.le hav hmv hs1 hs2 hcv hev hnδ1 hnδ hsmall hfit.2
      change ε≤‖(U n (m.estimate n w).2,W n (m.estimate n w).1)-
        jointOracle (LS s n w,S s n w)-(0:ℝ×ℝ)‖ at hw
      rw [sub_zero,Prod.norm_def,Prod.fst_sub,Prod.snd_sub,Real.norm_eq_abs,Real.norm_eq_abs] at hw
      unfold jointOracle at hw
      have hsq := pow_le_pow_left₀ hε.le hw 2
      have hsum : ε^2≤(U n (m.estimate n w).2-LS s n w)^2+(W n (m.estimate n w).1-proj (S s n w))^2 := by
        rcases le_total |U n (m.estimate n w).2-LS s n w| |W n (m.estimate n w).1-proj (S s n w)| with h|h
        · rw [max_eq_right h,sq_abs] at hsq
          nlinarith only [hsq,sq_nonneg (U n (m.estimate n w).2-LS s n w)]
        · rw [max_eq_left h,sq_abs] at hsq
          nlinarith only [hsq,sq_nonneg (W n (m.estimate n w).1-proj (S s n w))]
      exact (not_lt_of_ge (hsum.trans ht)) herr
    have hsum : P (A∪Bc∪Be∪Ba∪Bm)≤P A+P Bc+P Be+P Ba+P Bm := by
      calc
        _ ≤ P (A∪Bc∪Be∪Ba)+P Bm := measure_union_le _ _
        _ ≤ P (A∪Bc∪Be)+P Ba+P Bm := by gcongr;exact measure_union_le _ _
        _ ≤ P (A∪Bc)+P Be+P Ba+P Bm := by gcongr;exact measure_union_le _ _
        _ ≤ _ := by gcongr;exact measure_union_le _ _
    have hh := ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add h1 h2) h3) h4) h5
    have heq : η/5+η/5+η/5+η/5+η/5=η := by
      calc
        _ = (η/5)*5 := by ring
        _ = _ := ENNReal.div_mul_cancel (by norm_num) (by norm_num)
    exact ((measure_mono hsub).trans hsum).trans_lt (by rwa [heq] at hh)

theorem joint_squared_width_fit_limit (s : IIDSample P ν) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability s ℓ D m) :
    TendstoInDistribution (fun n w ↦ (U n (m.estimate n w).2,W n (m.estimate n w).1))
      atTop (jointOracle ∘ scoreMap) (fun _ ↦ P)
      (multivariateGaussian (0:V) Face.StudentT.informationMatrix) := by
  exact limit_of_sub_tendstoInMeasure ((joint_score_clt s).continuous_comp jointOracle_continuous)
    (fun n ↦ (show AEMeasurable (fun w ↦ (U n (m.estimate n w).2,W n (m.estimate n w).1)) P from
      ((show Continuous (fun p : ℝ×ℝ ↦ (U n p.2,W n p.1)) by unfold U W;fun_prop).measurable.comp
        (m.measurable_estimate n)).aemeasurable)) (joint_linearization s m hm)

noncomputable def reportedOracle (z : V) : ℝ×ℝ :=
  (z 0,sqrt (proj (z 1/6)))

theorem joint_reported_standard_limit (s : IIDSample P ν) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability s ℓ D m) :
    TendstoInDistribution (fun (n:ℕ) w ↦ (U n (m.estimate n w).2,
      sqrt (sqrt (n:ℝ))*(m.estimate n w).1))
      atTop reportedOracle (fun _ ↦ P)
      (multivariateGaussian (0:V) Face.StudentT.informationMatrix) := by
  have h := (joint_squared_width_fit_limit s m hm).continuous_comp
    (show Continuous (fun p : ℝ×ℝ ↦ (p.1,sqrt p.2)) by fun_prop)
  have he : TendstoInMeasure P (fun (n:ℕ) w ↦
      (U n (m.estimate n w).2,sqrt (sqrt (n:ℝ))*(m.estimate n w).1)-
      (U n (m.estimate n w).2,sqrt (W n (m.estimate n w).1)))
      atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ measure_mono ?_
    intro w hw hgood
    have hnon : 0≤(m.estimate n w).1 := hgood.1.1
    have hz : sqrt (W n (m.estimate n w).1)=sqrt (sqrt (n:ℝ))*(m.estimate n w).1 := by
      unfold W
      rw [sqrt_mul (sqrt_nonneg _),sqrt_sq hnon]
    change ε≤‖(U n (m.estimate n w).2,sqrt (sqrt (n:ℝ))*(m.estimate n w).1)-
      (U n (m.estimate n w).2,sqrt (W n (m.estimate n w).1))-(0:ℝ×ℝ)‖ at hw
    rw [show ((U n (m.estimate n w).2,sqrt (sqrt (n:ℝ))*(m.estimate n w).1):
      ℝ×ℝ)=(U n (m.estimate n w).2,sqrt (W n (m.estimate n w).1)) by rw [hz],
      sub_self,sub_zero,norm_zero] at hw
    exact hε.not_ge hw
  have h' := limit_of_sub_tendstoInMeasure h
    (fun n ↦ (show AEMeasurable (fun w ↦ (U n (m.estimate n w).2,sqrt (sqrt (n:ℝ))*(m.estimate n w).1)) P from
      ((show Continuous (fun p : ℝ×ℝ ↦ (U n p.2,sqrt (sqrt (n:ℝ))*p.1)) by unfold U;fun_prop).measurable.comp
        (m.measurable_estimate n)).aemeasurable)) he
  exact h'.congr (fun _ ↦ ae_of_all _ fun _ ↦ rfl) (ae_of_all _ fun _ ↦ rfl)

noncomputable def standardizedEstimator (m s : ℝ) (e : EstimatorSequence Ω (ℝ×ℝ)) :
    EstimatorSequence Ω (ℝ×ℝ) :=
  ⟨fun n w ↦ ((e.estimate n w).1/s,((e.estimate n w).2-m)/s),
    fun n ↦ (((e.measurable_estimate n).fst).div_const _).prodMk
      (((e.measurable_estimate n).snd.sub_const m).div_const _)⟩

theorem physical_log_transfer {s a : ℝ} (hs : 0<s) (ha : 0≤a) (x m t : ℝ) :
    fitLog x (a,t,s)=ℓ ((x-m)/s) (a/s,(t-m)/s)-log s := by
  have h := Asymptotics.BhattHeldNormalWidth.standardize_log (m:=t) hs ha x
  have h' := Asymptotics.BhattHeldNormalWidth.standardize_log (m:=(t-m)/s) (s:=1)
    one_pos (div_nonneg ha hs.le) ((x-m)/s)
  simp only [div_one,log_one,sub_zero] at h'
  unfold ℓ
  rw [h,h',show (x-m)/s-(t-m)/s=(x-t)/s by ring]

theorem physical_max_transfer {m s : ℝ} (hs : 0<s) (sample : IIDSample P (law (0,m,s)))
    (e : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability sample (fun x p ↦ fitLog x (p.1,p.2,s)) D e) :
    MaximizesInProbability (Asymptotics.BhattHeldNormalWidth.standardSample hs sample)
      ℓ D (standardizedEstimator m s e) := by
  let sample' := Asymptotics.BhattHeldNormalWidth.standardSample hs sample
  let e' := standardizedEstimator m s e
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ measure_mono ?_
  intro w hw hgood
  apply hw
  have ha : 0≤(e.estimate n w).1 := hgood.1.1
  refine ⟨⟨div_nonneg ha hs.le,mem_univ _⟩,?_⟩
  intro b hb
  let p : ℝ×ℝ := (s*b.1,m+s*b.2)
  have hp : p∈D := ⟨mul_nonneg hs.le hb.1,mem_univ _⟩
  have h := hgood.2 hp
  change sampleLogLikelihood sample (fun x q ↦ fitLog x (q.1,q.2,s)) n w p ≤
    sampleLogLikelihood sample (fun x q ↦ fitLog x (q.1,q.2,s)) n w (e.estimate n w) at h
  have hf (q : ℝ×ℝ) (hq : q∈D) :
      sampleLogLikelihood sample (fun x z ↦ fitLog x (z.1,z.2,s)) n w q =
      sampleLogLikelihood sample' ℓ n w (q.1/s,(q.2-m)/s)-
        ∑ _ ∈ Finset.range n, log s := by
    unfold sampleLogLikelihood
    rw [←Finset.sum_sub_distrib]
    apply Finset.sum_congr rfl
    intro i hi
    exact physical_log_transfer hs hq.1 _ m q.2
  rw [hf p hp,hf _ hgood.1] at h
  have he : (p.1/s,(p.2-m)/s)=b := by
    apply Prod.ext <;> dsimp [p] <;> field_simp [hs.ne'] <;> ring
  rw [he] at h
  change sampleLogLikelihood sample' ℓ n w b ≤ sampleLogLikelihood sample' ℓ n w (e'.estimate n w)
  exact (sub_le_sub_iff_right _).mp h

/-- Held scale, free location and width at the normal member. The
physical location has root-n rate and the physical width quartic-root
rate. The source Gaussian has independent location and width-score
coordinates (the first two entries of the specified covariance).
The fit itself is the actual global likelihood maximizer. -/
theorem physical_joint_fit_limit {m s : ℝ} (hs : 0<s) (sample : IIDSample P (law (0,m,s)))
    (e : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability sample (fun x p ↦ fitLog x (p.1,p.2,s)) D e) :
    Consistent P e.estimate (0,m) ∧
    TendstoInDistribution (fun (n:ℕ) w ↦ (sqrt (n:ℝ)*((e.estimate n w).2-m),
      sqrt (sqrt (n:ℝ))*(e.estimate n w).1))
      atTop (fun z : V ↦ (s*z 0,s*sqrt (proj (z 1/6)))) (fun _ ↦ P)
      (multivariateGaussian (0:V) Face.StudentT.informationMatrix) := by
  let sample' := Asymptotics.BhattHeldNormalWidth.standardSample hs sample
  let e' := standardizedEstimator m s e
  have hmax := physical_max_transfer hs sample e hm
  have hc := joint_consistent sample' e' hmax
  have h := (joint_reported_standard_limit sample' e' hmax).continuous_comp
    (show Continuous (fun p : ℝ×ℝ ↦ (s*p.1,s*p.2)) by fun_prop)
  constructor
  · rw [Consistent,tendstoInMeasure_iff_norm] at hc ⊢
    intro ε hε
    have H := hc (ε/s) (div_pos hε hs)
    apply H.congr
    intro n
    congr 1
    ext w
    simp only [Prod.norm_def,Prod.fst_sub,Prod.snd_sub,Real.norm_eq_abs,e',standardizedEstimator,
      mem_setOf_eq,sub_zero,abs_div,abs_of_pos hs,max_div_div_right hs.le]
    exact div_le_div_iff_of_pos_right hs
  · apply h.congr _ (ae_of_all _ fun _ ↦ rfl)
    intro n
    exact ae_of_all _ fun w ↦ by
      apply Prod.ext <;> dsimp [U,e',standardizedEstimator] <;> field_simp [hs.ne']

#print axioms joint_contrast_eq
#print axioms width_score_shift
#print axioms shifted_B
#print axioms shifted_envelope
#print axioms shifted_quartic
#print axioms joint_consistent
#print axioms joint_criterion_bound
#print axioms joint_gap
#print axioms E_nonneg
#print axioms joint_approx_bound
#print axioms joint_fit_gap_bound
#print axioms scoreMap_continuous
#print axioms joint_score_clt
#print axioms jointOracle_continuous
#print axioms joint_linearization
#print axioms joint_squared_width_fit_limit
#print axioms joint_reported_standard_limit
#print axioms physical_log_transfer
#print axioms physical_max_transfer
#print axioms physical_joint_fit_limit

end Asymptotics.BhattHeldScaleNormalJoint
end
