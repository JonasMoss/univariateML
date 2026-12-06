module

public import Asymptotics.Families.TukeyLambdaJets
public import Asymptotics.Families.TukeyLambdaWald
import Mathlib.Analysis.InnerProductSpace.Dual
import Mathlib.Analysis.Calculus.FDeriv.Analytic

set_option linter.style.header false

/-! # Integrable local score and Hessian envelopes on the negative stratum -/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal InnerProductSpace
namespace Asymptotics.TukeyLambdaRegular

open UnivariateML.TLHeldScale (Q)
open StudentSmallDf (weight weight_continuous weighted_kernel_integrable weight_one)

theorem log_tail_bound {p : V} (hp : p∈domain) (x : ℝ) (i : Fin 2) {K : ℝ}
    (hK : 1≤K) (hl : |(p 2)⁻¹|≤K) :
    |log (tailProb i x p)|≤K*log (2+|Q (p 2) (probCoord x p)|) := by
  let u := probCoord x p
  have hu := (probCoord_fields hp x).1
  have hv := sub_pos.mpr hu.2
  have hshape : |p 2|≤1 := by rw [abs_le]; constructor <;> linarith [hp.2.1,hp.2.2]
  have hQ : u^(p 2)-(1-u)^(p 2)=p 2*Q (p 2) u := by
    rw [Q,if_neg hp.2.2.ne,UnivariateML.LocScaleTukeyLambda.quantile]
    field_simp [hp.2.2.ne]
  have hdiff : |u^(p 2)-(1-u)^(p 2)|≤|Q (p 2) u| := by
    rw [hQ,abs_mul]
    exact (mul_le_mul_of_nonneg_right hshape (abs_nonneg _)).trans_eq (one_mul _)
  have hlarge (a : ℝ) (ha : 1/2≤a) : a^(p 2)≤2 := by
    calc
      _ ≤ (1/2:ℝ)^(p 2) := rpow_le_rpow_of_nonpos (by norm_num) ha hp.2.2.le
      _ ≤ (1/2:ℝ)^(-1:ℝ) := rpow_le_rpow_of_exponent_ge (by norm_num) (by norm_num) hp.2.1.le
      _ = _ := by norm_num [rpow_neg_one]
  have hboth : u^(p 2)≤2+|Q (p 2) u| ∧ (1-u)^(p 2)≤2+|Q (p 2) u| := by
    rcases le_total (1/2:ℝ) u with h|h
    · have h1 := hlarge u h
      have h2 := (abs_le.mp hdiff).1
      constructor <;> linarith [abs_nonneg (Q (p 2) u)]
    · have h1 := hlarge (1-u) (by linarith)
      have h2 := (abs_le.mp hdiff).2
      constructor <;> linarith [abs_nonneg (Q (p 2) u)]
  have ht := tailProb_mem hp x i
  have he : (tailProb i x p)^(p 2)≤2+|Q (p 2) u| := by
    fin_cases i
    · exact hboth.1
    · exact hboth.2
  have hh := Real.log_le_log (rpow_pos_of_pos ht.1 _) he
  rw [log_rpow ht.1] at hh
  have hlog : log (tailProb i x p)≤0 := log_nonpos ht.1.le ht.2.le
  rw [abs_of_nonpos hlog]
  have hneg : 0< -p 2 := neg_pos.mpr hp.2.2
  have hdiv : -log (tailProb i x p)≤log (2+|Q (p 2) u|)/(-p 2) :=
    (le_div_iff₀ hneg).mpr (by nlinarith only [hh])
  have hi : (-p 2)⁻¹≤K := by
    rw [inv_neg,← abs_of_nonpos (inv_nonpos.mpr hp.2.2.le)]
    exact hl
  have hn : 0≤log (2+|Q (p 2) u|) := log_nonneg (by linarith [abs_nonneg (Q (p 2) u)])
  apply hdiv.trans
  rw [div_eq_mul_inv,mul_comm]
  exact mul_le_mul_of_nonneg_right hi hn

theorem L_weight_bound {p : V} (hp : p∈domain) (x : ℝ) {K b : ℝ}
    (hK : 1≤K) (hmu : |p 0|≤K) (hs : (p 1)⁻¹≤K) (hl : |(p 2)⁻¹|≤K)
    (hb : 0<b) :
    L x p≤(1+2*K*(2+K*(K+1))^b/b)*weight b x := by
  let z := Q (p 2) (probCoord x p)
  have hz : |z|≤K*(|x|+K) := by
    dsimp [z]
    rw [(probCoord_fields hp x).2,div_eq_mul_inv,abs_mul,abs_of_nonneg (inv_nonneg.mpr hp.1.le)]
    exact (mul_le_mul (abs_sub_le' (le_refl |x|) hmu) hs (inv_nonneg.mpr hp.1.le)
      (by positivity [show 0≤K by linarith])).trans_eq (by ring)
  have hx : |x|≤1+x^2 := by nlinarith [sq_nonneg (|x|-1),sq_abs x]
  have hq : 2+|z|≤(2+K*(K+1))*(1+x^2) := by
    nlinarith only [hz,hx,mul_nonneg (show 0≤K by linarith) (sub_nonneg.mpr hx),
      mul_nonneg (show 0≤2+K*K by positivity) (sq_nonneg x)]
  have hlog : log (2+|z|)≤(2+K*(K+1))^b/b*weight b x := by
    refine (log_le_rpow_div (by positivity : 0≤2+|z|) hb).trans ?_
    apply (div_le_iff₀ hb).mpr
    have hh := rpow_le_rpow (by positivity : 0≤2+|z|) hq hb.le
    rw [mul_rpow (by positivity [show 0≤K by linarith]) (by positivity)] at hh
    unfold weight
    exact hh.trans_eq (by field_simp [hb.ne'])
  have h0 := log_tail_bound hp x 0 hK hl
  have h1 := log_tail_bound hp x 1 hK hl
  have h2 := mul_le_mul_of_nonneg_left hlog (show 0≤K by linarith)
  have h3 := weight_one hb.le x
  unfold L
  dsimp [z] at h2
  calc
    _ ≤ 1+2*(K*log (2+|Q (p 2) (probCoord x p)|)) := by linarith
    _ ≤ weight b x+2*(K*((2+K*(K+1))^b/b*weight b x)) := by linarith
    _ = _ := by ring

theorem jointLog_analytic {p : V} (hp : p∈domain) (x : ℝ) :
    AnalyticAt ℝ (fun z : ℝ×V ↦ logDensity z.1 z.2) (x,p) := by
  obtain ⟨u,hu,he⟩ := UnivariateML.TLHeldScale.nonpositive_quantile_surjective hp.2.2.le ((x-p 0)/p 1)
  have h := UnivariateML.AE10TukeyLambda.interior_logDensity_analytic hp.1 hu he
  have hj (i : Fin 3) : AnalyticAt ℝ (fun w : ℝ×V ↦ w.2 i) (x,p) :=
    ((PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i).analyticAt _).comp analyticAt_snd
  have hm : AnalyticAt ℝ (fun w : ℝ×V ↦ (w.2 2,w.2 0,w.2 1,w.1)) (x,p) :=
    (hj 2).prod ((hj 0).prod ((hj 1).prod analyticAt_fst))
  exact h.comp (f:=fun w : ℝ×V ↦ (w.2 2,w.2 0,w.2 1,w.1)) (x:=(x,p)) hm

noncomputable def jointScore (z : ℝ×V) : V :=
  (InnerProductSpace.toDual ℝ V).symm
    ((fderiv ℝ (fun z : ℝ×V ↦ logDensity z.1 z.2) z).comp (ContinuousLinearMap.inr ℝ ℝ V))

theorem jointScore_eq {p : V} (hp : p∈domain) (x : ℝ) : jointScore (x,p)=gradient x p := by
  apply (InnerProductSpace.toDual ℝ V).injective
  rw [jointScore,LinearIsometryEquiv.apply_symm_apply]
  have hd : HasFDerivAt (fun q : V ↦ (x,q)) (ContinuousLinearMap.inr ℝ ℝ V) p :=
    (hasFDerivAt_const x p).prodMk (hasFDerivAt_id p)
  have h := (jointLog_analytic hp x).differentiableAt.hasFDerivAt.comp p hd
  exact h.unique (log_deriv hp x)

theorem jointScore_analytic {p : V} (hp : p∈domain) (x : ℝ) :
    AnalyticAt ℝ jointScore (x,p) := by
  have h := (jointLog_analytic hp x).fderiv
  let A : ((ℝ×V) →L[ℝ] ℝ) →L[ℝ] (V →L[ℝ] ℝ) :=
    (ContinuousLinearMap.compL ℝ V (ℝ×V) ℝ).flip (ContinuousLinearMap.inr ℝ ℝ V)
  let B := (InnerProductSpace.toDual ℝ V).symm.toContinuousLinearEquiv.toContinuousLinearMap
  have ha : AnalyticAt ℝ (fun z : ℝ×V ↦ A (fderiv ℝ (fun w : ℝ×V ↦ logDensity w.1 w.2) z)) (x,p) :=
    (A.analyticAt _).comp (x:=(x,p)) h
  exact (B.analyticAt _).comp (x:=(x,p)) ha

theorem gradient_analytic {p : V} (hp : p∈domain) (x : ℝ) :
    AnalyticAt ℝ (gradient x) p := by
  have h := (jointScore_analytic hp x).comp (f:=fun q : V ↦ (x,q))
    (x:=p) (analyticAt_const.prod analyticAt_id)
  apply h.congr
  filter_upwards [domain_open.mem_nhds hp] with q hq
  exact jointScore_eq hq x

theorem gradient_joint : ContinuousOn (fun z : ℝ×V ↦ gradient z.1 z.2) (univ ×ˢ domain) := by
  intro z hz
  have h : ContinuousWithinAt jointScore (univ ×ˢ domain) z := (jointScore_analytic hz.2 z.1).continuousAt.continuousWithinAt
  exact h.congr (fun w hw ↦ (jointScore_eq hw.2 w.1).symm) (jointScore_eq hz.2 z.1).symm

theorem gradient_continuous {p : V} (hp : p∈domain) : Continuous (fun x ↦ gradient x p) := by
  rw [← continuousOn_univ]
  exact gradient_joint.comp (continuousOn_id.prodMk continuousOn_const) (fun x hx ↦ ⟨hx,hp⟩)

noncomputable def hessian (x : ℝ) (p : V) : V →L[ℝ] V := fderiv ℝ (gradient x) p

theorem gradient_deriv {p : V} (hp : p∈domain) (x : ℝ) :
    HasFDerivAt (gradient x) (hessian x p) p :=
  (gradient_analytic hp x).differentiableAt.hasFDerivAt

theorem hessian_eq {p : V} (hp : p∈domain) (x : ℝ) :
    hessian x p=(fderiv ℝ jointScore (x,p)).comp (ContinuousLinearMap.inr ℝ ℝ V) := by
  have hd : HasFDerivAt (fun q : V ↦ (x,q)) (ContinuousLinearMap.inr ℝ ℝ V) p :=
    (hasFDerivAt_const x p).prodMk (hasFDerivAt_id p)
  have h := (jointScore_analytic hp x).differentiableAt.hasFDerivAt.comp p hd
  have he : (fun q ↦ jointScore (x,q)) =ᶠ[𝓝 p] gradient x := by
    filter_upwards [domain_open.mem_nhds hp] with q hq
    exact jointScore_eq hq x
  exact ((h.congr_of_eventuallyEq he.symm).unique (gradient_deriv hp x)).symm

theorem hessian_joint : ContinuousOn (fun z : ℝ×V ↦ hessian z.1 z.2) (univ ×ˢ domain) := by
  let A : ((ℝ×V) →L[ℝ] V) →L[ℝ] (V →L[ℝ] V) :=
    (ContinuousLinearMap.compL ℝ V (ℝ×V) V).flip (ContinuousLinearMap.inr ℝ ℝ V)
  intro z hz
  have h : ContinuousWithinAt (fun w : ℝ×V ↦ A (fderiv ℝ jointScore w))
      (univ ×ˢ domain) z :=
    (A.continuous.continuousAt.comp (jointScore_analytic hz.2 z.1).fderiv.continuousAt).continuousWithinAt
  exact h.congr (fun w hw ↦ hessian_eq hw.2 w.1) (hessian_eq hz.2 z.1)

theorem hessian_measurable {p : V} (hp : p∈domain) : Measurable (fun x ↦ hessian x p) := by
  let A : ((ℝ×V) →L[ℝ] V) →L[ℝ] (V →L[ℝ] V) :=
    (ContinuousLinearMap.compL ℝ V (ℝ×V) V).flip (ContinuousLinearMap.inr ℝ ℝ V)
  have h : Continuous (fun x : ℝ ↦ A (fderiv ℝ jointScore (x,p))) := by
    apply continuous_iff_continuousAt.mpr
    intro x
    have hpair : ContinuousAt (fun y : ℝ ↦ (y,p)) x :=
      (continuous_id.prodMk continuous_const).continuousAt
    have hc : ContinuousAt (fun x : ℝ ↦ fderiv ℝ jointScore (x,p)) x :=
      (jointScore_analytic hp x).fderiv.continuousAt.comp (f:=fun y : ℝ ↦ (y,p)) hpair
    exact A.continuous.continuousAt.comp hc
  have he : (fun x ↦ hessian x p)=(fun x ↦ A (fderiv ℝ jointScore (x,p))) := by
    funext x
    exact hessian_eq hp x
  rw [he]
  exact h.measurable

theorem norm_le_coord_bound {v : V} {B : ℝ} (hB : 0≤B) (h : ∀ i, |v i|≤B) :
    ‖v‖≤2*B := by
  apply (sq_le_sq₀ (norm_nonneg _) (by positivity : 0≤2*B)).mp
  rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_three]
  have hh (i : Fin 3) : (v i)^2≤B^2 := by
    have h' := pow_le_pow_left₀ (abs_nonneg _) (h i) 2
    rwa [sq_abs] at h'
  nlinarith only [hh 0,hh 1,hh 2,sq_nonneg B]

theorem score_hessian_bound {p : V} (hp : p∈domain) (x : ℝ) {K : ℝ}
    (hK : 1≤K) (hs : (p 1)⁻¹≤K) (hl : |(p 2)⁻¹|≤K) :
    ‖gradient x p‖≤8192*(50*K^2*L x p)^8 ∧
      ‖hessian x p‖≤8192*(50*K^2*L x p)^8 := by
  let B := 4096*(50*K^2*L x p)^8
  have hB : 0≤B := by dsimp [B]; positivity
  have hEq : 2*B=8192*(50*K^2*L x p)^8 := by dsimp [B]; ring
  rw [← hEq]
  constructor
  · apply norm_le_coord_bound hB
    intro i
    obtain ⟨d,hd,h0,h1⟩ := score_jet hp x (0:V) (by simp) hK hs hl i
    change |scoreCoord x p i|≤B
    change |scoreCoord x (path p 0 0) i|≤B at h0
    rw [path_zero] at h0
    exact h0
  · apply ContinuousLinearMap.opNorm_le_of_unit_norm (by positivity : 0≤2*B)
    intro v hv
    apply norm_le_coord_bound hB
    intro i
    obtain ⟨d,hd,h0,h1⟩ := score_jet hp x v hv.le hK hs hl i
    have hD : HasFDerivAt (gradient x) (hessian x p) (path p v 0) := by
      rw [path_zero]; exact gradient_deriv hp x
    have hpath := hD.comp_hasDerivAt 0 (path_deriv p v)
    have hi := (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i).hasFDerivAt.comp_hasDerivAt 0 hpath
    have hi' : HasDerivAt (fun t ↦ scoreCoord x (path p v t) i) (hessian x p v i) 0 := hi
    rw [hi'.unique hd]
    exact h1

theorem local_box {p : V} (hp : p∈domain) :
    ∃ r>0, ∃ K≥(1:ℝ), ∀ q∈Metric.closedBall p r,
      q∈domain ∧ |q 0|≤K ∧ (q 1)⁻¹≤K ∧ |(q 2)⁻¹|≤K := by
  let K := 2+|p 0|+|(p 1)⁻¹|+|(p 2)⁻¹|
  have hK : 1≤K := by dsimp [K]; linarith [abs_nonneg (p 0),abs_nonneg ((p 1)⁻¹),abs_nonneg ((p 2)⁻¹)]
  have h0 : Continuous (fun q : V ↦ |q 0|) := (PiLp.continuous_apply 2 _ 0).abs
  have h1 : ContinuousAt (fun q : V ↦ (q 1)⁻¹) p :=
    (PiLp.continuous_apply 2 _ 1).continuousAt.inv₀ hp.1.ne'
  have h2 : ContinuousAt (fun q : V ↦ |(q 2)⁻¹|) p :=
    ((PiLp.continuous_apply 2 _ 2).continuousAt.inv₀ hp.2.2.ne).abs
  have ha := h0.continuousAt (Iio_mem_nhds (show |p 0|<K by dsimp [K]; linarith [abs_nonneg ((p 1)⁻¹),abs_nonneg ((p 2)⁻¹)]))
  have hb := h1 (Iio_mem_nhds (show (p 1)⁻¹<K by dsimp [K]; linarith [abs_nonneg (p 0),le_abs_self ((p 1)⁻¹),abs_nonneg ((p 2)⁻¹)]))
  have hc := h2 (Iio_mem_nhds (show |(p 2)⁻¹|<K by dsimp [K]; linarith [abs_nonneg (p 0),abs_nonneg ((p 1)⁻¹)]))
  have hnear : {q : V | q∈domain ∧ |q 0|≤K ∧ (q 1)⁻¹≤K ∧ |(q 2)⁻¹|≤K} ∈𝓝 p := by
    filter_upwards [domain_open.mem_nhds hp,ha,hb,hc] with q hq hq0 hq1 hq2
    exact ⟨hq,hq0.le,hq1.le,hq2.le⟩
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp hnear
  exact ⟨r/2,half_pos hr,K,hK,fun q hq ↦ hsub (Metric.mem_ball.mpr ((Metric.mem_closedBall.mp hq).trans_lt (by linarith)))⟩

theorem weight_power (x b : ℝ) (k : ℕ) : (weight b x)^k=weight (b*k) x := by
  unfold weight
  rw [← rpow_natCast,← rpow_mul (by positivity : 0≤1+x^2)]

theorem local_envelopes {p : V} (hp : p∈domain) :
    ∃ r>0, Metric.closedBall p r⊆domain ∧ ∃ B>0,
      (∀ x q,q∈Metric.closedBall p r → ‖gradient x q‖≤B*weight (1/8:ℝ) x) ∧
      (∀ x q,q∈Metric.closedBall p r → ‖hessian x q‖≤B*weight (1/8:ℝ) x) := by
  obtain ⟨r,hr,K,hK,hBox⟩ := local_box hp
  let D := 1+2*K*(2+K*(K+1))^(1/64:ℝ)/(1/64)
  have hD : 0<D := by dsimp [D]; positivity [show 0<K by linarith]
  let B := 8192*(50*K^2*D)^8
  have hB : 0<B := by dsimp [B]; positivity [show 0<K by linarith]
  refine ⟨r,hr,fun q hq ↦ (hBox q hq).1,B,hB,?_,?_⟩
  all_goals
    intro x q hq
    obtain ⟨hqd,hmu,hs,hl⟩ := hBox q hq
    have h := score_hessian_bound hqd x hK hs hl
    have hL := L_weight_bound hqd x hK hmu hs hl (b:=1/64) (by norm_num)
    have he : 8192*(50*K^2*L x q)^8≤B*weight (1/8:ℝ) x := by
      have hh := pow_le_pow_left₀ (by positivity [show 0≤L x q from zero_le_one.trans (L_ge_one x q)])
        (mul_le_mul_of_nonneg_left hL (by positivity : 0≤50*K^2)) 8
      apply (mul_le_mul_of_nonneg_left hh (by norm_num : (0:ℝ)≤8192)).trans_eq
      change 8192*(50*K^2*(D*weight (1/64:ℝ) x))^8=_
      rw [← mul_assoc,mul_pow,weight_power]
      norm_num
      dsimp [B]
      ring
    first | exact h.1.trans he | exact h.2.trans he

end Asymptotics.TukeyLambdaRegular
