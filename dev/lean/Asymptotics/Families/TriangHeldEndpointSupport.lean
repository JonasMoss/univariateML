module
public import Asymptotics.Edge.CriticalCurvature

public import Asymptotics.Endpoint.TriangFit
public import Asymptotics.Endpoint.TriangFaceMixed
import all Asymptotics.Endpoint.TriangFit
import Mathlib.Analysis.Calculus.LocalExtr.Basic

set_option linter.style.header false
public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.Endpoint.Triang

open Edge.Gaussian (remainder_sum_negligible)

/-- Multiplication by the right half-width preserves the score's sign
and gives a strictly decreasing crossing for the held-a,c fit. -/
noncomputable def heldRightScore {n : ℕ} (a c : ℝ) (x : Fin n → ℝ) (t : ℝ) :=
  (∑ i, if c<x i then (x i-c)/(t-x i) else 0)-(n:ℝ)*(t-c)/(t-a)

theorem heldRightScore_eq {n : ℕ} {a c t : ℝ} (ha : a<c) (ht : c<t)
    (x : Fin n → ℝ) (hx : ∀ i,x i<t) :
    heldRightScore a c x t = (t-c)*(∑ i,((t-x i)⁻¹-rightRem (a,t,c) (x i))) := by
  unfold heldRightScore
  have he (i : Fin n) : (if c<x i then (x i-c)/(t-x i) else 0)-(t-c)/(t-a)=
      (t-c)*((t-x i)⁻¹-rightRem (a,t,c) (x i)) := by
    rw [rightRem_min]
    change (if c<x i then (x i-c)/(t-x i) else 0)-(t-c)/(t-a)=
      (t-c)*((t-x i)⁻¹-((t-a)⁻¹+(t-min (x i) c)⁻¹))
    by_cases h : c<x i
    · rw [ite_eq_left h,min_eq_right h.le]
      field_simp [(sub_pos.mpr (hx i)).ne',(sub_pos.mpr ht).ne',(sub_pos.mpr (ha.trans ht)).ne']
      ring
    · rw [ite_eq_right h,min_eq_left (le_of_not_gt h)]
      ring_nf
  rw [Finset.mul_sum,← Finset.sum_congr rfl (fun i _ ↦ he i),Finset.sum_sub_distrib,
    Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
  ring

theorem heldRightScore_strictAnti {n : ℕ} (hn : 0<n) {a c : ℝ} (ha : a<c)
    (x : Fin n → ℝ) :
    StrictAntiOn (heldRightScore a c x) {t | c<t ∧ ∀ i,x i<t} := by
  intro u hu v hv huv
  have hu' : c<u := hu.1
  have hv' : c<v := hv.1
  have hratio : (u-c)/(u-a)<(v-c)/(v-a) := by
    apply (div_lt_div_iff₀ (sub_pos.mpr (ha.trans hu')) (sub_pos.mpr (ha.trans hv'))).2
    nlinarith only [mul_pos (sub_pos.mpr ha) (sub_pos.mpr huv)]
  have hsum : (∑ i, if c<x i then (x i-c)/(v-x i) else (0:ℝ)) ≤
      ∑ i, if c<x i then (x i-c)/(u-x i) else (0:ℝ) := by
    apply Finset.sum_le_sum
    intro i _
    by_cases hi : c<x i
    · rw [ite_eq_left hi,ite_eq_left hi]
      exact div_le_div_of_nonneg_left (sub_nonneg.mpr hi.le) (sub_pos.mpr (hu.2 i)) (by linarith)
    · simp [hi]
  have h := mul_lt_mul_of_pos_left hratio (show 0<(n:ℝ) by exact_mod_cast hn)
  unfold heldRightScore
  rw [mul_div_assoc,mul_div_assoc]
  linarith

private theorem right_endpoint_deriv {a t c x : ℝ} (ha : a<c) (ht : c<t)
    (hx : a<x) (hy : x<t) :
    HasDerivAt (fun b ↦ Real.log (density (a,b,c) x))
      ((t-x)⁻¹-rightRem (a,t,c) x) t := by
  have h := (endpoint_log_derivative (a:=-t) (b:=-a) (c:=-c) (x:=-x)
    (by linarith) (by linarith) (by linarith) (by linarith)).comp t (hasDerivAt_id t).neg
  have he : (fun b : ℝ ↦ Real.log (density (b,-a,-c) (-x))) ∘ (Neg.neg : ℝ→ℝ) =
      fun b ↦ Real.log (density (a,b,c) x) := by funext b; exact congrArg Real.log (density_neg a b c x)
  rw [he] at h
  have hrem : leftRem (-t,-a,-c) (-x)=rightRem (a,t,c) x := by
    unfold leftRem rightRem
    rw [show -a- -t=t-a by ring,show -c- -t=t-c by ring,show -x- -t=t-x by ring]
    by_cases hc : c≤x
    · rw [ite_eq_left (by linarith),ite_eq_left hc]
    · rw [ite_eq_right (by linarith),ite_eq_right hc]
  simpa [hrem,show -x- -t=t-x by ring] using h

theorem heldRightScore_zero {n : ℕ} {a c t : ℝ} (ha : a<c) (ht : c<t)
    (x : Fin n → ℝ) (hx : ∀ i,a<x i ∧ x i<t)
    (hm : IsMaxOn (fun b ↦ likelihood x (a,b,c)) (Ici c) t) :
    heldRightScore a c x t=0 := by
  let f : ℝ→ℝ := fun b ↦ ∑ i,Real.log (density (a,b,c) (x i))
  have hd : HasDerivAt f (∑ i,((t-x i)⁻¹-rightRem (a,t,c) (x i))) t := by
    have h := HasDerivAt.sum (u:=Finset.univ) (fun i _ ↦ right_endpoint_deriv ha ht (hx i).1 (hx i).2)
    convert h using 1
    funext b
    simp [f,Finset.sum_apply]
  have hloc : IsLocalMax f t := by
    have hnear : ∀ᶠ b : ℝ in 𝓝 t, ∀ i : Fin n,x i<b :=
      eventually_all.mpr fun i ↦ Ioi_mem_nhds (hx i).2
    filter_upwards [Ioi_mem_nhds ht,hnear] with b hb hbx
    have hp (i : Fin n) := interior_density_positive (p:=(a,b,c)) ha hb (hx i).1 (hbx i)
    have hpt (i : Fin n) := interior_density_positive (p:=(a,t,c)) ha ht (hx i).1 (hx i).2
    have hh := Real.log_le_log (Finset.prod_pos fun i _ ↦ hp i) (hm hb.le)
    change Real.log (likelihood x (a,b,c)) ≤ Real.log (likelihood x (a,t,c)) at hh
    unfold likelihood at hh
    rw [Real.log_prod (fun i _ ↦ (hp i).ne'),Real.log_prod (fun i _ ↦ (hpt i).ne')] at hh
    exact hh
  rw [heldRightScore_eq ha ht x (fun i ↦ (hx i).2),hloc.hasDerivAt_eq_zero hd,mul_zero]

/-- Exact score crossing for the held-left-endpoint and held-mode fit.
Only the feasibility side needs separate treatment, never an artificial
log at zero density. -/
theorem heldRight_tail {n : ℕ} (hn : 0<n) {a b c q t : ℝ} (ha : a<c) (hb : c<b)
    (x : Fin n → ℝ) (hx : ∀ i,a<x i ∧ x i<b)
    (hq : c≤q) (hm : IsMaxOn (fun b ↦ likelihood x (a,b,c)) (Ici c) q)
    (ht : c<t) (hxt : ∀ i,x i<t) :
    t<q ↔ 0<heldRightScore a c x t := by
  have hpos : 0<likelihood x (a,q,c) :=
    (Finset.prod_pos (fun i _ ↦ interior_density_positive (p:=(a,b,c)) ha hb (hx i).1 (hx i).2)).trans_le (hm hb.le)
  have hfeas (i : Fin n) : x i≤q := (feasible_of_positive hpos i).2
  rcases hq.eq_or_lt with he|hq
  · subst q
    have hzero (i : Fin n) : (if c<x i then (x i-c)/(t-x i) else 0)=0 :=
      ite_eq_right (not_lt_of_ge (hfeas i))
    have hneg : heldRightScore a c x t<0 := by
      unfold heldRightScore
      simp only [hzero,Finset.sum_const_zero,zero_sub]
      exact neg_neg_of_pos (div_pos (mul_pos (by exact_mod_cast hn) (sub_pos.mpr ht)) (sub_pos.mpr (ha.trans ht)))
    exact iff_of_false ht.not_gt hneg.not_gt
  · have hstrict (i : Fin n) : x i<q := by
      by_contra! hh
      have he := le_antisymm (hfeas i) hh
      have hz : density (a,q,c) (x i)=0 := by
        rw [he,density_right (p:=(a,q,c)) ha hq hq.le le_rfl]
        simp
      exact hpos.ne' (Finset.prod_eq_zero (Finset.mem_univ i) hz)
    have hz := heldRightScore_zero ha hq x (fun i ↦ ⟨(hx i).1,hstrict i⟩) hm
    have hs := heldRightScore_strictAnti hn ha x
    constructor
    · intro htq
      have h := hs ⟨ht,hxt⟩ ⟨hq,hstrict⟩ htq
      rwa [hz] at h
    · intro h
      by_contra! hnq
      rcases hnq.eq_or_lt with rfl|hnq
      · linarith
      · have hh := hs ⟨hq,hstrict⟩ ⟨ht,hxt⟩ hnq
        rw [hz] at hh
        linarith

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {a b c : ℝ}

/-- Actual shifted score for the held-right-endpoint fit, in critical
units. The finite smooth remainder has a vanishing centered sum. -/
noncomputable def rightHeldShiftScore (s : IIDSample P (law (a,b,c))) (v : ℝ)
    (n : ℕ) (ω : Ω) : ℝ :=
  (∑ i∈Finset.range n, ((b+v/rate n-s.obs i ω)⁻¹-
        rightRem (a,b+v/rate n,c) (s.obs i ω)))/rate n

theorem rightHeldShiftScore_limit (ha : a<c) (hb : c<b)
    (s : IIDSample P (law (a,b,c))) (v : ℝ) :
    TendstoInDistribution (rightHeldShiftScore s v) atTop id (fun _ ↦ P)
      (gaussianReal (-(1/((b-a)*(b-c)))*v) (1/((b-a)*(b-c))).toNNReal) := by
  let := law_probability (p:=(a,b,c)) ha hb
  have hbase := right_critical_score ha hb s v
  apply tendstoInDistribution_of_tendstoInMeasure_sub _ _ hbase
  · let δ := min (c-a) (b-c)/2
    have hδ : 0<δ := by dsimp [δ]; positivity
    have hδa : δ≤c-a := by dsimp [δ]; linarith [min_le_left (c-a) (b-c)]
    have hδb : 2*δ≤b-c := by dsimp [δ]; linarith [min_le_right (c-a) (b-c)]
    let W (n : ℕ) (ω : Ω) := ((∑ i∈Finset.range n,rightRem (a,b,c) (s.obs i ω))-
      (n:ℝ)*(∫ x,rightRem (a,b,c) x ∂law (a,b,c)))/rate n
    have hW := remainder_sum_negligible s (rightRem_measurable (a,b,c)) (rightRem_memLp ha hb)
    rw [show (criticalRate : ℕ → ℝ) = rate from rfl] at hW
    have hv : Tendsto (fun n ↦ v/rate n) atTop (𝓝 0) := by
      simpa [div_eq_mul_inv,rate,criticalRate] using criticalRate_atTop.inv_tendsto_atTop.const_mul v
    have hlog := (Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop
    have hsmall : Tendsto (fun n : ℕ ↦ (2*|v|/δ^2)*(Real.log n)⁻¹) atTop (𝓝 0) := by
      simpa using hlog.const_mul (2*|v|/δ^2)
    rw [tendstoInMeasure_iff_norm] at hW ⊢
    intro ε hε
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hW (ε/2) (by positivity))
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_gt_atTop (1:ℕ),hv.eventually (Ioo_mem_nhds (by linarith : -δ<0) hδ),
      hsmall.eventually (Iio_mem_nhds (show 0<ε/2 by positivity))] with n hn hvn hsm
    have hnR : 0<(n:ℝ) := by positivity
    have hn1 : (1:ℝ)<n := by exact_mod_cast hn
    have hr : 0<rate n := Real.sqrt_pos.mpr (mul_pos hnR (Real.log_pos hn1))
    have hrate : rate n^2=(n:ℝ)*Real.log n := Real.sq_sqrt (mul_nonneg hnR.le (Real.log_nonneg hn1.le))
    have hq : δ≤(a,b+v/rate n,c).2.2-(a,b+v/rate n,c).1 ∧
        δ≤(a,b+v/rate n,c).2.1-(a,b+v/rate n,c).2.2 := ⟨hδa,by dsimp; linarith [hvn.1]⟩
    apply measure_mono
    intro ω hfail
    have hrem (i : ℕ) : |rightRem (a,b+v/rate n,c) (s.obs i ω)-
        rightRem (a,b,c) (s.obs i ω)|≤2*|v/rate n|/δ^2 := by
      have h := rightRem_lipschitz hδ (p:=(a,b,c)) (q:=(a,b+v/rate n,c))
        ⟨hδa,by dsimp; linarith⟩ hq (s.obs i ω)
      simpa [totalError] using h
    have hsum : |(∑ i∈Finset.range n,rightRem (a,b+v/rate n,c) (s.obs i ω))-
        ∑ i∈Finset.range n,rightRem (a,b,c) (s.obs i ω)|≤(n:ℝ)*(2*|v/rate n|/δ^2) := by
      rw [← Finset.sum_sub_distrib]
      refine (Finset.abs_sum_le_sum_abs _ _).trans ?_
      simpa [nsmul_eq_mul] using Finset.sum_le_sum (s:=Finset.range n) (fun i _ ↦ hrem i)
    let D := ((∑ i∈Finset.range n,rightRem (a,b+v/rate n,c) (s.obs i ω))-
        ∑ i∈Finset.range n,rightRem (a,b,c) (s.obs i ω))/rate n
    have hd : |D|<ε/2 := by
      dsimp [D]
      rw [abs_div,abs_of_pos hr]
      apply lt_of_le_of_lt ((div_le_div_iff_of_pos_right hr).2 hsum)
      rw [abs_div,abs_of_pos hr]
      have he : (n:ℝ)*(2*(|v|/rate n)/δ^2)/rate n =
        (2*|v|/δ^2)*(Real.log n)⁻¹ := by
        field_simp [(Real.log_pos hn1).ne',hr.ne',hδ.ne']
        rw [hrate]
        ring
      rw [he]
      exact hsm
    have he : rightHeldShiftScore s v n ω-
       Edge.score (law (0,b-a,b-c)) 2 (rate n) n (fun i ↦ b-s.obs i ω) v =
       -(D+W n ω) := by
      unfold rightHeldShiftScore Edge.score
      dsimp [D,W]
      rw [rightRem_mean ha hb,Finset.sum_sub_distrib]
      have hterms : (∑ i∈Finset.range n,(b+v/rate n-s.obs i ω)⁻¹)/rate n =
          ∑ i∈Finset.range n,(rate n*(b-s.obs i ω)+v)⁻¹ := by
        rw [Finset.sum_div]
        apply Finset.sum_congr rfl
        intro i _
        rw [div_eq_mul_inv,← mul_inv,show (b+v/rate n-s.obs i ω)*rate n=rate n*(b-s.obs i ω)+v by field_simp; ring]
      rw [sub_div,hterms]
      norm_num
      ring
    change ε≤‖rightHeldShiftScore s v n ω-
      Edge.score (law (0,b-a,b-c)) 2 (rate n) n (fun i ↦ b-s.obs i ω) v-0‖ at hfail
    rw [sub_zero,he,norm_neg,Real.norm_eq_abs] at hfail
    change ε/2≤‖W n ω-0‖
    rw [sub_zero,Real.norm_eq_abs]
    linarith [abs_add_le D (W n ω)]
  · intro n
    unfold rightHeldShiftScore
    have hm (i : ℕ) := (s.law i).aemeasurable
    have hr : ∀ i, AEMeasurable (fun ω ↦ rightRem (a,b+v/rate n,c) (s.obs i ω)) P :=
      fun i ↦ (rightRem_measurable _).comp_aemeasurable (hm i)
    fun_prop

/-- Held lower endpoint and mode, free upper endpoint. -/
def HeldRightFits (s : IIDSample P (law (a,b,c))) (m : EstimatorSequence Ω ℝ) : Prop :=
  Tendsto (fun n : ℕ ↦ P {ω | ¬ (c≤m.estimate n ω ∧ IsMaxOn
    (fun t ↦ likelihood (fun i : Fin n ↦ s.obs i ω) (a,t,c)) (Ici c) (m.estimate n ω))}) atTop (𝓝 0)

private theorem gaussian_shift_tail (k : ℝ) (hk : 0<k) (v : ℝ) :
    (gaussianReal (-k*v) k.toNNReal).real (Ioi 0)=
      (gaussianReal 0 k⁻¹.toNNReal).real (Ioi v) := by
  let f : ℝ→ℝ := fun z ↦ v+k⁻¹*z
  have hmap : (gaussianReal (-k*v) k.toNNReal).map f = gaussianReal 0 k⁻¹.toNNReal := by
    have he : f=(fun x : ℝ ↦ x+v) ∘ (fun x : ℝ ↦ k⁻¹*x) := by funext x; dsimp [f]; ring
    rw [he,← Measure.map_map (by fun_prop) (by fun_prop),gaussianReal_map_const_mul,
      gaussianReal_map_add_const]
    have hm : k⁻¹*(-k*v)+v=0 := by field_simp; ring
    rw [hm]
    congr 1
    apply NNReal.eq
    simp [Real.toNNReal_of_nonneg hk.le,Real.toNNReal_of_nonneg (inv_nonneg.mpr hk.le)]
    field_simp
  rw [← hmap,map_measureReal_apply (by unfold f; fun_prop) measurableSet_Ioi]
  congr 1
  ext z
  change 0<z ↔ v<v+k⁻¹*z
  rw [lt_add_iff_pos_right,mul_pos_iff_of_pos_left (inv_pos.mpr hk)]

/-- Every globally maximizing sequence in this held slice has the
critical Gaussian endpoint limit. The exact scalar crossing removes
the need for any assumed local rate of the maximizer. -/
theorem held_right_mle_limit (ha : a<c) (hb : c<b)
    (s : IIDSample P (law (a,b,c))) (m : EstimatorSequence Ω ℝ)
    (hm : HeldRightFits s m) :
    TendstoInDistribution (fun n ω ↦ rate n*(m.estimate n ω-b))
      atTop id (fun _ ↦ P) (gaussianReal 0 ((b-a)*(b-c)).toNNReal) := by
  let k := 1/((b-a)*(b-c))
  have hk : 0<k := div_pos one_pos (mul_pos (sub_pos.mpr (ha.trans hb)) (sub_pos.mpr hb))
  have hkinv : k⁻¹=(b-a)*(b-c) := by simp [k,one_div]
  apply Threshold.distribution_of_tails
    (fun n ↦ ((m.measurable_estimate n).sub_const b |>.const_mul _).aemeasurable)
  intro v
  have hscore : TendstoInDistribution (rightHeldShiftScore s v) atTop id (fun _ ↦ P) (gaussianReal (-k*v) k.toNNReal) := rightHeldShiftScore_limit ha hb s v
  let := nullSingletonClass_gaussianReal (μ := -k*v) (show k.toNNReal≠0 from (Real.toNNReal_pos.mpr hk).ne')
  have hnull : (gaussianReal (-k*v) k.toNNReal) (frontier (Ioi (0:ℝ)))=0 := by
    rw [frontier_Ioi,measure_singleton]
  have hdist : Tendsto (fun n ↦ P.real {ω | 0<rightHeldShiftScore s v n ω})
      atTop (𝓝 ((gaussianReal (-k*v) k.toNNReal).real (Ioi 0))) := by
    have hh := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto'
      hscore.tendsto (E:=Ioi (0:ℝ)) (by simpa only [ProbabilityMeasure.coe_mk,Measure.map_id] using hnull)
    simp only [ProbabilityMeasure.coe_mk,Measure.map_id] at hh
    have ht := (ENNReal.continuousAt_toReal (measure_ne_top (gaussianReal (-k*v) k.toNNReal) _)).tendsto.comp hh
    refine ht.congr fun n ↦ ?_
    change ((P.map (rightHeldShiftScore s v n)) (Ioi (0:ℝ))).toReal = _
    rw [Measure.map_apply_of_aemeasurable (hscore.forall_aemeasurable n) measurableSet_Ioi]
    rfl
  rw [gaussian_shift_tail k hk v,hkinv] at hdist
  let Bad (n : ℕ) : Set Ω := {ω | ¬ (c≤m.estimate n ω ∧ IsMaxOn
      (fun t ↦ likelihood (fun i : Fin n ↦ s.obs i ω) (a,t,c)) (Ici c) (m.estimate n ω))}
  let F (n : ℕ) : Set Ω := {ω | ∃ i : Fin n, b-s.obs i ω≤(|v|+1)/rate n}
  have hbad : Tendsto (fun n ↦ P.real (Bad n)) atTop (𝓝 0) := by
    have h := (ENNReal.continuousAt_toReal (by simp : (0:ℝ≥0∞)≠⊤)).tendsto.comp hm
    simpa [Bad,measureReal_def,Function.comp_def] using h
  have hF : Tendsto (fun n ↦ P.real (F n)) atTop (𝓝 0) := by
    let := law_probability (p:=(0,b-a,b-c)) (sub_pos.mpr hb) (show b-c<b-a by linarith)
    exact Edge.Gaussian.critical_clearance (zero_left_edge (sub_pos.mpr hb) (by linarith))
      (rightSample s) (|v|+1) (by positivity)
  let D (n : ℕ) := P.real (Bad n)+P.real (F n)
  have hD : Tendsto D atTop (𝓝 0) := by simpa [D] using hbad.add hF
  let A (n : ℕ) : Set Ω := {ω | v<rate n*(m.estimate n ω-b)}
  let B (n : ℕ) : Set Ω := {ω | 0<rightHeldShiftScore s v n ω}
  have hsupp : ∀ᵐ ω ∂P, ∀ i : ℕ,a<s.obs i ω ∧ s.obs i ω<b := by
    rw [ae_all_iff]
    intro i
    exact ((s.law i).ae_iff (p:=fun x : ℝ ↦ a<x ∧ x<b) (by fun_prop)).mpr (law_support (p:=(a,b,c)) ha hb)
  have hv : Tendsto (fun n ↦ v/rate n) atTop (𝓝 0) := by
    simpa [div_eq_mul_inv,rate,criticalRate] using criticalRate_atTop.inv_tendsto_atTop.const_mul v
  have hcmp : ∀ᶠ n in atTop, ∀ᵐ ω ∂P, ω∉Bad n → ω∉F n → (ω∈A n ↔ ω∈B n) := by
    filter_upwards [eventually_gt_atTop (1:ℕ),hv.eventually (Ioi_mem_nhds (show c-b<0 by linarith))] with n hn hvn
    filter_upwards [hsupp] with ω hω
    intro hfit hfeas
    have hfit' : c≤m.estimate n ω ∧ IsMaxOn
      (fun t ↦ likelihood (fun i : Fin n ↦ s.obs i ω) (a,t,c)) (Ici c) (m.estimate n ω) :=
      not_not.mp hfit
    have ht : c<b+v/rate n := by linarith
    have hr : 0<rate n := Real.sqrt_pos.mpr (mul_pos (by positivity) (Real.log_pos (by exact_mod_cast hn)))
    have hxt (i : Fin n) : s.obs i ω<b+v/rate n := by
      have hh : (|v|+1)/rate n<b-s.obs i ω :=
        lt_of_not_ge (fun hi ↦ hfeas ⟨i,hi⟩)
      have h := (div_le_div_of_nonneg_right (show -v≤|v|+1 by linarith [neg_abs_le v]) hr.le)
      rw [neg_div] at h
      linarith
    have hc := heldRight_tail (show 0<n by omega) ha hb _ (fun i ↦ hω i) hfit'.1 hfit'.2 ht hxt
    have hscoreeq := heldRightScore_eq ha ht (fun i : Fin n ↦ s.obs i ω) hxt
    have he : heldRightScore a c (fun i : Fin n ↦ s.obs i ω) (b+v/rate n)=
        (b+v/rate n-c)*rate n*rightHeldShiftScore s v n ω := by
      rw [hscoreeq,rightHeldShiftScore,Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ ((b+v/rate n-s.obs i ω)⁻¹-rightRem (a,b+v/rate n,c) (s.obs i ω))) n]
      field_simp
    change v<rate n*(m.estimate n ω-b) ↔ 0<rightHeldShiftScore s v n ω
    rw [show v<rate n*(m.estimate n ω-b) ↔ b+v/rate n<m.estimate n ω by
      rw [mul_comm (rate n),← div_lt_iff₀ hr]; constructor <;> intro h <;> linarith, hc, he,
      mul_pos_iff_of_pos_left (mul_pos (sub_pos.mpr ht) hr)]
  have hbounds : ∀ᶠ n in atTop, P.real (B n)-D n≤P.real (A n) ∧
      P.real (A n)≤P.real (B n)+D n := by
    filter_upwards [hcmp] with n hn
    have hAB : A n ≤ᵐ[P] B n ∪ (Bad n ∪ F n) := by
      filter_upwards [hn] with ω hw
      intro h
      by_contra hnot
      exact hnot (Or.inl ((hw (fun h ↦ hnot (Or.inr (Or.inl h))) (fun h ↦ hnot (Or.inr (Or.inr h)))).mp h))
    have hBA : B n ≤ᵐ[P] A n ∪ (Bad n ∪ F n) := by
      filter_upwards [hn] with ω hw
      intro h
      by_contra hnot
      exact hnot (Or.inl ((hw (fun h ↦ hnot (Or.inr (Or.inl h))) (fun h ↦ hnot (Or.inr (Or.inr h)))).mpr h))
    have hup : P.real (A n)≤P.real (B n)+D n :=
      (ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono_ae hAB)).trans
        ((measureReal_union_le _ _).trans (add_le_add_right (measureReal_union_le _ _) _))
    have hlo : P.real (B n)≤P.real (A n)+D n :=
      (ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono_ae hBA)).trans
        ((measureReal_union_le _ _).trans (add_le_add_right (measureReal_union_le _ _) _))
    exact ⟨by linarith, hup⟩
  change Tendsto (fun n ↦ P.real (A n)) atTop _
  exact tendsto_of_tendsto_of_tendsto_of_le_of_le'
    (by simpa [B] using hdist.sub hD) (by simpa [B] using hdist.add hD)
    (hbounds.mono fun n h ↦ h.1) (hbounds.mono fun n h ↦ h.2)

/-- Held upper endpoint and mode, free lower endpoint. -/
def HeldLeftFits (s : IIDSample P (law (a,b,c))) (m : EstimatorSequence Ω ℝ) : Prop :=
  Tendsto (fun n : ℕ ↦ P {ω | ¬ (m.estimate n ω≤c ∧ IsMaxOn
    (fun t ↦ likelihood (fun i : Fin n ↦ s.obs i ω) (t,b,c)) (Iic c) (m.estimate n ω))}) atTop (𝓝 0)

theorem held_left_mle_limit (ha : a<c) (hb : c<b)
    (s : IIDSample P (law (a,b,c))) (m : EstimatorSequence Ω ℝ)
    (hm : HeldLeftFits s m) :
    TendstoInDistribution (fun n ω ↦ rate n*(m.estimate n ω-a))
      atTop id (fun _ ↦ P) (gaussianReal 0 ((b-a)*(c-a)).toNNReal) := by
  let m' : EstimatorSequence Ω ℝ := ⟨fun n ω ↦ -(m.estimate n ω),fun n ↦ (m.measurable_estimate n).neg⟩
  let s' := negSample s
  have hf : HeldRightFits s' m' := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro ω hw hfit
    apply hw
    have hme : -c≤m'.estimate n ω := by dsimp [m']; linarith [hfit.1]
    refine ⟨hme,?_⟩
    intro t ht
    have ht' : -t∈Iic c := by change -c≤t at ht; change -t≤c; linarith
    have h := hfit.2 ht'
    have he (r : ℝ) : likelihood (fun i : Fin n ↦ s'.obs i ω) (-b,r,-c) =
        likelihood (fun i : Fin n ↦ s.obs i ω) (-r,b,c) := by
      unfold likelihood
      apply Finset.prod_congr rfl
      intro i _
      change density (-b,r,-c) (-s.obs i ω)=_
      simpa using density_neg (-r) b c (s.obs i ω)
    change likelihood (fun i : Fin n ↦ s'.obs i ω) (-b,t,-c) ≤ likelihood (fun i : Fin n ↦ s'.obs i ω) (-b,m'.estimate n ω,-c)
    rw [he,he]
    simpa [m'] using h
  have h := (held_right_mle_limit (a:=-b) (b:=-a) (c:=-c) (by linarith) (by linarith) s' m' hf).continuous_comp
    (g:=Neg.neg) continuous_neg
  have hmap : (gaussianReal 0 ((-a- -b)*(-a- -c)).toNNReal).map Neg.neg =
      gaussianReal 0 ((b-a)*(c-a)).toNNReal := by
    rw [show (Neg.neg : ℝ→ℝ)=fun z ↦ (-1)*z by funext z; ring,gaussianReal_map_const_mul]
    norm_num
    congr 1
    ring_nf
  have h' : TendstoInDistribution (fun n ω ↦ -(rate n*(m'.estimate n ω- -a)))
      atTop id (fun _ ↦ P) (gaussianReal 0 ((b-a)*(c-a)).toNNReal) :=
    ⟨h.forall_aemeasurable,aemeasurable_id,by simpa only [Function.comp_def,id_eq,Measure.map_id,hmap] using h.tendsto⟩
  exact h'.congr (fun n ↦ ae_of_all _ fun ω ↦ by dsimp [m']; ring)
    (ae_of_all _ fun _ ↦ rfl)

end Asymptotics.Endpoint.Triang
end
