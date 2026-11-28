module

public import UnivariateML.Family.AE2BetaPrime
public import UnivariateML.Family.AE3LomaxTies
public import UnivariateML.Family.BPHeld
public import UnivariateML.Family.BPJoint
public import UnivariateML.Generic.AE6Counts
public import UnivariateML.Generic.AE6Compete
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic

set_option linter.style.header false

/-!
# Fixed-count beta-prime attainment and finite uniqueness

## Deviations

The joined statements retain the weak face-height comparison for attainment.
They include the held-unit Lomax witnesses and strict separation from
the compatible optimized faces off null sets. The exact all-free four-way
crossing is open here.
-/

@[expose] public section

namespace UnivariateML.AE9BetaPrime

open Set MeasureTheory Real UnivariateML.Transfer

noncomputable section

variable {n : ℕ}

private theorem height (w : Fin n → ℕ) (x : Fin n → ℝ)
    (hx : ∀ i, 0 < x i) (a b : ℝ) {s : ℝ} (hs : 0 < s) :
    AE2BetaPrime.likelihood id w (a, b, s) x =
      BetaPrime.logLik (AE5Lomax.expanded w x) s (a, b) := by
  unfold BetaPrime.logLik
  rw [AE6Counts.sum_expanded w x
    (fun t ↦ (a - 1) * log (t / s) - log s -
      (a + b) * log (1 + t / s) - Beta.logBeta (a, b))]
  unfold AE2BetaPrime.likelihood
  apply Finset.sum_congr rfl
  intro i _
  rw [log_div (hx i).ne' hs.ne',
    show 1 + x i / s = (x i + s) / s by field_simp; ring,
    log_div (add_pos (hx i) hs).ne' hs.ne']
  ring

private theorem unit_height (x : Fin n → ℝ)
    (hx : ∀ i, 0 < x i) (a b : ℝ) {s : ℝ} (hs : 0 < s) :
    AE2BetaPrime.likelihood id (fun _ ↦ 1) (a,b,s) x = BetaPrime.logLik x s (a,b) := by
  unfold AE2BetaPrime.likelihood BetaPrime.logLik
  apply Finset.sum_congr rfl
  intro i _
  rw [Nat.cast_one, one_mul, log_div (hx i).ne' hs.ne',
    show 1 + x i / s = (x i + s) / s by field_simp; ring,
    log_div (add_pos (hx i) hs).ne' hs.ne']
  ring

private theorem crossing_pos {a : ℝ} (ha : 0 < a) (i : Fin 21) :
    0 < AE3LomaxTies.crossingSample a i := by
  unfold AE3LomaxTies.crossingSample
  split
  · exact ha
  · split <;> norm_num

private theorem recipScale_bij :
    BijOn (fun v : ℝ × ℝ ↦ (v.1,v.2⁻¹)) Beta.domain Lomax.domain := by
  refine ⟨fun v hv ↦ ⟨hv.1,inv_pos.mpr hv.2⟩, ?_, ?_⟩
  · intro v _ q _ h
    have ha := congrArg (fun a : ℝ × ℝ ↦ a.1) h
    have hb := congrArg (fun a : ℝ × ℝ ↦ a.2⁻¹) h
    exact Prod.ext ha (by simpa only [inv_inv] using hb)
  · intro v hv
    exact ⟨(v.1,v.2⁻¹), ⟨hv.1,inv_pos.mpr hv.2⟩, Prod.ext rfl (inv_inv _)⟩

private theorem first_crossing :
    ∃ a ∈ Ioo ((2 : ℝ)^512)⁻¹ ((2 : ℝ)^32)⁻¹,
      let x := AE3LomaxTies.crossingSample a
      let L := fun v : ℝ × ℝ ↦ BetaPrime.logLik x v.2 (1,v.1)
      ∃ p q : ℝ × ℝ, p ≠ q ∧ {v ∈ Beta.domain | IsMaxOn L Beta.domain v} = {p,q} := by
  obtain ⟨a,ha,p,q,hpq,H⟩ := AE3LomaxTies.betapr_held_shape1_unit_tie
  let x := AE3LomaxTies.crossingSample a
  have hx (i : Fin 21) : 0 < x i := crossing_pos ((by positivity : 0 < ((2 : ℝ)^512)⁻¹).trans ha.1) i
  let K := fun v : ℝ × ℝ ↦
    AE2BetaPrime.likelihood (fun z : ℝ × ℝ ↦ (1,z.1,z.2⁻¹)) (fun _ ↦ 1) v x
  let L := fun v : ℝ × ℝ ↦ BetaPrime.logLik x v.2 (1,v.1)
  let T := fun v : ℝ × ℝ ↦ (v.1,v.2⁻¹)
  have b : BijOn T {v ∈ Beta.domain | IsMaxOn L Beta.domain v}
      {v ∈ Lomax.domain | IsMaxOn K Lomax.domain v} := by
    apply Transfer.bijOn_maximizers (c := 0) recipScale_bij
    intro v hv
    have E := (unit_height x hx 1 v.1 hv.2).symm
    change BetaPrime.logLik x v.2 (1,v.1) =
      AE2BetaPrime.likelihood id (fun _ ↦ 1) (1,v.1,(v.2⁻¹)⁻¹) x + 0
    rwa [inv_inv,add_zero]
  have H' : {v ∈ Lomax.domain | IsMaxOn K Lomax.domain v} = {p,q} := H
  rw [H'] at b
  obtain ⟨p',hp',eqp⟩ := b.surjOn (show p ∈ ({p,q} : Set (ℝ × ℝ)) by simp)
  obtain ⟨q',hq',eqq⟩ := b.surjOn (show q ∈ ({p,q} : Set (ℝ × ℝ)) by simp)
  refine ⟨a,ha,p',q',?_,?_⟩
  · intro e
    have hh : p = q := eqp.symm.trans ((congrArg T e).trans eqq)
    exact hpq.ne (congrArg Prod.snd hh)
  · ext v
    constructor
    · intro hv
      have h := b.mapsTo hv
      rcases (show T v = p ∨ T v = q by simpa using h) with h | h
      · exact mem_insert_iff.mpr (Or.inl (b.injOn hv hp' (h.trans eqp.symm)))
      · exact mem_insert_of_mem _ (mem_singleton_iff.mpr (b.injOn hv hq' (h.trans eqq.symm)))
    · intro hv
      rcases (show v = p' ∨ v = q' by simpa using hv) with rfl | rfl
      · exact hp'
      · exact hq'

private theorem second_crossing :
    ∃ a ∈ Ioo ((2 : ℝ)^512)⁻¹ ((2 : ℝ)^32)⁻¹,
      let x := fun i ↦ (AE3LomaxTies.crossingSample a i)⁻¹
      let L := fun v : ℝ × ℝ ↦ BetaPrime.logLik x v.2 (v.1,1)
      ∃ p q : ℝ × ℝ, p ≠ q ∧ {v ∈ Beta.domain | IsMaxOn L Beta.domain v} = {p,q} := by
  obtain ⟨a,ha,p,q,hpq,H⟩ := AE3LomaxTies.betapr_held_shape2_unit_tie
  let x := fun i ↦ (AE3LomaxTies.crossingSample a i)⁻¹
  have hx (i : Fin 21) : 0 < x i :=
    inv_pos.mpr (crossing_pos ((by positivity : 0 < ((2 : ℝ)^512)⁻¹).trans ha.1) i)
  let K := fun v : ℝ × ℝ ↦
    AE2BetaPrime.likelihood (fun z : ℝ × ℝ ↦ (z.1,1,z.2)) (fun _ ↦ 1) v x
  let L := fun v : ℝ × ℝ ↦ BetaPrime.logLik x v.2 (v.1,1)
  have E (v : ℝ × ℝ) (hv : v ∈ Beta.domain) : K v = L v := unit_height x hx v.1 1 hv.2
  have e : {v ∈ Beta.domain | IsMaxOn L Beta.domain v} =
      {v ∈ Lomax.domain | IsMaxOn K Lomax.domain v} := by
    ext v
    constructor
    · rintro ⟨hv,hm⟩
      refine ⟨hv, fun r hr ↦ ?_⟩
      change K r ≤ K v
      rw [E r hr,E v hv]
      exact hm hr
    · rintro ⟨hv,hm⟩
      refine ⟨hv, fun r hr ↦ ?_⟩
      have h : K r ≤ K v := hm hr
      rwa [E r hr,E v hv] at h
  exact ⟨a,ha,p,q,fun h ↦ hpq.ne (congrArg Prod.snd h),e.trans H⟩

private def physical : Set (ℝ × ℝ × ℝ) := Ioi 0 ×ˢ (Ioi 0 ×ˢ Ioi 0)

private def decode (v : ℝ × ℝ × ℝ) : ℝ × ℝ × ℝ :=
  (v.2.1 / (1 - v.1), v.2.1 / v.1, exp v.2.2 * (1 - v.1) / v.1)

private def encode (v : ℝ × ℝ × ℝ) : ℝ × ℝ × ℝ :=
  (v.1 / (v.1 + v.2.1), v.1 * v.2.1 / (v.1 + v.2.1), log (v.2.2 * v.1 / v.2.1))

private theorem decode_mem {q : ℝ × ℝ × ℝ} (hq : q ∈ BPJoint.domain) :
    decode q ∈ physical := by
  rcases hq with ⟨⟨h0, h1⟩, hk, _⟩
  exact ⟨div_pos hk (sub_pos.mpr h1), div_pos hk h0,
    div_pos (mul_pos (exp_pos _) (sub_pos.mpr h1)) h0⟩

private theorem encode_mem {p : ℝ × ℝ × ℝ} (hp : p ∈ physical) :
    encode p ∈ BPJoint.domain := by
  rcases hp with ⟨ha, hb, hs⟩
  have h : 0 < p.1 + p.2.1 := add_pos ha hb
  exact ⟨⟨div_pos ha h, (div_lt_one h).mpr (lt_add_of_pos_right _ hb)⟩,
    div_pos (mul_pos ha hb) h, trivial⟩

private theorem decode_encode {p : ℝ × ℝ × ℝ} (hp : p ∈ physical) :
    decode (encode p) = p := by
  rcases hp with ⟨ha, hb, hs⟩
  have h : 0 < p.1 + p.2.1 := add_pos ha hb
  have E : 1 - p.1 / (p.1 + p.2.1) = p.2.1 / (p.1 + p.2.1) := by
    field_simp [h.ne']; ring
  unfold decode encode
  simp only [E, exp_log (div_pos (mul_pos hs ha) hb)]
  refine Prod.ext ?_ (Prod.ext ?_ ?_) <;> dsimp <;>
    field_simp [h.ne', (ne_of_gt ha), (ne_of_gt hb)]

private theorem logGamma_analytic {q : ℝ} (hq : 0 < q) :
    AnalyticAt ℝ (log ∘ Real.Gamma) q := by
  have h : AnalyticAt ℂ Complex.Gamma (q : ℂ) := by
    apply Complex.analyticAt_iff_eventually_differentiableAt.mpr
    filter_upwards [Complex.continuous_re.continuousAt (Ioi_mem_nhds
      (show 0 < (q : ℂ).re from hq))] with z hz
    apply Complex.differentiableAt_Gamma
    intro k hk
    have h := congrArg Complex.re hk
    simp only [Complex.neg_re, Complex.natCast_re] at h
    exact (not_lt_of_ge (show z.re ≤ 0 by rw [h]; exact neg_nonpos.mpr (Nat.cast_nonneg k))) hz
  exact h.re_ofReal.log (Gamma_pos_of_pos hq)

private def physicalKernel (z : (ℝ × ℝ × ℝ) × ℝ) :=
  let (a,b,s) := z.1
  b * log s - Beta.logBeta (a,b) + (a-1) * log z.2 - (a+b) * log (z.2+s)

private theorem physicalKernel_analytic :
    AnalyticOnNhd ℝ physicalKernel (physical ×ˢ Ioi 0) := by
  intro z hz
  have ha : 0 < z.1.1 := hz.1.1
  have hb : 0 < z.1.2.1 := hz.1.2.1
  have hs : 0 < z.1.2.2 := hz.1.2.2
  have hx : 0 < z.2 := hz.2
  have A : AnalyticAt ℝ (fun q : (ℝ × ℝ × ℝ) × ℝ ↦ q.1.1) z :=
    analyticAt_fst.comp analyticAt_fst
  have B : AnalyticAt ℝ (fun q : (ℝ × ℝ × ℝ) × ℝ ↦ q.1.2.1) z :=
    analyticAt_fst.comp (analyticAt_snd.comp analyticAt_fst)
  have S : AnalyticAt ℝ (fun q : (ℝ × ℝ × ℝ) × ℝ ↦ q.1.2.2) z :=
    analyticAt_snd.comp (analyticAt_snd.comp analyticAt_fst)
  have X : AnalyticAt ℝ (fun q : (ℝ × ℝ × ℝ) × ℝ ↦ q.2) z := analyticAt_snd
  have L₁ : AnalyticAt ℝ (fun q : (ℝ × ℝ × ℝ) × ℝ ↦ log q.1.2.2) z :=
    (analyticAt_log hs).comp (f := fun q ↦ q.1.2.2) (x := z) S
  have L₂ : AnalyticAt ℝ (fun q : (ℝ × ℝ × ℝ) × ℝ ↦ log q.2) z :=
    (analyticAt_log hx).comp (f := fun q ↦ q.2) (x := z) X
  have L₃ : AnalyticAt ℝ (fun q : (ℝ × ℝ × ℝ) × ℝ ↦ log (q.2+q.1.2.2)) z :=
    (analyticAt_log (add_pos hx hs)).comp (f := fun q ↦ q.2+q.1.2.2) (x := z) (X.add S)
  have G₁ := (logGamma_analytic ha).comp (f := fun q ↦ q.1.1) (x := z) A
  have G₂ := (logGamma_analytic hb).comp (f := fun q ↦ q.1.2.1) (x := z) B
  have G₃ := (logGamma_analytic (add_pos ha hb)).comp
    (f := fun q ↦ q.1.1+q.1.2.1) (x := z) (A.add B)
  have hn : AnalyticAt ℝ (fun q : (ℝ × ℝ × ℝ) × ℝ ↦ Beta.logBeta (q.1.1,q.1.2.1)) z := by
    refine ((G₁.add G₂).sub G₃).congr ?_
    have H₁ := A.continuousAt
    have H₂ := B.continuousAt
    filter_upwards [continuousAt_const.eventually_lt H₁ ha, continuousAt_const.eventually_lt H₂ hb]
      with q hq hq'
    simp only [Beta.logBeta, Beta.normalizer, Function.comp_apply, Pi.sub_apply, Pi.add_apply]
    rw [log_div (mul_ne_zero (Gamma_pos_of_pos hq).ne' (Gamma_pos_of_pos hq').ne')
      (Gamma_pos_of_pos (add_pos hq hq')).ne',
      log_mul (Gamma_pos_of_pos hq).ne' (Gamma_pos_of_pos hq').ne']
  exact ((((B.mul L₁).sub hn).add ((A.sub analyticAt_const).mul L₂)).sub ((A.add B).mul L₃))

private def gammaKernel (inv : Bool) (z : (ℝ × ℝ) × ℝ) : ℝ :=
  z.1.1 * log z.1.2 - log (Real.Gamma z.1.1) +
    (if inv then -(z.1.1 + 1) else z.1.1 - 1) * log z.2 -
    z.1.2 * (if inv then z.2⁻¹ else z.2)

private theorem gammaKernel_analytic (inv : Bool) :
    AnalyticOnNhd ℝ (gammaKernel inv) (Gamma.domain ×ˢ Ioi 0) := by
  intro z hz
  have ha : 0 < z.1.1 := hz.1.1
  have hr : 0 < z.1.2 := hz.1.2
  have hx : 0 < z.2 := hz.2
  have A : AnalyticAt ℝ (fun z : (ℝ × ℝ) × ℝ ↦ z.1.1) z := analyticAt_fst.comp analyticAt_fst
  have R : AnalyticAt ℝ (fun z : (ℝ × ℝ) × ℝ ↦ z.1.2) z := analyticAt_snd.comp analyticAt_fst
  have X : AnalyticAt ℝ (fun z : (ℝ × ℝ) × ℝ ↦ z.2) z := analyticAt_snd
  have Lr := (analyticAt_log hr).comp (f := fun q ↦ q.1.2) (x := z) R
  have Lx := (analyticAt_log hx).comp (f := fun q ↦ q.2) (x := z) X
  have G := (logGamma_analytic ha).comp (f := fun q ↦ q.1.1) (x := z) A
  cases inv
  · exact (((A.mul Lr).sub G).add ((A.sub analyticAt_const).mul Lx)).sub (R.mul X)
  · exact (((A.mul Lr).sub G).add ((A.add analyticAt_const).neg.mul Lx)).sub
      (R.mul (X.inv hx.ne'))

private theorem score_of_deriv {P : Type*} [NormedAddCommGroup P] [NormedSpace ℝ P]
    {f : P × ℝ → ℝ} {p : P} {t d : ℝ}
    (h : AnalyticAt ℝ f (p,t)) (hd : HasDerivAt (fun s ↦ f (p,s)) d t) :
    AE5Weighted.score f p t = d := by
  have H : HasDerivAt (fun s ↦ f (p,s)) (AE5Weighted.score f p t) t :=
    h.differentiableAt.hasFDerivAt.comp_hasDerivAt t
      ((hasDerivAt_const t p).prodMk (hasDerivAt_id t))
  exact H.unique hd

private theorem physical_score (p : ℝ × ℝ × ℝ) (hp : p ∈ physical) {t : ℝ} (ht : 0 < t) :
    AE5Weighted.score physicalKernel p t = (p.1-1)/t - (p.1+p.2.1)/(t+p.2.2) := by
  apply score_of_deriv (physicalKernel_analytic _ ⟨hp,ht⟩)
  have h := hasDerivAt_id t
  have h₁ := (h.log ht.ne').const_mul (p.1-1)
  have h₂ := ((h.add_const p.2.2).log (add_pos ht hp.2.2).ne').const_mul (p.1+p.2.1)
  convert (h₁.const_add (p.2.1 * log p.2.2 - Beta.logBeta (p.1,p.2.1))).sub h₂ using 1
  · funext x
    simp only [physicalKernel, Pi.sub_apply, id_eq]
  · simp only [id_eq]
    ring

private theorem gamma_score (inv : Bool) (p : ℝ × ℝ) (hp : p ∈ Gamma.domain) {t : ℝ}
    (ht : 0 < t) :
    AE5Weighted.score (gammaKernel inv) p t =
      if inv then -(p.1+1)/t + p.2/t^2 else (p.1-1)/t - p.2 := by
  apply score_of_deriv (gammaKernel_analytic inv _ ⟨hp,ht⟩)
  let c := p.1 * log p.2 - log (Real.Gamma p.1)
  have h := hasDerivAt_id t
  cases inv
  · convert (((h.log ht.ne').const_mul (p.1-1)).const_add c).sub (h.const_mul p.2) using 1
    · funext x
      simp only [gammaKernel, Bool.false_eq_true, ite_false, id_eq]
      dsimp [c]
    · simp only [id_eq, Bool.false_eq_true, ite_false]
      ring
  · convert (((h.log ht.ne').const_mul (-(p.1+1))).const_add c).sub
      ((h.inv ht.ne').const_mul p.2) using 1
    · funext x
      simp only [gammaKernel, ite_true, id_eq]
      dsimp [c]
    · simp only [id_eq, ite_true]
      ring

private theorem quadratic_three {A B C x y z : ℝ} (hxy : x < y) (hyz : y < z)
    (hx : A*x^2+B*x+C = 0) (hy : A*y^2+B*y+C = 0) (hz : A*z^2+B*z+C = 0) :
    A = 0 ∧ B = 0 ∧ C = 0 := by
  have h₁ : (x-y)*(A*(x+y)+B) = 0 := by linear_combination hx - hy
  have h₂ : (y-z)*(A*(y+z)+B) = 0 := by linear_combination hy - hz
  have h₁ := (mul_eq_zero.mp h₁).resolve_left (sub_ne_zero.mpr hxy.ne)
  have h₂ := (mul_eq_zero.mp h₂).resolve_left (sub_ne_zero.mpr hyz.ne)
  have h₃ : A*(x-z) = 0 := by linear_combination h₁ - h₂
  have hA := (mul_eq_zero.mp h₃).resolve_right (sub_ne_zero.mpr (hxy.trans hyz).ne)
  subst A
  simp only [zero_mul, zero_add] at h₁ hx
  exact ⟨rfl, h₁, by simpa [h₁] using hx⟩

private theorem scores_separate (inv : Bool) (p : ℝ × ℝ × ℝ) (hp : p ∈ physical)
    (q : ℝ × ℝ) (hq : q ∈ Gamma.domain) {x y z : ℝ}
    (hx : 0 < x) (hxy : x < y) (hyz : y < z)
    (h : ∀ t ∈ ({x,y,z} : Set ℝ),
      AE5Weighted.score physicalKernel p t = AE5Weighted.score (gammaKernel inv) q t) :
    False := by
  have hs : 0 < p.2.2 := hp.2.2
  have hr : 0 < q.2 := hq.2
  cases inv
  · have E (t : ℝ) (ht : 0 < t) (hm : t ∈ ({x,y,z} : Set ℝ)) :
        q.2 * t^2 + (p.1-q.1-(p.1+p.2.1)+q.2*p.2.2)*t + (p.1-q.1)*p.2.2 = 0 := by
      have H := h t hm
      rw [physical_score p hp ht, gamma_score false q hq ht] at H
      simp only [Bool.false_eq_true, ite_false] at H
      field_simp [ht.ne', (add_pos ht hs).ne'] at H
      linear_combination H
    exact hr.ne' (quadratic_three hxy hyz (E x hx (by simp)) (E y (hx.trans hxy) (by simp))
      (E z (hx.trans (hxy.trans hyz)) (by simp))).1
  · have E (t : ℝ) (ht : 0 < t) (hm : t ∈ ({x,y,z} : Set ℝ)) :
        (q.1-p.2.1)*t^2 + ((p.1+q.1)*p.2.2-q.2)*t - q.2*p.2.2 = 0 := by
      have H := h t hm
      rw [physical_score p hp ht, gamma_score true q hq ht] at H
      simp only [ite_true] at H
      field_simp [ht.ne', (add_pos ht hs).ne'] at H
      linear_combination H
    exact (neg_ne_zero.mpr (mul_pos hr hs).ne') (quadratic_three hxy hyz
      (E x hx (by simp)) (E y (hx.trans hxy) (by simp))
      (E z (hx.trans (hxy.trans hyz)) (by simp))).2.2

private theorem general_face_no_tie (inv : Bool) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, (∃ i j k, x i < x j ∧ x j < x k) →
      ∀ p q, UniqueAE.Winner (AE3WeightedChart.domain (physical ×ˢ Ioi 0))
        (AE3WeightedChart.likelihood physicalKernel (fun _ ↦ 0) w) x p →
      UniqueAE.Winner (AE3WeightedChart.domain (Gamma.domain ×ˢ Ioi 0))
        (AE3WeightedChart.likelihood (gammaKernel inv) (fun _ ↦ 0) w) x q →
      AE3WeightedChart.likelihood (gammaKernel inv) (fun _ ↦ 0) w q x ≠
        AE3WeightedChart.likelihood physicalKernel (fun _ ↦ 0) w p x := by
  have hp : IsOpen (physical ×ˢ Ioi (0 : ℝ)) :=
    (isOpen_Ioi.prod (isOpen_Ioi.prod isOpen_Ioi)).prod isOpen_Ioi
  have hq : IsOpen (Gamma.domain ×ˢ Ioi (0 : ℝ)) :=
    (isOpen_Ioi.prod isOpen_Ioi).prod isOpen_Ioi
  filter_upwards [AE6Compete.ae_weighted_cross_scores hp physicalKernel_analytic
    hq (gammaKernel_analytic inv) w hw] with x H hlevels p q hP hQ he
  obtain ⟨i,j,k,hij,hjk⟩ := hlevels
  have h := H p q hP hQ he.symm
  apply scores_separate inv p (hP.1 i).1 q (hQ.1 i).1 (hP.1 i).2 hij hjk
  intro t ht
  simp only [mem_insert_iff, mem_singleton_iff] at ht
  rcases ht with rfl | rfl | rfl
  · exact h i
  · exact h j
  · exact h k

private theorem profile_eq (z : Fin n → ℝ) (r : ℝ) (v : ℝ × ℝ)
    (hv : v ∈ Ioi (0 : ℝ) ×ˢ (univ : Set ℝ))
    (hm : IsMaxOn (fun q ↦ BPJoint.completedObjective z (r,q)) (Ioi 0 ×ˢ univ) v) :
    BPJoint.ratioProfile z r = BPJoint.completedObjective z (r,v) := by
  apply IsGreatest.csSup_eq
  exact ⟨⟨v,hv,rfl⟩, by rintro _ ⟨q,hq,rfl⟩; exact hm hq⟩

private theorem face_optimum (inv : Bool) (w : Fin n → ℕ) (hn : 0 < n) (x : Fin n → ℝ)
    (hx : ∀ i, 0 < x i) (v : ℝ × ℝ) (hv : v ∈ Ioi (0 : ℝ) ×ˢ (univ : Set ℝ))
    (hm : IsMaxOn (fun q ↦ BPJoint.completedObjective (AE5Lomax.expanded w x)
      (if inv then 1 else 0,q)) (Ioi 0 ×ˢ univ) v) :
    ∃ p, UniqueAE.Winner (AE3WeightedChart.domain (Gamma.domain ×ˢ Ioi 0))
      (AE3WeightedChart.likelihood (gammaKernel inv) (fun _ ↦ 0) w) x p ∧
      AE3WeightedChart.likelihood (gammaKernel inv) (fun _ ↦ 0) w p x =
        BPJoint.ratioProfile (AE5Lomax.expanded w x) (if inv then 1 else 0) := by
  let z := AE5Lomax.expanded w x
  let r : ℝ := if inv then 1 else 0
  let L := AE3WeightedChart.likelihood (gammaKernel inv) (fun _ ↦ 0) w
  let Q (v : ℝ × ℝ) := (v.1,v.1 / exp (if inv then -v.2 else v.2))
  have Qpos (u : ℝ × ℝ) (hu : 0 < u.1) : Q u ∈ Gamma.domain :=
    ⟨hu,div_pos hu (exp_pos _)⟩
  have eval (u : ℝ × ℝ) : L (Q u) x = BPJoint.completedObjective z (r,u) := by
    have E : L (Q u) x = ∑ j, gammaKernel inv (Q u,z j) := by
      rw [AE6Counts.sum_expanded w x (fun t ↦ gammaKernel inv (Q u,t))]
      simp only [L, AE3WeightedChart.likelihood, zero_add]
    rw [E]
    cases inv
    · simp [r,Q,BPJoint.completedObjective,BPJoint.gammaValue,gammaKernel,Gamma.logDensity]
    · have H : BPJoint.completedObjective z (r,u) = BPJoint.inverseGammaValue z u := by
        norm_num [r,BPJoint.completedObjective]
      rw [H]
      unfold BPJoint.inverseGammaValue BPJoint.gammaValue
      rw [← Finset.sum_sub_distrib]
      apply Finset.sum_congr rfl
      intro j _
      simp only [Q,gammaKernel,ite_true,Gamma.logDensity,log_inv]
      ring
  have E (q : ℝ × ℝ) (hq : q ∈ Gamma.domain) :
      ∃ u ∈ Ioi (0 : ℝ) ×ˢ (univ : Set ℝ), Q u = q := by
    have h : 0 < q.1 / q.2 := div_pos hq.1 hq.2
    let u := (q.1, if inv then -log (q.1/q.2) else log (q.1/q.2))
    have E₁ : q.1 / (q.1/q.2) = q.2 := by field_simp [hq.1.ne', hq.2.ne']
    refine ⟨u,⟨hq.1,trivial⟩, ?_⟩
    refine Prod.ext rfl ?_
    cases inv <;> simpa [u,Q,exp_log h] using E₁
  refine ⟨Q v, ⟨fun i ↦ ⟨Qpos v hv.1,hx i⟩, fun q hq ↦ ?_⟩, ?_⟩
  · let i : Fin n := ⟨0,hn⟩
    obtain ⟨u,hu,rfl⟩ := E q (hq i).1
    change L (Q u) x ≤ L (Q v) x
    rw [eval,eval]
    exact hm hu
  · change L (Q v) x = BPJoint.ratioProfile z r
    rw [eval]
    exact (profile_eq z r v hv hm).symm

private def heldParam (inv : Bool) (a : ℝ) (v : ℝ × ℝ) : ℝ × ℝ × ℝ :=
  if inv then (v.1,a,v.2) else (a,v.1,v.2)

private theorem heldParam_analytic (inv : Bool) (a : ℝ) (z : (ℝ × ℝ) × ℝ) :
    AnalyticAt ℝ (fun q : (ℝ × ℝ) × ℝ ↦ (heldParam inv a q.1,q.2)) z := by
  have A : AnalyticAt ℝ (fun q : (ℝ × ℝ) × ℝ ↦ q.1.1) z := analyticAt_fst.comp analyticAt_fst
  have B : AnalyticAt ℝ (fun q : (ℝ × ℝ) × ℝ ↦ q.1.2) z := analyticAt_snd.comp analyticAt_fst
  cases inv
  · exact (analyticAt_const.prod (A.prod B)).prod analyticAt_snd
  · exact (A.prod (analyticAt_const.prod B)).prod analyticAt_snd

private theorem heldParam_mem (inv : Bool) {a : ℝ} (ha : 0 < a) (v : ℝ × ℝ)
    (hv : v ∈ Beta.domain) : heldParam inv a v ∈ physical := by
  cases inv
  · exact ⟨ha,hv.1,hv.2⟩
  · exact ⟨hv.1,ha,hv.2⟩

private theorem held_face_ne (inv : Bool) {a : ℝ} (ha : 0 < a)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    let z := AE5Lomax.expanded w
    let y := fun (x : Fin n → ℝ) i ↦ if inv then (z x i)⁻¹ else z x i
    let J := fun x ↦ if inv then ∑ i, 2 * log (z x i) else 0
    let G := fun x ↦ (∑ i, Gamma.logDensity a (Gamma.rate (y x) a) (y x i)) - J x
    let L := fun (x : Fin n → ℝ) (p : ℝ × ℝ) ↦
      BetaPrime.logLik (z x) p.2 ((heldParam inv a p).1,(heldParam inv a p).2.1)
    ∀ᵐ x : Fin n → ℝ ∂volume,
      (∀ i, 0 < x i) → (∃ i j k, x i < x j ∧ x j < x k) →
      ∀ p ∈ Beta.domain, IsMaxOn (L x) Beta.domain p → G x ≠ L x p := by
  intro z y J G L
  let T := heldParam inv a
  let U := Beta.domain ×ˢ Ioi (0 : ℝ)
  let V := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
  let f (q : (ℝ × ℝ) × ℝ) := physicalKernel (T q.1,q.2)
  let g (q : ℝ × ℝ) := gammaKernel inv ((a,q.1),q.2)
  have hU : IsOpen U := (isOpen_Ioi.prod isOpen_Ioi).prod isOpen_Ioi
  have hV : IsOpen V := isOpen_Ioi.prod isOpen_Ioi
  have hf : AnalyticOnNhd ℝ f U := by
    intro q hq
    exact (physicalKernel_analytic _ ⟨heldParam_mem inv ha _ hq.1,hq.2⟩).comp
      (x := q) (heldParam_analytic inv a q)
  have hg : AnalyticOnNhd ℝ g V := by
    intro q hq
    have H : AnalyticAt ℝ (fun v : ℝ × ℝ ↦ ((a,v.1),v.2)) q :=
      (analyticAt_const.prod analyticAt_fst).prod analyticAt_snd
    exact (gammaKernel_analytic inv ((a,q.1),q.2) ⟨⟨ha,hq.1⟩,hq.2⟩).comp (x := q) H
  have sf (p : ℝ × ℝ) (hp : p ∈ Beta.domain) {t : ℝ} (ht : 0 < t) :
      AE5Weighted.score f p t = AE5Weighted.score physicalKernel (T p) t := by
    apply score_of_deriv (hf _ ⟨hp,ht⟩)
    change HasDerivAt (fun u ↦ physicalKernel (T p,u)) _ t
    have h := (physicalKernel_analytic (T p,t) ⟨heldParam_mem inv ha p hp,ht⟩).differentiableAt
    exact h.hasFDerivAt.comp_hasDerivAt t ((hasDerivAt_const t (T p)).prodMk (hasDerivAt_id t))
  have sg (r : ℝ) (hr : 0 < r) {t : ℝ} (ht : 0 < t) :
      AE5Weighted.score g r t = AE5Weighted.score (gammaKernel inv) (a,r) t := by
    apply score_of_deriv (hg _ ⟨hr,ht⟩)
    change HasDerivAt (fun u ↦ gammaKernel inv ((a,r),u)) _ t
    exact (gammaKernel_analytic inv ((a,r),t) ⟨⟨ha,hr⟩,ht⟩).differentiableAt.hasFDerivAt.comp_hasDerivAt t
      ((hasDerivAt_const t (a,r)).prodMk (hasDerivAt_id t))
  filter_upwards [AE6Compete.ae_weighted_cross_scores hU hf hV hg w hw]
    with x H hx hlevels p hp hm he
  let K := AE3WeightedChart.likelihood f (fun _ ↦ 0) w
  let B := AE3WeightedChart.likelihood g (fun _ ↦ 0) w
  have EF (q : ℝ × ℝ) (hq : q ∈ Beta.domain) : K q x = L x q := by
    have h := height w x hx (T q).1 (T q).2.1 (show 0 < (T q).2.2 from (heldParam_mem inv ha q hq).2.2)
    cases inv <;> simpa only [K,f,T,heldParam,ite_true,ite_false,Bool.false_eq_true,
      AE3WeightedChart.likelihood,zero_add,physicalKernel,AE2BetaPrime.likelihood,id_eq,L] using h
  have wp : UniqueAE.Winner (AE3WeightedChart.domain U) K x p := by
    refine ⟨fun i ↦ ⟨hp,hx i⟩, fun q hq ↦ ?_⟩
    have hq' : q ∈ Beta.domain := (hq ⟨0,hn⟩).1
    rw [EF q hq',EF p hp]
    exact hm hq'
  let r := Gamma.rate (y x) a
  have hy (i) : 0 < y x i := by
    cases inv
    · exact hx _
    · exact inv_pos.mpr (hx _)
  have hN := AE6Counts.expanded_card_pos hw hn
  have rbest := Gamma.heldShape hN hy ha
  have EG (q : ℝ) : B q x = (∑ j, Gamma.logDensity a q (y x j)) - J x := by
    have E : B q x = ∑ j, gammaKernel inv ((a,q),z x j) := by
      rw [AE6Counts.sum_expanded w x (fun t ↦ gammaKernel inv ((a,q),t))]
      simp only [B,g,AE3WeightedChart.likelihood,zero_add]
    rw [E]
    cases inv
    · simp [y,J,gammaKernel,Gamma.logDensity]
    · have H : J x = ∑ j, 2*log (z x j) := rfl
      rw [H,← Finset.sum_sub_distrib]
      apply Finset.sum_congr rfl
      intro j _
      simp only [y,ite_true,gammaKernel,Gamma.logDensity,log_inv]
      ring
  have wq : UniqueAE.Winner (AE3WeightedChart.domain V) B x r := by
    refine ⟨fun i ↦ ⟨rbest.1,hx i⟩, fun q hq ↦ ?_⟩
    have hq' : 0 < q := (hq ⟨0,hn⟩).1
    rw [EG q, EG r]
    apply sub_le_sub_right
    have hb : Gamma.logLik (y x) a q ≤ Gamma.logLik (y x) a r := by
      by_cases h : q = r
      · rw [h]
      · exact (rbest.2 q hq' h).le
    rw [Gamma.logLik_eq_avg hN, Gamma.logLik_eq_avg hN] at hb
    unfold Gamma.avg at hb
    exact (div_le_div_iff_of_pos_right (by exact_mod_cast hN : 0 < (Fintype.card (Σ i, Fin (w i)) : ℝ))).mp hb
  have ht : K p x = B r x := by
    rw [EF p hp,EG r]
    exact he.symm
  obtain ⟨i,j,k,hij,hjk⟩ := hlevels
  have eq := H p r wp wq ht
  refine scores_separate inv (T p) (heldParam_mem inv ha p hp) (a,r) ⟨ha,rbest.1⟩
    (hx i) hij hjk ?_
  intro t ht
  simp only [mem_insert_iff,mem_singleton_iff] at ht
  rcases ht with rfl | rfl | rfl
  · exact (sf p hp (hx i)).symm.trans ((eq i).trans (sg r rbest.1 (hx i)))
  · exact (sf p hp (hx j)).symm.trans ((eq j).trans (sg r rbest.1 (hx j)))
  · exact (sf p hp (hx k)).symm.trans ((eq k).trans (sg r rbest.1 (hx k)))

/-- At a held positive shape, the finite stationary profile decides attainment
against its compatible face, and attaining strata with three levels are a.e.
singletons. -/
theorem held_shape1 (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    {a : ℝ} (ha : 0 < a) :
    let L := fun (x : Fin n → ℝ) (v : ℝ × ℝ) ↦
      BetaPrime.logLik (AE5Lomax.expanded w x) v.2 (a, v.1)
    (∀ x, (∀ i, 0 < x i) →
      let z := AE5Lomax.expanded w x
      let G := ∑ i, Gamma.logDensity a (Gamma.rate z a) (z i)
      ∃ s : ℝ → ℝ, AnalyticOnNhd ℝ s (Ioi 0) ∧
        (∀ q > 0, 0 < s q ∧ IsMaxOn (fun t ↦ L x (q, t)) (Ioi 0) (s q)) ∧
        let P := fun q ↦ L x (q, s q)
        let C := {q | 0 < q ∧ deriv P q = 0}
        C.Finite ∧ ((∃ v ∈ Beta.domain, IsMaxOn (L x) Beta.domain v) ↔
          ∃ q ∈ C, G ≤ P q)) ∧
    ((∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      (∃ i j k, x i < x j ∧ x j < x k) →
      (((∃! v, v ∈ Beta.domain ∧ IsMaxOn (L x) Beta.domain v) ↔
        ∃ v ∈ Beta.domain, IsMaxOn (L x) Beta.domain v) ∧
       let z := AE5Lomax.expanded w x
       ∀ p ∈ Beta.domain, IsMaxOn (L x) Beta.domain p → (∑ i, Gamma.logDensity a (Gamma.rate z a) (z i)) < L x p)) ∧
    (∃ a ∈ Ioo ((2 : ℝ)^512)⁻¹ ((2 : ℝ)^32)⁻¹,
      let x := AE3LomaxTies.crossingSample a
      let K := fun v : ℝ × ℝ ↦ BetaPrime.logLik x v.2 (1,v.1)
      ∃ p q : ℝ × ℝ, p ≠ q ∧ {v ∈ Beta.domain | IsMaxOn K Beta.domain v} = {p,q})) := by
  intro L
  refine ⟨fun x hx ↦ BPHeld.held_first_criterion (AE6Counts.expanded_card_pos hw hn)
    (fun i ↦ hx _) ha, ?_, first_crossing⟩
  filter_upwards [AE2BetaPrime.held_shape1_ae_unique a w hw, held_face_ne false ha w hw hn]
    with x H HC hx hlevels
  constructor
  · apply AE6Counts.existsUnique_iff_exists
    let p (v : ℝ × ℝ) : AE2BetaPrime.Parameters := (a, v.1, v.2)
    have E (v : ℝ × ℝ) (hv : v ∈ Beta.domain) :
        AE2BetaPrime.likelihood p w v x = L x v := height w x hx a v.1 hv.2
    have W (v : ℝ × ℝ) (hv : v ∈ Beta.domain) (hm : IsMaxOn (L x) Beta.domain v) :
        UniqueAE.Winner (AE2BetaPrime.domain p) (AE2BetaPrime.likelihood p w) x v := by
      have hs (q : ℝ × ℝ) : (q, x) ∈ AE2BetaPrime.domain p ↔ q ∈ Beta.domain :=
        ⟨fun h ↦ ⟨h.2.1, h.2.2.1⟩, fun h ↦ ⟨ha, h.1, h.2, hx⟩⟩
      refine ⟨(hs v).mpr hv, fun q hq ↦ ?_⟩
      rw [E q ((hs q).mp hq), E v hv]
      exact hm ((hs q).mp hq)
    exact fun p q hp hq ↦ H hlevels p q (W p hp.1 hp.2) (W q hq.1 hq.2)
  · intro z p hp hm
    have hn' := AE6Counts.expanded_card_pos hw hn
    have hz (i) : 0 < z i := hx _
    have H := BPHeld.held_first_criterion hn' hz ha
    obtain ⟨s,_,hs,_,hcrit⟩ := H
    obtain ⟨q,hq,hval⟩ := hcrit.mp ⟨p,hp,hm⟩
    have hle := hval.trans (hm (show (q,s q) ∈ Beta.domain from ⟨hq.1,(hs q hq.1).1⟩))
    have hne := HC hx hlevels p hp hm
    exact lt_of_le_of_ne hle (by simpa [heldParam] using hne)


/-- At a held positive shape, the finite stationary profile decides attainment
against its compatible face, and attaining strata with three levels are a.e.
singletons. -/
theorem held_shape2 (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    {b : ℝ} (hb : 0 < b) :
    let L := fun (x : Fin n → ℝ) (v : ℝ × ℝ) ↦
      BetaPrime.logLik (AE5Lomax.expanded w x) v.2 (v.1, b)
    (∀ x, (∀ i, 0 < x i) →
      let z := AE5Lomax.expanded w x
      let y := fun i ↦ (z i)⁻¹
      let G := (∑ i, Gamma.logDensity b (Gamma.rate y b) (y i)) - ∑ i, 2 * log (z i)
      ∃ s : ℝ → ℝ, AnalyticOnNhd ℝ s (Ioi 0) ∧
        (∀ q > 0, 0 < s q ∧ IsMaxOn (fun t ↦ L x (q, t)) (Ioi 0) (s q)) ∧
        let P := fun q ↦ L x (q, s q)
        let C := {q | 0 < q ∧ deriv P q = 0}
        C.Finite ∧ ((∃ v ∈ Beta.domain, IsMaxOn (L x) Beta.domain v) ↔
          ∃ q ∈ C, G ≤ P q)) ∧
    ((∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      (∃ i j k, x i < x j ∧ x j < x k) →
      (((∃! v, v ∈ Beta.domain ∧ IsMaxOn (L x) Beta.domain v) ↔
        ∃ v ∈ Beta.domain, IsMaxOn (L x) Beta.domain v) ∧
       let z := AE5Lomax.expanded w x
       let y := fun i ↦ (z i)⁻¹
       ∀ p ∈ Beta.domain, IsMaxOn (L x) Beta.domain p → ((∑ i, Gamma.logDensity b (Gamma.rate y b) (y i)) - ∑ i, 2 * log (z i)) < L x p)) ∧
    (∃ a ∈ Ioo ((2 : ℝ)^512)⁻¹ ((2 : ℝ)^32)⁻¹,
      let x := fun i ↦ (AE3LomaxTies.crossingSample a i)⁻¹
      let K := fun v : ℝ × ℝ ↦ BetaPrime.logLik x v.2 (v.1,1)
      ∃ p q : ℝ × ℝ, p ≠ q ∧ {v ∈ Beta.domain | IsMaxOn K Beta.domain v} = {p,q})) := by
  intro L
  refine ⟨fun x hx ↦ BPHeld.held_second_criterion (AE6Counts.expanded_card_pos hw hn)
    (fun i ↦ hx _) hb, ?_, second_crossing⟩
  filter_upwards [AE2BetaPrime.held_shape2_ae_unique b w hw, held_face_ne true hb w hw hn]
    with x H HC hx hlevels
  constructor
  · apply AE6Counts.existsUnique_iff_exists
    let p (v : ℝ × ℝ) : AE2BetaPrime.Parameters := (v.1, b, v.2)
    have E (v : ℝ × ℝ) (hv : v ∈ Beta.domain) :
        AE2BetaPrime.likelihood p w v x = L x v := height w x hx v.1 b hv.2
    have W (v : ℝ × ℝ) (hv : v ∈ Beta.domain) (hm : IsMaxOn (L x) Beta.domain v) :
        UniqueAE.Winner (AE2BetaPrime.domain p) (AE2BetaPrime.likelihood p w) x v := by
      have hs (q : ℝ × ℝ) : (q, x) ∈ AE2BetaPrime.domain p ↔ q ∈ Beta.domain :=
        ⟨fun h ↦ ⟨h.1, h.2.2.1⟩, fun h ↦ ⟨h.1, hb, h.2, hx⟩⟩
      refine ⟨(hs v).mpr hv, fun q hq ↦ ?_⟩
      rw [E q ((hs q).mp hq), E v hv]
      exact hm ((hs q).mp hq)
    exact fun p q hp hq ↦ H hlevels p q (W p hp.1 hp.2) (W q hq.1 hq.2)
  · intro z y p hp hm
    have hn' := AE6Counts.expanded_card_pos hw hn
    have hz (i) : 0 < z i := hx _
    have H := BPHeld.held_second_criterion hn' hz hb
    obtain ⟨s,_,hs,_,hcrit⟩ := H
    obtain ⟨q,hq,hval⟩ := hcrit.mp ⟨p,hp,hm⟩
    have hle := hval.trans (hm (show (q,s q) ∈ Beta.domain from ⟨hq.1,(hs q hq.1).1⟩))
    have hne := HC hx hlevels p hp hm
    exact lt_of_le_of_ne hle (by simpa [heldParam] using hne)

/-- On the all-free physical chart, the compact ratio profile characterizes
attainment, with a.e. finite uniqueness at three distinct observed levels. -/
theorem all_free (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    let S : Set (ℝ × ℝ × ℝ) := Ioi 0 ×ˢ (Ioi 0 ×ˢ Ioi 0)
    let L := fun (x : Fin n → ℝ) (v : ℝ × ℝ × ℝ) ↦
      BetaPrime.logLik (AE5Lomax.expanded w x) v.2.2 (v.1, v.2.1)
    (∀ x, (∀ i, 0 < x i) →
      let z := AE5Lomax.expanded w x
      ((∃ v ∈ S, IsMaxOn (L x) S v) ↔
        (∃ i j, x i ≠ x j) ∧ ∃ r ∈ Ioo (0 : ℝ) 1,
          max (BPJoint.ratioProfile z 0) (BPJoint.ratioProfile z 1) ≤ BPJoint.ratioProfile z r)) ∧
    (∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      (∃ i j k, x i < x j ∧ x j < x k) →
      (((∃! v, v ∈ S ∧ IsMaxOn (L x) S v) ↔ ∃ v ∈ S, IsMaxOn (L x) S v) ∧
        ∀ p ∈ S, IsMaxOn (L x) S p →
          max (BPJoint.ratioProfile (AE5Lomax.expanded w x) 0)
            (BPJoint.ratioProfile (AE5Lomax.expanded w x) 1) < L x p)) := by
  intro S L
  constructor
  · intro x hx z
    rw [← AE6Counts.nonconstant_expanded_iff hw x,
      ← BPJoint.all_free_criterion (AE6Counts.expanded_card_pos hw hn)
        (show ∀ j, 0 < z j from fun _ ↦ hx _)]
    constructor
    · rintro ⟨p, hp, hm⟩
      refine ⟨encode p, encode_mem hp, fun q hq ↦ ?_⟩
      change L x (decode q) ≤ L x (decode (encode p))
      rw [decode_encode hp]
      exact hm (decode_mem hq)
    · rintro ⟨q, hq, hm⟩
      refine ⟨decode q, decode_mem hq, fun p hp ↦ ?_⟩
      have H := hm (encode_mem hp)
      change L x (decode (encode p)) ≤ L x (decode q) at H
      rwa [decode_encode hp] at H
  · filter_upwards [AE2BetaPrime.all_free_ae_unique w hw, general_face_no_tie false w hw,
      general_face_no_tie true w hw] with x H H₀ H₁ hx hlevels
    have E (r : ℝ × ℝ × ℝ) (hr : 0 < r.2.2) :
        AE2BetaPrime.likelihood id w r x = L x r := height w x hx r.1 r.2.1 hr
    have W (v : ℝ × ℝ × ℝ) (hv : v ∈ S) (hm : IsMaxOn (L x) S v) :
        UniqueAE.Winner (AE2BetaPrime.domain id) (AE2BetaPrime.likelihood id w) x v := by
      refine ⟨⟨hv.1, hv.2.1, hv.2.2, hx⟩, fun q hq ↦ ?_⟩
      rw [E q hq.2.2.1, E v hv.2.2]
      exact hm (show q ∈ S from ⟨hq.1, hq.2.1, hq.2.2.1⟩)
    refine ⟨AE6Counts.existsUnique_iff_exists
      (fun p q hp hq ↦ H hlevels p q (W p hp.1 hp.2) (W q hq.1 hq.2)), ?_⟩
    intro p hp hm
    let z := AE5Lomax.expanded w x
    have hN := AE6Counts.expanded_card_pos hw hn
    have hz (i) : 0 < z i := hx _
    have hne : ∃ i j, z i ≠ z j := by
      obtain ⟨i,j,k,hij,hjk⟩ := hlevels
      exact (AE6Counts.nonconstant_expanded_iff hw x).mpr ⟨i,j,hij.ne⟩
    obtain ⟨K,_,hK,hprof⟩ := BPJoint.common_profile_compact hN hz hne
    obtain ⟨v₀,hv₀,hm₀⟩ := hprof 0 ⟨le_rfl, zero_le_one⟩
    obtain ⟨v₁,hv₁,hm₁⟩ := hprof 1 ⟨zero_le_one, le_rfl⟩
    obtain ⟨p₀,hw₀,he₀⟩ := face_optimum false w hn x hx v₀ (hK hv₀) hm₀
    obtain ⟨p₁,hw₁,he₁⟩ := face_optimum true w hn x hx v₁ (hK hv₁) hm₁
    have hw : UniqueAE.Winner (AE3WeightedChart.domain (physical ×ˢ Ioi 0))
        (AE3WeightedChart.likelihood physicalKernel (fun _ ↦ 0) w) x p := by
      have qw := W p hp hm
      exact ⟨fun i ↦ ⟨hp,hx i⟩, fun q hq ↦ by
        have hol := hq ⟨0,hn⟩
        simpa only [AE3WeightedChart.likelihood, zero_add, physicalKernel, AE2BetaPrime.likelihood, id_eq]
          using qw.2 q ⟨hol.1.1, hol.1.2.1, hol.1.2.2, fun i ↦ (hq i).2⟩⟩
    have height_eq : AE3WeightedChart.likelihood physicalKernel (fun _ ↦ 0) w p x = L x p := by
      simpa only [AE3WeightedChart.likelihood, zero_add, physicalKernel, AE2BetaPrime.likelihood, id_eq]
        using E p hp.2.2
    have hn₀ := H₀ hlevels p p₀ hw hw₀
    have hn₁ := H₁ hlevels p p₁ hw hw₁
    rw [he₀,height_eq] at hn₀
    rw [he₁,height_eq] at hn₁
    have hcrit := (BPJoint.all_free_criterion hN hz).mp
      ⟨encode p, encode_mem hp, fun q hq ↦ by
        change L x (decode q) ≤ L x (decode (encode p))
        rw [decode_encode hp]
        exact hm (decode_mem hq)⟩
    obtain ⟨_,r,hr,hval⟩ := hcrit
    obtain ⟨v,hv,hvmax⟩ := hprof r ⟨hr.1.le,hr.2.le⟩
    rw [profile_eq z r v (hK hv) hvmax, BPJoint.completedObjective,
      ite_eq_right hr.1.ne', ite_eq_right hr.2.ne] at hval
    have hle : max (BPJoint.ratioProfile z 0) (BPJoint.ratioProfile z 1) ≤ L x p :=
      hval.trans (hm (decode_mem (show (r,v) ∈ BPJoint.domain from ⟨hr,hK hv⟩)))
    exact max_lt (lt_of_le_of_ne ((le_max_left _ _).trans hle) hn₀)
      (lt_of_le_of_ne ((le_max_right _ _).trans hle) hn₁)

end

end UnivariateML.AE9BetaPrime

end
