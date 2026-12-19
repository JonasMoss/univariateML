module

public import Asymptotics.Chaining.Local
import Mathlib.Analysis.Calculus.MeanValue

set_option linter.style.header false

/-! # Normalized first-order remainders with locally Lipschitz derivatives -/
@[expose] public section

open Set Filter Topology MeasureTheory RealInnerProductSpace
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.C1RemainderCommon

variable {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]

noncomputable def err (f : E → ℝ) (p : E) (A : E →L[ℝ] ℝ) (q : E) : ℝ :=
  f q-f p-A (q-p)

noncomputable def remainder (f : E → ℝ) (p : E) (A : E →L[ℝ] ℝ) (q : E) : ℝ :=
  err f p A q/‖q-p‖

theorem remainder_truth (f : E → ℝ) (p : E) (A : E →L[ℝ] ℝ) :
    remainder f p A p=0 := by simp [remainder,err]

theorem expansion (f : E → ℝ) (p : E) (A : E →L[ℝ] ℝ) (q : E) :
    f q-f p=A (q-p)+‖q-p‖*remainder f p A q := by
  by_cases h : q=p
  · simp [h,remainder_truth]
  · have hn : ‖q-p‖≠0 := norm_ne_zero_iff.mpr (sub_ne_zero.mpr h)
    unfold remainder err
    field_simp [hn] <;> ring

/-- A pointwise Lipschitz derivative bound relative to the truth suffices:
normalizing the first-order error by distance does not lose Lipschitzness.
In particular the theorem does not require a continuous Hessian. -/
theorem remainder_bound {f : E → ℝ} {p : E} {D : E → E →L[ℝ] ℝ} {r L : ℝ}
    (hL : 0≤L) (hr : 0≤r)
    (hd : ∀ q∈Metric.closedBall p r, HasFDerivAt f (D q) q)
    (hder : ∀ q∈Metric.closedBall p r, ‖D q-D p‖≤L*‖q-p‖)
    {q : E} (hq : q∈Metric.closedBall p r) :
    |err f p (D p) q|≤L*‖q-p‖^2 := by
  let s := Metric.closedBall p ‖q-p‖
  have hs : s⊆Metric.closedBall p r :=
    Metric.closedBall_subset_closedBall (by simpa [dist_eq_norm] using hq)
  have hp : p∈s := Metric.mem_closedBall_self (norm_nonneg _)
  have hq' : q∈s := by simp [s,dist_eq_norm]
  have H := Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le'
    (f := f) (s := s) (φ := D p) (C := L*‖q-p‖)
    (fun w hw ↦ (hd w (hs hw)).hasFDerivWithinAt)
    (fun w hw ↦ (hder w (hs hw)).trans (mul_le_mul_of_nonneg_left
      (by simpa [s,dist_eq_norm] using hw) hL))
    (convex_closedBall _ _) hp hq'
  simpa [err,Real.norm_eq_abs,pow_two,mul_assoc] using H

theorem error_difference_bound {f : E → ℝ} {p : E} {D : E → E →L[ℝ] ℝ} {r L : ℝ}
    (hL : 0≤L)
    (hd : ∀ q∈Metric.closedBall p r, HasFDerivAt f (D q) q)
    (hder : ∀ q∈Metric.closedBall p r, ‖D q-D p‖≤L*‖q-p‖)
    {q t : E} (hq : q∈Metric.closedBall p r) (ht : t∈Metric.closedBall p r)
    (hqt : ‖t-p‖≤‖q-p‖) :
    |err f p (D p) q-err f p (D p) t|≤L*‖q-p‖*‖q-t‖ := by
  let s := Metric.closedBall p ‖q-p‖
  have hs : s⊆Metric.closedBall p r :=
    Metric.closedBall_subset_closedBall (by simpa [dist_eq_norm] using hq)
  have hq' : q∈s := by simp [s,dist_eq_norm]
  have ht' : t∈s := by simpa [s,dist_eq_norm] using hqt
  have H := Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le'
    (f := f) (s := s) (φ := D p) (C := L*‖q-p‖)
    (fun w hw ↦ (hd w (hs hw)).hasFDerivWithinAt)
    (fun w hw ↦ (hder w (hs hw)).trans (mul_le_mul_of_nonneg_left
      (by simpa [s,dist_eq_norm] using hw) hL))
    (convex_closedBall _ _) ht' hq'
  have he : err f p (D p) q-err f p (D p) t=f q-f t-D p (q-t) := by
    unfold err
    simp only [map_sub]
    ring
  rw [he]
  simpa [Real.norm_eq_abs] using H

theorem remainder_lipschitz {f : E → ℝ} {p : E} {D : E → E →L[ℝ] ℝ} {r L : ℝ}
    (hL : 0≤L) (hr : 0≤r)
    (hd : ∀ q∈Metric.closedBall p r, HasFDerivAt f (D q) q)
    (hder : ∀ q∈Metric.closedBall p r, ‖D q-D p‖≤L*‖q-p‖)
    {q t : E} (hq : q∈Metric.closedBall p r) (ht : t∈Metric.closedBall p r) :
    |remainder f p (D p) q-remainder f p (D p) t|≤2*L*‖q-t‖ := by
  suffices H : ∀ a∈Metric.closedBall p r, ∀ b∈Metric.closedBall p r, ‖b-p‖≤‖a-p‖ →
      |remainder f p (D p) a-remainder f p (D p) b|≤2*L*‖a-b‖ by
    rcases le_total ‖t-p‖ ‖q-p‖ with h|h
    · exact H q hq t ht h
    · simpa [abs_sub_comm (remainder f p (D p) t),norm_sub_rev t q] using H t ht q hq h
  intro a ha b hb hab
  by_cases h : b=p
  · subst b
    rw [remainder_truth,sub_zero]
    by_cases h' : a=p
    · simp [h',remainder_truth]
    · have hn : 0<‖a-p‖ := norm_pos_iff.mpr (sub_ne_zero.mpr h')
      unfold remainder
      rw [abs_div,abs_of_nonneg hn.le]
      have hh := remainder_bound hL hr hd hder ha
      apply (div_le_iff₀ hn).mpr
      nlinarith [mul_nonneg hL (sq_nonneg ‖a-p‖)]
  · have hn : 0<‖b-p‖ := norm_pos_iff.mpr (sub_ne_zero.mpr h)
    have hm : 0<‖a-p‖ := hn.trans_le hab
    let e := err f p (D p)
    let A := ‖a-p‖
    let B := ‖b-p‖
    have hA : 0<A := hm
    have hB : 0<B := hn
    have heq : e a/A-e b/B=(e a-e b)/A+e b*(B-A)/(A*B) := by
      field_simp [hA.ne',hB.ne']
      ring
    have hl : |e a-e b|≤L*A*‖a-b‖ := error_difference_bound hL hd hder ha hb hab
    have hbnd : |e b|≤L*B^2 := remainder_bound hL hr hd hder hb
    have hnab : |B-A|≤‖a-b‖ := by
      simpa [A,B,abs_sub_comm,norm_sub_rev] using abs_norm_sub_norm_le (a-p) (b-p)
    change |e a/A-e b/B|≤_
    rw [heq]
    refine (abs_add_le _ _).trans ?_
    rw [abs_div,abs_of_pos hA,abs_div,abs_mul,abs_of_pos (mul_pos hA hB)]
    have h1 : |e a-e b|/A≤L*‖a-b‖ := by
      apply (div_le_iff₀ hA).mpr
      nlinarith only [hl]
    have h2 : |e b| * |B-A|/(A*B)≤L*‖a-b‖ := by
      apply (div_le_iff₀ (mul_pos hA hB)).mpr
      have hh := mul_le_mul hbnd hnab (abs_nonneg _) (by positivity : 0≤L*B^2)
      have hAB : B≤A := hab
      have he := mul_le_mul_of_nonneg_right hAB (show 0≤L*B*‖a-b‖ by positivity)
      nlinarith only [hh,he]
    linarith

/-- A family of pointwise C1 criteria with a fourth-integrable relative
derivative envelope supplies all the remainder-class conditions of
`C1LocalLikelihood`. Population second-order expansion is separate. -/
theorem remainder_class {X : Type*} [MeasurableSpace X] {ν : Measure X} {p : E} {r : ℝ}
    (hr : 0<r) (f : X → E → ℝ) (D : X → E → E →L[ℝ] ℝ) (L : X → ℝ)
    (hL : ∀ x, 0≤L x) (hLp : MemLp L 4 ν)
    (hL4 : Integrable (fun x ↦ (2*L x)^4) ν)
    (hfm : ∀ q∈Metric.closedBall p r, Measurable (fun x ↦ f x q))
    (hDm : ∀ v, Measurable (fun x ↦ D x p v))
    (hd : ∀ x q, q∈Metric.closedBall p r → HasFDerivAt (f x) (D x q) q)
    (hder : ∀ x q, q∈Metric.closedBall p r → ‖D x q-D x p‖≤L x*‖q-p‖) :
    let R (q : Metric.closedBall p r) (x : X) := remainder (f x) p (D x p) q
    (∀ x, Continuous (fun q ↦ R q x)) ∧
    (∀ q, Measurable (R q)) ∧ (∀ q, MemLp (R q) 4 ν) ∧
    ∃ K : ℝ≥0, ∀ q t : Metric.closedBall p r,
      (∫ x,(R q x-R t x)^4 ∂ν)≤(K:ℝ)^4*dist q t^4 := by
  let R (q : Metric.closedBall p r) (x : X) := remainder (f x) p (D x p) q
  have hpt : p∈Metric.closedBall p r := Metric.mem_closedBall_self hr.le
  have hRm (q : Metric.closedBall p r) : Measurable (R q) := by
    unfold R remainder err
    exact (((hfm q q.prop).sub (hfm p hpt)).sub (hDm ((q:E)-p))).div_const _
  have hR (q t : Metric.closedBall p r) (x : X) : |R q x-R t x|≤2*L x*dist q t := by
    change |R q x-R t x|≤2*L x*dist (q:E) (t:E)
    simpa [R,dist_eq_norm] using remainder_lipschitz (hL x) hr.le (hd x) (hder x) q.prop t.prop
  refine ⟨?_,hRm,?_,?_⟩
  · intro x
    have hlip : LipschitzWith (Real.toNNReal (2*L x)) (fun q ↦ R q x) :=
      LipschitzWith.of_dist_le_mul fun q t ↦ by
        rw [Real.coe_toNNReal _ (by positivity [hL x]),Real.dist_eq]
        exact hR q t x
    exact hlip.continuous
  · intro q
    apply (hLp.const_mul (2*dist q (⟨p,hpt⟩:Metric.closedBall p r))).mono'
      (hRm q).aestronglyMeasurable
    filter_upwards [] with x
    have h := hR q ⟨p,hpt⟩ x
    rw [show R ⟨p,hpt⟩ x=0 from remainder_truth _ _ _,sub_zero] at h
    simpa [Real.norm_eq_abs,mul_assoc,mul_left_comm,mul_comm] using h
  · let a := ∫ x,(2*L x)^4 ∂ν
    have ha : 0≤a := integral_nonneg fun x ↦ by positivity
    let K : ℝ≥0 := Real.toNNReal (1+a)
    have hK : (K:ℝ)=1+a := Real.coe_toNNReal _ (by positivity)
    refine ⟨K,fun q t ↦ ?_⟩
    let b := dist q t^4
    have hb : 0≤b := by positivity
    have hbound (x : X) : (R q x-R t x)^4≤(2*L x)^4*b := by
      have hh := pow_le_pow_left₀ (abs_nonneg _) (hR q t x) 4
      rw [← abs_pow,abs_of_nonneg (by positivity),mul_pow] at hh
      exact hh
    have hi : Integrable (fun x ↦ (R q x-R t x)^4) ν := by
      apply (hL4.mul_const b).mono' (((hRm q).sub (hRm t)).pow_const 4).aestronglyMeasurable
      filter_upwards [] with x
      rw [Real.norm_of_nonneg (by positivity)]
      exact hbound x
    calc
      _ ≤ ∫ x,(2*L x)^4*b ∂ν := integral_mono hi (hL4.mul_const b) hbound
      _ = a*b := integral_mul_const _ _
      _ ≤ (K:ℝ)^4*b := by
        apply mul_le_mul_of_nonneg_right _ hb
        rw [hK]
        have h : 1+a≤(1+a)^4 := by
          simpa using pow_le_pow_right₀ (show 1≤1+a by linarith) (show (1:ℕ)≤4 by decide)
        linarith

end Asymptotics.C1RemainderCommon
