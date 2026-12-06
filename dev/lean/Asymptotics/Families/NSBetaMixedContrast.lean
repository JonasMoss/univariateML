module

public import Asymptotics.Families.NSBetaEdge
public import Asymptotics.Families.SupportRegularQuadratic

set_option linter.style.header false

@[expose] public section

open Set Real Filter Topology MeasureTheory ProbabilityTheory
open scoped BigOperators

namespace Asymptotics.NSBetaMixedContrast

/-- Normalized true endpoints 0 and 1; outward displacements u and v.
The normalization is kept exact even when both endpoints move. -/
noncomputable def contrast {n : ℕ} (d : Fin n → ℝ) (a b u v : ℝ) :=
  (a-1)*(∑ i, log (d i+u))+(b-1)*(∑ i, log (1-d i+v)) -
    (n:ℝ)*(a+b-1)*log (1+u+v)-(n:ℝ)*Beta.logPartition (a,b)

theorem physical_eq {n : ℕ} (d : Fin n → ℝ) (a b u v : ℝ)
    (h : 0<1+u+v) (hd : ∀ i, 0<d i+u ∧ 0<1-d i+v) :
    (∑ i, NSBeta.logDensity (-u) (1+v) (d i) (WithLp.toLp 2 ![a,b])) =
      contrast d a b u v := by
  unfold contrast
  simp only [NSBeta.logDensity, Beta.logDensity, Beta.pairLogDensity,
    WithLp.ofLp_toLp, Matrix.cons_val_zero, Matrix.cons_val_one, Matrix.head_cons,
    sub_neg_eq_add]
  have hw : 1+v+u=1+u+v := by ring
  simp_rw [hw]
  have he (i : Fin n) : 1-(d i+u)/(1+u+v)=(1-d i+v)/(1+u+v) := by
    field_simp [h.ne']; ring
  simp_rw [he, Real.log_div (hd _).1.ne' h.ne', Real.log_div (hd _).2.ne' h.ne']
  simp only [mul_sub, Finset.sum_sub_distrib, Finset.sum_add_distrib,
    ← Finset.mul_sum, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
  ring

/-- The only interaction between the two endpoint displacements at fixed
shapes is the log width normalizer. -/
theorem endpoint_interaction {n : ℕ} (d : Fin n → ℝ) (a b u v : ℝ) :
    contrast d a b u v - contrast d a b u 0 - contrast d a b 0 v +
      contrast d a b 0 0 =
    -(n:ℝ)*(a+b-1)*(log (1+u+v)-log (1+u)-log (1+v)) := by
  simp only [contrast, add_zero, zero_add, log_one, mul_zero, sub_zero]
  ring

/-- Exact interaction with the two regular shape coordinates. No derivative
of the beta normalizing constant is needed for this identity. -/
theorem shape_interaction {n : ℕ} (d : Fin n → ℝ) (a b A B u v : ℝ) :
    contrast d A B u v - contrast d a b u v -
      (contrast d A B 0 0 - contrast d a b 0 0) =
    (A-a)*(∑ i, (log (d i+u)-log (d i))) +
    (B-b)*(∑ i, (log (1-d i+v)-log (1-d i))) -
      (n:ℝ)*(A-a+B-b)*log (1+u+v) := by
  simp only [contrast, add_zero, log_one, mul_zero, sub_zero, Finset.sum_sub_distrib]
  ring


/-- If an endpoint shift is small relative to the original gap, the
logarithmic error is bounded by twice the relative shift. -/
theorem log_shift_bound {x t : ℝ} (hx : 0<x) (ht : |t|≤x/2) :
    |log (x+t)-log x|≤2*|t|/x := by
  have htx : -x/2≤t := by linarith [(abs_le.mp ht).1]
  have hp : 0<x+t := by linarith
  have h1 := Real.log_le_sub_one_of_pos (div_pos hp hx)
  have h2 := Real.log_le_sub_one_of_pos (div_pos hx hp)
  rw [Real.log_div hp.ne' hx.ne'] at h1
  rw [Real.log_div hx.ne' hp.ne'] at h2
  have he1 : (x+t)/x-1=t/x := by field_simp; ring
  have he2 : x/(x+t)-1=(-t)/(x+t) := by field_simp; ring
  rw [he1] at h1
  rw [he2] at h2
  apply abs_le.mpr
  constructor
  · have h3 : (-t)/(x+t)≤2*|t|/x := by
      apply (div_le_div_iff₀ hp hx).mpr
      have h4 := mul_le_mul_of_nonneg_right (neg_le_abs t) hx.le
      have h5 := mul_nonneg (abs_nonneg t) (show 0≤x+2*t by linarith)
      nlinarith
    linarith
  · apply h1.trans
    apply div_le_div_of_nonneg_right _ hx.le
    linarith [le_abs_self t,abs_nonneg t]

/-- The normalizer cross term is genuinely second order, uniformly on the
two-dimensional endpoint window. -/
theorem width_interaction_bound {u v : ℝ} (hu : |u|≤1/4) (hv : |v|≤1/4) :
    |log (1+u+v)-log (1+u)-log (1+v)|≤ 4 * |u| * |v| := by
  have hu' := abs_le.mp hu
  have hv' := abs_le.mp hv
  have hA : 0<1+u+v := by linarith
  have hU : 0<1+u := by linarith
  have hV : 0<1+v := by linarith
  have huv : |u*v|≤(1+u+v)/2 := by
    rw [abs_mul]
    have hh := mul_le_mul hu hv (abs_nonneg v) (by norm_num : (0:ℝ)≤1/4)
    linarith
  have hh := log_shift_bound hA huv
  have he : 1+u+v+u*v=(1+u)*(1+v) := by ring
  rw [he,Real.log_mul hU.ne' hV.ne'] at hh
  rw [show log (1+u+v)-log (1+u)-log (1+v)=
      -(log (1+u)+log (1+v)-log (1+u+v)) by ring,abs_neg]
  apply hh.trans
  rw [abs_mul]
  apply (div_le_iff₀ hA).mpr
  have h := mul_nonneg (mul_nonneg (abs_nonneg u) (abs_nonneg v))
    (show 0≤4*(1+u+v)-2 by linarith)
  nlinarith

/-- At a feasible stationary left endpoint the fitted edge exponent is
strictly larger than one. Moreover the clearance at the first observation
cannot be smaller than the indicated multiple of the fitted excess shape.
This applies when the opposite endpoint and either or both shapes are free. -/
theorem unit_root_clearance_lower {n : ℕ} (hn : 0<n) (d : Fin n → ℝ)
    {a b u v : ℝ} (hb : 0<b) (hW : 0<1+u+v)
    (hd : ∀ i, 0<d i+u ∧ 0<1-d i+v)
    (hscore : (a-1)*(∑ i, (d i+u)⁻¹)=(n:ℝ)*(a+b-1)/(1+u+v)) :
    1<a ∧ ∀ i, (a-1)*(1+u+v)/((n:ℝ)*(a+b-1))≤d i+u := by
  have hn' : (0:ℝ)<n := by exact_mod_cast hn
  have hsum : (n:ℝ)/(1+u+v)<∑ i, (d i+u)⁻¹ := by
    rw [show (n:ℝ)/(1+u+v) = ∑ i : Fin n, (1+u+v)⁻¹ by simp [div_eq_mul_inv]]
    apply Finset.sum_lt_sum_of_nonempty (Finset.univ_nonempty_iff.mpr ⟨⟨0,hn⟩⟩)
    intro i hi
    have hgap := (hd i).1
    exact (inv_lt_inv₀ hW hgap).2 (by linarith [(hd i).2])
  have ha : 1<a := by
    by_contra! ha
    have hh := mul_le_mul_of_nonpos_left hsum.le (show a-1≤0 by linarith)
    rw [hscore] at hh
    have hpos := div_pos (mul_pos hn' hb) hW
    have he : (n:ℝ)*(a+b-1)/(1+u+v) -
        (a-1)*((n:ℝ)/(1+u+v)) = n*b/(1+u+v) := by ring
    linarith
  have hden : 0<(n:ℝ)*(a+b-1) := mul_pos hn' (by linarith)
  refine ⟨ha,fun i ↦ ?_⟩
  have hi : (d i+u)⁻¹≤∑ j, (d j+u)⁻¹ :=
    Finset.single_le_sum (f:=fun j : Fin n ↦ (d j+u)⁻¹)
      (fun j _ ↦ inv_nonneg.mpr (hd j).1.le) (Finset.mem_univ i)
  have hh := mul_le_mul_of_nonneg_left hi (sub_nonneg.mpr ha.le)
  rw [hscore] at hh
  apply (div_le_iff₀ hden).mpr
  have hh' := (le_div_iff₀ hW).mp hh
  have hh'' := mul_le_mul_of_nonneg_right hh' (hd i).1.le
  have he : (a-1) * (d i+u)⁻¹ * (1+u+v) * (d i+u) = (a-1)*(1+u+v) := by field_simp [(hd i).1.ne']
  rw [he] at hh''
  nlinarith


/-- Isolate the first observation in the unit-exponent boundary layer.
The remainder from the other observations is explicit. -/
theorem unit_root_gap_identity {n : ℕ} (d : Fin n → ℝ) (j : Fin n)
    {a b u v : ℝ} (hg : 0<d j+u) (hW : 0<1+u+v)
    (hscore : (a-1)*(∑ i, (d i+u)⁻¹)=(n:ℝ)*(a+b-1)/(1+u+v)) :
    (d j+u)*((n:ℝ)*(a+b-1)/(1+u+v) -
      (a-1)*(∑ i ∈ Finset.univ.erase j, (d i+u)⁻¹))=a-1 := by
  have hh := Finset.sum_erase_add (s:=Finset.univ) (f:=fun i : Fin n ↦ (d i+u)⁻¹)
    (Finset.mem_univ j)
  rw [← hh] at hscore
  rw [← hscore]
  have he : (a-1)*((∑ i ∈ Finset.univ.erase j, (d i+u)⁻¹)+(d j+u)⁻¹) -
      (a-1)*(∑ i ∈ Finset.univ.erase j, (d i+u)⁻¹) = (a-1)*(d j+u)⁻¹ := by ring
  rw [he]
  field_simp [hg.ne']

/-- Conditional shape contrast after removing the observation at the
estimated left endpoint. If the left shape is held, all singular left
gap terms cancel. The remaining error is exactly the deleted right-gap
statistic and the width correction. -/
theorem conditional_opposite_shape {n : ℕ} (d : Fin n → ℝ) (j : Fin n)
    (a b B m : ℝ) (hm : m<1) (hd : ∀ i, d i<1) :
    (∑ i ∈ Finset.univ.erase j,
      (NSBeta.logDensity m 1 (d i) (WithLp.toLp 2 ![a,B]) -
       NSBeta.logDensity m 1 (d i) (WithLp.toLp 2 ![a,b]))) -
    (∑ i, (Beta.pairLogDensity (d i) (a,B) -
      Beta.pairLogDensity (d i) (a,b))) =
    -(B-b)*log (1-d j) -
      ((n:ℝ)-1)*(B-b)*log (1-m) +
      (Beta.logPartition (a,B)-Beta.logPartition (a,b)) := by
  have hW : 0<1-m := sub_pos.mpr hm
  have he (i : Fin n) : 1-(d i-m)/(1-m)=(1-d i)/(1-m) := by
    field_simp [hW.ne']; ring
  have hf (i : Fin n) :
      NSBeta.logDensity m 1 (d i) (WithLp.toLp 2 ![a,B]) -
       NSBeta.logDensity m 1 (d i) (WithLp.toLp 2 ![a,b]) =
      (B-b)*(log (1-d i)-log (1-m)) -
      (Beta.logPartition (a,B)-Beta.logPartition (a,b)) := by
    simp only [NSBeta.logDensity,Beta.logDensity,Beta.pairLogDensity,
      Matrix.cons_val_zero, Matrix.cons_val_one,he,Real.log_div (sub_pos.mpr (hd i)).ne' hW.ne']
    ring
  simp_rw [hf]
  have hg (i : Fin n) : Beta.pairLogDensity (d i) (a,B) -
      Beta.pairLogDensity (d i) (a,b) =
      (B-b)*log (1-d i)-(Beta.logPartition (a,B)-Beta.logPartition (a,b)) := by
    unfold Beta.pairLogDensity; ring
  simp_rw [hg, mul_sub, Finset.sum_sub_distrib, ← Finset.mul_sum, Finset.sum_const,
    Finset.card_erase_of_mem (Finset.mem_univ j),Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
  rw [Nat.cast_sub (show 1≤n from Nat.succ_le_of_lt (Nat.zero_lt_of_lt j.isLt))]
  push_cast
  have hs := Finset.sum_erase_add (s:=Finset.univ) (f:=fun i : Fin n ↦ log (1-d i))
    (Finset.mem_univ j)
  rw [← hs]
  ring

end Asymptotics.NSBetaMixedContrast
