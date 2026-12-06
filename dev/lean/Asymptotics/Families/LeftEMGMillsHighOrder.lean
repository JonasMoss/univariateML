module
public import Asymptotics.Families.LeftEMGMillsRefined
import Mathlib.MeasureTheory.Integral.Gamma
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.LeftEMGMillsHighOrder
open LeftEMGMillsRefined

theorem exp_neg_cubic (u : ℝ) (hu : 0≤u) :
    0≤exp (-u)-1+u-u^2/2+u^3/6 ∧
      exp (-u)-1+u-u^2/2+u^3/6≤u^4/24 := by
  let f (t : ℝ) := exp (-t)-1+t-t^2/2+t^3/6
  have hd (t : ℝ) : HasDerivAt f (-(exp (-t)-1+t)+t^2/2) t := by
    have H := (((((hasDerivAt_id t).neg.exp.sub_const 1).add (hasDerivAt_id t)).sub
      ((hasDerivAt_pow 2 t).div_const 2)).add ((hasDerivAt_pow 3 t).div_const 6))
    convert H using 1
    · rfl
    · simp; ring
  have hm : MonotoneOn f (Ici 0) := by
    apply monotoneOn_of_deriv_nonneg (convex_Ici _) (fun t _ ↦ (hd t).continuousAt.continuousWithinAt)
    · intro t ht
      exact (hd t).differentiableAt.differentiableWithinAt
    · intro t ht
      rw [(hd t).deriv]
      linarith [(exp_neg_quad t (show 0≤t from interior_subset ht)).2]
  have h0 (t : ℝ) (ht : 0≤t) : 0≤f t := by
    have H := hm (show (0:ℝ)∈Ici 0 from le_rfl) ht ht
    simpa [f] using H
  refine ⟨h0 u hu,?_⟩
  let g (t : ℝ) := t^4/24-f t
  have hg (t : ℝ) : HasDerivAt g (f t) t := by
    have H := ((hasDerivAt_pow 4 t).div_const 24).sub (hd t)
    convert H using 1
    unfold f
    norm_num
    ring
  have hgm : MonotoneOn g (Ici 0) := by
    apply monotoneOn_of_deriv_nonneg (convex_Ici _) (fun t _ ↦ (hg t).continuousAt.continuousWithinAt)
    · intro t ht
      exact (hg t).differentiableAt.differentiableWithinAt
    · intro t ht
      rw [(hg t).deriv]
      exact h0 t (show 0≤t from interior_subset ht)
  have H := hgm (show (0:ℝ)∈Ici 0 from le_rfl) hu hu
  simp [g,f] at H
  linarith

theorem exp_moment (k : ℕ) :
    (∫ u in Ioi (0:ℝ),u^k*exp (-u))=(k.factorial:ℝ) := by
  have h := integral_rpow_mul_exp_neg_rpow (p:=1) (q:=(k:ℝ)) (by norm_num)
    (by linarith [Nat.cast_nonneg (α:=ℝ) k])
  simp only [Real.rpow_natCast,Real.rpow_one,div_one,one_div,inv_one,one_mul] at h
  rw [Real.Gamma_nat_eq_factorial] at h
  exact h

theorem mills_high {y : ℝ} (hy : 0<y) :
    0≤millsRatio y-(1-y⁻¹^2+3*y⁻¹^4-15*y⁻¹^6) ∧
    millsRatio y-(1-y⁻¹^2+3*y⁻¹^4-15*y⁻¹^6)≤105*y⁻¹^8 := by
  let μ := volume.restrict (Ioi (0:ℝ))
  let f (u : ℝ) := exp (-u-u^2/(2*y^2))
  let g (u : ℝ) := exp (-u)
  let e (u : ℝ) := u^2/(2*y^2)
  have hg : Integrable g μ := by
    simpa [g,μ,IntegrableOn] using integrableOn_exp_mul_Ioi (a:=(-1:ℝ)) (by norm_num) 0
  have hf : Integrable f μ := hg.mono' (by unfold f; exact (show Continuous (fun u : ℝ ↦ exp (-u-u^2/(2*y^2))) by fun_prop).aestronglyMeasurable)
    (ae_of_all _ fun u ↦ by unfold f g; rw [Real.norm_of_nonneg (exp_pos _).le]; exact exp_le_exp.mpr (sub_le_self _ (by positivity)))
  have hk (k : ℕ) : Integrable (fun u : ℝ ↦ u^k*exp (-u)) μ := by
    apply ((Burr.integrable_abs_pow_exp k (by norm_num : 0<(1:ℝ))).integrableOn
      (s:=Ioi (0:ℝ))).congr_fun _ measurableSet_Ioi
    intro u hu
    simp [abs_of_pos hu]
  have hE (k : ℕ) : Integrable (fun u ↦ g u*(e u)^k) μ := by
    apply ((hk (2*k)).const_mul ((2*y^2)⁻¹^k)).congr
    exact ae_of_all _ fun u ↦ by
      change (2*y^2)⁻¹^k*(u^(2*k)*exp (-u))=g u*(e u)^k
      unfold g e
      rw [div_pow,← pow_mul,div_eq_mul_inv,inv_pow]
      ring
  have hEval (k : ℕ) : (∫ u,g u*(e u)^k ∂μ)=((2*k).factorial:ℝ)/(2*y^2)^k := by
    have he (u : ℝ) : g u*(e u)^k=(2*y^2)⁻¹^k*(u^(2*k)*exp (-u)) := by
      unfold g e
      rw [div_pow,← pow_mul,div_eq_mul_inv,inv_pow]
      ring
    simp_rw [he,integral_const_mul]
    change _*(∫ u in Ioi (0:ℝ),u^(2*k)*exp (-u))=_
    rw [exp_moment,inv_pow,div_eq_mul_inv,mul_comm]
  let R (u : ℝ) := f u-g u+g u*e u-g u*(e u)^2/2+g u*(e u)^3/6
  have hR : Integrable R μ := (((hf.sub hg).add (by simpa using hE 1)).sub ((hE 2).div_const 2)).add ((hE 3).div_const 6)
  have hpoint (u : ℝ) : 0≤R u ∧ R u≤g u*(e u)^4/24 := by
    have H := exp_neg_cubic (e u) (by unfold e; positivity)
    have he : R u=g u*(exp (-e u)-1+e u-(e u)^2/2+(e u)^3/6) := by
      unfold R f g e
      rw [sub_eq_add_neg (-u),exp_add]
      ring
    rw [he]
    exact ⟨mul_nonneg (exp_pos _).le H.1,(mul_le_mul_of_nonneg_left H.2 (exp_pos _).le).trans_eq (by ring)⟩
  have h0 : 0≤∫ u,R u ∂μ := integral_nonneg fun u ↦ (hpoint u).1
  have h1 := integral_mono hR ((hE 4).div_const 24) (fun u ↦ (hpoint u).2)
  have hgval : (∫ u,g u ∂μ)=1 := by simpa [g,μ] using integral_exp_mul_Ioi (a:=(-1:ℝ)) (by norm_num) 0
  have hF : (∫ u,f u ∂μ)=millsRatio y := (mills_integral hy).symm
  have hRval : (∫ u,R u ∂μ)=millsRatio y-(1-y⁻¹^2+3*y⁻¹^4-15*y⁻¹^6) := by
    unfold R
    have hE1 : Integrable (fun u ↦ g u*e u) μ := by simpa using hE 1
    have hE1val := hEval 1
    simp only [pow_one] at hE1val
    rw [integral_add (f:=fun u ↦ f u-g u+g u*e u-g u*(e u)^2/2)
      (((hf.sub hg).add hE1).sub ((hE 2).div_const 2)) ((hE 3).div_const 6),
      integral_sub (f:=fun u ↦ f u-g u+g u*e u) ((hf.sub hg).add hE1) ((hE 2).div_const 2),
      integral_add (f:=fun u ↦ f u-g u) (hf.sub hg) hE1,integral_sub hf hg,
      integral_div,integral_div,hF,hgval,hE1val,hEval,hEval]
    norm_num
    field_simp [hy.ne']
    ring
  rw [hRval] at h0 h1
  rw [integral_div,hEval] at h1
  refine ⟨h0,h1.trans_eq ?_⟩
  norm_num
  field_simp [hy.ne']
  ring

theorem log_lip {a b : ℝ} (ha : 1/2≤a) (hb : 1/2≤b) :
    |log a-log b|≤2*|a-b| := by
  have ha0 : 0<a := by linarith
  have hb0 : 0<b := by linarith
  rcases le_total a b with h|h
  · have H := log_le_sub_one_of_pos (div_pos hb0 ha0)
    rw [log_div hb0.ne' ha0.ne'] at H
    have h1 := log_le_log ha0 h
    rw [abs_of_nonpos (sub_nonpos.mpr h1),abs_of_nonpos (sub_nonpos.mpr h)]
    have hB : (b-a)/a≤2*(b-a) := by
      apply (div_le_iff₀ ha0).mpr
      nlinarith only [mul_nonneg (sub_nonneg.mpr h) (show 0≤2*a-1 by linarith)]
    rw [show b/a-1=(b-a)/a by field_simp [ha0.ne']] at H
    linarith
  · have H := log_le_sub_one_of_pos (div_pos ha0 hb0)
    rw [log_div ha0.ne' hb0.ne'] at H
    have h1 := log_le_log hb0 h
    rw [abs_of_nonneg (sub_nonneg.mpr h1),abs_of_nonneg (sub_nonneg.mpr h)]
    have hB : (a-b)/b≤2*(a-b) := by
      apply (div_le_iff₀ hb0).mpr
      nlinarith only [mul_nonneg (sub_nonneg.mpr h) (show 0≤2*b-1 by linarith)]
    rw [show a/b-1=(a-b)/b by field_simp [hb0.ne']] at H
    linarith

/-- Uniform six-term Mills log expansion with an eighth-order remainder. -/
theorem log_mills_high {y : ℝ} (hy : 4≤y) :
    |log (millsRatio y)-(-y⁻¹^2+(5/2)*y⁻¹^4-(37/3)*y⁻¹^6)|≤3000*y⁻¹^8 := by
  have hy0 : 0<y := by linarith
  let x := y⁻¹^2
  have hx0 : 0≤x := sq_nonneg _
  have hx : x≤1/16 := by
    have H : y⁻¹≤(1/4:ℝ) := by simpa [one_div] using (inv_le_inv₀ hy0 (by norm_num : 0<(4:ℝ))).mpr hy
    unfold x
    nlinarith [pow_le_pow_left₀ (inv_nonneg.mpr hy0.le) H 2]
  let q := -x+3*x^2-15*x^3
  have hx1 : x≤1 := by linarith
  have hx2 : x^2≤x/16 := by nlinarith [mul_le_mul_of_nonneg_left hx hx0]
  have hx3 : x^3≤x/256 := by nlinarith only [mul_le_mul_of_nonneg_left hx2 hx0,mul_le_mul_of_nonneg_left hx (show 0≤x/16 by positivity)]
  have hq : |q|≤2*x := by
    unfold q
    apply abs_le.mpr
    constructor <;> nlinarith [sq_nonneg x,pow_nonneg hx0 3]
  have hq' : |q|<1 := hq.trans_lt (by linarith)
  have hM := mills_high hy0
  have he : 1-y⁻¹^2+3*y⁻¹^4-15*y⁻¹^6=1+q := by unfold q x; ring
  have he8 : y⁻¹^8=x^4 := by unfold x; ring
  rw [he,he8] at hM
  have hq0 : 1/2≤1+q := by linarith [(abs_le.mp hq).1,hx]
  have hm0 : 1/2≤millsRatio y := by linarith [hM.1]
  have hL := log_lip hm0 hq0
  rw [abs_of_nonneg hM.1] at hL
  have hL' : |log (millsRatio y)-log (1+q)|≤210*x^4 := by linarith [hL,hM.2]
  have H := abs_log_sub_add_sum_range_le (x:=-q) (by simpa using hq') 3
  norm_num [Finset.sum_range_succ,abs_neg] at H
  have hR : |log (1+q)-(q-q^2/2+q^3/3)|≤32*x^4 := by
    have he : log (1+q)-(q-q^2/2+q^3/3)=-q+q^2/2-q^3/3+log (1+q) := by ring
    rw [he]
    rw [show (-q)^3= -(q^3) by ring,neg_div,← sub_eq_add_neg] at H
    apply H.trans
    apply (div_le_iff₀ (sub_pos.mpr hq')).mpr
    have hP := pow_le_pow_left₀ (abs_nonneg _) hq 4
    have hhalf : 1/2≤1-|q| := by linarith
    nlinarith only [hP,mul_le_mul_of_nonneg_left hhalf (show 0≤32*x^4 by positivity)]
  have hP : |q-q^2/2+q^3/3-(-x+(5/2)*x^2-(37/3)*x^3)|≤2211*x^4 := by
    have he : q-q^2/2+q^3/3-(-x+(5/2)*x^2-(37/3)*x^3)=
        x^4*(-1125*x^5+675*x^4-360*x^3-(27/2)*x^2+21*x-33/2) := by unfold q; ring
    rw [he,abs_mul,abs_of_nonneg (pow_nonneg hx0 _)]
    rw [mul_comm (2211:ℝ)]
    apply mul_le_mul_of_nonneg_left _ (pow_nonneg hx0 _)
    have hpow (k : ℕ) : 0≤x^k ∧ x^k≤1 := ⟨pow_nonneg hx0 _,pow_le_one₀ hx0 hx1⟩
    apply abs_le.mpr
    constructor <;> linarith [(hpow 5).1,(hpow 5).2,(hpow 4).1,(hpow 4).2,(hpow 3).1,(hpow 3).2,(hpow 2).1,(hpow 2).2]
  have h4' : y⁻¹^4=x^2 := by unfold x; ring
  have h6' : y⁻¹^6=x^3 := by unfold x; ring
  change |log (millsRatio y)-(-x+(5/2)*y⁻¹^4-(37/3)*y⁻¹^6)|≤_
  rw [h4',h6',he8]
  calc
    _ = |(log (millsRatio y)-log (1+q))+(log (1+q)-(q-q^2/2+q^3/3))+
      (q-q^2/2+q^3/3-(-x+(5/2)*x^2-(37/3)*x^3))| := by congr 1; ring
    _ ≤ _ := (abs_add_le ..).trans (by
      have H := (abs_add_le (log (millsRatio y)-log (1+q)) (log (1+q)-(q-q^2/2+q^3/3))).trans (add_le_add hL' hR)
      linarith only [H,hP,pow_nonneg hx0 4])

#print axioms log_mills_high
#print axioms mills_high
end Asymptotics.LeftEMGMillsHighOrder
