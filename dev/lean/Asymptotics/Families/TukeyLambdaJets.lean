module

public import Asymptotics.Families.TukeyLambdaDifferential
import Mathlib.Analysis.InnerProductSpace.Calculus

set_option linter.style.header false

/-! # Tail-normalized differential bounds for negative Tukey lambda

The normalized powers remove the apparent singularity of differentiating
the inverse quantile. Bounds are allowed to be polynomial in the logarithms
of the two quantile probabilities, which have all moments.
-/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal InnerProductSpace
namespace Asymptotics.TukeyLambdaRegular

open UnivariateML.TLHeldScale (Q)

noncomputable def tailProb (i : Fin 2) (x : ℝ) (p : V) :=
  if i=0 then probCoord x p else 1-probCoord x p

noncomputable def T (i j : Fin 2) (x : ℝ) (p : V) :=
  (tailProb i x p)^(p 2)/(tailProb j x p*jac (p 2) (probCoord x p))

noncomputable def R (j : Fin 2) (x : ℝ) (p : V) :=
  1/(tailProb j x p*jac (p 2) (probCoord x p))

noncomputable def L (x : ℝ) (p : V) :=
  1+|log (tailProb 0 x p)|+|log (tailProb 1 x p)|

theorem tailProb_mem {p : V} (hp : p∈domain) (x : ℝ) (i : Fin 2) :
    tailProb i x p∈Ioo (0:ℝ) 1 := by
  have h := (probCoord_fields hp x).1
  fin_cases i
  · exact h
  · exact ⟨sub_pos.mpr h.2,by simp [tailProb]; linarith [h.1]⟩

theorem L_ge_one (x : ℝ) (p : V) : 1≤L x p := by
  unfold L
  linarith [abs_nonneg (log (tailProb 0 x p)),abs_nonneg (log (tailProb 1 x p))]

theorem log_tail_le (x : ℝ) (p : V) (i : Fin 2) : |log (tailProb i x p)|≤L x p := by
  fin_cases i
  · change |log (tailProb 0 x p)|≤L x p
    unfold L; linarith [abs_nonneg (log (tailProb 1 x p))]
  · change |log (tailProb 1 x p)|≤L x p
    unfold L; linarith [abs_nonneg (log (tailProb 0 x p))]

theorem tailPower_le_jac {p : V} (hp : p∈domain) (x : ℝ) (i : Fin 2) :
    (tailProb i x p)^(p 2-1)≤jac (p 2) (probCoord x p) := by
  have h := (probCoord_fields hp x).1
  fin_cases i
  · exact le_add_of_nonneg_right (rpow_nonneg (sub_nonneg.mpr h.2.le) _)
  · exact le_add_of_nonneg_left (rpow_nonneg h.1.le _)

theorem T_mem {p : V} (hp : p∈domain) (x : ℝ) (i j : Fin 2) : T i j x p∈Icc (0:ℝ) 1 := by
  let a := tailProb i x p
  let b := tailProb j x p
  let J := jac (p 2) (probCoord x p)
  have ha := tailProb_mem hp x i
  have hb := tailProb_mem hp x j
  have hJ : 0<J := jac_pos (probCoord_fields hp x).1
  have hone (t : ℝ) (ht : 0<t) : t^(p 2)=t*t^(p 2-1) := by
    calc
      t^(p 2)=t^((1:ℝ)+(p 2-1)) := by congr 1 <;> ring
      _ = t*t^(p 2-1) := by rw [rpow_add ht,rpow_one]
  refine ⟨div_nonneg (rpow_nonneg ha.1.le _) (mul_pos hb.1 hJ).le,?_⟩
  change a^(p 2)/(b*J)≤1
  apply (div_le_one (mul_pos hb.1 hJ)).mpr
  rcases le_total a b with hab|hab
  · rw [hone a ha.1]
    exact mul_le_mul hab (tailPower_le_jac hp x i) (rpow_nonneg ha.1.le _) hb.1.le
  · exact (rpow_le_rpow_of_nonpos hb.1 hab hp.2.2.le).trans (by
      rw [hone b hb.1]
      exact mul_le_mul_of_nonneg_left (tailPower_le_jac hp x j) hb.1.le)

theorem R_mem {p : V} (hp : p∈domain) (x : ℝ) (j : Fin 2) : R j x p∈Icc (0:ℝ) 1 := by
  have hb := tailProb_mem hp x j
  have hJ := jac_pos (l:=p 2) (probCoord_fields hp x).1
  have ht := T_mem hp x j j
  refine ⟨div_nonneg one_pos.le (mul_pos hb.1 hJ).le,?_⟩
  exact (div_le_div_of_nonneg_right
    (one_le_rpow_of_pos_of_le_one_of_nonpos hb.1 hb.2.le hp.2.2.le)
    (mul_pos hb.1 hJ).le).trans ht.2

theorem Q_ratio {p : V} (hp : p∈domain) (x : ℝ) (j : Fin 2) :
    Q (p 2) (probCoord x p)/(tailProb j x p*jac (p 2) (probCoord x p)) =
      (T 0 j x p-T 1 j x p)/p 2 := by
  have hs := hp.2.2.ne
  have hb := (tailProb_mem hp x j).1
  have hJ := jac_pos (l:=p 2) (probCoord_fields hp x).1
  unfold Q
  rw [if_neg hs]
  unfold UnivariateML.LocScaleTukeyLambda.quantile T
  change (probCoord x p ^ p 2-(1-probCoord x p)^p 2)/p 2/
      (tailProb j x p*jac (p 2) (probCoord x p))=
    (probCoord x p ^ p 2/(tailProb j x p*jac (p 2) (probCoord x p))-
      (1-probCoord x p)^p 2/(tailProb j x p*jac (p 2) (probCoord x p)))/p 2
  ring

theorem quantL_ratio {p : V} (hp : p∈domain) (x : ℝ) (j : Fin 2) :
    quantL (p 2) (probCoord x p)/(tailProb j x p*jac (p 2) (probCoord x p)) =
      (T 0 j x p*log (tailProb 0 x p)-T 1 j x p*log (tailProb 1 x p)-
        (T 0 j x p-T 1 j x p)/p 2)/p 2 := by
  have hQ := Q_ratio hp x j
  have hb := (tailProb_mem hp x j).1
  have hJ := jac_pos (l:=p 2) (probCoord_fields hp x).1
  unfold quantL
  let d := tailProb j x p*jac (p 2) (probCoord x p)
  have he : (probCoord x p ^ p 2*log (probCoord x p)-
        (1-probCoord x p)^p 2*log (1-probCoord x p)-Q (p 2) (probCoord x p))/p 2/d =
      ((probCoord x p ^ p 2*log (probCoord x p)-
        (1-probCoord x p)^p 2*log (1-probCoord x p))/d-
        Q (p 2) (probCoord x p)/d)/p 2 := by ring
  rw [he]
  change _ = _
  rw [show Q (p 2) (probCoord x p)/d=(T 0 j x p-T 1 j x p)/p 2 from hQ]
  unfold T
  change ((probCoord x p ^ p 2*log (probCoord x p)-
    (1-probCoord x p)^p 2*log (1-probCoord x p))/d -
    (probCoord x p ^ p 2/d-(1-probCoord x p)^p 2/d)/p 2)/p 2 =
      (probCoord x p ^ p 2/d*log (probCoord x p)-
      (1-probCoord x p)^p 2/d*log (1-probCoord x p)-
      (probCoord x p ^ p 2/d-(1-probCoord x p)^p 2/d)/p 2)/p 2
  ring

theorem abs_T_le {p : V} (hp : p∈domain) (x : ℝ) (i j : Fin 2) : |T i j x p|≤1 := by
  rw [abs_of_nonneg (T_mem hp x i j).1]
  exact (T_mem hp x i j).2

theorem abs_R_le {p : V} (hp : p∈domain) (x : ℝ) (j : Fin 2) : |R j x p|≤1 := by
  rw [abs_of_nonneg (R_mem hp x j).1]
  exact (R_mem hp x j).2

theorem abs_sub_le' {a b A B : ℝ} (ha : |a|≤A) (hb : |b|≤B) : |a-b|≤A+B :=
  (abs_sub _ _).trans (add_le_add ha hb)

theorem quantL_ratio_bound {p : V} (hp : p∈domain) (x : ℝ) (j : Fin 2)
    {K : ℝ} (hK : 1≤K) (hl : |(p 2)⁻¹|≤K) :
    |quantL (p 2) (probCoord x p)/(tailProb j x p*jac (p 2) (probCoord x p))|≤4*K^2*L x p := by
  have hL := L_ge_one x p
  have ht0 := abs_T_le hp x 0 j
  have ht1 := abs_T_le hp x 1 j
  have hlog0 := log_tail_le x p 0
  have hlog1 := log_tail_le x p 1
  rw [quantL_ratio hp,abs_div,div_eq_mul_inv,← abs_inv]
  have h1 : |T 0 j x p*log (tailProb 0 x p)|≤L x p := by
    rw [abs_mul]
    exact (mul_le_mul ht0 hlog0 (abs_nonneg _) zero_le_one).trans_eq (one_mul _)
  have h2 : |T 1 j x p*log (tailProb 1 x p)|≤L x p := by
    rw [abs_mul]
    exact (mul_le_mul ht1 hlog1 (abs_nonneg _) zero_le_one).trans_eq (one_mul _)
  have h3 : |(T 0 j x p-T 1 j x p)/p 2|≤2*K := by
    rw [div_eq_mul_inv,abs_mul]
    exact mul_le_mul (by linarith [abs_sub_le' ht0 ht1] : |T 0 j x p-T 1 j x p|≤2)
      hl (abs_nonneg _) (by norm_num)
  have h4 := abs_sub_le' (abs_sub_le' h1 h2) h3
  refine (mul_le_mul h4 hl (abs_nonneg _) (by linarith)).trans ?_
  nlinarith only [mul_nonneg (show 0≤K-1 by linarith) (show 0≤K*L x p by positivity),
    mul_nonneg (show 0≤L x p-1 by linarith) (sq_nonneg K)]

theorem Q_ratio_bound {p : V} (hp : p∈domain) (x : ℝ) (j : Fin 2)
    {K : ℝ} (hl : |(p 2)⁻¹|≤K) :
    |Q (p 2) (probCoord x p)/(tailProb j x p*jac (p 2) (probCoord x p))|≤2*K := by
  rw [Q_ratio hp,div_eq_mul_inv,abs_mul]
  exact mul_le_mul (by linarith [abs_sub_le' (abs_T_le hp x 0 j) (abs_T_le hp x 1 j)])
    hl (abs_nonneg _) (by norm_num)

theorem prob_fderiv_relative_bound {p : V} (hp : p∈domain) (x : ℝ) (v : V)
    (hv : ‖v‖≤1) (j : Fin 2) {K : ℝ} (hK : 1≤K)
    (hs : (p 1)⁻¹≤K) (hl : |(p 2)⁻¹|≤K) :
    |fderiv ℝ (probCoord x) p v/tailProb j x p|≤7*K^2*L x p := by
  have hJ := jac_pos (l:=p 2) (probCoord_fields hp x).1
  have hb := (tailProb_mem hp x j).1
  have hcoord (i : Fin 3) : |v i|≤1 := (PiLp.norm_apply_le v i).trans hv
  have hL := L_ge_one x p
  have hsinv : |(p 1)⁻¹|≤K := by rw [abs_of_nonneg (inv_nonneg.mpr hp.1.le)]; exact hs
  have he : fderiv ℝ (probCoord x) p v/tailProb j x p =
      -v 0*(p 1)⁻¹*R j x p-
      (v 1*(p 1)⁻¹)*(Q (p 2) (probCoord x p)/(tailProb j x p*jac (p 2) (probCoord x p)))-
      v 2*(quantL (p 2) (probCoord x p)/(tailProb j x p*jac (p 2) (probCoord x p))) := by
    rw [probCoord_fderiv hp, (probCoord_fields hp x).2]
    unfold R
    field_simp [hp.1.ne',hb.ne',hJ.ne'] <;> ring
  rw [he]
  have h1 : |-v 0*(p 1)⁻¹*R j x p|≤K := by
    simp only [abs_mul,abs_neg]
    have h := mul_le_mul (hcoord 0) hsinv (abs_nonneg _) zero_le_one
    exact (mul_le_mul (by simpa using h) (abs_R_le hp x j) (abs_nonneg _) (by linarith : 0≤K)).trans_eq (mul_one _)
  have h2 : |(v 1*(p 1)⁻¹)*(Q (p 2) (probCoord x p)/(tailProb j x p*jac (p 2) (probCoord x p)))|≤2*K^2 := by
    rw [abs_mul,abs_mul]
    have h := mul_le_mul (hcoord 1) hsinv (abs_nonneg _) zero_le_one
    have h' : |v 1| * |(p 1)⁻¹|≤K := by simpa using h
    calc
      _ ≤ K*(2*K) := mul_le_mul h' (Q_ratio_bound hp x j hl) (abs_nonneg _) (by linarith)
      _ = _ := by ring
  have h3 : |v 2*(quantL (p 2) (probCoord x p)/(tailProb j x p*jac (p 2) (probCoord x p)))|≤4*K^2*L x p := by
    rw [abs_mul]
    exact (mul_le_mul (hcoord 2) (quantL_ratio_bound hp x j hK hl) (abs_nonneg _) zero_le_one).trans_eq (one_mul _)
  refine (abs_sub_le' (abs_sub_le' h1 h2) h3).trans ?_
  nlinarith only [mul_nonneg (show 0≤K-1 by linarith) (show 0≤K by linarith),
    mul_nonneg (show 0≤L x p-1 by linarith) (sq_nonneg K)]

noncomputable def path (p v : V) (t : ℝ) := p+t • v

theorem path_zero (p v : V) : path p v 0=p := by simp [path]

theorem path_deriv (p v : V) : HasDerivAt (path p v) v 0 := by
  have h := ((hasDerivAt_id (0:ℝ)).smul_const v).const_add p
  rw [one_smul] at h
  exact h

theorem coord_path_deriv (p v : V) (i : Fin 3) :
    HasDerivAt (fun t ↦ path p v t i) (v i) 0 :=
  (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i).hasFDerivAt.comp_hasDerivAt 0 (path_deriv p v)

theorem prob_path_deriv {p : V} (hp : p∈domain) (x : ℝ) (v : V) :
    HasDerivAt (fun t ↦ probCoord x (path p v t)) (fderiv ℝ (probCoord x) p v) 0 := by
  have hd : HasFDerivAt (probCoord x) (fderiv ℝ (probCoord x) p) (path p v 0) := by
    rw [path_zero]; exact (probCoord_analytic hp x).differentiableAt.hasFDerivAt
  exact hd.comp_hasDerivAt 0 (path_deriv p v)

noncomputable def tailDot (i : Fin 2) (x : ℝ) (p v : V) :=
  if i=0 then fderiv ℝ (probCoord x) p v else -fderiv ℝ (probCoord x) p v

theorem tail_path_deriv {p : V} (hp : p∈domain) (x : ℝ) (v : V) (i : Fin 2) :
    HasDerivAt (fun t ↦ tailProb i x (path p v t)) (tailDot i x p v) 0 := by
  fin_cases i
  · exact prob_path_deriv hp x v
  · exact (prob_path_deriv hp x v).const_sub 1

theorem tailDot_bound {p : V} (hp : p∈domain) (x : ℝ) (v : V)
    (hv : ‖v‖≤1) (j : Fin 2) {K : ℝ} (hK : 1≤K)
    (hs : (p 1)⁻¹≤K) (hl : |(p 2)⁻¹|≤K) :
    |tailDot j x p v/tailProb j x p|≤7*K^2*L x p := by
  have h := prob_fderiv_relative_bound hp x v hv j hK hs hl
  unfold tailDot
  split_ifs
  · exact h
  · rw [neg_div,abs_neg]; exact h

theorem T_diag {p : V} (hp : p∈domain) (x : ℝ) (i : Fin 2) :
    T i i x p=(tailProb i x p)^(p 2-1)/jac (p 2) (probCoord x p) := by
  have ha := (tailProb_mem hp x i).1
  have hj := jac_pos (l:=p 2) (probCoord_fields hp x).1
  unfold T
  rw [show (tailProb i x p)^(p 2)=(tailProb i x p)* (tailProb i x p)^(p 2-1) by
    calc
      _ = (tailProb i x p)^((1:ℝ)+(p 2-1)) := by congr 1 <;> ring
      _ = _ := by rw [rpow_add ha,rpow_one]]
  exact mul_div_mul_left _ _ ha.ne'

noncomputable def jacDot (x : ℝ) (p v : V) :=
  ∑ i : Fin 2, (tailProb i x p)^(p 2-1) *
    (v 2*log (tailProb i x p)+(p 2-1)*(tailDot i x p v/tailProb i x p))

theorem jac_path_deriv {p : V} (hp : p∈domain) (x : ℝ) (v : V) :
    HasDerivAt (fun t ↦ jac (path p v t 2) (probCoord x (path p v t))) (jacDot x p v) 0 := by
  have hL := (coord_path_deriv p v 2).sub_const 1
  have h (i : Fin 2) : HasDerivAt
      (fun t ↦ (tailProb i x (path p v t))^(path p v t 2-1))
      ((tailProb i x p)^(p 2-1) *
        (v 2*log (tailProb i x p)+(p 2-1)*(tailDot i x p v/tailProb i x p))) 0 := by
    have hh := (tail_path_deriv hp x v i).rpow hL (by rw [path_zero]; exact (tailProb_mem hp x i).1)
    apply hh.congr_deriv
    simp only [path_zero]
    rw [rpow_sub (tailProb_mem hp x i).1,rpow_one]
    ring
  have hh := (h 0).add (h 1)
  unfold jacDot
  rw [Fin.sum_univ_two]
  exact hh

theorem jacDot_bound {p : V} (hp : p∈domain) (x : ℝ) (v : V)
    (hv : ‖v‖≤1) {K : ℝ} (hK : 1≤K)
    (hs : (p 1)⁻¹≤K) (hl : |(p 2)⁻¹|≤K) :
    |jacDot x p v/jac (p 2) (probCoord x p)|≤30*K^2*L x p := by
  have hv2 : |v 2|≤1 := (PiLp.norm_apply_le v 2).trans hv
  have hshape : |p 2-1|≤2 := by rw [abs_le]; constructor <;> linarith [hp.2.1,hp.2.2]
  have hL := L_ge_one x p
  have hK2 : 1≤K^2 := by nlinarith
  have hsum (i : Fin 2) : |T i i x p*
      (v 2*log (tailProb i x p)+(p 2-1)*(tailDot i x p v/tailProb i x p))|≤15*K^2*L x p := by
    have h1 : |v 2*log (tailProb i x p)|≤L x p := by
      rw [abs_mul]
      exact (mul_le_mul hv2 (log_tail_le x p i) (abs_nonneg _) zero_le_one).trans_eq (one_mul _)
    have h2 : |(p 2-1)*(tailDot i x p v/tailProb i x p)|≤14*K^2*L x p := by
      rw [abs_mul]
      exact (mul_le_mul hshape (tailDot_bound hp x v hv i hK hs hl)
        (abs_nonneg _) (by norm_num)).trans_eq (by ring)
    rw [abs_mul]
    have h3 := (abs_add_le _ _).trans (add_le_add h1 h2)
    refine (mul_le_mul (abs_T_le hp x i i) h3 (abs_nonneg _) zero_le_one).trans ?_
    nlinarith [mul_nonneg (sub_nonneg.mpr hK2) (show 0≤L x p by linarith)]
  unfold jacDot
  rw [Fin.sum_univ_two,add_div]
  have he (i : Fin 2) :
      (tailProb i x p)^(p 2-1) *
        (v 2*log (tailProb i x p)+(p 2-1)*(tailDot i x p v/tailProb i x p))/
        jac (p 2) (probCoord x p) =
      T i i x p*(v 2*log (tailProb i x p)+(p 2-1)*(tailDot i x p v/tailProb i x p)) := by
    rw [T_diag hp]
    ring
  rw [he 0,he 1]
  exact (abs_add_le _ _).trans ((add_le_add (hsum 0) (hsum 1)).trans_eq (by ring))

theorem T_path_deriv {p : V} (hp : p∈domain) (x : ℝ) (v : V) (i j : Fin 2) :
    HasDerivAt (fun t ↦ T i j x (path p v t))
      (T i j x p*(v 2*log (tailProb i x p)+p 2*(tailDot i x p v/tailProb i x p)-
        tailDot j x p v/tailProb j x p-jacDot x p v/jac (p 2) (probCoord x p))) 0 := by
  have hi := (tailProb_mem hp x i).1
  have hj := (tailProb_mem hp x j).1
  have hJ := jac_pos (l:=p 2) (probCoord_fields hp x).1
  have hA := (tail_path_deriv hp x v i).rpow (coord_path_deriv p v 2)
    (by rw [path_zero]; exact hi)
  have hB := (tail_path_deriv hp x v j).mul (jac_path_deriv hp x v)
  have h := hA.div hB (by simp only [Pi.mul_apply,path_zero]; exact (mul_pos hj hJ).ne')
  apply h.congr_deriv
  simp only [Pi.mul_apply,path_zero,T]
  rw [rpow_sub hi,rpow_one]
  field_simp [hi.ne',hj.ne',hJ.ne']
  ring

theorem R_path_deriv {p : V} (hp : p∈domain) (x : ℝ) (v : V) (j : Fin 2) :
    HasDerivAt (fun t ↦ R j x (path p v t))
      (R j x p*(-tailDot j x p v/tailProb j x p-jacDot x p v/jac (p 2) (probCoord x p))) 0 := by
  have hj := (tailProb_mem hp x j).1
  have hJ := jac_pos (l:=p 2) (probCoord_fields hp x).1
  have hB := (tail_path_deriv hp x v j).mul (jac_path_deriv hp x v)
  have h := (hasDerivAt_const (0:ℝ) (1:ℝ)).div hB (by simp only [Pi.mul_apply,path_zero]; exact (mul_pos hj hJ).ne')
  apply h.congr_deriv
  simp only [Pi.mul_apply,path_zero,R]
  field_simp [hj.ne',hJ.ne']
  ring

/-- Value and directional derivative bounds for scalar factors. -/
def JetBound (f : ℝ→ℝ) (b : ℝ) : Prop :=
  ∃ d, HasDerivAt f d 0 ∧ |f 0|≤b ∧ |d|≤b

namespace JetBound

theorem mono {f : ℝ→ℝ} {a b : ℝ} (h : JetBound f a) (hab : a≤b) : JetBound f b := by
  obtain ⟨d,hd,h0,h1⟩ := h
  exact ⟨d,hd,h0.trans hab,h1.trans hab⟩

theorem nonneg {f : ℝ→ℝ} {a : ℝ} (h : JetBound f a) : 0≤a := by
  obtain ⟨d,hd,h0,h1⟩ := h
  exact (abs_nonneg _).trans h0

theorem const (a : ℝ) : JetBound (fun _ ↦ a) |a| :=
  ⟨0,hasDerivAt_const 0 _,le_rfl,by simp⟩

theorem add {f g : ℝ→ℝ} {a b : ℝ} (h : JetBound f a) (k : JetBound g b) :
    JetBound (fun t ↦ f t+g t) (a+b) := by
  obtain ⟨d,hd,h0,h1⟩ := h
  obtain ⟨e,he,k0,k1⟩ := k
  exact ⟨d+e,hd.add he,(abs_add_le _ _).trans (add_le_add h0 k0),
    (abs_add_le _ _).trans (add_le_add h1 k1)⟩

theorem neg {f : ℝ→ℝ} {a : ℝ} (h : JetBound f a) : JetBound (fun t ↦ -f t) a := by
  obtain ⟨d,hd,h0,h1⟩ := h
  exact ⟨-d,hd.neg,by simpa using h0,by simpa using h1⟩

theorem sub {f g : ℝ→ℝ} {a b : ℝ} (h : JetBound f a) (k : JetBound g b) :
    JetBound (fun t ↦ f t-g t) (a+b) := by
  simpa only [sub_eq_add_neg] using h.add k.neg

theorem mul {f g : ℝ→ℝ} {a b : ℝ} (h : JetBound f a) (k : JetBound g b) :
    JetBound (fun t ↦ f t*g t) (2*a*b) := by
  have ha := h.nonneg
  have hb := k.nonneg
  obtain ⟨d,hd,h0,h1⟩ := h
  obtain ⟨e,he,k0,k1⟩ := k
  refine ⟨d*g 0+f 0*e,hd.mul he,?_,?_⟩
  · rw [abs_mul]
    exact (mul_le_mul h0 k0 (abs_nonneg _) ha).trans (by nlinarith)
  · refine (abs_add_le _ _).trans ?_
    rw [abs_mul,abs_mul]
    exact (add_le_add (mul_le_mul h1 k0 (abs_nonneg _) ha)
      (mul_le_mul h0 k1 (abs_nonneg _) ha)).trans_eq (by ring)

theorem congr {f g : ℝ→ℝ} {b : ℝ} (h : JetBound f b) (he : f=ᶠ[𝓝 (0:ℝ)] g) :
    JetBound g b := by
  obtain ⟨d,hd,h0,h1⟩ := h
  exact ⟨d,hd.congr_of_eventuallyEq he.symm,by rw [← he.eq_of_nhds]; exact h0,h1⟩

end JetBound

theorem T_jet {p : V} (hp : p∈domain) (x : ℝ) (v : V) (hv : ‖v‖≤1)
    {K : ℝ} (hK : 1≤K) (hs : (p 1)⁻¹≤K) (hl : |(p 2)⁻¹|≤K) (i j : Fin 2) :
    JetBound (fun t ↦ T i j x (path p v t)) (50*K^2*L x p) := by
  have hK2 : 1≤K^2 := by nlinarith
  have hL := L_ge_one x p
  have hv2 : |v 2|≤1 := (PiLp.norm_apply_le v 2).trans hv
  have hshape : |p 2|≤1 := by rw [abs_le]; constructor <;> linarith [hp.2.1,hp.2.2]
  have h1 : |v 2*log (tailProb i x p)|≤L x p := by
    rw [abs_mul]
    exact (mul_le_mul hv2 (log_tail_le x p i) (abs_nonneg _) zero_le_one).trans_eq (one_mul _)
  have h2 : |p 2*(tailDot i x p v/tailProb i x p)|≤7*K^2*L x p := by
    rw [abs_mul]
    exact (mul_le_mul hshape (tailDot_bound hp x v hv i hK hs hl) (abs_nonneg _) zero_le_one).trans_eq (one_mul _)
  have h3 := abs_sub_le' ((abs_add_le _ _).trans (add_le_add h1 h2))
    (tailDot_bound hp x v hv j hK hs hl)
  have h4 := abs_sub_le' h3 (jacDot_bound hp x v hv hK hs hl)
  refine ⟨_,T_path_deriv hp x v i j,?_,?_⟩
  · change |T i j x (path p v 0)|≤_
    rw [path_zero]
    exact (abs_T_le hp x i j).trans (by nlinarith [mul_nonneg (sub_nonneg.mpr hK2) (show 0≤L x p by linarith)])
  · rw [abs_mul]
    refine (mul_le_mul (abs_T_le hp x i j) h4 (abs_nonneg _) zero_le_one).trans ?_
    nlinarith [mul_nonneg (sub_nonneg.mpr hK2) (show 0≤L x p by linarith)]

theorem R_jet {p : V} (hp : p∈domain) (x : ℝ) (v : V) (hv : ‖v‖≤1)
    {K : ℝ} (hK : 1≤K) (hs : (p 1)⁻¹≤K) (hl : |(p 2)⁻¹|≤K) (j : Fin 2) :
    JetBound (fun t ↦ R j x (path p v t)) (50*K^2*L x p) := by
  have hK2 : 1≤K^2 := by nlinarith
  have hL := L_ge_one x p
  refine ⟨_,R_path_deriv hp x v j,?_,?_⟩
  · change |R j x (path p v 0)|≤_
    rw [path_zero]
    exact (abs_R_le hp x j).trans (by nlinarith [mul_nonneg (sub_nonneg.mpr hK2) (show 0≤L x p by linarith)])
  · rw [abs_mul]
    have h := abs_sub_le' (show |-tailDot j x p v/tailProb j x p|≤7*K^2*L x p by
      rw [neg_div,abs_neg]; exact tailDot_bound hp x v hv j hK hs hl)
      (jacDot_bound hp x v hv hK hs hl)
    refine (mul_le_mul (abs_R_le hp x j) h (abs_nonneg _) zero_le_one).trans ?_
    nlinarith [mul_nonneg (sub_nonneg.mpr hK2) (show 0≤L x p by linarith)]

theorem logTail_jet {p : V} (hp : p∈domain) (x : ℝ) (v : V) (hv : ‖v‖≤1)
    {K : ℝ} (hK : 1≤K) (hs : (p 1)⁻¹≤K) (hl : |(p 2)⁻¹|≤K) (j : Fin 2) :
    JetBound (fun t ↦ log (tailProb j x (path p v t))) (50*K^2*L x p) := by
  have hK2 : 1≤K^2 := by nlinarith
  have hL := L_ge_one x p
  have hd := (tail_path_deriv hp x v j).log (by rw [path_zero]; exact (tailProb_mem hp x j).1.ne')
  rw [path_zero] at hd
  refine ⟨_,hd,?_,?_⟩
  · change |log (tailProb j x (path p v 0))|≤_
    rw [path_zero]
    exact (log_tail_le x p j).trans
      (by nlinarith [mul_nonneg (sub_nonneg.mpr hK2) (show 0≤L x p by linarith)])
  · exact (tailDot_bound hp x v hv j hK hs hl).trans
      (by nlinarith [mul_nonneg (sq_nonneg K) (show 0≤L x p by linarith)])

noncomputable def normQuant (x : ℝ) (p : V) (j : Fin 2) :=
  (T 0 j x p-T 1 j x p)*(p 2)⁻¹

noncomputable def normQuantL (x : ℝ) (p : V) (j : Fin 2) :=
  (T 0 j x p*log (tailProb 0 x p)-T 1 j x p*log (tailProb 1 x p)-normQuant x p j)*(p 2)⁻¹

noncomputable def normScore (x : ℝ) (p : V) (i : Fin 3) :=
  ![(p 2-1)*(p 1)⁻¹*(T 0 0 x p*R 0 x p-T 1 1 x p*R 1 x p),
    -(p 1)⁻¹+(p 2-1)*(p 1)⁻¹*(T 0 0 x p*normQuant x p 0-T 1 1 x p*normQuant x p 1),
    -(T 0 0 x p*log (tailProb 0 x p)+T 1 1 x p*log (tailProb 1 x p))+
     (p 2-1)*(T 0 0 x p*normQuantL x p 0-T 1 1 x p*normQuantL x p 1)] i

theorem normScore_eq {p : V} (hp : p∈domain) (x : ℝ) (i : Fin 3) :
    normScore x p i=scoreCoord x p i := by
  have hQ (j : Fin 2) : normQuant x p j=Q (p 2) (probCoord x p)/
      (tailProb j x p*jac (p 2) (probCoord x p)) := by
    rw [Q_ratio hp,normQuant,div_eq_mul_inv]
  have hQL (j : Fin 2) : normQuantL x p j=quantL (p 2) (probCoord x p)/
      (tailProb j x p*jac (p 2) (probCoord x p)) := by
    rw [quantL_ratio hp,normQuantL,normQuant]
    ring
  let u := probCoord x p
  have hu := (probCoord_fields hp x).1
  have hJ := jac_pos (l:=p 2) hu
  have hu1 : 0<1-u := sub_pos.mpr hu.2
  have he₁ : u^(p 2-2)=u^(p 2-1)/u := by
    rw [show p 2-2=p 2-1-1 by ring,rpow_sub hu.1,rpow_one]
  have he₂ : (1-u)^(p 2-2)=(1-u)^(p 2-1)/(1-u) := by
    rw [show p 2-2=p 2-1-1 by ring,rpow_sub hu1,rpow_one]
  fin_cases i
  · change (p 2-1)*(p 1)⁻¹*(T 0 0 x p*R 0 x p-T 1 1 x p*R 1 x p)=
      jacU (p 2) u/(p 1*jac (p 2) u^2)
    rw [T_diag hp,T_diag hp]
    unfold R jacU
    change (p 2-1)*(p 1)⁻¹*(u^(p 2-1)/jac (p 2) u*(1/(u*jac (p 2) u))-
      (1-u)^(p 2-1)/jac (p 2) u*(1/((1-u)*jac (p 2) u)))=_
    rw [he₁,he₂]
    field_simp [hp.1.ne',hJ.ne',hu.1.ne',hu1.ne']
  · change -(p 1)⁻¹+(p 2-1)*(p 1)⁻¹*(T 0 0 x p*normQuant x p 0-T 1 1 x p*normQuant x p 1)=
      -1/p 1+jacU (p 2) u*(x-p 0)/(p 1^2*jac (p 2) u^2)
    rw [hQ,hQ,T_diag hp,T_diag hp,(probCoord_fields hp x).2]
    unfold jacU
    change -(p 1)⁻¹+(p 2-1)*(p 1)⁻¹*
      (u^(p 2-1)/jac (p 2) u*((x-p 0)/p 1/(u*jac (p 2) u))-
       (1-u)^(p 2-1)/jac (p 2) u*((x-p 0)/p 1/((1-u)*jac (p 2) u)))=_
    rw [he₁,he₂]
    field_simp [hp.1.ne',hJ.ne',hu.1.ne',hu1.ne']
  · change -(T 0 0 x p*log (tailProb 0 x p)+T 1 1 x p*log (tailProb 1 x p))+
      (p 2-1)*(T 0 0 x p*normQuantL x p 0-T 1 1 x p*normQuantL x p 1)=
      -jacL (p 2) u/jac (p 2) u+jacU (p 2) u*quantL (p 2) u/jac (p 2) u^2
    rw [hQL,hQL,T_diag hp,T_diag hp]
    unfold jacU jacL
    change -(u^(p 2-1)/jac (p 2) u*log u+(1-u)^(p 2-1)/jac (p 2) u*log (1-u))+
      (p 2-1)*(u^(p 2-1)/jac (p 2) u*(quantL (p 2) u/(u*jac (p 2) u))-
        (1-u)^(p 2-1)/jac (p 2) u*(quantL (p 2) u/((1-u)*jac (p 2) u)))=_
    rw [he₁,he₂]
    field_simp [hJ.ne',hu.1.ne',hu1.ne']

theorem inv_coord_jet (p v : V) (i : Fin 3) (hv : ‖v‖≤1)
    (hi : p i≠0) {K : ℝ} (hK : 1≤K) (h : |(p i)⁻¹|≤K) :
    JetBound (fun t ↦ (path p v t i)⁻¹) (K^2) := by
  have hd := (coord_path_deriv p v i).inv (by rw [path_zero]; exact hi)
  rw [path_zero] at hd
  have hv' : |v i|≤1 := (PiLp.norm_apply_le v i).trans hv
  refine ⟨_,hd,?_,?_⟩
  · change |(path p v 0 i)⁻¹|≤_
    rw [path_zero]
    exact h.trans (by nlinarith)
  · rw [neg_div,abs_neg,div_eq_mul_inv,abs_mul,← inv_pow,abs_pow]
    exact (mul_le_mul hv' (pow_le_pow_left₀ (abs_nonneg _) h 2) (sq_nonneg _) zero_le_one).trans_eq (one_mul _)

/-- Scores and their directional derivatives on the negative chart are
bounded by a fixed polynomial in the two inverse-probability logarithms. -/
theorem score_jet {p : V} (hp : p∈domain) (x : ℝ) (v : V) (hv : ‖v‖≤1)
    {K : ℝ} (hK : 1≤K) (hs : (p 1)⁻¹≤K) (hl : |(p 2)⁻¹|≤K) (i : Fin 3) :
    JetBound (fun t ↦ scoreCoord x (path p v t) i) (4096*(50*K^2*L x p)^8) := by
  let M := 50*K^2*L x p
  have hK2 : 1≤K^2 := by nlinarith
  have hL := L_ge_one x p
  have hM : 1≤M := by dsimp [M]; nlinarith [mul_nonneg (sub_nonneg.mpr hK2) (show 0≤L x p by linarith)]
  have hT (i j : Fin 2) : JetBound (fun t ↦ T i j x (path p v t)) M := T_jet hp x v hv hK hs hl i j
  have hR (j : Fin 2) : JetBound (fun t ↦ R j x (path p v t)) M := R_jet hp x v hv hK hs hl j
  have hlog (j : Fin 2) : JetBound (fun t ↦ log (tailProb j x (path p v t))) M := logTail_jet hp x v hv hK hs hl j
  have hs' : |(p 1)⁻¹|≤K := by rw [abs_of_nonneg (inv_nonneg.mpr hp.1.le)]; exact hs
  have hKM : K^2≤M := by dsimp [M]; nlinarith [mul_nonneg (sq_nonneg K) (show 0≤L x p-1 by linarith)]
  have hS : JetBound (fun t ↦ (path p v t 1)⁻¹) M := (inv_coord_jet p v 1 hv hp.1.ne' hK hs').mono hKM
  have hI : JetBound (fun t ↦ (path p v t 2)⁻¹) M := (inv_coord_jet p v 2 hv hp.2.2.ne hK hl).mono hKM
  have hshape : JetBound (fun t ↦ path p v t 2-1) M := by
    refine ⟨v 2,(coord_path_deriv p v 2).sub_const 1,?_,?_⟩
    · change |path p v 0 2-1|≤M
      rw [path_zero,abs_of_nonpos (by linarith [hp.2.2])]
      dsimp [M]
      nlinarith [hp.2.1,mul_nonneg (sub_nonneg.mpr hK2) (show 0≤L x p by linarith)]
    · exact ((PiLp.norm_apply_le v 2).trans hv).trans hM
  have hQ (j : Fin 2) : JetBound (fun t ↦ normQuant x (path p v t) j) (4*M^2) := by
    have h := ((hT 0 j).sub (hT 1 j)).mul hI
    convert h using 1 <;> first | rfl | ring
  have hQL (j : Fin 2) : JetBound (fun t ↦ normQuantL x (path p v t) j) (16*M^3) := by
    have h := ((((hT 0 j).mul (hlog 0)).sub ((hT 1 j).mul (hlog 1))).sub (hQ j)).mul hI
    convert h using 1 <;> first | rfl | ring
  have hN : JetBound (fun t ↦ normScore x (path p v t) i) (4096*M^8) := by
    have hpow (n : ℕ) (hn : n≤8) : M^n≤M^8 := pow_le_pow_right₀ hM hn
    have hnon : 0≤M := by linarith
    fin_cases i
    · have h := (hshape.mul hS).mul (((hT 0 0).mul (hR 0)).sub ((hT 1 1).mul (hR 1)))
      apply h.mono
      have hh := hpow 4 (by decide)
      nlinarith
    · have h := hS.neg.add ((hshape.mul hS).mul (((hT 0 0).mul (hQ 0)).sub ((hT 1 1).mul (hQ 1))))
      apply h.mono
      have hh := hpow 5 (by decide)
      have hh' := hpow 1 (by decide)
      nlinarith
    · have h := (((hT 0 0).mul (hlog 0)).add ((hT 1 1).mul (hlog 1))).neg.add
        (hshape.mul (((hT 0 0).mul (hQL 0)).sub ((hT 1 1).mul (hQL 1))))
      apply h.mono
      have hh := hpow 5 (by decide)
      have hh' := hpow 2 (by decide)
      nlinarith
  apply hN.congr
  have hnear : ∀ᶠ t in 𝓝 (0:ℝ), path p v t∈domain :=
    (path_deriv p v).continuousAt (by rw [path_zero]; exact domain_open.mem_nhds hp)
  filter_upwards [hnear] with t ht
  exact normScore_eq ht x i

end Asymptotics.TukeyLambdaRegular
