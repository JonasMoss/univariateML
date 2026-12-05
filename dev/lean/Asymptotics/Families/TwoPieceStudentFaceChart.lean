module

public import Asymptotics.Families.TwoPieceStudentBase
import Mathlib.Tactic.LinearCombination
import Mathlib.Tactic.FinCases
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Ring
import Mathlib.Tactic.Linarith

@[expose] public section

open Real Set Filter Topology
namespace Asymptotics.TwoPieceStudentRegular

noncomputable section

/-- At fixed join and ordinary widths the inverse-df seam has the usual
quartic Student score, evaluated in the observation's own half. -/
def shapeExtension (z t : ℝ) : ℝ :=
  Binet.tRatioExt t - (1+t)*z^2*Binet.logQuot (t*z^2)/2

theorem shapeExtension_derivative (z : ℝ) :
    HasDerivAt (shapeExtension z) ((z^4-2*z^2-1)/4) 0 := by
  have harg := (hasDerivAt_id (0:ℝ)).mul_const (z^2)
  have hzero : HasDerivAt Binet.logQuot (-1/2) (0*z^2) := by simpa using Binet.logQuot_first
  have hl := hzero.comp 0 (by simpa using harg :
    HasDerivAt (fun t : ℝ ↦ t*z^2) (z^2) 0)
  have h := Binet.tRatioExt_first.sub
    (((((hasDerivAt_id (0:ℝ)).const_add 1).mul_const (z^2)).mul hl).div_const 2)
  convert h using 1
  · rfl
  · simp [Binet.logQuot_zero]
    ring

theorem shapeExtension_formula {t : ℝ} (ht : 0<t) (z : ℝ) :
    shapeExtension z t =
      Binet.tRatio t - (t⁻¹+1)/2*log (1+t*z^2) := by
  unfold shapeExtension
  rw [Binet.tRatioExt_identity ht]
  by_cases hz : z=0
  · simp [hz]
  rw [Binet.logQuot_formula (mul_ne_zero ht.ne' (pow_ne_zero 2 hz))]
  field_simp

/-- This is the actual closed-chart likelihood along the inverse-df
coordinate, not merely an unrelated smooth kernel. -/
theorem chartLog_shapeExtension (m a b x t : ℝ) (ha : 0<a) (hb : 0<b)
    (ht : 0≤t) (ht' : t≤1/2) :
    chartLog x (WithLp.toLp 2 ![m,a,b,t]) =
      -log (a+b)+log 2-log (2*π)/2+
        shapeExtension ((x-m)/(if x<m then a else b)) t := by
  let q : V := WithLp.toLp 2 ![m,a,b,t]
  have hq : q∈chartDomain := ⟨ha,hb,ht,ht'⟩
  change chartLog x q = _
  unfold chartLog
  by_cases h : x<m
  · rw [ite_eq_left (show x<q 0 from h),sideLog_formula hq 1 (Or.inl rfl),ite_eq_left h]
    change -log (a+b)+log 2+(if t=0 then -log (2*π)/2-((x-m)/a)^2/2
      else StudentCommon.normalizer t-(t⁻¹+1)/2*log (1+t*((x-m)/a)^2)) = _
    rcases eq_or_lt_of_le ht with he|he
    · subst t
      simp [shapeExtension,Binet.tRatioExt_zero,Binet.logQuot_zero]
      ring
    · rw [ite_eq_right he.ne',shapeExtension_formula he]
      unfold StudentCommon.normalizer Binet.tRatio
      ring
  · rw [ite_eq_right (show ¬x<q 0 from h),sideLog_formula hq 2 (Or.inr rfl),ite_eq_right h]
    change -log (a+b)+log 2+(if t=0 then -log (2*π)/2-((x-m)/b)^2/2
      else StudentCommon.normalizer t-(t⁻¹+1)/2*log (1+t*((x-m)/b)^2)) = _
    rcases eq_or_lt_of_le ht with he|he
    · subst t
      simp [shapeExtension,Binet.tRatioExt_zero,Binet.logQuot_zero]
      ring
    · rw [ite_eq_right he.ne',shapeExtension_formula he]
      unfold StudentCommon.normalizer Binet.tRatio
      ring

theorem chartLog_shape_derivative (m a b x : ℝ) (ha : 0<a) (hb : 0<b) :
    let z := (x-m)/(if x<m then a else b)
    HasDerivWithinAt (fun t : ℝ ↦ chartLog x (WithLp.toLp 2 ![m,a,b,t]))
      ((z^4-2*z^2-1)/4) (Icc 0 (1/2)) 0 := by
  dsimp only
  apply (((shapeExtension_derivative ((x-m)/(if x<m then a else b))).const_add
    (-log (a+b)+log 2-log (2*π)/2)).hasDerivWithinAt).congr
  · intro t ht
    exact chartLog_shapeExtension m a b x t ha hb ht.1 ht.2
  · exact chartLog_shapeExtension m a b x 0 ha hb le_rfl (by norm_num)

/-- The zero-inverse-df face is exactly the existing ordinary-width
two-piece normal likelihood. -/
theorem chartLog_normal_face (m a b x : ℝ) (ha : 0<a) (hb : 0<b) :
    chartLog x (WithLp.toLp 2 ![m,a,b,0]) =
      TwoPieceNormalRegular.naturalLog x (WithLp.toLp 2 ![m,a,b]) := by
  rw [chartLog_shapeExtension m a b x 0 ha hb le_rfl (by norm_num),
    TwoPieceNormalRegular.naturalLog_eq]
  have hlog : log (UnivariateML.TwoPieceNormal.halfMean/(a+b)) =
      -log (a+b)+log 2-log (2*π)/2 := by
    unfold UnivariateML.TwoPieceNormal.halfMean
    rw [log_div (sqrt_pos.2 (div_pos two_pos pi_pos)).ne' (add_pos ha hb).ne',
      log_sqrt (div_nonneg two_pos.le pi_pos.le),log_div two_ne_zero pi_pos.ne',
      log_mul two_ne_zero pi_pos.ne']
    ring
  change -log (a+b)+log 2-log (2*π)/2+shapeExtension ((x-m)/(if x<m then a else b)) 0 =
    log (UnivariateML.TwoPieceNormal.halfMean/(a+b))-
      (x-m)^2/(2*(if x<m then a else b)^2)
  rw [hlog]
  by_cases hx : x<m <;> simp [shapeExtension,Binet.tRatioExt_zero,Binet.logQuot_zero,div_pow,hx] <;> field_simp [ha.ne',hb.ne'] <;> ring

/-- The shape score cannot be a polynomial of degree at most two on a half
containing the four positive standardized residuals 1,2,3,4. -/
theorem quartic_independent (a b c d : ℝ)
    (h : ∀ z : ℝ, 0<z → a+b*z+c*z^2+d*((z^4-2*z^2-1)/4)=0) :
    a=0 ∧ b=0 ∧ c=0 ∧ d=0 := by
  have h1 := h 1 (by norm_num)
  have h2 := h 2 (by norm_num)
  have h3 := h 3 (by norm_num)
  have h4 := h 4 (by norm_num)
  norm_num at h1 h2 h3 h4
  constructor
  · linarith
  constructor
  · linarith
  constructor <;> linarith

/-- Ordinary-width score in the four-dimensional closed normal chart.
The two width scores include the common normalizing derivative. -/
def normalFaceScore (m a b x : ℝ) : V :=
  let z := (x-m)/(if x<m then a else b)
  WithLp.toLp 2 ![z/(if x<m then a else b),
    (if x<m then z^2/a else 0)-1/(a+b),
    (if x<m then 0 else z^2/b)-1/(a+b),
    (z^4-2*z^2-1)/4]

/-- Identifiability of all four normal-face scores modulo constants, in
ordinary widths and reciprocal df. This is the algebraic rank step for
the information, independent of the moments calculation. -/
theorem normalFaceScore_independent (m a b : ℝ) (ha : 0<a) (hb : 0<b)
    (v : V) (k : ℝ)
    (h : ∀ x : ℝ, v 0*normalFaceScore m a b x 0 +
      v 1*normalFaceScore m a b x 1 + v 2*normalFaceScore m a b x 2 +
      v 3*normalFaceScore m a b x 3=k) :
    v=0 := by
  have hr : ∀ z : ℝ, 0<z →
      (-v 1/(a+b)-v 2/(a+b)-k)+(v 0/b)*z+(v 2/b)*z^2+
      v 3*((z^4-2*z^2-1)/4)=0 := by
    intro z hz
    have hx : ¬m+b*z<m := not_lt_of_ge (by linarith [mul_pos hb hz])
    have he : (m+b*z-m)/b=z := by field_simp [hb.ne']; ring
    have hh := h (m+b*z)
    let y := (m+b*z-m)/(if m+b*z<m then a else b)
    change v 0*(y/(if m+b*z<m then a else b)) +
      v 1*((if m+b*z<m then y^2/a else 0)-1/(a+b)) +
      v 2*((if m+b*z<m then 0 else y^2/b)-1/(a+b)) +
      v 3*((y^4-2*y^2-1)/4)=k at hh
    dsimp [y] at hh
    simp only [ite_eq_right hx,he] at hh
    linear_combination hh
  obtain ⟨_,h0,h2,h3⟩ := quartic_independent _ _ _ _ hr
  have hv0 : v 0=0 := (div_eq_zero_iff.mp h0).resolve_right hb.ne'
  have hv2 : v 2=0 := (div_eq_zero_iff.mp h2).resolve_right hb.ne'
  have hl : ∀ z : ℝ, 0<z →
      (-v 1/(a+b)-v 2/(a+b)-k)+(-v 0/a)*z+(v 1/a)*z^2+
      v 3*((z^4-2*z^2-1)/4)=0 := by
    intro z hz
    have hx : m-a*z<m := by linarith [mul_pos ha hz]
    have he : (m-a*z-m)/a= -z := by field_simp [ha.ne']; ring
    have hh := h (m-a*z)
    let y := (m-a*z-m)/(if m-a*z<m then a else b)
    change v 0*(y/(if m-a*z<m then a else b)) +
      v 1*((if m-a*z<m then y^2/a else 0)-1/(a+b)) +
      v 2*((if m-a*z<m then 0 else y^2/b)-1/(a+b)) +
      v 3*((y^4-2*y^2-1)/4)=k at hh
    dsimp [y] at hh
    simp only [ite_eq_left hx,he] at hh
    linear_combination hh
  obtain ⟨_,_,h1,_⟩ := quartic_independent _ _ _ _ hl
  have hv1 : v 1=0 := (div_eq_zero_iff.mp h1).resolve_right ha.ne'
  ext i
  fin_cases i <;> assumption

end
end Asymptotics.TwoPieceStudentRegular
