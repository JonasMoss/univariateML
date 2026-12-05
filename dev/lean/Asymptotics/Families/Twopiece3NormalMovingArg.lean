module
public import Asymptotics.Families.SkewStudentNormalCDF
import Mathlib.Analysis.SpecialFunctions.Sqrt

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.Twopiece3NormalMovingArg
open SkewStudentNormalCDF

theorem sqrt_diff {x y : ℝ} (hx : 1≤x) (hy : 1≤y) :
    |sqrt x-sqrt y|≤|x-y| := by
  have hx' : 1≤sqrt x := by simpa using sqrt_le_sqrt hx
  have hy' : 1≤sqrt y := by simpa using sqrt_le_sqrt hy
  have hsum : 1≤sqrt x+sqrt y := by linarith
  have he : (sqrt x-sqrt y)*(sqrt x+sqrt y)=x-y := by
    nlinarith only [sq_sqrt (zero_le_one.trans hx),sq_sqrt (zero_le_one.trans hy)]
  have h := congrArg abs he
  rw [abs_mul,abs_of_nonneg (by linarith : 0≤sqrt x+sqrt y)] at h
  calc
    _ ≤ |sqrt x-sqrt y| *(sqrt x+sqrt y) :=
      le_mul_of_one_le_right (abs_nonneg _) hsum
    _ = _ := h

theorem invSqrt_diff {x y : ℝ} (hx : 1≤x) (hy : 1≤y) :
    |(sqrt x)⁻¹-(sqrt y)⁻¹|≤|x-y| := by
  have hx' : 1≤sqrt x := by simpa using sqrt_le_sqrt hx
  have hy' : 1≤sqrt y := by simpa using sqrt_le_sqrt hy
  have hx0 : 0<sqrt x := zero_lt_one.trans_le hx'
  have hy0 : 0<sqrt y := zero_lt_one.trans_le hy'
  have he : (sqrt x)⁻¹-(sqrt y)⁻¹=(sqrt y-sqrt x)/(sqrt x*sqrt y) := by field_simp [hx0.ne',hy0.ne']
  rw [he,abs_div,abs_of_pos (mul_pos hx0 hy0),abs_sub_comm (sqrt y) (sqrt x)]
  have h := one_le_mul_of_one_le_of_one_le hx' hy'
  exact ((div_le_iff₀ (mul_pos hx0 hy0)).2 (le_mul_of_one_le_right (abs_nonneg _) h)).trans (sqrt_diff hx hy)

theorem sqrtRatio_eq {t : ℝ} (ht : 0≤t) (z : ℝ) :
    sqrt ((1+t)/(1+t*z^2))=sqrt (1+t)*(sqrt (1+t*z^2))⁻¹ := by
  rw [sqrt_div (by positivity),div_eq_mul_inv]

theorem movingArg_abs {A Z t a z : ℝ} (ht : t∈Icc (0:ℝ) 1)
    (ha : |a|≤A) (hz : |z|≤Z) :
    |movingArg a z t|≤2*A*Z := by
  have ht0 : 0≤t := ht.1
  have hA : 0≤A := (abs_nonneg _).trans ha
  have hZ : 0≤Z := (abs_nonneg _).trans hz
  have hg : sqrt ((1+t)/(1+t*z^2))≤2 := by
    apply (sqrt_le_iff).2
    refine ⟨by norm_num,?_⟩
    apply (div_le_iff₀ (by positivity : 0<1+t*z^2)).2
    nlinarith only [ht.2,mul_nonneg ht0 (sq_nonneg z)]
  rw [movingArg,abs_mul,abs_mul,abs_of_nonneg (sqrt_nonneg _)]
  have h := mul_le_mul (mul_le_mul ha hz (abs_nonneg _) hA) hg (sqrt_nonneg _) (mul_nonneg hA hZ)
  nlinarith only [h]

/-- The moving Student selection argument has a polynomial Lipschitz
constant on bounded slant and observation rectangles, uniformly
through inverse df zero. -/
theorem movingArg_lipschitz {A Z t s a b x y : ℝ} (hA : 1≤A) (hZ : 1≤Z)
    (ht : t∈Icc (0:ℝ) 1) (hs : s∈Icc (0:ℝ) 1)
    (_ha : |a|≤A) (hb : |b|≤A) (hx : |x|≤Z) (hy : |y|≤Z) :
    |movingArg a x t-movingArg b y s|≤
      10*A*(1+Z^2)^2*(|t-s|+|a-b|+|x-y|) := by
  have ht0 : 0≤t := ht.1
  have hs0 : 0≤s := hs.1
  have hA0 : 0≤A := zero_le_one.trans hA
  have hZ0 : 0≤Z := zero_le_one.trans hZ
  let g (t z : ℝ) := sqrt ((1+t)/(1+t*z^2))
  have hg (u : ℝ) (hu : u∈Icc (0:ℝ) 1) (z : ℝ) : 0≤g u z ∧ g u z≤2 := by
    have hu0 : 0≤u := hu.1
    refine ⟨sqrt_nonneg _,?_⟩
    unfold g
    apply (sqrt_le_iff).2
    refine ⟨by norm_num,?_⟩
    apply (div_le_iff₀ (by positivity : 0<1+u*z^2)).2
    nlinarith only [hu.2,mul_nonneg hu0 (sq_nonneg z)]
  have hsqx : x^2≤Z^2 := by have h := pow_le_pow_left₀ (abs_nonneg x) hx 2; simpa [sq_abs] using h
  have hsqy : y^2≤Z^2 := by have h := pow_le_pow_left₀ (abs_nonneg y) hy 2; simpa [sq_abs] using h
  have hsqdiff : |x^2-y^2|≤2*Z*|x-y| := by
    rw [show x^2-y^2=(x+y)*(x-y) by ring,abs_mul]
    have h := (abs_add_le x y).trans (add_le_add hx hy)
    nlinarith only [mul_le_mul_of_nonneg_right h (abs_nonneg (x-y))]
  have hqdiff : |t*x^2-s*y^2|≤Z^2*|t-s|+2*Z*|x-y| := by
    rw [show t*x^2-s*y^2=(t-s)*x^2+s*(x^2-y^2) by ring]
    refine (abs_add_le _ _).trans ?_
    rw [abs_mul,abs_mul,abs_of_nonneg (sq_nonneg x),abs_of_nonneg hs0]
    have h1 := mul_le_mul_of_nonneg_left hsqx (abs_nonneg (t-s))
    have h2 := mul_le_mul hs.2 hsqdiff (abs_nonneg _) zero_le_one
    nlinarith only [h1,h2]
  have hgdiff : |g t x-g s y|≤|t-s|+2*(Z^2*|t-s|+2*Z*|x-y|) := by
    unfold g
    rw [sqrtRatio_eq ht0,sqrtRatio_eq hs0,
      show sqrt (1+t)*(sqrt (1+t*x^2))⁻¹-sqrt (1+s)*(sqrt (1+s*y^2))⁻¹ =
        (sqrt (1+t)-sqrt (1+s))*(sqrt (1+t*x^2))⁻¹+
          sqrt (1+s)*((sqrt (1+t*x^2))⁻¹-(sqrt (1+s*y^2))⁻¹) by ring]
    refine (abs_add_le _ _).trans ?_
    rw [abs_mul,abs_mul,abs_of_nonneg (inv_nonneg.mpr (sqrt_nonneg _)),
      abs_of_nonneg (sqrt_nonneg _)]
    have h1 := sqrt_diff (x:=1+t) (y:=1+s) (by linarith) (by linarith)
    have h2 := invSqrt_diff (x:=1+t*x^2) (y:=1+s*y^2)
      (by linarith [mul_nonneg ht0 (sq_nonneg x)]) (by linarith [mul_nonneg hs0 (sq_nonneg y)])
    rw [show 1+t-(1+s)=t-s by ring] at h1
    rw [show 1+t*x^2-(1+s*y^2)=t*x^2-s*y^2 by ring] at h2
    have hi : (sqrt (1+t*x^2))⁻¹≤1 := inv_le_one_of_one_le₀
      (by simpa using sqrt_le_sqrt (show 1≤1+t*x^2 by linarith [mul_nonneg ht0 (sq_nonneg x)]))
    have hp : sqrt (1+s)≤2 := (sqrt_le_iff).2 ⟨by norm_num,by linarith [hs.2]⟩
    have ha' := mul_le_mul h1 hi (inv_nonneg.mpr (sqrt_nonneg _)) (abs_nonneg _)
    have hb' := mul_le_mul hp (h2.trans hqdiff) (abs_nonneg _) (by norm_num : (0:ℝ)≤2)
    nlinarith only [ha',hb']
  change |a*x*g t x-b*y*g s y|≤_
  rw [show a*x*g t x-b*y*g s y=(a-b)*x*g t x+b*(x-y)*g t x+b*y*(g t x-g s y) by ring]
  refine (abs_add_le _ _).trans (add_le_add (abs_add_le _ _) le_rfl |>.trans ?_)
  simp only [abs_mul,abs_of_nonneg (hg t ht x).1]
  have h1 := mul_le_mul (mul_le_mul_of_nonneg_left hx (abs_nonneg (a-b))) (hg t ht x).2
    (hg t ht x).1 (mul_nonneg (abs_nonneg _) hZ0)
  have h2 := mul_le_mul (mul_le_mul_of_nonneg_right hb (abs_nonneg (x-y))) (hg t ht x).2
    (hg t ht x).1 (mul_nonneg hA0 (abs_nonneg _))
  have h3 := mul_le_mul (mul_le_mul hb hy (abs_nonneg _) hA0) hgdiff (abs_nonneg _) (mul_nonneg hA0 hZ0)
  let W := 1+Z^2
  have hW : 1≤W := by dsimp [W]; linarith [sq_nonneg Z]
  have hZW : Z≤W := by dsimp [W]; nlinarith [sq_nonneg (Z-1)]
  have hZW2 : Z≤W^2 := hZW.trans (le_self_pow₀ hW (by norm_num))
  have hZsqW : Z^2≤W := by dsimp [W]; linarith
  have hcoefT : A*Z*(1+2*Z^2)≤10*A*W^2 := by
    have h := mul_le_mul hZW (show 1+2*Z^2≤3*W by dsimp [W]; linarith [sq_nonneg Z]) (by positivity) (by positivity : 0≤W)
    nlinarith only [mul_le_mul_of_nonneg_left h hA0,mul_nonneg hA0 (sq_nonneg W)]
  have hcoefA : 2*Z≤10*A*W^2 := by
    have h := mul_le_mul_of_nonneg_right hA (sq_nonneg W)
    nlinarith only [h,hZW2,mul_nonneg hA0 (sq_nonneg W)]
  have hcoefX : 2*A+4*A*Z^2≤10*A*W^2 := by
    have h1 := mul_le_mul_of_nonneg_left (hZsqW.trans (le_self_pow₀ hW (by norm_num : (2:ℕ)≠0))) hA0
    have h2 := mul_le_mul_of_nonneg_left (one_le_pow₀ hW : 1≤W^2) hA0
    nlinarith only [h1,h2,mul_nonneg hA0 (sq_nonneg W)]
  change _≤10*A*W^2*(|t-s|+|a-b|+|x-y|)
  nlinarith only [h1,h2,h3,mul_le_mul_of_nonneg_right hcoefT (abs_nonneg (t-s)),
    mul_le_mul_of_nonneg_right hcoefA (abs_nonneg (a-b)),
    mul_le_mul_of_nonneg_right hcoefX (abs_nonneg (x-y))]

#print axioms movingArg_lipschitz
end Asymptotics.Twopiece3NormalMovingArg
