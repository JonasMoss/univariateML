module
public import Asymptotics.Families.Twopiece3StudentMills
import all Asymptotics.Face.StudentTUnconditional
import Mathlib.Analysis.Convex.SpecificFunctions.Basic

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.Twopiece3StudentTailRatio
open SkewStudentNormalCDF Twopiece3StudentMills

/-- Uniform polynomial relative shape score in the closed reciprocal
df interval. This is a bound on the kernel derivative divided by
the actual kernel, not merely its absolute derivative. -/
theorem kernel_score_bound :
    ∃ C≥0,∀ s∈Icc (0:ℝ) 1,∀ x : ℝ,
      |kernelDeriv s x|≤C*(1+x^2)^3*kernelExt s x := by
  obtain ⟨D,hD,hD'⟩ := Face.StudentT.logQuotDeriv_global_diff
  have hcont : ContinuousOn (deriv Binet.tRatioExt) (Icc (0:ℝ) 1) :=
    fun u hu ↦ (Face.StudentT.ratioDeriv_cont (by linarith [hu.1])).continuousWithinAt
  obtain ⟨M,hM⟩ := (isCompact_Icc.image_of_continuousOn hcont).isBounded.exists_norm_le
  let C := |M|+D+2
  refine ⟨C,by dsimp [C]; positivity,fun s hs x ↦ ?_⟩
  let W := 1+x^2
  have hW : 1≤W := by dsimp [W]; linarith [sq_nonneg x]
  have hW0 : 0≤W := zero_le_one.trans hW
  have hu : 0≤s*x^2 := mul_nonneg hs.1 (sq_nonneg _)
  have hq := Face.StudentT.logQuot_bounds hu
  have hqD : |deriv Binet.logQuot (s*x^2)|≤(D+1)*W := by
    have h := hD' (s*x^2) hu
    rw [Binet.logQuot_first.deriv,abs_of_nonneg hu] at h
    have he := (abs_sub_le (deriv Binet.logQuot (s*x^2)) (-1/2) 0)
    simp only [sub_zero] at he
    have hsmall : s*x^2≤x^2 := mul_le_of_le_one_left (sq_nonneg _) hs.2
    have hh := mul_le_mul_of_nonneg_left hsmall hD
    dsimp [W]
    nlinarith only [he,h,hh,hD,sq_nonneg x]
  have hR : |deriv Binet.tRatioExt s|≤|M| :=
    (hM _ ⟨s,hs,rfl⟩).trans (le_abs_self M)
  have hW3 : 1≤W^3 := one_le_pow₀ hW
  have hx2 : x^2≤W^3 := (by dsimp [W]; linarith [sq_nonneg x] : x^2≤W).trans
    (le_self_pow₀ hW (by norm_num : (3:ℕ)≠0))
  have hx4 : x^4≤W^2 := by
    have h := pow_le_pow_left₀ (sq_nonneg x) (show x^2≤W by dsimp [W]; linarith) 2
    rw [← pow_mul] at h
    norm_num at h
    exact h
  have hA : |x^2*Binet.logQuot (s*x^2)/2|≤W^3 := by
    rw [abs_div,abs_of_pos (by norm_num : (0:ℝ)<2),abs_mul,abs_of_nonneg (sq_nonneg x),
      abs_of_nonneg hq.1]
    have h := mul_le_of_le_one_right (sq_nonneg x) hq.2
    linarith only [h,hx2,hW3]
  have hB : |(1+s)*x^4*deriv Binet.logQuot (s*x^2)/2|≤(D+1)*W^3 := by
    rw [abs_div,abs_of_pos (by norm_num : (0:ℝ)<2),abs_mul,abs_mul,
      abs_of_nonneg (by linarith [hs.1] : 0≤1+s),abs_of_nonneg (by positivity : 0≤x^4)]
    have hc : 0≤(D+1)*W := by positivity
    have h := mul_le_mul (show 1+s≤2 by linarith [hs.2]) hx4 (by positivity : 0≤x^4) (by norm_num : (0:ℝ)≤2)
    have h' := mul_le_mul h hqD (abs_nonneg _) (by positivity : 0≤2*W^2)
    nlinarith only [h',show 2*W^2*((D+1)*W)=2*((D+1)*W^3) by ring]
  have hsum : |deriv Binet.tRatioExt s-x^2*Binet.logQuot (s*x^2)/2-
      (1+s)*x^4*deriv Binet.logQuot (s*x^2)/2|≤C*W^3 := by
    have hh := abs_sub (deriv Binet.tRatioExt s-x^2*Binet.logQuot (s*x^2)/2)
      ((1+s)*x^4*deriv Binet.logQuot (s*x^2)/2)
    have hh' := abs_sub (deriv Binet.tRatioExt s) (x^2*Binet.logQuot (s*x^2)/2)
    have hm := mul_le_mul_of_nonneg_left hW3 (abs_nonneg M)
    dsimp [C]
    nlinarith only [hh,hh',hR,hA,hB,hm]
  rw [kernelDeriv,abs_mul,abs_of_pos (show 0<kernelExt s x from exp_pos _)]
  exact (mul_le_mul_of_nonneg_left hsum (exp_pos _).le).trans_eq (mul_comm _ _)

theorem kernel_even (s x : ℝ) : kernelExt s (-x)=kernelExt s x := by
  simp [kernelExt]

/-- Relative tail envelope near the normal seam. The normalization
cancels exactly. The factor depending on the starting tail point is
polynomial, and the envelope in the additional displacement is
integrable even after multiplying by the shape-score polynomial. -/
theorem kernel_tail_ratio {s x y : ℝ} (hs : s∈Icc (0:ℝ) (1/16))
    (hx : 0≤x) (hxy : x≤y) :
    kernelExt s y≤kernelExt s x*(16*(1+x^2))^8/(1+(y-x)^2)^8 := by
  let A := 16*(1+x^2)
  let u := y-x
  have hA : 0<A := by dsimp [A]; positivity
  have hA1 : 1≤A := by dsimp [A]; nlinarith [sq_nonneg x]
  have hu : 0≤u := sub_nonneg.mpr hxy
  have hsq : x^2+u^2≤y^2 := by
    dsimp [u]
    nlinarith only [mul_nonneg hx (sub_nonneg.mpr hxy)]
  have hlog : 8*log (1+u^2/A)≤log (kernelExt s x)-log (kernelExt s y) := by
    rcases hs.1.eq_or_lt with h|h
    · rw [← h,log_kernel_zero,log_kernel_zero]
      have hl := log_le_sub_one_of_pos (show 0<1+u^2/A by positivity)
      have hd : u^2/A≤u^2/16 := div_le_div_of_nonneg_left (sq_nonneg _) (by norm_num)
        (by dsimp [A]; nlinarith [sq_nonneg x])
      linarith only [hl,hd,hsq]
    · rw [log_kernel_formula h,log_kernel_formula h]
      let B := 1+s*x^2
      have hB : 0<B := by dsimp [B]; positivity
      have hB' : B≤1+x^2 := by
        dsimp [B]
        linarith [mul_le_of_le_one_left (sq_nonneg x) (hs.2.trans (by norm_num : (1/16:ℝ)≤1))]
      have hr : 1+s*u^2/(1+x^2)≤(1+s*y^2)/B := by
        have h1 : 1+s*u^2/(1+x^2)≤1+s*u^2/B :=
          add_le_add_right (div_le_div_of_nonneg_left (show 0≤s*u^2 by positivity) hB hB') 1
        refine h1.trans ((le_div_iff₀ hB).2 ?_)
        have he : (1+s*u^2/B)*B=B+s*u^2 := by field_simp [hB.ne']
        rw [he]
        dsimp [B]
        nlinarith only [mul_le_mul_of_nonneg_left hsq h.le]
      have hJ := strictConcaveOn_log_Ioi.concaveOn.2
        (show (1:ℝ)∈Ioi 0 by norm_num)
        (show 1+u^2/A∈Ioi (0:ℝ) by change 0<1+u^2/A; positivity)
        (show 0≤1-16*s by linarith [hs.2]) (show 0≤16*s by positivity)
        (show (1-16*s)+16*s=1 by ring)
      simp only [smul_eq_mul,log_one,mul_zero,zero_add] at hJ
      have he : (1-16*s)*1+16*s*(1+u^2/A)=1+s*u^2/(1+x^2) := by
        dsimp [A]
        field_simp [show 1+x^2≠0 by positivity]
        ring
      rw [he] at hJ
      have hlogr := log_le_log (show 0<1+s*u^2/(1+x^2) by positivity) hr
      rw [log_div (by positivity : 1+s*y^2≠0) hB.ne'] at hlogr
      have hdiff : 16*s*log (1+u^2/A)≤log (1+s*y^2)-log (1+s*x^2) :=
        hJ.trans hlogr
      have hcoef : 0≤(1+s)/(2*s) := by positivity
      have hh := mul_le_mul_of_nonneg_left hdiff hcoef
      have he' : ((1+s)/(2*s))*(16*s*log (1+u^2/A))=8*(1+s)*log (1+u^2/A) := by
        field_simp [h.ne']
        ring
      rw [he'] at hh
      have hl0 : 0≤log (1+u^2/A) := log_nonneg (by linarith [div_nonneg (sq_nonneg u) hA.le])
      nlinarith only [hh,mul_nonneg h.le hl0]
  have hsmall : log (1+u^2)-log A≤log (1+u^2/A) := by
    rw [← log_div (by positivity : 1+u^2≠0) hA.ne']
    apply log_le_log (by positivity)
    apply (div_le_iff₀ hA).2
    have he : (1+u^2/A)*A=A+u^2 := by field_simp [hA.ne']
    rw [he]
    linarith
  have hfinal : log (kernelExt s y)≤log (kernelExt s x)+8*log A-8*log (1+u^2) := by
    linarith only [hlog,hsmall]
  apply (log_le_log_iff (exp_pos _) (by positivity [show 0<kernelExt s x from exp_pos _])).mp
  change log (kernelExt s y)≤log (kernelExt s x*A^8/(1+u^2)^8)
  have hk : 0<kernelExt s x := exp_pos _
  rw [log_div (mul_ne_zero hk.ne' (pow_ne_zero _ hA.ne')) (by positivity),
    log_mul hk.ne' (pow_ne_zero _ hA.ne'),log_pow,log_pow]
  push_cast
  exact hfinal

#print axioms kernel_tail_ratio
#print axioms kernel_score_bound
end Asymptotics.Twopiece3StudentTailRatio
