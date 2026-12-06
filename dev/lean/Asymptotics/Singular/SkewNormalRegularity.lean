module

public import Asymptotics.Singular.SkewNormalTaylor
public import Asymptotics.Singular.SkewNormalMoments
public import Asymptotics.Chaining.Shell

set_option linter.style.header false

public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.Chaining
open UnivariateML.SkewLSGaussian (φ Φ phi_formula phi_pos cdf_pos cdf_zero cdf_strictMono mills cdf_hasDerivAt)
open scoped ENNReal NNReal ContDiff

namespace Asymptotics.Singular.SkewNormal

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "ν" => gaussianReal 0 1

/-- A linear Mills envelope; the negative tail follows from the already
proved scalar Gaussian Mills limit, and continuity fills the compact rest. -/
theorem millsRatio_linear_bound :
    ∃ C : ℝ, 0 < C ∧ ∀ u, |millsRatio u| ≤ C*(1+|u|) := by
  let a := 1/sqrt (2*π)
  have ha : 0 < a := by dsimp [a]; positivity
  have hev : ∀ᶠ y in atTop, a/2 < y*exp (y^2/2)*Φ (-y) :=
    mills.eventually (Ioi_mem_nhds (by linarith : a/2 < a))
  obtain ⟨r,hr⟩ := eventually_atTop.mp hev
  let R := max 1 r
  have hR : 0 < R := zero_lt_one.trans_le (le_max_left _ _)
  have hm : Continuous millsRatio := continuous_iff_continuousAt.mpr
    fun u ↦ (millsRatio_hasDerivAt u).continuousAt
  obtain ⟨M,hM⟩ := isCompact_Icc.bddAbove_image (f := fun u ↦ |millsRatio u|)
    (hm.abs.continuousOn) (K := Icc (-R) 0)
  let C := max 2 (max (2*a) (max 1 M))
  have hC : 0 < C := (by norm_num : (0:ℝ) < 2).trans_le (le_max_left _ _)
  refine ⟨C,hC,?_⟩
  intro u
  have hpos : 0 < millsRatio u := div_pos (phi_pos _) (cdf_pos _)
  rw [abs_of_pos hpos]
  by_cases hu : 0 ≤ u
  · have hΦ : 1/2 ≤ Φ u := cdf_zero ▸ cdf_strictMono.monotone hu
    have hφ : φ u ≤ a := by
      rw [phi_formula]
      exact mul_le_of_le_one_right ha.le (exp_le_one_iff.mpr (neg_nonpos.mpr (by positivity)))
    have h : millsRatio u ≤ 2*a := by
      rw [millsRatio]
      apply (div_le_iff₀ (cdf_pos u)).mpr
      have hh := mul_le_mul_of_nonneg_left hΦ ha.le
      nlinarith
    exact h.trans ((show 2*a ≤ C from (le_max_left _ _).trans (le_max_right _ _)).trans
      (le_mul_of_one_le_right hC.le (le_add_of_nonneg_right (abs_nonneg u))))
  · by_cases htail : u ≤ -R
    · have hr' : r ≤ -u := (le_max_right _ _).trans (by linarith)
      have h := hr (-u) hr'
      simp only [neg_neg,neg_sq] at h
      have he : millsRatio u = a/(exp (u^2/2)*Φ u) := by
        rw [millsRatio,phi_formula,exp_neg]
        dsimp [a]
        ring
      rw [he]
      have hden : 0 < exp (u^2/2)*Φ u := mul_pos (exp_pos _) (cdf_pos _)
      apply (div_le_iff₀ hden).mpr
      have hC2 : 2 ≤ C := le_max_left _ _
      have he' : 2*(-u) ≤ C*(1+|u|) := by
        rw [abs_of_neg (lt_of_not_ge hu)]
        nlinarith [mul_nonneg (sub_nonneg.mpr hC2) (show 0 ≤ -u by linarith)]
      have hh := mul_le_mul_of_nonneg_right he' hden.le
      nlinarith
    · have hmem : u ∈ Icc (-R) 0 := ⟨le_of_lt (lt_of_not_ge htail),le_of_lt (lt_of_not_ge hu)⟩
      have h := hM (mem_image_of_mem _ hmem)
      rw [abs_of_pos hpos] at h
      have hMC : M ≤ C :=
        (le_max_right _ _).trans ((le_max_right _ _).trans (le_max_right _ _))
      exact h.trans (hMC.trans (le_mul_of_one_le_right hC.le (le_add_of_nonneg_right (abs_nonneg u))))

/-- Smooth coefficient bounds on the fixed compact auxiliary interval. -/
@[expose] noncomputable def τ : ℝ := b/(2*sqrt c)
theorem τ_pos : 0 < τ := by unfold τ; positivity [b_pos,sqrt_pos.mpr c_pos]
theorem τ_inside (t : ℝ) (ht : |t| ≤ τ) : t ∈ tDomain := by
  apply (t_valid_iff t).mpr
  apply ht.trans_lt
  unfold τ
  have hs := sqrt_pos.mpr c_pos
  rw [div_lt_div_iff₀ (by positivity : 0 < 2*sqrt c) hs]
  nlinarith [mul_pos b_pos hs]

private theorem compact_deriv_bound (f : ℝ → ℝ) (n : ℕ)
    (hf : ∀ t ∈ Icc (-τ) τ, ContDiffAt ℝ n f t) :
    ∃ C : ℝ, 0 < C ∧ ∀ t ∈ Icc (-τ) τ, |iteratedDeriv n f t| ≤ C := by
  have hu : UniqueDiffOn ℝ (Icc (-τ) τ) := uniqueDiffOn_Icc (by linarith [τ_pos])
  have hsm : ContDiffOn ℝ n f (Icc (-τ) τ) := fun t ht ↦ (hf t ht).contDiffWithinAt
  have hc0 := hsm.continuousOn_iteratedDerivWithin (by norm_cast : (n : ℕ∞ω) ≤ n) hu
  have hc : ContinuousOn (fun t ↦ |iteratedDeriv n f t|) (Icc (-τ) τ) :=
    hc0.abs.congr fun t ht ↦ congrArg abs (iteratedDerivWithin_eq_iteratedDeriv hu (hf t ht) ht).symm
  obtain ⟨C,hC⟩ := isCompact_Icc.bddAbove_image hc
  exact ⟨max 1 C,zero_lt_one.trans_le (le_max_left _ _),fun t ht ↦
    (hC (mem_image_of_mem _ ht)).trans (le_max_right _ _)⟩


private theorem compact_deriv_bound_all (f : ℝ → ℝ)
    (hf : ∀ t ∈ Icc (-τ) τ, ContDiffAt ℝ 3 f t) :
    ∃ C : ℝ, 0 < C ∧ ∀ n : ℕ, n ≤ 3 → ∀ t ∈ Icc (-τ) τ, |iteratedDeriv n f t| ≤ C := by
  have h (i : Fin 4) : ∃ C : ℝ, 0 < C ∧ ∀ t ∈ Icc (-τ) τ, |iteratedDeriv i.val f t| ≤ C :=
    compact_deriv_bound f i.val (fun t ht ↦ (hf t ht).of_le (by exact_mod_cast (show i.val ≤ 3 by omega)))
  choose C hC hbound using h
  refine ⟨∑ i : Fin 4, C i, Finset.sum_pos (fun i _ ↦ hC i) Finset.univ_nonempty,?_⟩
  intro n hn t ht
  let i : Fin 4 := ⟨n,by omega⟩
  exact (hbound i t ht).trans (Finset.single_le_sum (fun j _ ↦ (hC j).le) (Finset.mem_univ i))

private theorem affine_deriv_bound (f g : ℝ → ℝ)
    (hf : ∀ t ∈ Icc (-τ) τ, ContDiffAt ℝ 3 f t)
    (hg : ∀ t ∈ Icc (-τ) τ, ContDiffAt ℝ 3 g t) :
    ∃ C : ℝ, 0 < C ∧ ∀ n : ℕ, n ≤ 3 → ∀ y t, |t| ≤ τ →
      |iteratedDeriv n (fun t ↦ y*f t+g t) t| ≤ C*(1+|y|) := by
  obtain ⟨A,hA,hfa⟩ := compact_deriv_bound_all f hf
  obtain ⟨B,hB,hgb⟩ := compact_deriv_bound_all g hg
  let C := max A B
  have hC : 0 < C := hA.trans_le (le_max_left _ _)
  refine ⟨C,hC,?_⟩
  intro n hn y t ht
  have hmem : t ∈ Icc (-τ) τ := abs_le.mp ht
  have hs : (n:ℕ∞ω) ≤ 3 := by exact_mod_cast hn
  have hf' := (hf t hmem).of_le hs
  have hg' := (hg t hmem).of_le hs
  rw [iteratedDeriv_fun_add (contDiffAt_const.mul hf') hg',iteratedDeriv_const_mul_field]
  calc
    _ ≤ |y*iteratedDeriv n f t| + |iteratedDeriv n g t| := abs_add_le _ _
    _ ≤ |y| * C+C := by
      rw [abs_mul]
      exact add_le_add (mul_le_mul_of_nonneg_left ((hfa n hn t hmem).trans (le_max_left _ _)) (abs_nonneg _))
        ((hgb n hn t hmem).trans (le_max_right _ _))
    _ = _ := by ring

private theorem w_smooth (n : ℕ) (t : ℝ) :
    ContDiffAt ℝ n (fun t : ℝ ↦ (sqrt (1+t^2))⁻¹) t := by
  apply ContDiffAt.inv
  · exact (contDiffAt_const.add (contDiffAt_id.pow 2)).sqrt (by positivity)
  · exact (sqrt_pos.mpr (by positivity : 0 < 1+t^2)).ne'

private theorem alpha_smooth (n : ℕ) (t : ℝ) (ht : t ∈ tDomain) :
    ContDiffAt ℝ n alphaOfT t := by
  unfold alphaOfT
  have h : 0 < b^2-c*t^2 := ht
  exact contDiffAt_id.div
    ((contDiffAt_const.sub (contDiffAt_const.mul (contDiffAt_id.pow 2))).sqrt h.ne')
    (sqrt_pos.mpr h).ne'

private theorem z_smooth (n : ℕ) (y t : ℝ) : ContDiffAt ℝ n (zAux y) t := by
  unfold zAux
  exact (contDiffAt_const.add contDiffAt_id).div
    ((contDiffAt_const.add (contDiffAt_id.pow 2)).sqrt (by positivity)) (by positivity)

private theorem u_smooth (n : ℕ) (y t : ℝ) (ht : t ∈ tDomain) :
    ContDiffAt ℝ n (uAux y) t := (alpha_smooth n t ht).mul (z_smooth n y t)

theorem zu_deriv_bounds :
    ∃ C : ℝ, 1 ≤ C ∧ ∀ n : ℕ, n ≤ 3 → ∀ y t, |t| ≤ τ →
      |iteratedDeriv n (zAux y) t| ≤ C*(1+|y|) ∧
      |iteratedDeriv n (uAux y) t| ≤ C*(1+|y|) := by
  let w (t : ℝ) := (sqrt (1+t^2))⁻¹
  have hw : ∀ t ∈ Icc (-τ) τ, ContDiffAt ℝ 3 w t := fun t _ ↦ w_smooth 3 t
  have ha : ∀ t ∈ Icc (-τ) τ, ContDiffAt ℝ 3 alphaOfT t :=
    fun t ht ↦ alpha_smooth 3 t (τ_inside t (abs_le.mpr ht))
  obtain ⟨A,hA,hz⟩ := affine_deriv_bound w (fun t ↦ t*w t) hw
    (fun t ht ↦ contDiffAt_id.mul (hw t ht))
  obtain ⟨B,hB,hu⟩ := affine_deriv_bound (fun t ↦ alphaOfT t*w t)
    (fun t ↦ t*(alphaOfT t*w t))
    (fun t ht ↦ (ha t ht).mul (hw t ht))
    (fun t ht ↦ contDiffAt_id.mul ((ha t ht).mul (hw t ht)))
  let C := max 1 (max A B)
  refine ⟨C,le_max_left _ _,?_⟩
  intro n hn y t ht
  have hz' : zAux y = fun t ↦ y*w t+t*w t := by
    funext t; simp [zAux,w,div_eq_mul_inv]; ring
  have hu' : uAux y = fun t ↦ y*(alphaOfT t*w t)+t*(alphaOfT t*w t) := by
    funext t; simp [uAux,zAux,w,div_eq_mul_inv]; ring
  rw [hz',hu']
  exact ⟨(hz n hn y t ht).trans (mul_le_mul_of_nonneg_right
      ((le_max_left A B).trans (le_max_right 1 _)) (by positivity)),
    (hu n hn y t ht).trans (mul_le_mul_of_nonneg_right
      ((le_max_right A B).trans (le_max_right 1 _)) (by positivity))⟩


private noncomputable def logCDFKernel (u : ℝ) : ℝ := log (2*Φ u)
private theorem logCDFKernel_deriv : deriv logCDFKernel = millsRatio := by
  funext u
  have hd := ((cdf_hasDerivAt u).const_mul 2).log (by positivity [cdf_pos u])
  have hh : HasDerivAt logCDFKernel (millsRatio u) u := by
    convert hd using 1
    · rfl
    · unfold millsRatio
      field_simp [(cdf_pos u).ne']
  exact hh.deriv

private theorem mills_deriv : deriv millsRatio = fun u ↦ -u*millsRatio u-millsRatio u^2 :=
  funext fun u ↦ (millsRatio_hasDerivAt u).deriv

private theorem logCDFKernel_smooth : ContDiff ℝ 3 logCDFKernel := by
  have hm : Continuous millsRatio := continuous_iff_continuousAt.mpr
    fun u ↦ (millsRatio_hasDerivAt u).continuousAt
  have hmd : Differentiable ℝ millsRatio := fun u ↦ (millsRatio_hasDerivAt u).differentiableAt
  have hm1 : ContDiff ℝ 1 millsRatio := by
    rw [contDiff_one_iff_deriv]
    exact ⟨hmd,by rw [mills_deriv]; fun_prop⟩
  have hm2 : ContDiff ℝ 2 millsRatio := by
    rw [show (2:ℕ∞ω) = 1+1 by norm_num,contDiff_succ_iff_deriv]
    refine ⟨hmd,by simp,?_⟩
    rw [mills_deriv]
    exact (contDiff_id.neg.mul hm1).sub (hm1.pow 2)
  rw [show (3:ℕ∞ω) = 2+1 by norm_num,contDiff_succ_iff_deriv,logCDFKernel_deriv]
  refine ⟨fun u ↦ ?_,by simp,hm2⟩
  exact (((cdf_hasDerivAt u).const_mul 2).log (by positivity [cdf_pos u])).differentiableAt

private theorem logCDFKernel_second (u : ℝ) :
    iteratedDeriv 2 logCDFKernel u = -u*millsRatio u-millsRatio u^2 := by
  rw [iteratedDeriv_succ',iteratedDeriv_one,logCDFKernel_deriv,mills_deriv]

private theorem logCDFKernel_third (u : ℝ) :
    iteratedDeriv 3 logCDFKernel u = -millsRatio u -
      (u+2*millsRatio u)*iteratedDeriv 2 logCDFKernel u := by
  rw [iteratedDeriv_succ',iteratedDeriv_succ',iteratedDeriv_one,logCDFKernel_deriv,mills_deriv,
    logCDFKernel_second]
  have hd := (((hasDerivAt_id u).neg.mul (millsRatio_hasDerivAt u)).sub
    ((millsRatio_hasDerivAt u).pow 2))
  change deriv (-id * millsRatio - millsRatio^2) u = _
  rw [hd.deriv]
  simp [id]
  ring

private theorem logCDFKernel_deriv_bounds :
    ∃ C : ℝ, 1 ≤ C ∧ ∀ u,
      |deriv logCDFKernel u| ≤ C*(1+|u|) ∧
      |iteratedDeriv 2 logCDFKernel u| ≤ C*(1+|u|)^2 ∧
      |iteratedDeriv 3 logCDFKernel u| ≤ C*(1+|u|)^3 := by
  obtain ⟨A,hA,ha⟩ := millsRatio_linear_bound
  let B := A+A^2
  let D := A+(1+2*A)*B
  let C := max 1 (max A (max B D))
  have hC : 1 ≤ C := le_max_left _ _
  have hB : 0 < B := by dsimp [B]; positivity
  have hD : 0 < D := by dsimp [D]; positivity
  refine ⟨C,hC,?_⟩
  intro u
  let F := 1+|u|
  have hF : 1 ≤ F := le_add_of_nonneg_right (abs_nonneg _)
  have hFn : 0 ≤ F := zero_le_one.trans hF
  have hFu : |u| ≤ F := by dsimp [F]; linarith
  have h1 := ha u
  change |millsRatio u| ≤ A*F at h1
  have h2 : |iteratedDeriv 2 logCDFKernel u| ≤ B*F^2 := by
    rw [logCDFKernel_second]
    calc
      _ ≤ |-u*millsRatio u| + |millsRatio u ^ 2| := abs_sub _ _
      _ = |u| * |millsRatio u| + |millsRatio u|^2 := by rw [abs_mul,abs_neg,abs_pow]
      _ ≤ F*(A*F)+(A*F)^2 := add_le_add
        (mul_le_mul hFu h1 (abs_nonneg _) hFn)
        (pow_le_pow_left₀ (abs_nonneg _) h1 2)
      _ = _ := by dsimp [B]; ring
  have h3 : |iteratedDeriv 3 logCDFKernel u| ≤ D*F^3 := by
    rw [logCDFKernel_third]
    have hsum : |u+2*millsRatio u| ≤ (1+2*A)*F := calc
      _ ≤ |u| + |2*millsRatio u| := abs_add_le _ _
      _ = |u| + 2 * |millsRatio u| := by rw [abs_mul,abs_of_nonneg (by norm_num : (0:ℝ) ≤ 2)]
      _ ≤ F+2*(A*F) := add_le_add hFu (mul_le_mul_of_nonneg_left h1 (by norm_num))
      _ = _ := by ring
    calc
      _ ≤ |-millsRatio u| + |(u+2*millsRatio u)*iteratedDeriv 2 logCDFKernel u| := abs_sub _ _
      _ ≤ A*F+((1+2*A)*F)*(B*F^2) := by
        rw [abs_neg,abs_mul]
        exact add_le_add h1 (mul_le_mul hsum h2 (abs_nonneg _) (by positivity))
      _ ≤ D*F^3 := by
        have hh : F ≤ F^3 := by nlinarith [sq_nonneg (F-1),mul_nonneg (sub_nonneg.mpr hF) (sq_nonneg F)]
        dsimp [D]
        nlinarith [mul_le_mul_of_nonneg_left hh hA.le]
  have hAC : A ≤ C := (le_max_left _ _).trans (le_max_right _ _)
  have hBC : B ≤ C := (le_max_left B D).trans ((le_max_right A _).trans (le_max_right 1 _))
  have hDC : D ≤ C := (le_max_right B D).trans ((le_max_right A _).trans (le_max_right 1 _))
  refine ⟨?_,h2.trans (mul_le_mul_of_nonneg_right hBC (by positivity)),
    h3.trans (mul_le_mul_of_nonneg_right hDC (by positivity))⟩
  rw [logCDFKernel_deriv]
  exact h1.trans (mul_le_mul_of_nonneg_right hAC hFn)


private theorem correction_third_formula (y t : ℝ) (ht : t ∈ tDomain) :
    iteratedDeriv 3 (correction y) t =
      -(iteratedDeriv 3 (fun t : ℝ ↦ log (1+t^2)) t)/2 -
      (zAux y t*iteratedDeriv 3 (zAux y) t +
        3*deriv (zAux y) t*iteratedDeriv 2 (zAux y) t) +
      iteratedDeriv 3 logCDFKernel (uAux y t) * deriv (uAux y) t ^ 3 +
      3*iteratedDeriv 2 logCDFKernel (uAux y t)*iteratedDeriv 2 (uAux y) t*deriv (uAux y) t +
      deriv logCDFKernel (uAux y t)*iteratedDeriv 3 (uAux y) t := by
  let f (t : ℝ) := log (1+t^2)
  let z := zAux y
  let u := uAux y
  have hf : ContDiffAt ℝ 3 f t := by
    unfold f
    exact (contDiffAt_const.add (contDiffAt_id.pow 2)).log (by positivity)
  have hz := z_smooth 3 y t
  have hu := u_smooth 3 y t ht
  have hlog := logCDFKernel_smooth.contDiffAt (x := u t)
  have hcomp := hlog.comp t hu
  have he : correction y =
      fun t ↦ ((-1/2:ℝ)*f t + ((-1/2:ℝ)*(z t*z t) + y^2/2)) + (logCDFKernel ∘ u) t := by
    funext t
    simp [correction,f,z,u,logCDFKernel,Function.comp_def]
    ring
  have hsum : ContDiffAt ℝ 3 (fun t ↦ (-1/2:ℝ)*(z t*z t)+y^2/2) t :=
    (contDiffAt_const.mul (hz.mul hz)).add contDiffAt_const
  rw [he,iteratedDeriv_fun_add ((contDiffAt_const.mul hf).add hsum) hcomp,
    iteratedDeriv_fun_add (contDiffAt_const.mul hf) hsum,
    iteratedDeriv_fun_add (contDiffAt_const.mul (hz.mul hz)) contDiffAt_const,
    iteratedDeriv_const_mul_field,iteratedDeriv_const_mul_field,iteratedDeriv_fun_mul hz hz,
    iteratedDeriv_comp_three hlog hu]
  norm_num [iteratedDeriv_const,Finset.sum_range_succ,iteratedDeriv_zero,iteratedDeriv_one]
  dsimp [f,z,u]
  ring

/-- The fixed-order auxiliary derivative envelope. A deliberately loose
polynomial degree six is sufficient, with no need for numerical constants. -/
theorem correction_third_bound :
    ∃ C : ℝ, 0 < C ∧ ∀ y t, |t| ≤ τ →
      |iteratedDeriv 3 (correction y) t| ≤ C*(1+|y|)^6 := by
  obtain ⟨A,hA,hzu⟩ := zu_deriv_bounds
  obtain ⟨B,hB,hg⟩ := logCDFKernel_deriv_bounds
  obtain ⟨D,hD,hd⟩ := compact_deriv_bound (fun t : ℝ ↦ log (1+t^2)) 3
    (fun t _ ↦ (contDiffAt_const.add (contDiffAt_id.pow 2)).log (by positivity))
  let E := D + 4*A^2 + B*(1+A)^3*A^3 + 3*B*(1+A)^2*A^2 + B*(1+A)*A
  have hE : 0 < E := by dsimp [E]; positivity
  refine ⟨E,hE,?_⟩
  intro y t ht
  let F := 1+|y|
  have hF : 1 ≤ F := le_add_of_nonneg_right (abs_nonneg _)
  have hFn : 0 ≤ F := zero_le_one.trans hF
  have hA' : 0 ≤ A := zero_le_one.trans hA
  have hB' : 0 ≤ B := zero_le_one.trans hB
  have hz0 : |zAux y t| ≤ A*F := by simpa [iteratedDeriv_zero,F] using (hzu 0 (by decide) y t ht).1
  have hz1 : |deriv (zAux y) t| ≤ A*F := by simpa [iteratedDeriv_one,F] using (hzu 1 (by decide) y t ht).1
  have hz2 := (hzu 2 (by decide) y t ht).1
  have hz3 := (hzu 3 (by decide) y t ht).1
  have hu0 : |uAux y t| ≤ A*F := by simpa [iteratedDeriv_zero,F] using (hzu 0 (by decide) y t ht).2
  have hu1 : |deriv (uAux y) t| ≤ A*F := by simpa [iteratedDeriv_one,F] using (hzu 1 (by decide) y t ht).2
  have hu2 := (hzu 2 (by decide) y t ht).2
  have hu3 := (hzu 3 (by decide) y t ht).2
  have hFu : 1+|uAux y t| ≤ (1+A)*F := by nlinarith
  have hG1 : |deriv logCDFKernel (uAux y t)| ≤ B*(1+A)*F := by
    calc
      _ ≤ B*(1+|uAux y t|) := (hg _).1
      _ ≤ B*((1+A)*F) := mul_le_mul_of_nonneg_left hFu hB'
      _ = _ := by ring
  have hG2 : |iteratedDeriv 2 logCDFKernel (uAux y t)| ≤ B*(1+A)^2*F^2 := by
    calc
      _ ≤ B*(1+|uAux y t|)^2 := (hg _).2.1
      _ ≤ B*((1+A)*F)^2 := mul_le_mul_of_nonneg_left
        (pow_le_pow_left₀ (by positivity) hFu 2) hB'
      _ = _ := by ring
  have hG3 : |iteratedDeriv 3 logCDFKernel (uAux y t)| ≤ B*(1+A)^3*F^3 := by
    calc
      _ ≤ B*(1+|uAux y t|)^3 := (hg _).2.2
      _ ≤ B*((1+A)*F)^3 := mul_le_mul_of_nonneg_left
        (pow_le_pow_left₀ (by positivity) hFu 3) hB'
      _ = _ := by ring
  have hzterm : |zAux y t*iteratedDeriv 3 (zAux y) t +
      3*deriv (zAux y) t*iteratedDeriv 2 (zAux y) t| ≤ 4*A^2*F^2 := by
    calc
      _ ≤ |zAux y t*iteratedDeriv 3 (zAux y) t| +
        |3*deriv (zAux y) t*iteratedDeriv 2 (zAux y) t| := abs_add_le _ _
      _ ≤ (A*F)*(A*F) + 3*(A*F)*(A*F) := by
        rw [abs_mul,abs_mul,abs_mul,abs_of_nonneg (by norm_num : (0:ℝ) ≤ 3)]
        gcongr
      _ = _ := by ring
  have hterm1 : |iteratedDeriv 3 logCDFKernel (uAux y t)*deriv (uAux y) t^3| ≤
      B*(1+A)^3*A^3*F^6 := by
    rw [abs_mul,abs_pow]
    calc
      _ ≤ (B*(1+A)^3*F^3)*(A*F)^3 := by gcongr
      _ = _ := by ring
  have hterm2 : |3*iteratedDeriv 2 logCDFKernel (uAux y t)*iteratedDeriv 2 (uAux y) t *
      deriv (uAux y) t| ≤ 3*B*(1+A)^2*A^2*F^4 := by
    simp only [abs_mul,abs_of_nonneg (by norm_num : (0:ℝ) ≤ 3)]
    calc
      _ ≤ 3*(B*(1+A)^2*F^2)*(A*F)*(A*F) := by gcongr
      _ = _ := by ring
  have hterm3 : |deriv logCDFKernel (uAux y t)*iteratedDeriv 3 (uAux y) t| ≤
      B*(1+A)*A*F^2 := by
    rw [abs_mul]
    calc
      _ ≤ (B*(1+A)*F)*(A*F) := by gcongr
      _ = _ := by ring
  rw [correction_third_formula y t (τ_inside t ht)]
  have hf : |-(iteratedDeriv 3 (fun t : ℝ ↦ log (1+t^2)) t)/2| ≤ D := by
    rw [abs_div,abs_neg,abs_of_nonneg (by norm_num : (0:ℝ) ≤ 2)]
    linarith [hd t (abs_le.mp ht)]
  have hF2 : F^2 ≤ F^6 := pow_le_pow_right₀ hF (by decide)
  have hF4 : F^4 ≤ F^6 := pow_le_pow_right₀ hF (by decide)
  have hF6 : 1 ≤ F^6 := one_le_pow₀ hF
  calc
    _ ≤ _ := (abs_add_le _ _).trans (add_le_add
      ((abs_add_le _ _).trans (add_le_add ((abs_add_le _ _).trans (add_le_add
        (abs_sub _ _) le_rfl)) le_rfl)) le_rfl)
    _ ≤ D + 4*A^2*F^2 + B*(1+A)^3*A^3*F^6 +
        3*B*(1+A)^2*A^2*F^4 + B*(1+A)*A*F^2 :=
      add_le_add (add_le_add (add_le_add (add_le_add hf hzterm) hterm1) hterm2) hterm3
    _ ≤ E*F^6 := by
      dsimp [E]
      have h₀ := mul_le_mul_of_nonneg_left hF6 hD.le
      have h₂ := mul_le_mul_of_nonneg_left hF2 (show 0 ≤ 4*A^2 by positivity)
      have h₄ := mul_le_mul_of_nonneg_left hF4 (show 0 ≤ 3*B*(1+A)^2*A^2 by positivity)
      have h₂' := mul_le_mul_of_nonneg_left hF2 (show 0 ≤ B*(1+A)*A by positivity)
      nlinarith


theorem derivQuotient_bound :
    ∃ C : ℝ, 0 < C ∧ ∀ y t, |t| ≤ τ → |derivQuotient y t| ≤ C*(1+|y|)^6 := by
  obtain ⟨C,hC,hbound⟩ := correction_third_bound
  refine ⟨C/2,by positivity,?_⟩
  intro y t ht
  by_cases ht0 : t = 0
  · subst t
    rw [derivQuotient,ite_eq_left rfl,← (correction_jet y).2.2.2,abs_div,
      abs_of_nonneg (by norm_num : (0:ℝ) ≤ 2)]
    linarith [hbound y 0 (by simpa using τ_pos.le)]
  · obtain ⟨s,hs,he⟩ := correction_deriv_lagrange y t (τ_inside t ht) ht0
    have hs' : |s| ≤ τ := (show |s| ≤ |t| by
      simpa using abs_sub_left_of_mem_uIcc (a := (0:ℝ)) (b := t) (Ioo_subset_Icc_self hs)).trans ht
    rw [derivQuotient,ite_eq_right ht0,he,show iteratedDeriv 3 (correction y) s*t^2/2/t^2 =
      iteratedDeriv 3 (correction y) s/2 by field_simp [ht0]]
    rw [abs_div,abs_of_nonneg (by norm_num : (0:ℝ) ≤ 2)]
    linarith [hbound y s hs']

theorem nuisanceDerivative_bound :
    ∃ C : ℝ, 0 < C ∧ ∀ y t, |t| ≤ τ → |nuisanceDerivative y t| ≤ C*(1+|y|) := by
  obtain ⟨A,hA,hzu⟩ := zu_deriv_bounds
  obtain ⟨M,hM,hm⟩ := millsRatio_linear_bound
  obtain ⟨B,hB,hb⟩ := compact_deriv_bound alphaOfT 0
    (fun t ht ↦ alpha_smooth 0 t (τ_inside t (abs_le.mpr ht)))
  let C := A+B*M*(1+A)
  refine ⟨C,by dsimp [C]; positivity,?_⟩
  intro y t ht
  let F := 1+|y|
  have hF : 1 ≤ F := le_add_of_nonneg_right (abs_nonneg _)
  have hFn : 0 ≤ F := zero_le_one.trans hF
  have hz : |zAux y t| ≤ A*F := by simpa [iteratedDeriv_zero,F] using (hzu 0 (by decide) y t ht).1
  have hu : |uAux y t| ≤ A*F := by simpa [iteratedDeriv_zero,F] using (hzu 0 (by decide) y t ht).2
  have ha : |alphaOfT t| ≤ B := by simpa [iteratedDeriv_zero] using hb t (abs_le.mp ht)
  have hM' : |millsRatio (uAux y t)| ≤ M*(1+A)*F := by
    have hh : 1+|uAux y t| ≤ (1+A)*F := by nlinarith
    calc
      _ ≤ M*(1+|uAux y t|) := hm _
      _ ≤ M*((1+A)*F) := mul_le_mul_of_nonneg_left hh hM.le
      _ = _ := by ring
  have hs : 1 ≤ sqrt (1+t^2) := (le_sqrt (by norm_num) (by positivity)).mpr (by nlinarith)
  unfold nuisanceDerivative
  rw [abs_div,abs_of_nonneg (sqrt_nonneg _)]
  calc
    _ ≤ |-zAux y t+alphaOfT t*millsRatio (uAux y t)| :=
      div_le_self (abs_nonneg _) hs
    _ ≤ |zAux y t| + |alphaOfT t| * |millsRatio (uAux y t)| := by
      simpa [abs_neg,abs_mul] using abs_add_le (-zAux y t) (alphaOfT t*millsRatio (uAux y t))
    _ ≤ A*F+B*(M*(1+A)*F) := by gcongr
    _ = _ := by dsimp [C]; ring

@[expose] noncomputable def localBox : Set V :=
  {p | |p 0| ≤ 1/2 ∧ 1/2 ≤ p 1 ∧ p 1 ≤ 3/2 ∧ |tOfGamma (p 2)| ≤ τ}

theorem localBox_subset : localBox ⊆ centeredDomain := by
  intro p hp
  refine ⟨by linarith [hp.2.1],(gamma_valid_iff _).mp (τ_inside _ hp.2.2.2)⟩

theorem localBox_ball : ∃ ρ > 0, Metric.closedBall truth ρ ⊆ localBox := by
  let U : Set V := {p | |p 0| < 1/2 ∧ |p 1-1| < 1/2 ∧ |tOfGamma (p 2)| < τ}
  have hc (i : Fin 3) : Continuous (fun p : V ↦ p i) := PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) i
  have hU : IsOpen U :=
    (isOpen_lt (hc 0).abs continuous_const).inter
      ((isOpen_lt ((hc 1).sub continuous_const).abs continuous_const).inter
        (isOpen_lt (continuous_tOfGamma.comp (hc 2)).abs continuous_const))
  have h0 : truth ∈ U := by
    dsimp [U,truth]
    simp [tOfGamma_zero,τ_pos]
  obtain ⟨ρ,hρ,hsub⟩ := Metric.mem_nhds_iff.mp (hU.mem_nhds h0)
  refine ⟨ρ/2,by positivity,?_⟩
  intro p hp
  have h : p ∈ U := hsub (Metric.mem_ball.mpr (lt_of_le_of_lt hp (by linarith)))
  have hh := abs_lt.mp h.2.1
  exact ⟨h.1.le,by linarith,by linarith,h.2.2.le⟩

/-- The actual centred score has an L4 polynomial envelope on the
fixed box. The order-six exponent comes from three smooth t derivatives. -/
theorem fullScore_polynomial_envelope :
    ∃ C : ℝ, 0 < C ∧ ∀ x p, p ∈ localBox →
      ‖fullScore x p‖ ≤ C*(1+|x|)^6 := by
  obtain ⟨A,hA,hD⟩ := nuisanceDerivative_bound
  obtain ⟨B,hB,hq⟩ := derivQuotient_bound
  let M := 2+2*A+B/(3*k)
  have hM : 0 < M := by dsimp [M]; positivity [k_pos]
  refine ⟨3*M*2^6,by positivity,?_⟩
  intro x p hp
  let y := (x-p 0)/p 1
  let t := tOfGamma (p 2)
  let F := 1+|y|
  let G := 1+|x|
  have hF : 1 ≤ F := le_add_of_nonneg_right (abs_nonneg _)
  have hFn : 0 ≤ F := zero_le_one.trans hF
  have hG : 1 ≤ G := le_add_of_nonneg_right (abs_nonneg _)
  have hσ : 0 < p 1 := by linarith [hp.2.1]
  have hFG : F ≤ 2*G := by
    have hh : |y| ≤ 2 * |x| + 1 := by
      unfold y
      rw [abs_div,abs_of_pos hσ]
      apply (div_le_iff₀ hσ).mpr
      have h := abs_sub x (p 0)
      have h' := mul_le_mul_of_nonneg_left hp.2.1 (by positivity : 0 ≤ 2 * |x| + 1)
      linarith [hp.1]
    dsimp [F,G]; linarith
  have hDa := hD y t hp.2.2.2
  have hQa := hq y t hp.2.2.2
  change |nuisanceDerivative y t| ≤ A*F at hDa
  change |derivQuotient y t| ≤ B*F^6 at hQa
  have hF2 : F^2 ≤ F^6 := pow_le_pow_right₀ hF (by decide)
  have hF1 : F ≤ F^6 := by simpa using pow_le_pow_right₀ hF (show 1 ≤ (6:ℕ) by decide)
  have hF6 : 1 ≤ F^6 := one_le_pow₀ hF
  have hscore (i : Fin 3) : |fullScore x p i| ≤ M*F^6 := by
    fin_cases i
    · change |-nuisanceDerivative y t/p 1| ≤ M*F^6
      rw [abs_div,abs_neg,abs_of_pos hσ]
      apply (div_le_iff₀ hσ).mpr
      have hM2 : 2*A ≤ M := by dsimp [M]; linarith [div_nonneg hB.le (by positivity [k_pos] : 0 ≤ 3*k)]
      have h₁ := mul_le_mul_of_nonneg_left hF1 hA.le
      have h₂ := mul_le_mul_of_nonneg_right hM2 (by positivity : 0 ≤ F^6)
      have h₃ := mul_le_mul_of_nonneg_left hp.2.1 (by positivity : 0 ≤ M*F^6)
      nlinarith
    · change |-(1+y*nuisanceDerivative y t)/p 1| ≤ M*F^6
      rw [abs_div,abs_neg,abs_of_pos hσ]
      apply (div_le_iff₀ hσ).mpr
      have h := abs_add_le (1:ℝ) (y*nuisanceDerivative y t)
      rw [abs_one,abs_mul] at h
      have hy : |y| ≤ F := by dsimp [F]; linarith
      have h₁ := mul_le_mul hy hDa (abs_nonneg _) hFn
      have h₂ := mul_le_mul_of_nonneg_left hF2 hA.le
      have hM2 : 2+2*A ≤ M := by dsimp [M]; linarith [div_nonneg hB.le (by positivity [k_pos] : 0 ≤ 3*k)]
      have h₃ := mul_le_mul_of_nonneg_right hM2 (by positivity : 0 ≤ F^6)
      have h₄ := mul_le_mul_of_nonneg_left hp.2.1 (by positivity : 0 ≤ M*F^6)
      nlinarith
    · change |derivQuotient y t/(3*k)| ≤ M*F^6
      rw [abs_div,abs_of_pos (by positivity [k_pos] : 0 < 3*k)]
      have hh := div_le_div_of_nonneg_right hQa (by positivity [k_pos] : 0 ≤ 3*k)
      have hM2 : B/(3*k) ≤ M := by dsimp [M]; linarith
      calc
        _ ≤ B*F^6/(3*k) := hh
        _ = (B/(3*k))*F^6 := by ring
        _ ≤ _ := mul_le_mul_of_nonneg_right hM2 (by positivity)
  have hn : ‖fullScore x p‖ ≤ 3*M*F^6 := by
    have h0 := pow_le_pow_left₀ (abs_nonneg _) (hscore 0) 2
    have h1 := pow_le_pow_left₀ (abs_nonneg _) (hscore 1) 2
    have h2 := pow_le_pow_left₀ (abs_nonneg _) (hscore 2) 2
    simp only [sq_abs] at h0 h1 h2
    have he := EuclideanSpace.real_norm_sq_eq (fullScore x p)
    rw [Fin.sum_univ_three] at he
    apply (pow_le_pow_iff_left₀ (norm_nonneg _) (by positivity) (by decide : (2:ℕ) ≠ 0)).mp
    nlinarith [sq_nonneg (M*F^6)]
  calc
    _ ≤ 3*M*F^6 := hn
    _ ≤ 3*M*(2*G)^6 := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hFn hFG 6) (by positivity)
    _ = _ := by dsimp [G]; ring

theorem polynomial_envelope_memLp (C : ℝ) :
    MemLp (fun x : ℝ ↦ C*(1+|x|)^6) 4 ν := by
  have h := (IsGaussian.memLp_id ν 24 (by simp)).norm.add (memLp_const (1:ℝ))
  have hh := h.norm_rpow_div 6
  have hm : (24:ℝ≥0∞)/6 = 4 := by
    rw [← ENNReal.coe_ofNat 24, ← ENNReal.coe_ofNat 6, ← ENNReal.coe_div (by norm_num),
      ← ENNReal.coe_ofNat 4, ENNReal.coe_inj]
    apply NNReal.eq
    norm_num
  rw [hm] at hh
  have hp : MemLp (fun x : ℝ ↦ (1+|x|)^6) 4 ν := by
    convert hh using 1
    funext x
    simp only [Pi.add_apply,id_eq,Real.norm_eq_abs,ENNReal.toReal_ofNat,Real.rpow_natCast]
    rw [abs_of_nonneg (show 0 ≤ |x| + 1 by positivity),add_comm 1]
    exact (Real.rpow_natCast _ 6).symm
  exact hp.const_smul C

end Asymptotics.Singular.SkewNormal
end
