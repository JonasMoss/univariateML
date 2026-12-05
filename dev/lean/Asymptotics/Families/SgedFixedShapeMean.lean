module
public import Asymptotics.Families.SgedFixedNormalizer
public import Asymptotics.Families.SgedHalfTail
set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real Asymptotics.Chaining
open scoped ENNReal Matrix
namespace Asymptotics.SgedSubunit
open SgedKernel (Parameter width loss logDensity law)
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3)

noncomputable def fixedCriterion (p : Parameter) (x : ℝ) (u : V) :=
  fixedNormalizer p u+u 1*halfCriterion p true x (u 0)+u 2*halfCriterion p false x (u 0)
noncomputable def halfDelta (p : Parameter) (left : Bool) (h x : ℝ) :=
  halfCriterion p left x (p.2.1+h)-halfCriterion p left x p.2.1
noncomputable def normalizerResidual (p : Parameter) (h : V) :=
  fixedNormalizer p (fixedTruth p+h)-fixedNormalizer p (fixedTruth p)-
    ⟪normGradient p (fixedTruth p),h⟫

theorem normalizerGradient_inner (p : Parameter) (h : V) :
    ⟪normGradient p (fixedTruth p),h⟫=leftFraction p/p.1*h 1+rightFraction p/p.1*h 2 := by
  rw [normGradient_at_truth]
  simp [PiLp.inner_apply,Fin.sum_univ_three,mul_comm]

theorem sideScore_sum (p : Parameter) (x : ℝ) :
    sideScore p true x+sideScore p false x=joinScore p x := by
  simp only [sideScore_eq,ite_true,Bool.false_eq_true,ite_false]
  rcases lt_trichotomy x p.2.1 with h|rfl|h
  · rw [ite_eq_left h,ite_eq_right (not_lt_of_ge h.le),add_zero]
  · simp [joinScore]
  · rw [ite_eq_right (not_lt_of_ge h.le),ite_eq_left h,zero_add]

theorem fixed_residual_eq (p : Parameter) (h : V) (x : ℝ) :
    shellResidual (fixedCriterion p) (fixedScore p) (fixedTruth p) h x =
      normalizerResidual p h+
        (halfDelta p true (h 0) x-sideScore p true x*h 0)+
        (halfDelta p false (h 0) x-sideScore p false x*h 0)+
        h 1*halfDelta p true (h 0) x+h 2*halfDelta p false (h 0) x := by
  rw [shellResidual,fixedScore_inner]
  unfold fixedCriterion normalizerResidual halfDelta
  rw [normalizerGradient_inner]
  simp only [PiLp.add_apply,show fixedTruth p 0=p.2.1 from rfl,show fixedTruth p 1=(1:ℝ) from rfl,show fixedTruth p 2=(1:ℝ) from rfl,one_mul]
  unfold halfRateScore halfCriterion
  simp only [ite_true,Bool.false_eq_true,ite_false,shift_self]
  rw [← sideScore_sum p x]
  ring

theorem halfDelta_integrable {p : Parameter} (hp : p∈domain) (hv1 : p.1≤1) (left : Bool) (h : ℝ) :
    Integrable (halfDelta p left h) (law p) := by
  let := probability hp
  exact (half_contrast_memLp hp hv1 left _).integrable (by norm_num)

theorem delta_sum {p : Parameter} (hp : p∈domain) (h x : ℝ) :
    halfDelta p true h x+halfDelta p false h x=
      logDensity x (shift p (p.2.1+h))-logDensity x p := by
  unfold halfDelta halfCriterion
  rw [shift_self]
  have h1 := sum_halfLoss hp x
  have h2 := sum_halfLoss (shift_mem hp (p.2.1+h)) x
  unfold logDensity shift width
  change -halfLoss (shift p (p.2.1+h)) true x- -halfLoss p true x+
    (-halfLoss (shift p (p.2.1+h)) false x- -halfLoss p false x)=
    -log (p.2.2.1+p.2.2.2)-log (Gamma (1+1/p.1))-loss x (shift p (p.2.1+h))-
      (-log (p.2.2.1+p.2.2.2)-log (Gamma (1+1/p.1))-loss x p)
  linarith

theorem fixed_residual_integral {p : Parameter} (hp : p∈domain) (hv : 1/2<p.1) (hv1 : p.1≤1) (h : V) :
    (∫ x,shellResidual (fixedCriterion p) (fixedScore p) (fixedTruth p) h x ∂law p) =
      normalizerResidual p h+(∫ x,logDensity x (shift p (p.2.1+h 0))-logDensity x p ∂law p)+
      h 1*(∫ x,halfDelta p true (h 0) x ∂law p)+h 2*(∫ x,halfDelta p false (h 0) x ∂law p) := by
  let := probability hp
  have hL := halfDelta_integrable hp hv1 true (h 0)
  have hR := halfDelta_integrable hp hv1 false (h 0)
  have hSL := (sideScore_memLp hp hv true).integrable (by norm_num)
  have hSR := (sideScore_memLp hp hv false).integrable (by norm_num)
  let a (x : ℝ) := halfDelta p true (h 0) x-sideScore p true x*h 0
  let b (x : ℝ) := halfDelta p false (h 0) x-sideScore p false x*h 0
  have ha : Integrable a (law p) := hL.sub (hSL.mul_const _)
  have hb : Integrable b (law p) := hR.sub (hSR.mul_const _)
  have hc : Integrable (fun x ↦ normalizerResidual p h+a x) (law p) := (integrable_const _).add ha
  have hd : Integrable (fun x ↦ normalizerResidual p h+a x+b x) (law p) := hc.add hb
  have he : Integrable (fun x ↦ normalizerResidual p h+a x+b x+h 1*halfDelta p true (h 0) x) (law p) := hd.add (hL.const_mul _)
  simp_rw [fixed_residual_eq]
  change (∫ x,normalizerResidual p h+a x+b x+h 1*halfDelta p true (h 0) x+h 2*halfDelta p false (h 0) x ∂law p)=_
  rw [integral_add he (hR.const_mul _),integral_add hd (hL.const_mul _),integral_add hc hb,
    integral_add (integrable_const _) ha,integral_const,integral_const_mul,integral_const_mul]
  unfold a b
  rw [integral_sub hL (hSL.mul_const _),integral_sub hR (hSR.mul_const _),integral_mul_const,integral_mul_const,
    sideScore_mean hp true,sideScore_mean hp false]
  have hh : (∫ x,halfDelta p true (h 0) x ∂law p)+(∫ x,halfDelta p false (h 0) x ∂law p)=
      ∫ x,logDensity x (shift p (p.2.1+h 0))-logDensity x p ∂law p := by
    rw [← integral_add hL hR]
    exact integral_congr_ae (ae_of_all _ (delta_sum hp (h 0)))
  simp only [probReal_univ,one_smul,ite_true,Bool.false_eq_true,ite_false]
  have hz : -1*p.1/(width p*Gamma (1/p.1))*h 0+1*p.1/(width p*Gamma (1/p.1))*h 0=0 := by ring
  linarith [hh,hz]

theorem join_quadratic_bound {p : Parameter} (hp : p∈domain) (hv : 1/2<p.1) (hv1 : p.1≤1) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, ∀ t : ℝ, |t|<δ →
      |(∫ x,logDensity x (shift p (p.2.1+t))-logDensity x p ∂law p)+joinInformation p*t^2/2|≤ε*t^2 := by
  obtain ⟨δ,hδ,hsmall⟩ := Metric.mem_nhdsWithin_iff.mp
    ((join_mean_quadratic hp hv hv1).eventually (Metric.ball_mem_nhds _ hε))
  refine ⟨δ,hδ,fun t ht ↦ ?_⟩
  by_cases ht0 : t=0
  · simp [ht0,shift_self]
  have h := hsmall (show t∈Metric.ball 0 δ∩{0}ᶜ from ⟨by simpa [Metric.mem_ball,Real.dist_eq] using ht,by simpa using ht0⟩)
  change dist ((∫ x,logDensity x (shift p (p.2.1+t))-logDensity x p ∂law p)/t^2) (-joinInformation p/2)<ε at h
  rw [Real.dist_eq] at h
  have he : (∫ x,logDensity x (shift p (p.2.1+t))-logDensity x p ∂law p)/t^2 - -joinInformation p/2 =
      ((∫ x,logDensity x (shift p (p.2.1+t))-logDensity x p ∂law p)+joinInformation p*t^2/2)/t^2 := by field_simp;ring
  rw [he,abs_div,abs_of_pos (sq_pos_of_ne_zero ht0)] at h
  exact ((div_lt_iff₀ (sq_pos_of_ne_zero ht0)).mp h).le

theorem half_linear_bound {p : Parameter} (hp : p∈domain) (hv : 1/2<p.1) (hv1 : p.1≤1)
    (left : Bool) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, ∀ t : ℝ, |t|<δ →
      |(∫ x,halfDelta p left t x ∂law p)-(∫ x,sideScore p left x ∂law p)*t|≤ε*|t| := by
  obtain ⟨δ,hδ,hsmall⟩ := Metric.mem_nhdsWithin_iff.mp
    ((half_contrast_first hp hv hv1 left).eventually (Metric.ball_mem_nhds _ hε))
  refine ⟨δ,hδ,fun t ht ↦ ?_⟩
  by_cases ht0 : t=0
  · simp [ht0,halfDelta]
  have h := hsmall (show t∈Metric.ball 0 δ∩{0}ᶜ from ⟨by simpa [Metric.mem_ball,Real.dist_eq] using ht,by simpa using ht0⟩)
  change dist ((∫ x,halfDelta p left t x ∂law p)/t) (∫ x,sideScore p left x ∂law p)<ε at h
  rw [Real.dist_eq] at h
  have he : (∫ x,halfDelta p left t x ∂law p)/t-(∫ x,sideScore p left x ∂law p)=
      ((∫ x,halfDelta p left t x ∂law p)-(∫ x,sideScore p left x ∂law p)*t)/t := by field_simp
  rw [he,abs_div] at h
  exact ((div_lt_iff₀ (abs_pos.mpr ht0)).mp h).le

theorem fixed_mean_expansion {p : Parameter} (hp : p∈domain) (hv : 1/2<p.1) (hv1 : p.1≤1) :
    ∀ ε>0, ∃ δ>0, ∀ h : V, ‖h‖≤1/2 → ‖h‖<δ →
      |(∫ x,shellResidual (fixedCriterion p) (fixedScore p) (fixedTruth p) h x ∂law p)+
      ⟪op (fixedInformation p) h,h⟫/2|≤ε*‖h‖^2 := by
  intro ε hε
  obtain ⟨δN,hN,hN'⟩ := fixedNormalizer_quadratic hp (ε/4) (by positivity)
  obtain ⟨δJ,hJ,hJ'⟩ := join_quadratic_bound hp hv hv1 (show 0<ε/4 by positivity)
  obtain ⟨δL,hL,hL'⟩ := half_linear_bound hp hv hv1 true (show 0<ε/4 by positivity)
  obtain ⟨δR,hR,hR'⟩ := half_linear_bound hp hv hv1 false (show 0<ε/4 by positivity)
  let δ := min (min δN δJ) (min δL δR)
  refine ⟨δ,lt_min (lt_min hN hJ) (lt_min hL hR),fun h hh hsmall ↦ ?_⟩
  have hn (i : Fin 3) : |h i|≤‖h‖ := PiLp.norm_apply_le h i
  have hn' (i : Fin 3) : (h i)^2≤‖h‖^2 := by
    rw [← sq_abs (h i)]
    exact pow_le_pow_left₀ (abs_nonneg _) (hn i) 2
  have hN0 := hN' h (hsmall.trans_le ((min_le_left _ _).trans (min_le_left _ _)))
  have hJ0 := hJ' (h 0) ((hn 0).trans_lt (hsmall.trans_le ((min_le_left _ _).trans (min_le_right _ _))))
  have hL0 := hL' (h 0) ((hn 0).trans_lt (hsmall.trans_le ((min_le_right _ _).trans (min_le_left _ _))))
  have hR0 := hR' (h 0) ((hn 0).trans_lt (hsmall.trans_le ((min_le_right _ _).trans (min_le_right _ _))))
  let A := ∫ x,logDensity x (shift p (p.2.1+h 0))-logDensity x p ∂law p
  let B := ∫ x,halfDelta p true (h 0) x ∂law p
  let C := ∫ x,halfDelta p false (h 0) x ∂law p
  let L := ∫ x,sideScore p true x ∂law p
  let R := ∫ x,sideScore p false x ∂law p
  have hquad : ⟪op (fixedInformation p) h,h⟫/2 =
    -⟪op (normHessian p) h,h⟫/2+joinInformation p*(h 0)^2/2-h 1*L*h 0-h 2*R*h 0 := by
    rw [fixedInformation_explicit hp hv]
    rw [real_inner_comm h (op (explicitInformation p) h),real_inner_comm h (op (normHessian p) h)]
    simp only [Matrix.inner_toEuclideanCLM]
    dsimp [L,R]
    rw [sideScore_mean hp true,sideScore_mean hp false]
    simp [explicitInformation,normHessian,Matrix.mulVec,dotProduct,Fin.sum_univ_three]
    ring
  rw [fixed_residual_integral hp hv hv1,hquad]
  change |normalizerResidual p h+A+h 1*B+h 2*C+_|≤_
  have he : normalizerResidual p h+A+h 1*B+h 2*C+
      (-⟪op (normHessian p) h,h⟫/2+joinInformation p*(h 0)^2/2-h 1*L*h 0-h 2*R*h 0) =
      (normalizerResidual p h-⟪op (normHessian p) h,h⟫/2)+(A+joinInformation p*(h 0)^2/2)+
        h 1*(B-L*h 0)+h 2*(C-R*h 0) := by ring
  rw [he]
  have hN1 : |normalizerResidual p h-⟪op (normHessian p) h,h⟫/2|≤ε/4*‖h‖^2 := hN0
  have hJ1 : |A+joinInformation p*(h 0)^2/2|≤ε/4*‖h‖^2 :=
    hJ0.trans (mul_le_mul_of_nonneg_left (hn' 0) (by positivity))
  have hL1 : |h 1*(B-L*h 0)|≤ε/4*‖h‖^2 := by
    rw [abs_mul]
    exact (mul_le_mul (hn 1) hL0 (abs_nonneg _) (norm_nonneg _)).trans (by
      have ht := mul_le_mul_of_nonneg_left (hn 0) (by positivity : 0≤‖h‖*(ε/4))
      nlinarith)
  have hR1 : |h 2*(C-R*h 0)|≤ε/4*‖h‖^2 := by
    rw [abs_mul]
    exact (mul_le_mul (hn 2) hR0 (abs_nonneg _) (norm_nonneg _)).trans (by
      have ht := mul_le_mul_of_nonneg_left (hn 0) (by positivity : 0≤‖h‖*(ε/4))
      nlinarith)
  calc
    _ ≤ |normalizerResidual p h-⟪op (normHessian p) h,h⟫/2|+
      |A+joinInformation p*(h 0)^2/2|+|h 1*(B-L*h 0)|+|h 2*(C-R*h 0)| :=
      (abs_add_le _ _).trans (add_le_add ((abs_add_le _ _).trans (add_le_add (abs_add_le _ _) le_rfl)) le_rfl)
    _ ≤ _ := by linarith
end Asymptotics.SgedSubunit
end
