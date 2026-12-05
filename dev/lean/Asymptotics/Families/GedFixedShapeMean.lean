module
public import Asymptotics.Families.GedFixedShapeMoments
public import Asymptotics.Special.Binet
import all Asymptotics.Families.GedCuspL2
import all Asymptotics.Families.GedCuspLocationLimit
set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real Asymptotics.Chaining
open scoped ENNReal Matrix
namespace Asymptotics.GedSubunit
local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)

def jointTruth (p : Parameter) : V := WithLp.toLp 2 ![p.1,1]
def jointDomain : Set V := {u | 0<u 1}

noncomputable def jointCriterion (p : Parameter) (x : ℝ) (u : V) :=
  -log (2*p.2.1*Gamma (1+1/p.2.2))+log (u 1)/p.2.2-u 1*powerLoss (u 0,p.2.1,p.2.2) x

noncomputable def locContrast (p : Parameter) (h x : ℝ) :=
  logDensity x (p.1+h,p.2.1,p.2.2)-logDensity x p

theorem locContrast_integrable {p : Parameter} (hp : p∈domain) (h : ℝ) :
    Integrable (locContrast p h) (law p) :=
  (integrable_logDensity hp (show (p.1+h,p.2.1,p.2.2)∈domain from hp)).sub (integrable_logDensity_truth hp)

theorem joint_residual_eq (p : Parameter) (h : V) (x : ℝ) :
    shellResidual (jointCriterion p) (jointScore p) (jointTruth p) h x =
      (1+h 1)*(locContrast p (h 0) x-locationScore p x*h 0)+
      h 1*(locationScore p x*h 0)+(log (1+h 1)-h 1)/p.2.2 := by
  rw [shellResidual,jointScore_inner]
  unfold jointCriterion jointTruth locContrast powerLoss GedSubunit.logDensity Ged.logDensity rateScore
  simp only [PiLp.add_apply,WithLp.ofLp_toLp,Matrix.cons_val_zero,Matrix.cons_val_one,log_one,zero_div,one_mul]
  unfold powerLoss
  ring

theorem joint_residual_integral {p : Parameter} (hp : p∈domain) (hv : 1/2<p.2.2) (h : V) :
    (∫ x,shellResidual (jointCriterion p) (jointScore p) (jointTruth p) h x ∂law p)=
      (1+h 1)*(∫ x,locContrast p (h 0) x ∂law p)+(log (1+h 1)-h 1)/p.2.2 := by
  let := law_isProbabilityMeasure hp
  have hL := (location_score_memLp hp hv).integrable (by norm_num)
  have hA := locContrast_integrable hp (h 0)
  have hi : Integrable (fun x ↦ locContrast p (h 0) x-locationScore p x*h 0) (law p) :=
    hA.sub (hL.mul_const _)
  simp_rw [joint_residual_eq]
  have h1 := hi.const_mul (1+h 1)
  have h2 := (hL.mul_const (h 0)).const_mul (h 1)
  have h12 : Integrable (fun x ↦ (1+h 1)*(locContrast p (h 0) x-locationScore p x*h 0)+
      h 1*(locationScore p x*h 0)) (law p) := h1.add h2
  rw [integral_add h12 (integrable_const _),integral_add h1 h2,
    integral_const_mul,integral_sub hA (hL.mul_const _),integral_mul_const,
    integral_const_mul,integral_mul_const,location_score_centered hp,integral_const]
  simp

theorem log_quadratic {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, ∀ t : ℝ, |t|<δ → |log (1+t)-t+t^2/2|≤ε*t^2 := by
  have h := (hasDerivAt_iff_isLittleO_nhds_zero.mp Binet.logQuot_first).bound hε
  obtain ⟨δ,hδ,hsmall⟩ := Metric.mem_nhds_iff.mp h
  refine ⟨δ,hδ,?_⟩
  intro t ht
  by_cases ht0 : t=0
  · simp [ht0]
  have hbound := hsmall (by simpa [Metric.mem_ball,Real.dist_eq] using ht)
  -- normalize the derivative remainder at zero
  change ‖Binet.logQuot (0+t)-Binet.logQuot 0-t•(-1/2:ℝ)‖≤ε*‖t‖ at hbound
  simp only [zero_add,Binet.logQuot_zero,smul_eq_mul,Real.norm_eq_abs,mul_comm t] at hbound
  rw [Binet.logQuot_formula ht0] at hbound
  have he : log (1+t)-t+t^2/2 = (log (1+t)/t-1-(-1/2)*t)*t := by field_simp; ring
  rw [he,abs_mul]
  calc
    _ ≤ ε*|t| *|t| := mul_le_mul_of_nonneg_right hbound (abs_nonneg _)
    _ = _ := by rw [mul_assoc,← sq, sq_abs]

theorem loc_quadratic_bound {p : Parameter} (hp : p∈domain) (hv : 1/2<p.2.2) (hv1 : p.2.2≤1)
    {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, ∀ t : ℝ, |t|<δ →
      |(∫ x,locContrast p t x ∂law p)+locationInformation p*t^2/2|≤ε*t^2 := by
  obtain ⟨δ,hδ,hsmall⟩ := Metric.mem_nhdsWithin_iff.mp
    ((location_mean_quadratic hp hv hv1).eventually (Metric.ball_mem_nhds _ hε))
  refine ⟨δ,hδ,fun t ht ↦ ?_⟩
  by_cases ht0 : t=0
  · simp [ht0,locContrast]
  have h := hsmall (show t∈Metric.ball 0 δ ∩ {0}ᶜ from
    ⟨by simpa [Metric.mem_ball,Real.dist_eq] using ht,by simpa using ht0⟩)
  change dist ((∫ x,locContrast p t x ∂law p)/t^2) (-locationInformation p/2)<ε at h
  rw [Real.dist_eq] at h
  have he : (∫ x,locContrast p t x ∂law p)/t^2 - -locationInformation p/2 =
      ((∫ x,locContrast p t x ∂law p)+locationInformation p*t^2/2)/t^2 := by field_simp;ring
  rw [he,abs_div,abs_of_pos (sq_pos_of_ne_zero ht0)] at h
  exact ((div_lt_iff₀ (sq_pos_of_ne_zero ht0)).mp h).le

theorem joint_mean_expansion {p : Parameter} (hp : p∈domain) (hv : 1/2<p.2.2) (hv1 : p.2.2≤1) :
    ∀ ε>0, ∃ δ>0, ∀ h : V, ‖h‖≤1/2 → ‖h‖<δ →
      |(∫ x,shellResidual (jointCriterion p) (jointScore p) (jointTruth p) h x ∂law p)+
      ⟪op (jointInfo p) h,h⟫/2|≤ε*‖h‖^2 := by
  intro ε hε
  have hv0 := hp.2
  have hI := locationInformation_pos hp hv
  obtain ⟨δ₁,hδ₁,hloc⟩ := loc_quadratic_bound hp hv hv1 (show 0<ε/4 by positivity)
  obtain ⟨δ₂,hδ₂,hlog⟩ := log_quadratic (show 0<ε*p.2.2/4 by positivity)
  let δ := min δ₁ (min δ₂ (ε/(2*locationInformation p)))
  have hδ : 0<δ := lt_min hδ₁ (lt_min hδ₂ (by positivity))
  refine ⟨δ,hδ,fun h hh hh' ↦ ?_⟩
  have hnorm (i : Fin 2) : |h i|≤‖h‖ := PiLp.norm_apply_le h i
  have hnormsq (i : Fin 2) : (h i)^2≤‖h‖^2 := by
    rw [← sq_abs (h i)]
    exact pow_le_pow_left₀ (abs_nonneg _) (hnorm i) 2
  have hnorm1 : |1+h 1|≤2 := (abs_add_le _ _).trans (by rw [abs_one]; linarith [hnorm 1])
  have h0 := hloc (h 0) ((hnorm 0).trans_lt (hh'.trans_le (min_le_left _ _)))
  have h1 := hlog (h 1) ((hnorm 1).trans_lt (hh'.trans_le ((min_le_right _ _).trans (min_le_left _ _))))
  have hsmall : |h 1|≤ε/(2*locationInformation p) :=
    (hnorm 1).trans (hh'.le.trans ((min_le_right _ _).trans (min_le_right _ _)))
  have hsmall' := (le_div_iff₀ (by positivity : 0<2*locationInformation p)).mp hsmall
  have hquad : ⟪op (jointInfo p) h,h⟫=locationInformation p*(h 0)^2+(h 1)^2/p.2.2 := by
    rw [real_inner_comm,Matrix.inner_toEuclideanCLM]
    simp [jointInfo,Matrix.mulVec,dotProduct,Fin.sum_univ_two]
    ring
  rw [joint_residual_integral hp hv,hquad]
  let A := ∫ x,locContrast p (h 0) x ∂law p
  have he : (1+h 1)*A+(log (1+h 1)-h 1)/p.2.2+
      (locationInformation p*(h 0)^2+(h 1)^2/p.2.2)/2 =
      (1+h 1)*(A+locationInformation p*(h 0)^2/2)-
      h 1*(locationInformation p*(h 0)^2/2)+(log (1+h 1)-h 1+(h 1)^2/2)/p.2.2 := by ring
  change |(1+h 1)*A+(log (1+h 1)-h 1)/p.2.2+
      (locationInformation p*(h 0)^2+(h 1)^2/p.2.2)/2|≤_
  rw [he]
  calc
    _ ≤ |(1+h 1)*(A+locationInformation p*(h 0)^2/2)|+
        |h 1*(locationInformation p*(h 0)^2/2)|+
        |(log (1+h 1)-h 1+(h 1)^2/2)/p.2.2| :=
      (abs_add_le _ _).trans (by
        apply add_le_add _ le_rfl
        rw [sub_eq_add_neg]
        have ht := abs_add_le ((1+h 1)*(A+locationInformation p*(h 0)^2/2)) (-(h 1*(locationInformation p*(h 0)^2/2)))
        rw [abs_neg] at ht
        exact ht)
    _ ≤ 2*(ε/4*(h 0)^2)+(ε/4)*(h 0)^2+(ε/4)*(h 1)^2 := by
      rw [abs_mul,abs_mul,abs_of_nonneg (by positivity : 0≤locationInformation p*(h 0)^2/2),
        abs_div,abs_of_pos hv0]
      have ht : |h 1| *(locationInformation p*(h 0)^2/2)≤(ε/4)*(h 0)^2 := by
        have h := mul_le_mul_of_nonneg_right hsmall' (sq_nonneg (h 0))
        nlinarith
      have hu : |log (1+h 1)-h 1+(h 1)^2/2| /p.2.2≤ε/4*(h 1)^2 :=
        (div_le_iff₀ hv0).mpr (h1.trans_eq (by ring))
      exact add_le_add (add_le_add (mul_le_mul hnorm1 h0 (abs_nonneg _) (by norm_num)) ht) hu
    _ ≤ ε*‖h‖^2 := by
      have hn := EuclideanSpace.real_norm_sq_eq h
      rw [Fin.sum_univ_two] at hn
      rw [hn]
      nlinarith [mul_nonneg hε.le (sq_nonneg (h 0)),mul_nonneg hε.le (sq_nonneg (h 1))]
end Asymptotics.GedSubunit
end
