module

public import Asymptotics.Basic.Limit

set_option linter.style.header false

public section

namespace Asymptotics.Endpoint.Triang

/-- Endpoint Hessian quadratic form at fixed mode. The inverse-square
sums are S and T; the subtracted terms have coefficients W, L, R.
No probabilistic or differentiability fact is asserted by this definition. -/
@[expose] noncomputable def endpointCurvature (S T W L R u v : ℝ) :=
  S*u^2+T*v^2-W*(v-u)^2-L*u^2-R*v^2

/-- A lower bound uniform over directions, once the inverse-square sums
dominate the bounded terms. -/
theorem endpointCurvature_lower {S T W L R B u v : ℝ}
    (hW : 0 ≤ W) (hS : B+2*W+L ≤ S) (hT : B+2*W+R ≤ T) :
    B*(u^2+v^2) ≤ endpointCurvature S T W L R u v := by
  unfold endpointCurvature
  have h1 := mul_nonneg (sub_nonneg.mpr hS) (sq_nonneg u)
  have h2 := mul_nonneg (sub_nonneg.mpr hT) (sq_nonneg v)
  have h3 := mul_nonneg hW (sq_nonneg (u+v))
  nlinarith

/-- Fractional mode equation: varying endpoints at fixed candidate mode
perturbs its right side by at most endpoint errors divided by the truth width.
Here the candidate mode is inside its own fitted support. -/
theorem mode_fraction_perturbation {a b A B c : ℝ}
    (hw : a < b) (hW : A < B) (ha : A ≤ c) (hb : c ≤ B) :
    |(c-A)/(B-A)-(c-a)/(b-a)| ≤ (|A-a|+|B-b|)/(b-a) := by
  let t := (c-A)/(B-A)
  have ht0 : 0 ≤ t := div_nonneg (by linarith) (by linarith)
  have ht1 : t ≤ 1 := (div_le_one₀ (by linarith : 0 < B-A)).mpr (by linarith)
  have hte : t*(B-A) = c-A := by dsimp [t]; field_simp
  have he : t-(c-a)/(b-a) = ((1-t)*(a-A)+t*(b-B))/(b-a) := by
    field_simp
    nlinarith
  change |t-(c-a)/(b-a)| ≤ _
  rw [he,abs_div,abs_of_pos (sub_pos.mpr hw)]
  apply div_le_div_of_nonneg_right _ (sub_nonneg.mpr hw.le)
  calc
    _ ≤ |(1-t)*(a-A)|+|t*(b-B)| := abs_add_le _ _
    _ = (1-t)*|A-a|+t*|B-b| := by
      rw [abs_mul,abs_mul,abs_of_nonneg (sub_nonneg.mpr ht1),abs_of_nonneg ht0,
        abs_sub_comm a A,abs_sub_comm b B]
    _ ≤ _ := by
      have h1 := mul_nonneg ht0 (abs_nonneg (A-a))
      have h2 := mul_nonneg (sub_nonneg.mpr ht1) (abs_nonneg (B-b))
      nlinarith

/-- The deterministic absorption used at both stages of localization.
E and M are endpoint and mode errors; q is the empirical CDF error.
The local curvature coefficient B may depend on n. -/
theorem absorb_localization {E M q U C D B : ℝ}
    (hC : 0 ≤ C) (hB : C*D < B)
    (hm : M ≤ D*E+q) (he : B*E ≤ U+C*M) :
    E ≤ (U+C*q)/(B-C*D) := by
  rw [le_div_iff₀ (sub_pos.mpr hB)]
  have h := mul_le_mul_of_nonneg_left hm hC
  nlinarith

/-- Lower endpoint score contribution in the moving mode coordinate.
The term from the width is independent of the mode. -/
@[expose] noncomputable def leftModeTerm (a c x : ℝ) :=
  if x ≤ c then (c-a)⁻¹-(x-a)⁻¹ else 0

/-- The endpoint score is Lipschitz through the mode join, even
though the mode score itself jumps. -/
theorem leftModeTerm_lipschitz {a c t x δ : ℝ} (hδ : 0 < δ)
    (hc : δ ≤ c-a) (ht : δ ≤ t-a) :
    |leftModeTerm a c x-leftModeTerm a t x| ≤ |c-t|/δ^2 := by
  have invdiff {u v : ℝ} (hu : δ ≤ u-a) (hv : δ ≤ v-a) :
      |(u-a)⁻¹-(v-a)⁻¹| ≤ |u-v|/δ^2 := by
    have hu' : 0 < u-a := hδ.trans_le hu
    have hv' : 0 < v-a := hδ.trans_le hv
    have he : (u-a)⁻¹-(v-a)⁻¹ = (v-u)/((u-a)*(v-a)) := by
      field_simp
      ring
    rw [he,abs_div,abs_of_pos (mul_pos hu' hv'),abs_sub_comm v u]
    apply div_le_div_of_nonneg_left (abs_nonneg _) (sq_pos_of_pos hδ)
    exact (pow_two δ ▸ mul_le_mul hu hv hδ.le hu'.le)
  unfold leftModeTerm
  by_cases hxc : x ≤ c <;> by_cases hxt : x ≤ t
  · rw [ite_eq_left hxc,ite_eq_left hxt]
    rw [show (c-a)⁻¹-(x-a)⁻¹-((t-a)⁻¹-(x-a)⁻¹)=(c-a)⁻¹-(t-a)⁻¹ by ring]
    exact invdiff hc ht
  · rw [ite_eq_left hxc,ite_eq_right hxt,sub_zero]
    have hx : δ ≤ x-a := ht.trans (by linarith)
    refine (invdiff hc hx).trans ?_
    apply div_le_div_of_nonneg_right _ (sq_nonneg δ)
    rw [abs_of_nonneg (sub_nonneg.mpr hxc),abs_of_nonneg (by linarith : 0 ≤ c-t)]
    linarith
  · rw [ite_eq_right hxc,ite_eq_left hxt,zero_sub,abs_neg]
    have hx : δ ≤ x-a := hc.trans (by linarith)
    refine (invdiff ht hx).trans ?_
    apply div_le_div_of_nonneg_right _ (sq_nonneg δ)
    rw [abs_of_nonneg (sub_nonneg.mpr hxt),abs_of_nonpos (by linarith : c-t ≤ 0)]
    linarith
  · rw [ite_eq_right hxc,ite_eq_right hxt,sub_self,abs_zero]
    positivity

/-- If a truth distance is at least twice the parameter perturbation,
the perturbed inverse-square Hessian contribution retains at least a
quarter of its original size. -/
theorem perturbed_inverse_square {d h : ℝ} (hd : 0 < d) (hh : |h| ≤ d/2) :
    0 < d+h ∧ d⁻¹^2/4 ≤ (d+h)⁻¹^2 := by
  have h1 := le_abs_self h
  have h2 := neg_abs_le h
  have hp : 0 < d+h := by linarith
  have hupper : d+h ≤ 2*d := by linarith
  refine ⟨hp,?_⟩
  have hi := (inv_le_inv₀ (by positivity : 0 < 2*d) hp).mpr hupper
  have he : (2*d)⁻¹^2 = d⁻¹^2/4 := by rw [mul_inv, mul_pow]; norm_num; ring
  rw [← he]
  exact pow_le_pow_left₀ (inv_nonneg.mpr (by positivity)) hi 2

end Asymptotics.Endpoint.Triang
end
