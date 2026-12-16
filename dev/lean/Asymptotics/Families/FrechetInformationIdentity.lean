module

public import Asymptotics.Families.FrechetInformationAlgebra
public import Asymptotics.Families.FrechetMajorantMoments
import all Asymptotics.Families.FrechetScore

set_option linter.style.header false

/-!
# Mean Fréchet curvature and score information

## Deviations

The mean identity is evaluated at each fixed positive shape and scale.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.Frechet

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "d" => LocScale.baseDensity Gumbel.loss
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

/-- Exponential-polynomial functions have all integer absolute moments
under the standardized Gumbel law. This closure predicate allows the
integration-by-parts primitive and derivative to be treated uniformly. -/
def AllPowers (f : ℝ → ℝ) : Prop :=
  Continuous f ∧ ∀ n : ℕ, Integrable (fun z ↦ |f z|^n) standardLaw

theorem AllPowers.const (a : ℝ) : AllPowers (fun _ ↦ a) := by
  let := standardLaw_probability
  exact ⟨continuous_const, fun _ ↦ integrable_const _⟩

theorem AllPowers.id : AllPowers (fun z : ℝ ↦ z) := by
  refine ⟨continuous_id,?_⟩
  intro n
  simpa using standard_weight_integrable n (r:=0) le_rfl

theorem AllPowers.expNeg {r : ℝ} (hr : 0≤r) :
    AllPowers (fun z ↦ Real.exp (-(r*z))) := by
  refine ⟨by fun_prop,?_⟩
  intro n
  have H := standard_weight_integrable 0 (r:=(n:ℝ)*r) (by positivity)
  refine H.congr (ae_of_all _ fun z ↦ ?_)
  change |z|^0*Real.exp (-((n:ℝ)*r*z))=|Real.exp (-(r*z))|^n
  rw [pow_zero,one_mul,abs_of_pos (Real.exp_pos _),← Real.exp_nat_mul]
  congr 1
  ring

theorem AllPowers.neg {f : ℝ→ℝ} (hf : AllPowers f) : AllPowers (fun z ↦ -f z) :=
  ⟨hf.1.neg,fun n ↦ by simpa using hf.2 n⟩

theorem AllPowers.add {f g : ℝ→ℝ} (hf : AllPowers f) (hg : AllPowers g) :
    AllPowers (fun z ↦ f z+g z) := by
  refine ⟨hf.1.add hg.1,?_⟩
  intro n
  apply (((hf.2 n).add (hg.2 n)).const_mul ((2:ℝ)^n)).mono'
    ((hf.1.add hg.1).abs.pow n).aestronglyMeasurable
  filter_upwards with z
  change ‖|f z+g z|^n‖ ≤ 2^n*(|f z|^n+|g z|^n)
  rw [Real.norm_of_nonneg (pow_nonneg (abs_nonneg _) _)]
  have h : |f z+g z|≤2*max |f z| |g z| := (abs_add_le _ _).trans
    (by linarith [le_max_left |f z| |g z|,le_max_right |f z| |g z|])
  calc
    _ ≤ (2*max |f z| |g z|)^n := pow_le_pow_left₀ (abs_nonneg _) h _
    _ = 2^n*(max |f z| |g z|)^n := mul_pow _ _ _
    _ ≤ _ := by
      apply mul_le_mul_of_nonneg_left _ (by positivity)
      rcases le_or_gt |f z| |g z| with h|h
      · rw [max_eq_right h]
        linarith [pow_nonneg (abs_nonneg (f z)) n]
      · rw [max_eq_left h.le]
        linarith [pow_nonneg (abs_nonneg (g z)) n]

theorem AllPowers.sub {f g : ℝ→ℝ} (hf : AllPowers f) (hg : AllPowers g) :
    AllPowers (fun z ↦ f z-g z) := by
  simpa [sub_eq_add_neg] using hf.add hg.neg

theorem AllPowers.mul {f g : ℝ→ℝ} (hf : AllPowers f) (hg : AllPowers g) :
    AllPowers (fun z ↦ f z*g z) := by
  refine ⟨hf.1.mul hg.1,?_⟩
  intro n
  apply ((hf.2 (n*2)).add (hg.2 (n*2))).mono'
    ((hf.1.mul hg.1).abs.pow n).aestronglyMeasurable
  filter_upwards with z
  change ‖|f z*g z|^n‖≤|f z|^(n*2)+|g z|^(n*2)
  rw [Real.norm_of_nonneg (pow_nonneg (abs_nonneg _) _),abs_mul,mul_pow,pow_mul,pow_mul]
  nlinarith [sq_nonneg (|f z|^n-|g z|^n),
    sq_nonneg (|f z|^n),sq_nonneg (|g z|^n)]

theorem AllPowers.const_mul {f : ℝ→ℝ} (hf : AllPowers f) (a : ℝ) :
    AllPowers (fun z ↦ a*f z) := (AllPowers.const a).mul hf

theorem AllPowers.mul_const {f : ℝ→ℝ} (hf : AllPowers f) (a : ℝ) :
    AllPowers (fun z ↦ f z*a) := hf.mul (AllPowers.const a)

theorem AllPowers.div_const {f : ℝ→ℝ} (hf : AllPowers f) (a : ℝ) :
    AllPowers (fun z ↦ f z/a) := by
  simpa [div_eq_mul_inv] using hf.mul_const a⁻¹

theorem AllPowers.sq {f : ℝ→ℝ} (hf : AllPowers f) : AllPowers (fun z ↦ f z^2) := by
  simpa [pow_two] using hf.mul hf

theorem AllPowers.integrable {f : ℝ→ℝ} (hf : AllPowers f) : Integrable f standardLaw := by
  apply (hf.2 1).mono' hf.1.aestronglyMeasurable
  exact ae_of_all _ fun z ↦ by simp [Real.norm_eq_abs]

theorem AllPowers.weighted_integrable {f : ℝ→ℝ} (hf : AllPowers f) :
    Integrable (fun z ↦ d z*f z) := by
  have hi := hf.integrable
  have hm : Measurable (fun z ↦ ENNReal.ofReal (d z)) := by
    unfold LocScale.baseDensity Gumbel.loss
    fun_prop
  rw [standardLaw,integrable_withDensity_iff_integrable_smul' hm
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hi
  have hd0 (z : ℝ) : 0≤d z := (Real.exp_pos _).le
  simpa only [ENNReal.toReal_ofReal (hd0 _),smul_eq_mul] using hi

theorem velocity_allPowers {k s : ℝ} (hk : 0<k) (h : Param) : AllPowers (velocity k s h) := by
  have he := AllPowers.expNeg (inv_nonneg.mpr hk.le)
  exact (((AllPowers.id.const_mul h.1).div_const k).sub
    (he.const_mul (h.2.1*k/s))).sub (AllPowers.const (h.2.2*k/s))

theorem velocityZ_allPowers {k s : ℝ} (hk : 0<k) (h : Param) : AllPowers (velocityZ k s h) :=
  (AllPowers.const (h.1/k)).add ((AllPowers.expNeg (inv_nonneg.mpr hk.le)).const_mul (h.2.1/s))

theorem velocityZZ_allPowers {k s : ℝ} (hk : 0<k) (h : Param) : AllPowers (velocityZZ k s h) :=
  (AllPowers.expNeg (inv_nonneg.mpr hk.le)).const_mul (-h.2.1/(k*s))

theorem velocityP_allPowers {k s : ℝ} (hk : 0<k) (h : Param) : AllPowers (velocityP k s h) := by
  have he := AllPowers.expNeg (inv_nonneg.mpr hk.le)
  exact (((AllPowers.id.const_mul (-h.1^2)).div_const (k^2)).sub
    ((he.const_mul h.2.1).mul ((AllPowers.const (h.1/s-k*h.2.2/s^2)).add
      ((AllPowers.id.const_mul h.1).div_const (k*s))))).sub (AllPowers.const (h.2.2*(h.1/s-k*h.2.2/s^2)))

theorem velocityPZ_allPowers {k s : ℝ} (hk : 0<k) (h : Param) : AllPowers (velocityPZ k s h) := by
  have he := AllPowers.expNeg (inv_nonneg.mpr hk.le)
  exact ((AllPowers.const (-h.1^2/k^2)).add
    (((he.const_mul h.2.1).mul ((AllPowers.const (h.1/s-k*h.2.2/s^2)).add
      ((AllPowers.id.const_mul h.1).div_const (k*s)))).div_const k)).sub
    (((he.const_mul h.2.1).mul_const h.1).div_const (k*s))

theorem projectedS_allPowers {k s : ℝ} (hk : 0<k) (h : Param) : AllPowers (projectedS k s h) := by
  have he : AllPowers (fun z ↦ Real.exp (-z)) := by
    simpa using AllPowers.expNeg (r:=1) zero_le_one
  exact (velocityZ_allPowers hk h).add ((he.sub (AllPowers.const 1)).mul (velocity_allPowers hk h))

theorem projectedSZ_allPowers {k s : ℝ} (hk : 0<k) (h : Param) : AllPowers (projectedSZ k s h) := by
  have he : AllPowers (fun z ↦ Real.exp (-z)) := by
    simpa using AllPowers.expNeg (r:=1) zero_le_one
  exact ((velocityZZ_allPowers hk h).sub (he.mul (velocity_allPowers hk h))).add
    ((he.sub (AllPowers.const 1)).mul (velocityZ_allPowers hk h))

@[expose] noncomputable def transportedH (k s : ℝ) (h : Param) (z : ℝ) : ℝ :=
  velocityPZ k s h z+(Real.exp (-z)-1)*velocityP k s h z+
    projectedSZ k s h z*velocity k s h z

theorem transportedH_allPowers {k s : ℝ} (hk : 0<k) (h : Param) : AllPowers (transportedH k s h) := by
  have he : AllPowers (fun z ↦ Real.exp (-z)) := by
    simpa using AllPowers.expNeg (r:=1) zero_le_one
  exact ((velocityPZ_allPowers hk h).add ((he.sub (AllPowers.const 1)).mul
    (velocityP_allPowers hk h))).add ((projectedSZ_allPowers hk h).mul (velocity_allPowers hk h))

/-- The standardized Hessian plus squared score is an integrable exact
derivative after multiplication by the Gumbel density. -/
theorem transported_information_identity {k s : ℝ} (hk : 0<k) (h : Param) :
    (∫ z, transportedH k s h z ∂standardLaw)=
      -(∫ z, (projectedS k s h z)^2 ∂standardLaw) := by
  let v := velocity k s h
  let W := velocityP k s h
  let S := projectedS k s h
  let F := fun z ↦ W z+v z*S z
  let H := fun z ↦ transportedH k s h z+(S z)^2
  have hF : AllPowers F := (velocityP_allPowers hk h).add
    ((velocity_allPowers hk h).mul (projectedS_allPowers hk h))
  have hH : AllPowers H := (transportedH_allPowers hk h).add (projectedS_allPowers hk h).sq
  have hd : (∫ z, d z*H z)=0 := by
    apply integral_eq_zero_of_hasDerivAt_of_integrable (f:=fun z ↦ d z*F z) _
      hH.weighted_integrable hF.weighted_integrable
    intro z
    have hder := (density_hasDerivAt z).mul ((velocityP_hasDerivAt k s h z).add
      ((velocity_hasDerivAt (s:=s) hk h z).mul (projectedS_hasDerivAt (s:=s) hk h z)))
    refine hder.congr_deriv ?_
    unfold H transportedH S
    simp only [Pi.add_apply,Pi.mul_apply]
    change _=_
    rw [show projectedS k s h z = velocityZ k s h z+(Real.exp (-z)-1)*velocity k s h z from rfl]
    ring
  have hm : Measurable (fun z ↦ ENNReal.ofReal (d z)) := by
    unfold LocScale.baseDensity Gumbel.loss
    fun_prop
  have hi : (∫ z, H z ∂standardLaw)=0 := by
    rw [standardLaw,integral_withDensity_eq_integral_toReal_smul hm
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    have hd0 (z : ℝ) : 0≤d z := (Real.exp_pos _).le
    simp_rw [ENNReal.toReal_ofReal (hd0 _),smul_eq_mul]
    exact hd
  unfold H S at hi
  rw [integral_add (transportedH_allPowers hk h).integrable
    (projectedS_allPowers hk h).sq.integrable] at hi
  linarith

theorem majorant_mean_hessian {p : Param} (hp : p∈positiveDomain) (h : Param) :
    (∫ x, majorantHessianD p x p h ∂law p) =
      -⟪op (information p.1 p.2.2) (!₂[h.1,h.2.1,h.2.2] : V),
        (!₂[h.1,h.2.1,h.2.2] : V)⟫_ℝ := by
  have hk : 0<p.1 := hp.1
  have hs := hp.2
  let v : V := !₂[h.1,h.2.1,h.2.2]
  let z := standardize p.1 p.2.1 p.2.2
  have hm : Measurable z := measurable_standardize _ _ _
  have hL : HasLaw z standardLaw (law p) :=
    ⟨hm.aemeasurable,standardize_map_reportedLaw hk hs⟩
  have he : (∫ x, majorantHessianD p x p h ∂law p)=
      ∫ x,transportedH p.1 p.2.2 h (z x) ∂law p := by
    apply integral_congr_ae
    filter_upwards [ae_above_threshold p] with x hx
    exact truth_hessian_transport hp hx h
  rw [he]
  change (∫ x,(transportedH p.1 p.2.2 h ∘ z) x ∂law p)=_
  rw [hL.integral_comp (transportedH_allPowers (s:=p.2.2) hk h).1.aestronglyMeasurable,
    transported_information_identity hk h]
  simp_rw [projectedS_eq_score hk hs]
  have hv := standardScore_variance (s:=p.2.2) hk v
  rw [variance_eq_integral (standardScore_projection_memLp hk v).aemeasurable,
    standardScore_mean hk v] at hv
  simp only [sub_zero] at hv
  change -(∫ z, ⟪standardScore p.1 p.2.2 z,v⟫_ℝ^2 ∂standardLaw) = _
  rw [hv]

end Asymptotics.Frechet

end
