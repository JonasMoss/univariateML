module
public import UnivariateML.Family.Poilog
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.Calculus.LocalExtr.Basic
import Mathlib.Analysis.Normed.Module.FiniteDimension
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.FunProp
import Mathlib.Tactic.GCongr

set_option linter.style.header false

@[expose] public section
open Set MeasureTheory ProbabilityTheory Filter Topology Real
open scoped NNReal ENNReal

/-! # Uniqueness for held log standard deviation

Differentiating the conditional mass gives the score as observed count
minus posterior intensity mean. An increase in location strictly raises
that posterior mean by a Gaussian likelihood-ratio comparison.

## Deviations

The strict score argument concerns only the single free location.
-/

namespace UnivariateML.Poilog
open MixedPoisson

private theorem step (w : ℝ) (k : ℕ) :
    ((k:ℝ)+1) * pmf w (k+1) = w * pmf w k := by
  unfold pmf
  rw [pow_succ,Nat.factorial_succ,Nat.cast_mul,Nat.cast_succ]
  field_simp

private theorem deriv_pmf (s z μ : ℝ) (k : ℕ) :
    HasDerivAt (fun u ↦ pmf (rate (u,s) z) k)
      ((k:ℝ)*pmf (rate (μ,s) z) k - (k+1:ℝ)*pmf (rate (μ,s) z) (k+1)) μ := by
  let r (u : ℝ) := rate (u,s) z
  have h : HasDerivAt r (r μ) μ := by
    simpa [r,rate] using (((hasDerivAt_id' μ).add_const (s*z)).exp)
  rw [step]
  have he : ∀ u, pmf (r u) k =
      Real.exp (-(r u) + k*(u+s*z))/(k.factorial:ℝ) := by
    intro u
    rw [Real.exp_add, Real.exp_nat_mul]
    rfl
  change HasDerivAt (fun u ↦ pmf (r u) k)
    ((k:ℝ)*pmf (r μ) k - r μ*pmf (r μ) k) μ
  simp_rw [he]
  convert ((h.neg.add (((hasDerivAt_id' μ).add_const (s*z)).const_mul (k:ℝ))).exp.div_const
    (k.factorial:ℝ)) using 1
  simp only [Pi.add_apply,Pi.neg_apply]
  ring

theorem deriv_mass (s μ : ℝ) (k : ℕ) :
    HasDerivAt (fun u ↦ mass (u,s) k)
      ((k:ℝ)*mass (μ,s) k - (k+1:ℝ)*mass (μ,s) (k+1)) μ := by
  let F (u z : ℝ) := pmf (rate (u,s) z) k
  let dF (u z : ℝ) := k*pmf (rate (u,s) z) k - (k+1:ℝ)*pmf (rate (u,s) z) (k+1)
  have hi (u : ℝ) (j : ℕ) :=
    MixedPoisson.integrable_pmf (measurable_rate (u,s)) (rate_pos _) j
  have hb (z u : ℝ) : ‖dF u z‖ ≤ (k:ℝ)+(k+1:ℝ) := by
    have h := Real.exp_pos (u+s*z)
    change 0 < rate (u,s) z at h
    unfold dF
    rw [Real.norm_eq_abs,abs_le]
    constructor <;> nlinarith [pmf_pos h k,pmf_pos h (k+1),
      pmf_le_one h.le k,pmf_le_one h.le (k+1)]
  have hd : Integrable (dF μ) (gaussianReal 0 1) :=
    ((hi μ k).const_mul _).sub ((hi μ (k+1)).const_mul _)
  have h := hasDerivAt_integral_of_dominated_loc_of_deriv_le
    (F := F) (F' := dF) (x₀ := μ) (bound := fun _ ↦ (k:ℝ)+(k+1:ℝ)) univ_mem
    (Eventually.of_forall fun u ↦ (hi u k).aestronglyMeasurable) (hi μ k)
    hd.aestronglyMeasurable (ae_of_all _ fun z u _ ↦ hb z u)
    (integrable_const _) (ae_of_all _ fun z u _ ↦ deriv_pmf s z u k)
  have he := h.2
  unfold dF at he
  rw [integral_sub ((hi μ k).const_mul _) ((hi μ (k+1)).const_mul _),
    integral_const_mul,integral_const_mul] at he
  exact he

noncomputable def posteriorMean (μ s : ℝ) (k : ℕ) :=
  ((k:ℝ)+1)*mass (μ,s) (k+1) / mass (μ,s) k

theorem deriv_logMass (s μ : ℝ) (k : ℕ) : HasDerivAt
    (fun u ↦ Real.log (mass (u,s) k)) ((k:ℝ)-posteriorMean μ s k) μ := by
  have h := (deriv_mass s μ k).log (mass_pos _ _).ne'
  rw [sub_div,mul_div_cancel_right₀ _ (mass_pos _ _).ne'] at h
  exact h

private noncomputable def density (d μ s : ℝ) (k : ℕ) (z : ℝ) :=
  gaussianPDFReal 0 1 (z-d) * pmf (rate (μ,s) z) k

private theorem integral_density (d μ s : ℝ) (k : ℕ) :
    ∫ z, density d μ s k z = mass (μ+s*d,s) k := by
  rw [← integral_add_right_eq_self _ d]
  unfold density mass MixedPoisson.mass
  rw [integral_gaussianReal_eq_integral_smul one_ne_zero]
  apply integral_congr_ae
  apply ae_of_all
  intro z
  simp only [add_sub_cancel_right,smul_eq_mul,rate]
  rw [show μ + s*(z+d) = μ+s*d+s*z by ring]

private theorem density_integrable (d μ s : ℝ) (k : ℕ) :
    Integrable (density d μ s k) := by
  by_contra h
  have h0 := integral_density d μ s k
  rw [integral_undef h] at h0
  exact (mass_pos _ _).ne h0

private noncomputable def residual (d μ s : ℝ) (k : ℕ) (z : ℝ) :=
  (k+1:ℝ)*density d μ s (k+1) z - posteriorMean μ s k*density d μ s k z

private theorem residual_factor (d μ s : ℝ) (k : ℕ) (z : ℝ) :
    residual d μ s k z = density d μ s k z * (rate (μ,s) z - posteriorMean μ s k) := by
  unfold residual density
  rw [← mul_assoc,mul_comm (k+1:ℝ),mul_assoc,step]
  ring

private theorem residual_int (d μ s : ℝ) (k : ℕ) : Integrable (residual d μ s k) :=
  ((density_integrable d μ s (k+1)).const_mul _).sub ((density_integrable d μ s k).const_mul _)

private theorem residual_integral (d μ s : ℝ) (k : ℕ) :
    ∫ z, residual d μ s k z = ((k:ℝ)+1)*mass (μ+s*d,s) (k+1) -
      posteriorMean μ s k * mass (μ+s*d,s) k := by
  unfold residual
  rw [integral_sub ((density_integrable d μ s _).const_mul _)
    ((density_integrable d μ s _).const_mul _),integral_const_mul,integral_const_mul,
    integral_density,integral_density]

private theorem density_shift (d μ s : ℝ) (k : ℕ) (z : ℝ) :
    density d μ s k z = Real.exp (d*z - d^2/2) * density 0 μ s k z := by
  unfold density gaussianPDFReal
  simp only [NNReal.coe_one, mul_one,sub_zero]
  rw [show -(z-d)^2/2 = d*z - d^2/2 + -z^2/2 by ring, Real.exp_add]
  ring

theorem posteriorMean_strict {s : ℝ} (hs : 0 ≤ s) (k : ℕ) :
    StrictMono (fun μ ↦ posteriorMean μ s k) := by
  intro μ ν hμ
  rcases hs.eq_or_lt with he|hs
  · subst s
    have h (u : ℝ) : posteriorMean u 0 k = Real.exp u := by
      rw [posteriorMean,mass_zero_scale,mass_zero_scale,step,
        mul_div_cancel_right₀ _ (pmf_pos (Real.exp_pos _) _).ne']
    simp only [h]
    exact Real.exp_lt_exp.mpr hμ
  let d := (ν-μ)/s
  have hd : 0 < d := div_pos (sub_pos.mpr hμ) hs
  have hν : μ + s*d = ν := by unfold d; field_simp; ring
  let t := (Real.log (posteriorMean μ s k) - μ)/s
  have ht : rate (μ,s) t = posteriorMean μ s k := by
    have hb : 0 < posteriorMean μ s k :=
      div_pos (mul_pos (by positivity) (mass_pos _ _)) (mass_pos _ _)
    dsimp [rate,t]
    rw [mul_div_cancel₀ _ hs.ne', add_sub_cancel, Real.exp_log hb]
  let R (x : ℝ) := Real.exp (d*x - d^2/2)
  have hr : StrictMono R :=
    fun _ _ h ↦ Real.exp_lt_exp.mpr (sub_lt_sub_right (mul_lt_mul_of_pos_left h hd) _)
  have hw : StrictMono (rate (μ,s)) :=
    fun _ _ h ↦ Real.exp_lt_exp.mpr (add_lt_add_right (mul_lt_mul_of_pos_left h hs) _)
  let F (z : ℝ) := residual d μ s k z - R t * residual 0 μ s k z
  have hF (z : ℝ) : F z = density 0 μ s k z *
      ((R z - R t) * (rate (μ,s) z - rate (μ,s) t)) := by
    unfold F
    rw [residual_factor,residual_factor,density_shift d,ht]
    dsimp [R]
    ring
  have hpos (z : ℝ) (hne : z ≠ t) : 0 < F z := by
    rw [hF]
    apply mul_pos (mul_pos (gaussianPDFReal_pos _ _ _ one_ne_zero)
      (pmf_pos (Real.exp_pos _) _))
    rcases hne.lt_or_gt with h|h
    · exact mul_pos_of_neg_of_neg (sub_neg.mpr (hr h)) (sub_neg.mpr (hw h))
    · exact mul_pos (sub_pos.mpr (hr h)) (sub_pos.mpr (hw h))
  have hnonneg : 0 ≤ F := by
    intro z
    rcases eq_or_ne z t with h|h
    · simp [h,hF]
    · exact (hpos z h).le
  have hcont : Continuous F := by
    unfold F residual density gaussianPDFReal pmf rate
    fun_prop
  have hp := integral_pos_of_integrable_nonneg_ne_zero hcont
    ((residual_int d μ s k).sub ((residual_int 0 μ s k).const_mul _)) hnonneg
    (hpos (t+1) (by linarith)).ne'
  unfold F at hp
  rw [integral_sub (residual_int d μ s k) ((residual_int 0 μ s k).const_mul _),
    integral_const_mul,residual_integral,residual_integral,hν,mul_zero,add_zero] at hp
  have he : posteriorMean μ s k * mass (μ,s) k = ((k:ℝ)+1)*mass (μ,s) (k+1) :=
    div_mul_cancel₀ _ (mass_pos _ _).ne'
  rw [he,sub_self,mul_zero,sub_zero] at hp
  exact (lt_div_iff₀ (mass_pos _ _)).mpr (sub_pos.mp hp)

/-- For a positive sample the global location estimate exists and is
unique at every held scale, including the Poisson member. -/
theorem existsUnique_location {x : ℕ → ℕ} {n : ℕ} {i : ℕ} (hi : i < n) (hx : 0 < x i)
    {s : ℝ} (hs : 0 ≤ s) :
    ∃! u, IsMaxOn (fun μ ↦ logLikelihood x n (μ,s)) univ u := by
  let D : Set Parameter := {p | p.2 = s}
  obtain ⟨⟨u,b⟩,hub,hmax⟩ := exists_mle hi hx (D := D)
    (isClosed_eq continuous_snd continuous_const) ⟨(0,s),rfl⟩
  change b = s at hub
  subst b
  let F (μ : ℝ) := logLikelihood x n (μ,s)
  have hu : IsMaxOn F univ u := fun v _ ↦ hmax (show (v,s) ∈ D from rfl)
  let score (μ : ℝ) := ∑ j ∈ Finset.range n, ((x j:ℝ)-posteriorMean μ s (x j))
  have hanti : StrictAnti score := by
    intro a b hab
    apply Finset.sum_lt_sum_of_nonempty (Finset.nonempty_range_iff.mpr (by omega))
    intro j _
    exact sub_lt_sub_left (posteriorMean_strict hs (x j) hab) _
  have hd (μ : ℝ) : HasDerivAt F (score μ) μ := by
    exact HasDerivAt.fun_sum (u := Finset.range n)
      (A := fun i μ ↦ Real.log (mass (μ,s) (x i))) fun i _ ↦ deriv_logMass _ _ _
  refine ⟨u,hu,?_⟩
  intro v hv
  exact hanti.injective (((hv.isLocalMax univ_mem).hasDerivAt_eq_zero (hd v)).trans
    ((hu.isLocalMax univ_mem).hasDerivAt_eq_zero (hd u)).symm)
end UnivariateML.Poilog
end
