module

public import Asymptotics.Families.SkellamLeakage
import all Asymptotics.Families.SkellamLeakage
public import Asymptotics.Basic.Empirical
public import Asymptotics.Families.BinomialPoissonAtoms
public import UnivariateML.Family.HeldSweepSkellam
import all UnivariateML.Family.HeldSweepSkellam
import Mathlib.Analysis.Calculus.Deriv.Slope
import Mathlib.Analysis.Convex.Deriv
import Mathlib.Probability.Distributions.Poisson.Basic

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped NNReal
open UnivariateML.Discrete3Skellam UnivariateML.HeldSweepSkellam

namespace Asymptotics.SkellamLeakage

private theorem radial_zero (k : ℕ) : radialSeries k 0 = ((k.factorial:ℝ)⁻¹) := by
  unfold radialSeries
  rw [tsum_eq_single 0]
  · simp [radialTerm]
  · intro j hj
    simp [radialTerm,zero_pow hj]

/-- Concave functions on a closed half-line lie below the right tangent
at the endpoint. This version uses a derivative in the ambient line. -/
private theorem concave_endpoint_tangent {f : ℝ→ℝ} {D : ℝ}
    (hc : ConcaveOn ℝ (Ici 0) f) (hd : HasDerivAt f D 0) {t : ℝ} (ht : 0<t) :
    f t - f 0 ≤ D*t := by
  have hs := hd.tendsto_slope.mono_left (nhdsWithin_mono _ (show Ioi (0:ℝ)⊆({0}:Set ℝ)ᶜ from fun x hx ↦ ne_of_gt hx))
  have he : ∀ᶠ u : ℝ in 𝓝[>] (0:ℝ), slope f 0 t ≤ slope f 0 u := by
    filter_upwards [self_mem_nhdsWithin (a := (0:ℝ)) (s := Ioi 0),
      mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds ht)] with u hu hut
    exact hc.antitoneOn_slope_gt (show (0:ℝ)∈Ici 0 from le_rfl)
      ⟨hu.le,hu⟩ ⟨ht.le,ht⟩ hut.le
  have h := ge_of_tendsto hs he
  change (t-0)⁻¹ • (f t-f 0) ≤ D at h
  rw [sub_zero,smul_eq_mul,← div_eq_inv_mul] at h
  exact (div_le_iff₀ ht).mp h

/-- A pointwise global envelope relative to the held-rate Poisson
boundary, using the existing radial-series strict concavity. -/
theorem held_rate_log_envelope (k : ℕ) {r t : ℝ} (hr : 0<r) (ht : 0<t) :
    log (mass (k:ℤ) (r,t))-log (mass (k:ℤ) (r,0)) ≤
      t*(-1+r/((k:ℝ)+1)) := by
  let f : ℝ→ℝ := fun v ↦ log (radialSeries k (r*v))
  have hd0 : HasDerivAt (fun v ↦ radialSeries k (r*v)) (r*radialSeries (k+1) 0) 0 := by
    simpa [Function.comp_def,mul_comm] using (radialSeries_deriv k (r*0)).comp 0
      ((hasDerivAt_id (0:ℝ)).const_mul r)
  have hd : HasDerivAt f (r/((k:ℝ)+1)) 0 := by
    have hp : radialSeries k (r*0) ≠ 0 := (radialSeries_pos k (by simp)).ne'
    convert hd0.log hp using 1
    simp only [mul_zero,radial_zero,Nat.factorial_succ,Nat.cast_mul,Nat.cast_succ]
    field_simp
  have htan := concave_endpoint_tangent (radial_log_strict k hr).concaveOn hd ht
  have he (v : ℝ) (hv : 0≤v) : log (mass (k:ℤ) (r,v)) =
      -(r+v)+(k:ℝ)*log r+f v := by
    rw [count_factor]
    simp only [Int.toNat_natCast,Int.natAbs_natCast,Int.toNat_of_nonpos (show -(k:ℤ)≤0 by omega),
      pow_zero,mul_one]
    rw [log_mul (mul_pos (exp_pos _) (pow_pos hr _)).ne' (radialSeries_pos k (mul_nonneg hr.le hv)).ne',
      log_mul (exp_pos _).ne' (pow_pos hr _).ne',log_exp,log_pow]
  rw [he t ht.le,he 0 le_rfl]
  nlinarith

/-- The sign of the sample endpoint score certifies global selection
of the held-rate boundary; no other candidate rate remains. -/
theorem held_rate_exact_of_score {n : ℕ} (x : Fin n→ℕ) {r : ℝ} (hr : 0<r)
    (hscore : (∑ i : Fin n, (-1+r/((x i:ℝ)+1)))<0) :
    ∀ t>0, likelihood (fun i ↦ (x i:ℤ)) (r,t) <
      likelihood (fun i ↦ (x i:ℤ)) (r,0) := by
  intro t ht
  have hpos (v : ℝ) (hv : 0≤v) (i : Fin n) : 0<mass (x i:ℤ) (r,v) := by
    rw [count_factor]
    simp only [Int.toNat_natCast,Int.natAbs_natCast,Int.toNat_of_nonpos (show -(x i:ℤ)≤0 by omega),
      pow_zero,mul_one]
    exact mul_pos (mul_pos (exp_pos _) (pow_pos hr _)) (radialSeries_pos _ (mul_nonneg hr.le hv))
  apply (Real.strictMonoOn_log.lt_iff_lt
    (Finset.prod_pos fun i _ ↦ hpos t ht.le i) (Finset.prod_pos fun i _ ↦ hpos 0 le_rfl i)).mp
  rw [log_prod (fun i _ ↦ (hpos t ht.le i).ne'),log_prod (fun i _ ↦ (hpos 0 le_rfl i).ne'),← sub_lt_zero,← Finset.sum_sub_distrib]
  have h := Finset.sum_le_sum (fun i (_ : i∈Finset.univ) ↦ held_rate_log_envelope (x i) hr ht)
  rw [← Finset.mul_sum] at h
  exact h.trans_lt (mul_neg_of_pos_of_neg ht hscore)

/-- Under the actual positive-rate Poisson law the held opposite-rate
endpoint score has a strictly negative population expectation. -/
theorem endpoint_score_mean (r : ℝ≥0) (hr : 0<r) :
    Integrable (fun k : ℕ ↦ -1+(r:ℝ)/(k+1)) (poissonMeasure r) ∧
      (∫ k : ℕ, -1+(r:ℝ)/(k+1) ∂poissonMeasure r) = -exp (-(r:ℝ)) := by
  let f : ℕ→ℝ := fun k ↦ (r:ℝ)/(k+1)
  have hf : Integrable f (poissonMeasure r) := by
    apply (integrable_const (r:ℝ)).mono' Measurable.of_discrete.aestronglyMeasurable
    exact ae_of_all _ fun k ↦ by
      rw [Real.norm_of_nonneg (by positivity : 0≤f k)]
      exact div_le_self (by positivity) (by linarith [Nat.cast_nonneg (α := ℝ) k])
  have hsum : (∫ k, f k ∂poissonMeasure r) = 1-exp (-(r:ℝ)) := by
    rw [integral_poissonMeasure' hf]
    simp only [smul_eq_mul]
    have he (k : ℕ) : exp (-(r:ℝ))*(r:ℝ)^k/(k.factorial:ℝ)*f k =
      poissonMass (r:ℝ) (k+1) := by
      unfold f poissonMass
      rw [pow_succ,Nat.factorial_succ,Nat.cast_mul,Nat.cast_succ]
      field_simp
    simp_rw [he]
    have hsum : HasSum (poissonMass (r:ℝ)) 1 := ProbabilityTheory.hasSum_one_poissonMeasure r
    have hs := hsum.summable
    have hh := hs.tsum_eq_zero_add
    rw [hsum.tsum_eq] at hh
    simp only [poissonMass,pow_zero,Nat.factorial_zero,Nat.cast_one,mul_one,div_one] at hh
    unfold poissonMass
    linarith
  refine ⟨(integrable_const (-1:ℝ)).add hf,?_⟩
  change (∫ k, -1+f k ∂poissonMeasure r) = _
  rw [integral_add (integrable_const _) hf,integral_const,probReal_univ,one_smul,hsum]
  ring

/-- At positive-rate Poisson truth and with that rate held, every
strictly positive opposite rate is eventually worse almost surely. -/
theorem held_rate_face_exact {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (r : ℝ≥0) (hr : 0<r) (s : IIDSample P (poissonMeasure r)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ t>0,
      likelihood (fun i : Fin n ↦ (s.obs i ω:ℤ)) ((r:ℝ),t) <
      likelihood (fun i : Fin n ↦ (s.obs i ω:ℤ)) ((r:ℝ),0) := by
  obtain ⟨hint,hmean⟩ := endpoint_score_mean r hr
  have hs := s.empiricalMean_tendsto_ae (f := fun k : ℕ ↦ -1+(r:ℝ)/(k+1))
    Measurable.of_discrete hint
  rw [hmean] at hs
  filter_upwards [hs] with ω hω
  filter_upwards [hω.eventually (Iio_mem_nhds (neg_lt_zero.mpr (exp_pos (-(r:ℝ))))),
    eventually_gt_atTop (0:ℕ)] with n hn hn'
  have hneg : (∑ i : Fin n, (-1+(r:ℝ)/((s.obs i ω:ℝ)+1)))<0 := by
    change empiricalMean s (fun k : ℕ ↦ -1+(r:ℝ)/(k+1)) n ω <0 at hn
    unfold empiricalMean at hn
    rw [smul_eq_mul,← div_eq_inv_mul,← Fin.sum_univ_eq_sum_range] at hn
    exact (div_lt_iff₀ (Nat.cast_pos.mpr hn')).mp hn |>.trans_eq (zero_mul _)
  exact held_rate_exact_of_score (fun i ↦ s.obs i ω) (by exact_mod_cast hr) hneg

theorem reflected_held_rate_face_exact {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (r : ℝ≥0) (hr : 0<r) (s : IIDSample P (poissonMeasure r)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ t>0,
      likelihood (fun i : Fin n ↦ -(s.obs i ω:ℤ)) (t,(r:ℝ)) <
      likelihood (fun i : Fin n ↦ -(s.obs i ω:ℤ)) (0,(r:ℝ)) := by
  filter_upwards [held_rate_face_exact r hr s] with ω hw
  filter_upwards [hw] with n hn
  intro t ht
  have h1 := likelihood_reflection (fun i : Fin n ↦ (s.obs i ω:ℤ)) ((r:ℝ),t)
  have h0 := likelihood_reflection (fun i : Fin n ↦ (s.obs i ω:ℤ)) ((r:ℝ),0)
  change likelihood (fun i : Fin n ↦ -(s.obs i ω:ℤ)) (t,(r:ℝ)) = _ at h1
  change likelihood (fun i : Fin n ↦ -(s.obs i ω:ℤ)) (0,(r:ℝ)) = _ at h0
  rw [h1,h0]
  exact hn t ht

/-- The normalized difference law at the two faces is exactly the
positive or reflected Poisson observation law. -/
theorem held_rate_face_law (r : ℝ≥0) :
    law r 0 = (poissonMeasure r).map (fun k : ℕ ↦ (k:ℤ)) ∧
      law 0 r = (poissonMeasure r).map (fun k : ℕ ↦ -(k:ℤ)) := by
  unfold law
  rw [Lattice.poisson_zero_atom,Measure.prod_dirac,Measure.dirac_prod]
  constructor
  · rw [Measure.map_map (by fun_prop) (by fun_prop)]
    congr 1
  · rw [Measure.map_map (by fun_prop) (by fun_prop)]
    congr 1
    funext k
    simp

end Asymptotics.SkellamLeakage
end
