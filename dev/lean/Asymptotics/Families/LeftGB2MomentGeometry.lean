module
public import Asymptotics.Families.GB2LogLaw
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics
set_option linter.style.header false
@[expose] public section
open Real Filter Topology Set
namespace Asymptotics.LeftGB2MomentGeometry

/-- Leading standardized skewness and excess-kurtosis coordinates in
the inverse-beta-shape approximation. These are not asserted to be
the exact cumulants of a finite GB2 law. -/
noncomputable def skew (u v : ℝ) := (v-u)/sqrt (u+v)
noncomputable def excess (u v : ℝ) := (u+v)/2+3*skew u v^2/2

theorem excess_lower {u v : ℝ} (hu : 0<u) (hv : 0<v) :
    2*skew u v^2<excess u v := by
  have hS : 0<u+v := by positivity
  have hsq : (v-u)^2<(u+v)^2 := by nlinarith [mul_pos hu hv]
  have h : skew u v^2<u+v := by
    unfold skew
    rw [div_pow,sq_sqrt hS.le]
    exact (div_lt_iff₀ hS).mpr (by nlinarith)
  unfold excess
  linarith

/-- Exact inverse of the leading chart on its feasible open region. -/
theorem inverse_exists {s k : ℝ} (hk : 2*s^2<k) :
    ∃ u>0, ∃ v>0, skew u v=s ∧ excess u v=k := by
  let S := 2*k-3*s^2
  have hS : s^2<S := by dsimp [S]; linarith
  have hS0 : 0<S := (sq_nonneg s).trans_lt hS
  let D := s*sqrt S
  have hD2 : D^2<S^2 := by
    unfold D
    rw [mul_pow,sq_sqrt hS0.le]
    nlinarith [mul_lt_mul_of_pos_right hS hS0]
  have hD : |D|<S := by
    by_contra! hh
    have := pow_le_pow_left₀ hS0.le hh 2
    rw [sq_abs] at this
    linarith
  let u := (S-D)/2
  let v := (S+D)/2
  have hu : 0<u := by dsimp [u]; linarith [(abs_lt.mp hD).2]
  have hv : 0<v := by dsimp [v]; linarith [(abs_lt.mp hD).1]
  have hsum : u+v=S := by dsimp [u,v]; ring
  have hdiff : v-u=D := by dsimp [u,v]; ring
  have hsk : skew u v=s := by
    unfold skew
    rw [hsum,hdiff]
    exact mul_div_cancel_right₀ s (sqrt_pos.mpr hS0).ne'
  refine ⟨u,hu,v,hv,hsk,?_⟩
  unfold excess
  rw [hsum,hsk]
  dsimp [S]
  ring

/-- Every point of the candidate halfspace is a scaled limit in the
leading moment chart, including the pure skew axis. The two cumulant
directions need not vanish at the same rate. -/
theorem tangent_recovery (s k : ℝ) (hk : 0≤k) :
    ∃ u v : ℕ→ℝ, (∀ n,0<u n ∧ 0<v n) ∧
      Tendsto (fun n : ℕ ↦ ((n:ℝ)+1)*skew (u n) (v n)) atTop (𝓝 s) ∧
      Tendsto (fun n : ℕ ↦ ((n:ℝ)+1)*excess (u n) (v n)) atTop (𝓝 k) ∧
      Tendsto u atTop (𝓝 0) ∧ Tendsto v atTop (𝓝 0) := by
  let N (n : ℕ) : ℝ := n+1
  have hN (n : ℕ) : 0<N n := by dsimp [N]; positivity
  let sN (n : ℕ) := s/N n
  let kN (n : ℕ) := k/N n+(2*s^2+1)/(N n)^2
  have hfeas (n : ℕ) : 2*(sN n)^2<kN n := by
    unfold sN kN
    rw [div_pow]
    have h := div_pos (show 0<(1:ℝ) by norm_num) (sq_pos_of_pos (hN n))
    rw [add_div]
    nlinarith only [div_nonneg hk (hN n).le,h,show 2*s^2/(N n)^2=2*(s^2/(N n)^2) by ring]
  choose u hu v hv hsk hex using fun n ↦ inverse_exists (hfeas n)
  have htN : Tendsto N atTop atTop := by
    exact tendsto_atTop_add_const_right _ 1 tendsto_natCast_atTop_atTop
  have h0 := tendsto_inv_atTop_zero.comp htN
  have hk0 : Tendsto kN atTop (𝓝 0) := by
    simpa [kN,div_eq_mul_inv,inv_pow] using (h0.const_mul k).add ((h0.pow 2).const_mul (2*s^2+1))
  have hsum (n : ℕ) : u n+v n≤2*kN n := by
    rw [← hex n,excess]
    nlinarith [sq_nonneg (skew (u n) (v n))]
  refine ⟨u,v,fun n ↦ ⟨hu n,hv n⟩,?_,?_,?_,?_⟩
  · simp_rw [hsk,sN]
    refine tendsto_const_nhds.congr (fun n ↦ ?_)
    change s=N n*(s/N n)
    field_simp [(hN n).ne']
  · simp_rw [hex,kN]
    have H := (h0.const_mul (2*s^2+1)).const_add k
    refine (show Tendsto (fun n : ℕ ↦ k+(2*s^2+1)*(N n)⁻¹) atTop (𝓝 k) from by simpa using H).congr (fun n ↦ ?_)
    change k+(2*s^2+1)*(N n)⁻¹=N n*(k/N n+(2*s^2+1)/(N n)^2)
    field_simp [(hN n).ne']
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (show Tendsto (fun n ↦ 2*kN n) atTop (𝓝 0) by simpa using hk0.const_mul 2)
    · exact Eventually.of_forall (fun n ↦ (hu n).le)
    · exact Eventually.of_forall (fun n ↦ by linarith [hsum n,hv n])
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (show Tendsto (fun n ↦ 2*kN n) atTop (𝓝 0) by simpa using hk0.const_mul 2)
    · exact Eventually.of_forall (fun n ↦ (hv n).le)
    · exact Eventually.of_forall (fun n ↦ by linarith [hsum n,hu n])

#print axioms tangent_recovery
end Asymptotics.LeftGB2MomentGeometry
