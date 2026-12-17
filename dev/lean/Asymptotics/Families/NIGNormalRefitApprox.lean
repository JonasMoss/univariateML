module

public import Asymptotics.Families.NIGNormalRefit
public import Asymptotics.Families.NIGNormalWin
import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniform approximation to the normal refit on bounded score sets

Rationalizing the variance root for simultaneous holds removes the
singularity of the scaled estimator at zero inverse root sample size.
The extended map there is precisely the best normal decision. Uniform
continuity on compact score sets also gives positive empirical variance.

## Deviations

The score and observations are standardized. The approximation is
deterministic on bounded score sets, for every compatible hold mask.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
namespace Asymptotics.NIGNormalFit
open NIGNormalDecision NIGBoundaryNormalInformation

private noncomputable def rootFit (m : Mask) (t : ℝ) (z : V) : V :=
  match m with
  | .free | .location _ => WithLp.toLp 2 ![z 0,2*z 1-t*(z 0)^2,0,0]
  | .both k =>
    let q := 1 + 2*t*z 1 + 2*k*(t*z 0) + k^2
    let u := 4*(k*z 0+z 1)/(1+2*k^2+sqrt (1+4*k^2*q))
    WithLp.toLp 2 ![k*u,u,0,0]

private theorem rootFit_cont (m : Mask) : Continuous (fun p : ℝ × V ↦ rootFit m p.1 p.2) := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  cases m <;> fin_cases i <;> dsimp <;> fun_prop (disch := intro; positivity)

private theorem rootFit_zero (m : Mask) (z : V) : rootFit m 0 z = bestNormal m z := by
  cases m with
  | free | location => simp [rootFit,bestNormal,nuisance]
  | both k =>
    have hs : sqrt (1 + 4*k^2*(1+k^2)) = 1+2*k^2 := by
      rw [show 1 + 4*k^2*(1+k^2) = (1+2*k^2)^2 by ring,sqrt_sq (by positivity)]
    have hh : 4*(k*z 0+z 1)/(1+2*k^2+(1+2*k^2)) = 2*(k*z 0+z 1)/(1+2*k^2) := by
      field_simp
      ring
    simp [rootFit,bestNormal,nuisance,hs,hh]

private theorem rootFit_eq (m : Mask) {t : ℝ} (ht : 0 < t) (z : V)
    (hv : (t * z 0) ^ 2 < 1 + 2 * t * z 1) :
    t⁻¹ • refit m (t * z 0) (1 + 2 * t * z 1) = rootFit m t z := by
  cases m with
  | free | location =>
    ext i
    fin_cases i <;> simp [refit,rootFit] <;> field_simp
    ring
  | both k =>
    let q := 1 + 2*t*z 1 + 2*k*(t*z 0) + k^2
    have hq : 0 < q := by unfold q; nlinarith only [hv,sq_nonneg (t*z 0+k)]
    have hs : 0 < 1 + 4*k^2*q := by positivity
    have he : t⁻¹ * (2*q/(1+sqrt (1+4*k^2*q))-1) =
        4*(k*z 0+z 1)/(1+2*k^2+sqrt (1+4*k^2*q)) := by
      have hh : t⁻¹ * (2*q/(1+sqrt (1+4*k^2*q))-1) =
          t⁻¹ * (2*(q-1-k^2)/(1+2*k^2+sqrt (1+4*k^2*q))) := by
        congr 1
        have hr := sq_sqrt hs.le
        have hp := sqrt_pos.mpr hs
        generalize sqrt (1+4*k^2*q) = r at *
        field_simp
        linear_combination -hr
      rw [hh]
      unfold q
      field_simp
      ring
    ext i
    fin_cases i
    · exact (mul_left_comm _ _ _).trans (congrArg (k * ·) he)
    · exact he
    · exact mul_zero _
    · exact mul_zero _

private theorem uniform_rootFit (m : Mask) (M : ℝ) {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ n : ℕ in atTop, ∀ z : V, ‖z‖ ≤ M →
      let t := (√(n:ℝ))⁻¹
      (t * z 0) ^ 2 < 1 + 2 * t * z 1 ∧ ‖rootFit m t z - bestNormal m z‖ < ε := by
  let F (p : ℝ × V) := (rootFit m p.1 p.2, 1+2*p.1*p.2 1-(p.1*p.2 0)^2)
  have hc : Continuous F := (rootFit_cont m).prodMk (by fun_prop)
  have hu := (isCompact_Icc (a := (0 : ℝ)) (b := 1)).prod (isCompact_closedBall (0 : V) M)
  obtain ⟨δ,hd,h⟩ := Metric.uniformContinuousOn_iff.mp
    (hu.uniformContinuousOn_of_continuous hc.continuousOn) _ (lt_min he one_pos)
  have ht : Tendsto (fun n : ℕ ↦ (√(n:ℝ))⁻¹) atTop (𝓝 0) :=
    (Real.tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))).inv_tendsto_atTop
  filter_upwards [ht.eventually_lt_const (lt_min hd one_pos)] with n hn z hz
  let t := (√(n:ℝ))⁻¹
  have hp : 0 ≤ t := by unfold t; positivity
  have hx : z ∈ Metric.closedBall (0 : V) M := by simpa using hz
  have hb := h (x := (t,z)) (y := (0,z))
    ⟨⟨hp,(lt_min_iff.mp hn).2.le⟩,hx⟩ ⟨⟨le_rfl,zero_le_one⟩,hx⟩
    (by simpa [Prod.dist_eq,Real.dist_eq,abs_of_nonneg hp,hd] using (lt_min_iff.mp hn).1)
  simp only [F,Prod.dist_eq,rootFit_zero,zero_mul,mul_zero,add_zero,zero_pow (by decide : 2 ≠ 0),
    sub_zero,max_lt_iff,lt_min_iff,Real.dist_eq] at hb
  exact ⟨by dsimp only [t] at *; linarith only [(abs_lt.mp hb.2.2).1],
    by rw [← dist_eq_norm]; exact hb.1.1⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem stats_score (s : IIDSample P (gaussianReal 0 1)) {n : ℕ} (hn : 0 < n) (ω : Ω) :
    let z := normalizedScore s score n ω
    let t := (√(n:ℝ))⁻¹
    stats (data s n ω) = (t*z 0, 1+2*t*z 1) := by
  have hp : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  have hs : √(n:ℝ)^2 = n := sq_sqrt hp.le
  have he (j : Fin 4) : normalizedScore s score n ω j =
      (√(n:ℝ))⁻¹ * ∑ i : Fin n, score (data s n ω i) j := by
    let pr := PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ) j
    rw [normalizedScore,PiLp.smul_apply,smul_eq_mul,
      ← Fin.sum_univ_eq_sum_range (fun i ↦ score (s.obs i ω)) n]
    exact congrArg ((√(n:ℝ))⁻¹ * ·) (map_sum pr (fun i ↦ score (data s n ω i)) _)
  simp only [stats, he, score, Matrix.cons_val_zero, Matrix.cons_val_one, PiLp.toLp_apply]
  rw [← Finset.sum_div, Finset.sum_sub_distrib,Finset.sum_const,Finset.card_fin,nsmul_eq_mul]
  congr 1 <;> field_simp <;> rw [hs]
  ring

theorem refit_approx (m : Mask) (s : IIDSample P (gaussianReal 0 1)) (M : ℝ)
    {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ n : ℕ in atTop, ∀ ω, ‖normalizedScore s score n ω‖ ≤ M →
      let y := data s n ω
      (stats y).1 ^ 2 < (stats y).2 ∧
      ‖√(n : ℝ) • refit m (stats y).1 (stats y).2 -
        bestNormal m (normalizedScore s score n ω)‖ < ε := by
  filter_upwards [uniform_rootFit m M he,eventually_gt_atTop 0] with n h hn ω hz
  obtain ⟨hv,hr⟩ := h _ hz
  simp only [stats_score s hn ω]
  refine ⟨hv,?_⟩
  have he' := rootFit_eq m (show 0 < (√(n:ℝ))⁻¹ by positivity) _ hv
  rw [inv_inv] at he'
  rwa [he']

end Asymptotics.NIGNormalFit
