module

public import Asymptotics.LocScale.Model
import Mathlib.Analysis.Calculus.Taylor
import Mathlib.Analysis.Calculus.ContDiff.Deriv
import Mathlib.Tactic.FinCases

set_option linter.style.header false

/-! # The directional Taylor limit for a smooth base density -/

public section

open Set Filter Topology MeasureTheory RealInnerProductSpace

namespace Asymptotics.LocScale

local notation "V" => EuclideanSpace ℝ (Fin 2)

/-- Negative directional curvature in inverse-scale coordinates. -/
@[expose] noncomputable def sourceCurvature (g : ℝ → ℝ) (q v : V) (x : ℝ) : ℝ :=
  (v 0 / q 0) ^ 2 + deriv (deriv g) (q 0 * x - q 1) * (v 0 * x - v 1) ^ 2

private theorem convex_sourceDomain : Convex ℝ sourceDomain := by
  intro p hp q hq a b ha hb hab
  change 0 < a * p 0 + b * q 0
  have hp' : 0 < p 0 := hp
  have hq' : 0 < q 0 := hq
  rcases ha.eq_or_lt with h | h
  · rw [← h, zero_mul, zero_add]
    exact mul_pos (by linarith) hq'
  · positivity

/-- Pointwise convergence of the scaled likelihood remainder
along each fixed root-sample-size direction. -/
theorem rootN_remainder_tendsto {g : ℝ → ℝ} (hg : ContDiff ℝ 2 g)
    {q : V} (hq : q ∈ sourceDomain) (v : V) (x : ℝ) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) * likelihoodRemainder (sourceLogDensity g)
      (sourceScore g q) q ((Real.sqrt (n : ℝ))⁻¹ • v) x)
      atTop (𝓝 (sourceCurvature g q v x / 2)) := by
  let a (t : ℝ) := q 0 + t * v 0
  let b (t : ℝ) := q 0 * x - q 1 + t * (v 0 * x - v 1)
  let F (t : ℝ) := -Real.log (a t) + g (b t)
  let s := {t | 0 < a t}
  have hs : IsOpen s := isOpen_lt continuous_const (by unfold a; fun_prop)
  have h0 : (0 : ℝ) ∈ s := by simpa [s, a] using (show 0 < q 0 from hq)
  have hcs : Convex ℝ s := by
    intro z hz w hw u l hu hl hul
    have h := convex_sourceDomain
      (show q + z • v ∈ sourceDomain from hz) (show q + w • v ∈ sourceDomain from hw) hu hl hul
    change q + (u * z + l * w) • v ∈ sourceDomain
    convert h using 1
    linear_combination (norm := module) -hul • q
  have hF (t : ℝ) : F t = -sourceLogDensity g x (q + t • v) := by
    simp only [F, a, b, sourceLogDensity, PiLp.add_apply, PiLp.smul_apply, smul_eq_mul,
      neg_sub]
    rw [sub_eq_add_neg, add_comm]
    congr 2
    ring
  have ha (t : ℝ) : HasDerivAt a (v 0) t :=
    by simpa [a] using ((hasDerivAt_id t).mul_const (v 0)).const_add (q 0)
  have hb (t : ℝ) : HasDerivAt b (v 0 * x - v 1) t :=
    by simpa [b] using ((hasDerivAt_id t).mul_const (v 0 * x - v 1)).const_add (q 0 * x - q 1)
  have hdiff : ContDiffOn ℝ 2 F s := by
    have hA : ContDiff ℝ 2 a := by unfold a; fun_prop
    have hB : ContDiff ℝ 2 b := by unfold b; fun_prop
    exact (hA.contDiffOn.log (fun t ht ↦ (show 0 < a t from ht).ne')).neg.add
      (hg.comp hB).contDiffOn
  have hd (t : ℝ) (ht : t ∈ s) :
      deriv F t = -(v 0 / a t) + deriv g (b t) * (v 0 * x - v 1) := by
    have hp : 0 < a t := ht
    have hf : HasDerivAt F _ t :=
      (((ha t).log hp.ne').neg).add
        (((hg.differentiable (by norm_num) (b t)).hasDerivAt).comp t (hb t))
    exact hf.deriv
  have hd0 : deriv F 0 = -⟪sourceScore g q x, v⟫ := by
    rw [hd 0 h0]
    simp [a, b, sourceScore, PiLp.inner_apply, Fin.sum_univ_two, RCLike.inner_apply, div_eq_mul_inv]
    ring
  have hdd0 : iteratedDeriv 2 F 0 = sourceCurvature g q v x := by
    rw [show (2 : ℕ) = 1 + 1 from rfl, iteratedDeriv_succ, iteratedDeriv_one]
    have hnear : (fun t ↦ -(v 0 / a t) + deriv g (b t) * (v 0 * x - v 1)) =ᶠ[𝓝 0] deriv F :=
      Filter.Eventually.mono (hs.mem_nhds h0) (fun t ht ↦ (hd t ht).symm)
    have hn : a 0 ≠ 0 := (show 0 < a 0 from h0).ne'
    have h := (((ha 0).inv hn).const_mul (v 0)).neg.add
      (((hg.differentiable_deriv_two (b 0)).hasDerivAt.comp 0 (hb 0)).mul_const
        (v 0 * x - v 1))
    have he : HasDerivAt (fun t ↦ -(v 0 / a t) + deriv g (b t) * (v 0 * x - v 1))
        (-(v 0 * (-v 0 / a 0 ^ 2)) +
          deriv (deriv g) (b 0) * (v 0 * x - v 1) * (v 0 * x - v 1)) 0 := by
      convert h using 1
      funext t
      rfl
    rw [← hnear.deriv_eq, he.deriv]
    simp [sourceCurvature, a, b, div_eq_mul_inv]
    ring
  have htaylor (t : ℝ) : taylorWithinEval F 2 s 0 t =
      F 0 - t * ⟪sourceScore g q x, v⟫ + t ^ 2 / 2 * sourceCurvature g q v x := by
    rw [taylorWithinEval_succ F 1 s 0 t, taylorWithinEval_succ F 0 s 0 t, taylor_within_zero_eval]
    norm_num only [Nat.cast_zero, Nat.cast_one, Nat.factorial_zero, Nat.factorial_one, zero_add,
      mul_one, pow_one, inv_one, one_mul, sub_zero, smul_eq_mul, iteratedDerivWithin_one]
    rw [derivWithin_of_isOpen hs h0, hd0, iteratedDerivWithin_eq_iteratedDeriv hs.uniqueDiffOn
      (hdiff.contDiffAt (hs.mem_nhds h0)) h0, hdd0]
    ring
  have hT := _root_.taylor_tendsto hcs h0 hdiff
  simp_rw [htaylor] at hT
  have hroot : Tendsto (fun n : ℕ ↦ (Real.sqrt (n : ℝ))⁻¹) atTop (𝓝 0) :=
    tendsto_inv_atTop_zero.comp (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  have hcomp := hT.comp (tendsto_nhdsWithin_iff.mpr ⟨hroot, hroot.eventually (hs.mem_nhds h0)⟩)
  have hlim := hcomp.add_const (sourceCurvature g q v x / 2)
  simp only [zero_add] at hlim
  refine hlim.congr' ?_
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  have hsq : ((Real.sqrt (n : ℝ))⁻¹) ^ 2 = (n : ℝ)⁻¹ := by
    rw [inv_pow, Real.sq_sqrt (Nat.cast_nonneg _)]
  simp only [Function.comp_apply, sub_zero, smul_eq_mul, hsq, inv_inv, hF,
    likelihoodRemainder, zero_smul, add_zero, real_inner_smul_right]
  field_simp [show (n : ℝ) ≠ 0 by exact_mod_cast hn.ne']
  ring

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

/-- Construct the remainder moments from a smooth base loss, an envelope,
and the expected curvature identity. -/
theorem remainderMoments_of_curvature {g : ℝ → ℝ} (hg : ContDiff ℝ 2 g)
    {p : V} (hp : p ∈ domain) [IsProbabilityMeasure (law g p)] {B : V → ℝ → ℝ}
    (hB : ∀ v, MemLp (B v) 2 (law g p))
    (hbound : ∀ (v : V), ∀ᶠ n : ℕ in atTop, ∀ᵐ x ∂law g p,
      ‖(n : ℝ) * likelihoodRemainder (sourceLogDensity g) (sourceScore g (toSource p))
        (toSource p) ((Real.sqrt (n : ℝ))⁻¹ • v) x‖ ≤ B v x)
    (hcurvature : ∀ v, (∫ x, sourceCurvature g (toSource p) v x ∂law g p) =
      ⟪op (sourceInformation g p) v, v⟫)
    (hint : ∀ (v : V) (n : ℕ), MemLp
      (likelihoodRemainder (sourceLogDensity g) (sourceScore g (toSource p)) (toSource p)
        ((Real.sqrt (n : ℝ))⁻¹ • v)) 2 (law g p)) :
    RemainderMoments g p := by
  refine RemainderMoments.of_envelope hB (fun v n ↦ ?_) hbound
    (fun v ↦ ae_of_all _ (rootN_remainder_tendsto hg (toSource_mapsTo hp) v))
    (fun v ↦ ?_) hint
  · apply Continuous.measurable
    let q := toSource p
    have hl (u : V) : Continuous (fun x ↦ sourceLogDensity g x u) := by
      unfold sourceLogDensity
      exact continuous_const.sub (hg.continuous.comp (by fun_prop))
    have hD (u : V) : Continuous (fun x : ℝ ↦ deriv g (u 0 * x - u 1)) :=
      (hg.continuous_deriv (by norm_num)).comp (by fun_prop)
    have hS : Continuous (sourceScore g q) := by
      apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
      apply continuous_pi
      intro i
      fin_cases i
      · exact continuous_const.sub (continuous_id.mul (hD q))
      · exact hD q
    exact ((hl q).sub (hl (q + (Real.sqrt (n : ℝ))⁻¹ • v))).add (hS.inner continuous_const)
  · rw [integral_div, hcurvature]

end Asymptotics.LocScale

end
