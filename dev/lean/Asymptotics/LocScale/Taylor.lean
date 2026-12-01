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

/-- A second derivative bound along a segment controls the scalar Taylor error. -/
theorem abs_taylor_error_le {f : ℝ → ℝ} {a b C : ℝ}
    (hf : ContDiffOn ℝ 2 f (uIcc a b))
    (ha : DifferentiableAt ℝ f a)
    (hbound : ∀ z ∈ uIoo a b, |deriv (deriv f) z| ≤ C) :
    |f b - f a - deriv f a * (b - a)| ≤ C * (b - a) ^ 2 / 2 := by
  by_cases h : a = b
  · subst b
    simp
  obtain ⟨z, hz, he⟩ := taylor_mean_remainder_lagrange_iteratedDeriv (n := 1) h hf
  rw [taylorWithinEval_succ, taylor_within_zero_eval] at he
  rw [iteratedDerivWithin_one, ha.derivWithin (uniqueDiffOn_uIcc h a left_mem_uIcc)] at he
  norm_num [iteratedDeriv_succ, iteratedDeriv_one, smul_eq_mul] at he
  rw [show f b - f a - deriv f a * (b - a) =
      deriv (deriv f) z * (b - a) ^ 2 / 2 by linarith only [he]]
  rw [abs_div, abs_mul, abs_of_nonneg (sq_nonneg (b - a)), abs_of_pos (by norm_num : (0 : ℝ) < 2)]
  gcongr
  exact hbound z hz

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

private noncomputable def logRemainder (q v : V) (t : ℝ) : ℝ :=
  Real.log (q 0) - Real.log (q 0 + t * v 0) + t * (q 0)⁻¹ * v 0

private theorem remainder_split (g : ℝ → ℝ) (q v : V) (t x : ℝ) :
    likelihoodRemainder (sourceLogDensity g) (sourceScore g q) q (t • v) x =
      logRemainder q v t +
        (g (q 0 * x - q 1 + t * (v 0 * x - v 1)) - g (q 0 * x - q 1) -
          deriv g (q 0 * x - q 1) * (t * (v 0 * x - v 1))) := by
  simp [logRemainder, likelihoodRemainder, sourceLogDensity, sourceScore, PiLp.inner_apply,
    Fin.sum_univ_two, RCLike.inner_apply, add_mul]
  ring_nf

private theorem abs_logRemainder_le {q : V} (hq : 0 < q 0) (t : ℝ) (v : V)
    (ht : |t * v 0| ≤ q 0 / 2) :
    |logRemainder q v t| ≤ (q 0 / 2)⁻¹ ^ 2 * (t * v 0) ^ 2 / 2 := by
  have ha : q 0 / 2 ≤ q 0 + t * v 0 := by linarith [(abs_le.mp ht).1]
  have hseg : uIcc (q 0) (q 0 + t * v 0) ⊆ Ioi (0 : ℝ) := by
    intro z hz
    exact (half_pos hq).trans_le ((le_min (by linarith) ha).trans hz.1)
  have hdiff : ContDiffOn ℝ 2 Real.log (uIcc (q 0) (q 0 + t * v 0)) :=
    (contDiffOn_id.log (fun z hz ↦ (show 0 < z from hseg hz).ne'))
  have hb := abs_taylor_error_le hdiff (Real.differentiableAt_log hq.ne') (C := (q 0 / 2)⁻¹ ^ 2)
    (fun z hz ↦ by
      have hz' : q 0 / 2 ≤ z := (le_min (by linarith) ha).trans (le_of_lt hz.1)
      simp only [Real.deriv_log', deriv_inv, abs_neg, inv_pow, abs_inv,
        abs_of_nonneg (sq_nonneg z)]
      exact inv_anti₀ (pow_pos (half_pos hq) 2) (pow_le_pow_left₀ (half_pos hq).le hz' 2))
  rw [Real.deriv_log, add_sub_cancel_left] at hb
  calc
    |logRemainder q v t| =
        |-(Real.log (q 0 + t * v 0) - Real.log (q 0) - (q 0)⁻¹ * (t * v 0))| := by
      congr 1
      unfold logRemainder
      ring
    _ ≤ _ := by rwa [abs_neg]

/-- A bounded second derivative and a fourth observation moment suffice for
the remainder estimates, once the expected curvature is identified. -/
theorem remainderMoments_of_bounded_second_deriv {g : ℝ → ℝ} (hg : ContDiff ℝ 2 g)
    {p : V} (hp : p ∈ domain) [IsProbabilityMeasure (law g p)] {C : ℝ}
    (hC : ∀ z, |deriv (deriv g) z| ≤ C)
    (hm : ∀ a b : ℝ, MemLp (fun x : ℝ ↦ (a * x - b) ^ 2) 2 (law g p))
    (hcurvature : ∀ v, (∫ x, sourceCurvature g (toSource p) v x ∂law g p) =
      ⟪op (sourceInformation g p) v, v⟫) :
    RemainderMoments g p := by
  let q := toSource p
  have hq : 0 < q 0 := toSource_mapsTo hp
  have hgerr (a d : ℝ) :
      |g (a + d) - g a - deriv g a * d| ≤ C * d ^ 2 / 2 := by
    simpa only [add_sub_cancel_left] using abs_taylor_error_le (a := a) (b := a + d)
      hg.contDiffOn (hg.differentiable (by norm_num) a) (fun z _ ↦ hC z)
  let B (v : V) (x : ℝ) := (q 0 / 2)⁻¹ ^ 2 * (v 0) ^ 2 / 2 +
    (C / 2) * (v 0 * x - v 1) ^ 2
  refine remainderMoments_of_curvature hg hp (B := B) (fun v ↦
    (memLp_const _).add ((hm (v 0) (v 1)).const_mul _)) ?_ hcurvature ?_
  · intro v
    have hroot : Tendsto (fun n : ℕ ↦ (Real.sqrt (n : ℝ))⁻¹) atTop (𝓝 0) :=
      tendsto_inv_atTop_zero.comp (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
    have ht := (hroot.mul_const (v 0)).abs
    simp only [zero_mul, abs_zero] at ht
    filter_upwards [eventually_gt_atTop (0 : ℕ), ht.eventually (gt_mem_nhds (half_pos hq))]
      with n hn hn'
    refine ae_of_all _ fun x ↦ ?_
    let t := (Real.sqrt (n : ℝ))⁻¹
    have hsq : (n : ℝ) * t ^ 2 = 1 := by
      dsimp [t]
      rw [inv_pow, Real.sq_sqrt (Nat.cast_nonneg _), mul_inv_cancel₀ (by exact_mod_cast hn.ne')]
    rw [Real.norm_eq_abs, abs_mul, abs_of_nonneg (Nat.cast_nonneg _), remainder_split]
    refine (mul_le_mul_of_nonneg_left ((abs_add_le ..).trans
      (add_le_add (abs_logRemainder_le hq t v hn'.le) (hgerr _ _))) (Nat.cast_nonneg _)).trans_eq ?_
    dsimp [B]
    linear_combination ((q 0 / 2)⁻¹ ^ 2 * (v 0) ^ 2 / 2 +
      C / 2 * (v 0 * x - v 1) ^ 2) * hsq
  · intro v n
    let t := (Real.sqrt (n : ℝ))⁻¹
    have hmeas : Continuous (likelihoodRemainder (sourceLogDensity g) (sourceScore g q)
        q (t • v)) := by
      rw [show _ = fun x ↦ _ from funext (remainder_split g q v t)]
      have hd := hg.continuous_deriv (by norm_num)
      have h := hg.continuous
      fun_prop
    refine ((memLp_const |logRemainder q v t|).add ((hm (v 0) (v 1)).const_mul
      (C * t ^ 2 / 2))).mono hmeas.aestronglyMeasurable ?_
    refine ae_of_all _ fun x ↦ ?_
    rw [Real.norm_eq_abs, remainder_split]
    refine ((abs_add_le (logRemainder q v t) _).trans (add_le_add_right (hgerr _ _) _)).trans ?_
    calc
      _ = |logRemainder q v t| + (C * t ^ 2 / 2) * (v 0 * x - v 1) ^ 2 := by ring
      _ ≤ _ := le_abs_self _

/-- The local quadratic expansion only needs square integrability for
sufficiently large sample sizes. An eventual envelope supplies it. -/
theorem regular_of_local_envelope {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {g : ℝ → ℝ} {p : V}
    (hp : p ∈ domain) (hg : ContDiff ℝ 2 g) (hconvex : ConvexOn ℝ univ g)
    (sample : IIDSample P (law g p)) [IsProbabilityMeasure (law g p)]
    (hs : ScoreMoments (law g p) (sourceScore g (toSource p)) (sourceInformation g p))
    {B : V → ℝ → ℝ} (hB : ∀ v, MemLp (B v) 2 (law g p))
    (hbound : ∀ (v : V), ∀ᶠ n : ℕ in atTop, ∀ᵐ x ∂law g p,
      ‖(n : ℝ) * likelihoodRemainder (sourceLogDensity g) (sourceScore g (toSource p))
        (toSource p) ((Real.sqrt (n : ℝ))⁻¹ • v) x‖ ≤ B v x)
    (hcurvature : ∀ v, (∫ x, sourceCurvature g (toSource p) v x ∂law g p) =
      ⟪op (sourceInformation g p) v, v⟫) :
    RegularConcaveLikelihood sample (sourcePoint (toSource p) (toSource_mapsTo hp))
      (sourceLogDensity g) (sourceScore g (toSource p)) (sourceInformation g p) := by
  classical
  refine ⟨hs, sourceLogDensity_concave hconvex, fun v ↦ ?_⟩
  let ν := law g p
  let q := toSource p
  let A (n : ℕ) := (Real.sqrt (n : ℝ))⁻¹
  let R (n : ℕ) := likelihoodRemainder (sourceLogDensity g) (sourceScore g q) q (A n • v)
  have hR (n : ℕ) : Measurable (R n) := by
    have hL (u : V) : Continuous (fun x ↦ sourceLogDensity g x u) := by
      unfold sourceLogDensity
      exact continuous_const.sub (hg.continuous.comp (by fun_prop))
    have hproj : Continuous (fun y : V ↦ ⟪y, A n • v⟫) := continuous_id.inner continuous_const
    exact ((hL q).measurable.sub (hL (q + A n • v)).measurable).add
      (hproj.measurable.comp hs.measurable_score)
  let T (n : ℕ) : ℝ → ℝ := if MemLp (R n) 2 ν then R n else 0
  have hT₂ (n : ℕ) : MemLp (T n) 2 ν := by
    by_cases h : MemLp (R n) 2 ν
    · simpa only [T, ite_eq_left h] using h
    · simp [T, h]
  have hT (n : ℕ) : Measurable (T n) := by
    by_cases h : MemLp (R n) 2 ν
    · simpa only [T, ite_eq_left h] using hR n
    · simp only [T, ite_eq_right h]
      exact measurable_const
  have heq : T =ᶠ[atTop] R := by
    filter_upwards [hbound v, eventually_gt_atTop (0 : ℕ)] with n hn hpos
    have hn' : (n : ℝ) ≠ 0 := by exact_mod_cast hpos.ne'
    have hLp : MemLp (fun x ↦ (n : ℝ) * R n x) 2 ν :=
      (hB v).mono ((measurable_const.mul (hR n)).aestronglyMeasurable)
        (hn.mono fun x hx ↦ hx.trans (le_abs_self (B v x)))
    have h : MemLp (R n) 2 ν := by
      have hc := hLp.const_mul (n : ℝ)⁻¹
      simpa only [← mul_assoc, inv_mul_cancel₀ hn', one_mul] using hc
    simp [T, h]
  have hdom : ∀ᶠ n : ℕ in atTop, ∀ᵐ x ∂ν, ‖(n : ℝ) * T n x‖ ≤ B v x := by
    filter_upwards [hbound v, heq] with n hn he
    rwa [he]
  have hlim (x : ℝ) : Tendsto (fun n : ℕ ↦ (n : ℝ) * T n x) atTop
      (𝓝 (sourceCurvature g q v x / 2)) :=
    (rootN_remainder_tendsto hg (toSource_mapsTo hp) v x).congr'
      (heq.mono fun n hn ↦ by
        change (n : ℝ) * R n x = (n : ℝ) * T n x
        rw [hn])
  have hlimits := remainder_limits_of_envelope (hB v) hT hdom (ae_of_all _ hlim) hT₂
  have hmean : Tendsto (fun n : ℕ ↦ (n : ℝ) * ∫ x, T n x ∂ν) atTop
      (𝓝 (⟪op (sourceInformation g p) v, v⟫ / 2)) := by
    rw [← hcurvature v, ← integral_div]
    exact hlimits.1
  have h := iid_sum_tendstoInMeasure_of_moments sample hT hT₂ hmean hlimits.2
  apply TendstoInMeasure.congr' _ EventuallyEq.rfl h
  filter_upwards [heq] with n hn
  refine ae_of_all _ fun ω ↦ ?_
  simp [hn, R, A, q, normalizedScore, sourcePoint, likelihoodRemainder,
    real_inner_smul_left, real_inner_smul_right,
    sum_inner, Finset.sum_add_distrib, Finset.mul_sum]

/-- A local bound for the second derivative along residual segments gives
the quadratic expansion when the bound times the squared residual
direction is in L². -/
theorem regular_of_local_second_deriv {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {g : ℝ → ℝ} {p : V}
    (hp : p ∈ domain) (hg : ContDiff ℝ 2 g) (hconvex : ConvexOn ℝ univ g)
    (sample : IIDSample P (law g p)) [IsProbabilityMeasure (law g p)]
    (hs : ScoreMoments (law g p) (sourceScore g (toSource p)) (sourceInformation g p))
    {H : V → ℝ → ℝ} {δ : V → ℝ} (hδ : ∀ v, 0 < δ v)
    (hH : ∀ v, MemLp (fun x ↦ H v x * (v 0 * x - v 1) ^ 2) 2 (law g p))
    (hbound : ∀ (v : V) (x t : ℝ), |t| ≤ δ v →
      ∀ z ∈ uIoo ((toSource p) 0 * x - (toSource p) 1)
        ((toSource p) 0 * x - (toSource p) 1 + t * (v 0 * x - v 1)),
        |deriv (deriv g) z| ≤ H v x)
    (hcurvature : ∀ v, (∫ x, sourceCurvature g (toSource p) v x ∂law g p) =
      ⟪op (sourceInformation g p) v, v⟫) :
    RegularConcaveLikelihood sample (sourcePoint (toSource p) (toSource_mapsTo hp))
      (sourceLogDensity g) (sourceScore g (toSource p)) (sourceInformation g p) := by
  let q := toSource p
  have hq : 0 < q 0 := toSource_mapsTo hp
  let B (v : V) (x : ℝ) :=
    (q 0 / 2)⁻¹ ^ 2 * (v 0) ^ 2 / 2 + (1 / 2 : ℝ) * (H v x * (v 0 * x - v 1) ^ 2)
  refine regular_of_local_envelope hp hg hconvex sample hs (B := B)
    (fun v ↦ (memLp_const _).add ((hH v).const_mul _)) ?_ hcurvature
  intro v
  let t (n : ℕ) := (Real.sqrt (n : ℝ))⁻¹
  have hroot : Tendsto t atTop (𝓝 0) :=
    tendsto_inv_atTop_zero.comp (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  have ht := (hroot.mul_const (v 0)).abs
  have ht' := hroot.abs
  simp only [zero_mul, abs_zero] at ht ht'
  filter_upwards [eventually_gt_atTop (0 : ℕ), ht.eventually (gt_mem_nhds (half_pos hq)),
      ht'.eventually (gt_mem_nhds (hδ v))] with n hn hn₀ hn₁
  refine ae_of_all _ fun x ↦ ?_
  have hsq : (n : ℝ) * t n ^ 2 = 1 := by
    dsimp [t]
    rw [inv_pow, Real.sq_sqrt (Nat.cast_nonneg _), mul_inv_cancel₀ (by exact_mod_cast hn.ne')]
  let a := q 0 * x - q 1
  let d := t n * (v 0 * x - v 1)
  have Hg : |g (a + d) - g a - deriv g a * d| ≤ H v x * d ^ 2 / 2 := by
    simpa only [add_sub_cancel_left] using abs_taylor_error_le (a := a) (b := a + d)
      hg.contDiffOn (hg.differentiable (by norm_num) a) (hbound v x (t n) hn₁.le)
  rw [Real.norm_eq_abs, abs_mul, abs_of_nonneg (Nat.cast_nonneg _), remainder_split]
  refine (mul_le_mul_of_nonneg_left ((abs_add_le ..).trans
    (add_le_add (abs_logRemainder_le hq (t n) v hn₀.le) Hg)) (Nat.cast_nonneg _)).trans_eq ?_
  dsimp [B, d]
  linear_combination ((q 0 / 2)⁻¹ ^ 2 * (v 0) ^ 2 / 2 +
    H v x * (v 0 * x - v 1) ^ 2 / 2) * hsq

end Asymptotics.LocScale

end
