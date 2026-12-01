module

public import Asymptotics.ExpFamily.Basic
public import Asymptotics.Uniform.CLT
import Mathlib.Algebra.Order.BigOperators.Ring.Finset
import Mathlib.Analysis.Calculus.Taylor

set_option linter.style.header false

/-! # A local exponential envelope for the sufficient statistic -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix

namespace Asymptotics.ExpFamily.Model

variable {X : Type*} [MeasurableSpace X] {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
variable (F : Model X d)

/-- The norm of the sufficient statistic has a positive exponential moment at
every interior natural parameter. Finite sign vectors bound the radial exponential. -/
theorem exists_integrable_exp_norm {p : V} (hp : p ∈ F.domain) :
    ∃ a > 0, Integrable (fun x ↦ Real.exp (a * ‖F.statistic x‖)) (F.law p) := by
  classical
  obtain ⟨r, hr, hball⟩ := Metric.mem_nhds_iff.mp (F.isOpen_domain.mem_nhds hp)
  let a := r / (2 * (d + 1 : ℝ))
  have ha : 0 < a := by positivity
  refine ⟨a, ha, ?_⟩
  let signVector (b : Fin d → Bool) : V := WithLp.toLp 2 (fun i ↦ if b i then 1 else -1)
  have hnorm (v : V) : ‖v‖ ≤ ∑ i, |v i| := by
    rw [← sq_le_sq₀ (norm_nonneg _) (Finset.sum_nonneg fun _ _ ↦ abs_nonneg _),
      PiLp.norm_sq_eq_of_L2]
    simpa only [Real.norm_eq_abs] using
      (Finset.sum_sq_le_sq_sum_of_nonneg (s := Finset.univ) (f := fun i ↦ |v i|)
        (fun _ _ ↦ abs_nonneg _))
  have hsign (b : Fin d → Bool) : Integrable
      (fun x ↦ Real.exp (a * F.projection (signVector b) x)) (F.law p) := by
    apply (F.exponential_tilt (p := p) (h := signVector b) (t := a) (hball ?_)).1
    have hb : ‖signVector b‖ ≤ d := by
      refine (hnorm _).trans (le_of_eq ?_)
      calc
        _ = ∑ _i : Fin d, (1 : ℝ) := by
          apply Finset.sum_congr rfl
          intro i _
          change |if b i then (1 : ℝ) else -1| = 1
          split <;> norm_num
        _ = d := by simp
    rw [Metric.mem_ball, dist_eq_norm, add_sub_cancel_left, norm_smul, Real.norm_of_nonneg ha.le]
    apply (mul_le_mul_of_nonneg_left hb ha.le).trans_lt
    dsimp [a]
    calc
      _ ≤ r / (2 * (d + 1 : ℝ)) * (d + 1) := by gcongr; linarith
      _ = r / 2 := by field_simp
      _ < _ := half_lt_self hr
  let B (x : X) := ∑ b : Fin d → Bool, Real.exp (a * F.projection (signVector b) x)
  have hB : Integrable B (F.law p) :=
    integrable_finsetSum _ fun b _ ↦ hsign b
  apply hB.mono' (((F.measurable_statistic.norm.const_mul a).exp).aestronglyMeasurable)
  apply ae_of_all _
  intro x
  let v := F.statistic x
  let b : Fin d → Bool := fun i ↦ decide (0 ≤ v i)
  have he : F.projection (signVector b) x = ∑ i, |v i| := by
    rw [projection, PiLp.inner_apply]
    apply Finset.sum_congr rfl
    intro i _
    change (if b i then (1 : ℝ) else -1) * v i = |v i|
    by_cases hi : 0 ≤ v i
    · simp [b, hi, abs_of_nonneg hi]
    · simp [b, hi, abs_of_nonpos (le_of_not_ge hi)]
  rw [Real.norm_of_nonneg (Real.exp_pos _).le]
  calc
    _ ≤ Real.exp (a * F.projection (signVector b) x) :=
      Real.exp_le_exp.mpr (mul_le_mul_of_nonneg_left (he ▸ hnorm v) ha.le)
    _ ≤ B x := Finset.single_le_sum (f := fun c ↦ Real.exp (a * F.projection (signVector c) x))
      (fun _ _ ↦ (Real.exp_pos _).le) (Finset.mem_univ b)

/-- Density of the moving law relative to a fixed member of the same family. -/
@[expose] noncomputable def relativeDensity (p q : V) (x : X) : ℝ :=
  Real.exp (F.logDensity x q - F.logDensity x p)

theorem measurable_relativeDensity (p q : V) : Measurable (F.relativeDensity p q) := by
  have hm (u : V) : Measurable (fun x ↦ F.logDensity x u) := by
    have := F.measurable_statistic
    unfold logDensity
    fun_prop
  exact ((hm q).sub (hm p)).exp

theorem law_eq_withDensity (p q : V) :
    F.law q = (F.law p).withDensity (fun x ↦ ENNReal.ofReal (F.relativeDensity p q x)) := by
  rw [law, law, ← withDensity_mul]
  · congr 1
    funext x
    simp only [Pi.mul_apply, relativeDensity, ← ENNReal.ofReal_mul (Real.exp_pos _).le,
      ← Real.exp_add, add_sub_cancel]
  · have := F.measurable_statistic
    unfold logDensity
    fun_prop
  · exact (F.measurable_relativeDensity _ _).ennreal_ofReal

private theorem integral_law_eq {G : Type*} [NormedAddCommGroup G] [NormedSpace ℝ G]
    (p q : V) (f : X → G) :
    ∫ x, f x ∂F.law q = ∫ x, F.relativeDensity p q x • f x ∂F.law p := by
  conv_lhs => rw [F.law_eq_withDensity p q]
  rw [integral_withDensity_eq_integral_toReal_smul
    ((F.measurable_relativeDensity _ _).ennreal_ofReal) (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (Real.exp_pos _).le, relativeDensity]

/-- Dominated convergence for polynomially bounded integrands under a moving
exponential-family law. The bound may hold eventually along the row sequence. -/
theorem tendsto_integral_law {G : Type*} [NormedAddCommGroup G] [NormedSpace ℝ G]
    {p : V} (hp : p ∈ F.domain) {q : ℕ → V} (hq : Tendsto q atTop (𝓝 p))
    {g : ℕ → X → G} {f : X → G} (hg : ∀ n, AEStronglyMeasurable (g n) (F.law p))
    (hpt : ∀ x, Tendsto (fun n ↦ g n x) atTop (𝓝 (f x)))
    {C : ℝ} (hC : 0 ≤ C) (k : ℕ)
    (hpoly : ∀ᶠ n in atTop, ∀ x, ‖g n x‖ ≤ C * (1 + ‖F.statistic x‖ ^ k)) :
    Tendsto (fun n ↦ ∫ x, g n x ∂F.law (q n)) atTop (𝓝 (∫ x, f x ∂F.law p)) := by
  have hpc := F.partition_convex.continuousOn F.isOpen_domain
  have hPd : Tendsto (fun n ↦ F.partition (q n) - F.partition p) atTop (𝓝 0) := by
    have h := (hpc.continuousAt (F.isOpen_domain.mem_nhds hp)).tendsto.comp hq
    simpa only [sub_self, Function.comp_apply] using h.sub_const (F.partition p)
  have he (n : ℕ) (x : X) :
      F.relativeDensity p (q n) x =
        Real.exp (⟪F.statistic x, q n - p⟫ - (F.partition (q n) - F.partition p)) := by
    unfold relativeDensity logDensity
    rw [inner_sub_right]
    ring_nf
  have hd (x : X) : Tendsto (fun n ↦ F.relativeDensity p (q n) x) atTop (𝓝 1) := by
    simp_rw [he]
    have h := ((show Continuous (fun u : V ↦ ⟪F.statistic x, u⟫) by fun_prop).tendsto (0 : V)).comp
      (by simpa only [sub_self] using hq.sub_const p)
    have h' : Tendsto (fun n ↦ ⟪F.statistic x, q n - p⟫ - (F.partition (q n) - F.partition p))
        atTop (𝓝 0) := by
      simpa only [Function.comp_apply, inner_zero_right, sub_zero] using h.sub hPd
    exact (show Tendsto (Real.exp ∘ _) atTop (𝓝 1) from
      Real.exp_zero ▸ (Real.continuous_exp.tendsto 0).comp h')
  obtain ⟨a, ha, haint⟩ := F.exists_integrable_exp_norm hp
  let c := a / 2
  have hc : 0 < c := by positivity
  let M := Real.exp 1 * C * (1 + (k.factorial : ℝ) / c^k)
  simp_rw [F.integral_law_eq p (q _)]
  apply tendsto_integral_filter_of_dominated_convergence
    (fun x ↦ M * Real.exp (a * ‖F.statistic x‖))
  · exact Eventually.of_forall fun n ↦
      (F.measurable_relativeDensity _ _).aestronglyMeasurable.smul (hg n)
  · have hnear : ∀ᶠ n in atTop, ‖q n - p‖ < c := by
      simpa only [dist_eq_norm] using Metric.tendsto_nhds.mp hq c hc
    filter_upwards [hpoly, hnear, hPd.eventually_const_le (by norm_num : (-1 : ℝ) < 0)]
      with n hn hclose hconst
    apply ae_of_all _
    intro x
    let b := ‖F.statistic x‖
    have hb : 0 ≤ b := norm_nonneg _
    have hpw : b^k ≤ ((k.factorial : ℝ) / c^k) * Real.exp (c * b) := by
      have H := Real.pow_div_factorial_le_exp (c * b) (mul_nonneg hc.le hb) k
      have hk : 0 < (k.factorial : ℝ) := by positivity
      rw [mul_pow, div_le_iff₀ hk] at H
      rw [div_mul_eq_mul_div]
      apply (le_div_iff₀ (pow_pos hc k)).2
      simpa only [mul_comm (b^k), mul_comm (k.factorial : ℝ)] using H
    have h1 : 1 ≤ Real.exp (c * b) := Real.one_le_exp (mul_nonneg hc.le hb)
    rw [norm_smul, he, Real.norm_of_nonneg (Real.exp_pos _).le]
    calc
      _ ≤ Real.exp (c * b + 1) * (C * (1 + b^k)) := by
        gcongr
        · have hh := real_inner_le_norm (F.statistic x) (q n - p)
          change ⟪F.statistic x, q n - p⟫ ≤ b * ‖q n - p‖ at hh
          have hbc := mul_le_mul_of_nonneg_left hclose.le hb
          linarith only [hh, hbc, hconst]
        · exact hn x
      _ ≤ Real.exp (c * b + 1) *
          (C * (Real.exp (c * b) + ((k.factorial : ℝ) / c^k) * Real.exp (c * b))) := by
        gcongr
      _ = _ := by
        rw [Real.exp_add, show a * ‖F.statistic x‖ = c * b + c * b by dsimp [c, b]; ring,
          Real.exp_add]
        dsimp [M]
        ring
  · exact haint.const_mul _
  · apply ae_of_all _
    intro x
    simpa only [one_smul] using (hd x).smul (hpt x)

/-- The mean of the sufficient statistic along drifting natural parameters. -/
theorem statistic_mean_tendsto {p : V} (hp : p ∈ F.domain) {q : ℕ → V}
    (hq : Tendsto q atTop (𝓝 p)) :
    Tendsto (fun n ↦ ∫ x, F.statistic x ∂F.law (q n)) atTop
      (𝓝 (∫ x, F.statistic x ∂F.law p)) := by
  apply F.tendsto_integral_law hp hq
    (fun _ ↦ F.measurable_statistic.aestronglyMeasurable) (fun _ ↦ tendsto_const_nhds)
    (C := 1) zero_le_one 1
  exact Eventually.of_forall fun _ x ↦ by simp

private theorem score_bound {q : ℕ → V} {p : V}
    (hp : p ∈ F.domain) (hq : Tendsto q atTop (𝓝 p)) (t : V) :
    ∃ C ≥ 0, ∀ᶠ n in atTop, ∀ x, ⟪F.score (q n) x, t⟫^2 ≤ C * (1 + ‖F.statistic x‖^2) := by
  let B := ‖∫ x, F.statistic x ∂F.law p‖ + 1
  have hB : ∀ᶠ n in atTop, ‖∫ x, F.statistic x ∂F.law (q n)‖ ≤ B :=
    (F.statistic_mean_tendsto hp hq).norm.eventually_le_const (by dsimp [B]; linarith)
  refine ⟨2 * ‖t‖^2 * (1 + B^2), by positivity, ?_⟩
  filter_upwards [hB] with n hn
  intro x
  have hbound : |⟪F.score (q n) x, t⟫| ≤ (‖F.statistic x‖ + B) * ‖t‖ := by
    calc
      _ ≤ ‖F.score (q n) x‖ * ‖t‖ := abs_real_inner_le_norm _ _
      _ ≤ _ := mul_le_mul_of_nonneg_right ((norm_sub_le _ _).trans (add_le_add_right hn _))
        (norm_nonneg _)
  calc
    _ ≤ ((‖F.statistic x‖ + B) * ‖t‖)^2 := by
      rw [← sq_abs ⟪F.score (q n) x, t⟫]
      gcongr
    _ ≤ (2 * (‖F.statistic x‖^2 + B^2)) * ‖t‖^2 := by
      rw [mul_pow]
      gcongr ?_ * _
      nlinarith [sq_nonneg (‖F.statistic x‖ - B)]
    _ ≤ _ := by
      have h := mul_nonneg (sq_nonneg ‖F.statistic x‖) (sq_nonneg B)
      calc
        _ = (2 * ‖t‖^2) * (‖F.statistic x‖^2 + B^2) := by ring
        _ ≤ (2 * ‖t‖^2) * ((1 + B^2) * (1 + ‖F.statistic x‖^2)) := by
          gcongr
          linarith only [h]
        _ = _ := by ring

private theorem score_proj_tendsto {q : ℕ → V} {p : V} (hp : p ∈ F.domain)
    (hq : Tendsto q atTop (𝓝 p)) (x : X) (t : V) :
    Tendsto (fun n ↦ ⟪F.score (q n) x, t⟫) atTop (𝓝 ⟪F.score p x, t⟫) :=
  (tendsto_const_nhds.sub (F.statistic_mean_tendsto hp hq)).inner tendsto_const_nhds

/-- Continuity of each centered score second moment along drifting parameters. -/
theorem score_second_moment_tendsto {p : V} (hp : p ∈ F.domain) {q : ℕ → V}
    (hq : Tendsto q atTop (𝓝 p)) (t : V) :
    Tendsto (fun n ↦ ∫ x, ⟪F.score (q n) x, t⟫^2 ∂F.law (q n)) atTop
      (𝓝 (∫ x, ⟪F.score p x, t⟫^2 ∂F.law p)) := by
  obtain ⟨C, hC, hb⟩ := F.score_bound hp hq t
  have hmeas (n : ℕ) : Measurable (fun x ↦ ⟪F.score (q n) x, t⟫^2) := by
    have := F.measurable_statistic
    unfold score
    fun_prop
  apply F.tendsto_integral_law hp hq (fun n ↦ (hmeas n).aestronglyMeasurable)
    (fun x ↦ (F.score_proj_tendsto hp hq x t).pow 2) hC 2
  exact hb.mono fun n hn x ↦ by simpa [Real.norm_of_nonneg (sq_nonneg _)] using hn x

/-- The centered score satisfies Lindeberg's condition along drifting interior parameters. -/
theorem score_lindeberg {p : V} (hp : p ∈ F.domain) {q : ℕ → V}
    (hq : Tendsto q atTop (𝓝 p)) (t : V) :
    Uniform.Lindeberg (fun n ↦ F.law (q n)) (fun n x ↦ ⟪F.score (q n) x, t⟫) := by
  intro δ hδ
  let S (n : ℕ) := {x | δ * Real.sqrt (n : ℝ) < |⟪F.score (q n) x, t⟫|}
  have hm (n : ℕ) : Measurable (fun x ↦ ⟪F.score (q n) x, t⟫) := by
    have := F.measurable_statistic
    unfold score
    fun_prop
  have hS (n : ℕ) : MeasurableSet (S n) :=
    measurableSet_lt measurable_const (continuous_abs.measurable.comp (hm n))
  obtain ⟨C, hC, hb⟩ := F.score_bound hp hq t
  have he (n : ℕ) : (∫ x in S n, ⟪F.score (q n) x, t⟫^2 ∂F.law (q n)) =
      ∫ x, (S n).indicator (fun x ↦ ⟪F.score (q n) x, t⟫^2) x ∂F.law (q n) :=
    (integral_indicator (hS n)).symm
  change Tendsto (fun n ↦ ∫ x in S n, ⟪F.score (q n) x, t⟫^2 ∂F.law (q n)) atTop (𝓝 0)
  simp_rw [he]
  have hh := F.tendsto_integral_law hp hq (f := fun _ ↦ 0)
    (fun n ↦ ((hm n).pow_const 2 |>.indicator (hS n)).aestronglyMeasurable)
    (C := C)
  simp only [integral_zero] at hh
  refine hh ?_ hC 2 ?_
  · intro x
    have hs := (continuous_abs.tendsto _).comp (F.score_proj_tendsto hp hq x t)
    have ht : Tendsto (fun (n : ℕ) ↦ δ * Real.sqrt (n : ℝ)) atTop atTop :=
      (tendsto_const_mul_atTop_of_pos hδ).mpr
        (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
    have hle : ∀ᶠ n in atTop, x ∉ S n := by
      let b := |⟪F.score p x, t⟫| + 1
      filter_upwards [hs.eventually_le_const (show |⟪F.score p x, t⟫| < b by dsimp [b]; linarith),
        ht.eventually_ge_atTop b] with n hn hn'
      exact not_lt_of_ge (hn.trans hn')
    exact tendsto_const_nhds.congr' (hle.mono fun n hn ↦ (indicator_of_notMem hn _).symm)
  · filter_upwards [hb] with n hn x
    by_cases hx : x ∈ S n
    · simpa [hx, Real.norm_of_nonneg (sq_nonneg _)] using hn x
    · simp [hx, mul_nonneg hC (by positivity : 0 ≤ 1 + ‖F.statistic x‖^2)]

/-- The centered sufficient statistic has a Gaussian limit along drifting parameters. -/
theorem normalized_score_limit {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    {q : ℕ → V} {p : V} (hp : p ∈ F.domain) (hq : Tendsto q atTop (𝓝 p))
    (hqD : ∀ n, q n ∈ F.domain) (hmin : F.MinimalAt p)
    (sample : ∀ n, IIDSample (P n) (F.law (q n))) :
    TendstoInDistribution (fun n ↦ normalizedScore (sample n) (F.score (q n)) n)
      atTop id P (multivariateGaussian 0 (F.information p)) := by
  let Y (n i : ℕ) := F.score (q n) ∘ (sample n).obs i
  have hm (n : ℕ) : Measurable (F.score (q n)) := F.measurable_statistic.sub_const _
  have hproj (n : ℕ) (t : V) : Measurable (fun x ↦ ⟪F.score (q n) x, t⟫) :=
    (show Continuous (fun y : V ↦ ⟪y, t⟫) by fun_prop).measurable.comp (hm n)
  have hLp {u : V} (hu : u ∈ F.domain) (t : V) :
      MemLp (fun x ↦ ⟪F.score u x, t⟫) 2 (F.law u) := by
    let := F.isProbabilityMeasure_law hu
    simp_rw [F.score_projection hu]
    exact (F.directional_partition_moments hu t).1.sub (memLp_const _)
  have hz (n : ℕ) (t : V) : (∫ x, ⟪F.score (q n) x, t⟫ ∂F.law (q n)) = 0 := by
    let := F.isProbabilityMeasure_law (hqD n)
    simp_rw [F.score_projection (hqD n)]
    rw [integral_sub ((F.directional_partition_moments (hqD n) t).1.integrable (by norm_num))
      (integrable_const _), integral_const]
    simp [Measure.real]
  have hlim (t : V) :
      (∫ x, ⟪F.score p x, t⟫^2 ∂F.law p) =
        WithLp.ofLp t ⬝ᵥ F.information p *ᵥ WithLp.ofLp t := by
    simp_rw [F.score_projection hp]
    rw [← variance_eq_integral (F.directional_partition_moments hp t).1.aemeasurable,
      ← F.information_form hp, real_inner_comm, Matrix.inner_toEuclideanCLM]
  apply Uniform.row_iid_clt P (Y := Y) hmin.posSemidef
  · exact fun n ↦ (sample n).independent.comp (fun _ ↦ F.score (q n)) (fun _ ↦ hm n)
  · exact fun n i ↦ ((sample n).identDistrib i 0).comp (hm n)
  · exact fun t n ↦ ((sample n).law 0).memLp_comp (hLp (hqD n) t)
  · exact fun t n ↦
      (((sample n).law 0).integral_comp (hproj n t).aestronglyMeasurable).trans (hz n t)
  · intro t
    rw [← hlim t]
    apply (F.score_second_moment_tendsto hp hq t).congr
    intro n
    exact (((sample n).law 0).integral_comp ((hproj n t).pow_const 2).aestronglyMeasurable).symm
  · intro t δ hδ
    apply (F.score_lindeberg hp hq t δ hδ).congr
    intro n
    change (∫ x in {x | δ * Real.sqrt (n : ℝ) < |⟪F.score (q n) x, t⟫|},
      ⟪F.score (q n) x, t⟫^2 ∂F.law (q n)) = _
    rw [← ((sample n).law 0).map_eq]
    exact setIntegral_map (measurableSet_lt measurable_const
      (continuous_abs.measurable.comp (hproj n t)))
      ((hproj n t).pow_const 2).aestronglyMeasurable ((sample n).law 0).aemeasurable

private theorem line_analyticAt {p h : V} {t : ℝ} (ht : p + t • h ∈ F.domain) :
    AnalyticAt ℝ (fun s : ℝ ↦ F.partition (p + s • h)) t := by
  let r := p + t • h
  have hnear : ∀ᶠ s : ℝ in 𝓝 0, r + s • h ∈ F.domain := by
    have hc : Continuous (fun s : ℝ ↦ r + s • h) := by fun_prop
    apply hc.continuousAt.preimage_mem_nhds
    simpa using F.isOpen_domain.mem_nhds ht
  have hi : (0 : ℝ) ∈ interior (integrableExpSet (F.projection h) (F.law r)) :=
    mem_interior_iff_mem_nhds.mpr (hnear.mono fun s hs ↦ (F.exponential_tilt hs).1)
  have he : (fun s : ℝ ↦ F.partition (r + s • h)) =ᶠ[𝓝 0]
      (fun s ↦ cgf (F.projection h) (F.law r) s + F.partition r) := by
    filter_upwards [hnear] with s hs
    rw [cgf, (F.exponential_tilt hs).2, Real.log_exp, sub_add_cancel]
  have ha : AnalyticAt ℝ (fun s : ℝ ↦ F.partition (r + s • h)) 0 :=
    ((analyticAt_cgf hi).add analyticAt_const).congr he.symm
  have ht' : AnalyticAt ℝ (fun s : ℝ ↦ s - t) t := analyticAt_id.sub analyticAt_const
  have ha' : AnalyticAt ℝ (fun s : ℝ ↦ F.partition (r + s • h)) (t - t) := by
    simpa only [sub_self] using ha
  have hd := ha'.comp (f := fun s : ℝ ↦ s - t) ht'
  convert hd using 1
  funext s
  simp only [Function.comp_apply, r, sub_smul]
  congr 1
  abel

/-- The normalized local log-partition remainder along a drifting truth. -/
theorem partition_rootN_expansion_drifting {p : V} (hp : p ∈ F.domain) {q : ℕ → V}
    (hq : Tendsto q atTop (𝓝 p)) (h : V) :
    Tendsto (fun (n : ℕ) ↦ (n : ℝ) * (F.partition (q n + Uniform.scale n • h) - F.partition (q n) -
      Uniform.scale n * ⟪∫ x, F.statistic x ∂F.law (q n), h⟫)) atTop
      (𝓝 (⟪Matrix.toEuclideanCLM (𝕜 := ℝ) (F.information p) h, h⟫ / 2)) := by
  classical
  let t := Uniform.scale
  have ht : Tendsto t atTop (𝓝 0) :=
    tendsto_inv_atTop_zero.comp (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  obtain ⟨r, hr, hB⟩ := Metric.mem_nhds_iff.mp (F.isOpen_domain.mem_nhds hp)
  have hv : ∀ᶠ n in atTop, ∃ s ∈ Ioo 0 (t n),
      q n + s • h ∈ F.domain ∧
      (n : ℝ) * (F.partition (q n + t n • h) - F.partition (q n) -
        t n * ⟪∫ x, F.statistic x ∂F.law (q n), h⟫) =
        (∫ x, ⟪F.score (q n + s • h) x, h⟫^2 ∂F.law (q n + s • h)) / 2 := by
    have ha := Metric.tendsto_nhds.mp hq (r / 2) (half_pos hr)
    have hb := (ht.mul_const ‖h‖).eventually_lt_const (by simpa only [zero_mul] using half_pos hr)
    filter_upwards [ha, hb, eventually_gt_atTop (0 : ℕ)] with n hn₁ hn₂ hn
    have ht₀ : 0 < t n := by unfold t Uniform.scale; positivity
    let f (s : ℝ) := F.partition (q n + s • h)
    have hdom : ∀ s ∈ Icc 0 (t n), q n + s • h ∈ F.domain := by
      intro s hs
      apply hB
      rw [Metric.mem_ball, dist_eq_norm, add_comm, add_sub_assoc]
      apply (norm_add_le _ _).trans_lt
      rw [norm_smul, Real.norm_of_nonneg hs.1]
      have h₂ := (mul_le_mul_of_nonneg_right hs.2 (norm_nonneg h)).trans_lt hn₂
      rw [dist_eq_norm] at hn₁
      linarith only [hn₁, h₂]
    have hd (s : ℝ) (hs : s ∈ Icc 0 (t n)) : ContDiffAt ℝ 2 f s :=
      (F.line_analyticAt (hdom s hs)).contDiffAt
    have huu : uIcc 0 (t n) = Icc 0 (t n) := uIcc_of_le ht₀.le
    obtain ⟨s, hs, hTaylor⟩ := taylor_mean_remainder_lagrange_iteratedDeriv
      (n := 1) (x₀ := 0) (x := t n) ht₀.ne (f := f) (by
        rw [huu]
        exact fun s hs ↦ (hd s hs).contDiffWithinAt)
    have hs' : s ∈ Ioo 0 (t n) := by simpa only [uIoo_of_le ht₀.le] using hs
    have hq₀ := hdom 0 ⟨le_rfl, ht₀.le⟩
    simp only [zero_smul, add_zero] at hq₀
    have hsD := hdom s ⟨hs'.1.le, hs'.2.le⟩
    have hstay : iteratedDeriv 2 f s =
        (∫ x, ⟪F.score (q n + s • h) x, h⟫^2 ∂F.law (q n + s • h)) := by
      have hh := congrFun (iteratedDeriv_comp_const_add 2 f s) 0
      simp only [add_zero] at hh
      rw [← hh, show (fun z ↦ f (s + z)) =
        (fun z ↦ F.partition ((q n + s • h) + z • h)) by
          funext z; simp only [f, add_smul, add_assoc]]
      rw [(F.directional_partition_moments hsD h).2.2,
        variance_eq_integral (F.directional_partition_moments hsD h).1.aemeasurable]
      simp_rw [F.score_projection hsD]
    have hlo : taylorWithinEval f 1 (uIcc 0 (t n)) 0 (t n) =
        F.partition (q n) + t n * ⟪∫ x, F.statistic x ∂F.law (q n), h⟫ := by
      rw [taylorWithinEval_succ f 0, taylor_within_zero_eval]
      norm_num only [Nat.cast_zero, Nat.factorial_zero, Nat.cast_one, zero_add, mul_one, inv_one,
        sub_zero, pow_one, smul_eq_mul, iteratedDerivWithin_one]
      have hd₀ := ((hd 0 ⟨le_rfl, ht₀.le⟩).differentiableAt (by decide)).hasDerivAt
      rw [hd₀.hasDerivWithinAt.derivWithin ((uniqueDiffOn_uIcc ht₀.ne) _ left_mem_uIcc)]
      change _ + _ * deriv (fun s : ℝ ↦ F.partition (q n + s • h)) 0 = _
      rw [(F.partition_derivatives hq₀ h).1]
      simp [f]
    rw [hlo, hstay] at hTaylor
    norm_num only [Nat.reduceAdd, Nat.factorial_two, Nat.cast_ofNat, sub_zero] at hTaylor
    have ht₂ : (n : ℝ) * t n ^ 2 = 1 := by
      dsimp [t, Uniform.scale]
      rw [inv_pow, Real.sq_sqrt (Nat.cast_nonneg _), mul_inv_cancel₀]
      exact_mod_cast hn.ne'
    refine ⟨s, hs', hsD, ?_⟩
    change F.partition (q n + t n • h) - _ = _ at hTaylor
    linear_combination (n : ℝ) * hTaylor +
      ((∫ x, ⟪F.score (q n + s • h) x, h⟫^2 ∂F.law (q n + s • h)) / 2) * ht₂
  let s (n : ℕ) := if hn : ∃ u ∈ Ioo 0 (t n), q n + u • h ∈ F.domain ∧
      (n : ℝ) * (F.partition (q n + t n • h) - F.partition (q n) -
        t n * ⟪∫ x, F.statistic x ∂F.law (q n), h⟫) =
        (∫ x, ⟪F.score (q n + u • h) x, h⟫^2 ∂F.law (q n + u • h)) / 2
    then Classical.choose hn else 0
  have hs' : ∀ᶠ n in atTop, s n ∈ Ioo 0 (t n) ∧
      (n : ℝ) * (F.partition (q n + t n • h) - F.partition (q n) -
        t n * ⟪∫ x, F.statistic x ∂F.law (q n), h⟫) =
        (∫ x, ⟪F.score (q n + s n • h) x, h⟫^2 ∂F.law (q n + s n • h)) / 2 := by
    filter_upwards [hv] with n hn
    have he := Classical.choose_spec hn
    simp only [s, dite_eq_left hn]
    exact ⟨he.1, he.2.2⟩
  have hs : Tendsto s atTop (𝓝 0) :=
    squeeze_zero' (hs'.mono fun n hn ↦ hn.1.1.le) (hs'.mono fun n hn ↦ hn.1.2.le) ht
  have hsQ : Tendsto (fun n ↦ q n + s n • h) atTop (𝓝 p) := by
    simpa only [zero_smul, add_zero] using hq.add (hs.smul_const h)
  have hh := (F.score_second_moment_tendsto hp hsQ h).div_const 2
  simp_rw [F.score_projection hp] at hh
  rw [← variance_eq_integral (F.directional_partition_moments hp h).1.aemeasurable,
    ← F.information_form hp] at hh
  exact hh.congr' (hs'.mono fun n hn ↦ hn.2.symm)

end Asymptotics.ExpFamily.Model

end
