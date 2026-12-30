module
public import UnivariateML.Generic.MixedPoisson
import UnivariateML.Generic.MixedPoissonEntropy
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

/-! # Poisson-lognormal likelihood

The parameters in order are meanlog and sdlog. A single positive observation
makes every positive likelihood superlevel compact, even when both
parameters vary. Restriction to any nonempty closed set gives attainment,
in particular for every combination of holds.

## Deviations

The Gaussian variable is always standard and the affine transformation is
inside the integral. General uniqueness and the fixed-location all-zero
case are separate from positive-count attainment.
-/

namespace UnivariateML.Poilog
open MixedPoisson

abbrev Parameter := ℝ × ℝ

def domain : Set Parameter := {p | 0 ≤ p.2}

noncomputable def rate (p : Parameter) (z : ℝ) := Real.exp (p.1 + p.2*z)

noncomputable def mass (p : Parameter) := MixedPoisson.mass (gaussianReal 0 1) (rate p)

noncomputable def law (p : Parameter) := MixedPoisson.law (gaussianReal 0 1) (rate p)

theorem measurable_rate (p : Parameter) : Measurable (rate p) := by
  unfold rate
  fun_prop

theorem rate_pos (p : Parameter) : ∀ᵐ z ∂gaussianReal 0 1, 0 < rate p z :=
  ae_of_all _ fun _ ↦ Real.exp_pos _

theorem mass_pos (p : Parameter) (k : ℕ) : 0 < mass p k :=
  MixedPoisson.mass_pos (measurable_rate p) (rate_pos p) k

theorem mass_le_one (p : Parameter) (k : ℕ) : mass p k ≤ 1 :=
  MixedPoisson.mass_le_one (measurable_rate p) (rate_pos p) k

instance (p : Parameter) : IsProbabilityMeasure (law p) :=
  MixedPoisson.isProbability (measurable_rate p) (rate_pos p)

theorem singleton (p : Parameter) (k : ℕ) : (law p).real {k} = mass p k :=
  MixedPoisson.singleton (measurable_rate p) (rate_pos p) k

@[simp] theorem mass_zero_scale (μ : ℝ) (k : ℕ) :
    mass (μ,0) k = pmf (Real.exp μ) k := by
  simp [mass, MixedPoisson.mass, rate]

theorem law_zero_scale (μ : ℝ) : law (μ,0) = poissonMeasure (Real.exp μ).toNNReal := by
  apply Measure.ext_of_singleton
  intro k
  rw [law, MixedPoisson.law, Measure.sum_smul_dirac_singleton, poissonMeasure_singleton,
    Real.coe_toNNReal _ (Real.exp_pos _).le]
  exact congrArg ENNReal.ofReal (mass_zero_scale μ k)

noncomputable def logLikelihood (x : ℕ → ℕ) (n : ℕ) (p : Parameter) :=
  ∑ i ∈ Finset.range n, Real.log (mass p (x i))

theorem strict_poisson {n : ℕ} (hn : 0 < n) {x : ℕ → ℕ}
    {m : ℝ} (hm : 0 < m) (hmx : ∑ i ∈ Finset.range n, (x i : ℝ) = n * m)
    {μ : ℝ} (hne : μ ≠ Real.log m) :
    logLikelihood x n (μ,0) < logLikelihood x n (Real.log m, 0) := by
  have h (t : ℝ) : logLikelihood x n (t,0) =
      -(n:ℝ) * Real.exp t + (n*m)*t - ∑ i ∈ Finset.range n, Real.log ((x i).factorial : ℝ) := by
    unfold logLikelihood
    have he (k : ℕ) : Real.log (mass (t,0) k) =
        -Real.exp t + k*t - Real.log (k.factorial : ℝ) := by
      rw [mass_zero_scale, pmf, Real.log_div (by positivity) (by positivity),
        Real.log_mul (by positivity) (by positivity), Real.log_pow, Real.log_exp, Real.log_exp]
    simp_rw [he]
    rw [Finset.sum_sub_distrib, Finset.sum_add_distrib, ← Finset.sum_mul, hmx]
    simp
  rw [h, h, Real.exp_log hm]
  have ha := Real.add_one_lt_exp (sub_ne_zero.mpr hne)
  rw [Real.exp_sub, Real.exp_log hm, lt_div_iff₀ hm] at ha
  linarith [mul_lt_mul_of_pos_left ha (show (0:ℝ)<n by positivity)]

private theorem gaussian_ne (a : ℝ) : ∀ᵐ z ∂gaussianReal 0 1, z ≠ a := by
  let _ : NullSingletonClass (gaussianReal 0 1) := nullSingletonClass_gaussianReal one_ne_zero
  rw [ae_iff]
  simp

/-- The sample mean Poisson member strictly beats every other parameter
on a positive sample supported on two adjacent counts or one count. -/
theorem adjacent_strict {n k : ℕ} (hn : 0 < n) {x : ℕ → ℕ}
    (hx : ∀ i < n, x i = k ∨ x i = k + 1)
    {m : ℝ} (hm : 0 < m) (hmx : ∑ i ∈ Finset.range n, (x i : ℝ) = n * m)
    {p : Parameter} (hne : p ≠ (Real.log m, 0)) :
    logLikelihood x n p < logLikelihood x n (Real.log m, 0) := by
  obtain ⟨μ,s⟩ := p
  by_cases hs : s = 0
  · subst s
    exact strict_poisson hn hm hmx (by simpa using hne)
  · have hne' : ∀ᵐ z ∂gaussianReal 0 1, rate (μ,s) z ≠ m := by
      filter_upwards [gaussian_ne ((Real.log m - μ)/s)] with z hz
      intro he
      have hh := congrArg Real.log he
      simp [rate] at hh
      exact hz ((eq_div_iff hs).mpr (by linarith))
    have h := adjacent_logLikelihood hn hx hm hmx (measurable_rate (μ,s)) (rate_pos _) hne'
    unfold logLikelihood
    simp_rw [mass_zero_scale, Real.exp_log hm]
    exact h

theorem zero_strict {n : ℕ} (hn : 0 < n) {x : ℕ → ℕ} (hx : ∀ i < n, x i = 0)
    (p : Parameter) : logLikelihood x n p < logLikelihood x n (p.1 - 1,p.2) := by
  have h : mass p 0 < mass (p.1 - 1,p.2) 0 := by
    apply integral_strict (integrable_pmf (measurable_rate _) (rate_pos _) 0)
      (integrable_pmf (measurable_rate _) (rate_pos _) 0)
    apply ae_of_all
    intro z
    simp only [pmf, pow_zero, Nat.factorial_zero, Nat.cast_one, div_one, mul_one,
      Real.exp_lt_exp, neg_lt_neg_iff, rate]
    linarith
  apply Finset.sum_lt_sum_of_nonempty (Finset.nonempty_range_iff.mpr hn.ne')
  intro i hi
  rw [hx i (Finset.mem_range.mp hi)]
  exact Real.log_lt_log (mass_pos p 0) h

theorem zero_no_max {n : ℕ} (hn : 0 < n) {x : ℕ → ℕ} (hx : ∀ i < n, x i = 0)
    {D : Set Parameter} (hD : ∀ p ∈ D, (p.1 - 1, p.2) ∈ D) :
    ¬ ∃ p ∈ D, IsMaxOn (logLikelihood x n) D p := by
  rintro ⟨p,hp,h⟩
  exact (zero_strict hn hx p).not_ge (h (hD p hp))

theorem continuous_mass (k : ℕ) : Continuous (fun p ↦ mass p k) := by
  apply continuous_of_dominated (F := fun p z ↦ pmf (rate p z) k)
    (fun p ↦ (integrable_pmf (measurable_rate p) (rate_pos p) k).aestronglyMeasurable)
    _ (integrable_const (1:ℝ))
  · apply ae_of_all
    intro z
    exact (continuous_pmf k).comp (show Continuous (fun p ↦ rate p z) by unfold rate; fun_prop)
  · intro p
    filter_upwards [rate_pos p] with z hz
    rw [Real.norm_of_nonneg (pmf_pos hz k).le]
    exact pmf_le_one hz.le k

theorem continuous_logLikelihood (x : ℕ → ℕ) (n : ℕ) : Continuous (logLikelihood x n) :=
  continuous_finsetSum _ fun i _ ↦ (continuous_mass _).log fun p ↦ (mass_pos p (x i)).ne'


private theorem direction_ne {a : Parameter} (ha : ‖a‖ = 1) :
    ∀ᵐ z ∂gaussianReal 0 1, a.1 + a.2*z ≠ 0 := by
  by_cases h : a.2 = 0
  · have h₁ : a.1 ≠ 0 := by
      intro he
      have he' : a = 0 := Prod.ext he h
      simp [he'] at ha
    exact ae_of_all _ fun z ↦ by simp [h,h₁]
  · filter_upwards [gaussian_ne (-a.1/a.2)] with z hz
    exact fun he ↦ hz ((eq_div_iff h).mpr (by linarith))

/-- Along any escaping sequence with convergent directions, a fixed
positive count loses all its mass. Only one Gaussian input could avoid
escape in log intensity, and a singleton has probability zero. -/
theorem escape {k : ℕ} (hk : 0 < k) {p : ℕ → Parameter}
    (hp : Tendsto (fun j ↦ ‖p j‖) atTop atTop) {a : Parameter} (ha : ‖a‖ = 1)
    (hd : Tendsto (fun j ↦ ‖p j‖⁻¹ • p j) atTop (𝓝 a)) :
    Tendsto (fun j ↦ mass (p j) k) atTop (𝓝 0) := by
  have he : ∀ᵐ z ∂gaussianReal 0 1, Tendsto (fun j ↦ pmf (rate (p j) z) k) atTop (𝓝 0) := by
    filter_upwards [direction_ne ha] with z hz
    let u (j : ℕ) := (p j).1 + (p j).2*z
    have hv : Tendsto (fun j ↦ ‖p j‖⁻¹ * u j) atTop (𝓝 (a.1 + a.2*z)) := by
      convert ((continuous_fst.tendsto a).comp hd).add
        (((continuous_snd.tendsto a).comp hd).mul_const z) using 1
      funext j
      change _ = ‖p j‖⁻¹ * (p j).1 + ‖p j‖⁻¹ * (p j).2*z
      unfold u
      ring
    have he : (fun j ↦ ‖p j‖ * (‖p j‖⁻¹ * u j)) =ᶠ[atTop] u := by
      filter_upwards [hp.eventually (eventually_gt_atTop 0)] with j hj
      exact mul_inv_cancel_left₀ hj.ne' _
    rcases hz.lt_or_gt with h|h
    · have hl : Tendsto (fun j ↦ rate (p j) z) atTop (𝓝 0) :=
        Real.tendsto_exp_atBot.comp ((hp.atTop_mul_neg h hv).congr' he)
      have hh := ((continuous_pmf k).tendsto 0).comp hl
      simpa [Function.comp_def,pmf,hk.ne'] using hh
    · have hl : Tendsto (fun j ↦ rate (p j) z) atTop atTop :=
        Real.tendsto_exp_atTop.comp ((hp.atTop_mul_pos h hv).congr' he)
      have hh := ((Real.tendsto_pow_mul_exp_neg_atTop_nhds_zero k).comp hl).div_const
        (k.factorial:ℝ)
      simpa [Function.comp_def,pmf,mul_comm] using hh
  have h := tendsto_integral_of_dominated_convergence (μ := gaussianReal 0 1)
    (F := fun j z ↦ pmf (rate (p j) z) k) (f := fun _ ↦ (0 : ℝ)) (fun _ ↦ 1)
    (fun j ↦ (integrable_pmf (measurable_rate _) (rate_pos _) k).aestronglyMeasurable)
    (integrable_const (1:ℝ)) (fun j ↦ (rate_pos _).mono fun _ hz ↦ by
      rw [Real.norm_of_nonneg (pmf_pos hz k).le]
      exact pmf_le_one hz.le k) he
  simp only [integral_zero] at h
  exact h


theorem compact_mass {k : ℕ} (hk : 0 < k) {c : ℝ} (hc : 0 < c) :
    IsCompact {p | c ≤ mass p k} := by
  apply Metric.isCompact_iff_isClosed_bounded.mpr
  refine ⟨isClosed_le continuous_const (continuous_mass k),?_⟩
  rw [isBounded_iff_forall_norm_le]
  by_contra! h
  choose p hpc hp using fun j : ℕ ↦ h (j+1)
  have he : Tendsto (fun j ↦ ‖p j‖) atTop atTop :=
    tendsto_atTop_mono (fun j ↦ (by linarith [hp j] : (j:ℝ) ≤ ‖p j‖))
      tendsto_natCast_atTop_atTop
  let v (j : ℕ) := ‖p j‖⁻¹ • p j
  have hv (j : ℕ) : v j ∈ Metric.sphere (0:Parameter) 1 := by
    have hp' : 0 < ‖p j‖ := (by positivity : (0:ℝ)<j+1).trans (hp j)
    rw [Metric.mem_sphere, dist_zero_right]
    exact norm_smul_inv_norm (𝕜 := ℝ) (norm_pos_iff.mp hp')
  obtain ⟨a,ha,f,hf,hd⟩ := (isCompact_sphere _ _).tendsto_subseq hv
  rw [Metric.mem_sphere, dist_zero_right] at ha
  have h0 := escape (p := p ∘ f) hk (he.comp hf.tendsto_atTop) ha hd
  exact hc.not_ge (ge_of_tendsto h0 (Eventually.of_forall fun j ↦ hpc (f j)))

/-- Finite attainment for each nonempty closed parameter constraint
whenever there is a positive count. -/
theorem exists_mle {x : ℕ → ℕ} {n : ℕ} {i : ℕ} (hi : i < n) (hx : 0 < x i)
    {D : Set Parameter} (hD : IsClosed D) (hne : D.Nonempty) :
    ∃ p ∈ D, IsMaxOn (logLikelihood x n) D p := by
  obtain ⟨u,hu⟩ := hne
  let f := logLikelihood x n
  have hf : ∀ p, f p ≤ Real.log (mass p (x i)) := by
    intro p
    have h := Finset.single_le_sum (f := fun j ↦ -Real.log (mass p (x j)))
      (fun j _ ↦ neg_nonneg.mpr (Real.log_nonpos (mass_pos p (x j)).le (mass_le_one _ _)))
      (Finset.mem_range.mpr hi)
    rwa [Finset.sum_neg_distrib, neg_le_neg_iff] at h
  let K := {p | Real.exp (f u) ≤ mass p (x i)}
  have hK (p : Parameter) (h : f u ≤ f p) : p ∈ K :=
    (Real.exp_le_exp.mpr (h.trans (hf p))).trans_eq (Real.exp_log (mass_pos _ _))
  have hcomp : IsCompact (K ∩ D) :=
    (compact_mass hx (Real.exp_pos _)).inter_right hD
  obtain ⟨p,hp,hmax⟩ := hcomp.exists_isMaxOn ⟨u,hK u le_rfl,hu⟩
    (continuous_logLikelihood x n).continuousOn
  refine ⟨p,hp.2,?_⟩
  intro q hq
  rcases le_total (f u) (f q) with h|h
  · exact hmax (show q ∈ K ∩ D from ⟨hK q h,hq⟩)
  · exact h.trans (hmax (show u ∈ K ∩ D from ⟨hK u le_rfl,hu⟩))

/-- Shifted factorial moments. The index shift directly cancels the
Poisson factorial, so this identity needs no tail approximation. -/
theorem factorialMoment (p : Parameter) (j : ℕ) :
    HasSum (fun k ↦ ((k+j).factorial : ℝ)/k.factorial * mass p (k+j))
      (Real.exp (j*p.1 + (j*p.2)^2/2)) := by
  let P := gaussianReal 0 1
  let g (k : ℕ) (z : ℝ) := rate p z ^ j * pmf (rate p z) k
  let f (z : ℝ) := rate p z ^ j
  have he : ∫ z, f z ∂P = Real.exp (j*p.1 + (j*p.2)^2/2) := by
    have h (z : ℝ) : f z = Real.exp (j*p.1) * Real.exp ((j*p.2)*z) := by
      dsimp [f,rate]
      rw [← Real.exp_nat_mul, ← Real.exp_add]
      congr 1
      ring
    simp_rw [h]
    rw [integral_const_mul]
    have hmgf := congrFun (mgf_fun_id_gaussianReal (μ := 0) (v := 1)) (j*p.2)
    simp only [mgf, zero_mul, zero_add, NNReal.coe_one, one_mul] at hmgf
    rw [hmgf, ← Real.exp_add]
  have hf : Integrable f P := by
    by_contra h
    rw [integral_undef h] at he
    exact (Real.exp_pos _).ne he
  have hs : ∀ᵐ z ∂P, HasSum (fun k ↦ g k z) (f z) := by
    apply ae_of_all
    intro z
    have h : HasSum (pmf (rate p z)) 1 :=
      hasSum_one_poissonMeasure ⟨rate p z,(Real.exp_pos _).le⟩
    simpa [g,f] using h.mul_left (rate p z ^ j)
  have hid (k : ℕ) (z : ℝ) :
      g k z = ((k+j).factorial : ℝ)/k.factorial * pmf (rate p z) (k+j) := by
    dsimp [g, pmf]
    rw [pow_add]
    field_simp
  have hi (k : ℕ) : Integrable (g k) P := by
    rw [funext (hid k)]
    exact (integrable_pmf (measurable_rate p) (rate_pos p) _).const_mul _
  have h := hasSum_integral_of_dominated_convergence (μ := P) (F := g) (f := f)
    g (fun k ↦ (hi k).aestronglyMeasurable)
    (fun k ↦ ae_of_all _ fun z ↦ (Real.norm_of_nonneg
      (show 0 ≤ g k z by dsimp [g,rate,pmf]; positivity)).le)
    (hs.mono fun _ h ↦ h.summable)
    (hf.congr (hs.mono fun _ h ↦ h.tsum_eq.symm)) hs
  rw [he] at h
  simp_rw [hid, integral_const_mul] at h
  exact h

theorem identifiable {p q : Parameter} (hp : p ∈ domain) (hq : q ∈ domain)
    (h : mass p = mass q) : p = q := by
  have hmoment (j : ℕ) : (j:ℝ)*p.1 + (j*p.2)^2/2 = j*q.1 + (j*q.2)^2/2 := by
    have ht := factorialMoment p j
    rw [h] at ht
    exact Real.exp_injective (ht.unique (factorialMoment q j))
  have h1 := hmoment 1
  have h2 := hmoment 2
  norm_num at h1 h2
  have hs : p.2^2 = q.2^2 := by nlinarith
  exact Prod.ext (by linarith) ((sq_eq_sq₀ (show 0 ≤ p.2 from hp) (show 0 ≤ q.2 from hq)).mp hs)


/-- There is a finite set of count probabilities separating the truth
from every parameter outside any given ball, including escaping sequences. -/
theorem finite_separation {p : Parameter} (hp : p ∈ domain) {ε : ℝ} (hε : 0 < ε) :
    ∃ F : Finset ℕ, ∃ δ > (0:ℝ), ∀ q ∈ domain, ε ≤ dist q p →
      ∃ k ∈ F, δ ≤ |mass q k - mass p k| := by
  by_contra! h
  let c := mass p 1 / 2
  have hc : 0 < c := half_pos (mass_pos p 1)
  let d (j : ℕ) := min c (1/((j:ℝ)+1))
  have hd (j : ℕ) : 0 < d j := lt_min hc (by positivity)
  choose q hq hdist hclose using fun j ↦ h (Finset.range (j+2)) (d j) (hd j)
  have hcomp (j : ℕ) : q j ∈ {u | c ≤ mass u 1} := by
    have hl := (abs_lt.mp ((hclose j 1 (Finset.mem_range.mpr (by omega))).trans_le
      (min_le_left _ _))).1
    change c ≤ mass (q j) 1
    dsimp [c] at *
    linarith
  obtain ⟨r,_,f,hf,hr⟩ := (compact_mass (k := 1) one_pos hc).tendsto_subseq hcomp
  have hrd : r ∈ domain :=
    (show IsClosed domain from isClosed_le continuous_const continuous_snd).mem_of_tendsto
      hr (Eventually.of_forall fun j ↦ hq (f j))
  have hfar := ge_of_tendsto (hr.dist (tendsto_const_nhds (x := p)))
    (Eventually.of_forall fun j ↦ hdist (f j))
  have he : mass r = mass p := by
    funext k
    have hconv : Tendsto (fun j ↦ mass (q j) k) atTop (𝓝 (mass p k)) := by
      rw [Metric.tendsto_nhds]
      intro b hb
      filter_upwards [eventually_ge_atTop k,
        tendsto_one_div_add_atTop_nhds_zero_nat.eventually (Iio_mem_nhds hb)] with j hj hj'
      rw [Real.dist_eq]
      exact (hclose j k (Finset.mem_range.mpr (by omega))).trans_le
        ((min_le_right _ _).trans (le_of_lt hj'))
    exact tendsto_nhds_unique (((continuous_mass k).tendsto r).comp hr)
      (hconv.comp hf.tendsto_atTop)
  rw [identifiable hrd hp he, dist_self] at hfar
  exact hε.not_ge hfar

/-- A finite first moment bounds the entropy by comparison to a
geometric mass. -/
theorem integrable_log_mass (p : Parameter) :
    Integrable (fun k ↦ Real.log (mass p k)) (law p) := by
  have hsum : Summable (fun k : ℕ ↦ (k:ℝ) * mass p k) := by
    rw [← summable_nat_add_iff 1]
    have h := (factorialMoment p 1).summable
    apply h.congr
    intro k
    simp only [Nat.factorial_succ, Nat.cast_mul, Nat.cast_add, Nat.cast_one]
    field_simp
  exact MixedPoisson.integrable_log_of_summable (measurable_rate p) (rate_pos p) hsum
end UnivariateML.Poilog
end
