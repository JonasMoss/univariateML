module

public import Asymptotics.Basic.Model
public import Mathlib.Probability.Distributions.Binomial
public import Mathlib.Probability.Distributions.Poisson.PoissonLimitThm
public import UnivariateML.Family.Discrete
import Mathlib.MeasureTheory.Measure.LevyConvergence
import Mathlib.MeasureTheory.Group.IntegralConvolution

set_option linter.style.header false

public section

open MeasureTheory ProbabilityTheory Set Filter Topology
open scoped unitInterval NNReal ENNReal BigOperators

namespace Asymptotics.Lattice

/-- The characteristic function of a binomial law, including endpoint probabilities. -/
theorem binomial_charFun (N : ℕ) (p : I) (t : ℝ) :
    charFun (Bin(ℝ, N, p)) t =
      ((p : ℝ) * Complex.exp ((t : ℂ) * Complex.I) + (1 - (p : ℝ))) ^ N := by
  rw [charFun_apply, integral_map_cast_binomial, add_pow]
  rw [← Nat.range_succ_eq_Iic]
  apply Finset.sum_congr rfl
  intro k hk
  simp only [Real.inner_apply, Complex.real_smul, Complex.ofReal_mul, Complex.ofReal_natCast,
    Complex.ofReal_pow, Complex.ofReal_sub, Complex.ofReal_one, mul_pow, ← Complex.exp_nat_mul]
  ring_nf

/-- Additivity of independent binomial trial counts with common probability. -/
theorem binomial_conv (N M : ℕ) (p : I) :
    binomial N p ∗ binomial M p = binomial (N+M) p := by
  apply (MeasurableEmbedding.natCast (α := ℝ)).map_injective
  rw [← Nat.coe_castAddMonoidHom, Measure.map_conv_addMonoidHom _ (by fun_prop)]
  apply Measure.ext_of_charFun
  funext t
  simp only [charFun_conv]
  change charFun (Bin(ℝ,N,p)) t * charFun (Bin(ℝ,M,p)) t = charFun (Bin(ℝ,N+M,p)) t
  rw [binomial_charFun, binomial_charFun, binomial_charFun, pow_add]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The total of n independent size-m binomials has exactly nm trials. -/
theorem binomial_total_law {m : ℕ} {p : I} (s : IIDSample P (binomial m p)) (n : ℕ) :
    HasLaw (fun ω ↦ ∑ i ∈ Finset.range n, s.obs i ω) (binomial (n*m) p) P := by
  induction n with
  | zero =>
    simp only [Finset.range_zero, Finset.sum_empty, zero_mul, binomial_zero]
    exact ⟨aemeasurable_const, by simp⟩
  | succ n ih =>
    have hind := iIndepFun.indepFun_finset₀ (Finset.range n) {n}
      (by simp) s.independent (fun i ↦ (s.law i).aemeasurable)
    let j : ({n} : Finset ℕ) := ⟨n, by simp⟩
    have hj : Measurable (fun z : (({n} : Finset ℕ) → ℕ) ↦ z j) := measurable_pi_apply j
    have h := hind.comp (φ := fun z : (Finset.range n → ℕ) ↦ ∑ i, z i)
      (ψ := fun z : (({n} : Finset ℕ) → ℕ) ↦ z j)  (by fun_prop) hj
    have hi : IndepFun (fun ω ↦ ∑ i ∈ Finset.range n, s.obs i ω) (s.obs n) P := by
      have he : (fun ω ↦ ∑ i : Finset.range n, s.obs i ω) =
          (fun ω ↦ ∑ i ∈ Finset.range n, s.obs i ω) := by
        funext ω
        exact Finset.sum_coe_sort _ (fun i : ℕ ↦ s.obs i ω)
      change IndepFun (fun ω ↦ ∑ i : Finset.range n, s.obs i ω) (s.obs n) P at h
      rw [he] at h
      exact h
    have hl := hi.hasLaw_add ih (s.law n)
    rw [binomial_conv] at hl
    rw [Nat.succ_mul]
    convert hl using 1
    funext ω
    exact Finset.sum_range_succ _ _

/-- Scaled reduced likelihood maximizer, using the fixed-size theorem. -/
theorem scaled_mle {N k : ℕ} (hN : 0 < N) (hk : k ≤ N) {p : ℝ} (hp : p ∈ Icc 0 1) :
    IsMaxOn (UnivariateML.Discrete.Binomial.likelihood k (N-k)) (Icc 0 1) p ↔
      (N : ℝ) * p = k := by
  have hN' : (0 : ℝ) < N := by exact_mod_cast hN
  have hk' : (k : ℝ) ≤ N := by exact_mod_cast hk
  have he : (k : ℝ) + ((N : ℝ)-k) = N := by ring
  rw [UnivariateML.Discrete.Binomial.fixed_size_mle (Nat.cast_nonneg k)
    (sub_nonneg.mpr hk') (show 0 < (k : ℝ) + ((N : ℝ)-k) by rw [he]; exact hN') p hp, he]
  rw [eq_div_iff hN'.ne', mul_comm]

/-- A valid rare row, clamped only for initial rows with too few trials. -/
noncomputable def rareP (N : ℕ) (h : ℝ≥0) : I :=
  ⟨min 1 ((h : ℝ) / N), le_min zero_le_one (by positivity), min_le_left _ _⟩

theorem rare_mean (m : ℕ) (hm : 0 < m) (h : ℝ≥0) :
    ∀ᶠ n : ℕ in atTop, ((n*m : ℕ) : ℝ) * (rareP (n*m) h : ℝ) = h := by
  obtain ⟨L, hL⟩ := exists_nat_gt (h : ℝ)
  filter_upwards [eventually_ge_atTop L] with n hn
  have hnm : n ≤ n*m := by exact Nat.le_mul_of_pos_right n hm
  have hh : (h : ℝ) < ((n*m : ℕ) : ℝ) := hL.trans_le (by exact_mod_cast hn.trans hnm)
  have hpos : 0 < ((n*m : ℕ) : ℝ) := lt_of_le_of_lt h.coe_nonneg hh
  simp only [rareP]
  rw [min_eq_right ((div_le_one hpos).2 hh.le)]
  field_simp

/-- For every fixed count, the rare binomial mass converges to its Poisson mass. -/
theorem rare_mass_limit (m : ℕ) (hm : 0 < m) (h : ℝ≥0) (k : ℕ) :
    Tendsto (fun n : ℕ ↦ (binomial (n*m) (rareP (n*m) h)).real {k}) atTop
      (𝓝 ((poissonMeasure h).real {k})) := by
  have hmean : Tendsto (fun N : ℕ ↦ (N : ℝ) * (rareP N h : ℝ)) atTop (𝓝 (h : ℝ)) := by
    apply tendsto_const_nhds.congr'
    filter_upwards [rare_mean 1 (by decide) h] with n hn
    simpa using hn.symm
  have ht := (tendsto_choose_mul_pow_of_tendsto_mul_atTop k hmean).comp
    (show Tendsto (fun n : ℕ ↦ n*m) atTop atTop from tendsto_atTop.2 fun b ↦ (eventually_ge_atTop b).mono fun n hn ↦ hn.trans (Nat.le_mul_of_pos_right n hm))
  simpa only [Function.comp_def, binomial_real_singleton, poissonMeasure_real_singleton] using ht

/-- Eventwise form of total variation (no factor of two). -/
def TVBound (μ ν : Measure ℕ) (b : ℝ) : Prop :=
  ∀ S : Set ℕ, |μ.real S - ν.real S| ≤ b

theorem tv_triangle {μ ν ρ : Measure ℕ} {a b : ℝ}
    (h₁ : TVBound μ ν a) (h₂ : TVBound ν ρ b) : TVBound μ ρ (a+b) := by
  intro S
  calc
    _ = |(μ.real S - ν.real S) + (ν.real S - ρ.real S)| := by congr 1; ring
    _ ≤ _ := (abs_add_le _ _).trans (add_le_add (h₁ S) (h₂ S))

private theorem event_integral (μ : Measure ℕ) [IsProbabilityMeasure μ] (S : Set ℕ) :
    (∫ k, S.indicator (fun _ ↦ (1 : ℝ)) k ∂μ) = μ.real S := by
  rw [integral_indicator MeasurableSet.of_discrete, integral_const]
  simp [measureReal_def]

private theorem event_integrable (μ : Measure ℕ) [IsProbabilityMeasure μ] (S : Set ℕ) :
    Integrable (S.indicator (fun _ ↦ (1 : ℝ))) μ :=
  (integrable_const 1).indicator MeasurableSet.of_discrete

private theorem conv_event (μ ν : Measure ℕ) [IsProbabilityMeasure μ] [IsProbabilityMeasure ν]
    (S : Set ℕ) : (μ ∗ ν).real S = ∫ x, ν.real ((fun y ↦ x+y) ⁻¹' S) ∂μ := by
  rw [← event_integral, integral_conv (event_integrable _ S)]
  apply integral_congr_ae
  apply ae_of_all
  intro x
  change (∫ y, S.indicator (fun _ ↦ (1 : ℝ)) (x+y) ∂ν) = ν.real ((fun y ↦ x+y) ⁻¹' S)
  rw [← event_integral]
  congr 1


/-- Convolution by a probability law cannot increase eventwise total variation. -/
theorem tv_conv_left {μ ν : Measure ℕ} [IsProbabilityMeasure μ] [IsProbabilityMeasure ν]
    {b : ℝ} (h : TVBound μ ν b) (ρ : Measure ℕ) [IsProbabilityMeasure ρ] :
    TVBound (ρ ∗ μ) (ρ ∗ ν) b := by
  intro S
  rw [conv_event, conv_event]
  let f (x : ℕ) := μ.real ((fun y ↦ x+y) ⁻¹' S)
  let g (x : ℕ) := ν.real ((fun y ↦ x+y) ⁻¹' S)
  have hf : Integrable f ρ := ⟨Measurable.of_discrete.aestronglyMeasurable,
    HasFiniteIntegral.of_bounded (C := 1) (ae_of_all _ fun x ↦ by
      rw [Real.norm_eq_abs, abs_of_nonneg measureReal_nonneg]
      simpa using (measureReal_mono (μ := μ) (subset_univ ((fun y : ℕ ↦ x+y) ⁻¹' S))) )⟩
  have hg : Integrable g ρ := ⟨Measurable.of_discrete.aestronglyMeasurable,
    HasFiniteIntegral.of_bounded (C := 1) (ae_of_all _ fun x ↦ by
      rw [Real.norm_eq_abs, abs_of_nonneg measureReal_nonneg]
      simpa using (measureReal_mono (μ := ν) (subset_univ ((fun y : ℕ ↦ x+y) ⁻¹' S))) )⟩
  change |(∫ x, f x ∂ρ) - ∫ x, g x ∂ρ| ≤ b
  rw [← integral_sub hf hg, ← Real.norm_eq_abs]
  have hh : ∀ᵐ x ∂ρ, ‖f x - g x‖ ≤ b := ae_of_all _ fun x ↦ by
    simpa [f,g,Real.norm_eq_abs] using h ((fun y : ℕ ↦ x+y) ⁻¹' S)
  simpa using norm_integral_le_of_norm_le_const hh

/-- The one-trial error: all excess Bernoulli mass is concentrated at one. -/
theorem bernoulli_poisson_tv (p : I) :
    TVBound (binomial 1 p) (poissonMeasure (⟨p, p.2.1⟩ : ℝ≥0)) ((p : ℝ)^2) := by
  classical
  let μ := binomial 1 p
  let q : ℝ≥0 := ⟨p, p.2.1⟩
  let ν := poissonMeasure q
  let : IsProbabilityMeasure μ := by dsimp [μ]; infer_instance
  let : IsProbabilityMeasure ν := by dsimp [ν]; infer_instance
  have hp : 0 ≤ (p : ℝ) := p.2.1
  have h0 : μ.real {0} ≤ ν.real {0} := by
    change (binomial 1 p).real {0} ≤ (poissonMeasure q).real {0}
    rw [binomial_real_zero, poissonMeasure_real_singleton]
    simp only [pow_one, pow_zero, mul_one, Nat.factorial_zero, Nat.cast_one, div_one]
    change 1 - (p : ℝ) ≤ Real.exp (-(p : ℝ))
    linarith [Real.add_one_le_exp (-(p : ℝ))]
  have h1 : μ.real {1} - ν.real {1} ≤ (p : ℝ)^2 := by
    change (binomial 1 p).real {1} - (poissonMeasure q).real {1} ≤ (p : ℝ)^2
    rw [binomial_real_self, poissonMeasure_real_singleton]
    simp only [pow_one, Nat.factorial_one, Nat.cast_one, div_one]
    change (p : ℝ) - Real.exp (-(p : ℝ)) * (p : ℝ) ≤ (p : ℝ)^2
    nlinarith [mul_le_mul_of_nonneg_left (Real.add_one_le_exp (-(p : ℝ))) hp]
  have hform (S : Set ℕ) : μ.real S =
      (if 0 ∈ S then μ.real {0} else 0) + (if 1 ∈ S then μ.real {1} else 0) := by
    classical
    rw [← event_integral, integral_binomial]
    rw [show Finset.Iic (1 : ℕ) = {0,1} by decide]
    simp [μ, Set.indicator_apply]
  have hupper (S : Set ℕ) : μ.real S - ν.real S ≤ (p : ℝ)^2 := by
    classical
    rw [hform]
    by_cases hS₀ : 0 ∈ S <;> by_cases hS₁ : 1 ∈ S
    · simp only [ite_eq_left hS₀, ite_eq_left hS₁]
      have hc : ν.real {0} + ν.real {1} ≤ ν.real S := by
        rw [← measureReal_union (by simp : Disjoint ({0} : Set ℕ) {1}) MeasurableSet.of_discrete]
        exact measureReal_mono (union_subset (singleton_subset_iff.mpr hS₀) (singleton_subset_iff.mpr hS₁))
      linarith
    · simp only [ite_eq_left hS₀, ite_eq_right hS₁, add_zero]
      have hc := measureReal_mono (μ := ν) (singleton_subset_iff.mpr hS₀)
      linarith [sq_nonneg (p : ℝ)]
    · simp only [ite_eq_right hS₀, ite_eq_left hS₁, zero_add]
      have hc := measureReal_mono (μ := ν) (singleton_subset_iff.mpr hS₁)
      linarith
    · simp only [ite_eq_right hS₀, ite_eq_right hS₁, add_zero]
      linarith [measureReal_nonneg (μ := ν) (s := S), sq_nonneg (p : ℝ)]
  intro S
  apply abs_le.mpr
  refine ⟨?_, hupper S⟩
  have he := hupper Sᶜ
  rw [probReal_compl_eq_one_sub MeasurableSet.of_discrete,
    probReal_compl_eq_one_sub MeasurableSet.of_discrete] at he
  linarith

/-- Le Cam's bound for N independent Bernoulli trials. -/
theorem le_cam_binomial (N : ℕ) (p : I) :
    TVBound (binomial N p) (poissonMeasure (N • (⟨p, p.2.1⟩ : ℝ≥0))) ((N : ℝ)*(p : ℝ)^2) := by
  induction N with
  | zero =>
    have he : poissonMeasure 0 = Measure.dirac 0 := by
      apply Measure.ext_of_singleton
      intro k
      cases k <;> simp [poissonMeasure_singleton]
    let q : ℝ≥0 := ⟨p, p.2.1⟩
    change TVBound (binomial 0 p) (poissonMeasure ((0 : ℕ) • q)) _
    rw [zero_nsmul]
    change TVBound (binomial 0 p) (poissonMeasure (0 : ℝ≥0)) _
    rw [he, binomial_zero]
    simp [TVBound]
  | succ N ih =>
    let q : ℝ≥0 := ⟨p, p.2.1⟩
    change TVBound (binomial (N+1) p) (poissonMeasure ((N+1) • q)) _
    rw [succ_nsmul, ← poissonMeasure_conv_poissonMeasure, ← binomial_conv]
    have hb : TVBound (binomial 1 p) (poissonMeasure q) ((p : ℝ)^2) := bernoulli_poisson_tv p
    have h₁ := tv_conv_left hb (binomial N p)
    change TVBound (binomial N p) (poissonMeasure (N • q)) _ at ih
    have h₂ := tv_conv_left ih (poissonMeasure q)
    rw [Measure.conv_comm (poissonMeasure q) (binomial N p),
      Measure.conv_comm (poissonMeasure q) (poissonMeasure (N • q))] at h₂
    convert tv_triangle h₁ h₂ using 1
    push_cast
    ring

theorem poisson_dirac_tv (r : ℝ≥0) :
    TVBound (Measure.dirac 0) (poissonMeasure r) (r : ℝ) := by
  have h0 : 1 - (poissonMeasure r).real {0} ≤ (r : ℝ) := by
    rw [poissonMeasure_real_singleton]
    simp
    linarith [Real.add_one_le_exp (-(r : ℝ))]
  intro S
  by_cases hs : 0 ∈ S
  · have hd : (Measure.dirac (0 : ℕ)).real S = 1 := by simp [hs, measureReal_def]
    rw [hd, abs_of_nonneg (by simp)]
    have hh := measureReal_mono (μ := poissonMeasure r) (singleton_subset_iff.mpr hs)
    linarith
  · have hd : (Measure.dirac (0 : ℕ)).real S = 0 := by simp [hs, measureReal_def]
    rw [hd, zero_sub, abs_neg, abs_of_nonneg measureReal_nonneg]
    have hh := measureReal_mono (μ := poissonMeasure r)
      (show S ⊆ ({0} : Set ℕ)ᶜ from fun k hk h0 ↦ hs (by simpa using (mem_singleton_iff.mp h0) ▸ hk))
    rw [probReal_compl_eq_one_sub MeasurableSet.of_discrete] at hh
    linarith

theorem poisson_mean_tv (r s : ℝ≥0) :
    TVBound (poissonMeasure r) (poissonMeasure s) |(r : ℝ) - s| := by
  have haux (a b : ℝ≥0) (hab : a ≤ b) :
      TVBound (poissonMeasure a) (poissonMeasure b) ((b : ℝ)-a) := by
    have h := tv_conv_left (poisson_dirac_tv (b-a)) (poissonMeasure a)
    rw [Measure.conv_dirac_zero, poissonMeasure_conv_poissonMeasure, add_tsub_cancel_of_le hab,
      NNReal.coe_sub hab] at h
    exact h
  rcases le_total r s with h | h
  · rw [abs_of_nonpos (sub_nonpos.mpr (show (r : ℝ) ≤ (s : ℝ) from h))]
    convert haux r s h using 1
    ring
  · rw [abs_of_nonneg (sub_nonneg.mpr (show (s : ℝ) ≤ (r : ℝ) from h))]
    intro S
    rw [abs_sub_comm]
    exact haux s r h S

/-- Le Cam plus the difference between trial mean and target mean. -/
theorem binomial_poisson_tv (N : ℕ) (p : I) (h : ℝ≥0) :
    TVBound (binomial N p) (poissonMeasure h)
      ((N : ℝ)*(p : ℝ)^2 + |(N : ℝ)*(p : ℝ) - h|) := by
  let q : ℝ≥0 := ⟨p, p.2.1⟩
  have h₁ : TVBound (binomial N p) (poissonMeasure (N • q)) _ := le_cam_binomial N p
  have hh := tv_triangle h₁ (poisson_mean_tv (N • q) h)
  have he : ((N • q : ℝ≥0) : ℝ) = (N : ℝ) * (p : ℝ) := by
    rw [nsmul_eq_mul, NNReal.coe_mul, NNReal.coe_natCast]
    rfl
  rw [he] at hh
  exact hh

/-- A single bound for every h in a compact interval, for valid rows. -/
theorem rare_uniform_tv (N : ℕ) (H : ℝ≥0) (hN : 0 < N) (hH : (H : ℝ) ≤ N)
    (h : ℝ≥0) (hh : h ≤ H) :
    TVBound (binomial N (rareP N h)) (poissonMeasure h) ((H : ℝ)^2 / N) := by
  have hp : 0 < (N : ℝ) := by exact_mod_cast hN
  have hle : (h : ℝ) ≤ N := (show (h : ℝ) ≤ (H : ℝ) from hh).trans hH
  have he : (rareP N h : ℝ) = (h : ℝ) / N := by
    exact min_eq_right ((div_le_one hp).2 hle)
  have htv := binomial_poisson_tv N (rareP N h) h
  intro S
  apply (htv S).trans
  rw [he, mul_div_cancel₀ _ hp.ne', sub_self, abs_zero, add_zero]
  have hsq : (h : ℝ)^2 ≤ (H : ℝ)^2 := by gcongr
  rw [show (N : ℝ) * ((h : ℝ) / N)^2 = (h : ℝ)^2 / N by field_simp]
  gcongr

/-- Event probabilities converge for every set of counts, not just singletons. -/
theorem rare_event_limit (m : ℕ) (hm : 0 < m) (h : ℝ≥0) (S : Set ℕ) :
    Tendsto (fun n : ℕ ↦ (binomial (n*m) (rareP (n*m) h)).real S) atTop
      (𝓝 ((poissonMeasure h).real S)) := by
  apply tendsto_iff_dist_tendsto_zero.mpr
  apply squeeze_zero' (Eventually.of_forall fun _ ↦ dist_nonneg) ?_
    (show Tendsto (fun n : ℕ ↦ (h : ℝ)^2 / (n : ℝ)) atTop (𝓝 0) from
      tendsto_const_nhds.div_atTop tendsto_natCast_atTop_atTop)
  obtain ⟨L, hL⟩ := exists_nat_gt (h : ℝ)
  filter_upwards [eventually_ge_atTop L] with n hn
  have hnm : n ≤ n*m := Nat.le_mul_of_pos_right n hm
  have hn' : (h : ℝ) < n := hL.trans_le (by exact_mod_cast hn)
  have hp : 0 < n := by exact_mod_cast lt_of_le_of_lt h.coe_nonneg hn'
  rw [Real.dist_eq]
  have hb := rare_uniform_tv (n*m) h (Nat.mul_pos hp hm)
    (hn'.le.trans (by exact_mod_cast hnm)) h le_rfl S
  exact hb.trans (by gcongr)

/-- Weak convergence of the total count, including the zero intensity. -/
theorem rare_count_limit {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    (m : ℕ) (hm : 0 < m) (h : ℝ≥0)
    (s : ∀ n, IIDSample (P n) (binomial m (rareP (n*m) h))) :
    TendstoInDistribution (fun n ω ↦ ∑ i ∈ Finset.range n, (s n).obs i ω)
      atTop id P (poissonMeasure h) := by
  have hl (n : ℕ) := binomial_total_law (s n) n
  refine ⟨fun n ↦ (hl n).aemeasurable, aemeasurable_id, ?_⟩
  apply tendsto_of_forall_isClosed_limsup_real_le'
  intro S hS
  change limsup (fun n ↦ ((P n).map (fun ω ↦ ∑ i ∈ Finset.range n, (s n).obs i ω)).real S)
    atTop ≤ ((poissonMeasure h).map id).real S
  simp only [fun n ↦ (hl n).map_eq, Measure.map_id]
  exact (rare_event_limit m hm h S).limsup_eq.le

open UnivariateML.Discrete.Binomial in
/-- The reduced likelihood agrees with the power likelihood even at zero and one. -/
theorem reduced_eq_power (k f : ℕ) (p : ℝ) (hp : p ∈ Icc 0 1) :
    likelihood k f p = p^k * (1-p)^f := by
  rcases hp.1.eq_or_lt with h0 | h0
  · subst p
    cases k <;> simp [likelihood] <;> positivity
  rcases hp.2.eq_or_lt with h1 | h1
  · subst p
    cases f <;> simp [likelihood] <;> positivity
  have hp1 : 0 < 1-p := sub_pos.mpr h1
  rw [likelihood, ite_eq_right (by aesop), Real.exp_add, Real.exp_nat_mul, Real.exp_nat_mul, Real.exp_log h0, Real.exp_log hp1]

open UnivariateML.Discrete.Binomial in
/-- The actual product of binomial masses has the same unique maximizer. -/
theorem sample_scaled_mle {n m : ℕ} (x : Fin n → ℕ) (hn : 0 < n*m)
    (hx : ∀ i, x i ≤ m) (p : ℝ) (hp : p ∈ Icc 0 1) :
    IsMaxOn (sampleLikelihood x m) (Icc 0 1) p ↔
      ((n*m : ℕ) : ℝ) * p = (∑ i, x i : ℕ) := by
  let k : ℕ := ∑ i, x i
  let f : ℕ := ∑ i : Fin n, (m-x i)
  let C : ℝ := ∏ i, (m.choose (x i) : ℝ)
  have hk : k ≤ n*m := by
    unfold k
    simpa using Finset.sum_le_sum (fun i (_ : i ∈ Finset.univ) ↦ hx i)
  have hf : f = n*m-k := by
    unfold f k
    rw [Finset.sum_tsub_distrib _ (fun i _ ↦ hx i)]
    simp
  have hc : 0 < C := Finset.prod_pos (fun i _ ↦ by exact_mod_cast Nat.choose_pos (hx i))
  have he (q : ℝ) (hq : q ∈ Icc 0 1) :
      sampleLikelihood x m q = C * likelihood k ((n*m : ℕ) - (k : ℝ)) q := by
    have hcast : (f : ℝ) = ((n*m : ℕ) : ℝ) - (k : ℝ) := by
      rw [hf, Nat.cast_sub hk]
    rw [← hcast, reduced_eq_power k f q hq]
    unfold sampleLikelihood C k f
    simp only [Finset.prod_mul_distrib, Finset.prod_pow_eq_pow_sum]
    ring
  rw [← scaled_mle hn hk hp]
  constructor
  · intro hm q hq
    have hh := hm hq
    change sampleLikelihood x m q ≤ sampleLikelihood x m p at hh
    rw [he q hq, he p hp] at hh
    exact le_of_mul_le_mul_left hh hc
  · intro hm q hq
    change sampleLikelihood x m q ≤ sampleLikelihood x m p
    rw [he q hq, he p hp]
    exact mul_le_mul_of_nonneg_left (hm hq) hc.le

/-- The count-based estimator divided by the total number of trials. -/
noncomputable def countEstimate (N k : ℕ) : ℝ := (k : ℝ) / N

theorem scaled_estimate_limit {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    (m : ℕ) (hm : 0 < m) (h : ℝ≥0)
    (s : ∀ n, IIDSample (P n) (binomial m (rareP (n*m) h))) :
    TendstoInDistribution (fun n ω ↦ ((n*m : ℕ) : ℝ) *
      countEstimate (n*m) (∑ i ∈ Finset.range n, (s n).obs i ω))
      atTop (fun k : ℕ ↦ (k : ℝ)) P (poissonMeasure h) := by
  have ht := (rare_count_limit m hm h s).continuous_comp
    (g := fun k : ℕ ↦ (k : ℝ)) continuous_of_discreteTopology
  apply ht.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun k ↦ rfl)
  cases n with
  | zero => simp [countEstimate]
  | succ n =>
    have hn : (( (n+1)*m : ℕ) : ℝ) ≠ 0 := by exact_mod_cast (Nat.mul_pos (Nat.succ_pos n) hm).ne'
    change (↑(∑ i ∈ Finset.range (n+1), (s (n+1)).obs i ω) : ℝ) = _
    unfold countEstimate
    field_simp

/-- Finite trial plug-in Wald inclusion event. -/
noncomputable def waldCountEvent (N : ℕ) (p z : ℝ) : Set ℕ :=
  {k | |countEstimate N k - p| ≤ z * Real.sqrt
    (countEstimate N k * (1-countEstimate N k) / N)}

noncomputable def rareWaldCoverage (m : ℕ) (h : ℝ≥0) (z : ℝ) (n : ℕ) : ℝ :=
  (binomial (n*m) (rareP (n*m) h)).real (waldCountEvent (n*m) (rareP (n*m) h) z)

/-- At positive trial probability the zero count cannot cover the truth. -/
theorem wald_excludes_zero (N : ℕ) {p : ℝ} (hp : 0 < p) (z : ℝ) :
    0 ∉ waldCountEvent N p z := by
  simp [waldCountEvent, countEstimate, abs_of_pos hp, not_le.mpr hp]

/-- A limsup bound avoids assuming convergence at discrete Wald ties. -/
theorem wald_coverage_limsup (m : ℕ) (hm : 0 < m) (h : ℝ≥0) (hh : 0 < h) (z : ℝ) :
    limsup (rareWaldCoverage m h z) atTop ≤ 1 - Real.exp (-(h : ℝ)) := by
  have hv := rare_event_limit m hm h ({0}ᶜ : Set ℕ)
  have hl : (poissonMeasure h).real ({0}ᶜ : Set ℕ) = 1 - Real.exp (-(h : ℝ)) := by
    rw [probReal_compl_eq_one_sub MeasurableSet.of_discrete, poissonMeasure_real_singleton]
    simp
  rw [← hl, ← hv.limsup_eq]
  apply limsup_le_limsup
  · filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    have hp : 0 < (rareP (n*m) h : ℝ) := by
      unfold rareP
      exact lt_min zero_lt_one (div_pos hh (by exact_mod_cast Nat.mul_pos hn hm))
    apply measureReal_mono (h₂ := measure_ne_top _ _)
    intro k hk he
    exact wald_excludes_zero _ hp z ((mem_singleton_iff.mp he) ▸ hk)
  · exact isCoboundedUnder_le_of_le atTop (x := 0) (fun _ ↦ measureReal_nonneg)
  · refine ⟨1, ?_⟩
    change ∀ᶠ n : ℕ in atTop, (binomial (n*m) (rareP (n*m) h)).real ({0}ᶜ : Set ℕ) ≤ 1
    exact Eventually.of_forall fun n ↦ by simp

/-- In every positive neighborhood of zero there are intensities with
arbitrarily small limiting upper coverage; this is stronger than a limit
of infima as the neighborhood shrinks. -/
theorem wald_arbitrarily_small (m : ℕ) (hm : 0 < m) (z ε η : ℝ)
    (hε : 0 < ε) (hη : 0 < η) :
    ∃ h : ℝ≥0, 0 < h ∧ (h : ℝ) < ε ∧
      limsup (rareWaldCoverage m h z) atTop < η := by
  let h : ℝ≥0 := ⟨min (ε/2) (η/2), le_min (by positivity) (by positivity)⟩
  have hp : 0 < h := lt_min (by positivity) (by positivity)
  refine ⟨h, hp, ?_, ?_⟩
  · exact (min_le_left _ _).trans_lt (by linarith)
  · apply (wald_coverage_limsup m hm h hp z).trans_lt
    have hb : (h : ℝ) ≤ η/2 := min_le_right _ _
    linarith [Real.add_one_le_exp (-(h : ℝ))]

/-- On supported data, the count estimate is the actual fixed-size MLE
almost surely, not merely an estimate based on the limiting experiment. -/
theorem countEstimate_is_mle {m n : ℕ} {p : I}
    (s : IIDSample P (binomial m p)) (hn : 0 < n*m) :
    ∀ᵐ ω ∂P,
      let q := countEstimate (n*m) (∑ i : Fin n, s.obs i ω)
      q ∈ Icc 0 1 ∧
        IsMaxOn (UnivariateML.Discrete.Binomial.sampleLikelihood
          (fun i : Fin n ↦ s.obs i ω) m) (Icc 0 1) q := by
  have hs : ∀ᵐ ω ∂P, ∀ i : ℕ, s.obs i ω ≤ m :=
    ae_all_iff.mpr fun i ↦ ae_le_of_hasLaw_binomial (s.law i)
  filter_upwards [hs] with ω hω
  dsimp only
  let k : ℕ := ∑ i : Fin n, s.obs i ω
  have hk : k ≤ n*m := by
    unfold k
    simpa using Finset.sum_le_sum (fun i : Fin n ↦ fun (_ : i ∈ Finset.univ) ↦ hω i)
  have hN : (0 : ℝ) < (n*m : ℕ) := by exact_mod_cast hn
  have hq : countEstimate (n*m) k ∈ Icc 0 1 :=
    ⟨by unfold countEstimate; positivity,
      (div_le_one hN).2 (by exact_mod_cast hk)⟩
  refine ⟨hq, (sample_scaled_mle (fun i : Fin n ↦ s.obs i ω) hn (fun i ↦ hω i) _ hq).2 ?_⟩
  change ((n*m : ℕ) : ℝ) * countEstimate (n*m) k = k
  unfold countEstimate
  field_simp

/-- The infimum over every right neighborhood of zero is already zero. -/
theorem wald_infimum_zero (m : ℕ) (hm : 0 < m) (z ε : ℝ) (hε : 0 < ε) :
    sInf {c : ℝ | ∃ h : ℝ≥0, 0 < h ∧ (h : ℝ) < ε ∧
      c = limsup (rareWaldCoverage m h z) atTop} = 0 := by
  let C := {c : ℝ | ∃ h : ℝ≥0, 0 < h ∧ (h : ℝ) < ε ∧
      c = limsup (rareWaldCoverage m h z) atTop}
  have hpos : ∀ c ∈ C, 0 ≤ c := by
    rintro c ⟨h,hh,he,rfl⟩
    apply le_limsup_of_frequently_le (u := rareWaldCoverage m h z) (Frequently.of_forall fun n ↦ measureReal_nonneg) (hu_le := ?_)
    refine ⟨1, ?_⟩
    change ∀ᶠ n : ℕ in atTop, rareWaldCoverage m h z n ≤ 1
    exact Eventually.of_forall fun n ↦ by unfold rareWaldCoverage; simp
  have hb : BddBelow C := ⟨0,hpos⟩
  have hne : C.Nonempty := by
    obtain ⟨h,hh,he,_⟩ := wald_arbitrarily_small m hm z ε 1 hε zero_lt_one
    exact ⟨_, h,hh,he,rfl⟩
  apply le_antisymm
  · by_contra! hp
    obtain ⟨h,hh,he,hl⟩ := wald_arbitrarily_small m hm z ε (sInf C) hε hp
    exact (not_lt_of_ge (csInf_le hb ⟨h,hh,he,rfl⟩)) hl
  · exact le_csInf hne hpos

end Asymptotics.Lattice

end
