module

public import Asymptotics.ExpFamily.Families.Nbinom
public import Asymptotics.Convex.Gaussian
import all Asymptotics.ExpFamily.Families.Nbinom
import Mathlib.Analysis.Convex.SpecificFunctions.Basic
import Mathlib.Analysis.Convex.Deriv
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.MeasureTheory.Integral.Bochner.SumMeasure
import Asymptotics.Basic.Empirical
import Asymptotics.Monotone.Crossings

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal

namespace Asymptotics.NbinomHeldProb

noncomputable def logMass (p : ℝ) (k : ℕ) (r : ℝ) : ℝ :=
  (∑ j ∈ Finset.range k, Real.log (r+j)) + r * Real.log p +
    k * Real.log (1-p) - Real.log k.factorial

theorem logMass_concave (p : ℝ) (k : ℕ) :
    ConcaveOn ℝ (Ioi 0) (logMass p k) := by
  have h (j : ℕ) : ConcaveOn ℝ (Ioi 0) (fun r : ℝ ↦ Real.log (r+j)) :=
    (strictConcaveOn_log_Ioi.concaveOn.comp_affineMap
      (AffineMap.id ℝ ℝ + AffineMap.const ℝ ℝ (j : ℝ))).subset
      (fun r hr ↦ show 0 < r+j from add_pos_of_pos_of_nonneg hr (Nat.cast_nonneg j)) (convex_Ioi 0)
  have hs (s : Finset ℕ) : ConcaveOn ℝ (Ioi 0) (fun r : ℝ ↦ ∑ j ∈ s, Real.log (r+j)) := by
    classical
    induction s using Finset.induction_on with
    | empty => simpa using (concaveOn_const (c := (0 : ℝ)) (convex_Ioi (0 : ℝ)))
    | insert j s hj ih =>
      simpa [Finset.sum_insert hj, Pi.add_def] using (h j).add ih
  have ha : ConcaveOn ℝ (Ioi 0) (fun r : ℝ ↦ r * Real.log p) :=
    (LinearMap.mulRight ℝ (Real.log p)).concaveOn (convex_Ioi 0)
  apply ((((hs (Finset.range k)).add ha).add_const (k * Real.log (1-p))).add_const (-Real.log k.factorial)).congr
  intro r _
  simp [logMass, Pi.add_def, sub_eq_add_neg]

theorem logMass_derivative (p : ℝ) (k : ℕ) {r : ℝ} (hr : 0 < r) :
    HasDerivAt (logMass p k) ((∑ j ∈ Finset.range k, (r+(j:ℝ))⁻¹) + Real.log p) r := by
  have h (j : ℕ) : HasDerivAt (fun r : ℝ ↦ Real.log (r+j)) (r+(j:ℝ))⁻¹ r := by
    simpa using ((hasDerivAt_id r).add_const (j:ℝ)).log (by positivity : r+(j:ℝ) ≠ 0)
  unfold logMass
  simpa only [one_mul, Pi.add_apply, id_eq] using (((HasDerivAt.fun_sum (u := Finset.range k) (fun j _ ↦ h j)).add
    ((hasDerivAt_id r).mul_const (Real.log p))).add_const
      (k * Real.log (1-p))).sub_const (Real.log k.factorial)

theorem logMass_second (p : ℝ) (k : ℕ) {r : ℝ} (hr : 0 < r) :
    deriv (deriv (logMass p k)) r = -(∑ j ∈ Finset.range k, (r+(j:ℝ))^(-2 : ℤ)) := by
  have he : deriv (logMass p k) =ᶠ[𝓝 r]
      fun s ↦ (∑ j ∈ Finset.range k, (s+(j:ℝ))⁻¹) + Real.log p := by
    filter_upwards [Ioi_mem_nhds hr] with s hs
    exact (logMass_derivative p k hs).deriv
  rw [he.deriv_eq]
  have h (j : ℕ) : HasDerivAt (fun s : ℝ ↦ (s+j)⁻¹) (-(r+(j:ℝ))^(-2 : ℤ)) r := by
    convert ((hasDerivAt_id r).add_const (j:ℝ)).inv (by positivity : r+(j:ℝ) ≠ 0) using 1
    · rfl
    · norm_num [zpow_neg, div_eq_mul_inv]
  simpa [Finset.sum_neg_distrib] using ((HasDerivAt.fun_sum (u := Finset.range k) (fun j _ ↦ h j)).add_const (Real.log p)).deriv

theorem logMass_strictConcave (p : ℝ) {k : ℕ} (hk : 0 < k) :
    StrictConcaveOn ℝ (Ioi 0) (logMass p k) := by
  apply strictConcaveOn_of_deriv2_neg' (convex_Ioi 0)
    (fun r hr ↦ (logMass_derivative p k hr).continuousAt.continuousWithinAt)
  intro r hr
  change deriv (deriv (logMass p k)) r < 0
  rw [logMass_second p k hr]
  apply neg_neg_of_pos
  exact Finset.sum_pos (fun j _ ↦ zpow_pos (add_pos_of_pos_of_nonneg hr (Nat.cast_nonneg j)) _) ⟨0, Finset.mem_range.mpr hk⟩

theorem sample_strictConcave (p : ℝ) {n : ℕ} (x : Fin n → ℕ)
    (hx : ∃ i, 0 < x i) :
    StrictConcaveOn ℝ (Ioi 0) (fun r ↦ ∑ i, logMass p (x i) r) := by
  classical
  obtain ⟨i, hi⟩ := hx
  have hc (s : Finset (Fin n)) : ConcaveOn ℝ (Ioi 0)
      (fun r ↦ ∑ j ∈ s, logMass p (x j) r) := by
    induction s using Finset.induction_on with
    | empty => simpa using (concaveOn_const (c := (0:ℝ)) (convex_Ioi (0:ℝ)))
    | insert j s hj ih =>
      simpa [Finset.sum_insert hj, Pi.add_def] using (logMass_concave p (x j)).add ih
  apply ((logMass_strictConcave p hi).add_concaveOn (hc (Finset.univ.erase i))).congr
  intro r _
  change logMass p (x i) r + (∑ j ∈ Finset.univ.erase i, logMass p (x j) r) = _
  rw [add_comm, Finset.sum_erase_add _ _ (Finset.mem_univ i)]

/-- All zero counts have their maximum at size zero, not at probability zero. -/
theorem all_zero_boundary {p : ℝ} (hp : p ∈ Ioo 0 1) {n : ℕ} (hn : 0 < n) :
    StrictAntiOn (fun r : ℝ ↦ n * logMass p 0 r) (Ici 0) := by
  intro x hx y hy hxy
  have hl := Real.log_neg hp.1 hp.2
  simp [logMass]
  exact mul_lt_mul_of_pos_left (mul_lt_mul_of_neg_right hxy hl) (by exact_mod_cast hn)

local notation "V" => EuclideanSpace ℝ (Fin 1)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

noncomputable def law (p r : ℝ) (hr : 0 < r) : Measure ℕ :=
  (ExpFamily.Nbinom.model r hr).law (WithLp.toLp 2 (fun _ ↦ Real.log (1-p)))

theorem law_probability {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r) :
    IsProbabilityMeasure (law p r hr) := by
  apply (ExpFamily.Nbinom.model r hr).isProbabilityMeasure_law
  change Real.log (1-p) < 0
  exact Real.log_neg (by linarith [hp.2]) (by linarith [hp.1])

theorem law_singleton {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r) (k : ℕ) :
    law p r hr {k} = ENNReal.ofReal (Real.exp (logMass p k r)) := by
  have hp0 := hp.1
  have hp1 := hp.2
  let q : V := WithLp.toLp 2 (fun _ ↦ Real.log (1-p))
  have hprob : ExpFamily.Nbinom.prob q = p := by
    change 1 - Real.exp (Real.log (1-p)) = p
    rw [Real.exp_log (sub_pos.mpr hp1)]
    ring
  change (ExpFamily.Nbinom.model r hr).law q {k} = _
  rw [ExpFamily.Model.law, withDensity_apply _ (measurableSet_singleton k), lintegral_singleton]
  change ENNReal.ofReal (Real.exp (⟪ExpFamily.Nbinom.statistic k, q⟫ -
    -(r * Real.log (ExpFamily.Nbinom.prob q)))) *
    (ExpFamily.Nbinom.base r) {k} = _
  rw [ExpFamily.Nbinom.base, withDensity_apply _ (measurableSet_singleton k),
    lintegral_singleton, Measure.count_singleton, mul_one, ExpFamily.Nbinom.statistic_inner, hprob]
  rw [← ENNReal.ofReal_mul (Real.exp_pos _).le, ← Real.exp_log
    (ExpFamily.Nbinom.coefficient_pos hr k), ← Real.exp_add]
  congr 2
  rw [ExpFamily.Nbinom.coefficient_eq, Real.log_div
    (Finset.prod_ne_zero_iff.mpr fun j _ ↦ by positivity) (by positivity),
    Real.log_prod (fun j _ ↦ by positivity)]
  change Real.log (1-p) * k - -(r * Real.log p) +
    ((∑ j ∈ Finset.range k, Real.log (r+j)) - Real.log k.factorial) = _
  unfold logMass
  ring

noncomputable def score (p r : ℝ) (k : ℕ) : V :=
  WithLp.toLp 2 fun _ ↦ (∑ j ∈ Finset.range k, (r+(j:ℝ))⁻¹) + Real.log p

theorem score_measurable (p r : ℝ) : Measurable (score p r) := Measurable.of_discrete

theorem count_memLp {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r) :
    MemLp (fun k : ℕ ↦ (k:ℝ)) 2 (law p r hr) := by
  let q : V := WithLp.toLp 2 (fun _ ↦ Real.log (1-p))
  have hq : q ∈ ExpFamily.Nbinom.naturalDomain := by
    change Real.log (1-p) < 0
    exact Real.log_neg (by linarith [hp.2]) (by linarith [hp.1])
  have hm := ((ExpFamily.Nbinom.model r hr).directional_partition_moments hq
    (ExpFamily.Nbinom.embed 1)).1
  change MemLp (fun k ↦ ⟪ExpFamily.Nbinom.statistic k, ExpFamily.Nbinom.embed 1⟫)
    2 (law p r hr) at hm
  simpa only [ExpFamily.Nbinom.statistic_inner, ExpFamily.Nbinom.embed_apply, one_mul] using hm

theorem score_square_integrable {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r) (v : V) :
    MemLp (fun k ↦ ⟪score p r k, v⟫) 2 (law p r hr) := by
  let := law_probability hp hr
  have hm := ((count_memLp hp hr).mul_const r⁻¹).add
    (memLp_const |Real.log p| : MemLp (fun _ : ℕ ↦ |Real.log p|) 2 (law p r hr))
  apply (hm.mul_const |v 0|).mono' Measurable.of_discrete.aestronglyMeasurable
  filter_upwards with k
  have hs : 0 ≤ ∑ j ∈ Finset.range k, (r+(j:ℝ))⁻¹ :=
    Finset.sum_nonneg fun j _ ↦ by positivity
  have hb : (∑ j ∈ Finset.range k, (r+(j:ℝ))⁻¹) ≤ k*r⁻¹ := by
    calc
      _ ≤ ∑ j ∈ Finset.range k, r⁻¹ :=
        Finset.sum_le_sum fun j _ ↦ (inv_le_inv₀ (by positivity : 0 < r+(j:ℝ)) hr).mpr (by linarith [Nat.cast_nonneg (α := ℝ) j])
      _ = _ := by simp [nsmul_eq_mul]
  simp only [PiLp.inner_apply, Fin.sum_univ_one, RCLike.inner_apply, conj_trivial, score,
    Real.norm_eq_abs, Pi.add_apply]
  rw [abs_mul, mul_comm |v.ofLp 0|]
  exact mul_le_mul_of_nonneg_right ((abs_add_le (∑ j ∈ Finset.range k, (r+(j:ℝ))⁻¹) (Real.log p)).trans (by rw [abs_of_nonneg hs]; linarith))
    (abs_nonneg _)

noncomputable def information (p r : ℝ) (hr : 0 < r) : Matrix (Fin 1) (Fin 1) ℝ :=
  Matrix.diagonal fun _ ↦ ∫ k, ∑ j ∈ Finset.range k, (r+(j:ℝ))^(-2 : ℤ) ∂law p r hr

theorem information_posDef {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r) :
    (information p r hr).PosDef := by
  let := law_probability hp hr
  let f (k : ℕ) := ∑ j ∈ Finset.range k, (r+(j:ℝ))^(-2 : ℤ)
  have hf (k : ℕ) : 0 ≤ f k := Finset.sum_nonneg fun j _ ↦ by positivity
  have hb (k : ℕ) : f k ≤ k * (r⁻¹)^2 := by
    calc
      _ ≤ ∑ j ∈ Finset.range k, (r⁻¹)^2 := by
        apply Finset.sum_le_sum
        intro j _
        have hle : (r+(j:ℝ))⁻¹ ≤ r⁻¹ :=
          (inv_le_inv₀ (by positivity : 0 < r+(j:ℝ)) hr).mpr (by linarith [Nat.cast_nonneg (α := ℝ) j])
        rw [show (r+(j:ℝ))^(-2 : ℤ) = ((r+(j:ℝ))⁻¹)^2 by simp [zpow_neg, inv_pow]]
        exact pow_le_pow_left₀ (by positivity) hle 2
      _ = _ := by simp [nsmul_eq_mul]
  have hm : Integrable f (law p r hr) := by
    apply (((count_memLp hp hr).mul_const ((r⁻¹)^2)).integrable (by norm_num)).mono
      Measurable.of_discrete.aestronglyMeasurable
    filter_upwards with k
    rw [Real.norm_eq_abs, abs_of_nonneg (hf k)]
    exact (hb k).trans (le_abs_self _)
  apply Matrix.posDef_diagonal_iff.mpr
  intro i
  change 0 < ∫ k, f k ∂law p r hr
  rw [integral_pos_iff_support_of_nonneg hf hm]
  have hs : ({1} : Set ℕ) ⊆ Function.support f := by
    intro k hk
    have hk' : k = 1 := hk
    subst k
    simp [f, hr.ne']
  apply lt_of_lt_of_le _ (measure_mono hs)
  rw [law_singleton hp hr]
  exact ENNReal.ofReal_pos.mpr (Real.exp_pos _)

noncomputable def logDensity (p : ℝ) (k : ℕ) (q : V) : ℝ := logMass p k (q 0)

theorem logDensity_concave (p : ℝ) (k : ℕ) :
    ConcaveOn ℝ {q : V | 0 < q 0} (logDensity p k) :=
  (logMass_concave p k).comp_linearMap (EuclideanSpace.proj 0).toLinearMap

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

omit [IsProbabilityMeasure P] in
theorem all_zero_probability {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r)
    (sample : IIDSample P (law p r hr)) (n : ℕ) :
    P {ω | ∀ i < n, sample.obs i ω = 0} =
      (ENNReal.ofReal (Real.exp (r * Real.log p))) ^ n := by
  have h := sample.independent.measure_inter_preimage_eq_mul (Finset.range n)
    (sets := fun _ ↦ ({0} : Set ℕ)) (fun _ _ ↦ measurableSet_singleton 0)
  have he : {ω | ∀ i < n, sample.obs i ω = 0} =
      ⋂ i ∈ Finset.range n, sample.obs i ⁻¹' ({0} : Set ℕ) := by
    ext ω
    simp
  rw [he, h]
  have hm (i : ℕ) : P (sample.obs i ⁻¹' ({0} : Set ℕ)) =
      ENNReal.ofReal (Real.exp (r * Real.log p)) := by
    have hh := (sample.law i).measure_eq (p := fun k ↦ k = 0) (measurableSet_singleton 0)
    change P (sample.obs i ⁻¹' ({0} : Set ℕ)) = law p r hr {0} at hh
    rw [hh, law_singleton hp hr]
    simp [logMass]
  simp_rw [hm]
  simp

omit [IsProbabilityMeasure P] in
theorem all_zero_vanishes {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r)
    (sample : IIDSample P (law p r hr)) :
    Tendsto (fun n ↦ P {ω | ∀ i < n, sample.obs i ω = 0}) atTop (𝓝 0) := by
  simp_rw [all_zero_probability hp hr sample]
  apply ENNReal.tendsto_pow_atTop_nhds_zero_of_lt_one
  rw [← ENNReal.ofReal_one]
  exact (ENNReal.ofReal_lt_ofReal_iff (by norm_num)).mpr
    (Real.exp_lt_one_iff.mpr (mul_neg_of_pos_of_neg hr (Real.log_neg hp.1 hp.2)))

noncomputable def scalarScore (p r : ℝ) (k : ℕ) : ℝ :=
  (∑ j ∈ Finset.range k, (r+(j:ℝ))⁻¹) + Real.log p

noncomputable def curvature (r : ℝ) (k : ℕ) : ℝ :=
  ∑ j ∈ Finset.range k, (r+(j:ℝ))^(-2 : ℤ)

theorem scalarScore_deriv (p : ℝ) (k : ℕ) {r : ℝ} (hr : 0 < r) :
    HasDerivAt (fun s ↦ scalarScore p s k) (-curvature r k) r := by
  have h (j : ℕ) : HasDerivAt (fun s : ℝ ↦ (s+j)⁻¹) (-(r+(j:ℝ))^(-2 : ℤ)) r := by
    convert ((hasDerivAt_id r).add_const (j:ℝ)).inv (by positivity : r+(j:ℝ) ≠ 0) using 1
    · rfl
    · norm_num [zpow_neg, div_eq_mul_inv]
  simpa [scalarScore, curvature, Finset.sum_neg_distrib] using
    (HasDerivAt.fun_sum (u := Finset.range k) (fun j _ ↦ h j)).add_const (Real.log p)

theorem scalarScore_bound (p : ℝ) {r a : ℝ} (ha : 0 < a) (har : a ≤ r) (k : ℕ) :
    |scalarScore p r k| ≤ k*a⁻¹ + |Real.log p| := by
  have hr : 0 < r := ha.trans_le har
  have hs : 0 ≤ ∑ j ∈ Finset.range k, (r+(j:ℝ))⁻¹ :=
    Finset.sum_nonneg fun j _ ↦ by positivity
  have hb : (∑ j ∈ Finset.range k, (r+(j:ℝ))⁻¹) ≤ k*a⁻¹ := by
    calc
      _ ≤ ∑ j ∈ Finset.range k, a⁻¹ :=
        Finset.sum_le_sum fun j _ ↦ (inv_le_inv₀ (by positivity : 0 < r+(j:ℝ)) ha).mpr
          (by linarith [Nat.cast_nonneg (α := ℝ) j])
      _ = _ := by simp [nsmul_eq_mul]
  exact (abs_add_le _ _).trans (by rw [abs_of_nonneg hs]; linarith)

theorem curvature_bound {r a : ℝ} (ha : 0 < a) (har : a ≤ r) (k : ℕ) :
    0 ≤ curvature r k ∧ curvature r k ≤ k*(a⁻¹)^2 := by
  have hr : 0 < r := ha.trans_le har
  refine ⟨Finset.sum_nonneg fun j _ ↦ by positivity, ?_⟩
  calc
    _ ≤ ∑ j ∈ Finset.range k, (a⁻¹)^2 := by
      apply Finset.sum_le_sum
      intro j _
      have hle : (r+(j:ℝ))⁻¹ ≤ a⁻¹ :=
        (inv_le_inv₀ (by positivity : 0 < r+(j:ℝ)) ha).mpr
          (by linarith [Nat.cast_nonneg (α := ℝ) j])
      rw [show (r+(j:ℝ))^(-2 : ℤ) = ((r+(j:ℝ))⁻¹)^2 by simp [zpow_neg, inv_pow]]
      exact pow_le_pow_left₀ (by positivity) hle 2
    _ = _ := by simp [nsmul_eq_mul]

noncomputable def ratio (p R s : ℝ) (k : ℕ) : ℝ :=
  Real.exp (logMass p k s - logMass p k R)

theorem ratio_bound {p R s : ℝ} (hp : p ∈ Ioo 0 1) (hs : 0 < s) (hsR : s ≤ R)
    (k : ℕ) : ratio p R s k ≤ Real.exp (-R * Real.log p) := by
  apply Real.exp_le_exp.mpr
  have hsum : (∑ j ∈ Finset.range k, Real.log (s+j)) ≤
      ∑ j ∈ Finset.range k, Real.log (R+j) :=
    Finset.sum_le_sum fun j _ ↦ Real.log_le_log (by positivity) (by linarith)
  have hl := mul_nonpos_of_nonneg_of_nonpos hs.le (Real.log_neg hp.1 hp.2).le
  unfold logMass
  linarith

theorem ratio_deriv (p R : ℝ) (k : ℕ) {s : ℝ} (hs : 0 < s) :
    HasDerivAt (fun u ↦ ratio p R u k) (ratio p R s k * scalarScore p s k) s := by
  simpa [ratio, scalarScore, mul_comm] using
    ((logMass_derivative p k hs).sub_const (logMass p k R)).exp

theorem weighted_deriv (p R : ℝ) (k : ℕ) {s : ℝ} (hs : 0 < s) :
    HasDerivAt (fun u ↦ ratio p R u k * scalarScore p u k)
      (ratio p R s k * (scalarScore p s k ^ 2 - curvature s k)) s := by
  convert (ratio_deriv p R k hs).mul (scalarScore_deriv p k hs) using 1
  ring

theorem law_ratio {p R s : ℝ} (hp : p ∈ Ioo 0 1) (hR : 0 < R) (hs : 0 < s) :
    law p s hs = (law p R hR).withDensity (fun k ↦ ENNReal.ofReal (ratio p R s k)) := by
  apply Measure.ext_of_singleton
  intro k
  rw [law_singleton hp hs, withDensity_apply _ (measurableSet_singleton k),
    lintegral_singleton, law_singleton hp hR,
    ← ENNReal.ofReal_mul (show 0 ≤ ratio p R s k from (Real.exp_pos _).le)]
  unfold ratio
  rw [← Real.exp_add]
  congr 2
  ring

theorem integral_ratio {p R s : ℝ} (hp : p ∈ Ioo 0 1) (hR : 0 < R) (hs : 0 < s)
    (f : ℕ → ℝ) :
    (∫ k, f k ∂law p s hs) = ∫ k, ratio p R s k * f k ∂law p R hR := by
  rw [law_ratio hp hR hs, integral_withDensity_eq_integral_toReal_smul
    Measurable.of_discrete (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  congr 1
  funext k
  rw [ENNReal.toReal_ofReal (show 0 ≤ ratio p R s k from (Real.exp_pos _).le), smul_eq_mul]

theorem ratio_integral_one {p R s : ℝ} (hp : p ∈ Ioo 0 1) (hR : 0 < R) (hs : 0 < s) :
    (∫ k, ratio p R s k ∂law p R hR) = 1 := by
  let := law_probability hp hs
  have h := integral_ratio hp hR hs (fun _ ↦ (1:ℝ))
  simpa using h.symm

theorem scalarScore_centered {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r) :
    (∫ k, scalarScore p r k ∂law p r hr) = 0 := by
  let R := 2*r
  have hR : 0 < R := by dsimp [R]; positivity
  let a := r/2
  have ha : 0 < a := by dsimp [a]; positivity
  let C := Real.exp (-R * Real.log p)
  let B (k : ℕ) := k*a⁻¹ + |Real.log p|
  let μ := law p R hR
  let := law_probability hp hR
  have hB : MemLp B 2 μ := ((count_memLp hp hR).mul_const a⁻¹).add (memLp_const _)
  have hC : 0 < C := Real.exp_pos _
  have hS : Ioo a R ∈ 𝓝 r := Ioo_mem_nhds (by dsimp [a]; linarith) (by dsimp [R]; linarith)
  have hi : Integrable (ratio p R r) μ := by
    apply (integrable_const C).mono Measurable.of_discrete.aestronglyMeasurable
    filter_upwards with k
    rw [Real.norm_eq_abs, abs_of_pos (show 0 < ratio p R r k from Real.exp_pos _)]
    exact (ratio_bound hp hr (by dsimp [R]; linarith) k).trans (le_abs_self _)
  have hd := (hasDerivAt_integral_of_dominated_loc_of_deriv_le
    (μ := μ) (F := fun s k ↦ ratio p R s k)
    (F' := fun s k ↦ ratio p R s k * scalarScore p s k)
    (bound := fun k ↦ C * B k) hS
    (Eventually.of_forall fun _ ↦ Measurable.of_discrete.aestronglyMeasurable)
    hi Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k s hs ↦ by
      have hs0 : 0 < s := ha.trans hs.1
      rw [Real.norm_eq_abs, abs_mul, abs_of_pos (show 0 < ratio p R s k from Real.exp_pos _)]
      exact mul_le_mul (ratio_bound hp hs0 hs.2.le k) (scalarScore_bound p ha hs.1.le k)
        (abs_nonneg _) hC.le)
    ((hB.integrable (by norm_num)).const_mul C)
    (ae_of_all _ fun k s hs ↦ ratio_deriv p R k (ha.trans hs.1))).2
  have he : (fun s ↦ ∫ k, ratio p R s k ∂μ) =ᶠ[𝓝 r] fun _ ↦ 1 := by
    filter_upwards [Ioi_mem_nhds hr] with s hs
    exact ratio_integral_one hp hR hs
  have hz := hd.congr_of_eventuallyEq he.symm
  rw [integral_ratio hp hR hr]
  exact hz.unique (hasDerivAt_const r (1:ℝ))

theorem weighted_deriv_bound {p R a s : ℝ} (hp : p ∈ Ioo 0 1)
    (ha : 0 < a) (has : a ≤ s) (hsR : s ≤ R) (k : ℕ) :
    ‖ratio p R s k * (scalarScore p s k ^ 2 - curvature s k)‖ ≤
      Real.exp (-R * Real.log p) * ((k*a⁻¹ + |Real.log p|)^2 + k*(a⁻¹)^2) := by
  have hs0 : 0 < s := ha.trans_le has
  rw [Real.norm_eq_abs, abs_mul, abs_of_pos (show 0 < ratio p R s k from Real.exp_pos _)]
  apply mul_le_mul (ratio_bound hp hs0 hsR k) _ (abs_nonneg _) (Real.exp_pos _).le
  have hc := curvature_bound ha has k
  have hb := scalarScore_bound p ha has k
  have hb0 : 0 ≤ (k:ℝ)*a⁻¹ + |Real.log p| := by positivity
  calc
    _ ≤ |scalarScore p s k ^ 2| + |curvature s k| := abs_sub _ _
    _ ≤ _ := by
      rw [abs_of_nonneg (sq_nonneg _), abs_of_nonneg hc.1]
      have hsq := mul_self_le_mul_self (abs_nonneg (scalarScore p s k)) hb
      rw [← pow_two, ← pow_two, sq_abs] at hsq
      exact add_le_add hsq hc.2

theorem scalarScore_second_identity {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r) :
    (∫ k, scalarScore p r k ^ 2 - curvature r k ∂law p r hr) = 0 := by
  let R := 2*r
  have hR : 0 < R := by dsimp [R]; positivity
  let a := r/2
  have ha : 0 < a := by dsimp [a]; positivity
  let C := Real.exp (-R * Real.log p)
  let B (k : ℕ) := k*a⁻¹ + |Real.log p|
  let μ := law p R hR
  let := law_probability hp hR
  have hB : MemLp B 2 μ := ((count_memLp hp hR).mul_const a⁻¹).add (memLp_const _)
  have hC : 0 < C := Real.exp_pos _
  have hS : Ioo a R ∈ 𝓝 r := Ioo_mem_nhds (by dsimp [a]; linarith) (by dsimp [R]; linarith)
  have hi : Integrable (fun k ↦ ratio p R r k * scalarScore p r k) μ := by
    apply ((hB.integrable (by norm_num)).const_mul C).mono Measurable.of_discrete.aestronglyMeasurable
    filter_upwards with k
    rw [Real.norm_eq_abs, abs_mul, abs_of_pos (show 0 < ratio p R r k from Real.exp_pos _)]
    exact (mul_le_mul (ratio_bound hp hr (by dsimp [R]; linarith) k)
      (scalarScore_bound p ha (by dsimp [a]; linarith) k) (abs_nonneg _) hC.le).trans (le_abs_self _)
  have hd := (hasDerivAt_integral_of_dominated_loc_of_deriv_le
    (μ := μ) (F := fun s k ↦ ratio p R s k * scalarScore p s k)
    (F' := fun s k ↦ ratio p R s k * (scalarScore p s k ^ 2 - curvature s k))
    (bound := fun k ↦ C * (B k ^ 2 + k*(a⁻¹)^2)) hS
    (Eventually.of_forall fun _ ↦ Measurable.of_discrete.aestronglyMeasurable)
    hi Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k s hs ↦ weighted_deriv_bound hp ha hs.1.le hs.2.le k)
    ((hB.integrable_sq.add (((count_memLp hp hR).mul_const ((a⁻¹)^2)).integrable
      (by norm_num))).const_mul C)
    (ae_of_all _ fun k s hs ↦ weighted_deriv p R k (ha.trans hs.1))).2
  have he : (fun s ↦ ∫ k, ratio p R s k * scalarScore p s k ∂μ) =ᶠ[𝓝 r] fun _ ↦ 0 := by
    filter_upwards [Ioi_mem_nhds hr] with s hs
    rw [← integral_ratio hp hR hs, scalarScore_centered hp hs]
  have hz := hd.congr_of_eventuallyEq he.symm
  rw [integral_ratio hp hR hr]
  exact hz.unique (hasDerivAt_const r (0:ℝ))

theorem scalarScore_memLp {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r) :
    MemLp (scalarScore p r) 2 (law p r hr) := by
  let := law_probability hp hr
  apply (((count_memLp hp hr).mul_const r⁻¹).add
    (memLp_const |Real.log p|)).mono' Measurable.of_discrete.aestronglyMeasurable
  filter_upwards with k
  rw [Real.norm_eq_abs]
  exact scalarScore_bound p hr le_rfl k

theorem curvature_integrable {p r s : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r) (hs : 0 < s) :
    Integrable (curvature s) (law p r hr) := by
  let := law_probability hp hr
  apply (((count_memLp hp hr).mul_const ((s⁻¹)^2)).integrable (by norm_num)).mono
    Measurable.of_discrete.aestronglyMeasurable
  filter_upwards with k
  have h := curvature_bound hs le_rfl k
  rw [Real.norm_eq_abs, abs_of_nonneg h.1]
  exact h.2.trans (le_abs_self _)

theorem scalarScore_variance {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r) :
    Var[scalarScore p r; law p r hr] = ∫ k, curvature r k ∂law p r hr := by
  rw [variance_eq_integral (scalarScore_memLp hp hr).aemeasurable, scalarScore_centered hp hr]
  simp only [sub_zero]
  have h := scalarScore_second_identity hp hr
  rw [integral_sub (scalarScore_memLp hp hr).integrable_sq
    (curvature_integrable hp hr hr)] at h
  linarith

theorem projected_score (p r : ℝ) (v : V) (k : ℕ) :
    ⟪score p r k, v⟫ = scalarScore p r k * v 0 := by
  simp [PiLp.inner_apply, RCLike.inner_apply, score, scalarScore, mul_comm]

theorem score_identities {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r) :
    (∀ v : V, (∫ k, ⟪score p r k, v⟫ ∂law p r hr) = 0) ∧
    (∀ v : V, Var[fun k ↦ ⟪score p r k, v⟫; law p r hr] =
      ⟪op (information p r hr) v, v⟫) := by
  constructor
  · intro v
    simp_rw [projected_score, integral_mul_const, scalarScore_centered hp hr, zero_mul]
  · intro v
    simp_rw [projected_score]
    rw [variance_mul_const, scalarScore_variance hp hr, real_inner_comm, Matrix.inner_toEuclideanCLM]
    simp [information, Matrix.mulVec, dotProduct, curvature]
    ring

theorem score_moments {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r) :
    ScoreMoments (law p r hr) (score p r) (information p r hr) :=
  { posDef := information_posDef hp hr
    measurable_score := score_measurable p r
    square_integrable := score_square_integrable hp hr
    centered := (score_identities hp hr).1
    variance := (score_identities hp hr).2 }

theorem scalarScore_linearization_bound (p : ℝ) {r s a : ℝ} (ha : 0 < a)
    (har : a ≤ r) (has : a ≤ s) (k : ℕ) :
    |scalarScore p s k - scalarScore p r k + (s-r)*curvature r k| ≤
      k * ((s-r)^2 * (a⁻¹)^3) := by
  have hr := ha.trans_le har
  have hs := ha.trans_le has
  have he (j : ℕ) : (s+(j:ℝ))⁻¹ - (r+(j:ℝ))⁻¹ + (s-r)*(r+(j:ℝ))^(-2 : ℤ) =
      (s-r)^2 * ((s+(j:ℝ))⁻¹ * ((r+(j:ℝ))⁻¹)^2) := by
    have h1 : 0 < s+(j:ℝ) := by positivity
    have h2 : 0 < r+(j:ℝ) := by positivity
    rw [zpow_neg]
    norm_num
    field_simp
    ring
  have hb (j : ℕ) : |(s+(j:ℝ))⁻¹ - (r+(j:ℝ))⁻¹ + (s-r)*(r+(j:ℝ))^(-2 : ℤ)| ≤
      (s-r)^2 * (a⁻¹)^3 := by
    rw [he, abs_of_nonneg (by positivity)]
    have h1 : (s+(j:ℝ))⁻¹ ≤ a⁻¹ :=
      (inv_le_inv₀ (by positivity) ha).mpr (by linarith [Nat.cast_nonneg (α := ℝ) j])
    have h2 : (r+(j:ℝ))⁻¹ ≤ a⁻¹ :=
      (inv_le_inv₀ (by positivity) ha).mpr (by linarith [Nat.cast_nonneg (α := ℝ) j])
    have h3 := pow_le_pow_left₀ (show 0 ≤ (r+(j:ℝ))⁻¹ by positivity) h2 2
    have h4 := mul_le_mul h1 h3 (by positivity : 0 ≤ ((r+(j:ℝ))⁻¹)^2) (by positivity : 0 ≤ a⁻¹)
    apply mul_le_mul_of_nonneg_left _ (sq_nonneg _)
    convert h4 using 1
    ring
  unfold scalarScore curvature
  rw [add_sub_add_right_eq_sub, Finset.mul_sum, ← Finset.sum_sub_distrib, ← Finset.sum_add_distrib]
  calc
    _ ≤ ∑ j ∈ Finset.range k, |(s+(j:ℝ))⁻¹ - (r+(j:ℝ))⁻¹ + (s-r)*(r+(j:ℝ))^(-2 : ℤ)| :=
      Finset.abs_sum_le_sum_abs _ _
    _ ≤ ∑ j ∈ Finset.range k, (s-r)^2 * (a⁻¹)^3 := Finset.sum_le_sum fun j _ ↦ hb j
    _ = _ := by simp [nsmul_eq_mul]

theorem scalarScore_strictAnti (p : ℝ) {k : ℕ} (hk : 0 < k) :
    StrictAntiOn (fun r ↦ scalarScore p r k) (Ioi 0) := by
  apply strictAntiOn_of_deriv_neg (convex_Ioi 0)
  · intro r hr
    exact (scalarScore_deriv p k hr).continuousAt.continuousWithinAt
  · intro r hr
    have hr' : 0 < r := interior_subset hr
    rw [(scalarScore_deriv p k hr').deriv]
    apply neg_neg_of_pos
    exact Finset.sum_pos (fun j _ ↦ zpow_pos (add_pos_of_pos_of_nonneg hr' (Nat.cast_nonneg j)) _)
      ⟨0, Finset.mem_range.mpr hk⟩

theorem scalarScore_antitone (p : ℝ) (k : ℕ) :
    AntitoneOn (fun r ↦ scalarScore p r k) (Ioi 0) := by
  by_cases hk : 0 < k
  · exact (scalarScore_strictAnti p hk).antitoneOn
  · have h : k = 0 := by omega
    subst k
    intro a ha b hb hab
    simp [scalarScore]

noncomputable def summedScore {p r : ℝ} {hr : 0 < r} (sample : IIDSample P (law p r hr))
    (n : ℕ) (ω : Ω) (s : ℝ) : ℝ :=
  ∑ i ∈ Finset.range n, scalarScore p s (sample.obs i ω)

theorem summedScore_strictAnti {p r : ℝ} {hr : 0 < r} (sample : IIDSample P (law p r hr))
    (n : ℕ) (ω : Ω) (h : ∃ i < n, 0 < sample.obs i ω) :
    StrictAntiOn (summedScore sample n ω) (Ioi 0) := by
  intro a ha b hb hab
  obtain ⟨i, hi, hk⟩ := h
  exact Finset.sum_lt_sum
    (fun j _ ↦ scalarScore_antitone p _ ha hb hab.le)
    ⟨i, Finset.mem_range.mpr hi, scalarScore_strictAnti p hk ha hb hab⟩

noncomputable def fisher (p r : ℝ) (hr : 0 < r) : ℝ :=
  ∫ k, curvature r k ∂law p r hr

theorem fisher_pos {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r) :
    0 < fisher p r hr := by
  have h := Matrix.posDef_diagonal_iff.mp (information_posDef hp hr) (0 : Fin 1)
  exact h

theorem scalarScore_clt {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r)
    (sample : IIDSample P (law p r hr)) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ (Real.sqrt (n:ℝ))⁻¹ * summedScore sample n ω r)
      atTop id (fun _ ↦ P) (gaussianReal 0 (fisher p r hr).toNNReal) := by
  let g := scalarScore p r
  have hg : Measurable g := Measurable.of_discrete
  let X : ℕ → Ω → ℝ := fun i ω ↦ g (sample.obs i ω)
  have hm : (∫ ω, X 0 ω ∂P) = 0 :=
    ((sample.law 0).integral_comp (scalarScore_memLp hp hr).aestronglyMeasurable).trans
      (scalarScore_centered hp hr)
  have hv : Var[X 0; P] = fisher p r hr := by
    change Var[g ∘ sample.obs 0; P] = _
    rw [← variance_map hg.aemeasurable (sample.law 0).aemeasurable, (sample.law 0).map_eq]
    exact scalarScore_variance hp hr
  have hG : HasLaw (id : ℝ → ℝ) (gaussianReal 0 Var[X 0; P].toNNReal)
      (gaussianReal 0 (fisher p r hr).toNNReal) :=
    ⟨measurable_id.aemeasurable, by simp [hv]⟩
  have hc := tendstoInDistribution_inv_sqrt_mul_sum_sub hG
    ((sample.law 0).memLp_comp (scalarScore_memLp hp hr))
    (sample.independent.comp (fun _ ↦ g) (fun _ ↦ hg))
    (fun i ↦ (sample.identDistrib i 0).comp hg)
  change TendstoInDistribution
    (fun (n : ℕ) ω ↦ (Real.sqrt n)⁻¹ * (∑ k ∈ Finset.range n, X k ω -
      (n : ℝ) * (∫ ω, X 0 ω ∂P))) atTop id (fun _ ↦ P) _ at hc
  rw [hm] at hc
  simpa [X, g, summedScore] using hc

theorem shift_bound {p r : ℝ} {hr : 0 < r} (sample : IIDSample P (law p r hr))
    {a s : ℝ} (ha : 0 < a) (har : a ≤ r) (has : a ≤ s) (n : ℕ) (ω : Ω) :
    |summedScore sample n ω s - summedScore sample n ω r +
        (s-r)*(∑ i ∈ Finset.range n, curvature r (sample.obs i ω))| ≤
      (∑ i ∈ Finset.range n, (sample.obs i ω : ℝ)) * ((s-r)^2 * (a⁻¹)^3) := by
  unfold summedScore
  rw [Finset.mul_sum, ← Finset.sum_sub_distrib, ← Finset.sum_add_distrib, Finset.sum_mul]
  exact (Finset.abs_sum_le_sum_abs _ _).trans
    (Finset.sum_le_sum fun i _ ↦ scalarScore_linearization_bound p ha har has (sample.obs i ω))

theorem normalized_shift_remainder {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r)
    (sample : IIDSample P (law p r hr)) (v : ℝ) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦
      (Real.sqrt (n:ℝ))⁻¹ * summedScore sample n ω (r+v/Real.sqrt n) -
      (Real.sqrt (n:ℝ))⁻¹ * summedScore sample n ω r + fisher p r hr*v)
      atTop (fun _ ↦ 0) := by
  let := law_probability hp hr
  let a := r/2
  have ha : 0 < a := by dsimp [a]; positivity
  have har : a ≤ r := by dsimp [a]; linarith
  have hroot : Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)) atTop atTop :=
    Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  have hshift : Tendsto (fun n : ℕ ↦ r + v / Real.sqrt (n:ℝ)) atTop (𝓝 r) := by
    simpa using tendsto_const_nhds.add (tendsto_const_nhds.div_atTop hroot :
      Tendsto (fun n : ℕ ↦ v / Real.sqrt (n:ℝ)) atTop (𝓝 0))
  have hcount := sample.empiricalMean_tendsto_ae (f := fun k : ℕ ↦ (k:ℝ))
    Measurable.of_discrete ((count_memLp hp hr).integrable (by norm_num))
  have hcurv := sample.empiricalMean_tendsto_ae (f := curvature r)
    Measurable.of_discrete (curvature_integrable hp hr hr)
  have hm (n : ℕ) (s : ℝ) : AEMeasurable (fun ω ↦ summedScore sample n ω s) P := by
    unfold summedScore
    exact Finset.aemeasurable_fun_sum _ fun i _ ↦
      (Measurable.of_discrete : Measurable (scalarScore p s)).comp_aemeasurable
        (sample.law i).aemeasurable
  apply tendstoInMeasure_of_tendsto_ae
  · intro n
    exact ((((hm n (r+v/Real.sqrt n)).const_mul _).sub
      ((hm n r).const_mul _)).add_const _).aestronglyMeasurable
  filter_upwards [hcount, hcurv] with ω hc hi
  let E (n : ℕ) := (Real.sqrt (n:ℝ))⁻¹ *
    (summedScore sample n ω (r+v/Real.sqrt n) - summedScore sample n ω r +
      (v/Real.sqrt n)*(∑ i ∈ Finset.range n, curvature r (sample.obs i ω)))
  have hE : Tendsto E atTop (𝓝 0) := by
    have hbound : Tendsto (fun n ↦ empiricalMean sample (fun k : ℕ ↦ (k:ℝ)) n ω *
        ((v^2*(a⁻¹)^3)/Real.sqrt n)) atTop (𝓝 0) := by
      simpa using hc.mul (tendsto_const_nhds.div_atTop hroot :
        Tendsto (fun n : ℕ ↦ (v^2*(a⁻¹)^3)/Real.sqrt n) atTop (𝓝 0))
    refine squeeze_zero_norm' ?_ hbound
    · filter_upwards [hshift.eventually (Ioi_mem_nhds (show a < r by dsimp [a]; linarith)),
        eventually_gt_atTop (0:ℕ)] with n hs hn
      have hsq : 0 < Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
      have hsq2 := Real.sq_sqrt (Nat.cast_nonneg n : (0:ℝ) ≤ n)
      have hs' : a ≤ r+v/Real.sqrt n := hs.le
      have hb := shift_bound sample ha har hs' n ω
      unfold E
      rw [Real.norm_eq_abs, abs_mul, abs_of_nonneg (inv_nonneg.mpr hsq.le)]
      have hh := mul_le_mul_of_nonneg_left hb (inv_nonneg.mpr hsq.le)
      rw [add_sub_cancel_left] at hh
      apply hh.trans_eq
      unfold empiricalMean
      simp only [smul_eq_mul]
      rw [← hsq2]
      simp only [Real.sqrt_sq hsq.le]
      field_simp
  have hlim : Tendsto (fun n ↦ E n - v * empiricalMean sample (curvature r) n ω +
      fisher p r hr*v) atTop (𝓝 0) := by
    have hh := (hE.sub ((tendsto_const_nhds (x := v)).mul hi)).add_const (fisher p r hr*v)
    simpa [fisher, mul_comm] using hh
  apply hlim.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hsq : 0 < Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hsq2 := Real.sq_sqrt (Nat.cast_nonneg n : (0:ℝ) ≤ n)
  unfold E empiricalMean
  simp only [smul_eq_mul]
  rw [← hsq2]
  simp only [Real.sqrt_sq hsq.le]
  field_simp
  ring

theorem scalarScore_integrable_at {p r s : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r) (hs : 0 < s) :
    Integrable (scalarScore p s) (law p r hr) := by
  let := law_probability hp hr
  apply ((((count_memLp hp hr).mul_const s⁻¹).add
    (memLp_const |Real.log p|)).integrable (by norm_num)).mono'
    Measurable.of_discrete.aestronglyMeasurable
  filter_upwards with k
  rw [Real.norm_eq_abs]
  exact scalarScore_bound p hs le_rfl k

theorem expectedScore_strictAnti {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r) :
    StrictAntiOn (fun s ↦ ∫ k, scalarScore p s k ∂law p r hr) (Ioi 0) := by
  intro a ha b hb hab
  have ha' : 0 < a := ha
  have hb' : 0 < b := hb
  let f := fun k ↦ scalarScore p a k - scalarScore p b k
  have hf : ∀ k, 0 ≤ f k := fun k ↦ sub_nonneg.mpr (scalarScore_antitone p k ha hb hab.le)
  have hi := (scalarScore_integrable_at hp hr ha').sub (scalarScore_integrable_at hp hr hb')
  have hpos : 0 < ∫ k, f k ∂law p r hr := by
    rw [integral_pos_iff_support_of_nonneg hf hi]
    have hs : ({1} : Set ℕ) ⊆ Function.support f := by
      intro k hk
      have hk' : k = 1 := hk
      subst k
      exact (sub_pos.mpr (scalarScore_strictAnti p (by decide : 0 < 1) ha hb hab)).ne'
    apply lt_of_lt_of_le _ (measure_mono hs)
    rw [law_singleton hp hr]
    exact ENNReal.ofReal_pos.mpr (Real.exp_pos _)
  unfold f at hpos
  rw [integral_sub (scalarScore_integrable_at hp hr ha') (scalarScore_integrable_at hp hr hb')] at hpos
  linarith

theorem sumLogMass_deriv {p r : ℝ} {hr : 0 < r} (sample : IIDSample P (law p r hr))
    (n : ℕ) (ω : Ω) {s : ℝ} (hs : 0 < s) :
    HasDerivAt (sampleLogLikelihood sample (logMass p) n ω) (summedScore sample n ω s) s :=
  HasDerivAt.fun_sum (u := Finset.range n) fun i _ ↦ logMass_derivative p (sample.obs i ω) hs

theorem root_of_max {p r : ℝ} (hp : p ∈ Ioo 0 1) {hr : 0 < r}
    (sample : IIDSample P (law p r hr)) {n : ℕ} (hn : 0 < n) (ω : Ω)
    {s : ℝ} (hs : 0 < s)
    (hm : IsMaxOn (sampleLogLikelihood sample (logMass p) n ω) (Ioi 0) s) :
    summedScore sample n ω s = 0 ∧ StrictAntiOn (summedScore sample n ω) (Ioi 0) := by
  have hz := (hm.isLocalMax (Ioi_mem_nhds hs)).hasDerivAt_eq_zero (sumLogMass_deriv sample n ω hs)
  refine ⟨hz, summedScore_strictAnti sample n ω ?_⟩
  by_contra! h
  have hz' : summedScore sample n ω s = n * Real.log p := by
    unfold summedScore
    have he (i : ℕ) (hi : i ∈ Finset.range n) : sample.obs i ω = 0 :=
      Nat.eq_zero_of_le_zero (h i (Finset.mem_range.mp hi))
    simp only [scalarScore]
    calc
      _ = ∑ i ∈ Finset.range n, Real.log p := Finset.sum_congr rfl fun i hi ↦ by simp [he i hi]
      _ = _ := by simp [nsmul_eq_mul]
  rw [hz'] at hz
  exact (mul_neg_of_pos_of_neg (Nat.cast_pos.mpr hn) (Real.log_neg hp.1 hp.2)).ne hz

theorem summedScore_aemeasurable {p r : ℝ} {hr : 0 < r}
    (sample : IIDSample P (law p r hr)) (n : ℕ) (s : ℝ) :
    AEMeasurable (fun ω ↦ summedScore sample n ω s) P :=
  Finset.aemeasurable_fun_sum _ fun i _ ↦
    (Measurable.of_discrete : Measurable (scalarScore p s)).comp_aemeasurable (sample.law i).aemeasurable

theorem heldProb_consistent_signs {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r)
    (sample : IIDSample P (law p r hr)) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample (logMass p) (Ioi 0) m) :
    Consistent P m.estimate r := by
  apply Monotone.consistent_of_signs m.estimate r (Ioi 0)
    (summedScore sample) (fun _ _ ↦ Ioi 0)
  · intro ε hε
    let δ := min (ε/2) (r/2)
    have hδ : 0 < δ := lt_min (by positivity) (by positivity)
    let l := r-δ
    let u := r+δ
    have hl : 0 < l := by
      dsimp [l, δ]
      have hh := min_le_right (ε/2) (r/2)
      linarith
    have hu : 0 < u := by dsimp [u]; linarith
    have hδe : δ ≤ ε/2 := min_le_left _ _
    have hlr : l < r := by dsimp [l]; linarith
    have hru : r < u := by dsimp [u]; linarith
    refine ⟨l, u, hl, hu, by dsimp [l]; linarith, hlr, hru, by dsimp [u]; linarith, ?_⟩
    have hL := expectedScore_strictAnti hp hr hl hr hlr
    have hU := expectedScore_strictAnti hp hr hr hu hru
    change (∫ k, scalarScore p r k ∂law p r hr) < (∫ k, scalarScore p l k ∂law p r hr) at hL
    change (∫ k, scalarScore p u k ∂law p r hr) < (∫ k, scalarScore p r k ∂law p r hr) at hU
    rw [scalarScore_centered hp hr] at hL hU
    have hll := sample.empiricalMean_tendsto_ae (f := scalarScore p l)
      Measurable.of_discrete (scalarScore_integrable_at hp hr hl)
    have huu := sample.empiricalMean_tendsto_ae (f := scalarScore p u)
      Measurable.of_discrete (scalarScore_integrable_at hp hr hu)
    let G : ℕ → Set Ω := fun n ↦ {ω | 0 < summedScore sample n ω l ∧ summedScore sample n ω u < 0}
    have hGm (n : ℕ) : NullMeasurableSet (G n) P := by
      exact ((summedScore_aemeasurable sample n l).nullMeasurable measurableSet_Ioi).inter
        ((summedScore_aemeasurable sample n u).nullMeasurable measurableSet_Iio)
    have hg : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n := by
      filter_upwards [hll, huu] with ω hll huu
      filter_upwards [hll.eventually (Ioi_mem_nhds hL), huu.eventually (Iio_mem_nhds hU),
        eventually_gt_atTop (0:ℕ)] with n hn hm hp'
      change 0 < (n:ℝ)⁻¹ * summedScore sample n ω l at hn
      change (n:ℝ)⁻¹ * summedScore sample n ω u < 0 at hm
      have hpos : 0 < (n:ℝ)⁻¹ := inv_pos.mpr (Nat.cast_pos.mpr hp')
      exact ⟨(mul_pos_iff_of_pos_left hpos).mp hn, by by_contra! h; exact (not_lt_of_ge (mul_nonneg hpos.le h)) hm⟩
    let H (n : ℕ) := toMeasurable P (G n)ᶜ
    have hH : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ (H n)ᶜ := by
      have he : ∀ᵐ ω ∂P, ∀ n, (ω ∈ H n ↔ ω ∈ (G n)ᶜ) := by
        rw [ae_all_iff]
        intro n
        exact (hGm n).compl.toMeasurable_ae_eq
      filter_upwards [hg, he] with ω hg he
      filter_upwards [hg] with n hn
      exact fun hw ↦ (he n).mp hw hn
    have hz := tendsto_measure_compl_of_ae_eventually
      (fun n ↦ (measurableSet_toMeasurable P (G n)ᶜ).compl) hH
    simp only [compl_compl, measure_toMeasurable] at hz
    convert hz using 2 with n
    congr 1
    ext ω
    simp [G, hl, hu]
    constructor
    · intro h hh
      exact h.resolve_left (not_le.mpr hh)
    · intro h
      by_cases hh : 0 < summedScore sample n ω l
      · exact Or.inr (h hh)
      · exact Or.inl (le_of_not_gt hh)
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    apply measure_mono
    intro ω hω hgood
    obtain ⟨hz, ha⟩ := root_of_max hp sample hn ω hgood.1 hgood.2
    exact hω ⟨hgood.1, hz, ha.antitoneOn, fun _ _ _ hy _ ↦ hy⟩

theorem heldProb_mle_limit {p r : ℝ} (hp : p ∈ Ioo 0 1) (hr : 0 < r)
    (sample : IIDSample P (law p r hr)) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample (logMass p) (Ioi 0) m) :
    Consistent P m.estimate r ∧
      TendstoInDistribution (rootNError m.estimate r) atTop id (fun _ ↦ P)
        (gaussianReal 0 ((fisher p r hr).toNNReal /
          ⟨(fisher p r hr)^2, sq_nonneg _⟩)) := by
  let κ := fisher p r hr
  have hκ : 0 < κ := fisher_pos hp hr
  let Z := fun (n : ℕ) ω ↦ (Real.sqrt (n:ℝ))⁻¹ * summedScore sample n ω r
  let S := fun (v : ℝ) (n : ℕ) ω ↦ (Real.sqrt (n:ℝ))⁻¹ *
    summedScore sample n ω (r+v/Real.sqrt n)
  let R := fun v n ω ↦ S v n ω - Z n ω + κ*v
  let bad := fun n ↦ {ω | ¬ (m.estimate n ω ∈ Ioi 0 ∧
    IsMaxOn (sampleLogLikelihood sample (logMass p) n ω) (Ioi 0) (m.estimate n ω))}
  have hbad : Tendsto (fun n ↦ P.real (bad n)) atTop (𝓝 0) := by
    have hh := (ENNReal.tendsto_toReal ENNReal.zero_ne_top).comp hmax
    simpa [bad, measureReal_def, Function.comp_def] using hh
  have hroot : Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)) atTop atTop :=
    Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  have hdist : TendstoInDistribution (fun (n : ℕ) ω ↦ Real.sqrt n * (m.estimate n ω-r))
      atTop id (fun _ ↦ P) (gaussianReal 0 (κ.toNNReal / ⟨κ^2,sq_nonneg _⟩)) := by
    refine Monotone.limit_of_roots m.estimate r (Ioi 0) (Ioi_mem_nhds hr) _ hroot
      (fun n ↦ (m.measurable_estimate n).aemeasurable) (summedScore sample)
      (fun _ _ ↦ Ioi 0) bad hbad ?_ (({0} : Set ℝ)ᶜ) (dense_compl_singleton 0) ?_
    · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
      intro ω hω
      have hg : m.estimate n ω ∈ Ioi 0 ∧
          IsMaxOn (sampleLogLikelihood sample (logMass p) n ω) (Ioi 0) (m.estimate n ω) :=
        not_not.mp hω
      obtain ⟨hz, ha⟩ := root_of_max hp sample hn ω hg.1 hg.2
      exact ⟨hg.1, hz, ha, fun _ _ _ hy _ ↦ hy⟩
    · intro v hv
      have hnull : (gaussianReal 0 κ.toNNReal) {κ*v} = 0 := by
        let := nullSingletonClass_gaussianReal (μ := 0) (v := κ.toNNReal)
          (Real.toNNReal_pos.mpr hκ).ne'
        exact measure_singleton _
      have hc := Monotone.gaussian_crossing (S v) Z (R v) v κ hκ κ.toNNReal hnull
        (fun _ ↦ ∅) (scalarScore_clt hp hr sample) (normalized_shift_remainder hp hr sample v)
        (fun n ↦ (((summedScore_aemeasurable sample n (r+v/Real.sqrt n)).const_mul _).sub
          ((summedScore_aemeasurable sample n r).const_mul _)).add_const _)
        (fun n ω ↦ by dsimp [R]; ring) (by simp)
      have heq : (gaussianReal 0 (κ.toNNReal / ⟨κ^2,sq_nonneg _⟩)).real (Ioi v) =
          (gaussianReal 0 κ.toNNReal).real (Ioi (κ*v)) := by
        rw [← show (gaussianReal 0 κ.toNNReal).map (fun x ↦ x/κ) =
          gaussianReal 0 (κ.toNNReal / ⟨κ^2,sq_nonneg _⟩) from by
            rw [gaussianReal_map_div_const, zero_div]; congr 2,
          measureReal_def, Measure.map_apply (by fun_prop) measurableSet_Ioi, measureReal_def]
        congr 2
        ext x
        change v < x/κ ↔ κ*v < x
        rw [lt_div_iff₀ hκ, mul_comm]
      rw [heq]
      apply hc.congr'
      have hs : Tendsto (fun n : ℕ ↦ r+v/Real.sqrt (n:ℝ)) atTop (𝓝 r) := by
        simpa using tendsto_const_nhds.add (tendsto_const_nhds.div_atTop hroot :
          Tendsto (fun n : ℕ ↦ v/Real.sqrt (n:ℝ)) atTop (𝓝 0))
      filter_upwards [hs.eventually (Ioi_mem_nhds hr), eventually_gt_atTop (0:ℕ)] with n hs hn
      congr 2
      ext ω
      have hs' : r+v/Real.sqrt (n:ℝ) ∈ Ioi 0 := hs
      simp only [empty_union, mem_ofPred_eq, hs', not_true_eq_false, false_or, S]
      exact (mul_pos_iff_of_pos_left (inv_pos.mpr (Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn))))
  have hd : TendstoInDistribution (rootNError m.estimate r) atTop id (fun _ ↦ P)
      (gaussianReal 0 (κ.toNNReal / ⟨κ^2,sq_nonneg _⟩)) := by
    change TendstoInDistribution (fun (n : ℕ) ω ↦ Real.sqrt n * (m.estimate n ω-r)) _ _ _ _
    exact hdist
  exact ⟨heldProb_consistent_signs hp hr sample m hmax, hd⟩

end Asymptotics.NbinomHeldProb

end
