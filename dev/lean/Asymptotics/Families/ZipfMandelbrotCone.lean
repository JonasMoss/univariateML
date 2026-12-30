module

public import Asymptotics.Families.ZipfMandelbrotLimit
public import Asymptotics.Basic.ScoreCovariance
public import UnivariateML.Family.ZipfMandelbrotJoint
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform truth precludes an ordinary pointwise joint MLE law

Under the uniform sampling law on at least three ranks, the chance that
the likelihood fails to attain its supremum stays bounded away from zero.
A single open set of standardized tail frequencies gives the bound, even
when the endpoint is estimated along with the two shapes.

## Deviations

The bound is one-sided. The Gaussian limit concerns empirical frequencies.
A compactified estimator or a specified rule on
failure may have its own asymptotic law.
-/

@[expose] public section

open Set Filter Topology MeasureTheory Real UnivariateML.ZipfMandelbrot
open Asymptotics.FiniteMass

namespace Asymptotics.ZipfMandelbrot.Exponent.Uniform

noncomputable section

section Pooling

/-!
## A cone of empirical frequencies excluding every finite joint fit

Let the first rank be overrepresented, the later ranks all below the
uniform frequency, and every rank after the second above the tail average.
Among decreasing laws the optimum then keeps the first rank frequency and
pools the tail. Among increasing laws even the uniform law is optimal.
The pooled law strictly beats every Zipf–Mandelbrot law at finite parameters.
-/

variable {r : ℕ}

def flat (r : ℕ) := ((r : ℝ) + 1)⁻¹

theorem flat_eq (r : ℕ) : 1 - r * flat r = flat r := by
  unfold flat
  field_simp
  ring

theorem prob_zero (r : ℕ) (v : ℝ) (i : Fin (r + 1)) : prob r 0 v i = flat r := by
  rw [prob, mass, ite_eq_left ⟨Nat.succ_pos _, i.isLt⟩]
  simp [partition, weight, flat]

def pool (r : ℕ) (a : ℝ) (i : Fin (r + 1)) := if i.val = 0 then 1 - r * a else a

theorem pool_sum (r : ℕ) (a : ℝ) : ∑ i, pool r a i = 1 := by
  rw [Fin.sum_univ_succ]
  simp [pool]

structure Cone (p : Fin (r + 1) → ℝ) (a : ℝ) : Prop where
  total : ∑ i, p i = 1
  first : p 0 = 1 - r * a
  pos : 0 < a
  lt : a < flat r
  below : ∀ i, 0 < i.val → p i ≤ flat r
  above : ∀ i, 1 < i.val → a ≤ p i

variable {p : Fin (r + 1) → ℝ} {a : ℝ}

theorem Cone.large (h : Cone p a) (hr : 0 < r) : flat r < 1 - r * a := by
  have hr' : (0 : ℝ) < r := by positivity
  linarith [flat_eq r, mul_lt_mul_of_pos_left h.lt hr']

theorem Cone.pool_pos (h : Cone p a) (hr : 0 < r) (i : Fin (r + 1)) :
    0 < pool r a i := by
  unfold pool
  split
  · exact h.pos.trans (h.lt.trans (h.large hr))
  · exact h.pos

private theorem center {t q : Fin (r + 1) → ℝ} (hp : ∑ i, p i = 1)
    (ht : ∑ i, t i = 1) (c : ℝ) :
    cross p q - cross t q = ∑ i, (p i - t i) * (log (q i) - c) := by
  simp only [cross, mul_sub, sub_mul, Finset.sum_sub_distrib, ← Finset.sum_mul, hp, ht,
    sub_self, sub_zero]

theorem Cone.equal (h : Cone p a) : cross p (pool r a) = cross (pool r a) (pool r a) := by
  rw [← sub_eq_zero, center h.total (pool_sum _ _) (log a)]
  apply Finset.sum_eq_zero
  intro i _
  by_cases hi : i.val = 0
  · have he : i = 0 := Fin.ext hi
    simp [he, pool, h.first]
  · simp [pool, hi]

private theorem better {t q : Fin (r + 1) → ℝ} (ht : ∀ i, 0 < t i) (hq : ∀ i, 0 < q i)
    (ht1 : ∑ i, t i = 1) (hq1 : ∑ i, q i = 1) (hne : t ≠ q) :
    cross t q < cross t t := by
  by_contra! h
  apply hne
  funext i
  have hg := gap ht hq ht1 hq1 h i
  have hzero : √(q i) - √(t i) = 0 := by nlinarith
  exact (sqrt_inj (ht i).le (hq i).le).mp (sub_eq_zero.mp hzero).symm

theorem Cone.decreasing (h : Cone p a) (hr : 2 ≤ r) {q : Fin (r + 1) → ℝ}
    (hq : ∀ i, 0 < q i) (hq1 : ∑ i, q i = 1) (hm : StrictAnti q) :
    cross p q < cross p (pool r a) := by
  let k : Fin (r + 1) := ⟨1, by omega⟩
  let l : Fin (r + 1) := ⟨2, by omega⟩
  have hne : pool r a ≠ q := by
    intro he
    have := hm (show k < l from Nat.one_lt_succ_succ 0)
    rw [← he] at this
    simp [pool, k, l] at this
  rw [h.equal]
  refine lt_of_le_of_lt ?_ (better (h.pool_pos (by omega)) hq (pool_sum _ _) hq1 hne)
  rw [← sub_nonpos, center h.total (pool_sum _ _) (log (q k))]
  apply Finset.sum_nonpos
  intro i _
  rcases lt_trichotomy i.val 1 with hi | hi | hi
  · have he : i = 0 := Fin.ext (Nat.eq_zero_of_le_zero (Nat.le_of_lt_succ hi))
    simp [he, pool, h.first]
  · have he : i = k := Fin.ext hi
    simp [he]
  · have hl : log (q i) ≤ log (q k) := log_le_log (hq _) (hm (show k < i from hi)).le
    rw [pool, ite_eq_right (show i.val ≠ 0 by omega)]
    exact mul_nonpos_of_nonneg_of_nonpos (sub_nonneg.mpr (h.above i hi)) (sub_nonpos.mpr hl)

theorem Cone.increasing (h : Cone p a) (hr : 0 < r) {q : Fin (r + 1) → ℝ}
    (hq : ∀ i, 0 < q i) (hq1 : ∑ i, q i = 1) (hm : Monotone q) :
    cross p q < cross p (pool r a) := by
  let u := prob r 0 0
  have hu (i : Fin (r + 1)) : u i = flat r := prob_zero _ _ _
  have hu1 : ∑ i, u i = 1 := prob_sum _ _ _
  have hc : cross p q ≤ cross u q := by
    rw [← sub_nonpos, center h.total hu1 (log (q 0))]
    apply Finset.sum_nonpos
    intro i _
    rcases eq_or_lt_of_le (Fin.zero_le i) with hi | hi
    · simp [← hi]
    rw [hu]
    exact mul_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr (h.below i hi))
      (sub_nonneg.mpr (log_le_log (hq _) (hm hi.le)))
  have hmax : cross u q ≤ cross u u := by
    by_cases he : u = q
    · rw [he]
    exact (better (fun i ↦ mass_pos _ _ i) hq hu1 hq1 he).le
  have he : cross u u = cross (pool r a) u := by
    rw [← sub_eq_zero, center hu1 (pool_sum _ _) (log (flat r))]
    simp [hu]
  have hne : pool r a ≠ u := by
    intro he'
    apply (h.large hr).ne
    simpa [pool, hu] using congrFun he'.symm 0
  rw [h.equal]
  exact (hc.trans hmax).trans_lt (he.trans_lt
    (better (h.pool_pos hr) (fun i ↦ mass_pos _ _ i) (pool_sum _ _) hu1 hne))

theorem Cone.strict (h : Cone p a) (hr : 2 ≤ r) (s : ℝ) {v : ℝ} (hv : -1 < v) :
    cross p (prob r s v) < cross p (pool r a) := by
  have he (i : Fin (r + 1)) :
      prob r s v i = exp (s * score v i) / partition s v (r + 1) := by
    rw [prob, mass, ite_eq_left ⟨Nat.succ_pos _, i.isLt⟩, weight_score]
  have hp := partition_pos s v (Nat.succ_pos r)
  rcases le_or_gt s 0 with hs | hs
  · apply h.increasing (q := prob r s v) (by omega) (fun i ↦ mass_pos _ _ i) (prob_sum _ _ _)
    intro i j hij
    rw [he, he]
    exact div_le_div_of_nonneg_right (exp_le_exp.mpr (mul_le_mul_of_nonpos_left
      ((score_strictAnti hv).antitone hij) hs)) hp.le
  · apply h.decreasing (q := prob r s v) hr (fun i ↦ mass_pos _ _ i) (prob_sum _ _ _)
    intro i j hij
    rw [he, he]
    exact div_lt_div_of_pos_right (exp_lt_exp.mpr
      (mul_lt_mul_of_pos_left (score_strictAnti hv hij) hs)) hp

end Pooling

section Boundary

/-!
## The pooled Zipf–Mandelbrot fit lies on a missing face

As the shift decreases to minus one the exponent can decrease to zero
while keeping the ratio of the second to first masses fixed. Every later
rank then has the same limiting probability as the second. This face
strictly dominates the ordinary model on the frequency cone.
-/

open UnivariateML.ZipfMandelbrot.Compact

variable {r : ℕ} {p : Fin (r + 1) → ℝ} {a : ℝ}

def face (r : ℕ) (a : ℝ) : Box := (1, a / (1 - r * a), 1)

theorem Cone.mem (h : Cone p a) (hr : 0 < r) : face r a ∈ faces := by
  have hlt := h.lt.trans (h.large hr)
  have ha := h.pos
  have hu : a / (1 - r * a) ∈ Icc (0 : ℝ) 1 :=
    ⟨(div_pos ha (ha.trans hlt)).le, (div_le_one (ha.trans hlt)).mpr hlt.le⟩
  exact ⟨⟨⟨zero_le_one, le_rfl⟩, hu, ⟨zero_le_one, le_rfl⟩⟩,
    Or.inr (Or.inr (Or.inl ⟨rfl, rfl⟩))⟩

theorem Cone.on_face (h : Cone p a) (hr : 0 < r) (i : Fin (r + 1)) :
    scaled true r (face r a) i.val / Compact.total true r (face r a) = pool r a i := by
  have ha := h.pos.trans (h.lt.trans (h.large hr))
  have he (j : Fin (r + 1)) : scaled true r (face r a) j.val =
      pool r a j / (1 - r * a) := by
    rcases j with ⟨_ | k, hk⟩
    · simp [pool, scaled, ha.ne']
    · simp [pool, scaled, Compact.ratio, face]
  have ht : Compact.total true r (face r a) = 1 / (1 - r * a) := by
    unfold Compact.total
    rw [← Fin.sum_univ_eq_sum_range (scaled true r (face r a))]
    simp_rw [he]
    rw [← Finset.sum_div, pool_sum]
  rw [ht, he, div_div_div_cancel_right₀ ha.ne', div_one]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {v : ℝ}
  {data : IIDSample P ((model r v).law 0)} {n : ℕ} {ω : Ω}

theorem Cone.no_fixed (h : Cone (freq data n ω) a) (hr : 2 ≤ r) :
    ¬ ∃ z, FixedEndpointFit domain (observations data n ω) (r + 1) z := by
  have hr' : 0 < r := by omega
  let obs := fun i : Fin n ↦ data.obs i ω
  intro hex
  obtain ⟨z, hz, hmax⟩ := (attained_iff hr' obs).mp hex
  have hh := hmax true _ (h.mem hr')
  have hp : 0 < extended true obs (face r a) :=
    Finset.prod_pos fun i _ ↦ by rw [h.on_face hr']; exact h.pool_pos hr' _
  have he : cross (freq data n ω) (pool r a) =
      (n : ℝ)⁻¹ * log (extended true obs (face r a)) := by
    rw [cross_eq, extended, Real.log_prod]
    · congr 2
      funext i
      exact congrArg log (h.on_face hr' (obs i)).symm
    · intro i _
      rw [h.on_face hr']
      exact (h.pool_pos hr' _).ne'
  apply (h.strict hr z.1 hz).not_ge
  rw [cross_log, he]
  exact mul_le_mul_of_nonneg_left (log_le_log hp hh) (by positivity)

theorem Cone.no_global (h : Cone (freq data n ω) a) (hr : 2 ≤ r) (hn : 0 < n)
    (he : peak (observations data n ω) = r + 1) :
    ¬ ∃ m z, GlobalFit domain (observations data n ω) m z := by
  rintro ⟨m, z, hz⟩
  have hx : ∀ i, 0 < observations data n ω i := fun _ ↦ Nat.succ_pos _
  obtain ⟨hm, hf⟩ := (profile_iff hn domain _ hx _ _).mp hz
  apply h.no_fixed hr
  refine ⟨z, ?_⟩
  rwa [← he]

end Boundary

section Gaussian

/-!
## Uniform Zipf–Mandelbrot frequencies and their Gaussian limit

Omitting the first cell makes the covariance strictly positive definite.
Every nonempty open set then has positive limiting Gaussian mass.
-/

open ProbabilityTheory RealInnerProductSpace Matrix
open scoped Matrix.Norms.L2Operator MatrixOrder

variable {r : ℕ} {v : ℝ}
local notation "E" => EuclideanSpace ℝ (Fin r)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin r)

theorem full_support {J : Matrix (Fin r) (Fin r) ℝ} (hJ : J.PosDef) :
    (multivariateGaussian 0 J).IsOpenPosMeasure := by
  let _ : (gaussianReal 0 1).IsOpenPosMeasure :=
    (gaussianReal_absolutelyContinuous' 0 one_ne_zero).isOpenPosMeasure
  let _ : (stdGaussian E).IsOpenPosMeasure := by
    rw [← map_pi_eq_stdGaussian]
    apply Continuous.isOpenPosMeasure_map
    · fun_prop
    · exact fun x ↦ ⟨WithLp.ofLp x, rfl⟩
  unfold multivariateGaussian
  apply Continuous.isOpenPosMeasure_map
  · fun_prop
  intro x
  refine ⟨op (CFC.sqrt J) (op J⁻¹ x), ?_⟩
  dsimp only
  rw [zero_add, ← mul_apply_eq_comp, ← map_mul,
    CFC.sqrt_mul_sqrt_self J (nonneg_iff_posSemidef.mpr hJ.posSemidef),
    ← mul_apply_eq_comp, ← map_mul,
    Matrix.mul_nonsing_inv J ((Matrix.isUnit_iff_isUnit_det _).mp hJ.isUnit), map_one]
  rfl

def cells (x : Fin (r + 1)) : E :=
  WithLp.toLp 2 (fun i ↦ (if x = i.succ then 1 else 0) - flat r)

theorem cells_centered (v : ℝ) (t : E) :
    (∫ x, ⟪cells x, t⟫ ∂(model r v).law 0) = 0 := by
  let _ := (model r v).isProbabilityMeasure_law (mem_univ 0)
  have he (x : Fin (r + 1)) : ((model r v).law 0).real {x} = flat r := by
    rw [measureReal_def, singleton_mass, ENNReal.toReal_ofReal (mass_pos _ _ x).le]
    exact prob_zero r v x
  rw [integral_fintype Integrable.of_finite]
  simp only [he, smul_eq_mul, ← Finset.mul_sum, PiLp.inner_apply, Real.inner_apply]
  rw [Finset.sum_comm]
  have hs (i : Fin r) : ∑ x : Fin (r + 1), cells x i = 0 := by
    simp [cells, Finset.sum_sub_distrib, flat, mul_inv_cancel₀ (by positivity : (r : ℝ) + 1 ≠ 0)]
  simp only [← Finset.sum_mul, hs, zero_mul, mul_zero, Finset.sum_const_zero]

theorem cells_moments (r : ℕ) (v : ℝ) : ScoreMoments ((model r v).law 0) cells
    (scoreCovariance ((model r v).law 0) cells) := by
  let _ := (model r v).isProbabilityMeasure_law (mem_univ 0)
  refine ScoreMoments.of_projections Measurable.of_discrete
    (fun _ ↦ (memLp_two_iff_integrable_sq Measurable.of_discrete.aestronglyMeasurable).mpr
      Integrable.of_finite) (cells_centered v) ?_
  intro t ht
  have he (x : Fin (r + 1)) : ⟪cells x, t⟫ = 0 := by
    apply ae_iff_of_countable.mp ht x
    rw [singleton_mass]
    exact (ENNReal.ofReal_pos.mpr (mass_pos _ _ _)).ne'
  ext i
  have hd : cells i.succ - cells 0 = EuclideanSpace.single i 1 := by
    ext j
    have hz : (0 : Fin (r + 1)) ≠ j.succ := (Fin.succ_ne_zero j).symm
    by_cases hij : i = j
    · subst i
      simp [cells, hz]
    simp [cells, hz, hij, Ne.symm hij]
  have hh := congrArg (fun z : EuclideanSpace ℝ (Fin r) ↦ ⟪z, t⟫) hd
  simpa [inner_sub_left, he, EuclideanSpace.inner_single_left, eq_comm] using hh

abbrev normal (r : ℕ) (v : ℝ) :=
  multivariateGaussian 0 (scoreCovariance ((model r v).law 0) cells)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (data : IIDSample P ((model r v).law 0))

theorem frequencies (n : ℕ) (hn : 0 < n) (ω : Ω) (i : Fin r) :
    normalizedScore data cells n ω i =
      √(n : ℝ) * (freq data n ω i.succ - flat r) := by
  have hs : (0 : ℝ) < n := by positivity
  let ev : E →L[ℝ] ℝ := EuclideanSpace.proj i
  have he (x : Fin (r + 1)) : ev (cells x) = (if x = i.succ then 1 else 0) - flat r := rfl
  change ev (normalizedScore data cells n ω) = _
  rw [normalizedScore, map_smul, map_sum]
  simp only [he, smul_eq_mul, Finset.sum_sub_distrib, Finset.sum_const, Finset.card_range,
    nsmul_eq_mul, freq, empiricalMean]
  field_simp
  rw [Real.sq_sqrt hs.le]

theorem clt [IsProbabilityMeasure P] :
    TendstoInDistribution (normalizedScore data cells) atTop id (fun _ ↦ P) (normal r v) :=
  (cells_moments r v).clt data

end Gaussian

section Nonattainment

open UnivariateML.ZipfMandelbrot.Compact
open scoped ENNReal

variable {r : ℕ} {v : ℝ}
local notation "E" => EuclideanSpace ℝ (Fin r)

def window (r : ℕ) : Set (EuclideanSpace ℝ (Fin r)) :=
  {z | ∀ i, -3 < z i ∧ z i < 0 ∧ (0 < i.val → ∑ j, z j < r * z i)}

variable (r) in
theorem open_window : IsOpen (window r) := by
  rw [isOpen_iff_mem_nhds]
  intro z hz
  change ∀ᶠ y in 𝓝 z, ∀ i, -3 < y i ∧ y i < 0 ∧ (0 < i.val → ∑ j, y j < (r : ℝ) * y i)
  apply eventually_all.mpr
  intro i
  have hi : Continuous (fun y : E ↦ y i) := by fun_prop
  have hs : Continuous (fun y : E ↦ ∑ j, y j) := by fun_prop
  have hlo := (hi.tendsto z).eventually (lt_mem_nhds (hz i).1)
  have hhi := (hi.tendsto z).eventually (gt_mem_nhds (hz i).2.1)
  by_cases h : 0 < i.val
  · have ht : {y : E | ∑ j, y j < (r : ℝ) * y i} ∈ 𝓝 z :=
      (isOpen_lt hs (continuous_const.mul hi)).mem_nhds ((hz i).2.2 h)
    filter_upwards [hlo, hhi, ht] with y hy hy' hy''
    exact ⟨hy, hy', fun _ ↦ hy''⟩
  filter_upwards [hlo, hhi] with y hy hy'
  exact ⟨hy, hy', fun he ↦ (h he).elim⟩

theorem nonempty_window (hr : 0 < r) : (window r).Nonempty := by
  let k : Fin r := ⟨0, hr⟩
  let z : E := WithLp.toLp 2 (fun i ↦ -1 - if i = k then 1 else 0)
  have hs : ∑ i, z i = -(r : ℝ) - 1 := by
    simp [z, Finset.sum_sub_distrib]
  refine ⟨z, fun i ↦ ?_⟩
  rw [hs]
  by_cases he : i = k
  · subst i
    norm_num [z, k]
  norm_num [z, he]

theorem window_cone (hr : 0 < r) {p : Fin (r + 1) → ℝ} (ht : ∑ i, p i = 1)
    {z : E} {b : ℝ} (hb : 0 < b) (hu : 3 < b * flat r)
    (he : ∀ i, z i = b * (p i.succ - flat r)) (hw : z ∈ window r) :
    (∃ a, Cone p a) ∧ 0 < p (Fin.last r) := by
  have hr' : (0 : ℝ) < r := by positivity
  have hpos (i : Fin r) : 0 < p i.succ := by
    have hi := (hw i).1
    rw [he] at hi
    apply (mul_lt_mul_iff_right₀ hb).mp
    linarith
  have hlt (i : Fin r) : p i.succ < flat r := by
    have hi := (hw i).2.1
    rw [he] at hi
    apply (mul_lt_mul_iff_right₀ hb).mp
    linarith
  let a := (∑ i : Fin r, p i.succ) / r
  have ha : r * a = ∑ i : Fin r, p i.succ := mul_div_cancel₀ _ hr'.ne'
  have hzero : p 0 = 1 - r * a := by
    rw [Fin.sum_univ_succ] at ht
    linarith
  have hp : 0 < a := by
    let _ : Nonempty (Fin r) := ⟨⟨0, hr⟩⟩
    exact div_pos (Finset.sum_pos (fun i _ ↦ hpos i) Finset.univ_nonempty) hr'
  have hsmall : a < flat r := by
    let _ : Nonempty (Fin r) := ⟨⟨0, hr⟩⟩
    have hs := Finset.sum_lt_sum_of_nonempty Finset.univ_nonempty
      (fun i _ ↦ hlt i)
    simp only [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul] at hs
    exact (mul_lt_mul_iff_right₀ hr').mp (ha.trans_lt hs)
  have hsum : ∑ i, z i = b * (r * a - r * flat r) := by
    simp only [he, ← Finset.mul_sum, Finset.sum_sub_distrib, Finset.sum_const,
      Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, ha]
  refine ⟨⟨a, ht, hzero, hp, hsmall, ?_, ?_⟩, ?_⟩
  · intro i hi
    let j : Fin r := ⟨i.val - 1, by omega⟩
    have hj : j.succ = i := Fin.ext (by simp [j]; omega)
    rw [← hj]
    exact (hlt j).le
  · intro i hi
    let j : Fin r := ⟨i.val - 1, by omega⟩
    have hj : j.succ = i := Fin.ext (by simp [j]; omega)
    have h := (hw j).2.2 (by simp [j]; omega)
    rw [hsum, he, hj] at h
    have hm : (b * r) * a < (b * r) * p i := by linarith
    exact ((mul_lt_mul_iff_right₀ (mul_pos hb hr')).mp hm).le
  · have hj : (⟨r - 1, by omega⟩ : Fin r).succ = Fin.last r :=
      Fin.ext (by simp; omega)
    rw [← hj]
    exact hpos _

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (data : IIDSample P ((model r v).law 0))

private theorem peak_eq (n : ℕ) (ω : Ω) (hp : 0 < freq data n ω (Fin.last r)) :
    peak (observations data n ω) = r + 1 := by
  apply le_antisymm (peak_le.mpr fun i ↦ (data.obs i ω).isLt)
  by_contra hbad
  have hnone (i : ℕ) (hi : i ∈ Finset.range n) : data.obs i ω ≠ Fin.last r := by
    intro he
    have hl := le_peak (observations data n ω) ⟨i, Finset.mem_range.mp hi⟩
    apply hbad
    change (data.obs i ω).val + 1 ≤ _ at hl
    rw [he] at hl
    exact hl
  apply hp.ne'
  unfold freq empiricalMean
  rw [Finset.sum_eq_zero (fun i hi ↦ ite_eq_right (hnone i hi)), smul_zero]

def fails (n : ℕ) : Set Ω :=
  {ω | (¬ ∃ z, FixedEndpointFit domain (observations data n ω) (r + 1) z) ∧
    ¬ ∃ m z, GlobalFit domain (observations data n ω) m z}

theorem failure_region (hr : 2 ≤ r) :
    ∀ᶠ n in atTop, (normalizedScore data cells n) ⁻¹' window r ⊆ fails data n := by
  have hs : Tendsto (fun n : ℕ ↦ √(n : ℝ)) atTop atTop :=
    Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  have hu : 0 < flat r := by unfold flat; positivity
  filter_upwards [eventually_gt_atTop 0, hs.eventually (eventually_gt_atTop (3 / flat r))]
    with n hn h
  intro ω hw
  obtain ⟨⟨a, ha⟩, hp⟩ := window_cone (by omega : 0 < r) (freq_sum data n hn ω)
    (by positivity : 0 < √(n : ℝ)) ((div_lt_iff₀ hu).mp h)
    (frequencies data n hn ω) hw
  exact ⟨ha.no_fixed hr, ha.no_global hr hn (peak_eq data n ω hp)⟩

theorem window_probability (hr : 2 ≤ r) (v : ℝ) :
    0 < normal r v (window r) := by
  let _ : (normal r v).IsOpenPosMeasure := full_support (cells_moments r v).posDef
  exact (open_window r).measure_pos (normal r v) (nonempty_window (by omega))

variable [IsProbabilityMeasure P]

/-- A Gaussian lower bound for simultaneous nonattainment at fixed and
estimated endpoints. The law of the sample is uniform for every shift. -/
theorem failure_bound (hr : 2 ≤ r) :
    normal r v (window r) ≤ liminf (fun n ↦ P (fails data n)) atTop := by
  have hc := clt data
  have hlim : normal r v (window r) ≤
      liminf (fun n ↦ (P.map (normalizedScore data cells n)) (window r)) atTop := by
    have h := ProbabilityMeasure.le_liminf_measure_open_of_tendsto hc.tendsto (open_window r)
    change ((normal r v).map id) (window r) ≤ _ at h
    rwa [Measure.map_id] at h
  refine hlim.trans (liminf_le_liminf ?_)
  filter_upwards [failure_region data hr] with n hn
  rw [Measure.map_apply_of_aemeasurable (hc.forall_aemeasurable n)
    (open_window r).measurableSet]
  exact measure_mono hn

theorem nonattainment (hr : 2 ≤ r) :
    0 < liminf (fun n ↦ P (fails data n)) atTop :=
  (window_probability hr v).trans_le (failure_bound data hr)

/-- The maximization premise of `both_limit` cannot hold at zero exponent,
even if the endpoint can be estimated on a sample-dependent event. -/
theorem no_ordinary_fit (hr : 2 ≤ r) (z : ℕ → Ω → ℝ × ℝ) :
    ¬ ShapeFits data shapes z := by
  intro ht
  unfold ShapeFits at ht
  apply (nonattainment data hr).not_ge
  rw [← ht.liminf_eq]
  refine liminf_le_liminf (Eventually.of_forall fun n ↦ measure_mono ?_)
  intro ω h hfit
  rcases hfit with hf | ⟨m, hf⟩
  · exact h.1 ⟨_, hf⟩
  · exact h.2 ⟨m, _, hf⟩

end Nonattainment

end
end Asymptotics.ZipfMandelbrot.Exponent.Uniform
end
