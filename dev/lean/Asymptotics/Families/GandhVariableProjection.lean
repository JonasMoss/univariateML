module

public import Asymptotics.Families.GandhVariableClearance

/-!
# The constrained score limit with skew free at zero tail

On a slice the normal to the active tail constraint is the projection
of the tail axis. When tail is held it vanishes, leaving the ordinary
inverse-information Gaussian. When tail is fitted it gives the
Fisher-metric projection. The sample comparison uses different sides
of the Taylor bound at the estimate and at a bounded trial.

## Deviations

The generic theorem requires a consistent exact fit with probability
tending to one in normal coordinates.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport

open Asymptotics.GandhSkew

namespace Asymptotics.GandhVariable.Boundary

noncomputable section

variable {p q u v : E} {x z : ℝ}

open GandhBoundary (N W obs)
open RealInnerProductSpace

/-! ## Projection onto the free half-space -/

section

open RealInnerProductSpace Asymptotics.Held Asymptotics.LocalLaw

variable {d n : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "V" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

def matrix (p : E) (e : Fin d ↪ Fin 4) := (I p).submatrix e e

def restricted (p : E) (e : Fin d ↪ Fin 4) (z : ℝ) :=
  (includeCoordinates e).adjoint (S (p, z))

theorem block (hp : pack p ∈ domain) (e : Fin d ↪ Fin 4) :
    ScoreMoments N (restricted p e) (matrix p e) := by
  rw [matrix, ← includeCoordinates_information]
  exact scoreMoments_restrict (moments hp).1 _ (includeCoordinates_isometry e).injective

def normal (e : Fin d ↪ Fin 4) : V :=
  (includeCoordinates e).adjoint (EuclideanSpace.single 2 (1 : ℝ))

def project (p : E) (e : Fin d ↪ Fin 4) :=
  Face.project (normal e) (op (matrix p e)⁻¹ (normal e))

def oracle (p : E) (e : Fin d ↪ Fin 4) (s : IIDSample P N)
    (n : ℕ) (ω : Ω) :=
  project p e (op (matrix p e)⁻¹ (normalizedScore s (restricted p e) n ω))

def curve (p : E) (e : Fin d ↪ Fin 4) (s : IIDSample P N) (n : ℕ) (ω : Ω) :=
  Face.criterion (op (matrix p e)) (normalizedScore s (restricted p e) n ω)

theorem oracle_clt (hp : pack p ∈ domain) (e : Fin d ↪ Fin 4)
    (s : IIDSample P N) :
    TendstoInDistribution (oracle p e s) atTop (project p e) (fun _ ↦ P)
      (multivariateGaussian 0 (matrix p e)⁻¹) :=
  ((block hp e).inverse_information_clt s).continuous_comp (Face.continuous_project _ _)

theorem normal_inner (e : Fin d ↪ Fin 4) (a : V) :
    ⟪normal e, a⟫ = includeCoordinates e a 2 := by
  rw [normal, ContinuousLinearMap.adjoint_inner_left]
  simp [EuclideanSpace.inner_single_left]

theorem normal_pos (hp : pack p ∈ domain) {e : Fin d ↪ Fin 4} (ha : normal e ≠ 0) :
    0 < ⟪normal e, op (matrix p e)⁻¹ (normal e)⟫ := by
  have hm := Matrix.posDef_inv_iff.mpr (block hp e).posDef
  rw [Matrix.inner_toEuclideanCLM]
  simpa using hm.dotProduct_mulVec_pos
    (show WithLp.ofLp (normal e) ≠ 0 from fun h ↦ ha (WithLp.ofLp_injective 2 h))

theorem project_id (p : E) {e : Fin d ↪ Fin 4} (h : normal e = 0) :
    project p e = id := by
  funext a
  simp [project, Face.project, h]

theorem tail_projection (hp : pack p ∈ domain) (e : Fin d ↪ Fin 4) (a : V) :
    ⟪normal e, project p e a⟫ = max 0 ⟪normal e, a⟫ := by
  by_cases h : normal e = 0
  · simp [h]
  exact Face.project_depth (normal_pos hp h) a

omit [IsProbabilityMeasure P] in
theorem gap (hp : pack p ∈ domain) (e : Fin d ↪ Fin 4)
    (s : IIDSample P N) : ∃ k > 0, ∀ n ω (a : V), 0 ≤ ⟪normal e, a⟫ →
      k/2 * ‖a - oracle p e s n ω‖^2 ≤
        curve p e s n ω a - curve p e s n ω (oracle p e s n ω) := by
  have hm := block hp e
  let L := op (matrix p e)
  have hpos (a : V) (ha : a ≠ 0) : 0 < ⟪L a, a⟫ := by
    unfold L
    rw [real_inner_comm, Matrix.inner_toEuclideanCLM]
    simpa using hm.posDef.dotProduct_mulVec_pos
      (show WithLp.ofLp a ≠ 0 from fun h ↦ ha (WithLp.ofLp_injective 2 h))
  have hsym (a b : V) : ⟪L a, b⟫ = ⟪L b, a⟫ :=
    (information_inner_comm hm.posDef.isHermitian a b).trans (real_inner_comm _ _)
  obtain ⟨k, hk, hb⟩ := exists_quadratic_lower_bound L hpos
  have hinv (a : V) : L (op (matrix p e)⁻¹ a) = a := by
    unfold L
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv _ ((Matrix.isUnit_iff_isUnit_det _).mp hm.posDef.isUnit), map_one]
    rfl
  let H : Face.Information L := ⟨hsym, k, hk, hb⟩
  refine ⟨k, hk, fun n ω a ha ↦ ?_⟩
  by_cases h : normal e = 0
  · unfold oracle
    rw [project_id p h]
    exact Face.ambient_growth H (hinv _) _
  · exact Face.project_growth H (hinv _) (hinv _) (normal_pos hp h) ha

theorem norm_inc (e : Fin d ↪ Fin 4) (a : V) : ‖includeCoordinates e a‖ = ‖a‖ := by
  simpa [dist_eq_norm] using (includeCoordinates_isometry e).dist_eq a 0

omit [IsProbabilityMeasure P] in
theorem curve_eq (p : E) (e : Fin d ↪ Fin 4)
    (s : IIDSample P N) (hn : 0 < n) (ω : Ω) (a : V) :
    curve p e s n ω (sqrt (n : ℝ) • a) =
      n * ⟪op (I p) (includeCoordinates e a), includeCoordinates e a⟫ / 2 -
        ∑ i, ⟪S (p, obs s n ω i), includeCoordinates e a⟫ := by
  have hs : 0 < sqrt (n : ℝ) := by positivity
  simp only [curve, Face.criterion, normalizedScore, map_smul, real_inner_smul_left,
    real_inner_smul_right]
  rw [← mul_assoc (sqrt (n : ℝ)) (sqrt (n : ℝ))⁻¹, mul_inv_cancel₀ hs.ne', one_mul,
    ← mul_assoc, ← pow_two, sq_sqrt (Nat.cast_nonneg n), matrix,
    ← includeCoordinates_information, information_quadratic]
  rw [← Fin.sum_univ_eq_sum_range, sum_inner]
  simp only [restricted, obs, ContinuousLinearMap.adjoint_inner_left]

end

/-! ## Relative error on the empirical event -/

section

open RealInnerProductSpace Asymptotics.Held

variable {n d : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {ε δ c M R : ℝ} {F : ℝ → ℝ}
local notation "V" => EuclideanSpace ℝ (Fin d)

def total (p : E) (z : Fin n → ℝ) (v : E) := ∑ i, loss p (z i) v

theorem clear {v : V} {z : Fin n → ℝ} (hg : Good p z ε c M F) (hm : 0 < M)
    (hb : n * ‖v‖ ^ 2 ≤ R ^ 2) (ha : M * R ^ 2 * ‖v‖ ≤ 1 / 8) (i : Fin n) :
    W c (z i) * ‖v‖ ≤ 1 := by
  have hu : W c (z i)^3 ≤ (n : ℝ) * M :=
    (Finset.single_le_sum (f := fun j ↦ W c (z j)^3) (fun j _ ↦ by unfold W; positivity)
      (Finset.mem_univ i)).trans hg.2.1
  have h : (W c (z i) * ‖v‖)^3 ≤ 1 / 8 := by
    rw [mul_pow]
    linarith only [mul_le_mul_of_nonneg_right hu (pow_nonneg (norm_nonneg v) 3),
      mul_le_mul_of_nonneg_right hb (mul_nonneg hm.le (norm_nonneg v)), ha]
  by_contra! h'
  linarith [pow_le_pow_left₀ (by norm_num : (0 : ℝ) ≤ 1) h'.le 3]

theorem compare_quadratic (s : IIDSample P N) (hn : 0 < n) (ω : Ω)
    (e : Fin d ↪ Fin 4) (a : V) (hG : Good p (obs s n ω) ε c M F) :
    |(∑ i, quadratic p (obs s n ω i) (includeCoordinates e a)) +
      curve p e s n ω (sqrt (n : ℝ) • a)| ≤ n * ε * ‖a‖ ^ 2 / 2 := by
  let L := (∑ i, T (p, obs s n ω i)) +
    (n : ℝ) • Matrix.toEuclideanCLM (𝕜 := ℝ) (I p)
  let v := includeCoordinates e a
  have hh : |⟪L v, v⟫| ≤ n * ε * ‖v‖ ^ 2 := by
    rw [sq, ← mul_assoc]
    exact (abs_real_inner_le_norm (L v) v).trans (mul_le_mul_of_nonneg_right
      ((L.le_opNorm _).trans (mul_le_mul_of_nonneg_right hG.2.2 (norm_nonneg _)))
      (norm_nonneg _))
  have ht : |⟪L v, v⟫ / 2| ≤ n * ε * ‖v‖ ^ 2 / 2 := by
    rw [abs_div, abs_of_pos (by norm_num : (0 : ℝ) < 2)]
    gcongr
  rw [curve_eq _ _ _ hn]
  simp only [quadratic, Finset.sum_add_distrib, ← Finset.sum_div]
  simp only [L, v, add_apply, sum_apply, smul_apply, inner_add_left, sum_inner,
    real_inner_smul_left, norm_inc] at ht
  convert ht using 2
  ring

theorem compare_error (s : IIDSample P N) (hn : 0 < n) (ω : Ω)
    (e : Fin d ↪ Fin 4) (a : V) (hε : 0 < ε) (hG : Good p (obs s n ω) (ε / 2) c M F)
    (t : ℝ) (ht : |t| = 1)
    (h : ∀ i, t * (loss p (obs s n ω i) (includeCoordinates e a) -
      quadratic p (obs s n ω i) (includeCoordinates e a)) ≤ F (obs s n ω i) * ‖a‖ ^ 2) :
    t * (total p (obs s n ω) (includeCoordinates e a) +
      curve p e s n ω (sqrt (n : ℝ) • a)) ≤ ε * ‖sqrt (n : ℝ) • a‖^2 := by
  have hx := compare_quadratic s hn ω e a hG
  let k := curve p e s n ω (sqrt (n : ℝ) • a)
  let q := ∑ i, quadratic p (obs s n ω i) (includeCoordinates e a)
  have hm : t * (q+k) ≤ n * (ε / 2) * ‖a‖ ^ 2 / 2 := by
    refine (le_abs_self _).trans ?_
    rw [abs_mul, ht, one_mul]
    exact hx
  have hy := Finset.sum_le_sum (s := Finset.univ) (fun i _ ↦ h i)
  rw [← Finset.mul_sum, Finset.sum_sub_distrib, ← Finset.sum_mul] at hy
  have hb := hy.trans (mul_le_mul_of_nonneg_right hG.1 (sq_nonneg _))
  rw [GandhZeroOracle.scale_sq]
  unfold total
  unfold k q at hm
  linarith only [hb, hm, mul_nonneg (mul_nonneg (Nat.cast_nonneg (α := ℝ) n) hε.le)
    (sq_nonneg ‖a‖)]

end

/-! ## Comparison of the likelihood products -/

section

open Asymptotics.Held

variable {d n : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {ε δ c M R : ℝ} {F : ℝ → ℝ}
local notation "V" => EuclideanSpace ℝ (Fin d)

def Best (p : E) (e : Fin d ↪ Fin 4) (z : Fin n → ℝ) (a : V) : Prop :=
  pack (p + includeCoordinates e a) ∈ domain ∧
    ∀ b : V, pack (p + includeCoordinates e b) ∈ domain →
      likelihood n (quantile (pack p) ∘ z) (pack (p + includeCoordinates e b)) ≤
        likelihood n (quantile (pack p) ∘ z) (pack (p + includeCoordinates e a))

theorem product {z : Fin n → ℝ} {e : Fin d ↪ Fin 4} {a b : V} (hn : 0 < n)
    (hm : Best p e z a)
    (hb : ∀ i, p + includeCoordinates e b ∈ feasible (quantile (pack p) (z i))) :
    (∀ i, p + includeCoordinates e a ∈ feasible (quantile (pack p) (z i))) ∧
    total p z (includeCoordinates e b) ≤ total p z (includeCoordinates e a) := by
  let x := quantile (pack p) ∘ z
  have hprod : 0 < likelihood n x (pack (p + includeCoordinates e b)) :=
    Finset.prod_pos fun i _ ↦ (GandhTail.pos_iff _ _ _).mpr (hb i).2
  have hle := hm.2 b (hb ⟨0, hn⟩).1
  have hprod' := hprod.trans_le hle
  refine ⟨fun i ↦ ⟨hm.1, (GandhTail.pos_iff _ _ _).mp (GandhSkew.feasible hprod' i)⟩, ?_⟩
  simp only [total, loss, Finset.sum_sub_distrib]
  refine sub_le_sub ?_ le_rfl
  have he (u : E) (hu : 0 < likelihood n x (pack u)) :
      log (likelihood n x (pack u)) = ∑ i, ell (quantile (pack p) (z i)) u :=
    Real.log_prod (fun i _ ↦ (GandhSkew.feasible hu i).ne')
  rw [← he _ hprod, ← he _ hprod']
  exact Real.log_le_log hprod hle

theorem compare_trial (s : IIDSample P N) (hn : 0 < n) (ω : Ω) (e : Fin d ↪ Fin 4)
    (a b : V) (hε : 0 < ε) (hG : Good p (obs s n ω) (ε / 2) c M F)
    (hB : Budget p δ c F) (ha : ‖a‖ < δ) (hb : ‖b‖ < δ)
    (hta : 0 ≤ includeCoordinates e a 2) (htb : 0 ≤ includeCoordinates e b 2)
    (hs : ∀ i, W c (obs s n ω i) * ‖b‖ ≤ 1)
    (hm : Best p e (obs s n ω) a) :
    let qa := curve p e s n ω (sqrt (n : ℝ) • a)
    let qb := curve p e s n ω (sqrt (n : ℝ) • b)
    let ca := min qa (-total p (obs s n ω) (includeCoordinates e a))
    let cb := max qb (-total p (obs s n ω) (includeCoordinates e b))
    |ca-qa| ≤ ε*(1+‖sqrt (n : ℝ) • a‖^2) ∧ |cb-qb| ≤ ε*(1+‖sqrt (n : ℝ) • b‖^2) ∧
      ca ≤ cb + ε := by
  have hsafe (i : Fin n) := (hB (obs s n ω i) _ ((norm_inc e b).trans_lt hb) htb).2
    (by rw [norm_inc]; exact hs i)
  obtain ⟨hfeas, hle⟩ := product hn hm (b := b) (fun i ↦ (hsafe i).1)
  refine GandhZeroOracle.clipped hε (sq_nonneg _) (sq_nonneg _) ?_ ?_ hle
  · have h := compare_error s hn ω e a hε hG 1 (by norm_num)
    rw [← one_mul (total _ _ _ + _)]
    apply h
    intro i
    rw [one_mul, ← norm_inc e a]
    exact (hB _ _ ((norm_inc e a).trans_lt ha) hta).1 (hfeas i)
  · have h := compare_error s hn ω e b hε hG (-1) (by norm_num)
    rw [← neg_one_mul]
    apply h
    intro i
    rw [neg_one_mul, ← norm_inc e b]
    exact neg_le_abs _ |>.trans (hsafe i).2

end

/-! ## Convergence in probability to the quadratic oracle -/

section

open Asymptotics.Held Asymptotics.LocalLaw

variable {d : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "V" => EuclideanSpace ℝ (Fin d)

def Maximizes (p : E) (e : Fin d ↪ Fin 4) (s : IIDSample P N)
    (θ : V) (m : EstimatorSequence Ω V) : Prop :=
  Tendsto (fun n ↦ P {ω | ¬ Best p e (obs s n ω) (m.estimate n ω - θ)}) atTop (𝓝 0)

omit [IsProbabilityMeasure P] in
private theorem on_event (ht : p 2 = 0) (e : Fin d ↪ Fin 4)
    (s : IIDSample P N)
    {n : ℕ} (ω : Ω) (u b : V) (hb2 : 0 ≤ ⟪normal e, b⟫)
    {r ε c M R : ℝ} {f : ℝ → ℝ} (hM : 0 < M) (hε : 0 < ε)
    (hbudget : Budget p r c f)
    (htrial : 0 < n ∧ ∀ a : V, ‖sqrt (n : ℝ) • a‖ ≤ R →
      ‖a‖ < r ∧ n * ‖a‖ ^ 2 ≤ R ^ 2 ∧ M * R ^ 2 * ‖a‖ ≤ 1 / 8)
    (hu : ‖u‖ < r) (hF : Best p e (obs s n ω) u)
    (hG : Good p (obs s n ω) (ε / 2) c M f) (hR : ‖b‖ ≤ R) :
    let a := sqrt (n : ℝ) • u
    let v := (sqrt (n : ℝ))⁻¹ • b
    let qa := curve p e s n ω a
    let qb := curve p e s n ω b
    let ca := min qa (-total p (obs s n ω) (includeCoordinates e u))
    let cb := max qb (-total p (obs s n ω) (includeCoordinates e v))
    0 ≤ ⟪normal e, a⟫ ∧ |ca - qa| ≤ ε * (1 + ‖a‖ ^ 2) ∧
      |cb - qb| ≤ ε * (1 + ‖b‖ ^ 2) ∧ ca ≤ cb + ε := by
  intro a v qa qb ca cb
  have hn' : 0 < sqrt (n : ℝ) := sqrt_pos.mpr (by exact_mod_cast htrial.1)
  have hu2 : 0 ≤ includeCoordinates e u 2 := by
    have h : 0 ≤ p 2 + includeCoordinates e u 2 := hF.1.2
    rwa [ht, zero_add] at h
  have hua : 0 ≤ ⟪normal e, u⟫ := by rwa [normal_inner]
  have hv2 : 0 ≤ includeCoordinates e v 2 := by
    rw [← normal_inner]
    unfold v
    rw [real_inner_smul_right]
    exact mul_nonneg (inv_nonneg.mpr hn'.le) hb2
  refine ⟨?_, ?_⟩
  · unfold a
    rw [real_inner_smul_right]
    exact mul_nonneg hn'.le hua
  have hb : sqrt (n : ℝ) • v = b := smul_inv_smul₀ hn'.ne' _
  obtain ⟨hv, hv', hv''⟩ := htrial.2 v (by rw [hb]; exact hR)
  have hc' := compare_trial s htrial.1 ω e u v hε hG
    hbudget hu hv hu2 hv2 (clear (v := v) hG hM hv' hv'') hF
  dsimp only at hc'
  rw [hb] at hc'
  exact hc'

theorem expansion (hp : pack p ∈ domain) (ht : p 2 = 0) (e : Fin d ↪ Fin 4)
    (s : IIDSample P N) (θ : V) (m : EstimatorSequence Ω V)
    (hc : Consistent P m.estimate θ) (hm : Maximizes p e s θ m) :
    TendstoInMeasure P (fun n ω ↦ rootNError m.estimate θ n ω - oracle p e s n ω)
      atTop (fun _ ↦ 0) := by
  have hbounded := boundedInProbability_of_limit (oracle_clt hp e s)
  obtain ⟨k, hk, hgap⟩ := gap hp e s
  let a := rootNError m.estimate θ
  let b := oracle p e s
  let u := fun n ω ↦ m.estimate n ω - θ
  let v := fun (n : ℕ) ω ↦ (sqrt (n : ℝ))⁻¹ • b n ω
  let qa := fun n ω ↦ curve p e s n ω (a n ω)
  let qb := fun n ω ↦ curve p e s n ω (b n ω)
  refine (LocalLaw.tendsto_of_comparison (a := a) (qa := qa) (qb := qb)
    (Aa := fun n ω ↦ min (qa n ω) (-total p (obs s n ω) (includeCoordinates e (u n ω))))
    (Ab := fun n ω ↦ max (qb n ω) (-total p (obs s n ω) (includeCoordinates e (v n ω))))
    hk hbounded ?_).1
  intro ε hε R η hη
  obtain ⟨r, hr, c, f, hf, hi, hsmall, hbudget⟩ := budget hp ht (half_pos hε)
  obtain ⟨M, hM, hgood⟩ := good hp s c (half_pos hε) hf hi hsmall
  have hnear := tendstoInMeasure_iff_dist.mp hc r hr
  let C := fun n ↦ {ω | r ≤ dist (m.estimate n ω) θ}
  let F := fun n ↦ {ω | ¬ Best p e (obs s n ω) (u n ω)}
  let G := fun n ↦ {ω | ¬ Good p (obs s n ω) (ε / 2) c M f}
  have hbad : Tendsto (fun n ↦ P (C n) + P (F n) + P (G n)) atTop (𝓝 0) := by
    have hh := (hnear.add (show Tendsto (fun n ↦ P (F n)) atTop (𝓝 0) from hm)).add hgood
    simpa only [zero_add] using hh
  filter_upwards [hbad.eventually (Iio_mem_nhds hη),
    GandhZeroOracle.trial (d := d) (R := R) hM hr] with n hn htrial
  refine ⟨(C n ∪ F n ∪ G n)ᶜ, ?_, fun ω hω hR ↦ ?_⟩
  · rw [compl_compl]
    exact ((measure_union_le _ _).trans
      (add_le_add (measure_union_le _ _) le_rfl)).trans_lt hn
  simp only [C, F, G, mem_compl_iff, mem_union, mem_ofPred_eq, not_or, not_le, not_not] at hω
  obtain ⟨⟨hC, hF⟩, hG⟩ := hω
  have hb2 : 0 ≤ ⟪normal e, b n ω⟫ := by
    unfold b oracle
    rw [tail_projection hp]
    exact le_max_left _ _
  have hu : ‖u n ω‖ < r := by rwa [dist_eq_norm] at hC
  have he := on_event ht e s ω (u n ω) (b n ω) hb2 hM hε hbudget htrial hu hF hG hR
  exact ⟨hgap n ω (a n ω) he.1, he.2⟩

def ProjectedLimit (P : Measure Ω) (p : E) (e : Fin d ↪ Fin 4)
    (θ : V) (m : EstimatorSequence Ω V) [IsProbabilityMeasure P] : Prop :=
  (matrix p e).PosDef ∧
    TendstoInDistribution (rootNError m.estimate θ) atTop (project p e) (fun _ ↦ P)
      (multivariateGaussian 0 (matrix p e)⁻¹)

theorem asymptotic (hp : pack p ∈ domain) (ht : p 2 = 0) (e : Fin d ↪ Fin 4)
    (s : IIDSample P N) (θ : V) (m : EstimatorSequence Ω V)
    (hc : Consistent P m.estimate θ) (hm : Maximizes p e s θ m) :
    ProjectedLimit P p e θ m := by
  refine ⟨(block hp e).posDef, ?_⟩
  exact limit_of_sub_tendstoInMeasure (oracle_clt hp e s)
    (fun n ↦ (((m.measurable_estimate n).sub_const _).const_smul (sqrt (n : ℝ))).aemeasurable)
    (expansion hp ht e s θ m hc hm)

end


end
end Asymptotics.GandhVariable.Boundary
end
