module

public import Mathlib.Analysis.InnerProductSpace.PiL2
public import Mathlib.Analysis.Normed.Lp.MeasurableSpace
public import Mathlib.MeasureTheory.Function.L1Space.Integrable
public import Mathlib.Probability.Independence.Basic

import Mathlib.MeasureTheory.Measure.Real

/-!
# Pre-Exit Events, Ball Truncation Maps, and Ottaviani's Maximal Inequality

Foundational definitions and moment-free maximal inequalities for partial sums
$S_k = \sum_{i < k} X_i$ of mutually independent random vectors:

1. **Partial-sum pre-exit events**: `ProbabilityTheory.preExitLt` and `ProbabilityTheory.preExitLe`
   recording strict and weak norm bounds up to horizon $k$ in $\mathbb{R}^d$, with antitonicity,
   threshold boundary exclusions, and Borel measurability.
2. **Norm-ball truncation maps**: `MeasureTheory.truncBall` and `MeasureTheory.truncClosedBall` on
   seminormed and normed additive commutative groups, with indicator identifications, uniform norm
   bounds, Borel measurability, `MemLp` and Bochner integrability on finite measure spaces, and
   boundary separation at nonzero vectors.
3. **Ottaviani's maximal inequality**: moment-free excursion bounds in general $(\alpha, \beta)$ and
   symmetric $2\alpha$ forms on any second-countable Borel-measurable seminormed additive
   commutative group.

## Main declarations

* `ProbabilityTheory.preExitLt`, `ProbabilityTheory.preExitLe`: strict and weak pre-exit events up
  to horizon $k$ for partial sums in $\mathbb{R}^d$.
* `MeasureTheory.truncBall`, `MeasureTheory.truncClosedBall`: open-ball and closed-ball truncation
  maps on seminormed additive commutative groups, with Borel measurability and `MemLp` APIs.
* `ProbabilityTheory.measureReal_exists_add_le_norm_sum_range_le_of_tail_le`,
  `ProbabilityTheory.measureReal_exists_le_norm_sum_range_le_of_tail_le`: Ottaviani's maximal
  inequality in general $(\alpha, \beta)$ and symmetric $2\alpha$ forms.
-/

public section

section PrefixCylinderHelpers
open Set
namespace ProbabilityTheory

private lemma sum_range_prefix_ite {α : Type*} [AddCommMonoid α] (f : ℕ → α) {k j : ℕ}
    (hj : j ≤ k) :
    (∑ i : Finset.range k, if (i : ℕ) < j then f i else 0) = ∑ i ∈ Finset.range j, f i := by
  rw [Finset.sum_coe_sort (Finset.range k) (fun i ↦ if i < j then f i else 0), ← Finset.sum_filter]
  congr 1; ext i; simp only [Finset.mem_filter, Finset.mem_range]; omega

private lemma continuous_prefixSum_ite {E : Type*} [SeminormedAddCommGroup E] (k j : ℕ) :
    Continuous (fun x : Finset.range k → E ↦
      ‖∑ i : Finset.range k, if (i : ℕ) < j then x i else 0‖) := by
  refine continuous_norm.comp (continuous_finsetSum Finset.univ fun i _ ↦ ?_)
  by_cases hij : (i : ℕ) < j
  · simpa only [hij, ↓reduceIte] using continuous_apply i
  · simpa only [hij, ↓reduceIte] using continuous_const

private lemma preExit_eq_preimage {Ω E : Type*} [SeminormedAddCommGroup E] (p : ℝ → Prop)
    (X : ℕ → Ω → E) (k : ℕ) :
    {ω : Ω | ∀ j ≤ k, p ‖∑ i ∈ Finset.range j, X i ω‖} = (fun ω (i : Finset.range k) ↦ X i ω) ⁻¹'
      (⋂ j ∈ Finset.range (k + 1),
        {x : Finset.range k → E | p ‖∑ i : Finset.range k, if (i : ℕ) < j then x i else 0‖}) := by
  ext ω; simp only [mem_preimage, mem_iInter, Finset.mem_range, Nat.lt_succ_iff, Set.mem_ofPred_eq]
  exact ⟨fun h j hj ↦ (sum_range_prefix_ite (fun i ↦ X i ω) hj).symm ▸ h j hj,
    fun h j hj ↦ sum_range_prefix_ite (fun i ↦ X i ω) hj ▸ h j hj⟩

private lemma measurableSet_preExitLt_prefix {E : Type*} [SeminormedAddCommGroup E]
    [SecondCountableTopology E] [MeasurableSpace E] [OpensMeasurableSpace E] (ε : ℝ) (k : ℕ) :
    MeasurableSet (⋂ j ∈ Finset.range (k + 1),
      {x : Finset.range k → E | ‖∑ i : Finset.range k, if (i : ℕ) < j then x i else 0‖ < ε}) :=
  Finset.measurableSet_biInter _ fun j _ ↦
    (isOpen_lt (continuous_prefixSum_ite k j) continuous_const).measurableSet

private lemma measurableSet_preExitLe_prefix {E : Type*} [SeminormedAddCommGroup E]
    [SecondCountableTopology E] [MeasurableSpace E] [OpensMeasurableSpace E] (M : ℝ) (k : ℕ) :
    MeasurableSet (⋂ j ∈ Finset.range (k + 1),
      {x : Finset.range k → E | ‖∑ i : Finset.range k, if (i : ℕ) < j then x i else 0‖ ≤ M}) :=
  Finset.measurableSet_biInter _ fun j _ ↦
    (isClosed_le (continuous_prefixSum_ite k j) continuous_const).measurableSet

end ProbabilityTheory
end PrefixCylinderHelpers

section PreExitEvents
open Set
namespace ProbabilityTheory
variable {Ω : Type*} {d : ℕ}

/-- Strict pre-exit event $\{\omega \mid \forall j \le k,\; \|\sum_{i < j} X_i(\omega)\| <
\varepsilon\}$ up to horizon $k$ in $\mathbb{R}^d$. -/
def preExitLt (X : ℕ → Ω → EuclideanSpace ℝ (Fin d)) (ε : ℝ) (k : ℕ) : Set Ω :=
  {ω : Ω | ∀ j ≤ k, ‖∑ i ∈ Finset.range j, X i ω‖ < ε}
/-- Unfolding definition of `ProbabilityTheory.preExitLt`. -/
theorem preExitLt_def (X : ℕ → Ω → EuclideanSpace ℝ (Fin d)) (ε : ℝ) (k : ℕ) :
    preExitLt X ε k = {ω : Ω | ∀ j ≤ k, ‖∑ i ∈ Finset.range j, X i ω‖ < ε} := by rfl
/-- Membership characterization of `ProbabilityTheory.preExitLt`. -/
@[simp, grind =]
theorem mem_preExitLt_iff {X : ℕ → Ω → EuclideanSpace ℝ (Fin d)} {ε : ℝ} {k : ℕ} {ω : Ω} :
    ω ∈ preExitLt X ε k ↔ ∀ j ≤ k, ‖∑ i ∈ Finset.range j, X i ω‖ < ε := by rfl

/-- `ProbabilityTheory.preExitLt` is antitone in the horizon $k$. -/
theorem preExitLt_antitone (X : ℕ → Ω → EuclideanSpace ℝ (Fin d)) (ε : ℝ) :
    Antitone (preExitLt X ε) := fun _ _ hkl _ hω j hj ↦ hω j (hj.trans hkl)

/-- For $\varepsilon \le 0$, `ProbabilityTheory.preExitLt` contains no sample points. -/
theorem notMem_preExitLt_of_nonpos {X : ℕ → Ω → EuclideanSpace ℝ (Fin d)} {ε : ℝ} (hε : ε ≤ 0)
    (k : ℕ) (ω : Ω) : ω ∉ preExitLt X ε k :=
  fun h ↦ not_lt_of_ge hε (by simpa using h 0 (Nat.zero_le k))

/-- Weak pre-exit event $\{\omega \mid \forall j \le k,\; \|\sum_{i < j} X_i(\omega)\| \le M\}$ up
to horizon $k$ in $\mathbb{R}^d$. -/
def preExitLe (X : ℕ → Ω → EuclideanSpace ℝ (Fin d)) (M : ℝ) (k : ℕ) : Set Ω :=
  {ω : Ω | ∀ j ≤ k, ‖∑ i ∈ Finset.range j, X i ω‖ ≤ M}
/-- Unfolding definition of `ProbabilityTheory.preExitLe`. -/
theorem preExitLe_def (X : ℕ → Ω → EuclideanSpace ℝ (Fin d)) (M : ℝ) (k : ℕ) :
    preExitLe X M k = {ω : Ω | ∀ j ≤ k, ‖∑ i ∈ Finset.range j, X i ω‖ ≤ M} := by rfl
/-- Membership characterization of `ProbabilityTheory.preExitLe`. -/
@[simp, grind =]
theorem mem_preExitLe_iff {X : ℕ → Ω → EuclideanSpace ℝ (Fin d)} {M : ℝ} {k : ℕ} {ω : Ω} :
    ω ∈ preExitLe X M k ↔ ∀ j ≤ k, ‖∑ i ∈ Finset.range j, X i ω‖ ≤ M := by rfl

/-- `ProbabilityTheory.preExitLe` is antitone in the horizon $k$. -/
theorem preExitLe_antitone (X : ℕ → Ω → EuclideanSpace ℝ (Fin d)) (M : ℝ) :
    Antitone (preExitLe X M) := fun _ _ hkl _ hω j hj ↦ hω j (hj.trans hkl)

/-- Every strict pre-exit event is contained in the weak pre-exit event at the same threshold. -/
theorem preExitLt_subset_preExitLe (X : ℕ → Ω → EuclideanSpace ℝ (Fin d)) (ε : ℝ) (k : ℕ) :
    preExitLt X ε k ⊆ preExitLe X ε k := fun _ hω j hj ↦ (hω j hj).le

/-- For $M < 0$, `ProbabilityTheory.preExitLe` contains no sample points. -/
theorem notMem_preExitLe_of_neg {X : ℕ → Ω → EuclideanSpace ℝ (Fin d)} {M : ℝ} (hM : M < 0)
    (k : ℕ) (ω : Ω) : ω ∉ preExitLe X M k :=
  fun h ↦ not_le_of_gt hM (by simpa using h 0 (Nat.zero_le k))

/-- Measurability of `ProbabilityTheory.preExitLt` when every coordinate $X_i$ is measurable. -/
theorem measurableSet_preExitLt [MeasurableSpace Ω] {X : ℕ → Ω → EuclideanSpace ℝ (Fin d)}
    (hX : ∀ i, Measurable (X i)) (ε : ℝ) (k : ℕ) : MeasurableSet (preExitLt X ε k) := by
  rw [preExitLt_def, preExit_eq_preimage (· < ε) X k]
  exact (measurableSet_preExitLt_prefix ε k).preimage (Measurable.of_eval fun i ↦ hX i)

/-- Measurability of `ProbabilityTheory.preExitLe` when every coordinate $X_i$ is measurable. -/
theorem measurableSet_preExitLe [MeasurableSpace Ω] {X : ℕ → Ω → EuclideanSpace ℝ (Fin d)}
    (hX : ∀ i, Measurable (X i)) (M : ℝ) (k : ℕ) : MeasurableSet (preExitLe X M k) := by
  rw [preExitLe_def, preExit_eq_preimage (· ≤ M) X k]
  exact (measurableSet_preExitLe_prefix M k).preimage (Measurable.of_eval fun i ↦ hX i)

end ProbabilityTheory
end PreExitEvents

section BallTruncationMaps
open scoped NNReal ENNReal
namespace MeasureTheory

section Seminormed
variable {E : Type*} [SeminormedAddCommGroup E]

/-- Open-ball truncation map $\tau_{< r}(x) = x$ if $\|x\| < r$ and $0$ otherwise. -/
noncomputable def truncBall (r : ℝ) (x : E) : E := if ‖x‖ < r then x else 0
/-- Unfolding definition of `MeasureTheory.truncBall`. -/
theorem truncBall_def (r : ℝ) : truncBall (E := E) r = fun x ↦ if ‖x‖ < r then x else 0 := by rfl
/-- Pointwise evaluation of `MeasureTheory.truncBall`. -/
@[simp, grind =]
theorem truncBall_apply (r : ℝ) (x : E) : truncBall r x = if ‖x‖ < r then x else 0 := by rfl

/-- Identification of `MeasureTheory.truncBall` with `(Metric.ball 0 r).indicator id`. -/
theorem truncBall_eq_indicator (r : ℝ) :
    truncBall (E := E) r = (Metric.ball (0 : E) r).indicator id := by
  ext x; by_cases hx : ‖x‖ < r <;> simp [Metric.mem_ball, dist_zero_right, hx]

/-- On the open ball $\|x\| < r$, `MeasureTheory.truncBall` acts as the identity. -/
theorem truncBall_of_lt {r : ℝ} {x : E} (h : ‖x‖ < r) : truncBall r x = x := by simp [h]

/-- Outside the open ball ($r \le \|x\|$), `MeasureTheory.truncBall` vanishes. -/
theorem truncBall_of_le {r : ℝ} {x : E} (h : r ≤ ‖x‖) : truncBall r x = 0 := by simp [not_lt.mpr h]
/-- `MeasureTheory.truncBall` maps $0$ to $0$ at every radius $r \in \mathbb{R}$. -/
@[grind =]
theorem truncBall_zero (r : ℝ) : truncBall r (0 : E) = 0 := by simp

/-- Uniform norm bound $\|\tau_{< r}(x)\| \le \max(r, 0)$ valid for all $r \in \mathbb{R}$. -/
theorem norm_truncBall_le_max (r : ℝ) (x : E) : ‖truncBall r x‖ ≤ max r 0 := by
  rw [truncBall_apply]; split_ifs with h
  · exact h.le.trans (le_max_left r 0)
  · simp

/-- For nonnegative radius $r \ge 0$, $\|\tau_{< r}(x)\| \le r$. -/
theorem norm_truncBall_le {r : ℝ} (hr : 0 ≤ r) (x : E) : ‖truncBall r x‖ ≤ r :=
  (norm_truncBall_le_max r x).trans (max_eq_left hr).le

/-- Borel measurability of `MeasureTheory.truncBall` when open sets in $E$ are measurable. -/
theorem measurable_truncBall [MeasurableSpace E] [OpensMeasurableSpace E] (r : ℝ) :
    Measurable (truncBall (E := E) r) :=
  truncBall_eq_indicator (E := E) r ▸ measurable_id.indicator measurableSet_ball

/-- Closed-ball truncation map $\tau_{\le r}(x) = x$ if $\|x\| \le r$ and $0$ otherwise. -/
noncomputable def truncClosedBall (r : ℝ) (x : E) : E := if ‖x‖ ≤ r then x else 0
/-- Unfolding definition of `MeasureTheory.truncClosedBall`. -/
theorem truncClosedBall_def (r : ℝ) :
    truncClosedBall (E := E) r = fun x ↦ if ‖x‖ ≤ r then x else 0 := by rfl
/-- Pointwise evaluation of `MeasureTheory.truncClosedBall`. -/
@[simp, grind =]
theorem truncClosedBall_apply (r : ℝ) (x : E) : truncClosedBall r x = if ‖x‖ ≤ r then x else 0 := by
  rfl

/-- Identification of `MeasureTheory.truncClosedBall` with the indicator of `Metric.closedBall`. -/
theorem truncClosedBall_eq_indicator (r : ℝ) :
    truncClosedBall (E := E) r = (Metric.closedBall (0 : E) r).indicator id := by
  ext x; by_cases hx : ‖x‖ ≤ r <;> simp [Metric.mem_closedBall, dist_zero_right, hx]

/-- On the closed ball $\|x\| \le r$, `MeasureTheory.truncClosedBall` acts as the identity. -/
theorem truncClosedBall_of_le {r : ℝ} {x : E} (h : ‖x‖ ≤ r) : truncClosedBall r x = x := by simp [h]

/-- Outside the closed ball ($r < \|x\|$), `MeasureTheory.truncClosedBall` vanishes. -/
theorem truncClosedBall_of_lt {r : ℝ} {x : E} (h : r < ‖x‖) : truncClosedBall r x = 0 := by
  simp [not_le.mpr h]
/-- `MeasureTheory.truncClosedBall` maps $0$ to $0$ at every radius $r \in \mathbb{R}$. -/
@[grind =]
theorem truncClosedBall_zero (r : ℝ) : truncClosedBall r (0 : E) = 0 := by simp

/-- Uniform norm bound $\|\tau_{\le r}(x)\| \le \max(r, 0)$ valid for all $r \in \mathbb{R}$. -/
theorem norm_truncClosedBall_le_max (r : ℝ) (x : E) : ‖truncClosedBall r x‖ ≤ max r 0 := by
  rw [truncClosedBall_apply]; split_ifs with h
  · exact h.trans (le_max_left r 0)
  · simp

/-- For nonnegative radius $r \ge 0$, $\|\tau_{\le r}(x)\| \le r$. -/
theorem norm_truncClosedBall_le {r : ℝ} (hr : 0 ≤ r) (x : E) : ‖truncClosedBall r x‖ ≤ r :=
  (norm_truncClosedBall_le_max r x).trans (max_eq_left hr).le

/-- Borel measurability of `MeasureTheory.truncClosedBall` when open sets in $E$ are measurable. -/
theorem measurable_truncClosedBall [MeasurableSpace E] [OpensMeasurableSpace E] (r : ℝ) :
    Measurable (truncClosedBall (E := E) r) :=
  truncClosedBall_eq_indicator (E := E) r ▸ measurable_id.indicator measurableSet_closedBall

end Seminormed

section Normed
variable {E : Type*} [NormedAddCommGroup E]

/-- Composition of `MeasureTheory.truncBall` with an almost-everywhere measurable map into a
second-countable Borel-measurable normed group belongs to $\mathcal{L}^p$ on a finite measure
space. -/
theorem memLp_truncBall_comp {Ω : Type*} [MeasurableSpace Ω] {μ : Measure Ω} [IsFiniteMeasure μ]
    [SecondCountableTopology E] [MeasurableSpace E] [OpensMeasurableSpace E]
    {X : Ω → E} (hX : AEMeasurable X μ) (r : ℝ) (p : ℝ≥0∞) :
    MemLp (fun ω ↦ truncBall r (X ω)) p μ :=
  MemLp.of_bound ((measurable_truncBall r).comp_aemeasurable hX).aestronglyMeasurable
    (max r 0) (Filter.Eventually.of_forall fun ω ↦ norm_truncBall_le_max r (X ω))

/-- Bochner integrability of `MeasureTheory.truncBall` composed with an almost-everywhere measurable
map on a finite measure space. -/
theorem integrable_truncBall_comp {Ω : Type*} [MeasurableSpace Ω] {μ : Measure Ω}
    [IsFiniteMeasure μ] [SecondCountableTopology E] [MeasurableSpace E] [OpensMeasurableSpace E]
    {X : Ω → E} (hX : AEMeasurable X μ) (r : ℝ) : Integrable (fun ω ↦ truncBall r (X ω)) μ :=
  (memLp_truncBall_comp hX r 1).integrable le_rfl

/-- Composition of `MeasureTheory.truncClosedBall` with an almost-everywhere measurable map into a
second-countable Borel-measurable normed group belongs to $\mathcal{L}^p$ on a finite measure
space. -/
theorem memLp_truncClosedBall_comp {Ω : Type*} [MeasurableSpace Ω] {μ : Measure Ω}
    [IsFiniteMeasure μ] [SecondCountableTopology E] [MeasurableSpace E] [OpensMeasurableSpace E]
    {X : Ω → E} (hX : AEMeasurable X μ) (r : ℝ) (p : ℝ≥0∞) :
    MemLp (fun ω ↦ truncClosedBall r (X ω)) p μ :=
  MemLp.of_bound ((measurable_truncClosedBall r).comp_aemeasurable hX).aestronglyMeasurable
    (max r 0) (Filter.Eventually.of_forall fun ω ↦ norm_truncClosedBall_le_max r (X ω))

/-- Bochner integrability of `MeasureTheory.truncClosedBall` composed with an almost-everywhere
measurable map on a finite measure space. -/
theorem integrable_truncClosedBall_comp {Ω : Type*} [MeasurableSpace Ω] {μ : Measure Ω}
    [IsFiniteMeasure μ] [SecondCountableTopology E] [MeasurableSpace E] [OpensMeasurableSpace E]
    {X : Ω → E} (hX : AEMeasurable X μ) (r : ℝ) : Integrable (fun ω ↦ truncClosedBall r (X ω)) μ :=
  (memLp_truncClosedBall_comp hX r 1).integrable le_rfl

/-- At every nonzero vector $x \ne 0$, $\tau_{< \|x\|}(x) = 0 \ne x = \tau_{\le \|x\|}(x)$. -/
theorem truncBall_norm_self_ne_truncClosedBall_norm_self {x : E} (hx : x ≠ 0) :
    truncBall ‖x‖ x ≠ truncClosedBall ‖x‖ x := by
  rw [truncBall_of_le le_rfl, truncClosedBall_of_le le_rfl]; exact hx.symm

end Normed
end MeasureTheory

end BallTruncationMaps

section OttavianiMaximalInequality
open MeasureTheory Filter Set
open scoped Topology NNReal ENNReal
namespace ProbabilityTheory

private lemma exists_measurable_ae_eq_indepFun {Ω E : Type*} [MeasurableSpace Ω]
    [MeasurableSpace E] {μ : Measure Ω} {X : ℕ → Ω → E}
    (hX : ∀ k, AEMeasurable (X k) μ) (hind : iIndepFun X μ) :
    ∃ X' : ℕ → Ω → E, (∀ k, Measurable (X' k)) ∧ (∀ k, X' k =ᵐ[μ] X k) ∧ iIndepFun X' μ :=
  ⟨fun k ↦ (hX k).mk (X k), fun k ↦ (hX k).measurable_mk,
    fun k ↦ (hX k).ae_eq_mk.symm, hind.congr fun k ↦ (hX k).ae_eq_mk⟩

/-- **Ottaviani's Maximal Inequality**: for almost-everywhere measurable, mutually independent maps
$X_0, \dots, X_{N - 1} : \Omega \to E$ into a second-countable Borel-measurable seminormed additive
commutative group $E$ and $\alpha, \beta, c \in \mathbb{R}$, if
$\mu_{\mathbb{R}}(\{\|\sum_{i = k}^{N - 1} X_i\| \ge \alpha\}) \le c$ for every $0 \le k \le N$,
then $(1 - c)\,\mu_{\mathbb{R}}(\{\exists k \le N,\; \|\sum_{i < k} X_i\| \ge \alpha + \beta\})
\le \mu_{\mathbb{R}}(\{\|\sum_{i < N} X_i\| \ge \beta\})$. -/
theorem measureReal_exists_add_le_norm_sum_range_le_of_tail_le
    {Ω E : Type*} [MeasurableSpace Ω] {μ : Measure Ω} [SeminormedAddCommGroup E]
    [SecondCountableTopology E] [MeasurableSpace E] [OpensMeasurableSpace E]
    {X : ℕ → Ω → E} (hX : ∀ k, AEMeasurable (X k) μ) (hind : iIndepFun X μ) (N : ℕ) {α β c : ℝ}
    (htail : ∀ k ≤ N, μ.real {ω : Ω | α ≤ ‖∑ i ∈ Finset.Ico k N, X i ω‖} ≤ c) :
    (1 - c) * μ.real {ω : Ω | ∃ k ≤ N, α + β ≤ ‖∑ i ∈ Finset.range k, X i ω‖} ≤
      μ.real {ω : Ω | β ≤ ‖∑ i ∈ Finset.range N, X i ω‖} := by
  have := hind.isProbabilityMeasure
  obtain ⟨X', hX'_meas, hX'_eq, hind'⟩ := exists_measurable_ae_eq_indepFun hX hind
  have h_all : ∀ᵐ ω ∂μ, ∀ k, X' k ω = X k ω := ae_all_iff.mpr hX'_eq
  let S : ℕ → Ω → E := fun k ω ↦ ∑ i ∈ Finset.range k, X' i ω
  let H : ℕ → Set Ω := fun k ↦ {ω : Ω | (∀ j < k, ‖S j ω‖ < α + β) ∧ α + β ≤ ‖S k ω‖}
  let B : ℕ → Set Ω := fun k ↦ {ω : Ω | ‖∑ i ∈ Finset.Ico k N, X' i ω‖ < α}
  let SH : ∀ k, Set (Finset.range k → E) := fun k ↦
    (⋂ j ∈ Finset.range k,
      {x | ‖∑ i : Finset.range k, if (i : ℕ) < j then x i else 0‖ < α + β}) ∩
      {x | α + β ≤ ‖∑ i : Finset.range k, x i‖}
  let SB : ∀ k, Set (Finset.Ico k N → E) := fun k ↦ {y | ‖∑ i : Finset.Ico k N, y i‖ < α}
  have hSH_meas (k : ℕ) : MeasurableSet (SH k) :=
    (Finset.measurableSet_biInter _ fun j _ ↦
      (isOpen_lt (continuous_prefixSum_ite k j) continuous_const).measurableSet).inter
      (isClosed_le continuous_const (continuous_norm.comp
        (continuous_finsetSum Finset.univ fun i _ ↦ continuous_apply i))).measurableSet
  have hSB_meas (k : ℕ) : MeasurableSet (SB k) :=
    (isOpen_lt (continuous_norm.comp
      (continuous_finsetSum Finset.univ fun i _ ↦ continuous_apply i))
      continuous_const).measurableSet
  have hH_pre (k : ℕ) : H k = (fun ω (i : Finset.range k) ↦ X' i ω) ⁻¹' SH k := by
    ext ω; simp only [H, SH, mem_preimage, mem_inter_iff, mem_iInter, Finset.mem_range,
      Set.mem_ofPred_eq, S]
    rw [Finset.sum_coe_sort (Finset.range k) (fun i ↦ X' i ω)]
    exact and_congr_left fun _ ↦
      ⟨fun h j hj ↦ (sum_range_prefix_ite (fun i ↦ X' i ω) hj.le).symm ▸ h j hj,
        fun h j hj ↦ sum_range_prefix_ite (fun i ↦ X' i ω) hj.le ▸ h j hj⟩
  have hB_pre (k : ℕ) : B k = (fun ω (i : Finset.Ico k N) ↦ X' i ω) ⁻¹' SB k := by
    ext ω; simp only [B, SB, mem_preimage, Set.mem_ofPred_eq]
    rw [Finset.sum_coe_sort (Finset.Ico k N) (fun i ↦ X' i ω)]
  have hH_meas (k : ℕ) : MeasurableSet (H k) :=
    hH_pre k ▸ (hSH_meas k).preimage (Measurable.of_eval fun i ↦ hX'_meas i)
  have hB_meas (k : ℕ) : MeasurableSet (B k) :=
    hB_pre k ▸ (hSB_meas k).preimage (Measurable.of_eval fun i ↦ hX'_meas i)
  have hH_disj : Pairwise fun k₁ k₂ ↦ Disjoint (H k₁) (H k₂) := fun k₁ k₂ hne ↦
    Set.disjoint_left.mpr fun _ h₁ h₂ ↦ (lt_or_gt_of_ne hne).elim
      (fun hlt ↦ not_lt_of_ge h₁.2 (h₂.1 k₁ hlt)) (fun hgt ↦ not_lt_of_ge h₂.2 (h₁.1 k₂ hgt))
  have h_un_H : (⋃ k ∈ Finset.range (N + 1), H k) = {ω : Ω | ∃ k ≤ N, α + β ≤ ‖S k ω‖} := by
    classical
    ext ω; simp only [mem_iUnion, Finset.mem_range, Nat.lt_succ_iff, exists_prop, Set.mem_ofPred_eq]
    refine ⟨fun ⟨k, hk, _, hge⟩ ↦ ⟨k, hk, hge⟩, fun hex ↦ ?_⟩
    let k₀ := Nat.find hex; have hk₀ := Nat.find_spec hex
    refine ⟨k₀, hk₀.1, ⟨fun j hj ↦ ?_, hk₀.2⟩⟩
    have hmin := Nat.find_min hex hj; push Not at hmin; exact hmin (hj.le.trans hk₀.1)
  have h_ind_mul (k : ℕ) : μ.real (H k ∩ B k) = μ.real (H k) * μ.real (B k) := by
    have hdisj : Disjoint (Finset.range k) (Finset.Ico k N) :=
      Finset.disjoint_left.mpr fun _ h1 h2 ↦ by
        simp only [Finset.mem_range, Finset.mem_Ico] at h1 h2; omega
    have hind_fg := hind'.indepFun_finset (Finset.range k) (Finset.Ico k N) hdisj hX'_meas
    rw [hH_pre k, hB_pre k, measureReal_def, measureReal_def, measureReal_def,
      indepFun_iff_measure_inter_preimage_eq_mul.mp hind_fg _ _ (hSH_meas k) (hSB_meas k),
      ENNReal.toReal_mul]
  have h_B_ge (k : ℕ) (hk : k ≤ N) : 1 - c ≤ μ.real (B k) := by
    have h1 := probReal_compl_eq_one_sub (hB_meas k) (μ := μ)
    rw [show (B k)ᶜ = {ω : Ω | α ≤ ‖∑ i ∈ Finset.Ico k N, X' i ω‖} by ext; simp [B]] at h1
    have htail' : μ.real {ω : Ω | α ≤ ‖∑ i ∈ Finset.Ico k N, X' i ω‖} ≤ c :=
      (measureReal_congr (by filter_upwards [h_all] with ω hω; simp only [hω])).trans_le
        (htail k hk)
    linarith
  have h_sub : (⋃ k ∈ Finset.range (N + 1), H k ∩ B k) ⊆ {ω : Ω | β ≤ ‖S N ω‖} := by
    intro ω hω; simp only [mem_iUnion, Finset.mem_range, Nat.lt_succ_iff, mem_inter_iff] at hω
    obtain ⟨k, hk, ⟨_, hSk⟩, hBk⟩ := hω
    have h_tri : ‖S k ω‖ ≤ ‖S N ω‖ + ‖∑ i ∈ Finset.Ico k N, X' i ω‖ := by
      have h_split := (Finset.sum_range_add_sum_Ico (fun i ↦ X' i ω) hk).symm
      calc ‖S k ω‖ = ‖S N ω - ∑ i ∈ Finset.Ico k N, X' i ω‖ := by
            rw [show S N ω = S k ω + ∑ i ∈ Finset.Ico k N, X' i ω from h_split,
              add_sub_cancel_right]
        _ ≤ ‖S N ω‖ + ‖∑ i ∈ Finset.Ico k N, X' i ω‖ := norm_sub_le _ _
    simp only [Set.mem_ofPred_eq]; have hBk' : ‖∑ i ∈ Finset.Ico k N, X' i ω‖ < α := hBk; linarith
  rw [measureReal_congr (by filter_upwards [h_all] with ω hω; simp only [S, hω] :
      ({ω : Ω | ∃ k ≤ N, α + β ≤ ‖∑ i ∈ Finset.range k, X i ω‖} : Set Ω) =ᵐ[μ]
        {ω : Ω | ∃ k ≤ N, α + β ≤ ‖S k ω‖}),
    measureReal_congr (by filter_upwards [h_all] with ω hω; simp only [S, hω] :
      ({ω : Ω | β ≤ ‖∑ i ∈ Finset.range N, X i ω‖} : Set Ω) =ᵐ[μ] {ω : Ω | β ≤ ‖S N ω‖}),
    ← h_un_H, measureReal_biUnion_finset (fun k₁ _ k₂ _ hne ↦ hH_disj hne) (fun k _ ↦ hH_meas k),
    Finset.mul_sum]
  refine (Finset.sum_le_sum fun k hk ↦ ?_).trans
    ((measureReal_biUnion_finset
      (fun k₁ _ k₂ _ hne ↦ (hH_disj hne).mono inter_subset_left inter_subset_left)
      (fun k _ ↦ (hH_meas k).inter (hB_meas k))).symm.trans_le (measureReal_mono h_sub))
  rw [h_ind_mul k, mul_comm (μ.real (H k))]
  exact mul_le_mul_of_nonneg_right (h_B_ge k (Nat.lt_succ_iff.mp (Finset.mem_range.mp hk)))
    measureReal_nonneg

/-- Symmetric $2\alpha$ form of **Ottaviani's Maximal Inequality** ($\beta = \alpha$): if
$\mu_{\mathbb{R}}(\{\|\sum_{i = k}^{N - 1} X_i\| \ge \alpha\}) \le c$ for all $0 \le k \le N$, then
$(1 - c)\,\mu_{\mathbb{R}}(\{\exists k \le N,\; \|\sum_{i < k} X_i\| \ge 2\alpha\}) \le
\mu_{\mathbb{R}}(\{\|\sum_{i < N} X_i\| \ge \alpha\})$. -/
theorem measureReal_exists_le_norm_sum_range_le_of_tail_le
    {Ω E : Type*} [MeasurableSpace Ω] {μ : Measure Ω} [SeminormedAddCommGroup E]
    [SecondCountableTopology E] [MeasurableSpace E] [OpensMeasurableSpace E]
    {X : ℕ → Ω → E} (hX : ∀ k, AEMeasurable (X k) μ) (hind : iIndepFun X μ) (N : ℕ) {α c : ℝ}
    (htail : ∀ k ≤ N, μ.real {ω : Ω | α ≤ ‖∑ i ∈ Finset.Ico k N, X i ω‖} ≤ c) :
    (1 - c) * μ.real {ω : Ω | ∃ k ≤ N, 2 * α ≤ ‖∑ i ∈ Finset.range k, X i ω‖} ≤
      μ.real {ω : Ω | α ≤ ‖∑ i ∈ Finset.range N, X i ω‖} := by
  simpa only [two_mul] using
    measureReal_exists_add_le_norm_sum_range_le_of_tail_le (β := α) hX hind N htail

end ProbabilityTheory
end OttavianiMaximalInequality
