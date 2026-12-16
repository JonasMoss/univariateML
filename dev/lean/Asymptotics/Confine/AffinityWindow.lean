module

public import Asymptotics.Confine.Restriction
public import Asymptotics.Basic.AffinityTest
public import Asymptotics.Basic.LogWindow
public import Asymptotics.Basic.PolynomialNet

set_option linter.style.header false

/-! # Localization by square-root likelihood tests on a finite net

A polynomial lower bound on the sampled true densities permits a
deterministic additive error in each square-root ratio. This only needs
a uniform pointwise Lipschitz bound on the densities, even for unbounded
supports. A net of the outer part of the neighbourhood keeps all its
centres far enough from truth for the affinity bound to apply.

## Deviations

The conclusion is pointwise in the true law. The window is wider than
a root-n neighbourhood and the likelihood tolerance is one natural
logarithm unit for the whole sample.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory
open scoped ENNReal

namespace Asymptotics.AffinityWindow

variable {E X Ω : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
  [MeasurableSpace X] [MeasurableSpace Ω] {ν : Measure X}
  {P : Measure Ω} [IsProbabilityMeasure P]

/-- A trial at distance at most n^(-k-5) from a centre increases each root
ratio by at most n^(-2) when the true density is at least n^(-k). -/
theorem ratio_le {a b t C n : ℝ} {k : ℕ} (hn : 0 < n) (hC : C ≤ n)
    (ht : (n ^ k)⁻¹ ≤ t) (hb : 0 ≤ b) (h : a - b ≤ C * (n ^ (k + 5))⁻¹) :
    √(a / t) ≤ √(b / t) + (n ^ 2)⁻¹ := by
  have ht' : 0 < t := lt_of_lt_of_le (by positivity) ht
  have hdiff : (a - b) / t ≤ ((n ^ 2)⁻¹)^2 := by
    rw [div_le_iff₀ ht']
    calc
      _ ≤ n * (n ^ (k + 5))⁻¹ := h.trans (by gcongr)
      _ = ((n ^ 2)⁻¹)^2 * (n ^ k)⁻¹ := by rw [pow_add]; field_simp
      _ ≤ _ := by gcongr
  rw [sub_div] at hdiff
  exact sqrt_le_iff.mpr ⟨by positivity, by
    nlinarith only [hdiff, sq_sqrt (div_nonneg hb ht'.le),
      mul_nonneg (sqrt_nonneg (b / t)) (show 0 ≤ (n ^ 2)⁻¹ by positivity)]⟩

omit [NormedAddCommGroup E] [NormedSpace ℝ E] [IsProbabilityMeasure P] in
private theorem net_union {T : Finset E} {B : E → Set Ω} {n d : ℕ} (hn : 0 < n)
    (hc : T.card ≤ n ^ d)
    (h : ∀ z ∈ T, P (B z) ≤ ENNReal.ofReal (exp (1 / 2) * ((n : ℝ) ^ (d + 1))⁻¹)) :
    P (⋃ z ∈ T, B z) ≤ ENNReal.ofReal (exp (1 / 2) / (n : ℝ)) := by
  apply (measure_biUnion_finset_le T B).trans
  refine (Finset.sum_le_sum h).trans ?_
  rw [Finset.sum_const,nsmul_eq_mul,← ENNReal.ofReal_natCast,
    ← ENNReal.ofReal_mul (by positivity)]
  apply ENNReal.ofReal_le_ofReal
  have hcard : (T.card : ℝ) ≤ (n : ℝ) ^ d := by exact_mod_cast hc
  calc
    _ ≤ (n : ℝ) ^ d * (exp (1 / 2) * ((n : ℝ) ^ (d + 1))⁻¹) := by gcongr
    _ = _ := by rw [pow_succ]; field_simp

noncomputable def rootRatio (f : X → E → ℝ) (p z : E) (x : X) :=
  √(f x z / f x p)

noncomputable def upper (f : X → E → ℝ) (p : E) (n : ℕ) (z : E) (x : X) :=
  rootRatio f p z x + ((n : ℝ) ^ 2)⁻¹

noncomputable def logL (f : X → E → ℝ) (x : X) (q : E) : EReal :=
  if f x q = 0 then ⊥ else (log (f x q) : EReal)

/-- The bad event includes every trial within one unit of truth, even
when the set of maximizers does not have a measurable graph. -/
def Outside (s : IIDSample P ν) (f : X → E → ℝ) (p : E) (S : Set E)
    (r : ℝ) (n : ℕ) : Set Ω :=
  {w | ∃ q ∈ S, r ≤ ‖q - p‖ ∧
    extendedTotal s (logL f) n w p ≤ extendedTotal s (logL f) n w q + 1}

variable {p : E} {f : X → E → ℝ} {S : Set E} {k n : ℕ} {C R c K : ℝ}

omit [NormedAddCommGroup E] [NormedSpace ℝ E] [IsProbabilityMeasure P] in
private theorem centre_test (s : IIDSample P ν) {q z : E} {w : Ω}
    (hn : 0 < (n : ℝ)) (hC : C ≤ n)
    (ht : ∀ i ∈ Finset.range n, ((n : ℝ) ^ k)⁻¹ ≤ f (s.obs i w) p)
    (hq : ∀ x, 0 ≤ f x q) (hz : ∀ x, 0 ≤ f x z)
    (hlip : ∀ x, f x q - f x z ≤ C * ((n : ℝ) ^ (k + 5))⁻¹)
    (h : extendedTotal s (logL f) n w p ≤ extendedTotal s (logL f) n w q + 1) :
    exp (-(1 : ℝ) / 2) ≤ ∏ i ∈ Finset.range n, upper f p n z (s.obs i w) := by
  have ht' (i) (hi : i ∈ Finset.range n) : 0 < f (s.obs i w) p :=
    lt_of_lt_of_le (by positivity) (ht i hi)
  have he : extendedTotal s (logL f) n w p =
      ∑ i ∈ Finset.range n, (log (f (s.obs i w) p) : EReal) :=
    Finset.sum_congr rfl fun i hi ↦ ite_eq_right (ht' i hi).ne'
  rw [he] at h
  refine (affinity_product_ge_one (Finset.range n) (f := fun i ↦ f (s.obs i w) q)
    ht' (fun _ _ ↦ hq _) h).trans ?_
  exact Finset.prod_le_prod₀ (fun _ _ ↦ sqrt_nonneg _) fun i hi ↦
    ratio_le hn hC (ht i hi) (hz _) (hlip _)

omit [NormedSpace ℝ E] in
private theorem test_bound [IsProbabilityMeasure ν] (s : IIDSample P ν) {z : E} {d : ℕ}
    (hc : 0 < c) (hK : 0 < K) (hz : K * logWindow n ≤ ‖z - p‖)
    (hm : Measurable (rootRatio f p z)) (hi : Integrable (rootRatio f p z) ν)
    (ha : (∫ x, rootRatio f p z x ∂ν) ≤ 1 - c * ‖z - p‖ ^ 2)
    (hb : ∀ b : ℝ, 0 ≤ b → b ≤ 1 - c * (K * logWindow n)^2 + ((n : ℝ)^2)⁻¹ →
      b^n ≤ ((n : ℝ)^(d + 1))⁻¹) :
    P {w | exp (-(1 : ℝ) / 2) ≤ ∏ i ∈ Finset.range n, upper f p n z (s.obs i w)} ≤
      ENNReal.ofReal (exp (1 / 2) * ((n : ℝ) ^ (d + 1))⁻¹) := by
  have hn (x : X) : 0 ≤ upper f p n z x := add_nonneg (sqrt_nonneg _) (by positivity)
  apply (affinity_test s (hm.add measurable_const) (hi.add (integrable_const _)) hn n).trans
  apply ENNReal.ofReal_le_ofReal
  apply mul_le_mul_of_nonneg_left _ (exp_pos _).le
  apply hb _ (integral_nonneg hn)
  unfold upper
  rw [integral_add hi (integrable_const _),integral_const, probReal_univ, one_smul]
  apply add_le_add_left
  apply ha.trans
  have h0 : 0 ≤ K * logWindow n := mul_nonneg hK.le (sqrt_nonneg _)
  exact sub_le_sub_left (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ h0 hz 2) hc.le) _

variable [FiniteDimensional ℝ E] [IsProbabilityMeasure ν]

/-- The outer part of a fixed ball is excluded uniformly over all trials.
No measurability of the supremum over the fitting set is needed. -/
theorem localize (s : IIDSample P ν) (hR : 0 < R) (hS : S ⊆ Metric.ball p R)
    (hC : 0 < C) (hc : 0 < c)
    (hn : ∀ q ∈ S, ∀ x, 0 ≤ f x q)
    (hm : ∀ z ∈ S, Measurable (rootRatio f p z))
    (hi : ∀ z ∈ S, Integrable (rootRatio f p z) ν)
    (ha : ∀ z ∈ S, (∫ x, rootRatio f p z x ∂ν) ≤ 1 - c * ‖z - p‖ ^ 2)
    (hlip : ∀ x, ∀ q ∈ S, ∀ z ∈ S, |f x q - f x z| ≤ C * ‖q - z‖)
    (ht : Tendsto (fun n : ℕ ↦ P {w | ¬ ∀ i ∈ Finset.range n,
      ((n : ℝ)^k)⁻¹ ≤ f (s.obs i w) p}) atTop (𝓝 0)) :
    ∃ K > 0, Tendsto (fun n ↦ P (Outside s f p S (K * logWindow n) n)) atTop (𝓝 0) := by
  obtain ⟨d,hnet⟩ := polynomial_net (p := p) hR (k + 5)
  obtain ⟨K,hK,hb⟩ := logWindow_exp_bound hc d
  have hr : Tendsto (fun n : ℕ ↦ ENNReal.ofReal (exp (1 / 2) / (n : ℝ))) atTop (𝓝 0) := by
    simpa only [Function.comp_apply,div_eq_mul_inv,mul_zero,ENNReal.ofReal_zero] using
      ENNReal.tendsto_ofReal ((tendsto_const_nhds (x := exp (1 / 2))).mul
        (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R := ℝ))))
  have hlim := ht.add hr
  rw [zero_add] at hlim
  refine ⟨K,hK,tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
    (Eventually.of_forall fun _ ↦ bot_le) ?_⟩
  filter_upwards [hnet,hb,eventually_gt_atTop (0 : ℕ),
    tendsto_natCast_atTop_atTop.eventually (eventually_ge_atTop C)] with n hnet hb hn' hC'
  let A := {q ∈ S | K * logWindow n ≤ ‖q - p‖}
  obtain ⟨T,hT,hcard,hcov⟩ := hnet A (fun _ h ↦ hS h.1)
  let B (z : E) := {w | exp (-(1 : ℝ) / 2) ≤
    ∏ i ∈ Finset.range n, upper f p n z (s.obs i w)}
  let F := {w | ¬ ∀ i ∈ Finset.range n, ((n : ℝ)^k)⁻¹ ≤ f (s.obs i w) p}
  have hu : P (⋃ z ∈ T, B z) ≤ ENNReal.ofReal (exp (1 / 2) / (n : ℝ)) := by
    refine net_union hn' hcard ?_
    intro z hz
    have h := hT hz
    exact test_bound s hc hK h.2 (hm z h.1) (hi z h.1) (ha z h.1) hb
  refine (measure_mono (t := F ∪ ⋃ z ∈ T, B z) ?_).trans
    ((measure_union_le _ _).trans (add_le_add le_rfl hu))
  rintro w ⟨q,hq,hd,hfit⟩
  by_cases ht' : ∀ i ∈ Finset.range n, ((n : ℝ)^k)⁻¹ ≤ f (s.obs i w) p
  · obtain ⟨z,hz,hnear⟩ := hcov q ⟨hq,hd⟩
    have hz' := (hT hz).1
    apply Or.inr
    refine mem_iUnion₂.mpr ⟨z,hz,centre_test s (by positivity) hC' ht'
      (hn q hq) (hn z hz') ?_ hfit⟩
    intro x
    exact ((le_abs_self _).trans (hlip x q hq z hz')).trans
      (mul_le_mul_of_nonneg_left hnear hC.le)
  · exact Or.inl ht'

omit [NormedSpace ℝ E] [FiniteDimensional ℝ E] [IsProbabilityMeasure ν] in
/-- A parameter-local estimate needs an independent exterior gap to rule
out distant trials. The exceptional event is shared by every competitor. -/
theorem promote (s : IIDSample P ν) {D : Set E} {t : X → ℝ} {δ : ℝ}
    (ht : ∀ᵐ x ∂ν, logL f x p = (t x : EReal))
    (hd : 0 < δ) (he : Excludes P (extendedMeanGap s t (logL f)) (D \ S) δ)
    (hloc : Tendsto (fun n ↦ P (Outside s f p S (K * logWindow n) n)) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (Outside s f p D (K * logWindow n) n)) atTop (𝓝 0) := by
  obtain ⟨G, hG, h⟩ := he.benchmark hd.le ht
  have hlim := hloc.add hG
  rw [zero_add] at hlim
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [(tendsto_natCast_atTop_atTop.atTop_mul_const hd).eventually
    (eventually_ge_atTop 1)] with n hn
  refine (measure_mono (t := Outside s f p S (K * logWindow n) n ∪ (G n)ᶜ) ?_).trans
    (measure_union_le _ _)
  rintro w ⟨q, hq, hr, hfit⟩
  by_cases hh : q ∈ S
  · exact Or.inl ⟨q, hh, hr, hfit⟩
  · right
    intro hw
    have h1 : (1 : EReal) ≤ ((n : ℝ) * δ : ℝ) := by exact_mod_cast hn
    exact (h n w hw q ⟨hq, hh⟩).not_ge (hfit.trans (add_le_add le_rfl h1))

omit [NormedSpace ℝ E] [FiniteDimensional ℝ E] [IsProbabilityMeasure ν] [IsProbabilityMeasure P] in
/-- Transfer simultaneous localization to any isometric coordinate slice,
including measurable fits with vanishing total optimization error. -/
theorem near_chart {F : Type*} [NormedAddCommGroup F] [MeasurableSpace F]
    (s : IIDSample P ν) {D : Set E} {g : F → E} {z : F}
    (hg : Isometry g) (hz : g z = p) (hp : p ∈ D) (hD : D ∩ range g ⊆ S)
    (hloc : Tendsto (fun n ↦ P (Outside s f p S (K * logWindow n) n)) atTop (𝓝 0))
    (m : EstimatorSequence Ω F) {slack : ℕ → Ω → ℝ}
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : NearMaximum P (extendedTotal s (fun x y ↦ logL f x (g y))) (g ⁻¹' D) m slack) :
    Tendsto (fun n ↦ P {w | K * logWindow n ≤ ‖m.estimate n w - z‖}) atTop (𝓝 0) := by
  rw [tendstoInMeasure_iff_norm] at hs
  have hlim := (hloc.add hfit).add (hs 1 zero_lt_one)
  simp only [zero_add] at hlim
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards with n
  let B := {w | ¬ (g (m.estimate n w) ∈ D ∧ ∀ q ∈ g ⁻¹' D,
    extendedTotal s (logL f) n w (g q) ≤
    extendedTotal s (logL f) n w (g (m.estimate n w)) + (slack n w : EReal))}
  let A := Outside s f p S (K * logWindow n) n
  refine (measure_mono (t := (A ∪ B) ∪ {w | 1 ≤ ‖slack n w - 0‖}) ?_).trans
    ((measure_union_le _ _).trans (add_le_add (measure_union_le _ _) le_rfl))
  intro w hw
  by_cases h1 : 1 ≤ ‖slack n w - 0‖
  · exact Or.inr h1
  left
  by_cases hb : w ∈ B
  · exact Or.inr hb
  left
  obtain ⟨hm, hmax⟩ := not_not.mp hb
  refine ⟨g (m.estimate n w), hD ⟨hm, mem_range_self _⟩, ?_, ?_⟩
  · rw [← hz, ← dist_eq_norm, hg.dist_eq, dist_eq_norm]
    exact hw
  · have h0 := hmax z (show g z ∈ D by rwa [hz])
    rw [hz] at h0
    rw [sub_zero, Real.norm_eq_abs] at h1
    have hh : slack n w ≤ 1 := (le_abs_self _).trans (le_of_not_ge h1)
    exact h0.trans (add_le_add le_rfl (by exact_mod_cast hh))

end Asymptotics.AffinityWindow
