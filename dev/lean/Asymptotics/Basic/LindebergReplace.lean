module

public import Mathlib.Probability.Independence.Integration
import Mathlib.Algebra.Order.Chebyshev
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-! # Finite Lindeberg replacement for vector sums

Replace one summand at a time in a bounded test. Independence lets us
integrate over the other summands after proving each one-step estimate at
a deterministic translation. The linear and quadratic coefficients of
the expansion therefore need no regularity as functions of the base point.

## Deviations

The two arrays live on a common space. Pairs of summands are independent
across indices, with arbitrary dependence within each pair. The cubic
remainder bound is an input.
-/

@[expose] public section
open MeasureTheory ProbabilityTheory
namespace Asymptotics.LindebergReplace
noncomputable section

variable {Ω I : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

section Hybrid
variable {E : Type*} [MeasurableSpace E] [AddCommMonoid E] [MeasurableAdd₂ E]
    {F : E → ℝ} {Z X Y : Ω → E}

private theorem bounded_integrable {S : Type*} [MeasurableSpace S] {μ : Measure S}
    [IsFiniteMeasure μ] {f : S → ℝ} (hf : Measurable f) (hb : ∀ x, |f x| ≤ 1) :
    Integrable f μ :=
  (integrable_const (1 : ℝ)).mono' hf.aestronglyMeasurable
    (Filter.Eventually.of_forall fun x ↦ by simpa using hb x)

private theorem condition_sum (hf : Measurable F) (hb : ∀ x, |F x| ≤ 1)
    (hz : Measurable Z) (hx : Measurable X) (hi : IndepFun Z X P) :
    (∫ ω, F (Z ω + X ω) ∂P) = ∫ z, (∫ ω, F (z + X ω) ∂P) ∂P.map Z := by
  let g := fun p : E × E ↦ F (p.1 + p.2)
  have hg : Measurable g := hf.comp (measurable_fst.add measurable_snd)
  have h := integral_map (μ := P) (hz.prodMk hx).aemeasurable hg.aestronglyMeasurable
  rw [hi.map_prod_eq_prod_map_map hz.aemeasurable hx.aemeasurable,
    integral_prod g (bounded_integrable hg fun p ↦ hb _)] at h
  refine h.symm.trans (integral_congr_ae (Filter.Eventually.of_forall fun z ↦ ?_))
  exact integral_map hx.aemeasurable
    (hf.comp (measurable_const.add measurable_id)).aestronglyMeasurable

private theorem translated_integrable (hf : Measurable F) (hb : ∀ x, |F x| ≤ 1)
    (hx : Measurable X) : Integrable (fun z ↦ ∫ ω, F (z + X ω) ∂P) (P.map Z) := by
  have hg : Measurable (fun p : E × Ω ↦ F (p.1 + X p.2)) :=
    hf.comp (measurable_fst.add (hx.comp measurable_snd))
  exact (bounded_integrable (μ := (P.map Z).prod P) hg fun p ↦ hb _).integral_prod_left

theorem replace_one_le (hf : Measurable F) (hb : ∀ x, |F x| ≤ 1)
    (hz : Measurable Z) (hx : Measurable X) (hy : Measurable Y)
    (hi : IndepFun Z X P) (hj : IndepFun Z Y P) {e : ℝ}
    (h : ∀ z, (∫ ω, F (z + X ω) ∂P) - ∫ ω, F (z + Y ω) ∂P ≤ e) :
    (∫ ω, F (Z ω + X ω) ∂P) - ∫ ω, F (Z ω + Y ω) ∂P ≤ e := by
  rw [condition_sum hf hb hz hx hi, condition_sum hf hb hz hy hj,
    ← integral_sub (translated_integrable hf hb hx) (translated_integrable hf hb hy)]
  have hZ : IsProbabilityMeasure (P.map Z) :=
    (Measure.isProbabilityMeasure_map_iff hz.aemeasurable).mpr inferInstance
  exact (integral_mono ((translated_integrable hf hb hx).sub (translated_integrable hf hb hy))
    (integrable_const e) h).trans (by simp)

/-- A one-sided expectation bound uniform in the translation persists after
replacing all rows. The accumulated error is the sum of the signed bounds. -/
theorem replace_sum_le [Fintype I] (hf : Measurable F) (hb : ∀ x, |F x| ≤ 1)
    {A B : I → Ω → E} (ha : ∀ i, Measurable (A i)) (hb' : ∀ i, Measurable (B i))
    (hi : iIndepFun (fun i ω ↦ (A i ω, B i ω)) P) {e : I → ℝ}
    (h : ∀ i z, (∫ ω, F (z + A i ω) ∂P) - ∫ ω, F (z + B i ω) ∂P ≤ e i) :
    (∫ ω, F (∑ i, A i ω) ∂P) - ∫ ω, F (∑ i, B i ω) ∂P ≤ ∑ i, e i := by
  classical
  let M (s : Finset I) (i : I) := if i ∈ s then A i else B i
  have hm (s : Finset I) (i : I) : Measurable (M s i) := by
    unfold M
    split
    · exact ha i
    exact hb' i
  have hind (s : Finset I) : iIndepFun (M s) P := by
    let g (i : I) : E × E → E := if i ∈ s then Prod.fst else Prod.snd
    have hg (i : I) : Measurable (g i) := by
      unfold g
      split
      · exact measurable_fst
      exact measurable_snd
    convert hi.comp g hg using 1
    funext i ω
    by_cases h : i ∈ s <;> simp [M,g,h]
  let v (s : Finset I) := ∫ ω, F ((∑ j, M s j) ω) ∂P
  have step (i : I) (s : Finset I) (his : i ∉ s) : v (insert i s) - v s ≤ e i := by
    let t := Finset.univ.erase i
    have ht : i ∉ t := Finset.notMem_erase _ _
    have he : ∑ j ∈ t, M (insert i s) j = ∑ j ∈ t, M s j := by
      apply Finset.sum_congr rfl
      intro j hj
      simp [M, (Finset.mem_erase.mp hj).1]
    have h1 := (hind (insert i s)).indepFun_finsetSum_of_notMem (hm _) ht
    have h2 := (hind s).indepFun_finsetSum_of_notMem (hm _) ht
    have hx : M (insert i s) i = A i := ite_eq_left (Finset.mem_insert_self _ _)
    have hy : M s i = B i := ite_eq_right his
    rw [he, hx] at h1
    rw [hy] at h2
    have hz : Measurable (∑ j ∈ t, M s j) := by
      simp only [show (∑ j ∈ t, M s j) = fun ω ↦ ∑ j ∈ t, M s j ω from
        funext fun _ ↦ Finset.sum_apply _ _ _]
      exact Finset.measurable_sum _ (fun j _ ↦ hm s j)
    unfold v
    rw [← Finset.sum_erase_add Finset.univ (M (insert i s)) (Finset.mem_univ i),
      ← Finset.sum_erase_add Finset.univ (M s) (Finset.mem_univ i), hx, hy, he]
    exact replace_one_le hf hb hz (ha i) (hb' i) h1 h2 (h i)
  have many (s : Finset I) : v s - v ∅ ≤ ∑ i ∈ s, e i := by
    induction s using Finset.induction_on with
    | empty => simp
    | @insert i s his ih =>
      rw [Finset.sum_insert his]
      rw [← sub_add_sub_cancel _ (v s)]
      exact add_le_add (step i s his) ih
  simpa [v, M, Finset.sum_apply] using many Finset.univ

/-- A comparison uniform over translations survives convolution with all the
other summands. Both the number of rows and their distributions are arbitrary. -/
theorem replace_sum [Fintype I] (hf : Measurable F) (hb : ∀ x, |F x| ≤ 1)
    {A B : I → Ω → E} (ha : ∀ i, Measurable (A i)) (hb' : ∀ i, Measurable (B i))
    (hi : iIndepFun (fun i ω ↦ (A i ω, B i ω)) P) {e : I → ℝ}
    (h : ∀ i z, |(∫ ω, F (z + A i ω) ∂P) - ∫ ω, F (z + B i ω) ∂P| ≤ e i) :
    |(∫ ω, F (∑ i, A i ω) ∂P) - ∫ ω, F (∑ i, B i ω) ∂P| ≤ ∑ i, e i := by
  have hs : iIndepFun (fun i ω ↦ (B i ω, A i ω)) P :=
    hi.comp (fun _ ↦ Prod.swap) (fun _ ↦ measurable_swap)
  exact abs_sub_le_iff.mpr ⟨replace_sum_le hf hb ha hb' hi fun i z ↦ (le_abs_self _).trans (h i z),
    replace_sum_le hf hb hb' ha hs fun i z ↦
      (le_abs_self _).trans ((abs_sub_comm _ _).trans_le (h i z))⟩

end Hybrid

section Smooth

variable {J : Type*} [Fintype J]

/-- A cubic Taylor estimate in the sum norm, with the factor 1/2
incorporated into the quadratic coefficients. -/
structure SmoothTest (F : (J → ℝ) → ℝ) (M C : ℝ) : Prop where
  measurable : Measurable F
  bounded : ∀ x, |F x| ≤ 1
  second_nonneg : 0 ≤ M
  third_nonneg : 0 ≤ C
  expansion : ∀ z : J → ℝ, ∃ (l : J → ℝ) (q : J × J → ℝ),
    (∀ p, |q p| ≤ M) ∧ ∀ u : J → ℝ,
      |F (z + u) - (F z + ∑ j, l j * u j + ∑ p, q p * (u p.1 * u p.2))| ≤
        C * (∑ j, |u j|) ^ 3

variable {F : (J → ℝ) → ℝ} {C M : ℝ}

private theorem expansion_integral (hF : SmoothTest F M C)
    {X : Ω → J → ℝ} (hx : Measurable X) (ht : ∀ j, MemLp (fun ω ↦ X ω j) 3 P)
    {z l : J → ℝ} {q : J × J → ℝ}
    (he : ∀ u : J → ℝ,
      |F (z + u) - (F z + ∑ j, l j * u j + ∑ p, q p * (u p.1 * u p.2))| ≤
        C * (∑ j, |u j|) ^ 3) :
    |(∫ ω, F (z + X ω) ∂P) - (F z + (∑ j, l j * ∫ ω, X ω j ∂P) +
        ∑ p, q p * ∫ ω, X ω p.1 * X ω p.2 ∂P)| ≤
      C * ((Fintype.card J : ℝ) ^ 2 * ∑ j, ∫ ω, |X ω j| ^ 3 ∂P) := by
  have h1 (j : J) : Integrable (fun ω ↦ l j * X ω j) P :=
    ((ht j).integrable (by norm_num)).const_mul _
  have h2 (p : J × J) : Integrable (fun ω ↦ q p * (X ω p.1 * X ω p.2)) P := by
    have h (j : J) : MemLp (fun ω ↦ X ω j) 2 P := (ht j).mono_exponent (by norm_num)
    exact ((h p.1).integrable_mul (h p.2)).const_mul _
  have h3 (j : J) : Integrable (fun ω ↦ |X ω j| ^ 3) P := by
    have h : MemLp (fun ω ↦ X ω j) (↑(3 : ℕ)) P := by simpa using ht j
    simpa using h.integrable_norm_pow (by decide)
  have h0 : Integrable (fun ω ↦ F (z + X ω)) P :=
    bounded_integrable (μ := P) (hF.measurable.comp (measurable_const.add hx))
      (fun ω ↦ hF.bounded (z + X ω))
  have hL := integrable_finsetSum Finset.univ fun j _ ↦ h1 j
  have hQ := integrable_finsetSum Finset.univ fun p _ ↦ h2 p
  have hT := integrable_finsetSum Finset.univ fun j _ ↦ h3 j
  have h : |∫ ω, F (z + X ω) - (F z + ∑ j, l j * X ω j +
          ∑ p, q p * (X ω p.1 * X ω p.2)) ∂P| ≤
      ∫ ω, C * ((Fintype.card J : ℝ) ^ 2 * ∑ j, |X ω j| ^ 3) ∂P := by
    refine abs_integral_le_integral_abs.trans (integral_mono_of_nonneg
      (Filter.Eventually.of_forall fun _ ↦ abs_nonneg _) ((hT.const_mul _).const_mul _) ?_)
    apply Filter.Eventually.of_forall
    intro ω
    refine (he (X ω)).trans (mul_le_mul_of_nonneg_left ?_ hF.third_nonneg)
    simpa using pow_sum_le_card_mul_sum_pow (s := Finset.univ) (fun j _ ↦ abs_nonneg (X ω j)) 2
  erw [integral_sub h0 (((integrable_const (F z)).add hL).add hQ),
    integral_add ((integrable_const _).add hL) hQ, integral_add (integrable_const _) hL,
    integral_finsetSum _ (fun j _ ↦ h1 j), integral_finsetSum _ (fun p _ ↦ h2 p),
    integral_const_mul, integral_const_mul, integral_finsetSum _ (fun j _ ↦ h3 j)] at h
  simpa only [integral_const_mul, integral_const, probReal_univ, one_smul] using h

private theorem second_bound {q : J × J → ℝ} (hq : ∀ p, |q p| ≤ M)
    (hm : 0 ≤ M) {A B : J × J → ℝ} {δ : ℝ} (h : ∀ p, |A p - B p| ≤ δ) :
    |(∑ p, q p * A p) - ∑ p, q p * B p| ≤ M * (Fintype.card J : ℝ) ^ 2 * δ := by
  rw [← Finset.sum_sub_distrib]
  refine (Finset.abs_sum_le_sum_abs _ _).trans ?_
  calc
    _ ≤ ∑ _p : J × J, M * δ := by
      apply Finset.sum_le_sum
      intro p _
      rw [← mul_sub, abs_mul]
      exact mul_le_mul (hq p) (h p) (abs_nonneg _) hm
    _ = _ := by simp [Fintype.card_prod]; ring

/-- One replacement with matched first moments. The two error budgets
bound the entrywise second moment discrepancies and the combined absolute
third moments, respectively. -/
theorem SmoothTest.translated (hF : SmoothTest F M C)
    {X Y : Ω → J → ℝ} (hx : Measurable X) (hy : Measurable Y)
    (hX : ∀ j, MemLp (fun ω ↦ X ω j) 3 P) (hY : ∀ j, MemLp (fun ω ↦ Y ω j) 3 P)
    (h1 : ∀ j, (∫ ω, X ω j ∂P) = ∫ ω, Y ω j ∂P)
    {δ ρ : ℝ}
    (h2 : ∀ j k, |(∫ ω, X ω j * X ω k ∂P) - ∫ ω, Y ω j * Y ω k ∂P| ≤ δ)
    (h3 : ∀ j, (∫ ω, |X ω j| ^ 3 ∂P) + (∫ ω, |Y ω j| ^ 3 ∂P) ≤ ρ)
    (z : J → ℝ) :
    |(∫ ω, F (z + X ω) ∂P) - ∫ ω, F (z + Y ω) ∂P| ≤
      M * (Fintype.card J : ℝ) ^ 2 * δ + C * (Fintype.card J : ℝ) ^ 3 * ρ := by
  obtain ⟨l, q, hq, he⟩ := hF.expansion z
  have hu := expansion_integral hF hx hX he
  have hv := expansion_integral hF hy hY he
  simp only [h1] at hu
  have hs := second_bound hq hF.second_nonneg
    (A := fun p ↦ ∫ ω, X ω p.1 * X ω p.2 ∂P)
    (B := fun p ↦ ∫ ω, Y ω p.1 * Y ω p.2 ∂P) (fun p ↦ h2 p.1 p.2)
  have ht : (∑ j, ∫ ω, |X ω j| ^ 3 ∂P) + (∑ j, ∫ ω, |Y ω j| ^ 3 ∂P) ≤
      (Fintype.card J : ℝ) * ρ := by
    rw [← Finset.sum_add_distrib]
    simpa using Finset.sum_le_sum (s := Finset.univ) (fun j _ ↦ h3 j)
  have ht' := mul_le_mul_of_nonneg_left ht (mul_nonneg hF.third_nonneg
    (sq_nonneg (Fintype.card J : ℝ)))
  rw [abs_le] at hu hv hs ⊢
  constructor <;> linarith only [hu, hv, hs, ht']

/-- Smooth Lindeberg comparison with explicit dimension costs. Independence
is required only between distinct pairs. When the second moments agree,
take the error function δ to be zero. -/
theorem SmoothTest.replace [Fintype I] (hF : SmoothTest F M C)
    {A B : I → Ω → J → ℝ} (ha : ∀ i, Measurable (A i)) (hb : ∀ i, Measurable (B i))
    (hi : iIndepFun (fun i ω ↦ (A i ω, B i ω)) P)
    (hA : ∀ i j, MemLp (fun ω ↦ A i ω j) 3 P)
    (hB : ∀ i j, MemLp (fun ω ↦ B i ω j) 3 P)
    (h1 : ∀ i j, (∫ ω, A i ω j ∂P) = ∫ ω, B i ω j ∂P)
    {δ ρ : I → ℝ}
    (h2 : ∀ i j k, |(∫ ω, A i ω j * A i ω k ∂P) -
      ∫ ω, B i ω j * B i ω k ∂P| ≤ δ i)
    (h3 : ∀ i j, (∫ ω, |A i ω j| ^ 3 ∂P) + (∫ ω, |B i ω j| ^ 3 ∂P) ≤ ρ i) :
    |(∫ ω, F (∑ i, A i ω) ∂P) - ∫ ω, F (∑ i, B i ω) ∂P| ≤
      M * (Fintype.card J : ℝ) ^ 2 * (∑ i, δ i) +
        C * (Fintype.card J : ℝ) ^ 3 * (∑ i, ρ i) := by
  rw [Finset.mul_sum, Finset.mul_sum, ← Finset.sum_add_distrib]
  exact replace_sum hF.measurable hF.bounded ha hb hi fun i ↦
    hF.translated (ha i) (hb i) (hA i) (hB i) (h1 i) (h2 i) (h3 i)

omit [Fintype J] in
/-- An indicator below a bounded test bounds the event probability by its mean. -/
theorem real_le_integral {E : Type*} [MeasurableSpace E] {Z : Ω → E} (hz : Measurable Z)
    {v : Set E} (hv : MeasurableSet v) {f : E → ℝ} (hf : Measurable f) (hb : ∀ x, |f x| ≤ 1)
    (h : v.indicator 1 ≤ f) : P.real (Z ⁻¹' v) ≤ ∫ ω, f (Z ω) ∂P := by
  rw [← integral_indicator_one (hv.preimage hz)]
  apply integral_mono ((integrable_const _).indicator (hv.preimage hz))
    (bounded_integrable (hf.comp hz) fun _ ↦ hb _)
  intro ω
  simpa [Set.indicator, Set.mem_preimage] using! h (Z ω)

omit [Fintype J] in
/-- A bounded test below an indicator bounds its mean by the event probability. -/
theorem integral_le_real {E : Type*} [MeasurableSpace E] {Z : Ω → E} (hz : Measurable Z)
    {v : Set E} (hv : MeasurableSet v) {f : E → ℝ} (hf : Measurable f) (hb : ∀ x, |f x| ≤ 1)
    (h : f ≤ v.indicator 1) : (∫ ω, f (Z ω) ∂P) ≤ P.real (Z ⁻¹' v) := by
  rw [← integral_indicator_one (hv.preimage hz)]
  apply integral_mono (bounded_integrable (hf.comp hz) fun _ ↦ hb _)
    ((integrable_const _).indicator (hv.preimage hz))
  intro ω
  simpa [Set.indicator, Set.mem_preimage] using! h (Z ω)

/-- Transfer a smooth comparison to an event and its inner and outer
approximations. The only requirement on the two tests beyond smooth
control is that they lie between the indicated pairs of indicators. -/
theorem probability_sandwich {X Y : Ω → J → ℝ} (hx : Measurable X) (hy : Measurable Y)
    {s t u : Set (J → ℝ)} (hs : MeasurableSet s) (ht : MeasurableSet t) (hu : MeasurableSet u)
    {L U : (J → ℝ) → ℝ} (hl : SmoothTest L M C) (hr : SmoothTest U M C)
    (hl₁ : s.indicator (1 : (J → ℝ) → ℝ) ≤ L) (hl₂ : L ≤ t.indicator 1)
    (hr₁ : t.indicator (1 : (J → ℝ) → ℝ) ≤ U) (hr₂ : U ≤ u.indicator 1)
    {ε : ℝ}
    (hc : ∀ F, SmoothTest F M C → |(∫ ω, F (X ω) ∂P) - ∫ ω, F (Y ω) ∂P| ≤ ε) :
    P.real (Y ⁻¹' s) - ε ≤ P.real (X ⁻¹' t) ∧
      P.real (X ⁻¹' t) ≤ P.real (Y ⁻¹' u) + ε := by
  constructor
  · linarith only [(abs_le.mp (hc L hl)).1,
      real_le_integral (P := P) hy hs hl.measurable hl.bounded hl₁,
      integral_le_real (P := P) hx ht hl.measurable hl.bounded hl₂]
  linarith only [(abs_le.mp (hc U hr)).2,
    real_le_integral (P := P) hx ht hr.measurable hr.bounded hr₁,
    integral_le_real (P := P) hy hu hr.measurable hr.bounded hr₂]

end Smooth
end
end Asymptotics.LindebergReplace
end
