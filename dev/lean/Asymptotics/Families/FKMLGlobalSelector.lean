module

public import Asymptotics.Families.FKMLGlobalUSC
public import Asymptotics.Basic.ProductArgmax
import all Asymptotics.Confine.AffinityWindow
import Mathlib.Tactic

set_option linter.style.header false

/-! # Measurable selection in the global FKML chart

A finite nonnegative product and its extended logarithm order every
pair of candidates in the same way, including when a factor vanishes.
The rule on raw samples lifts to an estimator sequence for any iid law.

## Deviations

Compact sets give unconditional attainment. The global rule selects a
maximizer whenever one exists and takes values in the domain otherwise.
-/

public section

open Set MeasureTheory
namespace Asymptotics.FKMLGlobal
open FKMLFractional

theorem domain_locallyClosed : IsLocallyClosed domain := by
  have hσ : IsOpen {q : Chart | 0 < q.1.2} := isOpen_lt continuous_const (by fun_prop)
  have ha : IsClosed {q : Chart | q.2.1 ∈ Icc (-1 : ℝ) 1} :=
    isClosed_Icc.preimage (show Continuous (fun q : Chart ↦ q.2.1) by fun_prop)
  have hb : IsClosed {q : Chart | q.2.2 ∈ Icc (-1 : ℝ) 1} :=
    isClosed_Icc.preimage (show Continuous (fun q : Chart ↦ q.2.2) by fun_prop)
  exact hσ.isLocallyClosed.inter (ha.inter hb).isLocallyClosed

theorem domain_nonempty : domain.Nonempty := ⟨((0,1),0,0),by norm_num [domain]⟩

theorem exists_rule (n : ℕ) :
    ∃ a : (Fin n → ℝ) → Chart, Measurable a ∧ ∀ x, a x ∈ domain ∧
      ((∃ y ∈ domain, IsMaxOn (fun z ↦ ∏ i, density (x i) z) domain y) →
        IsMaxOn (fun z ↦ ∏ i, density (x i) z) domain (a x)) := by
  let := domain_locallyClosed.locallyCompactSpace
  have hσ : IsSigmaCompact domain := isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance
  exact exists_measurable_product_argmax_when_attained hσ domain_nonempty
    (fun _ hq ↦ density_nonneg hq) density_usc n

theorem exists_compact_rule {K : Set Chart} (hk : IsCompact K) (hne : K.Nonempty)
    (hs : K ⊆ domain) (n : ℕ) :
    ∃ a : (Fin n → ℝ) → Chart, Measurable a ∧ ∀ x, a x ∈ K ∧
      IsMaxOn (fun z ↦ ∏ i, density (x i) z) K (a x) :=
  exists_measurable_product_argmax hk hne (fun _ hq ↦ density_nonneg (hs hq))
    (density_usc.mono fun _ h ↦ ⟨h.1,hs h.2⟩) n

theorem logE_eq {q : Chart} (hq : q ∈ domain) (x : ℝ) :
    logE x q = ENNReal.log (ENNReal.ofReal (density x q)) := by
  rw [logE,AffinityWindow.logL,ENNReal.log_ofReal]
  simp only [show density x q ≤ 0 ↔ density x q = 0 from
    ⟨fun h ↦ h.antisymm (density_nonneg hq x),fun h ↦ h.le⟩]

theorem total_eq_log_product {q : Chart} (hq : q ∈ domain) {n : ℕ} (x : Fin n → ℝ) :
    ∑ i, logE (x i) q = ENNReal.log (ENNReal.ofReal (∏ i, density (x i) q)) := by
  suffices ∀ I : Finset (Fin n), ∑ i ∈ I, logE (x i) q =
      ENNReal.log (ENNReal.ofReal (∏ i ∈ I, density (x i) q)) from this _
  intro I
  induction I using Finset.induction_on with
  | empty => simp
  | @insert i I hi ih =>
    rw [Finset.sum_insert hi, Finset.prod_insert hi, ENNReal.ofReal_mul (density_nonneg hq _),
      ENNReal.log_mul_add, ih, logE_eq hq]

theorem max_log_iff {K : Set Chart} (hs : K ⊆ domain) {q : Chart} (hq : q ∈ K)
    {n : ℕ} (x : Fin n → ℝ) :
    IsMaxOn (fun z ↦ ∑ i, logE (x i) z) K q ↔
      IsMaxOn (fun z ↦ ∏ i, density (x i) z) K q := by
  rw [isMaxOn_iff,isMaxOn_iff]
  refine forall_congr' fun z ↦ forall_congr' fun hz ↦ ?_
  rw [total_eq_log_product (hs hz),total_eq_log_product (hs hq),ENNReal.log_le_log_iff,
    ENNReal.ofReal_le_ofReal_iff (Finset.prod_nonneg fun _ _ ↦ density_nonneg (hs hq) _)]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}

theorem compact_selection (s : IIDSample P ν) {K : Set Chart} (hk : IsCompact K)
    (hne : K.Nonempty) (hs : K ⊆ domain) :
    ∃ m : EstimatorSequence Ω Chart, ∀ n, ∀ᵐ w ∂P,
      m.estimate n w ∈ K ∧ IsMaxOn (extendedTotal s logE n w) K (m.estimate n w) := by
  apply s.exists_extended_compact_fit
  intro n
  obtain ⟨a,ha,hm⟩ := exists_compact_rule hk hne hs n
  exact ⟨a,ha,fun x ↦ ⟨(hm x).1, (max_log_iff hs (hm x).1 x).mpr (hm x).2⟩⟩

theorem global_selection (s : IIDSample P ν) :
    ∃ m : EstimatorSequence Ω Chart, ∀ n, ∀ᵐ w ∂P, m.estimate n w ∈ domain ∧
      ((∃ y ∈ domain, IsMaxOn (extendedTotal s logE n w) domain y) →
        IsMaxOn (extendedTotal s logE n w) domain (m.estimate n w)) := by
  choose a ha hmax using exists_rule
  let obs (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  have hm (i : ℕ) : Measurable (obs i) := (s.law i).aemeasurable.measurable_mk
  refine ⟨⟨fun n w ↦ a n (fun i ↦ obs i w),
    fun n ↦ (ha n).comp (Measurable.of_eval fun i : Fin n ↦ hm i)⟩, ?_⟩
  intro n
  have he : ∀ᵐ w ∂P, ∀ i, s.obs i w = obs i w :=
    ae_all_iff.mpr fun i ↦ (s.law i).aemeasurable.ae_eq_mk
  filter_upwards [he] with w hw
  let x : Fin n → ℝ := fun i ↦ obs i w
  have hl : extendedTotal s logE n w = fun q ↦ ∑ i, logE (x i) q := by
    funext q
    simp only [extendedTotal,hw]
    exact (Fin.sum_univ_eq_sum_range (fun i ↦ logE (obs i w) q) n).symm
  rw [hl]
  refine ⟨(hmax n x).1,?_⟩
  rintro ⟨y,hy,hmy⟩
  exact (max_log_iff Subset.rfl (hmax n x).1 x).mpr
    ((hmax n x).2 ⟨y,hy,(max_log_iff Subset.rfl hy x).mp hmy⟩)

/-- Compact attainment holds for every sample, independently of the measurable lift. -/
theorem compact_attainment (s : IIDSample P ν) {K : Set Chart} (hk : IsCompact K)
    (hne : K.Nonempty) (hs : K ⊆ domain) (n : ℕ) (w : Ω) :
    ∃ q ∈ K, IsMaxOn (extendedTotal s logE n w) K q := by
  let x := fun i : Fin n ↦ s.obs i w
  obtain ⟨a,_,hm⟩ := exists_compact_rule hk hne hs n
  have hl : extendedTotal s logE n w = fun q ↦ ∑ i, logE (x i) q := by
    funext q
    exact (Fin.sum_univ_eq_sum_range (fun i ↦ logE (s.obs i w) q) n).symm
  rw [hl]
  exact ⟨a x,(hm x).1,(max_log_iff hs (hm x).1 x).mpr (hm x).2⟩

end Asymptotics.FKMLGlobal
