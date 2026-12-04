module

public import Asymptotics.Lattice.Cells
import all Asymptotics.Lattice.Atom
import Mathlib.Analysis.SpecialFunctions.Pow.Real

set_option linter.style.header false

public section

open MeasureTheory ProbabilityTheory Set Filter Topology
open scoped ENNReal

namespace Asymptotics.Lattice

/-- A quantitative KL bound on positive cell masses. The loss of mass to
unobserved cells only strengthens it. -/
theorem cell_log_bound {p q : ℝ} (hp : p ∈ Ioc 0 1) (hq : q ∈ Ioc 0 1) :
    p * Real.log (q/p) ≤ q-p-(q-p)^2/4 := by
  have hp0 := hp.1
  have hq0 := hq.1
  have hsp : 0 < Real.sqrt p := Real.sqrt_pos.mpr hp0
  have hsq : 0 < Real.sqrt q := Real.sqrt_pos.mpr hq0
  have hp2 := Real.sq_sqrt hp0.le
  have hq2 := Real.sq_sqrt hq0.le
  have hh := Real.log_le_sub_one_of_pos (div_pos hsq hsp)
  have hlog : Real.log (q/p) = 2*Real.log (Real.sqrt q/Real.sqrt p) := by
    rw [← hp2,← hq2, ← div_pow, Real.log_pow]
    norm_num
  have hmul := mul_le_mul_of_nonneg_left hh (show 0 ≤ 2*p by positivity)
  have he : 2*p*(Real.sqrt q/Real.sqrt p-1) =
      q-p-(Real.sqrt q-Real.sqrt p)^2 := by
    field_simp [hsp.ne']
    nlinarith [mul_eq_mul_left_iff.mp (show Real.sqrt p * p = Real.sqrt p * p from rfl)]
  have hps : Real.sqrt p ≤ 1 := (Real.sqrt_le_iff).2 ⟨zero_le_one, by simpa using hp.2⟩
  have hqs : Real.sqrt q ≤ 1 := (Real.sqrt_le_iff).2 ⟨zero_le_one, by simpa using hq.2⟩
  have hab : (Real.sqrt q+Real.sqrt p)^2 ≤ 4 := by
    nlinarith [sq_nonneg (2-(Real.sqrt q+Real.sqrt p))]
  have hprod := mul_le_mul_of_nonneg_left hab (sq_nonneg (Real.sqrt q-Real.sqrt p))
  have hsqdiff : (q-p)^2 ≤ 4*(Real.sqrt q-Real.sqrt p)^2 := by
    have heq : (q-p)^2 = (Real.sqrt q-Real.sqrt p)^2*(Real.sqrt q+Real.sqrt p)^2 := by
      calc
        _ = ((Real.sqrt q)^2-(Real.sqrt p)^2)^2 := by rw [hq2,hp2]
        _ = _ := by ring
    rw [heq]
    simpa only [mul_comm] using hprod
  rw [hlog]
  linarith

/-- The quantitative bound is uniform across an arbitrary collection of
candidate mass vectors, even if some candidates approach zero masses. -/
theorem finite_cell_uniform_KL {A : Type*} (F : Finset A) (p q : A → ℝ)
    (hp : ∀ a ∈ F, p a ∈ Ioc 0 1) (hq : ∀ a ∈ F, q a ∈ Ioc 0 1)
    (hpsum : ∑ a ∈ F, p a = 1) (hqsum : ∑ a ∈ F, q a ≤ 1)
    (δ : ℝ) (hδ : 0 ≤ δ)
    (hgap : ∃ a ∈ F, δ ≤ |q a-p a|) :
    ∑ a ∈ F, p a * Real.log (q a/p a) ≤ -δ^2/4 := by
  obtain ⟨a,ha,hgap⟩ := hgap
  have h := Finset.sum_le_sum fun a ha ↦ cell_log_bound (hp a ha) (hq a ha)
  rw [Finset.sum_sub_distrib,Finset.sum_sub_distrib, ← Finset.sum_div,
    hpsum] at h
  have hsq : δ^2 ≤ (q a-p a)^2 := by
    rw [← sq_abs (q a-p a)]
    exact pow_le_pow_left₀ hδ hgap 2
  have hsum := Finset.single_le_sum (f := fun a ↦ (q a-p a)^2)
    (fun a _ ↦ sq_nonneg _) ha
  linarith

variable {A Ω : Type*} [MeasurableSpace A] [MeasurableSingletonClass A]
  [Countable A] [MeasurableSpace Ω] {P : Measure Ω}

/-- Finite-data relative frequency, including the empty sample convention. -/
noncomputable def cellFreq {n : ℕ} (x : Fin n → A) (a : A) : ℝ :=
  (∑ i, ({a}:Set A).indicator (fun _ ↦ (1:ℝ)) (x i)) / n

theorem cellFreq_nonneg {n : ℕ} (x : Fin n → A) (a : A) : 0 ≤ cellFreq x a := by
  unfold cellFreq
  apply div_nonneg _ (Nat.cast_nonneg _)
  exact Finset.sum_nonneg fun i _ ↦ indicator_nonneg (fun _ _ ↦ zero_le_one) _

theorem cellFreq_weighted_sum {n : ℕ} (hn : 0 < n) (x : Fin n → A)
    (F : Finset A) (hx : ∀ i, x i ∈ F) (g : A → ℝ) :
    (∑ a ∈ F, cellFreq x a * g a) = (∑ i, g (x i))/n := by
  classical
  have he (a : A) : cellFreq x a * g a =
      (∑ i, ({a}:Set A).indicator (fun _ ↦ (1:ℝ)) (x i) * g a)/n := by
    unfold cellFreq
    rw [← Finset.sum_mul]
    ring
  simp_rw [he]
  rw [← Finset.sum_div, Finset.sum_comm]
  congr 1
  apply Finset.sum_congr rfl
  intro i _
  rw [Finset.sum_eq_single_of_mem (x i) (hx i)]
  · simp
  · intro b _ hb
    simp [Set.indicator_of_notMem,Ne.symm hb]

theorem cellFreq_sum {n : ℕ} (hn : 0 < n) (x : Fin n → A)
    (F : Finset A) (hx : ∀ i, x i ∈ F) : ∑ a ∈ F, cellFreq x a = 1 := by
  have h := cellFreq_weighted_sum hn x F hx (fun _ ↦ (1:ℝ))
  simpa [show (n:ℝ) ≠ 0 by exact_mod_cast hn.ne'] using h

theorem cellFreq_limit {μ : Measure A} [IsProbabilityMeasure μ]
    (s : IIDSample P μ) (a : A) :
    ∀ᵐ ω ∂P, Tendsto (fun n ↦ cellFreq (fun i : Fin n ↦ s.obs i ω) a)
      atTop (𝓝 (μ.real {a})) := by
  let f : A → ℝ := ({a}:Set A).indicator (fun _ ↦ 1)
  have hi : Integrable f μ := (integrable_const 1).indicator (measurableSet_singleton a)
  have hm : Measurable f := measurable_const.indicator (measurableSet_singleton a)
  have he : ∫ x, f x ∂μ = μ.real {a} := by
    simp [f,integral_indicator (measurableSet_singleton a),integral_const,measureReal_def]
  have h := s.empiricalMean_tendsto_ae hm hi
  rw [he] at h
  filter_upwards [h] with ω hw
  convert hw using 1
  funext n
  unfold cellFreq empiricalMean
  rw [smul_eq_mul, div_eq_inv_mul, Fin.sum_univ_eq_sum_range (f := fun i : ℕ ↦ f (s.obs i ω))]

/-- All competitors uniformly separated on the finite true support are
eventually strictly excluded, even when their set is infinite or noncompact.
There is no need for continuity of the candidate family. -/
theorem uniform_finite_support_recovery
    (truth : ProbabilityMeasure A) (s : IIDSample P (truth : Measure A))
    (F : Finset A) (hp : ∀ a ∈ F, 0 < (truth : Measure A).real {a})
    (hsupport : (truth : Measure A).real F = 1)
    (C : Set (ProbabilityMeasure A)) (δ : ℝ) (hδ : 0 < δ)
    (hgap : ∀ q ∈ C, ∃ a ∈ F, δ ≤ |(q : Measure A).real {a} - (truth : Measure A).real {a}|) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q ∈ C,
      massLikelihood (fun i : Fin n ↦ s.obs i ω) q <
      massLikelihood (fun i : Fin n ↦ s.obs i ω) truth := by
  classical
  let p (a : A) := (truth : Measure A).real {a}
  let e (n : ℕ) (ω : Ω) (a : A) := cellFreq (fun i : Fin n ↦ s.obs i ω) a
  have hstay : ∀ᵐ ω ∂P, ∀ i : ℕ, s.obs i ω ∈ F := by
    rw [ae_all_iff]
    intro i
    rw [(s.law i).ae_iff (p := fun a ↦ a ∈ F) (by fun_prop)]
    rw [ae_iff]
    change (truth : Measure A) (↑F : Set A)ᶜ = 0
    have hz := probReal_compl_eq_one_sub (μ := (truth : Measure A)) F.measurableSet
    rw [hsupport,sub_self] at hz
    rw [← ENNReal.ofReal_toReal (measure_ne_top _ _), ← measureReal_def,hz,ENNReal.ofReal_zero]
  have hfreq : ∀ᵐ ω ∂P, ∀ a, Tendsto (fun n ↦ e n ω a) atTop (𝓝 (p a)) :=
    ae_all_iff.mpr (fun a ↦ cellFreq_limit s a)
  have hocc := eventually_full_occupancy s F hp
  filter_upwards [hstay,hfreq,hocc] with ω hw hf ho
  have hpositive : ∀ᶠ n in atTop, ∀ a ∈ F, 0 < e n ω a := by
    rw [eventually_all_finset]
    exact fun a ha ↦ (hf a).eventually (Ioi_mem_nhds (hp a ha))
  have hclose : ∀ᶠ n in atTop, ∀ a ∈ F, |e n ω a-p a| < δ/2 := by
    rw [eventually_all_finset]
    intro a _
    have ht := (hf a).sub (tendsto_const_nhds (x := p a))
    have ht' : Tendsto (fun n ↦ |e n ω a-p a|) atTop (𝓝 0) := by simpa using ht.abs
    exact ht'.eventually (Iio_mem_nhds (by linarith))
  have htrue : Tendsto (fun n ↦ ∑ a ∈ F, e n ω a * Real.log (p a/e n ω a))
      atTop (𝓝 0) := by
    have h (a : A) (ha : a ∈ F) :
        Tendsto (fun n ↦ e n ω a * Real.log (p a/e n ω a)) atTop (𝓝 0) := by
      have hpa : 0 < p a := hp a ha
      have ht := (tendsto_const_nhds (x := p a)).div (hf a) hpa.ne'
      have hh := (Real.continuousAt_log (div_ne_zero hpa.ne' hpa.ne')).tendsto.comp ht
      have hprod := (hf a).mul (show Tendsto (fun n ↦ Real.log (p a/e n ω a)) atTop
          (𝓝 (Real.log (p a/p a))) from hh)
      simpa [hpa.ne'] using hprod
    simpa using tendsto_finsetSum F h
  have hδsq : 0 < δ^2/16 := by positivity
  filter_upwards [hpositive,hclose,htrue.eventually (Ioi_mem_nhds (neg_lt_zero.mpr hδsq)),
    ho,eventually_gt_atTop (0:ℕ)] with n hpos hnear htr hnocc hn
  let x : Fin n → A := fun i ↦ s.obs i ω
  have hx : ∀ i, x i ∈ F := fun i ↦ hw i
  have hsum := cellFreq_sum hn x F hx
  have hspos : 0 < massLikelihood x truth := Finset.prod_pos fun i _ ↦ hp _ (hx i)
  intro q hq
  let Q (a : A) := (q : Measure A).real {a}
  obtain ⟨a,ha,hgap'⟩ := hgap q hq
  by_cases hqp : ∀ k ∈ F, 0 < Q k
  · have hepos (k : A) (hk : k ∈ F) : cellFreq x k ∈ Ioc 0 1 := by
      refine ⟨hpos k hk,?_⟩
      exact (Finset.single_le_sum (fun j _ ↦ cellFreq_nonneg x j) hk).trans_eq hsum
    have hqpos (k : A) (hk : k ∈ F) : Q k ∈ Ioc 0 1 := ⟨hqp k hk,measureReal_le_one⟩
    have hqsum : ∑ k ∈ F, Q k ≤ 1 := by
      unfold Q
      rw [sum_measureReal_singleton]
      exact measureReal_le_one
    have hgap'' : δ/2 ≤ |Q a-cellFreq x a| := by
      have hh := abs_sub_le (Q a) (cellFreq x a) (p a)
      have hh2 : |cellFreq x a-p a| < δ/2 := hnear a ha
      change δ ≤ |Q a-p a| at hgap'
      linarith [hgap',hh2]
    have hKL := finite_cell_uniform_KL F (cellFreq x) Q hepos hqpos hsum hqsum
      (δ/2) (by positivity) ⟨a,ha,hgap''⟩
    have hcmp : ∑ k ∈ F, cellFreq x k * Real.log (Q k/p k) < 0 := by
      have he : (∑ k ∈ F, cellFreq x k * Real.log (Q k/p k)) =
          (∑ k ∈ F, cellFreq x k * Real.log (Q k/cellFreq x k)) -
            ∑ k ∈ F, cellFreq x k * Real.log (p k/cellFreq x k) := by
        rw [← Finset.sum_sub_distrib]
        apply Finset.sum_congr rfl
        intro k hk
        rw [Real.log_div (hqp k hk).ne' (hp k hk).ne',
          Real.log_div (hqp k hk).ne' (hpos k hk).ne',
          Real.log_div (hp k hk).ne' (hpos k hk).ne']
        ring
      rw [he]
      change -(δ^2/16) < ∑ k ∈ F, cellFreq x k * Real.log (p k/cellFreq x k) at htr
      nlinarith
    rw [cellFreq_weighted_sum hn x F hx] at hcmp
    have hnR : 0 < (n:ℝ) := by exact_mod_cast hn
    have hsumneg : ∑ i : Fin n, Real.log (Q (x i)/p (x i)) < 0 := by
      by_contra! h
      exact (not_lt_of_ge (div_nonneg h hnR.le)) hcmp
    have hprod : 0 < massLikelihood x q := Finset.prod_pos fun i _ ↦ hqp _ (hx i)
    apply (Real.strictMonoOn_log.lt_iff_lt hprod hspos).mp
    change Real.log (∏ i : Fin n, Q (x i)) < Real.log (∏ i : Fin n, p (x i))
    rw [Real.log_prod (f := fun i : Fin n ↦ Q (x i)) (fun i _ ↦ (hqp _ (hx i)).ne'),
      Real.log_prod (f := fun i : Fin n ↦ p (x i)) (fun i _ ↦ (hp _ (hx i)).ne')]
    have he : (∑ i : Fin n, Real.log (Q (x i)/p (x i))) =
        (∑ i : Fin n, Real.log (Q (x i))) - ∑ i : Fin n, Real.log (p (x i)) := by
      rw [← Finset.sum_sub_distrib]
      exact Finset.sum_congr rfl fun i _ ↦ Real.log_div (hqp _ (hx i)).ne' (hp _ (hx i)).ne'
    rw [he] at hsumneg
    exact sub_neg.mp hsumneg
  · push Not at hqp
    obtain ⟨a,ha,hqa⟩ := hqp
    obtain ⟨i,hi,he⟩ := hnocc a ha
    exact missing_atom_excluded x truth q hspos a
      ⟨⟨i,Finset.mem_range.mp hi⟩,he⟩ (le_antisymm hqa measureReal_nonneg)

end Asymptotics.Lattice
end
