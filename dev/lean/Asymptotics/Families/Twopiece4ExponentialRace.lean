module
public import Asymptotics.Edge.Arrivals
public import TauCeti.Probability.Distributions.Exponential.Basic

set_option linter.style.header false

/-! # The finite exponential race

Ordered race times of `n` clocks driven by independent rate-one gaps, with
successive rates `n r, (n-1) r, …, r`. They are an instance of the
canonical spacing representation `Edge/Arrivals.race_lintegral`.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory TauCeti.Probability
open scoped ENNReal
namespace Asymptotics.Twopiece4ExponentialRace

noncomputable def product (n : ℕ) (r : ℝ) : Measure (Fin n→ℝ) :=
  Measure.pi fun _ ↦ expMeasure r

/-- Ordered race times driven by independent rate-one gaps. Their
successive rates are n*r,(n-1)*r,...,r. -/
noncomputable def arrivals : (n : ℕ) → ℝ → (Fin n→ℝ) → (Fin n→ℝ)
  | 0,_,_ => Fin.elim0
  | n+1,r,x =>
    let t := x 0/(((n+1:ℕ):ℝ)*r)
    Fin.cons t (fun i ↦ t+arrivals n r (fun j ↦ x j.succ) i)

theorem arrivals_measurable (n : ℕ) (r : ℝ) : Measurable (arrivals n r) := by
  induction n with
  | zero => exact Measurable.of_eval fun i ↦ Fin.elim0 i
  | succ n ih =>
    apply Measurable.of_eval
    intro i
    cases i using Fin.cases with
    | zero =>
      simp only [arrivals,Fin.cons_zero]
      exact (show Measurable (fun x : Fin (n+1)→ℝ ↦ x 0) from measurable_pi_apply 0).div_const _
    | succ i =>
      simp only [arrivals,Fin.cons_succ]
      exact ((show Measurable (fun x : Fin (n+1)→ℝ ↦ x 0) from measurable_pi_apply 0).div_const _).add
        ((measurable_pi_apply i).comp (ih.comp (Measurable.of_eval fun j ↦ measurable_pi_apply j.succ)))

theorem arrivals_sum (n : ℕ) (r : ℝ) (x : Fin n→ℝ) (i : Fin n) :
    arrivals n r x i=∑ j : Fin n,if j ≤ i then x j/(((n-j.val:ℕ):ℝ)*r) else 0 := by
  induction n with
  | zero => exact Fin.elim0 i
  | succ n ih =>
    rw [Fin.sum_univ_succ]
    cases i using Fin.cases with
    | zero =>
      simp [arrivals]
    | succ i =>
      simp only [arrivals,Fin.cons_succ,Fin.zero_le,ite_true,Fin.val_zero,Nat.sub_zero,Fin.succ_le_succ_iff,Fin.val_succ]
      rw [ih]
      congr 1
      apply Finset.sum_congr rfl
      intro j _
      rw [show n+1-(j.val+1)=n-j.val by omega]

/-- The race is the canonical cumulative harmonic spacing divided by the rate. -/
theorem arrivals_apply (n : ℕ) (r : ℝ) (x : Fin n→ℝ) (k : Fin n) :
    arrivals n r x k=expSpacingVector n x k/r := by
  rw [arrivals_sum,expSpacingVector_apply,Finset.sum_div,← Finset.sum_filter]
  apply Finset.sum_congr (by ext; simp)
  intro j _
  rw [div_div]

/-- Exact finite-sample equality in law for every symmetric observable
of iid exponential marks and the decreasing-rate race. -/
theorem arrivals_lintegral (n : ℕ) {r : ℝ} (hr : 0<r)
    (F : (Fin n→ℝ)→ℝ≥0∞) (hF : Measurable F)
    (hsym : ∀ (e : Equiv.Perm (Fin n)) x,F (x ∘ e)=F x) :
    (∫⁻ x,F (arrivals n r x) ∂product n 1)=∫⁻ x,F x ∂product n r := by
  simp_rw [show arrivals n r=fun x k ↦ expSpacingVector n x k/r from
    funext fun x ↦ funext (arrivals_apply n r x)]
  exact Arrivals.race_lintegral n hr F hF hsym

/-- Map form: a measurable permutation-invariant statistic has the same
law under the race as under iid rate-`r` clocks. -/
theorem arrivals_map {E : Type*} [MeasurableSpace E] (n : ℕ) {r : ℝ} (hr : 0<r)
    {f : (Fin n→ℝ)→E} (hf : Measurable f) (hs : ∀ (e : Equiv.Perm (Fin n)) x,f (x ∘ e)=f x) :
    (product n 1).map (f ∘ arrivals n r)=(product n r).map f := by
  have ha := hf.comp (arrivals_measurable n r)
  ext A hA
  rw [Measure.map_apply ha hA,Measure.map_apply hf hA,← lintegral_indicator_one (ha hA),
    ← lintegral_indicator_one (hf hA)]
  exact arrivals_lintegral n hr ((f ⁻¹' A).indicator (1 : (Fin n→ℝ)→ℝ≥0∞))
    (measurable_const.indicator (hf hA)) fun e x ↦ by
    have hm : x ∘ e∈f ⁻¹' A ↔ x∈f ⁻¹' A := by rw [Set.mem_preimage,Set.mem_preimage,hs]
    by_cases hx : x∈f ⁻¹' A
    · rw [indicator_of_mem hx,indicator_of_mem (hm.mpr hx)]; rfl
    · rw [indicator_of_notMem hx,indicator_of_notMem (mt hm.mp hx)]

#print axioms arrivals_sum
#print axioms arrivals_lintegral
end Asymptotics.Twopiece4ExponentialRace
