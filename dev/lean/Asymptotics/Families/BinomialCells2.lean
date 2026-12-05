module

public import Asymptotics.Families.BinomialAllFreeCells
public import Asymptotics.Families.BinomialPoissonAtoms

public import Asymptotics.ExpFamily.Families.Binom
import all Asymptotics.Lattice.ExactInterval
import all Asymptotics.Lattice.Cells
import all Asymptotics.ExpFamily.Families.Binom
import all UnivariateML.Family.Discrete
set_option linter.style.header false

public section

open MeasureTheory ProbabilityTheory Set Filter Topology
open scoped unitInterval NNReal

namespace Asymptotics.BinomialCells

theorem poisson_separation {m : ℕ} (hm : 0 < m) (p : I)
    (hp : (p:ℝ) ∈ Ioo 0 1) :
    ∃ δ > 0, ∀ r : ℝ≥0, ∃ k ∈ Finset.Iic m,
      δ ≤ |(poissonMeasure r).real {k}-(binomial m p).real {k}| := by
  let P (k : ℕ) := (binomial m p).real {k}
  let c := (m:ℝ)/(2*((m:ℝ)+1))
  let M := c*(P 1)^2-P 0*P 2
  have hmR : 0 < (m:ℝ) := by exact_mod_cast hm
  have hP1 : 0 < P 1 := by
    unfold P
    rw [binomial_real_singleton]
    exact mul_pos (mul_pos (by exact_mod_cast Nat.choose_pos hm) (pow_pos hp.1 _))
      (pow_pos (sub_pos.mpr hp.2) _)
  have hM : 0 < M := by
    have h := binomial_mass_relation m hm p
    change 2*(m:ℝ)*P 0*P 2 = ((m:ℝ)-1)*(P 1)^2 at h
    have he : M = (P 1)^2/(2*(m:ℝ)*((m:ℝ)+1)) := by
      unfold M c
      field_simp [hmR.ne', show (m:ℝ)+1 ≠ 0 by positivity]
      nlinarith
    rw [he]
    positivity
  let δ := M/6
  refine ⟨δ,by positivity,?_⟩
  intro r
  let Q (k : ℕ) := (poissonMeasure r).real {k}
  have hrel : Q 0 * Q 2 = (Q 1)^2/2 := by
    unfold Q
    simp [poissonMeasure_real_singleton]
    ring
  have hc : c ≤ 1/2 := by
    unfold c
    apply (div_le_iff₀ (by positivity)).2
    linarith
  have hqrel : c*(Q 1)^2 ≤ Q 0*Q 2 := by
    rw [hrel]
    nlinarith [mul_le_mul_of_nonneg_right hc (sq_nonneg (Q 1))]
  by_contra! hnear
  have h0 : |Q 0-P 0| < δ := hnear 0 (Finset.mem_Iic.mpr (Nat.zero_le _))
  have h1 : |Q 1-P 1| < δ := hnear 1 (Finset.mem_Iic.mpr (by omega))
  have hP (k : ℕ) : P k ∈ Icc 0 1 := ⟨measureReal_nonneg,measureReal_le_one⟩
  have hQ (k : ℕ) : Q k ∈ Icc 0 1 := ⟨measureReal_nonneg,measureReal_le_one⟩
  have h2 : |Q 2-P 2| < 2*δ := by
    by_cases hm2 : 2 ≤ m
    · have hh := hnear 2 (Finset.mem_Iic.mpr hm2)
      change |Q 2-P 2| < δ at hh
      have hδ : 0 < δ := by positivity
      linarith
    · have hme : m=1 := by omega
      have hP2 : P 2=0 := by
        unfold P
        rw [hme,binomial_real_singleton]
        norm_num
      have hP01 : P 0+P 1=1 := by
        unfold P
        rw [hme,binomial_real_zero,binomial_real_self,pow_one,pow_one]
        ring
      have hQsum : Q 0+Q 1+Q 2 ≤ 1 := by
        have h := measureReal_le_one (μ := poissonMeasure r) (s := ({0}∪{1})∪{2})
        rw [measureReal_union (by simp : Disjoint (({0}:Set ℕ)∪{1}) {2})
          (measurableSet_singleton 2),measureReal_union (by simp : Disjoint ({0}:Set ℕ) {1})
          (measurableSet_singleton 1)] at h
        exact h
      rw [hP2,sub_zero,abs_of_nonneg (hQ 2).1]
      linarith [(abs_lt.mp h0).1,(abs_lt.mp h1).1]
  have hδ : 0 < δ := by positivity
  have hdiff1 : |(Q 1)^2-(P 1)^2| ≤ 2*δ := by
    rw [show (Q 1)^2-(P 1)^2 = (Q 1-P 1)*(Q 1+P 1) by ring, abs_mul,
      abs_of_nonneg (add_nonneg (hQ 1).1 (hP 1).1)]
    exact (mul_le_mul h1.le (show Q 1+P 1 ≤ (2:ℝ) by linarith [(hQ 1).2,(hP 1).2])
      (by positivity) hδ.le).trans_eq (by ring)
  have hdiff2 : |Q 0*Q 2-P 0*P 2| ≤ 3*δ := by
    rw [show Q 0*Q 2-P 0*P 2 = (Q 0-P 0)*Q 2 + P 0*(Q 2-P 2) by ring]
    have hA := mul_le_mul h0.le (hQ 2).2 (hQ 2).1 hδ.le
    have hB := mul_le_mul (hP 0).2 h2.le (abs_nonneg _) zero_le_one
    exact (abs_add_le _ _).trans (by
      rw [abs_mul,abs_mul,abs_of_nonneg (hQ 2).1,abs_of_nonneg (hP 0).1]
      linarith)
  have hc0 : 0 ≤ c := by unfold c; positivity
  have hc1 : c ≤ 1 := by
    unfold c
    apply (div_le_one (by positivity)).2
    linarith
  have hdiff := mul_le_mul_of_nonneg_left (le_abs_self ((P 1)^2-(Q 1)^2)) hc0
  have hqdiff := (le_abs_self (Q 0*Q 2-P 0*P 2)).trans hdiff2
  have hsq : (P 1)^2-(Q 1)^2 ≤ 2*δ := by
    rw [abs_sub_comm] at hdiff1
    exact (le_abs_self _).trans hdiff1
  have hterm := mul_le_mul_of_nonneg_left hsq hc0
  have hterm' := mul_le_mul_of_nonneg_right hc1 (show 0 ≤ 2*δ by positivity)
  change M > 0 at hM
  unfold M at hM
  dsimp [δ,M] at *
  linarith


/-- Uniform exclusion of the named Poisson closure competitor. -/
theorem poisson_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {m : ℕ} (hm : 0 < m) (p : I) (hp : (p:ℝ) ∈ Ioo 0 1)
    (s : IIDSample P (binomial m p)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ r : ℝ≥0,
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) ⟨poissonMeasure r,inferInstance⟩ <
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) ⟨binomial m p,inferInstance⟩ := by
  let F := Finset.Iic m
  let μ : ProbabilityMeasure ℕ := ⟨binomial m p,inferInstance⟩
  have hpos : ∀ k ∈ F, 0 < (μ : Measure ℕ).real {k} := by
    intro k hk
    rw [show (μ : Measure ℕ) = binomial m p from rfl, binomial_real_singleton]
    exact mul_pos (mul_pos (by exact_mod_cast Nat.choose_pos (Finset.mem_Iic.mp hk))
      (pow_pos hp.1 _)) (pow_pos (sub_pos.mpr hp.2) _)
  have hF : (μ : Measure ℕ).real F = 1 := by
    simpa [F,μ] using Lattice.binomial_support_real m p
  obtain ⟨δ,hδ,hsep⟩ := poisson_separation hm p hp
  let C : Set (ProbabilityMeasure ℕ) := {q | ∃ r : ℝ≥0, q = ⟨poissonMeasure r,inferInstance⟩}
  have hgap : ∀ q ∈ C, ∃ k ∈ F, δ ≤ |(q : Measure ℕ).real {k}-(μ : Measure ℕ).real {k}| := by
    rintro q ⟨r,rfl⟩
    exact hsep r
  filter_upwards [Lattice.uniform_finite_support_recovery μ s F hpos hF C δ hδ hgap] with ω hw
  filter_upwards [hw] with n hn
  intro r
  exact hn _ ⟨r,rfl⟩

/-- Probability-level transfer from joint finite-size likelihood
maximization to the regular fixed-cell likelihood. -/
theorem allFree_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {m : ℕ} (hm : 0 < m)
    (r : EuclideanSpace ℝ (Fin 1)) (hr : r ∈ ExpFamily.Binom.domain)
    (s : IIDSample P (ExpFamily.Binom.law m r hr))
    (est : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (size : ℕ → Ω → ℕ)
    (hfit : Tendsto (fun n ↦ P {ω | ¬ ((est.estimate n ω) ∈ ExpFamily.Binom.domain ∧
       ∃ p : I, (p:ℝ) = est.estimate n ω 0 ∧
       IsMaxOn (fun z : ℕ × I ↦ UnivariateML.Discrete.Binomial.sampleLikelihood
          (fun i : Fin n ↦ s.obs i ω) z.1 z.2) univ (size n ω,p))}) atTop (𝓝 0)) :
    Consistent P est.estimate r ∧ Efficient P est.estimate r
      (Matrix.diagonal (fun _ ↦ m / (r 0 * (1 - r 0)))) := by
  let p : I := ⟨r 0,⟨hr.1.le,hr.2.le⟩⟩
  let t : IIDSample P (binomial m p) := s
  have hrecover := allFree_size_exact hm p hr t
  let G (n : ℕ) : Set Ω := {ω | (∀ i : Fin n, s.obs i ω ≤ m) ∧
    ∀ j : ℕ, j ≠ m → ∀ q : I,
      UnivariateML.Discrete.Binomial.sampleLikelihood (fun i : Fin n ↦ s.obs i ω) j q <
      UnivariateML.Discrete.Binomial.sampleLikelihood (fun i : Fin n ↦ s.obs i ω) m p}
  have hG : ∀ n, NullMeasurableSet (G n) P := by
    intro n
    let H : Set (Fin n → ℕ) := {x | (∀ i, x i ≤ m) ∧
      ∀ j : ℕ, j ≠ m → ∀ q : I,
        UnivariateML.Discrete.Binomial.sampleLikelihood x j q <
        UnivariateML.Discrete.Binomial.sampleLikelihood x m p}
    change NullMeasurableSet ((fun ω (i : Fin n) ↦ s.obs i ω) ⁻¹' H) P
    exact (AEMeasurable.of_eval fun i : Fin n ↦ (s.law i).aemeasurable).nullMeasurableSet_preimage MeasurableSet.of_discrete
  have hstay : ∀ᵐ ω ∂P, ∀ i : ℕ, s.obs i ω ≤ m :=
    ae_all_iff.mpr fun i ↦ ae_le_of_hasLaw_binomial (t.law i)
  have hGe : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n := by
    filter_upwards [hrecover,hstay] with ω hw hs
    filter_upwards [hw] with n hn
    exact ⟨fun i ↦ hs i,hn⟩
  have hsame : ∀ᵐ ω ∂P, ∀ n, (ω ∈ toMeasurable P (G n)) ↔ (ω ∈ G n) :=
    ae_all_iff.mpr fun n ↦ (hG n).toMeasurable_ae_eq
  have hGe' : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ toMeasurable P (G n) := by
    filter_upwards [hsame,hGe] with ω hh hg
    filter_upwards [hg] with n hn
    exact (hh n).mpr hn
  have hg' := tendsto_measure_compl_of_ae_eventually (fun n ↦ measurableSet_toMeasurable P (G n)) hGe'
  have hg : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    apply hg'.congr
    intro n
    exact measure_congr (hG n).toMeasurable_ae_eq.compl
  apply ExpFamily.Binom.mle_limit hm hr s est
  unfold MaximizesInProbability
  have hsum := hg.add hfit
  rw [zero_add] at hsum
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hsum
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  refine (measure_mono (show {ω | ¬ (est.estimate n ω ∈ ExpFamily.Binom.domain ∧
    IsMaxOn (sampleLogLikelihood s (ExpFamily.Binom.logDensity m) n ω)
      ExpFamily.Binom.domain (est.estimate n ω))} ⊆
        (G n)ᶜ ∪ _ from ?_)).trans (measure_union_le _ _)
  intro ω hw
  by_cases hGω : ω ∈ G n
  · apply Or.inr
    show ¬ (est.estimate n ω ∈ ExpFamily.Binom.domain ∧
       ∃ p : I, (p:ℝ) = est.estimate n ω 0 ∧
       IsMaxOn (fun z : ℕ × I ↦ UnivariateML.Discrete.Binomial.sampleLikelihood
          (fun i : Fin n ↦ s.obs i ω) z.1 z.2) univ (size n ω,p))
    rintro ⟨hdom,q,hq,hmax⟩
    have hs : size n ω = m := by
      by_contra hne
      exact (hGω.2 _ hne q).not_ge (hmax (mem_univ (m,p)))
    apply hw
    refine ⟨hdom,?_⟩
    intro z hz
    let v : I := ⟨z 0,⟨hz.1.le,hz.2.le⟩⟩
    have hc := hmax (mem_univ (m,v))
    change UnivariateML.Discrete.Binomial.sampleLikelihood (fun i : Fin n ↦ s.obs i ω) m v ≤
      UnivariateML.Discrete.Binomial.sampleLikelihood (fun i : Fin n ↦ s.obs i ω) (size n ω) q at hc
    rw [hs] at hc
    have he (w : EuclideanSpace ℝ (Fin 1)) (hw : w ∈ ExpFamily.Binom.domain) (u : I) (hu : (u:ℝ)=w 0) :
        Real.log (UnivariateML.Discrete.Binomial.sampleLikelihood (fun i : Fin n ↦ s.obs i ω) m u) =
          sampleLogLikelihood s (ExpFamily.Binom.logDensity m) n ω w := by
      unfold UnivariateML.Discrete.Binomial.sampleLikelihood
      have hp (i : Fin n) : 0 < (m.choose (s.obs i ω):ℝ) :=
        Nat.cast_pos.mpr (Nat.choose_pos (hGω.1 i))
      rw [Real.log_prod (fun i _ ↦ (mul_pos (mul_pos (hp i)
        (pow_pos (hu.symm ▸ hw.1) _)) (pow_pos (sub_pos.mpr (hu.symm ▸ hw.2)) _)).ne')]
      rw [sampleLogLikelihood_eq_fin]
      unfold finLogLikelihood
      apply Finset.sum_congr rfl
      intro i _
      rw [Real.log_mul (mul_ne_zero (hp i).ne' (pow_ne_zero _ (hu.symm ▸ hw.1).ne'))
          (pow_ne_zero _ (sub_pos.mpr (hu.symm ▸ hw.2)).ne'),
        Real.log_mul (hp i).ne' (pow_ne_zero _ (hu.symm ▸ hw.1).ne'),Real.log_pow,Real.log_pow,
        Nat.cast_sub (hGω.1 i),hu]
      rfl
    have hpos : 0 < UnivariateML.Discrete.Binomial.sampleLikelihood (fun i : Fin n ↦ s.obs i ω) m v :=
      Finset.prod_pos fun i _ ↦ mul_pos (mul_pos (Nat.cast_pos.mpr (Nat.choose_pos (hGω.1 i))) (pow_pos hz.1 _))
        (pow_pos (sub_pos.mpr hz.2) _)
    change sampleLogLikelihood s (ExpFamily.Binom.logDensity m) n ω z ≤ sampleLogLikelihood s (ExpFamily.Binom.logDensity m) n ω (est.estimate n ω)
    calc
      _ = Real.log (UnivariateML.Discrete.Binomial.sampleLikelihood (fun i : Fin n ↦ s.obs i ω) m v) := (he z hz v rfl).symm
      _ ≤ Real.log (UnivariateML.Discrete.Binomial.sampleLikelihood (fun i : Fin n ↦ s.obs i ω) m q) := Real.log_le_log hpos hc
      _ = _ := he _ hdom q hq
  · exact Or.inl hGω

end Asymptotics.BinomialCells
end
