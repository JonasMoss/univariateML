module

public import Asymptotics.Lattice.UniformCells
public import Asymptotics.Families.BinomialCells
public import Asymptotics.Lattice.RareCount

set_option linter.style.header false

public section

open MeasureTheory ProbabilityTheory Set Filter Topology
open scoped unitInterval

namespace Asymptotics.BinomialCells

/-- The first three masses satisfy a polynomial identity, including the
binary support and probability endpoints. -/
theorem binomial_mass_relation (N : ℕ) (hN : 0 < N) (p : I) :
    2*(N:ℝ)*(binomial N p).real {0}*(binomial N p).real {2} =
      ((N:ℝ)-1)*((binomial N p).real {1})^2 := by
  rw [binomial_real_singleton,binomial_real_singleton,binomial_real_singleton]
  simp only [Nat.choose_zero_right,Nat.cast_one,pow_zero,mul_one, Nat.sub_zero,
    Nat.choose_one_right,pow_one]
  by_cases h : N=1
  · subst N
    norm_num
  have h2 : 2 ≤ N := by omega
  have hchoose : 2*(N.choose 2:ℝ) = (N:ℝ)*((N:ℝ)-1) := by
    have he := congrArg (fun j : ℕ ↦ (j:ℝ)) (Nat.choose_succ_right_eq N 1)
    simp only [Nat.cast_mul,Nat.cast_add,Nat.cast_one,Nat.choose_one_right,
      Nat.cast_sub hN] at he
    linarith
  have hpow1 : (1-(p:ℝ))^(N-1) = (1-(p:ℝ))^(N-2)*(1-(p:ℝ)) := by
    rw [show N-1 = N-2+1 by omega,pow_succ]
  have hpow2 : (1-(p:ℝ))^N = (1-(p:ℝ))^(N-2)*(1-(p:ℝ))^2 := by
    conv_lhs => rw [show N = N-2+2 by omega,pow_add]
  rw [hpow1,hpow2]
  linear_combination (N:ℝ)*(p:ℝ)^2*((1-(p:ℝ))^(N-2))^2*(1-(p:ℝ))^2*hchoose

/-- Uniform separation of every larger binomial size from a positive-sized
interior truth. The binary case is covered because any leaked mass at two
is bounded by the deficit of the first two cells. -/
theorem larger_size_separation {m : ℕ} (hm : 0 < m) (p : I)
    (hp : (p:ℝ) ∈ Ioo 0 1) :
    ∃ δ > 0, ∀ N > m, ∀ r : I, ∃ k ∈ Finset.Iic m,
      δ ≤ |(binomial N r).real {k}-(binomial m p).real {k}| := by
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
  intro N hN r
  let Q (k : ℕ) := (binomial N r).real {k}
  have hrel := binomial_mass_relation N (hm.trans hN) r
  change 2*(N:ℝ)*Q 0*Q 2 = ((N:ℝ)-1)*(Q 1)^2 at hrel
  have hNR : 0 < (N:ℝ) := by exact_mod_cast hm.trans hN
  have hc : c ≤ ((N:ℝ)-1)/(2*(N:ℝ)) := by
    unfold c
    apply (div_le_div_iff₀ (by positivity) (by positivity)).2
    have hN' : (m:ℝ)+1 ≤ N := by exact_mod_cast hN
    nlinarith
  have hqrel : c*(Q 1)^2 ≤ Q 0*Q 2 := by
    have h := mul_le_mul_of_nonneg_right hc (sq_nonneg (Q 1))
    have he : ((N:ℝ)-1)/(2*(N:ℝ))*(Q 1)^2 = Q 0*Q 2 := by
      field_simp [hNR.ne']
      nlinarith
    exact h.trans_eq he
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
        have h := measureReal_le_one (μ := binomial N r) (s := ({0}∪{1})∪{2})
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

/-- In the jointly free finite-size binomial family, every incorrect integer
size is eventually strictly worse than the true parameter, uniformly over
the entire closed probability interval. -/
theorem allFree_size_exact {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {m : ℕ} (hm : 0 < m) (p : I) (hp : (p:ℝ) ∈ Ioo 0 1)
    (s : IIDSample P (binomial m p)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ j : ℕ, j ≠ m → ∀ r : I,
      UnivariateML.Discrete.Binomial.sampleLikelihood (fun i : Fin n ↦ s.obs i ω) j r <
      UnivariateML.Discrete.Binomial.sampleLikelihood (fun i : Fin n ↦ s.obs i ω) m p := by
  let F := Finset.Iic m
  let μ : ProbabilityMeasure ℕ := ⟨binomial m p,inferInstance⟩
  let C : Set (ProbabilityMeasure ℕ) := {q | ∃ N > m, ∃ r : I, q = ⟨binomial N r,inferInstance⟩}
  have hpos : ∀ k ∈ F, 0 < (μ : Measure ℕ).real {k} := by
    intro k hk
    rw [show (μ : Measure ℕ) = binomial m p from rfl, binomial_real_singleton]
    exact mul_pos (mul_pos (by exact_mod_cast Nat.choose_pos (Finset.mem_Iic.mp hk))
      (pow_pos hp.1 _)) (pow_pos (sub_pos.mpr hp.2) _)
  have hF : (μ : Measure ℕ).real F = 1 := by
    simpa [F,μ] using Lattice.binomial_support_real m p
  obtain ⟨δ,hδ,hsep⟩ := larger_size_separation hm p hp
  have hgap : ∀ q ∈ C, ∃ k ∈ F, δ ≤ |(q : Measure ℕ).real {k}-(μ : Measure ℕ).real {k}| := by
    intro q hq
    obtain ⟨N,hN,r,rfl⟩ := hq
    exact hsep N hN r
  have huni := Lattice.uniform_finite_support_recovery μ s F hpos hF C δ hδ hgap
  have hocc := Lattice.eventually_full_occupancy s F hpos
  have hstay : ∀ᵐ ω ∂P, ∀ i : ℕ, s.obs i ω ≤ m :=
    ae_all_iff.mpr fun i ↦ ae_le_of_hasLaw_binomial (s.law i)
  filter_upwards [huni,hocc,hstay] with ω hw ho hs
  filter_upwards [hw,ho] with n hn hno
  let x : Fin n → ℕ := fun i ↦ s.obs i ω
  intro j hj r
  rcases lt_or_gt_of_ne hj with hj | hj
  · have hx : ∃ i : Fin n, x i = m := by
      obtain ⟨i,hi,he⟩ := hno m (Finset.mem_Iic.mpr le_rfl)
      exact ⟨⟨i,Finset.mem_range.mp hi⟩,he⟩
    have hp' : 0 < Lattice.massLikelihood x μ := by
      rw [show μ = ⟨binomial m p,inferInstance⟩ from rfl, likelihood_eq_mass]
      unfold UnivariateML.Discrete.Binomial.sampleLikelihood
      exact Finset.prod_pos fun i _ ↦ mul_pos (mul_pos
        (by exact_mod_cast Nat.choose_pos (hs i)) (pow_pos hp.1 _))
        (pow_pos (sub_pos.mpr hp.2) _)
    let ν : ProbabilityMeasure ℕ := ⟨binomial j r,inferInstance⟩
    have hz : (ν : Measure ℕ).real {m} = 0 := by
      change (binomial j r).real {m} = 0
      rw [binomial_real_singleton,Nat.choose_eq_zero_of_lt hj]
      simp
    have h := Lattice.missing_atom_excluded x μ ν hp' m hx hz
    change Lattice.massLikelihood x ⟨binomial j r,inferInstance⟩ <
      Lattice.massLikelihood x ⟨binomial m p,inferInstance⟩ at h
    rw [likelihood_eq_mass,likelihood_eq_mass] at h
    exact h
  · have h := hn ⟨binomial j r,inferInstance⟩ ⟨j,hj,r,rfl⟩
    change Lattice.massLikelihood x ⟨binomial j r,inferInstance⟩ <
      Lattice.massLikelihood x ⟨binomial m p,inferInstance⟩ at h
    rw [likelihood_eq_mass,likelihood_eq_mass] at h
    exact h

/-- Once the integer cell has been recovered, the nuisance is exactly the
fixed-size count estimator, not merely a local approximation. -/
theorem allFree_argmax_exact {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {m : ℕ} (hm : 0 < m) (p : I) (hp : (p:ℝ) ∈ Ioo 0 1)
    (s : IIDSample P (binomial m p)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q : ℕ × I,
      IsMaxOn (fun z : ℕ × I ↦ UnivariateML.Discrete.Binomial.sampleLikelihood
        (fun i : Fin n ↦ s.obs i ω) z.1 z.2) univ q ↔
      q.1 = m ∧ ((n*m:ℕ):ℝ)*(q.2:ℝ) = (∑ i : Fin n, s.obs i ω : ℕ) := by
  have hstay : ∀ᵐ ω ∂P, ∀ i : ℕ, s.obs i ω ≤ m :=
    ae_all_iff.mpr fun i ↦ ae_le_of_hasLaw_binomial (s.law i)
  filter_upwards [allFree_size_exact hm p hp s,hstay] with ω hw hs
  filter_upwards [hw,eventually_gt_atTop (0:ℕ)] with n hn hnpos
  let x : Fin n → ℕ := fun i ↦ s.obs i ω
  have hsize : 0 < n*m := Nat.mul_pos hnpos hm
  have hcond (r : I) : IsMaxOn (UnivariateML.Discrete.Binomial.sampleLikelihood x m)
      (Icc 0 1) (r:ℝ) ↔ ((n*m:ℕ):ℝ)*(r:ℝ) = (∑ i : Fin n, x i : ℕ) :=
    Lattice.sample_scaled_mle x hsize (fun i ↦ hs i) _ r.2
  intro q
  constructor
  · intro h
    have hq : q.1 = m := by
      by_contra hneq
      exact (hn q.1 hneq q.2).not_ge (h (mem_univ (m,p)))
    refine ⟨hq,(hcond q.2).1 ?_⟩
    intro r hr
    have hh := h (mem_univ (m,⟨r,hr⟩))
    change UnivariateML.Discrete.Binomial.sampleLikelihood x m r ≤
      UnivariateML.Discrete.Binomial.sampleLikelihood x q.1 q.2 at hh
    rw [hq] at hh
    exact hh
  · rintro ⟨hq,hr⟩ z _
    have hc := (hcond q.2).2 hr
    change UnivariateML.Discrete.Binomial.sampleLikelihood x z.1 z.2 ≤
      UnivariateML.Discrete.Binomial.sampleLikelihood x q.1 q.2
    rw [hq]
    by_cases hz : z.1 = m
    · rw [hz]
      exact hc z.2.2
    · exact (hn z.1 hz z.2).le.trans (hc p.2)

end Asymptotics.BinomialCells
end
