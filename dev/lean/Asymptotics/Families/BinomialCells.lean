module

public import Asymptotics.Lattice.Cells
public import Asymptotics.Lattice.ExactInterval
public import UnivariateML.Family.Discrete
import all Asymptotics.Lattice.Atom
import all UnivariateML.Family.Discrete

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal unitInterval

namespace Asymptotics.BinomialCells

open UnivariateML.Discrete.Binomial

theorem likelihood_eq_mass {n : ℕ} (x : Fin n → ℕ) (m : ℕ) (p : I) :
    Lattice.massLikelihood x ⟨binomial m p,inferInstance⟩ = sampleLikelihood x m p := by
  unfold Lattice.massLikelihood sampleLikelihood
  exact Finset.prod_congr rfl fun i _ ↦ binomial_real_singleton m (x i) p

/-- Exact recovery of an unbounded integer size when probability is known.
The adjacent-size KL gap plus the decreasing size increments excludes the
whole infinite larger-size tail; occupancy excludes all smaller sizes. -/
theorem heldProb_size_exact {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {m : ℕ} (hm : 0 < m) (p : I) (hp : (p:ℝ) ∈ Ioo 0 1)
    (s : IIDSample P (binomial m p)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop,
      ∀ j : ℕ, IsMaxOn (fun j ↦ sampleLikelihood (fun i : Fin n ↦ s.obs i ω) j p)
        univ j ↔ j = m := by
  let F := Finset.Iic m
  let μ : ProbabilityMeasure ℕ := ⟨binomial m p,inferInstance⟩
  let ν : ProbabilityMeasure ℕ := ⟨binomial (m+1) p,inferInstance⟩
  have hpos : ∀ k ∈ F, 0 < (μ : Measure ℕ).real {k} := by
    intro k hk
    rw [show (μ : Measure ℕ) = binomial m p from rfl, binomial_real_singleton]
    exact mul_pos (mul_pos (by exact_mod_cast Nat.choose_pos (Finset.mem_Iic.mp hk))
      (pow_pos hp.1 _)) (pow_pos (sub_pos.mpr hp.2) _)
  have hF : (μ : Measure ℕ).real F = 1 := by
    simpa [F,μ] using Lattice.binomial_support_real m p
  have hne : ∃ k ∈ F, (μ : Measure ℕ).real {k} ≠ (ν : Measure ℕ).real {k} := by
    refine ⟨0, Finset.mem_Iic.mpr (Nat.zero_le _), ?_⟩
    change (binomial m p).real {0} ≠ (binomial (m+1) p).real {0}
    rw [binomial_real_zero,binomial_real_zero,pow_succ]
    have h : 0 < (1-(p:ℝ))^m := pow_pos (sub_pos.mpr hp.2) _
    exact ne_of_gt (mul_lt_of_lt_one_right h (by linarith [hp.1]))
  have hgap := Lattice.finite_support_competitor μ ν s F hpos hF hne
  have hocc := Lattice.eventually_full_occupancy s F hpos
  have hstay : ∀ᵐ ω ∂P, ∀ i : ℕ, s.obs i ω ≤ m :=
    ae_all_iff.mpr fun i ↦ ae_le_of_hasLaw_binomial (s.law i)
  filter_upwards [hgap,hocc,hstay] with ω hw ho hs
  filter_upwards [hw,ho,eventually_gt_atTop (0:ℕ)] with n hn hno hnpos
  let x : Fin n → ℕ := fun i ↦ s.obs i ω
  have hx : ∀ i, x i ≤ m := fun i ↦ hs i
  have hobs : ∃ i : Fin n, x i = m := by
    obtain ⟨i,hi,he⟩ := hno m (Finset.mem_Iic.mpr le_rfl)
    exact ⟨⟨i,Finset.mem_range.mp hi⟩,he⟩
  have hpositive : ∃ i, 0 < x i := by obtain ⟨i,hi⟩ := hobs; exact ⟨i,hi.symm ▸ hm⟩
  have hposlik {j : ℕ} (hj : m ≤ j) : 0 < sampleLikelihood x j p := by
    unfold sampleLikelihood
    exact Finset.prod_pos fun i _ ↦ mul_pos
      (mul_pos (by exact_mod_cast Nat.choose_pos ((hx i).trans hj)) (pow_pos hp.1 _))
      (pow_pos (sub_pos.mpr hp.2) _)
  have hcomp (j : ℕ) (hj : m ≤ j) : sizeLogLik x p j = Real.log (sampleLikelihood x j p) :=
    sizeLogLik_eq_log x hp (fun i ↦ (hx i).trans hj)
  have hgap' : sampleLikelihood x (m+1) p < sampleLikelihood x m p := by
    change Lattice.massLikelihood x ⟨binomial (m+1) p,inferInstance⟩ <
      Lattice.massLikelihood x ⟨binomial m p,inferInstance⟩ at hn
    rw [likelihood_eq_mass,likelihood_eq_mass] at hn
    exact hn
  have hinc : sizeIncrement x p m < 0 := by
    rw [← size_increment_eq x _ hx,sub_neg]
    rw [hcomp _ (by omega),hcomp _ le_rfl]
    exact Real.log_lt_log (hposlik (by omega)) hgap'
  have htail : ∀ j ≥ m, sizeLogLik x p (j+1) < sizeLogLik x p j := by
    intro j hj
    rw [← sub_neg, size_increment_eq x _ (fun i ↦ (hx i).trans hj)]
    rcases hj.eq_or_lt with rfl | hj
    · exact hinc
    · exact (increment_lt x p hx hj hpositive).trans hinc
  have hanti : AntitoneOn (sizeLogLik x p) (Ici m) :=
    antitoneOn_nat_Ici_of_succ_le fun j hj ↦ (htail j hj).le
  have hlt (j : ℕ) (hne : j ≠ m) : sampleLikelihood x j p < sampleLikelihood x m p := by
    rcases lt_or_gt_of_ne hne with hj | hj
    · obtain ⟨i,hi⟩ := hobs
      have hz : sampleLikelihood x j p = 0 := by
        unfold sampleLikelihood
        apply Finset.prod_eq_zero (Finset.mem_univ i)
        simp [hi,Nat.choose_eq_zero_of_lt hj]
      rw [hz]
      exact hposlik le_rfl
    · have hlog := (hanti (mem_Ici.mpr (show m ≤ m+1 by omega))
        (mem_Ici.mpr hj.le) (show m+1 ≤ j by omega)).trans_lt (htail m le_rfl)
      rw [hcomp _ hj.le,hcomp _ le_rfl] at hlog
      exact (Real.strictMonoOn_log.lt_iff_lt (hposlik hj.le) (hposlik le_rfl)).mp hlog
  intro j
  constructor
  · intro h
    by_contra hne
    exact (hlt j hne).not_ge (h (mem_univ m))
  · intro hj
    subst j
    intro j _
    change sampleLikelihood x j p ≤ sampleLikelihood x m p
    by_cases h : j = m
    · rw [h]
    · exact (hlt j h).le

end Asymptotics.BinomialCells
end
