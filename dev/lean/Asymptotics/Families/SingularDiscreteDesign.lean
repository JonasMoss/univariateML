module

public import Asymptotics.Families.BetaBinomialAtoms
public import Asymptotics.Families.CMBBinary
import all Asymptotics.Lattice.Atom
import all Asymptotics.ExpFamily.Families.Binom
import all UnivariateML.Family.Discrete4BBinom

set_option linter.style.header false

public section

open MeasureTheory ProbabilityTheory Set Filter Topology
open scoped ENNReal unitInterval

namespace Asymptotics.SingularDiscreteDesign

theorem binomial_size_zero (p : I) : binomial 0 p = Measure.dirac 0 := by
  exact (Lattice.atom_mass_one_iff (a := 0)
    (⟨binomial 0 p,inferInstance⟩ : ProbabilityMeasure ℕ)).1 (by simp)

theorem betaBinomial_size_zero (a b : ℝ) (ha : 0 < a) (hb : 0 < b) :
    (BetaBinomialAtoms.law 0 a b ha hb : Measure ℕ) = Measure.dirac 0 := by
  apply (Lattice.atom_mass_one_iff (a := 0) _).1
  rw [BetaBinomialAtoms.law_mass]
  simp [UnivariateML.Discrete4BBinom.mass, UnivariateML.Discrete4BBinom.rising]

theorem cmb_size_zero (η ν : ℝ) : CMBAtoms.lawNat 0 η ν = Measure.dirac 0 := by
  apply (Lattice.atom_mass_one_iff (a := 0)
    (⟨CMBAtoms.lawNat 0 η ν,inferInstance⟩ : ProbabilityMeasure ℕ)).1
  change (CMBAtoms.lawNat 0 η ν).real {0} = 1
  have h := CMBAtoms.lawNat_mass 0 η ν 0
  change (CMBAtoms.lawNat 0 η ν).real {0} = _ at h
  rw [h]
  simpa using CMBAtoms.cellMass_sum 0 η ν

/-- The complete parameter argmax is the inverse image of the atom.
This applies to every held slice containing a size-zero parameter,
even when other atom representations are permitted in the closure. -/
theorem atom_parameter_argmax {E Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} (s : IIDSample P (Measure.dirac (0 : ℕ)))
    (law : E → ProbabilityMeasure ℕ) (D : Set E) {p : E}
    (hp : p ∈ D) (htruth : (law p : Measure ℕ) = Measure.dirac 0) :
    ∀ᵐ ω ∂P, ∀ n : ℕ, 0 < n → ∀ q ∈ D,
      IsMaxOn (fun z ↦ Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) (law z))
        D q ↔ (law q : Measure ℕ) = Measure.dirac 0 := by
  filter_upwards [Lattice.atom_sample s] with ω hw
  intro n hn q hq
  have he : (fun i : Fin n ↦ s.obs i ω) = fun _ ↦ 0 := funext fun i ↦ hw i
  rw [he]
  have h := Lattice.atom_unique_max hn (law '' D) (law p) htruth
    (mem_image_of_mem law hp) (law q) (mem_image_of_mem law hq)
  constructor
  · intro hm
    have hm' : IsMaxOn (Lattice.massLikelihood (fun _ : Fin n ↦ 0)) (law '' D) (law q) := by
      rintro _ ⟨z,hz,rfl⟩
      exact hm hz
    rw [h.mp hm', htruth]
  · intro hq'
    have hEq : law q = law p := ProbabilityMeasure.toMeasure_injective (hq'.trans htruth.symm)
    have hm := h.mpr hEq
    intro z hz
    exact hm (mem_image_of_mem law hz)

theorem betaBinomial_binary (a b : ℝ) (ha : 0 < a) (hb : 0 < b) :
    (BetaBinomialAtoms.law 1 a b ha hb : Measure ℕ) =
      binomial 1 ⟨a/(a+b), ⟨by positivity, (div_le_one (add_pos ha hb)).2 (by linarith)⟩⟩ := by
  apply Measure.ext_of_singleton
  intro k
  rw [← ENNReal.ofReal_toReal (measure_ne_top _ _), ← measureReal_def,
    BetaBinomialAtoms.law_mass, ← ENNReal.ofReal_toReal (measure_ne_top _ _ : binomial 1 _ {k} ≠ ∞),
    ← measureReal_def, binomial_real_singleton]
  rcases k with _ | k
  · congr 1
    simp [UnivariateML.Discrete4BBinom.mass, UnivariateML.Discrete4BBinom.rising]
    field_simp
    ring
  rcases k with _ | k
  · simp [UnivariateML.Discrete4BBinom.mass, UnivariateML.Discrete4BBinom.rising]
  · simp [UnivariateML.Discrete4BBinom.mass, Nat.choose_eq_zero_of_lt (show 1 < k+1+1 by omega)]

/-- A binary design cannot benefit from fitting positive probability outside
the two occupied cells, provided every interior Bernoulli law is available.
No uniform separation from an approaching binary escape is required. -/
theorem binary_no_leakage {n : ℕ} (x : Fin n → ℕ)
    (hx : ∀ i, x i ≤ 1) (h0 : ∃ i, x i = 0) (h1 : ∃ i, x i = 1)
    (C : Set (ProbabilityMeasure ℕ))
    (hC : ∀ p : I, (p : ℝ) ∈ Ioo 0 1 →
      (⟨binomial 1 p,inferInstance⟩ : ProbabilityMeasure ℕ) ∈ C)
    (μ : ProbabilityMeasure ℕ) (hm : IsMaxOn (Lattice.massLikelihood x) C μ) :
    (μ : Measure ℕ).real {0} + (μ : Measure ℕ).real {1} = 1 := by
  let a := (μ : Measure ℕ).real {0}
  let b := (μ : Measure ℕ).real {1}
  have hab : a+b ≤ 1 := by
    have h := measureReal_union (μ := (μ : Measure ℕ))
      (by simp : Disjoint ({0}:Set ℕ) {1}) (measurableSet_singleton 1)
    exact h ▸ measureReal_le_one (μ := (μ : Measure ℕ)) (s := {0} ∪ {1})
  let half : I := ⟨1/2,by constructor <;> norm_num⟩
  have hh : 0 < Lattice.massLikelihood x
      (⟨binomial 1 half,inferInstance⟩ : ProbabilityMeasure ℕ) := by
    apply Finset.prod_pos
    intro i _
    change 0 < (binomial 1 half).real {x i}
    rw [binomial_real_singleton]
    exact mul_pos (mul_pos (by exact_mod_cast Nat.choose_pos (hx i))
      (pow_pos (by norm_num [half]) _)) (pow_pos (by norm_num [half]) _)
  have hpos := hh.trans_le (hm (hC half (by constructor <;> norm_num [half])))
  have ha : 0 < a := by
    by_contra! h
    obtain ⟨i,hi⟩ := h0
    have hz : Lattice.massLikelihood x μ = 0 := by
      unfold Lattice.massLikelihood
      exact Finset.prod_eq_zero (Finset.mem_univ i) (by rw [hi]; exact le_antisymm h measureReal_nonneg)
    linarith
  have hb : 0 < b := by
    by_contra! h
    obtain ⟨i,hi⟩ := h1
    have hz : Lattice.massLikelihood x μ = 0 := by
      unfold Lattice.massLikelihood
      exact Finset.prod_eq_zero (Finset.mem_univ i) (by rw [hi]; exact le_antisymm h measureReal_nonneg)
    linarith
  let p : I := ⟨b/(a+b), ⟨by positivity, (div_le_one (add_pos ha hb)).2 (by linarith)⟩⟩
  have hp : (p:ℝ) ∈ Ioo 0 1 :=
    ⟨by positivity, (div_lt_one (add_pos ha hb)).2 (by linarith)⟩
  have he (i : Fin n) : (μ : Measure ℕ).real {x i} =
      (a+b)*(binomial 1 p).real {x i} := by
    have hi : x i = 0 ∨ x i = 1 := by have := hx i; omega
    rcases hi with hi | hi
    · rw [hi,binomial_real_zero,pow_one]
      change a = (a+b)*(1-b/(a+b))
      field_simp
      ring
    · rw [hi,binomial_real_singleton]
      norm_num
      change b = (a+b)*(b/(a+b))
      field_simp
  have hprod : Lattice.massLikelihood x μ =
      (a+b)^n * Lattice.massLikelihood x
        (⟨binomial 1 p,inferInstance⟩ : ProbabilityMeasure ℕ) := by
    simp only [Lattice.massLikelihood, he, Finset.prod_mul_distrib, Finset.prod_const,
      Finset.card_univ,Fintype.card_fin]
    rfl
  have hbest := hm (hC p hp)
  have hq : 0 < Lattice.massLikelihood x
        (⟨binomial 1 p,inferInstance⟩ : ProbabilityMeasure ℕ) := by
    apply Finset.prod_pos
    intro i _
    change 0 < (binomial 1 p).real {x i}
    rw [binomial_real_singleton]
    exact mul_pos (mul_pos (by exact_mod_cast Nat.choose_pos (hx i)) (pow_pos hp.1 _))
      (pow_pos (sub_pos.mpr hp.2) _)
  rw [hprod] at hbest
  have hn : n ≠ 0 := by obtain ⟨i,_⟩ := h0; exact Nat.ne_of_gt (Nat.zero_lt_of_lt i.isLt)
  by_contra hne
  exact (not_lt_of_ge hbest) (mul_lt_of_lt_one_left hq
    (pow_lt_one₀ (by positivity) (lt_of_le_of_ne hab hne) hn))

/-- A fitted binary law has no mass beyond the binary support. In
particular, any candidate having positive mass at two cannot maximize. -/
theorem binary_excludes_third_cell {n : ℕ} (x : Fin n → ℕ)
    (hx : ∀ i, x i ≤ 1) (h0 : ∃ i, x i = 0) (h1 : ∃ i, x i = 1)
    (C : Set (ProbabilityMeasure ℕ))
    (hC : ∀ p : I, (p : ℝ) ∈ Ioo 0 1 →
      (⟨binomial 1 p,inferInstance⟩ : ProbabilityMeasure ℕ) ∈ C)
    (μ : ProbabilityMeasure ℕ) (hm : IsMaxOn (Lattice.massLikelihood x) C μ) :
    (μ : Measure ℕ).real {2} = 0 := by
  have h := binary_no_leakage x hx h0 h1 C hC μ hm
  have he := sum_measureReal_singleton (μ := (μ : Measure ℕ)) (s := ({0,1,2} : Finset ℕ))
  simp at he
  change (μ : Measure ℕ).real {0} + ((μ : Measure ℕ).real {1} + (μ : Measure ℕ).real {2}) = (μ : Measure ℕ).real {0,1,2} at he
  have hs : (μ : Measure ℕ).real {0} + (μ : Measure ℕ).real {1} +
      (μ : Measure ℕ).real {2} ≤ 1 := by
    rw [add_assoc,he]
    exact measureReal_le_one
  linarith [measureReal_nonneg (μ := (μ : Measure ℕ)) (s := {2})]

theorem cmb_binary_size_exact {n : ℕ} (x : Fin n → ℕ)
    (hx : ∀ i, x i ≤ 1) (h0 : ∃ i, x i = 0) (h1 : ∃ i, x i = 1)
    (C : Set (ProbabilityMeasure ℕ))
    (hC : ∀ p : I, (p : ℝ) ∈ Ioo 0 1 →
      (⟨binomial 1 p,inferInstance⟩ : ProbabilityMeasure ℕ) ∈ C)
    (N : ℕ) (η ν : ℝ)
    (hm : IsMaxOn (Lattice.massLikelihood x) C
      (⟨CMBAtoms.lawNat N η ν,inferInstance⟩ : ProbabilityMeasure ℕ)) :
    N = 1 := by
  have h := binary_no_leakage x hx h0 h1 C hC _ hm
  by_cases hN : 2 ≤ N
  · have hz := binary_excludes_third_cell x hx h0 h1 C hC _ hm
    let k : Fin (N+1) := ⟨2,by omega⟩
    change (CMBAtoms.lawNat N η ν).real {k.val} = 0 at hz
    rw [CMBAtoms.lawNat_mass] at hz
    exact False.elim ((CMBAtoms.cellMass_pos N η ν k).ne' hz)
  · by_contra hn
    have hzero : N = 0 := by omega
    subst N
    have hz := cmb_size_zero η ν
    obtain ⟨i,hi⟩ := h1
    have hμ : Lattice.massLikelihood x
        (⟨CMBAtoms.lawNat 0 η ν,inferInstance⟩ : ProbabilityMeasure ℕ) = 0 := by
      unfold Lattice.massLikelihood
      apply Finset.prod_eq_zero (Finset.mem_univ i)
      change (CMBAtoms.lawNat 0 η ν).real {x i} = 0
      simp [hz,hi]
    let p : I := ⟨1/2,by constructor <;> norm_num⟩
    have hh := hm (hC p (by constructor <;> norm_num [p]))
    change Lattice.massLikelihood x (⟨binomial 1 p,inferInstance⟩ : ProbabilityMeasure ℕ) ≤ _ at hh
    rw [hμ] at hh
    have hp : 0 < Lattice.massLikelihood x
        (⟨binomial 1 p,inferInstance⟩ : ProbabilityMeasure ℕ) := by
      apply Finset.prod_pos
      intro j _
      change 0 < (binomial 1 p).real {x j}
      rw [binomial_real_singleton]
      exact mul_pos (mul_pos (by exact_mod_cast Nat.choose_pos (hx j))
        (pow_pos (by norm_num [p]) _)) (pow_pos (by norm_num [p]) _)
    linarith

theorem binary_mass_log {n : ℕ} (x : Fin n → ℕ) (hx : ∀ i, x i ≤ 1)
    (p : EuclideanSpace ℝ (Fin 1)) (hp : p ∈ ExpFamily.Binom.domain) :
    Lattice.massLikelihood x
      (⟨ExpFamily.Binom.law 1 p hp,by unfold ExpFamily.Binom.law; infer_instance⟩ :
        ProbabilityMeasure ℕ) =
      Real.exp (finLogLikelihood (ExpFamily.Binom.logDensity 1) x p) := by
  unfold Lattice.massLikelihood finLogLikelihood
  rw [Real.exp_sum]
  apply Finset.prod_congr rfl
  intro i _
  change (ExpFamily.Binom.law 1 p hp).real {x i} = _
  unfold ExpFamily.Binom.law
  rw [binomial_real_singleton]
  have hi : x i = 0 ∨ x i = 1 := by have := hx i; omega
  rcases hi with hi | hi
  · rw [hi]
    simp [ExpFamily.Binom.logDensity, Real.exp_log (sub_pos.mpr hp.2)]
  · rw [hi]
    simp [ExpFamily.Binom.logDensity, Real.exp_log hp.1]

/-- At a binary truth, an estimator of the identifiable probability
obtained from any maximizing law is efficient. The fitted family may
include arbitrary additional laws, including escaping sizes. -/
theorem binary_quotient_limit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P]
    {r : EuclideanSpace ℝ (Fin 1)} (hr : r ∈ ExpFamily.Binom.domain)
    (sample : IIDSample P (ExpFamily.Binom.law 1 r hr))
    (C : Set (ProbabilityMeasure ℕ))
    (hC : ∀ p : I, (p : ℝ) ∈ Ioo 0 1 →
      (⟨binomial 1 p,inferInstance⟩ : ProbabilityMeasure ℕ) ∈ C)
    (fit : ℕ → Ω → ProbabilityMeasure ℕ)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hprob : ∀ n ω, m.estimate n ω 0 = (fit n ω : Measure ℕ).real {1})
    (hfit : Tendsto (fun n ↦ P {ω | ¬ IsMaxOn
      (Lattice.massLikelihood (fun i : Fin n ↦ sample.obs i ω)) C (fit n ω)})
      atTop (𝓝 0)) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r
      (Matrix.diagonal (fun _ ↦ 1 / (r 0 * (1-r 0)))) := by
  let G (n : ℕ) : Set Ω := {ω | (∀ i : Fin n, sample.obs i ω ≤ 1) ∧
    (∃ i : Fin n, sample.obs i ω = 0) ∧ (∃ i : Fin n, sample.obs i ω = 1)}
  have hstay : ∀ᵐ ω ∂P, ∀ i : ℕ, sample.obs i ω ≤ 1 :=
    ae_all_iff.mpr fun i ↦ ae_le_of_hasLaw_binomial (sample.law i)
  have hp (k : ℕ) (hk : k ∈ Finset.Iic 1) :
      0 < (ExpFamily.Binom.law 1 r hr).real {k} := by
    unfold ExpFamily.Binom.law
    rw [binomial_real_singleton]
    exact mul_pos (mul_pos (by exact_mod_cast Nat.choose_pos (Finset.mem_Iic.mp hk))
      (pow_pos hr.1 _)) (pow_pos (sub_pos.mpr hr.2) _)
  let : IsProbabilityMeasure (ExpFamily.Binom.law 1 r hr) := by unfold ExpFamily.Binom.law; infer_instance
  have hocc := Lattice.eventually_full_occupancy sample (Finset.Iic 1) hp
  have hev : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n := by
    filter_upwards [hstay,hocc] with ω hs ho
    filter_upwards [ho] with n hn
    obtain ⟨i,hi,he⟩ := hn 0 (by simp)
    obtain ⟨j,hj,hf⟩ := hn 1 (by simp)
    exact ⟨fun i ↦ hs i,⟨⟨i,Finset.mem_range.mp hi⟩,he⟩,
      ⟨⟨j,Finset.mem_range.mp hj⟩,hf⟩⟩
  have hG : ∀ n, NullMeasurableSet (G n) P := by
    intro n
    let D : Ω → (Fin n → ℕ) := fun ω i ↦ sample.obs i ω
    have hd : AEMeasurable D P := aemeasurable_pi_iff.mpr fun i ↦ (sample.law i).aemeasurable
    let S : Set (Fin n → ℕ) := {x | (∀ i, x i ≤ 1) ∧
      (∃ i, x i = 0) ∧ (∃ i, x i = 1)}
    exact hd.nullMeasurableSet_preimage (Set.to_countable S).measurableSet
  have hGfail := nullEvent_failure hG hev
  have hlimit := ExpFamily.Binom.mle_limit (by decide : 0 < (1:ℕ)) hr sample m
  apply (show MaximizesInProbability sample (ExpFamily.Binom.logDensity 1) ExpFamily.Binom.domain m → _ from by simpa only [Nat.cast_one] using hlimit)
  unfold MaximizesInProbability
  let B (n : ℕ) : Set Ω := {ω | ¬ IsMaxOn
      (Lattice.massLikelihood (fun i : Fin n ↦ sample.obs i ω)) C (fit n ω)}
  have ht : Tendsto (fun n ↦ P ((G n)ᶜ ∪ B n)) atTop (𝓝 0) :=
    tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa [B] using hGfail.add hfit) (Eventually.of_forall fun _ ↦ bot_le)
      (Eventually.of_forall fun _ ↦ measure_union_le _ _)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ measure_mono ?_
  intro ω hw
  by_contra h
  simp only [mem_union,mem_compl_iff,not_or,not_not] at h
  have hm := not_not.mp h.2
  let x : Fin n → ℕ := fun i ↦ sample.obs i ω
  let μ := fit n ω
  let u := m.estimate n ω
  have hsum := binary_no_leakage x h.1.1 h.1.2.1 h.1.2.2 C hC μ hm
  have hpos := hm (hC ⟨1/2,by constructor <;> norm_num⟩ (by constructor <;> norm_num))
  have hhalf : 0 < Lattice.massLikelihood x
      (⟨binomial 1 ⟨1/2,by constructor <;> norm_num⟩,inferInstance⟩ : ProbabilityMeasure ℕ) := by
    apply Finset.prod_pos
    intro i _
    change 0 < (binomial 1 ⟨1/2,by constructor <;> norm_num⟩).real {x i}
    rw [binomial_real_singleton]
    exact mul_pos (mul_pos (by exact_mod_cast Nat.choose_pos (h.1.1 i))
        (pow_pos (by norm_num) _)) (pow_pos (by norm_num) _)
  have hpositive : 0 < Lattice.massLikelihood x μ := hhalf.trans_le hpos
  have ha (k : ℕ) (hk : ∃ i, x i = k) : 0 < (μ : Measure ℕ).real {k} := by
    by_contra! hh
    obtain ⟨i,hi⟩ := hk
    have hz : Lattice.massLikelihood x μ = 0 := by
      unfold Lattice.massLikelihood
      exact Finset.prod_eq_zero (Finset.mem_univ i) (by rw [hi]; exact le_antisymm hh measureReal_nonneg)
    linarith
  have hu : u ∈ ExpFamily.Binom.domain := by
    change u 0 ∈ Ioo 0 1
    rw [hprob]
    exact ⟨ha 1 h.1.2.2, by linarith [ha 0 h.1.2.1]⟩
  have he : Lattice.massLikelihood x μ =
      Lattice.massLikelihood x
        (⟨ExpFamily.Binom.law 1 u hu,by unfold ExpFamily.Binom.law; infer_instance⟩ :
          ProbabilityMeasure ℕ) := by
    apply Finset.prod_congr rfl
    intro i _
    change (μ : Measure ℕ).real {x i} = (ExpFamily.Binom.law 1 u hu).real {x i}
    unfold ExpFamily.Binom.law
    rw [binomial_real_singleton]
    have hi : x i = 0 ∨ x i = 1 := by have hxi : x i ≤ 1 := h.1.1 i; omega
    rcases hi with hi | hi
    · rw [hi]
      norm_num
      change (μ : Measure ℕ).real {0} = 1-u 0
      rw [hprob]
      linarith
    · rw [hi]
      simpa using (hprob n ω).symm
  apply hw
  refine ⟨hu,?_⟩
  intro v hv
  let p : I := ⟨v 0,⟨hv.1.le,hv.2.le⟩⟩
  have hb := hm (hC p hv)
  change Lattice.massLikelihood x
      (⟨ExpFamily.Binom.law 1 v hv,by unfold ExpFamily.Binom.law; infer_instance⟩ :
        ProbabilityMeasure ℕ) ≤ Lattice.massLikelihood x μ at hb
  rw [he,binary_mass_log x h.1.1 v hv,binary_mass_log x h.1.1 u hu] at hb
  change sampleLogLikelihood sample (ExpFamily.Binom.logDensity 1) n ω v ≤ sampleLogLikelihood sample (ExpFamily.Binom.logDensity 1) n ω u
  simpa only [sampleLogLikelihood_eq_fin] using Real.exp_le_exp.mp hb

theorem betaBinomial_binary_size_exact {n : ℕ} (x : Fin n → ℕ)
    (hx : ∀ i, x i ≤ 1) (h0 : ∃ i, x i = 0) (h1 : ∃ i, x i = 1)
    (C : Set (ProbabilityMeasure ℕ))
    (hC : ∀ p : I, (p : ℝ) ∈ Ioo 0 1 →
      (⟨binomial 1 p,inferInstance⟩ : ProbabilityMeasure ℕ) ∈ C)
    (N : ℕ) (a b : ℝ) (ha : 0 < a) (hb : 0 < b)
    (hm : IsMaxOn (Lattice.massLikelihood x) C (BetaBinomialAtoms.law N a b ha hb)) :
    N = 1 := by
  have h := binary_no_leakage x hx h0 h1 C hC _ hm
  by_cases hN : 2 ≤ N
  · have hz := binary_excludes_third_cell x hx h0 h1 C hC _ hm
    rw [BetaBinomialAtoms.law_mass] at hz
    exact False.elim ((UnivariateML.Discrete4BBinom.mass_pos hN ha hb).ne' hz)
  · by_contra hn
    have hzero : N = 0 := by omega
    subst N
    have hz := betaBinomial_size_zero a b ha hb
    obtain ⟨i,hi⟩ := h1
    have hμ : Lattice.massLikelihood x (BetaBinomialAtoms.law 0 a b ha hb) = 0 := by
      unfold Lattice.massLikelihood
      apply Finset.prod_eq_zero (Finset.mem_univ i)
      simp [hz,hi]
    let p : I := ⟨1/2,by constructor <;> norm_num⟩
    have hh := hm (hC p (by constructor <;> norm_num [p]))
    change Lattice.massLikelihood x (⟨binomial 1 p,inferInstance⟩ : ProbabilityMeasure ℕ) ≤ _ at hh
    rw [hμ] at hh
    have hp : 0 < Lattice.massLikelihood x
        (⟨binomial 1 p,inferInstance⟩ : ProbabilityMeasure ℕ) := by
      apply Finset.prod_pos
      intro j _
      change 0 < (binomial 1 p).real {x j}
      rw [binomial_real_singleton]
      exact mul_pos (mul_pos (by exact_mod_cast Nat.choose_pos (hx j))
        (pow_pos (by norm_num [p]) _)) (pow_pos (by norm_num [p]) _)
    linarith

theorem betaBinomial_binary_covers (p : I) (hp : (p:ℝ) ∈ Ioo 0 1) :
    ∃ a b : ℝ, ∃ ha : 0 < a, ∃ hb : 0 < b,
      (BetaBinomialAtoms.law 1 a b ha hb : Measure ℕ) = binomial 1 p := by
  refine ⟨p,1-(p:ℝ),hp.1,sub_pos.mpr hp.2,?_⟩
  rw [betaBinomial_binary]
  congr 1
  apply Subtype.ext
  change (p:ℝ) / ((p:ℝ)+(1-(p:ℝ))) = p
  ring_nf

theorem cmb_binary_covers (ν : ℝ) (p : I) (hp : (p:ℝ) ∈ Ioo 0 1) :
    ∃ η : ℝ, CMBAtoms.lawNat 1 η ν = binomial 1 p := by
  refine ⟨Real.log ((p:ℝ)/(1-(p:ℝ))),?_⟩
  rw [CMBBinary.binary_law_eq]
  congr 1
  apply Subtype.ext
  change Real.exp (Real.log ((p:ℝ)/(1-(p:ℝ)))) /
    (1+Real.exp (Real.log ((p:ℝ)/(1-(p:ℝ))))) = p
  rw [Real.exp_log (div_pos hp.1 (sub_pos.mpr hp.2))]
  field_simp [ne_of_gt (sub_pos.mpr hp.2)]
  ring

end Asymptotics.SingularDiscreteDesign
end
