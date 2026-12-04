module

public import Asymptotics.Families.CMBAtoms
import all Asymptotics.Families.CMBAtoms
public import Asymptotics.ExpFamily.Families.Binom
import all Asymptotics.ExpFamily.Families.Binom
public import Asymptotics.Lattice.UniformCells
import all Asymptotics.Lattice.Atom
public import Asymptotics.Confine.Basic

set_option linter.style.header false

public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real
open scoped ENNReal

namespace Asymptotics.CMBBinary

open CMBAtoms
open UnivariateML.Discrete3CMB (height weight)

abbrev V := EuclideanSpace ℝ (Fin 1)

/-- For binary design the dispersion coordinate drops out exactly. -/
theorem binary_law_eq (η ν : ℝ) :
    lawNat 1 η ν = binomial 1 ⟨exp η / (1+exp η),
      ⟨by positivity, (div_le_one (by positivity)).2 (by linarith)⟩⟩ := by
  apply Measure.ext_of_singleton
  intro k
  have hfin (j : Fin 2) : height 1 j = 0 := by fin_cases j <;> norm_num [height]
  have hsum : (∑ j : Fin 2, weight 1 η ν j) = 1+exp η := by
    simp [Fin.sum_univ_two, weight, hfin]
  by_cases hk : k ≤ 1
  · let j : Fin 2 := ⟨k, by omega⟩
    have h := lawNat_mass 1 η ν j
    change (lawNat 1 η ν).real {k} = _ at h
    rw [← ENNReal.ofReal_toReal (measure_ne_top _ _), ← measureReal_def, h,
      ← ENNReal.ofReal_toReal (measure_ne_top _ _ : binomial 1 _ {k} ≠ ∞), ← measureReal_def,
      binomial_real_singleton]
    have hk' : k = 0 ∨ k = 1 := by omega
    rcases hk' with rfl | rfl
    · simp [cellMass, weight, hfin, hsum, j]
      congr 1
      field_simp [show 1 + exp η ≠ 0 by positivity] <;> ring
    · simp [cellMass, weight, hfin, hsum, j]
  · have hpre : (Fin.val : Fin 2 → ℕ) ⁻¹' {k} = ∅ := by
      ext j
      simp
      omega
    rw [lawNat, Measure.map_apply (by fun_prop) (measurableSet_singleton _), hpre, measure_empty,
      ← ENNReal.ofReal_toReal (measure_ne_top _ _), ← measureReal_def, binomial_real_singleton,
      Nat.choose_eq_zero_of_lt (by omega)]
    simp

/-- A fixed-dispersion size escape cannot approximate a binary law:
the first three masses obey a uniform positive ratio inequality. -/
theorem larger_size_mass_bound (N : ℕ) (hN : 2 ≤ N) (η ν : ℝ) :
    min 1 ((1/4 : ℝ)^ν) * cellMass N η ν ⟨1, by omega⟩ ^ 2 ≤
      cellMass N η ν 0 * cellMass N η ν ⟨2, by omega⟩ := by
  have hn : 0 < (N : ℝ) := by exact_mod_cast (show 0 < N by omega)
  have hc : 0 < (N.choose 2 : ℝ) := by exact_mod_cast Nat.choose_pos hN
  have hchoose : 2*(N.choose 2:ℝ) = (N:ℝ)*((N:ℝ)-1) := by
    have he := congrArg (fun j : ℕ ↦ (j:ℝ)) (Nat.choose_succ_right_eq N 1)
    simp only [Nat.cast_mul,Nat.cast_add,Nat.cast_one,Nat.choose_one_right,
      Nat.cast_sub (show 1 ≤ N by omega)] at he
    linarith
  let r := (N.choose 2 : ℝ)/(N:ℝ)^2
  have hr : 0 < r := by positivity
  have hlo : (1/4 : ℝ) ≤ r := by
    apply (le_div_iff₀ (sq_pos_of_pos hn)).2
    have h2 : (2:ℝ) ≤ N := by exact_mod_cast hN
    nlinarith [mul_nonneg (sub_nonneg.mpr h2) hn.le]
  have hhi : r ≤ 1 := by
    apply (div_le_iff₀ (sq_pos_of_pos hn)).2
    nlinarith
  have hb : min 1 ((1/4 : ℝ)^ν) ≤ r^ν := by
    by_cases hv : 0 ≤ ν
    · exact (min_le_right _ _).trans (rpow_le_rpow (by norm_num) hlo hv)
    · apply (min_le_left _ _).trans
      have hh := rpow_le_rpow_of_nonpos hr hhi (le_of_not_ge hv)
      simpa using hh
  have he : cellMass N η ν 0 * cellMass N η ν ⟨2, by omega⟩ =
      r^ν * cellMass N η ν ⟨1, by omega⟩ ^ 2 := by
    unfold cellMass
    have hz : (∑ j : Fin (N+1), weight N η ν j) ≠ 0 :=
      (Finset.sum_pos (fun j _ ↦ by unfold weight; positivity) ⟨0, Finset.mem_univ _⟩).ne'
    field_simp [hz]
    simp only [weight, height, Fin.val_zero, Nat.choose_zero_right, Nat.choose_one_right,
      Nat.cast_one, Nat.cast_zero, Nat.cast_ofNat, log_one, mul_zero, add_zero, zero_add, exp_zero,
      one_mul]
    rw [← exp_nat_mul, show r^ν = exp (ν * log r) by rw [rpow_def_of_pos hr]; ring,
      ← exp_add]
    congr 1
    dsimp [r]
    rw [log_div hc.ne' (pow_ne_zero _ hn.ne'), log_pow]
    ring
  rw [he]
  exact mul_le_mul_of_nonneg_right hb (sq_nonneg _)

theorem larger_size_separation (η ν : ℝ) :
    ∃ δ > 0, ∀ N ≥ 2, ∀ t : ℝ, ∃ k ∈ Finset.Iic (1:ℕ),
      δ ≤ |(lawNat N t ν).real {k} - (lawNat 1 η ν).real {k}| := by
  let P := lawNat 1 η ν
  let p := P.real {1}
  have hp : 0 < p := by
    change 0 < (lawNat 1 η ν).real {(1 : Fin 2).val}
    rw [lawNat_mass]
    exact cellMass_pos _ _ _ _
  have hs : P.real {0} + p = 1 := by
    change (lawNat 1 η ν).real {(0 : Fin 2).val} +
      (lawNat 1 η ν).real {(1 : Fin 2).val} = 1
    rw [lawNat_mass, lawNat_mass]
    simpa [Fin.sum_univ_two] using cellMass_sum 1 η ν
  let c := min 1 ((1/4 : ℝ)^ν)
  have hc : 0 < c := lt_min (by norm_num) (rpow_pos_of_pos (by norm_num) _)
  let δ := min (p/2) (c*p^2/16)
  refine ⟨δ,lt_min (by positivity) (by positivity),?_⟩
  intro N hN t
  by_contra! h
  let Q := lawNat N t ν
  have h0 := h 0 (by simp)
  have h1 := h 1 (by simp)
  change |Q.real {0}-P.real {0}| < δ at h0
  change |Q.real {1}-p| < δ at h1
  have hsum : Q.real {0}+Q.real {1}+Q.real {2} ≤ 1 := by
    have he := sum_measureReal_singleton (μ := Q) (s := ({0,1,2} : Finset ℕ))
    simp at he
    rw [add_assoc, he]
    exact measureReal_le_one
  have h2 : Q.real {2} < 2*δ := by
    linarith [neg_lt_of_abs_lt h0, neg_lt_of_abs_lt h1]
  have h1p : p/2 < Q.real {1} := by
    linarith [neg_lt_of_abs_lt h1,min_le_left (p/2) (c*p^2/16)]
  have hb := larger_size_mass_bound N hN t ν
  have hmass (k : Fin (N+1)) := lawNat_mass N t ν k
  rw [← hmass 0, ← hmass ⟨1, by omega⟩, ← hmass ⟨2, by omega⟩] at hb
  change c * Q.real {1} ^ 2 ≤ Q.real {0} * Q.real {2} at hb
  have hQ0 : Q.real {0} ≤ 1 := measureReal_le_one
  have hQ2 : 0 ≤ Q.real {2} := measureReal_nonneg
  have hcub : c*p^2/4 < c*Q.real {1}^2 := by
    have hh : (p/2)^2 < Q.real {1}^2 := by nlinarith
    nlinarith [mul_lt_mul_of_pos_left hh hc]
  have hb' := hb.trans (mul_le_of_le_one_left hQ2 hQ0)
  have hd := min_le_right (p/2) (c*p^2/16)
  change δ ≤ _ at hd
  linarith

/-- All incorrect sizes at fixed dispersion are uniformly beaten by
the binary truth, on an almost-sure eventual event. -/
theorem size_exact {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (η ν : ℝ) (sample : IIDSample P (lawNat 1 η ν)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ N : ℕ, N ≠ 1 → ∀ t : ℝ,
      Lattice.massLikelihood (fun i : Fin n ↦ sample.obs i ω)
        (⟨lawNat N t ν, inferInstance⟩ : ProbabilityMeasure ℕ) <
      Lattice.massLikelihood (fun i : Fin n ↦ sample.obs i ω)
        (⟨lawNat 1 η ν, inferInstance⟩ : ProbabilityMeasure ℕ) := by
  let F := Finset.Iic (1:ℕ)
  let μ : ProbabilityMeasure ℕ := ⟨lawNat 1 η ν, inferInstance⟩
  let C : Set (ProbabilityMeasure ℕ) := {q | ∃ N : ℕ, N ≠ 1 ∧ ∃ t : ℝ,
    q = ⟨lawNat N t ν, inferInstance⟩}
  have hpos : ∀ k ∈ F, 0 < (μ : Measure ℕ).real {k} := by
    intro k hk
    have hkle : k ≤ 1 := Finset.mem_Iic.mp hk
    let j : Fin 2 := ⟨k, by omega⟩
    change 0 < (lawNat 1 η ν).real {j.val}
    rw [lawNat_mass]
    exact cellMass_pos _ _ _ _
  have hF : (μ : Measure ℕ).real F = 1 := by
    have hf : F = {0,1} := by ext k; simp [F]; omega
    rw [hf, ← sum_measureReal_singleton]
    have h := cellMass_sum 1 η ν
    change ∑ k ∈ ({0,1}:Finset ℕ), (lawNat 1 η ν).real {k} = 1
    rw [Finset.sum_pair (by decide : (0:ℕ) ≠ 1)]
    change (lawNat 1 η ν).real {(0:Fin 2).val} +
      (lawNat 1 η ν).real {(1:Fin 2).val} = 1
    rw [lawNat_mass, lawNat_mass]
    simpa [Fin.sum_univ_two] using h
  obtain ⟨δ,hδ,hsep⟩ := larger_size_separation η ν
  let ε := min δ ((μ : Measure ℕ).real {1})
  have hε : 0 < ε := lt_min hδ (hpos 1 (by simp [F]))
  have hgap : ∀ q ∈ C, ∃ k ∈ F, ε ≤ |(q : Measure ℕ).real {k}-(μ : Measure ℕ).real {k}| := by
    intro q hq
    obtain ⟨N,hN,t,rfl⟩ := hq
    by_cases hz : N = 0
    · subst N
      refine ⟨1,by simp [F],?_⟩
      have hz : (lawNat 0 t ν).real {1} = 0 := by
        rw [lawNat, map_measureReal_apply (by fun_prop) (measurableSet_singleton _)]
        have he : (Fin.val : Fin 1 → ℕ) ⁻¹' {1} = ∅ := by
          ext k
          simp
        rw [he, measureReal_empty]
      change ε ≤ |(lawNat 0 t ν).real {1}-(μ : Measure ℕ).real {1}|
      rw [hz,zero_sub,abs_neg,abs_of_nonneg measureReal_nonneg]
      exact min_le_right _ _
    · obtain ⟨k,hk,he⟩ := hsep N (by omega) t
      exact ⟨k,hk,(min_le_left _ _).trans he⟩
  filter_upwards [Lattice.uniform_finite_support_recovery μ sample F hpos hF C ε hε hgap]
    with ω hw
  filter_upwards [hw] with n hn
  intro N hN t
  exact hn _ ⟨N,hN,t,rfl⟩

theorem binary_log_mass_eq (ν : ℝ) {r : V}
    (hr : r ∈ ExpFamily.Binom.domain) (k : ℕ) (hk : k ≤ 1) :
    log ((lawNat 1 (log (r 0/(1-r 0))) ν).real {k}) =
      ExpFamily.Binom.logDensity 1 k r := by
  rw [binary_law_eq]
  have he : exp (log (r 0/(1-r 0))) / (1+exp (log (r 0/(1-r 0)))) = r 0 := by
    rw [exp_log (div_pos hr.1 (sub_pos.mpr hr.2))]
    field_simp [show 1-r 0 ≠ 0 from (sub_pos.mpr hr.2).ne']
    <;> ring
  rw [binomial_real_singleton]
  change log (((1:ℕ).choose k : ℝ) *
    (exp (log (r 0/(1-r 0))) / (1+exp (log (r 0/(1-r 0)))))^k *
    (1-exp (log (r 0/(1-r 0))) / (1+exp (log (r 0/(1-r 0)))))^(1-k)) = _
  rw [he]
  have hk' : k = 0 ∨ k = 1 := by omega
  rcases hk' with rfl | rfl <;> norm_num [ExpFamily.Binom.logDensity]

/-- The reported probability at fixed binary size and fixed dispersion
has Bernoulli information, independently of dispersion. -/
theorem held_size_nu_mle_limit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] (ν : ℝ) {r : V}
    (hr : r ∈ ExpFamily.Binom.domain)
    (sample : IIDSample P (lawNat 1 (log (r 0 / (1-r 0))) ν))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample (ExpFamily.Binom.logDensity 1)
      ExpFamily.Binom.domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r
      (Matrix.diagonal (fun _ ↦ 1 / (r 0 * (1-r 0)))) := by
  have h : lawNat 1 (log (r 0/(1-r 0))) ν = ExpFamily.Binom.law 1 r hr := by
    rw [binary_law_eq, ExpFamily.Binom.law]
    congr 1
    apply Subtype.ext
    change exp (log (r 0/(1-r 0))) / (1+exp (log (r 0/(1-r 0)))) = r 0
    rw [exp_log (div_pos hr.1 (sub_pos.mpr hr.2))]
    field_simp [show 1-r 0 ≠ 0 from (sub_pos.mpr hr.2).ne']
    <;> ring
  revert hmax sample
  rw [h]
  intro sample hmax
  simpa using ExpFamily.Binom.mle_limit (size := 1) (by decide) hr sample m hmax

/-- Compare all finite integer sizes and all interior probabilities,
with the dispersion fixed. -/
def jointDomain : Set (ℕ × V) := {q | q.2 ∈ ExpFamily.Binom.domain}

noncomputable def jointLikelihood (ν : ℝ) {n : ℕ} (x : Fin n → ℕ)
    (q : ℕ × V) : ℝ :=
  Lattice.massLikelihood x
    ⟨lawNat q.1 (log (q.2 0/(1-q.2 0))) ν, inferInstance⟩

theorem jointLikelihood_pos {n : ℕ} (ν : ℝ) (x : Fin n → ℕ)
    (hx : ∀ i, x i ≤ 1) {r : V} (hr : r ∈ ExpFamily.Binom.domain) :
    0 < jointLikelihood ν x (1,r) := by
  unfold jointLikelihood Lattice.massLikelihood
  apply Finset.prod_pos
  intro i _
  let k : Fin 2 := ⟨x i, by have := hx i; omega⟩
  change 0 < (lawNat 1 _ ν).real {k.val}
  rw [lawNat_mass]
  exact cellMass_pos _ _ _ _

theorem log_jointLikelihood {n : ℕ} (ν : ℝ) (x : Fin n → ℕ)
    (hx : ∀ i, x i ≤ 1) {r : V} (hr : r ∈ ExpFamily.Binom.domain) :
    log (jointLikelihood ν x (1,r)) =
      finLogLikelihood (ExpFamily.Binom.logDensity 1) x r := by
  unfold jointLikelihood Lattice.massLikelihood finLogLikelihood
  rw [log_prod]
  · exact Finset.sum_congr rfl fun i _ ↦ binary_log_mass_eq ν hr (x i) (hx i)
  · intro i _
    let k : Fin 2 := ⟨x i, by have := hx i; omega⟩
    change (lawNat 1 _ ν).real {k.val} ≠ 0
    rw [lawNat_mass]
    exact (cellMass_pos _ _ _ _).ne'

/-- The binary design is recovered in probability, and the reported
probability has the Bernoulli inverse-information limit, even when integer
size is fitted along with probability. -/
theorem held_nu_mle_limit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] (ν : ℝ) {r : V}
    (hr : r ∈ ExpFamily.Binom.domain)
    (sample : IIDSample P (lawNat 1 (log (r 0/(1-r 0))) ν))
    (m : EstimatorSequence Ω V) (N : ℕ → Ω → ℕ)
    (hfit : Tendsto (fun n ↦ P {ω | ¬ ((N n ω, m.estimate n ω) ∈ jointDomain ∧
      IsMaxOn (jointLikelihood ν (fun i : Fin n ↦ sample.obs i ω)) jointDomain
        (N n ω, m.estimate n ω))}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | N n ω ≠ 1}) atTop (𝓝 0) ∧
    Consistent P m.estimate r ∧ Efficient P m.estimate r
      (Matrix.diagonal (fun _ ↦ 1 / (r 0*(1-r 0)))) := by
  let η := log (r 0/(1-r 0))
  let G (n : ℕ) : Set Ω := {ω | (∀ i : Fin n, sample.obs i ω ≤ 1) ∧
    ∀ j : ℕ, j ≠ 1 → ∀ t : ℝ,
      Lattice.massLikelihood (fun i : Fin n ↦ sample.obs i ω)
        (⟨lawNat j t ν,inferInstance⟩ : ProbabilityMeasure ℕ) <
      Lattice.massLikelihood (fun i : Fin n ↦ sample.obs i ω)
        (⟨lawNat 1 η ν,inferInstance⟩ : ProbabilityMeasure ℕ)}
  have hstay : ∀ᵐ ω ∂P, ∀ i : ℕ, sample.obs i ω ≤ 1 := by
    have h (i : ℕ) : ∀ᵐ ω ∂P, sample.obs i ω ≤ 1 := by
      have aux (f : Ω → ℕ) (hl : HasLaw f (lawNat 1 η ν) P) :
          ∀ᵐ ω ∂P, f ω ≤ 1 := by
        rw [binary_law_eq] at hl
        exact ae_le_of_hasLaw_binomial hl
      exact aux _ (sample.law i)
    exact ae_all_iff.mpr h
  have hev : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n := by
    filter_upwards [hstay, size_exact η ν sample] with ω hs he
    filter_upwards [he] with n hn
    exact ⟨fun i ↦ hs i, hn⟩
  have hG : ∀ n, NullMeasurableSet (G n) P := by
    intro n
    let D : Ω → (Fin n → ℕ) := fun ω i ↦ sample.obs i ω
    have hd : AEMeasurable D P := aemeasurable_pi_iff.mpr fun i ↦ (sample.law i).aemeasurable
    let S : Set (Fin n → ℕ) := {x | (∀ i, x i ≤ 1) ∧
      ∀ j : ℕ, j ≠ 1 → ∀ t : ℝ,
        Lattice.massLikelihood x (⟨lawNat j t ν,inferInstance⟩ : ProbabilityMeasure ℕ) <
        Lattice.massLikelihood x (⟨lawNat 1 η ν,inferInstance⟩ : ProbabilityMeasure ℕ)}
    exact hd.nullMeasurableSet_preimage (Set.to_countable S).measurableSet
  have hGfail := nullEvent_failure hG hev
  let B (n : ℕ) : Set Ω := {ω | ¬ ((N n ω, m.estimate n ω) ∈ jointDomain ∧
      IsMaxOn (jointLikelihood ν (fun i : Fin n ↦ sample.obs i ω)) jointDomain
        (N n ω, m.estimate n ω))}
  have hboth : Tendsto (fun n ↦ P ((G n)ᶜ ∪ B n)) atTop (𝓝 0) :=
    tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa [B] using hGfail.add hfit) (Eventually.of_forall fun _ ↦ bot_le)
      (Eventually.of_forall fun _ ↦ measure_union_le _ _)
  have hsize (n : ℕ) (ω : Ω) (hg : ω ∈ G n) (hb : ω ∉ B n) : N n ω = 1 := by
    have hm := not_not.mp hb
    by_contra hne
    have hbad := hg.2 (N n ω) hne (log (m.estimate n ω 0/(1-m.estimate n ω 0)))
    exact hbad.not_ge (hm.2 (show (1,r) ∈ jointDomain from hr))
  refine ⟨tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hboth
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_),?_⟩
  · intro ω hw
    by_contra h
    simp only [mem_union,mem_compl_iff,not_or,not_not] at h
    exact hw (hsize n ω h.1 h.2)
  · apply held_size_nu_mle_limit ν hr sample m
    unfold MaximizesInProbability
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hboth
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hw
    by_contra h
    simp only [mem_union,mem_compl_iff,not_or,not_not] at h
    have hs := hsize n ω h.1 h.2
    have hm := not_not.mp h.2
    have hp : m.estimate n ω ∈ ExpFamily.Binom.domain := hm.1
    apply hw
    refine ⟨hp,?_⟩
    intro z hz
    have hcompare := hm.2 (show (1,z) ∈ jointDomain from hz)
    rw [hs] at hcompare
    have hlog := log_le_log (jointLikelihood_pos ν _ h.1.1 hz) hcompare
    rw [log_jointLikelihood ν _ h.1.1 hz, log_jointLikelihood ν _ h.1.1 hp] at hlog
    change sampleLogLikelihood sample (ExpFamily.Binom.logDensity 1) n ω z ≤
      sampleLogLikelihood sample (ExpFamily.Binom.logDensity 1) n ω (m.estimate n ω)
    simpa only [sampleLogLikelihood_eq_fin] using hlog

/-- Include the fitted probability endpoints as atom likelihoods. -/
def closedJointDomain : Set (ℕ × V) := {q | q.2 0 ∈ Icc 0 1}

noncomputable def closedJointLikelihood (ν : ℝ) {n : ℕ} (x : Fin n → ℕ)
    (q : ℕ × V) : ℝ :=
  if q.2 0 = 0 then if ∀ i, x i = 0 then 1 else 0
  else if q.2 0 = 1 then if ∀ i, x i = q.1 then 1 else 0
  else jointLikelihood ν x q

theorem closedLikelihood_eq {ν : ℝ} {n : ℕ} {x : Fin n → ℕ} {q : ℕ × V}
    (hq : q ∈ jointDomain) : closedJointLikelihood ν x q = jointLikelihood ν x q := by
  have hp : q.2 0 ∈ Ioo 0 1 := hq
  simp [closedJointLikelihood, hp.1.ne', hp.2.ne]

theorem jointDomain_subset_closed : jointDomain ⊆ closedJointDomain :=
  fun _ h ↦ ⟨h.1.le,h.2.le⟩

/-- The endpoint fits are ruled out by binary occupancy, so the
interior-probability theorem also applies to maximization on the closed
fitting domain. -/
theorem held_nu_closed_mle_limit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] (ν : ℝ) {r : V}
    (hr : r ∈ ExpFamily.Binom.domain)
    (sample : IIDSample P (lawNat 1 (log (r 0/(1-r 0))) ν))
    (m : EstimatorSequence Ω V) (N : ℕ → Ω → ℕ)
    (hfit : Tendsto (fun n ↦ P {ω | ¬ ((N n ω,m.estimate n ω) ∈ closedJointDomain ∧
      IsMaxOn (closedJointLikelihood ν (fun i : Fin n ↦ sample.obs i ω)) closedJointDomain
        (N n ω,m.estimate n ω))}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | N n ω ≠ 1}) atTop (𝓝 0) ∧
    Consistent P m.estimate r ∧ Efficient P m.estimate r
      (Matrix.diagonal (fun _ ↦ 1 / (r 0*(1-r 0)))) := by
  let η := log (r 0/(1-r 0))
  let G (n : ℕ) : Set Ω := {ω | (∀ i : Fin n, sample.obs i ω ≤ 1) ∧
    (∃ i : Fin n, sample.obs i ω = 0) ∧ (∃ i : Fin n, sample.obs i ω = 1)}
  have hstay : ∀ᵐ ω ∂P, ∀ i : ℕ, sample.obs i ω ≤ 1 := by
    apply ae_all_iff.mpr
    intro i
    have aux (f : Ω → ℕ) (hl : HasLaw f (lawNat 1 η ν) P) :
        ∀ᵐ ω ∂P, f ω ≤ 1 := by
      rw [binary_law_eq] at hl
      exact ae_le_of_hasLaw_binomial hl
    exact aux _ (sample.law i)
  have hp (k : ℕ) (hk : k ∈ Finset.Iic 1) : 0 < (lawNat 1 η ν).real {k} := by
    let j : Fin 2 := ⟨k, by have := Finset.mem_Iic.mp hk; omega⟩
    change 0 < (lawNat 1 η ν).real {j.val}
    rw [lawNat_mass]
    exact cellMass_pos _ _ _ _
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
  apply held_nu_mle_limit ν hr sample m N
  let B (n : ℕ) : Set Ω := {ω | ¬ ((N n ω,m.estimate n ω) ∈ closedJointDomain ∧
      IsMaxOn (closedJointLikelihood ν (fun i : Fin n ↦ sample.obs i ω)) closedJointDomain
        (N n ω,m.estimate n ω))}
  have ht : Tendsto (fun n ↦ P ((G n)ᶜ ∪ B n)) atTop (𝓝 0) :=
    tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa [B] using hGfail.add hfit) (Eventually.of_forall fun _ ↦ bot_le)
      (Eventually.of_forall fun _ ↦ measure_union_le _ _)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro ω hw
  by_contra h
  simp only [mem_union,mem_compl_iff,not_or,not_not] at h
  have hm := not_not.mp h.2
  let x : Fin n → ℕ := fun i ↦ sample.obs i ω
  let q := (N n ω,m.estimate n ω)
  have hp : q.2 0 ∈ Icc 0 1 := hm.1
  have htrue : 0 < closedJointLikelihood ν x (1,r) := by
    rw [closedLikelihood_eq (show (1,r) ∈ jointDomain from hr)]
    exact jointLikelihood_pos ν x h.1.1 hr
  have hbest := hm.2 (jointDomain_subset_closed (show (1,r) ∈ jointDomain from hr))
  have hq : q ∈ jointDomain := by
    change q.2 0 ∈ Ioo 0 1
    have hzero : q.2 0 ≠ 0 := by
      intro hz
      have hnot : ¬ ∀ i, x i = 0 := by
        obtain ⟨i,hi⟩ := h.1.2.2
        intro hh
        exact one_ne_zero (hi.symm.trans (hh i))
      have he : closedJointLikelihood ν x q = 0 := by simp [closedJointLikelihood,hz,hnot]
      exact htrue.not_ge (hbest.trans_eq he)
    have hone : q.2 0 ≠ 1 := by
      intro hz
      have hnot : ¬ ∀ i, x i = q.1 := by
        obtain ⟨i,hi⟩ := h.1.2.1
        obtain ⟨j,hj⟩ := h.1.2.2
        intro hh
        have hzero : 0 = q.1 := hi.symm.trans (hh i)
        have hone : 1 = q.1 := hj.symm.trans (hh j)
        omega
      have he : closedJointLikelihood ν x q = 0 := by
        simp [closedJointLikelihood,hz,hnot]
      exact htrue.not_ge (hbest.trans_eq he)
    exact ⟨lt_of_le_of_ne hp.1 hzero.symm,lt_of_le_of_ne hp.2 hone⟩
  apply hw
  refine ⟨hq,?_⟩
  intro z hz
  have hc := hm.2 (jointDomain_subset_closed hz)
  change closedJointLikelihood ν x z ≤ closedJointLikelihood ν x q at hc
  rw [closedLikelihood_eq hz,closedLikelihood_eq hq] at hc
  exact hc

/-- At fixed size one, maximization on the closed reported probability
interval implies consistency and efficiency. -/
theorem held_size_nu_closed_mle_limit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] (ν : ℝ) {r : V}
    (hr : r ∈ ExpFamily.Binom.domain)
    (sample : IIDSample P (lawNat 1 (log (r 0/(1-r 0))) ν))
    (m : EstimatorSequence Ω V)
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω 0 ∈ Icc 0 1 ∧
      IsMaxOn (fun u : V ↦ closedJointLikelihood ν
        (fun i : Fin n ↦ sample.obs i ω) (1,u))
        {u | u 0 ∈ Icc 0 1} (m.estimate n ω))}) atTop (𝓝 0)) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r
      (Matrix.diagonal (fun _ ↦ 1 / (r 0*(1-r 0)))) := by
  let η := log (r 0/(1-r 0))
  let G (n : ℕ) : Set Ω := {ω | (∀ i : Fin n, sample.obs i ω ≤ 1) ∧
    (∃ i : Fin n, sample.obs i ω = 0) ∧ (∃ i : Fin n, sample.obs i ω = 1)}
  have hstay : ∀ᵐ ω ∂P, ∀ i : ℕ, sample.obs i ω ≤ 1 := by
    apply ae_all_iff.mpr
    intro i
    have aux (f : Ω → ℕ) (hl : HasLaw f (lawNat 1 η ν) P) :
        ∀ᵐ ω ∂P, f ω ≤ 1 := by
      rw [binary_law_eq] at hl
      exact ae_le_of_hasLaw_binomial hl
    exact aux _ (sample.law i)
  have hp (k : ℕ) (hk : k ∈ Finset.Iic 1) : 0 < (lawNat 1 η ν).real {k} := by
    let j : Fin 2 := ⟨k, by have := Finset.mem_Iic.mp hk; omega⟩
    change 0 < (lawNat 1 η ν).real {j.val}
    rw [lawNat_mass]
    exact cellMass_pos _ _ _ _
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
  apply held_size_nu_mle_limit ν hr sample m
  unfold MaximizesInProbability
  let B (n : ℕ) : Set Ω := {ω | ¬ (m.estimate n ω 0 ∈ Icc 0 1 ∧
      IsMaxOn (fun u : V ↦ closedJointLikelihood ν
        (fun i : Fin n ↦ sample.obs i ω) (1,u))
        {u | u 0 ∈ Icc 0 1} (m.estimate n ω))}
  have ht : Tendsto (fun n ↦ P ((G n)ᶜ ∪ B n)) atTop (𝓝 0) :=
    tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa [B] using hGfail.add hfit) (Eventually.of_forall fun _ ↦ bot_le)
      (Eventually.of_forall fun _ ↦ measure_union_le _ _)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro ω hw
  by_contra h
  simp only [mem_union,mem_compl_iff,not_or,not_not] at h
  have hm := not_not.mp h.2
  let x : Fin n → ℕ := fun i ↦ sample.obs i ω
  let u := m.estimate n ω
  have hp : u 0 ∈ Icc 0 1 := hm.1
  have htrue : 0 < closedJointLikelihood ν x (1,r) := by
    rw [closedLikelihood_eq (show (1,r) ∈ jointDomain from hr)]
    exact jointLikelihood_pos ν x h.1.1 hr
  have hbest := hm.2 (show r 0 ∈ Icc 0 1 from ⟨hr.1.le,hr.2.le⟩)
  have hq : u ∈ ExpFamily.Binom.domain := by
    change u 0 ∈ Ioo 0 1
    have hzero : u 0 ≠ 0 := by
      intro hz
      have hnot : ¬ ∀ i, x i = 0 := by
        obtain ⟨i,hi⟩ := h.1.2.2
        intro hh
        exact one_ne_zero (hi.symm.trans (hh i))
      have he : closedJointLikelihood ν x (1,u) = 0 := by simp [closedJointLikelihood,hz,hnot]
      exact htrue.not_ge (hbest.trans_eq he)
    have hone : u 0 ≠ 1 := by
      intro hz
      have hnot : ¬ ∀ i, x i = 1 := by
        obtain ⟨i,hi⟩ := h.1.2.1
        intro hh
        exact zero_ne_one (hi.symm.trans (hh i))
      have he : closedJointLikelihood ν x (1,u) = 0 := by
        simp [closedJointLikelihood,hz,hnot]
      exact htrue.not_ge (hbest.trans_eq he)
    exact ⟨lt_of_le_of_ne hp.1 hzero.symm,lt_of_le_of_ne hp.2 hone⟩
  apply hw
  refine ⟨hq,?_⟩
  intro z hz
  have hc := hm.2 (show z 0 ∈ Icc 0 1 from ⟨hz.1.le,hz.2.le⟩)
  change closedJointLikelihood ν x (1,z) ≤ closedJointLikelihood ν x (1,u) at hc
  rw [closedLikelihood_eq (show (1,z) ∈ jointDomain from hz),
    closedLikelihood_eq (show (1,u) ∈ jointDomain from hq)] at hc
  have hlog := log_le_log (jointLikelihood_pos ν x h.1.1 hz) hc
  rw [log_jointLikelihood ν x h.1.1 hz, log_jointLikelihood ν x h.1.1 hq] at hlog
  change sampleLogLikelihood sample (ExpFamily.Binom.logDensity 1) n ω z ≤
    sampleLogLikelihood sample (ExpFamily.Binom.logDensity 1) n ω u
  simpa only [sampleLogLikelihood_eq_fin] using hlog

end Asymptotics.CMBBinary
end
