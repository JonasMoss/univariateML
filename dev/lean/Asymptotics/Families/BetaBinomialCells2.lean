module

public import Asymptotics.Families.BetaBinomialAtoms
public import Asymptotics.Lattice.UniformCells
public import Asymptotics.Families.BetaBinomialHeld
public import Asymptotics.ExpFamily.DataTransform
import all Asymptotics.Families.BetaBinomialHeld
import all UnivariateML.Family.Discrete4BBinom
import all Asymptotics.Lattice.Cells

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
open UnivariateML.Discrete4BBinom

namespace Asymptotics.BetaBinomialAtoms

theorem adjacent_mass_ratio {N k : ℕ} (hk : k < N) {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    mass N (k+1) a b / mass N k a b =
      ((N:ℝ)-k)/((k:ℝ)+1)*(a+k)/(b+(N:ℝ)-k-1) := by
  have hch : ((k:ℝ)+1)*(N.choose (k+1):ℝ) = (N.choose k:ℝ)*((N:ℝ)-k) := by
    have h := congrArg (fun j : ℕ ↦ (j:ℝ)) (Nat.choose_succ_right_eq N k)
    push_cast [Nat.cast_sub hk.le] at h
    linarith
  have hR : rising (N-k) b = rising (N-(k+1)) b * (b+(N:ℝ)-k-1) := by
    conv_lhs => rw [show N-k=N-(k+1)+1 by omega]
    rw [rising,Finset.prod_range_succ,← rising,Nat.cast_sub (by omega : k+1≤N),Nat.cast_add,Nat.cast_one]
    ring
  have hR' : rising (k+1) a = rising k a*(a+k) := by
    simp [rising,Finset.prod_range_succ]
  have hden : 0 < b+(N:ℝ)-k-1 := by
    have h : (k:ℝ)+1 ≤ N := by exact_mod_cast hk
    linarith
  have hc : 0 < (N.choose k:ℝ) := Nat.cast_pos.mpr (Nat.choose_pos hk.le)
  unfold mass
  rw [hR,hR']
  field_simp [(rising_pos _ ha).ne',(rising_pos _ hb).ne',(rising_pos _ (add_pos ha hb)).ne',hc.ne',hden.ne']
  linear_combination hch

/-- Successive odds cannot fall arbitrarily fast in a larger-size
beta-binomial. This rules out approximating any positive finite truth
by positive-shape larger-size alternatives. -/
theorem larger_size_tail_bound {N m : ℕ} (hm : 0 < m) (hN : m < N)
    {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    4 * mass N (m+1) a b * mass N (m-1) a b ≥ (mass N m a b)^2 := by
  let Q := fun k ↦ mass N k a b
  have h1 := adjacent_mass_ratio hN ha hb
  have h2 := adjacent_mass_ratio (show m-1 < N by omega) ha hb
  rw [show m-1+1=m by omega,Nat.cast_sub (by omega : 1≤m),Nat.cast_one] at h2
  have hmR : 1 ≤ (m:ℝ) := by exact_mod_cast hm
  have hNR : (m:ℝ)+1 ≤ N := by exact_mod_cast hN
  let u := (N:ℝ)-m
  let v := (m:ℝ)
  let A := a+v-1
  let B := b+u-1
  have hu : 1 ≤ u := by dsimp [u]; linarith
  have hv : 1 ≤ v := hmR
  have hA : 0 < A := by dsimp [A,v]; linarith
  have hB : 0 < B := by dsimp [B,u]; linarith
  have hQ1 : 0 < Q (m-1) := mass_pos (by omega) ha hb
  have hQ2 : 0 < Q m := mass_pos hN.le ha hb
  have hQ3 : 0 < Q (m+1) := mass_pos hN ha hb
  have hrel1 : Q (m+1)/Q m = u/(v+1)*(A+1)/B := by
    dsimp [Q,u,v,A,B]
    convert h1 using 1 <;> ring
  have hrel2 : Q m/Q (m-1) = (u+1)/v*A/(B+1) := by
    dsimp [Q,u,v,A,B]
    convert h2 using 1 <;> ring
  have hf1 : (u+1)/2 ≤ u := by linarith
  have hf2 : (v+1)/2 ≤ v := by linarith
  have hprod : (u+1)*(v+1)*A*B ≤ 4*u*v*(A+1)*(B+1) := by
    have h := mul_le_mul hf1 hf2 (by positivity) (by positivity)
    have h' : (u+1)*(v+1) ≤ 4*u*v := by nlinarith
    have ha' : A ≤ A+1 := by linarith
    have hb' : B ≤ B+1 := by linarith
    exact mul_le_mul (mul_le_mul h' ha' hA.le (by positivity)) hb' hB.le (by positivity)
  have hineq : ((u+1)/v*A/(B+1)) ≤ 4*(u/(v+1)*(A+1)/B) := by
    have hv0 : 0 < v := by linarith
    rw [show (u+1)/v*A/(B+1) = (u+1)*A/(v*(B+1)) by field_simp (discharger := positivity),
      show 4*(u/(v+1)*(A+1)/B) = 4*u*(A+1)/((v+1)*B) by field_simp (discharger := positivity)]
    apply (div_le_div_iff₀ (by positivity) (by positivity)).2
    nlinarith only [hprod]
  rw [← hrel1,← hrel2] at hineq
  rw [show 4*(Q (m+1)/Q m) = (4*Q (m+1))/Q m by ring] at hineq
  have he := (div_le_div_iff₀ hQ1 hQ2).mp hineq
  nlinarith only [he]

/-- A uniform finite mass-vector gap from every larger-size alternative.
The leakage through m+1 is bounded below if the top true cell is close. -/
theorem larger_size_separation {m : ℕ} (hm : 0 < m) {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    ∃ δ > 0, ∀ N > m, ∀ c > 0, ∀ d > 0, ∃ k ∈ Finset.range (m+1),
      δ ≤ |mass N k c d - mass m k a b| := by
  let p := mass m m a b
  have hp : 0 < p := mass_pos le_rfl ha hb
  let δ := min (p/2) (p^2/(32*((m:ℝ)+1)))
  have hδ : 0 < δ := lt_min (by positivity) (by positivity)
  refine ⟨δ,hδ,?_⟩
  intro N hN c hc d hd
  by_contra! hnear
  let Q := law N c d hc hd
  have hqm : p/2 < mass N m c d := by
    have hn := abs_lt.mp (hnear m (Finset.mem_range.mpr (by omega)))
    have hd' : δ ≤ p/2 := min_le_left _ _
    dsimp [p] at *
    linarith [hn.1]
  have htail := larger_size_tail_bound hm hN hc hd
  have hprev : mass N (m-1) c d ≤ 1 := by
    rw [← law_mass N c d hc hd]
    exact measureReal_le_one
  have htpos : 0 ≤ mass N (m+1) c d := mass_nonneg _ _ hc hd
  have ht := mul_le_mul_of_nonneg_left hprev (show 0 ≤ 4*mass N (m+1) c d by positivity)
  have hmpos : 0 < mass N m c d := mass_pos hN.le hc hd
  have hsq : p^2/4 ≤ (mass N m c d)^2 := by
    nlinarith [mul_nonneg (sub_nonneg.mpr hqm.le) (show 0 ≤ mass N m c d+p/2 by positivity)]
  have hleak : p^2/16 ≤ mass N (m+1) c d := by nlinarith
  have hsum : (∑ k ∈ Finset.range (m+1), mass N k c d) + mass N (m+1) c d ≤ 1 := by
    rw [← Finset.sum_range_succ]
    have hh := Finset.sum_le_sum_of_subset_of_nonneg (Finset.range_mono (show m+2 ≤ N+1 by omega))
      (fun k _ _ ↦ mass_nonneg N k hc hd)
    exact hh.trans_eq (mass_sum N hc hd)
  have hdiff : ∑ k ∈ Finset.range (m+1), (mass m k a b - mass N k c d) ≤
      ((m:ℝ)+1)*δ := by
    calc
      _ ≤ ∑ k ∈ Finset.range (m+1), δ := Finset.sum_le_sum fun k hk ↦ by
        have h := (abs_lt.mp (hnear k hk)).1
        linarith
      _ = _ := by simp
  rw [Finset.sum_sub_distrib,mass_sum m ha hb] at hdiff
  have hδ' : δ ≤ p^2/(32*((m:ℝ)+1)) := min_le_right _ _
  have he := (le_div_iff₀ (show 0 < 32*((m:ℝ)+1) by positivity)).mp hδ'
  nlinarith

/-- All incorrect finite size cells are excluded eventually, uniformly
over the two positive shapes. The result also restricts to any held shape. -/
theorem size_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {m : ℕ} (hm : 0 < m) {a b : ℝ} (ha : 0 < a) (hb : 0 < b)
    (s : IIDSample P (law m a b ha hb : Measure ℕ)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ j : ℕ, j ≠ m → ∀ c > 0, ∀ d > 0,
      likelihood j (fun i : Fin n ↦ s.obs i ω) c d <
      likelihood m (fun i : Fin n ↦ s.obs i ω) a b := by
  let μ := law m a b ha hb
  let F := Finset.range (m+1)
  have hp : ∀ k ∈ F, 0 < (μ : Measure ℕ).real {k} := by
    intro k hk
    rw [show μ = law m a b ha hb from rfl,law_mass]
    exact mass_pos (by simpa [F] using hk) ha hb
  have hF : (μ : Measure ℕ).real F = 1 := by
    rw [← sum_measureReal_singleton]
    change ∑ k ∈ F, (law m a b ha hb : Measure ℕ).real {k} = 1
    simp_rw [law_mass]
    exact mass_sum m ha hb
  obtain ⟨δ,hδ,hsep⟩ := larger_size_separation hm ha hb
  let C : Set (ProbabilityMeasure ℕ) := {q | ∃ j > m, ∃ c > 0, ∃ d > 0,
    ∃ hc : 0 < c, ∃ hd : 0 < d, q = law j c d hc hd}
  have hg : ∀ q ∈ C, ∃ k ∈ F, δ ≤ |(q : Measure ℕ).real {k}-(μ : Measure ℕ).real {k}| := by
    rintro q ⟨j,hj,c,_,d,_,hc,hd,rfl⟩
    obtain ⟨k,hk,h⟩ := hsep j hj c hc d hd
    exact ⟨k,hk,by rw [law_mass,show μ = law m a b ha hb from rfl,law_mass]; exact h⟩
  have htail := Lattice.uniform_finite_support_recovery μ s F hp hF C δ hδ hg
  have hocc := Lattice.eventually_full_occupancy s F hp
  have hstay : ∀ᵐ ω ∂P, ∀ i, s.obs i ω ∈ F := by
    rw [ae_all_iff]
    intro i
    rw [(s.law i).ae_iff (p := fun k ↦ k ∈ F) (by fun_prop),ae_iff]
    change (μ : Measure ℕ) (↑F : Set ℕ)ᶜ = 0
    have hz := probReal_compl_eq_one_sub (μ := (μ : Measure ℕ)) F.measurableSet
    rw [hF,sub_self] at hz
    rw [← ENNReal.ofReal_toReal (measure_ne_top _ _),← measureReal_def,hz,ENNReal.ofReal_zero]
  filter_upwards [htail,hocc,hstay] with ω ht ho hs
  filter_upwards [ht,ho] with n ht ho
  intro j hj c hc d hd
  have hl : Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) (law j c d hc hd) <
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) μ := by
    rcases lt_or_gt_of_ne hj with hj | hj
    · have hpos : 0 < Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) μ :=
        Finset.prod_pos fun i _ ↦ hp _ (hs i)
      obtain ⟨i,hi,he⟩ := ho m (Finset.mem_range.mpr (by omega))
      apply Lattice.missing_atom_excluded _ _ _ hpos m ⟨⟨i,Finset.mem_range.mp hi⟩,he⟩
      rw [law_mass]
      simp [mass,Nat.choose_eq_zero_of_lt hj]
    · exact ht _ ⟨j,hj,c,hc,d,hd,hc,hd,rfl⟩
  change (∏ i : Fin n, (law j c d hc hd : Measure ℕ).real {s.obs i ω}) <
    ∏ i : Fin n, (law m a b ha hb : Measure ℕ).real {s.obs i ω} at hl
  simp_rw [law_mass] at hl
  exact hl

/-- The finite-cell smooth model and the count-law model use exactly the
same probabilities on the true support. -/
theorem held_mass_eq (N : ℕ) (p : BetaBinomialHeld.Parameter) (k : Fin (N+1)) :
    BetaBinomialHeld.mass N p k = mass N k.val (p 0) (p 1) := by
  unfold BetaBinomialHeld.mass mass BetaBinomialHeld.rising rising
  ring

theorem held_law_map (N : ℕ) (p : BetaBinomialHeld.Parameter) (hp : p ∈ BetaBinomialHeld.domain) :
    (BetaBinomialHeld.law N p).map (fun k : Fin (N+1) ↦ k.val) =
      (law N (p 0) (p 1) hp.1 hp.2 : Measure ℕ) := by
  haveI := BetaBinomialHeld.law_probability hp (N := N)
  haveI : IsProbabilityMeasure ((BetaBinomialHeld.law N p).map (fun k : Fin (N+1) ↦ k.val)) :=
    ⟨by rw [Measure.map_apply (by fun_prop) MeasurableSet.univ]; simp⟩
  apply Measure.ext_of_measureReal_singleton
  intro k
  rw [map_measureReal_apply (by fun_prop) (measurableSet_singleton _), law_mass]
  by_cases hk : k ≤ N
  · rw [show (fun j : Fin (N+1) ↦ j.val) ⁻¹' {k} = {⟨k,by omega⟩} by
      ext j
      simp only [mem_preimage,mem_singleton_iff]
      constructor
      · intro h; exact Fin.ext h
      · intro h; exact congrArg Fin.val h]
    rw [BetaBinomialHeld.singleton hp,held_mass_eq]
  · rw [show (fun j : Fin (N+1) ↦ j.val) ⁻¹' {k} = ∅ by ext j; simp; omega,measureReal_empty]
    simp [mass,Nat.choose_eq_zero_of_lt (by omega : N<k)]

/-- Joint likelihood maximization transfers to the regular fixed-size
shape likelihood, for any reported-coordinate slice containing the truth. -/
theorem joint_to_fixed {Ω E : Type*} [MeasurableSpace Ω] [MeasurableSpace E]
    {P : Measure Ω} [IsProbabilityMeasure P] {N : ℕ} (hN : 0 < N)
    {p : BetaBinomialHeld.Parameter} (hp : p ∈ BetaBinomialHeld.domain)
    (s : IIDSample P (BetaBinomialHeld.law N p))
    (g : E → BetaBinomialHeld.Parameter) (e0 : E) (he0 : g e0=p)
    (est : EstimatorSequence Ω E) (size : ℕ → Ω → ℕ)
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (g (est.estimate n ω) ∈ BetaBinomialHeld.domain ∧
        IsMaxOn (fun z : ℕ × E ↦ likelihood z.1 (fun i : Fin n ↦ (s.obs i ω).val)
          (g z.2 0) (g z.2 1))
          {z | g z.2 ∈ BetaBinomialHeld.domain} (size n ω,est.estimate n ω))}) atTop (𝓝 0)) :
    MaximizesInProbability s (fun x e ↦ BetaBinomialHeld.logDensity N x (g e))
      (g ⁻¹' BetaBinomialHeld.domain) est := by
  let t : IIDSample P (law N (p 0) (p 1) hp.1 hp.2 : Measure ℕ) :=
    ⟨fun i ω ↦ (s.obs i ω).val,
      s.independent.comp (fun _ (k : Fin (N+1)) ↦ k.val) (fun _ ↦ by fun_prop),
      fun i ↦ by
        rw [← held_law_map N p hp]
        exact (s.mapObservations (e := fun k : Fin (N+1) ↦ k.val) (by fun_prop)).law i⟩
  have ht : ∀ i ω, t.obs i ω = (s.obs i ω).val := fun _ _ ↦ rfl
  let G (n : ℕ) : Set Ω := {ω | ∀ j : ℕ, j ≠ N → ∀ c > 0, ∀ d > 0,
    likelihood j (fun i : Fin n ↦ (s.obs i ω).val) c d <
      likelihood N (fun i : Fin n ↦ (s.obs i ω).val) (p 0) (p 1)}
  have hGe : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n := by
    have h := size_recovery hN hp.1 hp.2 t
    simpa only [ht,G,mem_setOf_eq] using h
  have hG : ∀ n, NullMeasurableSet (G n) P := by
    intro n
    let H : Set (Fin n → Fin (N+1)) := {x | ∀ j : ℕ, j ≠ N → ∀ c > 0, ∀ d > 0,
      likelihood j (fun i : Fin n ↦ (x i).val) c d <
        likelihood N (fun i : Fin n ↦ (x i).val) (p 0) (p 1)}
    change NullMeasurableSet ((fun ω (i : Fin n) ↦ s.obs i ω) ⁻¹' H) P
    exact (AEMeasurable.of_eval fun i : Fin n ↦ (s.law i).aemeasurable).nullMeasurableSet_preimage MeasurableSet.of_discrete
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
  unfold MaximizesInProbability
  have hsum := hg.add hfit
  rw [zero_add] at hsum
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hsum
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply (measure_mono (t := (G n)ᶜ ∪ {ω | ¬ (g (est.estimate n ω) ∈ BetaBinomialHeld.domain ∧
      IsMaxOn (fun z : ℕ × E ↦ likelihood z.1 (fun i : Fin n ↦ (s.obs i ω).val)
        (g z.2 0) (g z.2 1))
        {z | g z.2 ∈ BetaBinomialHeld.domain} (size n ω,est.estimate n ω))}) ?_).trans (measure_union_le _ _)
  intro ω hw
  by_cases hgood : ω ∈ G n
  · apply Or.inr
    rintro ⟨hdom,hmax⟩
    have hp0 : g e0 ∈ BetaBinomialHeld.domain := he0.symm ▸ hp
    have hsize : size n ω = N := by
      by_contra hne
      have hh := hmax (show (N,e0) ∈ {z : ℕ × E | g z.2 ∈ BetaBinomialHeld.domain} from hp0)
      change likelihood N (fun i : Fin n ↦ (s.obs i ω).val) (g e0 0) (g e0 1) ≤
        likelihood (size n ω) (fun i : Fin n ↦ (s.obs i ω).val) (g (est.estimate n ω) 0) (g (est.estimate n ω) 1) at hh
      rw [he0] at hh
      exact (hgood _ hne _ hdom.1 _ hdom.2).not_ge hh
    apply hw
    refine ⟨hdom,?_⟩
    intro e he
    have hle := hmax (show (N,e) ∈ {z : ℕ × E | g z.2 ∈ BetaBinomialHeld.domain} from he)
    change likelihood N (fun i : Fin n ↦ (s.obs i ω).val) (g e 0) (g e 1) ≤
      likelihood (size n ω) (fun i : Fin n ↦ (s.obs i ω).val) (g (est.estimate n ω) 0) (g (est.estimate n ω) 1) at hle
    rw [hsize] at hle
    have hex (e : E) (he : g e ∈ BetaBinomialHeld.domain) :
      Real.log (likelihood N (fun i : Fin n ↦ (s.obs i ω).val) (g e 0) (g e 1)) =
        sampleLogLikelihood s (fun x e ↦ BetaBinomialHeld.logDensity N x (g e)) n ω e := by
      change Real.log (∏ i : Fin n, mass N (s.obs i ω).val (g e 0) (g e 1)) = _
      rw [Real.log_prod (fun (i : Fin n) _ ↦ (mass_pos (show (s.obs i ω).val ≤ N from Nat.lt_succ_iff.mp (s.obs i ω).isLt) he.1 he.2).ne'),
        sampleLogLikelihood_eq_fin]
      unfold finLogLikelihood BetaBinomialHeld.logDensity
      simp_rw [held_mass_eq]
    have hpos : 0 < likelihood N (fun i : Fin n ↦ (s.obs i ω).val) (g e 0) (g e 1) :=
      Finset.prod_pos fun i _ ↦ mass_pos (show (s.obs i ω).val ≤ N from Nat.lt_succ_iff.mp (s.obs i ω).isLt) he.1 he.2
    change sampleLogLikelihood s (fun x e ↦ BetaBinomialHeld.logDensity N x (g e)) n ω e ≤
      sampleLogLikelihood s (fun x e ↦ BetaBinomialHeld.logDensity N x (g e)) n ω (est.estimate n ω)
    exact (hex e he).symm.le.trans ((Real.log_le_log hpos hle).trans_eq (hex _ hdom))
  · exact Or.inl hgood

/-- The uniform gap survives taking the entire weak closure of
larger-size distributions, not just individual classified escape paths. -/
theorem larger_size_closure_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {m : ℕ} (hm : 0 < m) {a b : ℝ} (ha : 0 < a) (hb : 0 < b)
    (s : IIDSample P (law m a b ha hb : Measure ℕ)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q ∈ closure {q : ProbabilityMeasure ℕ |
      ∃ N > m, ∃ c d : ℝ, ∃ hc : 0 < c, ∃ hd : 0 < d, q = law N c d hc hd},
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) q <
        Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) (law m a b ha hb) := by
  let μ := law m a b ha hb
  let F := Finset.range (m+1)
  have hp : ∀ k ∈ F, 0 < (μ : Measure ℕ).real {k} := by
    intro k hk
    rw [show μ = law m a b ha hb from rfl,law_mass]
    exact mass_pos (by simpa [F] using hk) ha hb
  have hF : (μ : Measure ℕ).real F = 1 := by
    rw [← sum_measureReal_singleton]
    change ∑ k ∈ F, (law m a b ha hb : Measure ℕ).real {k} = 1
    simp_rw [law_mass]
    exact mass_sum m ha hb
  obtain ⟨δ,hδ,hsep⟩ := larger_size_separation hm ha hb
  let C : Set (ProbabilityMeasure ℕ) := {q | ∃ N > m, ∃ c d : ℝ,
    ∃ hc : 0 < c, ∃ hd : 0 < d, q = law N c d hc hd}
  let D : Set (ProbabilityMeasure ℕ) := {q | ∃ k ∈ F, δ ≤ |(q : Measure ℕ).real {k}-(μ : Measure ℕ).real {k}|}
  have hcont (k : ℕ) : Continuous (fun q : ProbabilityMeasure ℕ ↦ (q : Measure ℕ).real {k}) := by
    apply continuous_iff_continuousAt.mpr
    intro q
    exact NNReal.continuous_coe.continuousAt.tendsto.comp
      (ProbabilityMeasure.tendsto_measure_of_isClopen_of_tendsto (μ := q) tendsto_id
        (⟨isClosed_singleton,isOpen_discrete _⟩ : IsClopen ({k}:Set ℕ)))
  have hD : IsClosed D := by
    have hEq : D = ⋃ k ∈ F, {q : ProbabilityMeasure ℕ | δ ≤ |(q : Measure ℕ).real {k}-(μ : Measure ℕ).real {k}|} := by
      ext q
      simp [D]
    rw [hEq]
    exact F.finite_toSet.isClosed_biUnion fun k _ ↦ isClosed_le continuous_const ((hcont k).sub continuous_const).abs
  have hsub : C ⊆ D := by
    rintro q ⟨N,hN,c,d,hc,hd,rfl⟩
    obtain ⟨k,hk,h⟩ := hsep N hN c hc d hd
    exact ⟨k,hk,by rw [law_mass,show μ = law m a b ha hb from rfl,law_mass]; exact h⟩
  exact Lattice.uniform_finite_support_recovery μ s F hp hF (closure C) δ hδ (closure_minimal hsub hD)

/-- Every fixed-size escaping shape sequence is uniformly excluded,
including its weak limit. This handles the shape-to-zero, infinite-shape
and joint shape-boundary competitors without naming each path. -/
theorem fixed_size_escape_closure_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {m : ℕ} (hm : 2 ≤ m) {p : BetaBinomialHeld.Parameter} (hp : p ∈ BetaBinomialHeld.domain)
    (s : IIDSample P (law m (p 0) (p 1) hp.1 hp.2 : Measure ℕ))
    {ε : ℝ} (hε : 0 < ε) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q ∈ closure {q : ProbabilityMeasure ℕ |
      ∃ z : BetaBinomialHeld.Parameter, ∃ hz : z ∈ BetaBinomialHeld.domain,
        ε ≤ dist z p ∧ q = law m (z 0) (z 1) hz.1 hz.2},
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) q <
        Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) (law m (p 0) (p 1) hp.1 hp.2) := by
  let μ := law m (p 0) (p 1) hp.1 hp.2
  let F := Finset.range (m+1)
  have hpos : ∀ k ∈ F, 0 < (μ : Measure ℕ).real {k} := by
    intro k hk
    rw [show μ = law m (p 0) (p 1) hp.1 hp.2 from rfl,law_mass]
    exact mass_pos (by simpa [F] using hk) hp.1 hp.2
  have hF : (μ : Measure ℕ).real F = 1 := by
    rw [← sum_measureReal_singleton]
    change ∑ k ∈ F, (law m (p 0) (p 1) hp.1 hp.2 : Measure ℕ).real {k} = 1
    simp_rw [law_mass]
    exact mass_sum m hp.1 hp.2
  obtain ⟨δ,hδ,hsep⟩ := BetaBinomialHeld.mass_separation hm hp hε
  let C : Set (ProbabilityMeasure ℕ) := {q | ∃ z : BetaBinomialHeld.Parameter,
    ∃ hz : z ∈ BetaBinomialHeld.domain, ε ≤ dist z p ∧ q = law m (z 0) (z 1) hz.1 hz.2}
  let D : Set (ProbabilityMeasure ℕ) := {q | ∃ k ∈ F, δ ≤ |(q : Measure ℕ).real {k}-(μ : Measure ℕ).real {k}|}
  have hcont (k : ℕ) : Continuous (fun q : ProbabilityMeasure ℕ ↦ (q : Measure ℕ).real {k}) := by
    apply continuous_iff_continuousAt.mpr
    intro q
    exact NNReal.continuous_coe.continuousAt.tendsto.comp
      (ProbabilityMeasure.tendsto_measure_of_isClopen_of_tendsto (μ := q) tendsto_id
        (⟨isClosed_singleton,isOpen_discrete _⟩ : IsClopen ({k}:Set ℕ)))
  have hD : IsClosed D := by
    have hEq : D = ⋃ k ∈ F, {q : ProbabilityMeasure ℕ | δ ≤ |(q : Measure ℕ).real {k}-(μ : Measure ℕ).real {k}|} := by
      ext q
      simp [D]
    rw [hEq]
    exact F.finite_toSet.isClosed_biUnion fun k _ ↦ isClosed_le continuous_const ((hcont k).sub continuous_const).abs
  have hsub : C ⊆ D := by
    rintro q ⟨z,hz,he,rfl⟩
    obtain ⟨k,hk⟩ := hsep z hz he
    refine ⟨k.val,Finset.mem_range.mpr k.isLt,?_⟩
    rw [law_mass,show μ = law m (p 0) (p 1) hp.1 hp.2 from rfl,law_mass,
      ← held_mass_eq m z k,← held_mass_eq m p k]
    exact hk
  exact Lattice.uniform_finite_support_recovery μ s F hpos hF (closure C) δ hδ (closure_minimal hsub hD)

end Asymptotics.BetaBinomialAtoms
end
