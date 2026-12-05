module

public import Asymptotics.Families.SingularDiscreteDesign
public import Asymptotics.Reparam.Delta
public import Asymptotics.Families.HyperBinaryFaceLimit
import Mathlib.Analysis.Calculus.Deriv.Inv

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped unitInterval ENNReal

namespace Asymptotics.Disc2BBinomBinary

/-- With either positive shape fixed, the binary slice spans the whole
interior Bernoulli model. -/
theorem covers_alpha {a : ℝ} (ha : 0<a) (p : I) (hp : (p:ℝ) ∈ Ioo 0 1) :
    ∃ b : ℝ, ∃ hb : 0<b,
      (BetaBinomialAtoms.law 1 a b ha hb : Measure ℕ) = binomial 1 p := by
  refine ⟨a*(1-(p:ℝ))/p, by positivity [hp.1,sub_pos.mpr hp.2], ?_⟩
  rw [SingularDiscreteDesign.betaBinomial_binary]
  congr 1
  apply Subtype.ext
  change a/(a+a*(1-(p:ℝ))/p)=(p:ℝ)
  have h : a+a*(1-(p:ℝ))/p = a/p := by field_simp [hp.1.ne']; ring
  rw [h]
  field_simp [ha.ne',hp.1.ne']

theorem covers_beta {b : ℝ} (hb : 0<b) (p : I) (hp : (p:ℝ) ∈ Ioo 0 1) :
    ∃ a : ℝ, ∃ ha : 0<a,
      (BetaBinomialAtoms.law 1 a b ha hb : Measure ℕ) = binomial 1 p := by
  refine ⟨b*(p:ℝ)/(1-p), by positivity [hp.1,sub_pos.mpr hp.2], ?_⟩
  rw [SingularDiscreteDesign.betaBinomial_binary]
  congr 1
  apply Subtype.ext
  change b*(p:ℝ)/(1-p)/(b*(p:ℝ)/(1-p)+b)=(p:ℝ)
  have h : b*(p:ℝ)/(1-p)+b = b/(1-p) := by field_simp [sub_ne_zero.mpr hp.2.ne']; ring
  rw [h]
  field_simp [hb.ne',sub_ne_zero.mpr hp.2.ne']

/-- All finite maximizing coefficients in a held-alpha slice recover
the binary size exactly once both cells are occupied. -/
theorem alpha_size_exact {n N : ℕ} (x : Fin n→ℕ)
    (hx : ∀ i, x i≤1) (h0 : ∃ i,x i=0) (h1 : ∃ i,x i=1)
    {a b : ℝ} (ha : 0<a) (hb : 0<b)
    (C : Set (ProbabilityMeasure ℕ))
    (hC : ∀ b' (hb' : 0<b'), BetaBinomialAtoms.law 1 a b' ha hb' ∈ C)
    (hm : IsMaxOn (Lattice.massLikelihood x) C (BetaBinomialAtoms.law N a b ha hb)) :
    N=1 := by
  apply SingularDiscreteDesign.betaBinomial_binary_size_exact x hx h0 h1 C _ N a b ha hb hm
  intro p hp
  obtain ⟨b',hb',he⟩ := covers_alpha ha p hp
  have he' : BetaBinomialAtoms.law 1 a b' ha hb' = ⟨binomial 1 p,inferInstance⟩ :=
    ProbabilityMeasure.toMeasure_injective he
  rw [← he']
  exact hC b' hb'

theorem beta_size_exact {n N : ℕ} (x : Fin n→ℕ)
    (hx : ∀ i, x i≤1) (h0 : ∃ i,x i=0) (h1 : ∃ i,x i=1)
    {a b : ℝ} (ha : 0<a) (hb : 0<b)
    (C : Set (ProbabilityMeasure ℕ))
    (hC : ∀ a' (ha' : 0<a'), BetaBinomialAtoms.law 1 a' b ha' hb ∈ C)
    (hm : IsMaxOn (Lattice.massLikelihood x) C (BetaBinomialAtoms.law N a b ha hb)) :
    N=1 := by
  apply SingularDiscreteDesign.betaBinomial_binary_size_exact x hx h0 h1 C _ N a b ha hb hm
  intro p hp
  obtain ⟨a',ha',he⟩ := covers_beta hb p hp
  have he' : BetaBinomialAtoms.law 1 a' b ha' hb = ⟨binomial 1 p,inferInstance⟩ :=
    ProbabilityMeasure.toMeasure_injective he
  rw [← he']
  exact hC a' ha'

theorem binary_argmax {n : ℕ} (hn : 0<n) (x : Fin n→ℕ)
    (hx : ∀ i, x i=0∨x i=1) (h0 : ∃ i,x i=0) (h1 : ∃ i,x i=1)
    (C : Set (ProbabilityMeasure ℕ))
    (hC : ∀ p : I, (p:ℝ)∈Ioo 0 1 → (⟨binomial 1 p,inferInstance⟩ : ProbabilityMeasure ℕ)∈C)
    (q : ProbabilityMeasure ℕ) (hm : IsMaxOn (Lattice.massLikelihood x) C q) :
    (q : Measure ℕ).real {1} = (∑ i, (x i:ℝ))/(n:ℝ) := by
  classical
  obtain ⟨p,hp,hs⟩ := Lattice.pair_saturated_mle hn 0 1 (by decide) x hx
  have hsum : (n:ℝ)*(p:ℝ)=∑ i, (x i:ℝ) := by
    rw [hp,Nat.cast_sum]
    apply Finset.sum_congr rfl
    intro i _
    rcases hx i with h|h <;> simp [h]
  have hl : 0 < ∑ i, (x i:ℝ) := by
    obtain ⟨i,hi⟩ := h1
    have hh := Finset.single_le_sum (s:=Finset.univ) (f:=fun i : Fin n ↦ (x i:ℝ))
      (fun j _ ↦ Nat.cast_nonneg _) (Finset.mem_univ i)
    rw [hi,Nat.cast_one] at hh
    linarith
  have hu : ∑ i, (x i:ℝ) < (n:ℝ) := by
    obtain ⟨i,hi⟩ := h0
    have h := Finset.sum_lt_sum (s:=Finset.univ) (g:=fun _ : Fin n ↦ (1:ℝ))
      (f:=fun j ↦ (x j:ℝ)) (fun j _ ↦ by rcases hx j with hh|hh <;> simp [hh])
      ⟨i,Finset.mem_univ i,by simp [hi]⟩
    simpa using h
  have hp' : (p:ℝ)∈Ioo 0 1 := by
    constructor
    · exact pos_of_mul_pos_right (by rw [hsum]; exact hl) (Nat.cast_nonneg n)
    · have hh : (n:ℝ)*(p:ℝ)<(n:ℝ)*1 := by rw [hsum,mul_one]; exact hu
      exact lt_of_mul_lt_mul_left hh (Nat.cast_nonneg n)
  have hmem : Lattice.pairLaw (0:ℕ) 1 p ∈ C := by
    have he : Lattice.pairLaw (0:ℕ) 1 p = ⟨binomial 1 p,inferInstance⟩ :=
      ProbabilityMeasure.toMeasure_injective (HypergeometricCells.pair_binary_law_eq p)
    rw [he]
    exact hC p hp'
  have he := (hs q).2.mp (le_antisymm (hs q).1 (hm hmem))
  rw [he,Lattice.pairLaw_mass_b 0 1 (by decide)]
  exact (eq_div_iff (Nat.cast_ne_zero.mpr hn.ne')).mpr (by rw [mul_comm,hsum])

/-- Algebraic identification in the two held slices, including every
finite maximizing parameter on an occupied binary sample. -/
theorem shape_inverse {a b : ℝ} (ha : 0<a) (hb : 0<b) :
    let p := (BetaBinomialAtoms.law 1 a b ha hb : Measure ℕ).real {1}
    b=a*(1-p)/p ∧ a=b*p/(1-p) := by
  dsimp only
  rw [SingularDiscreteDesign.betaBinomial_binary,binomial_real_singleton]
  norm_num
  have hab : 0<a+b := add_pos ha hb
  have h : 1-a/(a+b)=b/(a+b) := by field_simp [hab.ne']; ring
  rw [h]
  constructor <;> field_simp [ha.ne',hb.ne',hab.ne']

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Complete probability-quotient limit for the binary large-population
subcase, over the actual integer family or its closure. -/
theorem binary_mle_limit (p : I)
    (s : IIDSample P (binomial 1 p))
    (D : Set (ProbabilityMeasure ℕ))
    (hD : ∀ q : I, (q:ℝ) ∈ Ioo 0 1 →
      (⟨binomial 1 q,inferInstance⟩ : ProbabilityMeasure ℕ)∈D)
    (hp : (p:ℝ)∈Ioo 0 1)
    (fit : ℕ → Ω → ProbabilityMeasure ℕ) (m : EstimatorSequence Ω ℝ)
    (hm : ∀ n w, m.estimate n w = (fit n w : Measure ℕ).real {1})
    (hfit : Tendsto (fun n ↦ P {w | ¬ IsMaxOn
       (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)) D (fit n w)}) atTop (𝓝 0)) :
    Consistent P m.estimate (p:ℝ) ∧
    TendstoInDistribution (rootNError m.estimate (p:ℝ)) atTop id (fun _ ↦ P)
      (gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal) := by
  let G (n : ℕ) (w : Ω) := (Real.sqrt (n:ℝ))⁻¹ *
    ((∑ i∈Finset.range n,(s.obs i w:ℝ))-(n:ℝ)*(p:ℝ))
  let s' : IIDSample P (Lattice.pairLaw (0:ℕ) 1 p : Measure ℕ) :=
    ⟨s.obs,s.independent,fun i ↦ by rw [HypergeometricCells.pair_binary_law_eq]; exact s.law i⟩
  have hlim := HypergeometricCells.binary_sample_clt p s'
  have hocc := Lattice.eventually_full_occupancy s (Finset.Iic 1) (fun k hk ↦ by
    rw [binomial_real_singleton]
    exact mul_pos (mul_pos (by exact_mod_cast Nat.choose_pos (Finset.mem_Iic.mp hk))
      (pow_pos hp.1 _)) (pow_pos (sub_pos.mpr hp.2) _))

  have hs : ∀ᵐ w ∂P, ∀ i : ℕ, s.obs i w=0∨s.obs i w=1 := by
    apply ae_all_iff.mpr
    intro i
    have hL := s.law i
    filter_upwards [ae_le_of_hasLaw_binomial hL] with w hw
    omega
  let E (n : ℕ) : Set Ω := {w | (∀ i : Fin n,s.obs i w≤1) ∧
    (∃ i : Fin n,s.obs i w=0) ∧ (∃ i : Fin n,s.obs i w=1)}
  have hE : ∀ n, NullMeasurableSet (E n) P := by
    intro n
    let D : Ω → (Fin n → ℕ) := fun ω i ↦ s.obs i ω
    have hd : AEMeasurable D P := aemeasurable_pi_iff.mpr fun i ↦ (s.law i).aemeasurable
    let S : Set (Fin n → ℕ) := {x | (∀ i, x i ≤ 1) ∧
      (∃ i, x i = 0) ∧ (∃ i, x i = 1)}
    exact hd.nullMeasurableSet_preimage (Set.to_countable S).measurableSet
  have hev : ∀ᵐ w ∂P, ∀ᶠ n in atTop, w∈E n := by
    filter_upwards [hs,hocc] with w hw ho
    filter_upwards [ho] with n hn
    obtain ⟨i,hi,he⟩ := hn 0 (by simp)
    obtain ⟨j,hj,hf⟩ := hn 1 (by simp)
    exact ⟨fun i ↦ by rcases hw i with hh|hh <;> omega,
      ⟨⟨i,Finset.mem_range.mp hi⟩,he⟩,⟨⟨j,Finset.mem_range.mp hj⟩,hf⟩⟩
  have hEfail := nullEvent_failure hE hev
  have herror : TendstoInMeasure P (fun n w ↦ rootNError m.estimate (p:ℝ) n w-G n w)
      atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (by simpa only [add_zero] using hEfail.add hfit)
      (Eventually.of_forall fun _ ↦ bot_le) ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    refine (measure_union_le _ _).trans' ?_
    apply measure_mono_ae
    filter_upwards [hs] with w hw
    intro he
    by_contra hf
    have hgood : w∈E n := by simpa using (not_or.mp hf).1
    have hmax := not_not.mp (not_or.mp hf).2
    have h := binary_argmax hn (fun i : Fin n ↦ s.obs i w) (fun i ↦ hw i) hgood.2.1 hgood.2.2 D hD (fit n w) hmax
    rw [← hm] at h
    rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (s.obs i w:ℝ)) n] at h
    have hs' : Real.sqrt (n:ℝ) ≠ 0 := Real.sqrt_ne_zero'.mpr (by exact_mod_cast hn)
    have hEq : rootNError m.estimate (p:ℝ) n w=G n w := by
      unfold rootNError G
      rw [h,smul_eq_mul]
      field_simp [hs',show (n:ℝ)≠0 by exact_mod_cast hn.ne']
      rw [Real.sq_sqrt (by positivity)]
    rw [hEq,sub_self,sub_zero,norm_zero] at he
    exact hε.not_ge he
  have h := limit_of_sub_tendstoInMeasure (show TendstoInDistribution G atTop id (fun _ ↦ P)
      (gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal) from hlim)
    (fun n ↦ by unfold rootNError; exact ((m.measurable_estimate n).sub_const _).const_mul _ |>.aemeasurable)
    herror
  exact ⟨consistent_of_rootN_limit h,h⟩


/-- Delta method in the actual free shape, with alpha held. -/
theorem alpha_shape_limit {p a : ℝ} (hp : 0<p)
    {m : EstimatorSequence Ω ℝ}
    (h : TendstoInDistribution (rootNError m.estimate p) atTop id (fun _ ↦ P)
      (gaussianReal 0 (p*(1-p)).toNNReal)) :
    TendstoInDistribution
      (rootNError (fun n w ↦ a*(1-m.estimate n w)/m.estimate n w) (a*(1-p)/p))
      atTop (fun z : ℝ ↦ (-a/p^2)*z) (fun _ ↦ P)
      (gaussianReal 0 (p*(1-p)).toNNReal) := by
  have hd : HasDerivAt (fun x : ℝ ↦ a*(1-x)/x) (-a/p^2) p := by
    convert ((hasDerivAt_const p a).mul ((hasDerivAt_const p 1).sub (hasDerivAt_id p))).div
      (hasDerivAt_id p) hp.ne' using 1
    · rfl
    · simp [id]; ring
  convert Reparam.delta_method hd.hasFDerivAt
    ((measurable_const.mul (measurable_const.sub measurable_id)).div measurable_id) h using 1
  all_goals first | rfl | (ext z; change _ = z * _; ring)

theorem beta_shape_limit {p b : ℝ} (hp : p<1)
    {m : EstimatorSequence Ω ℝ}
    (h : TendstoInDistribution (rootNError m.estimate p) atTop id (fun _ ↦ P)
      (gaussianReal 0 (p*(1-p)).toNNReal)) :
    TendstoInDistribution
      (rootNError (fun n w ↦ b*m.estimate n w/(1-m.estimate n w)) (b*p/(1-p)))
      atTop (fun z : ℝ ↦ (b/(1-p)^2)*z) (fun _ ↦ P)
      (gaussianReal 0 (p*(1-p)).toNNReal) := by
  have hd : HasDerivAt (fun x : ℝ ↦ b*x/(1-x)) (b/(1-p)^2) p := by
    convert ((hasDerivAt_const p b).mul (hasDerivAt_id p)).div
      ((hasDerivAt_const p 1).sub (hasDerivAt_id p)) (sub_ne_zero.mpr hp.ne') using 1
    · rfl
    · simp [id]; ring
  convert Reparam.delta_method hd.hasFDerivAt
    ((measurable_const.mul measurable_id).div (measurable_const.sub measurable_id)) h using 1
  all_goals first | rfl | (ext z; change _ = z * _; ring)

/-- Occupancy of both binary cells tends to one, with a measurable
finite-data event. -/
theorem occupancy {p : I} (hp : (p:ℝ)∈Ioo 0 1)
    (s : IIDSample P (binomial 1 p)) :
    Tendsto (fun n ↦ P {w | ¬((∀ i : Fin n,s.obs i w≤1) ∧
      (∃ i : Fin n,s.obs i w=0) ∧ (∃ i : Fin n,s.obs i w=1))}) atTop (𝓝 0) := by
  let G (n : ℕ) : Set Ω := {w | (∀ i : Fin n,s.obs i w≤1) ∧
    (∃ i : Fin n,s.obs i w=0) ∧ (∃ i : Fin n,s.obs i w=1)}
  have hstay : ∀ᵐ w ∂P, ∀ i : ℕ, s.obs i w≤1 :=
    ae_all_iff.mpr fun i ↦ ae_le_of_hasLaw_binomial (s.law i)
  have hocc := Lattice.eventually_full_occupancy s (Finset.Iic 1) (fun k hk ↦ by
    rw [binomial_real_singleton]
    exact mul_pos (mul_pos (by exact_mod_cast Nat.choose_pos (Finset.mem_Iic.mp hk))
      (pow_pos hp.1 _)) (pow_pos (sub_pos.mpr hp.2) _))
  apply nullEvent_failure (G:=G)
  · intro n
    let D : Ω→(Fin n→ℕ) := fun w i ↦ s.obs i w
    have hm : AEMeasurable D P := aemeasurable_pi_iff.mpr fun i ↦ (s.law i).aemeasurable
    exact hm.nullMeasurableSet_preimage (Set.to_countable {x : Fin n→ℕ |
      (∀ i,x i≤1) ∧ (∃ i,x i=0) ∧ (∃ i,x i=1)}).measurableSet
  · filter_upwards [hstay,hocc] with w hs ho
    filter_upwards [ho] with n hn
    obtain ⟨i,hi,he⟩ := hn 0 (by simp)
    obtain ⟨j,hj,hf⟩ := hn 1 (by simp)
    exact ⟨fun i ↦ hs i,⟨⟨i,Finset.mem_range.mp hi⟩,he⟩,⟨⟨j,Finset.mem_range.mp hj⟩,hf⟩⟩

/-- Transfer from jointly fitted finite size and shapes to the binary
experiment. No approximate size-consistency assumption is made. -/
theorem finite_fit_transfer {p : I} (hp : (p:ℝ)∈Ioo 0 1)
    (s : IIDSample P (binomial 1 p))
    (C : Set (ProbabilityMeasure ℕ))
    (hC : ∀ q : I, (q:ℝ)∈Ioo 0 1 →
      (⟨binomial 1 q,inferInstance⟩ : ProbabilityMeasure ℕ)∈C)
    (N : ℕ→Ω→ℕ) (a b : ℕ→Ω→ℝ)
    (ha : ∀ n w,0<a n w) (hb : ∀ n w,0<b n w)
    (m : EstimatorSequence Ω ℝ) (hprob : ∀ n w,m.estimate n w=a n w/(a n w+b n w))
    (hm : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)) C
      (BetaBinomialAtoms.law (N n w) (a n w) (b n w) (ha n w) (hb n w))}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {w | N n w≠1}) atTop (𝓝 0) ∧
    TendstoInDistribution (rootNError m.estimate (p:ℝ)) atTop id (fun _ ↦ P)
      (gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal) := by
  let G (n : ℕ) : Set Ω := {w | (∀ i : Fin n,s.obs i w≤1) ∧
    (∃ i : Fin n,s.obs i w=0) ∧ (∃ i : Fin n,s.obs i w=1)}
  let B (n : ℕ) : Set Ω := {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)) C
    (BetaBinomialAtoms.law (N n w) (a n w) (b n w) (ha n w) (hb n w))}
  have hbad : Tendsto (fun n ↦ P ((G n)ᶜ∪B n)) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (show Tendsto (fun _ : ℕ ↦ (0:ℝ≥0∞)) atTop (𝓝 0) from tendsto_const_nhds)
      (by simpa only [add_zero] using (occupancy hp s).add hm) (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_union_le _ _
  have hsize (n : ℕ) (w : Ω) (h : w∉(G n)ᶜ∪B n) : N n w=1 := by
    have hg : w∈G n := by by_contra hh; exact h (Or.inl hh)
    have hf : IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)) C
      (BetaBinomialAtoms.law (N n w) (a n w) (b n w) (ha n w) (hb n w)) := by
      by_contra hh; exact h (Or.inr hh)
    exact SingularDiscreteDesign.betaBinomial_binary_size_exact _ hg.1 hg.2.1 hg.2.2
      C hC (N n w) _ _ (ha n w) (hb n w) hf
  have hsize' : Tendsto (fun n ↦ P {w | N n w≠1}) atTop (𝓝 0) :=
    tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hbad
      (Eventually.of_forall fun _ ↦ bot_le)
      (Eventually.of_forall fun n ↦ measure_mono (fun w hw ↦ by by_contra h; exact hw (hsize n w h)))
  let f (n : ℕ) (w : Ω) := BetaBinomialAtoms.law 1 (a n w) (b n w) (ha n w) (hb n w)
  have hf : ∀ n w,m.estimate n w=(f n w:Measure ℕ).real {1} := by
    intro n w
    rw [hprob]
    unfold f
    rw [SingularDiscreteDesign.betaBinomial_binary,binomial_real_singleton]
    norm_num
  have hfit' : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)) C (f n w)})
      atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hbad
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw
    by_contra h
    have hN := hsize n w h
    unfold f at hw
    have hh : w∉B n := fun hb ↦ h (Or.inr hb)
    apply hh
    change ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)) C
      (BetaBinomialAtoms.law (N n w) (a n w) (b n w) (ha n w) (hb n w))
    rw [hN]
    exact hw
  exact ⟨hsize',(binary_mle_limit p s C hC hp f m hf hfit').2⟩

/-- Actual free beta shape and (possibly free) size. The sample law is
the size-one beta-binomial; all finite larger-size maximizers are
excluded, not merely assumed near size one. -/
theorem held_alpha_limit {a b : ℝ} (ha : 0<a) (hb : 0<b)
    (s : IIDSample P (BetaBinomialAtoms.law 1 a b ha hb : Measure ℕ))
    (C : Set (ProbabilityMeasure ℕ))
    (hC : ∀ b' (hb' : 0<b'), BetaBinomialAtoms.law 1 a b' ha hb'∈C)
    (N : ℕ→Ω→ℕ) (m : EstimatorSequence Ω ℝ)
    (hmpos : ∀ n w,0<m.estimate n w)
    (hm : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)) C
      (BetaBinomialAtoms.law (N n w) a (m.estimate n w) ha (hmpos n w))}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {w | N n w≠1}) atTop (𝓝 0) ∧
    Consistent P m.estimate b ∧
    TendstoInDistribution (rootNError m.estimate b) atTop
      (fun z : ℝ ↦ (-a/(a/(a+b))^2)*z) (fun _ ↦ P)
      (gaussianReal 0 ((a/(a+b))*(1-a/(a+b))).toNNReal) := by
  let p : I := ⟨a/(a+b),by constructor; positivity; exact (div_le_one (add_pos ha hb)).mpr (by linarith)⟩
  have hp : (p:ℝ)∈Ioo 0 1 := ⟨by change 0<a/(a+b); positivity,
    (div_lt_one (add_pos ha hb)).mpr (by linarith)⟩
  let t : IIDSample P (binomial 1 p) :=
    ⟨s.obs,s.independent,fun i ↦ by rw [← SingularDiscreteDesign.betaBinomial_binary a b ha hb]; exact s.law i⟩
  let q : EstimatorSequence Ω ℝ := ⟨fun n w ↦ a/(a+m.estimate n w),
    fun n ↦ measurable_const.div (measurable_const.add (m.measurable_estimate n))⟩
  have hcover (p' : I) (hp' : (p':ℝ)∈Ioo 0 1) :
      (⟨binomial 1 p',inferInstance⟩ : ProbabilityMeasure ℕ)∈C := by
    obtain ⟨b',hb',he⟩ := covers_alpha ha p' hp'
    have he' : BetaBinomialAtoms.law 1 a b' ha hb'=⟨binomial 1 p',inferInstance⟩ :=
      ProbabilityMeasure.toMeasure_injective he
    rw [← he']; exact hC b' hb'
  obtain ⟨hN,hq⟩ := finite_fit_transfer hp t C hcover N (fun _ _ ↦ a) m.estimate
    (fun _ _ ↦ ha) hmpos q (fun _ _ ↦ rfl) hm
  have H := alpha_shape_limit (a:=a) hp.1 hq
  have he (v : ℝ) (hv : 0<v) : a*(1-a/(a+v))/(a/(a+v))=v := by
    field_simp [ha.ne',show a+v≠0 from (add_pos ha hv).ne']
    ring
  have hE : (fun n w ↦ a*(1-q.estimate n w)/q.estimate n w)=m.estimate := by
    funext n w
    exact he _ (hmpos n w)
  rw [hE,show a*(1-(p:ℝ))/p=b from he b hb] at H
  exact ⟨hN,consistent_of_rootN_limit H,H⟩

theorem held_beta_limit {a b : ℝ} (ha : 0<a) (hb : 0<b)
    (s : IIDSample P (BetaBinomialAtoms.law 1 a b ha hb : Measure ℕ))
    (C : Set (ProbabilityMeasure ℕ))
    (hC : ∀ a' (ha' : 0<a'), BetaBinomialAtoms.law 1 a' b ha' hb∈C)
    (N : ℕ→Ω→ℕ) (m : EstimatorSequence Ω ℝ)
    (hmpos : ∀ n w,0<m.estimate n w)
    (hm : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)) C
      (BetaBinomialAtoms.law (N n w) (m.estimate n w) b (hmpos n w) hb)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {w | N n w≠1}) atTop (𝓝 0) ∧
    Consistent P m.estimate a ∧
    TendstoInDistribution (rootNError m.estimate a) atTop
      (fun z : ℝ ↦ b/(1-a/(a+b))^2*z) (fun _ ↦ P)
      (gaussianReal 0 ((a/(a+b))*(1-a/(a+b))).toNNReal) := by
  let p : I := ⟨a/(a+b),by constructor; positivity; exact (div_le_one (add_pos ha hb)).mpr (by linarith)⟩
  have hp : (p:ℝ)∈Ioo 0 1 := ⟨by change 0<a/(a+b); positivity,
    (div_lt_one (add_pos ha hb)).mpr (by linarith)⟩
  let t : IIDSample P (binomial 1 p) :=
    ⟨s.obs,s.independent,fun i ↦ by rw [← SingularDiscreteDesign.betaBinomial_binary a b ha hb]; exact s.law i⟩
  let q : EstimatorSequence Ω ℝ := ⟨fun n w ↦ m.estimate n w/(m.estimate n w+b),
    fun n ↦ (m.measurable_estimate n).div ((m.measurable_estimate n).add measurable_const)⟩
  have hcover (p' : I) (hp' : (p':ℝ)∈Ioo 0 1) :
      (⟨binomial 1 p',inferInstance⟩ : ProbabilityMeasure ℕ)∈C := by
    obtain ⟨a',ha',he⟩ := covers_beta hb p' hp'
    have he' : BetaBinomialAtoms.law 1 a' b ha' hb=⟨binomial 1 p',inferInstance⟩ :=
      ProbabilityMeasure.toMeasure_injective he
    rw [← he']; exact hC a' ha'
  obtain ⟨hN,hq⟩ := finite_fit_transfer hp t C hcover N m.estimate (fun _ _ ↦ b)
    hmpos (fun _ _ ↦ hb) q (fun _ _ ↦ rfl) hm
  have H := beta_shape_limit (b:=b) hp.2 hq
  have he (v : ℝ) (hv : 0<v) : b*(v/(v+b))/(1-v/(v+b))=v := by
    have h : 1-v/(v+b)=b/(v+b) := by field_simp; ring
    rw [h]
    field_simp [hb.ne',show v+b≠0 from (add_pos hv hb).ne']
  have hE : (fun n w ↦ b*q.estimate n w/(1-q.estimate n w))=m.estimate := by
    funext n w
    exact he _ (hmpos n w)
  rw [hE,show b*(p:ℝ)/(1-p)=a from he a ha] at H
  exact ⟨hN,consistent_of_rootN_limit H,H⟩

#print axioms held_alpha_limit
#print axioms held_beta_limit
#print axioms finite_fit_transfer
#print axioms shape_inverse
#print axioms alpha_shape_limit
#print axioms beta_shape_limit
#print axioms binary_mle_limit
#print axioms alpha_size_exact
#print axioms beta_size_exact

end Asymptotics.Disc2BBinomBinary
end
