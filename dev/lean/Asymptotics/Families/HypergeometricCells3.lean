module

public import Asymptotics.Families.HypergeometricCells2
public import Asymptotics.Families.BinomialAllFreeCells
public import Asymptotics.Lattice.TwoPoint
public import Asymptotics.Lattice.JointPair3
import all Asymptotics.Lattice.JointPair3
import all UnivariateML.Family.Hypergeometric
import all UnivariateML.Family.Discrete4Hyper
import all UnivariateML.Family.Base7bHyper
import all Asymptotics.Lattice.Cells

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped unitInterval NNReal
open UnivariateML.Hypergeometric

namespace Asymptotics.HypergeometricCells

/-- Sampling without replacement strictly reduces the first cross-ratio
relative to a binomial with the same full support. -/
theorem cross_ratio_lt {K N d : ℕ} (hd : 2≤d) (hK : d≤K) (hN : K+d≤N) :
    2*(d:ℝ)*mass K N d 0*mass K N d 2 <
      ((d:ℝ)-1)*(mass K N d 1)^2 := by
  let A := (K:ℝ)
  let B := ((N-K-d:ℕ):ℝ)
  let D := (d:ℝ)
  let P := mass K N d
  have hA : 0<A := by dsimp [A]; exact_mod_cast (show 0<K by omega)
  have hD : 1<D := by dsimp [D]; exact_mod_cast (show 1<d by omega)
  have hB : 0≤B := by positivity
  have h0 : 0<P 0 := (mass_pos_iff _ _ _ _).2 (by unfold Compatible; omega)
  have h1 : 0<P 1 := (mass_pos_iff _ _ _ _).2 (by unfold Compatible; omega)
  have h2 : 0<P 2 := (mass_pos_iff _ _ _ _).2 (by unfold Compatible; omega)
  have hch (j : ℕ) (hj : 0<j) (hjd : j≤d) :
      (j:ℝ)*((N-K).choose j:ℝ) =
        ((N-K).choose (j-1):ℝ)*((N-K:ℕ):ℝ)-( ((N-K).choose (j-1):ℝ)*((j:ℝ)-1)) := by
    have he := congrArg (fun n : ℕ ↦ (n:ℝ)) (Nat.choose_succ_right_eq (N-K) (j-1))
    rw [show j-1+1=j by omega] at he
    push_cast [Nat.cast_sub (show j-1≤N-K by omega),Nat.cast_sub (show 1≤j by omega)] at he
    linarith
  have hc1 := hch d (by omega) le_rfl
  have hc2 := hch (d-1) (by omega) (by omega)
  have hcK : 2*(K.choose 2:ℝ)=A*(A-1) := by
    have he := congrArg (fun n : ℕ ↦ (n:ℝ)) (Nat.choose_succ_right_eq K 1)
    norm_num [Nat.cast_sub (show 1≤K by omega),A] at he ⊢
    linarith
  have hden : 0<(N.choose d:ℝ) := Nat.cast_pos.mpr (Nat.choose_pos (by omega))
  have hB' : B=((N-K:ℕ):ℝ)-D := by dsimp [B,D]; rw [Nat.cast_sub (show d≤N-K by omega)]
  have hr1 : (B+1)*P 1=A*D*P 0 := by
    dsimp [P]
    rw [mass_choose_all (by omega) (by omega) (by omega : 1≤d),
      mass_choose_all (by omega) (by omega) (by omega : 0≤d)]
    simp only [Nat.choose_one_right,Nat.choose_zero_right,Nat.cast_one,one_mul,Nat.sub_zero]
    rw [hB']
    dsimp [A,D]
    field_simp
    linear_combination -(K:ℝ)*hc1
  have hr2 : 2*(B+2)*P 2=(A-1)*(D-1)*P 1 := by
    dsimp [P]
    rw [mass_choose_all (by omega) (by omega) hd,
      mass_choose_all (by omega) (by omega) (by omega : 1≤d)]
    simp only [Nat.choose_one_right]
    rw [hB']
    dsimp [A,D]
    rw [show d-2=d-1-1 by omega]
    field_simp
    push_cast [Nat.cast_sub (show 1≤d by omega)] at hc2
    dsimp [A] at hcK
    linear_combination -(K:ℝ)*((K:ℝ)-1)*hc2 + ((N-K).choose (d-1-1):ℝ)*(((N-K:ℕ):ℝ)-(d:ℝ)+2)*hcK
  have hh : 2*D*P 0*P 2*(A*(B+2))=(D-1)*(P 1)^2*((A-1)*(B+1)) := by
    linear_combination (B+1)*P 1*hr2 - 2*(B+2)*P 2*hr1
  have hlt : (A-1)*(B+1)<A*(B+2) := by nlinarith
  have hmul := mul_lt_mul_of_pos_left hlt (mul_pos (sub_pos.mpr hD) (sq_pos_of_pos h1))
  change 2*D*P 0*P 2 < (D-1)*(P 1)^2
  exact lt_of_mul_lt_mul_right (hh.trans_lt hmul) (by positivity)

/-- Nondegenerate finite urns other than unshifted binary laws cannot
be any binomial or Poisson face as a law. Binary rational aliases are
deliberately outside this assertion. -/
theorem not_binomial {N : ℕ} (K d : Fin (N+1))
    (hnd : K.val+d.val-N<min K.val d.val)
    (m : ℕ) (hsize : 0<K.val+d.val-N ∨ 2≤min K.val d.val ∨ 2≤m) (p : I) :
    (law N K d : Measure ℕ) ≠ binomial m p := by
  intro he
  let a := K.val+d.val-N
  let b := min K.val d.val
  have ha : Compatible K.val N d.val a := by
    unfold Compatible
    dsimp [a,b] at *
    omega
  have hb : Compatible K.val N d.val b := by
    unfold Compatible
    dsimp [b]
    have := K.isLt
    have := d.isLt
    omega
  have hpos (x : ℕ) (hx : Compatible K.val N d.val x) :
      0<(binomial m p).real {x} := by
    rw [← he,law_mass]
    exact (mass_pos_iff _ _ _ _).2 hx
  have hpa := hpos a ha
  have hpb := hpos b hb
  have hp : (p:ℝ)∈Ioo 0 1 := by
    constructor
    · by_contra! h
      have hzero : (p:ℝ)=0 := le_antisymm h p.2.1
      rw [binomial_real_singleton,hzero,zero_pow (show b≠0 by dsimp [a,b] at *; omega)] at hpb
      simp at hpb
    · by_contra! h
      have hone : (p:ℝ)=1 := le_antisymm p.2.2 h
      have hm : b≤m := by
        by_contra! hh
        rw [binomial_real_singleton,Nat.choose_eq_zero_of_lt hh] at hpb
        simp at hpb
      rw [binomial_real_singleton,hone,sub_self,zero_pow (show m-a≠0 by omega)] at hpa
      simp at hpa
  have hB (x : ℕ) (hx : x≤m) : 0<(binomial m p).real {x} := by
    rw [binomial_real_singleton]
    exact mul_pos (mul_pos (by exact_mod_cast Nat.choose_pos hx) (pow_pos hp.1 _))
      (pow_pos (sub_pos.mpr hp.2) _)
  have hcompat0 : Compatible K.val N d.val 0 := by
    apply (mass_pos_iff _ _ _ _).mp
    rw [← law_mass N K d 0,he]
    exact hB 0 (Nat.zero_le _)
  have hN : K.val+d.val≤N := by have := hcompat0.2.2.2.2; omega
  have hm : m=b := by
    have hmb : m≤b := by
      have h := hB m le_rfl
      rw [← he,law_mass] at h
      have hc := (mass_pos_iff _ _ _ _).mp h
      exact le_min hc.2.2.1 hc.2.2.2.1
    have hbm : b≤m := by
      by_contra! hh
      rw [binomial_real_singleton,Nat.choose_eq_zero_of_lt hh] at hpb
      simp at hpb
    exact le_antisymm hmb hbm
  have h2 : 2≤b := by dsimp [b]; omega
  have hcross : 2*(b:ℝ)*mass K.val N d.val 0*mass K.val N d.val 2 <
      ((b:ℝ)-1)*(mass K.val N d.val 1)^2 := by
    by_cases h : d.val≤K.val
    · have eb : b=d.val := min_eq_right h
      rw [eb]
      exact cross_ratio_lt (by omega) h hN
    · have eb : b=K.val := min_eq_left (by omega)
      rw [eb]
      have hh := cross_ratio_lt (K:=d.val) (N:=N) (d:=K.val) (by omega) (by omega) (by omega)
      simpa only [← mass_swap d.val N K.val] using hh
  have hrel := Asymptotics.BinomialCells.binomial_mass_relation m (by omega) p
  rw [← he,law_mass,law_mass,law_mass,hm] at hrel
  linarith

 theorem not_poisson {N : ℕ} (K d : Fin (N+1))
    (hnd : K.val+d.val-N<min K.val d.val ∧ (0<K.val+d.val-N ∨ 2≤min K.val d.val)) (r : ℝ≥0) :
    (law N K d : Measure ℕ) ≠ poissonMeasure r := by
  intro he
  have hb : Compatible K.val N d.val (min K.val d.val) := by
    unfold Compatible
    have := K.isLt
    have := d.isLt
    omega
  have hpos : 0<(poissonMeasure r).real {min K.val d.val} := by
    rw [← he,law_mass]
    exact (mass_pos_iff _ _ _ _).2 hb
  have hr : 0<(r:ℝ) := by
    by_contra! h
    have hz : (r:ℝ)=0 := le_antisymm h r.2
    rw [poissonMeasure_real_singleton,hz,zero_pow (show min K.val d.val≠0 by omega)] at hpos
    simp at hpos
  have h : 0<(poissonMeasure r).real {d.val+1} := by
    rw [poissonMeasure_real_singleton]
    positivity
  rw [← he,law_mass] at h
  have hc := (mass_pos_iff _ _ _ _).mp h
  exact (Nat.not_succ_le_self _) hc.2.2.2.1

open UnivariateML.Discrete4Hyper UnivariateML.Base7bHyper

/-- A nondegenerate finite urn other than an unshifted binary law is uniformly separated
from all sufficiently large populations. -/
theorem growing_population_gap {N : ℕ} (K d : Fin (N+1))
    (hnd : K.val+d.val-N<min K.val d.val ∧ (0<K.val+d.val-N ∨ 2≤min K.val d.val))
    (F : Finset ℕ) (hF : (law N K d : Measure ℕ).real F = 1)
    (hp : ∀ x ∈ F, Compatible K.val N d.val x) :
    ∃ B : ℕ, ∃ δ > (0:ℝ), ∀ M ≥ B, ∀ k l : Fin (M+1),
      ∃ x ∈ F, δ ≤ |mass k.val M l.val x-mass K.val N d.val x| := by
  classical
  by_contra! h
  have hex (j : ℕ) : ∃ M ≥ j, ∃ k l : Fin (M+1),
      ∀ x ∈ F, |mass k.val M l.val x-mass K.val N d.val x| < 1/((j:ℝ)+1) :=
    h j _ (by positivity)
  choose M hM k l hclose using hex
  let A (j : ℕ) := (k j).val
  let D (j : ℕ) := (l j).val
  have hMt : Tendsto M atTop atTop := tendsto_atTop_mono hM tendsto_id
  have ht (x : ℕ) (hx : x ∈ F) :
      Tendsto (fun j ↦ mass (A j) (M j) (D j) x) atTop (𝓝 (mass K.val N d.val x)) := by
    apply Metric.tendsto_atTop.mpr
    intro ε hε
    have hz : Tendsto (fun j : ℕ ↦ (1:ℝ)/((j:ℝ)+1)) atTop (𝓝 0) :=
      tendsto_const_nhds.div_atTop (tendsto_atTop_mono (fun j : ℕ ↦ show (j:ℝ) ≤ (j:ℝ)+1 by linarith) tendsto_natCast_atTop_atTop)
    obtain ⟨b,hb⟩ := eventually_atTop.mp (hz.eventually (Iio_mem_nhds hε))
    refine ⟨b,fun j hj ↦ ?_⟩
    rw [Real.dist_eq]
    exact (hclose j x hx).trans (hb j hj)
  have hc (x : ℕ) (hx : x ∈ F) :
      ∀ᶠ j in atTop, Compatible (A j) (M j) (D j) x :=
    ((ht x hx).eventually (Ioi_mem_nhds ((mass_pos_iff _ _ _ _).mpr (hp x hx)))).mono
      fun j hj ↦ (mass_pos_iff _ _ _ _).mp hj
  have hne : F.Nonempty := by
    by_contra! hn
    rw [hn] at hF
    simp at hF
  obtain ⟨a,ha⟩ := hne
  obtain ⟨b,hb⟩ := eventually_atTop.mp (hc a ha)
  let g (j : ℕ) := j+b
  have hg : Tendsto g atTop atTop := tendsto_atTop_mono (fun j ↦ by dsimp [g]; omega) tendsto_id
  have hlik : Tendsto (fun j ↦ likelihood (A (g j)) (M (g j)) (D (g j)) (fun _ : Fin 1 ↦ a))
      atTop (𝓝 (mass K.val N d.val a)) := by
    simpa [likelihood, Function.comp_def] using (ht a ha).comp hg
  obtain H | H := positive_population_escape (by decide : 0 < (1:ℕ)) (fun _ : Fin 1 ↦ a)
    (A ∘ g) (M ∘ g) (D ∘ g) (fun j _ ↦ hb _ (by dsimp [g]; omega))
    (hMt.comp hg) ((mass_pos_iff _ _ _ _).mpr (hp a ha)) hlik
  · obtain ⟨m,_,p,hp',f,hf,hcases,_,_⟩ := H
    let u : I := ⟨p,hp'⟩
    let q : ProbabilityMeasure ℕ := ⟨binomial m u,inferInstance⟩
    apply not_binomial K d hnd.1 m (by omega) u
    have he : law N K d = q := by
      apply Lattice.finite_support_identifies_law _ _ F hF
      intro x hx
      rw [law_mass]
      change mass K.val N d.val x = (binomial m u).real {x}
      rw [binomial_real_singleton]
      change mass K.val N d.val x = binomialFace m x p
      apply tendsto_nhds_unique ((ht x hx).comp (hg.comp hf))
      rcases hcases with ⟨hl,hr⟩ | ⟨hk,hr⟩
      · have hh := mass_binomial_limit hp' (hMt.comp (hg.comp hf))
          (A:=A ∘ g ∘ f) (Eventually.of_forall fun j ↦ Nat.le_of_lt_succ (k (g (f j))).isLt) hr m x
        apply hh.congr
        intro j
        dsimp at hl ⊢
        rw [hl j]
      · have hh := mass_binomial_limit hp' (hMt.comp (hg.comp hf))
          (A:=D ∘ g ∘ f) (Eventually.of_forall fun j ↦ Nat.le_of_lt_succ (l (g (f j))).isLt) hr m x
        apply hh.congr
        intro j
        dsimp at hk ⊢
        rw [mass_swap (A (g (f j))), hk j]
    exact congrArg (fun z : ProbabilityMeasure ℕ ↦ (z : Measure ℕ)) he
  · obtain ⟨r,hr,f,hf,hA,hD,hrate,_,_,_⟩ := H
    let rr : ℝ≥0 := ⟨r,hr⟩
    let q : ProbabilityMeasure ℕ := ⟨poissonMeasure rr,inferInstance⟩
    apply not_poisson K d hnd rr
    have he : law N K d = q := by
      apply Lattice.finite_support_identifies_law _ _ F hF
      intro x hx
      rw [law_mass]
      change mass K.val N d.val x = (poissonMeasure rr).real {x}
      rw [poissonMeasure_real_singleton]
      apply tendsto_nhds_unique ((ht x hx).comp (hg.comp hf))
      have hh := (mass_joint_limit ((A ∘ g) ∘ f) ((M ∘ g) ∘ f) ((D ∘ g) ∘ f)
          hA hD x ((hg.comp hf).eventually (hc x hx)) hrate)
      have ee : Real.exp (- (rr:ℝ)) * (rr:ℝ)^x / x.factorial = r^x / x.factorial * Real.exp (-r) := by
        change Real.exp (-r) * r^x / x.factorial = _
        ring
      rw [ee]
      exact hh
    exact congrArg (fun z : ProbabilityMeasure ℕ ↦ (z : Measure ℕ)) he

theorem allMargins_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (N : ℕ) (K d : Fin (N+1)) (hnd : K.val+d.val-N<min K.val d.val ∧ (0<K.val+d.val-N ∨ 2≤min K.val d.val))
    (s : IIDSample P (law N K d : Measure ℕ)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ (M : ℕ) (K' d' : Fin (M+1)),
      (∃ x, Compatible K.val N d.val x ∧
        mass K.val N d.val x ≠ mass K'.val M d'.val x) →
      likelihood K'.val M d'.val (fun i : Fin n ↦ s.obs i ω) <
        likelihood K.val N d.val (fun i : Fin n ↦ s.obs i ω) := by
  classical
  let F := (Finset.range (d.val+1)).filter (fun x ↦ Compatible K.val N d.val x)
  let μ := law N K d
  have hp : ∀ a ∈ F, 0 < (μ : Measure ℕ).real {a} := by
    intro a ha
    rw [law_mass]
    exact (mass_pos_iff _ _ _ _).mpr (Finset.mem_filter.mp ha).2
  have hF : (μ : Measure ℕ).real F = 1 := by
    rw [← sum_measureReal_singleton]
    change ∑ a ∈ F, (law N K d : Measure ℕ).real {a} = 1
    simp_rw [law_mass]
    unfold F
    rw [Finset.sum_filter]
    have he : ∀ x ∈ Finset.range (d.val+1),
        (if Compatible K.val N d.val x then mass K.val N d.val x else 0) =
          mass K.val N d.val x := by
      intro x _
      by_cases h : Compatible K.val N d.val x <;> simp [mass,h]
    rw [Finset.sum_congr rfl he]
    exact mass_sum (by omega) (by omega)
  obtain ⟨B,δ,hδ,hB⟩ := growing_population_gap K d hnd F hF
    (fun x hx ↦ (Finset.mem_filter.mp hx).2)
  let C : Set (ProbabilityMeasure ℕ) :=
    {q | ∃ (M : ℕ) (k l : Fin (M+1)), B ≤ M ∧ q = law M k l}
  have hg : ∀ q ∈ C, ∃ x ∈ F, δ ≤ |(q : Measure ℕ).real {x} - (μ : Measure ℕ).real {x}| := by
    rintro q ⟨M,k,l,hM,rfl⟩
    obtain ⟨x,hx,hh⟩ := hB M hM k l
    refine ⟨x,hx,?_⟩
    change δ ≤ |(law M k l : Measure ℕ).real {x} - (law N K d : Measure ℕ).real {x}|
    rw [law_mass,law_mass]
    exact hh
  have htail := Lattice.uniform_finite_support_recovery μ s F hp hF C δ hδ hg
  let G := (Finset.univ : Finset (Σ M : Fin B, Fin (M.val+1) × Fin (M.val+1))).image
    (fun z ↦ law z.1.val z.2.1 z.2.2)
  have hgrid := Lattice.finite_grid_recovery μ s F hp hF G
  filter_upwards [htail,hgrid] with ω ht hg
  filter_upwards [ht,hg] with n ht hg
  intro M k l hne
  have hcmp : Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) (law M k l) <
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) μ := by
    by_cases hM : B ≤ M
    · exact ht _ ⟨M,k,l,hM,rfl⟩
    · apply hg
      · exact Finset.mem_image.mpr ⟨⟨⟨M,by omega⟩,k,l⟩,Finset.mem_univ _,rfl⟩
      · obtain ⟨x,hx,hn⟩ := hne
        refine ⟨x,Finset.mem_filter.mpr ⟨Finset.mem_range.mpr (by have := hx.2.2.2.1; omega),hx⟩,?_⟩
        rw [show μ = law N K d from rfl,law_mass,law_mass]
        exact hn
  unfold Lattice.massLikelihood at hcmp
  change (∏ i : Fin n, (law M k l : Measure ℕ).real {s.obs i ω}) < ∏ i : Fin n, (law N K d : Measure ℕ).real {s.obs i ω} at hcmp
  simp_rw [law_mass] at hcmp
  exact hcmp

/-- Even an unshifted binary truth is separated from the population
escape when the held draw count is at least two. -/
theorem held_draws_population_gap {N : ℕ} (K d : Fin (N+1))
    (hnd : K.val+d.val-N<min K.val d.val) (hd : 2≤d.val)
    (F : Finset ℕ) (hF : (law N K d : Measure ℕ).real F = 1) :
    ∃ B : ℕ, ∃ δ > (0:ℝ), ∀ M ≥ B, ∀ k l : Fin (M+1), l.val=d.val →
      ∃ x ∈ F, δ≤|mass k.val M l.val x-mass K.val N d.val x| := by
  classical
  by_contra! h
  have hex (j : ℕ) : ∃ M≥j, ∃ k l : Fin (M+1), l.val=d.val ∧
      ∀ x∈F, |mass k.val M l.val x-mass K.val N d.val x|<1/((j:ℝ)+1) :=
    h j _ (by positivity)
  choose M hM k l hl hclose using hex
  have hMt : Tendsto M atTop atTop := tendsto_atTop_mono hM tendsto_id
  let A (j : ℕ) := (k j).val
  let q (j : ℕ) := (A j:ℝ)/(M j:ℝ)
  have hq (j : ℕ) : q j∈Icc 0 1 := by
    constructor
    · dsimp [q]; positivity
    · by_cases h : M j=0
      · simp [q,h]
      · dsimp [q]
        apply (div_le_one (Nat.cast_pos.mpr (Nat.pos_of_ne_zero h))).2
        exact_mod_cast Nat.le_of_lt_succ (k j).isLt
  obtain ⟨p,hp,f,hf,hqf⟩ := isCompact_Icc.tendsto_subseq hq
  let u : I := ⟨p,hp⟩
  have ht (x : ℕ) (hx : x∈F) :
      Tendsto (fun j ↦ mass (A j) (M j) d.val x) atTop (𝓝 (mass K.val N d.val x)) := by
    apply Metric.tendsto_atTop.mpr
    intro ε hε
    have hz : Tendsto (fun j : ℕ ↦ (1:ℝ)/((j:ℝ)+1)) atTop (𝓝 0) :=
      tendsto_const_nhds.div_atTop (tendsto_atTop_mono (fun j : ℕ ↦ show (j:ℝ)≤(j:ℝ)+1 by linarith) tendsto_natCast_atTop_atTop)
    obtain ⟨b,hb⟩ := eventually_atTop.mp (hz.eventually (Iio_mem_nhds hε))
    refine ⟨b,fun j hj ↦ ?_⟩
    rw [Real.dist_eq]
    have hh := hclose j x hx
    rw [hl j] at hh
    exact hh.trans (hb j hj)
  let ν : ProbabilityMeasure ℕ := ⟨binomial d.val u,inferInstance⟩
  apply not_binomial K d hnd d.val (Or.inr (Or.inr hd)) u
  have he : law N K d=ν := by
    apply Lattice.finite_support_identifies_law _ _ F hF
    intro x hx
    rw [law_mass]
    change mass K.val N d.val x=(binomial d.val u).real {x}
    rw [binomial_real_singleton]
    change mass K.val N d.val x=binomialFace d.val x p
    exact tendsto_nhds_unique ((ht x hx).comp hf.tendsto_atTop)
      (mass_binomial_limit hp (hMt.comp hf.tendsto_atTop)
        (A:=A ∘ f) (Eventually.of_forall (fun j ↦ Nat.le_of_lt_succ (k (f j)).isLt)) hqf d.val x)
  exact congrArg (fun z : ProbabilityMeasure ℕ ↦ (z:Measure ℕ)) he

theorem heldDraws_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (N : ℕ) (K d : Fin (N+1)) (hnd : K.val+d.val-N<min K.val d.val) (hd : 2≤d.val)
    (s : IIDSample P (law N K d : Measure ℕ)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ (M : ℕ) (K' d' : Fin (M+1)),
      d'.val=d.val →
      (∃ x, Compatible K.val N d.val x ∧
        mass K.val N d.val x ≠ mass K'.val M d'.val x) →
      likelihood K'.val M d'.val (fun i : Fin n ↦ s.obs i ω) <
        likelihood K.val N d.val (fun i : Fin n ↦ s.obs i ω) := by
  classical
  let F := (Finset.range (d.val+1)).filter (fun x ↦ Compatible K.val N d.val x)
  let μ := law N K d
  have hp : ∀ a ∈ F, 0 < (μ : Measure ℕ).real {a} := by
    intro a ha
    rw [law_mass]
    exact (mass_pos_iff _ _ _ _).mpr (Finset.mem_filter.mp ha).2
  have hF : (μ : Measure ℕ).real F = 1 := by
    rw [← sum_measureReal_singleton]
    change ∑ a ∈ F, (law N K d : Measure ℕ).real {a} = 1
    simp_rw [law_mass]
    unfold F
    rw [Finset.sum_filter]
    have he : ∀ x ∈ Finset.range (d.val+1),
        (if Compatible K.val N d.val x then mass K.val N d.val x else 0) =
          mass K.val N d.val x := by
      intro x _
      by_cases h : Compatible K.val N d.val x <;> simp [mass,h]
    rw [Finset.sum_congr rfl he]
    exact mass_sum (by omega) (by omega)
  obtain ⟨B,δ,hδ,hB⟩ := held_draws_population_gap K d hnd hd F hF
  let C : Set (ProbabilityMeasure ℕ) :=
    {q | ∃ (M : ℕ) (k l : Fin (M+1)), B ≤ M ∧ l.val=d.val ∧ q = law M k l}
  have hg : ∀ q ∈ C, ∃ x ∈ F, δ ≤ |(q : Measure ℕ).real {x} - (μ : Measure ℕ).real {x}| := by
    rintro q ⟨M,k,l,hM,he,rfl⟩
    obtain ⟨x,hx,hh⟩ := hB M hM k l he
    refine ⟨x,hx,?_⟩
    change δ ≤ |(law M k l : Measure ℕ).real {x} - (law N K d : Measure ℕ).real {x}|
    rw [law_mass,law_mass]
    exact hh
  have htail := Lattice.uniform_finite_support_recovery μ s F hp hF C δ hδ hg
  let G := (Finset.univ : Finset (Σ M : Fin B, Fin (M.val+1) × Fin (M.val+1))).image
    (fun z ↦ law z.1.val z.2.1 z.2.2)
  have hgrid := Lattice.finite_grid_recovery μ s F hp hF G
  filter_upwards [htail,hgrid] with ω ht hg
  filter_upwards [ht,hg] with n ht hg
  intro M k l he hne
  have hcmp : Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) (law M k l) <
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) μ := by
    by_cases hM : B ≤ M
    · exact ht _ ⟨M,k,l,hM,he,rfl⟩
    · apply hg
      · exact Finset.mem_image.mpr ⟨⟨⟨M,by omega⟩,k,l⟩,Finset.mem_univ _,rfl⟩
      · obtain ⟨x,hx,hn⟩ := hne
        refine ⟨x,Finset.mem_filter.mpr ⟨Finset.mem_range.mpr (by have := hx.2.2.2.1; omega),hx⟩,?_⟩
        rw [show μ = law N K d from rfl,law_mass,law_mass]
        exact hn
  unfold Lattice.massLikelihood at hcmp
  change (∏ i : Fin n, (law M k l : Measure ℕ).real {s.obs i ω}) < ∏ i : Fin n, (law N K d : Measure ℕ).real {s.obs i ω} at hcmp
  simp_rw [law_mass] at hcmp
  exact hcmp

theorem law_swap (N : ℕ) (K d : Fin (N+1)) : law N K d=law N d K := by
  apply ProbabilityMeasure.toMeasure_injective
  apply Measure.ext_of_measureReal_singleton
  intro x
  rw [law_mass,law_mass,mass_swap]

/-- The held marked-count result is the exact swap of the held-draw
result; in particular both cover binary truths when the held count
is at least two. -/
theorem heldMarked_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (N : ℕ) (K d : Fin (N+1)) (hnd : K.val+d.val-N<min K.val d.val) (hK : 2≤K.val)
    (s : IIDSample P (law N K d : Measure ℕ)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ (M : ℕ) (K' d' : Fin (M+1)),
      K'.val=K.val →
      (∃ x, Compatible K.val N d.val x ∧ mass K.val N d.val x≠mass K'.val M d'.val x) →
      likelihood K'.val M d'.val (fun i : Fin n ↦ s.obs i ω) <
        likelihood K.val N d.val (fun i : Fin n ↦ s.obs i ω) := by
  let t : IIDSample P (law N d K : Measure ℕ) :=
    ⟨s.obs,s.independent,fun i ↦ by rw [← law_swap N K d]; exact s.law i⟩
  have H := heldDraws_recovery N d K (by simpa [add_comm,min_comm] using hnd) hK t
  filter_upwards [H] with ω hw
  filter_upwards [hw] with n hn
  intro M k l he hne
  have hne' : ∃ x, Compatible d.val N K.val x ∧ mass d.val N K.val x≠mass l.val M k.val x := by
    obtain ⟨x,hx,hh⟩ := hne
    refine ⟨x,?_,?_⟩
    · unfold Compatible at *
      omega
    · rw [← mass_swap K.val N d.val,← mass_swap k.val M l.val]
      exact hh
  have h := hn M l k he hne'
  unfold likelihood at h ⊢
  simp only [t] at h
  simpa only [mass_swap d.val N K.val,mass_swap l.val M k.val] using h

noncomputable def oneDrawProb (N : ℕ) (K : Fin (N+1)) : I :=
  ⟨(K.val:ℝ)/N,div_nonneg (by positivity) (by positivity),by
    by_cases h : N=0
    · simp [h]
    · exact (div_le_one (Nat.cast_pos.mpr (Nat.pos_of_ne_zero h))).2
        (by exact_mod_cast Nat.le_of_lt_succ K.isLt)⟩

/-- The actual one-draw law is an unshifted binary law. -/
theorem oneDraw_law {N : ℕ} (hN : 0<N) (K : Fin (N+1)) :
    law N K ⟨1,by omega⟩=Lattice.pairLaw 0 1 (oneDrawProb N K) := by
  classical
  let p := oneDrawProb N K
  let d : Fin (N+1) := ⟨1,by omega⟩
  let F : Finset ℕ := {0,1}
  have hF : (Lattice.pairLaw 0 1 p : Measure ℕ).real F=1 := by
    rw [← sum_measureReal_singleton]
    change ∑ k∈F, (Lattice.pairLaw 0 1 p : Measure ℕ).real {k}=1
    rw [show F={0,1} from rfl,Finset.sum_insert (by simp),Finset.sum_singleton,
      Lattice.pairLaw_mass_a 0 1 (by decide),Lattice.pairLaw_mass_b 0 1 (by decide)]
    ring
  symm
  apply Lattice.finite_support_identifies_law _ _ F hF
  intro x hx
  have hKN : K.val≤N := Nat.le_of_lt_succ K.isLt
  have hNR : (N:ℝ)≠0 := Nat.cast_ne_zero.mpr hN.ne'
  rcases (show x=0∨x=1 from by simpa [F] using hx) with rfl|rfl
  · rw [Lattice.pairLaw_mass_a 0 1 (by decide),law_mass]
    change 1-(K.val:ℝ)/N=mass K.val N 1 0
    rw [mass_choose_all hKN (by omega) (by omega)]
    simp only [Nat.choose_zero_right,Nat.choose_one_right,Nat.sub_zero,Nat.cast_one,one_mul,
      Nat.cast_sub hKN]
    field_simp
  · rw [Lattice.pairLaw_mass_b 0 1 (by decide),law_mass]
    change (K.val:ℝ)/N=mass K.val N 1 1
    rw [mass_choose_all hKN (by omega) (by omega)]
    simp

/-- All binary samples have an attained saturated law in the integer
urn model: the sample size is a possible population, and the number
of ones is a possible marked count. This works even with one margin
held at one. Thus exact recovery of a fixed nontrivial rational p is
not the correct conclusion in that regime. -/
theorem binary_sample_fit {n : ℕ} (hn : 0<n) (x : Fin n→ℕ)
    (hx : ∀ i, x i=0∨x i=1) :
    ∃ p : I, (n:ℝ)*(p:ℝ)=(∑ i : Fin n, x i : ℕ) ∧
      ∃ K : Fin (n+1), law n K ⟨1,by omega⟩=Lattice.pairLaw 0 1 p ∧
        law n ⟨1,by omega⟩ K=Lattice.pairLaw 0 1 p ∧
        ∀ M (a b : Fin (M+1)), likelihood a.val M b.val x≤likelihood K.val n 1 x ∧
          (likelihood a.val M b.val x=likelihood K.val n 1 x ↔ law M a b=Lattice.pairLaw 0 1 p) := by
  obtain ⟨p,hp,hsat⟩ := Lattice.pair_saturated_mle hn 0 1 (by decide) x hx
  let k : ℕ := ∑ i : Fin n, x i
  have hp' : (n:ℝ)*(p:ℝ)=(k:ℝ) := by
    rw [hp]
    congr 1
    apply Finset.sum_congr rfl
    intro i _
    rcases hx i with h|h <;> simp [h]
  have hk : k≤n := by
    calc
      _ ≤ ∑ _ : Fin n, (1:ℕ) := Finset.sum_le_sum fun i _ ↦ by rcases hx i with h|h <;> omega
      _ = n := by simp
  let K : Fin (n+1) := ⟨k,by omega⟩
  have hprob : oneDrawProb n K=p := by
    apply Subtype.ext
    change (k:ℝ)/n=(p:ℝ)
    apply (div_eq_iff (Nat.cast_ne_zero.mpr hn.ne')).2
    linarith [hp']
  have he := oneDraw_law hn K
  rw [hprob] at he
  refine ⟨p,hp',K,he,(law_swap n ⟨1,by omega⟩ K).trans he,?_⟩
  intro M a b
  have hh := hsat (law M a b)
  rw [← he] at hh
  have heq (M : ℕ) (a b : Fin (M+1)) :
      Lattice.massLikelihood x (law M a b)=likelihood a.val M b.val x := by
    unfold Lattice.massLikelihood likelihood
    simp_rw [law_mass]
  rw [heq,heq] at hh
  rw [← he]
  exact hh

theorem pair_binary_law_eq (p : I) :
    (Lattice.pairLaw (0:ℕ) 1 p : Measure ℕ)=binomial 1 p := by
  let F : Finset ℕ := {0,1}
  let μ := Lattice.pairLaw (0:ℕ) 1 p
  let q : ProbabilityMeasure ℕ := ⟨binomial 1 p,inferInstance⟩
  have hF : (μ:Measure ℕ).real F=1 := by
    rw [← sum_measureReal_singleton]
    change ∑ k∈F,(Lattice.pairLaw 0 1 p:Measure ℕ).real {k}=1
    rw [show F={0,1} from rfl,Finset.sum_insert (by simp),Finset.sum_singleton,
      Lattice.pairLaw_mass_a 0 1 (by decide),Lattice.pairLaw_mass_b 0 1 (by decide)]
    ring
  have he : μ=q := by
    apply Lattice.finite_support_identifies_law _ _ F hF
    intro x hx
    rcases (show x=0∨x=1 from by simpa [F] using hx) with rfl|rfl
    · change (Lattice.pairLaw 0 1 p:Measure ℕ).real {0}=(binomial 1 p).real {0}
      rw [Lattice.pairLaw_mass_a 0 1 (by decide),binomial_real_zero,pow_one]
    · change (Lattice.pairLaw 0 1 p:Measure ℕ).real {1}=(binomial 1 p).real {1}
      rw [Lattice.pairLaw_mass_b 0 1 (by decide),binomial_real_self,pow_one]
  exact congrArg (fun z : ProbabilityMeasure ℕ ↦ (z:Measure ℕ)) he

/-- The correct binary asymptotics concern the saturated empirical
Bernoulli law, not exact recovery of a fixed rational probability. -/
theorem binary_sample_clt {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (p : I) (s : IIDSample P (Lattice.pairLaw (0:ℕ) 1 p : Measure ℕ)) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ (Real.sqrt (n:ℝ))⁻¹*
      ((∑ i∈Finset.range n,(s.obs i ω:ℝ))-(n:ℝ)*(p:ℝ))) atTop id (fun _ ↦ P)
      (gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal) := by
  let t : IIDSample P (binomial 1 p) :=
    ⟨s.obs,s.independent,fun i ↦ by rw [← pair_binary_law_eq p]; exact s.law i⟩
  let X (i : ℕ) (ω : Ω) := (t.obs i ω:ℝ)
  obtain ⟨hL,h1,h2⟩ := Lattice.bit_moments p
  have hx : MemLp (X 0) 2 P := (t.law 0).memLp_comp hL
  have hm : (∫ ω, X 0 ω ∂P)=(p:ℝ) :=
    ((t.law 0).integral_comp Measurable.of_discrete.aestronglyMeasurable).trans h1
  have hv : Var[X 0;P]=(p:ℝ)*(1-p) := by
    rw [variance_eq_sub hx,hm]
    change (∫ ω, ((fun k : ℕ ↦ (k:ℝ)^2) ∘ t.obs 0) ω ∂P)-(p:ℝ)^2=_
    rw [(t.law 0).integral_comp Measurable.of_discrete.aestronglyMeasurable,h2]
    ring
  have hy : HasLaw id (gaussianReal 0 Var[X 0;P].toNNReal)
      (gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal) := by
    rw [hv]
    exact ⟨aemeasurable_id,Measure.map_id⟩
  have h := tendstoInDistribution_inv_sqrt_mul_sum_sub (X:=X) hy hx
    (t.independent.comp (fun _ k ↦ (k:ℝ)) (fun _ ↦ Measurable.of_discrete))
    (fun i ↦ (t.identDistrib i 0).comp (show Measurable (fun k : ℕ ↦ (k:ℝ)) from Measurable.of_discrete))
  rw [hm] at h
  exact h

private noncomputable def supportCells (N : ℕ) (K d : Fin (N+1)) : Finset ℕ := by
  classical
  exact (Finset.range (d.val+1)).filter (fun x ↦ Compatible K.val N d.val x)

private theorem supportCells_pos (N : ℕ) (K d : Fin (N+1)) :
    ∀ a∈supportCells N K d,0<(law N K d:Measure ℕ).real {a} := by
  classical
  intro a ha
  rw [law_mass]
  unfold supportCells at ha
  exact (mass_pos_iff _ _ _ _).mpr (Finset.mem_filter.mp ha).2

private theorem supportCells_sum (N : ℕ) (K d : Fin (N+1)) :
    (law N K d:Measure ℕ).real (supportCells N K d)=1 := by
  classical
  rw [← sum_measureReal_singleton]
  simp_rw [law_mass]
  unfold supportCells
  rw [Finset.sum_filter]
  have he : ∀ x∈Finset.range (d.val+1),
      (if Compatible K.val N d.val x then mass K.val N d.val x else 0)=mass K.val N d.val x := by
    intro x _
    by_cases h : Compatible K.val N d.val x <;> simp [mass,h]
  rw [Finset.sum_congr rfl he]
  exact mass_sum (by omega) (by omega)

private theorem closure_recovery_from_gap {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (N : ℕ) (K d : Fin (N+1)) (s : IIDSample P (law N K d:Measure ℕ))
    (allowed : ∀ M : ℕ, Fin (M+1)→Fin (M+1)→Prop)
    (hgap : ∃ B : ℕ, ∃ δ>0, ∀ M≥B, ∀ k l : Fin (M+1), allowed M k l →
      ∃ x∈supportCells N K d, δ≤|mass k.val M l.val x-mass K.val N d.val x|) :
    let C := {q : ProbabilityMeasure ℕ | ∃ M k l, allowed M k l ∧ q=law M k l}
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q∈closure C, q≠law N K d →
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) q <
        Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) (law N K d) := by
  classical
  intro C
  let μ := law N K d
  let F := supportCells N K d
  have hp := supportCells_pos N K d
  have hF := supportCells_sum N K d
  obtain ⟨B,δ,hδ,hgap⟩ := hgap
  let T : Set (ProbabilityMeasure ℕ) := {q | ∃ M≥B, ∃ k l, allowed M k l ∧ q=law M k l}
  let D : Set (ProbabilityMeasure ℕ) := {q | ∃ x∈F, δ≤|(q:Measure ℕ).real {x}-(μ:Measure ℕ).real {x}|}
  have hcont (k : ℕ) : Continuous (fun q : ProbabilityMeasure ℕ ↦ (q:Measure ℕ).real {k}) := by
    apply continuous_iff_continuousAt.mpr
    intro q
    exact NNReal.continuous_coe.continuousAt.tendsto.comp
      (ProbabilityMeasure.tendsto_measure_of_isClopen_of_tendsto (μ:=q) tendsto_id
        (⟨isClosed_singleton,isOpen_discrete _⟩ : IsClopen ({k}:Set ℕ)))
  have hD : IsClosed D := by
    have he : D=⋃ k∈F, {q : ProbabilityMeasure ℕ | δ≤|(q:Measure ℕ).real {k}-(μ:Measure ℕ).real {k}|} := by
      ext q
      simp [D]
    rw [he]
    exact F.finite_toSet.isClosed_biUnion (fun k _ ↦ isClosed_le continuous_const ((hcont k).sub continuous_const).abs)
  have hsub : T⊆D := by
    rintro q ⟨M,hM,k,l,ha,rfl⟩
    obtain ⟨x,hx,hh⟩ := hgap M hM k l ha
    refine ⟨x,hx,?_⟩
    change δ≤|(law M k l:Measure ℕ).real {x}-(law N K d:Measure ℕ).real {x}|
    rw [law_mass,law_mass]
    exact hh
  have ht := Lattice.uniform_finite_support_recovery μ s F hp hF (closure T) δ hδ (closure_minimal hsub hD)
  let G := (Finset.univ : Finset (Σ M : Fin B, Fin (M.val+1) × Fin (M.val+1))).image
    (fun z ↦ law z.1.val z.2.1 z.2.2)
  have hg := Lattice.finite_grid_recovery μ s F hp hF G
  have hC : C⊆(G:Set (ProbabilityMeasure ℕ))∪T := by
    rintro q ⟨M,k,l,ha,rfl⟩
    by_cases h : B≤M
    · exact Or.inr ⟨M,h,k,l,ha,rfl⟩
    · exact Or.inl (Finset.mem_image.mpr ⟨⟨⟨M,by omega⟩,k,l⟩,Finset.mem_univ _,rfl⟩)
  have hCl : closure C⊆(G:Set (ProbabilityMeasure ℕ))∪closure T := by
    have h := closure_mono hC
    rw [closure_union,G.finite_toSet.isClosed.closure_eq] at h
    exact h
  filter_upwards [ht,hg] with ω ht hg
  filter_upwards [ht,hg] with n ht hg
  intro q hq hne
  rcases hCl hq with h|h
  · apply hg q h
    by_contra! hEq
    exact hne (Lattice.finite_support_identifies_law μ q F hF (fun k hk ↦ hEq k hk)).symm
  · exact ht q h

/-- The finite urn law also wins against the whole weak closure of the
unbounded all-free population model, except for exact law aliases. -/
theorem allMargins_closure_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (N : ℕ) (K d : Fin (N+1))
    (hnd : K.val+d.val-N<min K.val d.val ∧ (0<K.val+d.val-N ∨ 2≤min K.val d.val))
    (s : IIDSample P (law N K d:Measure ℕ)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q∈closure {q : ProbabilityMeasure ℕ | ∃ M k l, q=law M k l},
      q≠law N K d → Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) q <
        Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) (law N K d) := by
  have H := closure_recovery_from_gap N K d s (fun _ _ _ ↦ True) (by
    obtain ⟨B,δ,hδ,h⟩ := growing_population_gap K d hnd (supportCells N K d)
      (supportCells_sum N K d) (fun x hx ↦ by
        classical
        unfold supportCells at hx
        exact (Finset.mem_filter.mp hx).2)
    exact ⟨B,δ,hδ,fun M hM k l _ ↦ h M hM k l⟩)
  simpa using H

/-- Closure recovery with a held draw count at least two. -/
theorem heldDraws_closure_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (N : ℕ) (K d : Fin (N+1)) (hnd : K.val+d.val-N<min K.val d.val) (hd : 2≤d.val)
    (s : IIDSample P (law N K d:Measure ℕ)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q∈closure {q : ProbabilityMeasure ℕ |
      ∃ (M : ℕ) (k l : Fin (M+1)), l.val=d.val ∧ q=law M k l},
      q≠law N K d → Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) q <
        Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) (law N K d) :=
  closure_recovery_from_gap N K d s (fun _ _ l ↦ l.val=d.val)
    (held_draws_population_gap K d hnd hd _ (supportCells_sum N K d))

theorem heldMarked_closure_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (N : ℕ) (K d : Fin (N+1)) (hnd : K.val+d.val-N<min K.val d.val) (hK : 2≤K.val)
    (s : IIDSample P (law N K d:Measure ℕ)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q∈closure {q : ProbabilityMeasure ℕ |
      ∃ (M : ℕ) (k l : Fin (M+1)), k.val=K.val ∧ q=law M k l},
      q≠law N K d → Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) q <
        Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) (law N K d) := by
  let t : IIDSample P (law N d K:Measure ℕ) :=
    ⟨s.obs,s.independent,fun i ↦ by rw [← law_swap N K d]; exact s.law i⟩
  have H := heldDraws_closure_recovery N d K (by simpa [add_comm,min_comm] using hnd) hK t
  have he : {q : ProbabilityMeasure ℕ | ∃ (M : ℕ) (k l : Fin (M+1)), k.val=K.val ∧ q=law M k l} =
      {q : ProbabilityMeasure ℕ | ∃ (M : ℕ) (k l : Fin (M+1)), l.val=K.val ∧ q=law M k l} := by
    ext q
    constructor
    · rintro ⟨M,k,l,h,rfl⟩
      exact ⟨M,l,k,h,law_swap M k l⟩
    · rintro ⟨M,k,l,h,rfl⟩
      exact ⟨M,l,k,h,law_swap M k l⟩
  rw [he]
  filter_upwards [H] with ω hw
  filter_upwards [hw] with n hn
  intro q hq hne
  rw [law_swap N K d] at hne
  let x : Fin n→ℕ := fun i ↦ s.obs i ω
  have hh : Lattice.massLikelihood x q<Lattice.massLikelihood x (law N d K) := hn q hq hne
  exact hh.trans_eq (congrArg (Lattice.massLikelihood x) (law_swap N K d).symm)

end Asymptotics.HypergeometricCells
end
