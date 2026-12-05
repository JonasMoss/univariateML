module

public import Asymptotics.Families.HypergeometricCells
public import Asymptotics.Lattice.UniformCells
public import Asymptotics.Lattice.Leakage
import all Asymptotics.Lattice.Leakage
import all Asymptotics.Lattice.Cells
import all UnivariateML.Family.Hypergeometric

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped NNReal
open UnivariateML.Hypergeometric

namespace Asymptotics.HypergeometricCells

/-- For fixed positive margins, growing populations escape to the zero atom.
The positive observed cell supplies a uniform tail gap. Finite residual
populations are separated unless they are law aliases. -/
theorem heldMargins_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (N : ℕ) (K d : Fin (N+1)) (hK : 0 < K.val) (hd : 0 < d.val)
    (s : IIDSample P (law N K d : Measure ℕ)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ (M : ℕ) (K' d' : Fin (M+1)),
      K'.val = K.val → d'.val = d.val →
      (∃ x, Compatible K.val N d.val x ∧
        mass K.val N d.val x ≠ mass K.val M d.val x) →
      likelihood K.val M d.val (fun i : Fin n ↦ s.obs i ω) <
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
  let a := min K.val d.val
  have ha : a ∈ F := by
    apply Finset.mem_filter.mpr
    constructor
    · exact Finset.mem_range.mpr (by dsimp [a]; omega)
    · unfold Compatible
      dsimp [a]
      have := K.isLt
      have := d.isLt
      omega
  have ha0 : a ≠ 0 := by dsimp [a]; omega
  let δ := (μ : Measure ℕ).real {a}/2
  have hδ : 0 < δ := by dsimp [δ]; linarith [hp a ha]
  have ht := population_mass_limit K.val d.val a
  rw [if_neg ha0] at ht
  obtain ⟨B,hB⟩ := eventually_atTop.mp (ht.eventually (Iio_mem_nhds hδ))
  let C : Set (ProbabilityMeasure ℕ) :=
    {q | ∃ (M : ℕ) (k l : Fin (M+1)), B ≤ M ∧ k.val = K.val ∧ l.val = d.val ∧ q = law M k l}
  have hg : ∀ q ∈ C, ∃ x ∈ F, δ ≤ |(q : Measure ℕ).real {x} - (μ : Measure ℕ).real {x}| := by
    rintro q ⟨M,k,l,hM,hk,hl,rfl⟩
    refine ⟨a,ha,?_⟩
    rw [law_mass,hk,hl]
    have h := hB M hM
    change mass K.val M d.val a < δ at h
    have hb := neg_le_abs (mass K.val M d.val a - (μ : Measure ℕ).real {a})
    dsimp [δ] at *
    linarith
  have htail := Lattice.uniform_finite_support_recovery μ s F hp hF C δ hδ hg
  let G := (Finset.univ : Finset (Σ M : Fin B, Fin (M.val+1) × Fin (M.val+1))).image
    (fun z ↦ law z.1.val z.2.1 z.2.2)
  have hgrid := Lattice.finite_grid_recovery μ s F hp hF G
  filter_upwards [htail,hgrid] with ω ht hg
  filter_upwards [ht,hg] with n ht hg
  intro M k l hk hl hne
  have hcmp : Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) (law M k l) <
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω) μ := by
    by_cases hM : B ≤ M
    · exact ht _ ⟨M,k,l,hM,hk,hl,rfl⟩
    · apply hg
      · exact Finset.mem_image.mpr ⟨⟨⟨M,by omega⟩,k,l⟩,Finset.mem_univ _,rfl⟩
      · obtain ⟨x,hx,hn⟩ := hne
        refine ⟨x,Finset.mem_filter.mpr ⟨Finset.mem_range.mpr (by have := hx.2.2.2.1; omega),hx⟩,?_⟩
        rw [show μ = law N K d from rfl,law_mass,law_mass,hk,hl]
        exact hn
  unfold Lattice.massLikelihood at hcmp
  change (∏ i : Fin n, (law M k l : Measure ℕ).real {s.obs i ω}) < ∏ i : Fin n, (law N K d : Measure ℕ).real {s.obs i ω} at hcmp
  simp_rw [law_mass,hk,hl] at hcmp
  exact hcmp

/-- With both margins positive the uppermost occupied cell identifies
the population itself, rather than merely a law alias. -/
theorem heldMargins_identifies {N M K d : ℕ} (hK : 0 < K) (hd : 0 < d)
    (hKN : K ≤ N) (hdN : d ≤ N) (hKM : K ≤ M) (hdM : d ≤ M)
    (hne : M ≠ N) :
    ∃ x, Compatible K N d x ∧ mass K N d x ≠ mass K M d x := by
  have hchoose (j : ℕ) (hj : 0 < j) {A B : ℕ} (hA : j ≤ A) (hAB : A < B) :
      A.choose j < B.choose j := by
    have e : (A+1).choose j = A.choose (j-1)+A.choose j := by
      conv_lhs => rw [show j=(j-1)+1 by omega,Nat.choose_succ_succ]
      rw [show (j-1).succ=j by omega]
    exact (show A.choose j < (A+1).choose j by
      rw [e]; have := Nat.choose_pos (show j-1 ≤ A by omega); omega).trans_le
      (Nat.choose_mono j (show A+1 ≤ B by omega))
  have hdiff (j : ℕ) (hj : 0 < j) (hjN : j ≤ N) (hjM : j ≤ M) :
      N.choose j ≠ M.choose j := by
    rcases lt_or_gt_of_ne hne with h | h
    · exact (hchoose j hj hjM h).ne'
    · exact (hchoose j hj hjN h).ne
  by_cases h : d ≤ K
  · refine ⟨d,⟨hKN,hdN,h,le_rfl,by omega⟩,?_⟩
    rw [mass_choose_all hKN hdN le_rfl,mass_choose_all hKM hdM le_rfl]
    simp only [Nat.sub_self,Nat.choose_zero_right,Nat.cast_one,mul_one]
    intro he
    have hc : 0 < (K.choose d:ℝ) := Nat.cast_pos.mpr (Nat.choose_pos h)
    have hN : 0 < (N.choose d:ℝ) := Nat.cast_pos.mpr (Nat.choose_pos hdN)
    have hM : 0 < (M.choose d:ℝ) := Nat.cast_pos.mpr (Nat.choose_pos hdM)
    have hh := (div_eq_div_iff hN.ne' hM.ne').mp he
    have hnn : (N.choose d:ℝ) ≠ M.choose d := by exact_mod_cast hdiff d hd hdN hdM
    exact hnn (mul_left_cancel₀ hc.ne' hh.symm)
  · have h' : K ≤ d := by omega
    refine ⟨K,⟨hKN,hdN,le_rfl,h',by omega⟩,?_⟩
    rw [mass_swap K N d K,mass_swap K M d K,
      mass_choose_all hdN hKN le_rfl,mass_choose_all hdM hKM le_rfl]
    simp only [Nat.sub_self,Nat.choose_zero_right,Nat.cast_one,mul_one]
    intro he
    have hc : 0 < (d.choose K:ℝ) := Nat.cast_pos.mpr (Nat.choose_pos h')
    have hN : 0 < (N.choose K:ℝ) := Nat.cast_pos.mpr (Nat.choose_pos hKN)
    have hM : 0 < (M.choose K:ℝ) := Nat.cast_pos.mpr (Nat.choose_pos hKM)
    have hh := (div_eq_div_iff hN.ne' hM.ne').mp he
    have hnn : (N.choose K:ℝ) ≠ M.choose K := by exact_mod_cast hdiff K hK hKN hKM
    exact hnn (mul_left_cancel₀ hc.ne' hh.symm)

/-- First-order atom leakage on the integer population mesh. -/
theorem population_leakage_first_order (K d : ℕ) :
    Tendsto (fun N : ℕ ↦ (N:ℝ)*(1-mass K N d 0)) atTop (𝓝 ((K:ℝ)*d)) := by
  let R (j N : ℕ) := ((N-K).descFactorial j:ℝ)/N.descFactorial j
  have hR (j : ℕ) : Tendsto (R j) atTop (𝓝 1) := desc_ratio_limit K j
  have h (j : ℕ) : Tendsto (fun N : ℕ ↦ (N:ℝ)*(1-R j N)) atTop (𝓝 ((K:ℝ)*j)) := by
    induction j with
    | zero => simp [R]
    | succ j ih =>
      have ht : Tendsto (fun N : ℕ ↦ (N:ℝ)/((N:ℝ)-j)) atTop (𝓝 1) := by
        simpa [sub_eq_add_neg,add_comm] using
          tendsto_add_mul_div_add_mul_atTop_nhds (0:ℝ) (-(j:ℝ)) 1 one_ne_zero
      have hp := ih.add ((hR j).mul (ht.const_mul (K:ℝ)))
      have H : (K:ℝ)*j+1*((K:ℝ)*1) = (K:ℝ)*(j+1:ℕ) := by push_cast; ring
      rw [H] at hp
      apply hp.congr'
      filter_upwards [eventually_ge_atTop (K+j+1)] with N hN
      have hN' : j ≤ N := by omega
      have hN'' : j ≤ N-K := by omega
      have hK : K ≤ N := by omega
      have hn : 0 < (N:ℝ)-j := sub_pos.mpr (by exact_mod_cast (show j<N by omega))
      have he : R (j+1) N = R j N * (((N:ℝ)-K-j)/((N:ℝ)-j)) := by
        dsimp [R]
        rw [Nat.cast_mul,Nat.cast_mul,
          Nat.cast_sub hN'',Nat.cast_sub hN',Nat.cast_sub hK,div_mul_div_comm]
        ring
      rw [he]
      field_simp
      ring
  apply (h d).congr'
  filter_upwards [eventually_ge_atTop (K+d)] with N hN
  have hK : K ≤ N := by omega
  have hd : d ≤ N := by omega
  rw [mass_choose_all hK hd (Nat.zero_le _)]
  simp only [Nat.choose_zero_right,Nat.cast_one,one_mul,Nat.sub_zero]
  have e (A : ℕ) : (A.descFactorial d:ℝ) = (d.factorial:ℝ)*A.choose d := by
    rw [Nat.descFactorial_eq_factorial_mul_choose,Nat.cast_mul]
  dsimp [R]
  rw [e,e,mul_div_mul_left _ _ (by positivity : (d.factorial:ℝ) ≠ 0)]

/-- Actual integer populations attain every positive limiting Poisson
leakage intensity; ceiling rounding has no first-order effect. -/
theorem population_leakage_mesh (K d : ℕ) (hK : 0 < K) (hd : 0 < d)
    (h : ℝ) (hh : 0 < h) :
    ∃ N : ℕ → ℕ, (∀ n, K+d ≤ N n) ∧ Tendsto N atTop atTop ∧
      Tendsto (fun n : ℕ ↦ (n:ℝ)*(1-mass K (N n) d 0)) atTop (𝓝 h) := by
  let c := (K:ℝ)*d/h
  have hc : 0 < c := by positivity
  let N (n : ℕ) := Nat.ceil (c*(n:ℝ))+K+d
  have hNt : Tendsto N atTop atTop := by
    have h := tendsto_nat_ceil_atTop.comp ((tendsto_natCast_atTop_atTop (R := ℝ)).const_mul_atTop hc)
    apply tendsto_atTop_mono (fun n ↦ ?_) h
    dsimp [N]
    omega
  have hratio : Tendsto (fun n : ℕ ↦ (N n:ℝ)/(n:ℝ)) atTop (𝓝 c) := by
    have h1 := (tendsto_nat_ceil_mul_div_atTop hc.le).comp (tendsto_natCast_atTop_atTop (R := ℝ))
    have h2 : Tendsto (fun n : ℕ ↦ ((K:ℝ)+d)/(n:ℝ)) atTop (𝓝 0) :=
      tendsto_const_nhds.div_atTop (tendsto_natCast_atTop_atTop (R := ℝ))
    have h3 := h1.add h2
    rw [add_zero] at h3
    apply h3.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    simp [N,Nat.cast_add,add_div,add_assoc]
  have hinv := hratio.inv₀ hc.ne'
  have hprod := hinv.mul ((population_leakage_first_order K d).comp hNt)
  have he : c⁻¹*((K:ℝ)*d)=h := by
    dsimp [c]
    field_simp (discharger := positivity)
  rw [he] at hprod
  refine ⟨N,fun n ↦ by dsimp [N]; omega,hNt,?_⟩
  apply hprod.congr'
  filter_upwards [] with n
  have hN : 0 < (N n:ℝ) := by
    apply Nat.cast_pos.mpr
    dsimp [N]
    omega
  rw [inv_div]
  simp only [Function.comp_apply]
  field_simp
  <;> ring

/-- The rounded population path uses the actual normalized hypergeometric
laws and has a Poisson escape-count experiment. -/
theorem population_mesh_experiment (K d : ℕ) (hK : 0 < K) (hd : 0 < d)
    (h : ℝ≥0) (hh : 0 < h) :
    ∃ μ : ℕ → ProbabilityMeasure ℕ,
      (∀ n, ∃ (N : ℕ) (k l : Fin (N+1)), k.val=K ∧ l.val=d ∧ μ n = law N k l) ∧
      (∀ {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
        {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
        (s : ∀ n, IIDSample (P n) (μ n : Measure ℕ)),
        TendstoInDistribution (fun n ω ↦ ∑ i ∈ Finset.range n,
          Lattice.escapeMark ({0}:Set ℕ) ((s n).obs i ω))
          atTop id P (poissonMeasure h)) := by
  obtain ⟨N,hN,_,ht⟩ := population_leakage_mesh K d hK hd (h:ℝ) (by exact_mod_cast hh)
  let k (n : ℕ) : Fin (N n+1) := ⟨K,by have := hN n; omega⟩
  let l (n : ℕ) : Fin (N n+1) := ⟨d,by have := hN n; omega⟩
  let μ (n : ℕ) : ProbabilityMeasure ℕ := law (N n) (k n) (l n)
  refine ⟨μ,fun n ↦ ⟨N n,k n,l n,rfl,rfl,rfl⟩,?_⟩
  intro Ω _ P _ s
  apply Lattice.escapeCount_limit s (measurableSet_singleton _) h
  convert ht using 1
  funext n
  change (n:ℝ)*((μ n : Measure ℕ).real ({0}:Set ℕ)ᶜ) = _
  rw [probReal_compl_eq_one_sub (measurableSet_singleton _)]
  change (n:ℝ)*(1-(law (N n) (k n) (l n) : Measure ℕ).real {0}) = _
  rw [law_mass]

end Asymptotics.HypergeometricCells
end
