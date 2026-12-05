module

public import Asymptotics.Lattice.CountLaw
public import Asymptotics.Lattice.Cells
public import UnivariateML.Family.NegHypergeometric
import Mathlib.Data.Nat.Choose.Sum
import Mathlib.Probability.ProbabilityMassFunction.Constructions
import all Asymptotics.Lattice.Cells
import all UnivariateML.Family.NegHypergeometric
public import Asymptotics.Lattice.UniformCells

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
open UnivariateML.NegHypergeometric

namespace Asymptotics.NegHypergeometricCells

/-- Discrete convolution of the two multichoose rows. This is the
stopped-draw normalization identity in integer arithmetic. -/
theorem stopped_choose_sum (a b n : ℕ) :
    ∑ y ∈ Finset.range (n+1), (a+y).choose a * (b+n-y).choose b =
      (a+b+n+1).choose (a+b+1) := by
  induction b generalizing n with
  | zero =>
    simp only [Nat.zero_add,Nat.choose_zero_right,mul_one,Nat.add_zero]
    simpa [Nat.add_comm, Nat.add_left_comm, Nat.add_assoc] using Nat.sum_range_add_choose n a
  | succ b ih =>
    induction n with
    | zero => simp
    | succ n ihn =>
      rw [Finset.sum_range_succ]
      have he : ∀ y ∈ Finset.range (n+1),
          (a+y).choose a * (b+1+(n+1)-y).choose (b+1) =
            (a+y).choose a * (b+(n+1)-y).choose b +
              (a+y).choose a * (b+1+n-y).choose (b+1) := by
        intro y hy
        have hy' := Finset.mem_range.mp hy
        rw [show b+1+(n+1)-y = (b+(n+1)-y)+1 by omega,Nat.choose_succ_succ,
          show b+(n+1)-y = b+1+n-y by omega,mul_add]
      rw [Finset.sum_congr rfl he,Finset.sum_add_distrib,ihn]
      have hb := ih (n+1)
      rw [Finset.sum_range_succ] at hb
      simp only [show b+(n+1)-(n+1)=b by omega,Nat.choose_self,mul_one] at hb
      simp only [show b+1+(n+1)-(n+1)=b+1 by omega,Nat.choose_self,mul_one]
      have hpas := Nat.choose_succ_succ (a+b+(n+1)+1) (a+b+1)
      rw [show a+(b+1)+(n+1)+1=a+b+(n+1)+1+1 by omega,
        show a+(b+1)+1=a+b+1+1 by omega,hpas]
      rw [show (a+b+1).succ=a+b+1+1 by omega]
      rw [show a+(b+1)+n+1=a+b+(n+1)+1 by omega] at *
      omega

/-- Rewrite the existence-library stopped mass as the count of subsets
whose r-th white draw is at total position r+y, divided by all subsets. -/
theorem mass_choose {r m n y : ℕ} (hr : 0 < r) (hm : r ≤ m) (hy : y ≤ n) :
    mass r m n y = ((r+y-1).choose (r-1):ℝ) *
      ((m+n-(r+y)).choose (m-r):ℝ) / ((m+n).choose m:ℝ) := by
  have hmn : r+y ≤ m+n := by omega
  have hsub : m-r ≤ m+n-(r+y) := by omega
  have hf (u v : ℕ) (h : v ≤ u) :
      (u.descFactorial v : ℝ) * ((u-v).factorial:ℝ) = (u.factorial:ℝ) := by
    exact_mod_cast (mul_comm (u.descFactorial v) _).trans (Nat.factorial_mul_descFactorial h)
  have hc (u v : ℕ) (h : v ≤ u) :
      (u.choose v:ℝ) * (v.factorial:ℝ) * ((u-v).factorial:ℝ) = (u.factorial:ℝ) := by
    exact_mod_cast Nat.choose_mul_factorial_mul_factorial h
  have h1 := hf m r hm
  have h2 := hf n y hy
  have h3 := hf (m+n) (r+y) hmn
  have h4 := hc (m+n) m (by omega)
  have h5 := hc (m+n-(r+y)) (m-r) hsub
  rw [show m+n-m=n by omega] at h4
  rw [show m+n-(r+y)-(m-r)=n-y by omega] at h5
  have hd (u v : ℕ) (h : v ≤ u) : (u.descFactorial v:ℝ) ≠ 0 :=
    Nat.cast_ne_zero.mpr (Nat.descFactorial_pos.mpr h).ne'
  have hnz : ((m+n).choose m:ℝ) ≠ 0 := Nat.cast_ne_zero.mpr (Nat.choose_pos (by omega)).ne'
  have hrel : (m.descFactorial r:ℝ)*(n.descFactorial y:ℝ)/
        ((m+n).descFactorial (r+y):ℝ) =
      ((m+n-(r+y)).choose (m-r):ℝ)/((m+n).choose m:ℝ) := by
    have ha : ((m-r).factorial:ℝ) ≠ 0 := by positivity
    have hb : ((n-y).factorial:ℝ) ≠ 0 := by positivity
    apply (mul_right_cancel₀ (mul_ne_zero ha hb))
    rw [div_mul_eq_mul_div,div_mul_eq_mul_div]
    have e1 : (m.descFactorial r:ℝ)*(n.descFactorial y:ℝ)*
        ((m-r).factorial*(n-y).factorial:ℝ) = (m.factorial:ℝ)*n.factorial := by
      push_cast
      linear_combination (n.descFactorial y:ℝ)*(n-y).factorial*h1+(m.factorial:ℝ)*h2
    have e2 : ((m+n-(r+y)).choose (m-r):ℝ)*
        ((m-r).factorial*(n-y).factorial:ℝ) = ((m+n-(r+y)).factorial:ℝ) := by
      push_cast
      linear_combination h5
    rw [e1,e2]
    apply (div_eq_div_iff (hd _ _ hmn) hnz).2
    linear_combination h4-h3
  unfold mass reducedMass
  rw [hrel]
  ring

theorem mass_sum {r m n : ℕ} (hr : 0 < r) (hm : r ≤ m) :
    ∑ y ∈ Finset.range (n+1), mass r m n y = 1 := by
  have hs := stopped_choose_sum (r-1) (m-r) n
  have hsum : (∑ y ∈ Finset.range (n+1),
      ((r+y-1).choose (r-1):ℝ)*((m+n-(r+y)).choose (m-r):ℝ)) =
      ((m+n).choose m:ℝ) := by
    have he : (∑ y ∈ Finset.range (n+1),
        (r+y-1).choose (r-1)*(m+n-(r+y)).choose (m-r)) = (m+n).choose m := by
      calc
        _ = ∑ y ∈ Finset.range (n+1), (r-1+y).choose (r-1) * ((m-r)+n-y).choose (m-r) := by
          apply Finset.sum_congr rfl
          intro y hy
          congr 2 <;> omega
        _ = _ := by
          rw [hs,show (r-1)+(m-r)+n+1=m+n by omega,show (r-1)+(m-r)+1=m by omega]
    exact_mod_cast he
  calc
    _ = ∑ y ∈ Finset.range (n+1), ((r+y-1).choose (r-1):ℝ) *
      ((m+n-(r+y)).choose (m-r):ℝ) / ((m+n).choose m:ℝ) := by
      apply Finset.sum_congr rfl
      intro y hy
      exact mass_choose hr hm (by simpa using hy)
    _ = 1 := by
      rw [← Finset.sum_div,hsum,div_self]
      exact_mod_cast (Nat.choose_pos (show m ≤ m+n by omega)).ne'

theorem mass_nonneg (r m n y : ℕ) : 0 ≤ mass r m n y := by
  unfold mass reducedMass
  positivity

theorem mass_pos {r m n y : ℕ} (hr : 0 < r) (hm : r ≤ m) (hy : y ≤ n) :
    0 < mass r m n y := by
  unfold mass reducedMass
  exact mul_pos (Nat.cast_pos.mpr (Nat.choose_pos (by omega)))
    (div_pos (mul_pos (Nat.cast_pos.mpr (Nat.descFactorial_pos.mpr hm))
      (Nat.cast_pos.mpr (Nat.descFactorial_pos.mpr hy)))
      (Nat.cast_pos.mpr (Nat.descFactorial_pos.mpr (by omega))))

noncomputable def offsetLaw (r m n : ℕ) (hr : 0 < r) (hm : r ≤ m) :
    ProbabilityMeasure ℕ :=
  ⟨(PMF.ofFinset (fun y ↦ ENNReal.ofReal (mass r m n y)) (Finset.range (n+1))
    (by rw [← ENNReal.ofReal_sum_of_nonneg (fun y _ ↦ mass_nonneg r m n y),
      mass_sum hr hm,ENNReal.ofReal_one])
    (fun y hy ↦ by
      have hz : n < y := by simp at hy; omega
      simp [mass,reducedMass,Nat.descFactorial_eq_zero_iff_lt.mpr hz])).toMeasure,inferInstance⟩

theorem offsetLaw_mass (r m n : ℕ) (hr : 0 < r) (hm : r ≤ m) (y : ℕ) :
    (offsetLaw r m n hr hm : Measure ℕ).real {y} = mass r m n y := by
  unfold offsetLaw
  simp only [ProbabilityMeasure.coe_mk,measureReal_def,
    PMF.toMeasure_apply_singleton _ _ (measurableSet_singleton _),PMF.ofFinset_apply]
  exact ENNReal.toReal_ofReal (mass_nonneg _ _ _ _)

/-- The actual observation is the total draw count, on a single sample
space shared by all stopping counts. -/
noncomputable def law (r m n : ℕ) (hr : 0 < r) (hm : r ≤ m) : ProbabilityMeasure ℕ :=
  ProbabilityMeasure.map (offsetLaw r m n hr hm) (fun y : ℕ ↦ r+y)

theorem law_mass (r m n : ℕ) (hr : 0 < r) (hm : r ≤ m) (t : ℕ) :
    (law r m n hr hm : Measure ℕ).real {t} =
      if r ≤ t then mass r m n (t-r) else 0 := by
  change ((offsetLaw r m n hr hm : Measure ℕ).map (fun y : ℕ ↦ r+y)).real {t} = _
  rw [map_measureReal_apply (by fun_prop) (measurableSet_singleton _)]
  split_ifs with ht
  · rw [show (fun y : ℕ ↦ r+y) ⁻¹' {t} = {t-r} by ext x; simp; omega]
    exact offsetLaw_mass _ _ _ _ _ _
  · rw [show (fun y : ℕ ↦ r+y) ⁻¹' {t} = ∅ by ext x; simp; omega,measureReal_empty]

/-- Recover a stopped-draw law, up to exact aliases, on every fixed
population grid. Held-margin subgrids are included. -/
theorem fixedPopulation_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (r m n : ℕ) (hr : 0 < r) (hm : r ≤ m)
    (s : IIDSample P (law r m n hr hm : Measure ℕ)) :
    ∀ᵐ ω ∂P, ∀ᶠ k in atTop, ∀ (r' m' n' : ℕ) (hr' : 0 < r') (hm' : r' ≤ m'),
      m'+n' = m+n → law r' m' n' hr' hm' ≠ law r m n hr hm →
        Lattice.massLikelihood (fun i : Fin k ↦ s.obs i ω) (law r' m' n' hr' hm') <
        Lattice.massLikelihood (fun i : Fin k ↦ s.obs i ω) (law r m n hr hm) := by
  classical
  let μ := law r m n hr hm
  let F := Finset.Icc r (r+n)
  have hp : ∀ t ∈ F, 0 < (μ : Measure ℕ).real {t} := by
    intro t ht
    obtain ⟨h1,h2⟩ := Finset.mem_Icc.mp ht
    rw [show μ = law r m n hr hm from rfl,law_mass,if_pos h1]
    exact mass_pos hr hm (by omega)
  have hF : (μ : Measure ℕ).real F = 1 := by
    rw [← sum_measureReal_singleton]
    change ∑ t ∈ F, (law r m n hr hm : Measure ℕ).real {t} = 1
    simp_rw [law_mass]
    calc
      _ = ∑ y ∈ Finset.range (n+1), mass r m n y := by
        apply Finset.sum_bij (fun t _ ↦ t-r)
        · intro t ht
          have := Finset.mem_Icc.mp ht
          exact Finset.mem_range.mpr (by omega)
        · intro a ha b hb he
          have := Finset.mem_Icc.mp ha
          have := Finset.mem_Icc.mp hb
          omega
        · intro y hy
          refine ⟨r+y,Finset.mem_Icc.mpr ⟨by omega,by have := Finset.mem_range.mp hy; omega⟩,by omega⟩
        · intro t ht
          rw [if_pos (Finset.mem_Icc.mp ht).1]
      _ = 1 := mass_sum hr hm
  let T := {p : Fin (m+n+1) × Fin (m+n+1) × Fin (m+n+1) //
    0 < p.1.val ∧ p.1.val ≤ p.2.1.val}
  let C := (Finset.univ : Finset T).image (fun p ↦ law p.val.1.val p.val.2.1.val p.val.2.2.val p.property.1 p.property.2)
  have h := Lattice.finite_grid_recovery μ s F hp hF C
  filter_upwards [h] with ω hw
  filter_upwards [hw] with k hk
  intro r' m' n' hr' hm' hpop hne
  apply hk
  · apply Finset.mem_image.mpr
    refine ⟨⟨(⟨r',by omega⟩,⟨m',by omega⟩,⟨n',by omega⟩),hr',hm'⟩,Finset.mem_univ _,rfl⟩
  · by_contra! he
    apply hne
    exact Lattice.finite_support_identifies_law μ (law r' m' n' hr' hm') F hF (fun t ht ↦ he t ht) |>.symm

/-- With the number of white balls held, the growing black population
escapes to infinity, rather than to a probability law on finite counts. -/
theorem heldWhite_mass_limit (r m y : ℕ) (hr : 0 < r) :
    Tendsto (fun n : ℕ ↦ mass r m n y) atTop (𝓝 0) := by
  have h0 (j : ℕ) : Tendsto (fun n : ℕ ↦ reducedMass j m n 0) atTop
      (𝓝 (if j=0 then 1 else 0)) := by
    induction j with
    | zero => simp [reducedMass]
    | succ j ih =>
      have ht := shifted_div_limit ((m-j:ℕ):ℝ) 0 ((m:ℝ)-j)
      have he := ht.mul ih
      simp only [zero_mul,Nat.succ_ne_zero,ite_false] at he ⊢
      apply he.congr'
      filter_upwards [eventually_ge_atTop j] with n hn
      have hj : j ≤ m+n := by omega
      simp only [reducedMass,Nat.add_zero,Nat.descFactorial_zero,Nat.cast_one,mul_one,
        Nat.descFactorial_succ,Nat.cast_mul,Nat.cast_sub hj,Nat.cast_add,zero_mul,add_zero]
      rw [show (m:ℝ)-j+n=m+n-j by ring,div_mul_div_comm]
  have h (y : ℕ) : Tendsto (fun n : ℕ ↦ reducedMass r m n y) atTop (𝓝 0) := by
    induction y with
    | zero => simpa [hr.ne'] using h0 r
    | succ y ih =>
      have ht := shifted_div_limit (-(y:ℝ)) 1 ((m:ℝ)-(r+y:ℕ))
      have he := ht.mul ih
      simp only [mul_zero] at he
      apply he.congr'
      filter_upwards [eventually_ge_atTop (r+y)] with n hn
      have hy : y ≤ n := by omega
      have hsum : r+y ≤ m+n := by omega
      simp only [reducedMass,show r+(y+1)=r+y+1 by omega,Nat.descFactorial_succ,
        Nat.cast_mul,Nat.cast_sub hy,Nat.cast_sub hsum,Nat.cast_add,one_mul]
      rw [show -(y:ℝ)+n=n-y by ring,show (m:ℝ)-(r+y:ℝ)+n=m+n-(r+y) by ring,
        div_mul_div_comm]
      ring
  simpa [mass] using (tendsto_const_nhds (x := ((r+y-1).choose (r-1):ℝ))).mul (h y)

/-- With fixed m, all larger black-count urns have uniformly tiny mass
at the true lower cell. Only finitely many r' can be compatible. -/
theorem heldWhite_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (r m n : ℕ) (hr : 0 < r) (hm : r ≤ m)
    (s : IIDSample P (law r m n hr hm : Measure ℕ)) :
    ∀ᵐ ω ∂P, ∀ᶠ k in atTop, ∀ (r' n' : ℕ) (hr' : 0 < r') (hm' : r' ≤ m),
      law r' m n' hr' hm' ≠ law r m n hr hm →
        Lattice.massLikelihood (fun i : Fin k ↦ s.obs i ω) (law r' m n' hr' hm') <
        Lattice.massLikelihood (fun i : Fin k ↦ s.obs i ω) (law r m n hr hm) := by
  classical
  let μ := law r m n hr hm
  let F := Finset.Icc r (r+n)
  have hp : ∀ t ∈ F, 0 < (μ : Measure ℕ).real {t} := by
    intro t ht
    obtain ⟨h1,h2⟩ := Finset.mem_Icc.mp ht
    rw [show μ = law r m n hr hm from rfl,law_mass,if_pos h1]
    exact mass_pos hr hm (by omega)
  have hF : (μ : Measure ℕ).real F = 1 := by
    rw [← sum_measureReal_singleton]
    change ∑ t ∈ F, (law r m n hr hm : Measure ℕ).real {t} = 1
    simp_rw [law_mass]
    calc
      _ = ∑ y ∈ Finset.range (n+1), mass r m n y := by
        apply Finset.sum_bij (fun t _ ↦ t-r)
        · intro t ht
          have := Finset.mem_Icc.mp ht
          exact Finset.mem_range.mpr (by omega)
        · intro a ha b hb he
          have := Finset.mem_Icc.mp ha
          have := Finset.mem_Icc.mp hb
          omega
        · intro y hy
          exact ⟨r+y,Finset.mem_Icc.mpr ⟨by omega,by have := Finset.mem_range.mp hy; omega⟩,by omega⟩
        · intro t ht
          rw [if_pos (Finset.mem_Icc.mp ht).1]
      _ = 1 := mass_sum hr hm
  have hrF : r ∈ F := Finset.mem_Icc.mpr ⟨le_rfl,by omega⟩
  let δ := (μ : Measure ℕ).real {r}/2
  have hδ : 0 < δ := by dsimp [δ]; linarith [hp r hrF]
  have ht : ∀ᶠ j : ℕ in atTop, ∀ t ∈ Finset.Icc 1 m,
      mass t m j (r-t) < δ := by
    rw [eventually_all_finset]
    intro t ht
    exact (heldWhite_mass_limit t m (r-t) (by have := (Finset.mem_Icc.mp ht).1; omega)).eventually
      (Iio_mem_nhds hδ)
  obtain ⟨B,hB⟩ := eventually_atTop.mp ht
  let C : Set (ProbabilityMeasure ℕ) := {q | ∃ (t j : ℕ) (ht : 0 < t) (hm' : t ≤ m),
    B ≤ j ∧ q = law t m j ht hm'}
  have hg : ∀ q ∈ C, ∃ x ∈ F, δ ≤ |(q : Measure ℕ).real {x}-(μ : Measure ℕ).real {x}| := by
    rintro q ⟨t,j,ht,hm',hj,rfl⟩
    refine ⟨r,hrF,?_⟩
    have hsmall : (law t m j ht hm' : Measure ℕ).real {r} < δ := by
      rw [law_mass]
      split_ifs
      · exact hB j hj t (Finset.mem_Icc.mpr ⟨by omega,hm'⟩)
      · exact hδ
    have hh := neg_le_abs ((law t m j ht hm' : Measure ℕ).real {r}-(μ : Measure ℕ).real {r})
    dsimp [δ] at *
    linarith
  have htail := Lattice.uniform_finite_support_recovery μ s F hp hF C δ hδ hg
  let T := {p : Fin (m+1) × Fin B // 0 < p.1.val}
  let G := (Finset.univ : Finset T).image
    (fun p ↦ law p.val.1.val m p.val.2.val p.property (by omega))
  have hgrid := Lattice.finite_grid_recovery μ s F hp hF G
  filter_upwards [htail,hgrid] with ω ht hg
  filter_upwards [ht,hg] with k ht hg
  intro t j ht' hm' hne
  by_cases hj : B ≤ j
  · exact ht _ ⟨t,j,ht',hm',hj,rfl⟩
  · apply hg
    · exact Finset.mem_image.mpr ⟨⟨(⟨t,by omega⟩,⟨j,by omega⟩),ht'⟩,Finset.mem_univ _,rfl⟩
    · by_contra! he
      exact hne (Lattice.finite_support_identifies_law μ _ F hF he).symm

theorem law_positive_iff (r m n : ℕ) (hr : 0 < r) (hm : r ≤ m) (t : ℕ) :
    0 < (law r m n hr hm : Measure ℕ).real {t} ↔ r ≤ t ∧ t ≤ r+n := by
  rw [law_mass]
  by_cases ht : r ≤ t
  · rw [if_pos ht]
    constructor
    · intro h
      refine ⟨ht,?_⟩
      by_contra! hh
      have he : n < t-r := by omega
      simp [mass,reducedMass,Nat.descFactorial_eq_zero_iff_lt.mpr he] at h
    · intro h
      exact mass_pos hr hm (by omega)
  · simp [ht]

/-- On a nondegenerate positive-stopping law the support gives r and n,
and the ratio of the first two positive cells gives m. -/
theorem law_identifies {r m n r' m' n' : ℕ} {hr : 0 < r} {hm : r ≤ m}
    {hr' : 0 < r'} {hm' : r' ≤ m'} (hn : 0 < n)
    (he : law r m n hr hm = law r' m' n' hr' hm') :
    r=r' ∧ m=m' ∧ n=n' := by
  have hsame (t : ℕ) : (r ≤ t ∧ t ≤ r+n) ↔ (r' ≤ t ∧ t ≤ r'+n') := by
    rw [← law_positive_iff r m n hr hm,← law_positive_iff r' m' n' hr' hm',he]
  have hrr : r=r' := by
    have h1 := (hsame r).mp ⟨le_rfl,by omega⟩
    have h2 := (hsame r').mpr ⟨le_rfl,by omega⟩
    omega
  have hnn : n=n' := by
    have h1 := (hsame (r+n)).mp ⟨by omega,le_rfl⟩
    have h2 := (hsame (r'+n')).mpr ⟨by omega,le_rfl⟩
    omega
  subst r'
  subst n'
  refine ⟨rfl,?_,rfl⟩
  have hratio (M : ℕ) (hM : r ≤ M) :
      mass r M n 1 / mass r M n 0 = (r:ℝ)*n/((M:ℝ)+n-r) := by
    have h1 : r ≤ M+n := by omega
    have hch0 : (r-1).choose (r-1)=1 := Nat.choose_self _
    have hch1 : (r+1-1).choose (r-1) = r := by
      rw [show r+1-1=r by omega,Nat.choose_symm (by omega)]
      exact Nat.choose_one_right r
    have hden : 0 < (M:ℝ)+n-r := by
      have hMR : (r:ℝ) ≤ M := by exact_mod_cast hM
      have hnR : (0:ℝ) < n := by exact_mod_cast hn
      linarith
    have hmd : (M.descFactorial r:ℝ) ≠ 0 := Nat.cast_ne_zero.mpr (Nat.descFactorial_pos.mpr hM).ne'
    have hNd : ((M+n).descFactorial r:ℝ) ≠ 0 := Nat.cast_ne_zero.mpr (Nat.descFactorial_pos.mpr h1).ne'
    simp only [mass,reducedMass,Nat.add_zero,hch0,Nat.cast_one,one_mul,hch1,
      Nat.descFactorial_zero,Nat.descFactorial_one,mul_one,Nat.descFactorial_succ (M+n) r,
      Nat.cast_mul,Nat.cast_sub h1,Nat.cast_add]
    field_simp [hden.ne',hmd,hNd]
  have h0 : mass r m n 0 = mass r m' n 0 := by
    have hh := congrArg (fun q : ProbabilityMeasure ℕ ↦ (q : Measure ℕ).real {r}) he
    change (law r m n hr hm : Measure ℕ).real {r} = (law r m' n hr' hm' : Measure ℕ).real {r} at hh
    rw [law_mass,law_mass,if_pos le_rfl,if_pos le_rfl,Nat.sub_self] at hh
    exact hh
  have h1 : mass r m n 1 = mass r m' n 1 := by
    have hh := congrArg (fun q : ProbabilityMeasure ℕ ↦ (q : Measure ℕ).real {r+1}) he
    change (law r m n hr hm : Measure ℕ).real {r+1} = (law r m' n hr' hm' : Measure ℕ).real {r+1} at hh
    rw [law_mass,law_mass,if_pos (by omega : r ≤ r+1),if_pos (by omega : r ≤ r+1),show r+1-r=1 by omega] at hh
    exact hh
  have hh := hratio m hm
  rw [h0,h1,hratio m' hm'] at hh
  have hrR : 0 < (r:ℝ) := by exact_mod_cast hr
  have hnR : 0 < (n:ℝ) := by exact_mod_cast hn
  have hmR : (r:ℝ) ≤ m := by exact_mod_cast hm
  have hmR' : (r:ℝ) ≤ m' := by exact_mod_cast hm'
  have ha : (m:ℝ)+n-r ≠ 0 := by linarith
  have hb : (m':ℝ)+n-r ≠ 0 := by linarith
  apply Nat.cast_injective (R := ℝ)
  have h := (div_eq_div_iff hb ha).mp hh
  have h' : (r:ℝ)*n*((m:ℝ)-(m':ℝ))=0 := by linarith
  exact sub_eq_zero.mp ((mul_eq_zero.mp h').resolve_left (mul_ne_zero hrR.ne' hnR.ne'))

/-- Adjacent stopped-draw odds in the offset coordinate. The observation
space remains total counts; this identity is only an algebraic tool. -/
theorem adjacent_mass_ratio {r m n y : ℕ} (hr : 0 < r) (hm : r ≤ m) (hy : y < n) :
    mass r m n (y+1) / mass r m n y =
      ((n:ℝ)-y)/((y:ℝ)+1)*((r:ℝ)+y)/((m:ℝ)+n-r-y) := by
  let A := ((r+y-1).choose (r-1):ℝ)
  let A' := ((r+(y+1)-1).choose (r-1):ℝ)
  let B := ((m+n-(r+y)).choose (m-r):ℝ)
  let B' := ((m+n-(r+(y+1))).choose (m-r):ℝ)
  have hA : 0 < A := Nat.cast_pos.mpr (Nat.choose_pos (by omega))
  have hA' : 0 < A' := Nat.cast_pos.mpr (Nat.choose_pos (by omega))
  have hB : 0 < B := Nat.cast_pos.mpr (Nat.choose_pos (by omega))
  have hB' : 0 < B' := Nat.cast_pos.mpr (Nat.choose_pos (by omega))
  have ha : A*((r:ℝ)+y)=A'*((y:ℝ)+1) := by
    have hh := congrArg (fun z : ℕ ↦ (z:ℝ)) (Nat.choose_mul_succ_eq (r+y-1) (r-1))
    rw [show r+y-1+1=r+y by omega,show r+y-(r-1)=y+1 by omega] at hh
    push_cast at hh
    dsimp [A,A']
    exact hh
  have hb : B'*((m:ℝ)+n-r-y)=B*((n:ℝ)-y) := by
    have hh := congrArg (fun z : ℕ ↦ (z:ℝ)) (Nat.choose_mul_succ_eq (m+n-(r+(y+1))) (m-r))
    rw [show m+n-(r+(y+1))+1=m+n-(r+y) by omega,
      show m+n-(r+y)-(m-r)=n-y by omega] at hh
    push_cast [Nat.cast_sub (by omega : r+y≤m+n),Nat.cast_sub hy.le] at hh
    dsimp [B,B']
    push_cast at hh
    convert hh using 1 <;> ring
  rw [mass_choose hr hm hy,mass_choose hr hm hy.le]
  change (A'*B'/((m+n).choose m:ℝ))/(A*B/((m+n).choose m:ℝ)) = _
  have hc : 0 < ((m+n).choose m:ℝ) := Nat.cast_pos.mpr (Nat.choose_pos (by omega))
  have hden : 0 < (m:ℝ)+n-r-y := by
    have hmR : (r:ℝ) ≤ m := by exact_mod_cast hm
    have hyR : (y:ℝ)<n := by exact_mod_cast hy
    linarith
  field_simp [hc.ne',hA.ne',hB.ne',hden.ne']
  linear_combination -B' * ((m:ℝ)+n-r-y)*ha + A*((r:ℝ)+y)*hb

/-- A nondegenerate finite stopped-draw truth cannot have its top occupied
cell approximated by a much larger support without spilling positive mass. -/
theorem larger_offset_tail_bound {r m n y : ℕ} (hr : 0 < r) (hm : r ≤ m)
    (hy : 0 < y) (hn : y < n) :
    (mass r m n y)^2 ≤ 4*mass r m n (y-1)*mass r m n (y+1) := by
  let Q := fun k ↦ mass r m n k
  have h1 := adjacent_mass_ratio hr hm hn
  have h2 := adjacent_mass_ratio hr hm (show y-1<n by omega)
  rw [show y-1+1=y by omega,Nat.cast_sub (by omega : 1≤y),Nat.cast_one] at h2
  let u := (n:ℝ)-y
  let v := (y:ℝ)
  let A := (r:ℝ)+v-1
  let B := (m:ℝ)+n-r-y
  have hu : 1 ≤ u := by
    dsimp [u]
    have h : (y:ℝ)+1≤n := by exact_mod_cast hn
    linarith
  have hv : 1 ≤ v := by dsimp [v]; exact_mod_cast (show 1 ≤ y from hy)
  have hA : 0 < A := by
    dsimp [A,v]
    have h : (1:ℝ)≤r := by exact_mod_cast hr
    linarith
  have hB : 0 < B := by
    dsimp [B]
    have h : (r:ℝ)≤m := by exact_mod_cast hm
    dsimp [u] at hu
    linarith
  have hQ1 : 0 < Q (y-1) := mass_pos hr hm (by omega)
  have hQ2 : 0 < Q y := mass_pos hr hm hn.le
  have hQ3 : 0 < Q (y+1) := mass_pos hr hm hn
  have hrel1 : Q (y+1)/Q y = u/(v+1)*(A+1)/B := by
    dsimp [Q,u,v,A,B]
    convert h1 using 1 <;> ring
  have hrel2 : Q y/Q (y-1) = (u+1)/v*A/(B+1) := by
    dsimp [Q,u,v,A,B]
    convert h2 using 1 <;> ring
  have hf1 : (u+1)/2 ≤ u := by linarith
  have hf2 : (v+1)/2 ≤ v := by linarith
  have hprod : (u+1)*(v+1)*A*B ≤ 4*u*v*(A+1)*(B+1) := by
    have h := mul_le_mul hf1 hf2 (by positivity) (by positivity)
    have h' : (u+1)*(v+1) ≤ 4*u*v := by nlinarith
    exact mul_le_mul (mul_le_mul h' (by linarith : A≤A+1) hA.le (by positivity))
      (by linarith : B≤B+1) hB.le (by positivity)
  have hineq : ((u+1)/v*A/(B+1)) ≤ 4*(u/(v+1)*(A+1)/B) := by
    have hv0 : 0 < v := by linarith
    rw [show (u+1)/v*A/(B+1) = (u+1)*A/(v*(B+1)) by field_simp (discharger := positivity),
      show 4*(u/(v+1)*(A+1)/B) = 4*u*(A+1)/((v+1)*B) by field_simp (discharger := positivity)]
    apply (div_le_div_iff₀ (by positivity) (by positivity)).2
    nlinarith only [hprod]
  rw [← hrel1,← hrel2] at hineq
  rw [show 4*(Q (y+1)/Q y) = (4*Q (y+1))/Q y by ring] at hineq
  have he := (div_le_div_iff₀ hQ1 hQ2).mp hineq
  nlinarith only [he]

/-- Uniform exclusion on the whole unbounded urn grid. The lower and
upper occupied cells bound the stopping count and smaller supports.
Larger supports have a positive leaked mass; equal support with growing
white population converges to the lower atom. -/
theorem allFree_recovery {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (r m n : ℕ) (hr : 0 < r) (hm : r ≤ m) (hn : 0 < n)
    (s : IIDSample P (law r m n hr hm : Measure ℕ)) :
    ∀ᵐ ω ∂P, ∀ᶠ k in atTop, ∀ (r' m' n' : ℕ) (hr' : 0 < r') (hm' : r' ≤ m'),
      law r' m' n' hr' hm' ≠ law r m n hr hm →
        Lattice.massLikelihood (fun i : Fin k ↦ s.obs i ω) (law r' m' n' hr' hm') <
        Lattice.massLikelihood (fun i : Fin k ↦ s.obs i ω) (law r m n hr hm) := by
  classical
  let μ := law r m n hr hm
  let F := Finset.Icc r (r+n)
  let t := r+n
  have hp : ∀ x ∈ F, 0 < (μ : Measure ℕ).real {x} := by
    intro x hx
    exact (law_positive_iff r m n hr hm x).2 (Finset.mem_Icc.mp hx)
  have hF : (μ : Measure ℕ).real F = 1 := by
    rw [← sum_measureReal_singleton]
    change ∑ x ∈ F, (law r m n hr hm : Measure ℕ).real {x} = 1
    simp_rw [law_mass]
    calc
      _ = ∑ y ∈ Finset.range (n+1), mass r m n y := by
        apply Finset.sum_bij (fun x _ ↦ x-r)
        · intro x hx
          have := Finset.mem_Icc.mp hx
          exact Finset.mem_range.mpr (by omega)
        · intro a ha b hb he
          have := Finset.mem_Icc.mp ha
          have := Finset.mem_Icc.mp hb
          omega
        · intro y hy
          exact ⟨r+y,Finset.mem_Icc.mpr ⟨by omega,by have := Finset.mem_range.mp hy; omega⟩,by omega⟩
        · intro x hx
          rw [if_pos (Finset.mem_Icc.mp hx).1]
      _ = 1 := mass_sum hr hm
  have htF : t ∈ F := Finset.mem_Icc.mpr ⟨by dsimp [t]; omega,le_rfl⟩
  have hrF : r ∈ F := Finset.mem_Icc.mpr ⟨le_rfl,by omega⟩
  let p := (μ : Measure ℕ).real {t}
  let p₀ := (μ : Measure ℕ).real {r}
  have hpt : 0 < p := hp t htF
  have hp₀ : 0 < p₀ := hp r hrF
  let δ := min (p₀/2) (min (p/2) (p^2/(32*((n:ℝ)+1))))
  have hδ : 0 < δ := lt_min (by positivity) (lt_min (by positivity) (by positivity))
  have hδ0 : δ ≤ p₀/2 := min_le_left _ _
  have hδ1 : δ ≤ p/2 := (min_le_right _ _).trans (min_le_left _ _)
  have hδ2 : δ ≤ p^2/(32*((n:ℝ)+1)) := (min_le_right _ _).trans (min_le_right _ _)
  have hlim : ∀ᶠ M : ℕ in atTop, ∀ R ∈ Finset.Icc 1 r,
      mass R M (t-R) (t-R) < δ := by
    rw [eventually_all_finset]
    intro R hR
    have hR' := (Finset.mem_Icc.mp hR).2
    have hne : t-R ≠ 0 := by dsimp [t]; omega
    have h := black_mass_pointwise_limit R (t-R) (t-R)
    rw [if_neg hne] at h
    exact h.eventually (Iio_mem_nhds hδ)
  obtain ⟨B,hB⟩ := eventually_atTop.mp hlim
  let C : Set (ProbabilityMeasure ℕ) := {q | ∃ (R M J : ℕ) (hR : 0 < R) (hM : R ≤ M),
    (R > r ∨ R+J ≠ t ∨ B ≤ M) ∧ q = law R M J hR hM}
  have hgap : ∀ q ∈ C, ∃ x ∈ F, δ ≤ |(q : Measure ℕ).real {x}-(μ : Measure ℕ).real {x}| := by
    rintro q ⟨R,M,J,hR,hM,houtside,rfl⟩
    let Q : Measure ℕ := law R M J hR hM
    by_contra! hnear
    have hRr : R ≤ r := by
      by_contra! hh
      have hz : Q.real {r} = 0 := by
        change (law R M J hR hM : Measure ℕ).real {r}=0
        rw [law_mass,if_neg (not_le.mpr hh)]
      have he := (abs_lt.mp (hnear r hrF)).1
      change -δ < Q.real {r}-p₀ at he
      rw [hz] at he
      linarith
    have htQ : p/2 < Q.real {t} := by
      have he := (abs_lt.mp (hnear t htF)).1
      change -δ < Q.real {t}-p at he
      linarith
    have htpos : 0 < Q.real {t} := by linarith
    have htop : t ≤ R+J := (law_positive_iff R M J hR hM t).1 htpos |>.2
    by_cases hlarge : t < R+J
    · have hy : 0 < t-R := by dsimp [t]; omega
      have hyJ : t-R < J := by omega
      have htail := larger_offset_tail_bound hR hM hy hyJ
      have hrel : (Q.real {t})^2 ≤ 4*Q.real {t-1}*Q.real {t+1} := by
        change ((law R M J hR hM : Measure ℕ).real {t})^2 ≤
          4*(law R M J hR hM : Measure ℕ).real {t-1}*(law R M J hR hM : Measure ℕ).real {t+1}
        rw [law_mass,law_mass,law_mass,if_pos (by omega : R≤t),if_pos (by omega : R≤t-1),
          if_pos (by omega : R≤t+1),show t-1-R=t-R-1 by omega,show t+1-R=t-R+1 by omega]
        exact htail
      have hprev : Q.real {t-1} ≤ 1 := measureReal_le_one
      have hle := mul_le_mul_of_nonneg_right hprev (show 0 ≤ Q.real {t+1} from measureReal_nonneg)
      have hsq : p^2/4 ≤ (Q.real {t})^2 := by
        nlinarith [mul_nonneg (sub_nonneg.mpr htQ.le) (show 0 ≤ Q.real {t}+p/2 by positivity)]
      have hspill : p^2/16 ≤ Q.real {t+1} := by nlinarith
      have hout : t+1 ∉ F := by
        intro h
        have := (Finset.mem_Icc.mp h).2
        dsimp [t] at *
        omega
      have hsum : (∑ x ∈ F, Q.real {x})+Q.real {t+1} ≤ 1 := by
        have hh := measureReal_le_one (μ := Q) (s := (↑(insert (t+1) F) : Set ℕ))
        rw [← sum_measureReal_singleton,Finset.sum_insert hout] at hh
        linarith
      have hdiff : ∑ x ∈ F, ((μ : Measure ℕ).real {x}-Q.real {x}) ≤ ((n:ℝ)+1)*δ := by
        calc
          _ ≤ ∑ x ∈ F, δ := Finset.sum_le_sum fun x hx ↦ by
            have h := (abs_lt.mp (hnear x hx)).1
            change -δ < Q.real {x}-(μ : Measure ℕ).real {x} at h
            linarith
          _ = _ := by
            have hcard : F.card = n+1 := by simp [F,Nat.card_Icc]; omega
            rw [Finset.sum_const,hcard,nsmul_eq_mul,Nat.cast_add,Nat.cast_one]
      rw [Finset.sum_sub_distrib,sum_measureReal_singleton,hF] at hdiff
      have he := (le_div_iff₀ (show 0 < 32*((n:ℝ)+1) by positivity)).mp hδ2
      nlinarith
    · have htop' : R+J=t := by omega
      have hMB : B ≤ M := by
        rcases houtside with h | h | h
        · omega
        · contradiction
        · exact h
      have hj : J=t-R := by omega
      have hsmall := hB M hMB R (Finset.mem_Icc.mpr ⟨by omega,hRr⟩)
      change (law R M J hR hM : Measure ℕ).real {t} > p/2 at htQ
      rw [law_mass,if_pos (by omega : R≤t),hj] at htQ
      linarith
  have htail := Lattice.uniform_finite_support_recovery μ s F hp hF C δ hδ hgap
  let T := {z : Fin (r+1) × Fin B × Fin (t+1) // 0 < z.1.val ∧ z.1.val ≤ z.2.1.val}
  let G := (Finset.univ : Finset T).image
    (fun z ↦ law z.val.1.val z.val.2.1.val z.val.2.2.val z.property.1 z.property.2)
  have hgrid := Lattice.finite_grid_recovery μ s F hp hF G
  filter_upwards [htail,hgrid] with ω ht hg
  filter_upwards [ht,hg] with k ht hg
  intro R M J hR hM hne
  by_cases he : R>r ∨ R+J≠t ∨ B≤M
  · exact ht _ ⟨R,M,J,hR,hM,he,rfl⟩
  · push Not at he
    obtain ⟨hr',hj',hm'⟩ := he
    apply hg
    · exact Finset.mem_image.mpr ⟨⟨(⟨R,by omega⟩,⟨M,by omega⟩,⟨J,by omega⟩),hR,hM⟩,Finset.mem_univ _,rfl⟩
    · by_contra! he
      exact hne (Lattice.finite_support_identifies_law μ _ F hF he).symm

end Asymptotics.NegHypergeometricCells
end
