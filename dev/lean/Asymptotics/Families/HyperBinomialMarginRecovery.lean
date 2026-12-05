module

public import Asymptotics.Families.HyperLargePopulationChart
public import Asymptotics.Lattice.ExactInterval
public import Asymptotics.Lattice.UniformCells
import Mathlib.Tactic

set_option linter.style.header false

public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped unitInterval
namespace Asymptotics.HyperBinomialMarginRecovery
open HyperLargePopulationChart

/-- At every finite urn with two margins strictly larger than the
putative binomial size d, the first adjacent mass ratio controls a
definite lower bound on leakage at the next cell. The bound is uniform
over all population sizes and margins, not a subsequential limit. -/
theorem larger_margin_leakage {K N D d : ℕ} (hK : d<K) (hD : d<D)
    (hN : K+D≤N) :
    let M := UnivariateML.Hypergeometric.mass K N D
    M d*(M 1/M 0)/((d:ℝ)+1)^4 ≤ M (d+1) := by
  let M := UnivariateML.Hypergeometric.mass K N D
  have hk : 0<(K:ℝ) := by exact_mod_cast (show 0<K by omega)
  have hD' : 0<(D:ℝ) := by exact_mod_cast (show 0<D by omega)
  have hN' : (K:ℝ)+D≤N := by exact_mod_cast hN
  have hd : 0≤(d:ℝ) := by positivity
  have hdK : (d:ℝ)+1≤K := by exact_mod_cast (show d+1≤K by omega)
  have hdD : (d:ℝ)+1≤D := by exact_mod_cast (show d+1≤D by omega)
  let L := (N:ℝ)-K-D+1
  let m := (K:ℝ)*D/L
  have hL : 1≤L := by dsimp [L]; linarith
  have hL0 : 0<L := zero_lt_one.trans_le hL
  have hm : 0<m := by dsimp [m]; positivity
  have e0 := poissonStep_actual hN (j:=0) (by omega) (by omega)
  have e0' : M 1/M 0=m := by
    simpa [M,m,L,poissonStep] using e0
  have ed := poissonStep_actual hN hD hK
  change ((d:ℝ)+1)*(M (d+1)/M d)=poissonStep m (K:ℝ)⁻¹ (D:ℝ)⁻¹ d at ed
  have hMd : 0<M d := (HypergeometricCells.mass_pos_iff _ _ _ _).mpr
    (by unfold UnivariateML.Hypergeometric.Compatible; omega)
  have hnum1 : 1/((d:ℝ)+1)≤1-(d:ℝ)*(K:ℝ)⁻¹ := by
    apply (div_le_iff₀ (by positivity : 0<(d:ℝ)+1)).mpr
    have h : (d:ℝ)*(d+1)≤(d:ℝ)*K := mul_le_mul_of_nonneg_left hdK hd
    field_simp [hk.ne']
    nlinarith
  have hnum2 : 1/((d:ℝ)+1)≤1-(d:ℝ)*(D:ℝ)⁻¹ := by
    apply (div_le_iff₀ (by positivity : 0<(d:ℝ)+1)).mpr
    have h : (d:ℝ)*(d+1)≤(d:ℝ)*D := mul_le_mul_of_nonneg_left hdD hd
    field_simp [hD'.ne']
    nlinarith
  have hden : 1+(d:ℝ)*m*(K:ℝ)⁻¹*(D:ℝ)⁻¹=1+(d:ℝ)/L := by
    dsimp [m]; field_simp [hk.ne',hD'.ne',hL0.ne']
  have hden' : 1+(d:ℝ)/L≤(d:ℝ)+1 := by
    have h := div_le_self hd hL
    linarith
  have hn : 0<1/((d:ℝ)+1) := by positivity
  have hprod : (1/((d:ℝ)+1))^2≤
      (1-(d:ℝ)*(K:ℝ)⁻¹)*(1-(d:ℝ)*(D:ℝ)⁻¹) := by
    rw [pow_two]
    exact mul_le_mul hnum1 hnum2 hn.le (hn.le.trans hnum1)
  have hs : m/((d:ℝ)+1)^3≤poissonStep m (K:ℝ)⁻¹ (D:ℝ)⁻¹ d := by
    unfold poissonStep
    rw [hden]
    calc
      _ = (m*(1/((d:ℝ)+1))^2)/((d:ℝ)+1) := by field_simp
      _ ≤ (m*(1/((d:ℝ)+1))^2)/(1+(d:ℝ)/L) :=
        div_le_div_of_nonneg_left (by positivity) (by positivity) hden'
      _ ≤ _ := by
        apply div_le_div_of_nonneg_right _ (by positivity)
        have h := mul_le_mul_of_nonneg_left hprod hm.le
        nlinarith
  rw [← ed] at hs
  have h := mul_le_mul_of_nonneg_right hs hMd.le
  change M d*(M 1/M 0)/((d:ℝ)+1)^4≤M (d+1)
  rw [e0']
  have he : ((d:ℝ)+1) * (M (d+1)/M d)*M d=((d:ℝ)+1)*M (d+1) := by
    field_simp [hMd.ne']
  rw [he] at h
  apply (div_le_iff₀ (show 0<((d:ℝ)+1)^4 by positivity)).mpr
  rw [show m/((d:ℝ)+1)^3*M d=(M d*m)/((d:ℝ)+1)^3 by ring] at h
  have h' := (div_le_iff₀ (show 0<((d:ℝ)+1)^3 by positivity)).mp h
  convert h' using 1 <;> ring

/-- Uniform finite-cell separation of all finite urns with incorrect
smaller margin from an interior binomial law. This excludes arbitrary
population growth and also the shifted-support urn configurations. -/
theorem wrong_margin_gap (d : ℕ) (hd : 0<d) (p : I) (hp : (p:ℝ)∈Ioo 0 1) :
    ∃ ε>0, ∀ N (K D : Fin (N+1)), min K.val D.val≠d →
      ∃ j≤d, ε≤|((HypergeometricCells.law N K D:ProbabilityMeasure ℕ):Measure ℕ).real {j}-
        (binomial d p).real {j}| := by
  let w (j : ℕ) := (binomial d p).real {j}
  have hw (j : ℕ) (hj : j≤d) : 0<w j := by
    unfold w
    rw [binomial_real_singleton]
    exact mul_pos (mul_pos (by exact_mod_cast Nat.choose_pos hj)
      (pow_pos hp.1 _)) (pow_pos (sub_pos.mpr hp.2) _)
  let ε := min (w 0/2) (min (w 1/2) (min (w d/2) (w 1*w d/(8*((d:ℝ)+1)^5))))
  have he : 0<ε := lt_min (half_pos (hw 0 (by omega))) (lt_min (half_pos (hw 1 hd))
    (lt_min (half_pos (hw d le_rfl)) (by positivity [hw 1 hd,hw d le_rfl])))
  refine ⟨ε,he,?_⟩
  intro N K D hwrong
  let q (j : ℕ) := (HypergeometricCells.law N K D:Measure ℕ).real {j}
  have h0 : ε≤w 0/2 := min_le_left _ _
  have h1 : ε≤w 1/2 := (min_le_right _ _).trans (min_le_left _ _)
  have h2 : ε≤w d/2 := (min_le_right _ _).trans ((min_le_right _ _).trans (min_le_left _ _))
  have h3 : ε≤w 1*w d/(8*((d:ℝ)+1)^5) :=
    (min_le_right _ _).trans ((min_le_right _ _).trans (min_le_right _ _))
  by_contra! h
  have hclose (j : ℕ) (hj : j≤d) : |q j-w j|<ε := h j hj
  have hq0 : 0<q 0 := by linarith [(abs_lt.mp (hclose 0 (by omega))).1,hw 0 (by omega)]
  have hq1 : w 1/2<q 1 := by linarith [(abs_lt.mp (hclose 1 hd)).1]
  have hqd : w d/2<q d := by linarith [(abs_lt.mp (hclose d le_rfl)).1]
  have hN : K.val+D.val≤N := by
    have hh : UnivariateML.Hypergeometric.Compatible K.val N D.val 0 :=
      (HypergeometricCells.mass_pos_iff _ _ _ _).mp (by simpa only [q,HypergeometricCells.law_mass] using hq0)
    unfold UnivariateML.Hypergeometric.Compatible at hh
    omega
  have hD : d<D.val := by
    have hh : UnivariateML.Hypergeometric.Compatible K.val N D.val d :=
      (HypergeometricCells.mass_pos_iff _ _ _ _).mp
      (by simpa only [q,HypergeometricCells.law_mass] using (half_pos (hw d le_rfl)).trans hqd)
    unfold UnivariateML.Hypergeometric.Compatible at hh
    omega
  have hK : d<K.val := by
    have hh : UnivariateML.Hypergeometric.Compatible K.val N D.val d :=
      (HypergeometricCells.mass_pos_iff _ _ _ _).mp
      (by simpa only [q,HypergeometricCells.law_mass] using (half_pos (hw d le_rfl)).trans hqd)
    unfold UnivariateML.Hypergeometric.Compatible at hh
    omega
  have hLeak := larger_margin_leakage hK hD hN
  change UnivariateML.Hypergeometric.mass K.val N D.val d*
    (UnivariateML.Hypergeometric.mass K.val N D.val 1/
      UnivariateML.Hypergeometric.mass K.val N D.val 0)/((d:ℝ)+1)^4≤
      UnivariateML.Hypergeometric.mass K.val N D.val (d+1) at hLeak
  have hLeak' : q d*(q 1/q 0)/((d:ℝ)+1)^4≤q (d+1) := by
    simpa only [q,HypergeometricCells.law_mass] using hLeak
  have hq0le : q 0≤1 := measureReal_le_one
  have hq1pos : 0≤q 1 := ((half_pos (hw 1 hd)).trans hq1).le
  have hq1le : q 1≤q 1/q 0 := (le_div_iff₀ hq0).mpr (by
    have hh := mul_le_mul_of_nonneg_left hq0le hq1pos
    simpa using hh)
  have hLo : w 1*w d/(4*((d:ℝ)+1)^4)≤q (d+1) := by
    apply le_trans _ hLeak'
    rw [show w 1*w d/(4*((d:ℝ)+1)^4)=(w d/2*(w 1/2))/((d:ℝ)+1)^4 by field_simp <;> ring]
    apply div_le_div_of_nonneg_right _ (by positivity)
    exact mul_le_mul hqd.le (hq1.le.trans hq1le) (half_pos (hw 1 hd)).le (by linarith [hw d le_rfl])
  let F := Finset.range (d+1)
  have hF : ∑ j∈F,w j=1 := by
    unfold F w
    rw [sum_measureReal_singleton]
    have hs : (↑(Finset.range (d+1)) : Set ℕ) = Set.Iic d := by ext j; simp
    rw [hs]
    exact Lattice.binomial_support_real d p
  have hsum : ∑ j∈F,q j + q (d+1)≤1 := by
    have hh : (HypergeometricCells.law N K D:Measure ℕ).real (↑(insert (d+1) F):Set ℕ)≤1 := measureReal_le_one
    rw [← sum_measureReal_singleton,Finset.sum_insert (by simp [F])] at hh
    simpa only [q,add_comm] using hh
  have hUp : q (d+1)≤((d:ℝ)+1)*ε := by
    have hh : ∑ j∈F,w j - ∑ j∈F,q j≤((d:ℝ)+1)*ε := by
      rw [← Finset.sum_sub_distrib]
      have hS := Finset.sum_le_sum (s:=F) (fun j hj ↦
        (show w j-q j≤ε by
          have hj' : j≤d := by simpa [F] using hj
          linarith [(abs_lt.mp (hclose j hj')).1]))
      simpa [F,nsmul_eq_mul] using hS
    linarith
  have hBound := mul_le_mul_of_nonneg_left h3 (show 0≤(d:ℝ)+1 by positivity)
  have heq : ((d:ℝ)+1)*(w 1*w d/(8*((d:ℝ)+1)^5)) =
      w 1*w d/(8*((d:ℝ)+1)^4) := by field_simp <;> ring
  rw [heq] at hBound
  have hpos : 0<w 1*w d/(8*((d:ℝ)+1)^4) := by positivity [hw 1 hd,hw d le_rfl]
  have hEq : w 1*w d/(4*((d:ℝ)+1)^4)=2*(w 1*w d/(8*((d:ℝ)+1)^4)) := by field_simp <;> ring
  linarith

/-- Incorrect finite margins are eventually strictly worse than the binomial truth. -/
theorem wrong_margin_excluded {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (d : ℕ) (hd : 0<d) (p : I) (hp : (p:ℝ)∈Ioo 0 1)
    (s : IIDSample P (binomial d p)) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∀ N (K D : Fin (N+1)), min K.val D.val≠d →
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w) (HypergeometricCells.law N K D) <
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)
        (⟨binomial d p,inferInstance⟩ : ProbabilityMeasure ℕ) := by
  let truth : ProbabilityMeasure ℕ := ⟨binomial d p,inferInstance⟩
  let F := Finset.Iic d
  let C : Set (ProbabilityMeasure ℕ) :=
    {z | ∃ (N : ℕ) (K D : Fin (N+1)), min K.val D.val≠d ∧ z = HypergeometricCells.law N K D}
  have hpos : ∀ j ∈ F, 0 < (truth : Measure ℕ).real {j} := by
    intro j hj
    change 0 < (binomial d p).real {j}
    rw [binomial_real_singleton]
    exact mul_pos (mul_pos (by exact_mod_cast Nat.choose_pos (Finset.mem_Iic.mp hj))
      (pow_pos hp.1 _)) (pow_pos (sub_pos.mpr hp.2) _)
  have hF : (truth : Measure ℕ).real F = 1 := by
    simpa [F,truth] using Lattice.binomial_support_real d p
  obtain ⟨ε,hε,hgap⟩ := wrong_margin_gap d hd p hp
  have hC : ∀ q∈C, ∃ a∈F, ε≤|(q : Measure ℕ).real {a}-(truth : Measure ℕ).real {a}| := by
    intro q hq
    obtain ⟨N,K,D,hwrong,rfl⟩ := hq
    obtain ⟨j,hj,hδ⟩ := hgap N K D hwrong
    exact ⟨j,Finset.mem_Iic.mpr hj,hδ⟩
  have hh := Lattice.uniform_finite_support_recovery truth s F hpos hF C ε hε hC
  filter_upwards [hh] with w hw
  filter_upwards [hw] with n hn
  intro N K D hwrong
  exact hn _ ⟨N,K,D,hwrong,rfl⟩

end Asymptotics.HyperBinomialMarginRecovery
end
