module

public import Asymptotics.Lattice.CountLaw
public import Asymptotics.Lattice.Leakage
public import UnivariateML.Family.Discrete2
import all UnivariateML.Family.Discrete2
import Mathlib.Topology.Algebra.InfiniteSum.NatInt
import Asymptotics.Basic.Empirical

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.DiscreteLaplaceAtoms

noncomputable def weight (b : ℝ) (j : ℤ) : ℝ := b^j.natAbs

theorem weight_summable {b : ℝ} (hb : b ∈ Ioo 0 1) : Summable (weight b) := by
  rw [summable_int_iff_summable_nat_and_neg]
  constructor <;> simpa [weight] using summable_geometric_of_lt_one hb.1.le hb.2

theorem weight_sum {b : ℝ} (hb : b ∈ Ioo 0 1) :
    ∑' j : ℤ, weight b j = (1+b)/(1-b) := by
  have he : Function.Even (weight b) := by intro j; simp [weight]
  rw [tsum_int_eq_zero_add_two_mul_tsum_pnat he (weight_summable hb)]
  have hsum : (∑' n : ℕ+, weight b n) = b/(1-b) := by
    have he : (∑' n : ℕ+, weight b n) = ∑' n : ℕ+, (fun k : ℕ ↦ b^k) n := by
      apply tsum_congr
      intro n
      simp [weight]
    rw [he, tsum_pnat_eq_tsum_succ]
    simp only [pow_succ, tsum_mul_right,
      tsum_geometric_of_lt_one hb.1.le hb.2]
    ring
  rw [hsum]
  simp [weight]
  field_simp [sub_ne_zero.mpr hb.2.ne']
  ring

noncomputable def centeredLaw (b : ℝ) (hb : b ∈ Ioo 0 1) : ProbabilityMeasure ℤ :=
  Lattice.weightLaw (weight b) (fun j ↦ pow_nonneg hb.1.le _) (weight_summable hb)
    (by rw [weight_sum hb]; exact div_pos (by linarith [hb.1]) (sub_pos.mpr hb.2))

noncomputable def law (μ : ℤ) (b : ℝ) (hb : b ∈ Ioo 0 1) : ProbabilityMeasure ℤ :=
  (centeredLaw b hb).map (fun j ↦ j+μ)

theorem law_mass (μ j : ℤ) (b : ℝ) (hb : b ∈ Ioo 0 1) :
    (law μ b hb : Measure ℤ).real {j} = ((1-b)/(1+b))*b^(j-μ).natAbs := by
  unfold law
  rw [ProbabilityMeasure.toMeasure_map, map_measureReal_apply (by fun_prop)
    (measurableSet_singleton j)]
  rw [show (fun i : ℤ ↦ i+μ) ⁻¹' {j} = {j-μ} by ext i; simp only [mem_preimage,mem_singleton_iff]; omega]
  have he : (centeredLaw b hb : Measure ℤ).real {j-μ} =
      weight b (j-μ) / ∑' k : ℤ, weight b k := Lattice.weightLaw_mass _ _ _ _ _
  rw [he,weight_sum hb]
  unfold weight
  field_simp [sub_ne_zero.mpr hb.2.ne', show 1+b ≠ 0 by linarith [hb.1]]

/-- The exact leakage from the point mass at the integer location is
2b/(1+b), with inverse q/(2-q). -/
theorem atom_leakage_chart (μ : ℤ) {q : ℝ} (hq : q ∈ Ioo 0 1) :
    ∃ b, ∃ hb : b ∈ Ioo 0 1, (law μ b hb : Measure ℤ).real {μ} = 1-q := by
  let b := q/(2-q)
  have hp : 0 < 2-q := by linarith [hq.2]
  have hb : b ∈ Ioo 0 1 := ⟨div_pos hq.1 hp,(div_lt_one hp).2 (by linarith [hq.2])⟩
  refine ⟨b,hb,?_⟩
  rw [law_mass]
  simp only [sub_self,Int.natAbs_zero,pow_zero,mul_one]
  unfold b
  field_simp [hp.ne', show 1+q/(2-q) ≠ 0 by positivity [hq.1,hp]]
  ring

theorem law_reflection (μ : ℤ) (b : ℝ) (hb : b ∈ Ioo 0 1) :
    (law μ b hb : Measure ℤ).map (fun x ↦ 2*μ-x) = (law μ b hb : Measure ℤ) := by
  apply Measure.ext_of_measureReal_singleton
  intro j
  rw [map_measureReal_apply (by fun_prop) (measurableSet_singleton j)]
  rw [show (fun x : ℤ ↦ 2*μ-x) ⁻¹' {j} = {2*μ-j} by
    ext x
    simp only [mem_preimage,mem_singleton_iff]
    omega]
  rw [law_mass,law_mass]
  rw [show 2*μ-j-μ = -(j-μ) by omega,Int.natAbs_neg]

/-- Strict crossing, at every positive interior scale, rather than just
the small-scale regime where the central atom exceeds one half. -/
theorem strict_crossing (μ : ℤ) (b : ℝ) (hb : b ∈ Ioo 0 1) :
    1/2 < (law μ b hb : Measure ℤ).real (Iic μ) ∧
    1/2 < (law μ b hb : Measure ℤ).real (Ici μ) := by
  let ν : Measure ℤ := law μ b hb
  have href : ν.real (Iio μ) = ν.real (Ioi μ) := by
    have h := law_reflection μ b hb
    have he : (fun x : ℤ ↦ 2*μ-x) ⁻¹' Iio μ = Ioi μ := by
      ext x
      simp only [mem_preimage,mem_Iio,mem_Ioi]
      omega
    calc
      ν.real (Iio μ) = (ν.map (fun x ↦ 2*μ-x)).real (Iio μ) := by rw [h]
      _ = ν.real (Ioi μ) := by rw [map_measureReal_apply (by fun_prop) measurableSet_Iio,he]
  have hc : ν.real {μ} > 0 := by
    rw [law_mass]
    positivity [hb.1,hb.2]
  have hsplit : ν.real (Iic μ) = ν.real (Iio μ)+ν.real {μ} := by
    rw [← measureReal_union (by
      rw [Set.disjoint_left]
      intro x hx hy
      simp at hy
      subst x
      exact (lt_irrefl μ) hx) (measurableSet_singleton μ)]
    congr 1
    ext x
    simp only [mem_Iic,mem_union,mem_Iio,mem_singleton_iff]
    omega
  have hL : ν.real (Iic μ) = 1-ν.real (Ioi μ) := by
    rw [← probReal_compl_eq_one_sub measurableSet_Ioi,compl_Ioi]
  have hR : ν.real (Ici μ) = 1-ν.real (Iio μ) := by
    rw [← probReal_compl_eq_one_sub measurableSet_Iio,compl_Iio]
  exact ⟨by linarith,by linarith⟩

/-- The integer median is eventually exactly the true location, uniformly
over every alternative integer location. -/
theorem location_exact {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (μ : ℤ) (b : ℝ) (hb : b ∈ Ioo 0 1)
    (s : IIDSample P (law μ b hb : Measure ℤ)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ v : ℤ, v ≠ μ →
      UnivariateML.DiscreteLaplace.deviation (fun i : Fin n ↦ s.obs i ω) μ <
      UnivariateML.DiscreteLaplace.deviation (fun i : Fin n ↦ s.obs i ω) v := by
  let fL : ℤ → ℝ := (Iic μ).indicator (fun _ ↦ 1)
  let fR : ℤ → ℝ := (Ici μ).indicator (fun _ ↦ 1)
  have hiL : Integrable fL (law μ b hb : Measure ℤ) := (integrable_const 1).indicator measurableSet_Iic
  have hiR : Integrable fR (law μ b hb : Measure ℤ) := (integrable_const 1).indicator measurableSet_Ici
  have hL := s.empiricalMean_tendsto_ae (measurable_const.indicator measurableSet_Iic) hiL
  have hR := s.empiricalMean_tendsto_ae (measurable_const.indicator measurableSet_Ici) hiR
  have hmL : (∫ x, fL x ∂(law μ b hb : Measure ℤ)) = (law μ b hb : Measure ℤ).real (Iic μ) := by
    simp [fL,integral_indicator measurableSet_Iic,integral_const,measureReal_def]
  have hmR : (∫ x, fR x ∂(law μ b hb : Measure ℤ)) = (law μ b hb : Measure ℤ).real (Ici μ) := by
    simp [fR,integral_indicator measurableSet_Ici,integral_const,measureReal_def]
  rw [hmL] at hL
  rw [hmR] at hR
  have hcross := strict_crossing μ b hb
  filter_upwards [hL,hR] with ω hωL hωR
  filter_upwards [hωL.eventually (Ioi_mem_nhds hcross.1),
    hωR.eventually (Ioi_mem_nhds hcross.2),eventually_gt_atTop (0:ℕ)] with n hnL hnR hn
  have hnR' : 0 < (n:ℝ) := by exact_mod_cast hn
  have hsum (f : ℤ → ℝ) (hf : 1/2 < empiricalMean s f n ω) :
      (n:ℝ)/2 < ∑ i : Fin n, f (s.obs i ω) := by
    unfold empiricalMean at hf
    rw [smul_eq_mul, ← div_eq_inv_mul] at hf
    have h := (lt_div_iff₀ hnR').mp hf
    rw [show (1/2:ℝ)*n = n/2 by ring] at h
    rw [← Fin.sum_univ_eq_sum_range (f := fun i : ℕ ↦ f (s.obs i ω))] at h
    exact h
  have hsumL := hsum fL hnL
  have hsumR := hsum fR hnR
  intro v hv
  unfold UnivariateML.DiscreteLaplace.deviation UnivariateML.Laplace.meanAbsDev
  apply (div_lt_div_iff_of_pos_right hnR').2
  rcases lt_or_gt_of_ne hv with hl | hr
  · have hgap : 0 < (μ:ℝ)-v := by exact_mod_cast sub_pos.mpr hl
    have hpoint (x : ℤ) : ((μ:ℝ)-v)*(2*fR x-1) ≤
        |(x:ℝ)-v|-|(x:ℝ)-μ| := by
      by_cases h : μ ≤ x
      · have h1 : 0 ≤ (x:ℝ)-μ := by exact_mod_cast sub_nonneg.mpr h
        have h2 : 0 ≤ (x:ℝ)-v := by exact_mod_cast sub_nonneg.mpr (hl.le.trans h)
        simp [fR,h,abs_of_nonneg h1,abs_of_nonneg h2]
        ring_nf
        linarith
      · simp [fR,h]
        have ht := abs_add_le ((x:ℝ)-v) ((v:ℝ)-μ)
        rw [abs_of_neg (by linarith : (v:ℝ)-μ < 0)] at ht
        rw [show (x:ℝ)-v+(v-μ)=x-μ by ring] at ht
        linarith
    have hineq := Finset.sum_le_sum (fun (i : Fin n) (_ : i ∈ Finset.univ) ↦ hpoint (s.obs i ω))
    rw [Finset.sum_sub_distrib] at hineq
    simp only [← Finset.mul_sum,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,
      Fintype.card_fin,nsmul_eq_mul,mul_one] at hineq
    have hpos : 0 < ((μ:ℝ)-v)*(2*(∑ i : Fin n, fR (s.obs i ω)) - n) :=
      mul_pos hgap (by linarith)
    linarith
  · have hgap : 0 < (v:ℝ)-μ := by exact_mod_cast sub_pos.mpr hr
    have hpoint (x : ℤ) : ((v:ℝ)-μ)*(2*fL x-1) ≤
        |(x:ℝ)-v|-|(x:ℝ)-μ| := by
      by_cases h : x ≤ μ
      · have h1 : (x:ℝ)-μ ≤ 0 := by exact_mod_cast sub_nonpos.mpr h
        have h2 : (x:ℝ)-v ≤ 0 := by exact_mod_cast sub_nonpos.mpr (h.trans hr.le)
        simp [fL,h,abs_of_nonpos h1,abs_of_nonpos h2]
        ring_nf
        linarith
      · simp [fL,h]
        have ht := abs_add_le ((x:ℝ)-v) ((v:ℝ)-μ)
        rw [abs_of_pos hgap] at ht
        rw [show (x:ℝ)-v+(v-μ)=x-μ by ring] at ht
        linarith
    have hineq := Finset.sum_le_sum (fun (i : Fin n) (_ : i ∈ Finset.univ) ↦ hpoint (s.obs i ω))
    rw [Finset.sum_sub_distrib] at hineq
    simp only [← Finset.mul_sum,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,
      Fintype.card_fin,nsmul_eq_mul,mul_one] at hineq
    have hpos : 0 < ((v:ℝ)-μ)*(2*(∑ i : Fin n, fL (s.obs i ω)) - n) :=
      mul_pos hgap (by linarith)
    linarith

/-- Held-scale likelihood location recovery, in the actual discrete-Laplace
likelihood rather than a surrogate median estimator. -/
theorem heldScale_exact {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (μ : ℤ) (b : ℝ) (hb : b ∈ Ioo 0 1)
    (s : IIDSample P (law μ b hb : Measure ℤ)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop,
      ∀ v : ℤ, IsMaxOn (fun t ↦ UnivariateML.DiscreteLaplace.logLik
        (UnivariateML.DiscreteLaplace.deviation (fun i : Fin n ↦ s.obs i ω) t) b)
        univ v ↔ v = μ := by
  filter_upwards [location_exact μ b hb s] with ω hw
  filter_upwards [hw] with n hn
  intro v
  constructor
  · intro h
    by_contra hne
    have hh := h (mem_univ μ)
    exact (not_le_of_gt (hn v hne)) ((UnivariateML.DiscreteLaplace.scale_order hb).mp hh)
  · rintro rfl t _
    apply (UnivariateML.DiscreteLaplace.scale_order hb).mpr
    by_cases ht : t = v
    · rw [ht]
    · exact (hn t ht).le

end Asymptotics.DiscreteLaplaceAtoms
end
