module
public import Asymptotics.Families.Twopiece3UniformCounts
public import Asymptotics.Edge.General
public import Asymptotics.Endpoint.GPDJointLimit
public import Asymptotics.Endpoint.PowerBetaGaussian
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.HalfEdgeCountLower
open Twopiece3UniformCounts
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {ν : Measure ℝ} [IsProbabilityMeasure ν]

/-- Additive empirical count allowance, uniform all the way down to
the first contact, for every edge law of exponent one. -/
theorem count_lower {c M : ℝ} (edge : Edge.EdgeLaw ν c 1) (hM : 0<M) (hMc : M<c)
    (s : IIDSample P ν) :
    ∃ δ>0,∃ C>0,∀ {n : ℕ},0<n→∀ {B : ℝ},0<B→
      P {ω | ∃ w∈Ioo (0:ℝ) δ,count s n (Iic w) ω<M*(n:ℝ)*w-B}
        ≤ENNReal.ofReal (C/B) := by
  obtain ⟨L,hML,hLc⟩ := exists_between hMc
  obtain ⟨K,hMK,hKL⟩ := exists_between hML
  have hL : 0<L := hM.trans hML
  have hK : 0<K := hM.trans hMK
  have htail := edge.tail
  simp only [rpow_one] at htail
  have hnear := htail.eventually (Ioi_mem_nhds hLc)
  obtain ⟨δ,hδ,hδ'⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp hnear
  obtain ⟨q,hq,hq'⟩ := exists_between (show (1:ℝ)<K/M from (lt_div_iff₀ hM).mpr (by simpa using hMK))
  have hq0 : 0<q := zero_lt_one.trans hq
  have hqM : M*q<K := by have := (lt_div_iff₀ hM).mp hq'; nlinarith
  let ρ := K/L
  have hρ : ρ<1 := (div_lt_one hL).mpr hKL
  have hρ0 : 0<ρ := div_pos hK hL
  let C₀ := M/(L*(1-ρ)^2)
  have hC₀ : 0<C₀ := by unfold C₀; positivity [sub_pos.mpr hρ]
  let C := C₀/(1-q⁻¹)
  have hqinv : q⁻¹<1 := inv_lt_one_of_one_lt₀ hq
  refine ⟨δ,hδ,C,div_pos hC₀ (sub_pos.mpr hqinv),?_⟩
  intro n hn B hB
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  let t (k : ℕ) := (B/M)*q^k/(n:ℝ)
  have ht (k : ℕ) : 0<t k := by dsimp [t]; positivity
  let Bad (k : ℕ) := {ω | t k<δ ∧ count s n (Iic (t k)) ω<K*(n:ℝ)*t k}
  have hbad (k : ℕ) : P (Bad k)≤ENNReal.ofReal (C₀/B)*(ENNReal.ofReal q⁻¹)^k := by
    by_cases hk : t k<δ
    · have hl := (lt_div_iff₀ (ht k)).mp (hδ' ⟨ht k,hk⟩)
      have hp : 0<ν.real (Iic (t k)) := (mul_pos hL (ht k)).trans hl
      have hcount : P {ω | count s n (Iic (t k)) ω<ρ*((n:ℝ)*ν.real (Iic (t k)))}≤
          ENNReal.ofReal ((1/(1-ρ)^2)/((n:ℝ)*ν.real (Iic (t k)))) :=
        count_lower_tail_general s hn measurableSet_Iic hp hρ
      have hsub : Bad k⊆{ω | count s n (Iic (t k)) ω<ρ*((n:ℝ)*ν.real (Iic (t k)))} := by
        intro ω hω
        have h := mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_left hl.le hn'.le) hρ0.le
        have he : ρ*((n:ℝ)*(L*t k))=K*(n:ℝ)*t k := by unfold ρ; field_simp [hL.ne']
        rw [he] at h
        exact hω.2.trans_le h
      refine (measure_mono hsub).trans (hcount.trans ?_)
      rw [← ENNReal.ofReal_pow (by positivity : 0≤q⁻¹),← ENNReal.ofReal_mul (by positivity : 0≤C₀/B)]
      apply ENNReal.ofReal_le_ofReal
      calc
        _ ≤ (1/(1-ρ)^2)/((n:ℝ)*(L*t k)) := div_le_div_of_nonneg_left (by positivity)
          (by positivity) (mul_le_mul_of_nonneg_left hl.le hn'.le)
        _ = _ := by
          unfold C₀ t
          rw [inv_pow]
          field_simp [hM.ne',hL.ne',hB.ne',hn'.ne',pow_ne_zero _ hq0.ne',sub_ne_zero.mpr (ne_of_gt hρ)]
          <;> ring
    · have he : Bad k=∅ := by ext ω; simp [Bad,hk]
      simp [he]
  have hunion : P (⋃ k,Bad k)≤ENNReal.ofReal (C/B) := calc
    _ ≤ ∑' k,P (Bad k) := measure_iUnion_le _
    _ ≤ ∑' k,ENNReal.ofReal (C₀/B)*(ENNReal.ofReal q⁻¹)^k := tsum_le_tsum hbad
    _ = _ := by
      rw [ENNReal.tsum_mul_left,ENNReal.tsum_geometric,
        ← ENNReal.ofReal_one,← ENNReal.ofReal_sub 1 (by positivity : 0≤q⁻¹),
        ← ENNReal.ofReal_inv_of_pos (sub_pos.mpr hqinv),← ENNReal.ofReal_mul (by positivity : 0≤C₀/B)]
      congr 1
      dsimp [C]
      ring
  refine (measure_mono ?_).trans hunion
  rintro ω ⟨w,hw,hwbad⟩
  have hsmall : B≤M*(n:ℝ)*w := by linarith [count_nonneg s n (Iic w) ω]
  have hrat : 1≤(n:ℝ)*w/(B/M) := by
    apply (le_div_iff₀ (div_pos hB hM)).mpr
    have h := (div_le_iff₀ hM).mpr (show B≤(n:ℝ)*w*M by linarith)
    linarith
  obtain ⟨k,hk,hk'⟩ := exists_nat_pow_near hrat hq
  have htk : t k≤w := by
    dsimp [t]
    have hh := (le_div_iff₀ (div_pos hB hM)).mp hk
    apply (div_le_iff₀ hn').mpr
    nlinarith
  have htk' : w<q*t k := by
    dsimp [t]
    have hh := (div_lt_iff₀ (div_pos hB hM)).mp hk'
    rw [pow_succ] at hh
    rw [← mul_div_assoc]
    apply (lt_div_iff₀ hn').mpr
    nlinarith
  have hmono := count_mono s n (Iic_subset_Iic.mpr htk) ω
  refine mem_iUnion.mpr ⟨k,htk.trans_lt hw.2,?_⟩
  calc
    _ ≤ count s n (Iic w) ω := hmono
    _ < M*(n:ℝ)*w-B := hwbad
    _ ≤ M*(n:ℝ)*(q*t k) := by
      linarith [mul_le_mul_of_nonneg_left htk'.le (show 0≤M*(n:ℝ) by positivity)]
    _ ≤ K*(n:ℝ)*t k := by nlinarith [mul_le_mul_of_nonneg_right hqM.le (show 0≤(n:ℝ)*t k by positivity)]

#print axioms count_lower
end Asymptotics.HalfEdgeCountLower
end
