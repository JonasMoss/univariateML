module
public import Asymptotics.Families.Twopiece2MovingUniformPeel

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece3FreeUniformSidePeel
open Threshold Twopiece2HeldUniformPeel Twopiece2MovingUniformPeel

theorem fine_lower_tail (right : Bool) {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ ρ : ℝ} (hρ : 0<ρ)
    (sample : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) {n : ℕ} (hn : 0<n)
    {v : ℝ} (hv : 0<v) :
    P {w | sideSum right sample n v w < 19/20*((n:ℝ)/(2*(v+1)))}≤ENNReal.ofReal (800*(v+1)/n) := by
  obtain ⟨hL,hm,hV⟩ := sideSum_moments right hρ sample n (by linarith : 0<v)
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hv' : 0<v+1 := by linarith
  let c := (n:ℝ)/(40*(v+1))
  have hc : 0<c := by dsimp [c]; positivity
  have h := meas_ge_le_variance_div_sq hL hc
  rw [hm] at h
  refine (measure_mono (t:={w | c≤|sideSum right sample n v w-(n:ℝ)/(2*(v+1))|}) ?_).trans
    (h.trans (ENNReal.ofReal_le_ofReal ?_))
  · intro w hw
    have h1 : c<sideSum right sample n v w*(-1)+(n:ℝ)/(2*(v+1)) := by
      change sideSum right sample n v w<19/20*((n:ℝ)/(2*(v+1))) at hw
      have he : (n:ℝ)/(2*(v+1))=20*c := by dsimp [c]; field_simp [hv'.ne']; norm_num
      linarith
    exact h1.le.trans (by rw [show sideSum right sample n v w*(-1)+(n:ℝ)/(2*(v+1))=
      -(sideSum right sample n v w-(n:ℝ)/(2*(v+1))) by ring]; exact neg_le_abs _)
  · calc
      _ ≤ ((n:ℝ)/(2*(v+1)))/c^2 := div_le_div_of_nonneg_right hV (sq_nonneg _)
      _ = _ := by dsimp [c]; field_simp [hn'.ne',hv'.ne']; ring


/-- Geometric peeling gives a relative lower bound simultaneously
for every shape between twenty and n/B. Its failure probability is O(1/B),
uniformly over sample sizes. -/
theorem fine_relative_lower (right : Bool) {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ ρ : ℝ} (hρ : 0<ρ)
    (sample : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) {n : ℕ} (hn : 0<n)
    {B : ℝ} (hB : 0<B) :
    P {w | ∃ v : ℝ, 20≤v ∧ v≤(n:ℝ)/B ∧
      sideSum right sample n v w < 21/50*((n:ℝ)/v)}≤ENNReal.ofReal (32000/B) := by
  let vk (k : ℕ) := (n:ℝ)/(B*(20/19:ℝ)^k)
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  let Bad (k : ℕ) : Set Ω := {w | 20≤vk k ∧
    sideSum right sample n (vk k) w < 19/20*((n:ℝ)/(2*(vk k+1)))}
  have hbad (k : ℕ) : P (Bad k)≤ENNReal.ofReal (1600/B)*((19/20:ℝ≥0∞))^k := by
    by_cases h : 20≤vk k
    · have hsub : Bad k⊆{w | sideSum right sample n (vk k) w < 19/20*((n:ℝ)/(2*(vk k+1)))} :=
        fun w hw ↦ hw.2
      refine (measure_mono hsub).trans ((fine_lower_tail right hρ sample hn (by linarith : 0<vk k)).trans ?_)
      have hp : 0<(20/19:ℝ)^k := by positivity
      have he : 1600/B*(19/20:ℝ)^k=1600/(B*(20/19:ℝ)^k) := by
        rw [show (19/20:ℝ)=(20/19:ℝ)⁻¹ by norm_num,inv_pow]
        field_simp [hB.ne',hp.ne']
      rw [show (19/20:ℝ≥0∞)=ENNReal.ofReal (19/20:ℝ) by
        rw [ENNReal.ofReal_div_of_pos (by norm_num)]; norm_num,
        ← ENNReal.ofReal_pow (by norm_num : 0≤(19/20:ℝ)),
        ← ENNReal.ofReal_mul (by positivity : 0≤1600/B),he]
      apply ENNReal.ofReal_le_ofReal
      calc
        _ ≤ 1600*vk k/n := div_le_div_of_nonneg_right (by linarith) hn'.le
        _ = _ := by dsimp [vk]; field_simp [hn'.ne',hB.ne',hp.ne']
    · have he : Bad k=∅ := by ext w; simp [Bad,h]
      simp [he]
  have hunion : P (⋃ k, Bad k)≤ENNReal.ofReal (32000/B) := calc
    _ ≤ ∑' k,P (Bad k) := measure_iUnion_le _
    _ ≤ ∑' k,ENNReal.ofReal (1600/B)*((19/20:ℝ≥0∞))^k := tsum_le_tsum hbad
    _ = _ := by
      rw [ENNReal.tsum_mul_left,ENNReal.tsum_geometric]
      have he : (1-(19/20:ℝ≥0∞))⁻¹=20 := by
        rw [show (19/20:ℝ≥0∞)=ENNReal.ofReal (19/20:ℝ) by rw [ENNReal.ofReal_div_of_pos (by norm_num)]; norm_num,
          ← ENNReal.ofReal_one,← ENNReal.ofReal_sub _ (by norm_num : (0:ℝ)≤19/20),← ENNReal.ofReal_inv_of_pos (by norm_num : (0:ℝ)<1-19/20)]
        norm_num
      rw [he,← ENNReal.ofReal_ofNat,← ENNReal.ofReal_mul (by positivity : 0≤1600/B)]
      congr 1
      ring
  refine (measure_mono_ae ?_).trans hunion
  have hobs (i : ℕ) : ∀ᵐ w ∂P, sample.obs i w∈Ioo (μ-ρ) (μ+ρ) :=
    ((sample.law i).ae_iff (measurableSet_Ioo.mem : Measurable (fun x : ℝ ↦ x∈Ioo (μ-ρ) (μ+ρ)))).mpr
      (uniform_support hρ)
  filter_upwards [ae_all_iff.mpr hobs] with w hw
  rintro ⟨v,hv,hv',hS⟩
  have hvp : 0<v := (by norm_num : (0:ℝ)<20).trans_le hv
  have hratio : 1≤(n:ℝ)/(B*v) := (le_div_iff₀ (mul_pos hB hvp)).2 (by
    have h := (le_div_iff₀ hB).mp hv'
    nlinarith)
  obtain ⟨k,hk,hk'⟩ := exists_nat_pow_near hratio (by norm_num : (1:ℝ)<20/19)
  have hpow : 0<(20/19:ℝ)^k := by positivity
  have hkv : v≤vk k := by
    dsimp [vk]
    apply (le_div_iff₀ (mul_pos hB hpow)).2
    have hh := (le_div_iff₀ (mul_pos hB hvp)).mp hk
    nlinarith only [hh]
  have hkv' : vk k<(20/19)*v := by
    dsimp [vk]
    apply (div_lt_iff₀ (mul_pos hB hpow)).2
    have hh := (div_lt_iff₀ (mul_pos hB hvp)).mp hk'
    rw [pow_succ] at hh
    nlinarith only [hh]
  have hmono : sideSum right sample n (vk k) w≤sideSum right sample n v w := by
    unfold sideSum
    apply Finset.sum_le_sum
    intro i hi
    have hr := side_nonneg right μ ρ (sample.obs i w)
    have hh := side_le_one right hρ (hw i)
    by_cases hz : sideRadial right μ ρ (sample.obs i w)=0
    · simp [hz,zero_rpow hvp.ne',zero_rpow ((hvp.trans_le hkv).ne')]
    · exact rpow_le_rpow_of_exponent_ge (lt_of_le_of_ne hr (Ne.symm hz)) hh hkv
  apply mem_iUnion.mpr
  refine ⟨k,hv.trans hkv,?_⟩
  have hden : vk k+1≤(9/8)*v := by linarith
  have hineq : 21/50*((n:ℝ)/v)≤19/20*((n:ℝ)/(2*(vk k+1))) := by
    have he : 21/50*((n:ℝ)/v)≤19/20*(((n:ℝ)/v)/(9/4)) := by
      nlinarith only [div_nonneg hn'.le hvp.le]
    have hf : ((n:ℝ)/v)/(9/4)=(n:ℝ)/(2*((9/8)*v)) := by ring
    rw [hf] at he
    apply he.trans
    apply mul_le_mul_of_nonneg_left _ (by norm_num)
    exact div_le_div_of_nonneg_left hn'.le (by positivity) (by linarith only [hden])
  exact (hmono.trans_lt hS).trans_le hineq

end Asymptotics.Twopiece3FreeUniformSidePeel
