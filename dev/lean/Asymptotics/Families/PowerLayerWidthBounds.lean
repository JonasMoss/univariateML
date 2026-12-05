module

public import Asymptotics.Families.PowerLayerExperiment
import Mathlib.Probability.Moments.Variance
import Mathlib.Analysis.SpecificLimits.Basic

set_option linter.style.header false
set_option maxHeartbeats 500000
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.PowerLayerWidthBounds

noncomputable def mark (w d : ℝ) := exp (-d/w)

theorem exp_support {a : ℝ} (ha : 0<a) : ∀ᵐ d ∂expMeasure a, 0≤d := by
  let := isProbabilityMeasure_expMeasure ha
  have hz : (expMeasure a) (Iic (0:ℝ))=0 := by
    rw [← ofReal_cdf,cdf_expMeasure_eq ha]; simp
  have h : ∀ᵐ d ∂expMeasure a, 0<d := by
    rw [ae_iff]
    simpa only [not_lt,← Set.Iic_def] using hz
  exact h.mono (fun _ hd ↦ hd.le)

theorem mark_measurable (w : ℝ) : Measurable (mark w) := by unfold mark; fun_prop

theorem mark_bounds {w d : ℝ} (hw : 0<w) (hd : 0≤d) :
    0<mark w d ∧ mark w d≤1 :=
  ⟨exp_pos _, exp_le_one_iff.mpr (div_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr hd) hw.le)⟩

theorem mark_memLp {a w : ℝ} (ha : 0<a) (hw : 0<w) : MemLp (mark w) 2 (expMeasure a) := by
  let := isProbabilityMeasure_expMeasure ha
  apply MemLp.of_bound (mark_measurable w).aestronglyMeasurable 1
  filter_upwards [exp_support ha] with d hd
  rw [Real.norm_eq_abs,abs_of_pos (mark_bounds hw hd).1]
  exact (mark_bounds hw hd).2

theorem mark_integral {a w : ℝ} (ha : 0<a) (hw : 0<w) :
    (∫ d,mark w d ∂expMeasure a)=a*w/(1+a*w) := by
  let c := a+w⁻¹
  have hc : 0<c := add_pos ha (inv_pos.mpr hw)
  have hm : Measurable (exponentialPDF a) := (measurable_exponentialPDFReal a).ennreal_ofReal
  have ht : ∀ᵐ d ∂(volume:Measure ℝ), exponentialPDF a d<∞ := ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top
  have hpdf : expMeasure a=volume.withDensity (exponentialPDF a) := rfl
  rw [hpdf,integral_withDensity_eq_integral_toReal_smul hm ht]
  have he : (fun d ↦ (exponentialPDF a d).toReal • mark w d) =
      (Ici (0:ℝ)).indicator (fun d ↦ a*exp (-c*d)) := by
    funext d
    by_cases hd : 0≤d
    · rw [exponentialPDF_of_nonneg hd,ENNReal.toReal_ofReal (by positivity),smul_eq_mul,
        indicator_of_mem (show d∈Ici (0:ℝ) from hd)]
      unfold mark
      rw [mul_assoc,← exp_add]
      congr 2
      dsimp [c]
      ring
    · rw [exponentialPDF_of_neg (lt_of_not_ge hd),indicator_of_notMem (show d∉Ici (0:ℝ) from hd)]
      simp
  rw [he,integral_indicator measurableSet_Ici,integral_Ici_eq_integral_Ioi,integral_const_mul,
    integral_exp_mul_Ioi (neg_neg_iff_pos.mpr hc)]
  simp only [mul_zero,exp_zero,neg_div_neg_eq]
  dsimp [c]
  field_simp
  ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def layerSum {a : ℝ} (s : IIDSample P (expMeasure a)) (n : ℕ) (w : ℝ) (ω : Ω) :=
    ∑ i ∈ Finset.range n,mark w (s.obs i ω)

theorem sum_moments {a w : ℝ} (ha : 0<a) (hw : 0<w)
    (s : IIDSample P (expMeasure a)) (n : ℕ) :
    MemLp (layerSum s n w) 2 P ∧
    (∫ ω,layerSum s n w ω ∂P)=(n:ℝ)*(a*w/(1+a*w)) ∧
    Var[layerSum s n w;P]≤(n:ℝ)*a*w := by
  let := isProbabilityMeasure_expMeasure ha
  let X (i : ℕ) (ω : Ω) := mark w (s.obs i ω)
  have hX (i : ℕ) : MemLp (X i) 2 P := by
    change MemLp (mark w ∘ s.obs i) 2 P
    exact (s.law i).memLp_comp (mark_memLp ha hw)
  have hμ (i : ℕ) : ∫ ω,X i ω ∂P = a*w/(1+a*w) := by
    rw [show (∫ ω,X i ω ∂P) = ∫ d,mark w d ∂expMeasure a from
      (s.law i).integral_comp (mark_measurable w).aestronglyMeasurable,mark_integral ha hw]
  have hind : iIndepFun X P := s.independent.comp (fun _ ↦ mark w) (fun _ ↦ mark_measurable w)
  have hvar (i : ℕ) : Var[X i;P]≤a*w := by
    have hs : (∫ ω,(X i ω)^2 ∂P)≤∫ ω,X i ω ∂P := by
      apply integral_mono_ae ((memLp_two_iff_integrable_sq (hX i).aestronglyMeasurable).mp (hX i))
        ((hX i).integrable one_le_two)
      have hpos : ∀ᵐ ω ∂P,0≤s.obs i ω := (s.law i).ae_iff (by fun_prop : Measurable (fun d : ℝ ↦ 0≤d)) |>.mpr (exp_support ha)
      filter_upwards [hpos] with ω hω
      have h := mark_bounds hw hω
      nlinarith [mul_nonneg h.1.le (sub_nonneg.mpr h.2)]
    rw [variance_eq_sub (hX i)]
    have hμ' : a*w/(1+a*w)≤a*w := by
      apply (div_le_iff₀ (by positivity)).mpr
      nlinarith [sq_nonneg (a*w)]
    exact (sub_le_self _ (sq_nonneg _)).trans (hs.trans ((hμ i).le.trans hμ'))
  have he : layerSum s n w = ∑ i ∈ Finset.range n,X i := by
    funext ω; simp [layerSum,X,Finset.sum_apply]
  rw [he]
  refine ⟨memLp_finsetSum' _ (fun i _ ↦ hX i),?_,?_⟩
  · simp only [Finset.sum_apply]
    rw [integral_finsetSum _ (fun i _ ↦ (hX i).integrable one_le_two)]
    simp [hμ,nsmul_eq_mul]
  · rw [IndepFun.variance_sum (fun i _ ↦ hX i) (fun i _ j _ hij ↦ hind.indepFun hij)]
    calc
      _≤∑ i ∈ Finset.range n,a*w := Finset.sum_le_sum (fun i _ ↦ hvar i)
      _=_ := by simp [nsmul_eq_mul,mul_assoc]

/-- Failure probability of a single lower contact-sum bound at small
positive width. The scale is n w, not n w squared. -/
theorem sum_lower_failure {a w : ℝ} (ha : 0<a) (hw : 0<w) (hwmax : a*w≤1/20)
    (s : IIDSample P (expMeasure a)) {n : ℕ} (hn : 0<n) :
    P {ω | layerSum s n w ω < (9/10)*(n:ℝ)*a*w} ≤
      ENNReal.ofReal (400/((n:ℝ)*a*w)) := by
  obtain ⟨hLp,hmean,hvar⟩ := sum_moments ha hw s n
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  let M := (n:ℝ)*a*w
  have hM : 0<M := by dsimp [M]; positivity
  have hμ : (19/20)*M ≤ (∫ ω,layerSum s n w ω ∂P) := by
    rw [hmean]
    have H : (19/20)*a*w≤a*w/(1+a*w) := by
      apply (le_div_iff₀ (by positivity)).mpr
      nlinarith [mul_le_mul_of_nonneg_left hwmax (mul_pos ha hw).le]
    dsimp [M]
    nlinarith [mul_le_mul_of_nonneg_left H hnR.le]
  have hs : {ω | layerSum s n w ω < (9/10)*(n:ℝ)*a*w} ⊆
      {ω | M/20≤|layerSum s n w ω-(∫ ω,layerSum s n w ω ∂P)|} := by
    intro ω hω
    change layerSum s n w ω < _ at hω
    change M/20≤|layerSum s n w ω-(∫ ω,layerSum s n w ω ∂P)|
    have h := neg_le_abs (layerSum s n w ω-(∫ ω,layerSum s n w ω ∂P))
    unfold M at *
    linarith
  refine (measure_mono hs).trans ((meas_ge_le_variance_div_sq hLp (div_pos hM (by norm_num))).trans ?_)
  apply ENNReal.ofReal_le_ofReal
  have hvar' : Var[layerSum s n w;P]≤M := hvar
  have he : M/(M/20)^2=400/M := by field_simp; ring
  exact (div_le_div_of_nonneg_right hvar' (sq_nonneg _)).trans_eq he

theorem mark_mono {u w d : ℝ} (hu : 0<u) (huw : u≤w) (hd : 0≤d) :
    mark u d≤mark w d := by
  unfold mark
  apply exp_le_exp.mpr
  rw [neg_div,neg_div]
  exact neg_le_neg (div_le_div_of_nonneg_left hd hu huw)

/-- Uniform lower bound over a whole shrinking-to-zero width collar
from a geometric grid and an explicit summable Chebyshev bound. -/
theorem uniform_lower_failure {a M : ℝ} (ha : 0<a) (hM : 0<M)
    (s : IIDSample P (expMeasure a)) {n : ℕ} (hn : 0<n) :
    P {ω | ∃ w : ℝ, M/(n:ℝ)≤w ∧ a*w≤1/20 ∧
      layerSum s n w ω < (5/6)*(n:ℝ)*a*w} ≤ ENNReal.ofReal (8400/(a*M)) := by
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  let u (j : ℕ) := M/(n:ℝ)*(21/20:ℝ)^j
  have hu (j : ℕ) : 0<u j := by unfold u; positivity
  have htop : Tendsto u atTop atTop :=
    (tendsto_pow_atTop_atTop_of_one_lt (show (1:ℝ)<21/20 by norm_num)).const_mul_atTop
      (div_pos hM hnR)
  have hcover (w : ℝ) (hw : M/(n:ℝ)≤w) :
      ∃ j : ℕ, u j≤w ∧ w<u (j+1) := by
    have hex : ∃ j : ℕ, w<u j := (htop.eventually (eventually_gt_atTop w)).exists
    have hpos : Nat.find hex≠0 := by
      intro h0
      have h := Nat.find_spec hex
      rw [h0] at h
      simp [u] at h
      linarith
    obtain ⟨j,hj⟩ := Nat.exists_eq_succ_of_ne_zero hpos
    have h₁ : ¬w<u j := Nat.find_min hex (by omega)
    have h₂ := Nat.find_spec hex
    rw [hj] at h₂
    exact ⟨j,le_of_not_gt h₁,h₂⟩
  let E : Set Ω := {ω | ∀ i : ℕ, 0≤s.obs i ω}
  have hE : P Eᶜ=0 := by
    have h : ∀ᵐ ω ∂P, ω∈E := by
      apply ae_all_iff.mpr
      intro i
      exact (s.law i).ae_iff (by fun_prop : Measurable (fun d : ℝ ↦ 0≤d)) |>.mpr (exp_support ha)
    exact mem_ae_iff.mp h
  let Bad (j : ℕ) : Set Ω :=
    if a*u j≤1/20 then {ω | layerSum s n (u j) ω < (9/10)*(n:ℝ)*a*u j} else ∅
  have hsub : {ω | ∃ w : ℝ, M/(n:ℝ)≤w ∧ a*w≤1/20 ∧
      layerSum s n w ω < (5/6)*(n:ℝ)*a*w} ⊆ Eᶜ∪⋃ j,Bad j := by
    intro ω hω
    obtain ⟨w,hw,hwmax,hs⟩ := hω
    by_cases hωE : ω∈E
    · obtain ⟨j,hj,hj'⟩ := hcover w hw
      have hjmax : a*u j≤1/20 := (mul_le_mul_of_nonneg_left hj ha.le).trans hwmax
      have hmono : layerSum s n (u j) ω≤layerSum s n w ω := by
        unfold layerSum
        exact Finset.sum_le_sum (fun i _ ↦ mark_mono (hu j) hj (hωE i))
      have hj1 : u (j+1)=u j*(21/20) := by unfold u; rw [pow_succ]; ring
      rw [hj1] at hj'
      have hcmp : (5/6)*(n:ℝ)*a*w < (9/10)*(n:ℝ)*a*u j := by
        have h := mul_lt_mul_of_pos_left hj' (show 0<(5/6)*(n:ℝ)*a by positivity)
        nlinarith [mul_pos (mul_pos hnR ha) (hu j)]
      exact Or.inr (mem_iUnion.mpr ⟨j,by
        unfold Bad
        rw [ite_eq_left hjmax]
        exact hmono.trans_lt (hs.trans hcmp)⟩)
    · exact Or.inl hωE
  have hBad (j : ℕ) : P (Bad j)≤ENNReal.ofReal (400/((n:ℝ)*a*u j)) := by
    by_cases h : a*u j≤1/20
    · unfold Bad; rw [ite_eq_left h]
      exact sum_lower_failure ha (hu j) h s hn
    · unfold Bad; rw [ite_eq_right h,measure_empty]; exact bot_le
  have he (j : ℕ) : 400/((n:ℝ)*a*u j)=400/(a*M)*(20/21:ℝ)^j := by
    unfold u
    have hbase : (21/20:ℝ)⁻¹=20/21 := by norm_num
    rw [← hbase,inv_pow]
    field_simp
  have hsum : (∑' j : ℕ, ENNReal.ofReal (400/((n:ℝ)*a*u j))) =
      ENNReal.ofReal (8400/(a*M)) := by
    simp_rw [he]
    have hS := (summable_geometric_of_lt_one (show 0≤(20/21:ℝ) by norm_num)
      (by norm_num : (20/21:ℝ)<1)).mul_left (400/(a*M))
    rw [← ENNReal.ofReal_tsum_of_nonneg (fun _ ↦ by positivity) hS,
      tsum_mul_left,tsum_geometric_of_lt_one (by norm_num : 0≤(20/21:ℝ)) (by norm_num)]
    congr 1
    ring
  calc
    _ ≤ P (Eᶜ∪⋃ j,Bad j) := measure_mono hsub
    _ ≤ P Eᶜ+P (⋃ j,Bad j) := measure_union_le _ _
    _ ≤ ∑' j, P (Bad j) := by rw [hE,zero_add]; exact measure_iUnion_le _
    _ ≤ ∑' j,ENNReal.ofReal (400/((n:ℝ)*a*u j)) := ENNReal.tsum_le_tsum hBad
    _ = _ := hsum

end Asymptotics.PowerLayerWidthBounds
