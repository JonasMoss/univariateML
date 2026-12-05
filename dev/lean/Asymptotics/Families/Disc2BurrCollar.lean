module

public import Asymptotics.Families.Disc2BurrParetoWidth
public import Asymptotics.Families.PowerLayerWidthBounds
public import Asymptotics.Families.Twopiece3UniformCounts
import Mathlib.Tactic

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Disc2BurrCollar

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Arbitrary-accuracy geometric interpolation of one-sided empirical
bounds. This is needed for Burr, where the fixed 5/6 contact bound is
too weak to beat the endpoint profile. -/
theorem uniform_lower {a M b c q δ C : ℝ} (ha : 0<a) (hM : 0<M)
    (hq : 1<q) (hb : 0<b) (hbc : b*q≤c) (hC : 0≤C)
    {n : ℕ} (hn : 0<n) (F : ℝ→Ω→ℝ)
    (E : Set Ω) (hE : P Eᶜ=0)
    (hmono : ∀ ω∈E,∀ u w : ℝ,0<u → u≤w → F u ω≤F w ω)
    (hpoint : ∀ w : ℝ, 0<w → a*w≤δ →
      P {ω | F w ω<c*(n:ℝ)*a*w}≤ENNReal.ofReal (C/((n:ℝ)*a*w))) :
    P {ω | ∃ w : ℝ,M/(n:ℝ)≤w ∧ a*w≤δ ∧ F w ω<b*(n:ℝ)*a*w} ≤
      ENNReal.ofReal (C/(a*M)*(1-q⁻¹)⁻¹) := by
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hq0 : 0<q := by linarith
  let u (j : ℕ) := M/(n:ℝ)*q^j
  have hu (j : ℕ) : 0<u j := by unfold u; positivity
  have htop : Tendsto u atTop atTop :=
    (tendsto_pow_atTop_atTop_of_one_lt hq).const_mul_atTop (div_pos hM hnR)
  have hcover (w : ℝ) (hw : M/(n:ℝ)≤w) :
      ∃ j : ℕ,u j≤w ∧ w<u (j+1) := by
    have hex : ∃ j : ℕ,w<u j := (htop.eventually (eventually_gt_atTop w)).exists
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
  let Bad (j : ℕ) : Set Ω :=
    if a*u j≤δ then {ω | F (u j) ω<c*(n:ℝ)*a*u j} else ∅
  have hsub : {ω | ∃ w : ℝ,M/(n:ℝ)≤w ∧ a*w≤δ ∧ F w ω<b*(n:ℝ)*a*w} ⊆ Eᶜ∪⋃ j,Bad j := by
    intro ω hω
    obtain ⟨w,hw,hwmax,hs⟩ := hω
    by_cases hωE : ω∈E
    · obtain ⟨j,hj,hj'⟩ := hcover w hw
      have hjmax : a*u j≤δ := (mul_le_mul_of_nonneg_left hj ha.le).trans hwmax
      have hmo := hmono ω hωE (u j) w (hu j) hj
      have hj1 : u (j+1)=u j*q := by unfold u; rw [pow_succ] <;> ring
      rw [hj1] at hj'
      have hcmp : b*(n:ℝ)*a*w<c*(n:ℝ)*a*u j := by
        have H := mul_lt_mul_of_pos_left hj' (show 0<b*(n:ℝ)*a by positivity)
        have H' := mul_le_mul_of_nonneg_right hbc (show 0≤(n:ℝ)*a*u j by positivity)
        nlinarith
      exact Or.inr (mem_iUnion.mpr ⟨j,by
        unfold Bad
        rw [ite_eq_left hjmax]
        exact hmo.trans_lt (hs.trans hcmp)⟩)
    · exact Or.inl hωE
  have hBad (j : ℕ) : P (Bad j)≤ENNReal.ofReal (C/((n:ℝ)*a*u j)) := by
    by_cases h : a*u j≤δ
    · unfold Bad; rw [ite_eq_left h]; exact hpoint (u j) (hu j) h
    · unfold Bad; rw [ite_eq_right h,measure_empty]; exact bot_le
  have he (j : ℕ) : C/((n:ℝ)*a*u j)=C/(a*M)*q⁻¹^j := by
    unfold u
    rw [inv_pow]
    field_simp
  have hsum : (∑' j : ℕ,ENNReal.ofReal (C/((n:ℝ)*a*u j))) =
      ENNReal.ofReal (C/(a*M)*(1-q⁻¹)⁻¹) := by
    simp_rw [he]
    have hS := (summable_geometric_of_lt_one (inv_nonneg.mpr hq0.le)
      ((inv_lt_one₀ hq0).mpr hq)).mul_left (C/(a*M))
    rw [← ENNReal.ofReal_tsum_of_nonneg (fun _ ↦ by positivity) hS,
      tsum_mul_left,tsum_geometric_of_lt_one (inv_nonneg.mpr hq0.le) ((inv_lt_one₀ hq0).mpr hq)]
  calc
    _ ≤ P (Eᶜ∪⋃ j,Bad j) := measure_mono hsub
    _ ≤ P Eᶜ+P (⋃ j,Bad j) := measure_union_le _ _
    _ ≤ ∑' j,P (Bad j) := by rw [hE,zero_add]; exact measure_iUnion_le _
    _ ≤ ∑' j,ENNReal.ofReal (C/((n:ℝ)*a*u j)) := ENNReal.tsum_le_tsum hBad
    _ = _ := hsum

/-- Single-width contact bound at any prescribed accuracy below one. -/
theorem contact_failure {a w c δ : ℝ} (ha : 0<a) (hw : 0<w)
    (hc : c<1-δ) (hwδ : a*w≤δ) (s : IIDSample P (expMeasure a))
    {n : ℕ} (hn : 0<n) :
    P {ω | PowerLayerWidthBounds.layerSum s n w ω<c*(n:ℝ)*a*w}≤
      ENNReal.ofReal ((1/(1-δ-c)^2)/((n:ℝ)*a*w)) := by
  obtain ⟨hLp,hmean,hvar⟩ := PowerLayerWidthBounds.sum_moments ha hw s n
  let D := (n:ℝ)*a*w
  have hD : 0<D := by unfold D; positivity
  have hμ : (1-δ)*D≤∫ ω,PowerLayerWidthBounds.layerSum s n w ω ∂P := by
    rw [hmean]
    have H : (1-δ)*a*w≤a*w/(1+a*w) := by
      apply (le_div_iff₀ (by positivity)).mpr
      have H := mul_nonneg (sub_nonneg.mpr hwδ) (show 0≤a*w by positivity)
      have H' := mul_nonneg (show 0≤δ from (mul_pos ha hw).le.trans hwδ) (show 0≤(a*w)^2 by positivity)
      nlinarith
    unfold D
    nlinarith [mul_le_mul_of_nonneg_left H (Nat.cast_nonneg (α:=ℝ) n)]
  have hgap : 0<1-δ-c := by linarith
  have hsub : {ω | PowerLayerWidthBounds.layerSum s n w ω<c*(n:ℝ)*a*w} ⊆
      {ω | (1-δ-c)*D≤|PowerLayerWidthBounds.layerSum s n w ω-(∫ ω,PowerLayerWidthBounds.layerSum s n w ω ∂P)|} := by
    intro ω hω
    change PowerLayerWidthBounds.layerSum s n w ω<c*(n:ℝ)*a*w at hω
    change _≤_
    have H := neg_le_abs (PowerLayerWidthBounds.layerSum s n w ω-(∫ ω,PowerLayerWidthBounds.layerSum s n w ω ∂P))
    unfold D at *
    linarith
  refine (measure_mono hsub).trans ((meas_ge_le_variance_div_sq hLp (mul_pos hgap hD)).trans ?_)
  apply ENNReal.ofReal_le_ofReal
  calc
    _ ≤ D/((1-δ-c)*D)^2 := div_le_div_of_nonneg_right hvar (sq_nonneg _)
    _ = _ := by unfold D; field_simp [hgap.ne',ha.ne',hw.ne',show (n:ℝ)≠0 by exact_mod_cast hn.ne'] <;> ring

/-- Arbitrarily accurate uniform contact lower bound on an exponential
sample's small-width collar. The error is O(1/M). -/
theorem contact_uniform {a M b c q δ : ℝ} (ha : 0<a) (hM : 0<M)
    (hq : 1<q) (hb : 0<b) (hbc : b*q≤c) (hc : c<1-δ)
    (s : IIDSample P (expMeasure a)) {n : ℕ} (hn : 0<n) :
    P {ω | ∃ w : ℝ,M/(n:ℝ)≤w ∧ a*w≤δ ∧
      PowerLayerWidthBounds.layerSum s n w ω<b*(n:ℝ)*a*w} ≤
      ENNReal.ofReal ((1/(1-δ-c)^2)/(a*M)*(1-q⁻¹)⁻¹) := by
  let E : Set Ω := {ω | ∀ i : ℕ,0≤s.obs i ω}
  have hE : P Eᶜ=0 := by
    apply mem_ae_iff.mp
    apply ae_all_iff.mpr
    intro i
    exact (s.law i).ae_iff (by fun_prop : Measurable (fun d : ℝ ↦ 0≤d)) |>.mpr
      (PowerLayerWidthBounds.exp_support ha)
  apply uniform_lower ha hM hq hb hbc (by positivity) hn _ E hE
  · intro ω hω u w hu huw
    unfold PowerLayerWidthBounds.layerSum
    exact Finset.sum_le_sum fun i _ ↦ PowerLayerWidthBounds.mark_mono hu huw (hω i)
  · intro w hw hwδ
    exact contact_failure ha hw hc hwδ s hn


/-- The near-edge count has mean between the rational lower bound and
the linear intensity, uniformly at every small positive width. -/
theorem count_probability {a w : ℝ} (ha : 0<a) (hw : 0<w) :
    2*a*w/(1+2*a*w)≤(expMeasure a).real (Iic (2*w)) ∧
    (expMeasure a).real (Iic (2*w))≤2*a*w := by
  let := isProbabilityMeasure_expMeasure ha
  rw [← cdf_eq_real, cdf_expMeasure_eq ha]
  simp only [show 0≤2*w by positivity,ite_true]
  let x := 2*a*w
  have hx : 0<x := by unfold x; positivity
  have he : a*(2*w)=x := by unfold x; ring
  rw [he]
  constructor
  · have H := Real.add_one_le_exp x
    have hE : exp (-x)≤1/(1+x) := by
      rw [exp_neg,one_div]
      exact (inv_le_inv₀ (exp_pos x) (show 0<(1:ℝ)+x by positivity)).mpr (by linarith)
    have h : x/(1+x)=1-1/(1+x) := by field_simp <;> ring
    rw [h]
    linarith
  · linarith [Real.add_one_le_exp (-x)]

theorem count_failure {a w c δ : ℝ} (ha : 0<a) (hw : 0<w)
    (hc : c<2/(1+2*δ)) (hwδ : a*w≤δ) (s : IIDSample P (expMeasure a))
    {n : ℕ} (hn : 0<n) :
    P {ω | Twopiece3UniformCounts.count s n (Iic (2*w)) ω<c*(n:ℝ)*a*w}≤
      ENNReal.ofReal ((2/(2/(1+2*δ)-c)^2)/((n:ℝ)*a*w)) := by
  let := isProbabilityMeasure_expMeasure ha
  obtain ⟨hLp,hmean,hvar⟩ := Twopiece3UniformCounts.count_moments s n
    (A:=Iic (2*w)) measurableSet_Iic
  obtain ⟨hlo,hhi⟩ := count_probability ha hw
  let D := (n:ℝ)*a*w
  have hD : 0<D := by unfold D; positivity
  have hδ : 0≤δ := (mul_pos ha hw).le.trans hwδ
  have hμ : (2/(1+2*δ))*D≤∫ ω,Twopiece3UniformCounts.count s n (Iic (2*w)) ω ∂P := by
    rw [hmean]
    have H : 2*a*w/(1+2*δ)≤2*a*w/(1+2*a*w) :=
      div_le_div_of_nonneg_left (by positivity) (by positivity) (by linarith)
    have H' := mul_le_mul_of_nonneg_left (H.trans hlo) (Nat.cast_nonneg (α:=ℝ) n)
    unfold D
    calc
      _ = (n:ℝ)*(2*a*w/(1+2*δ)) := by ring
      _ ≤ _ := H'
  have hV : Var[Twopiece3UniformCounts.count s n (Iic (2*w));P]≤2*D := by
    refine hvar.trans ((mul_le_mul_of_nonneg_left hhi (Nat.cast_nonneg _)).trans_eq ?_)
    unfold D
    ring
  have hgap : 0<2/(1+2*δ)-c := sub_pos.mpr hc
  have hsub : {ω | Twopiece3UniformCounts.count s n (Iic (2*w)) ω<c*(n:ℝ)*a*w} ⊆
      {ω | (2/(1+2*δ)-c)*D≤|Twopiece3UniformCounts.count s n (Iic (2*w)) ω-
        (∫ ω,Twopiece3UniformCounts.count s n (Iic (2*w)) ω ∂P)|} := by
    intro ω hω
    change Twopiece3UniformCounts.count s n (Iic (2*w)) ω<c*(n:ℝ)*a*w at hω
    change _≤_
    have H := neg_le_abs (Twopiece3UniformCounts.count s n (Iic (2*w)) ω-
      (∫ ω,Twopiece3UniformCounts.count s n (Iic (2*w)) ω ∂P))
    unfold D at *
    linarith
  refine (measure_mono hsub).trans ((meas_ge_le_variance_div_sq hLp (mul_pos hgap hD)).trans ?_)
  apply ENNReal.ofReal_le_ofReal
  calc
    _ ≤ 2*D/((2/(1+2*δ)-c)*D)^2 := div_le_div_of_nonneg_right hV (sq_nonneg _)
    _ = _ := by unfold D; field_simp [hgap.ne',ha.ne',hw.ne',show (n:ℝ)≠0 by exact_mod_cast hn.ne']

/-- Near-edge counts satisfy the same arbitrary-accuracy geometric
collar bound as the contact sum. -/
theorem count_uniform {a M b c q δ : ℝ} (ha : 0<a) (hM : 0<M)
    (hq : 1<q) (hb : 0<b) (hbc : b*q≤c) (hc : c<2/(1+2*δ))
    (s : IIDSample P (expMeasure a)) {n : ℕ} (hn : 0<n) :
    P {ω | ∃ w : ℝ,M/(n:ℝ)≤w ∧ a*w≤δ ∧
      Twopiece3UniformCounts.count s n (Iic (2*w)) ω<b*(n:ℝ)*a*w} ≤
      ENNReal.ofReal ((2/(2/(1+2*δ)-c)^2)/(a*M)*(1-q⁻¹)⁻¹) := by
  let := isProbabilityMeasure_expMeasure ha
  apply uniform_lower ha hM hq hb hbc (by positivity) hn _ univ (by simp)
  · intro ω _ u w _ huw
    exact Twopiece3UniformCounts.count_mono s n (Iic_subset_Iic.mpr (by linarith)) ω
  · intro w hw hwδ
    exact count_failure ha hw hc hwδ s hn

#print axioms count_uniform
#print axioms uniform_lower
#print axioms contact_uniform
end Asymptotics.Disc2BurrCollar
end
