module
public import Asymptotics.Families.LeftInvBurrLocal

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftInvBurrWidth
open LeftInvBurrLocal LeftInvBurrRate Twopiece4GedProfilePath
open Burr (Chart domain)
local notation "sp" => UnivariateML.BurrHeld.softplus
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}

theorem competitive_truth {n : ℕ} (hn : 0<n) (ha : 0<a) (y : Fin n→ℝ) (hy : ∀ i,0≤y i)
    {q : Chart} (hq : competitive hn y q) :
    (∑ i : Fin n,(log a-a*y i))≤F y q := by
  have hm : 0≤first hn y := by
    obtain ⟨j,hj⟩ := first_witness hn y
    rw [hj]; exact hy j
  calc
    _ ≤ sharp y a (first hn y) := Finset.sum_le_sum fun i _ ↦ by
      have H := mul_nonneg ha.le hm
      linarith
    _ ≤ _ := hq.2 a ha

theorem count_eq (ha : 0<a) (s : IIDSample P (expMeasure a)) (n : ℕ) (v : ℝ) (w : Ω) :
    let _ := isProbabilityMeasure_expMeasure ha
    Twopiece3UniformCounts.count s n (Iic v) w =
      ((Finset.univ.filter (fun i : Fin n ↦ s.obs i w≤v)).card:ℝ) := by
  let _ := isProbabilityMeasure_expMeasure ha
  unfold Twopiece3UniformCounts.count
  rw [← Fin.sum_univ_eq_sum_range]
  classical
  simp_rw [Set.indicator_apply,mem_Iic]
  rw [← Finset.sum_filter,Finset.sum_const,nsmul_eq_mul,mul_one]

theorem mark_eq (s : IIDSample P (expMeasure a)) (n : ℕ) (v : ℝ) (w : Ω) :
    PowerLayerWidthBounds.layerSum s n v w = ∑ i : Fin n,exp (-s.obs i w/v) := by
  unfold PowerLayerWidthBounds.layerSum PowerLayerWidthBounds.mark
  rw [← Fin.sum_univ_eq_sum_range]

theorem width_clearance {n : ℕ} (hn : 0<n) (y : Fin n→ℝ) (hy : ∀ i,0≤y i)
    {q : Chart} (hq : competitive hn y q) {ρ : ℝ} (hρ : 0<ρ) (hρ1 : ρ≤1)
    (hρgap : 6<ρ*(6+sp (-6)))
    (hcount : (3/2)*(n:ℝ)*(q.1*q.2.1)*q.2.1⁻¹≤
      ((Finset.univ.filter (fun i ↦ y i≤2*q.2.1⁻¹)).card:ℝ))
    (hmark : ρ*(n:ℝ)*(q.1*q.2.1)*q.2.1⁻¹≤∑ i,exp (-y i/q.2.1⁻¹)) : False := by
  let M := first hn y
  let d (i : Fin n) := y i-M
  have hM : 0≤M := by obtain ⟨i,hi⟩ := first_witness hn y; unfold M; rw [hi]; exact hy i
  have hd (i : Fin n) : 0≤d i := sub_nonneg.mpr (first_le hn y i)
  have hcount' : (3/2)*(n:ℝ)*(q.1*q.2.1)*q.2.1⁻¹≤
      ((Finset.univ.filter (fun i ↦ d i≤2*q.2.1⁻¹)).card:ℝ) := by
    apply hcount.trans
    apply Nat.cast_le.mpr
    apply Finset.card_le_card
    intro i hi
    obtain ⟨hi1,hi2⟩ := Finset.mem_filter.mp hi
    exact Finset.mem_filter.mpr ⟨hi1,by unfold d; linarith⟩
  have hmark' : ρ*(n:ℝ)*(q.1*q.2.1)*q.2.1⁻¹≤∑ i,exp (-d i/q.2.1⁻¹) := by
    apply hmark.trans
    apply Finset.sum_le_sum
    intro i _
    exact exp_le_exp.mpr (div_le_div_of_nonneg_right (by unfold d; linarith) (inv_nonneg.mpr hq.1.2.1.le))
  have H := Disc2BurrParetoWidth.width_excluded hn d hd (mul_pos hq.1.1 hq.1.2.1)
    (inv_pos.mpr hq.1.2.1) hρ hρ1 hρgap (b:=q.2.2-M) hcount' hmark'
  have h := exact_increment hn y hq.1
  dsimp only at h
  change (n:ℝ)*(q.1*q.2.1)*(q.2.2-first hn y)-
      (1+q.1*q.2.1*q.2.1⁻¹)*∑ i,sp (((q.2.2-first hn y)-(y i-first hn y))/q.2.1⁻¹)<0 at H
  linarith only [h,H,hq.2 _ (mul_pos hq.1.1 hq.1.2.1)]

theorem tail_tends (C : ℝ) : Tendsto (fun L : ℝ ↦ ENNReal.ofReal (C/L)) atTop (𝓝 0) := by
  have h := tendsto_inv_atTop_zero.const_mul C
  simpa only [div_eq_mul_inv,mul_zero,Function.comp_def,ENNReal.ofReal_zero] using
    ENNReal.continuous_ofReal.continuousAt.tendsto.comp h

/-- Uniform tightness of the free inverse Burr width, not conditional
on a fitted shape lying in a local chart. -/
theorem uniform_width (ha : 0<a) (s : IIDSample P (expMeasure a)) :
    ∀ η : ℝ≥0∞,0<η → ∃ L>0,∀ᶠ n in atTop,
      P {w | ∃ q : Chart, (∃ hn : 0<n,competitive hn (fun i : Fin n ↦ s.obs i w) q) ∧
        L<(n:ℝ)*q.2.1⁻¹}<η := by
  intro η hη
  let _ := isProbabilityMeasure_expMeasure ha
  let ε := min (1/100:ℝ) (sp (-6)/(2*(6+sp (-6))))
  have hsp := Disc2BurrParetoWidth.extra_pos
  have he : 0<ε := lt_min (by norm_num) (div_pos hsp (by positivity))
  have he' : ε≤1/100 := min_le_left _ _
  let δ := ε/8
  let ρ := 1-ε
  have hδ : 0<δ := by dsimp [δ]; positivity
  have hδ' : δ≤1/800 := by unfold δ; linarith
  have hρ : 0<ρ := by unfold ρ; linarith
  have hρ1 : ρ≤1 := by unfold ρ; linarith
  have hρgap : 6<ρ*(6+sp (-6)) := by
    have H := (le_div_iff₀ (show 0<2*(6+sp (-6)) by positivity)).mp (min_le_right (1/100:ℝ) (sp (-6)/(2*(6+sp (-6)))))
    unfold ρ
    nlinarith
  let b := 1-ε/2
  let c := 1-ε/4
  let k := 1+ε/8
  have hb : 0<b := by unfold b; linarith
  have hc : c<1-δ := by unfold c δ; linarith
  have hk : 1<k := by unfold k; linarith
  have hbc : b*k≤c := by unfold b c k; nlinarith [sq_nonneg ε]
  have hca : (15/8:ℝ)<2/(1+2*δ) := by
    apply (lt_div_iff₀ (by positivity : 0<1+2*δ)).mpr
    linarith
  let C₁ := (1/(1-δ-c)^2)/a*(1-k⁻¹)⁻¹
  let C₂ := (2/(2/(1+2*δ)-15/8)^2)/a*(1-(21/20:ℝ)⁻¹)⁻¹
  have hη3 : 0<η/3 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by norm_num⟩
  obtain ⟨L,hL,hL1,hL2⟩ := ((eventually_gt_atTop (0:ℝ)).and
    ((tail_tends C₁).eventually (Iio_mem_nhds hη3) |>.and
      ((tail_tends C₂).eventually (Iio_mem_nhds hη3)))).exists
  obtain ⟨G,hG,hcol⟩ := free_competitors_near ha s (a*δ) (a/δ) (mul_pos ha hδ) (div_pos ha hδ)
  obtain ⟨J,hJ,hmean⟩ := GenGammaFreePowerConfine.mean_event ha s (e:=1) one_pos
  let W (n : ℕ) := G n∩J n
  have hW := GenGammaFreePowerConfine.failure_inter hG hJ
  refine ⟨L,hL,?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ),hW.eventually (Iio_mem_nhds hη3)] with n hn hnW
  let A := {w | ∃ v : ℝ,L/(n:ℝ)≤v ∧ a*v≤δ ∧
     PowerLayerWidthBounds.layerSum s n v w<b*(n:ℝ)*a*v}
  let B := {w | ∃ v : ℝ,L/(n:ℝ)≤v ∧ a*v≤δ ∧
      Twopiece3UniformCounts.count s n (Iic (2*v)) w<(7/4:ℝ)*(n:ℝ)*a*v}
  have hA : P A<η/3 := by
    have H := Disc2BurrCollar.contact_uniform ha hL hk hb hbc hc s hn
    have heq : (1/(1-δ-c)^2)/(a*L)*(1-k⁻¹)⁻¹=C₁/L := by unfold C₁; ring
    rw [heq] at H
    exact H.trans_lt hL1
  have hB : P B<η/3 := by
    have H := Disc2BurrCollar.count_uniform ha hL (q:=21/20) (b:=7/4) (c:=15/8)
      (by norm_num) (by norm_num) (by norm_num) hca s hn
    have heq : (2/(2/(1+2*δ)-15/8)^2)/(a*L)*(1-(21/20:ℝ)⁻¹)⁻¹=C₂/L := by unfold C₂; ring
    rw [heq] at H
    exact H.trans_lt hL2
  have hsub : {w | ∃ q : Chart, (∃ hn : 0<n,competitive hn (fun i : Fin n ↦ s.obs i w) q) ∧
      L<(n:ℝ)*q.2.1⁻¹}⊆(W n)ᶜ∪A∪B := by
    intro w hw
    obtain ⟨q,⟨hn',hq⟩,hwidth⟩ := hw
    by_contra! H
    have hwW : w∈W n := by by_contra h; exact H (Or.inl (Or.inl h))
    have hy := (hmean n w hwW.2).1
    have hy0 (i : Fin n) : 0≤s.obs i w := (hy i).le
    have hc' := hcol n w hn hwW.1 q hq.1 (competitive_truth hn ha _ hy0 hq)
    obtain ⟨hpower,_,hbulk⟩ := hc'
    let v := q.2.1⁻¹
    let A₀ := q.1*q.2.1
    have hv : 0<v := inv_pos.mpr hq.1.2.1
    have hvL : L/(n:ℝ)≤v := (div_le_iff₀ (Nat.cast_pos.mpr hn)).mpr (by linarith)
    have hvδ : a*v≤δ := by
      unfold v
      rw [← div_eq_mul_inv]
      exact (div_le_iff₀ hq.1.2.1).mpr (by nlinarith [(div_lt_iff₀ hδ).mp hpower])
    have hA₀ : A₀≤a*(1+δ) := by unfold A₀; linarith [(abs_lt.mp hbulk).2]
    have hrawM : b*(n:ℝ)*a*v≤PowerLayerWidthBounds.layerSum s n v w :=
      le_of_not_gt fun h ↦ H (Or.inl (Or.inr ⟨v,hvL,hvδ,h⟩))
    have hrawC : (7/4:ℝ)*(n:ℝ)*a*v≤Twopiece3UniformCounts.count s n (Iic (2*v)) w :=
      le_of_not_gt fun h ↦ H (Or.inr ⟨v,hvL,hvδ,h⟩)
    have hmark : ρ*A₀≤b*a := by
      have H := mul_le_mul_of_nonneg_left hA₀ hρ.le
      have H' : ρ*(1+δ)≤b := by unfold ρ δ b; nlinarith [sq_nonneg ε]
      exact H.trans (by nlinarith [mul_le_mul_of_nonneg_right H' ha.le])
    have hcount : (3/2:ℝ)*A₀≤(7/4)*a := by
      have H := mul_le_mul_of_nonneg_right hδ' ha.le
      nlinarith only [hA₀,H,ha]
    have hm := mul_le_mul_of_nonneg_right hmark (show 0≤(n:ℝ)*v by positivity)
    have hcc := mul_le_mul_of_nonneg_right hcount (show 0≤(n:ℝ)*v by positivity)
    have hMM : ρ*(n:ℝ)*A₀*v≤PowerLayerWidthBounds.layerSum s n v w := by nlinarith only [hm,hrawM]
    have hCC : (3/2:ℝ)*(n:ℝ)*A₀*v≤Twopiece3UniformCounts.count s n (Iic (2*v)) w := by nlinarith only [hcc,hrawC]
    rw [count_eq ha] at hCC
    rw [mark_eq] at hMM
    exact width_clearance hn _ hy0 hq hρ hρ1 hρgap hCC hMM
  calc
    _ ≤ P ((W n)ᶜ∪A∪B) := measure_mono hsub
    _ ≤ P (W n)ᶜ+P A+P B := (measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)
    _ < η/3+η/3+η/3 := ENNReal.add_lt_add (ENNReal.add_lt_add hnW hA) hB
    _ = η := by
      rw [← ENNReal.add_div,← ENNReal.add_div,← two_mul,← add_one_mul]
      norm_num
      rw [mul_comm (3:ℝ≥0∞) η,ENNReal.mul_div_cancel_right (by norm_num : (3:ℝ≥0∞)≠0) (by norm_num : (3:ℝ≥0∞)≠∞)]

#print axioms uniform_width
end Asymptotics.LeftInvBurrWidth
