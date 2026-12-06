module
public import Asymptotics.Families.LeftPGWThresholdLocal

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftPGWThresholdWidth
open LeftPGWThresholdLocal LeftPGWThresholdHazard LeftPGWThresholdDrift
open LeftPGWThresholdSeparation PowerLayerExperiment Twopiece4GedProfilePath
open LeftInvBurrWidth (count_eq mark_eq tail_tends)
open Disc2BurrParetoWidth (softplus_mark_lower softplus_extra)
local notation "sp" => UnivariateML.BurrHeld.softplus
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}
theorem width_excluded {n : ℕ} (hn : 0<n) (d : Fin n→ℝ)
    (hd : ∀ i,0≤d i) {A w b ρ : ℝ} (hA : 0<A) (hw : 0<w)
    (hρ : 0<ρ) (hρ1 : ρ≤1) (hρgap : 6<ρ*(6+sp (-6)))
    (hcount : (3/2)*(n:ℝ)*A*w≤((Finset.univ.filter (fun i ↦ d i≤2*w)).card:ℝ))
    (hmark : ρ*(n:ℝ)*A*w≤∑ i, exp (-d i/w)) :
    (n:ℝ)*A*b-(∑ i,sp ((b-d i)/w))<0 := by
  classical
  let t := b/w
  let T := (n:ℝ)*A*w
  let S := ∑ i,sp ((b-d i)/w)
  have hT : 0<T := by unfold T; positivity
  have hS : 0≤S := Finset.sum_nonneg (fun i _ ↦ BurrParetoEdge.softplus_nonneg _)
  have hTS : (n:ℝ)*A*b=T*t := by unfold T t; field_simp
  by_contra! hc
  have ht : T*t≥S := by
    change 0≤(n:ℝ)*A*b-S at hc
    rw [hTS] at hc
    linarith
  have ht0 : 0≤t := nonneg_of_mul_nonneg_right (hS.trans ht) hT
  have ht6 : t≤6 := by
    by_contra! h
    let C := Finset.univ.filter (fun i ↦ d i≤2*w)
    have hC (i : Fin n) (hi : i∈C) : t-2≤sp ((b-d i)/w) := by
      have hi' := (Finset.mem_filter.mp hi).2
      have hh : t-2≤(b-d i)/w := by
        unfold t
        rw [sub_div]
        have := (div_le_iff₀ hw).mpr (show d i≤2*w from hi')
        linarith
      exact hh.trans (BurrParetoEdge.softplus_ge _)
    have hh : (C.card:ℝ)*(t-2)≤S := by
      calc
        _ = ∑ _∈C,(t-2) := by simp [nsmul_eq_mul]; ring
        _ ≤ ∑ i∈C,sp ((b-d i)/w) := Finset.sum_le_sum hC
        _ ≤ _ := Finset.sum_le_sum_of_subset_of_nonneg (Finset.subset_univ _) (fun _ _ _ ↦ BurrParetoEdge.softplus_nonneg _)
    have hc' : (3/2)*T≤C.card := by unfold C T; linarith
    have H := mul_le_mul_of_nonneg_right hc' (show 0≤t-2 by linarith)
    nlinarith [mul_pos hT (show 0<t-6 by linarith)]
  have hpoint (i : Fin n) : exp (-d i/w)*sp t≤sp ((b-d i)/w) := by
    have h := softplus_mark_lower t (d i/w) (div_nonneg (hd i) hw.le)
    have he : t-d i/w=(b-d i)/w := by unfold t; ring
    rw [he,← neg_div] at h
    exact h
  have hmarks : (∑ i,exp (-d i/w))*sp t≤S := by
    rw [Finset.sum_mul]
    exact Finset.sum_le_sum (fun i _ ↦ hpoint i)
  have hmark' : ρ*T≤∑ i,exp (-d i/w) := by unfold T; linarith
  have H := mul_le_mul_of_nonneg_right hmark' (BurrParetoEdge.softplus_nonneg t)
  have hplus := softplus_extra ht6
  have hgap : t<ρ*(t+sp (-6)) := by
    have hh := mul_nonneg (sub_nonneg.mpr hρ1) (sub_nonneg.mpr ht6)
    nlinarith
  have hgap' := mul_lt_mul_of_pos_right hgap hT
  have hh := mul_le_mul_of_nonneg_left hplus (show 0≤ρ*T by positivity)
  nlinarith only [ht,hmarks,H,hgap',hh]


theorem width_clearance {n : ℕ} (hn : 0<n) (y : Fin n→ℝ) (ha : 0<a) (hy : ∀ i,0≤y i)
    {q : PGW.Param} (hq : competitive hn y q) {A ρ : ℝ} (hA : 0<A)
    (hD : drift hn y (q.1*q.2.2)≤(n:ℝ)*A) (hρ : 0<ρ) (hρ1 : ρ≤1)
    (hρgap : 6<ρ*(6+sp (-6)))
    (hcount : (3/2)*(n:ℝ)*A*q.1⁻¹≤
      ((Finset.univ.filter (fun i ↦ hazard a (y i)≤2*q.1⁻¹)).card:ℝ))
    (hmark : ρ*(n:ℝ)*A*q.1⁻¹≤∑ i,exp (-hazard a (y i)/q.1⁻¹)) : False := by
  let M := first hn y
  let d (i : Fin n) := y i-M
  have hM : 0≤M := by obtain ⟨i,hi⟩ := first_witness hn y; unfold M; rw [hi]; exact hy i
  have hd (i : Fin n) : 0≤d i := sub_nonneg.mpr (first_le hn y i)
  have hdh (i : Fin n) : d i≤hazard a (y i) := by
    have H := hazard_ge_dist ha (x:=0) (y:=y i) le_rfl (hy i)
    simp [hazard] at H
    unfold d
    change y i≤hazard a (y i) at H
    linarith
  have hcount' : (3/2)*(n:ℝ)*A*q.1⁻¹≤
      ((Finset.univ.filter (fun i ↦ d i≤2*q.1⁻¹)).card:ℝ) := by
    apply hcount.trans
    apply Nat.cast_le.mpr
    apply Finset.card_le_card
    intro i hi
    obtain ⟨hi1,hi2⟩ := Finset.mem_filter.mp hi
    exact Finset.mem_filter.mpr ⟨hi1,(hdh i).trans hi2⟩
  have hmark' : ρ*(n:ℝ)*A*q.1⁻¹≤∑ i,exp (-d i/q.1⁻¹) := by
    apply hmark.trans
    apply Finset.sum_le_sum
    intro i _
    exact exp_le_exp.mpr (div_le_div_of_nonneg_right (neg_le_neg (hdh i)) (inv_nonneg.mpr hq.1.1.le))
  have H := width_excluded hn d hd hA (inv_pos.mpr hq.1.1) hρ hρ1 hρgap
    (b:=q.2.1-M) hcount' hmark'
  obtain ⟨hv,hs⟩ := contact_gain hn y hq
  have he (i : Fin n) : ((q.2.1-M)-d i)/q.1⁻¹=q.1*(q.2.1-y i) := by rw [div_inv_eq_mul]; unfold d; ring
  simp_rw [he] at H
  change _ ≤ drift hn y (q.1*q.2.2)*(q.2.1-M) at hs
  have hs' := hs.trans (mul_le_mul_of_nonneg_right hD hv.le)
  change (∑ i,sp (q.1*(q.2.1-y i)))≤(n:ℝ)*A*(q.2.1-M) at hs'
  linarith
theorem uniform_width (ha : 0<a) (s : IIDSample P (conditionalLaw a)) :
    ∀ η : ℝ≥0∞,0<η → ∃ L>0,∀ᶠ n in atTop,
      P {w | ∃ q : PGW.Param, (∃ hn : 0<n,competitive hn (fun i : Fin n ↦ s.obs i w) q) ∧
        L<(n:ℝ)*q.1⁻¹}<η := by
  intro η hη
  let _ := isProbabilityMeasure_expMeasure ha
  let _ := conditionalLaw_probability ha
  let t := hazardSample ha s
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
  obtain ⟨d,hd,J,hJ,hdrift⟩ := drift_event ha s hδ
  obtain ⟨G,hG,hcol⟩ := free_competitors_near ha s (a/δ) d (div_pos ha hδ) hd
  let W (n : ℕ) := G n∩J n
  have hW := GenGammaFreePowerConfine.failure_inter hG hJ
  refine ⟨L,hL,?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ),hW.eventually (Iio_mem_nhds hη3)] with n hn hnW
  let A := {w | ∃ v : ℝ,L/(n:ℝ)≤v ∧ a*v≤δ ∧
     PowerLayerWidthBounds.layerSum t n v w<b*(n:ℝ)*a*v}
  let B := {w | ∃ v : ℝ,L/(n:ℝ)≤v ∧ a*v≤δ ∧
      Twopiece3UniformCounts.count t n (Iic (2*v)) w<(7/4:ℝ)*(n:ℝ)*a*v}
  have hA : P A<η/3 := by
    have H := Disc2BurrCollar.contact_uniform ha hL hk hb hbc hc t hn
    have heq : (1/(1-δ-c)^2)/(a*L)*(1-k⁻¹)⁻¹=C₁/L := by unfold C₁; ring
    rw [heq] at H
    exact H.trans_lt hL1
  have hB : P B<η/3 := by
    have H := Disc2BurrCollar.count_uniform ha hL (q:=21/20) (b:=7/4) (c:=15/8)
      (by norm_num) (by norm_num) (by norm_num) hca t hn
    have heq : (2/(2/(1+2*δ)-15/8)^2)/(a*L)*(1-(21/20:ℝ)⁻¹)⁻¹=C₂/L := by unfold C₂; ring
    rw [heq] at H
    exact H.trans_lt hL2
  have hsub : {w | ∃ q : PGW.Param, (∃ hn : 0<n,competitive hn (fun i : Fin n ↦ s.obs i w) q) ∧
      L<(n:ℝ)*q.1⁻¹}⊆(W n)ᶜ∪A∪B := by
    intro w hw
    obtain ⟨q,⟨hn',hq⟩,hwidth⟩ := hw
    by_contra! H
    have hwW : w∈W n := by by_contra h; exact H (Or.inl (Or.inl h))
    have hy := (hdrift n w hn hwW.2).1
    have hc' := hcol n w hn hwW.1 q hq.1 (competitive_truth hn _ ha hy hq)
    obtain ⟨hpower,_,hbulk⟩ := hc'
    let v := q.1⁻¹
    let A₀ := a*(1+δ)
    have hD := (hdrift n w hn hwW.2).2 (q.1*q.2.2) (mul_pos hq.1.1 hq.1.2)
      (by linarith [(abs_lt.mp hbulk).2])
    have hv : 0<v := inv_pos.mpr hq.1.1
    have hvL : L/(n:ℝ)≤v := (div_le_iff₀ (Nat.cast_pos.mpr hn)).mpr (by linarith)
    have hvδ : a*v≤δ := by
      unfold v
      rw [← div_eq_mul_inv]
      exact (div_le_iff₀ hq.1.1).mpr (by nlinarith [(div_lt_iff₀ hδ).mp hpower])
    have hA₀ : A₀≤a*(1+δ) := le_rfl
    have hrawM : b*(n:ℝ)*a*v≤PowerLayerWidthBounds.layerSum t n v w :=
      le_of_not_gt fun h ↦ H (Or.inl (Or.inr ⟨v,hvL,hvδ,h⟩))
    have hrawC : (7/4:ℝ)*(n:ℝ)*a*v≤Twopiece3UniformCounts.count t n (Iic (2*v)) w :=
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
    have hMM : ρ*(n:ℝ)*A₀*v≤PowerLayerWidthBounds.layerSum t n v w := by nlinarith only [hm,hrawM]
    have hCC : (3/2:ℝ)*(n:ℝ)*A₀*v≤Twopiece3UniformCounts.count t n (Iic (2*v)) w := by nlinarith only [hcc,hrawC]
    rw [count_eq ha] at hCC
    rw [mark_eq] at hMM
    have hD' : drift hn (fun i : Fin n ↦ s.obs i w) (q.1*q.2.2)≤(n:ℝ)*A₀ := by unfold drift A₀; nlinarith only [hD]
    exact width_clearance hn _ ha hy hq (by unfold A₀; positivity) hD' hρ hρ1 hρgap hCC hMM
  calc
    _ ≤ P ((W n)ᶜ∪A∪B) := measure_mono hsub
    _ ≤ P (W n)ᶜ+P A+P B := (measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)
    _ < η/3+η/3+η/3 := ENNReal.add_lt_add (ENNReal.add_lt_add hnW hA) hB
    _ = η := by
      rw [← ENNReal.add_div,← ENNReal.add_div,← two_mul,← add_one_mul]
      norm_num
      rw [mul_comm (3:ℝ≥0∞) η,ENNReal.mul_div_cancel_right (by norm_num : (3:ℝ≥0∞)≠0) (by norm_num : (3:ℝ≥0∞)≠∞)]


#print axioms uniform_width
end Asymptotics.LeftPGWThresholdWidth
