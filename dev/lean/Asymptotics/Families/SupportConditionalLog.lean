module

public import Asymptotics.Families.SupportConditionalFar
public import Asymptotics.Families.SupportEdgeSpacing
public import Asymptotics.Families.NSBetaMixedUniform
import all UnivariateML.Family.Endpoint

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.SupportConditionalLog

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} [IsProbabilityMeasure ν] {c α : ℝ}

/-- The singular moving-edge log statistic is unchanged at root-n scale
after deleting the minimum and shifting the remaining gaps. This covers
all positive exponents below two; the inverse first moment may be
infinite. -/
theorem deleted_change_negligible (he : Edge.EdgeLaw ν c α) {p : ℝ→ℝ}
    (hp : Edge.EdgeDensity ν c α p) (hα : α<2) (s : IIDSample P ν)
    (hties : ∀ᵐ w ∂P,Function.Injective (fun i ↦ s.obs i w))
    (ε : ℝ) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
      ε≤|(sqrt (n:ℝ))⁻¹*(∑ i ∈ Finset.univ.erase j,
        (log (s.obs i w-Threshold.sampleMin s n w)-log (s.obs i w)))|})
      atTop (𝓝 0) := by
  have hmin : α/2<min α 1 := lt_min (by linarith [he.exponent_pos]) (by linarith)
  let q := (α/2+min α 1)/2
  have hq : α/2<q := by dsimp [q]; linarith
  have hqα : q<α := by dsimp [q]; linarith [min_le_left α 1,he.exponent_pos]
  have hq0 : 0<q := by dsimp [q]; linarith [he.exponent_pos]
  have hq1 : q≤1 := by dsimp [q]; linarith [min_le_right α 1]
  have H := SupportConditionalFar.far_component_negligible he hp hq hqα s
  rw [tendsto_order]
  refine ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨η',hη',hη''⟩ : ∃ η' : ℝ,0<η' ∧ ENNReal.ofReal η'+ENNReal.ofReal η'<η := by
    by_cases h : η=⊤
    · exact ⟨1,one_pos,by simp [h]⟩
    · refine ⟨η.toReal/3,by positivity [ENNReal.toReal_pos hη.ne' h],?_⟩
      rw [← ENNReal.ofReal_add (by positivity) (by positivity)]
      calc
        _ < ENNReal.ofReal η.toReal := (ENNReal.ofReal_lt_ofReal_iff (ENNReal.toReal_pos hη.ne' h)).mpr (by linarith [ENNReal.toReal_pos hη.ne' h])
        _ = η := ENNReal.ofReal_toReal h
  obtain ⟨W,hW,hclear⟩ := SupportEdgeSpacing.relative_clearance he hp s hties η' hη'
  have hW0 : 0<W := by linarith
  have hprob := (tendstoInMeasure_iff_norm.mp H (ε/W) (div_pos hε hW0)).eventually
    (Iio_mem_nhds (ENNReal.ofReal_pos.mpr hη'))
  have hpos : ∀ᵐ w ∂P,∀ i,0<s.obs i w := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (show Measurable (fun x : ℝ ↦ 0<x) by fun_prop)).mpr he.distance_pos
  filter_upwards [hclear,hprob,eventually_gt_atTop (0:ℕ)] with n hC hP hn
  let A := {w | ¬∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
    ∀ i : Fin n,i≠j → s.obs i w/W≤s.obs i w-Threshold.sampleMin s n w}
  let B := {w | ε/W≤‖sqrt (n:ℝ)*(Threshold.sampleMin s n w)^q*
    empiricalMean s (fun x ↦ x^(-q)) n w-0‖}
  have hA : P A<ENNReal.ofReal η' := by
    have ht : (ENNReal.ofReal η').toReal=η' := ENNReal.toReal_ofReal hη'.le
    exact (ENNReal.toReal_lt_toReal (measure_ne_top _ _) ENNReal.ofReal_ne_top).mp
      (by rw [ht]; exact hC)
  have hB : P B<ENNReal.ofReal η' := hP
  have hsub : {w | ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
      ε≤|(sqrt (n:ℝ))⁻¹*(∑ i ∈ Finset.univ.erase j,
        (log (s.obs i w-Threshold.sampleMin s n w)-log (s.obs i w)))|} ≤ᵐ[P] A∪B := by
    filter_upwards [hpos,hties] with w hw ht
    rintro ⟨j,hj,herr⟩
    by_cases hAw : w∈A
    · exact Or.inl hAw
    right
    obtain ⟨k,hk,hgap⟩ : ∃ k : Fin n,s.obs k w=Threshold.sampleMin s n w ∧
      ∀ i : Fin n,i≠k → s.obs i w/W≤s.obs i w-Threshold.sampleMin s n w := by
        exact not_not.mp hAw
    have hkj : k=j := Fin.ext (ht (hk.trans hj.symm))
    subst k
    let m := Threshold.sampleMin s n w
    have hm : 0<m := by dsimp [m]; rw [← hj]; exact hw j
    have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
    have hbound (i : Fin n) (hi : i∈Finset.univ.erase j) :
        |log (s.obs i w-m)-log (s.obs i w)|≤W*(m^q*(s.obs i w)^(-q)) := by
      have hd := hw i
      have hg := hgap i (Finset.mem_erase.mp hi).1
      have hg' : 0<s.obs i w-m := (div_pos hd hW0).trans_le hg
      have h := NSBetaMixedUniform.log_shift_ratio hd (B:=W) (u:=-m)
        (by linarith) (by simpa only [← sub_eq_add_neg] using hg)
      rw [← sub_eq_add_neg,abs_neg,abs_of_pos hm] at h
      have hx : 0<m/s.obs i w := div_pos hm hd
      have hx1 : m/s.obs i w≤1 := (div_le_iff₀ hd).mpr (by linarith)
      have hpow : m/s.obs i w≤(m/s.obs i w)^q := by
        calc
          _ = (m/s.obs i w)^(1:ℝ) := (Real.rpow_one _).symm
          _ ≤ _ := Real.rpow_le_rpow_of_exponent_ge hx hx1 hq1
      apply h.trans
      rw [Real.div_rpow hm.le hd.le,show m^q/(s.obs i w)^q=m^q*(s.obs i w)^(-q) by rw [Real.rpow_neg hd.le,div_eq_mul_inv]] at hpow
      rw [mul_div_assoc]
      exact mul_le_mul_of_nonneg_left hpow hW0.le
    have hsum := (Finset.abs_sum_le_sum_abs (fun i : Fin n ↦ log (s.obs i w-m)-log (s.obs i w))
      (Finset.univ.erase j)).trans
      (Finset.sum_le_sum hbound)
    have hnonneg (i : Fin n) : 0≤W*(m^q*(s.obs i w)^(-q)) :=
      mul_nonneg hW0.le (mul_nonneg (Real.rpow_nonneg hm.le _) (Real.rpow_nonneg (hw i).le _))
    have hsum' := hsum.trans (Finset.sum_le_sum_of_subset_of_nonneg (Finset.erase_subset _ _)
      (fun i _ _ ↦ hnonneg i))
    rw [← Finset.mul_sum,← Finset.mul_sum] at hsum'
    rw [abs_mul,abs_of_pos (inv_pos.mpr hs)] at herr
    have hE := herr.trans (mul_le_mul_of_nonneg_left hsum' (inv_nonneg.mpr hs.le))
    have hEq : (sqrt (n:ℝ))⁻¹*(W*(m^q*∑ i : Fin n,(s.obs i w)^(-q))) =
        W*(sqrt (n:ℝ)*m^q*empiricalMean s (fun x ↦ x^(-q)) n w) := by
      unfold empiricalMean
      rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (s.obs i w)^(-q))]
      simp only [smul_eq_mul]
      have hn' : (n:ℝ)≠0 := Nat.cast_ne_zero.mpr hn.ne'
      field_simp [hs.ne',hn']
      ring_nf
      rw [sq_sqrt (Nat.cast_nonneg n)]
    rw [hEq] at hE
    change ε/W≤‖sqrt (n:ℝ)*m^q*empiricalMean s (fun x ↦ x^(-q)) n w-0‖
    rw [sub_zero,Real.norm_eq_abs]
    apply (div_le_iff₀ hW0).mpr
    exact hE.trans (by simpa [mul_comm] using
      mul_le_mul_of_nonneg_left (le_abs_self (sqrt (n:ℝ)*m^q*empiricalMean s (fun x ↦ x^(-q)) n w)) hW0.le)
  exact ((measure_mono_ae hsub).trans (measure_union_le _ _)).trans_lt
    ((add_le_add hA.le hB.le).trans_lt hη'')


/-- The deleted minimum's own log statistic is negligible when the
original gaps are bounded by one. -/
theorem deleted_min_log_negligible (he : Edge.EdgeLaw ν c α) (s : IIDSample P ν)
    (hbounded : ∀ᵐ x ∂ν,x≤1) :
    TendstoInMeasure P (fun (n : ℕ) w ↦ (sqrt (n:ℝ))⁻¹*log (Threshold.sampleMin s n w))
      atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  rw [tendsto_order]
  refine ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨η',hη',hη''⟩ : ∃ η' : ℝ,0<η' ∧ ENNReal.ofReal η'<η := by
    by_cases h : η=⊤
    · exact ⟨1,one_pos,by simp [h]⟩
    · refine ⟨η.toReal/2,by positivity [ENNReal.toReal_pos hη.ne' h],?_⟩
      calc
        _ < ENNReal.ofReal η.toReal := (ENNReal.ofReal_lt_ofReal_iff (ENNReal.toReal_pos hη.ne' h)).mpr
          (by linarith [ENNReal.toReal_pos hη.ne' h])
        _ = η := ENNReal.ofReal_toReal h
  let l := (η'/2)^α⁻¹
  have hl : 0<l := Real.rpow_pos_of_pos (by positivity) _
  have hlη : l^α<η' := by
    unfold l
    rw [Real.rpow_inv_rpow (by positivity : 0≤η'/2) he.exponent_pos.ne']
    linarith
  have hsmall := (Edge.scaled_tail he l hl).eventually (Iio_mem_nhds hlη)
  have hpow : Tendsto (fun n : ℕ ↦ log (n:ℝ)/sqrt (n:ℝ)) atTop (𝓝 0) := by
    rw [show (fun n : ℕ ↦ log (n:ℝ)/sqrt (n:ℝ)) =
      (fun x : ℝ ↦ log x/x^(1/2:ℝ)) ∘ (fun n : ℕ ↦ (n:ℝ)) by ext n; rw [Function.comp_apply,Real.sqrt_eq_rpow]]
    apply Filter.Tendsto.comp _ tendsto_natCast_atTop_atTop
    exact (isLittleO_log_rpow_atTop (by norm_num : (0:ℝ)<1/2)).tendsto_div_nhds_zero
  have hsc : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  have hD : Tendsto (fun n : ℕ ↦ (α⁻¹*log c-log l)/sqrt (n:ℝ)+
      α⁻¹*(log (n:ℝ)/sqrt (n:ℝ))) atTop (𝓝 0) := by
    simpa [div_eq_mul_inv] using ((hsc.inv_tendsto_atTop.const_mul (α⁻¹*log c-log l)).add
      (hpow.const_mul α⁻¹))
  have hpos : ∀ᵐ w ∂P,∀ i,0<s.obs i w ∧ s.obs i w≤1 := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (show Measurable (fun x : ℝ ↦ 0<x ∧ x≤1) by fun_prop)).mpr
      (he.distance_pos.and hbounded)
  filter_upwards [SupportEdgeSpacing.small_minimum_bound he s hl,hsmall,
    hD.eventually (Iio_mem_nhds hε),eventually_gt_atTop (0:ℕ)] with n hmin hsm hD hn
  have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hr := Edge.scale_pos he hn
  have hsub : {w | ε≤‖(sqrt (n:ℝ))⁻¹*log (Threshold.sampleMin s n w)-0‖} ≤ᵐ[P]
      {w | Edge.scale c α n*Threshold.sampleMin s n w≤l} := by
    filter_upwards [hpos] with w hw
    intro h
    obtain ⟨i,hi⟩ := (UnivariateML.Endpoint.min_spec hn (fun i : Fin n ↦ s.obs i w)).2
    rw [← Threshold.sampleMin_eq_fin s hn] at hi
    have hm : 0<Threshold.sampleMin s n w := by rw [← hi]; exact (hw i).1
    have hm1 : Threshold.sampleMin s n w≤1 := by rw [← hi]; exact (hw i).2
    change Edge.scale c α n*Threshold.sampleMin s n w≤l
    by_contra! H
    have H' : l/Edge.scale c α n≤Threshold.sampleMin s n w :=
      (div_le_iff₀ hr).mpr (by linarith)
    have hlog := Real.log_le_log (div_pos hl hr) H'
    rw [Real.log_div hl.ne' hr.ne',Edge.scale,Real.log_rpow
      (mul_pos he.coefficient_pos (Nat.cast_pos.mpr hn)),Real.log_mul he.coefficient_pos.ne'
        (Nat.cast_ne_zero.mpr hn.ne')] at hlog
    change ε≤‖(sqrt (n:ℝ))⁻¹*log (Threshold.sampleMin s n w)-0‖ at h
    rw [sub_zero,Real.norm_eq_abs,abs_mul,abs_of_pos (inv_pos.mpr hs),
      abs_of_nonpos (Real.log_nonpos hm.le hm1)] at h
    have hh := mul_le_mul_of_nonneg_left
      (show -log (Threshold.sampleMin s n w)≤α⁻¹*(log c+log (n:ℝ))-log l by linarith)
      (inv_nonneg.mpr hs.le)
    have heq : (sqrt (n:ℝ))⁻¹*(α⁻¹*(log c+log (n:ℝ))-log l)=
      (α⁻¹*log c-log l)/sqrt (n:ℝ)+α⁻¹*(log (n:ℝ)/sqrt (n:ℝ)) := by ring
    rw [heq] at hh
    exact hD.not_ge (h.trans hh)
  apply (measure_mono_ae hsub).trans_lt
  have h : P.real {w | Edge.scale c α n*Threshold.sampleMin s n w≤l}<η' := hmin.trans_lt hsm
  exact ((ENNReal.toReal_lt_toReal (measure_ne_top _ _) ENNReal.ofReal_ne_top).mp
    (by rw [ENNReal.toReal_ofReal hη'.le]; exact h)).trans hη''

/-- The deleted minimum's own logarithm is negligible also for unbounded
positive observations in nonregular regimes. -/
theorem deleted_min_log_negligible_unbounded (he : Edge.EdgeLaw ν c α) (hα : α<2) (s : IIDSample P ν) :
    TendstoInMeasure P (fun (n : ℕ) w ↦ (sqrt (n:ℝ))⁻¹*log (Threshold.sampleMin s n w))
      atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  rw [tendsto_order]
  refine ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨η',hη',hη''⟩ : ∃ η' : ℝ,0<η' ∧ ENNReal.ofReal η'+ENNReal.ofReal η'<η := by
    by_cases h : η=⊤
    · exact ⟨1,one_pos,by simp [h]⟩
    · refine ⟨η.toReal/3,by positivity [ENNReal.toReal_pos hη.ne' h],?_⟩
      rw [← ENNReal.ofReal_add (by positivity) (by positivity)]
      calc
        _ < ENNReal.ofReal η.toReal := (ENNReal.ofReal_lt_ofReal_iff (ENNReal.toReal_pos hη.ne' h)).mpr
          (by linarith [ENNReal.toReal_pos hη.ne' h])
        _ = η := ENNReal.ofReal_toReal h
  let l := (η'/2)^α⁻¹
  have hl : 0<l := Real.rpow_pos_of_pos (by positivity) _
  have hlη : l^α<η' := by
    unfold l
    rw [Real.rpow_inv_rpow (by positivity : 0≤η'/2) he.exponent_pos.ne']
    linarith
  have hsmall := (Edge.scaled_tail he l hl).eventually (Iio_mem_nhds hlη)
  have hpow : Tendsto (fun n : ℕ ↦ log (n:ℝ)/sqrt (n:ℝ)) atTop (𝓝 0) := by
    rw [show (fun n : ℕ ↦ log (n:ℝ)/sqrt (n:ℝ)) =
      (fun x : ℝ ↦ log x/x^(1/2:ℝ)) ∘ (fun n : ℕ ↦ (n:ℝ)) by ext n; rw [Function.comp_apply,Real.sqrt_eq_rpow]]
    apply Filter.Tendsto.comp _ tendsto_natCast_atTop_atTop
    exact (isLittleO_log_rpow_atTop (by norm_num : (0:ℝ)<1/2)).tendsto_div_nhds_zero
  have hsc : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  have hD : Tendsto (fun n : ℕ ↦ (α⁻¹*log c-log l)/sqrt (n:ℝ)+
      α⁻¹*(log (n:ℝ)/sqrt (n:ℝ))) atTop (𝓝 0) := by
    simpa [div_eq_mul_inv] using ((hsc.inv_tendsto_atTop.const_mul (α⁻¹*log c-log l)).add
      (hpow.const_mul α⁻¹))
  have hpos : ∀ᵐ w ∂P,∀ i,0<s.obs i w := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (show Measurable (fun x : ℝ ↦ 0<x) by fun_prop)).mpr he.distance_pos
  have hupper := tendstoInMeasure_iff_norm.mp (SupportExtremePlugIn.minimum_rootN_negligible he hα s) 1 one_pos
  filter_upwards [SupportEdgeSpacing.small_minimum_bound he s hl,hsmall,
    hD.eventually (Iio_mem_nhds hε),hupper.eventually (Iio_mem_nhds (ENNReal.ofReal_pos.mpr hη')),eventually_gt_atTop (0:ℕ)] with n hmin hsm hD hupper hn
  have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hr := Edge.scale_pos he hn
  have hsub : {w | ε≤‖(sqrt (n:ℝ))⁻¹*log (Threshold.sampleMin s n w)-0‖} ≤ᵐ[P]
      {w | Edge.scale c α n*Threshold.sampleMin s n w≤l} ∪
      {w | 1≤‖sqrt (n:ℝ)*Threshold.sampleMin s n w-0‖} := by
    filter_upwards [hpos] with w hw
    intro h
    obtain ⟨i,hi⟩ := (UnivariateML.Endpoint.min_spec hn (fun i : Fin n ↦ s.obs i w)).2
    rw [← Threshold.sampleMin_eq_fin s hn] at hi
    have hm : 0<Threshold.sampleMin s n w := by rw [← hi]; exact hw i
    by_cases hm1 : Threshold.sampleMin s n w≤1
    · left
      change Edge.scale c α n*Threshold.sampleMin s n w≤l
      by_contra! H
      have H' : l/Edge.scale c α n≤Threshold.sampleMin s n w :=
        (div_le_iff₀ hr).mpr (by linarith)
      have hlog := Real.log_le_log (div_pos hl hr) H'
      rw [Real.log_div hl.ne' hr.ne',Edge.scale,Real.log_rpow
        (mul_pos he.coefficient_pos (Nat.cast_pos.mpr hn)),Real.log_mul he.coefficient_pos.ne'
          (Nat.cast_ne_zero.mpr hn.ne')] at hlog
      change ε≤‖(sqrt (n:ℝ))⁻¹*log (Threshold.sampleMin s n w)-0‖ at h
      rw [sub_zero,Real.norm_eq_abs,abs_mul,abs_of_pos (inv_pos.mpr hs),
        abs_of_nonpos (Real.log_nonpos hm.le hm1)] at h
      have hh := mul_le_mul_of_nonneg_left
        (show -log (Threshold.sampleMin s n w)≤α⁻¹*(log c+log (n:ℝ))-log l by linarith)
        (inv_nonneg.mpr hs.le)
      have heq : (sqrt (n:ℝ))⁻¹*(α⁻¹*(log c+log (n:ℝ))-log l)=
        (α⁻¹*log c-log l)/sqrt (n:ℝ)+α⁻¹*(log (n:ℝ)/sqrt (n:ℝ)) := by ring
      rw [heq] at hh
      exact hD.not_ge (h.trans hh)
    · right
      change 1≤‖sqrt (n:ℝ)*Threshold.sampleMin s n w-0‖
      rw [sub_zero,Real.norm_eq_abs,abs_of_nonneg (mul_nonneg hs.le hm.le)]
      have hs1 : 1≤sqrt (n:ℝ) := by
        rw [le_sqrt (by norm_num) (Nat.cast_nonneg n)]
        norm_num
        exact_mod_cast hn
      nlinarith [mul_le_mul_of_nonneg_right hs1 hm.le]
  have h : P.real {w | Edge.scale c α n*Threshold.sampleMin s n w≤l}<η' := hmin.trans_lt hsm
  have h' := (ENNReal.toReal_lt_toReal (measure_ne_top _ _) ENNReal.ofReal_ne_top).mp
    (by rw [ENNReal.toReal_ofReal hη'.le]; exact h)
  exact ((measure_mono_ae hsub).trans (measure_union_le _ _)).trans_lt
    ((add_le_add h'.le hupper.le).trans_lt hη'')

end Asymptotics.SupportConditionalLog
