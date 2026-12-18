module
public import Asymptotics.Families.TukeyFractionalCenter
public import Asymptotics.Families.ParetoClanFractionalScore
import all Asymptotics.Edge.General
import Asymptotics.Endpoint.GPDJointLimit
import Asymptotics.Endpoint.PowerBetaGaussian

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.TukeyFractionalCenter
open Edge SupportEdgeTruncation

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {ν : Measure ℝ} [IsProbabilityMeasure ν] {c α : ℝ}

theorem weaker_pole_shift_bound {κ C : ℝ} (hk1 : κ≤1) (hC : 0≤C)
    {f : ℝ→ℝ} (hf : ∀ d∈Ioc (0:ℝ) 1,DifferentiableAt ℝ f d)
    (hb : ∀ d∈Ioc (0:ℝ) 1, |deriv f d|≤C*d^(κ-2))
    {d z B : ℝ} (hB : 1≤B) (hd : d∈Ioc (0:ℝ) 1) (hz : z∈Icc (d/B) 1) :
    |f z-f d|≤C*B^(2-κ)*d^(κ-2)*|z-d| := by
  have hB0 : 0<B := by linarith
  have hdiff (x : ℝ) (hx : x∈Icc (d/B) 1) : DifferentiableAt ℝ f x :=
    hf x ⟨(div_pos hd.1 hB0).trans_le hx.1,hx.2⟩
  have hbound (x : ℝ) (hx : x∈Icc (d/B) 1) :
      ‖deriv f x‖≤C*B^(2-κ)*d^(κ-2) := by
    rw [Real.norm_eq_abs]
    apply (hb x ⟨(div_pos hd.1 hB0).trans_le hx.1,hx.2⟩).trans
    apply (mul_le_mul_of_nonneg_left (rpow_le_rpow_of_nonpos (div_pos hd.1 hB0) hx.1 (by linarith)) hC).trans_eq
    rw [div_rpow hd.1.le hB0.le,div_eq_mul_inv,←rpow_neg hB0.le,neg_sub]
    ring
  have h := Convex.norm_image_sub_le_of_norm_deriv_le hdiff hbound (convex_Icc _ _)
    (show d∈Icc (d/B) 1 from ⟨div_le_self hd.1.le hB,hd.2⟩) hz
  simpa only [Real.norm_eq_abs] using h

/-- Shift of the true remainder in the radius chart, including
inward trial values. Points within a vanishing Poisson-scaled
distance of the trial contact are controlled separately. -/
theorem weaker_pole_radius_shift (he : EdgeLaw ν c α) {p : ℝ→ℝ} (hp : EdgeDensity ν c α p)
    (ha : 1<α) (ha2 : α<2) {κ C : ℝ} (hk : 0<κ) (hk1 : κ≤1) (hC : 0≤C)
    (hsupp : ∀ᵐ d ∂ν,d∈Ioc (0:ℝ) 1)
    {f : ℝ→ℝ} (hf : ∀ d∈Ioc (0:ℝ) 1,DifferentiableAt ℝ f d)
    (hb : ∀ d∈Ioc (0:ℝ) 1, |deriv f d|≤C*d^(κ-2)) (s : IIDSample P ν)
    (v ε : ℝ) (hε : 0<ε) :
    Tendsto (fun n ↦ P.real {ω | Edge.feasible (scale c α n) n (fun i ↦ s.obs i ω) v ∧
      ε≤ |(∑ i∈Finset.range n,(f ((s.obs i ω+v/scale c α n)/(1+v/scale c α n))-f (s.obs i ω)))/scale c α n|})
      atTop (𝓝 0) := by
  let r := scale c α
  rw [tendsto_order]
  refine ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le measureReal_nonneg,?_⟩
  intro η hη
  obtain ⟨δ,hδ,hnear⟩ := ParetoClanFractionalScore.near_contact_limit_small he s v (η/3) (by positivity)
  obtain ⟨m,hm,hmin⟩ := ParetoClanFractionalScore.near_contact_limit_small he s 0 (η/3) (by positivity)
  let B := 2*(1+|v|/δ)
  have hB : 1≤B := by dsimp [B]; linarith [div_nonneg (abs_nonneg v) hδ.le]
  let K := C*B^(2-κ)* (2*|v|)
  have hK : 0≤K := mul_nonneg (mul_nonneg hC (rpow_nonneg (by linarith) _)) (by positivity)
  let G (n : ℕ) (d : ℝ) := K/(r n)^2*(Ioi (m/r n)).indicator (fun d ↦ d^(κ-2)) d
  have hGm (n : ℕ) : Measurable (G n) :=
    ((show Measurable (fun d : ℝ ↦ d^(κ-2)) by fun_prop).indicator measurableSet_Ioi).const_mul _
  have hr0 : r 0=0 := by unfold r scale; simp [Real.zero_rpow (inv_ne_zero he.exponent_pos.ne')]
  have hGi (n : ℕ) : Integrable (G n) ν := by
    by_cases hn : 0<n
    · exact ((integrable_indicator_iff measurableSet_Ioi).mpr
        (power_above_integrable (ν:=ν) (div_pos hm (scale_pos he hn)) (by linarith : κ≤2))).const_mul _
    · have hn' : n=0 := by omega
      subst n
      have h : G 0=fun _ ↦ 0 := by funext d; simp [G,hr0]
      rw [h]
      exact integrable_const 0
  have hGn (n : ℕ) : ∀ᵐ d ∂ν,0≤G n d := by
    filter_upwards [he.distance_pos] with d hd
    unfold G
    by_cases hmem : d∈Ioi (m/r n)
    · rw [indicator_of_mem hmem]
      exact mul_nonneg (div_nonneg hK (sq_nonneg _)) (rpow_nonneg hd.le _)
    · simp only [indicator_of_notMem hmem,mul_zero,le_refl]
  have hGmean : Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ d,G n d ∂ν)) atTop (𝓝 0) := by
    have h := (truncated_power_small he hp ha ha2 hk (by linarith) hm).const_mul K
    rw [mul_zero] at h
    apply h.congr
    intro n
    unfold G
    rw [integral_const_mul,integral_indicator measurableSet_Ioi]
    change K*((n:ℝ)/(r n)^2*(∫ d in Ioi (m/r n),d^(κ-2) ∂ν))=_
    ring
  let A (n : ℕ) (ω : Ω) := ∑ i∈Finset.range n,G n (s.obs i ω)
  have hA : TendstoInMeasure P A atTop (fun _ ↦ 0) :=
    nonnegativeRows_negligible s hGm hGi hGn hGmean
  have hE := (tendstoInMeasure_iff_measureReal_norm.mp hA ε hε).eventually
    (Iio_mem_nhds (show 0<η/3 by positivity))
  have hpos : ∀ᵐ ω ∂P,∀ i,s.obs i ω∈Ioc (0:ℝ) 1 := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff measurableSet_Ioc.mem).mpr hsupp
  have hR : Tendsto (fun n : ℕ ↦ 1+v/r n) atTop (𝓝 1) := by
    have h := (scale_tendsto he).inv_tendsto_atTop
    change Tendsto (fun n : ℕ ↦ (r n)⁻¹) atTop (𝓝 0) at h
    simpa [div_eq_mul_inv] using (h.const_mul v).const_add 1
  filter_upwards [hnear,hmin,hE,eventually_gt_atTop (0:ℕ),
    hR.eventually (Ioo_mem_nhds (show (1/2:ℝ)<1 by norm_num) (show (1:ℝ)<2 by norm_num))]
    with n hnear' hmin' hE' hn hrange
  have hr := scale_pos he hn
  have hr' : 0<r n := hr
  let R := 1+v/r n
  have hR1 : 1/2<R := hrange.1
  have hR2 : R<2 := hrange.2
  have hRp : 0<R := by linarith
  let E := {ω | ε≤‖A n ω-0‖}
  let F := {ω | ∃ i : Fin n,0<r n*s.obs i ω+v ∧ r n*s.obs i ω+v≤δ}
  let H := {ω | ∃ i : Fin n,0<r n*s.obs i ω+0 ∧ r n*s.obs i ω+0≤m}
  have hsub : {ω | Edge.feasible (r n) n (fun i ↦ s.obs i ω) v ∧
      ε≤ |(∑ i∈Finset.range n,(f ((s.obs i ω+v/r n)/R)-f (s.obs i ω)))/r n|} ≤ᵐ[P] (E∪F)∪H := by
    filter_upwards [hpos] with ω hw
    rintro ⟨hfeas,herr⟩
    by_contra hbad
    have hgap (i : ℕ) (hi : i∈Finset.range n) : δ<r n*s.obs i ω+v :=
      lt_of_not_ge fun h ↦ hbad (Or.inl (Or.inr ⟨⟨i,Finset.mem_range.mp hi⟩,
        hfeas i (Finset.mem_range.mp hi),h⟩))
    have htruth (i : ℕ) (hi : i∈Finset.range n) : m/r n<s.obs i ω := by
      apply (div_lt_iff₀ hr).mpr
      by_contra! hh
      exact hbad (Or.inr ⟨⟨i,Finset.mem_range.mp hi⟩,by linarith [mul_pos hr (hw i).1],by linarith⟩)
    have hbound (i : ℕ) (hi : i∈Finset.range n) :
        |f ((s.obs i ω+v/r n)/R)-f (s.obs i ω)|/r n ≤ G n (s.obs i ω) := by
      let d := s.obs i ω
      let z := (d+v/r n)/R
      have hd : d∈Ioc (0:ℝ) 1 := hw i
      have h' : δ/r n<d+v/r n := by
        apply (div_lt_iff₀ hr).mpr
        have hh := hgap i hi
        rwa [show (d+v/r n)*r n=r n*d+v by rw [add_mul,div_mul_cancel₀ _ hr'.ne',mul_comm d]]
      have hposz : 0<d+v/r n := (div_pos hδ hr).trans h'
      have hratio : d/(1+|v|/δ)≤d+v/r n := by
        apply (div_le_iff₀ (show 0<1+|v|/δ by positivity)).mpr
        have hm' := mul_le_mul_of_nonneg_left h'.le (div_nonneg (abs_nonneg v) hδ.le)
        rw [show |v|/δ*(δ/r n)=|v|/r n by field_simp [hδ.ne']] at hm'
        have hh : -v/r n≤|v|/r n := div_le_div_of_nonneg_right (by linarith [neg_abs_le v]) hr.le
        rw [mul_add,mul_one,mul_comm (d+v/r n)]
        rw [neg_div] at hh
        linarith
      have hz : z∈Icc (d/B) 1 := by
        constructor
        · calc
            d/B = (d/(1+|v|/δ))/2 := by unfold B; rw [mul_comm 2,div_mul_eq_div_div]
            _ ≤ (d+v/r n)/2 := div_le_div_of_nonneg_right hratio (by norm_num)
            _ ≤ z := div_le_div_of_nonneg_left hposz.le hRp hR2.le
        · apply (div_le_iff₀ hRp).mpr
          unfold R
          linarith [hd.2]
      have hdif : |z-d|≤2*|v|/r n := by
        have he : z-d=(v/r n)*(1-d)/R := by
          apply (eq_div_iff hRp.ne').mpr
          unfold z
          rw [sub_mul,div_mul_cancel₀ _ hRp.ne']
          unfold R
          ring
        rw [he,abs_div,abs_of_pos hRp,abs_mul,abs_div,abs_of_pos hr,
          abs_of_nonneg (show 0≤1-d by linarith [hd.2])]
        calc
          _ ≤ (|v|/r n*1)/R := div_le_div_of_nonneg_right
            (mul_le_mul_of_nonneg_left (by linarith [hd.1]) (div_nonneg (abs_nonneg v) hr.le)) hRp.le
          _ ≤ (|v|/r n*1)/(1/2) := div_le_div_of_nonneg_left (by positivity) (by norm_num) hR1.le
          _ = _ := by ring
      have hh := weaker_pole_shift_bound hk1 hC hf hb hB hd hz
      apply (div_le_div_of_nonneg_right hh hr.le).trans
      have hk' : 0≤C*B^(2-κ)*d^(κ-2) := mul_nonneg (mul_nonneg hC (rpow_nonneg (by linarith) _)) (rpow_nonneg hd.1.le _)
      apply (div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left hdif hk') hr.le).trans_eq
      unfold G K
      rw [indicator_of_mem (show d∈Ioi (m/r n) from htruth i hi)]
      ring
    have herr' : |(∑ i∈Finset.range n,(f ((s.obs i ω+v/r n)/R)-f (s.obs i ω)))/r n|≤A n ω := by
      rw [abs_div,abs_of_pos hr]
      apply (div_le_div_of_nonneg_right (Finset.abs_sum_le_sum_abs _ _) hr.le).trans
      rw [Finset.sum_div]
      exact Finset.sum_le_sum (fun i hi ↦ hbound i hi)
    have hlt : |A n ω|<ε := by
      by_contra! hh
      exact hbad (Or.inl (Or.inl (by change ε≤‖A n ω-0‖; simpa using hh)))
    linarith [le_abs_self (A n ω)]
  have hE'' : P.real E<η/3 := hE'
  have hF' : P.real F<η/3 := hnear'
  have hH' : P.real H<η/3 := hmin'
  exact (ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono_ae hsub)).trans_lt
    ((measureReal_union_le _ _).trans_lt (by linarith [measureReal_union_le (μ:=P) E F]))

end Asymptotics.TukeyFractionalCenter
end
