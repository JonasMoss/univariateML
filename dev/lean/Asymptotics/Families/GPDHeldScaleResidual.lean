module

public import Asymptotics.Families.GPDHeldShapeJointSupport
import all Asymptotics.Families.GPDHeldShapeJointSupport
import all Asymptotics.Endpoint.GPDJoint
import all Asymptotics.Endpoint.PowerBeta
import all UnivariateML.Family.Endpoint

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.Endpoint.GPDJoint
open Asymptotics.Threshold
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The residual oracle differs from the uncentered oracle by only
the minimum and the harmless positive finite-sample perturbation. -/
theorem heldScale_residualFit_compare {n : ℕ} (hn : 0<n) {α b m : ℝ} (hα : 1<α)
    (x : Fin n→ℝ) (hx : ∀ i,0<x i ∧ x i<1) (hm : 0≤m) (hmh : m≤1/2)
    (hmin : ∀ i,m≤x i) (hex : ∃ i,m=x i)
    (hb : ∀ i,x i<b) (hs : endpointScore α x b=0) :
    |residualFit α hn (fun i ↦ -Real.log (1-x i))-b| ≤
      α*((n:ℝ)+1)⁻¹+2*(α+b)*m := by
  let d : ℝ := ((n:ℝ)+1)⁻¹
  have hd : 0<d := by dsimp [d]; positivity
  have hpos : 0<1-m := by linarith
  let y (i : Fin n) := (x i-m)/(1-m)+d
  let z (i : Fin n) := x i/(1-m)
  let c := d-m/(1-m)
  have hy (i : Fin n) : 0<y i :=
    add_pos_of_nonneg_of_pos (div_nonneg (sub_nonneg.mpr (hmin i)) hpos.le) hd
  have hz (i : Fin n) : 0<z i := div_pos (hx i).1 hpos
  have he (i : Fin n) : y i=z i+c := by dsimp [y,z,c]; ring
  have hnorm : residualFit α hn (fun i ↦ -Real.log (1-x i))=fit α y := by
    unfold residualFit
    have hM : UnivariateML.Endpoint.sampleMin hn (fun i ↦ -Real.log (1-x i)) =
        -Real.log (1-m) := by
      obtain ⟨j,hj⟩ := hex
      unfold UnivariateML.Endpoint.sampleMin
      apply le_antisymm
      · rw [hj]
        exact Finset.min'_le _ _ (Finset.mem_image.mpr ⟨j,Finset.mem_univ _,rfl⟩)
      · apply Finset.le_min'
        intro v hv
        obtain ⟨i,_,rfl⟩ := Finset.mem_image.mp hv
        exact neg_le_neg (Real.log_le_log (sub_pos.mpr (hx i).2) (by linarith [hmin i]))
    rw [hM]
    congr 1
    funext i
    dsimp [y,d]
    rw [show -(-Real.log (1-x i) - -Real.log (1-m))=
        Real.log (1-x i)-Real.log (1-m) by ring,
      ← Real.log_div (sub_pos.mpr (hx i).2).ne' hpos.ne',
      Real.exp_log (div_pos (sub_pos.mpr (hx i).2) hpos)]
    field_simp
    ring
  let B := b/(1-m)
  let Y := fit α y
  have hY := fit_root hn hα y hy
  have hB : ∀ i,z i<B := fun i ↦ (div_lt_div_iff_of_pos_right hpos).mpr (hb i)
  have hsB : endpointScore α z B=0 := by
    unfold endpointScore at hs ⊢
    have h (i : Fin n) : z i/(B-z i)=x i/(b-x i) := by
      dsimp [z,B]
      rw [← sub_div,div_div_div_cancel_right₀ hpos.ne']
    simpa only [h] using hs
  have hc : |Y-B|≤α*|c| := by
    by_cases hc : 0≤c
    · have hdat : (fun i ↦ y i-c)=z := by funext i; rw [he]; ring
      have hE : ∀ i,y i<B+c := fun i ↦ by rw [he]; linarith [hB i]
      have hS : endpointScore α (fun i ↦ y i-c) (B+c-c)=0 := by rw [hdat,add_sub_cancel_right]; exact hsB
      have H := root_shift_bound hn hα y hc (fun i ↦ by rw [he]; linarith [hz i])
        hY.1 hE hY.2 hS
      rw [abs_of_nonneg hc,abs_of_nonneg (by linarith [H.1])]
      linarith [H.2]
    · have hc' : 0≤-c := by linarith
      have hdat : (fun i ↦ z i- -c)=y := by funext i; rw [he]; ring
      have hE : ∀ i,z i<Y+(-c) := fun i ↦ by linarith [he i,hY.1 i]
      have hS : endpointScore α (fun i ↦ z i- -c) (Y+(-c)-(-c))=0 := by
        rw [hdat,add_sub_cancel_right]; exact hY.2
      have H := root_shift_bound hn hα z hc' (fun i ↦ by linarith [he i,hy i])
        hB hE hsB hS
      rw [abs_of_nonpos (by linarith : c≤0),abs_of_nonpos (by linarith [H.1])]
      linarith [H.2]
  have hb0 : 0<b := lt_trans (hx ⟨0,hn⟩).1 (hb ⟨0,hn⟩)
  have hdiv : m/(1-m)≤2*m := (div_le_iff₀ hpos).mpr (by
    nlinarith [mul_nonneg hm (show 0≤1-2*m by linarith)])
  have hBdiff : |B-b|≤2*b*m := by
    have h : B-b=b*(m/(1-m)) := by dsimp [B]; field_simp; ring
    rw [h,abs_of_nonneg (mul_nonneg hb0.le (div_nonneg hm hpos.le))]
    nlinarith [mul_le_mul_of_nonneg_left hdiv hb0.le]
  have hc' : |c|≤d+2*m := by
    dsimp [c]
    exact (abs_sub _ _).trans (by rw [abs_of_pos hd,abs_of_nonneg (div_nonneg hm hpos.le)]; linarith)
  rw [hnorm]
  change |Y-b|≤_
  calc
    _ ≤ |Y-B|+|B-b| := abs_sub_le _ _ _
    _ ≤ α*(d+2*m)+2*b*m := add_le_add (hc.trans (mul_le_mul_of_nonneg_left hc' (by linarith))) hBdiff
    _ = _ := by dsimp [d]; ring

/-- The oracle for a fixed threshold and an independent residual oracle
are asymptotically interchangeable on sublinear scales. -/
theorem heldScale_residual_error {α : ℝ} (hα : 1<α)
    (s : IIDSample P (powerBetaLaw α)) (r : ℕ→ℝ)
    (hr : Tendsto r atTop atTop)
    (hr0 : Tendsto (fun n : ℕ ↦ r n/(n:ℝ)) atTop (𝓝 0))
    (htight : BoundedInProbability P (fun n ω ↦ r n*((endpointOracle s).estimate n ω-1))) :
    TendstoInMeasure P (fun n ω ↦ r n*(residualOracle s n ω-1)-
      r n*((endpointOracle s).estimate n ω-1)) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨R,hR,hRtail⟩ := htight (η/2) (ENNReal.half_pos hη.ne')
  let := isProbabilityMeasure_expMeasure (show 0<α by linarith)
  obtain ⟨T,hT,hTtail⟩ := boundedInProbability_of_limit (sample_min_limit hα s)
    (η/2) (ENNReal.half_pos hη.ne')
  have hs : Tendsto (fun n ↦ (r n/(n:ℝ))*(α+2*(α+1+R)*T)) atTop (𝓝 0) := by
    simpa using hr0.mul_const (α+2*(α+1+R)*T)
  filter_upwards [eventually_gt_atTop (0:ℕ),hr.eventually (eventually_ge_atTop 1),
    (tendsto_natCast_atTop_atTop (R:=ℝ)).eventually (eventually_ge_atTop (2*T)),
    hRtail,hTtail,hs.eventually (Iio_mem_nhds hε)] with n hn hrn hnT hRtail hTtail hsmall
  let Rbad : Set Ω := {ω | R<‖r n*((endpointOracle s).estimate n ω-1)‖}
  let Tbad : Set Ω := {ω | T<‖(n:ℝ)*sampleMin s n ω‖}
  refine (measure_mono_ae (t:=Rbad∪Tbad) ?_).trans_lt
    ((measure_union_le _ _).trans_lt (by simpa only [ENNReal.add_halves] using
      (ENNReal.add_lt_add hRtail hTtail)))
  have hsup : ∀ᵐ ω ∂P,∀ i : Fin n,0<s.obs i ω ∧ s.obs i ω<1 :=
    ae_all_iff.mpr fun i ↦ ((s.law i).ae_iff (p:=fun x ↦ 0<x ∧ x<1) (by fun_prop)).mpr
      (powerBetaLaw_support (by linarith))
  filter_upwards [hsup,endpointOracle_root hα s hn] with ω hx hb
  intro hω
  by_contra hnot
  have hR' : ‖r n*((endpointOracle s).estimate n ω-1)‖≤R := le_of_not_gt (fun h ↦ hnot (Or.inl h))
  have hT' : ‖(n:ℝ)*sampleMin s n ω‖≤T := le_of_not_gt (fun h ↦ hnot (Or.inr h))
  let x : Fin n→ℝ := fun i ↦ s.obs i ω
  let m := sampleMin s n ω
  let b := (endpointOracle s).estimate n ω
  have hm : ∀ i,m≤x i := by
    rw [show m=UnivariateML.Endpoint.sampleMin hn x by exact sampleMin_eq_fin s hn ω]
    exact (UnivariateML.Endpoint.min_spec hn x).1
  have hex : ∃ i,m=x i := by
    rw [show m=UnivariateML.Endpoint.sampleMin hn x by exact sampleMin_eq_fin s hn ω]
    obtain ⟨i,hi⟩ := (UnivariateML.Endpoint.min_spec hn x).2
    exact ⟨i,hi.symm⟩
  have hm0 : 0≤m := by obtain ⟨i,hi⟩ := hex; rw [hi]; exact (hx i).1.le
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hnm : (n:ℝ)*m≤T := by
    rw [Real.norm_eq_abs,abs_of_nonneg (mul_nonneg hnR.le hm0)] at hT'
    exact hT'
  have hmhalf : m≤1/2 := by
    by_contra! H
    have H' : (n:ℝ)*m>(n:ℝ)/2 := by nlinarith
    linarith
  have hbR : b≤1+R := by
    have H : r n*(b-1)≤R := by
      rw [Real.norm_eq_abs] at hR'
      exact (le_abs_self _).trans hR'
    by_contra! h
    have hh : 0<b-1 := by linarith
    have := mul_le_mul_of_nonneg_right hrn hh.le
    linarith
  have hc := heldScale_residualFit_compare hn hα x hx hm0 hmhalf hm hex hb.1 hb.2
  have hc' : |residualOracle s n ω-b|≤α*((n:ℝ)+1)⁻¹+2*(α+b)*m := by
    simpa [residualOracle,hn,logSample,x,b] using hc
  have hd : ((n:ℝ)+1)⁻¹≤(n:ℝ)⁻¹ := inv_anti₀ hnR (by linarith)
  have hmT : m≤T/(n:ℝ) := (le_div_iff₀ hnR).mpr (by simpa [mul_comm] using hnm)
  have hb0 : 0<b := lt_trans (hx ⟨0,hn⟩).1 (hb.1 ⟨0,hn⟩)
  have hh : r n*|residualOracle s n ω-b|≤(r n/(n:ℝ))*(α+2*(α+1+R)*T) := by
    calc
      _ ≤ r n*(α*((n:ℝ)+1)⁻¹+2*(α+b)*m) := mul_le_mul_of_nonneg_left hc' (by linarith)
      _ ≤ r n*(α*(n:ℝ)⁻¹+2*(α+1+R)*(T/(n:ℝ))) := by
        apply mul_le_mul_of_nonneg_left _ (by linarith)
        apply add_le_add (mul_le_mul_of_nonneg_left hd (by linarith))
        apply mul_le_mul (show 2*(α+b)≤2*(α+1+R) by linarith) hmT hm0 (by linarith)
      _ = _ := by field_simp
  have hh' := hh.trans_lt hsmall
  change ε≤‖r n*(residualOracle s n ω-1)-r n*(b-1)-0‖ at hω
  rw [sub_zero,← mul_sub,sub_sub_sub_cancel_right,Real.norm_eq_abs,abs_mul,
    abs_of_nonneg (by linarith : 0≤r n)] at hω
  exact hh'.not_ge hω

/-- The uncentered endpoint oracle is asymptotically independent of the
lower sample extreme. -/
theorem heldScale_oracle_joint {α : ℝ} (hα : 1<α) (s : IIDSample P (powerBetaLaw α))
    (r : ℕ→ℝ) (hr : Tendsto r atTop atTop)
    (hr0 : Tendsto (fun n : ℕ ↦ r n/(n:ℝ)) atTop (𝓝 0))
    {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (hl : TendstoInDistribution (fun n ω ↦ r n*((endpointOracle s).estimate n ω-1))
      atTop id (fun _ ↦ P) Q) :
    let := isProbabilityMeasure_expMeasure (show 0<α by linarith)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*sampleMin s n ω,
      r n*((endpointOracle s).estimate n ω-1))) atTop id (fun _ ↦ P)
      ((expMeasure α).prod Q) := by
  let := isProbabilityMeasure_expMeasure (show 0<α by linarith)
  let B := fun n ω ↦ r n*(residualOracle s n ω-1)
  let Y := fun (n : ℕ) ω ↦ (n:ℝ)*sampleMin s n ω
  let V := fun n ω ↦ r n*((endpointOracle s).estimate n ω-1)
  have he := heldScale_residual_error hα s r hr hr0 (boundedInProbability_of_limit hl)
  have hb : TendstoInDistribution B atTop id (fun _ ↦ P) Q :=
    limit_of_sub_tendstoInMeasure hl
      (fun n ↦ ((aemeasurable_residualOracle s n).sub_const 1).const_mul _) he
  have hj := independent_real_joint (sample_min_limit hα s) hb (by
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact min_residual_independent hα s hn (r n))
  have hv : TendstoInMeasure P (fun n ω ↦ V n ω-B n ω) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm] at he ⊢
    intro ε hε
    apply (he ε hε).congr
    intro n
    congr 1
    ext ω
    change ε≤‖B n ω-V n ω-0‖ ↔ ε≤‖V n ω-B n ω-0‖
    simp only [sub_zero]
    rw [show V n ω-B n ω=-(B n ω-V n ω) by ring,norm_neg]
  apply limit_of_sub_tendstoInMeasure hj
    (fun n ↦ ((sample_min_limit hα s).forall_aemeasurable n).prodMk (hl.forall_aemeasurable n))
  have hz : TendstoInMeasure P (fun (n : ℕ) (_ : Ω) ↦ (0:ℝ)) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp [hε.not_ge,tendsto_const_nhds]
  convert pair_error_negligible hz hv using 1
  ext n ω <;> simp [Y,V,B]

end Asymptotics.Endpoint.GPDJoint
end
