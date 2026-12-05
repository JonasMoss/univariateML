module

public import Asymptotics.Families.GPDHeldShapeShift
import all Asymptotics.Families.GPDHeldShapeShift
import all Asymptotics.Threshold.Exponential
import Mathlib.MeasureTheory.Measure.Prod
import Asymptotics.Threshold.JumpReduction
import Mathlib.MeasureTheory.Measure.ProbabilityMeasure
import Mathlib.MeasureTheory.Measure.FiniteMeasureProd
import Asymptotics.Endpoint.GPDJointLimit

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.Threshold

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Memorylessness: every measurable translation-invariant statistic of
a positive-size exponential sample is independent of its minimum. -/
theorem exponential_indep_min_stat {a : ℝ} (ha : 0<a)
    (s : IIDSample P (expMeasure a)) {n : ℕ} (hn : 0<n)
    (K : (Fin n→ℝ)→ℝ) (hK : Measurable K)
    (hshift : ∀ (x : Fin n→ℝ) (z : ℝ), K (fun i ↦ z+x i)=K x) :
    sampleMin s n ⟂ᵢ[P] (fun ω ↦ K (fun i ↦ s.obs i ω)) := by
  let := isProbabilityMeasure_expMeasure ha
  let D := fun ω (i : Fin n) ↦ s.obs i ω
  let M := Measure.pi (fun _ : Fin n ↦ expMeasure a)
  have hd : AEMeasurable D P := aemeasurable_pi_iff.mpr fun i ↦ (s.law i).aemeasurable
  have hmap : P.map D=M := exponential_data_law ha s n
  let Y := sampleMin s n
  let Z := fun ω ↦ K (D ω)
  have hY : AEMeasurable Y P := aemeasurable_sampleMin s n
  have hZ : AEMeasurable Z P := hK.comp_aemeasurable hd
  let Q := (P.map Y).prod (P.map Z)
  have h : TendstoInDistribution (fun _ : ℕ ↦ fun ω ↦ (Y ω,Z ω)) atTop id
      (fun _ ↦ P) Q := by
    apply distribution_of_joint_tails (fun _ ↦ hY.prodMk hZ)
    intro z t
    let A : Set (Fin n→ℝ) := univ.pi (fun _ ↦ Ioi z)
    let B : Set (Fin n→ℝ) := K ⁻¹' Ioi t
    have hA : MeasurableSet A := MeasurableSet.univ_pi (fun _ ↦ measurableSet_Ioi)
    have hB : MeasurableSet B := hK measurableSet_Ioi
    have heA : D ⁻¹' A=Y ⁻¹' Ioi z := by
      ext ω
      simp [D,A,Y,lt_sampleMin_iff _ hn,Fin.forall_iff]
    have heB : D ⁻¹' B=Z ⁻¹' Ioi t := rfl
    have he : ∀ (C : Set (Fin n→ℝ)), MeasurableSet C → P.real (D ⁻¹' C)=M.real C := by
      intro C hC
      exact congrArg ENNReal.toReal ((Measure.map_apply_of_aemeasurable hd hC).symm.trans
        (congrArg (fun μ : Measure (Fin n→ℝ) ↦ μ C) hmap))
    change Tendsto (fun _ : ℕ ↦ P.real (Y ⁻¹' Ioi z ∩ Z ⁻¹' Ioi t)) atTop
      (𝓝 (Q.real (Ioi z ×ˢ Ioi t)))
    rw [measureReal_prod_prod,measureReal_def (P.map Y),measureReal_def (P.map Z),
      Measure.map_apply_of_aemeasurable hY measurableSet_Ioi,
      Measure.map_apply_of_aemeasurable hZ measurableSet_Ioi,
      ← measureReal_def,← measureReal_def,← heA,← heB,← preimage_inter,
      he _ (hA.inter hB),he _ hA,he _ hB]
    have hf : M.real (A∩B)=M.real A*M.real B := by
      by_cases hz : 0≤z
      · have hr := exponential_data_restrict ha hz n
        change M.restrict A=ENNReal.ofReal (Real.exp (-(a*z)))^n •
          M.map (fun (x : Fin n→ℝ) i ↦ z+x i) at hr
        have hshift' : (fun (x : Fin n→ℝ) i ↦ z+x i) ⁻¹' B=B := by
          ext x
          simp [B,hshift]
        have hRA : M.real A=(ENNReal.ofReal (Real.exp (-(a*z)))^n).toReal := by
          have H := congrArg (fun μ : Measure (Fin n→ℝ) ↦ μ univ) hr
          rw [Measure.restrict_apply_univ,smul_apply,Measure.map_apply (by fun_prop)
            MeasurableSet.univ,preimage_univ,measure_univ,smul_eq_mul,mul_one] at H
          exact congrArg ENNReal.toReal H
        have H := congrArg (fun μ : Measure (Fin n→ℝ) ↦ μ B) hr
        rw [Measure.restrict_apply hB,inter_comm B A,smul_apply,smul_eq_mul,
          Measure.map_apply (by fun_prop) hB,hshift'] at H
        rw [measureReal_def,H,ENNReal.toReal_mul,← hRA,← measureReal_def]
      · have hA' : M A=1 := by
          have hx : (expMeasure a) (Ioi z)=1 := by
            rw [← ENNReal.ofReal_toReal (measure_ne_top _ _)]
            simp [← measureReal_def,exp_tail ha z,hz]
          simp [M,A,Measure.pi_pi,hx]
        have hAc : M Aᶜ=0 := by
          rw [measure_compl hA (measure_ne_top _ _),hA',measure_univ,tsub_self]
        have hAE : ∀ᵐ x ∂M, x∈A := hAc
        have hAB : A∩B=ᵐ[M] B := by
          filter_upwards [hAE] with x hx
          simp [hx]
        rw [measureReal_def,measure_congr hAB,← measureReal_def,measureReal_def M A,hA']
        simp
    exact hf.symm ▸ tendsto_const_nhds
  apply (indepFun_iff_map_prod_eq_prod_map_map hY hZ).mpr
  let p : ProbabilityMeasure (ℝ×ℝ) := ⟨P.map (fun ω ↦ (Y ω,Z ω)),inferInstance⟩
  let q : ProbabilityMeasure (ℝ×ℝ) := ⟨Q.map id,inferInstance⟩
  have hp : Tendsto (fun _ : ℕ ↦ p) atTop (𝓝 p) := tendsto_const_nhds
  have he : p=q := tendsto_nhds_unique hp h.tendsto
  exact (congrArg (fun p : ProbabilityMeasure (ℝ×ℝ) ↦ (p:Measure (ℝ×ℝ))) he).trans Measure.map_id

end Asymptotics.Threshold

namespace Asymptotics.Endpoint.GPDJoint
open Asymptotics.Threshold

/-- A positive perturbation of the normalized residuals avoids the
zero-observation convention in the fixed-threshold oracle. -/
noncomputable def residualFit (α : ℝ) {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) : ℝ :=
  fit α (fun i ↦ 1-Real.exp (-(x i-UnivariateML.Endpoint.sampleMin hn x))+
    ((n:ℝ)+1)⁻¹)

theorem measurable_residualFit (α : ℝ) {n : ℕ} (hn : 0<n) :
    Measurable (residualFit α hn) := by
  have hm : Measurable (UnivariateML.Endpoint.sampleMin hn : (Fin n→ℝ)→ℝ) := by
    apply measurable_of_Ioi
    intro v
    have he : (UnivariateML.Endpoint.sampleMin hn : (Fin n→ℝ)→ℝ) ⁻¹' Ioi v =
        univ.pi (fun _ ↦ Ioi v) := by
      ext x
      simp [UnivariateML.Endpoint.sampleMin,Finset.lt_min'_iff]
    rw [he]
    exact MeasurableSet.univ_pi (fun _ ↦ measurableSet_Ioi)
  unfold residualFit
  exact (measurable_fit α).comp (by fun_prop)

theorem residualFit_shift (α : ℝ) {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) (z : ℝ) :
    residualFit α hn (fun i ↦ z+x i)=residualFit α hn x := by
  unfold residualFit
  rw [sampleMin_shift hn]
  congr 1
  funext i
  congr 3
  ring

/-- Deterministic comparison for a normalized width fit: after a common
positive shift by d, the oracle root changes by at most alpha*d. -/
theorem residualFit_compare {n : ℕ} (hn : 0<n) {α a m : ℝ} (hα : 1<α)
    (x : Fin n→ℝ) (hm : 0≤m) (hm1 : m≤1/2) (hx : ∀ i, m≤x i)
    (hx1 : ∀ i, x i<1)
    (hmin : ∃ i,m=x i) (ha : 0<a)
    (hf : ∀ i,x i<m+a) (hr : endpointScore α (fun i ↦ x i-m) a=0) :
    |residualFit α hn (fun i ↦ -Real.log (1-x i))-a| ≤
      α*((n:ℝ)+1)⁻¹+2*a*m := by
  let d : ℝ := ((n:ℝ)+1)⁻¹
  have hd : 0<d := by dsimp [d]; positivity
  let y (i : Fin n) := (x i-m)/(1-m)+d
  have hmpos : 0<1-m := by linarith
  have hy (i : Fin n) : 0<y i := add_pos_of_nonneg_of_pos (div_nonneg (sub_nonneg.mpr (hx i)) hmpos.le) hd
  have hnorm : residualFit α hn (fun i ↦ -Real.log (1-x i))=fit α y := by
    unfold residualFit
    have hM : UnivariateML.Endpoint.sampleMin hn (fun i ↦ -Real.log (1-x i)) =
        -Real.log (1-m) := by
      obtain ⟨j,hj⟩ := hmin
      unfold UnivariateML.Endpoint.sampleMin
      apply le_antisymm
      · rw [hj]
        exact Finset.min'_le _ _ (Finset.mem_image.mpr ⟨j,Finset.mem_univ _,rfl⟩)
      · apply Finset.le_min'
        intro b hb
        obtain ⟨i,_,rfl⟩ := Finset.mem_image.mp hb
        exact neg_le_neg (Real.log_le_log (sub_pos.mpr (hx1 i)) (by linarith [hx i]))
    rw [hM]
    congr 1
    funext i
    dsimp [y,d]
    rw [show -(-Real.log (1-x i) - -Real.log (1-m))=
        Real.log (1-x i)-Real.log (1-m) by ring,
      ← Real.log_div (sub_pos.mpr (hx1 i)).ne' hmpos.ne',
      Real.exp_log (div_pos (sub_pos.mpr (hx1 i)) hmpos)]
    field_simp
    ring
  let b := fit α y
  have hB := fit_root hn hα y hy
  have hE (i : Fin n) : y i<a/(1-m)+d := by
    dsimp [y]
    have hh : x i-m<a := by linarith [hf i]
    linarith [((div_lt_div_iff_of_pos_right hmpos).mpr hh)]
  have hscore : endpointScore α (fun i ↦ y i-d) (a/(1-m)+d-d)=0 := by
    unfold endpointScore at hr ⊢
    have he (i : Fin n) : (y i-d)/((a/(1-m)+d-d)-(y i-d)) =
        (x i-m)/(a-(x i-m)) := by
      dsimp [y]
      rw [add_sub_cancel_right,add_sub_cancel_right,← sub_div,div_div_div_cancel_right₀ hmpos.ne']
    simp_rw [he]
    exact hr
  have hbound := root_shift_bound hn hα y hd.le
    (fun i ↦ by dsimp [y]; linarith [div_nonneg (sub_nonneg.mpr (hx i)) hmpos.le])
    hB.1 hE hB.2 hscore
  change 0≤b-(a/(1-m)+d) ∧ b-(a/(1-m)+d)≤(α-1)*d at hbound
  have hdiv : a/(1-m)-a≤2*a*m := by
    apply (sub_le_iff_le_add).mpr
    apply (div_le_iff₀ hmpos).mpr
    have hprod : 0≤a*m*(1-2*m) := mul_nonneg (mul_nonneg ha.le hm) (by linarith)
    nlinarith
  have hdiv0 : a≤a/(1-m) := by
    apply (le_div_iff₀ hmpos).mpr
    nlinarith [mul_nonneg ha.le hm]
  rw [hnorm,abs_of_nonneg (by dsimp [b] at hbound; linarith)]
  dsimp [d,b] at *
  linarith


variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {α : ℝ}

private theorem log_min_eq {n : ℕ} (hn : 0<n)
    (x : Fin n→ℝ) (m : ℝ) (hx : ∀ i,m≤x i) (hx1 : ∀ i,x i<1)
    (hmin : ∃ i,m=x i) :
    UnivariateML.Endpoint.sampleMin hn (fun i ↦ -Real.log (1-x i)) =
      -Real.log (1-m) := by
  obtain ⟨j,hj⟩ := hmin
  unfold UnivariateML.Endpoint.sampleMin
  apply le_antisymm
  · rw [hj]
    exact Finset.min'_le _ _ (Finset.mem_image.mpr ⟨j,Finset.mem_univ _,rfl⟩)
  · apply Finset.le_min'
    intro b hb
    obtain ⟨i,_,rfl⟩ := Finset.mem_image.mp hb
    exact neg_le_neg (Real.log_le_log (sub_pos.mpr (hx1 i)) (by linarith [hx i]))

private theorem min_support (hα : 1<α) (s : IIDSample P (powerBetaLaw α))
    {n : ℕ} (hn : 0<n) :
    ∀ᵐ ω ∂P, (∀ i : Fin n,s.obs i ω∈Ioo (0:ℝ) 1) ∧
      (∀ i : Fin n, sampleMin s n ω≤s.obs i ω) ∧
      (∃ i : Fin n,sampleMin s n ω=s.obs i ω) := by
  have hPos : ∀ᵐ ω ∂P, ∀ i : Fin n,s.obs i ω∈Ioo (0:ℝ) 1 := by
    apply ae_all_iff.mpr
    intro i
    exact ((s.law i).ae_iff (p:=fun x ↦ 0<x ∧ x<1) (by fun_prop)).mpr
      (powerBetaLaw_support (show 0<α by linarith))
  filter_upwards [hPos] with ω hw
  have hne : (Finset.range n).Nonempty := Finset.nonempty_range_iff.mpr hn.ne'
  refine ⟨hw,?_,?_⟩
  · intro i
    unfold sampleMin
    rw [dite_eq_left hne]
    exact Finset.inf'_le _ (Finset.mem_range.mpr i.isLt)
  · obtain ⟨i,hi,hh⟩ := Finset.exists_mem_eq_inf' hne (fun i ↦ s.obs i ω)
    exact ⟨⟨i,Finset.mem_range.mp hi⟩,by simpa [sampleMin,hne] using hh⟩

noncomputable def residualOracle (s : IIDSample P (powerBetaLaw α))
    (n : ℕ) (ω : Ω) : ℝ :=
  if hn : 0<n then residualFit α hn (fun i ↦ (logSample s).obs i ω) else 1

theorem aemeasurable_residualOracle (s : IIDSample P (powerBetaLaw α)) (n : ℕ) :
    AEMeasurable (residualOracle s n) P := by
  unfold residualOracle
  by_cases hn : 0<n
  · simp only [dif_pos hn]
    exact (measurable_residualFit α hn).comp_aemeasurable
      (aemeasurable_pi_iff.mpr fun i ↦ ((logSample s).law i).aemeasurable)
  · simp only [dif_neg hn]
    exact aemeasurable_const

theorem min_residual_independent (hα : 1<α) (s : IIDSample P (powerBetaLaw α))
    {n : ℕ} (hn : 0<n) (r : ℝ) :
    (fun ω ↦ (n:ℝ)*sampleMin s n ω) ⟂ᵢ[P]
      (fun ω ↦ r*(residualOracle s n ω-1)) := by
  have hi := (exponential_indep_min_stat (show 0<α by linarith) (logSample s) hn
    (residualFit α hn) (measurable_residualFit α hn) (residualFit_shift α hn)).comp
      (φ := fun x ↦ (n:ℝ)*(1-Real.exp (-x)))
      (ψ := fun x ↦ r*(x-1)) (by fun_prop) (by fun_prop)
  apply hi.congr ?_ ?_
  · filter_upwards [min_support hα s hn] with ω hw
    obtain ⟨hx,hm,hex⟩ := hw
    have hM := log_min_eq hn (fun i : Fin n ↦ s.obs i ω) (sampleMin s n ω)
      hm (fun i ↦ (hx i).2) hex
    simp only [Function.comp_apply]
    rw [sampleMin_eq_fin (logSample s) hn] 
    change (n:ℝ)*(1-Real.exp (-UnivariateML.Endpoint.sampleMin hn
      (fun i : Fin n ↦ -Real.log (1-s.obs i ω)))) = _
    rw [hM,neg_neg,Real.exp_log]
    · ring
    · obtain ⟨i,hi⟩ := hex
      rw [hi]
      exact sub_pos.mpr (hx i).2
  · exact ae_of_all _ fun ω ↦ by simp [residualOracle,hn]

/-- A residual statistic independent of the minimum is asymptotically
equivalent to the actual fitted width on all diverging sublinear scales. -/
theorem residual_width_error (hα : 1<α) (s : IIDSample P (powerBetaLaw α))
    (M A : EstimatorSequence Ω ℝ) (hfit : FreeThresholdHeldShapeFits s M A)
    (r : ℕ→ℝ) (hr : Tendsto r atTop atTop)
    (hr0 : Tendsto (fun n : ℕ ↦ r n/(n:ℝ)) atTop (𝓝 0))
    (htight : BoundedInProbability P (fun n ω ↦ r n*(A.estimate n ω-1))) :
    TendstoInMeasure P (fun n ω ↦ r n*(residualOracle s n ω-1)-
      r n*(A.estimate n ω-1)) atTop (fun _ ↦ 0) := by
  unfold FreeThresholdHeldShapeFits at hfit
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨R,hR,hRtail⟩ := htight (η/2/2) (ENNReal.half_pos (ENNReal.half_pos hη.ne').ne')
  let := isProbabilityMeasure_expMeasure (show 0<α by linarith)
  obtain ⟨T,hT,hTtail⟩ := boundedInProbability_of_limit (sample_min_limit hα s)
    (η/2/2) (ENNReal.half_pos (ENNReal.half_pos hη.ne').ne')
  have hs : Tendsto (fun n ↦ (r n/(n:ℝ))*(α+2*(1+R)*T)) atTop (𝓝 0) := by
    simpa using hr0.mul_const (α+2*(1+R)*T)
  filter_upwards [eventually_gt_atTop (0:ℕ),hr.eventually (eventually_ge_atTop 1),
    (tendsto_natCast_atTop_atTop (R:=ℝ)).eventually (eventually_ge_atTop (2*T)),
    hRtail,hTtail,hfit.eventually (Iio_mem_nhds (ENNReal.half_pos hη.ne')),
    hs.eventually (Iio_mem_nhds hε)] with n hn hrn hnT hRtail hTtail hbad hsmall
  let Bad : Set Ω := {ω | ¬ (0<A.estimate n ω ∧
        ∀ t b, 0<b →
          fitLikelihood (fun i : Fin n ↦ s.obs i ω-t) (unchart b α) ≤
            fitLikelihood (fun i : Fin n ↦ s.obs i ω-M.estimate n ω) (unchart (A.estimate n ω) α))}
  let Rbad : Set Ω := {ω | R<‖r n*(A.estimate n ω-1)‖}
  let Tbad : Set Ω := {ω | T<‖(n:ℝ)*sampleMin s n ω‖}
  refine (measure_mono_ae (t:=Bad∪(Rbad∪Tbad)) ?_).trans_lt
    ((measure_union_le _ _).trans_lt (by
      have h1 := (measure_union_le Rbad Tbad).trans_lt (ENNReal.add_lt_add hRtail hTtail)
      have h2 := ENNReal.add_lt_add hbad h1
      simpa only [ENNReal.add_halves] using h2))
  filter_upwards [min_support hα s hn] with ω hw
  intro hω
  by_contra hnot
  have hf : 0<A.estimate n ω ∧
        ∀ t b, 0<b →
          fitLikelihood (fun i : Fin n ↦ s.obs i ω-t) (unchart b α) ≤
            fitLikelihood (fun i : Fin n ↦ s.obs i ω-M.estimate n ω) (unchart (A.estimate n ω) α) :=
    not_not.mp (fun h ↦ hnot (Or.inl h))
  have hR' : ‖r n*(A.estimate n ω-1)‖≤R := le_of_not_gt (fun h ↦ hnot (Or.inr (Or.inl h)))
  have hT' : ‖(n:ℝ)*sampleMin s n ω‖≤T := le_of_not_gt (fun h ↦ hnot (Or.inr (Or.inr h)))
  obtain ⟨hx,hm,hmin⟩ := hw
  let m := sampleMin s n ω
  let a := A.estimate n ω
  have ha : 0<a := hf.1
  have hm0 : 0≤m := by obtain ⟨i,hi⟩ := hmin; rw [show m=s.obs i ω from hi]; exact (hx i).1.le
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hnm : (n:ℝ)*m≤T := by
    rw [Real.norm_eq_abs,abs_of_nonneg (mul_nonneg hnR.le hm0)] at hT'
    exact hT'
  have hmhalf : m≤1/2 := by
    apply (le_div_iff₀ (show (0:ℝ)<2 by norm_num)).mpr
    by_contra! H
    have H' : (n:ℝ)*m>(n:ℝ)/2 := by nlinarith
    linarith
  have haR : a≤1+R := by
    have H : r n*(a-1)≤R := by
      rw [Real.norm_eq_abs] at hR'
      exact (le_abs_self _).trans hR' 
    by_contra! h
    have hh : 0<a-1 := by linarith
    have := mul_le_mul_of_nonneg_right hrn hh.le
    linarith
  have ⟨hM,hfeas,hscore⟩ := held_shape_stationary hn hα (fun i : Fin n ↦ s.obs i ω)
    (fun i ↦ (hx i).1) ha hm hmin hf.2
  rw [hM] at hfeas hscore
  have hc := residualFit_compare hn hα (fun i : Fin n ↦ s.obs i ω)
    hm0 hmhalf hm (fun i ↦ (hx i).2) hmin ha hfeas hscore
  have hc' : |residualOracle s n ω-a|≤α*((n:ℝ)+1)⁻¹+2*a*m := by
    simpa [residualOracle,hn,logSample,a] using hc
  have hd : ((n:ℝ)+1)⁻¹≤(n:ℝ)⁻¹ := inv_anti₀ hnR (by linarith)
  have hmT : m≤T/(n:ℝ) := (le_div_iff₀ hnR).mpr (by simpa [mul_comm] using hnm)
  have hh : r n*|residualOracle s n ω-a|≤(r n/(n:ℝ))*(α+2*(1+R)*T) := by
    calc
      _ ≤ r n*(α*((n:ℝ)+1)⁻¹+2*a*m) := mul_le_mul_of_nonneg_left hc' (by linarith)
      _ ≤ r n*(α*(n:ℝ)⁻¹+2*(1+R)*(T/(n:ℝ))) := by
        apply mul_le_mul_of_nonneg_left _ (by linarith)
        gcongr <;> linarith
      _ = _ := by field_simp
  have hh' := hh.trans_lt hsmall
  change ε≤‖r n*(residualOracle s n ω-1)-r n*(a-1)-0‖ at hω
  rw [sub_zero,← mul_sub,sub_sub_sub_cancel_right,Real.norm_eq_abs,abs_mul,
    abs_of_nonneg (by linarith : 0≤r n)] at hω
  exact hh'.not_ge hω


/-- Product convergence of independent marginals, without imposing
atomlessness on the Poisson-root limiting law. -/
theorem independent_real_joint {Q R : Measure ℝ} [IsProbabilityMeasure Q]
    [IsProbabilityMeasure R] {Y Z : ℕ→Ω→ℝ}
    (hy : TendstoInDistribution Y atTop id (fun _ ↦ P) Q)
    (hz : TendstoInDistribution Z atTop id (fun _ ↦ P) R)
    (hi : ∀ᶠ n in atTop,Y n ⟂ᵢ[P] Z n) :
    TendstoInDistribution (fun n ω ↦ (Y n ω,Z n ω)) atTop id
      (fun _ ↦ P) (Q.prod R) := by
  refine ⟨fun n ↦ (hy.forall_aemeasurable n).prodMk (hz.forall_aemeasurable n),
    measurable_id.aemeasurable,?_⟩
  have H := ProbabilityMeasure.continuous_prod.continuousAt.tendsto.comp
    (hy.tendsto.prodMk_nhds hz.tendsto)
  have he : (⟨(Q.prod R).map id,inferInstance⟩ : ProbabilityMeasure (ℝ×ℝ)) =
      ProbabilityMeasure.prod (⟨Q.map id,inferInstance⟩ : ProbabilityMeasure ℝ)
        (⟨R.map id,inferInstance⟩ : ProbabilityMeasure ℝ) := by
    apply Subtype.ext
    simp only [Measure.map_id]
    rfl
  rw [he]
  apply H.congr'
  filter_upwards [hi] with n h
  apply Subtype.ext
  exact ((indepFun_iff_map_prod_eq_prod_map_map
    (hy.forall_aemeasurable n) (hz.forall_aemeasurable n)).mp h).symm

private theorem fitted_min_error (hα : 1<α) (s : IIDSample P (powerBetaLaw α))
    (M A : EstimatorSequence Ω ℝ) (hfit : FreeThresholdHeldShapeFits s M A) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ (n:ℝ)*M.estimate n ω-
      (n:ℝ)*sampleMin s n ω) atTop (fun _ ↦ 0) := by
  unfold FreeThresholdHeldShapeFits at hfit
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hfit
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measure_mono_ae
  filter_upwards [held_shape_bound_ae hα s M A hn] with ω hw
  intro hh
  by_contra! hf
  rw [(hw hf).1,sub_self,sub_zero,norm_zero] at hh
  exact hε.not_ge hh

/-- For fixed negative shape, the two physical endpoints are not
independent estimators at finite n; nevertheless the lower jump and
the upper endpoint/width have an independent product limit. -/
theorem held_shape_joint_transfer (hα : 1<α) (s : IIDSample P (powerBetaLaw α))
    (M A : EstimatorSequence Ω ℝ) (hfit : FreeThresholdHeldShapeFits s M A)
    (r : ℕ→ℝ) (hr : Tendsto r atTop atTop)
    (hr0 : Tendsto (fun n : ℕ ↦ r n/(n:ℝ)) atTop (𝓝 0))
    {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (hwidth : TendstoInDistribution (fun n ω ↦ r n*(A.estimate n ω-1))
      atTop id (fun _ ↦ P) Q) :
    let := isProbabilityMeasure_expMeasure (show 0<α by linarith)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*M.estimate n ω,r n*(A.estimate n ω-1)))
      atTop id (fun _ ↦ P) ((expMeasure α).prod Q) := by
  let := isProbabilityMeasure_expMeasure (show 0<α by linarith)
  let B := fun n ω ↦ r n*(residualOracle s n ω-1)
  let Y := fun (n : ℕ) ω ↦ (n:ℝ)*sampleMin s n ω
  let U := fun (n : ℕ) ω ↦ (n:ℝ)*M.estimate n ω
  let V := fun n ω ↦ r n*(A.estimate n ω-1)
  have he := residual_width_error hα s M A hfit r hr hr0 (boundedInProbability_of_limit hwidth)
  have hb : TendstoInDistribution B atTop id (fun _ ↦ P) Q :=
    limit_of_sub_tendstoInMeasure hwidth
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
  have hu := fitted_min_error hα s M A hfit
  apply limit_of_sub_tendstoInMeasure hj
    (fun n ↦ ((M.measurable_estimate n).const_mul _).aemeasurable.prodMk
      (hwidth.forall_aemeasurable n))
  exact pair_error_negligible hu hv

/-- Fractional-regime joint limit in normalized physical coordinates. -/
theorem held_shape_fractional_joint_limit (hα : 1<α) (h2 : α<2)
    (s : IIDSample P (powerBetaLaw α)) (M A : EstimatorSequence Ω ℝ)
    (hfit : FreeThresholdHeldShapeFits s M A) :
    let := isProbabilityMeasure_expMeasure (show 0<α by linarith)
    let := poissonLaw_probability α
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*M.estimate n ω,
      endpointScale α n*(A.estimate n ω-1))) atTop id (fun _ ↦ P)
      ((expMeasure α).prod ((poissonLaw α).map (poissonRoot α))) := by
  let := poissonLaw_probability α
  have hw := held_shape_fractional_width_limit hα h2 s M A hfit
  have hm : TendstoInDistribution (fun n ω ↦ endpointScale α n*(A.estimate n ω-1))
      atTop id (fun _ ↦ P) ((poissonLaw α).map (poissonRoot α)) := by
    refine ⟨hw.forall_aemeasurable,measurable_id.aemeasurable,?_⟩
    simpa only [Measure.map_id] using hw.tendsto
  exact held_shape_joint_transfer hα s M A hfit _ (endpointScale_tendsto_atTop (by linarith))
    (fractional_rate_sublinear hα) hm

/-- Critical-regime joint limit: the lower jump is independent of the
critical Gaussian width error. -/
theorem held_shape_critical_joint_limit
    (s : IIDSample P (powerBetaLaw 2)) (M A : EstimatorSequence Ω ℝ)
    (hfit : FreeThresholdHeldShapeFits s M A) :
    let := isProbabilityMeasure_expMeasure (by norm_num : (0:ℝ)<2)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*M.estimate n ω,
      criticalRate n*(A.estimate n ω-1))) atTop id (fun _ ↦ P)
      ((expMeasure 2).prod (gaussianReal 0 1)) := by
  exact held_shape_joint_transfer (by norm_num) s M A hfit _ criticalRate_atTop
    critical_rate_sublinear (held_shape_critical_width_limit s M A hfit)


/-- The same independent product transfer also covers the finite
information negative-shape range. -/
theorem held_shape_regular_negative_joint_limit (hα : 2<α)
    (s : IIDSample P (powerBetaLaw α)) (M A : EstimatorSequence Ω ℝ)
    (hfit : FreeThresholdHeldShapeFits s M A) :
    let := isProbabilityMeasure_expMeasure (show 0<α by linarith)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*M.estimate n ω,
      regularRate n*(A.estimate n ω-1))) atTop id (fun _ ↦ P)
      ((expMeasure α).prod (gaussianReal 0 ((α-2)/α).toNNReal)) := by
  have h1 : 1<α := by linarith
  have hr0 : Tendsto (fun n : ℕ ↦ regularRate n/(n:ℝ)) atTop (𝓝 0) := by
    apply regularRate_atTop.inv_tendsto_atTop.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    have hnp : 0<(n:ℝ) := by exact_mod_cast hn
    change (Real.sqrt (n:ℝ))⁻¹ = Real.sqrt (n:ℝ)/(n:ℝ)
    field_simp [Real.sqrt_pos.mpr hnp |>.ne']
    nlinarith [Real.sq_sqrt hnp.le]
  have ho := powerBeta_regular_mle_limit hα s (endpointOracle s) (by
    intro n hn
    filter_upwards [min_support h1 s hn,endpointOracle_root h1 s hn] with ω hw hr
    exact (likelihood_max_iff hn h1 _ (fun i ↦ (hw.1 i).1) _).mpr hr)
  have hwidth : TendstoInDistribution (fun n ω ↦ regularRate n*(A.estimate n ω-1))
      atTop id (fun _ ↦ P) (gaussianReal 0 ((α-2)/α).toNNReal) :=
    limit_of_sub_tendstoInMeasure ho
      (fun n ↦ ((A.measurable_estimate n).sub_const 1).const_mul _ |>.aemeasurable)
      (held_shape_width_error h1 s M A hfit _
        (Eventually.of_forall fun n ↦ Real.sqrt_nonneg _) hr0)
  exact held_shape_joint_transfer h1 s M A hfit _ regularRate_atTop hr0 hwidth

end Asymptotics.Endpoint.GPDJoint
end
