module
public import Asymptotics.Families.LeftPGWThresholdMomentEvent

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftPGWThresholdProcess
open LeftPGWThresholdMomentEvent LeftPGWThresholdPath LeftPGWThresholdFitRate
open LeftPGWThresholdLocal LeftPGWThresholdBulk LeftPGWThresholdSelect LeftPGWThresholdHeat
open LeftPGWThresholdHazard LeftPGWThresholdWindowError LeftPGWThresholdDriftError LeftPGWThresholdRaceJoint
open LeftEWLayerLaw LeftEWLayerJoint LeftEWLayerSample Twopiece4GedProfilePath PowerLayerExperiment
open scoped LeftLayerKernel.Burr

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a d R S : ℝ}
local notation "T" => Window d R S

theorem good_fit {n : ℕ} (hn : 0<n) (s : IIDSample P (conditionalLaw a))
    (m : EstimatorSequence Ω PGW.Param) (w : Ω) (hf : fitEvent s m n w)
    (hy : ∀ i : Fin n,0≤s.obs i w) :
    0<rate (m.estimate n w) ∧ 0≤first hn (data s n w) ∧ first hn (data s n w)≤(m.estimate n w).2.1 := by
  let y := data s n w
  let q := m.estimate n w
  have hM : 0≤first hn y := by
    obtain ⟨i,hi⟩ := first_witness hn y
    rw [hi]
    exact hy i
  obtain ⟨hn',hq,hmax⟩ := hf
  refine ⟨?_,hM,?_⟩
  · rcases hq with hq|hq
    · rw [rate,if_neg hq.1.ne']
      exact mul_pos hq.1 hq.2
    · rw [rate,if_pos hq.1]
      exact hq.2.2
  · rcases hq with hq|hq
    · have hc : competitive hn y q := ⟨hq,fun A hA ↦ by
        have H := sharp_dominated hn y hmax.1 hA
        have H' : sharp y A (first hn y)≤F (fun i : Fin n ↦ s.obs i w) q := by
          simpa [value,hq.1.ne'] using H
        change sharp y A (first hn y)≤F (fun i : Fin n ↦ s.obs i w) q
        exact H'⟩
      exact (sub_pos.mp (contact_gain hn y hc).1).le
    · exact hq.2.1.ge

theorem path_compare (ha : 0<a) (s : IIDSample P (conditionalLaw a)) (m : EstimatorSequence Ω PGW.Param)
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0))
    (hd : 0<d) (hR : 0<R) (hS : 0≤S) :
    TendstoInMeasure P (fun n w ↦ fittedPath (R:=R) (S:=S) ha hd s m n w-
      LeftEWLayerLaw.markPath d R S hd n (LeftGammaRace.marks (hazardSample ha s) n w))
      atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun b hb ↦ Eventually.of_forall fun _ ↦ hb.trans_le bot_le,?_⟩
  intro η hη
  let δ := ε/(8*(R*S+1))
  have hδ : 0<δ := by unfold δ; positivity
  let θ := η/4
  have hθ : 0<θ := ENNReal.div_pos hη.ne' (by norm_num)
  obtain ⟨B,hB,hfit⟩ := fit_bounds_event ha s m hm θ hθ
  obtain ⟨K,hK,hK'⟩ := rootN_tight ha s m hm θ hθ
  obtain ⟨H,hH,hH'⟩ := heatSum_tight ha s (R:=4*R) (by positivity) θ hθ
  obtain ⟨C,hC,J,hJ,hmom⟩ := moment_event ha s hδ
  let L := ((3*R+32*R^2/d)*exp (a*B/d)*exp S)*H+(2*R*(S+exp S))^2*C
  let U (n : ℕ) : ℝ := R*S*(2*(δ+K*C/(sqrt (n:ℝ))+2*a*B*C/(n:ℝ))+
      K/(a*sqrt (n:ℝ)))+L/(n:ℝ)
  have h0 : Tendsto (fun n : ℕ ↦ (n:ℝ)⁻¹) atTop (𝓝 0) := tendsto_inv_atTop_zero.comp tendsto_natCast_atTop_atTop
  have h1 : Tendsto (fun n : ℕ ↦ (sqrt (n:ℝ))⁻¹) atTop (𝓝 0) :=
    tendsto_inv_atTop_zero.comp (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  have hU : Tendsto U atTop (𝓝 (R*S*(2*δ))) := by
    have h := (((((h1.const_mul (K*C)).const_add δ).add (h0.const_mul (2*a*B*C))).const_mul 2).add
      (h1.const_mul (K/a))).const_mul (R*S) |>.add (h0.const_mul L)
    simpa [U,div_eq_mul_inv,mul_assoc,mul_left_comm,mul_comm] using h
  have hUε : R*S*(2*δ)<ε := by
    unfold δ
    have H : 0<8*(R*S+1) := by positivity
    have he : R*S*(2*(ε/(8*(R*S+1))))= (2*R*S*ε)/(8*(R*S+1)) := by ring
    rw [he]
    apply (div_lt_iff₀ H).mpr
    nlinarith only [hε,mul_nonneg hR.le hS,mul_nonneg (mul_nonneg hR.le hS) hε.le]
  filter_upwards [eventually_gt_atTop (0:ℕ),hfit,hK',hH',hJ.eventually (Iio_mem_nhds hθ),
    hU.eventually (Iio_mem_nhds hUε),
    (tendsto_natCast_atTop_atTop (R:=ℝ)).eventually (eventually_ge_atTop (max (4*R) (2*R*(S+exp S))))] with n hn hf hKf hHf hJf hu hnLarge
  let Bad := {w | ¬(fitEvent s m n w ∧ (∀ i : Fin n,0≤s.obs i w) ∧ rate (m.estimate n w)≤2*a ∧
       (n:ℝ)*(|(m.estimate n w).2.1|+(m.estimate n w).1⁻¹)≤B)}
  let A := {w | K<‖rootNError (fun n w ↦ rate (m.estimate n w)) a n w‖}
  let D := {w | H<‖heatSum s (4*R) n w‖}
  have hs : {w | ε≤‖fittedPath (R:=R) (S:=S) ha hd s m n w-
      LeftEWLayerLaw.markPath d R S hd n (LeftGammaRace.marks (hazardSample ha s) n w)-0‖}⊆Bad∪A∪D∪(J n)ᶜ := by
    intro w hw
    by_contra! hb
    have hgood : w∉Bad := fun h ↦ hb (Or.inl (Or.inl (Or.inl h)))
    have hfit' : fitEvent s m n w ∧ (∀ i : Fin n,0≤s.obs i w) ∧ rate (m.estimate n w)≤2*a ∧
       (n:ℝ)*(|(m.estimate n w).2.1|+(m.estimate n w).1⁻¹)≤B := not_not.mp hgood
    have hJw : w∈J n := by by_contra h; exact hb (Or.inr h)
    let k := rate (m.estimate n w)
    let y := data s n w
    obtain ⟨hk,hM,hMv⟩ := good_fit hn s m w hfit'.1 hfit'.2.1
    have hk2 : k≤2*a := hfit'.2.2.1
    have hnR : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    have hsqrt : 0<sqrt (n:ℝ) := sqrt_pos.mpr hnR
    have hM' : (n:ℝ)*first hn y≤B := by
      have hq := hfit'.1.2.1
      have hb0 : 0≤(m.estimate n w).1 := by
        rcases hq with h|h
        · exact h.1.le
        · rw [h.1]
      apply le_trans _ hfit'.2.2.2
      exact mul_le_mul_of_nonneg_left (by linarith [hMv,le_abs_self (m.estimate n w).2.1,inv_nonneg.mpr hb0]) hnR.le
    have hrate : |k-a|≤K/sqrt (n:ℝ) := by
      have h : ‖rootNError (fun n w ↦ rate (m.estimate n w)) a n w‖≤K :=
        le_of_not_gt fun h ↦ hb (Or.inl (Or.inl (Or.inr h)))
      rw [rootNError,norm_smul,Real.norm_of_nonneg hsqrt.le,Real.norm_eq_abs] at h
      exact (le_div_iff₀ hsqrt).mpr (by simpa [mul_comm,k] using h)
    have hheat : (∑ i : Fin n,exp (-(n:ℝ)*a/(4*R)*y i))≤H := by
      have h : ‖heatSum s (4*R) n w‖≤H := le_of_not_gt fun h ↦ hb (Or.inl (Or.inr h))
      rw [Real.norm_of_nonneg (heatSum_nonneg s _ n w)] at h
      unfold heatSum at h
      rw [← Fin.sum_univ_eq_sum_range (f:=fun i : ℕ ↦ exp (-(n:ℝ)*a/(4*R)*s.obs i w))] at h
      exact h
    obtain ⟨hMean,hE,hC'⟩ := hmom n w hn hJw
    change |((∑ i : Fin n,(exp (a*y i)-1))/(n:ℝ))-1|<δ at hMean
    change (∑ i : Fin n,y i*exp (2*a*y i))/(n:ℝ)≤C at hC'
    change (∑ i : Fin n,exp (2*a*y i))/(n:ℝ)≤C at hE
    have hk0 : 0<k := hk
    have hDr := drift_error hn ha hk0 hk2 y hfit'.2.1
    have hDr' : |drift hn y k/((n:ℝ)*a)-1|≤
        2*(δ+K*C/sqrt (n:ℝ)+2*a*B*C/(n:ℝ))+K/(a*sqrt (n:ℝ)) := by
      apply hDr.trans
      have hC0 : 0≤(∑ i : Fin n,y i*exp (2*a*y i))/(n:ℝ) :=
        div_nonneg (Finset.sum_nonneg fun i _ ↦ mul_nonneg (hfit'.2.1 i) (exp_pos _).le) hnR.le
      have hE0 : 0≤(∑ i : Fin n,exp (2*a*y i))/(n:ℝ) := by positivity
      have hRC := mul_le_mul hrate hC' hC0 (div_nonneg hK hsqrt.le)
      have hMM : first hn y≤B/(n:ℝ) := (le_div_iff₀ hnR).mpr (by rwa [mul_comm])
      have hMC := mul_le_mul (mul_le_mul hk2 hMM hM (by positivity)) hE hE0 (by positivity)
      have hRa := div_le_div_of_nonneg_right hrate ha.le
      change |((∑ i : Fin n,(exp (a*y i)-1))/(n:ℝ))-1|<δ at hMean
      change (∑ i : Fin n,y i*exp (2*a*y i))/(n:ℝ)≤C at hC'
      change (∑ i : Fin n,exp (2*a*y i))/(n:ℝ)≤C at hE
      nlinarith only [hMean.le,hRC,hMC,hRa,show K/sqrt (n:ℝ)*C=K*C/sqrt (n:ℝ) by ring,
        show 2*a*(B/(n:ℝ))*C=2*a*B*C/(n:ℝ) by ring,
        show K/sqrt (n:ℝ)/a=K/(a*sqrt (n:ℝ)) by ring]
    have hfNorm : ‖fittedPath (R:=R) (S:=S) ha hd s m n w-
      LeftEWLayerLaw.markPath d R S hd n (LeftGammaRace.marks (hazardSample ha s) n w)‖≤U n := by
      have hu0 : 0≤U n := by unfold U L; positivity
      rw [ContinuousMap.norm_le _ hu0]
      intro p
      rw [ContinuousMap.sub_apply,Real.norm_eq_abs]
      simp only [fittedPath,gainPath,LeftEWLayerLaw.markPath,dite_eq_left hn,ContinuousMap.coe_mk]
      change |contGain hn a y k p.1 p.2-markGain hn (fun i ↦ (n:ℝ)*a*hazard a (y i)) 1 (p.1,p.2)|≤U n
      rw [contGain_eq hn ha hk (hd.trans_le p.1.prop.1)]
      have H1 := gain_error hn ha hd hR hk0 hk2 p.1.prop p.2.prop
        ((le_max_left _ _).trans hnLarge) ((le_max_right _ _).trans hnLarge) y hfit'.2.1 hM'
      dsimp only at H1
      apply H1.trans
      have hA := mul_le_mul_of_nonneg_left hDr' (mul_nonneg hR.le hS)
      have hB' := mul_le_mul_of_nonneg_left hheat
        (show 0≤((3*R+32*R^2/d)*exp (a*B/d)*exp S/(n:ℝ)) by positivity)
      have hE' := mul_le_mul_of_nonneg_left ((div_le_iff₀ hnR).mp hE)
        (sq_nonneg (2*R*(S+exp S)/(n:ℝ)))
      unfold U L
      nlinarith only [hA,hB',hE',show
        ((3*R+32*R^2/d)*exp (a*B/d)*exp S/(n:ℝ))*H+
        (2*R*(S+exp S)/(n:ℝ))^2*(C*(n:ℝ))=
        (((3*R+32*R^2/d)*exp (a*B/d)*exp S)*H+(2*R*(S+exp S))^2*C)/(n:ℝ) by
          field_simp [hnR.ne']]
    change ε≤‖fittedPath (R:=R) (S:=S) ha hd s m n w-
      LeftEWLayerLaw.markPath d R S hd n (LeftGammaRace.marks (hazardSample ha s) n w)-0‖ at hw
    rw [sub_zero] at hw
    exact (not_lt_of_ge (hw.trans hfNorm)) hu
  calc
    _ ≤ P (Bad∪A∪D∪(J n)ᶜ) := measure_mono hs
    _ ≤ P Bad+P A+P D+P (J n)ᶜ :=
      (measure_union_le _ _).trans (add_le_add_left ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)) _)
    _ < θ+θ+θ+θ := ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add hf hKf) hHf) hJf
    _ = η := by
      unfold θ
      rw [← ENNReal.add_div,← ENNReal.add_div,← ENNReal.add_div,← two_mul,← add_one_mul,← add_one_mul]
      norm_num
      rw [mul_comm (4:ℝ≥0∞) η,ENNReal.mul_div_cancel_right (by norm_num : (4:ℝ≥0∞)≠0) (by norm_num : (4:ℝ≥0∞)≠∞)]

#print axioms path_compare
end Asymptotics.LeftPGWThresholdProcess
