module

public import Asymptotics.Families.NSBetaFractionalFit
public import Asymptotics.Families.NSBetaConditionalOppositeCriticalFit

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.NSBetaConditionalOppositeFractional
open NSBetaFractionalClearance NSBetaFractionalJoint NSBetaMixedScores
open NSBetaConditionalOppositeCritical (data adjust)
open NSBetaCriticalJoint (nuisance)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "F" => EuclideanSpace ℝ (Fin k)
abbrev Data (n : ℕ) := NSBetaCriticalFit.Data n×(ℝ×ℝ×ℝ)

noncomputable def changeRate (p : V) (n : ℕ) (z : ℝ×F) : ℝ×F :=
  (z.1/rate (p 0) (p 1) n*NSBetaCriticalJoint.rate n,z.2)

theorem changeRate_continuous (p : V) (n : ℕ) : Continuous (changeRate (k:=k) p n) := by
  unfold changeRate
  fun_prop

noncomputable def conditional (p : V) (ha : 0<p 0) (hb : 0<p 1) (e : Fin k ↪ Fin 2)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (n : ℕ) (w : Ω) (z : ℝ×F) :=
  jointContrast p e s n w z+
    adjust p (nuisance p e n z.2) n (data p ha hb s n w) (z.1/rate (p 0) (p 1) n)

noncomputable def clipped (p : V) (e : Fin k ↪ Fin 2) (n : ℕ) (d : Data n) (z : ℝ×F) :=
  NSBetaFractionalFit.clipped p e n d.1 z+
    NSBetaConditionalOppositeCriticalFit.clippedAdjust p e n d.2 (changeRate p n z)

theorem clipped_continuous {p : V} (ha : 0<p 0) (hb : 0<p 1) (e : Fin k ↪ Fin 2) (n : ℕ) :
    Continuous (fun x : Data n×(ℝ×F) ↦ clipped p e n x.1 x.2) := by
  have H := (NSBetaFractionalFit.clipped_continuous ha hb e n).comp
    (continuous_fst.fst.prodMk continuous_snd : Continuous (fun x : Data n×(ℝ×F) ↦ (x.1.1,x.2)))
  have H' := (NSBetaConditionalOppositeCriticalFit.clippedAdjust_continuous ha hb e n).comp
    (continuous_fst.snd.prodMk ((changeRate_continuous p n).comp continuous_snd) :
      Continuous (fun x : Data n×(ℝ×F) ↦ (x.1.2,changeRate p n x.2)))
  exact H.add H'

theorem shift_window {p : V} (ha : 0<p 0) (ha2 : p 0<2) (hb : 0<p 1) (M : ℝ) (hM : 0<M) :
    ∀ᶠ n : ℕ in atTop,∀ u : ℝ, |u|≤M →
      |u/rate (p 0) (p 1) n|≤M/sqrt (n:ℝ) ∧ |u/rate (p 0) (p 1) n|≤1/4 := by
  have hratio := (sqrt_ratio ha hb ha2).eventually (Iio_mem_nhds (show (0:ℝ)<1 by norm_num))
  have hr := Edge.scale_tendsto (NSBetaEdge.edge ha hb).1
  filter_upwards [hratio,hr.eventually (eventually_gt_atTop (4*M)),eventually_gt_atTop (0:ℕ)] with n hratio hR hn u hu
  change 4*M<rate (p 0) (p 1) n at hR
  have hr0 : 0<rate (p 0) (p 1) n := (show 0<4*M by positivity).trans hR
  have hs0 : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hh : sqrt (n:ℝ)≤rate (p 0) (p 1) n := by
    have ht : sqrt (n:ℝ)/rate (p 0) (p 1) n<1 := hratio
    exact (div_lt_iff₀ hr0).mp ht |>.le.trans_eq (one_mul _)
  rw [abs_div,abs_of_pos hr0]
  exact ⟨(div_le_div_of_nonneg_right hu hr0.le).trans (div_le_div_of_nonneg_left hM.le hs0 hh),
    (div_le_div_of_nonneg_right hu hr0.le).trans ((div_le_iff₀ hr0).mpr (by linarith))⟩

theorem uniform_adjust_window {p : V} (ha : 1<p 0) (ha2 : p 0<2) (hb : 0<p 1) (hb1 : p 1≤1)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (e : Fin k ↪ Fin 2) (ε : ℝ) (hε : 0<ε) :
    let ha0 : 0<p 0 := by linarith
    Tendsto (fun n ↦ P {w | ∃ z∈Metric.closedBall (oracle p e s n w) (radius p e s n w),
      ε≤|adjust p (nuisance p e n z.2) n (data p ha0 hb s n w) (z.1/rate (p 0) (p 1) n)|}) atTop (𝓝 0) := by
  dsimp only
  have ha0 : 0<p 0 := by linarith
  let := Endpoint.poissonLaw_probability (p 0)
  let := (Measure.isProbabilityMeasure_map_iff (Endpoint.measurable_poissonRoot (p 0)).aemeasurable).mpr
    (inferInstance : IsProbabilityMeasure (Endpoint.poissonLaw (p 0)))
  rw [tendsto_order]
  refine ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hT⟩ := boundedInProbability_of_limit (oracle_limit ha ha2 hb s e) (η/2) hη2
  let M := R+1
  have hM : 0<M := by dsimp [M]; linarith
  have H := NSBetaConditionalOppositeCritical.uniform_adjust ha0 hb hb1 e s M ε hM hε
  filter_upwards [hT,H.eventually (Iio_mem_nhds hη2),shift_window ha0 ha2 hb M hM] with n hT hA hshift
  apply lt_of_le_of_lt ((measure_mono ?_).trans (measure_union_le _ _)) (ENNReal.add_halves η ▸ ENNReal.add_lt_add hT hA)
  rintro w ⟨z,hz,herr⟩
  by_cases ho : R<‖oracle p e s n w‖
  · exact Or.inl ho
  right
  have hnorm : ‖z‖≤M := by
    have h := norm_add_le (z-oracle p e s n w) (oracle p e s n w)
    rw [sub_add_cancel] at h
    have H : ‖z-oracle p e s n w‖≤1 :=
      (by simpa only [dist_eq_norm] using Metric.mem_closedBall.mp hz :
        ‖z-oracle p e s n w‖≤radius p e s n w).trans (radius_le_one p e s n w)
    dsimp [M]; linarith [le_of_not_gt ho]
  have hh := max_le_iff.mp (show max ‖z.1‖ ‖z.2‖≤M from hnorm)
  exact ⟨(z.1/rate (p 0) (p 1) n,z.2),(hshift _ (by simpa only [Real.norm_eq_abs] using hh.1)).1,hh.2,herr⟩

theorem uniform_separated {p : V} (ha : 1<p 0) (ha2 : p 0<2) (hb : 0<p 1) (hb1 : p 1≤1)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (e : Fin k ↪ Fin 2) (ε : ℝ) (hε : 0<ε) :
    let ha0 : 0<p 0 := by linarith
    Tendsto (fun n ↦ P {w | ∃ z∈Metric.closedBall (oracle p e s n w) (radius p e s n w),
      ε≤|conditional p ha0 hb e s n w z-separated p e s n w z|}) atTop (𝓝 0) := by
  dsimp only
  have ha0 : 0<p 0 := by linarith
  have H := (NSBetaFractionalJoint.uniform_separated ha ha2 hb s e (ε/2) (by positivity)).add
    (uniform_adjust_window ha ha2 hb hb1 s e (ε/2) (by positivity))
  rw [zero_add] at H
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds H (fun _ ↦ bot_le)
  intro n
  apply le_trans (measure_mono ?_) (measure_union_le _ _)
  rintro w ⟨z,hz,herr⟩
  by_contra hbad
  have hA : |jointContrast p e s n w z-separated p e s n w z|<ε/2 :=
    lt_of_not_ge fun h ↦ hbad (Or.inl ⟨z,hz,h⟩)
  let E := adjust p (nuisance p e n z.2) n (data p ha0 hb s n w) (z.1/rate (p 0) (p 1) n)
  have hB : |E|<ε/2 := lt_of_not_ge fun h ↦ hbad (Or.inr ⟨z,hz,h⟩)
  have he : conditional p ha0 hb e s n w z-separated p e s n w z =
      jointContrast p e s n w z-separated p e s n w z+E := by unfold conditional E; ring
  rw [he] at herr
  linarith [abs_add_le (jointContrast p e s n w z-separated p e s n w z) E]


theorem window_good {p : V} (ha : 1<p 0) (ha2 : p 0<2) (hb : 0<p 1) (hb1 : p 1≤1)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (e : Fin k ↪ Fin 2) :
    let ha0 : 0<p 0 := by linarith
    Tendsto (fun n ↦ P {w | ¬(0<radius p e s n w ∧
      ∀ z∈Metric.closedBall (oracle p e s n w) (radius p e s n w),
        clipped p e n (NSBetaConditionalOppositeCriticalFit.data' p ha0 hb s n w) z=
          conditional p ha0 hb e s n w z ∧
        0<nuisance p e n z.2 0 ∧ 0<nuisance p e n z.2 1 ∧
        0<1-(data p ha0 hb s n w).2.2+z.1/rate (p 0) (p 1) n ∧
        ∀ i : Fin n,0<s.obs i w+z.1/rate (p 0) (p 1) n ∧ s.obs i w<1)}) atTop (𝓝 0) := by
  dsimp only
  have ha0 : 0<p 0 := by linarith
  let := Endpoint.poissonLaw_probability (p 0)
  let := (Measure.isProbabilityMeasure_map_iff (Endpoint.measurable_poissonRoot (p 0)).aemeasurable).mpr
    (inferInstance : IsProbabilityMeasure (Endpoint.poissonLaw (p 0)))
  rw [tendsto_order]
  refine ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
  intro η hη
  have hη3 : 0<η/3 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hT⟩ := boundedInProbability_of_limit (oracle_limit ha ha2 hb s e) (η/3) hη3
  let M := R+1
  have hM : 0<M := by dsimp [M]; linarith
  have hG := NSBetaFractionalFit.window_good ha ha2 hb s e
  have hS := NSBetaConditionalOppositeCriticalFit.minimum_small ha0 hb hb1 s
  filter_upwards [hT,hG.eventually (Iio_mem_nhds hη3),hS.eventually (Iio_mem_nhds hη3),
    shift_window ha0 ha2 hb M hM,NSBetaConditionalJointFit.positive_uniform ha0 hb e M,
    Endpoint.criticalRate_atTop.eventually (eventually_gt_atTop (0:ℝ))] with n hT hG hS hshift hpos hr
  let A := {w | R<‖oracle p e s n w‖}
  let B := {w | ¬(0<radius p e s n w ∧
    ∀ z∈Metric.closedBall (oracle p e s n w) (radius p e s n w),
      NSBetaFractionalFit.clipped p e n (NSBetaCriticalFit.data p s n w) z=jointContrast p e s n w z ∧
      0<nuisance p e n z.2 0 ∧ 0<nuisance p e n z.2 1 ∧
      0<1+z.1/rate (p 0) (p 1) n ∧
      ∀ i : Fin n,0<s.obs i w+z.1/rate (p 0) (p 1) n ∧ s.obs i w<1)}
  let C := {w | ¬(0≤(data p ha0 hb s n w).2.2 ∧ (data p ha0 hb s n w).2.2≤1/4)}
  apply lt_of_le_of_lt (measure_mono (t:=(A∪B)∪C) ?_) ?_
  · intro w hbad
    by_contra HH
    have hO : ‖oracle p e s n w‖≤R := le_of_not_gt fun h ↦ HH (Or.inl (Or.inl h))
    have hW : w∉B := fun h ↦ HH (Or.inl (Or.inr h))
    have hW' : 0<radius p e s n w ∧
      ∀ z∈Metric.closedBall (oracle p e s n w) (radius p e s n w),
        NSBetaFractionalFit.clipped p e n (NSBetaCriticalFit.data p s n w) z=jointContrast p e s n w z ∧
        0<nuisance p e n z.2 0 ∧ 0<nuisance p e n z.2 1 ∧
        0<1+z.1/rate (p 0) (p 1) n ∧
        ∀ i : Fin n,0<s.obs i w+z.1/rate (p 0) (p 1) n ∧ s.obs i w<1 := not_not.mp hW
    have hm : 0≤(data p ha0 hb s n w).2.2 ∧ (data p ha0 hb s n w).2.2≤1/4 :=
      not_not.mp (fun h ↦ HH (Or.inr h))
    apply hbad
    refine ⟨hW'.1,fun z hz ↦ ?_⟩
    have hnorm : ‖z‖≤M := by
      have H := norm_add_le (z-oracle p e s n w) (oracle p e s n w)
      rw [sub_add_cancel] at H
      have H' : ‖z-oracle p e s n w‖≤1 :=
        (by simpa only [dist_eq_norm] using Metric.mem_closedBall.mp hz :
          ‖z-oracle p e s n w‖≤radius p e s n w).trans (radius_le_one p e s n w)
      dsimp [M]; linarith
    have hh := max_le_iff.mp (show max ‖z.1‖ ‖z.2‖≤M from hnorm)
    have hu := (hshift z.1 (by simpa only [Real.norm_eq_abs] using hh.1)).2
    have hP := hpos z.2 hh.2
    have hZ := hW'.2 z hz
    refine ⟨?_,hZ.2.1,hZ.2.2.1,by linarith [hm.2,(abs_le.mp hu).1],hZ.2.2.2.2⟩
    unfold clipped conditional NSBetaConditionalOppositeCriticalFit.data'
    dsimp only
    rw [hZ.1]
    unfold NSBetaConditionalOppositeCriticalFit.clippedAdjust changeRate
    dsimp only
    have hr' : NSBetaCriticalJoint.rate n≠0 := ne_of_gt hr
    rw [mul_div_cancel_right₀ _ hr',max_eq_right (hP 0),max_eq_right (hP 1),
      min_eq_right hm.2,max_eq_right hm.1,min_eq_right (abs_le.mp hu).2,
      max_eq_right (show (-1:ℝ)/4≤_ by linarith [(abs_le.mp hu).1])]
    unfold adjust NSBetaConditionalOpposite.correction NSBetaConditionalJoint.partition
    rfl
  · have hU : P ((A∪B)∪C)≤P A+P B+P C := (measure_union_le (A∪B) C).trans
      (add_le_add (measure_union_le A B) le_rfl)
    have ht := ENNReal.add_lt_add (ENNReal.add_lt_add hT hG) hS
    have he : η/3+η/3+η/3=η := by
      rw [← two_mul,← add_one_mul]
      norm_num
      rw [mul_comm,ENNReal.div_mul_cancel (by norm_num) (by simp)]
    exact hU.trans_lt (he ▸ ht)

theorem exists_fit {p : V} (ha : 1<p 0) (ha2 : p 0<2) (hb : 0<p 1) (hb1 : p 1≤1)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (e : Fin k ↪ Fin 2) :
    let ha0 : 0<p 0 := by linarith
    let := Endpoint.poissonLaw_probability (p 0)
    let L := (Endpoint.poissonLaw (p 0)).map (Endpoint.poissonRoot (p 0))
    ∃ m : ℕ→Ω→ℝ×F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P) (L.prod (multivariateGaussian 0 (freeInfo p e)⁻¹)) ∧
      Tendsto (fun n ↦ P {w | ¬IsLocalMax (conditional p ha0 hb e s n w) (m n w)}) atTop (𝓝 0) ∧
      Tendsto (fun n ↦ P {w | ¬(0<nuisance p e n (m n w).2 0 ∧ 0<nuisance p e n (m n w).2 1 ∧
        0<1-(data p ha0 hb s n w).2.2+(m n w).1/rate (p 0) (p 1) n ∧
        ∀ i : Fin n,0<s.obs i w+(m n w).1/rate (p 0) (p 1) n ∧ s.obs i w<1)}) atTop (𝓝 0) := by
  dsimp only
  let := Endpoint.poissonLaw_probability (p 0)
  let := (Measure.isProbabilityMeasure_map_iff (Endpoint.measurable_poissonRoot (p 0)).aemeasurable).mpr
    (inferInstance : IsProbabilityMeasure (Endpoint.poissonLaw (p 0)))
  have ha0 : 0<p 0 := zero_lt_one.trans ha
  have horacle := oracle_limit ha ha2 hb s e
  choose select hsel hmax using fun n ↦ SupportWindowSelector.exists_window_selector (clipped_continuous ha0 hb e n)
  let m n w := select n (NSBetaConditionalOppositeCriticalFit.data' p ha0 hb s n w,oracle p e s n w,radius p e s n w)
  have hm n : AEMeasurable (m n) P := (hsel n).comp_aemeasurable
    ((NSBetaConditionalOppositeCriticalFit.data'_measurable p ha0 hb s n).prodMk ((horacle.forall_aemeasurable n).prodMk (radius_measurable ha ha2 hb s e n)))
  have hgood := window_good ha ha2 hb hb1 s e
  have hFit : Tendsto (fun n ↦ P {w | ¬(m n w∈Metric.closedBall (oracle p e s n w) (radius p e s n w) ∧
      IsMaxOn (conditional p ha0 hb e s n w) (Metric.closedBall (oracle p e s n w) (radius p e s n w)) (m n w))}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hgood (fun _ ↦ bot_le)
    intro n
    apply measure_mono
    intro w hbad hG
    apply hbad
    have H := hmax n (NSBetaConditionalOppositeCriticalFit.data' p ha0 hb s n w) (oracle p e s n w) (radius p e s n w) hG.1
    refine ⟨H.1,fun z hz ↦ ?_⟩
    have hm' := H.2 hz
    change clipped p e n (NSBetaConditionalOppositeCriticalFit.data' p ha0 hb s n w) z≤clipped p e n (NSBetaConditionalOppositeCriticalFit.data' p ha0 hb s n w) (m n w) at hm'
    rw [(hG.2 z hz).1,(hG.2 (m n w) H.1).1] at hm'
    exact hm'
  have H := SupportFractionalSelection.selected_max_limit
    (L:=conditional p ha0 hb e s) (Q:=separated p e s) (o:=oracle p e s) (m:=m) (a:=radius p e s)
    (radius_probability ha ha2 hb s e) (separated_gap_probability ha ha2 hb s e)
    (uniform_separated ha ha2 hb hb1 s e) hFit
  have hlim := limit_of_sub_tendstoInMeasure horacle hm H.1
  refine ⟨m,hm,hlim,H.2,?_⟩
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hgood (fun _ ↦ bot_le)
  intro n
  apply measure_mono
  intro w hbad hG
  apply hbad
  have H := hmax n (NSBetaConditionalOppositeCriticalFit.data' p ha0 hb s n w) (oracle p e s n w) (radius p e s n w) hG.1
  exact (hG.2 (m n w) H.1).2



theorem physical_contrast {p : V} (ha : 0<p 0) (hb : 0<p 1) (e : Fin k ↪ Fin 2)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) {n : ℕ} (hr : NSBetaCriticalJoint.rate n≠0)
    (w : Ω) (j : Fin n) (z : ℝ×F)
    (hj : s.obs j w=1-(data p ha hb s n w).2.2)
    (hwidth : 0<1-(data p ha hb s n w).2.2)
    (hwidth' : 0<1-(data p ha hb s n w).2.2+z.1/rate (p 0) (p 1) n)
    (hleft : ∀ i : Fin n,0<s.obs i w)
    (hleft' : ∀ i : Fin n,0<s.obs i w+z.1/rate (p 0) (p 1) n)
    (hright : ∀ i : Fin n,i≠j → s.obs i w<1-(data p ha hb s n w).2.2) :
    let U := 1-(data p ha hb s n w).2.2
    let u := z.1/rate (p 0) (p 1) n
    (∑ i ∈ Finset.univ.erase j,NSBeta.logDensity (-u) U (s.obs i w) (nuisance p e n z.2))-
      (∑ i ∈ Finset.univ.erase j,NSBeta.logDensity 0 U (s.obs i w) p)=
      conditional p ha hb e s n w z := by
  have he : (changeRate p n z).1/NSBetaCriticalJoint.rate n=z.1/rate (p 0) (p 1) n :=
    mul_div_cancel_right₀ _ hr
  have H := NSBetaConditionalOppositeCritical.physical_contrast ha hb e s w j (changeRate p n z)
    hj hwidth (by rw [he]; exact hwidth') hleft (by rw [he]; exact hleft') hright
  dsimp only at H ⊢
  rw [he] at H
  unfold NSBetaConditionalOppositeCritical.conditional NSBetaCriticalJoint.jointContrast at H
  dsimp only at H
  rw [he] at H
  exact H

theorem physical_local_max {p : V} (ha : 0<p 0) (hb : 0<p 1) (e : Fin k ↪ Fin 2)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) {n : ℕ} (hr : NSBetaCriticalJoint.rate n≠0)
    (w : Ω) (j : Fin n) (z : ℝ×F)
    (hj : s.obs j w=1-(data p ha hb s n w).2.2)
    (hwidth : 0<1-(data p ha hb s n w).2.2)
    (hwidth' : 0<1-(data p ha hb s n w).2.2+z.1/rate (p 0) (p 1) n)
    (hleft : ∀ i : Fin n,0<s.obs i w)
    (hleft' : ∀ i : Fin n,0<s.obs i w+z.1/rate (p 0) (p 1) n)
    (hright : ∀ i : Fin n,i≠j → s.obs i w<1-(data p ha hb s n w).2.2)
    (hmax : IsLocalMax (conditional p ha hb e s n w) z) :
    IsLocalMax (fun v : ℝ×F ↦ ∑ i ∈ Finset.univ.erase j,
      NSBeta.logDensity (-(v.1/rate (p 0) (p 1) n)) (1-(data p ha hb s n w).2.2)
        (s.obs i w) (nuisance p e n v.2)) z := by
  let U := 1-(data p ha hb s n w).2.2
  let r := rate (p 0) (p 1) n
  let K := fun v : ℝ×F ↦ ∑ i ∈ Finset.univ.erase j,
    NSBeta.logDensity (-(v.1/r)) U (s.obs i w) (nuisance p e n v.2)
  have hw : ∀ᶠ v : ℝ×F in 𝓝 z,0<U+v.1/r :=
    ((continuous_const.add (continuous_fst.div_const r)).continuousAt.eventually
      (Ioi_mem_nhds hwidth'))
  have hi (i : Fin n) : ∀ᶠ v : ℝ×F in 𝓝 z,0<s.obs i w+v.1/r :=
    ((continuous_const.add (continuous_fst.div_const r)).continuousAt.eventually
      (Ioi_mem_nhds (hleft' i)))
  have hAll : ∀ᶠ v : ℝ×F in 𝓝 z,∀ i : Fin n,0<s.obs i w+v.1/r := eventually_all.mpr hi
  have he : (fun v ↦ K v-∑ i ∈ Finset.univ.erase j,NSBeta.logDensity 0 U (s.obs i w) p)=ᶠ[𝓝 z]
      conditional p ha hb e s n w := by
    filter_upwards [hw,hAll] with v hv hV
    exact physical_contrast ha hb e s hr w j v hj hwidth hv hleft hV hright
  have hE := he.eq_of_nhds
  filter_upwards [he,hmax] with v hv hM
  change K v≤K z
  change conditional p ha hb e s n w v≤conditional p ha hb e s n w z at hM
  rw [← hv,← hE] at hM
  linarith

theorem physical_fit {p : V} (ha : 1<p 0) (ha2 : p 0<2) (hb : 0<p 1) (hb1 : p 1≤1)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (e : Fin k ↪ Fin 2) :
    let ha0 : 0<p 0 := by linarith
    let := Endpoint.poissonLaw_probability (p 0)
    let L := (Endpoint.poissonLaw (p 0)).map (Endpoint.poissonRoot (p 0))
    ∃ m : ℕ→Ω→ℝ×F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P) (L.prod (multivariateGaussian 0 (freeInfo p e)⁻¹)) ∧
      Tendsto (fun n ↦ P {w | ¬(0<nuisance p e n (m n w).2 0 ∧
        0<nuisance p e n (m n w).2 1 ∧
        ∃ j : Fin n,s.obs j w=1-(data p ha0 hb s n w).2.2 ∧
          (∀ i : Fin n,i≠j → s.obs i w<s.obs j w) ∧
          (∀ i : Fin n,0<s.obs i w+(m n w).1/rate (p 0) (p 1) n) ∧
          IsLocalMax (fun v : ℝ×F ↦ ∑ i ∈ Finset.univ.erase j,
            NSBeta.logDensity (-(v.1/rate (p 0) (p 1) n)) (s.obs j w) (s.obs i w) (nuisance p e n v.2))
            (m n w))}) atTop (𝓝 0) := by
  dsimp only
  have ha0 : 0<p 0 := by linarith
  obtain ⟨m,hm,hlim,hmax,hfeas⟩ := exists_fit ha ha2 hb hb1 s e
  refine ⟨m,hm,hlim,?_⟩
  have H := hmax.add hfeas
  rw [zero_add] at H
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0:ℕ),Endpoint.criticalRate_atTop.eventually (eventually_gt_atTop (0:ℝ))]
    with n hn hr
  apply le_trans (measure_mono_ae ?_) (measure_union_le _ _)
  let t := NSBetaConditionalTwoStatistics.reflect ha0 hb s
  filter_upwards [NSBetaConditionalFit.beta_sample_good t hn] with w hw hbad
  by_contra HH
  have hmax' : IsLocalMax (conditional p ha0 hb e s n w) (m n w) := not_not.mp (fun h ↦ HH (Or.inl h))
  have hpos : 0<nuisance p e n (m n w).2 0 ∧ 0<nuisance p e n (m n w).2 1 ∧
    0<1-(data p ha0 hb s n w).2.2+(m n w).1/rate (p 0) (p 1) n ∧
    ∀ i : Fin n,0<s.obs i w+(m n w).1/rate (p 0) (p 1) n ∧ s.obs i w<1 :=
    not_not.mp (fun h ↦ HH (Or.inr h))
  obtain ⟨j,hj,hbounds,hstrict⟩ := hw
  have hj' : s.obs j w=1-(data p ha0 hb s n w).2.2 := by
    change t.obs j w=Threshold.sampleMin t n w at hj
    dsimp only [t] at hj
    rw [NSBetaConditionalTwoStatistics.reflect_obs] at hj
    change s.obs j w=1-Threshold.sampleMin t n w
    linarith
  have hstrict' (i : Fin n) (hi : i≠j) : s.obs i w<s.obs j w := by
    have H := hstrict i hi
    change Threshold.sampleMin t n w<t.obs i w at H
    dsimp only [t] at H
    rw [NSBetaConditionalTwoStatistics.reflect_obs] at H
    change s.obs j w=1-Threshold.sampleMin t n w at hj'
    linarith
  have hleft (i : Fin n) : 0<s.obs i w := by
    have H := (hbounds i).2
    dsimp only [t] at H
    rw [NSBetaConditionalTwoStatistics.reflect_obs] at H
    linarith
  have H := physical_local_max ha0 hb e s (ne_of_gt hr) w j (m n w) hj'
    (by rw [← hj']; exact hleft j) hpos.2.2.1 hleft (fun i ↦ (hpos.2.2.2 i).1)
    (fun i hi ↦ hj' ▸ hstrict' i hi) hmax'
  apply hbad
  refine ⟨hpos.1,hpos.2.1,j,hj',hstrict',fun i ↦ (hpos.2.2.2 i).1,?_⟩
  rw [hj']
  exact H

end Asymptotics.NSBetaConditionalOppositeFractional
