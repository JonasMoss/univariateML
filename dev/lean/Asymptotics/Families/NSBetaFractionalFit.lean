module

public import Asymptotics.Families.NSBetaFractionalJoint
import all Asymptotics.Families.Beta

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace
namespace Asymptotics.NSBetaFractionalFit

open NSBetaMixedScores NSBetaMixedContrast NSBetaFractionalClearance NSBetaFractionalJoint
open NSBetaCriticalJoint (nuisance nuisance_norm)
open NSBetaCriticalFit (Data data data_measurable)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "F" => EuclideanSpace ℝ (Fin k)

noncomputable def floorGap (p : V) (n : ℕ) := (1+|rate (p 0) (p 1) n|)⁻¹^2
noncomputable def clipped (p : V) (e : Fin k ↪ Fin 2) (n : ℕ)
    (d : Data n) (z : ℝ×F) :=
  let A := max (p 0/2) (nuisance p e n z.2 0)
  let B := max (p 1/2) (nuisance p e n z.2 1)
  let u := z.1/rate (p 0) (p 1) n
  (A-1)*(∑ i,log (max (floorGap p n) (d.1 i+u)))+(B-1)*(∑ i,d.2.1 i)-
    (n:ℝ)*(A+B-1)*log (max (floorGap p n) (1+u))-(n:ℝ)*Beta.logPartition (A,B)-d.2.2

theorem clipped_continuous {p : V} (ha : 0<p 0) (hb : 0<p 1) (e : Fin k ↪ Fin 2) (n : ℕ) :
    Continuous (fun x : Data n×(ℝ×F) ↦ clipped p e n x.1 x.2) := by
  let T := Data n×(ℝ×F)
  let A (x : T) := max (p 0/2) (nuisance p e n x.2.2 0)
  let B (x : T) := max (p 1/2) (nuisance p e n x.2.2 1)
  let u (x : T) := x.2.1/rate (p 0) (p 1) n
  have hq : Continuous (fun x : T ↦ nuisance p e n x.2.2) := by unfold nuisance; fun_prop
  have hA : Continuous A := continuous_const.max ((PiLp.continuous_apply 2 _ 0).comp hq)
  have hB : Continuous B := continuous_const.max ((PiLp.continuous_apply 2 _ 1).comp hq)
  have hposA (x : T) : 0<A x := (half_pos ha).trans_le (le_max_left _ _)
  have hposB (x : T) : 0<B x := (half_pos hb).trans_le (le_max_left _ _)
  have hG : ContinuousOn (log ∘ Gamma) (Ioi (0:ℝ)) :=
    fun _ hx ↦ (Beta.analyticAt_logGamma hx).continuousAt.continuousWithinAt
  have hpart : Continuous (fun x : T ↦ Beta.logPartition (A x,B x)) := by
    have H := ((hG.comp_continuous hA hposA).add (hG.comp_continuous hB hposB)).sub
      (hG.comp_continuous (hA.add hB) (fun x ↦ add_pos (hposA x) (hposB x)))
    convert H using 1
    funext x
    exact Beta.logPartition_eq (show (A x,B x)∈UnivariateML.Beta.domain from ⟨hposA x,hposB x⟩)
  have hfloor : 0<floorGap p n := by unfold floorGap; positivity
  have hu : Continuous u := by unfold u; fun_prop
  have hleft : Continuous (fun x : T ↦ ∑ i,log (max (floorGap p n) (x.1.1 i+u x))) := by
    apply continuous_finsetSum
    intro i _
    exact (continuous_const.max (((continuous_apply i).comp (continuous_fst.comp continuous_fst)).add hu)).log
      (fun x ↦ (hfloor.trans_le (le_max_left _ _)).ne')
  have hright : Continuous (fun x : T ↦ ∑ i,x.1.2.1 i) := by fun_prop
  have hw : Continuous (fun x : T ↦ log (max (floorGap p n) (1+u x))) :=
    (continuous_const.max (continuous_const.add hu)).log (fun x ↦ (hfloor.trans_le (le_max_left _ _)).ne')
  have H := ((((hA.sub (continuous_const (y:=(1:ℝ)))).mul hleft).add ((hB.sub (continuous_const (y:=(1:ℝ)))).mul hright)).sub
    ((continuous_const (y:=(n:ℝ))).mul (((hA.add hB).sub (continuous_const (y:=(1:ℝ)))).mul hw))).sub ((continuous_const (y:=(n:ℝ))).mul hpart)
  have HH := H.sub (continuous_snd.comp (continuous_snd.comp continuous_fst) : Continuous (fun x : T ↦ x.1.2.2))
  convert HH using 1
  funext x
  unfold clipped
  dsimp [A,B,u]
  ring

/-- The oracle window is feasible and the continuous clipped criterion
equals the genuine likelihood there, with probability tending to one. -/
theorem window_good {p : V} (ha : 1<p 0) (ha2 : p 0<2) (hb : 0<p 1)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (e : Fin k ↪ Fin 2) :
    Tendsto (fun n ↦ P {w | ¬(0<radius p e s n w ∧
      ∀ z∈Metric.closedBall (oracle p e s n w) (radius p e s n w),
        clipped p e n (data p s n w) z=jointContrast p e s n w z ∧
        0<nuisance p e n z.2 0 ∧ 0<nuisance p e n z.2 1 ∧
        0<1+z.1/rate (p 0) (p 1) n ∧
        ∀ i : Fin n,0<s.obs i w+z.1/rate (p 0) (p 1) n ∧ s.obs i w<1)}) atTop (𝓝 0) := by
  have ha0 : 0<p 0 := zero_lt_one.trans ha
  let := Endpoint.poissonLaw_probability (p 0)
  let := (Measure.isProbabilityMeasure_map_iff (Endpoint.measurable_poissonRoot (p 0)).aemeasurable).mpr
    (inferInstance : IsProbabilityMeasure (Endpoint.poissonLaw (p 0)))
  let r := rate (p 0) (p 1)
  rw [tendsto_order]
  refine ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hT⟩ := boundedInProbability_of_limit (oracle_limit ha ha2 hb s e) (η/2) hη2
  obtain ⟨δ,hδ,hRad⟩ := radius_probability ha ha2 hb s e (η/2) hη2
  let M := R+1
  have hM : 0<M := by dsimp [M]; linarith
  have hs : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop := tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  have hRate := Edge.scale_tendsto (NSBetaEdge.edge ha0 hb).1
  filter_upwards [hT,hRad,hRate.eventually (eventually_gt_atTop (max 1 (1/δ))),
    hs.eventually (eventually_gt_atTop (M/(min (p 0) (p 1)/2))),
    eventually_gt_atTop (0:ℕ)] with n hT hRad hrn hs hn
  have hr : 0<r n := Edge.scale_pos (NSBetaEdge.edge ha0 hb).1 hn
  let A := {w | R<‖oracle p e s n w‖}
  let B := {w | radius p e s n w≤δ}
  have hsub : {w | ¬(0<radius p e s n w ∧
      ∀ z∈Metric.closedBall (oracle p e s n w) (radius p e s n w),
        clipped p e n (data p s n w) z=jointContrast p e s n w z ∧
        0<nuisance p e n z.2 0 ∧ 0<nuisance p e n z.2 1 ∧
        0<1+z.1/r n ∧ ∀ i : Fin n,0<s.obs i w+z.1/r n ∧ s.obs i w<1)} ≤ᵐ[P] A∪B := by
    filter_upwards [NSBetaEdge.sample_lt_one s] with w hw hbad
    by_contra h
    have hO : ‖oracle p e s n w‖≤R := le_of_not_gt fun hh ↦ h (Or.inl hh)
    have hRad : δ<radius p e s n w := lt_of_not_ge fun hh ↦ h (Or.inr hh)
    apply hbad
    refine ⟨hδ.trans hRad,fun z hz ↦ ?_⟩
    have hnorm : ‖z‖≤M := by
      have hh := norm_add_le (z-oracle p e s n w) (oracle p e s n w)
      rw [sub_add_cancel] at hh
      have H : ‖z-oracle p e s n w‖≤1 := (by simpa [dist_eq_norm] using Metric.mem_closedBall.mp hz : ‖z-oracle p e s n w‖≤radius p e s n w).trans (radius_le_one p e s n w)
      dsimp [M]; linarith
    have hz2 : ‖z.2‖≤M := (le_max_right _ _).trans (by simpa [Prod.norm_def] using hnorm)
    have hF := window_feasible hn hr (hδ.trans hRad) hz
    have hfloor : 0<floorGap p n := by unfold floorGap; positivity
    have hf : floorGap p n≤δ/r n := by
      have hr1 : 1/δ<r n := (le_max_right _ _).trans_lt hrn
      have hδr : 1<r n*δ := by
        have H := (div_lt_iff₀ hδ).mp hr1
        linarith
      have h₁ : (r n)⁻¹≤δ := by
        rw [inv_eq_one_div]
        exact (div_le_iff₀ hr).mpr (by linarith)
      unfold floorGap
      rw [show rate (p 0) (p 1) n=r n from rfl,abs_of_pos hr]
      have H := inv_anti₀ hr (by linarith : r n≤1+r n)
      have HH := pow_le_pow_left₀ (inv_nonneg.mpr (by linarith : 0≤1+r n)) H 2
      exact HH.trans (by rw [pow_two,div_eq_mul_inv]; exact mul_le_mul_of_nonneg_right h₁ (inv_nonneg.mpr hr.le))
    have hwidth : floorGap p n≤1+z.1/r n := by
      apply hf.trans
      apply (div_le_iff₀ hr).mpr
      rw [add_mul,one_mul,div_mul_cancel₀ _ hr.ne']
      linarith [hF.1]
    have hL (i : Fin n) : floorGap p n≤s.obs i w+z.1/r n := by
      apply hf.trans
      apply (div_le_iff₀ hr).mpr
      rw [add_mul,div_mul_cancel₀ _ hr.ne']
      linarith [hF.2 i]
    have hq (i : Fin 2) : p i/2≤nuisance p e n z.2 i := by
      have hmin : 0<min (p 0) (p 1)/2 := half_pos (lt_min ha0 hb)
      have hh := (div_lt_iff₀ hmin).mp hs
      have hs' : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
      have hbound := (nuisance_norm (p:=p) e hn z.2 i).trans (div_le_div_of_nonneg_right hz2 hs'.le)
      have hh' : M/sqrt (n:ℝ)<min (p 0) (p 1)/2 := (div_lt_iff₀ hs').mpr (by linarith)
      have hi : min (p 0) (p 1)≤p i := by
        fin_cases i
        · exact min_le_left _ _
        · exact min_le_right _ _
      linarith [(abs_le.mp hbound).1,hi]
    refine ⟨?_,(half_pos ha0).trans_le (hq 0),(half_pos hb).trans_le (hq 1),
      hfloor.trans_le hwidth,fun i ↦ ⟨hfloor.trans_le (hL i),hw i⟩⟩
    unfold clipped data jointContrast contrast
    dsimp only
    rw [max_eq_right (hq 0),max_eq_right (hq 1),max_eq_right (show floorGap p n≤1+z.1/rate (p 0) (p 1) n from hwidth)]
    simp_rw [max_eq_right (show floorGap p n≤s.obs _ w+z.1/rate (p 0) (p 1) n from hL _)]
    simp
  have hhalf : η/2+η/2=η := by rw [← two_mul,mul_comm,ENNReal.div_mul_cancel (by norm_num) (by simp)]
  exact (measure_mono_ae hsub).trans_lt ((measure_union_le _ _).trans_lt (hhalf ▸ ENNReal.add_lt_add hT hRad))


/-- Actual mixed-rate joint local maximum selected on the random cleared
window. There is no assumption that the chosen likelihood maximum exists
globally or that a different root would be equivalent. -/
theorem exists_joint_fit {p : V} (ha : 1<p 0) (ha2 : p 0<2) (hb : 0<p 1)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (e : Fin k ↪ Fin 2) :
    let := Endpoint.poissonLaw_probability (p 0)
    let L := (Endpoint.poissonLaw (p 0)).map (Endpoint.poissonRoot (p 0))
    ∃ m : ℕ→Ω→ℝ×F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P) (L.prod (multivariateGaussian 0 (freeInfo p e)⁻¹)) ∧
      Tendsto (fun n ↦ P {w | ¬IsLocalMax (jointContrast p e s n w) (m n w)}) atTop (𝓝 0) ∧
      Tendsto (fun n ↦ P {w | ¬(0<nuisance p e n (m n w).2 0 ∧ 0<nuisance p e n (m n w).2 1 ∧
        0<1+(m n w).1/rate (p 0) (p 1) n ∧
        ∀ i : Fin n,0<s.obs i w+(m n w).1/rate (p 0) (p 1) n ∧ s.obs i w<1)}) atTop (𝓝 0) := by
  let := Endpoint.poissonLaw_probability (p 0)
  let := (Measure.isProbabilityMeasure_map_iff (Endpoint.measurable_poissonRoot (p 0)).aemeasurable).mpr
    (inferInstance : IsProbabilityMeasure (Endpoint.poissonLaw (p 0)))
  have ha0 : 0<p 0 := zero_lt_one.trans ha
  have horacle := oracle_limit ha ha2 hb s e
  choose select hsel hmax using fun n ↦ SupportWindowSelector.exists_window_selector (clipped_continuous ha0 hb e n)
  let m n w := select n (data p s n w,oracle p e s n w,radius p e s n w)
  have hm n : AEMeasurable (m n) P := (hsel n).comp_aemeasurable
    ((data_measurable p s n).prodMk ((horacle.forall_aemeasurable n).prodMk (radius_measurable ha ha2 hb s e n)))
  have hgood := window_good ha ha2 hb s e
  have hFit : Tendsto (fun n ↦ P {w | ¬(m n w∈Metric.closedBall (oracle p e s n w) (radius p e s n w) ∧
      IsMaxOn (jointContrast p e s n w) (Metric.closedBall (oracle p e s n w) (radius p e s n w)) (m n w))}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hgood (fun _ ↦ bot_le)
    intro n
    apply measure_mono
    intro w hbad hG
    apply hbad
    have H := hmax n (data p s n w) (oracle p e s n w) (radius p e s n w) hG.1
    refine ⟨H.1,fun z hz ↦ ?_⟩
    have hm' := H.2 hz
    change clipped p e n (data p s n w) z≤clipped p e n (data p s n w) (m n w) at hm'
    rw [(hG.2 z hz).1,(hG.2 (m n w) H.1).1] at hm'
    exact hm'
  have H := SupportFractionalSelection.selected_max_limit
    (L:=jointContrast p e s) (Q:=separated p e s) (o:=oracle p e s) (m:=m) (a:=radius p e s)
    (radius_probability ha ha2 hb s e) (separated_gap_probability ha ha2 hb s e)
    (uniform_separated ha ha2 hb s e) hFit
  have hlim := limit_of_sub_tendstoInMeasure horacle hm H.1
  refine ⟨m,hm,hlim,H.2,?_⟩
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hgood (fun _ ↦ bot_le)
  intro n
  apply measure_mono
  intro w hbad hG
  apply hbad
  have H := hmax n (data p s n w) (oracle p e s n w) (radius p e s n w) hG.1
  exact (hG.2 (m n w) H.1).2

end Asymptotics.NSBetaFractionalFit
