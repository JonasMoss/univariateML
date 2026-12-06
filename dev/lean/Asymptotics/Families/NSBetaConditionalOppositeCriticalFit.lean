module

public import Asymptotics.Families.NSBetaConditionalOppositeCritical
import all Asymptotics.Families.Beta

set_option linter.style.header false
set_option maxHeartbeats 800000
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.NSBetaConditionalOppositeCriticalFit
open NSBetaConditionalOppositeCritical NSBetaCriticalJoint NSBetaMixedScores
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "F" => EuclideanSpace ℝ (Fin k)
abbrev Data (n : ℕ) := NSBetaCriticalFit.Data n × (ℝ×ℝ×ℝ)

noncomputable def clippedAdjust (p : V) (e : Fin k ↪ Fin 2) (n : ℕ)
    (d : ℝ×ℝ×ℝ) (z : ℝ×F) :=
  let A := max (p 0/2) (nuisance p e n z.2 0)
  let B := max (p 1/2) (nuisance p e n z.2 1)
  let m := max 0 (min (1/4) d.2.2)
  let u := max (-1/4) (min (1/4) (z.1/rate n))
  (A-p 0)*d.1+(B-p 1)*d.2.1+
      (Beta.logPartition (A,B)-NSBetaConditionalJoint.partition p)+
      (-(A-1)*(log (1-m+u)-log (1-m))+
      (B+A-1)*(log (1+u)-((n:ℝ)-1)*(log (1-m+u)-log (1-m)-log (1+u))))

noncomputable def clipped (p : V) (e : Fin k ↪ Fin 2) (n : ℕ)
    (d : Data n) (z : ℝ×F) :=
  NSBetaCriticalFit.clipped p e n d.1 z+clippedAdjust p e n d.2 z

theorem partition_continuous : ContinuousOn Beta.logPartition UnivariateML.Beta.domain := by
  have hG : ContinuousOn (log ∘ Gamma) (Ioi (0:ℝ)) :=
    fun _ hx ↦ (Beta.analyticAt_logGamma hx).continuousAt.continuousWithinAt
  have h1 : ContinuousOn (fun x : ℝ×ℝ ↦ log (Gamma x.1)) UnivariateML.Beta.domain :=
    hG.comp continuous_fst.continuousOn (fun x hx ↦ hx.1)
  have h2 : ContinuousOn (fun x : ℝ×ℝ ↦ log (Gamma x.2)) UnivariateML.Beta.domain :=
    hG.comp continuous_snd.continuousOn (fun x hx ↦ hx.2)
  have h3 : ContinuousOn (fun x : ℝ×ℝ ↦ log (Gamma (x.1+x.2))) UnivariateML.Beta.domain :=
    hG.comp (continuous_fst.add continuous_snd).continuousOn
    (fun x hx ↦ add_pos hx.1 hx.2)
  exact ((h1.add h2).sub h3).congr (fun x hx ↦ Beta.logPartition_eq hx)

theorem continuous_adjust_raw {T : Type*} [TopologicalSpace T]
    (p : V) (n : ℕ) (A B D E m u : T→ℝ)
    (hA : Continuous A) (hB : Continuous B) (hD : Continuous D) (hE : Continuous E)
    (hm : Continuous m) (hu : Continuous u)
    (hposA : ∀ x,0<A x) (hposB : ∀ x,0<B x)
    (hm1 : ∀ x,m x≤1/4) (hu1 : ∀ x,-1/4≤u x) :
    Continuous (fun x : T ↦ (A x-p 0)*D x+(B x-p 1)*E x+
      (Beta.logPartition (A x,B x)-NSBetaConditionalJoint.partition p)+
      (-(A x-1)*(log (1-m x+u x)-log (1-m x))+
      (B x+A x-1)*(log (1+u x)-((n:ℝ)-1)*(log (1-m x+u x)-log (1-m x)-log (1+u x))))) := by
  have hlog1 : Continuous (fun x : T ↦ log (1-m x+u x)) :=
    ((continuous_const.sub hm).add hu).log (fun x ↦ show 1-m x+u x≠0 from ne_of_gt (by linarith [hm1 x,hu1 x]))
  have hlog2 : Continuous (fun x : T ↦ log (1-m x)) :=
    (continuous_const.sub hm).log (fun x ↦ show 1-m x≠0 from ne_of_gt (by linarith [hm1 x]))
  have hlog3 : Continuous (fun x : T ↦ log (1+u x)) :=
    (continuous_const.add hu).log (fun x ↦ show 1+u x≠0 from ne_of_gt (by linarith [hu1 x]))
  have hpart : Continuous (fun x : T ↦ Beta.logPartition (A x,B x)) :=
    partition_continuous.comp_continuous (f:=fun x : T ↦ (A x,B x)) (hA.prodMk hB) (fun x ↦ ⟨hposA x,hposB x⟩)
  have hc : Continuous (fun x : T ↦
    -(A x-1)*(log (1-m x+u x)-log (1-m x))+
    (B x+A x-1)*(log (1+u x)-((n:ℝ)-1)*(log (1-m x+u x)-log (1-m x)-log (1+u x)))) :=
    (((hA.sub continuous_const).neg.mul (hlog1.sub hlog2)).add
      (((hB.add hA).sub continuous_const).mul
        (hlog3.sub (((hlog1.sub hlog2).sub hlog3).const_mul ((n:ℝ)-1)))))
  exact ((((hA.sub continuous_const).mul hD).add
      ((hB.sub continuous_const).mul hE)).add
      (hpart.sub continuous_const)).add hc

theorem clippedAdjust_continuous {p : V} (ha : 0<p 0) (hb : 0<p 1) (e : Fin k ↪ Fin 2) (n : ℕ) :
    Continuous (fun x : (ℝ×ℝ×ℝ)×(ℝ×F) ↦ clippedAdjust p e n x.1 x.2) := by
  let T := (ℝ×ℝ×ℝ)×(ℝ×F)
  let A (x : T) := max (p 0/2) (nuisance p e n x.2.2 0)
  let B (x : T) := max (p 1/2) (nuisance p e n x.2.2 1)
  let m (x : T) := max 0 (min (1/4) x.1.2.2)
  let u (x : T) := max (-1/4) (min (1/4) (x.2.1/rate n))
  have hq : Continuous (fun x : T ↦ nuisance p e n x.2.2) :=
    continuous_const.add ((continuous_const (y:=(sqrt (n:ℝ))⁻¹)).smul
      ((Held.includeCoordinates e).continuous.comp continuous_snd.snd))
  have hA : Continuous A := continuous_const.max ((PiLp.continuous_apply 2 _ 0).comp hq)
  have hB : Continuous B := continuous_const.max ((PiLp.continuous_apply 2 _ 1).comp hq)
  have hm : Continuous m := continuous_const.max (continuous_const.min continuous_fst.snd.snd)
  have hu : Continuous u := continuous_const.max (continuous_const.min (continuous_snd.fst.div_const _))
  have hm1 (x : T) : m x≤1/4 := max_le (by norm_num) (min_le_left _ _)
  have hu1 (x : T) : -1/4≤u x := le_max_left _ _
  have hposA (x : T) : 0<A x := (half_pos ha).trans_le (le_max_left _ _)
  have hposB (x : T) : 0<B x := (half_pos hb).trans_le (le_max_left _ _)
  exact continuous_adjust_raw p n A B (fun x : T ↦ x.1.1) (fun x : T ↦ x.1.2.1) m u
    hA hB continuous_fst.fst continuous_fst.snd.fst hm hu hposA hposB hm1 hu1

theorem clipped_continuous {p : V} (ha : 0<p 0) (hb : 0<p 1) (e : Fin k ↪ Fin 2) (n : ℕ) :
    Continuous (fun x : Data n×(ℝ×F) ↦ clipped p e n x.1 x.2) := by
  have H := (NSBetaCriticalFit.clipped_continuous ha hb e n).comp
    (continuous_fst.fst.prodMk continuous_snd : Continuous (fun x : Data n×(ℝ×F) ↦ (x.1.1,x.2)))
  have H' := (clippedAdjust_continuous ha hb e n).comp
    (continuous_fst.snd.prodMk continuous_snd : Continuous (fun x : Data n×(ℝ×F) ↦ (x.1.2,x.2)))
  exact H.add H'

noncomputable def data' (p : V) (ha : 0<p 0) (hb : 0<p 1)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (n : ℕ) (w : Ω) : Data n :=
  (NSBetaCriticalFit.data p s n w,data p ha hb s n w)

theorem data'_measurable (p : V) (ha : 0<p 0) (hb : 0<p 1)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (n : ℕ) :
    AEMeasurable (data' p ha hb s n) P :=
  (NSBetaCriticalFit.data_measurable p s n).prodMk (data_measurable p ha hb s n)

theorem shift_window (M : ℝ) (hM : 0<M) :
    ∀ᶠ n : ℕ in atTop, ∀ u : ℝ, |u|≤M →
      |u/rate n|≤M/sqrt (n:ℝ) ∧ |u/rate n|≤1/4 := by
  have hratio := Endpoint.GPDJoint.critical_sqrt_ratio.eventually
    (Iio_mem_nhds (show (0:ℝ)<1 by norm_num))
  filter_upwards [hratio,Endpoint.criticalRate_atTop.eventually (eventually_gt_atTop (4*M)),
    eventually_gt_atTop (0:ℕ)] with n hr hR hn u hu
  change 4*M<rate n at hR
  have hr0 : 0<rate n := (show 0<4*M by positivity).trans hR
  have hs0 : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hh : sqrt (n:ℝ)≤rate n := by
    have ht : sqrt (n:ℝ)/rate n<1 := hr
    exact (div_lt_iff₀ hr0).mp ht |>.le.trans_eq (one_mul _)
  rw [abs_div,abs_of_pos hr0]
  constructor
  · exact (div_le_div_of_nonneg_right hu hr0.le).trans (div_le_div_of_nonneg_left hM.le hs0 hh)
  · exact (div_le_div_of_nonneg_right hu hr0.le).trans
      ((div_le_iff₀ hr0).mpr (by linarith))


theorem minimum_small {p : V} (ha : 0<p 0) (hb : 0<p 1) (hb1 : p 1≤1)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) :
    Tendsto (fun n ↦ P {w | ¬(0≤(data p ha hb s n w).2.2 ∧
      (data p ha hb s n w).2.2≤1/4)}) atTop (𝓝 0) := by
  let t := NSBetaConditionalTwoStatistics.reflect ha hb s
  let := isProbabilityMeasureBeta hb ha
  have H := tendstoInMeasure_iff_norm.mp (SupportExtremePlugIn.minimum_rootN_negligible
    (NSBetaEdge.edge hb ha).1 (by linarith) t) 1 (by norm_num)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  have hs := Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [eventually_gt_atTop (0:ℕ),hs.eventually (eventually_gt_atTop (4:ℝ))] with n hn hN
  apply measure_mono_ae
  filter_upwards [NSBetaConditionalFit.beta_sample_good t hn] with w hw
  intro hbad
  obtain ⟨j,hj,hpos,hstrict⟩ := hw
  have hm : 0≤Threshold.sampleMin t n w := by rw [← hj]; exact (hpos j).1.le
  have hm' : 1/4<Threshold.sampleMin t n w := by
    by_contra! h
    exact hbad ⟨hm,h⟩
  change 1≤‖sqrt (n:ℝ)*Threshold.sampleMin t n w-0‖
  rw [sub_zero,Real.norm_eq_abs,abs_of_nonneg (mul_nonneg (sqrt_nonneg _) hm)]
  change 4<sqrt (n:ℝ) at hN
  nlinarith

theorem clip_eq_probability {p : V} (ha2 : p 0=2) (hb : 0<p 1) (hb1 : p 1≤1)
    (e : Fin k ↪ Fin 2) (s : IIDSample P (betaMeasure (p 0) (p 1)))
    (M : ℝ) (hM : 0<M) :
    let ha : 0<p 0 := by linarith
    Tendsto (fun n ↦ P {w | ∃ z : ℝ×F,‖z‖≤M ∧
      clipped p e n (data' p ha hb s n w) z ≠ conditional p ha hb e s n w z}) atTop (𝓝 0) := by
  dsimp only
  have ha : 0<p 0 := by linarith
  have H := (NSBetaCriticalFit.clip_eq_probability ha2 hb e s M hM).add (minimum_small ha hb hb1 s)
  rw [zero_add] at H
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [shift_window M hM,NSBetaConditionalJointFit.positive_uniform ha hb e M] with n hshift hpos
  apply le_trans (measure_mono ?_) (measure_union_le _ _)
  rintro w ⟨z,hz,herr⟩
  by_contra hbad
  have hnorm := max_le_iff.mp (show max ‖z.1‖ ‖z.2‖≤M from hz)
  have hstep := hshift z.1 (by simpa only [Real.norm_eq_abs] using hnorm.1)
  have hQ := hpos z.2 hnorm.2
  have hm : 0≤(data p ha hb s n w).2.2 ∧ (data p ha hb s n w).2.2≤1/4 :=
    not_not.mp (fun h ↦ hbad (Or.inr h))
  have hEq : NSBetaCriticalFit.clipped p e n (NSBetaCriticalFit.data p s n w) z =
      jointContrast p e s n w z := by
    by_contra h
    exact hbad (Or.inl ⟨z,hz,Or.inl h⟩)
  apply herr
  unfold clipped clippedAdjust conditional data'
  dsimp only
  rw [hEq,max_eq_right (hQ 0),max_eq_right (hQ 1),min_eq_right hm.2,max_eq_right hm.1,
    min_eq_right (abs_le.mp hstep.2).2,max_eq_right (show (-1:ℝ)/4≤z.1/rate n by linarith [(abs_le.mp hstep.2).1])]
  unfold adjust NSBetaConditionalJoint.partition NSBetaConditionalOpposite.correction
  rfl

theorem uniform_quadratic {p : V} (ha2 : p 0=2) (hb : 0<p 1) (hb1 : p 1≤1)
    (e : Fin k ↪ Fin 2) (s : IIDSample P (betaMeasure (p 0) (p 1))) (M ε : ℝ)
    (hM : 0<M) (hε : 0<ε) :
    let ha : 0<p 0 := by linarith
    Tendsto (fun n ↦ P {w | ∃ z : ℝ×F,‖z‖≤M ∧
      ε≤|conditional p ha hb e s n w z-quadratic p e s n w z|}) atTop (𝓝 0) := by
  dsimp only
  have ha : 0<p 0 := by linarith
  have H := (uniform_joint ha2 hb e s M (ε/2) hM (by positivity)).add
    (uniform_adjust ha hb hb1 e s M (ε/2) hM (by positivity))
  rw [zero_add] at H
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [shift_window M hM] with n hshift
  apply le_trans (measure_mono ?_) (measure_union_le _ _)
  rintro w ⟨z,hz,herr⟩
  by_contra hbad
  have hnorm := max_le_iff.mp (show max ‖z.1‖ ‖z.2‖≤M from hz)
  have hstep := hshift z.1 (by simpa only [Real.norm_eq_abs] using hnorm.1)
  have hA : |jointContrast p e s n w z-quadratic p e s n w z|<ε/2 :=
    lt_of_not_ge fun h ↦ hbad (Or.inl ⟨z,hz,h⟩)
  have hB : |adjust p (nuisance p e n z.2) n (data p ha hb s n w) (z.1/rate n)|<ε/2 :=
    lt_of_not_ge fun h ↦ hbad (Or.inr ⟨(z.1/rate n,z.2),hstep.1,hnorm.2,h⟩)
  have H := abs_add_le (jointContrast p e s n w z-quadratic p e s n w z)
    (adjust p (nuisance p e n z.2) n (data p ha hb s n w) (z.1/rate n))
  have he : conditional p ha hb e s n w z-quadratic p e s n w z =
      jointContrast p e s n w z-quadratic p e s n w z+
      adjust p (nuisance p e n z.2) n (data p ha hb s n w) (z.1/rate n) := by
    unfold conditional; ring
  rw [he] at herr
  linarith

theorem exists_fit {p : V} (ha2 : p 0=2) (hb : 0<p 1) (hb1 : p 1≤1)
    (e : Fin k ↪ Fin 2) (s : IIDSample P (betaMeasure (p 0) (p 1))) :
    let ha : 0<p 0 := by linarith
    ∃ m : ℕ→Ω→ℝ×F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        ((gaussianReal 0 (coefficient p)⁻¹.toNNReal).prod
          (multivariateGaussian 0 (freeInfo p e)⁻¹)) ∧
      Tendsto (fun n ↦ P {w | ¬IsLocalMax (conditional p ha hb e s n w) (m n w)}) atTop (𝓝 0) := by
  dsimp only
  have ha : 0<p 0 := by linarith
  have horacle := NSBetaCriticalFit.oracle_limit ha2 hb e s
  choose select hsel hmax using fun n ↦ SupportWindowSelector.exists_window_selector (clipped_continuous ha hb e n)
  let o := NSBetaCriticalFit.oracle p e s
  let m n w := select n (data' p ha hb s n w,o n w,1)
  have hm n : AEMeasurable (m n) P := (hsel n).comp_aemeasurable
    ((data'_measurable p ha hb s n).prodMk ((horacle.forall_aemeasurable n).prodMk aemeasurable_const))
  obtain ⟨κ,hκ,hgap⟩ := NSBetaCriticalFit.quadratic_gap ha hb e s
  let L := conditional p ha hb e s
  let C n w := clipped p e n (data' p ha hb s n w)
  have heq (M : ℝ) (hM : 0<M) : Tendsto (fun n ↦ P {w | ∃ z,‖z‖≤M ∧ C n w z≠L n w z}) atTop (𝓝 0) :=
    clip_eq_probability ha2 hb hb1 e s M hM
  have hexp (M : ℝ) (hM : 0<M) (δ : ℝ) (hδ : 0<δ) :
      Tendsto (fun n ↦ P {w | ∃ z,‖z‖≤M ∧ δ≤|C n w z-quadratic p e s n w z|}) atTop (𝓝 0) := by
    have H := (uniform_quadratic ha2 hb hb1 e s M δ hM hδ).add (heq M hM)
    rw [zero_add] at H
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds H (fun _ ↦ bot_le)
    intro n
    apply le_trans (measure_mono ?_) (measure_union_le _ _)
    rintro w ⟨z,hz,herr⟩
    by_cases h : C n w z=L n w z
    · left; refine ⟨z,hz,?_⟩
      change δ≤|L n w z-quadratic p e s n w z|
      rw [← h]
      exact herr
    · right; exact ⟨z,hz,h⟩
  have H := SupportQuadraticSelection.selected_max_limit (P:=P) (L:=L) (C:=C) (Q:=quadratic p e s)
    (o:=o) (m:=m) (boundedInProbability_of_limit horacle) hκ hgap hexp heq
    (fun n ↦ ae_of_all _ fun w ↦ hmax n (data' p ha hb s n w) (o n w) 1 zero_lt_one)
  exact ⟨m,hm,limit_of_sub_tendstoInMeasure horacle hm H.1,H.2⟩


theorem physical_local_max {p : V} (ha : 0<p 0) (hb : 0<p 1)
    (e : Fin k ↪ Fin 2) (s : IIDSample P (betaMeasure (p 0) (p 1)))
    {n : ℕ} (w : Ω) (j : Fin n) (z : ℝ×F)
    (hj : s.obs j w=1-(data p ha hb s n w).2.2)
    (hwidth : 0<1-(data p ha hb s n w).2.2)
    (hwidth' : 0<1-(data p ha hb s n w).2.2+z.1/rate n)
    (hleft : ∀ i : Fin n,0<s.obs i w)
    (hleft' : ∀ i : Fin n,0<s.obs i w+z.1/rate n)
    (hright : ∀ i : Fin n,i≠j → s.obs i w<1-(data p ha hb s n w).2.2)
    (hmax : IsLocalMax (conditional p ha hb e s n w) z) :
    IsLocalMax (fun v : ℝ×F ↦ ∑ i ∈ Finset.univ.erase j,
      NSBeta.logDensity (-(v.1/rate n)) (1-(data p ha hb s n w).2.2)
        (s.obs i w) (nuisance p e n v.2)) z := by
  let U := 1-(data p ha hb s n w).2.2
  let K := fun v : ℝ×F ↦ ∑ i ∈ Finset.univ.erase j,
    NSBeta.logDensity (-(v.1/rate n)) U (s.obs i w) (nuisance p e n v.2)
  have hw : ∀ᶠ v : ℝ×F in 𝓝 z,0<U+v.1/rate n :=
    ((continuous_const.add (continuous_fst.div_const (rate n))).continuousAt.eventually
      (Ioi_mem_nhds hwidth'))
  have hi (i : Fin n) : ∀ᶠ v : ℝ×F in 𝓝 z,0<s.obs i w+v.1/rate n :=
    ((continuous_const.add (continuous_fst.div_const (rate n))).continuousAt.eventually
      (Ioi_mem_nhds (hleft' i)))
  have hAll : ∀ᶠ v : ℝ×F in 𝓝 z,∀ i : Fin n,0<s.obs i w+v.1/rate n :=
    eventually_all.mpr hi
  have he : (fun v ↦ K v-∑ i ∈ Finset.univ.erase j,NSBeta.logDensity 0 U (s.obs i w) p)=ᶠ[𝓝 z]
      conditional p ha hb e s n w := by
    filter_upwards [hw,hAll] with v hv hV
    exact physical_contrast ha hb e s w j v hj hwidth hv hleft hV hright
  have hE := he.eq_of_nhds
  filter_upwards [he,hmax] with v hv hM
  change K v≤K z
  change conditional p ha hb e s n w v≤conditional p ha hb e s n w z at hM
  rw [← hv,← hE] at hM
  linarith

theorem physical_fit {p : V} (ha2 : p 0=2) (hb : 0<p 1) (hb1 : p 1≤1)
    (e : Fin k ↪ Fin 2) (s : IIDSample P (betaMeasure (p 0) (p 1))) :
    let ha : 0<p 0 := by linarith
    ∃ m : ℕ→Ω→ℝ×F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        ((gaussianReal 0 (coefficient p)⁻¹.toNNReal).prod
          (multivariateGaussian 0 (freeInfo p e)⁻¹)) ∧
      Tendsto (fun n ↦ P {w | ¬(0<nuisance p e n (m n w).2 0 ∧
        0<nuisance p e n (m n w).2 1 ∧
        ∃ j : Fin n,s.obs j w=1-(data p ha hb s n w).2.2 ∧
          (∀ i : Fin n,i≠j → s.obs i w<s.obs j w) ∧
          (∀ i : Fin n,0<s.obs i w+(m n w).1/rate n) ∧
          IsLocalMax (fun v : ℝ×F ↦ ∑ i ∈ Finset.univ.erase j,
            NSBeta.logDensity (-(v.1/rate n)) (s.obs j w) (s.obs i w) (nuisance p e n v.2))
            (m n w))}) atTop (𝓝 0) := by
  dsimp only
  have ha : 0<p 0 := by linarith
  obtain ⟨m,hm,hlim,hmax⟩ := exists_fit ha2 hb hb1 e s
  refine ⟨m,hm,hlim,?_⟩
  rw [tendsto_order]
  refine ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
  intro η hη
  have hη4 : 0<η/4 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hT⟩ := boundedInProbability_of_limit hlim (η/4) hη4
  let M := R+1
  have hM : 0<M := by dsimp [M]; linarith
  have hFeas := NSBetaCriticalFit.clip_eq_probability ha2 hb e s M hM
  have hsmall := minimum_small ha hb hb1 s
  let t := NSBetaConditionalTwoStatistics.reflect ha hb s
  filter_upwards [hT,hFeas.eventually (Iio_mem_nhds hη4),
    hsmall.eventually (Iio_mem_nhds hη4),hmax.eventually (Iio_mem_nhds hη4),
    shift_window M hM,eventually_gt_atTop (0:ℕ)] with n hT hF hS hL hshift hn
  let A := {w | R<‖m n w‖}
  let B := {w | ∃ z : ℝ×F,‖z‖≤M ∧
      (NSBetaCriticalFit.clipped p e n (NSBetaCriticalFit.data p s n w) z≠jointContrast p e s n w z ∨
       ¬(0<nuisance p e n z.2 0 ∧ 0<nuisance p e n z.2 1 ∧ 0<1+z.1/rate n ∧
         ∀ i : Fin n,0<s.obs i w+z.1/rate n ∧ s.obs i w<1))}
  let C := {w | ¬(0≤(data p ha hb s n w).2.2 ∧ (data p ha hb s n w).2.2≤1/4)}
  let D := {w | ¬IsLocalMax (conditional p ha hb e s n w) (m n w)}
  apply lt_of_le_of_lt (measure_mono_ae (t:=((A∪B)∪C)∪D) ?_) ?_
  · filter_upwards [NSBetaConditionalFit.beta_sample_good t hn] with w hw hbad
    by_contra HH
    let z := m n w
    have hz : ‖z‖≤M := (le_of_not_gt (show ¬R<‖z‖ from fun h ↦ HH (Or.inl (Or.inl (Or.inl h))))).trans
      (by dsimp [M]; linarith)
    have hpos : 0<nuisance p e n z.2 0 ∧ 0<nuisance p e n z.2 1 ∧
        0<1+z.1/rate n ∧ ∀ i : Fin n,0<s.obs i w+z.1/rate n ∧ s.obs i w<1 := by
      by_contra h
      exact HH (Or.inl (Or.inl (Or.inr ⟨z,hz,Or.inr h⟩)))
    have hc : 0≤(data p ha hb s n w).2.2 ∧ (data p ha hb s n w).2.2≤1/4 :=
      not_not.mp (fun h ↦ HH (Or.inl (Or.inr h)))
    have hl : IsLocalMax (conditional p ha hb e s n w) z := not_not.mp (fun h ↦ HH (Or.inr h))
    obtain ⟨j,hj,hposT,hstrict⟩ := hw
    have hj' : s.obs j w=1-(data p ha hb s n w).2.2 := by
      change t.obs j w=Threshold.sampleMin t n w at hj
      dsimp only [t] at hj
      rw [NSBetaConditionalTwoStatistics.reflect_obs] at hj
      change s.obs j w=1-Threshold.sampleMin t n w
      linarith
    have hh (i : Fin n) (hi : i≠j) : s.obs i w<s.obs j w := by
      have H := hstrict i hi
      change Threshold.sampleMin t n w<t.obs i w at H
      dsimp only [t] at H
      rw [NSBetaConditionalTwoStatistics.reflect_obs] at H
      change s.obs j w=1-Threshold.sampleMin t n w at hj'
      linarith
    have hleft (i : Fin n) : 0<s.obs i w := by
      have H := (hposT i).2
      dsimp only [t] at H
      rw [NSBetaConditionalTwoStatistics.reflect_obs] at H
      linarith
    have hshift' := (hshift z.1 (by
      rw [← Real.norm_eq_abs]
      exact (le_max_left _ _).trans hz)).2
    have hW : 0<1-(data p ha hb s n w).2.2+z.1/rate n := by
      linarith [hc.2,(abs_le.mp hshift').1]
    have H := physical_local_max ha hb e s w j z hj' (by linarith [hc.2]) hW hleft
      (fun i ↦ (hpos.2.2.2 i).1) (fun i hi ↦ hj' ▸ hh i hi) hl
    apply hbad
    refine ⟨hpos.1,hpos.2.1,j,hj',hh,fun i ↦ (hpos.2.2.2 i).1,?_⟩
    rw [hj']
    exact H
  · have hABCD : P (((A∪B)∪C)∪D)≤P A+P B+P C+P D := ((measure_union_le ((A∪B)∪C) D).trans
      (add_le_add ((measure_union_le (A∪B) C).trans (add_le_add (measure_union_le A B) le_rfl)) le_rfl))
    have ht := ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add hT hF) hS) hL
    have he : η/4+η/4+η/4+η/4=η := by
      rw [← two_mul,← add_one_mul,← add_one_mul]
      norm_num
      rw [mul_comm,ENNReal.div_mul_cancel (by norm_num) (by simp)]
    exact hABCD.trans_lt (he ▸ ht)

end Asymptotics.NSBetaConditionalOppositeCriticalFit
