module

public import Asymptotics.Families.FKMLDoubleLocal
import Asymptotics.Families.FKMLStrongSelection
import Asymptotics.Families.FKMLRegularGlobal
import Asymptotics.Families.FKMLJointGainLaw
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Reduction of double-critical localization to the endpoints

## Deviations
Issue #142. Global maximization from sample size three gives consistency.
Only the critical endpoint rate is assumed.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Face
open Asymptotics.FKMLGlobal Asymptotics.FKMLCritical
namespace Asymptotics.FKMLDouble

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) (f : Free) (Q : ℕ → Ω → Chart)

def GlobalFit : Prop :=
  ∀ᵐ w ∂P, ∀ n ≥ 3, Q n w ∈ heldSet f ∧ IsMaxOn (total s n w) (heldSet f) (Q n w)

omit [IsProbabilityMeasure P] in
private theorem observed_eq :
    ∀ᵐ w ∂P, ∀ n, extendedTotal (FKMLRegular.observed s (true_mem true true).1) logE n w =
      total s n w := by
  have hp : ∀ᵐ w ∂P, ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1 := by
    apply ae_all_iff.mpr
    intro j
    exact ((s.law j).ae_iff (measurableSet_Ioo.mem : Measurable
      (fun x : ℝ ↦ x ∈ Ioo (0:ℝ) 1))).mpr (ae_restrict_mem measurableSet_Ioo)
  filter_upwards [hp] with w hobs n
  funext q
  unfold total extendedTotal
  refine Finset.sum_congr rfl fun j _ ↦ ?_
  change logE (physical (trueParam c c) (s.obs j w)) q =
    logE (gap c c (inside (s.obs j w))) q
  rw [true_gap half_mem.1,inside,ite_eq_left (hobs j)]

theorem exists_fit :
    ∃ m : EstimatorSequence Ω Chart, GlobalFit s f m.estimate ∧
      ∀ᵐ w ∂P, Tendsto (fun n ↦ m.estimate n w) atTop (𝓝 (trueParam c c)) := by
  let S : Set Chart := {q | (f.loc = false → q.1.1 = 1) ∧ (f.scale = false → q.1.2 = c) ∧
    (f.fast = false → q.2.1 = c) ∧ (f.slow = false → q.2.2 = c)}
  have hc : IsClosed S := by
    unfold S
    simp only [Set.ofPred_and]
    repeat' apply IsClosed.inter
    case h₁ => cases f.loc <;> simp; apply isClosed_eq <;> fun_prop
    · cases f.scale <;> simp; apply isClosed_eq <;> fun_prop
    · cases f.fast <;> simp; apply isClosed_eq <;> fun_prop
    · cases f.slow <;> simp; apply isClosed_eq <;> fun_prop
  have ht : trueParam c c ∈ S := ⟨fun _ ↦ rfl,fun _ ↦ rfl,fun _ ↦ rfl,fun _ ↦ rfl⟩
  have hd := (true_mem true true).1
  obtain ⟨m,h⟩ := Strong.selection hd (FKMLRegular.observed s hd) hc ht
  refine ⟨m,?_,h.mono fun _ hw ↦ hw.2⟩
  filter_upwards [h,observed_eq s] with w hw he n hn
  have hm := hw.1 n hn
  rw [he n] at hm
  exact hm

theorem fit_consistent (hm : ∀ n, AEMeasurable (Q n) P) (hf : GlobalFit s f Q) :
    Consistent P Q (trueParam c c) := by
  have hq : trueParam c c ∈ heldSet f :=
    ⟨(true_mem true true).1,fun _ ↦ rfl,fun _ ↦ rfl,fun _ ↦ rfl,fun _ ↦ rfl⟩
  let X := FKMLRegular.observed s hq.1
  apply tendstoInMeasure_of_tendsto_ae (fun n ↦ (hm n).aestronglyMeasurable)
  filter_upwards [Strong.consistent hq.1 X,hf,observed_eq s] with w hw hfit he
  apply hw _ (fun _ ↦ 0) tendsto_const_nhds
  filter_upwards [eventually_ge_atTop 3] with n hn
  unfold X
  rw [he,mul_zero,EReal.coe_zero,add_zero]
  exact ⟨(hfit n hn).1.1,(hfit n hn).2 hq⟩

private theorem regular_near :
    ∀ᶠ q in 𝓝 (trueParam c c), 0 < q.2.1 ∧ 0 < q.2.2 ∧
      Regular (encode q) ∧ ∀ j, width (encode q) j ≤ 2 := by
  have hc : ContinuousAt encode (trueParam c c) := by
    unfold encode adjusted vec toChart
    fun_prop (disch := norm_num [trueParam])
  have hs := (show Continuous scale by unfold scale; fun_prop).continuousAt.comp hc
  have hw (j) := (show Continuous (fun z ↦ width z j) by
    unfold width scale; fun_prop).continuousAt.comp hc
  have ha : ∀ᶠ q in 𝓝 (trueParam c c), ∀ j,
      scale (encode q) < width (encode q) j ∧ width (encode q) j < 2 := by
    apply eventually_all.mpr
    intro j
    apply Eventually.and
    · exact hs.eventually_lt (hw j) (by
        fin_cases j <;> norm_num [Function.comp,scale,width,encode,vec,adjusted,trueParam,toChart])
    exact (hw j).eventually (gt_mem_nhds (by
      fin_cases j <;> norm_num [Function.comp,scale,width,encode,vec,adjusted,trueParam,toChart]))
  have hb : ∀ᶠ q in 𝓝 (trueParam c c), 0 < scale (encode q) :=
    hs.eventually (lt_mem_nhds (by norm_num [Function.comp,scale,encode,vec,adjusted,trueParam,toChart]))
  have hd : ∀ᶠ q in 𝓝 (trueParam c c), q.2 ∈ Ioo (0:ℝ) 1 ×ˢ Ioo (0:ℝ) 1 :=
    continuous_snd.continuousAt.eventually
      ((isOpen_Ioo.prod isOpen_Ioo).mem_nhds ⟨half_mem,half_mem⟩)
  filter_upwards [ha,hb,hd] with q h hp hd'
  exact ⟨hd'.1.1,hd'.2.1,⟨hp,fun j ↦ (h j).1⟩,fun j ↦ (h j).2.le⟩

private theorem near_fit (hm : ∀ n, AEMeasurable (Q n) P) (hf : GlobalFit s f Q)
    {d : ℝ} (hd : 0 < d) :
    ∀ᶠ i in highProbability P, let q := Q i.1 i.2
      q ∈ heldSet f ∧ IsMaxOn (total s i.1 i.2) (heldSet f) q ∧
      0 < q.2.1 ∧ 0 < q.2.2 ∧ Regular (encode q) ∧
      (∀ j, width (encode q) j ≤ 2) ∧ dist (toChart c c q) (truth c c) < d := by
  have hc := highProbability_tendsto (fit_consistent s f Q hm hf)
  have ht := (continuousAt_toChart half_mem.1 half_mem.1).tendsto.comp hc
  rw [toChart_true half_mem.1 half_mem.1] at ht
  have ha : ∀ᶠ i in highProbability P, Q i.1 i.2 ∈ heldSet f ∧
      IsMaxOn (total s i.1 i.2) (heldSet f) (Q i.1 i.2) := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [hf] with w hw using hw n hn
  filter_upwards [ha,hc.eventually regular_near,Metric.tendsto_nhds.mp ht d hd]
    with i h hq hd'
  exact ⟨h.1,h.2,hq.1,hq.2.1,hq.2.2.1,hq.2.2.2,hd'⟩

theorem split_tight (hm : ∀ n, AEMeasurable (Q n) P) (hf : GlobalFit s f Q)
    (ht : BoundedInProbability P (fun n w ↦ scaled n (Q n w))) :
    BoundedInProbability P (fun n w ↦ coords f n (Q n w)) := by
  intro η hη
  have h₂ := ENNReal.half_pos hη.ne'
  have h₄ := ENNReal.half_pos h₂.ne'
  obtain ⟨A,hA,he⟩ := ht _ h₂
  obtain ⟨C,hC,hz⟩ := boundedInProbability_of_limit (joint_score s) _ h₄
  let R := A+C+1
  have hR : 0 < R := by unfold R; positivity
  obtain ⟨d,hd,B,hB,hr⟩ := local_radius s f hR
  have h : ∀ᶠ i in highProbability P, ‖scaled i.1 (Q i.1 i.2)‖ ≤ A →
      ‖scores s i.1 i.2‖ ≤ C → ‖coords f i.1 (Q i.1 i.2)‖ ≤ B := by
    filter_upwards [hr,near_fit s f Q hm hf hd,highProbability_atTop P (eventually_gt_atTop 1)]
      with i hrad hq hn he' hz'
    obtain ⟨hq,hmax,hl,hu,ha,hw,hclose⟩ := hq
    have htrial := trial_coords f hn hq.1.1 hl hu
    apply hrad (hz'.trans (by unfold R; linarith)) _ (coords_mem f _ hq hl hu)
      (he'.trans (by unfold R; linarith))
    · rwa [assemble_coords f _ hn]
    · rwa [assemble_coords f _ hn]
    · rwa [fitted,htrial]
    · rwa [htrial]
  refine ⟨B,hR.le.trans hB,?_⟩
  filter_upwards [he,hz,(highProbability_iff.mp h).eventually (Iio_mem_nhds h₄)] with n hn hz' hw
  have hu := lt_of_le_of_lt (measure_union_le _ _)
    ((ENNReal.add_lt_add hz' hw).trans_le (ENNReal.add_halves _).le)
  refine lt_of_le_of_lt (le_trans (measure_mono ?_) (measure_union_le _ _))
    ((ENNReal.add_lt_add hn hu).trans_le (ENNReal.add_halves _).le)
  intro w hw'
  by_cases ha : A < ‖scaled n (Q n w)‖
  · exact Or.inl ha
  right
  by_cases hc : C < ‖scores s n w‖
  · exact Or.inl hc
  exact Or.inr fun hi ↦ not_lt_of_ge (hi (not_lt.mp ha) (not_lt.mp hc)) hw'

omit [IsProbabilityMeasure P] in
theorem statistic_measurable (hm : ∀ n, AEMeasurable (Q n) P) (n : ℕ) :
    AEMeasurable (statistic s Q n) P := by
  have he := (measurable_scaled n).comp_aemeasurable (hm n)
  have hx : Continuous (shapeShift c c n) := by unfold shapeShift vec; fun_prop
  have hsum (g : Ω → Chart) (hg : AEMeasurable g P) :
      AEMeasurable (fun w ↦ ∑ j ∈ Finset.range n, log (densityAt c c (s.obs j w) (g w))) P := by
    apply Finset.aemeasurable_fun_sum
    intro j _
    exact ((density_joint c c).comp_aemeasurable ((s.law j).aemeasurable.prodMk hg)).log
  have hq := (measurable_toChart c c).comp_aemeasurable (hm n)
  have hp : Continuous (fun q ↦ shapePath c c q 0) := by unfold shapePath; fun_prop
  exact (he.prodMk (hx.measurable.comp_aemeasurable (hm n))).prodMk
    ((measurable_gain s _ he n).add ((hsum _ hq).sub (hsum _ (hp.measurable.comp_aemeasurable hq))))

theorem limit_of_endpoint_tight (hm : ∀ n, AEMeasurable (Q n) P) (hf : GlobalFit s f Q)
    (ht : BoundedInProbability P (fun n w ↦ scaled n (Q n w))) :
    TendstoInDistribution (statistic s Q) atTop (report f) (fun _ ↦ P) law := by
  apply moving_limit s f Q (split_tight s f Q hm hf ht) (statistic_measurable s Q hm)
  filter_upwards [near_fit s f Q hm hf one_pos] with i h
  exact ⟨h.1,h.2.2.1,h.2.2.2.1,h.2.1⟩

end Asymptotics.FKMLDouble
