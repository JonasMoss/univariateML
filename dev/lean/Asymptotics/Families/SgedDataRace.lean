module

public import Asymptotics.Families.SgedCoupling
public import Asymptotics.Families.SgedDataMeasurable
public import Asymptotics.Basic.Empirical

set_option linter.style.header false

/-! # From the observed SGED fit to the radial race

Once both signs have occurred, coverage of the first mark on a hard
side is exactly coverage of the entire sample on that side. The
numerical reports agree for every trial, even before both signs occur.

## Deviations

The winning event is transported for sufficiently large positive sample
sizes in probability. No assumption on how to resolve ties is made.
-/

@[expose] public section
open Set Filter Topology MeasureTheory
namespace Asymptotics.SgedData
open BhattRace BhattExperiment SgedFree
open BhattCoupling (Z R)
open GedTransfer (data)
open Threshold (uniformLaw)

variable {n : ℕ} {w : Path} {x : Trial}

theorem depth_eq (w : Path) (b : Bool) (i : Fin n) :
    depth b n (row w n i) = GedMoving.mark w b n i.val := by
  unfold depth row obs GedMoving.mark BhattDepth.depth
  cases b <;> cases w.1 i.val <;> simp <;> ring

theorem ll_eq (w : Path) (n : ℕ) (x : Trial) : ll (row w n) x = score w n x := by
  have h (b : Bool) (r W d t : ℝ) : charge (row w n) b r W d t = cost w b n r W d t := by
    simp only [charge,cost,GedMovingGain.sample_eq,depth_eq]
  rw [ll,score,h,h]

theorem summary_eq (w : Path) (n : ℕ) (x : Trial) :
    summary (row w n) x = report w n x := by rw [summary,report,ll_eq]

theorem covered_iff (hw : Good w) {b : Bool} (hb : BhattSigns.first w.1 b < n) (r d t : ℝ) :
    covered (row w n) b r d t ↔ covers w b n r d t := by
  constructor
  · intro h he
    have hf := h he ⟨_,hb⟩
    rw [depth_eq] at hf
    exact (GedMoving.first_mark hw n b) ▸ hf
  · intro h he i
    rw [depth_eq]
    exact (h he).trans (add_le_add_left (GedMoving.first_le_mark hw b hb i.isLt) _)

theorem feasible_iff (hw : Good w) (hf : ∀ b, BhattSigns.first w.1 b < n) :
    feasible (row w n) x ↔ x ∈ domain w n := by
  rw [feasible, covered_iff hw (hf true), covered_iff hw (hf false)]
  simp only [domain,box,mem_ofPred_eq,and_assoc]

theorem win_iff (hw : Good w) (hf : ∀ b, BhattSigns.first w.1 b < n) :
    win (row w n) x ↔ x ∈ domain w n ∧ IsMaxOn (score w n) (domain w n) x := by
  rw [win, feasible_iff hw hf]
  refine and_congr_right fun hx ↦ ?_
  have he (q : Trial) (hq : q ∈ domain w n) :
      value (row w n) q = (score w n q : EReal) := by
    rw [value,ite_eq_left ((feasible_iff hw hf).mpr hq),ll_eq]
  constructor
  · intro h
    refine isMaxOn_iff.mpr fun q hq ↦ ?_
    have hh := isMaxOn_iff.mp h q ((feasible_iff hw hf).mpr hq).1
    rw [he q hq,he x hx] at hh
    exact EReal.coe_le_coe_iff.mp hh
  · intro h
    refine isMaxOn_iff.mpr fun q _ ↦ ?_
    rw [he x hx]
    by_cases hq : feasible (row w n) q
    · have hy := (feasible_iff hw hf).mp hq
      rw [he q hy]
      exact EReal.coe_le_coe_iff.mpr (h hy)
    rw [value,ite_eq_right hq]
    exact bot_le

private theorem both :
    Tendsto (fun n ↦ R {z | ¬ (∀ b, BhattSigns.first z.1.1 b < n)}) atTop (𝓝 0) := by
  let G (n : ℕ) := {z : Z | ∀ b, BhattSigns.first z.1.1 b < n}
  have hm (n : ℕ) : MeasurableSet (G n) := by
    unfold G
    rw [ofPred_forall]
    exact MeasurableSet.iInter fun b ↦ measurableSet_lt
      ((BhattSigns.first_measurable b).comp measurable_fst.fst) measurable_const
  apply tendsto_measure_compl_of_ae_eventually hm
  apply ae_of_all
  intro z
  filter_upwards [eventually_gt_atTop (BhattSigns.first z.1.1 true),
    eventually_gt_atTop (BhattSigns.first z.1.1 false)] with n hn ht
  rintro (_ | _) <;> assumption

theorem race_success {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {s : IIDSample P (uniformLaw 0 1)} {e : EstimatorSequence Ω Trial} {W : ℕ → Z → Trial}
    (hW : Coupled s e W)
    (hm : ∀ n, 0 < n → MeasurableSet {z : (Fin n → ℝ) × Trial | win z.1 z.2})
    (hf : Tendsto (fun n ↦ P {ω | ¬ win (data s n ω) (e.estimate n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ R {z | ¬ (W n z ∈ domain z.1 n ∧
      IsMaxOn (score z.1 n) (domain z.1 n) (W n z))}) atTop (𝓝 0) := by
  have hfit : Tendsto (fun n ↦ R {z | ¬ win (row z.1 n) (W n z)}) atTop (𝓝 0) := by
    apply hf.congr'
    filter_upwards [eventually_gt_atTop 0] with n hn
    exact (hW.measure_eq (A := fun y q ↦ ¬ win y q) (hm n hn).compl
      (fun σ y q ↦ not_congr (win_perm σ y q))).symm
  have h := hfit.add both
  rw [zero_add] at h
  have hfst : MeasurePreserving Prod.fst R law := measurePreserving_fst
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h
    (fun _ ↦ bot_le) (fun n ↦ le_trans (measure_mono_ae ?_) (measure_union_le _ _))
  filter_upwards [hfst.quasiMeasurePreserving.ae good_ae] with z hz hnot
  by_contra hbad
  have hh := not_not.mp (fun hu ↦ hbad (Or.inr hu))
  exact hnot ((win_iff hz hh).mp (not_not.mp fun hu ↦ hbad (Or.inl hu)))

end Asymptotics.SgedData
