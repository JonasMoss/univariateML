module

public import Asymptotics.Families.GedTransferReport
public import Asymptotics.Families.GedLocal
public import Asymptotics.Families.GedPhysicalRule
public import Asymptotics.Basic.MovingCoupling
import TauCeti.Analysis.SpecialFunctions.Gamma.Basic

set_option linter.style.header false

/-! # Measurable reports on the marked GED race

Use the exact correspondence between physical and chart scores for
arbitrary positive temperatures, even off the maximizing event. The
ordinary finite-sample estimates then have a measurable chart report.

## Deviations

The coupling argument needs only asymptotically successful global
optimization. Fits at the finitely many zero-length rows do not affect
the limiting law.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GedTransfer
open BhattRace BhattExperiment GedMovingGain Twopiece3SgedUniformChart
open GedPhysical (Param win)
open GedLocal (start_measurable)
open GedMovingSelection (finite summary outcome)
open BhattCoupling (Z R)
open Threshold (uniformLaw)

private theorem score_eq (r : ℝ) (held : Bool) (w : Path) {n : ℕ} (hn : 0 < n) (p : Point) :
    GedMovingSelection.score r held w n p =
      if 0 < p.2 then GedPhysical.score r (row w n) (physical held w n p) - hardValue held w n
      else 0 := by
  rw [GedMovingSelection.score]
  split
  · next ht =>
    have ht' : 0 < (physical held w n p).2 := div_pos ht (Nat.cast_pos.mpr hn)
    rw [GedPhysical.score, ite_eq_left ht', gain, join_eq r held w hn ht.le,
      breadth_eq r held w hn, show 1 / (physical held w n p).2 = n / p.2 by simp [physical], row]
  · rfl

private theorem span_meas (held : Bool) (n : ℕ) :
    Measurable fun z : Path × Point ↦ span held z.1 n z.2 := by
  have h := ((start_measurable held n true).add (start_measurable held n false)).comp
    (measurable_fst : Measurable (Prod.fst : Path × Point → Path))
  exact measurable_const.sub ((h.add (measurable_snd.fst.fst.add
    measurable_snd.fst.snd)).div_const _)

private theorem physical_meas (held : Bool) (n : ℕ) :
    Measurable fun z : Path × Point ↦ physical held z.1 n z.2 := by
  have hl := ((start_measurable held n true).comp
    (measurable_fst : Measurable (Prod.fst : Path × Point → Path))).add measurable_snd.fst.fst
  have hr := ((start_measurable held n false).comp
    (measurable_fst : Measurable (Prod.fst : Path × Point → Path))).add measurable_snd.fst.snd
  exact (Measurable.prodMk (measurable_const.add ((hl.sub hr).div_const _))
    (span_meas held n)).prodMk (measurable_snd.snd.div_const _)

private theorem hard_meas (held : Bool) (n : ℕ) : Measurable fun w ↦ hardValue held w n := by
  have h := (start_measurable held n true).add (start_measurable held n false)
  exact measurable_const.mul ((measurable_const.sub (h.div_const _)).log)

private theorem summary_pos (r : ℝ) (held : Bool) {n : ℕ} (hn : 0 < n) :
    Measurable (fun z : Path × Point ↦ summary r held z.1 n z.2) := by
  have ht : Measurable (fun z : Path × Point ↦ z.2.2 / n) := measurable_snd.snd.div_const _
  have hhalf : Measurable halfExt := by
    unfold halfExt
    exact (measurable_Gamma.comp (by fun_prop)).div
      (measurable_const.mul (measurable_Gamma.comp (by fun_prop)))
  have hsecond : Measurable secondExt := by
    unfold secondExt
    exact (measurable_Gamma.comp (by fun_prop)).div
      (measurable_const.mul (measurable_Gamma.comp (by fun_prop)))
  have hvar : Measurable fun t ↦ varianceExt t r := by unfold varianceExt; fun_prop
  have hc : Measurable (fun z : Path × Point ↦ center r held z.1 n z.2) := by
    simp only [center_eq r held _ hn]
    have hL := ((start_measurable held n true).comp
      (measurable_fst : Measurable (Prod.fst : Path × Point → Path))).add measurable_snd.fst.fst
    exact (hL.div_const _).add (measurable_const.mul (span_meas held n))
  have hw : Measurable (fun z : Path × Point ↦ width r held z.1 n z.2) := by
    simp only [width_eq r held _ hn]
    exact (span_meas held n).mul (measurable_const.mul (hhalf.comp ht)).inv
  have hs := (GedPhysical.score_measurable r n).comp
    (((obs_measurable (1/2) (1/2) n).comp measurable_fst).prodMk (physical_meas held n))
  simp only [summary, score_eq r held _ hn, GedMovingSelection.report, GedMovingSelection.mean,
    GedMovingSelection.sd]
  exact (measurable_snd.prodMk (Measurable.ite
    (measurableSet_lt measurable_const measurable_snd.snd)
    (hs.sub ((hard_meas held n).comp measurable_fst)) measurable_const)).prodMk
    ((Measurable.ite (measurableSet_eq_fun measurable_snd measurable_const)
      measurable_const measurable_const).prodMk
    ((measurable_const.mul ((hc.add (((hhalf.comp ht).mul measurable_const).mul hw)).sub
      measurable_const)).prodMk
    (measurable_const.mul ((hw.mul (hvar.comp ht).sqrt).sub measurable_const))))

theorem summary_measurable (r : ℝ) (held : Bool) (n : ℕ) :
    Measurable (fun z : Path × Param ↦ summary r held z.1 n (chart held z.1 n z.2)) := by
  rcases n.eq_zero_or_pos with rfl | hn
  · have h : ∀ z : Path × Param, chart held z.1 0 z.2 = 0 := by
      intro z
      simp [chart, start, BhattDepth.depth]
    simp only [h, summary, GedMovingSelection.score, GedMovingSelection.report, Nat.cast_zero,
      zero_mul, Prod.snd_zero, lt_self_iff_false, ↓reduceIte]
    exact measurable_const
  exact (summary_pos r held hn).comp (measurable_fst.prodMk (chart_measurable held n))

variable {r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {s : IIDSample P (uniformLaw 0 1)} {e : EstimatorSequence Ω Param} {W : ℕ → Z → Param}

theorem Coupled.win_prob (hW : Coupled s e W) (held : Bool) (hr : r ∈ Ioo (0 : ℝ) 1)
    (hf : Tendsto (fun n ↦ P {ω | ¬ win r held (data s n ω) (e.estimate n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ R {z | ¬ win r held (row z.1 n) (W n z)}) atTop (𝓝 0) := by
  refine hf.congr fun n ↦ ?_
  exact (hW.measure_eq (n := n) (A := fun x q ↦ ¬win r held x q)
    (GedPhysical.win_measurable held hr n).compl
    (fun σ x q ↦ not_congr (GedPhysical.win_perm r held σ x q))).symm

noncomputable def trial (held : Bool) (W : ℕ → Z → Param) (n : ℕ) (z : Z) :=
  chart held z.1 n (W n z)

private theorem anchors (held : Bool) :
    Tendsto (fun n ↦ R {z | ¬ (∀ b, anchor held z.1.1 b < n)}) atTop (𝓝 0) := by
  let G (n : ℕ) := {z : Z | ∀ b, anchor held z.1.1 b < n}
  have hm (n : ℕ) : MeasurableSet (G n) := by
    unfold G
    rw [ofPred_forall]
    exact MeasurableSet.iInter fun b ↦ measurableSet_lt
      ((anchor_measurable held b).comp measurable_fst) measurable_const
  apply tendsto_measure_compl_of_ae_eventually hm
  apply ae_of_all
  intro z
  filter_upwards [eventually_gt_atTop (anchor held z.1.1 true),
    eventually_gt_atTop (anchor held z.1.1 false)] with n hn ht
  rintro (_ | _) <;> assumption

theorem transfer_fit (held : Bool)
    (hf : Tendsto (fun n ↦ R {z | ¬ win r held (row z.1 n) (W n z)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ R {z | ¬ (trial held W n z ∈ insert 0 (finite r held z.1 n) ∧
      IsMaxOn (GedMovingSelection.score r held z.1 n) (insert 0 (finite r held z.1 n))
        (trial held W n z))}) atTop (𝓝 0) := by
  have h := hf.add (anchors held)
  rw [zero_add] at h
  have hfst : MeasurePreserving Prod.fst R law := measurePreserving_fst
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h
    (fun _ ↦ bot_le) (fun n ↦ le_trans (measure_mono_ae ?_) (measure_union_le _ _))
  filter_upwards [hfst.quasiMeasurePreserving.ae good_ae] with z hz hnot
  by_contra hbad
  have hf' := not_not.mp (fun hu ↦ hbad (Or.inl hu))
  have hh := not_not.mp (fun hu ↦ hbad (Or.inr hu))
  obtain ⟨hm,ho,_⟩ := recover hz hh hf'
  exact hnot ⟨hm,ho⟩

theorem coupled_summary [IsProbabilityMeasure P] (held : Bool) (hr : r ∈ Ioo (0 : ℝ) 1)
    (hW : Coupled s e W)
    (hf : Tendsto (fun n ↦ R {z | ¬ win r held (row z.1 n) (W n z)}) atTop (𝓝 0)) :
    TendstoInMeasure R (fun n z ↦ summary r held z.1 n (trial held W n z)) atTop
      (fun z ↦ outcome r held z.1 (GedWinner.winner (fraction r) held (fraction_pos hr) z.1)) := by
  have hfst : MeasurePreserving Prod.fst R law := measurePreserving_fst
  exact GedMovingSelection.in_measure held hr hfst (trial held W)
    (fun n ↦ (summary_measurable r held n).comp (measurable_fst.prodMk (hW.meas n)))
    (GedLocal.containment s hfst held hr (trial held W) (transfer_fit held hf))

end Asymptotics.GedTransfer
