module

public import Asymptotics.Families.SgedMeanRule
public import Asymptotics.Families.SgedAffineReport
public import Asymptotics.Families.SgedCoupling
import all Asymptotics.Families.SgedDataRace

set_option linter.style.header false

/-! # Transport of SGED maximizers with fixed mean and free skew

Standardizing a sample transports the mean constraint to the midpoint
of the unit interval. Once both sides occur in the race, the constrained
optimization problems agree exactly, including every tie.

## Deviations

The sample size and affine scale are positive for standardization.
The race result transfers a vanishing probability of optimization
failure and permits choices that depend on the order of observations.
-/

@[expose] public section
open Set Filter Topology MeasureTheory
namespace Asymptotics.SgedMean
open SgedFree (Trial row Coupled)
open SgedData (feasible covered depth ll value)
open SgedAffine (fit unit restore unit_restore)
open GedAffine (standard)
open BhattRace BhattExperiment
open BhattCoupling (Z R)
open GedTransfer (data)
open Threshold (uniformLaw)

variable {n : ℕ} {y : Fin n → ℝ} {x : Trial} {m L B : ℝ} {w : Path}

theorem win_raw : win m y x ↔ feasible y x ∧ mean n x = m ∧
    ∀ z, feasible y z → mean n z = m → ll y z ≤ ll y x := by
  classical
  unfold win
  refine and_congr_right fun hx ↦ and_congr_right fun _ ↦ ?_
  constructor
  · intro h z hz hm
    have he := isMaxOn_iff.mp h z ⟨hz.1,hm⟩
    simpa only [value, ite_eq_left hx, ite_eq_left hz, EReal.coe_le_coe_iff] using he
  · intro h
    refine isMaxOn_iff.mpr fun z hz ↦ ?_
    rw [value, value, ite_eq_left hx]
    split
    · next hf => exact EReal.coe_le_coe_iff.mpr (h z hf hz.2)
    · exact bot_le

theorem affine_iff (hB : 0 < B) (hn : 0 < n) :
    win (1/2) (standard L B ∘ y) (unit L B n x) ↔ win (L+B/2) y x := by
  have hmean (z : Trial) : mean n (unit L B n z) = 1/2 ↔ mean n z = L+B/2 := by
    change (fit n (unit L B n z)).1.1 = 1/2 ↔ (fit n z).1.1 = L+B/2
    rw [SgedAffine.fit_eq L hB hn]
    change ((fit n z).1.1 - L) / B = 1/2 ↔ _
    rw [div_eq_iff hB.ne']
    constructor <;> intro h <;> linarith
  rw [win_raw, win_raw, SgedAffine.feasible_iff hB hn, hmean]
  refine and_congr_right fun hx ↦ and_congr_right fun _ ↦ ?_
  constructor
  · intro h z hz hm
    have he := h _ ((SgedAffine.feasible_iff (L := L) hB hn).mpr hz) ((hmean z).mpr hm)
    rwa [SgedAffine.ll_eq hB hn hz.1, SgedAffine.ll_eq hB hn hx.1, add_le_add_iff_right] at he
  · intro h z hz hm
    obtain ⟨z,rfl⟩ := (show Function.Surjective (unit L B n) from
      fun z ↦ ⟨restore L B n z, unit_restore L hB n z⟩) z
    have hf := (SgedAffine.feasible_iff hB hn).mp hz
    rw [SgedAffine.ll_eq hB hn hf.1, SgedAffine.ll_eq hB hn hx.1, add_le_add_iff_right]
    exact h z hf ((hmean z).mp hm)

theorem win_perm (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) (x : Trial) :
    win m (y ∘ σ) x ↔ win m y x := by
  have hf (q : Trial) : feasible (y ∘ σ) q ↔ feasible y q := by
    have h (b : Bool) (r d t : ℝ) : covered (y ∘ σ) b r d t ↔ covered y b r d t := by
      exact imp_congr_right fun _ ↦ (σ.surjective.forall
        (p := fun i ↦ 0 ≤ depth b n (y i) + d)).symm
    rw [feasible,feasible,h,h]
  simp only [win_raw,hf,SgedData.ll_perm]

theorem win_iff (hw : Good w) (hf : ∀ b, BhattSigns.first w.1 b < n) :
    win (1/2) (row w n) x ↔ fits w n x := by
  simp only [win_raw,SgedData.feasible_iff hw hf,SgedData.ll_eq,fits,domain,
    isMaxOn_iff,mem_ofPred_eq,and_imp,and_assoc]

theorem race_success {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {s : IIDSample P (uniformLaw 0 1)} {e : EstimatorSequence Ω Trial} {W : ℕ → Z → Trial}
    (hW : Coupled s e W)
    (hf : Tendsto (fun n ↦ P {ω | ¬ win (1/2) (data s n ω) (e.estimate n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ R {z | ¬ fits z.1 n (W n z)}) atTop (𝓝 0) := by
  have hfit : Tendsto (fun n ↦ R {z | ¬ win (1/2) (row z.1 n) (W n z)}) atTop (𝓝 0) := by
    apply hf.congr'
    filter_upwards [eventually_gt_atTop 0] with n hn
    exact (hW.measure_eq (A := fun y q ↦ ¬ win (1/2) y q) (win_meas (1/2) n hn).compl
      (fun σ y q ↦ not_congr (win_perm σ y q))).symm
  have h := hfit.add SgedData.both
  rw [zero_add] at h
  have hfst : MeasurePreserving Prod.fst R law := measurePreserving_fst
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h
    (fun _ ↦ bot_le) (fun n ↦ le_trans (measure_mono_ae ?_) (measure_union_le _ _))
  filter_upwards [hfst.quasiMeasurePreserving.ae good_ae] with z hz hnot
  by_contra hbad
  have hh := not_not.mp (fun hu ↦ hbad (Or.inr hu))
  exact hnot ((win_iff hz hh).mp (not_not.mp fun hu ↦ hbad (Or.inl hu)))

end Asymptotics.SgedMean
