module

public import Asymptotics.Families.GedMovingSelection
public import Asymptotics.Families.GedWinnerContact
public import Asymptotics.Families.Twopiece3SgedUniformTight

set_option linter.style.header false

/-! # Physical tightness on the marked uniform race

The event that a finite fit of large physical coordinates strictly
beats the true uniform is open in the data. It is permutation invariant,
so the iid bound transfers to the race, simultaneously for every trial.
The shortest covering interval beats the truth strictly once the extreme
ranks are available.

## Deviations

The truth here is uniform on the unit interval. Strict improvement over
truth suffices for this transfer. No uniqueness or measurability of the
finite optimizer is required.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
open scoped ENNReal
namespace Asymptotics.GedLocal
open BhattRace BhattExperiment BhattDepth GedMovingGain GedMovingSelection
open Twopiece3SgedUniformTight Threshold
open UnivariateML.TwoPiece2SGED (freeShapeLogLik)

variable {n : ℕ} {r : ℝ} {w : Path}

def far (r B : ℝ) (n : ℕ) : Set (Fin n → ℝ) :=
  {x | ∃ c W v : ℝ, 0 < W ∧ 1 ≤ v ∧ 0 < freeShapeLogLik x r v c W ∧
    B < ‖coordinates n 0 1 c W v r‖}

private theorem continuous_ll (hr : r ∈ Ioo (0 : ℝ) 1) {c W v : ℝ}
    (hW : 0 < W) (hv : 1 ≤ v) :
    Continuous fun x : Fin n → ℝ ↦ freeShapeLogLik x r v c W := by
  have hv' := zero_lt_one.trans_le hv
  simp only [Twopiece3SgedUniformChart.as_ged_eq _ hv' hr hW,
    UnivariateML.TwoPieceGED.kernelLogLik]
  apply Continuous.add _ continuous_const
  apply Continuous.sub continuous_const
  apply continuous_finsetSum
  intro i _
  apply (continuous_rpow_const hv'.le).comp
  unfold Twopiece3SgedUniformChart.distance
  fun_prop

theorem far_open (hr : r ∈ Ioo (0 : ℝ) 1) (B : ℝ) (n : ℕ) : IsOpen (far r B n) := by
  apply isOpen_iff_mem_nhds.mpr
  rintro x ⟨c,W,v,hW,hv,hl,hc⟩
  exact mem_of_superset ((continuous_ll (n := n) (c := c) hr hW hv).continuousAt
    (Ioi_mem_nhds hl)) fun _ h ↦ ⟨c,W,v,hW,hv,h,hc⟩

theorem far_perm (hr : r ∈ Ioo (0 : ℝ) 1) (B : ℝ) (σ : Equiv.Perm (Fin n))
    (x : Fin n → ℝ) : x ∘ σ ∈ far r B n ↔ x ∈ far r B n := by
  have he (c W v : ℝ) (hW : 0 < W) (hv : 1 ≤ v) :
      freeShapeLogLik (x ∘ σ) r v c W = freeShapeLogLik x r v c W := by
    simp only [Twopiece3SgedUniformChart.as_ged_eq _ (zero_lt_one.trans_le hv) hr hW,
      UnivariateML.TwoPieceGED.kernelLogLik]
    congr 2
    exact Equiv.sum_comp σ (fun i ↦ (|Twopiece3SgedUniformChart.distance r (x i-c)-0|/W)^v)
  constructor <;> rintro ⟨c,W,v,hW,hv,hl,hc⟩ <;>
    exact ⟨c,W,v,hW,hv,by simpa only [he c W v hW hv] using hl,hc⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {Λ : Type*} [MeasurableSpace Λ] {μ : Measure Λ} [IsProbabilityMeasure μ]
  {W : Ω → Path}

omit [IsProbabilityMeasure P] in
/-- Uniform simultaneous bound for every finite fit beating the true density. -/
theorem tight (s : IIDSample μ (uniformLaw 0 1)) (hW : MeasurePreserving W P law)
    (hr : r ∈ Ioo (0 : ℝ) 1) (η : ℝ≥0∞) (hη : 0 < η) :
    ∃ B > 0, ∀ᶠ n : ℕ in atTop, P {ω | obs (1/2) (1/2) n (W ω) ∈ far r B n} < η := by
  obtain ⟨B,hB,hb⟩ := competitive_coordinates_tight zero_lt_one s η hη
  let s' : IIDSample μ (uniformLaw (1/2-1/2) (1/2+1/2)) :=
    ⟨s.obs, s.independent, fun i ↦ by norm_num; exact s.law i⟩
  refine ⟨B,hB,?_⟩
  filter_upwards [hb, eventually_gt_atTop 0] with n hn hn0
  let f : (Fin n → ℝ) → Prop := fun x ↦ x ∈ far r B n
  have hf : Measurable f := measurable_to_prop (by
    simp only [preimage, f, mem_singleton_iff, eq_iff_iff, iff_true]
    exact (far_open hr B n).measurableSet)
  have hm := iid_law (by norm_num : (0:ℝ) < 1/2) s' hn0 hf
    (fun σ x ↦ propext (far_perm hr B σ x))
  have hme : AEMeasurable (fun ω ↦ f (fun i : Fin n ↦ s'.obs i.val ω)) μ :=
    hf.comp_aemeasurable (AEMeasurable.of_eval fun i ↦ (s'.law i.val).aemeasurable)
  have he := congrArg (fun M : Measure Prop ↦ M {True}) hm
  rw [Measure.map_apply_of_aemeasurable hme (measurableSet_singleton _),
    Measure.map_apply (hf.comp (obs_measurable _ _ _)) (measurableSet_singleton _)] at he
  have he' : μ {ω | (fun i : Fin n ↦ s.obs i.val ω) ∈ far r B n} =
      law (obs (1/2) (1/2) n ⁻¹' far r B n) := by
    simpa only [preimage, Function.comp_apply, f, s', mem_singleton_iff, eq_iff_iff,
      iff_true] using he
  have hmfar := (obs_measurable (1/2) (1/2) n) (far_open hr B n).measurableSet
  rw [← hW.measure_preimage hmfar.nullMeasurableSet] at he'
  refine lt_of_eq_of_lt he'.symm (lt_of_le_of_lt (measure_mono ?_) hn)
  rintro ω ⟨c,b,v,hb',hv,hl,hc⟩
  exact ⟨c,b,v,r,hb',hv,hr,by simpa only [sub_zero, log_one, mul_zero, add_zero] using hl.le,hc⟩


def anchored (held : Bool) (n : ℕ) (A : ℝ) : Set Path :=
  {w | (∀ b, 0 < start held w n b ∧ start held w n b ≤ A) ∧
    hard held w n < n ∧
    BhattCover.length held (1/2) (obs (1/2) (1/2) n w) = 1 - hard held w n / n}

theorem start_measurable (held : Bool) (n : ℕ) (b : Bool) :
    Measurable fun w ↦ start held w n b := by
  have hd : Measurable (fun z : (ℕ → ℝ) × ℕ ↦ depth n z.2 z.1) :=
    measurable_from_prod_countable_left fun i ↦ by
      simp only [depth, radius, clock]
      fun_prop
  apply hd.comp (f := fun w : Path ↦ (w.2, anchor held w.1 b))
  refine measurable_snd.prodMk ?_
  cases held
  · exact (BhattSigns.first_measurable b).comp measurable_fst
  · exact measurable_const

theorem anchored_measurable (held : Bool) (n : ℕ) (A : ℝ) :
    MeasurableSet (anchored held n A) := by
  have hh : Measurable (fun w ↦ hard held w n) :=
    (start_measurable held n true).add (start_measurable held n false)
  unfold anchored
  simp only [ofPred_and, ofPred_forall]
  refine MeasurableSet.inter (MeasurableSet.iInter fun b ↦ ?_) (MeasurableSet.inter
    (measurableSet_lt hh measurable_const)
    (measurableSet_eq_fun ((BhattCover.length_measurable held _ n).comp (obs_measurable _ _ n))
      (measurable_const.sub (hh.div_const _))))
  exact (measurableSet_lt measurable_const (start_measurable held n b)).inter
    (measurableSet_le (start_measurable held n b) measurable_const)

theorem anchored_eventually (held : Bool) (hw : Good w) :
    ∀ᶠ m : ℕ in atTop, ∀ n ≥ m, w ∈ anchored held n m := by
  let C := max (base held w true) (base held w false) + 1
  have hc (b : Bool) : base held w b < C := by
    cases b
    · exact lt_add_of_le_of_pos (le_max_right _ _) one_pos
    · exact lt_add_of_le_of_pos (le_max_left _ _) one_pos
  have hs : ∀ᶠ n : ℕ in atTop, ∀ b, 0 < start held w n b ∧ start held w n b < C := by
    refine eventually_all.mpr fun b ↦ ?_
    exact (start_limit hw held b).eventually
      (Ioo_mem_nhds (arrival_pos hw.2 _) (hc b))
  obtain ⟨N,hN⟩ := eventually_atTop.mp (hs.and
    (BhattCover.length_eq (1/2) (by norm_num : (0:ℝ) < 1/2) held hw))
  filter_upwards [eventually_ge_atTop N, tendsto_natCast_atTop_atTop.eventually
    (eventually_gt_atTop (2 * C)), tendsto_natCast_atTop_atTop.eventually
    (eventually_ge_atTop C)] with m hm hC hmC
  intro n hn
  obtain ⟨hstart,hl⟩ := hN n (hm.trans hn)
  refine ⟨fun b ↦ ⟨(hstart b).1, (hstart b).2.le.trans hmC⟩, ?_, ?_⟩
  · unfold hard
    have hmn : (m : ℝ) ≤ n := by exact_mod_cast hn
    linarith only [hC, hmn, (hstart true).2, (hstart false).2]
  · rw [hl, BhattChart.physical_width]
    simp only [total, Prod.fst_zero, Prod.snd_zero, add_zero]
    ring

theorem anchored_tight (hW : MeasurePreserving W P law) (held : Bool)
    (η : ℝ≥0∞) (hη : 0 < η) :
    ∃ A ≥ 0, ∀ᶠ n in atTop, P {ω | W ω ∉ anchored held n A} < η := by
  let G (m : ℕ) := {ω | ∀ n ≥ m, W ω ∈ anchored held n m}
  have hm (m : ℕ) : MeasurableSet (G m) := by
    simp only [G, ofPred_forall]
    exact MeasurableSet.iInter fun n ↦ MeasurableSet.iInter fun _ ↦
      (anchored_measurable held n m).preimage hW.measurable
  have he : ∀ᵐ ω ∂P, ∀ᶠ m in atTop, ω ∈ G m :=
    (hW.quasiMeasurePreserving.ae BhattExperiment.good_ae).mono fun _ hw ↦
      anchored_eventually held hw
  obtain ⟨m,hm'⟩ := ((tendsto_measure_compl_of_ae_eventually hm he).eventually
    (gt_mem_nhds hη)).exists
  refine ⟨m, Nat.cast_nonneg m, ?_⟩
  filter_upwards [eventually_ge_atTop m] with n hn
  refine lt_of_le_of_lt (measure_mono ?_) hm'
  intro ω h hg
  exact h (hg n hn)

end Asymptotics.GedLocal
