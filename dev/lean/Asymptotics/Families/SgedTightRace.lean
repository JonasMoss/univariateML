module

public import Asymptotics.Families.GedLocalRace
public import Asymptotics.Families.SgedFreeChart

set_option linter.style.header false

/-! # Simultaneous endpoint bounds over all SGED skew fractions

Union over all interior fractions before transferring the probability
bound from iid data to the marked race. The union is open in the data
even though the set of fractions is uncountable. A fit on the uniform
face is controlled directly by the first marks.

## Deviations

The sample is normalized to the unit interval. Bounds here concern
strict improvement over the true uniform. On the anchored event the
best covering interval supplies such an improvement.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
open scoped ENNReal
namespace Asymptotics.SgedFree
open BhattRace BhattExperiment Twopiece3SgedUniformTight Threshold
open Rate2EndpointCriterion (totalWidth)
open Twopiece4GedProfilePath (gammaTerm)

variable {n : ℕ} {w : Path} {x : Trial} {A B : ℝ}

def outside (B : ℝ) (n : ℕ) : Set (Fin n → ℝ) :=
  ⋃ r ∈ Ioo (0 : ℝ) 1, GedLocal.far r B n

theorem outside_open (B : ℝ) (n : ℕ) : IsOpen (outside B n) :=
  isOpen_iUnion fun _ ↦ isOpen_iUnion fun hr ↦ GedLocal.far_open hr B n

theorem outside_perm (B : ℝ) (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) :
    y ∘ σ ∈ outside B n ↔ y ∈ outside B n := by
  simp only [outside, mem_iUnion]
  constructor <;> rintro ⟨r,hr,h⟩
  · exact ⟨r,hr,(GedLocal.far_perm hr B σ y).mp h⟩
  · exact ⟨r,hr,(GedLocal.far_perm hr B σ y).mpr h⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {Λ : Type*} [MeasurableSpace Λ] {μ : Measure Λ} [IsProbabilityMeasure μ]
  {W : Ω → Path}

theorem outside_tight (s : IIDSample μ (uniformLaw 0 1)) (hW : MeasurePreserving W P law)
    (η : ℝ≥0∞) (hη : 0 < η) :
    ∃ B > 0, ∀ᶠ n : ℕ in atTop, P {ω | obs (1/2) (1/2) n (W ω) ∈ outside B n} < η := by
  obtain ⟨B,hB,hb⟩ := competitive_coordinates_tight zero_lt_one s η hη
  let s' : IIDSample μ (uniformLaw (1/2-1/2) (1/2+1/2)) :=
    ⟨s.obs, s.independent, fun i ↦ by norm_num; exact s.law i⟩
  refine ⟨B,hB,?_⟩
  filter_upwards [hb, eventually_gt_atTop 0] with n hn hn0
  let f : (Fin n → ℝ) → Prop := fun y ↦ y ∈ outside B n
  have hf : Measurable f := measurable_to_prop (by
    simp only [preimage, f, mem_singleton_iff, eq_iff_iff, iff_true]
    exact (outside_open B n).measurableSet)
  have hm := iid_law (by norm_num : (0 : ℝ) < 1/2) s' hn0 hf
    (fun σ y ↦ propext (outside_perm B σ y))
  have hme : AEMeasurable (fun ω ↦ f (fun i : Fin n ↦ s'.obs i.val ω)) μ :=
    hf.comp_aemeasurable (AEMeasurable.of_eval fun i ↦ (s'.law i.val).aemeasurable)
  have he := congrArg (fun M : Measure Prop ↦ M {True}) hm
  rw [Measure.map_apply_of_aemeasurable hme (measurableSet_singleton _),
    Measure.map_apply (hf.comp (obs_measurable _ _ _)) (measurableSet_singleton _)] at he
  have he' : μ {ω | (fun i : Fin n ↦ s.obs i.val ω) ∈ outside B n} =
      law (obs (1/2) (1/2) n ⁻¹' outside B n) := by
    simpa only [preimage, Function.comp_apply, f, s', mem_singleton_iff, eq_iff_iff,
      iff_true] using he
  have hmfar := (obs_measurable (1/2) (1/2) n) (outside_open B n).measurableSet
  rw [← hW.measure_preimage hmfar.nullMeasurableSet] at he'
  refine lt_of_eq_of_lt he'.symm (lt_of_le_of_lt (measure_mono ?_) hn)
  intro ω h
  simp only [outside, mem_ofPred_eq, mem_iUnion] at h
  obtain ⟨r,hr,c,b,v,hb',hv,hl,hc⟩ := h
  exact ⟨c,b,v,r,hb',hv,hr,by simpa only [sub_zero, log_one, mul_zero, add_zero] using hl.le,hc⟩

theorem interior_bound (hn : 0 < n) (hb : obs (1 / 2) (1 / 2) n w ∉ outside B n)
    (hx : x ∈ domain w n) (hr : x.2.1 ∈ Ioo (0 : ℝ) 1)
    (ht : 0 < x.2.2) (hv : 0 < score w n x) :
    ‖(x.1, x.2.2)‖ ≤ B := by
  let c := Rate2EndpointCriterion.join n x.1.1 x.1.2 x.2.1
  let v := (n : ℝ) / x.2.2
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  rw [score_eq w hn x hr ht hx.2.2.1] at hv
  have hnorm : ‖coordinates n 0 1 c (width n x) v x.2.1‖ ≤ B := by
    apply le_of_not_gt
    intro h
    exact hb (mem_iUnion.mpr ⟨x.2.1,mem_iUnion.mpr ⟨hr,c,width n x,v,hx.2.2.1,
      (one_le_div ht).mpr hx.2.1.2,hv,h⟩⟩)
  have he : coordinates n 0 1 c (width n x) v x.2.1 = (-x.1.1,x.1.2,x.2.2) := by
    simp only [coordinates, c, v, width, Rate2EndpointCriterion.join, totalWidth]
    ext <;> dsimp only <;> field_simp <;> ring
  rw [he] at hnorm
  simpa only [Prod.norm_def, norm_neg, max_assoc] using hnorm

theorem uniform_score (w : Path) (n : ℕ) (hx : x.2.2 = 0) :
    score w n x = -(n : ℝ) * log (width n x) := by
  simp only [score, height, drift, cost, gammaTerm, hx, Gamma_one, width, totalWidth,
    mul_zero, ite_true, zero_div, add_zero, log_one, sub_zero, neg_div, sub_neg_eq_add]

theorem score_pos (hn : 0 < n) (ha : w ∈ GedLocal.anchored false n A)
    (hm : IsMaxOn (score w n) (domain w n) x) : 0 < score w n x := by
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have hh : 0 < hard false w n := add_pos (ha.1 true).1 (ha.1 false).1
  have hR := sub_pos.mpr ((div_lt_one hn').mpr ha.2.1)
  let u : Trial := ((-start false w n true, -start false w n false), 0, 0)
  have hu : width n u = 1 - hard false w n / n := by
    unfold width totalWidth hard
    dsimp only [u]
    ring
  have hd : u ∈ domain w n := by
    refine ⟨⟨le_rfl, zero_le_one⟩, ⟨le_rfl, Nat.cast_nonneg _⟩, hu.symm ▸ hR, ?_, ?_⟩
    all_goals simp [covers, u]
  refine lt_of_lt_of_le ?_ (hm hd)
  rw [uniform_score w n (x := u) rfl, hu]
  exact mul_pos_of_neg_of_neg (neg_neg_of_pos hn')
    (log_neg hR (sub_lt_self 1 (div_pos hh hn')))

theorem uniform_bound (hn : 0 < n) (ha : w ∈ GedLocal.anchored false n A)
    (hx : x ∈ domain w n) (ht : x.2.2 = 0) (hv : 0 < score w n x) :
    ‖(x.1, x.2.2)‖ ≤ A := by
  rw [uniform_score w n ht] at hv
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have hsum : x.1.1 + x.1.2 < 0 := by
    by_contra! h
    have hW : 1 ≤ width n x := le_add_of_nonneg_right (div_nonneg h hn'.le)
    exact hv.not_ge (mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr hn'.le) (log_nonneg hW))
  have hl := hx.2.2.2.1 (by rw [ht, mul_zero])
  have hr := hx.2.2.2.2 (by rw [ht, mul_zero])
  simp only [ht, Prod.norm_def, Real.norm_eq_abs, abs_zero, max_le_iff, abs_le]
  have hL := (ha.1 true).2
  have hR := (ha.1 false).2
  exact ⟨⟨⟨by linarith,by linarith⟩,⟨by linarith,by linarith⟩⟩,by linarith⟩

end Asymptotics.SgedFree
