module

public import Asymptotics.Families.FKMLContactGapVectorSample
import all Asymptotics.Families.FKMLContactGapSpanFit
public import Asymptotics.Families.FKMLContactShapePair
import Mathlib.Tactic

set_option linter.style.header false

/-! # Approximate maximization on the regular FKML contact slice, issues #142 and #164

## Deviations
At a held contact, use the retreated point only for the upper comparison.
The trial must satisfy all holds. Fixed endpoints stay at zero.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Threshold Asymptotics.Face
namespace Asymptotics.FKMLContact.Vector

def admissible (t m : ℝ) (f : Free) (z : V) :=
  0 < 1+z 0 ∧ 1+z 1 ∈ Ioc (0:ℝ) 1 ∧ t+z 2 ∈ Ico (-1:ℝ) 1 ∧
  (f.scale = false → z 0 = 0) ∧ (f.loc = false → m+(1+z 0)/(1+z 1) = 1) ∧
  (f.slow = false → z 2 = 0)

def positive (t : ℝ) (n : ℕ) (u : ℕ → ℝ) (z : V) :=
  ∀ j < n, 0 < density (physical (trueParam 1 t) (u j)) (move (trueParam 1 t) (step z))

variable {t m : ℝ} {z : V} {f : Free}

theorem admissible_domain (hz : admissible t m f z) : shifted t z ∈ domain :=
  ⟨hz.1,⟨by change -1 ≤ 1+z 1; linarith [hz.2.1.1],hz.2.1.2⟩,hz.2.2.1.1,hz.2.2.1.2.le⟩

private def translated (m t : ℝ) (z : V) : Chart :=
  ((m+(1+z 0)/(1+z 1),1+z 0),1+z 1,t+z 2)

private theorem translated_mem (hfast : f.fast = false → z 1 = 0) (hz : admissible t m f z) :
    translated m t z ∈ holds t f := by
  obtain ⟨hs,hl,hb⟩ := hz.2.2.2
  refine ⟨admissible_domain hz,hl,?_,?_,?_⟩
  · intro h; simp [translated,hs h]
  · intro h; simp [translated,hfast h]
  intro h; simp [translated,hb h]

private theorem translated_density (hz : admissible t m f z) (y : ℝ) :
    density y (translated m t z) = density (y-m) (shifted t z) := by
  have he (v : ℝ) :
      physical (translated m t z) v = y ↔ physical (shifted t z) v = y-m := by
    simp only [physical,translated,shifted]
    constructor <;> intro h <;> linarith
  by_cases h : ∃ v ∈ Ioo (0:ℝ) 1, physical (translated m t z) v = y
  · obtain ⟨v,hv,hg⟩ := h
    have hq : translated m t z ∈ domain := admissible_domain hz
    rw [← (he v).mp hg,← hg,density_on hq hv,density_on (admissible_domain hz) hv]
    rfl
  have hn : ¬ ∃ v ∈ Ioo (0:ℝ) 1, physical (shifted t z) v = y-m := by
    rintro ⟨v,hv,hg⟩
    exact h ⟨v,hv,(he v).mpr hg⟩
  rw [density,dite_eq_right h,density,dite_eq_right hn]
  simp only [contact,translated,shifted,sub_eq_iff_eq_add]
  ring_nf

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} (s : IIDSample P unitLaw)
  {n : ℕ} {w : Ω} {u : ℕ → ℝ}

private theorem shifted_identity (hu : Regular.ShiftSample (fun j ↦ s.obs j w) u t m n)
    (hz : admissible t m f z) :
    (viable s t n w (translated m t z) ↔ positive t n u z) ∧
    realTotal s t n w (translated m t z) = shiftedSum t n u z := by
  have hd (j) (hj : j < n) : density ((leftGaps s 1 t).obs j w) (translated m t z) =
      density (physical (trueParam 1 t) (u j)) (move (trueParam 1 t) (step z)) := by
    rw [translated_density hz,move_step _ hz.1,true_gap one_pos,(hu j hj).2.2.1]
    simp only [leftGaps,inside,ite_eq_left (hu j hj).1]
  constructor
  · exact forall_congr' fun j ↦ forall_congr' fun hj ↦ by rw [hd j hj]
  exact Finset.sum_congr rfl fun j hj ↦ congrArg log (hd j (Finset.mem_range.mp hj))

private theorem fit_admissible {q : Chart} (hq : q ∈ holds t f) (ha : 0 < q.2.1)
    (hb : q.2.2 < 1) (he : edge q = m) :
    admissible t m f (fitCoord t q) ∧ translated m t (fitCoord t q) = q := by
  simp only [admissible,translated,fitCoord,← he,edge]
  simp [sub_eq_zero]
  exact ⟨hq.1.1,⟨ha,hq.1.2.1.2⟩,⟨hq.1.2.2.1,hb⟩,hq.2.2.1,hq.2.1,hq.2.2.2.2⟩

private theorem fit_norm {q : Chart} {D : ℝ} (hs : |q.1.2-1| ≤ D)
    (ha : |q.2.1-1| ≤ D) (hb : |q.2.2-t| ≤ D) :
    ‖fitCoord t q‖ ≤ 2*D := by
  have hD := (abs_nonneg _).trans hs
  rw [EuclideanSpace.norm_eq,Fin.sum_univ_three]
  apply (sqrt_le_iff.mpr ⟨by positivity,?_⟩)
  simp [fitCoord]
  nlinarith [sq_abs (q.1.2-1),sq_abs (q.2.1-1),sq_abs (q.2.2-t),
    pow_le_pow_left₀ (abs_nonneg _) hs 2,pow_le_pow_left₀ (abs_nonneg _) ha 2,
    pow_le_pow_left₀ (abs_nonneg _) hb 2]


variable [IsProbabilityMeasure P] {Q : ℕ → Ω → Chart}

/-- With both physical coefficients held the contact cannot improve the fit. -/
theorem inactive_shape (ht : t ∈ Ico (-1:ℝ) 1) (h : GlobalFit s t f Q)
    (ha : active f = false) : ∀ᵐ w ∂P, ∀ n ≥ 3, (Q n w).2.1 = 1 := by
  obtain ⟨hl,hs⟩ : f.loc = false ∧ f.scale = false := by simpa [active] using ha
  cases hf : f.fast with
  | false =>
    filter_upwards [h] with w hw n hn
    exact (hw n hn).1.2.2.2.1 hf
  | true =>
    cases ho : f.slow with
    | true =>
      rw [show f = bothShapes by cases f; simp_all [bothShapes]] at h
      filter_upwards [reduce_both_shapes s ⟨ht.1,ht.2.le⟩ h] with w hw n hn
      exact (hw n hn).1.2.2.2.1 rfl
    | false =>
      rw [show f = shapeOnly by cases f; simp_all [shapeOnly]] at h
      filter_upwards [shape_only_exact s ht h] with w hw n hn
      rw [hw n hn]
      rfl

theorem witness_bound (ht : t ∈ Ico (-1:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) :
    ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      let q := Q n w
      let y := witness s t f n w q
      y ∈ holds t {f with fast := true} ∧ viable s t n w y ∧ 1/2 ≤ y.2.1 ∧
        edge y = anchor s t f n w ∧ y.1 = q.1 ∧ y.2.2 = q.2.2 ∧
        edge q - edge y ≤ margin n ∧
        realTotal s t n w q ≤ realTotal s t n w y + marginCost n := by
  have ht' : t ∈ Icc (-1:ℝ) 1 := ⟨ht.1,ht.2.le⟩
  cases ha : active f with
  | true =>
    have hu : f.loc = true ∨ f.scale = true := by simpa [active] using ha
    have hfit : ∀ᶠ i in highProbability P, Q i.1 i.2 ∈ holds t f ∧
        viable s t i.1 i.2 (Q i.1 i.2) := by
      apply highProbability_of_ae
      filter_upwards [eventually_ge_atTop 3] with n hn
      filter_upwards [h] with w hw
      exact ⟨(hw n hn).1,fit_positive s ht' (hw n hn).1 (hw n hn).2⟩
    filter_upwards [hfit,slice_upper s ht hm h hu,moving_rate s ht hm h hu] with i hh hi hr
    simp only [witness,anchor,ha,ite_true]
    refine ⟨hi.1,hi.2.1,hi.2.2.1,hi.2.2.2.1,rfl,rfl,?_,hi.2.2.2.2 _ hh.1 hh.2⟩
    rw [hi.2.2.2.1]
    linarith only [hr.1]
  | false =>
    obtain ⟨hl,hs⟩ : f.loc = false ∧ f.scale = false := by simpa [active] using ha
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [inactive_shape s ht h ha,h] with w he hw
    obtain ⟨hq,hmax⟩ := hw n hn
    simp only [witness,anchor,ha,Bool.false_eq_true,ite_false]
    have hm' := (margin_mem (show 0 < n by omega)).1
    refine ⟨⟨hq.1,hq.2.1,hq.2.2.1,by simp,hq.2.2.2.2⟩,fit_positive s ht' hq hmax,
      ?_,?_,trivial,trivial,?_,?_⟩
    · rw [he n hn]; norm_num
    · simp [edge,he n hn,hq.2.1 hl,hq.2.2.1 hs]
    · simpa using hm'.le
    · apply le_add_of_nonneg_right
      unfold marginCost
      positivity

theorem fit (ht : t ∈ Ico (-1:ℝ) (1/2)) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) :
    ∃ B > (0:ℝ), ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      let m := anchor s t f n w
      let x := fitCoord t (witness s t f n w (Q n w))
      ‖x‖ ≤ B*logWindow n ∧ admissible t m f x ∧
        (f.fast = false → |x 1| ≤ 2 * margin n) ∧
        ∀ u, Regular.ShiftSample (fun j ↦ s.obs j w) u t m n →
          positive t n u x ∧
            realTotal s t n w (Q n w) ≤ shiftedSum t n u x + marginCost n ∧
            ∀ z, admissible t m f z → (f.fast = false → z 1 = 0) → positive t n u z →
            shiftedSum t n u z ≤ realTotal s t n w (Q n w) := by
  have ht' : t ∈ Ico (-1:ℝ) 1 := ⟨ht.1,by linarith [ht.2]⟩
  obtain ⟨B,hB,hw⟩ := fit_window s ht' hm h
  have hp : ∀ᶠ i in highProbability P,
      Q i.1 i.2 ∈ holds t f ∧
        IsMaxOn (logTotal s t i.1 i.2) (holds t f) (Q i.1 i.2) := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [h] with w hh
    exact hh n hn
  have hsmall := (logWindow_tendsto.const_mul B).eventually (ge_mem_nhds
    (show B*0 < 1/4 by simp))
  refine ⟨2*(B+2),by positivity,?_⟩
  filter_upwards [witness_bound s ht' hm h,
    hp,hw,highProbability_atTop P margin_window,highProbability_atTop P hsmall]
    with i hi hobs hw hm' hs'
  intro n w m x
  let q := Q n w
  let y := witness s t f n w q
  let a := y.2.1
  obtain ⟨hy,hv,ha,he,hphys,hslow,hle,hopt⟩ := hi
  have ha' : a ∈ Icc (1/2:ℝ) 1 := ⟨ha,hy.1.2.1.2⟩
  have ha₀ : 0 < a := by linarith [ha'.1]
  change ‖q-trueParam 1 t‖ ≤ B*logWindow n at hw
  simp only [Prod.norm_def,Prod.fst_sub,Prod.snd_sub,trueParam,norm_eq_abs,max_le_iff] at hw
  change B*logWindow n ≤ 1/4 at hs'
  have hs : 1/2 ≤ q.1.2 := by linarith [(abs_le.mp hw.1.2).1]
  have hq : q.2.1 ∈ Ioc (0:ℝ) 1 :=
    ⟨by linarith [(abs_le.mp hw.2.1).1],hobs.1.1.2.1.2⟩
  change y.1 = q.1 at hphys
  change y.2.2 = q.2.2 at hslow
  have hfar : y.2.2 < 1 := by
    rw [hslow]
    linarith [(abs_le.mp hw.2.2).2,ht.2]
  have hW : 0 ≤ logWindow n := sqrt_nonneg _
  have hBW := mul_nonneg hB.le hW
  obtain ⟨hx,hrec⟩ := fit_admissible hy ha₀ hfar he
  change translated m t x = y at hrec
  have h₀ := hq.1
  have hident : (q.2.1-a)*q.1.2 = (edge q-edge y)*(q.2.1*a) := by
    unfold edge
    rw [hphys]
    change (q.2.1-a)*q.1.2 = (q.1.1-q.1.2/q.2.1-(q.1.1-q.1.2/a))*(q.2.1*a)
    field_simp
    ring
  have haq : q.2.1*a ≤ 1 := (mul_le_of_le_one_right h₀.le ha'.2).trans hq.2
  have hdiff : q.2.1-a ≤ 2*margin n := by
    apply le_of_mul_le_mul_right _ (show 0 < q.1.2 by linarith)
    rw [hident]
    apply (mul_le_mul_of_nonneg_right hle (by positivity : 0 ≤ q.2.1*a)).trans
    have hmn : 0 ≤ margin n := by unfold margin; positivity
    nlinarith
  refine ⟨?_,hx,?_,?_⟩
  · rw [mul_assoc]
    apply fit_norm (q:=y)
    · rw [hphys]; exact hw.1.2.trans (by linarith)
    · change |a-1| ≤ _
      rw [abs_of_nonpos (sub_nonpos.mpr ha'.2)]
      change margin n ≤ logWindow n at hm'
      linarith [(abs_le.mp hw.2.1).1]
    rw [hslow]; exact hw.2.2.trans (by linarith)
  · intro hf
    change |a-1| ≤ _
    rw [abs_of_nonpos (sub_nonpos.mpr ha'.2)]
    have he' : q.2.1 = 1 := hobs.1.2.2.2.1 hf
    linarith
  intro u hu
  have heq := shifted_identity s hu hx
  rw [hrec] at heq
  refine ⟨heq.1.mp hv,?_,?_⟩
  · rw [← heq.2]; exact hopt
  intro z hz hf hp'
  have hz' := shifted_identity s hu hz
  rw [← hz'.2]
  exact real_max s ht' hobs.1 hobs.2 (translated_mem hf hz) (hz'.1.mpr hp')

end Asymptotics.FKMLContact.Vector
