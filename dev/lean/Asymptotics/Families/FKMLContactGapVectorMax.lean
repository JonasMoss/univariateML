module

public import Asymptotics.Families.FKMLContactGapVectorSample
import all Asymptotics.Families.FKMLContactGapSpanFit
import Mathlib.Tactic

set_option linter.style.header false

/-! # Approximate maximization on the regular FKML contact slice, issue #142 -/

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

private theorem translated_mem (hfast : f.fast = true) (hz : admissible t m f z) :
    translated m t z ∈ holds t f := by
  obtain ⟨hs,hl,hb⟩ := hz.2.2.2
  refine ⟨admissible_domain hz,hl,?_,by simp [hfast],?_⟩
  · intro h; simp [translated,hs h]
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

theorem fit (ht : t ∈ Ico (-1:ℝ) (1/2)) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hfast : f.fast = true) (hfree : f.loc = true ∨ f.scale = true) :
    ∃ B > (0:ℝ), ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      let m := fixedEdge s t n w
      let x := fitCoord t (slice s t n w (Q n w))
      ‖x‖ ≤ B*logWindow n ∧ admissible t m f x ∧
        ∀ u, Regular.ShiftSample (fun j ↦ s.obs j w) u t m n →
          positive t n u x ∧ ∀ z, admissible t m f z → positive t n u z →
            shiftedSum t n u z ≤ shiftedSum t n u x + marginCost n := by
  have ht' : t ∈ Ico (-1:ℝ) 1 := ⟨ht.1,by linarith [ht.2]⟩
  obtain ⟨B,hB,hw⟩ := fit_window s ht' hm h
  have hp : ∀ᶠ i in highProbability P,
      (∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1) ∧ Q i.1 i.2 ∈ holds t f := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [sample_interior s,h] with w hp' hh
    exact ⟨hp',(hh n hn).1⟩
  have hsmall := (logWindow_tendsto.const_mul B).eventually (ge_mem_nhds
    (show B*0 < 1/4 by simp))
  refine ⟨2*(B+2),by positivity,?_⟩
  filter_upwards [slice_max s ht' hm h hfast hfree,free_rate s ht' hm h hfast hfree,
    hp,hw,highProbability_atTop P margin_window,highProbability_atTop P hsmall]
    with i hi hr hobs hw hm' hs'
  intro n w m x
  let a := spanShape s t Q n w
  let q := Q n w
  let y := slice s t n w q
  obtain ⟨hy,hv,ha,he,hopt⟩ := hi
  have ha' : a ∈ Icc (1/2:ℝ) 1 := ⟨ha,hy.1.2.1.2⟩
  have ha₀ : 0 < a := by linarith [ha'.1]
  change ‖q-trueParam 1 t‖ ≤ B*logWindow n at hw
  simp only [Prod.norm_def,Prod.fst_sub,Prod.snd_sub,trueParam,norm_eq_abs,max_le_iff] at hw
  change B*logWindow n ≤ 1/4 at hs'
  have hs : 1/2 ≤ q.1.2 := by linarith [(abs_le.mp hw.1.2).1]
  have hq : q.2.1 ∈ Ioc (0:ℝ) 1 :=
    ⟨by linarith [(abs_le.mp hw.2.1).1],hobs.2.1.2.1.2⟩
  have hfar : y.2.2 < 1 := by
    change q.2.2 < 1
    linarith [(abs_le.mp hw.2.2).2,ht.2]
  have hW : 0 ≤ logWindow n := sqrt_nonneg _
  have hBW := mul_nonneg hB.le hW
  obtain ⟨hx,hrec⟩ := fit_admissible hy ha₀ hfar he
  change translated m t x = y at hrec
  refine ⟨?_,hx,?_⟩
  · have h₀ := hq.1
    have hident : (q.2.1-a)*q.1.2 = (edge q-edge y)*(q.2.1*a) := by
      change (q.2.1-a)*q.1.2 = (q.1.1-q.1.2/q.2.1-(q.1.1-q.1.2/a))*(q.2.1*a)
      field_simp
      ring
    have hle : edge q-edge y ≤ margin n := by
      change edge y = sampleMin (leftGaps s 1 t) n w - margin n at he
      have hh : 0 ≤ sampleMin (leftGaps s 1 t) n w - edge q := hr.1
      linarith
    have haq : q.2.1*a ≤ 1 := (mul_le_of_le_one_right h₀.le ha'.2).trans hq.2
    have hdiff : q.2.1-a ≤ 2*logWindow n := by
      apply le_of_mul_le_mul_right _ (show 0 < q.1.2 by linarith)
      rw [hident]
      apply (mul_le_mul_of_nonneg_right (hle.trans hm') (by positivity : 0 ≤ q.2.1*a)).trans
      nlinarith
    rw [mul_assoc]
    apply fit_norm (q:=y)
    · exact hw.1.2.trans (by linarith)
    · change |a-1| ≤ _
      rw [abs_of_nonpos (sub_nonpos.mpr ha'.2)]
      linarith [(abs_le.mp hw.2.1).1]
    exact hw.2.2.trans (by linarith)
  intro u hu
  have heq := shifted_identity s hu hx
  rw [hrec] at heq
  refine ⟨heq.1.mp hv,?_⟩
  intro z hz hp'
  have hz' := shifted_identity s hu hz
  rw [← hz'.2,← heq.2]
  exact hopt _ (translated_mem hfast hz) (hz'.1.mpr hp')

end Asymptotics.FKMLContact.Vector
