module

public import Asymptotics.Families.FKMLCrossDef
public import Asymptotics.Families.FKMLCrossPhysical
public import Asymptotics.Families.FKMLCrossShape
import all Asymptotics.Families.FKMLHeldPaths
import all Asymptotics.Families.FKMLJointDerivative
import Mathlib.Tactic

set_option linter.style.header false

/-! # Endpoint scores with one free shape

The physical score controls the opposite endpoint if it can move.

## Deviations
Both true shapes are strictly fractional.
-/

public section
noncomputable section
open Set MeasureTheory Filter Topology Asymptotics.Face
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLJoint
open Asymptotics.FKMLHeld
namespace Asymptotics.FKMLCross

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {t r K : ℝ} {B : Set Chart} {k : Hold} {l : Bool} {n : ℕ} {w : Ω} {q : Chart}

private theorem relay {a b x y z : ℝ} (ha : a ∈ Frac) (hb : b ∈ Frac)
    (h : x / a + y / b = 0) (hx : |x| ≤ 4 * z) : |y| ≤ 4 * (2 * z) := by
  have ha' : 0 < a := by linarith [ha.1]
  have hb' : 0 < b := by linarith [hb.1]
  field_simp at h
  have he : y * a = -(x * b) := by linarith
  have hu := congrArg abs he
  rw [abs_neg, abs_mul, abs_mul, abs_of_pos ha', abs_of_pos hb'] at hu
  nlinarith [ha.1, hb.2, abs_nonneg x, abs_nonneg y]

private theorem scores (s : IIDSample P unitLaw) (ht : 0 < t) (hr : 0 < r)
    (hB : IsOpen B) (hsub : B ⊆ localSet t r)
    (hq : q ∈ B ∩ (fromChart t r ⁻¹' model k l t r))
    (ha : q.2.1 ∈ Frac) (hb : q.2.2 ∈ Frac)
    (hc : likelihood s t r n w (truth t r) ≤ likelihood s t r n w q)
    (hm : IsMaxOn (likelihood s t r n w) (B ∩ (fromChart t r ⁻¹' model k l t r)) q) :
    let z := ‖∑ j ∈ Finset.range n, fittedScore t r q (s.obs j w)‖
    let x := ∑ i ∈ Finset.range n, endpointScore q.2.1 q.2.2 (trial t r q (s.obs i w))
    let y := ∑ i ∈ Finset.range n, endpointScore q.2.2 q.2.1 (1 - trial t r q (s.obs i w))
    (mobile k l → |x| ≤ 4 * (2 * z)) ∧ (mobile k (!l) → |y| ≤ 4 * (2 * z)) := by
  intro z x y
  have hq' := hsub hq.1
  have h1 (hl : l = true) : |x| ≤ 4 * z := by
    subst l
    have h := free_left s ht hr (S := model k true t r)
      (fun u hu a ↦ ⟨k.stable t u hu.1 a _, hu.2⟩) hB hsub hq hc hm
    unfold x
    rw [h]
    exact coeff hq' ha hb ha (by
      unfold z
      rw [Prod.norm_def, Real.norm_eq_abs]; exact le_max_left _ _)
  have h2 (hl : l = false) : |y| ≤ 4 * z := by
    subst l
    have h := free_right s ht hr (S := model k false t r)
      (fun u hu a ↦ ⟨k.stable t u hu.1 _ a, hu.2⟩) hB hsub hq hc hm
    unfold y
    rw [h]
    exact coeff hq' ha hb hb (by
      unfold z
      rw [Prod.norm_def, Real.norm_eq_abs, Real.norm_eq_abs]
      exact le_max_right _ _)
  have hz : 4 * z ≤ 4 * (2 * z) := by
    have h : 0 ≤ z := norm_nonneg _
    linarith
  cases k with
  | loc =>
    have h : x / q.2.1 + y / q.2.2 = 0 :=
      free_scale s ht hr (S := model .loc l t r) (fun u hu _ ↦ ⟨hu.1, hu.2⟩) hB hsub hq hc hm
    cases l
    · exact ⟨fun _ ↦ relay hb ha (by rw [add_comm]; exact h) (h2 rfl),
        fun _ ↦ (h2 rfl).trans hz⟩
    · exact ⟨fun _ ↦ (h1 rfl).trans hz, fun _ ↦ relay ha hb h (h1 rfl)⟩
  | scale =>
    have h : x = y :=
      free_location s ht hr (S := model .scale l t r) (fun u hu _ ↦ ⟨hu.1, hu.2⟩)
        hB hsub hq hc hm
    cases l
    · rw [h]
      exact ⟨fun _ ↦ (h2 rfl).trans hz, fun _ ↦ (h2 rfl).trans hz⟩
    · rw [← h]
      exact ⟨fun _ ↦ (h1 rfl).trans hz, fun _ ↦ (h1 rfl).trans hz⟩
  | joint =>
    cases l
    · exact ⟨by simp [mobile], fun _ ↦ (h2 rfl).trans hz⟩
    · exact ⟨fun _ ↦ (h1 rfl).trans hz, by simp [mobile]⟩
private theorem pair (s : IIDSample P unitLaw) (ht : 0 < t) (hr : 0 < r)
    (hB : IsOpen B)
    (hsub : B ⊆ localSet t r) (hq : q ∈ B ∩ (fromChart t r ⁻¹' model k l t r))
    (ha : q.2.1 ∈ Frac) (hb : q.2.2 ∈ Frac)
    (hc : likelihood s t r n w (truth t r) ≤ likelihood s t r n w q)
    (hm : IsMaxOn (likelihood s t r n w) (B ∩ (fromChart t r ⁻¹' model k l t r)) q) :
    let z := ‖∑ j ∈ Finset.range n, fittedScore t r q (s.obs j w)‖
    (mobile k l → Cert t r (fun j ↦ (orientedLeft s).obs j w) n q (2 * z)) ∧
    (mobile k (!l) → Cert r t (fun j ↦ (orientedRight s).obs j w) n (flipSide q) (2 * z)) := by
  obtain ⟨hl,hright⟩ := scores s ht hr hB hsub hq ha hb hc hm
  have hf := supported ht hr s hc
  have hq' := hsub hq.1
  let u (i : ℕ) := trial t r q (s.obs i w)
  let d := fun i ↦ distance t r (s.obs i w) q
  let L := spanUnits t r q
  have hL : 0 < L := hq'.2.2
  have hu (i : ℕ) (hi : i < n) : u i ∈ Ioo (0 : ℝ) 1 ∧
      gap q.2.1 q.2.2 (u i) = (1+q.2.1/q.2.2)*d i/L :=
    trial_eq hq'.1.1 hq'.2.1.1 hL (hf i hi)
  have hs : spanUnits r t (flipSide q) = r / t * L := by
    simp only [spanUnits, flipSide, L, Prod.fst_swap, Prod.snd_swap]
    field_simp
    ring
  have hd (i) : gap r t ((orientedRight s).obs i w) + (flipSide q).1.1 =
      r / t * (L - d i) := by
    change gap r t (1 - inside (s.obs i w)) + q.1.2 = _
    have h := gap_reflect (p := inside (s.obs i w))
      (d := gap t r (inside (s.obs i w))) ht hr
      (show 0 < 1 + t / r by positivity) (by field_simp)
    rw [h]
    unfold L d spanUnits distance
    field_simp
    ring
  constructor
  · intro hl'
    exact ⟨fun j hj ↦ ⟨(gap_inside ht hr (inside_mem _)).1,(hf j hj).1⟩,u,hu,hl hl'⟩
  intro hr'
  refine ⟨?_,fun j ↦ 1-u j,?_,?_⟩
  · intro i hi
    have hp := inside_mem (s.obs i w)
    refine ⟨(gap_inside hr ht (p := 1 - inside (s.obs i w))
      ⟨sub_pos.mpr hp.2, sub_lt_self _ hp.1⟩).1, ?_⟩
    rw [hd]
    exact mul_pos (div_pos hr ht) (sub_pos.mpr (hf i hi).2)
  · intro i hi
    refine ⟨⟨sub_pos.mpr (hu i hi).1.2,sub_lt_self _ (hu i hi).1.1⟩,?_⟩
    change gap q.2.2 q.2.1 (1-u i) = (1+q.2.2/q.2.1) * _ / _
    rw [hd,hs,gap_reflect hq'.1.1 hq'.2.1.1 hL (hu i hi).2]
    field_simp
  exact hright hr'
private theorem moving [IsProbabilityMeasure P] (s : IIDSample P unitLaw)
    (ht : t ∈ Frac) (hr : r ∈ Frac)
    {Q : ℕ → Ω → Chart} (h : Held s t r (model k l t r) Q) :
    (mobile k l → Paths t r (orientedLeft s) (fun n w ↦ (toChart t r (Q n w)).1.1)
      (fun n w ↦ 2 * size s t r Q n w)) ∧
    (mobile k (!l) → Paths r t (orientedRight s) (fun n w ↦ (toChart t r (Q n w)).1.2)
      (fun n w ↦ 2 * size s t r Q n w)) := by
  have hc := mem k l t r
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  obtain ⟨K,hK,hw⟩ := window s ht hr hc h
  obtain ⟨B,hB,hsub,hm⟩ := local_max s ht hr hc h
  let T (n : ℕ) (w : Ω) := toChart t r (Q n w)
  have hc' : Tendsto (fun i ↦ T i.1 i.2) (highProbability P) (𝓝 (truth t r)) :=
    chart_limit s ht hr hc h
  have ha : Tendsto (fun i ↦ (T i.1 i.2).2.1) (highProbability P) (𝓝 t) :=
    (continuous_snd.fst.tendsto (truth t r)).comp hc'
  have hb : Tendsto (fun i ↦ (T i.1 i.2).2.2) (highProbability P) (𝓝 r) :=
    (continuous_snd.snd.tendsto (truth t r)).comp hc'
  have hnear := (ha.eventually (Ioo_mem_nhds ht.1 ht.2)).and
    (hb.eventually (Ioo_mem_nhds hr.1 hr.2))
  have hp : ∀ᶠ i in highProbability P,
      (mobile k l → Cert t r (fun j ↦ (orientedLeft s).obs j i.2) i.1 (T i.1 i.2)
        (2 * size s t r Q i.1 i.2)) ∧
      (mobile k (!l) → Cert r t (fun j ↦ (orientedRight s).obs j i.2) i.1 (flipSide (T i.1 i.2))
        (2 * size s t r Q i.1 i.2)) := by
    filter_upwards [hm,hnear,competitive s ht hr hc h] with i hi hq hf
    exact pair s ht0 hr0 hB.opened hsub hi.1 hq.1 hq.2 hf hi.2
  constructor
  · intro hact
    exact FKMLHeld.transfer (orientedLeft s) ht hr (fun _ _ ↦ inside_mem _) T
      (fun n w ↦ 2 * size s t r Q n w)
      hK hc' (hw.and (hp.mono fun _ hi ↦ hi.1 hact))
  intro hact
  refine FKMLHeld.transfer (orientedRight s) hr ht ?_ (fun n w ↦ flipSide (T n w))
      (fun n w ↦ 2 * size s t r Q n w)
    hK ?_ ?_
  · intro j w
    have hx := inside_mem (s.obs j w)
    exact ⟨sub_pos.mpr hx.2,sub_lt_self _ hx.1⟩
  · have hf : Continuous flipSide := by unfold flipSide; fun_prop
    exact (hf.tendsto _).comp hc'
  filter_upwards [hw,hp] with i hi hi'
  refine ⟨?_,hi'.2 hact⟩
  simpa only [T,flipSide,truth,Prod.norm_def,Prod.fst_swap,Prod.snd_swap,Prod.fst_sub,
    Prod.snd_sub,max_comm,max_left_comm,max_assoc] using hi

variable [IsProbabilityMeasure P] {Q : ℕ → Ω → Chart}

@[expose] def Weights (s : IIDSample P unitLaw) (t r : ℝ) (H : ℕ → Ω → ℝ) : Prop :=
  ∃ K : ℝ, 0 < K ∧ ∀ᶠ i in highProbability P,
    Interior t r (fun j ↦ s.obs j i.2) i.1 (H i.1 i.2) ∧
    (∑ j ∈ Finset.range i.1, Mixed.weight (gap t r (s.obs j i.2)) (H i.1 i.2)) ≤ K * i.1

private theorem side (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    {a : Bool} {H Z : ℕ → Ω → ℝ} {D : ℝ} (hD : 0 < D)
    (hz : ∀ᶠ i in highProbability P, Z i.1 i.2 ≤ D * i.1)
    (hp : a → Paths t r s H Z)
    (hf : a = false → ∀ᶠ i in highProbability P, H i.1 i.2 = 0) :
    Weights s t r H ∧
      (Tendsto (fun i ↦ Z i.1 i.2 / (i.1:ℝ)^t) (highProbability P) (𝓝 0) →
        SideFit a t r s (fun n w ↦ (n:ℝ)^t * H n w)) := by
  cases a
  · obtain ⟨K,hK,hw⟩ := fixed_weights s ht hr
    constructor
    · refine ⟨K,hK,?_⟩
      filter_upwards [hf rfl,hw] with i hi hj
      rwa [hi]
    · intro _
      change ∀ᶠ i in highProbability P, (i.1:ℝ)^t * H i.1 i.2 = 0
      filter_upwards [hf rfl] with i hi using by rw [hi,mul_zero]
  · exact ⟨(hp rfl).weights ht hr hD hz,(hp rfl).loose ht hr⟩

theorem control (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (h : Held s t r (model k l t r) Q) :
    Fits s t r Q (mobile k l) (mobile k (!l)) ∧
    Weights (orientedLeft s) t r (fun n w ↦ (toChart t r (Q n w)).1.1) ∧
    Weights (orientedRight s) r t (fun n w ↦ (toChart t r (Q n w)).1.2) := by
  have hc := mem k l t r
  obtain ⟨hp,hq⟩ := moving s ht hr h
  obtain ⟨D,hD,hz⟩ := coarse s ht hr hc h
  let Z := fun n w ↦ 2 * size s t r Q n w
  have hd : 0 < 2 * D := by positivity
  have hz' : ∀ᶠ i in highProbability P, Z i.1 i.2 ≤ 2 * D * i.1 := by
    filter_upwards [hz] with i hi
    rw [mul_assoc]
    exact mul_le_mul_of_nonneg_left hi (by norm_num)
  have hl : mobile k l = false → ∀ᶠ i in highProbability P,
      (toChart t r (Q i.1 i.2)).1.1 = 0 := by
    cases k <;> cases l <;> simp only [mobile, Bool.true_eq_false, false_implies]
    intro _
    filter_upwards [h] with i hi
    have hm : (Q i.1 i.2).1.1 = 1 := hi.1.2.1.1
    have hs : (Q i.1 i.2).1.2 = t := hi.1.2.1.2
    have ha : (Q i.1 i.2).2.1 = t := hi.1.2.2
    simp [toChart,hm,hs,ha,show t ≠ 0 by linarith [ht.1]]
  have hu : mobile k (!l) = false → ∀ᶠ i in highProbability P,
      (toChart t r (Q i.1 i.2)).1.2 = 0 := by
    cases k <;> cases l <;> simp only [mobile, Bool.not_false, Bool.not_true,
      Bool.true_eq_false, false_implies]
    intro _
    filter_upwards [h] with i hi
    have hm : (Q i.1 i.2).1.1 = 1 := hi.1.2.1.1
    have hs : (Q i.1 i.2).1.2 = t := hi.1.2.1.2
    have ha : (Q i.1 i.2).2.2 = r := hi.1.2.2
    simp [toChart,hm,hs,ha]
  obtain ⟨hw,hf⟩ := side (orientedLeft s) ht hr hd hz' hp hl
  obtain ⟨hw',hf'⟩ := side (orientedRight s) hr ht hd hz' hq hu
  refine ⟨?_,hw,hw'⟩
  obtain ⟨K,hK,hk⟩ := hw
  obtain ⟨L,hL,hl'⟩ := hw'
  have small (a : ℝ) (ha : 1/2 < a) :
      Tendsto (fun i ↦ Z i.1 i.2 / (i.1:ℝ)^a) (highProbability P) (𝓝 0) := by
    have hh := (sharp s ht hr hc h hK hL hk hl' ha).const_mul 2
    rw [mul_zero] at hh
    simpa only [Z,size,mul_div_assoc] using hh
  exact ⟨hf (small t ht.1),hf' (small r hr.1)⟩

end Asymptotics.FKMLCross
