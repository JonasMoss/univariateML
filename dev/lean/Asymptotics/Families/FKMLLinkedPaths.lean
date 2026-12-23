module

public import Asymptotics.Families.FKMLLinkedDef
public import Asymptotics.Families.FKMLCrossPhysical
public import Asymptotics.Families.FKMLHeldWindow
import Asymptotics.Families.FKMLFractionalPath
import all Asymptotics.Families.FKMLJointDerivative
import Mathlib.Tactic

set_option linter.style.header false

/-! # Signed endpoint equations for a single free physical coordinate

Both shapes are held at truth. The right normalized displacement is a
constant multiple of the left. In those units the left and right path
scores cancel with the same multiplier.

## Deviations
The equations apply with probability tending to one at fractional truth.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory Filter Topology Asymptotics.Face
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLJoint
open Asymptotics.FKMLHeld Asymptotics.FKMLCross
namespace Asymptotics.FKMLLinked

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {t r K : ℝ} {B : Set Chart} {n : ℕ} {w : Ω} {q : Chart}

def restricted (loc : Bool) (t r : ℝ) : Set Chart :=
  {q | q.2 = (t,r) ∧ if loc then q.1.2 = t else q.1.1 = 1}

def ratio (loc : Bool) (t r : ℝ) := if loc then -r/t else 1

theorem mem (loc : Bool) (t r : ℝ) : trueParam t r ∈ restricted loc t r := by
  cases loc <;> exact ⟨rfl,rfl⟩

theorem closed (loc : Bool) (t r : ℝ) : IsClosed (restricted loc t r) := by
  cases loc
  · exact (isClosed_eq continuous_snd continuous_const).inter
      (isClosed_eq continuous_fst.fst continuous_const)
  · exact (isClosed_eq continuous_snd continuous_const).inter
      (isClosed_eq continuous_fst.snd continuous_const)

theorem shift_eq (ht : 0 < t) (hr : 0 < r) {loc : Bool} (h : q ∈ restricted loc t r) :
    (toChart t r q).1.2 = ratio loc t r * (toChart t r q).1.1 := by
  cases loc
  · have he : q.1.1 = 1 := h.2
    simp only [toChart,h.1,he,ratio,Bool.false_eq_true,ite_false]
    field_simp
    ring
  · have he : q.1.2 = t := h.2
    simp only [toChart,h.1,he,ratio,ite_true]
    field_simp
    ring

private def left (s : IIDSample P unitLaw) (t r : ℝ) (n : ℕ) (w : Ω) (q : Chart) :=
  (∑ i ∈ Finset.range n, endpointScore q.2.1 q.2.2 (trial t r q (s.obs i w))) /
    spanUnits t r q

private def right (s : IIDSample P unitLaw) (t r : ℝ) (n : ℕ) (w : Ω) (q : Chart) :=
  (∑ i ∈ Finset.range n, endpointScore q.2.2 q.2.1 (1 - trial t r q (s.obs i w))) /
    spanUnits r t (flipSide q)

private theorem flipped (ht : 0 < t) (hr : 0 < r) (q : Chart) :
    spanUnits r t (flipSide q) = r / t * spanUnits t r q := by
  simp only [spanUnits, flipSide, Prod.fst_swap, Prod.snd_swap]
  field_simp
  ring

private theorem cancel (s : IIDSample P unitLaw) (ht : 0 < t) (hr : 0 < r)
    {loc : Bool} (hB : IsOpen B) (hsub : B ⊆ localSet t r)
    (hq : q ∈ B ∩ (fromChart t r ⁻¹' restricted loc t r))
    (hc : likelihood s t r n w (truth t r) ≤ likelihood s t r n w q)
    (hm : IsMaxOn (likelihood s t r n w) (B ∩ (fromChart t r ⁻¹' restricted loc t r)) q) :
    left s t r n w q + ratio loc t r * right s t r n w q = 0 := by
  have hL := (hsub hq.1).2.2
  have he : q.2 = (t,r) := hq.2.1
  unfold left right
  rw [flipped ht hr]
  cases loc
  · have h := free_scale s ht hr (S := restricted false t r)
      (fun z hz _ ↦ ⟨hz.1,hz.2⟩) hB hsub hq hc hm
    simp only [ratio,Bool.false_eq_true,ite_false,one_mul]
    rw [show q.2.1 = t by rw [he],show q.2.2 = r by rw [he]] at h ⊢
    field_simp at h ⊢
    linarith
  · have h := free_location s ht hr (S := restricted true t r)
      (fun z hz _ ↦ ⟨hz.1,hz.2⟩) hB hsub hq hc hm
    simp only [ratio,ite_true,h]
    field_simp
    ring

private def Cert (t r : ℝ) (p : ℕ → ℝ) (n : ℕ) (q : Chart) (z : ℝ) : Prop :=
  Interior t r p n q.1.1 ∧ ∃ u : ℕ → ℝ, (∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧
    gap q.2.1 q.2.2 (u i) =
      (1 + q.2.1 / q.2.2) * (gap t r (p i) + q.1.1) / spanUnits t r q) ∧
    (∑ i ∈ Finset.range n, endpointScore q.2.1 q.2.2 (u i)) / spanUnits t r q = z

private theorem transfer (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hs : ∀ j w, s.obs j w ∈ Ioo (0 : ℝ) 1)
    (Q : ℕ → Ω → Chart) (Z : ℕ → Ω → ℝ) (hK : 0 < K)
    (hc : Tendsto (fun i ↦ Q i.1 i.2) (highProbability P) (𝓝 (truth t r)))
    (hl : ∀ᶠ i in highProbability P, ‖Q i.1 i.2 - truth t r‖ ≤ K * logWindow i.1 ∧
      (Q i.1 i.2).2 = (t, r) ∧ Cert t r (fun j ↦ s.obs j i.2) i.1 (Q i.1 i.2) (Z i.1 i.2)) :
    SignedPaths t r s (fun n w ↦ (Q n w).1.1) Z := by
  obtain ⟨β,hβ,ε,hε,hS⟩ := Path.ball ht hr
  obtain ⟨C,η,hC,hη,G,hm,hi,hg,h⟩ := Path.assembly_scaled ht hr hβ hS
    (Path.path_compare_near ht hr hβ) (Path.path_compare_far ht hr hβ)
  have ht0 : 0 < t := by linarith [ht.1]
  have ht' := sub_pos.mpr ((one_lt_div ht0).mpr ht.2)
  refine ⟨K,C,η,hK,hC,hη.1,G,hm,hi,hg,?_⟩
  filter_upwards [hl,hc.eventually (Metric.ball_mem_nhds _ hε)] with i hi hq
  obtain ⟨hd,hs',hf,u,hu,he⟩ := hi
  let q := Q i.1 i.2
  let a := (1/t-1)/(spanUnits t r q*(1/q.2.1-1))
  refine ⟨hf,fun j ↦ endpointScore q.2.1 q.2.2 (u j) * a,?_,?_⟩
  · have ha : a = (spanUnits t r q)⁻¹ := by
      have he' : q.2.1 = t := congrArg Prod.fst hs'
      unfold a
      rw [he',mul_comm,← div_div, div_self ht'.ne', one_div]
    rw [← Finset.sum_mul, ha, ← div_eq_mul_inv]
    exact he
  intro j hj ρ hρ hρ'
  have hh : |q.1.1| ≤ ‖q - truth t r‖ := by simp [truth,Prod.norm_def,Real.norm_eq_abs]
  have hp := h _ hq _ (hs j i.2) _ (hu j hj).1 (hu j hj).2
  refine (path_bound ht hC hη hh (hf j hj).1 (hf j hj).2 hρ hρ' hp).trans ?_
  exact add_le_add le_rfl (mul_le_mul_of_nonneg_right
    (mul_le_mul_of_nonneg_left hd (by positivity)) (hg _))

private theorem pair (s : IIDSample P unitLaw) (ht : 0 < t) (hr : 0 < r)
    (hq : q ∈ localSet t r)
    (hc : likelihood s t r n w (truth t r) ≤ likelihood s t r n w q) :
    Cert t r (fun j ↦ (orientedLeft s).obs j w) n q (left s t r n w q) ∧
    Cert r t (fun j ↦ (orientedRight s).obs j w) n (flipSide q) (right s t r n w q) := by
  have hf := supported ht hr s hc
  have hq' := hq
  let u (i : ℕ) := trial t r q (s.obs i w)
  let d := fun i ↦ distance t r (s.obs i w) q
  let L := spanUnits t r q
  have hL : 0 < L := hq'.2.2
  have hu (i : ℕ) (hi : i < n) : u i ∈ Ioo (0 : ℝ) 1 ∧
      gap q.2.1 q.2.2 (u i) = (1+q.2.1/q.2.2)*d i/L :=
    trial_eq hq'.1.1 hq'.2.1.1 hL (hf i hi)
  have hs : spanUnits r t (flipSide q) = r / t * L := flipped ht hr q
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
  · refine ⟨fun j hj ↦ ⟨(gap_inside ht hr (inside_mem _)).1,(hf j hj).1⟩,u,hu,rfl⟩
  refine ⟨?_,fun j ↦ 1-u j,?_,rfl⟩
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

theorem linked [IsProbabilityMeasure P] (s : IIDSample P unitLaw)
    (ht : t ∈ Frac) (hr : r ∈ Frac) {loc : Bool} {Q : ℕ → Ω → Chart}
    (h : Held s t r (restricted loc t r) Q) :
    ∃ X Y : ℕ → Ω → ℝ,
      SignedPaths t r (orientedLeft s) (fun n w ↦ (toChart t r (Q n w)).1.1) X ∧
      SignedPaths r t (orientedRight s) (fun n w ↦ (toChart t r (Q n w)).1.2) Y ∧
      ∀ᶠ i in highProbability P, X i.1 i.2 + ratio loc t r * Y i.1 i.2 = 0 ∧
        (toChart t r (Q i.1 i.2)).1.2 = ratio loc t r * (toChart t r (Q i.1 i.2)).1.1 := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have hc := mem loc t r
  obtain ⟨K,hK,hw⟩ := window s ht hr hc h
  obtain ⟨B,hB,hsub,hm⟩ := local_max s ht hr hc h
  let T (n : ℕ) (w : Ω) := toChart t r (Q n w)
  let X (n : ℕ) (w : Ω) := left s t r n w (T n w)
  let Y (n : ℕ) (w : Ω) := right s t r n w (T n w)
  have hc' : Tendsto (fun i ↦ T i.1 i.2) (highProbability P) (𝓝 (truth t r)) :=
    chart_limit s ht hr hc h
  have hh := competitive s ht hr hc h
  have hp : ∀ᶠ i in highProbability P,
      Cert t r (fun j ↦ (orientedLeft s).obs j i.2) i.1 (T i.1 i.2) (X i.1 i.2) ∧
      Cert r t (fun j ↦ (orientedRight s).obs j i.2) i.1 (flipSide (T i.1 i.2))
        (Y i.1 i.2) := by
    filter_upwards [hm,hh] with i hi hf
    exact pair s ht0 hr0 (hsub hi.1.1) hf
  refine ⟨X,Y,?_,?_,?_⟩
  · apply transfer (orientedLeft s) ht hr (fun _ _ ↦ inside_mem _) T X hK hc'
    filter_upwards [hw,h,hp] with i hi hi' hi''
    exact ⟨hi,hi'.1.2.1,hi''.1⟩
  · refine transfer (orientedRight s) hr ht ?_ (fun n w ↦ flipSide (T n w)) Y hK ?_ ?_
    · intro j w
      have hx := inside_mem (s.obs j w)
      exact ⟨sub_pos.mpr hx.2,sub_lt_self _ hx.1⟩
    · have hf : Continuous flipSide := by unfold flipSide; fun_prop
      exact (hf.tendsto _).comp hc'
    filter_upwards [hw,h,hp] with i hi hi' hi''
    refine ⟨?_,congrArg Prod.swap hi'.1.2.1,hi''.2⟩
    simpa only [T,flipSide,truth,Prod.norm_def,Prod.fst_swap,Prod.snd_swap,Prod.fst_sub,
      Prod.snd_sub,max_comm,max_left_comm,max_assoc] using hi
  · filter_upwards [h,hm,hh] with i hi hi' hf
    exact ⟨cancel s ht0 hr0 hB.opened hsub hi'.1 hf hi'.2,shift_eq ht0 hr0 hi.1.2⟩

end Asymptotics.FKMLLinked
