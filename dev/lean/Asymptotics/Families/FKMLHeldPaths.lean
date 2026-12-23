module

public import Asymptotics.Families.FKMLHeldPathsDef
public import Asymptotics.Families.FKMLHeldScores
public import Asymptotics.Families.FKMLHeldWindow
import Asymptotics.Families.FKMLFractionalPath
import all Asymptotics.Families.FKMLJointDerivative
import Mathlib.Tactic

set_option linter.style.header false

/-! # Endpoint path bounds from the fitted shape score

The score equations replace exact endpoint stationarity by an aggregate
bound. The span cancels from the prefactor of each shape score. Both
shapes are eventually fractional, so this prefactor is bounded by four.
Each path normalization is bounded on its own fractional neighborhood.

## Deviations
The restriction must allow the two shapes to vary at fixed location and
scale. This result keeps the size of the aggregate shape score explicit.
-/

public section
noncomputable section
open Set MeasureTheory Filter Topology Asymptotics.Face
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLJoint
namespace Asymptotics.FKMLHeld

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {t r K : ℝ} {S B : Set Chart} {n : ℕ} {w : Ω} {q : Chart}

private def Cert (t r : ℝ) (p : ℕ → ℝ) (n : ℕ) (q : Chart) (z : ℝ) : Prop :=
  Interior t r p n q.1.1 ∧ ∃ u : ℕ → ℝ, (∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧
    gap q.2.1 q.2.2 (u i) =
      (1 + q.2.1 / q.2.2) * (gap t r (p i) + q.1.1) / spanUnits t r q) ∧
    |∑ i ∈ Finset.range n, endpointScore q.2.1 q.2.2 (u i)| ≤ 4 * z

private theorem transfer (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hs : ∀ j w, s.obs j w ∈ Ioo (0 : ℝ) 1)
    (Q : ℕ → Ω → Chart) (Z : ℕ → Ω → ℝ) (hK : 0 < K)
    (hc : Tendsto (fun i ↦ Q i.1 i.2) (highProbability P) (𝓝 (truth t r)))
    (hl : ∀ᶠ i in highProbability P, ‖Q i.1 i.2 - truth t r‖ ≤ K * logWindow i.1 ∧
      Cert t r (fun j ↦ s.obs j i.2) i.1 (Q i.1 i.2) (Z i.1 i.2)) :
    Paths t r s (fun n w ↦ (Q n w).1.1) Z := by
  obtain ⟨β,hβ,ε,hε,hS⟩ := Path.ball ht hr
  obtain ⟨C,η,hC,hη,G,hm,hi,hg,h⟩ := Path.assembly_scaled ht hr hβ hS
    (Path.path_compare_near ht hr hβ) (Path.path_compare_far ht hr hβ)
  have ht0 : 0 < t := by linarith [ht.1]
  have ht' := sub_pos.mpr ((one_lt_div ht0).mpr ht.2)
  have hb := hβ.1
  refine ⟨K,C,η,4*((1/t-1)/β),hK,hC,hη.1,by positivity,G,hm,hi,hg,?_⟩
  filter_upwards [hl,hc.eventually (Metric.ball_mem_nhds _ hε),
    highProbability_atTop P (eventually_gt_atTop 0)] with i hi hq hn
  obtain ⟨hd,hf,u,hu,he⟩ := hi
  let q := Q i.1 i.2
  let a := (1/t-1)/(spanUnits t r q*(1/q.2.1-1))
  refine ⟨hf,fun j ↦ endpointScore q.2.1 q.2.2 (u j) * a,?_,?_⟩
  · have hn' : (0 : ℝ) < i.1 := by exact_mod_cast hn
    have hden : β ≤ spanUnits t r q*(1/q.2.1-1) := by
      obtain ⟨_,_,h₁,h₂,_⟩ := hS _ hq
      exact h₁.trans (le_mul_of_one_le_left (hb.le.trans h₁) h₂.1)
    have ha : 0 < a := div_pos ht' (hb.trans_le hden)
    have ha' : a ≤ (1/t-1)/β := div_le_div_of_nonneg_left ht'.le hb hden
    rw [div_mul_cancel₀ _ (by positivity : (i.1 : ℝ)^t ≠ 0),← Finset.sum_mul,abs_mul,abs_of_pos ha]
    refine (mul_le_mul he ha' ha.le ((abs_nonneg _).trans he)).trans_eq ?_
    ring
  intro j hj ρ hρ hρ'
  have hh : |q.1.1| ≤ ‖q - truth t r‖ := by simp [truth,Prod.norm_def,Real.norm_eq_abs]
  have hp := h _ hq _ (hs j i.2) _ (hu j hj).1 (hu j hj).2
  refine (path_bound ht hC hη hh (hf j hj).1 (hf j hj).2 hρ hρ' hp).trans ?_
  exact add_le_add le_rfl (mul_le_mul_of_nonneg_right
    (mul_le_mul_of_nonneg_left hd (by positivity)) (hg _))


private theorem coeff (hq : q ∈ localSet t r) (ha : q.2.1 ∈ Frac) (hb : q.2.2 ∈ Frac)
    {a x z : ℝ} (h : a ∈ Frac) (hx : |x| ≤ z) :
    |spanUnits t r q * a ^ 2 / (fromChart t r q).1.2 * x| ≤ 4 * z := by
  have hL := hq.2.2
  have h₁ := hq.1.1
  have h₂ := hq.2.1.1
  have he : spanUnits t r q * a ^ 2 / (fromChart t r q).1.2 =
      a ^ 2 * (1/q.2.1+1/q.2.2) := by
    simp only [fromChart]
    field_simp
  rw [he,abs_mul,abs_of_nonneg (by positivity)]
  have h₃ : 1/q.2.1 ≤ 2 := (div_le_iff₀ h₁).mpr (by linarith [ha.1])
  have h₄ : 1/q.2.2 ≤ 2 := (div_le_iff₀ h₂).mpr (by linarith [hb.1])
  have h₅ : a^2 ≤ 1 := by nlinarith [h.1,h.2]
  exact mul_le_mul (by nlinarith [show 0 < 1/q.2.1 + 1/q.2.2 by positivity]) hx
    (abs_nonneg _) (by norm_num)

private theorem pair (s : IIDSample P unitLaw) (ht : 0 < t) (hr : 0 < r)
    (hS : ∀ z ∈ S, ∀ a b : ℝ, (z.1, a, b) ∈ S) (hB : IsOpen B)
    (hsub : B ⊆ localSet t r) (hq : q ∈ B ∩ (fromChart t r ⁻¹' S))
    (ha : q.2.1 ∈ Frac) (hb : q.2.2 ∈ Frac)
    (hc : likelihood s t r n w (truth t r) ≤ likelihood s t r n w q)
    (hm : IsMaxOn (likelihood s t r n w) (B ∩ (fromChart t r ⁻¹' S)) q) :
    let z := ‖∑ j ∈ Finset.range n, fittedScore t r q (s.obs j w)‖
    Cert t r (fun j ↦ (orientedLeft s).obs j w) n q z ∧
    Cert r t (fun j ↦ (orientedRight s).obs j w) n (flipSide q) z := by
  obtain ⟨hl,hright⟩ := held_scores s ht hr hS hB hsub hq hc hm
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
  · refine ⟨fun j hj ↦ ⟨(gap_inside ht hr (inside_mem _)).1,(hf j hj).1⟩,u,hu,?_⟩
    unfold u
    rw [hl]
    exact coeff hq' ha hb ha (by rw [Prod.norm_def,Real.norm_eq_abs]; exact le_max_left _ _)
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
  change |∑ i ∈ Finset.range n, endpointScore q.2.2 q.2.1 (1 - trial t r q (s.obs i w))| ≤ _
  rw [hright]
  exact coeff hq' ha hb hb (by rw [Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs]
                               exact le_max_right _ _)


theorem paths [IsProbabilityMeasure P] (s : IIDSample P unitLaw)
    (ht : t ∈ Frac) (hr : r ∈ Frac) (hc : trueParam t r ∈ S)
    {Q : ℕ → Ω → Chart} (h : Held s t r S Q)
    (hS : ∀ z ∈ S, ∀ a b : ℝ, (z.1, a, b) ∈ S) :
    Paths t r (orientedLeft s) (fun n w ↦ (toChart t r (Q n w)).1.1) (size s t r Q) ∧
    Paths r t (orientedRight s) (fun n w ↦ (toChart t r (Q n w)).1.2) (size s t r Q) := by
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
      Cert t r (fun j ↦ (orientedLeft s).obs j i.2) i.1 (T i.1 i.2) (size s t r Q i.1 i.2) ∧
      Cert r t (fun j ↦ (orientedRight s).obs j i.2) i.1 (flipSide (T i.1 i.2))
        (size s t r Q i.1 i.2) := by
    filter_upwards [hm,hnear,competitive s ht hr hc h] with i hi hq hf
    exact pair s ht0 hr0 hS hB.opened hsub hi.1 hq.1 hq.2 hf hi.2
  constructor
  · exact transfer (orientedLeft s) ht hr (fun _ _ ↦ inside_mem _) T (size s t r Q)
      hK hc' (hw.and (hp.mono fun _ hi ↦ hi.1))
  refine transfer (orientedRight s) hr ht ?_ (fun n w ↦ flipSide (T n w)) (size s t r Q)
    hK ?_ ?_
  · intro j w
    have hx := inside_mem (s.obs j w)
    exact ⟨sub_pos.mpr hx.2,sub_lt_self _ hx.1⟩
  · have hf : Continuous flipSide := by unfold flipSide; fun_prop
    exact (hf.tendsto _).comp hc'
  filter_upwards [hw,hp] with i hi hi'
  refine ⟨?_,hi'.2⟩
  simpa only [T,flipSide,truth,Prod.norm_def,Prod.fst_swap,Prod.snd_swap,Prod.fst_sub,
    Prod.snd_sub,max_comm,max_left_comm,max_assoc] using hi

end Asymptotics.FKMLHeld
