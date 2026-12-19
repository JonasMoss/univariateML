module

public import Asymptotics.Families.GenBetaSoftSearch
public import Asymptotics.Families.LeftGammaSelect

set_option linter.style.header false

/-! # Measurable global selection with a prescribed tie rule

Compare the best sharp fit to a measurable maximizer on the finite search
box. The strict comparison outside that box lets either branch take ties.

## Deviations

The global comparison holds with probability tending to one. Gamma
competitors are excluded separately.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaSoft
noncomputable section

open Face LeftGammaRace
variable {n : ℕ} {r c : ℝ}

def FiniteAttained (hn : 0 < n) (r c : ℝ) (x : Fin n → ℝ) : Prop :=
  ∃ a p q : ℝ, 0 < a ∧ 0 < p ∧ 0 < q ∧ Beats hn r c x (sample (fun i ↦ c + x i) a p q)

def SharpAttained (hn : 0 < n) (r c : ℝ) (x : Fin n → ℝ) : Prop :=
  ∃ A > 0, Beats hn r c x (profiled hn r x (A, 0))

open scoped Classical in
private def chooseBranch (k : Bool) (v u : ℝ) (s t : (ℝ × ℝ) × ℝ) :=
  if (if k then v < u else v ≤ u) then s else t

private def pick (hn : 0 < n) (r c : ℝ) (k : Bool)
    (x : Fin n → ℝ) (B : ℝ) (z : ℝ × ℝ × ℝ) : (ℝ × ℝ) × ℝ := by
  let U := profiled hn r x (LeftGammaSelect.clamp r (B, 0))
  exact chooseBranch k (boxLog c x z) U ((B, 0), 0)
    ((z.2.1 * z.1, n * r / z.1), z.2.2 * trial (fun i ↦ c + x i) z.1 z.2.1)

open scoped Classical in
private theorem choose_measurable {T : Type*} [MeasurableSpace T] {V U : T → ℝ}
    {S F : T → (ℝ × ℝ) × ℝ} (k : Bool)
    (hv : Measurable V) (hu : Measurable U) (hs : Measurable S) (hf : Measurable F) :
    Measurable (fun d ↦ chooseBranch k (V d) (U d) (S d) (F d)) := by
  have he : MeasurableSet {d | if k then V d < U d else V d ≤ U d} := by
    cases k
    · exact measurableSet_le hv hu
    · exact measurableSet_lt hv hu
  exact Measurable.ite he hs hf

private theorem finite_measurable (n : ℕ) (r c : ℝ) :
    Measurable (fun d : (Fin n → ℝ) × ℝ × ℝ × ℝ ↦
      ((d.2.2.1 * d.2.1, n * r / d.2.1),
       d.2.2.2 * trial (fun i ↦ c + d.1 i) d.2.1 d.2.2.1)) := by
  unfold trial mass
  fun_prop

private theorem pick_measurable (hn : 0 < n) (hr : 0 < r) (c : ℝ) (k : Bool)
    {f : (Fin n → ℝ) → ℝ × ℝ × ℝ} (hf : Measurable f) :
    Measurable fun d : (Fin n → ℝ) × ℝ ↦ pick hn r c k d.1 d.2 (f d.1) := by
  have hD : Measurable (fun d : (Fin n → ℝ) × ℝ ↦ (d.1, f d.1)) :=
    measurable_fst.prodMk (hf.comp measurable_fst)
  have hC : Measurable (fun d : (Fin n → ℝ) × ℝ ↦ (d.1, d.2, (0 : ℝ))) :=
    measurable_fst.prodMk (measurable_snd.prodMk measurable_const)
  have hU := (LeftGammaSelect.clamped_continuous hn hr).measurable.comp hC
  have hV := (boxLog_measurable c).comp hD
  have ht := (finite_measurable n r c).comp hD
  have hs : Measurable (fun d : (Fin n → ℝ) × ℝ ↦ ((d.2, (0 : ℝ)), (0 : ℝ))) := by
    fun_prop
  have h := choose_measurable k hV hU hs ht
  unfold pick
  exact h

private theorem pick_spec (hn : 0 < n) (hr : 0 < r) (k : Bool)
    {x : Fin n → ℝ} {B : ℝ} {z : ℝ × ℝ × ℝ} (hB : r / 2 ≤ B)
    (hsharp : ∀ A > 0, profiled hn r x (A, 0) ≤ profiled hn r x (B, 0))
    (hz : z ∈ box n r) (hmax : IsMaxOn (boxLog c x) (box n r) z)
    (hsearch : ∀ u : ℝ, (∀ A > 0, profiled hn r x (A, 0) ≤ u) →
      (∀ v ∈ box n r, boxLog c x v ≤ u) → Beats hn r c x u)
    (hstrict : ∀ u : ℝ, (∀ A > 0, profiled hn r x (A, 0) ≤ u) →
      (∀ v ∈ box n r, boxLog c x v < u) →
      ∀ a p q : ℝ, 0 < a → 0 < p → 0 < q → sample (fun i ↦ c + x i) a p q < u) :
    let w := pick hn r c k x B z
    Wins hn r c x w.1 w.2 ∧
      (w.1.2 = 0 ↔ if k then ¬FiniteAttained hn r c x else SharpAttained hn r c x) := by
  have hB' : 0 < B := (half_pos hr).trans_le hB
  have hclamp : LeftGammaSelect.clamp r (B, 0) = (B, 0) := by
    simp [LeftGammaSelect.clamp, max_eq_right hB]
  have ha : 0 < z.1 := one_pos.trans_le hz.1.1
  have hp : 0 < z.2.1 := lt_of_lt_of_le (by positivity) hz.2.1.1
  let Q := z.2.2 * trial (fun i ↦ c + x i) z.1 z.2.1
  have hQ : 0 < Q := mul_pos (lt_of_lt_of_le (by norm_num) hz.2.2.1) (trial_pos hn _ _ hp)
  simp only [pick, chooseBranch, hclamp]
  by_cases h : if k then boxLog c x z < profiled hn r x (B, 0)
      else boxLog c x z ≤ profiled hn r x (B, 0)
  · rw [ite_eq_left h]
    have hle : boxLog c x z ≤ profiled hn r x (B, 0) := by
      split at h
      · exact h.le
      · exact h
    have hw := hsearch _ hsharp (fun _ hv ↦ (hmax hv).trans hle)
    refine ⟨Or.inl ⟨hB', rfl, hw⟩, iff_of_true rfl ?_⟩
    split <;> rename_i hk <;>
      first | rw [ite_eq_left hk] at h | rw [ite_eq_right hk] at h
    · rintro ⟨a, p, q, ha', hp', hq', hf⟩
      exact (hstrict _ hsharp (fun _ hv ↦ (hmax hv).trans_lt h) a p q ha' hp' hq').not_ge
        (hf.1 B hB')
    · exact ⟨B, hB', hw⟩
  · rw [ite_eq_right h]
    have hle : profiled hn r x (B, 0) ≤ boxLog c x z := by
      split at h
      · exact le_of_not_gt h
      · exact (lt_of_not_ge h).le
    have hw := hsearch _ (fun _ hA ↦ (hsharp _ hA).trans hle) (fun _ hv ↦ hmax hv)
    have hpos : 0 < n * r / z.1 := by positivity
    refine ⟨Or.inr ⟨z.1, z.2.1, ha, hp, hQ, rfl, hw⟩, iff_of_false hpos.ne' ?_⟩
    split <;> rename_i hk <;>
      first | rw [ite_eq_left hk] at h | rw [ite_eq_right hk] at h
    · exact not_not.mpr ⟨z.1, z.2.1, Q, ha, hp, hQ, hw⟩
    · rintro ⟨A, hA, hs⟩
      exact h ((hs.2 _ _ Q ha hp hQ).trans (hsharp A hA))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem exists_prefer (hr : 0 < r) (hc : 0 < c) (s : IIDSample P (expMeasure r))
    (preferFinite : Bool) :
    ∃ m Q, Global s c m Q ∧ ∀ᶠ i in highProbability P, ∀ hn : 0 < i.1,
      (m.estimate i.1 i.2).2 = 0 ↔
        if preferFinite then ¬FiniteAttained hn r c (fun j ↦ s.obs j i.2)
        else SharpAttained hn r c (fun j ↦ s.obs j i.2) := by
  classical
  let x (n : ℕ) (w : Ω) : Fin n → ℝ := fun j ↦ s.obs j w
  let B := Threshold.exponentialShape s
  let f (n : ℕ) (hn : 0 < n) := (exists_box_fit hn hr hc).choose
  let W (n : ℕ) (w : Ω) := if hn : 0 < n then
    pick hn r c preferFinite (x n w) (B n w) (f n hn (x n w)) else ((r, 0), 0)
  have hW (n : ℕ) : AEMeasurable (W n) P := by
    unfold W
    split
    · have hx : AEMeasurable (x n) P := AEMeasurable.of_eval fun i ↦ (s.law i).aemeasurable
      have hB : AEMeasurable (B n) P :=
        (((Finset.aemeasurable_fun_sum _ fun i _ ↦ (s.law i).aemeasurable).const_mul
          (n : ℝ)⁻¹).sub (Threshold.aemeasurable_sampleMin s n)).inv
      have h := (pick_measurable ‹0 < n› hr c preferFinite
        (exists_box_fit ‹0 < n› hr hc).choose_spec.1).comp_aemeasurable (hx.prodMk hB)
      exact h
    · exact aemeasurable_const
  let m : EstimatorSequence Ω (ℝ × ℝ) :=
    ⟨fun n w ↦ ((hW n).mk (W n) w).1, fun n ↦ (hW n).measurable_mk.fst⟩
  let Q : EstimatorSequence Ω ℝ :=
    ⟨fun n w ↦ ((hW n).mk (W n) w).2, fun n ↦ (hW n).measurable_mk.snd⟩
  have he : ∀ᶠ i in highProbability P, W i.1 i.2 = (hW i.1).mk (W i.1) i.2 :=
    highProbability_iff.mpr (tendsto_const_nhds.congr
      (fun n ↦ (ae_iff.mp (hW n).ae_eq_mk).symm))
  have hb : ∀ᶠ i in highProbability P, |B i.1 i.2 - r| < r / 2 := by
    apply highProbability_iff.mpr
    have h := tendstoInMeasure_iff_dist.mp (sharp_consistent hr s) (r / 2) (by positivity)
    simpa only [B, not_lt, Real.dist_eq] using h
  have both : ∀ᶠ i in highProbability P, ∀ hn : 0 < i.1,
      Wins hn r c (x i.1 i.2) (m.estimate i.1 i.2) (Q.estimate i.1 i.2) ∧
      ((m.estimate i.1 i.2).2 = 0 ↔ if preferFinite then ¬FiniteAttained hn r c (x i.1 i.2)
        else SharpAttained hn r c (x i.1 i.2)) := by
    filter_upwards [he, hb, positive_data s, compact_search hr hc s, compact_search_strict hr hc s]
      with i hie hib hx hs ht hn
    have hB : r / 2 ≤ B i.1 i.2 := by linarith [(abs_lt.mp hib).1]
    have hmax := (exists_box_fit hn hr hc).choose_spec.2 (x i.1 i.2) hx
    dsimp only [m, Q]
    rw [← hie]
    simp only [W, dite_eq_left hn]
    exact pick_spec hn hr preferFinite hB
      (fun _ hA ↦ LeftGammaSelect.sharp_max hn hr s i.2 ((half_pos hr).trans_le hB) hA)
      hmax.1 hmax.2 (hs hn) (ht hn)
  exact ⟨m, Q, both.mono fun _ h hn ↦ (h hn).1, both.mono fun _ h hn ↦ (h hn).2⟩

theorem exists_global (hr : 0 < r) (hc : 0 < c) (s : IIDSample P (expMeasure r)) :
    ∃ m Q, Global s c m Q := by
  obtain ⟨m, Q, h, _⟩ := exists_prefer hr hc s false
  exact ⟨m, Q, h⟩

#print axioms exists_prefer
#print axioms exists_global

end
end Asymptotics.GenBetaSoft
end
