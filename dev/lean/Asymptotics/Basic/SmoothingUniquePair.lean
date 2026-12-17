module

public import Asymptotics.Basic.SmoothingUnique
public import TauCeti.Probability.Independence.InfinitePi
import Mathlib.MeasureTheory.Group.Prod

set_option linter.style.header false

/-! # Moving an arrival between its neighbours

In a product sample, add a displacement to one spacing and subtract it
from the next. This changes just one partial sum. An absolutely continuous
spacing law gives the transfer property for this line by a shear and Fubini.

## Deviations

This construction allows arbitrary absolutely continuous iid spacings.
The full-measure admissible set and openness of its sections are inputs.
-/

@[expose] public section
open MeasureTheory Set Filter Topology
namespace Asymptotics.SmoothingUnique

variable {I : Type*} [DecidableEq I] {i j : I} {ρ : Measure ℝ} [IsProbabilityMeasure ρ]

/-- Transfer mass between two spacings while keeping their sum fixed. -/
noncomputable def move (i j : I) (x : I → ℝ) (t : ℝ) (k : I) : ℝ :=
  if k = i then x i + t else if k = j then x j - t else x k

private abbrev Rest (i j : I) := {k : I // k ≠ i ∧ k ≠ j}

private def joinPair (i j : I) (p : (Rest i j → ℝ) × (ℝ × ℝ)) (k : I) : ℝ :=
  if hi : k = i then p.2.1 else if hj : k = j then p.2.2 else p.1 ⟨k,hi,hj⟩

private theorem join_measurable (i j : I) : Measurable (joinPair i j) := by
  apply Measurable.of_eval
  intro k
  by_cases h : k = i
  · simpa [joinPair,h] using
      (measurable_snd.fst : Measurable fun p : (Rest i j → ℝ) × (ℝ × ℝ) ↦ p.2.1)
  by_cases h' : k = j
  · simpa [joinPair,h,h',show j ≠ i from h' ▸ h] using
      (measurable_snd.snd : Measurable fun p : (Rest i j → ℝ) × (ℝ × ℝ) ↦ p.2.2)
  simp only [joinPair, h, h', ↓reduceDIte]
  exact (measurable_pi_apply _).comp measurable_fst

private theorem join_law (hij : i ≠ j) :
    ((Measure.infinitePi fun _ : Rest i j ↦ ρ).prod (ρ.prod ρ)).map (joinPair i j) =
      Measure.infinitePi (fun _ : I ↦ ρ) := by
  let A := {k : I | k ≠ i ∧ k ≠ j}
  let B : Set I := {i,j}
  have hd : Disjoint A B := by simp [A,B,Set.disjoint_left]
  let r (x : I → ℝ) := (A.domRestrict x,(x i,x j))
  have hr : Measurable r := (Set.measurable_restrict A).prodMk
    ((measurable_pi_apply i).prodMk (measurable_pi_apply j))
  have h₁ := TauCeti.Probability.indepFun_domRestrict_infinitePi (fun _ : I ↦ ρ) hd
  let g (x : B → ℝ) := (x ⟨i,by simp [B]⟩,x ⟨j,by simp [B]⟩)
  have hg : Measurable g := (measurable_pi_apply _).prodMk (measurable_pi_apply _)
  have hind := h₁.comp measurable_id hg
  have hprod := hind.map_prod_eq_prod_map_map (Set.measurable_restrict A).aemeasurable
    ((measurable_pi_apply i).prodMk (measurable_pi_apply j)).aemeasurable
  let P := Measure.infinitePi (fun _ : I ↦ ρ)
  change P.map r = (P.map (fun x ↦ A.domRestrict x)).prod (P.map (fun x ↦ (x i, x j))) at hprod
  unfold P at hprod
  rw [Measure.infinitePi_map_restrict', Measure.infinitePi_map_eval_prod hij] at hprod
  change P.map r = (Measure.infinitePi fun _ : Rest i j ↦ ρ).prod (ρ.prod ρ) at hprod
  rw [← hprod,Measure.map_map (join_measurable i j) hr]
  have h : joinPair i j ∘ r = id := by
    funext x k
    by_cases hi : k = i
    · subst k; simp [joinPair,r]
    by_cases hj : k = j
    · subst k; simp [joinPair,r,hij.symm]
    simp [joinPair,r,hi,hj]
  rw [h,Measure.map_id]

private theorem move_join (hij : i ≠ j) (w : Rest i j → ℝ) (b t u : ℝ) :
    move i j (joinPair i j (w,(t,b-t))) (u-t) = joinPair i j (w,(u,b-u)) := by
  funext k
  by_cases hi : k = i
  · subst k; simp [move,joinPair]
  by_cases hj : k = j
  · subst k; simp [move,joinPair,hij.symm]
  simp [move,joinPair,hi,hj]

/-- A pair of independent absolutely continuous coordinates may be moved
against each other. A null set on every admissible line is globally null. -/
theorem transfer_pair (hij : i ≠ j) (hac : ρ ≪ volume)
    {G : Set (I → ℝ)} (hG : MeasurableSet G)
    (hg : ∀ᵐ x ∂Measure.infinitePi (fun _ : I ↦ ρ), x ∈ G)
    (S : Set (I → ℝ)) (hS : MeasurableSet S)
    (h : ∀ x ∈ G, ∀ᵐ t : ℝ ∂volume, move i j x t ∈ G → move i j x t ∈ S) :
    ∀ᵐ x ∂Measure.infinitePi (fun _ : I ↦ ρ), x ∈ S := by
  let E := Gᶜ ∪ S
  have hE : MeasurableSet E := hG.compl.union hS
  have hline (w : Rest i j → ℝ) (b : ℝ) :
      ∀ᵐ u : ℝ ∂volume, joinPair i j (w,(u,b-u)) ∈ E := by
    by_cases hw : ∃ t : ℝ, joinPair i j (w,(t,b-t)) ∈ G
    · obtain ⟨t,ht⟩ := hw
      have hm := (measurePreserving_add_right (volume : Measure ℝ) (-t)).quasiMeasurePreserving
      filter_upwards [hm.ae (h _ ht)] with u hu
      change move i j (joinPair i j (w,(t,b-t))) (u + -t) ∈ G →
        move i j (joinPair i j (w,(t,b-t))) (u + -t) ∈ S at hu
      rw [← sub_eq_add_neg, move_join hij] at hu
      exact or_iff_not_imp_left.mpr fun hh ↦ hu (not_not.mp hh)
    exact ae_of_all _ fun u ↦ Or.inl fun hh ↦ hw ⟨u,hh⟩
  have hpair (w : Rest i j → ℝ) : ∀ᵐ z ∂ρ.prod ρ, joinPair i j (w,z) ∈ E := by
    let f (z : ℝ × ℝ) := joinPair i j (w,(z.2,z.1-z.2))
    have hf : Measurable f := (join_measurable i j).comp
      (measurable_const.prodMk (measurable_snd.prodMk (measurable_fst.sub measurable_snd)))
    have ha : ∀ᵐ z ∂(volume : Measure ℝ).prod volume, f z ∈ E := by
      apply (Measure.ae_prod_iff_ae_ae (hE.preimage hf)).mpr
      exact ae_of_all _ (hline w)
    have hs : MeasurePreserving (fun z : ℝ × ℝ ↦ (z.1 + z.2,z.1))
        ((volume : Measure ℝ).prod volume) (volume.prod volume) :=
      (Measure.measurePreserving_swap (μ := (volume : Measure ℝ)) (ν := volume)).comp
        (measurePreserving_prod_add (volume : Measure ℝ) volume)
    filter_upwards [(hac.prod hac).ae_le (hs.quasiMeasurePreserving.ae ha)] with z hz
    change joinPair i j (w,(z.1,z.1 + z.2 - z.1)) ∈ E at hz
    rwa [add_sub_cancel_left] at hz
  have hrest : ∀ᵐ x ∂Measure.infinitePi (fun _ : I ↦ ρ), x ∈ E := by
    rw [← join_law hij]
    apply (ae_map_iff (join_measurable i j).aemeasurable hE).mpr
    apply (Measure.ae_prod_iff_ae_ae (hE.preimage (join_measurable i j))).mpr
    exact ae_of_all _ hpair
  filter_upwards [hrest,hg] with x hx hxG using Or.resolve_left hx (fun hc ↦ hc hxG)

/-- The line used to move one arrival in an absolutely continuous spacing
sample. On a multi-edge experiment take the index type to be `J × ℕ`. -/
noncomputable def pairLine (hij : i ≠ j) (hac : ρ ≪ volume)
    {G : Set (I → ℝ)} (hG : MeasurableSet G)
    (hg : ∀ᵐ x ∂Measure.infinitePi (fun _ : I ↦ ρ), x ∈ G)
    (ho : ∀ x ∈ G, IsOpen {t | move i j x t ∈ G}) :
    Line (Measure.infinitePi (fun _ : I ↦ ρ)) where
  shift := move i j
  measurable_shift := by
    intro t
    apply Measurable.of_eval
    intro k
    simp only [move]
    split_ifs <;> fun_prop
  zero_shift := by
    intro x
    funext k
    by_cases he : k = i
    · subst k; simp [move]
    by_cases he' : k = j
    · subst k; simp [move,hij.symm]
    simp [move,he,he']
  add_shift := by
    intro x s t
    funext k
    by_cases he : k = i
    · subst k; simp [move, add_assoc]
    by_cases he' : k = j
    · subst k; simp [move, hij.symm, sub_sub]
    simp [move, he, he']
  good := G
  open_fiber := ho
  transfer := transfer_pair hij hac hG hg

/-- The perturbation of a finite partial sum depends only on whether the
two spacings belong to the sum. -/
theorem sum_move (hij : i ≠ j) (x : I → ℝ) (t : ℝ) (s : Finset I) :
    ∑ k ∈ s, move i j x t k = (∑ k ∈ s, x k) +
      (if i ∈ s then t else 0) - (if j ∈ s then t else 0) := by
  have he (k : I) : move i j x t k =
      x k + (if i = k then t else 0) - (if j = k then t else 0) := by
    by_cases hi : k = i
    · subst k; simp [move,hij.symm]
    by_cases hj : k = j
    · subst k; simp [move,hij,hij.symm]
    simp [move,hi,hj,Ne.symm hi, Ne.symm hj]
  simp_rw [he]
  rw [Finset.sum_sub_distrib,Finset.sum_add_distrib]
  simp

/-- With zero-based spacing indices, changing two consecutive spacings
moves exactly the arrival whose final spacing is the first of the two. -/
theorem arrival_move (x : ℕ → ℝ) (t : ℝ) (n m : ℕ) :
    ∑ k ∈ Finset.range (m+1), move n (n+1) x t k =
      (∑ k ∈ Finset.range (m+1), x k) + (if n = m then t else 0) := by
  rw [sum_move (Nat.ne_of_lt (Nat.lt_succ_self n))]
  simp only [Finset.mem_range]
  split_ifs <;> first | omega | simp

/-- Moving an arrival on one edge leaves all the other edges fixed. -/
theorem arrival_move_edges (x : I × ℕ → ℝ) (t : ℝ) (n m : ℕ) (a b : I) :
    ∑ k ∈ Finset.range (m+1), move (a,n) (a,n+1) x t (b,k) =
      (∑ k ∈ Finset.range (m+1), x (b,k)) + (if a = b ∧ n = m then t else 0) := by
  by_cases hab : a = b
  · subst b
    simpa [move] using arrival_move (fun k ↦ x (a,k)) t n m
  · simp [move, hab, Ne.symm hab]

omit [DecidableEq I] in
/-- The exact one-mark change in a gain penalized by a summable series.
The index may contain both edge and rank. -/
theorem gain_change (C : ℝ) (i : I) {f g : I → ℝ} (hf : Summable f) (hg : Summable g)
    (he : ∀ k, k ≠ i → g k = f k) :
    C - ∑' k, g k = C - ∑' k, f k + f i - g i := by
  classical
  have htail : (fun k ↦ if k = i then (0 : ℝ) else g k) =
      (fun k ↦ if k = i then (0 : ℝ) else f k) := by
    funext k
    by_cases h : k = i
    · simp [h]
    simp [h, he k h]
  rw [hg.tsum_eq_add_tsum_ite i, hf.tsum_eq_add_tsum_ite i, htail]
  ring

/-- Apply the change formula to one edge, with displacement and width
already absorbed into the penalty function. -/
theorem arrival_gain_change (x : ℕ → ℝ) (u : ℝ) (n : ℕ) (ψ : ℝ → ℝ) (C : ℝ)
    (hf : Summable (fun m : ℕ ↦ ψ (∑ k ∈ Finset.range (m+1), x k)))
    (hg : Summable (fun m : ℕ ↦ ψ (∑ k ∈ Finset.range (m+1), move n (n+1) x u k))) :
    C - ∑' m : ℕ, ψ (∑ k ∈ Finset.range (m+1), move n (n+1) x u k) =
      C - ∑' m : ℕ, ψ (∑ k ∈ Finset.range (m+1), x k) +
      ψ (∑ k ∈ Finset.range (n+1), x k) - ψ ((∑ k ∈ Finset.range (n+1), x k) + u) := by
  have h := gain_change C n hf hg (fun m hm ↦ by simp [arrival_move, Ne.symm hm])
  simpa only [arrival_move x u n n, ↓reduceIte] using h

end Asymptotics.SmoothingUnique
