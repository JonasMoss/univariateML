module

public import Asymptotics.Families.LeftEMGEdgeLaw

set_option linter.style.header false

/-!
# Measurability of separation between maximizing EMG reports

The hard decision is discrete. We parametrize the hard and smooth
components separately, then compare each pair of components. On each
pair the full maximizing comparison and the non-strict distance bound
are closed conditions. Their projection onto the data is σ-compact.

## Deviations

The event is for the clamped chart. It requires two maximizing reports
at distance at least ε and is empty whenever there is no maximizer.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory
namespace Asymptotics.LeftEMGEdgeDiameter
open LeftEMGEdgeWindow LeftEMGEdgeLaw LeftEMGEdgeSample LeftEMGEdgeRecovery
open Twopiece4GedProfilePath

/-- A countable collection of continuous parametrizations suffices for a
measurable test of separation between reports of maximizers. Neither
continuity across components nor uniqueness is required. -/
theorem separation_measurable
    {X A P Y I : Type*} [TopologicalSpace X] [T2Space X] [MeasurableSpace X]
    [OpensMeasurableSpace X] [SigmaCompactSpace X] [TopologicalSpace A]
    [SigmaCompactSpace A] [PseudoMetricSpace Y] [Countable I]
    {S : Set P} (u : I → A → P) (hu : ∀ i t, u i t ∈ S)
    (hs : ∀ p ∈ S, ∃ i t, u i t = p)
    {f : X → P → ℝ} {g : X → P → Y}
    (hf : ∀ i, Continuous (fun z : X × A ↦ f z.1 (u i z.2)))
    (hg : ∀ i, Continuous (fun z : X × A ↦ g z.1 (u i z.2))) (ε : ℝ) :
    MeasurableSet {x | ∃ p ∈ S, IsMaxOn (f x) S p ∧
      ∃ q ∈ S, IsMaxOn (f x) S q ∧ ε ≤ dist (g x p) (g x q)} := by
  let W (i j : I) := {z : X × A × A |
    IsMaxOn (f z.1) S (u i z.2.1) ∧ IsMaxOn (f z.1) S (u j z.2.2) ∧
      ε ≤ dist (g z.1 (u i z.2.1)) (g z.1 (u j z.2.2))}
  have hw (i : I) (v : X × A × A → A) (hv : Continuous v) :
      IsClosed {z : X × A × A | IsMaxOn (f z.1) S (u i (v z))} := by
    simp only [isMaxOn_iff, ofPred_forall]
    refine isClosed_iInter fun p ↦ isClosed_iInter fun hp ↦ ?_
    obtain ⟨j,t,rfl⟩ := hs p hp
    exact isClosed_le ((hf j).comp (continuous_fst.prodMk (continuous_const (y := t))))
      ((hf i).comp (continuous_fst.prodMk hv))
  have hW (i j : I) : IsClosed (W i j) := by
    unfold W
    rw [ofPred_and, ofPred_and]
    exact (hw i _ continuous_snd.fst).inter ((hw j _ continuous_snd.snd).inter
      (isClosed_le continuous_const
        (((hg i).comp (continuous_fst.prodMk continuous_snd.fst)).dist
          ((hg j).comp (continuous_fst.prodMk continuous_snd.snd)))))
  have hproj (i j : I) : MeasurableSet (Prod.fst '' W i j) := by
    have hσ := isSigmaCompact_univ.of_isClosed_subset (hW i j) (subset_univ _)
    obtain ⟨K,hK,he⟩ := hσ.image continuous_fst
    rw [← he]
    exact MeasurableSet.iUnion fun k ↦ (hK k).isClosed.measurableSet
  have hset : {x | ∃ p ∈ S, IsMaxOn (f x) S p ∧
      ∃ q ∈ S, IsMaxOn (f x) S q ∧ ε ≤ dist (g x p) (g x q)} =
      ⋃ i, ⋃ j, Prod.fst '' W i j := by
    ext x
    simp only [mem_ofPred_eq, mem_iUnion]
    constructor
    · rintro ⟨p,hp,hp',q,hq,hq',hd⟩
      obtain ⟨i,a,rfl⟩ := hs p hp
      obtain ⟨j,b,rfl⟩ := hs q hq
      exact ⟨i,j,(x,a,b),⟨hp',hq',hd⟩,rfl⟩
    · rintro ⟨i,j,⟨x,a,b⟩,⟨hp,hq,hd⟩,rfl⟩
      exact ⟨_,hu i a,hp,_,hu j b,hq,hd⟩
  rw [hset]
  exact MeasurableSet.iUnion fun i ↦ MeasurableSet.iUnion (hproj i)

variable {n : ℕ}

noncomputable def out (e c : ℝ) {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) (p : Point) :=
  report n (n * c * (first hn y - e)) (max (19 / 20) (mean c hn y)) p
    (objective c hn y p)

def bad (e c ε : ℝ) {n : ℕ} (hn : 0 < n) : Set (Fin n → ℝ) :=
  {y | ∃ p ∈ insert 0 (chart n), IsMaxOn (objective c hn y) (insert 0 (chart n)) p ∧
    ∃ q ∈ insert 0 (chart n), IsMaxOn (objective c hn y) (insert 0 (chart n)) q ∧
      ε ≤ dist (out e c hn y p) (out e c hn y q)}

theorem bad_perm (e c ε : ℝ) {n : ℕ} (hn : 0 < n) (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) :
    y ∘ σ ∈ bad e c ε hn ↔ y ∈ bad e c ε hn := by
  simp only [bad,mem_ofPred_eq,out,first_perm,mean_perm,objective_perm]

/-- One copy of the chart for each possible hard decision. -/
private def branch (b : Bool) (p : chart n) : Point := if b then 0 else p.val

private theorem branch_mem (b : Bool) (p : chart n) :
    branch b p ∈ insert (0 : Point) (chart n) := by
  cases b
  · exact mem_insert_of_mem _ p.property
  · exact mem_insert _ _

private theorem branch_le (b : Bool) (p : chart n) :
    (branch b p).1 ≤ (n : ℝ) / 40 := by
  cases b
  · exact p.property.2
  · change (0 : ℝ) ≤ n / 40
    positivity

private theorem branch_decision (b : Bool) (p : chart n) :
    (if branch b p = 0 then (1 : ℝ) else 0) = if b then 1 else 0 := by
  have h : p.val ≠ 0 := fun h ↦ p.property.1.ne' (congrArg Prod.snd h)
  cases b <;> simp [branch,h]

private theorem branch_cont (b : Bool) : Continuous (branch (n := n) b) := by
  cases b
  · exact continuous_subtype_val
  · exact continuous_const

private theorem objective_cont (c : ℝ) (hn : 0 < n) (b : Bool) :
    Continuous (fun z : (Fin n → ℝ) × chart n ↦ objective c hn z.1 (branch b z.2)) := by
  cases b
  · have he (z : (Fin n → ℝ) × chart n) :
        objective c hn z.1 (branch false z.2) = trial c hn z.1 z.2.val :=
      ite_eq_left z.2.property.1
    simp_rw [he]
    exact (trial_continuous c hn).comp_continuous
      (f := fun z : (Fin n → ℝ) × chart n ↦ (z.1,z.2.val))
      (continuous_fst.prodMk (continuous_subtype_val.comp continuous_snd))
      (fun z ↦ ⟨mem_univ _, z.2.property⟩)
  · simp only [objective,branch,ite_true,Prod.snd_zero,lt_self_iff_false,ite_false]
    exact continuous_const

private theorem report_cont {X : Type*} [TopologicalSpace X] (hn : 0 < n)
    {y m g : X → ℝ} {p : X → Point} (hy : Continuous y) (hm : Continuous m)
    (hg : Continuous g) (hp : Continuous p)
    (hd : Continuous (fun z ↦ if p z = 0 then (1 : ℝ) else 0))
    (hml : ∀ z, 19 / 20 ≤ m z) (hpl : ∀ z, (p z).1 ≤ n / 40) :
    Continuous (fun z ↦ report n (y z) (m z) (p z) (g z)) := by
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have hm' (z : X) : 0 < m z := by linarith only [hml z]
  have hD (z : X) : 0 < m z - (p z).1 / n +
      sqrt ((m z - (p z).1 / n) ^ 2 + 4 * ((p z).2 / n) ^ 2) := by
    have ha : (p z).1 / n ≤ 1 / 40 :=
      (div_le_iff₀ hN).mpr (by linarith only [hpl z])
    have hu : 0 < m z - (p z).1 / n := by linarith only [ha,hml z]
    positivity
  simp only [report,offset,rate,bulk]
  fun_prop (disch := intro z; first | exact (hm' z).ne' |
    exact (inv_pos.mpr (hm' z)).ne' | exact (hD z).ne' | positivity)

private theorem out_cont (e c : ℝ) (hn : 0 < n) (b : Bool) :
    Continuous (fun z : (Fin n → ℝ) × chart n ↦ out e c hn z.1 (branch b z.2)) := by
  apply report_cont hn
    (y := fun z : (Fin n → ℝ) × chart n ↦ n * c * (first hn z.1 - e))
    (m := fun z ↦ max (19 / 20) (mean c hn z.1))
    (g := fun z ↦ objective c hn z.1 (branch b z.2))
    (p := fun z ↦ branch b z.2)
  · exact continuous_const.mul (((first_continuous hn).comp continuous_fst).sub continuous_const)
  · exact continuous_const.max ((mean_continuous c hn).comp continuous_fst)
  · exact objective_cont c hn b
  · exact (branch_cont b).comp continuous_snd
  · simp only [branch_decision]
    exact continuous_const
  · exact fun _ ↦ le_max_left _ _
  · exact fun z ↦ branch_le b z.2

theorem bad_measurable (e c ε : ℝ) {n : ℕ} (hn : 0 < n) :
    MeasurableSet (bad e c ε hn) := by
  let _ : SigmaCompactSpace (chart n) := isSigmaCompact_iff_sigmaCompactSpace.mp (chart_sigma n)
  have hs (p : Point) (hp : p ∈ insert (0 : Point) (chart n)) :
      ∃ b : Bool, ∃ t : chart n, branch b t = p := by
    rcases hp with rfl | hp
    · have h₀ : (0,1) ∈ chart n := ⟨zero_lt_one, by change (0 : ℝ) ≤ n / 40; positivity⟩
      exact ⟨true, ⟨_,h₀⟩,rfl⟩
    · exact ⟨false,⟨_,hp⟩,rfl⟩
  exact separation_measurable (branch (n := n)) branch_mem hs
    (f := objective c hn) (g := out e c hn) (objective_cont c hn) (out_cont e c hn) ε

#print axioms bad_measurable
#print axioms bad_perm

end Asymptotics.LeftEMGEdgeDiameter
