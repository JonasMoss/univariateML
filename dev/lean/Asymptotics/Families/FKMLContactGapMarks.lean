module

public import Asymptotics.Families.FKMLContactGapCritical
public import Asymptotics.Families.FKMLJointMarks
import all Asymptotics.Families.FKMLJointMarks
import all Asymptotics.Families.FKMLTransitionWindow
import Mathlib.Tactic

set_option linter.style.header false

/-! # Opposite rare marks and the contact gap

Issue #142. The rare marks vanish on each fixed contact window eventually.
Only the regular score then contributes to the oscillation estimate.
-/

public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.Edge.Joint Asymptotics.FKMLJoint.Marks Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {r : ℝ}
  {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E] [CompleteSpace E]
  [SecondCountableTopology E] [MeasurableSpace E] [BorelSpace E] {Q : Measure E}
  [IsProbabilityMeasure Q]

theorem marks_joint {f : ℕ → ℝ → E} (hf : ∀ n, Measurable (f n))
    {W : ℕ → Set ℝ} (hW : ∀ n, MeasurableSet (W n))
    (hz : ∀ᶠ n in atTop, ∀ x ∉ W n, f n x = 0) {l : ℝ}
    (hw : Tendsto (fun n : ℕ ↦ (n:ℝ) * unitLaw.real (W n)) atTop (𝓝 l))
    (hd : ∀ t, ∀ᶠ n in atTop, ∀ x ∈ window r t n, x ∉ W n)
    (he : ∀ x, ∀ᶠ n in atTop, x ∉ W n) (hr : r ∈ Icc (-1:ℝ) 1)
    (hX : TendstoInDistribution (rows s f) atTop id (fun _ ↦ P) Q)
    {G : Type*} [NormedAddCommGroup G] [InnerProductSpace ℝ G] [FiniteDimensional ℝ G]
    [MeasurableSpace G] [BorelSpace G] {T : Measure G} [IsProbabilityMeasure T]
    {g : ℝ → G} (hg : Measurable g) (h2 : MemLp g 2 unitLaw)
    (hc : TendstoInDistribution (normalizedScore s g) atTop id (fun _ ↦ P) T) :
    TendstoInDistribution (fun n w ↦ (rows s f n w,spacing s r n w,normalizedScore s g n w))
      atTop id (fun _ ↦ P) (Q.prod (contactLaw.prod T)) := by
  let F (n : ℕ) (x : ℝ) := (f n x,(√(n:ℝ))⁻¹ • g x)
  have hm (n) : Measurable (F n) := (hf n).prodMk (hg.const_smul _)
  have eq : rows s F = fun n w ↦ (rows s f n w, normalizedScore s g n w) := by
    funext n w
    apply Prod.ext <;> simp only [rows,F,Prod.fst_sum,Prod.snd_sum,normalizedScore,Finset.smul_sum]
  have hZ := add_score s hf hW hz hw hX hg h2 hc
  rw [← eq] at hZ
  have ho (t : ℝ) (M : StrongDual ℝ (E × G)) :
      Tendsto (fun n : ℕ ↦ (n:ℝ) * ∫ x in window r t n,
        ‖phase (M (F n x)) - ∫ y, phase (M (F n y)) ∂unitLaw‖ ∂unitLaw) atTop (𝓝 0) := by
    let L : StrongDual ℝ G := M.comp (ContinuousLinearMap.inr ℝ E G)
    let a (n : ℕ) (x : ℝ) := L ((√(n:ℝ))⁻¹ • g x)
    have ha (n) : Measurable (a n) :=
      L.continuous.measurable.comp (hg.const_smul ((√(n:ℝ))⁻¹))
    have h (n) (x) (hx : f n x = 0) : phase (M (F n x)) - phase (a n x) = 0 := by
      unfold F; rw [hx]; exact sub_self _
    refine FKMLTransition.oscillation (measurable_window r t) (window_mass hr t)
      (fun n ↦ M.continuous.measurable.comp (hm n)) ha (tendsto_const_nhds (x:=(0:ℝ))) ?_ ?_ ?_
    · filter_upwards [hz,hd t] with n hn hd' x hx _
      rw [h n x (hn x (hd' x hx)),norm_zero]
    · intro x
      apply tendsto_const_nhds.congr'
      filter_upwards [hz,he x] with n hn hx
      exact (h n x (hn x hx)).symm
    obtain ⟨u,hu⟩ := (InnerProductSpace.toDual ℝ G).surjective L
    have heq (n : ℕ) (x : ℝ) : phase (a n x) = Threshold.scoreChar u g n x := by
      unfold a
      rw [← hu,InnerProductSpace.toDual_apply_apply,real_inner_comm]
      unfold phase Threshold.scoreChar
      rw [real_inner_smul_left,mul_comm]
    simp_rw [heq]
    exact scoreChar_oscillation hg h2 (window_mass hr t) u
  have h := gap_joint s hm hZ ho hr
  rw [eq] at h
  let swap (p : ℝ × E × G) := (p.2.1,p.1,p.2.2)
  have hs : Continuous swap := by unfold swap; fun_prop
  have hl := h.continuous_comp hs
  refine ⟨hl.forall_aemeasurable,aemeasurable_id,?_⟩
  refine Tendsto.mono_right hl.tendsto (le_of_eq ?_)
  congr 1
  apply Subtype.ext
  change Measure.map (swap ∘ id) _ = Measure.map id _
  rw [Function.comp_id,Measure.map_id,← Measure.prodAssoc_prod,Measure.map_map hs.measurable
    MeasurableEquiv.prodAssoc.measurable]
  have e : swap ∘ MeasurableEquiv.prodAssoc =
      MeasurableEquiv.prodAssoc ∘ Prod.map Prod.swap id := rfl
  rw [e,← Measure.map_map MeasurableEquiv.prodAssoc.measurable (measurable_swap.prodMap measurable_id),
    ← Measure.map_prod_map _ _ measurable_swap measurable_id,Measure.prod_swap,
    Measure.map_id,Measure.prodAssoc_prod]

end Asymptotics.FKMLContact
