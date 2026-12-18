module

public import Asymptotics.Convex.Argmin
public import Asymptotics.Basic.ClosedGraphTransfer
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Concave maxima under sequential likelihood expansions

A limit criterion need only be evaluated along convergent sequences in a
fixed constraint set. The sample domains may vary. Only the limiting
maximizer must eventually be feasible. A diagonal transfer lets the
accuracy and size of the tested window vary with the sample size.

## Deviations

The parameter space has compact spheres. Estimates and gains must be
almost everywhere measurable. Failure events may use outer probability.
-/

public section
open MeasureTheory Filter Topology Set ProbabilityTheory
namespace Asymptotics.MovingPeak

theorem maximize {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E] [ProperSpace E]
    {D : ℕ → Set E} {S : Set E} {f : ℕ → E → ℝ} {F : E → ℝ}
    {a : ℕ → E} {b : E} (hs : IsClosed S) (hb : b ∈ S)
    (hu : ∀ x ∈ S, x ≠ b → F x < F b)
    (hc : ∀ᶠ n in atTop, ConcaveOn ℝ (D n) (f n) ∧ D n ⊆ S ∧
      a n ∈ D n ∧ IsMaxOn (f n) (D n) (a n) ∧ b ∈ D n)
    (ht : ∀ (v : ℕ → ℕ) (x : ℕ → E) (y : E), Tendsto v atTop atTop →
      Tendsto x atTop (𝓝 y) → (∀ᶠ j in atTop, x j ∈ S) →
      Tendsto (fun j ↦ f (v j) (x j)) atTop (𝓝 (F y))) :
    Tendsto a atTop (𝓝 b) ∧ Tendsto (fun n ↦ f n (a n)) atTop (𝓝 (F b)) := by
  have ha : Tendsto a atTop (𝓝 b) := by
    apply Metric.tendsto_nhds.mpr
    intro ε hε
    have gap : ∀ᶠ n in atTop, ∀ x ∈ Metric.sphere b ε, x ∈ S → f n x < f n b := by
      by_contra h
      have hf : ∃ᶠ n in atTop, ∃ x ∈ Metric.sphere b ε, x ∈ S ∧ f n b ≤ f n x := by
        intro he
        apply h
        filter_upwards [he] with n hn x hx hS using lt_of_not_ge (fun hge ↦ hn ⟨x,hx,hS,hge⟩)
      obtain ⟨u,hu',hh⟩ := extraction_of_frequently_atTop hf
      choose x hx hx' hge using hh
      obtain ⟨y,hy,v,hv,hy'⟩ := (isCompact_sphere b ε).tendsto_subseq hx
      have hm := hu'.tendsto_atTop.comp hv.tendsto_atTop
      have hs' : ∀ᶠ j in atTop, (x ∘ v) j ∈ S := .of_forall fun j ↦ hx' (v j)
      have hne : y ≠ b := by
        rintro rfl
        exact hε.ne (by simpa using Metric.mem_sphere.mp hy)
      exact (hu y (hs.mem_of_tendsto hy' hs') hne).not_ge
        (le_of_tendsto_of_tendsto (ht _ _ _ hm tendsto_const_nhds (.of_forall fun _ ↦ hb))
          (ht _ _ _ hm hy' hs') (.of_forall fun j ↦ hge (v j)))
    filter_upwards [hc,gap] with n hn hg
    obtain ⟨hcon,hsub,ham,hmax,hbm⟩ := hn
    exact dist_lt_of_min_on_of_sphere_lt hcon.neg hbm ham
      (fun _ hx ↦ neg_le_neg (hmax hx)) hε (fun x hx hd ↦ neg_lt_neg (hg x hx (hsub hd)))
  exact ⟨ha,ht id a b tendsto_id ha (hc.mono fun _ h ↦ h.2.1 h.2.2.1)⟩

theorem transfer {Ω Ω' E V : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} {Q : Measure Ω'} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
    [MetricSpace E] [MeasurableSpace E] [BorelSpace E]
    [MetricSpace V] [MeasurableSpace V] [BorelSpace V]
    {X : ℕ → Ω → E} {Z : Ω' → E} {a : ℕ → Ω → V} {b : E → V}
    {D : ℕ → ℕ → Ω → Prop}
    (hX : TendstoInDistribution X atTop Z (fun _ ↦ P) Q)
    (ha : ∀ n, AEMeasurable (a n) P) (hb : Continuous b)
    (hd : ∀ k, Tendsto (fun n ↦ P {ω | ¬ D k n ω}) atTop (𝓝 0))
    (hseq : ∀ (k u : ℕ → ℕ) (ω : ℕ → Ω) (z : E), Tendsto k atTop atTop →
      Tendsto u atTop atTop → (∀ j, D (k j) (u j) (ω j)) →
      Tendsto (fun j ↦ X (u j) (ω j)) atTop (𝓝 z) →
      Tendsto (fun j ↦ a (u j) (ω j)) atTop (𝓝 (b z))) :
    TendstoInDistribution a atTop (b ∘ Z) (fun _ ↦ P) Q := by
  refine ⟨ha,(hX.continuous_comp hb).aemeasurable_limit,tendsto_of_subseq_tendsto ?_⟩
  intro u hu
  let δ (j : ℕ) := ENNReal.ofReal (1 / ((j : ℝ) + 1))
  have hδ : Tendsto δ atTop (𝓝 0) := by
    simpa only [ENNReal.ofReal_zero] using
      (ENNReal.tendsto_ofReal (tendsto_one_div_add_atTop_nhds_zero_nat (𝕜 := ℝ)))
  have h (j : ℕ) : ∃ n ≥ j, P {ω | ¬ D j (u n) ω} < δ j :=
    ((eventually_ge_atTop j).and (((hd j).comp hu).eventually
      (gt_mem_nhds (show 0 < δ j from ENNReal.ofReal_pos.mpr (by positivity))))).exists
  choose v hv he using h
  have hv' := tendsto_atTop_mono hv tendsto_id
  have hm := hu.comp hv'
  have ht : TendstoInDistribution (X ∘ u ∘ v) atTop Z (fun _ ↦ P) Q :=
    ⟨fun _ ↦ hX.forall_aemeasurable _,hX.aemeasurable_limit,hX.tendsto.comp hm⟩
  have hd' : Tendsto (fun j ↦ P {ω | ¬ D j (u (v j)) ω}) atTop (𝓝 0) :=
    tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hδ
      (fun _ ↦ bot_le) (fun j ↦ (he j).le)
  refine ⟨v, (limit_of_successful_sequences (a := a ∘ u ∘ v) (b := b ∘ Z)
    (D := fun j ↦ D j (u (v j))) ht (fun _ ↦ ha _) (hX.continuous_comp hb).aemeasurable_limit
    hd' ?_).tendsto⟩
  exact ae_of_all _ fun z k ω hk ↦ hseq k (u ∘ v ∘ k) ω (Z z) hk (hm.comp hk)

end Asymptotics.MovingPeak
