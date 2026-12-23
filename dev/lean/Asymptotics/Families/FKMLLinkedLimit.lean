module

public import Asymptotics.Edge.PoissonContrast
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The linked fractional FKML experiment at equal shapes

The scalar coordinate z is the normalized outward shift of the right endpoint.
When both shapes are fixed and equal, location alone imposes left shift −z
and scale alone imposes left shift z. The optimized log gain is strictly between
zero and the sum of the two unconstrained endpoint gains almost surely.

## Deviations
This is a theorem about the limiting experiment. Convergence of the
sample likelihood on the linked line is separate.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory Filter Topology Asymptotics.Endpoint
open Asymptotics.Edge Asymptotics.Edge.PoissonPair
namespace Asymptotics.FKMLLinked

attribute [local instance] poissonLaw_probability

variable {α c : ℝ}

abbrev Paths := PoissonSpace × PoissonSpace

def law (α : ℝ) : Measure Paths := (poissonLaw α).prod (poissonLaw α)

def gain (α c : ℝ) (p : Paths) : ℝ :=
  logLik α α c p.1 p.2 (root α α c p)

def freeGain (α : ℝ) (p : Paths) : ℝ :=
  poissonLogLimit α p.1 (poissonRoot α p.1) +
    poissonLogLimit α p.2 (poissonRoot α p.2)

theorem path_max {x y : PoissonSpace}
    (hx : PoissonContrast α x) (hy : PoissonContrast α y) (hc : c ≠ 0) :
    ∃! z, z ∈ domain α α c x y ∧ IsMaxOn (logLik α α c x y) (domain α α c x y) z := by
  refine ⟨root α α c (x,y), ⟨root_mem hx hy hc, ?_⟩, ?_⟩
  · intro v hv
    by_cases h : v = root α α c (x,y)
    · rw [h]
      exact le_rfl
    exact (strict_max hx hy hc hv h).le
  · intro v hv
    by_contra h
    exact (strict_max hx hy hc hv.1 h).not_ge (hv.2 (root_mem hx hy hc))

private theorem paths_ae (hα : 1 < α) (ha : α < 2) :
    ∀ᵐ p ∂law α, PoissonContrast α p.1 ∧ PoissonContrast α p.2 := by
  unfold law
  exact (Measure.quasiMeasurePreserving_fst.ae (poissonContrast_ae hα ha)).and
    (Measure.quasiMeasurePreserving_snd.ae (poissonContrast_ae hα ha))

theorem unique_ae (hα : 1 < α) (ha : α < 2) (hc : c ≠ 0) :
    ∀ᵐ p ∂law α, ∃! z, z ∈ domain α α c p.1 p.2 ∧
      IsMaxOn (logLik α α c p.1 p.2) (domain α α c p.1 p.2) z := by
  filter_upwards [paths_ae hα ha] with p hp using path_max hp.1 hp.2 hc

private theorem separate (hα : 1 < α) (ha : α < 2) (hc : c ≠ 0) :
    ∀ᵐ p ∂law α, c * poissonRoot α p.2 ≠ poissonRoot α p.1 := by
  unfold law
  apply (Measure.ae_prod_iff_ae_ae (measurableSet_eq_fun
    (((measurable_poissonRoot α).comp measurable_snd).const_mul c)
    ((measurable_poissonRoot α).comp measurable_fst)).compl).mpr
  filter_upwards with x
  let z := poissonRoot α x / c
  have hn : ∀ᵐ y ∂poissonLaw α, ¬(poissonFeasible α y z ∧ poissonScoreLimit α y z = 0) := by
    rw [ae_iff]
    simpa only [not_not] using poisson_score_no_atom hα ha z
  filter_upwards [poissonContrast_ae hα ha, hn] with y hy h
  intro he
  have he' : z = poissonRoot α y := (div_eq_iff hc).mpr (by rw [mul_comm]; exact he.symm)
  apply h
  rw [he']
  exact hy.root

theorem gain_bounds (hα : 1 < α) (ha : α < 2) (hc : c ≠ 0) :
    ∀ᵐ p ∂law α, 0 < gain α c p ∧ gain α c p < freeGain α p := by
  have h0 : ∀ᵐ p ∂law α, root α α c p ≠ 0 := root_no_atom hα ha hα ha hc 0
  have h1 : ∀ᵐ p ∂law α, ∀ v, poissonFeasible α p.1 v → v ≠ poissonRoot α p.1 →
      poissonLogLimit α p.1 v < poissonLogLimit α p.1 (poissonRoot α p.1) := by
    unfold law
    exact Measure.quasiMeasurePreserving_fst.ae
      ((poissonLog_argmax_ae hα ha).mono fun _ h ↦ h.2.2)
  have h2 : ∀ᵐ p ∂law α, ∀ v, poissonFeasible α p.2 v → v ≠ poissonRoot α p.2 →
      poissonLogLimit α p.2 v < poissonLogLimit α p.2 (poissonRoot α p.2) := by
    unfold law
    exact Measure.quasiMeasurePreserving_snd.ae
      ((poissonLog_argmax_ae hα ha).mono fun _ h ↦ h.2.2)
  filter_upwards [paths_ae hα ha, h0, h1, h2, separate hα ha hc] with p hp hn hl hr hs
  have hz : (0:ℝ) ∈ domain α α c p.1 p.2 := ⟨by simpa using hp.1.zero, hp.2.zero⟩
  have hm := root_mem hp.1 hp.2 hc
  constructor
  · have h := strict_max hp.1 hp.2 hc hz (Ne.symm hn)
    rw [show logLik α α c p.1 p.2 0 = 0 by simp [logLik,poissonLogLimit]] at h
    exact h
  · unfold gain logLik freeGain
    by_cases he : root α α c p = poissonRoot α p.2
    · rw [he]
      apply add_lt_add_left _ _
      exact hl _ (he ▸ hm.1) hs
    have hu := hr _ hm.2 he
    by_cases hf : c * root α α c p = poissonRoot α p.1
    · rw [hf]
      exact add_lt_add_right hu _
    exact add_lt_add (hl _ hm.1 hf) hu

private theorem cutoff (α : ℝ) (M : ℕ) {v : Paths → ℝ} {X : Paths → PoissonSpace}
    (hv : Measurable v) (hX : Measurable X) :
    Measurable (fun p ↦ poissonLog α (X p) M (v p)) := by
  unfold poissonLog
  apply Measurable.sub _ ((hv.const_mul α).mul_const _)
  apply Measurable.const_mul
  apply Finset.measurable_sum
  intro j _
  let f (p : ℕ × Paths) : ℝ :=
    ∑ i ∈ Finset.range p.1, Real.log (1 + v p.2 / location α (X p.2) j i)
  have hf : Measurable f := by
    apply measurable_from_prod_countable_right
    intro n
    dsimp [f]
    apply Finset.measurable_sum
    intro i _
    unfold location
    fun_prop
  exact hf.comp (((measurable_pi_apply j).comp hX).fst.prodMk measurable_id)

theorem peak_measurable (hα : 1 < α) (ha : α < 2) (hc : c ≠ 0) :
    AEMeasurable (fun p ↦ (root α α c p, gain α c p)) (law α) := by
  have hr := measurable_root α α c
  refine hr.aemeasurable.prodMk ?_
  apply aemeasurable_of_tendsto_metrizable_ae atTop (fun q : ℕ ↦
    ((cutoff α (2^q) (hr.const_mul c) measurable_fst).add
      (cutoff α (2^q) hr measurable_snd)).aemeasurable)
  unfold law
  filter_upwards [paths_ae hα ha,
    Measure.quasiMeasurePreserving_fst.ae (poissonLog_argmax_ae hα ha),
    Measure.quasiMeasurePreserving_snd.ae (poissonLog_argmax_ae hα ha)] with p hp hl hr'
  have h := root_mem hp.1 hp.2 hc
  exact (hl.1 _ h.1).add (hr'.1 _ h.2)

/-- Simultaneous existence, uniqueness and strict gain comparisons for
the two possible physical holds on the same pair of Poisson paths. -/
theorem equal_shapes {t : ℝ} (ht : t ∈ Ioo (1 / 2 : ℝ) 1) :
    ∀ᵐ p ∂law (1/t), ∀ c : ℝ, c = 1 ∨ c = -1 →
      (∃! z, z ∈ domain (1/t) (1/t) c p.1 p.2 ∧
        IsMaxOn (logLik (1/t) (1/t) c p.1 p.2) (domain (1/t) (1/t) c p.1 p.2) z) ∧
      0 < gain (1/t) c p ∧ gain (1/t) c p < freeGain (1/t) p := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hα := (one_lt_div ht0).mpr ht.2
  have ha : 1/t < 2 := (div_lt_iff₀ ht0).mpr (by linarith [ht.1])
  have hneg : (-1:ℝ) ≠ 0 := by norm_num
  filter_upwards [unique_ae hα ha one_ne_zero, unique_ae hα ha hneg,
    gain_bounds hα ha one_ne_zero, gain_bounds hα ha hneg] with p h1 h2 h3 h4
  rintro _ (rfl | rfl)
  · exact ⟨h1,h3⟩
  · exact ⟨h2,h4⟩

end Asymptotics.FKMLLinked
