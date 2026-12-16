module

public import Asymptotics.Families.EdgeMomentLimit
public import Asymptotics.Families.EdgeMomentScale

set_option linter.style.header false

/-! # Recovering the broad scale at rate n

With mean and shape held the ordinary root-n scale coordinate vanishes.
The finer fluctuation is a linear functional of the two edge coordinates.
The joint report depends only on the Poisson spacings.

## Deviations

The scale in this report is the oriented broad width. It is distinct
from the standard deviation parameter of the public family.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {L : ℝ → ℝ → ℝ} {φ f : ℝ → ℝ} {c H v I : ℝ}
    {s : IIDSample P (halfLaw (L v) c)} {D A r : ℕ → Ω → ℝ}
    {b : ℕ → ℝ → ℝ → ℝ} {e : ℕ → ℝ}

variable {a : (ℕ → ℝ) → Option (ℝ × ℝ)}

noncomputable def meanSample {ν : Measure ℝ} (s : IIDSample P ν) (l φ : ℝ → ℝ) (c : ℝ)
    (D A r : ℕ → Ω → ℝ) (n : ℕ) (ω : Ω) :=
  (fullSample s l φ c D A r n ω, (n : ℝ) * (exp (r n ω / sqrt n) - 1))

noncomputable def meanResult (l : ℝ → ℝ) (c H : ℝ)
    (a : (ℕ → ℝ) → Option (ℝ × ℝ)) (w : ℕ → ℝ) :=
  (momentResult l a (w, 0), edgeWidth (a w) - edgeJoin (clock w) (a w) / (c * H))

theorem MomentFit.mean_limit (fit : MomentFit s (L v) φ c (meanScale c H) D A r)
    (h : Family L c v) (ha : Measurable a)
    (ht : TendstoInDistribution (fullSample s (L v) φ c D A r) atTop
      (momentResult (L v) a) (fun _ ↦ P) (limitLaw I)) :
    TendstoInDistribution (meanSample s (L v) φ c D A r) atTop
      (meanResult (L v) c H a) (fun _ ↦ P) spacingLaw := by
  let g := fun p : (ℝ × ℝ × ℝ × ℝ) × ℝ × ℝ ↦ (p, p.1.2.1 - p.1.1 / (c * H))
  have hg : Continuous g := by unfold g; fun_prop
  have hm : Measurable (meanResult (L v) c H a) :=
    hg.measurable.comp ((h.momentResult_meas (edgeResult_meas ha I)).comp
      (measurable_id.prodMk measurable_const))
  have hu : TendstoInDistribution (fun n ↦ g ∘ fullSample s (L v) φ c D A r n)
      atTop (meanResult (L v) c H a) (fun _ ↦ P) spacingLaw := by
    have hw := ht.continuous_comp hg
    refine ⟨hw.forall_aemeasurable, hm.aemeasurable, ?_⟩
    convert hw.tendsto using 1
    apply congrArg
    apply Subtype.ext
    change spacingLaw.map (meanResult (L v) c H a) =
      (spacingLaw.prod (multivariateGaussian 0 (scalarInfo I))).map
        (meanResult (L v) c H a ∘ Prod.fst)
    rw [← Measure.map_map hm measurable_fst, Measure.map_fst_prod, measure_univ, one_smul]
  refine tendstoInDistribution_of_tendstoInMeasure_sub _ _ hu ?_ ?_
  · rw [tendstoInMeasure_iff_norm]
    intro ε hε
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds fit.exact
      (Eventually.of_forall fun _ ↦ bot_le) ?_
    filter_upwards [eventually_gt_atTop 0] with n hn
    apply measure_mono
    intro ω hbad hex
    have heq : meanSample s (L v) φ c D A r n ω =
        (g ∘ fullSample s (L v) φ c D A r n) ω := by
      refine Prod.ext rfl ?_
      change (n : ℝ) * (exp (r n ω / sqrt n) - 1) = A n ω - D n ω / (c * H)
      rw [hex.2.1, meanScale_displacement c H hn]
    simp [heq, hε.not_ge] at hbad
  · intro n
    have hr := (fit.meas n).snd.snd
    exact (ht.forall_aemeasurable n).prodMk (by fun_prop)

end Asymptotics.ThinEdge
