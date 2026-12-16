module

public import Asymptotics.Families.EdgeFreeField
public import Asymptotics.Families.EdgeFreeLimit
public import Asymptotics.Families.EdgeFreeHard
public import Asymptotics.Families.EdgeClockLaw

set_option linter.style.header false

/-! # Joint scale and shape experiment at contact

On two compact sets of trials, compare the free-shape likelihood at
positive widths to the likelihood evaluated at the first admissible
contact. Both limiting paths use one exponential clock and one independent
Gaussian score. Keeping the capped first depth permits reporting the
location of a hard winner.

## Deviations

Positive widths are bounded away from zero on each fixed compact set.
There is no localization or selection assertion for global fits here.
The ambient shape is positive. Further restrictions belong to the
choice of the two trial spaces.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology
namespace Asymptotics.ThinEdge
open HalfFacePathLaw HalfPoissonFiniteLaw

local notation "E" => JointParam
local notation "op" => Matrix.toEuclideanCLM (n := Fin 2) (𝕜 := ℝ)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {T U : Type*} [MetricSpace T] [MetricSpace U] [CompactSpace T] [CompactSpace U]
  {D A : T → ℝ} {L φ : ℝ → ℝ → ℝ} {N : ℝ → ℝ} {c v R : ℝ}
  {f : ℝ → E} {J : Matrix (Fin 2) (Fin 2) ℝ}

def FreeLimit (h : Family L c v) (s : IIDSample P (halfLaw (L v) c))
    (hN : ContinuousOn N (Ioi 0)) (hφ : ContinuousOn (Function.uncurry φ) (Ioi 0 ×ˢ Ici 0))
    (J : Matrix (Fin 2) (Fin 2) ℝ) (R : ℝ) (η : C(T, E)) (κ : C(U, E))
    (hD : Continuous D) (hA : Continuous A) (ha : ∀ t, 0 < A t) : Prop :=
  let g := crossingMark c h.joint hD hA continuous_const ha (fun _ ↦ h.shape)
  TendstoInDistribution
    (fun n ω ↦ (capDepth s c R n ω, freePath s h hN hφ η hD hA ha n ω,
      freeHardPath s h hN hφ R κ n ω)) atTop
    (fun p ↦ freeField (c * R) J η κ hD hA (clockMarks c (augment c R g) p.1, p.2))
    (fun _ ↦ P) (spacingLaw.prod (multivariateGaussian 0 J))

theorem Family.free_both (h : Family L c v) (s : IIDSample P (halfLaw (L v) c))
    (hN : ContinuousOn N (Ioi 0)) (hφ : ContinuousOn (Function.uncurry φ) (Ioi 0 ×ˢ Ici 0))
    (hφm : Measurable (φ v)) (hb : JointExpansion s N φ v c f (op J))
    (hs : ScoreMoments (halfLaw (L v) c) f J) (hR : 0 < R)
    (η : C(T, E)) (κ : C(U, E)) (hD : Continuous D) (hA : Continuous A)
    (ha : ∀ t, 0 < A t) (hcap : ∀ t, D t ≤ c * R) :
    FreeLimit h s hN hφ J R η κ hD hA ha := by
  let g := crossingMark c h.joint hD hA continuous_const ha (fun _ ↦ h.shape)
  have hg : Continuous g := crossingMark_cont c h.joint hD hA continuous_const ha
    (fun _ ↦ h.shape)
  have hz : ∀ x, R < x → g x = 0 :=
    fun _ hx ↦ crossingMark_zero h.joint hD hA continuous_const ha
      (fun _ ↦ h.shape) h.peak h.zero hcap hx
  let G := augment c R g
  let Q := multivariateGaussian 0 J
  let Z := freeField (c * R) J η κ hD hA
  let _ := compound_probability (c := c) hR (augment_cont c R hg).measurable
  have hm := clockMarks_law h.peak hR (augment_cont c R hg) (augment_zero h.peak hR hz)
  have hp : HasLaw (Prod.map (clockMarks c G) id) ((compound c R G).prod Q)
      (spacingLaw.prod Q) := by
    refine ⟨hm.aemeasurable.prodMap aemeasurable_id, ?_⟩
    rw [← Measure.map_prod_map_of_aemeasurable _ _ hm.aemeasurable aemeasurable_id,
      hm.map_eq, Measure.map_id]
  have hw := h.free_field_limit s hs hR η κ hD hA ha hcap
  have hl : HasLaw Z (((compound c R G).prod Q).map Z) ((compound c R G).prod Q) :=
    ⟨hw.aemeasurable_limit, rfl⟩
  have hc := hl.comp hp
  have he := paired_error (h.free_error s hN hφ hφm hb hs hR η hD hA ha hcap)
    (freeHardPath_error s h hN hφ R κ hR hb hφm hs.measurable_score)
  have hy (n : ℕ) := (capDepth_meas s c R n).prodMk
    ((freePath_meas s h hN hφ η hD hA ha hφm n).prodMk
      (freeHardPath_meas s h hN hφ R κ hφm n))
  have ht := tendstoInDistribution_of_tendstoInMeasure_sub _ _ hw (by
    apply he.congr _ (EventuallyEq.rfl)
    intro n
    filter_upwards with ω
    exact Prod.ext (sub_self _).symm rfl
    ) hy
  refine ⟨ht.forall_aemeasurable, hc.aemeasurable, ?_⟩
  convert ht.tendsto using 1
  exact congrArg _ (Subtype.ext hc.map_eq)

end Asymptotics.ThinEdge
