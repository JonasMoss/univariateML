module

public import Asymptotics.Families.FKMLContactSpanShape
public import Asymptotics.Families.FKMLContactGapSpanJoint
public import Asymptotics.Families.FKMLContactLeftSpanRight
import Mathlib.Tactic

set_option linter.style.header false

/-! # Free location, scale and contact shape with a fast opposite side

The inward contact spacing, opposite shift and projected regular score
are independent in the limit. The two root-n location and scale errors
are multiples of the contact shape error.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLCritical Asymptotics.Face
open Asymptotics.Endpoint Asymptotics.Edge
namespace Asymptotics.FKMLContact

attribute [local instance] poissonLaw_probability
local notation "c" => (1/2:ℝ)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} {Q : ℕ → Ω → Chart}

theorem span_critical_close (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s c spanMask Q) :
    Tendsto (fun i ↦ profileRate c i.1*shift c (Q i.1 i.2) -
      reference (rightGaps s 1 c) i.1 i.2) (highProbability P) (𝓝 0) := by
  have ht : c ∈ Ico c 1 := ⟨le_rfl,by norm_num⟩
  have htight := boundedInProbability_of_limit ((reference_joint s).continuous_comp continuous_snd)
  rw [Metric.tendsto_nhds]
  intro ε hε
  apply highProbability_of_bounded (raw_tight s ht)
  intro B hB
  apply highProbability_of_bounded (span_shape_tight s ht hm h)
  intro R hR
  let k := min (1/4) (ε/128/(1+B))
  have hk : k ∈ Ioc (0:ℝ) (1/4) := ⟨by unfold k; positivity,min_le_left _ _⟩
  obtain ⟨D,hD,hc⟩ := span_compare s ht hm h (Z:=reference (rightGaps s 1 c)) htight hk
  have hs : k*(1+B) ≤ ε/128 := (le_div_iff₀ (by positivity : 0 < 1+B)).mp (min_le_right _ _)
  have hd := half_pos hε
  have hh := hc _ hd _ (show 0 < ε/2/4 by positivity) B hB (ε/64) (by positivity) (by linarith)
  have hl := (sqrt_div_profileRate ht).const_mul (D*R)
  rw [mul_zero] at hl
  filter_upwards [hh,free_critical s hd,highProbability_atTop P (profileRate_pos c),
    highProbability_atTop P (hl.eventually (ge_mem_nhds (by positivity : 0 < ε/64)))]
    with i hi hroot hr hl' hu hb
  rw [← mul_div_assoc,div_le_iff₀ hr] at hl'
  rw [norm_eq_abs,abs_mul,abs_of_nonneg (sqrt_nonneg _),abs_sub_comm] at hu
  have ha := mul_le_mul_of_nonneg_left
    ((mul_le_mul_of_nonneg_left (le_abs_self _) (sqrt_nonneg _)).trans hu)
    (show 0 ≤ D*√(i.1:ℝ) by positivity)
  rw [← mul_assoc, mul_assoc D,mul_self_sqrt (by positivity)] at ha
  have hh' := hi hb (ha.trans (by linarith only [hl']))
  simp only [profileRate,↓reduceIte] at hh' ⊢
  rw [Real.dist_eq,sub_zero,← show 2*(ε/2) = ε by ring]
  exact hh' hroot.1 hroot.2

theorem critical_span_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s c spanMask Q) :
    TendstoInDistribution (spanStat c Q) atTop (spanReport c ∘ spanProjection c)
      (fun _ ↦ P) (contactLaw.prod ((gaussianReal 0 1).prod
        (gaussianReal 0 (spanInfo c).toNNReal))) :=
  span_joint s ⟨le_rfl,by norm_num⟩ hm h (critical_span_joint s) (span_critical_close s hm h)
    (span_shape_close s ⟨le_rfl,by norm_num⟩ hm h)

theorem critical_span_right_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : RightFit s c spanMask Q) :
    TendstoInDistribution (rightSpanStat c Q) atTop (orientSpan ∘ spanReport c ∘ spanProjection c)
      (fun _ ↦ P) (contactLaw.prod ((gaussianReal 0 1).prod
        (gaussianReal 0 (spanInfo c).toNNReal))) :=
  orient_span_limit (critical_span_limit (orientedRight s)
    (FKMLTransition.reflected_measurable hm) ((right_iff s).mp h))

theorem fractional_span_limit (ht : t ∈ Ioo (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t spanMask Q) :
    TendstoInDistribution (spanStat t Q) atTop
      (spanReport t ∘ spanProjection t ∘ fun z : PoissonSpace × ℝ × ℝ ↦
        (z.2.1,poissonRoot (1/t) z.1,z.2.2)) (fun _ ↦ P)
      ((poissonLaw (1/t)).prod (contactLaw.prod (gaussianReal 0 (spanInfo t).toNNReal))) := by
  refine span_joint s ⟨ht.1.le,ht.2⟩ hm h (fractional_span_joint s ht) ?_
    (span_shape_close s ⟨ht.1.le,ht.2⟩ hm h)
  simp only [profileRate,ite_eq_right ht.1.ne']
  exact span_fractional_close s ht hm h

theorem fractional_span_right_limit (ht : t ∈ Ioo (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : RightFit s t spanMask Q) :
    TendstoInDistribution (rightSpanStat t Q) atTop
      (orientSpan ∘ spanReport t ∘ spanProjection t ∘ fun z : PoissonSpace × ℝ × ℝ ↦
        (z.2.1,poissonRoot (1/t) z.1,z.2.2)) (fun _ ↦ P)
      ((poissonLaw (1/t)).prod (contactLaw.prod (gaussianReal 0 (spanInfo t).toNNReal))) :=
  orient_span_limit (fractional_span_limit (orientedRight s) ht
    (FKMLTransition.reflected_measurable hm) ((right_iff s).mp h))

end Asymptotics.FKMLContact
