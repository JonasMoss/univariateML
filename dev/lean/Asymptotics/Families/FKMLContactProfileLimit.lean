module

public import Asymptotics.Families.FKMLContactProfileClose
public import Asymptotics.Families.FKMLContactLeftProjectedLimit
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint contact spacing and constrained opposite shift, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLCritical Asymptotics.Endpoint Asymptotics.Edge
open Asymptotics.Face Asymptotics.Threshold
namespace Asymptotics.FKMLContact

attribute [local instance] poissonLaw_probability

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} {L : Bool} {Q : ℕ → Ω → Chart}

omit [IsProbabilityMeasure P] in
private theorem shift_meas (t : ℝ) (hm : ∀ n, AEMeasurable (Q n) P) (n : ℕ) :
    AEMeasurable (fun w ↦ profileRate t n*shift t (Q n w)) P := by
  unfold shift
  fun_prop

local notation "c" => (1/2:ℝ)

theorem critical_profile_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s c (pairMask L) Q) :
    TendstoInDistribution (fun n w ↦ (spacing s c n w,profileRate c n*shift c (Q n w)))
      atTop (clipPair L ∘ id) (fun _ ↦ P) (contactLaw.prod (gaussianReal 0 1)) := by
  have ht : c ∈ Ico c 1 := ⟨le_rfl,by norm_num⟩
  refine projected_limit s L ht (reference_joint s) (shift_meas c hm) ?_
  intro ε hε
  have htight := boundedInProbability_of_limit ((reference_joint s).continuous_comp continuous_snd)
  have hd := half_pos hε
  have hh := profile_close s ht hm h (Z:=reference (rightGaps s 1 c)) htight hd
    (by positivity : 0 < ε/2/4)
  filter_upwards [hh,free_critical s hd] with i hi hroot
  simp only [profileRate,↓reduceIte,two_mul,add_halves] at hi ⊢
  exact hi hroot.1 hroot.2

theorem fractional_profile_limit (ht : t ∈ Ioo (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t (pairMask L) Q) :
    TendstoInDistribution (fun n w ↦ (spacing s t n w,profileRate t n*shift t (Q n w)))
      atTop (clipPair L ∘ fun z : PoissonSpace × ℝ ↦ (z.2,poissonRoot (1/t) z.1))
      (fun _ ↦ P) ((poissonLaw (1/t)).prod contactLaw) := by
  have ht' : t ∈ Ico (1/2:ℝ) 1 := ⟨ht.1.le,ht.2⟩
  refine projected_limit s L ht' (empirical_joint s ht) (shift_meas t hm) ?_
  intro ε hε
  apply highProbability_of_bounded (empirical_tight s ht)
  intro B hB
  have htight := boundedInProbability_of_limit ((empirical_joint s ht).continuous_comp continuous_snd)
  have hd := half_pos hε
  obtain ⟨b,hb,hdrift⟩ := empirical_drift s ht hd hB
  have hh := profile_close s ht' hm h (Z:=empiricalRoot s t) htight hd hb
  filter_upwards [hh,hdrift] with i hi hroot hbound
  simp only [profileRate,ite_eq_right ht.1.ne',two_mul,add_halves] at hi ⊢
  exact hi hroot.1 (hroot.2 ((le_abs_self _).trans hbound))

end Asymptotics.FKMLContact
