module

public import Asymptotics.Families.FKMLContactProfileLimit
public import Asymptotics.Families.FKMLContactFreePairTransfer
public import Asymptotics.Families.FKMLContactGapReflectPair
import Mathlib.Tactic

set_option linter.style.header false

/-! # Location or scale jointly with a free contact shape, issue #142

The Boolean L chooses location when true and scale when false. In
either orientation the first coordinate is the inward contact shift.
The last two are the chosen coefficient error and contact shape error.
-/

public section
noncomputable section
open Real Set Filter MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.Endpoint Asymptotics.Edge
namespace Asymptotics.FKMLContact

attribute [local instance] poissonLaw_probability

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} {L : Bool} {Q : ℕ → Ω → Chart}

local notation "c" => (1/2:ℝ)

theorem critical_pair_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s c (pairMask L) Q) :
    TendstoInDistribution (pairStat L c Q) atTop (pairReport L c ∘ clipPair L)
      (fun _ ↦ P) (contactLaw.prod (gaussianReal 0 1)) :=
  pair_transfer s ⟨le_rfl,by norm_num⟩ hm h (critical_profile_limit s hm h)

theorem critical_pair_right_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : RightFit s c (pairMask L) Q) :
    TendstoInDistribution (rightPairStat L c Q) atTop (orientPair L ∘ pairReport L c ∘ clipPair L)
      (fun _ ↦ P) (contactLaw.prod (gaussianReal 0 1)) :=
  orient_pair_limit (critical_pair_limit (orientedRight s)
    (FKMLTransition.reflected_measurable hm) ((right_iff s).mp h))

theorem fractional_pair_limit (ht : t ∈ Ioo (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t (pairMask L) Q) :
    TendstoInDistribution (pairStat L t Q) atTop
      (pairReport L t ∘ clipPair L ∘ fun z : PoissonSpace × ℝ ↦ (z.2,poissonRoot (1/t) z.1))
      (fun _ ↦ P) ((poissonLaw (1/t)).prod contactLaw) :=
  pair_transfer s ⟨ht.1.le,ht.2⟩ hm h (fractional_profile_limit s ht hm h)

theorem fractional_pair_right_limit (ht : t ∈ Ioo (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : RightFit s t (pairMask L) Q) :
    TendstoInDistribution (rightPairStat L t Q) atTop
      (orientPair L ∘ pairReport L t ∘ clipPair L ∘
        fun z : PoissonSpace × ℝ ↦ (z.2,poissonRoot (1/t) z.1))
      (fun _ ↦ P) ((poissonLaw (1/t)).prod contactLaw) :=
  orient_pair_limit (fractional_pair_limit (orientedRight s) ht
    (FKMLTransition.reflected_measurable hm) ((right_iff s).mp h))

end Asymptotics.FKMLContact
