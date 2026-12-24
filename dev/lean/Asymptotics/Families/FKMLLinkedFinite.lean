module

public import Asymptotics.Families.FKMLLinkedTilt
public import Asymptotics.Families.FKMLLinkedLimit
public import Asymptotics.Families.FKMLJointLR
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint probes for the two separate and the linked FKML objectives

Reuse the same observations on all three domains. The exponential of
the tilted criterion factors, even when one ratio vanishes off support.

## Deviations
The tilt must converge to zero in probability.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Edge
open Asymptotics.Endpoint
namespace Asymptotics.FKMLLinked

variable {t c : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {Q : ℕ → Ω → Chart}

private theorem factor (D E : Set ℝ) (f g : ℝ → ℝ) (c d z : ℝ) :
    RandomDomain.ratio (linkedDomain D E c) (tilted f g c d) z =
      RandomDomain.ratio D f (c*z) * RandomDomain.ratio E g z * Real.exp (-(d*z)) := by
  by_cases h : c*z ∈ D <;> by_cases h' : z ∈ E <;>
    simp [RandomDomain.ratio,linkedDomain,tilted,h,h',sub_eq_add_neg,Real.exp_add]

theorem finite (s : IIDSample P unitLaw) (ht : t ∈ Frac)
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hd : TendstoInMeasure P (tilt s t c Q) atTop (fun _ ↦ 0))
    (m : ℕ) (v u d : Fin m → ℝ) :
    TendstoInDistribution
      (fun n w ↦ (fun i ↦ RandomDomain.ratio (region t t (leftGaps s t t) n w)
          (objective t t (leftGaps s t t) n w) (v i),
        fun i ↦ RandomDomain.ratio (region t t (rightGaps s t t) n w)
          (objective t t (rightGaps s t t) n w) (u i),
        fun i ↦ RandomDomain.ratio (linkedDomain (region t t (leftGaps s t t) n w)
          (region t t (rightGaps s t t) n w) c)
          (tilted (objective t t (leftGaps s t t) n w) (objective t t (rightGaps s t t) n w)
            c (tilt s t c Q n w)) (d i),normalizedScore s (influence t t) n w)) atTop
      (fun z : Experiment ↦
        (fun i ↦ RandomDomain.ratio (limitRegion t z.1) (poissonLogLimit (1/t) z.1) (v i),
         fun i ↦ RandomDomain.ratio (limitRegion t z.2.1) (poissonLogLimit (1/t) z.2.1) (u i),
         fun i ↦ RandomDomain.ratio (PoissonPair.domain (1/t) (1/t) c z.1 z.2.1)
           (PoissonPair.logLik (1/t) (1/t) c z.1 z.2.1) (d i),z.2.2))
      (fun _ ↦ P) (experimentLaw t t) := by
  have h := finite_law s ht ht (m+m) (Fin.append v (fun i ↦ c * d i)) (Fin.append u d)
  let G (x : ((Fin (m+m) → ℝ) × (Fin (m+m) → ℝ) × V) × ℝ) :=
    (fun i : Fin m ↦ x.1.1 (Fin.castAdd m i),
     fun i : Fin m ↦ x.1.2.1 (Fin.castAdd m i),
     fun i : Fin m ↦ x.1.1 (Fin.natAdd m i) * x.1.2.1 (Fin.natAdd m i) *
       Real.exp (-(x.2*d i)),x.1.2.2)
  have hc : Continuous G := by unfold G; fun_prop
  have hh := h.continuous_comp_prodMk_of_tendstoInMeasure_const hc hd
    (tilt_measurable s t c hm)
  refine hh.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun z ↦ ?_)
  · simp only [G, Fin.append_left, Fin.append_right, factor]
  · simp only [G, Fin.append_left, Fin.append_right]
    refine Prod.ext rfl (Prod.ext rfl (Prod.ext ?_ rfl))
    funext i
    have he := factor (limitRegion t z.1) (limitRegion t z.2.1)
      (poissonLogLimit (1/t) z.1) (poissonLogLimit (1/t) z.2.1) c 0 (d i)
    rw [show tilted (poissonLogLimit (1/t) z.1) (poissonLogLimit (1/t) z.2.1) c 0 =
        PoissonPair.logLik (1/t) (1/t) c z.1 z.2.1 by
      funext x; simp [tilted,PoissonPair.logLik]] at he
    simpa only [Set.mem_ofPred_eq, linkedDomain, limitRegion, PoissonPair.domain,
      zero_mul,neg_zero,Real.exp_zero,mul_one] using he.symm

end Asymptotics.FKMLLinked
