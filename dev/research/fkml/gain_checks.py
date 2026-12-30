"""Generate typed gain and inversion checks for audit_gains.sh (#164)."""
from itertools import product


def emit(name, proposition):
    print(f"theorem {name} {proposition}\n#print axioms {name}\n")


def regular(bits):
    opts = ["none" if x == "1" else "(some q." + coord + ")"
            for x, coord in zip(bits, ("1.1", "1.2", "2.1", "2.2"))]
    b = "(⟨" + ", ".join(opts) + "⟩ : Holds)"
    emit(f"ratio_{bits}", f"""(hq : q ∈ domain)
    (ha : q.2.1 ∈ Ico (-1 : ℝ) (1 / 2)) (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hf : GlobalChoice s hq allFree z) (hg : GlobalChoice s hq {b} y)
    (hm : ∀ n, AEMeasurable (z n) P) (hn : ∀ n, AEMeasurable (y n) P) :
    TendstoInDistribution (fun n w ↦ 2 * (sampleGain s q z n w - sampleGain s q y n w))
      atTop (fun u ↦ 2 * (value allFree ha hb u - value {b} ha hb u))
      (fun _ ↦ P) (multivariateGaussian 0 (information q.2.1 q.2.2)) := by
  apply ratio_law s hq ha hb _ _ hf hg hm hn <;> simp [Holds.set, allFree, holds, allowed]""")


def inversion(label, a, b, loc, reflected):
    tag = ("location" if loc else "scale") + ("_mirror" if reflected else "")
    flag = str(loc).lower()
    x = f"((-m, σ), {b}, {a})" if reflected else f"((m, σ), {a}, {b})"
    y = "(orientedRight s) ⟨hp.1, hp.2.2, hp.2.1⟩" if reflected else "s hp"
    proof = (f"(mirror s hp ht hr {flag} hc hc1).2" if reflected else
             f"physical_coverage s hp ht hr {flag} hc hc1")
    emit(f"{tag}_{label}", f"""(hp : ((m, σ), {a}, {b}) ∈ domain)
    (hc : 0 < c) (hc1 : c < 1) :
    Tendsto (fun n ↦ P.real {{w | physicalTarget {flag} {x} ∈
      confidenceSet (observed (q := {x}) {y}) {flag} c n w}}) atTop (𝓝 c) := by
  have ht : {a} ∈ Frac := by norm_num [Frac]
  have hr : {b} ∈ Frac := by norm_num [Frac]
  exact {proof}""")


if __name__ == "__main__":
    print("""import Asymptotics.Families.FKMLRegularGain
import Asymptotics.Families.FKMLLinkedPhysical
import Mathlib.Tactic
open Set Filter Topology MeasureTheory ProbabilityTheory Asymptotics
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLJoint
open Asymptotics.FKMLRegular Asymptotics.FKMLLinked
namespace GainChecks
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {q : Chart} {z y : ℕ → Ω → Chart} {m σ c : ℝ}
""")
    for i in range(15):  # All proper restrictions including the simple null.
        regular(f"{i:04b}")
    for loc, reflected in product((False, True), repeat=2):
        for label, a, b in [("lt", "2/3", "3/4"), ("gt", "3/4", "2/3"), ("eq", "2/3", "2/3")]:
            inversion(label, a, b, loc, reflected)
    print("end GainChecks")
