module

public import Asymptotics.Families.FKMLTransitionWindow
import all Asymptotics.Edge.General
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint fractional optimizer, critical score and shape vector

## Deviations
Issue #142. Quantile probabilities are read from the critical side.
The optimizer and gain here are for the compensated fractional criterion.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint
open Asymptotics.Edge Asymptotics.Edge.Joint Asymptotics.Endpoint Asymptotics.Face
namespace Asymptotics.FKMLTransition

attribute [local instance] poissonLaw_probability
local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ}

abbrev Input := PoissonSpace × ℝ × V

def experiment (t : ℝ) := (poissonLaw (1/t)).prod (law t)

instance (t : ℝ) : IsProbabilityMeasure (experiment t) := by
  unfold experiment; infer_instance

theorem record_joint (ht : t ∈ Ioo (1/2:ℝ) 1) {m : ℕ} (v : Fin m → ℝ) :
    TendstoInDistribution (fun n w ↦
      (Window.sampleRecord 1 (1/t) (rightGaps s c t) v n w, scores s t n w))
      atTop (fun z : Input ↦ (Window.limitRecord (1/t) v z.1,z.2))
      (fun _ ↦ P) (experiment t) := by
  let d := gap t c ∘ (fun x ↦ 1-inside x)
  have hd : Measurable d := (measurable_gap t c).comp (measurable_const.sub measurable_inside)
  have hZ := (joint_score s ⟨ht.1.le,ht.2⟩).congr (Y:=rows s (summand t))
    (fun n ↦ (sum_eq s t n).symm) (ae_of_all _ fun _ ↦ rfl)
  have hosc (K : ℕ) (B : ℕ → Set ℝ) (hm : ∀ n, MeasurableSet (B n))
      (he : ∀ n, B n = d ⁻¹' Iic ((K:ℝ)/scale 1 (1/t) n))
      (hl : Tendsto (fun n : ℕ ↦ (n:ℝ)*unitLaw.real (B n)) atTop (𝓝 ((K:ℝ)^(1/t)))) :
      ∀ M : StrongDual ℝ (ℝ × V), Tendsto (fun n : ℕ ↦ (n:ℝ) * ∫ x in B n,
        ‖phase (M (summand t n x)) - ∫ y, phase (M (summand t n y)) ∂unitLaw‖ ∂unitLaw)
        atTop (𝓝 0) := by
    apply window_oscillation ht hm hl
    have hp := gap_edge (show t ∈ Ioo (0:ℝ) 1 from ⟨by linarith [ht.1],ht.2⟩)
      FKMLDouble.half_domain
    have hs := (tendsto_const_nhds (x:=(K:ℝ))).div_atTop (scale_tendsto hp)
    filter_upwards [hs.eventually (gt_mem_nhds (by norm_num : (0:ℝ)<1/2))] with n hn x hx
    rw [he n] at hx
    exact (show d x ≤ (K:ℝ)/scale 1 (1/t) n from hx).trans hn.le
  have h := FKMLMixed.record_rows s (rightGaps s c t) hd (fun _ _ ↦ rfl) ht
    FKMLDouble.half_domain (summand_measurable t) hZ hosc v
  refine h.congr (fun n ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  filter_upwards [sum_eq s t n] with w hw using Prod.ext rfl hw

def report (t : ℝ) (z : Input) := (peak (1/t) z.1,z.2)

def statistic (t : ℝ) (Y : ℕ → Ω → ℝ) (n : ℕ) (w : Ω) :=
  ((Y n w,objective t c (rightGaps s c t) n w (Y n w)),scores s t n w)

theorem peak_transfer (ht : t ∈ Ioo (1/2:ℝ) 1) {Y : ℕ → Ω → ℝ}
    (hm : ∀ n, AEMeasurable (Y n) P)
    (hY : ∀ ε > (0:ℝ), ∀ᶠ i in highProbability P,
      Accurate (rightGaps s c t) i.1 i.2 (Y i.1 i.2) ε) :
    TendstoInDistribution (statistic s t Y) atTop (report t) (fun _ ↦ P) (experiment t) :=
  FKMLMixed.transfer_joint ht FKMLDouble.half_domain _ _ (fun _ ↦ record_joint s ht) hm hY

def oracle (ht : t ∈ Ioo (1/2:ℝ) 1) :=
  poleFit ⟨by linarith [ht.1],ht.2⟩ FKMLDouble.half_domain (rightGaps s c t)

theorem oracle_limit (ht : t ∈ Ioo (1/2:ℝ) 1) :
    TendstoInDistribution (statistic s t (oracle s ht)) atTop (report t)
      (fun _ ↦ P) (experiment t) := by
  have ht' : t ∈ Ioo (0:ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
  refine peak_transfer s ht (ae_poleFit ht' FKMLDouble.half_domain _) ?_
  intro ε hε
  filter_upwards [highProbability_atTop P (eventually_gt_atTop 0)] with i hi
  obtain ⟨hf,hs⟩ := poleFit_spec ht' FKMLDouble.half_domain (rightGaps s c t) hi i.2
  exact ⟨hf,by unfold oracle; rw [hs,abs_zero]; exact hε⟩

end Asymptotics.FKMLTransition
