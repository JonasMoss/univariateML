module

public import Asymptotics.Families.FKMLTransitionPeak
public import Asymptotics.Families.FKMLDoubleProjection
import all Asymptotics.Edge.General
import all Asymptotics.Edge.CriticalExpansion
import all Asymptotics.Families.FKMLFractionalOptimal
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Separated critical and fractional endpoint criteria

## Deviations
Issue #142. Both endpoints can move independently. The score projection
allows any linear subspace of fixed-endpoint shape directions. The
objective uses true gaps, centering and information.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
open Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLTransition

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ioo (1/2:ℝ) 1)

theorem domain_mem (ht : t ∈ Ioo (1/2:ℝ) 1) : t ∈ Icc (-1:ℝ) 1 :=
  ⟨by linarith [ht.1],ht.2.le⟩

def criticalFit := FKMLCritical.oracle (leftGaps s c t) (domain_mem ht)

abbrev Peaks := (ℝ × ℝ) × (ℝ × ℝ) × V

def both (n : ℕ) (w : Ω) : Peaks :=
  let x := criticalFit s ht n w
  ((statistic s t (oracle s ht) n w).1,
    (x,FKMLCritical.gain (leftGaps s c t) n w x), (scores s t n w).2)

def bothReport (t : ℝ) (z : Input) : Peaks :=
  (peak (1/t) z.1,(z.2.1,z.2.1^2/2),z.2.2)

theorem both_limit :
    TendstoInDistribution (both s ht) atTop (bothReport t) (fun _ ↦ P) (experiment t) := by
  let y := leftGaps s c t
  have h := oracle_limit s ht
  have hi := h.continuous_comp (show Continuous (fun a : (ℝ × ℝ) × ℝ × V ↦
    (a.1,(a.2.1,a.2.1^2/2),a.2.2)) by fun_prop)
  refine limit_of_sub_tendstoInMeasure hi ?_ ?_
  · intro n
    have hx : AEMeasurable (criticalFit s ht n) P :=
      aemeasurable_const.mul (ae_poleFit half_mem (domain_mem ht) y n)
    have hg : AEMeasurable (fun w ↦ FKMLCritical.gain y n w (criticalFit s ht n w)) P := by
      have hy (j) := (y.law j).aemeasurable
      unfold FKMLCritical.gain FKMLCritical.contrast reference Edge.score Edge.Gaussian.logRemainder
      fun_prop
    have hm := h.forall_aemeasurable n
    exact hm.fst.prodMk ((hx.prodMk hg).prodMk hm.snd.snd)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  simpa [both,statistic,scores,criticalFit,Prod.norm_def,not_lt,imp_iff_not_or] using
    highProbability_iff.mp (oracle_close y (domain_mem ht) hε)

def information (t : ℝ) := Matrix.toEuclideanCLM (𝕜 := ℝ) (info c t)

def curvature : Information (information t) :=
  matrixInformation (moments_closed FKMLDouble.half_closed ⟨ht.1.le,ht.2⟩).posDef

variable (C : Submodule ℝ V)

def project (p : Peaks) :=
  let v := FKMLDouble.fit (curvature ht) C p.2.2
  (((p.2.1.1,p.1.1),v), p.1.2 + p.2.1.2 - criterion (information t) p.2.2 v)

def feasible (t : ℝ) (n : ℕ) (w : Ω) : Set ((ℝ × ℝ) × V) :=
  ({x | allowed (leftGaps s c t) n w x} ×ˢ region t c (rightGaps s c t) n w) ×ˢ (C : Set V)

def value (t : ℝ) (n : ℕ) (w : Ω) (p : (ℝ × ℝ) × V) :=
  objective t c (rightGaps s c t) n w p.1.2 + FKMLCritical.gain (leftGaps s c t) n w p.1.1 -
    criterion (information t) (scores s t n w).2 p.2

theorem project_max :
    ∀ᶠ i in highProbability P,
      let a := project ht C (both s ht i.1 i.2)
      a.1 ∈ feasible s C t i.1 i.2 ∧
      IsMaxOn (value s t i.1 i.2) (feasible s C t i.1 i.2) a.1 ∧
      value s t i.1 i.2 a.1 = a.2 := by
  have ht' : t ∈ Ioo (0:ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
  let g := rightGaps s c t
  have hp : ∀ᶠ i in highProbability P, ∀ j, 0 < g.obs j i.2 := by
    apply highProbability_of_ae
    filter_upwards with n
    apply ae_all_iff.mpr
    intro j
    exact ((g.law j).ae_iff (by fun_prop : Measurable (fun x : ℝ ↦ 0 < x))).mpr
      (gap_pos_ae ht'.1 FKMLDouble.half_domain)
  filter_upwards [oracle_max (leftGaps s c t) (domain_mem ht),hp,
    highProbability_atTop P (eventually_gt_atTop 0)] with i hl hpos hn
  obtain ⟨hf,hs⟩ := poleFit_spec ht' FKMLDouble.half_domain g hn i.2
  have hr := score_optimal (exponent ht).1 g hn (fun j _ ↦ hpos j) hf hs
  have hv := FKMLDouble.fit_spec (curvature ht) C (scores s t i.1 i.2).2
  refine ⟨⟨⟨hl.1,hf⟩,hv.1⟩,?_,rfl⟩
  intro p h
  exact sub_le_sub (add_le_add (hr h.1.2) (hl.2 h.1.1)) (hv.2 h.2)

theorem project_limit :
    TendstoInDistribution (fun n w ↦ project ht C (both s ht n w)) atTop
      (project ht C ∘ bothReport t) (fun _ ↦ P) (experiment t) := by
  have h : Continuous (project ht C) := by
    have hv := FKMLDouble.fit_continuous (curvature ht) C
    unfold project criterion
    dsimp only
    fun_prop
  exact (both_limit s ht).continuous_comp h

end Asymptotics.FKMLTransition
