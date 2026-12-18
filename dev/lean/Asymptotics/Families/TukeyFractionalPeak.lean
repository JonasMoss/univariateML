module

public import Asymptotics.Families.TukeyFractionalPhysical
public import Asymptotics.Families.TukeyCriticalLaw
public import Asymptotics.Edge.TwoEndpointLimits
import all Asymptotics.Endpoint.PowerBeta
import all Asymptotics.Edge.General
import all Asymptotics.Edge.TwoEndpoint
import all Asymptotics.Families.TukeyShapeLAN
import all Asymptotics.Families.TukeyJointReport
import all Asymptotics.Families.TukeyJointChart
import all Asymptotics.Families.TukeyJointUnique
import all Asymptotics.Families.TukeyLambdaBase
import all Asymptotics.Families.TukeyWideWald
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The fractional Tukey maximum on each linear slice

The endpoint displacements agree when location is held. Only when both
shape and scale move is there also an independent Gaussian direction.

## Deviations

This is a statement about the limit experiment for fixed truth.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.Endpoint Asymptotics.Edge Asymptotics.Edge.TwoEndpoint
namespace Asymptotics.TukeyLambdaRegular.Joint.Fractional
open Asymptotics.TukeyLambdaRegular.Fractional
attribute [local instance] poissonLaw_probability
variable {k n : ℕ} {e : Fin k ↪ Fin 3} {l : ℝ} {p : V}

def plane (e : Fin k ↪ Fin 3) : Submodule ℝ E where
  carrier := {x | (0 ∉ range e → x.1 = x.2.1) ∧
    (1 ∉ range e → x.2.2 = 0) ∧ (2 ∉ range e → x.2.2 = 0)}
  zero_mem' := ⟨fun _ ↦ rfl,fun _ ↦ rfl,fun _ ↦ rfl⟩
  add_mem' := by
    intro x y hx hy
    exact ⟨fun h ↦ by simp [hx.1 h,hy.1 h],fun h ↦ by simp [hx.2.1 h,hy.2.1 h],
      fun h ↦ by simp [hx.2.2 h,hy.2.2 h]⟩
  smul_mem' := by
    intro a x hx
    exact ⟨fun h ↦ by simp [hx.1 h],fun h ↦ by simp [hx.2.1 h],fun h ↦ by simp [hx.2.2 h]⟩

def peak (e : Fin k ↪ Fin 3) (h0 : 0 < l) (w : Space) : E :=
  let α := 1/l
  let t := PoissonPair.root α α 1 (w.1,w.2.1)
  (if 0 ∈ range e then poissonRoot α w.1 else t,
   if 0 ∈ range e then poissonRoot α w.2.1 else t,
   if 1 ∈ range e ∧ 2 ∈ range e then w.2.2 / MovingShape.info l h0 else 0)

theorem peak_mem (e : Fin k ↪ Fin 3) (h0 : 0 < l) (w : Space) :
    peak e h0 w ∈ plane e :=
  ⟨fun h ↦ by simp [peak,h],fun h ↦ by simp [peak,h],fun h ↦ by simp [peak,h]⟩

def support (e : Fin k ↪ Fin 3) (l : ℝ) (w : Space) : Set (plane e) :=
  {x | poissonFeasible (1/l) w.1 x.val.1 ∧ poissonFeasible (1/l) w.2.1 x.val.2.1}

def value (h0 : 0 < l) (w : Space) (x : E) :=
  poissonLogLimit (1/l) w.1 x.1 + poissonLogLimit (1/l) w.2.1 x.2.1 +
    quadratic (MovingShape.info l h0) w.2.2 x.2.2

theorem peak_measurable (e : Fin k ↪ Fin 3) (h0 : 0 < l) : Measurable (peak e h0) := by
  have hp := (PoissonPair.measurable_root (1/l) (1/l) 1).comp
    (show Measurable (fun w : Space ↦ (w.1,w.2.1)) by fun_prop)
  have hr := measurable_poissonRoot (1/l)
  unfold peak
  by_cases ha : 0 ∈ range e <;> by_cases hb : 1 ∈ range e ∧ 2 ∈ range e <;>
    simp only [ha,hb,↓reduceIte] <;> fun_prop

private def Path (α : ℝ) (w : PoissonSpace) :=
  PoissonContrast α w ∧ Peak {t | poissonFeasible α w t} (poissonLogLimit α w) (poissonRoot α w)

private theorem paths (hl : 1 / 2 < l) (h1 : l < 1) :
    ∀ᵐ w ∂experiment (by linarith : 0 < l), Path (1/l) w.1 ∧ Path (1/l) w.2.1 := by
  have h0 : 0 < l := by linarith
  have ha := (one_lt_div h0).mpr h1
  have hb : 1/l < 2 := (div_lt_iff₀ h0).mpr (by linarith)
  have h : ∀ᵐ w ∂poissonLaw (1/l), Path (1/l) w :=
    (poissonContrast_ae ha hb).and (TwoEndpoint.fractional ha hb)
  unfold experiment
  exact (Measure.quasiMeasurePreserving_fst.ae h).and
    (Measure.quasiMeasurePreserving_snd.ae (Measure.quasiMeasurePreserving_fst.ae h))



private theorem endpoints (e : Fin k ↪ Fin 3) (h0 : 0 < l) {w : Space}
    (hx : Path (1 / l) w.1) (hy : Path (1 / l) w.2.1) :
    let b := peak e h0 w
    let F := fun x : E ↦ poissonLogLimit (1/l) w.1 x.1 + poissonLogLimit (1/l) w.2.1 x.2.1
    (poissonFeasible (1/l) w.1 b.1 ∧ poissonFeasible (1/l) w.2.1 b.2.1) ∧
    ∀ x ∈ support e l w, F x.val < F b ∨ (x.val.1 = b.1 ∧ x.val.2.1 = b.2.1) := by
  intro b F
  by_cases h : 0 ∈ range e
  · have H := hx.2.prod hy.2
    simp only [b,peak,ite_eq_left h]
    refine ⟨H.mem,?_⟩
    intro x hxs
    by_cases hh : (x.val.1,x.val.2.1) = (poissonRoot (1/l) w.1,poissonRoot (1/l) w.2.1)
    · exact Or.inr (Prod.mk.inj hh)
    exact Or.inl (H.strict _ hxs hh)
  · have hm := PoissonPair.root_mem hx.1 hy.1 one_ne_zero
    simp only [PoissonPair.domain,mem_ofPred_eq,one_mul] at hm
    simp only [b,peak,ite_eq_right h]
    refine ⟨hm,?_⟩
    intro x hxs
    have hxx := x.property.1 h
    let t := PoissonPair.root (1/l) (1/l) 1 (w.1,w.2.1)
    by_cases hh : x.val.2.1 = t
    · exact Or.inr ⟨hxx.trans hh,hh⟩
    have ht : x.val.2.1 ∈ PoissonPair.domain (1/l) (1/l) 1 w.1 w.2.1 :=
      ⟨by rw [one_mul,← hxx]; exact hxs.1,hxs.2⟩
    left
    simpa only [F,hxx,PoissonPair.logLik,one_mul] using
      PoissonPair.strict_max hx.1 hy.1 one_ne_zero ht hh

theorem peak_ae (e : Fin k ↪ Fin 3) (hl : 1 / 2 < l) (h1 : l < 1) :
    let h0 : 0 < l := by linarith
    ∀ᵐ w ∂experiment h0, Peak (support e l w) (fun x ↦ value h0 w x.val)
      ⟨peak e h0 w,peak_mem e h0 w⟩ := by
  intro h0
  filter_upwards [paths hl h1] with w hw
  obtain ⟨hx,hy⟩ := hw
  obtain ⟨hm,hs⟩ := endpoints e h0 hx hy
  have hu : Continuous (fun x : plane e ↦ x.val.1) := by fun_prop
  have hv : Continuous (fun x : plane e ↦ x.val.2.1) := by fun_prop
  have hJ : 0 < MovingShape.info l h0 :=
    physicalFixedEndpointShapeScore_variance_pos h0 h1
  have hg := gaussian hJ w.2.2
  refine ⟨(hx.2.isOpen.preimage hu).inter (hy.2.isOpen.preimage hv),?_,hm,?_⟩
  · exact ((hx.2.cont.comp (hu.continuousOn (s := support e l w)) (fun _ h ↦ h.1)).add
      (hy.2.cont.comp (hv.continuousOn (s := support e l w)) (fun _ h ↦ h.2))).add
      (hg.cont.comp (f := fun x : plane e ↦ x.val.2.2) (by fun_prop) (fun _ _ ↦ mem_univ _))
  intro x hxs hne
  let b := peak e h0 w
  let G := quadratic (MovingShape.info l h0) w.2.2
  have hz : G x.val.2.2 < G b.2.2 ∨ x.val.2.2 = b.2.2 := by
    by_cases h : 1 ∈ range e ∧ 2 ∈ range e
    · simp only [b,peak,ite_eq_left h]
      exact (eq_or_ne x.val.2.2 _).symm.imp_left (hg.strict _ (mem_univ _))
    right
    simp only [b,peak,ite_eq_right h]
    by_cases hh : 1 ∈ range e
    · exact x.property.2.2 (fun h2 ↦ h ⟨hh,h2⟩)
    exact x.property.2.1 hh
  change value h0 w x.val < value h0 w b
  unfold value
  rcases hs x hxs with h|⟨hL,hR⟩
  · exact add_lt_add_of_lt_of_le h (hz.elim LT.lt.le (fun he ↦ le_of_eq (congrArg G he)))
  rw [hL,hR]
  exact add_lt_add_right (hz.resolve_right fun he ↦ hne
    (Subtype.ext (Prod.ext hL (Prod.ext hR he)))) _

private theorem log_measurable {Ω : Type*} [MeasurableSpace Ω] {μ : Measure Ω}
    {w : Ω → PoissonSpace} {x : Ω → ℝ} (hw : Measurable w) (hx : Measurable x)
    {α : ℝ} (h : ∀ᵐ z ∂μ, PoissonContrast α (w z) ∧ poissonFeasible α (w z) (x z)) :
    AEMeasurable (fun z ↦ poissonLogLimit α (w z) (x z)) μ := by
  apply aemeasurable_of_tendsto_metrizable_ae (f := fun (q : ℕ) z ↦
    poissonLog α (w z) (2^q) (x z)) atTop
  · intro q
    apply Measurable.aemeasurable
    unfold poissonLog
    refine Measurable.sub (Measurable.const_mul (Finset.measurable_sum _ ?_) _) (by fun_prop)
    intro j _
    let g := fun p : ℕ × Ω ↦ ∑ i ∈ Finset.range p.1,
      log (1 + x p.2 / location α (w p.2) j i)
    have hg : Measurable g := by
      apply measurable_from_prod_countable_right
      intro m
      dsimp [g]
      apply Finset.measurable_sum
      intro i _
      unfold location
      fun_prop
    exact hg.comp (((measurable_fst.comp ((measurable_pi_apply j).comp hw))).prodMk measurable_id)
  filter_upwards [h] with z hz
  exact (hz.1.uniform |x z| (abs_nonneg _)).tendsto_at ⟨le_rfl,hz.2⟩

theorem height_measurable (e : Fin k ↪ Fin 3) (hl : 1 / 2 < l) (h1 : l < 1) :
    let h0 : 0 < l := by linarith
    AEMeasurable (fun w ↦ value h0 w (peak e h0 w)) (experiment h0) := by
  intro h0
  have h := peak_measurable e h0
  have hh := (paths hl h1).and (peak_ae e hl h1)
  exact ((log_measurable measurable_fst h.fst
    (hh.mono fun _ hw ↦ ⟨hw.1.1.1,hw.2.mem.1⟩)).add
    (log_measurable (measurable_fst.comp measurable_snd) h.snd.fst
      (hh.mono fun _ hw ↦ ⟨hw.1.2.1,hw.2.mem.2⟩))).add
    (show Measurable (fun w : Space ↦ quadratic (MovingShape.info l h0) w.2.2
      (peak e h0 w).2.2) by unfold quadratic; fun_prop).aemeasurable

end Asymptotics.TukeyLambdaRegular.Joint.Fractional
