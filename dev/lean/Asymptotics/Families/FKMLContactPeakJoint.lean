module

public import Asymptotics.Families.FKMLContactFractionalHeight
public import Asymptotics.Basic.ClosedGraphTransfer
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint score and peak limits for FKML fractional contact gains

Apply the same selection map to a single Poisson peak, spacing and
Gaussian score pair. The only possible discontinuity for either mask
is a zero root, which has probability zero.

## Deviations
The contact is on the left. This step concerns the empirical inputs.
The physical likelihood comparison is separate.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
open Asymptotics.FKMLJoint (Pair)
namespace Asymptotics.FKMLContact

open Asymptotics.FKMLContact.Vector (active anchor witness witness_bound)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart} {L : Filter (ℕ × Ω)}

attribute [local instance] poissonLaw_probability
open Asymptotics.FKMLJoint (central info V)

def peakData (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (n : ℕ) (w : Ω) :=
  (fractionalPeak s ht n w,spacing s t n w,normalizedScore s (FKMLJoint.score 1 t) n w)

def peakInput (t : ℝ) (x : PoissonSpace × ℝ × V) :=
  (FKMLJoint.peak (1/t) x.1,x.2.1,x.2.2 0,x.2.2 1)

theorem peak_data_limit (ht : t ∈ Ioo (1 / 2 : ℝ) 1) :
    TendstoInDistribution (peakData s ht) atTop (peakInput t) (fun _ ↦ P)
      ((poissonLaw (1/t)).prod (contactLaw.prod (multivariateGaussian 0 (info 1 t)))) := by
  have ht' : t ∈ Ico (1/2:ℝ) 1 := ⟨ht.1.le,ht.2⟩
  have hh := fractional_joint s ht (FKMLJoint.measurable_central 1 t)
    (both_moments ht').memLp (both_clt s ht')
  have hl := hh.continuous_comp (show Continuous
    (fun x : Pair × ℝ × V ↦ (x.1,x.2.1,x.2.2 0,x.2.2 1)) by fun_prop)
  unfold peakData
  simp_rw [both_raw_eq]
  exact hl

def fractionalValue (t : ℝ) (f : Free) (x : Pair × ℝ × Pair) :=
  asymptoticValue t f x.2.1 (picked f x.1) x.2.2 (gainShapes t f x.2.2)

def fractionalReport (t : ℝ) (f : Free) := fractionalValue t f ∘ peakInput t

theorem continuous_with_peak (t : ℝ) (f : Free) :
    Continuous (fun x : ℝ × ℝ × Pair ↦
      asymptoticValue t f x.2.1 x.1 x.2.2 (gainShapes t f x.2.2)) := by
  have hs := continuous_gainShapes t f
  unfold asymptoticValue Both.gain Both.fisher FKMLJoint.project
  split <;> fun_prop

theorem measurable_fractionalValue (t : ℝ) (f : Free) : Measurable (fractionalValue t f) :=
  (continuous_with_peak t f).measurable.comp
    (((measurable_picked f).comp measurable_fst).prodMk measurable_snd)

theorem fractionalValue_limit {ι : Type*} {F : Filter ι} {X : ι → Pair × ℝ × Pair}
    {x : Pair × ℝ × Pair} (t : ℝ) (f : Free) (hx : Tendsto X F (𝓝 x)) (hz : x.1.1 ≠ 0) :
    Tendsto (fun i ↦ fractionalValue t f (X i)) F (𝓝 (fractionalValue t f x)) :=
  ((continuous_with_peak t f).tendsto (picked f x.1,x.2)).comp
    ((picked_limit f hx.fst_nhds hz).prodMk_nhds hx.snd_nhds)

theorem peak_joint_values (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (f g : Free) :
    TendstoInDistribution (fun n w ↦ (fractionalValue t f (peakData s ht n w),
      fractionalValue t g (peakData s ht n w))) atTop
      (fun x ↦ (fractionalReport t f x,fractionalReport t g x)) (fun _ ↦ P)
      ((poissonLaw (1/t)).prod (contactLaw.prod (multivariateGaussian 0 (info 1 t)))) := by
  have hx := peak_data_limit s ht
  have hm := (measurable_fractionalValue t f).prodMk (measurable_fractionalValue t g)
  refine limit_of_successful_sequences (D:=fun _ _ ↦ True) hx
    (fun n ↦ hm.comp_aemeasurable (hx.forall_aemeasurable n))
    (hm.comp_aemeasurable hx.aemeasurable_limit) ?_ ?_
  · simp
  have ha := exponent ht
  have hzero : ∀ᵐ z ∂poissonLaw (1/t), poissonRoot (1/t) z ≠ 0 := by
    have h := poissonRootLaw_atomless ha.1 ha.2 0
    change (poissonLaw (1/t)).map (poissonRoot (1/t)) {0} = 0 at h
    rw [Measure.map_apply (measurable_poissonRoot _) (measurableSet_singleton _)] at h
    simpa [ae_iff] using! h
  filter_upwards [Measure.quasiMeasurePreserving_fst.ae hzero] with z hz u ω _ _ h
  exact (fractionalValue_limit t f h hz).prodMk_nhds (fractionalValue_limit t g h hz)

end Asymptotics.FKMLContact
