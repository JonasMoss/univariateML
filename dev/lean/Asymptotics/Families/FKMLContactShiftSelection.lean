module

public import Asymptotics.Families.FKMLContactShiftNegative
public import Asymptotics.Families.FKMLCanonical
public import Asymptotics.Face.Halfspace
import Asymptotics.Face.ExactSelection
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Selecting the lower FKML shape opposite a moving contact

Away from zero, the estimated shape detects a positive score by
the projected estimator limit. A negative score implies equality by
the shifted likelihood comparison. The Gaussian limit removes the
small strip between the two decisions.

## Deviations
Pointwise in the true physical parameters. The contact shape is held
at one, the opposite shape is free at minus one and exactly one of
location and scale is free. The sign equivalence holds with high
probability, with no claim of eventual pathwise equality.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.FKMLUnits
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {Q : ℕ → Ω → Chart} {f : Free}

open Regular in
private theorem shifted_decision (hf : f = locOpposite ∨ f = scaleOpposite)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s (-1) f Q)
    {Y : ℕ → Ω → ℝ} (hy : ∀ n, AEMeasurable (Y n) P)
    (he : ∀ᵐ w ∂P, ∀ᶠ n in atTop, (Q n w).2.2 = Y n w) :
    (∀ᶠ i in highProbability P, Y i.1 i.2 = -1 ↔
      normalizedScore s (rightScore 1 (-1)) i.1 i.2 ≤ 0) ∧
    Tendsto (fun n ↦ P {w | Y n w = -1}) atTop (𝓝 (1 / 2)) := by
  let Z := normalizedScore s (rightScore 1 (-1))
  have ht : (-1:ℝ) ∈ Ico (-1:ℝ) (1/2) := by constructor <;> norm_num
  have hi : 0 < info (-1) := rightScore_contact_pos ht.2
  have hS : Measurable (rightScore 1 (-1)) :=
    (measurable_leftScore _ _).comp (measurable_const.sub measurable_id)
  have hc := centered_clt s hS (rightScore_memLp_closed le_rfl ht.2) (rightScore_contact_mean ht.2)
  have hv := (Real.toNNReal_pos.mpr (rightScore_contact_pos ht.2)).ne'
  let := nullSingletonClass_gaussianReal (μ := 0) hv
  have heq : ∀ᶠ i in highProbability P, (Q i.1 i.2).2.2 = Y i.1 i.2 := by
    refine highProbability_of_ae_imp (Eventually.of_forall fun _ ↦ True.intro)
      (fun n ↦ nullMeasurableSet_eq_fun (hm n).snd.snd (hy n)) ?_
    exact he.mono fun _ hw ↦ hw.mono fun _ hn _ ↦ hn
  have herr : TendstoInMeasure P (fun (n : ℕ) w ↦ √(n:ℝ)*((Q n w).2.2-(-1)) -
      Regular.project (-1) (Z n w)) atTop (fun _ ↦ 0) := by
    rcases hf with rfl|rfl
    · exact regular_shift_error s ht hm h
    exact regular_scale_shift_error s ht hm h
  suffices hs : ∀ᶠ i in highProbability P, Y i.1 i.2 = -1 ↔ Z i.1 i.2 ≤ 0 from
    ⟨hs, ExactSelection.gaussian_probability hv hc (B := fun n ↦ {w | Y n w = -1})
      (highProbability_iff.mp hs)⟩
  rw [highProbability_iff]
  apply ExactSelection.sign_bridge hc (measure_singleton _) (B := fun n ↦ {w | Y n w = -1})
  intro η hη
  have hclose : ∀ᶠ i in highProbability P,
      |√(i.1:ℝ)*((Q i.1 i.2).2.2-(-1)) - Regular.project (-1) (Z i.1 i.2)| < η/info (-1) := by
    simpa only [highProbability_iff,not_lt,Real.dist_eq,sub_zero] using
      tendstoInMeasure_iff_dist.mp herr _ (div_pos hη hi)
  have hall := (shifted_negative s hf hm h η hη).and (hclose.and heq)
  let G : ℕ → Set Ω := fun n ↦ {w | η < |Z n w| → (Y n w = -1 ↔ Z n w ≤ 0)}
  refine ⟨G,?_,fun _ _ hg ↦ hg⟩
  apply (highProbability_iff (P := P) (Q := fun i ↦ i.2 ∈ G i.1)).mp
  filter_upwards [hall] with i hi
  obtain ⟨n,w⟩ := i
  obtain ⟨hneg,hx,he'⟩ := hi
  intro hz
  change Y n w = -1 ↔ Z n w ≤ 0
  have hz : η ≤ |Z n w| := hz.le
  rw [← he']
  constructor
  · intro hb
    by_contra! hpos
    rw [hb,sub_self,mul_zero,zero_sub,abs_neg,Regular.project,ite_eq_left rfl,
      max_eq_right (div_pos hpos hi).le,abs_of_pos (div_pos hpos hi)] at hx
    rw [abs_of_pos hpos] at hz
    exact (not_lt_of_ge (div_le_div_of_nonneg_right hz hi.le)) hx
  intro hn
  rw [abs_of_nonpos hn] at hz
  exact hneg (show Z n w ≤ -η by linarith)

variable {m σ : ℝ}

theorem left_shift_selection {hp : ((m, σ), 1, -1) ∈ domain}
    (hf : f = locOpposite ∨ f = scaleOpposite)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : FKMLMixed.MultiFit s hp false f Q) :
    (∀ᶠ i in highProbability P, (Q i.1 i.2).2.2 = -1 ↔
      normalizedScore s (rightScore 1 (-1)) i.1 i.2 ≤ 0) ∧
    Tendsto (fun n ↦ P {w | (Q n w).2.2 = -1}) atTop (𝓝 (1 / 2)) := by
  obtain ⟨M,hM,hf',he⟩ := contact_left s hm h
  refine shifted_decision s hf hM hf' (fun n ↦ (hm n).snd.snd) ?_
  filter_upwards [he] with w hw
  filter_upwards [hw] with n hn
  rw [hn]
  rfl

theorem right_shift_selection {hp : ((m, σ), -1, 1) ∈ domain}
    (hf : f = locOpposite ∨ f = scaleOpposite)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : FKMLMixed.MultiFit s hp true f Q) :
    (∀ᶠ i in highProbability P, (Q i.1 i.2).2.1 = -1 ↔
      normalizedScore (orientedRight s) (rightScore 1 (-1)) i.1 i.2 ≤ 0) ∧
    Tendsto (fun n ↦ P {w | (Q n w).2.1 = -1}) atTop (𝓝 (1 / 2)) := by
  obtain ⟨M,hM,hf',he⟩ := contact_right s hm h
  refine shifted_decision (orientedRight s) hf (FKMLTransition.reflected_measurable hM)
    ((right_iff s).mp hf') (fun n ↦ (hm n).snd.fst) ?_
  filter_upwards [he] with w hw
  filter_upwards [hw] with n hn
  unfold FKMLTransition.reflected
  rw [hn]
  rfl

end Asymptotics.FKMLContact
