module

public import Asymptotics.Families.GB2NormalContinuous
public import Asymptotics.Families.GB2NormalLocalLaw
public import Asymptotics.Basic.ExtendedArgmax

set_option linter.style.header false

/-! # Measurable local fitting on the closed GB2 normal chart

On a fixed chart box the closed likelihood admits a measurable
maximizer for every sample. The local estimator law applies to every
such choice when the box is sufficiently small.

## Deviations

The box is centered at the true standardized log parameters. This
establishes local attainment, without global localization or uniqueness.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Normal
open Face GB2NormalQuadratic
noncomputable section

variable {n : ℕ} {r : ℝ}
private def box (r : ℝ) := {p : Chart | 0 ≤ p.2.2.2 ∧ ‖p‖ ≤ r}

def value (y : Fin n → ℝ) (p : Chart) :=
  let R := √(n:ℝ)
  ∑ j, logDensity (p.1/R) (exp (p.2.1/R)) (p.2.2.1/R) (p.2.2.2/R) (y j)

private theorem continuous_value (n : ℕ) (r : ℝ) :
    ContinuousOn (Function.uncurry (value (n := n))) (univ ×ˢ box r) := by
  let D := (univ : Set (Fin n → ℝ)) ×ˢ box r
  let R := √(n:ℝ)
  let z (w : (Fin n → ℝ) × Chart) (j : Fin n) :=
    (w.1 j-w.2.1/R)/exp (w.2.2.1/R)
  unfold Function.uncurry value
  apply continuousOn_finsetSum
  intro j _ w hw
  have hx : Continuous (fun q : (Fin n → ℝ) × Chart ↦ q.2.2.2.1/R) :=
    (by fun_prop : Continuous (fun q : (Fin n → ℝ) × Chart ↦ q.2.2.2.1)).div_const _
  have hh : Continuous (fun q : (Fin n → ℝ) × Chart ↦ q.2.2.2.2/R) :=
    (by fun_prop : Continuous (fun q : (Fin n → ℝ) × Chart ↦ q.2.2.2.2)).div_const _
  have hz : Continuous (fun q ↦ z q j) := by
    unfold z; fun_prop (disch := intros; positivity)
  have hf : ∀ᶠ q in 𝓝[D] w, 0 ≤ q.2.2.2.2/R :=
    Eventually.mono (eventually_mem_nhdsWithin) fun q hq ↦ div_nonneg hq.2.1 (sqrt_nonneg _)
  have H := standardLog_limit (hx.continuousWithinAt (x := w) (s := D))
    hh.continuousWithinAt hz.continuousWithinAt (div_nonneg hw.2.1 (sqrt_nonneg _)) hf
  have hv : Continuous (fun q : (Fin n → ℝ) × Chart ↦ log (exp (q.2.2.1/R))) := by
    simp only [log_exp]
    fun_prop
  exact H.sub hv.continuousWithinAt

theorem selector (n : ℕ) (hr : 0 ≤ r) :
    ∃ f : (Fin n → ℝ) → Chart, Measurable f ∧ ∀ y, Wins (value y) r (f y) := by
  have hc : IsCompact (box r) := by
    have he : box r = {p : Chart | 0 ≤ p.2.2.2} ∩ Metric.closedBall 0 r := by
      ext; simp [box]
    rw [he]
    exact (isCompact_closedBall _ _).inter_left (isClosed_le continuous_const (by fun_prop))
  have hn : (box r).Nonempty := ⟨0,by simp [box,hr]⟩
  obtain ⟨f,hf,H⟩ := exists_measurable_extended_argmax hc hn
    (F := fun y : Fin n → ℝ ↦ fun p ↦ (value y p : EReal))
    (continuous_coe_real_ereal.comp_continuousOn (continuous_value n r)).upperSemicontinuousOn
  exact ⟨f,hf,fun y ↦ ⟨(H y).1.1,(H y).1.2,fun q hq hq' ↦
    EReal.coe_le_coe_iff.mp ((H y).2 (show q ∈ box r from ⟨hq,hq'⟩))⟩⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
local notation "N" => gaussianReal 0 1

theorem local_attainment (s : IIDSample P N) {ρ : ℝ} (hρ : 0 ≤ ρ) :
    ∃ p : ℕ → Ω → Chart, (∀ n, AEMeasurable (p n) P) ∧
      ∀ n w, Wins (criterion logDensity s n w) (ρ * √(n:ℝ)) (p n w) := by
  choose f hf H using fun n : ℕ ↦ selector n (show 0 ≤ ρ * √(n:ℝ) by positivity)
  refine ⟨fun n w ↦ f n (data s n w),fun n ↦ (hf n).comp_aemeasurable
    (aemeasurable_pi_iff.mpr fun i ↦ (s.law i).aemeasurable),?_⟩
  intro n w
  have he (p : Chart) : criterion logDensity s n w p =
      2 * (value (data s n w) p - ∑ j ∈ Finset.range n, logDensity 0 1 0 0 (s.obs j w)) := by
    obtain ⟨u,v,x,h⟩ := p
    simp only [criterion,value,data,Finset.sum_sub_distrib]
    rw [← Fin.sum_univ_eq_sum_range (fun j ↦ logDensity (u/√(n:ℝ)) (exp (v/√(n:ℝ)))
      (x/√(n:ℝ)) (h/√(n:ℝ)) (s.obs j w))]
  obtain ⟨hh,hr,hw⟩ := H n (data s n w)
  refine ⟨hh,hr,fun q hq hq' ↦ ?_⟩
  rw [he,he]
  exact mul_le_mul_of_nonneg_left (sub_le_sub_right (hw q hq hq') _) (by norm_num)

theorem exists_local_law [IsProbabilityMeasure P] (s : IIDSample P N) :
    ∃ δ > (0:ℝ), ∀ ρ : ℝ, 0 < ρ → ρ < δ →
      ∃ p : ℕ → Ω → Chart, (∀ n, AEMeasurable (p n) P) ∧
        (∀ n w, Wins (criterion logDensity s n w) (ρ * √(n:ℝ)) (p n w)) ∧ Law s p := by
  obtain ⟨δ,hd,H⟩ := local_law s
  refine ⟨δ,hd,fun ρ hρ hr ↦ ?_⟩
  obtain ⟨p,hp,hw⟩ := local_attainment s hρ.le
  exact ⟨p,hp,hw,H ρ hρ hr p hp (Eventually.of_forall fun i ↦ hw i.1 i.2)⟩

end
end Asymptotics.GB2Normal
end
