module

public import Asymptotics.Families.RateupGlobalWindows
public import Asymptotics.Families.RateupSubcriticalJoint
import all Asymptotics.Families.RateupGlobalWindows
import all Asymptotics.Families.RateupSubcriticalArgmax
import all Asymptotics.Families.CuspFamilyExperiment
import all Asymptotics.Families.CuspSubcriticalFDD
import all Asymptotics.Families.SgedFixedSkewCuspReported
import all Asymptotics.Families.CuspCriticalReportedLimit

set_option linter.style.header false
set_option linter.unusedSectionVars false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal NNReal
namespace Asymptotics.RateupGlobalMLE
open Cusp RateupSubcriticalArgmax RateupSubcriticalJoint RateupGlobalWindows
local notation "K" => Metric.closedBall (0:ℝ) 1
local notation "F" => C(K,ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

section GED
open GedSubunit

/-- Identify the increasing-window law as the global fractional
Brownian argmax law, with the exact family amplitude. -/
theorem ged_fractional_argmax_law {p : Parameter} (hp : p∈domain) (hv : p.2.2<1/2)
    (sample : IIDSample P (law p))
    (Q : ℝ→ProbabilityMeasure F) (a : F→K) (L : ProbabilityMeasure ℝ)
    (ha : Measurable a) (hA : ∀ f : F,IsMaxOn (f:K→ℝ) univ (a f))
    (hF : ∀ R>0,∀ I : Finset K,(Q R : Measure F).map (fun f : F ↦ I.restrict (f:K→ℝ)) =
      RateupGaussianProcess.gaussianMarginal (kernel (2*p.2.2+1) (gedAmplitude p) R) I)
    (hW : Tendsto (fun R ↦ (windowCriterionLaw (2*p.2.2+1) (gedAmplitude p) R (by linarith [hp.2]) (Q R)).map
      (fun f ↦ R*(a f:ℝ))) atTop (𝓝 L)) :
    FractionalArgmaxLaw (2*p.2.2+1) (gedAmplitude p) L := by
  classical
  have hq : 0<2*p.2.2+1 := by linarith [hp.2]
  apply fractional_global_argmax hq (gedAmplitude_pos hp hv) Q hF ?_ ?_ a ha hA L hW
  · intro R hR I
    obtain ⟨L,hL,hinc⟩ := log_location_increment hp hv
    let D (n : ℕ) (t : K) (x : ℝ) :=
      logDensity x (p.1+subcriticalStep p.2.2 n*(R*t),p.2.1,p.2.2)-logDensity x p
    exact RateupGaussianProcess.kernel_posSemidef_of_moments D (fun n t ↦ (hinc _ _).1)
      (kernel (2*p.2.2+1) (gedAmplitude p) R)
      (fun s t ↦ by rw [← ged_kernel_eq]; exact location_subcritical_row_covariance hp hv (R*s) (R*t)) I
  · apply fractional_windows_compatible sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2))
      p.1 p.2.2 (gedAmplitude p) hp.2 Q hF
    intro R hR
    obtain ⟨G,Q',hG,hQ,hF'⟩ := RateupCompactCusp.ged_compact_location_limit hp hv hR sample
    refine ⟨G,Q',hG,?_,?_⟩
    · apply hQ.congr (fun _ ↦ ae_of_all _ fun _ ↦ rfl)
      apply ae_of_all
      intro f
      ext t
      change f t+(-locationSubcriticalCov p (R*t) (R*t)/2)=f t+(-kernel (2*p.2.2+1) (gedAmplitude p) R t t/2)
      rw [ged_kernel_eq]
    · intro I
      rw [hF' I]
      congr 1
      ext s t
      exact ged_kernel_eq p R s t


theorem ged_fixed_width_global_limit {p : Parameter} (hp : p∈domain) (hv : p.2.2<1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2)) univ m) :
    ∃ L : ProbabilityMeasure ℝ,
      FractionalArgmaxLaw (2*p.2.2+1) (gedAmplitude p) L ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)^((2*p.2.2+1)⁻¹)*(m.estimate n w-p.1))
        atTop id (fun _ ↦ P) (L : Measure ℝ) := by
  obtain ⟨Q,a,L,ha,hA,hF,hL,hW⟩ := ged_location_argmax_limit hp hv sample m hm
  exact ⟨L,ged_fractional_argmax_law hp hv sample Q a L ha hA hF hW,hL⟩

theorem ged_joint_global_limit {p : Parameter} (hp : p∈domain) (hv : p.2.2<1/2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability sample (fun x q ↦ logDensity x (q.1,q.2,p.2.2)) {q | 0<q.2} m) :
    let σ := p.2.1*UnivariateML.Ged.sdFactor p.2.2
    ∃ L : ProbabilityMeasure ℝ,
      FractionalArgmaxLaw (2*p.2.2+1) (gedAmplitude p) L ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)^((2*p.2.2+1)⁻¹)*((m.estimate n w).1-p.1),
        sqrt (n:ℝ)*((m.estimate n w).2*UnivariateML.Ged.sdFactor p.2.2-σ))) atTop id (fun _ ↦ P)
        ((L : Measure ℝ).prod (gaussianReal 0 (σ^2/p.2.2).toNNReal)) := by
  intro σ
  obtain ⟨Q,a,L,ha,hA,hF,hL,hW⟩ := ged_subcritical_joint_reported hp hv sample m hm
  exact ⟨L,ged_fractional_argmax_law hp hv sample Q a L ha hA hF hW,hL⟩


end GED
section SGED
open SgedSubunit
open SgedKernel (Parameter law density logDensity)

/-- Identify the increasing-window law as the global fractional
Brownian argmax law, with the exact family amplitude. -/
theorem sged_fractional_argmax_law {p : Parameter} (hp : p∈domain) (hv : p.1<1/2)
    (sample : IIDSample P (law p))
    (Q : ℝ→ProbabilityMeasure F) (a : F→K) (L : ProbabilityMeasure ℝ)
    (ha : Measurable a) (hA : ∀ f : F,IsMaxOn (f:K→ℝ) univ (a f))
    (hF : ∀ R>0,∀ I : Finset K,(Q R : Measure F).map (fun f : F ↦ I.restrict (f:K→ℝ)) =
      RateupGaussianProcess.gaussianMarginal (kernel (2*p.1+1) (sgedAmplitude p) R) I)
    (hW : Tendsto (fun R ↦ (windowCriterionLaw (2*p.1+1) (sgedAmplitude p) R (by linarith [hp.1]) (Q R)).map
      (fun f ↦ R*(a f:ℝ))) atTop (𝓝 L)) :
    FractionalArgmaxLaw (2*p.1+1) (sgedAmplitude p) L := by
  classical
  have hq : 0<2*p.1+1 := by linarith [hp.1]
  apply fractional_global_argmax hq (sgedAmplitude_pos hp hv) Q hF ?_ ?_ a ha hA L hW
  · intro R hR I
    obtain ⟨L,hL,hinc⟩ := log_join_increment hp hv
    let D (n : ℕ) (t : K) (x : ℝ) :=
      logDensity x (p.1,p.2.1+subcriticalStep p.1 n*(R*t),p.2.2.1,p.2.2.2)-logDensity x p
    exact RateupGaussianProcess.kernel_posSemidef_of_moments D (fun n t ↦ (hinc _ _).1)
      (kernel (2*p.1+1) (sgedAmplitude p) R)
      (fun s t ↦ by rw [← sged_kernel_eq]; exact join_subcritical_row_covariance hp hv (R*s) (R*t)) I
  · apply fractional_windows_compatible sample (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2))
      p.2.1 p.1 (sgedAmplitude p) hp.1 Q hF
    intro R hR
    obtain ⟨G,Q',hG,hQ,hF'⟩ := RateupCompactCusp.sged_compact_join_limit hp hv hR sample
    refine ⟨G,Q',hG,?_,?_⟩
    · apply hQ.congr (fun _ ↦ ae_of_all _ fun _ ↦ rfl)
      apply ae_of_all
      intro f
      ext t
      change f t+(-joinSubcriticalCov p (R*t) (R*t)/2)=f t+(-kernel (2*p.1+1) (sgedAmplitude p) R t t/2)
      rw [sged_kernel_eq]
    · intro I
      rw [hF' I]
      congr 1
      ext s t
      exact sged_kernel_eq p R s t

end SGED

section Reported
open SgedRegular

theorem sged_fixed_width_global_limit {p : V} (hσ : 0<p 1) (hv : 0<p 2) (hv2 : p 2<1/2) (hξ : 0<p 3)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample
      (fun x t ↦ logDensity x (WithLp.toLp 2 ![t,p 1,p 2,p 3])) univ m) :
    ∃ L : ProbabilityMeasure ℝ,
      FractionalArgmaxLaw (2*p 2+1) (sgedAmplitude (chart p)) L ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)^((2*p 2+1)⁻¹)*(m.estimate n w-p 0))
        atTop id (fun _ ↦ P) (L : Measure ℝ) := by
  obtain ⟨Q,a,L,ha,hA,hF,hL,hW⟩ := sged_held_mean_subcritical_limit hσ hv hv2 hξ sample m hm
  have hq := chart_mem_positive hσ hv hξ
  exact ⟨L,sged_fractional_argmax_law hq (show (chart p).1<1/2 from hv2) sample Q a L ha hA hF hW,hL⟩

theorem sged_joint_global_limit {p : V} (hσ : 0<p 1) (hv0 : 0<p 2) (hv : p 2<1/2)
    (hξ : 0<p 3) (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability sample
      (fun x q ↦ logDensity x (WithLp.toLp 2 ![q.1,q.2,p 2,p 3])) {q | 0<q.2} m) :
    ∃ L : ProbabilityMeasure ℝ,
      FractionalArgmaxLaw (2*p 2+1) (sgedAmplitude (chart p)) L ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)^((2*p 2+1)⁻¹)*
        ((m.estimate n w).1-p 0-joinOffset (p 2) (p 3)*((m.estimate n w).2-p 1)),
        sqrt (n:ℝ)*((m.estimate n w).2-p 1))) atTop id (fun _ ↦ P)
        ((L : Measure ℝ).prod (gaussianReal 0 ((p 1)^2/(p 2)).toNNReal)) := by
  obtain ⟨Q,a,L,ha,hA,hF,hL,hW⟩ := sged_subcritical_joint_reported hσ hv0 hv hξ sample m hm
  have hq := chart_mem_positive hσ hv0 hξ
  exact ⟨L,sged_fractional_argmax_law hq (show (chart p).1<1/2 from hv) sample Q a L ha hA hF hW,hL⟩

end Reported
end Asymptotics.RateupGlobalMLE
end
