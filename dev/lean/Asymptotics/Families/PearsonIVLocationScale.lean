module

public import Asymptotics.Families.PearsonIV
public import Asymptotics.Families.GQuantileWald
public import UnivariateML.Family.PearsonIVScale
import Mathlib.Analysis.SpecialFunctions.Trigonometric.ArctanDeriv
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Pearson IV consistency with free location and scale

With shapes held, a polynomial log-density bound supplies global separation.
The exponential family in the two shapes supplies entropy integrability at
every proper power. The sampling law agrees with that used for shape fits.

## Deviations

The true shapes are held. The result includes closed or nonclosed
restrictions on location and scale containing the truth, provided the
estimator maximizes with probability tending to one.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory
open UnivariateML.PearsonIV Asymptotics.GQuantileWald

namespace Asymptotics.PearsonIV.LocationScale

noncomputable section

variable {m ν : ℝ} {p q : V}

def base (m ν y : ℝ) := tilt m ν y - log (normalizer m ν)

def law (m ν : ℝ) (p : V) : Measure ℝ :=
  volume.withDensity fun x ↦ ENNReal.ofReal (exp (L (base m ν) x p))

theorem log_eq (m ν x : ℝ) (p : V) :
    L (base m ν) x p = logDensity (p 0) (p 1) m ν x := by
  unfold L base logDensity
  ring

theorem model_eq (m ν : ℝ) (hp : p ∈ D) :
    law m ν p = (model (p 0) (σ := p 1) hp).law !₂[m,ν] := by
  change 0 < p 1 at hp
  apply congrArg (fun f : ℝ → ENNReal ↦ volume.withDensity f)
  funext x
  rw [log_eq, logDensity_eq]
  rfl

theorem probability (hm : 1 / 2 < m) (ν : ℝ) (hp : p ∈ D) :
    IsProbabilityMeasure (law m ν p) := by
  rw [model_eq _ _ hp]
  exact (model (p 0) (σ := p 1) hp).isProbabilityMeasure_law (p := !₂[m,ν]) hm

theorem smooth (m ν : ℝ) : ContDiff ℝ 2 (base m ν) := by
  have ha : ContDiff ℝ 2 arctan := contDiff_arctan
  have hl : ContDiff ℝ 2 (fun y : ℝ ↦ log (1 + y^2)) := by
    fun_prop (disch := intro y; positivity)
  exact ((hl.neg.mul contDiff_const).sub (ha.mul contDiff_const)).sub contDiff_const

theorem cont (m ν : ℝ) (p : V) : Continuous (fun x ↦ L (base m ν) x p) :=
  ((smooth m ν).continuous.comp ((continuous_id.sub continuous_const).div_const _)).sub
    continuous_const

theorem full (m ν : ℝ) (p : V) : volume ≪ law m ν p :=
  withDensity_absolutelyContinuous' ((cont m ν p).measurable.exp.ennreal_ofReal.aemeasurable)
    (ae_of_all _ fun _ ↦ (ENNReal.ofReal_pos.mpr (exp_pos _)).ne')

theorem tail (hm : 1 / 2 < m) (ν : ℝ) :
    Tail (base m ν) (ceilingTerm m ν) (2*m) := by
  have hb (y : ℝ) :
      base m ν y ≤ ceilingTerm m ν - m * log (1 + y ^ 2) := by
    have hh := (neg_le_abs _).trans (arctan_mul_bound y ν)
    unfold base tilt ceilingTerm
    linarith
  refine ⟨(smooth m ν).continuous, by linarith, ?_, ?_⟩
  · exact fun y ↦ (hb y).trans (sub_le_self _ (mul_nonneg (by linarith)
      (log_nonneg (le_add_of_nonneg_right (sq_nonneg _)))))
  intro y hy
  have hlog := log_le_log (sq_pos_of_ne_zero (abs_ne_zero.mpr hy))
    (show |y| ^ 2 ≤ 1 + y ^ 2 by rw [sq_abs]; linarith)
  rw [log_pow, Nat.cast_ofNat] at hlog
  linarith only [hb y, mul_le_mul_of_nonneg_left hlog (show 0 ≤ m by linarith)]

theorem entropy (hm : 1 / 2 < m) (ν : ℝ) (hp : p ∈ D) :
    Integrable (fun x ↦ L (base m ν) x p) (law m ν p) := by
  let F := model (p 0) (σ := p 1) hp
  let u : V := !₂[m,ν]
  have hu : u ∈ F.domain := hm
  let _ := F.isProbabilityMeasure_law hu
  have hi := ((F.directional_partition_moments hu u).1.integrable (by norm_num)).sub
    (integrable_const (μ := F.law u) (F.partition u))
  rw [model_eq _ _ hp]
  have h : (fun x ↦ L (base m ν) x p) = (fun x ↦ F.logDensity x u) := by
    ext x
    rw [log_eq, show F.logDensity x u = _ from logDensity_eq _ hp x u]
    rfl
  rw [h]
  exact hi

theorem integral (m ν : ℝ) (p : V) (w : ℝ → ℝ) :
    (∫ x, w x ∂law m ν p) = ∫ x, exp (L (base m ν) x p) * w x := by
  rw [law, integral_withDensity_eq_integral_toReal_smul
    ((cont m ν p).measurable.exp.ennreal_ofReal)
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (exp_pos _).le, smul_eq_mul]

theorem integrable (m ν : ℝ) (p : V) (w : ℝ → ℝ) (_ : Continuous w)
    (h : Integrable (fun x ↦ exp (L (base m ν) x p) * w x)) :
    Integrable w (law m ν p) := by
  rw [law, integrable_withDensity_iff_integrable_smul'
    ((cont m ν p).measurable.exp.ennreal_ofReal)
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simpa only [ENNReal.toReal_ofReal (exp_pos _).le, smul_eq_mul] using h

theorem calibrated (hm : 1 / 2 < m) (ν : ℝ) (hp : p ∈ D) :
    Law (base m ν) p (law m ν p) := by
  refine ⟨fun x ↦ withDensity_absolutelyContinuous _ _ (measure_singleton x),
    entropy hm ν hp, ?_, ?_⟩
  · intro q hq
    let _ := probability hm ν hq
    have h (x : ℝ) : exp (L (base m ν) x p) *
        exp (L (base m ν) x q - L (base m ν) x p) = exp (L (base m ν) x q) * 1 := by
      rw [← exp_add, mul_one]
      congr 1
      ring
    rw [integral]
    simp_rw [h]
    rw [← integral m ν q (fun _ ↦ 1)]
    simp
  · intro q hq he
    have h : (fun x ↦ L (base m ν) x q) =ᵐ[volume] (fun x ↦ L (base m ν) x p) :=
      (full m ν p).ae_eq he
    exact identifiable (tail hm ν) hp hq
      (congrFun (Measure.eq_of_ae_eq h (cont m ν q) (cont m ν p)))

theorem consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (hm : 1 / 2 < m) (hp : p ∈ D) (sample : IIDSample P (law m ν p))
    {S : Set V} (hS : S ⊆ D) (ht : p ∈ S) (est : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample (L (base m ν)) S est) :
    Consistent P est.estimate p := by
  let _ := probability hm ν hp
  exact consistent_on (tail hm ν) (calibrated hm ν hp) hp sample hS ht est hmax

end
end Asymptotics.PearsonIV.LocationScale
end
