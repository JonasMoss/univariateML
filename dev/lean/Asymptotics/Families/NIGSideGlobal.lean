module

public import Asymptotics.Families.NIGSideDecision
public import Asymptotics.Families.NIGSideFinite
public import Asymptotics.Families.NIGSideOrientation
public import Asymptotics.Families.NIGLevyGain
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global estimator and likelihood gains at skew-Cauchy truth

Apply the theorem to the oriented and centered observations from
`sample`. The subspace is the full space, the plane of zero location
increments, or the line of scale increments. Both optimizations use
the same subspace. The two regular fits have the same limit. The
squared-gap scale and the refitted likelihood ratio use the same Lévy
total, independent of the regular score.

## Deviations

The theorem allows ties. It uses measurable maximizing choices with
arbitrary measurable fallbacks. Existence of such choices is proved
in `selection`, and `finite_iff` identifies the ordinary global fits.
-/

@[expose] public section
open Set Real MeasureTheory ProbabilityTheory Filter Topology
open UnivariateML.NIG2Escape
open Asymptotics.Face (highProbability)
namespace Asymptotics.NIGSide

variable {p : V} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {U : Submodule ℝ V} {f b : ℕ → Ω → Param}

private theorem physical (n : ℕ) {q : Param} (ha : 0 < q.2.1) (hb : |q.2.1| < q.1) :
    (n:ℝ)^2 * (q.1 - |q.2.1|) = root n q ^ 2 ∧
    n * q.2.2.1 * sqrt (q.1^2 - q.2.1^2) = coeff q * root n q := by
  rw [abs_of_pos ha] at hb ⊢
  have hg := sub_nonneg.mpr hb.le
  constructor
  · rw [root,gap,mul_pow,sq_sqrt hg]
  · rw [show q.1^2 - q.2.1^2 = (q.1 - q.2.1) * (2*q.2.1 + (q.1 - q.2.1)) by ring,
      sqrt_mul hg]
    change _ = q.2.2.1 * sqrt (2*q.2.1 + (q.1 - q.2.1)) * (n * sqrt (q.1 - q.2.1))
    ring

theorem global (hp : p ∈ domain) (hm : p 2 = 0) (s : IIDSample P (law p))
    (hf : ∀ n, Measurable (f n)) (hb : ∀ n, Measurable (b n))
    (hF : ∀ᶠ i in highProbability P, Wins s U false i.1 i.2 (f i.1 i.2))
    (hB : ∀ᶠ i in highProbability P, Wins s U true i.1 i.2 (b i.1 i.2)) :
    letI := NIGLevyLaw.probability (H_pos hp)
    TendstoInDistribution (report s f b) atTop (result hp U) (fun _ ↦ P)
      ((NIGContinuationIGLaw.law (H p) 0).prod (multivariateGaussian 0 (information p))) := by
  let := NIGLevyLaw.probability (H_pos hp)
  have ht := joint hp hm s (scoreMoments hp)
  have ho : IsOpen {x : ℝ × V | 0 < x.1} := isOpen_lt continuous_const continuous_fst
  have hy : ∀ᵐ x ∂(NIGContinuationIGLaw.law (H p) 0).prod
      (multivariateGaussian 0 (information p)), 0 < x.1 :=
    (Measure.quasiMeasurePreserving_fst.ae (NIGLevyLaw.positive_side (H p)))
  apply Face.compact_limit ht ho hy (result_measurable hp U)
    (fun _ hx ↦ result_continuousAt hp U hx) (report_aemeasurable hp s hf hb)
  rintro F hF' ⟨S,z⟩ (hS : 0 < S) hx
  have hs : Tendsto (sumStat s) (F : Filter _) (𝓝 S) := (continuous_fst.tendsto _).comp hx
  have hz : Tendsto (Z s) (F : Filter _) (𝓝 z) := (continuous_snd.tendsto _).comp hx
  obtain ⟨hv,hr,hg⟩ := decision (q:=fun i ↦ f i.1 i.2) hp hF' hS hs hz hF
  obtain ⟨hu,_,hk⟩ := decision (q:=fun i ↦ b i.1 i.2) hp hF' hS hs hz hB
  have ht' := hr.pow 2
  rw [radius_sq hp] at ht'
  have hc := (coeff_limit ((consistent (q:=fun i ↦ f i.1 i.2) hp hF).mono_left hF')).mul hr
  rw [slope_radius hp] at hc
  have hl := (hg.sub hk).const_mul 2
  rw [twice_gain hp hS] at hl
  have hd := hg.const_mul 2
  let v := best (curvature hp) U z
  have he : 2 * value p (J p) S z v (radius p false S) =
      H p / S - 2 * Face.criterion (J p) z v := by
    have hh := twice_gain hp hS (J p) z v
    rw [radius_side] at hh
    simp only [value,mul_zero,zero_pow (by decide : 2 ≠ 0),sub_zero,add_zero] at hh ⊢
    linarith
  rw [he] at hd
  apply (hx.prodMk_nhds (hv.prodMk_nhds (hu.prodMk_nhds (ht'.prodMk_nhds
    (hc.prodMk_nhds (hl.prodMk_nhds hd)))))).congr'
  filter_upwards [(finite hp s U).filter_mono hF',hF.filter_mono hF'] with i hi hw
  obtain ⟨ha,hb'⟩ := hi.2 _ hw
  obtain ⟨ht'',hc'⟩ := physical i.1 ha hb'
  rw [report,ht'',hc']
  rfl

end Asymptotics.NIGSide
