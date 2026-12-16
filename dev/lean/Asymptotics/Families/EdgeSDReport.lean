module

public import Asymptotics.Families.EdgeSD

set_option linter.style.header false

/-! # Two orders of broad-width fluctuation at fixed SD

With scaled narrow width A and broad width b, the variance equation
determines both n(b-1) and the second-order residual after subtracting
the linear term. At q = 0 the latter gives the first nonzero order of
the broad-width expansion. Both limits use only the Poisson winner.

## Deviations

The theorem assumes the joint moment report limit and the quadratic
constraint with probability tending to one. Widths use oriented units.
The quadratic identity works on either positive branch.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {L : ℝ → ℝ → ℝ} {φ : ℝ → ℝ} {c q v I : ℝ}
    {s : IIDSample P (halfLaw (L v) c)} {D A r : ℕ → Ω → ℝ}
    {a : (ℕ → ℝ) → Option (ℝ × ℝ)}

noncomputable def sdSample {ν : Measure ℝ} (s : IIDSample P ν) (l φ : ℝ → ℝ) (c q : ℝ)
    (D A r : ℕ → Ω → ℝ) (n : ℕ) (ω : Ω) :=
  let t := (n : ℝ) * (exp (r n ω / sqrt n) - 1)
  (fullSample s l φ c D A r n ω, t, n * (t + q / 2 * A n ω))

noncomputable def sdResult (l : ℝ → ℝ) (q : ℝ)
    (a : (ℕ → ℝ) → Option (ℝ × ℝ)) (w : ℕ → ℝ) :=
  let A := edgeWidth (a w)
  (momentResult l a (w, 0), -q / 2 * A, ((q / 2) ^ 2 - 1) / 2 * A ^ 2)

local notation "V" => ((ℝ × ℝ × ℝ × ℝ) × ℝ × ℝ)

private noncomputable def sdMap (q : ℝ) (p : V × ℝ) :=
  let A := p.1.1.2.1
  let b := exp (p.1.1.2.2.1 * p.2)
  let t := -(q * A * b + A ^ 2 * p.2 ^ 2) / (b + 1)
  (p.1, t, -(t ^ 2 + q * A * t + A ^ 2) / 2)

private theorem sdMap_cont (q : ℝ) : Continuous (sdMap q) := by
  unfold sdMap
  dsimp only
  fun_prop (disch := intro x; positivity)

private theorem sdMap_zero (l : ℝ → ℝ) (q : ℝ)
    (a : (ℕ → ℝ) → Option (ℝ × ℝ)) (w : ℕ → ℝ) :
    sdMap q (momentResult l a (w, 0), 0) = sdResult l q a w := by
  simp [sdMap, momentResult, sdResult]
  constructor <;> ring

private theorem sdMap_eq {n : ℕ} (hn : 0 < n) {x r : ℝ}
    (he : SDQuad q (x / n) (exp (r / sqrt n))) (p : V)
    (hx : p.1.2.1 = x) (hr : p.1.2.2.1 = r) :
    sdMap q (p, (sqrt n)⁻¹) =
      (p, n * (exp (r / sqrt n) - 1), n * (n * (exp (r / sqrt n) - 1) + q / 2 * x)) := by
  have hn' : 0 < (n : ℝ) := by positivity
  let b := exp (r / sqrt n)
  have hb : 0 < b := exp_pos _
  change b ^ 2 + q * (x / n) * b + (x / n) ^ 2 = 1 at he
  field_simp at he
  have ht : -(q * x * b + x ^ 2 / n) / (b + 1) = n * (b - 1) := by
    field_simp
    linear_combination -he
  have hu : -((n * (b - 1)) ^ 2 + q * x * (n * (b - 1)) + x ^ 2) / 2 =
      n * (n * (b - 1) + q / 2 * x) := by
    linear_combination -he / 2
  simp only [sdMap, hx, hr, ← div_eq_mul_inv, inv_pow, sq_sqrt (Nat.cast_nonneg n)]
  rw [ht, hu]

theorem sd_limit (h : Family L c v) (ha : Measurable a)
    (ht : TendstoInDistribution (fullSample s (L v) φ c D A r) atTop
      (momentResult (L v) a) (fun _ ↦ P) (limitLaw I))
    (hquad : Tendsto (fun n : ℕ ↦ P {ω | ¬ SDQuad q (A n ω / n)
      (exp (r n ω / sqrt n))}) atTop (𝓝 0)) :
    TendstoInDistribution (sdSample s (L v) φ c q D A r) atTop
      (sdResult (L v) q a) (fun _ ↦ P) spacingLaw := by
  have hm : Measurable (fun w ↦ momentResult (L v) a (w, 0)) :=
    (h.momentResult_meas (edgeResult_meas ha I)).comp (measurable_id.prodMk measurable_const)
  have hu : TendstoInDistribution (fullSample s (L v) φ c D A r)
      atTop (fun w ↦ momentResult (L v) a (w, 0)) (fun _ ↦ P) spacingLaw := by
    refine ⟨ht.forall_aemeasurable, hm.aemeasurable, ?_⟩
    convert ht.tendsto using 1
    apply congrArg
    apply Subtype.ext
    let f := fun w ↦ momentResult (L v) a (w, 0)
    change spacingLaw.map f =
      (spacingLaw.prod (multivariateGaussian 0 (scalarInfo I))).map (f ∘ Prod.fst)
    rw [← Measure.map_map hm measurable_fst, Measure.map_fst_prod, measure_univ, one_smul]
  have he : TendstoInMeasure P (fun n : ℕ ↦ fun _ ↦ (sqrt n)⁻¹) atTop (fun _ ↦ 0) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const) (ae_of_all _ fun _ ↦
      (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop)
  have hw := hu.continuous_comp_prodMk_of_tendstoInMeasure_const (sdMap_cont q)
    he (fun _ ↦ aemeasurable_const)
  simp only [sdMap_zero] at hw
  refine tendstoInDistribution_of_tendstoInMeasure_sub _ _ hw ?_ ?_
  · rw [tendstoInMeasure_iff_norm]
    intro ε hε
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hquad
      (Eventually.of_forall fun _ ↦ bot_le) ?_
    filter_upwards [eventually_gt_atTop 0] with n hn
    apply measure_mono
    intro ω hbad hex
    have heq : sdMap q (fullSample s (L v) φ c D A r n ω, (sqrt n)⁻¹) =
        sdSample s (L v) φ c q D A r n ω :=
      sdMap_eq hn hex _ rfl rfl
    simp [heq, hε.not_ge] at hbad
  · intro n
    have hr := (ht.forall_aemeasurable n).fst.snd.snd.fst
    have hA := (ht.forall_aemeasurable n).fst.snd.fst
    change AEMeasurable (r n) P at hr
    change AEMeasurable (A n) P at hA
    exact (ht.forall_aemeasurable n).prodMk (by fun_prop)

end Asymptotics.ThinEdge
