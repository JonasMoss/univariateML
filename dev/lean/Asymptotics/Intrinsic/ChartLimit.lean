module

public import Asymptotics.Intrinsic.ChartGaussian
import all Asymptotics.Intrinsic.Drift
import all Asymptotics.Intrinsic.Tangent
import Mathlib.Analysis.InnerProductSpace.Adjoint

set_option linter.style.header false

/-! # Returning to the reported parameter

## Deviations

The reported increment converges to zero in probability. This selects the
local branch. A whitened score and a linear change of coordinates are inputs.
The conclusion specifies the limiting law by a pushforward.
-/
@[expose] public section
open MeasureTheory ProbabilityTheory Filter Topology Real RealInnerProductSpace
namespace Asymptotics.Intrinsic
variable {Ω E : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    [NormedAddCommGroup E] [NormedSpace ℝ E] [FiniteDimensional ℝ E]
    [MeasurableSpace E] [BorelSpace E] {m : ℕ → Ω → E}

/-- Undo a first-order identity on a consistent branch, with no local inverse. -/
theorem undoChart {Ω' : Type*} [MeasurableSpace Ω'] {P' : Measure Ω'}
    [IsProbabilityMeasure P'] {G : Ω' → E} {g : E → E} (hz : g 0 = 0)
    (hg : HasFDerivAt g (ContinuousLinearMap.id ℝ E) 0)
    (hc : TendstoInMeasure P m atTop (fun _ ↦ 0))
    (hm : ∀ n, AEMeasurable (m n) P)
    (ht : TendstoInDistribution (fun (n : ℕ) ω ↦ √(n:ℝ) • g (m n ω)) atTop G (fun _ ↦ P) P') :
    TendstoInDistribution (fun (n : ℕ) ω ↦ √(n:ℝ) • m n ω) atTop G (fun _ ↦ P) P' := by
  refine limit_of_sub_tendstoInMeasure ht (fun n ↦ (hm n).const_smul _) ?_
  rw [tendstoInMeasure_iff_norm] at hc ⊢
  intro ε hε
  simp only [sub_zero] at hc ⊢
  refine tendsto_order.mpr ⟨fun _ h ↦ Eventually.of_forall fun _ ↦ h.trans_le bot_le, ?_⟩
  intro η hη
  have hd := ENNReal.half_pos hη.ne'
  obtain ⟨R,hR,hr⟩ := boundedInProbability_of_limit ht _ hd
  let t := ε / (2*(R+1))
  have ht' : 0 < t := by unfold t; positivity
  obtain ⟨b,hb,hb'⟩ := Metric.mem_nhds_iff.mp
    (hg.isLittleO.bound (lt_min (show (0:ℝ) < 1/2 by norm_num) ht'))
  filter_upwards [hr,(hc b hb).eventually (gt_mem_nhds hd)] with n hn hbn
  have hle := ENNReal.add_lt_add hn hbn
  rw [ENNReal.add_halves] at hle
  refine lt_of_le_of_lt ((measure_mono ?_).trans (measure_union_le _ _)) hle
  intro ω hw
  apply or_iff_not_imp_right.mpr
  intro h
  let y := m n ω
  have hy : ‖y‖ < b := lt_of_not_ge h
  have he := hb' (show y ∈ Metric.ball (0:E) b by simpa using hy)
  change ‖g y - g 0 - ContinuousLinearMap.id ℝ E (y-0)‖ ≤ _ at he
  simp only [hz,sub_zero,ContinuousLinearMap.id_apply,norm_sub_rev (g y)] at he
  have ha := he.trans (mul_le_mul_of_nonneg_right (min_le_left _ _) (norm_nonneg _))
  have hi : ‖y‖ ≤ 2*‖g y‖ := by linarith [norm_sub_norm_le y (g y)]
  have hj := he.trans (mul_le_mul_of_nonneg_right (min_le_right _ _) (norm_nonneg _))
  change ε ≤ ‖√(n:ℝ) • y - √(n:ℝ) • g y‖ at hw
  rw [← smul_sub,norm_smul] at hw
  change R < ‖√(n:ℝ) • g y‖
  rw [norm_smul]
  by_contra! hbad
  have hh := hw.trans (mul_le_mul_of_nonneg_left
    (hj.trans (mul_le_mul_of_nonneg_left hi ht'.le)) (norm_nonneg _))
  have heq : t*(2*(R+1)) = ε := div_mul_cancel₀ _ (by positivity)
  nlinarith only [hh,heq,ht',mul_le_mul_of_nonneg_left hbad ht'.le]

variable {X : Type*} [MeasurableSpace X] {μ ν : Measure X}
    {p : X → ℝ} {Q : Set (X → ℝ)} {d : ℕ} {s : X → EuclideanSpace ℝ (Fin d)}
local notation "V" => EuclideanSpace ℝ (Fin d)

/-- Ordinary likelihood on a regular branch with an integrable log gap.
The information form is (h,k) ↦ ⟪B h,B k⟫. -/
theorem logChartLimit [MeasurableSpace (Lp ℝ 2 μ)] [BorelSpace (Lp ℝ 2 μ)]
    [SecondCountableTopology (Lp ℝ 2 μ)]
    {f : E → X → ℝ} (B : E ≃L[ℝ] V)
    (hl : ν = μ.withDensity fun x ↦ ENNReal.ofReal (p x))
    (hq : ∀ q ∈ Q, Measurable q ∧ Integrable q μ ∧ (∀ x, 0 ≤ q x) ∧ (∫ x, q x ∂μ) = 1)
    (hs : Measurable s) (hmom : MemLp s 2 ν)
    (hiso : (∫ x, gram s x ∂ν) = ContinuousLinearMap.id ℝ V)
    (hc : ∀ v : V, (∫ x, ⟪s x, v⟫ ∂ν) = 0)
    (hz : f 0 = p)
    (hcover : ∀ b : ℝ, 0 < b → ∃ ρ : ℝ, 0 < ρ ∧ ∀ q ∈ Q, hellingerSq μ p q ≤ ρ^2 →
      ∃ y, ‖y‖ ≤ b ∧ f y = q)
    {δ : ℝ} (hδ : 0 < δ) (hQ : ∀ y, ‖y‖ ≤ δ → f y ∈ Q)
    (u : X → E → ℝ)
    (hu : ∀ᵐ x ∂μ, u x 0 = 0 ∧ HasFDerivAt (u x)
      ((innerSL ℝ (s x)).comp B.toContinuousLinearMap) 0 ∧
      ContinuousOn (u x) (Metric.closedBall 0 δ) ∧
      ∀ y, ‖y‖ ≤ δ → f y x = p x * exp (u x y))
    {W : X → ℝ} (hw : Integrable W μ)
    (hg : ∀ y, ‖y‖ ≤ δ → ∀ᵐ x ∂μ, f y x - p x - p x*u x y ≤ W x*‖y‖^2)
    (S : IIDSample P ν) (h : LocalVC μ p Q)
    (hcons : TendstoInMeasure P m atTop (fun _ ↦ 0))
    (hf : ∀ a η : ℝ, 0 < a → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ¬ Compares S p Q n ω (f (m n ω)) a} < η)
    (hm : ∀ n, AEMeasurable (m n) P)
    (hm' : ∀ n, AEMeasurable (fun ω ↦ scaled μ p n (f (m n ω))) P) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ √(n:ℝ) • m n ω) atTop B.symm (fun _ ↦ P)
      (multivariateGaussian (0 : V) 1) := by
  have hp := hq p (hz ▸ hQ 0 (by simpa using hδ.le))
  obtain ⟨J,hj⟩ := scoreFrame hl hp.1 hp.2.2.1 hs hmom hiso
  have H : FirstChart μ p Q f (J.toContinuousLinearMap.comp B.toContinuousLinearMap)
      (fun x ↦ √(p x) • (innerSL ℝ (s x)).comp B.toContinuousLinearMap) := by
    refine FirstChart.of_log hz hp.2.2.1 (fun y ↦ hj (B y)) hcover hδ hQ u
      (fun x ↦ (innerSL ℝ (s x)).comp B.toContinuousLinearMap) ?_ hw hg
    filter_upwards [hu] with x hx
    exact ⟨hx.1,hx.2.1,rfl,hx.2.2⟩
  have hd := H.dqm (fun q hq' ↦ ⟨(hq q hq').2.1,(hq q hq').2.2.1⟩)
  have ht := H.gaussian B J hj hl hq hs hmom hiso S hc h (fit:=fun n ω ↦ f (m n ω))
    (by
      intro ρ η hρ hη
      obtain ⟨b,hb,hb'⟩ := Metric.continuousAt_iff.mp hd.continuousAt ρ hρ
      rw [tendstoInMeasure_iff_measureReal_norm] at hcons
      filter_upwards [(hcons (min b δ) (lt_min hb hδ)).eventually (gt_mem_nhds hη)] with n hn
      refine lt_of_le_of_lt (measureReal_mono ?_) hn
      intro ω hω
      by_contra hy
      change ¬ min b δ ≤ ‖m n ω - 0‖ at hy
      rw [not_le,sub_zero,lt_min_iff] at hy
      have hi := hb' (show dist (m n ω) 0 < b by simpa using hy.1)
      rw [H.origin,dist_zero_right] at hi
      have hq' := hq _ (hQ _ hy.2.le)
      have hk := chord_sq hp.2.1 hp.2.2.1 hq'.2.1 hq'.2.2.1
      change ρ^2 < hellingerSq μ p (f (m n ω)) at hω
      nlinarith [norm_nonneg (chord μ p (f (m n ω)))]) hf hm'
  let R := B.symm.toContinuousLinearMap.comp J.toContinuousLinearMap.adjoint
  have hr (v : V) : R (J v) = B.symm v := congrArg B.symm (DFunLike.congr_fun J.adjoint_comp_self v)
  apply undoChart (g:=fun y ↦ R (chord μ p (f y))) (by rw [H.origin,map_zero]) _ hcons hm
  · refine (ht.continuous_comp R.continuous).congr (fun n ↦ ae_of_all _ fun ω ↦ ?_)
      (ae_of_all _ hr)
    exact map_smul R _ _
  · apply (R.hasFDerivAt.comp 0 hd).congr_fderiv
    ext y
    exact (hr (B y)).trans (B.symm_apply_apply y)

end Asymptotics.Intrinsic
end
