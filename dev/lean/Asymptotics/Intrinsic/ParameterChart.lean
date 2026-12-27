module

public import Asymptotics.Intrinsic.PointwiseChart
public import Asymptotics.Intrinsic.ChartLimit
import all Asymptotics.Intrinsic.Drift
import all Asymptotics.Intrinsic.Tangent
import Mathlib.Analysis.InnerProductSpace.Adjoint

set_option linter.style.header false

/-! # Localizing an ordinary fit by parameter consistency

## Deviations

The fitted parameter increment must converge to zero in probability.
The VC specialization uses one parameter ball. Only the parameter must be a.e. measurable.
The proof localizes the chord to a measurable ball. The limiting covariance is specified through
an invertible linear map whose Gram form is the root information.
-/
@[expose] public section
open MeasureTheory ProbabilityTheory Filter Topology Real RealInnerProductSpace
namespace Asymptotics.Intrinsic
variable {X E : Type*} [MeasurableSpace X] {μ ν : Measure X}
    [NormedAddCommGroup E] [NormedSpace ℝ E] [FiniteDimensional ℝ E]
    {p : X → ℝ} {Q : Set (X → ℝ)} {f : E → X → ℝ}
local notation "L" => Lp ℝ 2 μ
local notation "V" => EuclideanSpace ℝ (Fin (Module.finrank ℝ E))

/-- Only the image of a small parameter ball is needed for comparison. -/
theorem RootPatch.restrict (H : RootPatch μ p Q f) (hz : f 0 = p)
    (hdiff : ∀ᵐ x ∂μ, DifferentiableAt ℝ (fun h ↦ 2 * (√(f h x) - √(p x))) 0)
    (hrank : ∀ v, (∀ᵐ x ∂μ, pointDerivative p f x v = 0) → v = 0)
    (hq : ∀ q ∈ Q, Measurable q ∧ Integrable q μ ∧ ∀ x, 0 ≤ q x)
    {a : ℝ} (ha : 0 < a) :
    ∃ r : ℝ, 0 < r ∧ r ≤ a ∧ ∃ A : E →L[ℝ] L, Function.Injective A ∧
      f '' Metric.closedBall 0 r ⊆ Q ∧
      FirstChart μ p (f '' Metric.closedBall 0 r) f A (pointDerivative p f) := by
  obtain ⟨A,hv,hd⟩ := H.linearize hz hdiff (fun q h ↦ (hq q h).1)
  have hi := injective_of_rank hv hrank
  have ht := FirstChart.dqm_of_patch hz hv hd H (fun q h ↦ (hq q h).2)
  obtain ⟨δ,W,hδ,hw,hQ,hc,henv⟩ := H
  have hp := (hq p (hz ▸ hQ 0 (by simpa using hδ.le))).2
  obtain ⟨C,b,hC,hb,hinv⟩ := FirstChart.inverse_bound hz ht hi hp
  let r := min a (min δ b)
  have hr : 0 < r := lt_min ha (lt_min hδ hb)
  have hrδ : r ≤ δ := (min_le_right _ _).trans (min_le_left _ _)
  refine ⟨r,hr,min_le_left _ _,A,hi,?_,hz,hv,hd,?_,r,W,hr,hw,?_,?_,?_⟩
  · rintro _ ⟨y,hy,rfl⟩
    exact hQ y (le_trans (by simpa using hy) hrδ)
  · intro ε hε
    refine ⟨ε/C,by positivity,?_⟩
    rintro _ ⟨y,hy,rfl⟩ hdist
    have hyr : ‖y‖ ≤ r := by simpa using hy
    have hrb : r ≤ b := (min_le_right _ _).trans (min_le_right _ _)
    have h := hinv y (hyr.trans hrb) (hq _ (hQ y (hyr.trans hrδ))).2 _ (by positivity) hdist
    exact ⟨y,h.trans_eq (mul_div_cancel₀ ε hC.ne'),rfl⟩
  · exact fun y hy ↦ ⟨y,by simpa using hy,rfl⟩
  · exact hc.mono fun _ hx ↦ hx.mono (Metric.closedBall_subset_closedBall hrδ)
  · exact fun y hy ↦ henv y (hy.trans hrδ)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    [MeasurableSpace E] [BorelSpace E] {m : ℕ → Ω → E}

omit [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E] [NormedSpace ℝ E] in
theorem compares_on_ball (S : IIDSample P ν)
    (hcons : TendstoInMeasure P m atTop (fun _ ↦ 0))
    (hf : ∀ a η : ℝ, 0 < a → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ¬ Compares S p Q n ω (f (m n ω)) a} < η)
    {g : E → X → ℝ} {r : ℝ} (heq : ∀ y ∈ Metric.closedBall 0 r, g y = f y)
    (hr : 0 < r) (hsub : f '' Metric.closedBall 0 r ⊆ Q) :
    ∀ a η : ℝ, 0 < a → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ¬ Compares S p (f '' Metric.closedBall 0 r) n ω (g (m n ω)) a} < η := by
  intro a η ha hη
  rw [tendstoInMeasure_iff_measureReal_norm] at hcons
  filter_upwards [(hcons r hr).eventually (gt_mem_nhds (half_pos hη)),
    hf a _ ha (half_pos hη)] with n hn he
  refine lt_of_le_of_lt (measureReal_mono ?_) ((measureReal_union_le _ _).trans_lt
    ((add_lt_add hn he).trans_eq (add_halves η)))
  intro ω hw
  apply or_iff_not_imp_right.mpr
  intro h
  by_contra hy
  change ¬ r ≤ ‖m n ω - 0‖ at hy
  change ¬ ¬ Compares S p Q n ω (f (m n ω)) a at h
  obtain ⟨_,hp,hc⟩ := not_not.mp h
  have hmem : m n ω ∈ Metric.closedBall 0 r := by
    simpa [Metric.mem_closedBall,dist_eq_norm] using (not_le.mp hy).le
  apply hw
  rw [heq _ hmem]
  exact ⟨⟨m n ω,hmem,rfl⟩,
    hp,fun u hu ↦ hc u (hsub hu)⟩

/-- Consistency selects the branch. No global Hellinger cover is required. -/
theorem RootPatch.parameterLimit_of_complexity [MeasurableSpace L] [BorelSpace L]
    [SecondCountableTopology L]
    (H : RootPatch μ p Q f) (hz : f 0 = p)
    (hdiff : ∀ᵐ x ∂μ, DifferentiableAt ℝ (fun h ↦ 2 * (√(f h x) - √(p x))) 0)
    (hrank : ∀ v, (∀ᵐ x ∂μ, pointDerivative p f x v = 0) → v = 0)
    (hl : ν = μ.withDensity fun x ↦ ENNReal.ofReal (p x))
    (hq : ∀ q ∈ Q, Measurable q ∧ Integrable q μ ∧ (∀ x, 0 ≤ q x) ∧ (∫ x, q x ∂μ) = 1)
    (S : IIDSample P ν)
    {a : ℝ} (ha : 0 < a)
    (hcomp : ∀ r : ℝ, 0 < r → r ≤ a → ∀ A : E →L[ℝ] L, Function.Injective A →
      f '' Metric.closedBall 0 r ⊆ Q →
      FirstChart μ p (f '' Metric.closedBall 0 r) f A (pointDerivative p f) →
      RootComplexity μ ν p (f '' Metric.closedBall 0 r))
    (hcons : TendstoInMeasure P m atTop (fun _ ↦ 0))
    (hf : ∀ a η : ℝ, 0 < a → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ¬ Compares S p Q n ω (f (m n ω)) a} < η)
    (hm : ∀ n, AEMeasurable (m n) P) :
    ∃ (B : E ≃L[ℝ] V) (J : V →ₗᵢ[ℝ] L),
      HasFDerivAt (fun h ↦ chord μ p (f h))
        (J.toContinuousLinearMap.comp B.toContinuousLinearMap) 0 ∧
      TendstoInDistribution (fun (n : ℕ) ω ↦ √(n:ℝ) • m n ω) atTop B.symm (fun _ ↦ P)
        (multivariateGaussian (0 : V) 1) := by
  classical
  obtain ⟨δ,W,hδ,hw,hQ,hb⟩ := FirstChart.simultaneous_of_patch H
  have hpQ : p ∈ Q := hz ▸ hQ 0 (by simpa using hδ.le)
  obtain ⟨r,hr,hrmin,A,hi,hsub,C⟩ := H.restrict hz hdiff hrank
    (fun q h ↦ ⟨(hq q h).1,(hq q h).2.1,(hq q h).2.2.1⟩) (lt_min ha hδ)
  obtain ⟨hra,hrδ⟩ := le_min_iff.mp hrmin
  have h : RootComplexity μ ν p (f '' Metric.closedBall 0 r) := hcomp r hr hra A hi hsub C
  have hp := hq p hpQ
  let K := Metric.closedBall (0:E) δ
  let g := K.piecewise f (fun _ ↦ p)
  have heq (y) (hy : y ∈ K) : g y = f y := Set.piecewise_eq_of_mem _ _ _ hy
  have hc : ContinuousOn (fun y ↦ chord μ p (f y)) K := by
    apply continuousOn_iff_continuous_domRestrict.mpr
    exact (FirstChart.continuous_sections (fun q h ↦ ⟨(hq q h).2.1,(hq q h).2.2.1⟩)
      hpQ hw hQ hb (fun i : K ↦ i.val) continuous_subtype_val
      (fun i ↦ by simpa only [K,Metric.mem_closedBall,dist_zero_right] using i.property)).1
  have hg : Measurable (fun y ↦ chord μ p (g y)) := by
    convert hc.measurable_piecewise
      (continuousOn_const (c:=chord μ p p)) measurableSet_closedBall using 1
    funext y
    simp only [g,Set.piecewise]
    split <;> rfl
  have hm' (n : ℕ) : AEMeasurable (fun ω ↦ scaled μ p n (g (m n ω))) P :=
    (hg.comp_aemeasurable (hm n)).const_smul (√(n:ℝ))
  have hd := C.dqm (fun q hq' ↦ ⟨(hq q (hsub hq')).2.1,(hq q (hsub hq')).2.2.1⟩)
  obtain ⟨B,J,he,ht⟩ := C.gaussian_of_rank_complexity hi hl
    (fun q hq' ↦ hq q (hsub hq')) S h (fit:=fun n ω ↦ g (m n ω))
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
      rw [C.origin,dist_zero_right] at hi
      have hq' := hq _ (hQ _ hy.2.le)
      have hk := chord_sq hp.2.1 hp.2.2.1 hq'.2.1 hq'.2.2.1
      change ρ^2 < hellingerSq μ p (g (m n ω)) at hω
      rw [heq _ (by simpa [K] using hy.2.le)] at hω
      nlinarith [norm_nonneg (chord μ p (f (m n ω)))]) (compares_on_ball S hcons hf
        (fun y hy ↦ heq y (Metric.closedBall_subset_closedBall hrδ hy)) hr hsub) hm'
  rw [he] at hd
  refine ⟨B,J,hd,?_⟩
  have hdg : HasFDerivAt (fun y ↦ chord μ p (g y))
      (J.toContinuousLinearMap.comp B.toContinuousLinearMap) 0 := by
    apply hd.congr_of_eventuallyEq
    filter_upwards [Metric.closedBall_mem_nhds (0:E) hδ] with y hy
    rw [heq _ hy]
  let R := B.symm.toContinuousLinearMap.comp J.toContinuousLinearMap.adjoint
  have hr (v : V) : R (J v) = B.symm v := congrArg B.symm (DFunLike.congr_fun J.adjoint_comp_self v)
  apply undoChart (g:=fun y ↦ R (chord μ p (g y)))
    (by rw [heq _ (Metric.mem_closedBall_self hδ.le),C.origin,map_zero]) _ hcons hm
  · refine (ht.continuous_comp R.continuous).congr (fun n ↦ ae_of_all _ fun ω ↦ ?_)
      (ae_of_all _ hr)
    exact map_smul R _ _
  · apply (R.hasFDerivAt.comp 0 hdg).congr_fderiv
    ext y
    exact (hr (B y)).trans (B.symm_apply_apply y)

/-- Consistency selects the branch. No global Hellinger cover is required. -/
theorem RootPatch.parameterLimit [MeasurableSpace L] [BorelSpace L]
    [SecondCountableTopology L]
    (H : RootPatch μ p Q f) (hz : f 0 = p)
    (hdiff : ∀ᵐ x ∂μ, DifferentiableAt ℝ (fun h ↦ 2 * (√(f h x) - √(p x))) 0)
    (hrank : ∀ v, (∀ᵐ x ∂μ, pointDerivative p f x v = 0) → v = 0)
    (hl : ν = μ.withDensity fun x ↦ ENNReal.ofReal (p x))
    (hq : ∀ q ∈ Q, Measurable q ∧ Integrable q μ ∧ (∀ x, 0 ≤ q x) ∧ (∫ x, q x ∂μ) = 1)
    (S : IIDSample P ν)
    (hvc : ∃ a : ℝ, 0 < a ∧ ∃ d : ℕ,
      VCSubgraph (fun y : Metric.closedBall (0:E) a ↦ fun x ↦ √(f y.val x)) d)
    (hcons : TendstoInMeasure P m atTop (fun _ ↦ 0))
    (hf : ∀ a η : ℝ, 0 < a → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ¬ Compares S p Q n ω (f (m n ω)) a} < η)
    (hm : ∀ n, AEMeasurable (m n) P) :
    ∃ (B : E ≃L[ℝ] V) (J : V →ₗᵢ[ℝ] L),
      HasFDerivAt (fun h ↦ chord μ p (f h))
        (J.toContinuousLinearMap.comp B.toContinuousLinearMap) 0 ∧
      TendstoInDistribution (fun (n : ℕ) ω ↦ √(n:ℝ) • m n ω) atTop B.symm (fun _ ↦ P)
        (multivariateGaussian (0 : V) 1) := by
  obtain ⟨a,ha,d,hv⟩ := hvc
  refine H.parameterLimit_of_complexity hz hdiff hrank hl hq S ha ?_ hcons hf hm
  intro r _ hra _ _ _ _
  have h : LocalVC μ p (f '' Metric.closedBall 0 r) := by
    refine ⟨1,one_pos,d,?_⟩
    intro α _ x u hs
    apply hv x u
    intro T
    obtain ⟨⟨q,⟨y,hy,rfl⟩,_⟩,ht⟩ := hs T
    exact ⟨⟨y,Metric.closedBall_subset_closedBall hra hy⟩,ht⟩
  intro _ _ _ _ _ _ Hflat
  exact Hflat.entropy_of_vc h

end Asymptotics.Intrinsic
end
