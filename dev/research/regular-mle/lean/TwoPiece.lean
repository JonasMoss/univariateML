import Mathlib.MeasureTheory.Measure.SeparableMeasure
import Asymptotics.Families.TwoPieceNormalHeld
import Asymptotics.Intrinsic.LogCrossing
import Asymptotics.Intrinsic.ParameterChart
import Asymptotics.Intrinsic.ScoreChart

/-! # Two-piece normal pilot in reported coordinates

## Deviations
Uses the existing near-MLE and consistency definitions. The limit is a
Gaussian pushforward before matrix covariance conversion.
-/
open Real MeasureTheory Filter Topology ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.TwoPieceNormalRegular
open Intrinsic
open UnivariateML.TwoPieceNormal (halfMean)

private noncomputable def piece (u : V × ℝ) (x : ℝ) :=
  exp (log (halfMean/(u.1 1+u.1 2)) - (x-u.1 0)^2/(2*u.2^2))

private theorem pieces : AlternationBound piece 3 := by
  apply ComparisonRoots.alternation (K:=2)
  apply normal_comparisons
  intro u
  refine ⟨2*u.1 0/(2*u.2^2), -1/(2*u.2^2),
    log (halfMean/(u.1 1+u.1 2)) - (u.1 0)^2/(2*u.2^2),fun x ↦ ?_⟩
  unfold piece
  congr 1
  ring

/-- Three blocks of four alternating observations would each contain a
different break. Only two breaks are available. -/
theorem twoPieceAlternation : AlternationBound (fun p x ↦ density x p) 11 := by
  intro p q n x hx hw
  by_contra! hn
  let k (p : V) := chart p 0
  have split (j : ℕ) (hj : j+3 < n) (he : j%2=0) :
      (x ⟨j,by omega⟩ < k p ∧ k p ≤ x ⟨j+3,hj⟩) ∨
      (x ⟨j,by omega⟩ < k q ∧ k q ≤ x ⟨j+3,hj⟩) := by
    by_contra! h
    let y (i : Fin 4) := x ⟨j+i.val,by omega⟩
    have hy : StrictMono y := fun i l hil ↦ hx (Fin.mk_lt_mk.mpr (by omega))
    have branch (v : V) (hv : x ⟨j,by omega⟩ < k v → x ⟨j+3,hj⟩ < k v) :
        ∃ u, ∀ i, density (y i) v = piece u (y i) := by
      refine ⟨(chart v,if y 0 < k v then chart v 1 else chart v 2),fun i ↦ ?_⟩
      have hi : y i < k v ↔ y 0 < k v :=
        ⟨fun h ↦ (hy.monotone (Fin.zero_le i)).trans_lt h,
         fun h ↦ (hy.monotone (show i ≤ 3 by omega)).trans_lt (hv h)⟩
      unfold density naturalDensity piece
      rw [naturalLog_eq]
      simp only [k] at hi ⊢
      simp only [hi]
    obtain ⟨u,hu⟩ := branch p h.1
    obtain ⟨v,hv⟩ := branch q h.2
    have h4 := pieces u v y hy (by
      intro i
      rw [← hu,← hv]
      have hm : (j+i.val)%2 = i.val%2 := by omega
      simpa only [hm] using hw ⟨j+i.val,by omega⟩)
    omega
  have h34 : x ⟨3,by omega⟩ < x ⟨4,by omega⟩ := hx (Fin.mk_lt_mk.mpr (by decide))
  have h78 : x ⟨7,by omega⟩ < x ⟨8,by omega⟩ := hx (Fin.mk_lt_mk.mpr (by decide))
  have h38 := h34.trans ((hx (show (⟨4,by omega⟩ : Fin n) < ⟨7,by omega⟩ from Fin.mk_lt_mk.mpr (by decide))).trans h78)
  rcases split 0 (by omega) rfl with h0|h0 <;>
    rcases split 4 (by omega) rfl with h4|h4 <;>
    rcases split 8 (by omega) rfl with h8|h8 <;> grind

noncomputable def trial (p : V) (x : ℝ) := density x p
local notation "L" => Lp ℝ 2 (volume : Measure ℝ)
local notation "Z" => EuclideanSpace ℝ (Fin (Module.finrank ℝ V))

set_option maxHeartbeats 650000 in
theorem pilot {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : V} (hp : p ∈ domain) (S : IIDSample P (law p)) (m : ℕ → Ω → V)
    (hcons : TendstoInMeasure P m atTop (fun _ ↦ 0))
    (hf : ∀ a η : ℝ, 0 < a → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ¬ Compares S (trial p) (trial '' domain) n ω (trial (p + m n ω)) a} < η)
    (hm : ∀ n, AEMeasurable (m n) P) :
    ∃ (B : V ≃L[ℝ] Z) (J : Z →ₗᵢ[ℝ] L),
      HasFDerivAt (fun h ↦ chord volume (trial p) (trial (p+h)))
        (J.toContinuousLinearMap.comp B.toContinuousLinearMap) 0 ∧
      TendstoInDistribution (fun (n : ℕ) ω ↦ √(n:ℝ) • m n ω) atTop B.symm (fun _ ↦ P)
        (multivariateGaussian (0 : Z) 1) := by
  let : Fact ((2 : ENNReal) ≠ ⊤) := ⟨by norm_num⟩
  borelize (↥L)
  obtain ⟨r,hr,hsub,B,hB,hE,_⟩ := local_score_envelopes hp
  obtain ⟨C,a,hC,ha,hD⟩ := compact_density_envelope (isCompact_closedBall p r) hsub
  obtain ⟨_,hi⟩ := Chaining.quadraticScoreEnvelope hB C (weight_integrable hp 8)
    (Asymptotics.Burr.integrable_tail_pow 4 ha)
  have mem (y : V) (hy : ‖y‖ ≤ r) : p+y ∈ Metric.closedBall p r := by
    simpa [Metric.mem_closedBall,dist_eq_norm] using hy
  let f := fun y ↦ trial (p+y)
  have hz : f 0 = trial p := by simp [f]
  have hQ : ∀ y, ‖y‖ ≤ r → f y ∈ trial '' domain :=
    fun y hy ↦ ⟨_,hsub (mem y hy),rfl⟩
  obtain ⟨H,hd⟩ := RootPatch.of_score (fun x y ↦ innerSL ℝ (gradient x (p+y))) hz hr hQ hi (by
    filter_upwards [] with x y hy
    refine ⟨density_pos x _,?_,?_⟩
    · have ht : HasFDerivAt (fun z ↦ p+z) (ContinuousLinearMap.id ℝ V) y :=
        (hasFDerivAt_id y).const_add p
      have hd := (density_deriv x (hsub (mem y hy))).comp y ht
      simpa only [f,trial,Function.comp_def,ContinuousLinearMap.comp_id] using hd
    · rw [innerSL_apply_norm]
      exact mul_le_mul (hD x _ (mem y hy)) (pow_le_pow_left₀ (norm_nonneg _) (hE x _ (mem y hy)) 2)
        (sq_nonneg _) (by positivity))
  refine H.parameterLimit hz (hd.mono fun _ h ↦ h.differentiableAt) ?_ rfl ?_ S
    ⟨r,hr,11,?_⟩ hcons hf hm
  · intro v hv
    have he : (fun x ↦ ⟪gradient x p,v⟫) =ᵐ[volume] fun _ ↦ (0:ℝ) := by
      filter_upwards [hd,hv] with x hx he
      unfold pointDerivative at he
      rw [hx.fderiv,smul_apply,smul_eq_mul,add_zero] at he
      exact (mul_eq_zero.mp he).resolve_left (sqrt_pos.mpr (density_pos x p)).ne'
    exact gradient_independent hp (congrFun
      (Measure.eq_of_ae_eq he ((gradient_continuous p).inner continuous_const) continuous_const))
  · rintro _ ⟨q,hq,rfl⟩
    exact ⟨(density_continuous q).measurable,density_integrable hq,
      fun x ↦ (density_pos x q).le,density_integral hq⟩
  · intro α _ x u hs
    apply (twoPieceAlternation.transform Real.sqrt Real.sqrt_monotone).vc x u
    intro T
    obtain ⟨y,hy⟩ := hs T
    exact ⟨p+y.val,hy⟩

theorem reported {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : V} (hp : p ∈ domain) (S : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hf : NearLocal.NearMaximizes S logDensity domain m) :
    Consistent P m.estimate p ∧
    ∃ (B : V ≃L[ℝ] Z) (J : Z →ₗᵢ[ℝ] L),
      HasFDerivAt (fun h ↦ chord volume (trial p) (trial (p+h)))
        (J.toContinuousLinearMap.comp B.toContinuousLinearMap) 0 ∧
      TendstoInDistribution (rootNError m.estimate p) atTop B.symm (fun _ ↦ P)
        (multivariateGaussian (0 : Z) 1) := by
  have hc := near_mle_consistent hp S m hf
  refine ⟨hc,pilot hp S (fun n ω ↦ m.estimate n ω - p) ?_ ?_
    (fun n ↦ ((m.measurable_estimate n).sub_const p).aemeasurable)⟩
  · unfold Consistent at hc
    rw [tendstoInMeasure_iff_norm] at hc ⊢
    simpa only [sub_zero] using hc
  intro a η ha hη
  have ht := (ENNReal.tendsto_toReal ENNReal.zero_ne_top).comp (hf a ha)
  rw [ENNReal.toReal_zero] at ht
  filter_upwards [ht.eventually (gt_mem_nhds hη)] with n hn
  refine lt_of_le_of_lt (measureReal_mono ?_) hn
  intro ω hw h
  apply hw
  rw [add_sub_cancel]
  refine ⟨⟨_,h.1,rfl⟩,fun _ _ ↦ ⟨density_pos _ _,density_pos _ _⟩,?_⟩
  rintro _ ⟨q,hq,rfl⟩ _
  have hg (v : V) : gain S (trial p) n ω (trial v) =
      sampleLogLikelihood S logDensity n ω v - sampleLogLikelihood S logDensity n ω p := by
    have he (x : ℝ) (t : V) : log (trial t x) = logDensity x t := Real.log_exp _
    simp only [gain,he,Finset.sum_sub_distrib,sampleLogLikelihood]
  rw [hg,hg]
  linarith only [h.2 q hq]

#print axioms twoPieceAlternation
#print axioms pilot
#print axioms reported
end Asymptotics.TwoPieceNormalRegular
