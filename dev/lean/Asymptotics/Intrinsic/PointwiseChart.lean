module

public import Asymptotics.Intrinsic.RegularChart
import all Asymptotics.Intrinsic.Drift
import Mathlib.Analysis.Calculus.LineDeriv.Basic

set_option linter.style.header false

/-! # A Gaussian limit from pointwise derivatives alone

## Deviations

The chart is finite dimensional. Rank is tested by almost everywhere
vanishing of directional derivatives. The envelope may have a different
exceptional set for each increment. Chart coverage, local complexity
and the statistical assumptions of RegularChart are retained.
-/
@[expose] public section
open MeasureTheory ProbabilityTheory Filter Topology Real
namespace Asymptotics.Intrinsic
variable {X E : Type*} [MeasurableSpace X] {μ : Measure X}
    [NormedAddCommGroup E] [NormedSpace ℝ E]
    {g : E → X → ℝ} {D : X → E →L[ℝ] ℝ} {δ : ℝ} {W : X → ℝ}

/-- Along one ray a countable sequence suffices for both measurability
and the envelope bound. No common null set across rays is needed. -/
theorem direction_memLp (hz : ∀ x, g 0 x = 0)
    (hd : ∀ᵐ x ∂μ, HasFDerivAt (fun h ↦ g h x) (D x) 0)
    (hδ : 0 < δ) (hw : Integrable W μ)
    (hm : ∀ h, ‖h‖ ≤ δ → Measurable (g h))
    (hb : ∀ h, ‖h‖ ≤ δ → ∀ᵐ x ∂μ, (g h x)^2 ≤ W x * ‖h‖^2) (v : E) :
    MemLp (fun x ↦ D x v) 2 μ := by
  have hall : ∀ᶠ t : ℝ in 𝓝[>] 0, 0 < t ∧ ‖t • v‖ ≤ δ := by
    have ht : Tendsto (fun t : ℝ ↦ t • v) (𝓝[>] 0) (𝓝 0) := by
      have hc : Continuous (fun t : ℝ ↦ t • v) := continuous_id.smul continuous_const
      simpa using (hc.tendsto 0).mono_left (nhdsWithin_le_nhds (s := Set.Ioi (0:ℝ)))
    filter_upwards [self_mem_nhdsWithin,ht.eventually (Metric.closedBall_mem_nhds (0:E) hδ)]
      with t ht' hv using ⟨ht',by simpa using hv⟩
  obtain ⟨t,ht,htv⟩ := exists_seq_forall_of_frequently hall.frequently
  let q (n : ℕ) (x : X) := (t n)⁻¹ * g (t n • v) x
  have hlim : ∀ᵐ x ∂μ, Tendsto (fun n ↦ q n x) atTop (𝓝 (D x v)) := by
    filter_upwards [hd] with x hx
    simpa only [Function.comp_def,zero_add,hz,sub_zero,smul_eq_mul,q] using
      ((hx.hasLineDerivAt v).tendsto_slope_zero_right.comp ht)
  have hmeas : AEStronglyMeasurable (fun x ↦ D x v) μ :=
    aestronglyMeasurable_of_tendsto_ae atTop (f := q)
      (fun n ↦ (measurable_const.mul (hm _ (htv n).2)).aestronglyMeasurable) hlim
  apply (memLp_two_iff_integrable_sq hmeas).mpr
  apply (hw.mul_const (‖v‖^2)).mono' (hmeas.pow 2)
  filter_upwards [hlim,ae_all_iff.mpr (fun n ↦ hb _ (htv n).2)] with x hx hb'
  change ‖(D x v)^2‖ ≤ W x * ‖v‖^2
  rw [Real.norm_of_nonneg (sq_nonneg _)]
  apply le_of_tendsto (hx.pow 2)
  refine Eventually.of_forall fun n ↦ ?_
  have he := hb' n
  have hp := (htv n).1
  rw [norm_smul,Real.norm_of_nonneg hp.le,mul_pow] at he
  change ((t n)⁻¹ * g (t n • v) x)^2 ≤ _
  rw [mul_pow,inv_pow,inv_mul_le_iff₀ (by positivity)]
  exact he.trans_eq (by ring)

variable [FiniteDimensional ℝ E] {p : X → ℝ} {Q : Set (X → ℝ)} {f : E → X → ℝ}
local notation "L" => Lp ℝ 2 μ
local notation "V" => EuclideanSpace ℝ (Fin (Module.finrank ℝ E))

/-- Pointwise linearity descends to classes modulo almost everywhere equality. -/
theorem assemble_derivative (hm : ∀ v, MemLp (fun x ↦ D x v) 2 μ) :
    ∃ A : E →L[ℝ] L, ∀ v, ⇑(A v) =ᵐ[μ] fun x ↦ D x v := by
  let a (v : E) := (hm v).toLp (fun x ↦ D x v)
  have hv (v) : ⇑(a v) =ᵐ[μ] fun x ↦ D x v := (hm v).coeFn_toLp
  let A : E →ₗ[ℝ] L :=
    { toFun := a
      map_add' := by
        intro u v
        apply Lp.ext
        filter_upwards [hv (u+v),Lp.coeFn_add (a u) (a v),hv u,hv v] with x he ha hu hw
        simp only [he,ha,Pi.add_apply,hu,hw,map_add]
      map_smul' := by
        intro t v
        apply Lp.ext
        filter_upwards [hv (t • v),Lp.coeFn_smul t (a v),hv v] with x he ha hw
        simp only [RingHom.id_apply,he,ha,Pi.smul_apply,hw,map_smul] }
  exact ⟨A.toContinuousLinearMap,hv⟩

/-- Root regularity before imposing rank. -/
structure PointwiseChart (μ : Measure X) (p : X → ℝ) (Q : Set (X → ℝ))
    (f : E → X → ℝ) : Prop where
  zero : f 0 = p
  deriv : ∀ᵐ x ∂μ, DifferentiableAt ℝ (fun h ↦ 2*(√(f h x)-√(p x))) 0
  cover : ∀ b : ℝ, 0 < b → ∃ ρ : ℝ, 0 < ρ ∧ ∀ q ∈ Q, hellingerSq μ p q ≤ ρ^2 →
    ∃ h, ‖h‖ ≤ b ∧ f h = q
  localData : RootPatch μ p Q f

/-- The canonical representative is only used at differentiability points. -/
noncomputable def pointDerivative (p : X → ℝ) (f : E → X → ℝ) (x : X) :=
  fderiv ℝ (fun h ↦ 2*(√(f h x)-√(p x))) 0

theorem RootPatch.linearize (H : RootPatch μ p Q f) (hz : f 0 = p)
    (hdiff : ∀ᵐ x ∂μ, DifferentiableAt ℝ (fun h ↦ 2*(√(f h x)-√(p x))) 0)
    (hm : ∀ q ∈ Q, Measurable q) :
    ∃ A : E →L[ℝ] L, (∀ h, ⇑(A h) =ᵐ[μ] fun x ↦ pointDerivative p f x h) ∧
      ∀ᵐ x ∂μ, HasFDerivAt (fun h ↦ 2*(√(f h x)-√(p x))) (pointDerivative p f x) 0 := by
  obtain ⟨b,w,hb,hw,hQ,_,henv⟩ := H
  have hp : Measurable p := hz ▸ hm _ (hQ 0 (by simpa using hb.le))
  have hd : ∀ᵐ x ∂μ, HasFDerivAt (fun h ↦ 2*(√(f h x)-√(p x))) (pointDerivative p f x) 0 :=
    hdiff.mono fun _ hx ↦ hx.hasFDerivAt
  have hmem := direction_memLp (g := fun h x ↦ 2*(√(f h x)-√(p x)))
    (by simp [hz]) hd hb hw
    (fun h hh ↦ measurable_const.mul ((hm _ (hQ h hh)).sqrt.sub hp.sqrt)) henv
  obtain ⟨A,hv⟩ := assemble_derivative hmem
  exact ⟨A,hv,hd⟩

omit [FiniteDimensional ℝ E] in
theorem injective_of_rank {A : E →L[ℝ] L}
    (hver : ∀ h, ⇑(A h) =ᵐ[μ] fun x ↦ pointDerivative p f x h)
    (hrank : ∀ v, (∀ᵐ x ∂μ, pointDerivative p f x v = 0) → v = 0) :
    Function.Injective A := by
  intro u v he
  apply sub_eq_zero.mp
  apply hrank
  have hz : A (u-v) = 0 := by rw [map_sub,he,sub_self]
  have hv := hver (u-v)
  rw [hz] at hv
  exact hv.symm.trans (Lp.coeFn_zero ℝ 2 μ)

theorem PointwiseChart.firstChart (H : PointwiseChart μ p Q f)
    (hm : ∀ q ∈ Q, Measurable q) :
    ∃ A : E →L[ℝ] L, FirstChart μ p Q f A (pointDerivative p f) := by
  obtain ⟨A,hv,hd⟩ := H.localData.linearize H.zero H.deriv hm
  exact ⟨A,H.zero,hv,hd,H.cover,H.localData⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {ν : Measure X}

/-- The user checks rank entirely on scalar functions of observations. -/
theorem PointwiseChart.gaussian [MeasurableSpace (Lp ℝ 2 μ)] [BorelSpace (Lp ℝ 2 μ)]
    [SecondCountableTopology (Lp ℝ 2 μ)]
    (H : PointwiseChart μ p Q f)
    (hrank : ∀ v, (∀ᵐ x ∂μ, pointDerivative p f x v = 0) → v = 0)
    (hl : ν = μ.withDensity fun x ↦ ENNReal.ofReal (p x))
    (hq : ∀ q ∈ Q, Measurable q ∧ Integrable q μ ∧ (∀ x, 0 ≤ q x) ∧ (∫ x, q x ∂μ) = 1)
    (S : IIDSample P ν)
    (h : LocalVC μ p Q)
    {fit : ℕ → Ω → X → ℝ}
    (hcons : ∀ ρ η : ℝ, 0 < ρ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ρ ^ 2 < hellingerSq μ p (fit n ω)} < η)
    (hf : ∀ δ η : ℝ, 0 < δ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ¬ Compares S p Q n ω (fit n ω) δ} < η)
    (hm : ∀ n, AEMeasurable (fun ω ↦ scaled μ p n (fit n ω)) P) :
    ∃ (B : E ≃L[ℝ] V) (J : V →ₗᵢ[ℝ] L),
      HasFDerivAt (fun h ↦ chord μ p (f h))
        (J.toContinuousLinearMap.comp B.toContinuousLinearMap) 0 ∧
      TendstoInDistribution (fun n ω ↦ scaled μ p n (fit n ω)) atTop J (fun _ ↦ P)
      (multivariateGaussian (0 : V) 1) := by
  obtain ⟨A,HA⟩ := H.firstChart (fun q hq' ↦ (hq q hq').1)
  have hi := injective_of_rank HA.version hrank
  obtain ⟨B,J,he,ht⟩ := HA.gaussian_of_injective hi hl hq S h hcons hf hm
  refine ⟨B,J,?_,ht⟩
  rw [← he]
  exact HA.dqm (fun q hq' ↦ ⟨(hq q hq').2.1,(hq q hq').2.2.1⟩)

end Asymptotics.Intrinsic
