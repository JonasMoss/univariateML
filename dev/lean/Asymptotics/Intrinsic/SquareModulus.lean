module

public import Asymptotics.Intrinsic.ParameterChart
public import Asymptotics.Intrinsic.Oscillation
import all Asymptotics.Intrinsic.Drift
import all Asymptotics.Intrinsic.Envelope
import all Asymptotics.Local.RootDensityRatio

set_option linter.style.header false

/-!
# Gaussian limits from a two-point bound on square roots

## Deviations

A finite-dimensional open chart is used. The bound holds simultaneously
on a common full set. There is no VC hypothesis or differentiability
requirement away from truth. The conclusions concern the fitted law or parameter.
-/

@[expose] public section
open MeasureTheory ProbabilityTheory Filter Topology Real RealInnerProductSpace Finset
namespace Asymptotics.Intrinsic

variable {X E ι : Type*} [MeasurableSpace X] {μ ν : Measure X}
    [NormedAddCommGroup E] [NormedSpace ℝ E] [FiniteDimensional ℝ E]
    {p : X → ℝ} {Q : Set (X → ℝ)} {f : E → X → ℝ}

/-- Each ball of radius R has a common half-Hölder constant proportional
to √R. Taking k = 0 gives the ordinary radial bound. -/
def SquareModulus (μ : Measure X) (f : E → X → ℝ) : Prop :=
  ∃ (δ : ℝ) (W : X → ℝ), 0 < δ ∧ MemLp W 2 μ ∧
    ∀ᵐ x ∂μ, ∀ h k : E, ‖h‖ ≤ δ → ‖k‖ ≤ δ →
      (2 * (√(f h x) - √(f k x))) ^ 2 ≤ W x ^ 2 * (‖h‖ + ‖k‖) * ‖h - k‖

omit [NormedSpace ℝ E] [FiniteDimensional ℝ E] in
/-- Cover in the parameter ball at scale 16⁻ᵏ to cover the sample
vectors at scale 4⁻ᵏ. The centers need not be fitted parameters. -/
private theorem half_cover {R c r : ℝ} (hR : 0 < R) (hr : 0 < r)
    (net : ∀ k : ℕ, ∃ F : Finset E, (F.card : ℝ) ≤ exp (c * (k + 1 : ℝ)) ∧
      ∀ x : E, ‖x‖ ≤ R → ∃ y ∈ F, ‖x-y‖ ≤ R / 16 ^ k)
    (g : E → X → ℝ) (z : ι → E) (hz : ∀ i, ‖z i‖ ≤ R)
    {G : X → ℝ} (hb : ∀ᵐ x ∂ν, ∀ i y, ‖y‖ ≤ 2 * R →
      (g (z i) x - g y x)^2 * R ≤ G x ^ 2 * ‖z i-y‖)
    [IsProbabilityMeasure ν] (n : ℕ) :
    ∀ᵐ x ∂(iidLaw ν n), PolynomialCover (vectors (g ∘ z) x)
      (radius G x + √n * r) c := by
  classical
  have hall := ae_all_iff.mpr fun i : Fin n ↦
    (measurePreserving_eval (fun _ : Fin n ↦ ν) i).quasiMeasurePreserving.ae hb
  filter_upwards [hall] with x hx
  intro k
  obtain ⟨F,hF,hcov⟩ := net k
  refine ⟨F.image (vectors g x), (Nat.cast_le.mpr card_image_le).trans hF, fun i ↦ ?_⟩
  obtain ⟨y,hy,hd⟩ := hcov (z i) (hz i)
  refine ⟨_,mem_image.mpr ⟨y,hy,rfl⟩,?_⟩
  have hy' : ‖y‖ ≤ 2 * R := by
    have hh := norm_le_norm_sub_add y (z i)
    rw [norm_sub_rev] at hh
    linarith [hz i, div_le_self hR.le (one_le_pow₀ (by norm_num : (1:ℝ) ≤ 16) (n:=k))]
  refine le_trans ?_ (div_le_div_of_nonneg_right
    (le_add_of_nonneg_right (by positivity : 0 ≤ √n * r) : radius G x ≤ _) (by positivity))
  apply le_of_sq_le_sq _ (div_nonneg (sqrt_nonneg _) (by positivity))
  rw [EuclideanSpace.norm_sq_eq,div_pow,show ((4:ℝ)^k)^2 = 16^k by
    rw [← pow_mul,mul_comm,pow_mul]; norm_num, sq_sqrt (by positivity), Finset.sum_div]
  apply Finset.sum_le_sum
  intro j _
  change ‖g (z i) (x j) - g y (x j)‖ ^ 2 ≤ _
  rw [Real.norm_eq_abs,sq_abs]
  apply le_of_mul_le_mul_right _ hR
  exact (hx j i y hy').trans ((mul_le_mul_of_nonneg_left hd (sq_nonneg _)).trans_eq (by ring))

omit [MeasurableSpace X] [NormedSpace ℝ E] [FiniteDimensional ℝ E] in
private theorem residual_pair {d : ℕ} {s : X → EuclideanSpace ℝ (Fin d)}
    {x : X} (hp : 0 < p x) {h k : E} {W R : ℝ}
    {u v : EuclideanSpace ℝ (Fin d)}
    (hz : ‖(h, u)‖ ≤ R) (hy : ‖(k, v)‖ ≤ 2 * R)
    (hpair : (2 * (√(f h x) - √(f k x))) ^ 2 ≤ W ^ 2 * (‖h‖ + ‖k‖) * ‖h - k‖) :
    (scoreResidual p (f h) s u x - scoreResidual p (f k) s v x)^2 * R ≤
      (8 * ((W / √(p x))^2 + ‖s x‖^2) * R^2) * ‖(h, u)-(k, v)‖ := by
  let D := ‖(h, u)-(k, v)‖
  have hR := (norm_nonneg _).trans hz
  have hd : D ≤ 3*R := (norm_sub_le _ _).trans (by linarith)
  have hu : ‖u-v‖ ≤ D := norm_snd_le ((h, u)-(k, v))
  have hh : ‖h - k‖ ≤ D := norm_fst_le ((h, u)-(k, v))
  have hk : ‖h‖ + ‖k‖ ≤ 3*R := by
    linarith [(norm_fst_le _).trans hz, (norm_fst_le _).trans hy]
  let l := increment p (f h) x - increment p (f k) x
  have hl : l^2 ≤ (W / √(p x))^2 * (3*R) * D := by
    have hl' : l = 2 * (√(f h x) - √(f k x)) / √(p x) := by
      simp only [l,increment,LocalRootExtended.densityRatio,ite_eq_left hp,
        Real.sqrt_div' _ hp.le]
      ring
    rw [hl',div_pow,div_pow]
    refine (div_le_div_of_nonneg_right (hpair.trans
      (mul_le_mul (mul_le_mul_of_nonneg_left hk (sq_nonneg W)) hh
        (norm_nonneg _) (by positivity))) (sq_nonneg _)).trans_eq ?_
    ring
  have hs : ⟪s x,u-v⟫ ^ 2 ≤ ‖s x‖^2 * (3*R) * D := by
    rw [← sq_abs, mul_assoc]
    refine (pow_le_pow_left₀ (abs_nonneg _) (abs_real_inner_le_norm _ _) 2).trans ?_
    rw [mul_pow, sq ‖u-v‖]
    exact mul_le_mul_of_nonneg_left (mul_le_mul (hu.trans hd) hu (norm_nonneg _) (by positivity))
      (sq_nonneg _)
  have he : scoreResidual p (f h) s u x - scoreResidual p (f k) s v x = l - ⟪s x,u-v⟫ := by
    rw [inner_sub_right]
    unfold scoreResidual l
    ring
  rw [he]
  have hsum : (l - ⟪s x,u-v⟫)^2 ≤ 8*((W / √(p x))^2 + ‖s x‖^2)*R*D := by
    nlinarith only [hl,hs,sq_nonneg (l+⟪s x,u-v⟫),sq_nonneg l,sq_nonneg ⟪s x,u-v⟫]
  exact (mul_le_mul_of_nonneg_right hsum hR).trans_eq (by unfold D; ring)

/-- Lift nearby laws into a parameter ball, then cover parameters and
projection coefficients jointly. No continuity of the lift is needed. -/
theorem SquareModulus.complexity (h : SquareModulus μ f)
    (hlift : ∃ C : ℝ, 0 < C ∧ ∃ ρ : ℝ, 0 < ρ ∧ ∀ r : ℝ, 0 < r → r ≤ ρ →
      ∀ q ∈ Q, hellingerSq μ p q ≤ r^2 → ∃ y, ‖y‖ ≤ C*r ∧ f y = q) :
    RootComplexity μ ν p Q := by
  intro inst d s a T hT H hpair
  obtain ⟨δ,W,hδ,hW,hw⟩ := h
  obtain ⟨C,hC,ρ,hρ,hl⟩ := hlift
  obtain ⟨b,hb,hs⟩ := hpair
  obtain ⟨hp,hpi,hpn,_⟩ := H.truth
  obtain ⟨c,hc,hn⟩ := finite_dimensional_mesh (E × EuclideanSpace ℝ (Fin d))
  let M := C + 2
  have hM : 0 < M := by unfold M; positivity
  let F := fun x ↦ 8 * ((W x / √(p x))^2 + ‖s x‖^2)
  have hF (x) : 0 ≤ F x := by unfold F; positivity
  have hi : Integrable F ν := by
    have hi' := (memLp_two_iff_integrable_sq_norm H.moment.aestronglyMeasurable).mp H.moment
    have ho : Integrable (fun x ↦ (W x / √(p x))^2) ν := by
      rw [H.law]
      exact (observed_envelope hp hpn hW.integrable_sq).1
    exact (ho.add hi').const_mul _
  refine ⟨c,√(∫ x, F x ∂ν)*M,min b (min ρ (δ/(2*M))),hc,by positivity,
    by positivity,fun r hr hr' ↦ ?_⟩
  simp only [le_min_iff] at hr'
  obtain ⟨hrb,hrρ,hrδ⟩ := hr'
  let R := M*r
  have hR : 0 < R := mul_pos hM hr
  have hsmall : 2 * R ≤ δ := by
    unfold R
    linarith [(le_div_iff₀ (by positivity : 0 < 2*M)).mp hrδ]
  let G := fun x ↦ √(F x) * R
  have hG (x) : G x ^ 2 = F x * R^2 := by rw [show G x = √(F x)*R from rfl,
    mul_pow,sq_sqrt (hF x)]
  refine ⟨G,?_,?_,fun n hpos ↦ ⟨hs r hr hrb n hpos,?_⟩⟩
  · simp_rw [hG]
    exact hi.mul_const _
  · simp_rw [hG]
    rw [integral_mul_const,mul_pow,mul_pow,mul_pow,sq_sqrt (integral_nonneg hF)]
    exact le_of_eq (by ring)
  let I := {q ∈ Q | hellingerSq μ p q ≤ r^2}
  choose y hy he using fun i : ↥I ↦ hl r hr hrρ i.val i.property.1 i.property.2
  let z := fun i : ↥I ↦ (y i, a i.val)
  have hz (i : ↥I) : ‖z i‖ ≤ R := by
    apply max_le
    · exact (hy i).trans (mul_le_mul_of_nonneg_right (by unfold M; linarith : C ≤ M) hr.le)
    have ht := tangent_split T hpi hpn (H.trials _ i.property.1).2.1
      (H.trials _ i.property.1).2.2.1
    rw [H.isometry _ i.property.1] at ht
    refine le_trans ?_ (mul_le_mul_of_nonneg_right (by unfold M; linarith : 2 ≤ M) hr.le)
    apply le_of_sq_le_sq _ (by positivity)
    nlinarith only [ht,i.property.2,
      sq_nonneg ‖chord μ p i.val - T.starProjection (chord μ p i.val)‖]
  let g := fun w : E × EuclideanSpace ℝ (Fin d) ↦ scoreResidual p (f w.1) s w.2
  have heq : localClass μ p Q s a r = g ∘ z := by
    funext i
    change scoreResidual p i.val s (a i.val) = scoreResidual p (f (y i)) s (a i.val)
    rw [he i]
  rw [heq]
  refine half_cover hR hr (hn R hR) g z hz (G:=G) ?_ n
  rw [H.law]
  apply (ae_withDensity_iff hp.ennreal_ofReal).mpr
  filter_upwards [hw] with x hx
  intro hpx i w hnorm
  rw [hG]
  exact residual_pair (s:=s) (f:=f) (ENNReal.ofReal_ne_zero_iff.mp hpx) (hz i) hnorm
    (hx (y i) w.1 ((norm_fst_le _).trans ((hz i).trans (by linarith)))
      ((norm_fst_le _).trans (hnorm.trans hsmall)))


omit [NormedSpace ℝ E] [FiniteDimensional ℝ E] in
theorem SquareModulus.patch (h : SquareModulus μ f) (hz : f 0 = p)
    (hin : ∃ b : ℝ, 0 < b ∧ ∀ y, ‖y‖ ≤ b → f y ∈ Q)
    (hn : ∀ q ∈ Q, ∀ x, 0 ≤ q x) : RootPatch μ p Q f := by
  obtain ⟨δ,W,hδ,hW,hb⟩ := h
  obtain ⟨b,hb',hQ⟩ := hin
  refine ⟨min δ b,fun x ↦ W x^2,lt_min hδ hb',hW.integrable_sq,
    fun y hy ↦ hQ y (le_min_iff.mp hy).2,?_,?_⟩
  · filter_upwards [hb] with x hx
    let S := Metric.closedBall (0:E) (min δ b)
    have hs (y : E) (hy : y ∈ S) : ‖y‖ ≤ δ ∧ ‖y‖ ≤ b := by simpa [S] using hy
    intro y hy
    have ht : Tendsto (fun z ↦ W x^2 * (‖z‖ + ‖y‖) * ‖z-y‖) (𝓝[S] y) (𝓝 0) := by
      have hc : Continuous (fun z : E ↦ W x^2 * (‖z‖ + ‖y‖) * ‖z-y‖) := by fun_prop
      simpa using hc.continuousWithinAt (x:=y) (s:=S) |>.tendsto
    have hl : Tendsto (fun z ↦ (2 * (√(f z x) - √(f y x)))^2) (𝓝[S] y) (𝓝 0) := by
      apply squeeze_zero' (Eventually.of_forall fun _ ↦ sq_nonneg _) _ ht
      filter_upwards [self_mem_nhdsWithin] with z hz' using hx z y (hs z hz').1 (hs y hy).1
    have hc : Tendsto (fun z ↦ √(f z x)) (𝓝[S] y) (𝓝 (√(f y x))) := by
      rw [tendsto_iff_norm_sub_tendsto_zero]
      simpa [Real.norm_eq_abs,sqrt_sq_eq_abs,abs_mul] using hl.sqrt.div_const 2
    have he := hc.pow 2
    rw [sq_sqrt (hn _ (hQ _ (hs y hy).2) x)] at he
    apply he.congr'
    filter_upwards [self_mem_nhdsWithin] with z hz' using sq_sqrt (hn _ (hQ _ (hs z hz').2) x)
  intro y hy
  filter_upwards [hb] with x hx
  simpa [hz,sq ‖y‖,mul_assoc] using hx y 0 (le_min_iff.mp hy).1 (by simpa using hδ.le)

local notation "L" => Lp ℝ 2 μ
local notation "V" => EuclideanSpace ℝ (Fin (Module.finrank ℝ E))
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- A single two-point envelope gives both the radial estimate and
empirical complexity for a pointwise full-rank chart. -/
theorem SquareModulus.gaussian [MeasurableSpace (Lp ℝ 2 μ)] [BorelSpace (Lp ℝ 2 μ)]
    [SecondCountableTopology (Lp ℝ 2 μ)]
    (h : SquareModulus μ f) (hz : f 0 = p)
    (hd : ∀ᵐ x ∂μ, DifferentiableAt ℝ (fun y ↦ 2 * (√(f y x) - √(p x))) 0)
    (hin : ∃ b : ℝ, 0 < b ∧ ∀ y, ‖y‖ ≤ b → f y ∈ Q)
    (hcov : ∀ b : ℝ, 0 < b → ∃ ρ : ℝ, 0 < ρ ∧ ∀ q ∈ Q, hellingerSq μ p q ≤ ρ^2 →
      ∃ y, ‖y‖ ≤ b ∧ f y = q)
    (hrank : ∀ v, (∀ᵐ x ∂μ, pointDerivative p f x v = 0) → v = 0)
    (hl : ν = μ.withDensity fun x ↦ ENNReal.ofReal (p x))
    (hq : ∀ q ∈ Q, Measurable q ∧ Integrable q μ ∧ (∀ x, 0 ≤ q x) ∧ (∫ x, q x ∂μ) = 1)
    (S : IIDSample P ν)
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
  have H : PointwiseChart μ p Q f :=
    ⟨hz,hd,hcov,h.patch hz hin (fun q hq' ↦ (hq q hq').2.2.1)⟩
  obtain ⟨A,HA⟩ := H.firstChart (fun q hq' ↦ (hq q hq').1)
  have hi := injective_of_rank HA.version hrank
  have hlift := HA.lift (fun q hq' ↦ ⟨(hq q hq').2.1,(hq q hq').2.2.1⟩) hi
  obtain ⟨B,J,he,ht⟩ := HA.gaussian_of_rank_complexity hi hl hq S
    (h.complexity hlift) hcons hf hm
  refine ⟨B,J,?_,ht⟩
  rw [← he]
  exact HA.dqm (fun q hq' ↦ ⟨(hq q hq').2.1,(hq q hq').2.2.1⟩)

variable [MeasurableSpace E] [BorelSpace E] {m : ℕ → Ω → E}

/-- Parameter consistency replaces the global chart coverage assumption. -/
theorem SquareModulus.parameterLimit [MeasurableSpace L] [BorelSpace L]
    [SecondCountableTopology L]
    (h : SquareModulus μ f) (hz : f 0 = p)
    (hin : ∃ b : ℝ, 0 < b ∧ ∀ y, ‖y‖ ≤ b → f y ∈ Q)
    (hdiff : ∀ᵐ x ∂μ, DifferentiableAt ℝ (fun h ↦ 2 * (√(f h x) - √(p x))) 0)
    (hrank : ∀ v, (∀ᵐ x ∂μ, pointDerivative p f x v = 0) → v = 0)
    (hl : ν = μ.withDensity fun x ↦ ENNReal.ofReal (p x))
    (hq : ∀ q ∈ Q, Measurable q ∧ Integrable q μ ∧ (∀ x, 0 ≤ q x) ∧ (∫ x, q x ∂μ) = 1)
    (S : IIDSample P ν)
    (hcons : TendstoInMeasure P m atTop (fun _ ↦ 0))
    (hf : ∀ a η : ℝ, 0 < a → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ¬ Compares S p Q n ω (f (m n ω)) a} < η)
    (hm : ∀ n, AEMeasurable (m n) P) :
    ∃ (B : E ≃L[ℝ] V) (J : V →ₗᵢ[ℝ] L),
      HasFDerivAt (fun h ↦ chord μ p (f h))
        (J.toContinuousLinearMap.comp B.toContinuousLinearMap) 0 ∧
      TendstoInDistribution (fun (n : ℕ) ω ↦ √(n:ℝ) • m n ω) atTop B.symm (fun _ ↦ P)
        (multivariateGaussian (0 : V) 1) := by
  have H := h.patch hz hin (fun q hq' ↦ (hq q hq').2.2.1)
  refine H.parameterLimit_of_complexity hz hdiff hrank hl hq S one_pos ?_ hcons hf hm
  intro r _ _ A hi hsub C _ _ _ _ _ _ Hflat
  exact h.complexity (C.lift
    (fun q hq' ↦ ⟨(hq q (hsub hq')).2.1,(hq q (hsub hq')).2.2.1⟩) hi) Hflat

end Asymptotics.Intrinsic
