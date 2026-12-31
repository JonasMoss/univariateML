module

public import Asymptotics.Intrinsic.Separable
import all Asymptotics.Intrinsic.Drift
import all Asymptotics.Intrinsic.Envelope
import all Asymptotics.Intrinsic.Variation
import all Asymptotics.Intrinsic.Empirical

set_option linter.style.header false

/-! # Dominated pointwise tangency on Hellinger balls

## Deviations

The pointwise limit must hold simultaneously over trials. The dominating
inequality may have a different null set for each trial. A countable
pointwise approximation on each ball bridges the two quantifier orders.
-/

@[expose] public section
open MeasureTheory ProbabilityTheory RealInnerProductSpace Filter Topology Real
namespace Asymptotics.Intrinsic
variable {X ι : Type*} [MeasurableSpace X] {μ ν : Measure X}

/-- The exact squared width is measurable up to a common null set. -/
theorem PointwiseDense.square_width {g : ι → X → ℝ} (h : PointwiseDense μ g)
    (hm : ∀ i, Measurable (g i)) {W : X → ℝ} (hw : Integrable W μ)
    {r : ℝ} (hr : 0 < r) (hb : ∀ i, ∀ᵐ x ∂μ, g i x ^ 2 ≤ W x * r ^ 2) :
    ∃ F : X → ℝ, Integrable F μ ∧ ∀ᵐ x ∂μ, 0 ≤ F x ∧ F x ≤ W x ∧
      (∀ i, g i x ^ 2 ≤ F x * r ^ 2) ∧
      ∀ t : ℝ, (∀ i, g i x ^ 2 ≤ t * r ^ 2) → F x ≤ t := by
  obtain ⟨u,k,hk⟩ := h
  let f (j : ℕ) (x : X) := g (u j) x ^ 2 / r ^ 2
  let F (x : X) := ⨆ j, f j x
  have hf : AEMeasurable F μ := AEMeasurable.iSup fun j ↦
    (((hm (u j)).pow_const 2).div_const _).aemeasurable
  have ha : ∀ᵐ x ∂μ, 0 ≤ F x ∧ F x ≤ W x ∧
      (∀ i, g i x ^ 2 ≤ F x * r ^ 2) ∧
      ∀ t : ℝ, (∀ i, g i x ^ 2 ≤ t * r ^ 2) → F x ≤ t := by
    filter_upwards [hk,ae_all_iff.mpr (fun j ↦ hb (u j))] with x hx hbx
    have hr2 : 0 < r ^ 2 := by positivity
    have hle (j : ℕ) : f j x ≤ W x := (div_le_iff₀ hr2).mpr (hbx j)
    have hsup (j : ℕ) : f j x ≤ F x :=
      le_ciSup (show BddAbove (Set.range fun j ↦ f j x) from
        ⟨W x,Set.forall_mem_range.mpr hle⟩) j
    refine ⟨(div_nonneg (sq_nonneg _) hr2.le).trans (hsup 0),ciSup_le hle,?_,
      fun t ht ↦ ciSup_le fun j ↦ (div_le_iff₀ hr2).mpr (ht (u j))⟩
    intro i
    exact le_of_tendsto ((hx i).pow 2) (Eventually.of_forall fun j ↦
      (div_le_iff₀ hr2).mp (hsup (k i j)))
  exact ⟨F,hw.mono' hf.aestronglyMeasurable (ha.mono fun x hx ↦ by
    rw [Real.norm_of_nonneg hx.1]; exact hx.2.1),ha⟩

variable {p : X → ℝ} {Q : Set (X → ℝ)} {v : (X → ℝ) → X → ℝ}

def RootDense (μ : Measure X) (p : X → ℝ) (Q : Set (X → ℝ))
    (v : (X → ℝ) → X → ℝ) : Prop :=
  ∃ ρ : ℝ, 0 < ρ ∧ ∀ r : ℝ, 0 < r → r ≤ ρ →
    PointwiseDense μ (fun q : {q ∈ Q | hellingerSq μ p q ≤ r ^ 2} ↦
      residual p q.val (v q.val))

def PointwiseTangent (μ : Measure X) (p : X → ℝ) (Q : Set (X → ℝ))
    (v : (X → ℝ) → X → ℝ) : Prop :=
  ∀ᵐ x ∂μ, ∀ ε : ℝ, 0 < ε → ∃ b : ℝ, 0 < b ∧ ∀ r : ℝ, 0 < r → r ≤ b →
    ∀ q ∈ Q, hellingerSq μ p q ≤ r ^ 2 → residual p q (v q) x ^ 2 ≤ ε * r ^ 2

theorem PointwiseTangent.uniform (h : PointwiseTangent μ p Q v)
    (hd : RootDense μ p Q v) (hm : ∀ q ∈ Q, Measurable (residual p q (v q)))
    {W : X → ℝ} (hw : Integrable W μ) {δ : ℝ} (hδ : 0 < δ)
    (hb : ∀ r : ℝ, 0 < r → r ≤ δ → ∀ q ∈ Q, hellingerSq μ p q ≤ r ^ 2 →
      ∀ᵐ x ∂μ, residual p q (v q) x ^ 2 ≤ W x * r ^ 2) :
    UniformFlat μ p Q v := by
  obtain ⟨ρ,hρ,hd⟩ := hd
  intro ε hε
  by_contra! hbad
  choose r hr hr' bad using fun n : ℕ ↦
    hbad (min (min δ ρ) (1 / ((n : ℝ) + 1))) (by positivity)
  have ht : Tendsto r atTop (𝓝 0) := squeeze_zero (fun n ↦ (hr n).le)
    (fun n ↦ (hr' n).trans (min_le_right _ _)) tendsto_one_div_add_atTop_nhds_zero_nat
  have hs (n) := (hr' n).trans (min_le_left _ _)
  choose F hi hf using fun n ↦
    (hd (r n) (hr n) ((hs n).trans (min_le_right _ _))).square_width
      (fun i ↦ hm i.val i.property.1) hw (hr n)
      (fun i ↦ hb _ (hr n) ((hs n).trans (min_le_left _ _)) i.val i.property.1 i.property.2)
  have lim : ∀ᵐ x ∂μ, Tendsto (fun n ↦ F n x) atTop (𝓝 0) := by
    filter_upwards [h,ae_all_iff.mpr hf] with x hx hfx
    apply Metric.tendsto_nhds.mpr
    intro t ht'
    obtain ⟨b,hb',hb''⟩ := hx _ (half_pos ht')
    filter_upwards [ht.eventually (gt_mem_nhds hb')] with n hn
    rw [dist_zero_right,Real.norm_of_nonneg (hfx n).1]
    exact lt_of_le_of_lt ((hfx n).2.2.2 _ fun i ↦
      hb'' _ (hr n) hn.le i.val i.property.1 i.property.2) (half_lt_self ht')
  have hint : Tendsto (fun n ↦ ∫ x, F n x ∂μ) atTop (𝓝 0) := by
    simpa using tendsto_integral_of_dominated_convergence (F := F) (f := fun _ ↦ (0:ℝ)) W
      (fun n ↦ (hi n).aestronglyMeasurable) hw (fun n ↦ (hf n).mono fun x hx ↦ by
        rw [Real.norm_of_nonneg hx.1]; exact hx.2.1) lim
  obtain ⟨n,hn⟩ := (hint.eventually (gt_mem_nhds hε)).exists
  let B (x : X) := √(F n x * r n ^ 2)
  have he : (fun x ↦ B x ^ 2) =ᵐ[μ] fun x ↦ F n x * r n ^ 2 :=
    (hf n).mono fun x hx ↦ sq_sqrt (mul_nonneg hx.1 (sq_nonneg _))
  have he' : (∫ x, B x ^ 2 ∂μ) ≤ ε * r n ^ 2 := by
    rw [integral_congr_ae he,integral_mul_const]
    exact mul_le_mul_of_nonneg_right hn.le (sq_nonneg _)
  apply bad n B (((hi n).mul_const _).congr he.symm) he'
  filter_upwards [hf n] with x hx
  rintro ⟨q,hq,hq',hlt⟩
  exact hlt.not_ge (Real.le_sqrt_of_sq_le (by rw [sq_abs]; exact hx.2.2.1 ⟨q,hq,hq'⟩))

/-- One local bound on root increments. It need only hold trial by trial. -/
def RootBound (μ : Measure X) (p : X → ℝ) (Q : Set (X → ℝ)) : Prop :=
  ∃ (δ : ℝ) (W : X → ℝ), 0 < δ ∧ Integrable W μ ∧
    ∀ r : ℝ, 0 < r → r ≤ δ → ∀ q ∈ Q, hellingerSq μ p q ≤ r ^ 2 →
      ∀ᵐ x ∂μ, (√(q x) - √(p x))^2 ≤ W x * r ^ 2

variable {d : ℕ} {s : X → EuclideanSpace ℝ (Fin d)}
    {a : (X → ℝ) → EuclideanSpace ℝ (Fin d)}
    {T : Submodule ℝ (Lp ℝ 2 μ)} [T.HasOrthogonalProjection]
local notation "V" => EuclideanSpace ℝ (Fin d)

theorem RootDense.observed (h : RootDense μ p Q (tangentValue p s a))
    (hl : ν = μ.withDensity fun x ↦ ENNReal.ofReal (p x))
    (hp : Measurable p) (hn : ∀ q ∈ Q, ∀ x, 0 ≤ q x) :
    LocalDense μ ν p Q s a := by
  obtain ⟨b,hb,hd⟩ := h
  refine ⟨b,hb,fun r hr hrb ↦ ?_⟩
  obtain ⟨u,k,hk⟩ := hd r hr hrb
  refine ⟨u,k,?_⟩
  rw [hl]
  apply (ae_withDensity_iff hp.ennreal_ofReal).mpr
  filter_upwards [hk] with x hx
  intro hpx t
  have he (i : {q ∈ Q | hellingerSq μ p q ≤ r ^ 2}) :
      localClass μ p Q s a r i x = residual p i.val (tangentValue p s a i.val) x / √(p x) :=
    observed_residual _ _ _ _ (ENNReal.ofReal_ne_zero_iff.mp hpx) (hn _ i.property.1 x)
  simp only [he]
  exact (hx t).div_const _

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- A rule for obtaining the residual entropy estimate for any aligned
frame. The pointwise chart supplies separability separately. -/
def RootComplexity (μ ν : Measure X) (p : X → ℝ) (Q : Set (X → ℝ)) : Prop :=
  ∀ [IsProbabilityMeasure ν] {d : ℕ} {s : X → EuclideanSpace ℝ (Fin d)}
    {a : (X → ℝ) → EuclideanSpace ℝ (Fin d)} {T : Submodule ℝ (Lp ℝ 2 μ)}
    [T.HasOrthogonalProjection], FlatModel μ ν p Q s a T →
      LocalPairedSup μ ν p Q s a → LocalEntropy μ ν p Q s a

theorem LocalVC.complexity (h : LocalVC μ p Q) : RootComplexity μ ν p Q :=
  fun H ↦ H.entropy_of_vc h

theorem PointwiseTangent.gaussian_of_complexity [MeasurableSpace (Lp ℝ 2 μ)] [BorelSpace (Lp ℝ 2 μ)]
    [SecondCountableTopology (Lp ℝ 2 μ)] (ht : PointwiseTangent μ p Q (tangentValue p s a))
    (hb : RootBound μ p Q) (hd : RootDense μ p Q (tangentValue p s a))
    (hl : ν = μ.withDensity fun x ↦ ENNReal.ofReal (p x))
    (hq : ∀ q ∈ Q, Measurable q ∧ Integrable q μ ∧ (∀ x, 0 ≤ q x) ∧ (∫ x, q x ∂μ) = 1)
    (hs : Measurable s) (hmom : MemLp s 2 ν)
    (hiso : (∫ x, gram s x ∂ν) = ContinuousLinearMap.id ℝ V)
    (hv : ∀ q ∈ Q, ⇑(T.starProjection (chord μ p q)) =ᵐ[μ] tangentValue p s a q)
    (S : IIDSample P ν) (hp : p ∈ Q) (J : V →ₗᵢ[ℝ] Lp ℝ 2 μ)
    (hc : ∀ u : V, (∫ x, ⟪s x, u⟫ ∂ν) = 0)
    (hreach : ∀ u : V, ∀ δ : ℝ, 0 < δ → ∀ᶠ n : ℕ in atTop,
      ∃ q ∈ Q, ‖scaled μ p n q - J u‖ < δ)
    (hj : ∀ u, J u ∈ T) (ha : ∀ q ∈ Q, J (a q) = T.starProjection (chord μ p q))
    (h : RootComplexity μ ν p Q)
    {fit : ℕ → Ω → X → ℝ}
    (hcons : ∀ ρ η : ℝ, 0 < ρ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ρ ^ 2 < hellingerSq μ p (fit n ω)} < η)
    (hf : ∀ δ η : ℝ, 0 < δ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ¬ Compares S p Q n ω (fit n ω) δ} < η)
    (hm : ∀ n, AEMeasurable (fun ω ↦ scaled μ p n (fit n ω)) P) :
    TendstoInDistribution (fun n ω ↦ scaled μ p n (fit n ω)) atTop J (fun _ ↦ P)
      (multivariateGaussian (0 : V) 1) := by
  have hi (q) (hq' : q ∈ Q) : ‖T.starProjection (chord μ p q)‖ = ‖a q‖ := by
    rw [← ha q hq',J.norm_map]
  obtain ⟨hpm,hpi,hpn,_⟩ := hq p hp
  have hmeas (q) (hq' : q ∈ Q) : Measurable (residual p q (tangentValue p s a q)) := by
    have hu : Continuous (fun y : V ↦ ⟪y, a q⟫) := continuous_id.inner continuous_const
    exact (measurable_const.mul ((hq q hq').1.sqrt.sub hpm.sqrt)).sub
      (hpm.sqrt.mul (hu.measurable.comp hs))
  obtain ⟨δ,W,hδ,hw,hbound⟩ := hb
  have hsi := (memLp_two_iff_integrable_sq_norm hmom.aestronglyMeasurable).mp hmom
  rw [hl,integrable_withDensity_iff_integrable_smul' hpm.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hsi
  simp only [ENNReal.toReal_ofReal (hpn _),smul_eq_mul] at hsi
  have hflat : UniformFlat μ p Q (tangentValue p s a) := by
    apply ht.uniform hd hmeas ((hw.add hsi).const_mul 8) hδ
    intro r hr hrδ q hq' hdist
    have hnorm : ‖a q‖ ≤ 2*r := by
      have he := tangent_split T hpi hpn (hq q hq').2.1 (hq q hq').2.2.1
      rw [hi q hq'] at he
      apply le_of_sq_le_sq _ (by positivity)
      nlinarith only [he,hdist,sq_nonneg ‖chord μ p q - T.starProjection (chord μ p q)‖]
    filter_upwards [hbound r hr hrδ q hq' hdist] with x hx
    have hv' : tangentValue p s a q x ^ 2 ≤ p x * ‖s x‖ ^ 2 * (2*r)^2 := by
      rw [tangentValue,mul_pow,Real.sq_sqrt (hpn _),mul_assoc,← mul_pow,← sq_abs]
      exact mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (abs_nonneg _)
        ((abs_real_inner_le_norm _ _).trans
          (mul_le_mul_of_nonneg_left hnorm (norm_nonneg _))) 2) (hpn x)
    change (2*(√(q x)-√(p x))-tangentValue p s a q x)^2 ≤
      8*(W x+p x*‖s x‖^2)*r^2
    nlinarith only [hx,hv',sq_nonneg (2*(√(q x)-√(p x))+tangentValue p s a q x)]
  have H : FlatModel μ ν p Q s a T := ⟨hl,hq p hp,hq,hs,hmom,hiso,hv,hi,hflat⟩
  have : IsProbabilityMeasure ν := (S.law 0).isProbabilityMeasure_iff.mp inferInstance
  have hd' := hd.observed hl hpm (fun q hq' ↦ (hq q hq').2.2.1)
  exact H.gaussian_of_empirical S hp J hc hreach
    (H.empirical_of_entropy S J hj hc ha (h H (H.paired_of_dense hd'))) hcons hf hm

/-- A local square-root majorant and pointwise tangency suffice for the
ordinary likelihood limit with VC complexity and tangent reachability. -/
theorem PointwiseTangent.gaussian [MeasurableSpace (Lp ℝ 2 μ)] [BorelSpace (Lp ℝ 2 μ)]
    [SecondCountableTopology (Lp ℝ 2 μ)] (ht : PointwiseTangent μ p Q (tangentValue p s a))
    (hb : RootBound μ p Q) (hd : RootDense μ p Q (tangentValue p s a))
    (hl : ν = μ.withDensity fun x ↦ ENNReal.ofReal (p x))
    (hq : ∀ q ∈ Q, Measurable q ∧ Integrable q μ ∧ (∀ x, 0 ≤ q x) ∧ (∫ x, q x ∂μ) = 1)
    (hs : Measurable s) (hmom : MemLp s 2 ν)
    (hiso : (∫ x, gram s x ∂ν) = ContinuousLinearMap.id ℝ V)
    (hv : ∀ q ∈ Q, ⇑(T.starProjection (chord μ p q)) =ᵐ[μ] tangentValue p s a q)
    (S : IIDSample P ν) (hp : p ∈ Q) (J : V →ₗᵢ[ℝ] Lp ℝ 2 μ)
    (hc : ∀ u : V, (∫ x, ⟪s x, u⟫ ∂ν) = 0)
    (hreach : ∀ u : V, ∀ δ : ℝ, 0 < δ → ∀ᶠ n : ℕ in atTop,
      ∃ q ∈ Q, ‖scaled μ p n q - J u‖ < δ)
    (hj : ∀ u, J u ∈ T) (ha : ∀ q ∈ Q, J (a q) = T.starProjection (chord μ p q))
    (h : LocalVC μ p Q)
    {fit : ℕ → Ω → X → ℝ}
    (hcons : ∀ ρ η : ℝ, 0 < ρ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ρ ^ 2 < hellingerSq μ p (fit n ω)} < η)
    (hf : ∀ δ η : ℝ, 0 < δ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ¬ Compares S p Q n ω (fit n ω) δ} < η)
    (hm : ∀ n, AEMeasurable (fun ω ↦ scaled μ p n (fit n ω)) P) :
    TendstoInDistribution (fun n ω ↦ scaled μ p n (fit n ω)) atTop J (fun _ ↦ P)
      (multivariateGaussian (0 : V) 1) :=
  ht.gaussian_of_complexity hb hd hl hq hs hmom hiso hv S hp J hc hreach hj ha
    h.complexity hcons hf hm

end Asymptotics.Intrinsic
end
