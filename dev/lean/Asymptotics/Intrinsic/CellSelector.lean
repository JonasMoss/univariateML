module

public import Asymptotics.Intrinsic.Oscillation
public import Asymptotics.Intrinsic.ChartEnvelope
public import Asymptotics.Intrinsic.Graph
import all Asymptotics.Intrinsic.Envelope
import all Asymptotics.Intrinsic.Drift

set_option linter.style.header false

/-!
# From translated selectors to empirical control

## Deviations

The chart is on a neighborhood in the full coordinate space. Selectors
are required for absolute increments on translated balls. Local coverage
uses simultaneous observed residual versions.
-/

@[expose] public section
open MeasureTheory ProbabilityTheory Filter Topology RealInnerProductSpace
namespace Asymptotics.Intrinsic

variable {X Ω ι : Type*} [MeasurableSpace X] [MeasurableSpace Ω] {ν μ : Measure X}
    {P : Measure Ω} {m : ℕ} {δ A : ℝ} {K : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin m)

theorem abs_memLp_of_sq {B : X → ℝ} (hi : Integrable (fun x ↦ B x ^ 2) ν) :
    MemLp (fun x ↦ |B x|) 2 ν := by
  have hmeas := Real.continuous_sqrt.comp_aestronglyMeasurable hi.aestronglyMeasurable
  simp only [Real.sqrt_sq_eq_abs] at hmeas
  exact (memLp_two_iff_integrable_sq hmeas).mpr (by simpa only [sq_abs] using hi)

section Ordered
variable [LinearOrder X] [Nonempty X]
    {F : EuclideanSpace ℝ (Fin m) → X → ℝ}
    {R : EuclideanSpace ℝ (Fin m) → Lp ℝ 2 ν}

/-- R is the remainder itself. Uniform finiteness is required for a
maximizer of its absolute increment, indexed by center and radius. -/
structure CellSelector (ν : Measure X) (F : V → X → ℝ)
    (R : V → Lp ℝ 2 ν) (δ A : ℝ) (K : ℕ) : Prop where
  radius : 0 < δ
  constant : 0 ≤ A
  zero : ∀ᵐ x ∂ν, F 0 x = 0
  versions : ∀ h, ‖h‖ ≤ δ → ⇑(R h) =ᵐ[ν] F h
  dqm : ∀ ε : ℝ, 0 < ε → ∃ ρ : ℝ, 0 < ρ ∧ ∀ h, ‖h‖ ≤ ρ → ‖R h‖ ≤ ε * ‖h‖
  lip : ∀ h k, ‖h‖ ≤ δ → ‖k‖ ≤ δ → ‖R h - R k‖ ≤ A * ‖h - k‖
  select : ∀ y : V, ∀ r : ℝ, 0 < r → ‖y‖ + r ≤ δ →
    ∃ b : X → V, (∀ x, ‖b x‖ ≤ r) ∧ (∀ j, FewLevels (fun x ↦ b x j) K) ∧
      ∀ᵐ x ∂ν, ContinuousOn (fun h ↦ |F (y + h) x - F y x|) (Set.range b) ∧
        ∀ h, ‖h‖ ≤ r → |F (y + h) x - F y x| ≤ |F (y + b x) x - F y x|

theorem CellSelector.flat (h : CellSelector ν F R δ A K) : ChartFlat ν F := by
  refine chartFlat_of_dqm (K := K) h.constant h.radius h.versions h.dqm h.lip ?_
  intro r hr hrδ
  obtain ⟨b,hb,hk,he⟩ := h.select 0 r hr (by simpa using hrδ)
  refine ⟨b,hb,hk,?_⟩
  filter_upwards [he,h.zero] with x hx hz
  simpa only [zero_add,hz,sub_zero] using hx

noncomputable def cellFactor (m K : ℕ) (A : ℝ) : ℝ :=
  Real.sqrt (A ^ 2 + 2 * A * (A * (m * (4 * (K : ℝ)))))

theorem CellSelector.increment (h : CellSelector ν F R δ A K) (y : V)
    {r : ℝ} (hr : 0 < r) (hrδ : ‖y‖ + r ≤ δ) :
    ∃ W : X → ℝ, MemLp W 2 ν ∧ (∫ x, W x ^ 2 ∂ν) ≤ (cellFactor m K A * r) ^ 2 ∧
      ∀ᵐ x ∂ν, ∀ z, ‖z - y‖ ≤ r → |F z x - F y x| ≤ W x := by
  obtain ⟨b,hb,hk,he⟩ := h.select y r hr hrδ
  have hy : ‖y‖ ≤ δ := by linarith
  have ha := h.constant
  have hadd (z : V) (hz : ‖z‖ ≤ r) : ‖y + z‖ ≤ δ :=
    (norm_add_le _ _).trans ((add_le_add_right hz _).trans hrδ)
  have hv (z : V) (hz : ‖z‖ ≤ r) :
      ⇑(R (y + z) - R y) =ᵐ[ν] fun x ↦ F (y + z) x - F y x :=
    (Lp.coeFn_sub _ _).trans ((h.versions _ (hadd z hz)).sub (h.versions _ hy))
  obtain ⟨B,hi,hm,hd⟩ := chart_maximal (R := fun z ↦ R (y + z) - R y)
    (F := fun z x ↦ F (y + z) x - F y x) hr (mul_nonneg ha hr.le) ha hv
    (fun z hz ↦ (h.lip _ _ (hadd z hz) hy).trans (by
      rw [add_sub_cancel_left]; exact mul_le_mul_of_nonneg_left hz ha))
    (fun z w hz hw ↦ by
      simpa only [sub_sub_sub_cancel_right,add_sub_add_left_eq_sub] using
        h.lip _ _ (hadd z hz) (hadd w hw)) hb hk he
  refine ⟨_,abs_memLp_of_sq hi,?_,?_⟩
  · simp only [sq_abs]
    refine hm.trans_eq ?_
    unfold cellFactor
    rw [mul_pow,mul_pow,Real.sq_sqrt (by positivity)]
    ring
  filter_upwards [hd] with x hx
  intro z hz
  simpa only [add_sub_cancel] using (hx _ hz).trans (le_abs_self _)

theorem CellSelector.oscillation (h : CellSelector ν F R δ A K) {r b : ℝ}
    (hr : 0 < r) (hrδ : 3 * r ≤ δ)
    {B : X → ℝ} (hi : Integrable (fun x ↦ B x ^ 2) ν)
    (he : (∫ x, B x ^ 2 ∂ν) ≤ b ^ 2)
    (hd : ∀ᵐ x ∂ν, ∀ y, ‖y‖ ≤ r → |F y x| ≤ B x)
    {z : ι → V} {f : ι → X → ℝ} (hz : ∀ i, ‖z i‖ ≤ r)
    (hf : ∀ᵐ x ∂ν, ∀ i, f i x = F (z i) x) :
    Oscillation ν f z r (cellFactor m K A) b := by
  have hm (y : V) (hy : ‖y‖ ≤ δ) : MemLp (F y) 2 ν := (Lp.memLp _).ae_eq (h.versions y hy)
  refine ⟨fun i ↦ hz i,fun i ↦ (hm _ ((hz i).trans (by linarith))).ae_eq
    (hf.mono fun _ hx ↦ (hx i).symm),⟨_,abs_memLp_of_sq hi,?_,?_⟩,?_⟩
  · simpa only [sq_abs] using he
  · filter_upwards [hd,hf] with x hx hx'
    intro i
    rw [hx' i]
    exact (hx _ (hz i)).trans (le_abs_self _)
  intro y t ht htr
  by_cases hy : ‖y‖ ≤ 2 * r
  · obtain ⟨W,hw,he',hd'⟩ := h.increment y ht (by linarith)
    refine ⟨_,W,hm y (by linarith),hw,he',?_⟩
    filter_upwards [hd',hf] with x hx hx'
    intro i hi'
    rw [hx' i]
    exact hx _ hi'
  refine ⟨0,0,MemLp.zero,MemLp.zero,by simp [sq_nonneg],ae_of_all _ fun x i hi' ↦ ?_⟩
  have ht' := norm_sub_norm_le y (z i)
  rw [norm_sub_rev] at ht'
  exact (hy (by linarith [hz i])).elim

end Ordered

variable {p : X → ℝ} {Q : Set (X → ℝ)} {d : ℕ}
    {T : Submodule ℝ (Lp ℝ 2 μ)} [T.HasOrthogonalProjection]
    {s : X → EuclideanSpace ℝ (Fin d)} {a : (X → ℝ) → EuclideanSpace ℝ (Fin d)}
local notation "E" => EuclideanSpace ℝ (Fin d)

/-- Dividing by the truth root preserves the local width even if the
truth has zeros. This uses contraction on the observed support. -/
theorem Oscillation.observe {U : Type*} [NormedAddCommGroup U] [NormedSpace ℝ U]
    {f g : ι → X → ℝ} {z : ι → U} {r L b : ℝ}
    (h : Oscillation μ f z r L b) (hp : Measurable p) (hn : ∀ x, 0 ≤ p x)
    (hl : ν = μ.withDensity fun x ↦ ENNReal.ofReal (p x))
    (he : ∀ᵐ x ∂ν, ∀ i, g i x = f i x / Real.sqrt (p x)) :
    Oscillation ν g z r L b := by
  let D := fun (w : X → ℝ) x ↦ w x / Real.sqrt (p x)
  have hD (w : X → ℝ) (hw : MemLp w 2 μ) :
      MemLp (D w) 2 ν ∧ (∫ x, D w x ^ 2 ∂ν) ≤ ∫ x, w x ^ 2 ∂μ := by
    rw [hl]
    obtain ⟨hi,hh⟩ := observed_envelope hp hn hw.integrable_sq
    refine ⟨(memLp_two_iff_integrable_sq ?_).mpr hi,hh⟩
    exact (hw.aemeasurable.mono_ac (withDensity_absolutelyContinuous _ _)
      |>.div hp.sqrt.aemeasurable).aestronglyMeasurable
  have transfer {q : X → Prop} (hq : ∀ᵐ x ∂μ, q x) : ∀ᵐ x ∂ν, q x := by
    rw [hl]
    exact (ae_withDensity_iff hp.ennreal_ofReal).mpr (hq.mono fun _ hx _ ↦ hx)
  refine ⟨h.radius,fun i ↦ (hD _ (h.square i)).1.ae_eq
    (he.mono fun _ hx ↦ (hx i).symm),?_,?_⟩
  · obtain ⟨B,hi,hb,hd⟩ := h.globalBound
    refine ⟨D B,(hD B hi).1,(hD B hi).2.trans hb,?_⟩
    filter_upwards [transfer hd,he] with x hx hy
    intro i
    rw [hy i,abs_div,abs_of_nonneg (Real.sqrt_nonneg _)]
    exact div_le_div_of_nonneg_right (hx i) (Real.sqrt_nonneg _)
  intro y t ht htr
  obtain ⟨w,B,hw,hi,hb,hd⟩ := h.cell y t ht htr
  refine ⟨D w,D B,(hD w hw).1,(hD B hi).1,(hD B hi).2.trans hb,?_⟩
  filter_upwards [transfer hd,he] with x hx hy
  intro i hi'
  unfold D
  rw [hy i,← sub_div,abs_div,abs_of_nonneg (Real.sqrt_nonneg _)]
  exact div_le_div_of_nonneg_right (hx i hi') (Real.sqrt_nonneg _)

section Cover
variable [LinearOrder X] [Nonempty X]
    {F : EuclideanSpace ℝ (Fin m) → X → ℝ}
    {R : EuclideanSpace ℝ (Fin m) → Lp ℝ 2 μ}

/-- One chart of actual doubled-root residuals supplies both the
deterministic envelope and the local empirical input. -/
theorem CellSelector.controls (h : CellSelector μ F R δ A K)
    (hp : Measurable p) (hn : ∀ x, 0 ≤ p x) (hq : ∀ q ∈ Q, ∀ x, 0 ≤ q x)
    (hl : ν = μ.withDensity fun x ↦ ENNReal.ofReal (p x))
    {M ρ : ℝ} (hM : 0 < M) (hρ : 0 < ρ)
    (cover : ∀ r : ℝ, 0 < r → r ≤ ρ → ∀ q ∈ Q, hellingerSq μ p q ≤ r ^ 2 →
      ∃ y : V, ‖y‖ ≤ M * r ∧ F y = residual p q (tangentValue p s a q)) :
    UniformFlat μ p Q (tangentValue p s a) ∧ LocalOscillation μ ν p Q s a := by
  have scale (ε : ℝ) (hε : 0 < ε) :
      ∃ b : ℝ, 0 < b ∧ ∀ r : ℝ, 0 < r → r ≤ b →
        r ≤ ρ ∧ 3 * (M * r) ≤ δ ∧ ∃ B : X → ℝ, Integrable (fun x ↦ B x ^ 2) μ ∧
          (∫ x, B x ^ 2 ∂μ) ≤ ε * r ^ 2 ∧
          ∀ᵐ x ∂μ, ∀ y, ‖y‖ ≤ M * r → |F y x| ≤ B x := by
    obtain ⟨b,hb,hs⟩ := h.flat (ε / M ^ 2) (by positivity)
    have hδ := h.radius
    refine ⟨min ρ (min (δ / (3 * M)) (b / M)),lt_min hρ (by positivity),?_⟩
    intro r hr hr'
    obtain ⟨h1,h2⟩ := le_min_iff.mp hr'
    obtain ⟨h3,h4⟩ := le_min_iff.mp h2
    obtain ⟨B,hi,he,hd⟩ := hs (M * r) (by positivity)
      (by rw [mul_comm]; exact (le_div_iff₀ hM).mp h4)
    exact ⟨h1,by linarith [(le_div_iff₀ (by positivity)).mp h3],B,hi,
      he.trans_eq (by field_simp),hd⟩
  constructor
  · intro ε hε
    obtain ⟨b,hb,hs⟩ := scale ε hε
    refine ⟨b,hb,fun r hr hrb ↦ ?_⟩
    obtain ⟨h1,_,B,hi,he,hd⟩ := hs r hr hrb
    refine ⟨B,hi,he,?_⟩
    filter_upwards [hd] with x hx
    intro q hm hdist
    obtain ⟨y,hy,heq⟩ := cover r hr h1 q hm hdist
    rw [← heq]
    exact hx y hy
  refine ⟨m,M,cellFactor m K A,hM,Real.sqrt_nonneg _,fun t ht ↦ ?_⟩
  obtain ⟨b,hb,hs⟩ := scale (t ^ 2) (by positivity)
  refine ⟨b,hb,fun r hr hrb ↦ ?_⟩
  obtain ⟨h1,h2,B,hi,he,hd⟩ := hs r hr hrb
  let I := {q ∈ Q | hellingerSq μ p q ≤ r ^ 2}
  choose z hz heq using fun i : ↥I ↦ cover r hr h1 i.val i.property.1 i.property.2
  have ho := h.oscillation (f := F ∘ z) (b := t * r) (by positivity) h2 hi
    (by rw [mul_pow]; exact he) hd hz (ae_of_all _ fun _ _ ↦ rfl)
  refine ⟨z,ho.observe hp hn hl ?_⟩
  rw [hl]
  apply (ae_withDensity_iff hp.ennreal_ofReal).mpr
  refine ae_of_all _ fun x hx i ↦ ?_
  rw [Function.comp_apply,heq i]
  exact observed_residual p i.val s a (ENNReal.ofReal_ne_zero_iff.mp hx) (hq _ i.property.1 x)

end Cover
variable [IsProbabilityMeasure P]

/-- Gaussian limit from the projected graph and local population oscillation. -/
theorem FlatModel.gaussian_of_oscillation [MeasurableSpace (Lp ℝ 2 μ)] [BorelSpace (Lp ℝ 2 μ)]
    [SecondCountableTopology (Lp ℝ 2 μ)] (H : FlatModel μ ν p Q s a T)
    (S : IIDSample P ν) (hp : p ∈ Q) (J : E →ₗᵢ[ℝ] Lp ℝ 2 μ)
    (hc : ∀ u : E, (∫ x, ⟪s x, u⟫ ∂ν) = 0)
    (hj : ∀ u, J u ∈ T)
    (hs : FlatSecants (chord μ p '' Q) T) (hfill : FillsTangent (chord μ p '' Q) T)
    (ha : ∀ q ∈ Q, J (a q) = T.starProjection (chord μ p q))
    (ho : LocalOscillation μ ν p Q s a)
    {fit : ℕ → Ω → X → ℝ}
    (hcons : ∀ ρ η : ℝ, 0 < ρ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ρ ^ 2 < hellingerSq μ p (fit n ω)} < η)
    (hf : ∀ δ η : ℝ, 0 < δ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ¬ Compares S p Q n ω (fit n ω) δ} < η)
    (hm : ∀ n, AEMeasurable (fun ω ↦ scaled μ p n (fit n ω)) P) :
    TendstoInDistribution (fun n ω ↦ scaled μ p n (fit n ω)) atTop J (fun _ ↦ P)
      (multivariateGaussian (0 : E) 1) :=
  H.gaussian_of_graph S hp J hc hj hs hfill
    (H.empirical_of_oscillation S J hj hc ha ho) hcons hf hm

end Asymptotics.Intrinsic
end
