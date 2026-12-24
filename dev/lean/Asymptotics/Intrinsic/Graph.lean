module

public import Asymptotics.Intrinsic.Strict
public import Asymptotics.Intrinsic.Empirical
import all Asymptotics.Intrinsic.Envelope
public import Mathlib.Analysis.Calculus.InverseFunctionTheorem.FDeriv

set_option linter.style.header false

/-!
# Projecting a local set of chords onto its tangent space

## Deviations

The graph may have holes. Filling is a separate assumption for an open
chart. Identification is for points of the Hilbert space, hence for laws
with the same square root almost everywhere.
-/

@[expose] public section
open MeasureTheory Filter Topology Asymptotics
namespace Asymptotics.Intrinsic

variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
    {S : Set E} {T : Submodule ℝ E} [T.HasOrthogonalProjection]

/-- Normal components of all local differences are small relative to the secant. -/
def FlatSecants (S : Set E) (T : Submodule ℝ E) [T.HasOrthogonalProjection] : Prop :=
  ∀ ε : ℝ, 0 < ε → ∃ r : ℝ, 0 < r ∧ ∀ x ∈ S, ∀ y ∈ S, ‖x‖ ≤ r → ‖y‖ ≤ r →
    ‖x - y - T.starProjection (x - y)‖ ≤ ε * ‖x - y‖

/-- The domain is the projection of the chosen local patch. The lift
is the entire chord, with normal component lift u - u. -/
structure ProjectedGraph (S : Set E) (T : Submodule ℝ E) [T.HasOrthogonalProjection]
    (r : ℝ) (lift : T → E) : Prop where
  radius : 0 < r
  inverse : ∀ x ∈ S, ‖x‖ ≤ r → lift (T.orthogonalProjectionOnto x) = x
  slope : ∀ ε : ℝ, 0 < ε → ∃ δ : ℝ, 0 < δ ∧
    ∀ u ∈ T.orthogonalProjectionOnto '' (S ∩ Metric.closedBall 0 r),
    ∀ v ∈ T.orthogonalProjectionOnto '' (S ∩ Metric.closedBall 0 r),
    ‖u‖ ≤ δ → ‖v‖ ≤ δ → ‖lift u - lift v - (↑(u - v) : E)‖ ≤ ε * ‖u - v‖

/-- Arbitrarily small patches project onto neighborhoods of zero. -/
def FillsTangent (S : Set E) (T : Submodule ℝ E) [T.HasOrthogonalProjection] : Prop :=
  ∀ r : ℝ, 0 < r → T.orthogonalProjectionOnto '' (S ∩ Metric.closedBall 0 r) ∈ 𝓝 (0 : T)

/-- Sharp inverse estimate from the orthogonal decomposition. -/
theorem secant_inverse {x : E} {α : ℝ}
    (h : ‖x - T.starProjection x‖ ≤ α * ‖x‖) :
    Real.sqrt (1 - α ^ 2) * ‖x‖ ≤ ‖T.orthogonalProjectionOnto x‖ := by
  by_cases ha : 0 ≤ 1 - α ^ 2
  · apply le_of_sq_le_sq _ (norm_nonneg _)
    rw [mul_pow,Real.sq_sqrt ha]
    have hp := T.norm_sq_eq_add_norm_sq_starProjection x
    rw [Submodule.starProjection_orthogonal_val] at hp
    change _ ≤ ‖T.starProjection x‖ ^ 2
    nlinarith [pow_le_pow_left₀ (norm_nonneg _) h 2]
  rw [Real.sqrt_eq_zero_of_nonpos (le_of_not_ge ha),zero_mul]
  exact norm_nonneg _

theorem FlatSecants.inverse (hs : FlatSecants S T) :
    ∃ r : ℝ, 0 < r ∧ ∀ x ∈ S, ∀ y ∈ S, ‖x‖ ≤ r → ‖y‖ ≤ r →
      ‖x - y‖ ≤ 2 * ‖T.orthogonalProjectionOnto x - T.orthogonalProjectionOnto y‖ := by
  obtain ⟨r,hr,h⟩ := hs (1 / 2) (by norm_num)
  refine ⟨r,hr,fun x hx y hy hxr hyr ↦ ?_⟩
  rw [← map_sub]
  change _ ≤ 2 * ‖T.starProjection (x - y)‖
  linarith [h x hx y hy hxr hyr,norm_sub_norm_le (x - y) (T.starProjection (x - y))]

theorem FlatSecants.graph (hs : FlatSecants S T) (h0 : (0 : E) ∈ S) :
    ∃ r lift, ProjectedGraph S T r lift := by
  obtain ⟨r,hr,hi⟩ := hs.inverse
  let D := S ∩ Metric.closedBall (0 : E) r
  let P := T.orthogonalProjectionOnto
  have hinj : Set.InjOn P D := by
    intro x hx y hy he
    have h := hi x hx.1 y hy.1 (by simpa using hx.2) (by simpa using hy.2)
    change ‖x - y‖ ≤ 2 * ‖P x - P y‖ at h
    rw [he,sub_self,norm_zero,mul_zero] at h
    exact sub_eq_zero.mp (norm_le_zero_iff.mp h)
  let L := Function.invFunOn P D
  have hl : ∀ x ∈ S, ‖x‖ ≤ r → L (P x) = x :=
    fun x hx hn ↦ hinj.leftInvOn_invFunOn ⟨hx,by simpa using hn⟩
  refine ⟨r,L,hr,hl,?_⟩
  intro ε hε
  obtain ⟨b,hb,hs'⟩ := hs (ε / 2) (half_pos hε)
  refine ⟨b / 2,half_pos hb,?_⟩
  rintro _ ⟨x,⟨hx,hxr⟩,rfl⟩ _ ⟨y,⟨hy,hyr⟩,rfl⟩ hpx hpy
  simp only [Metric.mem_closedBall,dist_zero_right] at hxr hyr
  have hsmall (z : E) (hz : z ∈ S) (hzr : ‖z‖ ≤ r)
      (hp : ‖P z‖ ≤ b / 2) : ‖z‖ ≤ b := by
    have h := hi z hz 0 h0 hzr (by simpa using hr.le)
    simp only [map_zero,sub_zero] at h
    exact h.trans (by change 2 * ‖P z‖ ≤ b; linarith)
  have h := hs' x hx y hy (hsmall x hx hxr hpx) (hsmall y hy hyr hpy)
  rw [hl x hx hxr,hl y hy hyr]
  change ‖x - y - (↑(P x - P y) : E)‖ ≤ ε * ‖P x - P y‖
  have hh : (↑(P x - P y) : E) = T.starProjection (x - y) := by rw [← map_sub]; rfl
  rw [hh]
  exact h.trans (by
    have hle : ‖x - y‖ ≤ 2 * ‖P x - P y‖ := hi x hx y hy hxr hyr
    linarith [mul_le_mul_of_nonneg_left hle hε.le])

variable {r : ℝ} {lift : T → E}

theorem ProjectedGraph.secants (H : ProjectedGraph S T r lift) : FlatSecants S T := by
  intro ε hε
  obtain ⟨δ,hδ,hl⟩ := H.slope ε hε
  refine ⟨min r δ,lt_min H.radius hδ,?_⟩
  intro x hx y hy hr hs
  obtain ⟨hxr,hxδ⟩ := le_min_iff.mp hr
  obtain ⟨hyr,hyδ⟩ := le_min_iff.mp hs
  have h := hl _ ⟨x,⟨hx,by simpa using hxr⟩,rfl⟩ _ ⟨y,⟨hy,by simpa using hyr⟩,rfl⟩
    ((T.norm_orthogonalProjectionOnto_apply_le x).trans hxδ)
    ((T.norm_orthogonalProjectionOnto_apply_le y).trans hyδ)
  rw [H.inverse x hx hxr,H.inverse y hy hyr,← map_sub] at h
  exact h.trans (mul_le_mul_of_nonneg_left (T.norm_orthogonalProjectionOnto_apply_le _) hε.le)

theorem flatSecants_iff_graph (h0 : (0 : E) ∈ S) :
    FlatSecants S T ↔ ∃ r lift, ProjectedGraph S T r lift :=
  ⟨fun h ↦ h.graph h0, fun ⟨_,_,h⟩ ↦ h.secants⟩

theorem ProjectedGraph.on_image (H : ProjectedGraph S T r lift) {u : T}
    (hu : u ∈ T.orthogonalProjectionOnto '' (S ∩ Metric.closedBall 0 r)) :
    lift u ∈ S ∧ T.orthogonalProjectionOnto (lift u) = u ∧
      lift u - (u : E) ∈ Tᗮ := by
  obtain ⟨x,⟨hx,hxr⟩,rfl⟩ := hu
  rw [H.inverse x hx (by simpa using hxr)]
  exact ⟨hx,rfl,Submodule.sub_starProjection_mem_orthogonal _⟩

theorem ProjectedGraph.strict (H : ProjectedGraph S T r lift)
    (hf : T.orthogonalProjectionOnto '' (S ∩ Metric.closedBall 0 r) ∈ 𝓝 (0 : T)) :
    HasStrictFDerivAt lift T.subtypeL 0 := by
  apply HasStrictFDerivAt.of_isLittleO
  apply IsLittleO.of_bound
  intro ε hε
  obtain ⟨δ,hδ,hs⟩ := H.slope ε hε
  have hh := (show ∀ᶠ u in 𝓝 (0 : T),
    u ∈ T.orthogonalProjectionOnto '' (S ∩ Metric.closedBall 0 r) from hf).and
    (show ∀ᶠ u in 𝓝 (0 : T), u ∈ Metric.closedBall 0 δ from Metric.closedBall_mem_nhds _ hδ)
  filter_upwards [hh.prod_nhds hh] with z hz
  exact hs _ hz.1.1 _ hz.2.1 (by simpa using hz.1.2) (by simpa using hz.2.2)

section Chart
variable {V : Type*} [NormedAddCommGroup V] [NormedSpace ℝ V]
    {f : V → E} {A : V →L[ℝ] E}

/-- A strict parametrization of the local set. The coverage direction
excludes other branches approaching zero from outside the chart. -/
structure StrictChart (S : Set E) (f : V → E) (A : V →L[ℝ] E) : Prop where
  origin : f 0 = 0
  strict : HasStrictFDerivAt f A 0
  model : ∀ᶠ x in 𝓝 0, f x ∈ S
  cover : ∀ δ : ℝ, 0 < δ → ∃ ρ : ℝ, 0 < ρ ∧ ∀ z ∈ S, ‖z‖ ≤ ρ →
    ∃ x, ‖x‖ ≤ δ ∧ f x = z

theorem ProjectedGraph.chart (H : ProjectedGraph S T r lift) (h0 : (0 : E) ∈ S)
    (hf : T.orthogonalProjectionOnto '' (S ∩ Metric.closedBall 0 r) ∈ 𝓝 (0 : T)) :
    StrictChart S lift T.subtypeL := by
  refine ⟨by simpa using H.inverse 0 h0 (by simpa using H.radius.le), H.strict hf, ?_, ?_⟩
  · filter_upwards [hf] with u hu using (H.on_image hu).1
  intro δ hδ
  refine ⟨min δ r,lt_min hδ H.radius,fun x hx hn ↦ ?_⟩
  exact ⟨T.orthogonalProjectionOnto x,
    (T.norm_orthogonalProjectionOnto_apply_le x).trans (le_min_iff.mp hn).1,
    H.inverse x hx (le_min_iff.mp hn).2⟩

theorem StrictChart.estimate (H : StrictChart S f A) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ : ℝ, 0 < δ ∧ ∀ x y, ‖x‖ ≤ δ → ‖y‖ ≤ δ →
      ‖f x - f y - A (x - y)‖ ≤ ε * ‖x - y‖ := by
  obtain ⟨r,hr,h⟩ := Metric.eventually_nhds_iff.mp (H.strict.isLittleO.bound hε)
  refine ⟨r / 2,half_pos hr,fun x y hx hy ↦ ?_⟩
  apply h (y := (x,y))
  rw [Prod.dist_eq,dist_zero_right,dist_zero_right]
  exact max_lt (by linarith) (by linarith)

theorem StrictChart.fills [CompleteSpace V] [CompleteSpace T] (H : StrictChart S f A)
    (hr : LinearMap.range A.toLinearMap = T) : FillsTangent S T := by
  let P := T.orthogonalProjectionOnto
  have hd : HasStrictFDerivAt (fun x ↦ P (f x)) (P.comp A) 0 :=
    P.hasStrictFDerivAt.comp 0 H.strict
  have ho : map (fun x ↦ P (f x)) (𝓝 0) = 𝓝 (0 : T) := by
    rw [hd.map_nhds_eq_of_surj, H.origin, map_zero]
    apply LinearMap.range_eq_top.mpr
    intro u
    have hu : (u : E) ∈ LinearMap.range A.toLinearMap := hr.symm ▸ u.property
    obtain ⟨x,hx⟩ := hu
    refine ⟨x,?_⟩
    change P (A x) = u
    change A x = u at hx
    rw [hx]
    exact Submodule.orthogonalProjectionOnto_mem_subspace_eq_self u
  intro r hr'
  have hm : ∀ᶠ x in 𝓝 0, f x ∈ S ∩ Metric.closedBall (0 : E) r :=
    H.model.and (H.strict.continuousAt.eventually
      (show ∀ᶠ y in 𝓝 (f 0), y ∈ Metric.closedBall (0 : E) r by
        rw [H.origin]; exact Metric.closedBall_mem_nhds _ hr'))
  rw [← ho]
  exact hm.mono fun x hx ↦ ⟨f x,hx,rfl⟩

theorem StrictChart.inverse [FiniteDimensional ℝ V] (H : StrictChart S f A)
    (hi : Function.Injective A) :
    ∃ C δ : ℝ, 0 < C ∧ 0 < δ ∧ ∀ x y, ‖x‖ ≤ δ → ‖y‖ ≤ δ →
      ‖x - y‖ ≤ C * ‖f x - f y‖ := by
  obtain ⟨K,hK,hk⟩ := A.toLinearMap.injective_iff_antilipschitz.mp hi
  have hp : 0 < (K : ℝ) := by exact_mod_cast hK
  obtain ⟨δ,hδ,he⟩ := H.estimate (show 0 < 1 / (2 * (K : ℝ)) by positivity)
  refine ⟨2 * K,δ,by positivity,hδ,fun x y hx hy ↦ ?_⟩
  have hl : ‖x - y‖ ≤ K * ‖A (x - y)‖ := by
    simpa only [dist_eq_norm,map_sub,ContinuousLinearMap.coe_coe] using hk.le_mul_dist x y
  have ht := he x y hx hy
  rw [div_mul_eq_mul_div,one_mul,le_div_iff₀ (by positivity)] at ht
  nlinarith [mul_le_mul_of_nonneg_left
    (norm_sub_norm_le (A (x - y)) (f x - f y)) hp.le, norm_sub_rev (A (x - y)) (f x - f y)]

theorem StrictChart.secants [FiniteDimensional ℝ V] (H : StrictChart S f A)
    (hi : Function.Injective A) (hr : LinearMap.range A.toLinearMap = T) :
    FlatSecants S T := by
  obtain ⟨C,b,hC,hb,hl⟩ := H.inverse hi
  intro ε hε
  obtain ⟨δ,hδ,he⟩ := H.estimate (div_pos hε hC)
  obtain ⟨ρ,hρ,hcov⟩ := H.cover _ (lt_min hb hδ)
  refine ⟨ρ,hρ,?_⟩
  intro u hu v hv hur hvr
  obtain ⟨x,hx,rfl⟩ := hcov u hu hur
  obtain ⟨y,hy,rfl⟩ := hcov v hv hvr
  obtain ⟨hxb,hxδ⟩ := le_min_iff.mp hx
  obtain ⟨hyb,hyδ⟩ := le_min_iff.mp hy
  have hmem : A (x - y) ∈ T := by rw [← hr]; exact ⟨x - y,rfl⟩
  have hn := Tᗮ.norm_starProjection_apply_le (f x - f y - A (x - y))
  rw [Submodule.starProjection_orthogonal_val,map_sub T.starProjection,
    Submodule.starProjection_eq_self_iff.mpr hmem,
    show f x - f y - A (x - y) - (T.starProjection (f x - f y) - A (x - y)) =
      f x - f y - T.starProjection (f x - f y) by abel] at hn
  refine hn.trans ((he x y hxδ hyδ).trans ?_)
  rw [div_mul_eq_mul_div,div_le_iff₀ hC]
  exact (mul_le_mul_of_nonneg_left (hl x y hxb hyb) hε.le).trans_eq (by ring)

end Chart
/-- An open graph chart is equivalent to flat secants plus local filling.
The chart uses the orthogonal projection as its local inverse. -/
theorem strictChart_iff [FiniteDimensional ℝ T] (h0 : (0 : E) ∈ S) :
    (∃ f : T → E, StrictChart S f T.subtypeL ∧
      ∀ᶠ u in 𝓝 (0 : T), T.orthogonalProjectionOnto (f u) = u) ↔
    FlatSecants S T ∧ FillsTangent S T := by
  constructor
  · rintro ⟨f,H,_⟩
    have hr : LinearMap.range T.subtypeL.toLinearMap = T := by
      ext x
      exact ⟨fun ⟨y,hy⟩ ↦ hy ▸ y.property,fun hx ↦ ⟨⟨x,hx⟩,rfl⟩⟩
    exact ⟨H.secants (fun _ _ h ↦ Subtype.ext h) hr,H.fills hr⟩
  rintro ⟨hs,hf⟩
  obtain ⟨r,L,H⟩ := hs.graph h0
  refine ⟨L,H.chart h0 (hf r H.radius),?_⟩
  filter_upwards [hf r H.radius] with u hu using (H.on_image hu).2.1

/-- At statistical scales we can hit the projected target exactly, while
the entire scaled chord approximates the target in ambient norm. -/
theorem FlatSecants.reach (hs : FlatSecants S T) (h0 : (0 : E) ∈ S)
    (hf : FillsTangent S T) (u : T) {δ : ℝ} (hδ : 0 < δ) :
    ∀ᶠ n : ℕ in atTop, ∃ x ∈ S, T.orthogonalProjectionOnto (Real.sqrt n • x) = u ∧
      ‖Real.sqrt n • x - (u : E)‖ < δ := by
  obtain ⟨r,L,H⟩ := hs.graph h0
  have hc := H.chart h0 (hf r H.radius)
  let ε := δ / (‖u‖ + 1)
  have hε : 0 < ε := by unfold ε; positivity
  obtain ⟨b,hb,he⟩ := hc.estimate hε
  let t := fun n : ℕ ↦ Real.sqrt (n : ℝ)
  have ht : Tendsto t atTop atTop := Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  have hz : Tendsto (fun n ↦ (t n)⁻¹ • u) atTop (𝓝 0) := by
    simpa using (tendsto_inv_atTop_zero.comp ht).smul_const u
  filter_upwards [hz.eventually (hf r H.radius),
    hz.eventually (Metric.closedBall_mem_nhds (0 : T) hb),ht.eventually (eventually_gt_atTop 0)]
    with n hn hn' hp
  let v := (t n)⁻¹ • u
  have hv : t n • v = u := smul_inv_smul₀ hp.ne' _
  obtain ⟨hm,hi,_⟩ := H.on_image hn
  refine ⟨L v,hm,?_,?_⟩
  · change T.orthogonalProjectionOnto (t n • L v) = u
    rw [map_smul,hi]
    exact hv
  have hh := he v 0 (by simpa [v] using hn') (by simpa using hb.le)
  rw [hc.origin, sub_zero, sub_zero] at hh
  have hh' := mul_le_mul_of_nonneg_left hh hp.le
  rw [← Real.norm_of_nonneg hp.le,← norm_smul,mul_left_comm,← norm_smul,hv] at hh'
  change ‖t n • L v - (u : E)‖ < δ
  rw [smul_sub,← map_smul,hv] at hh'
  exact hh'.trans_lt (by
    have heq : ε * (‖u‖ + 1) = δ := div_mul_cancel₀ _ (by positivity)
    linarith)

theorem StrictChart.identifiable {V : Type*} [NormedAddCommGroup V] [NormedSpace ℝ V]
    [FiniteDimensional ℝ V] {f : V → E} {A : V →L[ℝ] E}
    (H : StrictChart S f A) (hi : Function.Injective A) :
    ∃ δ : ℝ, 0 < δ ∧ Set.InjOn f (Metric.closedBall 0 δ) := by
  obtain ⟨C,δ,_,hδ,h⟩ := H.inverse hi
  refine ⟨δ,hδ,?_⟩
  intro x hx y hy he
  have hs := h x y (by simpa using hx) (by simpa using hy)
  rw [he,sub_self,norm_zero,mul_zero] at hs
  exact sub_eq_zero.mp (norm_le_zero_iff.mp hs)

section Laws
open ProbabilityTheory RealInnerProductSpace
variable {X Ω : Type*} [MeasurableSpace X] [MeasurableSpace Ω]
    {μ ν : Measure X} {P : Measure Ω} {p : X → ℝ} {Q : Set (X → ℝ)}
    {W : Submodule ℝ (Lp ℝ 2 μ)} [W.HasOrthogonalProjection] {d : ℕ}
    {s : X → EuclideanSpace ℝ (Fin d)} {a : (X → ℝ) → EuclideanSpace ℝ (Fin d)}
local notation "V" => EuclideanSpace ℝ (Fin d)

theorem zero_mem_chords (hp : p ∈ Q) (μ : Measure X) : 0 ∈ chord μ p '' Q := by
  refine ⟨p,hp,?_⟩
  simp only [chord,sub_self,mul_zero,show (fun _ : X ↦ (0 : ℝ)) = 0 from rfl]
  split
  · exact MemLp.toLp_zero _
  · rfl

/-- No filling assumption is needed for the individual normal bound. -/
theorem FlatSecants.normalSmall (hs : FlatSecants (chord μ p '' Q) W) (hp : p ∈ Q)
    (hq : ∀ q ∈ Q, Integrable q μ ∧ ∀ x, 0 ≤ q x) :
    NormalSmall μ p Q W := by
  intro ε hε
  obtain ⟨b,hb,h⟩ := hs (Real.sqrt ε / 2) (by positivity)
  refine ⟨b / 2,half_pos hb,?_⟩
  intro r hr hrb q hm hd
  have he := chord_sq (hq p hp).1 (hq p hp).2 (hq q hm).1 (hq q hm).2
  have hu : ‖chord μ p q‖ ≤ 2 * r := by
    apply le_of_sq_le_sq _ (by positivity)
    nlinarith
  have ht := h _ ⟨q,hm,rfl⟩ 0 (zero_mem_chords hp μ) (hu.trans (by linarith))
    (by simpa using hb.le)
  rw [sub_zero] at ht
  have hl := ht.trans (mul_le_mul_of_nonneg_left hu (by positivity))
  refine (pow_le_pow_left₀ (norm_nonneg _) hl 2).trans_eq ?_
  rw [show Real.sqrt ε / 2 * (2 * r) = Real.sqrt ε * r by ring,mul_pow,Real.sq_sqrt hε.le]

theorem FlatSecants.uniformFlat (hs : FlatSecants (chord μ p '' Q) W) (hp : p ∈ Q)
    (hq : ∀ q ∈ Q, Integrable q μ ∧ ∀ x, 0 ≤ q x)
    {v : (X → ℝ) → X → ℝ} (hv : ∀ q ∈ Q, ⇑(W.starProjection (chord μ p q)) =ᵐ[μ] v q)
    (hsel : ShortSelector μ p Q v) : UniformFlat μ p Q v :=
  hsel.uniformFlat (hq p hp).1 (hq p hp).2 hq hv (hs.normalSmall hp hq)

/-- Directly discharges the reachability argument of the Gaussian theorems. -/
theorem FlatSecants.chord_reach (hs : FlatSecants (chord μ p '' Q) W)
    (hfill : FillsTangent (chord μ p '' Q) W) (hp : p ∈ Q)
    (J : V →ₗᵢ[ℝ] Lp ℝ 2 μ) (hj : ∀ u, J u ∈ W) (u : V) (δ : ℝ) (hδ : 0 < δ) :
    ∀ᶠ n : ℕ in atTop, ∃ q ∈ Q, ‖scaled μ p n q - J u‖ < δ := by
  filter_upwards [hs.reach (zero_mem_chords hp μ) hfill ⟨J u,hj u⟩ hδ] with n hn
  obtain ⟨_,⟨q,hq,rfl⟩,_,hd⟩ := hn
  exact ⟨q,hq,hd⟩

variable [IsProbabilityMeasure P]

/-- The law-space limit with reachability derived from the projected graph. -/
theorem FlatModel.gaussian_of_graph [MeasurableSpace (Lp ℝ 2 μ)] [BorelSpace (Lp ℝ 2 μ)]
    [SecondCountableTopology (Lp ℝ 2 μ)] (H : FlatModel μ ν p Q s a W)
    (S : IIDSample P ν) (hp : p ∈ Q) (J : V →ₗᵢ[ℝ] Lp ℝ 2 μ)
    (hc : ∀ u : V, (∫ x, ⟪s x, u⟫ ∂ν) = 0)
    (hj : ∀ u, J u ∈ W)
    (hs : FlatSecants (chord μ p '' Q) W) (hfill : FillsTangent (chord μ p '' Q) W)
    (hE : EmpiricalSmall S μ p Q (fun n ω ↦ J (normalizedScore S s n ω)))
    {fit : ℕ → Ω → X → ℝ}
    (hcons : ∀ ρ η : ℝ, 0 < ρ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ρ ^ 2 < hellingerSq μ p (fit n ω)} < η)
    (hf : ∀ δ η : ℝ, 0 < δ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ¬ Compares S p Q n ω (fit n ω) δ} < η)
    (hm : ∀ n, AEMeasurable (fun ω ↦ scaled μ p n (fit n ω)) P) :
    TendstoInDistribution (fun n ω ↦ scaled μ p n (fit n ω)) atTop J (fun _ ↦ P)
      (multivariateGaussian (0 : V) 1) :=
  H.gaussian_of_empirical S hp J hc (hs.chord_reach hfill hp J hj) hE hcons hf hm

end Laws
end Asymptotics.Intrinsic
end
