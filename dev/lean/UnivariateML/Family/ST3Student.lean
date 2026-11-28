module

public import UnivariateML.Family.Student2Free
public import UnivariateML.Family.Student2Inward
public import UnivariateML.Family.StudentCauchy
import UnivariateML.Family.StudentGeodesic
public import UnivariateML.Family.ClosedForm
public import Mathlib.Topology.Instances.EReal.Lemmas

import Mathlib.Tactic.ByContra
import Mathlib.Tactic.NormNum
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.FinCases
import Mathlib.Data.Fin.VecNotation
import Mathlib.Analysis.Complex.ExponentialBounds
import Mathlib.Analysis.Real.Pi.Bounds
import Mathlib.Analysis.Convex.SpecificFunctions.Basic
import Mathlib.Analysis.SpecialFunctions.FrullaniIntegral
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Ring
import Mathlib.Topology.Sequences

set_option linter.style.header false

/-!
# Joint shape, location, and scale limits for Student likelihoods

The fitted charts use ordinary scale. At df above two it is related to the
public standard deviation by the positive factor `sqrt ((q - 2) / q)`.
Likelihood comparisons use positive density products. The checkable
screens are proved in log units before exponentiation.
-/

@[expose] public section

open Set Filter Topology Real

namespace UnivariateML.ST3Student

private theorem continuousAtLogGamma {z : ℝ} (hz : 0 < z) :
    ContinuousAt (fun t ↦ log (Gamma t)) z :=
  ((differentiableAt_Gamma (fun k ↦ ne_of_gt
    ((neg_nonpos.mpr (Nat.cast_nonneg k)).trans_lt hz))).log
    (Gamma_pos_of_pos hz).ne').continuousAt

private theorem finiteShapeFace {n : ℕ} (x : Fin n → ℝ)
    {ι : Type*} {l : Filter ι} {m a v : ι → ℝ} {b s q : ℝ}
    (hs : 0 < s) (hq : 0 < q)
    (hm : Tendsto m l (𝓝 b)) (ha : Tendsto a l (𝓝 s)) (hv : Tendsto v l (𝓝 q)) :
    Tendsto (fun j ↦ TDist.likelihood x (m j) (v j) (a j)) l
      (𝓝 (TDist.likelihood x b q s)) := by
  have hΓ₁ := (continuousAtLogGamma (show 0 < (q + 1) / 2 by positivity)).tendsto.comp
    ((hv.add_const 1).div_const 2)
  have hΓ₂ := (continuousAtLogGamma (show 0 < q / 2 by positivity)).tendsto.comp (hv.div_const 2)
  have hN := (hΓ₁.sub hΓ₂).sub (((hv.mul_const π).log (by positivity)).div_const 2)
  have hS (i : Fin n) :
      Tendsto (fun j ↦ TDist.logNormalizer (v j) - log (a j) -
        (v j + 1) / 2 * log (1 + (x i - m j)^2 / (v j * (a j)^2))) l
        (𝓝 (TDist.logNormalizer q - log s -
          (q + 1) / 2 * log (1 + (x i - b)^2 / (q * s^2)))) := by
    have hR := (((tendsto_const_nhds (x := x i)).sub hm).pow 2).div
      (hv.mul (ha.pow 2)) (by positivity)
    exact (hN.sub (ha.log hs.ne')).sub
      (((hv.add_const 1).div_const 2).mul ((hR.const_add 1).log (by positivity)))
  exact continuous_exp.continuousAt.tendsto.comp (tendsto_finsetSum _ fun i _ ↦ hS i)

private theorem normalProduct {n : ℕ} (x : Fin n → ℝ) (b : ℝ) {s : ℝ} (hs : 0 < s) :
    (∏ i, TDist.normalDensity b s (x i)) = Real.exp (Normal.logLik x b s) := by
  rw [Normal.logLik_formula x b hs]
  simp only [TDist.normalDensity, ← Real.exp_sum]
  congr 1
  simp only [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
    nsmul_eq_mul, ← Finset.sum_div, Normal.residual]
  rw [div_div, mul_comm (s^2)]
  ring

private theorem normalFace_eq {n : ℕ} (x : Fin n → ℝ) (b : ℝ) {s : ℝ} (hs : 0 < s) :
    (∏ i, 2 * SkewLSGaussian.φ ((x i-b)/s)/s) / (2 : ℝ)^n =
      ∏ i, TDist.normalDensity b s (x i) := by
  have h := (SkewLSHalfT.half_normal_path x b hs).div_const ((2 : ℝ)^n)
  have h' : Tendsto (fun v : ℝ ↦ TDist.likelihood x b v s) atTop
      (𝓝 ((∏ i, 2 * SkewLSGaussian.φ ((x i-b)/s)/s) / (2 : ℝ)^n)) := by
    simpa only [SkewLSHalfT.likelihood, mul_div_cancel_left₀ _
      (by positivity : (2 : ℝ)^n ≠ 0)] using h
  exact tendsto_nhds_unique h' (Student2Normal.moving_normal_face x hs
    (m := fun _ : ℝ ↦ b) (a := fun _ ↦ s) (v := id)
    tendsto_const_nhds tendsto_const_nhds tendsto_id)

private theorem criticalPathBelow {n : ℕ} (x : Fin n → ℝ) (b : ℝ) {q : ℝ}
    {m a v : ℕ → ℝ} (hq : 0 < q) (he : TDist.exponent x b q = 0)
    (hm : Tendsto m atTop (𝓝 b)) (ha : Tendsto a atTop (𝓝[>] 0))
    (hv : Tendsto v atTop (𝓝 q))
    (hdiv : Tendsto (fun j ↦ TDist.likelihood x (m j) (v j) (a j)) atTop atTop) :
    ∀ᶠ j in atTop, v j < q := by
  by_contra h
  have hf : ∃ᶠ j in atTop, q ≤ v j := by simpa [Filter.Frequently, not_lt] using h
  let l : Filter ℕ := atTop ⊓ 𝓟 {j | q ≤ v j}
  have : NeBot l := frequently_iff_neBot.mp hf
  have hl : l ≤ atTop := inf_le_left
  have hge : ∀ᶠ j in l, q ≤ v j :=
    eventually_inf_principal.mpr (.of_forall fun _ h ↦ h)
  have hub := (Student2MovingCollapse.moving_shape_collapse x b hq
    (hm.mono_left hl) (ha.mono_left hl) (hv.mono_left hl)).2 he hge
  let B := exp (TDist.collapseLogValue x b q) + 1
  obtain ⟨_,hlt,hge⟩ := ((hub B (lt_add_one _)).and
    ((hdiv.mono_left hl).eventually_ge_atTop B)).exists
  exact hlt.not_ge hge

set_option maxHeartbeats 750000 in
-- The proof splits both compactified coordinates and checks the divergence paths.
/-- With location held, any contact makes the fitted likelihood unbounded.
For a path with convergent compactified coordinates, a divergent likelihood
is possible only in the listed corners. The zero-shape and critical-shape
corners have explicit divergent paths. Without contact, a positive
boundary limit can only be a Gaussian at positive scale. -/
theorem lst_mu_failure {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) (b : ℝ) :
    let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
    let L := fun p : ℝ × ℝ ↦ TDist.likelihood x b p.1 p.2
    let N := SkewLSHalfT.normalFace x b / (2 : ℝ)^n
    let contact := ∃ i, x i = b
    ((¬ BddAbove (L '' D)) ↔ contact) ∧
    ((¬ contact) →
      (∀ s > 0, (∏ i, TDist.normalDensity b s (x i)) ≤ N ∧
        ((∏ i, TDist.normalDensity b s (x i)) = N ↔ s = Normal.sd x b)) ∧
      Tendsto (fun v : ℝ ↦ L (v,Normal.sd x b)) atTop (𝓝 N) ∧
      ((¬ ∃ p ∈ D, IsMaxOn L D p) → IsLUB (L '' D) N)) ∧
    (∀ v a : ℕ → ℝ, (∀ j, (v j, a j) ∈ D) →
      ∀ q s : EReal,
      Tendsto (fun j ↦ (v j : EReal)) atTop (𝓝 q) →
      Tendsto (fun j ↦ (a j : EReal)) atTop (𝓝 s) →
      (Tendsto (fun j ↦ L (v j, a j)) atTop atTop →
        contact ∧ s = (0 : ℝ) ∧
        (q = (0 : ℝ) ∨
          (q = ⊤ ∧ ∀ i, x i = b) ∨
          ∃ r : ℝ, 0 < r ∧ q = r ∧
            (TDist.exponent x b r < 0 ∨
              TDist.exponent x b r = 0 ∧ ∀ᶠ j in atTop, v j < r)))) ∧
    (∀ q > 0, TDist.exponent x b q < 0 →
      Tendsto (fun a : ℝ ↦ L (q,a)) (𝓝[>] 0) atTop) ∧
    ((∀ i, x i = b) → Tendsto (fun t : ℝ ↦ L (t,t⁻¹)) atTop atTop) ∧
    (contact → Tendsto (fun t : ℝ ↦ L (t, Real.exp (-(t^2)⁻¹))) (𝓝[>] 0) atTop) ∧
    (∀ q > 0, TDist.exponent x b q = 0 →
      Tendsto (fun t : ℝ ↦ L (q-t, Real.exp (-(t^2)⁻¹))) (𝓝[>] 0) atTop) ∧
    ((∀ i, x i ≠ b) → ∀ v a : ℕ → ℝ, (∀ j, (v j, a j) ∈ D) →
      ∃ φ : ℕ → ℕ, StrictMono φ ∧
        ((∃ p ∈ D, Tendsto (fun j ↦ (v (φ j), a (φ j))) atTop (𝓝 p)) ∨
          Tendsto (fun j ↦ L (v (φ j), a (φ j))) atTop (𝓝 0) ∨
          ∃ s > 0, Tendsto (v ∘ φ) atTop atTop ∧ Tendsto (a ∘ φ) atTop (𝓝 s) ∧
            Tendsto (fun j ↦ L (v (φ j), a (φ j))) atTop
              (𝓝 (∏ i, TDist.normalDensity b s (x i))))) := by
  dsimp only
  obtain ⟨hB,hN,hlarge,hzero,hcontact,hcrit,hfinite,hnormal,hcorner⟩ :=
    Student2MovingCollapse.lst_held_location_failure x hn b
  have nonnegEnd {f : ℕ → ℝ} (hp : ∀ᶠ j in atTop, 0 < f j) {z : EReal}
      (ht : Tendsto (fun j ↦ (f j : EReal)) atTop (𝓝 z)) : (0 : EReal) ≤ z :=
    ge_of_tendsto ht (hp.mono fun j h ↦ by exact_mod_cast h.le)
  refine ⟨hB,?_,?_,?_,?_,hcontact,hcrit,?_⟩
  · intro h
    have hx : ∀ i, x i ≠ b := fun i hi ↦ h ⟨i,hi⟩
    have hx' : ∃ i, x i ≠ b := ⟨⟨0,hn⟩,hx _⟩
    have ⟨hs,hmax⟩ := (Normal.heldMean hn hx' (Normal.sd x b)).mpr rfl
    have hface := normalFace_eq x b hs
    change SkewLSHalfT.normalFace x b / (2 : ℝ)^n = _ at hface
    refine ⟨?_,?_,hN hx⟩
    · intro s hs'
      rw [hface,normalProduct x b hs',normalProduct x b hs]
      refine ⟨Real.exp_le_exp.mpr (hmax hs'),?_⟩
      constructor
      · intro he
        apply (Normal.heldMean hn hx' s).mp
        exact ⟨hs',fun t ht ↦ (hmax ht).trans (Real.exp_injective he).symm.le⟩
      · rintro rfl
        rfl
    · rw [hface]
      exact hnormal hs tendsto_const_nhds tendsto_id
  · intro v a hp q s hv ha hdiv
    refine ⟨hB.mp ?_,?_⟩
    · rintro ⟨U,hU⟩
      obtain ⟨j,hj⟩ := (hdiv.eventually_gt_atTop U).exists
      exact hj.not_ge (hU ⟨(v j,a j),hp j,rfl⟩)
    have hvp : ∀ᶠ j in atTop, 0 < v j := .of_forall fun j ↦ (hp j).1
    have hap : ∀ᶠ j in atTop, 0 < a j := .of_forall fun j ↦ (hp j).2
    have hnq := nonnegEnd hvp hv
    have hns := nonnegEnd hap ha
    have noFinite {y : ℝ}
        (hy : Tendsto (fun j ↦ TDist.likelihood x b (v j) (a j)) atTop (𝓝 y)) : False := by
      obtain ⟨j,h₁,h₂⟩ := ((hy.eventually (Iio_mem_nhds (lt_add_one y))).and
        (hdiv.eventually_ge_atTop (y+1))).exists
      exact h₁.not_ge h₂
    cases s using EReal.rec with
    | bot => simp at hns
    | top => exact (noFinite (hlarge (EReal.tendsto_coe_nhds_top_iff.mp ha) hvp)).elim
    | coe s =>
      have hs := EReal.tendsto_coe.mp ha
      have hs₀ : 0 ≤ s := by exact_mod_cast hns
      cases q using EReal.rec with
      | bot => simp at hnq
      | top =>
        have ht := EReal.tendsto_coe_nhds_top_iff.mp hv
        rcases hs₀.eq_or_lt with rfl | hs'
        · refine ⟨rfl,Or.inr (Or.inl ?_)⟩
          by_contra! hx
          exact noFinite ((hcorner (tendsto_nhdsWithin_iff.mpr ⟨hs,hap⟩) ht).1 (hx rfl))
        · exact (noFinite (hnormal hs' hs ht)).elim
      | coe q =>
        have hq := EReal.tendsto_coe.mp hv
        have hq₀ : 0 ≤ q := by exact_mod_cast hnq
        rcases hq₀.eq_or_lt with rfl | hq'
        · have ht : Tendsto v atTop (𝓝[>] 0) := tendsto_nhdsWithin_iff.mpr ⟨hq,hvp⟩
          rcases hs₀.eq_or_lt with rfl | hs'
          · exact ⟨rfl,Or.inl rfl⟩
          · exact (noFinite (hzero hap ht (.inr ⟨s/2,half_pos hs',
              (hs.eventually (Ioi_mem_nhds (half_lt_self hs'))).mono fun _ h ↦ h.le⟩))).elim
        · rcases hs₀.eq_or_lt with rfl | hs'
          · let E := TDist.exponent x b q
            have hzeroScale : Tendsto a atTop (𝓝[>] 0) := tendsto_nhdsWithin_iff.mpr ⟨hs,hap⟩
            refine ⟨rfl,Or.inr (Or.inr ⟨q,hq',rfl,?_⟩)⟩
            rcases lt_trichotomy E 0 with he | he | he
            · exact .inl he
            · exact .inr ⟨he, criticalPathBelow x b hq' he tendsto_const_nhds hzeroScale hq hdiv⟩
            · exact (noFinite ((hfinite hq' hzeroScale hq).1 he)).elim
          · exact (noFinite (finiteShapeFace x hs' hq'
              (m := fun _ ↦ b) tendsto_const_nhds hs hq)).elim
  · intro q hq he
    exact (hfinite hq tendsto_id tendsto_const_nhds).2 he
  · intro hx
    have hs : Tendsto (fun t : ℝ ↦ t⁻¹) atTop (𝓝[>] 0) :=
      tendsto_nhdsWithin_iff.mpr ⟨tendsto_inv_atTop_zero,
        (eventually_gt_atTop (0 : ℝ)).mono fun _ ht ↦ inv_pos.mpr ht⟩
    exact (hcorner hs tendsto_id).2 hx
  · intro hx v a hp
    let u : ℕ → EReal × EReal := fun j ↦ (v j,a j)
    obtain ⟨z,φ,hφ,hz⟩ := CompactSpace.tendsto_subseq u
    have hv := (continuous_fst.tendsto z).comp hz
    have ha := (continuous_snd.tendsto z).comp hz
    change Tendsto (fun j ↦ ((v ∘ φ) j : EReal)) atTop (𝓝 z.1) at hv
    change Tendsto (fun j ↦ ((a ∘ φ) j : EReal)) atTop (𝓝 z.2) at ha
    have hvp : ∀ᶠ j in atTop, 0 < (v ∘ φ) j := .of_forall fun j ↦ (hp (φ j)).1
    have hap : ∀ᶠ j in atTop, 0 < (a ∘ φ) j := .of_forall fun j ↦ (hp (φ j)).2
    have hnq := nonnegEnd hvp hv
    have hns := nonnegEnd hap ha
    refine ⟨φ,hφ,?_⟩
    cases z with
    | mk q s =>
      cases s using EReal.rec with
      | bot => simp at hns
      | top => exact .inr (.inl (hlarge (EReal.tendsto_coe_nhds_top_iff.mp ha) hvp))
      | coe s =>
        have hs := EReal.tendsto_coe.mp ha
        change (0 : EReal) ≤ (s : EReal) at hns
        have hs₀ : 0 ≤ s := by exact_mod_cast hns
        cases q using EReal.rec with
        | bot => simp at hnq
        | top =>
          have ht := EReal.tendsto_coe_nhds_top_iff.mp hv
          rcases hs₀.eq_or_lt with rfl | hs'
          · have i : Fin n := ⟨0,hn⟩
            exact .inr (.inl ((hcorner (tendsto_nhdsWithin_iff.mpr ⟨hs,hap⟩) ht).1 ⟨i,hx i⟩))
          · exact .inr (.inr ⟨s,hs',ht,hs,hnormal hs' hs ht⟩)
        | coe q =>
          have hq := EReal.tendsto_coe.mp hv
          change (0 : EReal) ≤ (q : EReal) at hnq
          have hq₀ : 0 ≤ q := by exact_mod_cast hnq
          rcases hq₀.eq_or_lt with rfl | hq'
          · exact .inr (.inl (hzero hap (tendsto_nhdsWithin_iff.mpr ⟨hq,hvp⟩) (.inl hx)))
          · rcases hs₀.eq_or_lt with rfl | hs'
            · have he : 0 < TDist.exponent x b q := by
                simpa [TDist.exponent,TDist.multiplicity,hx] using
                  mul_pos hq' (show (0 : ℝ) < n by exact_mod_cast hn)
              exact .inr (.inl ((hfinite hq' (tendsto_nhdsWithin_iff.mpr ⟨hs,hap⟩) hq).1 he))
            · exact .inl ⟨(q,s),⟨hq',hs'⟩,hq.prodMk_nhds hs⟩

/-- A sequence escapes a fitted chart if no subsequence converges in the chart. -/
def Escapes (D : Set (ℝ × ℝ × ℝ)) (p : ℕ → ℝ × ℝ × ℝ) : Prop :=
  ∀ z ∈ D, ∀ φ : ℕ → ℕ, StrictMono φ → ¬ Tendsto (p ∘ φ) atTop (𝓝 z)

/-- The centre constraint and the ordinary-scale shape chart. -/
def chart (M : Set ℝ) (r : ℝ) (included : Bool) : Set (ℝ × ℝ × ℝ) :=
  {p | p.1 ∈ M ∧ 0 < p.2.1 ∧ (if included then r ≤ p.2.2 else r < p.2.2)}

/-- The joint likelihood on the ordinary-scale chart. -/
noncomputable def value {n : ℕ} (x : Fin n → ℝ) (p : ℝ × ℝ × ℝ) : ℝ :=
  TDist.likelihood x p.1 p.2.2 p.2.1

private theorem compactCoordinates {M : Set ℝ} (hM : IsClosed M) {r : ℝ}
    {included : Bool} {p : ℕ → ℝ × ℝ × ℝ} (hp : ∀ j, p j ∈ chart M r included) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧
      let m := fun j ↦ (p (φ j)).1
      let a := fun j ↦ (p (φ j)).2.1
      let v := fun j ↦ (p (φ j)).2.2
      Tendsto m atTop (cocompact ℝ) ∨ Tendsto a atTop atTop ∨
        ∃ b ∈ M, Tendsto m atTop (𝓝 b) ∧
          ∃ s ≥ 0, Tendsto a atTop (𝓝 s) ∧
            (Tendsto v atTop atTop ∨ ∃ q ≥ r, Tendsto v atTop (𝓝 q)) := by
  let u : ℕ → EReal × EReal × EReal := fun j ↦ ((p j).1, (p j).2.1, (p j).2.2)
  obtain ⟨z,φ,hφ,hz⟩ := CompactSpace.tendsto_subseq u
  let m := fun j ↦ (p (φ j)).1
  let a := fun j ↦ (p (φ j)).2.1
  let v := fun j ↦ (p (φ j)).2.2
  have hm : Tendsto (fun j ↦ (m j : EReal)) atTop (𝓝 z.1) :=
    (continuous_fst.tendsto z).comp hz
  have ha : Tendsto (fun j ↦ (a j : EReal)) atTop (𝓝 z.2.1) :=
    ((continuous_fst.comp continuous_snd).tendsto z).comp hz
  have hv : Tendsto (fun j ↦ (v j : EReal)) atTop (𝓝 z.2.2) :=
    ((continuous_snd.comp continuous_snd).tendsto z).comp hz
  have hap : ∀ᶠ j in atTop, 0 ≤ (a j : EReal) := .of_forall fun j ↦ by
    exact_mod_cast (hp (φ j)).2.1.le
  have hvp : ∀ᶠ j in atTop, (r : EReal) ≤ v j := .of_forall fun j ↦ by
    have h := (hp (φ j)).2.2
    cases included
    · exact_mod_cast (show r < v j from h).le
    · exact_mod_cast (show r ≤ v j from h)
  refine ⟨φ,hφ,?_⟩
  dsimp only
  generalize him : z.1 = zm at hm
  generalize hia : z.2.1 = za at ha
  generalize hiv : z.2.2 = zv at hv
  cases zm using EReal.rec with
  | bot =>
    exact .inl ((EReal.tendsto_coe_nhds_bot_iff.mp hm).mono_right
      (by rw [cocompact_eq_atBot_atTop]; exact le_sup_left))
  | top =>
    exact .inl ((EReal.tendsto_coe_nhds_top_iff.mp hm).mono_right
      (by rw [cocompact_eq_atBot_atTop]; exact le_sup_right))
  | coe b =>
    have hmb := EReal.tendsto_coe.mp hm
    have hb := hM.mem_of_tendsto hmb (.of_forall fun j ↦ (hp (φ j)).1)
    cases za using EReal.rec with
    | bot => simpa using ge_of_tendsto ha hap
    | top => exact .inr (.inl (EReal.tendsto_coe_nhds_top_iff.mp ha))
    | coe s =>
      have hs : 0 ≤ s := by exact_mod_cast ge_of_tendsto ha hap
      refine .inr (.inr ⟨b,hb,hmb,s,hs,EReal.tendsto_coe.mp ha,?_⟩)
      cases zv using EReal.rec with
      | bot => simpa using ge_of_tendsto hv hvp
      | top => exact .inl (EReal.tendsto_coe_nhds_top_iff.mp hv)
      | coe q =>
        have hq : r ≤ q := by exact_mod_cast ge_of_tendsto hv hvp
        exact .inr ⟨q,hq,EReal.tendsto_coe.mp hv⟩

/-- Necessary limits of a divergent path, after extracting a subsequence.
The critical finite-shape branch records the side of approach. -/
def DivergentExit {n : ℕ} (x : Fin n → ℝ) (M : Set ℝ) (r : ℝ)
    (p : ℕ → ℝ × ℝ × ℝ) : Prop :=
  ∃ φ : ℕ → ℕ, StrictMono φ ∧
    ∃ b ∈ M, Tendsto (fun j ↦ (p (φ j)).1) atTop (𝓝 b) ∧
      Tendsto (fun j ↦ (p (φ j)).2.1) atTop (𝓝[>] 0) ∧
      ((Tendsto (fun j ↦ (p (φ j)).2.2) atTop atTop ∧ ∀ i, x i = b) ∨
        ∃ q ≥ r, Tendsto (fun j ↦ (p (φ j)).2.2) atTop (𝓝 q) ∧
          (∃ i, x i = b) ∧ (TDist.exponent x b q < 0 ∨
            TDist.exponent x b q = 0 ∧ r < q ∧ ∀ᶠ j in atTop, (p (φ j)).2.2 < q))

private theorem divergentExit {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    {M : Set ℝ} (hM : IsClosed M) {r : ℝ} (hr : 1 ≤ r) {included : Bool}
    (p : ℕ → ℝ × ℝ × ℝ) (hp : ∀ j, p j ∈ chart M r included)
    (hdiv : Tendsto (value x ∘ p) atTop atTop) :
    DivergentExit x M r p := by
  obtain ⟨φ,hφ,hex⟩ := compactCoordinates hM hp
  dsimp only at hex
  have hD := hdiv.comp hφ.tendsto_atTop
  have ha : ∀ᶠ j in atTop, 0 < (p (φ j)).2.1 :=
    .of_forall fun j ↦ (hp (φ j)).2.1
  have hv : ∀ᶠ j in atTop, r ≤ (p (φ j)).2.2 := .of_forall fun j ↦ by
    have h := (hp (φ j)).2.2
    cases included
    · exact (show r < (p (φ j)).2.2 from h).le
    · exact h
  have hv₁ := hv.mono fun _ h ↦ hr.trans h
  have noFinite {y : ℝ} (h : Tendsto (value x ∘ p ∘ φ) atTop (𝓝 y)) : False := by
    obtain ⟨_,hlt,hge⟩ := ((h.eventually (Iio_mem_nhds (lt_add_one y))).and
      (hD.eventually_ge_atTop (y+1))).exists
    exact hlt.not_ge hge
  rcases hex with hfar | hbig | ⟨b,hb,hm,s,hs,hsLim,hq⟩
  · exact (noFinite (Student2Normal.moving_shape_remote_ends x hn ha hv₁ (.inr hfar))).elim
  · exact (noFinite (Student2Normal.moving_shape_remote_ends x hn ha hv₁ (.inl hbig))).elim
  rcases hs.eq_or_lt with rfl | hs
  · have ha₀ : Tendsto (fun j ↦ (p (φ j)).2.1) atTop (𝓝[>] 0) :=
      tendsto_nhdsWithin_iff.mpr ⟨hsLim,ha⟩
    refine ⟨φ,hφ,b,hb,hm,ha₀,?_⟩
    rcases hq with hq | ⟨q,hqr,hq⟩
    · refine .inl ⟨hq,?_⟩
      by_contra! h
      exact noFinite (Student2Normal.zero_scale_normal_corner x hm ha₀ hq h)
    · have hq₀ : 0 < q := zero_lt_one.trans_le (hr.trans hqr)
      have he : TDist.exponent x b q ≤ 0 := by
        by_contra! h
        exact noFinite ((Student2MovingCollapse.moving_shape_collapse x b hq₀ hm ha₀ hq).1 h)
      have hatom : ∃ i, x i = b := by
        by_contra! h
        have hn' : (0 : ℝ) < n := by exact_mod_cast hn
        exact (mul_pos hq₀ hn').not_ge (by simpa [TDist.exponent,TDist.multiplicity,h] using he)
      refine .inr ⟨q,hqr,hq,hatom,?_⟩
      rcases he.lt_or_eq with he | he
      · exact .inl he
      · have hbelow := criticalPathBelow x b hq₀ he hm ha₀ hq hD
        refine .inr ⟨he,lt_of_le_of_ne hqr ?_,hbelow⟩
        rintro rfl
        obtain ⟨_,hlt,hge⟩ := (hbelow.and hv).exists
        exact hlt.not_ge hge
  · rcases hq with hq | ⟨q,hqr,hq⟩
    · exact (noFinite (Student2Normal.moving_normal_face x hs hm hsLim hq)).elim
    · exact (noFinite (finiteShapeFace x hs (zero_lt_one.trans_le (hr.trans hqr))
        hm hsLim hq)).elim

/-- The positive boundary traces of a bounded winning sequence. Each clause
records the limiting parameters and the attained boundary height. -/
def WinningExit {n : ℕ} (x : Fin n → ℝ) (M : Set ℝ) (r : ℝ) (included : Bool)
    (p : ℕ → ℝ × ℝ × ℝ) (B : ℝ) : Prop :=
  ∃ φ : ℕ → ℕ, StrictMono φ ∧
    let m := fun j ↦ (p (φ j)).1
    let a := fun j ↦ (p (φ j)).2.1
    let v := fun j ↦ (p (φ j)).2.2
    ∃ b ∈ M, Tendsto m atTop (𝓝 b) ∧
      ((∃ s > 0, Tendsto a atTop (𝓝 s) ∧ Tendsto v atTop atTop ∧
          B = ∏ i, TDist.normalDensity b s (x i)) ∨
        (included = false ∧ ∃ s > 0, Tendsto a atTop (𝓝 s) ∧ Tendsto v atTop (𝓝 r) ∧
          B = TDist.likelihood x b r s) ∨
        (TDist.exponent x b r = 0 ∧ Tendsto a atTop (𝓝[>] 0) ∧ Tendsto v atTop (𝓝 r) ∧
          B = exp (TDist.collapseLogValue x b r)))

private theorem winningExit {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    {M : Set ℝ} (hM : IsClosed M) {r : ℝ} (hr : 1 ≤ r) {included : Bool}
    (p : ℕ → ℝ × ℝ × ℝ) (hp : ∀ j, p j ∈ chart M r included)
    (he : ∀ b ∈ M, 0 ≤ TDist.exponent x b r) {B : ℝ}
    (hC : ∀ b ∈ M, TDist.exponent x b r = 0 → exp (TDist.collapseLogValue x b r) ≤ B)
    (hB : 0 < B) (hlim : Tendsto (value x ∘ p) atTop (𝓝 B))
    (hesc : Escapes (chart M r included) p) : WinningExit x M r included p B := by
  obtain ⟨φ,hφ,hex⟩ := compactCoordinates hM hp
  dsimp only at hex
  have hL := hlim.comp hφ.tendsto_atTop
  have ha : ∀ᶠ j in atTop, 0 < (p (φ j)).2.1 :=
    .of_forall fun j ↦ (hp (φ j)).2.1
  have hv : ∀ᶠ j in atTop, r ≤ (p (φ j)).2.2 := .of_forall fun j ↦ by
    have h := (hp (φ j)).2.2
    cases included
    · exact (show r < (p (φ j)).2.2 from h).le
    · exact h
  have hv₁ := hv.mono fun _ h ↦ hr.trans h
  have noZero (h : Tendsto (value x ∘ p ∘ φ) atTop (𝓝 0)) : False :=
    hB.ne' (tendsto_nhds_unique hL h)
  rcases hex with hfar | hbig | ⟨b,hb,hm,s,hs,hsLim,hq⟩
  · exact (noZero (Student2Normal.moving_shape_remote_ends x hn ha hv₁ (.inr hfar))).elim
  · exact (noZero (Student2Normal.moving_shape_remote_ends x hn ha hv₁ (.inl hbig))).elim
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have hnon : ∃ i, x i ≠ b := by
    by_contra! h
    have H := he b hb
    rw [TDist.exponent_all_tied x b r h] at H
    linarith
  refine ⟨φ,hφ,b,hb,hm,?_⟩
  rcases hs.eq_or_lt with rfl | hs
  · have ha₀ : Tendsto (fun j ↦ (p (φ j)).2.1) atTop (𝓝[>] 0) :=
      tendsto_nhdsWithin_iff.mpr ⟨hsLim,ha⟩
    rcases hq with hq | ⟨q,hqr,hq⟩
    · exact (noZero (Student2Normal.zero_scale_normal_corner x hm ha₀ hq hnon)).elim
    · have hq₀ : 0 < q := zero_lt_one.trans_le (hr.trans hqr)
      obtain ⟨hvan,hcrit⟩ := Student2MovingCollapse.moving_shape_collapse x b hq₀ hm ha₀ hq
      have hnonpos : TDist.exponent x b q ≤ 0 := by
        by_contra! h
        exact noZero (hvan h)
      have hp' : 0 < (n : ℝ) - TDist.multiplicity x b := by
        by_contra! h
        have H := he b hb
        unfold TDist.exponent at H
        linarith [mul_nonpos_of_nonneg_of_nonpos (zero_le_one.trans hr) h]
      obtain rfl : q = r := by
        by_contra hnq
        have h := mul_pos (sub_pos.mpr (lt_of_le_of_ne hqr (Ne.symm hnq))) hp'
        have H := he b hb
        unfold TDist.exponent at H hnonpos
        nlinarith
      have heq := hnonpos.antisymm (he b hb)
      refine .inr (.inr ⟨heq,ha₀,hq,le_antisymm ?_ (hC b hb heq)⟩)
      by_contra! h
      obtain ⟨A,hA,hAB⟩ := exists_between h
      obtain ⟨_,hlt,hgt⟩ := ((hcrit heq hv A hA).and
        (hL.eventually (Ioi_mem_nhds hAB))).exists
      exact hlt.not_ge hgt.le
  · rcases hq with hq | ⟨q,hqr,hq⟩
    · exact .inl ⟨s,hs,hsLim,hq,tendsto_nhds_unique hL
        (Student2Normal.moving_normal_face x hs hm hsLim hq)⟩
    · have hfit (h : (if included then r ≤ q else r < q)) : False :=
        hesc (b,s,q) ⟨hb,hs,h⟩ φ hφ (hm.prodMk_nhds (hsLim.prodMk_nhds hq))
      cases hi : included
      · obtain rfl : q = r := by
          by_contra hnq
          exact hfit (by simp [hi, lt_of_le_of_ne hqr (Ne.symm hnq)])
        exact .inr (.inl ⟨rfl,s,hs,hsLim,hq,tendsto_nhds_unique hL
          (finiteShapeFace x hs (zero_lt_one.trans_le hr) hm hsLim hq)⟩)
      · exact (hfit (by simpa [hi] using hqr)).elim

/-- Critical scale collapse reaches the boundary height from above the floor. -/
private theorem criticalPath {n : ℕ} (x : Fin n → ℝ) (b : ℝ) {r : ℝ}
    (hr : 0 < r) (he : TDist.exponent x b r = 0) :
    Tendsto (fun t : ℝ ↦ TDist.likelihood x b (r+t) t) (𝓝[>] 0)
      (𝓝 (exp (TDist.collapseLogValue x b r))) := by
  have h0 : Tendsto (id : ℝ → ℝ) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
  have hv : Tendsto (fun t : ℝ ↦ r+t) (𝓝[>] 0) (𝓝 r) := by simpa using h0.const_add r
  have hrate : Tendsto (fun t : ℝ ↦ (r+t-r)*log t) (𝓝[>] 0) (𝓝 0) := by
    simpa only [add_sub_cancel_left, zero_mul, Function.comp_id] using
      continuous_mul_log.continuousAt.tendsto.comp h0
  exact Student2MovingCollapse.critical_vertical_rate x b hr he (a := id) tendsto_id hv hrate

private theorem heldNormalPeak {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) (b : ℝ)
    (hx : ∃ i, x i ≠ b) :
    let s := Normal.sd x b
    0 < s ∧ ∀ a > 0,
      (∏ i, TDist.normalDensity b a (x i)) ≤ (∏ i, TDist.normalDensity b s (x i)) ∧
        ((∏ i, TDist.normalDensity b a (x i)) = (∏ i, TDist.normalDensity b s (x i)) ↔ a = s) := by
  obtain ⟨hs,hm⟩ := (Normal.heldMean hn hx (Normal.sd x b)).mpr rfl
  refine ⟨hs,fun a ha ↦ ?_⟩
  rw [normalProduct x b ha, normalProduct x b hs]
  refine ⟨exp_le_exp.mpr (hm ha),?_⟩
  constructor
  · intro he
    exact (Normal.heldMean hn hx a).mp
      ⟨ha,fun t ht ↦ (hm ht).trans (exp_injective he).symm.le⟩
  · rintro rfl
    rfl

set_option maxHeartbeats 1000000 in
-- The proof joins the compactified classification with the two held-mean faces.
/-- With mean held, a supercritical atom is exactly the unbounded branch.
In the bounded branch the two optimized excluded faces determine
nonattainment by strict loss, with ties retained. Every divergent sequence
and every bounded winning escape has the corresponding parameter limits
on a subsequence. -/
theorem std_mean_failure {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) (b : ℝ) :
    let M : Set ℝ := {b}
    let D := chart M 2 false
    let L := value x
    let E := TDist.exponent x b 2
    let N := ∏ i, TDist.normalDensity b (Normal.sd x b) (x i)
    let T := sSup (TDist.likelihood x b 2 '' Ioi 0)
    let C := exp (TDist.collapseLogValue x b 2)
    let B := max N (if E = 0 then C else T)
    ((¬ BddAbove (L '' D)) ↔ E < 0) ∧
    (E < 0 → ∃ q > 2, Tendsto (TDist.likelihood x b q) (𝓝[>] 0) atTop) ∧
    (0 ≤ E →
      (0 < E → ∃ a > 0, TDist.likelihood x b 2 a = T ∧
        ∀ s > 0, TDist.likelihood x b 2 s ≤ T) ∧
      (E = 0 → (∀ s > 0, TDist.likelihood x b 2 s < C) ∧
        Tendsto (fun t : ℝ ↦ TDist.likelihood x b (2+t) t) (𝓝[>] 0) (𝓝 C)) ∧
      ((¬ ∃ p ∈ D, IsMaxOn L D p) ↔ IsLUB (L '' D) B ∧ ∀ p ∈ D, L p < B) ∧
      (∀ p : ℕ → ℝ × ℝ × ℝ, (∀ j, p j ∈ D) → Escapes D p →
        ∀ A > 0, IsLUB (L '' D) A → Tendsto (L ∘ p) atTop (𝓝 A) →
          WinningExit x M 2 false p A ∧
          (∀ s > 0, (∏ i, TDist.normalDensity b s (x i)) = A → s = Normal.sd x b) ∧
          (∀ s > 0, TDist.likelihood x b 2 s = A → 0 < E))) ∧
    (∀ p : ℕ → ℝ × ℝ × ℝ, (∀ j, p j ∈ D) → Tendsto (L ∘ p) atTop atTop →
      DivergentExit x M 2 p) := by
  dsimp only
  let D₂ := Ioi (0 : ℝ) ×ˢ Ioi (2 : ℝ)
  let L₂ := fun p : ℝ × ℝ ↦ TDist.likelihood x b p.2 p.1
  let D := chart ({b} : Set ℝ) 2 false
  let L := value x
  let E := TDist.exponent x b 2
  let N := ∏ i, TDist.normalDensity b (Normal.sd x b) (x i)
  let T := sSup (TDist.likelihood x b 2 '' Ioi 0)
  let C := exp (TDist.collapseLogValue x b 2)
  let B := max N (if E = 0 then C else T)
  let F : Set ℝ := {y | (∃ a > 0, y = ∏ i, TDist.normalDensity b a (x i)) ∨
    (∃ a > 0, y = TDist.likelihood x b 2 a) ∨ (E = 0 ∧ y = C)}
  have hRange : L '' D = L₂ '' D₂ := by
    ext y
    constructor
    · rintro ⟨⟨m,a,v⟩,⟨hm,ha,hv⟩,rfl⟩
      have he : m = b := mem_singleton_iff.mp hm
      subst m
      exact ⟨(a,v),⟨ha,hv⟩,rfl⟩
    · rintro ⟨⟨a,v⟩,⟨ha,hv⟩,rfl⟩
      exact ⟨(b,a,v),⟨mem_singleton b,ha,hv⟩,rfl⟩
  have hMax {α : Type} (D : Set α) (L : α → ℝ) :
      (∃ p ∈ D, IsMaxOn L D p) ↔ ∃ y ∈ L '' D, y ∈ upperBounds (L '' D) := by
    constructor
    · rintro ⟨p,hp,hm⟩
      refine ⟨L p,⟨p,hp,rfl⟩,?_⟩
      rintro _ ⟨q,hq,rfl⟩
      exact hm hq
    · rintro ⟨_,⟨p,hp,rfl⟩,hm⟩
      exact ⟨p,hp,fun q hq ↦ hm ⟨q,hq,rfl⟩⟩
  have hMaxEq : (∃ p ∈ D, IsMaxOn L D p) ↔ ∃ p ∈ D₂, IsMaxOn L₂ D₂ p := by
    rw [hMax D L,hMax D₂ L₂,hRange]
  have hStrict (A : ℝ) :
      (∀ p ∈ D, L p < A) ↔ (∀ p ∈ D₂, L₂ p < A) := by
    have h {α : Type} (D : Set α) (L : α → ℝ) : (∀ p ∈ D, L p < A) ↔ ∀ y ∈ L '' D, y < A :=
      ⟨by rintro H _ ⟨p,hp,rfl⟩; exact H p hp,fun H p hp ↦ H (L p) ⟨p,hp,rfl⟩⟩
    rw [h D L,h D₂ L₂,hRange]
  have H := Student2Free.std_held_mean_decision x hn b
  dsimp only at H
  change ((¬ BddAbove (L₂ '' D₂)) ↔ E < 0) ∧ _ ∧
    (0 ≤ E → IsLUB F (sSup F) ∧ ((¬ ∃ p ∈ D₂, IsMaxOn L₂ D₂ p) ↔
      IsLUB (L₂ '' D₂) (sSup F) ∧ ∀ p ∈ D₂, L₂ p < sSup F)) at H
  refine ⟨by rw [← hRange] at H; exact H.1,?_,?_,?_⟩
  · intro he
    have hn' : (2 : ℝ)*n < 3 * TDist.multiplicity x b := by
      unfold TDist.exponent at he
      linarith
    exact StudentFaces.std_supercritical_atom x b (by exact_mod_cast hn')
  · intro he
    have hx : ∃ i, x i ≠ b := by
      by_contra! h
      rw [TDist.exponent_all_tied x b 2 h] at he
      have hn' : (0 : ℝ) < n := by exact_mod_cast hn
      linarith
    obtain ⟨hs,hN⟩ := heldNormalPeak x hn b hx
    have hT (hE : 0 < E) : ∃ a > 0, TDist.likelihood x b 2 a = T ∧
        ∀ s > 0, TDist.likelihood x b 2 s ≤ T := by
      obtain ⟨a,ha,hm⟩ := ((TDist.heldLocation_maximum x b (by norm_num : (0:ℝ) < 2)
        hx).1.mpr hE)
      have hle : ∀ s > 0, TDist.likelihood x b 2 s ≤ TDist.likelihood x b 2 a :=
        fun s hs ↦ exp_le_exp.mpr (hm hs)
      have hLUB : IsLUB (TDist.likelihood x b 2 '' Ioi 0) (TDist.likelihood x b 2 a) :=
        ⟨by rintro _ ⟨s,hs,rfl⟩; exact hle s hs, fun _ hu ↦ hu ⟨a,ha,rfl⟩⟩
      have hEq := hLUB.csSup_eq (Nonempty.image _ ⟨a,ha⟩)
      exact ⟨a,ha,hEq.symm,fun s hs ↦ (hle s hs).trans_eq hEq.symm⟩
    have hC (hE : E = 0) : ∀ s > 0, TDist.likelihood x b 2 s < C :=
      (TDist.heldLocation_likelihood_equality x b (by norm_num) hx hE).2.2
    have hB : IsLUB F B := by
      have hNmem : N ∈ F := .inl ⟨_,hs,rfl⟩
      by_cases hE : E = 0
      · have hCmem : C ∈ F := .inr (.inr ⟨hE,rfl⟩)
        change IsLUB F (max N (if E = 0 then C else T))
        rw [ite_eq_left hE]
        constructor
        · rintro _ (⟨a,ha,rfl⟩ | ⟨a,ha,rfl⟩ | ⟨_,rfl⟩)
          · exact ((hN a ha).1).trans (le_max_left _ _)
          · exact (hC hE a ha).le.trans (le_max_right _ _)
          · exact le_max_right _ _
        · intro _ hu
          exact max_le (hu hNmem) (hu hCmem)
      · obtain ⟨a,ha,haT,hT⟩ := hT (lt_of_le_of_ne he (Ne.symm hE))
        change IsLUB F (max N (if E = 0 then C else T))
        rw [ite_eq_right hE]
        constructor
        · rintro _ (⟨s,hs,rfl⟩ | ⟨s,hs,rfl⟩ | ⟨heq,_⟩)
          · exact ((hN s hs).1).trans (le_max_left _ _)
          · exact (hT s hs).trans (le_max_right _ _)
          · exact (hE heq).elim
        · intro _ hu
          exact max_le (hu hNmem) (hu (.inr (.inl ⟨a,ha,haT.symm⟩)))
    have hB' : sSup F = B := (H.2.2 he).1.unique hB
    refine ⟨hT,fun h ↦ ⟨hC h,criticalPath x b (by norm_num) h⟩,?_,?_⟩
    · rw [hMaxEq,hRange,hStrict]
      simpa only [hB'] using (H.2.2 he).2
    · intro p hp hesc A hA hSup hLim
      have hAbove : ∀ y ∈ F, y ≤ A := by
        rintro _ (⟨s,hs,rfl⟩ | ⟨s,hs,rfl⟩ | ⟨heq,rfl⟩)
        · apply le_of_tendsto (Student2Normal.moving_normal_face x hs
              (m := fun _ : ℝ ↦ b) (a := fun _ ↦ s) (v := id)
              tendsto_const_nhds tendsto_const_nhds tendsto_id)
          filter_upwards [eventually_gt_atTop (2 : ℝ)] with q hq
          exact hSup.1 ⟨(b,s,q),⟨mem_singleton b,hs,hq⟩,rfl⟩
        · have ht : Tendsto (id : ℝ → ℝ) (𝓝[>] 2) (𝓝 2) := nhdsWithin_le_nhds
          apply le_of_tendsto (finiteShapeFace x hs (by norm_num) (v := id)
            tendsto_const_nhds tendsto_const_nhds ht)
          filter_upwards [self_mem_nhdsWithin (s := Ioi (2 : ℝ))] with q hq
          exact hSup.1 ⟨(b,s,q),⟨mem_singleton b,hs,hq⟩,rfl⟩
        · apply le_of_tendsto (criticalPath x b (by norm_num : (0:ℝ) < 2) heq)
          filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with t ht
          exact hSup.1 ⟨(b,t,2+t),⟨mem_singleton b,ht,lt_add_of_pos_right _ ht⟩,rfl⟩
      refine ⟨winningExit x hn isClosed_singleton (by norm_num) p hp
        (fun m hm ↦ (mem_singleton_iff.mp hm).symm ▸ he)
        (fun m hm hmE ↦ ?_) hA hLim hesc,?_,?_⟩
      · obtain rfl := mem_singleton_iff.mp hm
        exact hAbove _ (.inr (.inr ⟨hmE,rfl⟩))
      · intro s hs' heq
        exact (hN s hs').2.mp ((hN s hs').1.antisymm (heq ▸ hAbove N (.inl ⟨_,hs,rfl⟩)))
      · intro s hs' heq
        by_contra! h
        have heq' : E = 0 := le_antisymm h he
        exact (hC heq' s hs').not_ge (heq ▸ hAbove C (.inr (.inr ⟨heq',rfl⟩)))
  · intro p hp hl
    exact divergentExit x hn isClosed_singleton (by norm_num) p hp hl

/-- The ordinary normal likelihood at the sample mean and residual RMS. -/
noncomputable def normalPeak {n : ℕ} (x : Fin n → ℝ) : ℝ :=
  ∏ i, TDist.normalDensity (Normal.mean x) (Normal.sd x (Normal.mean x)) (x i)

/-- The sum of the fourth powers of the fitted normal residuals. -/
noncomputable def fourth {n : ℕ} (x : Fin n → ℝ) : ℝ :=
  ∑ i, ((x i - Normal.mean x) / Normal.sd x (Normal.mean x))^4

private theorem jointNormalPeak {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    (hx : ∃ i j, x i ≠ x j) :
    let m := Normal.mean x
    let a := Normal.sd x m
    0 < a ∧ ∀ b s, 0 < s →
      (∏ i, TDist.normalDensity b s (x i)) ≤ normalPeak x ∧
      ((∏ i, TDist.normalDensity b s (x i)) = normalPeak x ↔ (b,s) = (m,a)) := by
  dsimp only
  let m := Normal.mean x
  let a := Normal.sd x m
  obtain ⟨hp,hm⟩ := (Normal.jointMLE hn hx (m,a)).mpr rfl
  have ha : 0 < a := hp.2
  refine ⟨ha,fun b s hs ↦ ?_⟩
  change (∏ i, TDist.normalDensity b s (x i)) ≤ (∏ i, TDist.normalDensity m a (x i)) ∧ _
  unfold normalPeak
  rw [normalProduct x b hs, normalProduct x m ha]
  have hbs : (b,s) ∈ Normal.domain := ⟨mem_univ _,hs⟩
  refine ⟨exp_le_exp.mpr (hm hbs),?_⟩
  constructor
  · intro he
    exact (Normal.jointMLE hn hx (b,s)).mp
      ⟨hbs,fun z hz ↦ (hm hz).trans (exp_injective he).symm.le⟩
  · intro he
    have hm' : b = m := congrArg Prod.fst he
    have ha' : s = a := congrArg Prod.snd he
    rw [hm',ha']

private theorem massNonconstant {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    (r : ℝ) (h : ∀ b, 0 ≤ TDist.exponent x b r) : ∃ i j, x i ≠ x j := by
  by_contra! hx
  let i : Fin n := ⟨0,hn⟩
  have he := h (x i)
  rw [TDist.exponent_all_tied x (x i) r (fun j ↦ hx j i)] at he
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  linarith

private theorem exponent_one {n : ℕ} (x : Fin n → ℝ) (b : ℝ) :
    0 ≤ TDist.exponent x b 1 ↔ 2*TDist.multiplicity x b ≤ n := by
  have h : 2*TDist.multiplicity x b ≤ n ↔
    2*(TDist.multiplicity x b : ℝ) ≤ (n : ℝ) := by exact_mod_cast Iff.rfl
  rw [h]
  unfold TDist.exponent
  constructor <;> intro h <;> linarith

private theorem exponent_one_pos {n : ℕ} (x : Fin n → ℝ) (b : ℝ) :
    0 < TDist.exponent x b 1 ↔ 2*TDist.multiplicity x b < n := by
  have h : 2*TDist.multiplicity x b < n ↔
    2*(TDist.multiplicity x b : ℝ) < (n : ℝ) := by exact_mod_cast Iff.rfl
  rw [h]
  unfold TDist.exponent
  constructor <;> intro h <;> linarith

private theorem inwardWitness {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    (hx : ∃ i j, x i ≠ x j) (hk : 3 * (n : ℝ) < fourth x) (r : ℝ) :
    ∃ q > max r 1, normalPeak x <
      TDist.likelihood x (Normal.mean x) q (Normal.sd x (Normal.mean x)) := by
  let m := Normal.mean x
  let s := Normal.sd x m
  have hs : 0 < s := (jointNormalPeak x hn hx).1
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  have hsq : s^2 = Normal.residual x m / n :=
    sq_sqrt (div_nonneg (Finset.sum_nonneg fun i _ ↦ sq_nonneg (x i-m)) hn'.le)
  have hSum : (∑ i, ((x i-m)/s)^2) = (n : ℝ) := by
    simp only [div_pow, ← Finset.sum_div,hsq]
    change Normal.residual x m / (Normal.residual x m / n) = n
    have hR : Normal.residual x m ≠ 0 := by
      intro h
      rw [h,zero_div] at hsq
      exact (sq_pos_of_pos hs).ne' hsq
    field_simp
  have hc : 0 < ∑ i, (((x i-m)/s)^4-2*((x i-m)/s)^2-1) := by
    rw [Finset.sum_sub_distrib,Finset.sum_sub_distrib,← Finset.mul_sum,hSum]
    simp only [Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,mul_one]
    change 0 < fourth x - 2*n - n
    linarith
  obtain ⟨q,hq,h⟩ := Student2Inward.ordinary_gaussian_inward_witness x m hs hc r
  refine ⟨q,hq,?_⟩
  unfold normalPeak TDist.likelihood
  simp_rw [TDist.normalDensity,log_exp] at h
  simp_rw [TDist.normalDensity,← exp_sum]
  exact exp_lt_exp.mpr h

private theorem lstWitness {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    (hmass : ∀ b, 2 * TDist.multiplicity x b ≤ n)
    {p : ℝ × ℝ × ℝ} (hp : p ∈ chart univ 1 true)
    (hN : normalPeak x ≤ value x p)
    (hC : ∀ b, TDist.exponent x b 1 = 0 → exp (TDist.collapseLogValue x b 1) ≤ value x p) :
    ∃ p ∈ chart univ 1 true, IsMaxOn (value x) (chart univ 1 true) p := by
  have hx := massNonconstant x hn 1 (fun b ↦ (exponent_one x b).mpr (hmass b))
  have hNormal := (jointNormalPeak x hn hx).2
  have H := (Student2Free.lst_all_free_decision x hn).2.2 hmass
  by_contra h
  have H' := H.2.mp (by
    intro hm
    apply h
    obtain ⟨p,hp,hm⟩ := hm
    exact ⟨p,⟨mem_univ _,hp.1,hp.2⟩,fun z hz ↦ hm ⟨hz.2.1,hz.2.2⟩⟩)
  apply (H'.2 p ⟨hp.2.1,hp.2.2⟩).not_ge
  apply H.1.2
  rintro _ (⟨b,s,hs,rfl⟩ | ⟨b,hb,rfl⟩)
  · exact ((hNormal b s hs).1).trans hN
  · exact hC b hb

private noncomputable def lstExample : Fin 12 → ℝ :=
  ![-101/100,-99/100,-4/100,-3/100,-2/100,-1/100,
     1/100,2/100,3/100,4/100,99/100,101/100]

set_option maxHeartbeats 1000000 in
-- The rational witness expands a finite sample and its kernel product.
private theorem lstExampleFits :
    fourth lstExample < 3*(12 : ℝ) ∧
    ∃ p ∈ chart univ 1 true, IsMaxOn (value lstExample) (chart univ 1 true) p := by
  let x := lstExample
  let V : ℝ := 20032/60000
  have hm : Normal.mean x = 0 := by
    norm_num [x,lstExample,Normal.mean,Fin.sum_univ_succ]
  have hV : Normal.residual x 0 / (12 : ℝ) = V := by
    norm_num [x,lstExample,V,Normal.residual,Fin.sum_univ_succ]
  have hV₀ : 0 < V := by norm_num [V]
  have ha : Normal.sd x 0 = sqrt V := by
    unfold Normal.sd
    norm_num only [Nat.cast_ofNat]
    rw [hV]
    norm_num [V]
  have hs : 0 < sqrt V := sqrt_pos.mpr hV₀
  have hsq := sq_sqrt hV₀.le
  have h4 : (sqrt V)^4 = V^2 := by calc
    _ = ((sqrt V)^2)^2 := by ring
    _ = _ := by rw [hsq]
  refine ⟨?_,?_⟩
  · unfold fourth
    rw [hm,ha]
    simp only [sub_zero,div_pow,← Finset.sum_div,h4]
    norm_num [x,lstExample,V,Fin.sum_univ_succ]
  have hcount (b : ℝ) : TDist.multiplicity x b ≤ 1 := by
    unfold TDist.multiplicity
    apply Finset.card_le_one_iff.mpr
    intro i j hi hj
    have hi' : x i = b := (Finset.mem_filter.mp hi).2
    have hj' : x j = b := (Finset.mem_filter.mp hj).2
    have h := hi'.trans hj'.symm
    have hinj : Function.Injective x := by
      apply StrictMono.injective
      apply Fin.strictMono_iff_lt_succ.mpr
      intro i
      fin_cases i <;> norm_num [x,lstExample,Fin.castSucc,Fin.castAdd,Fin.castLE,Fin.succ]
    exact hinj h
  have hmass (b : ℝ) : 2*TDist.multiplicity x b < 12 := by have := hcount b; omega
  apply lstWitness x (by decide) (fun b ↦ (hmass b).le)
    (p := (0,1/3,3)) (by norm_num [chart])
  · have hN : Normal.logLik x 0 (sqrt V) = -6*log (2*π*V)-6 := by
      rw [Normal.logLik_formula x 0 hs,hsq,log_sqrt hV₀.le,log_mul (by positivity) hV₀.ne']
      have hR : Normal.residual x 0 = 12*V :=
        ((div_eq_iff (by norm_num : (12:ℝ) ≠ 0)).mp hV).trans (mul_comm _ _)
      rw [hR]
      field_simp
      ring
    have hA : TDist.logNormalizer 3 = log 2 - log π - log 3 / 2 := by
      have hΓ : Gamma (3/2) = (1/2)*sqrt π := by
        rw [show (3:ℝ)/2 = 1/2+1 by norm_num, Gamma_add_one (by norm_num : (1:ℝ)/2 ≠ 0),
          Gamma_one_half_eq]
      unfold TDist.logNormalizer
      norm_num only [show ((3:ℝ)+1)/2 = 2 by norm_num,Gamma_two,log_one,zero_sub,hΓ]
      rw [log_mul (by norm_num : (1:ℝ)/2 ≠ 0) (by positivity),log_sqrt pi_pos.le,
        log_div one_ne_zero two_ne_zero,log_mul (by norm_num : (3:ℝ) ≠ 0) pi_pos.ne',log_one]
      ring
    let P := ∏ i, (1+3*(x i)^2)
    have hP₀ : 0 < P := Finset.prod_pos fun _ _ ↦ by positivity
    have hlogP : log P = ∑ i, log (1+3*(x i)^2) :=
      Real.log_prod fun _ _ ↦ by positivity
    have hW : TDist.logLik x 0 3 (1/3) =
        12*(log 2-log π+log 3/2)-2*log P := by
      have hKernel (y : ℝ) : y^2/(3*(1/3:ℝ)^2) = 3*y^2 := by ring
      unfold TDist.logLik
      simp only [sub_zero,hA,hKernel,Finset.sum_sub_distrib,← Finset.mul_sum,Finset.sum_const,
        Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
      rw [log_div one_ne_zero (by norm_num : (3:ℝ) ≠ 0),log_one,hlogP]
      norm_num
      ring
    change normalPeak x ≤ Real.exp (TDist.logLik x 0 3 (1/3))
    rw [normalPeak,hm,ha,normalProduct x 0 hs,hN,hW]
    apply exp_le_exp.mpr
    have he : log (((24*V/π)*exp 1)^6) = 6*(log (24*V/π)+1) := by
      rw [log_pow,log_mul (by positivity) (exp_ne_zero _),log_exp]
      norm_num
    have hRat : P^2 < ((24*V/3.1416)*2.71828)^6 := by
      norm_num [P,x,lstExample,V,Fin.prod_univ_succ]
    have hRat' : ((24*V/3.1416)*2.71828)^6 ≤ ((24*V/π)*exp 1)^6 := by
      apply pow_le_pow_left₀ (by positivity)
      exact mul_le_mul
        (div_le_div_of_nonneg_left (by positivity) pi_pos pi_lt_d4.le)
        ((by norm_num : (2.71828:ℝ) ≤ 2.7182818283).trans exp_one_gt_d9.le)
        (by norm_num) (by positivity)
    have H := log_lt_log (sq_pos_of_pos hP₀) (hRat.trans_le hRat')
    rw [log_pow,he,log_div (by positivity) pi_pos.ne',
      log_mul (by norm_num : (24:ℝ) ≠ 0) hV₀.ne'] at H
    rw [log_mul (by positivity) hV₀.ne',log_mul two_ne_zero pi_pos.ne']
    have h24 : log (24:ℝ) = 3*log 2+log 3 := by
      rw [show (24:ℝ) = 2^3*3 by norm_num,log_mul (by positivity) (by norm_num : (3:ℝ) ≠ 0),
        log_pow]
      norm_num
    rw [h24] at H
    norm_num only [Nat.cast_ofNat] at H
    linarith
  · intro b hb
    exact (((exponent_one_pos x b).mpr (hmass b)).ne' hb).elim

set_option maxHeartbeats 1000000 in
-- The theorem combines the exact criterion with the fitted-moment witness.
/-- All-free ordinary Student attainment, including the Cauchy floor, the
strict and critical kurtosis screens, and the twelve-point rational witness. -/
theorem lst_all_free_criterion {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) :
    let D := chart univ 1 true
    let L := value x
    let P := ∃ p ∈ D, IsMaxOn L D p
    let C := fun b ↦ exp (TDist.collapseLogValue x b 1)
    (P ↔ (∀ b, 2*TDist.multiplicity x b ≤ n) ∧ ∃ p ∈ D,
      ((1 < p.2.2 ∧
          fderiv ℝ (fun z : ℝ × ℝ × ℝ ↦ TDist.logLik x z.1 z.2.2 z.2.1) p = 0) ∨
        (p.2.2 = 1 ∧ ∀ b s, 0 < s → TDist.likelihood x b 1 s ≤ L p)) ∧
      normalPeak x ≤ L p ∧ (∀ b, TDist.exponent x b 1 = 0 → C b ≤ L p)) ∧
    ((∀ b, 2*TDist.multiplicity x b < n) → 3*(n : ℝ) < fourth x → P) ∧
    ((∀ b, 2*TDist.multiplicity x b ≤ n) →
      (∀ b, TDist.exponent x b 1 = 0 → C b ≤ normalPeak x) →
      3*(n : ℝ) < fourth x → P) ∧
    (let y : Fin 12 → ℝ :=
      ![-101/100,-99/100,-4/100,-3/100,-2/100,-1/100,
         1/100,2/100,3/100,4/100,99/100,101/100]
     fourth y < 3*(12 : ℝ) ∧
       ∃ p ∈ chart univ 1 true, IsMaxOn (value y) (chart univ 1 true) p) := by
  dsimp only
  refine ⟨⟨?_,?_⟩,?_,?_,lstExampleFits⟩
  · rintro ⟨p,hp,hpMax⟩
    have H := Student2Free.lst_all_free_decision x hn
    have hMax : IsMaxOn (value x) {p : ℝ × ℝ × ℝ | 0 < p.2.1 ∧ 1 ≤ p.2.2} p :=
      fun z hz ↦ hpMax ⟨mem_univ _,hz.1,hz.2⟩
    obtain ⟨hmass,z,hz,hstat,hF⟩ := H.2.1.mp ⟨p,⟨hp.2.1,hp.2.2⟩,hMax⟩
    have hF' := (H.2.2 hmass).1.1
    have hx := massNonconstant x hn 1 (fun b ↦ (exponent_one x b).mpr (hmass b))
    have hs := (jointNormalPeak x hn hx).1
    refine ⟨hmass,z,⟨mem_univ _,hz.1,hz.2⟩,hstat,?_,?_⟩
    · exact (hF' (.inl ⟨_,_,hs,rfl⟩)).trans hF
    · intro b hb
      exact (hF' (.inr ⟨b,hb,rfl⟩)).trans hF
  · rintro ⟨hmass,p,hp,_,hN,hC⟩
    exact lstWitness x hn hmass hp hN hC
  · intro hmass hk
    have hx := massNonconstant x hn 1 (fun b ↦ (exponent_one_pos x b).mpr (hmass b) |>.le)
    obtain ⟨q,hq,hN⟩ := inwardWitness x hn hx hk 1
    exact lstWitness x hn (fun b ↦ (hmass b).le)
      (p := (Normal.mean x,Normal.sd x (Normal.mean x),q))
      ⟨mem_univ _,(jointNormalPeak x hn hx).1,(le_max_right _ _).trans hq.le⟩ hN.le
      (fun b hb ↦ (((exponent_one_pos x b).mpr (hmass b)).ne' hb).elim)
  · intro hmass hC hk
    have hx := massNonconstant x hn 1 (fun b ↦ (exponent_one x b).mpr (hmass b))
    obtain ⟨q,hq,hN⟩ := inwardWitness x hn hx hk 1
    exact lstWitness x hn hmass (p := (Normal.mean x,Normal.sd x (Normal.mean x),q))
      ⟨mem_univ _,(jointNormalPeak x hn hx).1,(le_max_right _ _).trans hq.le⟩ hN.le
      (fun b hb ↦ (hC b hb).trans hN.le)

private theorem exponent_two {n : ℕ} (x : Fin n → ℝ) (b : ℝ) :
    0 ≤ TDist.exponent x b 2 ↔ 3*TDist.multiplicity x b ≤ 2*n := by
  have h : 3*TDist.multiplicity x b ≤ 2*n ↔
    3*(TDist.multiplicity x b : ℝ) ≤ 2*(n : ℝ) := by exact_mod_cast Iff.rfl
  rw [h]
  unfold TDist.exponent
  constructor <;> intro h <;> linarith

private theorem reachesNormal {n : ℕ} (x : Fin n → ℝ) {M : Set ℝ} {r : ℝ}
    {included : Bool} {A b s : ℝ} (hb : b ∈ M) (hs : 0 < s)
    (hub : A ∈ upperBounds (value x '' chart M r included)) :
    (∏ i, TDist.normalDensity b s (x i)) ≤ A := by
  apply le_of_tendsto (Student2Normal.moving_normal_face x hs
    (m := fun _ : ℝ ↦ b) (a := fun _ ↦ s) (v := id)
    tendsto_const_nhds tendsto_const_nhds tendsto_id)
  filter_upwards [eventually_gt_atTop r] with q hq
  exact hub ⟨(b,s,q),⟨hb,hs,by cases included <;> simp_all [hq.le]⟩,rfl⟩

private theorem reachesCollapse {n : ℕ} (x : Fin n → ℝ) {M : Set ℝ} {r : ℝ}
    {included : Bool} {A b : ℝ} (hr : 0 < r) (hb : b ∈ M)
    (he : TDist.exponent x b r = 0)
    (hub : A ∈ upperBounds (value x '' chart M r included)) :
    exp (TDist.collapseLogValue x b r) ≤ A := by
  apply le_of_tendsto (criticalPath x b hr he)
  filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with t ht
  have hq := lt_add_of_pos_right r ht
  exact hub ⟨(b,t,r+t),⟨hb,ht,by cases included <;> simp_all [hq.le]⟩,rfl⟩

private theorem reachesTwo {n : ℕ} (x : Fin n → ℝ) {M : Set ℝ} {A b s : ℝ}
    (hb : b ∈ M) (hs : 0 < s)
    (hub : A ∈ upperBounds (value x '' chart M 2 false)) :
    TDist.likelihood x b 2 s ≤ A := by
  have ht : Tendsto (id : ℝ → ℝ) (𝓝[>] 2) (𝓝 2) := nhdsWithin_le_nhds
  apply le_of_tendsto (finiteShapeFace x hs (by norm_num) (v := id)
    tendsto_const_nhds tendsto_const_nhds ht)
  filter_upwards [self_mem_nhdsWithin (s := Ioi (2 : ℝ))] with q hq
  exact hub ⟨(b,s,q),⟨hb,hs,hq⟩,rfl⟩

/-- The standard Student lower face includes critical atom heights. -/
def twoFace {n : ℕ} (x : Fin n → ℝ) : Set ℝ :=
  {y | (∃ b s, 0 < s ∧ y = TDist.likelihood x b 2 s) ∨
    ∃ b, TDist.exponent x b 2 = 0 ∧ y = exp (TDist.collapseLogValue x b 2)}

private theorem stdFaceLUB {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    (hmass : ∀ b, 0 ≤ TDist.exponent x b 2) :
    let F : Set ℝ := {y |
      (∃ b s, 0 < s ∧ y = ∏ i, TDist.normalDensity b s (x i)) ∨ y ∈ twoFace x}
    IsLUB F (max (normalPeak x) (sSup (twoFace x))) ∧
      IsLUB (twoFace x) (sSup (twoFace x)) := by
  dsimp only
  let F : Set ℝ := {y |
      (∃ b s, 0 < s ∧ y = ∏ i, TDist.normalDensity b s (x i)) ∨ y ∈ twoFace x}
  have H : IsLUB F (sSup F) := ((Student2Free.std_all_free_failure x hn).2 hmass).1
  have hs : (twoFace x).Nonempty := ⟨_,.inl ⟨0,1,zero_lt_one,rfl⟩⟩
  have hL : IsLUB (twoFace x) (sSup (twoFace x)) := isLUB_csSup hs
    ⟨_,fun y hy ↦ H.1 (show y ∈ F from .inr hy)⟩
  have hx := massNonconstant x hn 2 hmass
  obtain ⟨ha,hN⟩ := jointNormalPeak x hn hx
  exact ⟨⟨by
    rintro _ (⟨b,s,hs,rfl⟩ | hy)
    · exact ((hN b s hs).1).trans (le_max_left _ _)
    · exact (hL.1 hy).trans (le_max_right _ _), fun A hA ↦
    max_le (hA (show normalPeak x ∈ F from .inl ⟨_,_,ha,rfl⟩))
      (hL.2 (fun _ hy ↦ hA (show _ ∈ F from .inr hy)))⟩,hL⟩

-- The centered normal screen reduces to an equal-weight binary width profile.
private noncomputable def entropyGap (u : ℝ) : ℝ :=
  (1-u)*log (1-u) - (1+u)*log (1+u) + 2*u

private theorem entropyGap_continuous : Continuous entropyGap := by
  have h₁ : Continuous (fun u : ℝ ↦ (1-u)*log (1-u)) :=
    continuous_mul_log.comp (continuous_const.sub continuous_id)
  have h₂ : Continuous (fun u : ℝ ↦ (1+u)*log (1+u)) :=
    continuous_mul_log.comp (continuous_const.add continuous_id)
  exact (h₁.sub h₂).add (continuous_const.mul continuous_id)

private theorem entropyGap_deriv {u : ℝ} (hu : u ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt entropyGap (-log (1-u^2)) u := by
  have h₁ := (hasDerivAt_mul_log (sub_ne_zero.mpr hu.2.ne')).comp u
    ((hasDerivAt_id u).const_sub (1 : ℝ))
  have hp : 0 < 1+u := by linarith [hu.1]
  have h₂ := (hasDerivAt_mul_log hp.ne').comp u
    ((hasDerivAt_id u).const_add (1 : ℝ))
  have hh := (h₁.sub h₂).add ((hasDerivAt_id u).const_mul 2)
  convert hh using 1
  · rfl
  rw [show 1-u^2 = (1-u)*(1+u) by ring,log_mul (sub_ne_zero.mpr hu.2.ne') hp.ne']
  ring

private theorem entropyGap_bound {u : ℝ} (hu : 0 < u) (hu' : u < 1) :
    entropyGap u ≤ (2/3)*u^3 := by
  let F := fun t ↦ u^3*entropyGap t-entropyGap (u*t)
  have hD {t : ℝ} (ht : t ∈ Ioo (0 : ℝ) 1) :
      HasDerivAt F (u^3*(-log (1-t^2)) - (-log (1-(u*t)^2))*u) t := by
    have hut : u*t ∈ Ioo (0:ℝ) 1 := ⟨mul_pos hu ht.1,
      (mul_lt_mul_of_pos_right hu' ht.1).trans_le (by simpa using ht.2.le)⟩
    have ht' : HasDerivAt (fun t ↦ u*t) u t := by
      have H := (hasDerivAt_id t).const_mul u
      rw [mul_one] at H
      exact H
    exact ((entropyGap_deriv ht).const_mul _).sub ((entropyGap_deriv hut).comp t ht')
  have hF : MonotoneOn F (Icc (0:ℝ) 1) := by
    apply monotoneOn_of_deriv_nonneg (convex_Icc _ _)
    · exact ((entropyGap_continuous.const_mul _).sub
        (entropyGap_continuous.comp (continuous_const.mul continuous_id))).continuousOn
    · intro t ht
      rw [interior_Icc] at ht
      exact (hD ht).differentiableAt.differentiableWithinAt
    · intro t ht
      rw [interior_Icc] at ht
      have ht₂ : 0 < 1-t^2 := by nlinarith [mul_pos ht.1 (sub_pos.mpr ht.2)]
      have hu₂ : 0 ≤ 1-u^2 := by nlinarith [mul_pos hu (sub_pos.mpr hu')]
      have hj := strictConcaveOn_log_Ioi.concaveOn.2 (show 1 ∈ Ioi (0:ℝ) from one_pos)
        (show 1-t^2 ∈ Ioi (0:ℝ) from ht₂) hu₂ (sq_nonneg u)
        (show 1-u^2+u^2=1 by ring)
      have hj' : u^2 * log (1-t^2) ≤ log (1-(u*t)^2) := by
        simp only [smul_eq_mul,log_one,mul_zero,zero_add] at hj
        convert hj using 2
        ring
      rw [(hD ht).deriv]
      nlinarith only [mul_nonneg hu.le (sub_nonneg.mpr hj')]
  have h := hF (show (0:ℝ) ∈ Icc 0 1 from ⟨le_rfl,zero_le_one⟩)
    (show (1:ℝ) ∈ Icc 0 1 from ⟨zero_le_one,le_rfl⟩) zero_le_one
  have hG : entropyGap u ≤ u^3*entropyGap 1 := by
    simpa only [F,mul_zero,mul_one,show entropyGap 0 = 0 by simp [entropyGap],
      sub_zero,sub_nonneg] using h
  have hG₁ : entropyGap 1 ≤ 2/3 := by
    unfold entropyGap
    norm_num
    linarith [log_two_gt_d9]
  exact hG.trans ((mul_le_mul_of_nonneg_left hG₁ (by positivity)).trans_eq (mul_comm _ _))

private theorem binaryWidth {q s V : ℝ} (hq : 1 < q) (hs : 0 < s) (hV : 0 < V) :
    TDist.logNormalizer q - log s - (q+1)/4*log (1+2*V/(q*s^2))
    ≤ -log (2*π*V)/2 - 1/2 - 1/(24*q) := by
  let w := q*s^2
  let d := 2*V
  let p := w/(w+d)
  let u := 1/q
  let p₀ := (q-1)/(q+1)
  have hq₀ : 0 < q := zero_lt_one.trans hq
  have hw : 0 < w := by dsimp [w]; positivity
  have hd : 0 < d := by dsimp [d]; positivity
  have hp : 0 < p := by dsimp [p]; positivity
  have hp' : 0 < 1-p :=
    sub_pos.mpr ((div_lt_one (add_pos hw hd)).mpr (lt_add_of_pos_right w hd))
  have hp₀ : 0 < p₀ := div_pos (sub_pos.mpr hq) (by positivity)
  have h1p₀ : 1-p₀ = 2/(q+1) := by dsimp [p₀]; field_simp; ring
  have hp₀' : 0 < 1-p₀ := by rw [h1p₀]; positivity
  have hOpt : (q-1)/4*log p + (1/2)*log (1-p) ≤
      (q-1)/4*log p₀ + (1/2)*log (1-p₀) := by
    have h₁ := log_le_sub_one_of_pos (div_pos hp hp₀)
    have h₂ := log_le_sub_one_of_pos (div_pos hp' hp₀')
    rw [log_div hp.ne' hp₀.ne'] at h₁
    rw [log_div hp'.ne' hp₀'.ne'] at h₂
    have hR₁ : (q-1)/4*(p/p₀-1) = (q+1)*p/4-(q-1)/4 := by
      dsimp [p₀]; field_simp
    have hR₂ : (1/2)*( (1-p)/(1-p₀)-1) = (q+1)*(1-p)/4-1/2 := by
      rw [h1p₀]; field_simp; ring
    have H₁ := mul_le_mul_of_nonneg_left h₁ (show 0 ≤ (q-1)/4 by linarith)
    have H₂ := mul_le_mul_of_nonneg_left h₂ (by norm_num : (0:ℝ) ≤ 1/2)
    rw [hR₁] at H₁
    rw [hR₂] at H₂
    linarith only [H₁,H₂]
  have hRepr : -log s-(q+1)/4*log (1+d/w) =
      (log q-log d)/2+(q-1)/4*log p+(1/2)*log (1-p) := by
    have hEq : 1-p = d/(w+d) := by dsimp [p]; field_simp; ring
    have hEq' : 1+d/w = (w+d)/w := by field_simp
    have hW : log w = log q+2*log s := by
      dsimp [w]
      rw [log_mul hq₀.ne' (by positivity),log_pow]
      norm_num
    rw [hEq,hEq',log_div (by positivity) hw.ne', log_div hd.ne' (by positivity)]
    rw [show log p = log w-log (w+d) from log_div hw.ne' (by positivity),hW]
    ring
  have hu : 0 < u := div_pos one_pos hq₀
  have hu' : u < 1 := (div_lt_one hq₀).mpr hq
  have hG := entropyGap_bound hu hu'
  have hG' : entropyGap u/(4*u) ≤ u^2/6 := by
    apply (div_le_iff₀ (by positivity : 0 < 4*u)).2
    convert hG using 1
    ring
  have hOptValue : (log q-log d)/2+(q-1)/4*log p₀+(1/2)*log (1-p₀) =
      -log V/2 - 1/2 + entropyGap u/(4*u) := by
    have hpA : p₀ = (1-u)/(1+u) := by dsimp [p₀,u]; field_simp
    have hpB : 1-p₀ = 2*u/(1+u) := by rw [h1p₀]; dsimp [u]; field_simp
    have hpC : log u = -log q := by dsimp [u]; rw [log_div one_ne_zero hq₀.ne',log_one,zero_sub]
    rw [hpB,hpA,log_div (sub_ne_zero.mpr hu'.ne') (by positivity),
      log_div (by positivity) (by positivity),log_mul two_ne_zero hu.ne',hpC]
    unfold d entropyGap
    rw [log_mul two_ne_zero hV.ne']
    field_simp
    ring_nf
    rw [show u*q = 1 by dsimp [u]; field_simp]
    ring
  have hn := Student2Inward.normalizer_le_gaussian_cubic hq₀
  have hi : TDist.logNormalizer q ≤ -log (2*π)/2-u/4+u^3/24 := by
    convert hn using 1
    dsimp [u]
    ring
  have hcalc : -log s-(q+1)/4*log (1+d/w) ≤ -log V/2-1/2+u^2/6 := by
    rw [hRepr,add_assoc]
    calc
      _ ≤ (log q-log d)/2+((q-1)/4*log p₀+(1/2)*log (1-p₀)) := add_le_add_right hOpt _
      _ = -log V/2-1/2+entropyGap u/(4*u) := by rw [← add_assoc,hOptValue]
      _ ≤ _ := add_le_add_right hG' _
  rw [log_mul (by positivity) hV.ne']
  change TDist.logNormalizer q - log s - (q+1)/4*log (1+d/w) ≤
    -(log (2*π)+log V)/2-1/2-1/(24*q)
  have hU₂ : u^2 ≤ u := by nlinarith [mul_nonneg hu.le (sub_nonneg.mpr hu'.le)]
  have hU₃ : u^3 ≤ u := hU₂.trans' (by nlinarith [mul_nonneg (sq_nonneg u) (sub_nonneg.mpr hu'.le)])
  have hf : 1/(24*q) = u/24 := by dsimp [u]; ring
  rw [hf]
  linarith only [hi,hcalc,hU₂,hU₃]


/-- Reflection symmetry and the largest squared residual bound in the
normal escape screen. The variance is the mean squared residual. -/
def NormalScreen {n : ℕ} (x : Fin n → ℝ) : Prop :=
  (∃ i j, x i ≠ x j) ∧
  ∃ (b : ℝ) (e : Equiv.Perm (Fin n)),
    (∀ i, x (e i) - b = -(x i - b)) ∧
    ∀ i, (x i - b)^2 ≤ 2*(Normal.residual x b / n)

private theorem reflectedMean {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    {b : ℝ} {e : Equiv.Perm (Fin n)} (he : ∀ i, x (e i) - b = -(x i - b)) :
    Normal.mean x = b := by
  have h := Equiv.sum_comp e (fun i ↦ x i-b)
  simp only [he,Finset.sum_neg_distrib] at h
  rw [Finset.sum_sub_distrib] at h
  simp only [Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul] at h
  unfold Normal.mean
  apply (div_eq_iff (by exact_mod_cast hn.ne' : (n:ℝ) ≠ 0)).2
  linarith

private theorem reflectedNoncenterMass {n : ℕ} (x : Fin n → ℝ) {b m : ℝ}
    {e : Equiv.Perm (Fin n)} (he : ∀ i, x (e i) - b = -(x i - b)) (hm : m ≠ b) :
    2*TDist.multiplicity x m ≤ n := by
  classical
  let S := Finset.univ.filter (fun i ↦ x i = m)
  let T := Finset.univ.filter (fun i ↦ x i = 2*b-m)
  have hcard : S.card = T.card := by
    apply Finset.card_bijective e e.bijective
    intro i
    simp only [S,T,Finset.mem_filter,Finset.mem_univ,true_and]
    constructor <;> intro h <;> linarith [he i]
  have hd : Disjoint S T := by
    apply Finset.disjoint_left.mpr
    intro i hi hj
    have hi' : x i = m := (Finset.mem_filter.mp hi).2
    have hj' : x i = 2*b-m := (Finset.mem_filter.mp hj).2
    exact hm (by linarith)
  have hle : (S ∪ T).card ≤ n := by
    simpa using Finset.card_le_card (Finset.subset_univ (S ∪ T))
  rw [Finset.card_union_of_disjoint hd,← hcard] at hle
  change 2*S.card ≤ n
  omega

private theorem halfMass {n : ℕ} (x : Fin n → ℝ) {b V : ℝ} (hV : 0 < V)
    (hVar : Normal.residual x b = n * V)
    {e : Equiv.Perm (Fin n)} (he : ∀ i, x (e i) - b = -(x i - b))
    (hs : ∀ i, (x i - b) ^ 2 ≤ 2 * V) (m : ℝ) :
    2*TDist.multiplicity x m ≤ n := by
  classical
  by_cases hm : m = b
  · subst m
    let T := Finset.univ.filter (fun i ↦ x i ≠ b)
    have hsplit : T.card + TDist.multiplicity x b = n := by
      unfold T TDist.multiplicity
      rw [add_comm,Finset.card_filter_add_card_filter_not]
      simp
    have hsum : ∑ i ∈ T, (x i-b)^2 = Normal.residual x b := by
      unfold T Normal.residual
      rw [Finset.sum_filter]
      apply Finset.sum_congr rfl
      intro i _
      by_cases h : x i = b <;> simp [h]
    have hsumLE : ∑ i ∈ T, (x i-b)^2 ≤ ((T.card:ℕ):ℝ)*(2*V) := by
      simpa only [Finset.sum_const,nsmul_eq_mul] using
        Finset.sum_le_sum (s := T) (fun i _ ↦ hs i)
    rw [hsum,hVar,show (T.card:ℝ)*(2*V) = (2*T.card)*V by ring] at hsumLE
    have hh : (n:ℝ) ≤ 2*T.card := le_of_mul_le_mul_right hsumLE hV
    have hh' : n ≤ 2*T.card := by exact_mod_cast hh
    omega
  · exact reflectedNoncenterMass x he hm

private theorem symmetricCenterMax {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    {b q : ℝ} (hq : 1 < q) {e : Equiv.Perm (Fin n)}
    (he : ∀ i, x (e i) - b = -(x i - b)) (hE : ∀ m, 0 < TDist.exponent x m q) :
    ∃ s > 0, ∀ m a, 0 < a → TDist.logLik x m q a ≤ TDist.logLik x b q s := by
  have hq₀ := zero_lt_one.trans hq
  obtain ⟨p,hp,hmax⟩ := StudentHeldShape.lst_strict_atoms_attain x hn hq₀ (fun i ↦ hE (x i))
  have hreflect (m a : ℝ) : TDist.logLik x (2*b-m) q a = TDist.logLik x m q a := by
    unfold TDist.logLik
    rw [← Equiv.sum_comp e]
    apply Finset.sum_congr rfl
    intro i _
    rw [show x (e i)-(2*b-m) = -(x i-m) by linarith [he i],neg_sq]
  have hRef : IsMaxOn (fun z : ℝ × ℝ ↦ TDist.logLik x z.1 q z.2)
      (univ ×ˢ Ioi 0) (2*b-p.1,p.2) := by
    intro z hz
    change TDist.logLik x z.1 q z.2 ≤ TDist.logLik x (2*b-p.1) q p.2
    rw [hreflect]
    exact hmax hz
  have hb : p.1 = b := by
    have h := StudentGeodesic.lst_held_df_unique x hn hq
      (p := p) (q := (2*b-p.1,p.2)) hp.2 hp.2 hmax hRef
    have h' : p.1 = 2*b-p.1 := congrArg Prod.fst h
    linarith
  refine ⟨p.2,hp.2,fun m a ha ↦ ?_⟩
  have h : TDist.logLik x m q a ≤ TDist.logLik x p.1 q p.2 :=
    hmax (show (m,a) ∈ univ ×ˢ Ioi 0 from ⟨mem_univ _,ha⟩)
  rw [hb] at h
  exact h

private theorem symmetricFixedCenter {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    {b q : ℝ} (hq : 1 < q) {e : Equiv.Perm (Fin n)}
    (he : ∀ i, x (e i) - b = -(x i - b)) (hmass : ∀ m, 2 * TDist.multiplicity x m ≤ n) :
    ∃ s > 0, ∀ m a, 0 < a → TDist.logLik x m q a ≤ TDist.logLik x b q s := by
  have hq₀ := zero_lt_one.trans hq
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  have hE (m : ℝ) : 0 < TDist.exponent x m q := by
    have h : (2:ℝ)*TDist.multiplicity x m ≤ n := by exact_mod_cast hmass m
    have hprod := mul_pos (sub_pos.mpr hq)
      (show 0 < (n:ℝ)-TDist.multiplicity x m by linarith)
    unfold TDist.exponent
    nlinarith
  exact symmetricCenterMax x hn hq he hE

private theorem binarySampleBound {n : ℕ} (x : Fin n → ℝ) {b V q s : ℝ}
    (hV : 0 < V) (hq : 1 < q) (hs : 0 < s)
    (hVar : Normal.residual x b = n * V) (hMax : ∀ i, (x i - b) ^ 2 ≤ 2 * V) :
    TDist.logLik x b q s ≤ n*(-log (2*π*V)/2 - 1/2 - 1/(24*q)) := by
  let w := q*s^2
  let D := 2*V
  let t (i : Fin n) := (x i-b)^2/D
  have hw : 0 < w := by dsimp [w]; positivity
  have hD : 0 < D := by dsimp [D]; positivity
  have hT₀ (i : Fin n) : 0 ≤ t i := by dsimp [t]; positivity
  have hT₁ (i : Fin n) : t i ≤ 1 := (div_le_one hD).mpr (hMax i)
  have hJ (i : Fin n) : t i * log (1+D/w) ≤ log (1+(x i-b)^2/w) := by
    have h := strictConcaveOn_log_Ioi.concaveOn.2
      (show 1 ∈ Ioi (0:ℝ) from one_pos)
      (mem_Ioi.mpr (show 0 < 1+D/w by positivity))
      (sub_nonneg.mpr (hT₁ i)) (hT₀ i) (sub_add_cancel _ _)
    have hk : (1-t i)*1 + t i*(1+D/w) = 1+(x i-b)^2/w := by
      dsimp [t]
      field_simp
      ring
    simpa only [smul_eq_mul,log_one,mul_zero,zero_add,hk] using h
  have hSumT : ∑ i, t i = (n:ℝ)/2 := by
    simp only [t,← Finset.sum_div]
    change Normal.residual x b / D = _
    rw [hVar]
    dsimp [D]
    field_simp
  have hPen := Finset.sum_le_sum (s := Finset.univ) (fun i _ ↦ hJ i)
  rw [← Finset.sum_mul,hSumT] at hPen
  have hEst := mul_le_mul_of_nonneg_left hPen
    (show 0 ≤ (q+1)/2 by linarith)
  have hBin := mul_le_mul_of_nonneg_left (binaryWidth hq hs hV) (Nat.cast_nonneg n)
  unfold TDist.logLik
  simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,
    nsmul_eq_mul,← Finset.mul_sum]
  change (n:ℝ)*TDist.logNormalizer q-n*log s -
    (q+1)/2*∑ i, log (1+(x i-b)^2/w) ≤ _
  nlinarith only [hEst,hBin]

set_option maxHeartbeats 1300000 in
-- The bound combines the fixed-shape maximizer with the binary profile.
private theorem symmetricNormalBound {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    (h : NormalScreen x) (m q a : ℝ) (hq : 1 ≤ q) (ha : 0 < a) :
    TDist.likelihood x m q a ≤ normalPeak x * exp (-(n:ℝ)/(24*q)) := by
  obtain ⟨hx,b,e,he,hMax⟩ := h
  let V := Normal.residual x b / n
  have hb := reflectedMean x hn he
  have hnc : 0 < (n:ℝ) := by exact_mod_cast hn
  have hVar : Normal.residual x b = n*V := by dsimp [V]; field_simp
  have hV : 0 < V := by
    have H := (jointNormalPeak x hn hx).1
    rw [hb] at H
    exact sqrt_pos.mp H
  have hmass := halfMass x hV hVar he hMax
  have hPeakLog : Normal.logLik x b (sqrt V) = n*(-log (2*π*V)/2-1/2) := by
    have hs : 0 < sqrt V := sqrt_pos.mpr hV
    rw [Normal.logLik_formula x b hs,sq_sqrt hV.le,log_sqrt hV.le,hVar,
      log_mul (by positivity) hV.ne']
    field_simp
    ring
  have hPeak : normalPeak x = exp (n*(-log (2*π*V)/2-1/2)) := by
    unfold normalPeak
    rw [hb]
    change (∏ i, TDist.normalDensity b (sqrt V) (x i)) = _
    rw [normalProduct x b (sqrt_pos.mpr hV),hPeakLog]
  have hBound (q : ℝ) (hq : 1 < q) :
      TDist.likelihood x m q a ≤ normalPeak x * exp (-(n:ℝ)/(24*q)) := by
    obtain ⟨s,hs,hS⟩ := symmetricFixedCenter x hn hq he hmass
    rw [hPeak,← exp_add]
    apply exp_le_exp.mpr
    have hh := binarySampleBound x hV hq hs hVar hMax
    have hAlg : (n:ℝ)*(-log (2*π*V)/2 - 1/2 - 1/(24*q)) =
        n*(-log (2*π*V)/2 - 1/2) + -(n:ℝ)/(24*q) := by ring
    exact (hS m a ha).trans (hh.trans_eq hAlg)
  rcases hq.eq_or_lt with rfl | hq
  · have ht : Tendsto (id : ℝ → ℝ) (𝓝[>] 1) (𝓝 1) := nhdsWithin_le_nhds
    apply le_of_tendsto_of_tendsto
      (finiteShapeFace x ha one_pos (m := fun _ ↦ m) (a := fun _ ↦ a)
        tendsto_const_nhds tendsto_const_nhds ht)
    · have hr : ContinuousAt (fun q : ℝ ↦ normalPeak x * exp (-(n:ℝ)/(24*q))) 1 := by
        apply ContinuousAt.const_mul
        apply continuous_exp.continuousAt.comp
        exact continuousAt_const.div (by fun_prop) (by norm_num)
      exact hr.tendsto.mono_left nhdsWithin_le_nhds
    · filter_upwards [self_mem_nhdsWithin (s := Ioi (1:ℝ))] with q hq
      exact hBound q hq
  · exact hBound q hq

private theorem symmetricNormalEscape {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    {r : ℝ} (hr : 1 ≤ r) (included : Bool) (h : NormalScreen x) :
    IsLUB (value x '' chart univ r included) (normalPeak x) ∧
      (∀ p ∈ chart univ r included, value x p < normalPeak x) ∧
      (∀ b, TDist.exponent x b r = 0 → exp (TDist.collapseLogValue x b r) < normalPeak x) ∧
      (∀ b s, 0 < s → TDist.likelihood x b r s < normalPeak x) := by
  have hGap {q : ℝ} (hq : 0 < q) :
      normalPeak x * exp (-(n:ℝ)/(24*q)) < normalPeak x := by
    have hN : 0 < normalPeak x := Finset.prod_pos fun _ _ ↦ exp_pos _
    have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
    exact (mul_lt_mul_of_pos_left (exp_lt_one_iff.mpr
      (div_neg_of_neg_of_pos (neg_neg_of_pos hn') (by positivity))) hN).trans_eq (mul_one _)
  have hlt (p : ℝ × ℝ × ℝ) (hp : p ∈ chart univ r included) : value x p < normalPeak x := by
    have hq : 1 ≤ p.2.2 := hr.trans (by
      have hv := hp.2.2
      cases included
      · exact (show r < p.2.2 from hv).le
      · exact hv)
    have hv : 0 < p.2.2 := zero_lt_one.trans_le hq
    exact (symmetricNormalBound x hn h p.1 p.2.2 p.2.1 hq hp.2.1).trans_lt (hGap hv)
  refine ⟨⟨?_,?_⟩,hlt,?_,?_⟩
  · rintro _ ⟨p,hp,rfl⟩
    exact (hlt p hp).le
  · intro A hA
    have hs := (jointNormalPeak x hn h.1).1
    exact reachesNormal x (mem_univ (Normal.mean x)) hs hA
  · intro b he
    have hr₀ := zero_lt_one.trans_le hr
    refine lt_of_le_of_lt ?_ (hGap hr₀)
    apply le_of_tendsto_of_tendsto (criticalPath x b hr₀ he)
    · have h0 : Tendsto (id : ℝ → ℝ) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
      have hq : Tendsto (fun t : ℝ ↦ r+t) (𝓝[>] 0) (𝓝 r) := by simpa using h0.const_add r
      have H := ((((tendsto_const_nhds (x := -(n:ℝ))).div (hq.const_mul 24)
        (by positivity)).rexp).const_mul (normalPeak x))
      simpa only [mul_comm _ (24:ℝ)] using H
    · filter_upwards [self_mem_nhdsWithin (s := Ioi (0:ℝ))] with t ht
      exact symmetricNormalBound x hn h b (r+t) t (hr.trans (le_add_of_nonneg_right ht.le)) ht
  · intro b s hs
    exact (symmetricNormalBound x hn h b r s hr hs).trans_lt (hGap (zero_lt_one.trans_le hr))

open MeasureTheory in
private theorem studentGammaKernelIntegrable {q : ℝ} (hq : 0 < q) :
    IntegrableOn (fun t : ℝ ↦ exp (-q*t)/(1+exp (-t))) (Ioi 0) := by
  have h : Integrable (fun t : ℝ ↦ exp (-q*t)) (volume.restrict (Ioi 0)) :=
    integrableOn_exp_mul_Ioi (a := -q) (neg_neg_of_pos hq) (0 : ℝ)
  apply h.mono
  · have hc : Continuous (fun t : ℝ ↦ exp (-q*t)/(1+exp (-t))) :=
      (by fun_prop : Continuous fun t : ℝ ↦ exp (-q*t)).div
        (by fun_prop) (fun t ↦ by positivity)
    exact hc.aestronglyMeasurable
  · exact ae_of_all _ fun t ↦ by
      simp only [Real.norm_eq_abs, abs_of_pos (exp_pos _),
        abs_of_nonneg (show 0 ≤ exp (-q*t)/(1+exp (-t)) by positivity)]
      exact div_le_self (exp_pos _).le (by linarith [exp_pos (-t)])

/-- The log normalizing constant in the kernel-width coordinate. -/
noncomputable def logKernelConstant (q : ℝ) : ℝ :=
  log (Gamma ((q+1)/2)) - log (Gamma (q/2)) - log π/2

open MeasureTheory in
private theorem gammaKernelOne :
    (∫ t in Ioi (0:ℝ), exp (-1*t)/(1+exp (-t))) = log 2 := by
  have hd (t : ℝ) : HasDerivAt (fun t : ℝ ↦ -log (1+exp (-t)))
      (exp (-1*t)/(1+exp (-t))) t := by
    have h := ((((hasDerivAt_id t).neg.exp).const_add 1).log
      (by positivity : 1+exp (-t) ≠ 0)).neg
    convert h using 1
    · rfl
    · simp [div_eq_mul_inv,mul_comm]
  have hneg : Tendsto (fun t : ℝ ↦ -t) atTop atBot := tendsto_neg_atTop_atBot
  have hExp := tendsto_exp_atBot.comp hneg
  have ht : Tendsto (fun t : ℝ ↦ -log (1+exp (-t))) atTop (𝓝 0) := by
    have H := ((hExp.const_add 1).log (by norm_num)).neg
    change Tendsto (fun t : ℝ ↦ -log (1+exp (-t))) atTop (𝓝 (-log (1+0))) at H
    simpa only [add_zero,log_one,neg_zero] using H
  rw [integral_Ioi_of_hasDerivAt_of_tendsto' (fun t _ ↦ hd t)
    (studentGammaKernelIntegrable one_pos) ht]
  norm_num

open MeasureTheory in
private theorem kernelConstantSlope {q : ℝ} (hq : 1 < q) :
    deriv logKernelConstant q < log 2 := by
  let f := fun t : ℝ ↦ exp (-q*t)/(1+exp (-t))
  let g := fun t : ℝ ↦ exp (-1*t)/(1+exp (-t))
  have hf : IntegrableOn f (Ioi 0) := studentGammaKernelIntegrable (zero_lt_one.trans hq)
  have hg : IntegrableOn g (Ioi 0) := studentGammaKernelIntegrable one_pos
  have hFG (t : ℝ) (ht : t ∈ Ioi (0:ℝ)) : f t < g t := by
    apply div_lt_div_of_pos_right _ (by positivity)
    apply exp_lt_exp.mpr
    change 0 < t at ht
    nlinarith only [mul_pos (sub_pos.mpr hq) ht]
  have hInt : 0 < ∫ t in Ioi (0:ℝ), (g-f) t := by
    rw [integral_pos_iff_support_of_nonneg_ae _ (hg.sub hf)]
    · have hSub : Ioo (0:ℝ) 1 ⊆ Function.support (g-f) :=
        fun t ht ↦ (sub_pos.mpr (hFG t ht.1)).ne'
      apply lt_of_lt_of_le _ (measure_mono hSub)
      rw [Measure.restrict_apply measurableSet_Ioo, inter_eq_left.mpr
        (Ioo_subset_Ioi_self : Ioo (0:ℝ) 1 ⊆ Ioi 0), Real.volume_Ioo, sub_zero]
      exact ENNReal.ofReal_pos.mpr one_pos
    · exact (ae_restrict_iff' measurableSet_Ioi).mpr
        (ae_of_all _ fun t ht ↦ (sub_pos.mpr (hFG t ht)).le)
  change 0 < ∫ t in Ioi (0:ℝ), g t - f t at hInt
  rw [integral_sub hg hf] at hInt
  have he : (∫ t in Ioi (0:ℝ), g t) = log 2 := gammaKernelOne
  rw [he] at hInt
  have hD := ((Student2Half.log_gamma_half_step_derivative (zero_lt_one.trans hq)).sub_const
    (log π/2)).deriv
  change deriv logKernelConstant q = ∫ t in Ioi (0:ℝ), f t at hD
  rw [hD]
  exact sub_pos.mp hInt

private theorem kernelConstantMonotone : MonotoneOn logKernelConstant (Ioi 0) := by
  have hd {q : ℝ} (hq : 0 < q) :=
    (Student2Half.log_gamma_half_step_derivative hq).sub_const (log π/2)
  apply monotoneOn_of_deriv_nonneg (convex_Ioi 0)
  · exact fun q hq ↦ (hd hq).continuousAt.continuousWithinAt
  · intro q hq
    exact (hd (interior_subset hq)).differentiableAt.differentiableWithinAt
  · intro q hq
    rw [interior_Ioi] at hq
    rw [show deriv logKernelConstant q = _ from (hd hq).deriv]
    exact MeasureTheory.integral_nonneg fun t ↦ by positivity

private theorem kernelConstantInward {r q : ℝ} (hr : 1 ≤ r) (hq : r < q) :
    logKernelConstant q - logKernelConstant r < (q-r)*log 2 := by
  have hd {z : ℝ} (hz : 0 < z) :=
    (Student2Half.log_gamma_half_step_derivative hz).sub_const (log π/2)
  have hc : ContinuousOn logKernelConstant (Icc r q) :=
    fun z hz ↦ (hd (zero_lt_one.trans_le (hr.trans hz.1))).continuousAt.continuousWithinAt
  have hdf : DifferentiableOn ℝ logKernelConstant (Ioo r q) :=
    fun z hz ↦ (hd (zero_lt_one.trans (hr.trans_lt hz.1))).differentiableAt.differentiableWithinAt
  obtain ⟨z,hz,h⟩ := exists_deriv_eq_slope logKernelConstant hq hc hdf
  have hSlope := kernelConstantSlope (hr.trans_lt hz.1)
  rw [h] at hSlope
  exact ((div_lt_iff₀ (sub_pos.mpr hq)).mp hSlope).trans_eq (mul_comm _ _)

private theorem smallWidthInward {q r a : ℝ} (hr : 1 ≤ r) (hq : r < q)
    (ha : log a ≤ -(r + 1) * log 2) :
    logKernelConstant q + (q-r)/(r+1)*log a < logKernelConstant r := by
  have hSlope := kernelConstantInward hr hq
  have hp : 0 < r+1 := by linarith
  have h := mul_le_mul_of_nonneg_left ha (div_nonneg (sub_nonneg.mpr hq.le) hp.le)
  have he : (q-r)/(r+1)*(-(r+1)*log 2) = -(q-r)*log 2 := by field_simp
  rw [he] at h
  linarith


private theorem scaledKernelLogLik {n : ℕ} (x : Fin n → ℝ) (m : ℝ) {q s g : ℝ}
    (hq : 0 < q) (hs : 0 < s) (hg : 0 < g) :
    let a := s*sqrt q/g
    TDist.logLik x m q s + n*log g = n*(logKernelConstant q - log a) -
      (q+1)/2*∑ i, log (1+((x i-m)/g)^2/a^2) := by
  dsimp only
  have hA : log (s*sqrt q/g) = log s + log q/2 - log g := by
    rw [log_div (by positivity) hg.ne',log_mul hs.ne' (by positivity),log_sqrt hq.le]
  have hK (z : ℝ) : ((z-m)/g)^2/(s*sqrt q/g)^2 = (z-m)^2/(q*s^2) := by
    rw [div_pow,div_pow,mul_pow,sq_sqrt hq.le]
    field_simp
  simp only [TDist.logLik,TDist.logNormalizer,logKernelConstant,
    Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,
    ← Finset.mul_sum,hA,hK,log_mul hq.ne' pi_pos.ne']
  ring

private theorem pairLogBound {a u v R : ℝ} (ha : 0 < a) (hR : 0 < R)
    (h : R ≤ |u - v|) :
    2*(log R-log a) ≤ log (1+u^2/a^2)+log (1+v^2/a^2) := by
  have hd : R^2 ≤ (u-v)^2 := by
    rw [← sq_abs (u-v)]
    exact pow_le_pow_left₀ hR.le h 2
  have hp : a^2*R^2 ≤ (a^2+u^2)*(a^2+v^2) := by
    have h' := mul_le_mul_of_nonneg_left hd (sq_nonneg a)
    nlinarith only [h',sq_nonneg (a^2+u*v)]
  have he : (R/a)^2 ≤ (1+u^2/a^2)*(1+v^2/a^2) := by
    apply (mul_le_mul_iff_left₀ (show 0 < a^4 by positivity)).mp
    calc
      _ = a^2*R^2 := by field_simp
      _ ≤ (a^2+u^2)*(a^2+v^2) := hp
      _ = _ := by field_simp
  have hl := log_le_log (sq_pos_of_pos (div_pos hR ha)) he
  rw [log_pow,log_div hR.ne' ha.ne',log_mul (by positivity) (by positivity)] at hl
  norm_num at hl
  exact hl

-- The distant pair supplies the kernel loss for the bounded-shape region.
private theorem shortWidthBound {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    {q r a R W : ℝ} (ha : 0 < a) (hR : 0 < R) (hr : 1 ≤ r)
    (hrq : r ≤ q) (hqn : q ≤ n) (hweight : r + 1 ≤ n)
    {m g : ℝ} (hg : 0 < g) {i j : Fin n} (hij : i ≠ j)
    (hdist : |x i - x j| = g * R) (hW : W ≤ log a) :
    logKernelConstant q - log a -
      (q+1)/(2*n)*∑ l, log (1+((x l-m)/g)^2/a^2) ≤
      logKernelConstant n + max (((r+1)/n-1)*W-(r+1)/n*log R) (-log R) := by
  let K (l : Fin n) := log (1+((x l-m)/g)^2/a^2)
  have hK (l : Fin n) : 0 ≤ K l := log_nonneg (le_add_of_nonneg_right (by positivity))
  have hPair : 2*(log R-log a) ≤ K i + K j := by
    apply pairLogBound ha hR
    rw [← sub_div,show x i-m-(x j-m) = x i-x j by ring,abs_div,abs_of_pos hg,hdist,
      mul_div_cancel_left₀ _ hg.ne']
  have hSum : K i+K j ≤ ∑ l, K l := by
    have H := Finset.sum_le_sum_of_subset_of_nonneg
      (Finset.subset_univ ({i,j} : Finset (Fin n))) (fun l _ _ ↦ hK l)
    simpa [hij] using H
  have hPen₀ : 0 ≤ ∑ l, K l := Finset.sum_nonneg fun l _ ↦ hK l
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  have hq := zero_lt_one.trans_le (hr.trans hrq)
  have hc := kernelConstantMonotone hq hn' hqn
  have hcoeff : 0 ≤ (q+1)/(2*n) := by positivity
  have hweight' : (r+1)/n ≤ 1 := (div_le_one hn').mpr hweight
  by_cases hAR : log a ≤ log R
  · have H := mul_le_mul_of_nonneg_left (hPair.trans hSum) hcoeff
    have H' := mul_le_mul_of_nonneg_right
      (div_le_div_of_nonneg_right (show r+1 ≤ q+1 by linarith) hn'.le)
      (sub_nonneg.mpr hAR)
    have H'' := mul_le_mul_of_nonpos_left hW (sub_nonpos.mpr hweight')
    have hmax := le_max_left (((r+1)/n-1)*W-(r+1)/n*log R) (-log R)
    change logKernelConstant q - log a - (q+1)/(2*n)*∑ l,K l ≤ _
    have hf : (q+1)/(2*n)*(2*(log R-log a)) = (q+1)/n*(log R-log a) := by ring
    rw [hf] at H
    linarith only [H,H',H'',hc,hmax]
  · have H := mul_nonneg hcoeff hPen₀
    have hmax := le_max_right (((r+1)/n-1)*W-(r+1)/n*log R) (-log R)
    change logKernelConstant q - log a - (q+1)/(2*n)*∑ l,K l ≤ _
    linarith only [H, hc, hmax, lt_of_not_ge hAR]

private theorem kernelMonotone {N q c : ℝ} (hN : 0 < N) (hNq : N ≤ q) (hc : 0 ≤ c) :
    N*log (1+c/N) ≤ q*log (1+c/q) := by
  have hq := hN.trans_le hNq
  have hw : 0 ≤ N/q := by positivity
  have hw' : N/q ≤ 1 := (div_le_one hq).mpr hNq
  have h := strictConcaveOn_log_Ioi.concaveOn.2
    (mem_Ioi.mpr (show 0 < 1+c/N by positivity))
    (mem_Ioi.mpr (show (0:ℝ) < 1 from one_pos))
    hw (sub_nonneg.mpr hw') (add_sub_cancel _ _)
  simp only [smul_eq_mul,mul_one,log_one,mul_zero,add_zero] at h
  rw [show N/q*(1+c/N)+(1-N/q) = 1+c/q by field_simp; ring] at h
  have H := mul_le_mul_of_nonneg_left h hq.le
  rw [← mul_assoc,mul_div_cancel₀ _ hq.ne'] at H
  simpa only [mul_comm q N] using H

private theorem longShapeBound {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    {m q s g R : ℝ} (hq : (n:ℝ) ≤ q) (hs : 0 < s) (hg : 0 < g) (hR : 0 < R)
    {i j : Fin n} (hdist : |x i - x j| = g * R) :
    TDist.logLik x m q s + n*log g ≤ n*(log (2*n/π)/2-log R) := by
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  have hq' := hn'.trans_le hq
  have hNear : ∃ l, g*R/2 ≤ |x l-m| := by
    by_contra! h
    have H := abs_sub_le (x i) m (x j)
    rw [hdist,abs_sub_comm m (x j)] at H
    linarith [h i,h j]
  obtain ⟨l,hl⟩ := hNear
  let C := (g*R/2)^2
  have hC : 0 < C := by dsimp [C]; positivity
  have hD : C ≤ (x l-m)^2 := by
    dsimp [C]
    rw [← sq_abs (x l-m)]
    exact pow_le_pow_left₀ (by positivity) hl 2
  let K (i : Fin n) := log (1+(x i-m)^2/(q*s^2))
  have hK (i : Fin n) : 0 ≤ K i := log_nonneg (le_add_of_nonneg_right (by positivity))
  have hpen : (n:ℝ)*log (1+C/(n*s^2)) ≤ (q+1)*∑ i, K i := by
    have H := kernelMonotone hn' hq (show 0 ≤ C/s^2 by positivity)
    rw [div_div,div_div,mul_comm (s^2) (n:ℝ),mul_comm (s^2) q] at H
    refine H.trans ((mul_le_mul_of_nonneg_left ?_ hq'.le).trans
      ((mul_le_mul_of_nonneg_right (by linarith : q ≤ q+1) (hK l)).trans
        (mul_le_mul_of_nonneg_left
          (Finset.single_le_sum (fun i _ ↦ hK i) (Finset.mem_univ l)) (by positivity))))
    apply log_le_log (by positivity)
    exact add_le_add_right (div_le_div_of_nonneg_right hD (by positivity)) _
  have hlog : log C - log n - 2*log s ≤ log (1+C/(n*s^2)) := by
    -- Write the smaller logarithm with the same denominator.
    have h : log (C/(n*s^2)) = log C - log n - 2*log s := by
      rw [log_div hC.ne' (by positivity),log_mul hn'.ne' (by positivity),log_pow]
      norm_num
      ring
    rw [← h]
    exact log_le_log (by positivity) (le_add_of_nonneg_left zero_le_one)
  have hCLog : log C = 2*(log g+log R-log 2) := by
    unfold C
    rw [log_pow,log_div (by positivity) two_ne_zero,log_mul hg.ne' hR.ne']
    norm_num
  have hTarget : log (2*n/π) = log 2 + log n - log π := by
    rw [log_div (by positivity) pi_pos.ne',log_mul two_ne_zero hn'.ne']
  have hP := mul_le_mul_of_nonneg_left hlog hn'.le
  have hA := mul_le_mul_of_nonneg_left (Student2Normal.normalizer_le_gaussian hq') hn'.le
  rw [log_mul two_ne_zero pi_pos.ne'] at hA
  rw [hCLog] at hP
  unfold TDist.logLik
  simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,
    nsmul_eq_mul,← Finset.mul_sum]
  rw [hTarget]
  change (n:ℝ)*TDist.logNormalizer q-n*log s - (q+1)/2*∑ i,K i + n*log g ≤ _
  nlinarith only [hpen,hP,hA]

private theorem studentCauchyShift {n : ℕ} (x : Fin n → ℝ) (m : ℝ) {s : ℝ} (hs : 0 < s) :
    TDist.logLik x m 1 s = Cauchy.logLik x m s + n*(TDist.logNormalizer 1+log π) := by
  have h (y : ℝ) :
      TDist.logNormalizer 1-log s-(1+1)/2*log (1+(y-m)^2/(1*s^2)) =
      Cauchy.logDensity m s y + (TDist.logNormalizer 1+log π) := by
    have hpos : 0 < s^2+(y-m)^2 := by positivity
    rw [one_mul,show 1+(y-m)^2/s^2 = (s^2+(y-m)^2)/s^2 by field_simp,
      log_div hpos.ne' (by positivity),log_pow,Cauchy.logDensity]
    push_cast
    ring
  simp only [TDist.logLik,Cauchy.logLik,h,Finset.sum_add_distrib,Finset.sum_const,
    Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
  ring

private theorem cauchyFloorBound {n : ℕ} (x : Fin n → ℝ) (b : ℝ)
    (he : TDist.exponent x b 1 = 0) (hx : ∃ i, x i ≠ b) :
    let C := TDist.collapseLogValue x b 1
    (∀ m s, 0 < s → TDist.logLik x m 1 s ≤ C) ∧
    (∀ i j : Fin n, x i ≠ b → x j ≠ b → x i ≠ x j →
      ∀ m s, 0 < s → TDist.logLik x m 1 s < C) := by
  dsimp only
  have hm : 2*Cauchy.multiplicity x b = n := by
    have H : 0 ≤ TDist.exponent x b 1 := he.ge
    have h := (exponent_one x b).mp H
    have h' : (n:ℝ) ≤ 2*TDist.multiplicity x b := by
      unfold TDist.exponent at he
      linarith
    exact le_antisymm h (by exact_mod_cast h')
  let d := n*(TDist.logNormalizer 1+log π)
  have heq : Cauchy.collapseValue x b + d = TDist.collapseLogValue x b 1 := by
    have ht := (TDist.heldLocation_likelihood_equality x b one_pos hx he).1
    have ht' := continuous_exp.continuousAt.tendsto.comp ((Cauchy.half_collapse x hm).add_const d)
    have hL : Tendsto (TDist.likelihood x b 1) (𝓝[>] 0)
        (𝓝 (exp (Cauchy.collapseValue x b+d))) := by
      apply ht'.congr'
      filter_upwards [self_mem_nhdsWithin (s := Ioi (0:ℝ))] with s hs
      change exp (Cauchy.logLik x b s+d) = exp (TDist.logLik x b 1 s)
      rw [studentCauchyShift x b hs]
    exact exp_injective (tendsto_nhds_unique hL ht)
  have hle (m s : ℝ) (hs : 0 < s) :
      TDist.logLik x m 1 s ≤ TDist.collapseLogValue x b 1 := by
    rw [← heq,studentCauchyShift x m hs]
    exact add_le_add_left (Cauchy.half_bound x (m := m) hs hm).1 _
  refine ⟨hle,?_⟩
  intro i j hi hj hij m s hs
  apply lt_of_le_of_ne (hle m s hs)
  intro hh
  have hEq : Cauchy.logLik x m s = Cauchy.collapseValue x b := by
    rw [← heq,studentCauchyShift x m hs,add_left_inj] at hh
    exact hh
  have hmax : IsMaxOn (fun p : ℝ × ℝ ↦ Cauchy.logLik x p.1 p.2) Cauchy.domain (m,s) := by
    intro p hp
    change Cauchy.logLik x p.1 p.2 ≤ Cauchy.logLik x m s
    rw [hEq]
    exact (Cauchy.half_bound x (m := p.1) hp.2 hm).1
  exact Cauchy.half_no_jointMLE x hm hi hj hij ⟨(m,s),⟨mem_univ _,hs⟩,hmax⟩

/-- The distant-observation test in logarithmic units. The logarithms of
the short and long width bounds are compared to the floor normalizer. -/
def DistantScreen {n : ℕ} (x : Fin n → ℝ) (r b : ℝ) : Prop :=
  TDist.exponent x b r = 0 ∧
  ∃ g R : ℝ, 0 < g ∧ 0 < R ∧
    n*log g = (r+1)*∑ i ∈ Finset.univ.filter (fun i ↦ x i ≠ b), log |x i-b| ∧
    (∃ j, |x j-b| = g*R) ∧
    logKernelConstant n + max (((r+1)/n-1)*(-(r+1)*log 2)-(r+1)/n*log R) (-log R)
      < logKernelConstant r ∧
    log (2*n/π)/2 - log R < logKernelConstant r

set_option maxHeartbeats 1800000 in
-- The proof joins the critical atom bound with three width and shape regions.
private theorem distantEscape {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    {r b : ℝ} (hr : r = 1 ∨ r = 2) (included : Bool) (hScr : DistantScreen x r b) :
    let C := exp (TDist.collapseLogValue x b r)
    IsLUB (value x '' chart univ r included) C ∧
      (∀ p ∈ chart univ r included, value x p < C) ∧
      (∀ m s, 0 < s → (∏ i, TDist.normalDensity m s (x i)) < C) := by
  classical
  obtain ⟨he,g,R,hg,hR,hGeom,⟨j,hj⟩,hShort,hLong⟩ := hScr
  let O := Finset.univ.filter (fun i ↦ x i ≠ b)
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  have hr₁ : 1 ≤ r := by rcases hr with rfl | rfl <;> norm_num
  have hr₀ := zero_lt_one.trans_le hr₁
  have hSplit : (O.card : ℝ) = n - TDist.multiplicity x b := by
    have hn : TDist.multiplicity x b + O.card = n := by
      unfold TDist.multiplicity O
      rw [Finset.card_filter_add_card_filter_not]
      simp
    have H : (TDist.multiplicity x b : ℝ)+(O.card : ℝ) = n := by exact_mod_cast hn
    linarith
  have hMass : (r+1)*(O.card:ℝ) = n := by
    unfold TDist.exponent at he
    nlinarith only [he,hSplit,congrArg (fun t : ℝ ↦ r*t) hSplit]
  have hO : 0 < (O.card:ℝ) := by
    by_contra! h
    linarith only [hMass,hn',mul_nonpos_of_nonneg_of_nonpos (show 0 ≤ r+1 by linarith) h]
  have hO' : 1 ≤ (O.card:ℝ) := by
    have hp : 0 < O.card := by exact_mod_cast hO
    exact_mod_cast hp
  have hWeight : r+1 ≤ n := by
    calc
      _ = (r+1)*1 := by ring
      _ ≤ (r+1)*O.card := mul_le_mul_of_nonneg_left hO' (by positivity)
      _ = _ := hMass
  have hi : ∃ i, x i = b := by
    have hMul : (0:ℝ) < TDist.multiplicity x b := by
      unfold TDist.exponent at he
      nlinarith only [he,mul_pos hr₀ hO,congrArg (fun t : ℝ ↦ r*t) hSplit]
    have hh : 0 < TDist.multiplicity x b := by exact_mod_cast hMul
    obtain ⟨i,hi⟩ := Finset.card_pos.mp hh
    exact ⟨i,(Finset.mem_filter.mp hi).2⟩
  obtain ⟨i,hi⟩ := hi
  have hjb : x j ≠ b := by
    intro h
    rw [h,sub_self,abs_zero] at hj
    exact (mul_pos hg hR).ne' hj.symm
  have hij : i ≠ j := fun h ↦ hjb (h ▸ hi)
  have hPair : |x i-x j| = g*R := by rw [hi,abs_sub_comm,hj]
  have hC : TDist.collapseLogValue x b r + n*log g = n*logKernelConstant r := by
    have H := congrArg (fun t : ℝ ↦ t*log r) hMass
    have hs (v : ℝ) : log (v^2) = 2*log |v| := by
      rw [← sq_abs v,log_pow]
      norm_num
    simp only [TDist.collapseLogValue,TDist.logNormalizer,logKernelConstant,hs,
      ← Finset.mul_sum,log_mul hr₀.ne' pi_pos.ne',← hSplit]
    linarith only [H,hGeom]
  have floor (m s : ℝ) (hs : 0 < s) :
      TDist.logLik x m r s < TDist.collapseLogValue x b r := by
    rcases hr with rfl | rfl
    · have hPos : 1 < R := by
        by_contra! h
        have hLog := log_nonpos hR.le h
        have hπ : (0:ℝ) < log (2*π) := log_pos (by linarith [pi_gt_three])
        have hA := Student2Normal.normalizer_le_gaussian (q := 1) one_pos
        have hE : logKernelConstant 1 = TDist.logNormalizer 1 := by
          simp [logKernelConstant,TDist.logNormalizer]
        rw [hE] at hLong
        have hL : 0 ≤ log (2*(n:ℝ)/π) := log_nonneg
          ((le_div_iff₀ pi_pos).mpr (by linarith [pi_lt_four]))
        linarith only [hLog,hA,hLong,hL,hπ]
      have hTwo : ∃ l, x l ≠ b ∧ x l ≠ x j := by
        by_contra! hh
        have hAll : ∑ l ∈ O, log |x l-b| = (O.card:ℝ)*log (g*R) := by
          rw [← nsmul_eq_mul,← Finset.sum_const]
          apply Finset.sum_congr rfl
          intro l hl
          rw [hh l (Finset.mem_filter.mp hl).2,hj]
        have hGeom' : (n:ℝ)*log g = 2*∑ l ∈ O,log |x l-b| := by
          simpa only [show (1:ℝ)+1=2 by norm_num] using hGeom
        rw [hAll,log_mul hg.ne' hR.ne'] at hGeom'
        have hMass' : 2*(O.card:ℝ) = n := by simpa only [show (1:ℝ)+1=2 by norm_num] using hMass
        have H := congrArg (fun v : ℝ ↦ v*log g) hMass'
        linarith only [hGeom',H,mul_pos hO (log_pos hPos)]
      obtain ⟨l,hl,hlj⟩ := hTwo
      exact (cauchyFloorBound x b he ⟨j,hjb⟩).2 l j hl hjb hlj m s hs
    · exact exp_lt_exp.mp
        ((StudentFaces.lst_critical_joint x hn (by norm_num : (1:ℝ) < 2) he).2 m s hs)
  have score (m s q : ℝ) (hs : 0 < s) (hqr : r ≤ q) :
      TDist.logLik x m q s < TDist.collapseLogValue x b r := by
    rcases hqr.eq_or_lt with rfl | hq
    · exact floor m s hs
    have hq₀ := hr₀.trans hq
    let a := s*sqrt q/g
    let W := -(r+1)*log 2
    have ha : 0 < a := by dsimp [a]; positivity
    have hRep := scaledKernelLogLik x m hq₀ hs hg
    change TDist.logLik x m q s + n*log g = n*(logKernelConstant q-log a) -
      (q+1)/2*∑ l,log (1+((x l-m)/g)^2/a^2) at hRep
    by_cases hsmall : log a ≤ W
    · let t := a*g/sqrt r
      have ht : 0 < t := by dsimp [t]; positivity
      have hta : t*sqrt r/g = a := by dsimp [t]; field_simp
      have hF := scaledKernelLogLik x m hr₀ ht hg
      dsimp only at hF
      rw [hta] at hF
      have hUpper := (floor m t ht).le
      let K := ∑ l,log (1+((x l-m)/g)^2/a^2)
      have hI : (n:ℝ)*(-log a) ≤ (r+1)/2*K := by
        change TDist.logLik x m r t+n*log g =
          n*(logKernelConstant r-log a)-(r+1)/2*K at hF
        linarith only [hF,hC,hUpper]
      have hMult := mul_le_mul_of_nonneg_left hI
        (div_nonneg (by positivity : 0 ≤ q+1) (by positivity : 0 ≤ r+1))
      have hcoeff : (q+1)/(r+1)*((r+1)/2*K) = (q+1)/2*K := by field_simp
      have hlf : (q+1)/(r+1)*(n*(-log a)) =
          n*(-log a-(q-r)/(r+1)*log a) := by field_simp; ring
      rw [hcoeff,hlf] at hMult
      have hSmall := mul_lt_mul_of_pos_left (smallWidthInward hr₁ hq hsmall) hn'
      change TDist.logLik x m q s + n*log g =
        n*(logKernelConstant q-log a)-(q+1)/2*K at hRep
      linarith only [hRep,hMult,hSmall,hC]
    · by_cases hqn : q ≤ n
      · have hBound := (shortWidthBound x hn ha hR hr₁ hq.le hqn hWeight hg hij (m := m)
          hPair (le_of_not_ge hsmall)).trans_lt hShort
        have H := mul_lt_mul_of_pos_left hBound hn'
        have H' : (n:ℝ)*((q+1)/(2*n)) = (q+1)/2 := by field_simp
        rw [mul_sub,← mul_assoc,H'] at H
        linarith only [H,hRep,hC]
      · have hBound := longShapeBound x hn (m := m) (le_of_not_ge hqn) hs hg hR hPair
        linarith only [hBound,hC,mul_lt_mul_of_pos_left hLong hn']
  dsimp only
  have hlt (p : ℝ × ℝ × ℝ) (hp : p ∈ chart univ r included) :
      value x p < exp (TDist.collapseLogValue x b r) := by
    have hq : r ≤ p.2.2 := by
      have hv := hp.2.2
      cases included
      · exact (show r < p.2.2 from hv).le
      · exact hv
    exact exp_lt_exp.mpr (score p.1 p.2.1 p.2.2 hp.2.1 hq)
  refine ⟨⟨?_,?_⟩,hlt,?_⟩
  · rintro _ ⟨p,hp,rfl⟩
    exact (hlt p hp).le
  · intro A hA
    exact reachesCollapse x hr₀ (mem_univ b) he hA
  · intro m s hs
    let U := exp ((n:ℝ)*(log (2*n/π)/2-log R)-n*log g)
    have hU : U < exp (TDist.collapseLogValue x b r) := by
      apply exp_lt_exp.mpr
      have hh := mul_lt_mul_of_pos_left hLong hn'
      linarith only [hC,hh]
    refine lt_of_le_of_lt ?_ hU
    apply le_of_tendsto (Student2Normal.moving_normal_face x hs
      (m := fun _ : ℝ ↦ m) (a := fun _ ↦ s) (v := id)
      tendsto_const_nhds tendsto_const_nhds tendsto_id)
    filter_upwards [eventually_ge_atTop (n:ℝ)] with q hq
    apply exp_le_exp.mpr
    have hh := longShapeBound x hn (m := m) hq hs hg hR hPair
    dsimp [U]
    linarith only [hh]

-- The derivative of the three-level profile is a Laplace transform.
-- Strict concavity of the kernel determines the order of its signs.
private noncomputable def invLogistic (t : ℝ) : ℝ := 2/(1+exp (-t))

private theorem invLogisticDeriv (t : ℝ) :
    HasDerivAt invLogistic (2*exp (-t)/(1+exp (-t))^2) t := by
  have h := (hasDerivAt_const t (2:ℝ)).div (((hasDerivAt_id t).neg.exp).const_add 1)
    (by positivity : 1+exp (-t) ≠ 0)
  convert h using 1
  · rfl
  · simp only [zero_mul,zero_sub,mul_neg,neg_neg,Pi.neg_apply,id_eq,mul_one]

private theorem invLogisticStrictConcave : StrictConcaveOn ℝ (Ici (0:ℝ)) invLogistic := by
  apply StrictAntiOn.strictConcaveOn_of_deriv (convex_Ici _)
  · exact fun t _ ↦ (invLogisticDeriv t).continuousAt.continuousWithinAt
  · intro t ht u hu htu
    rw [interior_Ici] at ht hu
    rw [(invLogisticDeriv t).deriv,(invLogisticDeriv u).deriv]
    let a := exp (-u)
    let b := exp (-t)
    have hab : a < b := exp_lt_exp.mpr (neg_lt_neg htu)
    have ha : 0 < a := exp_pos _
    have hb : 0 < b := exp_pos _
    have hb₁ : b < 1 := exp_lt_one_iff.mpr (neg_neg_of_pos ht)
    have hab₁ : a*b < 1 :=
      (mul_lt_mul_of_pos_right (hab.trans hb₁) hb).trans (by simpa using hb₁)
    apply (div_lt_div_iff₀ (by positivity) (by positivity)).2
    change 2*a*(1+b)^2 < 2*b*(1+a)^2
    have hh := mul_pos (sub_pos.mpr hab) (sub_pos.mpr hab₁)
    nlinarith only [hh]

private noncomputable def shapeAverage (h t : ℝ) : ℝ :=
  h * ∫ v in (1-1/h)..1, exp (-v*t)

private noncomputable def shapeKernel (h t : ℝ) : ℝ :=
  invLogistic t-shapeAverage h t

private theorem averageAtZero {h : ℝ} (hh : 0 < h) :
    shapeAverage h 0 = 1 := by
  unfold shapeAverage
  simp only [mul_zero,exp_zero,intervalIntegral.integral_const,smul_eq_mul,mul_one]
  field_simp
  ring

private theorem averageConvex {h : ℝ} (hh : 0 < h) :
    ConvexOn ℝ (Ici (0:ℝ)) (shapeAverage h) := by
  refine ⟨convex_Ici _,?_⟩
  intro u hu v hv a b ha hb hab
  let A := 1-1/h
  have hA : A ≤ 1 := by dsimp [A]; linarith [div_pos one_pos hh]
  have hInteg (u : ℝ) : IntervalIntegrable (fun w : ℝ ↦ exp (-w*u))
      MeasureTheory.volume A 1 :=
    (by fun_prop : Continuous fun w : ℝ ↦ exp (-w*u)).intervalIntegrable A 1
  have hpoint (w : ℝ) : exp (-w*(a*u+b*v)) ≤ a*exp (-w*u)+b*exp (-w*v) := by
    have h := convexOn_exp.2 (mem_univ (-w*u)) (mem_univ (-w*v)) ha hb hab
    simp only [smul_eq_mul] at h
    rwa [show a*(-w*u)+b*(-w*v) = -w*(a*u+b*v) by ring] at h
  have H := intervalIntegral.integral_mono hA (hInteg (a*u+b*v))
    ((hInteg u).const_mul a |>.add ((hInteg v).const_mul b)) hpoint
  rw [intervalIntegral.integral_add ((hInteg u).const_mul a) ((hInteg v).const_mul b),
    intervalIntegral.integral_const_mul,intervalIntegral.integral_const_mul] at H
  have hh' := mul_le_mul_of_nonneg_left H hh.le
  simp only [smul_eq_mul,shapeAverage]
  change h * (∫ w in A..1, exp (-w*(a*u+b*v))) ≤
    a*(h*∫ w in A..1, exp (-w*u)) + b*(h*∫ w in A..1, exp (-w*v))
  linarith only [hh']

private theorem shapeKernelConcave {h : ℝ} (hh : 0 < h) :
    StrictConcaveOn ℝ (Ici (0:ℝ)) (shapeKernel h) :=
  invLogisticStrictConcave.sub_convexOn (averageConvex hh)

private theorem shapeKernelZero {h : ℝ} (hh : 0 < h) : shapeKernel h 0 = 0 := by
  unfold shapeKernel invLogistic
  rw [averageAtZero hh]
  norm_num

private theorem shapeKernelRatio {h s t : ℝ} (hh : 0 < h) (hs : 0 < s) (hst : s < t) :
    (s/t)*shapeKernel h t < shapeKernel h s := by
  have ht := hs.trans hst
  have hp : 0 < s/t := div_pos hs ht
  have hp' : 0 < 1-s/t := sub_pos.mpr ((div_lt_one ht).mpr hst)
  have hC := (shapeKernelConcave hh).2
  have H := @hC 0 le_rfl t ht.le ht.ne
    (1-s/t) (s/t) hp' hp (sub_add_cancel _ _)
  simp only [smul_eq_mul,shapeKernelZero hh,mul_zero,zero_add,
    div_mul_cancel₀ _ ht.ne'] at H
  exact H

private theorem averageClosed {h t : ℝ} (ht : 0 < t) :
    shapeAverage h t = h*(exp (-(1-1/h)*t)-exp (-t))/t := by
  have hd (v : ℝ) : HasDerivAt (fun v : ℝ ↦ exp (-v*t)/(-t)) (exp (-v*t)) v := by
    have H := (((hasDerivAt_id v).neg.mul_const t).exp).div_const (-t)
    convert H using 1
    · rfl
    · simp only [Pi.neg_apply,id_eq,neg_one_mul]
      field_simp
  unfold shapeAverage
  rw [intervalIntegral.integral_eq_sub_of_hasDerivAt (fun v _ ↦ hd v)
    ((by fun_prop : Continuous fun v : ℝ ↦ exp (-v*t)).intervalIntegrable _ _),
    neg_one_mul]
  ring


private theorem averageBounds {h t : ℝ} (hh : 0 < h) (ht : 0 < t) :
    0 ≤ shapeAverage h t ∧ shapeAverage h t ≤ exp (-(1-1/h)*t) := by
  let A := 1-1/h
  have hA : A ≤ 1 := by dsimp [A]; linarith [div_pos one_pos hh]
  have hI : IntervalIntegrable (fun v : ℝ ↦ exp (-v*t)) MeasureTheory.volume A 1 :=
    (by fun_prop : Continuous fun v : ℝ ↦ exp (-v*t)).intervalIntegrable A 1
  refine ⟨mul_nonneg hh.le (intervalIntegral.integral_nonneg hA fun v _ ↦ (exp_pos _).le),?_⟩
  have hIC : IntervalIntegrable (fun _ : ℝ ↦ exp (-A*t)) MeasureTheory.volume A 1 :=
    intervalIntegrable_const
  have hM := intervalIntegral.integral_mono_on hA hI hIC
    (fun v hv ↦ exp_le_exp.mpr (by
      have HH := mul_nonneg (sub_nonneg.mpr hv.1) ht.le
      nlinarith only [HH]))
  have H := mul_le_mul_of_nonneg_left hM hh.le
  rw [intervalIntegral.integral_const,smul_eq_mul,← mul_assoc] at H
  have hC : h*(1-A) = 1 := by dsimp [A]; field_simp; ring
  rw [hC,one_mul] at H
  exact H

open MeasureTheory in
private theorem averageIntegrable {h q : ℝ} (hh : 0 < h) (hq : 0 < q + (1 - 1 / h)) :
    IntegrableOn (fun t ↦ exp (-q*t)*shapeAverage h t) (Ioi 0) := by
  have H : IntegrableOn (fun t : ℝ ↦ exp (-(q+(1-1/h))*t)) (Ioi 0) :=
    integrableOn_exp_mul_Ioi (a := -(q+(1-1/h))) (neg_neg_of_pos hq) 0
  refine H.mono' ?_ ?_
  · have hc : ContinuousOn (fun t : ℝ ↦ exp (-q*t)*shapeAverage h t) (Ioi 0) := by
      apply ContinuousOn.congr (f := fun t : ℝ ↦ exp (-q*t)*
        (h*(exp (-(1-1/h)*t)-exp (-t))/t))
      · exact continuous_exp.comp_continuousOn (by fun_prop) |>.mul
          (((by fun_prop : Continuous fun t : ℝ ↦
            h*(exp (-(1-1/h)*t)-exp (-t))).continuousOn).div continuousOn_id
            (fun t ht ↦ ne_of_gt ht))
      · intro t ht
        dsimp only
        rw [averageClosed ht]
    exact hc.aestronglyMeasurable measurableSet_Ioi
  · apply (ae_restrict_iff' measurableSet_Ioi).mpr
    refine ae_of_all _ fun t ht ↦ ?_
    have hA := averageBounds hh ht
    rw [Real.norm_eq_abs,abs_of_nonneg (mul_nonneg (exp_pos _).le hA.1)]
    exact (mul_le_mul_of_nonneg_left hA.2 (exp_pos _).le).trans_eq
      (by rw [← exp_add]; congr 1; ring)

open MeasureTheory in
private theorem averageLaplace {h q : ℝ} (hh : 0 < h) (hq : 0 < q)
    (hA : 0 < q + (1 - 1 / h)) :
    (∫ t in Ioi (0:ℝ), exp (-q*t)*shapeAverage h t) =
      h*log ((q+1)/(q+(1-1/h))) := by
  let f := fun t : ℝ ↦ exp (-t)
  let A := q+(1-1/h)
  let B := q+1
  let F := fun t : ℝ ↦ t⁻¹ • (f (A*t)-f (B*t))
  have he (t : ℝ) (ht : t ∈ Ioi (0:ℝ)) : exp (-q*t)*shapeAverage h t = h*F t := by
    rw [averageClosed ht]
    dsimp [F,f,A,B,smul_eq_mul]
    rw [show -((q+(1-1/h))*t) = -q*t + -(1-1/h)*t by ring,
      show -((q+1)*t) = -q*t + -t by ring,exp_add,exp_add]
    ring
  have hi : IntegrableOn (fun t ↦ h*F t) (Ioi 0) :=
    (averageIntegrable hh hA).congr ((ae_restrict_iff' measurableSet_Ioi).mpr
      (ae_of_all _ he))
  have hi' : IntegrableOn F (Ioi 0) := by
    have H := hi.const_mul h⁻¹
    apply H.congr
    refine ae_of_all _ fun t ↦ ?_
    change h⁻¹*(h*F t) = F t
    rw [← mul_assoc,inv_mul_cancel₀ hh.ne',one_mul]
  have hf : Continuous f := by unfold f; fun_prop
  have h₀ : Tendsto f (𝓝[>] 0) (𝓝 1) := by
    have h := hf.continuousAt.tendsto (x := (0:ℝ))
    exact (show f 0 = 1 by simp [f]) ▸ h.mono_left nhdsWithin_le_nhds
  have hInf : Tendsto f atTop (𝓝 0) := tendsto_exp_atBot.comp tendsto_neg_atTop_atBot
  have hFr := Frullani.integral_Ioi_eq
    (hf.continuousOn.locallyIntegrableOn measurableSet_Ioi) hA
    (show 0 < B by dsimp [B]; positivity) h₀ hInf hi'
  change (∫ t in Ioi (0:ℝ), F t) = log (B/A) • ((1:ℝ)-0) at hFr
  have hInt : (∫ t in Ioi (0:ℝ), exp (-q*t)*shapeAverage h t) =
      ∫ t in Ioi (0:ℝ), h*F t :=
    setIntegral_congr_fun measurableSet_Ioi he
  rw [hInt,integral_const_mul,hFr,sub_zero,smul_eq_mul,mul_one]

open MeasureTheory in
private theorem shapeKernelIntegrable {h q : ℝ} (hh : 0 < h)
    (hq : 0 < q) (hA : 0 < q + (1 - 1 / h)) :
    IntegrableOn (fun t ↦ exp (-q*t)*shapeKernel h t) (Ioi 0) := by
  apply ((studentGammaKernelIntegrable hq).const_mul 2 |>.sub (averageIntegrable hh hA)).congr
  exact ae_of_all _ fun t ↦ by
    change 2*(exp (-q*t)/(1+exp (-t))) - exp (-q*t)*shapeAverage h t =
      exp (-q*t)*shapeKernel h t
    unfold shapeKernel invLogistic
    ring

open MeasureTheory in
private theorem shapeKernelIntegral {h q : ℝ} (hh : 0 < h)
    (hq : 0 < q) (hA : 0 < q + (1 - 1 / h)) :
    (∫ t in Ioi (0:ℝ), exp (-q*t)*shapeKernel h t) =
      2*deriv logKernelConstant q - h*log ((q+1)/(q+(1-1/h))) := by
  have he (t : ℝ) : exp (-q*t)*shapeKernel h t =
      2*(exp (-q*t)/(1+exp (-t))) - exp (-q*t)*shapeAverage h t := by
    unfold shapeKernel invLogistic
    ring
  simp_rw [he]
  rw [integral_sub ((studentGammaKernelIntegrable hq).const_mul 2) (averageIntegrable hh hA),
    integral_const_mul,averageLaplace hh hq hA]
  have hD := ((Student2Half.log_gamma_half_step_derivative hq).sub_const (log π/2)).deriv
  exact congrArg (fun y ↦ 2*y-h*log ((q+1)/(q+(1-1/h)))) hD.symm

open MeasureTheory in
private theorem positiveLaplace {q : ℝ} {K : ℝ → ℝ}
    (hi : IntegrableOn (fun t ↦ exp (-q * t) * K t) (Ioi 0)) (hk : ∀ t > 0, 0 < K t) :
    0 < ∫ t in Ioi (0:ℝ), exp (-q*t)*K t := by
  rw [integral_pos_iff_support_of_nonneg_ae _ hi]
  · have hsub : Ioo (0:ℝ) 1 ⊆ Function.support (fun t ↦ exp (-q*t)*K t) :=
      fun t ht ↦ (mul_pos (exp_pos _) (hk t ht.1)).ne'
    apply lt_of_lt_of_le _ (measure_mono hsub)
    rw [Measure.restrict_apply measurableSet_Ioo,inter_eq_left.mpr
      (Ioo_subset_Ioi_self : Ioo (0:ℝ) 1 ⊆ Ioi 0), Real.volume_Ioo,sub_zero]
    exact ENNReal.ofReal_pos.mpr one_pos
  · apply (ae_restrict_iff' measurableSet_Ioi).mpr
    exact ae_of_all _ fun t ht ↦ (mul_pos (exp_pos _) (hk t ht)).le

open MeasureTheory in
private theorem shapeLaplaceCross {h q v : ℝ} (hh : 0 < h)
    (hq : 0 < q) (hqA : 0 < q + (1 - 1 / h)) (hv : q < v)
    (hs : 0 ≤ ∫ t in Ioi (0:ℝ), exp (-q * t) * shapeKernel h t) :
    0 < ∫ t in Ioi (0:ℝ), exp (-v*t)*shapeKernel h t := by
  let K := shapeKernel h
  have hi := shapeKernelIntegrable hh hq hqA
  have hv' := hq.trans hv
  have hvA : 0 < v+(1-1/h) := hqA.trans (add_lt_add_left hv _)
  have hi' := shapeKernelIntegrable hh hv' hvA
  let S : Set ℝ := {t | 0 < t ∧ 0 < K t}
  have hPrefix (s t : ℝ) (hs : 0 < s) (hst : s < t) (ht : 0 ≤ K t) :
      0 < K s :=
    (mul_nonneg (div_pos hs (hs.trans hst)).le ht).trans_lt (shapeKernelRatio hh hs hst)
  by_cases hne : S.Nonempty
  · by_cases hb : BddAbove S
    · let c := sSup S
      obtain ⟨w,hw⟩ := hne
      have hc : 0 < c := hw.1.trans_le (le_csSup hb hw)
      have hpos (t : ℝ) (ht : t ∈ Ioo 0 c) : 0 < K t := by
        obtain ⟨u,hu,htu⟩ := exists_lt_of_lt_csSup (show S.Nonempty from ⟨w,hw⟩) ht.2
        exact hPrefix t u ht.1 htu hu.2.le
      have hneg (t : ℝ) (ht : t ∈ Ioi c) : K t ≤ 0 := by
        by_contra! hz
        exact ht.not_ge (le_csSup hb (show t ∈ S from ⟨hc.trans ht,hz⟩))
      have hin : IntegrableOn (fun t ↦ exp (-q*t)*(-K t)) (Ioi 0) := by
        have H := hi.neg
        simp_rw [mul_neg]
        exact H
      have hin' : IntegrableOn (fun t ↦ exp (-v*t)*(-K t)) (Ioi 0) := by
        have H := hi'.neg
        simp_rw [mul_neg]
        exact H
      have H := Student2Half.laplace_score_strict_crossing
        (K := fun t ↦ -K t) hc hv
        (fun t ht ↦ neg_lt_zero.mpr (hpos t ht))
        (fun t ht ↦ neg_nonneg.mpr (hneg t ht))
        hin hin' (by simp_rw [mul_neg,integral_neg]; exact neg_nonpos.mpr hs)
      simp_rw [mul_neg,integral_neg] at H
      exact neg_lt_zero.mp H
    · apply positiveLaplace hi'
      intro t ht
      obtain ⟨u,hu,htu⟩ := not_bddAbove_iff.mp hb t
      exact hPrefix t u ht htu hu.2.le
  · have hneg (t : ℝ) (ht : 0 < t) : K t < 0 := by
      by_contra! h
      exact hne ⟨t/2,half_pos ht,hPrefix (t/2) t (half_pos ht) (half_lt_self ht) h⟩
    have hin : IntegrableOn (fun t ↦ exp (-q*t)*(-K t)) (Ioi 0) := by
      simp_rw [mul_neg]
      exact hi.neg
    have H := positiveLaplace hin (fun t ht ↦ neg_pos.mpr (hneg t ht))
    simp_rw [mul_neg,integral_neg] at H
    exact ((neg_pos.mp H).not_ge hs).elim

private theorem thirdMassKernelNegative {t : ℝ} (ht : 0 < t) :
    shapeKernel (1/3) t < 0 := by
  have hD (u : ℝ) (hu : 0 < u) : deriv invLogistic u < 1/2 := by
    rw [(invLogisticDeriv u).deriv]
    apply (div_lt_iff₀ (by positivity)).2
    have hh := sq_pos_of_ne_zero (sub_ne_zero.mpr (exp_lt_one_iff.mpr (neg_neg_of_pos hu)).ne)
    nlinarith only [hh]
  have hc : ContinuousOn invLogistic (Icc 0 t) :=
    fun u _ ↦ (invLogisticDeriv u).continuousAt.continuousWithinAt
  have hd : DifferentiableOn ℝ invLogistic (Ioo 0 t) :=
    fun u _ ↦ (invLogisticDeriv u).differentiableAt.differentiableWithinAt
  obtain ⟨u,hu,hSlope⟩ := exists_deriv_eq_slope invLogistic ht hc hd
  have hh := hD u hu.1
  rw [hSlope,sub_zero] at hh
  have hLog : invLogistic t < 1+t/2 := by
    have h0 : invLogistic 0 = 1 := by norm_num [invLogistic]
    rw [h0] at hh
    have h := (div_lt_iff₀ ht).mp hh
    linarith
  have hA : 1+t/2 ≤ shapeAverage (1/3) t := by
    unfold shapeAverage
    norm_num only [show 1-1/(1/3:ℝ) = -2 by norm_num]
    have hI₁ : IntervalIntegrable (fun v : ℝ ↦ 1+(-t)*v) MeasureTheory.volume (-2) 1 :=
      (by fun_prop : Continuous fun v : ℝ ↦ 1+(-t)*v).intervalIntegrable (-2) 1
    have hI₂ : IntervalIntegrable (fun v : ℝ ↦ exp (-v*t)) MeasureTheory.volume (-2) 1 :=
      (by fun_prop : Continuous fun v : ℝ ↦ exp (-v*t)).intervalIntegrable (-2) 1
    have H := intervalIntegral.integral_mono (by norm_num : (-2:ℝ) ≤ 1) hI₁ hI₂
      (fun v ↦ by
        have H := add_one_le_exp (-v*t)
        convert H using 1
        ring)
    have hID : IntervalIntegrable (fun v : ℝ ↦ v) MeasureTheory.volume (-2) 1 :=
      continuous_id.intervalIntegrable (-2:ℝ) 1
    have hOne : IntervalIntegrable (fun _ : ℝ ↦ (1:ℝ)) MeasureTheory.volume (-2) 1 :=
      intervalIntegrable_const
    have hAdd := intervalIntegral.integral_add hOne (hID.const_mul (-t))
    change (∫ u in (-2:ℝ)..1, 1+(-t)*u) = _ at hAdd
    rw [hAdd,intervalIntegral.integral_const,intervalIntegral.integral_const_mul,integral_id] at H
    norm_num at H
    simp only [neg_mul]
    linarith only [H]
  unfold shapeKernel
  linarith only [hLog,hA]

/-- Optimized mean log likelihood for two absolute residual magnitudes. -/
noncomputable def radialShape (h d q : ℝ) : ℝ :=
  let t := h*(q+1)-1
  logKernelConstant q - log d + (t*log t - (t+1)*log (t+1))/2

private theorem radialShapeCont {q h d : ℝ} (hq : 0 < q) : ContinuousAt (radialShape h d) q := by
  have hc := ((Student2Half.log_gamma_half_step_derivative hq).sub_const
    (log π/2)).continuousAt
  have ht : Continuous (fun q ↦ h*(q+1)-1) := by fun_prop
  have ht' : Continuous (fun q ↦ h*(q+1)-1+1) := by fun_prop
  exact (hc.sub continuousAt_const).add
    (((continuous_mul_log.comp ht).sub (continuous_mul_log.comp ht')).continuousAt.div_const 2)

private theorem radialShapeDerivative {q h d : ℝ} (hq : 0 < q) (hh : 0 < h)
    (ht : 0 < h * (q + 1) - 1) :
    HasDerivAt (radialShape h d)
      (deriv logKernelConstant q - h/2*log ((q+1)/(q+(1-1/h)))) q := by
  have hN := (Student2Half.log_gamma_half_step_derivative hq).sub_const (log π/2)
  have hN' : HasDerivAt logKernelConstant (deriv logKernelConstant q) q :=
    hN.differentiableAt.hasDerivAt
  let t := h*(q+1)-1
  have hd₁ : HasDerivAt (fun q ↦ h*(q+1)-1) h q := by
    have H := (((hasDerivAt_id q).add_const 1).const_mul h).sub_const 1
    rw [mul_one] at H
    exact H
  have hd₂ := hd₁.add_const 1
  have h₁ := (hasDerivAt_mul_log ht.ne').comp q hd₁
  have h₂ := (hasDerivAt_mul_log (show 0 < t+1 by dsimp [t]; linarith).ne').comp q hd₂
  have hForm : (q+1)/(q+(1-1/h)) = (t+1)/t := by
    dsimp [t]
    field_simp
    ring
  convert (hN'.sub_const (log d)).add ((h₁.sub h₂).div_const 2) using 1
  · rfl
  · rw [hForm,log_div (by positivity) ht.ne']
    ring

private theorem radiusShapeExpPos {h q : ℝ} (hh : (1:ℝ) / 3 ≤ h) (hq : 2 < q) :
    0 < h*(q+1)-1 := by
  have hh' : 0 < h := (by norm_num : (0:ℝ) < 1/3).trans_le hh
  nlinarith only [hh,mul_pos hh' (sub_pos.mpr hq)]

private theorem radiusShapeIntegral {h d q : ℝ} (hh : (1:ℝ) / 3 ≤ h) (hq : 2 < q) :
    (∫ t in Ioi (0:ℝ), exp (-q*t)*shapeKernel h t) = 2*deriv (radialShape h d) q := by
  have hh' : 0 < h := (by norm_num : (0:ℝ) < 1/3).trans_le hh
  have hq' : 0 < q := (by norm_num : (0:ℝ) < 2).trans hq
  have hp := radiusShapeExpPos hh hq
  have hA : 0 < q+(1-1/h) := by
    have he : (h*(q+1)-1)/h = q+(1-1/h) := by field_simp; ring
    rw [← he]
    positivity
  rw [shapeKernelIntegral hh' hq' hA,(radialShapeDerivative hq' hh' hp).deriv]
  ring

private theorem radialShapeCross {h d q v : ℝ} (hh : (1:ℝ) / 3 ≤ h)
    (hq : 2 < q) (hv : q < v) (hs : 0 ≤ deriv (radialShape h d) q) :
    0 < deriv (radialShape h d) v := by
  have hp := radiusShapeExpPos hh hq
  have hh' : 0 < h := (by norm_num : (0:ℝ) < 1/3).trans_le hh
  have hA : 0 < q+(1-1/h) := by
    have he : (h*(q+1)-1)/h = q+(1-1/h) := by field_simp; ring
    rw [← he]
    positivity
  have hq' : 0 < q := (by norm_num : (0:ℝ) < 2).trans hq
  have hK : 0 ≤ ∫ t in Ioi (0:ℝ), exp (-q*t)*shapeKernel h t := by
    rw [radiusShapeIntegral (d := d) hh hq]
    positivity
  have H := shapeLaplaceCross hh' hq' hA hv hK
  rw [radiusShapeIntegral (d := d) hh (hq.trans hv)] at H
  linarith

open MeasureTheory in
private theorem radialCriticalDeriv {d q : ℝ} (hq : 2 < q) :
    deriv (radialShape (1/3) d) q < 0 := by
  have hA : 0 < q+(1-1/(1/3:ℝ)) := by norm_num; linarith
  have hq' : 0 < q := by linarith
  have hi := shapeKernelIntegrable (by norm_num : (0:ℝ) < 1/3) hq' hA
  have H : IntegrableOn (fun t ↦ exp (-q*t)*(-shapeKernel (1/3) t)) (Ioi 0) := by
    simp_rw [mul_neg]
    exact hi.neg
  have hs := positiveLaplace H (fun t ht ↦ neg_pos.mpr (thirdMassKernelNegative ht))
  simp_rw [mul_neg,integral_neg] at hs
  rw [radiusShapeIntegral (d := d) (le_refl ((1:ℝ)/3)) hq] at hs
  linarith

private theorem radialEndpoint {h d J : ℝ} (hh : (1:ℝ) / 3 ≤ h)
    (hlim : Tendsto (radialShape h d) atTop (𝓝 J)) :
    (∀ q > 2, radialShape h d q < max (radialShape h d 2) J) ∧
    (h = 1/3 → J < radialShape h d 2 ∧ ∀ q > 2, radialShape h d q < radialShape h d 2) := by
  have hc : ContinuousOn (radialShape h d) (Ici 2) :=
    fun q hq ↦ (radialShapeCont (zero_lt_two.trans_le hq)).continuousWithinAt
  have hLeft {q : ℝ} (hq : 2 < q) (hneg : ∀ t ∈ Ioo 2 q, deriv (radialShape h d) t < 0) :
      radialShape h d q < radialShape h d 2 := by
    have hs : StrictAntiOn (radialShape h d) (Icc 2 q) := by
      apply strictAntiOn_of_deriv_neg (convex_Icc _ _) (hc.mono fun _ ht ↦ ht.1)
      rw [interior_Icc]
      exact hneg
    exact hs ⟨le_rfl,hq.le⟩ ⟨hq.le,le_rfl⟩ hq
  refine ⟨?_,?_⟩
  · intro q hq
    by_cases hDeriv : 0 < deriv (radialShape h d) q
    · have hs : StrictMonoOn (radialShape h d) (Ici q) := by
        apply strictMonoOn_of_deriv_pos (convex_Ici _) (hc.mono fun _ ht ↦ hq.le.trans ht)
        rw [interior_Ici]
        intro t ht
        exact radialShapeCross hh hq ht hDeriv.le
      have hlt : radialShape h d q < radialShape h d (q+1) :=
        hs le_rfl (le_add_of_nonneg_right zero_le_one) (lt_add_one q)
      have hle : radialShape h d (q+1) ≤ J := by
        apply ge_of_tendsto hlim
        filter_upwards [eventually_ge_atTop (q+1)] with t ht
        exact hs.monotoneOn (le_add_of_nonneg_right zero_le_one)
          ((le_add_of_nonneg_right zero_le_one).trans ht) ht
      exact (hlt.trans_le hle).trans_le (le_max_right _ _)
    · have hs : ∀ t ∈ Ioo 2 q, deriv (radialShape h d) t < 0 := by
        intro t ht
        by_contra! ht'
        exact hDeriv (radialShapeCross hh ht.1 ht.2 ht')
      exact (hLeft hq hs).trans_le (le_max_left _ _)
  · intro he
    have hd (q : ℝ) (hq : 2 < q) : deriv (radialShape h d) q < 0 := by
      rw [he]
      exact radialCriticalDeriv hq
    have hlt (q : ℝ) (hq : 2 < q) := hLeft hq (fun t ht ↦ hd t ht.1)
    have hle : J ≤ radialShape h d 3 := by
      have hm : StrictAntiOn (radialShape h d) (Ici 2) :=
        strictAntiOn_of_deriv_neg (convex_Ici _) hc (by rw [interior_Ici]; exact hd)
      apply le_of_tendsto hlim
      filter_upwards [eventually_ge_atTop (3:ℝ)] with t ht
      exact hm.antitoneOn (by norm_num) ((by norm_num : (2:ℝ) ≤ 3).trans ht) ht
    exact ⟨hle.trans_lt (hlt 3 (by norm_num)),hlt⟩

private theorem radialWidth {t d a : ℝ} (ht : 0 < t) (hd : 0 < d) (ha : 0 < a) :
    (-log a-(t+1)/2*log (1+d^2/a^2) ≤
      -log d + (t*log t-(t+1)*log (t+1))/2) ∧
    (a = d*sqrt t → -log a-(t+1)/2*log (1+d^2/a^2) =
      -log d + (t*log t-(t+1)*log (t+1))/2) := by
  let D := a^2+d^2
  let p := a^2/D
  let p₀ := t/(t+1)
  have hD : 0 < D := by dsimp [D]; positivity
  have hp : 0 < p := by dsimp [p]; positivity
  have h1p : 1-p = d^2/D := by dsimp [p,D]; field_simp; ring
  have hp' : 0 < 1-p := by rw [h1p]; positivity
  have hp₀ : 0 < p₀ := by dsimp [p₀]; positivity
  have h1p₀ : 1-p₀ = 1/(t+1) := by dsimp [p₀]; field_simp; ring
  have hp₀' : 0 < 1-p₀ := by rw [h1p₀]; positivity
  have hRep : -log a-(t+1)/2*log (1+d^2/a^2) =
      -log d + (t*log p+log (1-p))/2 := by
    rw [show 1+d^2/a^2 = D/a^2 by dsimp [D]; field_simp,
      log_div hD.ne' (by positivity), log_pow, h1p,
      show log p = log (a^2)-log D from log_div (by positivity) hD.ne',
      log_div (by positivity : d^2 ≠ 0) hD.ne', log_pow,log_pow]
    push_cast
    ring
  have hOpt : t*log p+log (1-p) ≤ t*log p₀+log (1-p₀) := by
    have hL := log_le_sub_one_of_pos (div_pos hp hp₀)
    have hR := log_le_sub_one_of_pos (div_pos hp' hp₀')
    rw [log_div hp.ne' hp₀.ne'] at hL
    rw [log_div hp'.ne' hp₀'.ne'] at hR
    have H := mul_le_mul_of_nonneg_left hL ht.le
    rw [show t*(p/p₀-1) = (t+1)*p-t by dsimp [p₀]; field_simp] at H
    rw [show (1-p)/(1-p₀)-1 = (t+1)*(1-p)-1 by rw [h1p₀]; field_simp] at hR
    linarith only [H,hR]
  have hExact : t*log p₀+log (1-p₀) = t*log t-(t+1)*log (t+1) := by
    rw [h1p₀,show log p₀ = log t-log (t+1) from log_div ht.ne' (by positivity),
      log_div one_ne_zero (by positivity),log_one]
    ring
  rw [hRep]
  refine ⟨by linarith only [hOpt,hExact],?_⟩
  intro h
  have hpEq : p = p₀ := by
    dsimp [p,p₀,D]
    rw [h,mul_pow,sq_sqrt ht.le]
    field_simp
  rw [hpEq,hExact]

private noncomputable def radialScale (h d q : ℝ) : ℝ :=
  d*sqrt ((h*(q+1)-1)/q)

private theorem radialAtCenter {n : ℕ} (x : Fin n → ℝ)
    (hn : 0 < n) (b : ℝ) {d q : ℝ} (hd : 0 < d) (hq : 0 < q)
    (hx : ∀ i, x i ≠ b → (x i - b) ^ 2 = d ^ 2) :
    let h := ((n:ℝ)-TDist.multiplicity x b)/n
    0 < h*(q+1)-1 →
      (∀ s > 0, TDist.logLik x b q s ≤ n*radialShape h d q) ∧
      (0 < radialScale h d q ∧ TDist.logLik x b q (radialScale h d q) = n*radialShape h d q) := by
  dsimp only
  let O := Finset.univ.filter (fun i ↦ x i ≠ b)
  let h := ((n:ℝ)-TDist.multiplicity x b)/n
  let t := h*(q+1)-1
  intro ht
  have ht' : 0 < t := ht
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  have hSplit : (O.card : ℝ) = n-TDist.multiplicity x b := by
    have H : TDist.multiplicity x b + O.card = n := by
      unfold O TDist.multiplicity
      rw [Finset.card_filter_add_card_filter_not]
      simp
    have H' : (TDist.multiplicity x b:ℝ)+(O.card:ℝ) = n := by exact_mod_cast H
    linarith
  have hf (a : ℝ) :
      (∑ i, log (1+((x i-b)/1)^2/a^2)) = (O.card:ℝ)*log (1+d^2/a^2) := by
    rw [← nsmul_eq_mul,← Finset.sum_const]
    change _ = ∑ i ∈ Finset.univ.filter (fun i ↦ x i ≠ b), _
    rw [Finset.sum_filter]
    apply Finset.sum_congr rfl
    intro i _
    by_cases hi : x i = b
    · simp [hi]
    · simp [hi,hx i hi]
  have hCoeff : (q+1)/2*(O.card:ℝ) = n*(t+1)/2 := by
    rw [hSplit]
    dsimp [t,h]
    field_simp
    ring
  have hL (s : ℝ) (hs : 0 < s) :
      TDist.logLik x b q s =
        n*(logKernelConstant q + (-log (s*sqrt q) -
          (t+1)/2*log (1+d^2/(s*sqrt q)^2))) := by
    have H := scaledKernelLogLik x b hq hs one_pos
    dsimp only at H
    rw [div_one (s*sqrt q),hf,log_one,mul_zero,add_zero,← mul_assoc,hCoeff] at H
    linarith only [H]
  have hA {s : ℝ} (hs : 0 < s) := radialWidth ht' hd (mul_pos hs (sqrt_pos.mpr hq))
  have hS : 0 < radialScale h d q := mul_pos hd (sqrt_pos.mpr (div_pos ht' hq))
  have hEq : radialScale h d q * sqrt q = d*sqrt t := by
    unfold radialScale
    rw [sqrt_div ht'.le,mul_assoc,div_mul_cancel₀ _ (sqrt_pos.mpr hq).ne']
  refine ⟨?_,hS,?_⟩
  · intro s hs
    rw [hL s hs]
    have H := mul_le_mul_of_nonneg_left (hA hs).1 hn'.le
    unfold radialShape
    linarith only [H]
  · rw [hL _ hS,(hA hS).2 hEq]
    unfold radialShape
    ring

private theorem radialScaleLimit {h d : ℝ} :
    Tendsto (radialScale h d) atTop (𝓝 (d*sqrt h)) := by
  have hLim : Tendsto (fun q : ℝ ↦ h+(h-1)*q⁻¹) atTop (𝓝 h) := by
    simpa only [mul_zero,add_zero] using
      (tendsto_inv_atTop_zero.const_mul (h-1)).const_add h
  have H := (continuous_sqrt.continuousAt.tendsto.comp hLim).const_mul d
  refine H.congr' ?_
  filter_upwards [eventually_gt_atTop (0:ℝ)] with q hq
  change d*sqrt (h+(h-1)*q⁻¹) = d*sqrt ((h*(q+1)-1)/q)
  rw [show h+(h-1)*q⁻¹ = (h*(q+1)-1)/q by field_simp; ring]

/-- Reflection about the middle of three equally spaced support levels. -/
def ThreeLevels {n : ℕ} (x : Fin n → ℝ) (b d : ℝ) : Prop :=
  0 < d ∧
  (∃ e : Equiv.Perm (Fin n), ∀ i, x (e i)-b = -(x i-b)) ∧
  ∀ i, x i = b ∨ x i = b-d ∨ x i = b+d

set_option maxHeartbeats 2000000 in
-- The proof joins the profile limit, scale optimum and three mass branches.
private theorem threeLevelEscape {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    {b d : ℝ} (hData : ThreeLevels x b d) :
    let L := value x
    let D := chart univ 2 false
    let h := ((n:ℝ)-TDist.multiplicity x b)/n
    let C := exp (TDist.collapseLogValue x b 2)
    let T := exp ((n:ℝ)*radialShape h d 2)
    let N := normalPeak x
    (h < 1/3 → ¬ BddAbove (L '' D)) ∧
    (h = 1/3 → N < C ∧ IsLUB (L '' D) C ∧ ∀ p ∈ D, L p < C) ∧
    (1/3 < h → sSup (twoFace x) = T ∧
      IsLUB (L '' D) (max N T) ∧ ∀ p ∈ D, L p < max N T) := by
  obtain ⟨hd,⟨e,he⟩,hSupp⟩ := hData
  let h := ((n:ℝ)-TDist.multiplicity x b)/n
  let L := value x
  let D := chart univ 2 false
  let C := exp (TDist.collapseLogValue x b 2)
  let T := exp ((n:ℝ)*radialShape h d 2)
  let N := normalPeak x
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  have hE (q : ℝ) : TDist.exponent x b q = n*(h*(q+1)-1) := by
    unfold TDist.exponent h
    field_simp
    ring
  have hw (i : Fin n) (hi : x i ≠ b) : (x i-b)^2 = d^2 := by
    rcases (hSupp i).resolve_left hi with h | h <;> rw [h] <;> ring
  have shared (hh : (1:ℝ)/3 ≤ h) :
      let J := log N / n
      0 < N ∧ exp ((n:ℝ)*J) = N ∧
      Tendsto (radialShape h d) atTop (𝓝 J) ∧
      (∀ q ≥ 2, 0 < h*(q+1)-1 → ∃ s > 0,
        TDist.likelihood x b q s = exp (n*radialShape h d q) ∧
        ∀ m a, 0 < a → TDist.likelihood x m q a ≤ exp (n*radialShape h d q)) := by
    let J := log N / n
    have hh' : 0 < h := (by norm_num : (0:ℝ) < 1/3).trans_le hh
    have hMode (q : ℝ) (hq : 2 ≤ q) (ht : 0 < h*(q+1)-1) :
        ∃ s > 0, TDist.likelihood x b q s = exp (n*radialShape h d q) ∧
          ∀ m a, 0 < a → TDist.likelihood x m q a ≤ exp (n*radialShape h d q) := by
      have hq₀ := zero_lt_two.trans_le hq
      have hEx (m : ℝ) : 0 < TDist.exponent x m q := by
        by_cases hm : m = b
        · rw [hm,hE]
          exact mul_pos hn' ht
        · have hk : (2:ℝ)*TDist.multiplicity x m ≤ n := by
            exact_mod_cast reflectedNoncenterMass x he hm
          have hp : 0 < (n:ℝ)-TDist.multiplicity x m := by linarith
          have hP := mul_pos (show 0 < q-1 by linarith) hp
          unfold TDist.exponent
          nlinarith only [hk,hP]
      obtain ⟨s,hs,hS⟩ := symmetricCenterMax x hn (show 1 < q by linarith) he hEx
      obtain ⟨hL,hOpt,hVal⟩ := radialAtCenter x hn b hd hq₀ hw ht
      refine ⟨radialScale h d q,hOpt,congrArg exp hVal,?_⟩
      intro m a ha
      exact exp_le_exp.mpr ((hS m a ha).trans (hL s hs))
    have hN₀ : 0 < N := Finset.prod_pos fun _ _ ↦ exp_pos _
    have hJ : (n:ℝ)*J = log N := by dsimp [J]; field_simp
    refine ⟨hN₀,by rw [hJ,exp_log hN₀],?_,hMode⟩
    have hm := reflectedMean x hn he
    have hR : Normal.residual x b = d^2*((n:ℝ)-TDist.multiplicity x b) := by
      let O := Finset.univ.filter (fun i ↦ x i ≠ b)
      have hO : (O.card : ℝ) = n - TDist.multiplicity x b := by
        have H : TDist.multiplicity x b + O.card = n := by
          unfold O TDist.multiplicity
          rw [Finset.card_filter_add_card_filter_not]
          simp
        have H' : (TDist.multiplicity x b : ℝ)+(O.card : ℝ)=n := by exact_mod_cast H
        linarith
      rw [← hO,mul_comm (d^2),← nsmul_eq_mul,← Finset.sum_const]
      unfold Normal.residual O
      rw [Finset.sum_filter]
      apply Finset.sum_congr rfl
      intro i _
      by_cases hi : x i = b <;> simp [hi,hw]
    have hsd : Normal.sd x b = d*sqrt h := by
      unfold Normal.sd
      rw [hR,mul_div_assoc]
      change sqrt (d^2*h) = _
      rw [sqrt_mul (sq_nonneg d),sqrt_sq hd.le]
    have hNormal := Student2Normal.moving_normal_face x
      (mul_pos hd (sqrt_pos.mpr hh')) (m := fun _ : ℝ ↦ b) (v := id)
      tendsto_const_nhds radialScaleLimit tendsto_id
    have hNormal' : Tendsto (fun q ↦ TDist.likelihood x b q (radialScale h d q)) atTop (𝓝 N) := by
      unfold N normalPeak
      rw [hm,hsd]
      exact hNormal
    have hExp : Tendsto (fun q ↦ exp ((n:ℝ)*radialShape h d q)) atTop (𝓝 N) := by
      refine hNormal'.congr' ?_
      filter_upwards [eventually_gt_atTop (2:ℝ)] with q hq
      exact congrArg exp (radialAtCenter x hn b hd (zero_lt_two.trans hq) hw
        (radiusShapeExpPos hh hq)).2.2
    have H := (hExp.log hN₀.ne').div_const (n:ℝ)
    refine H.congr' (.of_forall fun q ↦ ?_)
    rw [log_exp,mul_div_cancel_left₀ _ hn'.ne']
  refine ⟨?_,?_,?_⟩
  · intro hsmall
    have hexp : TDist.exponent x b 2 < 0 := by
      rw [hE]
      exact mul_neg_of_pos_of_neg hn' (by linarith)
    have hk : (2:ℝ)*n < 3*TDist.multiplicity x b := by
      unfold TDist.exponent at hexp
      linarith
    obtain ⟨q,hq,ht⟩ := StudentFaces.std_supercritical_atom x b (by exact_mod_cast hk)
    rintro ⟨A,hA⟩
    obtain ⟨s,hs,hlarge⟩ := ((show ∀ᶠ s : ℝ in 𝓝[>] 0, 0 < s from
      self_mem_nhdsWithin).and (ht.eventually_gt_atTop A)).exists
    exact hlarge.not_ge (hA ⟨(b,s,q),⟨mem_univ _,hs,hq⟩,rfl⟩)
  · intro heq
    change h = 1/3 at heq
    obtain ⟨hN₀,hN,hInf,hMode⟩ := shared (heq.ge)
    have e : TDist.exponent x b 2 = 0 := by rw [hE,heq]; norm_num
    have hC : TDist.collapseLogValue x b 2 = n*radialShape h d 2 := by
      let O := Finset.univ.filter (fun i ↦ x i ≠ b)
      have H : TDist.multiplicity x b + O.card = n := by
        unfold TDist.multiplicity O
        rw [Finset.card_filter_add_card_filter_not]
        simp
      have H' : (TDist.multiplicity x b:ℝ)+(O.card:ℝ)=n := by exact_mod_cast H
      have hO : (3:ℝ)*(O.card:ℝ) = n := by
        unfold TDist.exponent at e
        linarith
      have hS : ∑ i ∈ O, log ((x i-b)^2) = (O.card:ℝ)*log (d^2) := by
        rw [← nsmul_eq_mul,← Finset.sum_const]
        apply Finset.sum_congr rfl
        intro i hi
        rw [hw i (Finset.mem_filter.mp hi).2]
      have hA : logKernelConstant 2 = TDist.logNormalizer 2 + log 2/2 := by
        unfold logKernelConstant TDist.logNormalizer
        rw [log_mul two_ne_zero pi_pos.ne']
        ring
      unfold TDist.collapseLogValue radialShape
      change (n:ℝ)*TDist.logNormalizer 2 + (2+1)/2*
        (((n:ℝ)-TDist.multiplicity x b)*log 2-∑ i ∈ O,log ((x i-b)^2)) = _
      rw [hS,log_pow,heq,hA]
      norm_num
      linarith only [congrArg (fun v : ℝ ↦ v*log d) hO,
        congrArg (fun v : ℝ ↦ v*log 2) hO,congrArg (fun v : ℝ ↦ v*log 2) H']
    have hJ := (radialEndpoint heq.ge hInf).2 heq
    have hlt (p : ℝ × ℝ × ℝ) (hp : p ∈ D) : L p < C := by
      obtain ⟨s,hs,hv,hB⟩ := hMode p.2.2 hp.2.2.le (radiusShapeExpPos heq.ge hp.2.2)
      exact (hB p.1 p.2.1 hp.2.1).trans_lt (exp_lt_exp.mpr
        (by rw [hC]; exact mul_lt_mul_of_pos_left (hJ.2 _ hp.2.2) hn'))
    refine ⟨?_,⟨?_,?_⟩,hlt⟩
    · change N < exp (TDist.collapseLogValue x b 2)
      rw [← hN,hC]
      exact exp_lt_exp.mpr (mul_lt_mul_of_pos_left hJ.1 hn')
    · rintro _ ⟨p,hp,rfl⟩
      exact (hlt p hp).le
    · intro A hA
      exact reachesCollapse x (by norm_num) (mem_univ b) e hA
  · intro hstrict
    obtain ⟨hN₀,hN,hInf,hMode⟩ := shared hstrict.le
    have ht : 0 < h*(2+1)-1 := by linarith
    obtain ⟨s,hs,hsT,hT⟩ := hMode 2 le_rfl ht
    have hEpos (m : ℝ) : 0 < TDist.exponent x m 2 := by
      by_cases hm : m = b
      · rw [hm,hE]
        exact mul_pos hn' ht
      · have H : (2:ℝ)*TDist.multiplicity x m ≤ n := by
          exact_mod_cast reflectedNoncenterMass x he hm
        unfold TDist.exponent
        linarith
    have hTwo : IsLUB (twoFace x) T := by
      refine ⟨?_,fun A hA ↦ hA (.inl ⟨b,s,hs,hsT.symm⟩)⟩
      rintro _ (⟨m,a,ha,rfl⟩ | ⟨m,hm,_⟩)
      · exact hT m a ha
      · exact ((hEpos m).ne' hm).elim
    have hEnds := (radialEndpoint hstrict.le hInf).1
    have hlt (p : ℝ × ℝ × ℝ) (hp : p ∈ D) : L p < max N T := by
      obtain ⟨s,hs,hv,hB⟩ := hMode p.2.2 hp.2.2.le (radiusShapeExpPos hstrict.le hp.2.2)
      have hEnd := hEnds p.2.2 hp.2.2
      rcases le_total (radialShape h d 2) (log N/n) with h₁ | h₂
      · rw [max_eq_right h₁] at hEnd
        exact (hB p.1 p.2.1 hp.2.1).trans_lt
          ((exp_lt_exp.mpr (mul_lt_mul_of_pos_left hEnd hn')).trans_le
            (by rw [hN]; exact le_max_left N T))
      · rw [max_eq_left h₂] at hEnd
        exact (hB p.1 p.2.1 hp.2.1).trans_lt
          ((exp_lt_exp.mpr (mul_lt_mul_of_pos_left hEnd hn')).trans_le (le_max_right N T))
    refine ⟨hTwo.csSup_eq ⟨_,.inl ⟨b,s,hs,rfl⟩⟩,⟨?_,?_⟩,hlt⟩
    · rintro _ ⟨p,hp,rfl⟩
      exact (hlt p hp).le
    · intro A hA
      have hsN := (jointNormalPeak x hn (massNonconstant x hn 2 (fun m ↦ (hEpos m).le))).1
      exact max_le (reachesNormal x (mem_univ _) hsN hA)
        (by rw [← hsT]; exact reachesTwo x (mem_univ _) hs hA)

set_option maxHeartbeats 1300000 in
-- The statement joins the boundary classification and the three sample screens.
/-- All-free standard Student escape exhaustion and the exact face
comparison in the bounded regime. Strict mass yields a positive-scale
Student-two optimum. At critical mass every positive scale at df two
loses strictly to collapse. -/
theorem std_all_free_failure {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) :
    let D := chart univ 2 false
    let L := value x
    let E := fun b ↦ TDist.exponent x b 2
    let B := max (normalPeak x) (sSup (twoFace x))
    ((¬ BddAbove (L '' D)) ↔ ∃ b, E b < 0) ∧
    (∀ b, E b < 0 → ∃ q > 2, Tendsto (TDist.likelihood x b q) (𝓝[>] 0) atTop) ∧
    ((∀ b, 0 < E b) →
      ∃ b s, 0 < s ∧ TDist.likelihood x b 2 s = sSup (twoFace x)) ∧
    (∀ b, E b = 0 →
      sSup (twoFace x) = exp (TDist.collapseLogValue x b 2) ∧
      (∀ m s, 0 < s → TDist.likelihood x m 2 s < sSup (twoFace x)) ∧
      Tendsto (fun t : ℝ ↦ TDist.likelihood x b (2+t) t) (𝓝[>] 0)
        (𝓝 (sSup (twoFace x)))) ∧
    ((∀ b, 0 ≤ E b) →
      ((¬ ∃ p ∈ D, IsMaxOn L D p) ↔ IsLUB (L '' D) B ∧ ∀ p ∈ D, L p < B) ∧
      (∀ p : ℕ → ℝ × ℝ × ℝ, (∀ j, p j ∈ D) → Escapes D p →
        ∀ A > 0, IsLUB (L '' D) A → Tendsto (L ∘ p) atTop (𝓝 A) →
          WinningExit x univ 2 false p A ∧
          (∀ b s, 0 < s → (∏ i, TDist.normalDensity b s (x i)) = A →
            (b,s) = (Normal.mean x,Normal.sd x (Normal.mean x))) ∧
          (∀ b s, 0 < s → TDist.likelihood x b 2 s = A → ∀ m, 0 < E m))) ∧
    (∀ p : ℕ → ℝ × ℝ × ℝ, (∀ j, p j ∈ D) → Tendsto (L ∘ p) atTop atTop →
      DivergentExit x univ 2 p) ∧
    (NormalScreen x → IsLUB (L '' D) (normalPeak x) ∧
      (∀ p ∈ D, L p < normalPeak x) ∧
      (∀ b, E b = 0 → exp (TDist.collapseLogValue x b 2) < normalPeak x) ∧
      (∀ b s, 0 < s → TDist.likelihood x b 2 s < normalPeak x)) ∧
    (∀ b, DistantScreen x 2 b →
      IsLUB (L '' D) (exp (TDist.collapseLogValue x b 2)) ∧
        (∀ p ∈ D, L p < exp (TDist.collapseLogValue x b 2)) ∧
        (∀ m s, 0 < s → (∏ i, TDist.normalDensity m s (x i)) <
          exp (TDist.collapseLogValue x b 2))) ∧
    (∀ b d, ThreeLevels x b d →
      let h := ((n:ℝ)-TDist.multiplicity x b)/n
      let C := exp (TDist.collapseLogValue x b 2)
      let T := exp ((n:ℝ)*radialShape h d 2)
      let N := normalPeak x
      (h < 1/3 → ¬ BddAbove (L '' D)) ∧
      (h = 1/3 → N < C ∧ IsLUB (L '' D) C ∧ ∀ p ∈ D, L p < C) ∧
      (1/3 < h → sSup (twoFace x) = T ∧
        IsLUB (L '' D) (max N T) ∧ ∀ p ∈ D, L p < max N T)) := by
  dsimp only
  let D := chart univ 2 false
  let L := value x
  let D' := {p : ℝ × ℝ × ℝ | 0 < p.2.1 ∧ 2 < p.2.2}
  have hD : D = D' := by ext p; simp [D,D',chart]
  have H := Student2Free.std_all_free_failure x hn
  dsimp only at H
  refine ⟨?_,?_,?_,?_,?_,?_,?_,?_,?_⟩
  · change (¬ BddAbove (L '' D)) ↔ _
    rw [hD]
    exact H.1
  · intro b he
    apply StudentFaces.std_supercritical_atom x b
    have h : (2:ℝ)*n < 3*TDist.multiplicity x b := by
      unfold TDist.exponent at he
      linarith
    exact_mod_cast h
  · intro he
    obtain ⟨p,hp,hm⟩ := StudentHeldShape.lst_strict_atoms_attain x hn
      (by norm_num : (0:ℝ) < 2) (fun i ↦ he (x i))
    have hval : TDist.likelihood x p.1 2 p.2 ∈ twoFace x := .inl ⟨_,_,hp.2,rfl⟩
    have hL : IsLUB (twoFace x) (TDist.likelihood x p.1 2 p.2) := by
      refine ⟨?_,fun _ h ↦ h hval⟩
      rintro _ (⟨b,s,hs,rfl⟩ | ⟨b,hb,_⟩)
      · exact exp_le_exp.mpr (hm (show (b,s) ∈ univ ×ˢ Ioi 0 from ⟨mem_univ _,hs⟩))
      · exact ((he b).ne' hb).elim
    exact ⟨p.1,p.2,hp.2,(hL.csSup_eq ⟨_,hval⟩).symm⟩
  · intro b hb
    have hc (m : ℝ) (hm : TDist.exponent x m 2 = 0) :
        exp (TDist.collapseLogValue x m 2) = exp (TDist.collapseLogValue x b 2) := by
      have H₁ := (StudentFaces.lst_critical_joint x hn (by norm_num : (1:ℝ) < 2) hm).1
      have H₂ := (StudentFaces.lst_critical_joint x hn (by norm_num : (1:ℝ) < 2) hb).1
      exact H₁.unique H₂
    have hstrict := (StudentFaces.lst_critical_joint x hn (by norm_num : (1:ℝ) < 2) hb).2
    have hmem : exp (TDist.collapseLogValue x b 2) ∈ twoFace x := .inr ⟨b,hb,rfl⟩
    have h : IsLUB (twoFace x) (exp (TDist.collapseLogValue x b 2)) := by
      refine ⟨?_,fun _ h ↦ h hmem⟩
      rintro _ (⟨m,s,hs,rfl⟩ | ⟨m,hm,rfl⟩)
      · exact (hstrict m s hs).le
      · exact (hc m hm).le
    have hEq := h.csSup_eq ⟨_,hmem⟩
    exact ⟨hEq, by simpa only [hEq] using hstrict,
      by simpa only [hEq] using criticalPath x b (by norm_num : (0:ℝ) < 2) hb⟩
  · intro he
    have hfaces := (stdFaceLUB x hn he).1
    have hOld := H.2 he
    have hEq := hOld.1.unique hfaces
    refine ⟨?_,?_⟩
    · change ((¬ ∃ p ∈ D, IsMaxOn L D p) ↔ IsLUB (L '' D) _ ∧ ∀ p ∈ D, L p < _)
      rw [hD]
      rw [← hEq]
      exact hOld.2
    · intro p hp hesc A hA hSup hlim
      have hx := massNonconstant x hn 2 he
      obtain ⟨hs,hN⟩ := jointNormalPeak x hn hx
      refine ⟨winningExit x hn isClosed_univ (by norm_num) p hp (fun b _ ↦ he b)
        (fun b _ hb ↦ reachesCollapse x (by norm_num) (mem_univ b) hb hSup.1) hA hlim hesc,
        ?_,?_⟩
      · intro b s hs' hEq
        exact (hN b s hs').2.mp ((hN b s hs').1.antisymm
          (hEq ▸ reachesNormal x (mem_univ (Normal.mean x)) hs hSup.1))
      · intro b s hs' hEq m
        by_contra! h
        have hc : TDist.exponent x m 2 = 0 := h.antisymm (he m)
        have ht := (StudentFaces.lst_critical_joint x hn (by norm_num : (1:ℝ) < 2) hc).2 b s hs'
        exact ht.not_ge (hEq ▸ reachesCollapse x (by norm_num) (mem_univ m) hc hSup.1)
  · intro p hp h
    exact divergentExit x hn isClosed_univ (by norm_num) p hp h
  · exact symmetricNormalEscape x hn (r := 2) (by norm_num) false
  · intro b h
    exact distantEscape x hn (r := 2) (.inr rfl) false h
  · intro b d h
    exact threeLevelEscape x hn h


/-- The collapse part of the excluded Cauchy boundary. The zero entry
permits the same maximum when there are no critical atoms. -/
def cauchyCollapseFace {n : ℕ} (x : Fin n → ℝ) : Set ℝ :=
  {y | y = 0 ∨ ∃ b, TDist.exponent x b 1 = 0 ∧ y = exp (TDist.collapseLogValue x b 1)}

set_option maxHeartbeats 1000000 in
-- The statement combines the excluded face comparisons and both sample screens.
/-- All-free ordinary Student escape exhaustion. The Cauchy floor is
feasible at positive scale. Every bounded winning escape has a Gaussian
or critical Cauchy-collapse subsequence. -/
theorem lst_all_free_failure {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) :
    let D := chart univ 1 true
    let L := value x
    let E := fun b ↦ TDist.exponent x b 1
    let B := max (normalPeak x) (sSup (cauchyCollapseFace x))
    ((¬ BddAbove (L '' D)) ↔ ∃ b, n < 2 * TDist.multiplicity x b) ∧
    (∀ b, E b < 0 → Tendsto (TDist.likelihood x b 1) (𝓝[>] 0) atTop) ∧
    (∀ b, E b = 0 →
      Tendsto (fun t : ℝ ↦ TDist.likelihood x b (1+t) t) (𝓝[>] 0)
        (𝓝 (exp (TDist.collapseLogValue x b 1)))) ∧
    ((∀ b, 0 ≤ E b) →
      ((¬ ∃ p ∈ D, IsMaxOn L D p) ↔ IsLUB (L '' D) B ∧ ∀ p ∈ D, L p < B) ∧
      (∀ p : ℕ → ℝ × ℝ × ℝ, (∀ j, p j ∈ D) → Escapes D p →
        ∀ A > 0, IsLUB (L '' D) A → Tendsto (L ∘ p) atTop (𝓝 A) →
          WinningExit x univ 1 true p A ∧
          (∀ b s, 0 < s → (∏ i, TDist.normalDensity b s (x i)) = A →
            (b,s) = (Normal.mean x,Normal.sd x (Normal.mean x))))) ∧
    (∀ p : ℕ → ℝ × ℝ × ℝ, (∀ j, p j ∈ D) → Tendsto (L ∘ p) atTop atTop →
      DivergentExit x univ 1 p) ∧
    (NormalScreen x → IsLUB (L '' D) (normalPeak x) ∧
      (∀ p ∈ D, L p < normalPeak x) ∧
      (∀ b, E b = 0 → exp (TDist.collapseLogValue x b 1) < normalPeak x) ∧
      (∀ b s, 0 < s → TDist.likelihood x b 1 s < normalPeak x)) ∧
    (∀ b, DistantScreen x 1 b →
      IsLUB (L '' D) (exp (TDist.collapseLogValue x b 1)) ∧
        (∀ p ∈ D, L p < exp (TDist.collapseLogValue x b 1)) ∧
        (∀ m s, 0 < s → (∏ i, TDist.normalDensity m s (x i)) <
          exp (TDist.collapseLogValue x b 1))) := by
  dsimp only
  let D := chart univ 1 true
  let L := value x
  let D' := {p : ℝ × ℝ × ℝ | 0 < p.2.1 ∧ 1 ≤ p.2.2}
  have hD : D = D' := by ext p; simp [D,D',chart]
  have H := Student2Free.lst_all_free_decision x hn
  dsimp only at H
  refine ⟨?_,?_,?_,?_,?_,?_,?_⟩
  · change (¬ BddAbove (L '' D)) ↔ _
    rw [hD]
    exact H.1
  · intro b hb
    exact TDist.collapse_unbounded x b one_pos hb
  · intro b hb
    exact criticalPath x b one_pos hb
  · intro he
    have hOld := H.2.2 (fun b ↦ (exponent_one x b).mp (he b))
    have hx := massNonconstant x hn 1 he
    obtain ⟨hs,hN⟩ := jointNormalPeak x hn hx
    let F : Set ℝ := {y | (∃ b s, 0 < s ∧ y = ∏ i, TDist.normalDensity b s (x i)) ∨
      ∃ b, TDist.exponent x b 1 = 0 ∧ y = exp (TDist.collapseLogValue x b 1)}
    have hF : IsLUB F (sSup F) := hOld.1
    have hNmem : normalPeak x ∈ F := .inl ⟨_,_,hs,rfl⟩
    have hN₀ : 0 < normalPeak x := Finset.prod_pos fun _ _ ↦ exp_pos _
    have hC : IsLUB (cauchyCollapseFace x) (sSup (cauchyCollapseFace x)) :=
      isLUB_csSup ⟨0,.inl rfl⟩ ⟨sSup F,by
        rintro _ (rfl | hy)
        · exact hN₀.le.trans (hF.1 hNmem)
        · exact hF.1 (show _ ∈ F from .inr hy)⟩
    have hf : IsLUB F (max (normalPeak x) (sSup (cauchyCollapseFace x))) := by
      refine ⟨?_,?_⟩
      · rintro _ (⟨b,s,hs,rfl⟩ | hy)
        · exact ((hN b s hs).1).trans (le_max_left _ _)
        · exact (hC.1 (.inr hy)).trans (le_max_right _ _)
      · intro A hA
        refine max_le (hA hNmem) (hC.2 ?_)
        rintro _ (rfl | hy)
        · exact hN₀.le.trans (hA hNmem)
        · exact hA (.inr hy)
    have hEq := hF.unique hf
    refine ⟨?_,?_⟩
    · change ((¬ ∃ p ∈ D, IsMaxOn L D p) ↔ IsLUB (L '' D) _ ∧ ∀ p ∈ D, L p < _)
      rw [hD,← hEq]
      exact hOld.2
    · intro p hp hesc A hA hSup hlim
      refine ⟨winningExit x hn isClosed_univ le_rfl p hp (fun b _ ↦ he b)
        (fun b _ hb ↦ reachesCollapse x one_pos (mem_univ b) hb hSup.1) hA hlim hesc,?_⟩
      intro b s hs' hEq
      exact (hN b s hs').2.mp ((hN b s hs').1.antisymm
        (hEq ▸ reachesNormal x (mem_univ (Normal.mean x)) hs hSup.1))
  · intro p hp h
    exact divergentExit x hn isClosed_univ le_rfl p hp h
  · exact symmetricNormalEscape x hn (r := 1) (by norm_num) true
  · intro b h
    exact distantEscape x hn (r := 1) (.inl rfl) true h


private theorem stdWitness {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    (hmass : ∀ b, 0 ≤ TDist.exponent x b 2)
    {p : ℝ × ℝ × ℝ} (hp : p ∈ chart univ 2 false)
    (hN : normalPeak x ≤ value x p) (hT : sSup (twoFace x) ≤ value x p) :
    ∃ p ∈ chart univ 2 false, IsMaxOn (value x) (chart univ 2 false) p := by
  by_contra h
  have H := ((std_all_free_failure x hn).2.2.2.2.1 hmass).1.mp h
  exact (H.2 p hp).not_ge (max_le hN hT)

private noncomputable def stdExample : Fin 14 → ℝ :=
  ![-1,-1,-3/16,-3/16,-3/16,-3/16,-3/16,3/16,3/16,3/16,3/16,3/16,1,1]

private theorem logInterval (k : ℤ) {t q : ℝ} (ht : |t| < 1) (hq : q = 2 ^ k * (1 - t)) :
    |log q - ((k : ℝ)*log 2 - ∑ i ∈ Finset.range 12, t^(i+1)/(i+1))| ≤
      |t|^13/(1-|t|) := by
  rw [hq,log_mul (by positivity) (sub_pos.mpr ((abs_lt.mp ht).2)).ne',log_zpow]
  convert abs_log_sub_add_sum_range_le ht 12 using 2
  ring

private theorem stdExampleFourteenBounds :
    let V : ℝ := 557/1792
    let U : ℝ := -7*log (2*π) - 14/18 - 7*log (49/45) - 14*log (9/25) -
      (35/2)*log (1277/1152) - 7*log (331/81)
    (-7*log (2*π*V)-7 < U) ∧
      21*log 2-7*log 7-15*log (65/56)-6*log (39/7) < U := by
  dsimp only
  have hV := abs_le.mp (logInterval (-2) (t := 1-557/448) (q := 557/1792)
    (by norm_num) (by norm_num))
  have hA := abs_le.mp (logInterval 0 (t := 1-49/45) (q := 49/45)
    (by norm_num) (by norm_num))
  have hS := abs_le.mp (logInterval (-1) (t := 7/25) (q := 9/25)
    (by norm_num) (by norm_num))
  have hR := abs_le.mp (logInterval 0 (t := 1-1277/1152) (q := 1277/1152)
    (by norm_num) (by norm_num))
  have hQ := abs_le.mp (logInterval 2 (t := 1-331/324) (q := 331/81)
    (by norm_num) (by norm_num))
  have hP := abs_le.mp (logInterval 3 (t := 1-0.7854) (q := 6.2832)
    (by norm_num) (by norm_num))
  have h7 := abs_le.mp (logInterval 3 (t := 1/8) (q := 7)
    (by norm_num) (by norm_num))
  have hU := abs_le.mp (logInterval 0 (t := 1-65/56) (q := 65/56)
    (by norm_num) (by norm_num))
  have hT := abs_le.mp (logInterval 3 (t := 1-39/56) (q := 39/7)
    (by norm_num) (by norm_num))
  norm_num [Finset.sum_range_succ] at hV hA hS hR hQ hP h7 hU hT
  have hPi : log (2*π) ≤ log 6.2832 := log_le_log (by positivity) (by linarith [pi_lt_d4])
  constructor
  · rw [log_mul (by positivity) (by norm_num : (557:ℝ)/1792 ≠ 0)]
    linarith only [hV.1,hA.2,hS.2,hR.2,hQ.2,log_two_gt_d9,log_two_lt_d9]
  · linarith only [hA.2,hS.2,hR.2,hQ.2,hP.2,hPi,h7.1,hU.1,hT.1,
      log_two_gt_d9,log_two_lt_d9]

private theorem stdExampleMass (b : ℝ) : TDist.multiplicity stdExample b ≤ 7 := by
  classical
  let S : Finset (Fin 14) := {0,1,2,3,4,5,6}
  let T : Finset (Fin 14) := {7,8,9,10,11,12,13}
  let U := if b < 0 then S else T
  have hU : U.card = 7 := by
    by_cases hb : b < 0 <;> simp only [U,hb,ite_true,ite_false] <;> decide
  rw [← hU]
  apply Finset.card_le_card
  intro i hi
  have hx : stdExample i = b := (Finset.mem_filter.mp hi).2
  by_cases hb : b < 0
  · rw [show U = S by simp [U,hb]]
    fin_cases i <;> (first | decide | norm_num [stdExample] at hx; linarith)
  · rw [show U = T by simp [U,hb]]
    fin_cases i <;> (first | decide | norm_num [stdExample] at hx; linarith)

set_option maxHeartbeats 1700000 in
-- The finite sample and the normalizer enclosure require exact rational expansions.
private theorem stdExampleFits :
    fourth stdExample < 3*(14 : ℝ) ∧
    ∃ p ∈ chart univ 2 false, IsMaxOn (value stdExample) (chart univ 2 false) p := by
  let x := stdExample
  let V : ℝ := 557/1792
  let s := sqrt (7/64 : ℝ)
  have hm : Normal.mean x = 0 := by norm_num [x,stdExample,Normal.mean,Fin.sum_univ_succ]
  have hV : Normal.residual x 0 / (14 : ℝ) = V := by
    norm_num [x,stdExample,V,Normal.residual,Fin.sum_univ_succ]
  have hV₀ : 0 < V := by norm_num [V]
  have ha : Normal.sd x 0 = sqrt V := by
    change sqrt (Normal.residual x 0 / (14:ℝ)) = _
    rw [hV]
  have hs : 0 < s := sqrt_pos.mpr (by norm_num)
  have hsV : 0 < sqrt V := sqrt_pos.mpr hV₀
  have hsq : s^2 = 7/64 := sq_sqrt (by norm_num)
  have hsqV := sq_sqrt hV₀.le
  have h4 : (sqrt V)^4 = V^2 := by calc
    _ = ((sqrt V)^2)^2 := by ring
    _ = _ := by rw [hsqV]
  have hmass (b : ℝ) : 0 < TDist.exponent x b 2 := by
    have H := stdExampleMass b
    have h : (TDist.multiplicity x b : ℝ) ≤ 7 := by exact_mod_cast H
    unfold TDist.exponent
    norm_num
    linarith
  refine ⟨?_,?_⟩
  · unfold fourth
    rw [hm,ha]
    simp only [sub_zero,div_pow,← Finset.sum_div,h4]
    norm_num [x,stdExample,V,Fin.sum_univ_succ]
  have hx : ∃ i, x i ≠ 0 := ⟨0,by norm_num [x,stdExample]⟩
  have hr : TDist.scaleScore x 0 2 s = 0 := by
    norm_num [TDist.scaleScore,hsq,x,stdExample,Fin.sum_univ_succ]
  have hM (m a : ℝ) : TDist.logLik x (-m) 2 a = TDist.logLik x m 2 a := by
    have hr (i : Fin 14) : x (Fin.revPerm i) = -x i := by
      fin_cases i <;> norm_num [x,stdExample,Fin.revPerm,Fin.rev]
    unfold TDist.logLik
    rw [← Equiv.sum_comp Fin.revPerm]
    apply Finset.sum_congr rfl
    intro i _
    rw [hr,show (-x i - -m)^2 = (x i-m)^2 by ring]
  obtain ⟨p,hp,hpmax⟩ := StudentHeldShape.lst_strict_atoms_attain x (by decide)
    (by norm_num : (0:ℝ) < 2) (fun i ↦ hmass (x i))
  have hRef : IsMaxOn (fun z : ℝ × ℝ ↦ TDist.logLik x z.1 2 z.2)
      (univ ×ˢ Ioi 0) (-p.1,p.2) := by
    intro z hz
    change TDist.logLik x z.1 2 z.2 ≤ TDist.logLik x (-p.1) 2 p.2
    rw [hM]
    exact hpmax hz
  have hcenter : p.1 = 0 := by
    have H := StudentGeodesic.lst_held_df_unique x (by decide) (by norm_num : (1:ℝ) < 2)
      (p := p) (q := (-p.1,p.2))
      hp.2 hp.2 hpmax hRef
    have := congrArg Prod.fst H
    change p.1 = -p.1 at this
    linarith
  have hT (m a : ℝ) (ha : 0 < a) :
      TDist.likelihood x m 2 a ≤ TDist.likelihood x 0 2 s := by
    apply exp_le_exp.mpr
    have H : TDist.logLik x m 2 a ≤ TDist.logLik x p.1 2 p.2 :=
      hpmax (show (m,a) ∈ univ ×ˢ Ioi 0 from ⟨mem_univ _,ha⟩)
    rw [hcenter] at H
    have hScale := (((TDist.heldLocation_maximum x 0 (by norm_num : (0:ℝ) < 2)
      hx).2 (hmass 0)).2 s hs).mpr hr
    exact H.trans (hScale hp.2)
  have hN : Normal.logLik x 0 (sqrt V) = -7*log (2*π*V)-7 := by
    rw [Normal.logLik_formula x 0 hsV,hsqV,log_sqrt hV₀.le,log_mul (by positivity) hV₀.ne']
    have hR : Normal.residual x 0 = 14*V :=
      ((div_eq_iff (by norm_num : (14:ℝ) ≠ 0)).mp hV).trans (mul_comm _ _)
    rw [hR]
    norm_num
    field_simp
    ring
  have hA : TDist.logNormalizer 2 = -(3/2)*log 2 := by
    have hΓ : Gamma (3/2) = (1/2)*sqrt π := by
      rw [show (3:ℝ)/2 = 1/2+1 by norm_num,Gamma_add_one (by norm_num : (1:ℝ)/2 ≠ 0),
        Gamma_one_half_eq]
    unfold TDist.logNormalizer
    norm_num only [show ((2:ℝ)+1)/2 = 3/2 by norm_num,div_self (two_ne_zero : (2:ℝ) ≠ 0),Gamma_one,
      log_one,sub_zero,hΓ]
    rw [log_mul (by norm_num : (1:ℝ)/2 ≠ 0) (by positivity),log_div one_ne_zero two_ne_zero,
      log_sqrt pi_pos.le,log_mul two_ne_zero pi_pos.ne',log_one]
    ring
  have hlogS : log s = log 7/2 - 3*log 2 := by
    change log (sqrt (7/64)) = _
    rw [log_sqrt (by norm_num),log_div (by norm_num : (7:ℝ) ≠ 0) (by norm_num : (64:ℝ) ≠ 0),
      show (64:ℝ) = 2^6 by norm_num,log_pow]
    norm_num
    ring
  have hTExact : TDist.logLik x 0 2 s =
      21*log 2 - 7*log 7 - 15*log (65/56) - 6*log (39/7) := by
    unfold TDist.logLik
    norm_num [hA,hlogS,hsq,x,stdExample,Fin.sum_univ_succ]
    ring
  have hWLow : -7*log (2*π) - 14/18 - 7*log (49/45) - 14*log (9/25) -
      (35/2)*log (1277/1152) - 7*log (331/81) ≤ TDist.logLik x 0 (5/2) (9/25) := by
    have H := (Student2Inward.normalizer_descended_bounds (by norm_num : (0:ℝ) < 5/2) 1).1
    norm_num [Finset.sum_range_succ] at H
    unfold TDist.logLik
    norm_num [x,stdExample,Fin.sum_univ_succ]
    linarith
  obtain ⟨hBN,hBT⟩ := stdExampleFourteenBounds
  have hWnorm : normalPeak x ≤ TDist.likelihood x 0 (5/2) (9/25) := by
    rw [normalPeak,hm,ha,normalProduct x 0 hsV,hN]
    exact exp_le_exp.mpr (hBN.le.trans hWLow)
  have hWtwo : sSup (twoFace x) ≤ TDist.likelihood x 0 (5/2) (9/25) := by
    apply (stdFaceLUB x (by decide) (fun b ↦ (hmass b).le)).2.2
    rintro _ (⟨m,a,ha,rfl⟩ | ⟨b,hb,rfl⟩)
    · exact (hT m a ha).trans (exp_le_exp.mpr (by rw [hTExact]; exact hBT.le.trans hWLow))
    · exact ((hmass b).ne' hb).elim
  exact stdWitness x (by decide) (fun b ↦ (hmass b).le) (p := (0,9/25,5/2))
    (by norm_num [chart]) hWnorm hWtwo

set_option maxHeartbeats 1000000 in
-- The joined theorem compares the stationary points, faces and inward witnesses.
/-- All-free standard Student attainment. The criterion compares actual
face heights, allows equality, and includes the positive-kurtosis screen
and the exact fourteen-point sample with negative excess kurtosis. -/
theorem std_all_free_criterion {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) :
    let D := chart univ 2 false
    let L := value x
    let P := ∃ p ∈ D, IsMaxOn L D p
    let T := sSup (twoFace x)
    (P ↔ (∀ b, 3*TDist.multiplicity x b ≤ 2*n) ∧ ∃ p ∈ D,
      fderiv ℝ (fun z : ℝ × ℝ × ℝ ↦ TDist.logLik x z.1 z.2.2 z.2.1) p = 0 ∧
        normalPeak x ≤ L p ∧ T ≤ L p) ∧
    ((∀ b, 3*TDist.multiplicity x b ≤ 2*n) → 3*(n : ℝ) < fourth x →
      (∃ U, T ≤ U ∧ (U < normalPeak x ∨ ∃ p ∈ D, U < L p)) → P) ∧
    (let y : Fin 14 → ℝ :=
      ![-1,-1,-3/16,-3/16,-3/16,-3/16,-3/16,3/16,3/16,3/16,3/16,3/16,1,1]
     fourth y < 3*(14 : ℝ) ∧
       ∃ p ∈ chart univ 2 false, IsMaxOn (value y) (chart univ 2 false) p) := by
  dsimp only
  refine ⟨⟨?_,?_⟩,?_,stdExampleFits⟩
  · rintro ⟨p,hp,hm⟩
    have H := Student2Free.std_all_free_criterion x hn
    have hmax : IsMaxOn (value x) {p : ℝ × ℝ × ℝ | 0 < p.2.1 ∧ 2 < p.2.2} p :=
      fun _ hz ↦ hm ⟨mem_univ _,hz.1,hz.2⟩
    obtain ⟨hmass,z,hz,hstat,hN,hT,hC⟩ := H.mp ⟨p,⟨hp.2.1,hp.2.2⟩,hmax⟩
    have he (b : ℝ) := (exponent_two x b).mpr (hmass b)
    have hS := (jointNormalPeak x hn (massNonconstant x hn 2 he)).1
    refine ⟨hmass,z,⟨mem_univ _,hz.1,hz.2⟩,hstat,hN _ _ hS,?_⟩
    apply (stdFaceLUB x hn he).2.2
    rintro _ (⟨m,s,hs,rfl⟩ | ⟨m,heq,rfl⟩)
    · exact hT m s hs
    · exact hC m heq
  · rintro ⟨hmass,p,hp,_,hN,hT⟩
    exact stdWitness x hn (fun b ↦ (exponent_two x b).mpr (hmass b)) hp hN hT
  · rintro hmass hk ⟨U,hU,hwin⟩
    have he (b : ℝ) := (exponent_two x b).mpr (hmass b)
    have hx := massNonconstant x hn 2 he
    obtain ⟨q,hq,hN⟩ := inwardWitness x hn hx hk 2
    let w := (Normal.mean x,Normal.sd x (Normal.mean x),q)
    have hw : w ∈ chart univ 2 false :=
      ⟨mem_univ _,(jointNormalPeak x hn hx).1,(le_max_left _ _).trans_lt hq⟩
    rcases hwin with h | ⟨p,hp,h⟩
    · exact stdWitness x hn he hw hN.le (hU.trans ((h.trans hN).le))
    · by_cases hpN : normalPeak x ≤ value x p
      · exact stdWitness x hn he hp hpN (hU.trans h.le)
      · exact stdWitness x hn he hw hN.le (hU.trans (h.le.trans
          ((lt_of_not_ge hpN).trans hN).le))




end UnivariateML.ST3Student
end
