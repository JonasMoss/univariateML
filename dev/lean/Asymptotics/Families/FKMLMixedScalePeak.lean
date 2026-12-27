module

public import Asymptotics.Families.FKMLMixedScale
import all Asymptotics.Families.FKMLMixedStationary
import all Asymptotics.Families.FKMLMixedGlobal
import all Asymptotics.Families.FKMLFractionalCentered
import all Asymptotics.Edge.General
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Fractional FKML endpoint with freely fitted scale

## Deviations
Issue #114. Both shapes are held fixed, with a finite opposite endpoint
of shape strictly below one half. The Gaussian component is the score
at truth. The gain is for the compensated power criterion.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Face
open Asymptotics.FKMLRegular Asymptotics.Endpoint
namespace Asymptotics.FKMLMixed

attribute [local instance] poissonLaw_probability
local notation "A" => FKMLFractionalDensity.score
variable {t r : ℝ} {n : ℕ} {q : Chart}

theorem gap_strictAnti (ht : t ∈ Ioo (0 : ℝ) 1) (hr : r ∈ Ioo (0 : ℝ) 1) :
    StrictAntiOn (A t r) (Ioo (0 : ℝ) 1) := by
  have h (x) (hx : x ∈ Ioo (0 : ℝ) 1) :
      HasDerivAt (A t r) (FKMLFractionalDensity.curvature t r x * jac t r x) x :=
    FKMLFractionalDensity.curvature_derivative ht.1 hx
  apply strictAntiOn_of_deriv_neg (convex_Ioo _ _)
    (fun x hx ↦ (h x hx).continuousAt.continuousWithinAt)
  intro x hx
  have hx' := interior_subset hx
  rw [(h x hx').deriv]
  exact mul_neg_of_neg_of_pos (curvature_neg ht hr hx') (jac_pos ht.1 hx')

/-- Two stationary location fits of the same data cannot have strictly
ordered gaps. The span times the relative scale change bounds the difference
of their endpoint shifts in reference gap units. -/
theorem shift_comparison (ht : t ∈ Ioo (0 : ℝ) 1) (hr : r ∈ Ioo (0 : ℝ) 1)
    (hn : 0 < n) {u v : ℕ → ℝ} {ρ H : ℝ}
    (hu : ∀ i < n, u i ∈ Ioo (0 : ℝ) 1) (hv : ∀ i < n, v i ∈ Ioo (0 : ℝ) 1)
    (he : ∀ i < n, gap t r (u i) + H = ρ * gap t r (v i))
    (h₁ : ∑ i ∈ Finset.range n, A t r (u i) = 0)
    (h₂ : ∑ i ∈ Finset.range n, A t r (v i) = 0) :
    |H| ≤ |ρ - 1| * (1 + t/r) := by
  have h (i) (hi : i < n) :
      |H - (gap t r (v i) - gap t r (u i))| ≤ |ρ - 1| * (1 + t/r) := by
    rw [show H - (gap t r (v i) - gap t r (u i)) = (ρ-1)*gap t r (v i) by linarith [he i hi],
      abs_mul,abs_of_pos (gap_inside ht.1 hr.1 (hv i hi)).1]
    exact mul_le_mul_of_nonneg_left (gap_inside ht.1 hr.1 (hv i hi)).2.le (abs_nonneg _)
  have hg := gap_strictMonoOn ht.1 r
  have ha := gap_strictAnti ht hr
  have hne := Finset.nonempty_range_iff.mpr hn.ne'
  apply abs_le.mpr
  constructor
  · by_contra! hl
    apply (ne_of_lt (Finset.sum_lt_sum_of_nonempty hne
      (f := fun i ↦ A t r (u i)) (g := fun i ↦ A t r (v i)) ?_)) (h₁.trans h₂.symm)
    intro i hi
    have hi' := Finset.mem_range.mp hi
    apply ha (hv i hi') (hu i hi')
    exact (hg.lt_iff_lt (hv i hi') (hu i hi')).mp (by linarith [(abs_le.mp (h i hi')).1])
  by_contra! hl
  apply (ne_of_lt (Finset.sum_lt_sum_of_nonempty hne
    (f := fun i ↦ A t r (v i)) (g := fun i ↦ A t r (u i)) ?_)) (h₂.trans h₁.symm)
  intro i hi
  have hi' := Finset.mem_range.mp hi
  apply ha (hu i hi') (hv i hi')
  exact (hg.lt_iff_lt (hu i hi') (hv i hi')).mp (by linarith [(abs_le.mp (h i hi')).2])

private theorem error_algebra {D X Y ρ k W δ : ℝ} (hk : 0 < k) (hk' : k ≤ 1 / 2)
    (hρ : 0 < ρ) (hs : |ρ - 1| ≤ k / 4) (hδ : |ρ - 1| ≤ δ)
    (hd : |D| ≤ W * δ + k / 4 * |ρ * X + (ρ - 1) * Y|) :
    |D + (ρ - 1) * (X + Y)| ≤ k * |X| + δ * (W + 2 * |Y|) := by
  have hρ' : ρ ≤ 2 := by linarith [(abs_le.mp hs).2]
  have hx := mul_le_mul_of_nonneg_right hs (abs_nonneg X)
  have hy := mul_le_mul_of_nonneg_right hδ (abs_nonneg Y)
  have ha := abs_add_le (ρ*X) ((ρ-1)*Y)
  rw [abs_mul, abs_of_pos hρ, abs_mul] at ha
  apply (abs_add_le _ _).trans
  rw [abs_mul]
  have hb := mul_le_mul_of_nonneg_left (abs_add_le X Y) (abs_nonneg (ρ-1))
  have hc := mul_le_mul_of_nonneg_left
    (ha.trans (add_le_add (mul_le_mul_of_nonneg_right hρ' (abs_nonneg X)) hy))
    (show 0 ≤ k/4 by positivity)
  have hδ' := (abs_nonneg _).trans hδ
  linarith [mul_le_mul_of_nonneg_right (show k/4 ≤ 1 by linarith)
    (show 0 ≤ δ * |Y| by positivity),mul_nonneg hk.le (abs_nonneg X)]

/-- Scale perturbations cost an integrable weight times the gap window, plus
an arbitrarily small multiple of the change in the inverse-gap score. -/
theorem scale_pole_error_of_guard (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : q.2.2 ∈ Ioo (0 : ℝ) (1 / 2)) {k : ℝ} (hk : 0 < k) (hk' : k ≤ 1 / 2) :
    ∃ W : ℝ → ℝ, Measurable W ∧ Integrable W unitLaw ∧
      ∀ p ∈ Ioo (0 : ℝ) 1, ∀ u ∈ Ioo (0 : ℝ) 1, ∀ ρ H δ : ℝ,
        0 < ρ → |ρ-1| ≤ k/4 → |ρ-1| ≤ δ →
        gap q.2.1 q.2.2 p + H = ρ * gap q.2.1 q.2.2 u →
        |gap q.2.1 q.2.2 u - gap q.2.1 q.2.2 p| ≤ δ →
        gap q.2.1 q.2.2 u - gap q.2.1 q.2.2 p ≤ (1-p)^q.2.2 / 2 →
        |A q.2.1 q.2.2 u - (poleTerm q.2.1 q.2.2 p H + remainder q.2.1 q.2.2 p)| ≤
          k * |poleTerm q.2.1 q.2.2 p H - basePole q.2.1 q.2.2 p| + δ * W p := by
  let t := q.2.1
  let r := q.2.2
  have ht' : t ∈ Ioo (0 : ℝ) 1 := ⟨by unfold t; linarith [ht.1],ht.2⟩
  have hr' : r ∈ Ico (-1 : ℝ) (1 / 2) := ⟨by unfold r; linarith [hr.1],hr.2⟩
  have hr1 : r ∈ Icc (-1 : ℝ) 1 := ⟨hr'.1,by linarith [hr'.2]⟩
  obtain ⟨C,hC,h⟩ := signed_increment ht hr' (show 0 < k/4 by positivity)
  let Y := fun p ↦ (1/t-1)*(gap t r p)⁻¹
  let W := fun p ↦ C + 300 * weight r p + 2 * |Y p|
  refine ⟨W,?_,?_,fun p hp u hu ρ H δ hρ hs hδ he hg hw ↦ ?_⟩
  · have hm := measurable_gap t r
    unfold W Y weight
    fun_prop
  · have hi : Integrable (weight r) unitLaw :=
      ((power_memLp hr'.2).comp_measurePreserving reflection).integrable_sq
    exact ((integrable_const C).add (hi.const_mul 300)).add
      (((inv_integrable ht' hr1).const_mul (1/t-1)).abs.const_mul 2)
  let X := poleTerm t r p H - basePole t r p
  have hx : X + Y p = (1/t-1)*(gap t r p + H)⁻¹ := by
    simp only [X,Y,poleTerm,basePole,add_zero]
    ring
  have hy : Y u = ρ * (X + Y p) := by
    rw [hx,he,mul_inv_rev]
    unfold Y
    field_simp
    rfl
  have hb : basePole t r u - basePole t r p = ρ*X + (ρ-1)*Y p := by
    calc
      _ = Y u - Y p := by simp only [Y,basePole,poleTerm,add_zero]; ring
      _ = _ := by rw [hy]; ring
  have heq : A t r u - (poleTerm t r p H + remainder t r p) =
      regularPart q u - regularPart q p + (ρ-1)*(X+Y p) := by
    change A t r u - (poleTerm t r p H + (A t r p - basePole t r p)) =
      (A t r u - Y u) - (A t r p - Y p) + _
    rw [hy]
    unfold X
    ring
  rw [heq]
  apply error_algebra hk hk' hρ hs hδ
  have h₁ := h p hp u hu 1 (.inl rfl) (.inl rfl)
  have h₂ := h p hp u hu (-1) (.inr rfl) (.inr (.inr hw))
  rw [one_mul,hb] at h₁
  rw [neg_one_mul,hb] at h₂
  have hw' : 0 ≤ weight r p := sq_nonneg _
  exact (abs_le.mpr ⟨neg_le.mp h₂,h₁⟩).trans
    (add_le_add_left (mul_le_mul_of_nonneg_left hg (by positivity)) _)

/-- A symmetric gap window suffices for the one-sided guard. -/
theorem scale_pole_error (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : q.2.2 ∈ Ioo (0 : ℝ) (1 / 2)) {k : ℝ} (hk : 0 < k) (hk' : k ≤ 1 / 2) :
    ∃ W : ℝ → ℝ, Measurable W ∧ Integrable W unitLaw ∧
      ∀ p ∈ Ioo (0 : ℝ) 1, ∀ u ∈ Ioo (0 : ℝ) 1, ∀ ρ H δ : ℝ,
        0 < ρ → |ρ-1| ≤ k/4 → |ρ-1| ≤ δ →
        gap q.2.1 q.2.2 p + H = ρ * gap q.2.1 q.2.2 u →
        |gap q.2.1 q.2.2 u - gap q.2.1 q.2.2 p| ≤ δ → δ ≤ (1-p)^q.2.2 / 2 →
        |A q.2.1 q.2.2 u - (poleTerm q.2.1 q.2.2 p H + remainder q.2.1 q.2.2 p)| ≤
          k * |poleTerm q.2.1 q.2.2 p H - basePole q.2.1 q.2.2 p| + δ * W p := by
  obtain ⟨W,hW,hWi,h⟩ := scale_pole_error_of_guard ht hr hk hk'
  refine ⟨W,hW,hWi,fun p hp u hu ρ H δ hρ hs hδ he hg hw ↦ ?_⟩
  exact h p hp u hu ρ H δ hρ hs hδ he hg ((le_abs_self _).trans (hg.trans hw))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {Q B : ℕ → Ω → Chart}

omit [IsProbabilityMeasure P] in
private theorem window (s : IIDSample P unitLaw) (hr : r < 1 / 2) {L : ℝ} (hL : 0 < L) :
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ i < n, L / √(n : ℝ) ≤ (1-s.obs i w)^r / 2 := by
  let f := fun v : ℝ ↦ (1-v)^(-r)
  have hi : MemLp f 2 unitLaw := (power_memLp hr).comp_measurePreserving reflection
  filter_upwards [maximum_small s (by unfold f; fun_prop) hi
    (show 0 < 1/(2*L) by positivity),sample_interior s] with w hw hp
  filter_upwards [hw,eventually_gt_atTop 0] with n hn hn' i hil
  have hy := sub_pos.mpr (hp i).2
  have h := (le_abs_self _).trans (hn i hil).le
  dsimp [f] at h
  rw [rpow_neg hy.le,one_div,inv_mul_eq_div,le_div_iff₀ (by positivity),
    inv_mul_eq_div,div_le_iff₀ (by positivity)] at h
  rw [div_le_div_iff₀ (by positivity) (by positivity)]
  linarith

/-- At the joint fit, moving from the true to fitted quantile changes every
gap by at most the reference shift plus twice the span times scale error. -/
theorem joint_gap_control (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ioo (0 : ℝ) (1 / 2))
    (hf : GlobalFit s hq none (some q.2.1) (some q.2.2) Q)
    (hb : GlobalFit s hq (some q.1.2) (some q.2.1) (some q.2.2) B) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      let x := orient d q
      let ρ := (Q n w).1.2 / q.1.2
      let H := shift x (orient d (Q n w))
      let p := fun i ↦ mark d (s.obs i w)
      let v := fun i ↦ mark d (fittedProb (Q n w) (physical q (s.obs i w)))
      0 < ρ ∧ (∑ i ∈ Finset.range n, A x.2.1 x.2.2 (v i)) = 0 ∧
      ∀ i < n, v i ∈ Ioo (0 : ℝ) 1 ∧
        gap x.2.1 x.2.2 (p i) + H = ρ * gap x.2.1 x.2.2 (v i) ∧
        |gap x.2.1 x.2.2 (v i) - gap x.2.1 x.2.2 (p i)| ≤
          |shift x (orient d (B n w))| + 2 * |ρ-1| * (1+x.2.1/x.2.2) := by
  let x := orient d q
  have ht' : x.2.1 ∈ Ioo (0 : ℝ) 1 := ⟨by unfold x; linarith [ht.1],ht.2⟩
  have hr' : x.2.2 ∈ Ioo (0 : ℝ) 1 := ⟨hr.1,by unfold x; linarith [hr.2]⟩
  have h₁ : q.2.1 < 1 ∧ q.2.2 < 1 := by
    cases d
    · exact ⟨ht'.2,hr'.2⟩
    exact ⟨hr'.2,ht'.2⟩
  filter_upwards [hf,hb,global_scale_comparison s d hq ht hr hf hb,
    global_stationary s hq h₁.1 h₁.2 (by simp [holds,allowed]) hf,
    global_stationary s hq h₁.1 h₁.2 (by simp [holds,allowed]) hb] with w hw hb' hc hq' hu'
  filter_upwards [hw,hb',hc,hq',hu',eventually_gt_atTop 0] with n hz hy hc' hv hu hn
  let y := orient d (B n w)
  let z := orient d (Q n w)
  let u := fun i ↦ mark d (fittedProb (B n w) (physical q (s.obs i w)))
  let v := fun i ↦ mark d (fittedProb (Q n w) (physical q (s.obs i w)))
  let p := fun i ↦ mark d (s.obs i w)
  let ρ := (Q n w).1.2 / q.1.2
  have he (m : Chart) (ha : m.2.1 = q.2.1) (hb : m.2.2 = q.2.2) :
      (orient d m).2 = x.2 := by cases d <;> simp [x,orient,ha,hb,Prod.ext_iff]
  have hey : y.2 = x.2 := he _ hy.1.2.2.1 hy.1.2.2.2
  have hez : z.2 = x.2 := he _ hz.1.2.2.1 hz.1.2.2.2
  have hscale (m : Chart) : (orient d m).1.2 = m.1.2 := by cases d <;> rfl
  have htz : 0 < z.2.1 := by rw [hez]; exact ht'.1
  have hratio : unit z / unit x = ρ := by
    rw [unit,unit,hez,div_div_div_cancel_right₀ ht'.1.ne',hscale q,hscale (Q n w)]
  have hgap (i) (hi : i < n) : gap x.2.1 x.2.2 (p i) + shift x z = ρ * gap x.2.1 x.2.2 (v i) := by
    have hph : physical z (v i) = physical x (p i) := by
      unfold v x z p
      rw [orient_physical,orient_physical,(hv.1 i hi).2]
    rw [fit_gap (orient_domain d hq) ht'.1 htz hph,hez,← hratio,div_mul_eq_mul_div]
  have hl := orient_zero (z := B n w) d hu.2
  have hs := orient_zero (z := Q n w) d hv.2
  change (∑ i ∈ Finset.range n, A y.2.1 y.2.2 (u i)) = 0 at hl
  change (∑ i ∈ Finset.range n, A z.2.1 z.2.2 (v i)) = 0 at hs
  rw [hey] at hl
  rw [hez] at hs
  have hvi (i) (hi : i < n) := mark_mem d (hv.1 i hi).1
  have hd : |shift x z - shift x y| ≤ |ρ-1| * (1+x.2.1/x.2.2) := by
    refine shift_comparison ht' hr' hn (fun i hi ↦ (hc'.1 i hi).1) hvi ?_ hl hs
    intro i hi
    rw [(hc'.1 i hi).2,← hgap i hi]
    unfold x p y
    ring
  refine ⟨div_pos hz.1.1.1 hq.1, hs, fun i hi ↦ ⟨hvi i hi,hgap i hi,?_⟩⟩
  have hgi := gap_inside ht'.1 hr'.1 (hvi i hi)
  have hi' := mul_le_mul_of_nonneg_left hgi.2.le (abs_nonneg (ρ-1))
  change |gap x.2.1 x.2.2 (v i) - gap x.2.1 x.2.2 (p i)| ≤
    |shift x y| + 2 * |ρ-1| * (1+x.2.1/x.2.2)
  rw [show gap x.2.1 x.2.2 (v i) - gap x.2.1 x.2.2 (p i) =
    shift x y + (shift x z - shift x y) - (ρ-1)*gap x.2.1 x.2.2 (v i) by linarith [hgap i hi]]
  apply (abs_sub _ _).trans
  rw [abs_mul,abs_of_pos hgi.1]
  linarith [abs_add_le (shift x y) (shift x z - shift x y)]

omit [IsProbabilityMeasure P] in
private theorem weight_vanish (s : IIDSample P unitLaw) {W : ℝ → ℝ}
    (hm : Measurable W) (hi : Integrable W unitLaw) (ht : 1 / 2 < t) (L : ℝ) :
    ∀ᵐ w ∂P, Tendsto (fun n : ℕ ↦ L / √(n : ℝ) * (∑ i ∈ Finset.range n, W (s.obs i w)) /
      (n : ℝ)^t) atTop (𝓝 0) := by
  filter_upwards [s.empiricalMean_tendsto_ae hm hi] with w hw
  have h := (hw.const_mul L).mul ((tendsto_rpow_neg_atTop (sub_pos.mpr ht)).comp
    (tendsto_natCast_atTop_atTop (R := ℝ)))
  rw [mul_zero] at h
  apply h.congr'
  filter_upwards [eventually_gt_atTop 0] with n hn
  have hn0 : (0 : ℝ) < n := Nat.cast_pos.mpr hn
  simp only [Function.comp_apply,empiricalMean,smul_eq_mul,rpow_neg hn0.le,rpow_sub hn0,
    ← sqrt_eq_rpow]
  field_simp
  rw [sq_sqrt hn0.le]
  ring

private theorem fit_window {R S ρ a b H D V k : ℝ} (ha : 0 < a) (hab : a ≤ b)
    (hR : 0 < R) (hS : 0 < S) (hV : 0 < V)
    (h₁ : |b * H| ≤ R) (h₂ : |a * (ρ - 1)| ≤ S)
    (h₃ : |D| ≤ |H| + 2 * |ρ - 1| * V)
    (hk : (R + S + 2 * S * V) / a ≤ k / 4) :
    |ρ - 1| ≤ k / 4 ∧ |ρ - 1| ≤ (R + S + 2 * S * V) / a ∧ |D| ≤ (R + S + 2 * S * V) / a := by
  rw [abs_mul,abs_of_pos (ha.trans_le hab)] at h₁
  rw [abs_mul,abs_of_pos ha] at h₂
  have hs : |ρ-1| ≤ (R + S + 2*S*V) / a := by
    rw [le_div_iff₀ ha]
    nlinarith
  refine ⟨hs.trans hk,hs,?_⟩
  rw [le_div_iff₀ ha]
  linarith [mul_le_mul_of_nonneg_right h₃ ha.le,mul_le_mul_of_nonneg_right h₂ hV.le,
    mul_le_mul_of_nonneg_right hab (abs_nonneg H)]

/-- The freely fitted endpoint is an approximate pole root, with no assumed
rate or minimum fitted gap. -/
theorem scale_accurate (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ioo (0 : ℝ) (1 / 2))
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : GlobalFit s hq none (some q.2.1) (some q.2.2) Q) (ε : ℝ) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, Accurate (gaps s d q) i.1 i.2 (scaledShift d q Q i.1 i.2) ε := by
  let x := orient d q
  let g := gaps s d q
  have ht0 : 0 < x.2.1 := by unfold x; linarith [ht.1]
  have hr0 : 0 < x.2.2 := hr.1
  have hr' : x.2.2 ∈ Ico (-1 : ℝ) (1 / 2) := ⟨by linarith,hr.2⟩
  obtain ⟨B,hbm,hb⟩ := location_reference s hq
  have hp := location_peak s d hq ht hr' hbm hb
  unfold PeakLaw at hp
  apply highProbability_of_bounded (boundedInProbability_of_limit
    (hp.continuous_comp continuous_fst.fst))
  intro R hR
  apply highProbability_of_bounded (scale_tight s d hq ht hr hm hf)
  intro S hS
  apply highProbability_of_bounded (truth_tight ht (orient_domain d hq).2.2 g)
  intro T hT
  let k := min (1/2) (ε/8/(1+T))
  have hk : 0 < k := by unfold k; positivity
  have hk' : k ≤ 1/2 := min_le_left _ _
  have hkT : k * T ≤ ε/8 := by
    have : k * (1+T) ≤ ε/8 := (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
    linarith
  let V₀ := 1 + x.2.1 / x.2.2
  have hV : 0 < V₀ := by unfold V₀; positivity
  let L := R + S + 2*S*V₀
  have hL : 0 < L := by unfold L; positivity
  have hlim : Tendsto (fun n : ℕ ↦ L / √(n : ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  obtain ⟨W,hWm,hWi,hW⟩ := scale_pole_error ht hr hk hk'
  have h := (remainder_small ht hr' (fromSide s d)).abs
  rw [abs_zero] at h
  have he : 0 < ε/8 := by positivity
  refine highProbability_of_ae_imp (h.eventually (gt_mem_nhds he)) ?_ ?_
  · intro n
    have ho (i) := (g.law i).aemeasurable
    have hme : AEMeasurable (fun w ↦ ‖residualAt g n w 0‖) P := by
      unfold residualAt Edge.score
      fun_prop
    have hms : AEMeasurable (fun w ↦ √(n : ℝ) * ((Q n w).1.2 / q.1.2 - 1)) P := by fun_prop
    simp only [Function.comp_apply,imp_iff_not_or,ofPred_or]
    apply (nullMeasurableSet_le hme aemeasurable_const).compl.union
    apply (nullMeasurableSet_le hms.norm aemeasurable_const).compl.union
    apply (nullMeasurableSet_le (shift_measurable d q hbm n).norm aemeasurable_const).compl.union
    exact accurate_null g (shift_measurable d q hm n) n ε
  filter_upwards [joint_gap_control s d hq ht hr hf hb, sample_interior s,
    weight_vanish (fromSide s d) hWm hWi ht.1 L,window (fromSide s d) hr.2 hL]
    with w hj hi hw hwin
  filter_upwards [hj,hwin,hw.eventually (gt_mem_nhds he),
    hlim.eventually (ge_mem_nhds (show 0 < k/4 by positivity)),eventually_gt_atTop 0]
    with n hfit hguard hweight hδ hn hrem htrue hscale href
  let p := fun i ↦ mark d (s.obs i w)
  let v := fun i ↦ mark d (fittedProb (Q n w) (physical q (s.obs i w)))
  let H := shift x (orient d (Q n w))
  let ρ := (Q n w).1.2 / q.1.2
  let δ := L / √(n : ℝ)
  have hn0 : (0 : ℝ) < n := Nat.cast_pos.mpr hn
  have hpow := rpow_pos_of_pos hn0 x.2.1
  have hroot : √(n : ℝ) ≤ (n : ℝ)^x.2.1 := by
    rw [sqrt_eq_rpow]
    exact rpow_le_rpow_of_exponent_le (by exact_mod_cast hn) ht.1.le
  rw [Real.norm_eq_abs] at hscale href htrue
  have hint : Interior x.2.1 x.2.2 p n H := by
    intro i hil
    obtain ⟨hv,heq,_⟩ := hfit.2.2 i hil
    rw [heq]
    exact ⟨(gap_inside ht0 hr0 (mark_mem d (hi i))).1,
      mul_pos hfit.1 (gap_inside ht0 hr0 hv).1⟩
  have herr (i) (hil : i < n) :
      |A x.2.1 x.2.2 (v i) - (poleTerm x.2.1 x.2.2 (p i) H + remainder x.2.1 x.2.2 (p i))| ≤
        k * |poleTerm x.2.1 x.2.2 (p i) H - basePole x.2.1 x.2.2 (p i)| + δ * W (p i) := by
    obtain ⟨hv,heq,hd⟩ := hfit.2.2 i hil
    obtain ⟨h₁,h₂,h₃⟩ := fit_window (sqrt_pos.mpr hn0) hroot hR hS hV href hscale hd hδ
    apply hW _ (mark_mem d (hi i)) _ hv ρ H δ hfit.1 h₁ h₂ heq h₃
    simpa only [fromSide_obs s d hi] using hguard i hil
  have hab := absorb hk.le hk' (pole_sign ht hint) hfit.2.1 herr
  change Accurate g n w ((n : ℝ)^x.2.1 * H) ε
  constructor
  · intro i hil
    unfold g
    simp only [rate,gaps_obs s d hi]
    change 0 < (n : ℝ)^x.2.1 * gap x.2.1 x.2.2 (p i) + (n : ℝ)^x.2.1 * H
    rw [← mul_add]
    exact mul_pos hpow (hint i hil).2
  change |residualAt g n w ((n : ℝ)^x.2.1 * H)| < ε
  unfold residualAt g at htrue ⊢
  rw [score_identity _ hn w _ (p := p) (gaps_obs s d hi),mul_div_cancel_left₀ _ hpow.ne',
    abs_div,abs_of_pos hpow,div_lt_iff₀ hpow]
  rw [score_identity _ hn w _ (p := p) (gaps_obs s d hi),zero_div,abs_div,abs_of_pos hpow,
    div_le_iff₀ hpow] at htrue
  unfold scaledSum at hrem
  simp_rw [fromSide_obs s d hi] at hrem hweight
  rw [abs_div,abs_of_pos hpow,div_lt_iff₀ hpow] at hrem
  rw [div_lt_iff₀ (rpow_pos_of_pos hn0 (orient d q).2.1)] at hweight
  apply hab.trans_lt
  have ht' := mul_le_mul_of_nonneg_left htrue hk.le
  unfold basePole
  dsimp [x,p,δ] at ht' hrem hweight ⊢
  linarith only [hrem,hweight,ht',mul_le_mul_of_nonneg_right hkT hpow.le,mul_pos hε hpow]

/-- At a global stationary fit, approximate pole accuracy also gives the
drift condition used by the joint MLE theorem. -/
theorem small_drift_of_accurate {σ a b : Option ℝ} (s : IIDSample P unitLaw)
    (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (hk : q ∈ holds none σ a b)
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : GlobalFit s hq σ a b Q)
    (ha : ∀ ε > (0 : ℝ), ∀ᶠ i in highProbability P,
      Accurate (gaps s d q) i.1 i.2 (scaledShift d q Q i.1 i.2) ε) :
    SmallDrift s d q Q := by
  rw [SmallDrift,Metric.tendsto_nhds]
  intro ε hε
  simp only [Real.dist_eq,sub_zero]
  have h := (remainder_small ht hr (fromSide s d)).abs
  rw [abs_zero] at h
  let C := fun i : ℕ × Ω ↦ Q i.1 i.2 ∈ domain ∧
    |driftSum d q (Q i.1 i.2) (fun j ↦ s.obs j i.2) i.1| < ε
  suffices ∀ᶠ i in highProbability P, C i from this.mono fun _ hi ↦ hi.2
  refine highProbability_of_ae_imp ((ha _ (half_pos hε)).and
    (h.eventually (gt_mem_nhds (half_pos hε)))) (fun n ↦ drift_null s d q hm n ε) ?_
  filter_upwards [hf,global_equation s d hq ht hr hk hf] with w hw he
  filter_upwards [hw,he] with n hn he' hh
  refine ⟨hn.1.1,?_⟩
  have h₁ : |residualAt (gaps s d q) n w (scaledShift d q Q n w)| < ε/2 := hh.1.2
  have h₂ := hh.2
  have hz := he'.2
  rw [add_eq_zero_iff_eq_neg] at hz
  rw [← abs_neg,← hz]
  exact (abs_add_le _ _).trans_lt ((add_lt_add h₁ h₂).trans_eq (add_halves ε))

theorem scale_small_drift (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ioo (0 : ℝ) (1 / 2))
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : GlobalFit s hq none (some q.2.1) (some q.2.2) Q) :
    SmallDrift s d q Q :=
  small_drift_of_accurate s d hq ht ⟨by linarith [hr.1],hr.2⟩ (by simp [holds,allowed])
    hm hf (scale_accurate s d hq ht hr hm hf)

/-- The global endpoint law with both location and scale free. -/
theorem scale_peak (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ioo (0 : ℝ) (1 / 2))
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : GlobalFit s hq none (some q.2.1) (some q.2.2) Q) :
    PeakLaw (gaps s d q) (scaledShift d q Q) (central s d q) :=
  global_peak s d hq ht ⟨by linarith [hr.1],hr.2⟩ (by simp [holds,allowed])
    hm hf (scale_small_drift s d hq ht hr hm hf)

end Asymptotics.FKMLMixed
