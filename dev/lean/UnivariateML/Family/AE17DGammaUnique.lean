module

public import UnivariateML.Family.AE17DGamma
import all UnivariateML.Family.AE17DGamma
import all UnivariateML.Family.Discrete3DGamma
import Mathlib.Analysis.Calculus.FDeriv.Symmetric
import Mathlib.Analysis.Calculus.LHopital
import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniqueness for the discretized gamma, conditional on one pointwise inequality

The model is `X = floor(T)` with `T` gamma distributed, shape `a > 0`, rate `r > 0`, both fitted to
counts `x : Fin n → ℕ` of range at least two. Zeros and repeated counts are allowed. Likelihood,
scores, rate profile and maximizers are those of `AE17DGamma`.

## What is proved

`unique_maximizer_of_pivotInequality` and `stationary_unique_of_pivotInequality`: if
`PivotInequality` holds, there is exactly one global maximizer and exactly one joint stationary
point. The argument follows `dev/research/evaluations/2026-12-13-dgamma-curvature.md`.

1. Fix a shape and a positive log-rate speed `v`. The first derivative `cdfDir a v` of the
   distribution function in the direction `(1, v)` vanishes at both ends and has a zero `c` where
   the directional score is positive (`exists_pivot`).
2. The pointwise inequality at this pivot integrates to an inequality on every interval by linear
   interpolation (`interval_core`). For every cell it bounds the second derivative of the log
   probability by one linear combination of its two first derivatives (`cellLog_curvature`).
3. The maximizing rate strictly increases with the shape (`cell_mixed`). At a critical shape the
   linear combination sums to zero over the sample. Hence the profile derivative crosses zero
   strictly downwards (`profile_crossing`), which can happen only once.

## Deviations

**The theorems are conditional.** `PivotInequality` is an explicit hypothesis and is not proved in
Lean. It has three real variables and no sample, cell or bin width. It is the strict inequality
`D(a, c, y) > 0` of the curvature note with `y = exp u` and pivot `exp c`, multiplied by
`cdfDir ^ 2`; directions are straight in the log rate here, which only changes the second
multiplier. The written proof is analytic for `a ≥ 21/4`
(`2026-12-13-dgamma-large-shape.md`) and uses 88,172 interval-arithmetic rectangles below
(`2026-12-13-dgamma-uniqueness.md`). Neither part is formalized. -/

@[expose] public section

open Set Filter MeasureTheory ProbabilityTheory Real
open scoped Topology

namespace UnivariateML.AE17DGammaUnique

open Discrete3DGamma (cellProb likelihood)

noncomputable section

/-! ### Partial derivatives of analytic functions of two variables -/

private def X (f : ℝ × ℝ → ℝ) (z : ℝ × ℝ) : ℝ := deriv (fun b ↦ f (b, z.2)) z.1
private def Y (f : ℝ × ℝ → ℝ) (z : ℝ × ℝ) : ℝ := deriv (fun t ↦ f (z.1, t)) z.2

private theorem hasX {f : ℝ × ℝ → ℝ} {z : ℝ × ℝ} (h : AnalyticAt ℝ f z) :
    HasDerivAt (fun b ↦ f (b, z.2)) (fderiv ℝ f z (1, 0)) z.1 :=
  HasFDerivAt.comp_hasDerivAt (f := fun b : ℝ ↦ (b, z.2)) z.1 h.differentiableAt.hasFDerivAt
    ((hasDerivAt_id z.1).prodMk (hasDerivAt_const z.1 z.2))

private theorem hasY {f : ℝ × ℝ → ℝ} {z : ℝ × ℝ} (h : AnalyticAt ℝ f z) :
    HasDerivAt (fun t ↦ f (z.1, t)) (fderiv ℝ f z (0, 1)) z.2 :=
  HasFDerivAt.comp_hasDerivAt (f := fun t : ℝ ↦ (z.1, t)) z.2 h.differentiableAt.hasFDerivAt
    ((hasDerivAt_const z.2 z.1).prodMk (hasDerivAt_id z.2))

private theorem X_eq {f : ℝ × ℝ → ℝ} {z : ℝ × ℝ} (h : AnalyticAt ℝ f z) :
    X f z = fderiv ℝ f z (1, 0) := (hasX h).deriv

private theorem Y_eq {f : ℝ × ℝ → ℝ} {z : ℝ × ℝ} (h : AnalyticAt ℝ f z) :
    Y f z = fderiv ℝ f z (0, 1) := (hasY h).deriv

private theorem X_has {f : ℝ × ℝ → ℝ} {z : ℝ × ℝ} (h : AnalyticAt ℝ f z) :
    HasDerivAt (fun b ↦ f (b, z.2)) (X f z) z.1 := X_eq h ▸ hasX h

private theorem Y_has {f : ℝ × ℝ → ℝ} {z : ℝ × ℝ} (h : AnalyticAt ℝ f z) :
    HasDerivAt (fun t ↦ f (z.1, t)) (Y f z) z.2 := Y_eq h ▸ hasY h

private theorem apply_analytic {f : ℝ × ℝ → ℝ} {z : ℝ × ℝ} (h : AnalyticAt ℝ f z) (e : ℝ × ℝ) :
    AnalyticAt ℝ (fun w ↦ fderiv ℝ f w e) z :=
  (ContinuousLinearMap.apply ℝ ℝ e).analyticAt _ |>.comp h.fderiv

private theorem X_analytic {f : ℝ × ℝ → ℝ} {z : ℝ × ℝ} (h : AnalyticAt ℝ f z) :
    AnalyticAt ℝ (X f) z :=
  (apply_analytic h _).congr (h.eventually_analyticAt.mono fun _ hw ↦ (X_eq hw).symm)

private theorem Y_analytic {f : ℝ × ℝ → ℝ} {z : ℝ × ℝ} (h : AnalyticAt ℝ f z) :
    AnalyticAt ℝ (Y f) z :=
  (apply_analytic h _).congr (h.eventually_analyticAt.mono fun _ hw ↦ (Y_eq hw).symm)

private theorem fderiv_apply {f : ℝ × ℝ → ℝ} {z : ℝ × ℝ} (h : AnalyticAt ℝ f z) (e d : ℝ × ℝ) :
    fderiv ℝ (fun w ↦ fderiv ℝ f w e) z d = fderiv ℝ (fderiv ℝ f) z d e := by
  have h1 := (ContinuousLinearMap.apply ℝ ℝ e).hasFDerivAt.comp z
    h.fderiv.differentiableAt.hasFDerivAt
  have h2 : HasFDerivAt (fun w ↦ fderiv ℝ f w e) _ z := h1
  rw [h2.fderiv]
  rfl

private theorem XY_comm {f : ℝ × ℝ → ℝ} {z : ℝ × ℝ} (h : AnalyticAt ℝ f z) :
    X (Y f) z = Y (X f) z := by
  rw [X_eq (Y_analytic h), Y_eq (X_analytic h),
    Filter.EventuallyEq.fderiv_eq (h.eventually_analyticAt.mono fun _ hw ↦ Y_eq hw),
    Filter.EventuallyEq.fderiv_eq (h.eventually_analyticAt.mono fun _ hw ↦ X_eq hw),
    fderiv_apply h, fderiv_apply h]
  exact (h.contDiffAt (n := 2)).isSymmSndFDerivAt (by simp) _ _

/-- Chain rule along an analytic graph. -/
private theorem graph_has {f : ℝ × ℝ → ℝ} {U : ℝ → ℝ} {a d : ℝ} (h : AnalyticAt ℝ f (a, U a))
    (hU : HasDerivAt U d a) :
    HasDerivAt (fun b ↦ f (b, U b)) (X f (a, U a) + d * Y f (a, U a)) a := by
  have hg : HasDerivAt (fun b : ℝ ↦ (b, U b)) ((1 : ℝ), d) a := (hasDerivAt_id a).prodMk hU
  have h1 := HasFDerivAt.comp_hasDerivAt (f := fun b : ℝ ↦ (b, U b)) a
    h.differentiableAt.hasFDerivAt hg
  have hv : ((1 : ℝ), d) = (1, 0) + d • ((0 : ℝ), (1 : ℝ)) := by ext <;> simp
  rw [hv, map_add, map_smul, ← X_eq h, ← Y_eq h] at h1
  exact h1

/-! ### One interval from the pointwise inequality -/

private theorem monotone_off {T T' : ℝ → ℝ} {l h c : ℝ} (hc : ContinuousOn T (Icc l h))
    (hd : ∀ u ∈ Ioo l h, u ≠ c → HasDerivAt T (T' u) u)
    (hp : ∀ u ∈ Ioo l h, u ≠ c → 0 ≤ T' u) : MonotoneOn T (Icc l h) := by
  have key : ∀ a b, l ≤ a → a ≤ b → b ≤ h → c ∉ Ioo a b → T a ≤ T b := by
    intro a b ha hab hb hn
    have hs : Ioo a b ⊆ Ioo l h := Ioo_subset_Ioo ha hb
    have hne : ∀ u ∈ Ioo a b, u ≠ c := fun u hu he ↦ hn (he ▸ hu)
    apply monotoneOn_of_deriv_nonneg (convex_Icc a b) (hc.mono (Icc_subset_Icc ha hb)) _ _
      (left_mem_Icc.mpr hab) (right_mem_Icc.mpr hab) hab
    · rw [interior_Icc]
      exact fun u hu ↦ (hd u (hs hu) (hne u hu)).differentiableAt.differentiableWithinAt
    · rw [interior_Icc]
      intro u hu
      rw [(hd u (hs hu) (hne u hu)).deriv]
      exact hp u (hs hu) (hne u hu)
  intro a ha b hb hab
  by_cases hn : c ∈ Ioo a b
  · exact (key a c ha.1 hn.1.le (hn.2.le.trans hb.2) (by simp)).trans
      (key c b (ha.1.trans hn.1.le) hn.2.le hb.2 (by simp))
  · exact key a b ha.1 hab hb.2 hn

/-- Interpolation: a pointwise inequality away from the common double zero of `B` and `A ^ 2`
gives the increment inequality on every interval. -/
private theorem interval_core {F A B p s g : ℝ → ℝ} {c : ℝ} (hp : ∀ u, 0 < p u)
    (hF : ∀ u, HasDerivAt F (p u) u) (hA : ∀ u, HasDerivAt A (p u * s u) u)
    (hB : ∀ u, HasDerivAt B (p u * (s u ^ 2 - g u)) u)
    (hsd : DifferentiableAt ℝ s c) (hgd : DifferentiableAt ℝ g c)
    (hAc : A c = 0) (hBc : B c = 0) (hgc : g c = s c ^ 2) (hs : s c ≠ 0)
    (hD : ∀ u ≠ c, (s u * A u - B u) ^ 2 < g u * A u ^ 2) {l h : ℝ} (hlh : l < h) :
    (B h - B l) * (F h - F l) < (A h - A l) ^ 2 := by
  have hA0 : ∀ u, u ≠ c → A u ≠ 0 := by
    intro u hu h0
    have := hD u hu
    rw [h0] at this
    nlinarith [sq_nonneg (B u)]
  have hFm : StrictMono F := strictMono_of_deriv_pos fun u ↦ by rw [(hF u).deriv]; exact hp u
  have hΔ : 0 < F h - F l := sub_pos.mpr (hFm hlh)
  -- the quotient has a limit at `c`
  obtain ⟨L, hL⟩ : ∃ L, Tendsto (fun u ↦ B u / A u ^ 2) (𝓝[≠] c) (𝓝 L) := by
    let n := fun u ↦ s u ^ 2 - g u
    have hn : HasDerivAt n (deriv n c) c := ((hsd.pow 2).sub hgd).hasDerivAt
    have hnc : n c = 0 := by simp only [n]; rw [hgc]; ring
    have hq1 := hasDerivAt_iff_tendsto_slope.mp hn
    have hq2 := hasDerivAt_iff_tendsto_slope.mp (hA c)
    have hne : p c * s c ≠ 0 := mul_ne_zero (hp c).ne' hs
    have hsc : Tendsto (fun u ↦ 2 * s u) (𝓝[≠] c) (𝓝 (2 * s c)) :=
      (hsd.continuousAt.tendsto.const_mul 2).mono_left nhdsWithin_le_nhds
    have hq := (hq1.div hq2 hne).div hsc (by simpa using hs)
    have hsn : ∀ᶠ u in 𝓝[≠] c, s u ≠ 0 :=
      (hsd.continuousAt.eventually_ne hs).filter_mono nhdsWithin_le_nhds
    refine ⟨_, HasDerivAt.lhopital_zero_nhdsNE (f' := fun u ↦ p u * (s u ^ 2 - g u))
      (g' := fun u ↦ 2 * A u * (p u * s u)) (Eventually.of_forall fun u ↦ hB u)
      (Eventually.of_forall fun u ↦ ?_) ?_ ?_ ?_ (hq.congr' ?_)⟩
    · simpa using (hA u).fun_pow 2
    · filter_upwards [hsn, self_mem_nhdsWithin] with u h1 h2
      exact mul_ne_zero (mul_ne_zero two_ne_zero (hA0 u h2)) (mul_ne_zero (hp u).ne' h1)
    · have := (hB c).continuousAt.tendsto.mono_left (nhdsWithin_le_nhds (s := {c}ᶜ))
      rwa [hBc] at this
    · have := ((hA c).continuousAt.tendsto.pow 2).mono_left (nhdsWithin_le_nhds (s := {c}ᶜ))
      rwa [hAc, zero_pow two_ne_zero] at this
    · filter_upwards [hsn, self_mem_nhdsWithin] with u h1 h2
      have h3 := hA0 u h2
      have h4 := (hp u).ne'
      have h5 : u - c ≠ 0 := sub_ne_zero.mpr h2
      simp only [slope_def_field, hnc, hAc, sub_zero, n, Pi.div_apply]
      field_simp
  let R := Function.update (fun u ↦ B u / A u ^ 2) c L
  have hRc : ContinuousAt R c := by
    rw [continuousAt_update_same]
    exact hL
  have hRne : ∀ u, u ≠ c → R =ᶠ[𝓝 u] fun u ↦ B u / A u ^ 2 := fun u hu ↦ by
    filter_upwards [isOpen_ne.mem_nhds hu] with w hw
    exact Function.update_of_ne hw _ _
  have hRd : ∀ u, u ≠ c → HasDerivAt R
      ((p u * (s u ^ 2 - g u) * A u ^ 2 - B u * (2 * A u * (p u * s u))) / (A u ^ 2) ^ 2) u := by
    intro u hu
    have h2 : HasDerivAt (fun u ↦ A u ^ 2) (2 * A u * (p u * s u)) u := by
      simpa using (hA u).fun_pow 2
    exact ((hB u).div h2 (pow_ne_zero 2 (hA0 u hu))).congr_of_eventuallyEq (hRne u hu)
  have hRcont : Continuous R := continuous_iff_continuousAt.mpr fun u ↦ by
    by_cases hu : u = c
    · exact hu ▸ hRc
    · exact (hRd u hu).continuousAt
  have hAR : ∀ u, A u ^ 2 * R u = B u := by
    intro u
    by_cases hu : u = c
    · rw [hu, hAc, hBc]; ring
    · rw [(hRne u hu).self_of_nhds]
      field_simp [hA0 u hu]
  let κ := (A h - A l) / (F h - F l)
  let H := fun u ↦ A l + κ * (F u - F l)
  let T := fun u ↦ κ ^ 2 * F u - H u ^ 2 * R u
  let T' := fun u ↦ p u * ((κ - H u * R u) ^ 2 +
    H u ^ 2 * ((g u * A u ^ 2 - (s u * A u - B u) ^ 2) / (A u ^ 2) ^ 2))
  have hH : ∀ u, HasDerivAt H (κ * p u) u := fun u ↦
    (((hF u).sub_const _).const_mul κ).const_add _
  have hTd : ∀ u, u ≠ c → HasDerivAt T (T' u) u := by
    intro u hu
    have h2 : HasDerivAt (fun u ↦ H u ^ 2) (2 * H u * (κ * p u)) u := by
      simpa using (hH u).fun_pow 2
    convert ((hF u).const_mul (κ ^ 2)).sub (h2.mul (hRd u hu)) using 1
    have h3 := hA0 u hu
    simp only [T']
    rw [(hRne u hu).self_of_nhds]
    field_simp
    ring
  have hT0 : ∀ u, u ≠ c → 0 ≤ T' u := by
    intro u hu
    have := sub_nonneg.mpr (hD u hu).le
    have := hp u
    simp only [T']
    positivity
  have hTc : Continuous T := by
    have h1 : Continuous F := continuous_iff_continuousAt.mpr fun u ↦ (hF u).continuousAt
    have h2 : Continuous H := continuous_iff_continuousAt.mpr fun u ↦ (hH u).continuousAt
    exact (h1.const_mul _).sub ((h2.pow 2).mul hRcont)
  have hm := monotone_off hTc.continuousOn (fun u (_ : u ∈ Ioo l h) hu ↦ hTd u hu)
    (fun u _ hu ↦ hT0 u hu)
  have hl : l ∈ Icc l h := left_mem_Icc.mpr hlh.le
  have hh : h ∈ Icc l h := right_mem_Icc.mpr hlh.le
  have hκ : κ * (F h - F l) = A h - A l := div_mul_cancel₀ _ hΔ.ne'
  have hHl : H l = A l := by simp [H]
  have hHh : H h = A h := by simp only [H]; rw [hκ]; ring
  have hlt : T l < T h := by
    refine lt_of_le_of_ne (hm hl hh hlh.le) fun he ↦ ?_
    have hconst : ∀ u ∈ Icc l h, T u = T l := fun u hu ↦
      le_antisymm ((hm hu hh hu.2).trans he.ge) (hm hl hu hu.1)
    have hz : ∀ u ∈ Ioo l h, u ≠ c → H u = 0 := by
      intro u hu huc
      have h0 : T' u = 0 := by
        apply (hTd u huc).unique
        apply (hasDerivAt_const u (T l)).congr_of_eventuallyEq
        filter_upwards [Ioo_mem_nhds hu.1 hu.2] with w hw
        exact hconst w (Ioo_subset_Icc_self hw)
      by_contra hne
      have h1 : 0 < g u * A u ^ 2 - (s u * A u - B u) ^ 2 := sub_pos.mpr (hD u huc)
      have h2 := hp u
      have h3 := hA0 u huc
      have : 0 < T' u := by
        simp only [T']
        positivity
      exact this.ne' h0
    obtain ⟨u, hu, w, hw, huw, huc, hwc⟩ : ∃ u ∈ Ioo l h, ∃ w ∈ Ioo l h, u < w ∧ u ≠ c ∧ w ≠ c := by
      have hi : (Ioo l h \ {c}).Infinite := (Ioo_infinite hlh).sdiff (finite_singleton c)
      obtain ⟨u, hu, w, hw, hne⟩ := hi.nontrivial
      rcases lt_or_gt_of_ne hne with h1 | h1
      · exact ⟨u, hu.1, w, hw.1, h1, hu.2, hw.2⟩
      · exact ⟨w, hw.1, u, hu.1, h1, hw.2, hu.2⟩
    have h1 := hz u hu huc
    have h2 := hz w hw hwc
    have h3 : κ * (F w - F u) = 0 := by simp only [H] at h1 h2; linarith
    have h4 : κ = 0 := (mul_eq_zero.mp h3).resolve_right (sub_pos.mpr (hFm huw)).ne'
    have h5 : A l = 0 := by simpa [H, h4] using h1
    have h6 : A h = 0 := by rw [h4, zero_mul] at hκ; linarith
    have h7 : l = c := by_contra fun hn ↦ hA0 l hn h5
    have h8 : h = c := by_contra fun hn ↦ hA0 h hn h6
    exact hlh.ne (h7.trans h8.symm)
  simp only [T] at hlt
  rw [hHl, hHh, hAR, hAR] at hlt
  have h9 : B h - B l < κ ^ 2 * (F h - F l) := by linarith
  calc
    _ < κ ^ 2 * (F h - F l) * (F h - F l) := mul_lt_mul_of_pos_right h9 hΔ
    _ = (κ * (F h - F l)) ^ 2 := by ring
    _ = _ := by rw [hκ]

/-- A function with derivative `p * s` that vanishes at both ends has a zero where `s` is positive,
if `s` rises and then falls and is negative somewhere on both sides. -/
private theorem pivot_core {A p s : ℝ → ℝ} {m : ℝ} (hp : ∀ u, 0 < p u)
    (hA : ∀ u, HasDerivAt A (p u * s u) u) (hbot : Tendsto A atBot (𝓝 0))
    (htop : Tendsto A atTop (𝓝 0)) (hs1 : StrictMonoOn s (Iic m)) (hs2 : StrictAntiOn s (Ici m))
    (h1 : ∃ u ≤ m, s u < 0) (h2 : ∃ u ≥ m, s u < 0) : ∃ c, A c = 0 ∧ 0 < s c := by
  have hc : Continuous A := continuous_iff_continuousAt.mpr fun u ↦ (hA u).continuousAt
  have hl : ∀ c ≤ m, s c ≤ 0 → A c < 0 := by
    intro c hcm hsc
    have ha : StrictAntiOn A (Iic c) := by
      apply strictAntiOn_of_deriv_neg (convex_Iic c) hc.continuousOn
      intro u hu
      rw [interior_Iic] at hu
      rw [(hA u).deriv]
      exact mul_neg_of_pos_of_neg (hp u)
        ((hs1 (hu.le.trans hcm : u ≤ m) (hcm : c ≤ m) hu).trans_le hsc)
    have h3 : A (c - 1) ≤ 0 := by
      apply ge_of_tendsto hbot
      filter_upwards [Iic_mem_atBot (c - 1)] with u hu
      exact ha.antitoneOn (show u ≤ c by linarith [mem_Iic.mp hu]) (show c - 1 ≤ c by linarith) hu
    exact (ha (show c - 1 ≤ c by linarith) (le_refl c) (by linarith)).trans_le h3
  have hr : ∀ c ≥ m, s c ≤ 0 → 0 < A c := by
    intro c hcm hsc
    have ha : StrictAntiOn A (Ici c) := by
      apply strictAntiOn_of_deriv_neg (convex_Ici c) hc.continuousOn
      intro u hu
      rw [interior_Ici] at hu
      rw [(hA u).deriv]
      exact mul_neg_of_pos_of_neg (hp u)
        ((hs2 (hcm : m ≤ c) (hcm.trans (mem_Ioi.mp hu).le : m ≤ u) hu).trans_le hsc)
    have h3 : 0 ≤ A (c + 1) := by
      apply le_of_tendsto htop
      filter_upwards [Ici_mem_atTop (c + 1)] with u hu
      exact ha.antitoneOn (show c ≤ c + 1 by linarith) (show c ≤ u by linarith [mem_Ici.mp hu]) hu
    exact h3.trans_lt (ha (le_refl c) (show c ≤ c + 1 by linarith) (by linarith))
  obtain ⟨u, hu, hu'⟩ := h1
  obtain ⟨w, hw, hw'⟩ := h2
  obtain ⟨c, _, h0⟩ := intermediate_value_Icc (hu.trans hw) hc.continuousOn
    ⟨(hl u hu hu'.le).le, (hr w hw hw'.le).le⟩
  refine ⟨c, h0, ?_⟩
  by_contra! hn
  rcases le_total c m with h | h
  · exact (hl c h hn).ne h0
  · exact (hr c h hn).ne' h0

/-! ### The gamma distribution function in shape and log argument -/

/-- The unit-rate gamma distribution function at `exp u`, as a function of shape and `u`. -/
def cdfLog (z : ℝ × ℝ) : ℝ := cdf (gammaMeasure z.1 1) (exp z.2)

/-- The density of the logarithm of a unit-rate gamma variable. -/
def densLog (z : ℝ × ℝ) : ℝ := exp (z.1 * z.2 - exp z.2) / Gamma z.1

/-- The digamma function, as the derivative of `log Γ`. -/
def psi (a : ℝ) : ℝ := deriv (fun b ↦ log (Gamma b)) a

private theorem cdfLog_analytic {a : ℝ} (ha : 0 < a) (u : ℝ) : AnalyticAt ℝ cdfLog (a, u) := by
  have h1 : AnalyticAt ℝ (fun p : ℝ × ℝ ↦ AE17DGamma.lowerOne p.1) (a, u) :=
    AnalyticAt.comp (g := AE17DGamma.lowerOne) (f := Prod.fst) (x := (a, u))
      (AE17DGamma.lowerOne_analytic ha) analyticAt_fst
  have h3 : AnalyticAt ℝ (fun p : ℝ × ℝ ↦ Gamma p.1) (a, u) :=
    AnalyticAt.comp (g := Gamma) (f := Prod.fst) (x := (a, u)) (AE17DGamma.gamma_analytic ha)
      analyticAt_fst
  apply ((h1.add (AE17DGamma.logPrimitive_analytic _)).div h3 (Gamma_pos_of_pos ha).ne').congr
  filter_upwards [continuous_fst.continuousAt (Ioi_mem_nhds (show 0 < (a, u).1 from ha))] with p hp
  exact (AE17DGamma.cdf_exp (a := p.1) hp p.2).symm

private theorem densLog_pos {a : ℝ} (ha : 0 < a) (u : ℝ) : 0 < densLog (a, u) :=
  div_pos (exp_pos _) (Gamma_pos_of_pos ha)

private theorem densLog_analytic {a : ℝ} (ha : 0 < a) (u : ℝ) : AnalyticAt ℝ densLog (a, u) := by
  have h3 : AnalyticAt ℝ (fun p : ℝ × ℝ ↦ Gamma p.1) (a, u) :=
    AnalyticAt.comp (g := Gamma) (f := Prod.fst) (x := (a, u)) (AE17DGamma.gamma_analytic ha)
      analyticAt_fst
  exact ((analyticAt_fst.mul analyticAt_snd).sub analyticAt_snd.rexp).rexp.div h3
    (Gamma_pos_of_pos ha).ne'

private theorem Y_cdfLog {a : ℝ} (ha : 0 < a) (u : ℝ) : Y cdfLog (a, u) = densLog (a, u) := by
  have h := AE17DGamma.cdf_edge_derivative (m := 1) ha zero_le_one u
  simp only [AE17DGamma.edge, one_mul] at h
  unfold Y
  change deriv (fun t ↦ cdf (gammaMeasure a 1) (exp t)) u = _
  rw [h.deriv, AE17DGamma.flux, densLog, ← exp_mul, ← exp_add]
  congr 2
  ring

private theorem psi_analytic {a : ℝ} (ha : 0 < a) : AnalyticAt ℝ psi a :=
  ((analyticAt_log (Gamma_pos_of_pos ha)).comp (AE17DGamma.gamma_analytic ha)).deriv

private theorem X_densLog {a : ℝ} (ha : 0 < a) (u : ℝ) :
    X densLog (a, u) = densLog (a, u) * (u - psi a) := by
  have hG := Gamma_pos_of_pos ha
  have h1 : HasDerivAt (fun b ↦ log (Gamma b)) (psi a) a :=
    ((analyticAt_log hG).comp (AE17DGamma.gamma_analytic ha)).differentiableAt.hasDerivAt
  have h2 : HasDerivAt (fun b ↦ exp (b * u - exp u - log (Gamma b)))
      (exp (a * u - exp u - log (Gamma a)) * (u - psi a)) a := by
    have h := ((((hasDerivAt_id a).mul_const u).sub_const (exp u)).sub h1).exp
    simpa using h
  have he : ∀ b, 0 < b → densLog (b, u) = exp (b * u - exp u - log (Gamma b)) := fun b hb ↦ by
    rw [densLog, exp_sub _ (log _), exp_log (Gamma_pos_of_pos hb)]
  unfold X
  rw [he a ha, ← h2.deriv]
  apply Filter.EventuallyEq.deriv_eq
  filter_upwards [Ioi_mem_nhds ha] with b hb
  exact he b hb

private theorem densLog_has {a : ℝ} (u : ℝ) :
    HasDerivAt (fun t ↦ densLog (a, t)) (densLog (a, u) * (a - exp u)) u := by
  have h := ((((hasDerivAt_id u).const_mul a).sub (hasDerivAt_exp u)).exp).div_const (Gamma a)
  change HasDerivAt (fun t ↦ densLog (a, t))
    (exp (a * u - exp u) * (a * 1 - exp u) / Gamma a) u at h
  convert h using 1
  rw [densLog]
  ring

private theorem X_congr {f g : ℝ × ℝ → ℝ} {a : ℝ} (ha : 0 < a) (u : ℝ)
    (h : ∀ b > 0, f (b, u) = g (b, u)) : X f (a, u) = X g (a, u) := by
  apply Filter.EventuallyEq.deriv_eq
  filter_upwards [Ioi_mem_nhds ha] with b hb
  exact h b hb

private theorem Y_X_cdfLog {a : ℝ} (ha : 0 < a) (u : ℝ) :
    Y (X cdfLog) (a, u) = densLog (a, u) * (u - psi a) := by
  rw [← XY_comm (cdfLog_analytic ha u), ← X_densLog ha]
  exact X_congr ha u fun b hb ↦ Y_cdfLog hb u

private theorem Y_X_X_cdfLog {a : ℝ} (ha : 0 < a) (u : ℝ) :
    Y (X (X cdfLog)) (a, u) = densLog (a, u) * ((u - psi a) ^ 2 - deriv psi a) := by
  rw [← XY_comm (X_analytic (cdfLog_analytic ha u)),
    X_congr (g := fun z ↦ densLog z * (z.2 - psi z.1)) ha u fun b hb ↦ Y_X_cdfLog hb u]
  have h1 := X_has (densLog_analytic ha u)
  rw [X_densLog ha] at h1
  have h2 := h1.mul ((psi_analytic ha).differentiableAt.hasDerivAt.const_sub u)
  have h3 : X (fun z ↦ densLog z * (z.2 - psi z.1)) (a, u) = _ := h2.deriv
  rw [h3]
  ring

/-! ### Limits at the two ends -/

private theorem moment_bot (j : ℕ) {a : ℝ} (ha : 0 < a) :
    Tendsto (fun u ↦ Discrete3DGamma.logMoment (Ioc 0 (exp u)) j a) atBot (𝓝 0) := by
  let g := (Ioi (0 : ℝ)).indicator (Discrete3DGamma.logMomentIntegrand j a)
  have hg : Integrable g :=
    (integrable_indicator_iff measurableSet_Ioi).mpr (Discrete3DGamma.logMoment_integrable j ha)
  have hc := intervalIntegral.continuous_primitive
    (fun b c ↦ hg.intervalIntegrable (a := b) (b := c)) 0
  have h := (hc.tendsto 0).comp tendsto_exp_atBot
  rw [intervalIntegral.integral_same] at h
  apply h.congr
  intro u
  simp only [Function.comp_apply]
  rw [intervalIntegral.integral_of_le (exp_pos u).le, Discrete3DGamma.logMoment]
  exact setIntegral_congr_fun measurableSet_Ioc fun y hy ↦ indicator_of_mem (mem_Ioi.mpr hy.1) _

private theorem moment_top (j : ℕ) {a : ℝ} (ha : 0 < a) :
    Tendsto (fun u ↦ Discrete3DGamma.logMoment (Ioc 0 (exp u)) j a) atTop
      (𝓝 (Discrete3DGamma.logMoment (Ioi 0) j a)) := by
  have h := intervalIntegral_tendsto_integral_Ioi 0 (Discrete3DGamma.logMoment_integrable j ha)
    tendsto_exp_atTop
  apply h.congr
  intro u
  rw [intervalIntegral.integral_of_le (exp_pos u).le]
  rfl

private theorem cdfLog_moment {a : ℝ} (ha : 0 < a) (u : ℝ) :
    cdfLog (a, u) = Discrete3DGamma.logMoment (Ioc 0 (exp u)) 0 a * (Gamma a)⁻¹ := by
  rw [cdfLog, AE17DGamma.cdf_eq_interval ha (exp_pos u).le,
    intervalIntegral.integral_of_le (exp_pos u).le, Discrete3DGamma.logMoment_zero,
    ← integral_mul_const]
  apply setIntegral_congr_fun measurableSet_Ioc
  intro y hy
  simp only [AE17DGamma.density_formula_exp hy.1, Discrete3DGamma.shapeKernel]
  ring

private theorem moment_has (u : ℝ) (j : ℕ) {a : ℝ} (ha : 0 < a) :
    HasDerivAt (Discrete3DGamma.logMoment (Ioc 0 (exp u)) j)
      (Discrete3DGamma.logMoment (Ioc 0 (exp u)) (j + 1) a) a :=
  Discrete3DGamma.logMoment_derivative measurableSet_Ioc (fun _ hy ↦ hy.1) j ha

private theorem invGamma_analytic {a : ℝ} (ha : 0 < a) :
    AnalyticAt ℝ (fun b ↦ (Gamma b)⁻¹) a :=
  (AE17DGamma.gamma_analytic ha).inv (Gamma_pos_of_pos ha).ne'

private theorem X_cdfLog_moment {a : ℝ} (ha : 0 < a) (u : ℝ) :
    X cdfLog (a, u) = Discrete3DGamma.logMoment (Ioc 0 (exp u)) 1 a * (Gamma a)⁻¹ +
      Discrete3DGamma.logMoment (Ioc 0 (exp u)) 0 a * deriv (fun b ↦ (Gamma b)⁻¹) a := by
  rw [X_congr (g := fun z ↦ Discrete3DGamma.logMoment (Ioc 0 (exp z.2)) 0 z.1 * (Gamma z.1)⁻¹)
    ha u fun b hb ↦ cdfLog_moment hb u]
  exact ((moment_has u 0 ha).mul (invGamma_analytic ha).differentiableAt.hasDerivAt).deriv

private theorem X_X_cdfLog_moment {a : ℝ} (ha : 0 < a) (u : ℝ) :
    X (X cdfLog) (a, u) = Discrete3DGamma.logMoment (Ioc 0 (exp u)) 2 a * (Gamma a)⁻¹ +
      Discrete3DGamma.logMoment (Ioc 0 (exp u)) 1 a * deriv (fun b ↦ (Gamma b)⁻¹) a +
      (Discrete3DGamma.logMoment (Ioc 0 (exp u)) 1 a * deriv (fun b ↦ (Gamma b)⁻¹) a +
      Discrete3DGamma.logMoment (Ioc 0 (exp u)) 0 a * deriv (deriv (fun b ↦ (Gamma b)⁻¹)) a) := by
  rw [X_congr (g := fun z ↦ Discrete3DGamma.logMoment (Ioc 0 (exp z.2)) 1 z.1 * (Gamma z.1)⁻¹ +
      Discrete3DGamma.logMoment (Ioc 0 (exp z.2)) 0 z.1 * deriv (fun b ↦ (Gamma b)⁻¹) z.1)
    ha u fun b hb ↦ X_cdfLog_moment hb u]
  have hi := invGamma_analytic ha
  exact (((moment_has u 1 ha).mul hi.differentiableAt.hasDerivAt).add
    ((moment_has u 0 ha).mul hi.deriv.differentiableAt.hasDerivAt)).deriv

private theorem cdfLog_bot {a : ℝ} (ha : 0 < a) :
    Tendsto (fun u ↦ cdfLog (a, u)) atBot (𝓝 0) := by
  simp_rw [cdfLog_moment ha]
  simpa using (moment_bot 0 ha).mul_const (Gamma a)⁻¹

private theorem X_cdfLog_bot {a : ℝ} (ha : 0 < a) :
    Tendsto (fun u ↦ X cdfLog (a, u)) atBot (𝓝 0) := by
  simp_rw [X_cdfLog_moment ha]
  simpa using ((moment_bot 1 ha).mul_const (Gamma a)⁻¹).add ((moment_bot 0 ha).mul_const _)

private theorem X_X_cdfLog_bot {a : ℝ} (ha : 0 < a) :
    Tendsto (fun u ↦ X (X cdfLog) (a, u)) atBot (𝓝 0) := by
  simp_rw [X_X_cdfLog_moment ha]
  simpa using (((moment_bot 2 ha).mul_const (Gamma a)⁻¹).add ((moment_bot 1 ha).mul_const _)).add
    (((moment_bot 1 ha).mul_const _).add ((moment_bot 0 ha).mul_const _))

private theorem X_cdfLog_top {a : ℝ} (ha : 0 < a) :
    Tendsto (fun u ↦ X cdfLog (a, u)) atTop (𝓝 0) := by
  simp_rw [X_cdfLog_moment ha]
  have h := ((moment_top 1 ha).mul_const (Gamma a)⁻¹).add
    ((moment_top 0 ha).mul_const (deriv (fun b ↦ (Gamma b)⁻¹) a))
  convert h using 2
  have h1 := (Discrete3DGamma.logMoment_derivative measurableSet_Ioi (Subset.refl (Ioi (0 : ℝ))) 0
    ha).mul (invGamma_analytic ha).differentiableAt.hasDerivAt
  apply (hasDerivAt_const a (1 : ℝ)).unique
  apply h1.congr_of_eventuallyEq
  filter_upwards [Ioi_mem_nhds ha] with b hb
  change 1 = Discrete3DGamma.logMoment (Ioi 0) 0 b * (Gamma b)⁻¹
  rw [Discrete3DGamma.logMoment_full_zero hb, mul_inv_cancel₀ (Gamma_pos_of_pos hb).ne']

private theorem densLog_top (a : ℝ) :
    Tendsto (fun u ↦ densLog (a, u)) atTop (𝓝 0) := by
  have h := (tendsto_rpow_mul_exp_neg_mul_atTop_nhds_zero a 1 one_pos).comp tendsto_exp_atTop
  have h' := h.div_const (Gamma a)
  rw [zero_div] at h'
  apply h'.congr
  intro u
  simp only [Function.comp_apply, densLog]
  rw [← exp_mul, ← exp_add]
  congr 2
  ring

private theorem linear_exp_bot {a : ℝ} (ha : 0 < a) (α β : ℝ) :
    Tendsto (fun u ↦ densLog (a, u) * (α * u + β)) atBot (𝓝 0) := by
  have h1 : Tendsto (fun u : ℝ ↦ exp (a * u)) atBot (𝓝 0) :=
    tendsto_exp_atBot.comp (tendsto_id.const_mul_atBot ha)
  have h2 : Tendsto (fun u : ℝ ↦ u * exp (a * u)) atBot (𝓝 0) := by
    have h := (tendsto_pow_mul_exp_neg_atTop_nhds_zero 1).comp
      (tendsto_neg_atBot_atTop.comp (tendsto_id.const_mul_atBot ha))
    have h' := h.const_mul (-a⁻¹)
    rw [mul_zero] at h'
    apply h'.congr
    intro u
    simp only [Function.comp_apply, id_eq, pow_one, neg_neg]
    field_simp
  have h3 : Tendsto (fun u : ℝ ↦ exp (-exp u)) atBot (𝓝 1) := by
    have h := (continuous_exp.tendsto _).comp tendsto_exp_atBot.neg
    simpa [Function.comp_def] using h
  have h := ((h3.mul ((h2.const_mul α).add (h1.const_mul β))).div_const (Gamma a))
  simp only [mul_zero, add_zero, zero_div] at h
  apply h.congr
  intro u
  rw [densLog, sub_eq_add_neg, exp_add]
  ring

/-! ### The pivot inequality -/

/-- Shape derivative of the distribution function at the fixed point `exp u`. -/
def cdfShape (a u : ℝ) : ℝ := deriv (fun b ↦ cdfLog (b, u)) a

/-- Second shape derivative of the distribution function at the fixed point `exp u`. -/
def cdfShape2 (a u : ℝ) : ℝ := deriv (fun b ↦ cdfShape b u) a

/-- Centered log density score in the direction with unit shape speed and log-rate speed `v`,
at log argument `u`. -/
def dirScore (a v u : ℝ) : ℝ := u - psi a + v * (a - exp u)

/-- First derivative of the distribution function in the direction `(1, v)`. -/
def cdfDir (a v u : ℝ) : ℝ := cdfShape a u + v * densLog (a, u)

/-- Second derivative of the distribution function in the direction `(1, v)`. -/
def cdfDir2 (a v u : ℝ) : ℝ := cdfShape2 a u + 2 * v * (densLog (a, u) * (u - psi a)) +
  v ^ 2 * (densLog (a, u) * (a - exp u))

/-- The log-rate speed for which the distribution function at `exp c` is stationary. -/
def pivotSpeed (a c : ℝ) : ℝ := -cdfShape a c / densLog (a, c)

/-- Multiplier of the log-rate score. It makes `remainder` vanish at the pivot. -/
def rateMult (a c : ℝ) : ℝ := cdfDir2 a (pivotSpeed a c) c / densLog (a, c)

/-- Multiplier of the directional score. It makes `remainder` vanish twice at the pivot. -/
def dirMult (a c : ℝ) : ℝ :=
  (dirScore a (pivotSpeed a c) c ^ 2 - deriv psi a + 2 * pivotSpeed a c -
    pivotSpeed a c ^ 2 * exp c - rateMult a c * (a - exp c)) / dirScore a (pivotSpeed a c) c

/-- The function whose conditional mean bounds the conditional variance of `dirScore`. -/
def bound (a c u : ℝ) : ℝ := deriv psi a - 2 * pivotSpeed a c + pivotSpeed a c ^ 2 * exp u +
  dirMult a c * dirScore a (pivotSpeed a c) u + rateMult a c * (a - exp u)

/-- Corrected second derivative of the distribution function. -/
def remainder (a c u : ℝ) : ℝ := cdfDir2 a (pivotSpeed a c) u -
  dirMult a c * cdfDir a (pivotSpeed a c) u - rateMult a c * densLog (a, u)

/-- **Hypothesis, not proved in Lean.** The pointwise inequality for gamma intervals: with shape
`a`, pivot `exp c` and evaluation point `exp u`, the function `bound` strictly exceeds
`(dirScore - remainder / cdfDir) ^ 2`. It is stated without division. -/
def PivotInequality : Prop := ∀ a > 0, ∀ c u : ℝ, u ≠ c →
  (dirScore a (pivotSpeed a c) u * cdfDir a (pivotSpeed a c) u - remainder a c u) ^ 2 <
    bound a c u * cdfDir a (pivotSpeed a c) u ^ 2

private theorem cdfShape_has {a : ℝ} (ha : 0 < a) (u : ℝ) :
    HasDerivAt (cdfShape a) (densLog (a, u) * (u - psi a)) u := by
  rw [← Y_X_cdfLog ha]
  exact Y_has (X_analytic (cdfLog_analytic ha u))

private theorem cdfShape2_has {a : ℝ} (ha : 0 < a) (u : ℝ) :
    HasDerivAt (cdfShape2 a) (densLog (a, u) * ((u - psi a) ^ 2 - deriv psi a)) u := by
  rw [← Y_X_X_cdfLog ha]
  exact Y_has (X_analytic (X_analytic (cdfLog_analytic ha u)))

private theorem cdfLog_has {a : ℝ} (ha : 0 < a) (u : ℝ) :
    HasDerivAt (fun t ↦ cdfLog (a, t)) (densLog (a, u)) u := by
  rw [← Y_cdfLog ha]
  exact Y_has (cdfLog_analytic ha u)

private theorem cdfDir_has {a : ℝ} (ha : 0 < a) (v u : ℝ) :
    HasDerivAt (cdfDir a v) (densLog (a, u) * dirScore a v u) u := by
  have h : HasDerivAt (cdfDir a v) (densLog (a, u) * (u - psi a) +
      v * (densLog (a, u) * (a - exp u))) u :=
    (cdfShape_has ha u).add ((densLog_has (a := a) u).const_mul v)
  convert h using 1
  unfold dirScore
  ring

private theorem cdfDir2_has {a : ℝ} (ha : 0 < a) (v u : ℝ) :
    HasDerivAt (cdfDir2 a v) (densLog (a, u) *
      (dirScore a v u ^ 2 - deriv psi a + 2 * v - v ^ 2 * exp u)) u := by
  have h1 := (densLog_has (a := a) u).mul ((hasDerivAt_id u).sub_const (psi a))
  have h2 := (densLog_has (a := a) u).mul ((hasDerivAt_exp u).const_sub a)
  have h : HasDerivAt (cdfDir2 a v) (densLog (a, u) * ((u - psi a) ^ 2 - deriv psi a) +
      2 * v * (densLog (a, u) * (a - exp u) * (u - psi a) + densLog (a, u) * 1) +
      v ^ 2 * (densLog (a, u) * (a - exp u) * (a - exp u) + densLog (a, u) * -exp u)) u :=
    ((cdfShape2_has ha u).add (h1.const_mul (2 * v))).add (h2.const_mul (v ^ 2))
  convert h using 1
  unfold dirScore
  ring

private theorem dirScore_has (a v u : ℝ) : HasDerivAt (dirScore a v) (1 + v * -exp u) u :=
  ((hasDerivAt_id u).sub_const _).add (((hasDerivAt_exp u).const_sub a).const_mul v)

private theorem cdfDir_bot {a : ℝ} (ha : 0 < a) (v : ℝ) :
    Tendsto (cdfDir a v) atBot (𝓝 0) := by
  change Tendsto (fun u ↦ cdfDir a v u) _ _
  have h := (X_cdfLog_bot ha).add ((linear_exp_bot ha 0 1).const_mul v)
  simpa [cdfDir, cdfShape, X] using h

private theorem dens_exp_bot {a : ℝ} (ha : 0 < a) :
    Tendsto (fun u ↦ densLog (a, u) * (a - exp u)) atBot (𝓝 0) := by
  have h1 := linear_exp_bot ha 0 1
  simp only [zero_mul, zero_add, mul_one] at h1
  have h2 : Tendsto (fun u : ℝ ↦ a - exp u) atBot (𝓝 (a - 0)) := tendsto_exp_atBot.const_sub a
  simpa using h1.mul h2

private theorem cdfDir2_bot {a : ℝ} (ha : 0 < a) (v : ℝ) :
    Tendsto (cdfDir2 a v) atBot (𝓝 0) := by
  change Tendsto (fun u ↦ cdfDir2 a v u) _ _
  have h := ((X_X_cdfLog_bot ha).add ((linear_exp_bot ha 1 (-psi a)).const_mul (2 * v))).add
    ((dens_exp_bot ha).const_mul (v ^ 2))
  simpa [cdfDir2, cdfShape2, cdfShape, X, sub_eq_add_neg] using h

private theorem cdfDir_top {a : ℝ} (ha : 0 < a) (v : ℝ) :
    Tendsto (cdfDir a v) atTop (𝓝 0) := by
  change Tendsto (fun u ↦ cdfDir a v u) _ _
  have h := (X_cdfLog_top ha).add ((densLog_top a).const_mul v)
  simpa [cdfDir, cdfShape, X] using h

private theorem exists_pivot {a v : ℝ} (ha : 0 < a) (hv : 0 < v) :
    ∃ c, cdfDir a v c = 0 ∧ 0 < dirScore a v c := by
  have hc : Continuous (dirScore a v) :=
    continuous_iff_continuousAt.mpr fun u ↦ (dirScore_has a v u).continuousAt
  have he : v * exp (-log v) = 1 := by rw [exp_neg, exp_log hv, mul_inv_cancel₀ hv.ne']
  apply pivot_core (m := -log v) (densLog_pos ha) (cdfDir_has ha v) (cdfDir_bot ha v)
    (cdfDir_top ha v)
  · apply strictMonoOn_of_deriv_pos (convex_Iic _) hc.continuousOn
    intro u hu
    rw [interior_Iic] at hu
    rw [(dirScore_has a v u).deriv]
    nlinarith [mul_lt_mul_of_pos_left (exp_lt_exp.mpr (mem_Iio.mp hu)) hv]
  · apply strictAntiOn_of_deriv_neg (convex_Ici _) hc.continuousOn
    intro u hu
    rw [interior_Ici] at hu
    rw [(dirScore_has a v u).deriv]
    nlinarith [mul_lt_mul_of_pos_left (exp_lt_exp.mpr (mem_Ioi.mp hu)) hv]
  · refine ⟨min (-log v) (psi a - v * a - 1), min_le_left _ _, ?_⟩
    have h1 := min_le_right (-log v) (psi a - v * a - 1)
    have h2 := mul_pos hv (exp_pos (min (-log v) (psi a - v * a - 1)))
    rw [dirScore]
    linarith
  · have h1 : Tendsto (fun u : ℝ ↦ u * exp (-u)) atTop (𝓝 0) := by
      simpa using tendsto_pow_mul_exp_neg_atTop_nhds_zero 1
    have h2 := (tendsto_exp_neg_atTop_nhds_zero.const_mul (v * a - psi a))
    have h3 := h1.add h2
    rw [mul_zero, add_zero] at h3
    obtain ⟨u, hu, hu'⟩ := ((h3.eventually (gt_mem_nhds hv)).and
      (eventually_ge_atTop (-log v))).exists
    refine ⟨u, hu', ?_⟩
    have h4 := mul_lt_mul_of_pos_right hu (exp_pos u)
    have h5 : exp (-u) * exp u = 1 := by rw [← exp_add]; simp
    have h6 : (u * exp (-u) + (v * a - psi a) * exp (-u)) * exp u = u + (v * a - psi a) := by
      linear_combination (u + (v * a - psi a)) * h5
    rw [h6] at h4
    rw [dirScore]
    linarith

/-- The pivot inequality gives, for each shape and each positive log-rate speed, one affine
correction that works on all intervals simultaneously. -/
private theorem all_intervals (hP : PivotInequality) {a v : ℝ} (ha : 0 < a) (hv : 0 < v) :
    ∃ lam mu : ℝ, ∀ l h : ℝ, l < h →
      ((cdfDir2 a v h - lam * cdfDir a v h - mu * densLog (a, h)) -
        (cdfDir2 a v l - lam * cdfDir a v l - mu * densLog (a, l))) *
        (cdfLog (a, h) - cdfLog (a, l)) < (cdfDir a v h - cdfDir a v l) ^ 2 := by
  obtain ⟨c, hc, hs⟩ := exists_pivot ha hv
  have hp := densLog_pos ha c
  have hvc : v = pivotSpeed a c := by
    rw [pivotSpeed, eq_div_iff hp.ne']
    rw [cdfDir] at hc
    linarith
  subst hvc
  have hμ : rateMult a c * densLog (a, c) = cdfDir2 a (pivotSpeed a c) c :=
    div_mul_cancel₀ _ hp.ne'
  have hL : dirMult a c * dirScore a (pivotSpeed a c) c =
      dirScore a (pivotSpeed a c) c ^ 2 - deriv psi a + 2 * pivotSpeed a c -
        pivotSpeed a c ^ 2 * exp c - rateMult a c * (a - exp c) := div_mul_cancel₀ _ hs.ne'
  refine ⟨dirMult a c, rateMult a c, fun l h hlh ↦ ?_⟩
  refine interval_core (F := fun t ↦ cdfLog (a, t)) (A := cdfDir a (pivotSpeed a c))
    (B := remainder a c) (p := fun t ↦ densLog (a, t)) (s := dirScore a (pivotSpeed a c))
    (g := bound a c) (c := c) (densLog_pos ha) (cdfLog_has ha) (cdfDir_has ha _) ?_
    (dirScore_has a _ c).differentiableAt ?_ hc ?_ ?_ hs.ne' (fun u hu ↦ hP a ha c u hu) hlh
  · intro u
    have h : HasDerivAt (remainder a c) (densLog (a, u) * (dirScore a (pivotSpeed a c) u ^ 2 -
        deriv psi a + 2 * pivotSpeed a c - pivotSpeed a c ^ 2 * exp u) -
        dirMult a c * (densLog (a, u) * dirScore a (pivotSpeed a c) u) -
        rateMult a c * (densLog (a, u) * (a - exp u))) u :=
      ((cdfDir2_has ha (pivotSpeed a c) u).sub
        ((cdfDir_has ha (pivotSpeed a c) u).const_mul (dirMult a c))).sub
        ((densLog_has (a := a) u).const_mul (rateMult a c))
    convert h using 1
    unfold bound
    ring
  · unfold bound
    have h1 := (dirScore_has a (pivotSpeed a c) c).differentiableAt
    have h2 := (hasDerivAt_exp c).differentiableAt
    exact (((differentiableAt_const _).add (h2.const_mul _)).add (h1.const_mul _)).add
      (((differentiableAt_const _).sub h2).const_mul _)
  · rw [remainder, hc, ← hμ]
    ring
  · rw [bound, hL]
    ring

/-! ### Cells -/

/-- Increment over the cell `k` of a function of the log argument vanishing at `-∞`. -/
private def jump (k : ℕ) (f : ℝ → ℝ) (u : ℝ) : ℝ :=
  f (u + log (k + 1)) - if k = 0 then 0 else f (u + log k)

private theorem edges {k : ℕ} (hk : k ≠ 0) (u : ℝ) : u + log k < u + log (k + 1) := by
  have h : (0 : ℝ) < k := by exact_mod_cast Nat.pos_of_ne_zero hk
  linarith [log_lt_log h (lt_add_one (k : ℝ))]

private theorem cell_jump {a : ℝ} (ha : 0 < a) (u : ℝ) (k : ℕ) :
    cellProb a (exp u) k = jump k (fun t ↦ cdfLog (a, t)) u := by
  have hexp (m : ℝ) (hm : 0 < m) : m * exp u = exp (u + log m) := by
    rw [exp_add, exp_log hm, mul_comm]
  rw [cellProb, jump, cdfLog, hexp _ (by positivity)]
  congr 1
  split_ifs with hk
  · rw [hk, Nat.cast_zero, zero_mul, AE17DGamma.cdf_eq_interval ha le_rfl,
      intervalIntegral.integral_same]
  · rw [cdfLog, hexp _ (by exact_mod_cast Nat.pos_of_ne_zero hk)]

private theorem cell_curvature (hP : PivotInequality) {a v : ℝ} (ha : 0 < a) (hv : 0 < v) :
    ∃ lam mu : ℝ, ∀ (k : ℕ) (u : ℝ),
      jump k (cdfDir2 a v) u * cellProb a (exp u) k - jump k (cdfDir a v) u ^ 2 ≤
        (lam * jump k (cdfDir a v) u + mu * jump k (fun t ↦ densLog (a, t)) u) *
          cellProb a (exp u) k ∧
      (k ≠ 0 → jump k (cdfDir2 a v) u * cellProb a (exp u) k - jump k (cdfDir a v) u ^ 2 <
        (lam * jump k (cdfDir a v) u + mu * jump k (fun t ↦ densLog (a, t)) u) *
          cellProb a (exp u) k) := by
  obtain ⟨lam, mu, h⟩ := all_intervals hP ha hv
  have hpos : ∀ (k : ℕ) (u : ℝ), k ≠ 0 →
      jump k (cdfDir2 a v) u * cellProb a (exp u) k - jump k (cdfDir a v) u ^ 2 <
        (lam * jump k (cdfDir a v) u + mu * jump k (fun t ↦ densLog (a, t)) u) *
          cellProb a (exp u) k := by
    intro k u hk
    have := h _ _ (edges hk u)
    rw [cell_jump ha]
    simp only [jump, ite_eq_right hk]
    linarith
  refine ⟨lam, mu, fun k u ↦ ⟨?_, hpos k u⟩⟩
  rcases eq_or_ne k 0 with rfl | hk
  · rw [cell_jump ha]
    simp only [jump, ite_true, sub_zero]
    set t := u + log ((0 : ℕ) + 1)
    have hd : Tendsto (fun l ↦ densLog (a, l)) atBot (𝓝 0) := by
      simpa using linear_exp_bot ha 0 1
    have h1 : Tendsto (fun l ↦ ((cdfDir2 a v t - lam * cdfDir a v t - mu * densLog (a, t)) -
        (cdfDir2 a v l - lam * cdfDir a v l - mu * densLog (a, l))) *
        (cdfLog (a, t) - cdfLog (a, l))) atBot (𝓝 _) :=
      ((((cdfDir2_bot ha v).sub ((cdfDir_bot ha v).const_mul lam)).sub
        (hd.const_mul mu)).const_sub _).mul ((cdfLog_bot ha).const_sub _)
    have h2 : Tendsto (fun l ↦ (cdfDir a v t - cdfDir a v l) ^ 2) atBot (𝓝 _) :=
      ((cdfDir_bot ha v).const_sub _).pow 2
    have h3 := le_of_tendsto_of_tendsto h1 h2 (by
      filter_upwards [Iio_mem_atBot t] with l hl
      exact (h l t hl).le)
    simp only [mul_zero, sub_zero] at h3
    linarith
  · exact (hpos k u hk).le

/-- The log-rate score of every cell strictly increases with the shape. -/
private theorem cell_mixed {a : ℝ} (ha : 0 < a) (k : ℕ) (u : ℝ) :
    0 < jump k (fun t ↦ densLog (a, t) * (t - psi a)) u * cellProb a (exp u) k -
      jump k (cdfShape a) u * jump k (fun t ↦ densLog (a, t)) u := by
  have hd : ∀ w t, HasDerivAt (fun t ↦ cdfShape a t - (w - psi a) * cdfLog (a, t))
      (densLog (a, t) * (t - w)) t := fun w t ↦ by
    convert (cdfShape_has ha t).sub ((cdfLog_has ha t).const_mul (w - psi a)) using 1
    ring
  have hc : ∀ w, Continuous (fun t ↦ cdfShape a t - (w - psi a) * cdfLog (a, t)) := fun w ↦
    continuous_iff_continuousAt.mpr fun t ↦ (hd w t).continuousAt
  have hup : ∀ h, StrictAntiOn (fun t ↦ cdfShape a t - (h - psi a) * cdfLog (a, t)) (Iic h) := by
    intro h
    apply strictAntiOn_of_deriv_neg (convex_Iic h) (hc h).continuousOn
    intro t ht
    rw [interior_Iic] at ht
    rw [(hd h t).deriv]
    exact mul_neg_of_pos_of_neg (densLog_pos ha t) (sub_neg.mpr ht)
  rw [cell_jump ha]
  have hph := densLog_pos ha (u + log (k + 1))
  rcases eq_or_ne k 0 with rfl | hk
  · simp only [jump, ite_true, sub_zero]
    set t := u + log ((0 : ℕ) + 1)
    have hlim : Tendsto (fun s ↦ cdfShape a s - (t - psi a) * cdfLog (a, s)) atBot (𝓝 0) := by
      simpa [cdfShape, X] using (X_cdfLog_bot ha).sub ((cdfLog_bot ha).const_mul (t - psi a))
    have h1 : cdfShape a (t - 1) - (t - psi a) * cdfLog (a, t - 1) ≤ 0 := by
      apply ge_of_tendsto hlim
      filter_upwards [Iic_mem_atBot (t - 1)] with s hs
      exact (hup t).antitoneOn (show s ≤ t by linarith [mem_Iic.mp hs])
        (show t - 1 ≤ t by linarith) hs
    have h2 := hup t (show t - 1 ≤ t by linarith) (le_refl t) (by linarith)
    simp only at h2
    nlinarith
  · have hlh := edges hk u
    simp only [jump, ite_eq_right hk]
    set t := u + log ((k : ℝ) + 1)
    set l := u + log (k : ℝ)
    have hpl := densLog_pos ha l
    have h1 := hup t hlh.le (le_refl t) hlh
    have hlow : StrictMonoOn (fun s ↦ cdfShape a s - (l - psi a) * cdfLog (a, s)) (Ici l) := by
      apply strictMonoOn_of_deriv_pos (convex_Ici l) (hc l).continuousOn
      intro s hs
      rw [interior_Ici] at hs
      rw [(hd l s).deriv]
      exact mul_pos (densLog_pos ha s) (sub_pos.mpr hs)
    have h2 := hlow (le_refl l) hlh.le hlh
    simp only at h1 h2
    have h3 := mul_pos hph (sub_pos.mpr h1)
    have h4 := mul_pos hpl (sub_pos.mpr h2)
    nlinarith

/-! ### The profile -/

variable {n : ℕ}

private def cellLog (k : ℕ) (z : ℝ × ℝ) : ℝ := log (cellProb z.1 (exp z.2) k)

private theorem cellLog_analytic {a : ℝ} (ha : 0 < a) (u : ℝ) (k : ℕ) :
    AnalyticAt ℝ (cellLog k) (a, u) := by
  have hp : 0 < (fun p : ℝ × ℝ ↦ cellProb p.1 (exp p.2) k) (a, u) :=
    AE17DGamma.cell_pos ha (exp_pos u) k
  exact AnalyticAt.comp (g := log) (f := fun p : ℝ × ℝ ↦ cellProb p.1 (exp p.2) k)
    (analyticAt_log hp) (AE17DGamma.cell_analytic ha u k)

private theorem jump_shape {f : ℝ → ℝ → ℝ} {f' : ℝ → ℝ} {a : ℝ} (k : ℕ) (u : ℝ)
    (h : ∀ t, HasDerivAt (fun b ↦ f b t) (f' t) a) :
    HasDerivAt (fun b ↦ jump k (f b) u) (jump k f' u) a := by
  unfold jump
  split_ifs
  · simpa using h (u + log (k + 1))
  · exact (h _).sub (h _)

private theorem jump_rate {f f' : ℝ → ℝ} (k : ℕ) (u : ℝ) (h : ∀ t, HasDerivAt f (f' t) t) :
    HasDerivAt (jump k f) (jump k f' u) u := by
  have hs : ∀ c : ℝ, HasDerivAt (fun t ↦ f (t + c)) (f' (u + c)) u := fun c ↦
    (h (u + c)).comp_add_const u c
  change HasDerivAt (fun t ↦ jump k f t) _ _
  unfold jump
  split_ifs
  · simpa using hs (log (k + 1))
  · exact (hs _).sub (hs _)

private theorem cell_shape_has {a : ℝ} (ha : 0 < a) (k : ℕ) (u : ℝ) :
    HasDerivAt (fun b ↦ cellProb b (exp u) k) (jump k (cdfShape a) u) a := by
  apply (jump_shape (f := fun b t ↦ cdfLog (b, t)) k u
    fun t ↦ X_has (cdfLog_analytic ha t)).congr_of_eventuallyEq
  filter_upwards [Ioi_mem_nhds ha] with b hb
  exact cell_jump hb u k

private theorem cell_rate_has {a : ℝ} (ha : 0 < a) (k : ℕ) (u : ℝ) :
    HasDerivAt (fun t ↦ cellProb a (exp t) k) (jump k (fun t ↦ densLog (a, t)) u) u := by
  have h := jump_rate k u (cdfLog_has ha)
  exact h.congr_of_eventuallyEq (Eventually.of_forall fun t ↦ cell_jump ha t k)

private theorem X_cellLog {a : ℝ} (ha : 0 < a) (k : ℕ) (u : ℝ) :
    X (cellLog k) (a, u) = jump k (cdfShape a) u / cellProb a (exp u) k :=
  ((cell_shape_has ha k u).log (AE17DGamma.cell_pos ha (exp_pos u) k).ne').deriv

private theorem Y_cellLog {a : ℝ} (ha : 0 < a) (k : ℕ) (u : ℝ) :
    Y (cellLog k) (a, u) = jump k (fun t ↦ densLog (a, t)) u / cellProb a (exp u) k :=
  ((cell_rate_has ha k u).log (AE17DGamma.cell_pos ha (exp_pos u) k).ne').deriv

private theorem X_X_cellLog {a : ℝ} (ha : 0 < a) (k : ℕ) (u : ℝ) :
    X (X (cellLog k)) (a, u) = (jump k (cdfShape2 a) u * cellProb a (exp u) k -
      jump k (cdfShape a) u * jump k (cdfShape a) u) / cellProb a (exp u) k ^ 2 := by
  rw [X_congr (g := fun z ↦ jump k (cdfShape z.1) z.2 / cellProb z.1 (exp z.2) k) ha u
    fun b hb ↦ X_cellLog hb k u]
  exact ((jump_shape (f := cdfShape) k u
    fun t ↦ X_has (X_analytic (cdfLog_analytic ha t))).div (cell_shape_has ha k u)
    (AE17DGamma.cell_pos ha (exp_pos u) k).ne').deriv

private theorem Y_X_cellLog {a : ℝ} (ha : 0 < a) (k : ℕ) (u : ℝ) :
    Y (X (cellLog k)) (a, u) = (jump k (fun t ↦ densLog (a, t) * (t - psi a)) u *
      cellProb a (exp u) k - jump k (cdfShape a) u * jump k (fun t ↦ densLog (a, t)) u) /
        cellProb a (exp u) k ^ 2 := by
  have he : (fun t ↦ X (cellLog k) (a, t)) =
      fun t ↦ jump k (cdfShape a) t / cellProb a (exp t) k := funext fun t ↦ X_cellLog ha k t
  change deriv (fun t ↦ X (cellLog k) (a, t)) u = _
  rw [he]
  exact ((jump_rate k u (cdfShape_has ha)).div (cell_rate_has ha k u)
    (AE17DGamma.cell_pos ha (exp_pos u) k).ne').deriv

private theorem Y_Y_cellLog {a : ℝ} (ha : 0 < a) (k : ℕ) (u : ℝ) :
    Y (Y (cellLog k)) (a, u) = (jump k (fun t ↦ densLog (a, t) * (a - exp t)) u *
      cellProb a (exp u) k - jump k (fun t ↦ densLog (a, t)) u *
        jump k (fun t ↦ densLog (a, t)) u) / cellProb a (exp u) k ^ 2 := by
  have he : (fun t ↦ Y (cellLog k) (a, t)) =
      fun t ↦ jump k (fun t ↦ densLog (a, t)) t / cellProb a (exp t) k :=
    funext fun t ↦ Y_cellLog ha k t
  change deriv (fun t ↦ Y (cellLog k) (a, t)) u = _
  rw [he]
  exact ((jump_rate k u (densLog_has (a := a))).div (cell_rate_has ha k u)
    (AE17DGamma.cell_pos ha (exp_pos u) k).ne').deriv

private theorem jump_dir (a d : ℝ) (k : ℕ) (u : ℝ) :
    jump k (cdfDir a d) u = jump k (cdfShape a) u + d * jump k (fun t ↦ densLog (a, t)) u := by
  simp only [jump, cdfDir]
  split_ifs <;> ring

private theorem jump_dir2 (a d : ℝ) (k : ℕ) (u : ℝ) :
    jump k (cdfDir2 a d) u = jump k (cdfShape2 a) u +
      2 * d * jump k (fun t ↦ densLog (a, t) * (t - psi a)) u +
      d ^ 2 * jump k (fun t ↦ densLog (a, t) * (a - exp t)) u := by
  simp only [jump, cdfDir2]
  split_ifs <;> ring

/-- The one-cell curvature inequality for the log cell probabilities. -/
private theorem cellLog_curvature (hP : PivotInequality) {a d : ℝ} (ha : 0 < a) (hd : 0 < d) :
    ∃ lam mu : ℝ, ∀ (k : ℕ) (u : ℝ),
      X (X (cellLog k)) (a, u) + 2 * d * Y (X (cellLog k)) (a, u) +
          d ^ 2 * Y (Y (cellLog k)) (a, u) ≤
        lam * (X (cellLog k) (a, u) + d * Y (cellLog k) (a, u)) + mu * Y (cellLog k) (a, u) ∧
      (k ≠ 0 → X (X (cellLog k)) (a, u) + 2 * d * Y (X (cellLog k)) (a, u) +
          d ^ 2 * Y (Y (cellLog k)) (a, u) <
        lam * (X (cellLog k) (a, u) + d * Y (cellLog k) (a, u)) +
          mu * Y (cellLog k) (a, u)) := by
  obtain ⟨lam, mu, h⟩ := cell_curvature hP ha hd
  refine ⟨lam, mu, fun k u ↦ ?_⟩
  have hp := AE17DGamma.cell_pos ha (exp_pos u) k
  have h1 := h k u
  have hl : X (X (cellLog k)) (a, u) + 2 * d * Y (X (cellLog k)) (a, u) +
      d ^ 2 * Y (Y (cellLog k)) (a, u) = (jump k (cdfDir2 a d) u * cellProb a (exp u) k -
        jump k (cdfDir a d) u ^ 2) / cellProb a (exp u) k ^ 2 := by
    rw [X_X_cellLog ha, Y_X_cellLog ha, Y_Y_cellLog ha, jump_dir, jump_dir2]
    ring
  have hr : lam * (X (cellLog k) (a, u) + d * Y (cellLog k) (a, u)) +
      mu * Y (cellLog k) (a, u) = (lam * jump k (cdfDir a d) u +
        mu * jump k (fun t ↦ densLog (a, t)) u) * cellProb a (exp u) k /
          cellProb a (exp u) k ^ 2 := by
    rw [X_cellLog ha, Y_cellLog ha, jump_dir]
    field_simp
  rw [hl, hr]
  exact ⟨div_le_div_of_nonneg_right h1.1 (sq_nonneg _),
    fun hk ↦ div_lt_div_of_pos_right (h1.2 hk) (pow_pos hp 2)⟩

private theorem X_sum {ι : Type*} (s : Finset ι) {f : ι → ℝ × ℝ → ℝ} {z : ℝ × ℝ}
    (h : ∀ i, AnalyticAt ℝ (f i) z) : X (fun w ↦ ∑ i ∈ s, f i w) z = ∑ i ∈ s, X (f i) z :=
  (HasDerivAt.fun_sum fun i _ ↦ X_has (h i)).deriv

private theorem Y_sum {ι : Type*} (s : Finset ι) {f : ι → ℝ × ℝ → ℝ} {z : ℝ × ℝ}
    (h : ∀ i, AnalyticAt ℝ (f i) z) : Y (fun w ↦ ∑ i ∈ s, f i w) z = ∑ i ∈ s, Y (f i) z :=
  (HasDerivAt.fun_sum fun i _ ↦ Y_has (h i)).deriv

private theorem value_sums (x : Fin n → ℕ) {a : ℝ} (ha : 0 < a) (u : ℝ) :
    X (AE17DGamma.value x) (a, u) = ∑ i, X (cellLog (x i)) (a, u) ∧
    Y (AE17DGamma.value x) (a, u) = ∑ i, Y (cellLog (x i)) (a, u) ∧
    X (X (AE17DGamma.value x)) (a, u) = ∑ i, X (X (cellLog (x i))) (a, u) ∧
    Y (X (AE17DGamma.value x)) (a, u) = ∑ i, Y (X (cellLog (x i))) (a, u) ∧
    Y (Y (AE17DGamma.value x)) (a, u) = ∑ i, Y (Y (cellLog (x i))) (a, u) := by
  have hv : AE17DGamma.value x = fun z ↦ ∑ i, cellLog (x i) z := rfl
  have hL : ∀ b > 0, ∀ t, ∀ i, AnalyticAt ℝ (cellLog (x i)) (b, t) := fun b hb t i ↦
    cellLog_analytic hb t (x i)
  have eX : ∀ b > 0, ∀ t, X (AE17DGamma.value x) (b, t) = ∑ i, X (cellLog (x i)) (b, t) := by
    intro b hb t
    rw [hv]
    exact X_sum (f := fun i ↦ cellLog (x i)) Finset.univ (hL b hb t)
  have eY : ∀ b > 0, ∀ t, Y (AE17DGamma.value x) (b, t) = ∑ i, Y (cellLog (x i)) (b, t) := by
    intro b hb t
    rw [hv]
    exact Y_sum (f := fun i ↦ cellLog (x i)) Finset.univ (hL b hb t)
  refine ⟨eX a ha u, eY a ha u, ?_, ?_, ?_⟩
  · rw [X_congr (g := fun z ↦ ∑ i, X (cellLog (x i)) z) ha u fun b hb ↦ eX b hb u]
    exact X_sum (f := fun i ↦ X (cellLog (x i))) Finset.univ fun i ↦ X_analytic (hL a ha u i)
  · have he : (fun t ↦ X (AE17DGamma.value x) (a, t)) = fun t ↦ ∑ i, X (cellLog (x i)) (a, t) :=
      funext (eX a ha)
    have h := Y_sum (f := fun i ↦ X (cellLog (x i))) Finset.univ fun i ↦ X_analytic (hL a ha u i)
    rw [← h]
    exact congrArg (fun g ↦ deriv g u) he
  · have he : (fun t ↦ Y (AE17DGamma.value x) (a, t)) = fun t ↦ ∑ i, Y (cellLog (x i)) (a, t) :=
      funext (eY a ha)
    have h := Y_sum (f := fun i ↦ Y (cellLog (x i))) Finset.univ fun i ↦ Y_analytic (hL a ha u i)
    rw [← h]
    exact congrArg (fun g ↦ deriv g u) he

/-- At a critical shape the profile derivative has a strictly negative derivative. -/
private theorem profile_crossing (hP : PivotInequality) {x : Fin n → ℕ} (hx : ∃ i, 0 < x i) {a : ℝ}
    (ha : 0 < a) (h0 : deriv (AE17DGamma.profile x) a = 0) :
    ∃ c < 0, HasDerivAt (deriv (AE17DGamma.profile x)) c a := by
  let V := AE17DGamma.value x
  let U := fun b ↦ log (AE17DGamma.rate x b)
  have hV : ∀ b > 0, ∀ t, AnalyticAt ℝ V (b, t) := fun b hb t ↦ AE17DGamma.value_analytic x hb t
  have hU := (AE17DGamma.log_rate_analytic hx ha).differentiableAt.hasDerivAt
  set d := deriv U a
  have hY0 : ∀ b > 0, Y V (b, U b) = 0 := fun b hb ↦ by
    rw [Y_eq (hV b hb _)]
    exact AE17DGamma.score_rate hx hb
  have hX0 : ∀ b > 0, deriv (AE17DGamma.profile x) b = X V (b, U b) := fun b hb ↦ by
    have hr := (AE17DGamma.rate_spec hx hb).1
    rw [AE17DGamma.profile_derivative hx hb, AE17DGamma.shapeScore,
      (AE17DGamma.shapeScore_derivative x hb hr).deriv, X_eq (hV b hb _)]
  have hXa : X V (a, U a) = 0 := (hX0 a ha).symm.trans h0
  -- implicit derivative of the rate
  have hrate : Y (X V) (a, U a) + d * Y (Y V) (a, U a) = 0 := by
    have h1 := graph_has (U := U) (Y_analytic (hV a ha _)) hU
    rw [XY_comm (hV a ha _)] at h1
    apply h1.unique
    apply (hasDerivAt_const a (0 : ℝ)).congr_of_eventuallyEq
    filter_upwards [Ioi_mem_nhds ha] with b hb
    exact hY0 b hb
  -- sums over the sample
  obtain ⟨eX, eY, eXX, eYX, eYY⟩ := value_sums x ha (U a)
  obtain ⟨i, hi⟩ := id hx
  have hmix : 0 < Y (X V) (a, U a) := by
    rw [eYX]
    refine Finset.sum_pos (fun j _ ↦ ?_) ⟨i, Finset.mem_univ i⟩
    rw [Y_X_cellLog ha]
    exact div_pos (cell_mixed ha _ _) (pow_pos (AE17DGamma.cell_pos ha (exp_pos _) _) 2)
  have hYY : Y (Y V) (a, U a) < 0 := by
    obtain ⟨c, hc, hd⟩ := AE17DGamma.score_curvature x i ha (U a)
    have he : (fun t ↦ Y V (a, t)) = fun t ↦ AE17DGamma.score x (a, t) :=
      funext fun t ↦ Y_eq (hV a ha t)
    change deriv (fun t ↦ Y V (a, t)) (U a) < 0
    rw [he, hd.deriv]
    exact hc
  have hd : 0 < d := by
    by_contra! hn
    nlinarith [mul_nonneg_of_nonpos_of_nonpos hn hYY.le]
  refine ⟨X (X V) (a, U a) + d * Y (X V) (a, U a), ?_, ?_⟩
  · obtain ⟨lam, mu, hc⟩ := cellLog_curvature hP ha hd
    have hs := Finset.sum_lt_sum (s := Finset.univ) (fun j _ ↦ (hc (x j) (U a)).1)
      ⟨i, Finset.mem_univ i, (hc (x i) (U a)).2 hi.ne'⟩
    simp only [Finset.sum_add_distrib, ← Finset.mul_sum] at hs
    rw [← eXX, ← eYX, ← eYY, ← eX, ← eY, hXa, hY0 a ha] at hs
    have h1 : d * (Y (X V) (a, U a) + d * Y (Y V) (a, U a)) = 0 := by rw [hrate, mul_zero]
    linarith
  · apply (graph_has (U := U) (X_analytic (hV a ha _)) hU).congr_of_eventuallyEq
    filter_upwards [Ioi_mem_nhds ha] with b hb
    exact hX0 b hb

/-- A differentiable function on an interval whose derivative is negative at each of its zeros
has at most one zero. -/
private theorem one_zero {f f' : ℝ → ℝ} {a b : ℝ} (hab : a < b)
    (hd : ∀ t ∈ Icc a b, HasDerivAt f (f' t) t) (hn : ∀ t ∈ Icc a b, f t = 0 → f' t < 0)
    (ha : f a = 0) (hb : f b = 0) : False := by
  have hle : ∀ t ∈ Icc a b, f t ≤ 0 := by
    intro t ht
    apply image_le_of_deriv_right_lt_deriv_boundary (B := fun _ ↦ (0 : ℝ)) (B' := fun _ ↦ 0)
      (fun s hs ↦ (hd s hs).continuousAt.continuousWithinAt)
      (fun s hs ↦ (hd s (Ico_subset_Icc_self hs)).hasDerivWithinAt) ha.le
      (fun s ↦ hasDerivAt_const s 0) (fun s hs h ↦ hn s (Ico_subset_Icc_self hs) h) ht
  have hbm : b ∈ Icc a b := right_mem_Icc.mpr hab.le
  have h1 := (hasDerivWithinAt_iff_tendsto_slope' (s := Iio b) (by simp)).mp
    (hd b hbm).hasDerivWithinAt
  have h2 : 0 ≤ f' b := by
    apply ge_of_tendsto h1
    filter_upwards [Ioo_mem_nhdsLT hab] with t ht
    rw [slope_def_field, hb, sub_zero]
    exact div_nonneg_of_nonpos (hle t (Ioo_subset_Icc_self ht)) (sub_neg.mpr ht.2).le
  exact absurd (hn b hbm hb) h2.not_gt

/-- **Conditional on `PivotInequality`.** A sample with a positive count has at most one critical
shape of the profile log likelihood. -/
theorem critical_shape_unique (hP : PivotInequality) {x : Fin n → ℕ} (hx : ∃ i, 0 < x i) {a b : ℝ}
    (ha : 0 < a) (hb : 0 < b) (h1 : deriv (AE17DGamma.profile x) a = 0)
    (h2 : deriv (AE17DGamma.profile x) b = 0) : a = b := by
  have key : ∀ a b : ℝ, 0 < a → a < b → deriv (AE17DGamma.profile x) a = 0 →
      deriv (AE17DGamma.profile x) b = 0 → False := by
    intro a b ha hab h1 h2
    have hd : ∀ t ∈ Icc a b, HasDerivAt (deriv (AE17DGamma.profile x))
        (deriv (deriv (AE17DGamma.profile x)) t) t := fun t ht ↦
      (AE17DGamma.profile_analytic hx t
        (mem_Ioi.mpr (ha.trans_le ht.1))).deriv.differentiableAt.hasDerivAt
    refine one_zero hab hd (fun t ht h0 ↦ ?_) h1 h2
    obtain ⟨c, hc, hc'⟩ := profile_crossing hP hx (ha.trans_le ht.1) h0
    rwa [hc'.deriv]
  rcases lt_trichotomy a b with h | h | h
  · exact (key a b ha h h1 h2).elim
  · exact h
  · exact (key b a hb h h2 h1).elim

/-- **Conditional on `PivotInequality`.** For counts of range at least two there is exactly one
joint stationary point of the likelihood over all positive shapes and rates. -/
theorem stationary_unique_of_pivotInequality (hP : PivotInequality) (x : Fin n → ℕ)
    (hx : ∃ i j, x i + 1 < x j) :
    ∃! p : ℝ × ℝ, 0 < p.1 ∧ 0 < p.2 ∧
      AE17DGamma.shapeScore x p.1 p.2 = 0 ∧ AE17DGamma.rateScore x p.1 p.2 = 0 := by
  obtain ⟨i, j, hij⟩ := hx
  have hj : ∃ k, 0 < x k := ⟨j, by omega⟩
  obtain ⟨p, hp⟩ := (AE17DGamma.finite_procedure hij).2.1
  have hc := AE17DGamma.maximizers_subset_candidates hij hp
  refine ⟨p, ⟨hp.1, hp.2.1, hc.2.2⟩, ?_⟩
  rintro ⟨b, t⟩ ⟨hb, ht, h1, h2⟩
  have e1 : p.2 = AE17DGamma.rate x p.1 :=
    (AE17DGamma.rateScore_eq_zero_iff hj hp.1 hp.2.1).mp hc.2.2.2
  have e2 : t = AE17DGamma.rate x b := (AE17DGamma.rateScore_eq_zero_iff hj hb ht).mp h2
  have h3 : b = p.1 := critical_shape_unique hP hj hb hp.1
    (by rw [AE17DGamma.profile_derivative hj hb, ← e2]; exact h1)
    (by rw [AE17DGamma.profile_derivative hj hp.1, ← e1]; exact hc.2.2.1)
  exact Prod.ext h3 (by rw [e1, ← h3]; exact e2)

/-- **Conditional on `PivotInequality`.** For counts of range at least two there is exactly one
global maximizer of the likelihood over all positive shapes and rates. -/
theorem unique_maximizer_of_pivotInequality (hP : PivotInequality) (x : Fin n → ℕ)
    (hx : ∃ i j, x i + 1 < x j) : ∃! p, p ∈ AE17DGamma.maximizers x := by
  obtain ⟨i, j, hij⟩ := id hx
  obtain ⟨p, hp⟩ := (AE17DGamma.finite_procedure hij).2.1
  refine ⟨p, hp, fun q hq ↦ ?_⟩
  have hc := fun r hr ↦ AE17DGamma.maximizers_subset_candidates hij (x := x) (a := r) hr
  exact (stationary_unique_of_pivotInequality hP x hx).unique
    ⟨hq.1, hq.2.1, (hc q hq).2.2⟩ ⟨hp.1, hp.2.1, (hc p hp).2.2⟩

/-- **Conditional on `PivotInequality`.** A nonempty sample has a global maximizer exactly when it
has exactly one, and exactly when its counts have range at least two. -/
theorem existsUnique_maximizer_iff_of_pivotInequality (hP : PivotInequality) (hn : 0 < n)
    (x : Fin n → ℕ) :
    ((∃! p, p ∈ AE17DGamma.maximizers x) ↔ ∃ i j, x i + 1 < x j) ∧
      ((AE17DGamma.maximizers x).Nonempty ↔ ∃! p, p ∈ AE17DGamma.maximizers x) := by
  have h := AE17DGamma.maximizers_nonempty_iff hn x
  have hu := unique_maximizer_of_pivotInequality hP x
  exact ⟨⟨fun hp ↦ h.mp hp.exists, hu⟩, ⟨fun hp ↦ hu (h.mp hp), fun hp ↦ hp.exists⟩⟩

end

end UnivariateML.AE17DGammaUnique

end
