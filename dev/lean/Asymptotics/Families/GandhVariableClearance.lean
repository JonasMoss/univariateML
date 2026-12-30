module

public import Asymptotics.Families.GandhVariableBoundary
import all UnivariateML.Family.GandhZero
import all Asymptotics.Families.GandhTailModel
import Mathlib.Analysis.Calculus.MeanValue
import all Asymptotics.Families.GandhBoundaryTaylor

/-!
# Support clearance with varying skew

Differentiate the base with respect to skew on a bounded interval.
The resulting exponential bound leaves the perturbed unit quantiles
on either side of the true observation for sufficiently small changes
relative to the normal observation.

## Deviations

The permitted radius depends on the observation.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport

open Asymptotics.GandhSkew

namespace Asymptotics.GandhVariable.Boundary

noncomputable section

variable {p q u v : E} {x z : ℝ}

open GandhBoundary (W W_const W_add W_ge W_mono W_sq)

theorem coord_bound (u p : E) (i : Fin 4) : |u i - p i| ≤ ‖u - p‖ :=
  (Real.norm_eq_abs _).symm.trans_le (PiLp.norm_apply_le (u-p) i)

theorem skew_deriv (g z : ℝ) : HasDerivAt (fun y ↦ B y z) (G g z) g := by
  simp only [B, UnivariateML.GandhSkew.dslope_eq]
  have h := ((a0 (g*z)).differentiableAt.hasDerivAt.comp g
    ((hasDerivAt_id' g).mul_const z)).const_mul z
  refine h.congr_deriv ?_
  simp [G, d1]
  ring

theorem partial_bound (g : ℝ) :
    ∃ A > 0, ∀ z w t, |w| ≤ 1+|z| → |t - g| ≤ 1 →
      |B t w| ≤ W A z ∧ |G t w| ≤ W A z := by
  obtain ⟨C, hC, hb⟩ := bound
  let H := 1 + |g|
  have hH : 0 < H := by unfold H; positivity
  refine ⟨2 + (|C| + H), by positivity, fun z w t hw htg ↦ ?_⟩
  have ht : |t| ≤ H := by
    have h := abs_add_le (t-g) g
    rw [sub_add_cancel] at h
    exact h.trans (add_le_add htg le_rfl)
  constructor
  · refine (GandhZero.growth t w).trans (exp_le_exp.mpr ?_)
    exact mul_le_mul (by linarith [abs_nonneg C]) hw (abs_nonneg w) (by positivity)
  · have hx : |d1 (t*w)| ≤ W (|C| + H) z := by
      rw [W_add]
      have h : |d1 (t*w)| ≤ C * exp |t*w| := by
        linarith [hb (t*w), abs_nonneg (d0 (t*w)), abs_nonneg (d2 (t*w))]
      apply h.trans
      refine mul_le_mul (W_const C _) (exp_le_exp.mpr ?_) (exp_pos _).le (exp_pos _).le
      rw [abs_mul]
      exact mul_le_mul ht hw (abs_nonneg w) hH.le
    have hy : |w|^2 ≤ W 2 z := by
      have h : |w| ≤ W 1 z := by
        unfold W
        linarith [add_one_le_exp (1*(1+|z|))]
      simpa only [W_sq, mul_one] using pow_le_pow_left₀ (abs_nonneg _) h 2
    rw [G, abs_mul, abs_pow, W_add]
    exact mul_le_mul hy hx (abs_nonneg _) (exp_pos _).le

theorem skew_lipschitz {w t g A : ℝ}
    (h : ∀ u, |u - g| ≤ 1 → |G u w| ≤ A) (ht : |t - g| ≤ 1) :
    |B t w - B g w| ≤ A * |t - g| := by
  have hx := Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le
    (s := Metric.closedBall g 1)
    (fun u _ ↦ (skew_deriv u w).hasFDerivAt.hasFDerivWithinAt)
    (fun u hu ↦ by
      have hx : |u - g| ≤ 1 := by simpa [Metric.mem_closedBall, Real.dist_eq] using hu
      simpa [Real.norm_eq_abs] using h u hx)
    (convex_closedBall g 1) (Metric.mem_closedBall_self zero_le_one)
    (show t ∈ Metric.closedBall g 1 by simpa [Metric.mem_closedBall, Real.dist_eq])
  simpa only [Real.norm_eq_abs] using hx

theorem displacement (p : E) :
    ∃ c > 0, ∀ z w (u : E), |w| ≤ 1+|z| → ‖u-p‖ ≤ 1 →
      |(u 0 + u 1 * B (u 3) w) - (p 0 + p 1 * B (p 3) w)| ≤ W c z * ‖u-p‖ := by
  obtain ⟨A, hA, h⟩ := partial_bound (p 3)
  let C := 2 + |p 1|
  refine ⟨|C| + A, by positivity, fun z w u hw hu ↦ ?_⟩
  have hg := (coord_bound u p 3).trans hu
  have hB := skew_lipschitz (fun t ht ↦ (h z w t hw ht).2) hg
  have he : |B (u 3) w - B (p 3) w| ≤ W A z * ‖u-p‖ :=
    hB.trans (mul_le_mul_of_nonneg_left (coord_bound _ _ _) (exp_pos _).le)
  have h1 : |(u 1-p 1)*B (u 3) w| ≤ W A z * ‖u-p‖ := by
    rw [abs_mul, mul_comm]
    exact mul_le_mul (h z w _ hw hg).1 (coord_bound _ _ _) (abs_nonneg _) (exp_pos _).le
  have h0 := (coord_bound u p 0).trans
    (le_mul_of_one_le_left (norm_nonneg _) (W_ge hA.le z))
  have h2 : |p 1 * (B (u 3) w-B (p 3) w)| ≤ |p 1| * (W A z * ‖u-p‖) := by
    rw [abs_mul]
    exact mul_le_mul_of_nonneg_left he (abs_nonneg _)
  rw [show u 0 + u 1 * B (u 3) w - (p 0 + p 1 * B (p 3) w) =
      (u 0-p 0 + (u 1-p 1)*B (u 3) w) + p 1 * (B (u 3) w-B (p 3) w) by ring, W_add]
  refine (abs_add_le _ _).trans ((add_le_add
    ((abs_add_le _ _).trans (add_le_add h0 h1)) h2).trans ?_)
  have hw' := mul_le_mul_of_nonneg_right (W_const C z)
    (mul_nonneg (show 0 ≤ W A z from (exp_pos _).le) (norm_nonneg (u-p)))
  unfold C at *
  linarith only [hw']

theorem gap_bound (hp : pack p ∈ domain) (ht : p 2 = 0) :
    ∃ c : ℝ, 0 ≤ c ∧ ∀ z (u : E), W c z * ‖u-p‖ ≤ 1 →
      u 0 + u 1 * B (u 3) (z + (-1)) ≤ quantile (pack p) z ∧
      quantile (pack p) z ≤ u 0 + u 1 * B (u 3) (z+1) := by
  let d := D (p 3)
  have hd : 0 < d := D_pos _
  have hs : 0 < p 1 := hp.1
  obtain ⟨b, hb, h⟩ := GandhBoundary.normal_gap (p 3) (mul_pos hs hd)
  obtain ⟨A, hA, hD⟩ := displacement p
  refine ⟨A+b, by positivity, fun z u hw ↦ ?_⟩
  have hu : ‖u-p‖ ≤ 1 :=
    (le_mul_of_one_le_left (norm_nonneg _) (W_ge (add_nonneg hA.le hb) z)).trans hw
  rw [W_add] at hw
  have h1 : 1 ≤ W b z * (exp (p 3*z)*(p 1*d)) :=
    (le_add_of_nonneg_right (abs_nonneg _)).trans (h z)
  have hh : W A z * ‖u-p‖ ≤ exp (p 3*z)*(p 1*d) := by
    have h0 : 0 < W A z := exp_pos _
    linarith only [mul_le_mul_of_nonneg_right h1 (mul_nonneg h0.le (norm_nonneg (u-p))),
      mul_le_mul_of_nonneg_right hw (show 0 ≤ exp (p 3*z)*(p 1*d) by positivity)]
  have he : quantile (pack p) z = p 0 + p 1 * B (p 3) z := by
    simp [quantile, GandhTail.Q, forward, pack, ht, B, Gandh.shape]
  have hx := (abs_le.mp ((hD z (z+1) u (by
    simpa [add_comm] using abs_add_le z 1) hu).trans hh)).1
  have hy := (abs_le.mp ((hD z (z+(-1)) u (by
    simpa [add_comm] using abs_add_le z (-1)) hu).trans hh)).2
  have hb' (a : ℝ) : B (p 3) (z+a) = B (p 3) z + exp (p 3*z) * B (p 3) a :=
    GandhBoundary.base_add _ _ _
  rw [hb' 1] at hx
  rw [hb' (-1)] at hy
  rw [he]
  have hpos := mul_pos hs (exp_pos (p 3*z))
  constructor
  · linarith [mul_le_mul_of_nonneg_left
      (show d ≤ -(B (p 3) (-1)) from min_le_left _ _) hpos.le]
  · linarith [mul_le_mul_of_nonneg_left
      (show d ≤ B (p 3) 1 from min_le_right _ _) hpos.le]

theorem clearance (hp : pack p ∈ domain) (ht : p 2 = 0) :
    ∃ c : ℝ, 0 ≤ c ∧ ∀ z (u : E), p 1 / 2 ≤ u 1 → 0 ≤ u 2 → W c z * ‖u-p‖ ≤ 1 →
      u ∈ feasible (quantile (pack p) z) ∧ |Z (quantile (pack p) z) u| ≤ |z| + 1 := by
  obtain ⟨c, hc, h⟩ := gap_bound hp ht
  refine ⟨c, hc, fun z u hs hu hw ↦ ?_⟩
  let r := |z|+1
  have hr : 0 ≤ r := by unfold r; positivity
  let g := u 3
  have h0 : B g 0 = 0 := (Gandh.regular g).center
  have hu' : 0 < u 1 := lt_of_lt_of_le (half_pos hp.1) hs
  have hd : (pack u).1 ∈ GandhTail.D := ⟨hu', hu⟩
  have he (y : ℝ) := le_mul_of_one_le_right hu'.le (UnivariateML.GandhTail.expansion g y hu)
  have h1 : quantile (pack u) (-r) ≤ quantile (pack p) z := by
    refine le_trans ?_ (h z u hw).1
    apply add_le_add le_rfl
    refine (mul_le_mul_of_nonpos_right (he (-r))
      (show B g (-r) ≤ 0 from
        ((GandhBoundary.mono_B g).monotone (neg_nonpos.mpr hr)).trans_eq h0)).trans ?_
    exact mul_le_mul_of_nonneg_left ((GandhBoundary.mono_B g).monotone
      (by unfold r; linarith [neg_le_abs z])) hu'.le
  have h2 : quantile (pack p) z ≤ quantile (pack u) r := by
    refine (h z u hw).2.trans ?_
    apply add_le_add le_rfl
    refine le_trans ?_ (mul_le_mul_of_nonneg_right (he r)
      (show 0 ≤ B g r from h0.symm.trans_le ((GandhBoundary.mono_B g).monotone hr)))
    exact mul_le_mul_of_nonneg_left ((GandhBoundary.mono_B g).monotone
      (by unfold r; linarith [le_abs_self z])) hu'.le
  have hx := GandhTail.bracket (g := g) (a := -r) (b := r) hd h1 h2
  refine ⟨⟨hd, hx⟩, abs_le.mpr
    ⟨(GandhTail.mono hd g).le_iff_le.mp ?_, (GandhTail.mono hd g).le_iff_le.mp ?_⟩⟩
  · exact h1.trans_eq (GandhTail.eval_inv hx).symm
  · exact (GandhTail.eval_inv hx).trans_le h2

/-! ## Taylor bounds and empirical controls -/

open RealInnerProductSpace
open GandhBoundary (N obs integrable_W segment unsafe_bound badCost cost_nonneg
  deviations bad upper)

section

def hess (p : E) (z : ℝ) (q : E) := T (q, Z (quantile (pack p) z) q)

theorem local_uniform (hp : pack p ∈ domain) (R : ℝ) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > 0, ∀ q, ‖q-p‖ < δ → pack q ∈ domain →
      ∀ z, |z| ≤ R → ‖hess p z q - T (p, z)‖ ≤ ε := by
  let U := {w : E × ℝ | pack w.1 ∈ domain}
  let a (w : E × ℝ) := (quantile (pack p) w.2, pack w.1)
  let P (q : E) (z : ℝ) := pack q ∈ domain → ‖hess p z q - T (p, z)‖ ≤ ε
  have hh : ∀ᶠ q in 𝓝 p, ∀ z ∈ Icc (-R) R, P q z := by
    apply isCompact_Icc.eventually_forall_of_forall_eventually
    intro z _
    have ha : Continuous a :=
      ((GandhTail.Q_cont (pack p).1 (pack p).2).comp continuous_snd).prodMk
      (cont_pack.comp continuous_fst)
    have hz : ContinuousWithinAt (fun w : E × ℝ ↦ Z (quantile (pack p) w.2) w.1) U (p, z) :=
      (cont_latent hp (mem_range_self z)).comp (f := a) (x := (p, z)) ha.continuousWithinAt
        (fun _ h ↦ ⟨trivial, h⟩)
    have hz' : Z (quantile (pack p) z) p = z := inv_eval hp z
    have ht : ContinuousWithinAt (fun w : E × ℝ ↦ hess p w.2 w.1) U (p, z) := by
      apply ContinuousAt.comp_continuousWithinAt _ (continuousWithinAt_fst.prodMk hz)
      simp only [hz']
      exact T_cont hp z
    have ht' : ContinuousWithinAt (fun w : E × ℝ ↦ T (p, w.2)) U (p, z) :=
      (T_cont hp z).comp_continuousWithinAt (f := fun w : E × ℝ ↦ (p, w.2)) (x := (p, z))
        (continuousWithinAt_const.prodMk continuousWithinAt_snd)
    have he := (ht.sub ht').norm.eventually (gt_mem_nhds
      (show ‖hess p z p - T (p, z)‖ < ε by simpa [hess, hz']))
    exact eventually_nhdsWithin_iff.mp (he.mono fun _ h ↦ h.le)
  obtain ⟨δ, hδ, hd⟩ := Metric.mem_nhds_iff.mp hh
  refine ⟨δ, hδ, fun q hq hp' z hz ↦ hd (show q ∈ Metric.ball p δ by
    simpa [Metric.mem_ball, dist_eq_norm]) z (abs_le.mp hz) hp'⟩

def loss (p : E) (z : ℝ) (v : E) :=
  ell (quantile (pack p) z) (p+v) - ell (quantile (pack p) z) p

def quadratic (p : E) (z : ℝ) (v : E) :=
  ⟪S (p, z), v⟫ + ⟪T (p, z) v, v⟫ / 2

theorem taylor (hp : pack p ∈ domain) {ε : ℝ} (hε : 0 ≤ ε)
    (hh : ∀ t ∈ Icc (0 : ℝ) 1,
      p + t • v ∈ feasible (quantile (pack p) z) ∧
      ‖hess p z (p + t • v) - T (p, z)‖ ≤ ε) :
    |loss p z v - quadratic p z v| ≤ ε * ‖v‖ ^ 2 := by
  let x := quantile (pack p) z
  let l := fun t : ℝ ↦ p + t • v
  let D := Icc (0 : ℝ) 1
  have hm : MapsTo l D (feasible x) := fun _ ht ↦ (hh _ ht).1
  have hl (t : ℝ) : HasDerivWithinAt l v D t := by
    simpa only [l, id_eq, one_smul] using! ((hasDerivWithinAt_id t D).smul_const v).const_add p
  have hf (t : ℝ) (ht : t ∈ D) :
      HasDerivWithinAt (fun t ↦ ell x (l t)) ⟪grad x (l t), v⟫ D t :=
    (ell_within (hm ht)).comp_hasDerivWithinAt t (hl t) hm
  have hg (t : ℝ) (ht : t ∈ D) :
      HasDerivWithinAt (fun t ↦ ⟪grad x (l t), v⟫) ⟪hess p z (l t) v, v⟫ D t := by
    have h := (grad_within (hm ht)).comp_hasDerivWithinAt t (hl t) hm
    have h' := (innerSL ℝ v).hasFDerivAt.comp_hasDerivWithinAt t h
    simp only [Function.comp_def, innerSL_apply_apply, real_inner_comm _ v] at h'
    exact h'
  have hb (t : ℝ) (ht : t ∈ D) :
      |⟪hess p z (l t) v, v⟫ - ⟪T (p, z) v, v⟫| ≤ ε * ‖v‖ ^ 2 := by
    rw [← inner_sub_left, pow_two, ← mul_assoc]
    let L := hess p z (l t) - T (p, z)
    exact (abs_real_inner_le_norm (L v) v).trans
      (mul_le_mul_of_nonneg_right ((L.le_opNorm v).trans
        (mul_le_mul_of_nonneg_right (hh t ht).2 (norm_nonneg _))) (norm_nonneg _))
  have h := segment (mul_nonneg hε (sq_nonneg _)) hf hg hb
  simp only [l, x, one_smul, zero_smul, add_zero, S_at hp] at h
  rw [loss, quadratic, ← sub_sub]
  exact h

end

/-! ## Integrable one-sided envelope -/

section

open RealInnerProductSpace

theorem loss_cap (hp : pack p ∈ domain) (ht : p 2 = 0) :
    ∃ a : ℝ, 0 ≤ a ∧ ∀ z v, p 1 / 2 ≤ (p+v) 1 → ‖v‖ < 1 → p+v ∈ feasible (quantile (pack p) z) →
      loss p z v ≤ W a z := by
  let b := -log (p 1 / 2) + (|p 3|+2)^2/2 + log (p 1) + (p 3)^2
  have hs : 0 < p 1 := hp.1
  refine ⟨|b| + 2, by positivity, fun z v hv hr hu ↦ ?_⟩
  have hi : ell (quantile (pack p) z) p = -(z^2)/2 - log (p 1) - (p 3)*z := by
    rw [ell, f, quantile, GandhTail.pdf_eq (p := (pack p).1) hp, log_exp]
    simp only [score, jac, pack, Gandh.shape, ht, zero_mul, exp_zero, mul_one, add_zero,
      log_mul hs.ne' (exp_pos _).ne', log_exp]
    ring
  obtain ⟨w, hw⟩ := hu.2
  have hj : ell (quantile (pack p) z) (p+v) ≤ -log (p 1/2) + (|p 3|+2)^2/2 := by
    rw [← hw, ell, f, quantile, GandhTail.pdf_eq (p := (pack (p+v)).1) hu.1, log_exp]
    have hg : |(p+v) 3| + 1 ≤ |p 3| + 2 := by
      have h := coord_bound (p+v) p 3
      rw [add_sub_cancel_left] at h
      have h' := abs_add_le ((p+v) 3 - p 3) (p 3)
      rw [sub_add_cancel] at h'
      linarith
    refine (UnivariateML.GandhTail.score_scale hu.1.1 hu.1.2 (half_pos hs) hv
      ((p+v) 3) w).trans ((sub_le_self _ (abs_nonneg _)).trans ?_)
    exact add_le_add le_rfl (div_le_div_of_nonneg_right
      (pow_le_pow_left₀ (by positivity) hg 2) (by norm_num))
  have hb : loss p z v ≤ b + z^2 := by
    unfold loss b
    linarith [sq_nonneg (p 3-z), sq_nonneg (p 3)]
  have hw0 : 1 ≤ W 2 z := W_ge (by norm_num) z
  have hz : z^2 + 1 ≤ W 2 z := by
    have h : 1+|z| ≤ W 1 z := by
      unfold W
      linarith [add_one_le_exp (1*(1+|z|))]
    have h' := pow_le_pow_left₀ (by positivity) h 2
    rw [W_sq, mul_one] at h'
    linarith [sq_abs z, abs_nonneg z]
  rw [W_add]
  have hm : b + 1 ≤ W |b| z := by
    unfold W
    linarith [add_one_le_exp (|b| * (1+|z|)), le_abs_self b,
      mul_nonneg (abs_nonneg b) (abs_nonneg z)]
  linarith [mul_le_mul_of_nonneg_left hw0
      (show 0 ≤ W |b| z - 1 from sub_nonneg.mpr (W_ge (abs_nonneg b) z))]

theorem quad_bound {b : ℝ} (hs : ‖S (p, z)‖ ≤ b) (ht : ‖T (p, z)‖ ≤ b) (v : E) :
    |quadratic p z v| ≤ b*‖v‖ + b*‖v‖ ^ 2 := by
  have h1 := (abs_real_inner_le_norm (S (p, z)) v).trans
    (mul_le_mul_of_nonneg_right hs (norm_nonneg _))
  have h2 := (abs_real_inner_le_norm (T (p, z) v) v).trans
    (mul_le_mul_of_nonneg_right (((T (p, z)).le_opNorm v).trans
      (mul_le_mul_of_nonneg_right ht (norm_nonneg _))) (norm_nonneg _))
  unfold quadratic
  refine (abs_add_le _ _).trans (add_le_add h1 ?_)
  rw [abs_div, abs_of_pos (by norm_num : (0 : ℝ)<2)]
  linarith [abs_nonneg ⟪T (p, z) v, v⟫]

theorem coarse_error (hp : pack p ∈ domain) (ht : p 2 = 0) :
    ∃ r > 0, ∃ b : ℝ, ∃ c : ℝ, 0 ≤ c ∧
      ∀ z (v : E), ‖v‖ < r → 0 ≤ v 2 →
      (p+v ∈ feasible (quantile (pack p) z) →
        loss p z v - quadratic p z v ≤ badCost b c z * ‖v‖ ^ 2) ∧
      (W c z * ‖v‖ ≤ 1 → (∀ t ∈ Icc (0 : ℝ) 1,
        p + t • v ∈ feasible (quantile (pack p) z)) ∧
        |loss p z v - quadratic p z v| ≤ badCost b c z * ‖v‖ ^ 2) := by
  obtain ⟨c, hc, hclear⟩ := clearance hp ht
  obtain ⟨a, ha, hcap⟩ := loss_cap hp ht
  obtain ⟨r, hr, _, C, hC, hg⟩ := growth hp
  let b := max a C
  have hb : 0 ≤ b := ha.trans (le_max_left _ _)
  have hs : 0 < p 1 := hp.1
  refine ⟨min r (min (p 1/2) 1), lt_min hr (lt_min (half_pos hs) zero_lt_one),
    b, c, hc, fun z v hv hv' ↦ ?_⟩
  have hbase := hg _ (Metric.mem_ball_self hr) hp z
  have hlocal (t : ℝ) (h : t ∈ Icc (0 : ℝ) 1) :
      ‖p + t • v-p‖ ≤ ‖v‖ ∧ p 1/2 ≤ (p + t • v) 1 ∧ 0 ≤ (p + t • v) 2 := by
    have hnorm : ‖p + t • v-p‖ ≤ ‖v‖ := by
      rw [add_sub_cancel_left, norm_smul, Real.norm_of_nonneg h.1]
      exact mul_le_of_le_one_left (norm_nonneg _) h.2
    refine ⟨hnorm, ?_, ?_⟩
    · linarith [(abs_le.mp ((coord_bound (p + t • v) p 1).trans hnorm)).1,
        (lt_min_iff.mp (lt_min_iff.mp hv).2).1]
    · change 0 ≤ p 2 + t * v 2
      rw [ht, zero_add]
      exact mul_nonneg h.1 hv'
  by_cases hw : W c z * ‖v‖ ≤ 1
  · have hh (t : ℝ) (h : t ∈ Icc (0 : ℝ) 1) := hclear z (p + t • v)
      (hlocal t h).2.1 (hlocal t h).2.2
      ((mul_le_mul_of_nonneg_left (hlocal t h).1 (exp_pos _).le).trans hw)
    have hcomp : |loss p z v - quadratic p z v| ≤ badCost b c z * ‖v‖ ^ 2 := by
      apply taylor hp (cost_nonneg _ _ _)
      intro t h
      have hm : p + t • v ∈ Metric.ball p r := by
        rw [Metric.mem_ball, dist_eq_norm]
        exact lt_of_le_of_lt (hlocal t h).1 (lt_min_iff.mp hv).1
      have hy := hh t h
      have h1 := (hg _ hm hy.1.1 (Z (quantile (pack p) z) (p + t • v))).2.1
      have h2 : W C (Z (quantile (pack p) z) (p + t • v)) ≤ W (2*b) z := by
        apply exp_le_exp.mpr
        have hh' : C ≤ b := le_max_right _ _
        linarith [mul_le_mul_of_nonneg_left hy.2 hC,
          mul_le_mul_of_nonneg_right hh' (abs_nonneg z), mul_nonneg hb (abs_nonneg z)]
      have hCb : C ≤ b := le_max_right _ _
      have h3 := hbase.2.1.trans (W_mono (show C ≤ 2*b by linarith) z)
      refine ⟨hy.1, (norm_sub_le _ _).trans ((add_le_add (h1.trans h2) h3).trans ?_)⟩
      unfold badCost
      rw [← two_mul]
      exact le_add_of_nonneg_left (by unfold W; positivity)
    exact ⟨fun _ ↦ (le_abs_self _).trans hcomp, fun _ ↦ ⟨fun _ h ↦ (hh _ h).1, hcomp⟩⟩
  · refine ⟨fun h ↦ ?_, fun h ↦ (hw h).elim⟩
    have hv1 : p 1/2 ≤ (p+v) 1 := by simpa using (hlocal 1 (by norm_num)).2.1
    have h1 := (hcap z v hv1 (lt_min_iff.mp (lt_min_iff.mp hv).2).2 h).trans
      (W_mono (show a ≤ b from le_max_left _ _) z)
    have h2 := W_mono (show C ≤ b from le_max_right _ _) z
    apply (unsafe_bound (exp_pos _).le (norm_nonneg _) (le_of_not_ge hw) h1
      (quad_bound (hbase.1.trans h2) (hbase.2.1.trans h2) v)).trans
    exact mul_le_mul_of_nonneg_right (le_add_of_nonneg_right (by unfold W; positivity))
      (sq_nonneg _)

end

/-! ## Truncation at a fixed normal coordinate -/

section

def Budget (p : E) (δ c : ℝ) (F : ℝ → ℝ) : Prop :=
  ∀ z (v : E), ‖v‖ < δ → 0 ≤ v 2 →
    (p+v ∈ feasible (quantile (pack p) z) →
      loss p z v - quadratic p z v ≤ F z * ‖v‖ ^ 2) ∧
    (W c z * ‖v‖ ≤ 1 → p+v ∈ feasible (quantile (pack p) z) ∧
      |loss p z v - quadratic p z v| ≤ F z * ‖v‖ ^ 2)

theorem budget (hp : pack p ∈ domain) (ht : p 2 = 0) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > 0, ∃ c : ℝ, ∃ F : ℝ → ℝ, Measurable F ∧ Integrable F N ∧
      (∫ z, F z ∂N) < ε ∧ Budget p δ c F := by
  obtain ⟨r, hr, b, c, hc, hb⟩ := coarse_error hp ht
  obtain ⟨R, F, hf, hi, hm, hF⟩ := GandhBoundary.trim b c hε
  obtain ⟨d, hd, hu⟩ := local_uniform hp R (half_pos hε)
  let a := W c R
  have ha : 0 < a := exp_pos _
  refine ⟨min r (min d a⁻¹), lt_min hr (lt_min hd (inv_pos.mpr ha)), c, F, hf, hi, hm,
    fun z v hv hh ↦ ?_⟩
  have h₀ := hb z v (lt_min_iff.mp hv).1 hh
  obtain ⟨hδ, hδ'⟩ := lt_min_iff.mp (lt_min_iff.mp hv).2
  have hfeas (hw : W c z * ‖v‖ ≤ 1) : p+v ∈ feasible (quantile (pack p) z) := by
    simpa using (h₀.2 hw).1 1 (by norm_num)
  rcases le_or_gt |z| R with hz|hz
  · have hw : W c z * ‖v‖ ≤ 1 := by
      have h : W c z ≤ a := exp_le_exp.mpr
        (mul_le_mul_of_nonneg_left (by linarith [le_abs_self R]) hc)
      exact (mul_le_mul h hδ'.le (norm_nonneg _) ha.le).trans_eq (mul_inv_cancel₀ ha.ne')
    have hx : |loss p z v - quadratic p z v| ≤ F z * ‖v‖ ^ 2 := by
      apply taylor hp ((half_pos hε).le.trans (hF z).1)
      intro t h
      have hv' := (h₀.2 hw).1 t h
      refine ⟨hv', (hu _ ?_ hv'.1 z hz).trans (hF z).1⟩
      rw [add_sub_cancel_left, norm_smul, Real.norm_of_nonneg h.1]
      exact lt_of_le_of_lt (mul_le_of_le_one_left (norm_nonneg _) h.2) hδ
    exact ⟨fun _ ↦ (le_abs_self _).trans hx, fun _ ↦ ⟨hfeas hw, hx⟩⟩
  · have h := mul_le_mul_of_nonneg_right ((hF z).2 hz) (sq_nonneg ‖v‖)
    exact ⟨fun ha' ↦ (h₀.1 ha').trans h, fun hw ↦ ⟨hfeas hw, ((h₀.2 hw).2).trans h⟩⟩

end

/-! ## Three laws of large numbers -/

section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def Good (p : E) {n : ℕ} (z : Fin n → ℝ) (ε c M : ℝ) (F : ℝ → ℝ) : Prop :=
  (∑ i, F (z i)) ≤ n * ε ∧ (∑ i, W c (z i) ^ 3) ≤ n * M ∧
    ‖(∑ i, T (p, z i)) + (n : ℝ) • Matrix.toEuclideanCLM (𝕜 := ℝ) (I p)‖ ≤ n * ε

theorem good (hp : pack p ∈ domain) (s : IIDSample P N) (c : ℝ)
    {ε : ℝ} (hε : 0 < ε) {F : ℝ → ℝ} (hF : Measurable F)
    (hi : Integrable F N) (hf : (∫ z, F z ∂N) < ε) :
    ∃ M > 0, Tendsto (fun n ↦ P {ω | ¬ Good p (obs s n ω) ε c M F}) atTop (𝓝 0) := by
  let w (z : ℝ) := W c z ^ 3
  let b := ∫ z, w z ∂N
  let M := |b| + 1
  have hm : b < M := by unfold M; linarith [le_abs_self b]
  have hw : Integrable w N := by
    have he : w = W (3*c) := by
      funext x
      unfold w W
      rw [← Real.exp_nat_mul]
      push_cast
      ring_nf
    rw [he]
    exact integrable_W _
  let H := fun z ↦ T (p, z)
  let A := -Matrix.toEuclideanCLM (𝕜 := ℝ) (I p)
  let a := ∫ z, F z ∂N
  let : MeasurableSpace (E →L[ℝ] E) := borel _
  let : BorelSpace (E →L[ℝ] E) := ⟨rfl⟩
  have hh := deviations s hε (H_cont hp).measurable (identities hp).hessian (moments hp).2
  have hx := deviations s (sub_pos.mpr hf) hF hi rfl
  have hy := deviations s (sub_pos.mpr hm) (by unfold w W; fun_prop) hw rfl
  have ht := (hx.add hy).add hh
  simp only [zero_add] at ht
  refine ⟨M, by unfold M; positivity, tendsto_of_tendsto_of_tendsto_of_le_of_le
    tendsto_const_nhds ht (fun _ ↦ bot_le) (fun n ↦ ?_)⟩
  apply le_trans (b := P (bad s F a (ε - a) n ∪ bad s w b (M-b) n ∪ bad s H A ε n))
  · apply measure_mono
    intro ω hω
    by_contra hl
    simp only [mem_union, not_or] at hl
    apply hω
    refine ⟨upper hl.1.1, upper hl.1.2, ?_⟩
    simpa only [bad, H, A, mem_ofPred_eq, not_not, smul_neg, sub_neg_eq_add] using hl.2
  · exact (measure_union_le _ _).trans (add_le_add (measure_union_le _ _) le_rfl)

end


end
end Asymptotics.GandhVariable.Boundary
end
