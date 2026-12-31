module

public import Asymptotics.Families.GandhBoundaryInverse
import all Asymptotics.Families.GandhTailModel
import Mathlib.Analysis.Calculus.MeanValue
public import Asymptotics.Families.GandhBoundaryClearance
public import Asymptotics.Families.GandhBoundaryIdentity
public import Asymptotics.Families.GandhBoundaryRank
public import Asymptotics.Basic.Empirical
public import Asymptotics.Families.GandhZeroOracle
public import Asymptotics.Held.CoordinateGeneral
public import Asymptotics.Face.BoundComparison
public import Asymptotics.Families.GandhTailCoordinates
public import Asymptotics.Basic.ExtendedArgmax

/-!
# Projected Gaussian laws at the Tukey zero-tail boundary

On safe segments the Hessian gives two-sided control. Otherwise use
an upper bound on the density. Truncating the integrable exponential
envelope and controlling three sample averages gives the small relative
error required by the quadratic comparison. A bounded quadratic trial
has positive likelihood on that event. The exact fit must then be
positive at every observation. The oracle uses the Fisher projection
onto the half-space of nonnegative tail displacements. An explicit
left inverse lifts the sample to the normal experiment. The final laws
are in the original free coordinates.

## Deviations

The skew and at least one of median and scale are held at truth.
As in the interior theorem, the estimator is measurable and maximizes
the likelihood with probability tending to one.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport

open Asymptotics.GandhTail

namespace Asymptotics.GandhBoundary

noncomputable section

variable {p q u v : E} {g x z : ℝ}

/-! ## Taylor comparison on a single supported segment -/

section

open RealInnerProductSpace

private theorem segment {f g h : ℝ → ℝ} {c ε : ℝ}
    (hε : 0 ≤ ε)
    (hf : ∀ t ∈ Icc (0 : ℝ) 1, HasDerivWithinAt f (g t) (Icc 0 1) t)
    (hg : ∀ t ∈ Icc (0 : ℝ) 1, HasDerivWithinAt g (h t) (Icc 0 1) t)
    (hh : ∀ t ∈ Icc (0 : ℝ) 1, |h t - c| ≤ ε) :
    |f 1-f 0-g 0-c/2| ≤ ε := by
  let D (t : ℝ) := g t-c * t
  have hD (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) : HasDerivWithinAt D (h t-c) (Icc 0 1) t := by
    have H := (hg t ht).sub ((hasDerivWithinAt_id t _).const_mul c)
    convert H using 1
    · rfl
    · simp
  have hbound (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) : |D t-D 0| ≤ ε := by
    have hmv := Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le
      (fun z hz ↦ (hD z hz).hasFDerivWithinAt)
      (fun z hz ↦ by simpa [Real.norm_eq_abs] using hh z hz)
      (convex_Icc (0 : ℝ) 1) (show (0 : ℝ) ∈ Icc 0 1 by norm_num) ht
    have ht1 : |t| ≤ 1 := by rw [abs_of_nonneg ht.1]; exact ht.2
    have hh' : |D t-D 0| ≤ ε*|t| := by simpa [Real.norm_eq_abs] using hmv
    exact hh'.trans (by simpa using mul_le_mul_of_nonneg_left ht1 hε)
  let F (t : ℝ) := f t-g 0*t-c * t^2/2
  have hF (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) : HasDerivWithinAt F (D t-D 0) (Icc 0 1) t := by
    have H := ((hf t ht).sub ((hasDerivWithinAt_id t _).const_mul (g 0))).sub
      ((((hasDerivWithinAt_id t _).pow 2).const_mul c).div_const 2)
    convert H using 1
    · funext z; simp [F]
    · simp [D]; ring
  have hmv := Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le
    (fun z hz ↦ (hF z hz).hasFDerivWithinAt)
    (fun z hz ↦ by simpa [Real.norm_eq_abs] using hbound z hz)
    (convex_Icc (0 : ℝ) 1) (show (0 : ℝ) ∈ Icc 0 1 by norm_num)
    (show (1 : ℝ) ∈ Icc 0 1 by norm_num)
  simp only [F, Real.norm_eq_abs, one_pow, zero_pow (by decide : (2 : ℕ) ≠ 0),
    mul_one, mul_zero, zero_div, sub_zero, abs_one] at hmv
  convert hmv using 2
  ring

def hess (g : ℝ) (p : E) (z : ℝ) (q : E) := T g (q, Z g (Q g (pack p) z) q)

theorem local_uniform (hp : pack p ∈ D) (g R : ℝ) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > 0, ∀ q, ‖q-p‖ < δ → pack q ∈ D →
      ∀ z, |z| ≤ R → ‖hess g p z q - T g (p, z)‖ ≤ ε := by
  let U := {w : E × ℝ | pack w.1 ∈ D}
  let a (w : E × ℝ) := (Q g (pack p) w.2, pack w.1)
  let P (q : E) (z : ℝ) := pack q ∈ D → ‖hess g p z q - T g (p, z)‖ ≤ ε
  have hh : ∀ᶠ q in 𝓝 p, ∀ z ∈ Icc (-R) R, P q z := by
    apply isCompact_Icc.eventually_forall_of_forall_eventually
    intro z _
    have ha : Continuous a := ((Q_cont _ _).comp continuous_snd).prodMk
      (cont_pack.comp continuous_fst)
    have hz : ContinuousWithinAt (fun w : E × ℝ ↦ Z g (Q g (pack p) w.2) w.1) U (p, z) :=
      (joint_inv hp (mem_range_self z)).comp (f := a) (x := (p, z)) ha.continuousWithinAt
        (fun _ h ↦ ⟨trivial, h⟩)
    have hz' : Z g (Q g (pack p) z) p = z := inv_eval hp g z
    have ht : ContinuousWithinAt (fun w : E × ℝ ↦ hess g p w.2 w.1) U (p, z) := by
      apply ContinuousAt.comp_continuousWithinAt _ (continuousWithinAt_fst.prodMk hz)
      simp only [hz']
      exact T_cont hp g z
    have ht' : ContinuousWithinAt (fun w : E × ℝ ↦ T g (p, w.2)) U (p, z) :=
      (T_cont hp g z).comp_continuousWithinAt (f := fun w : E × ℝ ↦ (p, w.2)) (x := (p, z))
        (continuousWithinAt_const.prodMk continuousWithinAt_snd)
    have he := (ht.sub ht').norm.eventually (gt_mem_nhds
      (show ‖hess g p z p - T g (p, z)‖ < ε by simpa [hess, hz']))
    exact eventually_nhdsWithin_iff.mp (he.mono fun _ h ↦ h.le)
  obtain ⟨δ, hδ, hd⟩ := Metric.mem_nhds_iff.mp hh
  refine ⟨δ, hδ, fun q hq hp' z hz ↦ hd (show q ∈ Metric.ball p δ by
    simpa [Metric.mem_ball, dist_eq_norm]) z (abs_le.mp hz) hp'⟩

def loss (g : ℝ) (p : E) (z : ℝ) (v : E) :=
  ell g (Q g (pack p) z) (p+v) - ell g (Q g (pack p) z) p

def quadratic (g : ℝ) (p : E) (z : ℝ) (v : E) :=
  ⟪S g (p, z), v⟫ + ⟪T g (p, z) v, v⟫ / 2

theorem taylor (hp : pack p ∈ D) {ε : ℝ} (hε : 0 ≤ ε)
    (hh : ∀ t ∈ Icc (0 : ℝ) 1,
      p + t • v ∈ feasible g (Q g (pack p) z) ∧
      ‖hess g p z (p + t • v) - T g (p, z)‖ ≤ ε) :
    |loss g p z v - quadratic g p z v| ≤ ε * ‖v‖ ^ 2 := by
  let x := Q g (pack p) z
  let l := fun t : ℝ ↦ p + t • v
  let D := Icc (0 : ℝ) 1
  have hm : MapsTo l D (feasible g x) := fun _ ht ↦ (hh _ ht).1
  have hl (t : ℝ) : HasDerivWithinAt l v D t := by
    simpa only [l, id_eq, one_smul] using! ((hasDerivWithinAt_id t D).smul_const v).const_add p
  have hf (t : ℝ) (ht : t ∈ D) :
      HasDerivWithinAt (fun t ↦ ell g x (l t)) ⟪grad g x (l t), v⟫ D t :=
    (ell_within (hm ht)).comp_hasDerivWithinAt t (hl t) hm
  have hg (t : ℝ) (ht : t ∈ D) :
      HasDerivWithinAt (fun t ↦ ⟪grad g x (l t), v⟫) ⟪hess g p z (l t) v, v⟫ D t := by
    have h := (grad_within (hm ht)).comp_hasDerivWithinAt t (hl t) hm
    have h' := (innerSL ℝ v).hasFDerivAt.comp_hasDerivWithinAt t h
    simp only [Function.comp_def, innerSL_apply_apply, real_inner_comm _ v] at h'
    exact h'
  have hb (t : ℝ) (ht : t ∈ D) :
      |⟪hess g p z (l t) v, v⟫ - ⟪T g (p, z) v, v⟫| ≤ ε * ‖v‖ ^ 2 := by
    rw [← inner_sub_left, pow_two, ← mul_assoc]
    let L := hess g p z (l t) - T g (p, z)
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

theorem loss_cap (hp : pack p ∈ D) (ht : p 2 = 0) (g : ℝ) :
    ∃ a : ℝ, 0 ≤ a ∧ ∀ z v, p 1 / 2 ≤ (p+v) 1 → p+v ∈ feasible g (Q g (pack p) z) →
      loss g p z v ≤ W a z := by
  let b := -log (p 1 / 2) + (|g|+1)^2/2 + log (p 1) + g^2
  have hs : 0 < p 1 := hp.1
  refine ⟨|b| + 2, by positivity, fun z v hv hu ↦ ?_⟩
  have hi : ell g (Q g (pack p) z) p = -(z^2)/2 - log (p 1) - g*z := by
    rw [ell, GandhTail.pdf_eq hp, log_exp]
    simp only [score, jac, pack, Gandh.shape, ht, zero_mul, exp_zero, mul_one, add_zero,
      log_mul hs.ne' (exp_pos _).ne', log_exp]
    ring
  obtain ⟨w, hw⟩ := hu.2
  have hj : ell g (Q g (pack p) z) (p+v) ≤ -log (p 1/2) + (|g|+1)^2/2 := by
    rw [← hw, ell, GandhTail.pdf_eq hu.1, log_exp]
    exact (UnivariateML.GandhTail.score_scale hu.1.1 hu.1.2 (half_pos hs) hv g _).trans
      (sub_le_self _ (abs_nonneg _))
  have hb : loss g p z v ≤ b + z^2 := by
    unfold loss b
    linarith [sq_nonneg (g-z), sq_nonneg g]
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

theorem unsafe_bound {b c t L Q : ℝ}
    (hb : 0 ≤ b) (ht : 0 ≤ t) (hs : 1 ≤ c * t) (hl : L ≤ b)
    (hq : |Q| ≤ b * t + b * t ^ 2) :
    L-Q ≤ (b*c^2+b*c+b)*t^2 := by
  linarith only [hl, (abs_le.mp hq).1, mul_le_mul_of_nonneg_left
    (pow_le_pow_left₀ (by norm_num : (0 : ℝ) ≤ 1) hs 2) hb,
    mul_le_mul_of_nonneg_left hs (mul_nonneg hb ht)]

theorem quad_bound {b : ℝ} (hs : ‖S g (p, z)‖ ≤ b) (ht : ‖T g (p, z)‖ ≤ b) (v : E) :
    |quadratic g p z v| ≤ b*‖v‖ + b*‖v‖ ^ 2 := by
  have h1 := (abs_real_inner_le_norm (S g (p, z)) v).trans
    (mul_le_mul_of_nonneg_right hs (norm_nonneg _))
  have h2 := (abs_real_inner_le_norm (T g (p, z) v) v).trans
    (mul_le_mul_of_nonneg_right (((T g (p, z)).le_opNorm v).trans
      (mul_le_mul_of_nonneg_right ht (norm_nonneg _))) (norm_nonneg _))
  unfold quadratic
  refine (abs_add_le _ _).trans (add_le_add h1 ?_)
  rw [abs_div, abs_of_pos (by norm_num : (0 : ℝ)<2)]
  linarith [abs_nonneg ⟪T g (p, z) v, v⟫]

def badCost (b c z : ℝ) :=
  W b z * W c z ^ 2 + W b z * W c z + W b z + 2 * W (2*b) z

theorem cost_finite (b c : ℝ) : Integrable (badCost b c) N := by
  unfold badCost
  simp_rw [W_sq, ← W_add]
  exact (((integrable_W _).add (integrable_W _)).add (integrable_W _)).add
    ((integrable_W _).const_mul 2)

theorem cost_nonneg (b c z : ℝ) : 0 ≤ badCost b c z := by
  unfold badCost W
  positivity

theorem coarse_error (hp : pack p ∈ D) (ht : p 2 = 0) (g : ℝ) :
    ∃ r > 0, ∃ b : ℝ, ∃ c : ℝ, 0 ≤ c ∧
      ∀ z (v : E), ‖v‖ < r → 0 ≤ v 2 →
      (p+v ∈ feasible g (Q g (pack p) z) →
        loss g p z v - quadratic g p z v ≤ badCost b c z * ‖v‖ ^ 2) ∧
      (W c z * ‖v‖ ≤ 1 → (∀ t ∈ Icc (0 : ℝ) 1,
        p + t • v ∈ feasible g (Q g (pack p) z)) ∧
        |loss g p z v - quadratic g p z v| ≤ badCost b c z * ‖v‖ ^ 2) := by
  obtain ⟨c, hc, hclear⟩ := clearance hp ht g
  obtain ⟨a, ha, hcap⟩ := loss_cap hp ht g
  obtain ⟨r, hr, _, C, hC, hg⟩ := growth hp g
  let b := max a C
  have hb : 0 ≤ b := ha.trans (le_max_left _ _)
  have hs : 0 < p 1 := hp.1
  refine ⟨min r (p 1/2), lt_min hr (half_pos hs), b, c, hc, fun z v hv hv' ↦ ?_⟩
  have hbase := hg _ (Metric.mem_ball_self hr) hp z
  have hlocal (t : ℝ) (h : t ∈ Icc (0 : ℝ) 1) :
      ‖p + t • v-p‖ ≤ ‖v‖ ∧ p 1/2 ≤ (p + t • v) 1 ∧ 0 ≤ (p + t • v) 2 := by
    have hnorm : ‖p + t • v-p‖ ≤ ‖v‖ := by
      rw [add_sub_cancel_left, norm_smul, Real.norm_of_nonneg h.1]
      exact mul_le_of_le_one_left (norm_nonneg _) h.2
    refine ⟨hnorm, ?_, ?_⟩
    · linarith [(abs_le.mp ((coord_bound (p + t • v) p 1).trans hnorm)).1, (lt_min_iff.mp hv).2]
    · change 0 ≤ p 2 + t * v 2
      rw [ht, zero_add]
      exact mul_nonneg h.1 hv'
  by_cases hw : W c z * ‖v‖ ≤ 1
  · have hh (t : ℝ) (h : t ∈ Icc (0 : ℝ) 1) := hclear z (p + t • v)
      (hlocal t h).2.1 (hlocal t h).2.2
      ((mul_le_mul_of_nonneg_left (hlocal t h).1 (exp_pos _).le).trans hw)
    have hcomp : |loss g p z v - quadratic g p z v| ≤ badCost b c z * ‖v‖ ^ 2 := by
      apply taylor hp (cost_nonneg _ _ _)
      intro t h
      have hm : p + t • v ∈ Metric.ball p r := by
        rw [Metric.mem_ball, dist_eq_norm]
        exact lt_of_le_of_lt (hlocal t h).1 (lt_min_iff.mp hv).1
      have hy := hh t h
      have h1 := (hg _ hm hy.1.1 (Z g (Q g (pack p) z) (p + t • v))).2.1
      have h2 : W C (Z g (Q g (pack p) z) (p + t • v)) ≤ W (2*b) z := by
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
    have h1 := (hcap z v hv1 h).trans (W_mono (show a ≤ b from le_max_left _ _) z)
    have h2 := W_mono (show C ≤ b from le_max_right _ _) z
    apply (unsafe_bound (exp_pos _).le (norm_nonneg _) (le_of_not_ge hw) h1
      (quad_bound (hbase.1.trans h2) (hbase.2.1.trans h2) v)).trans
    exact mul_le_mul_of_nonneg_right (le_add_of_nonneg_right (by unfold W; positivity))
      (sq_nonneg _)

end

/-! ## Truncation at a fixed normal coordinate -/

section

private theorem trim (b c : ℝ) {ε : ℝ} (hε : 0 < ε) :
    ∃ R : ℝ, ∃ F : ℝ → ℝ, Measurable F ∧ Integrable F N ∧
      (∫ z, F z ∂N) < ε ∧ ∀ z, ε / 2 ≤ F z ∧ (R < |z| → badCost b c z ≤ F z) := by
  let f (R z : ℝ) := if R < |z| then badCost b c z else 0
  have hf (R) : Measurable (f R) := Measurable.ite
    (measurableSet_lt measurable_const (show Measurable (fun z : ℝ ↦ |z|) by fun_prop))
    (by unfold badCost W; fun_prop) measurable_const
  have hb (R z) : ‖f R z‖ ≤ badCost b c z := by
    unfold f
    split
    · exact (Real.norm_of_nonneg (cost_nonneg _ _ _)).le
    · exact (norm_zero).trans_le (cost_nonneg _ _ _)
  have ht : Tendsto (fun R ↦ ∫ z, f R z ∂N) atTop (𝓝 0) := by
    have hzero : (∫ _ : ℝ, (0 : ℝ) ∂N) = 0 := integral_zero ℝ ℝ
    rw [← hzero]
    refine tendsto_integral_filter_of_dominated_convergence (badCost b c)
      (Eventually.of_forall fun R ↦ (hf R).aestronglyMeasurable)
      (Eventually.of_forall fun R ↦ ae_of_all _ (hb R)) (cost_finite _ _) ?_
    refine ae_of_all _ fun z ↦ tendsto_const_nhds.congr' ?_
    filter_upwards [eventually_ge_atTop |z|] with R hR
    exact (ite_eq_right (not_lt.mpr hR)).symm
  obtain ⟨R, hR⟩ := (ht.eventually (gt_mem_nhds (half_pos hε))).exists
  have hi := (cost_finite b c).mono' (hf R).aestronglyMeasurable (ae_of_all _ (hb R))
  refine ⟨R, fun z ↦ ε / 2 + f R z, measurable_const.add (hf R), (integrable_const _).add hi,
    ?_, fun z ↦ ?_⟩
  · rw [integral_add (integrable_const _) hi, integral_const, probReal_univ, one_smul]
    linarith
  · dsimp only
    by_cases h : R < |z|
    · rw [show f R z = badCost b c z from ite_eq_left h]
      exact ⟨le_add_of_nonneg_right (cost_nonneg _ _ _),
        fun _ ↦ le_add_of_nonneg_left (half_pos hε).le⟩
    · simp [f, h]

def Budget (g : ℝ) (p : E) (δ c : ℝ) (F : ℝ → ℝ) : Prop :=
  ∀ z (v : E), ‖v‖ < δ → 0 ≤ v 2 →
    (p+v ∈ feasible g (Q g (pack p) z) →
      loss g p z v - quadratic g p z v ≤ F z * ‖v‖ ^ 2) ∧
    (W c z * ‖v‖ ≤ 1 → p+v ∈ feasible g (Q g (pack p) z) ∧
      |loss g p z v - quadratic g p z v| ≤ F z * ‖v‖ ^ 2)

theorem budget (hp : pack p ∈ D) (ht : p 2 = 0) (g : ℝ) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > 0, ∃ c : ℝ, ∃ F : ℝ → ℝ, Measurable F ∧ Integrable F N ∧
      (∫ z, F z ∂N) < ε ∧ Budget g p δ c F := by
  obtain ⟨r, hr, b, c, hc, hb⟩ := coarse_error hp ht g
  obtain ⟨R, F, hf, hi, hm, hF⟩ := trim b c hε
  obtain ⟨d, hd, hu⟩ := local_uniform hp g R (half_pos hε)
  let a := W c R
  have ha : 0 < a := exp_pos _
  refine ⟨min r (min d a⁻¹), lt_min hr (lt_min hd (inv_pos.mpr ha)), c, F, hf, hi, hm,
    fun z v hv hh ↦ ?_⟩
  have h₀ := hb z v (lt_min_iff.mp hv).1 hh
  obtain ⟨hδ, hδ'⟩ := lt_min_iff.mp (lt_min_iff.mp hv).2
  have hfeas (hw : W c z * ‖v‖ ≤ 1) : p+v ∈ feasible g (Q g (pack p) z) := by
    simpa using (h₀.2 hw).1 1 (by norm_num)
  rcases le_or_gt |z| R with hz|hz
  · have hw : W c z * ‖v‖ ≤ 1 := by
      have h : W c z ≤ a := exp_le_exp.mpr
        (mul_le_mul_of_nonneg_left (by linarith [le_abs_self R]) hc)
      exact (mul_le_mul h hδ'.le (norm_nonneg _) ha.le).trans_eq (mul_inv_cancel₀ ha.ne')
    have hx : |loss g p z v - quadratic g p z v| ≤ F z * ‖v‖ ^ 2 := by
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

def obs (s : IIDSample P N) (n : ℕ) (ω : Ω) : Fin n → ℝ :=
  fun i ↦ s.obs i ω

private def bad {X : Type*} [NormedAddCommGroup X] [NormedSpace ℝ X]
    (s : IIDSample P N) (F : ℝ → X) (a : X) (δ : ℝ) (n : ℕ) :=
  {ω | ¬ ‖(∑ i, F (obs s n ω i)) - (n : ℝ) • a‖ ≤ n * δ}

private theorem deviations {X : Type*} [NormedAddCommGroup X] [NormedSpace ℝ X]
    [MeasurableSpace X] [BorelSpace X] [CompleteSpace X] [SecondCountableTopology X]
    (s : IIDSample P N) {δ : ℝ} (hδ : 0 < δ) {F : ℝ → X} {a : X}
    (hf : Measurable F) (hi : Integrable F N) (ha : (∫ x, F x ∂N) = a) :
    Tendsto (fun n ↦ P (bad s F a δ n)) atTop (𝓝 0) := by
  have ht := s.empiricalMean_tendsto_ae hf hi
  rw [ha] at ht
  have he : TendstoInMeasure P (empiricalMean s F) atTop (fun _ ↦ a) := by
    apply tendstoInMeasure_of_tendsto_ae _ ht
    intro n
    apply AEMeasurable.aestronglyMeasurable
    unfold empiricalMean
    have hm (i : ℕ) := hf.comp_aemeasurable (s.law i).aemeasurable
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hm i).const_smul ((n : ℝ)⁻¹)
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    ((tendstoInMeasure_iff_dist.mp he) _ hδ)
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop 0] with n hn
  apply measure_mono
  intro ω hω
  change δ ≤ dist (empiricalMean _ _ n ω) a
  have hn' : 0 < (n : ℝ) := by positivity
  rw [dist_eq_norm, empiricalMean, ← Fin.sum_univ_eq_sum_range]
  have hx : ¬ ‖(∑ i, F (obs s n ω i)) - (n : ℝ) • a‖ ≤ n * δ := hω
  have hs : δ ≤ ‖(n : ℝ)⁻¹ • ((∑ i, F (obs s n ω i)) - (n : ℝ) • a)‖ := by
    rw [norm_smul, Real.norm_of_nonneg (by positivity), le_inv_mul_iff₀ hn']
    exact (lt_of_not_ge hx).le
  rw [smul_sub, inv_smul_smul₀ hn'.ne'] at hs
  exact hs

def Good (g : ℝ) (p : E) {n : ℕ} (z : Fin n → ℝ) (ε c M : ℝ) (F : ℝ → ℝ) : Prop :=
  (∑ i, F (z i)) ≤ n * ε ∧ (∑ i, W c (z i) ^ 3) ≤ n * M ∧
    ‖(∑ i, T g (p, z i)) + (n : ℝ) • Matrix.toEuclideanCLM (𝕜 := ℝ) (I g p)‖ ≤ n * ε

omit [IsProbabilityMeasure P] in
private theorem upper {F : ℝ → ℝ} {n : ℕ} {s : IIDSample P N} {ω : Ω} {a ε : ℝ}
    (h : ω ∉ bad s F a (ε - a) n) : (∑ i, F (obs s n ω i)) ≤ n * ε := by
  simp only [bad, mem_ofPred_eq, not_not, smul_eq_mul, Real.norm_eq_abs] at h
  linarith [(abs_le.mp h).2]

theorem good (hp : pack p ∈ D) (s : IIDSample P N) (g c : ℝ)
    {ε : ℝ} (hε : 0 < ε) {F : ℝ → ℝ} (hF : Measurable F)
    (hi : Integrable F N) (hf : (∫ z, F z ∂N) < ε) :
    ∃ M > 0, Tendsto (fun n ↦ P {ω | ¬ Good g p (obs s n ω) ε c M F}) atTop (𝓝 0) := by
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
  let H := fun z ↦ T g (p, z)
  let A := -Matrix.toEuclideanCLM (𝕜 := ℝ) (I g p)
  let a := ∫ z, F z ∂N
  let : MeasurableSpace (E →L[ℝ] E) := borel _
  let : BorelSpace (E →L[ℝ] E) := ⟨rfl⟩
  have hh := deviations s hε (H_cont hp g).measurable (identities hp g).hessian (moments hp g).2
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

/-! ## Projection onto the free half-space -/

section

open RealInnerProductSpace Asymptotics.Held Asymptotics.LocalLaw

variable {d n : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "V" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

def matrix (g : ℝ) (p : E) (e : Fin d ↪ Fin 3) := (I g p).submatrix e e

def restricted (g : ℝ) (p : E) (e : Fin d ↪ Fin 3) (z : ℝ) :=
  (includeCoordinates e).adjoint (S g (p, z))

theorem block (hp : pack p ∈ D) (g : ℝ) (e : Fin d ↪ Fin 3) :
    ScoreMoments N (restricted g p e) (matrix g p e) := by
  rw [matrix, ← includeCoordinates_information]
  exact scoreMoments_restrict (moments hp g).1 _ (includeCoordinates_isometry e).injective

def normal (j : Fin d) : V := EuclideanSpace.single j (1 : ℝ)

def project (g : ℝ) (p : E) (e : Fin d ↪ Fin 3) (j : Fin d) :=
  Face.project (normal j) (op (matrix g p e)⁻¹ (normal j))

def oracle (g : ℝ) (p : E) (e : Fin d ↪ Fin 3) (j : Fin d) (s : IIDSample P N)
    (n : ℕ) (ω : Ω) :=
  project g p e j (op (matrix g p e)⁻¹ (normalizedScore s (restricted g p e) n ω))

def curve (g : ℝ) (p : E) (e : Fin d ↪ Fin 3) (s : IIDSample P N) (n : ℕ) (ω : Ω) :=
  Face.criterion (op (matrix g p e)) (normalizedScore s (restricted g p e) n ω)

theorem oracle_clt (hp : pack p ∈ D) (g : ℝ) (e : Fin d ↪ Fin 3) (j : Fin d)
    (s : IIDSample P N) :
    TendstoInDistribution (oracle g p e j s) atTop (project g p e j) (fun _ ↦ P)
      (multivariateGaussian 0 (matrix g p e)⁻¹) :=
  ((block hp g e).inverse_information_clt s).continuous_comp (Face.continuous_project _ _)

private theorem normal_inner (j : Fin d) (a : V) : ⟪normal j, a⟫ = a j := by
  simp [normal, EuclideanSpace.inner_single_left]

private theorem normal_pos (hp : pack p ∈ D) (g : ℝ) (e : Fin d ↪ Fin 3) (j : Fin d) :
    0 < ⟪normal j, op (matrix g p e)⁻¹ (normal j)⟫ := by
  have ha : normal j ≠ 0 := by
    intro h
    have h' := congrArg (fun a : V ↦ a j) h
    simp [normal] at h'
  have hm := Matrix.posDef_inv_iff.mpr (block hp g e).posDef
  rw [Matrix.inner_toEuclideanCLM]
  simpa using hm.dotProduct_mulVec_pos
    (show WithLp.ofLp (normal j) ≠ 0 from fun h ↦ ha (WithLp.ofLp_injective 2 h))

theorem tail_projection (hp : pack p ∈ D) (g : ℝ) (e : Fin d ↪ Fin 3) (j : Fin d) (a : V) :
    project g p e j a j = max 0 (a j) := by
  simpa only [project, normal_inner] using! Face.project_depth (normal_pos hp g e j) a

/-- The limiting fitted-tail coordinate has an atom of mass one half at zero. -/
theorem tail_atom (hp : pack p ∈ D) (g : ℝ) (e : Fin d ↪ Fin 3) (j : Fin d) :
    ((multivariateGaussian 0 (matrix g p e)⁻¹).map
      (fun a : V ↦ project g p e j a j)) {0} = 1 / 2 := by
  have h := Face.gaussian_information_coordinate
    (Matrix.posDef_inv_iff.mpr (block hp g e).posDef).posSemidef (normal j)
  have he : (fun a : V ↦ project g p e j a j) =
      (fun x : ℝ ↦ max 0 x) ∘ (fun a : V ↦ ⟪normal j, a⟫) := by
    funext a
    rw [tail_projection hp, Function.comp_apply, normal_inner]
  rw [he, ← Measure.map_map (by fun_prop) (by fun_prop), h.map_eq]
  exact Face.gaussian_censored_atom _ (Real.toNNReal_pos.mpr (normal_pos hp g e j)).ne'

omit [IsProbabilityMeasure P] in
theorem gap (hp : pack p ∈ D) (g : ℝ) (e : Fin d ↪ Fin 3) (j : Fin d)
    (s : IIDSample P N) : ∃ k > 0, ∀ n ω (a : V), 0 ≤ a j →
      k/2 * ‖a - oracle g p e j s n ω‖^2 ≤
        curve g p e s n ω a - curve g p e s n ω (oracle g p e j s n ω) := by
  have hm := block hp g e
  let L := op (matrix g p e)
  have hpos (a : V) (ha : a ≠ 0) : 0 < ⟪L a, a⟫ := by
    unfold L
    rw [real_inner_comm, Matrix.inner_toEuclideanCLM]
    simpa using hm.posDef.dotProduct_mulVec_pos
      (show WithLp.ofLp a ≠ 0 from fun h ↦ ha (WithLp.ofLp_injective 2 h))
  have hsym (a b : V) : ⟪L a, b⟫ = ⟪L b, a⟫ :=
    (information_inner_comm hm.posDef.isHermitian a b).trans (real_inner_comm _ _)
  obtain ⟨k, hk, hb⟩ := exists_quadratic_lower_bound L hpos
  have hinv (a : V) : L (op (matrix g p e)⁻¹ a) = a := by
    unfold L
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv _ ((Matrix.isUnit_iff_isUnit_det _).mp hm.posDef.isUnit), map_one]
    rfl
  let H : Face.Information L := ⟨hsym, k, hk, hb⟩
  refine ⟨k, hk, fun n ω a ha ↦ ?_⟩
  exact Face.project_growth H (hinv _) (hinv _) (normal_pos hp g e j) (by rwa [normal_inner])

theorem norm_inc (e : Fin d ↪ Fin 3) (a : V) : ‖includeCoordinates e a‖ = ‖a‖ := by
  simpa [dist_eq_norm] using (includeCoordinates_isometry e).dist_eq a 0

omit [IsProbabilityMeasure P] in
theorem curve_eq (g : ℝ) (p : E) (e : Fin d ↪ Fin 3)
    (s : IIDSample P N) (hn : 0 < n) (ω : Ω) (a : V) :
    curve g p e s n ω (sqrt (n : ℝ) • a) =
      n * ⟪op (I g p) (includeCoordinates e a), includeCoordinates e a⟫ / 2 -
        ∑ i, ⟪S g (p, obs s n ω i), includeCoordinates e a⟫ := by
  have hs : 0 < sqrt (n : ℝ) := by positivity
  simp only [curve, Face.criterion, normalizedScore, map_smul, real_inner_smul_left,
    real_inner_smul_right]
  rw [← mul_assoc (sqrt (n : ℝ)) (sqrt (n : ℝ))⁻¹, mul_inv_cancel₀ hs.ne', one_mul,
    ← mul_assoc, ← pow_two, sq_sqrt (Nat.cast_nonneg n), matrix,
    ← includeCoordinates_information, information_quadratic]
  rw [← Fin.sum_univ_eq_sum_range, sum_inner]
  simp only [restricted, obs, ContinuousLinearMap.adjoint_inner_left]

end

/-! ## Relative error on the empirical event -/

section

open RealInnerProductSpace Asymptotics.Held

variable {n d : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {ε δ c M R : ℝ} {F : ℝ → ℝ}
local notation "V" => EuclideanSpace ℝ (Fin d)

def total (g : ℝ) (p : E) (z : Fin n → ℝ) (v : E) := ∑ i, loss g p (z i) v

theorem clear {v : V} {z : Fin n → ℝ} (hg : Good g p z ε c M F) (hm : 0 < M)
    (hb : n * ‖v‖ ^ 2 ≤ R ^ 2) (ha : M * R ^ 2 * ‖v‖ ≤ 1 / 8) (i : Fin n) :
    W c (z i) * ‖v‖ ≤ 1 := by
  have hu : W c (z i)^3 ≤ (n : ℝ) * M :=
    (Finset.single_le_sum (f := fun j ↦ W c (z j)^3) (fun j _ ↦ by unfold W; positivity)
      (Finset.mem_univ i)).trans hg.2.1
  have h : (W c (z i) * ‖v‖)^3 ≤ 1 / 8 := by
    rw [mul_pow]
    linarith only [mul_le_mul_of_nonneg_right hu (pow_nonneg (norm_nonneg v) 3),
      mul_le_mul_of_nonneg_right hb (mul_nonneg hm.le (norm_nonneg v)), ha]
  by_contra! h'
  linarith [pow_le_pow_left₀ (by norm_num : (0 : ℝ) ≤ 1) h'.le 3]

theorem compare_quadratic (s : IIDSample P N) (hn : 0 < n) (ω : Ω)
    (e : Fin d ↪ Fin 3) (a : V) (hG : Good g p (obs s n ω) ε c M F) :
    |(∑ i, quadratic g p (obs s n ω i) (includeCoordinates e a)) +
      curve g p e s n ω (sqrt (n : ℝ) • a)| ≤ n * ε * ‖a‖ ^ 2 / 2 := by
  let L := (∑ i, T g (p, obs s n ω i)) +
    (n : ℝ) • Matrix.toEuclideanCLM (𝕜 := ℝ) (I g p)
  let v := includeCoordinates e a
  have hh : |⟪L v, v⟫| ≤ n * ε * ‖v‖ ^ 2 := by
    rw [sq, ← mul_assoc]
    exact (abs_real_inner_le_norm (L v) v).trans (mul_le_mul_of_nonneg_right
      ((L.le_opNorm _).trans (mul_le_mul_of_nonneg_right hG.2.2 (norm_nonneg _)))
      (norm_nonneg _))
  have ht : |⟪L v, v⟫ / 2| ≤ n * ε * ‖v‖ ^ 2 / 2 := by
    rw [abs_div, abs_of_pos (by norm_num : (0 : ℝ) < 2)]
    gcongr
  rw [curve_eq _ _ _ _ hn]
  simp only [quadratic, Finset.sum_add_distrib, ← Finset.sum_div]
  simp only [L, v, add_apply, sum_apply, smul_apply, inner_add_left, sum_inner,
    real_inner_smul_left, norm_inc] at ht
  convert ht using 2
  ring

theorem compare_error (s : IIDSample P N) (hn : 0 < n) (ω : Ω)
    (e : Fin d ↪ Fin 3) (a : V) (hε : 0 < ε) (hG : Good g p (obs s n ω) (ε / 2) c M F)
    (t : ℝ) (ht : |t| = 1)
    (h : ∀ i, t * (loss g p (obs s n ω i) (includeCoordinates e a) -
      quadratic g p (obs s n ω i) (includeCoordinates e a)) ≤ F (obs s n ω i) * ‖a‖ ^ 2) :
    t * (total g p (obs s n ω) (includeCoordinates e a) +
      curve g p e s n ω (sqrt (n : ℝ) • a)) ≤ ε * ‖sqrt (n : ℝ) • a‖^2 := by
  have hx := compare_quadratic s hn ω e a hG
  let k := curve g p e s n ω (sqrt (n : ℝ) • a)
  let q := ∑ i, quadratic g p (obs s n ω i) (includeCoordinates e a)
  have hm : t * (q+k) ≤ n * (ε / 2) * ‖a‖ ^ 2 / 2 := by
    refine (le_abs_self _).trans ?_
    rw [abs_mul, ht, one_mul]
    exact hx
  have hy := Finset.sum_le_sum (s := Finset.univ) (fun i _ ↦ h i)
  rw [← Finset.mul_sum, Finset.sum_sub_distrib, ← Finset.sum_mul] at hy
  have hb := hy.trans (mul_le_mul_of_nonneg_right hG.1 (sq_nonneg _))
  rw [GandhZeroOracle.scale_sq]
  unfold total
  unfold k q at hm
  linarith only [hb, hm, mul_nonneg (mul_nonneg (Nat.cast_nonneg (α := ℝ) n) hε.le)
    (sq_nonneg ‖a‖)]

end

/-! ## Comparison of the likelihood products -/

section

open Asymptotics.Held

variable {d n : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {ε δ c M R : ℝ} {F : ℝ → ℝ}
local notation "V" => EuclideanSpace ℝ (Fin d)

def Best (g : ℝ) (p : E) (e : Fin d ↪ Fin 3) (z : Fin n → ℝ) (a : V) : Prop :=
  pack (p + includeCoordinates e a) ∈ D ∧
    ∀ b : V, pack (p + includeCoordinates e b) ∈ D →
      lik g (Q g (pack p) ∘ z) (pack (p + includeCoordinates e b)) ≤
        lik g (Q g (pack p) ∘ z) (pack (p + includeCoordinates e a))

theorem product {z : Fin n → ℝ} {e : Fin d ↪ Fin 3} {a b : V} (hn : 0 < n)
    (hm : Best g p e z a)
    (hb : ∀ i, p + includeCoordinates e b ∈ feasible g (Q g (pack p) (z i))) :
    (∀ i, p + includeCoordinates e a ∈ feasible g (Q g (pack p) (z i))) ∧
    total g p z (includeCoordinates e b) ≤ total g p z (includeCoordinates e a) := by
  let x := Q g (pack p) ∘ z
  have hprod : 0 < lik g x (pack (p + includeCoordinates e b)) :=
    Finset.prod_pos fun i _ ↦ (pos_iff _ _ _).mpr (hb i).2
  have hle := hm.2 b (hb ⟨0, hn⟩).1
  have hprod' := hprod.trans_le hle
  refine ⟨fun i ↦ ⟨hm.1, (pos_iff _ _ _).mp (all_pos x hprod' i)⟩, ?_⟩
  simp only [total, loss, Finset.sum_sub_distrib]
  refine sub_le_sub ?_ le_rfl
  have he (u : E) (hu : 0 < lik g x (pack u)) :
      log (lik g x (pack u)) = ∑ i, ell g (Q g (pack p) (z i)) u :=
    Real.log_prod (fun i _ ↦ (all_pos x hu i).ne')
  rw [← he _ hprod, ← he _ hprod']
  exact Real.log_le_log hprod hle

theorem compare_trial (s : IIDSample P N) (hn : 0 < n) (ω : Ω) (e : Fin d ↪ Fin 3)
    (a b : V) (hε : 0 < ε) (hG : Good g p (obs s n ω) (ε / 2) c M F)
    (hB : Budget g p δ c F) (ha : ‖a‖ < δ) (hb : ‖b‖ < δ)
    (hta : 0 ≤ includeCoordinates e a 2) (htb : 0 ≤ includeCoordinates e b 2)
    (hs : ∀ i, W c (obs s n ω i) * ‖b‖ ≤ 1)
    (hm : Best g p e (obs s n ω) a) :
    let qa := curve g p e s n ω (sqrt (n : ℝ) • a)
    let qb := curve g p e s n ω (sqrt (n : ℝ) • b)
    let ca := min qa (-total g p (obs s n ω) (includeCoordinates e a))
    let cb := max qb (-total g p (obs s n ω) (includeCoordinates e b))
    |ca-qa| ≤ ε*(1+‖sqrt (n : ℝ) • a‖^2) ∧ |cb-qb| ≤ ε*(1+‖sqrt (n : ℝ) • b‖^2) ∧
      ca ≤ cb + ε := by
  have hsafe (i : Fin n) := (hB (obs s n ω i) _ ((norm_inc e b).trans_lt hb) htb).2
    (by rw [norm_inc]; exact hs i)
  obtain ⟨hfeas, hle⟩ := product hn hm (b := b) (fun i ↦ (hsafe i).1)
  refine GandhZeroOracle.clipped hε (sq_nonneg _) (sq_nonneg _) ?_ ?_ hle
  · have h := compare_error s hn ω e a hε hG 1 (by norm_num)
    rw [← one_mul (total _ _ _ _ + _)]
    apply h
    intro i
    rw [one_mul, ← norm_inc e a]
    exact (hB _ _ ((norm_inc e a).trans_lt ha) hta).1 (hfeas i)
  · have h := compare_error s hn ω e b hε hG (-1) (by norm_num)
    rw [← neg_one_mul]
    apply h
    intro i
    rw [neg_one_mul, ← norm_inc e b]
    exact neg_le_abs _ |>.trans (hsafe i).2

end

/-! ## Convergence in probability to the quadratic oracle -/

section

open Asymptotics.Held Asymptotics.LocalLaw

variable {d : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "V" => EuclideanSpace ℝ (Fin d)

def Maximizes (g : ℝ) (p : E) (e : Fin d ↪ Fin 3) (s : IIDSample P N)
    (θ : V) (m : EstimatorSequence Ω V) : Prop :=
  Tendsto (fun n ↦ P {ω | ¬ Best g p e (obs s n ω) (m.estimate n ω - θ)}) atTop (𝓝 0)

private theorem free_tail (e : Fin d ↪ Fin 3) (j : Fin d) (hj : e j = 2) (u : V) :
    includeCoordinates e u 2 = u j := by
  rw [← hj, includeCoordinates_free]

private theorem rescale_nonneg (j : Fin d) {a : V} {t : ℝ} (ha : 0 ≤ a j)
    (ht : 0 ≤ t) : 0 ≤ (t • a) j := by
  rw [PiLp.smul_apply, smul_eq_mul]
  exact mul_nonneg ht ha

omit [IsProbabilityMeasure P] in
private theorem on_event (ht : p 2 = 0) (e : Fin d ↪ Fin 3)
    (j : Fin d) (hj : e j = 2) (s : IIDSample P N)
    {n : ℕ} (ω : Ω) (u b : V) (hb2 : 0 ≤ b j)
    {r ε c M R : ℝ} {f : ℝ → ℝ} (hM : 0 < M) (hε : 0 < ε)
    (hbudget : Budget g p r c f)
    (htrial : 0 < n ∧ ∀ a : V, ‖sqrt (n : ℝ) • a‖ ≤ R →
      ‖a‖ < r ∧ n * ‖a‖ ^ 2 ≤ R ^ 2 ∧ M * R ^ 2 * ‖a‖ ≤ 1 / 8)
    (hu : ‖u‖ < r) (hF : Best g p e (obs s n ω) u)
    (hG : Good g p (obs s n ω) (ε / 2) c M f) (hR : ‖b‖ ≤ R) :
    let a := sqrt (n : ℝ) • u
    let v := (sqrt (n : ℝ))⁻¹ • b
    let qa := curve g p e s n ω a
    let qb := curve g p e s n ω b
    let ca := min qa (-total g p (obs s n ω) (includeCoordinates e u))
    let cb := max qb (-total g p (obs s n ω) (includeCoordinates e v))
    0 ≤ a j ∧ |ca - qa| ≤ ε * (1 + ‖a‖ ^ 2) ∧
      |cb - qb| ≤ ε * (1 + ‖b‖ ^ 2) ∧ ca ≤ cb + ε := by
  intro a v qa qb ca cb
  have hn' : 0 < sqrt (n : ℝ) := sqrt_pos.mpr (by exact_mod_cast htrial.1)
  have hu2 : 0 ≤ includeCoordinates e u 2 := by
    have h : 0 ≤ p 2 + includeCoordinates e u 2 := hF.1.2
    rwa [ht, zero_add] at h
  have hua : 0 ≤ u j := by rwa [free_tail _ _ hj] at hu2
  have hv2 : 0 ≤ includeCoordinates e v 2 := by
    rw [free_tail _ _ hj]
    exact rescale_nonneg j hb2 (inv_nonneg.mpr hn'.le)
  refine ⟨rescale_nonneg j hua hn'.le, ?_⟩
  have hb : sqrt (n : ℝ) • v = b := smul_inv_smul₀ hn'.ne' _
  obtain ⟨hv, hv', hv''⟩ := htrial.2 v (by rw [hb]; exact hR)
  have hc' := compare_trial s htrial.1 ω e u v hε hG
    hbudget hu hv hu2 hv2 (clear (v := v) hG hM hv' hv'') hF
  dsimp only at hc'
  rw [hb] at hc'
  exact hc'

theorem expansion (hp : pack p ∈ D) (ht : p 2 = 0) (e : Fin d ↪ Fin 3)
    (j : Fin d) (hj : e j = 2) (s : IIDSample P N) (θ : V) (m : EstimatorSequence Ω V)
    (hc : Consistent P m.estimate θ) (hm : Maximizes g p e s θ m) :
    TendstoInMeasure P (fun n ω ↦ rootNError m.estimate θ n ω - oracle g p e j s n ω)
      atTop (fun _ ↦ 0) := by
  have hbounded := boundedInProbability_of_limit (oracle_clt hp g e j s)
  obtain ⟨k, hk, hgap⟩ := gap hp g e j s
  let a := rootNError m.estimate θ
  let b := oracle g p e j s
  let u := fun n ω ↦ m.estimate n ω - θ
  let v := fun (n : ℕ) ω ↦ (sqrt (n : ℝ))⁻¹ • b n ω
  let qa := fun n ω ↦ curve g p e s n ω (a n ω)
  let qb := fun n ω ↦ curve g p e s n ω (b n ω)
  refine (LocalLaw.tendsto_of_comparison (a := a) (qa := qa) (qb := qb)
    (Aa := fun n ω ↦ min (qa n ω) (-total g p (obs s n ω) (includeCoordinates e (u n ω))))
    (Ab := fun n ω ↦ max (qb n ω) (-total g p (obs s n ω) (includeCoordinates e (v n ω))))
    hk hbounded ?_).1
  intro ε hε R η hη
  obtain ⟨r, hr, c, f, hf, hi, hsmall, hbudget⟩ := budget hp ht g (half_pos hε)
  obtain ⟨M, hM, hgood⟩ := good hp s g c (half_pos hε) hf hi hsmall
  have hnear := tendstoInMeasure_iff_dist.mp hc r hr
  let C := fun n ↦ {ω | r ≤ dist (m.estimate n ω) θ}
  let F := fun n ↦ {ω | ¬ Best g p e (obs s n ω) (u n ω)}
  let G := fun n ↦ {ω | ¬ Good g p (obs s n ω) (ε / 2) c M f}
  have hbad : Tendsto (fun n ↦ P (C n) + P (F n) + P (G n)) atTop (𝓝 0) := by
    have hh := (hnear.add (show Tendsto (fun n ↦ P (F n)) atTop (𝓝 0) from hm)).add hgood
    simpa only [zero_add] using hh
  filter_upwards [hbad.eventually (Iio_mem_nhds hη),
    GandhZeroOracle.trial (d := d) (R := R) hM hr] with n hn htrial
  refine ⟨(C n ∪ F n ∪ G n)ᶜ, ?_, fun ω hω hR ↦ ?_⟩
  · rw [compl_compl]
    exact ((measure_union_le _ _).trans
      (add_le_add (measure_union_le _ _) le_rfl)).trans_lt hn
  simp only [C, F, G, mem_compl_iff, mem_union, mem_ofPred_eq, not_or, not_le, not_not] at hω
  obtain ⟨⟨hC, hF⟩, hG⟩ := hω
  have hb2 : 0 ≤ b n ω j := by
    unfold b oracle
    rw [tail_projection hp]
    exact le_max_left _ _
  have hu : ‖u n ω‖ < r := by rwa [dist_eq_norm] at hC
  have he := on_event ht e j hj s ω (u n ω) (b n ω) hb2 hM hε hbudget htrial hu hF hG hR
  exact ⟨hgap n ω (a n ω) he.1, he.2⟩

def ProjectedLimit (P : Measure Ω) (g : ℝ) (p : E) (e : Fin d ↪ Fin 3)
    (j : Fin d) (θ : V) (m : EstimatorSequence Ω V) [IsProbabilityMeasure P] : Prop :=
  (matrix g p e).PosDef ∧
    TendstoInDistribution (rootNError m.estimate θ) atTop (project g p e j) (fun _ ↦ P)
      (multivariateGaussian 0 (matrix g p e)⁻¹)

theorem asymptotic (hp : pack p ∈ D) (ht : p 2 = 0) (e : Fin d ↪ Fin 3)
    (j : Fin d) (hj : e j = 2) (s : IIDSample P N) (θ : V) (m : EstimatorSequence Ω V)
    (hc : Consistent P m.estimate θ) (hm : Maximizes g p e s θ m) :
    ProjectedLimit P g p e j θ m := by
  refine ⟨(block hp g e).posDef, ?_⟩
  exact limit_of_sub_tendstoInMeasure (oracle_clt hp g e j s)
    (fun n ↦ (((m.measurable_estimate n).sub_const _).const_smul (sqrt (n : ℝ))).aemeasurable)
    (expansion hp ht e j hj s θ m hc hm)

end

/-! ## Pointwise laws for the three coordinate holds -/

section

open Asymptotics.Held

variable {d : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {r : Param} {A : Hold}

omit [IsProbabilityMeasure P] in
theorem lift (hp : r ∈ D) (ht : r.2 = 0) (s : IIDSample P (μ g r)) :
    ∃ t : IIDSample P N, ∀ᵐ ω ∂P, ∀ i, Q g r (t.obs i ω) = s.obs i ω := by
  let l (x : ℝ) := (x - r.1.1) / r.1.2
  let f (x : ℝ) := if g = 0 then l x else log (1 + g * l x) / g
  have hm : Measurable f := by
    by_cases hg : g = 0 <;> simp only [f, hg, ↓reduceIte, l] <;> fun_prop
  refine IIDSample.lift_map (ν := N) (Q_cont r g).measurable hm ?_ rfl s
  intro z
  have hl : l (Q g r z) = Gandh.base g z := by
    simp only [l, Q, forward, Gandh.shape, ht, zero_mul, Real.exp_zero, mul_one,
      add_sub_cancel_left]
    exact mul_div_cancel_left₀ _ hp.1.ne'
  simp only [f, hl, Gandh.base]
  by_cases hg : g = 0
  · simp [hg]
  simp only [hg, ↓reduceIte]
  rw [show 1 + g * ((exp (g*z) - 1) / g) = exp (g*z) by field_simp; ring,
    Real.log_exp, mul_div_cancel_left₀ _ hg]

omit [IsProbabilityMeasure P] in
theorem lifted_max (e : Fin d ↪ Fin 3) (hs : Slice r A e)
    (s : IIDSample P (μ g r)) (m : EstimatorSequence Ω Param) (hm : Fits s g (adm A) m)
    (t : IIDSample P N) (h : ∀ᵐ ω ∂P, ∀ i, Q g r (t.obs i ω) = s.obs i ω) :
    Maximizes g (unpack r) e t (extract e r) (projected e m) := by
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hm
    (fun _ ↦ bot_le) (fun n ↦ measure_mono_ae ?_)
  filter_upwards [h] with ω hω
  intro hb hx
  apply hb
  have he : unpack r + includeCoordinates e
      ((projected e m).estimate n ω - extract e r) = unpack (m.estimate n ω) :=
    hs.recover _ hx.1
  have ho : Q g (pack (unpack r)) ∘ obs t n ω = fun i : Fin n ↦ s.obs i ω :=
    funext fun i ↦ hω i
  rw [Best, he, ho, pack_unpack]
  refine ⟨hx.1.1, fun b hq ↦ hx.2 ⟨hq, ?_⟩⟩
  have hz := hs.held (b + extract e r)
  simpa only [liftBlock, chart, add_sub_cancel_right] using hz

def BoundaryFit (_s : IIDSample P (μ g r)) (e : Fin d ↪ Fin 3) (j : Fin d)
    (m : EstimatorSequence Ω Param) : Prop :=
  Consistent P m.estimate r ∧
    ProjectedLimit P g (unpack r) e j (extract e r) (projected e m)

theorem limit (hp : r ∈ D) (ht : r.2 = 0) (e : Fin d ↪ Fin 3) (j : Fin d) (hj : e j = 2)
    (hs : Slice r A e) (s : IIDSample P (μ g r)) (m : EstimatorSequence Ω Param)
    (hc : Consistent P m.estimate r) (hm : Fits s g (adm A) m) : BoundaryFit s e j m := by
  obtain ⟨t, hl⟩ := lift hp ht s
  exact ⟨hc, asymptotic (p := unpack r) hp ht e j hj t _ _ (projected_consistent e m hc)
    (lifted_max e hs s m hm t hl)⟩

/-- Scale and tail free, median and skew held. -/
theorem scale_tail_limit (hp : r ∈ D) (ht : r.2 = 0) (s : IIDSample P (μ g r))
    (m : EstimatorSequence Ω Param) (hm : Fits s g (adm (fixedMedian r.1.1)) m) :
    BoundaryFit s scaleTail 1 m := by
  have hc := median_held (S := adm (fixedMedian r.1.1)) s m ⟨hp, rfl⟩ (subset_refl _) hm
  exact limit hp ht scaleTail 1 rfl (slice_median r) s m hc hm

/-- Median and tail free, scale and skew held. -/
theorem median_tail_limit (hp : r ∈ D) (ht : r.2 = 0) (s : IIDSample P (μ g r))
    (m : EstimatorSequence Ω Param) (hm : Fits s g (adm (fixedScale r.1.2)) m) :
    BoundaryFit s medianTail 1 m := by
  have hc := scale_held (S := adm (fixedScale r.1.2)) s m ⟨hp, rfl⟩ (subset_refl _) hm
  exact limit hp ht medianTail 1 rfl (slice_scale r) s m hc hm

/-- Tail alone free. -/
theorem tail_only_limit (hp : r ∈ D) (ht : r.2 = 0) (s : IIDSample P (μ g r))
    (m : EstimatorSequence Ω Param) (hm : Fits s g (adm {r.1}) m) :
    BoundaryFit s tailOnly 0 m := by
  have hc := scale_held (S := adm {r.1}) s m ⟨hp, rfl⟩ (fun q hq ↦
    ⟨hq.1, congrArg Prod.snd (show q.1 = r.1 from hq.2)⟩) hm
  exact limit hp ht tailOnly 0 rfl (slice_both r) s m hc hm

end
end
end Asymptotics.GandhBoundary
end
