module

public import Asymptotics.Families.FKMLJointMixed
public import Asymptotics.Families.FKMLJointMLE
public import Asymptotics.Families.FKMLJointJacobian
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Shape score expansion from the fixed-endpoint empirical Jacobian

Hold the two endpoints at truth while integrating the score derivative
along the shape segment. Restore the fitted endpoints using uniform
control of the mixed difference.

## Deviations
The pointwise mixed bound and empirical Jacobian control are inputs.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology Asymptotics.Face
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLJoint

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {t r ε a b x : ℝ} {n : ℕ} {w : Ω} {v : Pair}
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)

/-- Uniform empirical derivative comparison at fixed endpoints, in unit directions. -/
def HessianControl (s : IIDSample P unitLaw) (t r : ℝ) : Prop :=
  ∀ ε : ℝ, 0 < ε → ∃ δ > (0:ℝ), ∀ᶠ i in highProbability P, ∀ a b : ℝ,
    dist (a,b) (t,r) < δ → ∀ v : Pair, ‖v‖ ≤ 1 →
      ‖vec (empiricalMean s (fun u ↦ H a b
          (trialProb (1+t/r) (gap t r (inside u)) a b) v) i.1 i.2) +
        op (info t r) (vec v)‖ ≤ ε

namespace Assembly

private def embed : Pair →L[ℝ] V :=
  LinearMap.toContinuousLinearMap {
    toFun := vec
    map_add' := by intro a b; ext i; fin_cases i <;> rfl
    map_smul' := by intro c a; ext i; fin_cases i <;> rfl }

private theorem embed_le (v : Pair) : ‖v‖ ≤ ‖embed v‖ := by
  rw [Prod.norm_def]
  exact max_le (PiLp.norm_apply_le (embed v) 0) (PiLp.norm_apply_le (embed v) 1)

private def variation (s : IIDSample P unitLaw) (t r a b : ℝ) (n : ℕ) (w : Ω)
    (v : Pair) :=
  embed (empiricalMean s (fun u ↦ H a b
    (trialProb (1+t/r) (gap t r (inside u)) a b) v) n w) + op (info t r) (embed v)

private theorem homogeneous (s : IIDSample P unitLaw) (c : ℝ) :
    variation s t r a b n w (c • v) = c • variation s t r a b n w v := by
  unfold variation empiricalMean
  simp only [H_smul,← Finset.smul_sum,map_smul,smul_add]
  rw [smul_comm]

private theorem arbitrary_direction (s : IIDSample P unitLaw) (hε : 0 < ε)
    (hb : ∀ u : Pair, ‖u‖ ≤ 1 → ‖variation s t r a b n w u‖ ≤ ε) (v : Pair) :
    ‖variation s t r a b n w v‖ ≤ ε * ‖embed v‖ := by
  have hh : ‖(‖v‖)⁻¹ • v‖ ≤ 1 := by
    by_cases hv : v = 0
    · simp [hv]
    rw [norm_smul,Real.norm_eq_abs,abs_of_nonneg (by positivity),
      inv_mul_cancel₀ (norm_ne_zero_iff.mpr hv)]
  have he : ‖v‖ • ((‖v‖)⁻¹ • v) = v := by
    by_cases hv : v = 0
    · simp [hv]
    exact smul_inv_smul₀ (norm_ne_zero_iff.mpr hv) v
  have h := homogeneous (t:=t) (r:=r) (a:=a) (b:=b) (n:=n) (w:=w)
    (v:=(‖v‖)⁻¹ • v) s ‖v‖
  rw [he] at h
  rw [h,norm_smul,Real.norm_eq_abs,abs_of_nonneg (norm_nonneg _),mul_comm]
  exact mul_le_mul (hb _ hh) (embed_le v) (norm_nonneg _) hε.le

private def line (t r : ℝ) (v : Pair) (x : ℝ) : Pair := (t,r) + x • v

private def term (t r : ℝ) (v : Pair) (u x : ℝ) :=
  fittedScore t r ((0,0),line t r v x) u

private theorem term_deriv (ht : 0 < t) (hr : 0 < r)
    (ha : (line t r v x).1 ∈ ShapeRange) (hb : (line t r v x).2 ∈ ShapeRange) (u : ℝ) :
    let z := line t r v x
    HasDerivAt (term t r v u) (H z.1 z.2
      (trialProb (1+t/r) (gap t r (inside u)) z.1 z.2) v) x := by
  intro z
  have hd := trial_deriv ha hb (by positivity : 0 < 1+t/r)
    (gap_inside ht hr (inside_mem u)) v
  rw [← sub_self x] at hd
  have hc := hd.scomp (h:=fun y ↦ y-x) x ((hasDerivAt_id' x).sub_const x)
  rw [one_smul] at hc
  refine hc.congr_of_eventuallyEq (Eventually.of_forall fun y ↦ ?_)
  simp only [Function.comp_apply,term,fittedScore,spanUnits,distance,line,Prod.fst_add,
    Prod.snd_add,Prod.smul_fst,Prod.smul_snd,smul_eq_mul,mul_zero,add_zero,
    show ∀ a b : ℝ, a+x*b+(y-x)*b = a+y*b by intro a b; ring]

private def pathScore (s : IIDSample P unitLaw) (t r : ℝ) (n : ℕ) (w : Ω)
    (v : Pair) (x : ℝ) :=
  (√(n:ℝ))⁻¹ • embed (∑ j ∈ Finset.range n, term t r v (s.obs j w) x) +
    x • op (info t r) (√(n:ℝ) • embed v)

private theorem path_deriv (s : IIDSample P unitLaw) (ht : 0 < t) (hr : 0 < r)
    (hn : 0 < (n : ℝ)) (w : Ω)
    (ha : (line t r v x).1 ∈ ShapeRange) (hb : (line t r v x).2 ∈ ShapeRange) :
    let z := line t r v x
    HasDerivAt (pathScore s t r n w v) (√(n:ℝ) • variation s t r z.1 z.2 n w v) x := by
  intro z
  have hd := HasDerivAt.fun_sum (u:=Finset.range n)
    (fun j _ ↦ term_deriv ht hr ha hb (s.obs j w))
  have hc := (embed.hasFDerivAt.comp_hasDerivAt x hd).const_smul (√(n:ℝ))⁻¹
  have hx := hc.add ((hasDerivAt_id' x).smul_const (op (info t r) (√(n:ℝ) • embed v)))
  have he : (√(n:ℝ))⁻¹ = √(n:ℝ) * (n:ℝ)⁻¹ := by
    field_simp
    rw [sq_sqrt hn.le]
  simp only [one_smul] at hx
  convert hx using 1
  · rfl
  unfold variation empiricalMean z
  rw [smul_add,map_smul,map_smul,smul_smul,← he]

private theorem at_zero (s : IIDSample P unitLaw) (ht : 0 < t) (hr : 0 < r)
    (hp : ∀ j, s.obs j w ∈ Ioo (0 : ℝ) 1) :
    pathScore s t r n w v 0 = normalizedScore s (central t r) n w := by
  have he (j : ℕ) : term t r v (s.obs j w) 0 = score t r (s.obs j w) := by
    have hh := fittedScore_truth ht hr (s.obs j w)
    simpa only [term,line,truth,zero_smul,add_zero,inside,ite_eq_left (hp j)] using hh
  simp only [pathScore,he,zero_smul,add_zero,map_sum,normalizedScore]
  rfl

private theorem path_bound_wide (s : IIDSample P unitLaw) (ht : 0 < t) (hr : 0 < r)
    (hn : 0 < (n : ℝ)) (hε : 0 < ε)
    (hp : ∀ j, s.obs j w ∈ Ioo (0 : ℝ) 1)
    (hc : ∀ y ∈ Icc (0 : ℝ) 1, let z := line t r v y
      z.1 ∈ ShapeRange ∧ z.2 ∈ ShapeRange ∧ ∀ u : Pair, ‖u‖ ≤ 1 →
        ‖variation s t r z.1 z.2 n w u‖ ≤ ε)
    (hx : x ∈ Icc (0:ℝ) 1) :
    ‖(√(n:ℝ))⁻¹ • vec (∑ j ∈ Finset.range n, term t r v (s.obs j w) x) -
      (normalizedScore s (central t r) n w - x • op (info t r) (√(n:ℝ) • vec v))‖ ≤
      ε * ‖√(n:ℝ) • vec v‖ := by
  have hd (y : ℝ) (hy : y ∈ Icc (0:ℝ) 1) := path_deriv s ht hr hn w
    (hc y hy).1 (hc y hy).2.1
  have hb (y : ℝ) (hy : y ∈ Icc (0:ℝ) 1) :
      ‖deriv (pathScore s t r n w v) y‖ ≤ ε * ‖√(n:ℝ) • vec v‖ := by
    rw [(hd y hy).deriv,norm_smul,norm_smul,mul_left_comm ε]
    exact mul_le_mul_of_nonneg_left (arbitrary_direction s hε (hc y hy).2.2 v)
      (norm_nonneg _)
  have hh := (convex_Icc (0:ℝ) 1).norm_image_sub_le_of_norm_deriv_le
    (fun y hy ↦ (hd y hy).differentiableAt) hb (left_mem_Icc.mpr zero_le_one) hx
  rw [at_zero s ht hr hp,sub_zero,Real.norm_eq_abs,abs_of_nonneg hx.1] at hh
  rw [sub_sub_eq_add_sub]
  exact hh.trans (mul_le_of_le_one_right (by positivity) hx.2)

private theorem path_bound (s : IIDSample P unitLaw) (ht : 0 < t) (hr : 0 < r)
    (hn : 0 < (n : ℝ)) (hε : 0 < ε)
    (hp : ∀ j, s.obs j w ∈ Ioo (0 : ℝ) 1)
    (hc : ∀ y ∈ Icc (0 : ℝ) 1, let z := line t r v y
      z.1 ∈ Frac ∧ z.2 ∈ Frac ∧ ∀ u : Pair, ‖u‖ ≤ 1 →
        ‖variation s t r z.1 z.2 n w u‖ ≤ ε)
    (hx : x ∈ Icc (0:ℝ) 1) :
    ‖(√(n:ℝ))⁻¹ • vec (∑ j ∈ Finset.range n, term t r v (s.obs j w) x) -
      (normalizedScore s (central t r) n w - x • op (info t r) (√(n:ℝ) • vec v))‖ ≤
      ε * ‖√(n:ℝ) • vec v‖ := by
  apply path_bound_wide s ht hr hn hε hp _ hx
  intro y hy
  exact ⟨inShapeRange (hc y hy).1,inShapeRange (hc y hy).2.1,(hc y hy).2.2⟩

end Assembly

open Assembly

variable [IsProbabilityMeasure P]

/-- The empirical shape-score expansion for all points of the fitted
shape segment, with both endpoints at their fitted values. -/
theorem expansion_of_control (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    {Q : ℕ → Ω → Chart} (h : FitControl s t r Q)
    (hb : MixedBound t r) (hH : HessianControl s t r) :
    ScoreExpansion s t r Q := by
  intro ε hε
  obtain ⟨δ,hδ,hcontrol⟩ := hH ε hε
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have hc := h.consistent
  have hlim : Tendsto (fun i ↦ toChart t r (Q i.1 i.2)) (highProbability P)
      (𝓝 (truth t r)) := by
    rw [← toChart_true ht0 hr0]
    exact (continuousAt_toChart ht0 hr0).tendsto.comp (highProbability_tendsto hc)
  have hf : (Frac ×ˢ Frac : Set Pair) ∈ 𝓝 (t,r) :=
    (isOpen_Ioo.prod isOpen_Ioo).mem_nhds ⟨ht,hr⟩
  obtain ⟨d,hd,hsub⟩ := Metric.mem_nhds_iff.mp hf
  have hp : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 := by
    apply highProbability_of_ae
    filter_upwards with n
    apply ae_all_iff.mpr
    intro j
    exact ((s.law j).ae_iff (measurableSet_Ioo.mem : Measurable (fun x : ℝ ↦ x ∈ Ioo (0:ℝ) 1))).mpr
      (ae_restrict_mem measurableSet_Ioo)
  filter_upwards [mixed_small_of_control s ht hr h hb ε hε,hcontrol,hp,
    highProbability_atTop P (eventually_gt_atTop 0),
    hlim.eventually (Metric.ball_mem_nhds _ (lt_min hd hδ))] with i hmixed hH' hp' hn hq
  intro x hx
  let q := toChart t r (Q i.1 i.2)
  let v := q.2 - (t,r)
  have hc' (y : ℝ) (hy : y ∈ Icc (0:ℝ) 1) :
      (line t r v y).1 ∈ ShapeRange ∧ (line t r v y).2 ∈ ShapeRange ∧ ∀ u : Pair, ‖u‖ ≤ 1 →
        ‖variation s t r (line t r v y).1 (line t r v y).2 i.1 i.2 u‖ ≤ ε := by
    have hh := (Mixed.path_dist t r q hy).trans_lt (Metric.mem_ball.mp hq)
    rw [Prod.dist_eq] at hh
    have he : dist (line t r v y) (t,r) < min d δ := (le_max_right _ _).trans_lt hh
    have hz := hsub (Metric.mem_ball.mpr (lt_min_iff.mp he).1)
    exact ⟨inShapeRange hz.1,inShapeRange hz.2,hH' _ _ (lt_min_iff.mp he).2⟩
  have hu := Assembly.path_bound_wide s ht0 hr0 (Nat.cast_pos.mpr hn) hε hp' hc' hx
  rw [mul_add,mul_one]
  have hsum := add_le_add (hmixed x hx) hu
  rw [← dist_eq_norm,← dist_eq_norm] at hsum
  rw [← dist_eq_norm]
  exact (dist_triangle _ _ _).trans hsum

theorem expansion (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    {Q : ℕ → Ω → Chart} (hm : ∀ n, AEMeasurable (Q n) P)
    (h : Maximizes (leftGaps s t r) Q) (hb : MixedBound t r) (hH : HessianControl s t r) :
    ScoreExpansion s t r Q :=
  expansion_of_control s ht hr (fitControl s ht hr hm h) hb hH

end Asymptotics.FKMLJoint
