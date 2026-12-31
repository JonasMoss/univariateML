module

public import Asymptotics.Families.FKMLMultiChart
public import Asymptotics.Families.FKMLMixedOptimizer
public import Asymptotics.Families.FKMLPivotWeak
import all Asymptotics.Families.FKMLPivotWeakLimit
import all Asymptotics.Families.FKMLShiftClose
import all Asymptotics.Families.FKMLMixedHeldPole
import Asymptotics.Families.FKMLMixedLocation
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint transfer from an endpoint comparison for the mixed FKML model

## Deviations
Issue #114. The central block may contain several free coordinates,
including a slow shape on its lower face. The likelihood comparison with
a scalar reference is an explicit hypothesis. No tightness or pole-score
condition is required of the joint fit.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLMixed

attribute [local instance] poissonLaw_probability

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {q : Chart} {Q B : ℕ → Ω → Chart}

/-- On the cone the loss in the central quadratic controls all components
at once, including directions coupled by a held location. -/
theorem multi_growth {t r : ℝ} (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ c > 0, ∀ (f : Free) (z x : V), x ∈ cone t r f →
      let J := Matrix.toEuclideanCLM (𝕜 := ℝ) (info t r)
      let y := optimizer ht hr f z
      c * ‖x - y‖ ^ 2 ≤ criterion J z x - criterion J z y := by
  let H := matrixInformation (moments ht hr).posDef
  refine ⟨H.curvature / 2, half_pos H.positive, ?_⟩
  intro f z x hx
  obtain ⟨hy, hmin⟩ := optimizer_spec ht hr f z
  exact growth (cone_convex _ _ f) H hy hx hmin

/-- Compare the scalar endpoint reference B to the joint fit Q.
The right side permits relative errors even before root-n localization. -/
def multiCompare (s : IIDSample P unitLaw) (d : Bool) (f : Free)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (Q B : ℕ → Ω → Chart) : Prop :=
  let z := orient d q
  ∀ R > (0 : ℝ), ∃ c > (0 : ℝ), ∀ ε > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n in atTop,
    |scaledShift d q B n w| ≤ R → ‖optimizer ht hr f (central s d q n w)‖ ≤ R →
      |minLS s d q n w| ≤ R * (minLS s d q n w + scaledShift d q B n w) →
      let m := shift z (orient d (Q n w))
      let b := shift z (orient d (B n w))
      let X := multiError d (!f.loc) q Q n w
      let Y := optimizer ht hr f (central s d q n w)
      c * (‖X - Y‖ ^ 2 + ∑ i ∈ Finset.range n,
        charge z.2.1 z.2.2 ((fromSide s d).obs i w) m b) ≤ ε * (1 + ‖X‖ ^ 2)

private theorem absorb_multi {c k R : ℝ} (hc : 0 < c) (hk : 0 < k) :
    ∃ η > (0 : ℝ), ∀ (X Y : V) (S : ℝ), ‖Y‖ ≤ R → 0 ≤ S →
      c * (‖X - Y‖ ^ 2 + S) ≤ η * (1 + ‖X‖ ^ 2) → ‖X - Y‖ < k ∧ S < k ^ 2 := by
  obtain ⟨η, hη, h⟩ := absorb_contrast (R := R) hc hk
  refine ⟨η, hη, ?_⟩
  intro X Y S hY hS hXY
  have hx : ‖X‖ ≤ ‖X - Y‖ + ‖Y‖ := by simpa using norm_add_le (X - Y) Y
  have hh := h (‖X - Y‖ + ‖Y‖) ‖Y‖ S (by simpa using hY) hS
  rw [add_sub_cancel_right, abs_of_nonneg (norm_nonneg _)] at hh
  exact hh (hXY.trans (by gcongr))

variable [IsProbabilityMeasure P]

omit [IsProbabilityMeasure P] in
private theorem multi_close (s : IIDSample P unitLaw) (d : Bool) (f : Free)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hc : multiCompare s d f ht hr Q B) :
    ∀ R > (0 : ℝ), ∀ ε > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      |scaledShift d q B n w| ≤ R → ‖optimizer ht hr f (central s d q n w)‖ ≤ R →
      |minLS s d q n w| ≤ R →
      |minLS s d q n w| ≤ R * (minLS s d q n w + scaledShift d q B n w) →
      |scaledShift d q Q n w - scaledShift d q B n w| < ε ∧
      ‖multiError d (!f.loc) q Q n w - optimizer ht hr f (central s d q n w)‖ < ε := by
  intro R hR ε hε
  let ρ := min (1 / 2 : ℝ) (min ε (ε / (6 * R)))
  have hk : 0 < ρ := by unfold ρ; positivity
  have hk₁ : ρ ≤ 1 / 2 := min_le_left _ _
  have hke : ρ ≤ ε := (min_le_right _ _).trans (min_le_left _ _)
  have hk₂ : 6 * R * ρ ≤ ε := by
    rw [mul_comm, ← le_div_iff₀ (by positivity)]
    exact (min_le_right _ _).trans (min_le_right _ _)
  obtain ⟨c, hc, hcomp⟩ := hc R hR
  obtain ⟨η, hη, hab⟩ := absorb_multi (R := R) hc hk
  filter_upwards [sample_interior s, hcomp η hη] with w hw hwc
  filter_upwards [eventually_gt_atTop (0 : ℕ), hwc] with n hn hnc hB hY hM hclear
  let x := orient d q
  let t := x.2.1
  let r := x.2.2
  let m := shift x (orient d (Q n w))
  let b₀ := shift x (orient d (B n w))
  let p := fun i ↦ (fromSide s d).obs i w
  let C := fun i ↦ charge t r (p i) m b₀
  have hC (i : ℕ) : 0 ≤ C i := sq_nonneg _
  obtain ⟨hslow, hsmall⟩ := hab _ _ _ hY (Finset.sum_nonneg (s := Finset.range n)
    (fun i _ ↦ hC i)) (hnc hB hY hclear)
  refine ⟨?_, hslow.trans_le hke⟩
  obtain ⟨i, hi, he⟩ := Finset.exists_mem_eq_inf'
    (Finset.nonempty_range_iff.mpr hn.ne') (fun i ↦ (gaps s d q).obs i w)
  have hcharge := (Finset.single_le_sum (f := C) (fun j _ ↦ hC j) hi).trans_lt hsmall
  have hmin : Threshold.sampleMin (gaps s d q) n w = gap t r (p i) := by
    have he' : Threshold.sampleMin (gaps s d q) n w = (gaps s d q).obs i w := by
      simpa [Threshold.sampleMin, hn.ne'] using he
    rw [he', gaps_obs s d hw]
    unfold t r x p
    rw [fromSide_obs s d hw]
  have ht0 : 0 < t := by unfold t x; linarith [ht.1]
  have hp : p i ∈ Ioo (0 : ℝ) 1 := by
    unfold p
    rw [fromSide_obs s d hw]
    exact mark_mem d (hw i)
  have hr' : r ∈ Icc (-1 : ℝ) 1 := ⟨hr.1, by unfold r x; linarith [hr.2]⟩
  have hg := (rpow_pos_of_pos hp.1 t).trans_le (power_le_gap ht0 hr' ⟨hp.1.le, hp.2⟩)
  have hn' : 0 < (n : ℝ) ^ t := rpow_pos_of_pos (Nat.cast_pos.mpr hn) _
  have hG : (n : ℝ) ^ t * gap t r (p i) ≤ R := by
    unfold minLS at hM
    rw [hmin] at hM
    exact (le_abs_self _).trans hM
  change |(n : ℝ) ^ t * b₀| ≤ R at hB
  rw [abs_mul, abs_of_pos hn'] at hB
  change |(n : ℝ) ^ t * m - (n : ℝ) ^ t * b₀| < ε
  rw [← mul_sub, abs_mul, abs_of_pos hn']
  exact absorb_gap hn' hg hk hk₁ hk₂ hG hB hcharge

/-- Transfer of the joint reference peak law to the actual estimator.
The limiting score is independent of the fractional root before projection. -/
theorem multi_limit_of_compare (s : IIDSample P unitLaw) (d : Bool) (f : Free)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hpB : PeakLaw (gaps s d q) (scaledShift d q B) (central s d q))
    (haB : ∀ᶠ i in highProbability P, Accurate (gaps s d q) i.1 i.2 (scaledShift d q B i.1 i.2) 1)
    (hc : multiCompare s d f ht hr Q B) :
    TendstoInDistribution (fun n w ↦ (scaledShift d q Q n w, multiError d (!f.loc) q Q n w)) atTop
      (fun z : PoissonSpace × V ↦ (poissonRoot (1 / (orient d q).2.1) z.1,
        optimizer ht hr f z.2)) (fun _ ↦ P)
      ((poissonLaw (1 / (orient d q).2.1)).prod
        (multivariateGaussian 0 (info (orient d q).2.1 (orient d q).2.2))) := by
  have hclose := multi_close s d f ht hr hc
  have hp : Continuous (optimizer ht hr f) :=
    (argmax_lipschitz (cone_closed _ _ _) (cone_convex _ _ _) (cone_zero _ _ _)
      (matrixInformation (moments ht hr).posDef)).continuous
  unfold PeakLaw at hpB
  have hj := hpB.continuous_comp (continuous_fst.fst.prodMk (hp.comp continuous_snd))
  have hQ (n : ℕ) : AEMeasurable
      (fun w ↦ (scaledShift d q Q n w, multiError d (!f.loc) q Q n w)) P :=
    (shift_measurable d q hm n).prodMk (multiError_measurable d (!f.loc) q hm n)
  refine limit_of_sub_tendstoInMeasure hj hQ ?_
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  let F (n : ℕ) (w : Ω) := (scaledShift d q Q n w, multiError d (!f.loc) q Q n w) -
    (scaledShift d q B n w, optimizer ht hr f (central s d q n w))
  suffices ∀ᶠ i in highProbability P, ‖F i.1 i.2‖ < ε by
    simpa only [F, Function.comp_apply, sub_zero, not_lt] using highProbability_iff.mp this
  let g := gaps s d q
  let t := (orient d q).2.1
  have hr' : (orient d q).2.2 ∈ Icc (-1 : ℝ) 1 := ⟨hr.1, by linarith [hr.2]⟩
  have hmin : BoundedInProbability P (minLS s d q) := min_tight ht hr' g
  apply highProbability_of_bounded hmin
  intro R hR
  apply highProbability_of_bounded (boundedInProbability_of_limit
    (hj.continuous_comp continuous_snd))
  intro T hT
  apply highProbability_of_bounded (boundedInProbability_of_limit
    (hj.continuous_comp continuous_fst))
  intro S hS
  apply highProbability_of_bounded (truth_tight ht hr' g)
  intro L hL
  refine highProbability_of_ae_imp haB ?_ ?_
  · intro n
    have hb := hj.forall_aemeasurable n
    have hm' := (Threshold.aemeasurable_sampleMin g n).const_mul ((n : ℝ) ^ t)
    have ho (i) := (g.law i).aemeasurable
    have hme : AEMeasurable (fun w ↦ ‖residualAt g n w 0‖) P := by
      unfold residualAt Edge.score
      fun_prop
    simp only [imp_iff_not_or, ofPred_or]
    apply (nullMeasurableSet_le hme aemeasurable_const).compl.union
    apply (nullMeasurableSet_le hb.fst.norm aemeasurable_const).compl.union
    apply (nullMeasurableSet_le hb.snd.norm aemeasurable_const).compl.union
    apply (nullMeasurableSet_le hm'.norm aemeasurable_const).compl.union
    exact nullMeasurableSet_lt ((hQ n).sub hb).norm aemeasurable_const
  have hα : 0 < 1 / t - 1 := sub_pos.mpr (exponent ht).1
  let M := 1 + (1 + L) / (1 / t - 1) * R
  have hM : 0 < M := by unfold M; positivity
  have hobs : ∀ᵐ w ∂P, ∀ i, 0 < g.obs i w :=
    ae_all_iff.mpr fun i ↦ ((g.law i).ae_iff
      (by fun_prop : Measurable (fun x : ℝ ↦ 0 < x))).mpr
      (gap_pos_ae (by linarith [ht.1]) hr')
  filter_upwards [hclose (S + T + R + M) (by positivity) ε hε, hobs] with w hw ho
  filter_upwards [hw,eventually_gt_atTop 0] with n hn hn' ha hl hs ht' hr''
  simp only [Function.comp_apply, Real.norm_eq_abs] at hl hs ht' hr''
  obtain ⟨hpos,hclear⟩ := reference_clearance ht g hn' ho hL hr'' hl ha
  unfold F
  rw [Prod.mk_sub_mk, Prod.norm_def, max_lt_iff, Real.norm_eq_abs]
  apply hn (hs.trans (by linarith)) (ht'.trans (by linarith)) (hr''.trans (by linarith))
  exact hclear.trans (mul_le_mul_of_nonneg_right
    (le_add_of_nonneg_left (show 0 ≤ S + T + R by positivity)) hpos.le)

end Asymptotics.FKMLMixed
