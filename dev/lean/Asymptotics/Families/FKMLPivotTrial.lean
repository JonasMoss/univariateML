module

public import Asymptotics.Families.FKMLPivotGrowth
public import Asymptotics.Families.FKMLPivotStationary
import all Asymptotics.Families.FKMLMixedStationary
import all Asymptotics.Families.FKMLRegularGlobal
import Asymptotics.Families.FKMLSlowSlice
import Asymptotics.Families.FKMLSlowWindow
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Fast-shape trial at the reference endpoint

## Deviations
Issue #114. The slow shape stays fixed. The candidate uses the fitted
reference endpoint and the projected central score for the fast shape.
Only those two scaled coordinates are restricted to a bounded window.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q z : Chart} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {Q B : ℕ → Ω → Chart} {n : ℕ} {R : ℝ}

private theorem pivot_holds_iff (d k : Bool) :
    z ∈ pivotHolds d k q ↔
      (if k then (orient d z).1.1 = (orient d q).1.1
        else (orient d z).1.2 = (orient d q).1.2) ∧ (orient d z).2.2 = (orient d q).2.2 := by
  cases d <;> cases k <;> simp [pivotHolds, orient, holds, allowed]

private theorem pivot_move (k : Bool) (hq : q ∈ domain) (ht : 0 < q.2.1)
    (ha : 0 < z.2.1) (hm : 0 < 1 + shift q z)
    (hs : if k then z.1.1 = q.1.1 else z.1.2 = q.1.2) (hr : z.2.2 = q.2.2) :
    move q (pivotStep k q.2.1 (shift q z) (z.2.1 - q.2.1)) = z := by
  have hx : 1 + (z.2.1 - q.2.1) / q.2.1 = z.2.1 / q.2.1 := by field_simp; ring
  rw [pivotStep_move k q hm (by rw [hx]; positivity), hx, add_sub_cancel, ← hr]
  have hσ := hq.1
  cases k
  · change z.1.2 = q.1.2 at hs
    refine Prod.ext ?_ rfl
    refine Prod.ext ?_ hs.symm
    simp only [Bool.false_eq_true, ↓reduceIte, shift, lower, unit, hs]
    field_simp
    ring
  change z.1.1 = q.1.1 at hs
  refine Prod.ext ?_ rfl
  refine Prod.ext hs.symm ?_
  simp only [↓reduceIte, shift, lower, unit, hs]
  field_simp
  ring

private theorem pivot_left_clear (k : Bool) (hq : q ∈ domain) (ht : 0 < q.2.1)
    {p b y : ℝ} (hb : 0 < 1 + b) (hy : 0 < q.2.1 + y)
    (h : 0 < gap q.2.1 q.2.2 p + b) :
    (move q (pivotStep k q.2.1 b y)).1.1 - physical q p <
      (move q (pivotStep k q.2.1 b y)).1.2 / (move q (pivotStep k q.2.1 b y)).2.1 := by
  have hy' : 0 < 1 + y / q.2.1 := by field_simp; linarith
  have he : lower (move q (pivotStep k q.2.1 b y)) = lower q - unit q * b := by
    rw [pivotStep_move k q hb hy', lower, lower, unit]
    cases k <;> simp only [Bool.false_eq_true, ↓reduceIte] <;> field_simp <;> ring
  rw [sub_lt_comm, gap_physical ht]
  change lower (move q _) < _
  rw [he]
  linarith only [mul_pos (show 0 < unit q from div_pos hq.1 ht) h]

private theorem pivot_size (k : Bool) (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hn : 0 < n) (hR : R / √(n : ℝ) ≤ 1 / 4) (hR' : R / √(n : ℝ) < 1 - q.2.1)
    {b Y : ℝ} (hb : |(n : ℝ) ^ q.2.1 * b| ≤ R) (hY : |Y| ≤ R) :
    let y := Y / √(n : ℝ)
    0 < 1 + b ∧ 0 < q.2.1 + y ∧ q.2.1 + y < 1 ∧
      ‖pivotStep k q.2.1 b y‖ ≤ 20 * R / √(n : ℝ) := by
  have hn' : (1 : ℝ) ≤ n := by exact_mod_cast hn
  have hs : √(n : ℝ) ≤ (n : ℝ) ^ q.2.1 := by
    rw [sqrt_eq_rpow]
    exact rpow_le_rpow_of_exponent_le hn' ht.1.le
  rw [abs_mul, abs_of_nonneg (by positivity : 0 ≤ (n : ℝ) ^ q.2.1)] at hb
  have hb' : |b| ≤ R / √(n : ℝ) :=
    (le_div_iff₀' (by positivity)).mpr ((mul_le_mul_of_nonneg_right hs (abs_nonneg b)).trans hb)
  have hy : |Y / √(n : ℝ)| ≤ R / √(n : ℝ) := by
    rw [abs_div, abs_of_nonneg (sqrt_nonneg _)]
    exact div_le_div_of_nonneg_right hY (sqrt_nonneg _)
  refine ⟨by linarith only [(abs_le.mp hb').1,hR], by linarith only [ht.1,(abs_le.mp hy).1,hR],
    by linarith only [(abs_le.mp hy).2,hR'], ?_⟩
  apply (pivotStep_norm k ht (hb'.trans hR) (hy.trans hR)).trans
  linarith only [hb', hy, show 20 * R / √(n : ℝ) = 20 * (R / √(n : ℝ)) by ring]

theorem pivot_coordinates [IsProbabilityMeasure P] (s : IIDSample P unitLaw) (d k : Bool)
    (hq : q ∈ domain) (ht : 0 < (orient d q).2.1) (hf : PivotFit s hq d k Q) :
    ∀ᵐ w ∂P, Tendsto (fun n ↦ Q n w) atTop (𝓝 q) ∧
      Tendsto (fun n ↦ |shift (orient d q) (orient d (Q n w))|) atTop (𝓝 0) ∧
      Tendsto (fun n ↦ (orient d (Q n w)).2.1) atTop (𝓝 (orient d q).2.1) := by
  have hk : q ∈ pivotHolds d k q := by rw [pivot_holds_iff]; simp
  filter_upwards [Strong.held_mle hq (observed s hq),hf] with w hstrong hfit
  unfold pivotHolds at hk
  have h := (hstrong _ _ _ _ hk).2 (fun n ↦ Q n w) hfit
  have hc : Continuous (fun v : Chart ↦ orient d v) := by
    cases d <;> simp only [orient, Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  have hu := (hc.tendsto q).comp h
  refine ⟨h, ?_, hu.snd_nhds.fst_nhds⟩
  have hl := hu.fst_nhds.fst_nhds.sub (hu.fst_nhds.snd_nhds.div hu.snd_nhds.fst_nhds ht.ne')
  simpa [shift, lower, Function.comp_def] using
    ((tendsto_const_nhds (x := lower (orient d q)) |>.sub hl).div_const (unit (orient d q))).abs

private theorem pivot_admissible (d k : Bool) (hq : q ∈ domain) (ht : 0 < (orient d q).2.1)
    {b y : ℝ} (hb : 0 < 1 + b) (hy : 0 < (orient d q).2.1 + y)
    (hy' : (orient d q).2.1 + y < 1) :
    let z := orient d q
    let v := move z (pivotStep k z.2.1 b y)
    v ∈ domain ∧ orient d v ∈ pivotHolds d k q := by
  intro z v
  have hz : z ∈ domain := orient_domain d hq
  have hy₀ : 0 < 1 + y / z.2.1 := by unfold z; field_simp; linarith only [hy]
  have e : orient d (orient d v) = v := by cases d <;> simp [orient]
  rw [pivot_holds_iff, e]
  unfold v
  rw [pivotStep_move k z hb hy₀]
  refine ⟨⟨?_, ⟨by linarith only [hy], hy'.le⟩, hz.2.2⟩, ?_, rfl⟩
  · cases k
    · exact hz.1
    exact mul_pos hz.1 (mul_pos hb hy₀)
  cases k <;> simp [z]

variable [IsProbabilityMeasure P]

/-- Keep the reference endpoint fixed while varying the fractional shape
by the central projection divided by the square root of the sample size. -/
theorem pivot_trial_data (s : IIDSample P unitLaw) (d k : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hf : PivotFit s hq d k Q) (hfB : PivotBase s hq k B) {R : ℝ} (_hR : 0 < R) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, |scaledShift d q B n w| ≤ R → |pivotTarget s d q k n w| ≤ R →
      let z := orient d q
      PivotData k z (fun i ↦ (fromSide s d).obs i w) n
        (shift z (orient d (Q n w))) (shift z (orient d (B n w)))
        ((orient d (Q n w)).2.1 - z.2.1) (pivotTarget s d q k n w / √(n : ℝ)) := by
  let z := orient d q
  have hz := orient_domain d hq
  have ht0 : 0 < z.2.1 := by unfold z; linarith [ht.1]
  have hr1 : z.2.2 < 1 := by unfold z; linarith [hr.2]
  let S := fromSide s d
  have hlim : Tendsto (fun n : ℕ ↦ R / √(n : ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  filter_upwards [sample_interior s,hf,pivot_coordinates s d k hq ht0 hf,
    pivot_stationary s d k hq ht hr hfB,slow_end_windows S hz.1 hr.2]
    with w hw hfit hconv hB hwin
  filter_upwards [eventually_gt_atTop (0 : ℕ),hfit,hB,hwin (20 * R),
    hlim.eventually (ge_mem_nhds (by norm_num : (0 : ℝ) < 1 / 4)),
    hlim.eventually_lt_const (sub_pos.mpr ht.2),
    hconv.2.1.eventually_lt_const zero_lt_one,
    hconv.2.2.eventually_const_lt ht0,hconv.2.2.eventually_lt_const ht.2]
    with n hn hF href hW hlim' hlim₁ hm ha ha' hBR hT
  let v := orient d (Q n w)
  let m := shift z v
  let b := shift z (orient d (B n w))
  let x := v.2.1 - z.2.1
  let y := pivotTarget s d q k n w / √(n : ℝ)
  have hv : v ∈ domain := orient_domain d hF.1.1
  obtain ⟨hs,hrv⟩ := (pivot_holds_iff d k).mp hF.1.2
  have hm' : 0 < 1 + m := by unfold m v z; linarith only [(abs_lt.mp hm).1]
  have hmove : move z (pivotStep k z.2.1 m x) = v := pivot_move k hz ht0 ha hm' hs hrv
  have hk : q ∈ pivotHolds d k q := by rw [pivot_holds_iff]; simp
  have htrue (i : ℕ) (_ : i < n) : 0 < density ((observed s hq).obs i w) q := by
    change 0 < density (physical q (s.obs i w)) q
    rw [density_on hq (hw i)]
    exact weight_pos hq (hw i)
  have h := isMaxOn_iff.mp hF.2 q ⟨hq, hk⟩
  rw [total_real _ _ _ _ htrue] at h
  have hpos := total_positive (observed s hq) n w hF.1.1
    (ne_bot_of_gt (lt_of_lt_of_le (EReal.bot_lt_coe _) h))
  have hdens (i : ℕ) (hi : i < n) :
      0 < density (physical z (S.obs i w)) (move z (pivotStep k z.2.1 m x)) := by
    rw [slow_density s d hq hw _ hF.1.1 hmove i]
    exact hpos i hi
  have hclear (i : ℕ) (hi : i < n) : 0 < gap z.2.1 z.2.2 (S.obs i w) + m := by
    have hd := hdens i hi
    rw [hmove] at hd
    have hv' := fitted_spec ha' (hrv.trans_lt hr1) hd
    have hg := (rpow_pos_of_pos hv'.1.1 v.2.1).trans_le
      (power_le_gap ha hv.2.2 ⟨hv'.1.1.le,hv'.1.2⟩)
    unfold m
    rw [fit_gap hz ht0 ha hv'.2]
    exact div_pos (mul_pos (div_pos hv.1 ha) hg) (div_pos hz.1 ht0)
  obtain ⟨u,hu,hsum⟩ := href
  refine ⟨hmove.symm ▸ hv,hdens,hclear,u,hu,?_⟩
  obtain ⟨hb,hy,hy',hnorm⟩ := pivot_size k ht hn hlim' hlim₁ hBR hT
  obtain ⟨hyD,hyH⟩ := pivot_admissible d k hq ht0 hb hy hy'
  let h := pivotStep k z.2.1 b y
  let Z := orient d (move z h)
  have hZ : Z ∈ domain := orient_domain d hyD
  have hmove' : move z h = orient d Z := by cases d <;> simp [orient,Z]
  have hypos (i : ℕ) (hi : i < n) : 0 < density ((observed s hq).obs i w) Z := by
    obtain ⟨hui,hei⟩ := hu i hi
    have hg := (rpow_pos_of_pos hui.1 z.2.1).trans_le (power_le_gap ht0 hz.2.2
      ⟨hui.1.le, hui.2⟩)
    have hgc : 0 < gap z.2.1 z.2.2 (S.obs i w) + b := by
      rw [hei] at hg
      change 0 < pivotGap k (gap z.2.1 z.2.2 (S.obs i w)) b at hg
      cases k
      · exact hg
      simpa using (lt_div_iff₀ hb).mp hg
    obtain ⟨v',hv',hev⟩ := hW _ hnorm hyD i hi (.inr (pivot_left_clear k hz ht0 hb hy hgc))
    rw [← slow_density s d hq hw Z hZ hmove' i, ← hev, density_on hyD hv']
    exact weight_pos hyD hv'
  have hcmp := isMaxOn_iff.mp hF.2 Z ⟨hZ, hyH⟩
  rw [slow_total s d hq hw Z hZ hmove' hypos,slow_total s d hq hw _ hF.1.1 hmove hpos,
    EReal.coe_le_coe_iff] at hcmp
  refine pivot_loss_growth S k z ht hr hn w u m b x y ?_ hsum hcmp
  unfold y
  rw [mul_div_cancel₀ _ (by positivity)]
  rfl

end Asymptotics.FKMLMixed
