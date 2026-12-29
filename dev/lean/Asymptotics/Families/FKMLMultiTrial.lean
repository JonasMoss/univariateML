module

public import Asymptotics.Families.FKMLMultiBound
public import Asymptotics.Families.FKMLMultiChartRemainder
public import Asymptotics.Families.FKMLPivotStationary
import all Asymptotics.Families.FKMLMixedStationary
import all Asymptotics.Families.FKMLRegularGlobal
import Asymptotics.Families.FKMLSlowSlice
import Asymptotics.Families.FKMLSlowWindow
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Mixed FKML trial at the scalar reference endpoint

## Deviations
Issue #114. The location may be held when both scale and fast shape are
free. All bounds here restrict the reference shift and trial coordinates.
The fitted shift and fitted central coordinates need only be consistent.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q z : Chart} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {Q B : ℕ → Ω → Chart}

/-- Holds in physical coordinates, indexed from the fractional side. -/
def multiRegion (d : Bool) (f : Free) (q : Chart) :=
  (orient d) ⁻¹' multiHolds f (orient d q)

theorem multiRegion_self (d : Bool) (f : Free) (q : Chart) : q ∈ multiRegion d f q := by
  rw [multiRegion, mem_preimage, multiHolds_iff]
  simp

theorem multiRegion_closed (d : Bool) (f : Free) (q : Chart) :
    IsClosed (multiRegion d f q) := by
  have hc : Continuous (fun z ↦ orient d z) := by
    cases d <;> simp only [orient, Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  exact (holds_closed _ _ _ _).preimage hc

def MultiFit (s : IIDSample P unitLaw) (hq : q ∈ domain) (d : Bool) (f : Free)
    (Q : ℕ → Ω → Chart) :=
  ∀ᵐ w ∂P, ∀ᶠ n in atTop, Q n w ∈ domain ∩ multiRegion d f q ∧
    IsMaxOn (extendedTotal (observed s hq) logE n w)
      (domain ∩ multiRegion d f q) (Q n w)

variable [IsProbabilityMeasure P]

theorem multi_coordinates_in (k : Bool) (s : IIDSample P unitLaw) (d : Bool) (f : Free)
    (hq : q ∈ domain) (ht : 0 < (orient d q).2.1) (hf : MultiFit s hq d f Q) :
    ∀ᵐ w ∂P, Tendsto (fun n ↦ orient d (Q n w)) atTop (𝓝 (orient d q)) ∧
      Tendsto (fun n ↦ |shift (orient d q) (orient d (Q n w))|) atTop (𝓝 0) ∧
      Tendsto (fun n ↦ ‖multiCoord k (orient d q) (orient d (Q n w))‖) atTop (𝓝 0) := by
  filter_upwards [Strong.consistent hq (observed s hq), hf] with w hstrong hfit
  have h : Tendsto (fun n ↦ Q n w) atTop (𝓝 q) := by
    apply hstrong _ (fun _ ↦ 0) tendsto_const_nhds
    filter_upwards [hfit] with n hn
    exact ⟨hn.1.1, by simpa using isMaxOn_iff.mp hn.2 q ⟨hq, multiRegion_self d f q⟩⟩
  have hc : Continuous (fun v : Chart ↦ orient d v) := by
    cases d <;> simp only [orient, Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  have hu := (hc.tendsto q).comp h
  refine ⟨hu, ?_, ?_⟩
  · have hl := hu.fst_nhds.fst_nhds.sub (hu.fst_nhds.snd_nhds.div hu.snd_nhds.fst_nhds ht.ne')
    simpa [shift, lower, Function.comp_def] using
      ((tendsto_const_nhds (x := lower (orient d q)) |>.sub hl).div_const (unit (orient d q))).abs
  have hs := (orient_domain d hq).1
  have hl := (hu.fst_nhds.snd_nhds.div_const (orient d q).1.2).log (by positivity)
  have ha := hu.snd_nhds.fst_nhds.sub_const (orient d q).2.1
  have hb := hu.snd_nhds.snd_nhds.sub_const (orient d q).2.2
  suffices Tendsto (fun n ↦ multiCoord k (orient d q) (orient d (Q n w)))
      atTop (𝓝 0) by simpa using this.norm
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ) |>.tendsto (0 : Fin 3 → ℝ)).comp
    (f := fun n ↦ WithLp.ofLp (multiCoord k (orient d q) (orient d (Q n w))))
  rw [tendsto_pi_nhds]
  intro i
  fin_cases i
  · cases he : k
    · simpa [multiCoord, he, Function.comp_def, hs.ne'] using hl
    · simpa [multiCoord, he, Function.comp_def] using ha.div_const (orient d q).2.1
  · simpa [multiCoord, Function.comp_def] using ha
  simpa [multiCoord, Function.comp_def] using hb

theorem multi_coordinates (s : IIDSample P unitLaw) (d : Bool) (f : Free)
    (hq : q ∈ domain) (ht : 0 < (orient d q).2.1) (hf : MultiFit s hq d f Q) :
    ∀ᵐ w ∂P, Tendsto (fun n ↦ orient d (Q n w)) atTop (𝓝 (orient d q)) ∧
      Tendsto (fun n ↦ |shift (orient d q) (orient d (Q n w))|) atTop (𝓝 0) ∧
      Tendsto (fun n ↦ ‖multiCoord (!f.loc) (orient d q) (orient d (Q n w))‖) atTop (𝓝 0) :=
  multi_coordinates_in (!f.loc) s d f hq ht hf

/-- The reference score term vanishes. The likelihood contrast between
the fitted parameters and the feasible projected trial is nonnegative. -/
def MultiData (k : Bool) (q : Chart) (p : ℕ → ℝ) (n : ℕ) (m b : ℝ) (x y : V) : Prop :=
  (k = true → q.2.1 * x 0 = x 1) ∧ (k = true → q.2.1 * y 0 = y 1) ∧
  multiChart k q m x ∈ domain ∧ multiChart k q b y ∈ domain ∧
  (∀ i < n, 0 < density (physical q (p i)) (multiChart k q m x)) ∧
  (∀ i < n, 0 < gap q.2.1 q.2.2 (p i) + m) ∧
  (∃ u : ℕ → ℝ, (∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧
    gap q.2.1 q.2.2 (u i) = pivotGap k (gap q.2.1 q.2.2 (p i)) b) ∧
    pivotFactor k q.2.1 m b * (∑ i ∈ Finset.range n, pivotRef k q.2.1 q.2.2 (u i)) = 0) ∧
  (∑ i ∈ Finset.range n, logAt q (p i) (multiStep k q.2.1 b (y 0) (y 1) (y 2))) ≤
    ∑ i ∈ Finset.range n, logAt q (p i) (multiStep k q.2.1 m (x 0) (x 1) (x 2))

theorem trial_at (k : Bool) (s : IIDSample P unitLaw) (d : Bool) (f : Free) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hloc : k = true → f.loc = false) (hfit : MultiFit s hq d f Q) (R : ℝ) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      let z := orient d q
      let m := shift z (orient d (Q n w))
      let p := fun i ↦ (fromSide s d).obs i w
      ∀ b : ℝ, |(n:ℝ)^z.2.1 * b| ≤ R →
      (∃ u : ℕ → ℝ, (∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧
        gap z.2.1 z.2.2 (u i) = pivotGap k (gap z.2.1 z.2.2 (p i)) b) ∧
        pivotFactor k z.2.1 m b * (∑ i ∈ Finset.range n, pivotRef k z.2.1 z.2.2 (u i)) = 0) →
      ∀ y : V, ‖y‖ ≤ R / √(n:ℝ) → (k = true → z.2.1 * y 0 = y 1) →
      multiChart k z b y ∈ domain ∩ multiHolds f z →
      MultiData k z p n m b (multiCoord k z (orient d (Q n w))) y := by
  let z := orient d q
  have hz := orient_domain d hq
  have ht0 : 0 < z.2.1 := by unfold z; linarith [ht.1]
  have hr1 : z.2.2 < 1 := by unfold z; linarith [hr.2]
  let S := fromSide s d
  have hlim : Tendsto (fun n : ℕ ↦ R / √(n : ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  filter_upwards [sample_interior s, hfit, multi_coordinates_in k s d f hq ht0 hfit,
    slow_end_windows S hz.1 hr.2]
    with w hw hfit' hconv hwin
  have hA := hconv.1.snd_nhds.fst_nhds
  filter_upwards [eventually_gt_atTop (0 : ℕ),hfit',hwin (80 * R),
    hlim.eventually (ge_mem_nhds (by norm_num : (0 : ℝ) < 1 / 4)),
    hconv.2.1.eventually_lt_const zero_lt_one,
    hA.eventually_const_lt ht0, hA.eventually_lt_const ht.2,
    hconv.1.snd_nhds.snd_nhds.eventually_lt_const hr1]
    with n hn hF hW hlim' hm ha ha' hr' _z _m _p b hBR href y hy' hy hyD
  let v := orient d (Q n w)
  let m := shift z v
  let x := multiCoord k z v
  have hv : v ∈ domain := orient_domain d hF.1.1
  have hm' : 0 < 1 + m := by unfold m v z; linarith only [(abs_lt.mp hm).1]
  have hmove : multiChart k z m x = v :=
    multiChart_inverse k hz.1 ht0 hv.1 ha hm'
      (fun he ↦ (multiHolds_iff.mp (show v ∈ multiHolds f z from hF.1.2)).1 (hloc he))
  have htrue (i : ℕ) (_ : i < n) : 0 < density ((observed s hq).obs i w) q := by
    change 0 < density (physical q (s.obs i w)) q
    rw [density_on hq (hw i)]
    exact weight_pos hq (hw i)
  have h := isMaxOn_iff.mp hF.2 q ⟨hq, multiRegion_self d f q⟩
  rw [total_real _ _ _ _ htrue] at h
  have hpos := total_positive (observed s hq) n w hF.1.1
    (ne_bot_of_gt (lt_of_lt_of_le (EReal.bot_lt_coe _) h))
  have hdens (i : ℕ) (hi : i < n) :
      0 < density (physical z (S.obs i w)) (multiChart k z m x) := by
    unfold multiChart
    rw [slow_density s d hq hw _ hF.1.1 hmove i]
    exact hpos i hi
  have hclear (i : ℕ) (hi : i < n) : 0 < gap z.2.1 z.2.2 (S.obs i w) + m := by
    have hd := hdens i hi
    rw [hmove] at hd
    have hv' := fitted_spec ha' hr' hd
    have hg := (rpow_pos_of_pos hv'.1.1 v.2.1).trans_le
      (power_le_gap ha hv.2.2 ⟨hv'.1.1.le,hv'.1.2⟩)
    unfold m
    rw [fit_gap hz ht0 ha hv'.2]
    exact div_pos (mul_pos (div_pos hv.1 ha) hg) (div_pos hz.1 ht0)
  obtain ⟨u,hu,hsum⟩ := href
  have hx : k = true → z.2.1 * x 0 = x 1 := by
    intro hk
    simp [x, multiCoord, hk, mul_div_cancel₀ _ ht0.ne']
  have hn' : (1 : ℝ) ≤ n := by exact_mod_cast hn
  have hs : √(n : ℝ) ≤ (n : ℝ) ^ z.2.1 := by
    rw [sqrt_eq_rpow]
    exact rpow_le_rpow_of_exponent_le hn' ht.1
  change |(n : ℝ) ^ z.2.1 * b| ≤ R at hBR
  rw [abs_mul, abs_of_nonneg (by positivity : 0 ≤ (n : ℝ) ^ z.2.1)] at hBR
  have hb' : |b| ≤ R / √(n : ℝ) :=
    (le_div_iff₀' (by positivity)).mpr ((mul_le_mul_of_nonneg_right hs (abs_nonneg b)).trans hBR)
  have hb : 0 < 1 + b := by linarith only [(abs_le.mp hb').1,hlim']
  have hya : 0 < z.2.1 + y 1 := by
    have h₁ : |y 1| ≤ R / √(n : ℝ) := (PiLp.norm_apply_le y 1).trans hy'
    unfold z
    linarith only [ht.1, (abs_le.mp h₁).1,hlim']
  refine ⟨hx,hy,hmove.symm ▸ hv,hyD.1,hdens,hclear,⟨u,hu,hsum⟩,?_⟩
  let t := multiStep k z.2.1 b (y 0) (y 1) (y 2)
  have hnorm : ‖t‖ ≤ 80 * R / √(n : ℝ) := by
    rw [mul_div_assoc]
    exact multiStep_norm_closed k ht hlim' hb' hy' hy
  let Z := orient d (move z t)
  have hZ : Z ∈ domain := orient_domain d hyD.1
  have hmove' : move z t = orient d Z := by cases d <;> simp [orient,Z]
  have hyH : Z ∈ multiRegion d f q := by
    rw [multiRegion, mem_preimage, ← hmove']
    exact hyD.2
  have hypos (i : ℕ) (hi : i < n) : 0 < density ((observed s hq).obs i w) Z := by
    obtain ⟨hui,hei⟩ := hu i hi
    have hg := (rpow_pos_of_pos hui.1 z.2.1).trans_le (power_le_gap ht0 hz.2.2
      ⟨hui.1.le, hui.2⟩)
    have hgc : 0 < gap z.2.1 z.2.2 (S.obs i w) + b := by
      rw [hei] at hg
      change 0 < pivotGap k (gap z.2.1 z.2.2 (S.obs i w)) b at hg
      cases hk : k
      · simpa [pivotGap, hk] using hg
      rw [pivotGap, ite_eq_left hk] at hg
      simpa using (lt_div_iff₀ hb).mp hg
    have hleft : (move z t).1.1 - physical z (S.obs i w) <
        (move z t).1.2 / (move z t).2.1 := by
      rw [sub_lt_comm]
      exact (multiChart_support k hz.1 ht0 hb hya _).mpr hgc
    obtain ⟨v',hv',hev⟩ := hW _ hnorm hyD.1 i hi (.inr hleft)
    rw [← slow_density s d hq hw Z hZ hmove' i, ← hev]
    change 0 < density (physical (multiChart k z b y) v') (multiChart k z b y)
    rw [density_on hyD.1 hv']
    exact weight_pos hyD.1 hv'
  have hcmp := isMaxOn_iff.mp hF.2 Z ⟨hZ, hyH⟩
  rw [slow_total s d hq hw Z hZ hmove' hypos,slow_total s d hq hw _ hF.1.1 hmove hpos,
    EReal.coe_le_coe_iff] at hcmp
  exact hcmp

theorem multi_trial_data_closed (s : IIDSample P unitLaw) (d : Bool) (f : Free) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hf : f.loc = false → f.scale = true ∧ f.fast = true)
    (hfit : MultiFit s hq d f Q) (hfB : PivotBase s hq (!f.loc) B) (R : ℝ) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, |scaledShift d q B n w| ≤ R →
      let z := orient d q
      ∀ Y ∈ cone z.2.1 z.2.2 f, ‖Y‖ ≤ R →
      MultiData (!f.loc) z (fun i ↦ (fromSide s d).obs i w) n
        (shift z (orient d (Q n w))) (shift z (orient d (B n w)))
        (multiCoord (!f.loc) z (orient d (Q n w))) ((√(n : ℝ))⁻¹ • Y) := by
  have hz := orient_domain d hq
  filter_upwards [trial_at (!f.loc) s d f hq ht hr (by simp) hfit R,
    pivot_stationary_closed s d (!f.loc) hq ht hr hfB] with w hw hB
  have hlim : Tendsto (fun n : ℕ ↦ R / √(n : ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  filter_upwards [hw,hB,multiChart_trial_closed hz ht hr hf R, eventually_gt_atTop 0,
    hlim.eventually_lt_const (by norm_num : (0:ℝ) < 1)] with n hn href htrial hn0 hsmall hBR z Y hY hT
  let b := shift z (orient d (B n w))
  obtain ⟨u,hu,hsum⟩ := href
  have hb : 0 < 1 + b := by
    have hs : √(n:ℝ) ≤ (n:ℝ)^z.2.1 := by
      rw [sqrt_eq_rpow]
      exact rpow_le_rpow_of_exponent_le (by exact_mod_cast hn0) ht.1
    change |(n:ℝ)^z.2.1 * b| ≤ R at hBR
    rw [abs_mul, abs_of_nonneg (by positivity : 0 ≤ (n:ℝ)^z.2.1)] at hBR
    have h := (le_div_iff₀' (by positivity : 0 < √(n:ℝ))).mpr
      ((mul_le_mul_of_nonneg_right hs (abs_nonneg b)).trans hBR)
    linarith [(abs_le.mp h).1]
  refine hn b hBR ⟨u,hu,by rw [hsum,mul_zero]⟩ _ ?_ ?_ (htrial b hb Y hY hT)
  · rw [norm_smul, Real.norm_eq_abs, abs_of_nonneg (by positivity :
      0 ≤ (√(n : ℝ))⁻¹), ← div_eq_inv_mul]
    exact div_le_div_of_nonneg_right hT (by positivity)
  intro hk
  simp [← hY.1 (by simpa using hk)]
  ring

theorem multi_trial_data (s : IIDSample P unitLaw) (d : Bool) (f : Free) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hf : f.loc = false → f.scale = true ∧ f.fast = true)
    (hfit : MultiFit s hq d f Q) (hfB : PivotBase s hq (!f.loc) B) (R : ℝ) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, |scaledShift d q B n w| ≤ R →
      let z := orient d q
      ∀ Y ∈ cone z.2.1 z.2.2 f, ‖Y‖ ≤ R →
      MultiData (!f.loc) z (fun i ↦ (fromSide s d).obs i w) n
        (shift z (orient d (Q n w))) (shift z (orient d (B n w)))
        (multiCoord (!f.loc) z (orient d (Q n w))) ((√(n : ℝ))⁻¹ • Y) :=
  multi_trial_data_closed s d f hq ⟨ht.1.le, ht.2⟩ hr hf hfit hfB R

end Asymptotics.FKMLMixed
