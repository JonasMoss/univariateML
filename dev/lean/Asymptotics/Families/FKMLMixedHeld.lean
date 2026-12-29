module

public import Asymptotics.Families.FKMLMixedJoint
import all Asymptotics.Families.FKMLMixedRecovery
import all Asymptotics.Families.FKMLRegularCone
import all Asymptotics.Edge.Poisson
import all Asymptotics.Families.FKMLMixedStationary
import all Asymptotics.Families.FKMLMixedGlobal
import all Asymptotics.Families.FKMLRegularGlobal
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Mixed FKML fits with location held

## Deviations
Issue #114. Exact coordinates on a fitted endpoint slice. The joint
limit requires a central likelihood comparison and, for a moving
endpoint, a small residual in the compensated pole score.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLGlobal Asymptotics.FKMLFractional Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLMixed

attribute [local instance] poissonLaw_probability

variable {q z : Chart} {σ a b : Option ℝ} {m : ℝ}

def fixed (d : Bool) (σ a b : Option ℝ) : Free :=
  { free d σ a b with loc := false }

private theorem fixed_holds (d : Bool) :
    orient d q ∈ holds (some (if d then -m else m)) σ (side d a b) (side d b a) ↔
    q ∈ holds (some m) σ a b := by
  cases d <;> simp [holds, allowed, orient, side, and_comm]

/-- The two fast-side central entries are redundant. They vanish unless
scale and fast shape are both free. The slow shape is always recorded. -/
def slice (f : Free) (x y : Chart) (n : ℕ) : V :=
  let u := if f.scale && f.fast then √(n : ℝ) * (y.2.1 - x.2.1) else 0
  WithLp.toLp 2 ![u / x.2.1, u, √(n : ℝ) * (y.2.2 - x.2.2)]

theorem slice_mem (d : Bool) (hk : q ∈ holds (some m) σ a b)
    (hz : z ∈ domain ∩ holds (some m) σ a b) (ht : 0 < (orient d q).2.1) (n : ℕ) :
    slice (fixed d σ a b) (orient d q) (orient d z) n ∈
      cone (orient d q).2.1 (orient d q).2.2 (fixed d σ a b) := by
  refine ⟨fun _ ↦ ?_, fun h ↦ ?_, fun h ↦ ?_, fun h ↦ ?_, fun h ↦ ?_⟩
  · exact mul_div_cancel₀ _ ht.ne'
  · simp [slice, h]
  · simp [slice, h]
  · have he := same ((fixed_holds d).mpr hk).2.2 ((fixed_holds d).mpr hz.2).2.2 h
    simp [slice, he]
  simpa [slice, h] using mul_nonneg (sqrt_nonneg (n : ℝ))
    (sub_nonneg.mpr (orient_domain d hz.1).2.2.1)

/-- At positive sample size the endpoint and the slice coordinates
determine the whole fitted chart, even when the cone is a singleton. -/
theorem slice_injective (d : Bool) (q : Chart) {n : ℕ} (hn : 0 < n)
    {y : Chart} (hy : y ∈ domain ∩ holds (some m) σ a b)
    (hz : z ∈ domain ∩ holds (some m) σ a b)
    (ht : 0 < (orient d y).2.1) (hu : 0 < (orient d z).2.1)
    (hl : lower (orient d y) = lower (orient d z))
    (he : slice (fixed d σ a b) (orient d q) (orient d y) n =
      slice (fixed d σ a b) (orient d q) (orient d z) n) : y = z := by
  have hx := (fixed_holds d).mpr hy.2
  have hw := (fixed_holds d).mpr hz.2
  have hm := same hw.1.1 hx.1.1 rfl
  have hp : 0 < √(n : ℝ) := by positivity
  have hr : (orient d y).2.2 = (orient d z).2.2 := by
    simpa [slice, hp.ne'] using congrArg (fun v : V ↦ v 2) he
  unfold lower at hl
  rw [hm, sub_right_inj] at hl
  have hf : (orient d y).2.1 = (orient d z).2.1 := by
    by_cases hs : σ.isNone = true
    · by_cases ha : (side d a b).isNone = true
      · simpa [slice, fixed, free, hs, ha, hp.ne'] using congrArg (fun v : V ↦ v 1) he
      exact same hw.2.1 hx.2.1 (by simpa only [Bool.not_eq_true] using ha)
    have hs' := same hw.1.2 hx.1.2 (by simpa only [Bool.not_eq_true] using hs)
    rw [hs', div_eq_div_iff ht.ne' hu.ne'] at hl
    exact (mul_left_cancel₀ (orient_domain d hz.1).1.ne' hl).symm
  rw [hf, div_left_inj₀ hu.ne'] at hl
  have ho : orient d y = orient d z := Prod.ext (Prod.ext hm hl) (Prod.ext hf hr)
  have inv (w : Chart) : orient d (orient d w) = w := by cases d <;> simp [orient]
  simpa only [inv] using congrArg (orient d) ho

private theorem slice_trial {x y : Chart} {f : Free} (hf : f.loc = false)
    (hx : 0 < x.2.1) (hy : y ∈ domain) (ht : 0 < y.2.1)
    {n : ℕ} (hn : 0 < n) {v : V} (hv : v ∈ cone x.2.1 x.2.2 f)
    (ha : x.2.1 + (√(n : ℝ))⁻¹ * v 1 ∈ Ioc (0 : ℝ) 1)
    (hb : x.2.2 + (√(n : ℝ))⁻¹ * v 2 ∈ Icc (-1 : ℝ) 1) :
    ∃ w ∈ domain, w.1.1 = y.1.1 ∧ (f.scale = false → w.1.2 = y.1.2) ∧
      (f.fast = false → w.2.1 = y.2.1) ∧ (f.slow = false → w.2.2 = x.2.2) ∧
      lower w = lower y ∧ slice f x w n = v := by
  let t := x.2.1 + (√(n : ℝ))⁻¹ * v 1
  let r := x.2.2 + (√(n : ℝ))⁻¹ * v 2
  have hp : 0 < √(n : ℝ) := by positivity
  have he : v 1 / x.2.1 = v 0 := by rw [← hv.1 hf, mul_div_cancel_left₀ _ hx.ne']
  have hs : f.slow = false → r = x.2.2 := fun h ↦ by simp [r, hv.2.2.2.1 h]
  by_cases h : (f.scale && f.fast) = true
  · have ht' : 0 < t := ha.1
    refine ⟨((y.1.1, y.1.2 / y.2.1 * t), t, r),
      ⟨mul_pos (div_pos hy.1 ht) ht', ⟨by linarith, ha.2⟩, hb⟩, rfl,
      by simp [(Bool.and_eq_true_iff.mp h).1], by simp [(Bool.and_eq_true_iff.mp h).2],
      hs, ?_, ?_⟩
    · simp [lower, ht'.ne']
    ext i
    fin_cases i <;> simp [slice, h, t, r, hp.ne', he]
  have hz : v 1 = 0 := by
    by_cases h₁ : f.fast = true
    · have h₂ : f.scale = false := by simpa [h₁] using h
      rw [← hv.1 hf, hv.2.1 h₂, mul_zero]
    exact hv.2.2.1 (by simpa using h₁)
  rw [hz, zero_div] at he
  refine ⟨(y.1, y.2.1, r), ⟨hy.1, hy.2.1, hb⟩, rfl, fun _ ↦ rfl, fun _ ↦ rfl,
    hs, rfl, ?_⟩
  ext i
  fin_cases i <;> simp [slice, h, r, hp.ne', hz, ← he]

/-- Uniform recovery on the fitted endpoint slice, including the slow
shape boundary. No rate or consistency is needed for the fitted chart. -/
theorem slice_recover (d : Bool) (hk : q ∈ holds (some m) σ a b)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (R : ℝ) :
    ∀ᶠ n : ℕ in atTop, ∀ z ∈ domain ∩ holds (some m) σ a b, 0 < (orient d z).2.1 →
    ∀ v ∈ cone (orient d q).2.1 (orient d q).2.2 (fixed d σ a b), ‖v‖ ≤ R →
      ∃ y ∈ domain ∩ holds (some m) σ a b, lower (orient d y) = lower (orient d z) ∧
        slice (fixed d σ a b) (orient d q) (orient d y) n = v := by
  let x := orient d q
  have hR : Tendsto (fun n : ℕ ↦ R / √(n : ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  have hx : 0 < x.2.1 := by unfold x; linarith [ht.1]
  filter_upwards [FKMLRegular.shape_recovery hr R,
    hR.eventually_lt_const (show 0 < 1 - x.2.1 by unfold x; linarith [ht.2]),
    hR.eventually_lt_const hx, eventually_gt_atTop (0 : ℕ)] with n hb hu hl hn z hz hp v hv hvR
  have h (i : Fin 3) : |v i| ≤ R := (PiLp.norm_apply_le v i).trans hvR
  have ha : |(√(n : ℝ))⁻¹ * v 1| ≤ R / √(n : ℝ) := by
    rw [abs_mul, abs_of_nonneg (by positivity : 0 ≤ (√(n : ℝ))⁻¹), ← div_eq_inv_mul]
    exact div_le_div_of_nonneg_right (h 1) (by positivity)
  rw [abs_le] at ha
  obtain ⟨w, hw, hm, hs, ht', hr', he, hv'⟩ :=
    slice_trial rfl hx (orient_domain d hz.1) hp hn hv
      (by constructor <;> linarith) (hb _ (h 2) hv.2.2.2.2)
  have hi : orient d (orient d w) = w := by cases d <;> simp [orient]
  refine ⟨orient d w, ⟨orient_domain d hw, (fixed_holds d).mp ?_⟩, by rwa [hi], by rwa [hi]⟩
  rw [hi]
  have hz' := (fixed_holds d).mpr hz.2
  exact ⟨⟨hm.symm ▸ hz'.1.1, stay hz'.1.2 hs⟩, stay hz'.2.1 ht',
    stay ((fixed_holds d).mpr hk).2.2 hr'⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {Q : ℕ → Ω → Chart}

def HeldFit (s : IIDSample P unitLaw) (hq : q ∈ domain) (m : ℝ) (σ a b : Option ℝ)
    (Q : ℕ → Ω → Chart) :=
  ∀ᵐ w ∂P, ∀ᶠ n in atTop, Q n w ∈ domain ∩ holds (some m) σ a b ∧
    IsMaxOn (extendedTotal (FKMLRegular.observed s hq) logE n w)
      (domain ∩ holds (some m) σ a b) (Q n w)

def heldBlock (d : Bool) (q : Chart) (σ a b : Option ℝ) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  slice (fixed d σ a b) (orient d q) (orient d (Q n w)) n

theorem held_measurable (d : Bool) (q : Chart) (σ a b : Option ℝ)
    (hm : ∀ n, AEMeasurable (Q n) P) (n : ℕ) : AEMeasurable (heldBlock d q σ a b Q n) P := by
  unfold heldBlock slice
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).measurable.comp_aemeasurable
  apply AEMeasurable.of_eval
  intro i
  cases d <;> fin_cases i <;> simp only [orient, Bool.false_eq_true, ↓reduceIte,
    Matrix.cons_val_zero, Matrix.cons_val_one, Matrix.cons_val, Fin.reduceFinMk] <;>
    fun_prop

/-- One-sided relative error bound for the likelihood contrast between
the fit and bounded trials at exactly its fractional endpoint. -/
def SliceAt (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (m : ℝ) (σ a b : Option ℝ) (Q : ℕ → Ω → Chart) (R ε : ℝ) (i : ℕ × Ω) : Prop :=
    let x := orient d q
    let L := extendedTotal (FKMLRegular.observed s hq) logE i.1 i.2
    let B := criterion (Matrix.toEuclideanCLM (𝕜 := ℝ) (info x.2.1 x.2.2)) (central s d q i.1 i.2)
    let u := heldBlock d q σ a b Q i.1 i.2
    ∀ z ∈ domain ∩ holds (some m) σ a b,
      lower (orient d z) = lower (orient d (Q i.1 i.2)) →
      let v := slice (fixed d σ a b) x (orient d z) i.1
      ‖v‖ ≤ R → ∃ l m : ℝ, L (Q i.1 i.2) = ↑l ∧ L z = ↑m ∧
        l - m ≤ B v - B u + ε * (1 + ‖u‖ ^ 2)

def SliceBound (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (m : ℝ) (σ a b : Option ℝ) (Q : ℕ → Ω → Chart) : Prop :=
  ∀ R > (0 : ℝ), ∀ ε > (0 : ℝ), ∀ᶠ i in highProbability P,
    SliceAt s d hq m σ a b Q R ε i

/-- A pathwise bound may be restricted to events of high probability.
This avoids a measurability requirement on the supremum over trials. -/
def SliceControl (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (m : ℝ) (σ a b : Option ℝ) (Q : ℕ → Ω → Chart) : Prop :=
  ∀ R > (0 : ℝ), ∀ ε > (0 : ℝ), ∃ D : ℕ × Ω → Prop,
    (∀ᶠ i in highProbability P, D i) ∧
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, D (n, w) → SliceAt s d hq m σ a b Q R ε (n, w)

theorem SliceBound.control {s : IIDSample P unitLaw} {d : Bool} {hq : q ∈ domain}
    (h : SliceBound s d hq m σ a b Q) : SliceControl s d hq m σ a b Q :=
  fun R hR ε he ↦ ⟨_, h R hR ε he, Eventually.of_forall fun _ ↦
    Eventually.of_forall fun _ h' ↦ h'⟩

variable [IsProbabilityMeasure P]

/-- Central directions available after fixing both location and endpoint. -/
def Free.tangent (f : Free) := (f.scale && f.fast) || f.slow

theorem tangent_zero {f : Free} {t r : ℝ} {v : V} (ht : 0 < t)
    (hl : f.loc = false) (h : f.tangent ≠ true) (hv : v ∈ cone t r f) : v = 0 := by
  have hs : f.slow = false := by
    by_contra! hs
    simp [Free.tangent, hs] at h
  have ha : v 1 = 0 := by
    by_cases hf : f.fast = true
    · have hσ : f.scale = false := by simpa [Free.tangent, hf, hs] using h
      rw [← hv.1 hl, hv.2.1 hσ, mul_zero]
    exact hv.2.2.1 (by simpa using hf)
  have hσ := (mul_eq_zero.mp ((hv.1 hl).trans ha)).resolve_left ht.ne'
  ext i
  fin_cases i <;> simp [ha, hσ, hv.2.2.2.1 hs]

theorem slice_comparison_control (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (hk : q ∈ holds (some m) σ a b)
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : HeldFit s hq m σ a b Q)
    (hc : (fixed d σ a b).tangent = true → SliceControl s d hq m σ a b Q) :
    TendstoInMeasure P (fun n w ↦ heldBlock d q σ a b Q n w -
      optimizer ht hr (fixed d σ a b) (central s d q n w)) atTop (fun _ ↦ 0) := by
  let H := matrixInformation (moments ht hr).posDef
  let f := fixed d σ a b
  let v := fun n w ↦ optimizer ht hr f (central s d q n w)
  have hp : Continuous (optimizer ht hr f) :=
    (argmax_lipschitz (cone_closed _ _ f) (cone_convex _ _ f) (cone_zero _ _ f) H).continuous
  have hv := ((moments ht hr).clt (fromSide s d)).continuous_comp hp
  have hT : BoundedInProbability P v := boundedInProbability_of_limit hv
  apply tendsto_of_relative_growth H.positive hT
  intro R hR ε he
  by_cases htan : f.tangent = true
  case neg =>
    refine highProbability_of_ae_imp (Eventually.of_forall (fun _ ↦ True.intro)) ?_ ?_
    · intro n
      have h₁ := held_measurable d q σ a b hm n
      have h₂ : AEMeasurable (v n) P := hv.forall_aemeasurable n
      simp only [imp_iff_not_or, ofPred_or]
      exact (nullMeasurableSet_le h₂.norm aemeasurable_const).compl.union
        (nullMeasurableSet_le (by fun_prop) (by fun_prop))
    have ht0 : 0 < (orient d q).2.1 := by linarith [ht.1]
    filter_upwards [hf] with w hw
    filter_upwards [hw] with n hn _ _
    have hu : heldBlock d q σ a b Q n w = 0 :=
      tangent_zero ht0 rfl htan (slice_mem d hk hn.1 ht0 n)
    have hv' : v n w = 0 :=
      tangent_zero ht0 rfl htan (optimizer_spec ht hr f (central s d q n w)).1
    simp [hu, hv', he.le]
  obtain ⟨D, hD, hpath⟩ := hc htan R hR ε he
  refine highProbability_of_ae_imp hD ?_ ?_
  · intro n
    have h₁ := held_measurable d q σ a b hm n
    have h₂ : AEMeasurable (v n) P := hv.forall_aemeasurable n
    simp only [imp_iff_not_or, ofPred_or]
    exact (nullMeasurableSet_le h₂.norm aemeasurable_const).compl.union
      (nullMeasurableSet_le (by fun_prop) (by fun_prop))
  have ht0 : 0 < (orient d q).2.1 := by linarith [ht.1]
  filter_upwards [hf, Strong.held_mle hq (FKMLRegular.observed s hq), hpath] with w hw hw' hwc
  have hq' := (hw' (some m) σ a b hk).2 (fun n ↦ Q n w) hw
  have hp : ∀ᶠ n in atTop, 0 < (orient d (Q n w)).2.1 := by
    cases d
    · exact hq'.snd_nhds.fst_nhds.eventually_const_lt ht0
    exact hq'.snd_nhds.snd_nhds.eventually_const_lt ht0
  filter_upwards [hw, hp, slice_recover d hk ht hr R, hwc] with n hn hnpos hrec hc' hD' hR'
  have hcomp := hc' hD'
  have hu := slice_mem d hk hn.1 ht0 n
  obtain ⟨hmem, hmin⟩ := optimizer_spec ht hr f (central s d q n w)
  obtain ⟨z, hz, hl, hz'⟩ := hrec (Q n w) hn.1 hnpos _ hmem hR'
  obtain ⟨l, m, h₁, h₂, hle⟩ := hcomp z hz hl (by rw [hz']; exact hR')
  have hmax := isMaxOn_iff.mp hn.2 z hz
  rw [h₁, h₂, EReal.coe_le_coe_iff] at hmax
  rw [hz'] at hle
  apply (growth (cone_convex _ _ f) H hmem hu hmin).trans
  unfold heldBlock at hle ⊢
  linarith only [hmax, hle]

theorem slice_comparison (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (hk : q ∈ holds (some m) σ a b)
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : HeldFit s hq m σ a b Q)
    (hc : (fixed d σ a b).tangent = true → SliceBound s d hq m σ a b Q) :
    TendstoInMeasure P (fun n w ↦ heldBlock d q σ a b Q n w -
      optimizer ht hr (fixed d σ a b) (central s d q n w)) atTop (fun _ ↦ 0) :=
  slice_comparison_control s d hq ht hr hk hm hf (fun ht ↦ (hc ht).control)

/-- Report zero displacement when the only free parameter is the slow
shape. Otherwise use the observed endpoint displacement. -/
def moving (f : Free) (v : ℝ) : ℝ := if f.active then v else 0

open Asymptotics.FKMLRegular in
theorem held_accurate_wide (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) 1) (hk : q ∈ holds (some m) σ a b)
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : HeldFit s hq m σ a b Q)
    (ha : Tendsto (fun i ↦ residualAt (gaps s d q) i.1 i.2 (scaledShift d q Q i.1 i.2))
      (highProbability P) (𝓝 0)) (ε : ℝ) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, Accurate (gaps s d q) i.1 i.2 (scaledShift d q Q i.1 i.2) ε := by
  have he := ha.abs
  rw [abs_zero] at he
  refine highProbability_of_ae_imp (he.eventually (gt_mem_nhds hε))
    (fun n ↦ accurate_null _ (shift_measurable d q hm n) _ _) ?_
  have ht0 : 0 < (orient d q).2.1 := by linarith [ht.1]
  have h₁ : q.2.1 < 1 ∧ q.2.2 < 1 := by
    have hr' : (orient d q).2.2 < 1 := by linarith [hr.2]
    cases d
    · exact ⟨ht.2, hr'⟩
    exact ⟨hr', ht.2⟩
  filter_upwards [Strong.held_mle hq (observed s hq), hf, sample_interior s] with w hc hw hu
  have hl := (hc (some m) σ a b hk).2 (fun n ↦ Q n w) hw
  have ho : Continuous (fun z ↦ (orient d z).2.1) := by
    cases d <;> simp only [orient, Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  filter_upwards [hw, hl.snd_nhds.fst_nhds.eventually_lt_const h₁.1,
    hl.snd_nhds.snd_nhds.eventually_lt_const h₁.2,
    ((ho.tendsto q).comp hl).eventually_const_lt ht0, eventually_gt_atTop 0]
    with n hn hₐ hᵦ hy hn' herr
  refine ⟨?_, herr⟩
  have htrue (i : ℕ) (_ : i < n) : 0 < density ((observed s hq).obs i w) q := by
    change 0 < density (physical q (s.obs i w)) q
    rw [density_on hq (hu i)]
    exact weight_pos hq (hu i)
  have h := isMaxOn_iff.mp hn.2 q ⟨hq, hk⟩
  rw [total_real _ _ _ _ htrue] at h
  have hp := total_positive (observed s hq) n w hn.1.1
    (ne_bot_of_gt (lt_of_lt_of_le (EReal.bot_lt_coe _) h))
  intro i hi
  let u := fittedProb (Q n w) (physical q (s.obs i w))
  have hfit := fitted_spec hₐ hᵦ (hp i hi)
  have hph : physical (orient d (Q n w)) (mark d u) =
      physical (orient d q) (mark d (s.obs i w)) := by
    rw [orient_physical, orient_physical]
    exact congrArg (fun v ↦ if d then -v else v) hfit.2
  have hx := orient_domain d hq
  have hz := orient_domain d hn.1.1
  have hi' := mark_mem d hfit.1
  have hg := (rpow_pos_of_pos hi'.1 (orient d (Q n w)).2.1).trans_le
    (power_le_gap hy hz.2.2 ⟨hi'.1.le, hi'.2⟩)
  simp only [rate, gaps_obs s d hu, scaledShift]
  rw [← mul_add, fit_gap hx ht0 hy hph]
  exact mul_pos (rpow_pos_of_pos (Nat.cast_pos.mpr hn') _)
    (div_pos (mul_pos (div_pos hz.1 hy) hg) (div_pos hx.1 ht0))

theorem held_accurate (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (hk : q ∈ holds (some m) σ a b)
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : HeldFit s hq m σ a b Q)
    (ha : Tendsto (fun i ↦ residualAt (gaps s d q) i.1 i.2 (scaledShift d q Q i.1 i.2))
      (highProbability P) (𝓝 0)) (ε : ℝ) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, Accurate (gaps s d q) i.1 i.2 (scaledShift d q Q i.1 i.2) ε :=
  held_accurate_wide s d hq ht ⟨hr.1, by linarith [hr.2]⟩ hk hm hf ha ε hε

theorem held_joint_control (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (hk : q ∈ holds (some m) σ a b)
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : HeldFit s hq m σ a b Q)
    (ha : (fixed d σ a b).active = true →
      Tendsto (fun i ↦ residualAt (gaps s d q) i.1 i.2 (scaledShift d q Q i.1 i.2))
        (highProbability P) (𝓝 0))
    (hc : (fixed d σ a b).tangent = true → SliceControl s d hq m σ a b Q) :
    TendstoInDistribution (fun n w ↦ (moving (fixed d σ a b) (scaledShift d q Q n w),
      heldBlock d q σ a b Q n w)) atTop
      (fun z : PoissonSpace × V ↦ (moving (fixed d σ a b) (poissonRoot (1 / (orient d q).2.1) z.1),
        optimizer ht hr (fixed d σ a b) z.2)) (fun _ ↦ P)
      ((poissonLaw (1 / (orient d q).2.1)).prod
        (multivariateGaussian 0 (info (orient d q).2.1 (orient d q).2.2))) := by
  let f := fixed d σ a b
  let Y := if f.active then scaledShift d q Q else oracle ht hr (gaps s d q)
  have hy : ∀ n, AEMeasurable (Y n) P := by
    unfold Y
    split
    · exact shift_measurable d q hm
    exact ae_poleFit _ _ _
  have hy' : ∀ ε > (0 : ℝ), ∀ᶠ i in highProbability P,
      Accurate (gaps s d q) i.1 i.2 (Y i.1 i.2) ε := by
    unfold Y
    split
    · exact held_accurate s d hq ht hr hk hm hf (ha ‹_›)
    exact oracle_accurate ht hr _
  have h : PeakLaw (gaps s d q) Y (central s d q) := by
    have hr' : (orient d q).2.2 ∈ Icc (-1 : ℝ) 1 := ⟨hr.1, by linarith [hr.2]⟩
    refine transfer ht hr' _ _ ?_ hy hy'
    intro k v
    have hs := moments ht hr
    exact record_score (fromSide s d) (gaps s d q)
      (measurable_gap (orient d q).2.1 (orient d q).2.2)
      (by cases d <;> intros <;> rfl) ht hr' hs.measurable_score hs.memLp (hs.clt _) v
  unfold PeakLaw at h
  have hp : Continuous (optimizer ht hr f) :=
    (argmax_lipschitz (cone_closed _ _ _) (cone_convex _ _ _) (cone_zero _ _ _)
      (matrixInformation (moments ht hr).posDef)).continuous
  have hd : Continuous (moving f) := by unfold moving; split <;> fun_prop
  have hj := h.continuous_comp ((hd.comp continuous_fst.fst).prodMk (hp.comp continuous_snd))
  refine limit_of_sub_tendstoInMeasure hj (fun n ↦
    (hd.measurable.comp_aemeasurable (shift_measurable d q hm n)).prodMk
      (held_measurable d q σ a b hm n)) ?_
  have he := slice_comparison_control s d hq ht hr hk hm hf hc
  have h0 : TendstoInMeasure P (fun (_ : ℕ) (_ : Ω) ↦ (0 : ℝ)) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp [hε.not_ge]
  have hY (n w) : moving f (Y n w) = moving f (scaledShift d q Q n w) := by
    unfold moving Y
    split <;> rfl
  simpa only [Function.comp_def, Prod.mk_sub_mk, hY, sub_self, f] using pair_small h0 he

theorem held_joint (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (hk : q ∈ holds (some m) σ a b)
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : HeldFit s hq m σ a b Q)
    (ha : (fixed d σ a b).active = true →
      Tendsto (fun i ↦ residualAt (gaps s d q) i.1 i.2 (scaledShift d q Q i.1 i.2))
        (highProbability P) (𝓝 0))
    (hc : (fixed d σ a b).tangent = true → SliceBound s d hq m σ a b Q) :
    TendstoInDistribution (fun n w ↦ (moving (fixed d σ a b) (scaledShift d q Q n w),
      heldBlock d q σ a b Q n w)) atTop
      (fun z : PoissonSpace × V ↦ (moving (fixed d σ a b) (poissonRoot (1 / (orient d q).2.1) z.1),
        optimizer ht hr (fixed d σ a b) z.2)) (fun _ ↦ P)
      ((poissonLaw (1 / (orient d q).2.1)).prod
        (multivariateGaussian 0 (info (orient d q).2.1 (orient d q).2.2))) :=
  held_joint_control s d hq ht hr hk hm hf ha (fun ht ↦ (hc ht).control)

end Asymptotics.FKMLMixed
