module

public import Asymptotics.Families.FKMLMixedResidual
public import Asymptotics.Families.FKMLRegularGlobal
import all Asymptotics.Families.FKMLRegularGlobal
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact mixed endpoint score equation for global fits

## Deviations
Issue #114. Location is free. Scale and either shape may be held at truth.
The fitted remainder is evaluated at the fitted quantile probabilities.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q z : Chart} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {σ a b : Option ℝ} {n : ℕ}

/-- The argument is true when the fractional endpoint is on the right. -/
def orient (right : Bool) (q : Chart) : Chart :=
  if right then ((-q.1.1, q.1.2), q.2.2, q.2.1) else q

def mark (right : Bool) (u : ℝ) := if right then 1 - u else u

theorem orient_domain (right : Bool) (hq : q ∈ domain) : orient right q ∈ domain := by
  cases right
  · exact hq
  exact ⟨hq.1, hq.2.2, hq.2.1⟩

theorem mark_mem (right : Bool) {u : ℝ} (hu : u ∈ Ioo (0 : ℝ) 1) :
    mark right u ∈ Ioo (0 : ℝ) 1 := by
  cases right
  · exact hu
  exact ⟨sub_pos.mpr hu.2, sub_lt_self _ hu.1⟩

theorem orient_physical (right : Bool) (q : Chart) (u : ℝ) :
    physical (orient right q) (mark right u) =
      if right then -physical q u else physical q u := by
  cases right <;> simp [orient, mark, physical]
  ring

open Classical in
def fittedProb (z : Chart) (x : ℝ) : ℝ :=
  if h : ∃ u ∈ Ioo (0 : ℝ) 1, physical z u = x then h.choose else 1 / 2

private theorem fitted_spec {x : ℝ} (ha : z.2.1 < 1) (hb : z.2.2 < 1)
    (hx : 0 < density x z) :
    fittedProb z x ∈ Ioo (0 : ℝ) 1 ∧ physical z (fittedProb z x) = x := by
  unfold fittedProb
  split
  · rename_i h
    exact h.choose_spec
  rename_i h
  rw [density, dite_eq_right h] at hx
  simp [contact, ha.ne, hb.ne] at hx

private theorem stationary {ν : Measure ℝ} (s : IIDSample P ν) {w : Ω}
    (hz : z ∈ domain ∩ holds none σ a b)
    (hm : IsMaxOn (extendedTotal s logE n w) (domain ∩ holds none σ a b) z)
    {u : ℕ → ℝ} (hu : ∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧ physical z (u i) = s.obs i w) :
    ∑ i ∈ Finset.range n, locationScore z.2.1 z.2.2 (u i) = 0 := by
  let v : ScoreSpace := WithLp.toLp 2 ![1, 0, 0, 0]
  let U : Fin n → ℝ := fun i ↦ u i
  have hi (i : Fin n) : U i ∈ Ioo (0 : ℝ) 1 := (hu i i.isLt).1
  have hsum (y : Chart) : extendedTotal s logE n w y =
      ∑ i : Fin n, logE (physical z (U i)) y := by
    rw [extendedTotal, ← Fin.sum_univ_eq_sum_range]
    exact Finset.sum_congr rfl fun i _ ↦ by rw [show physical z (U i) = _ from (hu i i.isLt).2]
  have hf := sample_finite hz.1.1 hi
  have h0 := hf.self_of_nhds.2
  rw [move_zero] at h0
  have hmax : IsLocalMax (fun c : ℝ ↦ sampleLog z U (c • v)) 0 := by
    have ht : Tendsto (fun c : ℝ ↦ c • v) (𝓝 0) (𝓝 0) := by
      simpa using (show Continuous (fun c : ℝ ↦ c • v) by fun_prop).tendsto 0
    filter_upwards [ht.eventually hf] with c hc
    have hmove : move z (c • v) ∈ domain ∩ holds none σ a b := by
      simpa [move, v, domain, holds, allowed] using hz
    have h := isMaxOn_iff.mp hm _ hmove
    rw [hsum, hsum, hc.2, h0, EReal.coe_le_coe_iff] at h
    simpa only [zero_smul] using h
  have h := hmax.hasDerivAt_eq_zero (sample_deriv hz.1.1 hi v)
  rw [totalScore, sum_inner] at h
  rw [← Fin.sum_univ_eq_sum_range]
  simpa [vector_inner, fullScore, projection, v, U] using h

variable [IsProbabilityMeasure P]

def GlobalFit (s : IIDSample P unitLaw) (hq : q ∈ domain) (σ a b : Option ℝ)
    (Q : ℕ → Ω → Chart) :=
  ∀ᵐ w ∂P, ∀ᶠ n in atTop, Q n w ∈ domain ∩ holds none σ a b ∧
    IsMaxOn (extendedTotal (observed s hq) logE n w) (domain ∩ holds none σ a b) (Q n w)

theorem global_stationary (s : IIDSample P unitLaw) (hq : q ∈ domain)
    (ha : q.2.1 < 1) (hb : q.2.2 < 1) (hk : q ∈ holds none σ a b)
    {Q : ℕ → Ω → Chart} (hf : GlobalFit s hq σ a b Q) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      let z := Q n w
      let u := fun i ↦ fittedProb z (physical q (s.obs i w))
      (∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧ physical z (u i) = physical q (s.obs i w)) ∧
      ∑ i ∈ Finset.range n, locationScore z.2.1 z.2.2 (u i) = 0 := by
  filter_upwards [Strong.held_mle hq (observed s hq), hf, sample_interior s] with w hc hw hu
  have ht := (hc none σ a b hk).2 (fun n ↦ Q n w) hw
  filter_upwards [hw, ht.snd_nhds.fst_nhds.eventually_lt_const ha,
    ht.snd_nhds.snd_nhds.eventually_lt_const hb]
    with n hn h₁ h₂
  have htrue (i : ℕ) (_ : i < n) : 0 < density ((observed s hq).obs i w) q := by
    change 0 < density (physical q (s.obs i w)) q
    rw [density_on hq (hu i)]
    exact weight_pos hq (hu i)
  have h := isMaxOn_iff.mp hn.2 q ⟨hq, hk⟩
  rw [total_real _ _ _ _ htrue] at h
  have hp := total_positive (observed s hq) n w hn.1.1
    (ne_bot_of_gt (lt_of_lt_of_le (EReal.bot_lt_coe _) h))
  have hfit := fun i hi ↦ fitted_spec h₁ h₂ (hp i hi)
  exact ⟨hfit, stationary _ hn.1 hn.2 hfit⟩

def lower (q : Chart) := q.1.1 - q.1.2 / q.2.1

def unit (q : Chart) := q.1.2 / q.2.1

def shift (q z : Chart) := (lower q - lower z) / unit q

def coefficient (q z : Chart) :=
  unit q / unit z * (1 / q.2.1 - 1) / (1 / z.2.1 - 1)

/-- The uncentered regular part of the outward score, in the fitted gap units. -/
def regularPart (q : Chart) (p : ℝ) :=
  FKMLFractionalDensity.score q.2.1 q.2.2 p -
    (1 / q.2.1 - 1) * (gap q.2.1 q.2.2 p)⁻¹

def drift (q z : Chart) (p u : ℝ) :=
  coefficient q z * regularPart z u - regularPart q p

theorem gap_physical (ht : 0 < q.2.1) (p : ℝ) :
    physical q p = lower q + unit q * gap q.2.1 q.2.2 p := by
  rw [← true_gap ht]
  simp only [physical, trueParam, lower, unit, tail, ht.ne', ↓reduceIte]
  field_simp
  ring_nf

theorem fit_gap (hq : q ∈ domain)
    (ht : 0 < q.2.1) (ha : 0 < z.2.1) {p u : ℝ} (he : physical z u = physical q p) :
    gap q.2.1 q.2.2 p + shift q z = unit z * gap z.2.1 z.2.2 u / unit q := by
  have hd : 0 < unit q := div_pos hq.1 ht
  rw [gap_physical ha, gap_physical ht] at he
  unfold shift
  field_simp
  linarith

theorem decompose (hq : q ∈ domain) (hz : z ∈ domain) (ht : 0 < q.2.1)
    (ha : z.2.1 ∈ Ioo (0 : ℝ) 1) {p u : ℝ} (he : physical z u = physical q p) :
    coefficient q z * FKMLFractionalDensity.score z.2.1 z.2.2 u =
      poleTerm q.2.1 q.2.2 p (shift q z) + remainder q.2.1 q.2.2 p + drift q z p u := by
  have hd : 0 < unit q := div_pos hq.1 ht
  have hd' : 0 < unit z := div_pos hz.1 ha.1
  have hc : 0 < 1 / z.2.1 - 1 := sub_pos.mpr ((one_lt_div ha.1).mpr ha.2)
  unfold drift regularPart remainder basePole poleTerm coefficient
  rw [fit_gap hq ht ha.1 he, add_zero, inv_div, div_mul_eq_div_div]
  field_simp
  ring

private theorem orient_zero (d : Bool) {u : ℕ → ℝ}
    (h : ∑ i ∈ Finset.range n, locationScore z.2.1 z.2.2 (u i) = 0) :
    ∑ i ∈ Finset.range n, FKMLFractionalDensity.score
      (orient d z).2.1 (orient d z).2.2 (mark d (u i)) = 0 := by
  simp_rw [shift_eq]
  rw [← Finset.sum_div, Finset.sum_neg_distrib]
  cases d
  · simp [orient, mark, h]
  have he (p : ℝ) : locationScore z.2.2 z.2.1 (1 - p) = -locationScore z.2.1 z.2.2 p := by
    simp [locationScore]
  simp [orient, mark, he, Finset.sum_neg_distrib, h]

/-- Total change in the regular part on re-evaluating the score at the fit. -/
def driftSum (d : Bool) (q z : Chart) (p : ℕ → ℝ) (n : ℕ) :=
  (∑ i ∈ Finset.range n, drift (orient d q) (orient d z) (mark d (p i))
    (mark d (fittedProb z (physical q (p i))))) / (n : ℝ) ^ (orient d q).2.1

def scaledShift (d : Bool) (q : Chart) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  (n : ℝ) ^ (orient d q).2.1 * shift (orient d q) (orient d (Q n w))

def fromSide (s : IIDSample P unitLaw) (d : Bool) : IIDSample P unitLaw :=
  if d then orientedRight s else orientedLeft s

def gaps (s : IIDSample P unitLaw) (d : Bool) (q : Chart) :
    IIDSample P (gapLaw (orient d q).2.1 (orient d q).2.2) :=
  match d with
  | false => leftGaps s q.2.1 q.2.2
  | true => rightGaps s q.2.1 q.2.2

omit [IsProbabilityMeasure P] in
theorem fromSide_obs (s : IIDSample P unitLaw) (d : Bool) {w : Ω}
    (hw : ∀ i, s.obs i w ∈ Ioo (0 : ℝ) 1) (i : ℕ) :
    (fromSide s d).obs i w = mark d (s.obs i w) := by
  cases d <;> simp [fromSide, orientedRight, orientedLeft, mark, inside, (hw i).1, (hw i).2]

omit [IsProbabilityMeasure P] in
theorem gaps_obs (s : IIDSample P unitLaw) (d : Bool) {w : Ω}
    (hw : ∀ i, s.obs i w ∈ Ioo (0 : ℝ) 1) (i : ℕ) :
    (gaps s d q).obs i w = gap (orient d q).2.1 (orient d q).2.2 (mark d (s.obs i w)) := by
  cases d <;> simp [gaps, leftGaps, rightGaps, mark, orient, inside, (hw i).1, (hw i).2]

omit [IsProbabilityMeasure P] in
private theorem equation (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : 0 < (orient d q).2.1) (hz : z ∈ domain) (ha : (orient d z).2.1 ∈ Ioo (0 : ℝ) 1)
    {w : Ω} (hn : 0 < n) (hw : ∀ i, s.obs i w ∈ Ioo (0 : ℝ) 1)
    (h : let u := fun i ↦ fittedProb z (physical q (s.obs i w))
         (∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧ physical z (u i) = physical q (s.obs i w)) ∧
         ∑ i ∈ Finset.range n, locationScore z.2.1 z.2.2 (u i) = 0) :
    let x := orient d q
    let v := (n : ℝ) ^ x.2.1 * shift x (orient d z)
    v ∈ FKMLJoint.region x.2.1 x.2.2 (gaps s d q) n w ∧
    residualAt (gaps s d q) n w v +
      scaledSum (fromSide s d) (remainder x.2.1 x.2.2) x.2.1 n w +
      driftSum d q z (fun i ↦ s.obs i w) n = 0 := by
  let x := orient d q
  let y := orient d z
  let u := fun i ↦ fittedProb z (physical q (s.obs i w))
  let p := fun i ↦ mark d (s.obs i w)
  have hx := orient_domain d hq
  have hy := orient_domain d hz
  have he (i : ℕ) (hi : i < n) : physical y (mark d (u i)) = physical x (p i) := by
    unfold x y p u
    rw [orient_physical, orient_physical, (h.1 i hi).2]
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  have hn0 : 0 < (n : ℝ) ^ x.2.1 := by positivity
  constructor
  · unfold FKMLJoint.region
    simp only [mem_ofPred_eq, Edge.feasible]
    intro i hi
    rw [rate, gaps_obs s d hw, ← mul_add, fit_gap hx ht ha.1 (he i hi)]
    have hu := mark_mem d (h.1 i hi).1
    have hg := (rpow_pos_of_pos hu.1 y.2.1).trans_le
      (power_le_gap ha.1 hy.2.2 ⟨hu.1.le, hu.2⟩)
    exact mul_pos hn0 (div_pos (mul_pos (div_pos hy.1 ha.1) hg) (div_pos hx.1 ht))
  have hs := orient_zero d (u := u) (z := z) h.2
  have hsum := congrArg (fun c ↦ coefficient x y * c) hs
  simp only [Finset.mul_sum, mul_zero] at hsum
  have hterm := Finset.sum_congr (s₁ := Finset.range n) rfl
    (fun i hi ↦ decompose hx hy ht ha (he i (Finset.mem_range.mp hi)))
  rw [hterm, Finset.sum_add_distrib, Finset.sum_add_distrib] at hsum
  unfold residualAt scaledSum driftSum
  rw [score_identity (gaps s d q) hn w _ (p := p) (gaps_obs s d hw),
    mul_div_cancel_left₀ _ hn0.ne', ← add_div, ← add_div]
  simp_rw [fromSide_obs s d hw]
  exact div_eq_zero_iff.mpr (.inl hsum)

theorem global_equation_closed (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (hk : q ∈ holds none σ a b)
    {Q : ℕ → Ω → Chart} (hf : GlobalFit s hq σ a b Q) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      let x := orient d q
      let v := scaledShift d q Q n w
      v ∈ FKMLJoint.region x.2.1 x.2.2 (gaps s d q) n w ∧
      residualAt (gaps s d q) n w v +
        scaledSum (fromSide s d) (remainder x.2.1 x.2.2) x.2.1 n w +
        driftSum d q (Q n w) (fun i ↦ s.obs i w) n = 0 := by
  have ht0 : 0 < (orient d q).2.1 := by linarith [ht.1]
  have h₁ : q.2.1 < 1 ∧ q.2.2 < 1 := by
    have hr' : (orient d q).2.2 < 1 := by linarith [hr.2]
    cases d
    · exact ⟨ht.2, hr'⟩
    exact ⟨hr', ht.2⟩
  filter_upwards [global_stationary s hq h₁.1 h₁.2 hk hf, Strong.held_mle hq (observed s hq),
    hf, sample_interior s] with w hs hc hw hi
  have ho : Continuous (fun z ↦ (orient d z).2.1) := by
    cases d <;> simp only [orient, Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  have hm := (ho.tendsto q).comp ((hc none σ a b hk).2 (fun n ↦ Q n w) hw)
  filter_upwards [hs, hw, hm.eventually (Ioo_mem_nhds ht0 ht.2), eventually_gt_atTop 0]
    with n h hz ha hn
  exact equation s d hq ht0 hz.1.1 ha hn hi h

theorem global_equation (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (hk : q ∈ holds none σ a b)
    {Q : ℕ → Ω → Chart} (hf : GlobalFit s hq σ a b Q) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      let x := orient d q
      let v := scaledShift d q Q n w
      v ∈ FKMLJoint.region x.2.1 x.2.2 (gaps s d q) n w ∧
      residualAt (gaps s d q) n w v +
        scaledSum (fromSide s d) (remainder x.2.1 x.2.2) x.2.1 n w +
        driftSum d q (Q n w) (fun i ↦ s.obs i w) n = 0 :=
  global_equation_closed s d hq ⟨ht.1.le, ht.2⟩ hr hk hf

end Asymptotics.FKMLMixed
