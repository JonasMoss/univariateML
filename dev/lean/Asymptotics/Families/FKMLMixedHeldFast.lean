module

public import Asymptotics.Families.FKMLMixedHeld
public import Asymptotics.Families.FKMLMixedHeldPole
import all Asymptotics.Families.FKMLMixedStationary
import all Asymptotics.Families.FKMLRegularGlobal
import all Asymptotics.Edge.General
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Endpoint score equation with the fractional shape free

## Deviations
Issue #114. Location is held at truth. We allow any holds on scale and
the opposite shape. Stationarity and the score identity are unconditional
for an eventual global fit. The endpoint limit requires control of
the change in the regular part of the score.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Face
namespace Asymptotics.FKMLMixed

variable {q z : Chart} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {σ a b : Option ℝ} {n : ℕ} {m : ℝ} {Q : ℕ → Ω → Chart}

private theorem fast_stationary {ν : Measure ℝ} (s : IIDSample P ν) {w : Ω} (d : Bool)
    (hd : side d a b = none) (hz : z ∈ domain ∩ holds (some m) σ a b)
    (ht : (orient d z).2.1 ∈ Ioo (0 : ℝ) 1)
    (hm : IsMaxOn (extendedTotal s logE n w) (domain ∩ holds (some m) σ a b) z)
    {u : ℕ → ℝ} (hu : ∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧ physical z (u i) = s.obs i w) :
    ∑ i ∈ Finset.range n, leftScore (orient d z).2.1 (orient d z).2.2 (mark d (u i)) = 0 := by
  let v : ScoreSpace := WithLp.toLp 2 (if d then ![0, 0, 0, 1] else ![0, 0, 1, 0])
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
    have hc : Tendsto (fun c : ℝ ↦ c • v) (𝓝 0) (𝓝 0) := by
      simpa using (show Continuous (fun c : ℝ ↦ c • v) by fun_prop).tendsto 0
    have ha : ∀ᶠ c : ℝ in 𝓝 0, (orient d z).2.1 + c ∈ Icc (-1 : ℝ) 1 := by
      have h : Tendsto (fun c : ℝ ↦ (orient d z).2.1 + c) (𝓝 0) (𝓝 (orient d z).2.1) := by
        simpa using (tendsto_const_nhds (x := (orient d z).2.1)).add
          (tendsto_id (α := ℝ) (x := 𝓝 0))
      exact h.eventually (Icc_mem_nhds (by linarith [ht.1]) ht.2)
    filter_upwards [hc.eventually hf, ha] with c h hshape
    have hmove : move z (c • v) ∈ domain ∩ holds (some m) σ a b := by
      cases d
      · change a = none at hd
        subst a
        simpa [orient, move, v, domain, holds, allowed] using
          And.intro (And.intro hz.1.1 (And.intro hshape hz.1.2.2)) hz.2
      change b = none at hd
      subst b
      simpa [orient, move, v, domain, holds, allowed] using
        And.intro (And.intro hz.1.1 (And.intro hz.1.2.1 hshape)) hz.2
    have h' := isMaxOn_iff.mp hm _ hmove
    rw [hsum, hsum, h.2, h0, EReal.coe_le_coe_iff] at h'
    simpa only [zero_smul] using h'
  have h := hmax.hasDerivAt_eq_zero (sample_deriv hz.1.1 hi v)
  rw [totalScore, sum_inner] at h
  rw [← Fin.sum_univ_eq_sum_range]
  cases d <;> simpa [vector_inner, fullScore, projection, v, U, orient, mark, rightScore] using h

variable [IsProbabilityMeasure P]

/-- Interior score condition, also available at a fixed opposite contact. -/
def FastStationary (s : IIDSample P unitLaw) (d : Bool) (q : Chart)
    (Q : ℕ → Ω → Chart) :=
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      let z := Q n w
      let u := fun i ↦ fittedProb z (physical q (s.obs i w))
      (orient d z).2.1 ∈ Ioo (0 : ℝ) 1 ∧
      (∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧ physical z (u i) = physical q (s.obs i w)) ∧
      ∑ i ∈ Finset.range n, leftScore (orient d z).2.1 (orient d z).2.2 (mark d (u i)) = 0

theorem held_fast_stationary_wide (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) 1) (hk : q ∈ holds (some m) σ a b)
    (hd : side d a b = none) (hf : HeldFit s hq m σ a b Q) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      let z := Q n w
      let u := fun i ↦ fittedProb z (physical q (s.obs i w))
      (orient d z).2.1 ∈ Ioo (0 : ℝ) 1 ∧
      (∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧ physical z (u i) = physical q (s.obs i w)) ∧
      ∑ i ∈ Finset.range n, leftScore (orient d z).2.1 (orient d z).2.2 (mark d (u i)) = 0 := by
  have h₁ : q.2.1 < 1 ∧ q.2.2 < 1 := by
    have hr' : (orient d q).2.2 < 1 := by linarith [hr.2]
    cases d
    · exact ⟨ht.2, hr'⟩
    exact ⟨hr', ht.2⟩
  filter_upwards [Strong.held_mle hq (observed s hq), hf, sample_interior s] with w hc hw hu
  have hl := (hc (some m) σ a b hk).2 (fun n ↦ Q n w) hw
  have ho : Continuous (fun y ↦ (orient d y).2.1) := by
    cases d <;> simp only [orient, Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  have ht0 : 0 < (orient d q).2.1 := by linarith [ht.1]
  filter_upwards [hw, hl.snd_nhds.fst_nhds.eventually_lt_const h₁.1,
    hl.snd_nhds.snd_nhds.eventually_lt_const h₁.2,
    ((ho.tendsto q).comp hl).eventually (Ioo_mem_nhds ht0 ht.2)] with n hn ha hb hz
  have htrue (i : ℕ) (_ : i < n) : 0 < density ((observed s hq).obs i w) q := by
    change 0 < density (physical q (s.obs i w)) q
    rw [density_on hq (hu i)]
    exact weight_pos hq (hu i)
  have h := isMaxOn_iff.mp hn.2 q ⟨hq, hk⟩
  rw [total_real _ _ _ _ htrue] at h
  have hp := total_positive (observed s hq) n w hn.1.1
    (ne_bot_of_gt (lt_of_lt_of_le (EReal.bot_lt_coe _) h))
  have hfit := fun i hi ↦ fitted_spec ha hb (hp i hi)
  exact ⟨hz, hfit, fast_stationary _ d hd hn.1 hz hn.2 hfit⟩

theorem held_fast_stationary (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (hk : q ∈ holds (some m) σ a b)
    (hd : side d a b = none) (hf : HeldFit s hq m σ a b Q) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      let z := Q n w
      let u := fun i ↦ fittedProb z (physical q (s.obs i w))
      (orient d z).2.1 ∈ Ioo (0 : ℝ) 1 ∧
      (∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧ physical z (u i) = physical q (s.obs i w)) ∧
      ∑ i ∈ Finset.range n, leftScore (orient d z).2.1 (orient d z).2.2 (mark d (u i)) = 0 :=
  held_fast_stationary_wide s d hq ⟨ht.1.le, ht.2⟩ ⟨hr.1, by linarith [hr.2]⟩ hk hd hf

/-- The regular drift left after removing the inverse-gap pole from
the derivative in the fast shape at fixed location and scale. -/
def fastRegular (q : Chart) (p : ℝ) :=
  regularPart q p - q.2.1 * score q.2.1 q.2.2 p 1

def fastDrift (q z : Chart) (p u : ℝ) :=
  coefficient q z * fastRegular z u - fastRegular q p

def fastDriftSum (d : Bool) (q z : Chart) (p : ℕ → ℝ) (n : ℕ) :=
  (∑ i ∈ Finset.range n, fastDrift (orient d q) (orient d z) (mark d (p i))
    (mark d (fittedProb z (physical q (p i))))) / (n : ℝ) ^ (orient d q).2.1

theorem fast_decompose (hq : q ∈ domain) (hz : z ∈ domain) (ht : 0 < q.2.1)
    (ha : z.2.1 ∈ Ioo (0 : ℝ) 1) {p u : ℝ} (he : physical z u = physical q p) :
    (-coefficient q z * z.2.1) * leftScore z.2.1 z.2.2 u =
      poleTerm q.2.1 q.2.2 p (shift q z) + remainder q.2.1 q.2.2 p -
        q.2.1 * score q.2.1 q.2.2 p 1 + fastDrift q z p u := by
  have h := decompose hq hz ht ha he
  unfold drift at h
  unfold fastDrift fastRegular
  have hs : z.2.1 * score z.2.1 z.2.2 u 1 =
      z.2.1 * leftScore z.2.1 z.2.2 u + FKMLFractionalDensity.score z.2.1 z.2.2 u := by
    rw [shift_eq]
    change z.2.1 * (leftScore _ _ _ - locationScore _ _ _ / z.2.1 ^ 2) = _
    have hp := ha.1
    field_simp
    ring
  linear_combination h + coefficient q z * hs

theorem held_fast_equation (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (hk : q ∈ holds (some m) σ a b)
    (hd : side d a b = none) (hf : HeldFit s hq m σ a b Q) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      let x := orient d q
      let v := scaledShift d q Q n w
      residualAt (gaps s d q) n w v + scaledSum (fromSide s d) (remainder x.2.1 x.2.2) x.2.1 n w -
        x.2.1 * scaledSum (fromSide s d) (fun p ↦ score x.2.1 x.2.2 p 1) x.2.1 n w +
        fastDriftSum d q (Q n w) (fun i ↦ s.obs i w) n = 0 := by
  have ht0 : 0 < (orient d q).2.1 := by linarith [ht.1]
  filter_upwards [held_fast_stationary s d hq ht hr hk hd hf, hf, sample_interior s]
    with w hs hw hi
  filter_upwards [hs, hw, eventually_gt_atTop 0] with n h hz hn
  let x := orient d q
  let y := orient d (Q n w)
  let u := fun i ↦ fittedProb (Q n w) (physical q (s.obs i w))
  let p := fun i ↦ mark d (s.obs i w)
  have hx := orient_domain d hq
  have hy := orient_domain d hz.1.1
  have he (i : ℕ) (hil : i < n) : physical y (mark d (u i)) = physical x (p i) := by
    unfold x y p u
    rw [orient_physical, orient_physical, (h.2.1 i hil).2]
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  have hn0 : 0 < (n : ℝ) ^ x.2.1 := by positivity
  have hsum := congrArg (fun c ↦ (-coefficient x y * y.2.1) * c) h.2.2
  simp only [Finset.mul_sum, mul_zero] at hsum
  have hterm := Finset.sum_congr (s₁ := Finset.range n) rfl
    (fun i hmem ↦ fast_decompose hx hy ht0 h.1 (he i (Finset.mem_range.mp hmem)))
  rw [hterm, Finset.sum_add_distrib, Finset.sum_sub_distrib, Finset.sum_add_distrib,
    ← Finset.mul_sum] at hsum
  dsimp only
  unfold residualAt scaledShift scaledSum fastDriftSum
  rw [score_identity (gaps s d q) hn w _ (p := p) (gaps_obs s d hi),
    mul_div_cancel_left₀ _ hn0.ne', ← add_div, ← mul_div_assoc, ← sub_div, ← add_div]
  simp_rw [fromSide_obs s d hi]
  exact div_eq_zero_iff.mpr (.inl hsum)

theorem held_fast_residual (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (hk : q ∈ holds (some m) σ a b)
    (hd : side d a b = none) (hm : ∀ n, AEMeasurable (Q n) P) (hf : HeldFit s hq m σ a b Q)
    (he : Tendsto (fun i ↦ fastDriftSum d q (Q i.1 i.2) (fun j ↦ s.obs j i.2) i.1)
      (highProbability P) (𝓝 0)) :
    Tendsto (fun i ↦ residualAt (gaps s d q) i.1 i.2 (scaledShift d q Q i.1 i.2))
      (highProbability P) (𝓝 0) := by
  have hl := (((remainder_small ht hr (fromSide s d)).sub
    ((central_small (fromSide s d) ht hr 1).const_mul (orient d q).2.1)).add he).abs
  rw [mul_zero, sub_zero, add_zero, abs_zero] at hl
  rw [Metric.tendsto_nhds]
  intro ε hε
  simp only [Real.dist_eq, sub_zero]
  refine highProbability_of_ae_imp (hl.eventually (gt_mem_nhds hε)) ?_ ?_
  · intro n
    have ho (i) := ((gaps s d q).law i).aemeasurable
    have hy := shift_measurable d q hm n
    apply nullMeasurableSet_lt _ aemeasurable_const
    apply continuous_abs.measurable.comp_aemeasurable
    dsimp only
    unfold residualAt Edge.score
    fun_prop
  filter_upwards [held_fast_equation s d hq ht hr hk hd hf] with w hw
  filter_upwards [hw] with n hn hv
  dsimp only at hn
  rw [sub_eq_add_neg, add_assoc, add_assoc, add_eq_zero_iff_eq_neg] at hn
  rw [hn, abs_neg]
  simpa only [sub_eq_add_neg, add_assoc] using hv

private theorem peak_of_residual (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (hk : q ∈ holds (some m) σ a b)
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : HeldFit s hq m σ a b Q)
    (he : Tendsto (fun i ↦ residualAt (gaps s d q) i.1 i.2 (scaledShift d q Q i.1 i.2))
      (highProbability P) (𝓝 0)) :
    PeakLaw (gaps s d q) (scaledShift d q Q) (central s d q) := by
  have hr' : (orient d q).2.2 ∈ Icc (-1 : ℝ) 1 := ⟨hr.1, by linarith [hr.2]⟩
  have ha := held_accurate s d hq ht hr hk hm hf he
  refine transfer ht hr' _ _ ?_ (shift_measurable d q hm) ha
  intro k v
  have h := moments ht hr
  exact record_score (fromSide s d) (gaps s d q) (measurable_gap (orient d q).2.1 (orient d q).2.2)
    (by cases d <;> intros <;> rfl) ht hr' h.measurable_score h.memLp (h.clt _) v

/-- The compensated endpoint, gain and central score law, conditional
only on negligible change in the regular part of the fast score. -/
theorem held_fast_peak (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (hk : q ∈ holds (some m) σ a b)
    (hd : side d a b = none) (hm : ∀ n, AEMeasurable (Q n) P) (hf : HeldFit s hq m σ a b Q)
    (he : Tendsto (fun i ↦ fastDriftSum d q (Q i.1 i.2) (fun j ↦ s.obs j i.2) i.1)
      (highProbability P) (𝓝 0)) :
    PeakLaw (gaps s d q) (scaledShift d q Q) (central s d q) :=
  peak_of_residual s d hq ht hr hk hm hf (held_fast_residual s d hq ht hr hk hd hm hf he)

open Asymptotics.Endpoint

attribute [local instance] poissonLaw_probability

/-- When both location and scale are held, the fast shape error is the
negative endpoint displacement multiplied by the fitted shape. -/
theorem fast_shape_shift (d : Bool) (hq : q ∈ domain) (ht : 0 < (orient d q).2.1)
    (hz : 0 < (orient d z).2.1) (h : z.1 = q.1) :
    (orient d z).2.1 - (orient d q).2.1 = -shift (orient d q) (orient d z) * (orient d z).2.1 := by
  have he : (orient d z).1 = (orient d q).1 := by cases d <;> simp [orient, h]
  have hp := (orient_domain d hq).1
  unfold shift lower unit
  rw [he]
  field_simp
  ring

private theorem shape_of_residual (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hk : q ∈ holds (some q.1.1) (some q.1.2) a b)
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : HeldFit s hq q.1.1 (some q.1.2) a b Q)
    (he : Tendsto (fun i ↦ residualAt (gaps s d q) i.1 i.2 (scaledShift d q Q i.1 i.2))
      (highProbability P) (𝓝 0)) :
    TendstoInDistribution (fun (n : ℕ) w ↦ (n : ℝ) ^ (orient d q).2.1 *
      ((orient d (Q n w)).2.1 - (orient d q).2.1)) atTop
      (fun z : PoissonSpace × V ↦ -poissonRoot (1 / (orient d q).2.1) z.1 * (orient d q).2.1)
      (fun _ ↦ P) ((poissonLaw (1 / (orient d q).2.1)).prod
        (multivariateGaussian 0 (info (orient d q).2.1 (orient d q).2.2))) := by
  have hp := peak_of_residual s d hq ht hr hk hm hf he
  unfold PeakLaw at hp
  let T := fun n w ↦ (orient d (Q n w)).2.1
  have hT (n : ℕ) : AEMeasurable (T n) P := by
    cases d
    · exact (hm n).snd.fst
    exact (hm n).snd.snd
  have ht0 : 0 < (orient d q).2.1 := by linarith [ht.1]
  have hc : ∀ᵐ w ∂P, Tendsto (fun n ↦ T n w) atTop (𝓝 (orient d q).2.1) := by
    filter_upwards [Strong.held_mle hq (observed s hq), hf] with w hw hfit
    have hl := (hw _ _ _ _ hk).2 (fun n ↦ Q n w) hfit
    cases d
    · exact hl.snd_nhds.fst_nhds
    exact hl.snd_nhds.snd_nhds
  have ht' := tendstoInMeasure_of_tendsto_ae (fun n ↦ (hT n).aestronglyMeasurable) hc
  have hl :=
    (hp.continuous_comp continuous_fst.fst).continuous_comp_prodMk_of_tendstoInMeasure_const
      (show Continuous (fun x : ℝ × ℝ ↦ -x.1 * x.2) by fun_prop) ht' hT
  have ha (n : ℕ) : AEMeasurable (fun w ↦ (n : ℝ) ^ (orient d q).2.1 *
      (T n w - (orient d q).2.1)) P := aemeasurable_const.mul ((hT n).sub aemeasurable_const)
  refine limit_of_sub_tendstoInMeasure hl ha ?_
  apply tendstoInMeasure_of_tendsto_ae
  · intro n
    exact ((ha n).sub (hl.forall_aemeasurable n)).aestronglyMeasurable
  filter_upwards [hc, hf] with w hw hfit
  apply tendsto_const_nhds.congr'
  filter_upwards [hfit, hw.eventually_const_lt ht0] with n hn hn'
  have hz : (Q n w).1 = q.1 := Prod.ext hn.1.2.1.1 hn.1.2.1.2
  change 0 = (n : ℝ) ^ (orient d q).2.1 * ((orient d (Q n w)).2.1 - (orient d q).2.1) -
    -scaledShift d q Q n w * (orient d (Q n w)).2.1
  rw [fast_shape_shift d hq ht0 hn' hz, scaledShift]
  ring

/-- Fast shape law, also valid with the opposite shape free if the
corresponding regular drift is negligible. -/
theorem held_fast_shape (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hk : q ∈ holds (some q.1.1) (some q.1.2) a b)
    (hd : side d a b = none) (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : HeldFit s hq q.1.1 (some q.1.2) a b Q)
    (he : Tendsto (fun i ↦ fastDriftSum d q (Q i.1 i.2) (fun j ↦ s.obs j i.2) i.1)
      (highProbability P) (𝓝 0)) :
    TendstoInDistribution (fun (n : ℕ) w ↦ (n : ℝ) ^ (orient d q).2.1 *
      ((orient d (Q n w)).2.1 - (orient d q).2.1)) atTop
      (fun z : PoissonSpace × V ↦ -poissonRoot (1 / (orient d q).2.1) z.1 * (orient d q).2.1)
      (fun _ ↦ P) ((poissonLaw (1 / (orient d q).2.1)).prod
        (multivariateGaussian 0 (info (orient d q).2.1 (orient d q).2.2))) :=
  shape_of_residual s d hq ht hr hk hm hf (held_fast_residual s d hq ht hr hk hd hm hf he)

/-- A deterministic sufficient condition when only the fast shape varies.
The regular score need not be uniformly Lipschitz near the moving endpoint. -/
def FastEnvelope (x : Chart) : Prop :=
  ∀ k ∈ Ioc (0 : ℝ) (1 / 2), ∃ W : ℝ → ℝ, Measurable W ∧ Integrable W unitLaw ∧
    ∀ᶠ y in 𝓝 x, y ∈ domain → y.1 = x.1 → y.2.2 = x.2.2 →
    ∀ p ∈ Ioo (0 : ℝ) 1, ∀ u ∈ Ioo (0 : ℝ) 1, physical y u = physical x p →
      |fastDrift x y p u| ≤
        k * |poleTerm x.2.1 x.2.2 p (shift x y) - basePole x.2.1 x.2.2 p| +
        |shift x y| * W p

theorem fast_stationary_bound_of_event (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (hstationary : FastStationary s d q Q)
    (hk : q ∈ holds (some q.1.1) (some q.1.2) a b)
    (hs : side d b a = some (orient d q).2.2)
    (hf : HeldFit s hq q.1.1 (some q.1.2) a b Q) (he : FastEnvelope (orient d q)) :
    ∀ k ∈ Ioc (0 : ℝ) (1 / 2), ∃ W : ℝ → ℝ, Measurable W ∧ Integrable W unitLaw ∧
      ∀ b > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n in atTop,
        let x := orient d q
        let H := shift x (orient d (Q n w))
        let p := fun i ↦ (fromSide s d).obs i w
        |H| ≤ b ∧ Interior x.2.1 x.2.2 p n H ∧
        ∃ E : ℕ → ℝ, (∑ i ∈ Finset.range n, E i) = 0 ∧
          ∀ i < n, |E i - (poleTerm x.2.1 x.2.2 (p i) H +
            (remainder x.2.1 x.2.2 (p i) - x.2.1 * score x.2.1 x.2.2 (p i) 1))| ≤
            k * |poleTerm x.2.1 x.2.2 (p i) H - basePole x.2.1 x.2.2 (p i)| + |H| * W (p i) := by
  let x := orient d q
  have ht0 : 0 < x.2.1 := by unfold x; linarith [ht.1]
  intro k hk'
  obtain ⟨W,hmW,hiW,hW⟩ := he k hk'
  refine ⟨W,hmW,hiW,?_⟩
  intro c hc
  filter_upwards [hstationary, hf, sample_interior s,
    Strong.held_mle hq (observed s hq)] with w hstat hw hp hcons
  have ho : Continuous (orient d) := by
    cases d <;> unfold orient <;> simp only [Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  have hl := (ho.tendsto q).comp ((hcons _ _ _ _ hk).2 (fun n ↦ Q n w) hw)
  have hc' : ContinuousAt (shift x) x := by unfold shift lower; fun_prop (disch := positivity)
  have hlim := (hc'.tendsto.comp hl).abs
  rw [show shift x x = 0 by simp [shift], abs_zero] at hlim
  filter_upwards [hstat,hw,hl.eventually hW,hlim.eventually (ge_mem_nhds hc)]
    with n h hn hbound hsmall
  let y := orient d (Q n w)
  let u := fun i ↦ mark d (fittedProb (Q n w) (physical q (s.obs i w)))
  let p := fun i ↦ (fromSide s d).obs i w
  have hx := orient_domain d hq
  have hy := orient_domain d hn.1.1
  have hy₁ : y.1 = x.1 := by
    have hz : (Q n w).1 = q.1 := Prod.ext hn.1.2.1.1 hn.1.2.1.2
    cases d <;> simp [x, y, orient, hz]
  have hy₂ : y.2.2 = x.2.2 := by
    have hz := hn.1.2.2
    cases d <;> simp only [side, orient, Bool.false_eq_true, ↓reduceIte] at hs
    · rw [hs] at hz
      exact hz.2
    rw [hs] at hz
    exact hz.1
  have hphys (i : ℕ) (hi : i < n) : physical y (u i) = physical x (p i) := by
    unfold x y p u
    rw [fromSide_obs s d hp, orient_physical, orient_physical, (h.2.1 i hi).2]
  have hpos (z : Chart) (hz : z ∈ domain) (ht : 0 < z.2.1)
      {v : ℝ} (hv : v ∈ Ioo (0 : ℝ) 1) : 0 < gap z.2.1 z.2.2 v :=
    (rpow_pos_of_pos hv.1 _).trans_le (power_le_gap ht hz.2.2 ⟨hv.1.le,hv.2⟩)
  have hpi (i) : p i ∈ Ioo (0 : ℝ) 1 := by
    unfold p
    rw [fromSide_obs s d hp]
    exact mark_mem d (hp i)
  have hsum := congrArg (fun c ↦ (-coefficient x y * y.2.1) * c) h.2.2
  simp only [Finset.mul_sum, mul_zero] at hsum
  refine ⟨hsmall, ?_, _, hsum, ?_⟩
  · intro i hi
    refine ⟨hpos x hx ht0 (hpi i), ?_⟩
    change 0 < gap x.2.1 x.2.2 (p i) + shift x y
    rw [fit_gap hx ht0 h.1.1 (hphys i hi)]
    exact div_pos (mul_pos (div_pos hy.1 h.1.1)
      (hpos y hy h.1.1 (mark_mem d (h.2.1 i hi).1))) (div_pos hx.1 ht0)
  intro i hi
  have heq := fast_decompose hx hy ht0 h.1 (hphys i hi)
  have hh := hbound hy hy₁ hy₂ _ (hpi i) _ (mark_mem d (h.2.1 i hi).1) (hphys i hi)
  apply le_trans _ hh
  apply le_of_eq
  congr 1
  dsimp [u, x, y] at heq ⊢
  linear_combination heq

theorem fast_stationary_bound (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) 1)
    (hk : q ∈ holds (some q.1.1) (some q.1.2) a b)
    (hd : side d a b = none) (hs : side d b a = some (orient d q).2.2)
    (hf : HeldFit s hq q.1.1 (some q.1.2) a b Q) (he : FastEnvelope (orient d q)) :
    ∀ k ∈ Ioc (0 : ℝ) (1 / 2), ∃ W : ℝ → ℝ, Measurable W ∧ Integrable W unitLaw ∧
      ∀ b > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n in atTop,
        let x := orient d q
        let H := shift x (orient d (Q n w))
        let p := fun i ↦ (fromSide s d).obs i w
        |H| ≤ b ∧ Interior x.2.1 x.2.2 p n H ∧
        ∃ E : ℕ → ℝ, (∑ i ∈ Finset.range n, E i) = 0 ∧
          ∀ i < n, |E i - (poleTerm x.2.1 x.2.2 (p i) H +
            (remainder x.2.1 x.2.2 (p i) - x.2.1 * score x.2.1 x.2.2 (p i) 1))| ≤
            k * |poleTerm x.2.1 x.2.2 (p i) H - basePole x.2.1 x.2.2 (p i)| + |H| * W (p i) :=
  fast_stationary_bound_of_event s d hq ht
    (held_fast_stationary_wide s d hq ht hr hk hd hf) hk hs hf he

theorem fast_residual_of_centered (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) 1)
    (hk : q ∈ holds (some q.1.1) (some q.1.2) a b)
    (hd : side d a b = none) (hs : side d b a = some (orient d q).2.2)
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : HeldFit s hq q.1.1 (some q.1.2) a b Q)
    (hsmall : Tendsto (fun i ↦ scaledSum (fromSide s d)
      (fun p ↦ remainder (orient d q).2.1 (orient d q).2.2 p -
        (orient d q).2.1 * score (orient d q).2.1 (orient d q).2.2 p 1)
      (orient d q).2.1 i.1 i.2) (highProbability P) (𝓝 0))
    (he : FastEnvelope (orient d q)) :
    Tendsto (fun i ↦ residualAt (gaps s d q) i.1 i.2 (scaledShift d q Q i.1 i.2))
      (highProbability P) (𝓝 0) := by
  let x := orient d q
  let f := fun p ↦ remainder x.2.1 x.2.2 p - x.2.1 * score x.2.1 x.2.2 p 1
  refine scalar_residual_guard s d hq ht (r := 0) (by norm_num) hm f hsmall ?_
  intro k hk'
  obtain ⟨W,hW,hI,h⟩ := fast_stationary_bound s d hq ⟨ht.1.le,ht.2⟩ hr hk hd hs hf he k hk'
  refine ⟨W,hW,hI,1,one_pos,fun b hb ↦ ?_⟩
  filter_upwards [h b hb] with w hw
  filter_upwards [hw] with n hn
  obtain ⟨h₁,h₂,E,hE,h₃⟩ := hn
  exact ⟨h₁,h₂,E,hE,fun i hi _ ↦ h₃ i hi⟩

theorem fast_residual_of_envelope (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hk : q ∈ holds (some q.1.1) (some q.1.2) a b)
    (hd : side d a b = none) (hs : side d b a = some (orient d q).2.2)
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : HeldFit s hq q.1.1 (some q.1.2) a b Q)
    (he : FastEnvelope (orient d q)) :
    Tendsto (fun i ↦ residualAt (gaps s d q) i.1 i.2 (scaledShift d q Q i.1 i.2))
      (highProbability P) (𝓝 0) := by
  let x := orient d q
  let f := fun p ↦ remainder x.2.1 x.2.2 p - x.2.1 * score x.2.1 x.2.2 p 1
  refine fast_residual_of_centered s d hq ht ⟨hr.1, by linarith [hr.2]⟩ hk hd hs hm hf ?_ he
  simpa only [f, scaledSum, Finset.sum_sub_distrib, ← Finset.mul_sum, sub_div,
      mul_div_assoc, mul_zero, sub_zero] using
      (remainder_small ht hr (fromSide s d)).sub
        ((central_small (fromSide s d) ht hr 1).const_mul x.2.1)

theorem fast_shape_of_envelope (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hk : q ∈ holds (some q.1.1) (some q.1.2) a b)
    (hd : side d a b = none) (hs : side d b a = some (orient d q).2.2)
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : HeldFit s hq q.1.1 (some q.1.2) a b Q)
    (he : FastEnvelope (orient d q)) :
    TendstoInDistribution (fun (n : ℕ) w ↦ (n : ℝ) ^ (orient d q).2.1 *
      ((orient d (Q n w)).2.1 - (orient d q).2.1)) atTop
      (fun z : PoissonSpace × V ↦ -poissonRoot (1 / (orient d q).2.1) z.1 * (orient d q).2.1)
      (fun _ ↦ P) ((poissonLaw (1 / (orient d q).2.1)).prod
        (multivariateGaussian 0 (info (orient d q).2.1 (orient d q).2.2))) :=
  shape_of_residual s d hq ht hr hk hm hf (fast_residual_of_envelope s d hq ht hr hk hd hs hm hf he)

end Asymptotics.FKMLMixed
