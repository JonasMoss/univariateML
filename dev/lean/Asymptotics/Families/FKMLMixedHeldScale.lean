module

public import Asymptotics.Families.FKMLMixedHeld
public import Asymptotics.Families.FKMLMixedScale
import all Asymptotics.Families.FKMLMixedStationary
import all Asymptotics.Families.FKMLRegularGlobal
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Scale-only stationarity at a mixed FKML endpoint

## Deviations
Issue #114. Location and both shapes are fixed at truth. These are
eventually exact identities for global fits, in either orientation.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q z : Chart} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {m a b : Option ℝ} {n : ℕ}

private theorem held_scale_stationary {ν : Measure ℝ} (s : IIDSample P ν) {w : Ω}
    (hz : z ∈ domain ∩ holds m none a b)
    (hm : IsMaxOn (extendedTotal s logE n w) (domain ∩ holds m none a b) z)
    {u : ℕ → ℝ} (hu : ∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧ physical z (u i) = s.obs i w) :
    ∑ i ∈ Finset.range n, scaleScore z.2.1 z.2.2 (u i) = 0 := by
  let v : ScoreSpace := WithLp.toLp 2 ![0, 1, 0, 0]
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
    have hmove : move z (c • v) ∈ domain ∩ holds m none a b := by
      have hpos := mul_pos hz.1.1 (exp_pos c)
      simpa [move, v, domain, holds, allowed, hz.1.1, hpos] using hz
    have h := isMaxOn_iff.mp hm _ hmove
    rw [hsum, hsum, hc.2, h0, EReal.coe_le_coe_iff] at h
    simpa only [zero_smul] using h
  have h := hmax.hasDerivAt_eq_zero (sample_deriv hz.1.1 hi v)
  rw [totalScore, sum_inner] at h
  rw [← Fin.sum_univ_eq_sum_range]
  simpa [vector_inner, fullScore, projection, v, U] using h

local notation "A" => FKMLFractionalDensity.score

private theorem scale_oriented (d : Bool) (z : Chart) (p : ℝ) :
    let x := orient d z
    A x.2.1 x.2.2 (mark d p) + score x.2.1 x.2.2 (mark d p) 0 =
      scaleScore z.2.1 z.2.2 p := by
  have he (t r u : ℝ) : A t r u + score t r u 0 = scaleScore t r u := by
    rw [shift_eq]
    simp [score, neg_div]
  dsimp only
  rw [he]
  cases d
  · rfl
  simp [orient, mark, scaleScore, quantile, locationScore]
  ring

variable {Q : ℕ → Ω → Chart}

/-- The outward shift is the relative scale error when only scale varies.
The fitted log-scale score splits into the outward and central scores. -/
theorem held_scale_equation_wide (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) 1)
    (hf : HeldFit s hq q.1.1 none (some q.2.1) (some q.2.2) Q) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      let x := orient d q
      let v := fun i ↦ mark d (fittedProb (Q n w) (physical q (s.obs i w)))
      let h := shift x (orient d (Q n w))
      (∑ i ∈ Finset.range n, (A x.2.1 x.2.2 (v i) + score x.2.1 x.2.2 (v i) 0)) = 0 ∧
      1 + h = (Q n w).1.2 / q.1.2 ∧
      ∀ i < n, v i ∈ Ioo (0 : ℝ) 1 ∧
        gap x.2.1 x.2.2 ((fromSide s d).obs i w) + h = (1 + h) * gap x.2.1 x.2.2 (v i) := by
  let x := orient d q
  have ht0 : 0 < x.2.1 := by unfold x; linarith [ht.1]
  have hr1 : x.2.2 < 1 := by unfold x; linarith [hr.2]
  have h₁ : q.2.1 < 1 ∧ q.2.2 < 1 := by
    cases d
    · exact ⟨ht.2, hr1⟩
    exact ⟨hr1, ht.2⟩
  filter_upwards [hf, sample_interior s] with w hw hi
  filter_upwards [hw] with n hz
  let z := orient d (Q n w)
  let u := fun i ↦ fittedProb (Q n w) (physical q (s.obs i w))
  have ha : (Q n w).2.1 = q.2.1 := hz.1.2.2.1
  have hb : (Q n w).2.2 = q.2.2 := hz.1.2.2.2
  have hm : (Q n w).1.1 = q.1.1 := hz.1.2.1.1
  have hez : z.2 = x.2 := by cases d <;> simp [x, z, orient, ha, hb, Prod.ext_iff]
  have hmz : z.1.1 = x.1.1 := by cases d <;> simp [x, z, orient, hm]
  have htz : 0 < z.2.1 := by rw [hez]; exact ht0
  have hscale (y : Chart) : (orient d y).1.2 = y.1.2 := by cases d <;> rfl
  have hratio : unit z / unit x = (Q n w).1.2 / q.1.2 := by
    rw [unit, unit, hez, div_div_div_cancel_right₀ ht0.ne', hscale q, hscale (Q n w)]
  have hshift : 1 + shift x z = unit z / unit x := by
    have hp : 0 < unit x := div_pos (orient_domain d hq).1 ht0
    change 1 + ((x.1.1 - unit x) - (z.1.1 - unit z)) / unit x = _
    rw [hmz]
    field_simp
    ring
  have htrue (i : ℕ) (_ : i < n) : 0 < density ((observed s hq).obs i w) q := by
    change 0 < density (physical q (s.obs i w)) q
    rw [density_on hq (hi i)]
    exact weight_pos hq (hi i)
  have h := isMaxOn_iff.mp hz.2 q ⟨hq, by simp [holds, allowed]⟩
  rw [total_real _ _ _ _ htrue] at h
  have hp := total_positive (observed s hq) n w hz.1.1
    (ne_bot_of_gt (lt_of_lt_of_le (EReal.bot_lt_coe _) h))
  have hv : ∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧
      physical (Q n w) (u i) = (observed s hq).obs i w :=
    fun i hil ↦ fitted_spec (ha.trans_lt h₁.1) (hb.trans_lt h₁.2) (hp i hil)
  refine ⟨?_, hshift.trans hratio, fun i hil ↦ ⟨mark_mem d (hv i hil).1, ?_⟩⟩
  · apply Eq.trans _ (held_scale_stationary (observed s hq) hz.1 hz.2 hv)
    refine Finset.sum_congr rfl fun i _ ↦ ?_
    have he := scale_oriented d (Q n w) (u i)
    change A z.2.1 z.2.2 _ + score z.2.1 z.2.2 _ 0 = _ at he
    rw [hez] at he
    exact he
  have hph : physical z (mark d (u i)) = physical x (mark d (s.obs i w)) := by
    unfold x z
    rw [orient_physical, orient_physical, (hv i hil).2]
    rfl
  rw [fromSide_obs s d hi, fit_gap (orient_domain d hq) ht0 htz hph, hez, hshift,
    div_mul_eq_mul_div]

theorem held_scale_equation_closed (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hf : HeldFit s hq q.1.1 none (some q.2.1) (some q.2.2) Q) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      let x := orient d q
      let v := fun i ↦ mark d (fittedProb (Q n w) (physical q (s.obs i w)))
      let h := shift x (orient d (Q n w))
      (∑ i ∈ Finset.range n, (A x.2.1 x.2.2 (v i) + score x.2.1 x.2.2 (v i) 0)) = 0 ∧
      1 + h = (Q n w).1.2 / q.1.2 ∧
      ∀ i < n, v i ∈ Ioo (0 : ℝ) 1 ∧
        gap x.2.1 x.2.2 ((fromSide s d).obs i w) + h = (1 + h) * gap x.2.1 x.2.2 (v i) :=
  held_scale_equation_wide s d hq ht ⟨hr.1, by linarith [hr.2]⟩ hf

theorem held_scale_equation (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hf : HeldFit s hq q.1.1 none (some q.2.1) (some q.2.2) Q) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      let x := orient d q
      let v := fun i ↦ mark d (fittedProb (Q n w) (physical q (s.obs i w)))
      let h := shift x (orient d (Q n w))
      (∑ i ∈ Finset.range n, (A x.2.1 x.2.2 (v i) + score x.2.1 x.2.2 (v i) 0)) = 0 ∧
      1 + h = (Q n w).1.2 / q.1.2 ∧
      ∀ i < n, v i ∈ Ioo (0 : ℝ) 1 ∧
        gap x.2.1 x.2.2 ((fromSide s d).obs i w) + h = (1 + h) * gap x.2.1 x.2.2 (v i) :=
  held_scale_equation_closed s d hq ⟨ht.1.le, ht.2⟩ hr hf

end Asymptotics.FKMLMixed
