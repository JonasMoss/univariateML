module

public import Asymptotics.Families.FKMLTransitionTransfer
import all Asymptotics.Families.FKMLMixedStationary
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global location-only and scale-only FKML limits

Issue #142. For unequal shapes in [1/2,1), the larger shape sets the
rate. Use its outward endpoint displacement as the common coordinate.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLMixed Asymptotics.Face
open Asymptotics.FKMLGlobal Asymptotics.FKMLRegular Asymptotics.Endpoint
namespace Asymptotics.FKMLTransition

attribute [local instance] poissonLaw_probability

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {q : Chart} {Q : ℕ → Ω → Chart}

private theorem linked (s : IIDSample P unitLaw) (d loc : Bool)
    (ht : (orient d q).2.1 ∈ Ioo (1/2:ℝ) 1)
    (hr : (orient d q).2.2 ∈ Range) (hlt : (orient d q).2.2 < (orient d q).2.1)
    {H : ℕ → Ω → ℝ}
    (hf : ∀ᵐ w ∂P, ∀ᶠ n in atTop, Stationary loc (orient d q).2.1 (orient d q).2.2
      (fun i ↦ (fromSide s d).obs i w) n (H n w))
    (hl : ∀ᵐ w ∂P, Tendsto (fun n ↦ H n w) atTop (𝓝 0))
    (hm : ∀ n : ℕ, AEMeasurable (fun w ↦ (n:ℝ)^(orient d q).2.1 * H n w) P) :
    TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)^(orient d q).2.1 * H n w) atTop
      (poissonRoot (1/(orient d q).2.1)) (fun _ ↦ P) (poissonLaw (1/(orient d q).2.1)) := by
  refine transfer_link (fromSide s d) (fromSide s (!d)) (gaps s d q) loc ht hr hlt
    ?_ ?_ ?_ hf hl hm
  · intro j w
    cases d
    · exact rev (inside_mem _)
    exact inside_mem _
  · intro j w
    cases d
    · rfl
    exact (sub_sub_cancel 1 (inside (s.obs j w))).symm
  filter_upwards [sample_interior s] with w hw j
  rw [gaps_obs s d hw, fromSide_obs s d hw]

/-- Relative scale error for any measurable eventual global scale maximizer. -/
theorem scale_limit (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1/2:ℝ) 1)
    (hr : (orient d q).2.2 ∈ Range) (hlt : (orient d q).2.2 < (orient d q).2.1)
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : HeldFit s hq q.1.1 none (some q.2.1) (some q.2.2) Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)^(orient d q).2.1 *
      ((Q n w).1.2 / q.1.2 - 1)) atTop (poissonRoot (1/(orient d q).2.1))
      (fun _ ↦ P) (poissonLaw (1/(orient d q).2.1)) := by
  have ht' : (orient d q).2.1 ∈ Range := ⟨ht.1.le,ht.2⟩
  refine linked s d false ht hr hlt (H := fun n w ↦ (Q n w).1.2 / q.1.2 - 1) ?_ ?_ ?_
  · filter_upwards [held_scale_equation_wide s d hq ht' ⟨(dom hr).1,hr.2⟩ hf] with w hw
    filter_upwards [hw] with n hn
    let x := orient d q
    let v := fun i ↦ mark d (fittedProb (Q n w) (physical q (s.obs i w)))
    have hs : (Q n w).1.2 / q.1.2 - 1 = shift x (orient d (Q n w)) := by
      rw [← hn.2.1,add_sub_cancel_left]
    rw [hs]
    refine ⟨v,?_,hn.2.2⟩
    apply Eq.trans _ hn.1
    refine Finset.sum_congr rfl fun i _ ↦ ?_
    rw [scale_gap (pos ht')]
    simp only [actual,load,Bool.false_eq_true,↓reduceIte]
    ring
  · filter_upwards [Strong.held_mle hq (observed s hq),hf] with w hw hfit
    have hk : q ∈ FKMLGlobal.holds (some q.1.1) none (some q.2.1) (some q.2.2) :=
      by simp [FKMLGlobal.holds,allowed]
    have h := (hw _ _ _ _ hk).2 (fun n ↦ Q n w) hfit
    simpa only [div_self hq.1.ne',sub_self] using (h.fst_nhds.snd_nhds.div_const q.1.2).sub_const 1
  intro n
  fun_prop

/-- Location error in outward units of the faster endpoint. The sign
is positive for a right fractional end and negative for a left one. -/
theorem location_limit (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1/2:ℝ) 1)
    (hr : (orient d q).2.2 ∈ Range) (hlt : (orient d q).2.2 < (orient d q).2.1)
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : GlobalFit s hq (some q.1.2) (some q.2.1) (some q.2.2) Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)^(orient d q).2.1 *
      ((if d then (Q n w).1.1-q.1.1 else q.1.1-(Q n w).1.1) / (q.1.2/(orient d q).2.1)))
      atTop (poissonRoot (1/(orient d q).2.1))
      (fun _ ↦ P) (poissonLaw (1/(orient d q).2.1)) := by
  let x := orient d q
  let H := fun n w ↦ (if d then (Q n w).1.1-q.1.1 else q.1.1-(Q n w).1.1) / (q.1.2/x.2.1)
  have hk : q ∈ FKMLGlobal.holds none (some q.1.2) (some q.2.1) (some q.2.2) :=
    by simp [FKMLGlobal.holds,allowed]
  have h1 : q.2.1 < 1 ∧ q.2.2 < 1 := by
    cases d
    · exact ⟨ht.2,hr.2⟩
    exact ⟨hr.2,ht.2⟩
  refine linked s d true ht hr hlt (H := H) ?_ ?_ ?_
  · filter_upwards [global_stationary s hq h1.1 h1.2 hk hf,hf,sample_interior s]
      with w hw hfit hp
    filter_upwards [hw,hfit] with n hn hz
    let z := orient d (Q n w)
    let v := fun i ↦ fittedProb (Q n w) (physical q (s.obs i w))
    have ha : (Q n w).2.1 = q.2.1 := hz.1.2.2.1
    have hb : (Q n w).2.2 = q.2.2 := hz.1.2.2.2
    have hσ : (Q n w).1.2 = q.1.2 := hz.1.2.1.2
    have he : z.2 = x.2 := by cases d <;> simp [z,x,orient,ha,hb,Prod.ext_iff]
    have hs : unit z = unit x := by cases d <;> simp [z,x,unit,orient,ha,hb,hσ]
    have hh : H n w = shift x z := by
      cases d <;> simp [H,x,z,shift,lower,unit,orient,hσ,ha,hb]; ring
    have ht0 : 0 < x.2.1 := by unfold x; linarith [ht.1]
    refine ⟨fun i ↦ mark d (v i),?_,?_⟩
    · have h := orient_zero (z := Q n w) (u := v) d hn.2
      rw [show (orient d (Q n w)).2 = x.2 from he] at h
      simpa only [actual,load,↓reduceIte,one_mul,sub_zero] using h
    intro i hil
    have heq : physical z (mark d (v i)) = physical x (mark d (s.obs i w)) := by
      unfold z x v
      rw [orient_physical,orient_physical,(hn.1 i hil).2]
    have hu : 0 < unit x := div_pos (orient_domain d hq).1 ht0
    refine ⟨mark_mem d (hn.1 i hil).1,?_⟩
    dsimp only
    rw [fromSide_obs s d hp,hh,fit_gap (orient_domain d hq) ht0 (by rw [he];exact ht0) heq,
      hs,he,mul_div_cancel_left₀ _ hu.ne']
    simp [stretch,x]
  · filter_upwards [Strong.held_mle hq (observed s hq),hf] with w hw hfit
    have h := ((hw _ _ _ _ hk).2 (fun n ↦ Q n w) hfit).fst_nhds.fst_nhds
    cases d
    · simpa [H] using (h.const_sub q.1.1).div_const (q.1.2/x.2.1)
    simpa [H] using (h.sub_const q.1.1).div_const (q.1.2/x.2.1)
  intro n
  cases d <;> simp only [H,Bool.false_eq_true,↓reduceIte] <;> fun_prop

end Asymptotics.FKMLTransition
