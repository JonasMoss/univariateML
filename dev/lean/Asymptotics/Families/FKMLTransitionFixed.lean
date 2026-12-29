module

public import Asymptotics.Families.FKMLTransitionJoint
import all Asymptotics.Families.FKMLMixedStationary
import all Asymptotics.Families.FKMLMixedScale
import Mathlib.Tactic

set_option linter.style.header false

/-! # Global location-scale law with critical and fractional endpoints, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLMixed Asymptotics.Face
open Asymptotics.FKMLGlobal Asymptotics.FKMLRegular Asymptotics.Endpoint
namespace Asymptotics.FKMLTransition


variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {q : Chart} {Q : ℕ → Ω → Chart}

/-- Outward endpoint displacement in the true gap units. -/
def move (d : Bool) (q : Chart) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  shift (orient d q) (orient d (Q n w))

private theorem ratio_bound {a b x y z : ℝ} (ha : 0 < a) (hb : 0 < b)
    (he : (a+b)*z = a*x+b*y) : |z| ≤ |x|+|y| := by
  apply le_of_mul_le_mul_left _ (add_pos ha hb)
  rw [← abs_of_pos (add_pos ha hb),← abs_mul,he,abs_of_pos (add_pos ha hb)]
  apply (abs_add_le _ _).trans
  rw [abs_mul,abs_mul,abs_of_pos ha,abs_of_pos hb]
  nlinarith [mul_nonneg ha.le (abs_nonneg y),mul_nonneg hb.le (abs_nonneg x)]

omit [MeasurableSpace Ω] in
private theorem move_zero (d : Bool) (ht : 0 < (orient d q).2.1) {w : Ω}
    (h : Tendsto (fun n ↦ Q n w) atTop (𝓝 q)) :
    Tendsto (fun n ↦ move d q Q n w) atTop (𝓝 0) := by
  have ho : Continuous (orient d) := by
    cases d <;> unfold orient <;> simp only [Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  let x := orient d q
  have ht0 : 0 < x.2.1 := ht
  have hc : ContinuousAt (shift x) x := by unfold shift lower; fun_prop (disch := positivity)
  have hl := hc.tendsto.comp ((ho.tendsto q).comp h)
  rw [show shift x x = 0 by simp [shift]] at hl
  exact hl

private theorem equation (s v : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Range) (hr : (orient d q).2.2 ∈ Range)
    (hv : ∀ᵐ w ∂P, ∀ i, v.obs i w = mark d (s.obs i w))
    (hf : GlobalFit s hq none (some q.2.1) (some q.2.2) Q) :
    Equation v (orient d q).2.1 (orient d q).2.2 (move d q Q) (move (!d) q Q) := by
  let x := orient d q
  have hk : q ∈ FKMLGlobal.holds none none (some q.2.1) (some q.2.2) :=
    by simp [FKMLGlobal.holds,allowed]
  have h1 : q.2.1 < 1 ∧ q.2.2 < 1 := by
    cases d
    · exact ⟨ht.2,hr.2⟩
    exact ⟨hr.2,ht.2⟩
  have ht0 := pos ht
  have hr0 := pos hr
  have hs : (orient (!d) q).2.1 = (orient d q).2.2 := by cases d <;> rfl
  filter_upwards [Strong.held_mle hq (observed s hq),hf,
    global_stationary s hq h1.1 h1.2 hk hf,hv] with w hw hfit hstat hp
  have hl := (hw _ _ _ _ hk).2 (fun n ↦ Q n w) hfit
  refine ⟨move_zero d ht0 hl,move_zero (!d) (hs.symm ▸ hr0) hl,?_⟩
  filter_upwards [hstat,hfit] with n hn hz
  let z := orient d (Q n w)
  let u := fun i ↦ fittedProb (Q n w) (physical q (s.obs i w))
  have ha : (Q n w).2.1 = q.2.1 := hz.1.2.2.1
  have hb : (Q n w).2.2 = q.2.2 := hz.1.2.2.2
  have he : z.2 = x.2 := by cases d <;> simp [z,x,orient,ha,hb,Prod.ext_iff]
  have htz : 0 < z.2.1 := by rw [he]; exact ht0
  refine ⟨(Q n w).1.2/q.1.2,div_pos hz.1.1.1 hq.1,ratio_bound hr0 ht0 ?_,
    fun i ↦ mark d (u i),?_,?_⟩
  · have hσ := hq.1
    cases d <;> simp [move,orient,shift,lower,unit,ha,hb] at ht0 hr0 ⊢ <;> field_simp <;> ring
  · have h := gap_equations (observed s hq) (u := u) d htz hz.1 hz.2 hn.1
    dsimp only at h
    rw [show (orient d (Q n w)).2 = (orient d q).2 from he] at h
    have e (p : ℝ) : endpointScore x.2.1 x.2.2 p =
        (1+x.2.1/x.2.2)*FKMLFractionalDensity.score x.2.1 x.2.2 p +
        FKMLMixed.score x.2.1 x.2.2 p 0 := by
      rw [scale_gap ht0,endpointScore]; ring
    change (∑ i ∈ Finset.range n, endpoint x.2.1 x.2.2 (mark d (u i))) = 0
    simp only [endpoint,e,← Finset.sum_div,Finset.sum_add_distrib,← Finset.mul_sum]
    rw [h.1,h.2,mul_zero,add_zero,zero_div]
  intro i hi
  have heq : physical z (mark d (u i)) = physical x (mark d (s.obs i w)) := by
    unfold z x u
    rw [orient_physical,orient_physical,(hn.1 i hi).2]
  have hu : unit z / unit x = (Q n w).1.2/q.1.2 := by
    rw [unit,unit,he,div_div_div_cancel_right₀ ht0.ne']
    cases d <;> rfl
  refine ⟨mark_mem d (hn.1 i hi).1,?_⟩
  change gap x.2.1 x.2.2 (v.obs i w) + shift x z = _ * gap x.2.1 x.2.2 _
  rw [hp,fit_gap (orient_domain d hq) ht0 htz heq,he,← hu,div_mul_eq_mul_div]

/-- Both shapes held, location and scale free. Read the critical end first. -/
theorem fixed_limit (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (hc : (orient d q).2.1 = 1/2) (ht : (orient d q).2.2 ∈ Ioo (1/2:ℝ) 1)
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : GlobalFit s hq none (some q.2.1) (some q.2.2) Q) :
    TendstoInDistribution (fun n w ↦ (criticalRate n * move d q Q n w,
      scaled (orient d q).2.2 (move (!d) q Q) n w))
      atTop (fun z : Input ↦ (z.2.1,poissonRoot (1/(orient d q).2.2) z.1))
      (fun _ ↦ P) (experiment (orient d q).2.2) := by
  have hmeas (b : Bool) (n : ℕ) : AEMeasurable (move b q Q n) P := by
    unfold move
    cases b <;> simp only [shift,lower,unit,orient,Bool.false_eq_true,↓reduceIte] <;> fun_prop
  have hcr : (orient d q).2.1 ∈ Range := hc.symm ▸ FKMLDouble.half_closed
  have htr : (orient d q).2.2 ∈ Range := ⟨ht.1.le,ht.2⟩
  have ha : (orient (!d) q).2.1 = (orient d q).2.2 := by cases d <;> rfl
  have hb : (orient (!d) q).2.2 = (orient d q).2.1 := by cases d <;> rfl
  let v := fromSide s d
  refine joint_endpoints v ht ?_ ?_ (hmeas d) (hmeas (!d))
  · apply control_of_equation _ _ FKMLDouble.half_closed htr (Eventually.of_forall fun _ _ ↦ rfl)
    have he := equation s (orientedLeft v) d hq hcr htr (by
      filter_upwards [sample_interior s,sample_interior v] with w hw hv i
      exact (fromSide_obs v false hv i).trans (fromSide_obs s d hw i)) hf
    rw [hc] at he
    exact he
  apply control_of_equation _ _ htr FKMLDouble.half_closed (Eventually.of_forall fun _ _ ↦ rfl)
  have he := equation s (orientedRight v) (!d) hq (ha.symm ▸ htr) (hb.symm ▸ hcr) (by
    filter_upwards [sample_interior s,sample_interior v] with w hw hv i
    refine (fromSide_obs v true hv i).trans ?_
    unfold v
    rw [fromSide_obs s d hw]
    cases d <;> simp [mark]) hf
  rw [ha,hb,hc,Bool.not_not] at he
  exact he

end Asymptotics.FKMLTransition
