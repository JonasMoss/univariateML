module

public import Asymptotics.Families.FKMLContactGapBothDeriv
public import Asymptotics.Families.FKMLContactFreeHessian
import all Asymptotics.Families.FKMLContactLeftSpanDeriv
import all Asymptotics.Families.FKMLJointDerivative
import Mathlib.Analysis.Calculus.Deriv.Prod
import Mathlib.Tactic

set_option linter.style.header false

/-! # Curvature along the held-coordinate FKML shape paths, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Threshold
namespace Asymptotics.FKMLContact

variable {a b l d t H e σ x : ℝ}


open Asymptotics.FKMLJoint

theorem trial_differentiable (ha : 0 < a) (hb : 0 < b) (hd : d ∈ Ioo 0 l) :
    DifferentiableAt ℝ (fun z : Pair ↦ trialProb l d z.1 z.2) (a,b) := by
  have hl := hd.1.trans hd.2
  let r := fun z : Pair ↦ l/(1/z.1+1/z.2)
  let μ := fun z : Pair ↦ r z/z.1
  let Q := fun z : Pair ↦ ((μ z,r z),z)
  have hp (z : Pair) (hx : 0 < z.1) (hy : 0 < z.2) :
      physical (Q z) (trialProb l d z.1 z.2) = d := by
    have hg := (trial_eq hx hy hl hd).2
    have hh : l*gap z.1 z.2 (trialProb l d z.1 z.2)/(1+z.1/z.2) = d := by rw [hg]; field_simp
    apply Eq.trans _ hh
    simp only [Q,μ,r,physical,tail,gap,FKMLWindows.opposite,hx.ne',hy.ne',↓reduceIte]
    field_simp
    ring
  let q : Chart := Q (a,b)
  have hs : 0 < r (a,b) := by simp only [r]; positivity
  obtain ⟨G,hG,_,hg⟩ := local_inverse (q:=q) hs (trial_eq ha hb hl hd).1
  let i : ScoreSpace := WithLp.toLp 2 ![1,0,0,0]
  let j : ScoreSpace := WithLp.toLp 2 ![0,1,0,0]
  let k : ScoreSpace := WithLp.toLp 2 ![0,0,1,0]
  let m : ScoreSpace := WithLp.toLp 2 ![0,0,0,1]
  let f := fun z : ℝ × ℝ ↦ ((μ z-μ (a,b))/r (a,b)) • i + log (r z/r (a,b)) • j +
    (z.1-a) • k + (z.2-b) • m
  have hr : DifferentiableAt ℝ r (a,b) := by
    unfold r
    fun_prop (disch := simp only; positivity)
  have hμ : DifferentiableAt ℝ μ (a,b) := by
    unfold μ
    fun_prop (disch := exact ha.ne')
  have hf : DifferentiableAt ℝ f (a,b) := by
    unfold f
    fun_prop (disch := exact (div_pos hs hs).ne')
  have h0 : f (a,b) = 0 := by simp [f,hs.ne']

  have ht : Tendsto f (𝓝 (a,b)) (𝓝 0) := h0 ▸ hf.continuousAt
  rw [← h0] at hG
  apply (hG.differentiableAt.comp (a,b) hf).congr_of_eventuallyEq
  filter_upwards [prod_mem_nhds (lt_mem_nhds ha) (lt_mem_nhds hb),ht.eventually hg] with z hz hu
  have hx : 0 < z.1 := hz.1
  have hy : 0 < z.2 := hz.2
  have hw : 0 < r z := by unfold r; positivity
  have hm : move q (f z) = Q z := by
    simp [move,q,Q,f,i,j,k,m,exp_log (div_pos hw hs),mul_div_cancel₀ _ hs.ne']
  have hmono : StrictMonoOn (physical (Q z)) (Ioo 0 1) := by
    apply strictMonoOn_of_deriv_pos (convex_Ioo _ _)
    · exact fun u hu ↦ (physical_deriv (Q z) hu).continuousAt.continuousWithinAt
    intro u hu
    have hv := interior_subset hu
    rw [(physical_deriv (Q z) hv).deriv]
    exact mul_pos hw (slopeQ_pos _ _ hv)
  have he := hu.2
  rw [hm,show physical q _ = d from hp _ ha hb] at he
  exact hmono.injOn (trial_eq hx hy hl hd).1 hu.1 ((hp _ hx hy).trans he.symm)

theorem trial_curve {B : ℝ → ℝ} {v : ℝ}
    (ha : 0 < a) (hb : 0 < B a) (hd : d ∈ Ioo 0 l) (hB : HasDerivAt B v a) :
    HasDerivAt (fun y ↦ score y (B y) (trialProb l d y (B y)))
      (FKMLJoint.H a (B a) (trialProb l d a (B a)) (1,v)) a := by
  have h := (trial_differentiable ha hb hd).hasFDerivAt
  have h₁ := h.comp_hasDerivAt_of_eq a (HasDerivAt.prodMk (hasDerivAt_id' a) hB) rfl
  have h₂ := h.comp_hasDerivAt_of_eq 0 (HasDerivAt.prodMk ((hasDerivAt_id' (0:ℝ)).const_add a)
    (((hasDerivAt_id' (0:ℝ)).mul_const v).const_add (B a))) (by simp)
  obtain ⟨hp,hg⟩ := trial_eq ha hb (hd.1.trans hd.2) hd
  have h₃ := trialProb_deriv ha hb (hd.1.trans hd.2) hd hp hg (1,v)
  simp only [Function.comp_def,one_mul,mul_one] at h₂ h₃
  rw [h₂.unique h₃] at h₁
  have hu := HasDerivAt.prodMk (HasDerivAt.prodMk (hasDerivAt_id' a) hB) h₁
  exact ((raw_smooth ha hb hp).differentiableAt one_ne_zero).hasFDerivAt.comp_hasDerivAt_of_eq
    a hu rfl

def heldSecond (L : Bool) (a b : ℝ) :=
  if L then 2*b^3/a^4+2*b^2/a^3 else 0

theorem heldSlope_deriv (L : Bool) {B : ℝ → ℝ} (ha : 0 < a)
    (hB : HasDerivAt B (heldSlope L a (B a)) a) :
    HasDerivAt (fun y ↦ heldSlope L y (B y)) (heldSecond L a (B a)) a := by
  cases L
  · convert hB.div (hasDerivAt_id' a) ha.ne' using 1 <;> try rfl
    simp [heldSlope,heldSecond,ha.ne']
  · convert (hB.pow 2).neg.div ((hasDerivAt_id' a).pow 2) (pow_ne_zero _ ha.ne') using 1 <;> try rfl
    simp [heldSlope,heldSecond]
    field_simp

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} (s : IIDSample P unitLaw)
    {n : ℕ} {w : Ω}

theorem both_gradient_deriv (L : Bool) (ht : 0 < t) (hn : 0 < n)
    (hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1) (hH : openAt s t n w H) (ha : 0 < a)
    (hb : 0 < farShape t (fixedEdge s t n w) H a (heldScale L (fixedEdge s t n w) a)) :
    let e := fixedEdge s t n w
    let b := farShape t e H a (heldScale L e a)
    let v := heldSlope L a b
    let u := fun j ↦ trialProb (1+(1+H)/t-e) (gap 1 t (s.obs j w)-e) a b
    HasDerivAt (bothGradient s L t n w H)
      (∑ j ∈ Finset.range n,
        let h := FKMLJoint.H a b (u j) (1,v)
        h.1+(heldSecond L a b*(score a b (u j)).2+v*h.2)) a := by
  intro e b v u
  have h := held_deriv L ha hb
  have hv := heldSlope_deriv L ha h
  unfold bothGradient
  apply HasDerivAt.fun_sum
  intro j hj
  have hd := (span_data s ht hn hp hH hj).2
  have hs := trial_curve ha hb hd h
  have h₁ := (ContinuousLinearMap.fst ℝ ℝ ℝ).hasFDerivAt.comp_hasDerivAt a hs
  have h₂ := (ContinuousLinearMap.snd ℝ ℝ ℝ).hasFDerivAt.comp_hasDerivAt a hs
  exact h₁.add (hv.mul h₂)

theorem both_gradient_cont (L : Bool) (ht : 0 < t) (hn : 0 < n)
    (hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1) (hH : openAt s t n w H) (ha : 0 < a)
    (hb : 0 < farShape t (fixedEdge s t n w) H a (heldScale L (fixedEdge s t n w) a)) :
    ContinuousAt (bothGradient s L t n w H) a :=
  (both_gradient_deriv s L ht hn hp hH ha hb).continuousAt

end Asymptotics.FKMLContact
