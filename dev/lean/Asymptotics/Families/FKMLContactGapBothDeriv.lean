module

public import Asymptotics.Families.FKMLContactGapBothFit
public import Asymptotics.Families.FKMLContactLeftSpanDeriv
import all Asymptotics.Families.FKMLContactLeftSpanDeriv
import all Asymptotics.Families.FKMLJointDerivative
import Mathlib.Analysis.Calculus.Deriv.Prod
import Mathlib.Tactic

set_option linter.style.header false

/-! # Shape derivatives with one held coordinate and both endpoints fixed, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Threshold
namespace Asymptotics.FKMLContact

variable {a b l d t H e σ x : ℝ}

private theorem chart_log (ha : 0 < a) (hb : 0 < b) (hd : x-e ∈ Ioo 0 l) :
    let r := l/(1/a+1/b)
    log (density x ((e+r/a,r),a,b)) = endpointLog a b l (x-e) 0 := by
  intro r
  let y := b*(l+e-1)-1
  have hl : 1+(1+y)/b-e = l := by unfold y; field_simp; ring
  have hs : spanScale b e y a = r := by
    unfold spanScale y r
    field_simp
    ring
  have hh := span_log ha hb (show x-e ∈ Ioo 0 (1+(1+y)/b-e) by rwa [hl])
  simp only [spanChart,hl,hs] at hh
  exact hh

theorem both_log (ht : 0 < t) (ha : 0 < a) (hs : 0 < σ) (hb : 0 < farShape t e H a σ)
    (hd : x-e ∈ Ioo 0 (1+(1+H)/t-e)) :
    log (density x (bothChart t e H a σ)) =
      endpointLog a (farShape t e H a σ) (1+(1+H)/t-e) (x-e) 0 := by
  have he : (1+(1+H)/t-e)/(1/a+1/farShape t e H a σ) = σ := by
    rw [div_eq_iff (by positivity),farShape,div_div_eq_mul_div]
    field_simp
    ring
  have h := chart_log ha hb hd
  simp only [he] at h
  exact h

theorem endpoint_differentiable (ha : 0 < a) (hb : 0 < b) (hd : d ∈ Ioo 0 l) :
    DifferentiableAt ℝ (fun z : ℝ × ℝ ↦ endpointLog z.1 z.2 l d 0) (a,b) := by
  have hl := hd.1.trans hd.2
  let r := fun z : ℝ × ℝ ↦ l/(1/z.1+1/z.2)
  let μ := fun z : ℝ × ℝ ↦ r z/z.1
  let q : Chart := ((μ (a,b),r (a,b)),a,b)
  have hs : 0 < r (a,b) := by simp only [r]; positivity
  obtain ⟨hp,hg⟩ := FKMLJoint.trial_eq ha hb hl hd
  let p := FKMLJoint.trialProb l d a b
  have he : physical q p = d := by
    have hx : l*gap a b p/(1+a/b) = d := by unfold p; rw [hg]; field_simp
    apply Eq.trans _ hx
    simp only [q,μ,r,physical,tail,gap,FKMLWindows.opposite,ha.ne',hb.ne',↓reduceIte]
    field_simp
    ring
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
  have h := (logAt_analytic (q:=q) hs hp).differentiableAt
  rw [← h0] at h
  apply (h.comp (a,b) hf).congr_of_eventuallyEq
  filter_upwards [prod_mem_nhds (lt_mem_nhds ha) (lt_mem_nhds hb)] with z hz
  have hx : 0 < z.1 := hz.1
  have hy : 0 < z.2 := hz.2
  have hw : 0 < r z := by unfold r; positivity
  have he' := chart_log hx hy (show d-0 ∈ Ioo 0 l by simpa)
  rw [Function.comp_apply,logAt,he]
  simp only [zero_add,sub_zero] at he'
  rw [← he']
  simp [move,f,q,i,j,k,m,exp_log (div_pos hw hs),mul_div_cancel₀ _ hs.ne']
  simp [μ,r]

theorem endpoint_curve {B : ℝ → ℝ} {v : ℝ}
    (ha : 0 < a) (hb : 0 < B a) (hd : d ∈ Ioo 0 l) (hB : HasDerivAt B v a) :
    let z := FKMLJoint.score a (B a) (FKMLJoint.trialProb l d a (B a))
    HasDerivAt (fun y ↦ endpointLog y (B y) l d 0) (z.1+v*z.2) a := by
  intro z
  have h := (endpoint_differentiable ha hb hd).hasFDerivAt
  have h₁ := h.comp_hasDerivAt_of_eq a (HasDerivAt.prodMk (hasDerivAt_id' a) hB) rfl
  have h₂ := h.comp_hasDerivAt_of_eq 0 (HasDerivAt.prodMk ((hasDerivAt_id' (0:ℝ)).const_add a)
    (((hasDerivAt_id' (0:ℝ)).mul_const v).const_add (B a))) (by simp)
  obtain ⟨hp,hg⟩ := FKMLJoint.trial_eq ha hb (hd.1.trans hd.2) hd
  have h₃ := FKMLJoint.log_deriv ha hb (hd.1.trans hd.2) hd hp hg (1,v)
  simp only [Function.comp_def,one_mul,mul_one,FKMLJoint.project] at h₂ h₃
  rw [h₂.unique h₃] at h₁
  exact h₁

def heldScale (L : Bool) (e a : ℝ) := if L then 1 else a*(1-e)

def heldSlope (L : Bool) (a b : ℝ) := if L then -b^2/a^2 else b/a

theorem held_deriv (L : Bool) (ha : 0 < a)
    (hb : 0 < farShape t e H a (heldScale L e a)) :
    HasDerivAt (fun y ↦ farShape t e H y (heldScale L e y))
      (heldSlope L a (farShape t e H a (heldScale L e a))) a := by
  have hne : 1+H-t*(e+heldScale L e a/a-1) ≠ 0 := by
    intro h
    simp [farShape,h] at hb
  have hs : HasDerivAt (heldScale L e) (if L then 0 else 1-e) a := by
    cases L
    · simpa [heldScale] using! (hasDerivAt_id' a).mul_const (1-e)
    exact hasDerivAt_const a 1
  have hd := (((hs.div (hasDerivAt_id' a) ha.ne').const_add e).sub_const 1).const_mul t
  have h := (hs.const_mul t).div (hd.const_sub (1+H)) hne
  convert h using 1 <;> try rfl
  cases L <;> simp only [heldSlope,farShape,heldScale,Pi.div_apply,Bool.false_eq_true,
    ↓reduceIte,mul_div_cancel_left₀ _ ha.ne',add_sub_cancel,sub_self,mul_zero,sub_zero] at hne ⊢ <;>
    field_simp <;> ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} (s : IIDSample P unitLaw)
    {n : ℕ} {w : Ω}

def bothGradient (L : Bool) (t : ℝ) (n : ℕ) (w : Ω) (H a : ℝ) :=
  let e := fixedEdge s t n w
  let b := farShape t e H a (heldScale L e a)
  ∑ j ∈ Finset.range n,
    let z := FKMLJoint.score a b (FKMLJoint.trialProb
      (1+(1+H)/t-e) (gap 1 t (s.obs j w)-e) a b)
    z.1+heldSlope L a b*z.2

theorem both_total_deriv (L : Bool) (ht : 0 < t) (hn : 0 < n)
    (hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1) (hH : openAt s t n w H) (ha : 0 < a)
    (hs : 0 < heldScale L (fixedEdge s t n w) a)
    (hb : 0 < farShape t (fixedEdge s t n w) H a (heldScale L (fixedEdge s t n w) a)) :
    HasDerivAt (fun y ↦ bothTotal s t n w y (heldScale L (fixedEdge s t n w) y) H)
      (bothGradient s L t n w H a) a := by
  let e := fixedEdge s t n w
  have hc : ContinuousAt (heldScale L e) a := by
    cases L <;> unfold heldScale <;> simp only [Bool.false_eq_true,↓reduceIte] <;> fun_prop
  have h := held_deriv L ha hb
  unfold bothTotal realTotal bothGradient
  apply HasDerivAt.fun_sum
  intro j hj
  obtain ⟨hh,hd⟩ := span_data s ht hn hp hH hj
  rw [hh]
  apply (endpoint_curve ha hb hd h).congr_of_eventuallyEq
  filter_upwards [lt_mem_nhds ha,hc.eventually (lt_mem_nhds hs),
    h.continuousAt.eventually (lt_mem_nhds hb)] with y hy hs' hb'
  exact both_log ht hy hs' hb' hd

end Asymptotics.FKMLContact
