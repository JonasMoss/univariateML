module

public import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
public import Mathlib.Analysis.SpecialFunctions.Log.Deriv
public import Mathlib.Analysis.SpecialFunctions.Sqrt
import Mathlib.Tactic
public import Mathlib.Analysis.Calculus.MeanValue

set_option linter.style.header false

@[expose] public section
open Real Filter Topology Set Asymptotics
namespace Asymptotics.NIGContinuationJet

/-- A two-derivative jet on an open neighborhood, enabling differentiation
of genuinely varying log/quotient/square-root factors without assuming
global smoothness beyond that neighborhood. -/
structure Jet (f : ℝ→ℝ) (a b c : ℝ) : Prop where
  value : f 0=a
  first : HasDerivAt f b 0
  second : HasDerivAt (deriv f) c 0
  near : ∀ᶠ s in 𝓝 (0:ℝ), DifferentiableAt ℝ f s

theorem const (a : ℝ) : Jet (fun _ : ℝ ↦ a) a 0 0 := by
  refine ⟨rfl,hasDerivAt_const _ _,?_,Eventually.of_forall fun _ ↦ differentiableAt_const _⟩
  have he : deriv (fun _ : ℝ ↦ a)=fun _ ↦ 0 := funext fun s ↦ (hasDerivAt_const s a).deriv
  rw [he]
  exact hasDerivAt_const _ _

theorem identity : Jet (fun s : ℝ ↦ s) 0 1 0 := by
  refine ⟨rfl,hasDerivAt_id 0,?_,Eventually.of_forall fun _ ↦ differentiableAt_id⟩
  have he : deriv (fun s : ℝ ↦ s)=fun _ ↦ 1 := funext fun s ↦ (hasDerivAt_id s).deriv
  rw [he]
  exact hasDerivAt_const _ _

theorem add {f g : ℝ→ℝ} {a b c d e k : ℝ} (hf : Jet f a b c) (hg : Jet g d e k) :
    Jet (fun s ↦ f s+g s) (a+d) (b+e) (c+k) := by
  refine ⟨by rw [hf.value,hg.value],hf.first.add hg.first,?_,?_⟩
  · apply (hf.second.add hg.second).congr_of_eventuallyEq
    filter_upwards [hf.near,hg.near] with s hs ht
    exact (hs.hasDerivAt.add ht.hasDerivAt).deriv
  · filter_upwards [hf.near,hg.near] with s hs ht
    exact hs.add ht

theorem sub {f g : ℝ→ℝ} {a b c d e k : ℝ} (hf : Jet f a b c) (hg : Jet g d e k) :
    Jet (fun s ↦ f s-g s) (a-d) (b-e) (c-k) := by
  refine ⟨by rw [hf.value,hg.value],hf.first.sub hg.first,?_,?_⟩
  · apply (hf.second.sub hg.second).congr_of_eventuallyEq
    filter_upwards [hf.near,hg.near] with s hs ht
    exact (hs.hasDerivAt.sub ht.hasDerivAt).deriv
  · filter_upwards [hf.near,hg.near] with s hs ht
    exact hs.sub ht

theorem mul {f g : ℝ→ℝ} {a b c d e k : ℝ} (hf : Jet f a b c) (hg : Jet g d e k) :
    Jet (fun s ↦ f s*g s) (a*d) (b*d+a*e) (c*d+2*b*e+a*k) := by
  have hfd := hf.first.deriv
  have hgd := hg.first.deriv
  refine ⟨by rw [hf.value,hg.value],?_,?_,?_⟩
  · convert hf.first.mul hg.first using 1
    rw [hf.value,hg.value]
  · have H := (hf.second.mul hg.first).add (hf.first.mul hg.second)
    have H' : HasDerivAt (fun s ↦ deriv f s*g s+f s*deriv g s) (c*d+2*b*e+a*k) 0 := by
      convert H using 1
      simp only [hf.value,hg.value,hfd,hgd]
      ring
    apply H'.congr_of_eventuallyEq
    filter_upwards [hf.near,hg.near] with s hs ht
    exact (hs.hasDerivAt.mul ht.hasDerivAt).deriv
  · filter_upwards [hf.near,hg.near] with s hs ht
    exact hs.mul ht

theorem inv {f : ℝ→ℝ} {a b c : ℝ} (hf : Jet f a b c) (ha : a≠0) :
    Jet (fun s ↦ (f s)⁻¹) a⁻¹ (-b/a^2) (2*b^2/a^3-c/a^2) := by
  have hf0 : f 0≠0 := by rw [hf.value]; exact ha
  have hnear : ∀ᶠ s in 𝓝 (0:ℝ), f s≠0 := hf.first.continuousAt.eventually_ne hf0
  have hD := hf.first.inv hf0
  refine ⟨by rw [hf.value],?_,?_,?_⟩
  · convert hD using 1
    rw [hf.value]
  · have H := ((hasDerivAt_const (0:ℝ) (0:ℝ)).sub hf.second).div (hf.first.pow 2) (pow_ne_zero _ hf0)
    have H' : HasDerivAt (fun s ↦ -(deriv f s)/(f s)^2) (2*b^2/a^3-c/a^2) 0 := by
      convert H using 1
      · funext s; simp
      · simp only [hf.value,hf.first.deriv,Pi.pow_apply,Pi.sub_apply,zero_sub,zero_mul,zero_add]
        field_simp
        ring
    apply H'.congr_of_eventuallyEq
    filter_upwards [hf.near,hnear] with s hs hn
    exact (hs.hasDerivAt.inv hn).deriv
  · filter_upwards [hf.near,hnear] with s hs hn
    exact hs.inv hn

theorem log {f : ℝ→ℝ} {a b c : ℝ} (hf : Jet f a b c) (ha : a≠0) :
    Jet (fun s ↦ Real.log (f s)) (Real.log a) (b/a) (c/a-b^2/a^2) := by
  have hf0 : f 0≠0 := by rw [hf.value]; exact ha
  have hnear : ∀ᶠ s in 𝓝 (0:ℝ), f s≠0 := hf.first.continuousAt.eventually_ne hf0
  refine ⟨by rw [hf.value],?_,?_,?_⟩
  · simpa only [hf.value] using hf.first.log hf0
  · have H := hf.second.div hf.first hf0
    have H' : HasDerivAt (fun s ↦ deriv f s/f s) (c/a-b^2/a^2) 0 := by
      convert H using 1
      simp only [hf.value,hf.first.deriv]
      field_simp
    apply H'.congr_of_eventuallyEq
    filter_upwards [hf.near,hnear] with s hs hn
    exact (hs.hasDerivAt.log hn).deriv
  · filter_upwards [hf.near,hnear] with s hs hn
    exact hs.log hn

theorem sqrt {f : ℝ→ℝ} {a b c : ℝ} (hf : Jet f a b c) (ha : 0<a) :
    Jet (fun s ↦ Real.sqrt (f s)) (Real.sqrt a) (b/(2*Real.sqrt a))
      (c/(2*Real.sqrt a)-b^2/(4*(Real.sqrt a)^3)) := by
  have hf0 : 0<f 0 := by rw [hf.value]; exact ha
  have hnear : ∀ᶠ s in 𝓝 (0:ℝ), 0<f s := hf.first.continuousAt.eventually (Ioi_mem_nhds hf0)
  have hS := hf.first.sqrt hf0.ne'
  refine ⟨by rw [hf.value],?_,?_,?_⟩
  · simpa only [hf.value] using hS
  · have H := hf.second.div (hS.const_mul 2) (by positivity)
    have H' : HasDerivAt (fun s ↦ deriv f s/(2*Real.sqrt (f s)))
        (c/(2*Real.sqrt a)-b^2/(4*(Real.sqrt a)^3)) 0 := by
      convert H using 1
      simp only [hf.value,hf.first.deriv]
      field_simp
      ring
    apply H'.congr_of_eventuallyEq
    filter_upwards [hf.near,hnear] with s hs hn
    exact (hs.hasDerivAt.sqrt hn.ne').deriv
  · filter_upwards [hf.near,hnear] with s hs hn
    exact hs.sqrt hn.ne'

/-- Taylor expansion of a two-derivative jet, proved using the local
mean-value theorem rather than assuming a global smooth extension. -/
theorem expansion {f : ℝ→ℝ} {a b c : ℝ} (hf : Jet f a b c) :
    (fun s ↦ f s-a-b*s-c/2*s^2) =o[𝓝 (0:ℝ)] (fun s ↦ s^2) := by
  obtain ⟨ε,hε,hball⟩ := Metric.mem_nhds_iff.mp hf.near
  let U := Metric.ball (0:ℝ) ε
  let F (s : ℝ) := f s-a-b*s-c/2*s^2
  let G (s : ℝ) := deriv f s-b-c*s
  have hF0 : F 0=0 := by simp [F,hf.value]
  have hG : G =o[𝓝 (0:ℝ)] (fun s ↦ s^1) := by
    have H := hf.second.isLittleO
    simpa [G,hf.first.deriv,smul_eq_mul,mul_comm] using H
  have hU : 𝓝[U] (0:ℝ)=𝓝 0 := nhdsWithin_eq_nhds.mpr (Metric.ball_mem_nhds _ hε)
  have hG' : G =o[𝓝[U] (0:ℝ)] (fun s ↦ (s-0)^1) := by rw [hU]; simpa using hG
  have hd (s : ℝ) (hs : s∈U) : HasDerivWithinAt F (G s) U s := by
    have H := (hball hs).hasDerivAt
    have h1 := ((hasDerivAt_id s).const_mul b)
    have h2 := (((hasDerivAt_id s).pow 2).const_mul (c/2))
    have H' := ((H.sub_const a).sub h1).sub h2
    apply HasDerivAt.hasDerivWithinAt
    convert H' using 1
    · funext s; rfl
    · simp [G,id_eq]
      ring
  have H := (convex_ball (0:ℝ) ε).isLittleO_pow_succ_real
    (Metric.mem_ball_self hε) hd hG'
  rw [hU] at H
  simpa [F,hF0] using H

#print axioms expansion
#print axioms mul
#print axioms inv
#print axioms log
#print axioms sqrt
end Asymptotics.NIGContinuationJet
end
