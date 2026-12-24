import Asymptotics.Basic.LipschitzScore
import Asymptotics.Families.StudentSmallDf

/-! Conditional application to the polynomial envelopes of two-piece Student.
The chart-specific inputs are hypotheses in this check. -/
open Set Filter Topology MeasureTheory RealInnerProductSpace
open scoped ENNReal InnerProductSpace

namespace Asymptotics
open StudentSmallDf (weight weighted_kernel_integrable)

local notation "V" => EuclideanSpace ℝ (Fin 4)
theorem polynomialJoinIdentities (f : ℝ → V → ℝ) (s : ℝ → V → V)
    (H : ℝ → V →L[ℝ] V) {p : V} {D : Set V} {ν : Measure ℝ}
    (hlaw : ν = volume.withDensity fun x ↦ ENNReal.ofReal (f x p))
    (hf : ∀ q ∈ D, Measurable (fun x ↦ f x q))
    (hs : ∀ q ∈ D, Measurable (fun x ↦ s x q))
    (hH : Measurable H)
    (hn : ∀ q ∈ D, (∫ x, f x q) = 1)
    (hp : ∀ x q, 0 < f x q)
    (hd : ∀ x q, q ∈ D → HasFDerivAt (f x) (f x q • innerSL ℝ (s x q)) q)
    (m : ℝ) (hg : ∀ x, x ≠ m → HasFDerivAt (s x) (H x) p)
    (henv : ∃ r>0, Metric.closedBall p r⊆D ∧
      ∃ a b C B : ℝ, 0<C ∧ 0<B ∧ 0<b ∧ 1/2<a-2*b ∧
      (∀ x q, q∈Metric.closedBall p r → f x q≤C*(1+x^2)^(-a)) ∧
      (∀ x q, q∈Metric.closedBall p r → ‖s x q‖≤B*weight b x) ∧
      (∀ x q u, q∈Metric.closedBall p r → u∈Metric.closedBall p r →
        ‖s x q-s x u‖≤B*weight b x*‖q-u‖)) :
    ScoreIdentities ν (fun x ↦ s x p) H := by
  obtain ⟨r,hr,hball,a,b,C,B,_,_,hb,hab,hD,hE,hL⟩ := henv
  have hae : ∀ᵐ x : ℝ, x ≠ m := by
    rw [ae_iff]
    simpa using (measure_singleton (μ:=volume) m)
  refine lipschitzScore f s H (Metric.closedBall_mem_nhds p hr) (convex_closedBall _ _)
    hlaw (fun q hq ↦ hf q (hball hq)) (fun q hq ↦ hs q (hball hq)) hH
    (fun q hq ↦ hn q (hball hq)) (fun x q _ ↦ (hp x q).le)
    (fun x q hq ↦ hd x q (hball hq)) (hae.mono hg)
    (fun x ↦ C*(1+x^2)^(-a)) (fun x ↦ B*weight b x) ?_
    hD hE (fun x q hq ↦ hL x q p hq (Metric.mem_closedBall_self hr.le))
  have h1 := (weighted_kernel_integrable (a:=a) (b:=b) (by linarith)).const_mul (C*B)
  have h2 := (weighted_kernel_integrable hab).const_mul (C*B^2)
  convert h1.add h2 using 1
  funext x
  have hw : (weight b x)^2 = weight (2*b) x := by
    unfold weight
    rw [pow_two,← Real.rpow_add (by positivity : 0<1+x^2)]
    congr 1 <;> ring
  simp only [Pi.add_apply,← hw]
  ring

#print axioms Asymptotics.polynomialJoinIdentities
end Asymptotics
