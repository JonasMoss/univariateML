module

public import Asymptotics.Wald.BlocksEnvelope
public import Mathlib.MeasureTheory.Measure.Typeclasses.NullSingletonClass
import Mathlib.Topology.Order.Monotone
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Almost-everywhere limits from rational observations of a unimodal function

Suppose the modes converge on the extended line and the function values
converge at every rational. Monotonicity on each side of the mode squeezes
the values at all continuity points of two monotone envelopes. This works
for an arbitrary filter of candidate parameters.

## Deviations

The limit may have jumps. Countable exceptional sets are removed under an
atomless measure. The lemma alone does not assert preservation of total mass.
-/

@[expose] public section

open Set Filter Topology MeasureTheory
open scoped ENNReal

namespace Asymptotics.Unimodal

noncomputable section

variable {Θ : Type*} {F : Filter Θ} {f : Θ → ℝ → ℝ≥0∞} {c : Θ → ℝ}
  {z : ℚ → ℝ≥0∞} {a : EReal}

def left (z : ℚ → ℝ≥0∞) (x : ℝ) := ⨆ (q : ℚ) (_ : (q : ℝ) < x), z q

theorem mono_left (z : ℚ → ℝ≥0∞) : Monotone (left z) := by
  intro x y h
  exact iSup_le fun q ↦ iSup_le fun hq ↦ le_iSup₂_of_le q (hq.trans_le h) le_rfl

theorem left_limit (hc : Tendsto (fun p ↦ (c p : EReal)) F (𝓝 a))
    (hz : ∀ q : ℚ, Tendsto (fun p ↦ f p q) F (𝓝 (z q)))
    (hm : ∀ᶠ p in F, MonotoneOn (f p) (Iic (c p))) {x : ℝ}
    (hx : (x : EReal) < a) (h : ContinuousAt (left z) x) :
    Tendsto (fun p ↦ f p x) F (𝓝 (left z x)) := by
  refine tendsto_order.mpr ⟨fun b hb ↦ ?_,fun b hb ↦ ?_⟩
  · unfold left at hb
    simp only [lt_iSup_iff] at hb
    obtain ⟨q,hq,hb'⟩ := hb
    filter_upwards [hm,hc.eventually (lt_mem_nhds hx),(hz q).eventually (lt_mem_nhds hb')]
      with p hp hu hl
    have hx' := (EReal.coe_lt_coe_iff.mp hu).le
    exact hl.trans_le (hp (hq.le.trans hx') hx' hq.le)
  · have h₁ : ∀ᶠ y : ℝ in 𝓝[>] x, left z y < b :=
      (h.tendsto.mono_left nhdsWithin_le_nhds).eventually (gt_mem_nhds hb)
    have h₂ : ∀ᶠ y : ℝ in 𝓝[>] x, (y : EReal) < a :=
      (continuous_coe_real_ereal.continuousWithinAt (s := Ioi x)).eventually (gt_mem_nhds hx)
    obtain ⟨y,hy,hy',hxy⟩ := (h₁.and (h₂.and self_mem_nhdsWithin)).exists
    obtain ⟨q,hq,hq'⟩ := exists_rat_btwn (show x < y from hxy)
    have hl : z q < b := lt_of_le_of_lt (le_iSup₂_of_le q hq' le_rfl) hy
    filter_upwards [hm,hc.eventually (lt_mem_nhds hy'),(hz q).eventually (gt_mem_nhds hl)]
      with p hp hu hb'
    have ht := (hq'.trans (EReal.coe_lt_coe_iff.mp hu)).le
    exact (hp (hq.le.trans ht) ht hq.le).trans_lt hb'

/-- This limit uses the same exceptional set for all sequences or filters
with the same limiting mode and rational evaluations. -/
def profile (a : EReal) (z : ℚ → ℝ≥0∞) (x : ℝ) :=
  if (x : EReal) < a then left z x else left (fun q ↦ z (-q)) (-x)

theorem ae_limit {ν : Measure ℝ} [NullSingletonClass ν]
    (hc : Tendsto (fun p ↦ (c p : EReal)) F (𝓝 a))
    (hz : ∀ q : ℚ, Tendsto (fun p ↦ f p q) F (𝓝 (z q)))
    (hm : ∀ᶠ p in F, MonotoneOn (f p) (Iic (c p)) ∧ AntitoneOn (f p) (Ici (c p))) :
    ∀ᵐ x ∂ν, Tendsto (fun p ↦ f p x) F (𝓝 (profile a z x)) := by
  let w (q : ℚ) := z (-q)
  have he : ∀ᵐ (x : ℝ) ∂ν, (x : EReal) ≠ a := by
    filter_upwards [show ∀ᵐ x ∂ν, x ≠ a.toReal by simp [ae_iff]] with x hx ha
    exact hx (by rw [← ha,EReal.toReal_coe])
  have hl : ∀ᵐ x ∂ν, ContinuousAt (left z) x :=
    ae_iff.mpr ((mono_left z).countable_not_continuousAt.measure_zero _)
  have hr : ∀ᵐ x ∂ν, ContinuousAt (left w) (-x) :=
    ae_iff.mpr (((mono_left w).countable_not_continuousAt.preimage
      (neg_injective : Function.Injective (fun x : ℝ ↦ -x))).measure_zero _)
  filter_upwards [he,hl,hr] with x hx hx₁ hx₂
  rcases hx.lt_or_gt with hx | hx
  · rw [profile,ite_eq_left hx]
    exact left_limit hc hz (hm.mono fun _ h ↦ h.1) hx hx₁
  rw [profile,ite_eq_right hx.not_gt]
  have hc' : Tendsto (fun p ↦ ((-c p : ℝ) : EReal)) F (𝓝 (-a)) := by
    simpa using hc.neg
  have hz' (q : ℚ) : Tendsto (fun p ↦ f p (-(q : ℝ))) F (𝓝 (w q)) := by
    simpa [w] using hz (-q)
  have hm' : ∀ᶠ p in F, MonotoneOn (fun y ↦ f p (-y)) (Iic (-c p)) := by
    filter_upwards [hm] with p hp i hi j hj hij
    exact hp.2 (le_neg.mpr hj) (le_neg.mpr hi) (neg_le_neg hij)
  simpa using left_limit (f := fun p y ↦ f p (-y)) (c := fun p ↦ -c p) hc' hz' hm'
    (by simpa only [EReal.coe_neg,EReal.neg_lt_neg_iff] using hx : ((-x : ℝ) : EReal) < -a) hx₂

theorem profile_measurable (a : EReal) (z : ℚ → ℝ≥0∞) : Measurable (profile a z) :=
  Measurable.ite (measurableSet_lt continuous_coe_real_ereal.measurable measurable_const)
    (mono_left z).measurable
    ((mono_left (fun q ↦ z (-q))).measurable.comp measurable_neg)

end
end Asymptotics.Unimodal
end
