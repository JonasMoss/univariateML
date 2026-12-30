module

public import Asymptotics.Families.GandhTailIdentify

/-!
# Escape from the variable-tail Tukey g-and-h model

At every fixed observation away from the limiting median, a lower
bound on the log density forces all three parameter coordinates into a
compact set contained in the model. The exceptional observation has
probability zero at each point of the compactification.

## Deviations

The median-scale constraint must be closed. This covers either coordinate
held at its true value and the case where both are held.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport
open scoped Matrix ENNReal

namespace Asymptotics.GandhTail

noncomputable section


variable {p q : Param} {g z : ℝ}

abbrev Box := (EReal × EReal) × EReal

def embed (p : Param) : Box := ((p.1.1, p.1.2), p.2)

theorem embedding : IsOpenEmbedding embed :=
  (EReal.isOpenEmbedding_coe.prodMap EReal.isOpenEmbedding_coe).prodMap
    EReal.isOpenEmbedding_coe

abbrev Hold := Set (ℝ × ℝ)

def adm (H : Hold) : Set Param := {p | p ∈ D ∧ p.1 ∈ H}

variable {H : Hold}

/-- The one-observation compactness argument remains valid if scale and
location can both vary, provided the median stays separated from x. -/
theorem proper (hH : IsClosed H) (g x b : ℝ) {d : ℝ} (hd : 0 < d) :
    IsCompact {p ∈ adm H | d ≤ |x - p.1.1| ∧ exp b ≤ pdf g x p} := by
  let T := H ∩ {a : ℝ × ℝ | d ≤ |x - a.1|}
  have hc : IsClosed T := hH.inter (isClosed_le continuous_const (by fun_prop))
  let X : Fin 1 → ℝ := fun _ ↦ x
  have hsep : UnivariateML.GandhTail.Separated X T d 1 :=
    ⟨hd, one_pos, fun _ _ h ↦ ⟨0, h.2⟩, fun _ _ h ↦ Or.inr (fun _ ↦ h.2)⟩
  let f : UnivariateML.GandhTail.Point 1 → Param := fun r ↦ (r.1, r.2.1)
  have hco := (hsep.compact_level hc g b).image (show Continuous f by unfold f; fun_prop)
  convert hco using 1
  ext p
  constructor
  · rintro ⟨⟨hp, hH'⟩, hx, hb⟩
    obtain ⟨z,rfl⟩ := (pos_iff g x p).mp ((exp_pos _).trans_le hb)
    let r : UnivariateML.GandhTail.Point 1 := (p.1, p.2, fun _ ↦ z)
    refine ⟨r, ⟨⟨⟨hH', hx⟩, hp.1.le, hp.2, fun _ ↦ rfl⟩, ?_⟩, rfl⟩
    rw [pdf_eq hp,exp_le_exp] at hb
    simpa [UnivariateML.GandhTail.total, r] using hb
  · rintro ⟨r, ⟨hr, hb⟩, rfl⟩
    have hp : f r ∈ D := ⟨hsep.positive hr, hr.2.2.1⟩
    have he : Q g (f r) (r.2.2 0) = x := hr.2.2.2 0
    refine ⟨⟨hp, hr.1.1⟩, hr.1.2, ?_⟩
    rw [← he, pdf_eq hp,exp_le_exp]
    change b ≤ UnivariateML.GandhTail.total g r at hb
    simpa [UnivariateML.GandhTail.total, f] using hb

theorem distance {y : Box} {x : ℝ} (hn : y.1.1 ≠ x) :
    ∃ d : ℝ, 0 < d ∧ ∃ U ∈ 𝓝 y, ∀ p ∈ embed ⁻¹' U, d ≤ |x - p.1.1| := by
  have h : Continuous (fun y : Box ↦ y.1.1) := by fun_prop
  rcases lt_or_gt_of_ne hn with hh|hh
  · obtain ⟨a, ha, ha'⟩ := EReal.exists_between_coe_real hh
    refine ⟨x-a, sub_pos.mpr (EReal.coe_lt_coe_iff.mp ha'), _,
      h.continuousAt.preimage_mem_nhds (Iio_mem_nhds ha), ?_⟩
    intro p hp
    have : p.1.1 < a := EReal.coe_lt_coe_iff.mp hp
    linarith [le_abs_self (x - p.1.1)]
  · obtain ⟨a, ha, ha'⟩ := EReal.exists_between_coe_real hh
    refine ⟨a-x, sub_pos.mpr (EReal.coe_lt_coe_iff.mp ha), _,
      h.continuousAt.preimage_mem_nhds (Ioi_mem_nhds ha'), ?_⟩
    intro p hp
    have : a < p.1.1 := EReal.coe_lt_coe_iff.mp hp
    linarith [neg_le_abs (x - p.1.1)]

theorem escape (hH : IsClosed H) (g : ℝ) {y : Box} (hy : y ∉ embed '' adm H)
    {x : ℝ} (hn : y.1.1 ≠ x) (b : ℝ) :
    ∃ U ∈ 𝓝 y, ∀ p ∈ adm H ∩ embed ⁻¹' U, pdf g x p ≤ exp b := by
  obtain ⟨d, hd, U, hU, hx⟩ := distance hn
  let A := {p ∈ adm H | d ≤ |x - p.1.1| ∧ exp b ≤ pdf g x p}
  have hc : IsClosed (embed '' A) := ((proper hH g x b hd).image embedding.continuous).isClosed
  have hn' : y ∈ (embed '' A)ᶜ := by
    rintro ⟨p, hp, rfl⟩
    exact hy ⟨p, hp.1, rfl⟩
  refine ⟨U ∩ (embed '' A)ᶜ, inter_mem hU (hc.isOpen_compl.mem_nhds hn'), ?_⟩
  rintro p ⟨hp, hp', hnp⟩
  by_contra! h
  exact hnp ⟨p, ⟨hp, hx p hp', h.le⟩, rfl⟩

end
end Asymptotics.GandhTail
end
