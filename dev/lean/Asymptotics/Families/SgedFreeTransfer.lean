module

public import Asymptotics.Basic.CompactSelection
public import Asymptotics.Families.SgedFreeProduct
public import Asymptotics.Families.SgedFreeSelection

set_option linter.style.header false

/-! # All-free SGED transfer from two scalar Poisson profiles

The target only needs two scalar maximizers. The displacement on a
hard side equals minus the first arrival, while on a soft side it
comes from the log of the shot sum. The conclusion includes both
exact hard-edge decisions and both reported moments.

## Deviations

The theorem assumes identified scalar maximizers on the marked race,
measurable reports and tight successful maximizers on the coupling.
It does not identify the law of the two thinned processes or construct
an iid maximizing rule.
-/

@[expose] public section
open Set Filter Topology MeasureTheory
open scoped ENNReal
namespace Asymptotics.SgedFree
open BhattRace BhattExperiment

def Identified (w : Path) (p : Bool → ℝ) : Prop :=
  ∀ b, 0 ≤ p b ∧ IsMaxOn (profile w b) (Ici 0) (p b) ∧
    ∀ q ≥ 0, IsMaxOn (profile w b) (Ici 0) q → q = p b

noncomputable def target (w : Path) (p : Bool → ℝ) :=
  let l := displacement w true (p true)
  let r := displacement w false (p false)
  (((l,r), (p true,p false)), flags (p true,p false),
    profile w true (p true) + profile w false (p false),
    SgedFreeMoments.result l r (p true) (p false))

theorem identifies {w : Path} {p : Bool → ℝ} (hw : Good w) (hi : Identified w p)
    {x : Trial} (hx : x ∈ space w) (hm : IsMaxOn (objective w) (space w) x) :
    result w x = target w p := by
  obtain ⟨hl,hr⟩ := (product_iff hx).mp hm
  obtain ⟨hdl,hpl⟩ := (edge_iff hw (left_mem hx)).mp hl
  obtain ⟨hdr,hpr⟩ := (edge_iff hw (right_mem hx)).mp hr
  have el := (hi true).2.2 _ (left_mem hx).1 hpl
  have er := (hi false).2.2 _ (right_mem hx).1 hpr
  rw [el] at hdl
  rw [er] at hdr
  have hl' : left x = (displacement w true (p true), p true) := Prod.ext hdl el
  have hr' : right x = (displacement w false (p false), p false) := Prod.ext hdr er
  have ht : temps x = (p true,p false) := Prod.ext el er
  have hd : x.1 = (displacement w true (p true),displacement w false (p false)) :=
    Prod.ext hdl hdr
  rw [result, objective_eq, hl', hr', profile_eq hw true (hi true).1,
    profile_eq hw false (hi false).1, ht, hd]
  rfl

theorem in_measure {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {W : Ω → Path} (hW : MeasurePreserving W P law) (z : ℕ → Ω → Trial)
    (p : Path → Bool → ℝ) (hi : ∀ᵐ w ∂law, Identified w (p w))
    (hY : ∀ n, Measurable (fun ω ↦ report (W ω) n (z n ω)))
    (hZ : Measurable (fun w ↦ target w (p w)))
    (ht : ∀ η : ℝ≥0∞, 0 < η → ∃ K : Set Trial, IsCompact K ∧
      ∀ᶠ n in atTop, P {ω | ¬ (z n ω ∈ K ∧ z n ω ∈ domain (W ω) n ∧
        IsMaxOn (score (W ω) n) (domain (W ω) n) (z n ω))} < η) :
    TendstoInMeasure P (fun n ω ↦ report (W ω) n (z n ω)) atTop
      (fun ω ↦ target (W ω) (p (W ω))) := by
  apply CompactSelection.in_measure (z := z) (S := univ) (window := id)
    (D := fun n ω ↦ z n ω ∈ domain (W ω) n ∧
      IsMaxOn (score (W ω) n) (domain (W ω) n) (z n ω)) hY (hZ.comp hW.measurable)
  · intro η hη
    obtain ⟨K,hk,he⟩ := ht η hη
    exact ⟨K,hk,subset_univ _,he⟩
  filter_upwards [hW.quasiMeasurePreserving.ae (good_ae.and hi)] with ω hω
  obtain ⟨hw,hp⟩ := hω
  intro K hk _ U hU
  change U ∈ 𝓝 (target (W ω) (p (W ω))) at hU
  have h := selection hw hk (fun _ hx hm ↦ identifies hw hp hx hm) hU
  filter_upwards [h] with n hn hK hf
  exact hn _ hK hf.1 hf.2

end Asymptotics.SgedFree
