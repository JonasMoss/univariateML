module

public import Asymptotics.Families.NIGNormalAttain
public import Asymptotics.Families.NIGNormalChord
public import Asymptotics.Families.NIGNormalClosedLAN
public import Asymptotics.Families.NIGNormalConfine
public import Asymptotics.Families.NIGNormalOrientation
public import Asymptotics.Families.NIGNormalRate
public import Asymptotics.Families.NIGNormalSign
public import Asymptotics.Families.NIGNormalWitness
public import Asymptotics.Families.NIGIGAway
import Mathlib.Tactic

set_option linter.style.header false

/-! # Global comparison and exact component at normal truth

The one-sided expansion confines all ordinary near maximizers. Compact
attainment and approximation of supported face winners then give a
bounded tangent representative of every global winner. The transverse
chord test determines its exact component even at vanishing shape.

## Deviations

The sample is standardized. The conclusion applies to any measurable
consequence of the simultaneous comparison. It allows multiple winners
within the same component.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
namespace Asymptotics.NIGNormalFit
open NIGNormalDecision NIGBoundaryNormalInformation
open Face (highProbability highProbability_of_ae_imp highProbability_of_bounded
  highProbability_of_away)

def Exact (m : Mask) {n : ℕ} (y : Fin n → ℝ) (z : V) (ε : ℝ) : Prop :=
  (∃ u, Win m y u) ∧ ∀ u, Win m y u → component u = winner m z ∧
    ‖√(n:ℝ) • u - fit m z‖ < ε ∧
    |((∑ i, closedLog u (y i)) - ∑ i, truth (y i)) - objective z (fit m z)| < ε

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (m : Mask) (s : IIDSample P (gaussianReal 0 1))

private theorem bounded_exact {M a ε : ℝ} (hM : 0 < M) (ha : 0 < a) (he : 0 < ε) :
    ∃ δ > 0, ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop,
      let z := normalizedScore s score n ω
      (∀ p, Close m s n ω p → ‖coords p‖ < δ) →
      ‖z‖ ≤ M → a ≤ min |inward m z| |z 2| → Exact m (data s n ω) z ε := by
  obtain ⟨δ,hd,R,hR,hr⟩ := rate m s hM
  obtain ⟨L,hL,hw⟩ := witness m s hR
  obtain ⟨K,hK,hk⟩ := score_bound m hM
  let Q := K + L + 2*‖direction m‖
  have hQ : 0 < Q := by unfold Q; positivity
  obtain ⟨C,hC,hc⟩ := chord m s hQ
  let η := min (ε/2) (a/4)
  have hη : 0 < η := by unfold η; positivity
  obtain ⟨b,hb,_,hdec⟩ := decision_tolerance m ha hC hη
  refine ⟨δ,hd,?_⟩
  filter_upwards [hr,hw Q hQ,hc,closed_lan m s hQ M,attain m s hR] with ω hr hw hc hl ht
  filter_upwards [hr,hw,hc,hl b hb,ht,scaled_near m hL hη,eventually_gt_atTop 0]
    with n hr hw hc hl ht hs hn
  intro z hloc hz hmin
  have hbound := hr hz hloc
  refine ⟨ht hbound,?_⟩
  intro u hu
  obtain ⟨v,hv,hvL,rfl,hmax⟩ := hw hbound u hu
  have hfit : ‖fit m z‖ ≤ Q :=
    (hk z hz).trans (by unfold Q; linarith [norm_nonneg (direction m)])
  obtain ⟨hnear,hgain,hsign⟩ := hdec (value m s n ω) z v Q
    (le_min_iff.mp hmin).1 hfit hv (by unfold Q; linarith) (hl hz) hc hmax
  have htri := dist_triangle (scaled m n v) v (fit m z)
  simp only [dist_eq_norm] at htri
  have hx := htri.trans_lt
    (add_lt_add (hs v hv.1 hvL) hnear)
  have he' : η ≤ ε/2 := min_le_left _ _
  have ha' : η ≤ a/4 := min_le_right _ _
  refine ⟨orient m hn ha (le_min_iff.mp hmin).2 (by linarith) hv.2 hsign,
    hx.trans_le (by linarith),?_⟩
  rw [value_eq] at hgain
  exact hgain.trans_lt (he'.trans_lt (half_lt_self he))

theorem of_exact {ε : ℝ} (he : 0 < ε) {D : ℕ × Ω → Prop}
    (hd : ∀ n, NullMeasurableSet {ω | D (n, ω)} P)
    (h : ∀ n ω, Exact m (data s n ω) (normalizedScore s score n ω) ε → D (n, ω)) :
    ∀ᶠ i in highProbability P, D i := by
  have hclt : TendstoInDistribution (normalizedScore s score) atTop id (fun _ ↦ P) law :=
    scoreMoments.clt s
  have hmg : Continuous (fun z : V ↦ min |inward m z| |z 2|) := by
    unfold inward
    fun_prop
  apply highProbability_of_bounded (boundedInProbability_of_limit hclt)
  intro M hM
  apply highProbability_of_away (hclt.continuous_comp hmg) (margins m)
  intro a ha
  obtain ⟨δ,hδ,hb⟩ := bounded_exact m s hM ha he
  refine highProbability_of_ae_imp (localize s hδ) ?_ ?_
  · intro n
    have hm := hclt.forall_aemeasurable n
    have hf := (hmg.measurable.comp_aemeasurable hm).norm
    simp only [imp_iff_not_or,not_le,ofPred_or]
    exact (nullMeasurableSet_lt hf aemeasurable_const).union
      ((nullMeasurableSet_lt aemeasurable_const hm.norm).union (hd n))
  filter_upwards [hb] with ω hw
  filter_upwards [hw,eventually_gt_atTop 0] with n hn hn0 hl hm hz
  have hloc : ∀ p, Close m s n ω p → ‖coords p‖ < δ :=
    fun p hp ↦ hl p hp.1.1 (close_truth_of_pos hn0 hp)
  have hnn : 0 ≤ min |inward m (normalizedScore s score n ω)| |normalizedScore s score n ω 2| :=
    le_min (abs_nonneg _) (abs_nonneg _)
  exact h n ω (hn hloc hz (by simpa only [Function.comp_apply,abs_of_nonneg hnn] using hm))

end Asymptotics.NIGNormalFit
