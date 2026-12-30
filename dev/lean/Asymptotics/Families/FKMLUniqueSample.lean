module

public import Asymptotics.Families.FKMLUnique
public import Asymptotics.Families.FKMLStrong
public import Asymptotics.Families.FKMLStrongSelection
public import Asymptotics.Face.BoundProbability
import Mathlib.MeasureTheory.Constructions.Pi
import Mathlib.Tactic

set_option linter.style.header false

/-! # Exact uniqueness along iid FKML samples

Issue #165. The null set for a pair of winners is a set of level
vectors. Pull it back to every prefix of the same random sequence.
At nonuniform truth, strong consistency excludes the sole exception.

## Deviations
The holds are fixed at truth. The random starting index is not a
certificate for any particular finite sample.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLGlobal Asymptotics.FKMLFractional UnivariateML.AEContact
namespace Asymptotics.FKMLUnique

private theorem prefix_ac {μ : Measure ℝ} [IsProbabilityMeasure μ]
    (h : μ ≪ volume) (n : ℕ) :
    Measure.pi (fun _ : Fin n ↦ μ) ≪ (volume : Measure (Fin n → ℝ)) := by
  induction n with
  | zero =>
    have he : Measure.pi (fun _ : Fin 0 ↦ μ) = Measure.pi (fun _ ↦ (volume : Measure ℝ)) := by
      apply Measure.pi_eq
      intro s _
      simp
    rw [he]
    exact Measure.AbsolutelyContinuous.rfl
  | succ n ih =>
    let e := MeasurableEquiv.piFinSuccAbove (fun _ : Fin (n+1) ↦ ℝ) 0
    have hμ := (measurePreserving_piFinSuccAbove (fun _ : Fin (n+1) ↦ μ) 0).symm _
    have hv := (volume_preserving_piFinSuccAbove (fun _ : Fin (n+1) ↦ ℝ) 0).symm _
    rw [← hμ.map_eq, ← hv.map_eq]
    exact (h.prod ih).map e.symm.measurable

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Chart} (hp : p ∈ domain) (s : IIDSample P (Strong.law p))
    {m σ a b : Option ℝ} (h : p ∈ holds m σ a b)

def Winner (m σ a b : Option ℝ) (n : ℕ) (w : Ω) (q : Chart) : Prop :=
  q ∈ fkmlSet m σ a b ∧ IsMaxOn (extendedTotal s logE n w) (fkmlSet m σ a b) q

omit [IsProbabilityMeasure P] in
include hp h in
theorem winner_iff {n : ℕ} {w : Ω} (hx : ∀ i, 0 < density (s.obs i w) p) (q : Chart) :
    Winner s m σ a b n w q ↔ Wins density (fkmlSet m σ a b) (fun _ ↦ 1)
      (fun i : Fin n ↦ s.obs i w) q := by
  let x (i : Fin n) := s.obs i w
  have hl : extendedTotal s logE n w = fun z ↦ ∑ i, logE (x i) z := by
    funext z
    exact (Fin.sum_univ_eq_sum_range (fun i ↦ logE (s.obs i w) z) n).symm
  rw [Winner, hl, fkml_wins_iff (fun _ ↦ Nat.zero_lt_one)]
  simp only [pow_one]
  refine and_congr_right fun hq ↦ ?_
  rw [max_log_iff (show fkmlSet m σ a b ⊆ domain from inter_subset_left) hq x]
  exact ⟨fun hm ↦ ⟨lt_of_lt_of_le (Finset.prod_pos fun i _ ↦ hx i.val)
    (hm (show p ∈ fkmlSet m σ a b from ⟨hp,h⟩)), hm⟩, And.right⟩

include hp h in
/-- The dimension threshold is per mask. The conclusion holds simultaneously
for all later prefixes and all maximizers, including nonmeasurable choices. -/
theorem prefix_winners :
    ∀ᵐ w ∂P, ∀ n > 2 * fkmlDim m σ a b, ∀ q r, Winner s m σ a b n w q →
      Winner s m σ a b n w r →
      q = r ∨ (m = none ∧ σ ≠ none ∧ q.2 = (1, 1) ∧ r.2 = (1, 1)) := by
  let := Strong.probability hp
  let : NullSingletonClass (Strong.law p) := by unfold Strong.law; infer_instance
  have ha : Strong.law p ≪ volume := withDensity_absolutelyContinuous _ _
  apply ae_all_iff.mpr
  intro n
  by_cases hn : 2 * fkmlDim m σ a b < n
  · have hl : HasLaw (fun w (i : Fin n) ↦ s.obs i w)
        (Measure.pi fun _ : Fin n ↦ Strong.law p) P :=
      (s.independent.precomp Fin.val_injective).hasLaw_pi (fun i ↦ s.law i.val)
    have hw := (ae_fkml hn (w := fun _ ↦ 1) (fun _ ↦ Nat.zero_lt_one)).filter_mono
      (prefix_ac ha n).ae_le
    rw [← hl.map_eq] at hw
    filter_upwards [ae_of_ae_map hl.aemeasurable hw, distinct_of_atomless s,
      StrongExcludes.observations s (Strong.positive hp)] with w hu hi hx _ q r hq hr
    exact hu (fun _ _ he ↦ Fin.ext (hi he)) q r
      ((winner_iff hp s h hx q).mp hq) ((winner_iff hp s h hx r).mp hr)
  exact ae_of_all _ fun _ hlt ↦ (hn hlt).elim

include hp h in
theorem eventual_unique (hu : p.2 ≠ (1, 1) ∨ m ≠ none ∨ σ = none) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∃! q, Winner s m σ a b n w q := by
  filter_upwards [prefix_winners hp s h, Strong.held_mle hp s] with w hw ha
  obtain ⟨he,hc⟩ := ha m σ a b h
  have hex : ∀ n ≥ 3, ∃ q, Winner s m σ a b n w q := he
  choose! u hfit using hex
  have ht := hc u (by filter_upwards [eventually_ge_atTop 3] with n hn using hfit n hn)
  have hn : ∀ᶠ n in atTop, (u n).2 ≠ (1, 1) ∨ m ≠ none ∨ σ = none := by
    rcases hu with hne | hother
    · exact (ht.snd_nhds.eventually (isOpen_ne.mem_nhds hne)).mono fun _ h' ↦ Or.inl h'
    exact Eventually.of_forall fun _ ↦ Or.inr hother
  filter_upwards [eventually_ge_atTop 3, eventually_gt_atTop (2 * fkmlDim m σ a b), hn]
    with n hn hd hne
  refine ⟨u n, hfit n hn, fun q hq ↦ ?_⟩
  rcases hw n hd q (u n) hq (hfit n hn) with heq | ⟨hm,hs,_,heq⟩
  · exact heq
  exact (hne.elim (fun h' ↦ h' heq) (fun h' ↦ h'.elim (fun h'' ↦ h'' hm) hs)).elim

include hp h in
/-- Exact agreement after an almost surely finite time. No measurability
of either choice or bound on the rescaling is needed. -/
theorem choices_agree (hu : p.2 ≠ (1, 1) ∨ m ≠ none ∨ σ = none) :
    ∀ᵐ w ∂P, ∀ u v : ℕ → Chart,
      (∀ᶠ n in atTop, Winner s m σ a b n w (u n)) →
      (∀ᶠ n in atTop, Winner s m σ a b n w (v n)) → u =ᶠ[atTop] v := by
  filter_upwards [eventual_unique hp s h hu] with w hw u v hu hv
  filter_upwards [hw,hu,hv] with n hn h₁ h₂ using hn.unique h₁ h₂

include hp h in
theorem uniform_winners (hu : p.2 = (1, 1)) (hs : σ ≠ none) :
    ∀ᵐ w ∂P, ∀ n ≥ 2, ∀ q, Winner s m σ a b n w q ↔
      q ∈ fkmlSet m σ a b ∧ q.2 = (1, 1) ∧ ∀ i : Fin n, |s.obs i w - q.1.1| ≤ q.1.2 := by
  let := Strong.probability hp
  let : NullSingletonClass (Strong.law p) := by unfold Strong.law; infer_instance
  filter_upwards [distinct_of_atomless s, StrongExcludes.observations s (Strong.positive hp)]
    with w hi hx n hn q
  rw [winner_iff hp s h hx]
  exact fkml_fixed hn (fun _ ↦ Nat.zero_lt_one) (fun _ _ he ↦ Fin.ext (hi he)) hs
    ⟨⟨hp,h⟩, fun i ↦ hx i.val⟩ hu

include hp in
private theorem strict_uniform (hu : p.2 = (1, 1)) :
    ∀ᵐ y ∂Strong.law p, |y - p.1.1| < p.1.2 := by
  let : NullSingletonClass (Strong.law p) := by unfold Strong.law; infer_instance
  have avoid (x : ℝ) : ∀ᵐ y ∂Strong.law p, y ≠ x := by
    simp [ae_iff]
  filter_upwards [Strong.positive hp, avoid (p.1.1 - p.1.2), avoid (p.1.1 + p.1.2)] with y hy hl hr
  rw [uniform_density hp.1 hu] at hy
  split at hy
  · rename_i hle
    rw [abs_le] at hle
    rw [abs_lt]
    constructor
    · exact lt_of_le_of_ne hle.1 (by intro he; apply hl; linarith)
    exact lt_of_le_of_ne hle.2 (by intro he; apply hr; linarith)
  exact (lt_irrefl _ hy).elim

include hp h in
theorem uniform_interval (hu : p.2 = (1, 1)) (hm : m = none) (hs : σ ≠ none) :
    ∀ᵐ w ∂P, ∀ n ≥ 2, ∀ᶠ u in 𝓝 p.1.1, Winner s m σ a b n w ((u,p.1.2),p.2) := by
  subst m
  filter_upwards [uniform_winners hp s h hu hs, StrongExcludes.observations s
    (strict_uniform hp hu)] with w hw hi n hn
  have he : ∀ᶠ u in 𝓝 p.1.1, ∀ i : Fin n, |s.obs i w - u| < p.1.2 :=
    eventually_all.mpr fun i ↦ (show Continuous (fun u ↦ |s.obs i w - u|) by fun_prop
      ).continuousAt.eventually_lt_const (hi i)
  filter_upwards [he] with u h'
  exact (hw n hn _).mpr ⟨⟨hp, ⟨⟨trivial,h.1.2⟩,h.2⟩⟩, hu, fun i ↦ (h' i).le⟩

include hp h in
/-- The only exception is the uniform location interval at fixed scale. -/
theorem eventual_unique_iff :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, (∃! q, Winner s m σ a b n w q) ↔
      p.2 ≠ (1, 1) ∨ m ≠ none ∨ σ = none := by
  by_cases he : p.2 ≠ (1, 1) ∨ m ≠ none ∨ σ = none
  · filter_upwards [eventual_unique hp s h he] with w hw
    exact hw.mono fun _ hn ↦ iff_of_true hn he
  have hx := he
  push Not at hx
  filter_upwards [uniform_interval hp s h hx.1 hx.2.1 hx.2.2] with w hw
  filter_upwards [eventually_ge_atTop 2] with n hn
  refine iff_of_false (fun huniq ↦ ?_) he
  have hu := hw n hn
  have hi : ∀ᶠ v in 𝓝[>] p.1.1, p.1.1 < v := self_mem_nhdsWithin
  obtain ⟨v, hv, hfit⟩ := (hi.and
    (hu.filter_mono nhdsWithin_le_nhds)).exists
  exact (ne_of_gt (show p.1.1 < v from hv))
    (congrArg (fun z : Chart ↦ z.1.1) (huniq.unique hfit (mem_of_mem_nhds hu)))

open Asymptotics.Face

include hp h in
/-- Even the outer probability of failure of exact uniqueness tends to zero.
The selector provides a measurable witness excluding the uniform exception. -/
theorem unique_highProbability (hu : p.2 ≠ (1, 1) ∨ m ≠ none ∨ σ = none) :
    ∀ᶠ i in highProbability P, ∃! q, Winner s m σ a b i.1 i.2 q := by
  obtain ⟨u,hu'⟩ := Strong.selection hp s (holds_closed m σ a b) h
  have ht : Tendsto (fun i : ℕ × Ω ↦ u.estimate i.1 i.2) (highProbability P) (𝓝 p) :=
    highProbability_tendsto (tendstoInMeasure_of_tendsto_ae
      (fun n ↦ (u.measurable_estimate n).aestronglyMeasurable) (hu'.mono fun _ hw ↦ hw.2))
  have hg : ∀ᶠ i in highProbability P,
      (u.estimate i.1 i.2).2 ≠ (1, 1) ∨ m ≠ none ∨ σ = none := by
    rcases hu with hne | hother
    · exact (ht.snd_nhds.eventually (isOpen_ne.mem_nhds hne)).mono fun _ h' ↦ Or.inl h'
    exact Eventually.of_forall fun _ ↦ Or.inr hother
  have hw : ∀ᶠ i in highProbability P, Winner s m σ a b i.1 i.2 (u.estimate i.1 i.2) ∧
      ∀ q, Winner s m σ a b i.1 i.2 q → q = u.estimate i.1 i.2 ∨
        (m = none ∧ σ ≠ none ∧ (u.estimate i.1 i.2).2 = (1, 1)) := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3, eventually_gt_atTop (2 * fkmlDim m σ a b)]
      with n hn hd
    filter_upwards [hu', prefix_winners hp s h] with w hw hp'
    refine ⟨hw.1 n hn, fun q hq ↦ ?_⟩
    exact (hp' n hd q _ hq (hw.1 n hn)).imp_right fun h' ↦ ⟨h'.1,h'.2.1,h'.2.2.2⟩
  filter_upwards [hw,hg] with i hi hne
  refine ⟨_, hi.1, fun q hq ↦ (hi.2 q hq).resolve_right ?_⟩
  rintro ⟨hm,hs,he⟩
  exact hne.elim (fun h' ↦ h' he) (fun h' ↦ h'.elim (fun h'' ↦ h'' hm) hs)

end Asymptotics.FKMLUnique
