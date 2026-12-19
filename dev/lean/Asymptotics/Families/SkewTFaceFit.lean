module

public import Asymptotics.Families.SkewTFaceConfine
import all Asymptotics.Families.SkewTHalfAttainment
import Asymptotics.Threshold.Contact

set_option linter.style.header false

/-! # Unrestricted and face-restricted skew-t winners

The compact superlevel argument also works under any closed restriction
containing a positive trial. This supplies a measurable skew-normal
benchmark, with infinite slants included. The full selector detects
ordinary finite attainment even in the event of ties.

## Deviations

The assertions for each sample size require at least three distinct
observations. Localization is simultaneous over all winning choices.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SkewTFace
open HalfSkewStudentConfine (D I selection density interior_subset density_interior)
open HalfNormalSelectionConfine (alpha)
open Singular.SkewNormal (directDomain density_pos)
open SkewNormalInterior (law)
open TwoPieceStudentRegular (V)
local notation "N" => SkewNormalInterior.V
local notation "f" => Singular.SkewNormal.density
noncomputable section
variable {p : N} {q : V}

open HalfSkewStudentConfine (box_mem density_nonneg compact_box)
open SkewTHalfAttainment (finiteChart density_usc)
open Face

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {K : Set V} {n : ℕ}

def nullSet : Set V := {q | q 3 = 0}

def Wins (K : Set V) (s : IIDSample P (law p)) (n : ℕ) (ω : Ω) (q : V) :=
  q ∈ D ∩ K ∧ IsMaxOn (likelihood s n ω) (D ∩ K) q

def Choice (K : Set V) (s : IIDSample P (law p)) (m : EstimatorSequence Ω V) :=
  ∀ᶠ i in highProbability P, Wins K s i.1 i.2 (m.estimate i.1 i.2)

theorem null_closed : IsClosed nullSet :=
  isClosed_eq (PiLp.continuous_apply 2 _ 3) continuous_const

theorem attained (hp : p ∈ directDomain) (hk : IsClosed K) (hc : center p ∈ K)
    (hn : 3 ≤ n) {x : Fin n → ℝ} (hx : Function.Injective x) :
    ∃ q ∈ D ∩ K, IsMaxOn (fun z ↦ ∏ i, density (x i) z) (D ∩ K) q := by
  let L (q : V) := ∏ i, density (x i) q
  have hpos : 0 < L (center p) := Finset.prod_pos fun i _ ↦ by
    rw [center_density hp]
    exact density_pos _ hp
  obtain ⟨M,J,hB⟩ := SkewTHalfAttainment.superlevel_box hn hx hpos
  have hd : box M J ∩ K ⊆ D ∩ K :=
    fun _ h ↦ ⟨⟨(exp_pos _).trans_le h.1.2.1,h.1.2.2.2⟩,h.2⟩
  have hbox (q) (hq : q ∈ D ∩ K) (hh : L (center p) ≤ L q) : q ∈ box M J ∩ K :=
    ⟨box_mem hq.1 (hB q hq.1 hh).1 (hB q hq.1 hh).2,hq.2⟩
  have h₀ := hbox _ ⟨interior_subset (center_mem hp),hc⟩ le_rfl
  obtain ⟨_,_,hm⟩ := exists_measurable_product_argmax
    ((compact_box M J).inter_right hk) ⟨_,h₀⟩ (fun _ h ↦ density_nonneg (hd h).1)
    (density_usc.mono (fun _ h ↦ ⟨h.1,(hd h.2).1⟩)) n
  obtain ⟨hq,hmax⟩ := hm x
  refine ⟨_,hd hq,isMaxOn_iff.mpr fun z hz ↦ ?_⟩
  rcases le_total (L (center p)) (L z) with h|h
  · exact hmax (hbox z hz h)
  exact h.trans (hmax h₀)

theorem exists_restricted (hp : p ∈ directDomain) (hk : IsClosed K) (hc : center p ∈ K)
    (s : IIDSample P (law p)) :
    ∃ m : EstimatorSequence Ω V, ∀ n, 3 ≤ n → ∀ᵐ ω ∂P, Wins K s n ω (m.estimate n ω) := by
  have hcont (i : Fin 4) : Continuous (fun y : V ↦ y i) := PiLp.continuous_apply 2 _ i
  have hD : IsLocallyClosed D :=
    (isOpen_lt (continuous_const (y := (0 : ℝ))) (hcont 1)).isLocallyClosed.inter
      ((isClosed_Icc.preimage (hcont 2)).inter (isClosed_Icc.preimage (hcont 3))).isLocallyClosed
  let := (hD.inter hk.isLocallyClosed).locallyCompactSpace
  have hσ : IsSigmaCompact (D ∩ K) := isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance
  choose a ha hmax using exists_measurable_product_argmax_when_attained hσ
    ⟨_,interior_subset (center_mem hp),hc⟩ (fun _ h ↦ density_nonneg h.1)
    (density_usc.mono (prod_mono_right inter_subset_left))
  let obs (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  have hm (i : ℕ) : Measurable (obs i) := (s.law i).aemeasurable.measurable_mk
  refine ⟨⟨fun n ω ↦ a n (fun i ↦ obs i ω),
    fun n ↦ (ha n).comp (Measurable.of_eval fun i : Fin n ↦ hm i)⟩, fun n hn ↦ ?_⟩
  have he : ∀ᵐ ω ∂P, ∀ i, s.obs i ω = obs i ω :=
    ae_all_iff.mpr fun i ↦ (s.law i).aemeasurable.ae_eq_mk
  let _ : NullSingletonClass (law p) := by unfold law; infer_instance
  filter_upwards [he,Threshold.ae_injective_obs s] with ω hω hx
  let x : Fin n → ℝ := fun i ↦ obs i ω
  have hin : Function.Injective x := fun i j hij ↦ Fin.ext (hx
    ((hω i).trans (hij.trans (hω j).symm)))
  have heq : likelihood s n ω = fun z ↦ ∏ i, density (x i) z := by
    funext z
    unfold likelihood
    simp_rw [hω]
    exact (Fin.prod_univ_eq_prod_range (fun i ↦ density (obs i ω) z) n).symm
  unfold Wins
  rw [heq]
  exact ⟨(hmax n x).1,(hmax n x).2 (attained hp hk hc hn hin)⟩

theorem exists_choice (hp : p ∈ directDomain) (hk : IsClosed K) (hc : center p ∈ K)
    (s : IIDSample P (law p)) : ∃ m, Choice K s m := by
  obtain ⟨m,hm⟩ := exists_restricted hp hk hc s
  refine ⟨m,highProbability_iff.mpr (tendsto_const_nhds.congr' ?_)⟩
  filter_upwards [eventually_ge_atTop 3] with n hn
  exact (ae_iff.mp (hm n hn)).symm

theorem exists_full (hp : p ∈ directDomain) (s : IIDSample P (law p)) :
    ∃ m : EstimatorSequence Ω V, ∀ n, 3 ≤ n → ∀ᵐ ω ∂P,
      Wins univ s n ω (m.estimate n ω) ∧
      ((∃ q ∈ finiteChart, Wins univ s n ω q) ↔ m.estimate n ω ∈ finiteChart) := by
  obtain ⟨m,hm⟩ := SkewTHalfAttainment.lift_rule s
  obtain ⟨a,ha⟩ := exists_restricted hp isClosed_univ (mem_univ _) s
  refine ⟨m,fun n hn ↦ ?_⟩
  filter_upwards [hm n,ha n hn] with ω hw h
  simp only [Wins,inter_univ] at h ⊢
  obtain ⟨hd,ho,he⟩ := hw ⟨_,h⟩
  refine ⟨⟨hd,ho⟩,?_,fun hi ↦ ⟨_,hi,hd,ho⟩⟩
  rintro ⟨q,hi,_,hq⟩
  exact he.mp ⟨q,hi,hq⟩

theorem winners (hp : p ∈ directDomain) (s : IIDSample P (law p)) {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P, ∀ K : Set V, center p ∈ K → ∀ q,
      Wins K s i.1 i.2 q → q ∈ I ∧ dist (direct q) (target p) < ε := by
  obtain ⟨δ,hd,h⟩ := localize hp s he
  filter_upwards [h] with i hi K hc q hq
  have hb := baseline hp s i.1 i.2
  have hl := hq.2 (show center p ∈ D ∩ K from ⟨interior_subset (center_mem hp),hc⟩)
  exact hi q hq.1.1 (hb.trans_le hl)
    ((log_le_log hb hl).trans (le_add_of_nonneg_right (by positivity)))

theorem consistent (hp : p ∈ directDomain) {s : IIDSample P (law p)}
    {m : EstimatorSequence Ω V} (hc : center p ∈ K) (hm : Choice K s m) :
    Consistent P (fun n ω ↦ direct (m.estimate n ω)) (target p) := by
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε he
  have h := (hm.and (winners hp s he)).mono fun i hi ↦ (hi.2 K hc _ hi.1).2
  simpa only [not_lt] using highProbability_iff.mp h

end
end Asymptotics.SkewTFace
end
