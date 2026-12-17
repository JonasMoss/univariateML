module

public import Asymptotics.Families.NIGIGHeldComparison
public import Asymptotics.Families.NIGIGHeldReject
public import Asymptotics.Families.NIGIGHeldAttain
public import Asymptotics.Families.NIGIGAway
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact selection at the held-location positive-rate IG boundary

The projected quadratic solution excludes IG winners on the positive
branch. On the negative branch the noise chord excludes all ordinary
winners, including those arbitrarily close to zero noise.

## Deviations

The data are oriented distances from the true threshold. The conclusion
holds for measurable consequences of the simultaneous comparison over
all fits. Ties within the selected branch are permitted.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGIGHeld
open NIGContinuationIGLaw NIGContinuationIGScoreMoments NIGIGExpansion
open NIGIGSelect (data data_ll)
open NIGLevySelect (Finite IGWin)
open NIGSecondIGTrace (chart)
open NIGDistinctEscape (nigLog)
open Face (highProbability highProbability_of_bounded highProbability_of_away
  highProbability_of_ae_imp)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {h t ε a M : ℝ}

omit [IsProbabilityMeasure P] in
private theorem positive (hh : 0 < h) (ht : 0 < t) (s : IIDSample P (law h t))
    {n : ℕ} {ω : Ω} (ha : 0 < a) (hz : a ≤ signal s n ω)
    (he : ∀ c, Win (data s n ω) c → Close s n ω a false c)
    {c : Param} (hw : Win (data s n ω) c) (hc : c.2.2.2 = 0) : False := by
  have hl := (PiLp.norm_apply_le _ 2).trans_lt (he c hw).1
  change |√(n:ℝ)*c.2.2.2 - project s n ω 2| < a at hl
  have hv : project s n ω 2 = max 0 (signal s n ω) :=
    (NIGNoiseDecision.solution (held_scoreMoments hh ht).posDef 2 _).2.2.2.2.1
  rw [hv,hc,max_eq_right (ha.le.trans hz),mul_zero,zero_sub,abs_neg,abs_of_pos (ha.trans_le hz)]
    at hl
  exact hz.not_gt hl

omit [IsProbabilityMeasure P] in
private theorem finite_base (hh : 0 < h) (ht : 0 < t) (s : IIDSample P (law h t))
    {n : ℕ} {ω : Ω} (hy : ∀ j, 0 < s.obs j ω) {p : Param}
    (hw : NIGLevySelect.RawFinite true 0 (data s n ω) p) :
    base s n ω ≤ sampleLogLikelihood s nigLog n ω p := by
  have hb := likelihood_le (n:=n) hh ht (show (0:ℝ) ≤ 0 from le_rfl) (by simp)
    (fun j ↦ s.obs j ω) (fun j _ ↦ hy j)
    (B:=sampleLogLikelihood s nigLog n ω p) (fun q hq ↦ by
      simpa only [data_ll,sampleLogLikelihood] using hw.2 q hq)
  simpa only [base,logModel,↓reduceIte,sub_zero] using hb

omit [IsProbabilityMeasure P] in
private theorem weaken {s : IIDSample P (law h t)} {n : ℕ} {ω : Ω} {b : Bool} {c : Param}
    (hc : Close s n ω ε b c) (he : ε ≤ a) : Close s n ω a b c :=
  ⟨hc.1.trans_le he,hc.2.trans_le he⟩

private theorem bounded_exact (hh : 0 < h) (ht : 0 < t) (s : IIDSample P (law h t))
    (he : 0 < ε) (ha : 0 < a) (hM : 0 < M) :
    ∃ D : ℕ × Ω → Prop, (∀ᶠ i in highProbability P, D i) ∧
      ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, D (n, ω) → a ≤ |signal s n ω| →
        ‖normalizedScore s (score h t) n ω‖ ≤ M → Exact s n ω ε := by
  obtain ⟨R,hR,D,hD,hr⟩ := rate hh ht s hM
  obtain ⟨δ,hd,hrj⟩ := reject hh ht hR ha s
  let b := min ε (min δ a)
  have hb : 0 < b := by unfold b; positivity
  refine ⟨D,hD,?_⟩
  filter_upwards [hr,hrj,attain hh ht hR s,comparison hh ht s M hR hb,ae_data hh ht s]
    with ω hr hrj hat hcomp hy
  filter_upwards [hr,hrj,hat,hcomp,hy,eventually_gt_atTop 0] with n hr hrj hat hcomp hy hn
  intro hi hz hm
  have hB := hr hi hm
  have hw := hat hB.1
  have hnear := hcomp hB hm
  have hf (c) (hc : Win (data s n ω) c) : Close s n ω b false c := hnear false c hc
  have hi' : Close s n ω b true (refit (data s n ω)) := hnear true _ (by rfl)
  have he' := win_coordinate (data s n ω) hn (fun j ↦ hy.1 j) hw
  have hnz := abs_pos.mp (ha.trans_le hz)
  refine ⟨?_,?_,hnz,fun c hc ↦ weaken (hf c hc) (min_le_left _ _),
    weaken hi' (min_le_left _ _)⟩
  all_goals
    rcases le_abs.mp hz with hpos | hneg
    · have hno : ¬IGWin true 0 (data s n ω) := by
        intro h
        obtain ⟨c,hc,h0⟩ := he'.2.mp h
        exact positive hh ht s ha hpos
          (fun c hc ↦ weaken (hf c hc) ((min_le_right _ _).trans (min_le_right _ _))) hc h0
      first
      | exact iff_of_true (hw.resolve_right hno) (ha.trans_le hpos)
      | exact iff_of_false hno (ha.trans_le hpos).not_gt
    · have hn' : signal s n ω ≤ -a := by linarith
      have hno : ¬Finite true 0 (data s n ω) := by
        rintro ⟨p,hp⟩
        obtain ⟨hp',hpR⟩ := hB.1 p hp.1 (finite_base hh ht s hy.1 hp)
        have hnear' := (hf (chart p) (Or.inl ⟨p,hp,rfl⟩)).1
        exact hrj hn' p hp' hpR
          (hnear'.trans_le ((min_le_right _ _).trans (min_le_left _ _))) hp
      have hlt := hn'.trans_lt (neg_neg_of_pos ha)
      first
      | exact iff_of_false hno hlt.not_gt
      | exact iff_of_true (hw.resolve_left hno) hlt

theorem of_exact (hh : 0 < h) (ht : 0 < t) (s : IIDSample P (law h t))
    {ε : ℝ} (he : 0 < ε) {D : ℕ × Ω → Prop}
    (hd : ∀ n, NullMeasurableSet {ω | D (n, ω)} P)
    (hD : ∀ n ω, Exact s n ω ε → D (n, ω)) :
    ∀ᶠ i in highProbability P, D i := by
  have hz := (scoreMoments hh ht).clt s
  have hx := ((held_scoreMoments hh ht).clt s).continuous_comp
    (NIGNoiseDecision.continuous_inward (heldInformation h t) 2)
  apply highProbability_of_bounded (boundedInProbability_of_limit hz)
  intro M hM
  apply highProbability_of_away hx (NIGNoiseDecision.signs s (held_scoreMoments hh ht) 2).1
  intro a ha
  obtain ⟨C,hC,hc⟩ := bounded_exact hh ht s he ha hM
  refine highProbability_of_ae_imp hC ?_ ?_
  · intro n
    have ha' : NullMeasurableSet {ω | a ≤ |signal s n ω|} P := by
      have hs : AEMeasurable (signal s n) P := hx.forall_aemeasurable n
      simpa only [Real.norm_eq_abs] using (nullMeasurableSet_le aemeasurable_const hs.norm :
        NullMeasurableSet {ω | a ≤ ‖signal s n ω‖} P)
    have hm : NullMeasurableSet {ω | ‖normalizedScore s (score h t) n ω‖ ≤ M} P :=
      (hz.forall_aemeasurable n).norm.nullMeasurable measurableSet_Iic
    simp only [imp_iff_not_or,ofPred_or]
    exact ha'.compl.union (hm.compl.union (hd n))
  · filter_upwards [hc] with ω hw
    filter_upwards [hw] with n hn hn' hs hm
    exact hD n ω (hn hn' hs hm)

end Asymptotics.NIGIGHeld
