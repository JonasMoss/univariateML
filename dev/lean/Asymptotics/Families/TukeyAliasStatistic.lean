module

public import Asymptotics.Families.TukeyAliasOptimum
import all Asymptotics.Families.TukeyWideAttain
import all Asymptotics.Families.TukeyLambdaBase
import all Asymptotics.Families.TukeyAliasScore
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Measurable twice log likelihood gain over the best uniform fit

## Deviations

The fitted log likelihood is totalized using the principal fit outside
the wide domain and EReal.toReal for infinite values. Neither convention
is used at a successful localized maximum.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular.Alias
open Threshold TukeyUniformShapeScore

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {μ σ l : ℝ} {k : ℕ}

open Classical in
def empiricalRadius (F : Prop) (U : IIDSample P (uniformLaw 0 1)) (n : ℕ) (ω : Ω) :=
  if F then sampleMax U n ω - sampleMin U n ω
  else max (1-2*sampleMin U n ω) (2*sampleMax U n ω-1)

omit [IsProbabilityMeasure P] in
theorem empirical_eq (F : Prop) (U : IIDSample P (uniformLaw 0 1)) {n : ℕ}
    (hn : 0 < n) (ω : Ω) :
    empiricalRadius F U n ω = bestRadius F (centered U ω) n := by
  obtain ⟨c, h, H⟩ := hull_exists F (centered U ω) hn
  rw [H.best]
  let L := sampleMin U n ω
  let R := sampleMax U n ω
  have lo (i) (hi : i < n) : L ≤ U.obs i ω := by
    by_contra! hh
    exact (lt_irrefl _ ((lt_sampleMin_iff U hn ω _).mp hh i hi))
  have up (i) (hi : i < n) : U.obs i ω ≤ R := by
    by_contra! hh
    exact (lt_irrefl _ ((sampleMax_lt_iff U hn ω _).mp hh i hi))
  have hl : c-h ≤ 2*L-1 := by
    by_contra! hh
    obtain ⟨x,hx',hx''⟩ := exists_between (show L < (1+c-h)/2 by linarith)
    have hu := hx'
    apply hu.not_ge
    apply le_of_lt
    apply (lt_sampleMin_iff U hn ω _).mpr
    intro i hi
    have hx := (abs_le.mp (H.cover i hi)).1
    unfold centered at hx
    linarith
  have hr : 2*R-1 ≤ c+h := by
    by_contra! hh
    obtain ⟨x,hx'',hx'⟩ := exists_between (show (1+c+h)/2 < R by linarith)
    have hu := hx'
    apply hu.not_ge
    apply le_of_lt
    apply (sampleMax_lt_iff U hn ω _).mpr
    intro i hi
    have hx := (abs_le.mp (H.cover i hi)).2
    unfold centered at hx
    linarith
  unfold empiricalRadius
  split
  next hf =>
    have hh := H.least (L+R-1) (R-L) (fun h' ↦ (h' hf).elim) (by
      intro i hi
      unfold centered
      exact abs_le.mpr ⟨by linarith [lo i hi], by linarith [up i hi]⟩)
    change R-L = h
    linarith [abs_nonneg (L+R-1-c)]
  next hf =>
    have hc := H.center hf
    let r := max (1-2*L) (2*R-1)
    have hh := H.least 0 r (fun _ ↦ rfl) (by
      intro i hi
      unfold centered
      exact abs_le.mpr ⟨by linarith [lo i hi, show 1-2*L ≤ r from le_max_left _ _],
        by linarith [up i hi, show 2*R-1 ≤ r from le_max_right _ _]⟩)
    change r = h
    exact le_antisymm (max_le (by linarith) (by linarith)) (by linarith [abs_nonneg (0-c)])

open Classical in
def valid (q : V) : ↥wideDomain :=
  if h : q ∈ wideDomain then ⟨q,h⟩ else ⟨principal 0 1, one_pos, le_rfl⟩

theorem valid_measurable : Measurable valid := by
  classical
  have hD : MeasurableSet wideDomain :=
    (measurableSet_lt measurable_const (PiLp.continuous_apply 2 _ 1).measurable).inter
      (measurableSet_le (PiLp.continuous_apply 2 _ 2).measurable measurable_const)
  have hh : (fun x ↦ (valid x).val) = fun x ↦ if x ∈ wideDomain then x else principal 0 1 := by
    funext x; unfold valid; split <;> simp_all
  exact (show Measurable (fun x ↦ (valid x).val) by
    rw [hh]; exact Measurable.ite hD measurable_id measurable_const).subtype_mk

variable (hσ : 0 < σ) (hl : l = 1 ∨ l = 2) (X : IIDSample P (boundedQuantileLaw μ σ l))
    (e : Fin k ↪ Fin 3) (q : ℕ → Ω → V)

def twiceGain (n : ℕ) (ω : Ω) :=
  2*((value (fun i ↦ X.obs i ω) n (valid (q n ω))).toReal -
    base n (σ/l) (empiricalRadius (0 ∈ range e) (unitSample hσ hl X) n ω))

omit [IsProbabilityMeasure P] in
theorem twiceGain_eq {n : ℕ} (hn : 0 < n) {ω : Ω}
    (hw : wins e μ (σ / l) (fun i ↦ X.obs i ω) n (q n ω)) :
    twiceGain hσ hl X e q n ω = gainOverUniform e (σ/l) (fun i ↦ X.obs i ω)
      (centered (unitSample hσ hl X) ω) n (q n ω) := by
  have hq := trialDomain_wide e hw.1.1
  rw [twiceGain, empirical_eq _ _ hn, valid, dite_eq_left hq]
  rfl

omit [IsProbabilityMeasure P] in
theorem twiceGain_measurable (hq : ∀ n, Measurable (q n)) (n : ℕ) :
    AEMeasurable (twiceGain hσ hl X e q n) P := by
  let U := unitSample hσ hl X
  have hr : AEMeasurable (empiricalRadius (0 ∈ range e) U n) P := by
    have hl' := aemeasurable_sampleMin U n
    have hu : AEMeasurable (sampleMax U n) P := (aemeasurable_sampleMin (reflectedSample U) n).neg
    unfold empiricalRadius
    split
    · exact hu.sub hl'
    exact (aemeasurable_const.sub (hl'.const_mul 2)).sup ((hu.const_mul 2).sub_const 1)
  let f := fun z : (Fin n → ℝ) × ↥wideDomain ↦ ∑ i, logE (z.1 i) z.2
  have hf : UpperSemicontinuous f := by
    apply upperSemicontinuousOn_univ_iff.mp
    have hc := wide_chart_usc (f := id) (D := wideDomain) continuousOn_id
      (mapsTo_id _) (Subset.refl _) n
    exact hc.comp (continuous_fst.prodMk (continuous_subtype_val.comp continuous_snd)).continuousOn
      (fun z _ ↦ ⟨trivial, z.2.property⟩)
  have hx : AEMeasurable (fun ω (i : Fin n) ↦ X.obs i ω) P :=
    AEMeasurable.of_eval fun i ↦ (X.law i).aemeasurable
  have hm := (measurable_ereal_toReal.comp hf.measurable).comp_aemeasurable
    (hx.prodMk (valid_measurable.comp (hq n)).aemeasurable)
  have hL : AEMeasurable (fun ω ↦ (value (fun i ↦ X.obs i ω) n (valid (q n ω))).toReal) P := by
    apply hm.congr
    exact ae_of_all _ fun ω ↦ congrArg EReal.toReal
      (Fin.sum_univ_eq_sum_range (fun i ↦ logE (X.obs i ω) (valid (q n ω))) n)
  exact (hL.sub ((Real.measurable_log.comp_aemeasurable
    ((hr.const_mul (σ/l)).const_mul 2)).const_mul (-(n:ℝ)))).const_mul 2

end Asymptotics.TukeyLambdaRegular.Alias
end
end
