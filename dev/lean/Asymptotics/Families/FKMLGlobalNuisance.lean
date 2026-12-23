module

public import Asymptotics.Families.FKMLGlobalRadial
public import Asymptotics.Families.StudentNuisance
import all Asymptotics.Confine.AffinityWindow
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Location and scale confinement on the fitted FKML square

The common radial bound allows a single application of the Student
location and scale confinement argument across the entire fitted square.

## Deviations
Confinement assumes measurability of the true density.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Asymptotics.FKMLFractional
namespace Asymptotics.FKMLGlobal

variable {q : Chart} {t r : ℝ}

private def project (q : Chart) : StudentCommon.V :=
  WithLp.toLp 2 ![q.1.1,log q.1.2,0]

private def upper (x : ℝ) (q : Chart) :=
  log 33 - log q.1.2 - StudentSmallDf.tailPenalty x (project q)

private theorem logE_le_upper (hq : q ∈ domain) (x : ℝ) :
    logE x q ≤ (upper x q : EReal) := by
  have hs := hq.1
  unfold logE AffinityWindow.logL
  split
  · exact bot_le
  rename_i h
  have hpos := lt_of_le_of_ne (density_nonneg hq x) (Ne.symm h)
  rw [EReal.coe_le_coe_iff]
  apply (Real.log_le_log hpos (density_radial hq x)).trans
  rw [Real.log_div (by norm_num) (by positivity),Real.log_mul hs.ne' (by positivity)]
  have hb : StudentSmallDf.tailPenalty x (project q) ≤ Real.log (1+((x-q.1.1)/q.1.2)^2) := by
    change Real.log (1+((x-q.1.1)*Real.exp (-Real.log q.1.2))^2/2) ≤ _
    rw [Real.exp_neg,Real.exp_log hs,←div_eq_mul_inv]
    exact Real.log_le_log (by positivity) (by nlinarith [sq_nonneg ((x-q.1.1)/q.1.2)])
  unfold upper
  linarith

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The entire fitted square outside a fixed location/log-scale rectangle
is separated from truth by half a log unit per observation with high probability. -/
theorem nuisance_excludes (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (hm : Measurable (fun x ↦ density x (trueParam t r)))
    (sample : IIDSample P (gapLaw t r)) :
    ∃ M H : ℝ, 0 ≤ M ∧ 0 ≤ H ∧
      Excludes P (extendedMeanGap sample (fun x ↦ log (density x (trueParam t r))) logE)
        (domain \ {q | |q.1.1| ≤ M ∧ |log q.1.2| ≤ H}) (1/2) := by
  have hi := true_log_integrable ht hr hm
  have hbe : (3:ℝ)/4 + 1/8 < 1 := by norm_num
  obtain ⟨M,hM,hbulk⟩ := StudentNuisance.bulkWeight_mean (ν:=gapLaw t r) hbe
  obtain ⟨d,hd,haway⟩ := StudentNuisance.awayWeight_mean one_pos (interval_bound ht hr) hbe
  let T := fun x ↦ log (density x (trueParam t r))
  let L := fun (x : ℝ) (q : Option Chart) ↦ q.elim (T x) (upper x)
  let proj := fun (q : Option Chart) ↦ q.elim (project (trueParam t r)) project
  obtain ⟨m,H,hm',hH,G,hG,h⟩ := StudentNuisance.nuisance_exclusion sample L none
    (some '' domain) proj (Real.measurable_log.comp hm) hi (B:=log 33) one_pos
    (by rintro x _ ⟨q,hq,rfl⟩; rw [one_mul]; exact le_rfl)
    (b:=3/4) (e:=1/8) (by norm_num) (by norm_num) (by norm_num) hM hd hbulk haway
  have hex : Excludes P (fun n ω q ↦ empiricalMean sample T n ω -
      empiricalMean sample (fun x ↦ upper x q) n ω)
      (domain \ {q | |q.1.1| ≤ m ∧ |log q.1.2| ≤ H}) 1 :=
    ⟨G,hG,fun n ω hw q hq ↦ h n ω hw (some q) ⟨mem_image_of_mem _ hq.1,hq.2⟩⟩
  have h' := hex.extended_of_dom sample (L:=logE)
    (ae_of_all _ fun x q hq ↦ logE_le_upper hq.1 x)
  rw [min_eq_right (by norm_num : (1:ℝ)/2 ≤ 1)] at h'
  exact ⟨m,H,hm',hH,h'⟩

end Asymptotics.FKMLGlobal
