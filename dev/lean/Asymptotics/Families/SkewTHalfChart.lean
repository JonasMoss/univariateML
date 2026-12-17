module

public import Asymptotics.Families.SkewTHalfMoments
public import Asymptotics.Families.SkewTHalfRegret
public import Asymptotics.Families.SkewTHalfWin
import Asymptotics.ExpFamily.DataTransform

set_option linter.style.header false

/-! # Standardizing the hard half-Student likelihood

Observation scaling removes the physical scale from the half-Student
sample. In the coordinates log scale and inverse degrees of freedom,
the nuisance scores and their information are unchanged. The optimized
support endpoint is the standardized minimum. The hard log likelihood
then equals the ordinary Student objective plus a known constant.

## Deviations

These are exact identities for positive sample size and positive scale.
The likelihood identity concerns the hard reference at the sample
minimum with the specified nuisance parameters.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal

namespace Asymptotics.SkewTHalfChart

open HalfStudentFiniteTruth (Q H H_cont)
open TwoPieceStudentRegular (V)
open HalfSkewStudentConfine (D)
open Threshold (sampleMin)
open SkewTHalfMoments SkewTHalfRegret SkewTHalfWin
open SkewTHalfLocalization (low)
open Twopiece4GedProfilePath (first first_le first_witness)
open Face.StudentT (logDensity standardizeObservation standardizeParameter logDensity_standardize)

variable {b t : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

/-- Simultaneous scaling of every observation in the support. -/
theorem unit_law (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) :
    MeasurePreserving (fun x ↦ x/b) (Q b t) (Q 1 t) := by
  let e : ℝ ≃ᵐ ℝ :=
    { toFun := fun x ↦ x/b
      invFun := fun x ↦ x*b
      left_inv := fun x ↦ div_mul_cancel₀ x hb.ne'
      right_inv := fun x ↦ mul_div_cancel_right₀ x hb.ne'
      measurable_toFun := by change Measurable (fun x : ℝ ↦ x/b); fun_prop
      measurable_invFun := by change Measurable (fun x : ℝ ↦ x*b); fun_prop }
  have hv : (volume : Measure ℝ).map e = ENNReal.ofReal b • volume := by
    change (volume : Measure ℝ).map (fun x ↦ x/b) = _
    simp_rw [div_eq_mul_inv]
    rw [Real.map_volume_mul_right (inv_ne_zero hb.ne'), inv_inv, abs_of_pos hb]
  refine ⟨by fun_prop, ?_⟩
  let f := fun x ↦ ENNReal.ofReal (H b t x)
  have hf : Measurable f := (H_cont ht).measurable.ennreal_ofReal
  unfold Q
  rw [← withDensity_indicator measurableSet_Ioi, ← withDensity_indicator measurableSet_Ioi]
  change (volume.withDensity ((Ioi 0).indicator f)).map e = _
  rw [IIDSample.map_withDensity_equiv e (hf.indicator measurableSet_Ioi), hv,
    withDensity_smul_measure, ← withDensity_smul' _ _ ENNReal.ofReal_ne_top]
  apply withDensity_congr_ae
  apply ae_of_all
  intro x
  change ENNReal.ofReal b * (Ioi (0 : ℝ)).indicator f (x*b) = _
  by_cases hx : 0 < x
  · rw [indicator_of_mem (show x*b ∈ Ioi (0 : ℝ) from mul_pos hx hb),
      indicator_of_mem (show x ∈ Ioi (0 : ℝ) from hx)]
    unfold f
    rw [← ENNReal.ofReal_mul hb.le]
    congr 1
    simp only [H, mul_div_cancel_right₀ _ hb.ne', div_one]
    field_simp
  · rw [indicator_of_notMem (show x*b ∉ Ioi (0 : ℝ) from
        not_lt.mpr (mul_nonpos_of_nonpos_of_nonneg (not_lt.mp hx) hb.le)),
      indicator_of_notMem (show x ∉ Ioi (0 : ℝ) from hx), mul_zero]

noncomputable def unit (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) (s : IIDSample P (Q b t)) :
    IIDSample P (Q 1 t) where
  obs i ω := s.obs i ω / b
  independent := s.independent.comp (fun _ x ↦ x/b) (fun _ ↦ by fun_prop)
  law i := (show HasLaw (fun x ↦ x/b) (Q 1 t) (Q b t) from
    ⟨(unit_law hb ht).measurable.aemeasurable, (unit_law hb ht).map_eq⟩).comp (s.law i)

theorem score_eq (_hb : 0 < b) (_ht : t ∈ Icc (0 : ℝ) 1) (x : ℝ) :
    score b t x = score 1 t (x/b) := by
  simp only [score, HalfTMin.nuisanceScore, HalfTMin.finiteScore, sub_zero, div_one]

section
variable {d : ℕ}
local notation "op" => Matrix.toEuclideanCLM (n := Fin d) (𝕜 := ℝ)

private theorem matrix_eq {A B : Matrix (Fin d) (Fin d) ℝ}
    (ha : A.IsHermitian) (hb : B.IsHermitian)
    (h : ∀ v : EuclideanSpace ℝ (Fin d),
      ⟪op A v, v⟫ = ⟪op B v, v⟫) :
    A = B := by
  apply Matrix.toEuclideanCLM.injective
  apply ContinuousLinearMap.ext
  intro x
  apply ext_inner_right ℝ
  intro y
  have hxy := h (x+y)
  simp only [map_add, inner_add_left, inner_add_right] at hxy
  have hs {J : Matrix (Fin d) (Fin d) ℝ} (hj : J.IsHermitian) :
      ⟪op J y, x⟫ = ⟪op J x, y⟫ :=
    (information_inner_comm hj y x).trans (real_inner_comm _ _)
  rw [hs ha, hs hb] at hxy
  change ⟪op A x, y⟫ = ⟪op B x, y⟫
  linarith only [hxy, h x, h y]

end

theorem info_eq (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) : info b t = info 1 t := by
  have h := scoreMoments hb ht
  have h' := scoreMoments one_pos ht
  refine matrix_eq h.posDef.isHermitian h'.posDef.isHermitian (fun v ↦ ?_)
  rw [← h.variance, ← h'.variance]
  simp_rw [score_eq hb ht]
  exact (unit_law hb ht).variance_fun_comp (f := fun x ↦ ⟪score 1 t x, v⟫)
    (h'.square_integrable v).aemeasurable

noncomputable def chart (b m : ℝ) (q : V) : EuclideanSpace ℝ (Fin 3) :=
  WithLp.toLp 2 ![m, log (q 1 / b), q 3]

theorem min_eq (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) (s : IIDSample P (Q b t))
    {n : ℕ} (hn : 0 < n) (ω : Ω) :
    sampleMin (unit hb ht s) n ω = low n (data s n ω) / b := by
  rw [low, dite_eq_left hn, sampleMin, dite_eq_left (Finset.nonempty_range_iff.mpr hn.ne')]
  apply le_antisymm
  · obtain ⟨i,hi⟩ := first_witness hn (data s n ω)
    rw [hi]
    exact Finset.inf'_le (fun j ↦ (unit hb ht s).obs j ω) (Finset.mem_range.mpr i.isLt)
  · apply Finset.le_inf'
    intro i hi
    exact div_le_div_of_nonneg_right
      (first_le hn (data s n ω) ⟨i,Finset.mem_range.mp hi⟩) hb.le

theorem hard_term (hb : 0 < b) {q : V} (hq : q ∈ D) (m x : ℝ) :
    log (H (q 1) (q 3) (x-m)) =
      logDensity (x/b) (chart b (m/b) q) + log (2/b) := by
  have hr := hq.1
  let p : EuclideanSpace ℝ (Fin 3) := WithLp.toLp 2 ![0,0,q 3]
  have hp : standardizeParameter (m/b) (log (q 1/b)) (chart b (m/b) q) = p := by
    simp [chart, standardizeParameter, p]
  have hx : standardizeObservation (m/b) (log (q 1/b)) (x/b) = (x-m)/q 1 := by
    rw [standardizeObservation, exp_neg, exp_log (div_pos hr hb)]
    field_simp
  rw [logDensity_standardize (m/b) (log (q 1/b)), hp, hx, H,
    log_mul (by positivity) (HalfStudentNormalConfine.kernel_pos _ _).ne',
    log_div two_ne_zero hr.ne', log_div hr.ne' hb.ne', log_div two_ne_zero hb.ne']
  change log 2 - log (q 1) + log (exp (logDensity ((x-m)/q 1) p)) = _
  rw [log_exp]
  ring

theorem hard_eq (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) (s : IIDSample P (Q b t))
    {n : ℕ} (hn : 0 < n) (ω : Ω) {q : V} (hq : q ∈ D) :
    hardLog n (data s n ω) q =
      HalfTMin.objective n (fun i ↦ (unit hb ht s).obs i ω)
        (chart b (sampleMin (unit hb ht s) n ω) q) + (n : ℝ)*log (2/b) := by
  rw [hardLog_eq hn _ hq, min_eq hb ht s hn ω, low, dite_eq_left hn]
  simp_rw [hard_term hb hq, Finset.sum_add_distrib, Finset.sum_const,
    Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
  rw [HalfTMin.objective, ← Fin.sum_univ_eq_sum_range]
  rfl

end Asymptotics.SkewTHalfChart
