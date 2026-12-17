module

public import Asymptotics.Families.GedPhysicalScore
public import Asymptotics.Threshold.Uniform
import all Asymptotics.Threshold.Uniform

set_option linter.style.header false

/-! # Affine transport of fixed-skew GED maxima at uniform truth

Both the finite likelihood and the uniform likelihood change by the
same constant. The held mean transforms together with the interval.

## Deviations

The skew fraction is fixed in the open unit interval. The parameter
stores the mean, the mean-chart span and reciprocal shape in [0,1].
-/

@[expose] public section
open Set MeasureTheory ProbabilityTheory Real
namespace Asymptotics.GedAffine
open GedPhysical Threshold Twopiece3SgedUniformChart

variable {L B r : ℝ} {held : Bool} {n : ℕ} {x : Fin n → ℝ} {q : Param}

noncomputable def standard (L B y : ℝ) := (y - L) / B
noncomputable def unit (L B : ℝ) (p : Param) : Param :=
  ((standard L B p.1.1, p.1.2 / B), p.2)
noncomputable def restore (L B : ℝ) (p : Param) : Param :=
  ((L + B * p.1.1, B * p.1.2), p.2)

theorem unit_restore (L : ℝ) (hB : 0 < B) (p : Param) :
    unit L B (restore L B p) = p := by
  simp [unit, restore, standard, mul_div_cancel_left₀ _ hB.ne']

theorem restore_unit (L : ℝ) (hB : 0 < B) (p : Param) :
    restore L B (unit L B p) = p := by
  simp [unit, restore, standard, mul_div_cancel₀ _ hB.ne']

theorem uniform (L : ℝ) (hB : 0 < B) :
    (uniformLaw L (L + B)).map (standard L B) = uniformLaw 0 1 := by
  have hm : Measurable (standard L B) := by unfold standard; fun_prop
  let := uniformLaw_probability (show L < L + B by linarith)
  let := uniformLaw_probability (show (0:ℝ) < 1 by norm_num)
  let := (Measure.isProbabilityMeasure_map_iff hm.aemeasurable
    (μ := uniformLaw L (L + B))).mpr inferInstance
  have H (t : ℝ) : (uniformLaw L (L + B)).map (standard L B) (Ioi t) =
      uniformLaw 0 1 (Ioi t) := by
    have he : standard L B ⁻¹' Ioi t ∩ Ioo L (L + B) =
        Ioo (L + B * max t 0) (L + B) := by
      ext y
      simp only [standard, mem_inter_iff, mem_preimage, mem_Ioi, mem_Ioo,
        lt_div_iff₀ hB, mul_max_of_nonneg _ _ hB.le, mul_zero, add_max, add_zero, max_lt_iff]
      constructor
      · rintro ⟨h,h',h''⟩
        exact ⟨⟨by linarith,h'⟩,h''⟩
      · rintro ⟨⟨h,h'⟩,h''⟩
        exact ⟨by linarith,h',h''⟩
    have hu : Ioi t ∩ Ioo (0:ℝ) 1 = Ioo (max t 0) 1 := by
      ext; simp [max_lt_iff,and_assoc]
    rw [Measure.map_apply hm measurableSet_Ioi]
    unfold uniformLaw
    rw [smul_apply,smul_apply,Measure.restrict_apply (hm measurableSet_Ioi),
      Measure.restrict_apply measurableSet_Ioi,he,hu,volume_Ioo,volume_Ioo,add_sub_cancel_left,
      sub_zero, ENNReal.ofReal_one,inv_one,one_smul,smul_eq_mul,mul_comm,← div_eq_mul_inv,
      ← ENNReal.ofReal_div_of_pos hB]
    congr 1
    field_simp
    ring
  apply Measure.ext_of_Iic
  intro t
  rw [← compl_Ioi, measure_compl measurableSet_Ioi (measure_ne_top _ _),
    measure_compl measurableSet_Ioi (measure_ne_top _ _), H, measure_univ, measure_univ]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

noncomputable def sample (hB : 0 < B) (s : IIDSample P (uniformLaw L (L + B))) :
    IIDSample P (uniformLaw 0 1) where
  obs i := standard L B ∘ s.obs i
  independent := s.independent.comp (fun _ => standard L B)
    (fun _ => by unfold standard; fun_prop)
  law i := (show HasLaw (standard L B) (uniformLaw 0 1) (uniformLaw L (L + B))
    from ⟨by unfold standard; fun_prop, uniform L hB⟩).comp (s.law i)

/-- Feasibility in the original data units, with the true mean held if requested. -/
def admissible (held : Bool) (m : ℝ) (x : Fin n → ℝ) (p : Param) :=
  0 < p.1.2 ∧ 0 ≤ p.2 ∧ p.2 ≤ 1 ∧ (held = true → p.1.1 = m) ∧
    (p.2 = 0 → ∀ i, |x i - p.1.1| ≤ p.1.2 / 2)

def globalFit (r : ℝ) (held : Bool) (m : ℝ) (x : Fin n → ℝ) (p : Param) :=
  admissible held m x p ∧ ∀ q, admissible held m x q → score r x q ≤ score r x p

theorem cover (hB : 0 < B) (y m d : ℝ) :
    |standard L B y - standard L B m| ≤ d / B / 2 ↔ |y - m| ≤ d / 2 := by
  rw [standard,standard,← sub_div,sub_sub_sub_cancel_right,abs_div,abs_of_pos hB,
    div_right_comm d B,div_le_div_iff_of_pos_right hB]

theorem admissible_iff (hB : 0 < B) :
    feasible held (standard L B ∘ x) (unit L B q) ↔ admissible held (L + B / 2) x q := by
  have hm : standard L B q.1.1 = 1 / 2 ↔ q.1.1 = L + B / 2 := by
    rw [standard, div_eq_iff hB.ne']
    constructor <;> intro h <;> linarith
  simp only [feasible,domain,mem_ofPred_eq,unit,div_pos_iff_of_pos_right hB,Function.comp_apply,hm,
    cover hB,admissible,and_assoc]

private theorem edge_eq (r L : ℝ) (hB : 0 < B) (p : Param) (y : ℝ) :
    edge r (standard L B y) (unit L B p) = edge r y p := by
  have hb : breadth (unit L B p) = breadth p / B := by
    simp only [breadth,unit]; ring
  have hj : GedPhysical.join r (unit L B p) = standard L B (GedPhysical.join r p) := by
    rw [GedPhysical.join,hb,GedPhysical.join]
    simp only [unit,standard]; ring
  rw [edge,hj,hb,standard,standard,← sub_div,sub_sub_sub_cancel_right,edge]
  have he (u : ℝ) : distance r (u / B) = distance r u / B := by
    unfold distance
    have hm (v : ℝ) : max (v / B) 0 = max v 0 / B := by
      simp only [div_eq_mul_inv, max_mul_of_nonneg _ _ (inv_pos.mpr hB).le, zero_mul]
    rw [← neg_div, hm, hm]
    ring
  rw [he,div_div_div_cancel_right₀ hB.ne']

theorem score_eq (hB : 0 < B) (hr : r ∈ Ioo (0 : ℝ) 1)
    (hq : admissible held (L + B / 2) x q) :
    score r (standard L B ∘ x) (unit L B q) = score r x q + n * log B := by
  have hp := ((admissible_iff hB).mpr hq).1
  have hd : q ∈ domain false := ⟨hq.1,hq.2.1,hq.2.2.1,by simp⟩
  have hc : cap n (unit L B q) = cap n q + n * log B := by
    simp only [cap,unit]
    rw [div_mul_eq_mul_div,log_div (mul_pos hq.1 (factor_pos hq.2.1)).ne' hB.ne']
    ring
  rcases hq.2.1.eq_or_lt with ht | ht
  · rw [score_hard r ht.symm,score_hard r (show (unit L B q).2 = 0 from ht.symm),hc]
  rw [GedPhysical.score_eq hr hp ht,GedPhysical.score_eq hr hd ht,hc]
  simp only [Function.comp_apply, edge_eq r L hB, show (unit L B q).2 = q.2 from rfl]
  ring

theorem win_iff (hB : 0 < B) (hr : r ∈ Ioo (0 : ℝ) 1) :
    win r held (standard L B ∘ x) (unit L B q) ↔ globalFit r held (L + B / 2) x q := by
  constructor
  · rintro ⟨hp,h⟩
    have hq := (admissible_iff hB).mp hp
    refine ⟨hq,fun p h' => ?_⟩
    have H := h _ ((admissible_iff hB).mpr h')
    rwa [score_eq hB hr h',score_eq hB hr hq,add_le_add_iff_right] at H
  · rintro ⟨hp,h⟩
    refine ⟨(admissible_iff hB).mpr hp,fun p h' => ?_⟩
    obtain ⟨p,rfl⟩ := (show Function.Surjective (unit L B) from
      fun p => ⟨restore L B p,unit_restore L hB p⟩) p
    have ha := (admissible_iff hB).mp h'
    rw [score_eq hB hr ha,score_eq hB hr hp]
    exact add_le_add_left (h p ha) _

end Asymptotics.GedAffine
