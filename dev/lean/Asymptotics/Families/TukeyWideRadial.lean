module

public import Asymptotics.Families.TukeyBoundedCap
import all Asymptotics.Families.TukeyBoundedCap
public import Asymptotics.Families.TukeyLambdaHeldMuConfine
import all UnivariateML.Family.TL3HeldMu

set_option linter.style.header false

/-! # Radial bounds for wide Tukey shape intervals

A lower bound `-A` on shape gives a common tail exponent `1 + 1/A` for
`A ≥ 1`. This exponent suffices for both volume integrability on compact
sets and likelihood exclusion at escaping locations and scales.

## Deviations

The nuisance exclusion takes integrability of the true log density as
input and concerns a fixed lower shape bound. Escape to minus infinity
requires separate control.
-/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular

open UnivariateML.LocScaleTukeyLambda (weight)
open UnivariateML.TLHeldScale (Q)

private theorem tail_power {A l a u : ℝ} (hA : 1 ≤ A)
    (ha : 0 < a) (ha' : a ≤ 1) (he : 2 * a = 1 + 1 / A)
    (hl : -A ≤ l) (hl' : l ≤ -1) (hu : u ∈ Ioo (0 : ℝ) 1) :
    weight l u * (1+(Q l u)^2)^a ≤ 513 := by
  have hn : 0 < -l := by linarith
  have hA' : 0 < A := by linarith
  let z := Q l u
  have hz : 0 < 1+z^2 := by positivity
  by_cases h : |z| ≤ 2
  · have h2 := pow_le_pow_left₀ (abs_nonneg _) h 2
    rw [sq_abs] at h2
    have hw := UnivariateML.TL3HeldMu.fitted_weight_bounds
      (show l ≤ 1 by linarith) (Ioo_subset_Icc_self hu)
    calc
      _ ≤ (1/2:ℝ) * (1+z^2)^a :=
        mul_le_mul_of_nonneg_right hw.2 (rpow_nonneg hz.le _)
      _ ≤ (1/2:ℝ) * (1+z^2)^((1:ℝ)) :=
        mul_le_mul_of_nonneg_left
          (rpow_le_rpow_of_exponent_le (by nlinarith) ha') (by norm_num)
      _ ≤ _ := by rw [rpow_one]; linarith
  have hz' : 0 < |z| := by linarith
  have hratio : 2/|z| ≤ 1 := (div_le_one hz').mpr (by linarith)
  have hpow : 2*a ≤ (1-l)/(-l) := by
    rw [he, show (1-l)/(-l)=1+1/(-l) by field_simp [show l ≠ 0 by linarith]; ring]
    gcongr
    linarith
  have hw : weight l u ≤ (2/|z|)^(2*a) := by
    calc
      _ ≤ ((2/(-l))/|z|)^((1-l)/(-l)) :=
        UnivariateML.TL3HeldMu.local_power_bound hn (by linarith)
          (by linarith) (by linarith) hu (abs_pos.mp hz')
      _ ≤ (2/|z|)^((1-l)/(-l)) := by
        apply rpow_le_rpow (by positivity) _ (div_nonneg (by linarith) hn.le)
        gcongr
        exact div_le_self (by norm_num) (by linarith)
      _ ≤ _ := rpow_le_rpow_of_exponent_ge (by positivity) hratio hpow
  have h2 := pow_le_pow_left₀ (by norm_num : (0:ℝ) ≤ 2) (le_of_not_ge h) 2
  rw [sq_abs] at h2
  have hb : (2/|z|)^2 * (1+z^2) ≤ 5 := by
    rw [div_pow,sq_abs,div_mul_eq_mul_div]
    exact (div_le_iff₀ (by linarith : 0 < z^2)).mpr (by linarith)
  calc
    _ ≤ (2/|z|)^(2*a)*(1+z^2)^a :=
      mul_le_mul_of_nonneg_right hw (rpow_nonneg hz.le _)
    _ = ((2/|z|)^2 * (1+z^2))^a := by
      rw [rpow_mul (by positivity : 0 ≤ 2/|z|),rpow_two,mul_rpow (by positivity) hz.le]
    _ ≤ (5:ℝ)^a := rpow_le_rpow (by positivity) hb ha.le
    _ ≤ (5:ℝ)^(1:ℝ) := rpow_le_rpow_of_exponent_le (by norm_num) ha'
    _ ≤ _ := by norm_num

/-- Uniform radial control for all shapes from `-A` through the uniform alias. -/
theorem wide_density_radial {A : ℝ} (hA : 1 ≤ A) :
    ∃ a : ℝ, 1/2 < a ∧ ∀ q ∈ wideDomain, -A ≤ q 2 → ∀ x : ℝ,
      density x q ≤ 513 / (q 1 * (1+((x-q 0)/q 1)^2)^a) := by
  let a := (1+1/A)/2
  have hA' : 0 < A := by linarith
  have ha : 1/2 < a := by dsimp [a]; linarith [show 0 < 1/A by positivity]
  have ha' : a ≤ 1 := by dsimp [a]; linarith [div_le_self zero_le_one hA]
  refine ⟨a,ha,?_⟩
  intro q hq hl x
  have hs := hq.1
  by_cases h : -1 ≤ q 2
  · apply (density_radial ⟨hs,h,hq.2⟩ x).trans
    apply div_le_div_of_nonneg_left (by norm_num) (by positivity)
    apply mul_le_mul_of_nonneg_left _ hs.le
    exact (rpow_le_rpow_of_exponent_le
      (by nlinarith : 1 ≤ 1+((x-q 0)/q 1)^2) ha').trans_eq (rpow_one _)
  obtain ⟨u,hu,he,hd⟩ := negative_density_graph hq (by linarith) x
  rw [hd,←he]
  apply (le_div_iff₀ (by positivity)).mpr
  rw [←mul_assoc,div_mul_cancel₀ _ hs.ne']
  exact tail_power hA (by linarith) ha' (by dsimp [a]; ring) hl (by linarith) hu

/-- A single continuous volume-integrable envelope on any compact
parameter set, even when the set includes the uniform alias. -/
theorem wide_compact_envelope {K : Set V} (hK : IsCompact K) (hw : K ⊆ wideDomain) :
    ∃ g : ℝ → ℝ, Continuous g ∧ Integrable g ∧ (∀ x, 0 ≤ g x) ∧
      ∀ x, ∀ q ∈ K, density x q ≤ g x := by
  obtain ⟨A,hA⟩ := hK.bddAbove_image (f:=fun q : V ↦ -q 2) (by fun_prop)
  obtain ⟨a,ha,hr⟩ := wide_density_radial (le_max_left 1 A)
  have ha' : 0 < a := by linarith
  let B (q : V) := 2*(1+(q 0)^2+(q 1)^2)
  have hB (q : V) : 0 < B q := by unfold B; positivity
  have hc : ContinuousOn (fun q : V ↦ 513 / q 1 * (B q)^a) K := by
    apply ContinuousOn.mul
    · exact continuousOn_const.div (PiLp.continuous_apply 2 _ 1).continuousOn
        fun q hq ↦ (hw hq).1.ne'
    · exact (show Continuous B by unfold B; fun_prop).rpow_const
        (fun q ↦ Or.inl (hB q).ne') |>.continuousOn
  obtain ⟨C,hC⟩ := hK.bddAbove_image hc
  refine ⟨fun x ↦ |C| *(1+x^2)^(-a),?_,?_,fun x ↦ by positivity,?_⟩
  · exact continuous_const.mul ((show Continuous (fun x : ℝ ↦ 1+x^2) by fun_prop).rpow_const
      (fun x ↦ Or.inl (by positivity)))
  · simpa using (StudentCommon.kernel_integrable_shift (m:=0) (t:=1) ha one_pos).const_mul |C|
  intro x q hq
  have hs := (hw hq).1
  have hl : -(max 1 A) ≤ q 2 := by
    have he : -q 2 ≤ A := hA (mem_image_of_mem _ hq)
    linarith [le_max_right 1 A]
  let z := (x-q 0)/q 1
  have h1 : x = q 0+q 1*z := by dsimp [z]; field_simp [hs.ne']; ring
  have h2 : 1+x^2 ≤ B q*(1+z^2) := by
    rw [h1]
    dsimp [B]
    nlinarith only [sq_nonneg (q 0-q 1*z),sq_nonneg z,sq_nonneg (q 0),
      sq_nonneg (q 1),mul_nonneg (sq_nonneg (q 0)) (sq_nonneg z)]
  have h3 : 513/q 1 * (B q)^a ≤ |C| :=
    le_trans (hC (mem_image_of_mem _ hq)) (le_abs_self _)
  have h4 := hB q
  calc
    _ ≤ 513 / (q 1 * (1+z^2)^a) := hr q (hw hq) hl x
    _ = 513 / q 1 * (B q)^a / (B q*(1+z^2))^a := by
      rw [mul_rpow h4.le (by positivity)]
      field_simp
    _ ≤ |C| / (1+x^2)^a := by
      gcongr
    _ = _ := by dsimp only; rw [rpow_neg (by positivity),div_eq_mul_inv]


variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Location-scale confinement with any fixed finite lower shape bound.
The auxiliary truth index is separate from all competitors, allowing
the truth itself to lie outside the shape strip. -/
theorem wide_nuisance_excludes {p : V} (hp : p ∈ wideDomain) (hl : p 2 < 1)
    (hlog : Integrable (fun x ↦ Real.log (density x p)) (law p))
    (sample : IIDSample P (law p)) {A : ℝ} (hA : 1 ≤ A) :
    ∃ M H : ℝ, 0 ≤ M ∧ 0 ≤ H ∧
      Excludes P (extendedMeanGap sample (fun x ↦ Real.log (density x p)) logE)
        ({q ∈ wideDomain | -A ≤ q 2} \ {q | |q 0| ≤ M ∧ |Real.log (q 1)| ≤ H}) (1/2) := by
  have hcap : p ∈ boundedCap (p 2) := ⟨hp,le_rfl⟩
  let := boundedCap_probability hl hcap
  obtain ⟨a,ha,hr⟩ := wide_density_radial hA
  have ha' : 0 < a := by linarith
  let S := {q ∈ wideDomain | -A ≤ q 2}
  let R := fun (x : ℝ) (q : V) ↦ log 513 - log (q 1) - a * StudentSmallDf.tailPenalty x (project q)
  have hdom (x : ℝ) (q : V) (hq : q ∈ S) : logE x q ≤ (R x q : EReal) := by
    have hs := hq.1.1
    have h := logE_le_log hq.1 (by positivity) (hr q hq.1 hq.2 x)
    apply h.trans
    rw [EReal.coe_le_coe_iff, Real.log_div (by norm_num) (by positivity),
      Real.log_mul hs.ne' (by positivity), Real.log_rpow (by positivity)]
    have hb : StudentSmallDf.tailPenalty x (project q) ≤ Real.log (1+((x-q 0)/q 1)^2) := by
      change Real.log (1+((x-q 0)*Real.exp (-Real.log (q 1)))^2/2) ≤ _
      rw [Real.exp_neg,Real.exp_log hs,←div_eq_mul_inv]
      exact Real.log_le_log (by positivity) (by nlinarith [sq_nonneg ((x-q 0)/q 1)])
    unfold R
    linarith only [mul_le_mul_of_nonneg_left hb ha'.le]
  have hpeak := wide_fitted_density_peak hp
  obtain ⟨b,hb,hb'⟩ := exists_between ((div_lt_one ha').mpr ha)
  have hb0 := lt_trans (by positivity : (0:ℝ) < (1/2)/a) hb
  have hba : 1/2 < a*b := by rw [mul_comm]; exact (div_lt_iff₀ ha').mp hb
  obtain ⟨e,he,he'⟩ := exists_between (sub_pos.mpr hb')
  have hbe : b+e < 1 := by linarith
  obtain ⟨M,hM,hbulk⟩ := StudentNuisance.bulkWeight_mean (ν:=law p) hbe
  obtain ⟨d,hd,haway⟩ := StudentNuisance.awayWeight_mean (by positivity [hp.1])
    (boundedTruth_interval_bound hl hcap hpeak) hbe
  let L := fun (x : ℝ) (q : Option V) ↦ q.elim (Real.log (density x p)) (R x)
  let proj := fun (q : Option V) ↦ q.elim (project p) project
  have hm := Real.measurable_log.comp (boundedCap_fixed_density_continuous hl hcap).measurable
  obtain ⟨m,H,hm',hH,G,hG,h⟩ := StudentNuisance.nuisance_exclusion sample L none
    (some '' S) proj hm hlog (B:=log 513) ha' (by rintro x _ ⟨q,hq,rfl⟩; exact le_rfl)
    hb0 he hba hM hd hbulk haway
  have hex : Excludes P (fun n ω q ↦ empiricalMean sample (fun x ↦ log (density x p)) n ω -
      empiricalMean sample (fun x ↦ R x q) n ω)
      (S \ {q | |q 0| ≤ m ∧ |log (q 1)| ≤ H}) 1 :=
    ⟨G,hG,fun n ω hw q hq ↦ h n ω hw (some q) ⟨mem_image_of_mem _ hq.1,hq.2⟩⟩
  have h' := hex.extended_of_dom sample (L:=logE) (ae_of_all _ fun x q hq ↦ hdom x q hq.1)
  rw [min_eq_right (by norm_num : (1:ℝ)/2 ≤ 1)] at h'
  exact ⟨m,H,hm',hH,h'⟩

end Asymptotics.TukeyLambdaRegular
