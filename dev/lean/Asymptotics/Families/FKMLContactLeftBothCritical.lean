module

public import Asymptotics.Families.FKMLContactBothInput
import Mathlib.Tactic

set_option linter.style.header false

/-! # The critical opposite endpoint with both FKML shapes free, issue #142

Solving the width equation controls the scale on events where the two
shape fluctuations are bounded. This improves the critical rate bound
to an approximation by the reference root.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLCritical Asymptotics.Face
open Asymptotics.Endpoint Asymptotics.Edge
namespace Asymptotics.FKMLContact

local notation "c" => (1/2:ℝ)

private theorem scale_from_shapes {a b e Y σ : ℝ} (ha : a ∈ Icc c 1)
    (hb : 1/4 ≤ b) (hy : Y = c*(e+σ/a-1+σ/b)-1) :
    |σ-1| ≤ 2*|Y|+|e|+2*|a-1|+8*|b-c| := by
  have ha₀ : 0 < a := by linarith [ha.1]
  have hb₀ : 0 < b := by linarith
  have hx : 1 ≤ 1/a+1/b := le_add_of_le_of_nonneg
    ((le_div_iff₀ ha₀).mpr (by linarith [ha.2])) (by positivity)
  apply (le_mul_of_one_le_right (abs_nonneg _) hx).trans
  rw [← abs_of_pos (zero_lt_one.trans_le hx),← abs_mul]
  have he : (σ-1)*(1/a+1/b) = 2*Y-e+(a-1)/a+2*(b-c)/b := by
    rw [hy]
    field_simp
    ring
  rw [he]
  apply (abs_add_le _ _).trans
  apply add_le_add
  · apply (abs_add_le _ _).trans
    apply add_le_add
    · apply (abs_sub _ _).trans
      rw [abs_mul,abs_of_pos (by norm_num : (0:ℝ) < 2)]
    rw [abs_div,abs_of_pos ha₀,div_le_iff₀ ha₀]
    linarith only [mul_le_mul_of_nonneg_left ha.1 (abs_nonneg (a-1))]
  rw [abs_div,abs_mul,abs_of_pos hb₀,abs_of_pos (by norm_num : (0:ℝ) < 2),div_le_iff₀ hb₀]
  linarith only [mul_le_mul_of_nonneg_left hb (abs_nonneg (b-c))]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {Q : ℕ → Ω → Chart} {f : Free}

theorem both_critical_close (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s c f Q) (hfast : f.fast = true) (hslow : f.slow = true)
    (hfree : f.loc = true ∨ f.scale = true)
    (htight : BoundedInProbability P (fun n w ↦
      (√(n:ℝ)*(spanShape s c Q n w-1),√(n:ℝ)*((Q n w).2.2-c)))) :
    Tendsto (fun i ↦ profileRate c i.1*bothShift c (Q i.1 i.2) -
      reference (rightGaps s 1 c) i.1 i.2) (highProbability P) (𝓝 0) := by
  have ht : c ∈ Ico c 1 := ⟨le_rfl,by norm_num⟩
  have hZ := boundedInProbability_of_limit ((reference_joint s).continuous_comp continuous_snd)
  rw [Metric.tendsto_nhds]
  intro ε hε
  apply highProbability_of_bounded (raw_tight s ht)
  intro B hB
  apply highProbability_of_bounded htight
  intro R hR
  let k := min (1/4) (ε/128/(1+B))
  have hk : k ∈ Ioc (0:ℝ) (1/4) := ⟨by unfold k; positivity,min_le_left _ _⟩
  obtain ⟨D,hD,hc⟩ := both_compare s ht hm h hfast hslow hfree
    (Z:=reference (rightGaps s 1 c)) hZ hk
  have hs : k*(1+B) ≤ ε/128 := (le_div_iff₀ (by positivity : 0 < 1+B)).mp (min_le_right _ _)
  have hd := half_pos hε
  have hh := hc _ hd _ (show 0 < ε/2/4 by positivity) B hB (ε/64) (by positivity) (by linarith)
  have hl := (sqrt_div_profileRate ht).const_mul (D*(3+11*R))
  rw [mul_zero] at hl
  have hsqrt := tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
  filter_upwards [hh,free_critical s hd,highProbability_atTop P (profileRate_pos c),
    highProbability_atTop P (hl.eventually (ge_mem_nhds (by positivity : 0 < ε/64))),
    highProbability_atTop P (hsqrt.eventually (eventually_ge_atTop (4*R))),
    slice_max s (by norm_num : c ∈ Ico (-1:ℝ) 1) hm h hfast hfree,
    both_root_small s ht hm h hfast hslow hfree one_pos]
    with i hi hroot hr hl' hnr hy hsmall hu hraw
  rw [← mul_div_assoc,div_le_iff₀ hr] at hl'
  simp only [Prod.norm_def,norm_eq_abs,abs_mul,abs_of_nonneg (sqrt_nonneg _),max_le_iff] at hu
  let q := Q i.1 i.2
  let a := spanShape s c Q i.1 i.2
  let r := √(i.1:ℝ)
  change r*|a-1| ≤ R ∧ r*|q.2.2-c| ≤ R at hu
  change 4*R ≤ r at hnr
  have hr₀ : 0 < r := by linarith
  have hb : 1/4 ≤ q.2.2 := by
    apply le_of_mul_le_mul_left _ hr₀
    linarith only [hnr,hu.2,mul_le_mul_of_nonneg_left (neg_le_abs (q.2.2-c)) hr₀.le]
  have hloc : q.1.1 = fixedEdge s c i.1 i.2 + q.1.2/a := by
    exact (sub_eq_iff_eq_add.mp (show q.1.1-q.1.2/a = fixedEdge s c i.1 i.2 from hy.2.2.2.1))
  have hσ := scale_from_shapes (show a ∈ Icc c 1 from ⟨hy.2.2.1,hy.1.1.2.1.2⟩) hb
    (σ:=q.1.2) (e:=fixedEdge s c i.1 i.2) (Y:=bothShift c q) (by unfold bothShift; rw [hloc])
  have hm' : r*(|q.1.2-1|+(1-a)) ≤ 3+11*R := by
    change r*|fixedEdge s c i.1 i.2| ≤ 1 ∧ r*|bothShift c q| ≤ 1 at hsmall
    linarith only [mul_le_mul_of_nonneg_left hσ hr₀.le,hu.1,hu.2,hsmall.1,hsmall.2,
      mul_le_mul_of_nonneg_left (neg_le_abs (a-1)) hr₀.le]
  have ha := mul_le_mul_of_nonneg_left hm' (show 0 ≤ D*r by positivity)
  rw [← mul_assoc,mul_assoc D,show r*r = (i.1:ℝ) from mul_self_sqrt (by positivity)] at ha
  have hh' := hi hraw (ha.trans (by unfold r; linarith only [hl']))
  simp only [profileRate,↓reduceIte] at hh' ⊢
  rw [Real.dist_eq,sub_zero,← show 2*(ε/2) = ε by ring]
  exact hh' hroot.1 hroot.2

end Asymptotics.FKMLContact
