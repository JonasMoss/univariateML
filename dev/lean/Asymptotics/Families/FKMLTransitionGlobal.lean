module

public import Asymptotics.Families.FKMLTransitionAbsorb
import all Asymptotics.Families.FKMLTransitionFit
import all Asymptotics.Families.FKMLTransitionCandidate
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Global held critical–fractional laws, issue #142 -/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
open Asymptotics.Face Asymptotics.FKMLGlobal Asymptotics.Endpoint
namespace Asymptotics.FKMLTransition

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ioo c 1) {f : Free} (hf : FKMLDouble.twoFree f)
    {Q : ℕ → Ω → Chart}

private theorem encode_bound {q : Chart} (n : ℕ)
    (hl : |q.1.2/q.2.1| ≤ 2) (hr : |2*t*q.1.2/q.2.2| ≤ 2) :
    ‖√(n:ℝ) • (encode t q).2‖ ≤ 2*‖shapeShift c t n (toChart c t q)‖ := by
  rw [norm_smul,shapeShift,norm_smul,mul_left_comm]
  apply mul_le_mul_of_nonneg_left _ (norm_nonneg _)
  have aux {a b : ℝ} (h : |a/b| ≤ 2) (x : ℝ) : |a*x/b|^2 ≤ 2^2*|x|^2 := by
    rw [mul_div_right_comm,abs_mul,← mul_pow]
    exact pow_le_pow_left₀ (by positivity) (mul_le_mul_of_nonneg_right h (abs_nonneg _)) _
  apply le_of_sq_le_sq _ (by positivity)
  rw [mul_pow,EuclideanSpace.norm_sq_eq,EuclideanSpace.norm_sq_eq,Fin.sum_univ_two,
    Fin.sum_univ_two,mul_add]
  simp only [norm_eq_abs]
  exact add_le_add (aux hl (q.2.1-c)) (aux hr (q.2.2-t))

theorem bounded_fit_of_subset {g : Free} (hsu : holds t g ⊆ holds t f)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t g Q)
    {R : ℝ} (hR : 0 < R) :
    ∃ B > (0:ℝ), R ≤ B ∧ ∀ᶠ i in highProbability P, DataBound s ht R i.1 i.2 →
      let p := coords ht hf i.1 (Q i.1 i.2)
      ‖p‖ ≤ B ∧ endCost s t i.1 i.2 p.1.1 p.1.2 ≤ B := by
  obtain ⟨D,hD,hu⟩ := localization_of_subset s ht hf hsu hm h hR
  let B := R + 2*D + ‖liftShape ht hf‖
  have hB : D ≤ B := by unfold B; linarith [norm_nonneg (liftShape ht hf)]
  refine ⟨B,hD.trans_le hB,by unfold B; linarith [norm_nonneg (liftShape ht hf)],?_⟩
  have ht0 : 0 < t := by linarith [ht.1]
  have hc := highProbability_tendsto (fit_consistent s ht hm h)
  have hl : ContinuousAt (fun q : Chart ↦ |q.1.2/q.2.1|) (trueParam c t) := by
    unfold trueParam
    fun_prop (disch := norm_num)
  have hr : ContinuousAt (fun q : Chart ↦ |2*t*q.1.2/q.2.2|) (trueParam c t) := by
    unfold trueParam
    fun_prop (disch := positivity)
  filter_upwards [hu,(hl.tendsto.comp hc).eventually (ge_mem_nhds (by
    norm_num [trueParam] : |(trueParam c t).1.2/(trueParam c t).2.1| < 2)),
    (hr.tendsto.comp hc).eventually (ge_mem_nhds (by
      simp only [trueParam]
      rw [show 2*t*c/t = 1 by field_simp]
      norm_num : |2*t*(trueParam c t).1.2/(trueParam c t).2.2| < 2)),
    highProbability_atTop P (small_size ht hD one_pos),
    highProbability_atTop P (eventually_gt_atTop 1)] with i hi h1 h2 hs hn hd
  let q := Q i.1 i.2
  let p := coords ht hf i.1 q
  obtain ⟨hx,hy,hz⟩ := hi hd
  have hl' : |p.1.1| ≤ D := (le_add_of_nonneg_right (abs_nonneg _)).trans hx
  have hr' : |p.1.2| ≤ D := (le_add_of_nonneg_left (abs_nonneg _)).trans hx
  have hu' : ‖√(i.1:ℝ) • (encode t q).1‖ ≤ 1 := by
    rw [norm_smul,norm_eq_abs,abs_of_nonneg (sqrt_nonneg _)]
    apply le_trans _ (hs _ _ hl' hr').2
    apply mul_le_mul_of_nonneg_left _ (sqrt_nonneg _)
    change ‖(toChart c t q).1‖ ≤ _
    rw [chart_coords ht hf hn q,Prod.norm_def,norm_eq_abs,norm_eq_abs]
    exact max_le (le_add_of_nonneg_right (abs_nonneg _)) (le_add_of_nonneg_left (abs_nonneg _))
  refine ⟨?_,hy.trans hB⟩
  change ‖p‖ ≤ B
  rw [Prod.norm_def,Prod.norm_def,norm_eq_abs,norm_eq_abs]
  refine max_le ((max_le hl' hr').trans hB) ?_
  change ‖√(i.1:ℝ) • ((encode t q).2 - liftShape ht hf (encode t q).1)‖ ≤ B
  rw [smul_sub,← map_smul]
  apply (norm_sub_le _ _).trans
  have ha := (encode_bound (q:=q) i.1 h1 h2).trans (mul_le_mul_of_nonneg_left hz (by norm_num))
  have hb := ((liftShape ht hf).le_opNorm _).trans
    (mul_le_mul_of_nonneg_left hu' (norm_nonneg _))
  exact (add_le_add ha hb).trans (by unfold B; linarith only [hR])

theorem bounded_fit (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q)
    {R : ℝ} (hR : 0 < R) :
    ∃ B > (0:ℝ), R ≤ B ∧ ∀ᶠ i in highProbability P, DataBound s ht R i.1 i.2 →
      let p := coords ht hf i.1 (Q i.1 i.2)
      ‖p‖ ≤ B ∧ endCost s t i.1 i.2 p.1.1 p.1.2 ≤ B :=
  bounded_fit_of_subset s ht hf (Subset.refl _) hm h hR

theorem upper_bound (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q) :
    UpperBound s ht hf Q := by
  intro ε he
  apply bounded_data s ht
  intro R hR
  obtain ⟨B,hB,hRB,hbdd⟩ := bounded_fit s ht hf hm h hR
  filter_upwards [hbdd,fit_event s ht hf hm h,project_max s ht (shapes t f),
    fixed_on_budget s ht (shapes t f) hB (half_pos he),shape_on_budget s ht hf hB (half_pos he),
    highProbability_atTop P (eventually_gt_atTop 1)] with i hi hp hmax hu hv hn hd
  let q := Q i.1 i.2
  let p := coords ht hf i.1 q
  obtain ⟨hb,hc⟩ := hi hd
  have hs : ‖(scores s t i.1 i.2).2‖ ≤ B :=
    (norm_snd_le (both s ht i.1 i.2).2).trans ((norm_snd_le _).trans (hd.1.trans hRB))
  have hx := hu p hp.1 hb hc
  have hy := hv p hp.1 hb hs hc
  have heq : trial ht hf i.1 p = q := hp.2.1
  rw [fitted,heq] at hy
  have hm' : value s t i.1 i.2 p ≤ value s t i.1 i.2 (optimum s ht (shapes t f) i.1 i.2) :=
    hmax.2.1 hp.1
  suffices logGain s t i.1 i.2 q ≤ value s t i.1 i.2 p + ε by
    dsimp only
    linarith only [this,hm']
  rw [split_gain s ht hf hn]
  dsimp only [p,fixedValue,value] at *
  linarith only [(abs_lt.mp hx).2,(abs_lt.mp hy).2]

include hf in
theorem global_mle (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q) :
    TendstoInDistribution (fun n w ↦ physicalCoords t n (Q n w)) atTop
      (fun z : Input ↦ (project ht (shapes t f) (bothReport t z)).1)
      (fun _ ↦ P) (experiment t) :=
  limit_of_upper s ht hf hm h (upper_bound s ht hf hm h)

include hf in
theorem exists_global_mle :
    ∃ m : EstimatorSequence Ω Chart, GlobalFit s t f m.estimate ∧
      (∀ᵐ w ∂P, Tendsto (fun n ↦ m.estimate n w) atTop (𝓝 (trueParam c t))) ∧
      TendstoInDistribution (fun n w ↦ physicalCoords t n (m.estimate n w)) atTop
        (fun z : Input ↦ (project ht (shapes t f) (bothReport t z)).1)
        (fun _ ↦ P) (experiment t) := by
  obtain ⟨m,h,hc⟩ := exists_fit s ht f
  exact ⟨m,h,hc,global_mle s ht hf (fun n ↦ (m.measurable_estimate n).aemeasurable) h⟩

end Asymptotics.FKMLTransition
