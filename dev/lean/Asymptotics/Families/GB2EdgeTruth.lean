module

public import Asymptotics.Families.GB2EdgeGlobal
import Mathlib.Analysis.SpecialFunctions.Log.Deriv

set_option linter.style.header false

/-! # Likelihood ratio against fully specified one-sided truth

Twice the gain over the unit exponential adds three terms. In the
limit they are twice the edge gain, twice the first arrival, and the
square of the independent standard Gaussian bulk fluctuation.

## Deviations

As for the global joint law, inputs are sorted standardized log
excesses. The statistic adds the profiled hard gain to the reported
edge gain. Its value on samples where an opposite orientation wins
can be arbitrary without affecting the limit.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Edge
open LeftGammaJointRace
noncomputable section

private def factor (t : ℝ) := if t = 0 then 1 else 2 * (t - log (1+t)) / t^2

private theorem factor_eq (t : ℝ) : factor t * t^2 = 2 * (t - log (1+t)) := by
  by_cases h : t = 0
  · simp [h]
  rw [factor,ite_eq_right h,div_mul_cancel₀ _ (pow_ne_zero _ h)]

private theorem factor_limit : Tendsto factor (𝓝 0) (𝓝 1) := by
  have ht : Tendsto (fun t : ℝ ↦ 2 * |t| / (1 - |t|)) (𝓝 0) (𝓝 0) := by
    simpa [Pi.div_def] using (((tendsto_id (x := 𝓝 (0:ℝ))).abs.const_mul 2).div
      ((tendsto_id (x := 𝓝 (0:ℝ))).abs.const_sub 1) (by norm_num))
  rw [Metric.tendsto_nhds]
  intro ε hε
  have hu : ∀ᶠ t : ℝ in 𝓝 0, |t| < 1 :=
    (continuous_abs.continuousAt).eventually (gt_mem_nhds (by simp))
  filter_upwards [hu, ht.eventually (gt_mem_nhds hε)] with t h ht'
  rw [Real.dist_eq]
  apply lt_of_le_of_lt _ ht'
  by_cases hz : t = 0
  · simp [hz,factor]
  have hb := abs_log_sub_add_sum_range_le (x := -t) (by rwa [abs_neg]) 2
  norm_num [Finset.sum_range_succ] at hb
  apply le_of_mul_le_mul_right _ (sq_pos_of_ne_zero hz)
  calc
    _ = 2 * |-t + t^2/2 + log (1+t)| := by
      nth_rw 1 [← abs_of_nonneg (sq_nonneg t)]
      rw [← abs_mul,sub_mul,factor_eq,
        ← abs_neg,← abs_of_pos (show (0:ℝ) < 2 by norm_num),← abs_mul]
      congr 1
      ring
    _ ≤ 2 * (|t|^3 / (1-|t|)) := mul_le_mul_of_nonneg_left hb (by norm_num)
    _ = _ := by rw [pow_succ, sq_abs]; ring

def startValue {n : ℕ} (y : Fin n → ℝ) := if hn : 0 < n then (n:ℝ) * y ⟨0,hn⟩ else 0

def centeredMean {n : ℕ} (y : Fin n → ℝ) := ((∑ i, y i) - startValue y) / n

/-- Twice the likelihood gain over the fully specified unit exponential. -/
def truthLR {n : ℕ} (y : Fin n → ℝ) (v : Statistic) :=
  2 * (v.2.1.2.2.2.1 + startValue y + n * (centeredMean y - 1 - log (centeredMean y)))

/-- Exact finite sample identity on the chart. The true log likelihood
on nonnegative standardized observations is minus their sum. -/
theorem truthLR_eq {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) (r : ℝ) (q : Option Trial)
    (hs : (∑ i, y i) - startValue y ≠ 0) :
    let z := fun i ↦ y i - y ⟨0,hn⟩
    let score := chartScore z r
    let hard := chartScore z (n / ∑ i, z i) none
    truthLR y (startValue y, report r (fun t ↦ score t - hard) q, r) =
      2 * (score q - (-(∑ i, y i))) := by
  intro z score hard
  have hn' : (n:ℝ) ≠ 0 := by positivity
  have he : ∑ i, z i = (∑ i, y i) - startValue y := by
    unfold z
    rw [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,
      nsmul_eq_mul,startValue,dite_eq_left hn]
  have hh : hard = -(n:ℝ) * log (centeredMean y) - n := by
    unfold hard
    rw [chartScore,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,
      Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum,he,div_mul_cancel₀ _ hs,
      centeredMean,log_div hn' hs,log_div hs hn']
    ring
  have hr : (report r (fun t ↦ score t - hard) q).2.2.2.1 = score q - hard := by
    cases q <;> rfl
  simp only [truthLR,hr]
  rw [hh,centeredMean]
  field_simp
  ring

private theorem start_row (x : Path) {n : ℕ} (hn : 0 < n) : startValue (row n x) = x 0 := by
  rw [startValue,dite_eq_left hn]
  exact congrArg Prod.fst (ranks_eq x hn)

private theorem mean_row (x : Path) (n : ℕ) :
    centeredMean (row n x) = (∑ i ∈ Finset.range n, excess (marks x) n i) / n := by
  cases n with
  | zero => simp [centeredMean]
  | succ n =>
    have hn := Nat.succ_pos n
    have hz (i : Fin (n+1)) : excess (marks x) (n+1) i = row (n+1) x i - row (n+1) x ⟨0,hn⟩ := by
      rw [excess,div_eq_iff (by positivity),mul_comm]
      exact (congrFun (congrArg Prod.snd (ranks_eq x hn)) i).symm
    rw [← Fin.sum_univ_eq_sum_range (excess (marks x) (n+1)),
      centeredMean,startValue,dite_eq_left hn]
    simp_rw [hz]
    rw [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]

private theorem mean_bulk (x : Path) {n : ℕ} (hn : 0 < n) :
    √(n:ℝ) * (centeredMean (row n x) - 1) = bulk n x - x 0 / √(n:ℝ) := by
  rw [mean_row,bulk]
  cases n with
  | zero => omega
  | succ n =>
    unfold excess
    rw [depth_sum]
    simp only [marks, OrderedArrivals.times, zero_add, Finset.sum_range_one]
    have hp : 0 < ((n+1:ℕ):ℝ) := by positivity
    field_simp
    rw [sq_sqrt hp.le]
    ring

private def inputs (f : ∀ n : ℕ, (Fin n → ℝ) → Statistic) (n : ℕ) (x : Path) :=
  let y := row n x
  ((f n y).2.1.2.2.2.1, startValue y, factor (centeredMean y - 1), x 0 / √(n:ℝ))

private def total (d : (ℝ × ℝ × ℝ × ℝ) × ℝ) :=
  2 * (d.1.1 + d.1.2.1) + d.1.2.2.1 * (d.2 + d.1.2.2.2)^2

private theorem total_eq (f : ∀ n : ℕ, (Fin n → ℝ) → Statistic) (n : ℕ) (x : Path) :
    total (inputs f n x, -bulk n x) = truthLR (row n x) (f n (row n x)) := by
  by_cases hn : 0 < n
  · have hh := factor_eq (centeredMean (row n x) - 1)
    rw [add_sub_cancel] at hh
    simp only [total,inputs,truthLR,
      show -bulk n x + x 0 / √(n:ℝ) = -(bulk n x - x 0 / √(n:ℝ)) by ring,
      ← mean_bulk x hn,neg_sq,mul_pow,
      sq_sqrt (Nat.cast_nonneg n)]
    linarith only [congrArg (fun t ↦ (n:ℝ)*t) hh]
  · have h : n = 0 := by omega
    simp [h,total,inputs,truthLR,bulk]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P (expMeasure 1)) (f : ∀ n : ℕ, (Fin n → ℝ) → Statistic)

private theorem start_meas (n : ℕ) : Measurable (startValue (n := n)) := by
  unfold startValue
  split_ifs <;> fun_prop

theorem truth_law_of_exact (hm : ∀ n, Measurable (f n))
    (hf : ∀ᵐ x ∂stdExpSpace, ExactFit (fun n ↦ f n ∘ row n) x) :
    TendstoInDistribution (fun n ω ↦ truthLR (OrderedArrivals.ordered s n ω)
      (f n (OrderedArrivals.ordered s n ω))) atTop
      (fun z : Path × ℝ ↦ 2 * ((winner z.1).2.2.2.1 + z.1 0) + z.2^2)
      (fun _ ↦ P) (stdExpSpace.prod (gaussianReal 0 1)) := by
  let Y (x : Path) := ((winner x).2.2.2.1, x 0, (1:ℝ), (0:ℝ))
  have hy : Measurable Y := by
    have := winner_measurable
    unfold Y
    fun_prop
  have hfac : Measurable factor := Measurable.ite (measurableSet_eq_fun
    measurable_id measurable_const) measurable_const (by fun_prop)
  have hm' (n : ℕ) : Measurable (inputs f n) := by
    have hr := row_measurable n
    have hstart := start_meas n
    unfold inputs
    dsimp only
    unfold centeredMean
    fun_prop
  have ht : ∀ᵐ x ∂stdExpSpace, Tendsto (fun n ↦ inputs f n x) atTop (𝓝 (Y x)) := by
    filter_upwards [arrival_ae,ae_unique,hf] with x ha hu hc
    obtain ⟨q,hq,hw⟩ := winner_spec x ha
    have hg := hc.converges ha hu hq
    rw [← hw] at hg
    have h0 : Tendsto (fun n ↦ startValue (row n x)) atTop (𝓝 (x 0)) :=
      tendsto_const_nhds.congr' ((eventually_gt_atTop 0).mono fun _ hn ↦ (start_row x hn).symm)
    have h1 : Tendsto (fun n ↦ centeredMean (row n x) - 1) atTop (𝓝 0) := by
      simp_rw [mean_row]
      simpa using (mean_excess ha).sub_const 1
    have h2 : Tendsto (fun n : ℕ ↦ x 0 / √(n:ℝ)) atTop (𝓝 0) :=
      tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
    exact hg.snd_nhds.snd_nhds.snd_nhds.fst_nhds.prodMk_nhds
      (h0.prodMk_nhds ((factor_limit.comp h1).prodMk_nhds h2))
  have hl := LeftEMGEdgeJoint.joint_moving hy (fun n ↦ (hm' n).aemeasurable) ht
  have ho := hl.continuous_comp (show Continuous total by unfold total; fun_prop)
  have hd (n) := (ordered_law s n).comp
    (show Measurable (fun y ↦ truthLR y (f n y)) by
      have := start_meas n
      unfold truthLR centeredMean
      fun_prop)
  have hc : TendstoInDistribution (fun n x ↦ truthLR (row n x) (f n (row n x))) atTop
      (fun z : Path × ℝ ↦ 2 * ((winner z.1).2.2.2.1 + z.1 0) + z.2^2)
      (fun _ ↦ stdExpSpace) (stdExpSpace.prod (gaussianReal 0 1)) := by
    apply ho.congr
    · exact fun n ↦ ae_of_all _ (total_eq f n)
    · filter_upwards with z
      simp [total,Y]
  exact ⟨fun n ↦ (hd n).aemeasurable_fst, hc.aemeasurable_limit,
    hc.tendsto.congr fun n ↦ Subtype.ext (hd n).map_eq.symm⟩

theorem truth_law (hm : ∀ n, Measurable (f n)) (hf : GlobalFit s f) :
    TendstoInDistribution (fun n ω ↦ truthLR (OrderedArrivals.ordered s n ω)
      (f n (OrderedArrivals.ordered s n ω))) atTop
      (fun z : Path × ℝ ↦ 2 * ((winner z.1).2.2.2.1 + z.1 0) + z.2^2)
      (fun _ ↦ P) (stdExpSpace.prod (gaussianReal 0 1)) :=
  truth_law_of_exact s f hm (exact_ae s f hf)

end
end Asymptotics.GB2Edge
end
