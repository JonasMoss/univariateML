module

public import Asymptotics.Families.EdgeBothLaplace
import all Asymptotics.Families.EdgeBothLapJoin

set_option linter.style.header false

/-! # Sharp broad-width and skew limits at half Laplace

The exact shape decision reduces the variance equation to the unit circle.
The narrow width has rate n while the broad width has rate n squared.
Both errors and the likelihood gain use the very same arrival.

## Deviations

The skew coordinate is the square root of the narrow-to-broad width
ratio in oriented units. It vanishes at the hard support.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

local notation "N" => (fun u ↦ log (powerScale u))
local notation "S" => bothSet powerHalf 0 1
local notation "L" => power 1

variable {s : IIDSample P (powerHalf 1)} {D A : ℕ → Ω → ℝ} {r : ℕ → Ω → JointParam}

private theorem lap_variance {n : ℕ} {x : Fin n → ℝ} {d a : ℝ} {z : JointParam}
    (hf : LineExact L N powPhi 1 1 1 S x d a z) (hs : LapSelected x d a z) :
    exp (jointTrial 1 n z 0) ^ 2 + (a / n) ^ 2 = 1 := by
  have he := hf.2.2.1.2.2
  obtain ⟨_, hj, hg⟩ := power_lap_moments
  rw [hs.2.2.2.2, hj, hg] at he
  linarith only [he]

private theorem lap_width_limit (hf : LineFit s L N powPhi 1 1 1 S D A r)
    (hs : Tendsto (fun n : ℕ ↦ P {ω | ¬ LapSelected (fun i : Fin n ↦ s.obs i ω)
      (D n ω) (A n ω) (r n ω)}) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n ω ↦ jointTrial 1 n (r n ω) 0) atTop (fun _ ↦ 0) := by
  have hc : Tendsto (fun y ↦ log (lapWidth (lapRoot y))) (𝓝 0) (𝓝 0) := by
    have h : ContinuousAt (fun a ↦ log (lapWidth a)) 0 := by
      unfold lapWidth
      fun_prop (disch := norm_num)
    simpa [Function.comp_def, lapWidth] using h.tendsto.comp lapRoot_tendsto
  rw [tendstoInMeasure_iff_dist]
  intro ε he
  obtain ⟨δ, hd, hδ⟩ := Metric.tendsto_nhds_nhds.mp hc ε he
  have hu := (hf.exact.add hs).add (tendstoInMeasure_iff_dist.mp (lap_min_limit s) δ hd)
  simp only [zero_add] at hu
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hu
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop 0] with n hn
  refine le_trans (measure_mono ?_)
    ((measure_union_le _ _).trans (add_le_add (measure_union_le _ _) le_rfl))
  intro ω hbad
  by_contra hgood
  simp only [mem_union, mem_ofPred_eq, not_or, not_not, not_le] at hgood
  obtain ⟨⟨hex, hsel⟩, hy⟩ := hgood
  have h := lap_variance hex hsel
  have hw : lapWidth (lapRoot (⨅ i : Fin n, s.obs i ω)) = exp (jointTrial 1 n (r n ω) 0) := by
    rw [hsel.2.1, mul_div_cancel_left₀ _ (by positivity : (n : ℝ) ≠ 0)] at h
    rw [lapWidth, ← eq_sub_of_add_eq h, sqrt_sq (exp_pos _).le]
  have hm := hδ hy
  rw [hw, log_exp] at hm
  exact (not_lt_of_ge hbad) hm

private noncomputable def lapMapWidth (p : (ℝ × ℝ × ℝ × ℝ) × ℝ) :=
  (p.1, -p.1.2.2.1 ^ 2 / (exp p.2 + 1), sqrt (p.1.2.2.1 / exp p.2))

theorem laplace_width_and_skew (hf : LineFit s L N powPhi 1 1 1 S D A r) :
    TendstoInDistribution (fun (n : ℕ) ω ↦
      let b := exp (jointTrial 1 n (r n ω) 0)
      ((n * ⨅ i : Fin n, s.obs i ω, D n ω, A n ω,
        (n : ℝ) * freeGain L N powPhi 1 1 (fun i : Fin n ↦ s.obs i ω) (D n ω) (A n ω) (r n ω)),
        (n : ℝ)^2 * (b - 1), sqrt (A n ω / b))) atTop
      (fun w ↦ let y := clock w 0; ((y, y, y, y^2), -y^2 / 2, sqrt y)) (fun _ ↦ P) spacingLaw := by
  obtain ⟨hs, ht⟩ := (laplace_both_fit_limit s).2.2 _ _ _ hf
  have hm (n : ℕ) : AEMeasurable (fun ω ↦ jointTrial 1 n (r n ω) 0) P := by
    have hr := (hf.meas n).snd.snd
    simp only [jointTrial_zero]
    fun_prop
  have hh := ht.continuous_comp_prodMk_of_tendstoInMeasure_const
    (show Continuous lapMapWidth by unfold lapMapWidth; fun_prop (disch := intros; positivity))
    (lap_width_limit hf hs) hm
  have he (y : ℝ) : lapMapWidth ((y, y, y, y^2), 0) =
      ((y, y, y, y^2), -y^2 / 2, sqrt y) := by norm_num [lapMapWidth]
  simp only [he] at hh
  refine tendstoInDistribution_of_tendstoInMeasure_sub _ _ hh ?_ ?_
  · rw [tendstoInMeasure_iff_norm]
    intro ε he'
    have hu := hf.exact.add hs
    rw [zero_add] at hu
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hu
      (Eventually.of_forall fun _ ↦ bot_le) ?_
    filter_upwards [eventually_gt_atTop 0] with n hn
    refine le_trans (measure_mono ?_) (measure_union_le _ _)
    intro ω hbad
    by_contra hgood
    simp only [mem_union, mem_ofPred_eq, not_or, not_not] at hgood
    have h := lap_variance hgood.1 hgood.2
    let b := exp (jointTrial 1 n (r n ω) 0)
    have hb : 0 < b := exp_pos _
    have ht' : -(A n ω)^2 / (b + 1) = (n : ℝ)^2 * (b - 1) := by
      change b^2 + _ = 1 at h
      field_simp at h ⊢
      linear_combination -h
    unfold b at ht'
    simp [lapMapWidth, ht', he'.not_ge] at hbad
  · intro n
    have hA := (hf.meas n).snd.fst
    have hb := (hm n).exp
    exact (ht.forall_aemeasurable n).prodMk
      ((aemeasurable_const.mul (hb.sub aemeasurable_const)).prodMk (hA.div hb).sqrt)

end Asymptotics.ThinEdge
