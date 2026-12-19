module

public import Asymptotics.Families.HuberTailShellMoment
public import Asymptotics.Chaining.EnergyPeeling
import Asymptotics.Chaining.CuspChaining

set_option linter.style.header false

/-! # Centered normal Huber fluctuations on the full upper tail

On each ball of rescaled energy at most U, the cutoff runs from a
reference value d to infinity. The anchored scalar chaining bound
controls the probability of excursions above a multiple of U by C/U.
Dyadic peeling gives a simultaneous bound for all large cutoffs.

## Deviations

Standard normal truth with fixed nuisance parameters. The bound uses
outer probabilities and covers cutoffs above a fixed threshold.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.HuberTail
open LeftHuberNormalMoments LeftHuberNormalNoise Chaining
open GB2Cubic (Window)
noncomputable section

local notation "N" => gaussianReal 0 1
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def fluctuation (s : IIDSample P N) (n : ℕ) (ω : Ω) (a : ℝ) :=
  ∑ i ∈ Finset.range n, (bump a (s.obs i ω) - ∫ z,bump a z ∂N)

private theorem shell_index {a d : ℝ} (hd : 0 < d) (ha : d ≤ a) :
    ∃ t : Window, raw d |(t:ℝ)| = bump a := by
  let v := exp (-((a-d)*d)/3)
  have hv : 0 < v := exp_pos _
  have hv' : v ≤ 1 := exp_le_one_iff.mpr
    (div_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr (mul_nonneg (sub_nonneg.mpr ha) hd.le))
      (by norm_num))
  have he : cutoff d (shift v) = a := by
    unfold cutoff shift v
    rw [log_exp]
    field_simp
    ring
  refine ⟨⟨v,by simpa [Metric.mem_closedBall,Real.dist_eq,abs_of_pos hv] using hv'⟩,?_⟩
  funext z
  simp [raw,abs_of_pos hv,hv,he]

/-- Uniform excursion bound above any reference cutoff whose two moment
estimates hold with constant M. -/
theorem shell_tail (s : IIDSample P N) :
    ∃ C : ℝ, 0 ≤ C ∧ ∀ (n : ℕ), 0 < n → ∀ d M : ℝ, 0 < M → Good d 1 n M →
      ∀ r : ℝ, 0 < r →
        P {ω | ∃ a : ℝ, d ≤ a ∧ r ≤ |fluctuation s n ω a|} ≤ ENNReal.ofReal (C*M/r^2) := by
  obtain ⟨C,hC,h⟩ := scalar_power_shell_tail (by norm_num : (1:ℝ)<2) s
  refine ⟨C.toReal*72,by positivity,?_⟩
  intro n hn d M hM hg r hr
  let f (t : Window) := raw d |(t:ℝ)|
  have hu (t : Window) : |(t:ℝ)| ≤ 1 := by
    simpa [Real.dist_eq] using (show dist (t:ℝ) 0 ≤ 1 from t.property)
  have hf (t : Window) : Measurable (f t) := by
    unfold f raw bump
    split <;> fun_prop
  have hb (t : Window) (z : ℝ) : ‖f t z‖ ≤ bump 1 z := by
    rw [norm_of_nonneg (raw_nonneg _ _ _)]
    by_cases ht : 0 < |(t:ℝ)|
    · simpa only [f,raw,ite_eq_left ht] using bump_le (hg.cut _ ht (hu t)) z
    simp only [raw,ite_eq_right ht]
    unfold bump
    positivity
  have h₂ (t : Window) : MemLp (f t) 2 N :=
    (bump_memLp one_pos).mono' (hf t).aestronglyMeasurable (ae_of_all _ (hb t))
  have ho (z : ℝ) : Continuous (fun t ↦ f t z) :=
    (raw_cont hg.pos z).comp continuous_subtype_val.abs
  have hm : Continuous (fun t ↦ ∫ z,f t z ∂N) :=
    continuous_of_dominated (bound := bump 1) (fun t ↦ (hf t).aestronglyMeasurable)
      (fun t ↦ ae_of_all _ (hb t)) ((bump_memLp one_pos).integrable (by norm_num))
      (ae_of_all _ ho)
  let g (t : Window) (z : ℝ) := sqrt n * f t z
  let L : ℝ≥0 := ⟨72*M,by positivity⟩
  have hi (u v : Window) : (∫ z,(g u z-g v z)^2 ∂N) ≤ (L:ℝ)*dist u v^(2:ℝ) := by
    simp only [g,← mul_sub,mul_pow,sq_sqrt (Nat.cast_nonneg _),integral_const_mul,rpow_two]
    change (n:ℝ) * (∫ z,(raw d |(u:ℝ)| z - raw d |(v:ℝ)| z)^2 ∂N) ≤ 72*M*dist u v^2
    simpa only [mul_one] using shell_increment (K:=M) (U:=1) (n:=n) (d:=d)
      (by simpa using hg) hM one_pos u v
  have hcont (k : ℕ) (ω : Ω) : Continuous (fun t ↦ empiricalProcess s g k t ω) := by
    simp only [empiricalProcess,normalizedScore,g,integral_const_mul,smul_eq_mul]
    exact continuous_const.mul (continuous_finsetSum _ fun i _ ↦
      ((ho (s.obs i ω)).const_mul _).sub (hm.const_mul _))
  have hz (z : ℝ) : g ⟨0,Metric.mem_closedBall_self zero_le_one⟩ z = 0 := by
    change sqrt n * raw d |(0:ℝ)| z = 0
    simp [raw]
  have ht := h g L (fun t ↦ (hf t).const_mul _) (fun t ↦ (h₂ t).const_mul _) hi hcont hz n r hr
  refine (measure_mono ?_).trans (ht.trans_eq ?_)
  · rintro ω ⟨a,ha,hw⟩ hbad
    obtain ⟨t,he⟩ := shell_index hg.pos ha
    have he' : empiricalProcess s g n t ω = fluctuation s n ω a := by
      have hn' : 0 < sqrt n := by positivity
      simp only [empiricalProcess,normalizedScore,g,f,he,integral_const_mul,smul_eq_mul,fluctuation]
      simp_rw [← mul_sub, ← Finset.mul_sum, ← mul_assoc,inv_mul_cancel₀ hn'.ne',one_mul]
    exact hw.not_gt (he' ▸ hbad t)
  have hL : (L:ℝ≥0∞) = ENNReal.ofReal (72*M) := by
    rw [← ENNReal.ofReal_coe_nnreal]
    rfl
  rw [hL,ENNReal.ofReal_div_of_pos (sq_pos_of_pos hr),ENNReal.ofReal_pow hr.le,
    mul_assoc,ENNReal.ofReal_mul ENNReal.toReal_nonneg,ENNReal.ofReal_toReal hC.ne]

private theorem shell_reference {d U : ℝ} {n : ℕ} (hd : 0 < d) (hn : 0 < n)
    (hU : 0 < U) (hu : U / n ≤ 1 / weight d) :
    ∃ t : ℝ, d ≤ t ∧ (n:ℝ)/weight t = U ∧
      ∀ a : ℝ, 0 < a → 1/weight a ≤ U/n → t ≤ a := by
  have hn' : 0 < (n:ℝ) := by positivity
  have hw : 0 < weight d := by unfold weight; positivity
  have h₀ : weight d ≤ (n:ℝ)/U := by
    rw [le_div_iff₀ hU,mul_comm]
    simpa using (div_le_div_iff₀ hn' hw).mp hu
  obtain ⟨b,hb,hb'⟩ := ((eventually_ge_atTop d).and
    (weight_limit.eventually (eventually_ge_atTop ((n:ℝ)/U)))).exists
  have hc : Continuous weight := by unfold weight; fun_prop
  obtain ⟨t,ht,he⟩ := intermediate_value_Icc hb hc.continuousOn
    (show (n:ℝ)/U ∈ Icc (weight d) (weight b) from ⟨h₀,hb'⟩)
  refine ⟨t,ht.1,?_,?_⟩
  · rw [he]
    field_simp
  intro a ha h
  have hwa : 0 < weight a := by unfold weight; positivity
  have hle : weight t ≤ weight a := by
    rw [he,div_le_iff₀ hU,mul_comm]
    simpa using (div_le_div_iff₀ hwa hn').mp h
  exact le_of_not_gt fun hlt ↦ hle.not_gt (weight_strict ha.le (hd.le.trans ht.1) hlt)

/-- A single constant controls the excursion on each energy ball. -/
theorem shell_ball (s : IIDSample P N) {c : ℝ} (hc : 0 < c) :
    ∃ b C : ℝ, 0 < b ∧ 0 ≤ C ∧ ∀ n : ℕ, 0 < n → ∀ U : ℝ, 1 ≤ U → U/n ≤ b →
      P {ω | ∃ a : Ioi (0:ℝ), 1/weight a ≤ U/n ∧ c*U ≤ |fluctuation s n ω a|} ≤
        ENNReal.ofReal (C/U) := by
  obtain ⟨K,hK,hg⟩ := shell_good
  obtain ⟨d,hm⟩ := eventually_atTop.mp ((eventually_gt_atTop (0:ℝ)).and hg)
  have hd := (hm d le_rfl).1
  obtain ⟨C,hC,ht⟩ := shell_tail s
  have hw : 0 < weight d := by unfold weight; positivity
  refine ⟨1/weight d,C*K/c^2,by positivity,by positivity,?_⟩
  intro n hn U hu hb
  have hU := one_pos.trans_le hu
  obtain ⟨t,htd,he,ha⟩ := shell_reference hd hn hU hb
  have hh := ht n hn t (K*U) (mul_pos hK hU) ((hm t htd).2 n U hU he.le) _ (mul_pos hc hU)
  refine (measure_mono ?_).trans (hh.trans_eq ?_)
  · rintro ω ⟨a,h₁,h₂⟩
    exact ⟨a,ha _ a.property h₁,h₂⟩
  congr 1
  field_simp

/-- Uniform control of the centered tail term by an additive constant
and an arbitrarily small multiple of the rescaled energy. The lower
cutoff is independent of the requested failure probability. -/
theorem fluctuation_bound (s : IIDSample P N) {c : ℝ} (hc : 0 < c) :
    ∃ a₀ : ℝ, 0 < a₀ ∧ ∀ η : ℝ≥0∞, 0 < η → ∃ M : ℝ, 0 < M ∧ ∀ᶠ n : ℕ in atTop,
      P {ω | ∃ a : ℝ, a₀ ≤ a ∧ c * max M ((n:ℝ)/weight a) ≤ |fluctuation s n ω a|} < η := by
  obtain ⟨b,C,hb,hC,ht⟩ := shell_ball s (half_pos hc)
  have he : Tendsto (fun a ↦ (1:ℝ)/weight a) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop weight_limit
  obtain ⟨a₀,ha⟩ := eventually_atTop.mp ((eventually_gt_atTop (0:ℝ)).and
    (he.eventually (gt_mem_nhds (half_pos hb))))
  refine ⟨a₀,(ha a₀ le_rfl).1,?_⟩
  intro η hη
  obtain ⟨M,hM,hm⟩ := energy_peeling (D := fun a : Ioi (0:ℝ) ↦ 1/weight a)
    (E := fun n ω a ↦ |fluctuation s n ω a|) hb (half_pos hc) hC ht hη
  refine ⟨M,hM,?_⟩
  filter_upwards [hm] with n hn
  refine lt_of_le_of_lt (measure_mono ?_) hn
  rintro ω ⟨a,h₁,h₂⟩
  refine ⟨⟨a,(ha a h₁).1⟩,(ha a h₁).2.le,?_⟩
  simpa only [mul_one_div,show 2*(c/2)=c by ring] using h₂

end
end Asymptotics.HuberTail
end
