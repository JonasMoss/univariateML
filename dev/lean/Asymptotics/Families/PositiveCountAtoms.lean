module

public import Asymptotics.Lattice.CountLaw
public import Asymptotics.Lattice.Leakage
public import UnivariateML.Family.Discrete2
import all UnivariateML.Family.Discrete2
import Mathlib.Analysis.SpecialFunctions.Log.Deriv

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.ZetaAtom

open UnivariateML.Zeta

noncomputable def shiftedLaw (s : ℝ) (hs : 1 < s) : ProbabilityMeasure ℕ :=
  Lattice.weightLaw (weight s) (fun k ↦ (weight_pos s k).le) (weight_summable hs)
    (lt_trans zero_lt_one (normalizer_gt_one hs))

/-- The mass at the actual count one, not at offset zero. -/
noncomputable def law (s : ℝ) (hs : 1 < s) : ProbabilityMeasure ℕ :=
  (shiftedLaw s hs).map Nat.succ

theorem law_mass_one (s : ℝ) (hs : 1 < s) :
    (law s hs : Measure ℕ).real {1} = (normalizer s)⁻¹ := by
  unfold law
  rw [ProbabilityMeasure.toMeasure_map, map_measureReal_apply (by fun_prop)
    (measurableSet_singleton 1)]
  rw [show Nat.succ ⁻¹' ({1} : Set ℕ) = {0} by ext k; simp]
  unfold shiftedLaw
  rw [Lattice.weightLaw_mass]
  simp [weight,normalizer]

theorem atom_path : Tendsto (fun s ↦ (normalizer s)⁻¹) atTop (𝓝 1) := by
  simpa using normalizer_atTop.inv₀ one_ne_zero

theorem atom_leakage_chart :
    ∃ ε > 0, ∀ q ∈ Ioo 0 ε, ∃ s, ∃ hs : 1 < s,
      (law s hs : Measure ℕ).real {1} = 1-q := by
  let f : ℝ → ℝ := fun s ↦ (normalizer s)⁻¹
  have h2 : f 2 < 1 := inv_lt_one_of_one_lt₀ (normalizer_gt_one (by norm_num))
  refine ⟨1-f 2,sub_pos.mpr h2,?_⟩
  intro q hq
  obtain ⟨t,ht,hft⟩ := ((eventually_gt_atTop (2:ℝ)).and
    (atom_path.eventually (Ioi_mem_nhds (show 1-q < 1 by linarith [hq.1])))).exists
  have hc : ContinuousOn f (Icc 2 t) := by
    intro s hs
    have hs' : 1 < s := by linarith [hs.1]
    have hd : HasDerivAt normalizer (-(∑' k : ℕ, Real.log ((k:ℝ)+1) * weight s k)) s := by
      unfold normalizer
      simpa [pow_one,tsum_neg] using hasDerivAt_moment 0 hs'
    exact (hd.continuousAt.inv₀ (lt_trans zero_lt_one (normalizer_gt_one hs')).ne').continuousWithinAt
  obtain ⟨s, hs, hfs⟩ := intermediate_value_Icc ht.le hc
    (show 1-q ∈ Icc (f 2) (f t) from ⟨by linarith [hq.2],hft.le⟩)
  have hs' : 1 < s := by linarith [hs.1]
  exact ⟨s,hs',(law_mass_one s hs').trans hfs⟩

end Asymptotics.ZetaAtom

namespace Asymptotics.LogSeriesAtom

open UnivariateML.LogSeries

noncomputable def law (θ : ℝ) (hθ : θ ∈ Ioo 0 1) : ProbabilityMeasure ℕ :=
  Lattice.countLaw (fun k : ℕ ↦ θ^k / k / coordinate θ)
    (fun k ↦ div_nonneg (div_nonneg (pow_nonneg hθ.1.le _) (Nat.cast_nonneg _))
      (coordinate_pos hθ).le)
    (by
      have h := (Real.hasSum_pow_div_log_of_abs_lt_one
        (by rw [abs_of_pos hθ.1]; exact hθ.2)).div_const (coordinate θ)
      change HasSum (fun n : ℕ ↦ θ^(n+1) / ((n:ℝ)+1) / coordinate θ)
        (coordinate θ / coordinate θ) at h
      rw [div_self (coordinate_pos hθ).ne'] at h
      rw [← hasSum_nat_add_iff' 1]
      simpa using h)

theorem law_mass_one (θ : ℝ) (hθ : θ ∈ Ioo 0 1) :
    (law θ hθ : Measure ℕ).real {1} = θ / coordinate θ := by
  unfold law
  rw [Lattice.countLaw_mass]
  simp

theorem atom_path : Tendsto (fun θ ↦ θ / coordinate θ) (𝓝[>] 0) (𝓝 1) := by
  have hd : HasDerivAt coordinate 1 0 := by
    unfold coordinate
    simpa [Pi.neg_def] using (((hasDerivAt_id (0 : ℝ)).const_sub 1).log (by norm_num)).neg
  have ht : Tendsto (fun θ ↦ coordinate θ / θ) (𝓝[>] 0) (𝓝 1) := by
    simpa [coordinate,div_eq_inv_mul] using hd.tendsto_slope_zero_right
  simpa [inv_div] using ht.inv₀ one_ne_zero

theorem atom_leakage_chart :
    ∃ ε > 0, ∀ q ∈ Ioo 0 ε, ∃ θ, ∃ hθ : θ ∈ Ioo 0 1,
      (law θ hθ : Measure ℕ).real {1} = 1-q := by
  let f : ℝ → ℝ := fun θ ↦ θ / coordinate θ
  have hmid : (1/2 : ℝ) ∈ Ioo 0 1 := by norm_num
  have hlt : f (1/2) < 1 := by
    apply (div_lt_one (coordinate_pos hmid)).2
    change 1/2 < -Real.log (1-1/2)
    have h := Real.log_lt_sub_one_of_pos (show 0 < (1:ℝ)/2 by norm_num)
      (show (1:ℝ)/2 ≠ 1 by norm_num)
    norm_num at h ⊢
    linarith
  refine ⟨1-f (1/2),sub_pos.mpr hlt,?_⟩
  intro q hq
  have he : ∀ᶠ θ : ℝ in 𝓝[>] 0, θ ∈ Ioo 0 (1/2) := by
    exact (show ∀ᶠ θ : ℝ in 𝓝[>] 0, θ ∈ Ioi (0:ℝ) from self_mem_nhdsWithin).and
      (mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds (by norm_num)))
  obtain ⟨a,ha,hfa⟩ := (he.and (atom_path.eventually
    (Ioi_mem_nhds (show 1-q < 1 by linarith [hq.1])))).exists
  have hcon : ContinuousOn f (Icc a (1/2)) := by
    intro x hx
    have hx' : x ∈ Ioo 0 1 := ⟨ha.1.trans_le hx.1, hx.2.trans_lt hmid.2⟩
    have hcoord : ContinuousAt coordinate x := by
      unfold coordinate
      exact (Real.continuousAt_log (sub_ne_zero.mpr hx'.2.ne')).comp
        (show ContinuousAt (fun x : ℝ ↦ 1-x) x by fun_prop) |>.neg
    exact (continuousAt_id.div hcoord (coordinate_pos hx').ne').continuousWithinAt
  obtain ⟨θ,hθ,hfθ⟩ := intermediate_value_Icc' ha.2.le hcon
    (show 1-q ∈ Icc (f (1/2)) (f a) from ⟨by linarith [hq.2],hfa.le⟩)
  have hθ' : θ ∈ Ioo 0 1 := ⟨ha.1.trans_le hθ.1,hθ.2.trans_lt hmid.2⟩
  exact ⟨θ,hθ',(law_mass_one θ hθ').trans hfθ⟩

end Asymptotics.LogSeriesAtom
namespace Asymptotics.YuleSimonAtom

/-- The survival product from the beta likelihood. -/
noncomputable def tail (ρ : ℝ) (n : ℕ) : ℝ :=
  ∏ j ∈ Finset.range n, ((j:ℝ)+1)/(ρ+(j:ℝ)+1)

theorem tail_succ (ρ : ℝ) (n : ℕ) :
    tail ρ (n+1) = tail ρ n * ((n:ℝ)+1)/(ρ+n+1) := by
  rw [tail, Finset.prod_range_succ, ← tail]
  ring

theorem tail_nonneg {ρ : ℝ} (hρ : 1 ≤ ρ) (n : ℕ) : 0 ≤ tail ρ n := by
  have : 0 ≤ ρ := by linarith
  unfold tail
  exact Finset.prod_nonneg (fun j _ ↦ div_nonneg (by positivity) (by positivity))

theorem tail_le {ρ : ℝ} (hρ : 1 ≤ ρ) (n : ℕ) : tail ρ n ≤ 1/((n:ℝ)+1) := by
  induction n with
  | zero => simp [tail]
  | succ n ih =>
    rw [tail_succ, Nat.cast_succ]
    have hp : 0 < ρ+n+1 := by positivity
    have hn : 0 < (n:ℝ)+1 := by positivity
    calc
      _ ≤ (1/((n:ℝ)+1) * ((n:ℝ)+1))/(ρ+n+1) := by gcongr
      _ = 1/(ρ+n+1) := by rw [div_mul_cancel₀ _ hn.ne']
      _ ≤ 1/((n:ℝ)+1+1) := by
        apply one_div_le_one_div_of_le (by positivity)
        linarith

theorem tail_limit {ρ : ℝ} (hρ : 1 ≤ ρ) :
    Tendsto (tail ρ) atTop (𝓝 0) := by
  apply squeeze_zero (tail_nonneg hρ) (tail_le hρ)
  exact tendsto_const_nhds.div_atTop
    (tendsto_atTop_add_const_right atTop 1 (tendsto_natCast_atTop_atTop (R := ℝ)))

noncomputable def massOffset (ρ : ℝ) (n : ℕ) : ℝ := tail ρ n-tail ρ (n+1)

theorem massOffset_nonneg {ρ : ℝ} (hρ : 1 ≤ ρ) (n : ℕ) : 0 ≤ massOffset ρ n := by
  unfold massOffset
  rw [tail_succ]
  apply sub_nonneg.mpr
  apply (div_le_iff₀ (by positivity : 0 < ρ+n+1)).2
  have h := tail_nonneg hρ n
  nlinarith

theorem massOffset_sum {ρ : ℝ} (hρ : 1 ≤ ρ) : HasSum (massOffset ρ) 1 := by
  rw [hasSum_iff_tendsto_nat_of_nonneg (massOffset_nonneg hρ)]
  have he (n : ℕ) : ∑ k ∈ Finset.range n, massOffset ρ k = 1-tail ρ n := by
    induction n with
    | zero => simp [tail]
    | succ n ih =>
      rw [Finset.sum_range_succ, ih, massOffset]
      ring
  simp_rw [he]
  simpa using (tendsto_const_nhds (x := (1:ℝ))).sub (tail_limit hρ)

theorem massOffset_likelihood {ρ : ℝ} (hρ : 1 ≤ ρ) (n : ℕ) :
    massOffset ρ n =
      Real.exp (UnivariateML.YuleSimon.logLik (fun _ : Fin 1 ↦ n+1) ρ) := by
  have hp : 0 < ρ := by linarith
  have hlogs : Real.exp (∑ j ∈ Finset.range (n+1),
      (Real.log ((j:ℝ)+1) - Real.log (ρ+((j:ℝ)+1)))) = tail ρ (n+1) := by
    rw [Real.exp_sum, tail]
    apply Finset.prod_congr rfl
    intro j _
    rw [Real.exp_sub, Real.exp_log (by positivity), Real.exp_log (by positivity)]
    congr 1
    ring
  simp only [UnivariateML.YuleSimon.logLik, Fin.sum_univ_one, Nat.cast_succ,
    Real.exp_sub,Real.exp_add,Real.exp_log hp]
  rw [hlogs, Real.exp_log (by positivity : 0 < (n:ℝ)+1)]
  unfold massOffset
  rw [tail_succ]
  field_simp (discharger := positivity)
  ring

/-- The genuine Yule--Simon probability law on positive counts, on the
shape >= 1 submodel sufficient for the atomic asymptotics. -/
noncomputable def law (ρ : ℝ) (hρ : 1 ≤ ρ) : ProbabilityMeasure ℕ :=
  (Lattice.countLaw (massOffset ρ) (massOffset_nonneg hρ) (massOffset_sum hρ)).map Nat.succ

theorem law_mass_one (ρ : ℝ) (hρ : 1 ≤ ρ) :
    (law ρ hρ : Measure ℕ).real {1} = ρ/(ρ+1) := by
  unfold law
  rw [ProbabilityMeasure.toMeasure_map, map_measureReal_apply (by fun_prop)
    (measurableSet_singleton 1)]
  rw [show Nat.succ ⁻¹' ({1} : Set ℕ) = {0} by ext k; simp]
  rw [Lattice.countLaw_mass, massOffset, tail_succ]
  simp only [tail, Finset.range_zero, Finset.prod_empty, Nat.cast_zero,
    zero_add, add_zero, one_mul]
  field_simp (discharger := positivity)
  ring

theorem atom_leakage_chart {q : ℝ} (hq : q ∈ Ioo 0 (1/2)) :
    ∃ ρ, ∃ hρ : 1 ≤ ρ, (law ρ hρ : Measure ℕ).real {1} = 1-q := by
  let ρ := 1/q-1
  have hρ : 1 ≤ ρ := by
    unfold ρ
    have h := (le_div_iff₀ hq.1).2 (show 2*q ≤ 1 by linarith [hq.2])
    linarith
  refine ⟨ρ,hρ,?_⟩
  rw [law_mass_one]
  unfold ρ
  have he : 1/q-1+1 = 1/q := by ring
  rw [he]
  field_simp [hq.1.ne']

end Asymptotics.YuleSimonAtom

end
