module

public import Asymptotics.Basic.Empirical
import Mathlib.MeasureTheory.Function.L2Space

set_option linter.style.header false

/-! # Crossing a vanishing barrier without independent trials

Suppose a sequence has a common law with no atom at zero, constant
positive second moment and vanishing mixed moments against each
fixed earlier variable. It crosses any deterministic barrier tending
to zero almost surely. On an event where it never crosses, pairing
with the indicator would give a uniformly negative integral. Adding
successive nearly orthogonal variables would then drive a squared
norm below zero.

## Deviations

The crossings occur infinitely often, with no waiting time bound.
No distributional assumption such as Gaussianity is used.
-/

public section
open Filter Topology MeasureTheory ProbabilityTheory Set
namespace Asymptotics.Decorrelation

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {Z : ℕ → Ω → ℝ} {V : ℝ}

omit [IsProbabilityMeasure P] in
private theorem no_bias (hz : ∀ n, MemLp (Z n) 2 P) (hv : 0 < V)
    (hs : ∀ n, (∫ ω, Z n ω ^ 2 ∂P) = V)
    (hc : ∀ i, Tendsto (fun n ↦ ∫ ω, Z i ω * Z n ω ∂P) atTop (𝓝 0))
    {g : Ω → ℝ} (hg : MemLp g 2 P)
    (hb : ∃ b > V, ∀ᶠ n in atTop, (∫ ω, g ω * Z n ω ∂P) ≤ -b) : False := by
  have aux (k : ℕ) : ∃ f : Ω → ℝ, MemLp f 2 P ∧
      (∫ ω, f ω ^ 2 ∂P) ≤ (∫ ω, g ω ^ 2 ∂P) - k*V ∧
      ∃ b > V, ∀ᶠ n in atTop, (∫ ω, f ω * Z n ω ∂P) ≤ -b := by
    induction k with
    | zero => exact ⟨g,hg,by simp,hb⟩
    | succ k ih =>
      obtain ⟨f,hf,hk,b,hb,h⟩ := ih
      obtain ⟨i,hi⟩ := h.exists
      refine ⟨fun ω ↦ f ω + Z i ω,hf.add (hz i),?_,(b+V)/2,by linarith,?_⟩
      · have hmul : Integrable (fun ω ↦ f ω * Z i ω) P := hf.integrable_mul (hz i)
        simp_rw [show ∀ ω, (f ω + Z i ω)^2 =
          f ω^2 + Z i ω^2 + 2*(f ω*Z i ω) by intro ω; ring]
        rw [integral_add (f := fun ω ↦ f ω^2 + Z i ω^2)
          (hf.integrable_sq.add (hz i).integrable_sq) (hmul.const_mul _),
          integral_add hf.integrable_sq (hz i).integrable_sq,integral_const_mul,hs]
        push_cast
        linarith
      · filter_upwards [h,(hc i).eventually (gt_mem_nhds
          (show (0 : ℝ) < (b-V)/2 by linarith))] with n hn hn'
        simp_rw [add_mul]
        rw [integral_add (f := fun ω ↦ f ω*Z n ω) (g := fun ω ↦ Z i ω*Z n ω)
          (hf.integrable_mul (hz n)) ((hz i).integrable_mul (hz n))]
        linarith
  obtain ⟨k,hk⟩ := exists_nat_gt ((∫ ω, g ω ^ 2 ∂P) / V)
  obtain ⟨f,_,hf,_⟩ := aux k
  exact (sub_neg.mpr ((div_lt_iff₀ hv).mp hk)).not_ge
    ((integral_nonneg (fun ω ↦ sq_nonneg (f ω))).trans hf)

private theorem small_window {μ : Measure ℝ} [IsProbabilityMeasure μ] (h0 : μ {0} = 0)
    {a : ℝ} (ha : 0 < a) : ∃ δ > 0, μ.real {x | |x| ≤ δ} < a := by
  let G n := {x : ℝ | 1 / ((n : ℕ) + 1 : ℝ) < |x|}
  have ht : Tendsto (fun n ↦ μ (G n)ᶜ) atTop (𝓝 0) := by
    apply tendsto_measure_compl_of_ae_eventually
    · exact fun n ↦ measurableSet_lt measurable_const
        (continuous_abs.measurable : Measurable (fun x : ℝ ↦ |x|))
    · filter_upwards [measure_eq_zero_iff_ae_notMem.mp h0] with x hx
      exact tendsto_one_div_add_atTop_nhds_zero_nat.eventually
        (gt_mem_nhds (abs_pos.mpr (show x ≠ 0 from hx)))
  have hl := (ENNReal.tendsto_toReal ENNReal.zero_ne_top).comp ht
  rw [ENNReal.toReal_zero] at hl
  obtain ⟨n,hn⟩ := (hl.eventually (gt_mem_nhds ha)).exists
  have he : {x : ℝ | |x| ≤ 1 / ((n:ℝ)+1)} = (G n)ᶜ := by ext x; simp [G]
  exact ⟨1 / ((n:ℝ)+1),by positivity,by rw [he]; exact hn⟩

theorem crosses {μ : Measure ℝ} [IsProbabilityMeasure μ] (h0 : μ {0} = 0)
    (hm : ∀ n, Measurable (Z n)) (hl : ∀ n, HasLaw (Z n) μ P)
    (hz : ∀ n, MemLp (Z n) 2 P) (hv : 0 < V)
    (hs : ∀ n, (∫ ω, Z n ω ^ 2 ∂P) = V)
    (hc : ∀ i, Tendsto (fun n ↦ ∫ ω, Z i ω * Z n ω ∂P) atTop (𝓝 0))
    {r : ℕ → ℝ} (hr : Tendsto r atTop (𝓝 0)) :
    ∀ᵐ ω ∂P, ∃ n, r n < Z n ω := by
  classical
  let A := {ω | ∀ n, Z n ω ≤ r n}
  have hA : MeasurableSet A := by
    simp only [A,ofPred_forall]
    exact MeasurableSet.iInter fun n ↦ measurableSet_le (hm n) measurable_const
  suffices P A = 0 by
    filter_upwards [measure_eq_zero_iff_ae_notMem.mp this] with ω hω
    simpa [A] using hω
  by_contra h
  have hp : 0 < P.real A := ENNReal.toReal_pos h (measure_ne_top _ _)
  obtain ⟨δ,hδ,hd⟩ := small_window h0 (show 0 < P.real A / 4 by positivity)
  let c := 4*V/(P.real A*δ)
  have hcp : 0 < c := by unfold c; positivity
  apply no_bias hz hv hs hc (g := A.indicator (fun _ ↦ c))
    ((memLp_const _).indicator hA.nullMeasurableSet)
  refine ⟨2*V,by linarith,?_⟩
  filter_upwards [hr.eventually (gt_mem_nhds hδ)] with n hn
  let B := {ω | |Z n ω| ≤ δ}
  have hB : MeasurableSet B :=
    measurableSet_le (continuous_abs.measurable.comp (hm n)) measurable_const
  have he : P.real B = μ.real {x | |x| ≤ δ} := by
    rw [← (hl n).map_eq,measureReal_def,measureReal_def,Measure.map_apply (hm n)
      (measurableSet_le
        (continuous_abs.measurable : Measurable (fun x : ℝ ↦ |x|)) measurable_const)]
    rfl
  rw [← he] at hd
  have hi : Integrable (fun ω ↦ A.indicator (fun _ ↦ c) ω * Z n ω) P :=
    ((memLp_const c : MemLp (fun _ ↦ c) 2 P).indicator hA.nullMeasurableSet).integrable_mul (hz n)
  have hu : (∫ ω, A.indicator (fun _ ↦ c) ω * Z n ω ∂P) ≤
      ∫ ω, B.indicator (fun _ ↦ 2*c*δ) ω - A.indicator (fun _ ↦ c*δ) ω ∂P := by
    apply integral_mono hi (((integrable_const _).indicator hB).sub
      ((integrable_const _).indicator hA))
    intro ω
    simp only [Pi.sub_apply]
    by_cases ha : ω ∈ A
    · rw [indicator_of_mem ha,indicator_of_mem ha]
      have hw := (show ∀ i, Z i ω ≤ r i from ha) n
      by_cases hb : ω ∈ B
      · rw [indicator_of_mem hb]
        nlinarith
      · rw [indicator_of_notMem hb]
        have hx : Z n ω < -δ := by
          by_contra! hx
          exact hb (abs_le.mpr ⟨hx,hw.trans hn.le⟩)
        nlinarith
    · rw [indicator_of_notMem ha,indicator_of_notMem ha,zero_mul,sub_zero]
      exact indicator_nonneg (fun _ _ ↦ by positivity) _
  rw [integral_sub ((integrable_const _).indicator hB) ((integrable_const _).indicator hA),
    integral_indicator_const _ hB,integral_indicator_const _ hA,smul_eq_mul,smul_eq_mul] at hu
  have heq : P.real A * (c*δ) = 4*V := by unfold c; field_simp
  linarith only [heq,hu,mul_lt_mul_of_pos_right hd (mul_pos hcp hδ)]

theorem crosses_frequently {μ : Measure ℝ} [IsProbabilityMeasure μ] (h0 : μ {0} = 0)
    (hm : ∀ n, Measurable (Z n)) (hl : ∀ n, HasLaw (Z n) μ P)
    (hz : ∀ n, MemLp (Z n) 2 P) (hv : 0 < V)
    (hs : ∀ n, (∫ ω, Z n ω ^ 2 ∂P) = V)
    (hc : ∀ i, Tendsto (fun n ↦ ∫ ω, Z i ω * Z n ω ∂P) atTop (𝓝 0))
    {r : ℕ → ℝ} (hr : Tendsto r atTop (𝓝 0)) :
    ∀ᵐ ω ∂P, ∃ᶠ n in atTop, r n < Z n ω := by
  have aux (k : ℕ) : ∀ᵐ ω ∂P, ∃ n, r (n + k) < Z (n + k) ω :=
    crosses (Z := fun n ↦ Z (n + k)) h0 (fun n ↦ hm _) (fun n ↦ hl _)
      (fun n ↦ hz _) hv (fun n ↦ hs _)
      (fun i ↦ (hc (i + k)).comp (tendsto_add_atTop_nat k))
      (hr.comp (tendsto_add_atTop_nat k))
  filter_upwards [ae_all_iff.mpr aux] with ω hω
  refine frequently_atTop.2 fun k ↦ ?_
  obtain ⟨n, hn⟩ := hω k
  exact ⟨n + k, Nat.le_add_left _ _, hn⟩

end Asymptotics.Decorrelation
