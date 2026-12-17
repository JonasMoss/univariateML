module

public import Asymptotics.Families.HalfTMinSelect

set_option linter.style.header false

/-! # Half-t with free endpoint and finite truth

The chart in reciprocal degrees of freedom includes both the normal
closure and the Cauchy bound. The scale can be fixed or estimated.

## Deviations

Only deterministic necessary conditions are proved in this module.
The KKT theorem assumes the fit is away from the normal closure.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace

namespace Asymptotics.HalfTMin
open Face.StudentT Threshold

local notation "V" => EuclideanSpace ℝ (Fin 3)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def finiteFeasible (hold : Bool) (σ : ℝ) (n : ℕ) (x : ℕ → ℝ) : Set V :=
  {p | p ∈ feasible n x ∧ (hold = true → p 1 = log σ)}

def finiteWins (hold : Bool) (σ : ℝ) (n : ℕ) (x : ℕ → ℝ) (p : V) : Prop :=
  p ∈ finiteFeasible hold σ n x ∧ IsMaxOn (objective n x) (finiteFeasible hold σ n x) p

def finiteChoice {D : Measure ℝ} (hold : Bool) (σ : ℝ) (s : IIDSample P D)
    (m : EstimatorSequence Ω V) : Prop :=
  Tendsto (fun n ↦ P {ω | ¬ finiteWins hold σ n (fun i ↦ s.obs i ω) (m.estimate n ω)})
    atTop (𝓝 0)

variable {D : Measure ℝ} {hold : Bool} {σ : ℝ} {n : ℕ} {p : V} {x : ℕ → ℝ}

theorem finiteWins.endpoint (s : IIDSample P D) {ω : Ω}
    (hw : finiteWins hold σ n (fun i ↦ s.obs i ω) p) (hn : 0 < n) :
    p 0 = sampleMin s n ω := by
  let m := sampleMin s n ω
  have hm (i) (hi : i < n) : m ≤ s.obs i ω := by
    by_contra! h
    exact lt_irrefl _ ((lt_sampleMin_iff s hn ω _).mp h i hi)
  have hle : p 0 ≤ m := by
    by_contra! h
    obtain ⟨a, ha, hb⟩ := exists_between h
    exact ha.not_ge ((lt_sampleMin_iff s hn ω a).mpr
      (fun i hi ↦ hb.trans_le (hw.1.1.2 i hi))).le
  apply le_antisymm hle
  by_contra! h
  let q : V := WithLp.toLp 2 ![m, p 1, p 2]
  have hq : q ∈ finiteFeasible hold σ n (fun i ↦ s.obs i ω) := ⟨⟨hw.1.1.1, hm⟩, hw.1.2⟩
  apply (hw.2 hq).not_gt
  apply Finset.sum_lt_sum_of_nonempty (Finset.nonempty_range_iff.mpr hn.ne')
  intro i hi
  have h₁ := hm i (Finset.mem_range.mp hi)
  have h₂ : ((s.obs i ω - m) * exp (-p 1))^2 < ((s.obs i ω - p 0) * exp (-p 1))^2 := by
    exact pow_lt_pow_left₀ (mul_lt_mul_of_pos_right (sub_lt_sub_left h _) (exp_pos _))
      (mul_nonneg (sub_nonneg.mpr h₁) (exp_pos _).le) (by decide)
  simp only [logDensity, q, Matrix.cons_val_zero, Matrix.cons_val_one,
    Matrix.cons_val_two, Matrix.head_cons, Matrix.tail_cons]
  split
  · linarith
  · rename_i h0
    have hpos := lt_of_le_of_ne hw.1.1.1.1 (Ne.symm h0)
    gcongr

private theorem axis_eq_single (i : Fin 3) : axis i = EuclideanSpace.single i 1 := by
  apply ext_inner_right ℝ
  intro v
  rw [axis_inner, EuclideanSpace.inner_single_left]
  simp

theorem finiteWins.kkt (hw : finiteWins hold σ n x p) (hp : 0 < p 2) :
    (hold = false → gradSum n x p 1 = 0) ∧ 0 ≤ gradSum n x p 2 ∧
      (p 2 < 1 → gradSum n x p 2 = 0) := by
  let A : V →L[ℝ] ℝ := ∑ j ∈ Finset.range n, ∑ i : Fin 3,
    gradientCoord (x j) p i • coordCLM i
  have hd : HasFDerivWithinAt (objective n x) A (finiteFeasible hold σ n x) p :=
    (HasFDerivWithinAt.fun_sum fun j _ ↦ logDensity_gradient_within (x j) hw.1.1.1).mono
      (fun _ h ↦ h.1.1)
  have hc : Convex ℝ (finiteFeasible hold σ n x) := by
    intro a ha b hb u v hu hv huv
    refine ⟨⟨domain_convex ha.1.1 hb.1.1 hu hv huv, fun i hi ↦ ?_⟩, fun h ↦ ?_⟩
    · simp only [PiLp.add_apply, PiLp.smul_apply, smul_eq_mul]
      nlinarith [mul_le_mul_of_nonneg_left (ha.1.2 i hi) hu,
        mul_le_mul_of_nonneg_left (hb.1.2 i hi) hv, congrArg (fun z ↦ z * x i) huv]
    · simp only [PiLp.add_apply, PiLp.smul_apply, smul_eq_mul, ha.2 h, hb.2 h, ← add_mul, huv,
        one_mul]
  have hdir (d : V) (hd0 : d 0 = 0) (hd1 : hold = true → d 1 = 0)
      (hdp : 0 ≤ p 2 + d 2 ∧ p 2 + d 2 ≤ 1) : A d ≤ 0 := by
    have hmem : p + d ∈ finiteFeasible hold σ n x := by
      refine ⟨⟨hdp, fun i hi ↦ ?_⟩, fun h ↦ ?_⟩
      · simpa only [PiLp.add_apply, hd0, add_zero] using hw.1.1.2 i hi
      · simp only [PiLp.add_apply, hd1 h, add_zero, hw.1.2 h]
    have htan := sub_mem_posTangentConeAt_of_segment_subset (hc.segment_subset hw.1 hmem)
    rw [add_sub_cancel_left] at htan
    exact hw.2.isLocalMaxOn.hasFDerivWithinAt_nonpos hd htan
  have hA (i : Fin 3) : A (axis i) = gradSum n x p i := by
    unfold A gradSum
    rw [sum_apply]
    apply Finset.sum_congr rfl
    intro j _
    rw [sum_apply]
    fin_cases i <;> simp [axis_eq_single, coordCLM, innerSL_apply_apply,
      EuclideanSpace.inner_single_left]
  simp only [← hA]
  have ha : 0 ≤ A (axis 2) := by
    have h := hdir ((-p 2) • axis 2) (by simp [axis_eq_single]) (by simp [axis_eq_single])
      (by simp [axis_eq_single])
    rw [map_smul, smul_eq_mul, neg_mul] at h
    exact nonneg_of_mul_nonneg_right (neg_nonpos.mp h) hp
  refine ⟨fun hf ↦ ?_, ha, fun ht ↦ ?_⟩
  · have ht := hw.1.1.1.2
    have h := hdir (axis 1) (by simp [axis_eq_single]) (by simp [hf])
      (by simp [axis_eq_single, hp.le, ht])
    have h' := hdir (-axis 1) (by simp [axis_eq_single]) (by simp [hf])
      (by simp [axis_eq_single, hp.le, ht])
    rw [map_neg] at h'
    linarith
  · have h := hdir ((1 - p 2) • axis 2) (by simp [axis_eq_single]) (by simp [axis_eq_single])
      (by simp [axis_eq_single])
    rw [map_smul, smul_eq_mul] at h
    exact le_antisymm (nonpos_of_mul_nonpos_right h (sub_pos.mpr ht)) ha

#print axioms finiteWins.endpoint
#print axioms finiteWins.kkt
end Asymptotics.HalfTMin
